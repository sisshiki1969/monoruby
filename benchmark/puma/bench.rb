#!/usr/bin/env ruby
# frozen_string_literal: true
#
# puma benchmark: monoruby against CRuby (with and without YJIT).
#
#   benchmark/puma/bench.rb check            # what is installed, what is missing
#   benchmark/puma/bench.rb setup            # install puma, generate the Rails apps
#   benchmark/puma/bench.rb run [options]    # measure, then write report.html
#   benchmark/puma/bench.rb report DIR       # rebuild DIR/report.html from DIR/results.json
#
# Run it with CRuby (the `ruby` running this script is also the CRuby that
# is measured, unless --ruby says otherwise). See README.md next to this file.

require "optparse"
require "json"
require "fileutils"
require "open3"
require "socket"
require "net/http"
require "time"
require "etc"
require "rbconfig"
require "securerandom"
require_relative "lib/report"

# Logs and tool output are UTF-8 whatever the locale says (an empty LANG
# makes Ruby read files as US-ASCII).
Encoding.default_external = Encoding::UTF_8
# Ctrl-C interrupts Open3's reader threads too; their IOError is noise.
Thread.report_on_exception = false

module PumaBench
  HERE = __dir__
  REPO = File.expand_path("../..", HERE)
  HELLO_DIR = File.join(HERE, "hello")
  PUMA_CONFIG = File.join(HERE, "puma_config.rb")
  WRK_SCRIPT = File.join(HERE, "wrk_report.lua")
  RAILS_SETUP = File.join(REPO, "samples", "rails", "setup.sh")

  # What each app serves, and which Rails app directory it needs.
  APPS = {
    "hello"      => { path: "/",           rails: false, title: "hello world (Rack)" },
    "rails"      => { path: "/posts",      rails: true,  title: "Rails: GET /posts (HTML)" },
    "rails_json" => { path: "/posts.json", rails: true,  title: "Rails: GET /posts.json" },
  }.freeze

  VARIANTS = {
    "mono"  => "monoruby",
    "yjit"  => "CRuby+YJIT",
    "cruby" => "CRuby",
  }.freeze

  class Error < StandardError; end

  def self.log(msg) = $stderr.puts(msg)

  def self.which(cmd)
    return (File.executable?(cmd) ? File.expand_path(cmd) : nil) if cmd.include?("/")
    ENV.fetch("PATH", "").split(File::PATH_SEPARATOR).each do |dir|
      path = File.join(dir, cmd)
      return path if File.file?(path) && File.executable?(path)
    end
    nil
  end

  # Run a command and return [stdout, success?]; stderr is returned too so a
  # failure can be shown.
  def self.capture(env, *cmd, chdir: nil)
    opts = {}
    opts[:chdir] = chdir if chdir
    out, err, st = Open3.capture3(env, *cmd, **opts)
    [out, err, st.success?]
  rescue SystemCallError => e
    ["", e.message, false]
  end

  # A Ruby to measure: the command that starts it, and what it says about
  # itself.
  class Ruby
    attr_reader :id, :label, :cmd, :description, :family

    def initialize(id, cmd, family)
      @id = id
      @label = VARIANTS.fetch(id)
      @cmd = cmd
      @family = family # "mono" or "cruby": which Rails app copy it runs
    end

    def eval(code, env: {}, chdir: nil, args: [])
      out, err, ok = PumaBench.capture(PumaBench.clean_env.merge(env), *cmd, "-e", code, *args, chdir: chdir)
      [out.strip, err, ok]
    end

    def probe!
      out, err, ok = eval("print RUBY_DESCRIPTION")
      raise Error, "#{cmd.join(" ")} does not run: #{err.strip}" unless ok
      @description = out
    end

    def to_h = { "id" => id, "label" => label, "command" => cmd, "description" => description }
  end

  # The environment the servers start in: none of the runner's own Bundler
  # or Ruby settings leak into them.
  def self.clean_env
    keys = ENV.keys.select { |k| k.start_with?("BUNDLE_", "BUNDLER_") } +
      %w[RUBYOPT RUBYLIB GEM_HOME GEM_PATH RUBY_YJIT_ENABLE]
    keys.to_h { |k| [k, nil] }
  end

  # Locating monoruby, CRuby and wrk.
  class Tools
    attr_reader :monoruby, :cruby, :wrk, :problems, :notes

    def initialize(opts)
      @opts = opts
      @problems = []
      @notes = []
      find_monoruby
      find_cruby
      find_wrk
    end

    def rubies(wanted)
      list = []
      list << Ruby.new("mono", [@monoruby], "mono") if @monoruby && wanted.include?("mono")
      if @cruby
        list << Ruby.new("yjit", [@cruby, "--yjit"], "cruby") if @yjit && wanted.include?("yjit")
        list << Ruby.new("cruby", [@cruby], "cruby") if wanted.include?("cruby")
      end
      list
    end

    def yjit? = @yjit

    private

    def find_monoruby
      cand = @opts[:monoruby] || ENV["MONORUBY"]
      if cand
        @monoruby = PumaBench.which(cand)
        return @problems << "monoruby not found at #{cand.inspect}" unless @monoruby
      else
        @monoruby = PumaBench.which("monoruby") ||
          [File.join(REPO, "target", "release", "monoruby")].find { File.executable?(_1) }
        unless @monoruby
          return @problems << "monoruby not found: run `bin/install` (puts it on PATH), " \
                              "`cargo build --release`, or pass --monoruby PATH"
        end
      end
      desc, err, ok = PumaBench.capture(PumaBench.clean_env, @monoruby, "-e", "print RUBY_DESCRIPTION")
      return @problems << "#{@monoruby} does not run: #{err.strip}" unless ok
      @notes << "monoruby: #{@monoruby} (#{desc})"
      if @monoruby.include?("/target/debug/")
        @notes << "WARNING: #{@monoruby} is a debug build; measure a release build (`cargo build --release` or `bin/install`)"
      end
      root, = PumaBench.capture(PumaBench.clean_env, @monoruby, "-e",
                                'print File.dirname(RbConfig::CONFIG["rubyhdrdir"])')
      stamp = File.join(root.strip, "ext", ".build-stamp")
      profile = File.file?(stamp) ? File.foreach(stamp).first.to_s.strip : nil
      if profile && profile != "release"
        @notes << "WARNING: the extensions in #{File.dirname(stamp)} are a #{profile} build " \
                  "(a debug `cargo test` puts them there); run `bin/install` to put release ones back"
      end
    end

    def find_cruby
      cand = @opts[:ruby] || ENV["CRUBY"]
      if cand.nil?
        if RUBY_DESCRIPTION.include?("monoruby")
          return @problems << "this script is running on monoruby: run it with CRuby, or pass --ruby PATH"
        end
        cand = RbConfig.ruby
      end
      path = PumaBench.which(cand)
      return @problems << "CRuby not found at #{cand.inspect}" unless path
      # Resolve an rbenv/asdf shim to the executable itself, so the server's
      # pid is the Ruby process and the version cannot change with the cwd.
      real, err, ok = PumaBench.capture(PumaBench.clean_env, path, "-e", "print RbConfig.ruby")
      return @problems << "#{path} does not run: #{err.strip}" unless ok
      desc, = PumaBench.capture(PumaBench.clean_env, real, "-e", "print RUBY_DESCRIPTION")
      if desc.include?("monoruby")
        return @problems << "#{path} is monoruby; pass CRuby with --ruby PATH"
      end
      @cruby = real
      @notes << "CRuby: #{@cruby} (#{desc})"
      yj, = PumaBench.capture(PumaBench.clean_env, real, "--yjit", "-e",
                              "print(defined?(RubyVM::YJIT) && RubyVM::YJIT.enabled? ? 1 : 0)")
      @yjit = yj.strip == "1"
      @notes << "CRuby was built without YJIT: the CRuby+YJIT column is skipped " \
                "(rebuild CRuby with rustc on PATH to get it)" unless @yjit
    end

    def find_wrk
      @wrk = PumaBench.which(@opts[:wrk] || "wrk")
      unless @wrk
        hint = RUBY_PLATFORM.include?("darwin") ? "brew install wrk" : "sudo apt install wrk (Debian/Ubuntu), sudo dnf install wrk (Fedora)"
        return @problems << "wrk (the HTTP load generator) not found: #{hint}, or pass --wrk PATH"
      end
      out, err, = PumaBench.capture({}, @wrk, "-v")
      @wrk_version = (out + err)[/wrk \S+/] || "wrk"
      @notes << "wrk: #{@wrk} (#{@wrk_version})"
    end

    public

    attr_reader :wrk_version
  end

  # The gem command belonging to a Ruby: monoruby's is the install root's
  # bin/gem (it builds C extensions against monoruby's C API layer).
  def self.gem_command(ruby)
    code = 'g = File.expand_path("../bin/gem", RbConfig::CONFIG["rubyhdrdir"]); ' \
           'g = File.join(RbConfig::CONFIG["bindir"], "gem") unless File.file?(g); print g'
    gem, = ruby.eval(code)
    [*ruby.cmd.reject { _1 == "--yjit" }, gem]
  end

  def self.puma_bin(ruby, app_dir: nil)
    if app_dir
      env = { "BUNDLE_GEMFILE" => File.join(app_dir, "Gemfile") }
      # bundler/setup has to be loaded first so the bundle's puma is the one found
      out, err, ok = PumaBench.capture(clean_env.merge(env), *ruby.cmd, "-rbundler/setup", "-e",
                                       'print Gem.bin_path("puma", "puma")', chdir: app_dir)
      raise Error, "#{ruby.label}: cannot find puma in the bundle of #{app_dir}:\n#{err.strip}" unless ok
      out.strip
    else
      out, err, ok = ruby.eval('print Gem.bin_path("puma", "puma")')
      unless ok
        raise Error, "#{ruby.label}: puma is not installed (#{err.strip.lines.first&.strip}).\n" \
                     "  Run `benchmark/puma/bench.rb setup`, or: #{gem_command(ruby).join(" ")} install puma"
      end
      out
    end
  end

  def self.rails_app_dir(opts, family)
    opts[:"rails_#{family}"] || File.join(opts[:work], family == "mono" ? "blog-monoruby" : "blog-cruby")
  end

  def self.rails_app_ready?(dir)
    File.file?(File.join(dir, "Gemfile")) && File.file?(File.join(dir, "config.ru")) &&
      File.exist?(File.join(dir, "public", "assets"))
  end

  # ------------------------------------------------------------------ check --

  def self.check(opts)
    tools = Tools.new(opts)
    tools.notes.each { log("  #{_1}") }
    ok = tools.problems.empty?
    tools.problems.each { log("  MISSING: #{_1}") }
    tools.rubies(VARIANTS.keys).uniq { _1.family }.each do |r|
      r.probe!
      begin
        log("  #{r.label}: puma #{puma_bin(r)}")
      rescue Error => e
        log("  MISSING: #{e.message}")
        ok = false
      end
    end
    %w[mono cruby].each do |fam|
      dir = rails_app_dir(opts, fam)
      state = rails_app_ready?(dir) ? "ready" : "not set up (run `bench.rb setup`; the rails scenarios are skipped without it)"
      log("  Rails app for #{fam == "mono" ? "monoruby" : "CRuby"}: #{dir}: #{state}")
    end
    log(ok ? "OK" : "Some tools are missing (see above).")
    ok
  end

  # ------------------------------------------------------------------ setup --

  def self.setup(opts)
    tools = Tools.new(opts)
    tools.notes.each { log("  #{_1}") }
    unless tools.problems.empty?
      tools.problems.each { log("MISSING: #{_1}") }
      raise Error, "fix the above first"
    end
    rubies = tools.rubies(%w[mono cruby])
    rubies.each(&:probe!)
    rubies.each do |r|
      begin
        puma_bin(r)
        log("== #{r.label}: puma is installed")
      rescue Error
        cmd = [*gem_command(r), "install", "puma", "--no-document"]
        log("== #{r.label}: #{cmd.join(" ")}")
        system(clean_env, *cmd) or raise Error, "installing puma for #{r.label} failed"
      end
    end
    return if opts[:no_rails]

    unless File.file?(RAILS_SETUP)
      raise Error, "#{RAILS_SETUP} not found (is this a monoruby checkout?)"
    end
    rubies.each do |r|
      dir = rails_app_dir(opts, r.family)
      if rails_app_ready?(dir)
        log("== #{r.label}: Rails app #{dir} is ready")
        next
      end
      if File.exist?(dir)
        raise Error, "#{dir} exists but is not a finished app (no public/assets): remove it and run setup again"
      end
      FileUtils.mkdir_p(File.dirname(dir))
      log("== #{r.label}: generating the sample Rails app in #{dir} (this takes a few minutes)")
      env = clean_env.merge("MONORUBY" => r.cmd.first)
      system(env, "bash", RAILS_SETUP, dir) or raise Error, "samples/rails/setup.sh failed for #{r.label}"
      log("== #{r.label}: preparing #{dir} for production (db:prepare, assets:precompile)")
      penv = clean_env.merge("RAILS_ENV" => "production", "SECRET_KEY_BASE" => SecureRandom.hex(64),
                             "BUNDLE_GEMFILE" => File.join(dir, "Gemfile"))
      system(penv, *r.cmd, "bin/rails", "db:prepare", "assets:precompile", chdir: dir) or
        raise Error, "preparing #{dir} for production failed"
    end
    log("Setup done. Next: benchmark/puma/bench.rb run")
  end

  # -------------------------------------------------------------------- run --

  # One puma server under one Ruby, for one scenario.
  class Server
    attr_reader :ruby, :port, :pid, :log_path, :info

    def initialize(ruby, scenario, port, out_dir, opts)
      @ruby = ruby
      @scenario = scenario
      @port = port
      @opts = opts
      @log_path = File.join(out_dir, "server-#{scenario[:name]}-#{ruby.id}.log")
      @info = { "status" => "starting" }
    end

    def url = "http://127.0.0.1:#{@port}#{@scenario[:path]}"

    def start
      app = APPS.fetch(@scenario[:app])
      env = PumaBench.clean_env.merge(
        "RACK_ENV" => "production", "RAILS_ENV" => "production",
        "SECRET_KEY_BASE" => @opts[:secret_key_base],
      )
      if app[:rails]
        dir = PumaBench.rails_app_dir(@opts, @ruby.family)
        env["BUNDLE_GEMFILE"] = File.join(dir, "Gemfile")
        puma = PumaBench.puma_bin(@ruby, app_dir: dir)
        pre = ["-rbundler/setup"]
      else
        dir = HELLO_DIR
        puma = PumaBench.puma_bin(@ruby)
        pre = []
      end
      t = @scenario[:threads]
      cmd = [*@ruby.cmd, *pre, puma, "-C", PUMA_CONFIG, "-e", "production",
             "-b", "tcp://127.0.0.1:#{@port}", "-t", "#{t}:#{t}", "-w", @scenario[:workers].to_s, "config.ru"]
      @info["command"] = cmd.join(" ")
      @started_at = now
      @pid = Process.spawn(env, *cmd, chdir: dir, out: @log_path, err: %i[child out],
                                      in: File::NULL, pgroup: true)
    end

    def alive?
      return false unless @pid
      Process.waitpid(@pid, Process::WNOHANG).nil?
    rescue Errno::ECHILD
      false
    end

    # Wait for the first response. Returns true when the server answers.
    def wait_ready(timeout)
      deadline = now + timeout
      until now > deadline
        unless alive?
          fail!("exited during boot")
          return false
        end
        begin
          res = Net::HTTP.start("127.0.0.1", @port, open_timeout: 2, read_timeout: 30) { |h| h.get(@scenario[:path]) }
          @info["boot_s"] = (now - @started_at).round(2)
          @info["first_status"] = res.code.to_i
          @info["first_bytes"] = res.body.to_s.bytesize
          if res.code.to_i != 200
            PumaBench.log("    #{@ruby.label}: WARNING: first response is HTTP #{res.code} (see #{@log_path})")
          end
          @info["status"] = "ok"
          return true
        rescue SystemCallError, IOError, Net::OpenTimeout, Net::ReadTimeout, EOFError
          sleep 0.5
        end
      end
      fail!("did not answer within #{timeout} s")
      false
    end

    def fail!(why)
      @info["status"] = "failed"
      @info["error"] = why
      PumaBench.log("    #{@ruby.label}: server #{why}. Last lines of #{@log_path}:")
      (File.binread(@log_path).force_encoding(Encoding::UTF_8).scrub.lines.last(15) rescue []).each { PumaBench.log("      | #{_1.chomp}") }
      stop
    end

    def ok? = @info["status"] == "ok"

    def stop
      return unless @pid
      begin
        Process.kill("TERM", -@pid)
      rescue Errno::ESRCH, Errno::EPERM
      end
      deadline = now + 10
      while now < deadline
        break unless alive?
        sleep 0.1
      end
      begin
        Process.kill("KILL", -@pid) if alive?
      rescue Errno::ESRCH, Errno::EPERM
      end
      begin
        Process.waitpid(@pid)
      rescue Errno::ECHILD
      end
      @pid = nil
      # read once the server has exited: its stdout is a file, so the
      # banner may sit in a buffer until then
      @info["puma_version"] ||= (File.binread(@log_path)[/Puma version: (\S+)/, 1] rescue nil)
    end

    # The server and its workers.
    def pids
      return [] unless @pid
      all = [@pid]
      queue = [@pid]
      until queue.empty?
        out, = Open3.capture2("pgrep", "-P", queue.shift.to_s)
        kids = out.split.map(&:to_i)
        all.concat(kids)
        queue.concat(kids)
      end
      all
    rescue SystemCallError
      [@pid]
    end

    # [RSS, PSS] in KB, summed over the server and its workers. RSS counts a
    # page shared by forked workers once per process; PSS (Linux only, nil
    # elsewhere) splits it between them, so it is the fair total for a
    # cluster.
    def memory_kb
      ps = pids
      rss = ps.sum do |p|
        out, = Open3.capture2("ps", "-o", "rss=", "-p", p.to_s)
        out.strip.to_i
      end
      pss = ps.sum do |p|
        File.read("/proc/#{p}/smaps_rollup")[/^Pss:\s+(\d+)/, 1].to_i
      rescue SystemCallError
        return [rss, nil]
      end
      [rss, pss]
    end

    # [user, system] CPU seconds of the server and its workers (system is
    # nil where only a total is available).
    def cpu_seconds
      if File.directory?("/proc/self")
        tck = PumaBench.clock_ticks
        pids.inject([0.0, 0.0]) do |acc, p|
          stat = begin
            File.read("/proc/#{p}/stat")
          rescue SystemCallError
            next acc # exited in between
          end
          f = stat[(stat.rindex(")") + 2)..].split
          [acc[0] + f[11].to_f / tck, acc[1] + f[12].to_f / tck]
        end
      else
        total = pids.sum do |p|
          out, = Open3.capture2("ps", "-o", "time=", "-p", p.to_s)
          PumaBench.parse_ps_time(out.strip)
        end
        [total, nil]
      end
    end

    private

    def now = Process.clock_gettime(Process::CLOCK_MONOTONIC)
  end

  def self.clock_ticks
    @clock_ticks ||= begin
      out, = Open3.capture2("getconf", "CLK_TCK")
      v = out.to_i
      v.positive? ? v : 100
    rescue SystemCallError
      100
    end
  end

  # "1:02.34", "01:02:03" or "1-01:02:03" -> seconds
  def self.parse_ps_time(s)
    days = 0
    days, s = s.split("-", 2).then { |d, r| [d.to_i, r] } if s.include?("-")
    parts = s.split(":").map(&:to_f)
    secs = parts.reverse.each_with_index.sum { |v, i| v * (60**i) }
    days * 86_400 + secs
  end

  def self.parse_configs(list)
    list.map do |c|
      m = c.match(/\A(?:w(\d+))?t(\d+)\z/) or raise Error, "bad config #{c.inspect}: use tN (single mode, N threads) or wMtN (M workers × N threads)"
      { name: c, workers: m[1].to_i, threads: m[2].to_i }
    end
  end

  def self.port_free?(port)
    TCPServer.new("127.0.0.1", port).close
    true
  rescue SystemCallError
    false
  end

  def self.wrk(tools, threads:, connections:, duration:, url:, raw:)
    cmd = [tools.wrk, "-t#{threads}", "-c#{connections}", "-d#{duration}s", "--latency", "-s", WRK_SCRIPT, url]
    out, err, st = Open3.capture3(*cmd)
    File.write(raw, "$ #{cmd.join(" ")}\n#{out}#{err}") if raw
    json = out[/^@@WRKJSON (.*)$/, 1]
    raise Error, "wrk failed (#{cmd.join(" ")}):\n#{err}#{out}" unless st.success? && json
    r = JSON.parse(json)
    r["rps"] = r["requests"] / (r["duration_us"] / 1e6)
    r
  end

  def self.machine_info
    cpu = if File.file?("/proc/cpuinfo")
            File.read("/proc/cpuinfo")[/^model name\s*:\s*(.*)$/, 1]
          else
            Open3.capture2("sysctl", "-n", "machdep.cpu.brand_string").first.strip rescue nil
          end
    mem = if File.file?("/proc/meminfo")
            File.read("/proc/meminfo")[/MemTotal:\s*(\d+)/, 1].to_i * 1024
          else
            Open3.capture2("sysctl", "-n", "hw.memsize").first.to_i rescue nil
          end
    {
      "cpu" => cpu, "cores" => Etc.nprocessors,
      "memory_gb" => mem && (mem / 1024.0**3).round(1),
      "os" => (Open3.capture2("uname", "-srm").first.strip rescue RUBY_PLATFORM),
      "hostname" => Socket.gethostname,
    }
  rescue StandardError
    { "cores" => Etc.nprocessors }
  end

  def self.run(opts)
    tools = Tools.new(opts)
    tools.notes.each { log("  #{_1}") }
    unless tools.problems.empty?
      tools.problems.each { log("MISSING: #{_1}") }
      raise Error, "cannot run: install the missing tools above (`bench.rb check` lists them)"
    end
    if opts[:rubies].include?("yjit") && !tools.yjit?
      log("  (CRuby+YJIT skipped: no YJIT in #{tools.cruby})")
    end
    rubies = tools.rubies(opts[:rubies])
    raise Error, "no Ruby to measure" if rubies.empty?
    rubies.each(&:probe!)

    apps = opts[:apps].map do |a|
      APPS.key?(a) or raise Error, "unknown app #{a.inspect} (#{APPS.keys.join(", ")})"
      a
    end
    rails_missing = rubies.map(&:family).uniq.reject { rails_app_ready?(rails_app_dir(opts, _1)) }
    if apps.any? { APPS[_1][:rails] } && !rails_missing.empty?
      dirs = rails_missing.map { rails_app_dir(opts, _1) }.join(", ")
      raise Error, "the Rails app is not set up (#{dirs}): run `benchmark/puma/bench.rb setup` first" if opts[:apps_given]
      log("  NOTE: skipping the Rails scenarios: #{dirs} not set up (run `benchmark/puma/bench.rb setup`)")
      apps = apps.reject { APPS[_1][:rails] }
    end
    configs = parse_configs(opts[:configs])
    scenarios = apps.flat_map do |a|
      cfgs = APPS[a][:rails] && a == "rails_json" && !opts[:configs_given] ? configs.first(1) : configs
      cfgs.map { |c| c.merge(app: a, path: APPS[a][:path], name: "#{a}-#{c[:name]}") }
    end

    # Check every puma before spending any time.
    rubies.each { puma_bin(_1) } if apps.include?("hello")

    per_run = opts[:duration] * (opts[:latency_run] ? 2 : 1)
    est = scenarios.size * rubies.size * (opts[:warmup] + opts[:rounds] * per_run)
    log("Measuring #{scenarios.size} scenario(s) × #{rubies.size} Ruby(s): about #{(est / 60.0).ceil} min plus boot time.")

    out_dir = opts[:out] || File.join(HERE, "results", Time.now.strftime("%Y%m%d-%H%M%S"))
    raw_dir = File.join(out_dir, "raw")
    FileUtils.mkdir_p(raw_dir)
    opts[:secret_key_base] = SecureRandom.hex(64)

    results = {
      "format" => 1,
      "started_at" => Time.now.iso8601,
      "machine" => machine_info,
      "tools" => { "wrk" => tools.wrk_version },
      "rubies" => rubies.map(&:to_h),
      "settings" => {
        "rounds" => opts[:rounds], "duration_s" => opts[:duration], "warmup_s" => opts[:warmup],
        "connections" => opts[:connections], "wrk_threads" => opts[:wrk_threads],
        "latency_run" => opts[:latency_run],
      },
      "notes" => tools.notes,
      "scenarios" => [],
    }
    save = lambda do
      results["finished_at"] = Time.now.iso8601
      File.write(File.join(out_dir, "results.json"), JSON.pretty_generate(results))
      File.write(File.join(out_dir, "report.html"), Report.html(results))
    end

    servers = []
    interrupted = false
    %w[INT TERM].each do |sig|
      trap(sig) do
        interrupted = true
        raise Interrupt
      end
    end

    begin
      scenarios.each_with_index do |sc, si|
        log("[#{si + 1}/#{scenarios.size}] #{sc[:name]}: #{APPS[sc[:app]][:title]}, " \
            "#{sc[:workers].zero? ? "single mode" : "#{sc[:workers]} workers"} × #{sc[:threads]} thread(s)")
        entry = {
          "name" => sc[:name], "app" => sc[:app], "path" => sc[:path], "config" => sc[:name].split("-").last,
          "threads" => sc[:threads], "workers" => sc[:workers], "servers" => {}, "runs" => {},
        }
        results["scenarios"] << entry
        servers = rubies.each_with_index.map do |r, i|
          port = opts[:port] + i
          raise Error, "port #{port} is in use: stop what uses it, or pass --port" unless port_free?(port)
          Server.new(r, sc, port, raw_dir, opts)
        end
        servers.each do |s|
          s.start
        rescue Error => e
          s.fail!(e.message)
        end
        servers.each do |s|
          next unless s.info["status"] == "starting"
          s.wait_ready(opts[:boot_timeout]) and
            log("    #{s.ruby.label}: up in #{s.info["boot_s"]} s (HTTP #{s.info["first_status"]}, #{s.info["first_bytes"]} bytes)")
        end
        servers.each { entry["servers"][_1.ruby.id] = _1.info }
        live = servers.select(&:ok?)
        live.each do |s|
          entry["runs"][s.ruby.id] = { "load" => [], "latency" => [], "rss_kb" => [] }
          next if opts[:warmup].zero?
          wrk(tools, threads: opts[:wrk_threads], connections: opts[:connections], duration: opts[:warmup],
                     url: s.url, raw: File.join(raw_dir, "#{sc[:name]}-#{s.ruby.id}-warmup.txt"))
        end
        log("    warmed up") unless live.empty? || opts[:warmup].zero?
        log("    no server came up: skipping this scenario") if live.empty?
        (live.empty? ? 0 : opts[:rounds]).times do |n|
          live.each do |s|
            next unless s.alive?
            run = entry["runs"][s.ruby.id]
            c0 = s.cpu_seconds
            r = wrk(tools, threads: opts[:wrk_threads], connections: opts[:connections], duration: opts[:duration],
                           url: s.url, raw: File.join(raw_dir, "#{sc[:name]}-#{s.ruby.id}-c#{opts[:connections]}-#{n + 1}.txt"))
            c1 = s.cpu_seconds
            r["cpu_user_s"] = c1[0] - c0[0]
            r["cpu_sys_s"] = c1[1] && c1[1] - c0[1]
            run["load"] << r
            if opts[:latency_run]
              run["latency"] << wrk(tools, threads: 1, connections: 1, duration: opts[:duration], url: s.url,
                                           raw: File.join(raw_dir, "#{sc[:name]}-#{s.ruby.id}-c1-#{n + 1}.txt"))
            end
            rss, pss = s.memory_kb
            run["rss_kb"] << rss
            (run["pss_kb"] ||= []) << pss if pss
          end
          line = live.map do |s|
            l = entry["runs"][s.ruby.id]["load"].last
            "#{s.ruby.label} #{l ? l["rps"].round : "-"}"
          end
          log("    round #{n + 1}/#{opts[:rounds]}: #{line.join(", ")} req/s")
        end
        live.each do |s|
          next if s.alive?
          s.info["status"] = "failed"
          s.info["error"] = "exited during the measurement"
          log("    #{s.ruby.label}: server exited during the measurement (see #{s.log_path})")
        end
        servers.each(&:stop)
        servers = []
        save.call
      end
    rescue Interrupt
      log("Interrupted: writing the report for what was measured so far.")
    ensure
      servers.each(&:stop)
    end
    results["interrupted"] = true if interrupted
    save.call
    report = File.join(out_dir, "report.html")
    log("Report: #{report}")
    log("Data:   #{File.join(out_dir, "results.json")} (raw wrk output and server logs in #{raw_dir})")
    open_in_browser(report) if opts[:open]
    report
  end

  def self.open_in_browser(path)
    opener = RUBY_PLATFORM.include?("darwin") ? "open" : "xdg-open"
    system(opener, path, out: File::NULL, err: File::NULL) or log("(could not run #{opener}; open the file yourself)")
  end

  def self.report(dir)
    json = File.join(dir, "results.json")
    raise Error, "#{json} not found" unless File.file?(json)
    out = File.join(dir, "report.html")
    File.write(out, Report.html(JSON.parse(File.read(json))))
    log("Report: #{out}")
  end

  def self.main(argv)
    opts = {
      work: File.join(HERE, "work"),
      rubies: %w[mono yjit cruby],
      apps: %w[hello rails rails_json],
      configs: %w[t1 t3 w2t3],
      rounds: 5, duration: 10, warmup: 20, connections: 16, wrk_threads: 2,
      latency_run: true, port: 9201, boot_timeout: 300,
    }
    parser = OptionParser.new do |o|
      o.banner = <<~USAGE
        Usage: benchmark/puma/bench.rb COMMAND [options]

        Commands:
          check          show what is installed and what is missing
          setup          install puma for monoruby and CRuby, generate the Rails apps
          run            measure and write results/<time>/report.html (the default)
          report DIR     rebuild DIR/report.html from DIR/results.json

        Options:
      USAGE
      o.on("--monoruby PATH", "monoruby to measure (default: monoruby on PATH, then target/release/monoruby)") { opts[:monoruby] = _1 }
      o.on("--ruby PATH", "CRuby to measure (default: the ruby running this script)") { opts[:ruby] = _1 }
      o.on("--wrk PATH", "wrk executable (default: wrk on PATH)") { opts[:wrk] = _1 }
      o.on("--rubies LIST", Array, "which to measure: mono,yjit,cruby (default: all)") { opts[:rubies] = _1 }
      o.on("--apps LIST", Array, "hello,rails,rails_json (default: all; rails needs `setup`)") do
        opts[:apps] = _1
        opts[:apps_given] = true
      end
      o.on("--configs LIST", Array, "puma modes: tN = N threads, wMtN = M workers × N threads (default: t1,t3,w2t3)") do
        opts[:configs] = _1
        opts[:configs_given] = true
      end
      o.on("--rounds N", Integer, "measurement rounds, interleaved across the Rubies (default: 5)") { opts[:rounds] = _1 }
      o.on("--duration SEC", Integer, "length of each wrk run (default: 10)") { opts[:duration] = _1 }
      o.on("--warmup SEC", Integer, "warm-up load per server before measuring (default: 20)") { opts[:warmup] = _1 }
      o.on("--connections N", Integer, "connections of the throughput run (default: 16)") { opts[:connections] = _1 }
      o.on("--wrk-threads N", Integer, "wrk threads of the throughput run (default: 2)") { opts[:wrk_threads] = _1 }
      o.on("--[no-]latency-run", "also run 1 connection for unloaded latency (default: on)") { opts[:latency_run] = _1 }
      o.on("--quick", "a short run: 3 rounds of 5 s, 5 s warm-up") do
        opts[:rounds] = 3
        opts[:duration] = 5
        opts[:warmup] = 5
      end
      o.on("--port N", Integer, "first port; one per Ruby (default: 9201)") { opts[:port] = _1 }
      o.on("--boot-timeout SEC", Integer, "how long a server may take to answer (default: 300)") { opts[:boot_timeout] = _1 }
      o.on("--work DIR", "where setup puts the Rails apps (default: benchmark/puma/work)") { opts[:work] = File.expand_path(_1) }
      o.on("--rails-mono DIR", "Rails app for monoruby (default: WORK/blog-monoruby)") { opts[:rails_mono] = File.expand_path(_1) }
      o.on("--rails-cruby DIR", "Rails app for CRuby (default: WORK/blog-cruby)") { opts[:rails_cruby] = File.expand_path(_1) }
      o.on("--no-rails", "setup: install puma only") { opts[:no_rails] = true }
      o.on("--out DIR", "run: where to write the results (default: benchmark/puma/results/<time>)") { opts[:out] = File.expand_path(_1) }
      o.on("--open", "run: open the report in a browser at the end") { opts[:open] = true }
      o.on("-h", "--help") do
        puts o
        exit
      end
    end
    args = parser.parse(argv)
    cmd = args.shift || "run"
    unknown = opts[:rubies] - VARIANTS.keys
    raise Error, "unknown --rubies #{unknown.join(",")} (mono, yjit, cruby)" unless unknown.empty?
    raise Error, "--rounds must be at least 1" if opts[:rounds] < 1
    case cmd
    when "check" then exit(check(opts) ? 0 : 1)
    when "setup" then setup(opts)
    when "run" then run(opts)
    when "report"
      dir = args.shift or raise Error, "usage: bench.rb report DIR"
      report(dir)
    else
      raise Error, "unknown command #{cmd.inspect} (check, setup, run, report)"
    end
  rescue Error, OptionParser::ParseError => e
    log("error: #{e.message}")
    exit 1
  end
end

PumaBench.main(ARGV) if $PROGRAM_NAME == __FILE__
