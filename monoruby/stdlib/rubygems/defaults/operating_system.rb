# frozen_string_literal: true

# monoruby's rubygems defaults. rubygems requires this file (by name,
# from `$LOAD_PATH`) right after its own `rubygems/defaults.rb`; the
# install's stub tree pins this copy ahead of any the host CRuby's
# packager shipped.
#
# The gems monoruby installs go to a gem home of its own, never the host
# CRuby's. A C extension built by `gem install` on monoruby is linked
# against monoruby's C API layer (doc/c_api.md) and can only be loaded by
# monoruby, while rubygems keys a built extension on
# `extensions/<platform>/<api version>/<gem>` alone — the same path for
# both interpreters. Sharing the gem home would have each install
# overwrite the other's build. The host's gem directories stay on
# `Gem.path` for reading, as before: through `GEM_PATH`, and through
# `default_path` below when a program clears `GEM_PATH`.
module Gem
  ##
  # Where `gem install` puts gems: `~/.monoruby/gems/<api version>`, next
  # to monoruby's other per-user state. `GEM_HOME` overrides it.
  def self.default_dir
    @default_dir ||= File.join(
      Gem.user_home, ".monoruby", "gems", RbConfig::CONFIG["ruby_version"]
    )
  end

  class BasicSpecification
    alias_method :__monoruby_rubygems_extension_dir, :extension_dir

    # A static host CRuby stores its extensions under <api>-static.
    # RubyGems must see its build marker before the host_extension hook
    # can rebuild the extension for monoruby. Keep explicit locations
    # and monoruby's own installation directory unchanged.
    def extension_dir
      return @extension_dir if @extension_dir
      dir = __monoruby_rubygems_extension_dir
      return dir unless loaded_from && have_extensions? && !default_gem?
      return dir if File.file?(File.join(dir, "gem.build_complete"))
      return dir unless File.basename(extensions_dir) == Gem.ruby_api_version

      static = File.join("#{File.dirname(dir)}-static", full_name)
      return dir unless File.file?(File.join(static, "gem.build_complete"))
      # Gem::Installer removes the gem tree before asking where to build.
      return dir unless File.directory?(full_gem_path) && File.file?(loaded_from)
      return dir if File.identical?(base_dir, Gem.default_dir)
      host = ENV["MONORUBY_HOST_GEM_PATH"].to_s.split(File::PATH_SEPARATOR)
      return dir unless host.any? { |path| File.identical?(path, base_dir) }

      @extension_dir = static
    end
  end

  ##
  # The default gems (bundler, json, ...) keep coming from the host CRuby
  # the runtime probe found, when there is one: its
  # `specifications/default` is what `Gem::Specification` enumerates
  # them from. (`MONORUBY_HOST_RUBYLIBPREFIX` is set by `Globals::new`
  # from `GEM_PATH`; see builtins/startup.rb.) Without one — `GEM_PATH`
  # naming a project-local gem directory or a CI cache, or no host CRuby
  # at all — they come from the copy the install root ships
  # (`<root>/default_gems`, the vendored CRuby's, installed by build.rs),
  # so they are known whatever `GEM_PATH` says, as on CRuby (#2330).
  def self.default_specifications_dir
    @default_specifications_dir ||= begin
      host = ENV["MONORUBY_HOST_RUBYLIBPREFIX"]
      dir = host && !host.empty? &&
        File.join(host, "gems", RbConfig::CONFIG["ruby_version"], "specifications", "default")
      if dir && File.directory?(dir)
        dir
      else
        # This file is `<root>/{stub,lib}/rubygems/defaults/operating_system.rb`.
        File.expand_path("../../../default_gems/specifications/default", __dir__)
      end
    end
  end

  ##
  # The default gems' stubs carry the directory their gems live in, and
  # rubygems takes it to be `Gem.default_dir`: on CRuby that is where
  # `specifications/default` is. Here `default_dir` is monoruby's own gem
  # home and the specifications are the host CRuby's or the install
  # root's, so the stubs would point into the gem home, where no default
  # gem is. A full `Gem::Specification` takes its `base_dir` from the
  # file it was loaded from (two levels above `specifications/default`)
  # and is right; Bundler's `StubSpecification` keeps the stub's, so under
  # Bundler `Gem.bin_path("erb", "erb")` named a missing file and a
  # binstub of a default gem's executable raised LoadError (#2382). Give
  # the stubs the directory their specifications are in.
  class Specification
    def self.default_stubs(pattern = "*.gemspec")
      base_dir = File.dirname(File.dirname(Gem.default_specifications_dir))
      gems_dir = File.join base_dir, "gems"
      gemspec_stubs_in(Gem.default_specifications_dir, pattern) do |path|
        Gem::StubSpecification.default_gemspec_stub(path, base_dir, gems_dir)
      end
    end
  end

  class << self
    alias_method :__monoruby_rubygems_default_path, :default_path
  end

  ##
  # rubygems' own default path, then the host CRuby's gem directories:
  # the `GEM_PATH` monoruby started with (`MONORUBY_HOST_GEM_PATH`, set by
  # `Globals::new` from the runtime probe or the caller's `GEM_PATH`).
  # `Gem.path` falls back to this when `GEM_PATH` is unset, and a program
  # may unset it itself — ruby-bench's harness does, then has the host's
  # `bundle install` put the gems in the host's gem home. Before
  # `default_dir` moved to monoruby's own home that was the host's
  # directory, so the fallback found them; now this has to.
  def self.default_path
    host = ENV["MONORUBY_HOST_GEM_PATH"].to_s.split(File::PATH_SEPARATOR)
    (__monoruby_rubygems_default_path + host.reject(&:empty?)).uniq
  end

  class << self
    alias_method :__monoruby_rubygems_load_path_insert_index, :load_path_insert_index
  end

  ##
  # Where activated gems' paths go in `$LOAD_PATH`, and the end of the
  # prefix whose files beat a default gem in `Kernel#require` ("-I beats a
  # default gem"). rubygems takes the first entry tagged
  # `@gem_prelude_index` (sitelibdir). On CRuby everything before it came
  # from `-I` / `RUBYLIB`, and the stdlib (rubylibdir) sits after it.
  # monoruby's own `lib/`, `lib/<arch>` and `ext/` stand where rubylibdir
  # stands, but come first (ahead of the host's site_ruby, which can hold
  # a `gem update --system`'s rubygems) and untagged (ruby/spec wants
  # nothing before sitelibdir tagged). Counting them as `-I` dirs made
  # `require "json"` load the vendored `json.rb` without activating the
  # json gem a dependency (activesupport's `json >= 0`) asked for. The
  # next `require "json/ext/parser"` then activated json 3.x and took its
  # `parser.so` / `generator.so`, mixing two versions. So the index is
  # the first of monoruby's own directories, as rubylibdir's is on CRuby.
  def self.load_path_insert_index
    index = __monoruby_rubygems_load_path_insert_index
    # This file is `<root>/{stub,lib}/rubygems/defaults/operating_system.rb`.
    root = File.expand_path("../../..", __dir__)
    own = [
      File.join(root, "lib"),
      File.join(root, "lib", RbConfig::CONFIG["arch"]),
      File.join(root, "ext"),
    ]
    own_index = $LOAD_PATH.index { |path| own.include?(File.expand_path(path)) }
    own_index && own_index < index ? own_index : index
  end

  # A gem that carries a C extension is often published several times
  # per version: the source (`ruby` platform), whose extension is compiled
  # at install time, and one variant per platform with the extension
  # already compiled — for CRuby, against CRuby's ABI. `Gem.platforms`
  # here is CRuby's (`ruby` and the local platform: the host's gems are
  # read with it), so rubygems and Bundler would take the precompiled
  # variant as the better match, and monoruby cannot load its `.so`: the
  # extension has to be built against monoruby's C API layer, from the
  # source variant. So on monoruby the source variant wins over such a
  # variant of the same version wherever both are on offer (#2584).
  #
  # It is a preference among what is on offer and not
  # `Gem.platforms = ["ruby"]` (TruffleRuby's setting): that would hide
  # every platform-specific gem the host has installed, the usable ones
  # among them. A variant with no source sibling is still chosen, and so
  # is one that carries an executable or a library independent of the
  # Ruby that loads it (thruster, tailwindcss-ruby, sass-embedded,
  # libv8-node, ...), whose source variant is an empty shell or a build
  # from scratch.
  class Platform
    ##
    # The gems whose precompiled variant stays the one to take: monoruby
    # loads its own stand-in in place of the gem's extension (`gem/ffi_c.rb`,
    # `gem/nokogiri/`, `gem/prism/`, `gem/sqlite3/`), so the precompiled
    # `.so` is never opened and nothing needs compiling.
    # `MONORUBY_BINARY_GEMS` (names separated by commas or spaces) adds
    # to it.
    REUSE_AS_BINARY_ON_MONORUBY = (
      %w[ffi nokogiri prism sqlite3] +
      ENV["MONORUBY_BINARY_GEMS"].to_s.split(/[\s,]+/).reject(&:empty?)
    ).uniq.freeze

    ##
    # Whether +spec+ declares an upper bound on the Ruby version. That is
    # what tells a variant with extensions compiled for CRuby from one
    # that only wraps a binary: an extension is compiled once per CRuby
    # ABI, so the tools that package them (rake-compiler, rb-sys) restrict
    # the gem to the versions it carries (`>= 3.2, < 4.1.dev`), and a
    # binary wrapper has no reason to.
    def self.monoruby_bound_to_cruby_abi?(spec) # :nodoc:
      # Bundler's locked spec holds the real one; an installed gem's stub
      # does not carry the requirement, its full specification does.
      spec = spec.materialization || spec if spec.respond_to?(:materialization)
      spec = spec.to_spec if !spec.respond_to?(:required_ruby_version) && spec.respond_to?(:to_spec)
      return false unless spec.respond_to?(:required_ruby_version)
      requirement = spec.required_ruby_version
      return false unless requirement.respond_to?(:requirements)
      requirement.requirements.any? { |op, _| op == "<" || op == "<=" || op == "~>" || op == "=" }
    end

    ##
    # Whether +spec+ (anything with `name`, `platform` and
    # `required_ruby_version`) is a platform-specific variant that gives
    # way to its source sibling.
    def self.monoruby_yields_to_source?(spec) # :nodoc:
      platform = spec.platform
      return false if platform.nil? || platform == Gem::Platform::RUBY
      return false if REUSE_AS_BINARY_ON_MONORUBY.include?(spec.name)
      # A `.gem` file named on the command line is what was asked for.
      return false if spec.respond_to?(:source) && Gem::Source::SpecificFile === spec.source
      monoruby_bound_to_cruby_abi?(spec)
    end

    ##
    # +specs+ without the precompiled variants whose source variant (same
    # name, same version) is in +specs+ too.
    def self.monoruby_prefer_source(specs) # :nodoc:
      sources = nil
      specs.each do |spec|
        platform = spec.platform
        next unless platform.nil? || platform == Gem::Platform::RUBY
        (sources ||= {})[[spec.name, spec.version]] = true
      end
      return specs unless sources
      specs.reject do |spec|
        sources[[spec.name, spec.version]] && monoruby_yields_to_source?(spec)
      end
    end

    ##
    # +specs+ (variants of one gem version, best platform match first)
    # with the precompiled variants moved behind the source variant.
    def self.monoruby_source_first(specs) # :nodoc:
      return specs if specs.size < 2
      sources, others = specs.partition do |spec|
        platform = spec.platform
        platform.nil? || platform == Gem::Platform::RUBY
      end
      return specs if sources.empty? || others.empty?
      yielding, staying = others.partition { |spec| monoruby_yields_to_source?(spec) }
      return specs if yielding.empty?
      staying + sources + yielding
    end
  end

  ##
  # Bundler's choice among the variants of a gem that a lockfile holds.
  # `Bundler::MatchPlatform.select_best_local_platform_match` answers them
  # in the order `sort_best_platform_match` puts them in, and the first
  # that is not missing is the one installed (`bundle install`) or
  # activated (`Bundler.setup`). With the source variant first it is that
  # one, and where it is not installed (a bundle the host CRuby installed)
  # the platform-specific variant still is.
  #
  # `sort_and_filter_best_platform_match` sorts with the same method, for
  # another question: which variants the resolver takes, and so what goes
  # into the lockfile. That stays rubygems' own answer, so that monoruby
  # writes the lockfile CRuby writes.
  module MonorubySourceFirst # :nodoc:
    def sort_best_platform_match(matching, platform)
      sorted = super
      return sorted if Thread.current[:__monoruby_filtering_platforms]
      monoruby_source_first(sorted)
    end

    def sort_and_filter_best_platform_match(matching, platform)
      outer = Thread.current[:__monoruby_filtering_platforms]
      Thread.current[:__monoruby_filtering_platforms] = true
      super
    ensure
      Thread.current[:__monoruby_filtering_platforms] = outer
    end
  end
  private_constant :MonorubySourceFirst
  # A `prepend`, since Bundler defines the two methods again where the
  # rubygems it runs on is too old to have them.
  Platform.singleton_class.prepend MonorubySourceFirst

  class << Specification
    alias_method :__monoruby_rubygems_resort!, :_resort!

    ##
    # The order installed gems are tried in: among the variants of one
    # version rubygems puts the platform-specific ones first. With the
    # source variant installed in monoruby's gem home and the precompiled
    # one in the host's, that would activate the one monoruby cannot
    # load, so the source variant moves ahead of it here too.
    def _resort!(specs) # :nodoc:
      __monoruby_rubygems_resort!(specs)
      first = 0
      while first < specs.size
        head = specs[first]
        last = first + 1
        last += 1 while last < specs.size && specs[last].name == head.name &&
                        specs[last].version == head.version
        if last - first > 1
          run = specs[first...last]
          ordered = Gem::Platform.monoruby_source_first(run)
          specs[first...last] = ordered unless ordered.equal?(run)
        end
        first = last
      end
      specs
    end
  end

  ##
  # `--user-install` is kept apart from CRuby's user gems for the same
  # reason: `monoruby` in place of the engine name (`ruby`).
  def self.user_dir
    gem_dir = File.join(Gem.user_home, ".gem")
    gem_dir = File.join(Gem.data_home, "gem") unless File.exist?(gem_dir)
    File.join(gem_dir, "monoruby", RbConfig::CONFIG["ruby_version"])
  end
end
