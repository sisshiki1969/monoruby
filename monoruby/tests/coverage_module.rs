//! `Coverage` (doc/coverage.md): a body compiled while coverage is set
//! up carries counter instructions, so the counts must come out the
//! same from the interpreter and from compiled code. The code measured
//! is compiled by an `eval` with a path (`eval: true`), or written to a
//! file and loaded, so it is compiled after `Coverage.setup` on both
//! sides; the loops and calls are long enough for the JIT to compile
//! them under the test harness.

extern crate monoruby;
use monoruby::tests::*;

#[test]
fn coverage_lines_and_methods_in_compiled_code() {
    run_test(
        r##"
        require "coverage"
        Coverage.start(lines: true, methods: true, eval: true)
        eval(<<~RUBY, nil, "cov_lines.rb", 1)
          class CovLines
            def add(x)
              x + 1
            end
            def loop_sum(n)
              i = 0
              s = 0
              while i < n
                s += add(i)
                i += 1
              end
              s
            end
            def never
              :never
            end
          end
          o = CovLines.new
          3.times { o.loop_sum(500) }
          500.times do |j|
            if j.even?
              o.add(j)
            else
              o.add(-j)
            end
          end
        RUBY
        r = Coverage.result["cov_lines.rb"]
        [r[:lines], r[:methods].map { |k, v| [k[0].name, *k[1..], v] }.sort_by(&:inspect)]
        "##,
    );
}

#[test]
fn coverage_legacy_form_and_files() {
    run_test(
        r##"
        require "coverage"
        require "tmpdir"
        path = File.join(Dir.tmpdir, "monoruby_cov_legacy_#{$$}.rb")
        File.write(path, "a = 1\nb = 2\n\nif a == 1\n  c = 3\nend\n300.times { b += 1 }\nb")
        Coverage.start
        load path
        r = Coverage.peek_result[path]
        res = [Coverage.running?, Coverage.state, r, r.frozen?, Coverage.peek_result.frozen?]
        res << Coverage.result[path] << Coverage.state
        File.delete(path)
        res
        "##,
    );
}

#[test]
fn coverage_suspend_resume_and_clear() {
    run_test(
        r##"
        require "coverage"
        res = []
        Coverage.setup(lines: true, eval: true)
        res << Coverage.state
        code = "def cov_step(n)\n  i = 0\n  while i < n\n    i += 1\n  end\nend\n"
        eval(code, nil, "cov_sr.rb", 1)
        cov_step(200)
        res << Coverage.peek_result["cov_sr.rb"][:lines]
        Coverage.resume
        cov_step(200)
        res << Coverage.peek_result["cov_sr.rb"][:lines]
        Coverage.suspend
        cov_step(200)
        res << Coverage.peek_result["cov_sr.rb"][:lines]
        Coverage.resume
        cov_step(300)
        res << Coverage.result(stop: false, clear: true)["cov_sr.rb"][:lines]
        cov_step(5)
        res << Coverage.result["cov_sr.rb"][:lines] << Coverage.state
        res
        "##,
    );
}

#[test]
fn coverage_define_method() {
    run_test(
        r##"
        require "coverage"
        Coverage.start(methods: true, eval: true)
        eval(<<~RUBY, nil, "cov_bm.rb", 1)
          class CovBm
            define_method(:dm) { |x| x * 2 }
            pr = proc { 1 }
            define_method(:dp, &pr)
          end
          o = CovBm.new
          400.times { |i| o.dm(i) }
          o.dp
        RUBY
        Coverage.result["cov_bm.rb"][:methods].map { |k, v| [k[0].inspect, *k[1..], v] }.sort_by(&:inspect)
        "##,
    );
}

#[test]
fn coverage_eval_entries() {
    run_test(
        r##"
        require "coverage"
        Coverage.start(lines: true, eval: true)
        eval("x = 1\ny = 2\n", nil, "cov_ev.rb", 3)
        eval("z = 3\n", nil, "cov_ev.rb", 1)
        eval("w = 4")
        r = Coverage.result
        [r["cov_ev.rb"], r.keys.grep(/\A\(eval at /).map { |k| r[k] }]
        "##,
    );
}

#[test]
fn coverage_errors_and_supported() {
    run_test_once(
        r##"
        require "coverage"
        res = []
        [-> { Coverage.resume }, -> { Coverage.suspend }, -> { Coverage.result }, -> { Coverage.peek_result },
         -> { Coverage.setup(lines: true, oneshot_lines: true) }, -> { Coverage.setup(1) },
         -> { Coverage.supported?("lines") }].each do |l|
          l.call
        rescue => e
          res << [e.class, e.message]
        end
        Coverage.setup
        [-> { Coverage.setup }, -> { Coverage.suspend }].each do |l|
          l.call
        rescue => e
          res << [e.class, e.message]
        end
        Coverage.resume
        begin
          Coverage.resume
        rescue => e
          res << [e.class, e.message]
        end
        Coverage.result
        res << Coverage.supported?(:lines) << Coverage.supported?(:methods) << Coverage.supported?(:eval)
        res << Coverage.supported?(:foo)
        res
        "##,
    );
}

#[test]
fn coverage_line_stub() {
    run_test(
        r##"
        require "coverage"
        require "tmpdir"
        path = File.join(Dir.tmpdir, "monoruby_cov_stub_#{$$}.rb")
        File.write(path, "# c\n\nx = 1\ndef never\n  :never\nend\nif false\n  x = 2\nend\n3.times do\n  x += 1\nend\n@iv\n[1, :a]\ny = 2")
        r = Coverage.line_stub(path)
        File.delete(path)
        r
        "##,
    );
}

#[test]
fn tracepoint_line_in_ensure_and_literal_conditions() {
    // The exception-path copy of an `ensure` body no longer takes the
    // `:line` of the copy on the normal path; an `if` on a literal
    // compiles only the arm it takes.
    run_test(
        r##"
        def tp_ens
          x = 1
          begin
            [].size
          ensure
            x = 2
          end
          if false
            x = 3
          end
          if true
            x = 4
          else
            x = 5
          end
          @iv
          x
        end
        lines = []
        tp = TracePoint.new(:line) { |t| lines << t.lineno - __LINE__ if t.method_id == :tp_ens }
        tp.enable { tp_ens }
        lines
        "##,
    );
}
