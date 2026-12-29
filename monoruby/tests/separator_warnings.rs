extern crate monoruby;
use monoruby::tests::*;

// The deprecation warnings of `$;`, `$,`, `$/`, `$\` and `$=` name the line
// that assigned, split, joined or printed (#3240). The programs go through
// `eval` with a file name, so the text is the same on both.

const PRELUDE: &str = r##"
    require "stringio"
    def warnings(src)
      saved = [$stderr, $stdout, Warning[:deprecated], $;, $,, $/, $\]
      $stderr = err = StringIO.new
      $stdout = StringIO.new
      Warning[:deprecated] = true
      begin
        eval(src, TOPLEVEL_BINDING, "sep.rb", 1)
      rescue StandardError => e
        err.puts "#{e.class}: #{e.message}"
      end
      err.string
    ensure
      Warning[:deprecated] = false
      $; = saved[3]; $, = saved[4]; $/ = saved[5]; $\ = saved[6]
      Warning[:deprecated] = saved[2]
      $stderr = saved[0]; $stdout = saved[1]
    end
"##;

#[test]
fn separator_assignment_names_its_line() {
    run_test_with_prelude(
        r##"
        [
          warnings("\n$; = 'b'\n$, = '-'\n$/ = 'x'\n$\\ = 'y'\n$; = $, = $/ = $\\ = nil"),
          warnings("$-F = 'q'\n$-0 = 'z'"),
          warnings("alias $sep_a $,\nalias $sep_b $sep_a\n$sep_a = 'a'\n$sep_b = 'b'"),
          warnings("def sep_m\n 1.times do\n  $; = 'c'\n end\nend\nsep_m"),
          warnings("$;, $, = 'a',\n 'b'\n$, += 'c'\n$, = nil\n$, ||= 'd'\nfor $, in ['e'] do; end"),
          warnings("eval \"\\n$; = 'e'\"\neval '$; = 1', nil, 'ev.rb', 7"),
          # From compiled code.
          warnings("400.times { |i|\n $; = (i == 390 ? 'x' : nil) }"),
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn separator_use_names_its_line() {
    run_test_with_prelude(
        r##"
        [
          warnings("$; = 'b'\n'abc'.split\n'abc'.split(nil)\n'abc'.split('c')\n'abc'.send(:split)\n%w[a b].map(&:split)"),
          warnings("$, = '-'\n[1, 2].join\n[].join\n[1].join(nil)\n[1] * ','\n[1, [2]].join\n[[1]].each(&:join)"),
          warnings("$, = '-'\nprint 'a'\nprint 'a', 'b'\n$stdout.print 'a', 'b'\nprint"),
          warnings("$; = 'b'\n400.times { |i|\n 'a'.split if i == 390 }"),
        ]
        "##,
        PRELUDE,
    );
}

/// `$=` is defunct: a read and an assignment warn, `defined?` does not.
#[test]
fn ignorecase_names_its_line() {
    run_test_with_prelude(
        r##"
        warnings("\n$stderr.puts $=\n$= = 1\nalias $sep_ic $=\n$sep_ic\n$sep_ic = 2\n$stderr.puts defined?($=)")
        "##,
        PRELUDE,
    );
}

/// With the category off (the default) nothing is printed, and the
/// separators work.
#[test]
fn separators_are_silent_by_default() {
    run_test_with_prelude(
        r##"
        src = <<~'R'
          Warning[:deprecated] = false
          $; = 'b'
          $, = '-'
          $stderr.puts 'abc'.split.inspect, [1, 2].join
          print 'a', 'b'
          $stderr.puts $stdout.string
          $= = 1
        R
        warnings(src)
        "##,
        PRELUDE,
    );
}

/// What an override of `Warning.warn` raises comes out of the assignment.
/// `$,` and `$\` are assigned before they warn, the other two after.
#[test]
fn separator_warning_that_raises() {
    run_test_with_prelude(
        r##"
        class << Warning
          alias __sep_warn warn
          def warn(m, category: nil) = raise("#{category.inspect} #{m}")
        end
        begin
          [
            warnings("$; = 'a'"),
            warnings("$, = 'a'"),
            warnings("begin; $; = 'a'; rescue; end; $stderr.puts $;.inspect"),
            warnings("begin; $, = 'a'; rescue; end; $stderr.puts $,.inspect"),
            warnings("begin; $\\ = 'a'; rescue; end; o = $\\; $\\ = nil; $stderr.puts o.inspect"),
            warnings("begin; $/ = 'a'; rescue; end; $stderr.puts $/.inspect"),
            warnings("$= = 1"),
            warnings("begin; $, = 'a'; rescue; end\n[1].join"),
          ]
        ensure
          class << Warning
            alias warn __sep_warn
            remove_method :__sep_warn
          end
        end
        "##,
        PRELUDE,
    );
}

/// The check of a special global belongs to the variable: an assignment
/// through an alias is validated and coerced too, and the message has the
/// name the program wrote.
#[test]
fn special_global_checked_through_an_alias() {
    run_test_with_prelude(
        r##"
        verbose = $VERBOSE
        res = [
          try_set { $al_ofs = 1 },
          try_set { $al_ofs2 = 1 },
          try_set { $al_ors = 1 },
          try_set { $al_rs = 1 },
          try_set { $al_fs = 1 },
          try_set { $-F = 1 },
          try_set { $-0 = 1 },
          try_set { $al_nr = "a" },
          try_set { $al_nr = 2.5; $. },
          try_set { $al_status = 1 },
          try_set { $al_out = 1 },
          try_set { $> = 1 },
          try_set { $al_err = 1 },
          try_set { $al_verbose = 1; $VERBOSE },
          try_set { $al_verbose = false; $VERBOSE },
          try_set { s = +"x"; $al_rs = s; [$/, $/.frozen?, $/.equal?(s)] },
        ]
        $/ = "\n"
        $VERBOSE = verbose
        res
        "##,
        r##"
        def try_set; yield; rescue NameError, TypeError => e; "#{e.class}: #{e.message}"; end
        alias $al_ofs $,
        alias $al_ofs2 $al_ofs
        alias $al_ors $\
        alias $al_rs $/
        alias $al_fs $;
        alias $al_nr $.
        alias $al_status $?
        alias $al_out $stdout
        alias $al_err $stderr
        alias $al_verbose $VERBOSE
        "##,
    );
}
