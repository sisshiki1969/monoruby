//! `require_relative` in an `eval` that was given no file name (#3155):
//! there is no directory to look in.

use monoruby::tests::*;

const REPORT: &str = r##"
        def report
          yield
        rescue LoadError => e
          [e.class, e.message, e.path]
        rescue TypeError => e
          [e.class, e.message]
        end
        SRC = "require_relative 'rrie_nosuch'"
        "##;

#[test]
fn no_file_name() {
    run_test_with_prelude(
        r##"
        [
          report { eval(SRC) },
          report { eval(SRC, binding) },
          report { binding.eval(SRC) },
          report { Object.new.instance_eval(SRC) },
          report { Object.class_eval(SRC) },
          report { eval("proc { #{SRC} }").call },
          report { eval("send(:require_relative, 'rrie_nosuch')") },
          report { eval("eval(#{SRC.dump})", nil, "/rrie/b.rb") },
          report { eval("require_relative 1") },
          report { eval("require_relative '/rrie_nosuch'") },
          report { eval(SRC, nil, "(eval at foo:1)") },
          report { eval(SRC, nil, "/rrie/c.rb") },
        ]
        "##,
        REPORT,
    );
}

/// A relative file name is one in the current directory.
#[test]
fn relative_file_name() {
    run_test_once_live(
        r##"
        def report
          yield
        rescue LoadError => e
          [e.class, e.message, e.path]
        end
        src = "require_relative 'rrie_nosuch'"
        ["foo.rb", "sub/foo.rb", "(eval)", "(eval at x", "(eval at x:1)y", "sub/(eval at x:1)"].map do |f|
          report { eval(src, nil, f) }
        end
        "##,
    );
}
