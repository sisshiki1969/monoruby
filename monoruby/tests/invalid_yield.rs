//! `yield` where there is no method to yield from, in an `eval`: the parse
//! lets it through and the bytecode compiler rejects it (#3136). CRuby's
//! SyntaxError has the position in its message and the source's name for the
//! whole backtrace, since nothing of the source has a frame yet.

use monoruby::tests::*;
use monoruby_test_support::ruby_path;
use std::process::Command;

const REPORT: &str = r##"
        def report
          yield
          :none
        rescue SyntaxError => e
          [e.message, e.message.encoding.to_s, e.backtrace, e.backtrace_locations, e.path, e.detailed_message(highlight: false), e.cause]
        end
        def ctx = binding
        "##;

#[test]
fn message_and_backtrace() {
    run_test_with_prelude(
        r##"
        top = TOPLEVEL_BINDING
        [
          report { eval("yield", top, "x", 3) },
          report { eval("[1,\n yield(2,\n3)]", top, "x", 3) },
          report { eval("p :ran; yield", top, "x", -3) },
          report { eval("class IyA\n yield; end", top, "x", 3) },
          report { eval("module IyM; def self.a = yield; X = yield; end", top, "x", 3) },
          report { eval("proc { [1].each { yield } }", top, "x", 3) },
          report { eval("-> { yield }", top, "x", 3) },
          report { eval("def iy_in; class << self; yield; end; end", top, "x", 3) },
          report { eval("define_method(:iy_a) { yield }", top, "x", 3) },
          report { eval("eval('yield', nil, 'y', 9)", top, "x", 3) },
          report { eval("yield", top, "\u3042", 3) },
          report { eval("yield", top, "<internal:iy>", 3) },
          report { eval("yield".encode("US-ASCII"), top, "x", 3) },
          report { Object.new.instance_eval("yield", "x", 3) },
          report { Object.class_eval("yield", "x", 3) },
          report { ctx.eval("class << self; yield; end", "x", 3) },
          # What is allowed.
          report { eval("defined?(yield)", top, "x", 3) },
          report { eval("def iy_ok = yield", top, "x", 3) },
          (ctx.eval("yield", "x", 3) rescue $!.class),
        ]
        "##,
        REPORT,
    );
}

/// The backtrace stays that one through an `ensure`, a re-raise, a copy, a
/// tracer and Marshal.
#[test]
fn the_backtrace_stays() {
    run_test_with_prelude(
        r##"
        fail_here = -> { eval("yield", TOPLEVEL_BINDING, "x", 3) }
        r = []
        r << report do
          fail_here.()
        ensure
          r << $!.backtrace << $!.backtrace_locations
        end
        r << report { begin; fail_here.(); rescue SyntaxError; raise; end }
        e = begin; fail_here.(); rescue SyntaxError; $!; end
        r << report { raise e } << e.dup.backtrace << e.backtrace[0].frozen?
        r << e.backtrace[0].equal?(e.path) << e.backtrace.equal?(e.backtrace)
        r << Marshal.load(Marshal.dump(e)).then { |m| [m.message, m.backtrace, m.backtrace_locations] }
        r << report { Fiber.new { fail_here.() }.resume }
        r << report { Thread.new { Thread.current.report_on_exception = false; fail_here.() }.join }
        TracePoint.new(:raise) { |tp| r << tp.raised_exception.backtrace }.enable { r << report { fail_here.() } }
        begin
          raise "k"
        rescue
          r << report { fail_here.() }.last.message
        end
        r
        "##,
        REPORT,
    );
}

/// A backtrace of Strings an exception has when it is raised is its only
/// one: no Locations, and the report of a thread it ends starts with it.
#[test]
fn raise_with_a_given_backtrace() {
    run_test_once(
        r##"
        require "stringio"
        given = -> { RuntimeError.new("a").tap { |e| e.set_backtrace(%w[k l]) } }
        r = []
        begin
          raise given.()
        rescue => e
          r << e.backtrace << e.backtrace_locations
        end
        begin
          raise given.().tap { |e| e.set_backtrace(nil) }
        rescue => e
          r << (e.backtrace.size == e.backtrace_locations.size)
        end
        [-> { raise given.() }, -> { eval("yield", TOPLEVEL_BINDING, "x", 3) }].each do |body|
          old, $stderr = $stderr, StringIO.new
          begin
            Thread.new { body.() }.join
          rescue Exception
          end
          r << $stderr.string.lines.drop(1)
        ensure
          $stderr = old
        end
        r
        "##,
    );
}

/// A regexp literal that does not compile has the same position, in the bytes
/// of the source's name, and is BINARY unless the regexp alone is not ASCII.
#[test]
fn regexp_literal_message() {
    run_test_once(
        r##"
        [["a", "/\\p{foo}/"], ["a", "/\u3042\\p{foo}/"], ["\u3042", "/\\p{foo}/"], ["\u3042", "/\u3042\\p{foo}/"]].map do |name, code|
          eval(code, nil, name, 3)
        rescue SyntaxError => e
          [e.message.encoding.to_s, e.message.b]
        end
        "##,
    );
}

/// macOS has no such file name.
#[test]
#[cfg(target_os = "linux")]
fn regexp_literal_in_a_file_whose_name_is_not_utf8() {
    run_test_once(
        r##"
        require "tmpdir"
        Dir.mktmpdir do |d|
          file = File.join(d, "\xFF.rb".b)
          ["/\\p{foo}/", "/\u3042\\p{foo}/"].map do |code|
            File.binwrite(file, code)
            load file
          rescue SyntaxError => e
            [e.message.encoding.to_s, e.message.b.delete_prefix(d.b)]
          end
        end
        "##,
    );
}

/// The report of one that ends the program.
#[test]
fn uncaught() {
    let monoruby = env!("CARGO_BIN_EXE_monoruby");
    for code in [
        "eval('yield')",
        "eval('yield', nil, 'x', 3)",
        "begin; eval('yield', nil, 'x', 3); rescue SyntaxError; raise 'k'; end",
    ] {
        let stderr = |exe: &str| {
            let output = Command::new(exe).args(["-e", code]).output().unwrap();
            assert!(!output.status.success(), "{code}");
            String::from_utf8(output.stderr).unwrap()
        };
        assert_eq!(stderr(ruby_path()), stderr(monoruby), "{code}");
    }
}
