//! irb on monoruby (#3129 to #3134): what irb, its input library reline
//! and its command line ask of the runtime. The checks that need a
//! terminal are not here; each test is one of the pieces a session on a
//! terminal was found to depend on.

use monoruby::tests::*;
use monoruby_test_support::ruby_path;
use std::io::Write;
use std::process::{Command, Stdio};

/// `monoruby args`, with *stdin* to read; its stdout. It must succeed.
fn monoruby(args: &[&str], stdin: &str) -> String {
    run(env!("CARGO_BIN_EXE_monoruby"), args, stdin)
}

/// *ruby* started with *args*, on a home directory's worth of irb
/// settings that is nobody's.
fn run(ruby: &str, args: &[&str], stdin: &str) -> String {
    let mut child = Command::new(ruby)
        .args(args)
        .env("IRBRC", "/nonexistent/irbrc")
        .env("NO_COLOR", "1")
        .env("TERM", "dumb")
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to spawn monoruby");
    child
        .stdin
        .take()
        .unwrap()
        .write_all(stdin.as_bytes())
        .unwrap();
    let out = child.wait_with_output().unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

/// A library named by `-r` that is not on `$LOAD_PATH` itself is looked
/// for with `Gem`, a constant that is resolved before the program has any
/// frame (#3131).
#[test]
fn a_gem_required_on_the_command_line() {
    assert_eq!(
        monoruby(&["-rreline", "-e", "p defined?(Reline)"], ""),
        "\"constant\"\n"
    );
}

/// What a stream has read ahead makes it readable, whatever its
/// descriptor says (#3130), and the shapes `IO#wait` takes.
#[test]
fn wait_looks_at_the_read_buffer() {
    run_test_with_prelude(
        r##"
        [
          pending { |r| [r.wait_readable, r.wait_readable(0), r.wait_priority(0)] },
          pending { |r| [r.wait, r.wait(0), r.wait(0.1), r.wait(:r), r.wait(0, :rw)] },
          pending { |r| [r.wait(IO::READABLE, 0), r.wait(IO::READABLE, nil), r.wait(IO::PRIORITY, 0)] },
          pending { |r| r.gets; [r.wait_readable(0), r.wait(0), r.wait(IO::READABLE, 0)] },
          fresh { |r, w| r.ungetc("z"); [r.wait_readable(0), r.wait(0), r.wait(5, 0)] },
          fresh { |r, w| w << "x"; [r.wait_readable(0).equal?(r), r.wait(0).equal?(r), r.wait(:r, 0).equal?(r), r.wait(1, 0)] },
          fresh { |r, w| [w.wait(:w).equal?(w), w.wait_writable.equal?(w), w.wait(5, 0), w.wait(0)] },
        ]
        "##,
        r##"
        def fresh
          r, w = IO.pipe
          w.sync = true
          yield r, w
        ensure
          r.close
          w.close
        end
        def pending
          fresh { |r, w| w << "ab\ncd\n"; r.gets; yield r }
        end
        "##,
    );
}

#[test]
fn wait_errors() {
    run_test_with_prelude(
        r##"
        r, w = IO.pipe
        closed, other = IO.pipe
        closed.close
        a = [
          t { r.wait(nil) }, t { r.wait("x") }, t { r.wait(-1) }, t { r.wait(:p, 0) },
          t { r.wait(:zork) }, t { r.wait(0, :r, 1) }, t { r.wait(1, 0, 0) }, t { r.wait(:r, nil) },
          t { r.wait(0, 0) }, t { r.wait(-1, 0) }, t { r.wait(nil, nil) }, t { r.wait(1, "x") },
          t { closed.wait(0) }, t { closed.wait(1, 0) }, t { closed.wait(-1) },
          t { r.wait_writable(0) }, t { w.wait_readable(0) }, t { w.wait_priority(0) },
          t { closed.wait_readable("x") }, t { closed.wait_writable }, t { closed.wait_priority },
          t { r.wait_readable("x") }, t { r.wait_priority(-1) },
        ]
        [r, w, other].each(&:close)
        a
        "##,
        r##"
        def t
          yield
        rescue => e
          [e.class, e.message]
        end
        "##,
    );
}

/// The fiber scheduler is not asked about what the stream has read
/// ahead, and its answer is `false` when none of the events is in it.
#[test]
fn wait_through_the_fiber_scheduler() {
    run_test_once(
        r##"
        class IrbWaitSched
          attr_reader :log
          attr_accessor :answer
          def initialize = (@log = [])
          def block(*) = nil
          def unblock(*) = nil
          def kernel_sleep(*) = nil
          def close = nil
          def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
          def io_wait(io, events, timeout)
            @log << [events, timeout]
            @answer
          end
        end
        out = []
        Thread.new do
          Fiber.set_scheduler(sched = IrbWaitSched.new)
          Fiber.schedule do
            r, w = IO.pipe
            [1, 4, 2, 0, nil, false].each do |answer|
              sched.answer = answer
              out << [r.wait(0.1), r.wait(1, 0.1), r.wait(0.1, :rw), r.wait_readable, r.wait_priority].map { |x| IO === x ? :io : x }
            end
            r.ungetbyte(65)
            out << [r.wait_readable, r.wait(1, 2), r.wait]
          end
          out << sched.log
        end.join
        out
        "##,
    );
}

/// main's methods are private but for `to_s` and `inspect` (#3133).
#[test]
fn main_methods_are_private() {
    run_test_once(
        r##"
        main = TOPLEVEL_BINDING.receiver
        sc = main.singleton_class
        r = [main.methods(false).sort, sc.private_instance_methods(false).sort - [:define_singleton_method]]
        r << %i[include public private using define_method].map do |m|
          main.public_send(m)
        rescue NoMethodError => e
          e.message
        end
        r << main.respond_to?(:include) << main.respond_to?(:include, true)
        "##,
    );
}

/// A session on a pipe, compared with CRuby's: what is complete, what
/// goes on and what is wrong is told by `RubyVM::InstructionSequence`
/// (irb up to 1.17) or Prism, and `show_source` shows a method typed in
/// (#3129).
#[test]
fn a_session_on_a_pipe() {
    let input = r#"
1 + 1
def foo(a)
  a * 2
end
foo(21)
show_source foo
[1,
 2].sum
x = <<~A
  hi
A
if x
  :yes
end
)
{"\xAE": 1}
break
"unfinished
string"
foo(1).
  then { _1 + 1 }
RubyVM
"#;
    let args = [
        "-rirb",
        "-e",
        "IRB.conf[:USE_PAGER] = false; IRB.conf[:SAVE_HISTORY] = nil; IRB.start",
    ];
    let expected = run(ruby_path(), &args, input);
    assert!(expected.contains("foo(21)\n42\n"), "{expected}");
    // The one constant the two do not share.
    let (expected, _) = expected.split_once("RubyVM").unwrap();
    let actual = monoruby(&args, input);
    let (actual, rest) = actual.split_once("RubyVM").unwrap();
    assert_eq!(expected, actual);
    assert!(rest.contains("uninitialized constant RubyVM"), "{rest}");
}

/// The stand-in is irb's own, and parses without leaving anything behind.
#[test]
fn check_syntax_primitive() {
    run_test_no_result_check(
        r##"
        def check(src, line = 1)
          Kernel.__check_syntax(src, "(x)", line)
        rescue SyntaxError => e
          e.message
        end
        raise unless check("a = 1; def m = yield; BEGIN { exit }; return").nil?
        raise unless check("1 +", 7).start_with?("(x):7: syntax errors found")
        raise unless check("'a").include?("unterminated string meets end of file")
        bodies = Kernel.__iseq_ids.size
        10.times { check("proc { 1 }") }
        raise unless Kernel.__iseq_ids.size == bodies

        eval("def irb_a = 1\n\ndef irb_b\n  2\nend", nil, "(irb)", 5)
        lines = Kernel.__iseq_script_lines(Kernel.__iseq_of(method(:irb_b)))
        raise lines.inspect unless lines == ["def irb_a = 1\n", "\n", "def irb_b\n", "  2\n", "end"]
        eval("def irb_c\n  2\nend\n".encode("US-ASCII"))
        lines = Kernel.__iseq_script_lines(Kernel.__iseq_of(method(:irb_c)))
        raise lines.inspect unless lines == ["def irb_c\n", "  2\n", "end\n", ""]
        raise unless Kernel.__iseq_script_lines(Kernel.__iseq_of([].method(:each))).nil?
        "##,
    );
}

/// `Ripper::Lexer#scan` has the syntax errors among the tokens, which is
/// what irb colours by (#3132): the event, the token and parse.y's words.
#[test]
fn ripper_lexer_errors() {
    run_test_once(
        r##"
        require "ripper"
        [
          "break", "yield", ")", " ) foo", "foo end", "history -g echo", "1 2", "@1", "@", "$", "?", "0x", "1_",
          "class foo; end", "nil = 1", "self = 1", "def a; B = 1; end", "def x(a, a); end", "{\"\\xAE\": 1}",
          "{a:", "{a: 1", "[1, 2", "foo(", "foo(1,", "1 + ", "a = ", "x ? 1 :", "if", "def", "class", "begin",
          "foo do |x|", "alias a", "undef", "..", "!", "a, b", "p :", "a[1] =", "%", "'abc", "\"a\#{", "%w[a b", "/ab",
          "/ab(/", "<<A\nhey", "x = <<~A\n  a\n", "a\n  )", "foo\nbreak\nbar", "a \\", "\u3042 =", ".foo", "=> 1",
        ].map do |src|
          lexer = Ripper::Lexer.new(src)
          found = lexer.scan.select(&:message).map(&:to_a)
          # What else would have been right is not the same list in every case.
          found.map { |pos, event, tok, _, message| [pos, event, tok, message.sub(/, expecting.*/, "")] } << lexer.errors.size
        end
        "##,
    );
    run_test_once(
        r##"
        require "ripper"
        r = %w[lex tokenize].map do |m|
          Ripper.public_send(m, "a = )", raise_errors: true)
        rescue SyntaxError => e
          e.message
        end
        r << Ripper.tokenize("a = )") << Ripper::Lexer.new("a = 1").tap(&:scan).errors
        r << Ripper::Lexer.new("\n)", "-", 5).scan.select(&:message).map(&:pos)
        # Its message is in the element, and the token follows it.
        r << Ripper::Lexer.new("1 2").scan.map { |e| [e.pos, e.event, e.tok, e.to_a.size] }
        "##,
    );
}

/// A source named `<internal:...>`, as rubygems evaluates its `require`
/// (#3134): one frame of it is shown, at its caller's line.
#[test]
fn frames_of_internal_named_sources() {
    run_test_with_prelude(
        r##"
        base = __LINE__
        user = ->(n) { im_outer(n) }
        r = [
          bt { im_raise }, bt { im_yield { im_raise } }, bt { im_rescue }, bt { im_native },
          bt { im_yield { raise "u" } },
          user.(0), im_locations, im_yield { caller(0) }, im_block,
        ]
        # The harness runs this at more than one place, under two file names.
        r.inspect.gsub(/#{Regexp.escape(__FILE__)}(?=[:"])/, "FILE").gsub(/\d+/) { |n| n.to_i >= base ? "+#{n.to_i - base}" : n }
        "##,
        r##"
        eval(<<-'R', binding, "<internal:/x/irb_test>", 10)
        def im_raise = im_raise2
        def im_raise2 = raise("x")
        def im_yield = yield
        def im_native = Integer("z")
        def im_rescue
          Integer("z")
        rescue ArgumentError
          raise "again"
        end
        def im_outer(n) = im_inner(n)
        def im_inner(n) = caller(n)
        def im_locations = im_locations2
        def im_locations2 = caller_locations(0).map { |l| [l.to_s, l.path, l.lineno, l.label] }
        def im_block
          [1].each { return caller(0) }
        end
        R
        def bt
          yield
        rescue => e
          [e.backtrace, e.backtrace_locations.map { |l| [l.path, l.lineno, l.label] }]
        end
        "##,
    );
}

/// The debug inspector has such a frame where it is itself, as CRuby's
/// has, and one Location for each frame of `__debug_frames`: irb's
/// `debug` leaves out the frame of the core's `Binding#irb` by its path.
#[test]
fn inspector_locations() {
    run_test_no_result_check(
        r##"
        eval("def in_a = in_b\ndef in_b = [Kernel.__debug_frames.size, Kernel.__inspector_locations]", nil, "<internal:irb_test>", 1)
        size, locs = in_a
        raise unless size == locs.size
        raise locs[0].to_s unless locs[0].path == "<internal:irb_test>" && locs[0].lineno == 2
        raise locs[1].to_s unless locs[1].path == "<internal:irb_test>" && locs[1].lineno == 1
        raise if locs[2].path.start_with?("<internal:")
        "##,
    );
}
