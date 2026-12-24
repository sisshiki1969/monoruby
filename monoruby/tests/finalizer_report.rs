//! What is written when an `ObjectSpace.define_finalizer` finalizer
//! raises (#2925): CRuby's `rb_warn("Exception in finalizer %+"PRIsVALUE,
//! finalizer)` followed by the exception as an uncaught one is reported
//! (`rb_ec_error_print`: `detailed_message`, backtrace, causes). Spawns
//! the real binary, because the finalizers of these scripts run in the
//! exit sequence. CRuby 4.0.9 writes exactly the expected text for each
//! script (with the Proc's address where `0x` stands here).

use std::process::Command;

/// Runs *script* and answers its stdout and its stderr, addresses cut
/// down to `0x`.
fn run(script: &str) -> (String, String) {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["--disable=gems", "-e", script])
        .output()
        .expect("spawn monoruby");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    (
        strip_addresses(&String::from_utf8_lossy(&out.stdout)),
        strip_addresses(&String::from_utf8_lossy(&out.stderr)),
    )
}

fn strip_addresses(text: &str) -> String {
    let mut res = String::new();
    let mut rest = text;
    while let Some(at) = rest.find("0x") {
        res.push_str(&rest[..at + 2]);
        rest = rest[at + 2..].trim_start_matches(|c: char| c.is_ascii_hexdigit());
    }
    res.push_str(rest);
    res
}

const WARNING: &str = "-e: warning: Exception in finalizer #<Proc:0x -e:1>\n";

#[test]
fn a_raising_finalizer_is_reported_with_its_backtrace() {
    let (_, err) = run(r##"ObjectSpace.define_finalizer(Object.new, proc { raise "boom" })"##);
    assert_eq!(
        err,
        format!("{WARNING}-e:1:in 'block in <main>': boom (RuntimeError)\n")
    );
    let (_, err) = run(
        r##"def deep = raise(TypeError, "deep"); ObjectSpace.define_finalizer(Object.new, proc { deep })"##,
    );
    assert_eq!(
        err,
        format!(
            "{WARNING}-e:1:in 'Object#deep': deep (TypeError)\n\tfrom -e:1:in 'block in <main>'\n"
        )
    );
    let (_, err) = run(r##"ObjectSpace.define_finalizer(Object.new, proc { raise "l1\nl2" })"##);
    assert_eq!(
        err,
        format!("{WARNING}-e:1:in 'block in <main>': l1 (RuntimeError)\nl2\n")
    );
}

/// The finalizer is named by its `inspect`, whatever it is.
#[test]
fn the_finalizer_is_named_by_its_inspect() {
    let (_, err) = run(
        r##"class Cb; def call(id) = raise(ArgumentError, "cb"); def inspect = "#<Cb>"; end
           ObjectSpace.define_finalizer(Object.new, Cb.new)"##,
    );
    assert_eq!(
        err,
        "-e: warning: Exception in finalizer #<Cb>\n-e:1:in 'Cb#call': cb (ArgumentError)\n"
    );
    let (_, err) = run(r##"ObjectSpace.define_finalizer(Object.new, lambda { 1 })"##);
    assert_eq!(
        err,
        "-e: warning: Exception in finalizer #<Proc:0x -e:1 (lambda)>\n\
         -e:1:in 'block in <main>': wrong number of arguments (given 1, expected 0) (ArgumentError)\n"
    );
}

/// `exit`, an uncaught `throw` and a `break` are reported like any other
/// exception, and the finalizers after them still run. The globals keep
/// the objects until the process exits: with `gc-stress` a dropped one
/// dies at the next line (#3065).
#[test]
fn exit_throw_and_break_are_reported() {
    let (out, err) = run(
        r##"ObjectSpace.define_finalizer($a = Object.new, proc { exit 3 })
           ObjectSpace.define_finalizer($b = Object.new, proc { puts "next" })"##,
    );
    assert_eq!(out, "next\n");
    assert_eq!(
        err,
        format!(
            "{WARNING}-e:1:in 'Kernel#exit': exit (SystemExit)\n\tfrom -e:1:in 'block in <main>'\n"
        )
    );
    let (_, err) = run(r##"ObjectSpace.define_finalizer(Object.new, proc { throw :x })"##);
    assert_eq!(
        err,
        format!(
            "{WARNING}-e:1:in 'Kernel#throw': uncaught throw :x (UncaughtThrowError)\n\
             \tfrom -e:1:in 'block in <main>'\n"
        )
    );
    let (_, err) = run(r##"ObjectSpace.define_finalizer(Object.new, proc { break 1 })"##);
    assert_eq!(
        err,
        format!("{WARNING}-e:1:in 'block in <main>': break from proc-closure (LocalJumpError)\n")
    );
}

#[test]
fn causes_and_detailed_message_are_reported() {
    let (_, err) = run(
        r##"ObjectSpace.define_finalizer(Object.new, proc { begin; raise "a"; rescue; raise "b"; end })"##,
    );
    assert_eq!(
        err,
        format!(
            "{WARNING}-e:1:in 'block in <main>': b (RuntimeError)\n\
             -e:1:in 'block in <main>': a (RuntimeError)\n"
        )
    );
    let (_, err) = run(
        r##"e = Class.new(StandardError) { def detailed_message(**) = "DETAILED" }
           ObjectSpace.define_finalizer(Object.new, proc { raise e, "x" })"##,
    );
    assert_eq!(
        err,
        "-e: warning: Exception in finalizer #<Proc:0x -e:2>\n-e:2:in 'block in <main>': DETAILED\n"
    );
}

/// Nothing is written under `$VERBOSE = nil`; `false` is not `nil`.
#[test]
fn verbose_nil_says_nothing() {
    let (out, err) = run(r##"$VERBOSE = nil
           ObjectSpace.define_finalizer(Object.new, proc { raise "quiet" })
           ObjectSpace.define_finalizer(Object.new, proc { puts "ran" })"##);
    assert_eq!((out.as_str(), err.as_str()), ("ran\n", ""));
    let (_, err) = run(
        r##"$VERBOSE = false; ObjectSpace.define_finalizer(Object.new, proc { raise "false" })"##,
    );
    assert_eq!(
        err,
        format!("{WARNING}-e:1:in 'block in <main>': false (RuntimeError)\n")
    );
}

/// The first line is a warning (`Warning.warn` sees it), and both go to
/// the `$stderr` of the moment.
#[test]
fn the_report_goes_through_warning_warn_and_stderr() {
    let (out, err) = run(
        r##"def Warning.warn(m, **) = $stdout.puts("HOOK #{m.sub(/0x\h+/, "0x").inspect}")
           ObjectSpace.define_finalizer(Object.new, proc { raise "hook" })"##,
    );
    assert_eq!(
        out,
        "HOOK \"-e: warning: Exception in finalizer #<Proc:0x -e:2>\\n\"\n"
    );
    assert_eq!(err, "-e:2:in 'block in <main>': hook (RuntimeError)\n");
    let (out, err) = run(
        r##"$stderr = $stdout; ObjectSpace.define_finalizer(Object.new, proc { raise "redir" })"##,
    );
    assert_eq!(
        (out.as_str(), err.as_str()),
        (
            "-e: warning: Exception in finalizer #<Proc:0x -e:1>\n-e:1:in 'block in <main>': redir (RuntimeError)\n",
            ""
        )
    );
}

/// A finalizer that runs when its object dies, in the middle of the
/// program: the warning names the line the collection interrupted, and
/// the backtrace goes on into that code. `$o` keeps the objects until
/// line 3, whenever a collection runs before that (`gc-stress`, #3065).
#[test]
fn a_finalizer_run_by_a_collection_is_located() {
    let (out, err) = run(
        r##"def f = ObjectSpace.define_finalizer($o.push(Object.new).last, proc { raise "mid" })
           $o = []; 20.times { f }
           $o = nil; GC.start; GC.start
           puts "after"
        "##,
    );
    assert_eq!(out, "after\n");
    let reports: Vec<&str> = err.lines().collect();
    assert!(!reports.is_empty(), "no finalizer ran");
    for report in reports.chunks(3) {
        assert_eq!(
            report,
            [
                "-e:3: warning: Exception in finalizer #<Proc:0x -e:1>",
                "-e:1:in 'block in Object#f': mid (RuntimeError)",
                "\tfrom -e:3:in '<main>'",
            ]
        );
    }
}

/// `rb_inspect`: an `inspect` that answers no String is asked for its
/// `to_s`. One that raises loses the whole report on CRuby; here the
/// finalizer is named the plain way.
#[test]
fn an_inspect_that_is_no_string_or_raises() {
    let (_, err) = run(
        r##"class Cb; def call(id) = raise(ArgumentError, "cb"); def inspect = 42; end
           ObjectSpace.define_finalizer(Object.new, Cb.new)"##,
    );
    assert_eq!(
        err,
        "-e: warning: Exception in finalizer 42\n-e:1:in 'Cb#call': cb (ArgumentError)\n"
    );
    let (_, err) = run(
        r##"class Cb; def call(id) = raise(ArgumentError, "cb"); def inspect = raise("no"); end
           ObjectSpace.define_finalizer(Object.new, Cb.new)"##,
    );
    assert_eq!(
        err,
        "-e: warning: Exception in finalizer #<Cb:0x>\n-e:1:in 'Cb#call': cb (ArgumentError)\n"
    );
}

/// A `return` in a finalizer whose method is still running is no
/// exception: the warning alone, and the method goes on. (CRuby 4.0.9
/// crashes on this script.)
#[test]
fn a_return_into_a_running_method_is_stopped() {
    let (out, err) = run(r##"def m
             leave = proc { return :from_finalizer }
             100.times { ObjectSpace.define_finalizer(Object.new, leave) }
             GC.start
             GC.start
             :after
           end
           p m"##);
    assert_eq!(out, ":after\n");
    let lines: Vec<_> = err.lines().collect();
    assert!(!lines.is_empty());
    for line in lines {
        assert!(
            line.ends_with(": warning: Exception in finalizer #<Proc:0x -e:2>"),
            "{line}"
        );
    }
}
