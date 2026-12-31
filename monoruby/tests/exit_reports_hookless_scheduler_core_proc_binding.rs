//! The errors of the exit sequence (#3353), the IO::Buffer warning of a
//! fiber scheduler without `io_read` / `io_write` (#3352), and
//! `Proc#binding` of the Procs that are C functions in CRuby (#3354).

extern crate monoruby;
use monoruby::tests::*;
use std::process::Command;

/// The binary's standard error and how it ended for *script*: the exit
/// status, or 128 + the signal that killed it.
fn run_script(script: &str) -> (String, i32) {
    use std::os::unix::process::ExitStatusExt;
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["--disable=gems", "-e", script])
        .output()
        .expect("spawn monoruby");
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "",
        "stdout of {script}"
    );
    (
        String::from_utf8_lossy(&out.stderr).into_owned(),
        out.status
            .code()
            .unwrap_or_else(|| 128 + out.status.signal().unwrap()),
    )
}

/// What the scheduler's `close`, the EXIT trap and the `at_exit` handlers
/// raise: which reports are written, in which order and with which
/// causes, and how the process ends. The trap's error is reported after
/// the handlers ran, with its `#cause` chain; a handler's is reported
/// with the causes that were not shown yet; the last error of the
/// sequence chooses the status, or the signal the process dies of.
///
/// The expectations are CRuby 4.0.9's standard error and status, taken
/// by running each script on it.
#[test]
fn errors_of_the_exit_sequence() {
    let cases: &[(&str, &str, i32)] = &[
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; 1"#,
            "trap nil\nhandler1 nil\nhandler2 nil\n-e:1:in 'block in <main>': tr (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; raise "main""#,
            "trap #<RuntimeError: main>\nhandler1 nil\nhandler2 nil\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; exit 3"#,
            "trap #<SystemExit: exit>\nhandler1 nil\nhandler2 nil\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in 'Kernel#exit': exit (SystemExit)\n\tfrom -e:1:in '<main>'\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; $stderr.sync = true; abort "ab""#,
            "ab\ntrap #<SystemExit: ab>\nhandler1 nil\nhandler2 nil\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in 'Kernel#abort': ab (SystemExit)\n\tfrom -e:1:in '<main>'\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; throw :x"#,
            "trap #<UncaughtThrowError: uncaught throw :x>\nhandler1 nil\nhandler2 nil\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in 'Kernel#throw': uncaught throw :x (UncaughtThrowError)\n\tfrom -e:1:in '<main>'\n-e:1:in 'Kernel#throw': uncaught throw :x (UncaughtThrowError)\n\tfrom -e:1:in '<main>'\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; at_exit { warn "handler0"; raise "in handler" }"#,
            "trap nil\nhandler0\n-e:1:in 'block in <main>': in handler (RuntimeError)\nhandler1 #<RuntimeError: in handler>\nhandler2 #<RuntimeError: in handler>\n-e:1:in 'block in <main>': tr (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; at_exit { warn "handler0"; raise "in handler" }; exit 4"#,
            "trap #<SystemExit: exit>\nhandler0\n-e:1:in 'block in <main>': in handler (RuntimeError)\nhandler1 #<RuntimeError: in handler>\nhandler2 #<RuntimeError: in handler>\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in 'Kernel#exit': exit (SystemExit)\n\tfrom -e:1:in '<main>'\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; at_exit { warn "handler0"; raise "in handler" }; raise "main""#,
            "trap #<RuntimeError: main>\nhandler0\n-e:1:in 'block in <main>': in handler (RuntimeError)\nhandler1 #<RuntimeError: in handler>\nhandler2 #<RuntimeError: in handler>\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { warn "handler2 #{$!.inspect}" }; at_exit { warn "handler1 #{$!.inspect}" }; trap("EXIT") { warn "trap #{$!.inspect}"; raise "tr" }; at_exit { warn "h-a"; raise "A" }; at_exit { warn "h-b"; raise "B" }; raise "main""#,
            "trap #<RuntimeError: main>\nh-b\n-e:1:in 'block in <main>': B (RuntimeError)\nh-a\n-e:1:in 'block in <main>': A (RuntimeError)\nhandler1 #<RuntimeError: A>\nhandler2 #<RuntimeError: A>\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"trap("EXIT") { raise "tr", cause: nil }; raise "main""#,
            "-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"trap("EXIT") { begin; raise "tinner"; rescue; raise "tr"; end }; at_exit { raise "h1" }; at_exit { begin; raise "inner"; rescue; raise "h2"; end }; raise "main""#,
            "-e:1:in 'block in <main>': h2 (RuntimeError)\n-e:1:in 'block in <main>': inner (RuntimeError)\n-e:1:in 'block in <main>': h1 (RuntimeError)\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in 'block in <main>': tinner (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { warn $!.inspect; raise "h" }; at_exit { warn $!.inspect }; trap("EXIT") { warn $!.inspect; raise "tr" }; begin; raise "inner"; rescue; raise "main"; end"#,
            "#<RuntimeError: main>\nnil\nnil\n-e:1:in 'block in <main>': h (RuntimeError)\n-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': inner (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': inner (RuntimeError)\n",
            1,
        ),
        (
            r#"trap("EXIT") { throw :x }; 1"#,
            "-e:1:in 'Kernel#throw': uncaught throw :x (UncaughtThrowError)\n\tfrom -e:1:in 'block in <main>'\n",
            1,
        ),
        (
            r#"trap("EXIT", "exit 5"); at_exit { raise "h" }"#,
            "-e:1:in 'block in <main>': h (RuntimeError)\n",
            5,
        ),
        (r#"at_exit { exit 5 }; trap("EXIT") { exit 8 }"#, "", 8),
        (
            r#"at_exit { exit 5 }; trap("EXIT") { raise "tr" }"#,
            "-e:1:in 'block in <main>': tr (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { raise "h" }; trap("EXIT") { exit 8 }"#,
            "-e:1:in 'block in <main>': h (RuntimeError)\n",
            8,
        ),
        (
            r#"at_exit { exit 0 }; trap("EXIT") { raise "tr" }; exit 4"#,
            "-e:1:in 'block in <main>': tr (RuntimeError)\n-e:1:in 'Kernel#exit': exit (SystemExit)\n\tfrom -e:1:in '<main>'\n",
            1,
        ),
        (
            r#"at_exit { warn $!.inspect }; trap("EXIT") { exit 8 }; raise "main""#,
            "nil\n-e:1:in '<main>': main (RuntimeError)\n",
            8,
        ),
        (
            r#"at_exit { exit 5 }; at_exit { raise "x" }"#,
            "-e:1:in 'block in <main>': x (RuntimeError)\n",
            5,
        ),
        (
            r#"at_exit { raise "x" }; at_exit { exit 5 }"#,
            "-e:1:in 'block in <main>': x (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { raise "x" }; exit 5"#,
            "-e:1:in 'block in <main>': x (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { raise "a" }; at_exit { raise "b" }; at_exit { exit 5 }; raise "main""#,
            "-e:1:in 'block in <main>': b (RuntimeError)\n-e:1:in 'block in <main>': a (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { exit 5 }; at_exit { raise "b" }; at_exit { raise "a" }; raise "main""#,
            "-e:1:in 'block in <main>': a (RuntimeError)\n-e:1:in 'block in <main>': b (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            5,
        ),
        (
            r#"at_exit { exit }; raise "main""#,
            "-e:1:in '<main>': main (RuntimeError)\n",
            0,
        ),
        (r#"at_exit { exit false }; 1"#, "", 1),
        (
            r#"at_exit { raise SystemExit.new(7, "bye") }; raise "main""#,
            "-e:1:in '<main>': main (RuntimeError)\n",
            7,
        ),
        (
            r#"at_exit { at_exit { raise "inner" }; raise "outer" }"#,
            "-e:1:in 'block in <main>': outer (RuntimeError)\n-e:1:in 'block (2 levels) in <main>': inner (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { throw :x }; 1"#,
            "-e:1:in 'Kernel#throw': uncaught throw :x (UncaughtThrowError)\n\tfrom -e:1:in 'block in <main>'\n",
            1,
        ),
        (
            r#"at_exit { begin; raise "a"; rescue; raise "b"; end }"#,
            "-e:1:in 'block in <main>': b (RuntimeError)\n-e:1:in 'block in <main>': a (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { raise "b" }; raise "main""#,
            "-e:1:in 'block in <main>': b (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { raise "b" }; at_exit { begin; raise "a"; rescue; raise "c"; end }; raise "main""#,
            "-e:1:in 'block in <main>': c (RuntimeError)\n-e:1:in 'block in <main>': a (RuntimeError)\n-e:1:in 'block in <main>': b (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
        (
            r#"at_exit { begin; raise "a"; rescue => e; raise "b"; end }; at_exit { raise "c" }"#,
            "-e:1:in 'block in <main>': c (RuntimeError)\n-e:1:in 'block in <main>': b (RuntimeError)\n-e:1:in 'block in <main>': a (RuntimeError)\n",
            1,
        ),
        (
            r#"def f = raise("deep"); at_exit { begin; f; rescue; raise ArgumentError, "top"; end }"#,
            "-e:1:in 'block in <main>': top (ArgumentError)\n-e:1:in 'Object#f': deep (RuntimeError)\n\tfrom -e:1:in 'block in <main>'\n",
            1,
        ),
        (
            r#"at_exit { begin; raise "x"; rescue; raise; end }"#,
            "-e:1:in 'block in <main>': x (RuntimeError)\n",
            1,
        ),
        (
            r#"a = RuntimeError.new("a"); b = RuntimeError.new("b"); at_exit { begin; raise a; rescue; begin; raise b; rescue; raise a; end; end }"#,
            "-e:1:in 'block in <main>': a (RuntimeError)\n",
            1,
        ),
        (
            r#"class E < StandardError; def detailed_message(highlight: false, **) = "detailed!"; end; at_exit { raise E }; trap("EXIT") { raise E, "t" }"#,
            "-e:1:in 'block in <main>': detailed!\n-e:1:in 'block in <main>': detailed!\n",
            1,
        ),
        (
            r#"at_exit { e = RuntimeError.new("bt"); e.set_backtrace(["x:1", "y:2"]); raise e }"#,
            "x:1: bt (RuntimeError)\n\tfrom y:2\n",
            1,
        ),
        (
            r#"trap("EXIT") { raise Interrupt }; 1"#,
            "-e:1:in 'block in <main>': Interrupt (Interrupt)\n",
            130,
        ),
        (
            r#"trap("EXIT") { raise SignalException, "TERM" }; 1"#,
            "",
            143,
        ),
        (
            r#"at_exit { raise Interrupt }; 1"#,
            "-e:1:in 'block in <main>': Interrupt (Interrupt)\n",
            130,
        ),
        (r#"at_exit { raise SignalException, "TERM" }; 1"#, "", 143),
        (
            r#"at_exit { raise Interrupt }; exit 3"#,
            "-e:1:in 'block in <main>': Interrupt (Interrupt)\n",
            130,
        ),
        (
            r#"at_exit { exit 3 }; raise Interrupt"#,
            "-e:1:in '<main>': Interrupt (Interrupt)\n",
            130,
        ),
        (
            r#"at_exit { exit 3 }; raise SignalException, "TERM""#,
            "",
            143,
        ),
        (
            r#"at_exit { raise Interrupt }; raise "main""#,
            "-e:1:in 'block in <main>': Interrupt (Interrupt)\n-e:1:in '<main>': main (RuntimeError)\n",
            130,
        ),
        (
            r#"at_exit { raise SignalException, "HUP" }; raise SignalException, "TERM""#,
            "",
            143,
        ),
        (
            r#"at_exit { raise SignalException, "HUP" }; exit 2"#,
            "",
            129,
        ),
        (
            r#"trap("EXIT") { raise SignalException, "HUP" }; at_exit { exit 9 }; exit 2"#,
            "",
            129,
        ),
        (
            r#"at_exit { raise Errno::EPIPE }"#,
            "-e:1:in 'block in <main>': Broken pipe (Errno::EPIPE)\n",
            1,
        ),
        (
            r#"trap("EXIT") { raise Errno::EPIPE }; at_exit { raise Errno::ENOENT, "x" }"#,
            "-e:1:in 'block in <main>': No such file or directory - x (Errno::ENOENT)\n-e:1:in 'block in <main>': Broken pipe (Errno::EPIPE)\n",
            1,
        ),
        (
            r#"pid = fork { $stderr.reopen(IO::NULL); at_exit { raise Interrupt }; at_exit { raise SignalException, "TERM" } }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "[2, nil]\n",
            0,
        ),
        (
            r#"pid = fork { $stderr.reopen(IO::NULL); trap("EXIT") { raise "tr" }; at_exit { exit 6 }; raise "m" }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "[nil, 1]\n",
            0,
        ),
        (
            r#"pid = fork { $stderr.reopen(IO::NULL); at_exit { raise Interrupt } }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "[2, nil]\n",
            0,
        ),
        (
            r#"pid = fork { ObjectSpace.define_finalizer(Object.new, proc { warn "fin" }); at_exit { warn "h" }; raise SignalException, "TERM" }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "h\nfin\n[15, nil]\n",
            0,
        ),
        (
            r#"pid = fork { $stderr.reopen(IO::NULL); raise Interrupt }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "[2, nil]\n",
            0,
        ),
        (
            r#"pid = fork { at_exit { exit 6 }; trap("EXIT") { exit 8 } }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "[nil, 8]\n",
            0,
        ),
        (
            r#"pid = fork { at_exit { exit 6 }; raise SignalException, "TERM" }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "[15, nil]\n",
            0,
        ),
        (
            r#"pid = fork { $stderr.reopen(IO::NULL); at_exit { exit 6 }; raise "m" }; Process.wait(pid); warn [$?.termsig, $?.exitstatus].inspect"#,
            "[nil, 6]\n",
            0,
        ),
        (
            r#"require "stringio"; at_exit { STDERR.puts "S:" + $s.string }; at_exit { $stderr = $s = StringIO.new; raise "h" }"#,
            "S:-e:1:in 'block in <main>': h (RuntimeError)\n",
            1,
        ),
        (
            r#"require "stringio"; at_exit { STDERR.puts "S:" + $s.string }; at_exit { begin; raise "c"; rescue; raise "h2"; end }; at_exit { $stderr = $s = StringIO.new; raise "h" }; raise "main""#,
            "S:-e:1:in 'block in <main>': h (RuntimeError)\n-e:1:in 'block in <main>': h2 (RuntimeError)\n-e:1:in 'block in <main>': c (RuntimeError)\n",
            1,
        ),
        (
            r#"class Sch; def close = raise("sclose"); def block(*) = nil; def unblock(*) = nil; def kernel_sleep(*) = nil; def io_wait(*) = nil; def fiber_interrupt(*) = nil; def fiber(&b) = Fiber.new(&b).tap(&:resume); end; Fiber.set_scheduler(Sch.new); at_exit { warn $!.inspect; raise "h" }; trap("EXIT") { warn $!.inspect }"#,
            "-e:1:in 'Sch#close': sclose (RuntimeError)\n#<RuntimeError: sclose>\n#<RuntimeError: sclose>\n-e:1:in 'block in <main>': h (RuntimeError)\n",
            1,
        ),
        (
            r#"class Sch; def close = exit(7); def block(*) = nil; def unblock(*) = nil; def kernel_sleep(*) = nil; def io_wait(*) = nil; def fiber_interrupt(*) = nil; def fiber(&b) = Fiber.new(&b).tap(&:resume); end; Fiber.set_scheduler(Sch.new); at_exit { warn $!.inspect }"#,
            "#<SystemExit: exit>\n",
            7,
        ),
        (
            r#"class Sch; def close = raise("sclose"); def block(*) = nil; def unblock(*) = nil; def kernel_sleep(*) = nil; def io_wait(*) = nil; def fiber_interrupt(*) = nil; def fiber(&b) = Fiber.new(&b).tap(&:resume); end; Fiber.set_scheduler(Sch.new); at_exit { exit 4 }; raise "main""#,
            "-e:1:in 'Sch#close': sclose (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            4,
        ),
        (
            r#"class Sch; def close = raise("sclose"); def block(*) = nil; def unblock(*) = nil; def kernel_sleep(*) = nil; def io_wait(*) = nil; def fiber_interrupt(*) = nil; def fiber(&b) = Fiber.new(&b).tap(&:resume); end; Fiber.set_scheduler(Sch.new); raise "main""#,
            "-e:1:in 'Sch#close': sclose (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n-e:1:in '<main>': main (RuntimeError)\n",
            1,
        ),
    ];
    for (script, stderr, status) in cases {
        let (got_stderr, got_status) = run_script(script);
        assert_eq!(
            (got_stderr.as_str(), got_status),
            (*stderr, *status),
            "{script}"
        );
    }
}

/// A read or a write of a non-blocking fiber whose scheduler has no hook
/// for it says that IO::Buffer is experimental, as one with the hook
/// does: CRuby makes the buffer before it asks the scheduler. The
/// warning comes before the system call, at the line of the operation
/// that makes one (the `close` that flushes, not the `write` that
/// buffers), once per process, and not for what CRuby does not hand to a
/// scheduler (`write_nonblock`, `IO.copy_stream`, a blocking fiber).
///
/// The expectations are what CRuby 4.0.9 prints for the fixture.
#[test]
fn io_buffer_warning_of_a_scheduler_without_hooks() {
    let fixture = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests/fixtures/scheduler_hookless.rb"
    );
    let cases: &[(&str, &str, &str)] = &[
        (
            "none",
            "sysread",
            "begin\nwarning[experimental] at 67: IO::Buffer is experiment\nend\nresult \"ab\"\n",
        ),
        (
            "none",
            "read",
            "begin\nwarning[experimental] at 68: IO::Buffer is experiment\nend\nresult \"ab\"\n",
        ),
        (
            "none",
            "gets_twice",
            "begin\nwarning[experimental] at 70: IO::Buffer is experiment\nend\nresult \"def\\n\"\n",
        ),
        (
            "none",
            "readpartial",
            "begin\nwarning[experimental] at 73: IO::Buffer is experiment\nend\nresult \"ab\"\n",
        ),
        (
            "none",
            "read_nonblock",
            "begin\nwarning[experimental] at ?: IO::Buffer is experiment\nend\nresult \"ab\"\n",
        ),
        (
            "none",
            "eof",
            "begin\nwarning[experimental] at 80: IO::Buffer is experiment\nend\nresult false\n",
        ),
        (
            "none",
            "file_read",
            "begin\nwarning[experimental] at 81: IO::Buffer is experiment\nend\nresult \"line1\\nline2\\nline3\\n\"\n",
        ),
        (
            "none",
            "foreach",
            "begin\nwarning[experimental] at 82: IO::Buffer is experiment\nend\nresult 3\n",
        ),
        (
            "none",
            "file_pread",
            "begin\nwarning[experimental] at 83: IO::Buffer is experiment\nend\nresult \"ine\"\n",
        ),
        (
            "none",
            "write",
            "begin\nwarning[experimental] at 84: IO::Buffer is experiment\nend\nresult 1\n",
        ),
        (
            "none",
            "write_sync",
            "begin\nwarning[experimental] at 87: IO::Buffer is experiment\nend\nresult 1\n",
        ),
        (
            "none",
            "puts",
            "begin\nwarning[experimental] at 91: IO::Buffer is experiment\nend\nresult nil\n",
        ),
        (
            "none",
            "syswrite",
            "begin\nwarning[experimental] at 93: IO::Buffer is experiment\nend\nresult 1\n",
        ),
        ("none", "write_nonblock", "begin\nend\nresult 1\n"),
        (
            "none",
            "file_write",
            "begin\nwritten\nwarning[experimental] at 100: IO::Buffer is experiment\nclosed\nend\nresult 0\n",
        ),
        ("none", "file_write_unflushed", "begin\nend\nresult 3\n"),
        (
            "none",
            "file_pwrite",
            "begin\nwarning[experimental] at 108: IO::Buffer is experiment\nend\nresult 3\n",
        ),
        ("none", "copy_stream", "begin\nend\nresult 18\n"),
        (
            "none",
            "gets_buffered",
            "begin\ngot\nend\nresult \"line3\\n\"\n",
        ),
        ("none", "sysread_buffered", "begin\nend\nresult IOError\n"),
        (
            "none",
            "read_nonblock_buffered",
            "begin\nend\nresult \"q\"\n",
        ),
        ("none", "blocking_fiber", "begin\nend\nresult \"ab\"\n"),
        ("none", "category_off", "begin\nend\nresult \"b\"\n"),
        (
            "none",
            "read_then_write",
            "begin\nwarning[experimental] at 133: IO::Buffer is experiment\nend\nresult \"b\"\n",
        ),
        (
            "r",
            "sysread",
            "begin\nwarning[experimental] at 67: IO::Buffer is experiment\nio_read\nend\nresult \"ab\"\n",
        ),
        (
            "r",
            "read",
            "begin\nwarning[experimental] at 68: IO::Buffer is experiment\nio_read\nend\nresult \"ab\"\n",
        ),
        (
            "r",
            "read_nonblock",
            "begin\nwarning[experimental] at ?: IO::Buffer is experiment\nio_read\nend\nresult \"ab\"\n",
        ),
        (
            "r",
            "file_read",
            "begin\nwarning[experimental] at 81: IO::Buffer is experiment\nio_read\nio_read\nend\nresult \"line1\\nline2\\nline3\\n\"\n",
        ),
        (
            "r",
            "write_sync",
            "begin\nwarning[experimental] at 87: IO::Buffer is experiment\nend\nresult 1\n",
        ),
        (
            "r",
            "read_then_write",
            "begin\nwarning[experimental] at 133: IO::Buffer is experiment\nio_read\nio_read\nend\nresult \"b\"\n",
        ),
        (
            "r",
            "file_pread",
            "begin\nwarning[experimental] at 83: IO::Buffer is experiment\nend\nresult \"ine\"\n",
        ),
        (
            "w",
            "read",
            "begin\nwarning[experimental] at 68: IO::Buffer is experiment\nend\nresult \"ab\"\n",
        ),
        (
            "w",
            "write_sync",
            "begin\nwarning[experimental] at 87: IO::Buffer is experiment\nio_write\nend\nresult 1\n",
        ),
        (
            "w",
            "syswrite",
            "begin\nwarning[experimental] at 93: IO::Buffer is experiment\nio_write\nend\nresult 1\n",
        ),
        (
            "w",
            "file_write",
            "begin\nwritten\nwarning[experimental] at 100: IO::Buffer is experiment\nio_write\nclosed\nend\nresult 0\n",
        ),
        (
            "w",
            "read_then_write",
            "begin\nwarning[experimental] at 133: IO::Buffer is experiment\nio_write\nend\nresult \"b\"\n",
        ),
        (
            "rw",
            "read_then_write",
            "begin\nwarning[experimental] at 133: IO::Buffer is experiment\nio_read\nio_write\nio_read\nend\nresult \"b\"\n",
        ),
        (
            "rw",
            "file_pwrite",
            "begin\nwarning[experimental] at 108: IO::Buffer is experiment\nend\nresult 3\n",
        ),
        (
            "p",
            "file_pread",
            "begin\nwarning[experimental] at 83: IO::Buffer is experiment\nio_pread\nend\nresult \"ine\"\n",
        ),
        (
            "p",
            "file_pwrite",
            "begin\nwarning[experimental] at 108: IO::Buffer is experiment\nio_pwrite\nend\nresult 3\n",
        ),
        (
            "p",
            "read",
            "begin\nwarning[experimental] at 68: IO::Buffer is experiment\nend\nresult \"ab\"\n",
        ),
    ];
    for (hooks, op, expected) in cases {
        let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
            .env_remove("RUBYOPT")
            .env_remove("RUBYLIB")
            .args(["--disable=gems", fixture, hooks, op])
            .output()
            .expect("spawn monoruby");
        assert_eq!(
            (
                String::from_utf8_lossy(&out.stdout).as_ref(),
                String::from_utf8_lossy(&out.stderr).as_ref(),
                out.status.code()
            ),
            (*expected, "", Some(0)),
            "{hooks} {op}"
        );
    }
}

/// `Proc#binding` raises for a Proc whose body is no Ruby code of the
/// program: the ones `Hash#to_proc`, `Proc#curry`, `Proc#>>` and
/// `Method#<<` make, and a block the core hands to a program's `each`.
/// The Procs of a method (`Method#to_proc`, `Enumerator::Yielder#to_proc`)
/// have one.
#[test]
fn binding_of_a_proc_of_the_core() {
    run_test(
        r##"
        def t
          yield.class
        rescue ArgumentError => e
          e.message
        end
        class Each
          include Enumerable
          def each(&block)
            @block = block
            yield 1
          end
          attr_reader :block
        end
        def handed
          e = Each.new
          yield e
          e.block
        end
        yielder = nil
        Enumerator.new { |y| yielder = y }.next rescue nil
        define_singleton_method(:dm) { }
        [
          t { {a: 1}.to_proc.binding },
          t { :upcase.to_proc.binding },
          t { lambda(&:upcase).binding },
          t { proc { |a, b| }.curry.binding },
          t { proc { }.curry.binding },
          t { method(:t).to_proc.curry.binding },
          t { method(:p).curry.binding },
          t { method(:p).curry(2).binding },
          t { (proc { } >> proc { }).binding },
          t { (proc { } << proc { }).binding },
          t { (lambda { } >> proc { }).binding },
          t { (method(:p) >> method(:p)).binding },
          t { (method(:p) << method(:p)).binding },
          t { (method(:p) << proc { }).binding },
          t { handed { |e| e.each_entry { } }.binding },
          t { handed { |e| e.each_slice(1) { } }.binding },
          t { handed { |e| e.map { } }.binding },
          t { handed { |e| e.first }.binding },
          t { handed { |e| e.to_a }.binding },
          t { handed { |e| e.each_with_index { } }.binding },
          t { handed { |e| e.sort_by { 1 } }.binding },
          t { handed { |e| e.lazy.map { }.first }.binding },
          # Ruby code of the program, and methods.
          t { handed { |e| e.each { } }.binding },
          t { proc { }.binding },
          t { lambda { }.binding },
          t { method(:p).to_proc.binding },
          t { method(:dm).to_proc.binding },
          t { yielder.to_proc.binding },
          yielder.to_proc.binding.receiver.equal?(yielder),
        ]
        "##,
    );
}

/// `Proc#curry` makes a curried lambda for an arity of 0 as well, as
/// CRuby's `proc_curry` does: it is another object than the receiver, a
/// lambda where the receiver is one, with the arity and the parameters
/// of a curried Proc, and one call with whatever it is given calls the
/// receiver.
#[test]
fn curry_with_an_arity_of_zero() {
    run_test(
        r##"
        pr = proc { |*a| a }
        c = pr.curry
        l = lambda { 5 }
        d = l.curry
        e = proc { |a, b| [a, b] }.curry(0)
        f = lambda { |*a| a }.curry
        g = lambda { |a = 1| a }.curry
        def m = 7
        [
          c.equal?(pr), c.lambda?, c.arity, c.parameters, c.call, c.call(1, 2), c.(3),
          d.equal?(l), d.lambda?, d.arity, d.call,
          (lambda { |a| a }.curry(0) rescue $!.message),
          e.call, e.call(1), e.call(1, 2, 3),
          f[], f[1],
          g.lambda?, g.arity, g[], g.(4),
          method(:m).curry.lambda?, method(:m).curry.call, method(:m).curry.arity,
        ]
        "##,
    );
}
