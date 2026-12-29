//! Five small differences from CRuby found while going through what is
//! left of ruby/spec: `Kernel#test` (#3273), `Process.clock_gettime`
//! (#3274), supplementary groups in the file tests (#3271), and a stream
//! closed under a thread that waits on it (#3270). #3272 (`spawn` and
//! `O_NONBLOCK`) needs a process of its own and is in `spawn_fds.rs`.

use monoruby::tests::*;

/// `test`'s command is the first byte of a String or the low byte of an
/// Integer; the number of files is checked once the command is known;
/// `O` is the real uid; `=` `<` `>` answer false for a missing file, and
/// `M` `A` `C` name `test` in their error.
#[test]
fn kernel_test_commands() {
    run_test(
        r##"
    def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
    f = "/tmp/monoruby_test_3273_#{$$}"
    g = "/tmp/monoruby_test_3273_missing"
    File.write(f, "abc")
    i = Object.new; def i.to_int = 101
    s = Object.new; def s.to_str = "e"
    res = [
      t { test }, t { test(?e) }, t { test(?e, f, f) }, t { test(?=, f) }, t { test(?-, f) },
      t { test(?-, f, f, f) }, t { test(?M) }, t { test(?M, f, f) },
      t { test(:e, f) }, t { test("", f) }, t { test(nil, f) }, t { test(101, f) },
      t { test(101.9, f) }, t { test(256 + 101, f) }, t { test(-155, f) }, t { test(s, f) },
      t { test(i, f) }, t { test("ex", f) },
      t { test("'", f) }, t { test("\\", f) }, t { test("\x01", f) }, t { test(0, f) },
      t { test(" ", f) }, t { test("\x7f") }, t { test("q", f, f, f) },
      t { test(?O, f) }, t { test(?O, g) }, t { test(?o, f) }, t { test(?O, File.open(f)) },
      t { test(?M, g) }, t { test(?A, g) }, t { test(?C, g) }, t { test(?M, f).class },
      t { test(?M, f) == File.mtime(f) }, t { test(?A, f) == File.atime(f) },
      t { test(?C, f) == File.ctime(f) },
      t { test(?=, g, f) }, t { test(?=, f, g) }, t { test(?<, g, f) }, t { test(?>, f, g) },
      t { test(?=, f, f) }, t { test(?<, f, f) }, t { test(?>, f, f) }, t { test(?=, f, 1) },
      t { test(?-, g, f) }, t { test(?-, f, f) }, t { test(?-, f, "/") },
      t { test(?s, f) }, t { test(?s, g) }, t { test(?z, f) }, t { test(?z, g) },
      t { test(?e, f) }, t { test(?e, g) }, t { test(?f, f) }, t { test(?d, "/") },
      t { test(?d, f) }, t { test(?l, f) }, t { test(?p, f) }, t { test(?S, f) },
      t { test(?b, f) }, t { test(?c, f) }, t { test(?c, "/dev/null") }, t { test(?u, f) },
      t { test(?g, f) }, t { test(?k, f) }, t { test(?G, f) }, t { test(?r, f) },
      t { test(?R, f) }, t { test(?w, f) }, t { test(?W, f) }, t { test(?x, f) },
      t { test(?X, f) }, t { test(?e, 1) },
      method(:test).arity, Kernel.test(?e, f),
    ]
    File.delete(f)
    res
    "##,
    );
}

/// A clock the system refuses is `Errno::EINVAL` naming the clock as it
/// was given, the clock is looked at before the unit, and the clocks
/// named by a Symbol are emulated with other functions.
#[test]
fn clock_gettime_clocks() {
    run_test(
        r##"
    def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
    syms = %i[GETTIMEOFDAY_BASED_CLOCK_REALTIME TIME_BASED_CLOCK_REALTIME
              TIMES_BASED_CLOCK_MONOTONIC GETRUSAGE_BASED_CLOCK_PROCESS_CPUTIME_ID
              TIMES_BASED_CLOCK_PROCESS_CPUTIME_ID CLOCK_BASED_CLOCK_PROCESS_CPUTIME_ID]
    res = syms.map do |s|
      [t { Process.clock_gettime(s).class }, t { Process.clock_gettime(s, :nanosecond).class },
       t { Process.clock_gettime(s, :float_millisecond).class }, t { Process.clock_getres(s) },
       t { Process.clock_gettime(s, :bogus) }]
    end
    now = Time.now.to_f
    cpu = Process.clock_gettime(Process::CLOCK_PROCESS_CPUTIME_ID)
    a = Process.clock_gettime(:TIMES_BASED_CLOCK_MONOTONIC)
    res << [
      (Process.clock_gettime(:GETTIMEOFDAY_BASED_CLOCK_REALTIME) - now).abs < 60,
      (Process.clock_gettime(:TIME_BASED_CLOCK_REALTIME) - now).abs < 60,
      Process.clock_gettime(:TIME_BASED_CLOCK_REALTIME, :nanosecond) % 1_000_000_000,
      Process.clock_gettime(:GETTIMEOFDAY_BASED_CLOCK_REALTIME, :nanosecond) % 1_000,
      syms[3..].map { |s| v = Process.clock_gettime(s); v > 0 && (v - cpu).abs < 60 },
      Process.clock_gettime(:TIMES_BASED_CLOCK_MONOTONIC) >= a,
    ]
    res << [
      t { Process.clock_gettime(99999) }, t { Process.clock_gettime(99999, :bogus) },
      t { Process.clock_gettime(Process::CLOCK_REALTIME, :bogus) },
      t { Process.clock_gettime(Process::CLOCK_REALTIME, "second") },
      t { Process.clock_gettime(Process::CLOCK_REALTIME, nil).class },
      t { Process.clock_gettime(:FOO) }, t { Process.clock_gettime(:FOO, :bogus) },
      t { Process.clock_gettime(:"a b") }, t { Process.clock_gettime("x") },
      t { Process.clock_gettime(nil) }, t { Process.clock_gettime(1.5).class },
      t { Process.clock_gettime }, t { Process.clock_gettime(2**70) },
      t { Process.clock_getres(99999) }, t { Process.clock_getres(:FOO) },
      t { Process.clock_getres("x") }, t { Process.clock_getres(nil) },
      t { Process.clock_getres(99999, :bogus) }, t { Process.clock_getres(:FOO, :bogus) },
      t { Process.clock_getres(Process::CLOCK_REALTIME, :bogus) },
    ]
    res
    "##,
    );
}

/// The Mach clock exists on macOS only, so what it answers is the host's.
#[test]
fn clock_gettime_mach_absolute_time() {
    run_test_once_live(
        r##"
    def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
    s = :MACH_ABSOLUTE_TIME_BASED_CLOCK_MONOTONIC
    a = t { Process.clock_gettime(s) }
    b = t { Process.clock_gettime(s) }
    [a.class, a.is_a?(Float) ? b >= a : a, t { Process.clock_gettime(s, :nanosecond).class },
     t { Process.clock_getres(s) }, t { Process.clock_getres(s, :nanosecond) },
     t { Process.clock_getres(s, :float_microsecond) }, t { Process.clock_getres(s, :bogus) }]
    "##,
    );
}

/// A group of the process is its effective gid or one of its
/// supplementary groups: `grpowned?` in its three spellings, and the
/// permission bits `File::Stat#readable?` and its relatives look at. What
/// the groups are is the host's (a GitHub runner has several, root in a
/// container none), so this is compared with a live CRuby.
#[test]
fn file_tests_know_supplementary_groups() {
    run_test_live(
        r##"
    f = "/tmp/monoruby_test_3271_#{$$}_#{Thread.current.object_id}"
    File.write(f, "")
    res = [File.grpowned?(f), FileTest.grpowned?(f), File.stat(f).grpowned?, test(?G, f)]
    stat = ->(mode) do
      File.chmod(mode, f)
      s = File.stat(f)
      [s.readable?, s.writable?, s.executable?, s.readable_real?, s.writable_real?, s.executable_real?]
    end
    res << stat.(0070) << stat.(0700) << stat.(0007) << stat.(0000)
    (Process.groups - [Process.egid]).each do |g|
      File.chown(nil, g, f)
      res << [File.grpowned?(f), FileTest.grpowned?(f), File.stat(f).grpowned?, test(?G, f)]
      res << stat.(0070) << stat.(0700) << stat.(0007)
    end
    File.delete(f)
    # Files of other users and groups, whoever runs this.
    %w[/ /etc/passwd /tmp /dev/null].each do |path|
      s = File.stat(path)
      res << [File.grpowned?(path), s.grpowned?, s.readable?, s.writable?, s.executable?]
    end
    res
    "##,
    );
}

/// A thread that waits on a stream another thread closes is told so; a
/// stream that was closed before the call is still "closed stream", and
/// the thread's next wait is not affected.
#[test]
fn stream_closed_in_another_thread() {
    run_test_once(
        r##"
    require "socket"
    res = []
    blocked = ->(io, &blk) do
      t = Thread.new { begin; blk.call; rescue IOError => e; [e.class, e.message]; end }
      Thread.pass until t.status == "sleep"
      io.close
      t.value
    end
    r, w = IO.pipe
    res << blocked.(r) { r.read }
    r, w = IO.pipe
    res << blocked.(r) { r.gets }
    r, w = IO.pipe
    res << blocked.(r) { r.wait_readable }
    r, w = IO.pipe
    res << blocked.(r) { r.readpartial(10) }
    r, w = IO.pipe
    res << blocked.(w) { loop { w.write("x" * 65536) } }
    s = TCPServer.new("127.0.0.1", 0)
    res << blocked.(s) { s.accept }
    r, w = IO.pipe
    r.close
    res << (begin; r.read; rescue IOError => e; e.message; end)
    r, w = IO.pipe
    r2, w2 = IO.pipe
    t = Thread.new { a = begin; r.read; rescue IOError => e; e.message; end; [a, r2.read] }
    Thread.pass until t.status == "sleep"
    r.close
    w2.write("ok"); w2.close
    res << t.value
    res
    "##,
    );
}
