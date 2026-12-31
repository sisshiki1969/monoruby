//! A read or a write that waits for a pipe goes on with its system calls
//! in the wait, without the GVL (#3311, #3344;
//! `builtins/io/unlocked.rs`). What the operation answers, and what
//! happens to a thread that is killed, raised at, or has its stream
//! closed while it is there, stay as they are.
extern crate monoruby;
use monoruby::tests::*;

/// Megabytes through a pipe between two threads, which holds 64 KiB:
/// read to the end and in pieces of sizes around the pipe's.
#[test]
fn every_byte_arrives() {
    run_test_once(
        r##"
        block = (0...65_521).map { |i| (i * 7 + i / 251) % 256 }.pack("C*")
        src = block * 24
        res = []

        r, w = IO.pipe
        r.binmode; w.binmode
        th = Thread.new { n = w.write(src); w.close; n }
        got = r.read
        res << (got == src) << got.encoding.to_s << (th.value == src.bytesize) << r.read << r.read(10)
        r.close

        [4096, 65_536, 65_537, 300_000, src.bytesize, src.bytesize + 1].each do |n|
          r, w = IO.pipe
          r.binmode; w.binmode
          th = Thread.new { w.write(src); w.close }
          sizes = []
          got = "".b
          while (c = r.read(n))
            sizes << c.bytesize
            got << c
          end
          th.join
          r.close
          res << [n, got == src, sizes[0..-2].all? { |s| s == n }, sizes.size]
        end

        # The main thread writes, another reads.
        r, w = IO.pipe
        r.binmode; w.binmode
        th = Thread.new { r.read }
        res << w.write(src)
        w.close
        res << (th.value == src)
        r.close

        # A read into a buffer the caller gives, and one after some bytes
        # were pushed back.
        r, w = IO.pipe
        r.binmode; w.binmode
        th = Thread.new { w.write(src); w.close }
        buf = "old".b
        r.ungetc("zz")
        x = r.read(200_000, buf)
        res << x.equal?(buf) << (buf == "zz".b + src[0, 199_998])
        res << (r.read == src[199_998..])
        th.join
        r.close
        res
        "##,
    );
}

/// The ways of writing: several strings in one `write`, `<<`, `printf`,
/// `print`, `puts`, `syswrite`, and a write that is buffered.
#[test]
fn every_way_of_writing() {
    run_test_once(
        r##"
        a = "a" * 150_000
        b = "b" * 70_001
        c = "c" * 3
        res = []
        through = lambda do |&writer|
          r, w = IO.pipe
          th = Thread.new { x = writer.call(w); w.close; x }
          got = r.read
          r.close
          x = th.value
          [x.is_a?(IO) ? :io : x, got]
        end
        x, got = through.call { |w| w.write(a, b, c) }
        res << x << (got == a + b + c)
        x, got = through.call { |w| w << a << b << c }
        res << x << (got == a + b + c)
        x, got = through.call { |w| w.printf("%s-%s-%d", a, b, 42) }
        res << x << (got == "#{a}-#{b}-42")
        x, got = through.call { |w| w.print(a, b) }
        res << x << (got == a + b)
        x, got = through.call { |w| w.puts(a, b) }
        res << x << (got == "#{a}\n#{b}\n")
        x, got = through.call { |w| w.sync = false; w.write(a); w.write(b); w.flush; :flushed }
        res << x << (got == a + b)
        x, got = through.call { |w| n = 0; n += w.syswrite(a[n..]) while n < a.bytesize; n }
        res << x << (got == a)
        x, got = through.call { |w| 300.times { |i| w.write(i.to_s * 1000) }; :pieces }
        res << x << (got == (0...300).map { |i| i.to_s * 1000 }.join)
        res
        "##,
    );
}

/// A reader of more than the stream has: what there is, then nil. The
/// writer hands its bytes over in parts, with the reader waiting between.
#[test]
fn the_end_of_the_stream() {
    run_test_once(
        r##"
        res = []
        r, w = IO.pipe
        th = Thread.new { r.read(1 << 20) }
        Thread.pass until th.status == "sleep"
        w.write("a" * 1000)
        Thread.pass until th.status == "sleep"
        w.write("b" * 100_000)
        Thread.pass until th.status == "sleep"
        w.close
        x = th.value
        res << x.bytesize << x.count("a") << x.count("b") << r.read(5) << r.read << r.eof?
        r.close

        # A reader that is satisfied before the stream ends leaves the rest.
        r, w = IO.pipe
        th = Thread.new { [r.read(70_000).bytesize, r.read(5)] }
        Thread.pass until th.status == "sleep"
        w.write("c" * 70_000 + "defgh" + "tail")
        res << th.value << r.readpartial(100)
        w.close
        res << r.read
        r.close

        # Nothing at all.
        r, w = IO.pipe
        th = Thread.new { [r.read, r.read(3)] }
        Thread.pass until th.status == "sleep"
        w.close
        res << th.value
        r.close
        res
        "##,
    );
}

/// `Thread#kill` and `Thread#raise` reach a thread that waits to read or
/// to write, and the stream works afterwards.
#[test]
fn a_waiting_thread_is_killed_or_raised_at() {
    run_test_once(
        r##"
        res = []
        r, w = IO.pipe
        th = Thread.new { r.read(100) }
        Thread.pass until th.status == "sleep"
        th.kill
        th.join
        res << th.alive? << th.value
        th = Thread.new do
          r.read(100)
        rescue => e
          [e.class, e.message]
        end
        Thread.pass until th.status == "sleep"
        th.raise(ArgumentError, "to the reader")
        res << th.value
        th = Thread.new do
          r.read
        rescue => e
          [e.class, e.message]
        end
        Thread.pass until th.status == "sleep"
        th.raise(ArgumentError, "to the reader of all")
        res << th.value
        w.write("abc")
        w.close
        res << r.read
        r.close

        r, w = IO.pipe
        big = "x" * 1_000_000
        th = Thread.new do
          w.write(big)
        rescue => e
          [e.class, e.message]
        end
        Thread.pass until th.status == "sleep"
        th.raise(ArgumentError, "to the writer")
        res << th.value
        th = Thread.new { w.write(big) }
        Thread.pass until th.status == "sleep"
        th.kill
        th.join
        res << th.alive? << th.value
        th = Thread.new do
          w << big
        rescue => e
          [e.class, e.message]
        end
        Thread.pass until th.status == "sleep"
        th.raise(IOError, "to the one that appends")
        res << th.value
        # The pipe is full of what the writers got in, and still open.
        w.close
        res << r.read.squeeze
        r.close
        res
        "##,
    );
}

/// A stream closed by another thread while one waits on it: IOError for
/// the waiting thread, as before; a writer whose reader is gone gets
/// EPIPE.
#[test]
fn the_stream_is_closed_under_the_wait() {
    run_test_once(
        r##"
        res = []
        attempt = lambda do |&blk|
          Thread.new do
            blk.call
          rescue => e
            [e.class, e.message]
          end
        end
        r, w = IO.pipe
        th = attempt.call { r.read(100) }
        Thread.pass until th.status == "sleep"
        r.close
        res << th.value
        w.close

        r, w = IO.pipe
        th = attempt.call { r.read }
        Thread.pass until th.status == "sleep"
        w.write("some")
        Thread.pass until th.status == "sleep"
        r.close
        res << th.value
        w.close

        r, w = IO.pipe
        th = attempt.call { w.write("x" * 1_000_000) }
        Thread.pass until th.status == "sleep"
        w.close
        res << th.value
        r.close

        r, w = IO.pipe
        th = attempt.call { w.write("x" * 1_000_000) }
        Thread.pass until th.status == "sleep"
        r.close
        res << th.value[0]
        w.close

        # The reader takes a part, then leaves.
        r, w = IO.pipe
        th = attempt.call { w.write("x" * 1_000_000) }
        Thread.pass until th.status == "sleep"
        res << r.read(200_000).bytesize
        Thread.pass until th.status == "sleep"
        r.close
        res << th.value[0]
        w.close

        io = IO.popen("cat", "r+")
        th = attempt.call { io.read(100) }
        Thread.pass until th.status == "sleep"
        io.close
        res << th.value
        res
        "##,
    );
}

/// A child's pipe: one thread feeds it while another reads what it
/// answers, both in megabytes.
#[test]
fn a_child_fed_by_one_thread_and_read_by_another() {
    run_test_once(
        r##"
        block = (0...65_521).map { |i| (i * 11 + i / 127) % 256 }.pack("C*")
        src = block * 16
        res = []
        io = IO.popen("cat", "r+b")
        th = Thread.new { n = io.write(src); io.close_write; n }
        got = io.read
        res << (got == src) << th.value << io.read(1)
        io.close

        io = IO.popen("cat", "r+b")
        th = Thread.new { x = "".b; while (c = io.read(100_000)); x << c; end; x }
        res << io.write(src)
        io.close_write
        res << (th.value == src)
        io.close

        IO.popen(["cat"], "wb", out: File::NULL) { |out| res << out.write(src) }
        res
        "##,
    );
}

/// A socket pair, whose descriptors are non-blocking as well.
#[test]
fn a_socket_pair_between_two_threads() {
    run_test_once(
        r##"
        require "socket"
        block = (0...65_521).map { |i| (i * 13 + i / 97) % 256 }.pack("C*")
        src = block * 16
        res = []
        a, b = UNIXSocket.pair
        th = Thread.new { n = a.write(src); a.close_write; n }
        got = b.read
        res << (got == src) << th.value
        th = Thread.new { n = b.write(src); b.close; n }
        x = "".b
        while (c = a.read(123_457)); x << c; end
        res << (x == src) << th.value
        a.close
        res
        "##,
    );
}

/// Two threads that read one pipe to its end share what comes; none of
/// it is lost or doubled.
#[test]
fn two_readers_of_one_pipe() {
    run_test_once(
        r##"
        src = (0...1_000_000).map { |i| i % 251 }.pack("C*")
        r, w = IO.pipe
        r.binmode; w.binmode
        readers = 2.times.map { Thread.new { r.read } }
        Thread.pass until readers.all? { |t| t.status == "sleep" }
        w.write(src)
        w.close
        parts = readers.map(&:value)
        r.close
        sum = Array.new(251, 0)
        parts.each { |part| part.each_byte { |c| sum[c] += 1 } }
        want = Array.new(251, 0)
        src.each_byte { |c| want[c] += 1 }
        [parts.sum(&:bytesize) == src.bytesize, sum == want]
        "##,
    );
}

/// A stream with an `IO#timeout` waits within it, as before.
#[test]
fn a_timeout_bounds_the_wait() {
    run_test_once(
        r##"
        res = []
        r, w = IO.pipe
        r.timeout = 0.05
        res << begin
          r.read(100)
        rescue IO::TimeoutError => e
          e.class
        end
        th = Thread.new { sleep 0.01; w.write("d" * 97); w.close }
        r.timeout = 10
        res << r.read(200).bytesize
        th.join
        r.close

        r, w = IO.pipe
        w.timeout = 0.05
        res << begin
          w.write("x" * 1_000_000)
        rescue IO::TimeoutError => e
          e.class
        end
        r.close
        w.close
        res
        "##,
    );
}

/// What a read had taken from the pipe when its thread was interrupted
/// is still the next of the stream. (CRuby drops what `IO#read` had in
/// its own string.)
#[test]
fn an_interrupted_read_loses_nothing() {
    let res = run_test_no_result_check(
        r##"
        ok = []
        r, w = IO.pipe
        th = Thread.new do
          r.read(1_000_000)
        rescue ArgumentError
          :raised
        end
        Thread.pass until th.status == "sleep"
        w.write("a" * 200_000)
        # Until the waiting read has emptied the pipe.
        Thread.pass while IO.select([r], nil, nil, 0)
        th.raise(ArgumentError)
        ok << (th.value == :raised)
        w.write("b" * 10)
        w.close
        x = r.read
        ok << (x.bytesize == 200_010) << (x.count("a") == 200_000) << x.end_with?("b" * 10)

        # And what a write got in is counted once.
        r, w = IO.pipe
        th = Thread.new do
          w.write("c" * 500_000)
        rescue ArgumentError
          :raised
        end
        Thread.pass until th.status == "sleep"
        got = r.read(300_000)
        Thread.pass until th.status == "sleep"
        th.raise(ArgumentError)
        ok << (th.value == :raised)
        w.close
        rest = r.read
        ok << (got.bytesize == 300_000) << (rest.bytesize <= 200_000) << ((got + rest).count("c") == got.bytesize + rest.bytesize)
        ok.all? || ok
        "##,
    );
    assert_eq!(res, monoruby::Value::bool(true));
}

/// A pipe next to a thread that computes (#3344): the thread at the pipe
/// does not need the GVL for every 64 KiB, so it is not held up for a
/// time slice each. (The time is not asserted; before, these 8 MB took a
/// second and a half.)
#[test]
fn next_to_a_thread_that_computes() {
    let res = run_test_no_result_check(
        r##"
        src = ("0123456789abcdef" * 4096 * 8) * 16
        stop = false
        busy = Thread.new { i = 0; i += 1 until stop; :stopped }
        ok = []
        r, w = IO.pipe
        th = Thread.new { w.write(src); w.close }
        ok << (r.read == src)
        th.join
        r.close
        r, w = IO.pipe
        th = Thread.new { r.read }
        w.write(src)
        w.close
        ok << (th.value == src)
        r.close
        stop = true
        ok << (busy.value == :stopped)
        ok.all? || ok
        "##,
    );
    assert_eq!(res, monoruby::Value::bool(true));
}

fn monoruby() -> std::process::Command {
    let mut cmd = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"));
    cmd.arg("--disable=gems");
    cmd
}

/// A signal that arrives while the main thread reads or writes in the
/// wait runs its handler there and then, not when the operation is
/// done. In a process of its own, as the signal is the process's.
#[test]
fn a_trap_handler_runs_during_the_wait() {
    let output = monoruby()
        .args([
            "-e",
            r#"
            def handled_within(seconds)
              limit = Process.clock_gettime(Process::CLOCK_MONOTONIC) + seconds
              Thread.pass until $got || Process.clock_gettime(Process::CLOCK_MONOTONIC) > limit
              !!$got
            end
            main = Thread.current
            trap("USR1") { $got = :usr1 }

            r, w = IO.pipe
            in_wait = nil
            th = Thread.new do
              Thread.pass until main.status == "sleep"
              w.write("a" * 100_000)
              Process.kill("USR1", Process.pid)
              in_wait = handled_within(20)
              w.write("b" * 100_000)
              w.close
            end
            x = r.read
            th.join
            p [:read, $got, in_wait, x.bytesize]

            $got = nil
            r, w = IO.pipe
            th = Thread.new do
              Thread.pass until main.status == "sleep"
              x = r.read(100_000)
              Process.kill("USR1", Process.pid)
              in_wait = handled_within(20)
              x << r.read
            end
            n = w.write("c" * 1_000_000)
            w.close
            p [:write, $got, in_wait, n, th.value.bytesize]
            "#,
        ])
        .output()
        .expect("failed to spawn monoruby");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "[:read, :usr1, true, 200000]\n[:write, :usr1, true, 1000000, 1000000]\n",
        "{stderr}"
    );
}
