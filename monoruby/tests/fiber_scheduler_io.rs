//! IO waits through a fiber scheduler, and what `IO#close` does to them.

use monoruby::tests::*;
use std::process::Command;

fn monoruby(code: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("-e")
        .arg(code)
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

/// `TCPServer#accept` with no client, in a non-blocking fiber with a
/// scheduler: the wait goes through `io_wait(server, IO::READABLE, nil)`;
/// a false answer is IO::TimeoutError, a ready answer retries the accept.
#[test]
fn tcpserver_accept_waits_through_the_fiber_scheduler() {
    let out = monoruby(
        r#"
        require "socket"
        class Sched
          attr_reader :events
          attr_accessor :answer
          def initialize = (@events = []; @answer = true)
          def block(*) = Fiber.yield
          def unblock(*) = nil
          def kernel_sleep(*) = Fiber.yield
          def close = nil
          def io_wait(io, events, timeout)
            @events << [io.class, events, timeout]
            Fiber.yield
            @answer
          end
        end
        server = TCPServer.new("127.0.0.1", 0)
        sched = Sched.new
        Fiber.set_scheduler(sched)
        f = Fiber.new(blocking: false) { server.accept }
        f.resume
        p sched.events, f.alive?
        sched.answer = false
        p((begin; f.resume; rescue IO::TimeoutError => e; e.class; end))
        sched.answer = IO::READABLE
        g = Fiber.new(blocking: false) { server.accept }
        g.resume
        client = TCPSocket.new("127.0.0.1", server.addr[1])
        # The scheduler answers "ready" without a look at the socket, so
        # the connection has to be in the accept queue first (#2973).
        IO.select([server], nil, nil, 5)
        p g.resume.class
        client.close
        Fiber.set_scheduler(nil)
        server.close
        "#,
    );
    assert_eq!(
        out,
        "[[TCPServer, 1, nil]]\ntrue\nIO::TimeoutError\nTCPSocket\n"
    );
}

/// A scheduler with an event loop, run in a thread of its own by `sched`,
/// which answers what the block appends to its log. What a scheduler is
/// told of a close is not in the log: CRuby calls `fiber_interrupt` twice
/// for a fiber in `IO#read`, once for the read and once for its wait.
/// The pipes that a test only waits on are kept in `$pipe`: a collected
/// write end would be an end of file.
const SCHEDULER: &str = r##"
    require "socket"
    class Loop
      attr_reader :waits, :interrupts
      def initialize
        @readable, @writable, @waiting, @blocked = {}, {}, {}, {}
        @ready, @waits, @interrupts, @lock = [], [], [], Thread::Mutex.new
        @urgent = IO.pipe
      end
      def now = Process.clock_gettime(Process::CLOCK_MONOTONIC)
      def scheduler_close
        until [@readable, @writable, @waiting, @blocked, @ready].all?(&:empty?)
          limit = @ready.empty? ? @waiting.values.min&.then { |t| [t - now, 0].max } : 0
          # An IO closed while it is watched is an IOError here.
          r, w, = begin
            IO.select(@readable.keys + [@urgent[0]], @writable.keys, [], limit)
          rescue IOError
            nil
          end
          # An interrupt goes ahead of what `select` found: a popen stream
          # with its write side closed is looked at by its read side, which
          # macOS calls writable.
          ready = @lock.synchronize { found = @ready; @ready = []; found }
          ready.each { |f, e| next unless f.alive?; e ? f.raise(e) : f.resume }
          r&.each { |io| io == @urgent[0] ? io.read_nonblock(100) : @readable.delete(io)&.resume(1) }
          w&.each { |io| @writable.delete(io)&.resume(4) }
          t = now
          @waiting.select { |_, at| at <= t }.each_key { |f| @waiting.delete(f); f.resume(false) }
        end
      end
      def io_wait(io, events, timeout)
        f = Fiber.current
        @waits << [io.class, events, timeout]
        @readable[io] = f if events & 1 != 0
        @writable[io] = f if events & 4 != 0
        @waiting[f] = now + timeout if timeout
        Fiber.yield
      ensure
        [@readable, @writable].each { |h| h.delete_if { |_, g| g == f } }
        @waiting.delete(f)
      end
      def kernel_sleep(time = nil) = (block(:sleep, time); true)
      def block(_, timeout = nil)
        f = Fiber.current
        timeout ? @waiting[f] = now + timeout : @blocked[f] = true
        Fiber.yield
      ensure
        @waiting.delete(f)
        @blocked.delete(f)
      end
      def wake(fiber, error)
        @lock.synchronize { @ready << [fiber, error] }
        @urgent[1].write_nonblock(".")
      end
      def unblock(_, fiber) = wake(fiber, nil)
      def fiber_interrupt(fiber, error)
        @interrupts << [error.class, error.message]
        wake(fiber, error)
      end
      def fiber(&block) = Fiber.new(blocking: false, &block).tap(&:resume)
    end
    class Deaf < Loop
      undef fiber_interrupt
    end
    def sched(loop = Loop.new)
      log = []
      Thread.new do
        Thread.current.report_on_exception = false
        $VERBOSE, verbose = nil, $VERBOSE
        Fiber.set_scheduler(loop)
        yield log
      ensure
        $VERBOSE = verbose
      end.join
      log
    end
    def attempt
      yield
    rescue => e
      [e.class, e.message]
    end
"##;

fn compare(code: &str) {
    run_test_with_prelude_rounds(code, SCHEDULER, 1);
}

/// Every operation that finds the descriptor not ready asks `io_wait`, and
/// a `#close` in another fiber ends it with the IOError.
#[test]
fn a_wait_goes_through_io_wait_and_ends_with_close() {
    compare(
        r##"
        ops = {
          wait: ->(r, _) { r.wait_readable },
          read: ->(r, _) { r.read },
          read_n: ->(r, _) { r.read(3) },
          readpartial: ->(r, _) { r.readpartial(3) },
          sysread: ->(r, _) { r.sysread(3) },
          gets: ->(r, _) { r.gets },
          getc: ->(r, _) { r.getc },
          getbyte: ->(r, _) { r.getbyte },
          each_line: ->(r, _) { r.each_line { } },
          eof: ->(r, _) { r.eof? },
          copy_stream: ->(r, _) { IO.copy_stream(r, File::NULL) },
          write: ->(_, w) { w.write("x" * 300_000) },
          syswrite: ->(_, w) { loop { w.syswrite("x" * 30_000) } },
          shl: ->(_, w) { loop { w << "x" * 30_000 } },
        }
        ops.map do |name, op|
          loop = Loop.new
          log = sched(loop) do |log|
            r, w = $pipe = IO.pipe
            io = %i[write syswrite shl].include?(name) ? w : r
            Fiber.schedule { log << attempt { op.(r, w) } << io.closed? }
            Fiber.schedule { log << io.close }
          end
          [name, log, loop.waits.uniq, loop.interrupts.uniq]
        end
        "##,
    );
}

#[test]
fn a_socket_wait_ends_with_close() {
    compare(
        r##"
        ops = {
          accept: -> { s = TCPServer.new("127.0.0.1", 0); [s, -> { s.accept }] },
          recv: -> { s, $peer = UNIXSocket.pair; [s, -> { s.recv(1) }] },
          read: -> { s, $peer = UNIXSocket.pair; [s, -> { s.read(1) }] },
        }
        ops.map do |name, make|
          loop = Loop.new
          log = sched(loop) do |log|
            io, op = make.()
            Fiber.schedule { log << attempt(&op) << io.closed? }
            Fiber.schedule { log << io.close }
          end
          [name, log, loop.waits.uniq, loop.interrupts.uniq]
        end
        "##,
    );
}

/// The fibers of one thread hand data to each other through pipes and
/// sockets, which nothing but `io_wait` lets them do.
#[test]
fn fibers_exchange_data() {
    compare(
        r##"
        res = []
        res << sched do |log|
          r, w = IO.pipe
          Fiber.schedule { log << r.read(6) << r.read }
          Fiber.schedule { w << "abc"; sleep 0.01; w << "def"; w.close }
        end
        res << sched do |log|
          r, w = IO.pipe
          Fiber.schedule { log << w.write("x" * 300_000); w.close }
          Fiber.schedule { log << r.read.size }
        end
        res << sched do |log|
          r, w = IO.pipe
          w.sync = false
          Fiber.schedule { w.write("x" * 65536); w.flush; w.write("y" * 9); w.flush; w.write("z"); w.close; log << :closed }
          Fiber.schedule { log << r.read.size }
        end
        res << sched do |log|
          server = TCPServer.new("127.0.0.1", 0)
          Fiber.schedule do
            c = server.accept
            while (l = c.gets)
              c.write l.upcase
            end
            c.close
            server.close
          end
          Fiber.schedule do
            c = TCPSocket.new("127.0.0.1", server.addr[1])
            c.puts "abc"
            log << c.gets
            c.puts "x" * 200_000
            log << c.gets.size
            c.close
          end
        end
        res << sched do |log|
          Fiber.schedule { log << IO.popen("sleep 0.02; echo hi", &:read) }
          Fiber.schedule { log << :other }
        end
        res
        "##,
    );
}

#[test]
fn the_ways_to_close() {
    compare(
        r##"
        res = []
        # Several waiters, `close_read` / `close_write`, the block of
        # `IO.pipe`, and a closer in another thread.
        res << sched do |log|
          r, w = $pipe = IO.pipe
          2.times { Fiber.schedule { log << attempt { r.wait_readable } } }
          Fiber.schedule { log << r.close }
        end
        res << sched do |log|
          r, w = $pipe = IO.pipe
          Fiber.schedule { log << attempt { r.read(1) } }
          Fiber.schedule { log << r.close_read << r.closed? }
        end
        res << sched do |log|
          r, w = $pipe = IO.pipe
          Fiber.schedule { log << attempt { w.write("x" * 300_000) } }
          Fiber.schedule { log << w.close_write << w.closed? }
        end
        res << sched do |log|
          Fiber.schedule do
            v = IO.pipe do |r, _|
              Fiber.schedule { log << attempt { r.read(1) } }
              :value
            end
            log << v
          end
        end
        res << sched do |log|
          Fiber.schedule do
            v = IO.popen("cat; exit 3", "r+") do |io|
              Fiber.schedule { log << attempt { io.read(1) } }
              :value
            end
            log << v << $?.exitstatus
          end
        end
        res << sched do |log|
          r, w = $pipe = IO.pipe
          t = nil
          Fiber.schedule { log << attempt { r.wait_readable } << t.value }
          t = Thread.new { sleep 0.05; r.close }
        end
        res
        "##,
    );
}

/// Where the answer is not CRuby's.
#[test]
fn closing_what_cannot_leave() {
    let out = monoruby(&format!(
        r##"{SCHEDULER}
        # The closer blocks the thread that the scheduler runs on: CRuby
        # waits for the reader there for good.
        p(sched do |log|
          r, w = $pipe = IO.pipe
          Fiber.schedule {{ log << attempt {{ r.read(1) }} }}
          log << r.close
        end)
        # A fiber that goes on after the IOError is raised in once.
        p(sched do |log|
          r, w = $pipe = IO.pipe
          Fiber.schedule {{ log << attempt {{ r.read(1) }}; sleep 0.01; log << attempt {{ r.read }} }}
          Fiber.schedule {{ log << r.close }}
        end)
        # Each side of a duplex pipe on its own.
        p(sched do |log|
          io = IO.popen("cat", "r+")
          Fiber.schedule {{ log << attempt {{ io.read(1) }} }}
          Fiber.schedule {{ log << io.close_read << io.closed?; io << "x"; io.close; log << $?.success? }} # SIGPIPE
        end)
        p(sched do |log|
          io = IO.popen("sleep 0.2", "r+")
          Fiber.schedule {{ log << attempt {{ io.write("x" * 300_000) }} }}
          Fiber.schedule {{ log << io.close_write << io.closed?; io.close }}
        end)
        # No `fiber_interrupt`: the thread of the waiting fiber gets the
        # IOError, here the closer's own.
        t = Thread.new do
          $VERBOSE = nil
          loop = Deaf.new
          def loop.scheduler_close = nil
          Fiber.set_scheduler(loop)
          r, w = $pipe = IO.pipe
          Fiber.schedule {{ r.read(1) }}
          Fiber.schedule {{ p attempt {{ r.close }}, r.closed? }}
        end
        t.join
        # The same from another thread.
        r, w = $pipe = IO.pipe
        t = Thread.new do
          $VERBOSE = nil
          loop = Deaf.new
          def loop.scheduler_close = nil
          Fiber.set_scheduler(loop)
          Fiber.schedule {{ r.read(1) }}
          p attempt {{ sleep 5 }}
        end
        sleep 0.1
        p r.close
        t.join
        "##
    ));
    let closed = r#"[IOError, "stream closed in another thread"]"#;
    assert_eq!(
        out,
        format!(
            "[nil, {closed}]\n\
             [{closed}, nil, [IOError, \"closed stream\"]]\n\
             [{closed}, nil, false, nil]\n\
             [{closed}, nil, false]\n\
             {closed}\ntrue\n\
             nil\n{closed}\n"
        )
    );
}

/// `IO#syswrite`, `#flush` and `#close` to a full pipe let the thread that
/// reads it run.
#[test]
fn a_full_pipe_does_not_stop_the_other_threads() {
    run_test_once(
        r##"
        res = []
        require "io/nonblock"
        fill = lambda do
          r, w = IO.pipe
          w.sync = false
          n = 0
          begin
            loop { n += w.write_nonblock("x" * 4096) }
          rescue IO::WaitWritable
          end
          w.nonblock = false
          [r, w, n]
        end
        r, w, full = fill.()
        t = Thread.new { sleep 0.02; r.read.size }
        n = 0
        n += w.syswrite("y" * (200_000 - n)) while n < 200_000
        w.close
        res << n << t.value - full
        r, w, full = fill.()
        t = Thread.new { sleep 0.02; r.read.size }
        w << "y" * 9
        w.flush
        w.write "z"
        w.close
        res << t.value - full
        # The last write is the close's own.
        r, w, full = fill.()
        t = Thread.new { sleep 0.02; r.read.size }
        w << "y" * 9
        res << w.close << t.value - full
        # An interrupted close leaves the stream open.
        r, w, full = fill.()
        w << "y" * 9
        t = Thread.new { w.close }
        t.report_on_exception = false
        sleep 0.02
        t.raise("stop")
        res << (t.join rescue $!.message) << w.closed?
        t = Thread.new { r.read.size }
        w.close
        res << t.value - full
        res
        "##,
    );
}

/// A close whose last write fails closes the stream all the same. In a
/// process of its own: a child that another test forks meanwhile would
/// hold the read end open.
#[test]
fn a_failed_flush_still_closes() {
    let out = monoruby(
        r##"
        r, w = IO.pipe
        w.sync = false
        r.close
        w << "x"
        p((w.close rescue $!.class), w.closed?, w.close)
        p((IO.pipe { |r, w| w.sync = false; r.close; w << "x" } rescue $!.class))
        r, w = IO.pipe
        r.close
        p((w.syswrite("x") rescue $!.message))
        io = IO.popen("exit 0", "r+")
        io.sync = false
        Process.wait(io.pid)
        io << "x"
        p((io.close_write rescue $!.class))
        "##,
    );
    assert_eq!(
        out,
        "Errno::EPIPE\ntrue\nnil\nErrno::EPIPE\n\"Broken pipe\"\nErrno::EPIPE\n"
    );
}

/// A scheduler that answers the interrupted wait instead of raising: the
/// operation finds the stream, or its side of it, closed.
#[test]
fn a_wait_answered_after_close() {
    compare(
        r##"
        class Early < Loop
          def io_wait(io, events, timeout) = (super; events)
          def fiber_interrupt(fiber, _) = wake(fiber, nil)
        end
        read = sched(Early.new) do |log|
          r, w = $pipe = IO.pipe
          Fiber.schedule { log << attempt { r.read(1) } }
          Fiber.schedule { log << r.close }
        end
        write = sched(Early.new) do |log|
          io = IO.popen("sleep 0.2", "r+")
          Fiber.schedule { log << attempt { io.write("x" * 300_000) } }
          Fiber.schedule { log << io.close_write << io.closed?; io.close }
        end
        [read, write]
        "##,
    );
}

/// A signal's handler makes the room that the main thread's `syswrite`
/// waits for, and two threads close the same stream: the one whose flush
/// waits for room is told that the other closed the stream under it, as
/// in CRuby (#3270).
#[test]
fn what_ends_the_wait_for_room() {
    let out = monoruby(
        r##"
        fill = lambda do
          r, w = IO.pipe
          w.sync = false
          n = 0
          begin
            loop { n += w.write_nonblock("x" * 4096) }
          rescue IO::WaitWritable
          end
          [r, w, n]
        end
        require "io/nonblock"
        r, w, full = fill.()
        w.nonblock = false
        trap(:USR1) { r.readpartial(full) }
        pid = fork { sleep 0.1; Process.kill(:USR1, Process.ppid) }
        p w.syswrite("y" * 10)
        Process.wait(pid)

        r, w, full = fill.()
        w << "z"
        closers = 2.times.map { Thread.new { begin; w.close; rescue IOError => e; e.message; end } }
        sleep 0.02
        n = r.read.size - full
        p n, closers.map(&:value).sort_by(&:to_s), w.closed?
        "##,
    );
    assert_eq!(
        out,
        "10\n1\n[nil, \"stream closed in another thread\"]\ntrue\n"
    );
}

/// What a scheduler's hook raises in the closes at the end of a block form
/// is what the call raises, and both ends are closed.
#[test]
fn a_hook_that_raises_in_a_close() {
    let out = monoruby(&format!(
        r##"{SCHEDULER}
        class Broken < Loop
          def fiber_interrupt(...) = (super; raise "broken")
        end
        ends = nil
        p(sched(Broken.new) do |log|
          Fiber.schedule {{ log << attempt {{ IO.pipe {{ |*e| ends = e; Fiber.schedule {{ log << attempt {{ e[0].read }} }}; :x }} }} }}
        end)
        p ends.map(&:closed?)
        "##
    ));
    assert_eq!(
        out,
        "[[RuntimeError, \"broken\"], [IOError, \"stream closed in another thread\"]]\n[true, true]\n"
    );
}

/// What waits for room in the pipe to the child of a duplex `popen` stream
/// gives the scheduler an IO of that side, the same one each time, whose
/// `#fileno` is the descriptor to watch; what waits on the stream itself
/// gives the stream (#3206).
#[test]
fn a_write_to_a_duplex_popen_waits_on_its_write_side() {
    compare(
        r##"
        class Watch < Loop
          attr_accessor :stream
          attr_reader :given
          def io_wait(io, events, timeout)
            seen = [io.equal?(stream), io.class, io.fileno == stream.fileno, io.closed?, io.sync, io.pid.nil?,
                    io.equal?(stream) || io.inspect == "#<IO:fd #{io.fileno}>", attempt { io.read_nonblock(1) } == [IOError, "not opened for reading"]]
            (@given ||= []) << [io, seen, events, timeout]
            super
          end
        end
        big = "x" * 300_000
        file = "/tmp/monoruby_popen_side_#{$$}"
        File.write(file, big)
        ops = {
          write: ->(io) { io.write(big) },
          shl: ->(io) { io << big; nil },
          syswrite: ->(io) { io.syswrite("x" * 30_000) while io.pid && ($count += 1) < 10 },
          flush: ->(io) { io.sync = false; 40.times { io.write("x" * 5000); io.flush }; nil },
          copy_stream: ->(io) { IO.copy_stream(file, io) },
        }
        res = ops.map do |name, op|
          $count = 0
          loop = Watch.new
          log = sched(loop) do |log|
            io = loop.stream = Class.new(IO).popen("sleep 0.1; cat >/dev/null", "r+")
            Fiber.schedule do
              log << op.(io)
              io.close_write
              log << io.read << io.close
            end
          end
          writes = loop.given.select { |_, _, events,| events == 4 }
          reads = loop.given - writes
          [name, log, writes.map { |g| g.drop(1) }.uniq, writes.map { |g| g[0].object_id }.uniq.size,
           writes.map { |g| g[0].closed? }.uniq, reads.all? { |g| g[1][0] }]
        end
        # A wait asked for by the program is for the stream it names.
        loop = Watch.new
        sched(loop) do
          io = loop.stream = IO.popen("sleep 0.1", "r+")
          Fiber.schedule { io.wait(0.01); io.close }
        end
        File.delete(file)
        res << loop.given.map { |g| g.drop(1) }.uniq
        "##,
    );
}

/// `IO#syswrite` and `#write_nonblock` write to the child, not to the pipe
/// that is read from.
#[test]
fn a_duplex_popen_is_written_to_unbuffered() {
    run_test_once(
        r##"
        IO.popen("cat", "r+") do |io|
          n = [io.write("a"), io.syswrite("bc"), io.write_nonblock("def")]
          io.sync = false
          io.write("g")
          n << io.write_nonblock("hi")
          io.write("j")
          io.syswrite("k") # a warning, and ahead of the buffer
          io.close_write
          n << io.read
        end
        "##,
    );
    run_test_once(
        r##"
        IO.popen("sleep 0.1", "r+") do |io|
          n = 0
          loop { n += io.write_nonblock("x" * 4096) }
        rescue IO::WaitWritable => e
          [n > 0, e.class]
        end
        "##,
    );
}

/// The write side is closed with the stream, in either way, and a wait
/// that a close ends is one of the stream's own.
#[test]
fn the_write_side_of_a_popen_is_closed_with_it() {
    let out = monoruby(&format!(
        r##"{SCHEDULER}
        class Watch < Loop
          attr_reader :given
          def io_wait(io, events, timeout) = ((@given ||= []) << [io, io.fileno]; super)
        end
        %i[close close_write].each do |name|
          loop = Watch.new
          p(sched(loop) do |log|
            io = IO.popen("sleep 0.2", "r+")
            log << io.fileno
            Fiber.schedule {{ log << attempt {{ io.write("x" * 300_000) }} }}
            Fiber.schedule {{ log << io.__send__(name) << io.closed?; io.close }}
            log[0] = log[0] != loop.given[0][1]
          end)
          side = loop.given[0][0]
          p loop.given.size, side.closed?, attempt {{ side.fileno }}, side.close
        end
        # With the read side closed, the stream is its write side.
        loop = Watch.new
        p(sched(loop) do |log|
          io = IO.popen("sleep 0.1; cat >/dev/null", "r+")
          Fiber.schedule do
            io.close_read
            log << io.write("x" * 300_000) << loop.given.map {{ |i, fd| i.equal?(io) && fd == io.fileno }}.uniq
            io.close
          end
        end)
        # Closing a copy of the stream lets go of no wait on the stream.
        loop = Watch.new
        p(sched(loop) do |log|
          io = IO.popen("sleep 0.1; cat >/dev/null", "r+")
          copy = io.dup
          Fiber.schedule {{ log << io.write("x" * 300_000) << loop.given[0][0].closed?; io.close; copy.close }}
          Fiber.schedule {{ copy.close_write; log << loop.given[0][0].closed? }}
        end)
        "##
    ));
    let closed = r#"[IOError, "stream closed in another thread"]"#;
    let after = r#"1
true
[IOError, "closed stream"]
nil"#;
    assert_eq!(
        out,
        format!(
            "[true, {closed}, nil, true]\n{after}\n[true, {closed}, nil, false]\n{after}\n\
             [300000, [true]]\n[false, 300000, false]\n"
        )
    );
}
