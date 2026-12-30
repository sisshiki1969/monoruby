//! `IO#read` takes a large file in a few `read(2)`s (#3302), and both
//! ends of a pipe are non-blocking, as CRuby makes them (#3304): a read
//! or a write that would block waits for the descriptor.
extern crate monoruby;
use monoruby::tests::*;

/// Files around the sizes where the pieces of a read change (the 8 KiB
/// first piece of a read to the end, the 64 KiB one of a sized read, the
/// stream's own buffer), read in every way that goes through them.
#[test]
fn read_of_files_of_every_size() {
    run_test_once(
        r##"
        require "tmpdir"
        res = []
        Dir.mktmpdir do |dir|
          path = File.join(dir, "f.bin")
          [0, 1, 100, 8191, 8192, 8193, 16384, 65535, 65536, 65537, 200_000, 1_100_000].each do |n|
            data = (0...n).map { |i| (i * 7 + i / 251) % 256 }.pack("C*")
            File.binwrite(path, data)
            r = [n]
            File.open(path, "rb") { |f| r << (f.read == data) << f.read << f.read(1) }
            File.open(path, "rb") { |f| r << (f.read(n + 10) == (n == 0 ? nil : data)) }
            File.open(path, "rb") { |f| r << (f.read(n) == data) << f.eof? }
            File.open(path, "rb") { |f| f.getc; f.ungetc("z"); x = f.read; r << (x == "z".b + data[1..].to_s) }
            File.open(path, "rb") { |f| a = f.read(3); b = f.read; r << (a.to_s + b == data) }
            File.open(path, "rb") { |f| a = f.gets; b = f.read; r << (a.to_s + b == data) }
            File.open(path, "rb") { |f| a = f.read(70_000); b = f.read(70_000); c = f.read; r << (a.to_s + b.to_s + c == data) }
            File.open(path, "rb") { |f| x = +""; while (c = f.read(4096)); x << c; end; r << (x == data) }
            File.open(path, "rb") { |f| x = +""; while (c = f.read(1 << 20)); x << c; end; r << (x == data) }
            File.open(path, "rb") { |f| f.seek(n / 2); r << (f.read == data[(n / 2)..]) << f.pos }
            File.open(path, "rb") { |f| b = +"old"; f.read(nil, b); r << (b == data) }
            File.open(path, "rb") { |f| r << f.read(n / 2 + 1)&.bytesize }
            File.open(path, "rb") { |f| x = f.read(n / 3); y = f.sysread(5) rescue :eof; r << f.pos << (y == :eof || y == data[(n / 3), 5]) }
            IO.popen(["cat", path], "rb") { |io| r << (io.read == data) }
            IO.popen(["cat", path], "rb") { |io| r << (io.read(n + 5).to_s == data) }
            r << (File.read(path, mode: "rb") == data)
            res << r
          end
          # A text read is tagged and converted as before.
          File.write(path, "あいう\n" * 30_000)
          File.open(path) { |f| x = f.read; res << [x.encoding.to_s, x.size, x.valid_encoding?] }
          File.open(path, "r:UTF-8:UTF-16LE") { |f| x = f.read; res << [x.encoding.to_s, x.size] }
          # A file that grows while it is read is read to its new end.
          File.binwrite(path, "a" * 100_000)
          File.open(path, "rb") do |f|
            x = f.read(10)
            File.open(path, "ab") { |g| g.write("b" * 50_000) }
            y = f.read
            res << [x.size, y.size, y[-1]]
          end
        end
        res
        "##,
    );
}

/// A sized read of far more than there is allocates for what there is
/// (CRuby allocates the size it is asked for, and fails).
#[test]
fn sized_read_beyond_the_end_allocates_what_is_there() {
    let res = run_test_no_result_check(
        r##"
        require "tmpdir"
        ok = []
        Dir.mktmpdir do |dir|
          path = File.join(dir, "f.bin")
          [10, 8192, 300_000].each do |n|
            File.binwrite(path, "q" * n)
            File.open(path, "rb") { |f| ok << (f.read(1 << 40).bytesize == n) << f.read(1 << 40).nil? }
            IO.popen(["cat", path], "rb") { |io| ok << (io.read(1 << 40).bytesize == n) }
          end
        end
        ok.all?
        "##,
    );
    assert_eq!(res, monoruby::Value::bool(true));
}

/// Both ends of `IO.pipe`, and the parent's ends of `IO.popen`, are
/// non-blocking; an end handed to a child as a standard stream is made
/// blocking again for it, which the parent's stream sees as well (the
/// flag is the open file description's).
#[test]
fn pipe_ends_are_nonblocking() {
    run_test_once(
        r##"
        require "io/nonblock"
        res = []
        r, w = IO.pipe
        res << [r.nonblock?, w.nonblock?]
        res << [r.dup.nonblock?, IO.for_fd(w.fileno, autoclose: false).nonblock?]
        IO.popen("cat", "r") { |io| res << io.nonblock? }
        IO.popen("cat > /dev/null", "w") { |io| res << io.nonblock? }
        IO.popen("cat", "r+") { |io| res << io.nonblock?; io.close_write }
        r, w = IO.pipe
        Process.wait(spawn("true", out: w))
        res << [:out, r.nonblock?, w.nonblock?]
        r, w = IO.pipe
        Process.wait(spawn("true", in: r))
        res << [:in, r.nonblock?, w.nonblock?]
        r, w = IO.pipe
        Process.wait(spawn("true", err: w))
        res << [:err, r.nonblock?, w.nonblock?]
        r, w = IO.pipe
        Process.wait(spawn("true", 7 => w))
        res << [:other, r.nonblock?, w.nonblock?]
        r, w = IO.pipe
        system("true", out: w)
        res << [:system, r.nonblock?, w.nonblock?]
        r, w = IO.pipe
        r.nonblock = false
        w.write("abc")
        res << [r.nonblock?, r.read(3)]
        File.open(File::NULL) { |f| res << f.nonblock? }
        res
        "##,
    );
}

/// Reads of an empty pipe and writes to a full one wait for the other
/// side, whichever method does them, with one thread or several.
#[test]
fn nonblocking_pipe_waits_for_the_other_side() {
    run_test_once(
        r##"
        require "open3"
        res = []
        big = "x" * 1_000_000
        # A child that writes late: the lone thread waits in each read.
        late = ->(script, &blk) do
          r, w = IO.pipe
          pid = spawn("sh", "-c", "sleep 0.05; #{script}", out: w)
          w.close
          x = blk.call(r)
          Process.wait(pid)
          r.close
          x
        end
        res << late.("printf hello") { |r| r.read }
        res << late.("printf 'a\nb\n'") { |r| [r.gets, r.gets, r.gets] }
        res << late.("printf hello") { |r| r.readpartial(100) }
        res << late.("printf hi") { |r| [r.getc, r.getbyte, r.getc, r.eof?] }
        res << late.("printf hello") { |r| r.sysread(100) }
        res << late.("true") { |r| r.eof? }
        res << late.("printf '0\n'; sleep 0.02; printf '1\n'") { |r| r.each_line.to_a }
        res << late.("printf abc; sleep 0.02; printf abc; sleep 0.02; printf abc") { |r| [r.read(4), r.read(10), r.read(3)] }
        res << late.("printf x") { |r| [r.wait_readable(5) == r, IO.select([r], nil, nil, 5)&.first&.size] }
        res << late.("true") { |r| (r.read_nonblock(5) rescue $!.class) }
        # A child that reads late: writes of more than the pipe holds wait.
        slow = ->(&blk) do
          r, w = IO.pipe
          r2, w2 = IO.pipe
          pid = spawn("sh", "-c", "sleep 0.05; wc -c", in: r, out: w2)
          r.close
          w2.close
          x = blk.call(w)
          w.close unless w.closed?
          n = r2.read.to_i
          Process.wait(pid)
          [x, n]
        end
        res << slow.() { |w| w.write(big) }
        res << slow.() { |w| w.puts(big); nil }
        res << slow.() { |w| w.sync = false; 3.times { w.print(big) }; nil }
        res << slow.() { |w| w << big << big; nil }
        res << slow.() { |w| n = w.syswrite(big); n.between?(1, big.size) ? w.write(big[n..]) + n : n }
        res << slow.() { |w| Marshal.dump(big, w); nil }
        res << slow.() { |w| rd, wr = IO.pipe; t = Thread.new { wr.write(big); wr.close }; n = IO.copy_stream(rd, w); t.join; n }
        # How much a pipe holds is the platform's.
        r, w = IO.pipe
        n = 0
        loop { x = w.write_nonblock("y" * 65536, exception: false); break if x == :wait_writable; n += x }
        res << [n > 0, (w.write_nonblock("z") rescue $!.class)]
        # Threads on both sides of one pipe.
        r, w = IO.pipe
        t = Thread.new { r.read.size }
        w.write(big)
        w.close
        res << t.value
        r, w = IO.pipe
        t = Thread.new { 3.times { |i| sleep 0.01; w.puts i }; w.close }
        x = []
        while (l = r.gets); x << l; end
        t.join
        res << x
        # The streams of a child.
        res << IO.popen("sleep 0.05; echo hi") { |io| io.read }
        res << IO.popen("cat", "r+") { |io| t = Thread.new { io.write(big); io.close_write }; x = io.read.size; t.join; x }
        o, e, s = Open3.capture3("sh", "-c", "cat; echo err >&2", stdin_data: big)
        res << [o.size, e, s.exitstatus]
        res << `sleep 0.02; echo out`
        # A closed side.
        r, w = IO.pipe
        w.close
        res << [r.read, r.eof?, (r.readpartial(1) rescue $!.class)]
        r, w = IO.pipe
        r.close
        res << (w.write("x") rescue $!.class)
        # A blocking pipe with another thread alive: `IO::Buffer#read`
        # waits for the writer rather than answer `-EAGAIN`.
        Warning[:experimental] = false
        require "io/nonblock"
        r, w = IO.pipe
        r.nonblock = false
        b = IO::Buffer.new(8)
        t = Thread.new { sleep 0.05; w.write("late") }
        n = b.read(r, 1)
        t.join
        res << [n, b.get_string(0, n), r.nonblock?]
        res
        "##,
    );
}

/// A read of a stream that is not readable raises for that before
/// anything else, as CRuby checks the mode first: with a write pending
/// behind a full pipe, flushing first waited for room that never came.
#[test]
fn read_of_a_write_end_with_a_pending_write() {
    run_test_once(
        r##"
        r, w = IO.pipe
        loop { break if w.write_nonblock("y" * 65536, exception: false) == :wait_writable }
        w.sync = false
        w.write("buffered")
        t = ->(&blk) do
          blk.call
        rescue StandardError => e
          [e.class, e.message]
        end
        res = []
        res << t.() { w.read_nonblock(1) }
        res << t.() { w.read_nonblock(1, exception: false) }
        res << t.() { w.sysread(1) }
        res << t.() { w.readpartial(1) }
        res << t.() { w.getc }
        res << t.() { w.eof? }
        res << t.() { w.readbyte }
        res << t.() { w.readline }
        res << t.() { w.read(1) }
        res << t.() { w.read }
        res << t.() { w.gets }
        res << t.() { w.each_line { } }
        res << t.() { w.readlines }
        res << t.() { w.each_char { } }
        r.close
        res
        "##,
    );
}

/// A scheduler whose hooks read and write the buffer themselves, and
/// `run`, which calls its block in a non-blocking fiber under one and
/// answers the block's result with the distinct events the scheduler
/// saw. `on_wait` is called when an operation is told to wait.
const SCHEDULER: &str = r##"
        Warning[:experimental] = false
        sched_class = Class.new do
          attr_reader :ev
          attr_accessor :on_wait
          def initialize; @ev = []; end
          def block(blocker, timeout = nil); Fiber.yield; end
          def unblock(blocker, fiber); end
          def kernel_sleep(duration = nil); end
          def io_wait(io, events, timeout)
            @ev << [:io_wait, events]
            Fiber.blocking do
              on_wait&.call
              events & IO::READABLE != 0 ? io.wait_readable : io.wait_writable
            end
            events
          end
          def io_read(io, buffer, length, offset)
            r = Fiber.blocking { buffer.read(io, length, offset) }
            @ev << [:io_read, r]
            r
          end
          def io_write(io, buffer, length, offset)
            r = Fiber.blocking { buffer.write(io, length, offset) }
            @ev << [:io_write, r <=> 0]
            r
          end
          def fiber_interrupt(fiber, exception); end
          def fiber(&block); f = Fiber.new(blocking: false, &block); f.resume; f; end
          def close; end
        end
        run = ->(&blk) do
          s = sched_class.new
          Fiber.set_scheduler(s)
          r = nil
          Fiber.schedule do
            r = blk.call(s)
          rescue StandardError => e
            r = [e.class, e.message]
          end
          Fiber.set_scheduler(nil)
          [r, s.ev.uniq]
        end
"##;

/// Under a fiber scheduler whose hooks read and write the buffer
/// themselves, an empty or a full pipe answers `-EAGAIN` (the buffer does
/// not wait on a descriptor that is non-blocking by itself), the
/// operation asks `io_wait`, and the hook is called again.
#[test]
fn scheduler_hooks_see_eagain_on_a_pipe() {
    run_test_once(&format!(
        "{SCHEDULER}\n{}",
        r##"
        res = []
        # The other side writes once the read has been told to wait.
        late = ->(text, &blk) do
          run.() do |s|
            r, w = IO.pipe
            s.on_wait = -> { w.write(text) unless w.closed?; w.close unless w.closed? }
            blk.call(r)
          end
        end
        res << late.("late") { |r| r.read }
        res << late.("a\nb\n") { |r| [r.gets, r.gets, r.gets] }
        res << late.("xyz") { |r| r.readpartial(10) }
        res << late.("xyz") { |r| [r.getc, r.read(5), r.eof?] }
        res << late.("") { |r| r.read_nonblock(3, exception: false) }
        # The other side makes room once the write has been told to wait.
        res << run.() do |s|
          r, w = IO.pipe
          got = 0
          s.on_wait = -> { x = r.read_nonblock(1 << 20, exception: false); got += x.bytesize if x.is_a?(String) }
          n = w.write("x" * 300_000)
          w.close
          s.on_wait = nil
          x = Fiber.blocking { r.read }
          [n, got + x.bytesize]
        end
        # A buffer by itself answers what the descriptor does.
        r, w = IO.pipe
        b = IO::Buffer.new(16)
        res << [b.read(r, 1), b.write(r, 1) < 0, b.read(w, 1) < 0]
        w.write("abc")
        res << [b.read(r, 1), b.get_string(0, 3), b.read(r, 0)]
        res
        "##
    ));
}

/// A file longer than the first piece of a read, read under a scheduler:
/// the pieces the scheduler is asked for are the implementation's, the
/// bytes are the file's.
#[test]
fn scheduler_reads_a_file_longer_than_the_first_piece() {
    run_test_once(&format!(
        "{SCHEDULER}\n{}",
        r##"
        require "tmpdir"
        res = []
        Dir.mktmpdir do |dir|
          path = File.join(dir, "f.bin")
          [8192, 30_000, 200_000].each do |n|
            data = (0...n).map { |i| (i * 7 + i / 251) % 256 }.pack("C*")
            File.binwrite(path, data)
            x, ev = run.() { File.open(path, "rb") { |f| f.read } }
            res << [x == data, ev.map(&:first).uniq]
            x, ev = run.() { File.open(path, "rb") { |f| [f.read(n / 2), f.read(n)] } }
            res << [x.join == data, ev.map(&:first).uniq]
            x, ev = run.() { File.open(path, "rb") { |f| [f.gets(nil, 100), f.read] } }
            res << [x.join == data, ev.map(&:first).uniq]
          end
        end
        res
        "##
    ));
}
