//! A FrozenError names its receiver the way the receiver's own `inspect`
//! shows it (#3298), and a fiber scheduler that defines `io_read` /
//! `io_write` (`io_pread` / `io_pwrite`) does the reads and writes of a
//! non-blocking fiber (#3299).
extern crate monoruby;
use monoruby::tests::*;

/// CRuby's `rb_error_frozen_object` shows the receiver with `rb_inspect`:
/// the object's own method, whatever its class.
#[test]
fn frozen_error_shows_the_receiver_by_its_inspect() {
    run_test(
        r##"
        res = []
        t = ->(&blk) do
          blk.call
          :none
        rescue Exception => e
          [e.class.to_s, e.message.gsub(/0x\h+/, "0x"), e.message.encoding.to_s]
        end
        foo = Class.new { def inspect = "FOO"; def set; @a = 1; end; attr_accessor :v }
        res << t.() { foo.new.freeze.instance_variable_set(:@a, 1) }
        res << t.() { foo.new.freeze.set }
        res << t.() { foo.new.freeze.v = 1 }
        res << t.() { foo.new.freeze.remove_instance_variable(:@a) }
        res << t.() { foo.new.freeze.extend(Comparable) }
        res << t.() { foo.new.freeze.define_singleton_method(:x) {} }
        res << t.() { Struct.new(:a) { def inspect = "S!" }.new(1).freeze.a = 2 }
        res << t.() { Class.new(Array) { def inspect = "ARY" }.new.freeze << 1 }
        res << t.() { Class.new(String) { def inspect = "STR" }.new("a").freeze << "b" }
        res << t.() { Class.new(Hash) { def inspect = "HSH" }.new.freeze[1] = 2 }
        # The elements of a builtin container are shown by theirs.
        res << t.() { [foo.new].freeze << 1 }
        res << t.() { { foo.new => foo.new }.freeze[1] = 2 }
        res << t.() { "abc".freeze << "b" }
        res << t.() { { a: 1 }.freeze[:b] = 2 }
        res << t.() { :a.instance_variable_set(:@a, 1) }
        res << t.() { 1.instance_variable_set(:@a, 1) }
        res << t.() { nil.instance_variable_set(:@a, 1) }
        res << t.() { (1..2).instance_variable_set(:@a, 1) }
        # A singleton `inspect`, and a module's.
        o = Object.new
        def o.inspect = "SINGLETON"
        o.freeze
        res << t.() { o.instance_variable_set(:@a, 1) }
        res << t.() { Module.new { def self.inspect = "MOD" }.freeze.const_set(:A, 1) }
        # `to_s` alone is not asked.
        res << t.() { Class.new { def to_s = "TOS" }.new.freeze.instance_variable_set(:@a, 1) }
        # `inspect` that answers no String: the default rendering.
        res << t.() { Class.new { def inspect = 42 }.new.freeze.instance_variable_set(:@a, 1) }
        res
        "##,
    );
}

/// What `inspect` raises takes the FrozenError's place; a receiver whose
/// `inspect` is frozen out itself is shown as `...`; and `inspect` runs
/// where the error is raised, before any `ensure`.
#[test]
fn frozen_error_inspect_raising_recursing_and_order() {
    run_test(
        r##"
        res = []
        raises = Class.new { def inspect = raise(ArgumentError, "boom") }
        e = (raises.new.freeze.instance_variable_set(:@a, 1) rescue $!)
        res << e.class.to_s << e.message
        rec = Class.new { def inspect; @x = 1; "REC"; end }
        e = (rec.new.freeze.instance_variable_set(:@a, 1) rescue $!)
        res << e.class.to_s << e.message.sub(/\A.*?: /, "") << e.receiver.class.equal?(rec)
        $frozen_log = []
        ord = Class.new { def inspect; $frozen_log << :inspect; "ORD"; end }
        m = ->(o) do
          o.instance_variable_set(:@a, 1)
        ensure
          $frozen_log << :ensure
        end
        o = ord.new.freeze
        e = (m.(o) rescue $!)
        res << $frozen_log << e.message.sub(/\A.*?: /, "") << e.receiver.equal?(o)
        # Once per error: asking the message again does not call it again.
        e.message
        e.full_message
        res << $frozen_log.size
        # A FrozenError nobody looks at still shows its receiver once.
        $frozen_log.clear
        begin
          o.instance_variable_set(:@b, 1)
        rescue FrozenError
        end
        res << $frozen_log
        # Redefining a builtin's `inspect` counts as well.
        Integer.class_eval { alias_method :__frozen_test_inspect, :inspect; def inspect = "INT" }
        begin
          res << (1.instance_variable_set(:@a, 1) rescue $!.message)
        ensure
          Integer.class_eval { alias_method :inspect, :__frozen_test_inspect; remove_method :__frozen_test_inspect }
        end
        res
        "##,
    );
}

/// The message has the encoding `rb_inspect` gives the receiver's text
/// under the default external encoding.
#[test]
fn frozen_error_message_encoding() {
    run_test_once(
        r##"
        res = []
        [
          "ユニ",
          "\xff\xfe".b,
          "\x82\xa0".dup.force_encoding("Shift_JIS"),
          "plain".encode("US-ASCII"),
        ].each do |shown|
          e = (Class.new { define_method(:inspect) { shown } }.new.freeze.instance_variable_set(:@a, 1) rescue $!)
          res << e.class.to_s << e.message.b.sub(/\A.*?: /n, "") << e.message.encoding.to_s
        end
        res
        "##,
    );
}

/// The scheduler the tests below install: every hook does the operation
/// on the buffer it is handed, in a blocking fiber, and records what it
/// was asked.
const SCHEDULER: &str = r##"
        Warning[:experimental] = false
        sched_class = Class.new do
          attr_reader :events
          def initialize; @events = []; end
          def block(blocker, timeout = nil); Fiber.yield; end
          def unblock(blocker, fiber); end
          def kernel_sleep(duration = nil); end
          def io_wait(io, events, timeout)
            Fiber.blocking { events & IO::READABLE != 0 ? io.wait_readable : io.wait_writable }
            events
          end
          def io_read(io, buffer, length, offset)
            r = Fiber.blocking { buffer.read(io, length, offset) }
            @events << [:io_read, buffer.size, length, offset, r, buffer.locked?, buffer.readonly?]
            r
          end
          def io_write(io, buffer, length, offset)
            r = Fiber.blocking { buffer.write(io, length, offset) }
            @events << [:io_write, buffer.size, length, offset, r, buffer.locked?, buffer.readonly?, buffer.get_string[0, 12]]
            r
          end
          def io_pread(io, buffer, from, length, offset)
            r = Fiber.blocking { buffer.pread(io, from, length, offset) }
            @events << [:io_pread, buffer.size, from, length, offset, r]
            r
          end
          def io_pwrite(io, buffer, from, length, offset)
            r = Fiber.blocking { buffer.pwrite(io, from, length, offset) }
            @events << [:io_pwrite, buffer.size, from, length, offset, r]
            r
          end
          def fiber_interrupt(fiber, exception); end
          def fiber(&block); f = Fiber.new(blocking: false, &block); f.resume; f; end
          def close; end
        end
        path = File.join(Dir.tmpdir, "monoruby_sched_io_#{Process.pid}_#{rand(1 << 32)}")
        File.write(path, "Hello World!\nsecond line\n")
        res = []
        # Runs the block in a non-blocking fiber under a scheduler of
        # `klass` and records its result with the scheduler's events.
        run = ->(klass, &blk) do
          Fiber.set_scheduler(nil)
          s = klass.new
          Fiber.set_scheduler(s)
          r = nil
          Fiber.schedule do
            r = blk.call
          rescue Exception => e
            r = "#{e.class}: #{e.message.gsub(path, "PATH").gsub(/fd:\d+ /, "")}"
          end
          [r, s.events]
        end
"##;

/// Removes the scheduler and the file [`SCHEDULER`] made.
const TEARDOWN: &str = r##"
        Fiber.set_scheduler(nil)
        File.delete(path) rescue nil
        File.delete(path + ".w") rescue nil
        res
"##;

fn scheduler_test(body: &str) {
    run_test_once(&format!(
        "require 'tmpdir'\nbegin\n{SCHEDULER}\n{body}\nensure\n{TEARDOWN}\nend\nres"
    ));
}

/// Reads of a non-blocking fiber are the scheduler's `io_read`, with a
/// locked buffer as large as the read asks the descriptor for.
#[test]
fn scheduler_io_read() {
    scheduler_test(
        r##"
        res << run.(sched_class) { File.open(path) { |f| f.read(5) } }
        res << run.(sched_class) { File.open(path) { |f| [f.gets, f.gets, f.gets] } }
        res << run.(sched_class) { File.open(path) { |f| [f.getc, f.getc] } }
        res << run.(sched_class) { File.open(path) { |f| f.readpartial(4) } }
        res << run.(sched_class) { File.open(path) { |f| f.sysread(3) } }
        res << run.(sched_class) { File.open(path) { |f| f.each_line.to_a } }
        res << run.(sched_class) { File.open(path) { |f| f.readlines } }
        res << run.(sched_class) { File.foreach(path).to_a }
        res << run.(sched_class) { File.read(path) }
        res << run.(sched_class) { File.binread(path) }
        res << run.(sched_class) { File.open(path) { |f| f.pread(5, 6) } }
        res << run.(sched_class) { File.open(path) { |f| b = +"zz"; [f.read_nonblock(5), f.read_nonblock(4, b, exception: false), b] } }
        # What is buffered is read without the scheduler.
        res << run.(sched_class) { File.open(path) { |f| [f.gets, f.read_nonblock(50), f.read_nonblock(5, exception: false)] } }
        # An unsized read: how the stream is cut into reads is the
        # implementation's, so only the calls are compared.
        r, ev = run.(sched_class) { File.open(path) { |f| [f.read, f.read, f.read(3), f.eof?] } }
        res << r << ev.map(&:first).uniq
        r, ev = run.(sched_class) { rd, wr = IO.pipe; wr.write("pipe"); wr.close; x = rd.read; rd.close; x }
        res << r << ev.map(&:first).uniq
        # A blocking fiber, and code outside any fiber, read by themselves.
        Fiber.set_scheduler(s = sched_class.new)
        x = File.open(path) { |f| f.read(5) }
        Fiber.new(blocking: true) { x << File.open(path) { |f| f.gets } }.resume
        res << x << s.events
        "##,
    );
}

/// Writes are `io_write`, at the moment the bytes would go to the
/// descriptor: at once for a synchronized stream, with the flush for a
/// buffered one.
#[test]
fn scheduler_io_write() {
    scheduler_test(
        r##"
        out = path + ".w"
        back = -> { Fiber.blocking { File.binread(out) } }
        res << run.(sched_class) { File.open(out, "w") { |f| f.write("abc"); f.write("def") }; back.() }
        res << run.(sched_class) { File.open(out, "w") { |f| f.write("abc"); f.flush; f.write("def"); f.flush }; back.() }
        res << run.(sched_class) { File.open(out, "w") { |f| f.sync = true; f.write("abc"); f.write("def") }; back.() }
        res << run.(sched_class) { File.open(out, "w") { |f| f.sync = true; f << "x" << "y"; f.print("z") }; back.() }
        res << run.(sched_class) { File.open(out, "w") { |f| f.syswrite("sys") } }
        res << run.(sched_class) { File.open(out, "w") { |f| f.pwrite("pw", 3) }; back.() }
        res << run.(sched_class) { File.write(out, "whole") }
        res << run.(sched_class) { File.binwrite(out, "bin") }
        # A write that is buffered goes out before the stream is moved.
        res << run.(sched_class) { File.open(out, "w+") { |f| f.write("abc"); f.rewind; f.read(3) } }
        res << run.(sched_class) { File.open(out, "w+") { |f| f.write("abcdef"); f.seek(2); f.pos } }
        # `write_nonblock` and `IO.copy_stream` are not the scheduler's.
        res << run.(sched_class) { File.open(out, "w") { |f| f.write_nonblock("nb") } }
        res << run.(sched_class) { IO.copy_stream(path, out) }
        # Nor is a warning, which CRuby writes to the standard error by itself.
        err = $stderr.dup
        begin
          $stderr.reopen(out, "w")
          res << run.(sched_class) { warn "w"; Warning.warn("x\n"); 1 }
        ensure
          $stderr.reopen(err)
          err.close
        end
        r, ev = run.(sched_class) { rd, wr = IO.pipe; wr.write("pipe"); wr.close; x = Fiber.blocking { rd.read }; rd.close; x }
        res << r << ev
        "##,
    );
}

/// What a hook answers: a negative number is `-errno`, raised as CRuby
/// names the operation; `-EAGAIN` waits with `io_wait` and asks again;
/// anything that is no Integer is converted as one; an exception goes to
/// the caller. A scheduler without the hooks leaves the fiber's reads and
/// writes alone.
#[test]
fn scheduler_io_results() {
    scheduler_test(
        r##"
        out = path + ".w"
        neg = Class.new(sched_class) do
          def io_read(io, buffer, length, offset); @events << :read; -Errno::EIO::Errno; end
          def io_write(io, buffer, length, offset); @events << :write; -Errno::ENOSPC::Errno; end
          def io_pread(io, buffer, from, length, offset); @events << :pread; -Errno::EIO::Errno; end
          def io_pwrite(io, buffer, from, length, offset); @events << :pwrite; -Errno::ENOSPC::Errno; end
        end
        res << run.(neg) { File.open(path) { |f| f.read } }
        res << run.(neg) { File.open(path) { |f| f.read(3) } }
        res << run.(neg) { File.open(path) { |f| f.gets } }
        res << run.(neg) { File.open(path) { |f| f.getc } }
        res << run.(neg) { File.open(path) { |f| f.readpartial(3) } }
        res << run.(neg) { File.open(path) { |f| f.sysread(3) } }
        res << run.(neg) { File.open(path) { |f| f.read_nonblock(3) } }
        res << run.(neg) { File.read(path) }
        res << run.(neg) { File.open(path) { |f| f.pread(3, 1) } }
        res << run.(neg) { File.open(out, "w") { |f| f.pwrite("abc", 1) } }
        res << run.(neg) { f = File.open(out, "w"); f.sync = true; begin; f.write("abcdef"); ensure; Fiber.blocking { f.close }; end }
        res << run.(neg) { f = File.open(out, "w"); begin; f.syswrite("abcdef"); ensure; Fiber.blocking { f.close }; end }

        bad = Class.new(sched_class) do
          def io_read(io, buffer, length, offset); nil; end
          def io_write(io, buffer, length, offset); "x"; end
        end
        res << run.(bad) { File.open(path) { |f| f.read(3) } }
        res << run.(bad) { File.open(path) { |f| f.gets } }
        res << run.(bad) { f = File.open(out, "w"); f.sync = true; begin; f.write("abcdef"); ensure; Fiber.blocking { f.close }; end }

        float = Class.new(sched_class) do
          def io_read(io, buffer, length, offset); super.to_f; end
          def io_write(io, buffer, length, offset); super.to_f; end
        end
        res << run.(float) { File.open(path) { |f| f.read(5) } }.first
        res << run.(float) { File.open(out, "w") { |f| f.write("abcdef") }; Fiber.blocking { File.read(out) } }.first

        again = Class.new(sched_class) do
          def io_read(io, buffer, length, offset)
            @n = (@n || 0) + 1
            @events << [:again, @n]
            @n.odd? ? -Errno::EAGAIN::Errno : super
          end
          def io_write(io, buffer, length, offset)
            @m = (@m || 0) + 1
            @events << [:again_write, @m]
            @m.odd? ? -Errno::EAGAIN::Errno : super
          end
          def io_wait(io, events, timeout); @events << [:io_wait, events]; events; end
        end
        res << run.(again) { File.open(path) { |f| f.read(5) } }
        res << run.(again) { File.open(path) { |f| f.gets } }
        res << run.(again) { File.open(out, "w") { |f| f.sync = true; f.write("abcdef") }; Fiber.blocking { File.read(out) } }
        # `read_nonblock` does not wait: the stream would block.
        res << run.(again) { File.open(path) { |f| [(f.read_nonblock(5) rescue $!.class.to_s), f.read_nonblock(5, exception: false)] } }

        # A short read or write is followed by another for the rest.
        short = Class.new(sched_class) do
          def io_read(io, buffer, length, offset)
            @events << :short_read
            s = Fiber.blocking { IO.for_fd(io.fileno, autoclose: false).sysread(2) rescue "" }
            buffer.set_string(s)
            s.bytesize
          end
          def io_write(io, buffer, length, offset)
            @events << [:short_write, buffer.size]
            Fiber.blocking { IO.for_fd(io.fileno, autoclose: false).syswrite(buffer.get_string(0, [2, buffer.size].min)) }
          end
        end
        res << run.(short) { File.open(path) { |f| [f.gets, f.gets] } }.first
        res << run.(short) { File.open(path) { |f| f.read } }.first
        res << run.(short) { File.open(out, "w") { |f| f.sync = true; f.write("abcdefg") }; Fiber.blocking { File.read(out) } }

        raising = Class.new(sched_class) do
          def io_read(io, buffer, length, offset); raise ArgumentError, "boom r"; end
          def io_write(io, buffer, length, offset); raise ArgumentError, "boom w"; end
        end
        res << run.(raising) { File.open(path) { |f| f.read(5) } }
        res << run.(raising) { File.open(path) { |f| f.gets } }
        res << run.(raising) { f = File.open(out, "w"); f.sync = true; begin; f.write("abcdef"); ensure; Fiber.blocking { f.close }; end }

        # No hooks: the fiber reads and writes by itself.
        plain = Class.new do
          attr_reader :events
          def initialize; @events = []; end
          def block(blocker, timeout = nil); Fiber.yield; end
          def unblock(blocker, fiber); end
          def kernel_sleep(duration = nil); end
          def io_wait(io, events, timeout); @events << :io_wait; events; end
          def fiber_interrupt(fiber, exception); end
          def fiber(&block); f = Fiber.new(blocking: false, &block); f.resume; f; end
          def close; end
        end
        res << run.(plain) { File.open(path) { |f| f.read(5) } }
        res << run.(plain) { File.open(out, "w") { |f| f.write("abcdef") }; File.read(out) }
        "##,
    );
}

/// The buffer a hook is handed is locked while the hook runs — a read's
/// writable, a write's read-only — and is released when it returns,
/// whoever still holds it.
#[test]
fn scheduler_io_buffer_is_locked_then_released() {
    scheduler_test(
        r##"
        out = path + ".w"
        $sched_kept = []
        keep = Class.new(sched_class) do
          def io_read(io, buffer, length, offset)
            $sched_kept << buffer
            @events << [(buffer.free rescue $!.class.to_s), (buffer.resize(10) rescue $!.class.to_s), (buffer.locked { } rescue $!.class.to_s)]
            super
          end
          def io_write(io, buffer, length, offset)
            $sched_kept << buffer
            @events << [(buffer.set_string("zz") rescue $!.class.to_s), (buffer.free rescue $!.class.to_s)]
            super
          end
        end
        res << run.(keep) { File.open(path) { |f| f.read(5) } }
        res << run.(keep) { File.open(out, "w") { |f| f.sync = true; f.write("abcdef") } }
        res << $sched_kept.map { |b| [b.valid?, b.null?, b.size, b.locked?] }
        "##,
    );
}

/// `IO::Buffer#read` / `#write` (and `#pread` / `#pwrite`) are a
/// scheduler's too in a non-blocking fiber, and otherwise one `read(2)` /
/// `write(2)` on the descriptor, past the stream's own buffers.
#[test]
fn io_buffer_read_write_are_the_descriptors() {
    scheduler_test(
        r##"
        out = path + ".w"
        res << run.(sched_class) { b = IO::Buffer.new(8); n = File.open(path) { |f| b.read(f, 4) }; [n, b.get_string(0, 4)] }
        res << run.(sched_class) { b = IO::Buffer.for("wxyz"); n = File.open(out, "w") { |f| b.write(f) }; [n, Fiber.blocking { File.read(out) }] }
        res << run.(sched_class) { b = IO::Buffer.new(8); n = File.open(path) { |f| b.pread(f, 6, 5) }; [n, b.get_string(0, 5)] }
        res << run.(sched_class) { b = IO::Buffer.for("wxyz"); n = File.open(out, "w") { |f| b.pwrite(f, 2) }; [n, Fiber.blocking { File.binread(out) }] }
        Fiber.set_scheduler(nil)
        # Outside a scheduler the bytes pass the stream's write buffer...
        File.open(out, "w") { |f| f.write("buffered"); IO::Buffer.for("RAW").write(f) }
        res << File.read(out)
        # ...and its read buffer, which already holds the whole file here.
        File.open(path) { |f| f.gets; b = IO::Buffer.new(4); res << b.read(f) << b.get_string }
        File.open(path) { |f| b = IO::Buffer.new(8); res << b.read(f, 5) << b.get_string(0, 5) << f.pos }
        "##,
    );
}

/// The first buffer of the process says that `IO::Buffer` is
/// experimental at the line of the program, also when it is made for a
/// scheduler's hook.
#[test]
fn io_buffer_experimental_warning_names_the_callers_line() {
    run_test_once(
        r##"
        require 'tmpdir'
        path = File.join(Dir.tmpdir, "monoruby_sched_warn_#{Process.pid}_#{rand(1 << 32)}")
        File.write(path, "x")
        log = path + ".err"
        err = $stderr.dup
        read = nil
        begin
          $stderr.reopen(log, "w")
          eval(<<~RUBY, binding, "probe.rb", 1)
            sched = Class.new do
              def block(blocker, timeout = nil); Fiber.yield; end
              def unblock(blocker, fiber); end
              def kernel_sleep(duration = nil); end
              def io_wait(io, events, timeout); events; end
              def io_read(io, buffer, length, offset); Fiber.blocking { buffer.read(io, length, offset) }; end
              def fiber_interrupt(fiber, exception); end
              def fiber(&block); f = Fiber.new(blocking: false, &block); f.resume; f; end
              def close; end
            end
            Fiber.set_scheduler(sched.new)
            Fiber.schedule do
              read = File.read(path)
            end
            Fiber.set_scheduler(nil)
          RUBY
        ensure
          Fiber.set_scheduler(nil)
          $stderr.flush
          $stderr.reopen(err)
          err.close
        end
        res = [read, File.read(log)]
        File.delete(path) rescue nil
        File.delete(log) rescue nil
        res
        "##,
    );
}
