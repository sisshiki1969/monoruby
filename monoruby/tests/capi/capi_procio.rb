require "capi_procio"
require "objspace"
P = CapiProcio
def t = (yield) rescue [$!.class, $!.message]

# Proc / Method
pr = proc { |*a, **kw| [a, kw] }
p P.proc_call_kw(pr, [1, { k: 2 }], true), P.proc_call_kw(pr, [1, { k: 2 }], false)
p t { P.proc_call_kw(pr, [1, 2], true) }
p P.proc_call_with_block_kw(proc { |a, k:, &b| [a, k, b.call] }, [1, { k: 3 }], proc { :blk })
def kwm(*a, **kw, &b) = [a, kw, b&.call]
p P.method_calls(method(:kwm), [1, { z: 9 }], proc { :b })
p P.yield_kw([1, { q: 2 }]) { |*a, **kw| [a, kw] }
r = []
P.yield_block_each([1, 2]) { |x| r << x * 10 }
p r
class Pub; def pub(a, k: 0) = [a, k]; private def priv = :no; end
p P.public_kw(Pub.new, :pub, [1, { k: 5 }]), t { P.public_kw(Pub.new, :priv, [{}]) }
p P.eval_cmd("1 + 2", []), P.eval_cmd(proc { |a, b| a * b }, [6, 7])
class Basic; def hash = 1; end
p P.basic_p(Object, :hash), P.basic_p(Basic, :hash), P.basic_p(Basic, :no_such_method)

# Fiber
p P.fibers
p t { P.fiber_raise }
p P.fiber_storage({ x: 1 })

# Thread
p P.threads
p t { P.thread_dead_wakeup }
Thread.report_on_exception = false
p t { P.thread_raise }
Thread.report_on_exception = true
p P.gvl_in_nogvl

# Exceptions
e = RuntimeError.new("given")
p P.make_exception([]), P.make_exception(["str"]), P.make_exception([e]).equal?(e)
x = P.make_exception([ArgumentError, "msg", ["a:1"]])
p x, x.backtrace
p t { P.make_exception([1]) }, t { P.make_exception([1, 2, 3, 4]) }
bad = Object.new
def bad.exception(*) = 1
p t { P.make_exception([bad]) }
p P.syserr(Errno::ENOENT::Errno, "path"), P.syserr(Errno::EACCES::Errno, nil)
p t { P.error_frozen }
p t { P.error_frozen_object([1]) }
fe = (P.frozen_error_raise(:recv) rescue $!)
p fe.class, fe.message, fe.receiver
k = Class.new
o = k.new
k.define_method(:inspect) { P.error_frozen_object(o) }
p (P.error_frozen_object(o) rescue $!.message.sub(k.inspect, "K"))
p P.set_errinfo(e).equal?(e), P.set_errinfo(nil), t { P.set_errinfo(1) }
p P.errnos
p (begin; P.interrupt; rescue Interrupt => e; [e.class, e.message]; end)

# IO
rd, wr = IO.pipe
p P.io_misc(rd, wr)
rd.close
p t { P.io_maybe_wait_closed(rd) }
# Never initialized is not the same as closed (#2108).
p t { P.io_maybe_wait_closed(IO.allocate) }

# rb_io_wait and rb_wait_for_single_fd: data, a stream with something read
# ahead, the end of a pipe, a broken one, and the stream's own timeout.
rd, wr = IO.pipe
[1, 2, 4, 5, 7].each { |e| p P.io_wait_for(rd, e, 0), P.io_wait_for(wr, e, 0), P.fd_wait_for(rd.fileno, e), P.fd_wait_for(wr.fileno, e) }
wr.syswrite "ab"
[1, 2, 4, 5, 7].each { |e| p P.io_wait_for(rd, e, 0), P.fd_wait_for(rd.fileno, e) }
rd.getc
p P.io_wait_for(rd, 1, 0)
rd.timeout = 0.01
p P.io_wait_for(rd, 1, nil)
rd.getc
wr.close
[1, 2, 4, 5, 7].each { |e| p P.io_wait_for(rd, e, 0), P.fd_wait_for(rd.fileno, e) }
rd, wr = IO.pipe
rd.close
[1, 2, 4, 5, 7].each { |e| p P.io_wait_for(wr, e, 0), P.fd_wait_for(wr.fileno, e) }
p t { P.io_get_open_file(IO.allocate) }
p t { P.io_get_open_file(rd) }
p t { P.io_get_open_file(wr) }
wr.close
path = File.join(__dir__, "capi_procio.rb")
File.open(path) { |f| p P.io_path(f) == path }
p P.io_path(STDIN)
require "tmpdir"
Dir.mktmpdir do |dir|
  f = File.join(dir, "a")
  File.write(f, "x")
  File.open(f, "a") { |io| p P.io_mode_append(io) }
  File.open(f, "r") { |io| p P.io_mode_append(io) }
  ["w", "a", "r", "r+", "w+", File::WRONLY | File::CREAT | File::EXCL].each_with_index do |mode, i|
    name = File.join(dir, "m#{i}")
    File.write(name, "") if mode == "r" || mode == "r+"
    File.open(name, mode) { |io| p P.io_mode_open_flags(io) }
  end
end
p P.io_open_descriptor(path)

# The two sides of a popen stream (#3249)
io = IO.popen("cat", "r+")
side, tied = P.io_write_side(io)
p side.equal?(io), side.equal?(tied), side.equal?(P.io_write_side(io)[0]), P.io_write_side(side) == [side, nil]
p side.class, side.fileno == io.fileno, side.inspect == "#<IO:fd #{side.fileno}>", side.pid
p [io, side].map { |i| P.io_access(i) }, t { side.read }
p P.io_write_raw(io, "hi"), io.read(2), t { P.io_write_raw($stdin.dup, "") }
p side.write("abc"), io.read(3), side.autoclose?, side.external_encoding
io.sync = false
p side.sync, io.write("1"), side.write("2"), io.write("3")
p ObjectSpace.memsize_of(side) > 0
side.flush
p io.read(3)
side.autoclose = false
side.autoclose = true
io.binmode
p P.io_access(side), side.binmode?
copy = side.dup
p P.io_write_side(copy) == [copy, nil], copy.fileno == side.fileno
copy.close
p side.closed?, side.write("4"), io.flush.class, io.read(1), P.io_close(side), side.closed?, io.closed?
io.close
p $?.exitstatus

io = IO.popen("cat", "r+")
p P.io_tied_after_close_write(io), P.io_write_side(io) == [io, nil], P.io_access(io), io.read
io = IO.popen("cat", "r+")
side = P.io_write_side(io)[0]
io.close_read
p side.closed? ? true : side, P.io_write_side(io) == [io, nil], P.io_write_raw(io, "x")
io.close
# An extension's read flushes too (#3265).
io = IO.popen("cat", "r+")
io.sync = false
io.write("abc\n")
p P.io_check_readable(io), io.wait(1, 5), io.gets
io.close
p t { P.io_check_readable(io) }
Dir.mktmpdir do |dir|
  File.open(File.join(dir, "f"), "w+") do |f|
    f.write("abc")
    p P.io_check_readable(f), File.read(f.path)
    f.rewind
    p f.read(1), P.io_check_readable(f), f.read, f.pos
  end
end
["w", "r"].each do |mode|
  IO.popen("exit", mode) { |i| p P.io_write_side(i) == [i, nil], P.io_access(i) }
end
Dir.mktmpdir do |dir|
  f = File.join(dir, "out")
  io = IO.popen("cat", "r+")
  side = P.io_write_side(io)[0]
  side.reopen(File.open(f, "w"))
  io.write("to a file")
  p io.read, side.autoclose?
  io.close
  p File.read(f)
end
p P.cloexec
P.fdsets.each { |row| p row }

# GC
p P.gc_misc
p t { P.latest_gc_info("str") }
# The first object is kept alive, so that its finalizer runs at exit and
# not at whichever collection finds it dead.
$finalized = Object.new
P.finalizers($finalized, Object.new, proc { puts "finalizer ran" })

# Processes and files
p P.processes
p P.files

# Odds and ends
p P.misc
p P.source
p P.frame_info
p P.enum_with_size([1, 2, 3], [:a, :b]).size

# Classes
p t { P.class_new(Class) }, t { P.class_new("".singleton_class) }, t { P.class_new(1) }, t { P.class_new(Comparable) }
class ProcioBase; end
class ProcioSub < ProcioBase; end
p P.define_class("ProcioSub", ProcioBase) == ProcioSub
p t { P.define_class("ProcioSub", String) }, t { P.define_class("Comparable", Object) }
p t { P.define_class("ProcioNoSuper", nil) }
module ProcioOuter; class Inner; end; end
p t { P.define_class_under(ProcioOuter, "Inner", String) }, t { P.define_class_under(ProcioOuter, "Fresh", nil) }
p P.undef_method(ProcioBase, "never_defined")
p t { P.undef_method(Class.new.freeze, "never_defined") }.to_s.sub(/0x\h+/, "X"), t { P.undef_method(Module.new.freeze, "nope") }.to_s.sub(/0x\h+/, "X")
ProcioOuter.const_set(:K, 1)
$stderr = STDOUT
P.define_const(ProcioOuter, "K", 2)
$stderr = STDERR
p ProcioOuter::K
p P.util_tables
p t { P.size_overflow(false) }, t { P.size_overflow(true) }
