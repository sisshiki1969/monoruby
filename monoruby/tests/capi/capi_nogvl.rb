require "capi_nogvl"

# A hang here is a bug under test: say which case hung and fail fast
# rather than run into the test harness's timeout.
$phase = "start"
Thread.new do
  sleep 60
  $stderr.puts "capi_nogvl: hung in #{$phase}"
  # What each side was doing, for a hang only CI reproduces.
  $stderr.puts "  #{$diag.call.inspect}" if $diag
  exit!(1)
end

# No unblock function: the call just runs.
p CapiNogvl.plain(:x), CapiNogvl.plain([1, 2])

def blocked(t)
  Thread.pass until t.stop?
  sleep 0.1 # past rb_thread_call_without_gvl into the read
end

# Thread#wakeup runs the unblock function.
$phase = "wakeup"
t = Thread.new { CapiNogvl.with_ubf }
blocked(t)
t.wakeup
p t.value

# RUBY_UBF_IO: the interrupt's signal ends the read with EINTR.
$phase = "ubf_io"
t = Thread.new { CapiNogvl.with_ubf_io }
blocked(t)
t.wakeup
p t.value

# Thread#raise also unblocks, and the exception arrives afterwards.
$phase = "raise"
t = Thread.new do
  Thread.current.report_on_exception = false
  CapiNogvl.with_ubf
end
blocked(t)
t.raise(RuntimeError, "boom")
p((t.value rescue [$!.class, $!.message]))

# A trapped signal on the main thread runs main's unblock function, and
# the handler runs once main is back.
$phase = "signal"
going = false
done = false
main = Thread.current
interrupter = Thread.new do
  Thread.pass until going && main.stop?
  sleep 0.1
  prev = Signal.trap(:HUP) { done = true }
  begin
    Process.kill(:HUP, Process.pid)
    sleep 0.001 until done
  ensure
    Signal.trap(:HUP, prev)
  end
end
$diag = -> { [done, main.status, interrupter.status, interrupter.backtrace] }
going = true
p CapiNogvl.with_ubf
interrupter.join
p done

# The same with no grace period: the signal can reach main before its
# read starts, and main must still run the handler when it next waits
# (here in #join) rather than park with the signal pending.
$phase = "signal, early"
3.times do
  going = false
  done = false
  interrupter = Thread.new do
    Thread.pass until going && main.stop?
    prev = Signal.trap(:HUP) { done = true }
    begin
      Process.kill(:HUP, Process.pid)
      sleep 0.001 until done
    ensure
      Signal.trap(:HUP, prev)
    end
  end
  $diag = -> { [done, main.status, interrupter.status, interrupter.backtrace] }
  going = true
  r = CapiNogvl.with_ubf
  interrupter.join
  p [r, done]
end

# RUBY_UBF_IO with no grace period: the signal can land before the read
# starts; the joiner re-sends it until it takes.
$phase = "ubf_io, early"
3.times do
  t = Thread.new { CapiNogvl.with_ubf_io }
  Thread.pass until t.stop?
  t.wakeup
  p t.value
end

# Ruby run from inside a call without the GVL (#3005): the GVL is taken
# back for a Fiddle::Closure the C code calls...
$diag = nil
$phase = "closure"
require "fiddle"
def closure(&block)
  c = Fiddle::Closure::BlockCaller.new(Fiddle::TYPE_INT, [Fiddle::TYPE_INT], &block)
  ($closures ||= []) << c
  c.to_i
end
def t
  yield
rescue => e
  [e.class, e.message]
end
N = CapiNogvl
inc = closure { |x| x + 1 }
p N.closure(inc, 10, 3, 0), Thread.new { N.closure(inc, 1, 1, 0) }.value
p t { N.closure(closure { |x| raise ArgumentError, "boom #{x}" }, 5, 1, 0) }
p catch(:out) { N.closure(closure { |x| throw :out, x }, 6, 1, 0) }
log = []
p t { N.closure(closure { |x| log << x; raise "first" }, 1, 3, 0) }, log
p N.closure(inc, 1, 1, 0)
# Nested, with calls that keep the GVL and calls that release it.
bad = closure { |x| raise "inner #{x}" }
p N.closure(closure { |x| (N.closure(bad, x, 1, 0) rescue -1) + N.closure(inc, x, 1, 0) + N.plain(x) }, 7, 2, 0)
# A closure's error is kept while the call goes on and others collect.
$phase = "closure, gc"
thr = Thread.new do
  Thread.current.report_on_exception = false
  N.closure(closure { |x| raise "kept " * x }, 3, 1, 50)
end
5.times { GC.start; Array.new(1000) { "x" * 30 }; sleep 0.005 }
p t { thr.value }
# Fibers left inside a closure while the thread goes on.
$phase = "closure, fiber"
f = Fiber.new { N.closure(closure { |x| Fiber.yield(x) + 1 }, 7, 1, 0) }
p f.resume, N.closure(inc, 100, 1, 0), f.resume(41)
# Several threads in and out of the lock.
$phase = "closure, threads"
p 4.times.map { |i| Thread.new { N.closure(closure { |x| Thread.pass; x }, i, 200, 0) } }.map(&:value)

# ... and by rb_thread_call_with_gvl. An exception leaves the C code that
# runs without the GVL at once.
$phase = "with_gvl"
p N.has_gvl
p N.with_gvl(3) { |i| [i, Thread.current.status, GC.start] }, N.regions_left
p t { N.with_gvl(3) { |i| raise "in #{i}" if i == 1 } }, N.regions_left
p catch(:out) { N.with_gvl(3) { |i| throw :out, i } }, N.regions_left
p N.with_gvl(3) { |i| break i + 40 }, N.regions_left
p N.with_gvl(2) { |i| N.with_gvl(2) { |j| i * 10 + j } + [t { N.with_gvl(1) { raise "nested" } }] }
p t { N.with_gvl(1) { N.closure(bad, 1, 1, 0) } }
p t { N.closure(closure { |x| N.with_gvl(1) { raise "with_gvl #{x}" }; 0 }, 4, 1, 0) }
f = Fiber.new { N.with_gvl(1) { Fiber.yield(1); raise "in a fiber" } }
p f.resume, t { N.with_gvl(1) { raise "outside" } }, t { f.resume }, N.with_gvl(1) { 5 }
p N.with_gvl(1) { Process.wait(fork { exit!(3) }); $?.exitstatus }

# Interrupts: during the Ruby part they arrive there, and the unblock
# function is in force again after it.
$phase = "with_gvl, wakeup"
running = nil
thr = Thread.new { N.with_gvl_ubf { running = Thread.current.status } }
blocked(thr)
thr.wakeup
p running, thr.value
$phase = "with_gvl, raise"
[proc { sleep }, proc { }].each do |body|
  thr = Thread.new do
    Thread.current.report_on_exception = false
    N.with_gvl_ubf(&body)
  end
  blocked(thr)
  thr.raise(RuntimeError, "interrupted")
  p t { thr.value }
end
$phase = "with_gvl, raise at the end"
p t { N.with_gvl(2) { |i| Thread.handle_interrupt(RuntimeError => :never) { Thread.current.raise("late #{i}") } } }
$phase = "with_gvl, kill"
thr = Thread.new { N.with_gvl_ubf { sleep } ; :not_reached }
blocked(thr)
thr.kill
p thr.join(10) == thr, thr.value
