# What a read or a write of a non-blocking fiber does under a fiber
# scheduler that has, or lacks, the hook for it (#3352).
#
#   scheduler_hookless.rb HOOKS OP
#
# HOOKS names the hooks the scheduler defines ("r": io_read, "w":
# io_write, "p": io_pread and io_pwrite, "none"), OP the operation
# (`OPS`). Prints what happened in order, warnings included, each with
# the line of this file it was given at.
hooks, op = ARGV
$log = []
def Warning.warn(msg, category: nil)
  line = $noline ? nil : msg[/\A#{Regexp.escape(__FILE__)}:(\d+): /, 1]
  $log << "warning[#{category}] at #{line || "?"}: #{msg[/warning: (.{24})/, 1]}"
end

class Scheduler
  def block(blocker, timeout = nil) = Fiber.yield
  def unblock(blocker, fiber) = nil
  def kernel_sleep(duration = nil) = nil
  def io_wait(io, events, timeout)
    IO.select([io])
    events
  end
  def fiber_interrupt(fiber, exception) = nil
  def fiber(&block)
    fiber = Fiber.new(blocking: false, &block)
    fiber.resume
    fiber
  end
  def close = nil
end

if hooks.include?("r")
  class Scheduler
    def io_read(io, buffer, length, offset)
      $log << "io_read"
      Fiber.blocking { buffer.read(io, length, offset) }
    end
  end
end
if hooks.include?("w")
  class Scheduler
    def io_write(io, buffer, length, offset)
      $log << "io_write"
      Fiber.blocking { buffer.write(io, length, offset) }
    end
  end
end
if hooks.include?("p")
  class Scheduler
    def io_pread(io, buffer, from, length, offset)
      $log << "io_pread"
      Fiber.blocking { buffer.pread(io, from, length, offset) }
    end

    def io_pwrite(io, buffer, from, length, offset)
      $log << "io_pwrite"
      Fiber.blocking { buffer.pwrite(io, from, length, offset) }
    end
  end
end

path = "#{ENV.fetch("TMPDIR", "/tmp")}/monoruby_scheduler_hookless.#{$$}"
File.binwrite(path, "line1\nline2\nline3\n")
OPS = {
  "sysread" => ->(r, w, f) { r.sysread(2) },
  "read" => ->(r, w, f) { r.read(2) },
  "gets_twice" => ->(r, w, f) {
    r.gets
    r.gets
  },
  "readpartial" => ->(r, w, f) { r.readpartial(2) },
  # `IO#read_nonblock` is written in Ruby in CRuby, which gives the
  # warning at its own line there.
  "read_nonblock" => ->(r, w, f) {
    $noline = true
    r.read_nonblock(2)
  },
  "eof" => ->(r, w, f) { r.eof? },
  "file_read" => ->(r, w, f) { File.read(path) },
  "foreach" => ->(r, w, f) { File.foreach(path).to_a.size },
  "file_pread" => ->(r, w, f) { f.pread(3, 1) },
  "write" => ->(r, w, f) { w.write("x") },
  "write_sync" => ->(r, w, f) {
    w.sync = true
    w.write("x")
  },
  "puts" => ->(r, w, f) {
    w.sync = true
    w.puts("x")
  },
  "syswrite" => ->(r, w, f) { w.syswrite("x") },
  "write_nonblock" => ->(r, w, f) { w.write_nonblock("x") },
  # A write that is buffered makes no system call until the flush.
  "file_write" => ->(r, w, f) {
    g = File.open(path, "w")
    g.write("abc")
    $log << "written"
    g.close
    $log << "closed"
    0
  },
  "file_write_unflushed" => ->(r, w, f) {
    $kept = File.open(path, "w")
    $kept.write("abc")
  },
  "file_pwrite" => ->(r, w, f) { File.open(path, "r+") { |g| g.pwrite("abc", 2) } },
  "copy_stream" => ->(r, w, f) { IO.copy_stream(f, w) },
  # Nor does a read of what is buffered.
  "gets_buffered" => ->(r, w, f) {
    $ahead.gets
    $log << "got"
    $ahead.gets
  },
  "sysread_buffered" => ->(r, w, f) {
    r.ungetc("q")
    r.sysread(1) rescue $!.class
  },
  "read_nonblock_buffered" => ->(r, w, f) {
    r.ungetc("q")
    r.read_nonblock(1)
  },
  "blocking_fiber" => ->(r, w, f) { Fiber.new(blocking: true) { r.read(2) }.resume },
  # The one warning of the process is used up while the category is off.
  "category_off" => ->(r, w, f) {
    Warning[:experimental] = false
    r.read(1)
    Warning[:experimental] = true
    r.read(1)
  },
  "read_then_write" => ->(r, w, f) {
    r.read(1)
    w.syswrite("x")
    r.read(1)
  },
}

result = nil
$ahead = File.open(path)
$ahead.gets
Thread.new do
  r, w = IO.pipe
  w.write "abc\ndef\n"
  f = File.open(path)
  Fiber.set_scheduler(Scheduler.new)
  Fiber.schedule do
    $log << "begin"
    result = OPS.fetch(op).call(r, w, f)
    $log << "end"
  end
  Fiber.set_scheduler(nil)
end.join
File.delete(path)
puts $log, "result #{result.inspect}"
