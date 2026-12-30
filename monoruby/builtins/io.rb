class IO
  # Enumerable and then File::Constants are mixed in by `startup.rb`,
  # after `require_relative 'enumerable'` (the module is not defined yet
  # at this point), in the order that gives CRuby's `IO.ancestors`.

  # The events `IO#wait` and a Fiber scheduler's `io_wait` take and
  # answer, as a mask (CRuby's RUBY_IO_READABLE and its relatives: the
  # values of poll(2)'s POLLIN, POLLPRI and POLLOUT).
  READABLE = 1
  PRIORITY = 2
  WRITABLE = 4

  SEEK_SET = 0
  SEEK_CUR = 1
  SEEK_END = 2
  # lseek(2)'s `SEEK_DATA` / `SEEK_HOLE`, which Linux and Darwin number
  # the other way round.
  SEEK_DATA, SEEK_HOLE = RUBY_PLATFORM.include?("darwin") ? [4, 3] : [3, 4]

  # Mix-ins tagging the exceptions raised by `*_nonblock` when the
  # operation would block. The concrete classes subclass the matching
  # Errno (on Linux EAGAIN == EWOULDBLOCK) and include these so
  # `rescue IO::WaitReadable` / `rescue IO::WaitWritable` work.
  module WaitReadable; end
  module WaitWritable; end
  # Raised when a wait bounded by a timeout (an IO's `timeout`, or a
  # fiber scheduler's `io_wait` answering false) runs out.
  class TimeoutError < IOError; end

  class EAGAINWaitReadable < Errno::EAGAIN
    include IO::WaitReadable
  end
  class EAGAINWaitWritable < Errno::EAGAIN
    include IO::WaitWritable
  end
  EWOULDBLOCKWaitReadable = EAGAINWaitReadable
  EWOULDBLOCKWaitWritable = EAGAINWaitWritable
  # Raised by Socket#connect_nonblock while the connect is in flight
  # (`rescue IO::WaitWritable`, then IO.select writable and retry).
  class EINPROGRESSWaitWritable < Errno::EINPROGRESS
    include IO::WaitWritable
  end
  class EINPROGRESSWaitReadable < Errno::EINPROGRESS
    include IO::WaitReadable
  end

  # CRuby's rb_io_s_new: Class#new plus a warning for a block. File
  # inherits it, so `File.new` allocates an instance of the class it is
  # called on and dispatches `initialize` (File#initialize opens the path).
  def self.new(...)
    if __block_given?
      warn("#{self}::new() does not take block; use #{self}::open() instead", uplevel: 1)
    end
    o = __builtin_allocate__
    o.__builtin_initialize__(...)
    o
  end

  # CRuby's IO#putc: a String argument writes its first character, any
  # other argument is converted with #to_int and the low byte is written.
  def putc(ch)
    if ch.is_a?(String)
      write(ch[0])
    else
      write((__num2long(ch) & 0xff).chr)
    end
    ch
  end

  # CRuby raises EOFError (not RuntimeError) at end of stream for the
  # `read*` family; #getbyte/#getc return nil at EOF.
  def readbyte
    raise IOError, "closed stream" if closed?
    b = getbyte
    raise EOFError, "end of file reached" if b.nil?
    b
  end

  def readchar
    raise IOError, "closed stream" if closed?
    c = getc
    raise EOFError, "end of file reached" if c.nil?
    c
  end

  def each_byte
    return __sized_enum(:each_byte, nil) unless __block_given?
    raise IOError, "closed stream" if closed?
    while (b = getbyte)
      yield b
    end
    self
  end

  def each_char
    return __sized_enum(:each_char, nil) unless __block_given?
    raise IOError, "closed stream" if closed?
    while (c = getc)
      yield c
    end
    self
  end

  def each_codepoint
    return __sized_enum(:each_codepoint, nil) unless __block_given?
    raise IOError, "closed stream" if closed?
    each_char { |c| yield c.ord }
    self
  end

  # The walk of `each_line`, with its arguments parsed.
  def __each_line(args, chomp)
    if args.size > 2
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 0..2)"
    end
    # CRuby rejects a zero limit before it reads (a zero-limit #gets
    # would return "" forever), but only once the walk starts: without a
    # block `each_line(0)` is an Enumerator that raises when iterated.
    # The limit is the second positional argument, or the first when it
    # is not a separator (nil, a String, or something with #to_str:
    # `rb_check_string_type` comes first in `extract_getline_args`).
    at = if args.size >= 2
           1
         elsif args.size == 1 && !args[0].is_a?(String) && __check_str(args[0]).nil?
           0
         end
    lim = nil
    if at && !args[at].nil?
      # The limit is read with NUM2LONG, so `each_line(0.5)` is a zero
      # limit too. It is converted once: #gets below takes the Integer.
      lim = __num2long(args[at])
      unless lim.equal?(args[at])
        args = args.dup
        args[at] = lim
      end
    end
    raise IOError, "closed stream" if closed?
    raise ArgumentError, "invalid limit: 0 for each_line" if lim == 0
    # CRuby's `each_line` reads through the internal `rb_io_getline`,
    # which — unlike `IO#gets` — leaves `$_` alone. We drive `#gets`
    # (it implements the full (sep, limit, chomp:) semantics natively),
    # so put `$_` back after every read, while still letting the block
    # assign it if it wants to.
    saved = $_
    while (line = gets(*args, chomp: chomp))
      $_ = saved
      yield line
      saved = $_
    end
    $_ = saved
    self
  end
  private :__each_line

  # CRuby builds the Enumerator before it looks at the stream, so
  # `closed_io.each_char` is an Enumerator and only iterating it raises.
  def each_line(*args, **kw)
    unless __block_given?
      # The Enumerator records the call as it was written, keywords
      # included (`each_line("x", chomp: true)`, #2708).
      return __sized_enum(__frame_this_func, nil, *args) if kw.empty?
      return to_enum(__frame_this_func, *args, **kw)
    end
    __each_line(args, kw.fetch(:chomp, false)) { |line| yield line }
  end
  __define_twin :each, :each_line

  def self.for_fd(fd, mode = nil, **opts)
    new(fd, mode, **opts)
  end

  # CRuby's rb_io_s_open (File.open is this method too): allocate +
  # `initialize` as Class#new does it — not through `new`, which a
  # subclass may have redefined, and with the block handed on to
  # `initialize` — then the block handling. The IO is closed when the block
  # exits, through #close dispatch so that overrides run, unless #closed?
  # already says so; an IOError meaning "already closed" is swallowed,
  # everything else (StandardError or not) propagates and replaces the
  # block's own exception.
  def self.open(...)
    io = __builtin_allocate__
    io.__builtin_initialize__(...)
    return io unless __block_given?
    begin
      yield io
    ensure
      unless io.closed?
        begin
          io.close
        rescue IOError => e
          raise unless IO.__closed_stream_error?(e)
        end
      end
    end
  end
end

class IO
  # IO.write / IO.binwrite (File inherits both, as in CRuby).
  #
  # A given offset suppresses truncation: the file is opened
  # write-create *without* TRUNC and seeked to the offset first.
  # `:open_args` replaces every other option (the write mode must be
  # given inside it — File.open's default read mode makes the write
  # fail, matching CRuby); otherwise `:mode` (String or Integer),
  # `:flags` (OR'd onto an Integer mode), `:perm` and the remaining
  # options are forwarded to File.open.
  def self.write(name, string, offset = nil, **opts)
    __class_write(name, string, offset, false, opts)
  end

  def self.binwrite(name, string, offset = nil, **opts)
    __class_write(name, string, offset, true, opts)
  end

  def self.__class_write(name, string, offset, binary, opts)
    if (open_args = opts[:open_args])
      # A trailing options Hash inside open_args is keyword-splatted:
      # File.open takes at most 3 positional arguments (CRuby treats the
      # trailing Hash of an open_args array as keyword options too).
      if open_args.is_a?(Array) && open_args.last.is_a?(Hash)
        *head, kw = open_args
        f = File.open(name, *head, **kw)
      else
        f = File.open(name, *open_args)
      end
    else
      opts = opts.dup
      mode = opts.delete(:mode)
      flags = opts.delete(:flags)
      perm = opts.delete(:perm)
      if mode.nil?
        mode = File::WRONLY | File::CREAT
        mode |= File::TRUNC unless offset
        mode |= File::BINARY if binary
        mode |= flags if flags
      elsif flags && mode.is_a?(Integer)
        mode |= flags
      end
      f = if opts.empty?
        perm ? File.open(name, mode, perm) : File.open(name, mode)
      else
        perm ? File.open(name, mode, perm, **opts) : File.open(name, mode, **opts)
      end
    end
    begin
      f.seek(offset) if offset
      f.write(string)
    ensure
      f.close
    end
  end
  private_class_method :__class_write

  # Have `scheduler` wait for `events` on `io`, with an entry in `waits`
  # (the IO's own list) while it does: what `#close` finds there. An entry
  # is the fiber, its thread, its scheduler, the events, and the Queue of
  # a close that waits for the fiber to leave.
  def self.__fiber_wait(waits, scheduler, io, events, timeout)
    wait = [Fiber.current, Thread.current, scheduler, events, nil]
    waits << wait
    begin
      scheduler.io_wait(io, events, timeout)
    ensure
      waits.delete(wait)
      wait[4]&.push(true)
    end
  end

  # The IO of `waits` has been closed for `events`. A scheduler without
  # `#fiber_interrupt` leaves the raising to the thread, as in CRuby.
  def self.__interrupt_fiber_waits(waits, events)
    current = Thread.current
    error = IOError.new("stream closed in another thread")
    left = Thread::Queue.new
    count = 0
    raise_here = false
    waits.dup.reverse_each do |wait|
      fiber, thread, scheduler, waited, = wait
      next if waited & events == 0 || !thread.alive?
      if scheduler.respond_to?(:fiber_interrupt)
        # A closing fiber that blocks the thread the scheduler runs on
        # cannot wait for what the scheduler does next.
        if thread != current || !Fiber.blocking?
          wait[4] = left
          count += 1
        end
        scheduler.fiber_interrupt(fiber, error)
      elsif thread == current
        raise_here = true
      else
        thread.raise(error)
      end
    end
    count.times { left.pop }
    raise error if raise_here
  end

  # A `read(2)` of `io` that `scheduler` does for the fiber (CRuby's
  # rb_fiber_scheduler_io_read_memory): `scheduler.io_read(io, buffer, 0, 0)`
  # with a locked buffer of `size` bytes for it to fill, which is gone
  # when the call returns. Answers the bytes read, none at the end of the
  # stream, or the `-errno` of a read that failed. The read has an entry
  # in `waits` like a wait (`__fiber_wait`). With `from`, a read at that
  # position of the stream: `scheduler.io_pread(io, buffer, from, 0, 0)`.
  def self.__fiber_read(waits, scheduler, io, size, from)
    wait = [Fiber.current, Thread.current, scheduler, READABLE, nil]
    waits << wait
    buffer = Buffer.__for_scheduler(size)
    begin
      result = if from
        scheduler.io_pread(io, buffer, from, 0, 0)
      else
        scheduler.io_read(io, buffer, 0, 0)
      end
      result = __to_int(result) unless ::Integer === result
      result < 0 ? result : buffer.get_string(0, result < size ? result : size)
    ensure
      buffer.__release
      waits.delete(wait)
      wait[4]&.push(true)
    end
  end

  # A `write(2)` of `bytes` to `io` that `scheduler` does
  # (rb_fiber_scheduler_io_write_memory): `scheduler.io_write(io, buffer,
  # 0, 0)` with a locked read-only buffer of the bytes. Answers how many
  # were written, or `-errno`. With `from`, a write at that position:
  # `scheduler.io_pwrite(io, buffer, from, 0, 0)`.
  def self.__fiber_write(waits, scheduler, io, bytes, from)
    wait = [Fiber.current, Thread.current, scheduler, WRITABLE, nil]
    waits << wait
    buffer = Buffer.__for_scheduler(bytes)
    begin
      result = if from
        scheduler.io_pwrite(io, buffer, from, 0, 0)
      else
        scheduler.io_write(io, buffer, 0, 0)
      end
      ::Integer === result ? result : __to_int(result)
    ensure
      buffer.__release
      waits.delete(wait)
      wait[4]&.push(true)
    end
  end
  private_class_method :__fiber_wait, :__interrupt_fiber_waits, :__fiber_read, :__fiber_write
end
