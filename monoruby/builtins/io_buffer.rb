class IO
  class Buffer
    include Comparable

    # The flags of a buffer (`IO::Buffer.new(size, flags)`, `#external?`
    # and its relatives): CRuby's `enum rb_io_buffer_flags`. The core
    # reads the same bits (`BUF_*` in `value/rvalue/io_buffer.rs`).
    EXTERNAL = 1
    INTERNAL = 2
    MAPPED = 4
    SHARED = 8
    LOCKED = 32
    PRIVATE = 64
    READONLY = 128

    # Byte orders (`enum rb_io_buffer_endian`). HOST_ENDIAN, the one of
    # the two this machine has, and PAGE_SIZE are the core's.
    LITTLE_ENDIAN = 4
    BIG_ENDIAN = 8
    NETWORK_ENDIAN = BIG_ENDIAN

    # The size `IO::Buffer.new` takes when it is given none.
    DEFAULT_SIZE = 65536

    # Error hierarchy (CRuby io_buffer.c). The Buffer class itself is
    # native; only the exception constants live here.
    class AllocationError < RuntimeError; end
    class AccessError < RuntimeError; end
    class LockedError < RuntimeError; end
    class InvalidatedError < RuntimeError; end
    class MaskError < ArgumentError; end

    # What the first buffer of the process says (`experimental` in
    # builtins/io_buffer.rs calls this once), at the caller's line.
    def self.__experimental
      # The line of the program: a buffer made for a fiber scheduler's
      # `io_read` is made under methods of the core, the native ones
      # among them (`<internal>:in 'IO#write'` under `puts`).
      at = caller.find { |line| !line.start_with?("<internal") }&.sub(/:in .*\z/, "")
      Kernel.warn("#{at}#{": " if at}warning: IO::Buffer is experimental and both the Ruby and C " \
                  "interface may change in the future!", category: :experimental)
    end
    private_class_method :__experimental

    # read(io, length = nil, offset = 0) -> Integer
    #
    # Reads from `io` into the buffer from `offset` on, until at least
    # `length` bytes are there (as much as one read gives, up to the end
    # of the buffer), and returns how many were read: 0 at the end of the
    # stream, `-errno` when the read failed.
    def read(io, length = nil, offset = 0)
      length, offset = __length_and_offset(length, offset)
      io = __io_for(io, length, offset)
      # CRuby's `rb_io_buffer_read`: in a non-blocking fiber the read is
      # the scheduler's, into this buffer.
      if (scheduler = Fiber.current_scheduler) && scheduler.respond_to?(:io_read)
        return scheduler.io_read(io, self, length, offset)
      end
      Kernel.raise AccessError, "Buffer is not writable!" if readonly?
      # One read(2) of the descriptor after another: what the stream has
      # buffered is not looked at (`io_buffer_read_internal`).
      __transfer(length, size - offset) do |total, room|
        chunk = io.__read_raw(room)
        set_string(chunk, offset + total)
        chunk.bytesize
      end
    end

    # pread(io, from, length = nil, offset = 0) -> Integer
    #
    # #read from the position `from` of `io`, which does not move.
    def pread(io, from, length = nil, offset = 0)
      from = __num2long(from)
      length, offset = __length_and_offset(length, offset)
      io = __io_for(io, length, offset)
      if (scheduler = Fiber.current_scheduler) && scheduler.respond_to?(:io_pread)
        return scheduler.io_pread(io, self, from, length, offset)
      end
      Kernel.raise AccessError, "Buffer is not writable!" if readonly?
      __transfer(length, size - offset) do |total, room|
        chunk = io.pread(room, from + total)
        set_string(chunk, offset + total)
        chunk.bytesize
      end
    end

    # write(io, length = nil, offset = 0) -> Integer
    #
    # Writes the buffer from `offset` on to `io`, at least `length` bytes
    # of it, and returns how many were written, or `-errno`.
    def write(io, length = nil, offset = 0)
      length, offset = __length_and_offset(length, offset)
      io = __io_for(io, length, offset)
      # `rb_io_buffer_write`: the scheduler's in a non-blocking fiber.
      if (scheduler = Fiber.current_scheduler) && scheduler.respond_to?(:io_write)
        return scheduler.io_write(io, self, length, offset)
      end
      # write(2) to the descriptor, ahead of what the stream has buffered.
      __transfer(length, size - offset) do |total, room|
        io.__write_raw(get_string(offset + total, room))
      end
    end

    # pwrite(io, from, length = nil, offset = 0) -> Integer
    #
    # #write at the position `from` of `io`, which does not move.
    def pwrite(io, from, length = nil, offset = 0)
      from = __num2long(from)
      length, offset = __length_and_offset(length, offset)
      io = __io_for(io, length, offset)
      if (scheduler = Fiber.current_scheduler) && scheduler.respond_to?(:io_pwrite)
        return scheduler.io_pwrite(io, self, from, length, offset)
      end
      __transfer(length, size - offset) do |total, room|
        io.pwrite(get_string(offset + total, room), from + total)
      end
    end

    private

    # CRuby's `io_buffer_extract_length_offset`: the offset is looked at
    # first, and the default length is the rest of the buffer.
    def __length_and_offset(length, offset)
      if offset.nil?
        offset = 0
      else
        Kernel.raise TypeError, "not an Integer" unless ::Integer === offset
        Kernel.raise ArgumentError, "Offset can't be negative!" if offset < 0
      end
      if length.nil?
        if offset > size
          Kernel.raise ArgumentError, "The given offset is bigger than the buffer size!"
        end
        length = size - offset
      else
        Kernel.raise TypeError, "not an Integer" unless ::Integer === length
        Kernel.raise ArgumentError, "Length can't be negative!" if length < 0
      end
      [length, offset]
    end

    def __io_for(io, length, offset)
      unless io.is_a?(::IO)
        given = io
        io = ::IO.try_convert(given) or
          Kernel.raise TypeError, "no implicit conversion of #{__builtin_class_name(given)} into IO"
      end
      if offset > size || length > size - offset
        Kernel.raise ArgumentError, "Specified offset+length is bigger than the buffer size!"
      end
      Kernel.raise IOError, "closed stream" if io.closed?
      io
    end

    # The loop of CRuby's `io_buffer_read_internal` and its relatives:
    # one transfer of the whole remaining room after another until
    # `length` bytes are through or the stream ends. A failure is the
    # answer, as `-errno`, not an exception; an IO opened the other way
    # round is EBADF.
    def __transfer(length, room)
      total = 0
      while room > 0
        done = yield(total, room)
        break if done == 0
        total += done
        room -= done
        break if total >= length
      end
      total
    rescue EOFError
      total
    rescue SystemCallError => e
      -e.errno
    rescue IOError
      -Errno::EBADF::Errno
    end
  end
end
