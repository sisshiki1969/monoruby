# monoruby-hidden-ivars: true
# ffi_c.rb – monoruby replacement for ffi_c.so (the C extension of the ffi gem)
#
# When monoruby finds ffi_c.so in the load path it loads this file instead.
# This file defines all Ruby-visible classes / constants that ffi_c.so would
# have provided, on top of monoruby's shared native-call primitives
# (`Fiddle.___call` / `___read` / `___write` / `___dlopen` / …, registered by
# the Rust backend in src/builtins/fiddle.rs).
#
# Those primitives are deliberately shared with `Fiddle` rather than
# duplicated under `FFI`: there is one implementation to keep correct, and
# the JIT inliners for `___read` / `___write` — which only ever existed on
# the Fiddle registrations — now apply to the FFI path too.
#
# The pure-Ruby files shipped with the ffi gem
# (lib/ffi/*.rb – library.rb, struct.rb, pointer.rb, …) are loaded afterwards
# and add further methods to these base classes.

require "fiddle"

module FFI
  # ::IO::Buffer in a global variable, for allocation on hot paths that
  # run with many receiver classes (FFI::Struct.new) — see the comment
  # there for why those paths must not load a constant.
  $__ffi_gc_buffer = ::IO::Buffer
  # VERSION is set by the ffi gem's lib/ffi/version.rb

  # `Fiddle.___prepare` flags (kept in sync with src/builtins/fiddle.rs).
  PREPARE_RETURN_STRING = 1
  PREPARE_BLOCKING      = 2

  # =========================================================================
  # Type codes – integer constants matching the Rust backend
  # (src/builtins/fiddle.rs). They follow CRuby's Fiddle convention so that
  # `-Fiddle::TYPE_INT` (used by opengl-bindings2 and friends) means
  # "unsigned int". Keep these in sync with stdlib/fiddle.rb.
  # =========================================================================
  TYPE_VOID       =  0
  TYPE_VOIDP      =  1
  TYPE_CHAR       =  2
  TYPE_SHORT      =  3
  TYPE_INT        =  4
  TYPE_LONG       =  5
  TYPE_LONG_LONG  =  6
  TYPE_FLOAT      =  7
  TYPE_DOUBLE     =  8

  # Unsigned variants — CRuby convention is to negate the signed code.
  TYPE_UCHAR      = -TYPE_CHAR
  TYPE_USHORT     = -TYPE_SHORT
  TYPE_UINT       = -TYPE_INT
  TYPE_ULONG      = -TYPE_LONG
  TYPE_ULONG_LONG = -TYPE_LONG_LONG

  # Platform aliases (8 bytes on x86-64 Linux).
  TYPE_INTPTR_T   = TYPE_LONG
  TYPE_UINTPTR_T  = TYPE_ULONG
  TYPE_PTRDIFF_T  = TYPE_LONG
  TYPE_SIZE_T     = TYPE_ULONG
  TYPE_SSIZE_T    = TYPE_LONG

  # A `char *` argument: a String that has a NUL in it is refused.
  TYPE_CONST_STRING = 10

  # C's bool, one byte. A call takes and answers true / false for it;
  # `___read` / `___write` deal in the byte.
  TYPE_BOOL       = 11

  # C's `long double`: the digits in a String, or a number to be stored.
  TYPE_LONG_DOUBLE = 12

  # Added to the code of an integer wider than a byte, `___read` /
  # `___write` have its bytes in the order that is not the machine's.
  TYPE_SWAPPED    = 0x100

  # SIZEOF_* for x86-64 Linux. ffi_c.so does not actually export these
  # (they are a Fiddle convention), but monoruby has always defined them
  # under FFI, so keep them for compatibility.
  SIZEOF_VOIDP     = 8
  SIZEOF_CHAR      = 1
  SIZEOF_SHORT     = 2
  SIZEOF_INT       = 4
  SIZEOF_LONG      = 8
  SIZEOF_LONG_LONG = 8
  SIZEOF_FLOAT     = 4
  SIZEOF_DOUBLE    = 8
  SIZEOF_BOOL      = 1
  SIZEOF_INTPTR_T  = 8
  SIZEOF_UINTPTR_T = 8
  SIZEOF_PTRDIFF_T = 8
  SIZEOF_SIZE_T    = 8
  SIZEOF_SSIZE_T   = 8

  # =========================================================================
  # FFI::Platform – minimal constants needed before the gem's platform.rb
  # The gem's lib/ffi/platform.rb will add/override additional constants.
  # =========================================================================
  module Platform
    # In bits. `long double` is x87's or IEEE's 128-bit format, and a
    # `double` on Apple's aarch64.
    long_double = RUBY_PLATFORM.match?(/\A(arm64|aarch64)-darwin/) ? 64 : 128
    { INT8: 8, INT16: 16, INT32: 32, INT64: 64, LONG: 64, FLOAT: 32, DOUBLE: 64,
      LONG_DOUBLE: long_double, ADDRESS: 64 }.each do |type, bits|
      const_set(:"#{type}_SIZE", bits)
      const_set(:"#{type}_ALIGN", bits)
    end
    # The extension's Platform.c defines this on glibc (LIBC_SO from
    # <gnu/lib-names.h>), and the gem's platform.rb takes it for LIBC;
    # without it LIBC is "libc.so", a linker script dlopen refuses.
    GNU_LIBC = "libc.so.6" if RUBY_PLATFORM.include?("linux") && !RUBY_PLATFORM.include?("musl")
  end

  class NotFoundError < LoadError; end

  # Memory at address 0 was to be read or written.
  class NullPointerError < RuntimeError; end

  # =========================================================================
  # Callbacks from threads that Ruby did not create
  #
  # Ruby cannot run on such a thread. Its call is sent to a Ruby thread, the
  # dispatcher, which starts a new thread for it, and the C thread waits
  # until that is through (`ForeignCall` in `src/builtins/fiddle.rs`). There
  # is one dispatcher per Ractor, started with the first callback; all this,
  # the names of the threads included, is what ffi_c.so does.
  # =========================================================================
  class AsyncDispatcher
    def self.current
      Ractor.store_if_absent(:__ffi_async_cb_dispatcher__) { new }
    end

    # The descriptor the calls are written to.
    attr_reader :fd

    def initialize
      @calls, @writer = ::IO.pipe
      @fd = @writer.fileno
      start
    end

    # In a forked child, whose only thread is the one that forked: start
    # again, on a pipe that is not the parent's. The closures that exist know
    # the number of its write end, so that stays.
    def restart
      @calls.close
      @calls, writer = ::IO.pipe
      @writer.reopen(writer)
      writer.close
      start
    end

    private

    def start
      calls = @calls
      thread = Thread.new do
        while call = calls.read(8)
          run(call.unpack1("J"))
        end
      end
      thread.name = "FFI Callback Dispatcher"
      thread.thread_variable_set(:fork_safe, true)
    end

    def run(call)
      thread = Thread.new do
        Fiddle.___foreign_run(call)
      rescue Exception
        # Nobody to raise it to: the C function gets 0.
      end
      thread.name = "FFI Callback Runner"
    end
  end
  private_constant :AsyncDispatcher

  def self._async_cb_dispatcher_atfork_child
    Ractor.current[:__ffi_async_cb_dispatcher__]&.restart
  end

  # =========================================================================
  # FFI::Type – type descriptor objects. They never change once made: frozen,
  # so that they can be shared between Ractors.
  # =========================================================================
  class Type
    attr_reader :name, :size, :alignment, :native_type

    # `Type.new(type)` copies a type; `Type.new(number)`, ffi_c.so's own
    # number of a native type, has the size of `void` there too.
    def initialize(value, size = nil, alignment = nil)
      if size.nil?
        if value.is_a?(Type)
          size      = value.size
          alignment = value.alignment
          value     = value.name
        elsif value.is_a?(Integer)
          size = alignment = 1
          value = value.to_s
        else
          raise ArgumentError, "wrong type"
        end
      end
      @name        = value.frozen? ? value : value.dup.freeze
      @size        = size
      @alignment   = alignment
      @native_type = @name
      freeze
    end

    def to_s;   @name; end
    def inspect; "#<FFI::Type #{@name}>"; end

    # Subclass used for every built-in primitive type
    class Builtin < Type
      # type_code: integer constant used when calling Fiddle.___call
      attr_reader :type_code
      # Whether this is a C number: what `NUM2INT`, `NUM2DBL` and their like
      # convert, which `___invoke` / `___call` / `___write` do themselves.
      attr_reader :__number

      def initialize(name, size, alignment, type_code)
        @type_code = type_code
        @__number = type_code != TYPE_VOIDP && type_code != TYPE_VOID &&
                    type_code != TYPE_BOOL && type_code != TYPE_LONG_DOUBLE
        super(name, size, alignment)
      end
    end

    # ---------- built-in type constants ------------------------------------

    VOID     = Builtin.new('void',      0, 1,  TYPE_VOID)
    BOOL     = Builtin.new('bool',      1, 1,  TYPE_BOOL)

    INT8     = Builtin.new('int8',      1, 1,  TYPE_CHAR)
    UINT8    = Builtin.new('uint8',     1, 1,  TYPE_UCHAR)
    INT16    = Builtin.new('int16',     2, 2,  TYPE_SHORT)
    UINT16   = Builtin.new('uint16',    2, 2,  TYPE_USHORT)
    INT32    = Builtin.new('int32',     4, 4,  TYPE_INT)
    UINT32   = Builtin.new('uint32',    4, 4,  TYPE_UINT)
    INT64    = Builtin.new('int64',     8, 8,  TYPE_LONG_LONG)
    UINT64   = Builtin.new('uint64',    8, 8,  TYPE_ULONG_LONG)
    FLOAT32  = Builtin.new('float',     4, 4,  TYPE_FLOAT)
    FLOAT64  = Builtin.new('double',    8, 8,  TYPE_DOUBLE)
    POINTER  = Builtin.new('pointer',   8, 8,  TYPE_VOIDP)
    STRING   = Builtin.new('string',    8, 8,  TYPE_VOIDP)  # char*

    LONG     = Builtin.new('long',      8, 8,  TYPE_LONG)
    ULONG    = Builtin.new('ulong',     8, 8,  TYPE_ULONG)
    LONG_LONG = INT64
    ULONG_LONG = UINT64

    # A BigDecimal in Ruby, whose digits travel to and from Fiddle as a
    # String.
    LONGDOUBLE = Builtin.new('long_double', Platform::LONG_DOUBLE_SIZE / 8,
                             Platform::LONG_DOUBLE_ALIGN / 8, TYPE_LONG_DOUBLE)

    # Variadic marker – used by attach_function to detect varargs
    VARARGS = Builtin.new('varargs', 0, 1, TYPE_VOID)

    # C convenience aliases
    CHAR     = INT8
    UCHAR    = UINT8
    SHORT    = INT16
    USHORT   = UINT16
    INT      = INT32
    UINT     = UINT32
    FLOAT    = FLOAT32
    DOUBLE   = FLOAT64

    BUFFER_IN    = POINTER
    BUFFER_OUT   = POINTER
    BUFFER_INOUT = POINTER

    # Type::Mapped – wraps a DataConverter to add to_native / from_native
    class Mapped < Type
      attr_reader :converter, :type_code

      def initialize(converter)
        @converter = converter
        nt = converter.native_type
        @type_code = nt.type_code
        super("mapped(#{nt.name})", nt.size, nt.alignment)
      end

      # The underlying C type (a struct layout builds the field for it), as
      # FFI::Type::Mapped#native_type answers in ffi_c.so.
      def native_type
        @converter.native_type
      end
      alias type native_type

      def to_native(value, ctx = nil)
        @converter.to_native(value, ctx)
      end

      def from_native(value, ctx = nil)
        @converter.from_native(value, ctx)
      end
    end

    # Map from ffi gem symbol names to Type objects
    NAMES = {
      void:       VOID,
      bool:       BOOL,
      int8:       INT8,   char:      INT8,
      uint8:      UINT8,  uchar:     UINT8,
      int16:      INT16,  short:     INT16,
      uint16:     UINT16, ushort:    UINT16,
      int32:      INT32,  int:       INT32,
      uint32:     UINT32, uint:      UINT32,
      int64:      INT64,  long_long: INT64,  longlong:  INT64,
      uint64:     UINT64, ulong_long: UINT64, ulonglong: UINT64,
      float:      FLOAT32, float32: FLOAT32,
      double:     FLOAT64, float64: FLOAT64,
      pointer:    POINTER, voidp:   POINTER,
      string:     STRING,
      long:       LONG,
      ulong:      ULONG,
      long_double: LONGDOUBLE,
      buffer_in:  BUFFER_IN,
      buffer_out: BUFFER_OUT,
      buffer_inout: BUFFER_INOUT,
      varargs:    VARARGS,
    }.freeze

    def self.[](name)
      NAMES[name] or raise TypeError, "unknown FFI type: #{name.inspect}"
    end

    # Resolve a type descriptor to an FFI::Type. Mirrors the lookup the
    # ffi gem's `find_field_type` does (struct.rb), so Symbol, Struct
    # subclass, `Struct.by_value` (a Type), and `[type, count]` array
    # literals all work.
    def self.find(type, type_map = nil)
      return type if type.is_a?(FFI::Type)
      if type.is_a?(::Class) && type < FFI::Struct
        return FFI::Type::Struct.new(type)
      end
      if type.is_a?(::Array)
        return FFI::Type::Array.new(find(type[0], type_map), type[1])
      end
      if type_map
        mapped = type_map[type]
        return find(mapped, nil) if mapped
      end
      name = type.is_a?(::String) ? type.to_sym : type
      NAMES.fetch(name) { raise TypeError, "unknown type '#{type}'" }
    end
  end

  # FFI::ArrayType – inline fixed-length array of `elem_type` repeated
  # `length` times. Used for layout entries like `:filters, [:pointer, 10]`.
  # `FFI::Type::Array` is the same class, as in ffi_c.so.
  class ArrayType < Type
    attr_reader :elem_type, :length

    def initialize(elem_type, length)
      unless elem_type.is_a?(FFI::Type)
        raise TypeError, "wrong argument type #{elem_type.class} (expected FFI::Type)"
      end
      @elem_type = elem_type
      @length    = length
      super("array(#{elem_type.name}, #{length})",
            elem_type.size * length,
            elem_type.alignment)
    end
  end

  # FFI::StructByValue – a struct that is no pointer to one: what
  # `Struct.by_value` answers, for a parameter or a result of a function,
  # and the type of a struct field inside another struct.
  # `FFI::Type::Struct` is the same class, as in ffi_c.so.
  class StructByValue < Type
    attr_reader :struct_class, :layout

    def initialize(struct_class)
      layout = struct_class.instance_variable_get(:@layout)
      unless layout.instance_of?(FFI::StructLayout)
        raise TypeError, "wrong type in @layout ivar (expected FFI::StructLayout)"
      end
      @struct_class = struct_class
      @layout       = layout
      super("struct(#{struct_class.name})", layout.size, layout.alignment)
    end

    # What Fiddle takes for the struct in a signature.
    def type_code
      @layout.__type_code
    end

    # The struct whose bytes a call returned, or passed to a callback, in
    # memory of its own.
    def __from_bytes(bytes)
      @struct_class.new(MemoryPointer.new(@size).put_bytes(0, bytes))
    end
  end

  class Type
    Array  = ::FFI::ArrayType
    Struct = ::FFI::StructByValue
  end

  # =========================================================================
  # FFI::AbstractMemory – base class for memory-backed objects
  #
  # Every access goes through a check, as in ffi_c.so's AbstractMemory.h:
  # inside the memory when its size is known, not through NULL, not into a
  # frozen object. The three are one comparison each way here: `@__rlimit`
  # is the first offset that may not be read and `@__wlimit` the first that
  # may not be written, UNBOUNDED for a pointer of unknown size and -1 when
  # nothing may be accessed at all.
  # =========================================================================
  class AbstractMemory
    # Above every address and size there is, and still a Fixnum: the limits
    # are compared on every access.
    UNBOUNDED = (1 << 62) - 1
    private_constant :UNBOUNDED

    attr_reader :address, :type_size
    attr_reader :__rlimit

    alias to_i address
    def __pointer; self; end

    # What of the memory is both readable and writable.
    def __limit
      @__wlimit
    end

    # What `FieldAccess` asks a Struct as well as a memory object for.
    alias __address address

    # Makes this object the memory at `address`, `limit` bytes of it.
    def __at!(address, limit = UNBOUNDED)
      @address   = address
      @type_size = 1
      @__rlimit  = @__wlimit = address == 0 ? -1 : limit
      self
    end

    # The size of the memory in bytes: LONG_MAX for a pointer that does not
    # know it.
    def size
      limit = @__rlimit
      limit = @__size || UNBOUNDED if limit < 0
      limit == UNBOUNDED ? 0x7fff_ffff_ffff_ffff : limit
    end
    alias total size

    def null?
      @address == 0
    end

    # Makes this object `limit` bytes at `address` inside the memory
    # `owner` holds, which stays alive as long as this object does.
    def __view!(owner, address, limit, writable = true, readable = true)
      @address   = address
      @type_size = owner.type_size
      @__rlimit  = readable ? limit : -1
      @__wlimit  = writable ? limit : -1
      @__parent  = owner
      # Part of NULL: there is nothing in it, but it has a size.
      @__size    = limit unless readable
      self
    end

    def __writable?
      @__wlimit >= 0
    end

    # Frozen memory cannot be written.
    def freeze
      @__wlimit = -1 unless frozen?
      super
    end

    # Whether integers are in the byte order that is not the machine's
    # (`Pointer#order`).
    def __swapped?
      false
    end

    # ---- checks ----

    # The error for a read / write of `len` bytes that the limit refused.
    def __read_error(offset, len)
      __access_error("read") if @__rlimit < 0
      __bounds_error(offset, len)
    end

    def __write_error(offset, len)
      __access_error("write") if @__wlimit < 0
      __bounds_error(offset, len)
    end

    def __access_error(what)
      raise (null? ? NullPointerError : RuntimeError),
            "invalid memory #{what} at address=#{FFI.__address(@address)}"
    end
    private :__access_error

    def __bounds_error(offset, len)
      raise IndexError, "Memory access offset=#{offset} size=#{len} is out of bounds"
    end

    def __check_read(offset, len)
      __read_error(offset, len) if offset < 0 || len < 0 || offset + len > @__rlimit
    end

    def __check_write(offset, len)
      __write_error(offset, len) if offset < 0 || len < 0 || offset + len > @__wlimit
    end

    # ---- numbers ----

    # The comment the source given to `class_eval` needs for the instance
    # variables in it to be the hidden ones this file has.
    HIDDEN = "# monoruby-hidden-ivars: true\n"
    private_constant :HIDDEN

    # name => [type code, size, other names]
    NUMBERS = {
      int8:    [TYPE_CHAR,       1, %w[char]],
      uint8:   [TYPE_UCHAR,      1, %w[uchar]],
      int16:   [TYPE_SHORT,      2, %w[short]],
      uint16:  [TYPE_USHORT,     2, %w[ushort]],
      int32:   [TYPE_INT,        4, %w[int]],
      uint32:  [TYPE_UINT,       4, %w[uint]],
      int64:   [TYPE_LONG_LONG,  8, %w[long_long]],
      uint64:  [TYPE_ULONG_LONG, 8, %w[ulong_long]],
      long:    [TYPE_LONG,       8, []],
      ulong:   [TYPE_ULONG,      8, []],
      float32: [TYPE_FLOAT,      4, %w[float]],
      float64: [TYPE_DOUBLE,     8, %w[double]],
    }.freeze
    private_constant :NUMBERS

    # The source of `get_int32(offset)` and `put_int32(offset, value)`.
    # The address comes first: it is what refuses an offset that is no
    # number.
    def self.__scalar_source(type, code, size)
      <<-RUBY
        def get_#{type}(offset)
          address = @address + offset
          __read_error(offset, #{size}) if offset < 0 || offset + #{size} > @__rlimit
          Fiddle.___read(address, #{code})
        end

        def put_#{type}(offset, value)
          address = @address + offset
          __write_error(offset, #{size}) if offset < 0 || offset + #{size} > @__wlimit
          Fiddle.___write(address, #{code}, value)
          self
        end
      RUBY
    end

    # The accessors without an offset, and those for a whole Array. The
    # Array is checked against the bounds first, so that nothing is written
    # when it does not fit.
    def self.__derived_source(type, size)
      <<-RUBY
        def read_#{type}
          get_#{type}(0)
        end

        def write_#{type}(value)
          put_#{type}(0, value)
        end

        def get_array_of_#{type}(offset, count)
          __check_read(offset, count * #{size}) if count > 0
          ::Array.new(count) { |i| get_#{type}(offset + i * #{size}) }
        end

        def put_array_of_#{type}(offset, ary)
          FFI.__check_type(ary, ::Array)
          __check_write(offset, ary.size * #{size}) unless ary.empty?
          ary.each_with_index { |value, i| put_#{type}(offset + i * #{size}, value) }
          self
        end

        def read_array_of_#{type}(count)
          get_array_of_#{type}(0, count)
        end

        def write_array_of_#{type}(ary)
          put_array_of_#{type}(0, ary)
        end
      RUBY
    end

    ACCESSORS = %w[get_ put_ read_ write_
                   get_array_of_ put_array_of_ read_array_of_ write_array_of_].freeze
    private_constant :ACCESSORS

    NUMBERS.each do |type, (code, size, aliases)|
      class_eval(HIDDEN + __scalar_source(type, code, size) + __derived_source(type, size), __FILE__, __LINE__)
      aliases.each do |name|
        ACCESSORS.each { |prefix| alias_method :"#{prefix}#{name}", :"#{prefix}#{type}" }
      end
    end

    # ---- pointers ----

    def get_pointer(offset)
      address = @address + offset
      __read_error(offset, 8) if offset < 0 || offset + 8 > @__rlimit
      FFI::Pointer.new(Fiddle.___read(address, TYPE_VOIDP))
    end

    def put_pointer(offset, value)
      address = @address + offset
      __write_error(offset, 8) if offset < 0 || offset + 8 > @__wlimit
      Fiddle.___write(address, TYPE_VOIDP, FFI.__pointer_value(value))
      self
    end

    class_eval(__derived_source(:pointer, 8), __FILE__, __LINE__)

    # ---- bytes and strings ----

    def get_bytes(offset, length)
      __check_read(offset, length)
      length == 0 ? "".b : Fiddle.___read_bytes(@address + offset, length)
    end

    def put_bytes(offset, str, index = 0, length = nil)
      FFI.__check_type(str, ::String)
      raise RangeError, "index cannot be less than zero" if index < 0
      length ||= str.bytesize - index
      if index + length > str.bytesize
        raise RangeError, "index+length is greater than size of string"
      end
      __check_write(offset, length)
      # Slice by bytes, not characters: callers (e.g. SDL_LockSurface +
      # blob upload) pass binary data that may not be valid UTF-8.
      str = str.byteslice(index, length) unless length == str.bytesize
      Fiddle.___write_bytes(@address + offset, str) if length > 0
      self
    end

    # The bytes up to the first NUL, or up to `length` / the end of the
    # memory when there is none before.
    def get_string(offset, length = nil)
      length ||= @__rlimit - offset if @__rlimit >= 0
      __check_read(offset, length || 0)
      Fiddle.___read_string(@address + offset, length)
    end

    def put_string(offset, str)
      FFI.__check_type(str, ::String)
      length = str.bytesize
      __check_write(offset, length + 1)
      Fiddle.___write_bytes(@address + offset, str)
      Fiddle.___write(@address + offset + length, TYPE_CHAR, 0)
      self
    end

    def read_bytes(length)
      get_bytes(0, length)
    end

    def write_bytes(str, index = 0, length = nil)
      put_bytes(0, str, index, length)
    end

    def read_string(length = nil)
      length ? get_bytes(0, length) : get_string(0)
    end

    def write_string(str, length = nil)
      put_bytes(0, str, 0, length)
    end

    # `count` C strings from the array of `char *` at `offset`, nil for a
    # NULL; without a count the ones before the first NULL.
    def get_array_of_string(offset, count = nil)
      if count
        __check_read(offset, count * 8) if count > 0
        ::Array.new(count) { |i| __string_at(offset + i * 8) }
      else
        __check_read(offset, 8)
        strings = []
        # ffi_c.so leaves the last pointer of the memory out.
        while offset < @__rlimit - 8 && (str = __string_at(offset))
          strings << str
          offset += 8
        end
        strings
      end
    end

    def read_array_of_string(count = nil)
      get_array_of_string(0, count)
    end

    def __string_at(offset)
      Fiddle.___read_string(Fiddle.___read(@address + offset, TYPE_VOIDP))
    end
    private :__string_at

    # ---- by type ----

    # The generic accessors: `get(:int, 0)` is `get_int(0)`, for a type
    # (a name or an FFI::Type) that has accessors of its own.
    def get(type, offset)
      name = __accessor_name(type)
      case name
      # ffi_c.so has no `get_bool` or `get_long_double`; only this method
      # reads one.
      when 'bool' then get_uint8(offset) != 0
      when 'long_double'
        address = @address + offset
        __check_read(offset, FFI::Type::LONGDOUBLE.size)
        FFI.__big_decimal(Fiddle.___read(address, TYPE_LONG_DOUBLE))
      else __send__(:"get_#{name}", offset)
      end
    end

    def put(type, offset, value)
      name = __accessor_name(type)
      case name
      when 'bool' then put_uint8(offset, value ? 1 : 0)
      when 'long_double'
        address = @address + offset
        __check_write(offset, FFI::Type::LONGDOUBLE.size)
        Fiddle.___write(address, TYPE_LONG_DOUBLE, FFI.__long_double(value))
      else __send__(:"put_#{name}", offset, value)
      end
      nil
    end

    def __accessor_name(type)
      found = type.is_a?(FFI::Type) ? type : FFI.__lookup_type(type)
      found = found.native_type if found.is_a?(FFI::Type::Mapped)
      unless found.is_a?(FFI::Type::Builtin) &&
             (found.name == 'bool' || found.name == 'long_double' || respond_to?(:"get_#{found.name}"))
        raise ArgumentError, "unsupported type '#{type}'"
      end
      found.name
    end
    private :__accessor_name

    # ---- the memory as a whole ----

    # Copy `size` bytes from the memory `src` points to (the gem's
    # `StructLayout::InnerStruct#put` assigns a struct with it).
    def __copy_from__(src, size)
      Fiddle.___write_bytes(@address, Fiddle.___read_bytes(src.address, size)) if size > 0
      self
    end

    # Fill the memory with zeros.
    def clear
      __check_write(0, size = self.size)
      put_bytes(0, "\0".b * size)
    end

    # The memory from element `index` on, by the size of the type the
    # memory was made for.
    def [](index)
      self + index * @type_size
    end
  end

  # =========================================================================
  # FFI::Pointer < AbstractMemory
  # =========================================================================
  class Pointer < AbstractMemory
    # Pointer.new(address) or Pointer.new(type, address); `address` is an
    # Integer or another Pointer, which stays alive as long as this one.
    def initialize(type, address = nil)
      type_size = 1
      if address.nil?
        address = type
      else
        type_size = FFI.__type_size(type)
      end
      if address.is_a?(Integer)
        __at!(address)
      elsif address.is_a?(FFI::Pointer)
        __view!(address, address.address, address.__rlimit, address.__writable?)
      else
        raise TypeError, "wrong argument type, expected Integer or FFI::Pointer"
      end
      @type_size = type_size
    end

    # A copy has memory of its own, with the same bytes.
    def initialize_copy(other)
      limit = other.__rlimit
      if limit == UNBOUNDED || limit < 0
        raise RuntimeError, "cannot duplicate unbounded memory area"
      end
      __allocate!(limit)
      Fiddle.___write_bytes(@address, Fiddle.___read_bytes(other.address, limit)) if limit > 0
      @__parent = @__autorelease = nil
    end

    # Gives this object `size` zeroed bytes of its own.
    #
    # GC-owned backing store rather than a raw ___malloc: the real ffi
    # gem's MemoryPointer is autoreleased by the GC, and callers (every
    # FFI::Struct.new, for one) rely on that and never call #free. An
    # IO::Buffer's bytes are freed when the buffer is swept, count as
    # allocation pressure toward the GC trigger, and have a stable address
    # (`__address`) for the lifetime of the buffer.
    # Via the $__ffi_gc_buffer global — see FFI::Struct#__allocate! for why
    # a method shared by several receiver classes (FFI::Buffer subclasses
    # MemoryPointer) must not load a constant on its hot path.
    def __allocate!(size)
      @__backing = $__ffi_gc_buffer.__alloc(size == 0 ? 1 : size)
      @address   = @__backing.__address
      @__rlimit  = @__wlimit = size
    end
    private :__allocate!

    # Makes this object the memory a Struct allocated for itself.
    def __own!(struct, backing, size)
      __at!(struct.__address, size)
      @type_size = size
      @__backing = backing
      @__parent  = struct
      self
    end

    def to_ptr; self; end

    def +(offset)
      limit = @__rlimit
      # Of unknown size (UNBOUNDED), or NULL: so is what it points into.
      slice(offset, limit < 0 || limit == UNBOUNDED ? nil : limit - offset)
    end

    # `length` bytes from `offset` on, as a Pointer into this memory; nil
    # for as many as there may be.
    def slice(offset, length)
      address = @address + offset
      limit = @__rlimit
      if offset < 0 || (length && length < 0) || (limit >= 0 && offset + (length || 1) > limit)
        __bounds_error(offset, length)
      end
      Pointer.allocate.__view!(self, address, length || UNBOUNDED, @__wlimit >= 0, limit >= 0)
    end

    # Whether the memory is released when the Pointer is collected: only
    # what this library allocated is.
    def autorelease?
      flag = @__autorelease
      flag.nil? ? !@__backing.nil? : flag
    end

    def autorelease=(flag)
      raise FrozenError, "can't modify frozen #{self.class}: #{inspect}" if frozen?
      @__autorelease = flag ? true : false
    end

    # The byte order the accessors have integers in, or with an argument
    # (:big, :little or :network) a Pointer to the same memory with the
    # order asked for: this one when it has it already. ffi_c.so ignores
    # an argument that is no Symbol.
    def order(*args)
      return __swapped? ? OTHER_ORDER : NATIVE_ORDER if args.empty?
      if args.size > 1
        raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 1)"
      end
      order = args[0]
      return self unless order.is_a?(Symbol)
      order = :big if order == :network
      unless order == :big || order == :little
        raise ArgumentError, "unknown byte order"
      end
      return self if order == self.order
      __with_order(!__swapped?)
    end

    # The same memory, kept alive by the new Pointer, in the native byte
    # order or the other one.
    def __with_order(swapped)
      (swapped ? SwappedPointer : Pointer).allocate
        .__view!(self, @address, @__rlimit, @__wlimit >= 0)
    end

    # Release memory this library allocated, now. The memory a C function
    # returned is not this library's to release.
    def free
      raise FrozenError, "can't modify frozen #{self.class}: #{inspect}" if frozen?
      if @__backing
        @__backing.free
        @__backing = nil
        @address = 0
        @__rlimit = @__wlimit = -1
        @__parent.__released! if @__parent.is_a?(FFI::Struct)
      elsif !null?
        warn "calling free on non allocated pointer #{inspect}", uplevel: 1
      end
      self
    end

    # NULL is nil's equal, and otherwise only another Pointer is one's.
    def ==(other)
      return null? if other.nil?
      other.is_a?(FFI::Pointer) && @address == other.address
    end

    def inspect
      limit = @__rlimit < 0 ? @__size || UNBOUNDED : @__rlimit
      size  = " size=#{limit}" unless limit == UNBOUNDED
      "#<#{self.class} address=#{FFI.__address(@address)}#{size}>"
    end
    alias to_s inspect

    def self.size
      8  # pointer size on x86-64
    end
  end

  Pointer::NULL = Pointer.new(0)

  NATIVE_ORDER = [1].pack("S") == [1].pack("v") ? :little : :big
  OTHER_ORDER  = NATIVE_ORDER == :little ? :big : :little
  private_constant :NATIVE_ORDER, :OTHER_ORDER

  # The accessors of a memory object in the byte order that is not the
  # machine's. As in ffi_c.so only the integers are swapped, not the
  # floating-point numbers and the pointers.
  module SwappedAccess
    AbstractMemory.const_get(:NUMBERS).each do |type, (code, size, aliases)|
      next if size == 1 || code == TYPE_FLOAT || code == TYPE_DOUBLE
      class_eval(AbstractMemory.const_get(:HIDDEN) +
                 AbstractMemory.__scalar_source(type, code + TYPE_SWAPPED, size), __FILE__, __LINE__)
      aliases.each do |name|
        alias_method :"get_#{name}", :"get_#{type}"
        alias_method :"put_#{name}", :"put_#{type}"
      end
    end

    def __swapped?
      true
    end

    # Memory reached from this one keeps its byte order.
    def slice(offset, length)
      super.__with_order(true)
    end
  end
  private_constant :SwappedAccess

  # What `Pointer#order` answers for the other byte order. A class of its
  # own costs the native accessors nothing; ffi_c.so keeps a flag in the
  # object, so to a program this is an FFI::Pointer.
  class SwappedPointer < Pointer
    include SwappedAccess

    def class
      FFI::Pointer
    end
  end
  private_constant :SwappedPointer

  # An address as ffi_c.so prints it ("%p" of CRuby's own printf).
  def self.__address(address)
    "0x%016x" % address
  end

  # rb_check_type, for a class C code takes nothing else than.
  def self.__check_type(obj, klass)
    return if obj.is_a?(klass)
    name = obj.nil? || true.equal?(obj) || false.equal?(obj) ? obj.inspect : obj.class
    raise TypeError, "wrong argument type #{name} (expected #{klass})"
  end

  # The FFI::Type that `type`, one or the name of one, stands for; nil for
  # anything else (ffi_c.so's rbffi_Type_Lookup).
  def self.__lookup_type(type)
    case type
    when Type then type
    when Symbol then TypeDefs[type]
    when String then TypeDefs[type.to_sym]
    end
  end

  # What `type` is in a struct passed by value, for `Fiddle.___prepare` and
  # its like: a type code, or `[size, alignment, element types...]`.
  def self.__element_code(type)
    type = type.native_type while type.is_a?(Type::Mapped)
    return type.type_code unless type.is_a?(ArrayType)
    [type.size, type.alignment, *::Array.new(type.length, __element_code(type.elem_type))]
  end

  # `value` for a C `long double`: a BigDecimal keeps the digits a Float has
  # no room for.
  def self.__long_double(value)
    if defined?(::BigDecimal) && value.is_a?(::BigDecimal)
      value.to_s("E")
    elsif value.is_a?(::Numeric)
      value.to_f
    else
      # As `NUM2DBL` refuses them.
      case value
      when nil, true, false
        raise TypeError, "no implicit conversion to float from #{value.inspect}"
      when ::String
        raise TypeError, "no implicit conversion to float from string"
      else
        raise TypeError, "can't convert #{value.class} into Float"
      end
    end
  end

  # The digits of a C `long double` as a number.
  def self.__big_decimal(digits)
    require "bigdecimal" unless defined?(::BigDecimal)
    BigDecimal(digits)
  end

  # The size of what a memory object is made for: a number of bytes, the
  # name of a type, or something that knows its size (a Struct class).
  def self.__type_size(type)
    case type
    when Integer then type
    when Symbol then (Type::NAMES[type] || find_type(type)).size
    else type.size
    end
  end

  # The address `value` stands for where a pointer is stored: ffi_c.so's
  # `get_pointer_value`.
  def self.__pointer_value(value)
    if value.is_a?(Pointer)
      value.address
    elsif value.nil?
      0
    elsif value.is_a?(Integer)
      value
    elsif value.respond_to?(:to_ptr)
      __pointer_value(value.to_ptr)
    else
      raise ArgumentError, "value is not a pointer"
    end
  end

  # =========================================================================
  # FFI::MemoryPointer < Pointer  – auto-allocated heap memory
  # =========================================================================
  class MemoryPointer < Pointer
    # With a block, the memory is released when the block is done.
    # The memory is always zeroed, whatever `clear` says.
    def initialize(type, count = 1, clear = true)
      size = FFI.__type_size(type)
      __allocate!(size * count)
      @type_size = size
      if block_given?
        begin
          yield self
        ensure
          free
        end
      end
    end

    # ffi's MemoryPointer.from_string: a NUL-terminated copy of +s+.
    def self.from_string(s)
      ptr = new(s.bytesize + 1, 1, false)
      ptr.put_string(0, s)
      ptr
    end
  end

  # =========================================================================
  # FFI::Buffer < Pointer  – fixed-size buffer (stack or heap)
  # =========================================================================
  class Buffer < MemoryPointer
    # ffi_c.so's Buffer says which way the data goes; the memory is the
    # same either way.
    class << self
      alias alloc_in new
      alias alloc_out new
      alias alloc_inout new
      alias new_in new
      alias new_out new
      alias new_inout new
    end

    alias length size

    def __with_order(swapped)
      return super unless swapped
      SwappedBuffer.allocate.__view!(self, @address, @__rlimit, @__wlimit >= 0)
    end

    # In ffi_c.so a Buffer is no Pointer: it has Object's `==`.
    def ==(other)
      equal?(other)
    end

    def inspect
      "#<FFI:Buffer:#{FFI.__address(::ObjectSpace.__address(self))} address=#{FFI.__address(@address)} size=#{@__rlimit}>"
    end
    alias to_s inspect
  end

  class SwappedBuffer < Buffer
    include SwappedAccess

    def class
      FFI::Buffer
    end
  end
  private_constant :SwappedBuffer

  # =========================================================================
  # FFI::DynamicLibrary – dlopen wrapper
  # =========================================================================
  class DynamicLibrary
    RTLD_LAZY   = 1
    RTLD_NOW    = 2
    RTLD_GLOBAL = 256
    RTLD_LOCAL  = 0

    attr_reader :name

    def initialize(name, flags)
      @name   = name || "[current process]"
      @handle = Fiddle.___dlopen(name, flags)
      if @handle.nil? || @handle == 0
        # With dlerror()'s text, as ffi_c.so: the gem's
        # `DynamicLibrary.try_load` reads the path of a linker script
        # ("/usr/lib/.../libm.so: invalid ELF header") out of it and opens
        # the library the script names.
        raise LoadError, "Could not open library '#{@name}': #{Fiddle.___dlerror}"
      end
    end

    # dlerror()'s message for the last library that could not be opened.
    def self.last_error
      Fiddle.___dlerror.to_s
    end

    def last_error
      self.class.last_error
    end

    # Returns an FFI::DynamicLibrary::Symbol or nil
    def find_function(name)
      ptr = Fiddle.___dlsym(@handle, name.to_s)
      return nil if ptr.nil? || ptr == 0
      Symbol.new(name.to_s, ptr)
    end

    alias find_symbol   find_function
    alias find_variable find_function

    def self.open(name, flags)
      new(name, flags)
    end

    def to_i
      @handle
    end

    # Symbol returned by find_function / find_symbol
    class Symbol < FFI::Pointer
      attr_reader :name

      def initialize(name, address)
        super(address)
        @name = name
      end

      def to_i
        @address
      end
      alias address to_i
    end
  end

  # =========================================================================
  # FFI::Function < Pointer  – callable function wrapper
  # =========================================================================
  class Function < Pointer
    attr_reader :return_type, :param_types

    # `Function.new(:int, [:int], pointer)` calls the C function at
    # `pointer`; with a block, or something that responds to `call` in place
    # of the pointer, it is a C function that calls that.
    def initialize(return_type, param_types, address_or_proc = nil, options = nil, &block)
      if block
        if options
          raise ArgumentError, "cannot create function with both proc/address and block"
        end
        options = address_or_proc
        address_or_proc = block
      end
      __setup!(FFI::FunctionType.new(return_type, param_types, options), address_or_proc)
    end

    # The Function of the type `type` for an address or a callable; `fixed`
    # says how many of the parameters of a variadic function are its own.
    def self.__for(type, address_or_proc, fixed = nil)
      allocate.__setup!(type, address_or_proc, fixed)
    end

    def __setup!(type, address_or_proc, fixed = nil)
      @__function_type = type
      @__fixed     = fixed
      @return_type = type.return_type
      @param_types = type.param_types
      @__enums     = type.__enums

      # The signature is fixed for the life of the Function, so the type
      # codes and the libffi CIF are computed once here rather than on every
      # call. `___prepare` validates the codes, so an unsupported one still
      # raises — just at definition time instead of first call.
      @type_codes = @param_types.map { |t| FFI.__param_code(t) }
      @ret_code   = @return_type.type_code

      if address_or_proc.is_a?(FFI::Pointer)
        __view!(address_or_proc, address_or_proc.address, address_or_proc.__rlimit,
                address_or_proc.__writable?)
      elsif address_or_proc.respond_to?(:call)
        # A C function pointer that calls the proc (a libffi closure,
        # `FFI.__closure_new`); calling the Function goes through C like any
        # other, as it does with ffi_c.so.
        @callable = address_or_proc
        @__closure = FFI.__closure_new(@return_type, @param_types, @callable)
        __at!(Fiddle.___closure_addr(@__closure), 0)
      else
        raise TypeError,
              "wrong argument type #{address_or_proc.class}, expected pointer or proc"
      end
      addr = @address
      # `___prepare` rejects signatures it cannot serve (too many
      # arguments, a type code that is only meaningful per call). Those
      # stay on the general `___call` path rather than becoming an error
      # at definition time.
      if addr != 0
        begin
          # Fold a `:string` return into the descriptor so the char*-to-
          # String copy happens inside the same builtin as the call.
          @returns_string = @return_type.equal?(FFI::Type::STRING)
          flags = @returns_string ? PREPARE_RETURN_STRING : 0
          # `attach_function ..., blocking: true` -- run the call with the
          # GVL released, so a C function that blocks in
          # the kernel does not freeze every other thread. Costs tens of
          # microseconds per call, so it is the binding's decision, never a
          # default.
          flags |= PREPARE_BLOCKING if type.__blocking
          @prepared = Fiddle.___prepare(addr, @type_codes, @ret_code, flags, fixed)
        rescue ArgumentError, RuntimeError
          # The `___call` fallback hands back the raw pointer, so the
          # string conversion goes back to `convert_result`.
          @prepared = nil
          @returns_string = false
        end
      end
      self
    end

    def initialize_copy(_other)
      raise RuntimeError, "cannot duplicate function instances"
    end

    def call(*args, &blk)
      if blk && args.length == @param_types.length - 1 && (i = __block_param_index)
        args.insert(i, blk)
      end
      if args.length != @param_types.length
        raise ArgumentError,
          "wrong number of arguments (given #{args.length}, expected #{@param_types.length})"
      end

      converted_args = @param_types.zip(args).map { |type, arg|
        convert_arg(type, arg)
      }

      result = if @prepared
        Fiddle.___invoke(@prepared, *converted_args)
      else
        Fiddle.___call(@address, converted_args, @type_codes, @ret_code, @__fixed)
      end
      # A prepared `:string` call has already produced the String (or nil).
      return result if @returns_string
      __convert_result(result)
    end

    # A Function made from a proc frees its closure with the proc; one made
    # from an address has nothing to free. ffi_c.so answers true for both.
    def autorelease?
      @__autorelease != false
    end
    alias autorelease autorelease?

    # The FFI::FunctionType of this Function.
    def type
      @__function_type
    end
    private :type

    # Whether this is a function of exactly that FFI::FunctionType.
    def __type?(type)
      @__function_type.equal?(type)
    end

    def arity
      @param_types.length
    end

    # Convert one argument by position. `convert_arg` is private and keyed by
    # type; an attached stub is generated code living in another module, so it
    # needs a public entry point for the cases it does not inline itself.
    def __convert_arg(i, arg)
      convert_arg(@param_types[i], arg)
    end

    # The Ruby object for the raw result of a call.
    def __convert_result(raw)
      FFI.__from_native(@return_type, raw)
    end

    # The Functions the attached stubs convert arguments and results with:
    # by position, which is what their source names them by. Attached for
    # the life of the process, as their `___prepare` descriptors are.
    ATTACHED = []

    def attach(mod, mname)
      mname = mname.to_sym
      mod.module_eval(stub_source(mname), __FILE__, __LINE__)
      self
    end

    # Release the closure of a Function made from a proc now rather than
    # when it is collected. There is nothing else to free.
    def free
      unless @__closure
        raise RuntimeError, "cannot free function which was not allocated"
      end
      Fiddle.___closure_free(@__closure)
      @__closure = nil
      self
    end

    private

    # Source for the two stubs `attach` installs.
    #
    # `#call` has to be generic: it splats the arguments into an Array, looks
    # the Function up in a Hash, zips the parameter types against the
    # arguments and maps a block over the pairs, then splats a second time
    # into `___invoke`. That is four-plus allocations before any C code runs,
    # and it measured ~7.6x the cost of making the same call positionally.
    #
    # None of that is needed once the Function exists: the arity, the
    # prepared descriptor id and the return type are all fixed from here on,
    # so they are baked into the generated source. Argument conversion keeps
    # its full generality, but the cases that do not need the Function object
    # are inlined, which is what keeps an ordinary numeric or pointer
    # argument free of both the Hash lookup and any allocation.
    #
    # Signatures `___prepare` could not serve keep the old generic stub.
    def stub_source(mname)
      # The stubs are methods of the library's module, so every constant in
      # them starts at the top level.
      ATTACHED << self
      fn = "::FFI::Function::ATTACHED[#{ATTACHED.size - 1}]"
      # A function with one callback parameter may take the callback as a
      # block, in place of that argument (ffi_c.so's Call.c), which the
      # fixed-arity stub cannot express.
      if @prepared && __block_param_index.nil?
        params = (0...@param_types.length).map { |i| "a#{i}" }
        sig  = params.join(", ")
        body = body_source(params, fn)
      else
        sig  = "*args, &blk"
        body = "#{fn}.call(*args, &blk)"
      end

      <<-code
        def self.#{mname}(#{sig})
          #{body}
        end

        def #{mname}(#{sig})
          #{body}
        end
      code
    end

    # The position of the only callback parameter, which a block may stand
    # for; nil when there is none or more than one.
    def __block_param_index
      return @__block_param_index if defined?(@__block_param_index)
      idx = @param_types.each_index.select { |i| @param_types[i].is_a?(FFI::FunctionType) }
      @__block_param_index = idx.size == 1 ? idx[0] : nil
    end

    # The call expression plus whatever the return type needs done to it.
    # Which branch applies is settled at attach time, so the stub carries only
    # the one conversion it actually needs.
    def body_source(params, fn_expr)
      args = params.each_with_index.map { |p, i| arg_source(@param_types[i], p, fn_expr, i) }
      call = "::Fiddle.___invoke(#{@prepared}#{args.empty? ? "" : ", #{args.join(", ")}"})"

      if @return_type.equal?(FFI::Type::VOID)
        "#{call}\n          nil"
      elsif @returns_string
        # The descriptor was prepared to return the String itself.
        call
      elsif @return_type.equal?(FFI::Type::POINTER)
        "::FFI::Pointer.new(#{call})"
      elsif @return_type.is_a?(FFI::Type::Builtin) && !@return_type.equal?(FFI::Type::LONGDOUBLE)
        call
      else
        # An enum, a struct, a callback, a long double, …
        "#{fn_expr}.__convert_result(#{call})"
      end
    end

    # One argument, inlined as far as the type allows.
    #
    # A Mapped type has a user-supplied `to_native` and must always go
    # through `convert_arg`. Everything else is a short chain of predicates
    # that mirrors `convert_arg` exactly, in the same order, falling back to
    # it only for the duck-typed `to_ptr` case.
    def arg_source(type, p, fn_expr, i)
      slow = "#{fn_expr}.__convert_arg(#{i}, #{p})"
      if type.is_a?(FFI::Type::Mapped)
        slow
      elsif type.equal?(FFI::Type::STRING)
        "(#{p}.is_a?(::String) || #{p}.nil? ? #{p} : #{slow})"
      elsif type.equal?(FFI::Type::POINTER)
        # No Numeric shortcut: an Integer is no pointer (`convert_arg`).
        "(#{p}.is_a?(::FFI::Pointer) ? #{p}.address : #{p}.nil? ? 0 : #{slow})"
      elsif type.equal?(FFI::Type::BOOL)
        "(true.equal?(#{p}) || false.equal?(#{p}) ? #{p} : #{slow})"
      elsif FFI.__number_type?(type)
        # Converted, or refused, by the call itself; the library's enums
        # know the numbers of their Symbols.
        @__enums ? "(#{p}.is_a?(::Symbol) ? #{slow} : #{p})" : p
      else
        slow
      end
    end

    def convert_arg(type, arg)
      if type.is_a?(FFI::Type::Mapped)
        return convert_arg(type.native_type, type.to_native(arg, nil))
      end
      if FFI.__number_type?(type)
        return @__enums && arg.is_a?(::Symbol) ? @__enums.__map_symbol(arg) : arg
      end
      # A callback parameter takes a C function pointer: an FFI::Pointer, an
      # FFI::Function, nil, or a callable, which becomes a closure cached on
      # the callable for as long as it lives (ffi_c.so's callback_param).
      if type.is_a?(FFI::FunctionType)
        return arg.nil? ? 0 : FFI.__callback_address(type, arg)
      end
      if type.equal?(FFI::Type::BOOL)
        unless true.equal?(arg) || false.equal?(arg)
          raise TypeError, "wrong argument type  (expected a boolean parameter)"
        end
        arg
      elsif type.equal?(FFI::Type::LONGDOUBLE)
        arg = @__enums.__map_symbol(arg) if @__enums && arg.is_a?(::Symbol)
        FFI.__long_double(arg)
      elsif type.is_a?(FFI::StructByValue)
        struct_arg(type, arg)
      elsif arg.nil?
        # The NULL pointer; a String parameter's code takes no Integer.
        type.equal?(FFI::Type::STRING) ? nil : 0
      elsif type.equal?(FFI::Type::STRING)
        # Pass Ruby String as raw char* pointer
        unless arg.is_a?(String) || arg.respond_to?(:to_str)
          raise TypeError, "no implicit conversion of #{FFI.__type_word(arg)} into String"
        end
        arg.is_a?(String) ? arg : arg.to_str
      elsif arg.is_a?(FFI::Pointer)
        arg.address
      elsif arg.is_a?(FFI::Struct)
        arg.__address
      elsif arg.respond_to?(:to_ptr) && !arg.is_a?(String)
        ptr = arg.to_ptr
        unless ptr.is_a?(FFI::AbstractMemory)
          raise ArgumentError, "to_ptr returned an invalid pointer"
        end
        ptr.address
      elsif type.equal?(FFI::Type::POINTER) && !arg.is_a?(String)
        # ffi_c.so's getPointer: memory, a String, nil or something with
        # `to_ptr`. An Integer taken as an address would be dereferenced
        # by the callee.
        raise ArgumentError, ":pointer argument is not a valid pointer"
      else
        arg
      end
    end

    # The address of the struct `arg` stands for, which is copied from there:
    # what a :pointer parameter takes, as in ffi_c.so, but with the size of
    # the struct behind it.
    def struct_arg(type, arg)
      if arg.is_a?(String)
        if arg.bytesize < type.size
          raise ArgumentError, "String of #{arg.bytesize} bytes too small for #{type.struct_class}"
        end
        return arg
      end
      unless arg.is_a?(FFI::Struct) || arg.is_a?(FFI::AbstractMemory)
        arg = arg.to_ptr if arg.respond_to?(:to_ptr)
        unless arg.is_a?(FFI::AbstractMemory)
          raise ArgumentError, ":pointer argument is not a valid pointer"
        end
      end
      arg.__check_read(0, type.size)
      arg.__address
    end
  end

  # =========================================================================
  # FFI::VariadicInvoker – variadic C function wrapper
  # =========================================================================
  class VariadicInvoker
    attr_reader :return_type

    # The gem's `lib/ffi/variadic.rb` defines `call` (and `attach`) on
    # top of this class: it reads `@fixed` and `@type_map`, pairs the
    # arguments after the fixed ones with the types named before each,
    # and hands the whole list to `invoke`.
    def initialize(function, param_types, return_type, options = {})
      @function    = function
      @return_type = FFI::Type.find(return_type)
      @options     = options || {}
      @type_map    = @options[:type_map]
      @fixed       = param_types.map { |t| FFI::Type.find(t, @type_map) }
                                .reject { |t| t.equal?(FFI::Type::VARARGS) }.freeze
      # One prepared Function per list of argument types seen.
      @invokers    = {}
    end

    # The same table for an invoker that has been frozen: freezing a
    # library module (`FFI::Library#freeze`) makes everything it holds
    # shareable, the invokers and their tables included.
    FROZEN_INVOKERS = {}.compare_by_identity
    private_constant :FROZEN_INVOKERS

    # `param_types` is the full list (fixed and variadic) of FFI::Types.
    def invoke(param_types, param_values, &block)
      invokers = frozen? ? (FROZEN_INVOKERS[self] ||= {}) : @invokers
      invoker = (invokers[param_types] ||= begin
        # C's default argument promotions: what is narrower than an int
        # travels as an int, a float as a double.
        types = param_types.map do |type|
          unless type.is_a?(FFI::Type)
            raise TypeError, "wrong type.  Expected (FFI::Type)"
          end
          case type
          when FFI::Type::INT8, FFI::Type::INT16 then FFI::Type::INT32
          when FFI::Type::UINT8, FFI::Type::UINT16 then FFI::Type::UINT32
          when FFI::Type::FLOAT32 then FFI::Type::FLOAT64
          else type
          end
        end
        # The one type narrower than an int that is not promoted.
        if types.drop(@fixed.size).any? { |t| t.equal?(FFI::Type::BOOL) }
          raise ArgumentError, "Unknown FFI error"
        end
        Function.__for(FFI::FunctionType.new(@return_type, types, @options), @function, @fixed.size)
      end)
      invoker.call(*param_values, &block)
    end

    # Without the gem's Ruby half: the fixed parameters only.
    def call(*args, &block)
      invoke(@fixed, args, &block)
    end
  end

  # =========================================================================
  # FFI::Closure < Pointer – callback stub
  # =========================================================================
  class Closure < Pointer
    def initialize(return_type, param_types, _abi = :default, &block)
      @return_type  = FFI::Type.find(return_type)
      @param_types  = param_types.map { |t| FFI::Type.find(t) }
      @block        = block
      @__closure    = FFI.__closure_new(@return_type, @param_types, block)
      super(Fiddle.___closure_addr(@__closure))
    end

    def free
      Fiddle.___closure_free(@__closure)
      self
    end
  end

  # =========================================================================
  # Callbacks: a Ruby callable as a C function pointer
  #
  # `Fiddle.___closure_new` makes a libffi closure that calls a callable
  # with the raw C arguments (Integers, Floats) and stores what it returns
  # as the C result. The callable here is a lambda converting both ways the
  # way ffi_c.so's Function.c does: a pointer arrives as an FFI::Pointer, a
  # string as a String (nil for NULL), a bool as true / false, a mapped
  # type (a struct by reference, an enum) through its `from_native`; a
  # pointer result is the address of an FFI::Pointer (or anything with
  # `to_ptr`) and NULL for anything else.
  #
  # C can call it from any thread; one that is no Ruby thread has it run by
  # `AsyncDispatcher`, above.
  # =========================================================================

  def self.__closure_new(ret_type, param_types, callable)
    codes = param_types.map { |t| __callback_code(t) }
    rcode = __callback_code(ret_type)
    # The lambda holds on to the dispatcher, and so to its descriptor.
    dispatcher = AsyncDispatcher.current
    dispatch = lambda do |*raw|
      argv = raw.each_with_index.map { |v, i| __from_native(param_types[i], v) }
      __callback_ret(ret_type, callable.call(*argv))
    end
    Fiddle.___closure_new(codes, rcode, dispatch, dispatcher.fd)
  end

  # The Function standing for `callable` as a C function of `type`, made
  # once per callable and type and kept on the callable in the instance
  # variables ffi_c.so uses, so the closure lives as long as it does: the
  # first in one, those of other types in a Hash.
  def self.__callback_for(type, callable)
    first = callable.instance_variable_get(:@__ffi_callback__)
    if first.nil?
      fn = Function.__for(type, callable)
      callable.instance_variable_set(:@__ffi_callback__, fn)
      return fn
    end
    return first if first.__type?(type)
    table = callable.instance_variable_get(:@__ffi_callback_table__)
    unless table
      table = {}.compare_by_identity
      callable.instance_variable_set(:@__ffi_callback_table__, table)
    end
    table[type] ||= Function.__for(type, callable)
  end

  # The C function pointer of `type` that `value`, a Pointer or something
  # that responds to `call`, is passed as.
  def self.__callback_address(type, value)
    return value.address if value.is_a?(Pointer)
    __callback_for(type, value).address
  end

  # The type code a parameter is passed with.
  def self.__param_code(type)
    type = type.native_type if type.is_a?(Type::Mapped)
    type.equal?(Type::STRING) ? TYPE_CONST_STRING : type.type_code
  end

  def self.__callback_code(type)
    type = type.native_type if type.is_a?(Type::Mapped)
    code = type.respond_to?(:type_code) ? type.type_code : nil
    unless code
      raise NotImplementedError,
        "monoruby's FFI cannot pass #{type.inspect} to or from a callback"
    end
    code
  end

  # A raw C value (an Integer, a Float, the digits of a long double or the
  # bytes of a struct, as Fiddle reads it) as the Ruby
  # object ffi_c.so makes of it: for callback arguments and struct fields.
  def self.__from_native(type, raw)
    if type.is_a?(Type::Mapped)
      type.from_native(__from_native(type.native_type, raw), nil)
    elsif type.equal?(Type::STRING)
      raw == 0 ? nil : Fiddle.___read_string(raw)
    elsif type.equal?(Type::POINTER)
      Pointer.new(raw)
    elsif type.equal?(Type::BOOL)
      # The byte out of memory, true / false for an argument.
      raw && raw != 0
    elsif type.is_a?(FunctionType)
      raw == 0 ? nil : Function.__for(type, Pointer.new(raw))
    elsif type.equal?(Type::LONGDOUBLE)
      __big_decimal(raw)
    elsif type.is_a?(StructByValue)
      type.__from_bytes(raw)
    else
      raw
    end
  end

  def self.__number_type?(type)
    type.is_a?(Type::Builtin) && type.__number
  end

  # How CRuby names an object in "no implicit conversion of … into …".
  def self.__type_word(obj)
    true.equal?(obj) || false.equal?(obj) ? obj.to_s : obj.class.to_s
  end

  def self.__callback_ret(type, val)
    if type.equal?(Type::VOID)
      nil
    elsif type.is_a?(Type::Mapped)
      __callback_ret(type.native_type, type.to_native(val, nil))
    elsif type.equal?(Type::BOOL)
      # ffi_c.so's invoke_callback compares with Qtrue.
      true.equal?(val)
    elsif type.is_a?(FunctionType)
      val.is_a?(Pointer) || val.respond_to?(:call) ? __callback_address(type, val) : 0
    elsif type.equal?(Type::POINTER) || type.equal?(Type::STRING)
      if val.is_a?(Pointer)
        val.address
      elsif val.respond_to?(:to_ptr)
        val.to_ptr.address
      elsif type.equal?(Type::STRING) && val.is_a?(String)
        Fiddle.___str_addr(val)
      else
        0
      end
    elsif type.is_a?(StructByValue)
      # The bytes; zeros for what is no struct.
      return unless val.is_a?(Struct) && !val.null?
      val.__check_read(0, type.size)
      Fiddle.___read_bytes(val.__address, type.size)
    elsif type.equal?(Type::LONGDOUBLE)
      val.nil? ? 0 : __long_double(val)
    else
      # nil is 0 for a number, as for a pointer.
      val.nil? ? 0 : val
    end
  end

  # =========================================================================
  # FFI::Struct / FFI::Union – basic struct layout support
  # =========================================================================

  # The type code that reads or writes a value of `code` in the other byte
  # order: its own for what has none (a byte) or keeps it (a float, a
  # pointer).
  def self.__swapped_code(code)
    case code
    when TYPE_SHORT, TYPE_USHORT, TYPE_INT, TYPE_UINT, TYPE_LONG, TYPE_ULONG,
         TYPE_LONG_LONG, TYPE_ULONG_LONG
      code + TYPE_SWAPPED
    else
      code
    end
  end

  # Reading and writing one C value in memory, for the three things that
  # do it: a struct (`Struct#[]`), a field of a layout (`Field#get`) and an
  # inline array (`InlineArray#[]`). `Struct#[]` reads a C scalar itself,
  # in front of this: it runs once per field access of every binding.
  module FieldAccess
    private

    # The value of type `type` at `offset` of `memory` (a Struct or a
    # Pointer), a struct field or an element of an inline array, as ffi_c.so
    # reads it. A nested struct is a view into the memory and keeps it
    # alive, and integers are in its byte order.
    def __field_get(type, memory, offset)
      return type.struct_class.__nested(memory, offset, type.size) if type.is_a?(FFI::Type::Struct)
      # A `:string` field reads as a String (nil for NULL), a pointer as
      # an FFI::Pointer, a bool as true / false, a mapped type through its
      # `from_native`.
      native = type.is_a?(FFI::Type::Mapped) ? type.native_type : type
      code = native.type_code
      code = FFI.__swapped_code(code) if memory.__swapped?
      memory.__check_read(offset, type.size)
      raw = Fiddle.___read(memory.__address + offset, code)
      # A field that holds NULL is a Function too, unlike a NULL result.
      return FFI::Function.__for(type, FFI::Pointer.new(raw)) if type.is_a?(FFI::FunctionType)
      FFI.__from_native(type, raw)
    end

    def __field_put(type, memory, offset, value)
      if type.is_a?(FFI::Type::Struct)
        # Copy the source struct's bytes into the slot. The source must be
        # of the same struct class (or a subclass).
        unless value.is_a?(type.struct_class)
          raise TypeError, "wrong value type (expected #{type.struct_class})"
        end
        __struct_put(memory, offset, value, type.size)
      else
        if type.is_a?(FFI::Type::Mapped)
          value = type.to_native(value, nil)
          type = type.native_type
        end
        if type.equal?(FFI::Type::BOOL)
          value = value ? 1 : 0
        elsif type.equal?(FFI::Type::STRING)
          raise ArgumentError, "Cannot set :string fields"
        elsif type.is_a?(FFI::FunctionType)
          # A callable in a callback field: a closure kept on the callable,
          # as for a callback argument.
          value = value.nil? ? 0 : FFI.__callback_address(type, value)
        elsif type.equal?(FFI::Type::LONGDOUBLE)
          value = FFI.__long_double(value)
        elsif type.type_code == TYPE_VOIDP
          value = FFI.__pointer_value(value)
        end
        code = type.type_code
        code = FFI.__swapped_code(code) if memory.__swapped?
        memory.__check_write(offset, type.size)
        Fiddle.___write(memory.__address + offset, code, value)
      end
    end

    # Copy `size` bytes of the struct `value` to `offset` of `memory`.
    def __struct_put(memory, offset, value, size)
      memory.__check_write(offset, size)
      value.__check_read(0, size)
      Fiddle.___write_bytes(memory.__address + offset, Fiddle.___read_bytes(value.__address, size))
    end
  end

  class StructLayout
    attr_reader :size, :alignment, :fields

    # Base field class – mirrors FFI::StructLayout::Field from ffi_c.so.
    # Constructor: Field.new(name, offset, type)
    class Field
      include FFI::FieldAccess

      attr_reader :name, :offset, :type

      def initialize(name, offset, type)
        unless type.is_a?(FFI::Type)
          raise TypeError, "wrong argument type #{type.class} (expected FFI::Type)"
        end
        @name   = name.is_a?(::String) ? name.to_sym : name
        @offset = offset
        @type   = type
        freeze
      end

      def size
        @type.size
      end

      def alignment
        @type.alignment
      end

      # The field's value in the memory `ptr` points to, and its setter:
      # what `Struct#[]` / `#[]=` do with the struct's own pointer. The
      # gem's Ruby half defines these two for Enum, InnerStruct and Mapped
      # fields, on top of the ones here.
      def get(ptr)
        __field_get(@type, ptr, @offset)
      end

      def put(ptr, value)
        __field_put(@type, ptr, @offset, value)
        self
      end
    end

    # Primitive numeric fields (int8 … float64)
    class Number  < Field; end
    # Pointer-sized fields
    class Pointer < Field; end
    # char* / string fields
    class String  < Field; end

    # Function pointer fields: read as an FFI::Function (at address 0 for
    # NULL), written from nil, an FFI::Function / Pointer or a callable.
    class Function < Field
      def get(ptr)
        __field_get(@type, ptr, @offset)
      end

      def put(ptr, value)
        __field_put(@type, ptr, @offset, value)
        self
      end
    end

    # Inline array fields: read as a view over the struct's memory
    # (FFI::Struct::InlineArray, CharArray for a char array), written only
    # from a String into a char array.
    class Array < Field
      def get(ptr)
        FFI.__array_field_get(self, ptr)
      end

      def put(ptr, value)
        FFI.__array_field_put(@type, ptr, @offset, value)
        self
      end
    end

    # Enum fields – also defined with get/put in struct_layout.rb loaded by gem
    class Enum    < Field; end
    # Nested struct fields – also defined with get/put in struct_layout.rb
    class InnerStruct < Field; end
    # Mapped (DataConverter) fields – also defined in struct_layout.rb
    class Mapped  < Field
      def initialize(name, offset, type, orig_field)
        @orig_field = orig_field
        super(name, offset, type)
      end
    end

    def initialize(fields, size, alignment)
      fields.each_with_index do |field, i|
        raise TypeError, "wrong type for field #{i}." unless field.is_a?(Field)
        # The last field may be an array of no length: a flexible one.
        if field.type.size == 0 && i < fields.size - 1
          raise TypeError, "type of field #{i} has zero size"
        end
      end
      @fields    = fields.dup.freeze
      @size      = (size + alignment - 1) / alignment * alignment
      @alignment = alignment
      raise RuntimeError, "Struct size is zero" if @size == 0
      @by_name   = fields.each_with_object({}) { |f, h| h[f.name] = f }.freeze
      freeze
    end

    def [](name)
      @by_name[name]
    end

    # The names of the fields, in the order of the layout.
    def members
      @fields.map(&:name)
    end
    alias field_names members

    # The fields, in the order of the layout.
    def to_a
      @fields.dup
    end

    # What the gem's builder calls on the layout of a Union.
    def __union!
      @__union = true
      self
    end

    # The type of the struct for `Fiddle.___prepare` and its like, for
    # passing it by value: `[size, alignment, element types...]`.
    def __type_code
      @__type_code ||= begin
        codes = @fields.reject { |f| f.type.size == 0 }.map { |f| FFI.__element_code(f.type) }
        codes = __union_codes(codes) if @__union
        [@size, @alignment, *codes].freeze
      end
    end

    # The fields of a union are all at offset 0, which libffi cannot be
    # told. It is given a row of one type that fills the union instead, one
    # that is passed in the registers the C compiler would choose
    # (ffi_c.so's `__union!`): a floating-point one when all there is are
    # floats, of the same type, or on x86-64 of any, and an integer else.
    def __union_codes(codes)
      leaves = __leaf_codes(codes).uniq
      if leaves.all? { |code| FLOATS[code] } &&
         (leaves.size == 1 || RUBY_PLATFORM.start_with?("x86_64"))
        filler = leaves.size == 1 ? leaves[0] : FLOATS.key(@alignment)
        size = FLOATS[filler]
      else
        filler = INTEGERS[@alignment]
        size = @alignment
      end
      unless filler
        raise RuntimeError, "cannot create libffi union representation for alignment #{@alignment}"
      end
      ::Array.new(@size / size, filler)
    end
    private :__union_codes

    def __leaf_codes(codes)
      codes.flat_map { |code| code.is_a?(::Array) ? __leaf_codes(code.drop(2)) : [code] }
    end
    private :__leaf_codes

    # type code => size
    FLOATS   = { TYPE_FLOAT => 4, TYPE_DOUBLE => 8,
                 TYPE_LONG_DOUBLE => Type::LONGDOUBLE.size }.freeze
    # size => type code
    INTEGERS = { 1 => TYPE_CHAR, 2 => TYPE_SHORT, 4 => TYPE_INT, 8 => TYPE_LONG_LONG }.freeze
    private_constant :FLOATS, :INTEGERS
  end

  # Whether an array of `elem` reads as a CharArray: ffi_c.so's test is the
  # element's native type, INT8 or UINT8.
  def self.__char_array?(elem)
    elem.equal?(Type::INT8) || elem.equal?(Type::UINT8)
  end

  # An inline array field as the view ffi_c.so's `StructLayout::Array#get`
  # makes of it.
  def self.__array_field_get(field, memory)
    if __char_array?(field.type.elem_type)
      StructLayout::CharArray.new(memory, field)
    else
      Struct::InlineArray.new(memory, field)
    end
  end

  # `StructLayout::Array#put`: a String into a char array, with its NUL
  # when there is room for it, and nothing else.
  def self.__array_field_put(type, memory, offset, value)
    unless __char_array?(type.elem_type) && value.is_a?(::String)
      raise NotImplementedError, "cannot set array field"
    end
    count = value.bytesize
    if count > type.length
      raise IndexError, "String is longer (#{count} bytes) than the char array (#{type.length} bytes)"
    end
    value = value.b << 0 if count < type.length
    memory.__check_write(offset, value.bytesize)
    Fiddle.___write_bytes(memory.__address + offset, value)
  end

  # A struct is a layout over some memory: a Pointer it is given, or bytes
  # it allocates for itself. It keeps the address and the size of the
  # memory rather than a Pointer to it, which is made when `#pointer` asks
  # for one.
  class Struct
    include FFI::FieldAccess

    def initialize(pointer = nil, *spec)
      # With more arguments, a layout for this struct (its class makes it).
      @__layout = spec.empty? ? self.class.layout : self.class.layout(*spec)
      if pointer.nil?
        __allocate!
      else
        unless pointer.is_a?(FFI::AbstractMemory)
          raise TypeError,
                "wrong argument type #{pointer.class} (expected FFI::AbstractMemory)"
        end
        __over!(pointer)
      end
    end

    # Fresh zeroed memory for this struct, and its address; called for the
    # first access when `initialize` of a subclass did not call `super`.
    #
    # GC-owned (IO::Buffer) rather than a raw ___malloc: struct instances
    # are created freely (a rect per draw call, say) and almost never
    # explicitly freed — the real ffi gem lets the GC reclaim them.
    #
    # The buffer class is read from a global variable, not a
    # constant: this method runs with every struct subclass as
    # `self`, and monoruby's JIT keys a method's inline caches —
    # constant loads included — on the receiver class, so two
    # struct classes alternating through a constant load here would
    # recompile this method on every call (burning time and
    # accreting JIT code for as long as the program draws). A
    # global-variable read has no such cache to miss.
    def __allocate!
      size = (@__layout || __layout!).size
      @__backing = $__ffi_gc_buffer.__alloc(size)
      @__limit   = size
      @__address   = @__backing.__address
    end

    # Makes this struct a view of the memory of `pointer`, which stays alive
    # as long as the struct, and which `#pointer` answers.
    def __over!(pointer)
      @__address   = pointer.address
      @__limit   = pointer.__writable? ? pointer.__rlimit : -1
      @__pointer = pointer
      @__backing = nil
      @__swapped = pointer.__swapped?
      self
    end

    # The struct of this class at `offset` of `memory` (a Struct or a
    # Pointer): `new` over a slice of it, short of that when nothing but the
    # `initialize` above would run.
    def self.__nested(memory, offset, size)
      if @__plain_new.nil?
        @__plain_new = method(:new).owner.equal?(::Class) &&
                       instance_method(:initialize).owner.equal?(FFI::Struct)
      end
      if @__plain_new && offset + size <= memory.__limit
        allocate.__inside!(memory, offset, size)
      else
        new(memory.__pointer.slice(offset, size))
      end
    end

    def __inside!(memory, offset, size)
      @__layout  = self.class.layout
      @__address   = memory.__address + offset
      @__limit   = size
      @__parent  = memory
      @__swapped = memory.__swapped?
      self
    end

    # What of the memory, from its start, is known to be readable and
    # writable: all an access has to look at when it is within. -1 says to
    # ask `#pointer`, which knows better.
    def __limit
      @__address || __allocate!
      @__limit
    end

    def __address
      @__address || __allocate!
    end

    def __swapped?
      @__swapped ? true : false
    end

    def __check_read(offset, len)
      pointer.__check_read(offset, len) if offset + len > __limit
    end

    def __check_write(offset, len)
      pointer.__check_write(offset, len) if offset + len > __limit
    end

    # The Pointer to the memory of this struct has freed it.
    def __released!
      @__address = 0
      @__limit = -1
    end

    def __layout!
      @__layout = self.class.layout ||
                  raise(RuntimeError, "no Struct layout configured for #{self.class}")
    end
    private :__layout!

    def freeze
      unless frozen?
        # From here on every write goes through `__check_write`.
        pointer
        @__limit = -1
      end
      super
    end

    class << self
      # Define layout via DSL: layout :x, :int32, :y, :int32
      def layout(*spec)
        # No-arg call is the accessor form. The gem's Struct.layout (loaded
        # later) does the same; mirroring it here keeps things sane in case
        # this stub is the active definition (e.g. while the gem's
        # `ffi/struct` hasn't been required yet).
        return @layout if spec.empty?

        fields = []
        offset = 0
        max_align = 1

        spec.each_slice(2) do |name, type_sym|
          type = FFI::Type.find(type_sym)
          align = type.alignment
          offset = (offset + align - 1) & ~(align - 1)  # align up
          fields << StructLayout::Field.new(name, offset, type)
          offset += type.size
          max_align = [max_align, align].max
        end

        total = (offset + max_align - 1) & ~(max_align - 1)
        @layout = StructLayout.new(fields, total, max_align)

        # Generate accessor methods
        fields.each do |field|
          define_method(field.name) { self[field.name] }
          define_method(:"#{field.name}=") { |v| self[field.name] = v }
        end

        @layout
      end

      def size
        @layout ? @layout.size : 0
      end

      def alignment
        @layout ? @layout.alignment : 1
      end

      def members
        @layout ? @layout.field_names : []
      end

      # ffi_c.so backs these with an FFI::Buffer marked for the direction
      # the data goes; the memory is the same either way.
      alias alloc_in new
      alias alloc_out new
      alias alloc_inout new
      alias new_in new
      alias new_out new
      alias new_inout new
    end

    def [](name)
      field = (@__layout || __layout!)[name]
      raise ArgumentError, "No such field '#{name}'" unless field
      type = field.type
      if type.is_a?(FFI::Type::Builtin)
        # The common case, a C scalar, without the detour.
        address = @__address || __allocate!
        offset  = field.offset
        pointer.__check_read(offset, type.size) if offset + type.size > @__limit
        code = type.type_code
        code = FFI.__swapped_code(code) if @__swapped
        FFI.__from_native(type, Fiddle.___read(address + offset, code))
      elsif type.is_a?(FFI::Type::Array)
        FFI.__array_field_get(field, self)
      else
        __field_get(type, self, field.offset)
      end
    end

    def []=(name, value)
      field = (@__layout || __layout!)[name]
      raise ArgumentError, "No such field '#{name}'" unless field
      type = field.type
      address = @__address || __allocate!
      offset  = field.offset
      if offset + type.size > @__limit
        raise FrozenError, "can't modify frozen #{self.class}: #{inspect}" if frozen?
        # A String may leave the end of a char array alone.
        pointer.__check_write(offset, type.size) unless type.is_a?(FFI::Type::Array)
      end
      if type.is_a?(FFI::Type::Builtin) && type.__number
        code = type.type_code
        code = FFI.__swapped_code(code) if @__swapped
        Fiddle.___write(address + offset, code, value)
      elsif type.is_a?(FFI::Type::Array)
        FFI.__array_field_put(type, self, offset, value)
      else
        __field_put(type, self, offset, value)
        # What a pointer in the struct points to lives as long as the struct.
        (@__references ||= {})[name] = value unless type.is_a?(FFI::Type::Struct)
      end
    end

    # The memory of the struct: the Pointer it was made over, or one to
    # the memory it allocated, the same object on every call.
    def pointer
      @__pointer ||= begin
        address = @__address || __allocate!
        if @__backing
          FFI::MemoryPointer.allocate.__own!(self, @__backing, @__layout.size)
        else
          ptr = FFI::Pointer.allocate.__view!(@__parent.__pointer, address, @__layout.size)
          @__swapped ? ptr.__with_order(true) : ptr
        end
      end
    end
    alias __pointer pointer

    def to_ptr
      pointer
    end

    # Whether the struct is at address 0.
    def null?
      __address == 0
    end

    # The layout of this struct: its class's, unless #layout= gave it one.
    def layout
      @__layout || __layout!
    end

    def members
      self.class.members
    end

    def values
      members.map { |m| self[m] }
    end

    def to_h
      members.each_with_object({}) { |m, h| h[m] = self[m] }
    end

    # The byte order of the memory (no argument), or a struct over the same
    # memory in the byte order asked for, as FFI::Pointer#order.
    def order(*args)
      return pointer.order if args.empty?
      other = pointer.order(*args)
      copy = dup
      copy.__send__(:pointer=, other)
      copy
    end

    private

    # A copy has memory of its own, with the same bytes; a struct at NULL
    # stays there.
    def initialize_copy(other)
      @__references = @__references.dup if @__references
      return if other.null?
      size = layout.size
      other.__check_read(0, size)
      bytes = Fiddle.___read_bytes(other.__address, size)
      __allocate!
      @__pointer = nil
      # New memory is in the native order, whatever this was read in.
      @__swapped = false
      Fiddle.___write_bytes(@__address, bytes)
    end

    def layout=(layout)
      raise FrozenError, "can't modify frozen #{self.class}: #{inspect}" if frozen?
      unless layout.is_a?(FFI::StructLayout)
        raise TypeError, "wrong argument type #{layout.class} (expected FFI::StructLayout)"
      end
      @__layout = layout
    end

    def pointer=(pointer)
      raise FrozenError, "can't modify frozen #{self.class}: #{inspect}" if frozen?
      unless pointer.is_a?(FFI::AbstractMemory)
        raise TypeError, "wrong argument type #{pointer.class} (expected Pointer or Buffer)"
      end
      if layout.size > pointer.size
        raise ArgumentError,
              "memory of #{pointer.size} bytes too small for struct #{self.class} " \
              "(expected at least #{layout.size})"
      end
      __over!(pointer)
    end
  end

  class Struct
    # An inline array field of a struct: a view over the struct's memory,
    # read and written an element at a time. ffi_c.so's class of the name.
    class InlineArray
      include FFI::FieldAccess
      include Enumerable

      def initialize(memory, field)
        type = field.type
        unless type.is_a?(FFI::ArrayType)
          raise TypeError, "wrong argument type #{type.class} (expected FFI::ArrayType)"
        end
        # The struct or the Pointer the bytes belong to, kept alive.
        @__memory = memory
        @__offset = field.offset
        @__elem   = type.elem_type
        @__esize  = @__elem.size
        @__length = type.length
        @__bytes  = type.size
      end

      def size
        @__length
      end

      def [](index)
        __field_get(@__elem, @__memory, __element(index))
      end

      def []=(index, value)
        raise FrozenError, "can't modify frozen #{self.class}: #{inspect}" if frozen?
        offset = __element(index)
        if @__elem.is_a?(FFI::Type::Struct)
          unless value.is_a?(FFI::Struct)
            raise TypeError, "argument not an instance of struct"
          end
          __struct_put(@__memory, offset, value, @__esize)
        else
          __field_put(@__elem, @__memory, offset, value)
        end
        value
      end

      def each
        raise LocalJumpError, "no block given" unless block_given?
        i = 0
        while i < @__length
          yield self[i]
          i += 1
        end
        self
      end

      def to_a
        ::Array.new(@__length) { |i| self[i] }
      end

      # The memory of the array, as a Pointer into the struct's.
      def to_ptr
        @__memory.__pointer.slice(@__offset, @__bytes)
      end

      private

      # The offset of element `index`, which ffi_c.so reads with NUM2INT.
      # An array of no length is a flexible one: only the memory ends it.
      def __element(index)
        unless index.is_a?(::Integer)
          unless index.respond_to?(:to_int)
            raise TypeError, "no implicit conversion of #{index.class} into Integer"
          end
          index = index.to_int
        end
        if index < 0 || (index >= @__length && @__length > 0)
          raise IndexError, "index #{index} out of bounds"
        end
        @__offset + index * @__esize
      end
    end
  end

  class StructLayout
    # An inline array of `char` / `uchar`: an InlineArray that also reads
    # as the C string in it.
    class CharArray < FFI::Struct::InlineArray
      def to_s
        @__memory.__check_read(@__offset, @__length)
        Fiddle.___read_string(@__memory.__address + @__offset, @__length)
      end
      alias to_str to_s
    end
  end

  # The gem's `ffi/union.rb` gives a Union its builder, and the layout the
  # builder makes (every field at offset 0, `StructLayout#__union!`) is
  # all there is to one.
  class Union < Struct
  end

  # ffi_c.so's `custom_typedefs`, a module function: the private instance
  # method beside the singleton one the gem's `ffi/types.rb` defines.
  def custom_typedefs
    FFI.__send__(:custom_typedefs)
  end
  private :custom_typedefs

  # =========================================================================
  # FFI::TypeDefs – populated from Type::NAMES
  # =========================================================================
  TypeDefs = FFI::Type::NAMES.dup

  # =========================================================================
  # Module-level helpers used by FFI::Library
  # =========================================================================

  def self.find_type(name, type_map = nil)
    FFI::Type.find(name, type_map)
  end

  def self.type_size(type)
    FFI::Type.find(type).size
  end

  # =========================================================================
  # FFI::NativeType – alias module for Type constants (used by library.rb)
  # =========================================================================
  module NativeType
    VOID       = Type::VOID
    BOOL       = Type::BOOL
    INT8       = Type::INT8
    UINT8      = Type::UINT8
    INT16      = Type::INT16
    UINT16     = Type::UINT16
    INT32      = Type::INT32
    UINT32     = Type::UINT32
    INT64      = Type::INT64
    UINT64     = Type::UINT64
    FLOAT32    = Type::FLOAT32
    FLOAT64    = Type::FLOAT64
    POINTER    = Type::POINTER
    STRING     = Type::STRING
    LONG       = Type::LONG
    ULONG      = Type::ULONG
    LONGDOUBLE = Type::LONGDOUBLE
    VARARGS    = Type::VARARGS
    BUFFER_IN  = Type::BUFFER_IN
    BUFFER_OUT = Type::BUFFER_OUT
    BUFFER_INOUT = Type::BUFFER_INOUT
  end

  # ffi_c.so's `FFI::TYPE_INT8` and friends: the same Type objects. Four
  # of its names (TYPE_VOID, TYPE_BOOL, TYPE_LONG, TYPE_ULONG) are taken
  # here by the type codes above, which this file is written against.
  NativeType.constants.each do |name|
    const_set(:"TYPE_#{name}", NativeType.const_get(name)) unless const_defined?(:"TYPE_#{name}", false)
  end

  # =========================================================================
  # FFI::LastError – the gem's `FFI.errno` / `FFI.errno=` are these two.
  # As in ffi_c.so, `error` is `errno` as the last foreign call of this
  # thread left it, and `error=` sets the C `errno` itself.
  # =========================================================================
  module LastError
    module_function

    def error
      Fiddle.___last_errno
    end

    def error=(error)
      Fiddle.___set_errno(error)
    end
  end

  # =========================================================================
  # FFI::FunctionType – function/callback type descriptor
  # Also aliased as CallbackInfo, FunctionInfo, and Type::Function (matching ffi_c.so behaviour)
  # =========================================================================
  class FunctionType < Type
    attr_reader :return_type, :param_types

    # A callback is passed to C as a function pointer.
    attr_reader :type_code

    # The library's enums, for Symbols given as numbers, and whether the
    # function is called without the GVL.
    attr_reader :__enums, :__blocking

    def initialize(return_type, param_types, options = nil)
      FFI.__check_type(param_types, ::Array)
      @param_types = param_types.map do |t|
        FFI.__lookup_type(t) or raise TypeError, "Invalid parameter type (#{t.inspect})"
      end.freeze
      @return_type = FFI.__lookup_type(return_type) or
        raise TypeError, "Invalid return type (#{return_type.inspect})"
      if options
        @__enums    = options[:enums]
        @__blocking = options[:blocking]
      end
      @type_code = TYPE_VOIDP
      super('callback', 8, 8)
    end
  end

  # Aliases registered by the C extension
  CallbackInfo = FunctionType
  FunctionInfo = FunctionType

  # FFI::Type::Function = FFI::FunctionType  (used by struct_layout_builder.rb)
  class Type
    Function = ::FFI::FunctionType
  end
end
