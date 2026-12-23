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

  # C's bool, one byte. A call takes and answers true / false for it;
  # `___read` / `___write` deal in the byte.
  TYPE_BOOL       = 11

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
    ADDRESS_SIZE    = 64
    LONG_SIZE       = 64
    # The extension's Platform.c defines this on glibc (LIBC_SO from
    # <gnu/lib-names.h>), and the gem's platform.rb takes it for LIBC;
    # without it LIBC is "libc.so", a linker script dlopen refuses.
    GNU_LIBC = "libc.so.6" if RUBY_PLATFORM.include?("linux") && !RUBY_PLATFORM.include?("musl")
  end

  # =========================================================================
  # Stubs expected by the gem's Ruby files
  # =========================================================================
  def self._async_cb_dispatcher_atfork_child; end

  # =========================================================================
  # FFI::Type – type descriptor objects
  # =========================================================================
  class Type
    attr_reader :name, :size, :alignment, :native_type

    def initialize(name, size, alignment, native_type = nil)
      @name        = name.freeze
      @size        = size
      @alignment   = alignment
      @native_type = native_type || name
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
        super(name, size, alignment)
        @type_code = type_code
        @__number = type_code != TYPE_VOIDP && type_code != TYPE_VOID && type_code != TYPE_BOOL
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

    # long double – on x86-64 Linux, sizeof(long double) == 16 (80-bit extended, 16-byte aligned)
    # We map it to TYPE_DOUBLE (precision loss) since Ruby Float is a C double.
    LONGDOUBLE = Builtin.new('long_double', 16, 16, TYPE_DOUBLE)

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

    # Type::Struct – wraps an FFI::Struct subclass so it can appear as a field
    # type in another struct's layout. Mirrors the C-extension class.
    class Struct < Type
      attr_reader :struct_class

      def initialize(struct_class)
        @struct_class = struct_class
        super("struct(#{struct_class.name})",
              struct_class.size,
              struct_class.respond_to?(:alignment) ? struct_class.alignment : 8)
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
    # subclass, `Struct.by_value` (StructByValue), and `[type, count]`
    # array literals all work.
    def self.find(type, type_map = nil)
      return type if type.is_a?(FFI::Type)
      if type.is_a?(FFI::StructByValue)
        return FFI::Type::Struct.new(type.struct_class)
      end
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
      NAMES.fetch(type.to_sym) { raise TypeError, "unknown type '#{type}'" }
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

  class Type
    Array = ::FFI::ArrayType
  end

  # =========================================================================
  # FFI::AbstractMemory – base class for memory-backed objects
  # =========================================================================
  class AbstractMemory
    attr_reader :size, :type_size

    def initialize(address, size = 0)
      @address   = address.respond_to?(:to_i) ? address.to_i : 0
      @size      = size
      @type_size = 1
    end

    def address
      @address
    end
    alias to_i address

    def null?
      @address == 0
    end

    # Whether integers are in the byte order that is not the machine's
    # (`Pointer#order`).
    def __swapped?
      false
    end

    # ---- typed readers ----

    def get_int8(offset);    Fiddle.___read(@address + offset, TYPE_CHAR);       end
    def get_uint8(offset);   Fiddle.___read(@address + offset, TYPE_UCHAR);      end
    def get_int16(offset);   Fiddle.___read(@address + offset, TYPE_SHORT);      end
    def get_uint16(offset);  Fiddle.___read(@address + offset, TYPE_USHORT);     end
    def get_int32(offset);   Fiddle.___read(@address + offset, TYPE_INT);        end
    def get_uint32(offset);  Fiddle.___read(@address + offset, TYPE_UINT);       end
    def get_int64(offset);   Fiddle.___read(@address + offset, TYPE_LONG_LONG);  end
    def get_uint64(offset);  Fiddle.___read(@address + offset, TYPE_ULONG_LONG); end
    def get_float32(offset); Fiddle.___read(@address + offset, TYPE_FLOAT);      end
    def get_float64(offset); Fiddle.___read(@address + offset, TYPE_DOUBLE);     end
    def get_long(offset);    Fiddle.___read(@address + offset, TYPE_LONG);       end
    def get_ulong(offset);   Fiddle.___read(@address + offset, TYPE_ULONG);      end

    alias get_int    get_int32
    alias get_uint   get_uint32
    alias get_short  get_int16
    alias get_ushort get_uint16
    alias get_char   get_int8
    alias get_uchar  get_uint8

    def get_pointer(offset)
      addr = Fiddle.___read(@address + offset, TYPE_VOIDP)
      FFI::Pointer.new(addr)
    end

    def get_string(offset, length = nil)
      if length
        Fiddle.___read_bytes(@address + offset, length)
      else
        Fiddle.___read_string(@address + offset)
      end
    end

    def get_bytes(offset, length)
      Fiddle.___read_bytes(@address + offset, length)
    end

    # ---- typed writers ----

    def put_int8(offset, v);    Fiddle.___write(@address + offset, TYPE_CHAR,       v); self; end
    def put_uint8(offset, v);   Fiddle.___write(@address + offset, TYPE_UCHAR,      v); self; end
    def put_int16(offset, v);   Fiddle.___write(@address + offset, TYPE_SHORT,      v); self; end
    def put_uint16(offset, v);  Fiddle.___write(@address + offset, TYPE_USHORT,     v); self; end
    def put_int32(offset, v);   Fiddle.___write(@address + offset, TYPE_INT,        v); self; end
    def put_uint32(offset, v);  Fiddle.___write(@address + offset, TYPE_UINT,       v); self; end
    def put_int64(offset, v);   Fiddle.___write(@address + offset, TYPE_LONG_LONG,  v); self; end
    def put_uint64(offset, v);  Fiddle.___write(@address + offset, TYPE_ULONG_LONG, v); self; end
    def put_float32(offset, v); Fiddle.___write(@address + offset, TYPE_FLOAT,      v); self; end
    def put_float64(offset, v); Fiddle.___write(@address + offset, TYPE_DOUBLE,     v); self; end
    def put_long(offset, v);    Fiddle.___write(@address + offset, TYPE_LONG,       v); self; end
    def put_ulong(offset, v);   Fiddle.___write(@address + offset, TYPE_ULONG,      v); self; end

    alias put_int    put_int32
    alias put_uint   put_uint32
    alias put_short  put_int16
    alias put_ushort put_uint16
    alias put_char   put_int8
    alias put_uchar  put_uint8

    def put_pointer(offset, ptr)
      Fiddle.___write(@address + offset, TYPE_VOIDP, FFI.__pointer_value(ptr))
      self
    end

    def put_bytes(offset, str, start = 0, length = str.bytesize - start)
      # Slice by bytes, not characters: callers (e.g. SDL_LockSurface +
      # blob upload) pass binary data that may not be valid UTF-8.
      Fiddle.___write_bytes(@address + offset, str.byteslice(start, length))
    end

    def put_string(offset, str)
      Fiddle.___write_bytes(@address + offset, str + "\x00")
    end

    # ---- plural reads (arrays) ----

    def get_array_of_int32(offset, count)
      Array.new(count) { |i| get_int32(offset + i * 4) }
    end

    def get_array_of_uint32(offset, count)
      Array.new(count) { |i| get_uint32(offset + i * 4) }
    end

    def get_array_of_int64(offset, count)
      Array.new(count) { |i| get_int64(offset + i * 8) }
    end

    def get_array_of_uint64(offset, count)
      Array.new(count) { |i| get_uint64(offset + i * 8) }
    end

    def get_array_of_float32(offset, count)
      Array.new(count) { |i| get_float32(offset + i * 4) }
    end

    def get_array_of_float64(offset, count)
      Array.new(count) { |i| get_float64(offset + i * 8) }
    end

    def get_array_of_pointer(offset, count)
      Array.new(count) { |i| get_pointer(offset + i * 8) }
    end

    def get_array_of_string(offset, count)
      Array.new(count) { |i| get_string(offset + i * 8) }
    end

    # ---- plural writes ----

    def put_array_of_int32(offset, ary)
      ary.each_with_index { |v, i| put_int32(offset + i * 4, v) }
      self
    end

    def put_array_of_uint32(offset, ary)
      ary.each_with_index { |v, i| put_uint32(offset + i * 4, v) }
      self
    end

    def put_array_of_int64(offset, ary)
      ary.each_with_index { |v, i| put_int64(offset + i * 8, v) }
      self
    end

    def put_array_of_uint64(offset, ary)
      ary.each_with_index { |v, i| put_uint64(offset + i * 8, v) }
      self
    end

    def put_array_of_float64(offset, ary)
      ary.each_with_index { |v, i| put_float64(offset + i * 8, v) }
      self
    end

    def put_array_of_pointer(offset, ary)
      ary.each_with_index { |v, i| put_pointer(offset + i * 8, v) }
      self
    end

    # read_array_of_* (no-offset convenience wrappers)
    def read_array_of_int32(count);   get_array_of_int32(0, count);   end
    def read_array_of_uint32(count);  get_array_of_uint32(0, count);  end
    def read_array_of_int64(count);   get_array_of_int64(0, count);   end
    def read_array_of_uint64(count);  get_array_of_uint64(0, count);  end
    def read_array_of_float32(count); get_array_of_float32(0, count); end
    def read_array_of_float64(count); get_array_of_float64(0, count); end
    def read_array_of_pointer(count); get_array_of_pointer(0, count); end
    def read_array_of_string(count);  get_array_of_string(0, count);  end

    # no-offset read/write shortcuts
    def read_int8;    get_int8(0);    end
    def read_uint8;   get_uint8(0);   end
    def read_int16;   get_int16(0);   end
    def read_uint16;  get_uint16(0);  end
    def read_int32;   get_int32(0);   end
    def read_uint32;  get_uint32(0);  end
    def read_int64;   get_int64(0);   end
    def read_uint64;  get_uint64(0);  end
    def read_float;   get_float32(0); end
    def read_double;  get_float64(0); end
    def read_long;    get_long(0);    end
    def read_ulong;   get_ulong(0);   end
    def read_pointer; get_pointer(0); end
    def read_int;     get_int32(0);   end
    def read_uint;    get_uint32(0);  end
    def read_short;   get_int16(0);   end
    def read_ushort;  get_uint16(0);  end
    def read_char;    get_int8(0);    end
    def read_uchar;   get_uint8(0);   end
    def read_bytes(length); get_bytes(0, length); end
    def read_string(length = nil)
      length ? get_bytes(0, length) : get_string(0)
    end

    def write_int8(v);   put_int8(0, v);   end
    def write_uint8(v);  put_uint8(0, v);  end
    def write_int16(v);  put_int16(0, v);  end
    def write_uint16(v); put_uint16(0, v); end
    def write_int32(v);  put_int32(0, v);  end
    def write_uint32(v); put_uint32(0, v); end
    def write_int64(v);  put_int64(0, v);  end
    def write_uint64(v); put_uint64(0, v); end
    def write_float(v);  put_float32(0, v); end
    def write_double(v); put_float64(0, v); end
    def write_long(v);   put_long(0, v);   end
    def write_ulong(v);  put_ulong(0, v);  end
    def write_pointer(v); put_pointer(0, v); end
    def write_int(v);     put_int32(0, v);  end
    def write_uint(v);    put_uint32(0, v); end
    def write_short(v);   put_int16(0, v);  end
    def write_ushort(v);  put_uint16(0, v); end
    def write_char(v);    put_int8(0, v);   end
    def write_uchar(v);   put_uint8(0, v);  end
    def write_bytes(str, start = 0, length = str.bytesize - start)
      put_bytes(0, str, start, length)
    end
    def write_string(str, length = str.bytesize)
      put_bytes(0, str, 0, length)
    end

    def write_array_of_int32(ary);   put_array_of_int32(0, ary);   end
    def write_array_of_uint32(ary);  put_array_of_uint32(0, ary);  end
    def write_array_of_int64(ary);   put_array_of_int64(0, ary);   end
    def write_array_of_uint64(ary);  put_array_of_uint64(0, ary);  end
    def write_array_of_float64(ary); put_array_of_float64(0, ary); end
    def write_array_of_pointer(ary); put_array_of_pointer(0, ary); end

    # The rest of the ffi gem's accessor set (AbstractMemory.c): the
    # array forms for every fixed-size type, then its C-name aliases
    # (`double` for `float64`, `int` for `int32`, …) of each accessor —
    # ruby-vips writes its matrices with `write_array_of_double`.
    { int8: 1, uint8: 1, int16: 2, uint16: 2, int32: 4, uint32: 4,
      int64: 8, uint64: 8, long: 8, ulong: 8, float32: 4, float64: 8 }.each do |t, size|
      unless method_defined?(:"get_array_of_#{t}")
        define_method(:"get_array_of_#{t}") do |offset, count|
          Array.new(count) { |i| __send__(:"get_#{t}", offset + i * size) }
        end
      end
      unless method_defined?(:"put_array_of_#{t}")
        define_method(:"put_array_of_#{t}") do |offset, ary|
          ary.each_with_index { |v, i| __send__(:"put_#{t}", offset + i * size, v) }
          self
        end
      end
      unless method_defined?(:"read_array_of_#{t}")
        define_method(:"read_array_of_#{t}") { |count| __send__(:"get_array_of_#{t}", 0, count) }
      end
      unless method_defined?(:"write_array_of_#{t}")
        define_method(:"write_array_of_#{t}") { |ary| __send__(:"put_array_of_#{t}", 0, ary) }
      end
    end
    { char: :int8, uchar: :uint8, short: :int16, ushort: :uint16, int: :int32,
      uint: :uint32, long_long: :int64, ulong_long: :uint64, float: :float32,
      double: :float64 }.each do |name, t|
      %w[get_ put_ read_ write_ get_array_of_ put_array_of_ read_array_of_ write_array_of_].each do |pre|
        alias_method(:"#{pre}#{name}", :"#{pre}#{t}") unless method_defined?(:"#{pre}#{name}")
      end
    end

    # The generic accessors: `get(:int, 0)` is `get_int(0)`, for a type
    # (a name or an FFI::Type) that has accessors of its own.
    def get(type, offset)
      name = __accessor_name(type)
      # ffi_c.so has no `get_bool`; only this method reads one.
      return get_uint8(offset) != 0 if name == 'bool'
      __send__(:"get_#{name}", offset)
    end

    def put(type, offset, value)
      name = __accessor_name(type)
      if name == 'bool'
        put_uint8(offset, value ? 1 : 0)
      else
        __send__(:"put_#{name}", offset, value)
      end
      nil
    end

    def __accessor_name(type)
      found = type.is_a?(FFI::Type) ? type : FFI.find_type(type)
      found = found.native_type if found.is_a?(FFI::Type::Mapped)
      unless found.is_a?(FFI::Type::Builtin) &&
             (found.name == 'bool' || respond_to?(:"get_#{found.name}"))
        raise ArgumentError, "unsupported type '#{type.inspect}'"
      end
      found.name
    end
    private :__accessor_name

    # The size of the memory in bytes.
    alias total size

    # Copy `size` bytes from the memory `src` points to (the gem's
    # `StructLayout::InnerStruct#put` assigns a struct with it).
    def __copy_from__(src, size)
      Fiddle.___write_bytes(@address, Fiddle.___read_bytes(src.address, size)) if size > 0
      self
    end

    # Fill the memory with zeros.
    def clear
      put_bytes(0, "\0".b * @size) if @size > 0 && @address != 0
      self
    end

    def [](index)
      if index.is_a?(Range)
        get_bytes(index.begin, index.size)
      else
        get_uint8(index)
      end
    end

    def []=(index, value)
      put_uint8(index, value)
    end

    def +(offset)
      self.class.new(@address + offset, @size)
    end

    def ==(other)
      return false unless other.respond_to?(:address)
      @address == other.address
    end

    def inspect
      "#<#{self.class} address=0x#{@address.to_s(16)} size=#{@size}>"
    end
    alias to_s inspect
  end

  # =========================================================================
  # FFI::Pointer < AbstractMemory
  # =========================================================================
  class Pointer < AbstractMemory

    def initialize(type_or_address = 0, address = nil)
      if address.nil?
        address = type_or_address
        size = 0
      else
        # FFI::Pointer.new(type, address)  – type gives element size
        size = if type_or_address.is_a?(FFI::Type) || type_or_address.is_a?(Class)
                 type_or_address.size
               else
                 0
               end
      end
      if address.is_a?(FFI::Pointer)
        # Keeps the memory alive, as ffi's Pointer keeps its rbParent.
        @__parent = address
        addr = address.address
      else
        addr = address.respond_to?(:to_i) ? address.to_i : 0
      end
      super(addr, size)
    end

    def to_ptr; self; end

    # Makes this Pointer a view of `size` bytes inside the memory `owner`
    # holds, which stays alive as long as the Pointer does.
    def __view!(owner, size)
      @__parent = owner
      @size = size
      self
    end

    def +(offset)
      FFI::Pointer.new(@address + offset)
    end

    def -(other)
      if other.is_a?(FFI::Pointer)
        @address - other.address
      else
        FFI::Pointer.new(@address - other)
      end
    end

    def slice(offset, length)
      FFI::Pointer.new(@address + offset).__view!(self, length)
    end

    def autorelease=(flag); end  # stub – managed externally

    # Whether the memory is released when the Pointer is collected: only
    # what a MemoryPointer allocated is.
    def autorelease?
      false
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
      (swapped ? SwappedPointer : Pointer).new(@address).__view!(self, @size)
    end

    def free
      Fiddle.___free(@address)
      @address = 0
    end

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
    { int16: TYPE_SHORT, uint16: TYPE_USHORT, int32: TYPE_INT, uint32: TYPE_UINT,
      int64: TYPE_LONG_LONG, uint64: TYPE_ULONG_LONG,
      long: TYPE_LONG, ulong: TYPE_ULONG }.each do |t, code|
      class_eval <<-code, __FILE__, __LINE__ + 1
        def get_#{t}(offset);    Fiddle.___read(@address + offset, #{code + TYPE_SWAPPED});     end
        def put_#{t}(offset, v); Fiddle.___write(@address + offset, #{code + TYPE_SWAPPED}, v); self; end
      code
    end
    { short: :int16, ushort: :uint16, int: :int32, uint: :uint32,
      long_long: :int64, ulong_long: :uint64 }.each do |name, t|
      alias_method :"get_#{name}", :"get_#{t}"
      alias_method :"put_#{name}", :"put_#{t}"
    end

    def __swapped?
      true
    end

    # Memory reached from this one keeps its byte order.
    def +(offset)
      super.__with_order(true)
    end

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
    def initialize(type, count = 1, clear = true)
      type_obj = case type
                 when FFI::Type then type
                 when Symbol, String then FFI::Type::NAMES.fetch(type.to_sym, FFI::Type::VOID)
                 when Integer then nil
                 end
      elem_size = if type_obj
                   type_obj.size
                 elsif type.is_a?(Integer)
                   type  # treat integer as byte count per element
                 elsif type.respond_to?(:size)
                   type.size  # an FFI::Struct class, as rbffi_type_size
                 else
                   1
                 end
      total = elem_size * count
      if total > 0
        # GC-owned backing store rather than a raw ___malloc: the real ffi
        # gem's MemoryPointer is autoreleased by the GC, and callers (every
        # FFI::Struct.new, for one) rely on that and never call #free.
        # monoruby runs finalizers only at exit, so raw malloc here would
        # leak one allocation per struct; an IO::Buffer's bytes are freed
        # when the buffer is swept, count as allocation pressure toward
        # the GC trigger, and have a stable address (`__address`) for the
        # lifetime of the buffer.
        # Via the $__ffi_gc_buffer global — see FFI::Struct.new for why a
        # method shared by several receiver classes (FFI::Buffer
        # subclasses this) must not load a constant on its hot path.
        @_backing = $__ffi_gc_buffer.__alloc(total)
        addr = @_backing.__address || 0
        raise NoMemoryError, "FFI::MemoryPointer malloc(#{total}) failed" if addr == 0
      else
        @_backing = nil
        addr = 0
      end
      super(addr)
      @size = total
      @total = total
    end

    def self.new(type, count = 1, clear = true)
      ptr = super
      if block_given?
        begin
          yield ptr
        ensure
          ptr.free
        end
        nil
      else
        ptr
      end
    end

    # ffi's MemoryPointer.from_string: a NUL-terminated copy of +s+.
    def self.from_string(s)
      ptr = new(s.bytesize + 1, 1, false)
      ptr.put_string(0, s)
      ptr
    end

    def free
      if @_backing
        @_backing.free
        @_backing = nil
      end
      @address = 0
    end

    def autorelease=(flag); end  # GC-owned either way, so the flag is moot

    def autorelease?
      true
    end

    def inspect
      "#<#{self.class} address=0x#{@address.to_s(16)} size=#{@size}>"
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
      SwappedBuffer.allocate.__over!(@address).__view!(self, @size)
    end
  end

  class SwappedBuffer < Buffer
    include SwappedAccess

    def class
      FFI::Buffer
    end

    def __over!(address)
      @address = address
      self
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
    attr_accessor :__function_type # FFI.__callback_for

    def initialize(return_type, param_types, address_or_proc = nil, options = {}, &block)
      if block
        options = address_or_proc if address_or_proc.is_a?(Hash)
        address_or_proc = block
      end
      @return_type = FFI::Type.find(return_type)
      @param_types = param_types.map { |t| FFI::Type.find(t) }

      # The signature is fixed for the life of the Function, so the type
      # codes and the libffi CIF are computed once here rather than on every
      # call. `___prepare` validates the codes, so an unsupported one still
      # raises — just at definition time instead of first call.
      @type_codes = @param_types.map(&:type_code)
      @ret_code   = @return_type.type_code

      if address_or_proc.is_a?(Proc) || address_or_proc.is_a?(Method)
        # A C function pointer that calls the proc (a libffi closure,
        # `FFI.__closure_new`); calling the Function goes through C like any
        # other, as it does with ffi_c.so.
        @callable = address_or_proc
        @__closure = FFI.__closure_new(@return_type, @param_types, @callable)
        address_or_proc = Fiddle.___closure_addr(@__closure)
      end
      addr = address_or_proc.respond_to?(:to_i) ? address_or_proc.to_i : 0
      super(addr)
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
          flags |= PREPARE_BLOCKING if options[:blocking]
          @prepared = Fiddle.___prepare(addr, @type_codes, @ret_code, flags)
        rescue ArgumentError, RuntimeError
          # The `___call` fallback hands back the raw pointer, so the
          # string conversion goes back to `convert_result`.
          @prepared = nil
          @returns_string = false
        end
      end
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
        Fiddle.___call(@address, converted_args, @type_codes, @ret_code)
      end
      # A prepared `:string` call has already produced the String (or nil).
      return result if @returns_string
      convert_result(@return_type, result)
    end

    # A Function made from a proc frees its closure with the proc; one made
    # from an address has nothing to free. ffi_c.so answers true for both.
    def autorelease?
      @__autorelease != false
    end
    alias autorelease autorelease?

    def autorelease=(flag)
      @__autorelease = flag ? true : false
    end

    # The FFI::FunctionType of this Function.
    def type
      @__function_type ||= FFI::FunctionType.new(@return_type, @param_types)
    end
    private :type

    def arity
      @param_types.length
    end

    # Convert one argument by position. `convert_arg` is private and keyed by
    # type; an attached stub is generated code living in another module, so it
    # needs a public entry point for the cases it does not inline itself.
    def __convert_arg(i, arg)
      convert_arg(@param_types[i], arg)
    end

    def attach(mod, mname)
      mname = mname.to_sym
      mod.module_eval(stub_source(mname), __FILE__, __LINE__)
      self
    end

    # Release the closure of a Function made from a proc now rather than
    # when it is collected (ffi_c.so's Function#free); a no-op otherwise.
    def free
      Fiddle.___closure_free(@__closure) if @__closure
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
      # A function with one callback parameter may take the callback as a
      # block, in place of that argument (ffi_c.so's Call.c), which the
      # fixed-arity stub cannot express.
      return generic_stub_source(mname) unless @prepared && __block_param_index.nil?

      params = (0...@param_types.length).map { |i| "a#{i}" }
      sig    = params.join(", ")
      lookup = "@ffi_functions[#{mname.inspect}]"
      inst   = "self.class.instance_variable_get(:@ffi_functions)[#{mname.inspect}]"

      <<-code
        def self.#{mname}(#{sig})
          #{body_source(params, lookup)}
        end

        def #{mname}(#{sig})
          #{body_source(params, inst)}
        end
      code
    end

    def generic_stub_source(mname)
      <<-code
        def self.#{mname}(*args, &blk)
          @ffi_functions[#{mname.inspect}].call(*args, &blk)
        end

        def #{mname}(*args, &blk)
          self.class.instance_variable_get(:@ffi_functions)[#{mname.inspect}].call(*args, &blk)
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
      call = "Fiddle.___invoke(#{@prepared}#{args.empty? ? "" : ", #{args.join(", ")}"})"

      if @return_type.equal?(FFI::Type::VOID)
        "#{call}\n          nil"
      elsif @returns_string
        # The descriptor was prepared to return the String itself.
        call
      elsif @return_type.equal?(FFI::Type::POINTER)
        "FFI::Pointer.new(#{call})"
      else
        call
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
        "(#{p}.is_a?(String) ? #{p} : #{p}.nil? ? 0 : #{slow})"
      elsif type.equal?(FFI::Type::POINTER)
        # No Numeric shortcut: an Integer is no pointer (`convert_arg`).
        "(#{p}.is_a?(FFI::Pointer) ? #{p}.address : #{p}.nil? ? 0 : #{slow})"
      elsif type.equal?(FFI::Type::BOOL)
        "(true.equal?(#{p}) || false.equal?(#{p}) ? #{p} : #{slow})"
      elsif FFI.__number_type?(type)
        # Converted, or refused, by the call itself.
        p
      else
        "(#{p}.is_a?(Numeric) ? #{p} : #{p}.nil? ? 0 : " \
          "#{p}.is_a?(FFI::Pointer) ? #{p}.address : #{slow})"
      end
    end

    def convert_arg(type, arg)
      if type.is_a?(FFI::Type::Mapped)
        return convert_arg(type.native_type, type.to_native(arg, nil))
      end
      return arg if FFI.__number_type?(type)
      # A callback parameter takes a C function pointer: an FFI::Pointer, an
      # FFI::Function, nil, or a proc, which becomes a closure cached on the
      # proc for as long as the proc lives (ffi_c.so's callback_param).
      if type.is_a?(FFI::FunctionType) && (arg.is_a?(Proc) || arg.is_a?(Method))
        return FFI.__callback_for(type, arg).address
      end
      if type.equal?(FFI::Type::BOOL)
        unless true.equal?(arg) || false.equal?(arg)
          raise TypeError, "wrong argument type  (expected a boolean parameter)"
        end
        arg
      elsif arg.nil?
        0  # NULL pointer
      elsif type.equal?(FFI::Type::STRING)
        # Pass Ruby String as raw char* pointer
        unless arg.is_a?(String) || arg.respond_to?(:to_str)
          raise TypeError, "no implicit conversion of #{FFI.__type_word(arg)} into String"
        end
        arg.is_a?(String) ? arg : arg.to_str
      elsif arg.is_a?(FFI::Pointer)
        arg.address
      elsif arg.respond_to?(:to_ptr)
        arg.to_ptr.address
      elsif type.equal?(FFI::Type::POINTER) && !arg.is_a?(String)
        # ffi_c.so's getPointer: memory, a String, nil or something with
        # `to_ptr`. An Integer taken as an address would be dereferenced
        # by the callee.
        raise ArgumentError, ":pointer argument is not a valid pointer"
      else
        arg
      end
    end

    def convert_result(type, result)
      if type.equal?(FFI::Type::VOID)
        nil
      elsif type.equal?(FFI::Type::STRING)
        return nil if result.nil? || result == 0
        Fiddle.___read_string(result)
      elsif type.equal?(FFI::Type::POINTER)
        FFI::Pointer.new(result.to_i)
      else
        result
      end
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
        Function.new(@return_type, types, @function, @options)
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
    def initialize(return_type, param_types, abi = :default, &block)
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
  # The callback runs only while this thread is inside a foreign call that
  # holds the GVL (`src/builtins/fiddle.rs`): C that calls back from
  # another thread, or from an `attach_function ..., blocking: true` call,
  # gets 0 and a warning instead.
  # =========================================================================

  def self.__closure_new(ret_type, param_types, callable)
    codes = param_types.map { |t| __callback_code(t) }
    rcode = __callback_code(ret_type)
    dispatch = lambda do |*raw|
      argv = raw.each_with_index.map { |v, i| __from_native(param_types[i], v) }
      __callback_ret(ret_type, callable.call(*argv))
    end
    Fiddle.___closure_new(codes, rcode, dispatch)
  end

  # The Function standing for `callable` as a C function of `type`, made
  # once per proc and type and kept on the proc (as ffi_c.so keeps it in
  # `@__ffi_callback__`), so the closure lives as long as the proc does.
  def self.__callback_for(type, callable)
    cache = callable.instance_variable_get(:@__ffi_callback__)
    return cache if cache.is_a?(Function) && cache.__function_type.equal?(type)
    if cache.is_a?(Hash) && (fn = cache[type])
      return fn
    end
    fn = Function.new(type.return_type, type.param_types, callable)
    fn.__function_type = type
    if cache.nil?
      callable.instance_variable_set(:@__ffi_callback__, fn)
    else
      cache = { cache.__function_type => cache } if cache.is_a?(Function)
      cache[type] = fn
      callable.instance_variable_set(:@__ffi_callback__, cache)
    end
    fn
  end

  def self.__callback_code(type)
    type = type.native_type if type.is_a?(Type::Mapped)
    code = type.respond_to?(:type_code) ? type.type_code : nil
    unless code.is_a?(Integer)
      raise NotImplementedError,
        "monoruby's FFI cannot pass #{type.inspect} to or from a callback"
    end
    code
  end

  # A raw C value (an Integer or a Float, as Fiddle reads it) as the Ruby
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
      Function.new(type.return_type, type.param_types, Pointer.new(raw))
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
    elsif type.equal?(Type::POINTER) || type.equal?(Type::STRING) || type.is_a?(FunctionType)
      if val.is_a?(Pointer)
        val.address
      elsif val.respond_to?(:to_ptr)
        val.to_ptr.address
      elsif type.equal?(Type::STRING) && val.is_a?(String)
        Fiddle.___str_addr(val)
      else
        0
      end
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

    # The value of type `type` at `addr`, a struct field or an element of an
    # inline array, as ffi_c.so reads it. `memory` is what owns the bytes: a
    # nested struct is a view into them and keeps it alive, and integers are
    # in its byte order.
    def __field_get(type, addr, memory)
      if type.is_a?(FFI::Type::Struct)
        # Borrowed, not owned: the parent owns the lifetime.
        sub = type.struct_class.allocate
        sub.address  = addr
        sub.size     = type.size
        sub.owned    = false
        sub._backing = memory
        sub.__swapped = true if memory.__swapped?
        sub
      else
        # A `:string` field reads as a String (nil for NULL), a pointer as
        # an FFI::Pointer, a bool as true / false, a mapped type through its
        # `from_native`.
        native = type.is_a?(FFI::Type::Mapped) ? type.native_type : type
        code = native.type_code
        code = FFI.__swapped_code(code) if memory.__swapped?
        FFI.__from_native(type, Fiddle.___read(addr, code))
      end
    end

    def __field_put(type, addr, value, memory)
      if type.is_a?(FFI::Type::Struct)
        # Copy the source struct's bytes into the slot. The source must be
        # of the same struct class (or a subclass).
        unless value.is_a?(type.struct_class)
          raise TypeError, "wrong value type (expected #{type.struct_class})"
        end
        Fiddle.___write_bytes(addr, Fiddle.___read_bytes(value.address, type.size))
      else
        if type.is_a?(FFI::Type::Mapped)
          value = type.to_native(value, nil)
          type = type.native_type
        end
        if type.equal?(FFI::Type::BOOL)
          value = value ? 1 : 0
        elsif type.equal?(FFI::Type::STRING)
          raise ArgumentError, "Cannot set :string fields"
        elsif type.type_code == TYPE_VOIDP
          # A callable in a callback field: a closure kept on the callable,
          # as for a callback argument.
          if type.is_a?(FFI::FunctionType) && (value.is_a?(Proc) || value.is_a?(Method))
            value = FFI.__callback_for(type, value)
          end
          value = FFI.__pointer_value(value)
        end
        code = type.type_code
        code = FFI.__swapped_code(code) if memory.__swapped?
        Fiddle.___write(addr, code, value)
      end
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
        @name   = name
        @offset = offset
        @type   = type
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
        __field_get(@type, ptr.address + @offset, ptr)
      end

      def put(ptr, value)
        __field_put(@type, ptr.address + @offset, value, ptr)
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
        __field_get(@type, ptr.address + @offset, ptr)
      end

      def put(ptr, value)
        __field_put(@type, ptr.address + @offset, value, ptr)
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
        FFI.__array_field_put(@type, ptr.address + @offset, value)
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
      @fields    = fields
      @size      = size
      @alignment = alignment
      @by_name   = fields.each_with_object({}) { |f, h| h[f.name] = f }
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

    # What the gem's builder calls on the layout of a Union. ffi_c.so
    # rebuilds the libffi type there, for passing the union by value, which
    # this stand-in does not do.
    def __union!
      self
    end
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
  def self.__array_field_put(type, addr, value)
    unless __char_array?(type.elem_type) && value.is_a?(::String)
      raise NotImplementedError, "cannot set array field"
    end
    count = value.bytesize
    if count > type.length
      raise IndexError, "String is longer (#{count} bytes) than the char array (#{type.length} bytes)"
    end
    Fiddle.___write_bytes(addr, count < type.length ? value.b << 0 : value)
  end

  class Struct < AbstractMemory
    include FFI::FieldAccess

    # Writers used by `Struct.new` and `FieldAccess#__field_get` to populate a
    # fresh allocate'd instance in pieces. AbstractMemory already exposes
    # `address` / `size` readers. `_backing` keeps the IO::Buffer that owns
    # an owned struct's memory alive (and lets #free release it early).
    attr_writer :address, :size
    attr_accessor :owned, :_backing
    # The Pointer `#pointer` answers: the one the struct was made over, or
    # one made on first use.
    attr_writer :__pointer
    # Whether the integers are in the other byte order (`#order`).
    attr_writer :__swapped

    def __swapped?
      @__swapped ? true : false
    end

    class << self
      attr_reader :layout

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

      def new(*args)
        obj = allocate
        if args.empty?
          # Fresh backing memory. GC-owned (IO::Buffer) rather than a raw
          # ___malloc: struct instances are created freely (a rect per
          # draw call, say) and almost never explicitly freed — the real
          # ffi gem lets the GC reclaim them, and monoruby runs finalizers
          # only at exit, so raw malloc here leaked one block per struct.
          #
          # The buffer class is read from a global variable, not a
          # constant: this method runs with every struct subclass as
          # `self`, and monoruby's JIT keys a method's inline caches —
          # constant loads included — on the receiver class, so two
          # struct classes alternating through a constant load here would
          # recompile this method on every call (burning time and
          # accreting JIT code for as long as the program draws). A
          # global-variable read has no such cache to miss.
          backing = $__ffi_gc_buffer.__alloc(size)
          addr = backing.__address || 0
          raise NoMemoryError, "FFI::Struct malloc(#{size}) failed" if addr == 0
          obj._backing = backing
          obj.address = addr
          obj.size    = size
          obj.owned   = true
        else
          ptr = args.first
          obj.address = ptr.respond_to?(:to_i) ? ptr.to_i : 0
          obj.size    = size
          obj.owned   = false
          # The struct is a view of that memory: keep it alive, and
          # answer it from #pointer as ffi_c.so does.
          if ptr.is_a?(FFI::Pointer)
            obj.__pointer = ptr
            obj.__swapped = true if ptr.__swapped?
          end
        end
        obj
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
      field = (@__layout || self.class.layout)[name]
      raise ArgumentError, "No such field '#{name}'" unless field
      type = field.type
      if type.is_a?(FFI::Type::Builtin)
        # The common case, a C scalar, without the detour.
        code = type.type_code
        code = FFI.__swapped_code(code) if @__swapped
        FFI.__from_native(type, Fiddle.___read(@address + field.offset, code))
      elsif type.is_a?(FFI::Type::Array)
        FFI.__array_field_get(field, self)
      else
        __field_get(type, @address + field.offset, self)
      end
    end

    def []=(name, value)
      field = (@__layout || self.class.layout)[name]
      raise ArgumentError, "No such field '#{name}'" unless field
      type = field.type
      if type.is_a?(FFI::Type::Builtin) && type.__number
        code = type.type_code
        code = FFI.__swapped_code(code) if @__swapped
        Fiddle.___write(@address + field.offset, code, value)
      elsif type.is_a?(FFI::Type::Array)
        FFI.__array_field_put(type, @address + field.offset, value)
      else
        __field_put(type, @address + field.offset, value, self)
      end
    end

    # The memory of the struct: the Pointer it was made over, or a view of
    # the memory it allocated, the same object on every call.
    def pointer
      @__pointer ||= begin
        ptr = FFI::Pointer.new(@address).__view!(self, @size)
        @__swapped ? ptr.__with_order(true) : ptr
      end
    end

    def to_ptr
      pointer
    end

    # The layout of this struct: its class's, unless #layout= gave it one.
    def layout
      @__layout || self.class.layout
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
      self.class.new(pointer.order(*args))
    end

    def free
      if @owned && @address != 0
        if @_backing
          @_backing.free
          @_backing = nil
        end
        @address = 0
        @__pointer = nil
      end
    end

    private

    # A copy has memory of its own, with the same bytes.
    def initialize_copy(other)
      bytes = Fiddle.___read_bytes(other.address, @size)
      @_backing = $__ffi_gc_buffer.__alloc(@size)
      @address = @_backing.__address
      @owned = true
      @__pointer = nil
      # New memory is in the native order, whatever this was read in.
      @__swapped = false
      Fiddle.___write_bytes(@address, bytes) if @size > 0
    end

    def layout=(layout)
      @size = layout.size
      @__layout = layout
    end

    def pointer=(pointer)
      unless pointer.is_a?(FFI::AbstractMemory) && !pointer.is_a?(FFI::Struct)
        raise TypeError, "wrong argument type #{pointer.class} (expected Pointer or Buffer)"
      end
      @address = pointer.address
      @owned = false
      @_backing = nil
      @__pointer = pointer
      @__swapped = pointer.__swapped?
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
        @__base   = memory.address + field.offset
        @__elem   = type.elem_type
        @__esize  = @__elem.size
        @__length = type.length
        @__bytes  = type.size
      end

      def size
        @__length
      end

      def [](index)
        __field_get(@__elem, __element(index), @__memory)
      end

      def []=(index, value)
        addr = __element(index)
        if @__elem.is_a?(FFI::Type::Struct)
          unless value.is_a?(FFI::Struct)
            raise TypeError, "argument not an instance of struct"
          end
          Fiddle.___write_bytes(addr, Fiddle.___read_bytes(value.address, @__esize))
        else
          __field_put(@__elem, addr, value, @__memory)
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
        ptr = FFI::Pointer.new(@__base).__view!(@__memory, @__bytes)
        @__memory.__swapped? ? ptr.__with_order(true) : ptr
      end

      private

      # The address of element `index`, which ffi_c.so reads with NUM2INT.
      def __element(index)
        unless index.is_a?(::Integer)
          unless index.respond_to?(:to_int)
            raise TypeError, "no implicit conversion of #{index.class} into Integer"
          end
          index = index.to_int
        end
        if index < 0 || index >= @__length
          raise IndexError, "index #{index} out of bounds"
        end
        @__base + index * @__esize
      end
    end
  end

  class StructLayout
    # An inline array of `char` / `uchar`: an InlineArray that also reads
    # as the C string in it.
    class CharArray < FFI::Struct::InlineArray
      def to_s
        bytes = Fiddle.___read_bytes(@__base, @__length)
        nul = bytes.index("\0")
        nul ? bytes[0, nul] : bytes
      end
      alias to_str to_s
    end
  end

  # =========================================================================
  # FFI::StructByValue – pass-a-struct-by-value marker.
  #
  # The C extension uses this to wrap an FFI::Struct subclass when a function
  # signature passes the struct by value. monoruby doesn't yet support
  # passing structs by value to native code, so this is a stub that records
  # the struct class and exposes the same `struct_class`/`size` accessors the
  # gem's `Struct.val` / `Struct.by_value` callers expect.
  # =========================================================================
  class StructByValue
    attr_reader :struct_class

    def initialize(struct_class)
      unless struct_class.is_a?(::Class) && struct_class < FFI::Struct
        raise TypeError, 'wrong type (expected subclass of FFI::Struct)'
      end
      @struct_class = struct_class
    end

    def layout
      @struct_class.layout
    end

    def size
      @struct_class.size
    end

    def alignment
      @struct_class.respond_to?(:alignment) ? @struct_class.alignment : 8
    end
    alias align alignment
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

    def initialize(return_type, param_types, options = {})
      @return_type = return_type
      @param_types = param_types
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

  class NotFoundError < LoadError; end

  # =========================================================================
  # Patch the gem's Struct.find_field_type so it can convert a
  # FFI::StructByValue (returned by `OtherStruct.by_value`) into an inline
  # Type::Struct field. The C extension does this implicitly when building a
  # layout; the gem's pure-Ruby `find_field_type` doesn't, since it expects
  # the C extension to handle that case.
  #
  # Prepended onto Struct's singleton so it survives the gem re-opening
  # `class Struct` later in the load (`require 'ffi/struct'`).
  # =========================================================================
  class Struct
    module FindFieldTypePatch
      def find_field_type(type, mod = enclosing_module)
        if type.is_a?(FFI::StructByValue)
          return FFI::Type::Struct.new(type.struct_class)
        end
        super
      end
    end
    singleton_class.prepend(FindFieldTypePatch)
  end

  # Same idea for `FFI.find_type` (used by `Library#attach_function` to
  # resolve parameter / return types). The gem's pure-Ruby implementation
  # raises `TypeError: unable to resolve type` on a StructByValue, since
  # passing structs by value is C-extension territory. monoruby doesn't
  # support true by-value calls yet, so we conservatively fall back to
  # passing the struct as a pointer — matching what the gem already does
  # for a bare `Class < Struct`.
  module FindTypePatch
    def find_type(name, type_map = nil)
      return FFI::Type::POINTER if name.is_a?(FFI::StructByValue)
      super
    end
  end
  singleton_class.prepend(FindTypePatch)
end
