# monoruby-hidden-ivars: true
# Fiddle - Foreign Function Interface for Ruby
#
# This implementation mirrors CRuby's Fiddle standard library.
# Low-level primitives (___dlopen, ___dlsym, ___call, ___read, ___write,
# ___malloc, ___free, …) are provided by the Rust builtin module in
# src/builtins/fiddle.rs. That primitive set is monoruby's single shared
# native-call API: gem/ffi_c.rb and the FFI-free bridges (for instance
# gem/sqlite3/sqlite3_native.rb) call exactly the same functions, so there
# is one implementation to keep correct and one place that carries the JIT
# inliners for ___read / ___write.
#
# TYPE_* constants are defined at the top level of Fiddle below,
# mirrored from Fiddle::Types via const_set.
# Internal code may also use Fiddle::Types::* directly.

module Fiddle
  # ---------------------------------------------------------------------------
  # Fiddle::Types — authoritative type-code constants.
  #
  # Uses CRuby's Fiddle convention: each canonical type has a small positive
  # integer code, and the unsigned variant is its arithmetic negation. Code
  # written for CRuby (e.g. opengl-bindings2) commonly writes
  # `-Fiddle::TYPE_INT` to mean "unsigned int", which only works under this
  # convention. The Rust backend (src/builtins/fiddle.rs) decodes the same
  # values.
  # ---------------------------------------------------------------------------
  module Types
    VOID       =  0
    VOIDP      =  1
    CHAR       =  2
    SHORT      =  3
    INT        =  4
    LONG       =  5
    LONG_LONG  =  6
    FLOAT      =  7
    DOUBLE     =  8

    # Unsigned variants: the negation of the corresponding signed code.
    UCHAR      = -CHAR
    USHORT     = -SHORT
    UINT       = -INT
    ULONG      = -LONG
    ULONG_LONG = -LONG_LONG

    # Platform aliases — on x86-64 Linux these all resolve to LONG/ULONG
    # (8-byte) so the Rust backend's match arms collapse cleanly.
    INTPTR_T   = LONG
    UINTPTR_T  = ULONG
    PTRDIFF_T  = LONG
    SIZE_T     = ULONG
    SSIZE_T    = LONG

    # The fixed-width types, by the names C gives them.
    INT8_T     = CHAR
    INT16_T    = SHORT
    INT32_T    = INT
    INT64_T    = LONG
    UINT8_T    = -INT8_T
    UINT16_T   = -INT16_T
    UINT32_T   = -INT32_T
    UINT64_T   = -INT64_T

    # The last of a function's argument types: a type and a value for each
    # further argument follow in the call.
    VARIADIC   = 9

    # `const char *`: a String (or nil) both ways.
    CONST_STRING = 10

    # C's bool, one byte: true / false as an argument and a result.
    BOOL       = 11
  end

  # ---------------------------------------------------------------------------
  # Top-level TYPE_* constants (mirrors CRuby's fiddle gem behaviour)
  # ---------------------------------------------------------------------------
  Types.constants.each do |name|
    const_set("TYPE_#{name}", Types.const_get(name))
  end

  # WINDOWS flag (always false on Linux)
  WINDOWS = false

  # The fiddle gem this stands in for, and the platform it is built for.
  VERSION = "1.1.8"
  BUILD_RUBY_PLATFORM = RUBY_PLATFORM

  # The `VALUE`s of ruby.h, which are those of the C extensions built for
  # monoruby (see `Fiddle.dlwrap`).
  Qfalse = 0x00
  Qnil   = 0x04
  Qtrue  = 0x14
  Qundef = 0x24

  # ---------------------------------------------------------------------------
  # ALIGN_* — C type alignments for x86-64 Linux. fiddle/pack.rb relies on
  # them. SIZEOF_* counterparts come from src/builtins/fiddle.rs, those of the
  # types that are another name for one of them from here.
  # ---------------------------------------------------------------------------
  SIZEOF_UCHAR        = SIZEOF_CHAR
  SIZEOF_USHORT       = SIZEOF_SHORT
  SIZEOF_UINT         = SIZEOF_INT
  SIZEOF_ULONG        = SIZEOF_LONG
  SIZEOF_ULONG_LONG   = SIZEOF_LONG_LONG
  SIZEOF_INT8_T       = 1
  SIZEOF_INT16_T      = 2
  SIZEOF_INT32_T      = 4
  SIZEOF_INT64_T      = 8
  SIZEOF_UINT8_T      = 1
  SIZEOF_UINT16_T     = 2
  SIZEOF_UINT32_T     = 4
  SIZEOF_UINT64_T     = 8
  SIZEOF_CONST_STRING = SIZEOF_VOIDP

  ALIGN_VOIDP         = 8
  ALIGN_CHAR          = 1
  ALIGN_SHORT         = 2
  ALIGN_INT           = 4
  ALIGN_LONG          = 8
  ALIGN_LONG_LONG     = 8
  ALIGN_FLOAT         = 4
  ALIGN_DOUBLE        = 8
  ALIGN_BOOL          = 1
  ALIGN_INT8_T        = 1
  ALIGN_INT16_T       = 2
  ALIGN_INT32_T       = 4
  ALIGN_INT64_T       = 8
  ALIGN_INTPTR_T      = 8
  ALIGN_UINTPTR_T     = 8
  ALIGN_PTRDIFF_T     = 8
  ALIGN_SIZE_T        = 8
  ALIGN_SSIZE_T       = 8

  # ---------------------------------------------------------------------------
  # Errors
  # ---------------------------------------------------------------------------
  class Error < StandardError; end
  class DLError < Error; end
  class ClearedReferenceError < Error; end

  # ---------------------------------------------------------------------------
  # Fiddle::Pointer – wraps a raw memory address
  # ---------------------------------------------------------------------------
  class Pointer
    # CRuby's Fiddle::Pointer exposes `size` both for read and write —
    # fiddle/struct.rb's CStructEntity does `undef_method :size=` which
    # requires the writer to exist. We follow the same shape.
    attr_accessor :size

    def initialize(addr, size = 0, freefunc = nil)
      @ptr  = Integer(addr)
      @size = size
      # What the address was taken from is held, as in CRuby: its memory
      # goes with it (a Pointer that has a `freefunc`, say).
      @__owner = addr unless addr.is_a?(Integer)
      self.free = freefunc if freefunc
    end

    class << self
      # Memory to hand to a C function that fills it in
      # (`glGetShaderInfoLog(id, 4096, length, buffer)`), zero-filled.
      #
      # As in CRuby, the block is freed with the pointer only when there is
      # a `freefunc` to do it with. Without one it is the caller's to free:
      # its address may have gone anywhere, into a struct above all
      # (fiddle/struct.rb's `CStructEntity.malloc` makes the struct from the
      # address and drops this pointer) (#3073). The block form frees it on
      # the way out, so it needs the function.
      def malloc(size, freefunc = nil)
        size = size.to_i
        raise ArgumentError, "negative size: #{size}" if size < 0
        if block_given? && freefunc.nil?
          raise ArgumentError, "a free function must be supplied to Fiddle::Pointer.malloc when it is called with a block"
        end

        # `Fiddle.malloc(0)` may answer NULL, and this may not.
        ptr = new(Fiddle.malloc(size.zero? ? 1 : size), size, freefunc)
        return ptr unless block_given?

        begin
          yield ptr
        ensure
          ptr.call_free
        end
      end

      # `Fiddle::Pointer[val]`. A String becomes a pointer to its own
      # bytes — the same address a C function is handed when the String
      # itself is passed for a `void *` argument, so the two see the same
      # memory — and, unlike CRuby, the pointer keeps the String alive
      # for as long as it lives, rather than leaving the caller to guess
      # when the collector may take the bytes out from under the C code.
      def to_ptr(val)
        case val
        when Pointer then val
        when String
          ptr = new(Fiddle.___str_addr(val), val.bytesize)
          ptr.__send__(:_own, val)
          ptr
        when Integer then new(val)
        when ::IO
          raise NotImplementedError,
                "Fiddle::Pointer.to_ptr(IO) (the underlying FILE *) is not supported"
        else
          unless val.respond_to?(:to_ptr)
            raise TypeError, "no implicit conversion of #{val.class} into Fiddle::Pointer"
          end

          converted = val.to_ptr
          unless converted.is_a?(Pointer)
            raise TypeError, "#{val.class}#to_ptr did not return a Fiddle::Pointer"
          end

          converted
        end
      end

      alias_method :[], :to_ptr

      # `len` bytes of the memory at an address.
      def read(address, len)
        Fiddle.___read_bytes(address.to_int, len)
      end

      # Writes the bytes of a String at an address.
      def write(address, str)
        Fiddle.___write_bytes(address.to_int, str)
        str
      end
    end

    # The function that frees the memory, called when the pointer is
    # collected or by `#call_free`; nil if there is none.
    def free
      @__free && Function.new(@__free, [Types::VOIDP], Types::VOID)
    end

    def free=(freefunc)
      # The memory is the new function's to free now, not the old one's.
      Fiddle.___block_disown(@__block) if @__block
      # The function itself is held next to its address (a Fiddle::Closure
      # is collected with its code).
      @__freefunc = freefunc
      address = freefunc ? Integer(freefunc) : 0
      @__free = (address unless address == 0)
      @__block = (Fiddle.___block_new(@ptr, @size, @__free) if @__free && !@__freed)
    end

    # Frees the memory now rather than when the pointer is collected. Does
    # nothing without a function to do it with, or a second time.
    def call_free
      return nil unless @__block && @ptr != 0

      @__freed = true
      if Fiddle.___block_disown(@__block)
        Fiddle.___call(@__free, [@ptr], [Types::VOIDP], Types::VOID)
      end
      nil
    end

    def freed?
      !!@__freed
    end

    # -- address accessors ---------------------------------------------------

    def to_i
      @ptr
    end
    alias address to_i
    alias to_int to_i

    def to_ptr
      self
    end

    def null?
      @ptr == 0
    end

    # -- pointer arithmetic --------------------------------------------------

    # What is left of the block from there on, by its size.
    def +(offset)
      offset = __long(offset)
      Fiddle::Pointer.new(@ptr + offset, @size - offset)
    end

    # A Pointer in every case, as in CRuby: the difference of two is one
    # whose address is the distance.
    def -(offset)
      offset = __long(offset)
      Fiddle::Pointer.new(@ptr - offset, @size + offset)
    end

    # -- comparison ----------------------------------------------------------

    # By the address, and equal to another Pointer only.
    def ==(other)
      other.is_a?(Fiddle::Pointer) && @ptr == other.to_i
    end
    alias eql? ==

    def <=>(other)
      other.is_a?(Fiddle::Pointer) ? @ptr <=> other.to_i : nil
    end

    # -- indirection ---------------------------------------------------------

    # The Pointer stored at the address: `*ptr`.
    def ptr
      raise DLError, "NULL pointer dereference" if @ptr == 0
      Fiddle::Pointer.new(Fiddle.___read(@ptr, Fiddle::Types::UINTPTR_T))
    end
    alias +@ ptr

    # A Pointer to where the address is stored: `&ptr`. What is stored
    # there, by a C function with an out-parameter say, is the address of
    # this Pointer from then on.
    def ref
      unless @__cell
        @__cell = Pointer.malloc(SIZEOF_VOIDP, RUBY_FREE)
        Fiddle.___write(@__cell.to_i, Fiddle::Types::UINTPTR_T, @ptr)
        extend(Referenced)
      end
      ref = Fiddle::Pointer.new(@__cell.to_i)
      ref.__send__(:_own, @__cell)
      ref
    end
    alias -@ ref

    # The object whose `VALUE` the address is (see `Fiddle.dlwrap`).
    def to_value
      Fiddle.dlunwrap(@ptr)
    end

    # -- memory read ---------------------------------------------------------

    # One argument reads the byte at offset as a C `char`, as CRuby's
    # does (`INT2NUM(*((char *)ptr + offset))`): signed, except where
    # `char` is unsigned (aarch64 Linux) (#2392).
    BYTE_TYPE = RUBY_PLATFORM.match?(/\A(aarch64|arm64)-linux/) ? Fiddle::Types::UCHAR : Fiddle::Types::CHAR
    private_constant :BYTE_TYPE

    def [](offset, len = nil)
      raise DLError, "NULL pointer dereference" if @ptr == 0
      if len
        Fiddle.___read_bytes(@ptr + offset, len)
      else
        Fiddle.___read(@ptr + offset, BYTE_TYPE)
      end
    end

    # -- memory write --------------------------------------------------------

    # `ptr[offset] = byte`, or `ptr[offset, len] = src` for `len` bytes of a
    # String or of the memory at an address, as CRuby's.
    def []=(offset, len, src = (one_byte = true; nil))
      raise DLError, "NULL pointer dereference" if @ptr == 0
      if one_byte
        Fiddle.___write(@ptr + offset, Fiddle::Types::UCHAR, len)
      elsif src.is_a?(String)
        # CRuby copies `len` bytes whatever the String's size is, its NUL
        # and what comes after it included: here that is NULs.
        bytes = src.bytesize == len ? src : src.byteslice(0, len).b.ljust(len, "\0")
        Fiddle.___write_bytes(@ptr + offset, bytes)
      else
        Fiddle.___write_bytes(@ptr + offset, Fiddle.___read_bytes(Integer(src), len))
      end
    end

    # -- typed reads ---------------------------------------------------------

    def read_int8;    Fiddle.___read(@ptr, Fiddle::Types::CHAR);       end
    def read_uint8;   Fiddle.___read(@ptr, Fiddle::Types::UCHAR);      end
    def read_int16;   Fiddle.___read(@ptr, Fiddle::Types::SHORT);      end
    def read_uint16;  Fiddle.___read(@ptr, Fiddle::Types::USHORT);     end
    def read_int32;   Fiddle.___read(@ptr, Fiddle::Types::INT);        end
    def read_uint32;  Fiddle.___read(@ptr, Fiddle::Types::UINT);       end
    def read_int64;   Fiddle.___read(@ptr, Fiddle::Types::LONG_LONG);  end
    def read_uint64;  Fiddle.___read(@ptr, Fiddle::Types::ULONG_LONG); end
    def read_float;   Fiddle.___read(@ptr, Fiddle::Types::FLOAT);      end
    def read_double;  Fiddle.___read(@ptr, Fiddle::Types::DOUBLE);     end

    def read_pointer
      Fiddle::Pointer.new(Fiddle.___read(@ptr, Fiddle::Types::VOIDP))
    end

    def read_string(len = nil)
      len ? Fiddle.___read_bytes(@ptr, len) : Fiddle.___read_string(@ptr)
    end

    # -- typed writes --------------------------------------------------------

    def write_int8(v);    Fiddle.___write(@ptr, Fiddle::Types::CHAR,       v); end
    def write_uint8(v);   Fiddle.___write(@ptr, Fiddle::Types::UCHAR,      v); end
    def write_int16(v);   Fiddle.___write(@ptr, Fiddle::Types::SHORT,      v); end
    def write_uint16(v);  Fiddle.___write(@ptr, Fiddle::Types::USHORT,     v); end
    def write_int32(v);   Fiddle.___write(@ptr, Fiddle::Types::INT,        v); end
    def write_uint32(v);  Fiddle.___write(@ptr, Fiddle::Types::UINT,       v); end
    def write_int64(v);   Fiddle.___write(@ptr, Fiddle::Types::LONG_LONG,  v); end
    def write_uint64(v);  Fiddle.___write(@ptr, Fiddle::Types::ULONG_LONG, v); end
    def write_float(v);   Fiddle.___write(@ptr, Fiddle::Types::FLOAT,      v); end
    def write_double(v);  Fiddle.___write(@ptr, Fiddle::Types::DOUBLE,     v); end

    def write_pointer(ptr_val)
      Fiddle.___write(@ptr, Fiddle::Types::VOIDP, ptr_val.to_i)
    end

    def write_string(str, len = str.bytesize)
      Fiddle.___write_bytes(@ptr, str[0, len])
    end

    # -- get_*/put_* API -----------------------------------------------------

    def get_int8(offset = 0);    Fiddle.___read(@ptr + offset, Fiddle::Types::CHAR);       end
    def get_uint8(offset = 0);   Fiddle.___read(@ptr + offset, Fiddle::Types::UCHAR);      end
    def get_int16(offset = 0);   Fiddle.___read(@ptr + offset, Fiddle::Types::SHORT);      end
    def get_uint16(offset = 0);  Fiddle.___read(@ptr + offset, Fiddle::Types::USHORT);     end
    def get_int32(offset = 0);   Fiddle.___read(@ptr + offset, Fiddle::Types::INT);        end
    def get_uint32(offset = 0);  Fiddle.___read(@ptr + offset, Fiddle::Types::UINT);       end
    def get_int64(offset = 0);   Fiddle.___read(@ptr + offset, Fiddle::Types::LONG_LONG);  end
    def get_uint64(offset = 0);  Fiddle.___read(@ptr + offset, Fiddle::Types::ULONG_LONG); end
    def get_float(offset = 0);   Fiddle.___read(@ptr + offset, Fiddle::Types::FLOAT);      end
    def get_double(offset = 0);  Fiddle.___read(@ptr + offset, Fiddle::Types::DOUBLE);     end

    def get_pointer(offset = 0)
      Fiddle::Pointer.new(Fiddle.___read(@ptr + offset, Fiddle::Types::VOIDP))
    end

    def get_bytes(offset, len)
      Fiddle.___read_bytes(@ptr + offset, len)
    end

    def get_string(offset = 0, len = nil)
      len ? Fiddle.___read_bytes(@ptr + offset, len) : Fiddle.___read_string(@ptr + offset)
    end

    def put_int8(offset, v);    Fiddle.___write(@ptr + offset, Fiddle::Types::CHAR,       v); end
    def put_uint8(offset, v);   Fiddle.___write(@ptr + offset, Fiddle::Types::UCHAR,      v); end
    def put_int16(offset, v);   Fiddle.___write(@ptr + offset, Fiddle::Types::SHORT,      v); end
    def put_uint16(offset, v);  Fiddle.___write(@ptr + offset, Fiddle::Types::USHORT,     v); end
    def put_int32(offset, v);   Fiddle.___write(@ptr + offset, Fiddle::Types::INT,        v); end
    def put_uint32(offset, v);  Fiddle.___write(@ptr + offset, Fiddle::Types::UINT,       v); end
    def put_int64(offset, v);   Fiddle.___write(@ptr + offset, Fiddle::Types::LONG_LONG,  v); end
    def put_uint64(offset, v);  Fiddle.___write(@ptr + offset, Fiddle::Types::ULONG_LONG, v); end
    def put_float(offset, v);   Fiddle.___write(@ptr + offset, Fiddle::Types::FLOAT,      v); end
    def put_double(offset, v);  Fiddle.___write(@ptr + offset, Fiddle::Types::DOUBLE,     v); end

    def put_bytes(offset, str, start = 0, len = str.bytesize - start)
      Fiddle.___write_bytes(@ptr + offset, str[start, len])
    end

    def inspect
      Kernel.format("%s ptr=0x%016x size=%d free=0x%016x>", Kernel.instance_method(:to_s).bind_call(self).chop, @ptr, @size, @__free || 0)
    end

    # The C string at the address, up to its NUL (or `len` bytes), as
    # CRuby's `Fiddle::Pointer#to_s`.
    def to_s(len = nil)
      return Fiddle.___read_bytes(@ptr, len) if len
      raise ArgumentError, "NULL pointer given" if @ptr == 0
      Fiddle.___read_string(@ptr)
    end

    # `size` bytes (or `len`) at the address, NULs included.
    def to_str(len = nil)
      Fiddle.___read_bytes(@ptr, len || @size)
    end

    private

    # The object whose memory @ptr points into (the String of `to_ptr`).
    # Held so the address stays valid for as long as the pointer does.
    def _own(owner)
      @__owner = owner
      self
    end

    # An offset as C's `NUM2LONG` takes it.
    def __long(value)
      case value
      when Integer then value
      when Float then value.to_i
      when nil then raise TypeError, "no implicit conversion from nil to integer"
      else
        unless value.respond_to?(:to_int)
          raise TypeError, "no implicit conversion of #{value.class} into Integer"
        end
        value.to_int
      end
    end

    # A Pointer that was asked for a `ref`: the address is what the cell
    # holds, which C may have written to, so every method that uses it reads
    # it first. Such pointers are few, and the others do not pay for it.
    module Referenced
      def __sync
        address = Fiddle.___read(@__cell.to_i, Fiddle::Types::UINTPTR_T)
        return if address == @ptr

        @ptr = address
        # The free function is for the memory at the new address now.
        self.free = @__freefunc if @__block
      end
      private :__sync

      # A `def` each: a body `define_method` puts under several names is not
      # sure of the name its `super` is for (#3094).
      (Pointer.public_instance_methods(false) - [:size, :size=, :freed?]).each do |name|
        class_eval(<<~RUBY, __FILE__, __LINE__ + 1)
          # monoruby-hidden-ivars: true
          def #{name}(*args, &block)
            __sync
            super(*args, &block)
          end
        RUBY
      end
    end
    private_constant :Referenced
  end

  # ---------------------------------------------------------------------------
  # Fiddle::Pinned – holds an object
  #
  # CRuby's keeps the collector from moving it; this one moves nothing.
  # ---------------------------------------------------------------------------
  class Pinned
    def initialize(object)
      @__ref = object
      @__set = true
    end

    def ref
      raise ClearedReferenceError, "`ref` called on a cleared object" if cleared?
      @__ref
    end

    def clear
      @__ref = @__set = nil
      self
    end

    # false counts as nothing, as in CRuby, where its `VALUE` is 0.
    def cleared?
      !@__set || @__ref == false
    end
  end

  # Defined once, after Pointer class — no re-assignment warning.
  Pointer::NULL = Pointer.new(0)
  NULL = Pointer::NULL

  # ---------------------------------------------------------------------------
  # Fiddle::CParser – stub for compatibility
  # ---------------------------------------------------------------------------
  module CParser
    def parse_struct_signature(signature, tymap = nil)
      raise NotImplementedError, "Fiddle::CParser not fully supported"
    end
  end

  # ---------------------------------------------------------------------------
  # Fiddle::Handle – wraps a shared-library handle
  # ---------------------------------------------------------------------------
  class Handle
    RTLD_LAZY     = 1
    RTLD_NOW      = 2
    if RUBY_PLATFORM.include?("darwin")
      RTLD_LOCAL    = 0x4
      RTLD_GLOBAL   = 0x8
      RTLD_NOLOAD   = 0x10
      RTLD_NODELETE = 0x80
    else
      RTLD_LOCAL    = 0
      RTLD_GLOBAL   = 256
      RTLD_NOLOAD   = 4
      RTLD_NODELETE = 4096
    end

    # With a block, the handle is closed when it returns.
    def initialize(library = nil, flags = RTLD_LAZY | RTLD_GLOBAL)
      @library  = library
      # A virtual library (see `Fiddle.register_virtual_library`) has no
      # file behind it, so there is nothing to `dlopen`; the resolver
      # stands in for `dlsym`.
      @resolver = library && Fiddle.virtual_library_resolver(library)
      unless @resolver
        @handle = Fiddle.___dlopen(library, flags)
        if @handle.nil? || @handle == 0
          # dlerror()'s own text, as CRuby's Fiddle raises it.
          raise Fiddle::DLError, (Fiddle.___dlerror || "dlopen failed: #{library.inspect}")
        end
      end
      if block_given?
        begin
          yield self
        ensure
          close
        end
      end
    end

    class << self
      # The address of a symbol of the running program and the libraries
      # it is linked with, looked up in `NEXT`.
      def sym(name)
        NEXT.sym(name)
      end
      alias [] sym

      def sym_defined?(name)
        NEXT.sym_defined?(name)
      end

      private

      # A handle `dlsym` gives a meaning of its own.
      def __predefined(value)
        handle = allocate
        handle.instance_exec { @handle = value }
        handle.freeze
      end
    end

    def sym(name)
      ptr = __resolve(name)
      if ptr.nil? || ptr == 0
        raise Fiddle::DLError, "unknown symbol \"#{name}\""
      end
      ptr
    end
    alias [] sym

    # The address of the symbol, or nil.
    def sym_defined?(name)
      ptr = __resolve(name)
      (ptr.nil? || ptr == 0) ? nil : ptr
    end
    alias sym? sym_defined?

    # Closes the library: the addresses of its symbols are not to be used
    # any more.
    def close
      raise Fiddle::DLError, "dlclose() called too many times" if @__closed
      @__closed = true
      disable_close
      return 0 if @resolver
      ret = Fiddle.___call(DLCLOSE, [@handle], [Types::VOIDP], Types::INT)
      raise Fiddle::DLError, "could not close handle" if ret != 0
      ret
    end

    # Whether the library is closed when the handle is collected.
    def close_enabled?
      !!@__close_enabled
    end

    def enable_close
      @__close_enabled = true
      @__block ||= Fiddle.___block_new(@handle, 0, DLCLOSE) if @handle && !@__closed
      nil
    end

    def disable_close
      @__close_enabled = false
      if @__block
        Fiddle.___block_disown(@__block)
        @__block = nil
      end
      nil
    end

    # The path the library was loaded from; nil where `dlinfo(3)` does not
    # tell (macOS), as in CRuby.
    def file_name
      raise Fiddle::DLError, "closed handle" if @__closed
      return @library.to_s if @resolver
      return nil if DLINFO.nil?
      out = Pointer.malloc(SIZEOF_VOIDP, RUBY_FREE)
      # `NEXT` and `DEFAULT` stand for no library.
      if @handle <= 0 || Fiddle.___call(DLINFO, [@handle, RTLD_DI_LINKMAP, out], [Types::VOIDP, Types::INT, Types::VOIDP], Types::INT) != 0
        raise Fiddle::DLError, "could not get handle file name"
      end
      # `struct link_map { ElfW(Addr) l_addr; char *l_name; ... }`
      (out.ptr + SIZEOF_VOIDP).ptr.to_s
    end

    def to_i
      @handle || 0
    end

    # Holds the handle.
    def to_ptr
      ptr = Pointer.new(to_i)
      ptr.__send__(:_own, self)
      ptr
    end

    private

    def __resolve(name)
      raise Fiddle::DLError, "closed handle" if @__closed
      return @resolver.call(name.to_s) if @resolver
      Fiddle.___dlsym(@handle, name.to_s)
    end

    # Defined once, after the methods — no re-assignment warning.
    NEXT    = __predefined(-1)
    DEFAULT = __predefined(RUBY_PLATFORM.include?("darwin") ? -2 : 0)

    DLCLOSE = DEFAULT["dlclose"]
    DLINFO  = (DEFAULT.sym_defined?("dlinfo") if RUBY_PLATFORM.include?("linux"))
    RTLD_DI_LINKMAP = 2
    private_constant :DLCLOSE, :DLINFO, :RTLD_DI_LINKMAP
  end

  RTLD_LAZY   = Handle::RTLD_LAZY
  RTLD_NOW    = Handle::RTLD_NOW
  RTLD_GLOBAL = Handle::RTLD_GLOBAL

  # ---------------------------------------------------------------------------
  # Fiddle::Function – callable wrapper around a C function pointer
  # ---------------------------------------------------------------------------
  class Function
    DEFAULT_ABI = :default
    # Alias used by fiddle/closure.rb
    DEFAULT = DEFAULT_ABI

    attr_reader :ptr, :return_type, :argument_types
    # The ABI and the name the function was made with.
    attr_reader :abi, :name

    # A `Fiddle.___prepare` flag (kept in sync with src/builtins/fiddle.rs).
    PREPARE_RAISES = 4
    private_constant :PREPARE_RAISES

    def initialize(ptr, args_type, ret_type, abi = DEFAULT_ABI, name: nil, need_gvl: false)
      @ptr            = ptr.respond_to?(:to_i) ? ptr.to_i : Integer(ptr)
      @argument_types = args_type.map { |t| resolve_type(t) }
      @return_type    = resolve_type(ret_type)
      if (variadic = @argument_types.index(Fiddle::Types::VARIADIC))
        if variadic != @argument_types.size - 1
          raise ArgumentError,
            "Fiddle::TYPE_VARIADIC must be the last argument type: #{args_type}"
        end
        @argument_types.pop
      end
      check_type(@return_type)
      @argument_types.each { |t| check_type(t) }
      # The signature is fixed, so build the libffi CIF once instead of on
      # every call. `___prepare` raises for a signature `___invoke` cannot
      # serve (too many arguments, an unsupported type code); those keep
      # using the general `___call` path.
      if @ptr != 0 && !variadic
        begin
          @prepared = Fiddle.___prepare(@ptr, @argument_types, @return_type, need_gvl ? PREPARE_RAISES : 0)
        rescue ArgumentError, RuntimeError
          @prepared = nil
        end
      end
      # Set last: `call` reads the instance variables above on every call,
      # and these would push them out of the object's inline slots.
      @abi            = abi
      @name           = name
      # Every call holds the GVL here (which is what lets a callback run
      # on the calling thread); what the flag adds is that the function may
      # raise.
      @need_gvl       = need_gvl
      @is_variadic    = variadic ? true : false
      # A Fiddle::Closure goes with its code when it is collected, so the
      # function holds it, by the name CRuby gives it (#3073).
      @closure        = ptr
    end

    def call(*args)
      if args.length != @argument_types.length
        return call_variadic(args) if @is_variadic
        raise ArgumentError,
          "wrong number of arguments (given #{args.length}, expected #{@argument_types.length})"
      end
      ret = if @prepared
        Fiddle.___invoke(@prepared, *args)
      elsif @is_variadic
        return call_variadic(args)
      else
        Fiddle.___call(@ptr, args, @argument_types, @return_type)
      end
      # A pointer return is a Fiddle::Pointer, as in CRuby (`.null?`,
      # `.to_s` on what `extern "void* f()"` answers).
      @return_type == Fiddle::Types::VOIDP ? Fiddle::Pointer.new(ret) : ret
    end

    def arity
      @argument_types.length
    end

    # Whether the GVL is needed to call the function.
    def need_gvl?
      @need_gvl
    end

    # The address of the function.
    def to_i
      @ptr
    end

    def to_proc
      this = self
      lambda { |*args| this.call(*args) }
    end

    private

    # The fixed arguments, then a type and a value for each further one.
    def call_variadic(args)
      fixed = @argument_types.length
      if args.length < fixed
        raise ArgumentError, "wrong number of arguments (given #{args.length}, expected #{fixed}+)"
      end
      if (args.length - fixed).odd?
        raise ArgumentError, "variadic arguments must be type and value pairs: #{args}"
      end
      values = args.first(fixed)
      types = @argument_types.dup
      args.drop(fixed).each_slice(2) do |type, value|
        types << check_type(resolve_type(type))
        values << value
      end
      ret = Fiddle.___call(@ptr, values, types, @return_type, fixed)
      @return_type == Fiddle::Types::VOIDP ? Fiddle::Pointer.new(ret) : ret
    end

    # The codes a value can have: all but TYPE_VARIADIC, which has its place.
    VALUE_TYPES = (Types.constants.map { |name| Types.const_get(name) } - [Types::VARIADIC]).uniq.freeze
    private_constant :VALUE_TYPES

    def check_type(type)
      raise RuntimeError, "unknown type #{type}" unless VALUE_TYPES.include?(type)
      type
    end

    # Accept both Integer type codes and symbols/strings like :int, :void, etc.
    def resolve_type(t)
      case t
      when Integer then t
      when Symbol, String then Fiddle::Function.type_from_symbol(t.to_sym)
      else
        raise TypeError, "invalid type: #{t.inspect}"
      end
    end

    # Use Fiddle::Types::* (always available) instead of Fiddle::TYPE_*
    # (which are set later by the gem's fiddle.rb via const_set).
    SYMBOL_TO_TYPE = {
      void:        Fiddle::Types::VOID,
      voidp:       Fiddle::Types::VOIDP,
      pointer:     Fiddle::Types::VOIDP,
      char:        Fiddle::Types::CHAR,
      uchar:       Fiddle::Types::UCHAR,
      short:       Fiddle::Types::SHORT,
      ushort:      Fiddle::Types::USHORT,
      int:         Fiddle::Types::INT,
      int8:        Fiddle::Types::CHAR,
      int16:       Fiddle::Types::SHORT,
      int32:       Fiddle::Types::INT,
      int64:       Fiddle::Types::LONG_LONG,
      uint:        Fiddle::Types::UINT,
      uint8:       Fiddle::Types::UCHAR,
      uint16:      Fiddle::Types::USHORT,
      uint32:      Fiddle::Types::UINT,
      uint64:      Fiddle::Types::ULONG_LONG,
      long:        Fiddle::Types::LONG,
      ulong:       Fiddle::Types::ULONG,
      long_long:   Fiddle::Types::LONG_LONG,
      ulong_long:  Fiddle::Types::ULONG_LONG,
      float:       Fiddle::Types::FLOAT,
      float32:     Fiddle::Types::FLOAT,
      double:      Fiddle::Types::DOUBLE,
      float64:     Fiddle::Types::DOUBLE,
      int8_t:      Fiddle::Types::INT8_T,
      int16_t:     Fiddle::Types::INT16_T,
      int32_t:     Fiddle::Types::INT32_T,
      int64_t:     Fiddle::Types::INT64_T,
      bool:        Fiddle::Types::BOOL,
      const_string: Fiddle::Types::CONST_STRING,
      variadic:    Fiddle::Types::VARIADIC,
      string:      Fiddle::Types::VOIDP,   # char* treated as pointer
      size_t:      Fiddle::Types::SIZE_T,
      ssize_t:     Fiddle::Types::SSIZE_T,
      ptrdiff_t:   Fiddle::Types::PTRDIFF_T,
      intptr_t:    Fiddle::Types::INTPTR_T,
      uintptr_t:   Fiddle::Types::UINTPTR_T,
    }.freeze

    def self.type_from_symbol(sym)
      SYMBOL_TO_TYPE.fetch(sym) do
        raise TypeError, "unknown type symbol: #{sym.inspect}"
      end
    end
  end

  # ---------------------------------------------------------------------------
  # Fiddle::Closure – a C function pointer that calls #call
  #
  # CRuby's closure.c over the `___closure_*` primitives (a libffi closure
  # owned by a native `Fiddle::ClosureHandle`). A subclass defines `call`;
  # fiddle/closure.rb's `BlockCaller` (from the fiddle gem) calls a block.
  # The callback runs Ruby only while this thread is inside a foreign call
  # holding the GVL (see `src/builtins/fiddle.rs`).
  # ---------------------------------------------------------------------------
  class Closure
    # fiddle/closure.rb reads these attributes.
    attr_reader :ctype, :args

    def initialize(ret, args, abi = Function::DEFAULT)
      @ctype = __type_code(ret)
      @args  = args.map { |t| __type_code(t) }
      if @args.include?(Types::VOID)
        raise ArgumentError, "void is not a valid argument type" unless @args == [Types::VOID]
        @args = []
      end
      # A C string crosses as its address; `__dispatch` converts.
      codes = [@ctype, *@args].map { |t| t == Types::CONST_STRING ? Types::VOIDP : t }
      @__handle = Fiddle.___closure_new(codes.drop(1), codes[0], method(:__dispatch))
      @__addr = Fiddle.___closure_addr(@__handle)
    end

    def to_i
      @__addr
    end

    def to_ptr
      Pointer.new(@__addr)
    end

    def free
      Fiddle.___closure_free(@__handle)
      @__freed = true
      nil
    end

    def freed?
      @__freed ? true : false
    end

    # fiddle/closure.rb's half, which `require "fiddle"` loads in CRuby.
    class << self
      # A closure for the duration of the block, freed afterwards.
      def create(*args)
        return new(*args) unless block_given?
        closure = new(*args)
        begin
          yield closure
        ensure
          closure.free
        end
      end
    end

    # A closure whose #call is a block.
    class BlockCaller < Closure
      def initialize(ctype, args, abi = Function::DEFAULT, &block)
        super(ctype, args, abi)
        @block = block
      end

      def call(*args)
        @block.call(*args)
      end
    end

    private

    def __type_code(t)
      case t
      when Integer then t
      when Symbol, String then Function.type_from_symbol(t.to_sym)
      else Integer(t)
      end
    end

    # As closure.c: pointers arrive as Fiddle::Pointer, and a pointer
    # result goes back as an Integer address.
    def __dispatch(*raw)
      argv = raw.each_with_index.map do |v, i|
        case @args[i]
        when Types::VOIDP then Pointer.new(v)
        when Types::CONST_STRING then Fiddle.___read_string(v)
        else v
        end
      end
      ret = call(*argv)
      case @ctype
      when Types::VOIDP then ret.nil? ? 0 : (ret.is_a?(Integer) ? ret : ret.to_i)
      # As in CRuby, the callback has to keep the String alive for C.
      when Types::CONST_STRING then Fiddle.___str_addr(ret)
      else ret
      end
    end
  end

  # ---------------------------------------------------------------------------
  # Module-level convenience methods
  # ---------------------------------------------------------------------------

  def dlopen(library, flags = Handle::RTLD_LAZY | Handle::RTLD_GLOBAL)
    Fiddle::Handle.new(library, flags)
  end
  module_function :dlopen

  # ---------------------------------------------------------------------------
  # Virtual libraries
  # ---------------------------------------------------------------------------
  #
  # monoruby replaces several C-extension gems with pure-Ruby stubs, so
  # the `.so` / `.bundle` those gems would have installed is not on disk
  # here. Code that only uses the gem's Ruby API never notices. Code that
  # reaches past it — `dlopen`ing the extension itself to call a symbol
  # the Ruby API never exposed — gets a `DLError` for a file that, from
  # its point of view, has to exist.
  #
  # A stub can stand in for its native half by claiming the path the
  # extension would have had. *resolver* is handed a symbol name and
  # returns its address, or `nil` for "this library does not export
  # that" — a stub is expected to answer only for symbols the real
  # extension had, so a caller probing with `sym?` still learns the
  # truth. `Handle.new` then serves the path without touching the
  # filesystem.
  #
  @virtual_libraries = {}

  def self.register_virtual_library(path, &resolver)
    (@virtual_libraries ||= {})[File.expand_path(path.to_s)] = resolver
    path
  end

  def self.virtual_library_resolver(path)
    (@virtual_libraries ||= {})[File.expand_path(path.to_s)]
  rescue StandardError
    # `expand_path` on something that is not path-like (a Handle being
    # re-wrapped, say) — not a virtual library.
    nil
  end

  # The allocator entry points CRuby publishes as plain addresses, for
  # code that hands one to `Fiddle::Pointer.malloc` or wraps it in a
  # `Fiddle::Function`. They are what `Fiddle.malloc` / `Fiddle.free`
  # call, so a block from one can be released by the other. Resolved from
  # the running program (`dlopen(NULL)`); if that cannot be done the
  # constants still exist, as 0, rather than breaking `require "fiddle"`.
  RUBY_FREE, RUBY_MALLOC, RUBY_REALLOC =
    begin
      handle = Handle.new(nil)
      %w[free malloc realloc].map { |name| handle.sym?(name) ? handle[name] : 0 }
    rescue StandardError
      [0, 0, 0]
    end

  # `errno` as the last function this thread called through Fiddle left it.
  def self.last_error
    Fiddle.___last_errno
  end

  def self.last_error=(error)
    Fiddle.___set_last_errno(error)
  end

  module_function

  def malloc(size)
    ptr = Fiddle.___malloc(size, true)
    raise Fiddle::DLError, "malloc(#{size}) failed" if ptr == 0
    ptr
  end

  def free(ptr)
    Fiddle.___free(ptr.respond_to?(:to_i) ? ptr.to_i : ptr)
  end

  # The address of the block, which may have moved. Unlike C's, a size of 0
  # does not free it.
  def realloc(ptr, size)
    ptr, size = [ptr, size].map do |n|
      unless n.respond_to?(:to_int)
        raise TypeError, "no implicit conversion of #{n.nil? ? "nil" : n.class} into Integer"
      end
      n.to_int
    end
    raise NoMemoryError, "too large allocation size" if size < 0
    ptr = Fiddle.___call(RUBY_REALLOC, [ptr, size.zero? ? 1 : size], [Types::VOIDP, Types::SIZE_T], Types::UINTPTR_T)
    raise NoMemoryError, "failed to allocate memory" if ptr == 0
    ptr
  end

  # The `VALUE` of an object, as a C extension built for monoruby gets it:
  # the address of one on the heap, a tagged word for the others.
  def dlwrap(object)
    Fiddle.___value_to_word(object)
  end

  # The object of a `VALUE`. It has to be alive: nothing holds an object by
  # its address. (CRuby crashes on a word that is no object's; here that is
  # an ArgumentError.)
  def dlunwrap(value)
    Fiddle.___word_to_value(value)
  end
end
