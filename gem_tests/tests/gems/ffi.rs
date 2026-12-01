extern crate monoruby;
use monoruby::tests::*;

// The ffi gem's Ruby half over monoruby's stand-in for its C extension
// (`gem/ffi_c.rb`, on Fiddle), compared with the gem's real ffi_c.so on
// CRuby. `require "rubygems"` first: the harness spawns the reference
// CRuby with `--disable=gems`, and ffi is an ordinary gem.

// #2327: `FFI::Library::LIBC` is glibc's `libc.so.6`, as the extension's
// `GNU_LIBC` makes it.
#[test]
#[cfg(target_os = "linux")]
fn ffi_libc_name() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubLibcName
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :strlen, [:string], :size_t
        end
        [FFI::Platform::LIBC, FFI::Platform::GNU_LIBC, FFI::Platform::IS_GNU, FfiStubLibcName.strlen("abc")]
        "#,
    );
}

// #2326: what ruby-vips needs from the FFI stand-in at load — a function
// taking a callback type can be attached — and at boot (Active Storage's
// image_processing builds a matrix with `write_array_of_double`): the
// array forms of every fixed-size accessor and their C-name aliases.
#[test]
#[cfg(target_os = "linux")]
fn ffi_callback_param_and_accessor_aliases() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubLibc
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          callback :ffi_stub_cmp, [:pointer, :pointer], :int
          attach_function :qsort, [:pointer, :size_t, :size_t, :ffi_stub_cmp], :void
        end
        m = FFI::MemoryPointer.new(:double, 3)
        m.write_array_of_double([1.5, 2, 3])
        r = [FfiStubLibc.respond_to?(:qsort), m.read_array_of_double(3), m.get_array_of_float64(8, 2)]
        m.write_int(-7)
        r << m.read_int << m.read_uint
        i = FFI::MemoryPointer.new(:int8, 4)
        i.write_array_of_char([-1, 2, 3, 4])
        r << i.read_array_of_uchar(2) << i.get_array_of_int16(0, 2) << i.read_array_of_ushort(1)
        i.put_array_of_short(0, [-2, 5])
        r << i.read_array_of_int8(4)
        r
        "#,
    );
}

// #2326: Ruby callbacks called from C during an ffi call on the calling
// thread — a block or a proc for a callback parameter (the proc caches its
// closure), `FFI::Function.new` with a block, the argument and return
// conversions (:pointer, :string, :bool, :double, :float, small ints), an
// exception and a `break` out of the callback re-raised once the C call
// returns, and an ffi call made from inside a callback. Run with the JIT
// warm-up, so the attached stubs are compiled too.
#[test]
#[cfg(target_os = "linux")]
fn ffi_callbacks() {
    run_test(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubCb
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          callback :ffi_stub_cb_cmp, [:pointer, :pointer], :int
          attach_function :qsort, [:pointer, :size_t, :size_t, :ffi_stub_cb_cmp], :void
        end
        r = []
        buf = FFI::MemoryPointer.new(:int, 5)
        buf.write_array_of_int([5, 3, 9, 1, 7])
        seen = []
        FfiStubCb.qsort(buf, 5, 4) { |a, b| seen << [a.class, b.class]; a.read_int <=> b.read_int }
        r << buf.read_array_of_int(5) << seen.uniq
        pr = proc { |a, b| b.read_int <=> a.read_int }
        FfiStubCb.qsort(buf, 5, 4, pr)
        r << buf.read_array_of_int(5)
        FfiStubCb.qsort(buf, 5, 4, pr)
        r << pr.instance_variables
        begin
          FfiStubCb.qsort(buf, 5, 4) { |a, b| raise ArgumentError, "in callback" }
        rescue => e
          r << [e.class, e.message]
        end
        r << FfiStubCb.qsort(buf, 5, 4) { |a, b| break 42 }
        f = FFI::Function.new(:bool, [:string, :double, :bool]) { |s, d, b| r << [s, d, b]; s.nil? }
        r << f.call("abc", 1.5, true) << f.call(nil, -2.0, false)
        fi = FFI::Function.new(:long, [:int, :long, :uint8]) { |a, b, c| a * 2 + b + c }
        r << fi.call(-3, 1 << 40, 255)
        fd = FFI::Function.new(:float, [:float]) { |x| x / 2 }
        r << fd.call(3.0)
        fp = FFI::Function.new(:pointer, [:pointer]) { |p| p + 4 }
        r << (fp.call(buf).address - buf.address)
        fn = FFI::Function.new(:pointer, [:int]) { |x| x }
        r << fn.call(5).null?
        nested = FFI::Function.new(:int, [:int]) { |x| x < 1 ? 0 : x + fi.call(x, 0, 0) }
        r << nested.call(3)
        r
        "#,
    );
}

// #2326: what ruby-vips reads out of GObject's structs — a :string field,
// a :pointer field (an FFI::Pointer), a callback field (an FFI::Function),
// :bool, an enum and a 64-bit GType — and `MemoryPointer.new(StructClass)`
// sized by the struct, as GObject::GValue.alloc allocates.
#[test]
#[cfg(target_os = "linux")]
fn ffi_struct_field_conversions() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubSt
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          callback :ffi_stub_unary, [:int], :int
          Color = enum(:red, :green, :blue)
          class S < FFI::Struct
            layout :name, :string, :ptr, :pointer, :fn, :ffi_stub_unary, :flag, :bool, :color, Color, :n, :uint64
          end
        end
        str = FFI::MemoryPointer.from_string("hello")
        s = FfiStubSt::S.new
        s[:ptr] = str
        s[:flag] = true
        s[:color] = :blue
        s[:n] = 1 << 40
        s.pointer.put_pointer(0, str)
        f = FFI::Function.new(:int, [:int]) { |x| x * 3 }
        s.pointer.put_pointer(16, f)
        r = [s[:name], s[:ptr].class, s[:ptr].read_string, s[:flag], s[:color], s[:n], s[:fn].class, s[:fn].call(7)]
        s.pointer.put_pointer(0, FFI::Pointer::NULL)
        s[:flag] = false
        r << s[:name] << s[:flag] << FfiStubSt::S.size
        g = FFI::MemoryPointer.new(FfiStubSt::S)
        r << g.size << FFI::Pointer.new(FfiStubSt::S, g).address.equal?(g.address)
        "#,
    );
}

// `Fiddle::Closure` (a subclass's `call`, VOIDP arguments as
// Fiddle::Pointer), `Closure::BlockCaller` with double and pointer
// returns, `Closure.create` and `#free`, on the same closure primitive.
// fiddle is a bundled gem in Ruby 4.0, hence `require "rubygems"`.
#[test]
#[cfg(target_os = "linux")]
fn fiddle_closures() {
    run_test_once(
        r#"
        require "rubygems"
        require "fiddle"
        libc = Fiddle.dlopen("libc.so.6")
        qsort = Fiddle::Function.new(libc["qsort"],
          [Fiddle::TYPE_VOIDP, Fiddle::TYPE_SIZE_T, Fiddle::TYPE_SIZE_T, Fiddle::TYPE_VOIDP], Fiddle::TYPE_VOID)
        class FiddleStubCmp < Fiddle::Closure
          def call(a, b)
            $fiddle_stub_seen ||= [a.class, b.class]
            a[0, 1].ord <=> b[0, 1].ord
          end
        end
        buf = "dbca".b
        cmp = FiddleStubCmp.new(Fiddle::TYPE_INT, [Fiddle::TYPE_VOIDP, Fiddle::TYPE_VOIDP])
        qsort.call(buf, 4, 1, cmp)
        r = [buf, $fiddle_stub_seen, cmp.ctype, cmp.args, cmp.freed?]
        bc = Fiddle::Closure::BlockCaller.new(Fiddle::TYPE_DOUBLE, [Fiddle::TYPE_INT, Fiddle::TYPE_DOUBLE]) { |i, d| i * d }
        r << Fiddle::Function.new(bc, [Fiddle::TYPE_INT, Fiddle::TYPE_DOUBLE], Fiddle::TYPE_DOUBLE).call(3, 1.5)
        bc2 = Fiddle::Closure::BlockCaller.new(Fiddle::TYPE_VOIDP, [Fiddle::TYPE_VOIDP]) { |pt| pt + 1 }
        r << Fiddle::Function.new(bc2, [Fiddle::TYPE_VOIDP], Fiddle::TYPE_VOIDP).call(100).to_i
        r << Fiddle::Closure.create(Fiddle::TYPE_INT, [Fiddle::TYPE_INT]) { |c| c.class }
        cmp.free
        r << cmp.freed?
        "#,
    );
}
