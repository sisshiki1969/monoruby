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

// #2585: a function with `:varargs`. The gem's Ruby half pairs the
// arguments after the fixed ones with the type named before each and
// hands the whole list to `VariadicInvoker#invoke`; the stand-in prepares
// one call per list of types, with C's default argument promotions (a
// char or a short travels as an int, a float as a double). Freezing the
// module (ffi 1.16+: `FFI::Library#freeze` makes what it holds shareable)
// must leave the invoker callable.
#[test]
#[cfg(target_os = "linux")]
fn ffi_variadic_functions() {
    run_test(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubVar
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :snprintf, [:pointer, :size_t, :string, :varargs], :int
          attach_function :sprintf, [:pointer, :string, :varargs], :int
        end
        frozen = Module.new do
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :snprintf, [:pointer, :size_t, :string, :varargs], :int
          freeze
        end
        b = FFI::MemoryPointer.new(:char, 64)
        r = []
        r << FfiStubVar.snprintf(b, 64, "%d-%s-%.1f-%c", :int, 3, :string, "x", :double, 1.5, :char, 65) << b.read_string
        r << FfiStubVar.snprintf(b, 64, "%.2f %d %u", :float, 2.5, :short, -7, :uchar, 200) << b.read_string
        r << FfiStubVar.snprintf(b, 64, "plain") << b.read_string
        r << FfiStubVar.sprintf(b, "%ld|%lu|%p", :long, -(1 << 40), :ulong, 1 << 63, :pointer, nil) << b.read_string
        r << FfiStubVar.snprintf(b, 4, "%s", :string, "truncated") << b.read_string
        r << frozen.snprintf(b, 64, "%d %s", :int, 9, :string, "frozen") << b.read_string
        r << frozen.frozen? << FfiStubVar.attached_functions.keys.sort
        begin
          FfiStubVar.snprintf(b, 64, "%d", :no_such_type, 1)
        rescue TypeError => e
          r << e.class
        end
        r
        "#,
    );
}

// #2587 (part): the small definitions of ffi_c.so the stand-in lacked.
// `FFI.errno` is the errno the last foreign call left (the interpreter's
// own system calls in between do not show), `FFI.errno=` sets the C
// errno, which the next call's result replaces; `Buffer.alloc_in` and
// its five siblings, on `Struct` too; `AbstractMemory#get` / `#put` by
// type, `#total`, `#clear`, `Pointer#order`, `#autorelease?`, the
// `TYPE_*` constants, and `put_*` answering the receiver.
#[test]
#[cfg(target_os = "linux")]
fn ffi_errno_and_small_definitions() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubSmall
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :open, [:string, :int], :int
          attach_function :strlen, [:pointer], :size_t
          class S < FFI::Struct; layout :a, :int, :b, :char; end
        end
        r = []
        r << FfiStubSmall.open("/nonexistent/ffi_stub", 0)
        File.exist?("/another/nonexistent/ffi_stub")
        r << (FFI.errno == Errno::ENOENT::Errno) << (FFI::LastError.error == Errno::ENOENT::Errno)
        FFI.errno = Errno::EPERM::Errno
        r << (FFI.errno == Errno::ENOENT::Errno)
        r << %i[alloc_in alloc_out alloc_inout new_in new_out new_inout].map { |m|
          [FFI::Buffer.send(m, 16).size, FFI::Buffer.send(m, :int, 3).total, FFI::Buffer.send(m, :short, 2).length]
        }.uniq
        r << %i[alloc_in alloc_out alloc_inout new_in new_out new_inout].map { |m|
          s = FfiStubSmall::S.send(m); s[:a] = 3; [s.class, s[:a], s.pointer.null?]
        }.uniq
        q = FFI::MemoryPointer.new(:int, 4)
        r << q.put(:int, 4, -7) << q.get(:int, 4) << q.get(FFI::Type::INT32, 4) << q.get(:uint8, 4)
        r << q.total << q.put_int(8, 9).equal?(q) << q.clear.equal?(q) << q.read_array_of_int(4)
        r << q.order << q.order(q.order).equal?(q) << q.autorelease? << FFI::Pointer.new(0).autorelease?
        r << FFI::Buffer.new(4).put_char(1, 65).get_char(1) << FFI::Buffer.new(8).put_int64(0, -2).get_uint32(4)
        r << [FFI::TYPE_INT8, FFI::TYPE_UINT16, FFI::TYPE_INT32, FFI::TYPE_UINT64, FFI::TYPE_FLOAT32, FFI::TYPE_FLOAT64,
              FFI::TYPE_POINTER, FFI::TYPE_STRING].map { |t| [t.class, t.size] }
        r << FFI::DynamicLibrary.last_error.class
        "#,
    );
}

// A `:pointer` parameter takes a pointer, a String, nil, or what answers
// `to_ptr`; an Integer is an ArgumentError, as in ffi_c.so (the stand-in
// used to pass it as an address).
#[test]
#[cfg(target_os = "linux")]
fn ffi_pointer_parameter_values() {
    run_test(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubPtrArg
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :strlen, [:pointer], :size_t
          attach_function :snprintf, [:pointer, :size_t, :string], :int
        end
        to_ptr = Object.new
        mem = FFI::MemoryPointer.from_string("via to_ptr")
        to_ptr.define_singleton_method(:to_ptr) { mem }
        r = [FfiStubPtrArg.strlen("abc"), FfiStubPtrArg.strlen(mem), FfiStubPtrArg.strlen(to_ptr),
             FfiStubPtrArg.snprintf(nil, 0, "four")]
        [0, 1 << 40, 1.5, :sym, Object.new].each do |v|
          begin
            FfiStubPtrArg.strlen(v)
          rescue ArgumentError, TypeError => e
            r << [e.class, e.message]
          end
        end
        r
        "#,
    );
}

// #2597: `ffi_lib "m"`. On glibc `libm.so` is a linker script; the gem's
// `FFI::DynamicLibrary.load_library` reads the path to try next out of
// the dlopen error text, so the LoadError has to carry it. A library
// that does not exist reports what dlopen said for every name tried.
#[test]
#[cfg(target_os = "linux")]
fn ffi_lib_linker_script_and_load_error() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubLibm
          extend FFI::Library
          ffi_lib "m"
          attach_function :cos, [:double], :double
        end
        r = [FfiStubLibm.cos(0.0)]
        begin
          Module.new { extend FFI::Library; ffi_lib "no_such_ffi_stub_library" }
        rescue LoadError => e
          r << e.message
        end
        begin
          FFI::DynamicLibrary.open("/nonexistent/libffi_stub.so", FFI::DynamicLibrary::RTLD_LAZY)
        rescue LoadError => e
          r << e.message
        end
        r << FFI::DynamicLibrary.open(nil, FFI::DynamicLibrary::RTLD_LAZY).name
        "#,
    );
}

// #2598: `Fiddle::Function#to_i` (the address called), `#name`, `#abi`,
// `#need_gvl?`, `#to_proc`, the `name:` / `need_gvl:` keywords, and what
// goes with them: `Fiddle::DLError` carrying dlopen's text and
// `Fiddle.last_error` as the errno of the last call.
#[test]
#[cfg(target_os = "linux")]
fn fiddle_function_api() {
    run_test_once(
        r#"
        require "rubygems"
        require "fiddle"
        libc = Fiddle.dlopen(nil)
        f = Fiddle::Function.new(libc["strlen"], [Fiddle::TYPE_VOIDP], Fiddle::TYPE_SIZE_T, name: "strlen")
        g = Fiddle::Function.new(libc["strlen"], [Fiddle::TYPE_VOIDP], Fiddle::TYPE_SIZE_T, Fiddle::Function::DEFAULT, need_gvl: true)
        r = [f.to_i == libc["strlen"], f.name, g.name, f.abi == Fiddle::Function::DEFAULT, f.need_gvl?, g.need_gvl?]
        r << f.to_proc.call("abcd") << %w[a bc def].map(&g)
        begin
          Fiddle::Function.new(libc["strlen"], [Fiddle::TYPE_VOIDP], Fiddle::TYPE_SIZE_T, no_such_key: 1)
        rescue ArgumentError => e
          r << e.class
        end
        begin
          Fiddle.dlopen("/nonexistent/libfiddle_stub.so")
        rescue Fiddle::DLError => e
          r << e.message
        end
        open = Fiddle::Function.new(libc["open"], [Fiddle::TYPE_VOIDP, Fiddle::TYPE_INT], Fiddle::TYPE_INT)
        r << open.call("/nonexistent/fiddle_stub", 0)
        File.exist?("/another/nonexistent/fiddle_stub")
        r << (Fiddle.last_error == Errno::ENOENT::Errno)
        Fiddle.last_error = 5
        r << Fiddle.last_error
        "#,
    );
}
