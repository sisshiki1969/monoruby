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

// #2586: an array field of a struct is a view over the struct's memory
// (`FFI::Struct::InlineArray`, `FFI::StructLayout::CharArray` for a char
// array), not a detached Array: a write through it lands in the struct,
// elements that are pointers, enums and structs read as such, a String
// goes into a char array with its NUL, and nothing else can be assigned
// to an array field.
#[test]
#[cfg(target_os = "linux")]
fn ffi_struct_array_fields() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        module FfiStubArr
          extend FFI::Library
          Color = enum(:red, :green, :blue)
          class Pt < FFI::Struct
            layout :x, :int, :y, :double
          end
          class S < FFI::Struct
            layout :a, :int, :name, [:char, 8], :u, [:uchar, 3], :v, [:int, 3], :f, [:float, 2],
                   :ps, [:pointer, 2], :cs, [Color, 2], :pts, [Pt, 2], :l, [:long, 2]
          end
        end
        s = FfiStubArr::S.new
        r = []
        # An array field is a view of the struct's memory.
        r << s[:v].class << s[:name].class << s[:u].class << s[:pts].class
        r << FFI::StructLayout::CharArray.superclass << FFI::Struct::InlineArray.include?(Enumerable)
        s[:v][1] = 42
        s[:v][2] = -1
        r << s[:v].to_a << s[:v][1] << s[:v].size << s[:v].map { |x| x * 2 } << s[:v].first(2) << s[:v].include?(42)
        r << s.pointer.get_array_of_int(FfiStubArr::S.offset_of(:v), 3)
        r << (s[:v].each { |x| x }).class << err.() { s[:v].each }.first
        r << (s[:v].to_ptr.address - s.pointer.address) << s[:v].to_ptr.size << s[:v].to_ptr.class
        r << err.() { s[:v][3] } << err.() { s[:v][-1] } << err.() { s[:v][3] = 1 } << err.() { s[:v]["1"] }
        s[:v][1.9] = 7
        r << s[:v].to_a
        s[:f][1] = 1.5
        s[:l][0] = -(1 << 40)
        r << s[:f].to_a << s[:l].to_a
        # Elements other than numbers.
        m = FFI::MemoryPointer.new(:int)
        s[:ps][1] = m
        r << s[:ps][0].class << s[:ps][0].null? << (s[:ps][1].address == m.address)
        s[:ps][1] = nil
        r << s[:ps][1].null?
        s[:cs][1] = :blue
        r << s[:cs].to_a << s[:cs][1] << err.() { s[:cs][0] = :nope }
        pt = FfiStubArr::Pt.new
        pt[:x] = 4
        pt[:y] = 2.5
        s[:pts][1] = pt
        r << s[:pts][1].class << s[:pts][1][:x] << s[:pts][1][:y] << s[:pts][0][:x] << s[:pts].to_a.map(&:class)
        s[:pts][0][:x] = 9
        r << s[:pts][0][:x] << err.() { s[:pts][0] = 5 } << err.() { s[:pts][2] }
        # A char array reads as its C string; only a String can be assigned to an array field.
        r << s[:name].to_a << s[:name].to_s
        s[:name] = "abc"
        r << s[:name].to_s << s[:name].to_str << s[:name].to_s.encoding.to_s << s[:name].to_a
        s[:name] = "x"
        r << s[:name].to_s << s[:name].to_a
        s[:name] = "12345678"
        r << s[:name].to_s << s[:name].to_a.last
        r << err.() { s[:name] = "123456789" } << err.() { s[:name] = [1, 2] } << err.() { s[:name] = nil }
        r << err.() { s[:v] = [1, 2, 3] } << err.() { s[:v] = "ab" }
        s[:u] = "ab"
        s[:u][2] = 200
        r << s[:u].to_a << s[:u].to_s.bytes
        s[:name][0] = 65
        r << s[:name].to_s << s[:name][0]
        r << s[:a] << err.() { s[:nope] } << err.() { s[:nope] = 1 } << err.() { s["v"] }
        # The field object does the same with any pointer to the struct.
        l = FfiStubArr::S.layout
        r << l[:v].class << l[:v].get(s.pointer).to_a << l[:name].get(s.pointer).class
        l[:name].put(s.pointer, "zz")
        r << s[:name].to_s << err.() { l[:v].put(s.pointer, [1]) }
        r << FFI::Struct::InlineArray.new(s.pointer, l[:v]).to_a << err.() { FFI::Struct::InlineArray.new(s.pointer, l[:a]) }.first
        # Hot enough for the JIT.
        acc = 0
        300.times { |i| s[:v][i % 3] = i; acc += s[:v][(i + 1) % 3] + s[:a] }
        r << acc << s[:v].to_a
        r
        "#,
    );
}

// #2587: what ffi_c.so defines around a struct layout and the stand-in
// lacked — `StructLayout#members` / `#to_a` (under `Struct.members`,
// `#values` and `.offsets` of the gem's Ruby half), `Field#get` / `#put`,
// `Struct#layout` / `#order`, the private `#layout=` / `#pointer=`,
// `FFI::ArrayType`, `Type::Mapped#type`, `Function#autorelease`,
// `AbstractMemory#__copy_from__` — and what came with them: a Union laid
// out by the gem's builder, `#pointer` answering one Pointer over the
// struct's memory (so `#clear` clears it), a copy with memory of its own.
#[test]
#[cfg(target_os = "linux")]
fn ffi_struct_layout_api() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        module FfiStubLay
          extend FFI::Library
          callback :ffi_stub_lay_cb, [:int], :int
          Color = enum(:red, :green, :blue)
          class In < FFI::Struct
            layout :a, :int, :b, :double
          end
          class S < FFI::Struct
            layout :n, :int, :p, :pointer, :in, In, :c, Color, :str, :string, :fn, :ffi_stub_lay_cb, :v, [:int, 2]
          end
          class U < FFI::Union
            layout :i, :int, :f, :float, :c, [:uchar, 4], :in, In
          end
          class Pk < FFI::Struct
            packed
            layout :a, :char, :b, :int
          end
        end
        st = FfiStubLay::S
        s = st.new
        r = []
        # The layout's own answers, and what the gem builds on them.
        l = st.layout
        r << l.members << l.to_a.map(&:name) << l.to_a.equal?(l.fields) << l.fields.map(&:class) << l.offsets << l.offset_of(:in)
        r << st.members << s.members << st.offsets << st.offset_of(:c) << s.offset_of(:c) << [st.size, st.alignment, s.size, s.alignment]
        r << s.values.map(&:class) << s.layout.equal?(l) << FFI::StructByValue.new(st).layout.equal?(l)
        r << FFI::StructLayout.new([], 4, 4).__union!.class
        r << [FfiStubLay::Pk.size, FfiStubLay::Pk.offsets]
        # A Union goes through the gem's builder.
        un = FfiStubLay::U
        r << [un.size, un.alignment, un.members, un.offsets, un.layout.fields.map(&:class)]
        u = un.new
        u[:f] = 1.0
        r << u[:i] << u[:c].to_a << u[:c].class << u[:in][:a]
        u[:c][0] = 65
        r << u[:c].to_s << u.values.size
        # Field#get / #put, on every kind of field.
        l[:n].put(s.pointer, 7)
        r << l[:n].get(s.pointer) << s[:n]
        r << l[:p].get(s.pointer).class << l[:str].get(s.pointer) << err.() { l[:str].put(s.pointer, "x") } << err.() { s[:str] = "x" }
        l[:c].put(s.pointer, :green)
        r << l[:c].get(s.pointer) << s[:c]
        x = FfiStubLay::In.new
        x[:a] = 3
        l[:in].put(s.pointer, x)
        r << l[:in].get(s.pointer).class << s[:in][:a] << err.() { l[:in].put(s.pointer, 5) }
        r << l[:fn].get(s.pointer).class << l[:fn].get(s.pointer).address
        l[:fn].put(s.pointer, proc { |i| i + 1 })
        r << l[:fn].get(s.pointer).call(2) << s[:fn].call(5)
        s[:fn] = proc { |i| i * 3 }
        r << s[:fn].call(5)
        s[:fn] = nil
        r << s[:fn].address
        # The struct's memory.
        r << s.pointer.equal?(s.pointer) << s.to_ptr.equal?(s.pointer) << (s.pointer.size == st.size)
        m = FFI::MemoryPointer.new(st.size)
        v = st.new(m)
        r << v.pointer.equal?(m) << v.to_ptr.equal?(m)
        v[:n] = 11
        r << m.get_int(0)
        d = s.dup
        d[:n] = 99
        r << s[:n] << d[:n] << (d.pointer.address != s.pointer.address)
        s.clear
        r << s[:n] << s[:in][:a]
        r << s.order << s.order(:little).class << st.private_instance_methods(false).include?(:layout=) << st.private_instance_methods(false).include?(:pointer=)
        r << FFI::Struct.private_method_defined?(:layout=) << FFI::Struct.private_method_defined?(:pointer=) << err.() { s.__send__(:pointer=, 5) }
        w = st.new
        w.__send__(:pointer=, m)
        r << w[:n] << w.pointer.equal?(m)
        # The pieces around it.
        a = FFI::ArrayType.new(FFI::Type::INT, 3)
        r << FFI::ArrayType.equal?(FFI::Type::Array) << a.class << [a.length, a.size, a.alignment] << a.elem_type.equal?(FFI::Type::INT) << err.() { FFI::ArrayType.new(:int, 3) }
        mt = FFI::Type::Mapped.new(Module.new { extend FFI::DataConverter; native_type :int })
        r << mt.type.equal?(mt.native_type) << mt.type.equal?(FFI::Type::INT)
        f = FFI::Function.new(:int, [:int]) { |i| i }
        r << f.autorelease? << f.autorelease << f.__send__(:type).class << f.__send__(:type).equal?(f.__send__(:type)) << FFI::Function.private_method_defined?(:type)
        a1 = FFI::MemoryPointer.new(:int, 2)
        a2 = FFI::MemoryPointer.new(:int, 2)
        a2.write_array_of_int([7, 8])
        r << a1.__copy_from__(a2, 8).equal?(a1) << a1.read_array_of_int(2)
        sl = a2.slice(4, 4)
        r << sl.size << sl.read_int << sl.class
        r << FFI.private_instance_methods(false).include?(:custom_typedefs)
        # Everything ffi_c.so defines for a struct is there.
        r << [
          [FFI::Struct, %i[layout order]], [FFI::StructByValue, %i[layout]],
          [FFI::StructLayout, %i[members to_a __union!]], [FFI::StructLayout::Field, %i[get put]],
          [FFI::StructLayout::Array, %i[get put]], [FFI::StructLayout::Function, %i[get put]],
          [FFI::Struct::InlineArray, %i[[] []= each size to_a to_ptr]], [FFI::StructLayout::CharArray, %i[to_s to_str]],
          [FFI::ArrayType, %i[length elem_type]], [FFI::Type::Mapped, %i[type]], [FFI::Function, %i[autorelease]],
          [FFI::AbstractMemory, %i[__copy_from__]],
        ].flat_map { |c, ms| ms.reject { |x| c.method_defined?(x) }.map { |x| [c, x] } }
        r
        "#,
    );
}
