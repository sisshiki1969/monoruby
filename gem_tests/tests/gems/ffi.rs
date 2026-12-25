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

// #3005: callbacks of a function attached with `blocking: true`, which is
// called without the GVL: they take it back, on the main thread and on
// others at the same time; an exception and a `break` leave the call.
#[test]
#[cfg(target_os = "linux")]
fn ffi_callbacks_blocking() {
    run_test(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubCbBlocking
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          callback :ffi_stub_cbb_cmp, [:pointer, :pointer], :int
          attach_function :qsort, [:pointer, :size_t, :size_t, :ffi_stub_cbb_cmp], :void, blocking: true
        end
        sort = lambda do |ary, &blk|
          buf = FFI::MemoryPointer.new(:int, ary.size)
          buf.write_array_of_int(ary)
          FfiStubCbBlocking.qsort(buf, ary.size, 4, &blk)
          buf.read_array_of_int(ary.size)
        end
        r = [sort.([5, 3, 9, 1, 7]) { |a, b| a.read_int <=> b.read_int }]
        r << 3.times.map { |i|
          Thread.new { sort.([3, 1, 2, i]) { |a, b| Thread.pass; b.read_int <=> a.read_int } }
        }.map(&:value)
        begin
          sort.([2, 1]) { |a, b| raise ArgumentError, "in callback" }
        rescue => e
          r << [e.class, e.message]
        end
        # Not `buf`: the harness runs this again in the same scope, where
        # the lambda's (and so its threads') `buf` would be this one.
        two = FFI::MemoryPointer.new(:int, 2)
        r << FfiStubCbBlocking.qsort(two, 2, 4) { |a, b| break 42 }
        r << sort.([2, 1]) { |a, b| sort.([4, 3]) { |c, d| c.read_int <=> d.read_int }[0] - 2 }
        r
        "#,
    );
}

// #2599: callbacks made on threads that C created. A Ruby thread runs them
// while the C thread waits: arguments and results, several at once, an
// exception (the C side gets NULL), a fork, a Ractor; and the threads
// ffi_c.so has for it.
#[test]
#[cfg(target_os = "linux")]
fn ffi_callbacks_from_foreign_threads() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubCbForeign
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          callback :ffi_stub_cbf_start, [:pointer], :pointer
          attach_function :pthread_create, [:pointer, :pointer, :ffi_stub_cbf_start, :pointer], :int
          attach_function :pthread_join, [:ulong, :pointer], :int, blocking: true

          # What `body`, run on a new C thread for each of `args`, returns.
          def self.on_threads(args, body)
            ids = args.map do |a|
              id = FFI::MemoryPointer.new(:ulong)
              raise unless pthread_create(id, nil, body, FFI::Pointer.new(a)) == 0
              id.read_ulong
            end
            ids.map do |id|
              res = FFI::MemoryPointer.new(:pointer)
              raise unless pthread_join(id, res) == 0
              res.read_pointer.address
            end
          end
          freeze
        end
        lib = FfiStubCbForeign
        threads = []
        double = proc do |x|
          threads << Thread.current
          Thread.pass
          GC.start if x.address == 3
          FFI::Pointer.new(x.address * 2)
        end
        r = [lib.on_threads([1, 2, 3, 4], double), lib.on_threads([5], double)]
        r << threads.uniq.size << threads.map(&:name).uniq << threads.include?(Thread.current)
        r << lib.on_threads([1, 2], proc { |x| raise "in callback" if x.address == 1; x })
        dispatcher = Thread.list.select { |t| t.name == "FFI Callback Dispatcher" }
        r << dispatcher.size << dispatcher[0].thread_variable_get(:fork_safe)

        pid = fork do
          ok = lib.on_threads([7, 8], double) == [14, 16]
          exit!(ok ? 42 : 1)
        end
        r << Process.wait2(pid)[1].exitstatus
        r << lib.on_threads([9], double)

        r << Ractor.new(lib) { |l|
          me = Ractor.current
          same = nil
          body = proc { |x| same = Ractor.current == me; x }
          [l.on_threads([6], body), same]
        }.value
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
        r << FfiStubVar.snprintf(b, 64, "%d %d %d %d %d %d %.1f", *[:int, 1, :char, 2, :short, 3].*(2), :float, 0.5) << b.read_string
        r << begin; FfiStubVar.snprintf(b, 64, "%d", :bool, true); rescue => e; [e.class, e.message]; end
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
        # (The closure C calls lives as long as the proc.)
        inc = proc { |i| i + 1 }
        l[:fn].put(s.pointer, inc)
        r << l[:fn].get(s.pointer).call(2) << s[:fn].call(5)
        triple = proc { |i| i * 3 }
        s[:fn] = triple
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

// #2950: C's `bool` is one byte, in a struct, in memory and in a call.
#[test]
#[cfg(target_os = "linux")]
fn ffi_bool_is_one_byte() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        st = Class.new(FFI::Struct) { layout :a, :bool, :b, :bool, :c, :int, :d, [:bool, 3], :e, :bool }
        pk = Class.new(FFI::Struct) { packed; layout :a, :bool, :c, :int, :d, :double, :e, :uint16 }
        r = [FFI::Type::BOOL.size, FFI::Type::BOOL.alignment, FFI.type_size(:bool)]
        r << st.size << st.offsets << pk.size << pk.offsets
        s = st.new
        s[:b] = true
        s[:c] = -1
        s[:d][1] = true
        s[:e] = true
        r << s[:a] << s[:b] << s[:c] << s[:d].to_a << s[:e] << s.to_ptr.get_bytes(0, st.size)
        [true, false, nil, 0, 1, 256, "x"].each { |v| s[:a] = v; r << s[:a] << s.to_ptr.get_bytes(0, 2) }
        # A packed struct: fields that are not aligned for their type.
        x = pk.new
        x[:a] = true
        x[:c] = -2
        x[:d] = 1.5
        x[:e] = 65535
        r << x.values << x.to_ptr.get_bytes(0, pk.size)
        m = FFI::MemoryPointer.new(:bool, 4)
        r << m.size
        m.put_bytes(0, "\x01\x00\x00\x01".b)
        r << m.get(:bool, 0) << m.get(:bool, 1) << m.get(:bool, 3) << m.respond_to?(:get_bool)
        [true, false, nil, 0, "x"].each { |v| m.put(:bool, 0, v); r << m.get_bytes(0, 4) }
        got = ret = nil
        f = FFI::Function.new(:bool, [:bool, :int, :bool]) { |*a| got = a; ret }
        [true, false, nil, 0, 1].each { |v| ret = v; r << f.call(true, 5, false) << got }
        [1, 0, nil, "x"].each { |v| r << err.() { f.call(v, 5, true) } }
        g = FFI::Function.new(:int, [:int]) { |i| i }
        b = FFI::Function.new(:bool, [:int], FFI::Pointer.new(g.address))
        [0, 1, 255, 256, 257].each { |v| r << b.call(v) }
        r
        "#,
    );
}

// #2951: a number goes into a C type through the converter ffi_c.so uses
// for the type (`NUM2INT`, `NUM2ULL`, `NUM2DBL`, …), wherever it is stored:
// a field, memory, an argument, the result of a callback.
#[test]
#[cfg(target_os = "linux")]
fn ffi_number_conversions() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        types = %i[int8 uint8 int16 uint16 int32 uint32 int64 uint64 long ulong float double]
        st = Class.new(FFI::Struct) { layout(*types.flat_map { |x| [x, x] }, :arr, [:int, 2], :arrf, [:float, 2]) }
        to_i = Class.new { def to_int = 7; def to_ptr = FFI::Pointer.new(5) }.new
        to_f = Class.new { def to_f = 2.5 }.new
        # The class of an object without a name varies.
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message.gsub(/#<Class:.*?>/, "C")]; end }
        vals = [1.9, -1.9, 0, -1, 128, 256, 2**16, 2**31 - 1, 2**31, -2**31, -2**31 - 1, 2**32 - 1, 2**32,
                2**62, 2**63 - 1, 2**63, -2**63, -2**63 - 1, 2**64 - 1, 2**64, -2**64, 2**200, nil, "x", :a,
                true, false, [], to_i, to_f, 3.5r, 1i, 1.23456789e30, -1e30, 0.0 / 0, 1.0 / 0, FFI::Pointer.new(3)]
        r = []
        m = FFI::MemoryPointer.new(:char, 16)
        s = st.new
        types.each do |ty|
          v = nil
          f = FFI::Function.new(ty, [ty]) { |x| x }
          g = FFI::Function.new(ty, []) { v }
          vals.each do |x|
            v = x
            r << [ty, vals.index(x), err.() { s[ty] = v; s[ty] }.to_s]
            r << err.() { m.clear; m.__send__("put_#{ty}", 0, v); m.__send__("get_#{ty}", 0) }.to_s
            r << err.() { f.call(v) }.to_s << err.() { g.call }.to_s
          end
        end
        [1.5, 2**40, nil, "x"].each { |v| %i[arr arrf].each { |a| r << err.() { s[a][0] = v; s[a][0] } } }
        r << m.put_array_of_int(0, [1.5, 2]).equal?(m) << m.get_array_of_int(0, 2) << err.() { m.put_array_of_int(0, [2**40]) }
        # Compiled stores check the range as well.
        r << err.() { i = 0; while i < 500; m.put_int32(0, i < 480 ? i : 2**31); i += 1; end } << m.get_int32(0)
        r << err.() { i = 0; while i < 500; m.put_uint8(0, i < 480 ? -i : 2**32); i += 1; end } << m.get_uint8(0)
        r << err.() { i = 0; while i < 500; m.put_uint32(0, i < 480 ? 2**32 - 1 : -2**31 - 1); i += 1; end } << m.get_uint32(0)
        # Attached functions and variadic arguments.
        lib = Module.new do
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :labs, [:long], :long
          attach_function :abs, [:int], :int
          attach_function :strlen, [:string], :size_t
          attach_function :snprintf, [:pointer, :size_t, :string, :varargs], :int
        end
        [nil, 1.9, -7, 2**40, 2**64, "x", FFI::Pointer.new(3)].each { |v| r << err.() { lib.abs(v) } << err.() { lib.labs(v) } }
        [1, :a, nil.to_s, "abc"].each { |v| r << err.() { lib.strlen(v) } }
        [1.9, 2**40, nil].each { |v| r << err.() { lib.snprintf(m, 16, "%d", :int, v); m.read_string } }
        r << err.() { lib.snprintf(m, 16, "%.1f", :float, 1); m.read_string }
        r
        "#,
    );
}

// What is stored where a pointer goes: a Pointer, nil, an address, or an
// object with `to_ptr`.
#[test]
#[cfg(target_os = "linux")]
fn ffi_pointer_values_in_memory() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        st = Class.new(FFI::Struct) { layout :p, :pointer }
        s = st.new
        m = FFI::MemoryPointer.new(:char, 16)
        obj = Class.new { def to_ptr = FFI::Pointer.new(5) }.new
        r = [m.put_pointer(0, nil).equal?(m)]
        [nil, FFI::Pointer.new(3), 2**40, 2**63, obj, 1.9, "x", true, :a].each do |v|
          r << err.() { s[:p] = v; s[:p].address } << err.() { m.clear; m.put_pointer(0, v); m.get_pointer(0).address }
        end
        r
        "#,
    );
}

// #2951: `Pointer#order` and `Struct#order` answer the same memory with its
// integers in the other byte order.
#[test]
#[cfg(target_os = "linux")]
fn ffi_byte_order() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        m = FFI::MemoryPointer.new(:char, 64)
        b = m.order(:big)
        r = [m.order, b.order, b.class, b.equal?(m), b.address == m.address, b.size]
        r << m.order(:little).equal?(m) << m.order(:network).order << m.order("big").equal?(m) << m.order(nil).equal?(m)
        r << err.() { m.order(:native) } << err.() { m.order(:foo) } << err.() { m.order(:big, :little) }
        %i[int8 uint8 int16 uint16 int32 uint32 int64 uint64 long ulong float double float32 float64
           short ushort int uint long_long ulong_long char uchar].each do |ty|
          m.clear
          b.__send__("put_#{ty}", 0, 5)
          r << ty << m.get_bytes(0, 8) << b.__send__("get_#{ty}", 0) << m.__send__("get_#{ty}", 0)
          m.clear
          b.__send__("put_array_of_#{ty}", 0, [1, 2])
          r << m.get_bytes(0, 16) << b.__send__("get_array_of_#{ty}", 0, 2)
        end
        %i[int short long uint ulong_long].each { |ty| m.clear; b.__send__("write_#{ty}", -3); r << m.get_bytes(0, 8) << b.__send__("read_#{ty}") }
        m.clear
        b.put_pointer(0, FFI::Pointer.new(0x1234))
        r << m.get_bytes(0, 8) << b.get_pointer(0).address
        b.put(:int, 0, 7)
        r << m.get_bytes(0, 4) << b.get(:int, 0) << (b + 0).get_int(0) << (b + 4).order << b.slice(0, 8).order
        r << err.() { b.put_int(0, 2**40) } << err.() { b.put_int(0, nil) }
        bf = FFI::Buffer.new(:char, 16)
        x = bf.order(:big)
        x.put_int(0, 1)
        r << bf.order << x.order << x.class << bf.get_bytes(0, 4)

        inner = Class.new(FFI::Struct) { layout :x, :int }
        st = Class.new(FFI::Struct) do
          layout :a, :int, :b, :ushort, :c, :double, :d, :float, :arr, [:int16, 2], :e, :uint64, :bo, :bool,
                 :l, :long, :s8, :int8, :i, inner, :ia, [inner, 2]
        end
        s = st.new
        s[:a] = 0
        bs = s.order(:big)
        r << s.order << bs.order << bs.instance_of?(st) << bs.equal?(s) << s.order(:little).equal?(s)
        r << (bs.pointer.address == s.pointer.address) << bs.pointer.order << err.() { s.order(:foo) }
        { a: 1, b: 2, c: 1.5, d: 2.5, e: 2**40, l: -2, s8: 3, bo: true }.each do |k, v|
          s.pointer.clear
          bs[k] = v
          r << k << bs[k] << s[k] << s.pointer.get_bytes(st.offset_of(k), 8)
        end
        bs[:arr][0] = 1
        r << bs[:arr].to_a << s[:arr].to_a << bs[:arr].to_ptr.order
        bs[:i][:x] = 1
        r << bs[:i][:x] << s[:i][:x] << bs[:i].order << bs[:i].pointer.order
        bs[:ia][1][:x] = 1
        r << bs[:ia][1][:x] << s[:ia][1][:x]
        y = inner.new(b)
        y[:x] = 9
        r << y.order << m.get_bytes(0, 4) << inner.layout[:x].get(b) << inner.layout[:x].get(m)
        inner.layout[:x].put(b, 10)
        r << m.get_bytes(0, 4)
        d = bs.dup
        r << d.order << d[:i][:x]
        r
        "#,
    );
}

// The same conversions in Fiddle, whose type code for `bool` is 11.
#[test]
fn fiddle_number_and_bool_conversions() {
    run_test_once(
        r#"
        require "fiddle"
        require "fiddle/import"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        cl = Class.new(Fiddle::Closure) { attr_accessor :ret, :got; def call(*a) = (@got = a; ret ? ret[0] : a[0]) }
        bool = Fiddle::TYPE_BOOL
        int = Fiddle::TYPE_INT
        r = [bool, Fiddle::SIZEOF_BOOL, Fiddle::ALIGN_BOOL]
        c = cl.new(bool, [bool, int, bool])
        f = Fiddle::Function.new(c, [bool, int, bool], bool)
        [[true, 3, false], [1, 2, 0], [nil, 2, 256]].each do |a|
          [true, false, nil, 0, 256].each { |v| c.ret = [v]; r << f.call(*a) << c.got }
        end
        [1.9, -1.9, -1, 256, 2**31, -2**31 - 1, 2**32, 2**63, -2**63 - 1, 2**64 - 1, 2**64, nil, :a, true, 3.5r, 1e30].each do |v|
          %w[CHAR UCHAR SHORT USHORT INT UINT LONG ULONG LONG_LONG ULONG_LONG FLOAT DOUBLE].each do |n|
            ty = Fiddle.const_get("TYPE_#{n}")
            r << err.() { Fiddle::Function.new(cl.new(ty, [ty]), [ty], ty).call(v) }
          end
        end
        m = Module.new { extend Fiddle::Importer }
        st = m.struct(["bool a", "bool b", "int c", "bool d[3]"])
        s = st.malloc(Fiddle::RUBY_FREE)
        s.a = 0
        s.b = 1
        s.c = 7
        s.d = [1, 0, 1]
        r << st.size << s.a << s.b << s.c << s.d << s.to_ptr[0, st.size].unpack("C*").values_at(0, 1, 4, 8, 9, 10)
        r
        "#,
    );
}

// #3035: the result of an attached function goes through its type like the
// argument of a callback does (an enum, a struct by reference, a callback, a
// pointer class were bare Integers), and the library's enums give a Symbol
// its number. The methods an `include` of the library gives work too.
#[test]
#[cfg(target_os = "linux")]
fn ffi_results_of_functions() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubResults
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          enum :color, [:red, 1, :green, :blue]
          enum [:one, 1, :two]
          bitmask :flags, [:a, :b, :c]
          callback :unary, [:int], :int
          class Pair < FFI::Struct
            layout :x, :int, :y, :int
          end
          class Mem < FFI::AutoPointer
            def self.release(ptr) = FfiStubResults.free(ptr)
          end
          attach_function :free, [:pointer], :void
          attach_function :abs, [:color], :color
          attach_function :iabs, :abs, [:int], :int
          attach_function :labs, [:long], :long
          attach_function :flabs, :abs, [:flags], :flags
          attach_function :mem, :malloc, [:size_t], Mem
          attach_function :pair, :memcpy, [:pointer, :pointer, :size_t], Pair.by_ref
          attach_function :func, :memcpy, [:pointer, :pointer, :size_t], :unary
          attach_function :func2, :strchr, [:string, :int], :unary
          attach_function :strp, :strdup, [:string], :strptr
          attach_function :snprintf, [:pointer, :size_t, :string, :varargs], :int
        end
        lib = FfiStubResults
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        r = [lib.abs(:green), lib.abs(3), lib.abs(9), err.() { lib.abs(:nope) }]
        r << lib.iabs(:two) << lib.iabs(:blue) << lib.labs(:two) << err.() { lib.iabs("a") }.first
        r << lib.flabs([:a, :c]) << lib.flabs(:b) << lib.flabs(17)
        m = lib.mem(16)
        r << m.class << m.null? << m.autorelease?
        a = lib::Pair.new
        b = lib::Pair.new
        b[:x] = 5
        b[:y] = 6
        c = lib.pair(a, b, 8)
        r << c.class << (c.pointer.address == a.pointer.address) << c[:x] << a[:y]
        f = FFI::Function.new(:int, [:int]) { |i| i + 1 }
        g = lib.func(FFI::Pointer.new(f.address), nil, 0)
        r << g.class << g.call(41) << lib.func2("abc", 120)
        s, ptr = lib.strp("dup")
        r << s << ptr.class << ptr.read_string
        lib.free(ptr)
        buf = FFI::MemoryPointer.new(32)
        lib.snprintf(buf, 32, "%d %d", :int, :two, :color, :blue)
        r << buf.read_string
        user = Class.new { include FfiStubResults; def go(x) = [abs(x), pair(nil, nil, 0).null?] }
        r << user.new.go(:red)
        r
        "#,
    );
}

// #3035: `Struct.new` runs the `initialize` of the class, whether it calls
// `super` or not, and so do a struct in a struct and one in an array.
#[test]
fn ffi_struct_initialize() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message.gsub(/0x\h+/, "X")]; end }
        plain = Class.new(FFI::Struct) { layout :x, :int, :y, :int }
        sup = Class.new(FFI::Struct) do
          layout :x, :int, :y, :int
          attr_reader :log
          def initialize(ptr = nil)
            super
            self[:y] = 7 if ptr.nil?
            @log = [ptr.class]
          end
        end
        nosup = Class.new(FFI::Struct) do
          layout :x, :int
          def initialize(a, b)
            @sum = a + b
          end
          def sum = @sum
        end
        r = [sup.new[:y], sup.new.log, sup.new(FFI::MemoryPointer.new(8))[:y]]
        s = nosup.new(1, 2)
        s[:x] = 5
        r << s.sum << s[:x] << s.pointer.size << s.null?
        outer = Class.new(FFI::Struct) { layout :i, sup, :a, [sup, 2], :p, plain }
        o = outer.new
        o[:i][:x] = 1
        o[:a][1][:x] = 2
        o[:p][:y] = 3
        r << o[:i].log << o[:a][1].log << o[:i][:x] << o[:a][1][:x] << o[:p][:y] << o[:i][:y]
        r << o.pointer.get_array_of_int(0, 8)
        released = []
        managed = Class.new(FFI::ManagedStruct) do
          layout :x, :int
          define_singleton_method(:release) { |ptr| released << ptr.address }
        end
        mem = FFI::MemoryPointer.new(4)
        mem.write_int(9)
        ms = managed.new(FFI::Pointer.new(mem.address))
        r << ms[:x] << ms.pointer.class << err.() { managed.new }
        ms.pointer.free
        r << (released == [mem.address])
        r << err.() { Class.new(FFI::ManagedStruct) { layout :x, :int }.new(mem) }.first
        # A layout given to `new`; what is no memory; no layout at all.
        r << plain.new(mem.slice(0, 4), :z, :short)[:z] << err.() { plain.new(5) } << err.() { plain.new("a") }
        r << err.() { FFI::Struct.new } << err.() { plain.new.address }.first
        # Struct is an Object, so its fields may be called what memory's methods are.
        named = Class.new(FFI::Struct) do
          layout :size, :int, :address, :int
          def address = self[:address]
          def put(v) = self[:address] = v
        end
        n = named.new
        n.put(4)
        r << n.address << n[:address] << n.pointer.get_int(4) << FFI::Struct.superclass
        # What a pointer field was set to lives as long as the struct.
        holder = Class.new(FFI::Struct) { layout :s, :pointer }
        h = holder.new
        h[:s] = FFI::MemoryPointer.from_string("kept")
        3.times { GC.start; 1000.times { FFI::MemoryPointer.from_string("xxxx") } }
        r << h[:s].read_string
        r
        "#,
    );
}

// Every access to memory is checked: against its size where that is known,
// against NULL and against frozen memory.
#[test]
fn ffi_memory_checks() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message.gsub(/0x\h*[1-9a-f]\h*/, "X")]; end }
        m = FFI::MemoryPointer.new(20)
        null = FFI::Pointer.new(0)
        r = []
        [:int8, :uint16, :int, :long, :uint64, :float, :double, :pointer].each do |t|
          v = t == :pointer ? null : 1
          [m, m.order(:big), FFI::Buffer.new(20), null, m.slice(4, 6), FFI::MemoryPointer.new(20).freeze].each do |x|
            [-1, 0, 6, 13, 17, 20].each do |off|
              r << err.() { x.send("put_#{t}", off, v); 0 } << err.() { x.send("get_#{t}", off); 0 }
            end
            r << err.() { x.send("put_array_of_#{t}", 2, [v] * 3); 0 }
            r << err.() { x.send("get_array_of_#{t}", 2, 3).size }
            r << err.() { x.send("write_array_of_#{t}", []); 0 } << err.() { x.send("read_array_of_#{t}", 0) }
            r << err.() { x.send("write_array_of_#{t}", 5) }
          end
        end
        # Nothing is written of an array that does not fit.
        r << err.() { m.clear.put_array_of_int(12, [1, 2, 3]) } << m.get_bytes(0, 20)
        r << err.() { m.freeze.clear } << m.frozen? << err.() { null.slice(0, 4).get_int(0) }
        s = Class.new(FFI::Struct) { layout :a, :int, :c, [:char, 8], :i, Class.new(FFI::Struct) { layout :z, :int }, :s, :pointer }
        [null, FFI::MemoryPointer.new(4), FFI::MemoryPointer.new(14), FFI::MemoryPointer.new(24).freeze].each do |x|
          t = s.new(x)
          r << err.() { t[:a] } << err.() { t[:a] = 1 } << err.() { t[:c][1] } << err.() { t[:c][1] = 1 }
          r << err.() { t[:c].to_s } << err.() { t[:c] = "abc" } << err.() { t[:s].null? } << err.() { t[:s] = nil }
          r << err.() { t[:i][:z] } << t.null?
        end
        f = s.new.freeze
        r << err.() { f[:a] = 1 }.first << f[:a] << err.() { f.pointer.put_int(0, 3); f[:a] }
        r << err.() { s.new.__send__(:pointer=, FFI::MemoryPointer.new(4)) }.first
        # An array of no length is only ended by the memory, and has to be last.
        flex = Class.new(FFI::Struct) { layout :n, :int, :data, [:int, 0] }
        t = flex.new(FFI::MemoryPointer.new(12))
        t[:data][1] = 5
        r << t[:data][1] << t.pointer.get_int(8) << err.() { t[:data][2] } << err.() { t[:data][-1] }
        r << err.() { Class.new(FFI::Struct) { layout :data, [:int, 0], :n, :int } }
        r
        "#,
    );
}

#[test]
fn ffi_pointer_arithmetic_and_copies() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message.gsub(/0x\h+/, "X")]; end }
        insp = ->(x) { x.inspect.gsub(/0x\h+/, "X") }
        m = FFI::MemoryPointer.new(:int, 5)
        m.write_array_of_int([1, 2, 3, 4, 5])
        big = FFI::Pointer.new(4096)
        r = [m.size, m.total, m.type_size, m[2].read_int, m[1].size, m[1].type_size, (m + 4).read_int, (m + 4).size]
        r << m[0].class << (m + 20).size << err.() { m[6] } << err.() { m + 21 } << err.() { m + -1 }
        r << m.slice(4, 8).size << m.slice(4, 8)[1].read_int << err.() { m.slice(4, 17) } << err.() { m.slice(4, -1) }
        r << big.size << (big + 4).size << (big + 4).address << big.slice(4, 8).size << big[3].address
        r << FFI::Pointer.new(:int, 4096)[3].address << FFI::Pointer.new(:int, m).size << FFI::Pointer.new(m).read_int
        r << FFI::Pointer.new(0).size << FFI::MemoryPointer.new(0).size << FFI::MemoryPointer.new(0).null?
        r << insp.(m) << insp.(big) << insp.(FFI::Pointer.new(0)) << insp.(m + 4) << insp.(FFI::Buffer.new(4))
        r << m.to_s.sub(/0x\h+/, "X") << FFI::Pointer.new(255).inspect
        r << (FFI::Pointer.new(0) == nil) << (big == nil) << (m == m.address) << (m == FFI::Pointer.new(m.address)) << (m == "a")
        d = m.dup
        d.write_int(9)
        r << m.read_int << d.read_int << d.size << m.slice(4, 8).dup.read_array_of_int(2)
        r << err.() { big.dup } << err.() { FFI::Pointer.new(0).dup }
        r << m.autorelease? << big.autorelease? << (m + 4).autorelease?
        m.autorelease = false
        r << m.autorelease? << err.() { FFI::MemoryPointer.new(1).freeze.autorelease = false }.first
        r << err.() { FFI::Pointer.new("a") } << err.() { FFI::Pointer.new(nil) } << err.() { FFI::MemoryPointer.new(:nope) }
        r << m.free.equal?(m)
        r << FFI::MemoryPointer.new(4) { |x| r << x.size }.class
        auto = Class.new(FFI::AutoPointer) { def self.release(_) = nil }
        a = auto.new(FFI::Pointer.new(:int, d))
        r << a.type_size << a[1].read_int << err.() { a.dup }
        t = Class.new(FFI::Struct) { layout :x, :int, :y, :int }
        ts = FFI::MemoryPointer.new(t, 2)
        r << ts.size << ts.type_size << t.new(ts[1]).pointer.size << t.new.pointer.size
        r << t.new.pointer.class << t.new.pointer.autorelease?
        x = t.new
        x[:x] = 3
        y = x.dup
        y[:x] = 4
        r << x[:x] << y[:x] << t.new(FFI::Pointer.new(0)).dup.null?
        r
        "#,
    );
}

// Strings in memory end at the first NUL, or with the memory, and are
// BINARY, as is what a C function returns.
#[test]
#[cfg(target_os = "linux")]
fn ffi_strings_in_memory() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        require "fiddle"
        module FfiStubStrings
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :getenv, [:string], :string
          attach_function :strlen, [:string], :size_t
          attach_function :memlen, :strlen, [:pointer], :size_t
        end
        lib = FfiStubStrings
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        show = ->(s) { [s, s.encoding.name] }
        ENV["FFI_STUB_E"] = "\u00e9"
        m = FFI::MemoryPointer.new(8)
        r = [show.(lib.getenv("FFI_STUB_E")), lib.getenv("FFI_STUB_NONE")]
        r << lib.strlen("abc") << err.() { lib.strlen("a\0b") } << lib.memlen("a\0b") << err.() { lib.strlen(3) }
        r << m.put_string(0, "\u00e9t").equal?(m) << show.(m.get_string(0)) << show.(m.get_string(0, 2)) << show.(m.get_bytes(0, 5))
        r << m.get_string(0, 8) << err.() { m.get_string(0, 9) } << m.get_string(8) << err.() { m.get_string(9) } << err.() { m.get_string(-1) }
        r << m.put_bytes(0, "12345678").equal?(m) << m.get_string(0) << m.read_string << m.read_string(3) << m.get_string(6, 2)
        r << err.() { m.put_string(0, "12345678") } << err.() { m.write_string("123456789") } << m.read_string
        r << m.write_string("abcdef", 2).equal?(m) << m.read_string << m.write_bytes("wxyz", 1, 2).read_string
        r << err.() { m.put_bytes(0, "abc", -1) } << err.() { m.put_bytes(0, "abc", 4) } << err.() { m.put_bytes(0, "abc", 1, 3) }
        r << err.() { m.put_bytes(7, "abc", 1) } << err.() { m.put_bytes(0, 5) } << err.() { m.put_string(0, nil) }
        strs = %w[one two three].map { |s| FFI::MemoryPointer.from_string(s) }
        a = FFI::MemoryPointer.new(:pointer, 5)
        a.write_array_of_pointer(strs)
        r << a.read_array_of_string << a.read_array_of_string(5) << a.get_array_of_string(8) << a.get_array_of_string(8, 1)
        r << a.get_array_of_string(16, 0) << err.() { a.read_array_of_string(6) } << err.() { a.get_array_of_string(40) } << err.() { a.get_array_of_string(-8) }
        r << show.(a.read_array_of_string[0])
        r << show.(Fiddle::Pointer["\u00e9"].to_s)
        r
        "#,
    );
}

#[test]
#[cfg(target_os = "linux")]
fn ffi_function_objects() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubFunctions
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          callback :cmp, [:pointer, :pointer], :int
          attach_function :qsort, [:pointer, :size_t, :size_t, :cmp], :void
        end
        lib = FfiStubFunctions
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message.gsub(/0x\h+/, "X")]; end }
        fn = FFI::Function
        f = fn.new(:int, [:int]) { |x| x + 1 }
        r = [f.call(1), err.() { f.dup }, err.() { f.clone }]
        by_address = fn.new(:int, [:int], FFI::Pointer.new(f.address))
        r << by_address.call(2) << err.() { by_address.free } << (by_address.address == f.address)
        r << f.free.equal?(f) << err.() { f.free }
        r << err.() { fn.new(:int, [:int], 5) } << err.() { fn.new(:int, [:int], "a") } << err.() { fn.new(:int, [:int], nil) }
        r << err.() { fn.new(:int, :int) {} } << err.() { fn.new([], :int) {} } << err.() { fn.new(:int, [:foo]) {} } << err.() { fn.new(:foo, [:int]) {} }
        # Anything that responds to `call` is a callback.
        cmp = Object.new
        def cmp.call(a, b) = b.read_int <=> a.read_int
        m = FFI::MemoryPointer.new(:int, 4)
        m.write_array_of_int([3, 1, 4, 2])
        lib.qsort(m, 4, 4, cmp)
        r << m.read_array_of_int(4) << err.() { lib.qsort(m, 4, 4, 5) } << err.() { lib.qsort(m, 4, 4, "a") }
        # A proc used as callbacks of two types keeps a closure for each.
        pr = proc { |x| x }
        one = FFI::FunctionType.new(:int, [fa = FFI::FunctionType.new(:int, [:int])])
        two = FFI::FunctionType.new(:int, [fb = FFI::FunctionType.new(:long, [:long])])
        [one, two, one].each { |t| fn.new(t.return_type, t.param_types) { |g| g.call(3) }.call(pr) }
        r << pr.instance_variables << pr.instance_variable_get(:@__ffi_callback__).class << pr.instance_variable_get(:@__ffi_callback_table__).size
        # A callback that returns a callback: a proc, a Method, nil.
        # They are held here: the closure C calls lives as long as they do.
        made = [proc { |x| x * 2 }, 5.method(:+), nil]
        maker = fn.new(fa, [:int]) { |i| made[i] }
        r << maker.call(0).call(21) << maker.call(1).call(21) << maker.call(2)
        ft = FFI::FunctionType.new(:int, [:long, :pointer])
        r << ft.return_type.equal?(FFI::Type::INT) << ft.param_types.map { |t| t.equal?(FFI::Type::LONG) }
        r << err.() { FFI::Type.new("a") } << FFI::Type.new(FFI::Type::INT64).size << FFI::Type.new(5).size
        st = Class.new(FFI::Struct) { layout :a, :int, :b, [:char, 3], :f, fa }
        r << [FFI::Type::INT, FFI::Type.new(5), ft, st.layout, st.layout[:a], st.layout[:f]].map(&:frozen?)
        r << [FFI::Type::INT, FFI::Type::Mapped.new(FFI::StructByReference.new(st).freeze)].map { |x| Ractor.shareable?(x) }
        r
        "#,
    );
}

// #3036: structs and unions passed and returned by value, by functions of
// libc and through functions made from procs, which C code enters and
// leaves by the platform's calling convention both ways.
#[test]
#[cfg(target_os = "linux")]
fn ffi_struct_by_value() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubByValue
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          class InAddr < FFI::Struct; layout :a, :uint32; end
          class Div < FFI::Struct; layout :quot, :int, :rem, :int; end
          class LDiv < FFI::Struct
            attr_reader :given
            def initialize(*args)
              @given = args.map(&:class)
              super
            end
            layout :quot, :long, :rem, :long
          end
          attach_function :inet_ntoa, [InAddr.by_value], :string
          attach_function :div, [:int, :int], Div.by_value
          attach_function :ldiv, [:long, :long], LDiv.by_value
          attach_function :ldiv_blocking, :ldiv, [:long, :long], LDiv.by_value, blocking: true
        end
        lib = FfiStubByValue
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        addr = lib::InAddr.new
        addr[:a] = 0x0100007f
        r = [lib.inet_ntoa(addr), lib.inet_ntoa(addr.to_ptr), lib.inet_ntoa("\x7f\0\0\2")]
        r << err.() { lib.inet_ntoa(3) } << err.() { lib.inet_ntoa(:a) } << err.() { lib.inet_ntoa(Object.new) }
        d = lib.div(17, 5)
        r << [d.class, d[:quot], d[:rem], d.pointer.class, d.pointer.size]
        [lib.ldiv(-17, 5), lib.ldiv_blocking(17, -5)].each { |l| r << [l.class, l.given, l[:quot], l[:rem]] }

        # The struct in and out, next to other arguments.
        fields = ->(s) do
          s.members.map do |m|
            case v = s[m]
            when FFI::Struct then fields.(v)
            when FFI::Struct::InlineArray then v.to_a
            else v
            end
          end
        end
        trip = ->(base, *layout, &fill) do
          c = Class.new(base) { layout(*layout) }
          by = c.by_value
          fn = FFI::Function.new(by, [:int, by, :double, by]) { |i, a, x, b| i == 5 && x == 2.5 && fields.(a) == fields.(b) ? b : nil }
          s = c.new
          fill.(s)
          [c.size, fields.(fn.call(5, s, 2.5, s)) == fields.(s), fields.(s), fields.(fn.call(4, s, 2.5, s)).flatten.uniq]
        end
        inner = Class.new(FFI::Struct) { layout :a, :short, :b, :float }
        r << trip.(FFI::Struct, :a, :char) { |s| s[:a] = -3 }
        r << trip.(FFI::Struct, :a, :float, :b, :float, :c, :float) { |s| s[:a], s[:b], s[:c] = 1.5, 2.5, 3.5 }
        r << trip.(FFI::Struct, :a, :double, :b, :int) { |s| s[:a], s[:b] = 1.5, 7 }
        r << trip.(FFI::Struct, :a, :int64, :b, :int64, :c, :int64) { |s| s[:a], s[:b], s[:c] = 1, 2, 3 }
        r << trip.(FFI::Struct, :a, [:char, 5], :b, inner, :c, [:short, 2]) do |s|
          s[:a][4] = 9
          s[:b][:a], s[:b][:b] = 4, 0.5
          s[:c][1] = -2
        end
        r << trip.(FFI::Union, :a, :float, :b, :float) { |s| s[:a] = 1.5 }
        r << trip.(FFI::Union, :a, :float, :b, :double) { |s| s[:b] = 1.5 }
        r << trip.(FFI::Union, :a, :int, :b, [:uchar, 12]) { |s| 12.times { |i| s[:b][i] = i } }

        # More arguments than a prepared call takes; a wrong result.
        by = lib::Div.by_value
        many = FFI::Function.new(:int, [:int] * 8 + [by]) { |*a, s| a.sum + s[:quot] }
        r << many.call(1, 2, 3, 4, 5, 6, 7, 8, d)
        fn = FFI::Function.new(by, [:int]) { |i| [nil, 5, lib::Div.new(FFI::Pointer::NULL), d][i] }
        r << 4.times.map { |i| fields.(fn.call(i)) }

        # The type itself.
        r << FFI::Type::Struct.equal?(FFI::StructByValue) << (FFI::StructByValue < FFI::Type)
        r << [by.size, by.alignment, by.struct_class, by.layout.equal?(lib::Div.layout), FFI.find_type(by).equal?(by)]
        r << err.() { Class.new(FFI::Struct).by_value } << err.() { FFI::StructByValue.new(3) }
        outer = Class.new(FFI::Struct) { layout :d, lib::Div.by_value, :e, [lib::Div, 2] }
        r << [outer.size, outer.layout[:d].type.class, outer.layout[:d].class]
        r
        "#,
    );
}

// #3036: `:long_double` keeps its digits, as a BigDecimal.
#[test]
#[cfg(target_os = "linux")]
fn ffi_long_double() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        require "bigdecimal"
        module FfiStubLongDouble
          extend FFI::Library
          ffi_lib "libm.so.6"
          enum :num, [:one, 1, :nine, 9]
          attach_function :sqrtl, [:long_double], :long_double
          attach_function :nextafterl, [:long_double, :long_double], :long_double
          attach_function :sqrtl_blocking, :sqrtl, [:long_double], :long_double, blocking: true
        end
        lib = FfiStubLongDouble
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        r = [lib.sqrtl(2.0), lib.sqrtl_blocking(3), lib.sqrtl(BigDecimal("1.21")), lib.sqrtl(:nine), lib.nextafterl(1, 2)]
        r << lib.sqrtl(1r / 4) << lib.sqrtl(2**70)
        [nil, true, "1", :a, Object.new].each { |x| r << err.() { lib.sqrtl(x) } }
        # Every double is a long double.
        seen = nil
        fn = FFI::Function.new(:long_double, [:int, :long_double, :float]) { |_, x, _| seen = x }
        [0.1, -0.0, 1.0, -2.5e300, Float::MAX, Float::MIN, 5e-324, -3e-310].each do |f|
          back = fn.call(1, f, 2.0)
          r << [back.class, back == seen, back.to_f == f, back]
        end
        r << err.() { fn.call(1, Float::NAN, 1.0) } << err.() { fn.call(1, -Float::INFINITY, 1.0) }
        # In memory.
        s = Class.new(FFI::Struct) { layout :a, :char, :b, :long_double, :c, [:long_double, 2] }.new
        s[:b] = 0.1
        s[:c][1] = BigDecimal("1.234567890123456789")
        r << [s.size, s[:b], s[:c].to_a, FFI::Type::LONGDOUBLE.size, FFI::Type::LONGDOUBLE.alignment]
        fn = FFI::Function.new(s.class.by_value, [s.class.by_value]) { |x| x[:a] = 5; x }
        t = fn.call(s)
        r << [t[:a], t[:b], t[:c].to_a, s[:a]]
        m = FFI::MemoryPointer.new(:long_double, 2)
        r << m.put(:long_double, 16, 1.5) << m.get(:long_double, 16) << m.size << m.respond_to?(:get_long_double)
        r << err.() { m.get(:long_double, 17) } << err.() { m.put(:long_double, -1, 1) } << err.() { s[:b] = nil }
        r << FFI::Platform.constants.grep(/_(SIZE|ALIGN)\z/).sort.map { |c| [c, FFI::Platform.const_get(c)] }
        # The harness cannot compare BigDecimals.
        digits = ->(x) { x.is_a?(Array) ? x.map(&digits) : x.is_a?(BigDecimal) ? x.to_s : x }
        digits.(r)
        "#,
    );
}

// A `:string` parameter: nil is the NULL pointer whichever way the
// function is called, and nothing but a String is one.
#[test]
fn ffi_string_parameters() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubStringParam
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :strlen, [:string], :long
          attach_function :setlocale, [:int, :string], :string
          attach_function :snprintf, [:pointer, :size_t, :string, :varargs], :int
        end
        lib = FfiStubStringParam
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        str = Object.new
        def str.to_str = "xy"
        ptr = FFI::MemoryPointer.from_string("abcd")
        r = [ptr, 5, 0, :a, str, "a\0b"].map { |x| err.() { lib.strlen(x) } }
        r << lib.setlocale(0, nil).class
        [[:string, "a"], [:string, str], [:string, 0]].each do |args|
          buf = FFI::MemoryPointer.new(:char, 64)
          r << err.() { lib.snprintf(buf, 64, "<%s>", *args) } << buf.read_string
        end
        f = FFI::Function.new(:int, [:string]) { |s| r << s; 1 }
        r << f.call(nil) << f.call("z")
        r
        "#,
    );
}
