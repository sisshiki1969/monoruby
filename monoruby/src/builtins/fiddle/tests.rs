use crate::tests::*;

// The harness's reference Ruby runs with `--disable-gem`, so the
// ffi gem is unavailable to compare against. These tests instead
// drive the shared low-level primitives registered in `init` above
// (`Fiddle.___dlopen`/`___dlsym`/`___call`/`___read`/`___write`/…) and
// embed their own `raise` assertions — a misbehaving primitive
// surfaces as a monoruby-side exception and fails the test.
//
// Type codes match the constants defined at the top of this file
// (kept in sync with `gem/ffi_c.rb` and `stdlib/fiddle.rb`).
// CRuby's Fiddle convention: positive=signed, negation=unsigned.
// SIZE_T is an alias of ULONG (= -LONG = -5) on x86-64.
// Library names differ by platform: Linux ships glibc as `libc.so.6`
// and libm as `libm.so.6`; macOS folds both into a single
// `libSystem.B.dylib` (since 10.4) and has no separate libm. Pick
// the right names at runtime via `RUBY_PLATFORM` so the same Ruby
// fixture works on either OS.
const TYPE_PRELUDE: &str = r#"
        TY_VOIDP  = 1
        TY_INT    = 4
        TY_LLONG  = 6
        TY_DOUBLE = 8
        TY_SIZE_T = -5
        __libc, __libm = case RUBY_PLATFORM
          when /darwin/ then ["/usr/lib/libSystem.B.dylib", "/usr/lib/libSystem.B.dylib"]
          else               ["libc.so.6", "libm.so.6"]
        end
        LIBC = Fiddle.___dlopen(__libc)
        LIBM = Fiddle.___dlopen(__libm) || Fiddle.___dlopen(__libc)
    "#;

// Regression for https://github.com/sisshiki1969/monoruby/pull/337:
// Ruby strings must be NUL-terminated before being handed to C via
// a `TYPE_VOIDP` argument. Without the fix, `strlen` read past the
// end of the string buffer and returned a length that depended on
// whatever garbage followed in memory — the cause of the garbled
// optcarrot window title.
#[test]
fn fiddle_string_is_nul_terminated() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            strlen = Fiddle.___dlsym(LIBC, "strlen")
            call = ->(s) {{ Fiddle.___call(strlen, [s], [TY_VOIDP], TY_SIZE_T) }}
            raise unless call.call("")               == 0
            raise unless call.call("hello")          == 5
            raise unless call.call("hello_optcarrot") == 15
            # Short strings placed back-to-back used to leak neighbouring
            # bytes through strlen before the fix; loop many times so at
            # least one iteration trips any non-zero byte left over in
            # the small-string inline buffer.
            50.times do |i|
              s = "t_#{{i}}"
              actual = call.call(s)
              raise "strlen=#{{actual}} bytesize=#{{s.bytesize}}" unless actual == s.bytesize
            end
            :ok
            "#
    ));
}

// `Fiddle::Pointer.malloc` / `Fiddle::Pointer[]`, the two ways a
// caller gets memory to hand to C: a fresh block, and a String's own
// bytes. The block a `malloc` returns is owned by the GC here rather
// than by a `freefunc`, so what this pins down is that it is
// zero-filled, readable and writable through the pointer, and
// released by the block form -- and that `[]` really aliases the
// String, rather than copying it.
#[test]
fn fiddle_pointer_malloc_and_to_ptr() {
    run_test_no_result_check(
        r#"
            require "fiddle"

            buf = Fiddle::Pointer.malloc(16)
            raise "null" if buf.null?
            raise "size" unless buf.size == 16
            raise "zeroed" unless buf[0, 16] == "\0" * 16
            buf[0, 5] = "hello"
            raise "roundtrip" unless buf[0, 5] == "hello"

            # The block form owns the memory and gives it up on the way out.
            inner = nil
            value = Fiddle::Pointer.malloc(8) do |p|
              inner = p
              p[0, 3] = "abc"
              p[0, 3]
            end
            raise "block value" unless value == "abc"
            raise "freed?" unless inner.freed?
            raise "nulled" unless inner.null?

            # `[]` points into the String itself: what C writes there, Ruby reads.
            str = "abcdef".b
            ptr = Fiddle::Pointer[str]
            raise "size" unless ptr.size == 6
            raise "read" unless ptr[0, 6] == "abcdef"
            ptr[0, 3] = "XYZ"
            raise "aliasing" unless str == "XYZdef"
            raise "address" unless Fiddle::Pointer[str].to_i == ptr.to_i

            # ... and keeps it alive, which is the caller's problem in CRuby.
            kept = Fiddle::Pointer[("held " + "by the pointer").b]
            3.times { GC.start }
            raise "collected" unless kept[0, 19] == "held by the pointer"

            raise "Integer" unless Fiddle::Pointer[1234].to_i == 1234
            raise "Pointer" unless Fiddle::Pointer[ptr].equal?(ptr)
            [nil, Object.new].each do |bad|
              begin
                Fiddle::Pointer[bad]
                raise "expected TypeError for #{bad.class}"
              rescue TypeError
              end
            end
            :ok
            "#,
    );
}

// An object that answers `to_i` with an address -- `Fiddle::Pointer`
// itself, above all -- is a `void *` argument, through the general
// call path and the prepared one alike.
#[test]
fn fiddle_voidp_arg_accepts_a_pointer_object() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            require "fiddle"
            memcpy = Fiddle.___dlsym(LIBC, "memcpy")

            src = Fiddle::Pointer["abcdefgh"]
            dst = Fiddle::Pointer.malloc(8)
            Fiddle.___call(memcpy, [dst, src, 8], [TY_VOIDP, TY_VOIDP, TY_SIZE_T], TY_VOIDP)
            raise "___call" unless dst[0, 8] == "abcdefgh"

            prepared = Fiddle::Function.new(memcpy, [TY_VOIDP, TY_VOIDP, TY_SIZE_T], TY_VOIDP)
            dst2 = Fiddle::Pointer.malloc(8)
            prepared.call(dst2, src, 8)
            raise "prepared" unless dst2[0, 8] == "abcdefgh"

            # Objects with no address to give still raise, rather than
            # passing something arbitrary to C.
            begin
              Fiddle.___call(memcpy, [dst, Object.new, 1], [TY_VOIDP, TY_VOIDP, TY_SIZE_T], TY_VOIDP)
              raise "expected TypeError"
            rescue TypeError
            end
            :ok
            "#
    ));
}

// Two `:string` arguments forwarded in one call — exercises the
// CArg storage path that keeps multiple NUL-terminated buffers
// alive at once.
#[test]
fn fiddle_two_string_args() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            strcmp = Fiddle.___dlsym(LIBC, "strcmp")
            call = ->(a, b) {{ Fiddle.___call(strcmp, [a, b], [TY_VOIDP, TY_VOIDP], TY_INT) }}
            raise unless call.call("abc", "abc") == 0
            raise unless call.call("abc", "abd")  < 0
            raise unless call.call("abd", "abc")  > 0
            20.times do |i|
              raise unless call.call("k_#{{i}}", "k_#{{i}}") == 0
            end
            :ok
            "#
    ));
}

// Integer args/returns of varying widths.
#[test]
fn fiddle_integer_roundtrip() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            abs   = Fiddle.___dlsym(LIBC, "abs")
            llabs = Fiddle.___dlsym(LIBC, "llabs")
            raise unless Fiddle.___call(abs,   [-42], [TY_INT],   TY_INT)   == 42
            raise unless Fiddle.___call(abs,   [ 42], [TY_INT],   TY_INT)   == 42
            raise unless Fiddle.___call(llabs, [-1_000_000_000_000], [TY_LLONG], TY_LLONG) == 1_000_000_000_000
            raise unless Fiddle.___call(llabs, [ 1_000_000_000_000], [TY_LLONG], TY_LLONG) == 1_000_000_000_000
            :ok
            "#
    ));
}

// Double args/returns via libm's `sqrt` and `floor`.
#[test]
fn fiddle_double_args() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            sqrt  = Fiddle.___dlsym(LIBM, "sqrt")
            floor = Fiddle.___dlsym(LIBM, "floor")
            raise unless Fiddle.___call(sqrt,  [0.0], [TY_DOUBLE], TY_DOUBLE) == 0.0
            raise unless (Fiddle.___call(sqrt, [2.0], [TY_DOUBLE], TY_DOUBLE) - Math.sqrt(2.0)).abs < 1e-12
            raise unless Fiddle.___call(floor, [3.7],  [TY_DOUBLE], TY_DOUBLE) == 3.0
            raise unless Fiddle.___call(floor, [-0.5], [TY_DOUBLE], TY_DOUBLE) == -1.0
            :ok
            "#
    ));
}

// Typed memory read/write at a heap address via ___malloc / ___write
// / ___read / ___free — exercises the numeric argument path for
// int and double without involving the ffi gem.
#[test]
fn fiddle_read_write_roundtrip() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            ptr = Fiddle.___malloc(16)
            raise "malloc returned NULL" if ptr == 0
            begin
              Fiddle.___write(ptr, TY_INT, 0x41424344)
              raise unless Fiddle.___read(ptr, TY_INT) == 0x41424344
              Fiddle.___write(ptr, TY_DOUBLE, 3.14)
              raise unless Fiddle.___read(ptr, TY_DOUBLE) == 3.14
            ensure
              Fiddle.___free(ptr)
            end
            :ok
            "#
    ));
}

// A double that arrives as a method argument is not already in an fpr,
// so the inlined `___write` converts it into one, and that conversion
// goes through rdi, where the address had been put. `Fiddle::Pointer`'s
// own `write_double` is exactly this shape. The literal in the test
// above never reaches it: a constant loads straight into an fpr.
#[test]
fn fiddle_write_double_argument() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            def store(ptr, v) = Fiddle.___write(ptr, TY_DOUBLE, v)
            ptr = Fiddle.___malloc(8)
            raise "malloc returned NULL" if ptr == 0
            begin
              1000.times {{ |i| store(ptr, i * 1.5) }}
              raise unless Fiddle.___read(ptr, TY_DOUBLE) == 1498.5
            ensure
              Fiddle.___free(ptr)
            end
            :ok
            "#
    ));
}

// `___read_string` stops at the first NUL byte; `___read_bytes`
// takes an explicit length. Verifying both on the same buffer keeps
// the string-read path in sync with the NUL-termination behaviour
// of the write path.
#[test]
fn fiddle_read_string_and_bytes() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            ptr = Fiddle.___malloc(32)
            raise if ptr == 0
            begin
              Fiddle.___write_bytes(ptr, "hello\0world\0junk")
              raise unless Fiddle.___read_string(ptr)    == "hello"
              raise unless Fiddle.___read_bytes(ptr, 11) == "hello\0world"
            ensure
              Fiddle.___free(ptr)
            end
            :ok
            "#
    ));
}

// Hot loop over `Fiddle.___read` / `Fiddle.___write` with
// compile-time-constant type codes — exercises the inline JIT
// path that emits a typed load/store instead of dispatching
// through the Rust builtin.
#[test]
fn fiddle_read_write_inline_jit() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            TY_CHAR   = 2
            TY_UCHAR  = -2
            TY_SHORT  = 3
            TY_USHORT = -3
            TY_UINT   = -4
            ptr = Fiddle.___malloc(16)
            raise "malloc returned NULL" if ptr == 0
            begin
              200.times do
                Fiddle.___write(ptr, TY_CHAR,   -42)
                raise unless Fiddle.___read(ptr, TY_CHAR)   == -42
                Fiddle.___write(ptr, TY_UCHAR,  200)
                raise unless Fiddle.___read(ptr, TY_UCHAR)  == 200
                Fiddle.___write(ptr, TY_SHORT,  -12345)
                raise unless Fiddle.___read(ptr, TY_SHORT)  == -12345
                Fiddle.___write(ptr, TY_USHORT, 60000)
                raise unless Fiddle.___read(ptr, TY_USHORT) == 60000
                Fiddle.___write(ptr, TY_INT,    0x41424344)
                raise unless Fiddle.___read(ptr, TY_INT)    == 0x41424344
                Fiddle.___write(ptr, TY_UINT,   0xDEADBEEF)
                raise unless Fiddle.___read(ptr, TY_UINT)   == 0xDEADBEEF
                Fiddle.___write(ptr, TY_DOUBLE, 3.14)
                raise unless Fiddle.___read(ptr, TY_DOUBLE) == 3.14
              end
            ensure
              Fiddle.___free(ptr)
            end
            :ok
            "#
    ));
}

// Passing `nil` as `TYPE_VOIDP` resolves to a NULL pointer.
// `memcpy(NULL, NULL, 0)` is well-defined on glibc — the zero
// length short-circuits before any dereference.
#[test]
fn fiddle_null_pointer_arg() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            memcpy = Fiddle.___dlsym(LIBC, "memcpy")
            res = Fiddle.___call(memcpy, [nil, nil, 0], [TY_VOIDP, TY_VOIDP, TY_SIZE_T], TY_VOIDP)
            raise unless res == 0
            :ok
            "#
    ));
}

// A prepared call must agree with `___call` across every argument and
// return kind: the CIF is now built from the type codes alone, so a
// disagreement with `value_to_carg`'s choice of CArg width would hand
// libffi a value of the wrong size.
#[test]
fn fiddle_prepare_matches_call() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            abs    = Fiddle.___dlsym(LIBC, "abs")
            llabs  = Fiddle.___dlsym(LIBC, "llabs")
            strlen = Fiddle.___dlsym(LIBC, "strlen")
            memcpy = Fiddle.___dlsym(LIBC, "memcpy")
            pow    = Fiddle.___dlsym(LIBM, "pow")

            p_abs    = Fiddle.___prepare(abs,    [TY_INT],   TY_INT)
            p_llabs  = Fiddle.___prepare(llabs,  [TY_LLONG], TY_LLONG)
            p_strlen = Fiddle.___prepare(strlen, [TY_VOIDP], TY_SIZE_T)
            p_memcpy = Fiddle.___prepare(memcpy, [TY_VOIDP, TY_VOIDP, TY_SIZE_T], TY_VOIDP)
            p_pow    = Fiddle.___prepare(pow,    [TY_DOUBLE, TY_DOUBLE], TY_DOUBLE)

            # int / long long, both signs
            [-42, 0, 42].each do |n|
              raise unless Fiddle.___invoke(p_abs, n) == Fiddle.___call(abs, [n], [TY_INT], TY_INT)
            end
            [-1_000_000_000_000, 1_000_000_000_000].each do |n|
              raise unless Fiddle.___invoke(p_llabs, n) == n.abs
            end

            # String argument keeps the NUL-termination guarantee
            ["", "hello", "hello_optcarrot"].each do |s|
              raise unless Fiddle.___invoke(p_strlen, s) == s.bytesize
            end

            # nil as a NULL pointer, and a pointer return
            raise unless Fiddle.___invoke(p_memcpy, nil, nil, 0) == 0

            # double in, double out
            raise unless Fiddle.___invoke(p_pow, 2.0, 10.0) == 1024.0

            # 0-arg signatures are prepared too
            getpid = Fiddle.___dlsym(LIBC, "getpid")
            p_getpid = Fiddle.___prepare(getpid, [], TY_INT)
            raise unless Fiddle.___invoke(p_getpid) == Fiddle.___call(getpid, [], [], TY_INT)

            # arity is enforced against the prepared signature
            begin
              Fiddle.___invoke(p_abs)
              raise "expected ArgumentError for too few"
            rescue ArgumentError
            end
            begin
              Fiddle.___invoke(p_abs, 1, 2)
              raise "expected ArgumentError for too many"
            rescue ArgumentError
            end

            # a signature ___invoke cannot serve is refused at prepare time,
            # so a successful prepare guarantees the call works
            begin
              Fiddle.___prepare(abs, [TY_INT] * 9, TY_INT)
              raise "expected ArgumentError for over-wide signature"
            rescue ArgumentError
            end
            :ok
            "#
    ));
}

// Every argument type code must map to an libffi type. Preparing is pure
// — it only builds the CIF — so each code can be checked without needing
// a C function that actually has that signature.
#[test]
fn fiddle_prepare_accepts_every_arg_type_code() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            TY_UCHAR  = -2
            TY_SHORT  =  3
            TY_USHORT = -3
            TY_UINT   = -4
            TY_LONG   =  5
            TY_ULONG  = -5
            TY_ULLONG = -6
            TY_CHAR   =  2
            TY_FLOAT  =  7
            TY_BOOL   = 11
            abs = Fiddle.___dlsym(LIBC, "abs")

            codes = [TY_CHAR, TY_UCHAR, TY_SHORT, TY_USHORT, TY_INT, TY_UINT,
                     TY_LONG, TY_LLONG, TY_ULONG, TY_ULLONG, TY_VOIDP,
                     TY_FLOAT, TY_DOUBLE, TY_BOOL]
            codes.each do |c|
              raise "prepare failed for #{{c}}" unless Fiddle.___prepare(abs, [c], TY_INT) != 0
            end
            # every return code is validated up front too
            (codes + [0]).each do |c|
              raise "prepare failed for ret #{{c}}" unless Fiddle.___prepare(abs, [], c) != 0
            end

            # TYPE_VOID is not a legal *argument*, and unknown codes are refused
            [0, 99, -99].each do |bad|
              begin
                Fiddle.___prepare(abs, [bad], TY_INT)
                raise "expected an error for arg code #{{bad}}"
              rescue RuntimeError
              end
            end
            [99, -99].each do |bad|
              begin
                Fiddle.___prepare(abs, [], bad)
                raise "expected an error for ret code #{{bad}}"
              rescue RuntimeError
              end
            end
            :ok
            "#
    ));
}

// monoruby's Fixnum is an i63, so a C integer argument arrives as either a
// Fixnum or a BigInt depending only on magnitude. Both must convert, and
// anything that genuinely does not fit — or is not an Integer at all —
// must raise rather than pass a garbage value to C.
#[test]
fn fiddle_integer_arg_conversion() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            abs   = Fiddle.___dlsym(LIBC, "abs")
            llabs = Fiddle.___dlsym(LIBC, "llabs")
            p_abs   = Fiddle.___prepare(abs,   [TY_INT],   TY_INT)
            p_llabs = Fiddle.___prepare(llabs, [TY_LLONG], TY_LLONG)
            p_ullabs = Fiddle.___prepare(llabs, [-TY_LLONG], TY_LLONG)

            # Fixnum, and a BigInt that fits i64 (2**62 is already a BigInt here)
            raise unless Fiddle.___invoke(p_llabs, -5) == 5
            raise unless Fiddle.___invoke(p_llabs, 2**62) == 2**62
            raise unless Fiddle.___invoke(p_llabs, 9223372036854775807) == 9223372036854775807

            # A BigInt in [2**63, 2**64) is a valid unsigned 64-bit value
            raise unless Fiddle.___invoke(p_ullabs, 18446744073709551615) == 1

            # Out of range for the C type
            [[p_llabs, 2**80], [p_llabs, 2**63], [p_abs, 2**31], [p_abs, 18446744073709551615]].each do |f, v|
              begin
                Fiddle.___invoke(f, v)
                raise "expected RangeError"
              rescue RangeError
              end
            end

            # Not an Integer at all
            begin
              Fiddle.___invoke(p_abs, "nope")
              raise "expected TypeError"
            rescue TypeError
            end
            begin
              Fiddle.___call(abs, [nil], [TY_INT], TY_INT)
              raise "expected TypeError"
            rescue TypeError
            end
            :ok
            "#
    ));
}

// A `:string` return is folded into the prepared descriptor so that one
// builtin performs both the call and the char*-to-String copy. What it
// produces has to be indistinguishable from the two-call form it
// replaces, NULL included.
#[test]
fn fiddle_prepared_string_return() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            FLAG_RETURN_STRING = 1
            getenv = Fiddle.___dlsym(LIBC, "getenv")
            two = Fiddle.___prepare(getenv, [TY_VOIDP], TY_VOIDP)
            one = Fiddle.___prepare(getenv, [TY_VOIDP], TY_VOIDP, FLAG_RETURN_STRING)

            # A variable that exists: the same String either way. (Compared
            # against the two-call form rather than a literal, so the test
            # does not depend on what the environment actually holds.)
            a = Fiddle.___read_string(Fiddle.___invoke(two, "PATH"))
            b = Fiddle.___invoke(one, "PATH")
            raise "fused result differs" unless a == b
            raise "not a String" unless b.is_a?(String)
            raise "unexpectedly empty" if b.empty?

            # A variable that does not exist: NULL becomes nil on both paths.
            miss = "MONORUBY_NO_SUCH_ENV_VAR_XYZZY"
            raise "two-call NULL" unless Fiddle.___read_string(Fiddle.___invoke(two, miss)).nil?
            raise "fused NULL" unless Fiddle.___invoke(one, miss).nil?

            # The flag only means something for a pointer return.
            begin
              Fiddle.___prepare(getenv, [TY_VOIDP], TY_INT, FLAG_RETURN_STRING)
              raise "expected an ArgumentError"
            rescue ArgumentError
            end

            # An empty flag word is the three-argument behaviour: the raw
            # address comes back, not a String.
            three = Fiddle.___prepare(getenv, [TY_VOIDP], TY_VOIDP, 0)
            raise "explicit false" unless Fiddle.___invoke(three, "PATH").is_a?(Integer)
            :ok
            "#
    ));
}

// The point of the blocking flag: a C call that blocks with the GVL held
// freezes every other thread. With the GVL released, the others keep
// running. Measured by how far a busy thread gets while a
// 250ms C sleep is in flight -- inline it must not advance at all.
#[test]
fn fiddle_blocking_yields_to_other_threads() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            FLAG_BLOCKING = 2
            usleep = Fiddle.___dlsym(LIBC, "usleep")
            inline   = Fiddle.___prepare(usleep, [TY_INT], TY_INT, 0)
            offload  = Fiddle.___prepare(usleep, [TY_INT], TY_INT, FLAG_BLOCKING)

            def progress_during(id)
              counter = 0
              stop = false
              bg = Thread.new {{ until stop; counter += 1; Thread.pass; end }}
              sleep 0.05                     # let the busy thread get going
              base = counter
              raise "usleep failed" unless Fiddle.___invoke(id, 250_000) == 0
              advanced = counter - base
              stop = true
              bg.join
              advanced
            end

            inline_advanced  = progress_during(inline)
            offload_advanced = progress_during(offload)

            # Inline, nothing else can run at all. The margins are loose on
            # purpose -- what matters is one is zero-ish and the other is not.
            raise "inline call let other threads run (#{{inline_advanced}})" if inline_advanced > 10
            raise "offloaded call starved other threads (#{{offload_advanced}})" if offload_advanced < 100
            :ok
            "#
    ));
}

// Everything a call can return has to survive the GVL-less path, which
// hands back raw bits for the caller to box.
#[test]
fn fiddle_blocking_return_types() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            TY_FLOAT = 7
            B = 2      # blocking
            S = 1      # return string

            i   = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "abs"),      [TY_INT],   TY_INT,   B)
            l   = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "llabs"),    [TY_LLONG], TY_LLONG, B)
            d   = Fiddle.___prepare(Fiddle.___dlsym(LIBM, "sqrt"),     [TY_DOUBLE], TY_DOUBLE, B)
            f   = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "strtof"),   [TY_VOIDP, TY_VOIDP], TY_FLOAT, B)
            v   = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "free"),     [TY_VOIDP], 0,        B)
            ptr = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "memcpy"),   [TY_VOIDP, TY_VOIDP, TY_LLONG], TY_VOIDP, B)
            str = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "strerror"), [TY_INT],   TY_VOIDP, B | S)
            env = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "getenv"),   [TY_VOIDP], TY_VOIDP, B | S)
            len = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "strlen"),   [TY_VOIDP], TY_LLONG, B)

            raise "int"    unless Fiddle.___invoke(i, -42) == 42
            raise "int64"  unless Fiddle.___invoke(l, -2**40) == 2**40
            raise "bignum" unless Fiddle.___invoke(l, 2**62) == 2**62
            raise "double" unless (Fiddle.___invoke(d, 1024.0) - 32.0).abs < 1e-9
            raise "float"  unless (Fiddle.___invoke(f, "2.5", nil) - 2.5).abs < 1e-6
            raise "void"   unless Fiddle.___invoke(v, Fiddle.___malloc(8)).nil?
            # A String argument hands over its own buffer; the call holds
            # that raw pointer while this frame keeps the String alive.
            raise "string arg" unless Fiddle.___invoke(len, "hello world") == 11

            src = Fiddle.___malloc(16)
            dst = Fiddle.___malloc(16)
            Fiddle.___write_bytes(src, "abcdefgh")
            raise "pointer return" unless Fiddle.___invoke(ptr, dst, src, 8) == dst
            raise "pointer content" unless Fiddle.___read_bytes(dst, 8) == "abcdefgh"

            raise "string return" unless Fiddle.___invoke(str, 2).is_a?(String)
            raise "NULL to nil" unless Fiddle.___invoke(env, "MONORUBY_NO_SUCH_VAR_XYZZY").nil?
            :ok
            "#
    ));
}

// A thread inside a blocking call must still be interruptible: the
// unblocking signal ends the C call's sleep, rather than the thread
// being stuck until the C call happens to return.
#[test]
fn fiddle_blocking_is_interruptible() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            FLAG_BLOCKING = 2
            slp = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "usleep"), [TY_INT], TY_INT, FLAG_BLOCKING)

            # kill: returns long before the 3s call would have
            t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
            th = Thread.new {{ Fiddle.___invoke(slp, 3_000_000) }}
            sleep 0.1
            th.kill
            th.join
            elapsed = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0
            raise "kill did not interrupt the parked call" if elapsed > 1.5

            # raise: delivered while parked
            message = nil
            th2 = Thread.new do
              begin
                Fiddle.___invoke(slp, 3_000_000)
                :not_raised
              rescue => e
                message = e.message
                :raised
              end
            end
            sleep 0.1
            th2.raise(RuntimeError, "boom")
            raise "raise was not delivered" unless th2.value == :raised
            raise "wrong exception: #{{message}}" unless message == "boom"

            # and the interpreter is still usable afterwards
            raise "call after interrupt" unless Fiddle.___invoke(slp, 1000) == 0
            :ok
            "#
    ));
}

// `___prepare` is the one place that can still reject a bad call site
// cheaply, so it validates the flag word and refuses a NULL target --
// `___dlsym` returns 0 for a symbol it could not resolve, and calling
// that would be a segfault with no clue as to which symbol was missing.
#[test]
fn fiddle_prepare_rejects_bad_flags_and_null_target() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            abs = Fiddle.___dlsym(LIBC, "abs")
            [64, 8, -1].each do |bad|
              begin
                Fiddle.___prepare(abs, [TY_INT], TY_INT, bad)
                raise "expected an ArgumentError for flags #{{bad}}"
              rescue ArgumentError
              end
            end
            begin
              Fiddle.___prepare(0, [TY_INT], TY_INT, 0)
              raise "expected an ArgumentError for a NULL target"
            rescue ArgumentError
            end
            # the two defined flags, together, are accepted
            raise "valid flags" unless Fiddle.___prepare(abs, [TY_INT], TY_VOIDP, 1 | 2) != 0
            :ok
            "#
    ));
}

// The prepared path is what Fiddle::Function and FFI::Function now use,
// so exercise it through the public facade as well.
#[test]
fn fiddle_function_prepared() {
    run_test_no_result_check(
        r#"
            require "fiddle"
            libm = RUBY_PLATFORM =~ /darwin/ ? "/usr/lib/libSystem.B.dylib" : "libm.so.6"
            pow = Fiddle::Function.new(
              Fiddle::Handle.new(libm)["pow"],
              [Fiddle::TYPE_DOUBLE, Fiddle::TYPE_DOUBLE],
              Fiddle::TYPE_DOUBLE
            )
            raise unless pow.call(2.0, 10.0) == 1024.0
            raise unless pow.call(3.0, 2.0) == 9.0
            begin
              pow.call(2.0)
              raise "expected ArgumentError"
            rescue ArgumentError
            end
            :ok
            "#,
    );
}

// A pointer return is a `Fiddle::Pointer`, not an Integer, and
// `Pointer#to_s` reads the C string it points at — what a
// `Fiddle::Importer` user does with `extern "void* f()"`
// (`ptr.null?`, `"#{ptr}"`).
#[test]
fn fiddle_function_returns_pointer() {
    run_test_no_result_check(&format!(
        r##"{TYPE_PRELUDE}
            require "fiddle"
            getenv = Fiddle::Function.new(Fiddle.___dlsym(LIBC, "getenv"), [TY_VOIDP], TY_VOIDP)
            path = getenv.call("PATH")
            raise "class" unless path.instance_of?(Fiddle::Pointer)
            raise "null?" if path.null?
            raise "to_s" unless path.to_s == ENV["PATH"]
            raise "to_s(len)" unless path.to_s(3) == ENV["PATH"].byteslice(0, 3)
            raise "interpolation" unless "#{{path}}" == ENV["PATH"]
            miss = getenv.call("MONORUBY_NO_SUCH_VARIABLE")
            raise "NULL" unless miss.instance_of?(Fiddle::Pointer) && miss.null?
            begin
              miss.to_s
              raise "expected ArgumentError"
            rescue ArgumentError
            end

            q = Fiddle::Pointer["abc\0def"]
            raise "to_str" unless q.to_str == "abc\0def" && q.to_str(5) == "abc\0d"
            raise "to_s stops at NUL" unless q.to_s == "abc"

            # the pointer goes back in as an argument
            strlen = Fiddle::Function.new(Fiddle.___dlsym(LIBC, "strlen"), [TY_VOIDP], TY_SIZE_T)
            raise "round trip" unless strlen.call(path) == ENV["PATH"].bytesize
            raise "integer return" unless strlen.call("abc").instance_of?(Integer)
            :ok
            "##
    ));
}

// fiddle's memory is held by an `IO::Buffer`, which is the stand-in's own
// business: no warning that the class is experimental, and the warning is
// still there for a program that uses the class.
#[test]
fn fiddle_memory_does_not_warn() {
    run_test_no_result_check(
        r##"
            require "fiddle"
            log = []
            Warning.define_singleton_method(:warn) { |m, category: nil| log << category }
            Fiddle::Pointer.malloc(8)
            raise "warned" unless log.empty?
            IO::Buffer.new(8)
            raise "not warned" unless log == [:experimental]
            "##,
    );
}

// Structs by value: `[size, alignment, element types...]` in a signature,
// an address or a String as the argument, the bytes in a String as the
// result, through a prepared call, `___call` and a closure.
#[test]
fn fiddle_struct_by_value() {
    run_test_no_result_check(&format!(
        r##"{TYPE_PRELUDE}
            eq = ->(a, b) {{ raise "#{{a.inspect}} != #{{b.inspect}}" unless a == b }}
            err = ->(cls, &b) {{ begin; b.call; rescue cls; else raise "no #{{cls}}"; end }}
            div_t = [8, 4, TY_INT, TY_INT]
            div = Fiddle.___dlsym(LIBC, "div")
            [0, 2].each do |flags|
              id = Fiddle.___prepare(div, [TY_INT, TY_INT], div_t, flags)
              eq.(Fiddle.___invoke(id, 17, 5).unpack("i2"), [3, 2])
            end
            eq.(Fiddle.___call(div, [-17, 5], [TY_INT, TY_INT], div_t).unpack("i2"), [-3, -2])

            # [type, pack format, values]: in registers of either kind, in
            # both, in memory, with a struct inside.
            [
              [[1, 1, 2], "c", [-3]],
              [[12, 4, 7, 7, 7], "f3", [1.5, 2.5, 3.5]],
              [[16, 8, TY_DOUBLE, TY_INT], "dix4", [1.5, 7]],
              [[24, 8, TY_LLONG, TY_LLONG, TY_LLONG], "q3", [1, -2, 3]],
              [[32, 8, TY_DOUBLE, TY_DOUBLE, TY_DOUBLE, TY_DOUBLE], "d4", [1.0, 2.0, 3.0, 4.0]],
              [[24, 8, [16, 8, TY_INT, TY_DOUBLE], TY_INT], "ix4dix4", [1, 2.5, 3]],
            ].each do |type, format, values|
              bytes = values.pack(format)
              eq.(bytes.bytesize, type[0])
              seen = nil
              closure = Fiddle.___closure_new([TY_INT, type, TY_DOUBLE, type], type, ->(*a) {{ seen = a; a[3] }})
              address = Fiddle.___closure_addr(closure)
              codes = [TY_INT, type, TY_DOUBLE, type]
              id = Fiddle.___prepare(address, codes, type)
              other = "\0" * type[0]
              3.times do
                eq.(Fiddle.___invoke(id, 5, other, 2.5, Fiddle.___str_addr(bytes)), bytes)
                eq.(seen, [5, other, 2.5, bytes])
              end
              eq.(Fiddle.___call(address, [5, bytes, 2.5, other], codes, type), other)
              eq.(seen, [5, bytes, 2.5, other])
              err.(ArgumentError) {{ Fiddle.___invoke(id, 5, 0, 2.5, bytes) }}
              nothing = Fiddle.___closure_new([], type, ->() {{ nil }})
              eq.(Fiddle.___call(Fiddle.___closure_addr(nothing), [], [], type), other)
            end
            [[], [8], [8, 4], [0, 4, TY_INT], [8, 0, TY_INT], [8, 4, []]].each do |bad|
              err.(ArgumentError) {{ Fiddle.___prepare(div, [bad], TY_INT) }}
              err.(ArgumentError) {{ Fiddle.___prepare(div, [], bad) }}
            end
        "##
    ));
}

// `long double`: a number or its digits in, digits out.
#[test]
fn fiddle_long_double() {
    run_test_no_result_check(&format!(
        r##"{TYPE_PRELUDE}
            eq = ->(a, b) {{ raise "#{{a.inspect}} != #{{b.inspect}}" unless a == b }}
            ld = 12
            sqrtl = Fiddle.___dlsym(LIBM, "sqrtl")
            [0, 2].each do |flags|
              id = Fiddle.___prepare(sqrtl, [ld], ld, flags)
              eq.(Fiddle.___invoke(id, 6.25).to_f, 2.5)
              eq.(Fiddle.___invoke(id, "0.625e1").to_f, 2.5)
            end
            closure = Fiddle.___closure_new([ld, TY_INT, ld], ld, ->(a, _, b) {{ b }})
            id = Fiddle.___prepare(Fiddle.___closure_addr(closure), [ld, TY_INT, ld], ld)
            ptr = Fiddle.___str_addr(memory = "\0" * 33)
            [0.1, -0.0, 1.0, -2.5e300, Float::MAX, Float::MIN, 5e-324, -3e-310, 1.0 / 0, -1.0 / 0].each do |f|
              Fiddle.___write(ptr + 1, ld, f)
              digits = Fiddle.___read(ptr + 1, ld)
              eq.(digits, Fiddle.___invoke(id, 1, 2, f))
              if f.infinite?
                eq.(digits, f > 0 ? "inf" : "-inf")
              else
                eq.([digits.to_f, digits[0]], [f, f.to_s[0] == "-" ? "-" : digits[0]])
              end
            end
            eq.(Fiddle.___invoke(id, 1, 2, 0.0 / 0).delete("-"), "nan")
        "##
    ));
}

// #2599: a closure called on a thread Ruby did not create. One made with a
// dispatcher's descriptor sends the address of the call there and waits for
// `___foreign_run`, whatever the callable does; one whose descriptor
// is no longer good, or that has none, returns 0.
#[test]
fn fiddle_closure_on_a_foreign_thread() {
    run_test_no_result_check(&format!(
        r#"{TYPE_PRELUDE}
            create = Fiddle.___dlsym(LIBC, "pthread_create")
            join = Fiddle.___prepare(Fiddle.___dlsym(LIBC, "pthread_join"), [TY_VOIDP, TY_VOIDP], TY_INT, 2)
            on_thread = lambda do |closure, arg|
              buf = Fiddle.___malloc(16)
              err = Fiddle.___call(create, [buf, 0, Fiddle.___closure_addr(closure), arg],
                                   [TY_VOIDP] * 4, TY_INT)
              raise "pthread_create: #{{err}}" unless err == 0
              id = Fiddle.___read(buf, TY_VOIDP)
              raise "pthread_join" unless Fiddle.___invoke(join, id, buf + 8) == 0
              res = Fiddle.___read(buf + 8, TY_VOIDP)
              Fiddle.___free(buf)
              res
            end

            r, w = IO.pipe
            errors = []
            server = Thread.new do
              while addr = r.read(8)
                begin
                  Fiddle.___foreign_run(addr.unpack1("J"))
                rescue => e
                  errors << e.message
                end
              end
            end
            ran = nil
            body = lambda do |x|
              ran = Thread.current
              raise "in callback" if x == 13
              x + 1
            end
            c = Fiddle.___closure_new([TY_VOIDP], TY_VOIDP, body, w.fileno)
            raise "result" unless on_thread.(c, 41) == 42
            raise "thread" unless ran == server
            raise "raising" unless on_thread.(c, 13) == 0 && errors == ["in callback"]
            raise "after an error" unless on_thread.(c, 1) == 2

            ran = nil
            [Fiddle.___closure_new([TY_VOIDP], TY_VOIDP, body),
             Fiddle.___closure_new([TY_VOIDP], TY_VOIDP, body, -1)].each do |c|
              raise "no dispatcher" unless on_thread.(c, 41) == 0 && ran.nil?
            end
            w.close
            server.join
            :ok
            "#
    ));
}
