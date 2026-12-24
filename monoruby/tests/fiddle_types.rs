//! Fiddle's type constants and what they are for (#3047): `const char *`
//! arguments and results, variadic functions, the fixed-width names.
//!
//! fiddle is a bundled gem on CRuby 4.0, which the oracle (run with
//! `--disable=gems`) cannot load: the expected values are what CRuby 4.0.9
//! answers to the same script.
extern crate monoruby;
use monoruby::tests::*;

/// Runs `code`, which collects `[got, expected]` pairs in `checks`.
fn check(code: &str) {
    run_test_no_result_check(&format!(
        r##"
        require "fiddle"
        include Fiddle
        libc = Handle::DEFAULT
        error = ->(&b) {{ begin; b.call; rescue => e; [e.class, e.message]; end }}
        checks = []
        {code}
        checks.each_with_index do |(got, expected), i|
          raise "check #{{i}}: got #{{got.inspect}}, expected #{{expected.inspect}}" unless got == expected
        end
        "##
    ));
}

#[test]
fn constants() {
    check(
        r##"
        checks << [%w[INT8_T INT16_T INT32_T INT64_T UINT8_T UINT16_T UINT32_T UINT64_T VARIADIC CONST_STRING]
                     .map { Fiddle.const_get("TYPE_#{_1}") }, [2, 3, 4, 5, -2, -3, -4, -5, 9, 10]]
        checks << [%w[UCHAR USHORT UINT ULONG ULONG_LONG INT8_T INT16_T INT32_T INT64_T
                      UINT8_T UINT16_T UINT32_T UINT64_T CONST_STRING]
                     .map { Fiddle.const_get("SIZEOF_#{_1}") }, [1, 2, 4, 8, 8, 1, 2, 4, 8, 1, 2, 4, 8, 8]]
        checks << [%w[INT8_T INT16_T INT32_T INT64_T].map { Fiddle.const_get("ALIGN_#{_1}") }, [1, 2, 4, 8]]
        checks << [[NULL.to_i, RTLD_LAZY, RTLD_NOW], [0, 1, 2]]
        "##,
    );
}

#[test]
fn const_string() {
    check(
        r##"
        ENV["MONORUBY_FIDDLE_TYPES"] = "h\u00e9"
        getenv = Function.new(libc["getenv"], [TYPE_CONST_STRING], TYPE_CONST_STRING)
        30.times do
          r = getenv.call("MONORUBY_FIDDLE_TYPES")
          checks << [[r, r.encoding], ["h\xC3\xA9".b, Encoding::BINARY]]
        end
        checks << [getenv.call("MONORUBY_NO_SUCH_VARIABLE"), nil]
        # By name, and through the path that prepares nothing.
        checks << [Function.new(libc["getenv"], ["const_string"], :const_string).call("MONORUBY_FIDDLE_TYPES"), "h\xC3\xA9".b]
        checks << [Fiddle.___call(libc["getenv"], ["MONORUBY_FIDDLE_TYPES"], [10], 10), "h\xC3\xA9".b]

        strlen = Function.new(libc["strlen"], [TYPE_CONST_STRING], TYPE_SIZE_T)
        with_to_str = Object.new
        def with_to_str.to_str = "four"
        30.times { checks << [strlen.call(with_to_str), 4] }
        checks << [error.() { strlen.call("a\0b") }, [ArgumentError, "string contains null byte"]]
        checks << [error.() { strlen.call(12) }, [TypeError, "no implicit conversion of Integer into String"]]

        kept = "kept"
        callback = Closure::BlockCaller.new(TYPE_CONST_STRING, [TYPE_CONST_STRING]) { |s| checks << [s, "arg"]; kept }
        checks << [Function.new(callback, [TYPE_CONST_STRING], TYPE_CONST_STRING).call("arg"), "kept"]
        "##,
    );
}

#[test]
fn variadic() {
    check(
        r##"
        snprintf = Function.new(libc["snprintf"], [TYPE_VOIDP, TYPE_SIZE_T, TYPE_CONST_STRING, TYPE_VARIADIC], TYPE_INT)
        format = ->(*args) { b = "\0" * 80; n = snprintf.call(b, 80, *args); [n, b[0, n]] }
        checks << [format.("%s|%d|%.2f|%ld", TYPE_CONST_STRING, "abc", TYPE_INT, -5, TYPE_DOUBLE, 1.25, :int64_t, 2**40),
                   [25, "abc|-5|1.25|1099511627776"]]
        # More than the registers hold.
        checks << [format.("%d %g %g %g %g %g %g %g %g %g %d", :int, 1, *(1..9).flat_map { [:double, _1 / 2.0] }, :int, 7),
                   [31, "1 0.5 1 1.5 2 2.5 3 3.5 4 4.5 7"]]
        checks << [format.("plain"), [5, "plain"]]
        checks << [error.() { snprintf.call("", 0) }, [ArgumentError, "wrong number of arguments (given 2, expected 3+)"]]
        checks << [error.() { snprintf.call("", 0, "x", TYPE_INT) },
                   [ArgumentError, 'variadic arguments must be type and value pairs: ["", 0, "x", 4]']]
        # C promotes these: libffi takes no such argument here.
        checks << [error.() { snprintf.call("", 0, "%c", TYPE_CHAR, 65) }, [RuntimeError, "error creating CIF 3"]]
        checks << [error.() { snprintf.call("", 0, "%d", TYPE_VARIADIC, 65) }, [RuntimeError, "unknown type 9"]]
        checks << [error.() { Function.new(libc["snprintf"], [TYPE_VARIADIC, TYPE_INT], TYPE_INT) },
                   [ArgumentError, "Fiddle::TYPE_VARIADIC must be the last argument type: [9, 4]"]]
        checks << [error.() { Function.new(libc["snprintf"], [TYPE_VOIDP], TYPE_VARIADIC) }, [RuntimeError, "unknown type 9"]]
        checks << [error.() { Function.new(libc["snprintf"], [99], TYPE_INT) }, [RuntimeError, "unknown type 99"]]

        # A pointer result is a Pointer here too.
        address = Function.new(libc["snprintf"], [TYPE_VOIDP, TYPE_SIZE_T, TYPE_CONST_STRING, TYPE_VARIADIC], TYPE_VOIDP)
        checks << [address.call(nil, 0, "abc").class, Pointer]
        "##,
    );
}
