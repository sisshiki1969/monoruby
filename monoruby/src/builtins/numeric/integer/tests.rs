#[test]
fn integer_round_inline() {
    // An argument-less `round` is the receiver, compiled in line; any
    // other call site takes the native path.
    run_test(
        r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            [5.round, -7.round, (10**20).round, (2**62).round, 12.round(-1),
             15.round(-1, half: :even), 12.round(half: :even, ndigits: 1),
             e { 12.round(1, foo: 2) }, 1.method(:round).arity]
            "##,
    );
}

#[test]
fn integer_floor_ceil_truncate_ruby() {
    // The receiver itself with no digit count; a count goes to the
    // native `__floor` & co.
    run_test(
        r##"
            def e = (yield rescue "#{$!.class}: #{$!.message} #{$!.backtrace_locations.first.label}")
            xs = [0, 1234, -1234, 2**62 - 1, -(2**62), 2**70, -(2**70)]
            r = xs.map { |x| [x.floor, x.ceil, x.truncate, x.floor(-2), x.ceil(-2), x.truncate(-2), x.floor(2)] }
            r << [e { 5.floor(nil) }, e { 5.ceil("x") }, e { 5.truncate(1, 2) }, 5.floor(1.5), 5.method(:ceil).arity]
            r
            "##,
    );
}

#[test]
fn integer_abs_ruby() {
    // `abs` / `magnitude` are Ruby (builtins/integer.rb).
    run_test(
        r#"
            [5.abs, (-5).abs, 0.abs, (-2**62).abs, (-2**62 + 1).abs, (2**62 - 1).abs,
             (-2**64).abs, (2**64).abs, (-3).magnitude, 3.method(:magnitude).owner,
             3.method(:abs).arity]
            "#,
    );
}

#[test]
fn integer_round_negative_digits_fixnum() {
    // The i128 fast path of round / floor / ceil / truncate for a
    // Fixnum and 1..=18 digits, against the BigInt path beyond it.
    run_test(
        r#"
            xs = [12345, -12345, 15, 25, -15, -25, 35, -35, 4611686018427387903,
                  -4611686018427387904, 0, 5, -5, 10**17 * 5, -(10**17 * 5), 10**18 - 1]
            xs.flat_map do |x|
              [-1, -2, -17, -18, -19, -20].map do |d|
                [x.round(d), x.round(d, half: :even), x.round(d, half: :down),
                 x.round(d, half: :up), x.floor(d), x.ceil(d), x.truncate(d)]
              end
            end
            "#,
    );
}
use crate::tests::*;

#[test]
fn chr_tags_the_encoding_it_was_asked_for() {
    // `Integer#chr(enc)` used to build a BINARY string and hang the
    // encoding on it as a display label, so the byte it answered
    // could not be decoded as what it claimed to be: every one of
    // these was an `UndefinedConversionError` "from ASCII-8BIT"
    // (#1471).
    run_test_once(
        r#"
              %w[Windows-1252 IBM437 ISO-8859-1 ISO-8859-5 macRoman].map do |n|
                s = 0x8e.chr(n)
                [n, s.encoding.name, s.bytes, (s.encode("UTF-8").ord rescue $!.class.name)]
              end
            "#,
    );
}

#[test]
fn chr_encodes_a_code_point_as_rb_enc_uint_chr_does() {
    // The Unicode encodings encode a scalar (UTF-16 / UTF-32 units,
    // CESU-8's surrogate pair, UTF8-MAC's UTF-8 bytes); every other
    // encoding spells the code point's own bytes and accepts them
    // only when its walker reads them back as one character, so
    // the refusal is "invalid codepoint" — "out of char range" is
    // for a value wider than anything the encoding encodes, and
    // for a value past a byte when no encoding was named.
    run_test_once(
        r##"
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s, v.valid_encoding?] : v; rescue => err; [err.class, err.message]; end }
            r = []
            [["EUC-JP", [0x41, 0xA4A2, 0x8EB1, 0x8FA2AF, 0x80, 0xA4, 0x8E, 0x3042, 0xFF, 0x1000000, 0xFFFFFFFF]],
             ["Shift_JIS", [0x82A0, 0xB1, 0x80, 0xA0, 0x3042, 0x10000]], ["Windows-31J", [0x8740, 0x87]], ["MacJapanese", [0x82A0]],
             ["EUC-KR", [0xC7D1, 0xC7, 0x3042, 0x10000]], ["CP949", [0x8C63]], ["Big5", [0xA4A4, 0xA4]], ["Big5-HKSCS", [0xA4A4]], ["GBK", [0x8140, 0x3042]],
             ["GB18030", [0x81308130, 0xB0A1, 0x81, 0x8130, 0x3042, 0xFFFFFFFF]], ["EUC-TW", [0x8EA2A1A1, 0xC4A1, 0x8E, 0xFFFFFFFF]],
             ["stateless-ISO-2022-JP", [0x92A4A2, 0xA4A2]], ["Emacs-Mule", [0x41, 0x92A4A2, 0x9CF0A1A1, 0x92]],
             ["UTF-8", [0x41, 0xE9, 0x3042, 0x1F600, 0xD800, 0xDFFF, 0x10FFFF, 0x110000, 0xFFFFFFFE, 0xFFFFFFFF]],
             ["UTF8-MAC", [0x3042, 0xC3A9, 0xD800]], ["CESU-8", [0xC6, 0x3042, 0x1F600, 0xD800, 0x110000]],
             ["UTF-16LE", [0x41, 0x3042, 0x10000, 0xD800, 0x110000, 0xFFFFFFFF]], ["UTF-16BE", [0x41, 0x3042, 0x10000]],
             ["UTF-32BE", [0x41, 0x3042, 0xD800, 0x110000, 0x80000000, 0xFFFFFFFF]], ["UTF-32LE", [0x3042]],
             ["UTF-16", [0x41, 0xFF, 0x100]], ["ISO-2022-JP", [0x41, 0x80, 0x100, 0x3042]], ["UTF-7", [0x41, 0x100]],
             ["US-ASCII", [0x41, 0x80, 0x100]], ["BINARY", [0x80, 0x100]], ["ISO-8859-1", [0xE9, 0x100]], ["Windows-1252", [0x80, 0x100]], ["KOI8-R", [0xC1, 0x100]]].each do |enc, codes|
              codes.each { |c| r << [enc, c, x.() { c.chr(enc) }] }
            end
            r << x.() { 0x3042.chr(Encoding::EUC_JP) } << x.() { 65.chr(Encoding::EUC_JP) } << x.() { 65.chr("NOPE") } << x.() { 65.chr("UTF-8\0") } << x.() { 65.chr(1) }
            r << x.() { 65.chr } << x.() { 0x80.chr } << x.() { 0xFF.chr } << x.() { 0x100.chr } << x.() { -1.chr } << x.() { (2**64).chr } << x.() { (2**32).chr } << x.() { (2**32).chr("UTF-8") }
            r << x.() { Encoding.default_internal = "EUC-JP"; v = 0xA4A2.chr; Encoding.default_internal = nil; v } << x.() { Encoding.default_internal = "EUC-JP"; v = (0x3042.chr rescue [$!.class, $!.message]); Encoding.default_internal = nil; v }
            r << x.() { Encoding.default_internal = "UTF-8"; v = 0x3042.chr; Encoding.default_internal = nil; v } << x.() { Encoding.default_internal = "UTF-8"; v = 0x80.chr; Encoding.default_internal = nil; v }
            r
            "##,
    );
}

/// Regression test for `integer_tof`: when the to_f result aliases the
/// receiver slot (very common — e.g. `496.to_f` or chained
/// `v.x.to_f` where the bytecodegen reuses the slot), the inline
/// allocator used to discard the receiver's binding before reading it
/// and produced NaN.
///
/// Discovered while running the `khasinski/doom` Ruby port under
/// monoruby — the renderer's `draw_seg_range` does many
/// `seg_v1.x.to_f` / `seg_v1.y.to_f` calls and the chained form
/// returned NaN, corrupting all downstream wall-texture mapping.
#[test]
fn integer_tof_jit_inline_aliased_dst() {
    run_test(
        r##"
        class V
          attr_reader :x
          def initialize(x); @x = x; end
        end
        v = V.new(496)
        # Chained: `v.x.to_f`. bytecodegen tends to reuse the slot
        # receiving `v.x`'s return as the dst of `to_f`, so dst aliases recv.
        def chained(v); v.x.to_f; end
        # Literal Integer: same shape -- the LOAD_CONST result and the to_f
        # destination land in the same slot.
        def literal; 496.to_f; end
        # Warm the JIT, then check.
        3000.times { chained(v); literal }
        [chained(v), literal]
        "##,
    );
}

#[test]
fn inspect_is_alias_of_to_s() {
    // ruby/spec core/integer/inspect_spec.rb: inspect is an alias of to_s
    // (same method entry / FuncId).
    run_test("Integer.instance_method(:inspect) == Integer.instance_method(:to_s)");
}

#[test]
fn times() {
    run_tests(&[
        r##"
        a = 0
        5.times do |z|
          b = 0
          7.times do |y|
            10.times do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        a
        "##,
        r##"
        a = 0
        x = 0.step(10, 2) do |z|
          b = 0
          3.step(12, 3) do |y|
            5.step(25, 5) do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        [a, x]
        "##,
        // `Numeric#step` without a block returns an
        // ArithmeticSequence when step is numeric (mirroring
        // CRuby and `Range#step`). Non-numeric step keeps the
        // plain-Enumerator contract — ArgumentError is raised
        // lazily on iteration / `.size`. Direction mismatch
        // returns size 0 (CRuby compatibility).
        "1.step(10).class.name",
        "1.step(10, 2).class.name",
        "1.step(10).is_a?(Enumerator::ArithmeticSequence)",
        "1.0.step(10.0, 0.5).class.name",
        "a = 1.step(10, 2); [a.begin, a.end, a.step]",
        "1.step(10, 2).to_a",
        "1.step(0, 1).size",
        "1.step(0, 1).to_a",
        r##"1.step(10, "foo").class.name"##,
        r##"
        a = 0
        x = 0.upto(10) do |z|
          b = 0
          13.step(12) do |y|
            15.step(25) do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        [a, x]
        "##,
        r##"
        res = 0
        10.upto(8) do |z|
          res += z
        end
        res
        "##,
        r##"
        a = 0
        x = 10.downto(0) do |z|
          b = 0
          13.step(12) do |y|
            15.step(25) do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        [a, x]
        "##,
        r##"
        res = 0
        8.downto(10) do |z|
          res += z
        end
        res
        "##,
    ]);
}

#[test]
fn succ() {
    run_test("253.succ.succ.succ");
    run_test_with_prelude("$a.succ.succ.succ", "$a = 100");
}

#[test]
fn nonzero_uses_numeric_and_observes_override_after_warmup() {
    run_test_once(
        r#"
        def nz(i) = i.nonzero?
        160.times { |i| nz(i % 3) }
        values = [nz(0), nz(-1), nz(2**76), nz(-(2**76))]
        m = 0.method(:nonzero?)
        class Integer
          def zero? = self == 9
        end
        [values, m.owner, m.arity, m.parameters, m.source_location.nil?,
         nz(9), nz(0), nz(2**76), m.call]
        "#,
    );
}

#[test]
fn to_f() {
    run_tests(&[
        "253.to_f",
        "-25253.to_f",
        "0.to_f",
        "253.to_i",
        "-25253.to_i",
        "8364942539529902342420345356709767546464574458647864843346254643534645647575786.to_i",
        "253.nonzero?",
        "0.nonzero?",
        "253.zero?",
        "0.zero?",
        "999999999999999999999999999999999[-100]",
        "999999999999999999999999999999999[0]",
        "999999999999999999999999999999999[47]",
        "999999999999999999999999999999999[48]",
        "999999999999999999999999999999999[82]",
        "999999999999999999999999999999999[85]",
        "999999999999999999999999999999999[86]",
        "999999999999999999999999999999999[999999999999999999999999999999999]",
        "27[-2]",
        "27[0]",
        "27[2]",
        "27[200]",
        "27[2000000000000000000000000000000000000000000]",
        // Integer#[Range]
        "0b11110000[4..6]",
        "0b11110000[4...7]",
        "0b11110000[-4..6]",
        "0b11110000[-4..-6]",
        "0b11110000[4..-6]",
        "0b11110000[6..4]",
        "0b11110000[7...4]",
        "0b11110000[6..-4]",
        "0b11110000[-6..-4]",
        "0b11110000[-6..4]",
        "0xFF[0..3]",
        "0xFF[4..7]",
        "255[0..7]",
        "0b11110000[0..3]",
        "123[0..0]",
        "123[0...0]",
        "999999999999999999999999999999999[0..31]",
        "999999999999999999999999999999999[-10..31]",
        "999999999999999999999999999999999[-10..-31]",
        "999999999999999999999999999999999[0..-31]",
        "999999999999999999999999999999999[32..63]",
        "999999999999999999999999999999999[63..32]",
        "999999999999999999999999999999999[63..-32]",
        "999999999999999999999999999999999[-63..-32]",
        "999999999999999999999999999999999[-63..32]",
        "999999999999999999999999999999999[64..95]",
        // Negative self (Fixnum)
        "-1[0..7]",
        "-1[0..63]",
        "-1[0...64]",
        "-1[4..7]",
        "-1[-4..7]",
        "-1[-4..-6]",
        "-1[4..-6]",
        "-256[0..7]",
        "-256[8..15]",
        "-256[-4..11]",
        "-127[0..7]",
        "-127[4..11]",
        "-127[0..0]",
        "-127[0...0]",
        "-2[0..63]",
        "-2[63..32]",
        // Negative self (BigInt)
        "-999999999999999999999999999999999[0..31]",
        "-999999999999999999999999999999999[32..63]",
        "-999999999999999999999999999999999[64..95]",
        "-999999999999999999999999999999999[-10..31]",
        "-999999999999999999999999999999999[-10..-31]",
        "-999999999999999999999999999999999[63..32]",
        "-999999999999999999999999999999999[-63..32]",
        "100.even?",
        "-100.even?",
        "10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.even?",
        "-10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.even?",
        "100.odd?",
        "-100.odd?",
        "10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.odd?",
        "-10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.odd?",
    ]);
}

#[test]
fn to_f_2() {
    run_tests(&[
        "100.send(:==, 100)",
        "100.send(:!=, 100)",
        "100.send(:>=, 100)",
        "100.send(:<=, 100)",
        "100.==(100)",
        "100.==(50)",
        "100.==(100.0)",
        r#"100.==("100")"#,
        "100.!=(100)",
        "100.!=(50)",
        "100.!=(100.0)",
        r#"100.!=("100")"#,
    ]);
}

#[test]
fn bignum_digits() {
    // Fixnum and Bignum receivers in radixes up to 256 (one pass), past
    // 256 and a Bignum radix (division), against CRuby.
    run_test(
        r#"
        xs = [7, 2**62 - 1, 2**64, 2**256 - 1, 3**200, 10**50]
        bs = [2, 3, 10, 16, 36, 255, 256, 257, 1000, 2**40, 2**64, 2**70 + 1]
        xs.flat_map { |x| bs.map { |b| x.digits(b) } }
        "#,
    );
    run_test("(2**256 - 1).digits(256).sum + (3**300).digits.size");
}

#[test]
fn digits() {
    run_tests(&[
        "100.digits",
        "100.digits(10)",
        "100.digits(16)",
        "100.digits(16.5)",
        "class C; def to_int; 10; end; end; 100.digits(C.new)",
    ]);
    run_test_error("(-100).digits(16)");
    run_test_error("-100.digits(16)");
    run_test_error("100.digits(-16)");
    run_test_error("100.digits(0)");
    run_test_error("100.digits(1)");
}

#[test]
fn integer_abs() {
    run_tests(&[
        "42.abs",
        "(-42).abs",
        "0.abs",
        "42.magnitude",
        "(-42).magnitude",
        "42.negative?",
        "(-42).negative?",
        "0.negative?",
        "42.positive?",
        "(-42).positive?",
        "0.positive?",
        "42.integer?",
        "0.integer?",
        "42.ord",
        "0.ord",
        "42.ceil",
        "42.ceil(0)",
        "42.ceil(-1)",
        "45.ceil(-1)",
        "(-42).ceil(-1)",
        "123.ceil(-2)",
        "42.round",
        "42.round(0)",
        "42.round(-1)",
        "45.round(-1)",
        "(-42).round(-1)",
        "15.round(-1)",
        "25.round(-1)",
        "35.round(-1)",
        "42.truncate",
        "42.truncate(0)",
        "42.truncate(-1)",
        "(-42).truncate(-1)",
        "123.truncate(-2)",
        "42.next",
        "(-1).next",
        "42.pred",
        "0.pred",
        "5.remainder(3)",
        "(-5).remainder(3)",
        "5.remainder(-3)",
        "(-5).remainder(-3)",
        "1.fdiv(2)",
        "(-1).fdiv(2)",
        "1.fdiv(2.0)",
        "12.gcd(8)",
        "12.gcd(-8)",
        "(-12).gcd(8)",
        "0.gcd(5)",
        "5.gcd(0)",
        "12.lcm(8)",
        "12.lcm(-8)",
        "0.lcm(5)",
        "12.gcdlcm(8)",
        "2.pow(10)",
        "2.pow(10, 1000)",
        "2.pow(0)",
        "0b1010.allbits?(0b1010)",
        "0b1010.allbits?(0b1000)",
        "0b1010.allbits?(0b1011)",
        "0b1010.anybits?(0b0001)",
        "0b1010.anybits?(0b1001)",
        "0b1010.nobits?(0b0101)",
        "0b1010.nobits?(0b0001)",
        "0.bit_length",
        "1.bit_length",
        "255.bit_length",
        "256.bit_length",
        "(-1).bit_length",
        "(-256).bit_length",
        "(-257).bit_length",
        "(2**100).bit_length",
        "(-(2**100)).bit_length",
        "1.coerce(2)",
        "1.coerce(2.5)",
        "42.numerator",
        "42.denominator",
        "0.numerator",
        "0.denominator",
        "Integer.sqrt(0)",
    ]);
}

#[test]
fn integer_abs_2() {
    run_tests(&[
        "Integer.sqrt(1)",
        "Integer.sqrt(4)",
        "Integer.sqrt(9)",
        "Integer.sqrt(10)",
        "Integer.sqrt(100)",
        "Integer.try_convert(1)",
        "Integer.try_convert(nil)",
        r#"Integer.try_convert("1")"#,
        "42.positive?",
        "(-42).positive?",
        "0.positive?",
        "42.negative?",
        "(-42).negative?",
        "0.negative?",
    ]);
}

#[test]
fn bop_redefinition() {
    // Redefining Integer#+ must not crash, and once the redefinition
    // is removed `1 + 2` has no `+` to fall back on — Numeric defines
    // no arithmetic operators (issue #716) — so it raises
    // NoMethodError, matching CRuby (`[3, -1, :nme]`). `run_test_once`
    // (single run) because the script permanently removes Integer#+.
    run_test_once(
        r##"
            res = []
            res << (1 + 2)
            class Integer
              def +(other)
                self - other
              end
            end
            res << (1 + 2)
            class Integer
              remove_method :+
            end
            begin
              res << (1 + 2)
            rescue NoMethodError
              res << :nme
            end
            res
            "##,
    );
}

#[test]
fn integer_to_r() {
    run_tests(&["3.respond_to?(:to_r)", "3.respond_to?(:rationalize)"]);
}

#[test]
fn bitwise_type_error() {
    // Non-integer arguments raise TypeError
    run_test_error("5 | 'a'");
    run_test_error("5 & 'a'");
    run_test_error("5 ^ 'a'");
    run_test_error("5 | 1.5");
    run_test_error("5 & nil");
}

#[test]
fn to_s_with_base() {
    run_tests(&[
        "255.to_s(16)",
        "(-255).to_s(16)",
        "10.to_s(2)",
        "0.to_s(16)",
        "123.to_s",
        "255.to_s(36)",
        "65.chr",
        "97.chr",
        "42[0, 3]",
        "0b11010[1, 3]",
        "255[4, 4]",
        "(2**64).eql?(2**64)",
        "1.eql?(1)",
        "1.eql?(1.0)",
        "(2**64).eql?(2**64 + 1)",
    ]);
}

#[test]
fn bignum_to_s_with_base() {
    // Every radix, both signs, power-of-two and other bases, and values
    // just past the Fixnum range and past one bignum digit.
    run_test(
        r#"
        xs = [2**62, -(2**62), 2**64 - 1, 2**64, -(2**64), 3**100, -(7**77), 2**256 - 1, (2**257) | 1, 10**40]
        (2..36).flat_map { |b| xs.map { |x| x.to_s(b) } }
        "#,
    );
    run_test("(2**64).to_s(2).count('1') + ((2**257) - 1).to_s(2).count('1')");
    run_test("[(-(2**62) - 1).to_s(2), (2**62 - 1).to_s(36), (-(2**62)).to_s(16)]");
}

#[test]
fn pow_bignum_exponent() {
    run_tests(&["1 ** (2**100)", "(-1) ** (2**100)", "(-1) ** (2**100 + 1)"]);
    run_test_error("2 ** (2**100)");
}

#[test]
fn shift_to_int() {
    run_test_with_prelude(
        "[8 << Foo.new, 8 >> Foo.new]",
        r#"
            class Foo; def to_int; 2; end; end
        "#,
    );
}

#[test]
fn bitwise_float_typeerror() {
    run_test_error("1 & 3.0");
    run_test_error("1 | 3.0");
    run_test_error("1 ^ 3.0");
}

#[test]
fn fdiv_fixnum() {
    run_tests(&["100.fdiv(3)", "10.fdiv(2)"]);
}

#[test]
fn divmod_nan() {
    run_test_error("1.divmod(Float::NAN)");
}

#[test]
fn div_coerce() {
    run_tests(&["10 / 3.0", "10 / 2.5"]);
}

#[test]
fn modulo_float_zero() {
    run_test_error("10 % 0.0");
}

#[test]
fn eq_reverse_dispatch() {
    run_test_with_prelude(
        "[42 == Foo.new, 42 === Foo.new, (2**64) == Foo.new, 42 == 99]",
        r#"
            class Foo; def ==(other); other == 42; end; end
            "#,
    );
}

#[test]
fn integer_dup() {
    run_tests(&["42.dup", "42.dup.equal?(42)", "a = 2**100; a.dup.equal?(a)"]);
}

#[test]
fn integer_round_errors() {
    run_test_error("42.round(Float::INFINITY)");
    run_test_error("42.round(Float::NAN)");
    run_test_error("42.round('string')");
}

#[test]
fn integer_floor_errors() {
    run_test_error("42.floor(Float::INFINITY)");
    run_test_error("42.floor(Float::NAN)");
    run_test_error("42.floor('string')");
}

#[test]
fn integer_ceil_errors() {
    run_test_error("42.ceil(Float::INFINITY)");
    run_test_error("42.ceil(Float::NAN)");
    run_test_error("42.ceil('string')");
}

#[test]
fn integer_truncate_errors() {
    run_test_error("42.truncate(Float::INFINITY)");
    run_test_error("42.truncate(Float::NAN)");
    run_test_error("42.truncate('string')");
}

#[test]
fn integer_round_float_ndigits() {
    run_tests(&["42.round(1.5)", "42.round(-1.5)"]);
}

#[test]
fn integer_coerce_extended() {
    run_test_error(r#"1.coerce("")"#);
    run_test_with_prelude(
        "1.coerce(Foo.new)",
        r#"
            class Foo; def to_f; 99.5; end; end
        "#,
    );
}

#[test]
fn integer_chr_utf8() {
    run_tests(&[
        r#"256.chr("UTF-8")"#,
        r#"900.chr("UTF-8").bytes"#,
        r#"128.chr("UTF-8").bytes"#,
        r#"0x0100.chr(Encoding::UTF_8).bytes.to_a"#,
        r#"0x3000.chr(Encoding::UTF_8).bytes.to_a"#,
        r#"0x0080.chr(Encoding::UTF_8).bytes.to_a"#,
        r#"0x00FF.chr(Encoding::UTF_8).bytes.to_a"#,
        r#"0x0100.chr(Encoding::UTF_8).encoding.to_s"#,
    ]);
    run_test_error(r#"(-1).chr"#);
    // Surrogates should raise RangeError
    run_test_error(r#"0xD800.chr("UTF-8")"#);
    run_test_error(r#"0xDFFF.chr("UTF-8")"#);
    run_test_error(r#"2206368128.chr(Encoding::UTF_8)"#);
}

#[test]
fn integer_index_negative() {
    run_tests(&["0b11010[-2, 3]", "0b11010[1, 3]"]);
}

/// `Integer#[nth]` with a *variable* `nth` is JIT-inlined by
/// `integer_index`'s register-shift path (`gen_bit_index_var`):
/// positive, negative and past-the-fixnum positions, a negative
/// receiver (sign replication), a Bignum receiver (stays on the
/// generic path via the receiver guard) and a Bignum index (fixnum
/// guard deopts to the exact C implementation).
#[test]
fn integer_index_variable() {
    run_test(
        r#"
        res = []
        n = 0b1011010
        m = -6
        big = 1 << 70
        40.times do |i|
          idx = i - 3
          res << n[idx] << m[idx] << big[idx]
        end
        res << n[10_000_000_000] << m[10_000_000_000] << n[1 << 70]
        res
        "#,
    );
}

/// Predicate branch fusion: `if a.even?` / `unless` / a `while`
/// condition compile to a single test-and-branch with no boolean
/// materialized (the optimizable CondBr the new bytecodegen arm
/// marks, taken by the predicate generators). Pins both branch
/// polarities, loop conditions, the fallback for a call with no
/// predicate generator, and the value context staying intact.
#[test]
fn integer_pred_branch_fusion() {
    run_test(
        r#"
        acc = 0
        40.times do |i|
          acc += 1 if i.even?
          acc += 2 if i.odd?
          acc += 4 if (i - 20).zero?
          acc += 8 unless i.even?
          j = i % 5
          while j.odd?
            j -= 1
            acc += 16
          end
        end
        acc2 = 0
        40.times { |i| acc2 += 1 if [i].include?(i) }
        flags = 0
        40.times { |i| f = i.even?; flags += 1 if f }
        sn = 0
        maybe = [nil, { a: 1 }]
        40.times { |i| h = maybe[i % 2]; sn += 1 if h&.key?(:a) }
        [acc, acc2, flags, sn]
        "#,
    );
}

/// A predicate condition dispatched over several receiver classes
/// branches at the end of every arm: the Integer arm on the condition
/// flags its bit test left, a user-defined `even?` on the truthiness of
/// whatever it returned. Before, the arm that took the fused branch was
/// the only one that branched, and every other arm's result was never
/// tested (`Foo.new(false).even?` took the `then` side).
#[test]
fn predicate_branch_per_dispatch_arm() {
    run_test(
        r#"
        class PredFoo
          def initialize(v) = @v = v
          def even? = @v
          def zero? = @v
          def nil? = @v
        end
        def pe(x) = (if x.even? then 1 else 2 end)
        def pz(x) = (unless x.zero? then 1 else 2 end)
        def pn(x) = (x.nil? ? 1 : 2)
        vals = [2, 3, PredFoo.new(false), 0, PredFoo.new(true), PredFoo.new(nil), PredFoo.new(0), nil]
        res = []
        200.times do |i|
          v = vals[i % vals.size]
          res << [(pe(v) rescue :e), (pz(v) rescue :e), pn(v)]
        end
        res
        "#,
    );
}

/// `if x.nil?` answers in the condition flags (`cmp` against nil's
/// encoding) when the receiver's nil-ness is not known statically,
/// alone and inside `&&` / `||` chains and loop conditions.
#[test]
fn nil_p_branch_flags() {
    run_test(
        r#"
        vals = [nil, 1, "a", nil, :s, 2.5, [], false]
        acc = []
        40.times do |i|
          v = vals[i % vals.size]
          w = vals[(i + 3) % vals.size]
          acc << (v.nil? ? 1 : 2)
          acc << (unless v.nil? then 3 else 4 end)
          acc << (v.nil? && w.nil? ? 5 : 6)
          acc << (v.nil? || !w.nil? ? 7 : 8)
          n = 0
          n += 1 until (i + n) % 3 == 0 || v.nil?
          acc << n
        end
        acc
        "#,
    );
}

/// `Integer#even?` / `#odd?` / `#zero?` are JIT-inlined to a few
/// branchless instructions on the tagged word; the sums pin the
/// answers across the JIT threshold, including negative receivers.
#[test]
fn integer_pred_inline() {
    run_test(
        r#"
        res = 0
        40.times do |i|
          j = i - 20
          res += 1 if j.even?
          res += 2 if j.odd?
          res += 4 if j.zero?
          res += 8 if (j * 2).even?
        end
        [res, 0.zero?, 1.zero?, (-3).odd?, (-4).even?]
        "#,
    );
}

/// `Integer#[nth]` with a literal `nth` is JIT-inlined by `integer_index`
/// down to `gen_bit_index_imm`'s shift/and/or triple. Covers the emitted
/// form, the two folds (negative `nth`, and a literal receiver as well),
/// the `nth >= 63` clamp, and every shape that has to stay on the generic
/// `index` builtin — a non-literal `nth`, the `self[nth, len]` form and a
/// splat call site. A Bignum receiver fails the call site's
/// `INTEGER_CLASS` guard (which the inline path relies on to prove
/// Fixnum) and must leave JIT'd code.
#[test]
fn integer_index_jit_inline() {
    run_test(
        r##"
        def bits(n) = [n[0], n[1], n[5], n[62], n[63], n[64], n[100], n[-1], n[-70]]
        # Both operands literal: folded away at compile time.
        def folded = [0b1011010[0], 0b1011010[1], 0b1011010[3], (-1)[70], (-8)[2], 5[-1]]
        # `nth` is not a literal -> the generic `Integer#[]`.
        def var(n, i) = n[i]
        # `self[nth, len]` is a different form -> generic too.
        def two(n) = n[1, 3]
        # A splat call site is not `simple`.
        def splat(n, a) = n[*a]
        50.times { bits(0); folded; var(0, 1); two(0); splat(0, [1]) }
        res = []
        [0, 1, -1, 255, -256, 4611686018427387903, -4611686018427387904,
         2 ** 100, -(2 ** 100)].each do |n|
          res << bits(n) << var(n, 3) << two(n) << splat(n, [4])
        end
        res << folded
        res
        "##,
    );
}

/// `n[lo..hi]` with a literal fixnum range is a shift and a mask in
/// JIT code; any other range shape keeps calling `Integer#[]`.
#[test]
fn integer_index_range_literal_jit_inline() {
    run_test(
        r##"
        def bits(n) = [n[4..6], n[0..2], n[0...3], n[1..1], n[62..62], n[2..31], n[3...3], n[5..2]]
        # Not inlined: open-ended, negative, too wide, too high.
        def other(n) = [n[3..], n[-2..1], n[0..40], n[63..64], n[1..-1]]
        50.times { bits(0); other(0) }
        res = []
        [0, 1, 0x7f, 0xff, -1, -0x55, 12345, 4611686018427387903,
         -4611686018427387904, 2 ** 100, -(2 ** 100)].each do |n|
          res << bits(n) << other(n)
        end
        res
        "##,
    );
}

#[test]
fn integer_index_endless_range() {
    run_tests(&[
        "0b11010[1..]",
        "255[4..]",
        "255[70..]",
        "255[-2..]",
        "123456789123456789123456789123456789123456789[70..]",
        "123456789123456789123456789123456789123456789[-3..]",
    ]);
    run_test_error("255[Float::NAN..]");
    run_test_error("255[Float::INFINITY..]");
    run_test_error("255[Float::-INFINITY..]");
    run_test_error("255[..4]");
    run_test_error("255[..70]");
    run_test("255[..-2]");
    run_test_error("123456789123456789123456789123456789123456789[..70]");
    run_test("123456789123456789123456789123456789123456789[..-3]");
}

#[test]
fn integer_round_half() {
    run_tests(&[
        "25.round(-1, half: :up)",
        "25.round(-1, half: :down)",
        "25.round(-1, half: :even)",
        "15.round(-1, half: :even)",
    ]);
}

#[test]
fn integer_allbits_typeerror() {
    run_test_error(r#"42.allbits?("foo")"#);
    run_test_error(r#"42.anybits?("foo")"#);
    run_test_error(r#"42.nobits?("foo")"#);
}

#[test]
fn integer() {
    run_tests(&["(-(2**64)).abs", "(2**64).abs", "(-42).abs", "-(2**62)"]);
}

#[test]
fn integer_div() {
    run_tests(&[
        "7.div(3)",
        "(-7).div(3)",
        "7.div(-3)",
        "7.div(3.0)",
        "5.div(Rational(3))",
    ]);
    run_test_error("7.div(0)");
    run_test_error("7.div(0.0)");
}

#[test]
fn integer_ceildiv() {
    run_tests(&["7.ceildiv(3)", "(-7).ceildiv(3)", "7.ceildiv(-3)"]);
    run_test_error("7.ceildiv(0)");
}

#[test]
fn pow_zero_neg() {
    run_test_error("0 ** -1");
    run_test_error("0 ** -2");
}

#[test]
fn pow_negative_base_float_exp() {
    run_tests(&[
        // (-1) ** 0.5 should return Complex in CRuby
        "((-1) ** 0.5).class",
        // `p ~x` / `foo ~x` — `~` is only ever a unary operator, so it
        // must begin an argument in a parenless method call (matches
        // CRuby's `p ~5 == -6`).
        "p ~5",
        "p ~5 + 3",
        "a = 10; p ~a",
        "a = 10; b = 20; p ~a + b",
        r#"
            def foo(x); x; end
            foo ~5
            "#,
        // `x ** -expr` where expr is a method call / identifier must parse
        // as `x ** (-expr)` (right-associative and tighter than outer `-`).
        r#"
            def three; 3; end
            2 ** -three
            "#,
        // Double negation: `2 ** --3`.
        "2 ** --3",
        // `-x ** y` keeps the `-` outside (unary minus binds looser than **).
        "-3 ** 4",
        // Right-associative: `2 ** -3 ** 2` == `2 ** -(3 ** 2)`.
        "2 ** -3 ** 2",
        // Negation of a BigInt expression as RHS.
        r#"
            big = 10 ** 20
            (Rational(1) ** -big).to_s
            "#,
        "(2**64).size",
        "(2**63).size",
    ]);
}

#[test]
fn integer_cmp_coerce() {
    run_test_with_prelude(
        "[1 <=> Foo.new, 100 <=> Foo.new]",
        r#"
            class Foo
              def coerce(other)
                [other.to_f, 42.0]
              end
            end
        "#,
    );
}

#[test]
fn downto_upto_bad_arg() {
    run_test_error(r#"1.upto("foo") {}"#);
    run_test_error(r#"1.downto("foo") {}"#);
}

#[test]
fn fdiv_large_bigint() {
    run_tests(&["(10**200).fdiv(10**199)", "(10**200).fdiv(3 * 10**199)"]);
}

#[test]
fn integer_sqrt_newton() {
    run_tests(&["Integer.sqrt(0)", "Integer.sqrt(1)", "Integer.sqrt(100)"]);
    run_test_error("Integer.sqrt(-1)");
    run_test_error(r#"Integer.sqrt("foo")"#);
}

#[test]
fn round_negative_precision() {
    run_tests(&[
        "249.round(-2)",
        "(-249).round(-2)",
        "150.round(-2)",
        "(-130).floor(-1)",
        "(-131).floor(-1)",
        "Integer.include?(Comparable)",
        "Integer.include?(Enumerable)",
    ]);
}

#[test]
fn rational_pow_zero_base() {
    run_test_error("Rational(0, 1) ** -1");
    run_test_error("Rational(0, 1) ** Rational(-1, 1)");
}

#[test]
fn integer_coerce_reject_types() {
    run_test_error("1.coerce(nil)");
    run_test_error("1.coerce(true)");
    run_test_error("1.coerce(false)");
    run_test_error("1.coerce(:sym)");
}

#[test]
fn integer_2() {
    run_tests(&[
        "res = []; 1.upto(3.5) {|i| res << i}; res",
        "res = []; 5.downto(2.5) {|i| res << i}; res",
        "42.to_s.encoding.to_s",
        "255.to_s(16).encoding.to_s",
    ]);
}

#[test]
fn integer_chr_ascii() {
    run_tests(&[
        "65.chr",
        r#"65.chr("US-ASCII")"#,
        "65.chr.encoding.to_s",
        "200.chr.encoding.to_s",
        r#"0.chr(Encoding::BINARY).encoding.to_s"#,
        r#"255.chr(Encoding::BINARY).bytes.to_a"#,
    ]);
    run_test_error(r#"128.chr("US-ASCII")"#);
    run_test_error(r#"256.chr(Encoding::BINARY)"#);
    run_test_error(r#"256.chr"#);
    run_test_error("(-1).chr(Encoding::US_ASCII)");
}

#[test]
fn integer_chr_encoding_arg() {
    // String encoding argument
    run_tests(&[
        r#"0x0045.chr("utf-8").bytes.to_a"#,
        r#"0x0045.chr("UTF-8").bytes.to_a"#,
        r#"0x0045.chr("Utf-8").bytes.to_a"#,
        r#"0x0045.chr("utf-8").encoding.to_s"#,
        // Shift_JIS mock encoding
        r#"0x0000.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
        r#"0x007F.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
        r#"0x00A1.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
        r#"0x00DF.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
        r#"0x8140.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
        r#"0xFC4B.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
        // Encoding name comparison skipped — monoruby uses "SHIFT-JIS" vs CRuby "Shift_JIS"
    ]);
    // Invalid codepoints
    run_test_error(r#"0x80.chr("US-ASCII")"#);
    run_test_error(r#"0x0100.chr("BINARY")"#);
    run_test_error(r#"0x80.chr("SHIFT_JIS")"#);
    run_test_error(r#"0xE0.chr("SHIFT_JIS")"#);
    // Bignum always out of range
    run_test_error("(2**100).chr");
}

#[test]
fn integer_chr_default_internal() {
    // default_internal = nil: >255 should raise
    run_test("Encoding.default_internal");
    run_test_error("256.chr");
    // default_internal = UTF-8: >255 uses UTF-8
    run_tests(&[
        r#"
            Encoding.default_internal = Encoding::UTF_8
            res = 0x3000.chr.bytes.to_a
            Encoding.default_internal = nil
            res
        "#,
        r#"
            Encoding.default_internal = Encoding::UTF_8
            res = 0x3000.chr.encoding.to_s
            Encoding.default_internal = nil
            res
        "#,
        // 0-127 always US-ASCII regardless of default_internal
        r#"
            Encoding.default_internal = Encoding::UTF_8
            res = 65.chr.encoding.to_s
            Encoding.default_internal = nil
            res
        "#,
    ]);
}

#[test]
fn pow_modular_sign() {
    run_tests(&[
        "(-2).pow(3, 12)",
        "2.pow(3, 12)",
        "2.pow(3, -12)",
        "(-2).pow(3, -12)",
        "(-7).pow(3, 19)",
        "Integer.try_convert(1)",
        "Integer.try_convert(1.0)",
        "Integer.try_convert(nil)",
        // ndigits >= 0 returns self
        "15.floor",
        "15.ceil",
        "15.truncate",
        "15.round",
        "15.floor(2)",
        "15.ceil(2)",
        // negative ndigits
        "15.floor(-1)",
        "(-15).floor(-1)",
        "15.ceil(-1)",
        "(-15).ceil(-1)",
        "15.truncate(-1)",
        "(-15).truncate(-1)",
        "15.round(-1)",
        "(-15).round(-1)",
        // round with half: keyword
        "25.round(-1, half: :up)",
        "25.round(-1, half: :down)",
        "25.round(-1, half: :even)",
        "35.round(-1, half: :even)",
        "(-25).round(-1, half: :up)",
        "(-25).round(-1, half: :down)",
        "(-25).round(-1, half: :even)",
        // larger ndigits
        "1234567.floor(-3)",
        "1234567.ceil(-3)",
        "1234567.truncate(-3)",
        "1234567.round(-3)",
        // bignum
        "(10**20 + 555).round(-1)",
        "(10**20 + 555).floor(-1)",
    ]);
}

#[test]
fn try_convert_error_message() {
    run_test_error(r#"class C; def to_int; "str"; end; end; Integer.try_convert(C.new)"#);
}

#[test]
fn upto_downto_pure_ruby_semantics() {
    // The pure-Ruby implementation must keep every edge CRuby has:
    // Float limits, empty spans, self return, comparison failures
    // (message included), enumerator size behaviour, the
    // Fixnum->Bignum crossing, and allocation-free block calls.
    run_test_once(
        r#"
            r = []
            r << 1.upto(3).to_a
            r << 5.downto(3).to_a
            r << 1.upto(2.5).to_a
            r << 5.downto(2.5).to_a
            r << 3.upto(1).to_a
            r << 1.downto(3).to_a
            r << (1.upto(3) { }).equal?(1)
            r << (5.downto(3) { }).equal?(5)
            r << (begin; 1.upto("x") { }; rescue ArgumentError => e; e.message; end)
            r << (begin; 1.downto("x") { }; rescue ArgumentError => e; e.message; end)
            r << 1.upto(5).size
            r << 5.downto(1).size
            r << 1.upto(3).inspect.include?("upto")
            big = 2**62
            r << (big - 1).upto(big + 1).to_a.size
            r << (big + 1).downto(big - 1).to_a.size
            r << 1.upto(3).each_slice(2).to_a
            r
            "#,
    );
    // A short span with a block allocates nothing (the old wrapper
    // materialized one Proc per call through its `&block`).
    run_test_no_result_check(
        r#"
            3.upto(9) { }   # warm caches
            before = GC.stat[:total_allocated_objects]
            1000.times { 3.upto(9) { } }
            allocs = GC.stat[:total_allocated_objects] - before
            raise "upto allocates: #{allocs}" if allocs > 50
            :ok
            "#,
    );
}

#[test]
fn upto_with_float() {
    run_tests(&[
        "res = []; 9.upto(13) {|i| res << i}; res",
        "res = []; (-5).upto(-1.3) {|i| res << i}; res",
        "res = []; 1.upto(3.9) {|i| res << i}; res",
        "res = []; 1.upto(3.0) {|i| res << i}; res",
        "(-5).upto(-1.3).to_a",
    ]);
}

#[test]
fn upto_downto_non_numeric_size() {
    run_test_error(r#"1.upto("a").size"#);
    run_test_error(r#"1.downto("a").size"#);
}

#[test]
fn round_range_error() {
    run_test_error("42.round(1 << 31)");
    run_test_error("42.round(-(1 << 31) - 1)");
}

#[test]
fn integer_3() {
    run_tests(&[
        "8 >> 1",
        "-8 >> 1",
        "256 >> 4",
        "1 >> 100",
        // BigInt
        "(10**20) >> 10",
        "(10**20) >> 0",
        // negative constant rhs (>> -k == << k)
        "a = 1; a >> -3",
        "a = 5; a >> -10",
        "a = -1; a >> -3",
        // large negative rhs (overflow → deopt to BigInt)
        "a = 0; a >> -100",
        "a = 1; a >> -100",
        // large positive rhs
        "a = 100; a >> 64",
        "a = 100; a >> 100",
        "a = -1; a >> 64",
        "a = -1; a >> 100",
        // zero lhs
        "a = 0; a >> 10",
        "a = 0; a >> -10",
        "1 << 10",
        "-1 << 10",
        // BigInt shift
        "(10**20) << 10",
        // negative constant rhs (<< -k == >> k)
        "a = 256; a << -4",
        "a = -256; a << -4",
        "a = 1; a << -100",
        "a = -1; a << -100",
        // large positive rhs (overflow → deopt to BigInt)
        "a = 0; a << 100",
        "a = 1; a << 100",
        // large negative rhs
        "a = 100; a << -64",
        "a = 100; a << -100",
        "a = -1; a << -64",
        "a = -1; a << -100",
        // zero lhs
        "a = 0; a << 10",
        "a = 0; a << -10",
    ]);
}

#[test]
fn integer_shift_constant_folding() {
    // Both operands are literals: should be constant-folded at JIT time.
    // Wrap in a method (via prelude) so the call is JIT'd; defining the
    // method inside `run_test` would deopt the JIT every iteration.
    let prelude = "
            def shr_a; 8 >> 1; end
            def shr_b; 8 >> 0; end
            def shr_c; -8 >> 2; end
            def shr_d; 1 >> 64; end
            def shr_e; -1 >> 64; end
            def shr_f; 1 >> 100; end
            def shr_g; -1 >> 100; end
            def shr_h; 1 >> -3; end
            def shr_i; 0 >> -100; end
            def shl_a; 1 << 10; end
            def shl_b; -1 << 10; end
            def shl_c; 0 << 100; end
            def shl_d; 256 << -4; end
            def shl_e; -256 << -4; end
            def shl_f; 1 << -100; end
            def shl_g; -1 << -100; end
            def shl_h; 1 << 62; end
            def shl_i; 1 << 100; end
            # Regression (#687): the fold guard used `checked_shl`, which only
            # catches a shift amount >= 64, so a value overflow wrapped into a
            # bogus fixnum instead of promoting to Bignum.
            def shl_ov_a; 3 << 62; end
            def shl_ov_b; 4 << 62; end
            def shl_ov_c; 5 << 62; end
            def shl_ov_d; 7 << 62; end
            def shl_ov_e; -5 << 62; end
            def shl_ov_f; -256 << 62; end
            def shl_ov_g; 16 << 60; end
            def shl_ov_h; 8 << 61; end
            def shl_ov_i; 123456789 << 40; end
        ";
    run_test_with_prelude(
        "[shr_a, shr_b, shr_c, shr_d, shr_e, shr_f, shr_g, shr_h, shr_i,
              shl_a, shl_b, shl_c, shl_d, shl_e, shl_f, shl_g, shl_h, shl_i,
              shl_ov_a, shl_ov_b, shl_ov_c, shl_ov_d, shl_ov_e, shl_ov_f,
              shl_ov_g, shl_ov_h, shl_ov_i]",
        prelude,
    );
}

#[test]
fn inline_bignum_arithmetic_matrix() {
    // Bignums up to 128 bits are held inline (`rvalue::BignumInner`) and
    // the operators compute on the `i128`; the matrix crosses the
    // boundaries — fixnum / 64-bit / 127-bit / beyond — so each operator
    // is seen on both sides of every representation change. `0 | x`
    // forces the runtime helpers rather than constant folding.
    run_test(
        r#"
            vs = [0, 1, -1, 7, 2**62 - 1, -(2**62), 2**62, -(2**62) - 1,
                  2**63 - 1, 2**63, 2**64 - 1, 2**64, 0xcbf29ce484222325,
                  2**126, 2**127 - 1, -(2**127), 2**127, 2**128 - 1, 2**128,
                  3**90, -(3**90)].map { |v| 0 | v }
            r = []
            vs.each do |a|
              vs.each do |b|
                r << (a + b) << (a - b) << (a * b) << (a & b) << (a | b) << (a ^ b)
                r << (a <=> b) << (a == b) << (a < b)
                unless b == 0
                  r << (a / b) << (a % b) << a.divmod(b)
                end
              end
              r << -a << ~a << (a << 3) << (a >> 3) << (a << 70) << (a >> 70)
              r << (a << 128) << (a >> 128) << (a << -5) << (a >> -5)
              r << a.to_s << a.to_s(16) << a.hash.class << (a.hash == (0 | a).hash)
            end
            r
            "#,
    );
}

#[test]
fn inline_bignum_as_hash_key_and_after_to_s() {
    // A Bignum a consumer asked to see as a `BigInt` (`to_s`, `hash`)
    // is converted in place; it must keep comparing and computing like
    // one that was not, and equal values must hash alike as Hash keys.
    run_test(
        r#"
            a = 0 | (2**64 - 1)
            b = 0 | (2**64 - 1)
            s = a.to_s
            h = { a => 1 }
            r = [s, h[b], a == b, a.eql?(b), a.equal?(b), a + 1 == b + 1, (a ^ b)]
            r << (a * a).to_s << ((a * a) == (b * b)) << h.key?(2**64 - 1)
            x = 88172645463325252
            200.times { x ^= (x << 13) & 0xffff_ffff_ffff_ffff; x ^= x >> 7; x ^= (x << 17) & 0xffff_ffff_ffff_ffff }
            r << x << x.to_s(2).size << Marshal.load(Marshal.dump(x)) << [x].pack("Q>").unpack1("Q>")
            r
            "#,
    );
}

#[test]
fn integer_shl_overflow_promotes_to_bignum() {
    // Regression (#687): `safe_int_shl` used `checked_shl` + a sign-preserve
    // guard, which let a value overflow (shift amount < 64) wrap into i64
    // instead of promoting to Bignum. The amounts are non-literal here so
    // the runtime helper is exercised rather than constant folding.
    run_test(
        "
            r = []
            [0, 1, 2, 3, 4, 5, 7, 16, 100, 123456789,
             -1, -4, -5, -256, 4611686018427387903, -4611686018427387904].each do |v|
              [40, 60, 61, 62, 63, 64, 100].each do |s|
                r << (v << s)
              end
            end
            r",
    );
}

#[test]
fn integer_bitop_constant_folding() {
    // Both operands are literals: should be constant-folded at JIT time.
    let prelude = "
            def or_a; 0xFF | 0x0F; end
            def and_a; 0xFF & 0x0F; end
            def xor_a; 0xFF ^ 0x0F; end
            def or_b; -1 | 0x0F; end
            def and_b; -1 & 0x0F; end
            def xor_b; -1 ^ 0x0F; end
            def or_c; 42 | 0; end
            def and_c; 42 & 0; end
            def xor_c; 42 ^ 0; end
            def and_d; 42 & -1; end
            def xor_d; 42 ^ -1; end
            def or_big; 0x12345678 | 0xDEAD_BEEF_CAFE; end
            def and_big; 0x12345678 & 0xDEAD_BEEF_CAFE; end
            def xor_big; 0x12345678 ^ 0xDEAD_BEEF_CAFE; end
        ";
    run_test_with_prelude(
        "[or_a, and_a, xor_a, or_b, and_b, xor_b, or_c, and_c, xor_c, and_d, xor_d,
              or_big, and_big, xor_big]",
        prelude,
    );
}

#[test]
fn integer_4() {
    run_tests(&[
        // immediate rhs (small, tagged form fits in i32)
        "a = 0xFF; a | 0x0F",
        "a = 0xFF; a & 0x0F",
        "a = 0xFF; a ^ 0x0F",
        // immediate lhs (commutative)
        "a = 0x0F; 0xFF | a",
        "a = 0x0F; 0xFF & a",
        "a = 0x0F; 0xFF ^ a",
        // both register
        "a = 0xFF; b = 0x0F; a | b",
        "a = 0xFF; b = 0x0F; a & b",
        "a = 0xFF; b = 0x0F; a ^ b",
        // large fixnum literal (tagged form does NOT fit in i32 → register-loaded path)
        "a = 0x12345678; a | 0xDEADBEEF_CAFE",
        "a = 0x12345678; a & 0xDEADBEEF_CAFE",
        "a = 0x12345678; a ^ 0xDEADBEEF_CAFE",
        // commutative form with large literal
        "a = 0x12345678; 0xDEADBEEF_CAFE | a",
        "a = 0x12345678; 0xDEADBEEF_CAFE & a",
        "a = 0x12345678; 0xDEADBEEF_CAFE ^ a",
        // negative values (sign bit interaction with tag)
        "a = -1; a | 0x0F",
        "a = -1; a & 0x0F",
        "a = -1; a ^ 0x0F",
        "a = -1; b = 5; a | b",
        "a = -1; b = 5; a & b",
        "a = -1; b = 5; a ^ b",
        // negative large literal
        "a = -1; a & 0xDEADBEEF_CAFE",
        "a = -1; a ^ 0xDEADBEEF_CAFE",
        // identity / zero
        "a = 42; a | 0",
        "a = 42; a & 0",
        "a = 42; a ^ 0",
        "a = 42; a & -1",
        "a = 42; a ^ -1",
        // self
        "a = 42; a | a",
        "a = 42; a & a",
        "a = 42; a ^ a",
        // BigInt fallback (uses generic method dispatch)
        "a = 10**20; a | 0xFF",
        "a = 10**20; a & 0xFF",
        "a = 10**20; a ^ 0xFF",
        // small fixnum^fixnum that fits in i63
        "a = 2; a ** 10",
        "a = 3; a ** 5",
        "a = 0; a ** 0",
        // 0**0 == 1
        "a = 1; a ** 100",
        "a = -2; a ** 5",
        "a = -2; a ** 4",
        // Result overflows fixnum → BigInt (handled by pow_ii runtime call)
        "a = 2; a ** 62",
        "a = 2; a ** 100",
        "a = 10; a ** 20",
        // Negative exponent → Rational
        "a = 2; a ** -3",
        "a = -2; a ** -3",
        // 1**n / (-1)**n / 0**n special cases
        "a = 1; a ** -100",
        "a = -1; a ** 5",
        "a = -1; a ** -5",
        // Float rhs (non-Integer rhs falls back to method dispatch)
        "a = 2; a ** 3.0",
        "a = 2; a ** -2.0",
    ]);
}

#[test]
fn integer_pow_constant_folding() {
    // Both operands are fixnum literals: should fold at JIT time
    // when result fits in fixnum.
    let prelude = "
            def pow_a; 2 ** 10; end
            def pow_b; 3 ** 5; end
            def pow_c; 10 ** 5; end
            def pow_d; 1 ** 100; end
            def pow_e; (-2) ** 4; end
            def pow_f; (-2) ** 5; end
            def pow_g; 0 ** 0; end
            def pow_h; 0 ** 5; end
            # Overflow / non-fixnum result: folder bails out, runtime path taken.
            def pow_overflow; 2 ** 62; end
            def pow_overflow2; 2 ** 100; end
            # Negative exponent: folder bails (rhs as u32 fails)
            def pow_neg; 2 ** -3; end
        ";
    run_test_with_prelude(
        "[pow_a, pow_b, pow_c, pow_d, pow_e, pow_f, pow_g, pow_h,
              pow_overflow, pow_overflow2, pow_neg]",
        prelude,
    );
}

#[test]
fn integer_rem_jit_edge_cases() {
    run_tests(&[
        "a = 17; a % 5",
        "a = 17; a % -5",
        "a = -17; a % 5",
        "a = -17; a % -5",
        "a = 1000; a % 7",
        "a = 0; a % 5",
        // Float rhs (non-Integer rhs falls back to method dispatch)
        "a = 17; a % 5.0",
        // BigInt rhs (non-Integer slot type → method dispatch)
        "a = 17; a % (10**20)",
    ]);
    // Division by zero raises ZeroDivisionError
    run_test_error("a = 17; a % 0");
}

#[test]
fn integer_rem_pow2_optimization() {
    run_tests(&[
        // Power-of-two RI: rhs is a positive power of 2 literal,
        // mask fits in i32.
        "a = 100; a % 1",
        "a = 100; a % 2",
        "a = 100; a % 4",
        "a = 100; a % 8",
        "a = 100; a % 16",
        "a = 100; a % 1024",
        // negative lhs (two's-complement bitwise AND matches Ruby's floor-mod)
        "a = -1; a % 8",
        "a = -7; a % 8",
        "a = -8; a % 8",
        "a = -100; a % 16",
        "a = -100; a % 1024",
        // zero lhs
        "a = 0; a % 8",
        // lhs is multiple of rhs
        "a = 1024; a % 8",
        "a = -1024; a % 8",
        // rhs near i32 boundary for the mask (mask = rhs*2 - 1)
        "a = 12345678; a % (1 << 30)",
        // mask = 2^31 - 1, fits in i32
        "a = -12345678; a % (1 << 30)",
        // rhs needs register-loaded mask (mask exceeds i32)
        "a = 12345678; a % (1 << 31)",
        "a = 12345678; a % (1 << 40)",
        "a = -12345678; a % (1 << 31)",
        "a = -12345678; a % (1 << 40)",
        // Non-power-of-two divisor: falls through to generic path
        "a = 100; a % 6",
        "a = 100; a % 10",
        // Negative power-of-two: optimization not applied (rhs > 0 check)
        "a = 100; a % -8",
    ]);
}

#[test]
fn integer_rem_constant_folding() {
    let prelude = "
            def rem_a; 17 % 5; end
            def rem_b; -17 % 5; end
            def rem_c; 17 % -5; end
            def rem_d; -17 % -5; end
            def rem_e; 100 % 8; end
            def rem_f; 0 % 5; end
        ";
    run_test_with_prelude("[rem_a, rem_b, rem_c, rem_d, rem_e, rem_f]", prelude);
}

#[test]
fn float_pow_rem_jit() {
    run_tests(&[
        // Float#** and Float#% go through CFunc_FF_F path (already inline).
        "a = 2.5; a ** 3",
        "a = 2.5; a ** 3.0",
        "a = 2.0; a ** -2",
        "a = 17.5; a % 5.0",
        "a = -17.5; a % 5.0",
        "a = 17.5; a % -5.0",
        // Integer % Float: rhs_class = FLOAT_CLASS path.
        // The inline JIT converts lhs to f64 and calls rem_ff.
        "a = 17; b = 5.0; a % b",
        "a = -17; b = 5.0; a % b",
        "a = 17; b = -5.0; a % b",
        "a = -17; b = -5.0; a % b",
        "a = 0; b = 5.0; a % b",
        "a = 17; b = 2.5; a % b",
        "a = 17; b = 1.5; a % b",
        // rhs is a float literal (still through Float-rhs path because the
        // class cache records rhs_class = FLOAT_CLASS)
        "a = 17; a % 5.0",
        "a = -17; a % 5.0",
    ]);
}

#[test]
fn integer_rem_float_constant_folding() {
    // Both operands literal: should fold at JIT time.
    let prelude = "
            def fa; 17 % 5.0; end
            def fb; -17 % 5.0; end
            def fc; 17 % -5.0; end
            def fd; -17 % -5.0; end
            def fe; 0 % 5.0; end
            def ff; 17 % 2.5; end
            def fg; 17 % 1.5; end
        ";
    run_test_with_prelude("[fa, fb, fc, fd, fe, ff, fg]", prelude);
}

#[test]
fn integer_pow_float_rhs() {
    // Integer ** Float: rhs_class = FLOAT_CLASS path.
    // The result is a regular Float for non-negative base or
    // integer-valued float exponent. (Negative base with non-integer
    // exponent produces Complex via pow_ff, but the existing helper
    // has a known precision drift in its trig-based formula, so we
    // don't test that case here.)
    run_tests(&[
        "a = 2; b = 3.0; a ** b",
        "a = 2; b = 0.5; a ** b",
        "a = 2; b = -3.0; a ** b",
        "a = 0; b = 3.0; a ** b",
        "a = 1; b = 100.0; a ** b",
        // Negative base with integer-valued float: regular Float result
        "a = -2; b = 3.0; a ** b",
        "a = -2; b = 4.0; a ** b",
    ]);
}

#[test]
fn integer_pow_float_constant_folding() {
    // Both operands literal Float-rhs case: folds when result is plain Float.
    let prelude = "
            def fa; 2 ** 3.0; end
            def fb; 2 ** 0.5; end
            def fc; 2 ** -3.0; end
            def fd; 0 ** 3.0; end
            def fe; 1 ** 100.0; end
            def ff; -(2 ** 3.0); end
            def fg; (-2) ** 4.0; end
        ";
    run_test_with_prelude("[fa, fb, fc, fd, fe, ff, fg]", prelude);
}

#[test]
fn integer_5() {
    run_tests(&[
        "255.to_s(16)",
        "255.to_s(2)",
        "255.to_s(8)",
        "-255.to_s(16)",
        // BigInt
        "(10**20).to_s",
        "(10**20).to_s(16)",
        "(10**20).to_s(2)",
        "0.bit_length",
        "1.bit_length",
        "255.bit_length",
        "-1.bit_length",
        "-128.bit_length",
        // BigInt
        "(10**20).bit_length",
        "(-(10**20)).bit_length",
        "2.pow(10, 1000)",
        "2.pow(100, 97)",
        // BigInt
        "(10**20).pow(2, 97)",
        "1.size",
        "(-1).size",
        "(10**20).size",
        "(10**20).abs",
        "(-(10**20)).abs",
        "(10**20).zero?",
        "(10**20).nonzero?",
        "0.zero?",
        "0.nonzero?",
        "1.eql?(1)",
        "1.eql?(1.0)",
        "1.eql?(2)",
        "(10**20).eql?(10**20)",
        "(10**20).eql?(1)",
    ]);
}

#[test]
fn partial_compile_arg_type_guard() {
    run_test_with_prelude(
        "my_div_loop(100, 16.5)",
        r#"
            def my_div_loop(num, base)
              base = base.to_i
              n = num
              while n > 0
                n /= base
              end
              n
            end
            "#,
    );
}
