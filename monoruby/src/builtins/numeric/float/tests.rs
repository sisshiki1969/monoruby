use crate::tests::*;

#[test]
fn float_round_ruby() {
    // `round` is Ruby: with no digit count and no `half:`, the
    // truncation and a step on a fraction of at least a half; the
    // rest goes to the native `__round`.
    run_test(
        r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            vals = [0.0, -0.0, 0.5, -0.5, 1.5, -1.5, 2.5, -2.5,
                    0.49999999999999994, -0.49999999999999994,
                    4503599627370495.5, -4503599627370495.5, 1e20, -1e20,
                    2.0**62, -(2.0**62), 12.345, -12.345, 2.0**63]
            [vals.map { |v| v.round }, vals.map { |v| v.round.class },
             2.5.round(half: :even), 2.5.round(half: :down), 2.5.round(half: nil),
             2.5.round(half: "up"), 12.345.round(2), 12.345.round(-1),
             12.5.round(0, half: :even),
             e { Float::NAN.round }, e { Float::INFINITY.round },
             e { (-Float::INFINITY).round }, Float::NAN.round(1).nan?,
             e { 1.5.round(nil) }, e { 1.5.round(half: :foo) },
             e { 1.5.round(foo: 1) }, e { 1.5.round(1, 2) },
             1.5.method(:round).arity]
            "##,
    );
}

#[test]
fn float_floor_ceil_truncate_ruby() {
    // Ruby over `__to_i` with no digit count: negative zero and
    // fractions, values past the Fixnum range, NaN and the infinities
    // (raised in `__to_i`, reported at `floor`), a digit count, a
    // `to_i` redefinition that must not leak in.
    run_test(
        r##"
            def e = (yield rescue "#{$!.class}: #{$!.message} #{$!.backtrace_locations.first.label}")
            xs = [-0.0, -0.5, 0.5, -0.3, 2.0, 1e20, -1e20, 1.0e-300, -1.0e-300,
                  4503599627370495.5, 2.0**62, -(2.0**62), 2.0**62 - 512, 12.5, -12.5]
            r = xs.map { |x| [x.floor, x.ceil, x.truncate] }
            r << [4.75.floor(1), 4.75.ceil(1), 4.75.truncate(1), 4.7.ceil(-1), 1234.5.floor(-2)]
            r << [Float::NAN, Float::INFINITY, -Float::INFINITY].map { |x| [e { x.floor }, e { x.ceil }, e { x.truncate }] }
            r << [e { 1.5.floor(nil) }, e { 1.5.ceil("x") }, 1.5.method(:floor).arity, 1.5.method(:truncate).arity]
            class Float; alias __orig_to_i to_i; def to_i = 0; end
            r << [12.5.floor, -12.5.ceil, 7.9.truncate]
            class Float; alias to_i __orig_to_i; end
            r
            "##,
    );
}

#[test]
fn angle() {
    run_tests(&[
        "1.0.angle",
        "(-1.0).angle",
        "0.0.angle",
        "(1.0/0).angle",
        "(-1.0/0).angle",
        "Float::NAN.angle.nan?",
        "1.0.arg",
        "(-1.0).arg",
        "1.0.phase",
        "(-1.0).phase",
        // NaN returns self (object identity)
        "n = Float::NAN; n.angle.equal?(n)",
        "n = Float::NAN; n.arg.equal?(n)",
        "n = Float::NAN; n.phase.equal?(n)",
        "1.angle",
        "(-1).angle",
        "0.angle",
        "4.87.to_i",
        "-2.18.to_i",
        "4.7777.to_f",
        "-725.11.to_f",
        "3.0.div(2)",
        "3.0.div(-2)",
        "(-3.0).div(2)",
        "(-3.0).div(-2)",
        "(-37.044).abs",
        "37.044.magnitude",
        "1.2.floor",
        "(-1.2).floor",
        "1.2.floor(1)",
        "(-1.2).floor(1)",
        "1.567.floor(2)",
        "1234.567.floor(-2)",
        "11.6.round",
        "11.5.round",
        "11.4.round",
        "(-11.4).round",
        "(-11.5).round",
        "(-11.6).round",
        "(1000 * Math::PI).round(3)",
        "(1000 * Math::PI).round(0)",
        "(1000 * Math::PI).round(-3)",
        // `(f * 10**n).floor / 10**n` on its own invents digits the
        // receiver never had: 2.675 is really 2.67499999999999982...,
        // so the round-trip reports 2.67499999 at 8 places. CRuby
        // guards the ends and corrects the middle; these pin it.
        "2.675.floor(8)",
        "2.675.ceil(8)",
        "2.675.truncate(8)",
        "2.675.floor(14)",
        "2.675.floor(3)",
        "2.675.floor(2)",
        "(-2.675).floor(8)",
        "(-2.675).ceil(8)",
        "(-2.675).truncate(8)",
        "8.345.floor(2)",
        "1.005.floor(2)",
        // Past 10**38 the fraction no longer fits a machine integer
        // either, so the conversion takes `BigRational`'s own rather
        // than CRuby's double division.
        "1.0e-20.floor(39)",
        "1.0e-20.ceil(39)",
        "(-1.0e-20).floor(39)",
        "1.0e-20.truncate(39)",
        // Zero short-circuits before the guards, keeping its sign.
        "0.0.floor(3)",
        "0.0.ceil(3)",
        "(-0.0).floor(3)",
        "(-0.0).ceil(3)",
        // A subnormal receiver, whose exponent field reads 0 and has
        // to be renormalised before `frexp`'s exponent falls out.
        "5.0e-324.floor(5)",
        "5.0e-324.ceil(5)",
        "5.0e-324.floor(400)",
        // ndigits past the negative cap, where the answer is zero
        // either way. (`1.0.ceil(-400)` is *not* here: that is the
        // pre-existing cap this file still has, answering 0 where
        // CRuby answers 10**400.)
        "1.0.floor(-400)",
        "1.0.truncate(-400)",
        // ndigits past the first power of ten a double cannot hold
        // exactly (10**23), where `powi` and `pow` part company.
        "1.0e-20.floor(23)",
        "(-8.378652800054612e-21).floor(23)",
        "6.755846251024234e-21.ceil(23)",
        // The overflow guard: nothing is left to round off, so the
        // receiver comes back unchanged.
        "1.123456789.floor(30)",
        "1.123456789.ceil(30)",
        "1.123456789.truncate(30)",
        // The underflow guard: every digit falls off the end.
        "1.0e-20.floor(3)",
        "(-1.0e-20).ceil(3)",
        // Negative ndigits past 2**53, where dividing in doubles
        // rounds twice.
        "9.190298880313063e18.truncate(-5)",
        "9.190298880313063e18.floor(-5)",
        "9.190298880313063e18.ceil(-5)",
        "(-9.190298880313063e18).truncate(-5)",
        // ndigits > 9 would overflow 10i32.pow() before the fix
        "1.123456789.ceil(15)",
        "1.123456789.floor(15)",
        "1.123456789.truncate(15)",
        "1.123456789.round(15)",
        // Large negative ndigits
        "123456789.0.ceil(-15)",
        "123456789.0.floor(-15)",
        "123456789.0.truncate(-15)",
        "123456789.0.round(-15)",
        "(1/0.0).finite?",
        "(-1/0.0).finite?",
        "(Float::NAN).finite?",
        "(5.5).finite?",
        "(1/0.0).infinite?",
        "(-1/0.0).infinite?",
        "(Float::NAN).infinite?",
        "(5.5).infinite?",
        "(1/0.0).nan?",
        "(-1/0.0).nan?",
        "(Float::NAN).nan?",
        "(5.5).nan?",
        "(0.0/0).nan?",
        "(0.0/0.0).nan?",
        "1.0/0 == Float::INFINITY",
        "-1.0/0 == -Float::INFINITY",
        "1.0/0.0 == Float::INFINITY",
        "1.0.next_float",
        "0.0.next_float",
        "(-1.0).next_float",
        "1.0.prev_float",
        "0.0.prev_float",
        "(-1.0).prev_float",
        "0.0.zero?",
        "1.0.zero?",
        "(-1.0).zero?",
        "1.0.positive?",
        "(-1.0).positive?",
        "0.0.positive?",
        "1.0.negative?",
        "(-1.0).negative?",
        "0.0.negative?",
    ]);
}

#[test]
fn float_to_r() {
    run_tests(&[
        "1.5.to_r",
        "1.5.to_r.class",
        "0.0.to_r",
        "(-2.5).to_r",
        "0.1.to_r",
    ]);
    run_test_error("Float::NAN.to_r");
    run_test_error("Float::INFINITY.to_r");
    run_test_error("(-Float::INFINITY).to_r");
}

/// Fixed notation whenever the point falls inside the digits, however
/// large; scientific only for integral values past 15 digits (#1655).
#[test]
fn float_inspect_notation_boundary() {
    run_tests(&[
        "[3002399751580331.5, 1234567890123456.5, -1234567890123456.5, 4503599627370497.5, 999999999999999.9, 123456789012345.67]",
        "[1e15, 1e16, 2e15, 2.5e15, 1234567890123456.0, 9999999999999998.0, 1.5e16, 123456789012345.0, 100000000000000.5]",
        "[3002399751580331.5.to_s, (-3002399751580331.5).to_s, \"#{1234567890123456.5}\", 1e15.to_s, 123456789012345.0.to_s]",
    ]);
}

#[test]
fn float_inspect_to_s() {
    run_tests(&[
        // Special values
        "(1.0/0.0).inspect",
        "(-1.0/0.0).inspect",
        "(0.0/0.0).inspect",
        "(1.0/0.0).to_s",
        "(-1.0/0.0).to_s",
        "(0.0/0.0).to_s",
        // Negative zero
        "(-0.0).inspect",
        "(-0.0).to_s",
        "0.0.inspect",
        // Simple values
        "1.0.inspect",
        "100.0.inspect",
        "(-1.0).inspect",
        // Fixed notation boundaries
        "0.0001.inspect",
        "0.001.inspect",
        "100000000000000.0.inspect",
        // Scientific notation
        "0.00001.inspect",
        "(-0.00001).inspect",
        "1e15.inspect",
        "(-1e15).inspect",
        "1e16.inspect",
        "1e20.inspect",
        // Shortest round-trip representation
        "(1.0/7).inspect",
        "0.21611564636388508.inspect",
        // String interpolation uses to_s
        "\"#{1.0/0.0}\"",
        "\"#{-0.0}\"",
    ]);
}

#[test]
fn float_cmp_coerce() {
    // Object with coerce method (use run_test_once to avoid JIT deopt issues)
    run_test_once(
        r#"
            class MyNum
              def initialize(n); @n = n; end
              def coerce(other); [other, @n.to_f]; end
            end
            obj = MyNum.new(2)
            1.5 <=> obj
            "#,
    );
    // Object without coerce -> nil
    run_test("1.5 <=> 'a'");
}

#[test]
fn float_toi_nan_jit() {
    // The inlined `to_i` must not convert NaN (aarch64 `fcvtzs` gives 0).
    run_test_with_prelude(
        r#"
            res = []
            30.times { res << toi(1.5) << toi(-2.5) }
            [Float::NAN, Float::INFINITY, -Float::INFINITY].each do |v|
              res << begin; toi(v); rescue FloatDomainError => e; e.message; end
            end
            res
            "#,
        r#"
            def toi(x) = x.to_i
            "#,
    );
}

#[test]
fn float_toi() {
    run_tests(&[
        "0.0.to_i",
        "(-0.0).to_i",
        "0.9.to_i",
        "(-0.9).to_i",
        "1.0.to_i",
        "(-1.0).to_i",
        "1234567890.5.to_i",
        "(-1234567890.5).to_i",
        // i63 boundary
        "(2.0**62 - 1).to_i",
        "(-(2.0**62)).to_i",
        // to_int alias
        "3.7.to_int",
        "(-3.7).to_int",
        // BigInt fallback (exceeds i63)
        "(2.0**62).to_i",
        "(-(2.0**62) - 1).to_i",
        "(2.0**63).to_i",
        "(1.0e18).to_i",
        "(-1.0e18).to_i",
        // NaN/Infinity raise FloatDomainError (tested through JIT warmup)
        "begin; Float::NAN.to_i; rescue => e; e.class.name; end",
        "begin; Float::INFINITY.to_i; rescue => e; e.class.name; end",
        "begin; (-Float::INFINITY).to_i; rescue => e; e.class.name; end",
    ]);
}

#[test]
fn float_domain_errors() {
    // to_i/to_int raise FloatDomainError for NaN/Infinity
    run_test_error("Float::NAN.to_i");
    run_test_error("Float::INFINITY.to_i");
    run_test_error("(-Float::INFINITY).to_i");
    // floor/ceil/truncate raise for NaN/Infinity with ndigits=0
    run_test_error("Float::NAN.floor");
    run_test_error("Float::INFINITY.ceil");
}

// Fix 1: Float#round accepts half: keyword argument
#[test]
fn round_half_keyword() {
    run_tests(&[
        "2.5.round(half: :up)",
        "2.5.round(half: :down)",
        "2.5.round(half: :even)",
        "3.5.round(half: :up)",
        "3.5.round(half: :down)",
        "3.5.round(half: :even)",
        "(-2.5).round(half: :up)",
        "(-2.5).round(half: :down)",
        "(-2.5).round(half: :even)",
        "2.5.round(half: nil)",
        // half: with ndigits
        "5.55.round(1, half: :up)",
        "5.55.round(1, half: :down)",
        "5.55.round(1, half: :even)",
        "(-5.55).round(1, half: :up)",
        "(-5.55).round(1, half: :down)",
        "(-5.55).round(1, half: :even)",
    ]);
}

// Fix 1: Float#round half: with invalid mode raises ArgumentError
#[test]
fn round_half_invalid() {
    run_test_error("2.5.round(half: :invalid)");
}

// Fix 2: Float#round algorithm edge cases
#[test]
fn round_edge_cases() {
    run_tests(&[
        "(-0.49999999999999994).round",
        "42.0.round(308)",
        "1.0e307.round(2)",
        "0.42.round(2.0**30)",
        "0.42.round(2.0**23)",
        "(2.5e200).round(-200)",
        "(-2.5e200).round(-200)",
        "(2.4e200).round(-200)",
        "(-2.4e200).round(-200)",
        "120.0.round(-1)",
        "123456.78.round(-2)",
        "767573.1875850001.round(5)",
    ]);
}

// Fix 5: Float#<=> with infinite? objects
#[test]
fn float_cmp_infinite() {
    run_test(
        r#"
            obj = Object.new
            def obj.infinite?; 1; end
            Float::INFINITY <=> obj
            "#,
    );
    run_test(
        r#"
            obj = Object.new
            def obj.infinite?; -1; end
            Float::INFINITY <=> obj
            "#,
    );
    run_test(
        r#"
            obj = Object.new
            def obj.infinite?; nil; end
            Float::INFINITY <=> obj
            "#,
    );
}

// `infinite?` answered with something other than an Integer or nil:
// its sign through `>` / `<` (CRuby's rb_cmpint), false as "finite",
// and an object that also has `coerce` (Date::Infinity) is still
// ordered by `infinite?`, which comes first.
#[test]
fn float_cmp_infinite_other_answers() {
    run_test(
        r#"
            def inf(v) = Object.new.tap { |o| o.define_singleton_method(:infinite?) { v } }
            [1.0, -2.5, 0.0, false, true].map { |v|
              [(Float::INFINITY <=> inf(v) rescue $!.class), (-Float::INFINITY <=> inf(v) rescue $!.class)]
            }
            "#,
    );
    run_test(
        r#"
            class Inf
              def initialize(d) = @d = d
              def infinite? = @d
              def coerce(other) = [-@d, @d]
            end
            [Float::INFINITY <=> Inf.new(1), Float::INFINITY <=> Inf.new(-1),
             -Float::INFINITY <=> Inf.new(1), -Float::INFINITY <=> Inf.new(-1),
             1.5 <=> Inf.new(1)]
            "#,
    );
}

// Fix 4: Float#<=> raises TypeError when coerce misbehaves
#[test]
fn float_cmp_coerce_typeerror() {
    run_test_error(
        r#"
            class BadCoerce
              def coerce(other); :not_an_array; end
            end
            1.0 <=> BadCoerce.new
            "#,
    );
}

// Fix 4: Float comparison operators propagate exceptions from coerce
#[test]
fn float_cmp_coerce_exception_propagation() {
    run_test_error(
        r#"
            class RaiseInCoerce
              def coerce(other)
                raise "coerce error"
              end
            end
            1.0 > RaiseInCoerce.new
            "#,
    );
    run_test_error(
        r#"
            class RaiseInCoerce
              def coerce(other)
                raise "coerce error"
              end
            end
            1.0 < RaiseInCoerce.new
            "#,
    );
}

// Fix 6: Float#to_s returns US-ASCII encoding
#[test]
fn float_to_s_encoding() {
    run_tests(&[
        "1.0.to_s.encoding.to_s",
        "(-0.0).to_s.encoding.to_s",
        "Float::NAN.to_s.encoding.to_s",
        "Float::INFINITY.to_s.encoding.to_s",
        "1.0.inspect.encoding.to_s",
        "6.0.quo(2)",
        "6.0.quo(2.0)",
        "1.0.eql?(1.0)",
        "1.0.eql?(1)",
        "1.0.eql?(1.1)",
        "Float::MIN",
        "Float::DIG",
        "Float::MANT_DIG",
        "Float::RADIX",
    ]);
}

#[test]
fn float_coerce_string() {
    run_test(r#"1.0.coerce("2.5").inspect"#);
    run_test_error(r#"1.0.coerce("not_a_number")"#);
}

#[test]
fn float_allocate_disabled() {
    run_test_error("Float.allocate");
    run_test_error("Float.new");
}

#[test]
fn float_denominator_special() {
    run_tests(&[
        "Float::NAN.denominator",
        "Float::INFINITY.denominator",
        "(-Float::INFINITY).denominator",
        "1.5.denominator",
        "3.8.divmod(1)",
        "(-3.8).divmod(1)",
        "3.8.divmod(0.5)",
        "11.5.divmod(3)",
    ]);
}

#[test]
fn float_eq_coerce_fallback() {
    run_test_with_prelude(
        "1.0 == Coercible.new",
        r#"
            class Coercible
              def ==(other); true; end
            end
            "#,
    );
    run_test_with_prelude(
        "1.0 === Coercible.new",
        r#"
            class Coercible
              def ==(other); true; end
            end
            "#,
    );
}

#[test]
fn float_fdiv_complex() {
    run_test("8.0.fdiv(Complex(2, 1)).class");
    run_test_error("8.0.fdiv(Object.new)");
}

#[test]
fn float_quo_complex() {
    run_test("8.0.quo(Complex(2, 1)).class");
}

#[test]
fn float_fdiv() {
    run_tests(&["1.0.fdiv(2)", "1.0.fdiv(2.0)", "1.0.fdiv(0.5)"]);
    run_test_error("1.0.fdiv(:foo)");
}

#[test]
fn float_rationalize() {
    run_tests(&[
        "3382729202.92822.rationalize",
        "0.3.rationalize(Rational(1,10))",
        "0.3.rationalize(0.05)",
        "0.3.rationalize(0.001)",
        "(-0.3).rationalize(Rational(1,10))",
        "(-0.3).rationalize(0.05)",
        "(-0.3).rationalize(0.001)",
        "0.0.rationalize",
    ]);
    run_test_error("Float::NAN.rationalize");
    run_test_error("Float::INFINITY.rationalize");
}

#[test]
fn float_round_precision() {
    run_tests(&[
        "767573.1875850001.round(5)",
        "767573.1875850001.round(5, half: :up)",
        "767573.1875850001.round(5, half: :down)",
        "767573.1875850001.round(5, half: :even)",
        "(-767573.1875850001).round(5, half: :down)",
        "(-767573.1875850001).round(5, half: :even)",
        "767573.187585.round(5, half: :up)",
        "767573.187585.round(5, half: :down)",
        "767573.187585.round(5, half: :even)",
    ]);
}

#[test]
fn float_negative_zero_in_jit() {
    // JIT code boxing an f64 result must keep the sign of -0.0 (#1660).
    run_test(
        r#"
            r = []
            50.times do
              x = 0.0
              r << (-1.0 * 0.0).to_s << (-x).to_s << (-5.2e-50 * 1e-300).to_s
              r << (0.0 * 1.0).to_s << (-0.0 + 0.0).to_s
            end
            r.uniq
            "#,
    );
}
