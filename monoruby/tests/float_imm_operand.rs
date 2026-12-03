//! A float arithmetic op or comparison with one constant operand keeps
//! the constant out of the FP registers: x86-64 reads it as a
//! `[rip + const]` memory operand (`vmulsd dst, lhs, [rip + c]`,
//! `vucomisd lhs, [rip + c]`). These pin every kind on each side of the
//! constant (a constant left operand swaps for `+`, `*` and the
//! comparisons, which flip), Integer constants and receivers, NaN, and
//! enough live floats that the variable operand comes from a spill slot.

extern crate monoruby;
use monoruby::tests::*;

#[test]
fn arithmetic_with_a_constant_on_either_side() {
    run_test(
        r##"
        def f(x, i)
          [x + 1.5, x - 1.5, x * 2.0, x / 4.0, 1.5 + x, 1.5 - x, 2.0 * x, 3.0 / x,
           x + 1, 2 * x, 3 - x, x / 2, i * 0.5, 0.5 * i, i + 0.25, 7 / 2.0]
        end
        r = []
        [0.0, -0.0, 0.5, 2.5, -3.0, Float::NAN, Float::INFINITY, 1.0e300].each do |x|
          v = nil
          30.times { |k| v = f(x, k) }
          r << v.map { |e| e.nan? ? :nan : e }
        end
        r
        "##,
    );
}

#[test]
fn comparisons_with_a_constant_on_either_side() {
    run_test(
        r##"
        def c(x, i)
          [x < 1.0, x <= 1.0, x > 1.0, x >= 1.0, x == 1.0, x != 1.0,
           1.0 < x, 1.0 <= x, 1.0 > x, 1.0 >= x, 1.0 == x, 1.0 != x,
           i < 2.5, 2.5 < i, 2.5 >= i,
           (x < 0.5 ? 1 : 2), (0.5 < x ? 1 : 2), (x <= 3 ? 1 : 2),
           (3 >= x ? 1 : 2), (2 > x ? 3 : 4), (1.0 == x ? 5 : 6), (x != 1 ? 7 : 8)]
        end
        r = []
        [0.0, 0.5, 1.0, 2.5, 3.0, -3.0, Float::NAN, Float::INFINITY].each do |x|
          v = nil
          30.times { |k| v = c(x, k) }
          r << v
        end
        r
        "##,
    );
}

#[test]
fn constant_operands_in_a_loop_with_spilled_floats() {
    run_test(
        r##"
        def g(n)
          a = 0.0; b = 1.0; c = 2.0; d = 3.0; e = 4.0
          n.times do |i|
            a = a * 0.5 + 1.0
            b = 2.0 - b * 0.999
            c = 0.25 * c + d / 8.0
            d = 1.5 + d * 0.5
            e = e / 2.0 + a * b - c * d
            a = a + 1 if a > 1.5
            b = 0.1 + b if 0.5 > b
            e = 0.0 if e >= 100.0
          end
          [a, b, c, d, e]
        end
        g(300)
        "##,
    );
}
