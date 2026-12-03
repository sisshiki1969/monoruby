//! The x86-64 backend lowers float arithmetic to the three-operand AVX
//! forms (`vsubsd dst, lhs, rhs`), so the destination may be either
//! source, or neither, with no copy first. These pin the shapes where
//! that matters: a destination aliasing the right-hand side of a
//! non-commutative op, a negation or square root whose source stays
//! live, and enough live floats that operands come from spill slots
//! (the commutative ops then read a spilled lhs straight from memory).

extern crate monoruby;
use monoruby::tests::*;

#[test]
fn destination_aliases_an_operand() {
    run_test(
        r##"
        def f(a, b)
          b = a - b      # dst = rhs, non-commutative
          a = b / a      # dst = rhs
          c = a * a
          c = c - c      # both operands and dst the same
          b = b + a
          [a, b, c, a / b, b - a]
        end
        r = nil
        30.times { |i| r = f(1.5 + i, 0.25) }
        r + f(-0.0, 0.0) + f(1.0e300, -1.0e-300)
        "##,
    );
}

#[test]
fn negation_keeps_its_source() {
    run_test(
        r##"
        def neg(x)
          y = -x
          z = -y
          [x, y, z, x - y, x + y, -(-(-x))]
        end
        r = nil
        30.times { |i| r = neg(i * 0.5) }
        r + neg(0.0) + neg(-0.0) + neg(Float::INFINITY) + neg(-2.5)
        "##,
    );
}

#[test]
fn sqrt_and_to_i_read_the_source_in_place() {
    run_test(
        r##"
        def s(a, b)
          q = Math.sqrt(a)
          w = Math.sqrt(a * b)
          [q, a, w + a, q * q, (a * 3.7).to_i, (-a).to_i, w.to_i]
        end
        r = nil
        30.times { |i| r = s(2.0 + i, 0.5) }
        r + s(0.0, 4.0) + s(1.0e10, 1.0e10) +
          [(Math.sqrt(-1.0) rescue $!.class), (1.0e30.to_i rescue $!.class), Math.sqrt(Float::NAN).nan?]
        "##,
    );
}

#[test]
fn operands_from_spill_slots() {
    run_test(
        r##"
        def many(x)
          a = x + 1.0; b = x * 2.0; c = x - 3.0; d = x / 4.0
          e = a * b; f = c - d; g = a + c; h = b / d
          i = e - f; j = g * h; k = a - h; l = b + g
          m = c * i; n = d - j; o = e / k; p = f + l
          q = -m; r = Math.sqrt(x * x + 1.0); s = n * o; t = p - q
          u = a * q + b * r - c * s + d * t
          v = (e - u) / (f + 1.0)
          [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v,
           u + v, v - u, u * a, b / v, -t, t.to_i]
        end
        r = nil
        30.times { |i| r = many(i * 0.75 + 1.0) }
        r + many(-3.5)
        "##,
    );
}
