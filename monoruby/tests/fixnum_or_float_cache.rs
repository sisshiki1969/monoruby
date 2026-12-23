//! A local that is an Integer on one way into a merge and a Float held
//! in a float register on the other: `t = pred ? 7 : x`. After the merge
//! the register holds `t` as a float whichever it is, and the slot holds
//! the boxed value.
//!
//! An operator compiled for a Float `t` (the pair in the site's inline
//! cache) used to read that register without asking what the boxed value
//! is, so with an Integer in `t` it answered what a Float gives: `7 + 1`
//! was `8.0` (#2784).

extern crate monoruby;
use monoruby::tests::*;

/// The issue's script, for the operators that answered a Float (`+`,
/// `-`, `%`, and `**` with `t` as the exponent). Each method is first
/// compiled while `t` is always the Integer, then called with both.
#[test]
fn integer_operand_of_a_float_compiled_operator() {
    run_test(
        r##"
        A = [0.5, 1.5, 2.5] unless defined?(A)
        def add(s, i)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          t + 1
        end
        def sub(s, i)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          t - 1
        end
        def mod(s, i)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          t % 4
        end
        def rpow(s, i)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          2 ** t
        end
        60.times { |i| add(2, i % 3); sub(2, i % 3); mod(2, i % 3); rpow(2, i % 3) }
        r = []
        60.times { |i| r << add(i, i % 3) << sub(i, i % 3) << mod(i, i % 3) << rpow(i, i % 3) }
        r
        "##,
    );
}

/// The other operators and both operand orders, with an Integer literal
/// and with an argument that is an Integer or a Float on the other side.
#[test]
fn operators_on_a_fixnum_or_float_local() {
    run_test(
        r##"
        A = [0.5, 1.5, 2.5] unless defined?(A)
        def lit(s, i)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          [1 + t, 10 - t, t * 2, 2 * t, t / 2, 15 / t, t ** 2, -t, t.abs, t < 8, t == 7, 7 == t, t <=> 7, t + 0.5, 0.5 + t]
        end
        def var(s, i, k)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          [t + k, k + t, t - k, k - t, t * k, k * t, t / k, k / t, t < k, k < t, t == k]
        end
        60.times { |i| lit(2, i % 3); var(2, i % 3, 3) }
        r = []
        60.times { |i| r << lit(i, i % 3) << var(i, i % 3, i % 5 == 0 ? 2.0 : 3) }
        r
        "##,
    );
}

/// An Integer too large for a fixnum result, and the float functions
/// that take the register as it is.
#[test]
fn overflow_and_float_functions() {
    run_test(
        r##"
        A = [0.5, 1.5, 2.5] unless defined?(A)
        def big(s, i)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          t + 4611686018427387903
        end
        def fns(s, i)
          x = A[i]
          u = x * 2.0
          t = s.even? ? 7 : x
          [Math.sqrt(t), t.floor, t.to_i, t.to_s, t.zero?]
        end
        60.times { |i| big(2, i % 3); fns(2, i % 3) }
        r = []
        60.times { |i| r << big(i, i % 3) << fns(i, i % 3) }
        r
        "##,
    );
}

/// `Integer ** Float` loads its base and then its exponent into float
/// registers. With the pool short of registers (`stress-spill-pool`) the
/// second load was handed the first one's register, and `n ** t` answered
/// `t ** t`. No Integer-or-Float local here: `t` is a Float on both ways.
#[test]
fn integer_power_of_a_float_keeps_its_base() {
    run_test(
        r##"
        A = [0.5, 1.5, 2.5] unless defined?(A)
        def pw(n, i)
          x = A[i]
          u = x * 2.0
          t = n.even? ? 1.5 : x
          r = n ** t
          [r, u]
        end
        r = []
        90.times { |i| r << pw(i + 2, i % 3) }
        r
        "##,
    );
}

/// A comparison of a Float with an Integer is exact in Ruby, and the
/// float of a fixnum beyond `2**53` is not that fixnum. After `a - b` has
/// put `b` in a float register as whichever it is, a comparison compiled
/// for a Float `b` compared that float: `2.0**53 < 2**53 + 1` was false.
#[test]
fn comparison_with_a_fixnum_beyond_f64_precision() {
    run_test(
        r##"
        def cmp(a, b)
          d = a - b
          [a < b, a <= b, a > b, a >= b, a == b, a != b, a <=> b, b < a, b == a, b <=> a, d]
        end
        b = [1, 2.5, 3, 0.5]
        200.times { |i| cmp(1.0, b[i & 3]) }
        [
          cmp(9007199254740992.0, 9007199254740993),
          cmp(-9007199254740992.0, -9007199254740993),
          cmp(1.0, 1),
          cmp(1.0, 0.5),
        ]
        "##,
    );
}
