//! Integer value ranges in the JIT (`doc/jit_int_range.md`).
//!
//! The abstract state records, for a fixnum slot, how many low bits a
//! non-negative value can occupy and whether it sits below some other
//! fixnum. Compiled code then drops the negative-index fix-up of
//! `Array#[]` / `#[]=` and the overflow check of `+` / `-` where the
//! ranges prove them dead. Every scenario here checks that a proof holds
//! only where it should: values at the fixnum boundary still promote to
//! Bignum, and negative indices still count from the end — against CRuby.

extern crate monoruby;
use monoruby::tests::*;

/// `while i < a.size`: the index is non-negative and below the length.
#[test]
fn loop_index_below_size() {
    run_test(
        r##"
        a = (1..40).to_a
        i = 0
        s = 0
        while i < a.size
          s += a[i]
          a[i] = s
          i += 1
        end
        [s, a[-1], a[0]]
        "##,
    );
}

/// A test against a negative bound proves nothing about the sign: the
/// index still counts from the end.
#[test]
fn negative_index_still_normalized() {
    run_test(
        r##"
        a = (1..10).to_a
        res = []
        i = 5
        while i > -8
          res << a[i]
          a[i] = i
          i -= 1
        end
        [res, a]
        "##,
    );
}

/// Non-negative operands whose sum leaves the fixnum range: the add keeps
/// its overflow check.
#[test]
fn nonneg_sum_still_overflows() {
    run_test(
        r##"
        def f(x, y)
          if x >= 0 && y >= 0
            x + y
          else
            x - y
          end
        end
        m = 2**62 - 1
        res = []
        30.times { |i| res << f(i, i) }
        res << f(m, m) << f(m, 1) << f(-m - 1, m)
        res
        "##,
    );
}

/// Masked operands cannot overflow; a non-negative difference cannot
/// either, whatever its sign.
#[test]
fn masked_and_difference() {
    run_test(
        r##"
        def g(x, y)
          a = x & 0xff
          b = y & 0xffff
          c = (x >> 40) + (y >> 40)
          d = a - b
          e = x % 1000 + y % 7
          [a + b, c, d, e, (a << 3) + b, x[3..6] + y[0]]
        end
        m = 2**62 - 1
        res = []
        30.times { |i| res << g(i * 997, i * 31) }
        res << g(m, m) << g(-m - 1, m) << g(m, -1)
        res
        "##,
    );
}

/// `x <= max` leaves `x + 1` unproven: at the largest fixnum it promotes.
#[test]
fn le_bound_at_fixnum_max() {
    run_test(
        r##"
        m = 2**62 - 1
        res = []
        i = m - 3
        while i <= m
          res << i + 1
          i += 1
        end
        res << i
        j = m - 3
        while j < m
          j += 1
        end
        res << j << j + 1
        res
        "##,
    );
}

/// The immediate form: subtracting from a non-negative value stays a
/// fixnum, adding to one below a bound too, and neither proof leaks to a
/// negative operand.
#[test]
fn immediate_forms() {
    run_test(
        r##"
        def h(x)
          r = []
          if x >= 0
            r << x - 1073741824 << x - 1
          end
          if x < 1000
            r << x + 1
          end
          r << x + 1
        end
        m = 2**62 - 1
        res = []
        30.times { |i| res << h(i * 50) }
        res << h(m) << h(-m - 1) << h(999) << h(0)
        res
        "##,
    );
}

/// Ranges carried into a specialized callee are part of its identity: a
/// call with an unproven argument gets its own body.
#[test]
fn range_in_specialized_args() {
    run_test(
        r##"
        def callee(a, x)
          a[x] + x + x
        end
        a = (0..300).to_a
        m = 2**62 - 1
        res = []
        40.times { |i| res << callee(a, i & 0xff) }
        40.times { |i| res << callee(a, -1 - (i & 0x7f)) }
        res << callee([1, 2], -1)
        res.sum
        "##,
    );
}

/// The range survives the loop back edge only as far as both paths agree.
#[test]
fn join_at_loop_head() {
    run_test(
        r##"
        a = (0..63).to_a
        x = 5
        res = []
        k = 0
        while k < 60
          res << a[x]
          x = if k.even? then (x * 3) & 63 else -(k % 7) - 1 end
          k += 1
        end
        res
        "##,
    );
}

/// Division by a power-of-two constant compiles to an arithmetic shift:
/// the quotient is floored for negative dividends, exact at the fixnum
/// boundary, and a non-negative dividend's range carries over (the
/// quotient indexes an array below without a fix-up).
#[test]
fn div_by_power_of_two() {
    run_test(
        r##"
        PAGE = 65536
        a = (0..40).to_a
        out = []
        [0, 1, -1, 3, -3, 65535, 65536, -65536, -65537, 123456789, -123456789,
         (1 << 62) - 1, -(1 << 62)].each do |x|
          out << [x / PAGE, x / 2, x / 4, x / (1 << 61), x / 1]
          y = x & 0xff
          out << a[y / 8]
        end
        out << [7.5 / 2, 2**70 / PAGE, -(2**70) / 2]
        out
        "##,
    );
}

/// `&` / `|` / `^` with a fixnum constant on either side compile to an
/// immediate applied to the tagged value: negative constants, the edge of
/// the 32-bit immediate, constants past it (register form), values at the
/// fixnum boundary, and a masked index whose range bounds an array access.
#[test]
fn bitwise_immediate_forms() {
    run_test(
        r##"
        a = [10, 20, 30, 40]
        out = []
        [0, 1, -1, 2, 255, 256, -256, 12345678, -12345678, (1 << 62) - 1,
         -(1 << 62), 0x7fff_ffff].each do |x|
          out << [x & 1, x & 255, 1 & x, x | 4, 8 | x, x ^ 3, 5 ^ x, x & -2,
                  x | -8, x ^ -1, x & 0x3fff_ffff, x & 0x4000_0000,
                  x ^ (1 << 30), x & 0xffffffff, -(1 << 30) ^ x]
          out << a[x & 3]
        end
        out
        "##,
    );
}
