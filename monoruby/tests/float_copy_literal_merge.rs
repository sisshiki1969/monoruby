//! A merge where one way in has two locals on one float register (a
//! copy takes its source's register) and another has one of them as a
//! literal: `t = c` on one arm of a branch, `t = 1.5` (or a copy of a
//! local that is a float constant) on the other.
//!
//! The merge used to leave `t` and `c` on the one register, so the
//! literal's edge loaded the literal into it and `c` read as the
//! literal after the branch (#2703).

extern crate monoruby;
use monoruby::tests::*;

/// The issue's script. `mix` is inlined into the block, where `y` is the
/// constant `2.0`; in `mix2` the constant comes from arithmetic on it.
/// The method is called with both parities, since only a call through
/// the true arm takes the edge that brings the literal.
#[test]
fn copy_of_a_float_against_a_constant_argument() {
    run_test(
        r##"
        def mix(s, x, y)
          b = y
          c = x
          t = s.even? ? b : c
          [b, c, t]
        end
        def mix2(s, x, y)
          b = y + 0.25
          c = x - y
          t = if s.zero? then b else c end
          [b, c, t]
        end
        r = []
        40.times { |i| r << mix(2, i.to_f, 2.0) }
        40.times { |i| r << mix(i, i.to_f, 2.0) }
        40.times { |i| r << mix2(0, i.to_f, 2.0) }
        40.times { |i| r << mix2(i % 3, i.to_f, 2.0) }
        r
        "##,
    );
}

/// The literal written in the method itself, on either arm, and both
/// arms a literal with two copies of one local (`two`: each of `c` and
/// `d` leaves the shared register).
#[test]
fn copy_of_a_float_against_a_literal() {
    run_test(
        r##"
        def lit_true(s, x)
          c = x
          t = s.even? ? 1.5 : c
          [c, t]
        end
        def lit_false(s, x)
          c = x
          t = s.even? ? c : 1.5
          [c, t]
        end
        def two(s, x)
          u = x + 1.0
          c = u
          d = u
          if s.even?
            c = 1.25
            d = 2.5
          end
          [c, d, u]
        end
        def same(s, x)
          u = x + 1.0
          c = u
          d = u
          if s.even?
            c = 1.25
            d = 1.25
          end
          [c + d, u]
        end
        r = []
        40.times { |i| r << lit_true(2, i.to_f) << lit_false(3, i.to_f) << two(2, i.to_f) << same(2, i.to_f) }
        40.times { |i| r << lit_true(i, i.to_f) << lit_false(i, i.to_f) << two(i, i.to_f) << same(i, i.to_f) }
        r
        "##,
    );
}

/// The same with a local that is boxed in its slot and cached in a
/// register (an element of an Array read as a float): the register is
/// what a float read after the merge takes, so `c + 0.25` and
/// `x - 0.25` are what show a literal loaded over it. A Float literal
/// and an Integer one (the cache then holds either).
#[test]
fn copy_of_a_cached_float_against_a_literal() {
    run_test(
        r##"
        $a = [0.5, 1.5, 2.5]
        def flo(s, i)
          x = $a[i]
          u = x * 2.0
          c = x
          t = s.even? ? 1.5 : c
          [c + 0.25, t, u, x - 0.25]
        end
        def int(s, i)
          x = $a[i]
          u = x * 2.0
          c = x
          t = s.even? ? 7 : c
          [c + 0.25, t, u, x - 0.25]
        end
        r = []
        40.times { |i| r << flo(2, i % 3) << int(2, i % 3) }
        40.times { |i| r << flo(i, i % 3) << int(i, i % 3) }
        r
        "##,
    );
}

/// With every float register taken (five floats live across the branch:
/// more than the two registers of `stress-spill-pool`; `wide` has more
/// than the usual fourteen), the local that leaves the shared register
/// gets a spill slot of its own.
#[test]
fn no_register_free_at_the_merge() {
    run_test(
        r##"
        def few(s, x)
          p0 = x + 0.5
          p1 = x * 0.5
          p2 = x - 0.5
          c = x
          t = s.even? ? 1.5 : c
          [c, t, p0, p1, p2, c + p0 + p1 + p2]
        end
        def wide(s, x)
          f0 = x + 0.5; f1 = x + 1.5; f2 = x + 2.5; f3 = x + 3.5
          f4 = x + 4.5; f5 = x + 5.5; f6 = x + 6.5; f7 = x + 7.5
          f8 = x + 8.5; f9 = x + 9.5; fa = x + 10.5; fb = x + 11.5
          fc = x + 12.5; fd = x + 13.5; fe = x + 14.5
          c = x
          t = s.even? ? 1.5 : c
          [c, t, c * 2.0, f0 + f1 + f2 + f3 + f4 + f5 + f6 + f7 + f8 + f9 + fa + fb + fc + fd + fe]
        end
        r = []
        40.times { |i| r << few(2, i.to_f) << wide(2, i.to_f) }
        40.times { |i| r << few(i, i.to_f) << wide(i, i.to_f) }
        r
        "##,
    );
}

/// At a loop head: the entry has `c` as a copy of `x`, the back edge as
/// a literal or the other way round.
#[test]
fn copy_against_a_literal_at_a_loop_head() {
    run_test(
        r##"
        def lp(n, x)
          b = 2.0
          c = x
          t = 0.0
          i = 0
          while i < n
            t = i.even? ? b : c
            c += 1.0 if i == n - 1
            i += 1
          end
          [b, c, t, x]
        end
        def lp2(n, x)
          c = x
          s = 0.0
          i = 0
          while i < n
            s += c + x
            c = 0.25
            i += 1
          end
          [c, s, x]
        end
        def lp3(n, x)
          c = 0.25
          d = 0.25
          s = 0.0
          i = 0
          while i < n
            s += c + d
            c = x
            d = x
            d = 0.5 if i.odd?
            i += 1
          end
          [c, d, s, x]
        end
        r = []
        8.times { |i| r << lp(200, i + 7.5) << lp(201, i + 7.5) << lp2(200, i + 0.5) << lp3(200, i + 0.5) << lp3(201, i + 0.5) }
        r
        "##,
    );
}
