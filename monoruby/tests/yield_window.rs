//! One argument taken apart by a block that runs without a frame.
//!
//! `yield x` and `yield(*xs)` into `{ |a, b| .. }` are not simple calls:
//! which parameter gets what depends on the value. When the block's body
//! needs no frame, the JIT still runs it in a window of the yielding
//! frame, and the expansion fills the window's parameter slots in line
//! (`AsmInst::YieldExpandWindow`, `frameless_call::yield_expand_eligible`):
//! the elements of an Array, or the value itself when its class never
//! converts with `to_ary`. So does `yield(*xs)` into `{ |a| .. }`, which
//! takes the elements one for one, and `yield(x, *xs)` (`yield_splat`). Everything else — a value that has to be asked,
//! a splat operand that is not an Array, a splatted Array ending in a
//! `ruby2_keywords` Hash — leaves for the interpreter, which performs the
//! yield, and a site that keeps leaving is recompiled with a framed block.
//!
//! These tests pin what the block receives for every kind of value, that
//! a value the in-line expansion cannot bind arrives correctly at a site
//! compiled long before (also in the middle of an iterator that has no
//! frame either, after the block has already run), and that a `to_ary`
//! defined afterwards is seen.
extern crate monoruby;
use monoruby::tests::*;

/// Results holding objects are compared as `inspect` strings with the
/// addresses taken out (`show`). Every scenario has yield sites of its
/// own (`A1` .. `A8`): a site that met a value it could not bind in line
/// is stamped, and yields to a framed block from then on.
const PRELUDE: &str = r##"
    class Sub < Array; end
    class Conv
      def initialize(a) = @a = a
      def to_ary = @a
    end
    class NilConv; def to_ary = nil; end
    class BadConv; def to_ary = 1; end
    class Mm
      def respond_to_missing?(n, p = false) = n == :to_ary
      def method_missing(n, *a) = n == :to_ary ? [:mm, 1] : super
    end
    St = Struct.new(:a, :b)
    def r2k(*a) = a
    ruby2_keywords :r2k
    R2K = r2k(1, k: 2)
    R2K1 = r2k(k: 2)
    PAIRS = [[1, 2], [3, 4], [5, 6]]
    MID = [[1, 2], Conv.new([:x, :y]), [5, 6], Mm.new, [7]]
    MIDS = [[1, 2], R2K, [5, 6], 9, [7], nil, [[8, 9]]]
    VALS = [
      [1, 2], [1], [], [1, 2, 3], [nil, nil], [[1, 2], 3], [[1, 2]], 1, nil, :s, 1.5, true, false, "str",
      Sub[4, 5], Sub[], Conv.new([7, 8]), Conv.new([]), Conv.new(Sub[9]), NilConv.new, Mm.new, St.new(1, 2),
      {a: 1}, [{a: 1}], [1, {a: 1}], R2K, R2K1, 2**70, 1..2, Object, [1, 2, 3, 4, 5, 6, 7, 8, 9, 10],
      Array.new(40) { |i| i }, BadConv.new,
    ]

    def show(v) = v.inspect.gsub(/0x[0-9a-f]+/, "0x")

    def t
      yield
    rescue => e
      [e.class, e.message[0, 60]]
    end

    class Y
      def one(a) = yield(a)
      def spl(a) = yield(*a)
      def one_after(a)
        @n = (@n || 0) + 1
        yield(a)
      end
      def spl_after(a)
        @n = (@n || 0) + 1
        yield(*a)
      end
      def twice(a)
        x = yield(a)
        y = yield(a)
        [x, y]
      end
    end
    O = Y.new

    class A1; def one(a) = yield(a); end
    O1 = A1.new
    def s1(v) = O1.one(v) { |a, b| [a, b] }

    class A2; def spl(a) = yield(*a); end
    O2 = A2.new
    def s2(v) = O2.spl(v) { |a, b| [a, b] }

    class A3
      def each_v(vs)
        i = 0
        while i < vs.size
          yield vs[i]
          i += 1
        end
        i
      end
      def each_s(vs)
        i = 0
        while i < vs.size
          yield(*vs[i])
          i += 1
        end
        i
      end
    end
    O3 = A3.new
    def s3(vs)
      acc = []
      n = O3.each_v(vs) { |a, b| acc << a << b }
      [n, acc]
    end
    def s3s(vs)
      acc = []
      n = O3.each_s(vs) { |a, b| acc << a << b }
      [n, acc]
    end

    def s4(vs)
      acc = []
      vs.each { |a, b| acc << [a, b] }
      acc + vs.map { |a, b| b } + [vs.count { |a, b| b }] + vs.select { |a, b| a == 5 }
    end

    class A5; def one(a) = yield(a); end
    O5 = A5.new
    def s5(v) = O5.one(v) { |a, b| [a.class.name.to_s[0, 3], b] }

    class A6; def one(a) = yield(a); end
    O6 = A6.new
    def s6(v, f)
      g = f * 1.5
      r = O6.one(v) { |a, b| a.to_f + (b || 0) + g }
      r + g + f
    end

    class A7; def one(a) = yield(a); def spl(a) = yield(*a); end
    O7 = A7.new
    def s7(v)
      O7.one(v) { |a, b| raise ArgumentError, "#{a}/#{b}" if a == :bad; [b, a] }
    rescue => e
      [e.class, e.message, e.backtrace.size > 1]
    end
    def s7b(v) = O7.spl(v) { |a, b, c| v.clear; [a, b, c] }
    def s7c
      a = [1, 2]
      r = O7.one(a) { |x, y| a << 3; a[0] = 9; [x, y] }
      [r, a]
    end
    def s7d
      s = 0
      [[1, 2], [3, 4]].each { |a, b| s += a * b }
      O7.spl([5, 6]) { |a, b| s += a * b }
      s
    end

    class A8; def spl(a) = yield(*a); def none(a) = yield(*a); end
    O8 = A8.new
    def s8(v) = O8.spl(v) { |a| [a] }
    def s8n(v) = O8.none(v) { 7 }
"##;

/// A loop that only has to pass the compile thresholds.
fn warm() -> usize {
    if cfg!(feature = "gc-stress") { 30 } else { 150 }
}

/// A loop that has to pass the miss count of a recompile exit in a
/// specialized frame (`COUNT_DEOPT_RECOMPILE_SPECIALIZED`).
fn misses() -> usize {
    if cfg!(feature = "gc-stress") { 55 } else { 70 }
}

#[test]
fn every_value_into_every_block() {
    run_test_with_prelude(
        r##"
        out = []
        4.times do
          VALS.each do |v|
            out << show([
              t { O.one(v) { |a, b| [a, b] } },
              t { O.one(v) { |a, b, c| [a, b, c] } },
              t { O.one(v) { |a, b, c, d| [d, c, b, a] } },
              t { O.spl(v) { |a, b| [a, b] } },
              t { O.spl(v) { |a, b, c| [a, b, c] } },
              t { O.one_after(v) { |a, b| [a, b] } },
              t { O.spl_after(v) { |a, b| [a, b] } },
              t { O.twice(v) { |a, b| [b, a] } },
              t { O.spl(v) { |a| [a] } },
              t { O.spl(v) { 7 } },
            ])
          end
        end
        out.uniq
        "##,
        PRELUDE,
    );
}

#[test]
fn a_value_to_ask_arrives_late() {
    run_test_with_prelude(
        &format!(
            r##"
        {warm}.times {{ s1([1, 2]) }}
        r = [s1(Conv.new([:c, :d])), s1([3]), s1(Mm.new), s1("x"), s1(nil), s1(7), s1(Sub[1, 2])]
        {misses}.times {{ s1(Conv.new([1, 2])) }}
        {warm}.times {{ s1([1, 2]) }}
        show(r + [s1(Conv.new([:c, :d])), s1([3, 4])])
        "##,
            warm = warm(),
            misses = misses()
        ),
        PRELUDE,
    );
}

#[test]
fn a_splat_that_is_not_a_plain_array_arrives_late() {
    run_test_with_prelude(
        &format!(
            r##"
        {warm}.times {{ s2([1, 2]) }}
        r = [s2(R2K), s2(nil), s2(5), s2(Conv.new([8, 9])), s2([Conv.new([8, 9])]), s2([[1, 2]]),
             s2(Sub[3, 4]), s2([]), s2({{a: 1}}), s2(1..3), s2(R2K1)]
        {misses}.times {{ s2(R2K); s2(nil) }}
        {warm}.times {{ s2([1, 2]) }}
        show(r + [s2(R2K), s2([5, 6, 7])])
        "##,
            warm = warm(),
            misses = misses()
        ),
        PRELUDE,
    );
}

/// `yield(*xs)` into a block that does not take a lone value apart: the
/// elements one for one, also when the one element is an Array.
#[test]
fn a_splat_into_one_parameter() {
    run_test_with_prelude(
        &format!(
            r##"
        {warm}.times {{ s8([1, 2]); s8n([1]) }}
        r = [s8([]), s8([1]), s8([[1, 2]]), s8([[1, 2], 3]), s8(Sub[4, 5]), s8([nil]), s8([Conv.new([8, 9])]),
             s8(R2K), s8(R2K1), s8(nil), s8(5), s8(Conv.new([8, 9])), s8({{a: 1}}), s8(1..3), s8([{{a: 1}}]),
             s8n([]), s8n([1, 2, 3]), s8n(R2K), s8n(nil), s8n(5)]
        {misses}.times {{ s8(R2K); s8(nil); s8n(R2K1); s8n(5) }}
        {warm}.times {{ s8([1, 2]); s8n([1]) }}
        show(r + [s8(R2K), s8([5, 6, 7]), s8n(R2K), s8n([])])
        "##,
            warm = warm(),
            misses = misses()
        ),
        PRELUDE,
    );
}

/// The iterator has no frame either. A value in the middle makes both
/// real frames: what the block did before stays done, and the rest of
/// the loop still runs.
#[test]
fn in_the_middle_of_an_iterator() {
    run_test_with_prelude(
        &format!(
            r##"
        {warm}.times {{ s3(PAIRS); s3s(PAIRS) }}
        r = [s3(MID), s3s(MIDS)]
        {misses}.times {{ s3(MID); s3s(MIDS) }}
        {warm}.times {{ s3(PAIRS); s3s(PAIRS) }}
        show(r + [s3(MID), s3s(MIDS), s3(PAIRS), s3s(PAIRS)])
        "##,
            warm = warm(),
            misses = misses()
        ),
        PRELUDE,
    );
}

#[test]
fn builtin_iterators() {
    run_test_with_prelude(
        &format!(
            r##"
        {warm}.times {{ s4(PAIRS) }}
        r = [s4(MID), s4(PAIRS)]
        {misses}.times {{ s4(MID) }}
        h = {{a: 1, b: 2}}
        show(r + [s4(MID), s4(PAIRS), h.map {{ |k, v| [v, k] }}, PAIRS.find {{ |a, b| a + b == 7 }},
                  PAIRS.each_slice(2).map {{ |x, y| [x, y] }},
                  [[1, [2, 3]], [4, [5, 6]]].map {{ |a, (b, c)| a + b + c }}])
        "##,
            warm = warm(),
            misses = misses()
        ),
        PRELUDE,
    );
}

/// `to_ary` appears after the code is compiled: on a class the site had
/// asked about, and on Integer, which it binds without asking.
#[test]
fn to_ary_defined_afterwards() {
    run_test_with_prelude(
        &format!(
            r##"
        k = Class.new
        l = k.new
        {warm}.times {{ s5(l); s5(1); s5([1, 2]) }}
        r = [s5(l), s5(1)]
        k.class_eval {{ def to_ary = [:late, 2] }}
        r << s5(l) << s5(1) << s5([1, 2])
        {misses}.times {{ s5(l); s5(1) }}
        r << s5(l)
        Integer.class_eval {{ def to_ary = [self, :int] }}
        r << s5(1) << s5(l) << s5([1, 2])
        {misses}.times {{ s5(1) }}
        r << s5(1)
        Integer.send(:remove_method, :to_ary)
        r << s5(1) << s5(l)
        "##,
            warm = warm(),
            misses = misses()
        ),
        PRELUDE,
    );
}

/// Floats are live in registers across the yield: the question about the
/// value is a call, and the exit after it writes them back.
#[test]
fn floats_live_across_the_yield() {
    run_test_with_prelude(
        &format!(
            r##"
        {warm}.times {{ s6([1, 2.5], 2.0) }}
        r = [s6([1, 2.5], 2.0), s6(Conv.new([1, 2.5]), 2.0), s6("3", 2.0), s6([4], 0.5)]
        {misses}.times {{ s6(Conv.new([1, 2.5]), 2.0); s6("3", 0.25) }}
        r + [s6([1, 2.5], 2.0), s6(Conv.new([1, 2.5]), 2.0), s6("3", 2.0)]
        "##,
            warm = warm(),
            misses = misses()
        ),
        PRELUDE,
    );
}

/// The block raises, changes the Array it was given the elements of, is
/// given far more elements than it takes, and reaches its outer locals.
#[test]
fn what_the_block_does() {
    run_test_with_prelude(
        &format!(
            r##"
        big = Array.new(1000) {{ |i| i }}
        {warm}.times {{ s7([1, 2]); s7b([1, 2, 3]); s7c; s7d }}
        [s7([:bad, 1]), s7([1, 2]), s7(big), s7b(big.dup), s7b([1]), s7c, s7d]
        "##,
            warm = warm()
        ),
        PRELUDE,
    );
}

/// A lambda literal given with `&` counts its arguments: the elements of
/// a splat are not handed to it as to a block (#2981).
#[test]
fn a_lambda_literal_counts_its_arguments() {
    run_test_with_prelude(
        &format!(
            r##"
        r = nil
        {warm}.times do
          r = [
            try {{ l_rest(1, 2, &->(a) {{ a }}) }},
            try {{ l_one([1, 2], &->(a) {{ a }}) }},
            try {{ l_rest([1, 2], &->(a, b) {{ a }}) }},
            try {{ l_one([[1, 2]], &->(a, b) {{ a }}) }},
            try {{ l_rest(&->(a) {{ a }}) }},
            try {{ l_lone([1, 2], &->(a, b) {{ a }}) }},
            l_rest(1, &->(a) {{ a }}),
            l_one([1, 2], &->(a, b) {{ [a, b] }}),
            l_rest(1, 2, &->(a, b = 5) {{ [a, b] }}),
            l_rest(1, 2, &->(*a) {{ a }}),
            l_lone([1, 2], &->(a) {{ a }}),
            l_rest(1, 2) {{ |a| a }},
            l_one([1, 2]) {{ |a, b, c| [a, b, c] }},
          ]
        end
        r
        "##,
            warm = warm()
        ),
        r##"
        def l_rest(*a) = yield(*a)
        def l_one(a) = yield(*a)
        def l_lone(a) = yield(a)
        def try
          yield
        rescue StandardError => e
          [e.class, e.message]
        end
        "##,
    );
}
