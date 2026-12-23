//! One value yielded to a block with several parameter slots.
//!
//! `yield x` into `{ |a, b| .. }` auto-splats `x` when it is an Array, asks
//! an object that answers `to_ary`, and otherwise binds `x` to the first
//! parameter. Only the first two need any work, and nearly every value is
//! of the third kind, so that one is bound without the general binder:
//!
//! - by the runtime binders themselves (`bind_lone_block_arg`), which the
//!   interpreter, `Proc#call` and the builtins written in Rust go through;
//! - by the JIT through the site's scalar twin when it knows the value's
//!   class (`JitContext::yield_lone_arg`), as a simple call;
//! - by the JIT's `YieldArrayExpand` lowering when it does not, with a
//!   question to the runtime for a heap value and none for an immediate.
//!
//! Each of those rests on "this class never converts with `to_ary`", which
//! a later definition can undo. These tests pin the binding for every kind
//! of value and block shape, and that such a definition is seen by code
//! that is already compiled.
extern crate monoruby;
use monoruby::tests::*;

/// Classes and drivers shared by the tests. Results holding objects are
/// compared as `inspect` strings (the harness reads CRuby's answer back as
/// a literal). `lp*` yield a value whose class
/// the compiler knows (a counter, a literal, a constant); `each1` yields the
/// elements of an Array, whose classes it does not.
const PRELUDE: &str = r##"
    def lpi(n = 40)
      i = 0
      r = nil
      while i < n
        r = yield i
        i += 1
      end
      r
    end
    def lpf(n = 40)
      i = 0
      r = nil
      while i < n
        r = yield i * 0.5
        i += 1
      end
      r
    end
    def lpv(v, n = 40)
      i = 0
      r = nil
      while i < n
        r = yield v
        i += 1
      end
      r
    end
    def lpnil = lpv(nil) { |a, b| [a, b] }
    def lplit(n = 40)
      i = 0
      r = nil
      while i < n
        r = [(yield :sym), (yield "str"), (yield true), (yield nil), (yield 1.5), (yield 2**70)]
        i += 1
      end
      r
    end
    def each1(a)
      i = 0
      r = []
      while i < a.size
        r << yield(a[i])
        i += 1
      end
      r
    end
    class Plain; def inspect = "#<Plain>"; end
    class WithAry; def to_ary = [7, 8, 9]; def inspect = "#<WithAry>"; end
    class NilAry; def to_ary = nil; def inspect = "#<NilAry>"; end
    class BadAry; def to_ary = 1; def inspect = "#<BadAry>"; end
    class Missing
      def method_missing(n, *a) = n == :to_ary ? [5, 6] : super
      def respond_to_missing?(n, p = false) = n == :to_ary || super
      def inspect = "#<Missing>"
    end
    class SubAry < Array; end
    class Churn
      def initialize(i) = @i = i
      def to_ary
        GC.start if @i % 16 == 0
        [@i.to_s, "x" * (@i % 7)]
      end
    end
    PLAIN = Plain.new
    WITH = WithAry.new
    NILA = NilAry.new
    BAD = BadAry.new
    VALUES = [
      1, 1.5, :s, nil, true, false, "str", 2**70, 1r, PLAIN, WITH, NILA,
      Missing.new, [1, 2], [], [[3, 4]], [1, 2, 3, 4, 5, 6, 7], SubAry[1, 2, 3], { a: 1 }, 1..2,
    ]
"##;

/// *code* as the body of a method called until it is compiled: its
/// `yield`s are then specialized for the literal blocks written in it.
fn hot(code: &str) {
    run_test_with_prelude("t", &format!("{PRELUDE}\ndef t\n{code}\nend"));
}

/// One run of *code* after the prelude, for the tests that redefine
/// methods and so do their own warm-up.
fn once(code: &str) {
    run_test_once(&format!("{PRELUDE}\n{code}"));
}

#[test]
fn known_class_every_block_shape() {
    hot(r#"
        [
          lpi { |a, b| [a, b] },
          lpi { |a, b, c| [a, b, c] },
          lpi { |a, *r| [a, r] },
          lpi { |a, b = (a + 1)| [a, b] },
          lpi { |a, (b, c)| [a, b, c] },
          lpi { |a, *r, z| [a, r, z] },
          lpi { |a, b = 5, *r, z, k: 1| [a, b, r, z, k] },
          lpi { |a, | [a] },
          lpi { |*a, b| [a, b] },
          lpi { |(a, b), c| [a, b, c] },
          lpi { |a, b, &blk| [a, b, blk] },
          lpi { |a, b, **kw| [a, b, kw] },
          lpf { |a, b| [a, b] },
          lpf { |a, *r| [a + 1.0, r] },
          lplit { |a, b| [a, b] },
          lplit { |a, *r| [a, r] },
          lpv(PLAIN) { |a, b| [a, b] },
          lpnil,
        ].inspect
        "#);
}

/// The block's first parameter keeps the type the yield proved and the
/// others are nil: arithmetic on them is compiled against that.
#[test]
fn known_class_block_uses_its_parameters() {
    hot(r#"
        s = 0
        t = 0.0
        lpi(300) { |a, b| s += a * 2 + (b.nil? ? 1 : 100) }
        lpf(300) { |a, b| t += a * 2.0; t += 1.0 if b }
        lpi(300) { |a, *r| s += a + r.size }
        lpi(300) { |a, b = (a * 3)| s += b }
        [s, t]
        "#);
}

#[test]
fn unknown_class_every_value() {
    hot(r#"
        [
          each1(VALUES) { |a, b| [a, b] },
          each1(VALUES) { |a, b, c| [a, b, c] },
          each1(VALUES) { |a, *r| [a, r] },
          each1(VALUES) { |a, b = 5| [a, b] },
          each1(VALUES) { |a, (b, c)| [a, b, c] },
          each1(VALUES) { |a, *r, z| [a, r, z] },
          each1(VALUES) { |a, b, k: 1| [a, b, k] },
          each1(VALUES) { |a, | [a] },
          each1(VALUES) { |*a, b| [a, b] },
          each1(VALUES) { |(a, b), c| [a, b, c] },
        ].inspect
        "#);
}

/// The same site reached with one kind of value at a time, so each leg of
/// the lowering (immediate, heap scalar, Array, the slow path) is the hot one.
#[test]
fn unknown_class_one_kind_at_a_time() {
    hot(r#"
        ints = (0...50).to_a
        flts = ints.map { |i| i * 0.25 }
        syms = [:a, :b, nil, true, false] * 10
        strs = ints.map(&:to_s)
        objs = Array.new(50) { PLAIN }
        arys = ints.map { |i| [i, i + 1] }
        conv = Array.new(50) { WITH }
        mixd = ints.map { |i| i.odd? ? i : [i, i] }
        [ints, flts, syms, strs, objs, arys, conv, mixd].map do |xs|
          each1(xs) { |a, b| [a, b] }.last(3)
        end.inspect
        "#);
}

#[test]
fn to_ary_that_does_not_give_an_array() {
    hot(r#"
        out = []
        [-> { lpv(BAD) { |a, b| [a, b] } },
         -> { each1([1, BAD]) { |a, b| [a, b] } },
         -> { proc { |a, b| [a, b] }.call(BAD) }].each do |f|
          begin
            f.call
          rescue TypeError => e
            out << e.message
          end
        end
        out
        "#);
}

/// Every definition that makes a class convert after the code that bound
/// its instances as scalars was compiled.
#[test]
fn to_ary_defined_after_warm_up() {
    once(
        r#"
        def hot_i = lpi { |a, b| [a, b] }
        def hot_f = lpf { |a, b| [a, b] }
        def hot_e = each1([1, :a, "s", nil, 1.5, true]) { |a, b| [a, b] }
        out = []
        40.times { hot_i; hot_f; hot_e }
        out << [hot_i, hot_f, hot_e]

        class Integer; def to_ary = [self, self * 2]; end
        out << [hot_i, hot_f, hot_e]
        40.times { hot_i; hot_e }
        out << [hot_i, hot_e]
        class Integer; remove_method :to_ary; end
        out << [hot_i, hot_f, hot_e]

        class Float
          def respond_to_missing?(n, p = false) = n == :to_ary || super
          def method_missing(n, *a) = n == :to_ary ? [self, :mm] : super
        end
        out << [hot_f, hot_e]
        40.times { hot_f; hot_e }
        out << [hot_f, hot_e]
        class Float; remove_method :respond_to_missing?; remove_method :method_missing; end
        out << [hot_f, hot_e]

        class Symbol; def to_ary = [to_s, 1]; end
        class NilClass; def to_ary = [:nil, :NIL]; end
        class String; def to_ary = chars; end
        class TrueClass; def to_ary = [:t, :T]; end
        out << hot_e << lplit { |a, b| [a, b] }
        40.times { hot_e }
        out << hot_e
        class Symbol; remove_method :to_ary; end
        class NilClass; remove_method :to_ary; end
        class String; remove_method :to_ary; end
        class TrueClass; remove_method :to_ary; end
        out << hot_e << lplit { |a, b| [a, b] }

        module Kernel; def to_ary = [:k, :K]; end
        out << [hot_i, hot_f, hot_e, lpv(PLAIN) { |a, b| [a, b] }]
        module Kernel; remove_method :to_ary; end
        out << [hot_i, hot_f, hot_e, lpv(PLAIN) { |a, b| [a, b] }]
        out.inspect
        "#,
    );
}

/// An object whose class never converts gets a `to_ary` of its own.
#[test]
fn singleton_to_ary_defined_after_warm_up() {
    once(
        r#"
        obj = Plain.new
        def hot_o(o) = lpv(o) { |a, b| [a.class, b] }
        def hot_c = lpv(PLAIN) { |a, b| [a.class, b] }
        def hot_e(o) = each1([o, 1, o]) { |a, b| [a.class, b] }
        out = []
        40.times { hot_o(obj); hot_c; hot_e(obj) }
        out << [hot_o(obj), hot_c, hot_e(obj)]
        def obj.to_ary = [:single, :ton]
        out << [hot_o(obj), hot_c, hot_e(obj)]
        other = Plain.new
        other.extend(Module.new { def to_ary = [:ext, :ended] })
        out << [hot_o(other), hot_e(other)]
        40.times { hot_o(obj); hot_o(other); hot_e(obj) }
        out << [hot_o(obj), hot_o(other), hot_o(Plain.new), hot_c, hot_e(obj)]
        out
        "#,
    );
}

/// The runtime binders: `Proc#call`, a `&proc` block, and iterators that
/// are native code (`Set#each`) or reach the block through a Proc.
#[test]
fn through_the_runtime_binders() {
    hot(r#"
        require "set"
        pr = proc { |a, b| [a, b] }
        rest = proc { |a, *r| [a, r] }
        opt = proc { |a, b = :dflt| [a, b] }
        [
          VALUES.map { |v| pr.call(v) },
          VALUES.map { |v| rest.call(v) },
          VALUES.map { |v| opt.(v) },
          VALUES.map { |v| pr.yield(v) },
          VALUES.map { |v| pr[v] },
          each1(VALUES, &pr),
          each1(VALUES, &rest),
          Set[1, :a, "s", [1, 2], nil].each.map { |a, b| [a, b] },
          Set[1, :a, "s", [1, 2], nil].map { |a, b| [a, b] },
          [1, [2, 3], :c].each_slice(1).map { |a, b| [a, b] },
          [1, [2, 3], WITH, NILA].each_entry.map { |a, b| [a, b] },
          3.times.map { |a, b| [a, b] },
          1.step(3).map { |a, *r| [a, r] },
          { a: 1 }.each_key.map { |a, b| [a, b] },
          (1..3).each_with_object([]) { |(a, b), acc| acc << [a, b] },
          lambda { |a, b = 2| [a, b] }.call([1, 2]),
          pr.call([9, 8, 7]),
          pr.call,
          pr.call(1, 2, 3),
        ].inspect
        "#);
}

/// `to_ary` runs Ruby while the block's frame is being filled: the value
/// and its answer stay alive across a collection in between.
#[test]
fn survives_a_collection() {
    hot(r#"
        strs = Array.new(60) { |i| "v#{i}" }
        conv = Array.new(60) { |i| Churn.new(i) }
        a = each1(strs) { |s, t| GC.start if s.end_with?("7"); [s.dup, t] }
        b = each1(conv) { |s, t| s + t }
        [a.last(3), b.last(3), a.size, b.size]
        "#);
}

/// "One value" is decided once the call site's splats are spread:
/// `yield(*[x])` and `yield(x, *[])` pass one value like `yield x`, so an
/// Array is spread and an object with `to_ary` is asked (#2713, #2719).
/// `Enumerable#map` hands its block the values of an element this way.
#[test]
fn one_value_left_by_a_splat() {
    run_test_with_prelude(
        "t",
        &format!(
            "{PRELUDE}{}",
            r#"
        def ys(v) = yield(*v)
        def ysx(x, v) = yield(x, *v)
        def yxs(v, x) = yield(*v, x)
        def yss(v, w) = yield(*v, *w)
        def t
          pr = proc { |a, b| [a, b] }
          rest = proc { |a, *r| [a, r] }
          one = proc { |a| a }
          lm = lambda { |a, b| [a, b] }
          [
            VALUES.map { |v| ys([v]) { |a, b| [a, b] } },
            VALUES.map { |v| ys([v]) { |a, *r| [a, r] } },
            VALUES.map { |v| ys([v]) { |a, b = :dflt, *r| [a, b, r] } },
            VALUES.map { |v| ys([v]) { |a| a.class } },
            VALUES.map { |v| ys([v]) { |*r| r.size } },
            VALUES.map { |v| ys([v], &pr) },
            VALUES.map { |v| ys([v], &rest) },
            VALUES.map { |v| ys([v], &one).class },
            VALUES.map { |v| ysx(v, []) { |a, b| [a, b] } },
            VALUES.map { |v| ysx(v, [], &pr) },
            VALUES.map { |v| yxs([], v) { |a, b| [a, b] } },
            VALUES.map { |v| yss([], [v]) { |a, b| [a, b] } },
            VALUES.map { |v| yss([v], []) { |a, b| [a, b] } },
            VALUES.map { |v| ysx(v, [9]) { |a, b| [a.class, b] } },
            VALUES.map { |v| ys([v, 9]) { |a, b| [a.class, b] } },
            VALUES.map { |v| ys(v) { |a, b| [a.class, b] } },
            ys([]) { |a, b| [a, b] },
            ys(nil) { |a, b| [a, b] },
            ys([NILA]) { |a, b| [a.class, b] },
            (ys([BAD]) { |a, b| [a, b] } rescue $!.class),
            (ys([[1, 2]], &lm) rescue $!.class),
            [1, [2, 3], WITH, NILA].each_entry.map { |a, b| [a, b] }.inspect,
            [1, [2, 3], WITH, NILA].each_entry.map { |a, *r| [a, r] }.inspect,
          ].inspect
        end
        "#
        ),
    );
}

/// Drivers and operands for `yield(*v)`: the value list is known only
/// once the Array is spread, which the JIT does in line (`YieldArrayExpand`
/// with a splat operand for a block written at the call, an element-by-
/// element copy for a block it does not know, `AsmInst::Yield::splat`).
const SPLAT: &str = r##"
    def ys(v, n = 40)
      i = 0
      r = nil
      while i < n
        r = yield(*v)
        i += 1
      end
      r
    end
    def ysx(x, v, n = 40)
      i = 0
      r = nil
      while i < n
        r = yield(x, *v)
        i += 1
      end
      r
    end
    ruby2_keywords def cap(*a) = a
    def fl(h) = h.is_a?(Hash) ? [h, Hash.ruby2_keywords_hash?(h)] : h
    class ToA; def to_a = [:a, :b]; def inspect = "#<ToA>"; end
    OPS = [
      [], [1], [1, 2], [1, 2, 3], [nil], [[1, 2]], [[1, 2], 3], [[]], [WITH], [NILA],
      [Missing.new], [PLAIN], ["s"], [:s], [1.5], [2**70], [{ a: 1 }], [1, { a: 1 }],
      SubAry[1, 2], SubAry[[3, 4]], (1..12).to_a, [(1..12).to_a], nil, 5, ToA.new,
      { a: 1 }, 1..3, [WITH, 2], [1, 2, 3, 4, 5, 6, 7, 8, 9].freeze,
    ]
    FLAGGED = [cap(k: 1), cap(1, k: 1), cap(1, 2, k: 1), cap([1, 2], k: 1)]
"##;

fn hot_splat(code: &str) {
    run_test_with_prelude("t", &format!("{PRELUDE}{SPLAT}\ndef t\n{code}\nend"));
}

#[test]
fn splat_into_a_block_written_at_the_call() {
    hot_splat(
        r#"
        [
          OPS.map { |v| ys(v) { |a| a } },
          OPS.map { |v| ys(v) { |a, b| [a, b] } },
          OPS.map { |v| ys(v) { |a, b, c| [a, b, c] } },
          OPS.map { |v| ys(v) { |a, *r| [a, r] } },
          OPS.map { |v| ys(v) { |*r| r } },
          OPS.map { |v| ys(v) { |a, b = 5| [a, b] } },
          OPS.map { |v| ys(v) { |a, b = 5, *r| [a, b, r] } },
          OPS.map { |v| ys(v) { |a, *r, z| [a, r, z] } },
          OPS.map { |v| ys(v) { |a = 3, b = 4| [a, b] } },
          OPS.map { |v| ys(v) { |a, (b, c)| [a, b, c] } },
          OPS.map { |v| ys(v) { |a, b, k: 1| [a, b, k] } },
          OPS.map { |v| ys(v) { |a, b, &blk| [a, b] } },
          OPS.map { |v| ys(v) { |a, | a } },
          OPS.map { |v| ys(v) { :none } },
          OPS.map { |v| ysx(0, v) { |a, b| [a, b] } },
          OPS.map { |v| ysx(0, v) { |a, *r| [a, r] } },
        ].inspect
        "#,
    );
}

#[test]
fn splat_into_a_block_the_site_does_not_know() {
    hot_splat(
        r#"
        one = proc { |a| a }
        two = proc { |a, b| [a, b] }
        three = proc { |a, b, c| [a, b, c] }
        rest = proc { |a, *r| [a, r] }
        opt = proc { |a, b = 5| [a, b] }
        post = proc { |a, *r, z| [a, r, z] }
        none = proc { :none }
        lm1 = lambda { |a| a }
        lm2 = lambda { |a, b| [a, b] }
        [one, two, three, rest, opt, post, none, lm1, lm2].map do |blk|
          OPS.map { |v| (ys(v, &blk) rescue $!.class) } +
            OPS.map { |v| (ysx(0, v, &blk) rescue $!.class) }
        end.inspect
        "#,
    );
}

/// One call site reached with every operand in turn, so the compiled code
/// meets lengths and kinds it was not compiled from.
#[test]
fn splat_one_site_every_operand() {
    hot_splat(
        r#"
        two = proc { |a, b| [a, b] }
        [
          OPS.map { |v| ys(v, 2) { |a, b| [a, b] } },
          OPS.map { |v| ys(v, 2) { |a, *r| [a, r] } },
          OPS.map { |v| ys(v, 2) { |a, b = 5| [a, b] } },
          OPS.map { |v| ys(v, 2, &two) },
        ].inspect
        "#,
    );
}

/// A `ruby2_keywords` Hash at the end of the list is not copied in line:
/// what the block gets is the runtime's answer.
/// `f.call(*v)` is compiled as a yield to the Proc (#2725), so the in-line
/// copy of the splat operand meets lambdas too: a lambda takes the copy
/// only for exactly its arity, and raises for any other count.
#[test]
fn splat_into_a_proc_call() {
    hot_splat(
        r#"
        fs = [
          proc { |a| a }, proc { |a, b| [a, b] }, proc { |a, b, c| [a, b, c] },
          proc { |a, *r| [a, r] }, proc { |a, b = 5| [a, b] }, proc { || :none },
          proc { |a, k: 0| [a, k] },
          ->(a) { a }, ->(a, b) { [a, b] }, ->(a, *r) { [a, r] }, ->(a, b = 5) { [a, b] },
          -> { :none }, 3.method(:+).to_proc, :class.to_proc,
        ]
        call = ->(f, v) {
          r = nil
          begin
            40.times { r = f.call(*v) }
            r
          rescue => e
            e.class
          end
        }
        [
          fs.map { |f| OPS.map { |v| call.(f, v) } },
          # Not the two with a rest parameter: CRuby keeps the flag on a
          # Hash that lands in a required parameter of such a callee (#2738).
          (fs - [fs[3], fs[9]]).map { |f| FLAGGED.map { |v| r = call.(f, v); r.is_a?(Array) ? r.map { |x| fl(x) } : fl(r) } },
        ].inspect
        "#,
    );
}

#[test]
fn splat_ending_with_a_flagged_hash() {
    hot_splat(
        r#"
        one = proc { |a| fl(a) }
        two = proc { |a, b| [fl(a), fl(b)] }
        three = proc { |a, b, c| [a, b, fl(c)] }
        [
          FLAGGED.map { |v| ys(v) { |a| fl(a) } },
          FLAGGED.map { |v| ys(v) { |a, b| [fl(a), fl(b)] } },
          FLAGGED.map { |v| ys(v) { |a, b, c| [a, b, fl(c)] } },
          FLAGGED.map { |v| ys(v) { |a, b = 5| [fl(a), fl(b)] } },
          FLAGGED.map { |v| ys(v) { |a, k: 0| [a, k] } },
          FLAGGED.map { |v| ys(v) { |a, **kw| [a, kw] } },
          FLAGGED.map { |v| ys(v, &one) },
          FLAGGED.map { |v| ys(v, &two) },
          FLAGGED.map { |v| ys(v, &three) },
          FLAGGED.map { |v| Hash.ruby2_keywords_hash?(v.last) },
        ].inspect
        "#,
    );
}

/// A value of a class the compiler does not know, into a block with
/// optional, rest or post parameters: bound in line unless it is an Array
/// or may answer `to_ary`. One kind of value at a time, so that each leg
/// is the hot one.
#[test]
fn unknown_class_optional_rest_and_post_parameters() {
    hot(r#"
        ints = (0...50).to_a
        flts = ints.map { |i| i * 0.25 }
        syms = [:a, :b, nil, true, false] * 10
        strs = ints.map(&:to_s)
        objs = Array.new(50) { PLAIN }
        arys = ints.map { |i| [i, i + 1] }
        conv = Array.new(50) { WITH }
        mixd = ints.map { |i| i.odd? ? i : [i, i] }
        [ints, flts, syms, strs, objs, arys, conv, mixd, VALUES].map do |xs|
          [
            each1(xs) { |a, *r| [a, r] }.last(3),
            each1(xs) { |a, b = 5| [a, b] }.last(3),
            each1(xs) { |a, b = 5, *r| [a, b, r] }.last(3),
            each1(xs) { |a, *r, z| [a, r, z] }.last(3),
            each1(xs) { |a = 3, b = 4| [a, b] }.last(3),
            each1(xs) { |a, b = 5, c| [a, b, c] }.last(3),
            each1(xs) { |*r, z| [r, z] }.last(3),
            each1(xs) { |a, b = (a.inspect), *r| [a, b, r] }.last(3),
          ]
        end.inspect
        "#);
}

/// The rest Array made in line is a new one at every call.
#[test]
fn rest_array_is_fresh_at_every_call() {
    hot(r#"
        strs = Array.new(60) { |i| "v#{i}" }
        seen = []
        a = each1(strs) do |s, *r|
          GC.start if s.end_with?("7")
          r << s.dup << r.size
          seen << r
          r
        end
        b = each1((0...60).to_a) { |i, j = 1, *r| r << i + j; r }
        [a.last(3), b.last(3), seen.map(&:size).uniq, seen.uniq.size, a[0].equal?(a[1])].inspect
        "#);
}

#[test]
fn splat_conversion_defined_after_warm_up() {
    once(&format!(
        "{SPLAT}{}",
        r#"
        def hot2(v) = ys(v, 200) { |a, b| [a, b] }
        def hotr(v) = ys(v, 200) { |a, *r| [a, r] }
        def hoto(xs) = each1(xs) { |a, b = 9, *r| [a, b, r] }
        def hotp(v, blk) = ys(v, 200, &blk)
        two = proc { |a, b| [a, b] }
        res = []
        res << [hot2([1]), hotr([1]), hoto([1, :s, nil]), hotp([1], two)]
        class Integer; def to_ary = [self, self + 1]; end
        res << [hot2([1]), hotr([1]), hoto([1, :s, nil]), hotp([1], two)]
        class Integer; undef to_ary; end
        class Symbol
          def method_missing(n, *a) = n == :to_ary ? [:mm] : super
          def respond_to_missing?(n, p = false) = n == :to_ary || super
        end
        res << [hot2([:s]), hotr([:s]), hoto([1, :s, nil]), hotp([:s], two)]
        module Kernel; def to_ary = [:k]; end
        res << [hot2([1]), hotr([nil]), hoto([1, :s, nil, "x"]), hot2(["x"]), hotp(["x"], two)]
        res.inspect
        "#
    ));
}
