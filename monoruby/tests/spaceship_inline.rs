//! `<=>` in compiled code (#2613): the inline forms of `Integer#<=>` and
//! `Float#<=>`, the two-arm dispatch a call site with an argument of unknown
//! class compiles to, `String#<=>` through its helper, and the comparison `Array#sort` / `#max` / `#min` run themselves
//! (#2628).

extern crate monoruby;
use monoruby::tests::*;

/// One site, the receiver an Integer, the argument of every kind: the
/// fixnum arm for a fixnum, the residual arm for everything else.
#[test]
fn integer_receiver_any_argument() {
    run_test_with_prelude(
        r#"
        out = []
        ARGS.each do |b|
          [3, -7, 0, 4611686018427387903, 9007199254740993].each do |a|
            30.times { out << cmp(a, b) }
          end
        end
        out.each_slice(30).map(&:uniq)
        "#,
        r#"
        def cmp(a, b) = a <=> b
        class Coercible
          def coerce(other) = [other.to_f, 2.5]
        end
        ARGS = [3, -7, 0, 5, 2**70, -(2**70), 4611686018427387903, 2.5, 3.0, -0.0,
                Float::NAN, Float::INFINITY, -Float::INFINITY, 9007199254740992.0,
                3r, Complex(3, 0), nil, "3", :a, [3], Coercible.new, Object.new]
        "#,
    );
}

/// The same for a Float receiver: the xmm arm for a Float, the residual
/// arm for an Integer (compared exactly beyond 2**53), a NaN on either
/// side, and what is not a number at all.
#[test]
fn float_receiver_any_argument() {
    run_test_with_prelude(
        r#"
        out = []
        ARGS.each do |b|
          [3.0, -7.5, 0.0, -0.0, Float::NAN, Float::INFINITY, 9007199254740992.0, 1e300].each do |a|
            30.times { out << cmp(a, b) }
          end
        end
        out.each_slice(30).map(&:uniq)
        "#,
        r#"
        def cmp(a, b) = a <=> b
        class Coercible
          def coerce(other) = [other, 2.5]
        end
        class Endless
          def infinite? = 1
        end
        ARGS = [3.0, -7.5, 0.0, Float::NAN, Float::INFINITY, -Float::INFINITY, 1e300,
                3, -8, 0, 2**70, -(2**70), 9007199254740993, 9007199254740992,
                3r, nil, "3.0", :a, Coercible.new, Endless.new, Object.new]
        "#,
    );
}

/// An argument whose class the compiler knows takes the generator
/// directly, and two constants fold.
#[test]
fn proven_argument_classes_and_constants() {
    run_test_with_prelude(
        r#"
        out = []
        40.times do |i|
          out << [lit_int(i), lit_float(i), lit_big(i), flt_int(i * 0.5), flt_flt(i * 0.5),
                  sum_int(i, 20), consts]
        end
        out
        "#,
        r#"
        def lit_int(a) = a <=> 20
        def lit_float(a) = a <=> 19.5
        def lit_big(a) = a <=> 36893488147419103232
        def flt_int(a) = a <=> 10
        def flt_flt(a) = a <=> 9.75
        def sum_int(a, b) = (a + 1) <=> (b + 1)
        def consts
          [1 <=> 2, 2 <=> 2, 3 <=> 2, 1.5 <=> 1, 1 <=> 1.5, 2.0 <=> 2.0,
           Float::NAN <=> 1.0, 1.0 <=> Float::NAN, 0.0 <=> -0.0,
           9007199254740993 <=> 9007199254740992.0, 9007199254740992.0 <=> 9007199254740993,
           36893488147419103232 <=> 1, 1 <=> 36893488147419103232, 1 <=> nil, 1.0 <=> "a"]
        end
        "#,
    );
}

/// `<=>` is truthy for every answer but `nil`, and its answer is a value:
/// a branch on it, arithmetic on it, an unused one.
#[test]
fn result_as_condition_and_value() {
    run_test_with_prelude(
        r#"
        out = []
        60.times do |i|
          f = i.even? ? Float::NAN : i * 1.0
          out << [truthy(i * 1.0, f), truthy(i, 30), zero?(i, 30), zero?(i * 1.0, 30.0),
                  scaled(i, 30), scaled(i * 1.0, f), unused(i, i)]
        end
        out
        "#,
        r#"
        def truthy(a, b) = (a <=> b) ? :ordered : :unordered
        def zero?(a, b) = (a <=> b) == 0
        def scaled(a, b)
          c = a <=> b
          c ? c * 10 + 1 : -99
        end
        def unused(a, b)
          a <=> b
          a
        end
        "#,
    );
}

/// The comparison blocks and `Comparable`'s methods, which are where
/// `<=>` is called from in practice.
#[test]
fn comparison_blocks() {
    run_test_with_prelude(
        r#"
        ints = (1..40).map { |i| (i * 7919) % 101 }
        flts = ints.map { |i| i * 0.25 - 7 }
        mixed = ints.each_with_index.map { |x, i| i % 3 == 0 ? x * 1.0 : (i % 7 == 0 ? x + 2**70 : x) }
        [
          ints.sort { |a, b| a <=> b },
          ints.sort { |a, b| b <=> a },
          flts.sort { |a, b| a <=> b },
          mixed.sort { |a, b| a <=> b },
          ints.sort { |a, b| by(a, b) },
          ints.max { |a, b| a <=> b }, ints.min { |a, b| a <=> b },
          flts.max { |a, b| a <=> b }, mixed.min { |a, b| a <=> b },
          ints.minmax { |a, b| a <=> b },
          ints.max_by { |x| -x }, flts.min_by { |x| x * x }, mixed.max_by { |x| x },
          ints.sort_by { |x| -x }.first(5),
          ints.map { |x| [x.between?(10, 60), x.clamp(10, 60), x.clamp(10.5, 60.5)] },
          flts.map { |x| [x.between?(-1, 5), x.clamp(-1, 5), x.clamp(-1.5, 5.5), x.between?(-1.5, 5.5)] },
        ]
        "#,
        r#"
        def by(a, b) = (a % 10) <=> (b % 10)
        "#,
    );
}

/// A NaN ends a sort by `<=>` with the error CRuby raises: the block's
/// `nil` must reach `sort` as `nil`.
#[test]
fn nan_in_a_sort_block() {
    run_test_with_prelude(
        r#"
        out = []
        25.times do
          out << begin
            DATA.sort { |a, b| a <=> b }
          rescue ArgumentError => e
            e.message
          end
        end
        out.uniq
        "#,
        r#"
        DATA = [3.0, 1.0, Float::NAN, 2.0]
        "#,
    );
}

/// One site with receivers of several classes: each arm of the receiver
/// dispatch carries its own argument dispatch.
#[test]
fn polymorphic_receiver() {
    run_test_with_prelude(
        r#"
        out = []
        20.times do
          VALS.each do |a|
            VALS.each { |b| out << cmp(a, b) }
          end
        end
        out.each_slice(VALS.size * VALS.size).to_a.uniq
        "#,
        r#"
        def cmp(a, b) = a <=> b
        class Version
          include Comparable
          attr_reader :n
          def initialize(n) = @n = n
          def <=>(other) = other.is_a?(Version) ? n <=> other.n : nil
        end
        VALS = [1, 2.5, "a", :b, Version.new(3), 2**70, nil, "b", 7, -0.5, Version.new(1), [1], :a]
        "#,
    );
}

/// The inline form goes when `Integer#<=>` / `Float#<=>` is redefined,
/// and comes back with the builtin.
#[test]
fn redefined_integer_and_float() {
    run_test_with_prelude(
        r#"
        before = 30.times.map { |i| [icmp(i, 15), fcmp(i * 1.0, 15.0), i.between?(3, 9)] }
        class Integer
          alias_method :__builtin_cmp, :<=>
          def <=>(other) = 42
        end
        class Float
          alias_method :__builtin_cmp, :<=>
          def <=>(other) = :float
        end
        during = 30.times.map { |i| [icmp(i, 15), fcmp(i * 1.0, 15.0), icmp(i, 1.5), fcmp(1.5, i)] }
        class Integer
          alias_method :<=>, :__builtin_cmp
        end
        class Float
          alias_method :<=>, :__builtin_cmp
        end
        after = 30.times.map { |i| [icmp(i, 15), fcmp(i * 1.0, 15.0), icmp(i, 1.5)] }
        [before, during.uniq, after]
        "#,
        r#"
        def icmp(a, b) = a <=> b
        def fcmp(a, b) = a <=> b
        "#,
    );
}

/// A refinement of `Integer#<=>` binds where it is activated and nowhere
/// else.
#[test]
fn refined_integer() {
    run_test_with_prelude(
        r#"
        30.times.map { |i| [Refined.cmp(i, 15), plain(i, 15), Refined.sorted, [3, 1, 2].sort { |a, b| a <=> b }] }.uniq
        "#,
        r#"
        module Reversed
          refine Integer do
            def <=>(other) = other > self ? 1 : (other < self ? -1 : 0)
          end
        end
        module Refined
          using Reversed
          def self.cmp(a, b) = a <=> b
          def self.sorted = [3, 1, 2].sort { |a, b| a <=> b }
        end
        def plain(a, b) = a <=> b
        "#,
    );
}

/// `String#<=>` at a call site: Strings of any class and encoding as the
/// argument, what converts with `to_str`, what answers `<=>` itself, and
/// what does neither.
#[test]
fn string_receiver_any_argument() {
    run_test_with_prelude(
        r#"
        out = []
        ARGS.each do |b|
          ["a", "b", "", "\u00e9", "a".b, "\xff".b].each do |a|
            30.times { out << cmp(a, b) }
          end
        end
        out.each_slice(30).map(&:uniq)
        "#,
        r#"
        def cmp(a, b) = a <=> b
        class Shouty < String
          def <=>(other) = 42
        end
        class Plain < String; end
        class Stringish
          def to_str = "b"
        end
        class Ordered
          def <=>(other) = 1
        end
        ARGS = ["a", "b", "", "ab", "\u00e9", "\u00e9".encode("UTF-16LE"), "a".b, "a".encode("US-ASCII"),
                Shouty.new("a"), Plain.new("b"), Stringish.new, Ordered.new, nil, 1, :a, 1.5, ["a"]]
        "#,
    );
}

/// A receiver that is not exactly a `String` keeps its own `<=>`, at the
/// same site as plain Strings.
#[test]
fn string_subclass_and_singleton_receivers() {
    run_test_with_prelude(
        r#"
        out = []
        20.times do
          RECVS.each { |a| out << cmp(a, "b") << cmp(a, "a") << cmp(a, nil) }
        end
        out.each_slice(RECVS.size * 3).to_a.uniq
        "#,
        r#"
        def cmp(a, b) = a <=> b
        class Shouty < String
          def <=>(other) = 42
        end
        class Plain < String; end
        SINGLE = "a".dup
        def SINGLE.<=>(other) = 99
        RECVS = ["a", Shouty.new("a"), "b", Plain.new("a"), SINGLE, "c"]
        "#,
    );
}

/// `String#<=>` redefined, and a `to_str` that does not answer a String.
#[test]
fn redefined_string_and_bad_conversion() {
    run_test_with_prelude(
        r#"
        before = 30.times.map { cmp("a", "b") }.uniq
        err = begin
          30.times { cmp("a", BAD) }
        rescue TypeError => e
          e.message
        end
        class String
          alias_method :__builtin_cmp, :<=>
          def <=>(other) = 7
        end
        during = [30.times.map { cmp("a", "b") }.uniq, ["b", "a"].sort, ["b", "a"].max, ["b", "a"].min]
        class String
          alias_method :<=>, :__builtin_cmp
        end
        after = [30.times.map { cmp("a", "b") }.uniq, ["b", "a"].sort]
        [before, err, during, after]
        "#,
        r#"
        def cmp(a, b) = a <=> b
        BAD = Object.new
        def BAD.to_str = 1
        "#,
    );
}

/// #2628: `sort` / `max` / `min` / `minmax` compare two elements
/// themselves only when both are exactly `String`; a subclass or a
/// singleton class with a `<=>` of its own is asked.
#[test]
fn sort_asks_a_string_subclass_for_its_cmp() {
    run_test_with_prelude(
        r#"
        single = "b".dup
        def single.<=>(other) = -1
        [
          [Backwards.new("b"), Backwards.new("a"), Backwards.new("c")].sort,
          [Backwards.new("b"), Backwards.new("a"), Backwards.new("c")].max,
          [Backwards.new("b"), Backwards.new("a"), Backwards.new("c")].min,
          [Backwards.new("b"), Backwards.new("a"), Backwards.new("c")].minmax,
          [Backwards.new("b"), "a", "c"].sort,
          ["b", "a", Backwards.new("c")].max,
          [Plain.new("b"), Plain.new("a"), "c"].sort,
          [Plain.new("b"), Plain.new("a"), "c"].max,
          [single, "a"].sort,
          [single, "a"].min,
          ["b", "a", "c"].sort,
          ["b", "a", "c"].minmax,
        ]
        "#,
        r#"
        class Backwards < String
          def <=>(other) = other.to_s.b <=> to_s.b
        end
        class Plain < String; end
        "#,
    );
}

/// Float comparisons with many live floats around them, so that operands
/// come from spilled registers too.
#[test]
fn float_operands_under_register_pressure() {
    run_test_with_prelude(
        r#"
        40.times.map { |i| pressure(i * 0.5, 7.25 - i, i.even? ? 3 : 3.0) }
        "#,
        r#"
        def pressure(x, y, z)
          a = x * 1.5
          b = y * 2.5
          c = a + b
          d = a - b
          e = c * d
          f = e / 3.0
          r1 = a <=> b
          r2 = c <=> d
          r3 = e <=> f
          r4 = f <=> z
          r5 = z <=> a
          [r1, r2, r3, r4, r5, a, b, c, d, e, f]
        end
        "#,
    );
}

/// A private `<=>` is callable only with `self` as the explicit
/// receiver, through the helper too.
#[test]
fn private_cmp_through_the_site() {
    run_test_with_prelude(
        r#"
        out = []
        30.times do |i|
          recv = i % 3 == 0 ? Hidden.new : (i % 3 == 1 ? 5 : "a")
          out << begin
            outside(recv, 5)
          rescue NoMethodError => e
            e.message[0, 20]
          end
        end
        out.uniq + [Hidden.new.inside(1)]
        "#,
        r#"
        class Hidden
          def inside(other) = self <=> other
          private
          def <=>(other) = :hidden
        end
        def outside(a, b) = a <=> b
        "#,
    );
}

/// #2635: `bsearch` / `bsearch_index` in find-any mode go left for a
/// negative block value and right for a positive one.
#[test]
fn bsearch_find_any_direction() {
    run_test_with_prelude(
        r#"
        (0..12).map do |n|
          a = (0...n).map { |i| i * 3 }
          [
            a.map { |k| a.bsearch { |x| k <=> x } },
            a.map { |k| a.bsearch_index { |x| k <=> x } },
            a.bsearch { |x| 4 <=> x },
            a.bsearch_index { |x| -1 <=> x },
            a.bsearch { |x| 100 <=> x },
            a.bsearch { |x| (x - 9).abs <= 3 ? 0 : 9 <=> x }&.between?(6, 12),
            a.bsearch { |x| x == 6 ? 0.0 : (6 <=> x) * 0.5 },
          ]
        end
        "#,
        "",
    );
}

/// A body small enough to run without a frame (`cmp`, expanded at its call
/// site in the loop) has the pure helper in the residual arm: it answers a
/// Float or a Bignum, and leaves compiled code for an argument only Ruby
/// code can answer for, after which the site is compiled with the call.
#[test]
fn frameless_body_residual_arm() {
    run_test_with_prelude(
        r#"
        out = []
        [[1, 2], [2, 1.5], [3, 2**70], [4, nil], [5, Raising.new], [6, Coercible.new],
         [7, 7], [1.5, 2.5], [2.5, 2], [3.5, 2**70], [4.5, nil], [5.5, Raising.new],
         [6.5, 6.5]].each do |a, b|
          out << loop_cmp(a, b)
        end
        out
        "#,
        r#"
        def cmp(a, b) = a <=> b
        def loop_cmp(a, b)
          r = []
          i = 0
          while i < 150
            begin
              r << cmp(a + (i & 1), b)
            rescue => e
              r << e.class
            end
            i += 1
          end
          r.uniq
        end
        class Raising
          def coerce(other) = raise(ArgumentError, "no coerce")
        end
        class Coercible
          def coerce(other) = [other.to_f, 6.5]
        end
        "#,
    );
}
