//! Coverage for the homogeneous-array sort specialization
//! (`Executor::sort`, and `sort_by_key_kind` for the keys of `sort_by`): each arm it
//! takes, each reason it declines, and the comparator paths behind it.

extern crate monoruby;
use monoruby::tests::*;

/// The three specialized element types, sorted and sorted in place.
#[test]
fn homogeneous_arrays_sort_by_type() {
    run_test(
        r#"
        ints = [3, 1, 2, 1, -5, 0]
        floats = [3.5, -1.25, 2.0, 3.5, 0.0]
        strings = ["pear", "apple", "fig", "apple"]
        a = ints.dup; a.sort!
        b = floats.dup; b.sort!
        c = strings.dup; c.sort!
        [ints.sort, floats.sort, strings.sort, a, b, c]
        "#,
    );
}

/// Every reason the specialization declines, each of which must still
/// produce CRuby's answer through the general comparator: a mixed array,
/// a `NaN` (which raises rather than sorting), Bignums, Symbols, and
/// arrays too short to sort.
#[test]
fn non_specializable_arrays_fall_back() {
    run_test(
        r#"
        mixed = [2, 1.5, 3]
        bigs = [2**70, 1, 2**80]
        syms = [:c, :a, :b]
        nan = begin
          [Float::NAN, 1.0].sort
        rescue => e
          e.class
        end
        cross = begin
          [1, "a"].sort
        rescue => e
          e.class
        end
        [mixed.sort, bigs.sort, syms.sort, nan, cross, [].sort, [7].sort]
        "#,
    );
}

/// `sort_by` / `sort_by!` order their *keys*, so the same specialization
/// applies to the key vector — for each type, and declining on mixed keys.
#[test]
fn sort_by_specializes_on_its_keys() {
    run_test(
        r#"
        words = ["bbb", "a", "cc", "dddd"]
        by_int = words.sort_by { |s| s.size }
        by_str = words.sort_by { |s| s }
        by_float = words.sort_by { |s| s.size * 1.5 }
        by_neg = [3, 1, 2].sort_by { |x| -x }
        mixed_keys = begin
          [1, 2].sort_by { |x| x.even? ? 1 : "a" }
        rescue => e
          e.class
        end
        w = words.dup; w.sort_by! { |s| s.size }
        f = [1.5, 0.5].dup; f.sort_by! { |x| x }
        [by_int, by_str, by_float, by_neg, mixed_keys, w, f, [].sort_by { |x| x }]
        "#,
    );
}

/// `Hash#sort` orders `[key, value]` pairs — Arrays, so the general
/// comparator handles them, but the keys inside go through the same
/// `<=>` answers.
#[test]
fn hash_and_nested_arrays_sort() {
    run_test(
        r#"
        h = { 3 => :c, 1 => :a, 2 => :b }
        [h.sort, [[2, 1], [1, 9], [1, 2]].sort, [["b", 1], ["a", 2]].sort]
        "#,
    );
}

/// A user comparator is read by sign, as CRuby's `rb_cmpint` does: a
/// `<=>` returning ±5 orders exactly as one returning ±1, and one
/// returning `nil` reports the pair as incomparable.
#[test]
fn user_comparator_is_read_by_sign() {
    run_test(
        r#"
        class Diff
          attr_reader :v
          def initialize(v) = @v = v
          def <=>(o) = v - o.v
        end
        class Nope
          def <=>(o) = nil
        end
        by_diff = [Diff.new(2), Diff.new(1), Diff.new(3), Diff.new(1)].sort.map(&:v)
        incomparable = begin
          [Nope.new, Nope.new].sort
        rescue => e
          e.class
        end
        [by_diff, incomparable, (Diff.new(1) <=> Diff.new(3)), (Nope.new <=> 1)]
        "#,
    );
}

/// The sign of a *non-Integer* comparator result is read the way
/// `rb_cmpint` reads it — `res > 0`, then `res < 0` — never by asking
/// `res <=> 0`.
///
/// Asking `<=>` re-enters the redefinition when the comparator returns an
/// instance of the very class the program redefined `<=>` on, which read
/// the sign backwards; and it has no Integer to convert a Float result to,
/// so a difference as large as `Float::MAX` raised RangeError where CRuby
/// simply sees a positive number.
#[test]
fn comparator_result_sign_is_read_without_cmp() {
    run_test_once(
        r#"
        class Float; def <=>(o) = (o.to_f - to_f); end
        [[3.0, 1.0, 2.0].sort, [3.0, 1.0].min, [3.0, 1.0].max,
         [3.0, 1.0].minmax, [Float::MAX, 1.0].sort]
        "#,
    );
    run_test(
        r#"
        class Wide
          attr_reader :v
          def initialize(v) = @v = v
          # A Float difference, one of them past every Integer conversion.
          def <=>(o) = (v - o.v).to_f
        end
        huge = [Wide.new(Float::MAX), Wide.new(1.0), Wide.new(-Float::MAX)]
        by_float = [Wide.new(2.5), Wide.new(1.5), Wide.new(3.5)].sort.map(&:v)
        [by_float, huge.sort.map(&:v), huge.min.v, huge.max.v]
        "#,
    );
    // A comparator whose result answers neither `>` nor `<` against 0 is
    // the incomparable case, reported as CRuby reports it.
    run_test(
        r#"
        class Str
          def <=>(o) = "not a number"
        end
        begin
          [Str.new, Str.new].sort
        rescue => e
          [e.class, e.message]
        end
        "#,
    );
}

/// The `sort_by` family declines the same way `sort` does, and must then
/// report through the general comparator — including in the destructive
/// form, whose fallback writes the receiver back.
#[test]
fn sort_by_bang_falls_back_on_mixed_keys() {
    run_test(
        r#"
        a = [1, 2, 3]
        raised = begin
          a.sort_by! { |x| x == 2 ? "two" : x }
        rescue => e
          e.class
        end
        b = [[2, :b], [1, :a]]
        b.sort_by! { |pair| pair }
        [raised, b, [9].sort_by { |x| x }, [].sort_by! { |x| x }]
        "#,
    );
}

/// A redefined `<=>` reaches the key sort too, for each specialized key
/// type: the sort must run the redefinition (and report its non-Integer
/// answer) rather than ordering the keys directly.
#[test]
fn sort_by_honors_redefined_cmp() {
    run_test_once(
        r#"
        class Integer; def <=>(o); :OVERRIDDEN; end; end
        begin
          ["bbb", "a"].sort_by { |s| s.size }
        rescue => e
          e.class
        end
        "#,
    );
    run_test_once(
        r#"
        class String; def <=>(o); :OVERRIDDEN; end; end
        begin
          ["bbb", "a"].sort_by { |s| s }
        rescue => e
          e.class
        end
        "#,
    );
    run_test_once(
        r#"
        class Float; def <=>(o); :OVERRIDDEN; end; end
        begin
          [2.5, 1.5].sort_by { |x| x }
        rescue => e
          e.class
        end
        "#,
    );
}

/// Redefining `Float#<=>` has to reach the specialization, which is why
/// the `(class, "<=>")` pairs are tracked in `BASIC_OP_DEFS` (the Integer
/// and String cases live with the rest of that table's coverage, in
/// `globals::store::basic_op`).
#[test]
fn float_cmp_redefinition_reaches_the_sort() {
    run_test_once(
        r#"
        class Float; def <=>(o); :OVERRIDDEN; end; end
        begin
          [2.0, 1.0].sort
        rescue => e
          e.class
        end
        "#,
    );
}

/// What the tests of `sort_by`'s own sort share: a digest of an order,
/// and 64 keys on which CRuby's quicksort (median of three, Hoare's
/// partition) splits off a few elements per level, so that it runs out
/// of its `2 * log2(n)` levels and hands the rest to its heap sort.
const SORT_BY_PRELUDE: &str = r#"
def dg(r) = (s = 0; r.each_with_index { |v, i| s = (s * 31 + v * (i + 1)) % 1000000007 }; s)
K64 = [0, 55, 2, 54, 4, 53, 6, 52, 8, 51, 10, 50, 12, 49, 14, 48, 16, 47, 18, 46, 20, 45,
       22, 44, 64, 61, 62, 60, 59, 58, 57, 56, 1, 3, 5, 7, 9, 11, 13, 15, 17, 19, 21, 23,
       43, 42, 41, 40, 39, 38, 37, 36, 35, 34, 33, 32, 31, 30, 29, 28, 27, 26, 25, 24]
"#;

/// The elements whose keys are equal come out in CRuby's order (#2747):
/// that of its intro sort for Integer and Float keys, which keeps them
/// in order up to 16 elements and not beyond, and in the order they came
/// in for String keys. For an Array, for another Enumerable and for
/// `sort_by!`.
#[test]
fn sort_by_orders_equal_keys_as_cruby() {
    run_test_with_prelude(
        r#"
        r = []
        [2, 3, 16, 17, 20, 21, 33, 40, 100, 300].each do |n|
          src = (0...n).map { |i| [i * 7 % 5, i] }
          by_int = src.sort_by { |k, i| k }.map(&:last)
          by_flo = src.sort_by { |k, i| k * 0.5 }.map(&:last)
          by_num = src.sort_by { |k, i| k.odd? ? k : k.to_f }.map(&:last)
          by_str = src.sort_by { |k, i| k.to_s }.map(&:last)
          range = (0...n).sort_by { |i| -(i % 3) }
          hash = (0...n).to_h { |i| [i, i % 4] }.sort_by { |k, v| v }.map(&:first)
          bang = (0...n).to_a
          bang.sort_by! { |i| i % 6 }
          r << [by_int, by_flo, by_num, by_str, range, hash, bang].map { |a| n <= 21 ? a : dg(a) }
        end
        r
        "#,
        SORT_BY_PRELUDE,
    );
}

/// The parts of that sort a few keys do not reach: the heap sort, for
/// each kind of key, with equal keys among those it orders; keys that
/// are already in order, which are left as they are; and keys in
/// descending order.
#[test]
fn sort_by_intro_sort_parts() {
    run_test_with_prelude(
        r#"
        dup = K64.map { |x| x > 32 ? x / 3 + 64 : x }
        idx = (0...64).to_a
        heap = [
          idx.sort_by { |i| K64[i] },
          idx.sort_by { |i| dup[i] },
          idx.sort_by { |i| dup[i] * 0.25 },
          idx.sort_by { |i| i.odd? ? dup[i] : dup[i].to_f },
          idx.sort_by { |i| dup[i] * 1.0e300 },
        ]
        in_order = (0...40).sort_by { |i| i / 3 }
        in_order_f = (0...40).sort_by { |i| (i / 3).to_f }
        descending = (0...40).sort_by { |i| -(i / 3) }
        zeros = (0...40).sort_by { |i| i.odd? ? 0.0 : -0.0 }
        [heap, in_order, in_order_f, descending, zeros]
        "#,
        SORT_BY_PRELUDE,
    );
}

/// Integer and Float keys together are compared exactly, whichever of the
/// two is asked: past 2**53, at the ends of the Integer range and against
/// the infinities.
#[test]
fn sort_by_compares_integer_and_float_keys_exactly() {
    run_test_with_prelude(
        r#"
        keys = [2**53 + 1, (2**53).to_f, 2**53, (2**53 + 2).to_f, -(2**53) - 1, -(2.0**53),
                Float::INFINITY, -Float::INFINITY, 2**62 - 1, 2.0**62, -(2**62), -(2.0**62),
                0, -0.0, 0.0, 1, 1.5, 1.0, 2.0**70, -(2.0**70)]
        [
          (0...60).sort_by { |i| keys[i % keys.size] },
          (0...60).sort_by { |i| keys[-1 - i % keys.size] },
          (0...9).sort_by { |i| keys[i] },
        ]
        "#,
        SORT_BY_PRELUDE,
    );
}

/// A NaN among the keys is an error once the sort compares it, and the
/// Float is the one that was asked, whichever side it is on: the message
/// names the pair CRuby's sort meets first. No error with one element,
/// which is not compared with anything.
#[test]
fn sort_by_reports_a_nan_key_as_cruby() {
    run_test_with_prelude(
        r#"
        nan = Float::NAN
        def t = yield rescue [$!.class, $!.message]
        r = []
        [2, 3, 16, 17, 40].each do |n|
          [0, 1, n / 2, n - 1].uniq.each do |at|
            r << t { (0...n).sort_by { |i| i == at ? nan : i * 1.0 } }
            r << t { (0...n).sort_by { |i| i == at ? nan : n - i } }
            r << t { (0...n).sort_by { |i| i == at ? nan : (i.odd? ? i % 3 : i % 3 * 1.0) } }
            r << t { (0...n).sort_by { |i| i == at ? nan : 1.0 } }
          end
        end
        # In the heap sort.
        [0, 24, 40, 63].each do |at|
          r << t { (0...64).sort_by { |i| i == at ? nan : K64[i] } }
          r << t { (0...64).sort_by { |i| i == at ? nan : K64[i] * 0.5 } }
        end
        r << [nan].sort_by { |x| x }.size
        r << t { [nan, nan].sort_by { |x| x } }
        r.map { |x| x.is_a?(Array) && x[0].is_a?(Integer) ? dg(x) : x }
        "#,
        SORT_BY_PRELUDE,
    );
}

/// Which `<=>` has to be the builtin one depends on the keys, as in
/// CRuby: Integer's for Integer keys, Float's for Float keys and both for
/// the two together. A redefinition that does not matter to the keys
/// leaves the sort as it is, and one that does is called.
#[test]
fn sort_by_asks_only_the_cmp_of_its_keys() {
    run_test_once(
        r#"
        $calls = 0
        class Float
          alias_method :cmp_orig, :<=>
          def <=>(o) = ($calls += 1; cmp_orig(o))
        end
        ints = (0...40).sort_by { |i| i % 3 }
        after_ints = $calls
        flos = (0...40).sort_by { |i| i % 3 * 1.0 }
        after_flos = $calls
        mixed = (0...40).sort_by { |i| i.odd? ? i % 3 : i % 3 * 1.0 }
        [ints, after_ints, flos, after_flos > 0, mixed, $calls > after_flos]
        "#,
    );
    run_test_once(
        r#"
        $calls = 0
        class Integer
          alias_method :cmp_orig, :<=>
          def <=>(o) = ($calls += 1; cmp_orig(o))
        end
        flos = (0...40).sort_by { |i| i % 3 * 1.0 }
        after_flos = $calls
        ints = (0...40).sort_by { |i| i % 3 }
        after_ints = $calls
        mixed = (0...40).sort_by { |i| i.odd? ? i % 3 : i % 3 * 1.0 }
        [flos, after_flos, ints, after_ints > 0, mixed, $calls > after_ints]
        "#,
    );
}

/// The few elements that are not sorted at all still reach the receiver
/// of `sort_by!`, whatever their key is.
#[test]
fn sort_by_of_one_element_with_any_key() {
    run_test(
        r#"
        a = [:x]
        a.sort_by! { |x| Object.new }
        b = ["s"]
        b.sort_by! { |x| 1.5 }
        [a, b, [:y].sort_by { |x| nil }, [3].each_slice(1).sort_by { |x| "k" }]
        "#,
    );
}

/// `sort` without a block is a stable sort in CRuby, glibc's merge sort,
/// which shows where equal elements can be told apart: Strings, which
/// are different objects, and `0.0` against `-0.0` (#2983). Past the 20
/// elements up to which an unstable sort keeps the order too.
#[test]
fn sort_keeps_equal_strings_and_zeros_in_order() {
    run_test(
        r#"
        r = []
        [5, 20, 21, 24, 40, 100, 1000].each do |n|
          a = (0...n).map { |i| (i * 7 % 5).to_s }
          pos = {}.compare_by_identity
          a.each_with_index { |s, i| pos[s] = i }
          sorted = a.sort.map { |s| pos[s] }
          b = a.dup
          b.sort!
          f = (0...n).map { |i| [0.0, -0.0, 1.0, -1.0, 0.0][i * 7 % 5] }
          signs = f.sort.map { |x| x == 0 ? (1 / x > 0 ? "+" : "-") : "." }.join
          r << [sorted == sorted.sort_by { |i| [a[i], i] }, b.map { |s| pos[s] } == sorted, signs]
        end
        r
        "#,
    );
}
