//! `Array#max_by` / `#min_by` with a block and no count: a loop over the
//! storage written in Ruby (`builtins/array.rb`), so that the JIT compiles
//! the block and the `<=>` of its values into it (#2613). Everything else
//! is Enumerable's method.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    def t
      yield
    rescue Exception => e
      [e.class, e.message]
    end
    class K
      attr_reader :v
      def initialize(v) = @v = v
      def <=>(o) = $cmp.call(@v, o.v)
      def inspect = "K#{@v}"
    end
    class OwnEach < Array
      def each
        yield 100
        yield 7
      end
    end
    class Plain < Array; end
"#;

/// The first of several equal extremes wins, an empty receiver answers
/// nil, and one element is never compared.
#[test]
fn extremes_and_ties() {
    run_test_with_prelude(
        r#"
        [
          [5, 3, 8, 1, 8, 2].max_by { |x| x },
          [5, 3, 8, 1, 8, 1].min_by { |x| x },
          [[1, :a], [3, :b], [3, :c], [0, :d], [0, :e]].max_by { |x| x[0] },
          [[1, :a], [3, :b], [3, :c], [0, :d], [0, :e]].min_by { |x| x[0] },
          [].max_by { |x| x },
          [].min_by { |x| x },
          [7].max_by { |x| x },
          [Object.new].min_by { |x| x }.class,
          %w[pear fig banana kiwi].max_by { |s| s.size },
          %w[pear fig banana kiwi].min_by { |s| s.size },
          %w[pear fig banana kiwi].max_by { |s| s },
          [:b, :a, :c].min_by { |x| x },
          [[1, 2], [3, 4]].max_by { |a, b| b },
          [[1, 2], [3, 4]].min_by { |a, b| -a },
          [[1, 2], [3]].max_by(&:size),
          [3, 1, 2].min_by(&:-@),
          [1, 2, 3].freeze.max_by { |x| -x },
          Plain.new([1, 2, 3]).max_by { |x| -x },
        ]
        "#,
        PRELUDE,
    );
}

/// The values are compared with `<=>` and the answer read as `rb_cmpint`
/// reads it: numbers of every kind, a NaN or an incomparable value
/// (ArgumentError), a `<=>` answering a Float, a Bignum, nil, a String,
/// or raising.
#[test]
fn value_comparison() {
    run_test_with_prelude(
        r#"
        out = [
          [1, 2.5, 2**70, -3, 2r].max_by { |x| x },
          [1, 2.5, 2**70, -3, 2r].min_by { |x| x },
          t { [1, nil, 3].max_by { |x| x } },
          t { [1, "a", 3].min_by { |x| x } },
          t { [1.0, Float::NAN, 3.0].max_by { |x| x } },
          t { [Float::NAN, 1.0].min_by { |x| x } },
          t { [Object.new, Object.new].max_by { |x| x }.class },
        ]
        ks = [K.new(2), K.new(9), K.new(4)]
        $cmp = ->(a, b) { a <=> b }
        out << ks.max_by { |x| x }.v << ks.min_by { |x| x }.v
        $cmp = ->(a, b) { (a <=> b) * 2.5 }
        out << ks.max_by { |x| x }.v << ks.min_by { |x| x }.v
        $cmp = ->(a, b) { (a <=> b) * 2**70 }
        out << ks.max_by { |x| x }.v << ks.min_by { |x| x }.v
        $cmp = ->(a, b) { nil }
        out << t { ks.max_by { |x| x } }
        $cmp = ->(a, b) { "x" }
        out << t { ks.min_by { |x| x } }
        $cmp = ->(a, b) { raise IOError, "boom" }
        out << t { ks.max_by { |x| x } }
        out
        "#,
        PRELUDE,
    );
}

/// The size is read every round, so a block that shrinks or grows the
/// receiver is followed, and `break` leaves with its value.
#[test]
fn receiver_changed_by_the_block() {
    run_test_with_prelude(
        r#"
        [
          (a = [1, 2, 3, 4, 5, 6]; [a.max_by { |x| a.pop if x == 2; x }, a]),
          (a = [1, 2, 3]; n = 0; [a.max_by { |x| a << x + 10 if (n += 1) < 4; x }, a]),
          (a = [3, 2, 1]; [a.min_by { |x| a.clear; x }, a]),
          (a = [3, 2, 1]; [a.max_by { |x| a.clear; x }, a]),
          [1, 2, 3].max_by { |x| break :out if x == 2; x },
          [1, 2, 3].min_by { |x| break :out if x == 3; x },
        ]
        "#,
        PRELUDE,
    );
}

/// No block, a count, and a subclass with its own `each` are Enumerable's.
#[test]
fn enumerable_forms() {
    run_test_with_prelude(
        r#"
        e = [3, 1, 2].max_by
        f = [3, 1, 2].min_by
        g = [3, 1, 2].max_by(2)
        [
          [e.class, e.size, e.each { |x| -x }, e.with_index.to_a],
          [f.class, f.size, f.each { |x| -x }],
          [g.class, g.size, g.each { |x| -x }],
          [3, 1, 2, 5, 4].max_by(2) { |x| x },
          [3, 1, 2, 5, 4].min_by(2) { |x| x },
          [3, 1, 2].max_by(nil) { |x| x },
          [3, 1, 2].min_by(nil) { |x| x },
          [3, 1, 2].max_by(0) { |x| x },
          t { [3, 1, 2].max_by(-1) { |x| x } },
          t { [3, 1, 2].min_by(1, 2) { |x| x } },
          OwnEach.new([1, 2, 3]).max_by { |x| x },
          OwnEach.new([1, 2, 3]).min_by { |x| x },
          [3, 1, 2].method(:max_by).arity,
          [3, 1, 2].method(:min_by).arity,
        ]
        "#,
        PRELUDE,
    );
}

/// In a hot method, with the value classes changing under the compiled
/// loop: Integer, Float, String and mixed values at one site.
#[test]
fn one_site_many_value_classes() {
    run_test_with_prelude(
        r#"
        out = []
        DATA.each do |a|
          40.times { out << [hi(a), lo(a)] }
        end
        out.uniq
        "#,
        r#"
        def hi(a) = a.max_by { |x| x }
        def lo(a) = a.min_by { |x| x }
        DATA = [[5, 3, 8, 1, 7], [2.5, -1.0, 9.25], %w[b a c], [1, 2.5, 2**70, -3],
                [3], [], [0.0, -0.0], [4611686018427387903, -4611686018427387904, 0]]
        "#,
    );
}
