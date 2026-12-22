//! `sum` adds a term that is no number with a function call (#2726), and
//! tells the numbers apart without calling anything (#2769).
//!
//! CRuby's `rb_ary_sum` and `enum_sum` say `rb_funcall(v, '+', 1, e)`, which
//! checks no visibility: a private or protected `+` is called, where
//! `inject(:+)` (`rb_funcallv_public`) refuses it. What is an Integer, a
//! Float or a Rational they read off the value's type, so a BasicObject
//! (which has no `is_a?`) can be summed, and an object whose `is_a?`
//! answers true to everything is still no number.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    class P
      attr_reader :v
      def initialize(v) = @v = v
      private def +(o) = P.new(v + o.v)
    end
    class Q
      attr_reader :v
      def initialize(v) = @v = v
      protected def +(o) = Q.new(v + o.v)
    end
    class B < BasicObject
      attr_reader :v
      def initialize(v) = @v = v
      def +(o) = ::B.new(@v + o.v)
    end
    # No number, whatever it says of itself.
    class L
      def is_a?(k) = true
      def kind_of?(k) = true
      def +(o) = :plus
      def to_f = 1.5
      def coerce(o) = [o, 1]
    end
    # A refused call would go to `method_missing`.
    class MM
      private def +(o) = :private_plus
      def method_missing(name, *args) = [:missing, name]
    end
    class E
      include Enumerable
      def initialize(*a) = @a = a
      def each(&b) = @a.each(&b)
    end
    def err
      yield
    rescue Exception
      [$!.class, $!.message]
    end
"#;

#[test]
fn array_sum_calls_a_private_or_protected_plus() {
    run_test_with_prelude(
        r#"
        [
          [P.new(1), P.new(2)].sum(P.new(0)).v,
          [Q.new(1), Q.new(2)].sum(Q.new(0)).v,
          [MM.new].sum(MM.new),
          # The exact and the compensated phase come first.
          err { [1, 2r, P.new(1)].sum },
          err { [1, 2.5, P.new(1)].sum },
          err { [P.new(1)].sum(nil) },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn array_sum_with_a_block_calls_a_private_or_protected_plus() {
    run_test_with_prelude(
        r#"
        [
          [1, 2].sum(P.new(0)) { P.new(_1) }.v,
          [1, 2].sum(Q.new(0)) { Q.new(_1) }.v,
          [1].sum(MM.new) { MM.new },
          # A term that ends the exact phase, then the rest.
          err { [1, 2, 3].sum { _1 == 2 ? P.new(1) : _1 } },
          err { [1.5, 2, 3].sum { _1 == 2 ? P.new(1) : _1 } },
          ["a", "b"].sum("") { _1 * 2 },
          [[1], [2]].sum([]) { _1 },
          err { [1].sum(nil) { _1 } },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn enumerable_sum_calls_a_private_or_protected_plus() {
    run_test_with_prelude(
        r#"
        [
          E.new(P.new(1), P.new(2)).sum(P.new(0)).v,
          E.new(Q.new(1), Q.new(2)).sum(Q.new(0)).v,
          E.new(1, 2).sum(Q.new(0)) { Q.new(_1) }.v,
          { a: 1, b: 2 }.sum(P.new(0)) { |_, v| P.new(v) }.v,
          E.new(MM.new).sum(MM.new),
          err { E.new(1, 2r, P.new(1)).sum },
          err { E.new(1, 2.5, P.new(1)).sum },
          E.new("a", "b").sum(""),
          E.new([1], [2]).sum([]),
          err { E.new(1).sum(nil) },
          # The numbers still add as numbers.
          E.new(1, 2, 3).sum,
          E.new(1, 2r, 3).sum,
          E.new(2r, 3r).sum(1r),
          E.new(1, 2r, 3.0).sum(1r),
          E.new(2**64, 1, 2**64).sum,
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn inject_plus_still_refuses_a_private_plus() {
    run_test_with_prelude(
        r#"
        [
          err { [P.new(1), P.new(2)].inject(:+) },
          err { E.new(P.new(1), P.new(2)).inject(:+) },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn sum_asks_no_term_what_it_is() {
    run_test_with_prelude(
        r#"
        [
          [B.new(1), B.new(2)].sum(B.new(0)).v,
          [1, 2].sum(B.new(0)) { B.new(_1) }.v,
          E.new(B.new(1), B.new(2)).sum(B.new(0)).v,
          E.new(1, 2).sum(B.new(0)) { B.new(_1) }.v,
          err { [1].sum(BasicObject.new) { _1 } },
          err { E.new(1).sum(BasicObject.new) },
          [L.new].sum(L.new) { _1 },
          E.new(L.new).sum(L.new),
          [1, L.new].sum { _1 },
          E.new(1, L.new).sum,
          [1.0, L.new, 2.0].sum { _1 },
          E.new(1.0, L.new).sum,
          [1, 2.0, 3r, 4].sum { _1 },
          E.new(1, 2.0, 3r, 4).sum,
          E.new(1, 2, 3r, 4).sum(0.5),
        ]
        "#,
        PRELUDE,
    );
}
