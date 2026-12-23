//! Arguments that are walked only as far as the answer needs.
//!
//! `Enumerable#zip` with an argument that is no Array takes one value of
//! it per row, through `to_enum(:each)` and `next`, and nil once it has
//! ended (`zip_i`, #2876); `Set#intersect?` / `#disjoint?` with anything
//! but a Set are `other.any?(set)`, which stops at the first member
//! (#2877). So an argument without an end is fine for both, and a
//! generator is run no further than that. Both used to turn the argument
//! into an Array first.
//!
//! And the sizes of three block-less Enumerators (#2878).
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    def gen(log, n = 3) = Enumerator.new { |y| n.times { |i| log << i; y << i + 1 } }
    def err
      yield
    rescue ArgumentError, TypeError, IOError => ex
      [ex.class.to_s, ex.message]
    end
    class E
      include Enumerable
      def initialize(*a) = @a = a
      def each
        @a.each { |x| yield x }
        self
      end
    end
    class Multi
      include Enumerable
      def each
        yield 1, 2
        yield
        yield [3]
        yield nil
        self
      end
    end
    class ToAry
      def initialize(a) = @a = a
      def to_ary = @a
    end
    class NoEach; end
    class OwnEachArray < Array
      def each = yield(:own)
    end
    class OwnEachRange < Range
      def each = yield(:own)
    end
"#;

#[test]
fn zip_runs_a_generator_only_as_far_as_the_rows() {
    run_test_with_prelude(
        r#"
        a = []; b = []; c = []; d = []
        [
          (1..2).zip(gen(a)), a,
          E.new(1, 2, 3, 4, 5).zip(gen(b)), b,
          E.new(1, 2).zip(gen(c), [7], gen(d, 1), 5..6), c, d,
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn zip_with_an_argument_without_an_end() {
    run_test_with_prelude(
        r#"
        [
          (1..2).zip(1.step),
          (1..2).zip((1..).each),
          (1..2).zip(1..),
          E.new(1, 2).zip(1.step.lazy.map { |x| x * 2 }),
          (1..3).each_slice(2).zip(1.step),
          (1..3).each_with_index.zip(1..),
          (1..).each_entry.zip(1..) { |x, y| break [x, y] if x > 2 },
          (1..).lazy.zip(1..).first(2),
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn zip_rows() {
    run_test_with_prelude(
        r#"
        [
          (1..3).zip(5..6),
          (1..3).zip("a".."b"),
          E.new(1, 2, 3).zip([4, 5], ToAry.new([6])),
          E.new(1, 2, 3).zip(ToAry.new([6]), {a: 1}),
          E.new(1, 2, 3).zip({a: 1, b: 2}, Set[9]),
          Multi.new.zip([1, 2, 3, 4, 5]),
          Multi.new.zip(Multi.new),
          Multi.new.zip,
          E.new.zip([1]), E.new.zip(1..2), E.new.zip,
          E.new(1, 2).zip(E.new(1, 2).zip(3..4)),
          {a: 1}.zip({b: 2}), Set[1].zip(Set[2]), Struct.new(:a).new(1).zip(1..1),
          err { E.new(1).zip(NoEach.new) },
          err { E.new(1).zip([1], 3) },
          err { E.new(1).zip(3, NoEach.new) },
          err { E.new(1).zip(nil) },
          err { (1..3).zip(5...6, 1.0..2.0) },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn zip_with_a_block() {
    run_test_with_prelude(
        r#"
        out = []
        [
          E.new(1, 2).zip([3, 4]) { |a| out << a },
          E.new(1, 2).zip(5..6) { |a, b| out << [b, a] },
          E.new(1, 2).zip { |a| out << a },
          E.new(1, 2).zip(E.new(8, 9)) { |*a| out << a },
          err { E.new(1, 2).zip([3, 4], &->(a, b) { out << [a, b] }) },
          err { E.new(1, 2).zip(3..4, &->(a, b) { out << [a, b] }) },
          err { E.new(1, 2).zip(3..4, &->(a) { out << [a] }) },
          out,
        ]
        "#,
        PRELUDE,
    );
}

/// An argument's own Enumerator is left where it was, an argument that
/// has ended stays ended, and an `each` of the argument's own is asked.
#[test]
fn zip_asks_each_argument_as_an_enumerator() {
    run_test_with_prelude(
        r#"
        e = [5, 6, 7].each
        e.next
        a = [1, 2]; ra = []
        E.new(1, 2, 3, 4).zip(a, 1.step) { |x, y, z| ra << y; a << 9 if x == 3 }
        b = [1, 2]; rb = []
        E.new(1, 2, 3, 4).zip(b) { |x, y| rb << y; b << 9 if x == 3 }
        c = [1, 2]; rc = []
        E.new(1, 2, 3, 4).zip(c, 1..9) { |x, y, z| rc << [y, z]; c << 9 if x == 1 }
        stop = Object.new
        def stop.each
          yield 1
          raise StopIteration
        end
        io = Object.new
        def io.each
          yield 1
          raise IOError, "x"
        end
        [
          E.new(1, 2).zip(e), e.next,
          ra, rb, rc,
          E.new(1, 2).zip(OwnEachArray[5, 6]),
          E.new(1, 2).zip(OwnEachArray[5, 6], 1.step),
          E.new(1, 2).zip(OwnEachRange.new(5, 6)),
          E.new(1, 2, 3).zip(stop),
          err { E.new(1, 2, 3).zip(io) },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn set_intersect_stops_at_the_first_member() {
    run_test_with_prelude(
        r#"
        a = []; b = []; c = []
        s = Set[1, 2]
        [
          Set[1, 9].intersect?(gen(a)), a,
          Set[5, 9].disjoint?(gen(b)), b,
          Set[2, 9].disjoint?(gen(c)), c,
          Set[1, 9].intersect?((1..).each),
          Set[1, 9].disjoint?((1..).each),
          Set[1, 9].intersect?(1.step),
          Set[1, 9].intersect?(1..),
          s.intersect?(Enumerator.new { |y| y << 5; s << 5; y << 6 }), s.to_a,
        ]
        "#,
        PRELUDE,
    );
}

/// `other.any?(set)`: what is no Enumerable is refused whether it has
/// `each` or not, `any?` and `===` are the argument's and the Set's own,
/// and `intersect?` answers what `any?` answered.
#[test]
fn set_intersect_is_any_with_the_set_as_the_pattern() {
    run_test_with_prelude(
        r#"
        class OnlyThree < Set
          def ===(x) = x == 3
        end
        like = Class.new do
          include Enumerable
          def is_a?(klass) = super || klass == ::Set
          def each = yield(2)
        end
        liar = Class.new do
          def is_a?(klass) = super || klass == ::Set || klass == ::Enumerable
          def each = yield(2)
        end
        o = Object.new
        def o.each = yield(1)
        plain = [err { Set[1, 9].intersect?(o) }, err { Set[1, 9].disjoint?(o) }]
        o.extend(Enumerable)
        mixed = [Set[1, 9].intersect?(o), Set[1, 9].disjoint?(o)]
        def o.any?(*a) = [:any, a.size]
        own = [Set[1, 9].intersect?(o), Set[1, 9].disjoint?(o)]
        def o.any?(*a) = nil
        none = [Set[1, 9].intersect?(o), Set[1, 9].disjoint?(o)]
        [
          plain, mixed, own, none,
          Set[1, 9].disjoint?(5..7),
          Set[1, 9].intersect?([3, 9]), Set[1, 9].disjoint?([3, 9]),
          Set[1, 9].intersect?({1 => 2}), Set[[1, 2]].intersect?({1 => 2}),
          Set[1, 9].intersect?(Set[9]), Set[1, 9].disjoint?(Set[9]), Set[1].intersect?(Set[]),
          Set[].intersect?([1]), Set[1.0].intersect?([1]),
          Set[1, 9].intersect?(Struct.new(:a).new(9)),
          OnlyThree[1, 9].intersect?([3]), OnlyThree[1, 9].intersect?(Set[3]),
          Set[1, 2].intersect?(like.new), Set[1, 2].disjoint?(like.new), Set[1].intersect?(like.new),
          err { Set[1, 2].intersect?(liar.new) },
          err { Set[1, 9].intersect?(nil) },
          err { Set[1, 9].intersect?(3) },
          err { Set[1, 9].disjoint?("a") },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn sizes_of_block_less_enumerators() {
    run_test_with_prelude(
        r#"
        sized = Class.new(E) { def size = 7 }
        l = [3, 1].lazy
        [
          [3, 1, 2].chunk.size, {a: 3, b: 1}.chunk.size, (1..3).chunk.size,
          E.new(1, 2).chunk.size, sized.new(1, 2).chunk.size,
          {a: 3, b: 1, c: 2}.each_with_object([]).size,
          l.each_with_object([]).size, l.with_object(1).size,
          l.select { true }.with_object(1).size,
          (1..).lazy.with_object(1).size,
          l.with_object([]).class,
        ]
        "#,
        PRELUDE,
    );
}
