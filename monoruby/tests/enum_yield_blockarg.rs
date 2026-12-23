//! How `Enumerable` calls the block it was given with what `each` yields
//! (#2717).
//!
//! CRuby has three ways, and each method uses one:
//!
//! - `enum_yield` (`select`, `reject`, `find`, `partition`, `group_by`,
//!   `min_by`, `max_by`, `minmax_by`, `sort_by`, `drop_while`,
//!   `each_entry`, `cycle`, `grep`, `grep_v`, and `zip` through
//!   `enum_yield_array`): no argument for a yield of no value, the value
//!   for one, and for several the packed Array through
//!   `rb_yield_force_blockarg`, which binds the parameters of a lambda the
//!   way it binds a block's;
//! - `rb_yield_values2` (`map`, `flat_map`, `filter_map`, `uniq`, `count`,
//!   ...): the values as they came;
//! - `rb_yield` of the packed element (`sum`, ...).
//!
//! These tests pin the first kind, and `uniq` of the second.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    # Yields nothing, one value, several values, an Array.
    class Shapes
      include Enumerable
      def each
        yield
        yield 1
        yield 2, 3
        yield [7, 8]
        self
      end
    end
    class Twos
      include Enumerable
      def each
        yield 3, 6
        yield 1, 2
        self
      end
    end
    class Threes
      include Enumerable
      def each
        yield 1, 2, 3
        yield 4, 5, 6
        self
      end
    end
    # The values a method's block is called with, and what it answers.
    def seen(e, m, *args, ret: true)
      r = []
      res = e.__send__(m, *args) { |*a| r << a; ret }
      [r, res.equal?(e) ? :self : res]
    end
    def err
      yield
    rescue ArgumentError => ex
      [ex.class.to_s, ex.message]
    end
    LAMBDAS = [
      -> { 1 }, ->(x) { x }, ->(x, y) { [x, y] }, ->(x, y, z) { [x, y, z] },
      ->(x, y = 5) { [x, y] }, ->(*a) { a }, ->(x, *a) { [x, a] },
      ->(x = 9, *a) { [x, a] }, ->(x, k: 1) { [x, k] }, ->(x, y = 5, *a, z) { [x, y, a, z] },
      lambda { |x, y| [y, x] },
    ]
"#;

#[test]
fn a_yield_of_no_value_calls_the_block_with_no_argument() {
    run_test_with_prelude(
        r#"
        e = Shapes.new
        [
          seen(e, :select), seen(e, :filter), seen(e, :find_all), seen(e, :reject),
          seen(e, :find, ret: false), seen(e, :detect, ret: false), seen(e, :partition),
          seen(e, :group_by, ret: 1), seen(e, :min_by, ret: 1), seen(e, :max_by, ret: 1),
          seen(e, :minmax_by, ret: 1), seen(e, :sort_by, ret: 1), seen(e, :each_entry),
          seen(e, :drop_while), seen(e, :min_by, 2, ret: 1), seen(e, :max_by, 3, ret: 1),
          seen(e, :grep, Object), seen(e, :grep_v, String), seen(e, :cycle, 2),
          seen(e, :zip), seen(e, :zip, [10, 20]),
        ]
        "#,
        PRELUDE,
    );
}

/// The methods that pass the values on as they came, and the ones that
/// yield the packed element, are what they were.
#[test]
fn the_other_methods_keep_their_way() {
    run_test_with_prelude(
        r#"
        e = Shapes.new
        [
          seen(e, :uniq, ret: 1), seen(e, :map), seen(e, :flat_map, ret: []), seen(e, :filter_map),
          seen(e, :count), seen(e, :find_index, ret: false), seen(e, :take_while), seen(e, :any?, ret: false),
          seen(e, :all?), seen(e, :sum, ret: 1), seen(e, :each_with_index), seen(e, :inject),
          e.uniq { |x| x.class }, e.uniq { |x, y| y }, Threes.new.uniq { |x, y, z| z > 0 },
          Twos.new.uniq { |*a| a.size }, e.uniq, e.uniq { 1 },
        ]
        "#,
        PRELUDE,
    );
}

/// A lambda given as the block is called with no argument for no value
/// (so one that takes a parameter raises) and binds several values the
/// way a block binds a lone Array.
#[test]
fn a_lambda_block_binds_several_values_as_a_block_does() {
    run_test_with_prelude(
        r#"
        LAMBDAS.map do |l|
          [Shapes, Twos, Threes].map do |c|
            [
              err { c.new.select(&l) }, err { c.new.reject(&l) }, err { c.new.find(&l) },
              err { c.new.partition(&l) }, err { c.new.group_by(&l) }, err { c.new.min_by(&l) },
              err { c.new.max_by(&l) }, err { c.new.minmax_by(&l) }, err { c.new.sort_by(&l) },
              err { c.new.each_entry(&l).class }, err { c.new.drop_while(&l) },
              err { c.new.cycle(2, &l) }, err { c.new.grep(Object, &l) },
              err { c.new.grep_v(String, &l) }, err { c.new.min_by(1, &l) },
              err { c.new.max_by(2, &l) }, err { c.new.zip([7, 8], &l) }, err { c.new.zip(&l) },
            ]
          end
        end
        "#,
        PRELUDE,
    );
}

/// The methods that pass the values on call a lambda as a lambda.
#[test]
fn a_lambda_block_of_the_other_methods_is_called_as_a_lambda() {
    run_test_with_prelude(
        r#"
        LAMBDAS.map do |l|
          [Shapes, Twos].map do |c|
            [
              err { c.new.uniq(&l) }, err { c.new.map(&l) }, err { c.new.flat_map(&l) },
              err { c.new.count(&l) }, err { c.new.any?(&l) },
            ]
          end
        end
        "#,
        PRELUDE,
    );
}

/// A lambda literal written as the block argument itself is handed over
/// without a Proc, and is a lambda all the same; a Method and a Symbol
/// take the packed element.
#[test]
fn lambda_literals_methods_and_symbols_as_the_block() {
    run_test_with_prelude(
        r#"
        def pair(x, i) = i > 0
        def one(x) = x.size
        a = [5, 6, 7]
        [
          a.each_with_index.select(&->(x, i) { i > 0 }),
          a.each_with_index.reject(&->(x, i) { i > 0 }),
          a.each_with_index.find(&->(x, i) { i > 0 }),
          a.each_with_index.partition(&->(x, i) { i > 0 }),
          a.each_with_index.group_by(&->(x, i) { i.odd? }),
          a.each_with_index.min_by(&->(x, i) { -i }),
          a.each_with_index.max_by(&->(x, i) { -i }),
          a.each_with_index.minmax_by(&->(x, i) { -i }),
          a.each_with_index.sort_by(&->(x, i) { -i }),
          a.each_with_index.drop_while(&->(x, i) { i < 1 }),
          a.each_with_index.grep(Array, &->(x, i) { x + i }),
          a.each_with_index.select(&->(x) { x[1] > 0 }),
          a.each_with_index.select(&->(x, i, j) { j.nil? && i > 0 }),
          a.each_with_index.select(&->(*r) { r.size == 1 }),
          a.each.with_index(1).select(&lambda { |x, i| i > 1 }),
          a.each.with_object(:o).find(&->(x, o) { o == :o }),
          err { a.each_with_index.find(&method(:pair)) },
          a.each_with_index.select(&method(:one)),
          a.each_with_index.find(&:first), Twos.new.select(&:first), Twos.new.sort_by(&:last),
          err { Shapes.new.select(&:nil?) }, err { Shapes.new.find(&:nil?) },
          (z = []; a.each.zip(a, &->(x, y) { z << x + y }); z), (z = []; a.each.zip(a) { |x, y| z << x + y }; z),
        ]
        "#,
        PRELUDE,
    );
}

/// `cycle` calls the block in the later rounds as it did in the first,
/// and a StopIteration raised by the block is the caller's.
#[test]
fn cycle_replays_the_shapes() {
    run_test_with_prelude(
        r#"
        e = Shapes.new
        r1 = []; e.cycle(3) { |*a| r1 << a }
        r2 = []; e.cycle { |*a| r2 << a; break if r2.size > 9 }
        r3 = []; Twos.new.cycle(2, &->(x, y) { r3 << [x, y] })
        r4 = []; Twos.new.cycle(2, &->(x, y, z) { r4 << [x, y, z] })
        r5 = []; [1, 2].each_slice(1).cycle(2) { |*a| r5 << a }
        n = 0
        r6 = begin
          Twos.new.cycle { |x, y| n += 1; raise StopIteration if n > 5 }
        rescue StopIteration
          :stop
        end
        [
          r1, r2, r3, r4, r5, r6, n, e.cycle(0) { }, e.cycle(-1) { }, Twos.new.cycle(1) { },
          err { e.cycle(2, &->(x) { x }) }, e.cycle(2).size, e.cycle.size, Twos.new.cycle(2).to_a,
        ]
        "#,
        PRELUDE,
    );
}

/// The same through call sites that are compiled with `each` and the
/// blocks in line.
#[test]
fn compiled_call_sites() {
    run_test_with_prelude(
        r#"
        def run(e, l)
          res = nil
          60.times do
            res = [
              e.select { |*a| a.size > 0 }, e.reject { |x, y| y }, e.find { |x, y| y },
              e.partition { |x| x }, e.group_by { |*a| a.size }, e.min_by { |*a| a.size },
              e.max_by { |*a| a.size }, e.sort_by { |*a| a.size }, e.drop_while { |*a| a.size < 1 },
              e.uniq { |*a| a.size }, (e.select(&l) rescue :arg), (e.min_by(&l) rescue :arg),
            ]
          end
          res
        end
        l = ->(x, y) { y }
        [run(Shapes.new, l), run(Twos.new, l), run(Threes.new, l), run(1..4, l), run([1, [2, 3]].each_with_index, l)]
        "#,
        PRELUDE,
    );
}
