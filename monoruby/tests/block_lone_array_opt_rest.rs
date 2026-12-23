//! A block `|x = d, *a|` takes a lone Array argument as `x` (#2716).
//!
//! CRuby spreads a lone Array over a block's parameters only when there is
//! more than one positional parameter (a rest counts) and one of them is
//! required or two are optional (`setup_parameters_complex`: `min_argc > 0
//! || opt_num > 1`). One optional parameter in front of a rest does not
//! qualify; every neighbouring shape does, or has a single parameter.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    def y1(v) = yield(v)
    def y0 = yield
    def y2(a, b) = yield(a, b)
    def ys(v) = yield(*v)
    class TA; def to_ary = [1, 2]; end
    class TN; def to_ary = nil; end
    BLOCKS = [
      proc { |x = :d, *a| [x, a] },
      proc { |x = :d, *a, k: 1| [x, a, k] },
      proc { |x = :d, *a, **kw| [x, a, kw] },
      proc { |x = :d, *a, &b| [x, a, b] },
      proc { |x = :d, *| [x] },
      proc { |x = :d| [x] },
      proc { |x = :d, y = :e| [x, y] },
      proc { |x = :d, y = :e, *a| [x, y, a] },
      proc { |x = :d, *a, z| [x, a, z] },
      proc { |*a| [a] },
      proc { |*a, z| [a, z] },
      proc { |x| [x] },
      proc { |x,| [x] },
      proc { |x, y| [x, y] },
      proc { |x, *a| [x, a] },
      proc { |x, y = :e| [x, y] },
      proc { |x = :d, k: 1| [x, k] },
      proc { |x, k: 1| [x, k] },
    ]
    def show(v) = v.inspect.gsub(/#<T([AN])[^>]*>/, 'T\1')
    def bind(a)
      BLOCKS.map do |b|
        show([
          y1(a, &b), b.call(a), b.(a), b[a], b.yield(a), [a].map(&b), [a].each_with_index.map(&b),
          ys([a], &b), y2(a, 9, &b), y0(&b),
        ])
      end
    end
"#;

#[test]
fn a_lone_array() {
    run_test_with_prelude(
        r#"[bind([7, 8]), bind([]), bind([7]), bind([[7, 8]]), bind([7, {k: 2}])]"#,
        PRELUDE,
    );
}

#[test]
fn a_lone_value_that_is_no_array() {
    run_test_with_prelude(r#"[bind(5), bind(nil), bind(TA.new), bind(TN.new)]"#, PRELUDE);
}

/// Literal blocks at call sites that are compiled: a `yield` in a Ruby
/// method, the iterators of Array and Hash, a keyword next to the rest.
#[test]
fn literal_blocks_at_compiled_sites() {
    run_test_with_prelude(
        r#"
        def lit(v)
          r = []
          60.times do
            r = [
              y1(v) { |x = :d, *a| [x, a] },
              [v].map { |x = :d, *a| [x, a] },
              [v].each_with_index.map { |x = :d, *a| [x, a] },
              y1(v) { |x = :d, *a, k: 3| [x, a, k] },
              y1(v) { |x = :d, y = :e, *a| [x, y, a] },
              y1(v) { |x, *a| [x, a] },
              y1([7, 8]) { |x = :d, *a| [x, a] },
              [[1, 2], [3, 4]].map { |x = :d, *a| [x, a] },
              {a: 1}.map { |x = :d, *a| [x, a] },
              {a: 1}.each_with_object([]) { |x = :d, *a| a[0] << x },
              [[1, 2]].each_with_object(:o).map { |x = :d, *a| [x, a] },
              [[1, 2]].sort_by { |x = :d, *a| a.size },
            ]
          end
          show(r)
        end
        [lit([7, 8]), lit([]), lit(5), lit(nil), lit(TA.new), lit([[1], 2])]
        "#,
        PRELUDE,
    );
}

/// What the shape reports and how it binds as a method or a lambda is
/// unchanged.
#[test]
fn arity_and_method_style_binding() {
    run_test_with_prelude(
        r#"
        define_singleton_method(:dm) { |x = :d, *a| [x, a] }
        l = lambda { |x = :d, *a| [x, a] }
        pr = proc { |x = :d, *a| [x, a] }
        [
          pr.arity, pr.parameters, pr.lambda?, l.arity, dm([7, 8]), dm, dm(1, 2),
          l.([7, 8]), y1([7, 8], &l), l.(), pr.(1, 2), pr.(), pr.curry.([7, 8]),
        ]
        "#,
        PRELUDE,
    );
}
