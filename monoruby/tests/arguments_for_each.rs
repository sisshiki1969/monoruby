//! Arguments that an iterator passes on: `each_with_index(*args)` of an
//! Array to the `each` it walks with (#3214), and the keywords of
//! `Enumerator::Generator#each` to the generator's body (#3193).

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    def t
      yield
    rescue ArgumentError => e
      [e.class, e.message]
    end
    class Fwd < Array
      def each(*a, **k)
        yield [a, k]
        super() { |x| yield x }
      end
    end
    class Plain < Array; end
"#;

/// `Array#each_with_index` is Enumerable's in CRuby: without a block the
/// arguments are recorded, and with one `Array#each` refuses them.
#[test]
fn array_each_with_index() {
    run_test_with_prelude(
        r#"
        a = [3, 4]
        [
          a.method(:each_with_index).arity,
          t { a.each_with_index(1).size },
          t { a.each_with_index(1).inspect },
          t { a.each_with_index(1).to_a },
          t { a.each_with_index(1) { } },
          t { a.each_with_index(k: 1) { } },
          t { a.each_with_index(*[], **{}).to_a },
          t { a.send(:each_with_index, 1, 2) { } },
          t { Plain[3, 4].each_with_index(1) { } },
          t { r = []; [a.each_with_index { |x, i| r << [x, i] }.equal?(a), r] },
        ]
        "#,
        PRELUDE,
    );
}

/// A subclass whose `each` takes arguments gets them.
#[test]
fn array_subclass_each_with_index() {
    run_test_with_prelude(
        r#"
        a = Fwd[3, 4]
        [
          t { r = []; a.each_with_index(1, 2, z: 1) { |x, i| r << [x, i] }; r },
          t { r = []; a.each_with_index { |x, i| r << [x, i] }; r },
          t { a.each_with_index(1).to_a },
          t { a.each_with_index(1).size },
        ]
        "#,
        PRELUDE,
    );
}

/// The keywords of a direct call are the body's keywords; a Hash stays an
/// argument.
#[test]
fn generator_each_keywords() {
    run_test_with_prelude(
        r#"
        h = { q: 1 }
        g = Enumerator::Generator.new { |y, *a, **k| [a, k] }
        [
          g.each(1, k: 3) { },
          g.each(k: 3) { },
          g.each(1, "s" => 2) { },
          g.each(1, **h) { },
          g.each(*[1], **h) { },
          g.each(1, **{}) { },
          g.each({ k: 3 }) { },
          g.each(1, h) { },
          g.each(*[1, h]) { },
          g.each(k: 1),
          g.send(:each, 1, k: 3) { },
          g.method(:each).call(1, k: 3) { },
          g.to_enum(:each, 1, k: 3).each { },
          # the Enumerator records a Hash
          Enumerator.new { |y, *a, **k| [a, k] }.each(1, k: 3) { },
        ]
        "#,
        PRELUDE,
    );
}

/// Bodies with other parameters: named keywords, none at all, a lambda.
#[test]
fn generator_each_keywords_bound_by_the_body() {
    run_test_with_prelude(
        r#"
        h = { k: 3 }
        g = Enumerator::Generator
        named = g.new { |y, a, k: 9| [a, k] }
        rest = g.new { |y, *a| [a, a.last.equal?(h)] }
        strict = g.new(->(y, a, k:) { [a, k] })
        [
          t { named.each(1, k: 3) { } },
          t { named.each(1, z: 3) { } },
          t { named.each(h) { } },
          t { rest.each(1, k: 3) { } },
          t { rest.each(**h) { } },
          t { rest.each(h) { } },
          t { strict.each(1, k: 3) { } },
          t { strict.each(1, h) { } },
          t { g.new(->(y, a) { a }).each(k: 3) { } },
        ]
        "#,
        PRELUDE,
    );
}

/// One call site, compiled, with and without keywords in turns.
#[test]
fn generator_each_keywords_compiled() {
    run_test(
        r#"
        g = Enumerator::Generator.new { |y, *a, **k| y << a.size << k.size; [a, k] }
        s = 0
        r = nil
        120.times do |i|
          r = i.odd? ? g.each(1, k: i) { |x| s += x } : g.each(i) { |x| s += x }
          g.each { |x| s += x }
        end
        [s, r, g.each(7) { }]
        "#,
    );
}

/// A `ruby2_keywords` method called with positional arguments alone takes
/// them as they are, a flagged Hash included.
#[test]
fn ruby2_keywords_method_positional_arguments() {
    run_test_with_prelude(
        r#"
        h = { k: 1 }
        flagged = r2k(k: 1).last
        res = [r2k, r2k(1, 2), opt(1), opt(1, 2, 3), r2k(h).last.equal?(h)]
        res << [h, r2k(h).last, flagged, r2k(flagged).last].map { |x| Hash.ruby2_keywords_hash?(x) }
        res << show(*r2k(1, k: 2)) << show(*r2k(1, h)) << show(*r2k(flagged))
        res << begin; opt; rescue ArgumentError => e; e.message; end
        res
        "#,
        r#"
        ruby2_keywords def r2k(*a) = a
        ruby2_keywords def opt(x, y = 5, *a) = [x, y, a]
        def show(*a, **k) = [a, k]
        "#,
    );
}
