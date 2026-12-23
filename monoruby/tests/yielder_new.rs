//! `Enumerator::Yielder.new { }` (#2924): a Yielder made with a block of
//! its own calls that block from `<<`, `yield` and `to_proc`
//! (CRuby's `yielder_initialize` keeps `rb_block_proc()`), and the
//! keywords `yield` is called with stay keywords (#2938).

use monoruby::tests::*;

const PRELUDE: &str = r##"
def t
  yield
rescue Exception => e
  [e.class, e.message]
end
Y = Enumerator::Yielder
"##;

#[test]
fn yielder_with_its_own_block() {
    run_test_with_prelude(
        r##"
        y = Y.new { |*x| [:blk, x] }
        [
          (y << 1).equal?(y), (y << 1 << 2).equal?(y),
          y.yield, y.yield(1), y.yield(1, 2), y.yield(1, a: 2), y.yield([1, 2]),
          y.to_proc.call(3), y.to_proc.call(3, 4), y.to_proc.lambda?, y.to_proc.arity,
          [1, 2].each(&y), [1, 2].map(&y),
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn yielder_new_arguments() {
    run_test_with_prelude(
        r##"
        [
          t { Y.new }, t { Y.new(1) { } }, t { Y.new(1) },
          t { Y.allocate << 1 }, t { Y.allocate.yield }, t { Y.allocate.to_proc.call },
          Y.allocate.to_proc.class, Y.new { 7 }.instance_variables,
          Y.instance_methods(false).sort, Y.private_instance_methods(false).sort,
          t { Marshal.dump(Y.new { }) },
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn yielder_block_kinds() {
    run_test_with_prelude(
        r##"
        z = nil
        [
          t { Y.new(&->(a) { a }).yield(1, 2) }, t { Y.new(&->(a, b) { a }) << 1 },
          Y.new { |a, b| [a, b] }.yield([1, 2]), (Y.new { |a, b| z = [a, b] } << [1, 2]; z),
          Y.new(&[].method(:push)).yield(1, 2), Y.new(&:to_s).yield(1),
          t { Y.new { raise "x" } << 1 }, t { Y.new { break 5 } << 1 },
          Y.new { 7 }.freeze.yield,
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn yielder_initialize_and_subclasses() {
    run_test_with_prelude(
        r##"
        y2 = Y.new { 1 }
        y2.send(:initialize) { 2 }
        c = Class.new(Y)
        d = Class.new(Y) { def initialize(k) = super() { |x| x * k } }
        f = Y.allocate.freeze
        f.send(:initialize) { 3 }
        [y2.yield, c.new { |x| x * 2 }.yield(4), d.new(3).yield(4), f.yield, f.frozen?]
        "##,
        PRELUDE,
    );
}

#[test]
fn generator_yielders_are_unchanged() {
    run_test_with_prelude(
        r##"
        k = nil
        r = []
        Enumerator.new { |yy| k = yy.class.to_s; yy << 1; yy.yield(2, 3); [4, 5].each(&yy) }.each { |*x| r << x }
        e = Enumerator.new { |yy| [1, 2].each_with_index(&yy) }
        [k, r, e.to_a, e.next, e.lazy.map { |a, i| a + i }.to_a, t { Enumerator.new { |yy| yy << 1 }.each }.class]
        "##,
        PRELUDE,
    );
}

/// `Yielder#yield` hands its keywords on as keywords (#2938, CRuby's
/// `RB_PASS_CALLED_KEYWORDS`): the block's parameters decide what
/// becomes of them.
#[test]
fn yield_passes_keywords_on() {
    run_test_with_prelude(
        r##"
        e = Enumerator.new do |yy|
          yy.yield(1, k: 2)
          yy.yield(3, {k: 4})
          yy.yield(k: 5)
          yy.yield({k: 6})
          yy.yield(7, **{})
          yy.yield([8, 9], j: 1)
          yy.yield
        end
        s = Enumerator.new { |yy| yy.yield(1, "s" => 2) }
        a = []
        e.each { |x = :none, k: 0, **o| a << [x, k, o] }
        b = []
        e.each { |*x, **k| b << [x, k] }
        c = []
        e.each { |x| c << x }
        d = []
        e.each { |x, z| d << [x, z] }
        l = []
        e.each(&->(*x, **k) { l << [x, k] })
        [
          a, b, c, d, l, t { e.each(&->(x) { x }) }, t { e.each { |x, k:| } },
          t { s.each { |x, k: 0| } }, t { s.each { |x, **k| k } }, t { e.each { |x, k: 0| } },
        ]
        "##,
        PRELUDE,
    );
}

/// The consumers that pack the values see the keywords as a trailing
/// Hash, as before.
#[test]
fn yielded_keywords_reach_the_packing_consumers_as_a_hash() {
    run_test_with_prelude(
        r##"
        e = Enumerator.new { |yy| yy.yield(1, k: 2); yy.yield(k: 5); yy.yield(3) }
        [
          e.to_a, e.next, e.first, e.first(2), e.map { |x| x }, e.map { |x = :n, k: 0| [x, k] },
          e.each_with_index.to_a, e.each_slice(2).to_a, e.lazy.map { |x| x }.to_a,
          e.lazy.map { |x = :n, k: 0| [x, k] }.to_a, e.zip([9]), e.select { |x| true },
          e.inject([]) { |m, x| m << x }, (e + e).first(4),
        ]
        "##,
        PRELUDE,
    );
}

/// A yielder made with a block, a yielder standing in for a block
/// (`to_proc`), and a `&:sym` consumer take the keywords the same way.
#[test]
fn keywords_through_a_yielder_of_ones_own() {
    run_test_with_prelude(
        r##"
        o = Object.new
        def o.foo(k: 0) = [:foo, k]
        def o.each = (yield 1, k: 2; yield k: 3; yield 4, {k: 5})
        y2 = Y.new { |x = :n, k: 0| [x, k] }
        r = []
        o.each(&Y.new { |*x, **k| r << [x, k] })
        [
          y2.yield(1, k: 2), y2.yield(k: 3), y2.yield({k: 4}), y2.yield(5, **{}), (y2 << {k: 7}).equal?(y2),
          r, y2.to_proc.lambda?, y2.to_proc.arity,
          Enumerator.new { |yy| yy.yield(o, k: 1) }.each(&:foo),
          t { Enumerator.new { |yy| yy.yield }.each(&:foo) },
        ]
        "##,
        PRELUDE,
    );
}
