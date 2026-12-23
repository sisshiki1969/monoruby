//! `Enumerator::Yielder.new { }` (#2924): a Yielder made with a block of
//! its own calls that block from `<<`, `yield` and `to_proc`
//! (CRuby's `yielder_initialize` keeps `rb_block_proc()`).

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
