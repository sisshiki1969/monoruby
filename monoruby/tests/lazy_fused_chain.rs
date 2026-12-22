//! `Enumerator::Lazy` as one fused chain (#2627, #2639).
//!
//! A chain of lazy operators runs as one walk of its base with one block
//! that takes each element through every stage, as in CRuby
//! (`lazy_init_yielder` / `lazy_yielder_result`), instead of one
//! generator per stage:
//!
//! - what the base yields is packed once and carries a "was several
//!   values" flag: `map`, `flat_map`, `filter_map`, `take_while` and
//!   `drop_while` call their block with the values, the others with the
//!   packed value, and only a stage that replaces the value clears the
//!   flag; a yield of no value is `nil`;
//! - a chain's `each` answers `nil`, and the base's `yield` answers the
//!   value as the chain left it;
//! - `take` ends the walk after the element that used up its count, even
//!   when a later stage drops that element, and `take(0)` never starts it;
//! - the state of `take` / `drop` / `drop_while` / `with_index` / `uniq` /
//!   `zip` belongs to one `each`, so a chain can be walked again, and from
//!   inside its own walk.
//!
//! Each case runs often enough for the chain's block to be compiled.

use monoruby::tests::*;

const PRELUDE: &str = r##"
  t = ->(&b) { begin; b.call; rescue Exception => e; "#{e.class}: #{e.message}"; end }
  class LazyMulti
    include Enumerable
    def each
      yield 1, 2
      yield
      yield 3
      yield [4, 5]
      self
    end
  end
  class LazyEachArgs
    def each(*a) = yield(a)
  end
  class LazyYieldValue
    attr_reader :got
    def each
      @got = []
      3.times { |i| @got << (yield i) }
    end
  end
  class LazyToAry
    def to_ary = [7, 8]
  end
  def lazy_return_from_block = (1..3).lazy.map { |x| return 9 }.to_a
  def lazy_orphan = (1..3).lazy.map { |x| return 9 }
  m = LazyMulti.new
  a = (1..40).to_a
"##;

fn check(code: &str) {
    run_test_with_prelude(code, PRELUDE);
}

#[test]
fn the_values_of_a_yield_reach_the_first_block() {
    check(
        r##"
        r = []
        [m.lazy.map { |*a| a }.to_a,
         m.lazy.flat_map { |*a| [a] }.to_a,
         m.lazy.filter_map { |*a| a }.to_a,
         (m.lazy.take_while { |*a| r << a; true }.to_a; r),
         (r = []; m.lazy.drop_while { |*a| r << a; false }.to_a; r),
         m.lazy.map(&->(a = :x, b = :y) { [a, b] }).to_a]
        "##,
    );
}

#[test]
fn the_packed_value_reaches_the_other_blocks() {
    check(
        r##"
        r = []
        [m.lazy.select { |*a| r << a; true }.to_a,
         m.lazy.reject { |*a| r << a; false }.to_a,
         m.lazy.uniq { |*a| r << a; a }.to_a,
         m.lazy.grep(Object) { |*a| a }.to_a,
         m.lazy.grep_v(Integer) { |*a| a }.to_a,
         m.lazy.with_index { |*a| r << a }.to_a,
         r]
        "##,
    );
}

#[test]
fn a_stage_that_passes_the_value_on_keeps_the_values_apart() {
    check(
        r##"
        [m.lazy.select { true }.map { |*a| a }.to_a,
         m.lazy.reject { false }.map { |*a| a }.to_a,
         m.lazy.take(3).map { |*a| a }.to_a,
         m.lazy.drop(0).map { |*a| a }.to_a,
         m.lazy.take_while { true }.map { |*a| a }.to_a,
         m.lazy.drop_while { false }.map { |*a| a }.to_a,
         m.lazy.compact.map { |*a| a }.to_a,
         m.lazy.uniq.map { |*a| a }.to_a,
         m.lazy.grep(Object).map { |*a| a }.to_a,
         m.lazy.grep_v(Symbol).map { |*a| a }.to_a,
         m.lazy.zip([7, 8, 9, 10]).map { |*a| a }.to_a,
         t.() { m.lazy.select { true }.map(&->(a, b) { [a, b] }).first(1) }]
        "##,
    );
}

#[test]
fn a_stage_that_replaces_the_value_makes_it_one() {
    check(
        r##"
        [m.lazy.map { |*a| a }.map { |*a| a }.to_a,
         m.lazy.filter_map { |*a| a }.map { |*a| a }.to_a,
         m.lazy.grep(Object) { |x| x }.map { |*a| a }.to_a,
         m.lazy.with_index { }.map { |*a| a }.to_a,
         m.lazy.with_index.map { |*a| a }.to_a,
         m.lazy.with_index(5).select { |*a| a.size == 1 }.map { |v, i| i }.to_a,
         t.() { m.lazy.map { |a| a }.map(&->(a, b) { [a, b] }).first(1) }]
        "##,
    );
}

#[test]
fn what_each_and_the_source_yield_answer() {
    check(
        r##"
        o = LazyYieldValue.new
        [(1..3).lazy.map { |x| x }.each { },
         (1..3).lazy.select { |x| x }.take(2).each { },
         (1..3).lazy.flat_map { |x| [x] }.each { },
         (1..3).lazy.each { },
         (o.to_enum.lazy.map { |x| x * 10 }.each { :blk }; o.got),
         (o.to_enum.lazy.select { |x| x.odd? }.map { |x| x * 10 }.each { :blk }; o.got),
         (o.to_enum.lazy.each { :blk }; o.got),
         Enumerator::Lazy.new([1, 2]) { |y, v| r = y.yield(v); y << r }.map { |x| x * 3 }.to_a]
        "##,
    );
}

#[test]
fn each_with_arguments_and_without_a_block() {
    check(
        r##"
        o = LazyEachArgs.new
        l = (1..3).lazy.map { |x| x * 2 }
        r = []
        [o.to_enum.lazy.each(1, 2) { |x| r << x },
         o.to_enum.lazy.map { |x| x }.each(1, 2) { |x| r << x },
         o.to_enum.lazy.map { |x| x }.force(1, 2),
         r,
         l.each.equal?(l), l.each(1).class, l.lazy.equal?(l),
         l.eager.class, l.eager.to_a, l.force, l.to_enum(:each_slice, 2).to_a]
        "##,
    );
}

#[test]
fn every_stage_in_a_compiled_chain() {
    check(
        r##"
        r = []
        [a.lazy.map { |x| x + 1 }.to_a,
         a.lazy.select { |x| x.odd? }.to_a,
         a.lazy.reject { |x| x.odd? }.to_a,
         a.lazy.filter_map { |x| x * 2 if x % 3 == 0 }.to_a,
         a.lazy.take(7).to_a,
         a.lazy.take_while { |x| x < 9 }.to_a,
         a.lazy.drop(33).to_a,
         a.lazy.drop_while { |x| x < 35 }.to_a,
         a.lazy.with_index(3).first(4),
         (a.lazy.with_index { |x, i| r << x * i if i > 37 }.to_a.size),
         r,
         (a + [nil, nil]).lazy.compact.to_a.size,
         a.lazy.grep(10..12).to_a,
         a.lazy.grep(10..12) { |x| -x }.to_a,
         a.lazy.grep_v(2..39).to_a,
         a.lazy.grep_v(2..39) { |x| -x }.to_a,
         a.lazy.uniq { |x| x % 4 }.to_a,
         (a + a).lazy.uniq.to_a.size,
         a.lazy.zip(a, 1..3).first(4),
         a.lazy.flat_map { |x| [x, -x] }.first(5)]
        "##,
    );
}

#[test]
fn long_chains() {
    check(
        r##"
        [a.lazy.map { |x| x + 1 }.select { |x| x.odd? }.map { |x| x * 2 }.to_a,
         a.lazy.select { |x| x > 5 }.map { |x| x + 1 }.first(5),
         a.lazy.map { |x| x * 3 }.reject(&:even?).with_index.map { |x, i| x - i }.drop(2).take(4).to_a,
         a.lazy.drop_while { |x| x < 5 }.take_while { |x| x < 30 }.filter_map { |x| x if x % 7 == 0 }.to_a,
         a.lazy.map(&:to_s).select { |s| s.size == 1 }.map(&:to_sym).to_a,
         a.lazy.select(&:even?).reject(&:zero?).filter_map(&:succ).uniq { |x| x % 5 }.to_a,
         a.lazy.map(&2.method(:+)).map(&->(x) { x * 2 }).first(3),
         a.lazy.map { |x| x + 1 }.sum,
         a.lazy.map { |x| x + 1 }.include?(41),
         a.lazy.map { |x| x * 2 }.find { |x| x > 9 },
         a.lazy.select(&:even?).each_slice(3).map(&:sum).first(2),
         a.lazy.map { |x| x * 2 }.each_with_index.first(2),
         a.lazy.map { |x| x }.chunk_while { |p, q| q == p + 1 }.first(1).map(&:size),
         {a: 1, b: 2}.lazy.select { |k, v| v > 1 }.map { |k, v| k }.to_a,
         %w[a b c].each_with_index.lazy.select { |s, i| i > 0 }.map { |s, i| s * i }.to_a,
         (1..Float::INFINITY).lazy.map { |x| x * 2 }.select { |x| x % 3 == 0 }.first(3)]
        "##,
    );
}

#[test]
fn take_ends_the_walk() {
    check(
        r##"
        c = 0
        src = (1..Float::INFINITY).lazy.map { |x| c += 1; x }
        [src.take(2).to_a, c,
         # the element that used up the count is dropped later: still the last
         src.take(2).select { false }.to_a, c,
         src.take(3).map { |x| x * 2 }.take(2).to_a, c,
         src.select(&:even?).take(2).to_a, c,
         # take(0) never touches the source, nor does anything on top of it
         src.take(0).to_a, src.take(0).each { }, src.take(0).map { 1 }.first(1),
         src.map { 1 }.take(0).select { true }.to_a, c,
         src.take_while { |x| x < 3 }.to_a, c,
         src.first(2), c,
         t.() { (1..3).lazy.take(-1) }, t.() { (1..3).lazy.drop(-1) }]
        "##,
    );
}

#[test]
fn the_state_of_a_stage_belongs_to_one_walk() {
    check(
        r##"
        l = a.lazy.take(4).drop(1).with_index.uniq { |x, i| i % 2 }
        z = (1..3).lazy.zip(4..6)
        d = a.lazy.drop_while { |x| x < 38 }
        r = []
        n = a.lazy.take(2)
        n.each { |p| n.each { |q| r << [p, q] } }
        [l.to_a, l.to_a, z.to_a, z.to_a, d.to_a, d.first(1), r,
         l.dup.to_a, l.clone.first(1), l.freeze.to_a]
        "##,
    );
}

#[test]
fn flat_map_flattens_one_level() {
    check(
        r##"
        o = LazyToAry.new
        l = (1..2).lazy.flat_map { |x| [x] }
        [(1..3).lazy.flat_map { |x| [x, [x]] }.to_a,
         (1..3).lazy.flat_map { |x| x }.to_a,
         (1..3).lazy.flat_map { |x| [] }.to_a,
         (1..2).lazy.flat_map { |x| o }.to_a,
         (1..2).lazy.flat_map { |x| [x].each }.to_a.map(&:class),
         (1..3).lazy.flat_map { |x| (x..3).lazy.map { |y| y * 10 } }.select(&:positive?).to_a,
         (1..Float::INFINITY).lazy.flat_map { |x| (x..Float::INFINITY).lazy }.first(3),
         (1..Float::INFINITY).lazy.flat_map { |x| [x, x] }.take(3).to_a,
         (1..3).lazy.flat_map { |x| [[x, x]] }.flat_map { |p| p }.take(5).to_a,
         (1..3).lazy.select(&:odd?).flat_map { |x| [x, -x] }.map { |x| x * 2 }.reject { |x| x == -2 }.to_a,
         Enumerator.new { |y| loop { y << [1, 2] } }.lazy.take(3).flat_map { |x| x }.force,
         l.size, l.inspect, l.map { }.inspect,
         (1..2).lazy.collect_concat { |x| [x] }.inspect,
         l.next, l.peek, l.next, t.() { l.next }]
        "##,
    );
}

#[test]
fn zip_with_arrays_and_other_enumerables() {
    check(
        r##"
        [(1..3).lazy.zip([4, 5], [6]).to_a,
         (1..3).lazy.zip(4..5, [6]).to_a,
         (1..3).lazy.zip((4..Float::INFINITY).lazy.map { |x| x * 2 }).to_a,
         (1..3).lazy.zip(LazyToAry.new).to_a,
         (1..3).lazy.zip.to_a,
         (1..3).lazy.map { |x| x * 2 }.zip([1, 2, 3]).map { |p, q| p + q }.to_a,
         (r = []; (1..2).lazy.zip([3, 4]) { |p| r << p }; r),
         t.() { (1..3).lazy.zip(1) }]
        "##,
    );
}

#[test]
fn external_iteration_of_a_chain() {
    check(
        r##"
        l = (1..5).lazy.select(&:odd?).map { |x| x * 2 }
        k = (1..3).lazy.take(2)
        [l.next, l.peek, l.next, l.next, t.() { l.next },
         k.next, (k.rewind; k.next), k.next, t.() { k.peek }]
        "##,
    );
}

#[test]
fn sizes_and_inspect() {
    check(
        r##"
        l = (1..9).lazy
        [l.size, l.map { }.size, l.select { }.size, l.reject { }.size,
         l.filter_map { }.size, l.take(3).size, l.take(20).size, l.drop(3).size,
         l.drop(20).size, l.map { }.take(2).drop(1).size, l.select { }.take(2).size,
         l.take_while { }.size, l.drop_while { }.size, l.with_index.size,
         l.map { }.with_index.size, l.with_index { }.size, l.zip([1]).size,
         l.uniq.size, l.compact.size, l.grep(1).size, l.flat_map { }.size,
         (1..Float::INFINITY).lazy.map { }.size, (1..Float::INFINITY).lazy.take(3).size,
         l.eager.size, l.lazy.size, l.force.size,
         l.inspect, l.map { }.collect { }.inspect,
         l.select { }.filter { }.find_all { }.reject { }.inspect,
         l.grep(1).grep_v(2).zip([1]).take(3).take_while { }.inspect,
         l.drop(1).drop_while { }.uniq.compact.filter_map { }.with_index(2).inspect]
        "##,
    );
}

#[test]
fn the_blocks_keep_their_own_control_flow() {
    check(
        r##"
        [t.() { (1..3).lazy.map { |x| break 5 }.to_a },
         t.() { (1..3).lazy.select { |x| break 5 }.first(1) },
         (1..3).lazy.map { |x| next 7; 1 }.to_a,
         lazy_return_from_block,
         t.() { lazy_orphan.to_a },
         (1..3).lazy.map(&->(x) { return x * 2 }).to_a,
         t.() { [[1, 2]].lazy.map(&->(a, b) { a + b }).to_a },
         t.() { [[1, 2]].lazy.select(&->(a, b) { a + b }).to_a },
         [[1, 2]].lazy.map { |a, b| a + b }.to_a,
         [[1, 2], 3].lazy.map { |a, b = :d| [a, b] }.to_a,
         [[1, 2], 3].lazy.map { [_1, _2] }.to_a,
         [[1, 2], 3].lazy.select { it }.to_a,
         (1..2).lazy.map { |x, k: 3| x + k }.to_a,
         (1..3).lazy.map(&->(a, b) { a + b }.curry[10]).to_a,
         t.() { (1..3).lazy.map { |x| raise "boom#{x}" }.first },
         catch(:t) { (1..3).lazy.map { |x| throw :t, x * 4 }.to_a }]
        "##,
    );
}

#[test]
fn lazy_new_under_a_chain() {
    check(
        r##"
        [Enumerator::Lazy.new([1, 2, 3]) { |y, v| y << v << v * 10 }.map { |x| x + 1 }.select(&:odd?).first(2),
         Enumerator::Lazy.new([1, 2]) { |y, v| y.yield v, v * 10 }.map { |p, q| [p, q] }.to_a,
         Enumerator::Lazy.new([1, 2]) { |y, v| y.yield v, v * 10 }.select { true }.map { |*p| p }.to_a,
         Enumerator::Lazy.new(a) { |y, v| y << v if v > 38 }.with_index.to_a]
        "##,
    );
}
