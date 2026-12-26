//! What a Lazy with a `flat_map` in it answers the method its source
//! Enumerator was made from (`a.map!.lazy.flat_map { ... }`, #2879): the
//! last value the `flat_map` yielded, as the stages after it left it
//! (CRuby's `lazy_yielder_result` returns `memo_value`), or the source's
//! element if there was none. What the consumer's block answers plays no
//! part.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    class ToAry
      def initialize(a) = @a = a
      def to_ary = @a
    end
    BLOCKS = [
      proc { |x| [x, 10] }, proc { |x| [] }, proc { |x| [false] }, proc { |x| x }, proc { |x| nil },
      proc { |x| [x, 7].lazy }, proc { |x| [].lazy }, proc { |x| [1, 2].lazy.each_with_index },
      proc { |x| ToAry.new([x, 5]) }, proc { |x| ToAry.new([]) }, proc { |x| [[x, 1], [x, 2]] },
    ]
    BEFORE = [
      -> (l) { l }, -> (l) { l.map { |x| [x] } }, -> (l) { l.select { |x| x != 1 } },
      -> (l) { l.each_with_index }, -> (l) { l.take(2) }, -> (l) { l.flat_map { |x| [x, 4] } },
    ]
    AFTER = [
      -> (l) { l }, -> (l) { l.map { |x| x.to_s } }, -> (l) { l.select { |x| x == 10 } },
      -> (l) { l.reject { true } }, -> (l) { l.with_index }, -> (l) { l.flat_map { |x| [x, 6] } },
      -> (l) { l.flat_map { |x| [] } }, -> (l) { l.flat_map { |x| [x] }.map { |x| [x, :m] } },
      -> (l) { l.take(3) }, -> (l) { l.zip([7, 8, 9]) }, -> (l) { l.eager.lazy.map { |x| 2 } },
    ]
    SOURCES = [
      -> { a = [3, 1, 2]; [a.map!, a] }, -> { a = [3, 1, 2]; [a.select!, a] },
      -> { a = [[1, 2], [3, 4]]; [a.map!, a] },
    ]
"#;

#[test]
fn flat_map_answers_its_last_element() {
    run_test_with_prelude_rounds(
        r#"
        cases = SOURCES.product(BEFORE[0, 1], BLOCKS, AFTER) + SOURCES[0, 1].product(BEFORE, BLOCKS, AFTER[1, 1])
        cases.map do |src, before, blk, after|
          e, a = src.call
          [after.(before.(e.lazy).flat_map(&blk)).to_a, a]
        end
        "#,
        PRELUDE,
        1,
    );
}

#[test]
fn the_consumer_of_a_flat_map_does_not_matter() {
    run_test(
        r#"
        r = []
        a = [1, 2, 3]; a.map!.lazy.flat_map { |x| [x, 10] }.each { |x| :other }; r << a
        a = [1, 2, 3]; a.map!.lazy.flat_map { |x| [x, 10] }.each_slice(2) { }; r << a
        a = [1, 2, 3]; r << a.map!.lazy.flat_map { |x| [x, 10] }.first(2) << a
        a = [1, 2, 3]; r << a.find.lazy.flat_map { |x| [x, nil] }.to_a << a.map!.lazy.flat_map { |x| [] }.eager.map { 1 } << a
        # One `flat_map` with and without a stage on top.
        a = [1, 2, 3]; f = a.map!.lazy.flat_map { |x| [x, 4] }; g = f.map { |x| x + 1 }
        r << g.to_a << a.dup << f.to_a << a
        r
        "#,
    );
}

// A Lazy that yields several values at a time hands them to the next stage
// as such.
#[test]
fn flat_map_passes_several_values_on() {
    run_test(
        r#"
        l = [0].lazy.flat_map { |x| [5, 6].lazy.each_with_index }
        [l.to_a, l.map { |x| x }.to_a, l.map { |x, i| [i, x] }.to_a, l.select { |x| x }.to_a,
         l.take_while { |x| x == 5 }.to_a, l.flat_map { |x| [x] }.to_a, l.first]
        "#,
    );
}
