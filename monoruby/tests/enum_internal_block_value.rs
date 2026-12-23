//! What the method an Enumerator was made from sees as the value of its
//! block (#2837).
//!
//! `[3, 1, 2].find` is an Enumerator that runs `find` with the block of
//! whatever walks it, and that block is the consumer's internal one. In
//! CRuby the internal block of most of `Enumerable` (`collect_i`,
//! `find_all_i`, `count_i`, ...) answers nil, so `find` goes on to the
//! end and `a.find.map { |x| x }` is every element; a few answer
//! something on purpose: `each_with_index` and `each_with_object` the
//! value of the block they were given, `each_slice` and `each_cons` that
//! value for an element that completed a slice and nil for the others,
//! `to_h` the Hash it builds.
//!
//! Here those internal blocks are Ruby blocks in `builtins/enumerable.rb`,
//! and each one ends with the value CRuby's function returns.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    # An Enumerable of its own on top of an Enumerator: Enumerable's
    # methods where Enumerator has its own (`each_with_index`, ...).
    class W
      include Enumerable
      def initialize(e) = @e = e
      def each(*a, &b) = @e.each(*a, &b)
    end
    SOURCES = [
      -> { r = [3, 1, 2]; [r.find, r] },
      -> { r = [3, 1, 2]; [r.find_index, r] },
      -> { r = [3, 1, 2]; [r.take_while, r] },
      -> { r = [3, 1, 2]; [r.drop_while, r] },
      -> { r = [3, 1, 2]; [r.map!, r] },
      -> { r = [3, 1, 2]; [r.delete_if, r] },
      -> { r = [3, 1, 2]; [r.select!, r] },
      -> { r = [3, 1, 2]; [r.bsearch, r] },
      -> { r = [3, 1, 2]; [r.min_by, r] },
      -> { r = {a: 3, b: 1}; [r.find, r] },
      -> { r = {a: 3, b: 1}; [r.transform_values!, r] },
      -> { r = {a: 3, b: 1}; [r.reject!, r] },
      -> { r = (1..3); [r.find, r] },
      -> { r = (1..3); [r.take_while, r] },
    ]
    def each_source(wrap = false)
      SOURCES.map do |s|
        e, r = s.call
        e = W.new(e) if wrap
        v = begin
          yield e
        rescue TypeError, ArgumentError => ex
          ex.class
        end
        [v.equal?(e) ? :self : v, r]
      end
    end
"#;

fn all_sources(consumers: &[&str]) {
    for c in consumers {
        for wrap in ["", "true"] {
            run_test_with_prelude(&format!("each_source({wrap}) {{ |e| e.{c} }}"), PRELUDE);
        }
    }
}

#[test]
fn internal_blocks_that_answer_nil() {
    all_sources(&[
        "map { |x| x }",
        "flat_map { |x| [x] }",
        "filter_map { true }",
        "select { true }",
        "reject { true }",
        "partition { true }",
        "group_by { |x| x }",
        "sort_by { 1 }",
        "min_by { 1 }",
        "max_by { 1 }",
        "minmax_by { 1 }",
        "uniq { |x| x }",
        "count { true }",
        "find_index { false }",
        "take_while { true }",
        "drop_while { false }",
        "grep(Object) { true }",
        "grep_v(Symbol) { true }",
        "sum { 1 }",
        "inject { |a, b| b }",
        "inject(0) { |a, b| a }",
        "min { |a, b| 0 }",
        "max { |a, b| 0 }",
        "minmax { |a, b| 0 }",
        "cycle(1) { true }",
        "each_entry { true }",
        "chunk_while { true }.to_a",
        "slice_when { true }.to_a",
        "slice_before { true }.to_a",
        "slice_after { true }.to_a",
        "chunk { true }.to_a",
    ]);
}

#[test]
fn internal_blocks_without_a_block_of_their_own() {
    all_sources(&[
        "to_a",
        "first(2)",
        "take(2)",
        "drop(1)",
        "count",
        "count(1)",
        "find_index(2)",
        "include?(2)",
        "inject(:+)",
        "tally",
        "uniq",
        "compact",
        "to_set.to_a",
        "each_entry.to_a",
        "each_slice(2).to_a",
        "each_cons(2).to_a",
        "each_with_index.to_a",
        "zip([7, 8, 9])",
        "grep(1..2)",
        "lazy.map { true }.to_a",
        "lazy.select { true }.first(2)",
    ]);
}

/// `each_with_index`, `each_with_object`, `each_slice`, `each_cons` and
/// `to_h` hand a value back.
#[test]
fn internal_blocks_that_answer_a_value() {
    all_sources(&[
        "each_with_index { true }",
        "each_with_index { nil }",
        "each_with_index { |x, i| i == 1 }",
        "each_with_object([]) { true }",
        "each_with_object([]) { nil }",
        "each_slice(1) { true }",
        "each_slice(1) { nil }",
        "each_slice(2) { true }",
        "each_slice(2) { nil }",
        "each_cons(1) { true }",
        "each_cons(2) { true }",
        "each_cons(2) { nil }",
        "to_h { |*x| [x, nil] }",
        "to_h { |*x| [nil, false] }",
        "each_with_index.map { |x, i| i == 1 }",
        "each_slice(2).map { true }",
        "each_slice(2).map { nil }",
    ]);
}

/// The table of #2837.
#[test]
fn the_cases_of_the_issue() {
    run_test_with_prelude(
        r#"
        a = [1, 2, 3]
        b = a.dup
        c = a.dup
        [
          a.find.map { |x| x },
          a.find.select { true },
          a.find.count { true },
          a.find.each_slice(2).to_a,
          a.find.group_by { |x| x },
          a.find.each_with_index.map { |x, i| i == 1 },
          a.find_index.map { 5 },
          a.index.map { false },
          a.take_while.map { false },
          a.drop_while.map { false },
          a.bsearch.map { nil },
          b.delete_if.map { true }, b,
          c.map!.select { true }, c,
          {a: 1, b: 2}.find.map { |k, v| v },
        ]
        "#,
        PRELUDE,
    );
}

/// `Lazy.new`'s block: what it answers stays with the Lazy.
#[test]
fn lazy_new_answers_nil_to_its_source() {
    run_test_with_prelude(
        r#"
        each_source do |e|
          [
            Enumerator::Lazy.new(e) { |y, *x| y << x }.to_a,
            Enumerator::Lazy.new(e) { |y, *x| y.yield(*x) }.map { true }.to_a,
            Enumerator::Lazy.new(e) { |y, *x| true }.to_a,
          ]
        end
        "#,
        PRELUDE,
    );
}
