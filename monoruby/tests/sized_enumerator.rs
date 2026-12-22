//! The Enumerator a block-less iterator call makes (#2649).
//!
//! `a.each`, `a.map`, `3.times`, `a.each_slice(2)` … build their
//! Enumerator through `Kernel#__sized_enum` / `#__sized_enum_by_args`
//! (CRuby's `RETURN_SIZED_ENUMERATOR`): the size is the name of a method
//! of the receiver, called when `Enumerator#size` asks — with the
//! Enumerator's arguments where the size depends on them — instead of a
//! block, and the Proc that drives external iteration is made by the
//! first `#next`. These pin what that must not change:
//!
//! - the size is computed when it is asked for, not when the Enumerator
//!   is made, and reads the receiver's own `size` where CRuby's does;
//! - `inspect` names the method the call was dispatched under (an alias,
//!   `send`, `super`, a `Method` object);
//! - a Lazy receiver answers a Lazy, and an arithmetic sequence (which
//!   has a private helper of its own) an Enumerator;
//! - a user's `to_enum` is not consulted by the core iterators;
//! - `next` / `peek` / `rewind` / `dup` work on every kind.

use monoruby::tests::*;

const PRELUDE: &str = r##"
  t = ->(&b) { begin; b.call; rescue Exception => e; "#{e.class}: #{e.message}"; end }
  class SzEach; include Enumerable; def each; yield 1; yield 2; yield 3; end; end
  class SzSeven < SzEach; def size = 7; end
  class SzNil < SzEach; def size = nil; end
  class SzBoom < SzEach; def size = raise("boom"); end
  sz_struct = Struct.new(:x, :y)
  a = [1, 2, 3, 4]
  h = {a: 1, b: 2}
  s = sz_struct.new(1, 2)
  d = ->(e) { [e.class, t.() { e.size }, e.inspect.sub(/0x\h+/, "XX")] }
"##;

fn check(code: &str) {
    run_test_with_prelude(code, PRELUDE);
}

#[test]
fn array_iterators() {
    check(
        r##"
        %i[each each_index reverse_each map collect map! collect! select filter select! filter!
           reject reject! delete_if keep_if each_with_index find_index index rindex sort_by! uniq
           take_while drop_while bsearch bsearch_index min_by max_by group_by partition each_entry
           flat_map collect_concat filter_map find detect find_all sort_by minmax_by].map do |m|
          d.(a.dup.__send__(m))
        end
        "##,
    );
}

#[test]
fn array_sizes_that_depend_on_the_arguments() {
    check(
        r##"
        [[a.cycle.size, a.cycle(2).size, a.cycle(-1).size, [].cycle.size, a.cycle(nil).size,
          a.cycle(2).inspect, a.cycle.inspect, a.cycle(2).to_a, t.() { a.cycle("x").size }],
         [a.combination(2).size, a.combination(0).size, a.combination(5).size,
          a.combination(-1).size, a.combination(2).inspect, a.combination(2).first(2)],
         [a.permutation.size, a.permutation(2).size, a.permutation(5).size, a.permutation(-1).size,
          a.permutation.inspect, a.permutation(2).inspect, t.() { a.permutation(nil).size }],
         [a.repeated_permutation(2).size, a.repeated_permutation(0).size,
          a.repeated_permutation(-1).size, a.repeated_permutation(2).inspect],
         [a.repeated_combination(2).size, a.repeated_combination(0).size,
          a.repeated_combination(-1).size, [].repeated_combination(2).size,
          a.repeated_combination(2).inspect],
         [a.each_slice(3).size, a.each_slice(2).inspect, a.each_slice(2).to_a, a.each_cons(3).size,
          a.each_cons(5).size, a.each_cons(2).inspect, t.() { a.each_slice(0) },
          t.() { a.each_cons(0) }],
         [a.each_with_index.size, a.each_with_index.inspect, a.each_entry.inspect,
          a.each_with_object([]).size, a.each_with_object([]).inspect],
         [a.min_by(2).size, a.min_by(2).inspect, a.max_by(2).inspect, a.min_by.inspect]]
        "##,
    );
}

#[test]
fn the_size_is_computed_when_asked() {
    check(
        r##"
        b = [1, 2]
        es = [b.each, b.map, b.each_slice(2), b.cycle(2), b.each_with_index, b.combination(2),
              b.permutation, b.each_cons(2)]
        b << 3 << 4 << 5
        es.map(&:size)
        "##,
    );
}

#[test]
fn hash_and_struct_iterators() {
    check(
        r##"
        [%i[each each_pair each_key each_value select filter reject map select! reject! delete_if
            keep_if transform_values transform_keys transform_values! transform_keys! filter_map
            each_with_index min_by group_by find_all each_entry].map { |m| d.(h.dup.__send__(m)) },
         %i[each each_pair select filter map each_with_index].map { |m| d.(s.__send__(m)) },
         h.each.next, s.each.next, s.each_pair.to_a]
        "##,
    );
}

#[test]
fn integer_iterators() {
    check(
        r##"
        [[3.times.size, 0.times.size, -2.times.size, 3.times.inspect, 3.times.to_a,
          (2**70).times.size],
         [1.upto(4).size, 4.upto(1).size, 1.upto(4).inspect, 1.upto(4).to_a, 4.downto(1).size,
          1.downto(4).size, 4.downto(1).inspect, 4.downto(1).to_a],
         t.() { 1.upto("a").size }, t.() { 1.upto(nil).inspect },
         [1.step(10, 3).size, 1.step(10, 3).class, 1.0.step(2.0, 0.5).size, 1.step(10, 3).inspect,
          10.step(1, -3).to_a, 1.step.size, 1.step(by: 2, to: 9).size],
         [loop.size, loop.inspect, 1.then.size, 1.then.inspect, 1.yield_self.inspect]]
        "##,
    );
}

/// `Enumerator::ArithmeticSequence` has a private no-argument helper of
/// its own; the Enumerable iterators on one must not reach it.
#[test]
fn iterators_of_an_arithmetic_sequence() {
    check(
        r##"
        e = 1.step(10, 3)
        r = (1..10) % 3
        f = 1.0.step(2.0, 0.5)
        [[e.each_slice(2).to_a, e.each_slice(2).size, e.map.size, e.map.inspect,
          e.each_with_index.size, e.each_with_index.to_a, e.each.size, e.each.class, e.select.size,
          e.each_cons(2).size, e.with_index.size, e.each_entry.size, e.cycle(2).size],
         [r.class, r.size, r.each_slice(2).size, r.each_with_index.inspect],
         [f.each_slice(2).size, f.map.size]]
        "##,
    );
}

#[test]
fn range_iterators() {
    check(
        r##"
        [[(1..3).each.size, (1...3).each.size, (1..).each.size, ('a'..'c').each.size,
          (1..3).each.inspect, (1..3).map.size, (1..3).map.inspect, (1..3).flat_map.size,
          (1..3).collect.inspect, (1..3).collect_concat.inspect, ('a'..'c').map.size],
         [(1..3).reverse_each.size, (1...3).reverse_each.size, (..3).reverse_each.size,
          (1..3.5).reverse_each.size, (1...3.0).reverse_each.size, (5..1).reverse_each.size,
          ('a'..'c').reverse_each.size, (1..3).reverse_each.inspect, (1..3).reverse_each.to_a,
          ('a'..'c').reverse_each.to_a],
         t.() { (..3.5).reverse_each.size }, t.() { (1.5..3).reverse_each.size },
         [(1..10).step(3).class, (1..10).step(3).size, ('a'..'e').step(2).size,
          ('a'..'e').step(2).to_a, ('a'..'e').step(2).inspect, ((1..10) % 3).to_a,
          (1.0..2.0).step(0.5).size],
         [(1..10).each_slice(3).size, (1..10).each_cons(3).size, (1..10).each_with_index.size,
          (1..3).cycle(2).size, (1..3).cycle.size, (1..).each_slice(2).size, (1..3).each_entry.size,
          (1..3).select.size, (1..3).min_by.size]]
        "##,
    );
}

#[test]
fn string_iterators() {
    check(
        r##"
        ["abc".each_char.size, "abc".each_byte.size, "abc".each_char.inspect, "a\nb".each_line.size,
         "abc".each_grapheme_cluster.size, "abc".each_codepoint.size, "abc".bytes.each.size,
         "abc".each_byte.next, "abc".each_char.to_a]
        "##,
    );
}

/// `Enumerable`'s sizes ask the receiver's own `size`: absent, present,
/// `nil`, raising.
#[test]
fn enumerable_iterators_of_a_user_class() {
    check(
        r##"
        [SzEach, SzSeven, SzNil].map do |k|
          o = k.new
          args = {each_slice: [2], each_cons: [2], cycle: [2], each_with_object: [[]]}
          %i[map select reject each_with_index each_entry group_by partition min_by flat_map
             filter_map find_index each_slice each_cons cycle reverse_each sort_by find
             take_while drop_while each_with_object uniq].map do |m|
            d.(o.__send__(m, *(args[m] || [])))
          end + [o.cycle.size, o.each_slice(5).size, o.each_cons(5).size, o.cycle(0).size,
                 o.cycle(-1).size, o.each_slice(2).to_a, o.each_with_index.next]
        end + [t.() { SzBoom.new.map.size }, t.() { SzBoom.new.each_slice(2).size }]
        "##,
    );
}

#[test]
fn enumerator_iterators() {
    check(
        r##"
        e = a.each
        n = Enumerator.new(5) { |y| y << 1 << 2 }
        u = Enumerator.new { |y| y << 1 << 2 }
        l = Enumerator.new(-> { 42 }) { |y| y << 1 << 2 }
        pr = Enumerator.produce(1) { _1 + 1 }
        [[e.with_index.size, e.with_index(1).size, e.with_index(1).inspect,
          e.each_with_index.inspect, e.with_object([]).size, e.with_object([]).inspect,
          e.each_with_object([]).inspect, e.with_index.to_a, e.each_slice(2).size, e.map.size],
         [n.size, n.map.size, n.each_slice(2).size, n.with_index.size, n.each.size, n.next],
         [u.size, u.map.size, u.each_slice(2).size, u.with_index.size, u.rewind.next, u.cycle.size],
         [l.size, l.map.size, l.each_slice(2).size, l.with_index.size],
         [pr.size, pr.each_slice(2).size, pr.map.size, pr.each_with_index.first(2), pr.take(2)],
         [a.to_enum.size, a.to_enum(:each_slice, 2).size, a.to_enum(:each_slice, 2).to_a,
          a.to_enum(:map) { 42 }.size, a.enum_for(:each) { |*x| x }.size, a.to_enum(:foo).inspect,
          a.to_enum(:each_slice, 2).inspect]]
        "##,
    );
}

/// `e.each(*args)` without a block is a new Enumerator with the
/// arguments appended and no size, whatever size `e` had.
#[test]
fn each_with_arguments_forgets_the_size() {
    check(
        r##"
        e = a.to_enum(:each_slice)
        f = e.each(2)
        g = a.each_slice(2)
        k = 4.times
        [f.to_a, f.size, f.inspect, e.equal?(f), g.each.equal?(g), g.each(1).size,
         g.each(1).inspect, k.each.equal?(k), k.each(1).size, a.each_with_index.each(:x).size]
        "##,
    );
}

#[test]
fn external_iteration() {
    check(
        r##"
        e = a.each_slice(2)
        k = 3.times
        x = []
        loop { x << k.next }
        c = a.each_slice(2)
        c.next
        [[e.next, e.peek, e.next, t.() { e.next }, e.rewind.next, e.size],
         [x, k.size, 1.upto(3).next, a.each_with_index.next, a.map.next, h.each.next, s.each.next,
          (1..3).each.next, a.cycle.next, a.combination(2).next, 1.step(10, 3).each_slice(2).next],
         [a.each_slice(2).dup.size, a.each_slice(2).clone.size, a.each_slice(2).dup.to_a,
          a.each_slice(2).dup.inspect, a.each_slice(2).clone.next, t.() { c.dup }.class],
         [a.each.freeze.size, a.each.freeze.to_a]]
        "##,
    );
}

/// A builtin written in Rust and reached through `send` is handed no
/// pc; its Enumerator is initialized all the same.
#[test]
fn an_enumerator_made_by_a_native_through_send() {
    check(
        r##"
        e = "hello world".send(:each_line, " ")
        f = "ab".__send__(:each_char)
        g = "ab".public_send(:each_byte)
        [e.class, e.inspect, e.size, e.to_a, e.next, e.peek, f.next, f.size, g.next, g.to_a,
         "ab".method(:each_char).call.next,
         "a b".send(:each_line, " ").dup.to_a]
        "##,
    );
}

#[test]
fn an_uninitialized_enumerator() {
    check(
        r##"
        e = Enumerator.allocate
        [t.() { e.size }, t.() { e.next }, t.() { e.each {} }, t.() { e.peek }, t.() { e.rewind }]
        "##,
    );
}

/// A Lazy receiver answers a Lazy from the Enumerable / Enumerator
/// iterators, as CRuby's `lazy_to_enum_i` does.
#[test]
fn iterators_of_a_lazy() {
    check(
        r##"
        l = a.lazy
        m = a.lazy.map { _1 * 2 }
        i = (1..).lazy
        [[l.each_slice(2).class, l.each_slice(2).size, l.each_slice(2).first(1),
          l.each_with_index.class, l.each_with_index.size, l.each_with_index.to_a,
          l.each_cons(2).to_a, l.cycle(2).first(5), l.cycle(2).size, l.each_entry.class,
          l.with_index.class, l.each_slice(2).inspect, l.each_with_index.inspect, l.min_by.class,
          l.group_by.class, l.group_by.size, l.find_index.class, l.each_with_object([]).class,
          l.each_with_object([]).inspect, l.reverse_each.class],
         [m.each_slice(3).to_a, m.each_slice(3).size, m.each_with_index.first(2),
          m.select { _1 > 2 }.each_slice(1).size, m.sort_by.class, m.partition.class,
          m.each_entry.to_a],
         [i.each_slice(2).first(2), i.each_slice(2).size, i.each_with_index.first(2),
          i.each_cons(2).first(1), i.cycle.size]]
        "##,
    );
}

#[test]
fn iterators_of_a_chain_and_a_product() {
    check(
        r##"
        c = a.each + [5]
        pr = Enumerator::Product.new([1, 2], [3, 4])
        [[c.each.class, c.size, c.each.to_a, c.each_slice(2).to_a, c.with_index.to_a,
          c.each_with_index.to_a, c.each.inspect, c.each_slice(2).inspect, c.each.next],
         [pr.each.size, pr.each.class, pr.size, pr.each_slice(2).size, pr.map.size,
          pr.each.inspect, pr.each.to_a, pr.each_slice(3).to_a]]
        "##,
    );
}

/// `inspect` names the method the call was dispatched under. The plain
/// call (the site's name is the definition's) takes a short cut; an
/// alias, `send`, a `Method` object and `super` do not.
#[test]
fn the_method_name_an_enumerator_records() {
    check(
        r##"
        class Array; alias sz_map map; alias sz_each each; alias sz_slice each_slice; end
        class SzSub < Array
          def map; super; end
          def collect = super
          def each = super
          def each_slice(n) = super
        end
        x = SzSub.new([1, 2])
        [[a.map.inspect, a.collect.inspect, a.select.inspect, a.filter.inspect, h.map.inspect,
          h.select.inspect, h.filter.inspect],
         [a.sz_map.inspect, a.sz_each.inspect, a.sz_slice(2).inspect, a.send(:map).inspect,
          a.__send__(:each).inspect, a.public_send(:collect).inspect,
          a.method(:collect).call.inspect, a.method(:map).unbind.bind(a).call.inspect,
          a.method(:select).to_proc.call.inspect, a.send(:send, :filter).inspect],
         [x.map.inspect, x.collect.inspect, x.each.inspect, x.each_slice(1).inspect, x.each.size,
          x.each_slice(1).size]]
        "##,
    );
}

/// A definition's name given to another method of the same class
/// (`alias filter reject`): the short cut on the site's name must not
/// answer `filter` for what is now `reject`.
#[test]
fn the_method_name_after_an_alias_over_a_definition() {
    check(
        r##"
        class Hash; alias filter reject; alias sz_select select; end
        [h.filter.inspect, h.reject.inspect, h.select.inspect, h.sz_select.inspect,
         h.filter { |k, v| v > 1 }, h.select.size]
        "##,
    );
}

/// The core iterators make their Enumerator themselves
/// (`rb_enumeratorize_with_size` in CRuby): a `to_enum` / `enum_for` the
/// user defined is not called.
#[test]
fn a_user_to_enum_is_not_consulted() {
    check(
        r##"
        class Array; def to_enum(*) = :mine; def enum_for(*) = :mine2; end
        class SzEach; def to_enum(*) = :mine; end
        o = SzEach.new
        [a.each.class, a.map.class, a.each_slice(2).class, a.each_with_index.class, a.cycle.class,
         a.to_enum, a.enum_for, o.map.class, o.each_slice(2).class, o.each_entry.class,
         a.each_slice(2).to_a, o.each_slice(2).to_a]
        "##,
    );
}

#[test]
fn the_helpers_are_private() {
    check(
        r##"
        [a.respond_to?(:__sized_enum), t.() { a.__sized_enum(:each, :size) }.class,
         a.public_methods.grep(/sized_enum|_size\z/).sort,
         1.public_methods.grep(/sized_enum|_size\z/).sort,
         (1..2).public_methods.grep(/sized_enum|_size\z/).sort]
        "##,
    );
}

/// Where CRuby's size function asks the receiver's `size` (Enumerable's
/// iterators) a redefined `size` shows; where it reads the length
/// directly (Array's own iterators) it does not.
#[test]
fn a_redefined_size() {
    check(
        r##"
        class Array; def size = 99; end
        [a.each.size, a.map.size, a.each_slice(2).size, a.each_with_index.size, a.cycle(2).size,
         a.combination(2).size, a.select.size]
        "##,
    );
}

/// An Enumerator is one cell: nothing it needs is reachable only through
/// a Proc that is no longer made.
#[test]
fn enumerators_survive_a_collection() {
    check(
        r##"
        es = 100.times.map { |i| [i].each_slice(1) }
        fs = 100.times.map { |i| [i, i].each }
        GC.start
        junk = 2000.times.map { "x" * 10 }
        [es.sum { _1.size }, es.last.to_a, es.first.next, fs.sum { _1.next }, fs.last.size,
         fs.first.inspect, junk.size]
        "##,
    );
}

#[test]
fn a_subclass_of_enumerator() {
    check(
        r##"
        class SzEnum < Enumerator; end
        e = SzEnum.new { |y| y << 1 }
        [e.each.class, e.with_index.class, e.each_slice(1).class, e.size, e.map.class,
         e.each(1).class, e.next]
        "##,
    );
}
