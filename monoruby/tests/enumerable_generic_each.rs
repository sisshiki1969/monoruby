//! `Enumerable` on a class with its own `each`, and on a Set (#2612).
//!
//! `map`, `sum`, `include?` / `find_index` and `inject(:+)` are written so
//! that a call site compiles into one loop with the receiver's `each` and
//! the user's block (no Proc, no lambda, no `public_send` per element), and
//! `Set#each` is Ruby for the same reason. These tests pin what the rewrite
//! must keep: the values a block is called with at every yield shape, the
//! arity a redefined `each` sees in `map`, the summation's precision, the
//! `rb_equal` protocol, how `+` is dispatched, and a Set walk under
//! mutation.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    class C
      include Enumerable
      def initialize(*a) = @a = a
      def each
        i = 0
        while i < @a.size
          yield @a[i]
          i += 1
        end
        self
      end
    end
    # Yields nothing, one value, several values, an Array.
    class Shapes
      include Enumerable
      def each
        yield
        yield 1
        yield 2, 3
        yield [4, 5]
        yield 6, [7], 8
        self
      end
    end
"#;

#[test]
fn map_and_collect_append_internally() {
    run_test_once(
        r#"
        class Walk < Range
          def each
            yield 1, 2
          end
        end
        class Array
          def <<(*) = raise("unexpected append")
        end
        [("a".."c").map { |x| x }, Walk.new(1, 3).collect { |a, b| a + b }]
        "#,
    );
}

#[test]
fn map_calls_the_block_with_what_each_yields() {
    run_test_with_prelude(
        r#"
        s = Shapes.new
        c = C.new(1, [2, 3], nil)
        [
          s.map { |x| x }, s.map { |x, y| [x, y] }, s.map { |*x| x }, s.map { |x, (y, z)| [x, y, z] },
          s.collect { |x, *y| [x, y] }, (s.map(&:itself) rescue [$!.class, $!.message]), s.map(&->(*a) { a.size }), c.map(&:itself),
          c.map { |x| x }, c.map { |x, y| [x, y] }, c.map(&:class), c.map { 0 },
          c.map.class, c.collect.inspect[-9..], c.map.size, s.map.with_index { |x, i| [x, i] }.last,
          c.map { |x| c.map { |y| [x, y].flatten.size } },
        ]
        "#,
        PRELUDE,
    );
}

/// `flat_map` and `filter_map` call the block as `map` does
/// (`rb_yield_values2`): with the values themselves, not one packed
/// element (#2694, part of #2717).
#[test]
fn flat_map_and_filter_map_call_the_block_with_what_each_yields() {
    run_test_with_prelude(
        r#"
        s = Shapes.new
        c = C.new(1, [2, 3], nil)
        h = { a: 1, b: nil, c: 3 }
        [
          s.flat_map { |x| [x] }, s.flat_map { |x, y| [x, y] }, s.flat_map { |*x| [x] }, s.flat_map { |x| x },
          s.collect_concat { |x, *y| [x, y] }, (s.flat_map(&:itself) rescue [$!.class, $!.message]),
          s.flat_map(&->(*a) { [a.size] }), c.flat_map { |x| x }, c.flat_map { |x, y| [x, y] }, c.flat_map { 0 },
          s.filter_map { |x| x }, s.filter_map { |x, y| y }, s.filter_map { |*x| x }, s.filter_map { |x, (y, z)| y },
          (s.filter_map(&:itself) rescue [$!.class, $!.message]), s.filter_map(&->(*a) { a.size if a.size > 1 }),
          c.filter_map { |x| x }, c.filter_map { |x, y| y }, c.filter_map(&:nil?),
          h.flat_map { |k, v| [k, v] }, h.flat_map { |kv| kv }, h.filter_map { |k, v| k if v }, h.filter_map { |kv| kv },
          s.flat_map.class, s.filter_map.size, s.flat_map.with_index { |x, i| [x, i] }.last(3),
          s.filter_map.with_index { |x, i| x if i > 2 },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn map_block_control_flow() {
    run_test_with_prelude(
        r#"
        def first_big(c) = c.map { |x| return x if x > 2; x }
        c = C.new(1, 2, 3, 4)
        seen = []
        err = begin
          c.map { |x| raise ArgumentError, "at #{x}" if x == 3; seen << x }
        rescue => e
          [e.class, e.message]
        end
        [
          c.map { |x| break x * 10 if x == 2; x }, c.map { |x| next -x if x.odd?; x },
          first_big(c), err, seen,
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn map_reports_the_given_blocks_arity_in_every_handler_form() {
    // The block `map` hands to `each` is a literal one of its own; a Proc
    // made of it answers for the block `map` was given, whatever form
    // that one has in the frame: a literal block, a Proc, a lambda,
    // `&method`, `&:sym`.
    run_tests(&[
        r##"
        class A
          include Enumerable
          def each(&b)
            ($seen ||= []) << [b.arity, b.lambda?]
            yield 1, 2
            self
          end
        end
        def two(a, b) = [a, b]
        a = A.new
        pr = proc { |x, y, z| x }
        la = ->(x, y) { y }
        30.times do
          $seen = []
          a.map { |x| x }
          a.map { |x, y| x }
          a.map { |*x| x }
          a.map { }
          a.map { |x, y = 1, *z| x }
          a.collect { |x, (y, z)| x }
          a.map(&pr)
          a.map(&la)
          a.map(&method(:two))
          a.map(&:to_s) rescue $seen << $!.class
          a.select { |x, y| x }
          a.each_with_index.map { |x, i| i }
        end
        $seen
        "##,
        // The Proc outlives the call: it still answers once `map` has
        // returned, and a `map` nested in the block answers for its own.
        r##"
        class K
          include Enumerable
          def each(&b)
            $kept << b
            yield 1
            self
          end
        end
        $kept = []
        k = K.new
        k.map { |a, b, c| k.map { |d| d } }
        k.map(&:succ)
        $kept.map(&:arity)
        "##,
    ]);
}

/// `Module#__given_block_arity` on a class of the program's own, and the
/// names it refuses: it takes a method written in Ruby that the module
/// itself defines.
#[test]
fn given_block_arity_declaration() {
    let res = run_test_no_result_check(
        r##"
        class Each
          def each(&b)
            $arity << b.arity
            yield 1
          end
        end
        c = Class.new do
          def relay(e) = e.each { |*vs| yield(*vs) }
          def plain(e) = e.each { |*vs| yield(*vs) }
        end
        $arity = []
        r = [c.send(:__given_block_arity, :relay)]
        o = c.new
        e = Each.new
        o.relay(e) { |a, b| a }
        o.relay(e, &:succ)
        o.relay(e, &->(a, b = 1) { a })
        o.plain(e) { |a, b| a }
        [:nope, :to_s, :new].each do |name|
          r << (c.send(:__given_block_arity, name) rescue $!.class)
        end
        expected = [:relay, NameError, NameError, NameError]
        # The counts of the given block by the rule for a proc: one
        # required and no rest for `->(a, b = 1) { }` (#3277).
        ok = r == expected && $arity == [2, -2, 1, -1]
        $stderr.puts [r, $arity].inspect unless ok
        ok ? 0 : 1
        "##,
    );
    assert_eq!(res.try_fixnum(), Some(0));
}

#[test]
fn sum_is_compensated_and_follows_the_operands() {
    run_test_with_prelude(
        r#"
        f = C.new(*([0.1] * 10))
        big = C.new(1e100, 1.0, -1e100)
        mix = C.new(1, 2.5, 3r, 4)
        [
          f.sum, f.sum(1), f.sum(0.0), f.sum { |x| x * 3 }, big.sum, big.sum { |x| x },
          mix.sum, mix.sum(0.5), mix.sum { |x| x * 2 }, C.new(3, 0.1, 0.2, 0.3).sum,
          C.new(0.1, 0.2, 0.3, 3).sum, C.new(1, 2, 3).sum, C.new.sum, C.new.sum(0.0), C.new.sum("x"),
          C.new("a", "b").sum(""), C.new([1], [2]).sum([]), C.new(1, 2).sum("") { |x| x.to_s },
          (C.new(1, 2).sum { |x| x.to_s } rescue [$!.class, $!.message]),
          (C.new("a").sum rescue $!.class), (C.new(0.1, "a").sum rescue [$!.class, $!.message]),
          Shapes.new.sum { |x| x.is_a?(Array) ? x.size : x.to_i },
          C.new(2**62, 2**62, 1.5).sum, C.new(1.5, 2**64).sum, C.new(2**64, 0.5, -(2**64)).sum,
          C.new(1e100, 1, -1e100).sum, C.new(1e100, 1r, -1e100).sum, C.new(1, 1e100, 1.0, -1e100).sum,
          C.new(1r, 0.5).sum, C.new(1.0, 2, 3r).sum(0.0), C.new(2, 3r).sum(1.5), C.new(0.1, 0.2).sum(1r),
          C.new(1, 2).sum(0.0).class, C.new(-0.0).sum(-0.0), C.new.sum(-0.0), C.new(-0.0).sum,
          C.new(1e308, 1e308, -1e308).sum.nan?,
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn sum_with_non_finite_and_non_real_terms() {
    // A non-finite term is kept rather than run through the compensation
    // (opposite infinities make NaN, and a NaN total stays); a term that
    // is not a real number takes the plain total through `+`, and the sum
    // goes on, compensated again, from what that answers.
    run_test_with_prelude(
        r#"
        class Co
          def coerce(o) = [o, 1.0]
        end
        class Half
          def +(o) = 0.5
          def coerce(o) = [Half.new, self]
        end
        inf = Float::INFINITY
        nan = Float::NAN
        [
          C.new(1, inf, 1.0).sum, C.new(inf, 1.0, 2.0).sum, C.new(1.0, inf, inf).sum, C.new(3.0, -inf).sum { |x| x },
          C.new(inf, -inf).sum.nan?, C.new(1.0, inf, -inf, 1.0).sum.nan?, C.new(nan, 1.0).sum.nan?,
          C.new(1.0, nan, inf).sum.nan?, C.new(inf, 1, 2r).sum, C.new(1, 2).sum(inf), C.new(inf).sum(-inf).nan?,
          C.new(0.1, 1+2i, 0.2).sum, C.new(1, 1+2i, 0.2, 3).sum, C.new(0.1, 0.2).sum(1+0i),
          C.new(inf, 1+0i).sum.real, C.new(1e100, 1.0, -1e100, 1+0i).sum,
          C.new(0.1, Co.new, 0.2).sum, C.new(1, Co.new, 0.2).sum, C.new(1e100, 1.0, -1e100, Co.new).sum,
          C.new(1e100, Co.new, 1.0, -1e100).sum, C.new(0.1, Co.new, 1e100, 1.0, -1e100).sum,
          C.new(Co.new, 1e100, 1.0, -1e100).sum(0.5), C.new(Half.new, 1e100, 1.0, -1e100).sum,
          C.new(Half.new, 1e100, 1, -1e100).sum, C.new(1e100, 1.0, -1e100).sum(Half.new), C.new(1, 2).sum(Half.new),
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn include_and_find_index_follow_rb_equal() {
    // An element that *is* the argument is found without its `==`; any
    // other is asked `element == argument`, the element as the receiver.
    run_test_with_prelude(
        r#"
        class Never
          def ==(o) = false
        end
        class Log
          attr_reader :calls
          def initialize = @calls = []
          def ==(o)
            @calls << o
            o == :hit
          end
        end
        n = Never.new
        l = Log.new
        nan = Float::NAN
        c = C.new(1, n, l, nan, "s", [2, 3], nil)
        s = Shapes.new
        [
          c.include?(n), c.include?(Never.new), c.include?(:hit), c.include?(:miss),
          l.calls.map { |o| o.is_a?(Never) ? :never : o.is_a?(Float) ? :nan : o },
          c.include?(nan), c.include?(0.0 / 0.0), c.include?(1.0), c.include?("s"), c.member?([2, 3]),
          c.include?(nil), c.include?(false),
          c.find_index(n), c.find_index(:hit), c.find_index(nan), c.find_index(1.0), c.find_index(:none),
          s.include?(nil), s.include?([2, 3]), s.include?(2), s.find_index([4, 5]), s.find_index([6, [7], 8]),
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn inject_with_a_plus_symbol_dispatches_plus() {
    run_test_with_prelude(
        r#"
        class V
          attr_reader :v
          def initialize(v) = @v = v
          def +(o) = V.new(@v + o.v)
        end
        class Hidden
          def initialize(v) = @v = v
          private def +(o) = 0
        end
        class Missing
          def method_missing(name, *args) = [name, args.size]
        end
        # A protected `+` is callable where the receiver of `inject` is of
        # the owner's kind, as in a call written inside the method.
        class Tree
          include Enumerable
          attr_reader :v
          def initialize(v, kids = []) = (@v = v; @kids = kids)
          def each(&b) = @kids.each(&b)
          protected def +(o) = Tree.new(@v + o.v)
        end
        [
          C.new(1, 2, 3).inject(:+), C.new(1, 2.5, 3r).reduce(:+), C.new("a", "b", "c").inject(:+),
          C.new([1], [2]).inject(:+), C.new(1, 2).inject(10, :+), C.new("b").inject("a", "+"),
          C.new.inject(:+), C.new.inject(5, :+), C.new(7).inject(:+), C.new(2**62, 2**62).inject(:+),
          C.new(V.new(1), V.new(2), V.new(3)).inject(:+).v,
          (C.new(Hidden.new(1), Hidden.new(2)).inject(:+) rescue [$!.class, $!.message.sub(/0x\h+/, "")]),
          C.new(Missing.new, 2).inject(:+),
          Tree.new(0, [Tree.new(1), Tree.new(2)]).inject(:+).v, Tree.new(0, [Tree.new(1)]).inject(Tree.new(5), :+).v,
          (C.new(Tree.new(1), Tree.new(2)).inject(:+) rescue [$!.class, $!.message.sub(/0x\h+/, "")]),
          (C.new(1, nil).inject(:+) rescue [$!.class, $!.message]),
          (C.new(nil, 1).inject(:+) rescue [$!.class, $!.message]),
          C.new([1], [2]).inject([], :+), (Shapes.new.inject([], :+) rescue [$!.class, $!.message]), C.new(1, 2, 3).inject(:-), C.new(1, 2, 3).inject(2, :*),
          C.new(1, 2, 3).inject { |a, b| a + b },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn set_each_walks_in_order_and_answers_self() {
    run_test(
        r#"
        class Sub < Set; end
        s = Set[3, 1, 2]
        f = Set[:a, :b].freeze
        seen = []
        e = s.each
        nested = []
        Set[1, 2].each { |a| Set[3, 4].each { |b| nested << [a, b] } }
        same = []
        s.each { |a| s.each { |b| same << a * b } }
        [
          s.each { |x| seen << x }.equal?(s), seen, e.class, e.size, e.next, e.next, e.next,
          (e.next rescue $!.class), s.each.to_a, s.each.with_index.to_a, Set.new.each { raise }.size,
          f.each.to_a, f.each { }.frozen?, Sub[1, 2].each.to_a, Sub[1].each { }.class,
          s.each { |x| break x * 10 if x == 1 }, nested, same,
          Set.instance_method(:each).arity, Set[[1, 2], [3, 4]].each { |a, b| seen << [a, b] }.size, seen.last(2),
          s.each_entry.to_a, s.each_slice(2).to_a, s.each_with_index.to_a,
        ]
        "#,
    );
}

#[test]
fn set_each_under_mutation() {
    // Deleting is allowed and seen by the walk (a member not yet reached is
    // skipped), emptying the set ends it, re-adding a present member is
    // nothing, adding a new one raises.
    run_test(
        r#"
        out = []
        t = Set.new(1..6)
        t.each { |x| out << x; t.delete(x + 1) }
        a = [out.dup, t.to_a]

        out = []
        t = Set.new(1..20)
        t.each { |x| out << x; t.clear if x == 12 }
        b = [out.dup, t.size]

        out = []
        t = Set.new(1..5)
        t.each { |x| out << x; t.add(x); t.subtract([4]); t.delete_if { |y| y == 3 } }
        c = [out.dup, t.to_a]

        t = Set[1, 2]
        d = []
        t.each { |x| (t << 99) rescue d << $!.class }
        t.each { |x| t.add?(98) rescue d << $!.class }
        t.each { |x| t.merge([97]) rescue d << $!.class }
        d << t.to_a
        # The guard is released however the walk ends.
        t.each { break }
        (t.each { raise "x" }) rescue nil
        catch(:out) { t.each { throw :out } }
        t << 3
        [a, b, c, d, t.to_a]
        "#,
    );
}

#[test]
fn enumerable_methods_on_a_set() {
    run_test(
        r#"
        s = Set.new(1..40)
        w = Set["bb", "a", "ccc"]
        [
          s.any? { |x| x > 39 }, s.all? { |x| x > 0 }, s.none?(&:zero?), s.count(&:even?),
          s.map { |x| x * 2 }.last, s.select(&:odd?).size, s.reject(&:odd?).class, s.find { |x| x > 20 },
          s.inject { |a, b| a + b }, s.inject(:+), s.sum, s.sum(0.0), s.sum { |x| x * 0.5 },
          s.min, s.max, s.minmax, s.sort.first(3), s.first, s.first(2), s.each_slice(15).map(&:size),
          s.each_with_index.to_a.last, s.each_with_object([]) { |x, a| a << x if x > 38 },
          s.include?(40), s.include?(41), s.find_index(3), s.zip(s).last, s.partition(&:even?).map(&:size),
          s.group_by { |x| x % 3 }.keys, s.take_while { |x| x < 4 }, s.to_a.size, s.entries.size,
          w.sort_by(&:size), w.min_by(&:size), w.map(&:upcase), w.inject(:+), w.sum(""), w.each_cons(2).to_a,
          w.flat_map(&:chars), w.to_h { |x| [x, x.size] }, w.tally, w.lazy.map(&:size).to_a,
        ]
        "#,
    );
}
