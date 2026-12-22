//! The block forms of `Array#max` / `#min`, `#sort_by` / `#sort_by!` and
//! `#sort!` (#2613, #2705).
//!
//! `ary.max { |a, b| .. }` runs `Array#__max_block`, a loop in
//! `builtins/array.rb` the JIT compiles the block into, in place of the
//! native method the name resolves to; `sort_by` gathers the block's
//! values in such a loop and orders natively; `sort!` sorts a copy, so
//! that whatever the block does to the receiver cannot reach the buffer
//! being sorted.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    def t
      yield
    rescue Exception => e
      [e.class, e.message]
    end
    class K
      attr_reader :v
      def initialize(v) = @v = v
      def <=>(o) = v <=> o.v
      def inspect = "K#{@v}"
    end
    class OwnEach < Array
      def each
        yield 100
        yield 7
      end
    end
    class Plain < Array; end
"#;

/// The element is the block's first argument and the running extreme its
/// second; the first of several equal extremes stays.
#[test]
fn max_min_block_extremes() {
    run_test_with_prelude(
        r#"
        log = []
        [
          [5, 3, 8, 1, 8, 2].max { |a, b| a <=> b },
          [5, 3, 8, 1, 8, 1].min { |a, b| a <=> b },
          [5, 3, 8, 1].max { |a, b| b <=> a },
          [5, 3, 8, 1].min { |a, b| b <=> a },
          [[1, :a], [3, :b], [3, :c], [0, :d], [0, :e]].max { |a, b| a[0] <=> b[0] },
          [[1, :a], [3, :b], [3, :c], [0, :d], [0, :e]].min { |a, b| a[0] <=> b[0] },
          [].max { |a, b| a <=> b },
          [].min { |a, b| a <=> b },
          [7].max { |a, b| raise },
          [7].min { |a, b| raise },
          %w[pear fig banana kiwi].max { |a, b| a.size <=> b.size },
          %w[pear fig banana kiwi].min { |a, b| a.size <=> b.size },
          [3, 1, 2].max { |a, b| log << [a, b]; a <=> b },
          [3, 1, 2].min { |a, b| log << [a, b]; a <=> b },
          log,
          [1.5, 2.5, 0.5].max { |a, b| a <=> b },
          [1, 2.5, 3r].min { |a, b| a <=> b },
          [1, 2, 3].freeze.max { |a, b| a <=> b },
          Plain.new([1, 3, 2]).max { |a, b| a <=> b },
          OwnEach.new([1, 3, 2]).max { |a, b| a <=> b },
          OwnEach.new([1, 3, 2]).min { |a, b| a <=> b },
        ]
        "#,
        PRELUDE,
    );
}

/// What the block answers is read as `rb_cmpint` reads it: an Integer by
/// its sign, nil as "not comparable", anything else by `> 0` / `< 0`.
#[test]
fn max_min_block_answers() {
    run_test_with_prelude(
        r#"
        [
          [1, 5, 3].max { |a, b| (a - b).to_f },
          [1, 5, 3].min { |a, b| (a - b).to_f },
          [1, 5, 3].max { |a, b| (a - b) * 10**30 },
          [1, 5, 3].min { |a, b| (a - b) * 10**30 },
          [1, 5, 3].max { |a, b| (a - b).to_r },
          [1, 5, 3].max { |a, b| 0 },
          [1, 5, 3].min { |a, b| 0 },
          t { [1, 2].max { |a, b| nil } },
          t { [1, 2].min { |a, b| nil } },
          t { [1, :x].max { |a, b| a <=> b } },
          t { [1, 2].max { |a, b| "x" } },
          t { [1, 2].min { |a, b| Object.new }.class },
          t { [1, 2].max { |a, b| raise "boom" } },
          [1, 9, 3].max { |a, b| break 42 if a == 9; a <=> b },
          [1, 9, 3].min { |a, b| next 1 if a == 9; a <=> b },
          [K.new(2), K.new(5), K.new(1)].max { |a, b| a <=> b }.inspect,
          [K.new(2), K.new(5), K.new(1)].min { |a, b| a <=> b }.inspect,
        ]
        "#,
        PRELUDE,
    );
}

/// The length is read every round, so a block that changes the receiver
/// is followed: elements it removes are not visited, ones it adds are.
#[test]
fn max_min_block_changes_the_receiver() {
    run_test_with_prelude(
        r#"
        a = [1, 5, 3, 9, 2, 8]
        b = [4, 2]
        c = [3, 1, 2]
        [
          a.max { |x, y| a.pop if a.size > 3; x <=> y },
          a,
          b.min { |x, y| b << 0 if b.size < 5; x <=> y },
          b,
          c.max { |x, y| c.clear; x <=> y },
          c,
        ]
        "#,
        PRELUDE,
    );
}

/// The forms without a literal block, or with an argument, are the
/// native method's.
#[test]
fn max_min_other_forms() {
    run_test_with_prelude(
        r#"
        blk = proc { |a, b| b <=> a }
        x = 3
        y = 9
        [
          [5, 3, 8].max,
          [5, 3, 8].min,
          [x, y].max,
          [x, y].min,
          [5, 3, 8].max(&blk),
          [5, 3, 8].min(&blk),
          [5, 3, 8, 1].max(2) { |a, b| a <=> b },
          [5, 3, 8, 1].min(2) { |a, b| a <=> b },
          [5, 3, 8].send(:max) { |a, b| b <=> a },
          [5, 3, 8].public_send(:min) { |a, b| b <=> a },
          [5, 3, 8].method(:max).call { |a, b| b <=> a },
          [5, 3, 8].method(:max).owner,
          [5, 3, 8].method(:max).arity,
          Array.instance_method(:max).source_location,
          Array.private_instance_methods(false).grep(/block/),
          t { [5, 3, 8].__max_block { |a, b| a <=> b } }[0],
        ]
        "#,
        PRELUDE,
    );
}

/// One site, several receivers: an Array, a Range, a Hash, a Struct.
#[test]
fn max_min_block_other_receivers() {
    run_test_with_prelude(
        r#"
        s = Struct.new(:a, :b).new(4, 9)
        out = []
        [[5, 3, 8], (1..4), { a: 2, b: 1 }, s, [2, 7], (3..3), Plain.new([6, 1])].each do |r|
          out << r.max { |a, b| a <=> b }
          out << r.min { |a, b| a <=> b }
        end
        out
        "#,
        PRELUDE,
    );
}

/// A frame of the form reads as the method's, as the native's does.
#[test]
fn max_block_backtrace() {
    run_test_with_prelude(
        r#"
        def bt(a) = a.max { |x, y| raise "boom" if x == 7; x <=> y }
        out = nil
        begin
          40.times { |i| bt(i > 30 ? [1, 7] : [1, 2]) }
        rescue => e
          out = e.backtrace.map { |l| l.sub(/\A.*:in /, "") }.first(3)
        end
        out
        "#,
        PRELUDE,
    );
}

/// A site that has run the form follows the name when it is given
/// another meaning: a redefinition, and back.
#[test]
fn max_block_follows_redefinition() {
    run_test_once(
        r#"
        def h(a) = a.max { |x, y| x <=> y }
        def g(a) = a.min { |x, y| x <=> y }
        out = []
        300.times { h([1, 5, 2]); g([1, 5, 2]) }
        out << h([1, 5, 2]) << g([1, 5, 2])
        class Array
          alias __orig_max max
          alias __orig_min min
          def max(*) = :my_max
          def min(*) = yield(1, 2)
        end
        out << h([1, 5, 2]) << g([1, 5, 2])
        class Array
          alias max __orig_max
          alias min __orig_min
        end
        300.times { h([1, 5, 2]); g([1, 5, 2]) }
        out << h([1, 5, 2]) << g([1, 5, 2])
        class Sub < Array
          def max = :sub_max
        end
        out << h(Sub.new([1, 2])) << g(Sub.new([4, 2])) << h([3, 4])
        out
        "#,
    );
}

/// A refinement of the name is what the site calls.
#[test]
fn max_block_under_a_refinement() {
    run_test_once(
        r#"
        module R
          refine Array do
            def max(*) = :refined
          end
        end
        def plain(a) = a.max { |x, y| x <=> y }
        using R
        def refined(a) = a.max { |x, y| x <=> y }
        out = []
        300.times { out << plain([1, 2]) << refined([1, 2]) }
        out.uniq
        "#,
    );
}

/// `sort_by` on an Array: the usual shapes, and the keys' order. Equal
/// keys are kept to 16 elements, up to which CRuby and monoruby both
/// leave them in the order they came in (#2747 beyond that).
#[test]
fn sort_by_orders_by_the_keys() {
    run_test_with_prelude(
        r#"
        [
          [5, 3, 8, 1, 7].sort_by { |x| -x },
          [5, 3, 8, 1, 7].sort_by { |x| x },
          [5, 30, 8, 1, 7].sort_by { |x| x.to_s },
          [0.5, -1.5, 3.0].sort_by { |x| -x },
          %w[pear fig apple].sort_by { |s| s.size },
          %w[pear fig apple].sort_by(&:size),
          [[1, :a], [0, :b], [1, :c], [0, :d], [1, :e]].sort_by { |x| x[0] },
          (1..15).map { |i| [i % 3, i] }.sort_by { |x| x[0] },
          (1..40).to_a.reverse.sort_by { |x| x },
          (1..40).map { |i| (i * 7919) % 101 }.sort_by { |x| -x },
          [3, 1, 2].sort_by { |x| K.new(x) },
          [3, 1.5, 2r].sort_by { |x| x },
          [2**70, 3, -2**70].sort_by { |x| x },
          [[2, 1], [1, 2], [1, 1]].sort_by { |x| x },
          [].sort_by { |x| x },
          [4].sort_by { |x| x },
          [1, 2, 3].sort_by { |x| break 42 if x == 2; x },
          [[1, 2], [0, 3]].sort_by { |a, b| a },
          [1, 2, 3].freeze.sort_by { |x| -x },
          Plain.new([3, 1, 2]).sort_by { |x| x },
          Plain.new([3, 1, 2]).sort_by { |x| x }.class,
          OwnEach.new([3, 1, 2]).sort_by { |x| x },
          { b: 1, a: 2 }.sort_by { |k, v| v },
          [1, 2, 3].each_slice(2).sort_by { |a| -a[0] },
          (1..5).sort_by { |x| -x },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn sort_by_errors_and_enumerators() {
    run_test_with_prelude(
        r#"
        [
          t { [1, nil].sort_by { |x| x } },
          t { [1, "a", 2].sort_by { |x| x } },
          t { [3, 1].sort_by { |x| Object.new } }[0],
          t { [3, 1].sort_by { |x| raise "boom" } },
          [3, 1, 2].sort_by.class,
          [3, 1, 2].sort_by.size,
          [3, 1, 2].sort_by.inspect,
          [3, 1, 2].sort_by!.size,
          [3, 1, 2].sort_by!.inspect,
          [3, 1, 2].sort_by.with_index { |x, i| -i },
          [3, 1, 2].sort_by.each { |x| x },
          [3, 1, 2].sort_by!.each { |x| -x },
        ]
        "#,
        PRELUDE,
    );
}

/// The elements are taken as the block is given them, the receiver being
/// the block's to change.
#[test]
fn sort_by_block_changes_the_receiver() {
    run_test_with_prelude(
        r#"
        c = [3, 1, 2, 9]
        d = [3, 1, 2]
        e = [5, 4, 3]
        [
          c.sort_by { |x| c.pop if c.size > 2; x },
          c,
          d.sort_by { |x| d << 0 if d.size < 6; x },
          d,
          e.sort_by { |x| e[2] = 0; x },
          e,
        ]
        "#,
        PRELUDE,
    );
}

/// `sort_by!` is `replace(sort_by { .. })`: the receiver keeps its
/// elements until the block has seen them all, a frozen one is refused
/// before and after, and a subclass's `each` is part of it.
#[test]
fn sort_by_bang() {
    run_test_with_prelude(
        r#"
        a = [5, 30, 8, 1, 7]
        b = [3, 1, 2]
        c = [3, 1, 2]
        d = [3, 1, 2]
        f = [3, 1, 2].freeze
        g = [3, 1, 2]
        m = OwnEach.new([4, 2, 8])
        pl = Plain.new([4, 2, 8])
        [
          a.sort_by! { |x| x.to_s }.equal?(a),
          a,
          t { b.sort_by! { |x| raise "boom" if x == 2; x } },
          b,
          c.sort_by! { |x| break 42 if x == 2; x },
          c,
          d.sort_by! { |x| d << 0 if d.size < 6; x },
          d,
          t { f.sort_by! { |x| x } }[0],
          t { [].freeze.sort_by! { |x| x } }[0],
          f.sort_by!.class,
          t { g.sort_by! { |x| g.freeze; x } }[0],
          g,
          m.sort_by! { |x| -x },
          m.class,
          pl.sort_by! { |x| x },
          pl.class,
          [].sort_by! { |x| x },
          [2**70, 3, -2**70].sort_by! { |x| x },
          %w[pear fig apple].sort_by!(&:size),
        ]
        "#,
        PRELUDE,
    );
}

/// A subclass with its own `each` and its own `sort_by`: `sort_by!`
/// replaces the receiver with whatever that answers, converted as
/// `replace` converts.
#[test]
fn sort_by_bang_through_an_own_sort_by() {
    run_test_with_prelude(
        r#"
        class OwnSortBy < OwnEach
          def sort_by = $answer
        end
        conv = Object.new
        def conv.to_ary = [:c, :d]
        out = []
        [[:a, :b], conv, 5, nil].each do |ans|
          $answer = ans
          m = OwnSortBy.new([4, 2, 8])
          out << t { m.sort_by! { |x| x } }
          out << m.to_a
        end
        out
        "#,
        PRELUDE,
    );
}

/// The natives the Ruby halves end in are private, and `send` reaches
/// them: arguments that are not what `array.rb` passes are refused.
#[test]
fn sort_by_keys_arguments() {
    run_test_no_result_check(
        r#"
        a = [3, 1, 2]
        r = [
          (a.send(:__sort_by_keys, 1, 2) rescue $!.class),
          (a.send(:__sort_by_keys, [1], nil) rescue $!.class),
          (a.send(:__sort_by_keys!, [1], :x) rescue $!.class),
          (a.send(:__sort_by_keys, [2, 1], [:a]) rescue $!.class),
          (a.send(:__sort_by_keys, [2, 1], [:a, :b].freeze) rescue $!.class),
          a.send(:__sort_by_keys, [2, 1, 3], [:a, :b, :c]),
          a.send(:__sort_by_keys, ["b", "a"], [:a, :b]),
          a.send(:__sort_by_keys!, [2, 1, 3], [:a, :b, :c]),
          a,
        ]
        raise r.inspect unless r == [TypeError, TypeError, TypeError, [:a], FrozenError, [:b, :a, :c], [:b, :a], [:b, :a, :c], [:b, :a, :c]]
        "#,
    );
}

/// `sort!` sorts a copy and makes it the receiver's elements when the
/// sort is done (#2705): a block that grows, empties or freezes the
/// receiver, or leaves early, sees CRuby's result.
#[test]
fn sort_bang_block_changes_the_receiver() {
    run_test_with_prelude(
        r#"
        a = [3, 1, 2, 9, 8, 7, 6, 5, 4]
        ra = a.sort! { |x, y| a.concat([0] * 1000) if a.size < 5000; x <=> y }
        b = [3, 1, 2, 9, 8, 7, 6, 5, 4]
        rb = b.sort! { |x, y| b.clear; x <=> y }
        c = [3, 1, 2, 9, 8, 7, 6, 5, 4]
        rc = c.sort! { |x, y| break 5 if x == 9; x <=> y }
        d = [3, 1, 2, 9]
        rd = t { d.sort! { |x, y| raise "boom" if x == 9; x <=> y } }
        e = [3, 1, 2]
        re = t { e.sort! { |x, y| e.freeze; x <=> y } }
        [
          ra.size, ra.first(12), ra.equal?(a),
          rb, b,
          rc, c,
          rd, d,
          re[0], e, e.frozen?,
        ]
        "#,
        PRELUDE,
    );
}

/// The same through the elements' own `<=>`.
#[test]
fn sort_bang_cmp_changes_the_receiver() {
    run_test_with_prelude(
        r#"
        class G
          attr_reader :v
          def initialize(v, a) = (@v = v; @a = a)
          def <=>(o)
            @a.concat([G.new(0, @a)] * 1000) if @a.size < 5000
            v <=> o.v
          end
        end
        a = []
        [3, 1, 2, 9, 8, 7, 6, 5, 4].each { |v| a << G.new(v, a) }
        a.sort!
        [a.size, a.first(9).map(&:v)]
        "#,
        PRELUDE,
    );
}

#[test]
fn sort_bang_plain() {
    run_test_with_prelude(
        r#"
        b = [2, 1]
        [
          [3, 1, 2].sort!,
          [3.5, 1.5].sort!,
          %w[b a].sort!,
          [3, 1.5, 2r].sort!,
          [[2, 1], [1, 2]].sort!,
          [K.new(3), K.new(1)].sort!.inspect,
          [3, 1, 2].sort! { |x, y| y <=> x },
          [1].sort! { raise },
          [].sort! { raise },
          b.sort!.equal?(b),
          t { [].freeze.sort! }[0],
          t { [1].freeze.sort! }[0],
          t { [2, 1].freeze.sort! { |x, y| x <=> y } }[0],
          t { [1, :a].sort! }[0],
          [3, 1, 2].sort { |x, y| (x <=> y).to_f },
          [3, 1, 2].sort { |x, y| (x - y) * 10**30 },
          t { [3, 1].sort { nil } },
          t { [3, 1].sort { "a" } },
          { b: 1, a: 2 }.sort { |x, y| x[1] <=> y[1] },
        ]
        "#,
        PRELUDE,
    );
}
