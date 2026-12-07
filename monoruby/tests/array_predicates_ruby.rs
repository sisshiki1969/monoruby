//! `Array#any?`, `#all?`, `#find` (`detect`), `#count` and `#inject`
//! (`reduce`) are written in Ruby (builtins/array.rb), so that the JIT
//! compiles the block into the loop; `count(item)`, `inject(sym)` and the
//! block-less, pattern-less `any?` / `all?` go to native helpers. Whatever
//! the form, they answer as CRuby's do.

extern crate monoruby;
use monoruby::tests::*;

/// Every argument form, the aliases, the block-less Enumerators, a
/// literal receiver and a subclass with its own `each`.
#[test]
fn array_predicates_results() {
    run_test(
        r##"
        a = [1, 2, 3, 4]
        r = []
        r << a.any? { |x| x > 3 } << a.any? { |x| x > 4 } << [].any? { true }
        r << a.all? { |x| x > 0 } << a.all? { |x| x > 1 } << [].all? { false }
        r << [nil, false].any? << [nil, 1].any? << [].any? << [1, nil].all? << [1, 2].all? << [].all?
        r << a.any?(Integer) << a.any?(String) << a.all?(1..4) << a.all?(2..4) << [].all?(String)
        r << a.find { |x| x > 2 } << a.detect { |x| x > 9 } << a.find(-> { :none }) { |x| x > 9 }
        r << a.find(nil) { |x| x > 9 } << a.detect(-> { :d }) { |x| x == 2 }
        r << a.find.inspect << a.find(nil).inspect << a.detect(1).inspect << a.find.size
        r << a.find.each { |x| x == 3 } << a.detect.with_index { |x, i| i == 1 }
        r << a.count << a.count(2) << a.count { |x| x.even? } << [].count { true }
        r << [1, 1.0, 1r].count(1) << a.count(&:odd?)
        r << a.inject { |s, x| s + x } << a.inject(10) { |s, x| s + x } << [].inject { |s, x| s + x }
        r << [5].inject { |s, x| raise } << [].inject(:+) << a.inject(:*) << a.inject(10, :-)
        r << a.inject("+") << a.reduce(2) { |s, x| s * x } << a.reduce(:+) << a.reduce(1, :+)
        r << [[1, :a], [2, :b]].inject({}) { |h, (i, c)| h[c] = i; h }
        r << %i[a b c].any? { |s| s == :b } << %i[a b c].all? { |s| s != :d } << %w[x y].count { |s| s == "y" }
        r << a.method(:find).name << a.method(:detect).name << a.method(:reduce).name
        r << a.method(:any?).arity << a.method(:inject).arity << a.method(:count).arity
        r << (begin; a.any?(1, 2); rescue ArgumentError => e; e.message; end)
        r << (begin; a.inject(1, 2, 3) { }; rescue ArgumentError => e; e.message; end)
        r << (begin; a.inject; rescue => e; e.class; end)
        e = Class.new(Array) { def each; super { |x| yield x * 10 }; end }[1, 2]
        r << e.inject(:+) << e.inject(1, :+) << e.inject { |s, x| s + x } << e.reduce(0) { |s, x| s + x }
        r << e.any? { |x| x > 5 } << e.find { |x| x > 1 } << e.count { |x| x > 1 }
        big = (1..1000).to_a
        r << big.any? { |x| x == 1000 } << big.all?(&:positive?) << big.find { |x| x * x > 1000 }
        r << big.count(&:even?) << big.inject(:+) << big.inject { |s, x| s ^ x }
        r
        "##,
    );
}

/// A block that changes the receiver while it is walked: the size is read
/// again at every step, so appended elements are visited and a shrink
/// stops the walk, as in CRuby.
#[test]
fn array_predicates_receiver_changed_by_the_block() {
    run_test(
        r##"
        r = []
        a = [1, 2]; r << a.any? { |x| a << x + 2 if a.size < 6; x > 5 } << a
        a = [1, 2, 3, 4]; r << a.all? { |x| a.pop if x == 1; x < 4 } << a
        a = [1, 2]; r << a.find { |x| a << 9 if a.size < 4; x == 9 } << a
        a = [1, 2, 3]; r << a.count { |x| a.shift if x == 1; true } << a
        a = [1, 2]; r << a.inject { |s, x| a << x if a.size < 5; s + x } << a
        a = [1, 2, 3, 4]; r << a.inject(0) { |s, x| a.clear if x == 2; s + x } << a
        r
        "##,
    );
}

/// The block's control flow and the kinds of block the methods take.
#[test]
fn array_predicates_control_flow_and_block_kinds() {
    run_test(
        r##"
        a = [1, 2, 3, 4]
        r = []
        r << a.any? { |x| break :b if x == 2; false }
        r << a.all? { |x| next true if x == 1; x > 1 }
        r << a.find { |x| next false if x < 3; true }
        r << a.inject { |s, x| break s if x == 3; s + x }
        def early(a) = a.count { |x| return :ret if x == 3; true }
        r << early(a)
        pr = proc { |x| x > 2 }
        la = ->(x) { x.odd? }
        r << a.any?(&pr) << a.all?(&la) << a.find(&la) << a.count(&pr)
        r << a.inject(&:+) << a.find(&4.method(:==)) << a.count(&:even?)
        r << [[1, 2], [3, 4]].any? { |x, y| y == 4 } << [[1, 2], [3, 4]].find { |x, y| x == 3 }
        r << [[1, 2], [3, 4]].inject(0) { |s, (x, y)| s + x * y }
        r
        "##,
    );
}

/// "given block not used": `count(item)` and `any?(pattern)` warn at the
/// caller, `inject(init, sym)` only under `$VERBOSE`.
#[test]
fn array_predicates_unused_block_warnings() {
    run_test_once(
        r##"
        $w = []
        def Warning.warn(msg, **) = $w << [msg.sub(/\A.*?:\d+: /, ""), msg.match?(/:\d+: warning/)]
        [1].count(1) { }
        [1].any?(1) { }
        [1].all?(1) { }
        [1, 2].inject(0, :+) { }
        $VERBOSE = true
        [1, 2].inject(0, :+) { }
        $VERBOSE = false
        $w
        "##,
    );
}
