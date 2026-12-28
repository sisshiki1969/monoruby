//! `Enumerator::Generator` and `Enumerator::Yielder#<<`, written in Ruby
//! (builtins/enumerator.rb).

use monoruby::tests::*;

const PRELUDE: &str = r##"
def t
  yield
rescue Exception => e
  [e.class, e.message.gsub(/0x\h+/, "XX")]
end
G = Enumerator::Generator
Y = Enumerator::Yielder
"##;

/// `new` goes through `allocate` and `initialize`, of a subclass too
/// (#3192).
#[test]
fn generator_subclass_and_initialize() {
    run_test_with_prelude(
        r##"
        plain = Class.new(G)
        own = Class.new(G) do
          def initialize(*a, &b) = (@z = 1; super)
          def each(*) = [:own, super]
        end
        without = Class.new(G) { def initialize; end }
        g = G.new { |y| y << 1; 1 }
        g.send(:initialize) { |y| y << 2; 2 }
        o = own.new { |y| y << 1; 2 }
        [
          plain.new { |y| y << 1 }.instance_of?(plain),
          plain.new { |y| y << 1 }.to_a,
          o.instance_of?(own), o.instance_variables, o.each { |x| x },
          t { without.new.each { } },
          t { G.allocate.each { } },
          t { G.allocate.each },
          t { Y.allocate << 1 },
          t { Y.allocate.yield(1) },
          g.each { |x| x }, g.to_a,
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn generator_arguments() {
    run_test_with_prelude(
        r##"
        [
          t { G.new(1, 2) },
          t { G.new(1, 2, 3) { } },
          t { G.new(nil) },
          t { G.new(->(y) { y << 1; 4 }).each { |x| x } },
          t { G.new(->(y, a) { y << a; a }).each(7) { |x| x } },
          t { G.new(->(y) { 1 }).each(1) { } },
          t { G.new { |y, *a| a }.each(1, 2) { } },
          t { G.new { |y| y.<<(1, 2) }.each { } },
          t { G.new { |y| y.<<() }.each { } },
          t { G.new { |y| y << { a: 1 } }.to_a },
        ]
        "##,
        PRELUDE,
    );
}

/// A copy has the body of its original, and a Generator without one
/// cannot be copied.
#[test]
fn generator_copies_and_frozen() {
    run_test_with_prelude(
        r##"
        g = G.new { |y| y << 1; 2 }
        f = G.new { |y| y << 5; 6 }.freeze
        c = G.new { |y| 3 }
        c.send(:initialize_copy, g)
        [
          g.dup.each { |x| x }, g.dup.to_a, g.clone.instance_of?(G),
          c.each { |x| x }, c.to_a,
          t { G.allocate.dup },
          t { g.send(:initialize_copy, G.allocate) },
          t { g.send(:initialize_copy, 1) },
          t { f.send(:initialize_copy, f).equal?(f) },
          t { f.send(:initialize_copy, g) },
          f.each { |x| x }, f.clone.frozen?, f.dup.frozen?, f.dup.to_a,
          t { f.send(:initialize) { } },
          t { f.send(:initialize) },
          t { f.send(:initialize, 1) },
          t { Marshal.dump(g) },
          g.instance_variables,
          G.instance_methods(false), Y.instance_methods(false).sort,
          G.instance_method(:each).arity, G.instance_method(:initialize).arity,
          Y.instance_method(:<<).arity,
        ]
        "##,
        PRELUDE,
    );
}

/// CRuby's C calls the Proc itself: a `call` of a subclass or a redefined
/// `Proc#call` is not used, neither for the body nor for the block.
#[test]
fn generator_ignores_a_redefined_proc_call() {
    run_test_once(
        r##"
        mine = Class.new(Proc) { def call(*) = :mine }
        e = Enumerator.new { |y| y << 3; y.yield 4 }
        g = Enumerator::Generator.new(mine.new { |y| y << 5; 6 })
        a = []
        res = [e.each(&mine.new { |x| a << x; x }), g.each { |x| a << x }]
        class Proc
          alias old_call call
          def call(*a, &b) = :patched
        end
        40.times { res << e.each { |x| a << x; x } << g.each { |x| a << x } }
        class Proc
          alias call old_call
          remove_method :old_call
        end
        [res, a]
        "##,
    );
}

#[test]
fn generator_backtraces() {
    run_test_with_prelude(
        r##"
        def bt
          yield
        rescue Exception => e
          e.backtrace.map { |l| l[/'.*'/] }.take_while { |l| l != "'Object#bt'" }.map { |l| l.sub(/block .*/, "block") }
        end
        [
          bt { G.new { |y| y << 1 }.each { raise "a" } },
          bt { G.new { |y| y.yield 1 }.each { raise "a" } },
          bt { G.new { |y| y << 1 }.each },
          bt { G.new { |y| y.yield 1 }.each },
          bt { G.new { |y| y.<<() }.each { } },
          bt { G.allocate.each { } },
          bt { Y.allocate << 1 },
        ]
        "##,
        PRELUDE,
    );
}

/// Long and short traversals, `break`, `next` and nested ones in compiled
/// code.
#[test]
fn generator_hot() {
    run_test(
        r##"
        a = (1..200).to_a
        e = Enumerator.new { |y| a.each { |i| y << i }; :end }
        n = Enumerator.new { |y| e.each { |i| y << i * 2 << i } }
        s = 0
        r = [e.each { |x| s += x }, e.each { |x| break x if x > 50 }, e.each { |x| next if x.odd?; s += x }]
        n.each { |x| s += x }
        10.times { |i| e.each { |x| s += x.to_f; s -= i } }
        r << s << e.first(3) << n.first(3) << e.map { |x| x.to_s }.size << n.lazy.map { |x| x + 1 }.first(4)
        r
        "##,
    );
}
