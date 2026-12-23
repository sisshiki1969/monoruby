//! `def each(&b) = @a.each(&b)`: a method that hands the block it was
//! given on to another method. When that block is a literal of the
//! compilation unit, the callee is specialized on it as if the literal
//! were written at the forwarding site (`JitContext::passes_own_block`,
//! #2752). Everything here is run hot and compared with CRuby: what the
//! block is, what it does to the frames in between, and every way the
//! parameter can stop being the method's own block.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
    class Deleg
      include Enumerable
      def initialize(a) = @a = a
      def each(&b) = @a.each(&b)
    end
    class Anon
      include Enumerable
      def initialize(a) = @a = a
      def each(&) = @a.each(&)
    end
    class Fwd
      include Enumerable
      def initialize(a) = @a = a
      def each(...) = @a.each(...)
    end
    class Ret
      include Enumerable
      def initialize(a) = @a = a
      def each(&b)
        return to_enum(:each) unless b
        @a.each(&b)
        self
      end
    end
    A = [1, 2, 3, 4, 5]
    $log = []
    $swap = false
    def hot
      r = nil
      120.times { r = yield }
      r
    end
"##;

fn check(body: &str) {
    run_test_once(&[PRELUDE, body].concat());
}

#[test]
fn enumerable_methods() {
    for class in ["Deleg", "Anon", "Fwd", "Ret"] {
        check(&format!(
            r##"
            d = {class}.new(A)
            hot do
              [
                d.any? {{ |x| x > 3 }}, d.any? {{ |x| x > 30 }}, d.all? {{ |x| x > 0 }},
                d.map {{ |x| x * 2 }}, d.count {{ |x| x > 2 }}, d.count, d.to_a,
                d.select {{ |x| x.even? }}, d.reject(&:even?),
                d.each_with_index.to_a, d.include?(3), d.include?(9),
                d.min, d.max, d.minmax, d.min_by {{ |x| -x }}, d.max_by {{ |x| -x }},
                d.inject {{ |a, b| a * b }}, d.inject(10) {{ |a, b| a + b }}, d.reduce(:+),
                d.sum, d.sum {{ |x| x * 0.5 }}, d.find {{ |x| x > 2 }}, d.find_index(3),
                d.first, d.first(2), d.take_while {{ |x| x < 3 }}, d.each_slice(2).to_a,
                d.each_cons(2).to_a, d.zip(d), d.sort, d.group_by(&:odd?),
                d.partition {{ |x| x > 2 }}, d.flat_map {{ |x| [x, x] }}, d.tally,
                d.each_with_object([]) {{ |x, m| m << x }}, d.each_entry.to_a,
                d.lazy.map {{ |x| x * 2 }}.first(2),
              ]
            end
            "##
        ));
    }
}

#[test]
fn plain_each() {
    check(
        r##"
        d = Deleg.new(A)
        r = Ret.new(A)
        hot do
          s = 0
          f = 0.0
          d.each { |x| s += x }
          d.each { |x| f += x * 0.5 }
          a = 1
          b = 2.5
          d.each { |x| a += x; b *= 1.5 }
          [s, f, a, b, d.each { |x| x }.equal?(A), r.each { |x| x }.equal?(r),
           d.each.class, r.each.next]
        end
        "##,
    );
}

#[test]
fn control_flow_out_of_the_block() {
    check(
        r##"
        class Ensured
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            @a.each(&b)
          ensure
            $log << :ens
          end
        end
        m = Object.new
        def m.f(d) = (d.each { |x| return x if x == 4 }; :none)
        d = Deleg.new(A)
        hot do
          $log.clear
          n = 0
          redone = []
          d.each { |x| n += 1; redo if n == 2; redone << x }
          skipped = []
          d.each { |x| next if x.odd?; skipped << x }
          [
            d.each { |x| break x * 10 if x == 3 },
            skipped,
            m.f(d),
            begin; d.each { |x| raise "boom#{x}" if x == 2 }; rescue => e; e.message; end,
            catch(:t) { d.each { |x| throw :t, x if x == 5 } },
            [n, redone],
            Ensured.new(A).each { |x| break x if x == 2 },
            $log.dup,
          ]
        end
        "##,
    );
}

#[test]
fn what_the_block_is() {
    check(
        r##"
        class Lam
          def initialize(a) = @a = a
          def each(&b) = @a.each(&b)
          def run = each(&->(x) { $log << x })
          def run2 = each(&:to_s)
          def run3(pr) = each(&pr)
          def run4 = each(&method(:foo))
          def foo(x) = $log << [:foo, x]
        end
        o = Object.new
        def o.g = block_given?
        def o.f(&b) = g(&b)
        def o.g2(&c) = c.arity
        def o.f2(&b) = g2(&b)
        def o.g3(&c) = c.lambda?
        def o.f3(&b) = g3(&b)
        def o.g4 = yield
        def o.f4(&b) = g4(&b)
        l = Lam.new(A)
        hot do
          $log.clear
          l.run
          l.run3(proc { |x| $log << -x })
          l.run4
          [
            $log.dup, l.run2,
            o.f { }, o.f, o.f(&nil),
            o.f2 { |a, b, c| }, o.f2 { |*a| },
            o.f3 { }, o.f3(&-> {}),
            o.f4 { self.class },
          ]
        end
        "##,
    );
}

/// The parameter is not the method's own block any more: an assignment
/// in the method refuses the shape at compile time, one made through
/// `eval` or a Binding captures the frame.
#[test]
fn parameter_assigned() {
    check(
        r##"
        class Assigned
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            b = proc { |x| $log << [:other, x] } if $swap
            @a.each(&b)
          end
        end
        class AssignedInBlock
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            [1].each { b = proc { |x| $log << [:inner, x] } } if $swap
            @a.each(&b)
          end
        end
        class Evaled
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            eval("b = proc { |x| $log << [:ev, x] }") if $swap
            @a.each(&b)
          end
        end
        class Bound
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            binding.local_variable_set(:b, proc { |x| $log << [:bd, x] }) if $swap
            @a.each(&b)
          end
        end
        class BoundThroughABlock
          include Enumerable
          def initialize(a) = @a = a
          def set(&c) = c.binding.local_variable_set(:b, proc { |x| $log << [:bb, x] })
          def each(&b)
            set { } if $swap
            @a.each(&b)
          end
        end
        class Read
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            $log << b.arity if $swap
            @a.each(&b)
          end
        end
        [Assigned, AssignedInBlock, Evaled, Bound, BoundThroughABlock, Read].map do |k|
          d = k.new(A)
          $swap = false
          r = hot { d.map { |x| x + 1 } }
          $log.clear
          $swap = true
          r2 = d.map { |x| x + 1 }
          $swap = false
          r3 = d.map { |x| x + 1 }
          [k.to_s, r, r2, $log.dup, r3]
        end
        "##,
    );
}

#[test]
fn several_forwards_in_one_method() {
    check(
        r##"
        class Twice
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            @a.each(&b)
            @a.reverse.each(&b)
            self
          end
        end
        class Deep
          include Enumerable
          def initialize(a) = @d = Deleg.new(a)
          def each(&b) = @d.each(&b)
        end
        class Mixed
          include Enumerable
          def initialize(a) = @a = a
          def each(&b)
            yield :first
            @a.each(&b)
            b.call(:last)
          end
        end
        class Tree
          include Enumerable
          def initialize(v, kids = []) = (@v = v; @kids = kids)
          def each(&b)
            b.call(@v)
            @kids.each { |k| k.each(&b) }
          end
        end
        t = Tree.new(1, [Tree.new(2, [Tree.new(3)]), Tree.new(4)])
        hot do
          twice = []
          Twice.new(A).each { |x| twice << x }
          mixed = []
          Mixed.new(A).each { |x| mixed << x }
          nested = []
          Deleg.new(A).each { |x| Deleg.new([x, x]).each { |y| nested << y } }
          nested_brk = []
          Deleg.new(A).each { |x| Deleg.new(A).each { |y| break if y > x; nested_brk << y } }
          [
            twice, mixed, nested.size, nested_brk,
            Deep.new(A).count { |x| x > 1 }, Deep.new(A).each { |x| break x if x == 2 },
            Deep.new(A).min, Deep.new(A).map { |x| x + 1 },
            t.to_a, t.find { |x| x == 3 }, t.min, t.count,
          ]
        end
        "##,
    );
}

#[test]
fn other_iterators_behind_the_forward() {
    check(
        r##"
        class WithIndex
          include Enumerable
          def initialize(a) = @a = a
          def each(&b) = @a.each_with_index(&b)
        end
        class MapD
          def initialize(a) = @a = a
          def map(&b) = @a.map(&b)
          def select(&b) = @a.select(&b)
          def inject(init, &b) = @a.inject(init, &b)
          def times(&b) = 3.times(&b)
          def each_slice(&b) = @a.each_slice(2, &b)
          def each_char(&b) = "abc".each_char(&b)
          def upto(&b) = 1.upto(4, &b)
        end
        h = Deleg.new({ a: 1, b: 2, c: 3 })
        w = WithIndex.new(A)
        m = MapD.new(A)
        two = Deleg.new([[1, 2], [3, 4]])
        r = Deleg.new(1..5)
        hot do
          wi = []
          w.each { |x, i| wi << x * i }
          cs = []
          m.each_char { |c| cs << c }
          up = 0
          m.upto { |i| up += i }
          [
            h.any? { |k, v| v > 2 }, h.map { |k, v| [v, k] }, h.count, h.to_a, h.min_by { |k, v| -v },
            h.each { |k, v| v }.size,
            wi, w.map { |x, i| x + i }, w.map { |x| x }, w.to_a,
            m.map { |x| x * x }, m.select(&:odd?), m.inject(10) { |s, x| s + x },
            m.times { |i| i }, m.each_slice { |a, b| a }, cs, up,
            two.map { |a, b| a + b }, two.each_with_index.map { |(a, b), i| a + b + i },
            r.map { |x| x * 2 }, r.min, r.select(&:even?),
          ]
        end
        "##,
    );
}

#[test]
fn the_block_captures_its_frame() {
    check(
        r##"
        d = Deleg.new(A)
        hot do
          v = 7
          d.each { |x| binding.local_variable_set(:v, x) }
          kept = nil
          d.each { |x| kept = [x.to_s, "a" * 10] }
          procs = []
          d.each { |x| procs << -> { x * v } }
          [d.map { |x| binding.local_variable_get(:x) }, v, kept, procs.map(&:call)]
        end
        "##,
    );
}

#[test]
fn receiver_changes_while_hot() {
    check(
        r##"
        src = [[1, 2, 3], (1..3), { a: 1 }, Deleg.new([7, 8]), [4.5], "ab".each_char,
               Struct.new(:a, :b).new(1, 2)]
        out = []
        300.times { |i| out << Deleg.new(src[i < 200 ? 0 : i % src.size]).map { |x| x } }
        out.uniq
        "##,
    );
}

#[test]
fn callee_redefined_while_hot() {
    check(
        r##"
        d = Deleg.new(A)
        before = hot { d.count { |x| x > 2 } }
        class Array
          alias __old_each each
          def each(&b)
            $log << :redef
            __old_each(&b)
          end
        end
        $log.clear
        after = d.count { |x| x > 2 }
        [before, after, $log.uniq]
        "##,
    );
}
