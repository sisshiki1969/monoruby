//! Allocations CRuby does not make: `Enumerable#__gather_each` packed
//! every element an Array yields into an Array of its own (each
//! `each_slice` / `inject` / `each_cons` … over an Array), and
//! `Array#push` / `#concat` packed their argument into the rest Array
//! their builtins take. The counts are compared as bounds both
//! interpreters meet, since the two do not allocate alike elsewhere.

extern crate monoruby;
use monoruby::tests::*;

/// An Array whose `each` is the builtin one is walked directly: one
/// `each_slice` slice per two elements, nothing per element.
#[test]
fn gather_each_over_an_array_allocates_nothing_per_element() {
    run_test(
        r##"
        a = (1..1000).to_a
        s = GC.stat(:total_allocated_objects)
        r = []
        a.each_slice(2) { |x| r << x.size }
        r << a.inject(0) { |s, x| s + x }
        r << a.each_cons(999).count
        r << a.min_by { -_1 }
        d = GC.stat(:total_allocated_objects) - s
        [r.sum, r.size, d < 600]
        "##,
    );
}

/// The direct walk is taken only for the builtin `Array#each`: an
/// override in a subclass or a singleton class may yield several values,
/// which are gathered as before. The direct walk reads the length on
/// every step, as `Array#each` does, so a block that grows the Array
/// sees the new elements.
#[test]
fn gather_each_keeps_an_overridden_each() {
    run_test_with_prelude(
        r##"
        b = [1, 2, 3]
        def b.each
          yield :x, :y
          yield
          yield 7
          self
        end
        g = [1, 2, 3]
        seen = []
        g.each_slice(2) { |s| seen << s; g << 9 if g.size < 6 }
        [
          Sub[9].each_slice(1).to_a, Sub[9].inject { |a, b| [a, b] },
          b.each_slice(2).to_a, b.inject { |a, x| [a, x] }, b.first(3),
          seen, g,
        ]
        "##,
        r##"
        class Sub < Array
          def each
            yield 1, 2
            yield 3
            self
          end
        end
        "##,
    );
}

/// `push` / `append` with one argument and `concat` with one Array do not
/// build the rest Array in compiled code (the count is read once `run`
/// is compiled). The Arrays here are proven to the JIT (ivars typed
/// Array), so the inline paths run; aliasing (`concat(self)`), a
/// frozen receiver and the forms that still take the builtin are checked
/// alongside.
#[test]
fn push_and_concat_with_one_argument() {
    run_test_with_prelude(
        r##"
        o = Acc.new
        d = 30.times.map { o.run }.last
        x = [1, 2]
        x.concat(x)
        y = [1].freeze
        e1 = begin; y.concat([2]); rescue => e; e.class; end
        e2 = begin; y.push(2); rescue => e; e.class; end
        t = Object.new
        def t.to_ary = [42]
        [d < 100, o.l, x, x.concat([7], [8]), x.push, x.concat, x.push(1, 2),
         x.append(3), e1, e2, [1].concat(t), [0].concat(Class.new(Array)[5])]
        "##,
        r##"
        class Acc
          attr_reader :l
          def initialize
            @l = []
            @g = [1, 2]
          end
          def run
            s = GC.stat(:total_allocated_objects)
            i = 0
            while i < 1000
              @l.clear
              @l.concat(@g).push(i)
              @l.append(i)
              @l.concat(@l)
              i += 1
            end
            GC.stat(:total_allocated_objects) - s
          end
        end
        "##,
    );
}

/// A frozen receiver met by compiled code leaves for the interpreter,
/// which raises.
#[test]
fn push_and_concat_on_a_frozen_receiver_in_compiled_code() {
    run_test_with_prelude(
        r##"
        h = Holder.new
        r = []
        30.times { |i| r << h.add(i == 25) }
        r
        "##,
        r##"
        class Holder
          def initialize
            @a = []
            @b = [1]
          end
          def add(freeze)
            a = freeze ? [].freeze : @a
            @a.clear
            begin
              a.concat(@b)
              a.push(2)
              a.size
            rescue FrozenError => e
              e.class
            end
          end
        end
        "##,
    );
}
