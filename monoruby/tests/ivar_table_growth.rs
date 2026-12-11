extern crate monoruby;
use monoruby::tests::*;

// An object's ivars past its inline slots live in a heap var-table. When
// a store needs a slot past the table's end, the table now takes in all
// of its (power-of-two) buffer, at least four slots, instead of growing
// by exactly one. The extra slots are unset, so they must stay invisible:
// reads give nil, `instance_variables` and `instance_variable_defined?`
// skip them, and a copy carries only the ivars that were set. The stores
// run from methods hot enough to JIT, where the heap-ivar fast paths now
// find those slots in place.

#[test]
fn ivar_table_growth_attr_writers_on_another_object() {
    run_test(
        r##"
        class Node
          attr_accessor :a, :b, :c, :d, :e, :f, :g, :h, :i, :j, :k, :l
        end
        def build(n)
          x = Node.new
          x.a = n; x.b = n + 1; x.c = n + 2; x.d = n + 3; x.e = n + 4
          x.f = n + 5; x.g = "g#{n}"; x.h = n + 7; x.i = [n]; x.j = n + 9
          x
        end
        res = []
        i = 0
        while i < 300
          x = build(i)
          res << [x.g, x.i, x.j, x.k, x.l] if i % 100 == 99
          i += 1
        end
        x = build(1)
        res << x.instance_variables
        res << x.instance_variable_defined?(:@k)
        res << x.instance_variable_get(:@l)
        x.l = :late
        res << x.instance_variables
        res << x.dup.instance_variables
        res << x.clone.l
        res
        "##,
    );
}

#[test]
fn ivar_table_growth_in_initialize_and_removal() {
    run_test(
        r##"
        class Wide
          def initialize(n)
            @v1 = n; @v2 = n; @v3 = n; @v4 = n; @v5 = n; @v6 = n
            @v7 = n; @v8 = n; @v9 = n
          end
          def more(n)
            @v10 = n; @v11 = n; @v12 = n; @v13 = n; @v14 = n; @v15 = n
            @v16 = n; @v17 = n
          end
          def sum
            [@v1, @v7, @v9, @v10, @v17, @v18].map { |v| v.to_i }.sum
          end
        end
        res = []
        i = 0
        while i < 300
          w = Wide.new(i)
          w.more(i) if i.odd?
          res << [w.sum, w.instance_variables.size] if i >= 298
          i += 1
        end
        w = Wide.new(5)
        w.more(5)
        res << w.remove_instance_variable(:@v12)
        res << w.instance_variables
        res << w.instance_variable_defined?(:@v12)
        w.instance_variable_set(:@v12, 7)
        res << w.instance_variable_get(:@v12)
        res << w.inspect.scan(/@v\d+/).size
        res
        "##,
    );
}

#[test]
fn ivar_table_growth_on_non_object_receivers() {
    // A String or an Array has no inline ivar slots: every ivar is in
    // the var-table.
    run_test(
        r##"
        def tag(o, n)
          o.instance_variable_set(:@t1, n)
          o.instance_variable_set(:@t2, n + 1)
          o.instance_variable_set(:@t3, n + 2)
          o.instance_variable_set(:@t4, n + 3)
          o.instance_variable_set(:@t5, n + 4)
          o
        end
        s = tag(+"str", 10)
        a = tag([1, 2], 20)
        [s.instance_variables, a.instance_variables,
         s.instance_variable_get(:@t5), a.instance_variable_get(:@t6),
         s.dup.instance_variables.size, a.instance_variable_defined?(:@t7)]
        "##,
    );
}

// Once a class has seen its ivars, `new` allocates the heap var-table at
// that size up front, with every slot already in place, so the first
// store to each slot takes the fast path. Ivars the class knows of but
// this object never set must still look unset.
#[test]
fn ivar_table_growth_presized_by_the_class() {
    run_test(
        r##"
        class Rec
          def initialize(n, full)
            @a = n; @b = n; @c = n; @d = n; @e = n; @f = n
            @g = n; @h = "h#{n}"
            if full
              @i = n; @j = [n]; @k = n; @l = n
            end
          end
          def vals = [@a, @h, @i, @j, @l]
        end
        res = []
        i = 0
        while i < 300
          r = Rec.new(i, i.even?)
          res << r.vals if i % 100 >= 98
          i += 1
        end
        r = Rec.new(7, false)
        res << r.instance_variables
        res << r.instance_variable_defined?(:@i)
        res << r.instance_variable_get(:@l)
        r.instance_variable_set(:@l, :set)
        res << r.instance_variables
        res << r.dup.instance_variables
        res << r.remove_instance_variable(:@h)
        res << r.instance_variables
        res
        "##,
    );
}
