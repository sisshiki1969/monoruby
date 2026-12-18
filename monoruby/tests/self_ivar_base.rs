extern crate monoruby;
use monoruby::tests::*;

// The JIT caches the buffer of `self`'s heap ivar table (the ivars past the
// sixth of an ordinary object) in a register across a run of instructions
// that cannot grow the table (`AsmIr::self_ivar_base`). These pin the cases
// where the buffer moves, or where the run must end, against CRuby.

const PRELUDE: &str = r#"
class C
  def initialize
    @p0 = 0; @p1 = 0; @p2 = 0; @p3 = 0; @p4 = 0; @p5 = 0
    @a = 0; @b = 1; @x = 0.0; @vx = 1.5
  end
  attr_accessor :a
end
"#;

#[test]
fn self_ivar_base_straight_line_and_loop() {
    run_test_with_prelude(
        r#"
        c = C.new
        res = []
        30.times { res << c.step << c.run(5) << c.unset }
        res
        "#,
        &format!(
            "{PRELUDE}{}",
            r#"
            class C
              def step
                @a = @a + @b
                @x = @x + @vx
                @b = (@b * 3) & 0xffff
                [@a, @b, @x]
              end
              def run(n)
                i = 0
                while i < n
                  @a = @a + @b
                  i += 1
                end
                @a
              end
              def unset = [@zz, @a]
            end
            "#
        ),
    );
}

#[test]
fn self_ivar_base_table_grows_in_a_callee() {
    // `grow` adds enough ivars to reallocate `self`'s table between two
    // heap ivar accesses of the caller.
    run_test_with_prelude(
        r#"
        res = []
        30.times do |i|
          c = C.new
          res << c.f(i)
        end
        res
        "#,
        &format!(
            "{PRELUDE}{}",
            r#"
            class C
              def grow(i)
                40.times { |j| instance_variable_set("@g#{i}_#{j}", j) }
              end
              def f(i)
                @a = @a + 1
                grow(i)
                @a = @a + 10
                @b = @a + @b
                [@a, @b, instance_variables.size]
              end
            end
            "#
        ),
    );
}

#[test]
fn self_ivar_base_table_grows_through_another_reference() {
    // The store through `other` (which is `self`) takes the non-self ivar
    // store path, whose slow path grows the table.
    run_test_with_prelude(
        r#"
        res = []
        30.times do |i|
          c = C.new
          res << c.f(c, i)
        end
        res
        "#,
        &format!(
            "{PRELUDE}{}",
            r#"
            class C
              def f(other, i)
                @a = @a + 1
                other.a = @a + 1
                other.instance_variable_set("@n#{i}", i)
                @b = @a + @b
                [@a, @b]
              end
            end
            "#
        ),
    );
}

#[test]
fn self_ivar_base_branches_and_calls() {
    // Runs that end at a branch, a block end, a yield and a send.
    run_test_with_prelude(
        r#"
        c = C.new
        res = []
        30.times { |i| res << c.g(i) { |v| v * 2 } }
        res
        "#,
        &format!(
            "{PRELUDE}{}",
            r#"
            class C
              def g(i)
                if i.even?
                  @a = @a + 1
                else
                  @b = @b + 2
                end
                v = yield(@a)
                @a = @a + v
                w = send(:binding).local_variable_get(:v)
                @b = @b + w
                [@a, @b]
              end
            end
            "#
        ),
    );
}

#[test]
fn self_ivar_base_inlined_callee_with_another_self() {
    // A small callee runs inline in the caller's frame with its own
    // `self`; the caller's heap ivars around it must not see its table.
    run_test_with_prelude(
        r#"
        c = C.new
        d = D.new
        res = []
        30.times { res << c.h(d) }
        res
        "#,
        &format!(
            "{PRELUDE}{}",
            r#"
            class D
              def initialize
                @q0 = 0; @q1 = 0; @q2 = 0; @q3 = 0; @q4 = 0; @q5 = 0
                @k = 100
              end
              def bump = @k = @k + 1
            end
            class C
              def h(d)
                @a = @a + 1
                k = d.bump
                @b = @b + k
                [@a, @b]
              end
            end
            "#
        ),
    );
}

#[test]
fn self_ivar_base_table_grows_in_another_thread() {
    // Another thread grows the table while the loop runs; it can only do
    // so at a safepoint (the loop head), where the run ends.
    run_test_once(&format!(
        "{PRELUDE}{}",
        r#"
        class C
          def run(n)
            i = 0
            while i < n
              @a = @a + 1
              @b = @b + @a
              i += 1
            end
            @a
          end
        end
        c = C.new
        t = Thread.new { 300.times { |j| c.instance_variable_set("@t#{j}", j); Thread.pass } }
        r = c.run(200_000)
        t.join
        [r, c.instance_variables.size]
        "#
    ));
}

// A frameless callee on its caller's `self` skips its own entry check of the
// heap ivar table when the caller's entry already sized it
// (`Codegen::self_ivars_prepared`). The objects here are made before the
// class gains its last ivars, so their tables start short and only an entry
// check grows them.
const SHORT_TABLE_PRELUDE: &str = r#"
class D
  def initialize
    @p0 = 0; @p1 = 0; @p2 = 0; @p3 = 0; @p4 = 0; @p5 = 0
    @a = 1
  end
  # same self, caller touches heap ivars too
  def outer
    @a += 1
    bump
    bump
    [@a, @late]
  end
  def bump
    @late = (@late || 0) + @a
  end
  # same self, caller touches no heap ivar
  def outer_light(x)
    bump2(x)
  end
  def bump2(x)
    @later = x
    @later2 = x + 1
    [@later, @later2]
  end
  # another object of the same class as receiver
  def poke(other)
    @a += 1
    other.bump
  end
end
"#;

#[test]
fn self_ivar_base_frameless_same_self_prepared() {
    run_test_with_prelude(
        r#"
        objs = Array.new(40) { D.new }
        res = []
        objs.each_with_index do |d, i|
          res << d.outer
          res << objs[39 - i].outer_light(i)
          res << d.poke(objs[39 - i])
        end
        res << objs.map { |d| d.instance_variables.size }
        res
        "#,
        SHORT_TABLE_PRELUDE,
    );
}

// A frameless callee on its caller's `self` is entered with the caller's
// buffer in the base register, and gives it back on return, when the call
// site holds it. These pin the call sites that do not (no table yet), the
// callees that grow the table, and the integer / element-write code the
// register now lives across.
const HANDOVER_PRELUDE: &str = r#"
class H
  def initialize(n)
    n.times { |i| instance_variable_set(:"@q#{i}", i) }
  end
  # no ivar access of its own before the calls
  def plain = [reader, writer(3), reader]
  def reader = [@a, @b]
  def writer(v)
    @a = v
    @b = v * 2
  end
  # the caller reads heap ivars around a callee that grows the table
  def around
    x = @q7
    grow
    [x, @q7, @g0, @g9]
  end
  def grow
    10.times { |i| instance_variable_set(:"@g#{i}", i) }
  end
  # base live across integer ops, an element write and a branch
  def mixed(ary, i)
    if @q6 && i % 4 == 0
      ary[i % 8] = @q7 >> 1
    end
    j = (i << 2) & 0x3f
    ary[j % 8] = @q8
    [ary.dup, step, @q6 % 3, @q7]
  end
  def step
    @q7 = @q7 + 1
    @q8 = @q8 ^ 5
  end
end
"#;

#[test]
fn self_ivar_base_handover_without_table() {
    run_test_with_prelude(
        r#"
        res = []
        40.times do |i|
          h = H.new(i % 3 == 0 ? 0 : 9)
          res << h.plain << h.around
        end
        res
        "#,
        HANDOVER_PRELUDE,
    );
}

#[test]
fn self_ivar_base_handover_with_integer_ops() {
    run_test_with_prelude(
        r#"
        res = []
        h = H.new(9)
        ary = Array.new(8, 0)
        60.times do |i|
          res << h.mixed(ary, i)
          h = H.new(9) if i % 17 == 0
        end
        res
        "#,
        HANDOVER_PRELUDE,
    );
}

// A block or a caller's continuation reached both from a path that holds
// the buffer (a same-`self` callee made the table) and from one that does
// not (no table yet): the other path loads it, so the frame's entry has
// to make the table.
const JOIN_PRELUDE: &str = r#"
class J
  def initialize
    @x = 0
  end
  def set_far
    @f1 = 1; @f2 = 2; @f3 = 3; @f4 = 4; @f5 = 5; @f6 = 6; @f7 = 7
  end
  def get_far = @f7
  def run(f)
    set_far if f
    get_far
  end
  def pick(f)
    if f
      @f7
    else
      @x
    end
  end
  def after(f)
    v = pick(f)
    [v, get_far]
  end
end
"#;

#[test]
fn self_ivar_base_loaded_on_the_other_way_in() {
    run_test_with_prelude(
        r#"
        # Made before the class has seen its spilled ivars: no table.
        objs = Array.new(150) { J.new }
        res = []
        50.times do |i|
          res << objs[i].run(i % 3 == 0)
          res << objs[50 + i].after(i.odd?)
          j = objs[100 + i]
          j.set_far
          res << j.after(i % 5 == 0)
        end
        res
        "#,
        JOIN_PRELUDE,
    );
}

/// A heap ivar store takes its value straight from the pool register the
/// value lives in and loads `self` into rdi only for what reads it: the
/// frozen guard, the type check's slow path, the write barrier.
#[test]
fn ivar_store_from_a_register() {
    run_test(
        r#"
        class H
          def initialize
            @a = 0; @b = 0; @c = 0; @d = 0; @e = 0
            @f = 0; @g = 0; @h = 0; @i = 0; @j = 1
          end
          def step(x)
            t = x * 2
            @h = t
            @i = t + 1
            @j = x % 7 == 6 ? "s#{x}" : t
            @g = [x]
            @h + @i
          end
          def sum = [@h, @i, @j, @g]
        end
        h = H.new
        out = []
        200.times { |i| out << h.step(i) }
        out << h.sum
        h.freeze
        out << (h.step(3) rescue $!.class)
        out << h.sum
        [out.size, out.first(3), out.last(3)]
        "#,
    );
}

// `@out << @color[px]` and `@bg.rotate!(8)` call out with their operands
// read from registers and not stored home; `x % 2^k` stays in a register.
// A frozen receiver still deopts and raises.
#[test]
fn array_append_and_rotate_from_registers() {
    run_test(
        r#"
        class Px
          def initialize
            @a = 0; @b = 0; @c = 0; @d = 0; @e = 0; @f = 0
            @out = []
            @bg = (1..16).to_a
            @color = (0..63).map { |i| i * 3 }
            @h = -20
          end
          def pixel
            px = @bg[@h % 8]
            @out << @color[px]
            @bg.rotate!(8) if @h % 16 == 0
            @bg.rotate! if @h % 32 == 3
            @h += 1
          end
          def run(n)
            n.times { pixel }
            [@out.sum, @out.size, @bg]
          end
          def freeze_out = @out.freeze
        end
        p1 = Px.new
        res = [p1.run(150)]
        p1.freeze_out
        res << (p1.run(1) rescue $!.class)
        res << (-40..40).map { |x| [x % 4, x % 1, x % 1024, x % 2147483648] }
        res
        "#,
    );
}

// `ary[i]` reads the Array and the index from the pool registers that
// cache them: in-range, negative (the second-chance path), out-of-range,
// a result that reuses the index's register, and a non-Integer index that
// deopts at the guard.
#[test]
fn array_index_from_pool_registers() {
    run_test(
        r#"
        class Ix
          def initialize
            @a = [10, 20, 30]
            @b = (0..40).to_a
          end
          def f(i)
            j = i * 2 - 7
            x = @a[j % 4]
            y = @b[j]
            z = @b[j + 100]
            w = @a[j]
            j = @b[j - 1]
            [x, y, z, w, j, @b[i.floor & 3], @a[1]]
          end
        end
        o = Ix.new
        r = (0..60).map { |i| o.f(i) }
        r << o.f(1.5)
        r << (o.f(nil) rescue $!.class)
        r
        "#,
    );
}

// A compare that ends a block reads its popped operands from their
// registers and stores them nowhere; the rarely taken side (left to the
// interpreter, then compiled) and a Float compare still see the right
// values.
#[test]
fn compare_branch_leaves_dead_operands_unstored() {
    run_test(
        r#"
        class Clk
          def initialize
            @a = 0; @b = 0; @c = 0; @d = 0; @e = 0; @f = 0
            @h = 0; @t = 1_000_000; @n = 0; @x = 0.5
          end
          def tick
            @h += 1
            @n += 1 if @t <= @h
            @n += 10 if @x * 2.0 > @h * 0.25
          end
          def run(k)
            k.times { tick }
            [@h, @n]
          end
          def lower(t) = @t = t
        end
        c = Clk.new
        r = [c.run(3000)]
        c.lower(2990)
        r << c.run(50)
        r << c.run(3000)
        r
        "#,
    );
}
