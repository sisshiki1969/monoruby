extern crate monoruby;
use monoruby::tests::*;

// JIT ivar stores and the generational-GC write barrier
// (`emit_write_barrier_rdi` / the shared `JitModule::write_barrier` stub).
//
// A store whose value the abstract state proves immediate (Fixnum, Symbol,
// nil, booleans) elides the barrier entirely; a possibly-heap value keeps
// the two fast tests plus a call into the shared out-of-line stub. These
// tests drive both shapes hot enough to JIT (methods, not top-level loops
// — the main script is never JIT-compiled), promote the parent object to
// the old generation with explicit `GC.start`s, and then verify the stored
// children survive another collection — i.e. the remembered set still
// learns about old-parent→young-child edges, and the elided-barrier stores
// really never needed one. Run under the `gc-stress` feature for the
// per-safepoint version of the same checks.

#[test]
fn setivar_immediate_elides_barrier() {
    // Fixnum / Symbol / nil / bool stores into an old-generation object:
    // the barrier is elided at compile time, which must be invisible to
    // the collector (immediates are not heap edges).
    run_test(
        r##"
        class P
          attr_reader :a, :b, :c, :d
          def fill(i)
            @a = i
            @b = :sym
            @c = nil
            @d = (i % 2 == 0)
          end
        end
        p = P.new
        GC.start
        GC.start   # promote p to the old generation
        i = 0
        while i < 200
          p.fill(i)
          i += 1
        end
        GC.start
        [p.a, p.b, p.c, p.d]
        "##,
    );
}

#[test]
fn setivar_heap_child_into_old_parent() {
    // Fresh (young) strings stored into an old-generation parent from
    // JIT-compiled code: the outlined write-barrier stub must record the
    // parent in the remembered set, or the next minor GC frees the
    // children while the parent still points at them.
    run_test(
        r##"
        class P
          attr_reader :a, :b
          def fill(i)
            @a = "s#{i}"
            @b = [i, i + 1]
          end
        end
        p = P.new
        GC.start
        GC.start   # promote p to the old generation
        i = 0
        while i < 200
          p.fill(i)
          i += 1
        end
        GC.start
        [p.a, p.b]
        "##,
    );
}

#[test]
fn setivar_attr_writer_barrier() {
    // The attr_writer inline path (`attr_writer`'s StoreIVarInline /
    // StoreIVarHeap) with both an immediate and a heap argument.
    run_test(
        r##"
        class P
          attr_accessor :x, :y
        end
        p = P.new
        GC.start
        GC.start
        i = 0
        while i < 200
          p.x = i          # immediate: barrier elided
          p.y = "v#{i}"    # heap child: barrier via the shared stub
          i += 1
        end
        GC.start
        [p.x, p.y]
        "##,
    );
}

#[test]
fn setivar_heap_table_stores() {
    // More ivars than the inline slots: the heap var-table store path
    // (StoreSelfIVarHeap / StoreIVarHeap) with mixed immediate and heap
    // values.
    run_test(
        r##"
        class P
          def fill(i)
            @a0 = i; @a1 = i; @a2 = i; @a3 = i
            @a4 = i; @a5 = i; @a6 = i; @a7 = i
            @a8 = "h#{i}"    # spilled to the heap table on object layout
            @a9 = :sym
          end
          def get = [@a0, @a5, @a7, @a8, @a9]
        end
        p = P.new
        GC.start
        GC.start
        i = 0
        while i < 200
          p.fill(i)
          i += 1
        end
        GC.start
        p.get
        "##,
    );
}

#[test]
fn setivar_unproven_value_keeps_barrier() {
    // A store site whose value class the state cannot prove (alternating
    // immediate / heap) must keep the runtime-tag-tested barrier.
    run_test(
        r##"
        class P
          attr_reader :v
          def put(x)
            @v = x
          end
        end
        p = P.new
        GC.start
        GC.start
        r = []
        i = 0
        while i < 200
          p.put(i.even? ? i : "s#{i}")
          i += 1
        end
        GC.start
        [p.v]
        "##,
    );
}

#[test]
fn setivar_frozen_check_folding() {
    // ④-b: only the first store of a straight-line run guards the frozen
    // bit; any instruction that can run Ruby code (here: a method call
    // that may `freeze` self) invalidates the proof, so the next store
    // guards again. Freezing self mid-method must raise exactly at the
    // first store after the freeze — the stores before it stick.
    run_test(
        r##"
        class P
          attr_reader :a, :b, :c
          def maybe_freeze(x)
            freeze if x
          end
          def fill(i, x)
            @a = i          # guards (run head)
            @b = i          # folded: nothing between can freeze self
            maybe_freeze(x) # call: proof dropped
            @c = i          # guards again; raises when x
          end
        end
        r = []
        25.times { p = P.new; p.fill(1, false); r << [p.a, p.b, p.c] }
        p = P.new
        begin
          p.fill(2, true)
        rescue FrozenError
          r << [:raised, p.a, p.b, p.c]
        end
        r.uniq
        "##,
    );
    // A frozen receiver must still raise on the *first* store of a folded
    // run (the fold never removes the leading guard).
    run_test(
        r##"
        class Q
          def fill(i)
            @a = i
            @b = i
          end
        end
        r = []
        25.times { r << Q.new.fill(3) }
        q = Q.new.freeze
        begin
          q.fill(4)
        rescue FrozenError
          r << :first_store_raises
        end
        r.uniq
        "##,
    );
}

#[test]
fn setivar_frozen_proof_across_blocks_and_calls() {
    // The proof that `self` is not frozen is carried across block
    // boundaries when every way in carries it, and to and from a
    // frameless callee on the same `self`. A `freeze` on any one way in,
    // or inside the callee, must still make the next store raise.
    run_test(
        r##"
        class P
          attr_reader :a, :b, :c, :d
          def merge(i, x)
            @a = i
            if x
              freeze
            else
              i += 1
            end
            @b = i          # one way in froze self: must guard
          end
          def merge_clean(i, x)
            @a = i
            v = x ? i + 1 : i + 2
            @b = v          # every way in proven: no guard needed
            @c = v + 1
          end
          def set_b(i) = (@b = i)
          def maybe_freeze(x) = (freeze if x)
          def hand_over(i, x)
            @a = i
            maybe_freeze(x)
            set_b(i)        # entered unproven: guards, raises
          end
          def set_c_then(x)
            @c = 1
            freeze if x
            nil
          end
          def hand_back(i, x)
            @a = i
            set_c_then(x)   # returns unproven
            @d = i          # must guard, raises
          end
          def through_loop(i, x)
            @a = i
            j = 0
            while j < 3
              freeze if x && j == 1
              j += 1
            end
            @b = j          # a loop head proves nothing
          end
        end
        r = []
        25.times do |k|
          p = P.new
          p.merge(k, false)
          p.merge_clean(k, k.odd?)
          p.hand_over(k, false)
          p.hand_back(k, false)
          p.through_loop(k, false)
          r << [p.a, p.b, p.c, p.d]
        end
        [:merge, :hand_over, :hand_back, :through_loop].each do |m|
          p = P.new
          begin
            p.send(m, 100, true)
            r << [m, :no_raise]
          rescue FrozenError
            r << [m, :raised, p.a, p.b, p.c, p.d]
          end
        end
        r
        "##,
    );
}

#[test]
fn setivar_float_value_keeps_barrier() {
    // Guarded::Float is not proof of an immediate: a non-flonum f64 boxes
    // to a heap Float RValue on the way into the ivar.
    run_test(
        r##"
        class P
          attr_reader :f
          def put(x)
            @f = x * 1.0e300   # exponent out of flonum range: heap Float
          end
        end
        p = P.new
        GC.start
        GC.start
        i = 0
        while i < 200
          p.put(i.to_f)
          i += 1
        end
        GC.start
        [p.f, p.f.class.to_s]
        "##,
    );
}

#[test]
fn setivar_frozen_fold_interleaved_arithmetic() {
    // ④-b extension: the unfrozen proof survives inline Integer/Float
    // arithmetic between the stores (pure fast paths, no Ruby dispatch),
    // so only the first store of the run guards. A `freeze` reached
    // through a call still invalidates it and raises at the next store.
    run_test(
        r##"
        class P
          attr_reader :a, :b, :c
          def fill(i)
            @a = i * 2
            @b = i + 1
            @c = i - 3
          end
          def maybe_freeze(x) = (freeze if x)
          def fill2(i, x)
            @a = i * 2
            maybe_freeze(x)
            @b = i + 1
          end
        end
        r = []
        25.times { p = P.new; p.fill(7); r << [p.a, p.b, p.c] }
        p = P.new
        begin
          p.fill2(5, true)
        rescue FrozenError
          r << [:raised, p.a, p.b]
        end
        r.uniq
        "##,
    );
}

#[test]
fn attr_writer_frozen_fold() {
    // ④-b extension: consecutive attr_writer calls on the same receiver
    // slot guard the frozen bit once; the fold must not survive a
    // receiver reassignment (the slot's proof dies with its old value),
    // so writing through a rebound name that now holds a frozen object
    // raises.
    run_test(
        r##"
        class P
          attr_accessor :x, :y, :z
        end
        def fill(o, i)
          o.x = i
          o.y = i + 1
          o.z = "s#{i}"     # heap value: barrier kept, fold still applies
          [o.x, o.y, o.z]
        end
        r = []
        25.times { r << fill(P.new, 4) }
        r.uniq
        "##,
    );
    run_test(
        r##"
        class P
          attr_accessor :x, :y
        end
        def swap_fill(o, f, i)
          o.x = i
          o = f          # reassignment kills o's proof
          o.y = i        # must guard again -> raises on the frozen f
        end
        r = []
        25.times { swap_fill(P.new, P.new, 1) }
        f = P.new.freeze
        begin
          swap_fill(P.new, f, 2)
        rescue FrozenError
          r << :raised
        end
        r.uniq
        "##,
    );
    // Mov transfers the proof: `t = o` after o's guard lets `t.y=` fold —
    // same object, still correct; and self-ivar stores share the same
    // proof set with attr_writer on the self slot.
    run_test(
        r##"
        class P
          attr_accessor :x, :y
          def fill_self(i)
            @x = i
            self.y = i + 1   # self slot already proven by the @x store
            [x, y]
          end
        end
        def alias_fill(o, i)
          o.x = i
          t = o
          t.y = i + 1
          [o.x, o.y]
        end
        r = []
        25.times do
          r << alias_fill(P.new, 3)
          r << P.new.fill_self(9)
        end
        r.uniq
        "##,
    );
}

#[test]
fn attr_writer_grows_heap_ivar_table() {
    // An inlined `attr_writer` onto a heap-spilled ivar (past the
    // `OBJECT_INLINE_IVAR` inline slots) of an object whose var-table is
    // still too short takes the cold `set_ivar` path. The objects are
    // built before `@a8` is first registered, so every one of them does.
    // aarch64 used to marshal the receiver into x0 before reading the
    // value out of x0 (`GP::Rax`), storing the receiver itself.
    run_test_once(
        r##"
        class C
          attr_accessor :a8
          def initialize
            @a1 = @a2 = @a3 = @a4 = @a5 = @a6 = @a7 = 0
          end
        end
        pool = Array.new(100) { C.new }
        C.new.a8 = 0
        def f(c, v)
          c.a8 = v
          c
        end
        pool.map { |c| f(c, "s").a8.class.to_s }.tally
        "##,
    );
}
