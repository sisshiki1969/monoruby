use crate::tests::*;

/// A JIT-compiled call of a variadic native (`BuiltinDef::rest`,
/// a C function of arity -1) whose arguments all fit the fixed slots
/// hands the callee no overflow Array, as the interpreter's binding
/// does: no allocation per call. Puma's `k.start_with?("HTTP_")` in a
/// `Hash#each` block was 26 Arrays per request.
#[test]
fn variadic_native_without_overflow_allocates_nothing() {
    let res = run_test_no_result_check(
        r#"# frozen_string_literal: true
            def f(s) = s.start_with?("ab")
            def g(a) = a.push(1)
            def h(s) = s.send(:start_with?, "x")
            a = []
            30.times { f("abc"); g(a); h("abc"); a.clear }
            x = GC.stat(:total_allocated_objects)
            100.times { f("abc"); g(a); h("abc"); a.clear }
            GC.stat(:total_allocated_objects) - x
            "#,
    );
    assert_eq!(res.try_fixnum(), Some(0));
}

/// The same calls, with no arguments, with the fixed slots filled and
/// with an overflow, give the interpreter's answers once compiled.
#[test]
fn variadic_native_arguments_under_jit() {
    run_test(
        r#"
            res = []
            p = proc { |*a| a.sum }
            o = Object.new
            30.times do |i|
              res << "abc".start_with? << "abc".start_with?("x", "a")
              res << [].push << [].push(1, 2, 3, 4, 5, 6, 7, 8)
              res << [].push(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, i)
              res << p.call << p.call(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, i)
              res << o.instance_exec(i) { |x| x } << 1.send(:+, i)
            end
            res
            "#,
    );
}

/// Source-routed forward of an elided rest into an *optional*-parameter callee:
/// the forwarded count is statically known per specialization, so the
/// fill layout (copied slots + None-filled optionals running their
/// defaults) is a compile-time constant. Cover under-, exactly-, and
/// Polymorphic-but-single-target call sites: every observed receiver
/// class re-resolves the name to one FuncId (`Kernel#is_a?` /
/// `Kernel#frozen?`), so the JIT emits a class-set membership guard
/// instead of a single-class guard that would deopt on 3 of every 4
/// receivers. Covers: the set guard's hit path for each member class,
/// a third class with a *different* resolution arriving after warmup
/// (must deopt and dispatch its override), and nil/bool members.
#[test]
fn polymorphic_same_target() {
    run_test(
        r#"
            def check(x) = x.is_a?(Integer)
            def fro(x) = x.frozen?
            vals = [[1, 2], nil, "s", { a: 1 }]
            res = []
            c = 0
            f = 0
            200.times do |i|
                c += 1 if check(vals[i % 4])
                f += 1 if fro(vals[i % 4])
            end
            res << c << f
            class WeirdIsA
              def is_a?(k) = "custom"
            end
            res << check(WeirdIsA.new)
            res << check(7) << check(nil) << check(false)
            res
            "#,
    );
}

/// A site whose receivers share one Ruby-defined target keeps the
/// single-class guard (the target is specialized for the hot class),
/// and once the PMC shows the other classes its miss is a generic send
/// rather than a deopt: the fast arm stays specialized, the other
/// subclasses — with their own ivar layouts — dispatch through the
/// target's wrapper. Also covers keyword arguments bound at run time,
/// and a redefinition after warmup.
#[test]
fn mono_guard_generic_residual() {
    run_test_once(
        r#"
            class Base; def val(a, b) = a + b + (@k ||= 1); end
            class S1 < Base; end
            class S2 < Base; def initialize = (@z = 3); end
            class S3 < Base; def initialize = (@y = 1; @z = 2; @k = 10); end
            def pr(o, i) = o.val(i, 2)
            class K1; def f(a, k: 1) = a + k; end
            class K2 < K1; end
            class K3 < K1; def initialize = (@q = 1); end
            def pk(o, i) = o.f(i, k: 3)
            objs = [S1.new, S1.new, S2.new, S1.new, S3.new]
            kobjs = [K1.new, K2.new, K1.new, K3.new]
            acc = 0
            2000.times do |i|
              acc += pr(objs[i % 5], i)
              acc += pk(kobjs[i % 4], i)
            end
            class S3; def val(a, b) = -1; end
            [acc, pr(S3.new, 1), pr(S2.new, 1), pk(K3.new, 1)]
            "#,
    );
}

/// A megamorphic site (a fifth distinct receiver class overflows the
/// 4-way PMC) takes the same-target set guard over the ways it *did*
/// observe; the unobserved classes deopt, which is what the ordinary
/// single-class guard did for all of them. Also exercises the PMC
/// overflow counter itself, and a float-typed branch behind a
/// polymorphic `nil?` (the receiver state stays unrefined after the set
/// guard, so the Float conversions downstream must still be correct).
#[test]
fn polymorphic_megamorphic_and_float() {
    run_test(
        r#"
            def check(x) = x.nil?
            def step_like(limit, by)
              acc = 0.0
              unless limit.nil?
                acc += limit * 2.0
              end
              unless by.nil?
                acc += by + 1.5
              end
              acc
            end
            vals = [[1, 2], nil, "s", { a: 1 }, :sym, 7, 2.5, false]
            c = 0
            r = 0.0
            200.times do |i|
              c += 1 if check(vals[i % 8])
              case i % 4
              when 0 then r += step_like(2.5, nil)
              when 1 then r += step_like(nil, 3.5)
              when 2 then r += step_like(1.5, 0.5)
              when 3 then r += step_like(nil, nil)
              end
            end
            [c, r]
            "#,
    );
}

/// A generator that reads only the receiver Value
/// keep firing behind the polymorphic class-set guard. Covers: `nil?` /
/// `frozen?` / `object_id` at a 4-class site (set guard + inline, the
/// receiver class statically unrefined), every representation arm of the
/// new `frozen?` predicate — packed values, heap Numerics (Bignum /
/// Rational / Complex, always frozen), a frozen string, a chilled string
/// literal (FROZEN bit clear → false), a mutable Array — and a receiver
/// class overriding `frozen?` after warmup, which must dispatch its
/// override (class-version bump + set-membership deopt).
/// `object_id` values differ from CRuby's, so only identity-stability
/// (`oid(v) == v.object_id`) is compared, never the raw id.
#[test]
fn polymorphic_classless_inline() {
    run_test(
        r#"
            def fro(x) = x.frozen?
            def oid(x) = x.object_id
            def nl(x) = x.nil?
            quad = [nil, "s", 1, [1]]
            q = []
            n = 0
            200.times do
              q = quad.map { |v| [fro(v), oid(v) == v.object_id] }
              n += quad.count { |v| nl(v) }
            end
            all = [1, :sym, nil, true, 10**30, 1r/3, 1+2i, "chilled", "frozen".freeze, [1]]
            res = all.map { |v| fro(v) }
            class FrozenLiar
              def frozen? = :nope
            end
            [q, n, res, fro(FrozenLiar.new)]
            "#,
    );
}

/// A megamorphic site whose observed receiver classes converge on one
/// builtin target takes the set guard over the ways the PMC kept; the
/// overflowed classes deopt. In one hot rotation: six classes that
/// converge on `Kernel#is_a?` (two of them answering `true`), one that
/// overrides the name — it must be kept out of the set and dispatch its
/// own body — and a rare receiver reached once every 131 iterations.
/// Then a set member gains an override after warmup, which the class
/// version guard must catch.
#[test]
fn polymorphic_megamorphic_same_target() {
    run_test(
        r#"
            class A; end
            class B; end
            class C; end
            class D; end
            class E; end
            class Own
              def is_a?(k) = :own
            end
            def check(x) = x.is_a?(Numeric)
            hot = [A.new, B.new, C.new, D.new, E.new, 1, 2.5, Own.new]
            t = 0
            o = 0
            n = 0
            400.times do |i|
              case check(hot[i % 8])
              when true then t += 1
              when :own then o += 1
              else n += 1
              end
              check(nil) if i % 131 == 0
            end
            res = [t, o, n]
            class C
              def is_a?(k) = :c
            end
            res << check(C.new) << check(A.new) << check(1) << check(nil)
            res
            "#,
    );
}

/// Redefining a **member of the class-set guard other than the compiled
/// receiver class** must invalidate the body. The set guard lets three
/// classes reach one cached target, so all three are recorded in the
/// inline cache map; recording only `recv_class` (as the set guard first
/// shipped) let `update_inline_cache` confirm the stale resolution and
/// stamp the new class version into a body that kept calling
/// `Kernel#is_a?` / `Kernel#frozen?`. Covers both the ordinary
/// set-guarded builtin call (`is_a?`) and the class-independent inline
/// generator that fires behind the same guard (`frozen?`).
#[test]
fn polymorphic_set_member_redefined() {
    run_test_once(
        r#"
            class A; end
            class B; end
            class C; end
            def check(x) = x.is_a?(Numeric)
            def fro(x) = x.frozen?
            hot = [A.new, B.new, C.new]
            300.times { |i| v = hot[i % 3]; check(v); fro(v) }
            class C
              def is_a?(k) = :c
              def frozen? = :cf
            end
            [check(A.new), check(C.new), fro(A.new), fro(C.new), C.new.is_a?(Numeric)]
            "#,
    );
}

/// The share threshold: a site dominated by two alternating classes
/// plus a handful of stragglers keeps the set to the dominant pair, and
/// the stragglers deopt. Only correctness is asserted here — the width
/// of the membership chain is not observable from Ruby — so this pins
/// that excluding a class from the set never changes its answer.
#[test]
fn polymorphic_rare_tail() {
    run_test(
        r#"
            class Tail1; end
            class Tail2; end
            class Tail3; end
            def probe(x) = x.is_a?(String)
            hot = ["a", :b]
            tail = [Tail1.new, Tail2.new, Tail3.new]
            t = 0
            300.times do |i|
              t += 1 if probe(hot[i % 2])
              probe(tail[i % 3]) if i % 89 == 0
            end
            [t, probe(Tail1.new), probe("z"), probe(:z), probe(nil)]
            "#,
    );
}

/// over-supplied optionals (the last vetoes the deferral and takes
/// the eager helper path, raising ArgumentError like CRuby), plus a
/// default expression with a side effect (must run only when the
/// slot is None-filled).
#[test]
fn forwarded_opt_callee() {
    run_test(
        r#"
            $effects = []
            def g(a = ($effects << :a; 1), b = ($effects << :b; 2)); [a, b]; end
            def f(...) = g(...)
            def strict(x, y = 9) = [x, y]
            def fs(...) = strict(...)
            res = []
            res << f
            res << f(10)
            res << f(10, 20)
            res << (begin; fs(1, 2, 3); rescue ArgumentError => e; e.message; end)
            res << fs(1)
            res << $effects.size
            res
            "#,
    );
}

/// Trivial-method (`ISeqHint`) fold through a `...` forward. The Ruby
/// `Class#new` reaches `initialize` via `o.__builtin_initialize__(...)`,
/// a forwarding call site `is_simple_call` always rejects — so the fold
/// applies only once the elided rest makes the forwarded argument shape
/// a compile-time constant. Covers what the fold must NOT swallow:
/// arity and keyword errors still raise, an impure default still runs,
/// and a real `initialize` still executes.
#[test]
fn trivial_initialize_folded() {
    run_test(
        r#"
            $effects = []
            class Fold
              def initialize(x); end
            end
            class FoldRest
              def initialize(*a); end
            end
            class FoldOpt
              def initialize(x, y = 1); end
            end
            class Impure
              def initialize(x = ($effects << :d; 1)); end
            end
            class Real
              def initialize(x); @x = x; end
              attr_reader :x
            end
            res = []
            r = []; 100.times {|i| r << Fold.new(i).class }; res << r.uniq
            r = []; 100.times {|i| r << FoldRest.new(i, i, i).class }; res << r.uniq
            r = []; 100.times {|i| r << FoldOpt.new(i).class }; res << r.uniq
            r = []; 100.times {|i| r << Impure.new.class }; res << r.uniq
            r = []; 100.times {|i| r << Real.new(i).x }; res << r.last
            res << (begin; Fold.new; rescue ArgumentError => e; e.class; end)
            res << (begin; Fold.new(1, 2); rescue ArgumentError => e; e.class; end)
            res << (begin; Fold.new(1, k: 2); rescue ArgumentError => e; e.class; end)
            res << Fold.new(1) { :blk }.class
            res << $effects.size
            res
            "#,
    );
}

/// Frame-free expansion of `def initialize(a, b) = (@a = a; @b = b)`:
/// the stores must land in the right slots for a plain construction, a
/// subclass (whose ivar table is its own), a body reached through
/// `send` (where `initialize`'s return value — the last RHS — is
/// actually observable), and values of every representation the store
/// has to box on the way in (nil, unboxed float, Bignum).
#[test]
fn frameless_ivar_stores() {
    run_test(
        r#"
            class V
              def initialize(x, y, z); @x = x; @y = y; @z = z; end
              attr_reader :x, :y, :z
            end
            class Sub < V; end
            # A subclass that assigns its own ivars first, so its slot
            # numbering diverges from the superclass's: the expansion must
            # resolve names against the *receiver's* class, not the one the
            # body was written in.
            class Skew < V
              def pre; @w = 0; @z = 0; @y = 0; @x = 0; end
            end
            Skew.allocate.pre
            res = []
            r = []; 100.times {|i| v = V.new(i, i * 2, i.to_f); r << [v.x, v.y, v.z] }
            res << r.last
            r = []; 100.times {|i| v = Sub.new(i, i, i); r << [v.class, v.x] }
            res << r.last
            r = []; 100.times {|i| v = Skew.new(i, i + 1, i + 2); r << [v.x, v.y, v.z] }
            res << r.last
            r = []; 100.times {|i| v = V.new(nil, 1.5, 2 ** 70); r << [v.x, v.y, v.z] }
            res << r.last
            # `initialize` returns its last assignment's RHS.
            r = []; 100.times {|i| o = V.allocate; r << o.send(:initialize, i, 2, 3) }
            res << r.last
            res << V.new(1, 2, 3).instance_variables
            res
            "#,
    );
}

/// What the expansion must NOT swallow. The frozen guard is hoisted
/// ahead of every store, so a frozen receiver has to raise
/// `FrozenError` with **nothing written** — the deopt hands the whole
/// call back to the interpreter. Arity still raises, a redefinition
/// still takes effect, and a body just past the inline-slot budget
/// (more than `OBJECT_INLINE_IVAR` ivars) still runs correctly through
/// the ordinary call.
#[test]
fn frameless_ivar_stores_declines() {
    run_test(
        r#"
            class V
              def initialize(x, y); @x = x; @y = y; end
              attr_reader :x, :y
            end
            class Wide
              def initialize(a, b, c, d, e, f, g, h)
                @a = a; @b = b; @c = c; @d = d; @e = e; @f = f; @g = g; @h = h
              end
              def all = [@a, @b, @c, @d, @e, @f, @g, @h]
            end
            res = []
            r = nil
            100.times do
              o = V.allocate.freeze
              begin
                o.send(:initialize, 1, 2)
              rescue => e
                r = [e.class, o.instance_variables]
              end
            end
            res << r
            r = []; 100.times {|i| r << Wide.new(1, 2, 3, 4, 5, 6, 7, i).all }
            res << r.last
            res << (begin; V.new(1); rescue ArgumentError => e; e.class; end)
            res << (begin; V.new(1, 2, 3); rescue ArgumentError => e; e.class; end)
            100.times { V.new(1, 2) }
            class V
              def initialize(x, y); @x = x + 100; @y = y; end
            end
            r = []; 100.times { r << V.new(1, 2).x }
            res << r.uniq
            res
            "#,
    );
}

/// The expansion is not about `initialize`: **any** method whose body
/// is just ivar stores qualifies, and on a direct call site the
/// arguments are the caller's own slots rather than a `...` forward's
/// deferred window. That also makes the return value — the last
/// assignment's RHS — routinely observable, which `Class#new` discards.
///
/// Alongside those, the four shapes that must fall through to the
/// ordinary call: a receiver whose layout has no inline ivar slots
/// (`Struct`), a body whose ivars land past the inline budget, a body
/// with a branch (the hoisted frozen guard needs every path to store),
/// and a body with no store at all.
#[test]
fn frameless_ivar_stores_direct_call() {
    run_test(
        r#"
            class C
              def set2(a, b); @a = a; @b = b; end
              def set1(x); @x = x; end
              def echo(x) = x
              def call_set(...) = set2(...)
              def maybe(a, b); @a = a if a; @b = b; end
              def pair = [@a, @b]
              attr_reader :x
            end
            # Six ivars already claim every inline slot, so this class's
            # `@a` / `@b` live in the heap table.
            class Heapy
              def pre; @p0 = 0; @p1 = 0; @p2 = 0; @p3 = 0; @p4 = 0; @p5 = 0; end
              def set2(a, b); @a = a; @b = b; end
              def pair = [@a, @b]
            end
            Heapy.new.pre
            S = Struct.new(:q) do
              def set2(a, b); @a = a; @b = b; end
              def pair = [@a, @b]
            end
            res = []
            c = C.new
            r = []; 100.times {|i| r << c.set2(i, i + 1) }; res << [r.last, c.pair]
            r = []; 100.times {|i| r << c.set1(i.to_f) };   res << [r.last, c.x]
            r = []; 100.times {|i| r << c.echo(i) };        res << r.last
            # Through a `...` trampoline, where the result *is* read.
            r = []; 100.times {|i| r << c.call_set(i, i * 2) }; res << [r.last, c.pair]
            h = Heapy.new
            r = []; 100.times {|i| r << h.set2(i, i + 1) }; res << [r.last, h.pair]
            s = S.new(0)
            r = []; 100.times {|i| r << s.set2(i, i + 1) }; res << [r.last, s.pair]
            r = []; 100.times {|i| r << c.maybe(nil, i) }; res << [r.last, c.pair]
            r = []; 100.times {|i| r << c.maybe(i, i) };   res << [r.last, c.pair]
            d = C.new.freeze
            res << (begin; d.set2(1, 2); rescue => e; [e.class, d.pair]; end)
            res
            "#,
    );
}

/// The same fold on a plain `def f(...) = g(...)` trampoline (not just
/// the `Class#new` shape), and the invalidation path: once a folded
/// callee is redefined with a body that has a side effect, the compiled
/// caller must stop folding and run it.
#[test]
fn trivial_forwarded_fold_and_redefine() {
    run_test(
        r#"
            $log = []
            def g(x) = 42
            def f(...) = g(...)
            res = []
            r = []; 100.times {|i| r << f(i) }; res << r.uniq
            class Re
              def initialize(x); end
            end
            100.times {|i| Re.new(i) }
            class Re
              def initialize(x); $log << x; end
            end
            Re.new(7)
            res << $log
            res
            "#,
    );
}

/// A JIT-specialized construction with an elided rest that deopts
/// mid-run. The Ruby `Class#new` trampoline takes `Foo.new`'s `...` rest
/// over as an elided object (`VirtualSrc::CallerSlots`), so the
/// forwarded ctor args are source-routed straight from the caller frame
/// and no rest array is built on the fast path. A class-version bump then
/// invalidates the compiled construction, so the interpreter resumes
/// inside `new` and must rebuild the forwarded `...` array via the
/// side-exit materialize (`gen_virtual_materialize` /
/// `a64_gen_virtual_materialize`). Exercises both the source-routing
/// and the deopt materialization on both backends; the ctor takes both
/// req-only and optional shapes.
#[test]
fn deferred_construction_deopt() {
    run_test(
        r#"
            class Foo
              def initialize(a, b, c); @a = a; @b = b; @c = c; end
              attr_reader :a, :b, :c
            end
            class Bar
              def initialize(a, b = 10, c = 100); @a = a; @b = b; @c = c; end
              attr_reader :a, :b, :c
            end
            def mk_foo(i); Foo.new(i, i * 2, i * 3); end
            def mk_bar1(i); Bar.new(i); end
            def mk_bar2(i); Bar.new(i, i + 1); end
            res = 0
            i = 0
            while i < 300
              f = mk_foo(i)
              res += f.a + f.b + f.c
              b1 = mk_bar1(i)
              b2 = mk_bar2(i)
              res += b1.a + b1.b + b1.c + b2.b + b2.c
              # bump the class version mid-run -> deopt the compiled ctors
              Foo.class_eval { def extra; 1; end } if i == 150
              Bar.class_eval { def extra; 1; end } if i == 175
              i += 1
            end
            res
            "#,
    );
}

/// Source-routed forward of an elided rest into a `*rest` / bare-`**kwrest`
/// callee: the rest `Array` is built directly from the caller's
/// slots (single `create_array`, no intermediate) and the kwrest
/// slot is nil-initialized. Cover empty/short/long binds, leading
/// args, opt+rest mixes, arity errors, and the freshness of the
/// built Array (mutating one result must not affect another call).
#[test]
fn forwarded_rest_callee() {
    run_test(
        r#"
            def r0(*a) = [:r0, a]
            def r1(x, *a) = [:r1, x, a]
            def ro(x, y = :dy, *a) = [:ro, x, y, a]
            def rk(*a, **k) = [:rk, a, k]
            def f0(...) = r0(...)
            def f1(...) = r1(...)
            def fo(...) = ro(...)
            def fk(...) = rk(...)
            def lead(x, ...) = ro(x, ...)
            def cap(*a) = a
            def fc(...) = cap(...)
            res = []
            res << f0() << f0(1, 2, 3)
            res << f1(1) << f1(1, 2, 3)
            res << fo(1) << fo(1, 2) << fo(1, 2, 3, 4)
            res << fk() << fk(1, 2)
            res << lead(:L) << lead(:L, 1, 2, 3)
            res << (begin; f1(); rescue ArgumentError => e; e.message; end)
            x = fc(1, 2); y = fc(1, 2); x << 3
            res << x << y
            res
            "#,
    );
}

/// The motivating shape: Struct construction through the Ruby
/// `Class#new` — `Struct#initialize` is a rest + kwrest native.
#[test]
fn forwarded_struct_rest_native() {
    run_test_with_prelude(
        r#"
            res = []
            100.times { res = [S.new(1, 2).to_a, S.new(1).to_a, K.new(x: 5).x] }
            res << (begin; S.new(1, 2, 3); rescue ArgumentError => e; e.message; end)
            res
            "#,
        r#"
            S = Struct.new(:a, :b)
            K = Struct.new(:x, keyword_init: true)
            "#,
    );
}

/// Regression test: a specialized (inlined-compiled) callee that
/// captures its own frame (`Proc.new` with a literal block) while the
/// call site passes a block literal. Materializing the escaped block
/// handler promotes the *caller's* frame to the heap mid-call
/// (`materialize_escaped_block_handlers`), so the caller's result
/// store must go via the LFP — an rbp-relative store lands on the
/// abandoned stack frame and the result reads back as nil after the
/// capture deopt. This is the `Timeout.timeout` shape: its `perform`
/// proc's non-local `return yield(sec)` silently became nil once the
/// caller was JIT-compiled, so `Net::HTTP#connect` saw a nil socket.
#[test]
fn specialized_call_result_survives_transitive_capture() {
    run_test(
        r#"
            def tmo(klass)
              perform = Proc.new do
                begin
                  return :tok
                ensure
                  @x = 1
                end
              end
              if klass
                perform.call
              else
                dummy(&perform)
              end
            end
            res = []
            50.times { |n| res << (tmo(RuntimeError) { :blk }) }
            res
            "#,
    );
}

/// Regression test for issue #405. After JIT compilation of a block
/// passed to `Array#map`, calls inside the block that raise and are
/// caught by an inner `rescue` used to silently take the happy path's
/// return value: the abstract interpreter never visited the rescue BB
/// (no incoming edge), so the block's return state collapsed to
/// `Const(<happy-path literal>)`, which `def_rax2acc_return` then wrote
/// directly into the destination slot — discarding the actual `rax`
/// produced by the rescue path.
///
/// Each subtest below exercises a different "happy path" return shape
/// (literal symbol, `nil`, different class) and confirms the rescue
/// path's value reaches the caller after the JIT compiles the block.
#[test]
fn rescue_inside_map_block_returns_rescue_value() {
    run_test(
        r#"
            def boom; raise "no"; end
            def test; [1].map { begin; boom; :no_rescue; rescue; :rescued; end }; end
            30.times { test }
            test
            "#,
    );
}

#[test]
fn rescue_inside_map_block_with_nil_happy_path() {
    run_test(
        r#"
            def boom; raise "no"; end
            def test; [1].map { begin; boom; nil; rescue; :rescued; end }; end
            30.times { test }
            test
            "#,
    );
}

#[test]
fn rescue_inside_map_block_different_classes() {
    // Happy path returns Symbol; rescue returns String. The pre-fix
    // bug also baked in the Symbol's class, so even with a Value
    // fallback we want to confirm the actual rescue String comes back.
    run_test(
        r#"
            def boom; raise "no"; end
            def test; [1].map { begin; boom; :sym_path; rescue; "string_path"; end }; end
            30.times { test }
            test
            "#,
    );
}

#[test]
fn rescue_inside_select_block_uses_rescue_value() {
    // `select` keeps elements whose block returns truthy. Pre-fix the
    // baked-in `true` from the happy path made `select` keep the
    // element even though the rescue returned `false`.
    run_test(
        r#"
            def boom; raise "no"; end
            def test; [1].select { begin; boom; true; rescue; false; end }; end
            30.times { test }
            test
            "#,
    );
}

#[test]
fn rescue_inside_map_block_typeerror_dispatch() {
    // The original surfacing case from PR #404: dispatching multiple
    // values into a builtin that may raise TypeError, and rescuing the
    // TypeError inside the .map block.
    run_test(
        r#"
            def t(x)
              [x].map do |v|
                begin
                  Signal.signame(v)
                  :ok
                rescue TypeError
                  :typeerr
                end
              end
            end
            30.times { t("hello"); t(:HUP); t(nil); t(0) }
            [t("hello"), t(:HUP), t(nil), t(0)]
            "#,
    );
}

/// The leaf idiom as frameless callees: a counter, a reader,
/// arithmetic on an ivar and on a parameter, and a plain writer. Every
/// one of these runs in the caller with no frame, so the results have to match the
/// interpreter exactly — including the values the guards send back to
/// it.
#[test]
fn frameless_leaf_bodies() {
    run_test(
        r#"
            class L
              def initialize; @n = 0; @a = 3; @s = "x"; end
              def inc; @n += 1; end
              def dec; @n -= 2; end
              def dbl; @a * 2; end
              def add(x); @a + x; end
              def chain(x); @a + x * 1; end
              def get; @a; end
              def obj; @s; end
              def set(x); @a = x; end
            end
            l = L.new
            res = []
            60.times { l.inc }
            60.times { l.dec }
            res << l.inc << l.dbl << l.add(4) << l.chain(2) << l.get << l.obj
            res << l.set(9) << l.get << l.dbl
            res
            "#,
    );
}

/// The guards the expansion hoists must send control back to the call
/// instruction, where the interpreter performs the real call. Each case
/// below makes one of them fire after the site is hot: a non-fixnum
/// ivar, a non-fixnum argument, a fixnum overflow into Bignum, and a
/// frozen receiver (which must raise `FrozenError` from a real frame).
#[test]
fn frameless_leaf_bodies_deopt() {
    run_test(
        r#"
            class L
              def initialize(n, a); @n = n; @a = a; end
              def inc; @n += 1; end
              def add(x); @a + x; end
              attr_reader :n, :a
            end
            res = []
            l = L.new(0, 1)
            100.times { l.inc; l.add(1) }
            # the ivar stops being a fixnum
            f = L.new(1.5, 1)
            res << (begin; f.inc; rescue => e; e.class; end) << f.n
            # the argument stops being a fixnum
            res << l.add(2.5) << (begin; l.add("s"); rescue TypeError => e; e.class; end)
            # overflow out of the fixnum range
            b = L.new(4611686018427387903, 1)
            res << b.inc << b.n.class
            # a frozen receiver must raise, from a real frame
            fr = L.new(1, 1).freeze
            res << (begin; fr.inc; rescue FrozenError => e; e.class; end) << fr.n
            res
            "#,
    );
}

/// Shapes the recogniser must decline, each for its own reason: a
/// conditional store (a guard would have to prove something about a
/// path that stores nothing), a body that calls, one that stores twice,
/// one whose store is not last, a `%` (`BinOpK::Rem` has no register
/// form to lower to), and a body reading a second object's ivar. Then
/// a guard after an effect, and the two declines that depend on the
/// *receiver* rather than the body: a class whose instances have no
/// inline ivar slots, and an ivar with no `IvarId` to resolve.
#[test]
fn frameless_leaf_bodies_decline() {
    run_test(
        r#"
            class D
              def initialize; @n = 5; @m = 5; end
              def cond(x); @n = x if x > 0; @n; end
              def calls; helper + @n; end
              def helper; 1; end
              def two; @n += 1; @m += 1; end
              def early; @n = 1; @m + 1; end
              def rem(x); @n % x; end
              def other(o); @n + o.n; end
              # A guard *after* an effect: `@n` is already written when the
              # `+` overflow check could fire, so that exit could no longer
              # hand the whole call back.
              def late(x); @n = x; @m = x + 1; end
              attr_reader :n, :m
            end
            d = D.new
            res = []
            100.times { d.cond(1); d.calls; d.two; d.early; d.rem(3); d.other(d); d.late(2) }
            res << d.cond(-1) << d.cond(3) << d.calls << d.two << d.early
            res << d.rem(4) << d.other(d) << d.late(5) << d.n << d.m

            # A receiver whose instances are not plain objects has no inline
            # ivar slots to read at a fixed offset.
            class S < String
              def initialize(x); super(x); @n = 5; end
              def inc; @n += 1; end
            end
            s = S.new("x")
            100.times { s.inc }
            res << s.inc << s

            # An ivar no instance of the class was ever assigned has no
            # `IvarId` to resolve, so the body cannot be expanded against it.
            class U
              def initialize; @a = 1; end
              def unset; @never; end
              def bump; @never2 = (@a += 1); end
            end
            u = U.new
            100.times { u.unset; u.bump }
            res << u.unset << u.bump << u.instance_variables
            res
            "#,
    );
}

/// A zero divisor is a guard like any other: it exits to the call
/// instruction, and the interpreter performs the whole call — so the
/// `ZeroDivisionError` is raised from the frame it builds, and carries
/// that frame's backtrace.
///
/// The deopt fabricates neither a frame nor a position: it restores the
/// caller at the call instruction and hands the call back, so the
/// frames and the lines within them are the ones the unexpanded path
/// produces. That is what is asserted — every frame, with its line as
/// an offset from a `__LINE__` marker so the comparison does not depend
/// on where the harness places the snippet — for a plain call, a call
/// inside a block, and a call under a JIT-compiled loop. `Integer#/` is
/// dropped because CRuby lists that builtin frame and monoruby reports
/// no builtin frame at all, expanded or not.
#[test]
fn frameless_leaf_bodies_divide() {
    run_test(
        r#"
            BASE = __LINE__
            class Q
              def initialize(n); @n = n; end
              def div(x)
                @n / x
              end
              def half; @n / 2; end
              # The store is after the division, so a zero divisor must
              # leave it undone — that is what lets the exit hand the whole
              # call back.
              def store_after(x); @m = @n / x; end
              attr_reader :m
            end
            def in_block(q, d)
              [d].each { |v| q.div(v) }
            end
            def in_loop(q, d)
              i = 0
              i += 1 while i < 200
              q.div(d)
            end
            def trace(e)
              e.backtrace.reject { |l| l.include?("Integer#/") }.map { |l|
                l =~ /:(\d+):in (.+)/ ? [$1.to_i - BASE, $2] : l
              }
            end
            q = Q.new(100)
            res = []
            200.times { q.div(3); q.half; in_block(q, 3); in_loop(q, 3) }
            res << q.div(3) << q.div(7) << q.half
            # floor division, not truncation
            res << Q.new(-7).div(2) << Q.new(7).div(-2)
            e = (begin; q.div(0); rescue ZeroDivisionError => x; x; end)
            res << e.class << e.message << trace(e)
            # `Array#each` is a C frame in CRuby and Ruby-level in monoruby,
            # so the block case compares only the frames below it.
            e = (begin; in_block(q, 0); rescue ZeroDivisionError => x; x; end)
            res << trace(e).first(2)
            e = (begin; in_loop(q, 0); rescue ZeroDivisionError => x; x; end)
            res << trace(e)
            200.times { q.store_after(4) }
            before = q.m
            e = (begin; q.store_after(0); rescue ZeroDivisionError => x; x; end)
            res << trace(e) << before << q.m << (q.m == before)
            res
            "#,
    );
}

/// Several effects in one body. The rule is that no *guard* may follow
/// an effect, not that there be only one effect, so `@n = 1; @m = 2`
/// expands: one hoisted frozen guard covers both stores, since nothing
/// between them can call out and freeze the receiver.
///
/// Covered alongside it: the write barrier, which a guarded arithmetic
/// result or a fixnum literal does not need but a bare parameter does —
/// so a store of a heap object has to keep the receiver's card marked,
/// which the young-object collection at the end checks.
#[test]
fn frameless_leaf_bodies_multi_store() {
    run_test(
        r#"
            class M
              def initialize; @a = 0; @b = 0; @c = 0; end
              def two;   @a = 1; @b = 2; end
              def reset; @a = 0; @b = 0; @c = 0; end
              def calc(x); @a = x * 2; @b = @a; end
              def objs(x); @a = x; @b = x; end
              attr_reader :a, :b, :c
            end
            m = M.new
            res = []
            300.times { m.two; m.reset; m.calc(3); m.objs("s") }
            res << m.two << [m.a, m.b]
            res << m.reset << [m.a, m.b, m.c]
            res << m.calc(4) << [m.a, m.b]
            # a heap object through the same path: the store needs the write
            # barrier, so force a collection and read it back
            res << m.objs([1, 2]) << [m.a, m.b]
            GC.start
            res << [m.a, m.b]
            # a frozen receiver still raises, from a real frame, and with
            # neither store performed
            f = M.new.freeze
            res << (begin; f.two; rescue FrozenError => e; e.class; end) << [f.a, f.b]
            res
            "#,
    );
}

/// The expansion is all-fixnum — it guards both operands as `Integer`
/// and lowers to the integer register forms — so it must only be taken
/// where the VM has actually seen fixnums. Float-ivar bodies are the
/// counter-case, and they are everywhere in numeric code: expanding
/// `def scaled = @x * 2` on a `Float` `@x` answers correctly (the guard
/// exits and the interpreter performs the call) but exits on *every*
/// execution, which is strictly worse than the specialized call it
/// replaced. Measured on a tight loop, gating on the inline cache is
/// worth ~2x on these bodies.
///
/// This test pins the answers; what it cannot pin is the absence of the
/// exit, so the shapes are listed here to keep them exercised.
#[test]
fn frameless_leaf_bodies_float_ivars() {
    run_test(
        r#"
            class F
              def initialize(x, y); @x = x; @y = y; end
              def scaled; @x * 2; end
              def sum;    @x + @y; end
              def gt;     @x > 1.0; end
              def bump;   @x += 1; end
              attr_reader :x
            end
            f = F.new(1.5, 2.5)
            res = []
            300.times { f.scaled; f.sum; f.gt; f.bump }
            res << f.scaled << f.sum << f.gt << f.bump << f.x
            # the same bodies on Integer receivers still answer correctly
            i = F.new(3, 4)
            300.times { i.scaled; i.sum; i.gt; i.bump }
            res << i.scaled << i.sum << i.gt << i.bump << i.x
            # and a body the VM saw on both is polymorphic, so neither
            # expansion is taken
            m = [F.new(1.5, 2.5), F.new(3, 4)]
            300.times { m.each { |o| o.sum } }
            res << m.map { |o| o.sum }
            res
            "#,
    );
}

/// Comparisons: the accumulator becomes a bool, so the expansion has to
/// step it out of rax first (the lowering zeroes rax before reading its
/// operands). All seven `CmpKind`s, on an ivar and on a parameter, plus
/// the guard firing on a non-fixnum operand.
#[test]
fn frameless_leaf_bodies_compare() {
    run_test(
        r#"
            class P
              def initialize(n); @n = n; end
              def pos;    @n > 0; end
              def gt(x);  @n > x; end
              def ge(x);  @n >= x; end
              def lt(x);  @n < x; end
              def le(x);  @n <= x; end
              def eq(x);  @n == x; end
              def ne(x);  @n != x; end
              def scaled_gt(x); @n * 2 > x; end
            end
            p5 = P.new(5)
            res = []
            300.times { p5.pos; p5.gt(1); p5.ge(5); p5.lt(9); p5.le(5); p5.eq(5); p5.ne(1); p5.scaled_gt(3) }
            res << p5.pos << P.new(-1).pos << P.new(0).pos
            res << p5.gt(4) << p5.gt(5) << p5.ge(5) << p5.ge(6)
            res << p5.lt(6) << p5.lt(5) << p5.le(5) << p5.le(4)
            res << p5.eq(5) << p5.eq(6) << p5.ne(5) << p5.ne(6)
            res << p5.scaled_gt(9) << p5.scaled_gt(10)
            # the guards fire: a non-fixnum ivar, and a non-fixnum argument
            res << P.new(1.5).pos << p5.gt(4.5) << p5.eq("5")
            res << (begin; p5.gt("x"); rescue ArgumentError, TypeError => e; e.class; end)
            res
            "#,
    );
}

/// The expansion emits the arithmetic and the comparison as machine
/// instructions with no runtime check, which Ruby licenses only while
/// the operator is still the built-in one. Redefining it has to take
/// the licence back.
///
/// A side exit cannot do that on its own: the class-version guard every
/// definition bumps does fire, but the body then *recompiles* and emits
/// the same unconditional fast path, so the answer goes stale again on
/// the next entry. The observable shape is a redefinition that appears
/// to take and then stops: 500 calls after `Integer#*` is redefined
/// answered `[:redefined_mul, 6]` — the compiled body drifting back to
/// the machine multiply — where CRuby answers `[:redefined_mul]`.
///
/// So the expansion takes `basic_op_assumable` before emitting and
/// records the dependency after, which is what makes `set_bop_redefine`
/// evict it.
#[test]
fn frameless_leaf_bodies_bop_redefine() {
    run_test_once(
        r#"
            class C
              def initialize; @a = 3; @n = 1; end
              def dbl; @a * 2; end
              def add; @a + 1; end
              def eq;  @n == 1; end
            end
            # The loop keeps the caller compiled across the redefinition, so
            # the expansion is re-entered rather than left behind at the
            # first deopt. `<` and `+=` drive the loop, so the body uses `*`
            # and `==`, which the redefinition below can take without
            # breaking the loop itself.
            def run(c, n)
              out = []
              i = 0
              while i < n
                out << [c.dbl, c.eq]
                i += 1
              end
              out.uniq
            end
            c = C.new
            run(c, 500)
            res = [run(c, 50)]
            class Integer
              def *(o); :redefined_mul; end
              def ==(o); :redefined_eq; end
            end
            res << run(c, 500)
            res
            "#,
    );
}

/// A constant operand. `def size = @size / PAGE_SIZE` is the shape that
/// motivates it: without the constant the recogniser turned away every
/// leaf body that names one, which is most of the ones worth expanding.
///
/// The value is the callee's inline cache, so it is folded into the
/// caller exactly as a `LoadConst` in the caller's own frame would be —
/// same fixnum-only test, same version guard, same salvage record.
#[test]
fn frameless_leaf_bodies_const() {
    run_test(
        r#"
            module M
              N = 7
            end
            class C
              K = 10
              S = "abc"
              F = 2.5
              def initialize; @n = 100; end
              def div_k; @n / K; end
              def sum(x); @n + K + x; end
              def just_k; K; end
              def gt_k; @n > K; end
              def store_k; @m = @n * K; end
              # Declined, each for its own reason: a non-fixnum constant
              # cannot be baked into the caller (no GC root, and the
              # arithmetic is fixnum-only), and a constant reached through a
              # runtime base needs a guard on the callee's own slot.
              def flt; @n + F; end
              def str_size; @n / S.size; end
              def based(m); @n / m::N; end
              # A prefix qualifier is not a runtime base: it resolves at
              # compile time and its names go into the salvage record, so
              # this one is folded like any other.
              def prefixed; @n / M::N; end
              attr_reader :m
            end
            c = C.new
            300.times { c.div_k; c.sum(1); c.just_k; c.gt_k; c.store_k;
                        c.flt; c.str_size; c.based(M); c.prefixed }
            [c.div_k, c.sum(5), c.just_k, c.gt_k, c.store_k, c.m,
             c.flt, c.str_size, c.based(M), c.prefixed]
            "#,
    );
}

/// The folded value is only right at the const version it was resolved
/// at. The body cannot redefine a constant itself — it contains no call
/// — but anything else in the program can, between the caller's
/// compilation and a later execution of it, and the caller then holds a
/// stale immediate in its instruction stream. So the expansion emits
/// the same `GuardConstVersion` a `LoadConst` in the caller's frame
/// would, and records the fold for salvage.
///
/// `loop_div` is compiled on its first call, with `K` folded in as 10;
/// every later call must see the current `K`. Dropping the guard makes
/// the second and third rows below keep answering 10.
#[test]
fn frameless_leaf_bodies_const_redefine() {
    run_test_once(
        r#"
            class C
              K = 10
              def initialize; @n = 100; end
              def div_k; @n / K; end
            end
            def loop_div(c, n)
              r = 0
              i = 0
              while i < n
                r = c.div_k
                i += 1
              end
              r
            end
            c = C.new
            res = [loop_div(c, 500)]
            C.send(:remove_const, :K); C.const_set(:K, 4)
            res << loop_div(c, 500)
            # A constant that stops being a fixnum has to leave the fold
            # behind entirely, not just re-fold: the recompiled body
            # declines and the ordinary call runs.
            C.send(:remove_const, :K); C.const_set(:K, 2.5)
            res << loop_div(c, 500)
            C.send(:remove_const, :K); C.const_set(:K, 20)
            res << loop_div(c, 500)
            res
            "#,
    );
}

/// Equality on the immediates. Both backends compare with a plain
/// register compare, which for `==` / `!=` is bit equality — and bit
/// equality *is* equality for a `Symbol`, `nil`, `true` or `false`, not
/// only for a fixnum. The motivating shape is graphql's parser:
///
/// ```ruby
/// def at?(expected_token_name)
///   @token_name == expected_token_name
/// end
/// ```
///
/// — 74 call sites on the hot path of every parse, which an
/// `Integer`-only gate turned away.
///
/// Ordering reads the same bits as a signed number, which is only right
/// for a tagged fixnum (`Symbol#<` compares the names through
/// `Comparable`), so the non-fixnum classes are admitted for equality
/// alone — `sym_lt` below is the case that must still go through a real
/// call, and it is checked against a receiver whose answer the bit
/// ordering would get wrong.
#[test]
fn frameless_leaf_bodies_immediate_eq() {
    run_test(
        r#"
            class P
              def initialize(t); @t = t; end
              def at?(x);   @t == x; end
              def not?(x);  @t != x; end
              def teq?(x);  @t === x; end
              def is_nil;   @t == nil; end
              def is_true;  @t == true; end
              def is_false; @t == false; end
              def sym_lt(x); @t < x; end
            end
            res = []
            sym = P.new(:ident)
            400.times { sym.at?(:ident); sym.not?(:other); sym.teq?(:ident); sym.is_nil }
            res << sym.at?(:ident) << sym.at?(:other)
            res << sym.not?(:other) << sym.not?(:ident)
            res << sym.teq?(:ident) << sym.teq?(:other)
            res << sym.is_nil << sym.is_true << sym.is_false
            # a Symbol the bit ordering would order the other way round:
            # :a < :b by name, but their ids run the other direction only
            # by accident, so this pins the answer rather than the reason
            res << P.new(:a).sym_lt(:b) << P.new(:b).sym_lt(:a)

            nl = P.new(nil);   400.times { nl.is_nil };   res << nl.is_nil << nl.at?(nil)
            tr = P.new(true);  400.times { tr.is_true };  res << tr.is_true << tr.is_false
            fa = P.new(false); 400.times { fa.is_false }; res << fa.is_false << fa.is_true
            # the guard fires: a receiver whose ivar is not the observed class
            st = P.new("s"); res << st.at?("s") << st.at?(:s)
            res << P.new(1).at?(1) << P.new(1).at?(:one)
            res
            "#,
    );
}

/// The expansion resolves ivar names against the *receiver's* class, so
/// a subclass whose slot numbering diverges must still land in the
/// right slot — and a subclass that redefines the method must not be
/// expanded with the parent's body.
#[test]
fn frameless_leaf_bodies_subclass() {
    run_test(
        r#"
            class P
              def initialize; @n = 1; end
              def inc; @n += 1; end
              attr_reader :n
            end
            class Skew < P
              def initialize; @z = 100; @n = 1; end
              attr_reader :z
            end
            class Over < P
              def inc; @n += 10; end
            end
            res = []
            objs = [P.new, Skew.new, Over.new]
            100.times { objs.each { |o| o.inc } }
            res << objs.map { |o| o.n } << Skew.new.z
            res
            "#,
    );
}

/// An `Array#[]` read with an Integer index is pure, so it leaves the
/// callee side-effect free and a guard after it (here the ivar store's
/// frozen guard) can still redo the whole call: a body that reads a
/// table and stores the element is frameless. The edges: an index out
/// of range or negative, a heap (spilled) Array, the table becoming a
/// Hash (class guard), a frozen receiver (`FrozenError` with nothing
/// written), and `Array#[]` redefined.
#[test]
fn frameless_array_index_then_store() {
    run_test_once(
        r#"
            class T
              def initialize(lut); @on = true; @lut = lut; @out = nil; end
              def fetch(i)
                return unless @on
                @out = @lut[i]
              end
              def fetch2(i)
                @out = [@lut[i & 7], @lut[-1 - (i & 3)]]
              end
              attr_accessor :out, :on, :lut
              def run(n)
                r = []
                n.times { |i| fetch(i % 12 - 2); r << @out; r << fetch2(i) }
                r
              end
            end
            res = []
            t = T.new([10, 20, 30, 40, 50, 60, 70, 80])
            res << t.run(50).last(6)
            t.lut = [1, 2, 3]
            res << t.run(50).last(6)
            t.lut = [1, 2, 3, 4, 5]
            res << t.run(50).last(6)
            t.lut = { 1 => :a, 3 => :b, 7 => :c, -1 => :d }
            res << (begin; t.run(50).last(6); rescue => e; e.class; end)
            t.lut = (0..20).to_a
            t.on = false
            res << t.run(50).last(6)
            t.on = true
            f = T.new([5, 6, 7, 8, 9, 10, 11, 12]).freeze
            res << (begin; f.fetch(1); rescue => e; [e.class, f.out]; end)
            class Array
              def [](i) = :redefined
            end
            res << (begin; t.run(20).last(4); rescue => e; e.class; end)
            res
            "#,
    );
}

/// A method call site's inline cache tags a heap Integer apart from the
/// fixnums (`BIGNUM_CLASS`), so a receiver that changes representation is
/// a class change: a fixnum-compiled site heals into an arm per
/// representation, a Bignum-compiled one guards "heap Integer" and calls
/// the builtin. Pins the answers through every transition, for builtins
/// with an inline generator (`succ`, `to_f`), without one (`bit_length`,
/// `even?`), explicit operator sends, a Ruby method on Integer, a refined
/// method, and Kernel methods shared with other classes.
#[test]
fn method_call_receiver_changes_representation() {
    run_test(
        r#"
            big = 1 << 70
            class Integer
              def twice = self * 2
            end
            module BigRefine
              refine Integer do
                def hello = "hi#{self}"
              end
            end
            using BigRefine
            def s(x) = x.succ
            def f(x) = x.to_f
            def p1(x) = x.+(1)
            def bl(x) = x.bit_length
            def ev(x) = x.even?
            def tw(x) = x.twice
            def he(x) = x.hello
            def ni(x) = x.nil?
            def fr(x) = x.frozen?
            def all(x) = [s(x), f(x), p1(x), bl(x), ev(x), tw(x), he(x), ni(x), fr(x)]
            res = []
            30.times { |i| res << all(i) }
            30.times { |i| res << all(big + i) }
            30.times { |i| res << all(i.odd? ? big + i : i) }
            30.times { |i| v = [i, big + i, nil, 1.5][i % 4]; res << ni(v) << fr(v) }
            30.times { |i| res << all(i * 3) }
            res
            "#,
    );
}

/// A site that saw only Bignums compiles a guard for the tag, which a
/// fixnum fails: it must recompile into the two-arm form rather than
/// read the fixnum as a heap Integer. `super` and `method_missing` on a
/// Bignum receiver resolve through `Integer`, and an index site profiled
/// on Bignums does not reach the fixnum `Integer#[]` generator.
#[test]
fn bignum_compiled_site_meets_fixnum() {
    run_test(
        r#"
            big = 1 << 80
            module Doubler
              def abs = super * 2
            end
            class Integer
              prepend Doubler
              def method_missing(name, *) = name == :zork ? [:mm, self] : super
              def respond_to_missing?(name, priv = false) = name == :zork || super
            end
            def ab(x) = x.abs
            def zo(x) = x.zork
            def cl(x) = [x.bit_length, x.class, x.is_a?(Integer), x.respond_to?(:zork)]
            def ix(x) = x[3]
            res = []
            30.times { |i| res << ab(-big - i) << zo(big + i) << cl(big + i) << ix(big + i) }
            30.times { |i| res << ab(-i) << zo(i) << cl(i) << ix(i) }
            30.times { |i| v = i.even? ? -big - i : -i; res << ab(v) << zo(v) << cl(v) << ix(v) }
            res
            "#,
    );
}

/// The seventh slot is on the heap. Warm both forms of the self call
/// before reading an object with no table or changing a folded value.
#[test]
fn self_heap_attr_reader_unset_and_redefined() {
    run_test_once(
        r#"
            class Box
              attr_reader :value
              def initialize
                @a = @b = @c = @d = @e = @f = 0
                @value = 7
              end
              def read = [value, self.value]
              def other(obj) = obj.value
              def discard
                value
                self.value
                1
              end
            end
            box = Box.new
            100.times { box.read; box.other(box); box.discard }
            empty = Box.allocate
            res = [box.read, box.other(empty), empty.read, empty.discard, empty.instance_variables]
            [9, nil, "str"].each do |v|
              box.instance_variable_set(:@value, v)
              res << box.read
            end
            100.times { box.read }
            class Box
              def value = :changed
            end
            res << box.read
        "#,
    );
}

/// A call can replace the heap buffer or invalidate a proof that the
/// slot is set. Array instances use the heap even for their first slot.
#[test]
fn self_heap_attr_reader_across_yield() {
    run_test_once(
        r#"
            class Items < Array
              attr_accessor :value
              def around
                before = value
                yield self
                [before, self.value]
              end
            end
            a = Items.new
            a.value = 1
            a.value = 2
            100.times { a.around {} }
            res = [a.around do |o|
              80.times { |i| o.instance_variable_set("@v#{i}", i) }
              o.value = 3
            end]
            res << a.around { |o| o.remove_instance_variable(:@value) }
            res << a.around { |o| o.value = false }
        "#,
    );
}

/// The nil result for a receiver without ivars must use the same result
/// register as the other inlined reader paths.
#[test]
fn attr_reader_on_immediate() {
    run_test_once(
        r#"
            class Integer
              attr_reader :missing_ivar
              def read_pair = [missing_ivar, self.missing_ivar]
              def discard
                missing_ivar
                self.missing_ivar
                1
              end
            end
            100.times { 5.read_pair; 5.discard }
            [5.read_pair, 5.discard]
        "#,
    );
}
