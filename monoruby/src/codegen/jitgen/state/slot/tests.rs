use crate::tests::*;

#[test]
fn test_join() {
    run_test_with_prelude(
        r###"
        $a = false
        p f
        "###,
        r###"
        def f
          if $a
            a = 1.0
            b = 1.0
            c = 100
          else
            b = 2.0
            a = 2.0
          end
          "#{a * b}#{c.inspect}"
        end
        "###,
    );
}

/// Merging `F(l)` and `F(r)` with `l != r` used to keep `self`'s
/// register even though the other entry's value lived elsewhere; the
/// subsequent per-slot swap then displaced a partner slot sharing the
/// register from a `copy_slot` alias. Regression test: before the fix
/// the loop returned `[-1.0, -1.0, -1.0, -1.0, -1.0]` after JIT warm-up.
#[test]
fn test_join_float_register_disagreement() {
    run_test(
        r###"
        def test
          res = []
          i = 0
          endv = 1.0
          while i <= 4
            a = -1.0 + i * 0.5
            if a > endv
              a = endv
            end
            res << a
            i += 1
          end
          res
        end
        test
        "###,
    );
}

/// Regression test for the `fpr_swap` mixed-refinement panic. A diamond
/// (`if/else`) inside a loop that updates a `Float` accumulator on both arms
/// drives the back-edge bridge to `gen_fpr_swap` a pure-`Float` `F` register
/// against a Fixnum-refined `Sf` register (the loop counter coerced to f64).
/// `fpr_swap` used to `assert_eq!(guarded_r, Some(Float))` / cross-assign the
/// partner register's refinement, assuming both swapped registers shared a
/// refinement — so this aborted the process at `slot.rs` with
/// `left: Some(Fixnum), right: Some(Float)` in both debug and release. The
/// swap only relabels register indices now, so each slot keeps its own
/// refinement. Expected result: `1249925000.0`.
#[test]
fn test_fpr_swap_mixed_refinement() {
    // Loop JIT compiles at 15 iterations in test mode, so a small n
    // still exercises the swap path; under gc-stress every safepoint
    // collects and run_test's 25 warm-up runs of a 100k-iteration
    // loop would flirt with the CI timeout.
    let n = if cfg!(feature = "gc-stress") {
        2_000
    } else {
        100_000
    };
    run_test(&format!(
        r###"
        def f(n)
          x = 0.0
          i = 0
          while i < n
            if i.even?
              x += i * 0.5
            else
              x -= 1.0
            end
            i += 1
          end
          x
        end
        f({n})
        "###
    ));
}

/// A local still held only in an fpr (`F`) when a block is handed to a
/// callee outside the unit (`String#each_char` is a Rust builtin, so
/// the block is not specialized) is boxed into its slot first — the
/// `F` arm of `write_back(Keep::Type)`: the block reads and
/// writes `x` through the frame, so the register copy alone would be
/// stale on both sides.
#[test]
fn test_unboxed_local_homed_before_an_outgoing_block() {
    run_test(
        r###"
        def f(a)
          x = a * 2.0
          "abc".each_char { |c| x += c.size }
          y = x * 0.5
          loop { y += 1.0; break }
          [x, y]
        end
        f(1.5)
        "###,
    );
}

/// A float local whose boxing was deferred to a spill home (stage 1'':
/// the slot is stale, the home current) and that a specialized block
/// then leaves with `break`. The break returns straight into the iter
/// caller's continuation, past the return segments whose surrender
/// writes would have boxed it, while that continuation resumes from
/// the callee's *normal* return paths (or, with none, the re-widened
/// entry chain) and reads the slot — which was still nil. The earlier
/// block call is what homes the local to a spill slot.
#[test]
fn test_deferred_float_home_boxed_before_break() {
    run_test(
        r###"
        def once
          yield
        end
        def twice
          yield 1
          yield 2
          :normal
        end
        def forever
          while true
            yield
          end
        end
        def f(a)
          [1].each {}
          y = a * 0.5
          z = a * 2.0
          once { y += 1.0; break }
          twice { |i| z += 1.0; break if i == 2 }
          i = 0
          forever { i += 1; y += 0.5; break if i == 3 }
          [1].each { once { z -= 0.25; break } }
          [y, z]
        end
        f(1.5)
        "###,
    );
}

/// §15.5: a loop-carried float enters a loop JIT from the VM as a boxed
/// `S(Value)`, but the back-edge fixpoint proves it is a `Float`. The
/// loop-entry specialization re-adopts `F` (the `S -> F` bridge unboxes the
/// forward entry once, guarded), so the body stays unboxed. Correctness
/// regression for that path + the `keep_backedge_floats` promotion gate.
#[test]
fn test_loop_carried_float_kept_unboxed() {
    run_test(
        r###"
        def f(n)
          x = 0.0
          y = 1.0
          i = 0
          while i < n
            x = x * 1.5 + i * 0.5
            y = y - x * 0.25
            i += 1
          end
          [x, y]
        end
        f(1000)
        "###,
    );
}

/// Regression test for the `alloc_fpr` aliasing bug. When `load_binary_fpr`
/// loaded `lhs` into fpr `A` and then loaded `rhs`, Phase-1 of
/// `try_alloc_fpr_demote` could demote `A`'s `Sf` slot back to `S` and hand
/// `A` back as the rhs fpr. The consuming `ucomisd fpr A, fpr A` then
/// always reported equal, so `d2 > 0` evaluated false even when
/// `d2 = 100.0` and the ternary fell through to `Float::INFINITY`. The
/// trigger needs ~14 simultaneously-live floats so all fprs are occupied
/// when the second operand is loaded.
///
/// Discovered while running the `khasinski/doom` Ruby port under
/// monoruby — the renderer's sprite-vs-wall clip uses exactly this
/// shape and sprites would draw through walls until the fix.
#[test]
fn test_alloc_fpr_aliasing_under_pressure() {
    run_test(
        r###"
        def f(d1, d2, x, y, s, c, p)
          px = x - 100.0
          py = y - 100.0
          w  = 160
          c1 = c * p - s * w
          c2 = s * p + c * w
          ta = py * s  + px * c
          tb = py * c1 - px * c2
          s1 = d1 > 0 ? p / d1 : Float::INFINITY
          s2 = d2 > 0 ? p / d2 : Float::INFINITY
          [s1, s2, ta, tb, px, py]
        end
        # Warm the JIT, then probe.
        1500.times { f(50.0, 100.0, 1024.0, -1024.0, 0.5, 0.866, 160.0) }
        f(50.0, 100.0, 1024.0, -1024.0, 0.5, 0.866, 160.0)
        "###,
    );
}

/// Same regression, but with the assigned-value differing from both the
/// `endv` register and the computed register -- exercises the fresh-fpr
/// rebind path when neither `l` nor `r` is safe to keep.
#[test]
fn test_join_float_register_three_way() {
    run_test(
        r###"
        def test
          res = []
          i = 0
          lo  = -2.0
          hi  =  2.0
          while i < 5
            a = -1.0 + i * 0.5
            if a > hi
              a = hi
            elsif a < lo
              a = lo
            end
            res << a
            i += 1
          end
          res
        end
        test
        "###,
    );
}

/// Lattice laws of `Guarded::join` with the `NilOr` element, over a
/// representative element set (⊤, the primitives, the nil/boolean
/// classes, two object classes, and their `NilOr`s).
#[test]
fn guarded_join_lattice_laws() {
    use super::*;
    let foo = ClassId::new(100);
    let bar = ClassId::new(101);
    let elems = [
        Guarded::Value,
        Guarded::Fixnum,
        Guarded::Float,
        Guarded::Class(NIL_CLASS),
        Guarded::Class(BOOL_CLASS),
        Guarded::Class(TRUE_CLASS),
        Guarded::Class(FALSE_CLASS),
        Guarded::Class(foo),
        Guarded::Class(bar),
        Guarded::NilOr(NonNil::Fixnum),
        Guarded::NilOr(NonNil::Float),
        Guarded::NilOr(NonNil::Class(foo)),
        Guarded::NilOr(NonNil::Class(bar)),
    ];
    // idempotent
    for a in elems {
        assert_eq!(a.join(&a), a, "{a:?}");
    }
    // commutative
    for a in elems {
        for b in elems {
            assert_eq!(a.join(&b), b.join(&a), "{a:?} {b:?}");
        }
    }
    // associative
    for a in elems {
        for b in elems {
            for c in elems {
                assert_eq!(
                    a.join(&b).join(&c),
                    a.join(&b.join(&c)),
                    "{a:?} {b:?} {c:?}"
                );
            }
        }
    }
    // nil folds into NilOr instead of ⊤ ...
    assert_eq!(
        Guarded::Class(NIL_CLASS).join(&Guarded::Fixnum),
        Guarded::NilOr(NonNil::Fixnum)
    );
    assert_eq!(
        Guarded::Class(NIL_CLASS).join(&Guarded::Float),
        Guarded::NilOr(NonNil::Float)
    );
    assert_eq!(
        Guarded::Class(NIL_CLASS).join(&Guarded::Class(foo)),
        Guarded::NilOr(NonNil::Class(foo))
    );
    // ... absorbs nil and its own non-nil half ...
    assert_eq!(
        Guarded::NilOr(NonNil::Class(foo)).join(&Guarded::Class(NIL_CLASS)),
        Guarded::NilOr(NonNil::Class(foo))
    );
    assert_eq!(
        Guarded::NilOr(NonNil::Class(foo)).join(&Guarded::Class(foo)),
        Guarded::NilOr(NonNil::Class(foo))
    );
    // ... and widens against anything else.
    assert_eq!(
        Guarded::NilOr(NonNil::Fixnum).join(&Guarded::Float),
        Guarded::Value
    );
    assert_eq!(
        Guarded::NilOr(NonNil::Fixnum).join(&Guarded::NilOr(NonNil::Float)),
        Guarded::Value
    );
    assert_eq!(
        Guarded::NilOr(NonNil::Class(foo)).join(&Guarded::Class(bar)),
        Guarded::Value
    );
    // The boolean/falsy classes never get inside a NilOr.
    for c in [BOOL_CLASS, TRUE_CLASS, FALSE_CLASS] {
        assert_eq!(
            Guarded::Class(NIL_CLASS).join(&Guarded::Class(c)),
            Guarded::Value
        );
    }
    // A Bignum reads as ⊤ (`from_concrete_value`), so nil ⊔ Bignum can
    // never fold into `NilOr(Fixnum)` — ⊤ ⊔ nil is ⊤ by the laws above.
    assert_eq!(
        Guarded::Class(NIL_CLASS).join(&Guarded::Value),
        Guarded::Value
    );
}

/// Doc test 1: narrow a `nil | Foo` local through every branch form.
#[test]
fn nilor_branch_narrowing() {
    run_test_with_prelude(
        r###"
        res = []
        40.times do |i|
          x = i.odd? ? Foo.new(i) : nil
          res << (x ? x.v : -1)
          res << (x.nil? ? -2 : x.v)
          res << (x&.v)
          if x
            res << x.v
          else
            res << :none
          end
          unless x
            res << :none2
          else
            res << x.v
          end
        end
        res
        "###,
        r###"
        class Foo
          attr_reader :v
          def initialize(v) = @v = v
        end
        "###,
    );
}

/// Doc test 2: the loop back edge alternates a local between nil and an
/// object / a fixnum.
#[test]
fn nilor_loop_backedge() {
    run_test(
        r###"
        x = nil
        s = 0
        50.times do |i|
          s += x ? x : 0
          x = i.even? ? (i + 1) : nil
        end
        [s, x]
        "###,
    );
}

/// Doc test 3: a `NilOr(Float)` narrowed on the truthy side feeds a
/// float loop (the fpr-promotion path).
#[test]
fn nilor_float_narrowing_fpr() {
    run_test(
        r###"
        s = 0.0
        y = nil
        100.times do |i|
          y = i.odd? ? nil : (i * 0.5)
          if y
            s += y * 2.0 + 1.0
          end
        end
        [s, y]
        "###,
    );
}

/// Doc test 4 (soundness): a Bignum path must not be narrowed back to
/// Fixnum through `nil | Integer`.
#[test]
fn nilor_bignum_soundness() {
    run_test(
        r###"
        res = []
        40.times do |i|
          x = i.odd? ? 2**70 : nil
          if x
            res << x + 1
          else
            res << :nil
          end
        end
        res
        "###,
    );
}

/// Doc test 5 (soundness): `false | nil` and `true | nil` stay outside
/// the `NilOr` lattice — neither side may be treated as truthy.
#[test]
fn nilor_boolean_soundness() {
    run_test(
        r###"
        res = []
        40.times do |i|
          x = i.odd? ? false : nil
          res << (x ? :t : :f)
          res << (x&.to_s)
          y = i.odd? ? true : nil
          res << (y ? :t : :f)
          res << (y&.to_s)
        end
        res
        "###,
    );
}

/// Doc test 6: a callee whose return is `nil | Foo`, consumed by a
/// branch — through a block-local call (specialization/inlining) and a
/// plain top-level call.
#[test]
fn nilor_return_value() {
    run_test_with_prelude(
        r###"
        res = []
        40.times do |i|
          x = pick(i)
          res << (x ? x.v * 2 : :none)
          res << (pick(i + 1)&.v)
        end
        res
        "###,
        r###"
        class Foo
          attr_reader :v
          def initialize(v) = @v = v
        end
        def pick(i)
          return nil if i % 3 == 0
          Foo.new(i)
        end
        "###,
    );
}

/// Doc test 7: reassigning a different type to the slot after a
/// narrowing.
#[test]
fn nilor_reassign_after_narrowing() {
    run_test(
        r###"
        res = []
        40.times do |i|
          x = i.odd? ? 5 : nil
          if x
            res << x + 1
            x = "s"
            res << x * 2
          end
          x = 1.5 if i % 3 == 0
          res << x.class.to_s
        end
        res
        "###,
    );
}

/// Phase 2: an inlined `nil?` whose boolean feeds the immediately
/// following branch narrows the receiver on both sides, through
/// `if` / `unless` / ternary consumption.
#[test]
fn nilor_nil_p_peephole() {
    run_test_with_prelude(
        r###"
        res = []
        40.times do |i|
          x = i.odd? ? Foo.new(i) : nil
          if x.nil?
            res << :nil
          else
            res << x.v
          end
          unless x.nil?
            res << x.v * 2
          else
            res << :nil2
          end
          res << (x.nil? ? -1 : x.v)
        end
        res
        "###,
        r###"
        class Foo
          attr_reader :v
          def initialize(v) = @v = v
        end
        "###,
    );
}

/// Phase 2 soundness: a redefined `nil?` resolves to its own method
/// (no inline, no fact); a non-adjacent consumption and a `x = x.nil?`
/// overwrite narrow nothing but must stay correct.
#[test]
fn nilor_nil_p_peephole_soundness() {
    run_test_with_prelude(
        r###"
        res = []
        40.times do |i|
          w = i.odd? ? Weird.new : nil
          if w.nil?
            res << :claims_nil
          else
            res << :claims_non_nil
          end
          x = i.odd? ? Foo.new(i) : nil
          t = x.nil?
          res << :sep
          if t
            res << :was_nil
          else
            res << x.v
          end
          y = i.odd? ? Foo.new(i) : nil
          y = y.nil?
          res << y
        end
        res
        "###,
        r###"
        class Foo
          attr_reader :v
          def initialize(v) = @v = v
        end
        class Weird
          def nil? = true
        end
        "###,
    );
}

/// A `nil | Foo` receiver that reaches `nil?` with *no* lattice proof
/// (a parameter): the same-target class-set guard is the only source
/// of type information. Correctness under both the residual and the
/// set-guarded compilation of the site.
#[test]
fn nilor_set_guard_param_receiver() {
    run_test_with_prelude(
        r###"
        res = []
        40.times do |i|
          res << check(i.odd? ? Foo.new(i) : nil)
          res << check2(i.even? ? Foo.new(i) : nil)
        end
        res
        "###,
        r###"
        class Foo
          attr_reader :v
          def initialize(v) = @v = v
        end
        def check(x)
          if x.nil?
            0
          else
            x.v
          end
        end
        def check2(x)
          x.nil? ? 0 : x.v
        end
        "###,
    );
}

/// The nil?-peephole fact must not survive a multi-arm dispatch: here
/// the site is polymorphic over `NilClass` (builtin `nil?`) and a class
/// that *redefines* `nil?`, and both branch sides read the receiver —
/// a stale fact would narrow the truthy side to `NilClass` and answer
/// `x.class` wrongly for the redefined receiver.
#[test]
fn nilor_nil_p_peephole_multi_arm_soundness() {
    run_test_with_prelude(
        r###"
        objs = [Weird.new, nil]
        res = []
        40.times do |i|
          res << probe(objs[i % 2])
        end
        res
        "###,
        r###"
        class Weird
          def nil? = true
          def tag = :weird
        end
        def probe(x)
          if x.nil?
            x.class.to_s
          else
            x.tag.to_s
          end
        end
        "###,
    );
}
