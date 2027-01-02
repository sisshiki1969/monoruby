use super::{BinaryOp, INTEGER_CLASS, IdentId};
use crate::bytecodegen::BinOpK;
use crate::tests::*;
use crate::{Globals, Value, ast::CmpKind, executor::Executor};

/// The contract of [`BinaryOp`]: the C helper it hands out and the name it
/// resolves must be the *same* operator.
///
/// Both halves are hand-written 11- and 7-arm tables, which is exactly the
/// shape where a copy-paste slip (`Sub => add_values`) is silent, survives
/// every type check, and miscompiles. Comparing the helper against a real
/// `invoke_method` of the name closes that: a table that is wrong but
/// self-consistent still fails here.
///
/// This also covers the arithmetic arms, which have no caller yet —
/// arithmetic reaches the generic path only at a polymorphic site whose
/// arm is not float-valued, so the table is checked in full here rather
/// than only where a benchmark happens to exercise it.
#[test]
fn generic_fn_implements_the_operator_it_names() {
    let mut globals = Globals::new_test();
    let mut vm = Executor::init(&mut globals, "generic_fn_test").unwrap();
    let ops: Vec<BinaryOp> = [
        BinOpK::Add,
        BinOpK::Sub,
        BinOpK::Mul,
        BinOpK::Div,
        BinOpK::Rem,
        BinOpK::Exp,
        BinOpK::BitOr,
        BinOpK::BitAnd,
        BinOpK::BitXor,
        BinOpK::Shl,
        BinOpK::Shr,
    ]
    .into_iter()
    .map(BinaryOp::Arith)
    .chain(
        [
            CmpKind::Eq,
            CmpKind::Ne,
            CmpKind::Lt,
            CmpKind::Le,
            CmpKind::Gt,
            CmpKind::Ge,
            CmpKind::TEq,
        ]
        .into_iter()
        .map(BinaryOp::Cmp),
    )
    .collect();
    // All three orderings are needed to pin the comparison table down: a
    // greater-than pair alone cannot tell `<` from `<=` (both false), and
    // an equal pair alone cannot tell `<` from `>`. Fixnums every operator
    // here accepts, and none of them zero, so `/` and `%` are defined.
    for (l, r) in [(6, 3), (3, 3), (3, 6)] {
        let (lhs, rhs) = (Value::integer(l), Value::integer(r));
        for &binop in &ops {
            let name = IdentId::from(binop);
            let via_helper = (binop.generic_fn())(&mut vm, &mut globals, lhs, rhs, false)
                .unwrap_or_else(|| panic!("{binop:?} on ({l}, {r}): helper raised"));
            let via_send = vm
                .invoke_method(&mut globals, name, false, lhs, &[rhs], None, None)
                .unwrap_or_else(|| panic!("{binop:?} on ({l}, {r}): send raised"));
            assert!(
                Value::test_eq(&globals.store, via_helper, via_send),
                "{binop:?} on ({l}, {r}): generic_fn gave {}, but sending {} gave {}",
                via_helper.inspect(&globals.store),
                name.get_name(),
                via_send.inspect(&globals.store),
            );
        }
    }

    // Integers alone cannot pin `TEq` down: on Integer `===` *is* an alias
    // of `==`, so `TEq => cmp_eq_values` would pass everything above. A
    // receiver where the two genuinely differ is what closes it — `Integer
    // === 3` is true where `Integer == 3` is false.
    let klass = globals.store.get_module(INTEGER_CLASS).as_val();
    let three = Value::integer(3);
    let teq = BinaryOp::Cmp(CmpKind::TEq);
    let via_helper = (teq.generic_fn())(&mut vm, &mut globals, klass, three, false).unwrap();
    assert!(
        via_helper.as_bool(),
        "TEq's helper answered `Integer === 3` with {}",
        via_helper.inspect(&globals.store),
    );
}

/// The shape `cmp_dispatch` exists for: an lhs that alternates between a
/// class with a generator and one without, which the old code answered
/// with a single-class guard that side-exited on every other execution
/// (rubykon's `group_id_of(id) == captured.identifier`, 1.8M deopts).
/// The inlined arm must be the *Integer* one even though the inline
/// cache holds whichever class arrived last.
#[test]
fn cmp_dispatch_alternating_nil_and_integer() {
    run_test(
        r#"
            class T
              def initialize = (@a = [1, 2, nil, 4])
              def get(i) = @a[i]
            end
            def probe(t, i, x) = t.get(i) == x
            t = T.new
            res = []
            600.times { |i| res << probe(t, i % 4, (i % 4) + 1) }
            [res.tally.sort_by { |k, _| k.to_s }, probe(t, 2, nil), probe(t, 0, 1)]
            "#,
    );
}

/// Every comparison kind through the dispatch, not just `==`/`!=` (which
/// take the immediate fast path in the residual arm while the others go
/// straight to the generic C call).
#[test]
fn cmp_dispatch_all_kinds() {
    run_test(
        r#"
            vals = [1, 2.5, 3, 4.5]
            def lt(a, b) = a < b
            def le(a, b) = a <= b
            def gt(a, b) = a > b
            def ge(a, b) = a >= b
            def ne(a, b) = a != b
            res = []
            600.times do |i|
              a = vals[i % 4]
              res << [lt(a, 3), le(a, 3), gt(a, 3), ge(a, 3), ne(a, 3)]
            end
            res.uniq.sort_by(&:to_s)
            "#,
    );
}

/// The residual arm must run *any* receiver, including a user class with
/// its own `==`, and must raise from it exactly as the interpreter does.
#[test]
fn cmp_dispatch_residual_runs_user_code() {
    run_test_once(
        r#"
            class Weird
              def ==(other) = (other == 7 ? (raise ArgumentError, "no") : :weird)
            end
            def probe(a, b) = a == b
            vals = [1, Weird.new]
            res = []
            600.times { |i| res << probe(vals[i % 2], 3) }
            begin
              probe(Weird.new, 7)
            rescue ArgumentError => e
              res << e.message
            end
            res.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// The inlined arm is emitted guard-free under the basic-op licence, so a
/// later `Integer#==` redefinition has to evict the compiled body through
/// the recorded bop dependency.
#[test]
fn cmp_dispatch_bop_redefinition_evicts() {
    run_test_once(
        r#"
            def probe(a, b) = a == b
            vals = [1, nil]
            res = []
            600.times { |i| res << probe(vals[i % 2], 1) }
            class Integer
              def ==(other) = :redefined
            end
            [res.tally.sort_by { |k, _| k.to_s }, probe(1, 1), probe(nil, 1)]
            "#,
    );
}

/// `opt_eq_cmp`'s inline path answers bit-equality for every immediate,
/// so a redefinition of any of *their* `==` has to evict the body. Before
/// the licence check this returned the builtin's answer forever: no side
/// exit could repair it, because the recompiled body emitted the same
/// unconditional fast path. One class per run — a redefinition is global
/// and would mask the others.
#[test]
fn opt_eq_respects_redefinition() {
    for (klass, recv) in [
        ("Integer", "1"),
        ("NilClass", "nil"),
        ("TrueClass", "true"),
        ("FalseClass", "false"),
        ("Symbol", ":s"),
    ] {
        run_test_once(&format!(
            r#"
                def probe(a, b) = a == b
                def probe_ne(a, b) = a != b
                vals = [{recv}, 1.5]
                res = []
                600.times {{ |i| res << probe(vals[i % 2], {recv}) }}
                600.times {{ |i| res << probe_ne(vals[i % 2], {recv}) }}
                class {klass}
                  def ==(other) = :redefined
                end
                [res.tally.size, probe({recv}, {recv}), probe_ne({recv}, {recv})]
                "#
        ));
    }
}

/// A site the VM marked polymorphic that is one hot class plus a rare
/// straggler stays on the monomorphic guard — the POLY bit never clears,
/// so without a share test every such site would pay the dispatch
/// forever. Correctness is identical either way; this pins the shape.
#[test]
fn cmp_dispatch_declines_effectively_monomorphic() {
    run_test(
        r#"
            def probe(a, b) = a == b
            res = []
            probe(nil, 1)
            2000.times { |i| res << probe(i % 3, 1) }
            [res.tally.sort_by { |k, _| k.to_s }, probe(nil, 1), probe(1, 1)]
            "#,
    );
}

#[test]
fn binary_pic_mixed_operators() {
    run_test_once(
        r#"
        def plus(a,b) = a + b
        def join(a,b) = a << b
        left = [3, 1.5, "a", [1]]
        right = [4, 2.0, "b", [2]]
        results = []
        800.times do |i|
          j = i & 3
          results[j] = plus(left[j], right[j])
        end
        # One receiver can have multiple RHS classes.
        args = [2, 3.5, "b", [3]]
        600.times do |i|
          j = i & 3
          results[4+j] = plus(j == 1 ? 3 : left[j], args[j])
        end
        500.times do |i|
          j = i & 1
          results[8+j] = join(j == 0 ? [] : String.new, 65)
        end
        [results, plus(1 << 70, 1), plus((1 << 62) - 1, 1)]
        "#,
    );
}

#[test]
fn binary_pic_late_receiver_and_redefinition() {
    run_test_once(
        r#"
        class First
          def +(x) = [:first, x]
          def <(x) = :small
        end
        class Second
          def +(x) = [:second, x]
          def <(x) = :large
        end
        def combine(a,b) = a + b
        def compare(a,b) = a < b
        a, b = First.new, Second.new
        400.times { combine(a, 1) }
        list = [a,b]
        values = []
        800.times do |i|
          j = i & 1
          values[j] = [combine(list[j], i), compare(list[j], i)]
        end
        class Second
          def +(x) = :changed
          def <(x) = :changed
        end
        [values, combine(b,2), compare(b,2), combine(a,3)]
        "#,
    );
}

#[test]
fn binary_pic_overflow_and_refinement() {
    run_test_once(
        r#"
        class Left
          def +(x) = :unrefined
        end
        module Ref
          refine Left do
            def +(x) = :refined
          end
        end
        using Ref
        def add(a,b) = a + b
        values = [Left.new, "x", [0], 1, 2.0, 1 << 70]
        args = [0, "y", [1], 1, 2.0, 3]
        out = []
        900.times do |i|
          j = i % 6
          out[j] = add(values[j], args[j])
        end
        out
        "#,
    );
}

/// An arithmetic site the VM marks polymorphic. `TraceIr::BinOp` now
/// carries that bit, and a site whose arm is not float-valued now
/// dispatches on it. Every operand pair here — Integer/Integer,
/// Float/Integer, Integer/Float, Float/Float, and a Bignum that overflows
/// the fixnum tag — must come out the same whichever way the site is
/// lowered, dispatched or guarded.
#[test]
fn binop_polymorphic_site_operand_matrix() {
    run_test(
        r#"
            class T
              def initialize = (@a = [1, 2.5, 3, 4.5, 1 << 70])
              def get(i) = @a[i]
            end
            def probe(t, i, j) = t.get(i) + t.get(j)
            t = T.new
            res = []
            600.times { |n| res << probe(t, n % 5, (n + 1) % 5) }
            [res.uniq.sort_by(&:to_s), probe(t, 4, 4), probe(t, 1, 3), probe(t, 0, 4)]
            "#,
    );
}

/// The same shape for a comparison, which *does* dispatch: the residual
/// arm has to handle the Bignum (`guard_class` tests the fixnum tag, so a
/// Bignum never reaches the inline arm) and the Float/Integer mixes.
#[test]
fn cmp_dispatch_operand_matrix() {
    run_test(
        r#"
            class T
              def initialize = (@a = [1, 2.5, 3, 4.5, 1 << 70])
              def get(i) = @a[i]
            end
            def probe(t, i, j) = t.get(i) < t.get(j)
            t = T.new
            res = []
            600.times { |n| res << probe(t, n % 5, (n + 1) % 5) }
            [res.tally.sort_by { |k, _| k.to_s }, probe(t, 4, 0), probe(t, 1, 4)]
            "#,
    );
}

/// A *fused* comparison (`if a == b`) at a genuinely alternating
/// nil/Integer site. The two-arm dispatch cannot serve the fused form,
/// so `compile_binary` step 3c routes it to the guard-free generic
/// residual (`opt_eq_cmp`'s bit-equality fast path) instead of the
/// single-class guard that used to side-exit on every nil (the dewasm
/// DOOM `prev == key` shape). Every operand mix must answer exactly as
/// the interpreter does.
#[test]
fn fused_cmp_poly_residual() {
    run_test(
        r#"
            def probe(prev, key)
              if prev == key
                :hit
              else
                :miss
              end
            end
            res = []
            300.times { |n| res << probe(n % 3 == 0 ? nil : n, 7) }
            [res.tally.sort_by { |k, _| k.to_s },
             probe(nil, nil), probe(nil, 7), probe(7, 7), probe(7.0, 7), probe(1 << 70, 7)]
            "#,
    );
}

/// The compile-before-variance half of the same story: the site compiles
/// while still monomorphic (plain fused Integer compare, class guard),
/// and only *then* starts seeing nil. The guard's `BecamePolymorphic`
/// recompiling exit must flip the body to the polymorphic residual after
/// a few misses — and, healed or not, every answer must match the
/// interpreter through the transition.
#[test]
fn fused_cmp_mono_heals_to_poly() {
    run_test(
        r#"
            def probe(prev, key)
              if prev == key
                :hit
              else
                :miss
              end
            end
            res = []
            300.times { |n| res << probe(n, 7) }
            300.times { |n| res << probe(n % 3 == 0 ? nil : n, 7) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// A fixnum-compiled site that starts seeing Bignums: the binop ICs
/// record a heap Integer under the `BIGNUM_CLASS` tag, so the first
/// Bignum operand is a class change — it stamps the POLY byte, feeds
/// the PMC, and the guard's `BecamePolymorphic` exit heals the site
/// into the polymorphic treatment (fused: the generic residual;
/// value-mode: the two-arm dispatch, whose `Integer` arm is the fixnum
/// tag test and whose residual arm serves the Bignum share) instead of
/// side-exiting on every heap operand forever. Pins the semantics
/// through the transition.
#[test]
fn mono_cmp_heals_on_bignum_misses() {
    run_test(
        r#"
            def probe(a, b)
              if a < b
                :lt
              else
                :ge
              end
            end
            res = []
            300.times { |n| res << probe(n, 100) }
            big = 1 << 62
            300.times { |n| res << probe(big + n, 100) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// The fused nil-peel: an alternating nil/Integer receiver at a fused
/// compare gets a raw-bit nil arm plus the ordinary fused Integer
/// inline, under both branch polarities (`if` and `unless`), with the
/// nil == nil, `===`, and Float-argument corners pinned against the
/// interpreter.
#[test]
fn fused_nil_peel_operand_matrix() {
    run_test(
        r#"
            def hit(prev, key)
              if prev == key then :hit else :miss end
            end
            def inv(prev, key)
              unless prev == key then :ne else :eq end
            end
            def teq(prev, key)
              if prev === key then :hit else :miss end
            end
            res = []
            300.times do |n|
              v = n % 3 == 0 ? nil : n
              res << hit(v, 7) << inv(v, 7) << teq(v, 7)
            end
            [res.tally.sort_by { |k, _| k.to_s },
             hit(nil, nil), inv(nil, nil), teq(nil, nil),
             hit(nil, 7.0), hit(7, 7.0), hit(1 << 70, 7)]
            "#,
    );
}

/// The nil/Integer peel whose Integer arm declines (a String argument
/// has no inline compare): the peel backs out, flags and all, and the
/// site takes the ordinary path.
#[test]
fn fused_nil_peel_declined_integer_arm() {
    run_test(
        r#"
            def hit(prev, key)
              if prev == key then :hit else :miss end
            end
            res = []
            300.times do |n|
              v = n % 3 == 0 ? nil : n
              res << hit(v, "7")
            end
            [res.tally, hit(nil, nil), hit(7, 7)]
            "#,
    );
}

/// The value-mode nil arm: the two-arm dispatch grows a raw-bit nil arm
/// when the PMC shows a nil share, so `res = (a == b)` at an
/// alternating site answers nil receivers without the generic helper.
/// Semantics pinned across the operand mixes.
#[test]
fn value_cmp_nil_arm_operand_matrix() {
    run_test(
        r#"
            def probe(a, b) = (a == b)
            res = []
            300.times do |n|
              v = n % 3 == 0 ? nil : n
              res << probe(v, 7) << probe(v, nil)
            end
            [res.tally.sort_by { |k, _| k.to_s }, probe(nil, nil), probe(7, 7.0)]
            "#,
    );
}

/// A site that has only ever seen Bignum receivers compiles to the
/// generic helper — no inline form exists for a heap Integer, and a
/// class guard for the representation tag would deopt on every
/// execution. Both the pure-Bignum and the value-mode mixed shape must
/// answer exactly as the interpreter.
#[test]
fn bignum_mono_cmp_takes_generic() {
    run_test(
        r#"
            big = 1 << 62
            def probe(a, b) = a < b ? 1 : 0
            def eq(a, b) = (a == b)
            r = 0
            300.times { |n| r += probe(big + n, big) }
            ok = []
            300.times { |n| ok << eq(big + (n % 2), big) }
            [r, ok.tally.sort_by { |k, _| k.to_s }]
            "#,
    );
}

/// The polymorphic residual's `==` fast path answers bit equality for
/// `nil` under the basic-op licence, so a `NilClass#==` redefinition must
/// evict it and the site must dispatch the redefined method from then on
/// — same contract the guard-free inline generators honor.
#[test]
fn poly_cmp_respects_nil_eq_redefinition() {
    // `run_test_once`: the 25× rerun harness would carry the NilClass
    // redefinition into the warmup of every later iteration. Test-mode
    // JIT thresholds make the in-script loops warm enough on their own.
    run_test_once(
        r#"
            def probe(prev, key)
              if prev == key
                :hit
              else
                :miss
              end
            end
            res = []
            300.times { |n| res << probe(n % 3 == 0 ? nil : n, 7) }
            class NilClass
              def ==(other) = true
            end
            60.times { |n| res << probe(n % 3 == 0 ? nil : n, 7) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// A loop the compiler only ever sees pass straight through, because the
/// one instruction in its body is uncached — `Mutex#lock`'s
/// `until try_lock` is the shape in the wild, and it is the reason both
/// passes must end the block here rather than one of them widening on.
///
/// With both ending it, the analysis records no back-edge, so the loop
/// head keeps its precise pre-header types and the body compiles to a
/// deopt: the "loop" becomes the straight-line code it has actually been
/// observed to be. What this pins is the other half — that the back-edge
/// still works when it finally *is* taken. The deopt recompiles the
/// method against a now-warm cache, and the real loop has to produce the
/// same answers as the interpreter.
#[test]
fn uncached_body_loop_compiles_straight_then_loops() {
    run_test(
        r#"
            def probe(a, obj)
              i = 0
              until a[i]
                i = obj + i
              end
              i
            end
            # Warm it with the body never entered: `obj + i` stays uncached
            # and `probe` compiles with that block as a deopt.
            res = []
            300.times { res << probe([true], nil) }
            # Now take the back-edge that was never compiled.
            [res.uniq,
             probe([false, true], 1),
             probe([false, false, true], 1),
             probe([false, false, false, true], 1),
             probe([true], nil)]
            "#,
    );
}

/// The arm the arithmetic dispatch newly makes live: a site whose
/// receiver alternates between `Integer` and a class with its own `+`.
/// The hot class inlines, and everything else takes `add_values`, which
/// re-dispatches the name — so the user method has to run, and raise
/// where it raises.
///
/// This is the shape the dispatch is *for*. rubykon's arithmetic deopts
/// look similar in the profile but are not: its `Integer` guard failures
/// are a Bignum failing the fixnum-tag test, and the JIT does not compile
/// Bignum arithmetic — deopting there is the intended handling, and the
/// site is monomorphic anyway.
///
/// A Bignum reaching a site that *does* dispatch is handled rather than
/// exited: it fails the arm's fixnum-tag guard and lands in the residual,
/// where `add_values` does the BigInt in C. Hence the `1 << 70` below.
#[test]
fn binop_dispatch_residual_runs_user_plus() {
    run_test(
        r#"
            class W
              def initialize(v) = (@v = v)
              def +(o) = @v + o * 10
            end
            def probe(x) = x + 1
            vals = [1, W.new(2), 3, W.new(4)]
            res = []
            600.times { |i| res << probe(vals[i % 4]) }
            [res.uniq.sort_by(&:to_s), probe(1 << 70), probe(2.5)]
            "#,
    );
}

/// A site polymorphic in the inline cache's terms only — one receiver
/// class, an argument that varies — takes the receiver-keyed dispatch
/// (`binary_recv_dispatch`): the observed class calls its method
/// directly, a receiver the VM never saw lands in the generic helper,
/// and a redefinition after warmup is caught by the class-version
/// guard.
#[test]
fn binop_arg_varying_site_dispatches_on_receiver() {
    run_test(
        r#"
            def push(a, x) = a << x
            a = []
            200.times { |i| push(a, i.odd? ? "s" : :sym) }
            s = +"str"
            push(s, "x"); push(s, 33)
            def plus(a, b) = a + b
            r = []
            100.times { |i| r << plus("a", i.odd? ? "b" : "c") }
            def eq(a, b) = a == b
            q = []
            100.times { |i| q << eq([1], i.odd? ? [1] : "no") }
            [a.size, a[0..3], s, push(1, 3), r.uniq, plus(1, 2), q.uniq]
            "#,
    );
    // A redefinition is global, so this half runs once (the repeated
    // form would see the redefined operator from its second pass on).
    run_test_once(
        r#"
            def push(a, x) = a << x
            a = []
            100.times { |i| push(a, i.odd? ? "s" : :sym) }
            class Array
              alias push_orig push
              def <<(x) = (push_orig(x, :tagged); self)
            end
            b = []
            50.times { |i| push(b, i) }
            [a.size, b.size, b.last(2)]
            "#,
    );
}

/// Two shapes the arithmetic dispatch declines, both of which still have
/// to answer correctly: a site whose arms disagree on the kind of result
/// (`Float` receiver, `Integer` argument — one arm answers a float, the
/// other a fixnum, so the merge could only box), and one whose argument
/// class varies (the arm's own argument guard would keep deopting however
/// the receiver is resolved).
#[test]
fn binop_float_site_keeps_its_guard() {
    run_test(
        r#"
            def disagree(x) = x + 1
            def unstable(x, y) = x + y
            vals = [1, 2.5, 3, 4.5]
            a = []
            b = []
            600.times do |i|
              a << disagree(vals[i % 4])
              b << unstable(vals[i % 4], vals[(i + 1) % 4])
            end
            [a.uniq.sort_by(&:to_s), b.uniq.sort_by(&:to_s),
             disagree(1 << 70), unstable(2.5, 1 << 70)]
            "#,
    );
}

/// The shape the dispatch keeps: every arm answers a float, because the
/// argument is one, and the argument never varies. This is the case the
/// earlier "exclude anything involving Float" rule gave up on — it is
/// worth ~8% — and the receiver alternating is exactly what the dispatch
/// resolves.
#[test]
fn binop_float_arg_site_dispatches() {
    run_test(
        r#"
            def probe(x) = x + 1.5
            vals = [1, 2.5, 3, 4.5]
            res = []
            600.times { |i| res << probe(vals[i % 4]) }
            [res.uniq.sort_by(&:to_s), probe(1 << 70), probe(-0.0)]
            "#,
    );
}

/// `+ - * /` at a site whose operands mix fixnums and Floats with no
/// fixnum-fixnum pair: one float body, each operand unboxed as "a fixnum
/// or a Float" (`numeric_dispatch`, form A). Every pair it takes, the
/// signed zeros, fixnums beyond the exact f64 range, and then the pairs
/// it has to leave on: two fixnums, a Bignum, a Rational, `nil`.
#[test]
fn numeric_mix_float_body() {
    run_test_with_prelude(
        r#"
            out = []
            a = [1.5, 2, -0.0, 4, 0.0, 4611686018427387903, 1e300, -3]
            b = [2.0, 0.5, 3.0, -0.0, 7.25, 1e-5, 0.0, 2.5]
            300.times do |i|
              x = a[i % 8]; y = b[(i * 3) % 8]
              out << arith(x, y) << arith(y, x) << recv_float(y, x) << arg_float(x, y)
              out << lits(x) << lits(y) << square(x)
            end
            out = out.uniq.map(&:inspect).sort
            # The pairs the float body leaves on.
            [[3, 4], [1 << 62, 2], [1 << 70, 1.5], [1.5, 1 << 70], [3r, 0.5], [0.5, 3r], [7, 0]].each do |x, y|
              5.times { out << (arith(x, y) rescue :zdiv).inspect }
            end
            [[nil, 1.5], [1.5, nil], [2, :a], ["s", 2.5]].each do |x, y|
              out << (begin; arith(x, y); rescue => e; [e.class, e.message]; end)
            end
            out << arith(1.5, 2) << arith(2, 1.5) << recv_float(2.5, 4) << arg_float(4, 2.5)
            out
        "#,
        r#"
            def arith(x, y) = [x + y, x - y, x * y, x / y]
            def recv_float(f, x)
              s = f * 1.5
              s += x
              s -= x
              s *= x
              s / (x + 0.25)
            end
            def arg_float(x, f)
              t = f + 0.5
              [x + t, x - t, x * t, x / t]
            end
            def lits(x) = [x + 1.5, 2.5 - x, x * 2.0, 1.0 / (x + 0.125), x + 1, 3 - x, x * 2]
            def square(x) = x * x - x
        "#,
    );
}

/// The same operators at a site that also takes two fixnums, or classes
/// that are neither (form B): a fixnum arm, a float arm and the generic
/// helper, merged as a boxed value. The fixnum arm's exits (overflow, a
/// zero divisor) and everything the float arm cannot unbox are the
/// helper's.
#[test]
fn numeric_mix_three_arms() {
    run_test_with_prelude(
        r#"
            out = []
            v = [1.5, 2, -0.0, 4, 0, 7.25, -3, 2.5]
            400.times do |i|
              x = v[i % 8]; y = v[(i * 5 + 1) % 8]
              out << (arith(x, y) rescue :zdiv)
              out << wide(x, y) << lits(x) << square(y)
            end
            out = out.uniq.map(&:inspect).sort
            big = 4611686018427387903
            [[big, big], [big, 2], [-big - 1, 3], [1 << 70, 2], [2, 1 << 70], [1 << 70, 1.5],
             [3r, 2], [2, 3r], [1.5, 3r], [big, 0.5], [7, 0], [7.0, 0], [0, 0.0]].each do |x, y|
              5.times { out << (arith(x, y) rescue :zdiv).inspect << wide(x, y).inspect }
            end
            [[nil, 1], [1, nil], [1.5, nil], [nil, 1.5], [2, "s"]].each do |x, y|
              out << (begin; arith(x, y); rescue => e; [e.class, e.message]; end)
            end
            out << arith(1.5, 2) << arith(3, 4) << wide(2, 1.5)
            out
        "#,
        r#"
            def arith(x, y) = [x + y, x - y, x * y, x / y]
            # A site with a class the arms do not know.
            def wide(x, y) = x * y + x
            def lits(x) = [x + 1, 3 - x, x * 2, x + 1.5]
            def square(x) = x * x
            [[1 << 70, 2], [2, 1 << 70], [3r, 2]].each { |x, y| 3.times { wide(x, y) } }
        "#,
    );
}

/// Loops: an accumulator the state proves a Float against elements of
/// either kind, the dot product of #2651, and a loop whose operands only
/// start to vary after it was compiled for one pair.
#[test]
fn numeric_mix_loops() {
    run_test_with_prelude(
        r#"
            f = [1.5, 2.25, -0.0, 4.5, 0.0, 7.25, 1e-3, 2.5]
            m = [1.5, 2, -0.0, 4, 0, 7.25, -3, 2.5]
            i = [1, 2, 3, 4, 0, 7, -3, 5]
            out = []
            8.times do
              out << sum(f) << sum(m) << sum(i)
              out << dot(f, f) << dot(f, m) << dot(m, f) << dot(m, m) << dot(i, i) << dot(m, i)
              out << late(f, 40) << late(m, 40) << late(i, 40)
            end
            out.map(&:inspect).uniq
        "#,
        r#"
            def sum(a)
              s = 0.0
              i = 0
              while i < a.size
                s += a[i]
                s -= a[i] * 0.5
                i += 1
              end
              s
            end
            def dot(a, b)
              s = 0
              i = 0
              while i < a.size
                s += a[i] * b[i]
                i += 1
              end
              s
            end
            def late(a, n)
              s = 1.5
              t = 0
              i = 0
              while i < n
                x = a[i & 7]
                s = s * 0.5 + x
                t = t + x
                i += 1
              end
              [s, t]
            end
        "#,
    );
}

/// A site compiled for one pair, whose operands start to vary only
/// later: the guards of the one-pair body recompile the unit, also when
/// what arrives is two fixnums, which the interpreter answers without
/// marking the site.
#[test]
fn numeric_mix_site_compiled_before_the_mix() {
    run_test_with_prelude(
        r#"
            out = []
            60.times { |i| out << ff(i * 0.5, 1.5) << fi(i * 0.5, 3) << if_(i, 1.5) << cmp(i * 0.5, 2.5) }
            200.times do |i|
              out << ff(i, i + 1) << fi(i, i * 0.5) << if_(i * 0.5, i) << cmp(i, 3)
              out << ff(i * 0.5, 2) << ff(3, i * 0.25) << ff(1.5, 2.5)
            end
            out << ff(1 << 62, 1 << 62) << fi(1 << 70, 2) << if_(nil.to_a.size, 2.5)
            out.map(&:inspect).uniq.sort
        "#,
        r#"
            def ff(a, b) = [a + b, a - b, a * b, a / (b + 0.5)]
            def fi(a, b) = a * b - b
            def if_(a, b) = a / b + a
            # The shape of the issue, inlined into its caller's loop.
            def cmp(a, b, precision = 1e-10) = (a - b).abs < precision ? 0 : a <=> b
        "#,
    );
}

/// A site that took Integers in one streak before it was compiled and
/// Floats since is no mix: it keeps its float body. When the Integers
/// come back in numbers, the body's exits stamp the site and it gets its
/// three arms after all.
#[test]
fn numeric_mix_one_streak_of_integers() {
    run_test_with_prelude(
        r#"
            f = [1.5, 2.5, 0.25, 4.0]
            i = [1, 2, 3, 4]
            m = [1, 2.5, 3, 4.5]
            big = [4611686018427387903, 4611686018427387903, 2, -4611686018427387904]
            out = [run(i, 3), run(f, 400), run(i, 400), run(f, 50), run(m, 400), run(big, 40)]
            out << (run([1.5, nil, 2, 3], 8) rescue :type_error)
            out << run(i, 20) << run(f, 20)
            out.map(&:inspect)
        "#,
        r#"
            def lerp(a, b, t) = a + (b - a) * t
            def run(v, n)
              i = 0
              s = 0.0
              while i < n
                s += lerp(v[i & 3], v[(i + 1) & 3], v[(i + 2) & 3])
                i += 1
              end
              s
            end
        "#,
    );
}

/// A method small enough to be expanded into its caller without a frame:
/// its three-armed site leaves where a framed one calls the helper, until
/// an overflow or a class the arms do not know stamps it.
#[test]
fn numeric_mix_in_a_frameless_callee() {
    run_test_with_prelude(
        r#"
            m = [1.5, 2, 3, 4.5, 6, 7, 0.5, 8]
            big = 4611686018427387903
            out = []
            3.times { out << drive(m, 300) }
            out << drive([big, -big, 1.5, 2, big, 3, -big, 0.5], 200)
            out << drive([1 << 70, 2, 1.5, 3r, 4, 5, 6, 7], 100)
            out << (drive([1, 2, nil, 4, 5, 6, 7, 8], 30) rescue :type_error)
            out << drive(m, 100)
            out.map(&:inspect)
        "#,
        r#"
            def diff(a, b) = a - b
            def scale(a, b) = a * b
            def drive(v, n)
              i = 0
              s = 0
              t = 0
              while i < n
                a = v[i & 7]; b = v[(i * 3 + 1) & 7]
                s += diff(a, b)
                t = t / 2 + scale(a, b)
                i += 1
              end
              [s, t]
            end
        "#,
    );
}

/// Both forms bake in `Integer`'s and `Float`'s builtin operators, so a
/// redefinition of either has to evict them.
#[test]
fn numeric_mix_bop_redefinition_evicts() {
    run_test_once(
        r#"
            def body(x, y) = x + y
            def arms(x, y) = x - y
            def sub_f(x, y) = x - y
            out = []
            v = [1.5, 2, 4.5, 3]
            80.times do |i|
              out << body(v[i % 2] + 0.5, v[i % 4]) << arms(v[i % 4], v[(i + 1) % 4])
              out << sub_f(v[i % 4], v[(i / 2) % 2 * 2])
            end
            class Integer
              alias_method :__plus, :+
              def +(o) = o.is_a?(Float) ? :int_plus : __plus(o)
            end
            out << body(2, 1.5) << body(1.5, 2) << body(1.5, 2.5)
            class Integer
              alias_method :+, :__plus
            end
            class Float
              alias_method :__minus, :-
              def -(o) = :float_minus
            end
            out << arms(1.5, 2) << arms(2, 1.5) << arms(3, 2) << sub_f(1.5, 1.5) << sub_f(4, 1.5)
            class Float
              alias_method :-, :__minus
            end
            out << arms(1.5, 2) << sub_f(4.5, 1.5) << body(2, 1.5)
            out.map(&:inspect).uniq
        "#,
    );
}

/// More float temporaries than the register pool holds (`stress-spill-pool`
/// leaves two): the numeric unbox into a spilled register, and the three
/// arms merging with spilled operands alive around them.
#[test]
fn numeric_mix_spilled_registers() {
    run_test_with_prelude(
        r#"
            v = [1.5, 2, -0.0, 4, 0.25, 7, -3, 2.5]
            out = []
            300.times do |i|
              out << poly(v[i % 8], v[(i + 3) % 8], v[(i * 5) % 8], v[(i * 7 + 2) % 8])
              out << keep(v[i % 8] + 0.5, v[(i + 1) % 8] + 0.25, v[(i * 3) % 8], v[(i * 5 + 1) % 8])
            end
            out.map(&:inspect).uniq.sort
        "#,
        r#"
            def poly(a, b, c, d)
              t1 = a * b
              t2 = c * d
              t3 = a - d
              t4 = b + c
              t1 * t2 + t3 * t4 - (t1 - t4) * (t2 + t3) + a * a - d * d
            end
            def keep(f, g, x, y)
              p = f * g
              q = f - g
              r = f + g
              s = x * y
              t = x + y
              (p + x) * (q - y) + (r * s) - t + p * q * r
            end
        "#,
    );
}

/// A guard of a loop, then an inline body longer than a `tbz` reaches on
/// aarch64 (two-arm operators in a method inlined twice into a block that
/// is itself inlined into the loop), then the guard failing: its exit was
/// referenced before the body and can only be bound after it, so an
/// island of the body has to keep it in reach.
#[test]
fn numeric_mix_exit_across_a_large_inline_body() {
    run_test_with_prelude(
        r#"
            v = [1.5, 2, -0.0, 4, 0.25, 7, -3, 2.5]
            steps = Array.new(600, 1)
            steps[500] = 0.5
            out = []
            acc = 0
            k = 0
            while k < 600
              acc += steps[k]
              3.times do |i|
                out << poly(v[(i + k) % 8], v[(i + 3) % 8], v[(i * 5) % 8], v[(i * 7 + k) % 8])
                out << poly(v[(i + 1) % 8], v[(i + k) % 8], v[(i * 3) % 8], v[(i * 7 + 1) % 8])
              end
              k += 1
            end
            [acc, out.size, out.sum]
        "#,
        r#"
            def poly(a, b, c, d)
              t1 = a * b
              t2 = c * d
              t3 = a - d
              t4 = b + c
              t1 * t2 + t3 * t4 - (t1 - t4) * (t2 + t3) + a * a - d * d
            end
        "#,
    );
}

/// `< <= > >= == != ===` at a site whose operands mix fixnums and Floats
/// (#2812): one float compare, each operand unboxed as "a fixnum or a
/// Float" (`numeric_cmp`), as a value and feeding a branch. Every pair
/// it takes, the signed zeros and NaN, then the pairs it has to leave
/// on: a fixnum beyond 2**53, a Bignum, a Rational, `nil`.
#[test]
fn numeric_cmp_float_body() {
    run_test_with_prelude(
        r#"
            out = []
            a = [1.5, 2, -0.0, 4, 0.0, 7, Float::NAN, -3]
            b = [2.0, 0.5, 3, -0.0, 7.25, 4, 0.0, 2]
            300.times do |i|
              x = a[i % 8]; y = b[(i * 3) % 8]
              out << values(x, y) << values(y, x) << branches(x, y) << branches(y, x)
              out << recv_float(y + 0.5, x) << arg_float(x, y + 0.5) << lits(x) << lits(y) << whens(x)
            end
            out = out.uniq.map(&:inspect).sort
            # The pairs the compare leaves on.
            big = 9007199254740992
            [[big + 1, 9007199254740992.0], [9007199254740992.0, big + 1], [big, 9007199254740992.0],
             [-big - 1, -9007199254740992.0], [big - 1, 9007199254740992.0], [1 << 62, 1.5],
             [1 << 70, 1.5], [1.5, 1 << 70], [3r, 0.5], [0.5, 3r], [big + 1, big + 2]].each do |x, y|
              5.times { out << values(x, y).inspect << branches(x, y).inspect << branches(y, x).inspect }
            end
            [[nil, 1.5], [1.5, nil], [2, :a], ["s", 2.5]].each do |x, y|
              out << (begin; values(x, y); rescue => e; [e.class, e.message]; end)
              out << (begin; branches(x, y); rescue => e; [e.class, e.message]; end)
            end
            out << values(1.5, 2) << branches(2, 1.5) << recv_float(2.5, 4) << arg_float(4, 2.5)
            out
        "#,
        r#"
            def values(x, y) = [x < y, x <= y, x > y, x >= y, x == y, x != y, x === y]
            def branches(x, y)
              r = 0
              r += 1 if x < y
              r += 2 if x <= y
              r += 4 if x > y
              r += 8 unless x >= y
              r += 16 if x == y
              r += 32 if x != y
              r += 64 if x === y
              r += 128 while x > y && r < 128
              r
            end
            # The receiver is a Float the state has proven.
            def recv_float(f, x)
              s = f * 1.5
              [s < x, s >= x ? 1 : 2, s == x, s != x ? 3 : 4]
            end
            def arg_float(x, f)
              t = f + 0.5
              [x < t ? 1 : 2, x <= t, x == t ? 3 : 4, x != t]
            end
            def lits(x) = [x < 1.5, x >= 2, 0 < x, 2.5 == x, x != 0, (x > 1 ? 1 : 2), (3.0 <= x ? 3 : 4)]
            def whens(x)
              case x
              when 2 then :two
              when 0.0 then :zero
              when 1.5 then :one_and_a_half
              else :other
              end
            end
        "#,
    );
}

/// A mixed comparison that meets fixnums the float conversion would
/// round: the exit of the one compare stamps the site, and from the
/// recompile on those pairs are the helper's, with two fixnums compared
/// as fixnums when the site had seen such a pair. Nothing is rounded on
/// the way, and the site goes on answering the mix.
#[test]
fn numeric_cmp_beyond_exact_range() {
    run_test_with_prelude(
        r#"
            big = 9007199254740992
            m = [1.5, 2, big + 1, 4.0, -big - 3, 9007199254740992.0, 3, -9007199254740992.0]
            w = [1.5, 2, big + 1, 4.0, 1 << 62, 9007199254740994.0, big + 3, 0.5]
            out = []
            8.times { out << drive(m, 200) << drive_ii(w, 200) }
            out << drive([1.5, 2, 3, 4.5, 6, 7.0, 8, 0.25], 100) << drive_ii([1, 2, 3, 4.5, 6, 7.0, 8, 0.25], 100)
            out << (drive([1.5, nil, 2, 3, 4, 5, 6, 7], 20) rescue :no_method_error)
            out << drive([1 << 70, 1.5, 2, 3r, 4, 5, 6, 7.5], 100)
            out << drive(m, 50) << drive_ii(w, 50)
            out.map(&:inspect)
        "#,
        r#"
            # The receiver is a Float or a fixnum, the argument either:
            # with no fixnum-fixnum pair in `drive`, with some in `drive_ii`.
            def lt(a, b) = a < b ? 1 : 0
            def eq(a, b) = a == b
            def ne(a, b) = a != b ? 1 : 0
            def ge(a, b) = a >= b
            def drive(v, n)
              i = 0
              s = 0
              t = []
              while i < n
                a = v[i & 7]; b = v[(i * 3 + 1) & 7]
                f = a.is_a?(Float) ? a : a + 0.5
                s += lt(f, b) + ne(f, b) * 2
                t << eq(f, b) << ge(f, b) if i < 40
                i += 1
              end
              [s, t]
            end
            def lt2(a, b) = a < b ? 1 : 0
            def eq2(a, b) = a == b
            def le2(a, b) = a <= b ? 1 : 0
            def drive_ii(v, n)
              i = 0
              s = 0
              t = []
              while i < n
                a = v[i & 7]; b = v[(i * 5 + 3) & 7]
                s += lt2(a, b) + le2(b, a) * 2
                t << eq2(a, b) if i < 40
                i += 1
              end
              [s, t]
            end
        "#,
    );
}

/// A comparison compiled for one pair whose operands start to vary only
/// later: the guards of the one-pair body recompile the unit, also when
/// what arrives is two fixnums (which the interpreter answers without
/// marking the site), and a site that goes back to one class keeps
/// answering.
#[test]
fn numeric_cmp_site_compiled_before_the_mix() {
    run_test_with_prelude(
        r#"
            f = [1.5, 2.25, -0.0, 4.5, 0.0, 7.25, 1e-3, 2.5]
            m = [1.5, 2, -0.0, 4, 0, 7.25, -3, 2.5]
            i = [1, 2, 3, 4, 0, 7, -3, 5]
            out = []
            out << run_ff(f, f, 60) << run_fi(f, i, 60) << run_ii(i, i, 60) << run_loop(f, f, 60)
            out << run_ff(f, m, 300) << run_fi(f, m, 300) << run_ii(i, m, 300) << run_loop(f, m, 300)
            out << run_ff(m, m, 300) << run_fi(m, i, 300) << run_ii(m, f, 300) << run_loop(m, i, 300)
            out << run_ff(i, i, 300) << run_fi(f, f, 300) << run_ii(i, i, 300) << run_loop(i, i, 300)
            out << run_ff(f, f, 100) << run_ii([1, nil, 2, 3, 4, 5, 6, 7], [1, 2, 3, nil, 5, 6, 7, 8], 40)
            out.map(&:inspect)
        "#,
        r#"
            def ff(a, b) = a < b ? 1 : 0
            def fi(a, b) = a >= b ? 1 : 0
            def ii(a, b) = a == b ? 1 : (a != b ? 2 : 3)
            def run_ff(x, y, n)
              k = 0; s = 0
              while k < n; s += ff(x[k & 7], y[(k * 3) & 7]); k += 1; end
              s
            end
            def run_fi(x, y, n)
              k = 0; s = 0
              while k < n; s += fi(x[k & 7], y[(k * 3) & 7]); k += 1; end
              s
            end
            def run_ii(x, y, n)
              k = 0; s = 0
              while k < n; s += ii(x[k & 7], y[(k * 3) & 7]); k += 1; end
              s
            end
            # The comparison in the loop itself, its operands locals.
            def run_loop(x, y, n)
              k = 0; s = 0
              while k < n
                a = x[k & 7]; b = y[(k * 5 + 1) & 7]
                s += 1 if a < b
                s += 2 if a == b
                s += (a <= b ? a : b)
                k += 1
              end
              s
            end
        "#,
    );
}

/// The compare bakes in `Integer`'s and `Float`'s builtin operators, so
/// a redefinition of either has to evict it — for `!=`, of either `==`.
#[test]
fn numeric_cmp_bop_redefinition_evicts() {
    run_test_once(
        r#"
            def lt(x, y) = x < y ? 1 : 0
            def eq(x, y) = x == y
            def ne(x, y) = x != y ? 1 : 0
            def teq(x, y) = x === y
            out = []
            v = [1.5, 2, 4.5, 3, 2.0, 3.0]
            80.times do |i|
              x = v[i % 6]; y = v[(i * 5 + 1) % 6]
              out << lt(x, y) << eq(x, y) << ne(x, y) << teq(x, y)
            end
            class Integer
              alias_method :__lt, :<
              def <(o) = o.is_a?(Float) ? :int_lt : __lt(o)
            end
            out << lt(2, 1.5) << lt(1.5, 2) << lt(1.5, 2.5) << lt(2, 3)
            class Integer
              alias_method :<, :__lt
            end
            class Float
              alias_method :__eq, :==
              def ==(o) = :float_eq
            end
            out << eq(1.5, 2) << eq(2, 2.0) << ne(1.5, 1.5) << ne(2, 2.0) << teq(1.5, 1.5) << teq(2, 2.0)
            class Float
              alias_method :==, :__eq
            end
            class Integer
              alias_method :__teq, :===
              def ===(o) = :int_teq
            end
            out << teq(2, 2.0) << teq(2.0, 2) << eq(2, 2.0) << ne(2, 2.5) << lt(2, 2.5)
            class Integer
              alias_method :===, :__teq
            end
            out << teq(2, 2.0) << lt(1.5, 2) << eq(2.0, 2) << ne(2.0, 2)
            out.map(&:inspect).uniq
        "#,
    );
}

/// `<=>` with an argument that is a fixnum on one call and a Float on
/// the next: a Float receiver's arm unboxes either, a fixnum receiver
/// has a second arm for a Float (`cmp3_dispatch`). NaN, the fixnums the
/// conversion would round, and the arguments the call answers.
#[test]
fn numeric_cmp3_mixed_arguments() {
    run_test_with_prelude(
        r#"
            big = 9007199254740992
            f = [1.5, 2.0, -0.0, 4.5, 0.0, 7.0, Float::NAN, 2.5]
            m = [1.5, 2, -0.0, 4, 0, 7.25, -3, 2.0]
            i = [1, 2, 3, 4, 0, 7, -3, 5]
            out = []
            300.times do |k|
              out << c3(f[k % 8], m[(k * 3) % 8]) << c3(i[k % 8], m[(k * 5) % 8]) << both(m[k % 8], m[(k * 3 + 1) % 8])
              out << sort_key(f[k % 8], m[(k * 7) % 8]) << lit(m[k % 8])
            end
            out = out.uniq.map(&:inspect).sort
            [[9007199254740992.0, big + 1], [big + 1, 9007199254740992.0], [9007199254740992.0, big],
             [1.5, 1 << 62], [1 << 62, 1.5], [1.5, 1 << 70], [1 << 70, 1.5], [1.5, 3r], [3, 2r],
             [1.5, nil], [2, nil], [1.5, "a"], [2, :b], [Float::NAN, 1], [1, Float::NAN]].each do |x, y|
              4.times { out << c3(x, y).inspect << both(x, y).inspect }
            end
            out << c3(1.5, 2) << c3(2, 1.5) << both(2, 2.0)
            out
        "#,
        r#"
            def c3(a, b) = a <=> b
            def both(a, b) = [a <=> b, b <=> a]
            def sort_key(f, x)
              s = f * 2.0
              (s <=> x) == -1 ? 1 : 0
            end
            def lit(x) = [1.5 <=> x, 2 <=> x, 9007199254740993 <=> x]
        "#,
    );
}

/// More float temporaries than the register pool holds
/// (`stress-spill-pool` leaves two) around the compare: the numeric
/// unbox into a spilled register, an operand that already has its float
/// shadow from an arithmetic site (checked for the exact range from its
/// boxed value), and the arms of a stamped site merging with spilled
/// operands alive around them.
///
/// The `<=>` arms do the last at a call site: an operand of the compares
/// before it loses its register in the arm, and the bridge that gives it
/// back at the merge has a guard, whose exit must resume after the call's
/// two units (it resumed at the call's `InlineCache`, which the
/// interpreter does not run).
#[test]
fn numeric_cmp_spilled_registers() {
    run_test_with_prelude(
        r#"
            big = 9007199254740992
            v = [1.5, 2, -0.0, 4, 0.25, 7, -3, 2.5]
            w = [1.5, 2, big + 1, 4, 0.25, 9007199254740992.0, -3, big + 3]
            out = []
            300.times do |i|
              out << poly(v[i % 8], v[(i + 3) % 8], v[(i * 5) % 8], v[(i * 7 + 2) % 8])
              out << keep(v[i % 8] + 0.5, v[(i + 1) % 8] + 0.25, v[(i * 3) % 8], v[(i * 5 + 1) % 8])
            end
            200.times do |i|
              out << poly(w[i % 8], w[(i + 3) % 8], w[(i * 5) % 8], w[(i * 7 + 2) % 8])
              out << keep(v[i % 8] + 0.5, v[(i + 1) % 8] + 0.25, w[(i * 3) % 8], w[(i * 5 + 1) % 8])
            end
            out.map(&:inspect).uniq.sort
        "#,
        r#"
            def poly(a, b, c, d)
              t1 = a * b
              t2 = c * d
              t3 = a - d
              t4 = b + c
              r = t1 * t2 + t3 * t4
              r += 1.0 if a < b
              r -= t1 if c >= d
              r += t4 if a == d
              r *= 2.0 if b != c
              [r, a <= c, t2 > t3, (a <=> d)]
            end
            def keep(f, g, x, y)
              p = f * g
              q = f - g
              r = f + g
              s = x * 2.0
              t = y + 0.5
              u = p + q * r
              u += s if x < y
              u -= t if f > x
              u += p if y == x
              [u, q <= y, x != g, (f <=> y)]
            end
        "#,
    );
}

#[test]
fn binop_overflow_deopt_dirty_operand() {
    // Regression: an Add whose lhs is a *dirty* GP resident (a prior
    // binop result) must not compute in place — the overflow side-exit
    // re-homes the operand from its register, and an in-place op would
    // have clobbered it, making the interpreter re-execute the op with
    // a corrupted operand (silently wrong results).
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def drive
              res = []
              a = 3
              b = 1537228672809129300
              c = 4611686018427387000
              j = 0
              while j < 30
                res << (a * b) + c + j
                res << (a * b) - c - j
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn binop_imm_overflow_boundaries() {
    // Immediate-form Add/Sub at the fixnum limits: the folded `add reg, 2k`
    // must still overflow-deopt exactly where tagged arithmetic does.
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def drive
              res = []
              i = 4611686018427387800
              j = 0
              while j < 30
                res << i + 200            # crosses FIXNUM MAX -> bignum via deopt
                res << i + 103
                res << (-i) - 300         # crosses FIXNUM MIN
                res << i - 1
                i = i + 1
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn bignum_alternating_dispatch() {
    // 64-bit arithmetic through masks: `x` is a fixnum one iteration in
    // four and a Bignum otherwise, on both sides of `^` / `<<` / `>>`.
    // Every such site is a two-arm dispatch whose fixnum arm's exits
    // (argument guard, shift overflow) fall to the generic arm, so the
    // loop runs in compiled code without a deopt.
    run_test(
        r##"
            m = 0xffff_ffff_ffff_ffff
            x = 88172645463325252
            i = 0
            while i < 300
              x ^= (x << 13) & m
              x ^= x >> 7
              x ^= (x << 17) & m
              i += 1
            end
            x
        "##,
    );
}

#[test]
fn integer_overflow_recompiles_into_dispatch() {
    // `1 << sq` never sees a non-fixnum operand, so the interpreter
    // never marks the site; its overflow (sq >= 62) is an
    // `IntegerOverflow` exit that stamps the site and recompiles it in
    // the two-arm form. The same for a fixnum multiply that overflows
    // on most inputs, a divide by zero and a `-@` overflow neighbour.
    run_test_with_prelude(
        r##"
            res = [bits(200), hash(200)]
            [0, 3, 1 << 40].each { |d| res << (div(1 << 62, d) rescue :zero) }
            res
        "##,
        r##"
            def bits(n)
              total = 0
              i = 0
              while i < n
                b = 1 << (i & 63)
                total += b
                i += 1
              end
              total
            end
            def hash(n)
              h = 0xcbf29ce484222325 & 0x3fff_ffff_ffff_ffff
              i = 0
              while i < n
                h = ((h ^ (i & 255)) * 0x100000001b3) & 0xffff_ffff_ffff_ffff
                i += 1
              end
              h
            end
            def div(a, b)
              i = 0
              r = nil
              while i < 30
                r = a / b
                i += 1
              end
              r
            end
        "##,
    );
}

#[test]
fn dispatch_arm_float_argument_falls_to_generic() {
    // A receiver alternating Integer / Float with a stable Integer
    // argument dispatches; a Float that then shows up as the *argument*
    // misses the Integer arm's guard and takes the generic arm.
    run_test_with_prelude(
        r##"
            res = []
            xs = [3, 2.5, 7, 1.25]
            ys = [2, 2, 2, 2, 2.0, 2]
            40.times { |i| res << add(xs[i % 4], ys[i % 6]) }
            res
        "##,
        r##"
            def add(a, b) = a + b
        "##,
    );
}

#[test]
fn dispatch_arm_demoting_fixnum_float_cache() {
    // hexapdf's `float_equal`: `a - b` with a fixnum `a` and a Float `b`
    // leaves `a` as `Sf(Fixnum)` (its f64 copy cached beside the stack
    // value), and the `<` behind it is polymorphic (`abs` is an Integer
    // when both were). Under fpr pressure (`stress-spill-pool`) the
    // compare's dispatch arm demotes that cache to make room; the merge
    // target, declared before the arm, still carries it, so the arm's
    // bridge has to convert the fixnum again (`S -> Sf(Fixnum)`), where
    // it used to be an unreachable transition.
    run_test_with_prelude(
        r##"
            r = 0
            [[1.5, 2.5], [3, 2], [3, 2.5], [3.5, 2], [3, 2], [3, 2.5]].each do |a, b|
              60.times { r += 1 if float_equal(a, b) }
            end
            [[3, 2.5], [3, 2], [3, 2.5]].each do |a, b|
              60.times { r += 1 if float_equal(a, b) }
            end
            r
        "##,
        r##"
            EPS = 1e-6
            def float_equal(a, b)
              (a - b).abs < EPS
            end
        "##,
    );
}

#[test]
fn int_div_quotient_overflow() {
    // `FIXNUM_MIN / -1 = 2**62` is the one fixnum quotient outside the
    // fixnum range: the JIT's tagging shift must deopt there so the
    // interpreter promotes it, not wrap to `FIXNUM_MIN`.
    run_test_with_prelude(
        r##"
            res = []
            30.times { res << div(-(1 << 62), -1) << div(-(1 << 62), 1) << div((1 << 62) - 1, -1) << div(-7, 2) }
            res
        "##,
        r##"
            def div(a, b) = a / b
        "##,
    );
}

#[test]
fn shr_by_negative_amount_overflow() {
    // `a >> -k` is a left shift; `k == lzcnt` of the tagged value is the
    // first amount that overflows the fixnum range.
    run_test_with_prelude(
        r##"
            res = []
            30.times do
              res << shr((1 << 62) - 1, -1) << shr(1, -62) << shr(1, -61) << shr(5, -60)
              res << shr(-1, -62) << shr(-1, -61) << shr(3, -2)
            end
            res
        "##,
        r##"
            def shr(a, b) = a >> b
        "##,
    );
}

#[test]
fn integer_float_compare_exact() {
    // Integer vs Float compares exactly, even where the fixnum's f64
    // conversion rounds (|n| > 2**53).
    run_test_with_prelude(
        r##"
            xs = [1, -3, 2**53 + 1, -(2**53) - 1, 2**62 - 1, -(2**62), 2**53, 2**53 - 1]
            fs = [0.5, 9007199254740992.0, -9007199254740992.0, 4.611686018427388e18, -4.611686018427388e18, Float::NAN, Float::INFINITY]
            res = []
            30.times do
              res = []
              xs.each { |x| fs.each { |f| res << [lt(x, f), gt(x, f), eq(x, f), cmp(x, f), flt(x, f), br(x, f)] } }
              fs.each { |f| res << [lit1(f), lit2(f)] }
            end
            res
        "##,
        r##"
            def lt(a, b) = a < b
            def gt(a, b) = a > b
            def eq(a, b) = a == b
            def cmp(a, b) = a <=> b
            def flt(a, b) = b < a
            def br(a, b) = (a > b) ? 1 : 0
            def lit1(b) = (2**53 + 1) > b
            def lit2(b) = b < 9007199254740993
        "##,
    );
}

#[test]
fn binop_imm_forms() {
    // Immediate forms and their fallbacks: small consts (folded),
    // i32-boundary consts (2k just fits / just overflows i32 -> register
    // fallback), commutative const-lhs Add, and const rhs Sub.
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def drive
              res = []
              x = 1000
              j = 0
              while j < 30
                res << x + 1
                res << x - 7
                res << 1 + x
                res << x + 1073741823    # 2k == i32::MAX - 1: folded
                res << x + 1073741824    # 2k overflows i32: register form
                res << x - 1073741824
                res << x + (-5)
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn cmp_imm_forms() {
    // Immediate-form comparisons: bool results and fused compare+branch,
    // against small and i32-boundary constants (tagged 2k+1 gate).
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def drive
              res = []
              x = 500
              j = 0
              while j < 40
                res << (j < 20) << (j <= 20) << (j > 20) << (j >= 20)
                res << (j == 7) << (j != 7)
                res << (x < 1073741823) << (x < 1073741824)
                if j < 25
                  res << :lo
                else
                  res << :hi
                end
                if x == 500
                  res << :eq
                end
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn binop_shared_operand_register() {
    // `x + x` (and friends): lhs and rhs share one register, so the
    // result must NOT compute in place there (regression: the in-place
    // clobber corrupted the rhs read, yielding an untagged even value).
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def drive
              res = []
              j = 0
              while j < 30
                x = j + 3
                res << x + x << x * x << x - x << (x + x) + x
                res << (x == x) << (x < x)
                big = 4611686018427387000 + j
                res << big + big
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn binop_resident_transfer() {
    // Binding transfer: `y = x + k` where `x` is a clean live resident
    // hands x's register to y (no copy); `x` must still read correctly
    // from its home afterwards, including across an overflow deopt.
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def drive
              res = []
              j = 0
              while j < 30
                x = j * 3
                y = x + 1
                z = x + y
                w = z - j
                res << x << y << z << w
                big = 4611686018427387900 + j
                p = big + 2
                q = big + 5
                res << p << q << big
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn fused_cmpbr_bop_redefinition_evicts() {
    // Regression for the license hole the generator dispatch closed: the
    // fused compare-and-branch (`while i < n`) used to inline `Integer#<`
    // WITHOUT recording a bop_dep, so a post-warmup redefinition left the
    // compiled loop computing the builtin compare. Now the fused form
    // records the dep like every other spelling and the body is evicted.
    run_test_once(
        r##"
            def count(n)
              i = 0
              c = 0
              while i < n
                c += 1
                i += 1
              end
              c
            end
            a = []
            40.times { a << count(20) }
            class Integer
              def <(other) = false
            end
            a << count(20)
            a
        "##,
    );
}

#[test]
fn explicit_send_operator_parity() {
    // The explicit-send spelling fires the same binary generators through
    // compile_method_call (class-version + receiver guards emitted there).
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def drive
              res = []
              j = 0
              while j < 30
                res << 1.+(2)
                res << 5.-(2)
                res << 3.|(5)
                res << 4.&(6)
                res << 7.^(3)
                res << 2.0./(4)
                res << 1.==(1)
                res << 2.0.<(1)
                res << 2.!=(2)
                res << 3.>=(3.0)
                res << 1.===(1)
                res << 3.7.===(3.7)
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn mixed_numeric_pairs() {
    // Integer-op-Float and Float-op-Integer through the generators: the
    // arithmetic kinds compute in xmm (the old binop_type mixed collapse,
    // now explicit per method), comparisons in both value and fused form.
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def m(a, b)
              [a + b, a - b, a * b, a / b, a < b, a <= b, a == b, a != b, (a > b ? 1 : 0)]
            end
            def drive
              res = []
              j = 0
              while j < 30
                res << m(1, 2.0)
                res << m(2.0, 1)
                res << m(3, 4)
                res << m(2.5, 1.5)
                j = j + 1
              end
              res
            end
        "##,
    );
}

#[test]
fn float_rhs_bitop_is_method_call() {
    // `1.0 | 2` used to classify as a Float binop (the binop_type mixed
    // collapse) and reach a per-arch `unreachable!` in the FloatBinOp
    // lowering. The bitwise generators decline a Float rhs, so the site
    // takes the ordinary method call and raises NoMethodError like CRuby.
    run_test_once(
        r##"
            r = 0
            20.times do
              begin
                r = 1 | 2
                1.0 | 2
              rescue NoMethodError
                r += 1
              end
            end
            r
        "##,
    );
}

#[test]
fn case_when_numeric_teq_inline() {
    // case/when dispatches `===` on the `when` literal (the optimizable
    // TEq form): Integer#=== is an alias of `==`, Float#=== a distinct
    // FuncId with the Eq generator — both inline through the fused path.
    run_test_with_prelude(
        r##"
            drive
        "##,
        r##"
            def c(x)
              case x
              when 1 then :a
              when 2.5 then :b
              when 3 then :c
              else :d
              end
            end
            def drive
              res = []
              j = 0
              while j < 30
                res << c(1)
                res << c(2.5)
                res << c(3)
                res << c(:sym)
                j = j + 1
              end
              res
            end
        "##,
    );
}

/// `Klass === v` / `case … when Klass` with a constant class is an
/// inline superclass walk (`AsmInst::KindOfConst`): every value shape —
/// the six immediates, a Bignum, heap builtins, a plain object, a
/// subclass, an included module, an object with a singleton class, a
/// `BasicObject` — must answer as CRuby does, for both the fused
/// (`case`) and the value-producing (`===`) forms.
#[test]
fn teq_class_inline_shapes() {
    run_test(
        r#"
            module M; end
            class A; end
            class B < A; include M; end
            class C < B; end
            class Base < BasicObject; def me = 1; end
            o = Object.new
            def o.hi = 1
            vals = [1, 2**70, 1.5, :sym, nil, true, false, "s", [1], { a: 1 }, 1..2, /re/,
                    A.new, B.new, C.new, o, Base.new]
            res = []
            340.times do |i|
              v = vals[i % vals.size]
              res << (case v
                      when A then :a
                      when M then :m
                      when Integer then :int
                      when Numeric then :num
                      when Comparable then :cmp
                      when NilClass then :nil
                      when TrueClass, FalseClass then :bool
                      when BasicObject then :basic
                      else :none
                      end)
              res << (String === v) << (Object === v) << (Kernel === v) << (BasicObject === v)
              res << (A === v) << (M === v) << (Comparable === v) << (Integer === v) << (Float === v)
            end
            res.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// A class target is answered from the class displays
/// (`ClassInfoTable::displays`): one compare at the target's depth,
/// whatever the class of the value. Every way a value comes by its class
/// has to put the right display behind it — a subclass, a deep chain, a
/// class with included and prepended modules, an anonymous class, a
/// `dup` of a class, a Struct and a Data, an exception, an object with a
/// singleton class, an `extend`ed one, a class object (whose class is a
/// metaclass), a `BasicObject` — for targets at every depth, shallower
/// and deeper than the value's own class. Sites see all of them in turn,
/// so none is decided at compile time.
#[test]
fn teq_class_display_shapes() {
    run_test_with_prelude(
        r#"
            out = []
            3.times do
              VALS.each do |v|
                out << probe_case(v) << probe_values(v) << probe_core(v)
              end
            end
            out.tally.sort_by { |k, _| k.to_s }
            "#,
        r#"
            module M; end
            module P; end
            class A; end
            class B < A; include M; end
            class C < B; prepend P; end
            class D0; end
            class D1 < D0; end
            class D2 < D1; end
            class D3 < D2; end
            class D4 < D3; end
            class D5 < D4; end
            class D6 < D5; end
            class D7 < D6; end
            class D8 < D7; end
            Anon = Class.new(C)
            Dup = B.dup
            St = Struct.new(:a)
            class St2 < St; end
            Dt = Data.define(:a)
            class Err < ArgumentError; end
            class Base < BasicObject; def me = 1; end
            class Sub < String; end
            class Meta; class << self; def hi = 1; end; end
            single = C.new
            def single.hi = 1
            ext = B.new
            ext.extend(Comparable)
            ext2 = A.new
            ext2.extend(M)
            VALS = [1, 2**70, 1.5, 1.0e300, :sym, nil, true, false, "s", Sub.new, [1], { a: 1 },
                    1..2, /re/, A.new, B.new, C.new, D0.new, D3.new, D8.new, Anon.new, Dup.new,
                    St.new(1), St2.new(1), Dt.new(a: 1), Err.new, RuntimeError.new, Base.new,
                    single, ext, ext2, A, C, Meta, M, Class, single.singleton_class, Comparable,
                    proc { 1 }, 3r, 2i, Object.new]
            def probe_case(v)
              case v
              when D8 then :d8
              when D5 then :d5
              when D1 then :d1
              when Anon then :anon
              when C then :c
              when Dup then :dup
              when B then :b
              when A then :a
              when St2 then :st2
              when St then :st
              when Dt then :dt
              when Err then :err
              when StandardError then :std
              when Class then :class
              when Module then :module
              else :none
              end
            end
            def probe_values(v)
              [D0 === v, D4 === v, D8 === v, A === v, B === v, C === v, Anon === v, Dup === v,
               Struct === v, Exception === v, ArgumentError === v, Object === v, BasicObject === v]
            end
            def probe_core(v)
              case v
              when String then :str
              when Symbol then :sym
              when Integer then :int
              when Float then :flo
              when Numeric then :num
              when Array then :ary
              when Hash then :hash
              when Range then :range
              when Regexp then :re
              when Proc then :proc
              when NilClass then :nil
              when TrueClass then :true
              when FalseClass then :false
              when Object then :obj
              else :basic
              end
            end
        "#,
    );
}

/// The answers of the six immediate classes are settled when the site
/// compiles (`ImmediateIsA`), so each target tests only the tag bits that
/// tell its `true`s from its `false`s. Every target that some immediate
/// answers `true` for, and one that none does, against every immediate
/// and the heap values of the same classes (a Bignum, a Float outside the
/// flonum range), as a value and as a branch.
#[test]
fn teq_class_immediate_answers() {
    run_test_with_prelude(
        r#"
            out = []
            3.times do
              VALS.each { |v| out << values(v) << branches(v) }
            end
            out.tally.sort_by { |k, _| k.to_s }
            "#,
        r#"
            VALS = [0, -1, 2**62, -(2**80), 0.0, -2.5, 1.0e-300, Float::NAN.abs, :a, :"b c", nil, true,
                    false, "s", [], Object.new, 1r]
            def values(v)
              [Integer === v, Float === v, Symbol === v, NilClass === v, TrueClass === v,
               FalseClass === v, Numeric === v, Comparable === v, Kernel === v, Object === v,
               BasicObject === v, String === v, Enumerable === v]
            end
            def branches(v)
              r = 0
              r |= 1 if Integer === v
              r |= 2 if Float === v
              r |= 4 if Symbol === v
              r |= 8 if NilClass === v
              r |= 16 if TrueClass === v
              r |= 32 if FalseClass === v
              r |= 64 if Numeric === v
              r |= 128 if Comparable === v
              r |= 256 if Kernel === v
              r |= 512 if Object === v
              r |= 1024 if BasicObject === v
              r |= 2048 if String === v
              r |= 4096 if Enumerable === v
              r
            end
        "#,
    );
}

/// What the compiled test bakes in beyond the method resolution: the
/// immediates' answers, which an `include` into an immediate's class or
/// into one of its ancestors changes, and the target's depth, which
/// nothing changes. Modules included into the classes of the values and
/// classes created after the sites compiled are seen as they come.
#[test]
fn teq_class_display_later_changes() {
    run_test_once(
        r#"
            module Tag; end
            module Tag2; end
            class K; end
            class L < K; end
            def tag(v) = (Tag === v)
            def tag2(v) = (case v when Tag2 then 1 else 0 end)
            def k(v) = (case v when K then 1 else 0 end)
            def l(v) = (L === v)
            vals = [1, :s, nil, 1.5, "s", K.new, L.new, [1]]
            r = []
            40.times { vals.each { |v| r << tag(v) << tag2(v) << k(v) << l(v) } }
            class Integer; include Tag; end
            class NilClass; include Tag2; end
            vals.each { |v| r << tag(v) << tag2(v) << k(v) << l(v) }
            module Comparable; include Tag2; end
            class K; include Tag; end
            vals.each { |v| r << tag(v) << tag2(v) << k(v) << l(v) }
            class Late < L; end
            late = Class.new(Late)
            o = L.new
            def o.hi = 1
            e = K.new
            e.extend(Tag2)
            [Late.new, late.new, o, e, late].each { |v| r << tag(v) << tag2(v) << k(v) << l(v) }
            40.times { vals.each { |v| r << tag(v) << tag2(v) << k(v) << l(v) } }
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// A class made by `Class.allocate` has no superclass, and so no place
/// in the class displays, until its `initialize` runs; the displays are
/// rebuilt when it joins its superclass's chain, and the classes made
/// from it afterwards stand below it. (No instances, and no site that
/// names the class before its `initialize`: #2647.)
#[test]
fn teq_class_display_uninitialized_class() {
    run_test_once(
        r#"
            c = Class.allocate
            def kind(v) = (case v when Class then 1 when Module then 2 else 0 end)
            r = []
            40.times { r << kind(c) << kind(1) << kind(Kernel) }
            c.send(:initialize, String)
            K = c
            class Sub < K; end
            def probe(v) = (K === v)
            def probe2(v) = (case v when K then 1 when String then 2 else 0 end)
            40.times do
              r << probe(1) << probe("s") << probe(K) << kind(K) << kind(Sub)
              r << probe2(1) << probe2("s") << probe2(Sub) << (String === Sub) << (Class === Sub)
              r << K.superclass << Sub.superclass.equal?(K) << (K <= String) << (Sub <= String)
            end
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// The inline assumes `Klass.===` is the builtin `Module#===`; a
/// singleton `def self.===` defined *after* the site compiled must be
/// honoured (class-version guard), as must one defined before it. A
/// module included after compile is found by the walk with no
/// recompile, because the walk reads the live chain.
#[test]
fn teq_class_inline_redefinition() {
    // `run_test_once`: the script redefines `K.===` and includes a
    // module part-way, so a second run of the same text would start
    // from the redefined state (test mode compiles after 5 calls).
    run_test_once(
        r#"
            class K; end
            class K2 < K; end
            class Pre; def self.===(v) = v == :pre; end
            module Late; end
            class L; end
            def probe(v) = (case v when K then 1 else 0 end)
            def probe_pre(v) = (Pre === v)
            def probe_late(v) = (Late === v)
            r = []
            l = L.new
            60.times do
              r << probe(K2.new) << probe(1) << probe_pre(:pre) << probe_pre(Pre.new) << probe_late(l)
            end
            class K; def self.===(v) = v == :magic; end
            r << probe(K2.new) << probe(:magic) << probe(1)
            class L; include Late; end
            r << probe_late(l) << probe_late(L.new) << probe_late(1)
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// The immediate classes are walked at run time too: a module included
/// into `Integer` / `NilClass` after the site compiled is found (a
/// baked answer would survive the class-version salvage, which only
/// re-checks method resolutions).
#[test]
fn teq_class_inline_include_into_immediate() {
    run_test_once(
        r#"
            module Tagged; end
            def probe(v) = (Tagged === v)
            r = []
            40.times { r << probe(1) << probe(nil) << probe(1.5) << probe("s") }
            class Integer; include Tagged; end
            class NilClass; include Tagged; end
            r << probe(1) << probe(2**70) << probe(nil) << probe(1.5) << probe("s")
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// A subject whose class the compiler knows — a literal, a constant, a
/// value an earlier instruction guarded — decides `Klass === v` at
/// compile time (#2614): the answer is the walk's, for hits, misses,
/// modules and every `when` of a `case`.
#[test]
fn teq_class_known_subject_folds() {
    run_test_with_prelude(
        r#"
            r = []
            30.times do
              r << f_int << f_str << f_sym << f_nil << f_flo << f_big << f_true << f_obj << f_guarded(D.new) << f_guarded(3)
            end
            r.tally.sort_by { |k, _| k.to_s }
            "#,
        r#"
            module M; end
            class B; end
            class D < B; include M; def tag = :d; end
            class Integer; def tag = :i; end
            KI = 3; KS = "abc"; KF = 1.5; KB = 2**70; KO = D.new
            def f_int = [Integer === KI, String === KI, Comparable === KI, (case KI when String then 1 when Numeric then 2 else 3 end)]
            def f_str = [String === KS, Integer === KS, Comparable === KS, (case KS when Integer then 1 when String then 2 end)]
            def f_sym = [Symbol === :a, String === :a, (case :a when String, Integer then 1 when Symbol then 2 end)]
            def f_nil = [NilClass === nil, Object === nil, Integer === nil, (case nil when Integer then 1 when NilClass then 2 end)]
            def f_flo = [Float === KF, Numeric === KF, Integer === KF, Float === 1.0e300]
            def f_big = [Integer === KB, Numeric === KB, String === KB]
            def f_true = [TrueClass === true, FalseClass === true, Object === false, (case true when FalseClass then 1 when TrueClass then 2 end)]
            def f_obj = [D === KO, B === KO, M === KO, String === KO, BasicObject === KO]
            def f_guarded(v)
              t = v.tag
              [t, D === v, B === v, M === v, Integer === v, (case v when Integer then 1 when B then 2 else 3 end)]
            end
        "#,
    );
}

/// A site that has seen one class of subject guards that class and
/// folds, so the first `when` decides the whole `case` and the selected
/// body knows the class (#2614). A subject of another class leaves
/// through the guard and must get the right arm: at once, in the
/// interpreter, and after the unit is recompiled for several classes.
#[test]
fn teq_class_monomorphic_site_then_other_classes() {
    run_test_once(
        r#"
            module M; end
            class A; def name = :a; end
            class B < A; def name = :b; end
            class C; include M; def name = :c; end
            def probe(v)
              case v
              when B then [1, v.name]
              when A then [2, v.name]
              when M then [3, v.name]
              when Integer then [4, v + 1]
              when nil then [5, v]
              else [6, v]
              end
            end
            def teq(v) = [A === v, M === v, Integer === v]
            r = []
            a = A.new
            60.times { r << probe(a) << teq(a) }
            vals = [B.new, C.new, 7, 2**70, nil, :s, 1.5, "s", a, true]
            200.times { |i| v = vals[i % vals.size]; r << probe(v)[0] << teq(v) }
            60.times { r << probe(a) << teq(a) }
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// Every representation a monomorphic site can be compiled for: the
/// fixnum and flonum tags, a heap Float, a Bignum (profiled under its
/// own tag, never guarded as `Integer`), `nil`, the booleans (one
/// inline-cache class for two classes), a Symbol and a heap object.
#[test]
fn teq_class_monomorphic_site_per_representation() {
    run_test_with_prelude(
        r#"
            r = []
            [1, 1.5, 1.0e300, 2**70, nil, true, false, :sym, "str", [1], Sub.new].each_with_index do |v, i|
              40.times { r << [i, send("probe#{i}", v)] }
            end
            r.tally.sort_by { |k, _| k.to_s }
            "#,
        r#"
            class Sub < String; end
            11.times do |i|
              eval <<~RUBY
                def probe#{i}(v)
                  [Integer === v, Float === v, Numeric === v, Comparable === v, NilClass === v,
                   TrueClass === v, FalseClass === v, Symbol === v, String === v, Sub === v,
                   Array === v, Object === v,
                   (case v
                    when Integer then 1
                    when Float then 2
                    when NilClass then 3
                    when TrueClass, FalseClass then 4
                    when Symbol then 5
                    when Sub then 6
                    when String then 7
                    else 8
                    end)]
                end
              RUBY
            end
        "#,
    );
}

/// The folded answer is an assumption about the class's ancestors: a
/// module included or prepended after the site compiled, into the
/// subject's class or a superclass of it, must change the answer (the
/// class version moves, and the salvage re-walks the recorded chains
/// instead of re-stamping the unit).
#[test]
fn teq_class_fold_sees_later_include() {
    run_test_once(
        r#"
            module Late; end
            module Pre; end
            class P; end
            class Q < P; end
            KQ = Q.new
            def by_guard(v) = (case v when Late then 1 when Pre then 2 when P then 3 else 4 end)
            def by_const = [Late === KQ, Pre === KQ, P === KQ]
            def on_int(v) = (Late === v)
            r = []
            q = Q.new
            60.times { r << by_guard(q) << by_const << on_int(5) }
            class P; include Late; end
            r << by_guard(q) << by_const << on_int(5)
            class Q; prepend Pre; end
            r << by_guard(q) << by_const
            class Integer; include Late; end
            r << on_int(5) << on_int(2**70)
            60.times { r << by_guard(q) << by_const << on_int(5) }
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// An object given a singleton class after the site compiled for its
/// class is no longer of that class to the guard: `extend` and a
/// singleton `include` must be seen, for a subject that is an argument
/// and for one that is a constant.
#[test]
fn teq_class_fold_sees_later_singleton_class() {
    run_test_once(
        r#"
            module Ext; end
            class K; end
            KO = K.new
            def by_guard(v) = (case v when Ext then 1 when K then 2 else 3 end)
            def by_const = (case KO when Ext then 1 when K then 2 else 3 end)
            r = []
            o = K.new
            60.times { r << by_guard(o) << by_const }
            o.extend(Ext)
            KO.extend(Ext)
            r << by_guard(o) << by_const << by_guard(K.new)
            60.times { r << by_guard(o) << by_const << by_guard(K.new) }
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// The fold is still the builtin `Module#===`: a singleton `def self.===`
/// or a redefined `Module#===` after a monomorphic site compiled must be
/// called.
#[test]
fn teq_class_fold_redefinition() {
    run_test_once(
        r#"
            class K; end
            class L; end
            def probe(v) = (case v when K then 1 when L then 2 else 3 end)
            r = []
            k = K.new
            60.times { r << probe(k) }
            class K; def self.===(v) = false; end
            r << probe(k)
            60.times { r << probe(k) }
            class Module
              alias_method :__orig_teq, :===
              def ===(v) = self == L ? true : __orig_teq(v)
            end
            r << probe(k)
            60.times { r << probe(k) }
            class Module
              alias_method :===, :__orig_teq
            end
            r << probe(k)
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// The same in a loop compiled on its own (no method entry): the
/// subject is one class while the loop compiles and others later.
#[test]
fn teq_class_fold_in_a_loop() {
    run_test(
        r#"
            class A; end
            class B < A; end
            vals = Array.new(400) { A.new } + [B.new, 1, nil, "s", :s, 2.5] * 20
            n = 0
            i = 0
            while i < vals.size
              v = vals[i]
              n += case v
                   when B then 1
                   when A then 10
                   when Integer then 100
                   when String, Symbol then 1000
                   when nil then 10000
                   else 100000
                   end
              i += 1
            end
            n
            "#,
    );
}

/// `nil === x`, `true === x`, `false === x` and `obj === x` for an
/// object whose `==` is identity are a compare of the two words (#2630):
/// every kind of argument, at sites that see one class and several, as a
/// value and as the test of a `case`.
#[test]
fn teq_identity_receivers_inline() {
    run_test_with_prelude(
        r#"
            r = []
            vals = [nil, true, false, 1, 2**70, 1.5, :s, "s", [nil], KO, Plain.new]
            vals.each { |v| 30.times { r << on_nil(v) << on_true(v) << on_false(v) << on_obj(v) << pick(v) } }
            30.times { r << mono_nil(nil) << mono_int(7) << mono_bool(true) << mono_bool(false) << after_class("s") << after_class(nil) }
            r.tally.sort_by { |k, _| k.to_s }
            "#,
        r#"
            class Plain; end
            KO = Plain.new
            def on_nil(v) = (nil === v)
            def on_true(v) = (true === v)
            def on_false(v) = (false === v)
            def on_obj(v) = (KO === v)
            def pick(v)
              case v
              when nil then :nil
              when true then :true
              when false then :false
              when KO then :ko
              when Integer then :int
              else :other
              end
            end
            def mono_nil(v) = [nil === v, (case v when nil then 1 else 2 end)]
            def mono_int(v) = [nil === v, true === v, (case v when nil then 1 when false then 2 else 3 end)]
            def mono_bool(v) = [true === v, false === v, nil === v, (case v when true then 1 when false then 2 else 3 end)]
            def after_class(v) = (case v when String then 1 when nil then 2 when true then 3 else 4 end)
        "#,
    );
}

/// The inline `===` of `nil` / `true` / `false` is `rb_equal`: it stands
/// on the receiver's `==`, so a `==` or a `===` defined on the class
/// after a site compiled must be called, and removing it again restores
/// the builtin answer.
#[test]
fn teq_identity_receivers_redefined() {
    run_test_once(
        r#"
            class Plain; end
            KO = Plain.new
            def on_nil(v) = (case v when nil then 1 else 2 end)
            def on_true(v) = (true === v)
            def on_obj(v) = (KO === v)
            r = []
            60.times { r << on_nil(5) << on_true(5) << on_obj(5) }
            class NilClass; def ==(o) = o == 5; end
            r << on_nil(5) << on_nil(6) << on_nil(nil)
            class NilClass; remove_method :==; end
            r << on_nil(5) << on_nil(nil)
            class TrueClass; def ===(o) = o == 5; end
            r << on_true(5) << on_true(true)
            class TrueClass; remove_method :===; end
            r << on_true(5) << on_true(true)
            class Plain; def ==(o) = o == 5; end
            r << on_obj(5) << on_obj(6) << on_obj(KO)
            60.times { r << on_nil(5) << on_true(5) << on_obj(5) << on_obj(6) }
            r.tally.sort_by { |k, _| k.to_s }
            "#,
    );
}

/// The shapes the inline `===` of an identity receiver leaves to the
/// call, and the tests whose answer nobody reads: receivers of several
/// classes behind one membership guard, a splat argument, a block, and
/// `===` as a statement (a folded answer and an emitted compare alike).
#[test]
fn teq_identity_receivers_other_shapes() {
    run_test_with_prelude(
        r#"
            out = []
            90.times do |i|
              a = OBJS[i % 3]
              out << poly(a, a) << poly(a, OBJS[0]) << poly(a, i)
              out << poly_send(a, a) << poly_send(a, OBJS[1]) << poly_send(a, nil)
              out << splat([nil]) << splat([i]) << blk(nil) << blk(i)
              out << unused(i) << unused_poly(i.odd? ? i : nil)
            end
            out.tally.sort_by { |k, _| k.to_s }
            "#,
        r#"
            class P1; end
            class P2; end
            class P3; end
            OBJS = [P1.new, P2.new, P3.new]
            def poly(a, b) = (a === b)
            def poly_send(a, b) = a.===(b)
            def splat(a) = nil.===(*a)
            def blk(v) = nil.===(v) { 1 }
            def unused(v)
              nil.===(1)
              nil.===(nil)
              nil.===(v)
              nil === 1
              nil === v
              true === v
              Integer === 1
              String === v
              Comparable === v
              v.class
            end
            def unused_poly(v)
              nil === v
              Integer === v
              v.class
            end
        "#,
    );
}

/// Redefining `Module#===` itself (globally) must route every class
/// receiver back through the method, including sites already compiled
/// with the inline.
#[test]
fn teq_class_inline_module_teq_redefined() {
    run_test_once(
        r#"
            class G; end
            def probe(v) = (case v when G then :g when String then :s else :none end)
            r = []
            40.times { r << probe(G.new) << probe("x") << probe(3) }
            class Module
              alias_method :__orig_teq, :===
              def ===(v) = v == 3 ? true : __orig_teq(v)
            end
            r << probe(3) << probe(G.new) << probe("x")
            class Module
              alias_method :===, :__orig_teq
            end
            r << probe(3)
            r
            "#,
    );
}

/// A local that lives in a caller-saved register stays intact across the
/// C helper of an inlined `!~` and of an inlined `String#<=>` (#2610).
///
/// `c = a` leaves `c` in a GP register only; the generators of the two
/// methods called their helper without spilling the register file first,
/// so `c` came back as whatever the helper left in r8-r11 — for a regexp
/// match, a pointer into the subject's bytes, which then aborted the
/// process when it was used as a Value.
#[test]
fn locals_in_registers_survive_inlined_helper_calls() {
    run_test(
        r#"
        def unmatch(a, b)
          c = a
          d = b
          a !~ b
          [c, d]
        end
        def cmp(a, b)
          c = a
          d = b
          a <=> b
          [c, d]
        end
        s = "ext/ffi_c/libffi/src/tile/ffitarget.h"
        t = "ext/ffi_c/libffi/src/tile/ffitarget.c"
        re = /\.\w+$/
        res = []
        60.times do
          c, d = unmatch(s, re)
          res << (c.equal?(s) && d.equal?(re))
          c, d = unmatch(re, s)
          res << (c.equal?(re) && d.equal?(s))
          c, d = cmp(s, t)
          res << (c.equal?(s) && d.equal?(t))
          c, d = cmp(s, 1)
          res << (c.equal?(s) && d == 1)
        end
        res.tally
        "#,
    );
}
