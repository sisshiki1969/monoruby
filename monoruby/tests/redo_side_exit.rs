//! `redo` in compiled code.
//!
//! The `Redo` op (a `redo` of a `while` / `until` / `for` loop or of a
//! block) is a side exit in compiled code: the frame is written back, the
//! suspended callers of a specialized callee are converted, and the
//! interpreter resumes at the `redo` target. An iseq with a `redo` used to
//! be refused by the JIT altogether (#2650), and one that a caller
//! specialized was compiled all the same, with an exit that converted no
//! caller and wrote back only the locals (#2683). These tests pin the
//! result of an executed `redo` in every position the JIT reaches it: in
//! the unit's own body, in a specialized callee, in a loop entered through
//! the loop JIT, and in a block.
extern crate monoruby;
use monoruby::tests::*;

/// Calls enough for the caller's loop to be compiled with the callee
/// specialized in it. The thresholds only have to be reached once.
const LOOP: usize = if cfg!(feature = "gc-stress") { 30 } else { 300 };

/// #2683: the callee is specialized for `n = 7`, where its first iteration
/// folds to the `redo`, so its compiled body has no return of its own. The
/// interpreted callee must not return into the caller's compiled
/// continuation.
#[test]
fn while_redo_in_a_specialized_callee() {
    run_test(&format!(
        r#"
        def t1(n)
          a = []; i = 0; j = 0
          while (i += 1) < n
            a << i
            j += 1
            redo if j % 3 == 1
          end
          a
        end
        r = nil; i = 0
        while i < {LOOP}
          r = t1(7)
          i += 1
        end
        r2 = nil
        {LOOP}.times {{ r2 = t1(7) }}
        [r, r2, t1(1), t1(40)]
        "#
    ));
}

/// #2683: a `for` over an Integer range keeps its counter and its limit in
/// temporaries, which the exit has to write back too.
#[test]
fn for_redo_in_a_specialized_callee() {
    run_test(&format!(
        r#"
        def t4(n)
          a = []; j = 0
          for i in 0...n
            a << i
            j += 1
            redo if j % 3 == 1
          end
          a
        end
        r = nil
        {LOOP}.times {{ r = t4(7) }}
        [r, t4(0), t4(1), t4(50)]
        "#
    ));
}

/// #2685: `redo` restarts the body of a `for` with the loop variable as
/// the body left it, whether the loop is the counting loop of an Integer
/// range or an `each` with a block.
#[test]
fn for_redo_keeps_the_loop_variable() {
    run_tests(&[
        "a = []; j = 0; for i in 0..1; a << i; i = 10; j += 1; redo if j == 1; end; a",
        "a = []; j = 0; for i in [0, 1]; a << i; i = 10; j += 1; redo if j == 1; end; a",
        "a = []; j = 0; for i in 0...5; a << i; i += 100; j += 1; redo if j % 2 == 1; end; [a, i]",
    ]);
    run_test(&format!(
        r#"
        def f(n)
          a = []; j = 0
          for i in 0...n
            a << i
            i = 10
            j += 1
            redo if j % 3 == 1
          end
          a
        end
        r = nil
        {LOOP}.times {{ r = f(5) }}
        [r, f(400).sum]
        "#
    ));
}

/// The loop is entered through the loop JIT (one long call), and the
/// method through the method JIT (many short calls): the `redo` leaves
/// either and the loop's compiled code is entered again at the next back
/// edge.
#[test]
fn redo_in_the_unit_itself() {
    run_test(&format!(
        r#"
        def w(n); a = 0; i = 0; j = 0; while (i += 1) < n; a += i; j += 1; redo if j % 3 == 1; end; [a, j]; end
        def u(n); a = 0; i = 0; j = 0; until (i += 1) >= n; a += i; j += 1; redo if j % 4 == 1; end; [a, j]; end
        def pf(n); a = 0; i = 0; j = 0; begin; a += i; j += 1; redo if j % 3 == 1; i += 1; end while i < n; [a, j]; end
        def fr(n); a = 0; j = 0; for i in 0...n; a += i; j += 1; redo if j % 3 == 1; end; [a, j]; end
        r = nil
        {LOOP}.times {{ r = [w(7), u(7), pf(7), fr(7)] }}
        [r, w(3000), u(3000), pf(3000), fr(3000)]
        "#
    ));
}

/// A `redo` that is compiled and never executed costs nothing and changes
/// nothing; one behind a condition that turns true late is taken from
/// compiled code.
#[test]
fn redo_never_or_late() {
    run_test(&format!(
        r#"
        $never = false
        def dead(n); s = 0; i = 0; while i < n; s += i; redo if $never; i += 1; end; s; end
        def late(n); s = 0; i = 0; k = 0; while i < n; s += i; k += 1; redo if k == 2500; i += 1; end; [s, k]; end
        r = nil
        {LOOP}.times {{ r = [dead(9), late(9)] }}
        [r, dead(3000), late(3000)]
        "#
    ));
}

/// What the frame holds at the exit is what the interpreter reads: Floats
/// kept in registers, a literal Array the loop never needed on the heap,
/// an Integer the loop carries, and the temporaries of an enclosing
/// expression.
#[test]
fn redo_writes_the_whole_frame_back() {
    run_test(&format!(
        r#"
        def fl(n); a = []; i = 0; j = 0; x = 1.5; while (i += 1) < n; x += 0.5; a << x; j += 1; redo if j % 3 == 1; x *= 1.1; end; [a.size, x]; end
        def el(n); s = 0; i = 0; j = 0; v = [1, 2]; while (i += 1) < n; p = [i, i + 1]; s += p[0]; j += 1; redo if j % 3 == 1; s += p[1] + v[0]; end; s; end
        def tmp(n); i = 0; j = 0; s = +""; while (i += 1) < n; t = (j += 1; redo if j % 3 == 1; i.to_s); s << t; end; s; end
        def val(n); r = (i = 0; j = 0; while (i += 1) < n; j += 1; redo if j % 3 == 1; break i * 2 if i == n - 1; end); [r, j]; end
        def expr(n); [n, (i = 0; j = 0; while (i += 1) < n; j += 1; redo if j % 3 == 1; end; j), n + 1]; end
        r = nil
        {LOOP}.times {{ r = [fl(7), el(7), tmp(7), val(7), expr(7)] }}
        [r, fl(2000), el(2000), tmp(2000).size, val(2000), expr(2000)]
        "#
    ));
}

/// Nested loops with a `redo` each, and a `redo` that leaves a `begin` /
/// `ensure` region (whose `ensure` body runs first).
#[test]
fn redo_nested_and_through_ensure() {
    run_test(&format!(
        r#"
        def nest(n)
          a = []; i = 0; j = 0
          while (i += 1) < n
            k = 0
            while (k += 1) < 4
              a << [i, k]
              j += 1
              redo if j % 5 == 1
              next if k == 2
            end
            redo if j % 7 == 1
          end
          a.size
        end
        def ens(n)
          a = []; i = 0; j = 0
          while (i += 1) < n
            begin
              a << i
              j += 1
              redo if j % 3 == 1
            ensure
              a << :e
            end
          end
          a
        end
        r = nil
        {LOOP}.times {{ r = [nest(7), ens(7)] }}
        [r, nest(500), ens(500).size]
        "#
    ));
}

/// A `redo` of a block, in a block the JIT compiles on its own and in one
/// that is run by an iterator specialized into the caller, and a `while`
/// with a `redo` inside a block.
#[test]
fn redo_of_a_block() {
    run_test(&format!(
        r#"
        def bt(n); a = []; j = 0; n.times {{ |i| a << i; j += 1; redo if j % 3 == 1 }}; a; end
        def be(x); [1, 2, 3].each {{ |i| x += i; redo if x == 4 }}; x; end
        def bw(n); a = []; j = 0; [1, 2, 3].each {{ |i| k = 0; while (k += 1) < n; a << k; j += 1; redo if j % 3 == 1; end }}; a.size; end
        def bm(n); j = 0; (0...n).map {{ |i| j += 1; redo if j % 4 == 1; i * 2.5 }}; end
        r = nil
        {LOOP}.times {{ r = [bt(7), be(1), bw(7), bm(7)] }}
        [r, bt(2000).size, bw(700), bm(2000).sum]
        "#
    ));
}
