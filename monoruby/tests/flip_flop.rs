extern crate monoruby;
use monoruby::tests::*;

#[test]
fn flip_flop_inclusive() {
    run_test(
        r#"
        r = []
        10.times { |i| r << i if (i == 4)..(i == 5) }
        r
        "#,
    );
}

#[test]
fn flip_flop_exclusive() {
    run_test(
        r#"
        r = []
        10.times { |i| r << i if (i == 4)...(i == 5) }
        r
        "#,
    );
}

#[test]
fn flip_flop_single_element_inclusive() {
    run_test(
        r#"
        r = []
        10.times { |i| r << i if (i == 4)..(i == 4) }
        r
        "#,
    );
}

#[test]
fn flip_flop_single_element_exclusive() {
    // `...` does not evaluate the end condition on the turn-on
    // evaluation, so `(i == 4)...(i == 4)` stays on for the rest.
    // The site ends this snippet still on, and that state persists
    // into any re-execution of the same site by the same frame (the
    // harness's repetitions run at the top level), so run it only once.
    run_test_once(
        r#"
        r = []
        10.times { |i| r << i if (i == 4)...(i == 4) }
        r
        "#,
    );
}

#[test]
fn flip_flop_combined() {
    run_test(
        r#"
        r = []
        10.times { |i| r << i if (i == 4)..(i == 5) or (i == 7)...(i == 8) }
        r
        "#,
    );
}

#[test]
fn flip_flop_state_shared_across_invocations() {
    run_test(
        r#"
        r = []
        store_me = proc { |i| r << i if (i == 4)..(i == 7) }
        store_me[1]
        store_me[4]
        proc { store_me[1] }.call
        store_me[7]
        store_me[5]
        r
        "#,
    );
}

#[test]
fn flip_flop_lazy_end_condition() {
    run_test(
        r#"
        r = []
        calls = 0
        10.times { |i| r << i if (calls += 1; i == 4)..(i == 6) }
        [r, calls]
        "#,
    );
}

#[test]
fn flip_flop_integer_literal_compares_with_last_line_number() {
    // A bare Integer literal operand compares against `$.`, not its
    // own truthiness ($. is nil here, so this can never turn on).
    run_test(
        r#"
        r = []
        10.times { |i| r << i if 4..5 }
        r
        "#,
    );
}

#[test]
fn flip_flop_as_ternary_condition() {
    run_test(
        r#"
        from = 1
        to = 2
        [(from..to ? 3 : 4), (from...to ? 3 : 4)]
        "#,
    );
}

// A flip-flop's state belongs to the activation of the method (or class
// body, or program) it is written in, and a block's flip-flop shares its
// method's: CRuby keeps it among the special variables of the local `ep`
// (#2161). It used to be one hidden global per site, so a second call,
// a recursive call or another thread saw the state the last one left.

#[test]
fn flip_flop_state_is_per_method_activation() {
    run_test(
        r#"
        def ff(i) = ((i == 2)..(i == 5)) ? 1 : 0
        def scan(a) = a.select { |i| true if (i == 2)..(i == 9) }
        def rec(n, acc = [])
          return acc if n > 4
          acc << n if (n == 1)..(n == 9)
          rec(n + 1, acc)
        end
        [(0..6).map { |i| ff(i) }, scan([1, 2, 3]), scan([1, 4, 5]), rec(0)]
        "#,
    );
}

#[test]
fn flip_flop_state_lives_through_one_activation() {
    // Within one call the state carries across the iterations of a
    // block, of nested blocks and of a `while` loop.
    run_test(
        r#"
        def loop_ff
          r = []
          10.times { |i| r << i if (i == 3)...(i == 3) }
          i = 0
          while i < 10
            r << -i if (i == 5)..(i == 7)
            i += 1
          end
          r
        end
        def nested(a) = a.map { |x| [1].map { ((x == 2)..(x == 4)) ? x : nil } }.flatten
        [loop_ff, loop_ff, nested([1, 2, 3, 4, 5, 2, 3]), nested([3, 4])]
        "#,
    );
}

#[test]
fn flip_flop_state_of_an_escaped_block() {
    // A proc keeps the activation it was made in: each `mk` call makes a
    // fresh state, shared by every call of that proc; a `define_method`
    // body shares the class body's.
    run_test_once(
        r#"
        def mk = proc { |i| ((i == 1)..(i == 3)) ? true : false }
        pr = mk
        a = (0..5).map { |i| pr.(i) }
        pr2 = mk
        b = [2, 3].map { |i| pr2.(i) }
        class FlipFlopC
          define_method(:f) { |i| ((i == 2)..(i == 3)) ? 1 : 0 }
          X = (0..5).map { |i| ((i == 1)..(i == 2)) ? 1 : 0 }
        end
        c = [2, 0, 3, 0].map { |i| FlipFlopC.new.f(i) }
        [a, b, c, FlipFlopC::X]
        "#,
    );
}

#[test]
fn flip_flop_state_in_eval_and_threads() {
    run_test(
        r#"
        def ev(i) = eval("((i == 2)..(i == 4)) ? 1 : 0")
        def ev2 = eval("(0..6).map { |i| ((i == 2)..(i == 4)) ? 1 : 0 }")
        def th(n) = (0..n).map { |i| ((i == 1)..(i == 3)) ? 1 : 0 }
        [
          (0..5).map { |i| ev(i) }, ev2, ev2,
          [Thread.new { th(4) }, Thread.new { th(2) }].map(&:value),
        ]
        "#,
    );
}

#[test]
fn flip_flop_state_is_not_a_local_variable() {
    run_test(
        r#"
        def lv(i)
          x = ((i == 1)..(i == 2)) ? 1 : 0
          [x, local_variables, binding.local_variables, [1].map { local_variables }]
        end
        r = (0..3).map { |i| lv(i) }
        r << local_variables.grep(/ff/)
        r
        "#,
    );
}
