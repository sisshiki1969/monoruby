extern crate monoruby;
use monoruby::tests::*;

// Frameless callees with loops (`jitgen/compile/frameless_call.rs`, "Loops"):
// the loop head does not poll but leaves through a materializing exit when
// a poll is due, and the interpreter finishes the call in a real frame.
//
// A loop-carrying callee runs frameless only at a call site that would
// specialize it anyway (a constant or float argument, a literal block), so
// every call below passes a constant.

#[test]
fn frameless_loop_bodies() {
    run_test(
        r#"
        def sum_to(n, step)
          i = 0; s = 0
          while i < n
            s += i; i += step
          end
          s
        end
        def digits(n, base)
          c = 0
          begin
            c += 1
            n /= base
          end while n > 0
          c
        end
        def first_over(a, lim, start)
          i = start
          while i < a.size
            return a[i] if a[i] > lim
            i += 1
          end
          nil
        end
        res = []
        a = [3, 1, 4, 1, 5, 9, 2, 6]
        100.times do |k|
          res << sum_to(k % 5, 1) << digits(k * 137, 10) << first_over(a, k % 10, 0)
        end
        res
        "#,
    );
}

#[test]
fn frameless_loop_break_and_next() {
    run_test(
        r#"
        def scan(n, m)
          i = 0; s = 0
          while true
            i += 1
            next if i % m == 0
            break if i > n
            s += i
          end
          s
        end
        def until_neg(a, start)
          i = start
          until a[i] < 0
            i += 1
          end
          i
        end
        res = []
        100.times do |k|
          res << scan(k % 7, 3) << until_neg([k, 2, -1, 4], 0)
        end
        res
        "#,
    );
}

#[test]
fn frameless_loop_float_args() {
    // The float argument may travel in a register into the frameless body;
    // the loop's back edge and every exit must see the right value.
    run_test(
        r#"
        def pow_loop(x, n)
          r = 1.0
          i = 0
          while i < n
            r *= x; i += 1
          end
          r
        end
        s = 0.0
        100.times do |k|
          s += pow_loop(k * 0.5, k % 4)
        end
        s
        "#,
    );
}

#[test]
fn frameless_loop_nested_and_calls() {
    run_test(
        r#"
        class V
          def initialize(x) = @x = x
          def x = @x
        end
        def tri(n, init)
          s = init
          i = 0
          while i < n
            j = 0
            while j <= i
              s += j; j += 1
            end
            i += 1
          end
          s
        end
        def sum_x(a, init)
          s = init
          i = 0
          while i < a.size
            s += a[i].x
            i += 1
          end
          s
        end
        vs = [V.new(1), V.new(2), V.new(3)]
        res = []
        100.times do |k|
          res << tri(k % 6, 0) << sum_x(vs, 0)
        end
        res
        "#,
    );
}

#[test]
fn frameless_loop_side_effect_then_deopt() {
    // An ivar store, then a type change inside the loop: the exit after the
    // store resumes the call in the interpreter where it is.
    run_test(
        r#"
        class C
          def initialize = @n = 0
          attr_reader :n
          def bump(a, inc)
            i = 0
            while i < a.size
              @n += inc
              @n += a[i]
              i += 1
            end
            @n
          end
        end
        c = C.new
        res = []
        100.times do |k|
          a = k < 80 ? [1, 2, 3] : [1, 2.5, 3]
          res << c.bump(a, 1)
        end
        res << c.n
        res
        "#,
    );
}

#[test]
fn frameless_loop_polls_for_collection() {
    // Allocation in the loop arms the collection lane: the head leaves for
    // the interpreter, the collection runs there, and the result is the
    // same.
    run_test_once(
        r#"
        def build(n)
          i = 0
          a = nil
          while i < n
            a = [i, [i, i], i + 1]
            i += 1
          end
          a
        end
        def run
          r = nil
          k = 0
          while k < 20000
            r = build(50)
            k += 1
          end
          r
        end
        run
        "#,
    );
}

#[test]
fn frameless_loop_preempted_by_threads() {
    // Another thread arms the timeslice lane while the frameless loop runs.
    run_test_once(
        r#"
        def spin(n)
          i = 0; s = 0
          while i < n
            s += i & 7; i += 1
          end
          s
        end
        q = []
        t = Thread.new { 200.times { |i| q << spin(1000) } }
        s = 0
        2000.times { s += spin(500) }
        t.join
        [s, q.size, q.sum]
        "#,
    );
}

#[test]
fn frameless_loop_thread_raise() {
    // `Thread#raise` reaches a thread spinning in a frameless loop at its
    // next due poll, with the callee's frame in the backtrace.
    run_test_once(
        r#"
        def spin(x, lim)
          i = 0
          while i < lim
            i += x
          end
          i
        end
        def outer(lim) = spin(1, lim)
        100.times { outer(100) }
        ready = false
        t = Thread.new do
          begin
            ready = true
            outer(1 << 60)
          rescue => e
            [e.class, e.message, e.backtrace_locations.map(&:label).first(2)]
          end
        end
        Thread.pass until ready
        sleep 0.05
        t.raise(RuntimeError, "stop")
        t.value
        "#,
    );
}
