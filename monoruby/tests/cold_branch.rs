extern crate monoruby;
use monoruby::tests::*;

// Branch counts and the cold sides of frameless bodies
// (`Bytecode::cold_branch_side`, `AsmInst::ColdBranch`). A callee that needs
// a frame only on a branch side the interpreter has never seen taken is
// compiled frameless with that side left to the interpreter; the side's
// exit recompiles the unit once it is no longer rare, and a framed callee
// that could be frameless watches its rare side and recompiles once it has
// turned cold again.

#[test]
fn cold_fallthrough_fiber_yield() {
    // `Fiber.yield` is the fall-through of a fused integer compare. It is
    // pruned while it has never run, turns warm in the burst (the exit
    // recompiles, and the callee comes back framed, watching the side),
    // and cold again in the long stretch after it (the watch recompiles,
    // and the callee is frameless again).
    run_test(
        r#"
        class Clock
          def initialize = (@t = 0; @target = 2000)
          attr_accessor :target
          attr_reader :t
          def tick
            @t += 1
            Fiber.yield @t if @target <= @t
          end
          def run
            loop { tick; tick }
          end
        end
        c = Clock.new
        f = Fiber.new { c.run }
        res = [f.resume]
        80.times { |i| c.target = c.t + 7 + i % 20; res << f.resume }
        100.times { c.target = c.t + 3000; res << f.resume }
        res << c.t
        "#,
    );
}

#[test]
fn cold_taken_fiber_yield_watched() {
    // The rare side is the taken one, and not rare enough to prune when the
    // caller is first compiled: the callee is specialized framed and
    // watches it, until the long stretch makes it cold.
    run_test(
        r#"
        class Stepper
          def initialize = (@t = 0; @every = 10; @next = 10)
          attr_accessor :every
          attr_reader :t
          def step
            @t += 1
            if @t < @next
              @t
            else
              @next = @t + @every
              Fiber.yield @t
            end
          end
          def run
            i = 0
            while true
              step
              i += 1
            end
          end
        end
        s = Stepper.new
        f = Fiber.new { s.run }
        res = []
        30.times { res << f.resume }
        s.every = 4000
        30.times { res << f.resume }
        s.every = 3
        30.times { res << f.resume }
        res << s.t
        "#,
    );
}

#[test]
fn watched_side_that_stops_running() {
    // The rare side (`Fiber.yield`) runs only while the program warms up,
    // and never again after: its own stub never runs to see it turn cold,
    // so the warm side has to look at the counts (`ColdExit::Watch`'s
    // `warm_recompile`), and the long stretch recompiles `run` with `tick`
    // frameless.
    run_test(
        r#"
        class Ticker
          def initialize = (@t = 0; @target = 0; @limit = 1 << 40)
          attr_accessor :target, :limit
          attr_reader :t
          def tick
            @t += 1
            Fiber.yield @t if @target <= @t
          end
          def run
            while @t < @limit
              tick
            end
            :done
          end
        end
        k = Ticker.new
        f = Fiber.new { k.run }
        res = []
        40.times { |i| k.target = k.t + 10 + i % 5; res << f.resume }
        k.target = 1 << 40
        k.limit = k.t + 120_000
        res << f.resume
        res << k.t
        "#,
    );
}

#[test]
fn cold_taken_raise() {
    // The `raise` is the taken side of a fused compare, reached with no
    // side effect done: the exit hands the whole call back to the
    // interpreter, which raises from the callee's own frame.
    run_test(
        r#"
        def half(x)
          if x >= 0
            x / 2
          else
            raise ArgumentError, "negative: #{x}"
          end
        end
        def safe_half(x)
          half(x)
        rescue ArgumentError => e
          [e.message, e.backtrace_locations.first.label]
        end
        res = []
        600.times do |i|
          res << safe_half(i > 300 && i % 7 == 0 ? -i : i)
        end
        res
        "#,
    );
}

#[test]
fn cold_truthy_sides() {
    // Branches on a plain value (no fused compare): a cold taken side
    // (`if @open ... else`) and a cold fall-through (`unless @open`).
    run_test(
        r#"
        class Gate
          def initialize = (@open = true; @n = 0)
          attr_accessor :open
          attr_reader :n
          def pass(x)
            if @open
              @n += x
            else
              Fiber.yield x
            end
          end
          def pass2(x)
            @n += 1
            Fiber.yield(-x) unless @open
            x
          end
        end
        g = Gate.new
        f = Fiber.new do
          k = 0
          while true
            g.pass(k)
            g.pass2(k)
            k += 1
            if k % 5000 == 0
              g.open = false
            elsif k % 5000 == 2
              g.open = true
            end
          end
        end
        res = []
        12.times { res << f.resume }
        res << g.n
        "#,
    );
}

#[test]
fn cold_side_with_a_frame_needed_elsewhere() {
    // The callee needs a frame on its main path too (a call to a body too
    // large to run frameless): pruning the cold side would not help, and
    // it is not tried.
    run_test(
        r#"
        def big(x)
          a = x + 1; b = a * 2; c = b - 3; d = c + a; e = d * b
          f = e - c; g = f + d; h = g * 2; i = h - e; j = i + f
          k = j * 3; l = k - g; m = l + h; n = m * 2; o = n - i
          p = o + j; q = p * 3; r = q - k; s = r + l; t = s - m
          u = t + n; v = u - o; w = v + p; y = w - q; z = y + r
          [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, y, z].sum % 1000
        end
        def f(x)
          r = big(x)
          x > 2000 ? Fiber.yield(r) : r
        end
        fib = Fiber.new do
          s = 0
          i = 0
          while true
            s += f(i)
            i += 1
          end
        end
        fib.resume
        "#,
    );
}
