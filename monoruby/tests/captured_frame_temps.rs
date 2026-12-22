extern crate monoruby;
use monoruby::tests::*;

// Issue #2696: a frame captured by a Proc (a block frame or a method
// frame moved to the heap) used to be marked register by register, the
// expression temporaries included, for as long as the Proc lived. A
// temporary keeps what the last expression that used it left there, so
// the arguments of the very call the Proc was made for
// (`register(Object.new, proc { })`) were never collected.
//
// The collector now marks a captured frame's temporaries only while its
// activation runs (`Lfp::mark_running`, from the walk of the control
// frames), and `self`, the parameters and the locals alone once the
// frame is reached through a Proc, a Binding or an outer chain
// (`Lfp::mark_captured`). Everything is compared with CRuby, whose
// conservative stack scan may keep the odd object: hence the `< 10`.

const PRELUDE: &str = r##"
    require "weakref"
    module Reg
      def self.add(o, callable) = ($refs << WeakRef.new(o); $kept << callable; nil)
    end
    # Bury what the calls above left on the machine stack.
    def deep(n) = n == 0 ? nil : deep(n - 1)
    def collected
      $refs = []; $kept = []
      yield
      deep(50); GC.start
      $refs.count(&:weakref_alive?) < 10
    end
"##;

/// An object that was only an argument of the call the Proc was created
/// in dies, whatever kind of frame the Proc captured.
#[test]
fn argument_of_the_capturing_call_is_collected() {
    run_test_with_prelude(
        r##"
        k = Dm.new
        [
          collected { 50.times { in_method } },
          collected { in_block },
          collected { 50.times { in_lambda } },
          collected { 50.times { in_binding } },
          collected { 50.times { k.dm } },
          collected { 50.times { nested } },
          collected { 50.times { in_block_param } },
          collected { 50.times { with_keywords } },
        ]
        "##,
        &format!(
            "{PRELUDE}{}",
            r##"
        def in_method = Reg.add(Object.new, proc { })
        def in_block = 50.times { Reg.add(Object.new, proc { }) }
        def in_lambda = Reg.add(Object.new, -> { })
        def in_binding = Reg.add(Object.new, binding)
        class Dm; define_method(:dm) { Reg.add(Object.new, proc { }) }; end
        def nested = [1].each { [2].each { Reg.add(Object.new, proc { }) } }
        def give_back(&b) = b
        def in_block_param = Reg.add(Object.new, give_back { })
        def kw(o, callable, a: 1) = Reg.add(o, callable)
        def with_keywords = kw(Object.new, proc { }, a: Object.new)
        "##
        ),
    );
}

/// The finalizer shape of the issue: the callable handed over with the
/// object must not be what keeps the object alive.
#[test]
fn finalizer_proc_does_not_hold_its_object() {
    run_test_with_prelude(
        r##"
        [
          collected { 50.times { literal_proc } },
          collected { 50.times { block_form } },
        ]
        "##,
        &format!(
            "{PRELUDE}{}",
            r##"
        class Fin
          def self.define(o, callable = nil, &blk) = Reg.add(o, callable || blk)
        end
        def literal_proc = Fin.define(Object.new, proc { })
        def block_form = Fin.define(Object.new) { }
        "##
        ),
    );
}

/// What the captured frame can still be asked for stays: locals,
/// parameters, `self`, the block, and the outer frames' locals.
#[test]
fn locals_of_a_captured_frame_survive() {
    run_test_with_prelude(
        r##"
        procs = 20.times.map { |i| Maker.new(i).make("p#{i}", k: "k#{i}") { "b#{i}" } }
        bindings = 20.times.map { |i| with_binding("v#{i}") }
        outer = 20.times.map { |i| through_outer("o#{i}") }
        deep(50); GC.start
        junk = 2000.times.map { |i| "junk#{i}" }
        GC.start
        [
          procs.map(&:call),
          bindings.map { |b| [b.local_variable_get(:a), b.local_variable_get(:c), b.eval("a + c")] },
          outer.map(&:call),
          junk.size,
        ]
        "##,
        &format!(
            "{PRELUDE}{}",
            r##"
        class Maker
          def initialize(i) = @i = "ivar#{i}"
          def make(a, b = a + "/opt", *r, k:, &blk)
            c = a + "/local"
            proc { [@i, a, b, r, k, c, blk.call] }
          end
        end
        def with_binding(a)
          c = a + "/c"
          binding
        end
        def through_outer(a)
          c = a + "/c"
          [1].map { |x| d = "#{a}#{x}"; [2].map { |y| proc { [a, c, d, x, y] } }.first }.first
        end
        "##
        ),
    );
}

/// A captured frame that is still running keeps its temporaries: the
/// interpreter runs on the heap copy, and the operands of the
/// expression being evaluated are nowhere else.
#[test]
fn temporaries_of_a_running_captured_frame_survive() {
    run_test_with_prelude(
        r##"
        out = 30.times.map { |i| running(i) }
        out << in_a_block
        out << at_top_of_a_block { |x| x }
        out
        "##,
        r##"
        def pair(a, b, c) = [a, b, c]
        def churn
          GC.start
          200.times.map { |i| "churn#{i}" }.size
        end
        def running(i)
          pr = proc { i }
          # The first operands sit in temporaries while the later ones
          # collect and allocate.
          pair("first#{i}" + "x" * 30, churn, ["third#{i}", pr.call, (GC.start; "last#{i}")])
        end
        def in_a_block
          [1, 2].map { |i| l = -> { i }; pair("a#{i}" * 20, churn, [l.call, (GC.start; "z#{i}")]) }
        end
        def at_top_of_a_block(&blk)
          pair("held" * 20, churn, blk.call((GC.start; "arg" * 20)))
        end
        "##,
    );
}

/// The same across a fiber switch and in another thread: the suspended
/// activation is found through its own control frames.
#[test]
fn temporaries_of_a_suspended_captured_frame_survive() {
    run_test_with_prelude(
        r##"
        fibers = 10.times.map { |i| fib(i) }
        fibers.each(&:resume)
        deep(50); GC.start
        junk = 2000.times.map { |i| "junk#{i}" }
        GC.start
        out = fibers.map { |f| f.resume("resumed") }
        e = suspended_enum
        first = e.next
        GC.start
        junk2 = 2000.times.map { |i| "junk#{i}" }
        out << [first, e.next, junk.size + junk2.size]
        q1, q2 = Queue.new, Queue.new
        t = Thread.new { in_thread(q1, q2) }
        q1.pop
        GC.start
        junk3 = 2000.times.map { |i| "junk#{i}" }
        GC.start
        q2 << "woken"
        out << t.value << junk3.size
        out
        "##,
        &format!(
            "{PRELUDE}{}",
            r##"
        def pair(a, b, c) = [a, b, c]
        def fib(i)
          Fiber.new do
            pr = proc { i }
            pair("first#{i}" + "x" * 30, Fiber.yield, ["third#{i}", pr.call])
          end
        end
        def suspended_enum
          Enumerator.new do |y|
            pr = proc { y }
            y << pair("e1" * 20, (y << "yielded"; "mid"), ["e3" * 20, pr.arity])
          end
        end
        def in_thread(q1, q2)
          pr = proc { q1 }
          pair("t1" * 20, (q1 << 1; q2.pop), ["t3" * 20, pr.arity])
        end
        "##
        ),
    );
}

/// A frame with more locals than the frame's descriptor can count
/// (`Meta::temp_start` is one byte) is marked whole, as before.
#[test]
fn frame_with_many_locals() {
    let locals: String = (0..300).map(|i| format!("v{i} = \"s{i}\"; ")).collect();
    let sum: String = (0..300)
        .map(|i| format!("v{i}"))
        .collect::<Vec<_>>()
        .join(" + ");
    run_test_with_prelude(
        r##"
        prs = 5.times.map { many }
        deep(50); GC.start
        junk = 2000.times.map { |i| "junk#{i}" }
        GC.start
        prs.map { |pr| pr.call.size } << junk.size
        "##,
        &format!("{PRELUDE}\ndef many\n{locals}\nproc {{ {sum} }}\nend\n"),
    );
}
