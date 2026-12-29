//! `TracePoint` (doc/tracepoint.md): the class; the events raised from
//! the runtime's slow paths (`:raise`, `:class`, `:end`, `:thread_begin`
//! and `:thread_end`, and `:rescue`, raised by the match of a clause,
//! which only the interpreter runs); and the events of the ordinary
//! execution path (`:call`, `:return`, `:b_call`, `:b_return`, `:line`),
//! for which the interpreter runs in a trace mode and the JIT stands
//! aside. `:script_compiled` and `:fiber_switch` are raised by the
//! runtime as well (the latter from compiled code too, which tests the
//! event's bit where it yields in line). `:c_call` / `:c_return` are
//! raised by a stub every native method is called through while they
//! are traced, with the basic-op fast paths of the interpreter off, so
//! that `1 + 2` is a call of `Integer#+` as in CRuby; `set_trace_func`
//! is a TracePoint for all of its events.
//!
//! The hooks keep to the events of this file's own methods
//! (`t.path == __FILE__ && t.method_id`): a method of the core library
//! that is written in Ruby here raises `:call` where CRuby raises
//! `:c_call`, and the harness wraps the code differently on each side.

extern crate monoruby;
use monoruby::tests::*;

// --- the class ---

#[test]
fn tracepoint_new_and_enable() {
    run_test(
        r#"
        tp = TracePoint.new(:raise) { }
        r = [tp.class, tp.enabled?, tp.enable, tp.enabled?, tp.enable, tp.disable, tp.enabled?, tp.disable]
        r << tp.enable { tp.enabled? } << tp.enabled?
        tp.enable
        r << tp.disable { tp.enabled? } << tp.enabled?
        tp.disable
        r << tp.disable { 42 } << tp.enabled?
        r << TracePoint.new("raise", :class) { }.class
        r << TracePoint.stat.class
        r
        "#,
    );
}

#[test]
fn tracepoint_trace_is_enabled() {
    run_test(
        r#"
        seen = []
        tp = TracePoint.trace(:raise) { |t| seen << t.event }
        r = [tp.enabled?]
        begin; raise "x"; rescue; end
        tp.disable
        r << seen
        "#,
    );
}

#[test]
fn tracepoint_argument_errors() {
    run_test(
        r#"
        def try
          yield
        rescue Exception => e
          [e.class, e.message]
        end
        tp = TracePoint.new(:raise) { }
        r = []
        r << try { TracePoint.new(1) { } }
        r << try { TracePoint.new(:nope) { } }
        r << try { TracePoint.new(:raise) }
        r << try { TracePoint.new(:nope) }
        r << try { TracePoint.new }
        r << try { TracePoint.allocate }
        r << try { TracePoint.allow_reentry }
        r << try { TracePoint.allow_reentry { } }
        r << try { tp.enable(target_thread: 1) }
        r << try { tp.enable(target_line: 3) }
        r << try { tp.enable(target_thread: Thread.current); tp.enable(target_thread: Thread.current) }
        tp.disable
        r
        "#,
    );
}

#[test]
fn tracepoint_attributes_outside_a_hook() {
    run_test(
        r#"
        tp = TracePoint.new(:raise) { }
        %i[event path lineno method_id callee_id defined_class binding self
           raised_exception return_value parameters eval_script instruction_sequence].map do |m|
          begin
            tp.__send__(m)
          rescue => e
            [m, e.class, e.message]
          end
        end
        "#,
    );
}

#[test]
fn tracepoint_inspect() {
    run_test(
        r#"
        r = []
        tp = TracePoint.new(:raise, :class, :thread_begin) { |t| r << t.inspect.sub(/ [^ ]*:(\d+)>/, ' FILE>').sub(/#<Thread:.*/, "THREAD>") }
        r << tp.inspect
        tp.enable
        r << tp.inspect
        def tp_inspect_raiser = raise("x")
        begin; tp_inspect_raiser; rescue; end
        class TpInspected; end
        Thread.new { }.join
        tp.disable
        r
        "#,
    );
}

// --- :raise ---

#[test]
fn raise_event_attributes() {
    run_test(
        r##"
        class TpThrower
          def boom(x)
            y = x * 2
            raise ArgumentError, "boom #{x}"
          end
          alias bang boom
          def self.cls = raise(IOError, "cls")
          def inspect = "#<TpThrower>"
        end
        log = []
        base = __LINE__
        tp = TracePoint.new(:raise) do |t|
          b = t.binding
          log << [t.event, t.lineno - base < 0, t.method_id, t.callee_id, t.defined_class.inspect, t.self.inspect,
                  t.raised_exception.class, t.raised_exception.message,
                  t.method_id ? b.local_variables : [b.local_variable_defined?(:log), b.local_variable_defined?(:v)],
                  File.basename(t.path) == File.basename(__FILE__)]
        end
        tp.enable
        begin; TpThrower.new.boom(1); rescue ArgumentError; end
        begin; TpThrower.new.bang(2); rescue ArgumentError; end
        begin; TpThrower.cls; rescue IOError; end
        begin; raise "top"; rescue; end
        [3].each { |v| begin; raise "blk #{v}"; rescue; end }
        tp.disable
        log
        "##,
    );
}

#[test]
fn raise_event_in_a_native_method() {
    // The event is raised in the frame of the method written in C (Rust
    // here): its name and receiver, at the line of the Ruby caller.
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:raise) do |t|
          log << [t.method_id, t.callee_id, t.defined_class, t.self.class, t.raised_exception.class, t.lineno == $tp_line,
                  t.binding.local_variable_defined?(:log)]
        end
        tp.enable
        $tp_line = __LINE__ + 1
        begin; [[1], [1, 2]].transpose; rescue IndexError; end
        $tp_line = __LINE__ + 1
        begin; { a: 1 }.fetch(:b); rescue KeyError; end
        $tp_line = __LINE__ + 1
        begin; "abc".to_sym.to_proc.call; rescue ArgumentError; end
        $tp_line = __LINE__ + 1
        begin; Object.new.instance_variable_get("bad"); rescue NameError; end
        tp.disable
        log
        "#,
    );
}

#[test]
fn raise_event_for_a_missing_method() {
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:raise) do |t|
          log << [t.method_id, t.self.class, t.raised_exception.class, t.raised_exception.name, t.binding.class]
        end
        def tp_missing(o) = o.no_such_method
        tp.enable
        begin; tp_missing(nil); rescue NoMethodError; end
        begin; tp_missing(3); rescue NoMethodError; end
        begin; no_such_local_or_method; rescue NameError; end
        begin; NoSuchConstantForTp; rescue NameError; end
        tp.disable
        log
        "#,
    );
}

#[test]
fn raise_event_once_per_raise() {
    // Neither the end of an `ensure` nor a `rescue` clause that did not
    // match raises the event again; `raise e` and a bare `raise` do.
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:raise) { |t| log << [t.method_id, t.raised_exception.message] }
        def tp_ensure
          raise "in ensure body"
        ensure
          $tp_cleaned = true
        end
        def tp_nomatch
          tp_ensure
        rescue TypeError
          :never
        end
        def tp_reraise_obj
          tp_nomatch
        rescue => e
          raise e
        end
        def tp_reraise_bare
          tp_reraise_obj
        rescue
          raise
        end
        tp.enable
        begin; tp_reraise_bare; rescue; end
        tp.disable
        log
        "#,
    );
}

#[test]
fn raise_event_exception_classes() {
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:raise) { |t| log << [t.raised_exception.class, t.method_id] }
        tp.enable
        begin; throw :nobody_catches; rescue UncaughtThrowError; end
        begin; exit 3; rescue SystemExit; end
        begin; raise Interrupt; rescue Interrupt; end
        begin; Integer.sqrt(-1); rescue Math::DomainError; end
        r = catch(:done) { throw :done, 5 }
        tp.disable
        log << r
        "#,
    );
}

#[test]
fn raise_event_backtrace_and_errinfo() {
    // The exception a hook was handed ends up with the backtrace and the
    // cause it has without one, and `$!` is the hook's own business.
    run_test(
        r#"
        def tp_deep(n) = n == 0 ? raise("deep") : tp_deep(n - 1)
        def tp_caught
          tp_deep(3)
        rescue => e
          [e.backtrace.size, e.backtrace_locations.map(&:label), e.cause, $!.equal?(e)]
        end
        plain = tp_caught
        seen = []
        tp = TracePoint.new(:raise) do |t|
          seen << [t.raised_exception.backtrace.class, $!.class]
          begin; raise "inside"; rescue; end
        end
        tp.enable
        traced = tp_caught
        outer = begin
          begin
            raise "first"
          rescue
            raise "second"
          end
        rescue => e
          [e.message, e.cause.message]
        end
        tp.disable
        [plain == traced, seen, outer, $!]
        "#,
    );
}

#[test]
fn raise_event_hook_order_and_reentry() {
    // The most recently enabled first; nothing raised inside a hook is
    // announced unless the hook allows it; a hook can disable itself.
    run_test(
        r#"
        log = []
        a = TracePoint.new(:raise) { |t| log << [:a, t.raised_exception.message]; begin; raise "in a"; rescue; end }
        b = TracePoint.new(:raise) { |t| log << [:b, t.raised_exception.message] }
        c = TracePoint.new(:raise) do |t|
          log << [:c, t.raised_exception.message]
          c.disable
          TracePoint.allow_reentry { begin; raise "reentered"; rescue; end }
          log << [:c, :done]
        end
        a.enable
        b.enable
        c.enable
        begin; raise "one"; rescue; end
        begin; raise "two"; rescue; end
        r = [a.enabled?, b.enabled?, c.enabled?]
        a.disable
        b.disable
        [log, r]
        "#,
    );
}

#[test]
fn raise_event_hook_that_raises() {
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:raise) do |t|
          log << t.raised_exception.message
          raise TypeError, "from the hook"
        end
        def tp_victim
          raise "original"
        rescue => e
          [:rescued_in_method, e.class, e.message]
        end
        tp.enable
        r = begin
          tp_victim
        rescue TypeError => e
          [:rescued_outside, e.message, e.cause&.message]
        end
        tp.disable
        [log, r]
        "#,
    );
}

#[test]
fn raise_event_binding_writes_the_frame() {
    // The Binding is the raising frame itself, compiled or not: what the
    // hook assigns is what the frame's `rescue` reads.
    run_test(
        r#"
        def tp_patched(i)
          v = i
          raise "x" if i % 3 == 0
          v
        rescue
          v
        end
        tp = TracePoint.new(:raise) { |t| t.binding.local_variable_set(:v, -t.binding.local_variable_get(:i)) }
        tp.enable
        r = (1..40).map { |i| tp_patched(i) }
        tp.disable
        r
        "#,
    );
}

#[test]
fn raise_event_from_compiled_callers() {
    run_test(
        r#"
        def tp_leaf(a, i) = a.fetch(i)
        def tp_mid(a, i)
          local = i * 10
          tp_leaf(a, i) + local
        end
        def tp_top(a, i)
          tp_mid(a, i)
        rescue KeyError
          -1
        end
        log = []
        tp = TracePoint.new(:raise) do |t|
          b = t.binding
          log << [t.method_id, b.local_variables, b.local_variable_get(:i)]
        end
        a = { 0 => 1, 1 => 2, 2 => 3 }
        30.times { |i| tp_top(a, i % 3) }
        tp.enable
        r = (0..5).map { |i| tp_top(a, i) }
        tp.disable
        [r, log]
        "#,
    );
}

#[test]
fn raise_event_target_thread() {
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:raise) { |t| log << t.raised_exception.message }
        other = Thread.new { Thread.stop; begin; raise "other"; rescue; end }
        sleep 0.01 until other.status == "sleep"
        tp.enable(target_thread: other)
        begin; raise "main"; rescue; end
        other.run
        other.join
        tp.disable
        r = [log.dup]
        log.clear
        tp.enable { begin; raise "block"; rescue; end; Thread.new { begin; raise "elsewhere"; rescue; end }.join }
        r << log << tp.enabled?
        "#,
    );
}

#[test]
fn raise_event_hook_disabled_by_an_earlier_one() {
    // A hook an earlier hook of the same event disabled does not run.
    run_test(
        r#"
        log = []
        late = TracePoint.new(:raise) { |t| log << [:late, t.raised_exception.message] }
        early = TracePoint.new(:raise) { |t| log << [:early, t.raised_exception.message]; late.disable }
        late.enable
        early.enable
        begin; raise "one"; rescue; end
        r = [late.enabled?, early.enabled?]
        early.disable
        [log, r]
        "#,
    );
}

#[test]
fn hooks_survive_a_collection() {
    // The enabled hooks, their target thread and the event a running
    // hook is reading are roots.
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:raise) do |t|
          GC.start
          log << [t.raised_exception.message, t.self.class, t.event]
        end
        tp.enable(target_thread: Thread.current)
        GC.start
        begin; raise "kept " + "alive"; rescue; end
        tp.disable
        log
        "#,
    );
}

// --- :class / :end ---

#[test]
fn class_and_end_events() {
    run_test(
        r#"
        log = []
        base = __LINE__
        tp = TracePoint.new(:class, :end) do |t|
          log << [t.event, t.lineno - base, t.self, t.method_id, t.callee_id, t.defined_class,
                  File.basename(t.path) == File.basename(__FILE__)]
        end
        tp.enable
        class TpOuter
          X = 1
          class Inner
          end
          module Mixin; end
        end
        class TpOuter
          def m = 1
        end
        class << TpOuter
          def s = 1
        end
        Class.new { def m = 1 }
        tp.disable
        log
        "#,
    );
}

#[test]
fn class_event_parameters_and_values() {
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:class, :end) do |t|
          log << %i[return_value raised_exception parameters].map do |m|
            begin
              t.__send__(m)
            rescue => e
              e.message
            end
          end
        end
        tp.enable
        class TpValued; end
        tp.disable
        log
        "#,
    );
}

#[test]
fn class_event_hook_that_raises() {
    // The body does not run, the constant is defined all the same.
    run_test(
        r#"
        Object.__send__(:remove_const, :TpAborted) if defined?(TpAborted)
        tp = TracePoint.new(:class) { raise "no body" }
        tp.enable
        r = begin
          class TpAborted
            $tp_body_ran = true
          end
        rescue => e
          e.message
        end
        tp.disable
        [r, $tp_body_ran, defined?(TpAborted)]
        "#,
    );
}

#[test]
fn end_event_hook_that_raises() {
    // After a body that ran to its end: the exception replaces its value.
    run_test(
        r#"
        tp = TracePoint.new(:end) { raise "from end" }
        tp.enable
        r = begin
          class TpEndRaises
            :body
          end
        rescue => e
          e.message
        end
        tp.disable
        r
        "#,
    );
}

#[test]
fn end_event_on_every_way_out() {
    // `:end` is raised when the body is left by an exception or a
    // `throw` too, and after a `:class` hook that raised.
    run_test(
        r#"
        log = []
        base = __LINE__
        tp = TracePoint.new(:class, :end, :raise) { |t| log << [t.event, t.self.to_s, t.event == :end && t.self.to_s == "TpThrown" ? 0 : t.lineno - base] }
        tp.enable
        begin
          class TpBroken
            raise "in the body"
          end
        rescue
        end
        catch(:out) do
          class TpThrown
            throw :out
          end
        end
        tp.disable
        n = 0
        tp = TracePoint.new(:class, :end) { |t| log << [t.event, t.self.to_s]; raise "hook" if (n += 1) == 1 }
        tp.enable
        begin
          class TpNeverRun; $tp_never = true; end
        rescue => e
          log << e.message
        end
        tp.disable
        log << $tp_never
        "#,
    );
}

#[test]
fn end_event_hook_that_raises_while_unwinding() {
    run_test(
        r#"
        seen = []
        tp = TracePoint.new(:end) { |t| seen << $!.inspect; raise TypeError, "end hook" }
        tp.enable
        r = begin
          class TpUnwound
            raise "body"
          end
        rescue => e
          [e.class, e.message, e.cause&.message]
        end
        tp.disable
        [seen, r]
        "#,
    );
}

// --- :thread_begin / :thread_end ---

#[test]
fn thread_events() {
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:thread_begin, :thread_end) do |t|
          log << [t.event, t.self.equal?(Thread.current), t.path, t.lineno, t.method_id, t.defined_class,
                  t.binding, t.parameters]
        end
        tp.enable
        th = Thread.new { 1 + 1 }
        th.join
        Thread.new { Thread.current.kill }.join
        tp.disable
        Thread.new { }.join
        log
        "#,
    );
}

#[test]
fn thread_events_with_an_exception() {
    // The exception is raised again, and announced again, in the thread
    // that joins.
    run_test(
        r#"
        log = []
        tp = TracePoint.new(:thread_begin, :thread_end, :raise) do |t|
          log << [t.event, t.method_id, t.self.class, Thread.current == Thread.main,
                  t.event == :raise ? t.raised_exception.message : nil]
        end
        tp.enable
        th = Thread.new { Thread.current.report_on_exception = false; raise "dies" }
        r = begin
          th.join
        rescue => e
          e.message
        end
        r2 = begin
          th.value
        rescue => e
          e.message
        end
        tp.disable
        [log, r, r2]
        "#,
    );
}

// --- monoruby's own: the primitive under the debug inspector ---

#[test]
fn debug_frames_primitive() {
    // `Kernel.__debug_frames` (`rb_debug_inspector_open`): one
    // `[self, class, binding]` per frame, innermost first. The C side is
    // compared with CRuby in tests/capi/capi_trace.c.
    let v = run_test_no_result_check(
        r#"
        class DbgHolder
          def inner(x)
            y = x + 1
            Kernel.__debug_frames
          end
          def outer(x) = inner(x)
        end
        holder = DbgHolder.new
        frames = nil
        30.times { |i| frames = holder.outer(i) }
        r = []
        r << frames[0][0].equal?(holder) << frames[0][1] << frames[0][2].local_variable_get(:y)
        r << frames[1][1] << frames[1][2].local_variables
        # A method written in Rust has no Binding; the block it called
        # and the frame that called it have.
        native = catch(:x) { Kernel.__debug_frames }
        r << native.take(3).map { |_, c, b| [c, b.class] }
        # A core method written in Ruby is a Ruby frame: it has a Binding
        # and an iseq, at its own `<internal:...>` line (#2386).
        inside = nil
        [1].each { inside = Kernel.__debug_frames }
        each = inside[1]
        r << [each[1], each[2].class, each[2].source_location[0], each[3].class]
        # From a `:raise` hook: the hook's block, then the frame the event
        # stopped, which is captured as it stands.
        seen = nil
        tp = TracePoint.new(:raise) { seen = Kernel.__debug_frames }
        def dbg_raiser(n)
          local = n * 2
          raise "x"
        rescue
          local
        end
        tp.enable
        30.times { |i| dbg_raiser(i) }
        tp.disable
        raiser = seen.find { |_, _, b| b&.local_variable_defined?(:local) }
        r << raiser[2].local_variable_get(:local) << raiser[1]
        expected = [true, DbgHolder, 30, DbgHolder, [:x],
                    [[nil, Binding], [Kernel, NilClass], [nil, Binding]],
                    [Array, Binding, "<internal:array>", Integer], 58, Object]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(9));
}

// --- monoruby's own: the events of the later stages ---

// --- :call / :return / :b_call / :b_return ---

#[test]
fn call_and_return_events() {
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:call, :return) do |t|
          next unless t.path == __FILE__ && t.method_id
          e = [t.event, t.lineno - $tp_base, t.method_id, t.callee_id, t.defined_class.to_s, t.self.class.to_s, t.parameters]
          e << t.return_value if t.event == :return
          log << e
        end
        $tp_base = __LINE__
        class TpCalls
          def m(a, b = 2, *c, d:, e: 5, **f, &g)
            x = a + b
            yield x if g
            x
          end
          alias m2 m
          define_method(:dm) { |q, r = 1| q + r }
          def self.cm = 42
          def rec(n) = n == 0 ? 0 : rec(n - 1)
          def early(x)
            return :neg if x < 0
            [1, 2].each do |i|
              return i if i == x
            end
            :none
          end
          def to_s = "#<TpCalls>"
        end
        a = TpCalls.new
        tp.enable
        r = [a.m(1, d: 4) { |v| v + 1 }, a.m2(1, 2, 3, d: 1), a.dm(5), TpCalls.cm, a.rec(2),
             a.early(-1), a.early(2), a.early(9), a.__send__(:m, 3, d: 0), a.method(:m2).call(4, d: 0)]
        tp.disable
        [r, log]
        "##,
    );
}

#[test]
fn block_call_and_return_events() {
    // `next` leaves a block where it ends, `break` and a `return` where
    // they are written; a block running as a method raises both pairs.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:call, :return, :b_call, :b_return) do |t|
          next unless t.path == __FILE__ && t.method_id
          e = [t.event, t.lineno - $tp_base, t.method_id, t.parameters]
          e << t.return_value if %i[return b_return].include?(t.event)
          log << e
        end
        $tp_base = __LINE__
        def tp_each(ary)
          ary.each do |i|
            next 0 if i == 1
            return i * 10 if i == 3
            i
          end
          :done
        end
        def tp_brk(ary)
          ary.each { |i| break i if i == 2 }
        end
        def tp_lam
          add = ->(a, b = 1) { a + b }
          pr = proc { |a, (b, c), *d, k: 1, &e| next a }
          l2 = lambda do |x|
            break x * 2 if x > 0
            0
          end
          [add.(1), pr.call(7, [8, 9]), l2.call(4), l2.call(-1)]
        end
        def tp_yield
          yield 1, 2
        end
        def tp_nested
          tp_yield { |a, b| tp_yield { |c| a + b + c } }
        end
        class TpBlockMethod
          define_method(:dm) { |q, r = 1| q + r }
        end
        def tp_all = [tp_each([1, 2]), tp_each([1, 2, 3, 4]), tp_brk([1, 2, 3]), tp_lam, tp_nested, TpBlockMethod.new.dm(5)]
        tp.enable
        r = tp_all
        tp.disable
        [r, log]
        "##,
    );
}

#[test]
fn return_events_of_unwound_frames() {
    // A frame an exception or a `throw` passes through returns nil, on
    // the line it was left at: the last line of an `ensure` that ran.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:call, :return, :b_call, :b_return, :raise, :rescue) do |t|
          next unless t.path == __FILE__ && t.method_id
          e = [t.event, t.lineno - $tp_base, t.method_id]
          e << t.return_value.inspect if %i[return b_return].include?(t.event)
          e << t.raised_exception.message if %i[raise rescue].include?(t.event)
          log << e
        end
        $tp_base = __LINE__
        def tp_deep(n)
          raise ArgumentError, "deep #{n}" if n == 0
          tp_deep(n - 1)
        end
        def tp_catcher
          tp_deep(2)
        rescue ArgumentError => e
          e.message
        end
        def tp_blk
          [1].each { |i| tp_deep(0) }
        rescue => e
          :blk
        end
        def tp_ens
          tp_deep(0)
        ensure
          log_it = 1
        end
        def tp_ens2
          begin
            raise "x"
          ensure
            a = 1
            b = 2
          end
          c = 3
        end
        def tp_no_match
          begin
            raise "x"
          rescue ArgumentError
            1
          end
          2
        end
        def tp_throw
          catch(:tag) { [1].each { throw :tag, 5 } }
        end
        def tp_retry
          n = 0
          begin
            n += 1
            raise "again" if n < 3
            n
          rescue
            retry
          end
        end
        def tp_mod = (raise "m" rescue :rescued)
        def tp_all = [tp_catcher, tp_blk, (tp_ens rescue :ens), (tp_ens2 rescue :ens2),
                      (tp_no_match rescue :no_match), tp_throw, tp_retry, tp_mod]
        tp.enable
        r = tp_all
        tp.disable
        [r, log]
        "##,
    );
}

// --- :line / :rescue ---

#[test]
fn line_events() {
    // One per statement that starts on a new line; a loop's own line
    // once, however often it turns.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:line) do |t|
          next unless t.path == __FILE__ && t.method_id
          log << [t.lineno - $tp_base, t.method_id]
        end
        $tp_base = __LINE__
        def tp_lines(n)
          x = 0
          i = 0
          while i < n
            i += 1
            next if i == 1
            x += i if i.odd?
            x -= 1 unless i.odd?
          end
          y = case x
              when 0 then :zero
              when Integer
                :int
              else :other
              end
          z = if x > 100
            1
          elsif x > 1
            2
          else
            3
          end
          until i == 0 do i -= 1 end
          for k in 1..2
            x += k
          end
          w = [x, y,
               z].size
          s = "a#{x}b"; t = s.size
          begin
            x += 1
          end while x < 5
          x > 3 ? :big : :small
        end
        def tp_one(v) = v + 1
        def tp_blk
          [1, 2].map { |q|
            q + 1
          }
        end
        def tp_all = [tp_lines(3), tp_lines(0), tp_one(1), tp_blk]
        tp.enable
        r = tp_all
        tp.disable
        [r, log]
        "##,
    );
}

#[test]
fn line_events_report_the_first_line_evaluated() {
    // The line of what the statement evaluates first, which is not the
    // line it starts on for an assignment or a modifier `if` broken
    // over lines.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:line) do |t|
          next unless t.path == __FILE__ && t.method_id
          log << t.lineno - $tp_base
        end
        $tp_base = __LINE__
        def tp_first(x)
          a =
            [x].first
          @b =
            a + 1
          c = [a,
            @b].sum
          d = if
            a == 1
            2
          end
          e = (
            a
          )
          f = a ==
            1 ?
            2 : 3
          g = [
            a
          ]
          h = {
            k: a
          }
          i = -
            a
          a +=
            1
          j = a &&
            a.succ
          k = a
            .succ
            .succ
          l = a if
            a > 1
          case
          when a == 3
            1
          when a == 2
            m = 2
          end
          return a if
            m
          9
        end
        tp.enable
        r = tp_first(1)
        tp.disable
        [r, log]
        "##,
    );
}

#[test]
fn line_events_of_a_loop_in_a_block_called_from_rust() {
    // A block a Rust method calls again and again runs in a frame at the
    // same place each time: the loop it starts with is entered anew, and
    // announces its line, on every call.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:line) do |t|
          log << t.lineno - $tp_base if t.path == __FILE__
        end
        $tp_base = __LINE__
        tp.enable
        [2, 1, 3].sort_by { |x|
          while x > 0
            x -= 1
          end
          x
        }
        { a: 1, b: 2 }.each_value { |x| while x > 0
            x -= 1
          end
        }
        tp.disable
        log
        "##,
    );
}

#[test]
fn line_and_rescue_events_around_begin() {
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:line, :rescue) do |t|
          next unless t.path == __FILE__ && t.method_id
          e = [t.event, t.lineno - $tp_base]
          e << t.raised_exception.message << t.binding.local_variable_get(:x) if t.event == :rescue
          log << e
        end
        $tp_base = __LINE__
        def tp_begin(x)
          begin
            x += 1
            raise "a" if x == 2
            raise ArgumentError, "b" if x == 3
            raise TypeError, "c" if x == 4
          rescue ArgumentError
            x = -1
          rescue TypeError, IOError => e
            x = -2
          rescue => e
            x = -3
          else
            x = 0
          ensure
            x += 100
          end
          x
        end
        def tp_bare(x)
          begin; raise "one line"; rescue; end
          Integer("z") rescue 0
        end
        def tp_all = [tp_begin(0), tp_begin(1), tp_begin(2), tp_begin(3), tp_bare(0)]
        tp.enable
        r = tp_all
        tp.disable
        [r, log]
        "##,
    );
}

#[test]
fn rescue_events_of_every_clause_shape() {
    // Raised by the match of the clause, in the interpreter, whether or
    // not the frame was running compiled code: the methods are warm, and
    // no trace mode is entered for `:rescue` alone.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:rescue) do |t|
          next unless t.path == __FILE__ && t.method_id
          log << [t.lineno - $tp_base, t.method_id, t.raised_exception.class, t.raised_exception.message, t.self.class]
        end
        $tp_base = __LINE__
        class TpErr < StandardError; end
        def tp_kinds(k)
          begin
            case k
            when 0 then raise "bare"
            when 1 then raise ArgumentError, "named"
            when 2 then raise TypeError, "second of a list"
            when 3 then raise IOError, "splat"
            when 4 then raise TpErr, "subclass"
            when 5 then raise Exception, "not caught here"
            end
            :none
          rescue ArgumentError
            :arg
          rescue KeyError, TypeError => e
            e.message
          rescue *[EOFError, IOError] => e
            :splat
          rescue => e
            :bare
          end
        end
        def tp_loop_body(n)
          begin
            raise "loop"
          rescue
            i = 0
            while i < n
              i += 1
            end
            i
          end
        end
        def tp_modifier(x) = (Integer(x) rescue -1)
        def tp_retry
          n = 0
          begin
            n += 1
            raise "again #{n}" if n < 3
            n
          rescue
            retry
          end
        end
        def tp_nested
          begin
            begin
              raise "inner"
            rescue TypeError
              :wrong
            end
          rescue => e
            begin
              raise ArgumentError, "in handler"
            rescue ArgumentError => e2
              [e.message, e2.message]
            end
          end
        end
        def tp_block = [1, 2].map { |v| begin; raise "blk #{v}"; rescue => e; e.message; end }
        def tp_ensure_only
          begin
            begin
              raise "through ensure"
            ensure
              1
            end
          rescue
            :outer
          end
        end
        def tp_empty
          begin
            raise "empty clause"
          rescue
          end
        end
        def tp_hot(n)
          s = 0
          i = 0
          while i < n
            begin
              raise "hot" if i % 10 == 0
              s += i
            rescue
              s -= 1
            end
            i += 1
          end
          s
        end
        def tp_callee(x) = x.zero? ? raise("deep") : x
        def tp_caller(x)
          tp_callee(x)
        rescue => e
          e.message
        end
        def tp_all
          r = (0..4).map { |k| tp_kinds(k) }
          r << (begin; tp_kinds(5); rescue Exception => e; e.message; end)
          r << tp_loop_body(3) << tp_modifier("z") << tp_modifier("7") << tp_retry << tp_nested << tp_block
          r << tp_ensure_only << tp_empty << tp_hot(40) << tp_caller(0) << tp_caller(1)
        end
        30.times { tp_all }
        tp.enable
        r = tp_all
        tp.disable
        [r, r == tp_all, log]
        "##,
    );
}

#[test]
fn rescue_event_with_raise_binding_and_a_hook_that_raises() {
    run_test(
        r##"
        $tp_base = __LINE__
        def tp_one(x)
          y = x * 2
          begin
            raise ArgumentError, "one" if x > 0
            y
          rescue ArgumentError => e
            y + 1
          end
        end
        def tp_two(x)
          a = tp_one(x)
          begin
            raise "two"
          rescue
            [a, :two]
          end
        end
        def tp_hook_raises
          begin
            begin
              raise "first"
            rescue => e
              :not_reached
            ensure
              $tp_seen << :ensure
            end
          rescue TypeError => e
            [e.message, e.cause&.message]
          end
        end
        r = []
        30.times { tp_two(1); tp_two(0) }
        # With `:raise`, and the locals of the frame: the clause's own
        # variable is assigned by the time the event is raised.
        log = []
        tp = TracePoint.new(:raise, :rescue) do |t|
          next unless t.path == __FILE__ && t.method_id
          b = t.binding
          log << [t.event, t.lineno - $tp_base, t.method_id, t.raised_exception.message, b.local_variables,
                  (b.local_variable_get(:e)&.message if b.local_variable_defined?(:e))]
          b.local_variable_set(:y, 100) if t.event == :rescue && t.method_id == :tp_one
        end
        tp.enable { r << tp_two(1) << tp_two(0) }
        r << log
        # A hook that raises: the clause is left with its exception.
        $tp_seen = []
        tp = TracePoint.new(:rescue) do |t|
          next unless t.path == __FILE__ && t.method_id == :tp_hook_raises
          $tp_seen << t.raised_exception.message
          raise TypeError, "from hook" if t.raised_exception.message == "first"
        end
        tp.enable { r << tp_hook_raises }
        r << $tp_seen << tp_two(1)
        # A hook that rescues an exception of its own is not told about it.
        n = 0
        tp = TracePoint.new(:rescue) do |t|
          n += 1
          begin; raise "inside the hook"; rescue; end
        end
        tp.enable { r << tp_two(0) }
        r << n
        "##,
    );
}

#[test]
fn rescue_event_with_target() {
    // With a line, the line picks among the `:line`s only: another event
    // the target has somewhere is enough for `enable` to accept a line
    // nothing is raised on.
    run_test(
        r##"
        $tp_base = __LINE__
        def tp_m(x)
          y = x

          begin
            raise "z" if y
          rescue
            :r
          end
        end
        def tp_plain(x)
          x
          # nothing here
        end
        def tp_outer(x)
          tp_m(x)
          begin; raise "outer"; rescue; end
        end
        30.times { tp_outer(1) }
        r = []
        log = []
        tp = TracePoint.new(:rescue) { |t| log << [t.lineno - $tp_base, t.method_id] }
        tp.enable(target: method(:tp_m)) { tp_outer(1) }
        r << log
        try = ->(m, events, off) {
          log = []
          tp = TracePoint.new(*events) { |t| log << [t.event, t.lineno - $tp_base] }
          begin
            tp.enable(target: method(m), target_line: $tp_base + off) { send(m, 1) }
            log
          rescue ArgumentError => e
            e.message
          end
        }
        r << try.(:tp_m, [:line], 3) << try.(:tp_m, [:line, :call], 3) << try.(:tp_m, [:line, :return], 3)
        r << try.(:tp_m, [:line, :rescue], 3) << try.(:tp_m, [:line, :rescue], 6) << try.(:tp_m, [:line, :rescue], 7)
        r << try.(:tp_plain, [:line, :rescue], 3) << try.(:tp_plain, [:line, :b_call], 3)
        r << try.(:tp_plain, [:line, :call, :return], 13) << try.(:tp_plain, [:line, :call, :return], 11)
        r << try.(:tp_plain, [:line, :call, :return], 10) << try.(:tp_plain, [:line, :call, :return], 12)
        r << (begin; tp.enable(target: method(:tp_m), target_line: $tp_base + 7) { }; rescue ArgumentError => e; e.message; end)
        "##,
    );
}

#[test]
fn line_event_binding() {
    // The binding of a `:line` reads and writes the frame it stopped.
    run_test(
        r##"
        tp = TracePoint.new(:line) do |t|
          next unless t.path == __FILE__ && t.method_id == :tp_bound
          b = t.binding
          b.local_variable_set(:x, b.local_variable_get(:x) + 10) if b.local_variable_get(:x)
        end
        def tp_bound
          x = 1
          y = x
          z = x
          [x, y, z]
        end
        30.times { tp_bound }
        tp.enable
        r = tp_bound
        tp.disable
        [r, tp_bound]
        "##,
    );
}

// --- trace mode and compiled code ---

#[test]
fn events_switched_from_compiled_frames() {
    // Enabled and disabled from inside a compiled loop and a compiled
    // block: the frames on the stack go on in the interpreter, and are
    // compiled again once nothing is traced.
    run_test(
        r##"
        $tp_log = []
        $tp = TracePoint.new(:call, :return, :b_call, :b_return, :line) do |t|
          next unless t.path == __FILE__ && t.method_id
          $tp_log << [t.event, t.lineno - $tp_base, t.method_id]
        end
        $tp_base = __LINE__
        def tp_leaf(x) = x + 1
        def tp_hot(n, at)
          i = 0
          s = 0
          while i < n
            $tp.enable if i == at
            s += tp_leaf(i)
            $tp.disable if i == at + 2
            i += 1
          end
          s
        end
        def tp_blocks(n, at)
          n.times.map do |i|
            $tp.enable if i == at
            r = tp_leaf(i)
            $tp.disable if i == at + 1
            r
          end.sum
        end
        def tp_outer(n, at) = tp_hot(n, at) + tp_blocks(n, at)
        r = []
        30.times { r << tp_outer(40, -1) }
        r << tp_outer(40, 20)
        a = $tp_log.dup
        $tp_log.clear
        30.times { r << tp_outer(40, -1) }
        r << $tp_log.size
        $tp.enable
        r << tp_outer(3, -1)
        $tp.disable
        [r, a, $tp_log]
        "##,
    );
}

#[test]
fn trivial_methods_are_traced() {
    // Methods the interpreter and the JIT answer without calling
    // (a constant, an attribute, an empty body) are called in trace mode.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:call, :return) do |t|
          next unless t.path == __FILE__ && t.method_id
          log << [t.event, t.method_id, t.event == :return ? t.return_value.to_s : nil]
        end
        class TpTrivial
          def initialize; @v = 7; end
          def const = 42
          def reader = @v
          def empty; end
          def me = self
          def to_s = "TpTrivial"
        end
        def tp_trivial(o) = [o.const, o.reader, o.empty, o.me.to_s]
        o = TpTrivial.new
        r = []
        30.times { r << tp_trivial(o) }
        tp.enable
        r << tp_trivial(o) << TpTrivial.new.const
        tp.disable
        30.times { r << tp_trivial(o) }
        [r.uniq, log]
        "##,
    );
}

#[test]
fn frame_event_hooks_that_raise() {
    // The exception leaves from where the event was raised.
    run_test(
        r##"
        def tp_victim(x)
          y = x + 1
          y * 2
        end
        r = []
        %i[call line return].each do |ev|
          n = 0
          tp = TracePoint.new(ev) do |t|
            next unless t.path == __FILE__ && t.method_id == :tp_victim
            n += 1
            raise "from #{t.event} #{n}" if n == 1
          end
          tp.enable
          r << begin
            tp_victim(1)
          rescue => e
            e.message
          end
          r << tp_victim(2)
          tp.disable
        end
        r
        "##,
    );
}

#[test]
fn return_hooks_that_raise_while_unwinding() {
    // A frame left by an exception, a `return` or a `break` from a block,
    // or a `throw`: the hook's exception replaces what the frame was
    // unwinding with, and the frames below see it (their `ensure` runs,
    // their `rescue` catches it).
    run_test(
        r##"
        def tp_u1; raise "a"; end
        def tp_u2; [1].each { |x| return x }; 0; end
        def tp_u3; yield; end
        def tp_u4; tp_u3 { break 5 }; end
        def tp_u5; throw :t, 7; end
        res = []
        %i[tp_u1 tp_u2 tp_u4 tp_u5].each do |name|
          [:return, :b_return].each do |ev|
            tp = TracePoint.new(ev) do |t|
              raise "hook #{t.event} #{t.method_id}" if t.path == __FILE__ && t.method_id
            end
            begin
              r = catch(:t) { tp.enable { send(name) } }
              res << [name, ev, r]
            rescue => e
              res << [name, ev, e.class, e.message, e.cause&.message]
            end
          end
        end
        $tp_log = []
        def tp_n1; raise "inner"; ensure; $tp_log << :n1_ensure; end
        def tp_n2; tp_n1; rescue => e; $tp_log << [:n2_rescue, e.message]; :n2; end
        tp = TracePoint.new(:return) { |t| raise "hook" if t.method_id == :tp_n1 }
        x = tp.enable { tp_n2 }
        [res, x, $tp_log]
        "##,
    );
}

#[test]
fn frame_events_in_threads_and_fibers() {
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:call, :return, :b_call, :b_return) do |t|
          next unless t.path == __FILE__ && t.method_id == :tp_work
          log << [t.event, t.event.end_with?("return") ? t.return_value : nil]
        end
        def tp_work(x) = [x].map { |v| v * 2 }.first
        f = Fiber.new do |x|
          y = Fiber.yield tp_work(x)
          tp_work(y)
        end
        tp.enable
        r = [f.resume(1), f.resume(2), Thread.new { tp_work(3) }.value]
        tp.disable
        a = log.dup
        log.clear
        other = Thread.new { Thread.stop; tp_work(4) }
        sleep 0.01 until other.status == "sleep"
        tp.enable(target_thread: other)
        r << tp_work(5)
        other.run
        r << other.value
        tp.disable
        [r, a, log]
        "##,
    );
}

// --- :script_compiled ---

#[test]
fn script_compiled_method_id_of_module_eval() {
    // `module_eval` is a method of its own, not an alias of `class_eval`
    // (#2360).
    run_test_once(
        r##"
        log = []
        tp = TracePoint.new(:script_compiled) { |t| log << [t.method_id, t.callee_id] }
        tp.enable
        String.module_eval("1")
        String.class_eval("2")
        tp.disable
        log
        "##,
    );
}

#[test]
fn script_compiled_events_of_eval() {
    // After the source is compiled and before it runs, in the method
    // that compiled it: its String, the caller's line and frame.
    run_test(
        r##"
        $tp_base = __LINE__
        log = []
        tp = TracePoint.new(:script_compiled) do |t|
          next unless t.path == __FILE__
          me = t.self
          me = me.class if me.class == Object || me.class == Binding
          log << [t.event, t.eval_script, t.lineno - $tp_base, t.method_id, t.callee_id, t.defined_class.inspect, me,
                  t.binding.local_variable_defined?(:log)]
        end
        def tp_eval(src) = eval(src)
        class TpSrc; def to_str = "20 + 1"; end
        r = []
        tp.enable
        r << eval("1 + 1")
        r << eval("2", nil, "named.rb", 77)
        r << tp_eval("3")
        r << binding.eval("4")
        r << Kernel.eval("5")
        r << eval("6", binding)
        r << Object.new.instance_eval("7")
        r << String.class_eval("8")
        r << Comparable.class_eval("9")
        r << eval("eval('10') + 1")
        r << eval(TpSrc.new)
        # Not compiled: a block, a source that does not parse.
        r << Object.new.instance_eval { 11 }
        r << String.class_eval { 12 }
        r << begin; eval("1 +"); rescue SyntaxError; :syntax_error; end
        tp.disable
        r << eval("13")
        r << log
        "##,
    );
}

#[test]
fn script_compiled_events_of_files() {
    // `require` (once per feature) and `load` (every time): no String.
    run_test(
        r##"
        $tp_n = ($tp_n || 0) + 1
        dir = "/tmp/tp_script_compiled_#{$$}_#{$tp_n}"
        Dir.mkdir(dir)
        File.write("#{dir}/tp_req.rb", "$tp_ran << :req\n")
        File.write("#{dir}/tp_load.rb", "$tp_ran << :load\n")
        File.write("#{dir}/tp_bad.rb", "1 +\n")
        $tp_ran = []
        log = []
        tp = TracePoint.new(:script_compiled) do |t|
          log << [t.event, t.eval_script, t.method_id, t.defined_class, t.self == self, $tp_ran.dup]
        end
        r = []
        tp.enable
        r << require("#{dir}/tp_req")
        r << require("#{dir}/tp_req")
        r << load("#{dir}/tp_load.rb")
        r << load("#{dir}/tp_load.rb", true)
        r << begin; load("#{dir}/tp_bad.rb"); rescue SyntaxError; :syntax_error; end
        tp.disable
        r << load("#{dir}/tp_load.rb")
        Dir.children(dir).each { |f| File.delete("#{dir}/#{f}") }
        Dir.rmdir(dir)
        [r, log, $tp_ran]
        "##,
    );
}

#[test]
fn script_compiled_event_attributes_and_a_hook_that_raises() {
    run_test(
        r##"
        try = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        r = []
        # A hook that raises: the source does not run.
        ran = []
        tp = TracePoint.new(:script_compiled) { |t| raise TypeError, "hook #{t.eval_script}" }
        r << try.() { tp.enable { eval("ran << 1") } } << ran << tp.enabled?
        r << try.() { tp.enable { Object.new.instance_eval("ran << 2") } } << ran
        r << try.() { tp.enable { String.class_eval("ran << 3") } } << ran
        r << try.() { tp.enable { binding.eval("ran << 4") } } << ran
        r << try.() { tp.enable { eval("ran << 5", binding) } } << ran
        # What the event has and has not.
        tp = TracePoint.new(:script_compiled) do |t|
          r << t.inspect.sub(/\A#<TracePoint:script_compiled .*:\d+>\z/, "ok")
          r << try.() { t.return_value } << try.() { t.raised_exception } << try.() { t.parameters }
          r << t.callee_id << t.binding.class
        end
        tp.enable { eval("1") }
        r << try.() { tp.eval_script }
        other = TracePoint.new(:raise) { |t| r << try.() { t.eval_script } << try.() { t.instruction_sequence } }
        other.enable { raise "x" rescue nil }
        # Nothing in a target raises it.
        def tp_target = eval("1")
        r << try.() { tp.enable(target: method(:tp_target)) { } }
        both = TracePoint.new(:script_compiled, :call) { |t| r << t.event }
        both.enable(target: method(:tp_target)) { tp_target }
        # Events of the hooks' own evals are not raised.
        n = 0
        quiet = TracePoint.new(:script_compiled) { |t| n += 1; eval("1") }
        quiet.enable { eval("2"); eval("3") }
        r << n
        "##,
    );
}

// The same description of an instruction sequence on both sides: CRuby's
// `RubyVM::InstructionSequence` through `to_a`, monoruby's through the
// methods the debug gem calls (there is no `RubyVM` here).
const ISEQ_DESC: &str = r##"
def tp_iseq_desc(is, out = [], depth = 0)
  lines = {}
  if defined?(RubyVM::InstructionSequence)
    a = is.to_a
    line = 0
    a[13].each do |e|
      case e
      when Integer then line = e
      when Symbol then (lines[line] = [e, *lines[line]]) if e.to_s.start_with?("RUBY_EVENT_")
      end
    end
    type, cl = a[9], a[4][:code_location]
    params = a[10][0...a[4][:arg_size]].select { _1.is_a?(Symbol) && !%i[* ** &].include?(_1) }
  else
    is.traceable_lines_norec(lines)
    type, cl, params = is.type, is.code_location, is.parameters_symbols
  end
  path = is.path.start_with?("(eval at ") ? "(eval)" : File.basename(is.path)
  out << [depth, type, path, File.basename(is.absolute_path || "-"), is.label,
          is.base_label, is.first_lineno, cl, params, lines]
  is.each_child { |c| tp_iseq_desc(c, out, depth + 1) }
  out
end
"##;

#[test]
fn script_compiled_instruction_sequence() {
    // The instruction sequence of a loaded file and of an `eval`, and the
    // ones inside them: their kinds, places, parameters and the lines
    // their events can be raised at.
    run_test_once(&format!(
        r##"
        {ISEQ_DESC}
        dir = "/tmp/tp_iseq_#{{$$}}"
        Dir.mkdir(dir)
        File.write("#{{dir}}/tp_iseq.rb", <<~'SRC')
          class TpIseqCalc
            def foo(a, b = 1, *r, k:, **kw, &blk)
              x = a * 2
              [1, 2].each do |i|
                x += i
              end
              x + 1
            end
          end
          def tp_iseq_bar = 1
          def tp_iseq_empty
          end
          def tp_iseq_qux
            [1].each do |x|
              y = x
            end
            :ok
          end
        SRC
        seen = []
        tp = TracePoint.new(:script_compiled) {{ |t| seen << t.instruction_sequence }}
        tp.enable
        load("#{{dir}}/tp_iseq.rb")
        eval("1.times {{ |j| j + 1 }}\ndef tp_iseq_in_eval(z) = z")
        tp.disable
        File.delete("#{{dir}}/tp_iseq.rb")
        Dir.rmdir(dir)
        seen.map {{ tp_iseq_desc(_1) }}
        "##
    ));
}

#[test]
fn hook_caller_locations_report_the_traced_line() {
    // Inside a hook, the frame the event stopped is at the event's line,
    // as `caller_locations` and `caller` see it.
    run_test_once(
        r##"
        $tp_base = __LINE__
        def tp_cl_empty
        end
        def tp_cl_sum
          a = 1
          b = 2
          a + b
        end
        def tp_cl_rescue
          [1].each do |x|
            y = x
          end
          raise "e"
        rescue => e
          :ok
        end
        out = []
        tp = TracePoint.new(:call, :line, :return, :b_call, :b_return, :raise, :rescue) do |t|
          next unless t.path == __FILE__ && t.method_id
          out << [t.event, t.lineno - $tp_base, caller_locations(1, 1)[0].lineno - $tp_base,
                  caller(1, 1)[0][/:(\d+):/, 1].to_i - $tp_base]
        end
        tp.enable
        tp_cl_empty
        tp_cl_sum
        tp_cl_rescue
        tp.disable
        out
        "##,
    );
}

#[test]
fn line_events_of_a_loaded_file() {
    // The first line of a `load`ed or `require`d file, or of an `eval`,
    // raises `:line` too.
    run_test_once(
        r##"
        dir = "/tmp/tp_line_load_#{$$}"
        Dir.mkdir(dir)
        File.write("#{dir}/tp_line_a.rb", "x = 1\ny = x + 1\n")
        File.write("#{dir}/tp_line_b.rb", "$tp_line_b = 3\n")
        log = []
        tp = TracePoint.new(:line) { |t| log << [File.basename(t.path), t.lineno] if t.path.start_with?(dir) }
        tp.enable
        load("#{dir}/tp_line_a.rb")
        require("#{dir}/tp_line_b")
        tp.disable
        tp = TracePoint.new(:line) { |t| log << [:eval, t.lineno] if t.path.start_with?("(eval at ") }
        tp.enable
        eval("a = 1\nb = a + 1")
        eval("c = 2", nil, "(eval at named)", 10)
        tp.disable
        Dir.children(dir).each { |f| File.delete("#{dir}/#{f}") }
        Dir.rmdir(dir)
        log
        "##,
    );
}

#[test]
fn instruction_sequences_for_the_debugger() {
    // monoruby's own: what stands for `RubyVM::InstructionSequence`
    // (`TracePoint::InstructionSequence`), and what the debug gem's load
    // hook adds (`ObjectSpace.each_iseq`, `DEBUGGER__::RubyVM`).
    let v = run_test_no_result_check(
        r#"
        r = []
        def tp_dbg_target(a)
          b = a + 1
          b * 2
        end
        is = TracePoint::InstructionSequence.of(method(:tp_dbg_target))
        r << is.equal?(TracePoint::InstructionSequence.of(method(:tp_dbg_target)))
        r << [is.label, is.first_lineno - __LINE__, is.type, is.path == __FILE__]
        r << is.inspect.start_with?("<TracePoint::InstructionSequence:tp_dbg_target@")
        r << (TracePoint::InstructionSequence.new rescue :no_new)
        r << (TracePoint::InstructionSequence.of(1) rescue $!.class)
        r << TracePoint::InstructionSequence.of(proc { 1 }).type
        r << TracePoint::InstructionSequence.of(method(:puts))
        # `enable(target: iseq)`, as a breakpoint on a method line.
        seen = []
        tp = TracePoint.new(:line) { |t| seen << t.lineno - __LINE__ }
        tp.enable(target: is, target_line: is.first_lineno + 2) do
          tp_dbg_target(1)
          [1].each { |x| x }
        end
        r << seen
        # The debug gem's hook.
        r << defined?(ObjectSpace.each_iseq)
        module DEBUGGER__; end
        require "monoruby_hooks/debug_session"
        r << ObjectSpace.each_iseq.any? { _1.equal?(is) }
        r << ObjectSpace.each_iseq.none? { _1.path.include?("/builtins/") }
        # A core method written in Ruby has one, as CRuby's `Kernel#tap` has.
        tap = TracePoint::InstructionSequence.of(Kernel.instance_method(:tap))
        r << [tap.path, tap.absolute_path, tap.label, tap.type]
        r << ObjectSpace.each_iseq.any? { _1.path == "<internal:kernel>" }
        r << DEBUGGER__.module_eval("RubyVM::InstructionSequence").equal?(TracePoint::InstructionSequence)
        r << defined?(::RubyVM)
        expected = [true, ["tp_dbg_target", -6, :method, true], true, :no_new, TypeError, :block, nil,
                    [-12], nil, true, true, ["<internal:kernel>", nil, "tap", :method], true, true, nil]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(15));
}

#[test]
fn objspace_allocation_info_without_tracing() {
    // `require "objspace"` loads; nothing is traced, so every allocation
    // question answers nil, as on CRuby.
    run_test_once(
        r##"
        require "objspace"
        o = Object.new
        [ObjectSpace.allocation_sourcefile(o), ObjectSpace.allocation_sourceline(o),
         ObjectSpace.allocation_class_path(o), ObjectSpace.allocation_method_id(o),
         ObjectSpace.allocation_generation(o)]
        "##,
    );
}

#[test]
fn objspace_stubs() {
    // What is compared is that each function is there, takes CRuby's
    // arguments and answers with the same kind of value. What the values
    // are is in `tests/objspace.rs`.
    run_test_once(
        r##"
        require "objspace"
        o = ObjectSpace
        err = ->(&b) { b.call rescue [$!.class.to_s, $!.message] }
        counts = %i[count_objects_size count_symbols count_nodes
                    count_tdata_objects count_imemo_objects]
        h = {}
        [
          [nil, true, 1, :a, 1.5].map { |v| o.memsize_of(v) },
          [Object.new, "a", [], 2**64].map { |v| o.memsize_of(v) > 0 },
          o.memsize_of_all.class, o.memsize_of_all(String).class, err.() { o.memsize_of_all(3) },
          counts.map { |m| [o.send(m).class.to_s, o.send(m, h).equal?(h), err.() { o.send(m, 3) }] },
          o.reachable_objects_from(1), o.reachable_objects_from("a").class,
          o.reachable_objects_from_root.class,
          o.internal_class_of("a"), err.() { o.internal_super_of(1) },
          o.trace_object_allocations { 3 },
          o.trace_object_allocations_start, o.trace_object_allocations_stop,
          o.trace_object_allocations_clear,
          %i[dump dump_all dump_shapes].map { |m| o.method(m).parameters },
          (o.singleton_methods - Object.singleton_methods).grep(/\A[a-z]/).sort,
        ]
        "##,
    );
    run_test_no_result_check(
        r##"
        require "objspace"
        raise unless ObjectSpace.internal_super_of(String) == Object
        raise unless ObjectSpace.internal_super_of(Kernel).nil?
        begin
          ObjectSpace.dump_shapes
          raise "dump_shapes did not raise"
        rescue NotImplementedError
        end
        "##,
    );
}

// --- :fiber_switch ---

#[test]
fn fiber_switch_events() {
    // In the fiber switched to, right after the switch: a starting fiber
    // has no frame yet, any other is inside the method it switched away
    // in.
    run_test(
        r##"
        $tp_base = __LINE__
        main = Fiber.current
        names = {}.compare_by_identity
        names[main] = :main
        log = []
        tp = TracePoint.new(:fiber_switch) do |t|
          log << [names[Fiber.current], t.lineno.zero? ? 0 : t.lineno - $tp_base, t.method_id, t.callee_id,
                  t.defined_class.inspect, t.self == Thread.current, t.path == __FILE__, t.parameters]
        end
        def tp_drive(f) = [f.resume(1), f.resume(10), f.resume(100)]
        f1 = Fiber.new do |x|
          y = Fiber.yield(x + 1)
          z = Fiber.yield(y + 1)
          [:done, z]
        end
        names[f1] = :f1
        r = []
        tp.enable
        r << tp_drive(f1)
        tp.disable
        a = log.dup
        log.clear
        # transfer, an exception that ends a fiber, Fiber#raise
        f2 = Fiber.new do
          f3 = Fiber.new { main.transfer(:from_f3) }
          names[f3] = :f3
          f3.transfer
        end
        names[f2] = :f2
        f4 = Fiber.new { raise "boom" }
        names[f4] = :f4
        f5 = Fiber.new do
          begin
            Fiber.yield 1
          rescue => e
            Fiber.yield e.message
          end
          :f5_done
        end
        names[f5] = :f5
        tp.enable
        r << f2.transfer
        r << begin; f4.resume; rescue => e; e.message; end
        r << f5.resume << f5.raise("in") << f5.resume
        tp.disable
        b = log.dup
        log.clear
        # in another thread, and with the hook kept to one thread
        tp.enable
        r << Thread.new { names[Fiber.current] = :t_main; g = Fiber.new { Fiber.yield 5; 6 }; names[g] = :g; [g.resume, g.resume] }.value
        tp.disable
        c = log.dup
        log.clear
        f6 = Fiber.new { Fiber.yield 7; 8 }
        names[f6] = :f6
        other = Thread.new { Thread.stop; h = Fiber.new { 9 }; names[h] = :h; h.resume }
        sleep 0.01 until other.status == "sleep"
        tp.enable(target_thread: other)
        r << f6.resume
        other.run
        r << other.value
        tp.disable
        [r, a, b, c, log]
        "##,
    );
}

#[test]
fn fiber_switch_events_from_compiled_code() {
    // `Fiber.yield` is compiled in line, with no frame: the event is the
    // same, and a hook turned on while the fiber is suspended in the
    // compiled yield is called when it is back.
    run_test(
        r##"
        $tp_base = __LINE__
        def tp_body(x)
          y = Fiber.yield(x + 1)
          z = Fiber.yield(y + 1)
          [:done, z]
        end
        def tp_drive(f) = [f.resume(1), f.resume(10), f.resume(100)]
        log = []
        tp = TracePoint.new(:fiber_switch) do |t|
          log << [t.lineno.zero? ? 0 : t.lineno - $tp_base, t.method_id, t.callee_id, t.defined_class.inspect, t.path == __FILE__]
        end
        r = []
        40.times do |i|
          f = Fiber.new { |x| tp_body(x) }
          log.clear
          if i.odd?
            # Turned on while the fiber is suspended in a `Fiber.yield`.
            f.resume(1)
            tp.enable
            res = [f.resume(10), f.resume(100)]
            tp.disable
          else
            tp.enable
            res = tp_drive(f)
            tp.disable
          end
          r << [res, log.dup] if i < 2 || i >= 38
        end
        r << (r[0] == r[2]) << (r[1] == r[3])
        # The same with several values and with none.
        def tp_many = [Fiber.yield, Fiber.yield(1, 2), Fiber.yield(3)]
        40.times do |i|
          f = Fiber.new { tp_many }
          log.clear
          tp.enable
          res = [f.resume, f.resume(:a), f.resume(:b), f.resume(:c)]
          tp.disable
          r << [res, log.dup] if i == 0 || i == 39
        end
        r << (r[-1] == r[-2])
        r
        "##,
    );
}

#[test]
fn fiber_switch_hooks_that_raise_and_attributes() {
    run_test(
        r##"
        try = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        r = []
        # A hook that raises: in a starting fiber it ends the fiber, and
        # the resumer's own event replaces what the switch brought.
        tp = TracePoint.new(:fiber_switch) { |t| raise TypeError, "hook #{t.method_id.inspect}" }
        ran = []
        f = Fiber.new { ran << :body; Fiber.yield 1; 2 }
        r << try.() { tp.enable { f.resume } } << ran << f.alive? << tp.enabled?
        seen = []
        once = TracePoint.new(:fiber_switch) { |t| seen << t.method_id; raise TypeError, "start" if t.method_id.nil? }
        f = Fiber.new { ran << :body; 1 }
        r << try.() { once.enable { f.resume } } << ran << f.alive? << seen
        # In a fiber that is back from Fiber.yield: raised there.
        def tp_yields
          Fiber.yield 1
        rescue TypeError => e
          Fiber.yield [:in_fiber, e.message]
          :over
        end
        40.times do |i|
          f = Fiber.new { tp_yields }
          f.resume
          back = TracePoint.new(:fiber_switch) { |t| raise TypeError, "back" if t.method_id == :yield }
          res = try.() { back.enable { f.resume } }
          r << res << f.alive? << f.resume if i == 0 || i == 39
        end
        # An exception that ends a fiber: the event, then the exception again.
        log = []
        both = TracePoint.new(:fiber_switch, :raise) { |t| log << [t.event, t.method_id, t.event == :raise ? t.raised_exception.message : nil] }
        f = Fiber.new { raise "boom" }
        r << try.() { both.enable { f.resume } } << log.dup
        log.clear
        g = Fiber.new { Fiber.new { raise "deep" }.transfer }
        r << try.() { both.enable { g.resume } } << log.dup
        # What the event has and has not, and where it is.
        attr = TracePoint.new(:fiber_switch) do |t|
          r << (t.inspect == "#<TracePoint:fiber_switch #{t.path}:#{t.lineno}>") << t.path.nil?
          r << try.() { t.return_value } << try.() { t.raised_exception } << try.() { t.eval_script }
          r << t.binding&.local_variable_defined?(:attr)
        end
        attr.enable { Fiber.new { }.resume }
        def tp_target = Fiber.new { }.resume
        r << try.() { attr.enable(target: method(:tp_target)) { } }
        # Events of the hooks' own fibers are not raised.
        n = 0
        quiet = TracePoint.new(:fiber_switch) { |t| n += 1; Fiber.new { }.resume }
        quiet.enable { Fiber.new { }.resume }
        r << n
        "##,
    );
}

#[test]
fn fiber_switch_events_of_external_enumeration() {
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:fiber_switch) { |t| log << [t.method_id, t.defined_class, Fiber.current == $tp_main] }
        $tp_main = Fiber.current
        e = [1, 2, 3].each
        g = Enumerator.new { |y| y << 1 << 2 }
        r = []
        tp.enable
        r << e.next << e.next << e.peek
        r << g.next << g.peek << g.next << begin; g.next; rescue StopIteration; :stop; end
        tp.disable
        # Internal iteration switches no fiber.
        n = log.size
        tp.enable
        r << g.to_a << e.map { |x| x * 2 } << g.lazy.map { |x| x + 1 }.first(1) << [1, 2].each_slice(1).to_a
        tp.disable
        [r, log.size == n, log]
        "##,
    );
}

#[test]
fn raise_events_across_fibers() {
    // An exception that ends a fiber is raised again where the fiber was
    // switched to from, and one `Fiber#raise` injects is raised in the
    // fiber's `Fiber.yield`.
    run_test(
        r##"
        $tp_base = __LINE__
        log = []
        tp = TracePoint.new(:raise) do |t|
          log << [t.method_id, t.path == __FILE__ ? t.lineno - $tp_base : 0, t.raised_exception.message]
        end
        r = []
        f = Fiber.new { raise "boom" }
        tp.enable { f.resume rescue nil }
        r << log.dup
        log.clear
        g = Fiber.new { Fiber.new { raise "deep" }.resume }
        tp.enable { g.resume rescue nil }
        r << log.dup
        log.clear
        t = Fiber.new { Fiber.new { raise "tr" }.transfer }
        tp.enable { t.resume rescue nil }
        r << log.dup
        log.clear
        h = Fiber.new { begin; Fiber.send(:yield, 1); rescue => e; 5; end }
        h.resume
        tp.enable { r << h.raise("in") }
        r << log.dup
        log.clear
        e = Enumerator.new { |y| y << 1; raise "enum" }
        tp.enable { e.next; (e.next rescue nil) }
        r << log.map { |m, _, msg| [m, msg] }
        log.clear
        k = Fiber.new { Fiber.yield 1 }
        k.resume
        tp.enable { k.kill }
        r << log.dup
        "##,
    );
}

#[test]
fn hooks_and_fibers_made_in_hooks() {
    // A fiber made by a hook raises no event, even after the hook is
    // over; one made outside and run by a hook does.
    run_test(
        r##"
        n = []
        keep = []
        tp = TracePoint.new(:fiber_switch, :raise) do |t|
          n << [t.event, t.method_id]
          if keep.empty?
            f = Fiber.new { (raise "x" rescue nil); Fiber.yield 1; (raise "y" rescue nil); Fiber.yield 2; :end }
            keep << f
            n << [:in_hook, f.resume, (tp.event rescue $!.message)]
          end
        end
        r = []
        tp.enable { Fiber.new { }.resume }
        r << n.dup
        n.clear
        # The hook is over: the fiber it made stays silent.
        tp.enable { n << [:outside, keep[0].resume] }
        r << n.dup
        n.clear
        # A fiber made outside and run inside a hook is traced.
        g = Fiber.new { (raise "g1" rescue nil); Fiber.yield 1; (raise "g2" rescue nil); 2 }
        tp2 = TracePoint.new(:raise) do |t|
          n << [t.event, t.raised_exception.message]
          n << [:in_hook, g.resume] if g.alive? && t.raised_exception.message == "outer"
        end
        tp2.enable { (raise "outer" rescue nil); n << [:outside, g.resume] }
        r << n.dup
        n.clear
        # Made in a hook and started outside; made outside and started in one.
        made = nil
        outer = Fiber.new { (raise "o" rescue nil); :outer_done }
        tp3 = TracePoint.new(:raise) do |t|
          n << t.raised_exception.message
          if t.raised_exception.message == "go"
            made = Fiber.new { (raise "m" rescue nil); :made_done }
            n << outer.resume
          end
        end
        tp3.enable { (raise "go" rescue nil); n << made.resume }
        r << n.dup
        n.clear
        # The fiber of an external enumeration first asked for in a hook.
        e = [1, 2].each
        tp4 = TracePoint.new(:fiber_switch) { |t| n << [t.method_id, (e.next rescue :err)] }
        tp4.enable { Fiber.new { }.resume }
        r << n
        "##,
    );
}

// --- enable(target:, target_line:) ---

#[test]
fn enable_with_target() {
    // The events of the target and of what is written inside it, after
    // the hooks that have no target.
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:call, :return, :b_call, :b_return, :line) do |t|
          log << [t.event, t.lineno - $tp_base, t.method_id]
        end
        every = TracePoint.new(:call) { |t| log << [:every, t.method_id] if t.path == __FILE__ && t.method_id }
        $tp_base = __LINE__
        class TpTarget
          def foo(x)
            y = bar(x)
            [y].each { |v| bar(v) }
            y
          end
          def bar(x) = x + 1
          define_method(:dm) { |x| bar(x) }
        end
        o = TpTarget.new
        r = []
        tp.enable(target: o.method(:foo)) { r << o.foo(1) << o.bar(1) }
        r << log.dup
        log.clear
        tp.enable(target: TpTarget.instance_method(:bar)) { every.enable { r << o.foo(1) } }
        r << log.dup
        log.clear
        blk = proc { |x| x * 2 }
        tp.enable(target: blk) { r << blk.call(2) << o.foo(1) }
        tp.enable(target: o.method(:dm)) { r << o.dm(3) }
        r << log.dup << tp.enabled?
        "##,
    );
}

#[test]
fn enable_with_target_line() {
    run_test(
        r##"
        log = []
        tp = TracePoint.new(:line, :call) { |t| log << [t.event, t.lineno - $tp_base] }
        $tp_base = __LINE__
        def tp_lined(n)
          x = 0
          n.times do |i|
            x += i
          end
          x
        end
        r = []
        tp.enable(target: method(:tp_lined), target_line: $tp_base + 4) { r << tp_lined(3) }
        tp.enable(target: method(:tp_lined), target_line: ($tp_base + 2).to_f) { r << tp_lined(1) }
        r << log
        "##,
    );
}

#[test]
fn enable_with_target_errors() {
    run_test(
        r##"
        def tp_plain; end
        blk = proc { }
        r = []
        try = ->(&b) { begin; b.call; :none; rescue ArgumentError, TypeError => e; [e.class, e.message.downcase]; end }
        call = TracePoint.new(:call) { }
        line = TracePoint.new(:line) { }
        r << try.() { call.enable(target: Object.new) { } }
        r << try.() { call.enable(target: method(:puts)) { } }
        r << try.() { call.enable(target: blk) { } }
        r << try.() { TracePoint.new(:b_call) { }.enable(target: method(:tp_plain)) { } }
        r << try.() { TracePoint.new(:raise) { }.enable(target: method(:tp_plain)) { } }
        r << try.() { line.enable(target_line: 3) { } }
        r << try.() { call.enable(target: method(:tp_plain), target_line: 1) { } }
        r << try.() { line.enable(target: method(:tp_plain), target_line: "1") { } }
        r << try.() { line.enable(target: method(:tp_plain), target_line: -1) { } }
        r << try.() { line.enable(target: method(:tp_plain), target_line: 100_000) { } }
        r << try.() { call.enable(target: method(:tp_plain)) { call.enable(target: method(:tp_plain)) { } } }
        r << try.() { call.enable { call.enable(target: method(:tp_plain)) { } } }
        r << try.() { call.enable(target: method(:tp_plain)) { call.enable { } } }
        r << try.() { call.enable(target: method(:tp_plain)) { call.disable { } } }
        r << [call.enabled?, line.enabled?]
        "##,
    );
}

// --- every event is accepted ---

#[test]
fn every_event_is_accepted_at_enable() {
    let v = run_test_no_result_check(
        r#"
        r = []
        %i[c_call c_return a_call a_return].each do |ev|
          tp = TracePoint.new(ev) { }
          r << tp.enable << tp.disable
        end
        # With no event named, every event that is raised.
        all = TracePoint.new { }
        r << all.enable << all.disable
        expected = [false, true] * 5
        raise "got #{r.inspect}" unless r == expected
        r.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(10));
}

#[test]
fn default_events_are_the_supported_ones() {
    // `TracePoint.new { }`: every event, `:c_call` / `:c_return` too.
    let v = run_test_no_result_check(
        r#"
        seen = []
        tp = TracePoint.new { |t| seen << t.event if t.path == __FILE__ }
        def tp_default = [1].each { |x| raise "x" rescue x }
        tp.enable { tp_default; Thread.new { }.join; class TpDefault; end; eval("1"); Fiber.new { }.resume }
        expected = %i[b_call b_return c_call c_return call class end fiber_switch line raise rescue
                      return script_compiled]
        raise "got #{seen.uniq.sort.inspect}" unless seen.uniq.sort == expected
        seen.uniq.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(13));
}

#[test]
fn the_runtime_tracepoint_code_is_not_traced() {
    // `TracePoint#enable` and `#disable` are written in Ruby here: a
    // tracer is not told about them.
    let v = run_test_no_result_check(
        r#"
        seen = []
        tp = TracePoint.new(:line, :call, :return, :b_call, :b_return, :c_call, :c_return) { |t| seen << t.path }
        tp.enable
        x = 1
        tp.disable
        tp.enable { x = 2 }
        tp.enable(target_thread: Thread.current)
        tp.disable
        raise "got #{seen.uniq.inspect}" unless seen.uniq == [__FILE__]
        seen.uniq.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(1));
}

// --- :c_call / :c_return ---

#[test]
fn array_reads_trace_the_ruby_body_but_not_its_primitives() {
    // Core methods written in Ruby have Ruby events (doc/tracepoint.md
    // §3). Exercise both trace modes: enabling C hooks also disables
    // the native operator fast paths, which can hide a missing Ruby event.
    let v = run_test_no_result_check(
        r#"
        def read(a)
          [a[0], a.slice(1), a[0..0], a[1, 1]]
        end
        a = [2, 3]
        160.times { read(a) }
        [[:call, :return], [:call, :return, :c_call, :c_return]].each do |events|
          seen = []
          tp = TracePoint.new(*events) do |t|
            next if t.method_id == :read
            seen << [t.event, t.method_id, (t.return_value if t.event == :return)]
          end
          tp.enable { read(a) }
          expected = [[:call, :[], nil], [:return, :[], 2],
                      [:call, :slice, nil], [:return, :slice, 3],
                      [:call, :[], nil], [:return, :[], [2]],
                      [:call, :[], nil], [:return, :[], [3]]]
          raise seen.inspect unless seen == expected
        end
        errors = []
        tp = TracePoint.new(:raise) { |t| errors << [t.method_id, t.defined_class] }
        tp.enable { (a[nil] rescue nil); (a.slice(nil) rescue nil) }
        raise errors.inspect unless errors == [[:[], Array], [:slice, Array]]
        read(a).first
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(2));
}

#[test]
fn c_events_of_operators_accessors_and_structs() {
    // Warmed up first, so the method is compiled when the hook comes:
    // enabling evicts it, and every operator, accessor and Struct member
    // of it is a call of its own, as in CRuby. Use String for the
    // native [] operator; Array's Ruby body is covered above.
    run_test_once(
        r#"
        $tp_base = __LINE__
        class TpC; attr_accessor :x; end
        TpS = Struct.new(:a) unless defined?(TpS)
        def tp_ops(x, a, h, s, c)
          y = x + 2
          z = "ab"[0]
          w = 1.5 * x
          e = "a" == "b"
          n = x != 3
          l = x < 2
          q = nil.nil?
          h[1] = 2
          v = h[1]
          a << 4
          c.x = 3
          u = c.x
          s.a = 5
          t = s.a
          [y, z, w, e, n, l, q, v, u, t, a.size, !e]
        end
        s = TpS.new(1)
        c = TpC.new
        30.times { tp_ops(1, [1, 2], {}, s, c) }
        log = []
        tp = TracePoint.new(:c_call, :c_return) do |t|
          next unless t.path == __FILE__
          log << [t.event, t.method_id, t.callee_id, t.defined_class, t.lineno - $tp_base, t.self.class,
                  t.binding, (t.return_value if t.event == :c_return), t.parameters]
        end
        r = tp.enable { tp_ops(1, [1, 2], {}, s, c) }
        [r, r == tp_ops(1, [1, 2], {}, s, c), log]
        "#,
    );
}

#[test]
fn c_return_on_an_exception_and_a_raising_hook() {
    // A native method left by an exception raises `:c_return` after
    // `:raise`, with nil for its value; a `:c_call` hook that raises
    // leaves no `:c_return`, a `:c_return` hook that raises replaces the
    // value.
    run_test_once(
        r#"
        $tp_base = __LINE__
        def tp_native(a) = a.transpose
        log = []
        tp = TracePoint.new(:c_call, :c_return, :raise) do |t|
          next unless t.path == __FILE__
          # How CRuby's `raise` builds the exception.
          next if %i[initialize exception backtrace new].include?(t.method_id)
          log << [t.event, t.method_id, t.lineno - $tp_base, (t.return_value if t.event == :c_return)]
        end
        tp.enable do
          begin
            tp_native([[1], [1, 2]])
          rescue IndexError
          end
          "ab".upcase
        end
        r = []
        tp2 = TracePoint.new(:c_call, :c_return) do |t|
          next unless t.path == __FILE__
          r << [t.event, t.method_id]
          raise "hook" if t.event == :c_call && t.method_id == :upcase
        end
        begin
          tp2.enable { "ab".upcase }
        rescue => e
          r << e.message << tp2.enabled?
        end
        tp2.disable
        r3 = []
        tp3 = TracePoint.new(:c_return) do |t|
          next unless t.path == __FILE__
          r3 << t.method_id
          raise "late" if t.method_id == :upcase
        end
        begin
          tp3.enable { "ab".upcase }
        rescue => e
          r3 << e.message
        end
        tp3.disable
        [log, r, r3]
        "#,
    );
}

#[test]
fn c_events_of_a_targeted_tracepoint_and_of_a_method_defined_while_tracing() {
    // `enable(target:)` raises no C event (CRuby enables the target's
    // instruction events only); an attribute reader defined while C
    // calls are traced is traced too, and is fast again afterwards.
    run_test_once(
        r#"
        def tp_t(a) = a.size + 1
        log = []
        tp = TracePoint.new(:call, :return, :c_call, :c_return) { |t| log << [t.event, t.method_id] }
        tp.enable(target: method(:tp_t)) { tp_t([1]) }
        late = []
        tp2 = TracePoint.new(:c_call, :c_return) { |t| late << [t.event, t.method_id] if t.path == __FILE__ && t.method_id == :v }
        tp2.enable
        class TpLate
          attr_reader :v
        end
        o = TpLate.allocate
        o.instance_variable_set(:@v, 7)
        x = o.v
        tp2.disable
        y = o.v
        s = 0
        i = 0
        while i < 300
          s += i * 2 - 1
          i += 1
        end
        [log, late, x, y, s]
        "#,
    );
}

#[test]
fn an_operator_redefined_while_c_calls_are_traced() {
    // The basic-op fast paths are off while C calls are traced; a
    // redefinition made meanwhile is still in force once they are back.
    run_test_once(
        r#"
        def tp_mul(a, b) = a * b
        30.times { tp_mul(1.5, 2.0) }
        r = []
        tp = TracePoint.new(:c_call) { }
        tp.enable
        r << tp_mul(1.5, 2.0)
        class Float
          alias_method :tp_orig_mul, :*
          def *(o) = 42
        end
        r << tp_mul(1.5, 2.0)
        tp.disable
        r << tp_mul(1.5, 2.0)
        30.times { tp_mul(1.5, 2.0) }
        r << tp_mul(1.5, 2.0)
        class Float
          alias_method :*, :tp_orig_mul
        end
        r << tp_mul(1.5, 2.0)
        r
        "#,
    );
}

#[test]
fn set_trace_func_and_the_thread_trace_funcs() {
    run_test_once(
        r#"
        $tp_base = __LINE__
        class TpK
          def m(a) = a.to_s
        end
        k = TpK.new
        # How CRuby's `raise` builds the exception.
        internal = %i[initialize exception backtrace]
        r = []
        set_trace_func proc { |ev, file, line, id, bnd, klass|
          next unless file == __FILE__ && id && !internal.include?(id)
          r << [ev, line - $tp_base, id, bnd.class, klass]
        }
        k.m(1)
        begin; raise IndexError; rescue IndexError; end
        set_trace_func nil
        th = Thread.current
        r2 = []
        th.set_trace_func proc { |ev, file, line, id| r2 << [ev, line - $tp_base, id] if file == __FILE__ && id }
        "a".upcase
        th.set_trace_func nil
        r3 = []
        th.add_trace_func proc { |ev, file, line, id| r3 << [ev, id] if file == __FILE__ && id }
        th.add_trace_func proc { |ev, file, line, id| r3 << [:second, ev] if file == __FILE__ && id }
        "a".upcase
        th.set_trace_func nil
        errs = [set_trace_func(nil)]
        begin; set_trace_func(1); rescue TypeError => e; errs << e.message; end
        begin; th.add_trace_func(nil); rescue TypeError => e; errs << e.message; end
        r4 = []
        set_trace_func proc { |ev, file, line, id| r4 << ev if file == __FILE__; set_trace_func(nil) if ev == "c-call" }
        "a".upcase
        [r, r2, r3, errs, r4]
        "#,
    );
}

#[test]
fn c_events_skip_send_and_proc_call_and_survive_an_integer_redefinition() {
    // `send` and `Proc#call` have no frame of their own in CRuby: only
    // the method they call is seen. A `!=` whose `==` is missing goes to
    // `method_missing`; a `:c_return` hook that raises for a method that
    // raised replaces its exception; an `Integer` operator redefined while
    // C calls are traced stays redefined afterwards.
    run_test_once(
        r#"
        class TpNoEq < BasicObject
          undef_method :==
        end
        log = []
        seen = %i[size send __send__ call !=]
        tp = TracePoint.new(:c_call, :c_return) { |t| log << [t.event, t.method_id] if t.path == __FILE__ && seen.include?(t.method_id) }
        pr = proc { |x| x }
        r = tp.enable do
          a = [1].send(:size)
          b = pr.call(2)
          c = pr.(3)
          d = begin; TpNoEq.new != 1; rescue NoMethodError => e; e.name; end
          [a, b, c, d]
        end
        r2 = []
        tp2 = TracePoint.new(:c_return) do |t|
          next unless t.path == __FILE__ && t.method_id == :fetch
          r2 << [t.method_id, t.return_value]
          raise "late"
        end
        begin
          tp2.enable { {}.fetch(1) }
        rescue => e
          r2 << e.class << e.message
        end
        def tp_sub(a, b) = a - b
        30.times { tp_sub(5, 3) }
        r3 = []
        tp3 = TracePoint.new(:c_call) { }
        tp3.enable
        class Integer
          alias_method :tp_orig_sub, :-
          def -(o) = 42
        end
        r3 << tp_sub(5, 3)
        tp3.disable
        r3 << tp_sub(5, 3)
        30.times { tp_sub(5, 3) }
        r3 << tp_sub(5, 3)
        class Integer
          alias_method :-, :tp_orig_sub
        end
        r3 << tp_sub(5, 3)
        [r, log, r2, r3]
        "#,
    );
}

#[test]
fn c_call_through_an_alias() {
    // `method_id` is the name of the definition, `callee_id` the one it
    // was called by; `String#length` is a method of its own (#3211).
    run_test_with_prelude(
        r#"
        log = []
        tp = TracePoint.new(:c_call, :c_return) do |t|
          next unless t.path == __FILE__
          log << [t.event, t.method_id, t.callee_id, t.defined_class]
        end
        a, s, sub = [1], "abc", TpAliasSub.new
        run = -> do
          a.tp_push(1); a.push(1); a.append(1); a.tp_append(1)
          s.size; s.length; s.tp_length
          a.public_send(:tp_push, 1); a.__send__(:tp_push, 1)
          a.method(:tp_push).call(1); a.method(:tp_push).unbind.bind_call(a, 1)
          sub.tp_push(1); sub.tp_sub(1)
        end
        run.call
        tp.enable { run.call }
        log
        "#,
        r#"
        class Array; alias tp_push push; alias tp_append append; end
        class String; alias tp_length length; end
        class TpAliasSub < Array
          def tp_push(x) = super
          alias tp_sub tp_push
        end
        "#,
    );
}
