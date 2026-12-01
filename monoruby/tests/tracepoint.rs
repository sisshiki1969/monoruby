//! `TracePoint` (doc/tracepoint.md): the class, and the events raised from
//! the runtime's slow paths — `:raise`, `:class`, `:end`, `:thread_begin`
//! and `:thread_end`. The events that need the interpreter and the JIT to
//! run in a trace mode are refused when a TracePoint asking for them is
//! enabled; that refusal is monoruby's own and is tested as such at the
//! end.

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
        begin; [1, 2].fetch(9); rescue IndexError; end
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
        rescue IndexError
          -1
        end
        log = []
        tp = TracePoint.new(:raise) do |t|
          b = t.binding
          log << [t.method_id, b.local_variables, b.local_variable_get(:i)]
        end
        a = [1, 2, 3]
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
                    [[nil, Binding], [Kernel, NilClass], [nil, Binding]], 58, Object]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(8));
}

// --- monoruby's own: the events of the later stages ---

#[test]
fn unsupported_events_are_refused_at_enable() {
    let v = run_test_no_result_check(
        r#"
        r = []
        %i[line call return c_call c_return b_call b_return a_call a_return
           fiber_switch script_compiled rescue].each do |ev|
          tp = TracePoint.new(ev) { }
          begin
            tp.enable
            r << [ev, :enabled]
          rescue NotImplementedError => e
            r << e.message.delete_prefix("TracePoint events not supported yet: ") unless tp.enabled?
          end
        end
        all = TracePoint.new { }
        r << (begin; all.enable; rescue NotImplementedError; :refused; end)
        r << (begin; TracePoint.new(:raise) { }.enable(target: method(:p)); rescue NotImplementedError => e; e.message; end)
        ok = TracePoint.new(:raise, :class, :end, :thread_begin, :thread_end) { }
        r << ok.enable << ok.disable
        expected = ["line", "call", "return", "c_call", "c_return", "b_call", "b_return",
                    "call, c_call, b_call", "return, c_return, b_return",
                    "fiber_switch", "script_compiled", "rescue", :refused,
                    "TracePoint#enable with target: is not supported yet", false, true]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(16));
}
