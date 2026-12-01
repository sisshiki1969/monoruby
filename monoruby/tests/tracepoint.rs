//! `TracePoint` (doc/tracepoint.md): the class; the events raised from
//! the runtime's slow paths (`:raise`, `:class`, `:end`, `:thread_begin`
//! and `:thread_end`, and `:rescue`, raised by the match of a clause,
//! which only the interpreter runs); and the events of the ordinary
//! execution path (`:call`, `:return`, `:b_call`, `:b_return`, `:line`),
//! for which the interpreter runs in a trace mode and the JIT stands
//! aside. `:c_call` / `:c_return` and the rest are refused when a
//! TracePoint asking for them is enabled; that refusal is monoruby's own
//! and is tested as such at the end.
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

// --- what is not there yet ---

#[test]
fn unsupported_events_are_refused_at_enable() {
    let v = run_test_no_result_check(
        r#"
        r = []
        %i[c_call c_return a_call a_return fiber_switch script_compiled].each do |ev|
          tp = TracePoint.new(ev) { }
          begin
            tp.enable
            r << [ev, :enabled]
          rescue NotImplementedError => e
            r << e.message.delete_prefix("TracePoint events not supported yet: ") unless tp.enabled?
          end
        end
        # With no event named, every event that is raised.
        all = TracePoint.new { }
        r << all.enable << all.disable
        ok = TracePoint.new(:line, :class, :end, :call, :return, :raise, :b_call, :b_return,
                            :thread_begin, :thread_end, :rescue) { }
        r << ok.enable << ok.disable
        expected = ["c_call", "c_return", "c_call", "c_return", "fiber_switch", "script_compiled",
                    false, true, false, true]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(10));
}

#[test]
fn default_events_are_the_supported_ones() {
    // `TracePoint.new { }`: CRuby raises `:c_call` and the others too.
    let v = run_test_no_result_check(
        r#"
        seen = []
        tp = TracePoint.new { |t| seen << t.event if t.path == __FILE__ }
        def tp_default = [1].each { |x| raise "x" rescue x }
        tp.enable { tp_default; Thread.new { }.join; class TpDefault; end }
        expected = %i[b_call b_return call class end line raise rescue return]
        raise "got #{seen.uniq.sort.inspect}" unless seen.uniq.sort == expected
        seen.uniq.size
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(9));
}

#[test]
fn the_runtime_tracepoint_code_is_not_traced() {
    // `TracePoint#enable` and `#disable` are written in Ruby here: a
    // tracer is not told about them.
    let v = run_test_no_result_check(
        r#"
        seen = []
        tp = TracePoint.new(:line, :call, :return, :b_call, :b_return) { |t| seen << t.path }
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
