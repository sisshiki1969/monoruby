use crate::tests::*;

#[test]
fn fiber_svar_scope() {
    // A `Fiber.new` body owns its `$~` / `$1`, like a thread body:
    // nothing leaks in on entry, nothing leaks back on yield.
    run_test(
        r#"
            "foo" =~ /(o+)/
            r = []
            f = Fiber.new do
              r << ["initial", $1]
              "zzz" =~ /(z+)/
              r << ["after-match", $1]
              Fiber.yield
            end
            f.resume
            r << ["creator-after-resume", $1]
            r
            "#,
    );
    // Enumerator external iteration must NOT isolate: CRuby drives
    // it with a C-function fiber (root_lep = NULL), so a match
    // inside the block *is* visible to the caller after `next`.
    run_test(
        r#"
            "foo" =~ /(o+)/
            e = Enumerator.new { |y| "bb" =~ /(b+)/; y << 1; "cc" =~ /(c+)/; y << 2 }
            a = (e.next; $1)
            b = (e.next; $1)
            [a, b]
            "#,
    );
    // ... and neither does the plain block form (no fiber at all).
    run_test(
        r#"
            "foo" =~ /(o+)/
            Enumerator.new { |y| "dd" =~ /(d+)/; y << 1 }.each { }
            $1
            "#,
    );
}

#[test]
fn fiber_yield_multi_arg() {
    // `Fiber.yield(a, b, ...)` with >=2 args exercises the inlined
    // `emit_fiber_yield_value_array` (builds the yielded array from the
    // arg slots). Warm the fiber body so the yield JIT-compiles; the >=2
    // arg array-build path (aarch64 addresses the arg slots through a
    // scratch register for any frame offset) must match CRuby.
    run_test(
        r#"
            def run
              out = []
              50.times do |k|
                f = Fiber.new do
                  a = Fiber.yield(k, k + 1)
                  b = Fiber.yield(k + 2, k + 3, k + 4)
                  [a, b]
                end
                out << f.resume
                out << f.resume(100)
                out << f.resume(200)
              end
              out
            end
            run
            "#,
    );
}

#[test]
fn fiber_error() {
    run_test_error("Fiber.yield");
    run_test_error(
        r#"
            f = Fiber.new do
            end
            f.resume
            f.resume
        "#,
    );
}

#[test]
fn fiber_resume_self_or_ancestor() {
    // Resuming the currently-running fiber, or a still-active
    // ancestor on the resume chain, must raise `FiberError` (was
    // SIGSEGV from native-stack switching into a live frame).
    // CRuby:
    //   self-resume      ⇒ "attempt to resume the current fiber"
    //   ancestor-resume  ⇒ "attempt to resume a resumed fiber (double resume)"
    run_test_error(
        r#"
            f = nil
            f = Fiber.new { f.resume }
            f.resume
        "#,
    );
    run_test_error(
        r#"
            outer = nil
            inner = nil
            outer = Fiber.new {
              inner = Fiber.new { outer.resume }
              inner.resume
            }
            outer.resume
        "#,
    );
}

#[test]
fn fiber() {
    run_test(
        r##"
            answer = []
            f = Fiber.new do
                outer = 42
                answer << "invoked #{outer}"
                30.times {|i|
                    answer << "yield = #{Fiber.yield}"
                    answer << "yield = #{Fiber.yield i}"
                    answer << "yield = #{Fiber.yield i, i+1, i+2}"
                }
                "terminated #{outer}"
            end
            31.times do |i|
              answer << "resume = #{f.resume i}"
            end
            answer
        "##,
    );
}

#[test]
fn fiber_closure() {
    run_test_with_prelude(
        r#"
            create_fiber.resume
        "#,
        r#"
            def create_fiber
              a = 100
              Fiber.new do
                Fiber.yield a
              end
            end
        "#,
    )
}

#[test]
fn fib() {
    run_test(
        r##"
            fib = Fiber.new do
                a = b = 1
                loop do
                    Fiber.yield a
                    a, b = a + b, a
                end
            end

            30.times do fib.resume end
            fib.resume
        "##,
    );
}

#[test]
fn fiber_current() {
    run_test("Fiber.current.is_a?(Fiber)");
    // Root identity is stable, and a fiber sees itself.
    run_test(
        r##"
            root = Fiber.current
            inner = nil
            f = Fiber.new { inner = Fiber.current }
            f.resume
            [root.equal?(Fiber.current), inner.equal?(f), root.equal?(f)]
            "##,
    );
}

#[test]
fn fiber_transfer_basic() {
    // Termination of a transferred fiber returns to the deepest
    // resuming fiber (fiber2 here), not to the transferrer chain root.
    run_test(
        r##"
            fiber1 = Fiber.new { :fiber1 }
            fiber2 = Fiber.new { fiber1.transfer; :fiber2 }
            fiber2.resume
            "##,
    );
    // Root-transfer round trip: control comes back to the root fiber
    // with the transferred fiber's terminal value.
    run_test(
        r##"
            f1 = Fiber.new { :fiber_1 }
            f2 = Fiber.new { f1.transfer; :fiber_2 }
            a = f2.transfer
            b = f2.transfer
            [a, b]
            "##,
    );
    // Self-transfer is a no-op continuing in place.
    run_test(
        r##"
            states = []
            fiber = Fiber.new { states << :start; fiber.transfer; states << :end }
            fiber.transfer
            states
            "##,
    );
}

#[test]
fn fiber_transfer_errors() {
    // Transfer to a fiber suspended in Fiber.yield.
    run_test_error(
        r##"
            fiber2 = Fiber.new { Fiber.yield }
            fiber2.resume
            fiber2.transfer
            "##,
    );
    // Yield inside a transferred fiber has no resumer.
    run_test_error(
        r##"
            f = Fiber.new { Fiber.yield }
            f.transfer
            "##,
    );
    // Dead fiber.
    run_test_error(
        r##"
            f = Fiber.new { }
            f.transfer
            f.transfer
            "##,
    );
    // A fiber parked in a transfer cannot be resumed.
    run_test_error(
        r##"
            root = Fiber.current
            f = Fiber.new { root.transfer }
            f.transfer
            f.resume
            "##,
    );
}

#[test]
fn fiber_transfer_mixed_with_yield() {
    // Fiber#resume driving a fiber that first transfers elsewhere and
    // then yields (ruby/spec "can work with Fiber#transfer").
    run_test(
        r##"
            fiber1 = Fiber.new { true }
            fiber2 = Fiber.new { fiber1.transfer; Fiber.yield 10; Fiber.yield 20 }
            a = fiber2.resume
            b = fiber2.resume
            [a, b]
            "##,
    );
    // Transferred away and back before its first `Fiber.yield`: the
    // fiber is yielding, so it can be resumed again.
    run_test_once(
        r##"
            other = nil
            fiber = Fiber.new do
              other.transfer
              Fiber.yield :yielded
              :done
            end
            other = Fiber.new { fiber.transfer }
            [fiber.resume, fiber.resume]
            "##,
    );
}

#[test]
fn fiber_alive_and_kill() {
    run_test(
        r##"
            res = []
            f = Fiber.new { Fiber.yield }
            res << f.alive?
            f.resume
            res << f.alive?
            f.kill
            res << f.alive?
            g = Fiber.new { }
            g.kill
            res << g.alive?
            res
            "##,
    );
    // ensure runs on kill; rescue does not.
    run_test(
        r##"
            ensured = false
            rescued = false
            f = Fiber.new do
              begin
                while true; Fiber.yield; end
              rescue Exception
                rescued = true
              ensure
                ensured = true
              end
            end
            f.resume
            f.kill
            [ensured, rescued, f.alive?]
            "##,
    );
    // kill myself terminates the fiber without raising at the resumer.
    run_test(
        r##"
            f = nil
            f = Fiber.new { Fiber.current.kill; :unreachable }
            v = f.resume
            [v, f.alive?]
            "##,
    );
    // killing an active ancestor is deferred until control returns.
    run_test(
        r##"
            log = []
            parent = nil
            parent = Fiber.new do
              child = Fiber.new do
                parent.kill
                log << parent.alive?
              end
              child.resume
              log << :not_reached
            end
            parent.resume
            log << parent.alive?
            log
            "##,
    );
}

#[test]
fn fiber_raise() {
    // Deliver at the yield point; unhandled -> propagates to the
    // raiser; the fiber dies.
    run_test(
        r##"
            f = Fiber.new { Fiber.yield :first; :second }
            f.resume
            begin
              f.raise "boom"
            rescue => e
              [e.class.to_s, e.message, f.alive?]
            end
            "##,
    );
    // Rescued inside the fiber: raise returns the next yielded value.
    run_test(
        r##"
            f = Fiber.new do
              begin
                Fiber.yield :a
              rescue => e
                Fiber.yield [:rescued, e.message]
              end
            end
            f.resume
            f.raise("caught")
            "##,
    );
    run_test_error("Fiber.new { true }.raise");
    // raise on itself is Kernel#raise.
    run_test(
        r##"
            begin
              Fiber.current.raise "self"
            rescue => e
              e.message
            end
            "##,
    );
}

#[test]
fn fiber_inspect_states() {
    run_test(
        r##"
            created = Fiber.new {}
            res = [created.inspect =~ /\A#<Fiber:0x\h+ .+ \(created\)>\z/ ? true : false]
            resumed = Fiber.new { Fiber.current.inspect }
            res << (resumed.resume =~ /\(resumed\)>\z/ ? true : false)
            suspended = Fiber.new { Fiber.yield }
            suspended.resume
            res << (suspended.inspect =~ /\(suspended\)>\z/ ? true : false)
            done = Fiber.new {}
            done.resume
            res << (done.inspect =~ /\(terminated\)>\z/ ? true : false)
            res << (Fiber.current.inspect =~ /\A#<Fiber:0x\h+ \(resumed\)>\z/ ? true : false)
            res
            "##,
    );
}

/// The file is the block's whole path (#3165), and what surrounds it is
/// what `Proc#inspect` writes: the class's own name, `(&:sym)` for a
/// Symbol's block, nothing for a Method's, a non-ASCII path's encoding.
#[test]
fn fiber_inspect_names_the_path() {
    run_test(
        r##"
            src = "Fiber.new {}.inspect"
            sub = Class.new(Fiber)
            res = [
              eval(src, binding, "/some/dir/fi.rb", 7),
              eval(src, binding, "dir/fi.rb", 3),
              eval(src, binding, "dir/あ.rb", 1),
              Fiber.new(&:foo).inspect,
              Fiber.new(&:"a b").inspect,
              Fiber.new(&1.method(:+)).inspect,
            ]
            res << (Fiber.new {}.inspect.include?(" #{__FILE__}:#{__LINE__} (created)>"))
            res << sub.new {}.inspect.start_with?("#<#{sub.inspect}:0x")
            res.map { |s| s.is_a?(String) ? [s.sub(/0x\h+/, "0x"), s.encoding.name] : s }
            "##,
    );
}

/// A fiber waiting for the one it resumed is `(suspended by resuming)`;
/// one that transferred away is only `(suspended)`.
#[test]
fn fiber_inspect_by_resuming() {
    run_test(
        r##"
            strip = ->(s) { s.sub(/0x\h+/, "0x").sub(/ \S+:\d+/, "") }
            root = Fiber.current
            res = [strip.(Fiber.new { root.inspect }.resume)]
            outer = Fiber.new { Fiber.new { outer.inspect }.resume }
            res << strip.(outer.resume)
            res << strip.(outer.inspect)
            from = nil
            inner = Fiber.new { root.transfer(from.inspect) }
            from = Fiber.new { inner.transfer }
            res << strip.(from.transfer)
            res << strip.(root.inspect)
            res
            "##,
    );
}

/// Fiber-local storage: class-method sugar, `storage:` keyword,
/// inheritance, and validation.
#[test]
fn fiber_storage() {
    run_test(
        r##"
            Fiber[:a] = 1
            Fiber[:b] = "x"
            [Fiber.current.storage, Fiber[:a], Fiber[:missing]]
            "##,
    );
    // String keys convert to Symbols (Ruby 3.4).
    run_test(
        r##"
            Fiber["skey"] = 7
            Fiber[:skey]
            "##,
    );
    run_test_error(r##"Fiber[Object.new]"##);
    run_test(
        r##"
            f = Fiber.new(storage: {life: 42}) { Fiber.current.storage }
            f.resume
            "##,
    );
    // Default storage inherits a copy from the creating fiber.
    run_test(
        r##"
            f = Fiber.new(storage: {life: 42}) do
              inner = Fiber.new { Fiber[:life] = 43; Fiber[:life] }.resume
              [inner, Fiber[:life]]
            end
            f.resume
            "##,
    );
    // nil value deletes the key; storage: nil starts fresh.
    run_test(
        r##"
            f = Fiber.new(storage: {life: 42}) { Fiber[:life] = nil; Fiber.current.storage }
            g = Fiber.new(storage: nil) { Fiber[:x] = 10; Fiber.current.storage }
            [f.resume, g.resume]
            "##,
    );
    run_test_error(r##"Fiber.new(storage: 42) {}"##);
    run_test_error(r##"Fiber.new(storage: {life: 43}.freeze) {}"##);
    run_test_error(r##"Fiber.new(storage: {Object.new => 44}) {}"##);
    // Cross-fiber storage read is rejected.
    run_test_error(
        r##"
            f = Fiber.new(storage: {life: 42}) { nil }
            f.storage
            "##,
    );
    run_test_error(r##"Fiber.current.storage = 1"##);
    run_test(
        r##"
            f = Fiber.current
            f.storage = {c: 3}
            r = f.storage
            f.storage = nil
            [r, f.storage]
            "##,
    );
    // Thread.new inherits the spawning fiber's storage.
    run_test(
        r##"
            fiber = Fiber.new(storage: {life: 42}) do
              Thread.new { Fiber.current.storage }.value
            end
            fiber.resume
            "##,
    );
}

/// Per-fiber blocking flags: `Fiber.new` defaults to non-blocking,
/// roots are blocking, and `Fiber.blocking` temporarily flips it.
#[test]
fn fiber_blocking() {
    run_test_once(
        r##"
            res = []
            res << Fiber.scheduler
            res << Fiber.set_scheduler(nil)
            res << Fiber.scheduler
            res << Fiber.current_scheduler
            res << Fiber.blocking?
            res << Fiber.current.blocking?
            res << Fiber.new { Fiber.blocking? }.resume
            res << Fiber.new { Fiber.current.blocking? }.resume
            res << Fiber.new(blocking: true) { Fiber.blocking? }.resume
            res << Fiber.new(blocking: false) do
              Fiber.blocking { |f| f.blocking? ? :blocking : :non_blocking }
            end.resume
            res
            "##,
    );
}

/// `Fiber.set_scheduler` closes the scheduler it replaces —
/// `scheduler_close` in preference to `close` — even when the new one
/// is the same object or nil; a close that raises leaves no scheduler
/// installed. (The exit-time close is in tests/fiber_scheduler_close.rs.)
#[test]
fn fiber_scheduler_replaced_is_closed() {
    run_test_once(
        r##"
            $log = []
            def mk(name, sclose: false)
              s = Object.new
              [:block, :unblock, :kernel_sleep, :io_wait, :fiber_interrupt].each { |m| s.define_singleton_method(m) {} }
              s.define_singleton_method(:close) { $log << [:close, name, Fiber.scheduler.equal?(self)] }
              s.define_singleton_method(:scheduler_close) { $log << [:scheduler_close, name] } if sclose
              s
            end
            a = mk(:a)
            b = mk(:b, sclose: true)
            $log << Fiber.set_scheduler(a).equal?(a)
            $log << Fiber.set_scheduler(b).equal?(b)
            $log << Fiber.set_scheduler(b).equal?(b)
            $log << Fiber.set_scheduler(nil)
            $log << Fiber.set_scheduler(nil)
            e = mk(:e)
            e.define_singleton_method(:close) { raise "boom" }
            Fiber.set_scheduler(e)
            $log << (Fiber.set_scheduler(a) rescue $!.message)
            $log << Fiber.scheduler
            # A legacy scheduler's close calls set_scheduler(nil) itself,
            # which reaches its scheduler_close.
            l = mk(:l, sclose: true)
            l.define_singleton_method(:close) { $log << :legacy_close; Fiber.set_scheduler(nil) }
            Fiber.set_scheduler(l)
            l.close
            $log << Fiber.scheduler
            $log
            "##,
    );
}

/// The scheduler belongs to the thread that set it: a new thread
/// starts without one, and a thread's scheduler is closed when its
/// body ends — an exception from that close becomes the thread's.
#[test]
fn fiber_scheduler_per_thread() {
    run_test_once(
        r##"
            $log = []
            def mk(name)
              s = Object.new
              [:block, :unblock, :kernel_sleep, :io_wait, :fiber_interrupt].each { |m| s.define_singleton_method(m) {} }
              s.define_singleton_method(:close) { $log << [:close, name, Thread.current == Thread.main] }
              s
            end
            main = mk(:main)
            Fiber.set_scheduler(main)
            $log << Thread.new { Fiber.scheduler }.value
            $log << Thread.new { Fiber.set_scheduler(mk(:t1)); Fiber.scheduler.nil? }.value
            $log << Fiber.scheduler.equal?(main)
            t = Thread.new do
              Thread.current.report_on_exception = false
              s = mk(:t2)
              s.define_singleton_method(:close) { raise "close boom" }
              Fiber.set_scheduler(s)
              :value
            end
            $log << (t.value rescue $!.message)
            t = Thread.new do
              Thread.current.report_on_exception = false
              Fiber.set_scheduler(mk(:t3))
              raise "body"
            end
            $log << (t.value rescue $!.message)
            t = Thread.new do
              Fiber.set_scheduler(mk(:t4))
              sleep
            end
            Thread.pass until t.status == "sleep"
            t.kill
            t.join
            Fiber.set_scheduler(nil)
            $log
            "##,
    );
}

#[test]
fn fiber_scheduler_validation() {
    run_test_once(
        r##"
            required = [:block, :unblock, :kernel_sleep, :io_wait]
            res = []
            required.each do |missing|
              s = Object.new
              (required - [missing]).each { |m| s.define_singleton_method(m) {} }
              begin
                Fiber.set_scheduler(s)
                res << :accepted
              rescue ArgumentError => e
                res << e.message
              end
            end
            good = Object.new
            required.each { |m| good.define_singleton_method(m) {} }
            Fiber.set_scheduler(good)
            res << (Fiber.scheduler == good)
            Fiber.set_scheduler(nil)
            res << Fiber.scheduler
            res
            "##,
    );
}

/// Explicit Fiber API calls from a foreign thread are rejected, and the
/// fiber stays usable from its owning thread afterwards.
#[test]
fn fiber_cross_thread_calls() {
    run_test(
        r##"
            res = []
            f1 = Fiber.new { :r }
            f2 = Fiber.new { :t }
            f3 = Fiber.new { Fiber.yield }
            f3.resume
            f4 = Fiber.new { Fiber.yield }
            f4.resume
            Thread.new do
              [-> { f1.resume }, -> { f2.transfer }, -> { f3.raise "x" }, -> { f4.kill }].each do |op|
                begin
                  op.call
                  res << :no_raise
                rescue FiberError => e
                  res << e.message
                end
              end
            end.join
            res << f1.resume
            res
            "##,
    );
}

/// The thread check comes after the resume / transfer preconditions,
/// as in CRuby's `fiber_switch`: a dead or running fiber reports that
/// first, even from another thread.
#[test]
fn fiber_cross_thread_check_order() {
    run_test_once(
        r##"
            res = []
            d = Fiber.new { }
            d.resume
            c = Fiber.new { }
            y = Fiber.new { Fiber.yield }
            y.resume
            Thread.new do
              [-> { d.resume }, -> { d.transfer }, -> { d.raise "x" }, -> { c.raise "x" },
               -> { y.transfer }].each do |op|
                op.call
                res << :no_raise
              rescue FiberError => e
                res << e.message
              end
            end.join
            q = Thread::Queue.new
            r = Thread::Queue.new
            h = nil
            t = Thread.new do
              h = Fiber.new { q << 1; r.pop }
              h.resume
            end
            q.pop
            [-> { h.resume }, -> { h.raise "x" }, -> { h.transfer }].each do |op|
              op.call
              res << :no_raise
            rescue FiberError => e
              res << e.message
            end
            r << 1
            t.join
            res
            "##,
    );
}

/// A kill refused as a call across threads stays pending (CRuby sets
/// `fiber->killed` first): a second kill answers false, and the next
/// switch into the fiber — resume, transfer, raise — unwinds it from
/// its suspension point instead. So does a switch back into a fiber
/// whose kill is unwinding it, from inside its `ensure`.
#[test]
fn fiber_pending_kill() {
    run_test_once(
        r##"
            res = []
            t = Fiber.new do
              Fiber.yield
              res << :t_after_yield
            ensure
              res << :t_ensure
            end
            t.resume
            res << (Thread.new { t.kill rescue $!.message }.value)
            res << t.alive? << t.resume << t.alive?
            root = Fiber.current
            g = Fiber.new do
              root.transfer
              res << :g_after
            ensure
              res << :g_ensure
            end
            g.transfer
            Thread.new { g.kill rescue nil }.join
            res << g.transfer << g.alive?
            h = Fiber.new do
              Fiber.yield
            rescue => e
              res << [:h_rescued, e.message]
            ensure
              res << :h_ensure
            end
            h.resume
            Thread.new { h.kill rescue nil }.join
            res << h.raise("x").message << h.alive?
            i = Fiber.new do
              Fiber.yield
            ensure
              res << :i_ensure
            end
            i.resume
            Thread.new { i.kill rescue nil }.join
            res << i.kill << i.alive?
            f = Fiber.new do
              Fiber.yield
            ensure
              res << :f_ensure
              Fiber.yield :in_ensure
              res << :f_after
            end
            f.resume
            res << f.kill.equal?(f) << f.alive? << f.resume << f.alive?
            k = Fiber.new do
              Fiber.yield
            ensure
              child = Fiber.new { Fiber.yield 1 }
              res << [:k_child, child.resume]
              res << :k_after
            end
            k.resume
            res << k.kill.equal?(k) << k.alive?
            res
            "##,
    );
}

/// Raise into a fiber suspended in `Fiber#transfer` (transfer-style
/// injection), and the unborn / dead / no-op-kill edges.
#[test]
fn fiber_raise_kill_edges() {
    run_test(
        r##"
            root = Fiber.current
            fiber = Fiber.new { root.transfer; :not_reached }
            fiber.transfer
            begin
              fiber.raise "msg"
            rescue => e
              [e.class.to_s, e.message, fiber.alive?]
            end
            "##,
    );
    // Raising on a dead fiber.
    run_test_error(
        r##"
            f = Fiber.new { }
            f.resume
            f.raise "boom"
            "##,
    );
    // `kill` answers the fiber, or false once it was killed before;
    // killing a dead fiber only marks it (CRuby 4.0's
    // `rb_fiber_m_kill`, ruby/spec core/fiber/kill_spec.rb).
    run_test(
        r##"
            res = []
            f = Fiber.new { Fiber.yield }
            f.resume
            res << f.kill.equal?(f) << f.kill << f.alive?
            g = Fiber.new { }
            res << g.kill.equal?(g) << g.kill << g.alive?
            h = Fiber.new { :done }
            h.resume
            res << h.kill.equal?(h) << h.kill << h.alive?
            i = Fiber.new { Fiber.current.kill; :x }
            res << i.resume << i.alive? << i.kill
            j = Fiber.new do
              Fiber.yield
            ensure
              res << Fiber.current.kill
            end
            j.resume
            res << j.kill.equal?(j)
            res
            "##,
    );
    // A created or dead fiber is marked from another thread too; a
    // suspended one is not reachable from there.
    run_test_once(
        r##"
            c = Fiber.new { }
            d = Fiber.new { }
            d.resume
            t = Fiber.new { Fiber.yield }
            t.resume
            Thread.new do
              [c.kill.equal?(c), c.alive?, d.kill.equal?(d), (t.kill rescue $!.class)]
            end.value
            "##,
    );
    // Killing a thread's root fiber is refused (intentional divergence:
    // CRuby terminates the thread; monoruby raises FiberError).
    let v = run_test_no_result_check(
        r##"
            begin
              Fiber.current.kill
              :no_raise
            rescue FiberError
              :fiber_error
            end
            "##,
    );
    assert!(format!("{v:?}").contains("fiber_error"));
}

/// `Kernel#sleep` inside a non-blocking fiber delegates to the
/// installed scheduler's `kernel_sleep` hook; `Fiber.current_scheduler`
/// is visible from the non-blocking fiber.
#[test]
fn fiber_scheduler_kernel_sleep() {
    run_test_once(
        r##"
            log = []
            sched = Object.new
            [:block, :unblock, :io_wait].each { |m| sched.define_singleton_method(m) {} }
            sched.define_singleton_method(:kernel_sleep) { |*a| log << a; :slept }
            Fiber.set_scheduler(sched)
            r = Fiber.new { [Fiber.current_scheduler.equal?(sched), sleep(5)] }.resume
            Fiber.set_scheduler(nil)
            [r, log]
            "##,
    );
}

/// `#to_str`-convertible storage keys (Ruby 3.4) and `Thread.start`
/// inheriting the spawning fiber's storage.
#[test]
fn fiber_storage_edges() {
    run_test(
        r##"
            key = Object.new
            def key.to_str = "kk"
            Fiber[key] = 5
            Fiber[:kk]
            "##,
    );
    run_test(
        r##"
            fiber = Fiber.new(storage: {life: 42}) do
              Thread.start { Fiber.current.storage }.value
            end
            fiber.resume
            "##,
    );
}

/// `Fiber.schedule` hands everything to the scheduler's `#fiber`
/// hook, and raises when there is none.
#[test]
fn fiber_schedule() {
    run_test_error("Fiber.scheduler.nil? ? Fiber.schedule { } : nil");
    run_test_with_prelude(
        r#"
            s = Sched.new
            begin
              Fiber.set_scheduler(s)
              scheduled = nil
              fiber = Fiber.schedule(1, :two) { scheduled = Fiber.current; :body }
              # the hook was called, once, on the calling fiber, with the
              # arguments passed on, and its answer is what came back
              [s.log, fiber.equal?(scheduled), fiber.class.to_s,
               # …and the scheduler is the thread's, so a *blocking*
               # fiber can schedule too, where `current_scheduler` is nil
               Fiber.new(blocking: true) {
                 [Fiber.current_scheduler.nil?, Fiber.schedule { }.class.to_s]
               }.resume]
            ensure
              Fiber.set_scheduler(nil)
            end
            "#,
        r#"
            class Sched
              attr_reader :log
              def initialize = @log = []
              def block(*) = Fiber.yield
              def unblock(*) = nil
              def kernel_sleep(*) = nil
              def io_wait(*) = nil
              def fiber(*args, &block)
                @log << args
                Fiber.new(blocking: false, &block).tap(&:resume)
              end
            end
            "#,
    );
}

#[test]
fn fiber_new_edge_cases() {
    run_test_error("Fiber.new");
    run_test_with_prelude(
        r#"
            f = MyFiber.new { :done }
            [f.class.to_s, f.resume]
        "#,
        r#"
            class MyFiber < Fiber
            end
        "#,
    );
}

/// A fiber that a kill unwinds to its end hands its resumer the value
/// of the last switch into it (CRuby's `cont.value` through
/// `rb_fiber_terminate`): the `resume` / `transfer` arguments, or what
/// a child yielded back to it — nil for a kill of the first
/// activation, whose arguments went to the block parameters (#2301).
#[test]
fn fiber_killed_resume_value() {
    run_test_once(
        r##"
            res = []
            j = Fiber.new { |x| Fiber.yield; Fiber.current.kill; :x }
            j.resume(5)
            res << j.resume(6)
            f = Fiber.new { begin; Fiber.yield; ensure; Fiber.yield :in_ensure; end }
            f.resume
            f.kill
            res << f.resume(42)
            t = Fiber.new { Fiber.yield }
            t.resume
            Thread.new { t.kill rescue nil }.join
            res << t.resume(7)
            k = Fiber.new do
              Fiber.yield
            ensure
              Fiber.new { Fiber.yield 1 }.resume
            end
            k.resume
            res << k.kill.equal?(k)
            a = Fiber.new { |x| Fiber.current.kill }
            res << a.resume(9)
            b = Fiber.new { Fiber.yield; Fiber.new { Fiber.yield 3 }.resume; Fiber.current.kill }
            b.resume
            res << b.resume(1)
            c = Fiber.new { Fiber.yield; Fiber.current.kill }
            c.resume
            res << c.resume(1, 2)
            root = Fiber.current
            d = Fiber.new { root.transfer; Fiber.current.kill }
            d.transfer
            res << d.transfer(:tr)
            GC.start
            res
            "##,
    );
}

#[test]
fn fiber_yield_inline_drops_folded_ivar() {
    // #2528: `if @stop > 0` after an inlined `Fiber.yield` must be
    // guarded again on resume. `@stop` was folded to its only value (0)
    // while the method was warmed; it changed while the fibers were
    // suspended in the yield.
    run_test_once(
        r#"
            class Pool
              def initialize = @stop = 0
              attr_writer :stop
              def chk(results, i)
                Fiber.yield
                if @stop > 0
                  results << i
                end
                nil
              end
            end
            pool = Pool.new
            results = []
            200.times { f = Fiber.new { pool.chk(results, 0) }; f.resume; f.resume }
            fibers = 5.times.map { |i| Fiber.new { pool.chk(results, i) } }
            fibers.each(&:resume)
            pool.stop = 1
            fibers.each(&:resume)
            results.sort
            "#,
    );
}

#[test]
fn fiber_yield_inline_sees_redefined_method() {
    // #2528: a method redefined while fibers are suspended in an inlined
    // `Fiber.yield` must be called anew after the resume, not the
    // body the compiler resolved (and inlined) before the yield.
    run_test_once(
        r#"
            class Pool
              def flag = 0
              def chk(results, i)
                Fiber.yield
                results << [i, flag]
                nil
              end
            end
            pool = Pool.new
            results = []
            200.times { f = Fiber.new { pool.chk([], 0) }; f.resume; f.resume }
            fibers = 3.times.map { |i| Fiber.new { pool.chk(results, i) } }
            fibers.each(&:resume)
            class Pool
              def flag = 1
            end
            fibers.each(&:resume)
            results
            "#,
    );
}

/// What running `code` after `setup` leaves counted in the malloc-driven
/// GC trigger, as this thread saw it.
fn malloc_growth(setup: &str, code: &str) -> isize {
    let mut globals = crate::Globals::new_test();
    let path = std::path::Path::new(".");
    globals.run(setup, path).unwrap();
    let before = crate::alloc::thread_malloc_net();
    globals.run(code, path).unwrap();
    crate::alloc::thread_malloc_net() - before
}

#[test]
fn a_suspended_fiber_weighs_pages_not_its_whole_stack() {
    // #2674: the 256 KiB stack of each fiber counted as malloc growth, so
    // twenty fibers asked for a collection.
    let growth = malloc_growth(
        "$keep = []; GC.start; nil",
        "200.times { f = Fiber.new { Fiber.yield 1 }; f.resume; $keep << f }; nil",
    );
    assert!(growth < 200 * 32 * 1024, "{growth}");
    // The stack still counts for something: only a collection gives back
    // the stack of a fiber that is dropped suspended.
    assert!(growth >= 200 * 8 * 1024, "{growth}");
}

#[test]
fn a_terminated_fiber_holds_no_stack() {
    // The fibers are all alive as objects, so no collection gave their
    // stacks back: the switch back from the finished body did.
    let growth = malloc_growth(
        "$keep = []; GC.start; nil",
        "200.times { f = Fiber.new { 1 }; f.resume; $keep << f }
         200.times { e = [1, 2].each; e.next; e.next; (e.next rescue nil); $keep << e }
         nil",
    );
    assert!(growth < 400 * 8 * 1024, "{growth}");
}

#[test]
fn fiber_stacks_are_reused() {
    let (many, depth) = if cfg!(feature = "gc-stress") {
        (20, 10_000)
    } else {
        (300, 1_000_000)
    };
    run_test_once(&format!(
        r##"
            def deep(n) = n == 0 ? 0 : 1 + deep(n - 1)
            res = []
            # A finished fiber's stack goes to the next one.
            res << {many}.times.map {{ |i| Fiber.new {{ |x| x * 2 }}.resume(i) }}.sum
            # Suspended ones each keep their own, across a collection.
            fs = {many}.times.map {{ |i|
              f = Fiber.new {{ |x| y = Fiber.yield(x + 1); x + y }}
              [f, f.resume(i)]
            }}
            GC.start
            res << fs.each_with_index.map {{ |(f, v), i| v + f.resume(i) }}.sum
            res << fs.map {{ |f, _| f.alive? }}.uniq
            # A stack that overflowed serves the next fiber, and overflows
            # again where it should.
            res << 3.times.map {{
              Fiber.new {{
                begin
                  deep({depth})
                rescue SystemStackError
                  :stack_error
                end
              }}.resume
            }}
            res << Fiber.new {{ deep(100) }}.resume
            # One that ended by an exception or a kill.
            res << 5.times.map {{ (Fiber.new {{ raise "x" }}.resume rescue $!.message) }}
            f = Fiber.new {{ Fiber.yield 1 }}
            f.resume
            res << f.kill.alive?
            res << Fiber.new {{ :after }}.resume
            # Enumerators dropped after one `next`.
            a = [1, 2, 3]
            res << {many}.times.sum {{ a.each.next }}
            e = a.each
            e.next
            GC.start
            res << e.next
            res
        "##
    ));
}

#[test]
fn a_fiber_has_room_to_load_code() {
    // #2741: turning a file's syntax tree into bytecode takes several
    // hundred KiB of native stack, more than the 192 KiB a fiber used to
    // have beneath its Ruby frames, so a `require`, an `eval` or the first
    // use of an autoloaded builtin class ran into the guard page there.
    run_test_once(
        r##"
            res = []
            res << Fiber.new { require "time"; Time.respond_to?(:parse) }.resume
            res << Fiber.new { require "erb"; ERB.new("<%= 1 + 2 %>").result }.resume
            res << Fiber.new { eval("[" * 24 + "]" * 24).flatten.size }.resume
            res << Fiber.new { eval("(" * 12 + "1" + ")" * 12) }.resume
            res << Fiber.new { require "rbconfig"; RbConfig::CONFIG["host_os"].class.to_s }.resume
            res << Fiber.new { (1..3).lazy.map { _1 * 2 }.first(2) }.resume
            res << Enumerator.new { |y| y << (1..4).lazy.select(&:even?).to_a }.next
            res
        "##,
    );
}

#[test]
fn a_fiber_recurses_as_deep_as_on_cruby() {
    // #2742: with a 64 KiB budget for its Ruby frames a fiber gave up at
    // 406 plain calls (CRuby: 1,360) and at 139 through a block (476), and
    // could not `inspect` an Array nested 30 deep.
    run_test_once(
        r##"
            def plain(n) = n == 0 ? 0 : 1 + plain(n - 1)
            def through_a_block(n)
              return 0 if n == 0
              [1].each { return 1 + through_a_block(n - 1) }
            end
            def with_keywords(n, a: 1, b: 2) = n == 0 ? 0 : 1 + with_keywords(n - 1, a: a, b: b)
            nested = []
            50.times { nested = [nested] }
            [
              Fiber.new { plain(1200) }.resume,
              Fiber.new { through_a_block(400) }.resume,
              Fiber.new { with_keywords(1000) }.resume,
              Fiber.new { nested.inspect.size }.resume,
              Fiber.new { nested == Marshal.load(Marshal.dump(nested)) }.resume,
              Enumerator.new { |y| y << plain(1200) }.next,
            ]
        "##,
    );
}

#[test]
fn nested_source_is_lowered_within_a_fiber_s_stack() {
    // #2741: every level of nesting goes through `Lowerer::lower_node`,
    // whose frame was 24 KiB in a release build (each arm of its `match`
    // kept its temporaries in a slot of its own), so that twenty nested
    // calls overflowed even a 1 MiB fiber stack.
    run_test_once(
        r##"
            def f(x) = x
            [
              Fiber.new { eval("[" * 50 + "]" * 50).flatten.size }.resume,
              Fiber.new { eval("(" * 70 + "1" + ")" * 70) }.resume,
              Fiber.new { eval("f(" * 50 + "2" + ")" * 50) }.resume,
              Fiber.new { eval("{a: " * 50 + "3" + "}" * 50).to_s.size }.resume,
              Fiber.new { eval("if true then " * 50 + "4" + " end" * 50) }.resume,
              Fiber.new { eval("[5].each { " * 25 + "$nested = 6" + " }" * 25); $nested }.resume,
              Fiber.new { eval("!" * 100 + "true") }.resume,
            ]
        "##,
    );
}

/// `Fiber.new` is `Class#new`, so a subclass's `initialize` runs, and a
/// fiber it does not pass on to `Fiber#initialize` has no body (#3174).
#[test]
fn fiber_subclass_initialize() {
    run_test_with_prelude(
        r##"
            res = []
            t = ->(&b) { res << (begin; b.call; rescue => e; [e.class, e.message]; end) }
            t.() { FibArg.new(1) { |x| [x, Fiber.current.a, Fiber.current.class] }.resume(9) }
            t.() { FibNoSuper.new(1) { 3 }.resume }
            t.() { FibNoSuper.new(1).alive? }
            t.() { FibOwnBlock.new.resume(4) }
            t.() { FibWrap.new { 41 }.resume }
            t.() { FibForward.new(blocking: true) { Fiber.current.blocking? }.resume }
            t.() { FibForward.new(storage: { a: 1 }) { Fiber[:a] }.resume }
            t.() { FibTwice.new { 1 } }
            t.() { FibThread.new { 41 }.resume }
            GC.start
            t.() { FibLate.new { 41 }.resume }
            t.() { [FibPlain.new(1) { 5 }.resume, FibPlain.new(storage: { a: 6 }) { Fiber[:a] }.resume] }
            t.() do
              f = -> { FibRedefined.new { 7 }.resume }
              a = f.()
              FibRedefined.class_eval { def initialize(&b) = super { b.call + 1 } }
              b = f.()
              FibRedefined.class_eval { remove_method :initialize }
              [a, b, f.()]
            end
            res
        "##,
        r##"
            class FibArg < Fiber
              def initialize(a, k: 2, &b) = (@a = [a, k]; super(&b))
              attr_reader :a
            end
            class FibNoSuper < Fiber; def initialize(a); end; end
            class FibOwnBlock < Fiber; def initialize = super() { |x| [:own, x] }; end
            class FibWrap < Fiber; def initialize(&b) = super { b.call + 1 }; end
            class FibForward < Fiber; def initialize(*, **) = super; end
            class FibTwice < Fiber; def initialize(&b) = (super; super); end
            class FibThread < Fiber; def initialize(&b) = Thread.new { super(&b) }.join; end
            class FibLate < Fiber
              def initialize(&b) = (3.times { GC.start }; super; 3.times { GC.start(full_mark: false) })
            end
            class FibPlain < Fiber; end
            class FibRedefined < Fiber; end
        "##,
    );
}

/// What `Fiber#initialize` takes and refuses (#3174).
#[test]
fn fiber_initialize_arguments() {
    run_test(
        r##"
            res = []
            t = ->(&b) { res << (begin; b.call; rescue => e; [e.class, e.message]; end) }
            t.() { Fiber.new(1, 2) { 3 }.resume }
            t.() { Fiber.new({ blocking: true }) { Fiber.current.blocking? }.resume }
            t.() { Fiber.new(blocking: nil) { Fiber.current.blocking? }.resume }
            t.() { Fiber.new(foo: 1, bar: 2) {} }
            t.() { Fiber.new("a" => 1) {} }
            t.() { Fiber.new(foo: 1) }
            t.() { Fiber.new(storage: 1) }
            t.() { Fiber.new(storage: 1) {} }
            t.() { Fiber.new(storage: { "a" => 1 }) {} }
            t.() { Fiber.new(storage: { a: 1 }.freeze) {} }
            Fiber.new(storage: { q: 1 }) do
              t.() { [{}, { storage: true }, { storage: nil }].map { |o| Fiber.new(**o) { Fiber[:q] }.resume } }
            end.resume
            t.() { Fiber.new { 1 }.send(:initialize) { 2 } }
            t.() { Fiber.current.send(:initialize) { 2 } }
            t.() { f = Fiber.allocate; [f.send(:initialize) { 5 }.equal?(f), f.resume] }
            t.() { f = Fiber.new { 1 }.dup; f.send(:initialize) { 5 }; f.resume }
            t.() { Fiber.new(&:to_s).resume(3) }
            t.() { Fiber.new(&->(a, b) { [a, b] }).resume(1) }
            res << Fiber.private_instance_methods(false).include?(:initialize)
            res << Fiber.instance_method(:initialize).arity
            res
        "##,
    );
}

/// Runs *code* as the file `bt.rb` from line 1, for the lines of its frames
/// not to depend on what the harness puts around it.
fn run_backtrace_test(code: &str) {
    run_test_once(&format!(
        "eval(<<'BT_SOURCE', TOPLEVEL_BINDING.dup, 'bt.rb', 1)\n{code}\nBT_SOURCE\n"
    ));
}

/// `Fiber#backtrace` / `#backtrace_locations` of a fiber in each state
/// (#2592).
#[test]
fn fiber_backtrace_states() {
    run_backtrace_test(
        r##"
            def bt_err = (yield rescue "#{$!.class}: #{$!.message}")
            def bt_inner(x)
              y = x + 1
              Fiber.yield(y)
            end
            def bt_outer(x)
              [1].each do |i|
                bt_inner(x)
              end
            end
            a = []
            f = Fiber.new { bt_outer(1) }
            a << f.backtrace << f.backtrace_locations << f.backtrace(1)
            f.resume
            a << f.backtrace << f.backtrace_locations.map(&:to_s)
            loc = f.backtrace_locations(0, 1)[0]
            a << [loc.lineno, loc.label, loc.base_label, loc.path]
            a << f.backtrace(1) << f.backtrace(0, 2) << f.backtrace(1..2) << f.backtrace(99)
            a << bt_err { f.backtrace(-1) } << bt_err { f.backtrace(1, 2, 3) }
            f.resume
            a << f.backtrace << f.backtrace_locations << f.backtrace(1)
            a << Fiber.new { Fiber.current.backtrace }.resume
            a << Fiber.new { Fiber.current.backtrace_locations.map(&:to_s) }.resume
            a << bt_err { Fiber.allocate.backtrace } << bt_err { Fiber.allocate.backtrace_locations }
            main = Fiber.current
            a << Fiber.new { main.backtrace(0, 1) }.resume
            g = nil
            f = Fiber.new { g.transfer }
            g = Fiber.new { f.backtrace }
            a << f.transfer
            f = Fiber.new { eval("Fiber.yield", binding, "foo.rb", 77) }
            f.resume
            a << f.backtrace
            a
        "##,
    );
}

/// A `Fiber.yield` compiled code runs in line pushes no frame, but is in
/// the backtrace at its line, under the methods inlined around it (#2592).
#[test]
fn fiber_backtrace_compiled_yield() {
    run_backtrace_test(
        r##"
            def bt_leaf(x) = Fiber.yield(x)
            def bt_mid(x)
              bt_leaf(x)
            end
            def bt_two(a)
              z = a + 1
              Fiber.yield a,
                z
            end
            def bt_body(n)
              i = 0
              while i < n
                bt_mid(i)
                [1].each { |k|
                  bt_two(k)
                }
                Fiber.yield
                i += 1
              end
            end
            f = Fiber.new { bt_body(1000) }
            bts = 600.times.map do |i|
              f.resume
              GC.start if i % 200 == 0
              f.backtrace
            end
            [bts.tally, bts.last(3)]
        "##,
    );
}

/// A fiber of another thread, the thread's root fiber included, while the
/// thread lives and after it ended (#2592).
#[test]
fn fiber_backtrace_other_thread() {
    run_backtrace_test(
        r##"
            root = sub = nil
            t = Thread.new do
              root = Fiber.current
              sub = Fiber.new { Fiber.yield }
              sub.resume
              Thread.stop
            end
            Thread.pass until t.stop?
            a = [root.backtrace, sub.backtrace]
            t.kill
            t.join
            a << root.backtrace << sub.backtrace
        "##,
    );
}
