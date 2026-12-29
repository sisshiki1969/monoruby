use crate::tests::*;

#[test]
fn thread_svar_scope_is_per_thread() {
    // A thread body owns its `$~` / `$1` / `$_`: the spawner's
    // values don't leak in, and the body's don't leak back out
    // (CRuby gives the new context its own root svar container).
    run_test(
        r#"
            "foo" =~ /(o+)/
            r = []
            t = Thread.new do
              r << ["initial", $~.to_a, $1]
              "bar" =~ /(a)/
              r << ["after-match", $~.to_a, $1]
              [1].each { "zzz" =~ /(z+)/ }
              r << ["after-nested-block", $1]
              r << ["in-method", (def __h; "q" =~ /(q)/; $1; end; __h)]
              r << ["after-method-call", $1]
            end
            t.join
            r << ["spawner-after-join", $~.to_a, $1]
            r
            "#,
    );
    // `$_` is scoped the same way (same container, index 1).
    run_test(
        r#"
            $_ = "main"
            t = Thread.new { $_ = "child"; $_ }
            v = t.value
            [v, $_]
            "#,
    );
    // Two threads started from the *same* proc still get separate
    // containers.
    run_test(
        r#"
            body = proc { "x#{Thread.current[:n]}" =~ /(x\d)/; $1 }
            a = Thread.new { Thread.current[:n] = 1; body.call }
            b = Thread.new { Thread.current[:n] = 2; body.call }
            [a.value, b.value].sort
            "#,
    );
}

#[test]
fn thread_value_survives_a_collection_in_the_exit_hooks() {
    // The body's heap result is unrooted until the thread records it;
    // the exit hooks (`__unlock_on_exit`) run Ruby in between (#1880).
    run_test_once(
        r#"
            begin
              GC.stress = true
              a = Thread.new { "abc" + "d" }.value
              b = Thread.new { sleep 0.01; [1, "x" * 3] }.value
              m = Mutex.new
              c = Thread.new { m.lock; { k: "v" * 2 } }.value
              [a, b, c]
            ensure
              GC.stress = false
            end
            "#,
    );
}

#[test]
fn thread_exception_survives_a_collection_in_the_exit_hooks() {
    // The body's terminating error is the only reference to its
    // exception object while the exit hooks run Ruby (#1880).
    run_test_once(
        r#"
            class E1880 < StandardError
              def initialize(tag) = (@tag = tag; super("boom " + tag))
              attr_reader :tag
            end
            def ret1880 = Thread.new { return "r" * 2 }
            begin
              Thread.report_on_exception = false
              GC.stress = true
              res = []
              begin
                Thread.new { raise E1880.new("t" * 3) }.join
              rescue E1880 => e
                res << [e.message, e.tag]
              end
              m = Mutex.new
              begin
                Thread.new { m.lock; raise E1880.new("u" * 3) }.value
              rescue E1880 => e
                res << [e.message, e.tag]
              end
              begin
                ret1880.value
              rescue LocalJumpError => e
                res << [e.message, e.exit_value, e.reason]
              end
              res
            ensure
              GC.stress = false
              Thread.report_on_exception = true
            end
            "#,
    );
}

#[test]
fn thread_new_join_value() {
    run_test(r#"Thread.new { 42 }.value"#);
    run_test(
        r#"
            counter = [0]
            t = Thread.new { counter[0] += 1 }
            t.value
            counter[0]
            "#,
    );
    run_test_once(
        r#"
            t = Thread.new { 3 * 4 }
            [t.is_a?(Thread), t.value, t.join == t, t.alive?, t.status]
            "#,
    );
    run_test_once(r#"Thread.new(1, 2, 3) { |a, b, c| a + b + c }.value"#);
}

#[test]
fn thread_concurrency_with_queue_like_handoff() {
    // Both threads make progress and join works.
    run_test_once(
        r#"
            order = []
            t = Thread.new { order << :thread }
            t.join
            order << :main
            order
            "#,
    );
    // The creator keeps running after Thread.new (#2345): the body
    // starts at the creator's first blocking call (here, the join).
    run_test_once(
        r#"
            order = []
            t = Thread.new { order << :thread }
            order << :main
            t.join
            order
            "#,
    );
    // ... so a thread can be set up before its body runs.
    run_test_once(
        r#"
            t = Thread.new { raise "boom" }
            t.report_on_exception = false
            [(t.join rescue $!.message), t.status]
            "#,
    );
    // Two threads interleave at sleep points.
    run_test_once(
        r#"
            log = []
            t1 = Thread.new { 3.times { |i| log << [:a, i]; sleep 0.01 } }
            t2 = Thread.new { 3.times { |i| log << [:b, i]; sleep 0.01 } }
            t1.join
            t2.join
            log.sort
            "#,
    );
}

#[test]
fn thread_status_and_pass() {
    run_test_once(
        r#"
            t = Thread.new { sleep }
            Thread.pass while t.status != "sleep"
            st = t.status
            t.wakeup
            t.join
            [st, t.status, t.stop?, t.alive?]
            "#,
    );
    run_test_once(r#"Thread.pass"#);
    run_test_once(r#"[Thread.current == Thread.main, Thread.current.alive?]"#);
    run_test_once(r#"Thread.current.status"#);
    // `wakeup` on a thread that is not sleeping (here the caller
    // itself) does nothing and answers the thread.
    run_test_once(r#"Thread.current.wakeup.equal?(Thread.current)"#);
}

#[test]
fn thread_backtrace_states() {
    // Live parked thread: an Array whose Ruby frames match CRuby's
    // (block in <main>); dead thread: nil; current thread: contains
    // the calling frame. Native frames render as <internal>:… in
    // monoruby, so compare only CRuby-portable properties.
    run_test_once(
        r#"
            res = []
            t = Thread.new { sleep }
            Thread.pass while t.status != "sleep"
            bt = t.backtrace
            res << bt.class.to_s
            res << bt.any? { |l| l.include?("block in <main>") }
            res << bt.any? { |l| l.include?("sleep") }
            t.kill
            t.join
            res << t.backtrace.inspect
            res << Thread.current.backtrace.any? { |l| l.include?("<main>") }
            res
            "#,
    );
    // The mspec TimeoutAction shape: a watchdog thread dumps
    // every thread's backtrace, including the parked main thread's.
    run_test_once(
        r#"
            res = nil
            watcher = Thread.new do
              res = Thread.list.map { |th| th.backtrace.class.to_s }
            end
            watcher.join
            res
            "#,
    );
}

#[test]
fn thread_exception_propagates_on_join() {
    run_test(
        r#"
            t = Thread.new { raise ArgumentError, "boom" }
            begin
              t.join
              :no_error
            rescue ArgumentError => e
              e.message
            end
            "#,
    );
    run_test(
        r#"
            t = Thread.new { raise "boom" }
            Thread.pass until t.status.nil?
            [t.status, t.alive?]
            "#,
    );
}

#[test]
fn thread_join_timeout() {
    run_test_once(
        r#"
            t = Thread.new { sleep }
            r = t.join(0.05)
            t.wakeup
            t.join
            [r, t.status]
            "#,
    );
}

#[test]
fn thread_join_self_raises() {
    run_test_error(r#"Thread.current.join"#);
    run_test_error(r#"Thread.new"#);
}

#[test]
fn thread_sleep_interleaves_with_main() {
    // The interleave is enforced by handshakes, not by racing two
    // timers: the old shape (`sleep 0.05` in the thread vs `sleep
    // 0.01` in main) flaked on loaded CI runners whenever either
    // side overslept past the other, on the CRuby reference run as
    // much as on monoruby. Reaching `status == "sleep"` proves the
    // first leg ran and the thread is parked; `v << 2` lands while
    // it sleeps (the property under test); `wakeup` resumes it
    // deterministically.
    run_test_once(
        r#"
            v = []
            t = Thread.new { v << 1; sleep; v << 3 }
            Thread.pass while t.status != "sleep"
            v << 2
            t.wakeup
            t.join
            v
            "#,
    );
    // A *timed* sleep expires on its own — no ordering asserted, so
    // no load sensitivity: `join` waits however long the runner
    // takes, and only the resumption is checked.
    run_test_once(
        r#"
            t = Thread.new { sleep 0.01; :woke }
            t.value
            "#,
    );
}

#[test]
fn thread_body_bare_return_raises_localjumperror() {
    run_test(
        r#"
            begin
              Thread.new { return }.value
              :no_error
            rescue LocalJumpError
              :local_jump
            end
            "#,
    );
}

#[test]
fn thread_current_and_locals() {
    run_test_once(
        r#"
            Thread.current[:k] = 42
            Thread.current.thread_variable_set(:tv, 7)
            [Thread.current[:k], Thread.current.thread_variable_get(:tv)]
            "#,
    );
}

#[test]
fn thread_blocking_io_yields_to_scheduler() {
    // The copy_stream partial-read pattern: a thread copies into a
    // pipe while the main thread drains it one byte at a time.
    run_test_once(
        r#"
            from_out, from_in = IO.pipe
            to_out, to_in = IO.pipe
            from_in.write "1234"
            from_in.close
            th = Thread.new { IO.copy_stream(from_out, to_in) }
            copied = ""
            4.times { copied += to_out.read(1) }
            th.join
            copied
            "#,
    );
    // A thread parked in gets is fed by main.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.gets }
            Thread.pass while t.status != "sleep"
            w.puts "hello"
            t.value
            "#,
    );
    // Main parked in read is fed by a thread.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.02; w.write "x"; w.close }
            v = r.read
            t.join
            v
            "#,
    );
    // IO.select waits without blocking the writer thread.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.02; w.write "z" }
            ready = IO.select([r], nil, nil, 5)
            v = [ready[0][0] == r, r.read(1)]
            t.join
            v
            "#,
    );
    // Two threads ping-pong over a pair of pipes.
    run_test_once(
        r#"
            a_r, a_w = IO.pipe
            b_r, b_w = IO.pipe
            t = Thread.new { 3.times { v = a_r.gets.chomp; b_w.puts (v.to_i + 1).to_s } }
            res = []
            3.times { |i| a_w.puts (i*10).to_s; res << b_r.gets.chomp.to_i }
            t.join
            res
            "#,
    );
}

#[test]
fn thread_blocking_io_midway_yields_to_scheduler() {
    // read(n) needing more bytes than the pipe holds: the reader
    // consumes the first chunk, parks *mid-operation*, and finishes
    // when the rest arrives (entry-only parking would block the
    // process here).
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.read(6) }
            w.write "abc"
            Thread.pass while t.status != "sleep"
            w.write "def"
            t.value
            "#,
    );
    // gets parking mid-line: the separator arrives after a partial
    // line was already consumed.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.gets }
            w.write "hel"
            Thread.pass while t.status != "sleep"
            w.write "lo\n"
            t.value
            "#,
    );
    // Slurping read (no length) across several chunks, then EOF.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.read }
            w.write "a" * 100
            Thread.pass while t.status != "sleep"
            w.write "b" * 100
            Thread.pass while t.status != "sleep"
            w.close
            t.value
            "#,
    );
    // A write larger than the pipe capacity: the writer parks
    // mid-write while main drains; nothing is lost or duplicated.
    run_test_once(
        r#"
            r, w = IO.pipe
            data = "xyz" * 70_000
            t = Thread.new { n = w.write(data); w.close; n }
            got = r.read
            [t.value, got.size, got == data]
            "#,
    );
    // readpartial parking mid-operation (needs at least one byte).
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.readpartial(10) }
            Thread.pass while t.status != "sleep"
            w.write "pq"
            t.value
            "#,
    );
    // An fd left non-blocking by read_nonblock: buffered reads on it
    // must still act blocking (CRuby waits instead of raising EAGAIN),
    // including with no other live threads.
    run_test_once(
        r#"
            r, w = IO.pipe
            a = r.read_nonblock(1, exception: false)
            w.write "hello"
            w.close
            [a, r.read]
            "#,
    );
    // Same, with the wait actually exercised: the reader parks on the
    // non-blocking fd until the writer thread supplies data.
    run_test_once(
        r#"
            r, w = IO.pipe
            a = r.read_nonblock(1, exception: false)
            t = Thread.new { sleep 0.02; w.write "k"; w.close }
            v = r.read
            t.join
            [a, v]
            "#,
    );
    // ... and with NO other live threads (the single-thread poll(2)
    // wait): the data is produced by a child process instead.
    run_test_once(
        r#"
            io = IO.popen("sleep 0.05; echo hi")
            a = io.read_nonblock(1, exception: false)
            v = io.gets
            io.close
            [a, v]
            "#,
    );
    // Writing to a popen'd child stdin past the pipe capacity: the
    // POLLOUT park resolves to the write-side fd (not the fd
    // `fileno` reports), while another thread stays live.
    run_test_once(
        r#"
            io = IO.popen("sleep 0.05; cat > /dev/null", "w")
            t = Thread.new { sleep 0.3 }
            n = io.write("x" * 200_000)
            io.close
            t.join
            n
            "#,
    );
    // gets with a multi-byte custom separator split across chunks
    // (the byte-at-a-time getline loop parks and re-reads pushback).
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.gets("!!") }
            w.write "ab!"
            Thread.pass while t.status != "sleep"
            w.write "!cd"
            v = t.value
            w.close
            [v, r.read]
            "#,
    );
    // Paragraph-mode gets parking mid-paragraph.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.gets("") }
            w.write "para\n"
            Thread.pass while t.status != "sleep"
            w.write "\nnext"
            t.value
            "#,
    );
}

#[test]
fn thread_exception_forwarding_to_main() {
    // SystemExit escaping a thread is re-raised in the main thread
    // (CRuby: `exit` from a thread terminates the process through
    // main). Previously main slept forever and the scheduler's
    // deadlock detector aborted with an uncatchable FatalError —
    // which killed entire mspec runs at core/kernel/exit_spec.rb.
    run_test_once(
        r#"
            r = []
            ready = false
            t = Thread.new {
              Thread.pass until ready
              begin
                exit 42
              rescue SystemExit => e
                r << :in_thread
                raise e
              end
            }
            begin
              ready = true
              sleep
            rescue SystemExit
              r << :in_main
            end
            r << (begin; t.value; rescue SystemExit; :value_raises; end)
            r
            "#,
    );
    // Thread#abort_on_exception: the terminating exception is
    // forwarded to main (net-http's spec fixture server threads set
    // this; the method was missing entirely).
    run_test_once(
        r#"
            t = Thread.new { Thread.current.abort_on_exception = true; sleep 0.02; raise "boom" }
            v = begin
              sleep
            rescue => e
              e.message
            end
            t.join rescue nil
            [v, t.abort_on_exception]
            "#,
    );
    // Thread.abort_on_exception (the global default) does the same.
    run_test_once(
        r#"
            Thread.abort_on_exception = true
            t = Thread.new { sleep 0.02; raise ArgumentError, "global" }
            v = begin
              sleep
            rescue ArgumentError => e
              e.message
            end
            Thread.abort_on_exception = false
            t.join rescue nil
            [v, Thread.abort_on_exception]
            "#,
    );
}

#[test]
fn thread_fd_waiters_not_starved_by_busy_threads() {
    // A busy thread that never blocks (only `Thread.pass`es) keeps the
    // ready queue non-empty forever; fd-parked threads must still be
    // woken when their fd becomes ready (issue #950: the scheduler
    // only polled fds in its idle branch, live-locking this pattern).
    run_test_once(
        r#"
            r, w = IO.pipe
            stop = false
            busy = Thread.new { Thread.pass until stop }
            t = Thread.new { r.read(2) }
            w.write "hi"
            v = t.value
            stop = true
            busy.join
            v
            "#,
    );
    // Main spinning in `Thread.pass while …` never reaches the
    // scheduler's idle branch either; fd waiters must be promoted
    // from the pass path too.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { r.read(2) }
            feeder = Thread.new { w.write "ok" }
            Thread.pass while t.alive?
            feeder.join
            t.value
            "#,
    );
}

#[test]
fn queue_pop_timeout_validation() {
    // `timeout:` must be nil or Numeric. `false` in particular must
    // not be treated as "no timeout" — it used to fall through to the
    // unbounded park branch and block forever (deadlock FatalError in
    // ruby/spec shared/queue/deque.rb).
    run_test_once(
        r#"
            q = Thread::Queue.new
            r = []
            begin; q.pop(timeout: "1"); rescue TypeError => e; r << e.message; end
            begin; q.pop(timeout: false); rescue TypeError => e; r << e.message; end
            begin; q.pop(timeout: true); rescue TypeError => e; r << e.message; end
            begin; q.pop(true, timeout: 1); rescue ArgumentError => e; r << e.message; end
            begin; q.pop(timeout: :sym); rescue TypeError => e; r << e.message; end
            sq = Thread::SizedQueue.new(1)
            begin; sq.push(1, timeout: "1"); rescue TypeError => e; r << e.message; end
            class TimeoutConv; def to_f; 0.001; end; end
            class TimeoutBad; def to_f; "x"; end; end
            begin; q.pop(timeout: TimeoutBad.new); rescue TypeError => e; r << e.message; end
            q << 1
            r << q.pop(timeout: TimeoutConv.new)
            q << 2
            r << q.pop(timeout: 5)
            r
            "#,
    );
}

#[test]
fn native_offload_flock_and_fifo() {
    // Kernel-blocking syscalls must hold up only the calling thread,
    // not the process (they run with the GVL released,
    // doc/threads.md §9). Both of these hang the whole
    // interpreter without it.
    run_test_once(
        r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_flock_test_#{Process.pid}")
            f1 = File.open(path, "w")
            f2 = File.open(path, "w")
            f1.flock(File::LOCK_EX)
            r = []
            t = Thread.new { f2.flock(File::LOCK_EX); r << :locked; f2.flock(File::LOCK_UN); :done }
            sleep 0.05
            r << t.alive?
            r << (r.include?(:locked) ? :early : :blocked_ok)
            f1.flock(File::LOCK_UN)
            r << t.value
            f1.close; f2.close; File.delete(path)
            r
            "#,
    );
    run_test_once(
        r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_fifo_test_#{Process.pid}")
            File.mkfifo(path)
            r = []
            t = Thread.new { File.open(path, "r") { |io| r << io.read } }
            sleep 0.05
            r << t.alive?
            File.open(path, "w") { |io| io.write "hi" }
            t.join
            File.delete(path)
            r
            "#,
    );
}

#[test]
fn preempt_busy_main_lets_thread_run() {
    // Timeslice preemption: a busy-looping main thread must not
    // starve a runnable thread forever. This also probes the
    // JIT captured-local protocol: `done` is captured by the thread
    // block, so the loop condition must re-read the (heap) frame
    // slot every iteration — a stale register cache would spin
    // forever. Hangs without preemption.
    run_test(
        r#"
            done = false
            i = 0
            t = Thread.new { done = true }
            until done
              i += 1
            end
            t.join
            [done, i >= 0]
            "#,
    );
    // Float (xmm-cached) loop variant of the same pattern. The
    // do-while form guarantees at least one iteration, so the
    // assertion does not depend on whether the thread got scheduled
    // before the loop started.
    run_test(
        r#"
            stop = false
            t = Thread.new { stop = true }
            sum = 0.0
            begin
              sum += 1.0
            end until stop
            t.join
            [stop, sum >= 1.0]
            "#,
    );
}

#[test]
fn preempt_kill_busy_thread() {
    // `Thread#kill` must reach a thread spinning in a loop that
    // never parks: the kill is delivered at the target's next
    // timeslice boundary. Hangs without preemption (the target
    // never yields, and pre-preemption main's `sleep` was never
    // woken because the busy thread kept the scheduler loop
    // dispatching it).
    run_test_once(
        r#"
            t = Thread.new { loop {} }
            sleep 0.05
            t.kill
            t.join
            [t.alive?, t.status]
            "#,
    );
}

#[test]
fn preempt_sleeper_wakes_under_busy_main() {
    // A thread's expired `sleep` must be noticed even though main
    // never parks.
    run_test_once(
        r#"
            r = []
            t = Thread.new { sleep 0.05; r << :woke }
            x = 0
            x += 1 while r.empty?
            t.join
            [r, x >= 0]
            "#,
    );
}

#[test]
fn thread_gc_while_main_parked_inside_fiber() {
    // Main parks *inside a fiber* (`sleep` in an Enumerator body); a
    // thread then runs and triggers GC. The scheduler used to
    // publish the parking (fiber) executor as `main_exec`, so the GC
    // marked only the fiber's frame chain — every object referenced
    // solely from the main thread's root frames (here `arr`, and the
    // Enumerator itself) was freed and later used: a use-after-free
    // that killed full ruby/spec core runs.
    // `arr` must live in a frame that is NOT on the fiber block's
    // lexical outer chain (the outer chain is marked through the
    // fiber's own frames); only the cfp chain of the main root
    // executor reaches it.
    run_test_once(
        r#"
            def make_enum
              Enumerator.new { |y| sleep 0.05; y << :done }
            end

            def hold_and_wait(e)
              arr = Array.new(64) { |i| [i, i.to_s] }
              v = e.next
              [v, arr.all? { |a| a[0] == a[1].to_i }, arr.size]
            end

            t = Thread.new { 20.times { GC.start; Thread.pass } }
            r = hold_and_wait(make_enum)
            t.join
            r
            "#,
    );
}

#[test]
fn thread_block_param_of_cross_thread_frame() {
    // Reading a `&block` parameter (lazily materialized by monoruby)
    // from inside a thread: the parameter's lexical home is a
    // heap-promoted frame owned by the *main* thread's frame chain.
    // Used to abort the whole process on `parent_fiber.unwrap()` while
    // searching the thread's own chain for it (issue #950).
    run_test_once(
        r#"
            def go(&block)
              t = Thread.new { block.call { :x } }
              t.value
            end
            go { |&pause| pause.call }
            "#,
    );
    // The ruby/spec kernel_raise pattern that surfaced it: Thread#raise
    // into a thread parked via a block-provided pause, then join.
    run_test_once(
        r#"
            class BlockRaiser
              def self.raise_in_thread(*args, &block)
                t = Thread.new do
                  Thread.current.report_on_exception = false
                  if block_given?
                    block.call do
                      sleep
                    end
                  else
                    sleep
                  end
                end
                Thread.pass until t.stop?
                t.raise(*args)
                begin
                  t.join
                ensure
                  t.kill if t.alive?
                  Thread.pass while t.alive?
                end
              end
            end
            begin; raise "raised"; rescue => e; end
            begin
              BlockRaiser.raise_in_thread(e) { |&pause| pause.call }
            rescue => reraised
            end
            [reraised.class, reraised == e]
            "#,
    );
}

#[test]
fn thread_handle_interrupt_masking() {
    // Shared driver mirroring ruby/spec's handle_interrupt fixture:
    // raise into a thread inside a handle_interrupt block, observe
    // whether it fires inside (:interrupted) or at exit (:deferred).
    const DRIVER: &str = r#"
            def run_masked(timing, blocking = true)
              klass = Class.new(RuntimeError)
              pad = []
              in_hi = Queue.new
              cont = Queue.new
              th = Thread.new do
                begin
                  Thread.handle_interrupt(klass => timing) do
                    begin
                      in_hi << true
                      if blocking
                        Thread.pass
                        cont.pop
                      else
                        begin
                          cont.pop(true)
                        rescue ThreadError
                          Thread.pass
                          retry
                        end
                      end
                    rescue klass
                      pad << :interrupted
                    end
                  end
                rescue klass
                  pad << :deferred
                end
              end
              in_hi.pop
              Thread.pass while blocking && !th.stop?
              th.raise klass, "interrupt"
              cont << true
              th.join
              pad
            end
        "#;
    run_test_once(&format!("{DRIVER}\nrun_masked(:never)"));
    run_test_once(&format!("{DRIVER}\nrun_masked(:on_blocking)"));
    // Thread.pass is NOT a blocking call: :on_blocking defers when
    // the block never really blocks.
    run_test_once(&format!("{DRIVER}\nrun_masked(:on_blocking, false)"));
    run_test_once(&format!("{DRIVER}\nrun_masked(:immediate)"));
    // Entry delivery: unmasking with pending interrupts fires them
    // before the block runs; pending_interrupt? reflects the queue.
    run_test_once(
        r#"
            Thread.handle_interrupt(RuntimeError => :never) do
              current = Thread.current
              Thread.new { current.raise "interrupt immediate" }.join
              a = Thread.pending_interrupt?
              b = begin
                Thread.handle_interrupt(RuntimeError => :immediate) { :not_reached }
              rescue RuntimeError => e
                e.message
              end
              [a, b, Thread.pending_interrupt?]
            end
            "#,
    );
    // Class-filtered pending_interrupt? and hierarchy matching.
    run_test_once(
        r#"
            Thread.handle_interrupt(StandardError => :never) do
              current = Thread.current
              Thread.new { current.raise ArgumentError, "x" }.join
              r = [Thread.pending_interrupt?, Thread.pending_interrupt?(ArgumentError),
                   Thread.pending_interrupt?(TypeError)]
              begin
                Thread.handle_interrupt(Exception => :immediate) {}
              rescue ArgumentError
                r << :fired
              end
              r
            end rescue nil
            "#,
    );
    // Invalid mask arguments.
    run_test_error(r#"Thread.handle_interrupt(RuntimeError => :sometimes) {}"#);
    run_test_error(r#"Thread.handle_interrupt(1 => :never) {}"#);
}

#[test]
fn thread_io_select_edges() {
    // Timeout expiry with live threads returns nil.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.2 }
            v = IO.select([r], nil, nil, 0.02)
            t.kill; t.join
            v.inspect
            "#,
    );
    // Write-ready set while another thread is alive.
    run_test_once(
        r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.2 }
            ready = IO.select(nil, [w], nil, 5)
            t.kill; t.join
            ready[1][0] == w
            "#,
    );
    // #to_io conversion of non-IO entries.
    run_test_once(
        r#"
            r, w = IO.pipe
            w.write "x"
            box = Object.new
            box.define_singleton_method(:to_io) { r }
            t = Thread.new { sleep 0.2 }
            ready = IO.select([box], nil, nil, 5)
            t.kill; t.join
            ready[0][0] == box
            "#,
    );
    // All-empty select parks with status "sleep" until killed.
    run_test_once(
        r#"
            t = Thread.new { IO.select(nil, nil, nil, nil) }
            Thread.pass while t.status && t.status != "sleep"
            st = t.status
            t.kill
            t.join
            [st, t.status]
            "#,
    );
    // Enormous timeouts must not overflow (treated as forever).
    run_test_once(
        r#"
            t = Thread.new { IO.select(nil, nil, nil, 2**62) }
            Thread.pass while t.status && t.status != "sleep"
            t.kill
            t.join
            t.status
            "#,
    );
    run_test_once(
        r#"
            t = Thread.new { sleep(2**62) }
            Thread.pass while t.status && t.status != "sleep"
            t.kill
            t.join
            t.status
            "#,
    );
}

#[test]
fn thread_kill_semantics() {
    // kill runs ensure clauses, is not rescuable, dies cleanly.
    run_test_once(
        r#"
            r = []
            t = Thread.new { begin; sleep; rescue Exception => e; r << e.class; ensure; r << :ensure; end }
            Thread.pass while t.status != "sleep"
            t.kill
            t.join
            [r, t.status, t.alive?]
            "#,
    );
    // Killing a just-created thread: whether the body ran before the
    // kill is scheduling-dependent (in CRuby too, and under
    // preemption here), so assert only the convergent facts.
    run_test_once(
        r#"
            t = Thread.new { :body }
            t.kill
            t.join
            [t.status, t.alive?]
            "#,
    );
    // Thread.exit kills the current thread mid-body.
    run_test_once(
        r#"
            r = []
            t = Thread.new { r << 1; Thread.exit; r << 2 }
            t.join
            [r, t.status]
            "#,
    );
    // killing a dead thread is a no-op returning the thread.
    run_test_once(
        r#"
            t = Thread.new { :x }
            t.join
            [t.kill == t, Thread.kill(t) == t]
            "#,
    );
    // Thread.kill takes a Thread only.
    run_test_once(
        r#"
            [1, nil, Object.new].map { |x| (Thread.kill(x) rescue [$!.class, $!.message]) }
            "#,
    );
}

#[test]
fn thread_run_and_pending_interrupt_of_another_thread() {
    run_test_once(
        r#"
            r = []
            t = Thread.new { sleep }
            sleep 0.01 until t.stop?
            r << t.pending_interrupt?
            t.kill
            t.join
            t = Thread.new { Thread.stop; :woke }
            sleep 0.01 until t.stop?
            r << (t.run == t) << t.value
            r
            "#,
    );
}

#[test]
fn thread_raise_semantics() {
    run_test_once(
        r#"
            t = Thread.new { begin; sleep; rescue ArgumentError => e; e.message; end }
            Thread.pass while t.status != "sleep"
            t.raise(ArgumentError, "boom")
            t.value
            "#,
    );
    // raise with a plain string -> RuntimeError; uncaught -> join re-raises.
    run_test(
        r#"
            t = Thread.new { sleep }
            t.report_on_exception = false
            Thread.pass while t.status != "sleep"
            t.raise("bang")
            begin
              t.join
              :no_error
            rescue RuntimeError => e
              e.message
            end
            "#,
    );
    // kill during ConditionVariable#wait re-locks then unlocks via ensure.
    run_test_once(
        r#"
            m = Mutex.new
            cv = ConditionVariable.new
            t = Thread.new { m.synchronize { cv.wait(m) } }
            Thread.pass while t.status != "sleep"
            t.kill
            t.join
            [t.status, m.locked?]
            "#,
    );
    // raise on the current thread raises in place.
    run_test(
        r#"
            begin
              Thread.current.raise(ArgumentError, "self")
            rescue ArgumentError => e
              e.message
            end
            "#,
    );
}

#[test]
fn mutex_lock_unlock_contention() {
    run_test_once(
        r#"
            m = Mutex.new
            counter = 0
            ts = 4.times.map do
              Thread.new { 50.times { m.synchronize { c = counter; sleep 0.0001; counter = c + 1 } } }
            end
            ts.each(&:join)
            counter
            "#,
    );
    run_test_once(
        r#"
            m = Mutex.new
            r = [m.locked?, m.try_lock, m.locked?, m.owned?, m.try_lock]
            m.unlock
            r << m.locked?
            begin; m.unlock; rescue ThreadError; r << :not_locked; end
            m.lock
            begin; m.lock; rescue ThreadError; r << :recursive; end
            m.unlock
            r
            "#,
    );
    run_test_once(
        r#"
            m = Mutex.new
            slept = false
            t = Thread.new { m.synchronize { m.sleep(0.01); slept = m.owned? } }
            t.join
            [slept, m.locked?]
            "#,
    );
}

#[test]
fn queue_producer_consumer() {
    run_test_once(
        r#"
            q = Queue.new
            prod = Thread.new { 5.times { |i| q.push i }; q.close }
            out = []
            while v = q.pop
              out << v
            end
            prod.join
            [out, q.closed?, q.pop]
            "#,
    );
    run_test_once(
        r#"
            q = Queue.new
            r = [q.pop(timeout: 0.02)]
            begin; q.pop(true); rescue ThreadError; r << :empty; end
            q.push 1
            q.close
            begin; q.push 2; rescue ClosedQueueError; r << :closed; end
            r << q.pop << q.pop
            r
            "#,
    );
    run_test_once(
        r#"
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass until q.num_waiting == 1
            q.push :v
            [t.value, q.num_waiting]
            "#,
    );
}

#[test]
fn sized_queue_backpressure() {
    run_test_once(
        r#"
            q = SizedQueue.new(2)
            pushed = 0
            t = Thread.new { 5.times { |i| q.push(i); pushed += 1 } }
            Thread.pass until q.num_waiting == 1
            first = pushed
            3.times { q.pop }
            t.join
            [q.max, first, pushed, q.size]
            "#,
    );
    run_test_once(
        r#"
            begin; SizedQueue.new(0); rescue ArgumentError; :nonpositive; end
            "#,
    );
}

#[test]
fn condition_variable_wait_signal() {
    run_test_once(
        r#"
            m = Mutex.new
            cv = ConditionVariable.new
            log = []
            t = Thread.new do
              m.synchronize { log << :waiting; cv.wait(m); log << :woken; m.owned? }
            end
            Thread.pass until m.synchronize { log.include?(:waiting) }
            m.synchronize { cv.signal }
            [t.value, log]
            "#,
    );
    run_test_once(
        r#"
            m = Mutex.new
            cv = ConditionVariable.new
            woken = 0
            ts = 3.times.map { Thread.new { m.synchronize { cv.wait(m); woken += 1 } } }
            Thread.pass until ts.all? { |t| t.status == "sleep" }
            m.synchronize { cv.broadcast }
            ts.each(&:join)
            woken
            "#,
    );
    run_test_once(
        r#"
            m = Mutex.new
            cv = ConditionVariable.new
            m.synchronize { cv.wait(m, 0.02) }
            :timeout_ok
            "#,
    );
}

/// `Thread::Mutex#sleep` answers nil when its timeout ran out and the
/// seconds slept when the sleeper was woken; `ConditionVariable#wait`
/// answers whatever `sleep` on its argument did. (This is what tells
/// `MonitorMixin::ConditionVariable#wait` true from false, #1927.)
#[test]
fn mutex_sleep_and_condvar_wait_results() {
    run_test_once(
        r#"
            res = []
            m = Thread::Mutex.new
            cv = Thread::ConditionVariable.new
            res << m.synchronize { m.sleep(0.01) }
            res << m.synchronize { m.sleep(0) }
            res << m.synchronize { m.sleep(1.2r / 100) }
            res << m.synchronize { cv.wait(m, 0.01) }
            res << m.synchronize { cv.wait(m, 0) }
            res << (th = Thread.new { m.synchronize { m.sleep } }; Thread.pass until th.status == "sleep"; th.wakeup; th.value)
            res << (th = Thread.new { m.synchronize { m.sleep(5) } }; Thread.pass until th.status == "sleep"; th.wakeup; th.value)
            res << (th = Thread.new { m.synchronize { cv.wait(m) } }; Thread.pass until th.status == "sleep"; m.synchronize { cv.signal }; th.value)
            res << (th = Thread.new { m.synchronize { cv.wait(m, 5) } }; Thread.pass until th.status == "sleep"; m.synchronize { cv.signal }; th.value)
            res << (th = Thread.new { m.synchronize { cv.wait(m, 5) } }; Thread.pass until th.status == "sleep"; th.wakeup; th.value)
            o = Object.new
            def o.sleep(t) = [:slept, t]
            res << [cv.wait(o, 0.01), cv.wait(o)]
            res << [m.locked?, sleep(0.01), sleep(0.001r)]
            res
            "#,
    );
}

/// `Monitor` (the fuller set is tests/monitor.rs): other threads are
/// kept out, a timed `wait` answers false and a signaled
/// one true, each with the monitor held again.
#[test]
fn monitor_excludes_and_waits() {
    run_test_once(
        r#"
            require "monitor"
            m = Monitor.new
            c = m.new_cond
            inside = overlap = total = 0
            work = -> {
              100.times do
                m.synchronize do
                  inside += 1
                  overlap += 1 if inside > 1
                  Thread.pass
                  m.synchronize { total += 1 }
                  inside -= 1
                end
              end
            }
            ts = 3.times.map { Thread.new(&work) }
            work.call
            ts.each(&:join)
            timed = m.synchronize { [c.wait(0.01), m.mon_owned?] }
            log = []
            th = Thread.new { m.synchronize { log << :w; [c.wait, c.wait(5), m.mon_owned?] } }
            Thread.pass until log.first == :w && th.status == "sleep"
            m.synchronize { c.signal }
            Thread.pass until th.status == "sleep"
            m.synchronize { c.broadcast }
            [overlap, total, inside, timed, th.value, m.mon_locked?]
            "#,
    );
}

#[test]
fn thread_fiber_yield_at_thread_root_errors() {
    // Fiber.yield at a thread root has no parent fiber: FiberError,
    // exactly like at the main fiber.
    run_test(
        r#"
            t = Thread.new { Fiber.yield rescue $!.class.to_s }
            t.value
            "#,
    );
}

#[test]
fn thread_nested_fiber_inside_thread() {
    // A fiber created inside a thread keeps its own resume chain
    // across GVL handoffs.
    // NOTE: resume(arg) with a one-param fiber block hits a
    // pre-existing (master) destructure bug, so this test passes the
    // value through the yield instead.
    run_test_once(
        r#"
            t = Thread.new do
              f = Fiber.new { Fiber.yield 1; :done }
              a = f.resume
              sleep 0.01
              b = f.resume
              [a, b]
            end
            t.value
            "#,
    );
}

#[test]
fn thread_new_initialize_protocol() {
    // Thread.new dispatches #initialize (subclass overrides run and
    // must reach super); missing super or block raise ThreadError;
    // re-initializing a live thread raises; Thread#to_s carries the
    // block's file:line; fiber-locals are per-fiber.
    run_test_once(
        r##"
            r = []
            arr = []
            sub = Class.new(Thread) do
              def initialize(a); a << :init; super() { a << :body }; end
            end
            st = sub.new(arr); st.join
            r << arr << (st.class == sub)
            noinit = Class.new(Thread) { def initialize; end }
            r << (begin; noinit.new; rescue ThreadError; :uninitialized; end)
            r << (begin; Thread.new; rescue ThreadError => e; e.message; end)
            q = Thread::Queue.new
            th = Thread.new { q.pop }
            r << (begin; th.instance_eval { initialize {} }; rescue ThreadError; :already; end)
            q.push(nil); th.join
            r << !!(Thread.new {}.tap(&:join).to_s =~ /\A#<Thread:0x[0-9a-f]+ .*:\d+ (run|dead)>\z/)
            Thread.current[:fl] = 1
            f = Fiber.new { Thread.current[:fl] = 2; Thread.current[:fl] }
            r << f.resume
            r << Thread.current[:fl]
            r
            "##,
    );
}

#[test]
fn thread_raise_same_thread_matrix() {
    run_test_once(
        r##"
            def t; yield; rescue Exception => e; [e.class.to_s, e.message[0, 50], (e.cause && e.cause.class.to_s)]; end
            r = []
            r << t { Thread.current.raise }
            r << t { begin; raise "orig"; rescue; Thread.current.raise; end }
            r << t { Thread.current.raise("msg", "extra") }[0]
            o = Object.new
            def o.exception(*a); StandardError.new(a.inspect); end
            r << t { Thread.current.raise(o, "foo") }
            b = Object.new
            def b.exception(*a); "notex"; end
            r << t { Thread.current.raise(b) }[0..1]
            r << t { Thread.current.raise(RuntimeError, "m", cause: TypeError.new("c")) }
            r << t { Thread.current.raise(cause: TypeError.new("c")) }[0..1]
            r << (begin; Thread.current.raise(RuntimeError, "m", ["bt.rb:9"]); rescue => e; e.backtrace; end)
            r
            "##,
    );
}

#[test]
fn thread_cross_thread_raise_stays_in_caller() {
    // A raise inside a Ruby-implemented Thread instance method must
    // surface in the *caller*, not be queued into the receiver thread
    // (a bare `raise` there would dispatch to the async Thread#raise
    // since `self` is the receiver Thread — see builtins/thread.rb).
    run_test_once(
        r##"
            q = Thread::Queue.new
            th = Thread.new { q.pop }
            r = []
            begin; th.thread_variable_get(123); rescue TypeError => e; r << e.message; end
            begin; th.fetch(:cat); rescue KeyError => e; r << e.class.to_s; end
            begin; th.priority = Object.new; rescue TypeError => e; r << e.message; end
            begin; th.name = 123; rescue TypeError => e; r << e.message; end
            begin; th.name = "a\0b"; rescue ArgumentError => e; r << e.message; end
            q.push(nil); th.join
            r << th.status.inspect
            r
            "##,
    );
}

#[test]
fn thread_aliases_and_limits() {
    run_test(
        r#"[Thread.instance_method(:terminate) == Thread.instance_method(:kill),
                Thread.instance_method(:exit) == Thread.instance_method(:kill),
                Thread.method(:fork) == Thread.method(:start),
                Thread::Backtrace.limit]"#,
    );
    // Thread.start / .fork queue the body directly (no #initialize)
    // and forward arguments; to_s carries the spawn site.
    run_test_once(
        r#"
            a = Thread.start(1, 2) { |x, y| x + y }.value
            b = Thread.fork { :forked }.value
            c = !!(Thread.start {}.tap(&:join).to_s =~ /:\d+ (run|dead)>\z/)
            [a, b, c]
            "#,
    );
    // Thread.allocate: allocator undefined (TypeError); Thread.start
    // without a block: ArgumentError (unlike Thread.new's ThreadError).
    run_test_error(r#"Thread.allocate"#);
    run_test_error(r#"Thread.start"#);
    run_test_error(r#"Thread.new"#);
}

#[test]
fn thread_variable_set_nil_removes() {
    // Assigning nil makes thread_variable? false while the key stays
    // listed in #thread_variables (CRuby); false is a real value.
    run_test_once(
        r#"
            t = Thread.new {}.join
            t.thread_variable_set(:a, 1)
            t.thread_variable_set(:a, nil)
            t.thread_variable_set(:b, false)
            [t.thread_variable?(:a), t.thread_variable?(:b), t.thread_variables, t.thread_variable_get(:a)]
            "#,
    );
}

#[test]
fn thread_raise_async_protocol() {
    // Async Thread#raise argument protocol: Hash messages, the
    // caller-context cause, and the two-sided #exception dispatch
    // (once in the caller with the message, once in the target
    // with no arguments).
    run_test_once(
        r#"
            r = []
            de = Class.new(StandardError) { attr_reader :data; def initialize(d); @data = d; end }
            t = Thread.new { Thread.current.report_on_exception = false; sleep }
            Thread.pass until t.stop?
            t.raise(de, {data: 42})
            begin; t.join; rescue Exception => e; r << [e.class.equal?(de), e.data]; end
            t2 = Thread.new { Thread.current.report_on_exception = false; sleep }
            Thread.pass until t2.stop?
            begin
              raise "ctx"
            rescue => ctx
              t2.raise(RuntimeError, "async")
            end
            begin; t2.join; rescue => e; r << [e.message, e.cause && e.cause.message]; end
            cls = Class.new(Exception) do
              attr_accessor :log
              def initialize(*a); @log = []; super; end
              def exception(*a); @log << [Thread.current == Thread.main, a]; super; end
            end
            exc = cls.new
            t3 = Thread.new { Thread.current.report_on_exception = false; begin; sleep; rescue Exception => e; e; end }
            Thread.pass until t3.stop?
            t3.raise exc, "both"
            v = t3.value
            r << [exc.log, v.class.equal?(cls), v.message, v.equal?(exc)]
            r
            "#,
    );
}

#[test]
fn thread_kill_aborting_status() {
    // A killed thread reports "aborting" from inside its ensure
    // clauses while running, and false once dead; a queued kill on
    // a parked thread still reports "sleep" from outside.
    run_test_once(
        r#"
            r = []
            q = []
            t = Thread.new { begin; q << 1; sleep; ensure; q << Thread.current.status; end }
            Thread.pass until t.stop?
            r << t.status
            t.kill
            t.join
            r << q.last << t.status
            r
            "#,
    );
}

#[test]
fn thread_report_on_exception_format() {
    // The report goes through the (replaceable) $stderr in regular
    // backtrace order: header line mirroring Thread#inspect, then
    // `frame: message (Class)`, then `	from frame` lines. Only
    // structural properties are compared — frame labels differ
    // from CRuby's in block-nesting detail.
    run_test_once(
        r##"
            require 'stringio'
            orig = $stderr
            $stderr = StringIO.new
            t = Thread.new { Thread.pass; raise "boom" }
            begin; t.join; rescue; end
            Thread.pass
            s = $stderr.string
            $stderr = orig
            lines = s.lines
            [lines[0].include?(" terminated with exception (report_on_exception is true):"),
             lines[0].start_with?("#<Thread:0x"),
             (lines[1] =~ /:\d+:in '/ ? true : false),
             lines[1].include?("boom (RuntimeError)")]
            "##,
    );
}

#[test]
fn thread_backtrace_parked_in_builtin_ruby() {
    // A thread parked inside a method of builtins/*.rb (`Queue#pop`
    // ends in the native `Thread.__stop`): the `__` helper has no
    // frame, and no frame shows a builtins path — they are at the
    // caller's line, as CRuby shows its C methods. (The steps between
    // are Ruby here and C in CRuby, so only these properties compare.)
    run_test_once(
        r#"
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass while t.status != "sleep"
            bt = t.backtrace
            locs = t.backtrace_locations
            t.kill
            t.join
            [
              bt.none? { |l| l.include?("__stop") || l.include?("<internal") },
              bt.last(2).map { |l| l[/in '.*'/] },
              locs.map(&:lineno).uniq.size,
            ]
            "#,
    );
}

#[test]
fn thread_backtrace_locations_first_frame() {
    // The receiver's own #backtrace_locations call is the first
    // location, rendered at its call site; [1..] matches
    // caller_locations(0..). each_caller_location yields exactly
    // caller_locations, supports break, and validates its
    // arguments.
    run_test_once(
        r#"
            r = []
            def tbl_probe
              locs = Thread.current.backtrace_locations(0..1)
              [locs[0].label, locs[0].lineno, locs[1].label]
            end
            first, line, second = tbl_probe
            r << first << second
            def tbl_cmp
              a = Thread.current.backtrace_locations(1..-1).map(&:to_s)
              b = caller_locations(0..-1).map(&:to_s)
              a == b
            end
            r << tbl_cmp
            def tbl_each
              ar = []
              Thread.each_caller_location { |l| ar << l }
              [ar.map(&:to_s) == caller_locations.map(&:to_s), ar[0].class.to_s]
            end
            r << tbl_each
            broke = []
            i = 0
            res = Thread.each_caller_location { |l| broke << l; i += 1; break :stopped if i == 1 }
            r << (res == :stopped || res.nil?)
            def tbl_no_block
              Thread.each_caller_location
            rescue LocalJumpError => e
              e.message
            end
            r << tbl_no_block
            r
            "#,
    );
}

#[test]
fn thread_to_s_location_and_encoding() {
    run_test_once(
        r#"
            t = Thread.new { "x" }
            t.join
            s = t.to_s
            r = [s.encoding.to_s, (s =~ /^#<Thread:0x\h+ .+:\d+ \w+>$/ ? true : false)]
            t2 = Thread.new { "x" }.join
            t2.name = "平仮名"
            r << t2.to_s.include?("@平仮名") << t2.to_s.encoding.to_s
            r
            "#,
    );
}

#[test]
fn mutex_synchronize_release_is_uninterruptible() {
    // A `Mutex#synchronize` unwound by an asynchronous raise must
    // still release the mutex — including when the *next* raise in
    // the stream lands inside the ensure that does the releasing.
    // It used to abandon the mutex there, and the same thread's
    // next `lock` on it then reported "deadlock; recursive locking"
    // against itself. Shaped after
    // `core/mutex/lock_spec.rb`'s "does not raise deadlock if a
    // fiber's attempt to lock was interrupted".
    // The sender must be able to interrupt synchronize and its ensure,
    // but not the driver (e.g. Integer#times between two fibers). Keep
    // at most one interrupt queued while delivery is masked.
    run_test_once(
        r#"
            lock = Mutex.new
            errs = []
            interrupt = Class.new(RuntimeError)
            Thread.new do
              Thread.handle_interrupt(interrupt => :never) do
                target = Thread.current
                sender = Thread.new do
                  loop do
                    sleep 0.001
                    target.raise interrupt unless target.pending_interrupt?(interrupt)
                  end
                end
                10.times do
                  Fiber.new do
                    Thread.handle_interrupt(interrupt => :immediate) do
                      loop { lock.synchronize {} }
                    end
                  rescue interrupt
                  rescue ThreadError => e
                    errs << e.message
                  end.resume
                  Fiber.new do
                    lock.synchronize {}
                  rescue ThreadError => e
                    errs << e.message
                  end.resume
                end
                sender.kill.join
              end
            rescue interrupt
              # One last interrupt may be delivered when the mask is removed.
            end.join
            errs
            "#,
    );
}

#[test]
fn on_blocking_interrupt_ignores_a_non_blocking_pop() {
    // `Queue#pop(true)` on an empty queue is a `Mutex#synchronize`
    // that raises `ThreadError` without ever parking, so it is not
    // a blocking call and an interrupt masked `:on_blocking` must
    // stay deferred across it — the release inside `synchronize`'s
    // ensure runs uninterruptibly, but that is an implementation
    // detail and not a delivery point of its own.
    // (`core/thread/handle_interrupt_spec.rb`, the `:on_blocking`
    // non-blocking half.)
    run_test_once(
        r#"
            r = []
            q = Queue.new
            ready = Queue.new
            t = Thread.new do
              begin
                Thread.handle_interrupt(RuntimeError => :on_blocking) do
                  begin
                    ready << true
                    begin
                      q.pop(true)
                    rescue ThreadError
                      Thread.pass
                      retry
                    end
                  rescue RuntimeError
                    r << :interrupted
                  end
                end
              rescue RuntimeError
                r << :deferred
              end
            end
            ready.pop
            t.raise RuntimeError, "interrupt"
            q << true
            t.join
            r
            "#,
    );
}

#[test]
fn thread_killed_or_raised_before_it_starts() {
    // A kill / raise queued on a thread whose body has not run yet
    // decides how the thread dies (FIFO); the spawner still holds the
    // GVL when it queues them.
    run_test_once(
        r#"
            r = []
            t = Thread.new { sleep }
            t.kill
            t.join
            r << t.status << t.alive?
            t2 = Thread.new { sleep }
            t2.raise(ArgumentError, "before start")
            begin
              t2.join
            rescue ArgumentError => e
              r << e.message
            end
            r << t2.status
            r
            "#,
    );
}

/// `native_thread_id` is the kernel thread's id: an Integer while
/// the thread is alive, nil once it is dead.
#[test]
fn native_thread_id_is_the_kernel_thread() {
    run_test_once(
        r#"
            t = Thread.new { sleep }
            Thread.pass until t.status == "sleep"
            a = [Thread.current.native_thread_id.is_a?(Integer), t.native_thread_id.is_a?(Integer)]
            t.kill
            t.join
            a << t.native_thread_id
            "#,
    );
    // Each thread has a kernel thread of its own.
    run_test_once(
        r#"
            t = Thread.new { sleep }
            Thread.pass until t.status == "sleep"
            r = t.native_thread_id != Thread.current.native_thread_id
            t.kill
            t.join
            r
            "#,
    );
}

/// `Thread#name=` names the kernel thread too, cut to 15 bytes, and
/// nil names it "" (#2431); a thread named before its body runs
/// takes the name when it does, and an unnamed one is named after
/// the body block's location (`basename:line`).
#[cfg(target_os = "linux")]
#[test]
fn thread_name_names_the_kernel_thread() {
    run_test_once(
        r#"
            def comm(t) = File.read("/proc/self/task/#{t.native_thread_id}/comm").chomp
            r = []
            t = Thread.new { sleep }
            Thread.pass until t.status == "sleep"
            r << comm(t).match?(/\A[^\/]+:\d+\z/)
            t.name = "worker 001"
            r << comm(t)
            t.name = "a-very-long-thread-name-here"
            r << comm(t)
            t.name = nil
            r << comm(t)
            t.name = "あいうえおか"
            r << comm(t).b
            u = Thread.new { Thread.current.name = "self-named"; sleep }
            Thread.pass until u.status == "sleep"
            r << comm(u)
            q = Queue.new
            v = Thread.new { q.pop; sleep }
            v.name = "pre"
            q << 1
            Thread.pass until v.status == "sleep"
            r << comm(v)
            [t, u, v].each { it.kill; it.join }
            v.name = "dead"
            r << v.name
            r
            "#,
    );
}

/// A fork child is a new process, and the forking thread is its
/// only (main) thread: its id is the child's pid (Linux tids).
#[cfg(target_os = "linux")]
#[test]
fn a_fork_child_reports_its_own_kernel_thread() {
    run_test_once(
        r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              w.syswrite((Thread.current.native_thread_id == Process.pid).to_s)
              exit!(0)
            end
            w.close
            s = r.read
            Process.wait(pid)
            s
            "#,
    );
}

#[test]
fn threads_left_running_are_killed_at_exit() {
    // The program ends with one thread parked forever and one that
    // already finished: `terminate_all` kills the first (its ensure
    // clause runs) and reaps the second.
    run_test_once(
        r#"
            done = Thread.new { 1 }
            done.join
            t = Thread.new { begin; sleep; ensure; $ensured = true; end }
            Thread.pass until t.stop?
            [done.value, t.status]
            "#,
    );
}

/// #2027: the threads killed at exit die one after another, each
/// leaving the registry as it does, and nothing else refers to these
/// (`Thread.new` with the result dropped). A collection run by the
/// ensure clause of one that dies later must not free the ones that
/// died before it: `terminate_all` still reads their state to learn
/// that they are all gone.
#[test]
fn threads_killed_at_exit_stay_rooted_until_all_are_dead() {
    run_test_once(
        r#"
            4.times { Thread.new { begin; sleep; ensure; GC.start; end } }
            Thread.list.size
            "#,
    );
}

#[test]
fn deadlock_detected_by_main() {
    // Main parks forever while the only other thread is already parked
    // forever: main's own park entry reports the deadlock.
    run_test_error(
        r#"
            t = Thread.new { Thread.stop }
            Thread.pass until t.stop?
            t.join
            "#,
    );
}

#[test]
fn deadlock_detected_by_a_non_main_thread() {
    // Main parks first, then the other thread parks forever: that
    // thread finds every thread parked and raises the fatal error
    // into main.
    run_test_error(
        r#"
            Thread.new { Thread.pass until Thread.main.stop?; Thread.stop }
            Thread.stop
            "#,
    );
}

#[test]
fn thread_stop_as_the_only_thread_raises() {
    // CRuby: the only live thread cannot `Thread.stop` (nothing could
    // wake it) — a ThreadError, not the deadlock detector's fatal.
    // With another thread alive it parks and can be woken as usual.
    run_test_once(
        r#"
            r = []
            begin; Thread.stop; rescue ThreadError => e; r << e.message; end
            t = Thread.new { Thread.stop; :woken }
            Thread.pass until t.stop?
            t.wakeup
            r << t.value
            r
            "#,
    );
}

#[test]
fn ignore_deadlock_round_trips() {
    run_test_once(
        r#"
            r = [Thread.ignore_deadlock]
            r << (Thread.ignore_deadlock = 1)
            r << Thread.ignore_deadlock
            r << (Thread.ignore_deadlock = false)
            r << Thread.ignore_deadlock
            r
            "#,
    );
}

#[test]
fn ignore_deadlock_waits_for_a_signal_instead_of_aborting() {
    // The flag's purpose: every thread waits forever, and a signal
    // handler is what wakes one of them — here it runs while main is
    // parked (inside the park's EINTR return). Forked, so a regression (the detector
    // aborting, or the handler never running) fails by timeout
    // rather than wedging the harness.
    run_test_once(
        r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              Thread.ignore_deadlock = true
              q = Thread::Queue.new
              Signal.trap(:USR1) { q << :sig }
              Thread.new { sleep }             # another thread, parked forever
              sender = fork { sleep 0.2; Process.kill(:USR1, Process.ppid) }
              v = q.pop                        # main waiting forever too
              Process.wait(sender)
              w.write(v.to_s)
              w.close
              exit
            end
            w.close
            got = nil
            100.times do
              break if (got = r.read_nonblock(64, exception: false)) && got != :wait_readable
              sleep 0.1
            end
            if got.nil? || got == :wait_readable
              Process.kill(:KILL, pid) rescue nil
              got = "starved"
            end
            Process.wait(pid)
            [got, $?.exitstatus]
            "#,
    );
}

#[test]
fn signal_reaches_a_parked_main_while_another_thread_runs() {
    // A trap handler runs on main while main is parked in `sleep`
    // and another thread keeps the CPU: the kernel delivers the
    // signal to the main kernel thread (the others block it), whose
    // `poll` returns EINTR; the holder hands the GVL over at its
    // next poll point, and main runs the handler before going back
    // to sleep — CRuby's timing, not the end of the sleep.
    run_test_once(
        r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
              at = nil
              Signal.trap(:USR1) { at = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0 }
              Thread.new { i = 0; loop { i += 1 } }
              sender = fork { sleep 0.2; Process.kill(:USR1, Process.ppid) }
              sleep 1
              Process.wait(sender)
              w.write(at && at < 0.7 ? "prompt" : "late")
              w.close
              exit
            end
            w.close
            got = nil
            100.times do
              break if (got = r.read_nonblock(64, exception: false)) && got != :wait_readable
              sleep 0.1
            end
            if got.nil? || got == :wait_readable
              Process.kill(:KILL, pid) rescue nil
              got = "starved"
            end
            Process.wait(pid)
            [got, $?.exitstatus]
            "#,
    );
}

#[test]
fn a_thread_blocked_in_a_kernel_wait_is_asleep() {
    // A thread inside a GVL-less kernel wait (`flock`, a FIFO `open`)
    // reports "sleep" / `stop?` like CRuby's blocking region, so a
    // `Thread.pass while t.status != "sleep"` spin ends — and the
    // kill still reaches it through the unblocking signal.
    run_test_once(
        r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_flock_status_#{Process.pid}")
            f1 = File.open(path, "w")
            f2 = File.open(path, "w")
            f1.flock(File::LOCK_EX)
            r = []
            t = Thread.new { f2.flock(File::LOCK_EX); :locked }
            Thread.pass while t.status != "sleep"
            r << t.status << t.stop? << t.alive?
            t.kill
            t.join
            r << t.status
            fifo = File.join(Dir.tmpdir, "mrb_fifo_status_#{Process.pid}")
            File.mkfifo(fifo)
            t2 = Thread.new { File.open(fifo, "r") { |io| io.read } }
            Thread.pass while t2.status != "sleep"
            r << t2.status << t2.stop?
            t2.kill
            t2.join
            f1.flock(File::LOCK_UN)
            f1.close; f2.close; File.delete(path); File.delete(fifo)
            r
            "#,
    );
}

#[test]
fn a_child_spawned_from_a_thread_starts_with_an_empty_signal_mask() {
    // A non-main kernel thread blocks the
    // asynchronous signals; a child it spawns must not inherit that
    // mask (CRuby's children start with an empty one). `sleep` keeps
    // whatever mask it is given, so with the mask inherited the TERM
    // stays pending and it exits normally after its 3 seconds.
    run_test_once(
        r#"
            Thread.new do
              r = []
              pid = Process.spawn("sleep", "3")
              sleep 0.1
              Process.kill(:TERM, pid)
              Process.wait(pid)
              r << $?.signaled? << $?.termsig
              IO.popen(["sleep", "3"]) do |io|
                sleep 0.1
                Process.kill(:TERM, io.pid)
                io.read
              end
              r << $?.signaled? << $?.termsig
              r
            end.value
            "#,
    );
}

#[test]
fn closing_a_popen_io_does_not_hold_the_gvl() {
    // `IO#close` on a popen stream waits for the child. That wait
    // lasts as long as the child runs, so it has to happen outside
    // the GVL: with the GVL held, every other Ruby thread stopped for
    // the child's whole lifetime, and the order below came out
    // reversed — the close finished before the 0.1 s sleep that
    // started a second after it.
    run_test_once(
        r#"
            order = []
            io = IO.popen(["sleep", "1"])
            t = Thread.new { io.close; order << :closed }
            sleep 0.1
            order << :main_ran
            t.join
            order
            "#,
    );
    // Same for the block form, which closes the stream on exit.
    run_test_once(
        r#"
            order = []
            t = Thread.new { IO.popen(["sleep", "1"]) { |io| io.read }; order << :closed }
            sleep 0.1
            order << :main_ran
            t.join
            order
            "#,
    );
}

#[test]
fn interrupt_a_thread_blocked_in_a_kernel_wait() {
    // `Thread#kill` / `#raise` reach a thread blocked in a syscall
    // that polls nothing (`flock`, a FIFO `open`): the unblocking
    // signal reaches the kernel thread (EINTR, then delivery).
    run_test_once(
        r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_flock_kill_#{Process.pid}")
            f1 = File.open(path, "w")
            f2 = File.open(path, "w")
            f1.flock(File::LOCK_EX)
            r = []
            t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
            t = Thread.new { f2.flock(File::LOCK_EX); :locked }
            sleep 0.05
            r << t.alive?
            t.kill
            t.join
            r << t.status << t.value
            r << ((Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0) < 2)
            fifo = File.join(Dir.tmpdir, "mrb_fifo_raise_#{Process.pid}")
            File.mkfifo(fifo)
            t2 = Thread.new do
              begin
                File.open(fifo, "r") { |io| io.read }
              rescue ArgumentError => e
                e.message
              end
            end
            sleep 0.05
            r << t2.alive?
            t2.raise(ArgumentError, "unblocked")
            r << t2.value
            f1.flock(File::LOCK_UN)
            f1.close; f2.close; File.delete(path); File.delete(fifo)
            r
            "#,
    );
}

#[test]
fn a_raise_whose_sender_has_ended_reaches_a_kernel_wait() {
    // #3266: once the sending thread was gone, no other thread was left
    // to switch to, and the poll point did not look at the queue.
    let waits = [
        "Process.wait(pid)",
        "Process.detach(pid).join",
        "Process::Status.wait(pid)",
        "Process.waitall",
        "io.close",
        "system('exec sleep 5')",
        "`exec sleep 5`",
        "File.open(fifo) { }",
        "Thread.handle_interrupt(RuntimeError => :on_blocking) { Process.wait(pid) }",
    ];
    for wait in waits {
        run_test_once(&format!(
            r#"
            require 'tmpdir'
            fifo = File.join(Dir.tmpdir, "mrb_raise_wait_#{{Process.pid}}_#{{rand(1 << 40)}}")
            File.mkfifo(fifo)
            io = IO.popen("exec sleep 5")
            pid = io.pid
            main = Thread.current
            t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
            Thread.new {{ sleep 0.1; main.raise("woken") }}
            r = begin
              {wait}
              :not_raised
            rescue => e
              [e.class, e.message]
            end
            quick = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0 < 4
            Process.kill(:KILL, pid)
            File.delete(fifo)
            [r, quick]
            "#
        ));
    }
}

#[test]
fn a_raise_queued_during_a_kernel_wait_comes_after_it() {
    // The wait is masked and ends by itself; the interrupt is there still.
    run_test_once(
        r#"
            main = Thread.current
            r = []
            begin
              Thread.handle_interrupt(RuntimeError => :never) do
                pid = spawn("exec sleep 0.3")
                Thread.new { sleep 0.05; main.raise("late") }
                Process.wait(pid)
                r << $?.success? << Thread.pending_interrupt?
              end
              r << :not_raised
            rescue => e
              r << e.message
            end
            r
            "#,
    );
}

/// A basic-op redefinition converts the compiled frames of the
/// *other* threads too (`Codegen::check_bop_redefine` over
/// `scheduler::suspended_executors`): `m` is compiled with `+`
/// inlined, `t` is parked inside it (at `q.pop`, a call site, so its
/// compiled frame is a convertible caller), and main replaces
/// `Integer#+` while it waits. Without the walk `m` resumes its
/// compiled body and returns 11.
#[test]
fn bop_redefinition_reaches_a_thread_parked_in_jit_code() {
    run_test_once(
        r#"
            def m(q, x)
              y = q.pop
              x + y
            end
            q = Queue.new
            40.times { q << 1 }
            40.times { m(q, 1) }
            q2 = Queue.new
            t = Thread.new { m(q2, 10) }
            Thread.pass until t.status == "sleep"
            class Integer
              def +(o) = 999
            end
            q2 << 1
            t.value
            "#,
    );
}

/// The same with the roles swapped, and main parked inside a fiber:
/// the walk starts from the context main parked in and follows the
/// fiber's parent links, so the frame of `m` is found even though
/// the published root executor is the fiber's resumer.
#[test]
fn bop_redefinition_reaches_a_main_parked_in_a_fiber() {
    run_test_once(
        r#"
            def m(q, x)
              y = q.pop
              x + y
            end
            q = Queue.new
            40.times { q << 1 }
            40.times { m(q, 1) }
            q2 = Queue.new
            t = Thread.new do
              Thread.pass until Thread.main.status == "sleep"
              class Integer
                def +(o) = 999
              end
              q2 << 1
            end
            f = Fiber.new { m(q2, 10) }
            r = f.resume
            t.join
            r
            "#,
    );
}

/// A thread that let go through `Thread.pass` (a call site inside
/// compiled code) is converted like a parked one.
#[test]
fn bop_redefinition_reaches_a_thread_that_passed_from_jit_code() {
    run_test_once(
        r#"
            def m(x, n)
              s = 0
              n.times { Thread.pass }
              x + s
            end
            40.times { m(1, 1) }
            r = nil
            t = Thread.new { r = m(10, 200) }
            Thread.pass
            class Integer
              def +(o) = 999
            end
            t.join
            r
            "#,
    );
}

/// Several threads drive the same methods across the JIT thresholds
/// at once, handing control back and forth mid-warm-up, so every
/// compile, entry patch and class-version stamp happens while other
/// threads hold frames in the code being replaced; then `foo` is
/// redefined under threads that keep calling it, and each sees the
/// definition current at its call (the class-version guard, read
/// after every GVL handoff).
#[test]
fn threads_compile_the_same_methods_concurrently() {
    run_test_once(
        r#"
            def fib(n) = n < 2 ? n : fib(n - 1) + fib(n - 2)
            def work(k)
              s = 0
              200.times { |i| s += fib(10) + i * k; Thread.pass if i % 7 == 0 }
              s
            end
            ths = 8.times.map { |k| Thread.new { work(k) } }
            r = [ths.map(&:value)]
            def foo = 1
            seen = Array.new(4) { [] }
            ths = 4.times.map do |i|
              Thread.new do
                300.times { seen[i] << foo; Thread.pass if rand(3) == 0 }
              end
            end
            50.times { Thread.pass }
            def foo = 2
            50.times { Thread.pass }
            def foo = 3
            ths.each(&:join)
            # Each thread saw 1, then 2, then 3, in that order and nothing else.
            r << seen.map { |a| a.chunk_while { |x, y| x == y }.map(&:first) }.all? { |a| a == [1, 2, 3] || a == [1, 3] || a == [1, 2] || a == [1] }
            r
            "#,
    );
}

/// The frame the eviction walk cannot rewrite: `t` is inside compiled
/// `m` with nothing above it but its loop, so when the timeslice tick
/// takes it off at the loop's safepoint poll its innermost frame is
/// `m` itself. Main redefines `+` while `t` waits for the GVL; on the
/// way back the poll finds
/// `m`'s body evicted (`executor::POLL_DEOPT`) and `m` resumes in the
/// interpreter, where both the loop's `+= 1` and the final `+` are
/// the new method. Without that exit `m` finishes its compiled body
/// and returns 10.
#[test]
fn bop_redefinition_reaches_a_thread_preempted_at_a_poll() {
    run_test_once(
        r#"
            $stop = true
            def m(x)
              i = 0
              i += 1 until $stop
              x + 0
            end
            40.times { m(1) }
            $stop = false
            t = Thread.new { m(10) }
            sleep 0.05
            class Integer
              def +(o) = 999
            end
            $stop = true
            t.value
            "#,
    );
}

/// The fiber scheduler's `block` / `unblock` on the synchronization
/// primitives, in the shape of ruby/spec's examples: `Queue#pop` on
/// an empty queue and `SizedQueue#push` on a full one park the
/// non-blocking fiber with `block(queue, nil)` (counted by
/// `num_waiting`), the push / pop that makes room answers it with
/// `unblock(queue, fiber)`, and a `close` while parked ends the push
/// with ClosedQueueError. The scheduler's `unblock` yields, as the
/// spec fixture's does, so the fibers are driven to the end by hand.
#[test]
fn queues_block_through_the_fiber_scheduler() {
    run_test_once(
        r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(blocker, timeout = nil)
                @events << [:block, Fiber.current, blocker, timeout]
                Fiber.yield
              end
              def unblock(blocker, fiber)
                @events << [:unblock, Fiber.current, blocker, fiber]
                Fiber.yield
              end
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
              def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            q = Queue.new
            result = nil
            popper = Fiber.schedule { result = q.pop }
            res << (sched.events.last == [:block, popper, q, nil]) << q.num_waiting
            pusher = Fiber.schedule { q << 42 }
            res << (sched.events.last == [:unblock, pusher, q, popper])
            [pusher, popper].each { |f| f.resume while f.alive? }
            res << result << q.num_waiting
            sq = SizedQueue.new(1)
            sq << 1
            pusher = Fiber.schedule { sq << 2 }
            res << (sched.events.last == [:block, pusher, sq, nil]) << sq.num_waiting
            popper = Fiber.schedule { res << sq.pop }
            res << (sched.events.last == [:unblock, popper, sq, pusher])
            [popper, pusher].each { |f| f.resume while f.alive? }
            res << sq.pop
            sq = SizedQueue.new(1)
            sq << 1
            error = nil
            pusher = Fiber.schedule { begin; sq << 2; rescue ClosedQueueError => e; error = e.class; end }
            closer = Fiber.schedule { sq.close }
            [closer, pusher].each { |f| f.resume while f.alive? }
            res << error
            Fiber.set_scheduler(nil)
            res
            "#,
    );
}

/// `ConditionVariable#wait` in a non-blocking fiber: the mutex is
/// released and the fiber parked through `Mutex#sleep`, which is the
/// scheduler's `kernel_sleep(timeout)`; `#signal` answers it with
/// `unblock(mutex, fiber)`, and the woken fiber holds the mutex again
/// before `wait` returns.
#[test]
fn condition_variable_waits_through_the_fiber_scheduler() {
    run_test_once(
        r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << [:block, a]; Fiber.yield)
              def unblock(*a) = @events << [:unblock, a]
              def kernel_sleep(*a) = (@events << [:kernel_sleep, a]; Fiber.yield)
              def io_wait(*) = Fiber.yield
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            m = Mutex.new
            cv = ConditionVariable.new
            waiter = Fiber.new(blocking: false) { m.synchronize { cv.wait(m, 5); [m.owned?, :woken] } }
            res << waiter.resume << (sched.events.last == [:kernel_sleep, [5]]) << m.locked?
            signaler = Fiber.new(blocking: false) { m.synchronize { cv.signal } }
            signaler.resume
            res << (sched.events.last == [:unblock, [m, waiter]]) << m.locked?
            res << waiter.resume << m.locked?
            Fiber.set_scheduler(nil)
            res
            "#,
    );
}

/// `Mutex#lock` held by another thread parks the non-blocking fiber
/// with `block(mutex, nil)`. A thread releases the mutexes it still
/// holds when it ends (CRuby's rb_threadptr_unlock_all_locking_mutexes),
/// and that release answers the fiber with `unblock(mutex, fiber)` from
/// the dying thread — also when the scheduler's `unblock` locks a mutex
/// of its own there, and every lock of the thread is released. A
/// thread parked on the mutex is woken by the same release.
#[test]
fn a_dying_thread_releases_its_mutexes_and_unblocks_the_waiting_fiber() {
    run_test_once(
        r#"
            class Sched
              attr_reader :unblocked
              def initialize = @unblocked = Thread::Queue.new
              def block(blocker, timeout = nil) = Fiber.yield
              def unblock(blocker, fiber) = @unblocked << [blocker, fiber]
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            res = []
            m = Mutex.new
            locked = Queue.new
            finish = Queue.new
            holder = Thread.new { m.lock; locked << true; finish.pop }
            locked.pop
            sched = Sched.new
            Fiber.set_scheduler(sched)
            waiter = Fiber.new(blocking: false) { m.lock; :locked }
            res << waiter.resume << m.locked?
            finish << true
            holder.join
            res << m.locked? << (sched.unblocked.pop == [m, waiter]) << waiter.resume << m.locked?
            Fiber.set_scheduler(nil)
            # unblock locks a mutex of its own, in the dying thread
            sched = Sched.new
            scheduler_lock = Mutex.new
            sched.define_singleton_method(:unblock) { |blocker, fiber| scheduler_lock.synchronize { super(blocker, fiber) } }
            m1 = Mutex.new
            m2 = Mutex.new
            holder = Thread.new { m1.lock; m2.lock; locked << true; finish.pop }
            locked.pop
            Fiber.set_scheduler(sched)
            waiter = Fiber.new(blocking: false) { m1.lock; :locked }
            waiter.resume
            finish << true
            holder.join
            res << m2.locked? << scheduler_lock.locked? << (sched.unblocked.pop == [m1, waiter]) << waiter.resume
            Fiber.set_scheduler(nil)
            # a thread waiter
            m = Mutex.new
            holder = Thread.new { m.lock; locked << true; finish.pop }
            locked.pop
            t = Thread.new { m.lock; m.owned? }
            Thread.pass until t.stop?
            finish << true
            res << t.value
            res
            "#,
    );
}

/// `Thread#join` in a non-blocking fiber parks it with `block(thread,
/// time left)` — nil without a limit, the seconds left otherwise —
/// and the ending thread answers with `unblock(joining thread, fiber)`:
/// the *joining* thread as the blocker, as CRuby passes it. The
/// spec's `unblock` runs in the ending thread and must not yield.
#[test]
fn thread_join_blocks_through_the_fiber_scheduler() {
    run_test_once(
        r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << [:block, Fiber.current, a]; Fiber.yield)
              def unblock(*a) = @events << [:unblock, Thread.current, a]
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            res = []
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass until t.stop?
            sched = Sched.new
            Fiber.set_scheduler(sched)
            joiner = Fiber.new(blocking: false) { t.join }
            res << joiner.resume << (sched.events == [[:block, joiner, [t, nil]]])
            q << :done
            Thread.pass until sched.events.size == 2
            res << (sched.events.last == [:unblock, t, [Thread.current, joiner]])
            res << joiner.resume.equal?(t) << t.alive?
            t = Thread.new { q.pop }
            Thread.pass until t.stop?
            joiner = Fiber.new(blocking: false) { t.join(10) }
            joiner.resume
            ev = sched.events.last
            res << ev[0] << ev[2][0].equal?(t) << (ev[2][1].is_a?(Numeric) && ev[2][1] <= 10)
            q << :done
            t.join
            Fiber.set_scheduler(nil)
            res
            "#,
    );
}

/// The edges of `Thread#join` through the scheduler: the current
/// thread is refused, a dead target joins without asking the
/// scheduler, a spent limit (0) answers nil without asking either, and
/// a `block` that returns with the target still alive is a spurious
/// wake, with or without a limit: the fiber parks again.
#[test]
fn thread_join_through_the_fiber_scheduler_edges() {
    run_test_once(
        r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << [:block, a[0]]; Fiber.yield)
              def unblock(*a) = @events << [:unblock, a[1]]
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            res << Fiber.new(blocking: false) { begin; Thread.current.join; rescue ThreadError => e; e.message; end }.resume
            d = Thread.new {}
            d.join
            res << Fiber.new(blocking: false) { d.join.equal?(d) }.resume << sched.events.size
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass until t.stop?
            res << Fiber.new(blocking: false) { t.join(0) }.resume << sched.events.size
            f = Fiber.new(blocking: false) { t.join }
            f.resume
            res << f.resume << f.alive? << sched.events.map(&:first)
            g = Fiber.new(blocking: false) { t.join(10) }
            g.resume
            res << g.resume << g.alive? << sched.events.map(&:first)
            q << :done
            t.join
            res << f.resume.equal?(t)
            Fiber.set_scheduler(nil)
            res
            "#,
    );
}

/// Scheduler joiners of a thread that is killed: a GC while they are
/// registered keeps them alive (`ThreadInner::mark`), the kill unwinds
/// the thread and its exit hook answers every one of them (two fibers
/// here), and with the scheduler gone by the time the thread ends
/// there is nobody to tell, so the fiber stays parked. (`Thread.new`
/// lets the new thread run up to its first park, in both models, so
/// the kill never finds it unstarted: the safepoint-deferred answer
/// for a thread finalized without its hook has no deterministic test.)
#[test]
fn scheduler_joiners_of_a_killed_thread() {
    run_test_once(
        r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << :block; Fiber.yield)
              def unblock(*a) = (GC.start; @events << :unblock)
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            t = Thread.new { sleep }
            f1 = Fiber.new(blocking: false) { t.join }
            f2 = Fiber.new(blocking: false) { t.join }
            f1.resume
            f2.resume
            GC.start
            t.kill
            Thread.pass until sched.events.size == 4
            res << sched.events << f1.resume.equal?(t) << f2.resume.equal?(t) << t.alive?
            t2 = Thread.new { sleep }
            g = Fiber.new(blocking: false) { t2.join }
            g.resume
            Fiber.set_scheduler(nil)
            t2.kill
            Thread.pass while t2.alive?
            res << g.alive? << sched.events.size
            res
            "#,
    );
}

#[test]
fn thread_aset_nil_removes_key() {
    run_test_once(
        r#"
            t = Thread.current
            t[:monoruby_tl_nil] = 1
            a = t.key?(:monoruby_tl_nil)
            t[:monoruby_tl_nil] = nil
            [a, t.key?(:monoruby_tl_nil), t.keys.include?(:monoruby_tl_nil)]
            "#,
    );
}

#[test]
fn fatal_is_an_exception_class_no_constant_names() {
    // CRuby's `rb_eFatal`: named `fatal`, a direct subclass of
    // `Exception`, and reachable only through an instance.
    run_test_once(
        r#"
            c = ObjectSpace.each_object(Class).find { _1.name == "fatal" }
            r = [c.inspect, c.superclass, c.ancestors.include?(StandardError)]
            r << Object.constants.include?(:fatal)
            r << (Object.const_get(:fatal) rescue $!.message)
            r << [c.new("x").message, c.allocate.message, c.exception("y").inspect]
            r << begin; raise c, "boom"; rescue Exception => e; [e.class.name, e.message]; end
            r << begin; begin; raise c; rescue => e; :std; end; rescue Exception => e; e.class.name; end
            r
            "#,
    );
}

#[test]
fn deadlock_raises_fatal_in_main() {
    // Main joins a thread that stops forever: the deadlock is an
    // exception of class `fatal`, which `rescue Exception` catches
    // and a bare `rescue` does not. The stopped thread is still
    // there to be woken afterwards. (One deadlock per test: CRuby
    // 4.0.9 does not always detect a second one in the same process.)
    run_test_once(
        r#"
            t = Thread.new { Thread.stop; :woken }
            r = begin
              begin
                t.join
              rescue => e
                :std
              end
            rescue Exception => e
              [e.class.inspect, e.class.superclass, e.message.lines.first.chomp]
            end
            t.wakeup
            [r, t.value]
            "#,
    );
}

#[test]
fn deadlock_detected_on_another_thread_raises_fatal_in_main() {
    // Main is already joining when the other thread stops forever:
    // that thread detects the deadlock and raises it in main.
    run_test_once(
        r#"
            t = Thread.new { sleep 0.05; Thread.stop; :woken }
            r = begin
              t.join
            rescue Exception => e
              [e.class.inspect, e.message.lines.first.chomp]
            end
            t.wakeup
            [r, t.value]
            "#,
    );
}

#[test]
fn deadlock_message_dumps_every_thread() {
    // #2314: CRuby's `debug_deadlock_check` follows the message with
    // a dump of every live thread, main first: its inspect, its
    // control block, the threads joining it and its backtrace.
    // Addresses and paths differ; the shape must not.
    run_test_once(
        r#"
            t = Thread.new { Thread.stop; :woken }
            Thread.pass until t.stop?
            m = begin
              t.join
            rescue Exception => e
              e.message
            end
            t.wakeup
            t.value
            m.gsub(/0x\h+/, "ADDR").gsub(/\S+:\d+:in /, "in ").gsub(/ \S+:\d+ (sleep\w*)>/, ' \1>')
            "#,
    );
}

#[test]
fn deadlock_dump_names_mutex_waiters_and_joiners() {
    run_test_once(
        r#"
            m = Thread::Mutex.new
            m.lock
            t = Thread.new { m.lock; m.unlock; :t }
            t2 = Thread.new { t.join; :t2 }
            Thread.pass until t.stop? && t2.stop?
            msg = begin
              t2.join
            rescue Exception => e
              e.message
            end
            m.unlock
            [t.value, t2.value]
            # CRuby adds ` mutex:N cond:N` to a thread waiting on a Mutex.
            msg.gsub(/ mutex:\d+ cond:\d+/, "").gsub(/0x\h+/, "ADDR").gsub(/\S+:\d+:in /, "in ").gsub(/ \S+:\d+ (sleep\w*)>/, ' \1>').lines
            "#,
    );
}

#[test]
fn inspect_shows_sleep_forever_and_the_subclass() {
    // #2477: the detailed status of `Thread#inspect`, and the class's
    // own name for a subclass; `#status` stays "sleep".
    run_test_once(
        r#"
            class InspectT2477 < Thread; end
            q = Thread::Queue.new
            ts = [
              Thread.new { Thread.stop },
              Thread.new { sleep },
              Thread.new { sleep 100 },
              Thread.new { q.pop },
              InspectT2477.new { Thread.stop },
            ]
            Thread.pass until ts.all?(&:stop?)
            r = ts.map { |t| [t.inspect[/\A#<\w+/], t.inspect[/ (\w+)>\z/, 1], t.status] }
            ts.each(&:kill).each(&:join)
            r << ts[0].inspect[/ (\w+)>\z/, 1]
            r << Thread.current.inspect[/ (\w+)>\z/, 1]
            r
            "#,
    );
}

#[test]
fn deadlock_on_queue_pop_raises_fatal() {
    run_test_once(
        r#"
            begin
              Thread::Queue.new.pop
            rescue Exception => e
              [e.class.inspect, e.message.lines.first.chomp]
            end
            "#,
    );
}

#[test]
fn deadlock_on_mutex_lock_raises_fatal() {
    run_test_once(
        r#"
            m = Thread::Mutex.new
            th = Thread.new { m.lock; Thread.stop; m.unlock; :done }
            Thread.pass until th.stop?
            r = begin
              m.lock
            rescue Exception => e
              [e.class.inspect, e.message.lines.first.chomp]
            end
            th.wakeup
            [r, th.value]
            "#,
    );
}

/// `Thread.new` when the kernel refuses a thread: ThreadError, whichever
/// of the two it is that does not fit, the preemption timer (#2968: the
/// process aborted) or the thread; and the next call works, timer
/// included (the busy loop ends only with preemption).
#[test]
fn thread_new_at_the_thread_limit() {
    // Outside Linux the process's first interpreter starts a thread of
    // its own (`scheduler::kicker`), which is not the one to refuse.
    run_test_no_result_check("nil");
    for nth in [0, 1] {
        // On an OS thread, so an interpreter, of its own (#3019): the
        // timer of the round before may still be there, asked to stop,
        // and `Thread.new` keeps such a timer instead of starting one.
        let round = std::thread::spawn(move || {
            crate::native_thread::refused::nth(nth);
            let v = run_test_no_result_check(
                r##"
                ran = false
                res = begin
                  Thread.new { ran = true }
                  "no error"
                rescue ThreadError => e
                  e.message
                end
                list = Thread.list.size
                done = false
                t = Thread.new { done = true; 42 }
                until done; end
                [res, ran, list, t.value] ==
                  ["can't create Thread: Resource temporarily unavailable", false, 1, 42]
                "##,
            );
            assert!(!crate::native_thread::refused::pending());
            assert_eq!(v, crate::Value::bool(true), "refused thread: {nth}");
        });
        round.join().unwrap();
    }
}
