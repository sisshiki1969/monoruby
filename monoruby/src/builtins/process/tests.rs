// #2211: in a non-blocking fiber with a fiber scheduler installed,
// every wait for a child goes to the scheduler's `#process_wait`
// (CRuby's `rb_fiber_scheduler_process_wait`, out of
// `rb_process_status_wait`), and the `Process::Status` it answers
// with is both the answer and the new `$?`. monoruby waited for the
// child itself and never asked.
#[test]
fn process_wait_goes_through_the_fiber_scheduler() {
    run_test_once(
        r##"
            class Sched
              def initialize = @log = []
              attr_reader :log
              def block(*) = nil
              def unblock(*) = nil
              def kernel_sleep(*) = nil
              def io_wait(io, events, _timeout)
                Fiber.blocking { events & 1 != 0 ? IO.select([io]) : IO.select(nil, [io]) }
                events
              end
              def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
              def process_wait(pid, flags)
                @log << [pid > 0 ? :pid : pid, flags]
                Fiber.blocking { Process::Status.wait(pid, flags) }
              end
            end
            st = ->(s) { s.is_a?(Process::Status) ? [:st, s.exitstatus, s.pid > 0] : s }
            sched = Sched.new
            res = []
            Fiber.set_scheduler(sched)
            Fiber.new(blocking: false) do
              res << [system("exit 3"), st.($?)]
              res << [system("exit 4", in: :in), st.($?)]
              res << [Process.wait(spawn("exit 5")) > 0, st.($?)]
              pid, status = Process.wait2(spawn("exit 6"))
              res << [pid > 0, st.(status), st.($?)]
              res << [Process.waitpid2(spawn("exit 7")).then { |p, s| [p > 0, st.(s)] }, st.($?)]
              res << [st.(Process::Status.wait(spawn("exit 8"))), st.($?)]
              res << [`exit 9`, st.($?)]
              res << [IO.popen("exit 10") { |io| io.read }, st.($?)]
              io = IO.popen("exit 11"); io.read; io.close
              res << [st.($?)]
            end.resume
            Fiber.set_scheduler(nil)
            Fiber.set_scheduler(Sched.new)
            Fiber.new(blocking: true) { res << [system("exit 12"), st.($?)] }.resume
            Fiber.set_scheduler(nil)
            res << [system("exit 13"), st.($?)]
            res << sched.log
            res
            "##,
    );
}

/// `Process.waitall` asks the hook as well. It reaps *any* child, and
/// the tests of this binary share a process, so it runs in a child of
/// it, where the only children are its own.
#[test]
fn waitall_goes_through_the_fiber_scheduler() {
    run_test_once(
        r##"
            read, write = IO.pipe
            if (pid = fork)
              write.close
              got = read.read
              read.close
              Process.wait(pid)
              [got, $?.exitstatus]
            else
              read.close
              class Sched
                def initialize = @log = []
                attr_reader :log
                def block(*) = nil
                def unblock(*) = nil
                def kernel_sleep(*) = nil
                def io_wait(*) = nil
                def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
                def process_wait(pid, flags)
                  @log << [pid > 0 ? :pid : pid, flags]
                  Fiber.blocking { Process::Status.wait(pid, flags) }
                end
              end
              sched = Sched.new
              out = []
              Fiber.set_scheduler(sched)
              Fiber.new(blocking: false) do
                spawn("exit 7")
                out << Process.waitall.map { |p, s| [p > 0, s.exitstatus] }
                out << $?.exitstatus
                out << Process.waitall
                out << $?
                out << sched.log
              end.resume
              Fiber.set_scheduler(nil)
              write.write(out.inspect)
              write.close
              exit!(0)
            end
            "##,
    );
}

/// The corners of that reading, in a child of this process again
/// (they wait for any child): a hook's Status for "there is no
/// child" is `Errno::ECHILD`; a hook answering nil in
/// `Process.waitall` is noted as a pid of 0 and the walk goes on;
/// what the hook raises from `IO.popen { }`'s close replaces what
/// the block raised (CRuby closes from an `rb_ensure`). And
/// `system(..., exception: true)` names the signal that killed the
/// child on its own path too.
#[test]
fn process_wait_hook_corner_answers() {
    run_test_once(
        r##"
            read, write = IO.pipe
            if (pid = fork)
              write.close
              got = read.read
              read.close
              Process.wait(pid)
              [got, $?.exitstatus]
            else
              read.close
              class Sched
                def initialize(answers) = @answers = answers
                def block(*) = nil
                def unblock(*) = nil
                def kernel_sleep(*) = nil
                def io_wait(io, events, _timeout)
                  Fiber.blocking { events & 1 != 0 ? IO.select([io]) : IO.select(nil, [io]) }
                  events
                end
                def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
                def process_wait(pid, flags)
                  case @answers.shift
                  when :nil then nil
                  when :raise
                    Fiber.blocking { Process::Status.wait(pid, flags) }
                    raise ArgumentError, "from the hook"
                  else Fiber.blocking { Process::Status.wait(pid, flags) }
                  end
                end
              end
              t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
              out = []
              # No child at all: the hook's Status carries ECHILD (its pid is -1).
              Fiber.set_scheduler(Sched.new([]))
              Fiber.new(blocking: false) do
                out << t.() { Process.wait }
                out << t.() { Process.wait2(-1) }
                out << $?
              end.resume
              Fiber.set_scheduler(nil)
              # A hook answering nil once: waitall notes a pid of 0 and goes on.
              Fiber.set_scheduler(Sched.new([:nil]))
              Fiber.new(blocking: false) do
                spawn("exit 7")
                out << Process.waitall.map { |p, s| [p > 0, s && s.exitstatus] }
              end.resume
              Fiber.set_scheduler(nil)
              # The block raises, and then so does the hook.
              Fiber.set_scheduler(Sched.new([:raise]))
              Fiber.new(blocking: false) do
                out << t.() { IO.popen("exit 9") { |io| io.read; raise "from the block" } }
              end.resume
              Fiber.set_scheduler(nil)
              # A child killed by a signal, on `system`'s own path.
              out << t.() { system("kill -9 $$", exception: true) }
              out << t.() { system("kill -TERM $$", exception: true) }
              write.write(out.inspect)
              write.close
              exit!(0)
            end
            "##,
    );
}

/// What the hook answers is read as CRuby reads it. `Kernel#system`
/// wants a `Process::Status` and raises TypeError for anything else,
/// `nil` included (`rb_check_typeddata`). The backtick, the wait
/// behind `IO#close` and `Process.wait` read it as `rb_waitpid`
/// does: `nil` is "no child was reaped", which leaves `$?`
/// forgotten, and only another kind of object is a TypeError.
/// `Process::Status.wait` hands the answer back unread. A scheduler
/// without the hook changes nothing: it is optional
/// (`rb_check_funcall`).
#[test]
fn process_wait_hook_answer_is_read_as_cruby_reads_it() {
    run_test_once(
        r##"
            class Sched
              def initialize(answer) = @answer = answer
              def block(*) = nil
              def unblock(*) = nil
              def kernel_sleep(*) = nil
              def io_wait(io, events, _t)
                Fiber.blocking { events & 1 != 0 ? IO.select([io]) : IO.select(nil, [io]) }
                events
              end
              def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
              def process_wait(pid, flags)
                Fiber.blocking { Process::Status.wait(pid, flags) }
                raise ArgumentError, "from the hook" if @answer == :raise
                @answer
              end
            end
            t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
            st = ->(s) { s.is_a?(Process::Status) ? [:st, s.exitstatus] : s }
            res = []
            [nil, 42, :raise].each do |answer|
              spawned = []
              sp = ->(cmd) { spawned << (pid = spawn(cmd)); pid }
              Fiber.set_scheduler(Sched.new(answer))
              Fiber.new(blocking: false) do
                res << [answer, t.() { system("exit 3") }, st.($?)]
                res << t.() { Process.wait(sp.("exit 4")) }
                res << st.($?)
                res << t.() { Process.wait2(sp.("exit 5")) }
                res << t.() { st.(Process::Status.wait(sp.("exit 6"))) }
                res << t.() { `exit 7` }
                res << st.($?)
                res << t.() { io = IO.popen("exit 8"); io.read; io.close }
                res << st.($?)
                res << t.() { IO.popen("exit 9") { |io| io.read } }
              end.resume
              Fiber.set_scheduler(nil)
              # Whatever the hook left unreaped is this process's to reap.
              spawned.each { |pid| Process.wait(pid) rescue nil }
            end
            class NoHook < Sched
              undef_method :process_wait
            end
            Fiber.set_scheduler(NoHook.new(nil))
            Fiber.new(blocking: false) do
              res << [system("exit 3"), st.($?), `exit 4`, st.($?)]
              res << [Process.wait(spawn("exit 5")) > 0, st.($?)]
            end.resume
            Fiber.set_scheduler(nil)
            res
            "##,
    );
}

/// Waiting for a child lasts as long as the child runs, so it happens
/// with the GVL released and the other threads of this process keep
/// running. `Kernel#system`'s own path and the backtick held it.
#[test]
fn a_child_is_waited_for_without_the_gvl() {
    run_test_once(
        r#"
            res = []
            ticks = 0
            th = Thread.new { loop { ticks += 1; sleep 0.02 } }
            Thread.pass until ticks > 0
            [->{ system("sleep 0.4") }, ->{ system("sleep", "0.4") }, ->{ `sleep 0.4` },
             ->{ system("sleep 0.4", in: :in) },
             ->{ Process.wait(spawn("sleep 0.4")) }].each do |run|
              before = ticks
              run.call
              res << (ticks - before >= 3)
            end
            th.kill
            res
            "#,
    );
}
use crate::tests::*;

#[test]
fn process_executable_is_the_running_binary() {
    // monoruby-only: RbConfig's bindir / Gem.ruby are built from it.
    run_test_no_result_check(
        r#"
            exe = Process.__executable
            raise exe.inspect unless exe.is_a?(String) && File.executable?(exe)
            "#,
    );
}

#[test]
fn signal_trap_negative_name() {
    // A leading '-' is rejected with a dedicated message, before the
    // signal-table lookup.
    run_test_once(
        r##"[(begin; Signal.trap("-HUP") {}; rescue => e; [e.class, e.message]; end), (begin; Signal.trap(:"-INT") {}; rescue => e; e.message; end)]"##,
    );
}

#[test]
fn process() {
    run_test_no_result_check("Process.clock_gettime Process::CLOCK_MONOTONIC, :nanosecond");
    run_test_no_result_check("Process.clock_gettime Process::CLOCK_MONOTONIC");
    run_test_no_result_check("Process.times");
}

#[test]
fn clock_gettime_invalid() {
    run_test_error("Process.clock_gettime(-1)");
}

// The fork/spawn/Open3/kill tests below use `run_test_once` rather than
// `run_test` because `run_test`'s `for __i in 0..24` JIT-warmup wrapper
// would spawn 25× as many child processes per test. The body exercises
// Rust-side `libc::fork` / `posix_spawn` / Open3 plumbing, not the JIT,
// so the iteration adds no coverage but pushes the suite's wall time
// past minutes when default 8-thread parallelism oversubscribes the
// process table (`io_popen_*` in io.rs is converted for the same reason).
// CRuby comparison still runs once.

#[test]
fn process_fork() {
    run_test_once(
        r#"
            pid = Process.fork { exit 0 }
            pid.is_a?(Integer)
            "#,
    );
}

/// A forked child inherits only the JIT code written so far (the rest
/// of the code pages is left out of the fork, `fork::JitInheritance`)
/// and maps a fresh tail at the same place: each child here compiles
/// a hundred new methods and runs them, the parent compiles more
/// between the forks, and a spawned child (which inherits no code
/// pages at all) still runs.
#[test]
fn fork_child_compiles_past_the_code_it_inherited() {
    run_test_once(
        r#"
            res = 4.times.map do |r|
              rd, wr = IO.pipe
              pid = fork do
                rd.close
                100.times do |m|
                  Object.define_method(:"fork_child_#{r}_#{m}") { |x| s = 0; i = 0; while i < x; s += i * m; i += 1; end; s }
                end
                tot = 0
                100.times { |m| 30.times { tot += send(:"fork_child_#{r}_#{m}", 200) } }
                wr.write tot.to_s
                wr.close
                exit!(0)
              end
              wr.close
              v = rd.read
              rd.close
              Process.wait(pid)
              ok = $?.success?
              Object.define_method(:"fork_parent_#{r}") { |x| s = 0; i = 0; while i < x; s += i; i += 1; end; s }
              30.times { send(:"fork_parent_#{r}", 300) }
              [v.to_i, ok]
            end
            pid = spawn("true")
            Process.wait(pid)
            [res, $?.success?]
            "#,
    );
}

#[test]
fn process_euid() {
    run_test_once("Process.euid");
}

#[test]
fn process_spawn_detach() {
    // spawn returns a pid; detach(pid).value yields the Process::Status.
    run_test_once("Process.detach(spawn(\"true\")).value.success?");
    run_test_once("Process.detach(spawn(\"false\")).value.exitstatus");
    run_test_once("st = Process.detach(spawn(\"sh\", \"-c\", \"exit 3\")).value; st.exitstatus");
    // The detach waiter is a Thread whose #pid / :pid report the child.
    run_test_once(
        r#"
            pid = spawn("true")
            t = Process.detach(pid)
            [t.is_a?(Thread), t.pid == pid, t[:pid] == pid]
            "#,
    );
    // Unlike a general single-threaded Thread#join (which does not run the
    // body), the detach waiter reaps the specific child on #join too, so a
    // subsequent Process.waitpid raises Errno::ECHILD (mapped from the OS
    // errno, matching CRuby — not a bare RuntimeError).
    run_test_once(
        r#"
            pid = spawn("true")
            Process.detach(pid).join
            begin
              Process.waitpid(pid)
              :not_reaped
            rescue Errno::ECHILD
              :echild
            end
            "#,
    );
}

#[test]
fn spawn_argument_errors() {
    // A redirect value that is neither an IO nor an fd Integer.
    run_test_error(r#"spawn("true", out: :nope)"#);
    // No command given at all.
    run_test_error("spawn()");
}

#[test]
fn open3_capture_via_spawn() {
    // Open3 wires :in/:out/:err pipes through spawn; capture3/capture2
    // drain them — the path bundler uses to run git for git-source gems.
    run_test_once(
        r#"require "open3"; out, _, st = Open3.capture3("printf", "hello"); [out, st.success?]"#,
    );
    run_test_once(
        r#"require "open3"; out, err, st = Open3.capture3("sh", "-c", "echo O; echo E 1>&2; exit 2"); [out, err, st.exitstatus]"#,
    );
    run_test_once(r#"require "open3"; Open3.capture2("echo", "hi").first"#);
    run_test_once(r#"require "open3"; Open3.capture3("cat", stdin_data: "piped").first"#);
    // capture2e merges stdout+stderr onto one pipe.
    run_test_once(
        r#"require "open3"; oe, st = Open3.capture2e("sh", "-c", "echo a; echo b 1>&2"); [oe.split("\n").sort, st.success?]"#,
    );
}

#[test]
fn open3_no_deadlock_on_large_output() {
    // The reason Open3 is reimplemented thread-free (IO.select) in
    // monoruby: a child writing more than a pipe buffer (~64KB) on BOTH
    // stdout and stderr would deadlock the cooperative-Thread approach.
    run_test_once(
        r#"require "open3"
            out, err, st = Open3.capture3("sh", "-c", "yes A | head -c 200000; yes B | head -c 200000 1>&2")
            [out.bytesize, err.bytesize, st.success?]"#,
    );
    // Large stdin streamed while large stdout is read back concurrently.
    run_test_once(
        r#"require "open3"
            data = "x" * 300000
            out, _, st = Open3.capture3("cat", stdin_data: data)
            [out.bytesize, out == data, st.success?]"#,
    );
}

#[test]
fn signal_list() {
    run_test(
        r#"
            h = Signal.list
            [h.is_a?(Hash), h["INT"], h["KILL"], h["EXIT"]]
            "#,
    );
}

#[test]
fn signal_trap_return_values() {
    // First trap returns the previous handler "DEFAULT"; re-trapping
    // returns the previously installed Proc; setting then reading a
    // string command round-trips ("IGNORE"). USR2 is reset to
    // DEFAULT first so each warm-up iteration starts identically.
    run_test(
        r#"
            Signal.trap("USR2", "DEFAULT")
            a = Signal.trap("USR2") { }
            b = Signal.trap("USR2", "IGNORE")
            c = Signal.trap("USR2", "DEFAULT")
            [a, b.is_a?(Proc), c]
            "#,
    );
}

#[test]
fn signal_trap_return_values_commands() {
    // nil command reports the previous handler as nil; an explicit
    // callable is returned by identity; "SYSTEM_DEFAULT" round-trips
    // distinctly from "DEFAULT".
    run_test(
        r#"
            Signal.trap("USR2", "DEFAULT")
            h = ->{}
            a = Signal.trap("USR2", h)
            b = Signal.trap("USR2", nil)
            c = Signal.trap("USR2", "SYSTEM_DEFAULT")
            d = Signal.trap("USR2", "DEFAULT")
            [a, b.equal?(h), c, d]
            "#,
    );
}

// Signal *delivery* (self-kill → handler runs) is covered by the
// subprocess-isolated integration tests in tests/signal_trap.rs:
// sending a process-wide signal is unsafe under cargo's parallel
// in-process test threads.

#[test]
fn signal_trap_unsupported_signal() {
    run_test_error(r#"Signal.trap("NO_SUCH_SIGNAL") { }"#);
}

#[test]
fn signal_trap_exit_pseudo_signal() {
    // EXIT is an exit hook, not a signal: trapping it succeeds, a
    // never-trapped EXIT reports nil, re-trapping reports the
    // previous handler, and "DEFAULT" unsets it.
    run_test_once(
        r#"
            a = Signal.trap(:EXIT, proc { })
            b = Signal.trap('EXIT') { }
            c = Signal.trap(:EXIT, 'DEFAULT')
            d = Signal.trap(:EXIT, 'DEFAULT')
            [a, b.is_a?(Proc), c.is_a?(Proc), d]
            "#,
    );
}

#[test]
fn signal_trap_exit_dispositions() {
    // nil / IGNORE clear the EXIT hook like DEFAULT; a handler set
    // and left in place survives a GC (the hook is a root).
    run_test_once(
        r#"
            a = Signal.trap(:EXIT, proc { })
            b = Signal.trap(:EXIT, nil)
            c = Signal.trap(:EXIT, 'IGNORE')
            Signal.trap(:EXIT, proc { })
            GC.start
            d = Signal.trap(:EXIT, 'DEFAULT').is_a?(Proc)
            [a, b.is_a?(Proc), c, d]
            "#,
    );
    run_test_error(r#"Signal.trap(:EXIT)"#);
}

#[test]
fn signal_trap_reserved_signal() {
    // SIGKILL / SIGSTOP cannot be trapped.
    run_test_error("Signal.trap(:KILL) { }");
}

#[test]
fn process_exit_bang() {
    run_test_once("Process.respond_to?(:exit!)");
}

#[test]
fn process_wait() {
    run_test_once(
        r#"
            pid = fork { exit 0 }
            ret = Process.wait(pid)
            [ret == pid, $?.exitstatus]
            "#,
    );
    run_test_once(
        r#"
            pid = fork { exit 0 }
            ret, status = Process.wait2(pid)
            [ret == pid, status.class.to_s, status.exitstatus]
            "#,
    );
}

// NOTE: self-signal conversion / uncaught-SignalException re-raise tests
// live in tests/signal_handling.rs as *subprocess* tests: sending signals
// to Process.pid here would signal the shared cargo-test process (signals
// and the pending bitmap are process-wide) and race with other tests.

#[test]
fn popen_and_backtick_preserve_signal_death() {
    // IO.popen(string) must not interpose a shell for plain commands:
    // a wrapping sh reports a signal-killed child as a normal exit
    // 128+signo, destroying signaled?/termsig. Shell builtins still
    // route through sh (posix_sh_cmds).
    run_test_once(
        r#"
            IO.popen("exit 99") { |io| io.read }
            Process.last_status.exitstatus
            "#,
    );
    // Backticks set $? (previously left nil).
    run_test_once(r#"`echo hi`; [$?.class.to_s, $?.exitstatus, $?.success?]"#);
}

#[test]
fn process_kill_with_string() {
    run_test_once(
        r#"
            pid = fork { sleep 5 }
            count = Process.kill("TERM", pid)
            Process.wait(pid)
            [count, $?.signaled?, $?.termsig, $?.exited?]
            "#,
    );
}

#[test]
fn process_kill_with_sig_prefix() {
    run_test_once(
        r#"
            pid = fork { sleep 5 }
            Process.kill("SIGKILL", pid)
            Process.wait(pid)
            [$?.signaled?, $?.termsig, $?.success?]
            "#,
    );
}

#[test]
fn process_kill_with_integer() {
    run_test_once(
        r#"
            pid = fork { sleep 5 }
            Process.kill(9, pid)
            Process.wait(pid)
            [$?.signaled?, $?.termsig]
            "#,
    );
}

#[test]
fn process_kill_with_symbol() {
    run_test_once(
        r#"
            pid = fork { sleep 5 }
            Process.kill(:KILL, pid)
            Process.wait(pid)
            [$?.signaled?, $?.termsig]
            "#,
    );
}

#[test]
fn signal_signame_all_valid_numbers() {
    // Cover every signal number 0..=31. The result is compared against
    // CRuby, so each canonical name (ABRT not IOT for 6, CHLD not CLD
    // for 17, IO not POLL for 29) is verified implicitly. 16 is the
    // only gap in the range and returns nil.
    //
    // Numbers outside the known range — including the 16 gap, the
    // boundary value 32, and large negative/positive values — all
    // return nil rather than raising.
    run_tests(&[
        r#"(0..31).map { |n| Signal.signame(n) }"#,
        r#"
            [-1_000_000, -100, -1, 16, 32, 100, 1_000_000].map { |n|
              Signal.signame(n)
            }
            "#,
    ]);
}

#[test]
fn signal_signame_to_int_coercion() {
    // Float and custom objects responding to #to_int are accepted via
    // implicit Integer coercion (matches CRuby's rb_to_int semantics).
    run_test(
        r#"
            class X
              def to_int; 6; end
            end
            [Signal.signame(1.5), Signal.signame(0.0), Signal.signame(X.new)]
            "#,
    );
}

#[test]
fn signal_signame_typeerror_cases() {
    // Values that aren't Integer and don't respond to #to_int raise
    // TypeError. The exact message text differs between CRuby and
    // monoruby (e.g. "into" vs "to"), so this test only checks the
    // exception class. Each rescue is at the top level rather than
    // inside a block, since `.map { rescue }` interacts poorly with
    // JIT warmup for builtin methods that raise.
    run_test(
        r#"
            def t(x)
              begin
                Signal.signame(x)
                :ok
              rescue TypeError
                :typeerr
              end
            end
            [t("hello"), t(:HUP), t(nil), t(Object.new), t([1])]
            "#,
    );
}

#[test]
fn signal_signame_to_int_returns_non_integer() {
    // When #to_int is defined but returns a non-Integer, CRuby raises
    // TypeError ("can't convert X to Integer (X#to_int gives Y)").
    run_test(
        r#"
            class Bad
              def to_int; "not an int"; end
            end
            def call_signame(x)
              begin
                Signal.signame(x)
                :ok
              rescue TypeError
                :typeerr
              end
            end
            call_signame(Bad.new)
            "#,
    );
}

#[test]
fn signal_list_no_stkflt() {
    run_test(r#"Signal.list.key?("STKFLT")"#);
}

#[test]
fn process_status_exit_cases() {
    // Bundle all non-fork-heavy exit-path checks into one fork so the
    // test process doesn't spawn 25*N children under parallel cargo test.
    run_test_once(
        r#"
            pid = fork { exit 5 }
            Process.wait(pid)
            s = $?
            [
              s.exited?,                       # true
              s.exitstatus,                    # 5
              s.signaled?,                     # false
              s.termsig,                       # nil
              s.stopped?,                      # false
              s.stopsig,                       # nil
              s.coredump?,                     # false
              s.success?,                      # false (non-zero)
              s.pid == pid,                    # true
              s.to_i,                          # 5 << 8 = 1280
              s == 1280,                       # true
              s == 0,                          # false
              s == "nope",                     # false
              s.to_s != s.inspect,             # true (to_s is shorter)
              s.inspect.include?("Process::Status"),
              s.inspect.include?("exit 5"),    # true
              s.to_s.include?("exit 5"),       # true
            ]
            "#,
    );
}

#[test]
fn process_status_success_case() {
    run_test_once(
        r#"
            pid = fork { exit 0 }
            Process.wait(pid)
            s = $?
            [s.exited?, s.exitstatus, s.success?, s.termsig.nil?, s.stopsig.nil?, s.to_i]
            "#,
    );
}

#[test]
fn process_status_signaled_case() {
    // One fork + kill covers the signaled branch end-to-end.
    run_test_once(
        r#"
            pid = fork { sleep 5 }
            Process.kill("TERM", pid)
            Process.wait(pid)
            s = $?
            [
              s.exited?,                 # false
              s.exitstatus,              # nil
              s.signaled?,               # true
              s.termsig,                 # 15 (SIGTERM)
              s.success?,                # nil (not exited)
              s.coredump?,               # false (usually)
            ]
            "#,
    );
}

#[test]
fn process_status_after_popen_block() {
    // popen path is exercised here rather than under fork to avoid doubling
    // up with the fork-heavy tests above.
    run_test_once(
        r#"
            IO.popen(["true"]) { |io| io.read }
            a = [$?.exited?, $?.exitstatus, $?.signaled?]
            IO.popen(["false"]) { |io| io.read }
            a + [$?.exitstatus]
            "#,
    );
}

#[test]
fn process_kill_signal_zero_checks_existence() {
    // Signal 0 does not deliver but returns success if pid exists.
    run_test_once(
        r#"
            pid = fork { sleep 5 }
            count = Process.kill(0, pid)
            Process.kill("KILL", pid)
            Process.wait(pid)
            count
            "#,
    );
}

#[test]
fn process_kill_multiple_pids_returns_count() {
    run_test_once(
        r#"
            pids = [fork { sleep 5 }, fork { sleep 5 }, fork { sleep 5 }]
            count = Process.kill("KILL", *pids)
            pids.each { |p| Process.wait(p) }
            count
            "#,
    );
}

#[test]
fn process_kill_unknown_signal() {
    run_test_error(r#"Process.kill("NOPE", 1)"#);
}

#[test]
fn process_kill_missing_pid() {
    // No pid at all -> ArgumentError.
    run_test_error(r#"Process.kill("TERM")"#);
}

/// `Process.getrlimit` accepts Integer / Symbol / String resource
/// names, returns `[soft, hard]`. Constants exist and match libc.
/// `Process.setrlimit` round-trips the (soft, hard) pair.
#[test]
fn process_rlimit() {
    // Symbol shortcut.
    run_test_once(
        r#"Process.getrlimit(:NOFILE).is_a?(Array) && Process.getrlimit(:NOFILE).size == 2"#,
    );
    // String shortcut.
    run_test_once(
        r#"Process.getrlimit("CORE").is_a?(Array) && Process.getrlimit("CORE").size == 2"#,
    );
    // Integer form via the named constant.
    run_test_once(r#"Process.getrlimit(Process::RLIMIT_STACK).is_a?(Array)"#);
    // Round-trip setrlimit (lowering the soft limit is a no-fail
    // op on a process with the default ulimit).
    run_test_once(
        r#"
            soft, hard = Process.getrlimit(:NOFILE)
            Process.setrlimit(:NOFILE, soft, hard)
            Process.getrlimit(:NOFILE) == [soft, hard]
            "#,
    );
    // Invalid resource name.
    run_test_error(r#"Process.getrlimit(:NOPE)"#);
}

/// POSIX identity / process-group / session wrappers. Single
/// syscall each; tests just sanity-check the return shape.
#[test]
fn process_posix_identity() {
    run_test_once(
        r#"[Process.ppid, Process.uid, Process.gid, Process.egid].all? { |v| v.is_a?(Integer) }"#,
    );
    run_test_once(
        r#"[Process.getpgrp, Process.getpgid(0), Process.getsid].all? { |v| v.is_a?(Integer) }"#,
    );
    // `Process.getpgid(0)` and `Process.getpgrp` return the same value.
    run_test_once(r#"Process.getpgid(0) == Process.getpgrp"#);
}

/// `Process.exec("contains\0nul")` must raise ArgumentError, not
/// abort the process — the `CString::new(...).unwrap()` in the
/// underlying execvp path used to swallow the NUL byte and panic
/// across the extern "C" boundary.
#[test]
fn process_exec_null_byte() {
    // Single-string form (goes through the shell branch).
    run_test_error(r#"Process.exec("ls\0")"#);
    // Multi-arg form (goes through the execvp branch). NUL in
    // either the program *or* any argv element must surface as
    // an ArgumentError, not an abort.
    run_test_error(r#"Process.exec("ls\0", "-la")"#);
    run_test_error(r#"Process.exec("ls", "-l\0a")"#);
}

/// Boolean exec options must be validated *before* the exec — a bad
/// value has to raise ArgumentError in-process instead of replacing
/// the caller with the exec'd command. (The ruby/spec
/// "Process.exec options validation" examples exec `true`
/// in-process; without the early raise the whole test runner is
/// silently replaced, which is exactly how the rubyspec-stats CI's
/// core stats.yml ended up empty.)
#[test]
fn process_exec_option_validation() {
    run_tests(&[
        r#"begin; Process.exec("true", unsetenv_others: 1); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Process.exec("true", unsetenv_others: "true"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Process.exec("true", close_others: 1); rescue ArgumentError => e; e.message; end"#,
        r#"begin; exec("true", close_others: "x"); rescue ArgumentError => e; e.message; end"#,
    ]);
}

/// `Process.exec`/`abort`/`exit` are also reachable as Module
/// methods (CRuby exposes them under both `Kernel` and
/// `Process` names). Use `respond_to?` so the test doesn't
/// actually invoke them.
#[test]
fn process_dispatches_kernel_aliases() {
    run_test_once(
        r#"
            [Process.respond_to?(:exit),
             Process.respond_to?(:abort),
             Process.respond_to?(:exec)]
            "#,
    );
}

/// `Process.exit` raises `SystemExit` (it shares
/// `Kernel#exit`'s implementation). The Ruby `begin/rescue`
/// here verifies the exception class without actually exiting.
#[test]
fn process_exit_raises_systemexit() {
    run_test_once(
        r#"
            begin
              Process.exit
            rescue SystemExit => e
              [e.class.name, e.success?]
            end
            "#,
    );
    run_test_once(
        r#"
            begin
              Process.exit(0)
            rescue SystemExit => e
              [e.class.name, e.success?, e.status]
            end
            "#,
    );
}

/// `Process.getpgid(<missing>)` should surface ESRCH as the
/// matching `Errno::ESRCH` (not abort, not generic
/// RuntimeError). 2^31-1 is a portable "definitely-no-such-pid"
/// placeholder.
#[test]
fn process_getpgid_missing_pid_raises_esrch() {
    run_test_error(r#"Process.getpgid(2_147_483_646)"#);
}

#[test]
fn process_priority_and_groups() {
    // PRIO_* selectors are defined and getpriority returns an Integer.
    run_test_once(r#"Process.getpriority(Process::PRIO_PROCESS, 0).is_a?(Integer)"#);
    run_test_once(r#"Process.getpriority(Process::PRIO_PGRP, 0).is_a?(Integer)"#);
    run_test_once(r#"Process.getpriority(Process::PRIO_USER, 0).is_a?(Integer)"#);
    // setpriority back to the current value is a no-op that returns 0.
    run_test_once(
        r#"Process.setpriority(Process::PRIO_PROCESS, 0, Process.getpriority(Process::PRIO_PROCESS, 0))"#,
    );
    // groups is an Array of Integers; maxgroups is an Integer.
    run_test_once(r#"Process.groups.all? { |g| g.is_a?(Integer) }"#);
    run_test_once(r#"Process.maxgroups.is_a?(Integer)"#);
}

#[test]
fn process_getpriority_invalid_which_raises() {
    // EINVAL: an out-of-range `which` selector.
    run_test_error(r#"Process.getpriority(99, 0)"#);
}

#[test]
fn process_setpriority_invalid_which_raises() {
    // EINVAL: an out-of-range `which` selector hits the
    // setpriority failure arm.
    run_test_error(r#"Process.setpriority(99, 0, 0)"#);
}

/// #2591: the methods of `Process::UID`, `Process::GID` and
/// `Process::Sys`. Only calls that leave the ids as they are, so the
/// answers do not depend on who runs the test.
#[test]
fn process_uid_gid_sys_methods() {
    run_test_once(
        r##"
        u, g, s = Process::UID, Process::GID, Process::Sys
        er = ->(&blk) { begin; blk.call; rescue Exception => e; [e.class, e.message]; end }
        r = [u, g, s].map { |m| [m.methods(false).sort, m.private_instance_methods(false).sort] }
        [[u, Process.uid, Process.euid], [g, Process.gid, Process.egid]].each do |m, rid, eid|
          r << [m.re_exchangeable?, m.sid_available?, m.from_name(7), m.from_name(7.9)]
          r << er.call { m.from_name("no_such_name_zz") } << er.call { m.from_name(:root) }
          r << er.call { m.from_name(nil) } << er.call { m.from_name("ro\0ot") }
          r << er.call { m.from_name(2**40) } << er.call { m.from_name(-2**31 - 1) }
          r << (m.change_privilege(rid) == rid) << (m.grant_privilege(eid) == eid)
          r << ((m.eid = eid) == eid) << (m.re_exchange == rid)
          r << [m.rid == rid, m.eid == eid]
          r << er.call { m.change_privilege("no_such_name_zz") } << er.call { m.grant_privilege(nil) }
          # Real, effective and saved id are the same: nothing to switch to.
          r << er.call { m.switch } << er.call { m.switch { 1 } }
        end
        r << u.from_name("root")
        r << s.setuid(Process.uid) << s.setgid(Process.gid) << s.seteuid(Process.euid) << s.setegid(Process.egid)
        r << s.setreuid(Process.uid, Process.euid) << s.setregid(-1, -1)
        r << er.call { s.setuid("no_such_name_zz") } << er.call { s.setgid(nil) } << er.call { s.setreuid(1) }
        r
        "##,
    );
}

/// The same for what only Linux has (setresuid(2)) and lacks (CRuby
/// defines `setruid`, `setrgid` and `issetugid` there as unimplemented).
#[cfg(target_os = "linux")]
#[test]
fn process_sys_setres_and_unimplemented() {
    run_test_once(
        r##"
        s = Process::Sys
        er = ->(&blk) { begin; blk.call; rescue Exception => e; [e.class, e.message]; end }
        r = [s.setresuid(-1, Process.euid, -1), s.setresgid(Process.gid, Process.egid, Process.egid)]
        r << er.call { s.setresuid(1, 2) } << er.call { s.setresgid(nil, -1, -1) }
        r << er.call { s.setruid(0) } << er.call { s.setrgid(0) } << er.call { s.issetugid }
        "##,
    );
}
