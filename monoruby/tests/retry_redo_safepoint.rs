//! #3152: `retry` and `redo` are back edges, and the loop they make may
//! hold no other safepoint. Without one there, no signal is delivered, no
//! other thread runs and nothing is collected while the loop turns.
//!
//! Every loop below has a deadline, so that a missing safepoint fails the
//! comparison rather than hangs.

extern crate monoruby;
use monoruby::tests::*;
use std::process::Command;

const PRELUDE: &str = r##"
class SafepointErr < StandardError; end
def now = Process.clock_gettime(Process::CLOCK_MONOTONIC)
"##;

#[test]
fn another_thread_runs_during_retry() {
    run_test_with_prelude(
        r##"
        f = false
        Thread.new { sleep 0.01; f = true }
        limit = now + 20
        begin
          Integer("z") unless f || now > limit
        rescue ArgumentError
          retry
        end
        f
        "##,
        PRELUDE,
    );
}

#[test]
fn another_thread_runs_during_redo() {
    run_test_with_prelude(
        r##"
        f = false
        Thread.new { sleep 0.01; f = true }
        limit = now + 20
        [1].each { redo unless f || now > limit }
        a = f
        f = false
        Thread.new { sleep 0.01; f = true }
        i = 0
        while i < 1
          redo unless f || now > limit
          i += 1
        end
        [a, f]
        "##,
        PRELUDE,
    );
}

/// What arrives during the loop is raised at the `retry` / `redo`: outside
/// the clause it leaves, and after the `ensure` bodies it has already run.
/// The `redo` loops call nothing, so there is no other place for it.
#[test]
fn exception_raised_at_the_back_edge() {
    run_test_with_prelude(
        r##"
        def interrupt(th, ready)
          sleep 0.001 until ready.()
          th.raise(SafepointErr, "x")
          th.value
        end
        res = []
        # (`n - m`: the bodies entered less the `ensure` bodies run.)
        ready = false
        th = Thread.new do
          n = 0; m = 0
          begin
            [1].each { begin; n += 1; ready = true; redo if n < 50_000_000; rescue SafepointErr; m = 0.5; ensure; m += 1; end }
          rescue SafepointErr
            [n - m, $!.message]
          end
        end
        res << interrupt(th, -> { ready })
        ready = false
        th = Thread.new do
          n = 0; m = 0
          begin
            while true
              begin; n += 1; ready = true; n < 50_000_000 ? redo : break; rescue SafepointErr; m = 0.5; ensure; m += 1; end
            end
          rescue SafepointErr
            [n - m, $!.message]
          end
        end
        res << interrupt(th, -> { ready })
        # The body raises here, and may be where the exception arrives.
        ready = false
        th = Thread.new do
          n = 0; m = 0; log = []
          begin
            begin
              n += 1
              ready = true
              nil + 1 if n < 5_000_000
            rescue NoMethodError
              begin; retry; ensure; m += 1; end
            ensure
              log << :outer
            end
          rescue SafepointErr
            [(n - m).between?(0, 1), $!.message, log]
          end
        end
        res << interrupt(th, -> { ready })
        res
        "##,
        PRELUDE,
    );
}

#[test]
fn kill_and_timeout_during_the_loop() {
    run_test_with_prelude(
        r##"
        require "timeout"
        log = []
        a = b = false
        limit = now + 20
        ths = [
          Thread.new { begin; a = true; begin; raise "a" if now < limit; log << :late; rescue; retry; end; ensure; log << :retry; end },
          Thread.new { begin; b = true; [1].each { redo if now < limit; log << :late }; ensure; log << :redo; end },
        ]
        sleep 0.005 until a && b
        ths.each { |t| t.kill.join }
        res = [log.sort]
        begin
          Timeout.timeout(0.02) { begin; raise "a" if now < limit; rescue; retry; end }
        rescue Timeout::Error
          res << $!.message
        end
        res
        "##,
        PRELUDE,
    );
}

/// The only `retry` compiled code reaches: one in a loop inside a rescue
/// clause. The temporaries around the `begin` have to survive it.
#[test]
fn retry_in_a_compiled_loop_of_a_rescue_clause() {
    run_test_once(
        r##"
        def h(a)
          t = 0
          s = []
          x = a * 2.0 + (begin
            t += 1
            raise "x" if t < 4
            t + 0.5
          rescue
            k = 0
            f = 0.25
            while true
              k += 1
              f += 0.5
              if k == 700
                s << f
                retry
              end
            end
          end)
          [x, s]
        end
        (1..30).map { |i| h(i + 0.5) }
        "##,
    );
}

fn run_both(script: &str) {
    let script = format!("{PRELUDE}\n{script}");
    let run = |cmd: &mut Command| {
        let out = cmd.args(["-e", &script]).output().unwrap();
        String::from_utf8_lossy(&out.stdout).into_owned()
    };
    let expected = run(Command::new(monoruby::tests::ruby_path()).arg("--disable=rubyopt"));
    for jit in [&[][..], &["--no-jit"]] {
        let res = run(Command::new(env!("CARGO_BIN_EXE_monoruby"))
            .env_remove("RUBYOPT")
            .env_remove("RUBYLIB")
            .args(jit));
        assert_eq!(res, expected, "{jit:?}: {script}");
    }
}

#[test]
fn a_trap_handler_runs_during_the_loop() {
    run_both(
        r##"
        def armed(handler)
          trap(:USR1, handler)
          Thread.new { sleep 0.02; Process.kill(:USR1, $$) }
        end
        limit = now + 20
        f = false
        armed(-> _ { f = true })
        begin; raise "a" unless f || now > limit; rescue; retry; end
        p f
        f = false
        armed(-> _ { f = true })
        [1].each { redo unless f || now > limit }
        p f
        armed(-> _ { raise SafepointErr, "sig" })
        begin
          begin; nil + 1 if now < limit; rescue NoMethodError; retry; ensure; p :ensure; end
        rescue SafepointErr
          p $!
        end
        p $!
        "##,
    );
}

/// The issue's loop, which only `SIGKILL` used to end.
#[test]
fn a_signal_ends_the_loop() {
    run_both(
        r##"
        [
          -> { begin; raise "a"; rescue; retry; end },
          -> { [1].each { redo } },
          -> { while true; redo; end },
        ].each do |body|
          pid = fork { body.() }
          sleep 0.1
          Process.kill(:TERM, pid)
          limit = now + 20
          sleep 0.01 until (done = Process.wait(pid, Process::WNOHANG)) || now > limit
          Process.kill(:KILL, pid) unless done
          Process.wait(pid) unless done
          p $?.termsig
        end
        "##,
    );
}

/// In a process of its own: the interpreters of the test harness share the
/// counters that trigger a collection.
#[test]
fn garbage_is_collected_during_retry() {
    run_both(
        r##"
        def m
          n = 0
          begin
            n += 1
            raise "a" * 100 if n < 200_000
          rescue
            retry
          end
          n
        end
        c = GC.count
        p m, GC.count - c > 5
        "##,
    );
}
