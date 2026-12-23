//! A signal ends the main thread's blocking calls that are not a poll
//! (#2840): a child blocked in one is sent `SIGTERM` and dies of it at
//! once, or runs its trap handler inside the call and goes on.
//!
//! The backtick and the close of an `IO.popen` stream used to swallow
//! the `EINTR` (Rust's `read_to_end`, a `waitpid` loop with no poll
//! point) and stayed blocked for as long as their child ran. The
//! others are here so that they stay as they are. The signal arrives
//! well inside the call, so this does not depend on the re-kick thread
//! (`scheduler::kicker`, tested where the window can be hit on purpose).
//!
//! Each script runs under the built monoruby binary and the host `ruby`,
//! comparing stdout.

use std::process::Command;

const HIT: &str = r##"
    def now = Process.clock_gettime(Process::CLOCK_MONOTONIC)

    # A child that runs the block gets SIGTERM 0.3 s in: how it ended,
    # and whether that was at once or only when the call it was blocked
    # in returned by itself (6 s).
    def hit(name)
      pid = fork do
        yield
        exit!(7)
      end
      sleep 0.3
      t = now
      Process.kill("TERM", pid)
      Process.wait(pid)
      how = $?.signaled? ? "SIG#{Signal.signame($?.termsig)}" : "exit #{$?.exitstatus}"
      puts "#{name}: #{how} #{now - t < 3 ? "at once" : "late"}"
    end
"##;

fn run_both(script: &str) {
    let script = format!("{HIT}\n{script}");
    let mono = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["-e", &script])
        .output()
        .unwrap();
    let ruby = Command::new(monoruby::tests::ruby_path())
        .args(["--disable=rubyopt", "-e", &script])
        .output()
        .unwrap();
    assert_eq!(
        String::from_utf8_lossy(&mono.stdout),
        String::from_utf8_lossy(&ruby.stdout),
        "stdout mismatch for {script}\nmonoruby stderr: {}\nruby stderr: {}",
        String::from_utf8_lossy(&mono.stderr),
        String::from_utf8_lossy(&ruby.stderr),
    );
    assert!(mono.status.success(), "{:?}", mono.status);
}

/// The calls that wait for a child process.
#[test]
fn a_signal_ends_a_wait_for_a_child() {
    run_both(
        r#"
        hit("backtick") { `sleep 6` }
        hit("popen close") { IO.popen(["sleep", "6"]).close }
        hit("system") { system("sleep 6") }
        hit("Process.wait") { Process.wait(spawn("sleep", "6")) }
        "#,
    );
}

/// The calls that wait for a descriptor or a lock.
#[test]
fn a_signal_ends_a_blocking_io_call() {
    run_both(
        r#"
        require "tmpdir"
        dir = Dir.mktmpdir
        fifo = File.join(dir, "fifo")
        File.mkfifo(fifo)
        lock = File.join(dir, "lock")
        File.write(lock, "")
        hit("read") { r, w = IO.pipe; r.read(1) }
        hit("sysread") { r, w = IO.pipe; r.sysread(1) }
        hit("write") { r, w = IO.pipe; w.write("x" * 1_000_000) }
        hit("fifo") { File.open(fifo) }
        hit("flock") do
          a = File.open(lock); a.flock(File::LOCK_EX)
          File.open(lock) { |b| b.flock(File::LOCK_EX) }
        end
        File.unlink(fifo, lock)
        Dir.rmdir(dir)
        "#,
    );
}

/// A trap handler runs inside the call, which then completes.
#[test]
fn a_trapped_signal_runs_its_handler_inside_the_call() {
    run_both(
        r#"
        def handled(name)
          hit(name) do
            at = nil
            t0 = now
            trap("TERM") { at = now - t0 }
            ok = yield
            exit!(8) unless ok && at && at < 0.9
          end
        end
        handled("backtick") { `sleep 1; echo done` == "done\n" }
        handled("popen close") { IO.popen("sleep 1").close; $?.success? }
        handled("system") { system("sleep 1") }
        "#,
    );
}
