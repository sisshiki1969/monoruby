//! Deadlock detection as a whole process: the in-process harness runs
//! many interpreters in one process, so a signal sent to the process does
//! not reach the test's main thread there.

use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

/// #2476: `Kernel#sleep` without a duration is not a wait the deadlock
/// check counts (CRuby's `rb_thread_sleep_forever`, unlike `Thread.stop`'s
/// `rb_thread_sleep_deadly`): main joining a thread that sleeps waits for
/// the signal that wakes it instead of raising `fatal`. CRuby 4.0.9
/// prints `woken`.
#[test]
fn plain_sleep_is_not_a_deadlock() {
    let script = r#"
        t = Thread.new { sleep; :woken }
        Thread.pass until t.stop?
        trap("USR1") { t.wakeup }
        pid = spawn("sleep 0.2; kill -USR1 #{Process.pid}")
        r = t.value
        Process.wait(pid)
        print r
    "#;
    let mut child = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["--disable=gems", "-e", script])
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn monoruby");
    // A regression could just as well hang: give up on it after a while.
    let deadline = Instant::now() + Duration::from_secs(60);
    while child.try_wait().expect("wait").is_none() {
        if Instant::now() > deadline {
            let _ = child.kill();
            panic!("monoruby did not finish");
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    let out = child.wait_with_output().expect("output");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "woken");
}
