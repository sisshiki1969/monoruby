//! A signal whose handler ran after the last poll point the program
//! reached is converted at the end of the main thread, before the exit
//! sequence, as CRuby checks its interrupts on entering `rb_ec_cleanup`
//! (#2816): a `SIGTERM` that arrived inside a native call with no poll
//! point after it kills the process, instead of leaving it to exit 0.
//!
//! The signal is raised from C, through Fiddle, so that nothing of the
//! interpreter sees it arrive (`Process.kill` to oneself delivers it
//! inline). The exit side only exists in a real process, so each script
//! runs under the built monoruby binary and the host `ruby`, comparing
//! stdout and how the process ended.

use std::os::unix::process::ExitStatusExt;
use std::process::Command;

const RAISE: &str = r#"
    require "fiddle"
    def c_raise(sig)
      Fiddle::Function.new(Fiddle::Handle::DEFAULT["raise"], [Fiddle::TYPE_INT], Fiddle::TYPE_INT).call(sig)
    end
"#;

fn run_both(script: &str) {
    let script = format!("{RAISE}\n{script}");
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
    assert_eq!(
        (mono.status.code(), mono.status.signal()),
        (ruby.status.code(), ruby.status.signal()),
        "the processes ended differently for {script}\nmonoruby stderr: {}",
        String::from_utf8_lossy(&mono.stderr),
    );
}

/// The main script ends with `SIGTERM` pending: the process dies of it.
#[test]
fn a_signal_pending_at_the_end_of_the_script_kills_the_process() {
    run_both(
        r#"
        at_exit { puts "at_exit" }
        puts "body"
        $stdout.flush
        c_raise(15)
        "#,
    );
}

/// So does a `fork { }` child whose block ends with it pending.
#[test]
fn a_signal_pending_at_the_end_of_a_fork_block_kills_the_child() {
    run_both(
        r#"
        pid = fork { c_raise(15) }
        Process.wait(pid)
        p [$?.signaled?, $?.termsig, $?.exitstatus]
        "#,
    );
}

/// A trap handler for it runs before the `at_exit` handlers, and the
/// process exits normally.
#[test]
fn a_trapped_signal_pending_at_the_end_runs_its_handler() {
    run_both(
        r#"
        at_exit { puts "at_exit" }
        trap("TERM") { puts "trap" }
        c_raise(15)
        "#,
    );
    run_both(
        r#"
        pid = fork do
          at_exit { puts "at_exit"; $stdout.flush }
          trap("USR1") { puts "trap" }
          c_raise(Signal.list["USR1"])
        end
        Process.wait(pid)
        p [$?.signaled?, $?.exitstatus]
        "#,
    );
}
