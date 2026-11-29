//! The fiber scheduler is closed at process exit, before the `at_exit`
//! handlers (CRuby's `rb_ec_fiber_scheduler_finalize`, the first step of
//! `rb_ec_teardown`), and when `Fiber.set_scheduler` replaces it. The
//! exit side only exists in a real process, so each script runs under
//! the built monoruby binary and the host `ruby`, comparing stdout,
//! stderr and the exit status.

use std::process::Command;

fn run_both(script: &str) {
    let script = format!(
        r#"
        def mk(name)
          s = Object.new
          [:block, :unblock, :kernel_sleep, :io_wait, :fiber_interrupt].each {{ |m| s.define_singleton_method(m) {{}} }}
          s.define_singleton_method(:inspect) {{ name.to_s }}
          s
        end
        {script}
        "#
    );
    let mono = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["--disable=gems", "-e", &script])
        .output()
        .unwrap();
    let ruby = Command::new(monoruby::tests::ruby_path())
        .args(["--disable=gems,rubyopt", "-e", &script])
        .output()
        .unwrap();
    assert_eq!(
        String::from_utf8_lossy(&mono.stdout),
        String::from_utf8_lossy(&ruby.stdout),
        "stdout mismatch for {script}"
    );
    assert_eq!(
        String::from_utf8_lossy(&mono.stderr),
        String::from_utf8_lossy(&ruby.stderr),
        "stderr mismatch for {script}"
    );
    assert_eq!(
        mono.status.code(),
        ruby.status.code(),
        "exit status mismatch for {script}"
    );
}

/// ruby/spec `core/fiber/set_scheduler_spec.rb`: "closes the scheduler at
/// exit, before any at_exit handler runs".
#[test]
fn closed_at_exit_before_at_exit_handlers() {
    run_both(
        r#"
        s = mk(:s)
        s.define_singleton_method(:close) { print "c" }
        at_exit { print "a"; p Fiber.scheduler }
        Fiber.set_scheduler(s)
        "#,
    );
}

/// `scheduler_close` is preferred over `close`; a scheduler with neither
/// is simply dropped.
#[test]
fn scheduler_close_preferred_at_exit() {
    run_both(
        r#"
        s = mk(:s)
        s.define_singleton_method(:close) { puts "close" }
        s.define_singleton_method(:scheduler_close) { puts "scheduler_close" }
        Fiber.set_scheduler(s)
        "#,
    );
    run_both("Fiber.set_scheduler(mk(:bare)); at_exit { p Fiber.scheduler }");
}

/// An exception from the exit-time close is reported with its cause (the
/// script's own uncaught exception here), is `$!` for the at_exit
/// handlers, and makes the process fail; the uncaught exception is still
/// reported last.
#[test]
fn close_raising_at_exit() {
    run_both(
        r#"
        s = mk(:s)
        s.define_singleton_method(:close) { raise "in close" }
        at_exit { p $! }
        Fiber.set_scheduler(s)
        raise "main"
        "#,
    );
    run_both(
        r#"
        s = mk(:s)
        s.define_singleton_method(:close) { raise "in close" }
        at_exit { p $! }
        Fiber.set_scheduler(s)
        "#,
    );
}

/// `exit` in the exit-time close sets the exit status.
#[test]
fn close_exiting_at_exit() {
    run_both(
        r#"
        s = mk(:s)
        s.define_singleton_method(:close) { exit 3 }
        at_exit { puts "at_exit" }
        Fiber.set_scheduler(s)
        "#,
    );
}
