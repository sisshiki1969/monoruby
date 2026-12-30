//! What an `exec` does to the signals: one that fails leaves the program's
//! own dispositions alone (#3309), and an ignored signal is handed on, by
//! the process that started monoruby and to the programs monoruby starts
//! (#3314). Each script runs in a process of its own, on monoruby
//! and on CRuby, and must print the same.

use std::process::Command;

/// `script` on `ruby`, started by a shell that ignores `ignored` first.
fn run(ruby: &str, ignored: &str, script: &str) -> (String, String) {
    let out = Command::new("sh")
        .arg("-c")
        .arg(format!("trap '' {ignored}; exec \"$0\" \"$@\""))
        .args([ruby, "--disable=gems", "-e", script])
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .output()
        .expect("failed to run sh");
    (
        String::from_utf8_lossy(&out.stdout).into_owned(),
        format!("{} {}", out.status, String::from_utf8_lossy(&out.stderr)),
    )
}

#[track_caller]
fn compare_ignoring(ignored: &str, script: &str) {
    let expected = run(monoruby::tests::ruby_path(), ignored, script);
    let actual = run(env!("CARGO_BIN_EXE_monoruby"), ignored, script);
    assert_eq!(actual, expected, "{script}");
}

/// Under a shell that ignores nothing of interest (`WINCH` is ignored by
/// default anyway).
#[track_caller]
fn compare(script: &str) {
    compare_ignoring("WINCH", script);
}

const FAILED_EXEC: &str = r#"
    $stdout.sync = true
    def failed_exec = exec("/nonexistent/cmd")
    rescue_exec = -> { failed_exec rescue p $!.class }
"#;

#[test]
fn a_failed_exec_keeps_sigpipe() {
    compare(&format!(
        r#"{FAILED_EXEC}
        2.times {{ rescue_exec.() }}
        r, w = IO.pipe
        r.close
        begin; w.write("x"); rescue => e; p e.class; end
        p :alive
        "#
    ));
}

#[test]
fn a_failed_exec_keeps_traps_and_conversions() {
    compare(&format!(
        r#"{FAILED_EXEC}
        got = []
        trap("USR1") {{ got << :usr1 }}
        trap("USR2", "IGNORE")
        rescue_exec.()
        Process.kill(:USR1, $$)
        Process.kill(:USR2, $$)
        sleep 0.001 while got.empty?
        p got
        begin; Process.kill(:INT, $$); sleep 5; rescue Interrupt => e; p e.class; end
        begin; Process.kill(:TERM, $$); sleep 5; rescue SignalException => e; p e; end
        p trap("USR1", "DEFAULT").class, trap("USR2", "DEFAULT")
        "#
    ));
}

#[test]
fn a_failed_exec_in_a_thread_leaves_signals_to_main() {
    compare(&format!(
        r#"{FAILED_EXEC}
        got = []
        trap("USR1") {{ got << (Thread.current == Thread.main) }}
        Thread.new {{ rescue_exec.(); Process.kill(:USR1, $$); sleep 0.001 while got.empty? }}.join
        p got
        "#
    ));
}

/// `kill -SIG $$` in a program started in each way.
const CHILDREN: &str = r#"
    $stdout.sync = true
    def try(sig)
      cmd = ["sh", "-c", "kill -#{sig} $$; echo alive"]
      Process.wait spawn(*cmd)
      p [:spawn, $?.termsig]
      p [:system, system(*cmd)]
      p [:popen, IO.popen(cmd, &:read), $?.termsig]
      Process.wait fork { exec(*cmd) }
      p [:exec, $?.termsig]
    end
"#;

#[test]
fn a_new_program_inherits_ignored_signals_only() {
    compare(&format!(
        r#"{CHILDREN}
        try("USR1")
        trap("USR1", "IGNORE")
        try("USR1")
        trap("USR1", nil)
        try("USR1")
        trap("USR1") {{ p :not_reached }}
        try("USR1")
        "#
    ));
}

#[test]
fn a_new_program_gets_the_default_sigpipe() {
    // `exec` hands on a `SIGPIPE` the program ignored itself, a spawned
    // child gets the default all the same.
    compare(&format!(
        r#"{CHILDREN}
        try("PIPE")
        trap("PIPE", "IGNORE")
        try("PIPE")
        trap("PIPE", "DEFAULT")
        try("PIPE")
        "#
    ));
}

#[test]
fn the_default_of_sigpipe_is_to_do_nothing() {
    compare(
        r#"
        def try
          r, w = IO.pipe
          r.close
          w.write("x")
        rescue => e
          p e.class
        end
        p trap("PIPE", "DEFAULT")
        try
        p trap("PIPE", "IGNORE")
        try
        p trap("PIPE", "SYSTEM_DEFAULT")
        Process.wait fork { try }
        p $?.termsig == Signal.list["PIPE"]
        p trap("PIPE", "DEFAULT")
        try
        "#,
    );
}

#[test]
fn a_signal_ignored_at_the_start_stays_ignored() {
    // What `nohup` does with HUP.
    compare_ignoring(
        "HUP INT USR1 TSTP",
        &format!(
            r#"{CHILDREN}
            %w[HUP INT USR1 TSTP].each {{ Process.kill(_1, $$) }}
            sleep 0.05
            p :alive
            try("HUP")
            p %w[HUP INT USR1 TSTP TERM].map {{ trap(_1, "DEFAULT") }}
            begin; Process.kill(:HUP, $$); sleep 5; rescue SignalException => e; p e; end
            try("HUP")
            "#
        ),
    );
}
