//! What a signal is while the program has not trapped it, what `trap`
//! answers for that state, which signals it takes at all (#3325), and
//! what `system` makes of a child the kernel reaped itself because
//! `SIGCHLD` is ignored (#3315). Each script runs
//! in a process of its own, on monoruby and on CRuby, and must print the
//! same.

use std::process::Command;

/// `script` on `ruby`, started by a shell that ignores `ignored` first
/// when there is one.
fn run(ruby: &str, ignored: Option<&str>, script: &str) -> (String, String) {
    let mut cmd = match ignored {
        Some(ignored) => {
            let mut cmd = Command::new("sh");
            cmd.arg("-c")
                .arg(format!("trap '' {ignored}; exec \"$0\" \"$@\""))
                .arg(ruby);
            cmd
        }
        None => Command::new(ruby),
    };
    let out = cmd
        .args(["--disable=gems", "-e", script])
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .output()
        .expect("failed to run the script");
    (
        String::from_utf8_lossy(&out.stdout).into_owned(),
        format!("{} {}", out.status, String::from_utf8_lossy(&out.stderr)),
    )
}

#[track_caller]
fn compare_ignoring(ignored: Option<&str>, script: &str) {
    let expected = run(monoruby::tests::ruby_path(), ignored, script);
    let actual = run(env!("CARGO_BIN_EXE_monoruby"), ignored, script);
    assert_eq!(actual, expected, "{script}");
}

#[track_caller]
fn compare(script: &str) {
    compare_ignoring(None, script);
}

#[test]
fn system_takes_a_child_the_kernel_reaped_for_a_success() {
    // The `waitpid(2)` ends in `ECHILD`, once the child is gone:
    // `Process.wait` raises it, `system` reads the Status made of it,
    // whose status word is 0.
    compare(
        r#"
        $stdout.sync = true
        trap("CHLD", "IGNORE")
        p((system("true") rescue $!), $?)
        p((system("false") rescue $!), $?)
        p((system("true", exception: true) rescue $!), $?)
        p((system("false", exception: true) rescue $!), $?)
        p((system("exit 3") rescue $!), $?, $?.frozen?, $?.pid, $?.success?)
        p((system("/nonexistent/x") rescue $!), $?)
        p((system("/nonexistent/x", exception: true) rescue $!), $?)
        t = Process.clock_gettime(Process::CLOCK_MONOTONIC)
        p system("sleep 0.2"), Process.clock_gettime(Process::CLOCK_MONOTONIC) - t >= 0.2
        p((`echo a` rescue $!), $?)
        p IO.popen("true", &:read), $?
        system("true")
        p((Process.wait(spawn("true")) rescue $!), $?)
        p((Process.wait2(spawn("true")) rescue $!), $?)
        p Process::Status.wait(spawn("true")), $?
        p Process.waitall
        trap("CHLD", "DEFAULT")
        p system("true"), $?.pid > 0, $?.exitstatus
        p system("false"), $?.exitstatus
        "#,
    );
}

/// The signals every platform has and both implementations let a program
/// trap.
const SIGNALS: &str = "%w[HUP INT QUIT TRAP ABRT USR1 USR2 PIPE ALRM TERM CHLD CONT TSTP TTIN \
                       TTOU URG XCPU XFSZ PROF WINCH IO SYS]";

#[test]
fn trap_answers_what_the_default_of_a_signal_is() {
    // "DEFAULT" where the interpreter has a handler of its own, nil where
    // that handler does nothing, "SYSTEM_DEFAULT" where the default is
    // the kernel's: for a signal nothing trapped yet, and for one put
    // back by either name of the default. ABRT starts as nil and is
    // "SYSTEM_DEFAULT" once put back.
    compare(&format!(
        r#"
        # With the ones only some platforms have.
        ({SIGNALS} + (%w[PWR EMT INFO] & Signal.list.keys)).each do |sig|
          p [sig, trap(sig, "DEFAULT"), trap(sig, "SIG_DFL"), trap(sig, "SYSTEM_DEFAULT"),
             trap(sig, "IGNORE"), trap(sig, nil), trap(sig, proc {{}}), trap(sig, "DEFAULT").class,
             trap(sig, :DEFAULT), trap(sig, "DEFAULT")]
        end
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
fn the_default_of_sigsys_is_to_do_nothing() {
    compare(&format!(
        r#"{CHILDREN}
        Process.kill("SYS", $$)
        p :alive
        got = []
        p trap("SYS") {{ got << _1 }}
        Process.kill("SYS", $$)
        sleep 0.001 while got.empty?
        p got == [Signal.list["SYS"]]
        p trap("SYS", "DEFAULT").class
        Process.kill("SYS", $$)
        p :alive
        # A new program gets the kernel's default, unless the program
        # ignores the signal itself.
        try("SYS")
        trap("SYS", "IGNORE")
        try("SYS")
        Process.wait fork {{ trap("SYS", "SYSTEM_DEFAULT"); Process.kill("SYS", $$); sleep 5 }}
        p $?.termsig == Signal.list["SYS"]
        "#
    ));
}

#[test]
fn a_sigsys_ignored_at_the_start_stays_ignored() {
    compare_ignoring(
        Some("SYS"),
        &format!(
            r#"{CHILDREN}
            Process.kill("SYS", $$)
            p :alive
            try("SYS")
            p trap("SYS", "DEFAULT")
            p trap("SYS", "DEFAULT")
            Process.kill("SYS", $$)
            p :alive
            try("SYS")
            "#
        ),
    );
}

/// ABRT and TRAP ignored, trapped (the signal sent from another thread,
/// which may be the one the kernel runs the handler on) and put back,
/// with what a new program gets in each state.
const ABRT_AND_TRAP: &str = r#"
    %w[ABRT TRAP].each do |sig|
      try(sig)
      p trap(sig, "IGNORE")
      Process.kill(sig, $$)
      sleep 0.01
      try(sig)
      got = []
      p trap(sig) { got << _1 }
      Thread.new { Process.kill(sig, $$) }.join
      sleep 0.001 while got.empty?
      p got == [Signal.list[sig]]
      try(sig)
      p trap(sig, "DEFAULT").class
      p trap(sig, "SYSTEM_DEFAULT")
      Process.wait fork { Process.kill(sig, $$); sleep 5 }
      p $?.termsig == Signal.list[sig]
    end
    p trap("IOT", "DEFAULT")
"#;

#[test]
fn sigabrt_and_sigtrap_can_be_trapped() {
    compare(&format!("{CHILDREN}{ABRT_AND_TRAP}"));
}

#[test]
fn a_sigabrt_ignored_at_the_start_is_put_back() {
    // An ignored TRAP stays ignored, as any other; ABRT starts from its
    // default all the same, and a first `trap` answers nil for it.
    compare_ignoring(Some("ABRT TRAP"), &format!("{CHILDREN}{ABRT_AND_TRAP}"));
}

#[test]
fn trap_refuses_the_signals_of_faults_and_the_uncatchable_ones() {
    // The reserved ones by name, before the command is looked at; KILL
    // and STOP as the `sigaction(2)` failure, after it.
    compare(
        r#"
        try = ->(&f) { begin; p f.(); rescue Exception => e; p [e.class, e.message]; end }
        %w[SEGV BUS ILL FPE VTALRM KILL STOP].each do |sig|
          try.() { trap(sig) {} }
          try.() { trap(sig, "DEFAULT") }
          try.() { trap(sig, "SYSTEM_DEFAULT") }
          try.() { trap(sig, "IGNORE") }
          try.() { trap(sig, nil) }
          try.() { trap(sig) }
          try.() { trap(Signal.list[sig], proc {}) }
        end
        "#,
    );
}
