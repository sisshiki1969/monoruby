//! What a signal is while the program has not trapped it, what `trap`
//! answers for that state, which signals it takes at all (#3325), and
//! what `system` makes of a child the kernel reaped itself because
//! `SIGCHLD` is ignored (#3315). Each script runs
//! in a process of its own, on monoruby and on CRuby, and must print the
//! same.

use std::os::unix::process::CommandExt;
use std::process::Command;

/// Keeps the calling process and everything it starts from dumping
/// core, whatever `kernel.core_pattern` is.
///
/// Programs here die of signals that dump core (SYS, ABRT, TRAP), and
/// monoruby reserves some 70 GB of address space, which the kernel
/// streams out as zeros when the pattern is a pipe: a CI runner whose
/// handler wrote that to disk ran out of space after a few of them. On
/// Linux a soft limit of 1 stops the dump for a pipe (the kernel's
/// special case) and for a file (smaller than a page) alike, where 0
/// stops it for a file only.
fn no_core_dumps() {
    // SAFETY: `getrlimit(2)` / `setrlimit(2)` on a local struct; both
    // are async-signal-safe, as `pre_exec` needs.
    unsafe {
        let mut limit: libc::rlimit = std::mem::zeroed();
        if libc::getrlimit(libc::RLIMIT_CORE, &mut limit) == 0 {
            limit.rlim_cur = if cfg!(target_os = "linux") {
                limit.rlim_max.min(1)
            } else {
                0
            };
            libc::setrlimit(libc::RLIMIT_CORE, &limit);
        }
    }
}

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
    // SAFETY: only async-signal-safe calls between fork and exec.
    unsafe {
        cmd.pre_exec(|| {
            no_core_dumps();
            Ok(())
        });
    }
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
    // Two reports of a script that does not parse would compare equal.
    assert!(
        !expected.1.contains("syntax error"),
        "the script itself is wrong: {}",
        expected.1
    );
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

// A String command that is not one of the reserved words is Ruby
// source, evaluated each time the signal arrives; "EXIT" makes the
// signal end the process (#3329).

#[test]
fn trap_takes_a_string_of_ruby_source() {
    compare(
        r#"
        $stdout.sync = true
        def reload = $got = [:reload, self]
        def deliver(sig = "USR1")
          $got = nil
          Process.kill(sig, $$)
          sleep 0.001 until $got
          p $got
        end
        s = +"$got = [self, Thread.current == Thread.main]"
        p trap("USR1", s)
        deliver
        Thread.new { Process.kill("USR1", $$) }.join
        deliver
        # The same String comes back, and it is read at each signal.
        s.replace("reload")
        deliver
        p trap("USR1", "$got = 1").equal?(s)
        deliver
        # A Symbol is its name, and what converts by `to_str` is taken
        # for a String too.
        p trap("USR1", :"$got = 2")
        deliver
        o = Object.new
        def o.to_str = "$got = 3"
        old = trap("USR1", o)
        p old, old.frozen?
        deliver
        p trap("USR1", "DEFAULT")
        o = Object.new
        def o.to_str = 3
        p((trap("USR1", o) rescue [$!.class, $!.message]))
        # The words are compared exactly.
        ["Exit", " EXIT", "exit ", "ignore", "IGNORE ", "default", "SIG_IGN\n"].each do |word|
          p trap("USR2", word)
        end
        p trap("USR2", "DEFAULT")
        "#,
    );
}

#[test]
fn what_a_trap_command_raises_goes_to_the_main_thread() {
    compare(
        r#"
        $stdout.sync = true
        def deliver
          Process.kill("USR1", $$)
          sleep 5
          :nothing
        end
        trap("USR1", "raise IOError, 'boom'")
        p((deliver rescue [$!.class, $!.message]))
        t = Thread.new { Process.kill("USR1", $$); sleep 0.1; :thread }
        p(begin; sleep 5; :nothing; rescue IOError; [$!.class, $!.message]; end)
        p t.value
        trap("USR1", "syntax error here (")
        p(begin; deliver; rescue SyntaxError; $!.class; end)
        trap("USR1", "throw :out, :thrown")
        p catch(:out) { deliver }
        trap("USR1", "no_such_method_here")
        p((deliver rescue [$!.class, $!.name, $!.receiver]))
        trap("USR1", "exit 7")
        at_exit { puts "at_exit" }
        deliver
        "#,
    );
}

#[test]
fn the_exit_command_ends_the_process_as_exit_does() {
    compare(
        r#"
        $stdout.sync = true
        p trap("USR1", "EXIT")
        p trap("USR1", :EXIT)
        p trap("USR1", "EXIT")
        at_exit { puts "at_exit" }
        begin
          Process.kill("USR1", $$)
          sleep 5
          puts "not reached"
        rescue SystemExit => e
          p [e.class, e.message, e.status, e.success?]
        end
        # From another thread: it is the main thread that exits.
        t = Thread.new { Process.kill("USR1", $$); sleep 0.1; :thread }
        p(begin; sleep 5; :nothing; rescue SystemExit; [$!.class, Thread.current == Thread.main]; end)
        p t.value
        # In a child, with nothing to rescue it.
        pid = fork do
          at_exit { puts "the child's at_exit" }
          begin
            Process.kill("USR1", $$)
            sleep 5
          ensure
            puts "ensure"
          end
          puts "not reached"
        end
        Process.wait(pid)
        p [$?.exitstatus, $?.signaled?]
        p trap("USR1", "DEFAULT")
        # KILL and STOP read the command and then fail, as with any other.
        p((trap("KILL", "EXIT") rescue $!.class))
        p((trap("STOP", "puts 1") rescue $!.class))
        begin
          Process.kill("USR1", $$)
          sleep 5
        rescue SignalException => e
          p [e.class, e.message]
        end
        trap("TERM", "EXIT")
        Process.kill("TERM", $$)
        sleep 5
        puts "not reached"
        "#,
    );
}

#[test]
fn the_exit_pseudo_signal_takes_a_command_too() {
    // What `trap` answers for it: nothing to tell "DEFAULT" from
    // "IGNORE" by, so nil for both; a command and "EXIT" themselves.
    compare(
        r#"
        p trap("EXIT", "puts 'never'")
        p trap("EXIT", "EXIT")
        p trap("EXIT", "IGNORE")
        p trap("EXIT", "IGNORE")
        p trap("EXIT", "DEFAULT")
        p trap("EXIT", nil)
        p trap(0, "EXIT")
        p trap("EXIT") { }
        p trap("EXIT", "puts 'from the command'; p [self, Thread.current == Thread.main]; exit 3").class
        at_exit { puts "at_exit" }
        "#,
    );
    // "EXIT" for it does nothing.
    compare(r#"trap("EXIT", "EXIT"); at_exit { puts "at_exit" }; exit 4"#);
    // A handler is called with the pseudo-signal's number, before the
    // `at_exit` handlers, and what it raises is not their `$!`.
    compare(
        r#"
        trap("EXIT") { |*args| p args; raise "from the trap" }
        at_exit { p $! }
        "#,
    );
    compare(r#"trap("EXIT", ->(signo) { p signo })"#);
    compare(
        r#"
        trap("EXIT", "raise 'from the command'")
        at_exit { p $! }
        $stderr.reopen(IO::NULL)
        "#,
    );
}
