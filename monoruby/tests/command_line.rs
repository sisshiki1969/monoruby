//! Integration coverage for CRuby-compatible command-line option
//! processing (see `src/main.rs`). Everything here spawns the real
//! binary: option parsing is a process-boundary concern that
//! in-process `run_test` can't reach.

use std::io::Write;
use std::process::{Command, Output, Stdio};

fn monoruby() -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_monoruby"));
    // Isolate from the invoking environment.
    cmd.env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .env_remove("RUBYPATH");
    // None of the switches under test needs a gem, so skip the rubygems
    // boot — it is most of a spawn's startup cost, and this file spawns
    // the binary a few dozen times. It goes in first so a test's own
    // switches still come after it (and can still override it: the
    // `--enable`/`--disable` parsing tests append their own).
    cmd.arg("--disable=gems");
    cmd
}

fn run(cmd: &mut Command) -> Output {
    cmd.output().expect("failed to spawn monoruby")
}

fn run_with_stdin(cmd: &mut Command, input: &str) -> Output {
    let mut child = cmd
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to spawn monoruby");
    child
        .stdin
        .take()
        .unwrap()
        .write_all(input.as_bytes())
        .unwrap();
    child.wait_with_output().expect("wait failed")
}

fn stdout_of(cmd: &mut Command) -> String {
    let out = run(cmd);
    assert!(
        out.status.success(),
        "monoruby exited with {:?}\nstderr: {}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

fn write_temp(name: &str, body: &str) -> std::path::PathBuf {
    let path = std::env::temp_dir().join(name);
    std::fs::write(&path, body).expect("write temp file");
    path
}

#[test]
fn version_switches() {
    // `-v` alone prints the version banner and exits without reading
    // stdin or a script.
    let out = stdout_of(monoruby().arg("-v"));
    assert!(out.starts_with("monoruby "), "banner: {out}");
    // `--version` prints the banner even when a program is given.
    let out = stdout_of(monoruby().args(["--version", "-e", "puts :not_run"]));
    assert!(out.starts_with("monoruby "));
    assert!(!out.contains("not_run"));
    // `-v` with a program prints the banner, then runs it.
    let out = stdout_of(monoruby().args(["-v", "-e", "puts :ran"]));
    assert!(out.starts_with("monoruby "));
    assert!(out.contains("ran"));
    let out = stdout_of(monoruby().arg("--copyright"));
    assert!(out.contains("Copyright"), "copyright: {out}");
    let out = stdout_of(monoruby().arg("-h"));
    assert!(out.contains("Usage: monoruby"));
}

#[test]
fn invalid_option_is_reported() {
    let out = run(monoruby().args(["-Z", "-e", "puts 1"]));
    assert_eq!(out.status.code(), Some(1));
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("invalid option -Z"), "stderr: {err}");
}

#[test]
fn dash_n_loop_and_autosplit() {
    let out = run_with_stdin(monoruby().args(["-n", "-e", "puts $_.upcase"]), "ab\ncd\n");
    assert_eq!(String::from_utf8_lossy(&out.stdout), "AB\nCD\n");

    // -p prints $_ after each iteration; BEGIN runs once.
    let out = run_with_stdin(
        monoruby().args(["-p", "-e", "BEGIN { puts :begin }; $_ = $_.chomp + \"!\\n\""]),
        "x\ny\n",
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "begin\nx!\ny!\n");

    // -a splits into $F; -F sets the pattern; clustered `-naF:`.
    let out = run_with_stdin(monoruby().args(["-naF:", "-e", "puts $F[1]"]), "a:b:c\nd:e:f\n");
    assert_eq!(String::from_utf8_lossy(&out.stdout), "b\ne\n");

    // -l chomps each line and mirrors into $-l / $\.
    let out = run_with_stdin(
        monoruby().args(["-n", "-l", "-e", "puts [$_.end_with?(\"\\n\"), $-l, $\\ == $/].inspect"]),
        "q\n",
    );
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "[false, true, true]\n"
    );
}

#[test]
fn dash_zero_record_separator() {
    let out = run(monoruby().args(["-072", "-e", "puts $/, $-0, $/.frozen?"]));
    assert_eq!(String::from_utf8_lossy(&out.stdout), ":\n:\ntrue\n");
    // -0777 slurps (nil separator); gets reads everything. (`lines`
    // would itself split on the now-nil `$/`, so measure bytes.)
    let out = run_with_stdin(
        monoruby().args(["-0777", "-n", "-e", "puts $_.bytesize"]),
        "a\nb\nc\n",
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "6\n");
}

#[test]
fn kernel_chomp_and_chop() {
    // chomp/chop are only defined under -n / -p.
    let out = run_with_stdin(
        monoruby().args(["-n", "-e", "chomp; print $_, \"|\"; $_ = \"xyz\"; chop; puts $_"]),
        "ab\n",
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "ab|xy\n");
    // Without a loop switch they don't exist at all.
    let out = run(monoruby().args(["-e", "chomp"]));
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("NameError"));
    // chomp with nil $_ (BEGIN runs before the first gets) is a TypeError.
    let out = run_with_stdin(monoruby().args(["-n", "-e", "BEGIN { chomp }"]), "");
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("TypeError"));
}

#[test]
fn dash_s_switch_globals() {
    // `--long-name` keeps one leading dash converted: `$_long_name`
    // (matching CRuby's `--name=blah` → `$_name`).
    let script = write_temp("cli_dash_s.rb", "p [$flag, $_long_name, ARGV]\n");
    let out = stdout_of(monoruby().args([
        "-s",
        script.to_str().unwrap(),
        "-flag",
        "--long-name=v",
        "rest",
    ]));
    assert_eq!(out, "[true, \"v\", [\"rest\"]]\n");
}

#[test]
fn syntax_check() {
    let ok = write_temp("cli_ok.rb", "puts 1\n");
    let out = stdout_of(monoruby().args(["-c", ok.to_str().unwrap()]));
    assert_eq!(out, "Syntax OK\n");
    let out = stdout_of(monoruby().args(["-c", "-e", "puts 1", "-e", "hello world"]));
    assert_eq!(out, "Syntax OK\n");
    let bad = write_temp("cli_bad.rb", "def f(\n");
    let out = run(monoruby().args(["-c", bad.to_str().unwrap()]));
    assert_eq!(out.status.code(), Some(1));
}

#[test]
fn chdir_switch() {
    let out = stdout_of(monoruby().args(["-C", "/tmp", "-e", "print Dir.pwd"]));
    assert!(out.ends_with("tmp"), "pwd: {out}");
    // Attached form, and -X as an alias.
    let out = stdout_of(monoruby().args(["-C/tmp", "-e", "print 1"]));
    assert_eq!(out, "1");
    let out = run(monoruby().args(["-C", "/no/such/dir", "-e", "puts 1"]));
    assert_eq!(out.status.code(), Some(1));
}

#[test]
fn dash_x_shebang_scan() {
    let script = write_temp(
        "cli_embedded.txt",
        "leading garbage\nmore garbage\n#!ruby\nputs :embedded\n",
    );
    let out = stdout_of(monoruby().args(["-x", script.to_str().unwrap()]));
    assert_eq!(out, "embedded\n");
    // Automatic scan when the first line is a non-ruby shebang.
    let script = write_temp(
        "cli_hybrid.sh",
        "#!/bin/sh\n#!ruby\nputs :hybrid\n",
    );
    let out = stdout_of(monoruby().arg(script.to_str().unwrap()));
    assert_eq!(out, "hybrid\n");
    // No #!ruby line under -x is a LoadError.
    let script = write_temp("cli_noruby.txt", "#!/bin/sh\necho no\n");
    let out = run(monoruby().args(["-x", script.to_str().unwrap()]));
    assert_eq!(out.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("no Ruby script found in input")
    );
    // Nor without -x: a script for another interpreter is not run as
    // Ruby (#2332), whether it is a file or comes on stdin.
    let script = write_temp("cli_bash.rb", "#!/usr/bin/env bash\nputs 1\n");
    let out = run(monoruby().arg(script.to_str().unwrap()));
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(String::from_utf8_lossy(&out.stdout), "");
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        format!(
            "{}: no Ruby script found in input (LoadError)\n",
            script.display()
        )
    );
    let out = run_with_stdin(&mut monoruby(), "#!/bin/sh\nputs 1\n");
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        "-: no Ruby script found in input (LoadError)\n"
    );
    // A `-e` script is scanned too (`-x` itself is ignored for one).
    let out = run(monoruby().args(["-e", "#!/bin/sh", "-e", "puts 1"]));
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        "-e: no Ruby script found in input (LoadError)\n"
    );
    let out = stdout_of(monoruby().args(["-e", "#!/bin/sh\n#!ruby\nputs 3"]));
    assert_eq!(out, "3\n");
    let out = stdout_of(monoruby().args(["-x", "-e", "puts 1"]));
    assert_eq!(out, "1\n");
}

#[test]
fn dash_upper_s_path_search() {
    let dir = std::env::temp_dir().join("cli_s_bin");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("launcher_test.rb"), "puts :launched\n").unwrap();
    let out = stdout_of(
        monoruby()
            .env("RUBYPATH", dir.to_str().unwrap())
            .args(["-S", "launcher_test.rb"]),
    );
    assert_eq!(out, "launched\n");
    let out = run(monoruby().args(["-S", "no_such_launcher_xyz"]));
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("LoadError"));
}

#[test]
fn rubyopt_processing() {
    let out = stdout_of(monoruby().env("RUBYOPT", "-w").args(["-e", "p $VERBOSE"]));
    assert_eq!(out, "true\n");
    // Command-line -W0 overrides RUBYOPT.
    let out = stdout_of(
        monoruby()
            .env("RUBYOPT", "-W2")
            .args(["-W0", "-e", "p $VERBOSE"]),
    );
    assert_eq!(out, "nil\n");
    // Forbidden switch in RUBYOPT.
    let out = run(monoruby().env("RUBYOPT", "-p").args(["-e", "puts 1"]));
    assert_eq!(out.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("invalid switch in RUBYOPT: -p")
    );
    // --disable-rubyopt skips processing entirely.
    let out = stdout_of(
        monoruby()
            .env("RUBYOPT", "-w")
            .args(["--disable-rubyopt", "-e", "p $VERBOSE"]),
    );
    assert_eq!(out, "false\n");
}

#[test]
fn rubylib_and_dash_i_load_path() {
    let out = stdout_of(
        monoruby()
            .env("RUBYLIB", "/rubylib/dir")
            .args(["-I", "/dash/i/dir", "-e", "puts $LOAD_PATH[0..1]"]),
    );
    assert_eq!(out, "/dash/i/dir\n/rubylib/dir\n");
}

#[test]
fn warning_switches() {
    let out = stdout_of(monoruby().args(["-W:deprecated", "-e", "p Warning[:deprecated]"]));
    assert_eq!(out, "true\n");
    let out = stdout_of(monoruby().args(["-w", "-W:no-deprecated", "-e", "p Warning[:deprecated]"]));
    assert_eq!(out, "false\n");
    let out = stdout_of(monoruby().args(["-d", "-e", "p [$DEBUG, $-d, $VERBOSE]"]));
    assert_eq!(out, "[true, true, true]\n");
}

#[test]
fn encoding_switches() {
    let out = stdout_of(monoruby().args(["-E", "euc-jp", "-e", "p Encoding.default_external"]));
    assert_eq!(out, "#<Encoding:EUC-JP>\n");
    let out = stdout_of(monoruby().args(["-U", "-e", "p Encoding.default_internal"]));
    assert_eq!(out, "#<Encoding:UTF-8>\n");
    let out = stdout_of(monoruby().args(["-Ke", "-e", "p Encoding.default_external"]));
    assert_eq!(out, "#<Encoding:EUC-JP>\n");
    // -U conflicts with an explicit internal encoding on the command line.
    let out = run(monoruby().args(["-Eascii:ascii", "-U", "-e", "puts 1"]));
    assert_eq!(out.status.code(), Some(1));
    // A third encoding component is rejected.
    let out = run(monoruby().args(["--encoding", "a:b:c", "-e", "puts 1"]));
    assert_eq!(out.status.code(), Some(1));
}

#[test]
fn feature_switches() {
    let out = stdout_of(monoruby().args([
        "--enable-frozen-string-literal",
        "-e",
        "p 'x'.frozen?",
    ]));
    assert_eq!(out, "true\n");
    let out = stdout_of(monoruby().args([
        "--disable=frozen-string-literal",
        "-e",
        "p 'x'.frozen?",
    ]));
    assert_eq!(out, "false\n");
    let out = run(monoruby().args(["--enable=bogus-feature", "-e", "puts 1"]));
    assert!(out.status.success());
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("unknown argument for --enable")
    );
}

/// `--enable-frozen-string-literal` reaches the program's own files
/// (the main script and what it requires), but not monoruby's startup
/// files, which are C in CRuby: no `RbConfig::CONFIG` value comes out
/// frozen, with or without the flag (#2384).
#[test]
fn frozen_string_literal_flag_leaves_startup_files_alone() {
    let lib = write_temp("cli_fsl_lib.rb", "def cli_fsl_lit = 'lib'\n");
    let script = write_temp(
        "cli_fsl_main.rb",
        &format!(
            "require {:?}\n\
             require 'rbconfig'\n\
             p ['main'.frozen?, cli_fsl_lit.frozen?]\n\
             p RbConfig::CONFIG.select {{ |_, v| v.is_a?(String) && v.frozen? }}.keys\n\
             p RbConfig::CONFIG['host_os'].frozen?\n",
            lib.to_str().unwrap()
        ),
    );
    let out = stdout_of(monoruby().args([
        "--enable-frozen-string-literal",
        script.to_str().unwrap(),
    ]));
    assert_eq!(out, "[true, true]\n[]\nfalse\n");
    let out = stdout_of(monoruby().arg(script.to_str().unwrap()));
    assert_eq!(out, "[false, false]\n[]\nfalse\n");
}

/// `--debug-frozen-string-literal`: a chilled-string mutation warning
/// names where the mutation happened and, on a second line, where the
/// literal was created, an Array literal's elements and a `def s.m` on
/// one included, and goes to `Warning.warn` as one `:deprecated` message
/// (#2440, #2441). The expected text is CRuby 4.0.9's.
#[test]
fn debug_frozen_string_literal_names_both_sites() {
    let script = write_temp(
        "cli_debug_fsl.rb",
        r#"a = ["x", "y"]
a[1] << "q"
s = "lit"
s << "z"
t = :sym.to_s
t << "w"
5.times { |i| b = ["p", "q"]; b[0] << "r" if i == 2 }
module Warning
  def self.warn(m, category: nil) = $stdout.print([m, category].inspect, "\n")
end
u = "v"
u << "w"
w = "d"
def w.m; end
"#,
    );
    let path = script.to_str().unwrap();
    let out = run(monoruby().args(["-W:deprecated", "--debug-frozen-string-literal", path]));
    let f = "cli_debug_fsl.rb";
    let stderr = String::from_utf8_lossy(&out.stderr).replace(path, f);
    let stdout = String::from_utf8_lossy(&out.stdout).replace(path, f);
    assert_eq!(
        stderr,
        format!(
            "{f}:2: warning: literal string will be frozen in the future\n\
             {f}:1: info: the string was created here\n\
             {f}:4: warning: literal string will be frozen in the future\n\
             {f}:3: info: the string was created here\n\
             {f}:6: warning: string returned by :sym.to_s will be frozen in the future\n\
             {f}:7: warning: literal string will be frozen in the future\n\
             {f}:7: info: the string was created here\n"
        )
    );
    assert_eq!(
        stdout,
        format!(
            "[\"{f}:12: warning: literal string will be frozen in the future\\n\
             {f}:11: info: the string was created here\\n\", :deprecated]\n\
             [\"{f}:14: warning: literal string will be frozen in the future\\n\
             {f}:13: info: the string was created here\\n\", :deprecated]\n"
        )
    );
}

#[test]
fn backtrace_limit_truncates_report() {
    let script = write_temp(
        "cli_bt.rb",
        "def a; raise 'boom'; end\ndef b; a; end\ndef c; b; end\ndef d; c; end\nd\n",
    );
    let out = run(monoruby().args(["--backtrace-limit=1", script.to_str().unwrap()]));
    assert_eq!(out.status.code(), Some(1));
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("boom (RuntimeError)"), "stderr: {err}");
    assert!(err.contains("levels..."), "stderr: {err}");
    // Exception#full_message honours the limit too.
    let script = write_temp(
        "cli_bt_fm.rb",
        "def a; raise 'boom'; end\ndef b; a; end\ndef c; b; end\ndef d; c; end\n\
         begin; d; rescue => e; puts e.full_message; end\n",
    );
    let out = run(monoruby().args(["--backtrace-limit=1", script.to_str().unwrap()]));
    assert!(out.status.success());
    let text = String::from_utf8_lossy(&out.stdout);
    assert!(text.contains("boom (RuntimeError)"), "stdout: {text}");
    assert!(text.contains("levels..."), "stdout: {text}");
}

#[test]
fn stdin_script_via_dash() {
    let out = run_with_stdin(monoruby().arg("-"), "puts :from_stdin\n");
    assert_eq!(String::from_utf8_lossy(&out.stdout), "from_stdin\n");
}

#[test]
fn double_dash_ends_switches() {
    let out = run_with_stdin(
        monoruby().args(["-e", "p ARGV", "--", "-n", "x"]),
        "",
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "[\"-n\", \"x\"]\n");
}

#[test]
fn gets_honours_record_separator() {
    // Paragraph mode: the first record is "a\nb\n\n" (5 bytes; `lines`
    // would split on the paragraph `$/`, so measure bytes).
    let out = run_with_stdin(
        monoruby().args(["-e", "$/ = \"\"; puts gets.bytesize"]),
        "a\nb\n\n\nc\n",
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "5\n");
    // Custom multi-byte separator.
    let out = run_with_stdin(
        monoruby().args(["-e", "$/ = \"--\"; print gets"]),
        "one--two--",
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "one--");
}

#[test]
fn inplace_edit_with_backup() {
    // `-i.bak`: each ARGV file is rewritten from the script's stdout
    // writes while the original bytes survive under the .bak name.
    let dir = std::env::temp_dir().join(format!("cli_inplace_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let f1 = dir.join("a.txt");
    let f2 = dir.join("b.txt");
    std::fs::write(&f1, "A1\nA2\n").unwrap();
    std::fs::write(&f2, "B1\nB2\n").unwrap();
    let out = run_with_stdin(
        monoruby().args([
            "-i.bak",
            "-e",
            "while line = ARGF.gets do puts line.chomp + '!' end",
            f1.to_str().unwrap(),
            f2.to_str().unwrap(),
        ]),
        "",
    );
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    assert_eq!(std::fs::read_to_string(&f1).unwrap(), "A1!\nA2!\n");
    assert_eq!(std::fs::read_to_string(&f2).unwrap(), "B1!\nB2!\n");
    assert_eq!(
        std::fs::read_to_string(dir.join("a.txt.bak")).unwrap(),
        "A1\nA2\n"
    );
    assert_eq!(
        std::fs::read_to_string(dir.join("b.txt.bak")).unwrap(),
        "B1\nB2\n"
    );
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn inplace_edit_without_backup() {
    // Bare `-i`: rewritten in place, no backup left behind. Also routes
    // the write family through the redirected $stdout while the walk is
    // on (after it, CRuby's `ARGF.write` raises: the last file is closed).
    let dir = std::env::temp_dir().join(format!("cli_inplace_nb_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let f1 = dir.join("c.txt");
    std::fs::write(&f1, "x1\nx2\n").unwrap();
    let out = run_with_stdin(
        monoruby().args([
            "-i",
            "-e",
            "while line = ARGF.gets do ARGF.print line.chomp.upcase; ARGF.write ARGF.puts; end",
            f1.to_str().unwrap(),
        ]),
        "",
    );
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    assert_eq!(std::fs::read_to_string(&f1).unwrap(), "X1\nX2\n");
    assert!(!dir.join("c.txt.bak").exists());
    std::fs::remove_dir_all(&dir).ok();
}

#[test]
fn argf_filename_global_tracks_walk() {
    // `$FILENAME` follows the file `Kernel#gets` is reading. Once the
    // walk is over the last file is closed, and ARGF's write family,
    // which writes to the current file, raises as CRuby's does.
    let dir = std::env::temp_dir().join(format!("cli_filename_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let f1 = dir.join("n1.txt");
    let f2 = dir.join("n2.txt");
    std::fs::write(&f1, "1\n").unwrap();
    std::fs::write(&f2, "2\n").unwrap();
    let out = run_with_stdin(
        monoruby().args([
            "-e",
            "names = []; while gets; names << File.basename($FILENAME); end; \
             print names.join(','); \
             print((ARGF.printf(\"%s\", 1) rescue \" #{$!.class}: #{$!.message}\"))",
            f1.to_str().unwrap(),
            f2.to_str().unwrap(),
        ]),
        "",
    );
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "n1.txt,n2.txt IOError: closed stream"
    );
    std::fs::remove_dir_all(&dir).ok();
}

/// ARGF's write family (#2175) writes to the *current file*, not to
/// `$stdout`: nothing to write to before the walk starts, a file opened
/// for reading while it is on, a closed one after it.
#[test]
fn argf_write_family_writes_to_the_current_file() {
    let dir = std::env::temp_dir().join(format!("cli_argf_write_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let f1 = dir.join("d.txt");
    std::fs::write(&f1, "y1\n").unwrap();
    let out = run_with_stdin(
        monoruby().args([
            "-e",
            "p((ARGF.putc(\"a\") rescue $!)); p((ARGF.printf(\"a\") rescue $!)); \
             p((ARGF.print(\"a\") rescue $!)); p((ARGF.puts(\"a\") rescue $!)); \
             p ARGF.respond_to?(:putc); \
             ARGF.gets; p((ARGF.write(\"a\") rescue $!)); \
             ARGF.read; p((ARGF.write(\"a\") rescue $!)); \
             (ARGF.close rescue p $!); p((ARGF.write(\"a\") rescue $!))",
            f1.to_str().unwrap(),
        ]),
        "",
    );
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "#<IOError: not opened for writing>\n\
         #<IOError: not opened for writing>\n\
         #<IOError: not opened for writing>\n\
         #<IOError: not opened for writing>\n\
         true\n\
         #<IOError: not opened for writing>\n\
         #<IOError: closed stream>\n\
         #<IOError: closed stream>\n"
    );
    // The same over stdin, which is never closed by the walk.
    let out = run_with_stdin(
        monoruby().args([
            "-e",
            "ARGF.gets; p((ARGF.write(\"a\") rescue $!)); p ARGF.read; \
             p((ARGF.write(\"a\") rescue $!))",
        ]),
        "zz\n",
    );
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "#<IOError: not opened for writing>\n\"\"\n#<IOError: not opened for writing>\n"
    );
    // Uncaught, it ends the program.
    let out = run_with_stdin(monoruby().args(["-e", "ARGF.puts 'x'"]), "");
    assert!(!out.status.success());
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(
        err.contains("not opened for writing (IOError)"),
        "stderr: {err}"
    );
    std::fs::remove_dir_all(&dir).ok();
}

/// Under `-i` the file being edited is where ARGF writes (#2175), whatever
/// `$stdout` has been set to since; and before the first read there is no
/// such file yet.
#[test]
fn inplace_argf_writes_to_the_edited_file() {
    let dir = std::env::temp_dir().join(format!("cli_inplace_argf_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let f1 = dir.join("c.txt");
    let f2 = dir.join("d.txt");
    std::fs::write(&f1, "x1\nx2\n").unwrap();
    std::fs::write(&f2, "y1\n").unwrap();
    let out = run_with_stdin(
        monoruby().args([
            "-i.bak",
            "-e",
            "o = nil; \
             while l = ARGF.gets do \
               o ||= $stdout; $stdout = STDOUT; \
               ARGF.write l.upcase; ARGF.printf(\"%s!\", l.chomp); ARGF.putc ?\\n; \
               ARGF.puts 1, 2; ARGF.putc 65; \
             end; \
             p o.closed?",
            f1.to_str().unwrap(),
            f2.to_str().unwrap(),
        ]),
        "",
    );
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout), "false\n");
    assert_eq!(
        std::fs::read_to_string(&f1).unwrap(),
        "X1\nx1!\n1\n2\nAX2\nx2!\n1\n2\nA"
    );
    assert_eq!(std::fs::read_to_string(&f2).unwrap(), "Y1\ny1!\n1\n2\nA");
    assert_eq!(
        std::fs::read_to_string(dir.join("c.txt.bak")).unwrap(),
        "x1\nx2\n"
    );

    std::fs::write(&f1, "x1\nx2\n").unwrap();
    let out = run_with_stdin(
        monoruby().args(["-i", "-e", "ARGF.puts 'x'", f1.to_str().unwrap()]),
        "",
    );
    assert!(!out.status.success());
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(
        err.contains("not opened for writing (IOError)"),
        "stderr: {err}"
    );
    assert_eq!(std::fs::read_to_string(&f1).unwrap(), "x1\nx2\n");
    std::fs::remove_dir_all(&dir).ok();
}

/// The uncaught-exception report names the class by its full path, as
/// `full_message` does — `(MessagePack::UnpackError)`, not
/// `(UnpackError)` — for a class defined lexically and for one assigned
/// to a constant.
#[test]
fn uncaught_exception_names_the_class_in_full() {
    let out = run(monoruby().args([
        "-e",
        "module M; class E < StandardError; end; end; M.const_set(:F, Class.new(M::E)); raise M::F, 'boom'",
    ]));
    assert!(!out.status.success());
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("boom (M::F)"), "stderr: {err}");
    let out = run(monoruby().args([
        "-e",
        "module M; class E < StandardError; end; end; raise M::E, 'boom'",
    ]));
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("boom (M::E)"), "stderr: {err}");
}

#[test]
fn stdin_line_in_pieces() {
    // A line of the standard input that arrives in pieces while another
    // thread is alive is not lost (#3042).
    let mut child = monoruby()
        .args([
            "-e",
            "Thread.new { loop { sleep 0.001 } }; p gets, $stdin.gets, $stdin.getc, $stdin.read",
        ])
        .env("LC_ALL", "C.UTF-8")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = child.stdin.take().unwrap();
    for piece in ["ab", "cd", "e\nx", "y", "z\n\u{e9}", "q", "r"] {
        stdin.write_all(piece.as_bytes()).unwrap();
        stdin.flush().unwrap();
        std::thread::sleep(std::time::Duration::from_millis(30));
    }
    drop(stdin);
    let out = child.wait_with_output().unwrap();
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "\"abcde\\n\"\n\"xyz\\n\"\n\"\u{e9}\"\n\"qr\"\n"
    );
}
