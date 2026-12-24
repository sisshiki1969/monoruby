use crate::tests::*;

// #2154: the env Hash's pairs were copied into a Rust `Vec` before
// `#to_str` ran on them, and a Hash that `#to_hash` made was held by
// nothing at all.
#[test]
fn spawn_env_hash_is_walked_in_place() {
    run_test_once(
        r##"
            class SpEnvVal
              def initialize(s = "v", &blk) = (@s, @blk = s, blk)
              def to_str
                @blk&.call
                GC.start
                $sp_junk = Array.new(20000) { {zz1: 1, zz2: 2, zz3: 3} }
                @s
              end
            end
            class SpEnv
              def to_hash = {"SP_A" => SpEnvVal.new, "SP_B" => "b" * 3, "SP_C" => "c" * 3}
            end
            res = []
            res << 5.times.map { system(SpEnv.new, "test $SP_A.$SP_B.$SP_C = v.bbb.ccc") }.uniq
            out = ->(env) { IO.popen([env, "sh", "-c", "echo $SP_A.$SP_B.$SP_C"], &:read).chomp }
            res << 3.times.map { out.(SpEnv.new) }.uniq
            # A pair a `#to_str` deletes is not exported, and one it
            # replaces is exported as replaced.
            res << 3.times.map {
              h = {"SP_A" => nil, "SP_B" => "b" * 3, "SP_C" => "c" * 3}
              h["SP_A"] = SpEnvVal.new("a") { h.delete("SP_C") }
              [out.(h), h.keys]
            }.uniq
            res << 3.times.map {
              h = {"SP_A" => nil, "SP_B" => "b" * 3}
              h["SP_A"] = SpEnvVal.new("a") { h["SP_B"] = "B" * 2 }
              out.(h)
            }.uniq
            res << 3.times.map {
              h = {SpEnvVal.new("SP_A") => "ka", "SP_B" => SpEnvVal.new("vb")}
              out.(h)
            }.uniq
            res
            "##,
    );
}

#[test]
fn spawn_env_hash() {
    // Leading env Hash sets/unsets child variables; values coerce
    // via #to_str; nil unsets.
    run_test_once(
        r#"
            r, w = IO.pipe
            Process.wait Process.spawn({"SPAWN_T1" => "v1"}, "echo $SPAWN_T1", out: w)
            w.close
            r.read
            "#,
    );
    run_test_once(
        r#"
            ENV["SPAWN_T2"] = "parent"
            r, w = IO.pipe
            Process.wait Process.spawn({"SPAWN_T2" => nil}, "echo [$SPAWN_T2]", out: w)
            w.close
            ENV.delete("SPAWN_T2")
            r.read
            "#,
    );
}

#[test]
fn spawn_env_hash_bytes() {
    // Names and values of the env Hash are bytes, not text (#2135):
    // they reach the child as they are, and a `PATH` given there is
    // the one the program is looked up along.
    run_test_once(
        r#"
            a = IO.popen({"SPAWN_B1" => "b\xFF"}, "printenv SPAWN_B1", &:read).bytes
            b = IO.popen({"SPAWN_B\xFE".b => "1"}, "env", &:read).b.lines.select { |l| l.start_with?("SPAWN_B\xFE=".b) }.map(&:bytes)
            c = IO.popen({"SPAWN_B2" => "\xC6\xFC".dup.force_encoding("EUC-JP")}, "printenv SPAWN_B2", &:read).bytes
            [a, b, c]
            "#,
    );
    run_test_once(
        r#"
            ok = system({"PATH" => "/nonexistent-dir::/bin:/usr/bin"}, "true")
            missing = system({"PATH" => "/nonexistent-dir"}, "true")
            [ok, missing]
            "#,
    );
    run_test_error(r#"Process.spawn({"A=\xFF" => "v"}, "echo")"#);
}

#[test]
fn spawn_env_validation() {
    // '=' or NUL in a key, NUL in a value: ArgumentError before any fork.
    run_test_error(r#"Process.spawn({"A=" => "v"}, "echo")"#);
    run_test_error(r#"Process.spawn({"\0" => "v"}, "echo")"#);
    run_test_error(r#"Process.spawn({"A" => "\0"}, "echo")"#);
}

/// CRuby's `rb_exec_fillarg`, case by case. The words here that are
    /// programs on some systems (`read`, `wait` and `umask` are, on
    /// macOS) are why this is checked on the function and not by running
    /// them.
    #[test]
    #[rustfmt::skip]
    fn command_string_shell_rule() {
        let shell: &[&str] = &[
            // metacharacters, `#` among them
            "echo *", "a?", "{a}", "a[1]", "a<b", "a>b", "(a)", "~", "a&", "a|b", "a\\b", "$a",
            "a;b", "'a'", "`a`", "\"a\"", "a\nb", "true # x", "a#b",
            // an assignment in front of the command name
            "FOO=1 true", "FOO=1", " \tFOO=1 true", "A=b/true",
            // reserved words and special built-ins, as the first word
            "exit", "exit 4", " exit\t4", ":", ".", "!", "exec true", "set -e", "for", "in",
            "continue", "readonly",
        ];
        let direct: &[&str] = &[
            "", " ", "true", "true a b", "\ttrue", "true A=1", "a/b=c", "/bin/true A=1",
            // not on CRuby's list
            "read", "wait", "umask", "cd", "exitx", "exi", "/bin/exit", "./exit",
            // only the first word is looked at, and only spaces and tabs
            // end it
            "true exit", "true\u{3000}exit", "exit\u{3000}4", "exit\r", "echo %",
        ];
        for cmd in shell {
            assert!(super::command_needs_shell(cmd.as_bytes()), "{cmd:?}");
        }
        for cmd in direct {
            assert!(!super::command_needs_shell(cmd.as_bytes()), "{cmd:?}");
        }
    }

#[test]
fn spawn_enoent_sets_127() {
    // A nonexistent command raises Errno::ENOENT *and* leaves $? at
    // exit status 127 (the forked child died on the failed exec).
    run_test_once(
        r#"
            begin
              Process.spawn("no-such-cmd-xyzzy")
              :no_raise
            rescue Errno::ENOENT => e
              [e.message, $?.exitstatus]
            end
            "#,
    );
}

#[test]
fn spawn_redirect_forms() {
    // String / [String, mode] / fd targets, and [:out, :err] fan-out.
    run_test_once(
        r##"
            require "tmpdir"
            res = []
            Dir.mktmpdir do |d|
              Process.wait Process.spawn("echo s1", out: "#{d}/o1")
              res << File.read("#{d}/o1")
              Process.wait Process.spawn("echo s2", out: ["#{d}/o2", "w"])
              res << File.read("#{d}/o2")
              File.open("#{d}/o3", "w") do |f|
                Process.wait Process.spawn("echo s3; echo s4 >&2", [:out, :err] => f)
              end
              res << File.read("#{d}/o3")
              File.open("#{d}/o4", "w") do |f|
                Process.wait Process.spawn("echo s5 >&2", :out => f, :err => [:child, :out])
              end
              res << File.read("#{d}/o4")
            end
            res
            "##,
    );
}

#[test]
fn spawn_pgroup_and_umask() {
    run_test_once(
        r#"
            r, w = IO.pipe
            Process.wait Process.spawn("ps -o pgid= -p $$", pgroup: true, out: w)
            w.close
            (r.read.strip.to_i != Process.getpgrp)
            "#,
    );
    run_test_once(
        r#"
            r, w = IO.pipe
            Process.wait Process.spawn("sh -c umask", umask: 0146, out: w)
            w.close
            r.read.strip
            "#,
    );
}

#[test]
fn spawn_chdir() {
    run_test_once(
        r#"
            r, w = IO.pipe
            Process.wait Process.spawn("pwd", chdir: "/", out: w)
            w.close
            r.read
            "#,
    );
    run_test_error(r#"Process.spawn("echo", chdir: "no-such-dir-xyzzy")"#);
}

#[test]
fn spawn_command_array_argv0() {
    run_test_once(
        r#"
            r, w = IO.pipe
            Process.wait Process.spawn(["/bin/sh", "custom_argv0"], "-c", "echo $0", out: w)
            w.close
            r.read
            "#,
    );
    run_test_error(r#"Process.spawn([])"#);
    run_test_error(r#"Process.spawn(["only-one"])"#);
}

#[test]
fn spawn_option_validation() {
    run_test_error(r#"Process.spawn("echo", pgroup: -1)"#);
    run_test_error(r#"Process.spawn("echo", pgroup: :sym)"#);
    run_test_error(r#"Process.spawn("echo", nope_option: 1)"#);
    run_test_error(r#"Process.spawn("echo", "strkey" => 1)"#);
    run_test_error(r#"Process.spawn("echo", close_others: 1)"#);
    run_test_error(r#"Process.spawn({})"#);
    run_test_error(r#"Process.spawn({}, {})"#);
}

#[test]
fn spawn_child_side_failures() {
    // A redirect file is opened in the parent and a failure names its
    // path; a call that fails in the child comes back through the
    // status pipe and is named by the call (#1862).
    run_test_once(
        r#"
            [
              -> { Process.wait Process.spawn("true", err: 1_000_000) },
              -> { Process.wait Process.spawn("true", err: "/nonexistent-dir-xyzzy/x") },
              -> { Process.wait Process.spawn("true", in: "/nonexistent-dir-xyzzy/x") },
              -> { Process.wait Process.spawn("true", out: "/") },
              -> { Process.wait Process.spawn("true", pgroup: 999999) },
              -> { Process.wait Process.spawn("true", chdir: "/nonexistent-dir-xyzzy") },
              -> { Process.wait Process.spawn("true", 1_000_000 => :close) },
              -> { Process.wait Process.spawn("true", 1_000_000 => 1_000_000) },
              -> { IO.popen(["true"], err: 1_000_000) {} },
              -> { IO.popen(["true"], err: "/nonexistent-dir-xyzzy/x") {} },
              -> { system("true", err: "/nonexistent-dir-xyzzy/x") },
              -> { system("true", err: 1_000_000) },
            ].map do |f|
              r = f.call
              [:ok, r]
            rescue SystemCallError => e
              [e.class, e.message]
            end
            "#,
    );
}

#[test]
fn spawn_redirects_checked_in_the_parent() {
    // CRuby's `check_exec_fds`, before anything forks.
    run_test_once(
        r#"
            [
              -> { Process.spawn("true", err: [:child, 99]) },
              -> { Process.spawn("true", err: [:child, :out]) },
              -> { Process.spawn("true", 3 => [:child, 4], 4 => [:child, 3]) },
              -> { Process.spawn("true", 2 => :close, err: File::NULL) },
              -> { Process.spawn("true", [:out, 1] => File::NULL) },
              -> { system("true", err: [:child, 99]) },
            ].map do |f|
              f.call
              :no_error
            rescue ArgumentError => e
              e.message
            end
            "#,
    );
}

#[test]
fn spawn_redirect_order() {
    in_own_process(|| {
        // The dup2s run before the `[:child, fd]`s whatever the option
        // order, a swap goes through a spare fd, a chain of
        // `[:child, fd]` resolves to its end, and a redirect path is
        // relative to the parent's directory, not `chdir:`'s.
        run_test_once(
            r##"
            require "tmpdir"
            Dir.mktmpdir do |d|
              res = []
              Process.wait Process.spawn("echo e >&2", err: [:child, :out], out: "#{d}/a")
              res << File.read("#{d}/a")
              r, w = IO.pipe
              Process.wait Process.spawn("echo o; echo e >&2", out: w, err: :out)
              Process.wait Process.spawn("echo o3 >&3; echo o4 >&4", 3 => w, 4 => 3)
              Process.wait Process.spawn("echo c >&5", 4 => w, 3 => [:child, 4], 5 => [:child, 3])
              w.close
              res << r.read
              Dir.chdir(d) { Process.wait Process.spawn("pwd", chdir: "/", out: "rel") }
              res << File.read("#{d}/rel")
              Process.wait Process.spawn("sh", "-c", "echo $FOO", unsetenv_others: true, out: "#{d}/env")
              res << File.read("#{d}/env")
            end
            "##,
        );
    });
}

#[test]
fn spawn_err_close_and_fd_self() {
    // :err => :close: the child's stderr writes fail (fd closed at
    // exec); sh reports the failed redirect and carries on.
    run_test_once(
        r#"
            r, w = IO.pipe
            pid = Process.spawn("echo out; echo x >&2 || echo rescued", :out => w, :err => :close)
            w.close
            Process.wait(pid)
            r.read
            "#,
    );
    // Integer fd key: dup2 the IO onto a chosen child descriptor.
    // (The `fd => fd` self-redirect form is covered by ruby/spec —
    // "redirects non-default file descriptor to itself" — where fd
    // numbering is stable; under the parallel cargo-test harness fd
    // numbers race between threads.)
    run_test_once(
        r##"
            require "tmpdir"
            Dir.mktmpdir do |d|
              File.open("#{d}/o", "w") do |f|
                pid = Process.spawn("echo bang >&7", 7 => f)
                Process.wait(pid)
              end
              File.read("#{d}/o")
            end
            "##,
    );
}

#[test]
fn exec_applies_child_setup_in_process() {
    // Run a full option set through `do_exec`'s child_exec in a
    // forked child whose exec FAILS: pgroup/umask/chdir/redirects all
    // apply in-process (recorded by coverage, verified via Dir.pwd),
    // then the ENOENT surfaces as an in-process raise. The child
    // exits normally so its profile is flushed.
    run_test_once(
        r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              res = nil
              begin
                Process.exec(
                  {"EXEC_T" => "1"},
                  "definitely-no-such-cmd-xyzzy",
                  out: "/dev/null",
                  err: [:child, :out],
                  umask: 0,
                  pgroup: 0,
                  chdir: "/",
                )
              rescue Errno::ENOENT
                res = [Dir.pwd, File.umask, Process.getpgrp == Process.pid]
              end
              w.write(res.inspect)
              w.close
              exit
            end
            w.close
            res = r.read
            Process.wait(pid)
            res
            "#,
    );
}

#[test]
fn spawn_redirect_parse_forms() {
    // Exercise the remaining redirect-value shapes; each spawns
    // `true` (cheap) or validates without forking.
    run_test_once(
        r##"
            require "tmpdir"
            res = []
            Dir.mktmpdir do |d|
              # [path, mode-string], [path, flags-Integer, perm]
              Process.wait Process.spawn("echo b", out: ["#{d}/r1", "a"])
              Process.wait Process.spawn("echo c", out: ["#{d}/r2", File::WRONLY | File::CREAT, 0o600])
              res << File.read("#{d}/r1")
              res << File.read("#{d}/r2")
              # :in from a file: bare-String value and mode-less Array
              # value (the latter defaults to read-only, CRuby-style)
              File.write("#{d}/in", "stdin-data")
              rr, ww = IO.pipe
              Process.wait Process.spawn("cat", in: "#{d}/in", out: ww)
              ww.close
              res << rr.read
              rr2, ww2 = IO.pipe
              Process.wait Process.spawn("cat", in: ["#{d}/in"], out: ww2)
              ww2.close
              res << rr2.read
              # IO value on :in + Integer fd value + symbol target
              File.open("#{d}/in") do |f|
                r2, w2 = IO.pipe
                Process.wait Process.spawn("cat", in: f, out: w2.fileno, err: :out)
                w2.close
                res << r2.read
              end
              # #to_io object as redirect value
              wrapper = Object.new
              File.open("#{d}/r3", "w") do |f|
                wrapper.define_singleton_method(:to_io) { f }
                Process.wait Process.spawn("echo via-to-io", out: wrapper)
              end
              res << File.read("#{d}/r3")
              # IO object as redirect KEY
              File.open("#{d}/r4", "w") do |f|
                Process.wait Process.spawn("echo io-key >&#{f.fileno}", f => f.fileno)
                # (fd => fd form is covered by ruby/spec)
              end
            end
            res
            "##,
    );
    run_test_error(r#"Process.spawn("true", out: :bogus_target)"#);
    run_test_error(r#"Process.spawn("true", out: Object.new)"#);
    run_test_error(r#"Process.spawn("true", [:out, :bogus] => "/dev/null")"#);
    run_test_error(r#"Process.spawn("true", out: [:child, :bogus])"#);
}

#[test]
fn spawn_enoexec_sh_fallback_and_coercions() {
    // A +x script without a shebang: execve fails ENOEXEC and the
    // child retries through /bin/sh, like execvp.
    run_test_once(
        r##"
            require "tmpdir"
            Dir.mktmpdir do |d|
              path = "#{d}/script"
              File.write(path, "echo no-shebang
")
              File.chmod(0o755, path)
              r, w = IO.pipe
              Process.wait Process.spawn(path, out: w)
              w.close
              r.read
            end
            "##,
    );
    // env via #to_hash, command array via #to_ary (with extra argv).
    run_test_once(
        r#"
            env = Object.new
            def env.to_hash = {"VIA_TO_HASH" => "yes"}
            cmd = Object.new
            def cmd.to_ary = ["/bin/sh", "shname"]
            r, w = IO.pipe
            Process.wait Process.spawn(env, cmd, "-c", "echo $VIA_TO_HASH-$0", out: w)
            w.close
            r.read
            "#,
    );
}

#[test]
fn spawn_close_others_and_env_paths() {
    run_test_once(
        r#"
            # close_others: true still keeps the redirected fds.
            r, w = IO.pipe
            Process.wait Process.spawn("echo kept", out: w, close_others: true)
            w.close
            r.read
            "#,
    );
    run_test_once(
        r#"
            # unsetenv_others with an env hash keeps only the given vars
            # (PATH-less exec still works via the absolute-path shell).
            r, w = IO.pipe
            Process.wait Process.spawn({"KEEP" => "yes"}, "echo [$KEEP][$HOME]", unsetenv_others: true, out: w)
            w.close
            r.read
            "#,
    );
    // env-key/value #to_str coercion.
    run_test_once(
        r#"
            k = Object.new
            def k.to_str = "COERCED"
            v = Object.new
            def v.to_str = "val"
            r, w = IO.pipe
            Process.wait Process.spawn({k => v}, "echo $COERCED", out: w)
            w.close
            r.read
            "#,
    );
}

#[test]
fn exec_validation_before_replacement() {
    // All option validation must complete before the process would be
    // replaced (these must raise in-process, not exec).
    run_test_error(r#"Process.exec("true", unsetenv_others: 1)"#);
    run_test_error(r#"Process.exec("ls\0")"#);
    run_test_error(r#"Process.exec("echo", pgroup: -1)"#);
    // Errno classification happens without replacing the caller.
    run_test_error(r#"Process.exec("no-such-cmd-xyzzy")"#);
    run_test_error(r#"Process.exec("./")"#);
}

#[test]
fn spawn_umask_range() {
    run_test_once(
        r##"
            [Float::NAN, Float::INFINITY, 2**32, 2**64 - 1, 2**64, -2**63 - 1, -2**31 - 1].map do |m|
              begin
                Process.spawn("should_raise_before_and_not_run", umask: m)
              rescue RangeError => e
                [e.class, e.message]
              end
            end
            "##,
    );
}
