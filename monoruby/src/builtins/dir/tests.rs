use crate::tests::*;

#[test]
fn dir_entries_encoding_keyword() {
    // entries/foreach/children accept `encoding:` and tag names with
    // it (default: external encoding); default_internal transcodes.
    run_test_once(
        r##"(d="/tmp/mono_de_#{Process.pid}"; Dir.mkdir(d); File.write("#{d}/a", ""); a=Dir.entries(d, encoding: "euc-jp").map { |e| e.encoding.name }.uniq; b=Dir.children(d, encoding: Encoding::ISO_8859_1).map { |e| e.encoding.name }.uniq; c=Dir.foreach(d, encoding: "iso-8859-1").to_a.map { |e| e.encoding.name }.uniq; names=[]; Dir.foreach(d, encoding: Encoding::ISO_8859_1) { |e| names << e.encoding.name }; e2=Dir.entries(d).map { |x| x.encoding.name }.uniq; File.unlink("#{d}/a"); Dir.rmdir(d); [a,b,c,names.uniq,e2])"##,
    );
}

#[test]
fn dir_entries_us_ascii_binary_fallback() {
    // CRuby's `rb_external_str_with_enc`: a name that is not
    // all-ASCII under a US-ASCII target encoding comes back
    // ASCII-8BIT, not US-ASCII-with-invalid-bytes. Spelled with an
    // explicit `encoding:` so the answer does not ride on the
    // machine's locale.
    run_test_once(
        r##"(d="/tmp/mono_eu_#{Process.pid}"; Dir.mkdir(d); n="ã".dup.force_encoding("binary"); File.write("#{d}/#{n}", ""); File.write("#{d}/a", ""); f=->(enc){ Dir.children(d, encoding: enc).sort_by(&:bytes).map { |s| [s.bytes, s.encoding.name] } }; r=[f.call("US-ASCII"), f.call("UTF-8"), f.call("BINARY"), Dir.entries(d, encoding: "US-ASCII").sort_by(&:bytes).map { |s| s.encoding.name }]; Dir.children(d).each { |c| File.unlink("#{d}/#{c}") }; Dir.rmdir(d); r)"##,
    );
}

#[test]
fn dir_glob_encoding_and_flags_keyword() {
    // Matches inherit the pattern's encoding; the flags: keyword is
    // accepted and preferred over the positional argument.
    run_test_once(
        r##"(d="/tmp/mono_ge_#{Process.pid}"; Dir.mkdir(d); File.write("#{d}/.dot", ""); File.write("#{d}/plain", ""); a=Dir.glob("*", base: d).sort; b=Dir.glob("*", flags: File::FNM_DOTMATCH, base: d).sort; c=Dir.glob("*", :ignored, flags: File::FNM_DOTMATCH, base: d).sort; e2=Dir.glob("pl*".encode(Encoding::EUC_JP), base: d).map { |x| x.encoding.name }; f=Dir["pl*", base: d]; File.unlink("#{d}/.dot"); File.unlink("#{d}/plain"); Dir.rmdir(d); [a,b,c,e2,f])"##,
    );
}

#[test]
fn dir_for_fd_shares_descriptor() {
    in_own_process(|| {
        // Dir.for_fd shares the fd (no dup): closing the original makes
        // the wrapper's close(2) fail with CRuby's closedir EBADF; the
        // wrapper lists the same entries and has a nil path.
        run_test_once(
            r##"(d="/tmp/mono_ff_#{Process.pid}"; Dir.mkdir(d); File.write("#{d}/x", ""); dir=Dir.open(d); a=dir.fileno.is_a?(Integer); dn=Dir.for_fd(dir.fileno); b=dn.to_a.sort; c=dn.path; dir.close; e2=(begin; dn.close; rescue => e; [e.class, e.message]; end); f=(begin; Dir.for_fd("x"); rescue => e; e.class; end); File.unlink("#{d}/x"); Dir.rmdir(d); [a,b,c,e2,f])"##,
        );
    });
}

#[test]
fn dir_pwd_filesystem_encoding() {
    in_own_process(|| {
        // `rb_dir_getwd`: the cwd carries the filesystem encoding, with
        // a US-ASCII one turned into ASCII-8BIT; the association is
        // plain, so bytes that are invalid in a UTF-8 filesystem
        // encoding come back UTF-8 and invalid, not BINARY. Phrased
        // against `Encoding.find("filesystem")` so the answer is the
        // same whatever locale the test host runs under.
        //
        // The second half needs a directory whose name is *not* valid
        // UTF-8, which APFS refuses outright (`EILSEQ @ dir_s_mkdir`),
        // so it is skipped where the mkdir fails — both runtimes take
        // the same branch on the same host. That makes the result
        // platform-dependent, hence a live CRuby rather than the oracle.
        run_test_once_live(
            r##"(d="/tmp/mono_pwde_#{Process.pid}"; Dir.mkdir(d); fs=Encoding.find("filesystem"); want=(fs == Encoding::US_ASCII ? Encoding::BINARY : fs); r=[Dir.pwd.encoding == want, Dir.getwd.encoding == want]; orig=Encoding.default_external; Encoding.default_external=Encoding::US_ASCII; r << Dir.pwd.encoding.name; Encoding.default_external=Encoding::UTF_8; r << Dir.pwd.encoding.name; Encoding.default_external=orig; sub="#{d}/" + "\xFF\xFE".dup.force_encoding("binary"); made=(begin; Dir.mkdir(sub); true; rescue SystemCallError; false; end); if made; r << Dir.chdir(sub) { [Dir.pwd.encoding == want, Dir.pwd.valid_encoding? == (want == Encoding::BINARY)] }; Dir.rmdir(sub); else; r << :no_invalid_utf8_names; end; Dir.rmdir(d); r)"##,
        );
    });
}

#[test]
fn dir_pwd_binary_names() {
    in_own_process(|| {
        // mkdir/chdir/pwd round-trip raw non-ASCII bytes; pwd tags the
        // result UTF-8 when it decodes.
        // /tmp resolves through /private on macOS — live CRuby.
        run_test_once_live(
            r##"(base="/tmp/mono_pwd_#{Process.pid}"; Dir.mkdir(base); name="#{base}/あ".dup.force_encoding(Encoding::BINARY); Dir.mkdir(name); r=Dir.chdir(name) { [Dir.pwd.encoding.name, Dir.pwd.force_encoding("binary") == name] }; Dir.rmdir(name); Dir.rmdir(base); r)"##,
        );
    });
}

#[test]
fn dir_chdir_restore_failure() {
    in_own_process(|| {
        // Dir.chdir's block form surfaces the Errno when the original
        // directory vanished inside the block.
        run_test_once(
            r##"(d1="/tmp/mono_cr1_#{Process.pid}"; d2="/tmp/mono_cr2_#{Process.pid}"; Dir.mkdir(d1); Dir.mkdir(d2); r=(begin; Dir.chdir(d1) { Dir.chdir(d2) { Dir.unlink(d1) } }; rescue => e; e.class; end); Dir.rmdir(d2); r)"##,
        );
    });
}

#[test]
fn dir_methods_coverage() {
    // Dir.home(user) via getpwnam (+ ArgumentError for an unknown user),
    // Dir.foreach's no-block Enumerator (size == nil), Dir.fchdir's tagged
    // SystemCallError message, and the trailing `**` glob == `*` behaviour.
    // Dir.home("root") is OS-dependent (/root on Linux, /var/root on
    // macOS): verify against a live CRuby, not the oracle.
    run_test_once_live(
        r##"(a=Dir.home("root"); c=Dir.foreach("/").is_a?(Enumerator); d=Dir.foreach("/").size; e2=(begin; Dir.fchdir(-1); rescue => x; [x.class, x.message]; end); f=(Dir.glob("**").sort==Dir.glob("*").sort); [a,c,d,e2,f])"##,
    );
    // The unknown-user ArgumentError is CRuby's own, OS-independent —
    // oracle-backed, so a live ruby (whose miss lookup can hang for
    // 45 s behind WSL2's nss-systemd) is spawned at most once.
    run_test_once(r##"(begin; Dir.home("no_such_user_zzq"); rescue => e; e.class; end)"##);
}

#[test]
fn exist() {
    run_tests(&[
        r#"Dir.exist?(".")"#,
        r#"Dir.exist?("..")"#,
        r#"Dir.exist?("src")"#,
        r#"Dir.exist?("nonexistent_dir_xyz")"#,
        r#"Dir.exist?("Cargo.toml")"#,
    ]);
}

#[test]
fn glob() {
    run_tests(&[
        r#"Dir.glob("b*")"#,
        r#"Dir.glob("*.rb")"#,
        r#"Dir.glob("Cargo?????")"#,
        r#"Dir.glob("d{a,c}*")"#,
        r#"Dir.glob("/*")"#,
        r#"Dir.glob("././././C*")"#,
        r#"Dir.glob("../../../../*")"#,
        r#"Dir.glob("../*")"#,
        r#"Dir.glob("src/builtins/*.rs")"#,
        r#"Dir["src/builtins/*.rs"]"#,
        r#"Dir.glob("src/**/*.rs").sort"#,
        r#"Dir.glob("/")"#,
        r#"Dir.glob(".")"#,
        r#"Dir.glob("")"#,
        r#"Dir.glob("*", base: "src/builtins")"#,
        // Array of patterns (merged, sorted, deduped — same as CRuby).
        r#"Dir.glob(["b*", "*.toml"])"#,
        r#"Dir["b*", "*.toml"]"#,
        // FNM_DOTMATCH: wildcards match dot-files.
        r#"Dir.glob(".*")"#,
        r#"Dir.glob("*", File::FNM_DOTMATCH)"#,
        // Brace alternation containing `/` — must be expanded before path-splitting.
        r#"Dir.glob("{,*,*/*,*/*/*}.rs").sort"#,
        r#"Dir.glob("src/{lib,builtins}/*.rs")"#,
    ]);
}

/// Tests that do not require CRuby comparison.
#[test]
fn glob_extensions() {
    run_tests(&[
        // sort: false — just verify it runs without error.
        r#"Dir.glob("b*", sort: false).sort"#,
        // block form — verify it does not raise.
        r#"res = []; Dir.glob("b*") { |f| res << f.upcase }; res"#,
        // ** matches zero directories (direct child).
        r#"Dir.glob("src/**/*.rs").include?("src/lib.rs")"#,
        // ** matches multiple levels.
        r#"Dir.glob("src/**/*.rs").include?("src/builtins/dir.rs")"#,
        // Array of patterns.
        r#"Dir.glob(["C*", "*.toml"])"#,
    ]);
}

#[test]
fn glob_argument_validation() {
    run_tests(&[
        // `sort:` must be exactly true or false.
        r#"Dir.glob("*", sort: 0) rescue [$!.class, $!.message]"#,
        r#"Dir.glob("*", sort: nil) rescue [$!.class, $!.message]"#,
        r#"Dir.glob("*", sort: "false") rescue [$!.class, $!.message]"#,
        r#"Dir.glob("*", sort: true).class"#,
        r#"Dir.glob("*", sort: false).class"#,
        // NUL byte in a pattern is rejected.
        r#"Dir.glob("a\0b") rescue [$!.class, $!.message]"#,
        r#"Dir["a\0b"] rescue [$!.class, $!.message]"#,
        r#"Dir.glob(["ok*", "a\0b"]) rescue [$!.class, $!.message]"#,
    ]);
}

#[test]
fn home() {
    // Host-dependent value: verify against a live CRuby, not the oracle.
    run_test_live(r#"Dir.home"#);
}

#[test]
fn home_filesystem_encoding() {
    // `copy_home_path` associates the home directory's raw bytes
    // with the filesystem encoding — plainly, with no ASCII-8BIT
    // fallback, unlike `Dir.pwd`. Phrased against
    // `Encoding.find("filesystem")` so the answer does not depend
    // on the test host's locale.
    run_test_once(
        r##"(fs=Encoding.find("filesystem"); [Dir.home.encoding == fs, Dir.home("root").encoding == fs, File.expand_path("~").encoding == fs, File.expand_path("~/foo").encoding == fs, File.expand_path("foo").encoding == Encoding::UTF_8])"##,
    );
}

#[test]
fn pwd() {
    in_own_process(|| {
        // Host-dependent values (absolute cwd paths): verify against a live
        // CRuby, not the oracle.
        run_test_live(r#"Dir.pwd"#);
        run_test_live(r#"Dir.getwd"#);
        run_test_live(
            r##"
        $x = []
        $x << Dir.getwd
        Dir.chdir("../") do |path|
            $x << path
            $x << Dir.getwd
        end
        $x << Dir.getwd
        $x
        "##,
        );
    });
}

#[test]
fn mkdir() {
    // if the directory exists, CRuby raise Errno::EEXIST.
    run_test_error("Dir.mkdir('/tmp')");
    // mkdir creates a new directory
    run_test(
        r##"
            $x = []
            path = "/tmp/monoruby_test_mkdir_#{Process.pid}"
            Dir.mkdir(path)
            $x << Dir.exist?(path)
            Dir.rmdir(path)
            $x << Dir.exist?(path)
            $x
            "##,
    );
}

#[test]
fn dir_entries() {
    run_test(
        r##"
            Dir.entries(".").sort
            "##,
    );
}

#[test]
fn rmdir_non_directory() {
    // Dir.rmdir on a regular file should raise Errno::ENOTDIR
    run_test_error("Dir.rmdir('Cargo.toml')");
}

#[test]
fn dir_foreach_block() {
    // Returned entries are unordered; sort before compare so the result
    // is stable across implementations.
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_foreach_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              File.write("#{base}/a", "")
              File.write("#{base}/b", "")
              names = []
              Dir.foreach(base) { |n| names << n }
              names.sort
            ensure
              File.unlink("#{base}/a") rescue nil
              File.unlink("#{base}/b") rescue nil
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_children_class_method() {
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_children_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              File.write("#{base}/x", "")
              File.write("#{base}/y", "")
              Dir.children(base).sort
            ensure
              File.unlink("#{base}/x") rescue nil
              File.unlink("#{base}/y") rescue nil
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_each_child_class_method() {
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_eachchild_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              File.write("#{base}/x", "")
              File.write("#{base}/y", "")
              names = []
              Dir.each_child(base) { |n| names << n }
              names.sort
            ensure
              File.unlink("#{base}/x") rescue nil
              File.unlink("#{base}/y") rescue nil
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_each_child_encoding_keyword() {
    // `Dir.each_child` forwards `encoding:` to the names it yields —
    // both the block form and the Enumerator the no-block form
    // returns (the sibling entries/children/foreach already did).
    run_test_once(
        r##"(d="/tmp/mono_ec_#{Process.pid}"; Dir.mkdir(d); File.write("#{d}/a", ""); names=[]; Dir.each_child(d, encoding: "euc-jp") { |e| names << e.encoding.name }; a=Dir.each_child(d, encoding: "utf-8").to_a.map { |e| e.encoding.name }; b=Dir.each_child(d, encoding: Encoding::ISO_8859_1).map { |e| e.encoding.name }; File.unlink("#{d}/a"); Dir.rmdir(d); [names.uniq, a.uniq, b.uniq])"##,
    );
}

#[test]
fn dir_instance_children_take_no_arguments() {
    // The instance forms take no arguments at all: the encoding was
    // fixed when the Dir was opened, so a keyword is an ArgumentError.
    run_test_once(
        r##"(d="/tmp/mono_ic_#{Process.pid}"; Dir.mkdir(d); File.write("#{d}/a", ""); f=->(&blk){ begin; blk.call; rescue => e; [e.class, e.message]; end }; a=f.call { Dir.open(d).children(encoding: "utf-8") }; b=f.call { Dir.open(d).each_child(encoding: "utf-8") { |x| x } }; File.unlink("#{d}/a"); Dir.rmdir(d); [a, b])"##,
    );
}

#[test]
fn dir_instance_basic() {
    // CRuby's Dir#pos returns an opaque seekdir cookie while monoruby
    // uses an Array index, so don't compare pos values directly. Both
    // implementations must move forward on read and reset on rewind, so
    // verify those behaviors instead.
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_inst_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              File.write("#{base}/a", "")
              d = Dir.new(base)
              entries = []
              while (e = d.read) ; entries << e ; end
              d.rewind
              first_after_rewind = d.read
              [entries.sort, [".", "..", "a"].include?(first_after_rewind), d.path == base, d.pos.is_a?(Integer)]
            ensure
              d&.close
              File.unlink("#{base}/a") rescue nil
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_open_with_block() {
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_openblk_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              kids_count = Dir.open(base) { |d| d.children.length }
              kids_count
            ensure
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_close_then_read_raises() {
    run_test_error(
        r##"
            base = "/tmp/monoruby_dir_closed_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              d = Dir.new(base)
              d.close
              d.read
            ensure
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_inst_chdir_with_block() {
    in_own_process(|| {
        // Dir.pwd inside /tmp differs on macOS (/private/tmp) — live CRuby.
        run_test_once_live(
            r##"
            before = Dir.pwd
            d = Dir.new("/tmp")
            inside = d.chdir { Dir.pwd }
            after = Dir.pwd
            d.close
            [inside == "/tmp", before == after]
            "##,
        );
    });
}

#[test]
fn dir_fileno_returns_integer() {
    run_test_once(
        r##"
            d = Dir.new("/tmp")
            begin
              fd = d.fileno
              fd.is_a?(Integer) && fd >= 0
            ensure
              d.close
            end
            "##,
    );
}

#[test]
fn dir_fchdir() {
    in_own_process(|| {
        // Dir.pwd inside /tmp differs on macOS (/private/tmp) — live CRuby.
        run_test_once_live(
            r##"
            before = Dir.pwd
            d = Dir.new("/tmp")
            fd = d.fileno
            inside = nil
            Dir.fchdir(fd) { inside = Dir.pwd }
            after = Dir.pwd
            d.close
            [inside == "/tmp", before == after]
            "##,
        );
    });
}

#[test]
fn dir_chroot_argument_required() {
    // Calling without a path is always an ArgumentError regardless of
    // privileges, so this is safe to run on any uid (in particular,
    // it does not actually chroot the test process).
    run_test_error(r#"Dir.chroot"#);
}

#[test]
fn dir_glob_brace_escape() {
    // The temp paths embed Process.pid which differs between the two
    // runs being compared, so reduce the result to a stable shape: the
    // number of matches and a tail-relative path.
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_brace_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            inner = "#{base}/test{1}"
            Dir.mkdir(inner)
            begin
              File.write("#{inner}/file", "")
              # Backslash-escaped braces must match the literal { } chars.
              matches = Dir.glob("#{base}/test\\{1\\}/file")
              [matches.length, matches.first&.end_with?("/test{1}/file")]
            ensure
              File.unlink("#{inner}/file") rescue nil
              Dir.rmdir(inner) rescue nil
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_inst_children_excludes_dots() {
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_instchildren_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              File.write("#{base}/x", "")
              File.write("#{base}/y", "")
              d = Dir.new(base)
              kids = d.children.sort
              has_dot    = kids.include?(".")
              has_dotdot = kids.include?("..")
              d.close
              [kids, has_dot, has_dotdot]
            ensure
              File.unlink("#{base}/x") rescue nil
              File.unlink("#{base}/y") rescue nil
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_inst_each_child_yields_only_children() {
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_eachinst_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            begin
              File.write("#{base}/a", "")
              File.write("#{base}/b", "")
              d = Dir.new(base)
              names = []
              d.each_child { |n| names << n }
              d.close
              names.sort
            ensure
              File.unlink("#{base}/a") rescue nil
              File.unlink("#{base}/b") rescue nil
              Dir.rmdir(base) rescue nil
            end
            "##,
    );
}

#[test]
fn dir_chroot_missing_path_raises() {
    // Errno::ENOENT under root, Errno::EPERM under non-root — either
    // way it's a SystemCallError and CRuby/monoruby raise the same
    // class on the same euid. As root with a missing target it's
    // ENOENT, which is what the harness will agree on.
    run_test_error(r#"Dir.chroot("/no_such_dir_xyz_qq")"#);
}

// ----- error patterns --------------------------------------------------

#[test]
fn dir_new_nonexistent_raises() {
    run_test_error(r#"Dir.new("/no_such_dir_xyz_qq_for_new")"#);
}

#[test]
fn dir_open_nonexistent_raises() {
    run_test_error(r#"Dir.open("/no_such_dir_xyz_qq_for_open")"#);
}

#[test]
fn dir_fchdir_invalid_fd_raises() {
    run_test_error(r#"Dir.fchdir(-1)"#);
}

#[test]
fn dir_fchdir_with_non_integer_raises() {
    run_test_error(r#"Dir.fchdir("not an fd")"#);
}

#[test]
fn dir_foreach_missing_path_raises() {
    run_test_error(r#"Dir.foreach("/no_such_dir_xyz_qq_foreach") { |_| }"#);
}

#[test]
fn dir_inst_chdir_to_missing_path_raises() {
    // CRuby holds the directory open via DIR*+fchdir, so chdir to a
    // removed-but-still-open dir succeeds in CRuby and surfaces ENOENT
    // in monoruby. Avoid that observability gap and instead exercise a
    // closed Dir, which both refuse (`GetDIR`: "closed directory").
    // The path is not an instance variable a program could repoint.
    run_test_once(
        r##"
            base = "/tmp/monoruby_dir_chdir_missing_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(base)
            d = Dir.new(base)
            d.close
            raised = nil
            begin
              d.instance_variable_set(:@path, "/no_such_dir_qq_xyz_for_chdir")
              d.chdir
            rescue SystemCallError, IOError => e
              raised = [e.class, e.message]
            end
            Dir.rmdir(base)
            [raised, d.path == base]
            "##,
    );
}

/// The Strings `Dir.foreach` and `Dir.chdir` yield must survive a
/// collection in the `to_proc` of a block given as `&obj`.
#[test]
fn dir_foreach_and_chdir_survive_gc_in_to_proc() {
    in_own_process(|| {
        run_test_once(
            r##"
            class GCToProc
              def to_proc
                GC.start
                $junk = Array.new(2_000) { [_1] }
                $keep = proc { |x| ($r ||= []) << x; x.size }
              end
            end
            d = "/tmp/monoruby_test_dir_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(d)
            30.times { |i| File.write("#{d}/file_with_a_reasonably_long_name_number_#{i}.txt", "") }
            begin
              [
                3.times.map { $r = []; Dir.foreach(d, &GCToProc.new); $r.sort }.uniq.size,
                3.times.map { $r = []; Dir.foreach(d, &GCToProc.new); $r.map(&:size).sum }.uniq,
                3.times.map { Dir.chdir(d, &GCToProc.new) == d.size }.uniq,
              ]
            ensure
              Dir.children(d).each { File.unlink(File.join(d, _1)) }
              Dir.rmdir(d)
            end
            "##,
        );
    });
}
