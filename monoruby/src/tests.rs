use crate::*;
use std::{io::Write, path::PathBuf};
use tempfile::NamedTempFile;


/// The reference CRuby the harness resolved (PATH, then rbenv/rvm shims).
/// Integration tests that spawn `ruby` themselves must use this rather
/// than `Command::new("ruby")`, which breaks in shells where only a
/// version manager provides Ruby.
///
/// Re-exported from `monoruby_test_support` so a test that only spawns
/// processes can take it from there and not link the interpreter.
pub use monoruby_test_support::ruby_path;

/// The install root this build baked into the binary — the tree
/// `build.rs` populates with the vendored stdlib, the startup Ruby, the
/// stubs and (from Cargo's artifact dependencies) the dynamically loaded
/// extensions. Tests that assemble a distribution layout read their
/// pieces from here.
pub fn install_root() -> PathBuf {
    PathBuf::from(env!("MONORUBY_INSTALL_ROOT"))
}

/// Did this build install the dynamically loaded extensions into
/// [`install_root`]? It does so on a native build, and not when
/// cross-compiling — the artifacts are then for the target platform
/// while the install root belongs to the host's binary. A test that
/// expects the extensions to be there has to skip in the latter case
/// rather than read it as a regression.
pub fn extensions_installed() -> bool {
    env!("MONORUBY_EXT_INSTALLED") == "1"
}

/// Build the extension crate `name` (a `cdylib` workspace member, e.g.
/// `sqlite3_native`) in this test binary's profile and put its output
/// directory on the extension search path, so `require "<name>.so"` in
/// a test finds it; the directory is answered too, for a test that spawns
/// the `monoruby` binary (pass it as `MONORUBY_EXT_PATH`). Built into `target/ext/` rather than the test's own
/// target dir: the outer `cargo test` holds that directory's lock while
/// the tests run, and a nested `cargo build` on it would wait forever.
/// Once per process; a build failure panics with cargo's output.
pub fn ensure_extension(name: &str) -> PathBuf {
    let dir = monoruby_test_support::build_extension(name);
    crate::ext::add_search_dir(dir.clone());
    dir
}

/// Run the body of the `#[test]` that calls this in a process of its own.
///
/// `cargo test` runs all tests as threads of one process, so what belongs
/// to the process leaks from one test into the others: a `Dir.chdir`
/// moves every relative path, and the second `close(2)` of a number
/// closes the descriptor another test has just been given (#2998). A test
/// that does such a thing wraps its body in this. The test executable is
/// started again for that one test; under nextest, which does so for
/// every test, the body just runs.
pub fn in_own_process<F: Fn()>(body: F) {
    if std::env::var_os(OWN_PROCESS).is_some() || std::env::var_os("NEXTEST").is_some() {
        body()
    } else {
        rerun_in_own_process(std::any::type_name::<F>())
    }
}

/// Set in the process [`in_own_process`] starts.
const OWN_PROCESS: &str = "MONORUBY_TEST_OWN_PROCESS";

#[coverage(off)] // coverage is measured under nextest
fn rerun_in_own_process(path: &str) {
    // `monoruby::builtins::dir::tests::pwd::{{closure}}`: the name libtest
    // knows the test by is what is between the crate and the closure.
    let name = path
        .split_once("::")
        .and_then(|(_, rest)| rest.strip_suffix("::{{closure}}"))
        .unwrap_or_else(|| panic!("{path} is not a closure in a test"));
    let out = std::process::Command::new(std::env::current_exe().unwrap())
        .args([name, "--exact", "--nocapture"])
        .env(OWN_PROCESS, "1")
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    eprintln!("{stdout}{}", String::from_utf8_lossy(&out.stderr));
    // A name that matches no test succeeds as well.
    assert!(
        out.status.success() && stdout.contains("1 passed"),
        "{name} failed in its own process: {}",
        out.status
    );
}

pub fn run_test(code: &str) {
    let wrapped = format!(
        r##"
      __res = ({0})
      for __i in 0..24 do
          __res2 = ({0})
          __assert(__res, __res2)
      end
      ({0})
  "##,
        code
    );
    eprintln!("{}", wrapped);
    let mut globals = Globals::new_test();
    let interp_val = run_test_main(&mut globals, &wrapped);
    let ruby_res = run_ruby(&mut globals, code, interp_val);

    assert_same(&globals, interp_val, ruby_res);
}

/// Like [`run_test`], but always verifies against a live CRuby and never
/// touches the snapshot oracle. Use for environment-dependent expressions
/// (e.g. `Dir.home`, `Dir.pwd`) whose expected value varies per host, so a
/// recorded snapshot would only be correct on the machine that recorded it.
pub fn run_test_live(code: &str) {
    let wrapped = format!(
        r##"
      __res = ({0})
      for __i in 0..24 do
          __res2 = ({0})
          __assert(__res, __res2)
      end
      ({0})
  "##,
        code
    );
    eprintln!("{}", wrapped);
    let mut globals = Globals::new_test();
    let interp_val = run_test_main(&mut globals, &wrapped);
    let ruby_res = run_ruby_live(&mut globals, code);

    assert_same(&globals, interp_val, ruby_res);
}

pub fn run_test_once(code: &str) {
    let wrapped = format!(
        r##"
      ({0})
  "##,
        code
    );
    eprintln!("{}", wrapped);
    let mut globals = Globals::new_test();
    let interp_val = run_test_main(&mut globals, &wrapped);
    let ruby_res = run_ruby(&mut globals, code, interp_val);

    assert_same(&globals, interp_val, ruby_res);
}

/// Like [`run_test_once`], but always verifies against a live CRuby and
/// never touches the snapshot oracle. See [`run_test_live`].
pub fn run_test_once_live(code: &str) {
    let wrapped = format!(
        r##"
      ({0})
  "##,
        code
    );
    eprintln!("{}", wrapped);
    let mut globals = Globals::new_test();
    let interp_val = run_test_main(&mut globals, &wrapped);
    let ruby_res = run_ruby_live(&mut globals, code);

    assert_same(&globals, interp_val, ruby_res);
}

pub fn run_tests<S: AsRef<str>>(codes: &[S]) {
    run_tests_inner(codes, Oracle::Snapshot);
}

///
/// `run_tests` against a live CRuby, never the snapshot.
///
/// For the generated suites: `run_binop_tests` and friends build their
/// code strings from operand and operator lists, so editing a list
/// rewrites every string it feeds and the snapshot would fill with
/// entries nothing asks for again. A hand-written `run_tests` array is
/// stable and belongs in the snapshot; a generated one does not.
///
pub fn run_tests_live<S: AsRef<str>>(codes: &[S]) {
    run_tests_inner(codes, Oracle::Live);
}

enum Oracle {
    Snapshot,
    Live,
}

fn run_tests_inner<S: AsRef<str>>(codes: &[S], oracle: Oracle) {
    let mut code = "__a = [];".to_string();
    for c in codes {
        let c = c.as_ref();
        code += &format!("__a << ({c});");
    }
    code += "__a";
    let wrapped = format!(
        r##"
      __res = ({0})
      for __i in 0..24 do
          __res2 = ({0})
          __assert(__res, __res2)
      end
      ({0})
  "##,
        code
    );
    eprintln!("{}", wrapped);
    let mut globals = Globals::new_test();
    let interp = run_test_main(&mut globals, &wrapped);
    let ruby = match oracle {
        Oracle::Snapshot => run_ruby(&mut globals, &code, interp),
        Oracle::Live => run_ruby_live(&mut globals, &code),
    };
    let (interp_val, ruby_res) = (interp.as_array(), ruby.as_array());

    for i in 0..codes.len() {
        let interp_elem = interp_val.get(i).unwrap();
        let ruby_elem = ruby_res.get(i).unwrap();
        eprintln!("{}", codes[i].as_ref());
        assert_same(&globals, *interp_elem, *ruby_elem);
    }
}

pub fn run_binop_tests(lhs: &[&str], op: &[&str], rhs: &[&str]) {
    let mut test = vec![];
    for lhs in lhs {
        for rhs in rhs {
            for op in op {
                test.extend_from_slice(&[
                    format!("({lhs}) {op} ({rhs})"),
                    format!("({lhs}).{op}({rhs})"),
                    format!("({lhs}) {op} (-({rhs}))"),
                    format!("-({lhs}) {op} ({rhs})"),
                    format!("-({lhs}) {op} -({rhs})"),
                    format!("@a = ({lhs}); @a {op} ({rhs})"),
                    format!("@a = ({lhs}); @a.{op}({rhs})"),
                    format!("@a = ({lhs}); @a {op} (-({rhs}))"),
                    format!("@a = -({lhs}); @a {op} ({rhs})"),
                    format!("@a = -({lhs}); @a {op} -({rhs})"),
                ]);
            }
        }
    }
    run_tests_live(&test);
}

pub fn run_binop_tests2(lhs: &[&str], op: &[&str], rhs: &[&str]) {
    let mut test = vec![];
    for lhs in lhs {
        for rhs in rhs {
            for op in op {
                test.extend_from_slice(&[format!("({lhs}) {op} ({rhs})")]);
                test.extend_from_slice(&[format!("({lhs}).{op}({rhs})")]);
            }
        }
    }
    run_tests_live(&test);
}

pub fn run_unop_tests(op: &[&str], rhs: &[&str]) {
    let mut test = vec![];
    for rhs in rhs {
        for op in op {
            test.extend_from_slice(&[format!("{op} ({rhs})"), format!("{op} (-{rhs})")]);
        }
    }
    run_tests_live(&test);
}

pub fn run_test_with_prelude(code: &str, prelude: &str) {
    run_test_with_prelude_rounds(code, prelude, 100);
}

/// [`run_test_with_prelude`] running `code` `rounds` times after the first:
/// for code that is a long table of calls in itself, which under `gc-stress`
/// takes many seconds a round and has run every site warm after a few.
pub fn run_test_with_prelude_rounds(code: &str, prelude: &str, rounds: usize) {
    let wrapped = format!(
        r##"
      {prelude}
      res = ({code})
      for __i in 1..{rounds} do
          res2 = ({code})
          __assert(res, res2)
      end
      ({code})
  "##
    );
    eprintln!("{}", wrapped);
    let mut globals = Globals::new_test();
    let interp_val = run_test_main(&mut globals, &wrapped);
    let ruby_res = run_ruby(&mut globals, &format!("{prelude}\n{code}"), interp_val);

    assert_same(&globals, interp_val, ruby_res);
}

pub fn run_test2(code: &str) {
    let mut globals = Globals::new_test();
    let interp_val = run_test_main(&mut globals, code);
    let ruby_res = run_ruby(&mut globals, code, interp_val);

    assert_same(&globals, interp_val, ruby_res);
}

/// Batched form of [`run_test2`]: concatenates `codes` into a single
/// `[..]` literal so the whole slice costs one CRuby spawn instead of
/// one per element. Like `run_test2` (and unlike [`run_tests`]) it runs
/// the code only once — no 25-iteration JIT-warmup loop.
pub fn run_tests2<S: AsRef<str>>(codes: &[S]) {
    let mut code = "__a = [];".to_string();
    for c in codes {
        let c = c.as_ref();
        code += &format!("__a << ({c});");
    }
    code += "__a";
    eprintln!("{code}");
    let mut globals = Globals::new_test();
    let interp = run_test_main(&mut globals, &code);
    let ruby = run_ruby(&mut globals, &code, interp);
    let (interp_val, ruby_res) = (interp.as_array(), ruby.as_array());

    for i in 0..codes.len() {
        let interp_elem = interp_val.get(i).unwrap();
        let ruby_elem = ruby_res.get(i).unwrap();
        eprintln!("{}", codes[i].as_ref());
        assert_same(&globals, *interp_elem, *ruby_elem);
    }
}

pub fn run_test_no_result_check(code: &str) -> Value {
    eprintln!("{code}");
    let mut globals = Globals::new_test();
    run_test_main(&mut globals, code)
}

pub fn run_test_error(code: &str) {
    eprintln!("{code}");
    let mut globals = Globals::new_test();
    let compile_panics = contained_compile_panics();
    match globals.run(code, std::path::Path::new(".")) {
        Ok(v) => {
            eprintln!("{}", v.inspect(&globals.store));
            panic!()
        }
        Err(err) => err.show_error_message_and_all_loc(&globals.store),
    }
    assert_no_compile_panic(compile_panics);
}

/// The compiles this thread's interpreter has abandoned because the
/// compiler panicked (`codegen::compiler::contain_compile_panic`).
fn contained_compile_panics() -> usize {
    crate::codegen::CODEGEN.with(|codegen| codegen.borrow().contained_panics)
}

/// Fail the test if the compiler panicked since *before* was read. The
/// panic is contained and the code runs interpreted, so the result alone
/// would not show it (issue #1980). x86-64 only: there a compile panic is
/// always a bug of the compiler, while the aarch64 emitter still panics on
/// a branch out of range in a large body, which is what the containment
/// was first for.
fn assert_no_compile_panic(before: usize) {
    if cfg!(target_arch = "x86_64") {
        assert_eq!(
            before,
            contained_compile_panics(),
            "the JIT compiler panicked while compiling this test's code (the panic message is above); the compile was abandoned and the code ran interpreted"
        );
    }
}

fn run_test_main(globals: &mut Globals, code: &str) -> Value {
    let compile_panics = contained_compile_panics();
    let res = match globals.run(code, std::path::Path::new(".")) {
        Ok(res) => res,
        Err(err) => {
            if let MonorubyErrKind::SystemExit(status) = &err.kind {
                if *status == 0 {
                    return Value::nil();
                }
            }
            err.show_error_message_and_all_loc(&globals.store);
            panic!();
        }
    };

    assert_no_compile_panic(compile_panics);

    let jit_str = res.inspect(&globals.store);
    eprintln!("monoruby:  {jit_str}");

    res
}

/// Reference result for `code`, served from the checked-in snapshot oracle
/// (`tests/ruby_oracle.tsv`) when possible. A live CRuby is spawned only on
/// a cache miss (the fresh entry is then recorded into the oracle file), or
/// always when `MONORUBY_TEST_ORACLE=ruby` is exported — the mode to use
/// after a CRuby version bump to re-verify / refresh the stored snapshots.
///
/// **Heal path**: when a *cached* entry disagrees with monoruby's own result
/// (`interp_val`), the answer is re-derived from a live CRuby before
/// declaring failure. Environment-dependent expressions (e.g. `Dir.home`,
/// whose value differs between the recording host and CI runners) thus
/// degrade to the old one-spawn behavior instead of failing spuriously,
/// while a genuine monoruby regression still fails — the live CRuby agrees
/// with the snapshot. The healed value is deliberately **not** recorded:
/// it is host-specific, so rewriting the entry would make the checked-in
/// file flip-flop between hosts.
fn run_ruby(globals: &mut Globals, code: &str, interp_val: Value) -> Value {
    let (inspect, from_cache) = oracle::expected_inspect(code, || spawn_ruby(code));
    let label = if from_cache { "ruby(oracle)" } else { "ruby" };
    let ruby_res = value_from_inspect(globals, &inspect, label);
    if from_cache && !Value::test_eq(&globals.store, interp_val, ruby_res) {
        eprintln!("oracle: snapshot mismatch — re-verifying against a live ruby");
        let live = spawn_ruby(code);
        return value_from_inspect(globals, &live, "ruby(live)");
    }
    ruby_res
}

/// Reference result for `code`, always obtained from a live CRuby process.
/// Used by the batched helpers ([`run_tests`], [`run_tests2`]): their
/// auto-generated concatenated code strings are huge and churn with every
/// tweak of the combination tables, so snapshotting them would bloat the
/// oracle file for no stable benefit.
fn run_ruby_live(globals: &mut Globals, code: &str) -> Value {
    let inspect = spawn_ruby(code);
    value_from_inspect(globals, &inspect, "ruby")
}

/// Reconstruct a [`Value`] from a CRuby `p` output line (either freshly
/// captured or replayed from the oracle file).
fn value_from_inspect(globals: &mut Globals, inspect: &str, label: &str) -> Value {
    let nodes = crate::parser::parse_program(inspect.to_string(), PathBuf::new())
        .unwrap()
        .node;

    let res = Value::from_ast(&nodes, globals);

    eprintln!("{label}: {}", res.inspect(&globals.store));
    res
}

/// Run `code` under the reference CRuby and return the final `p` output
/// line (the single-line `inspect` of the expression's value).
fn spawn_ruby(code: &str) -> String {
    let code = format!(
        r#"
            ____a = ({});
            puts;
            p(____a)
        "#,
        code
    );
    let mut tmpfile = NamedTempFile::new().unwrap();
    tmpfile.write_all(code.as_bytes()).unwrap();

    // Force the reference CRuby's default external encoding to UTF-8 with
    // `-E UTF-8`, and pin this side to match — `Globals::new_test` sets
    // `Encoding.default_external` to UTF-8 for exactly this reason.
    // Both derive it from the locale (#1433), and `cargo nextest` spawns
    // with no `LANG`, so unpinned both sides would escape non-ASCII in
    // `#inspect` to `\uXXXX`: reproducible, but it would re-record the
    // whole snapshot oracle for a property these tests are not about.
    // Pinning both keeps the comparison about the code under test and
    // the same on every host and runner. The locale behaviour itself is
    // covered by `tests/encoding_locale.rs`, which spawns the binary
    // with the environment it wants.
    let res = match std::process::Command::new(ruby_path())
        .arg("-E")
        .arg("UTF-8")
        // Skip rubygems boot (~5x faster startup across the differential
        // spawns) and ignore any ambient RUBYOPT for hermeticity.
        .arg("--disable=gems,rubyopt")
        // ...and still find the bundled gems that were default gems once
        // (bigdecimal, ostruct, ...), so a test needs no `require
        // "rubygems"` for them. See `bundled_gem_dirs`.
        .args(bundled_gem_dirs().iter().map(|d| format!("-I{d}")))
        .arg(tmpfile.path())
        .output()
    {
        Ok(output) => String::from_utf8(output.stdout).unwrap(),
        Err(err) => {
            panic!("failed to invoke ruby ({}). {}", ruby_path(), err);
        }
    };

    res.trim_end().split('\n').last().unwrap().to_string()
}

/// The `require` paths of the reference CRuby's bundled gems that were
/// default gems in an earlier Ruby (`Gem::BUNDLED_GEMS::SINCE`:
/// bigdecimal, ostruct, logger, ...), each at the oldest version installed
/// in that Ruby's own gem directory, which is the one it bundles. The
/// spawned CRuby gets them as `-I` so these libraries load without
/// rubygems.
///
/// Tests used to `require "rubygems"` for them instead, and that is what
/// this avoids: the line runs on monoruby too, where it boots rubygems
/// over monoruby's own gem home (`~/.monoruby/gems/<api>`), which the
/// reference CRuby never sees. A newer gem installed there (json 3.x by
/// an application's `bundle install`) then wins on monoruby's side only,
/// and the test fails on that machine and nowhere else. Without rubygems
/// both sides load what they ship.
///
/// Probed once per CRuby executable and kept in a file in the temp dir,
/// since each test is its own process under nextest; a cached directory
/// that has gone is a reason to probe again. With no answer at all the
/// list is empty, and such a test fails with CRuby's LoadError.
fn bundled_gem_dirs() -> &'static [String] {
    static DIRS: std::sync::LazyLock<Vec<String>> = std::sync::LazyLock::new(probe_bundled_gem_dirs);
    &DIRS
}

fn probe_bundled_gem_dirs() -> Vec<String> {
    use std::hash::{Hash, Hasher};
    const PROBE: &str = r#"
        require "bundled_gems"
        Gem::BUNDLED_GEMS::SINCE.each_key do |name|
          spec = Gem::Specification.find_all_by_name(name)
            .select { |s| s.base_dir == Gem.default_dir }
            .min_by(&:version)
          puts spec.full_require_paths if spec
        end
    "#;
    let ruby = ruby_path();
    let mtime = std::fs::metadata(ruby)
        .and_then(|m| m.modified())
        .ok()
        .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
        .map_or(0, |d| d.as_nanos());
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    (ruby, mtime).hash(&mut hasher);
    let cache = std::env::temp_dir().join(format!(
        "monoruby-test-bundled-gems-{:016x}",
        hasher.finish()
    ));
    let parse = |text: &str| -> Vec<String> {
        text.lines()
            .filter(|l| !l.is_empty())
            .map(str::to_string)
            .collect()
    };
    if let Ok(text) = std::fs::read_to_string(&cache) {
        let dirs = parse(&text);
        if dirs.iter().all(|d| std::path::Path::new(d).is_dir()) {
            return dirs;
        }
    }
    let out = match std::process::Command::new(ruby)
        .args(["--disable=rubyopt", "-e", PROBE])
        .output()
    {
        Ok(out) if out.status.success() => String::from_utf8_lossy(&out.stdout).into_owned(),
        Ok(out) => {
            eprintln!(
                "harness: probing {ruby} for its bundled gems failed: {}",
                String::from_utf8_lossy(&out.stderr)
            );
            return vec![];
        }
        Err(err) => {
            eprintln!("harness: probing {ruby} for its bundled gems failed: {err}");
            return vec![];
        }
    };
    // Written beside and renamed into place: concurrent test processes
    // may probe at once, and a reader must never see half a file.
    let tmp = cache.with_extension(format!("{}", std::process::id()));
    if std::fs::write(&tmp, &out).is_ok() && std::fs::rename(&tmp, &cache).is_err() {
        let _ = std::fs::remove_file(&tmp);
    }
    parse(&out)
}

/// `Value::assert_eq`, telling first, when the two sides disagree, which
/// gems in monoruby's own gem home are newer than the ones the pinned
/// CRuby ships (see [`gem_home_shadows`]).
fn assert_same(globals: &Globals, interp: Value, ruby: Value) {
    if !Value::test_eq(&globals.store, interp, ruby) {
        let shadows = gem_home_shadows();
        if !shadows.is_empty() {
            eprintln!(
                "harness: monoruby's gem home ({}) has gems newer than the pinned CRuby \
                 ships: {}. The reference CRuby never sees that directory, so if this \
                 test loads rubygems (`require \"rubygems\"`, or a reference to `Gem`), \
                 monoruby may have activated one of them and CRuby did not.",
                monoruby_gem_home().display(),
                shadows.join(", ")
            );
        }
    }
    Value::assert_eq(&globals.store, interp, ruby);
}

/// Where `gem install` on monoruby puts gems: `$GEM_HOME`, else
/// `~/.monoruby/gems/<api>` (`Gem.default_dir` in
/// `stdlib/rubygems/defaults/operating_system.rb`).
fn monoruby_gem_home() -> PathBuf {
    if let Some(home) = std::env::var_os("GEM_HOME").filter(|h| !h.is_empty()) {
        return PathBuf::from(home);
    }
    let version = env!("MONORUBY_RUBY_VERSION");
    let api = match version.rsplit_once('.') {
        Some((major_minor, _)) => format!("{major_minor}.0"),
        None => version.to_string(),
    };
    let home = std::env::var_os("HOME").map(PathBuf::from).unwrap_or_default();
    home.join(".monoruby").join("gems").join(api)
}

/// The gems of monoruby's gem home that are newer versions of a gem the
/// pinned CRuby ships: a default gem (the vendored
/// `vendor/ruby-default-gems/specifications/default`) or one of the
/// bundled gems [`bundled_gem_dirs`] found. As `name-version (ships
/// version)`.
fn gem_home_shadows() -> Vec<String> {
    // `name-1.2.3` or `name-1.2.3-x86_64-linux-gnu`: the name runs up to
    // the first `-` that a digit follows.
    fn split(stem: &str) -> Option<(&str, &str)> {
        let at = stem
            .char_indices()
            .find(|&(i, c)| c == '-' && stem[i + 1..].starts_with(|c: char| c.is_ascii_digit()))?
            .0;
        let version = stem[at + 1..].split('-').next()?;
        Some((&stem[..at], version))
    }
    fn key(version: &str) -> Vec<u64> {
        version
            .split('.')
            .map_while(|s| s.parse().ok())
            .collect()
    }
    let mut shipped: std::collections::HashMap<String, String> = Default::default();
    let default_specs = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("vendor/ruby-default-gems/specifications/default");
    for entry in std::fs::read_dir(default_specs).into_iter().flatten().flatten() {
        let file = entry.file_name().to_string_lossy().into_owned();
        if let Some((name, version)) = file.strip_suffix(".gemspec").and_then(split) {
            shipped.insert(name.to_string(), version.to_string());
        }
    }
    // `.../gems/<name>-<version>/lib`
    for dir in bundled_gem_dirs() {
        let path = std::path::Path::new(dir);
        if path.file_name().is_some_and(|f| f == "lib")
            && let Some((name, version)) = path
                .parent()
                .and_then(|p| p.file_name())
                .and_then(|f| f.to_str())
                .and_then(split)
        {
            shipped.insert(name.to_string(), version.to_string());
        }
    }
    let mut shadows = vec![];
    let specs = monoruby_gem_home().join("specifications");
    for entry in std::fs::read_dir(specs).into_iter().flatten().flatten() {
        let file = entry.file_name().to_string_lossy().into_owned();
        let Some((name, version)) = file.strip_suffix(".gemspec").and_then(split) else {
            continue;
        };
        if let Some(ships) = shipped.get(name)
            && key(version) > key(ships)
        {
            shadows.push(format!("{name}-{version} (ships {ships})"));
        }
    }
    shadows.sort();
    shadows
}

/// Minimum CRuby version the test harness compares output against.
/// monoruby's startup files mirror Ruby 4.x semantics (e.g. the new Hash
/// inspect form), so older Rubies on PATH would produce spurious diffs.

/// Snapshot oracle: a checked-in cache of CRuby reference outputs.
///
/// Spawning a CRuby subprocess for every `run_test`-family call dominates
/// suite wall-clock and memory, yet the answer for a given code string never
/// changes for a given CRuby version. This module memoizes the mapping
/// `code → last p-output line` in `monoruby/tests/ruby_oracle.tsv` so the
/// suite compares monoruby against the recorded string instead of a live
/// process.
///
/// Modes, selected by the `MONORUBY_TEST_ORACLE` environment variable:
///
/// - unset / `snapshot` (default): serve hits from the file with **no** Ruby
///   spawn; on a miss spawn CRuby once and record the fresh entry back into
///   the file (so `rm tests/ruby_oracle.tsv && cargo test` regenerates it
///   from scratch, dropping any orphaned entries).
/// - `ruby`: always spawn CRuby and use its live answer, refreshing any
///   stale stored entry. Use this after bumping the reference CRuby version
///   to re-verify the whole suite against the new Ruby and rewrite the
///   snapshots in place.
///
/// File format: one entry per line, `key TAB output TAB snippet`, where
/// `key` is a truncated SHA-256 of the code string, `output` is the escaped
/// `p` line, and `snippet` is an escaped prefix of the code (human context
/// only — ignored on load). Entries are kept key-sorted so regeneration and
/// incremental additions produce clean diffs. Concurrent writers (nextest
/// runs one process per test) serialize on an flock'd side file and each
/// re-reads + rewrites the file atomically, so parallel misses merge instead
/// of clobbering each other.
mod oracle {
    use std::collections::{BTreeMap, HashMap};
    use std::io::Write;
    use std::os::fd::AsRawFd;
    use std::path::PathBuf;
    use std::sync::{LazyLock, Mutex};

    const HEADER: &str = "# monoruby ruby-oracle v1 — CRuby reference outputs for the run_test harness.\n\
                          # Maintenance: `rm` this file and run `cargo test` to regenerate from a live Ruby;\n\
                          # `MONORUBY_TEST_ORACLE=ruby cargo test` re-verifies/refreshes entries in place.";

    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Mode {
        /// Default: replay stored entries; spawn + record only on miss.
        Snapshot,
        /// Always spawn CRuby; refresh stale entries (version-bump mode).
        Ruby,
    }

    fn mode() -> Mode {
        match std::env::var("MONORUBY_TEST_ORACLE") {
            Err(_) => Mode::Snapshot,
            Ok(s) if s == "snapshot" => Mode::Snapshot,
            Ok(s) if s == "ruby" => Mode::Ruby,
            Ok(s) => panic!("MONORUBY_TEST_ORACLE={s:?} — expected \"snapshot\" or \"ruby\""),
        }
    }

    fn oracle_path() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/ruby_oracle.tsv")
    }

    /// In-process view of the oracle file, loaded once. Misses recorded by
    /// other concurrent processes after this load are simply re-derived
    /// live (and re-recorded, idempotently) — correctness never depends on
    /// seeing them.
    static CACHE: LazyLock<Mutex<HashMap<String, String>>> = LazyLock::new(|| {
        let mut map = HashMap::new();
        if let Ok(text) = std::fs::read_to_string(oracle_path()) {
            for (key, output_esc, _) in parse_lines(&text) {
                map.insert(key.to_string(), unescape(output_esc));
            }
        }
        Mutex::new(map)
    });

    /// Returns the expected `p` output line for `code` and whether it came
    /// from the snapshot cache (`true`) or a live CRuby spawn (`false`).
    pub(super) fn expected_inspect(code: &str, spawn: impl FnOnce() -> String) -> (String, bool) {
        let key = key_of(code);
        match mode() {
            Mode::Snapshot => {
                if let Some(hit) = CACHE.lock().unwrap().get(&key).cloned() {
                    return (hit, true);
                }
                let live = spawn();
                record(&key, code, &live);
                (live, false)
            }
            Mode::Ruby => {
                let live = spawn();
                let stale = CACHE.lock().unwrap().get(&key) != Some(&live);
                if stale {
                    eprintln!("oracle: refreshing entry {key}");
                    record(&key, code, &live);
                }
                (live, false)
            }
        }
    }

    /// 128-bit truncated SHA-256 of the code string. The `v1\n` prefix ties
    /// the key to the harness wrapper (`____a = (..); puts; p(____a)` +
    /// CRuby flags): if that wrapper ever changes in an output-affecting
    /// way, bump the prefix to invalidate every stored entry at once.
    fn key_of(code: &str) -> String {
        use sha2::{Digest, Sha256};
        hex::encode(&Sha256::digest(format!("v1\n{code}").as_bytes())[..16])
    }

    /// Merge one entry into the oracle file (read-modify-rewrite under an
    /// exclusive flock so concurrent test processes don't drop each other's
    /// additions). Best-effort: a read-only checkout only loses the caching,
    /// not the test.
    fn record(key: &str, code: &str, output: &str) {
        CACHE
            .lock()
            .unwrap()
            .insert(key.to_string(), output.to_string());
        if let Err(err) = try_rewrite(key, code, output) {
            eprintln!("oracle: failed to record entry (non-fatal): {err}");
        }
    }

    fn try_rewrite(key: &str, code: &str, output: &str) -> std::io::Result<()> {
        let path = oracle_path();
        let lock_path = path.with_extension("tsv.lock");
        let lock = std::fs::OpenOptions::new()
            .create(true)
            .write(true)
            .open(&lock_path)?;
        // SAFETY: flock on an fd we own; released when `lock` drops (close).
        let rc = unsafe { libc::flock(lock.as_raw_fd(), libc::LOCK_EX) };
        if rc != 0 {
            return Err(std::io::Error::last_os_error());
        }

        // Re-read under the lock: another process may have appended entries
        // since our startup load. A file that exists but cannot be read is
        // not an empty one: rewriting from an empty map would replace
        // every entry with this one (a qemu-user run whose reads failed
        // with EFAULT left a ten-line oracle behind that way), so the
        // record is given up instead.
        let mut entries: BTreeMap<String, (String, String)> = BTreeMap::new();
        match std::fs::read_to_string(&path) {
            Ok(text) => {
                for (k, out_esc, snip_esc) in parse_lines(&text) {
                    entries.insert(k.to_string(), (out_esc.to_string(), snip_esc.to_string()));
                }
            }
            Err(err) if err.kind() == std::io::ErrorKind::NotFound => {}
            Err(err) => return Err(err),
        }
        let snippet: String = code.chars().take(80).collect();
        entries.insert(
            key.to_string(),
            (escape(output), escape(snippet.trim_start())),
        );

        let tmp_path = path.with_extension("tsv.tmp");
        {
            let mut tmp = std::fs::File::create(&tmp_path)?;
            writeln!(tmp, "{HEADER}")?;
            for (k, (out_esc, snip_esc)) in &entries {
                writeln!(tmp, "{k}\t{out_esc}\t{snip_esc}")?;
            }
            tmp.sync_all()?;
        }
        std::fs::rename(&tmp_path, &path)
    }

    /// Yields `(key, escaped_output, escaped_snippet)` for each entry line,
    /// skipping comments/blank lines and tolerating a missing snippet field.
    fn parse_lines(text: &str) -> impl Iterator<Item = (&str, &str, &str)> {
        text.lines().filter_map(|line| {
            if line.is_empty() || line.starts_with('#') {
                return None;
            }
            let mut fields = line.splitn(3, '\t');
            let key = fields.next()?;
            let output = fields.next()?;
            let snippet = fields.next().unwrap_or("");
            Some((key, output, snippet))
        })
    }

    /// The stored output is a single `p` line, but escape defensively so the
    /// TSV framing can never be broken by exotic inspect output.
    pub(super) fn escape(s: &str) -> String {
        let mut out = String::with_capacity(s.len());
        for c in s.chars() {
            match c {
                '\\' => out.push_str("\\\\"),
                '\t' => out.push_str("\\t"),
                '\n' => out.push_str("\\n"),
                '\r' => out.push_str("\\r"),
                c => out.push(c),
            }
        }
        out
    }

    pub(super) fn unescape(s: &str) -> String {
        let mut out = String::with_capacity(s.len());
        let mut chars = s.chars();
        while let Some(c) = chars.next() {
            if c != '\\' {
                out.push(c);
                continue;
            }
            match chars.next() {
                Some('\\') => out.push('\\'),
                Some('t') => out.push('\t'),
                Some('n') => out.push('\n'),
                Some('r') => out.push('\r'),
                Some(other) => {
                    out.push('\\');
                    out.push(other);
                }
                None => out.push('\\'),
            }
        }
        out
    }
}

#[cfg(test)]
mod harness_tests {
    use super::*;

    #[test]
    fn oracle_escape_roundtrip() {
        // The TSV framing must survive any inspect output: tabs/newlines/CRs
        // are escaped on write and restored on load, and escaped forms never
        // contain a literal field or line separator.
        for s in [
            "",
            "plain",
            "tab\there",
            "line\nbreak\r\n",
            r"back\slash",
            "mixed\\t not-a-tab \\n literal\t\n\\",
            "日本語\tと\\改行\n",
        ] {
            let esc = oracle::escape(s);
            assert!(!esc.contains('\t') && !esc.contains('\n') && !esc.contains('\r'));
            assert_eq!(oracle::unescape(&esc), s);
        }
    }

    #[test]
    fn nonfinite_floats_reconstruct() {
        // issue #930: CRuby's `p` prints non-finite Floats as the bare
        // words Infinity / -Infinity / NaN; reconstructing the expected
        // value from that output used to panic on the unresolved
        // "constant" instead of comparing.
        run_test_once(r#"[1.0, 1.0 / 0.0]"#);
        run_test_once(r#"[1.0, -1.0 / 0.0]"#);
        run_test_once(r#"[1.0, 0.0 / 0.0]"#);
        run_test_once(r#"[Float::INFINITY, -Float::INFINITY]"#);
        run_test_once(r#"{ a: 1.0 / 0.0, b: -1.0 / 0.0 }"#);
        run_test_once(r#"(1.0 / 0.0)..(1.0 / 0.0)"#);
        run_test_once(r#"[[Float::INFINITY], { x: -Float::INFINITY }]"#);
    }
}
