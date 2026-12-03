extern crate monoruby;
use monoruby::tests::*;

#[test]
fn require() {
    // C::D is the fixture's __FILE__ (absolute checkout path): host-dependent,
    // so verify against a live CRuby, not the oracle.
    run_test_live(
        r#"
        require File.expand_path("a")
        C::D
        "#,
    );
}

// `require "bundler"` must resolve to the host bundler, not the vendored
// snapshot in `~/.monoruby/lib`. This exercises the host-precedence branch
// in `Globals::search_lib` (the vendored entries are skipped, then the host
// bundler is found further down `$LOAD_PATH`). The result is intentionally
// monoruby-specific — the host bundler version differs per machine — so we
// only assert that the require succeeds, with no CRuby diff. Requires a host
// Ruby with bundler installed (always true in CI / dev).
#[test]
fn require_bundler_resolves_host_copy() {
    run_test_no_result_check(r#"require "bundler""#);
}

#[test]
fn require_relative() {
    // Host-dependent (absolute checkout path) — live CRuby.
    run_test_live(
        r#"
        require File.expand_path("./b")
        C::D
        "#,
    );
}

#[test]
fn load() {
    // Host-dependent (absolute checkout path) — live CRuby.
    run_test_live(
        r#"
        load "b.rb"
        load "b.rb"
        load "b.rb"
        [$count, C::D]
        "#,
    );
}

#[test]
fn load_priv() {
    run_test_once(
        r#"
        class C
          D = nil
        end
        load "a.rb", true
        load "a.rb", true
        load "a.rb", true
        [$count, C::D]
        "#,
    );
}

#[test]
fn module_autoload() {
    // Host-dependent (absolute checkout path) — live CRuby.
    run_test_live(
        r#"
        class C
          autoload :D, File.expand_path("j")
          autoload :D, File.expand_path("a")
        end
        C::D
        "#,
    );
}

// `Module#const_defined?` reports an autoload-registered constant as
// defined without firing the `require`. Pointing the registration at
// a non-existent path proves that the load isn't triggered: if it
// were, we'd see a LoadError.
#[test]
fn const_defined_does_not_trigger_autoload() {
    run_test(
        r#"
        m = Module.new
        m.autoload :Foo, "/no/such/path/at/all"
        [m.const_defined?(:Foo), m.autoload?(:Foo)]
        "#,
    );
}

// Same idea via `defined?(Foo::Bar)`: the leaf segment must not
// trigger autoload. The intermediate qualifier `M` is loaded already
// (it's just the receiver), so only the leaf probe matters.
#[test]
fn defined_does_not_trigger_autoload() {
    run_test(
        r#"
        module AutoloadProbe
          autoload :Bar, "/nonexistent/probe/file"
        end
        defined?(AutoloadProbe::Bar)
        "#,
    );
}

// `Module#autoload?` continues to return the registered path until
// the autoload is actually consumed. Probing via `const_defined?`
// must not consume it.
#[test]
fn const_defined_preserves_autoload_query() {
    run_test(
        r#"
        m = Module.new
        m.autoload :Lazy, "/nope"
        a = m.autoload?(:Lazy)
        b = m.const_defined?(:Lazy)
        c = m.autoload?(:Lazy)
        [a, b, c]
        "#,
    );
}

// Once the autoload-registered constant is *actually* referenced,
// the `require` runs and the constant binds to the value the file
// defined. After that, `autoload?` reports nil and `const_defined?`
// is still true.
//
// Uses `run_test_once` because the operation is stateful: re-running
// `autoload :D, path` after `a.rb` is already in `$LOADED_FEATURES`
// is a no-op in CRuby (matches `rb_autoload_str`'s `rb_feature_provided`
// short-circuit), so iteration 1 returns `[true, nil]` while iterations
// 2+ return `[false, nil]`.
#[test]
fn autoload_triggers_on_reference() {
    run_test_once(
        r#"
        class AutoLazy
          autoload :D, File.expand_path("a")
        end
        before = AutoLazy.autoload?(:D)
        # Touching the constant fires the require. The fixture
        # `a.rb` defines `class C; D = __FILE__; end`; we don't
        # bind it on `AutoLazy` (the require runs at top level),
        # so we just verify the registration was consumed.
        AutoLazy.const_defined?(:D)
        # Touching for real:
        begin
          AutoLazy::D
        rescue NameError
          # expected — `a.rb` defines C::D, not AutoLazy::D, so
          # after the require the autoload entry is dropped.
        end
        after_query = AutoLazy.autoload?(:D)
        # `before` is the path string; `after_query` is nil.
        [before.is_a?(String), after_query]
        "#,
    );
}

// LoadError during the autoload's `require` keeps the registration
// alive so a future reference (after fixing the path) can retry.
#[test]
fn autoload_loaderror_keeps_registration() {
    run_test(
        r#"
        class AutoRetry
          autoload :Foo, "/definitely/not/a/file"
        end
        first = begin
          AutoRetry::Foo
        rescue LoadError
          :load_error
        end
        # Registration must still be there — `autoload?` returns
        # the (still-registered) path.
        [first, AutoRetry.autoload?(:Foo)]
        "#,
    );
}

// An exception raised by the autoloaded file itself propagates out of
// every constant-reading form (`Module#const_get` with and without
// `inherit`, a qualified path, a bare reference), as in CRuby; it is
// not folded into "uninitialized constant". Zeitwerk's eager loading
// reads every constant through `const_get(name, false)`, so a swallowed
// error there hid the real failure behind a NameError.
#[test]
fn autoload_propagates_the_files_error() {
    run_test_once(
        r#"
        require "tmpdir"
        dir = Dir.mktmpdir("monoruby_autoload_raise")
        path = File.join(dir, "boom.rb")
        File.write(path, "raise ArgumentError, 'boom from autoload'")
        Object.autoload(:AutoBoom, path)
        module AutoBoomNs; end
        AutoBoomNs.autoload(:Inner, path)
        r = []
        r << (begin; Object.const_get(:AutoBoom, false); rescue ArgumentError => e; e.message; end)
        r << (begin; Object.const_get(:AutoBoom); rescue ArgumentError => e; e.message; end)
        r << (begin; Object.const_get("AutoBoom"); rescue ArgumentError => e; e.message; end)
        r << (begin; AutoBoom; rescue ArgumentError => e; e.message; end)
        r << (begin; Object.const_get("AutoBoomNs::Inner"); rescue ArgumentError => e; e.message; end)
        r << (begin; AutoBoomNs.const_get(:Inner, false); rescue ArgumentError => e; e.message; end)
        r << Object.autoload?(:AutoBoom).equal?(nil) << Object.const_defined?(:AutoBoom)
        File.delete(path)
        Dir.rmdir(dir)
        r
        "#,
    );
}

// `Module#const_source_location(:X)` for an autoload-registered
// constant returns the location of the `autoload` call itself, until
// the load actually fires and overwrites the entry. Use a fresh
// Module each iteration so 25 reruns don't accumulate.
#[test]
fn autoload_const_source_location() {
    run_test(
        r#"
        m = Module.new
        m.autoload :Lazy, "/no/such/file"
        loc = m.const_source_location(:Lazy)
        # The location's line number depends on this script's layout
        # in the test harness; just assert the shape and that the
        # path entry is a String. (CRuby reports `(eval at …)` for
        # the path here, so we only check structural properties.)
        [loc.is_a?(Array), loc[0].is_a?(String), loc[1].is_a?(Integer)]
        "#,
    );
}

// `private_constant` registered on an autoload entry must carry
// through the load: after the file assigns the constant, qualified
// access from outside still raises `NameError: private constant
// referenced`.
#[test]
fn autoload_private_constant_carries_through_load() {
    // autoload?(:Bar) reports the registered absolute path — host-dependent,
    // so verify against a live CRuby, not the oracle.
    run_test_once_live(
        r#"
        # `c.rb` defines `Foo::Bar = 20`. Register it as an autoload
        # under `Foo` and immediately mark it private. After the
        # implicit load triggered below, Bar must still be private.
        module Foo
          autoload :Bar, File.expand_path("c")
          private_constant :Bar
        end
        # Inside `Foo`'s lexical scope, `Bar` is reachable (private
        # constants are reachable from their own class). Outside,
        # qualified access raises NameError.
        outer = begin
          Foo::Bar
          :reachable
        rescue NameError => e
          e.message =~ /private/ ? :private : :other_name
        end
        # Sanity check: confirm the autoload was consumed (Bar is now
        # an Integer 20) and that visibility carried through.
        [outer, Foo.const_defined?(:Bar), Foo.autoload?(:Bar)]
        "#,
    );
}

// In `$VERBOSE = true` mode, an autoload whose `require` finished
// without defining the expected constant must emit the CRuby warning
// `Expected <file> to define <Owner::Const> but it didn't` to
// `$stderr.write`. Captures via an IOStub-style replacement so we can
// assert against the message contents (CRuby prefixes the line with
// `<file>:<lineno>:`, monoruby does not — both append the warning text
// itself, so we substring-check rather than equality-check).
//
// `run_test_once` because the assertion is order-sensitive: after the
// first reference, `b.rb` is in `$LOADED_FEATURES`, so re-running the
// same code in iteration 2 hits the autoload's `rb_feature_p`
// short-circuit and the warning never fires.
#[test]
fn autoload_verbose_warning_on_missing_define() {
    run_test_once(
        r#"
        # IOStub: capture writes through `$stderr.write(s)`.
        class IOStub
          def initialize; @buf = String.new; end
          def write(s); @buf << s.to_s; nil; end
          def to_s; @buf; end
        end
        err = IOStub.new
        saved_err = $stderr
        saved_verbose = $VERBOSE
        $stderr = err
        $VERBOSE = true

        # `b.rb` is the standard fixture from this directory; it does
        # not define VerboseAutoload::Bogus, so triggering the autoload
        # causes the verbose-mode "Expected … but it didn't" warning.
        module VerboseAutoload
          autoload :Bogus, File.expand_path("b")
        end
        begin
          VerboseAutoload::Bogus
        rescue NameError
          # expected: file failed to define the constant
        end

        $VERBOSE = saved_verbose
        $stderr = saved_err
        captured = err.to_s
        [captured.include?("Expected"),
         captured.include?("VerboseAutoload::Bogus"),
         captured.include?("but it didn't")]
        "#,
    );
}

// Failed `require`: when the file body raises, the canonicalised path
// must be removed from `$LOADED_FEATURES` so a subsequent `require`
// of the same file re-runs the body (matches CRuby; this is exactly
// the path `Globals::remove_loaded_feature` was introduced for in this
// PR).
//
// `run_test` (default 25 iters) is fine here: each iteration ends with
// `$LOADED_FEATURES` *not* containing the failing path (because the
// failed-require cleanup removed it), so iteration N+1 starts from the
// same state as iteration 1.
#[test]
fn require_removes_loaded_feature_on_failure() {
    run_test(
        r#"
        require "tmpdir"
        # Use a per-process unique path so parallel test runs don't
        # collide on the same file. Both monoruby and CRuby see
        # different absolute paths, but the test only inspects
        # *whether* the path is present in $LOADED_FEATURES, not its
        # exact value.
        path = File.join(Dir.tmpdir, "monoruby_require_failure_#{Process.pid}.rb")
        File.write(path, "raise 'boom'\n")

        first = begin
          require path
          :no_error
        rescue RuntimeError => e
          e.message
        end

        # `remove_loaded_feature` must have run: a substring scan of
        # $LOADED_FEATURES turns up nothing matching the file we just
        # tried to load.
        in_loaded = $LOADED_FEATURES.any? { |p| p.include?("monoruby_require_failure") }

        # The require is retriable because the feature was removed —
        # this should re-execute the file (and re-raise).
        second = begin
          require path
          :no_error
        rescue RuntimeError => e
          e.message
        end

        File.unlink(path) rescue nil
        [first, in_loaded, second]
        "#,
    );
}

// Regression test for #719: a program file that cannot be loaded used to
// print only "location not defined.", swallowing the LoadError message.
// No VM frame exists at program-file load time (there is nothing to push
// a trace onto), so `main` prints CRuby's one-liner directly instead of
// routing the failure through `MonorubyErr` display.
#[test]
fn unloadable_program_file_prints_loaderror() {
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        // The failure happens before the program file is even opened, so
        // no gem is involved — skip the rubygems boot, which is most of a
        // spawn's startup cost.
        .arg("--disable=gems")
        .arg("/no/such/monoruby_program.rb")
        .output()
        .unwrap();
    assert!(!out.status.success());
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        stderr.trim(),
        "monoruby: No such file or directory -- /no/such/monoruby_program.rb (LoadError)"
    );

    // A directory is not loadable either (CRuby: `Is a directory -- ...`).
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("--disable=gems")
        .arg("/etc")
        .output()
        .unwrap();
    assert!(!out.status.success());
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(stderr.trim(), "monoruby: Is a directory -- /etc (LoadError)");
}

// A stand-in from the stub pin (`stringio` here) answers a repeat
// `require` from `$LOADED_FEATURES` without walking `$LOAD_PATH`. The stub
// directory is not on `$LOAD_PATH`, so the feature-index check used to
// miss it and every repeat re-ran the search — which, for a stand-in,
// `dlopen`s each same-named host CRuby `.so` it finds on the way.
#[test]
fn a_stub_feature_is_not_searched_for_again() {
    run_test_once(
        r#"
        first = require "stringio"
        [first, require("stringio"),
         $LOADED_FEATURES.count { _1.match?(%r{/stringio\.(rb|so|bundle|dylib)\z}) } > 0]
        "#,
    );
}

// The same for an extension monoruby ships with no stand-in in front of
// it (`etc` is `ext/etc.so` and nothing else): the install root's `ext/`
// is not on `$LOAD_PATH` either, so a repeat used to search for an
// `etc.rb` everywhere, every host gem's `lib/` included, before finding
// the `.so` again (mail's `Socket.gethostname` requires `etc` once per
// message). The remembered path is only a shortcut to
// `$LOADED_FEATURES`: an entry removed from there is loaded again.
#[test]
fn a_shipped_extension_is_not_searched_for_again() {
    run_test_once(
        r#"
        so = ->(f) { f.match?(%r{/etc\.(rb|so|bundle|dylib)\z}) }
        first = require "etc"
        res = [first, require("etc"), require("etc.so"), $LOADED_FEATURES.count(&so)]
        $LOADED_FEATURES.delete_if(&so)
        $VERBOSE = nil
        res << require("etc") << require("etc") << $LOADED_FEATURES.count(&so) << Etc.getpwuid(0).uid
        "#,
    );
}

// The C extensions monoruby ships (CRuby's own, built against the C API
// layer) carry CRuby's `DLEXT`: `.so` on Linux, `.bundle` on macOS, where
// they used to be `.dylib` and so showed up that way in
// `$LOADED_FEATURES` (#2342). Live: the suffix is per platform.
#[test]
fn shipped_extensions_carry_cruby_dlext() {
    run_test_once_live(
        r#"
        %w[rbconfig date etc zlib stringio].each { require _1 }
        [$LOADED_FEATURES.map { File.basename(_1) }
           .grep(/\A(date_core|etc|zlib|stringio)\.(so|bundle|dylib)\z/).sort,
         File.extname($LOAD_PATH.resolve_feature_path("etc")[1]),
         RbConfig::CONFIG["DLEXT"]]
        "#,
    );
}

// A `.so` on `$LOAD_PATH` that monoruby cannot load — here not a shared
// library at all — is `dlopen`ed once per file stamp rather than once per
// `require` (`Globals::is_capi_extension`); a rewritten file is asked
// again. Either way every attempt ends in the same LoadError.
#[test]
fn an_unloadable_native_candidate_keeps_failing_the_same_way() {
    let dir = std::env::temp_dir().join(format!("monoruby-capi-probe-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("mrbjunk.so"), "not a library").unwrap();
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("--disable=gems")
        .arg("-I")
        .arg(&dir)
        .arg("-e")
        .arg(
            r#"
            def try
              require "mrbjunk"
              :loaded
            rescue LoadError => e
              e.message.include?("mrbjunk.so") ? :load_error : e.message
            end
            seen = 3.times.map { try }
            File.write(File.join($:[0], "mrbjunk.so"), "still not a library, only longer")
            p seen << try
            "#,
        )
        .output()
        .unwrap();
    let _ = std::fs::remove_dir_all(&dir);
    assert!(
        out.status.success(),
        "stderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&out.stdout).trim(),
        "[:load_error, :load_error, :load_error, :load_error]"
    );
}

// A direct `require` of a file an autoload is registered for keeps the
// constant the file defined before it raised: the assignment replaced
// the registration, so a later reference does not load the file again.
#[test]
fn direct_require_raising_keeps_a_defined_autoload_constant() {
    run_test_once(
        r#"
        require "tmpdir"
        dir = Dir.mktmpdir("monoruby_autoload_direct")
        path = File.join(dir, "sat.rb")
        File.write(path, "$sat_loads = ($sat_loads || 0) + 1\nmodule SatNs; class SatRaise; end; end\nraise 'after define'\n")
        module SatNs; end
        SatNs.autoload :SatRaise, path
        r = []
        r << (begin; require path; rescue RuntimeError => e; e.message; end)
        r << SatNs.autoload?(:SatRaise) << SatNs.const_defined?(:SatRaise)
        r << SatNs::SatRaise.name << $sat_loads
        File.delete(path)
        Dir.rmdir(dir)
        r
        "#,
    );
}

// `pathname.so` is listed from the start, as in CRuby, while a bare
// `require "pathname"` still loads the Ruby half on top.
#[test]
fn pathname_is_a_boot_feature_with_a_ruby_half() {
    run_test_once(
        r#"
        [$LOADED_FEATURES.include?("pathname.so"), require("pathname.so"),
         require("pathname"), Pathname.method_defined?(:find), require("pathname")]
        "#,
    );
}

// The `$LOADED_FEATURES` index notices a `replace` back to a saved copy
// followed by a push of a different path (same length as before).
#[test]
fn loaded_features_index_survives_replace_and_push() {
    run_test_once(
        r#"
        saved = $LOADED_FEATURES.dup
        $LOADED_FEATURES << "monoruby_feature_a.rb"
        r = [require("monoruby_feature_a.rb")]
        $LOADED_FEATURES.replace(saved)
        $LOADED_FEATURES << "monoruby_feature_b.rb"
        r << require("monoruby_feature_b.rb")
        $LOADED_FEATURES.replace(saved)
        r
        "#,
    );
}

// An extension file that exists but fails to load leaves
// `LoadError#path` nil. (Linux: the native suffix CRuby searches is
// `.bundle` on macOS.)
#[cfg(target_os = "linux")]
#[test]
fn failed_extension_load_has_no_load_error_path() {
    run_test_once(
        r#"
        require "tmpdir"
        dir = Dir.mktmpdir("monoruby_bad_so")
        File.write(File.join(dir, "bad_ext.so"), "x")
        r = begin
          require File.join(dir, "bad_ext")
        rescue LoadError => e
          [e.class, e.path]
        end
        File.delete(File.join(dir, "bad_ext.so"))
        Dir.rmdir(dir)
        r
        "#,
    );
}

// A feature is listed in `$LOADED_FEATURES` once its file has loaded,
// after the files it required — not while it is still running (#2294).
// A nested `require` of the running file still answers false, a failed
// load lists nothing, and a second thread waits for the first loader.
#[test]
fn loaded_features_lists_a_file_after_its_requires() {
    run_test_once(
        r#"
        require "tmpdir"
        dir = Dir.mktmpdir("monoruby_feature_order")
        File.write(File.join(dir, "fo_a.rb"), "require 'fo_b'\n")
        File.write(File.join(dir, "fo_b.rb"), <<~RUBY)
          require 'fo_c'
          $fo_seen = [$LOADED_FEATURES.include?(File.join(#{dir.inspect}, 'fo_b.rb')), require('fo_b')]
        RUBY
        File.write(File.join(dir, "fo_c.rb"), "1\n")
        File.write(File.join(dir, "fo_bad.rb"), "require 'fo_c2'\nraise 'boom'\n")
        File.write(File.join(dir, "fo_c2.rb"), "1\n")
        File.write(File.join(dir, "fo_slow.rb"), "sleep 0.05\n$fo_slow = ($fo_slow || 0) + 1\n")
        $LOAD_PATH.unshift(dir)
        r = [require("fo_a"), $fo_seen]
        r << $LOADED_FEATURES.last(3).map { File.basename(_1) }
        r << (begin; require "fo_bad"; rescue => e; e.message; end)
        r << $LOADED_FEATURES.last(1).map { File.basename(_1) }
        r << 3.times.map { Thread.new { require "fo_slow" } }.map(&:value).count(true) << $fo_slow
        r << $LOADED_FEATURES.last.then { File.basename(_1) }
        require "date"
        r << $LOADED_FEATURES.select { _1 =~ %r{/date(_core)?\.(rb|so)\z} }.map { File.basename(_1) }
        $LOAD_PATH.delete(dir)
        Dir.glob(File.join(dir, "*")) { File.delete(_1) }
        Dir.rmdir(dir)
        r
        "#,
    );
}

// monoruby's own `lib/`, `lib/<arch>` and `ext/` stand where CRuby's
// rubylibdir stands, so rubygems must not count them among the `-I` dirs
// that "beat a default gem" (`Gem.load_path_insert_index`, overridden in
// `stdlib/rubygems/defaults/operating_system.rb`). It did: `require
// "json"` then loaded the vendored `json.rb` without activating the json
// gem a dependency asked for, and the next `require "json/ext/parser"`
// activated json 3.x mid-load and mixed the two versions.
#[test]
fn monoruby_lib_is_not_an_include_dir_for_rubygems() {
    let dir = std::env::temp_dir().join(format!("monoruby-insert-index-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("-I")
        .arg(&dir)
        .arg("-e")
        .arg(
            r#"
            require "rubygems"
            i = Gem.load_path_insert_index
            p [$LOAD_PATH[0...i] == [$LOAD_PATH[0]], File.basename($LOAD_PATH[i])]
            "#,
        )
        .output()
        .unwrap();
    let _ = std::fs::remove_dir_all(&dir);
    assert!(
        out.status.success(),
        "stderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), r#"[true, "lib"]"#);
}

// An absolute `require` of `<$LOAD_PATH entry>/<feature>` resolves like
// the bare feature when monoruby has a stand-in for it: bootsnap turns
// every `require` into an absolute one, by `$LOAD_PATH` order, so without
// this a gem's own Ruby half (a precompiled sqlite3 gem's `sqlite3.rb`,
// json's `json/ext/parser.rb`) got past the stub pin.
#[test]
fn absolute_require_of_a_stand_in_name_gets_the_stand_in() {
    let dir = std::env::temp_dir().join(format!("monoruby-abs-stand-in-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("strscan.rb"), "raise 'not the stand-in'\n").unwrap();
    std::fs::write(dir.join("mrb_plain.rb"), "MRB_PLAIN = 1\n").unwrap();
    // A stand-in's file name under another path: no stand-in for
    // `sub/strscan.rb`, so it is the file itself that loads.
    std::fs::create_dir_all(dir.join("sub")).unwrap();
    std::fs::write(dir.join("sub").join("strscan.rb"), "MRB_SUB = 1\n").unwrap();
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("-I")
        .arg(&dir)
        .arg("-e")
        .arg(
            r#"
            dir = $LOAD_PATH[0]
            r = [require(File.join(dir, "strscan")), require("strscan"), require(File.join(dir, "strscan")),
                 StringScanner.new("ab").scan(/a/),
                 require(File.join(dir, "mrb_plain")), MRB_PLAIN,
                 $LOADED_FEATURES.any? { _1.start_with?(dir) && _1.end_with?("/strscan.rb") },
                 require(File.join(dir, "sub", "strscan")), MRB_SUB]
            p r
            "#,
        )
        .output()
        .unwrap();
    let _ = std::fs::remove_dir_all(&dir);
    assert!(
        out.status.success(),
        "stderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&out.stdout).trim(),
        r#"[true, false, false, "a", true, 1, false, true, 1]"#
    );
}
