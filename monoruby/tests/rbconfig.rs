extern crate monoruby;

// #772: with no host CRuby configured, RbConfig's prefix must fall back to
// monoruby's own install root, not the vendored snapshot's baked
// build-machine prefix (`/opt/rbenv/versions/ruby-X.Y.Z-custom`, which exists
// on no other machine and made `Gem.default_dir` resolve to a bogus path so
// `Gem::Specification` enumeration silently came up empty).
//
// Forcing an empty `MONORUBY_GEM_PATH` makes monoruby take the no-host path
// regardless of whether a host Ruby happens to be on `PATH`, so this is
// reproducible in CI (where a host Ruby is installed).
#[test]
fn rbconfig_prefix_falls_back_to_install_root() {
    // One of the few spawns that deliberately keeps the rubygems boot
    // (every other integration test passes `--disable=gems`): the
    // regression is about what rubygems resolves `RbConfig`'s prefix to,
    // so booting it is the point.
    //
    // An interpreter started in *this* process (any `run_test` in the same
    // test binary) derives the host's prefix and leaves it in the process
    // environment (`Globals::new` sets `GEM_PATH` and the
    // `MONORUBY_HOST_*` variables), and the child would inherit it and
    // take the host path after all. Clear them for the child.
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env("MONORUBY_GEM_PATH", "")
        .env_remove("GEM_PATH")
        .env_remove("MONORUBY_HOST_GEM_PATH")
        .env_remove("MONORUBY_HOST_RUBYLIBPREFIX")
        .env_remove("MONORUBY_HOST_RUBY_API_VERSION")
        .arg("-e")
        .arg(r#"print RbConfig::CONFIG["rubylibprefix"]"#)
        .output()
        .unwrap();
    assert!(out.status.success());
    let prefix = String::from_utf8_lossy(&out.stdout);
    assert!(
        prefix.contains("/.monoruby/"),
        "rubylibprefix should be under monoruby's install root when no host \
         Ruby is configured, got: {prefix:?}"
    );
}

// `DLEXT` / `SOEXT` come out of the vendored x86_64-linux `rbconfig.rb`
// snapshot, so without the startup override they report `so` on every
// host. Anything that builds a native library's filename out of them —
// a gem `Fiddle.dlopen`ing its own extension, an mkmf-style probe — then
// looks on macOS for a name that only exists on Linux.
#[test]
fn rbconfig_native_suffixes_match_the_host() {
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("--disable=gems")
        .arg("-e")
        .arg(r#"print [RbConfig::CONFIG["DLEXT"], RbConfig::CONFIG["SOEXT"]].join(",")"#)
        .output()
        .unwrap();
    assert!(out.status.success());
    let got = String::from_utf8_lossy(&out.stdout);
    let expected = if cfg!(target_os = "macos") {
        "bundle,dylib"
    } else {
        "so,so"
    };
    assert_eq!(got, expected, "DLEXT,SOEXT for this host");
}

// #2354: the vendored rbconfig.rb expands every key from the snapshot's
// prefix when it loads; startup.rb resets the base keys, and everything
// derived from them (`sitelibdir`, `sitearchdir`, `vendorlibdir`,
// `includedir`, MAKEFILE_CONFIG's `prefix`, ...) must follow, as it does
// on CRuby — `sitelibdir` / `sitearchdir` are in `$LOAD_PATH`.
#[test]
fn rbconfig_derived_dirs_follow_the_base_keys() {
    monoruby::tests::run_test_once(
        r##"
        require "rbconfig"
        c = RbConfig::CONFIG
        mk = RbConfig::MAKEFILE_CONFIG
        [c["sitelibdir"] == "#{c["sitedir"]}/#{c["ruby_version"]}",
         c["sitearchdir"] == "#{c["sitelibdir"]}/#{c["sitearch"]}",
         c["vendorlibdir"] == "#{c["vendordir"]}/#{c["ruby_version"]}",
         c["vendorarchdir"] == "#{c["vendorlibdir"]}/#{c["sitearch"]}",
         c["includedir"] == "#{c["prefix"]}/include",
         c["archincludedir"] == "#{c["includedir"]}/#{c["arch"]}",
         c["datadir"] == "#{c["prefix"]}/share",
         c["archlibdir"] == "#{c["libdir"]}/#{c["arch"]}",
         c["rubyarchprefix"] == "#{c["rubylibprefix"]}/#{c["arch"]}",
         c["RUBY_EXEC_PREFIX"] == c["exec_prefix"],
         mk["prefix"] == c["prefix"],
         RbConfig.expand(mk["sitearchdir"].dup) == c["sitearchdir"],
         $LOAD_PATH.include?(c["sitelibdir"]),
         $LOAD_PATH.include?(c["sitearchdir"])]
        "##,
    );
}

// #2354: with no host CRuby, the gem-prelude tail of `$LOAD_PATH` carries
// no `<install root>/lib/ruby/<api>` (a directory that does not exist:
// monoruby's own library is `<root>/lib`), and the site directories are
// the install root's.
#[test]
fn rbconfig_no_host_load_path_tail() {
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env("MONORUBY_GEM_PATH", "")
        .env_remove("GEM_PATH")
        .env_remove("MONORUBY_HOST_GEM_PATH")
        .env_remove("MONORUBY_HOST_RUBYLIBPREFIX")
        .env_remove("MONORUBY_HOST_RUBY_API_VERSION")
        .arg("--disable=gems")
        .arg("-e")
        .arg(
            r##"c = RbConfig::CONFIG
            bogus = "#{c["rubylibdir"]}/ruby/#{c["ruby_version"]}"
            print [!$LOAD_PATH.include?(bogus) && !$LOAD_PATH.include?("#{bogus}/#{c["arch"]}"),
                   c["sitelibdir"].start_with?(c["rubylibprefix"])].inspect"##,
        )
        .output()
        .unwrap();
    assert!(out.status.success());
    assert_eq!(String::from_utf8_lossy(&out.stdout), "[true, true]");
}

// #2401: `archdir` (= `rubyarchdir`) is the directory the standard
// library's C extensions are in, as on CRuby (ruby/spec looks for
// `etc.<DLEXT>` there), and it is on `$LOAD_PATH`.
#[test]
fn rbconfig_archdir_holds_the_c_extensions() {
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("--disable=gems")
        .arg("-e")
        .arg(
            r##"c = RbConfig::CONFIG
            a = c["archdir"]
            print [a == c["rubyarchdir"], File.directory?(a),
                   File.exist?("#{a}/etc.#{c["DLEXT"]}"),
                   $LOAD_PATH.include?(a),
                   $LOAD_PATH.resolve_feature_path("etc")[1] == "#{a}/etc.#{c["DLEXT"]}"].inspect"##,
        )
        .output()
        .unwrap();
    assert!(out.status.success());
    let got = String::from_utf8_lossy(&out.stdout);
    if monoruby::tests::extensions_installed() {
        assert_eq!(got, "[true, true, true, true, true]");
    } else {
        // A cross build installs no extension (`build.rs`).
        assert!(got.starts_with("[true, true, "), "{got}");
    }
}

// #2402: `RUBY_DESCRIPTION` names the Ruby version monoruby conforms to,
// and the platform, as CRuby's does.
#[test]
fn ruby_description_contains_version_and_platform() {
    monoruby::tests::run_test_once(
        r##"
        [RUBY_DESCRIPTION.include?(RUBY_VERSION),
         RUBY_DESCRIPTION.include?(RUBY_PLATFORM),
         RUBY_DESCRIPTION.frozen?]
        "##,
    );
}
