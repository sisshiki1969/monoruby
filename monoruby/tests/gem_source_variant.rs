//! On monoruby a gem's source variant wins over a variant precompiled for
//! CRuby (#2584): `gem install` resolves to it, an installed one is
//! activated ahead of a precompiled one of the same version, and Bundler
//! takes it among the variants a lockfile holds. A platform-specific
//! variant that is not tied to CRuby's ABI (no upper bound on the Ruby
//! version), or of a gem monoruby has a stand-in for, keeps rubygems'
//! preference. See `stdlib/rubygems/defaults/operating_system.rb` and
//! `stdlib/monoruby_hooks/{rubygems_resolver,bundler_match_platform,
//! bundler_definition}.rb`. Offline: the gems are fixtures
//! (`tests/gem_source_variant/make_fixture.rb`) and the remote source of
//! the resolver test is a stand-in.

use std::path::{Path, PathBuf};
use std::process::Command;

fn monoruby() -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_monoruby"));
    cmd.env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .env_remove("RUBYPATH")
        .env_remove("GEM_HOME")
        .env_remove("GEM_PATH")
        .env_remove("BUNDLE_GEMFILE")
        .env_remove("BUNDLER_SETUP")
        .env_remove("MONORUBY_BINARY_GEMS");
    cmd
}

fn scripts() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/gem_source_variant")
}

fn stdout(mut cmd: Command) -> String {
    let out = cmd.output().expect("failed to spawn monoruby");
    assert!(
        out.status.success(),
        "monoruby exited with {:?}\nstderr: {}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).trim().to_string()
}

/// The fixture tree, in a directory of this test's own.
fn fixture(name: &str) -> PathBuf {
    let root = std::env::temp_dir().join(format!(
        "monoruby-gem-source-variant-{name}-{}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&root);
    let mut cmd = monoruby();
    cmd.arg(scripts().join("make_fixture.rb")).arg(&root);
    stdout(cmd);
    root
}

/// `GEM_HOME` = `home`, with the host fixture directory (and `more`)
/// readable behind it.
fn with_gems(cmd: &mut Command, root: &Path, home: &str, more: &str) {
    let home = root.join(home);
    let mut path = format!("{}:{}", home.display(), root.join("host").display());
    if !more.is_empty() {
        path.push(':');
        path.push_str(more);
    }
    cmd.env("GEM_HOME", &home).env("GEM_PATH", path);
}

#[test]
fn gem_install_resolves_to_the_source_variant() {
    let mut cmd = monoruby();
    cmd.env("MONORUBY_BINARY_GEMS", "mrbkeep")
        .arg(scripts().join("resolver.rb"));
    // name: what `gem install <name>` installs | the candidates for it as
    // a dependency of another gem.
    assert_eq!(
        stdout(cmd),
        "mrbvar: mrbvar-1.0 | mrbvar-0.9-PLATFORM mrbvar-1.0-ruby\n\
         mrbbin: mrbbin-1.0-PLATFORM | mrbbin-1.0-PLATFORM mrbbin-1.0-ruby\n\
         nokogiri: nokogiri-1.0-PLATFORM | nokogiri-1.0-PLATFORM nokogiri-1.0-ruby\n\
         mrbkeep: mrbkeep-1.0-PLATFORM | mrbkeep-1.0-PLATFORM mrbkeep-1.0-ruby"
    );
}

/// The Bundler hook under either signature of the method it overrides:
/// Bundler 4.1 passes `locked_platforms:`, 4.0 does not have it (#2687).
#[test]
fn the_bundler_hook_passes_on_the_keywords_of_its_bundler() {
    let run = |version: &str| {
        let mut cmd = monoruby();
        cmd.arg(scripts().join("match_platform_keywords.rb"))
            .arg(version);
        stdout(cmd)
    };
    assert_eq!(
        run("4.0"),
        "[:source, :precompiled]\n[:precompiled, :source]\n[[false], [true]]"
    );
    assert_eq!(
        run("4.1"),
        "[:source, :precompiled]\n[:precompiled, :source]\n\
         [[false, [:locked]], [true, [:locked]]]"
    );
}

const REQUIRE_BOTH: &str = r#"require "mrbvar"; require "mrbbin"; p [MRBVAR, MRBBIN]"#;

#[test]
fn an_installed_source_variant_is_activated_first() {
    let root = fixture("rubygems");
    // Both variants of both gems installed: the source of the one with
    // precompiled extensions, the platform variant of the binary wrapper.
    let mut cmd = monoruby();
    with_gems(&mut cmd, &root, "home", "");
    cmd.args(["-e", REQUIRE_BOTH]);
    let both = stdout(cmd);
    // Only what the host installed: it is still found.
    let mut cmd = monoruby();
    with_gems(&mut cmd, &root, "empty", "");
    cmd.args(["-e", REQUIRE_BOTH]);
    let host_only = stdout(cmd);
    let _ = std::fs::remove_dir_all(&root);
    assert_eq!(both, "[:source, :binary]");
    assert_eq!(host_only, "[:precompiled, :binary]");
}

// Linux only: the fixture lockfile names the local platform as rubygems
// spells it, which is what Bundler locks on Linux; elsewhere Bundler would
// add its own spelling and re-resolve, against the network.
#[cfg(target_os = "linux")]
#[test]
fn bundler_takes_the_locked_source_variant() {
    // The host gem directories the runtime probe found, for bundler
    // itself; without a host Ruby there is no bundler to set up.
    let mut cmd = monoruby();
    cmd.args(["-e", r#"print ENV["MONORUBY_HOST_GEM_PATH"]"#]);
    let probed = stdout(cmd);
    if probed.is_empty() {
        eprintln!("skipped: no host Ruby gem path");
        return;
    }
    let root = fixture("bundler");
    // The last element: whether `bundle install` has something to install.
    let run = |app: &str, home: &str, code: &str| {
        let app = root.join(app);
        let mut cmd = monoruby();
        with_gems(&mut cmd, &root, home, &probed);
        cmd.current_dir(&app)
            .env("BUNDLE_GEMFILE", app.join("Gemfile"))
            .args(["-rbundler/setup", "-e", code]);
        stdout(cmd)
    };
    let both = r#"require "mrbvar"; require "mrbbin"
                  p [MRBVAR, MRBBIN, Bundler.definition.missing_specs?]"#;
    let installed = run("app", "home", both);
    // A bundle only the host installed still sets up, with the variants
    // that are there — and `bundle install` on monoruby is not a no-op
    // for it: the source variant of mrbvar is to be installed.
    let host_only = run("app", "empty", both);
    // Not so for a gem whose platform variant monoruby can use.
    let binary_only = run(
        "app_bin",
        "empty",
        r#"require "mrbbin"; p [MRBBIN, Bundler.definition.missing_specs?]"#,
    );
    let lock = std::fs::read_to_string(root.join("app/Gemfile.lock")).unwrap();
    let _ = std::fs::remove_dir_all(&root);
    assert_eq!(installed, "[:source, :binary, false]");
    assert_eq!(host_only, "[:precompiled, :binary, true]");
    assert_eq!(binary_only, "[:binary, false]");
    // Bundler had no reason to rewrite the lockfile.
    assert!(lock.contains("mrbvar (1.0)\n") && lock.contains("mrbvar (1.0-"));
}
