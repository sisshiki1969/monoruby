//! Integration coverage for the deferred rubygems boot
//! (`builtins/gem_prelude.rb`). Whether rubygems was *loaded* is a
//! process-level fact (`$LOADED_FEATURES` of a fresh interpreter), so
//! everything here spawns the real binary; the in-process `run_test`
//! interpreters run with gems disabled.

use std::process::Command;

fn monoruby() -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_monoruby"));
    cmd.env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .env_remove("RUBYPATH");
    cmd
}

fn run(args: &[&str], code: &str) -> String {
    let out = monoruby()
        .args(args)
        .arg("-e")
        .arg(code)
        .output()
        .expect("failed to spawn monoruby");
    assert!(
        out.status.success(),
        "monoruby exited with {:?}\nstderr: {}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).trim().to_string()
}

const RUBYGEMS_LOADED: &str = r#"$LOADED_FEATURES.any? { |f| f.end_with?("/rubygems.rb") }"#;

#[test]
fn a_program_that_never_touches_gem_never_loads_rubygems() {
    // The constant is there (defined, listed, autoload-registered) but
    // rubygems itself has not been read.
    let got = run(
        &[],
        &format!(
            r#"p [{RUBYGEMS_LOADED}, defined?(Gem), Object.const_defined?(:Gem),
                  Object.constants.include?(:Gem), Object.__core_autoload?(:Gem)]"#
        ),
    );
    assert_eq!(got, r#"[false, "constant", true, true, true]"#);
}

#[test]
fn the_first_reference_to_gem_boots_rubygems() {
    let got = run(
        &[],
        &format!(
            r#"before = {RUBYGEMS_LOADED}
               v = Gem::VERSION
               p [before, v.class, {RUBYGEMS_LOADED}, Object.__core_autoload?(:Gem), Gem.respond_to?(:loaded_specs)]"#
        ),
    );
    assert_eq!(got, "[false, String, true, false, true]");
}

#[test]
fn an_explicit_require_of_rubygems_still_works() {
    // `require "rubygems"` while the autoload is pending is the direct
    // load of the autoload's own file: it defines `Gem` and consumes the
    // registration, and a later reference does not load it again.
    let got = run(
        &[],
        &format!(
            r#"r = require "rubygems"
               p [r, {RUBYGEMS_LOADED}, Gem::Specification.name, require("rubygems")]"#
        ),
    );
    assert_eq!(got, r#"[true, true, "Gem::Specification", false]"#);
}

#[test]
fn kernel_gem_boots_rubygems_and_dispatches() {
    // The stub `Kernel#gem` boots rubygems and hands over to the real
    // one, which raises rubygems' own error (with its own message) for
    // an unknown gem. Both the stub and the real method are private, as
    // in CRuby.
    let got = run(
        &[],
        &format!(
            r#"priv = Kernel.private_method_defined?(:gem)
               begin
                 gem "monoruby-no-such-gem-xyz"
               rescue Gem::MissingSpecError => e
                 kind = e.class
                 msg = e.message.start_with?("Could not find 'monoruby-no-such-gem-xyz' (>= 0)")
               end
               p [priv, kind, msg, {RUBYGEMS_LOADED}, Kernel.private_method_defined?(:gem)]"#
        ),
    );
    assert_eq!(got, "[true, Gem::MissingSpecError, true, true, true]");
}

#[test]
fn a_stub_library_does_not_boot_rubygems() {
    // `json` and `set` resolve from monoruby's stub directory; requiring
    // them must not drag rubygems in (the activation hook only asks a
    // rubygems that is already loaded).
    let got = run(
        &[],
        &format!(
            r#"require "json"
               require "set"
               p [JSON.generate([1]), Set.new([1]).size, {RUBYGEMS_LOADED}]"#
        ),
    );
    assert_eq!(got, r#"["[1]", 1, false]"#);
}

#[test]
fn a_host_gem_boots_rubygems_and_is_activated() {
    // A file served from a host gem's directory (`/gems/`) is proof the
    // program uses host gems: the activation hook boots rubygems through
    // the autoload and activates the gem, so `Gem.loaded_specs` fills in
    // as in CRuby. `rake` is a bundled gem of every Ruby, but only
    // reachable if a host Ruby was found; let the process report that.
    let got = run(
        &[],
        &format!(
            r#"before = {RUBYGEMS_LOADED}
               begin
                 require "rake"
               rescue LoadError => e
                 print "skip: #{{e.message}}"
                 exit 0
               end
               p [before, {RUBYGEMS_LOADED}, Gem.loaded_specs.key?("rake"),
                  $LOADED_FEATURES.grep(%r{{/rake\.rb\z}}).first&.include?("/gems/")]"#
        ),
    );
    if let Some(reason) = got.strip_prefix("skip: ") {
        eprintln!("skipped: no host rake gem here ({reason})");
        return;
    }
    assert_eq!(got, "[false, true, true, true]");
}

#[test]
fn disable_gems_leaves_gem_undefined() {
    let got = run(
        &["--disable=gems"],
        &format!(r#"p [defined?(Gem), Object.autoload?(:Gem), {RUBYGEMS_LOADED}]"#),
    );
    assert_eq!(got, "[nil, nil, false]");
}

#[test]
fn a_static_host_extension_is_visible_to_rubygems() {
    let got = run(
        &[],
        r#"
        require "tmpdir"
        Dir.mktmpdir do |base|
          ENV["MONORUBY_HOST_GEM_PATH"] = [base, ENV["MONORUBY_HOST_GEM_PATH"]].compact.join(File::PATH_SEPARATOR)
          spec = Gem::Specification.new do |s|
            s.name = "static_fixture"
            s.version = "1.0"
            s.extensions = ["ext/extconf.rb"]
          end
          file = File.join(base, "specifications", spec.spec_name)
          FileUtils.mkdir_p(File.dirname(file))
          File.write(file, spec.to_ruby_for_cache)
          gems = File.join(base, "gems")
          stub = -> { Gem::StubSpecification.gemspec_stub(file, base, gems) }
          normal = stub.call.extension_dir
          static = File.join(File.dirname(normal) + "-static", spec.full_name)
          FileUtils.mkdir_p(static)
          File.write(File.join(static, "gem.build_complete"), "")
          # A gem being installed has no gem tree yet.
          installing = stub.call.extension_dir
          FileUtils.mkdir_p(File.join(gems, spec.full_name))
          host = stub.call
          explicit = stub.call
          explicit.extension_dir = normal
          p [installing == normal, host.extension_dir == static, !host.missing_extensions?,
             host.to_spec.extension_dir == static, explicit.extension_dir == normal]
          FileUtils.mkdir_p(normal)
          File.write(File.join(normal, "gem.build_complete"), "")
          p stub.call.extension_dir == normal
        end
        "#,
    );
    assert_eq!(got, "[true, true, true, true, true]\ntrue");
}

/// A host gem directory monoruby started with stays on `Gem.path` after
/// the program clears `GEM_PATH` itself. ruby-bench's harness does that
/// before it has the host's `bundle install` put gems there; since
/// `Gem.default_dir` is monoruby's own gem home, the fallback `Gem.path`
/// has to bring the host directories along (`MONORUBY_HOST_GEM_PATH`,
/// `rubygems/defaults/operating_system.rb`).
#[test]
fn clearing_gem_path_keeps_the_host_gem_dirs() {
    let root =
        std::env::temp_dir().join(format!("monoruby-gem-path-fallback-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    let host = root.join("hostgems");
    let home = root.join("home");
    std::fs::create_dir_all(host.join("specifications")).unwrap();
    std::fs::create_dir_all(host.join("gems/mrbfake-1.0/lib")).unwrap();
    std::fs::create_dir_all(&home).unwrap();
    std::fs::write(
        host.join("specifications/mrbfake-1.0.gemspec"),
        r#"Gem::Specification.new do |s|
  s.name = "mrbfake"
  s.version = "1.0"
  s.summary = "fixture"
  s.authors = ["monoruby"]
  s.files = ["lib/mrbfake.rb"]
  s.require_paths = ["lib"]
end
"#,
    )
    .unwrap();
    std::fs::write(
        host.join("gems/mrbfake-1.0/lib/mrbfake.rb"),
        "MRBFAKE = :loaded\n",
    )
    .unwrap();
    // rubygems realpaths every `Gem.path` entry (`Gem::PathSupport#expand`),
    // and macOS's temp dir sits behind the `/var` -> `/private/var` symlink.
    let host = host.canonicalize().unwrap();
    let host_s = host.to_str().unwrap();
    let cases = [
        // Cleared before rubygems boots, as the harness does.
        r#"ENV.merge!("GEM_HOME" => nil, "GEM_PATH" => nil)
           gem "mrbfake"; require "mrbfake"
           p [MRBFAKE, Gem.path.include?(HOST)]"#,
        // Cleared after it booted, then the paths recomputed.
        r#"Gem::VERSION
           ENV["GEM_PATH"] = nil; Gem.clear_paths
           require "mrbfake"
           p [MRBFAKE, Gem.path.include?(HOST)]"#,
    ];
    for code in cases {
        let out = monoruby()
            .env("HOME", &home)
            .env("GEM_PATH", host_s)
            .env_remove("GEM_HOME")
            .env_remove("MONORUBY_GEM_PATH")
            .env_remove("MONORUBY_HOST_GEM_PATH")
            .arg("-e")
            .arg(code.replace("HOST", &format!("{host_s:?}")))
            .output()
            .expect("failed to spawn monoruby");
        assert!(
            out.status.success(),
            "monoruby exited with {:?}\nstderr: {}",
            out.status,
            String::from_utf8_lossy(&out.stderr)
        );
        assert_eq!(
            String::from_utf8_lossy(&out.stdout).trim(),
            "[:loaded, true]"
        );
    }
    let _ = std::fs::remove_dir_all(&root);
}

/// The default gems stay known when `GEM_PATH` names no host CRuby's gem
/// directory (a project-local gem dir, a CI cache): their specifications
/// then come from the copy the install root ships (`<root>/default_gems`,
/// `Gem.default_specifications_dir` in
/// `rubygems/defaults/operating_system.rb`), as CRuby keeps its own
/// whatever `GEM_PATH` says (#2330). Without them `gem install rails`
/// tried to install io-console, date, erb, … as ordinary gems.
#[test]
fn default_gems_without_a_host_gem_path() {
    let dir = std::env::temp_dir().join(format!("monoruby-no-host-gems-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let shipped = std::fs::read_dir(
        std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("vendor/ruby-default-gems/specifications/default"),
    )
    .unwrap()
    .count();
    let out = monoruby()
        .env("GEM_HOME", &dir)
        .env("GEM_PATH", &dir)
        .env_remove("MONORUBY_GEM_PATH")
        .env_remove("MONORUBY_HOST_GEM_PATH")
        .arg("-e")
        .arg(
            r#"p Gem::Specification.select(&:default_gem?).size
               p %w[io-console date erb json bundler].map { Gem::Specification.find_by_name(_1).default_gem? }
               p File.executable?(Gem.bin_path("bundler", "bundle"))
               p Gem.path.include?(Gem.default_specifications_dir)"#,
        )
        .output()
        .expect("failed to spawn monoruby");
    assert!(
        out.status.success(),
        "monoruby exited with {:?}\nstderr: {}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&out.stdout).trim(),
        format!("{shipped}\n[true, true, true, true, true]\ntrue\nfalse")
    );
    let _ = std::fs::remove_dir_all(&dir);
}

/// monoruby with no host CRuby's gem directory to take bundler from: the
/// vendored bundler is used, and it reads data files next to its Ruby
/// code. `bin/vendor-ruby-stdlib` used to copy only `*.rb`, so `bundle
/// init` (and `bundle binstubs`, `bundle gem`) failed with ENOENT on
/// `bundler/templates/…` (#2352). And a default gem's executable is found
/// under Bundler: the default gems' stubs used to point into monoruby's
/// own gem home (`Gem.default_dir`), so a binstub of `erb` raised
/// LoadError (#2382).
#[test]
fn vendored_bundler_without_a_host_gem_path() {
    let dir =
        std::env::temp_dir().join(format!("monoruby-vendored-bundler-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    let (home, gems, app) = (dir.join("home"), dir.join("gems"), dir.join("app"));
    for d in [&home, &gems, &app] {
        std::fs::create_dir_all(d).unwrap();
    }
    let run = |code: &str, args: &[&str]| {
        let out = monoruby()
            .current_dir(&app)
            .env("HOME", &home)
            .env("GEM_HOME", &gems)
            .env("GEM_PATH", &gems)
            .env_remove("MONORUBY_GEM_PATH")
            .env_remove("MONORUBY_HOST_GEM_PATH")
            .env_remove("BUNDLE_GEMFILE")
            .env_remove("BUNDLER_SETUP")
            .arg("-e")
            .arg(code)
            .args(args)
            .output()
            .expect("failed to spawn monoruby");
        assert!(
            out.status.success(),
            "monoruby exited with {:?}\nstdout: {}\nstderr: {}",
            out.status,
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stdout).to_string()
    };
    // `bundle init` renders bundler/templates/Gemfile.
    run(r#"load Gem.bin_path("bundler", "bundle")"#, &["init"]);
    let gemfile = std::fs::read_to_string(app.join("Gemfile")).unwrap();
    assert!(
        gemfile.contains(r#"source "https://rubygems.org""#),
        "{gemfile}"
    );
    // The other data files the vendored stdlib carries.
    assert_eq!(
        run(
            r#"lib = File.dirname($LOAD_PATH.resolve_feature_path("bundler")[1])
               p %w[templates/Executable templates/newgem/Gemfile.tt man/bundle-install.1].map { File.file?(File.join(lib, "bundler", _1)) }
               require "rubygems/request"
               p Gem::Request.get_cert_files.map { File.basename(_1) }"#,
            &[],
        )
        .trim(),
        "[true, true, true]\n[\"GlobalSign.pem\"]"
    );
    // A default gem's executable, under Bundler.
    std::fs::write(
        app.join("Gemfile"),
        "source \"https://rubygems.org\"\ngem \"erb\"\n",
    )
    .unwrap();
    assert_eq!(
        run(
            r#"require "bundler/setup"
               spec = Gem.loaded_specs["erb"]
               p spec.default_gem?, File.file?(Gem.bin_path("erb", "erb")), File.directory?(spec.full_gem_path)"#,
            &[],
        )
        .trim(),
        "true\ntrue\ntrue"
    );
    let _ = std::fs::remove_dir_all(&dir);
}
