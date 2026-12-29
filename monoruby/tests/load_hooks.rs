//! The amendments monoruby loads after a library's file
//! (`Executor::run_load_hooks`, `stdlib/monoruby_hooks/`) are for that
//! library: a program's own file whose path ends the same way does not
//! get them (#3190).

use std::path::Path;
use std::process::Command;

fn monoruby(script: &str, dir: Option<&Path>) -> String {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_monoruby"));
    cmd.env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .env_remove("BUNDLE_GEMFILE")
        .env_remove("BUNDLER_SETUP");
    if let Some(dir) = dir {
        cmd.arg("-I").arg(dir);
    }
    let out = cmd
        .args(["-e", script])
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

#[test]
fn a_programs_own_file_gets_no_hook() {
    let dir = std::env::temp_dir().join(format!("monoruby-load-hooks-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    for file in [
        "bundler/definition",
        "bundler/runtime",
        "bundler/shared_helpers",
        "bundler/source/git",
        "debug/session",
        "did_you_mean/core_ext/name_error",
        "error_highlight/base",
        "irb/ruby-lex",
        "rubygems/resolver",
    ] {
        let path = dir.join("myapp").join(file).with_extension("rb");
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, "# the program's own\n").unwrap();
    }
    let out = monoruby(
        r#"
        Dir.glob("myapp/**/*.rb", base: $:[0]).sort.each { |file| require file }
        p [defined?(DEBUGGER__), defined?(IRB), defined?(Bundler)]
        p ObjectSpace.respond_to?(:each_iseq)
        begin
          fooo = 1
          foo0
        rescue NameError
          p $!.corrections
        end
        p $".grep(/myapp/).size
        "#,
        Some(&dir),
    );
    let _ = std::fs::remove_dir_all(&dir);
    assert_eq!(out, "[nil, nil, nil]\nfalse\n[:fooo]\n9");
}

/// The library's own files still do, also while the autoload that loads
/// one holds its constant back (`DidYouMean`, `ErrorHighlight`).
#[test]
fn a_librarys_file_gets_its_hook() {
    let out = monoruby(
        r#"
        begin
          nil.foo(bar = 1)
        rescue NameError
          $!.detailed_message
        end
        p NameError.instance_methods(false).include?(:corrections)
        p ErrorHighlight.send(:const_get, :RubyVM)
        require "rubygems/resolver"
        p Gem::Resolver.ancestors.first
        "#,
        None,
    );
    assert_eq!(
        out,
        "false\nErrorHighlight::RubyVM\nGem::Resolver::MonorubyPreferSource"
    );
}
