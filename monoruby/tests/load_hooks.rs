//! The amendments monoruby loads after a library's file
//! (`Executor::run_load_hooks`, `stdlib/monoruby_hooks/`) are for that
//! library: a program's own file whose path ends the same way does not
//! get them (#3190).

use std::path::Path;
use std::process::Command;

fn monoruby(script: &str, dir: Option<&Path>) -> String {
    monoruby_with(&[], script, dir)
}

fn monoruby_with(options: &[&str], script: &str, dir: Option<&Path>) -> String {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_monoruby"));
    cmd.env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .env_remove("BUNDLE_GEMFILE")
        .env_remove("BUNDLER_SETUP");
    if let Some(dir) = dir {
        cmd.arg("-I").arg(dir);
    }
    let out = cmd
        .args(options)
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

/// Nor does it when the class the hook amends is there already, defined
/// by another file (the review of #3258), and an autoload that has not run
/// is neither run nor taken for the class.
#[test]
fn a_class_defined_elsewhere_gets_no_hook() {
    let dir = std::env::temp_dir().join(format!("monoruby-load-hooks-b-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    for file in ["myapp/irb/ruby-lex.rb", "myapp/debug/session.rb"] {
        let path = dir.join(file);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, "# the program's own\n").unwrap();
    }
    let out = monoruby(
        r#"
        module IRB
          class RubyLex
            def lex = :own
          end
        end
        module DEBUGGER__
          autoload :Session, "never/loaded"
        end
        require "myapp/irb/ruby-lex"
        require "myapp/debug/session"
        p IRB.const_defined?(:RubyVM, false)
        p DEBUGGER__.const_defined?(:RubyVM, false)
        p DEBUGGER__.autoload?(:Session)
        p ObjectSpace.respond_to?(:each_iseq)
        "#,
        Some(&dir),
    );
    let _ = std::fs::remove_dir_all(&dir);
    assert_eq!(out, "false\nfalse\n\"never/loaded\"\nfalse");
}

/// A file that ends like the library's and does define its class is the
/// library, wherever it is (a copy a program vendors): by the constant it
/// assigns, or, for a class that another file opened first, by a method
/// (here an attribute, which has no body to locate) it defines in it.
#[test]
fn a_file_that_defines_the_class_gets_the_hook() {
    let dir = std::env::temp_dir().join(format!("monoruby-load-hooks-c-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    for (file, body) in [
        (
            "vendor/irb/ruby-lex.rb",
            "module IRB; class RubyLex; end; end\n",
        ),
        (
            "vendor/debug/session.rb",
            "module DEBUGGER__; class Session; attr_reader :q; end; end\n",
        ),
        (
            "vendor/error_highlight/base.rb",
            "module ErrorHighlight; class Spotter; def self.spot = nil; end; end\n",
        ),
    ] {
        let path = dir.join(file);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, body).unwrap();
    }
    // Without the vendored error_highlight, whose autoload would run for
    // the first mention of the name and load the hook for itself.
    let out = monoruby_with(
        &["--disable-error_highlight"],
        r#"
        module DEBUGGER__
          class Session
          end
        end
        module ErrorHighlight
          class Spotter
          end
        end
        require "vendor/irb/ruby-lex"
        require "vendor/debug/session"
        require "vendor/error_highlight/base"
        p IRB.const_defined?(:RubyVM, false)
        p DEBUGGER__.const_defined?(:RubyVM, false)
        p ErrorHighlight.const_defined?(:RubyVM, false)
        "#,
        Some(&dir),
    );
    let _ = std::fs::remove_dir_all(&dir);
    assert_eq!(out, "true\ntrue\ntrue");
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
        p Gem::Resolver::InstallerSet.ancestors.first
        "#,
        None,
    );
    assert_eq!(
        out,
        "false\nErrorHighlight::RubyVM\nGem::Resolver::MonorubyPreferSource\n\
         Gem::Resolver::InstallerSet::MonorubyPreferSource"
    );
}
