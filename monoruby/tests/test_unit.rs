//! `require "test/unit"` loads (#2600). test-unit asks for power_assert,
//! which is written against CRuby's VM (`RubyVM::InstructionSequence`,
//! a `:c_return` event for every operator); `stdlib/power_assert.rb`
//! answers that `require` with the LoadError test-unit rescues, so a
//! failed `assert { }` is reported without power_assert's diagram.
//!
//! test-unit is a bundled gem of the host CRuby, so these run the binary.

use std::process::Command;

fn monoruby(code: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        // test-unit reads the option; it guesses colors from the
        // environment otherwise, and GitHub Actions gets them.
        .args(["-W0", "-e", code, "--", "--no-use-color"])
        .output()
        .expect("failed to spawn monoruby");
    format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    )
}

#[test]
fn power_assert_raises_load_error_with_its_path() {
    assert_eq!(
        monoruby(
            r#"begin
                 require "power_assert"
               rescue LoadError => e
                 p [e.path, defined?(PowerAssert), defined?(RubyVM)]
               end"#
        )
        .trim(),
        r#"["power_assert", nil, nil]"#
    );
}

#[test]
fn test_unit_runs_a_test_case() {
    let out = monoruby(
        r#"require "test/unit"
           class T < Test::Unit::TestCase
             def test_pass = assert_equal(3, 1 + 2)
             def test_block
               x = 2
               assert { x + 1 == 4 }
             end
           end"#,
    );
    if out.contains("cannot load such file -- test/unit") {
        eprintln!("skipped: the host Ruby has no test-unit gem");
        return;
    }
    assert!(
        out.contains("Failure: test_block(T): <false> is not true."),
        "{out}"
    );
    assert!(
        out.contains("2 tests, 2 assertions, 1 failures, 0 errors"),
        "{out}"
    );
}
