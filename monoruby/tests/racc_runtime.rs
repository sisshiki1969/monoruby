//! racc's parser runtime on monoruby is the Ruby one (`_racc_do_parse_rb`),
//! not the gem's C extension: `stdlib/racc/cparse.rb` answers
//! `require "racc/cparse"` with the LoadError `racc/parser.rb` falls back
//! on. The extension calls back into Ruby per token and per reduction,
//! which is slower here than the loop in Ruby.

use monoruby::tests::*;
use std::process::Command;

fn monoruby(code: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["-e", code])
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
fn the_ruby_runtime_is_selected() {
    assert_eq!(
        monoruby(
            r#"require "racc/parser"
               p [Racc::Parser::Racc_Runtime_Type, Racc::Parser::Racc_Main_Parsing_Routine]"#
        ),
        r#"["ruby", :_racc_do_parse_rb]"#
    );
}

#[test]
fn cparse_raises_load_error_with_its_path() {
    assert_eq!(
        monoruby(
            r#"begin
                 require "racc/cparse"
               rescue LoadError => e
                 p [e.path, e.message.include?("Ruby parser runtime")]
               end"#
        ),
        r#"["racc/cparse", true]"#
    );
}

/// `Racc_No_Extensions = true` is racc's own switch for the Ruby runtime
/// and keeps meaning that.
#[test]
fn racc_no_extensions_true_selects_the_ruby_runtime() {
    assert_eq!(
        monoruby(
            r#"Racc_No_Extensions = true
               require "racc/parser"
               p Racc::Parser::Racc_Runtime_Type"#
        ),
        r#""ruby""#
    );
}

/// A parser built from a grammar gives CRuby's answers (where the C
/// runtime drives it): reductions, a syntax error, and `yyparse`.
#[test]
fn a_generated_parser_answers_as_on_cruby() {
    run_test_once(
        r#"
        require "racc/static"
        grammar = Racc::Grammar.define {
          g = self
          g.exp  = seq(:exp, "+", :term) { |a, _, b| a + b } |
                   seq(:exp, "-", :term) { |a, _, b| a - b } |
                   seq(:term)
          g.term = seq(:term, "*", :atom) { |a, _, b| a * b } | seq(:atom)
          g.atom = seq(:NUM) | seq("(", :exp, ")") { |_, e, _| e }
        }
        calc = Class.new(grammar.parser_class) do
          def parse(src)
            @tokens = src.scan(/\d+|\S/).map { |t| t.match?(/\A\d/) ? [:NUM, t.to_i] : [t, t] }
            do_parse
          end
          def next_token = @tokens.shift || [false, false]
        end
        res = ["1 + 2 * 3", "(1 + 2) * 3 - 4", "2 * (3 + 4) * 5"].map { |s| calc.new.parse(s) }
        err = begin
          calc.new.parse("1 + * 2")
        rescue Racc::ParseError => e
          e.message
        end
        yy = Class.new(grammar.parser_class) do
          def parse(tokens) = yyparse(tokens, :each)
        end.new.parse([[:NUM, 6], ["*", "*"], [:NUM, 7], [false, false]])
        [res, err, yy]
        "#,
    );
}
