# frozen_string_literal: true
#
# Ripper for monoruby: prism's Ripper translation layer.
#
# CRuby's Ripper is the parser's own event stream and lives in `ripper.so`;
# monoruby parses with prism. The prism gem ships
# `Prism::Translation::Ripper` (pure Ruby): it parses the source with
# `Prism.parse` (see `stdlib/prism/prism.rb`) and walks the tree
# dispatching the Ripper events, with the same class-level API
# (`Ripper.parse` / `lex` / `sexp` / `sexp_raw` / `lex_state_name`), the
# `PARSER_EVENTS` / `SCANNER_EVENTS` tables, `SexpBuilder` /
# `SexpBuilderPP` and `Ripper::Lexer`. This is what the gem's own
# `prism/translation/ripper/shim` does.
#
# It is a translation, not the parser's event stream: a few events are
# not dispatched (`on_sp`, `on_nl`, `on_op`, `on_kw`, the delimiters; see
# the header of `prism/translation/ripper.rb`), so a subclass that counts
# on those sees fewer callbacks than under CRuby, and `#lineno` /
# `#column` answer the initial position rather than nil before `#parse`.
# The syntax errors among the elements of `Ripper::Lexer#scan`, which the
# gem omits, are added by `ripper/lexer_errors.rb`.

require "prism"
require "prism/translation/ripper"
require "prism/translation/ripper/sexp"
require "prism/translation/ripper/lexer"
require "ripper/lexer_errors"

Ripper = Prism::Translation::Ripper

class Prism::Translation::Ripper
  # `RIPPER_VERSION` of CRuby's `ext/ripper/ripper_init.c`, a US-ASCII
  # string that is not frozen there either.
  Version = "0.1.0".dup.force_encoding(Encoding::US_ASCII)

  # CRuby's Ripper reports parse.y's wording, which differs from prism's
  # for some diagnostics; `on_parse_error` receives the parse.y text for
  # the error types listed here (keyed by prism's error type).
  PARSE_Y_ERROR_MESSAGES = {
    def_endless_setter: "setter method cannot be defined in an endless method definition",
  }.freeze

  module ParseYErrorMessages # :nodoc:
    def result
      @result ||= begin
        result = super
        if result.errors.any? { |error| PARSE_Y_ERROR_MESSAGES.key?(error.type) }
          # prism >= 2.0 parses with `freeze: true` here, so the result
          # and its error list are frozen: rebuild them.
          errors = result.errors.map do |error|
            message = PARSE_Y_ERROR_MESSAGES[error.type]
            next error unless message
            Prism::ParseError.new(error.type, message, error.location, error.level)
          end
          result = Prism::ParseResult.new(
            result.value, result.magic_comments, result.data_loc, errors.freeze,
            result.warnings, result.continuable?, result.source
          ).freeze
        end
        result
      end
    end
    private :result
  end
  prepend ParseYErrorMessages
end
