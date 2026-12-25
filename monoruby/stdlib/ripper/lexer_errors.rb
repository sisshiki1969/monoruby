# frozen_string_literal: true
#
# The syntax errors of `Ripper::Lexer`, which prism's translation layer
# leaves out (`Prism::Translation::Ripper::Lexer#parse`: "Errors are
# omitted"). CRuby's lexer has them twice: `#errors` lists them, and
# `#scan` puts each before the token it was found at, as an element with a
# message (`on_parse_error`, `compile_error`, `on_assign_error`, ...). irb
# colours its input by them, and tells from their messages an error that
# more input would mend ("... meets end of file", "unexpected
# end-of-input") from one that it would not.
#
# The errors are prism's, told in parse.y's words. The two parsers recover
# from an error differently, so a source with several can have others past
# the first one, and what parse.y expected instead is said only where
# prism says it.

class Prism::Translation::Ripper::Lexer
  # Prism's errors of one source as `Elem`s.
  class ErrorElems # :nodoc:
    # The literals left open at the end of the source.
    UNTERMINATED = {
      string_literal_eof: "string",
      string_interpolated_term: "string",
      xstring_term: "string",
      xstring_interpolated_term: "string",
      symbol_term_dynamic: "string",
      symbol_term_interpolated: "string",
      regexp_term: "regexp",
      list_i_lower_term: "list",
      list_i_upper_term: "list",
      list_w_lower_term: "list",
      list_w_upper_term: "list",
      invalid_percent_eof: "quoted string",
    }.freeze

    # What the scanner finds wrong, not the parser.
    SCANNER_ERROR = /\A(?:invalid_(?:number_underscore|escape|character|multibyte|variable|percent)|escape_|incomplete_)|_bare\z/

    # How parse.y calls a token that has no name of its own.
    TOKEN_NAMES = {
      on_int: "integer literal",
      on_float: "float literal",
      on_rational: "rational literal",
      on_imaginary: "imaginary literal",
      on_CHAR: "character literal",
      on_ident: "local variable or method",
      on_const: "constant",
      on_ivar: "instance variable",
      on_cvar: "class variable",
      on_gvar: "global variable",
      on_backref: "back reference",
      on_label: "label",
      on_tstring_beg: "string literal",
      on_backtick: "backtick literal",
      on_regexp_beg: "regexp literal",
      on_symbeg: "symbol literal",
      on_words_beg: "word list",
      on_qwords_beg: "verbatim word list",
      on_symbols_beg: "symbol list",
      on_qsymbols_beg: "verbatim symbol list",
      on_nl: "'\\n'",
      on_ignored_nl: "'\\n'",
      on_semicolon: "';'",
    }.freeze

    BLANK = %i[on_sp on_nl on_ignored_nl on_comment on_embdoc_beg on_embdoc on_embdoc_end].freeze

    def initialize(source, tokens, first_line)
      @source = source
      @first_line = first_line
      @line_starts = [0]
      source.each_line { |line| @line_starts << @line_starts.last + line.bytesize }
      # Prism has an empty token where a missing closer would be.
      @tokens = tokens.reject { |elem| elem.tok.empty? }.sort_by { |elem| offset(elem) }
    end

    def convert(errors)
      @elems = []
      @seen = {}
      # What is wrong at the end of the source, as far as it is known.
      @at_end = nil
      @open = nil
      errors.each { |error| convert_error(error) }
      add_end_error
      @elems
    end

    private

    def convert_error(error)
      type = error.type
      message = error.message
      start = error.location.start_offset
      case
      when what = UNTERMINATED[type]
        add_unterminated(what)
      when type == :embdoc_term
        add_last(:compile_error, "embedded document meets end of file")
      when type == :heredoc_term
        @literal = true
        add_slice(:compile_error, error.location, message.delete_prefix("unterminated heredoc; "))
      when type == :regexp_parse_error
        close = @tokens.find { |elem| elem.event == :on_regexp_end && offset(elem) >= start }
        add_empty(close ? offset(close) + close.tok.bytesize : start, close || token_at(start), message)
      when type == :invalid_symbol
        add_label(start, message)
      when type.start_with?("argument_no_forwarding_")
        after = next_token(error.location.end_offset)
        text = message[/no anonymous .*/] || message
        after ? add(:compile_error, after, text) : add_empty(@source.bytesize, @tokens.last, text)
      when type.start_with?("expression_not_writable_")
        target = @tokens.reverse_each.find { |elem| offset(elem) < start && !BLANK.include?(elem.event) }
        add(:on_assign_error, target || token_at(start), message)
      when type == :expression_not_writable
        add_unexpected(token_at(start), "end-of-input")
        @not_writable = next_token(error.location.end_offset)
      when type == :write_target_in_method
        add(:on_assign_error, token_at(start), message)
      when type == :alias_argument_numbered_reference
        add(:on_alias_error, token_at(start), message[/can't make alias.*/] || message)
      when type.start_with?("argument_formal_")
        add(:on_param_error, token_at(start), message.delete_prefix("invalid formal argument; "))
      when type.end_with?("class_name", "module_name") && token_at(start)&.event != :on_kw
        add(:on_class_name_error, token_at(start), "class/module name must be CONSTANT")
      when type == :incomplete_question_mark
        add(:compile_error, token_at(start), "incomplete character syntax")
      when SCANNER_ERROR.match?(type)
        add(:compile_error, token_at(start), message)
      when type.start_with?("invalid_number_")
        add(:on_parse_error, token_at(start), message[/numeric literal without digits/] || message)
      when message.start_with?("unexpected end-of-input")
        @at_end ||= expected(message) || true
      when type == :write_target_unexpected
        # `a,` alone is `a, b` without its `=` as well.
        comma = next_token(error.location.end_offset)
        if comma&.tok == "," && comma.equal?(@tokens.reverse_each.find { |elem| !BLANK.include?(elem.event) })
          @at_end ||= "="
        else
          expected_after(error, "=")
        end
      when type.end_with?("class_name", "module_name", "alias_argument", "undef_argument") && !next_token(error.location.end_offset)
        @at_end ||= true
      when type == :symbol_invalid
        expected_after(error, "literal content")
      when message.start_with?("unexpected")
        return add_slice(:on_parse_error, error.location, unexpected("backslash", nil)) if error.location.slice == "\\"
        token = token_at(start)
        token = next_token(start) if token&.event == :on_sp
        # Prism goes on with the right side of an assignment to what
        # cannot be assigned to as a statement of its own.
        return if type == :expect_eol_after_statement && token.equal?(@not_writable)
        add_unexpected(token, expected(message))
      when message.start_with?("expected")
        # At the word that opened what is not closed. If nothing else is
        # wrong, it is the end of the source that is.
        if error.location.length > 0 && type.match?(/_term(?:_|\z)|\Acase_missing_conditions\z/)
          @open ||= expected(message) || true
        else
          expected_after(error, expected(message))
        end
      else
        # `Invalid break`, `duplicated argument name`, ...
        add(:on_parse_error, token_at(start), message)
      end
    end

    # An error found after its location: at the token that is there, or at
    # the end of the source.
    def expected_after(error, expected)
      if token = next_token(error.location.end_offset)
        add_unexpected(token, expected)
      else
        @at_end ||= expected || true
      end
    end

    def add_end_error
      return if @literal || @tokens.empty?
      return unless @at_end || @open && @elems.none? { |elem| elem.event == :on_parse_error }
      # The parser reports nothing until it has gone on for three tokens
      # after an error.
      if last = @elems.reverse_each.find { |elem| elem.event == :on_parse_error }
        rest = @tokens.count { |elem| offset(elem) > offset(last) && !BLANK.include?(elem.event) }
        return if rest < 3
      end
      expecting = [@at_end, @open].find { |what| String === what && what != "end" }
      add_last(:on_parse_error, unexpected("end-of-input", expecting))
    end

    def add_unterminated(what)
      @literal = true
      add_last(:compile_error, "unterminated #{what} meets end of file") if @elems.none? { |elem| elem.message.end_with?("meets end of file") }
    end

    def add_unexpected(token, expected)
      return unless token
      name = TOKEN_NAMES[token.event]
      add(:on_parse_error, token, unexpected(name || quoted(token.tok), expected))
    end

    def unexpected(name, expected)
      expected = quoted(expected) if expected && !expected.match?(/\A(?:end-of-input|literal content)\z/)
      "syntax error, unexpected #{name}#{", expecting #{expected}" if expected}"
    end

    # `'*'`, `'end'`, but `&&`.
    def quoted(tok)
      tok.match?(/\A(?:\w+|.)\z/) ? "'#{tok}'" : tok
    end

    # What prism's message says was expected.
    def expected(message)
      return "end-of-input" if message.end_with?("expecting end-of-input")
      message[/\bexpected (?:a|an|a matching|the block parameters to end with) `(\S+?)`/, 1]
    end

    def add_last(event, message)
      add(event, @tokens.last, message)
    end

    def add(event, token, message)
      push(event, token.pos.dup, token.tok, token.state, message) if token
    end

    def add_empty(at, token, message)
      push(:compile_error, position(at), "", token.state, message) if token
    end

    def add_slice(event, location, message)
      token = token_at(location.start_offset)
      push(event, position(location.start_offset), location.slice, token.state, message) if token
    end

    # The whole of `"\xAE":`, quotes and colon included.
    def add_label(at, message)
      from = @tokens.rindex { |elem| offset(elem) <= at && elem.event == :on_tstring_beg }
      to = from && @tokens.index { |elem| offset(elem) >= at && %i[on_label_end on_tstring_end].include?(elem.event) }
      return add(:on_parse_error, token_at(at), message) unless to
      first = @tokens[from]
      push(:on_parse_error, first.pos.dup, @tokens[from..to].map(&:tok).join, first.state, message)
    end

    # One error for a token, the first.
    def push(event, pos, tok, state, message)
      return if @seen[pos]
      @seen[pos] = true
      @elems << Elem.new(pos, event, tok, state.to_int, message)
    end

    def offset(elem)
      @line_starts[elem.pos[0] - @first_line] + elem.pos[1]
    end

    def position(at)
      line = @line_starts.rindex { |start| start <= at }
      line -= 1 if line > 0 && line == @line_starts.size - 1
      [line + @first_line, at - @line_starts[line]]
    end

    # The token the byte *at* is in.
    def token_at(at)
      @tokens.reverse_each.find { |elem| offset(elem) <= at }
    end

    # The first token from the byte *at* on that is not blank.
    def next_token(at)
      @tokens.find { |elem| offset(elem) >= at && !BLANK.include?(elem.event) }
    end
  end
  private_constant :ErrorElems

  attr_reader :errors

  # The tokens in the order of the source, without the errors.
  def parse(raise_errors: false)
    source = @source
    result = Prism.lex_compat(source, filepath: filename, line: lineno, version: "current", encoding: source.encoding)
    tokens = result.value.map { |pos, event, tok, state| Elem.new(pos, event, tok, state.to_int) }
    @errors =
      if result.errors.empty?
        []
      else
        ErrorElems.new(source, tokens, lineno).convert(result.errors)
      end
    if raise_errors && !@errors.empty?
      raise SyntaxError, @errors.map(&:message).join(" ;")
    end
    tokens
  end

  def lex(**kw)
    parse(**kw).map(&:to_a)
  end

  def tokenize(**kw)
    parse(**kw).map(&:tok)
  end

  # The tokens with the errors among them, each before the token it was
  # found at.
  def scan(**kw)
    tokens = parse(**kw)
    return tokens if @errors.empty?
    (@errors + tokens).each_with_index.sort_by { |elem, i| [*elem.pos, elem.message ? -1 : 0, i] }.map(&:first)
  end
end

class Prism::Translation::Ripper
  def self.lex(src, filename = "-", lineno = 1, **kw)
    Lexer.new(src, filename, lineno).lex(**kw)
  end

  def self.tokenize(src, filename = "-", lineno = 1, **kw)
    Lexer.new(src, filename, lineno).tokenize(**kw)
  end
end
