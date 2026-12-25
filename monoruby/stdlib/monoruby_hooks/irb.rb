# frozen_string_literal: true

# Loaded by monoruby right after irb's `irb/ruby-lex.rb`
# (`Executor::run_load_hooks`), whichever copy of the gem that was.
#
# irb asks CRuby's VM two things. Up to 1.17 it finds out whether what has
# been typed is complete, still open or wrong from the SyntaxError of
# `RubyVM::InstructionSequence.compile` (`RubyLex#check_code_syntax`;
# monoruby reports `RUBY_ENGINE` as "ruby", so irb's branch for the other
# implementations is not taken). And `show_source` takes the source of a
# method that was typed in from `InstructionSequence.of(method).script_lines`
# (`irb/source_finder.rb`).
#
# As with error_highlight (`monoruby_hooks/error_highlight.rb`) this is a
# private constant of irb's own module, not a top-level `RubyVM`, which
# libraries take to mean CRuby's VM. `defined?(RubyVM.keep_script_lines)`
# stays false through it: a body keeps its source here in any case.
module IRB
  module RubyVM
    class InstructionSequence
      # Parses *source*, and that is all: irb looks at the exception only.
      def self.compile(source, file = nil, _path = nil, line = 1, *, **)
        ::Kernel.__check_syntax(source, file || "<compiled>", line || 1)
      end

      def self.of(body)
        id = ::Kernel.__iseq_of(body)
        id && new(id)
      end

      def initialize(id)
        @id = id
      end

      def script_lines
        ::Kernel.__iseq_script_lines(@id)
      end
    end
  end
  private_constant :RubyVM
end
