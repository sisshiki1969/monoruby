# frozen_string_literal: true

# Loaded by monoruby right after the debug gem's `debug/session.rb`
# (`Executor::run_load_hooks`), whichever copy of the gem that was.
#
# The debugger finds the code a breakpoint goes into through instruction
# sequences: `ObjectSpace.each_iseq`, which on CRuby the gem's own
# debug.so defines (`iseq_collector.c`), and `RubyVM::InstructionSequence`.
# Its extconf.rb builds that part only `if defined? RubyVM`, and monoruby
# has no `RubyVM` (libraries take it to mean CRuby's VM), so the C
# extension it builds here has neither. What stands for an instruction
# sequence here is `TracePoint::InstructionSequence`
# (`builtins/tracepoint.rb`), which already answers what session.rb would
# otherwise add to `RubyVM::InstructionSequence` (`traceable_lines_norec`,
# `type`, `first_line`, ...).

module ObjectSpace
  # Every instruction sequence there is, as debug.so's `each_iseq`.
  def self.each_iseq(&blk)
    return to_enum(:each_iseq) unless blk
    ::TracePoint::InstructionSequence.__each(&blk)
  end

  def self.count_iseq
    each_iseq.count
  end
end

module DEBUGGER__
  # `RubyVM::InstructionSequence.of(block)` of `DEBUGGER__.step_in`. A
  # private constant of the gem's own module, as error_highlight's
  # `RubyVM` is (`monoruby_hooks/error_highlight.rb`): every reference to
  # it is inside `module DEBUGGER__`, and nothing outside sees it.
  # `defined?(RubyVM.keep_script_lines)` stays false through it, so the
  # gem keeps the sources of `eval`s itself (`TracePoint#eval_script`).
  module RubyVM
    InstructionSequence = ::TracePoint::InstructionSequence
  end
  private_constant :RubyVM
end
