# frozen_string_literal: true

# power_assert draws the values of an assertion's sub-expressions under
# the failing line (test-unit's `assert { }`). It is written against
# CRuby's VM in two ways monoruby cannot serve:
#
# - While it loads it calls `RubyVM::InstructionSequence.compile` (a
#   syntax check, and `using` compiled once to clear the method cache)
#   and sets `RubyVM::InstructionSequence.compile_option`. monoruby has no
#   `RubyVM`: libraries take the constant to mean CRuby's VM.
# - It reads the values from the `:return` / `:c_return` events of the
#   calls in the block, and turns CRuby's specialized instructions off to
#   get one for every operator. monoruby raises no such event for the
#   builtins it dispatches inline, so with a `RubyVM` stand-in the diagram
#   of `assert { x + 1 == s.size * 2 }` shows no value at all and that of
#   `assert { a.map { }.include?(7) }` only `a` and `a.map { }`.
#
# The gem's own answer on a Ruby it cannot work with is a LoadError from
# `require "power_assert"` (its first lines raise "Fully compatible
# TracePoint API required"), and test-unit, the one library that requires
# it by default, rescues that and reports a failed `assert { }` without
# the diagram. So this file, which `require "power_assert"` finds ahead of
# the gem's, raises that LoadError instead of the NameError the gem would
# run into (#2600).
error = LoadError.new("power_assert needs RubyVM::InstructionSequence and a :c_return event for every operator, which monoruby does not have")
error.instance_variable_set(:@path, "power_assert")
raise error
