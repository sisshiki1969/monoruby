# frozen_string_literal: true

# `continuation` stand-in for monoruby.
#
# CRuby's continuation.so defines `Continuation` and `Kernel#callcc`.
# monoruby has no continuations, but a library that requires this file
# and reaches `callcc` only on a rare path must still load: `callcc`
# warns as CRuby's does and yields a Continuation, and calling that
# Continuation, which would have to rewind the stack, raises.
class Continuation
  class << self
    undef_method :new
  end

  def call(*)
    raise NotImplementedError, "Continuation#call is not supported on monoruby"
  end
  alias [] call
end

module Kernel
  def callcc
    warn "callcc is obsolete; use Fiber instead", uplevel: 1
    yield Continuation.allocate
  end
  module_function :callcc
end
