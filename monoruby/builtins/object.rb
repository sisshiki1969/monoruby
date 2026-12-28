class Object
  # NOTE: no `def initialize` here — the default constructor is
  # `BasicObject#initialize` (see basic_object.rb), matching CRuby's
  # owner and its strict arity (`Object.new(1)` raises ArgumentError).
  # Spelling it `def initialize(...)` anywhere would silently accept any
  # arguments and defeat the JIT's forwarding specialization for
  # argument-less `Class#new`.
end

# `Kernel`'s, as in CRuby: `Kernel.instance_method(:then)` finds them.
module Kernel
  def itself
    self
  end

  def then
    return __sized_enum(:then, 1) unless __block_given?
    yield self
  end
  alias yield_self then
end
