class Set
  include Enumerable

  def initialize(enum = nil, &block)
    # Once per object: a second call raises "cannot reinitialize set"
    # (`set_i_initialize`, #2722).
    __initialize_once
    if nil.equal?(enum)
      # empty set
    elsif Array === enum
      # `set_initialize` walks an Array's storage, whatever its class's
      # `each` (#2219): Array's own `each`, under the name array.rb
      # keeps it by.
      if block
        enum.__send__(:__builtin_each) { |o| add(block.call(o)) }
      else
        enum.__send__(:__builtin_each) { |o| add(o) }
      end
    elsif enum.respond_to?(:each_entry)
      if block
        enum.each_entry { |o| add(block.call(o)) }
      else
        enum.each_entry { |o| add(o) }
      end
    elsif enum.respond_to?(:each)
      if block
        enum.each { |o| add(block.call(o)) }
      else
        enum.each { |o| add(o) }
      end
    else
      raise ArgumentError, "value must be enumerable"
    end
    self
  end
  private :initialize

  # Set#each
  # each {|o| ... } -> self / each -> Enumerator
  #
  # In Ruby for the reason `Hash#each_key` is: a hot call site specializes
  # the method and inlines the block into the yield, where a native `each`
  # called the block through the generic invoker for every member (and
  # every `Enumerable` method of a Set runs on top of this one). The walk
  # is CRuby's `set_iter`: by position over the live table. A member
  # deleted meanwhile is tombstoned in place, so one not yet reached is
  # skipped and positions stay stable. The iteration reference held
  # across the yields makes *adding* a member raise, so the table never
  # grows under the walk and its bound is read once; where the block
  # emptied the set (`clear`), `__live_at` answers false for what is
  # left of the range.
  def each
    return __sized_enum(:each, :__size) unless __block_given?
    guard = __iter_begin
    begin
      i = 0
      bound = __entry_count
      while i < bound
        yield __key_at(i) if __live_at(i)
        i += 1
      end
    ensure
      __iter_end(guard)
    end
    self
  end

  # The receiver itself, unless it is an instance of a subclass or a class,
  # arguments (both deprecated) or a block ask for another Set.
  def to_set(klass = (none = true; ::Set), *args, &block)
    if none
      return self if __instance_of?(::Set) && !__block_given?
    else
      __warn_deprecated_caller "warning: passing arguments to Set#to_set is deprecated"
      if ::Set.equal?(klass) && args.empty? && __instance_of?(::Set) && !__block_given?
        return self
      end
    end
    klass.new(self, *args, &block)
  end

  # The members the operators and `merge` take from an argument that is
  # neither a Set nor an Array (`set_merge_enum_into`, `enum_method_id`):
  # what its `each_entry` yields, or its `each` where it is no Enumerable.
  private def __members_of(enum)
    buf = []
    if enum.respond_to?(:each_entry)
      enum.each_entry { |o| buf << o }
    elsif enum.respond_to?(:each)
      enum.each { |o| buf << o }
    else
      raise ArgumentError, "value must be enumerable"
    end
    buf
  end
end

# True alias required by ruby/spec's strict
# `Klass.instance_method(:a) == Klass.instance_method(:b)` identity checks
# (the 2026-06 "rely less on shared examples" refactoring wave). The
# aliased original must already be defined (natively or above) by now.

class Set
  alias < proper_subset?
  alias > proper_superset?
  alias << add
  alias eql? ==
  # The rest of what `Init_Set` defines with `rb_define_alias`, so that
  # `Method#original_name` and `#inspect` name the original
  # (`#<UnboundMethod: Set#===(include?)(_)>`, #2017).
  alias === include?

  # Set#intersect? / #disjoint?
  #
  # `set_i_intersect`: with a Set, whether the two share a member; with
  # any other Enumerable, `other.any?(self)`, the Set being the pattern
  # (`===` is `include?`), and that call's own answer. So the argument is
  # walked only as far as the first member found, and one without an end
  # answers when it has one (#2877). Anything else is no enumerable,
  # whether it has `each` or not.
  def intersect?(other)
    # `Module#===` and not `is_a?`, which is the argument's to redefine
    # (ruby/spec's Set-like object answers true for Set).
    if ::Set === other
      __intersect_set?(other)
    elsif ::Enumerable === other
      other.any?(self)
    else
      raise ArgumentError, "value must be enumerable"
    end
  end

  def disjoint?(other)
    !intersect?(other)
  end
  alias member? include?
  alias + |
  alias union |
  alias <= subset?
  alias >= superset?
  alias difference -
  alias intersection &
  alias filter! select!
  alias map! collect!
  alias length size
  alias to_s inspect
end

# Subclassing Set directly brings in the compatibility layer for code
# written against the pre-4.0 pure-Ruby Set (`set_s_inherited` in
# CRuby's set.c, #2044): the subclass includes
# `Set::SubclassCompatible` and extends its `ClassMethods`, so that
# `MySet[...]` and `MySet.new(enum)` go through the subclass's own
# `initialize` / `add`. `Set::CoreSet` is created before the hook, so
# it (and what inherits from it) opts out.
class Set
  class CoreSet < Set
  end

  class << self
    def inherited(subclass)
      if equal?(Set)
        require "set/subclass_compatible"
        subclass.include(SubclassCompatible)
        subclass.extend(SubclassCompatible::ClassMethods)
      end
      nil
    end
    private :inherited
  end
end
