# monoruby-hidden-ivars: true

class Enumerator
  include Enumerable
end

# The remaining aliases need their *original* defined on the class, because
# CRuby keeps the original there too (the strict identity check compares the
# owner). monoruby inherits them, so we re-root the original on the class (a
# `super`-forwarding stub preserves behaviour) and then alias.
#
# NOT done here: Complex#quo == Complex#/. CRuby keeps both on Complex as one
# method; in monoruby `quo` (Rational-component result) and the inherited
# Numeric#/ (and the `/` *operator*, which has a separate fast path that is
# itself buggy — e.g. `Complex(1,2) / 2` => `(0+1i)`) are genuinely different
# implementations, so aliasing them changes results. Tracked as an issue.
# (Thread#to_s / #inspect are defined in startup.rb in CRuby's
# `#<Thread:0xADDR status>` format — no override needed here.)

class Enumerator
  # `e + other` — an `Enumerator::Chain` walking `self` then `other`.
  def +(other)
    Enumerator::Chain.new(self, other)
  end

  # `Enumerator.produce(initial = nil) { |prev| ... }` — an enumerator
  # that yields `initial` (or, when omitted, the first block result) and
  # then repeatedly the block applied to the previous value. Infinite
  # unless the block raises StopIteration.
  def self.produce(*init, **kw, &block)
    raise ArgumentError, "no block given" unless block
    if init.size > 1
      raise ArgumentError, "wrong number of arguments (given #{init.size}, expected 0..1)"
    end
    unknown = kw.keys.reject { |k| k == :size }
    unless unknown.empty?
      raise ArgumentError,
            "unknown keyword#{'s' if unknown.size > 1}: #{unknown.map { |k| k.inspect }.join(', ')}"
    end
    # The size is read the way `Enumerator.new(size)` reads it.
    sized = Enumerator.new(kw.key?(:size) ? kw[:size] : Float::INFINITY) { }
    producer = Producer.new
    producer.__producer_set(block, !init.empty?, init[0])
    producer.to_enum(:each) { sized.size }
  end

  # What `Enumerator.produce` enumerates: `each` yields the initial
  # value, when there is one, and then what the block makes of the
  # previous value, for ever.
  class Producer
    def __producer_set(block, has_init, init)
      @__proc = block
      @__has_init = has_init
      @__init = init
    end

    def each
      block = @__proc
      raise ArgumentError, "uninitialized producer" unless block
      has_value = @__has_init
      value = @__init
      # `loop` swallows a StopIteration, the block's or the caller's,
      # which is how CRuby's `producer_each` terminates.
      loop do
        yield value if has_value
        has_value = true
        value = block.call(value)
      end
    end
  end

  # The Cartesian product of the given enumerables, as a lazily-iterated
  # `Enumerator::Product`. With a block, iterates immediately and returns
  # nil.
  def self.product(*enums, **kw, &block)
    unless kw.empty?
      raise ArgumentError, "unknown keywords: #{kw.keys.map { |k| k.inspect }.join(', ')}"
    end
    product = Enumerator::Product.new(*enums)
    return product unless block
    product.each(&block)
    nil
  end

  # `Enumerator::Product.new(a, b, ...)` enumerates the Cartesian product
  # of its arguments, yielding one Array per combination, rightmost
  # element varying fastest. Members are walked with `#each_entry` (as in
  # CRuby), so multi-value yields arrive gathered and an argument that
  # does not respond to it raises NoMethodError at iteration time — never
  # at construction time.
  #
  # It subclasses Enumerator and initializes the inherited payload to
  # "call `#__product_each` on myself", so `#next` / `#peek` work through
  # the usual external-iteration machinery.
  class Product < Enumerator
    # As on a Chain (`builtins/enumerable.rb`).
    undef_method :next, :peek, :next_values, :peek_values, :feed

    def initialize(*enums)
      @__enums = enums
      __enum_init_method__(self, :__product_each, [], -> { size })
      self
    end
    private :initialize

    private def initialize_copy(other)
      # Self-copy is a no-op — checked before the frozen test, since
      # CRuby allows `frozen.send(:initialize_copy, frozen)`.
      return self if other.equal?(self)
      if __frozen?
        raise FrozenError, "can't modify frozen #{self.class}"
      end
      unless other.instance_of?(self.class)
        raise TypeError, "initialize_copy should take same class object"
      end
      enums = other.__send__(:__product_enums)
      raise ArgumentError, "uninitialized product" if enums.nil?
      @__enums = enums
      __enum_init_method__(self, :__product_each, [], -> { size })
      self
    end

    def each(&block)
      return __sized_enum(:each, :size) unless block
      enums = @__enums
      raise ArgumentError, "uninitialized product" if enums.nil?
      __product_each_i(enums, 0, [], &block)
      self
    end

    # The members, for `initialize_copy` to take from the original.
    private def __product_enums
      @__enums
    end

    # `each`'s inherited-payload entry point (see the class comment).
    private def __product_each(&block)
      each(&block)
    end

    private def __product_each_i(enums, i, acc, &block)
      if i == enums.size
        block.call(acc.dup)
      else
        enums[i].each_entry do |e|
          acc.push(e)
          __product_each_i(enums, i + 1, acc, &block)
          acc.pop
        end
      end
    end

    # Product of the member sizes. A zero anywhere wins outright (the
    # product is empty however infinite the other members are); after
    # that, a nil or infinite member propagates, and a member whose size
    # is neither an Integer nor infinite (NaN, a Symbol, 1.0, …) makes
    # the whole size unknown.
    def size
      enums = @__enums
      return nil if enums.nil?
      sizes = []
      enums.each do |e|
        s = __check_funcall(e, :size, nil)
        return 0 if s == 0
        sizes << s
      end
      total = 1
      sizes.each do |s|
        return s if s.nil?
        return s if s.is_a?(Float) && s.infinite?
        return nil unless s.is_a?(Integer)
        total *= s
      end
      total
    end

    def rewind
      enums = @__enums
      return self if enums.nil?
      enums.each { |e| __check_funcall(e, :rewind, nil) }
      self
    end

    def inspect
      enums = @__enums
      return __sprintf_repr("#<#{self.class}: uninitialized>") if enums.nil?
      guard = (Thread.current[:__product_inspect] ||= [])
      return __sprintf_repr("#<#{self.class}: ...>") if guard.include?(object_id)
      guard.push(object_id)
      begin
        __sprintf_repr("#<#{self.class}: #{enums.inspect}>")
      ensure
        guard.pop
      end
    end
  end
end

class Enumerator
  # `e.with_index(offset = 0) { |x, i| … }` — CRuby's
  # `enumerator_with_index`: the source runs with a block that packs what
  # it yields into one value and hands it on with the running index.
  #
  # The general form of that is native (`__with_index`: the source is
  # called with an adapter block, which costs two trips through the
  # interpreter's generic call paths per element). When the source is a
  # builtin iterator written in Ruby that yields one value at a time
  # (`__direct_source`: `Array#each`, `Array#map`, an arithmetic
  # sequence's `each`), it is called here instead, with a block of this
  # method's own — a call the JIT inlines together with both blocks, so
  # `ary.each.with_index { }` compiles to the loop `ary.each_with_index { }`
  # is (#2020).
  def with_index(offset = (omitted = true; nil), &block)
    unless __block_given?
      # The Enumerator records the argument as given, and only when one
      # was given; it is converted when the block form runs (#2034).
      return omitted ? __sized_enum(:with_index, :size) : __sized_enum(:with_index, :size, offset)
    end
    # `NIL_P(memo) ? 0 : rb_to_int(memo)`
    i = offset.nil? ? 0 : __to_int(offset)
    # 1: `Array#each`, 2: `Array#map`, 3: this sequence's `each`
    # (`DirectSource` in src/builtins/enumerator.rs).
    kind = __direct_source
    if kind == 1
      __source_receiver.each do |x|
        yield x, i
        i += 1
      end
    elsif kind == 2
      __source_receiver.map do |x|
        r = yield x, i
        i += 1
        r
      end
    elsif kind == 3
      each do |x|
        yield x, i
        i += 1
      end
      # What the call that made the sequence answers with a block:
      # `1.step(7, 3) { }` is 1.
      (r = __seq_receiver).nil? ? self : r
    else
      __with_index(i, &block)
    end
  end

  # CRuby roots `each_with_index` on Enumerator as `with_index` with no
  # offset (`enumerator_each_with_index`), so it returns the *source's*
  # return value and rejects arguments — unlike
  # `Enumerable#each_with_index`, which the plain inheritance would
  # otherwise supply.
  def each_with_index(&block)
    # Not a bare delegation: `with_index` would build the Enumerator and
    # record *its* name. CRuby answers `#<Enumerator: …:each_with_index>`.
    return __sized_enum(:each_with_index, :size) unless __block_given?
    # `with_index(0, &block)`, spelled out: handing the block on would
    # put a call the JIT does not inline between it and the loop.
    i = 0
    kind = __direct_source
    if kind == 1
      __source_receiver.each do |x|
        yield x, i
        i += 1
      end
    elsif kind == 2
      __source_receiver.map do |x|
        r = yield x, i
        i += 1
        r
      end
    elsif kind == 3
      each do |x|
        yield x, i
        i += 1
      end
      (r = __seq_receiver).nil? ? self : r
    else
      __with_index(0, &block)
    end
  end

  # `e.with_object(memo) { |x, memo| … }` — as `with_index`, the memo in
  # place of the index, and the memo is what it answers.
  def with_object(memo, &block)
    return __sized_enum(__frame_this_func, :size, memo) unless __block_given?
    kind = __direct_source
    if kind == 1
      __source_receiver.each { |x| yield x, memo }
    elsif kind == 2
      __source_receiver.map { |x| yield x, memo }
    elsif kind == 3
      each { |x| yield x, memo }
    else
      __with_object(memo, &block)
    end
    memo
  end
  # One method under two names, as in CRuby (overrides Enumerable's).
  __define_twin :each_with_object, :with_object

  # The object behind `Enumerator.new { |y| ... }`; `each` runs the body.
  # `Enumerator#initialize` (src/builtins/enumerator.rs) makes one without
  # calling `new`.
  class Generator
    include Enumerable

    # A C struct in CRuby, with no `_dump_data`: `Marshal.dump` refuses it.
    @__no_dump_data = true

    protected attr_reader :__proc

    # The body is the block or, with one argument, that Proc.
    def initialize(*args, &block)
      if args.empty?
        raise LocalJumpError, "no block given" unless block
        proc = block
      else
        unless args.size == 1
          raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 1)"
        end
        proc = args[0]
        unless Proc === proc
          raise TypeError, "wrong argument type #{proc.class} (expected Proc)"
        end
        warn "given block not used", uplevel: 0 if block
      end
      if __frozen?
        raise FrozenError.new("can't modify frozen #{self.class}: #{inspect}", receiver: self)
      end
      @__proc = proc
    end

    private def initialize_copy(other)
      return self if other.equal?(self)
      super
      unless (proc = other.__proc)
        raise ArgumentError, "uninitialized generator"
      end
      @__proc = proc
      self
    end

    # The body runs on the caller's stack: only external iteration
    # (`#next` / `#peek`) has to suspend it, and that fiber is the
    # Enumerator's. The arguments reach the body after the yielder;
    # `Enumerator::Lazy`'s head stage passes `#force`'s through this way.
    #
    # The yielder can outlive this call or be reached through a binding, so
    # it holds the consumer's block as a Proc from the start.
    def each(*args, &block)
      unless (body = @__proc)
        raise ArgumentError, "uninitialized generator"
      end
      y = Yielder.__for(block)
      # Without a splat the JIT compiles the call in line.
      args.empty? ? body.__call(y) : body.__call(y, *args)
    end
    # Keywords reach the body as keywords (`RB_PASS_CALLED_KEYWORDS`): they
    # stand flagged at the end of `args`, and its splat takes them out. A
    # `**kw` parameter would cost every call that has none.
    ruby2_keywords :each
  end

  class Yielder
    # A C struct in CRuby, with no `_dump_data`: `Marshal.dump` refuses it.
    @__no_dump_data = true

    # Exactly one value, and the yielder itself as the answer, so that
    # `y << 1 << 2` chains; the block's own value is what `yield` returns.
    def <<(value)
      __no_block unless (block = @__proc)
      block.__call(value)
      self
    end

    # `obj.each(&yielder)` — CRuby's `yielder_to_proc` wraps the yielder
    # so it can stand in for a block.
    def to_proc
      # CRuby's own definition: a lambda that hands `yield` its
      # arguments and its keywords as they came. (A lambda literal with
      # `*args, **kw` builds a Hash per call.)
      method(:yield).to_proc
    end
  end
end
