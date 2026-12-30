# monoruby-hidden-ivars: true
# monoruby-block-procs: true
#
# Enumerator::Lazy — a chain of *pending* transformations over a source
# enumerable.
#
# Representation
# --------------
# A Lazy is a real Enumerator (ENUMERATOR-backed RValue, class
# `Enumerator::Lazy`), so the inherited `#next`, `#peek`, `#rewind` and
# `#size` work on it unchanged. Three shapes exist, the first two as in
# CRuby:
#
#   * a Lazy with nothing pending: `Lazy.new` (a Generator whose body is
#     the user's block), `#to_enum` / `#enum_for` and the head
#     `Enumerable#lazy` makes (the Enumerator wraps `obj.meth(*args)`,
#     CRuby's `lazy_to_enum_i`). Its `#each` is `Enumerator#each`;
#   * a *chain*: every operator below answers a new Lazy over the same
#     base — the Lazy with nothing pending the chain started from, or the
#     object itself for the head of `Enumerable#lazy` — with one more
#     stage in its list (`__lazy_add`, CRuby's `lazy_add_method`). A chain
#     runs as ONE walk of the base with ONE block that takes each element
#     through every stage (`Lazy#each` below; CRuby's `lazy_init_yielder`
#     / `lazy_yielder_result`). The generator-per-stage shape this file
#     had before cost three calls the JIT does not inline and two rest
#     Arrays per stage and element (#2627);
#   * `flat_map`'s result, which is not a stage: one element becomes
#     several, so it is a Lazy of its own that flattens what the chain
#     ending in the block yields, and a new chain starts on top of it.
#
# A chain's `#each` runs on the caller's stack, so `Enumerable#first` and
# `take` end the walk with a plain `break` and an infinite source
# terminates.
#
# Value packing
# -------------
# What the base yields is packed once (`rb_enum_values_pack`: nothing ->
# nil, one -> itself, several -> Array) and travels with a flag, `packed`,
# that says it was several values:
#
#   * `map` / `flat_map` / `filter_map` / `take_while` / `drop_while` call
#     their block with the values when the flag is set
#     (`lazyenum_yield_values`), everything else with the one packed value
#     (`lazyenum_call_proc`);
#   * a stage that replaces the value clears the flag, one that passes it
#     on leaves it, and a block-less `with_index` sets it.
class Enumerator
  class Lazy < Enumerator
    # `Lazy.new(obj, size = nil) { |yielder, *values| ... }`
    #
    # A Lazy with nothing pending. The block is invoked once per source
    # yield and decides what (if anything) reaches the yielder.
    def initialize(obj, size = nil, &block)
      raise ArgumentError, "tried to call lazy new without a block" unless block
      @__lazy_source = obj
      # `lazy_initialize` records `:each`; the head `Enumerable#lazy`
      # makes records none, so only `Lazy.new` inspects with `:each`.
      @__lazy_method = :each
      @__lazy_args = nil
      # `*args` are the ones `#each` / `#force` were called with; CRuby's
      # `lazy_init_block` forwards them to the source's `each` too.
      __enumerator_init__(size) do |y, *args|
        obj.each(*args) { |*vals| block.call(y, *vals); nil }
      end
      self
    end

    # ---------------------------------------------------------------
    # internal helpers
    # ---------------------------------------------------------------

    private def __lazy_origin(source, meth, args)
      @__lazy_source = source
      @__lazy_method = meth
      @__lazy_args = args
    end

    # The head `Enumerable#lazy` makes: `obj.each`, nothing pending.
    private def __lazy_head(obj, size)
      @__lazy_source = obj
      @__lazy_method = nil
      @__lazy_args = nil
      @__lazy_base = obj
      __enum_init_method__(obj, :each, [], size)
      self
    end

    # `each(*args)` without a block answered this copy of a Lazy with
    # nothing pending. The arguments are in what it iterates, so a chain
    # on top has to walk the copy, not the source the head knows.
    private def __lazy_more_args(args)
      @__lazy_args = @__lazy_args ? @__lazy_args + args : args
      @__lazy_base = nil
      self
    end

    private def __lazy_fused(source, meth, args, base, chain, empty, size)
      @__lazy_source = source
      @__lazy_method = meth
      @__lazy_args = args
      @__lazy_base = base
      @__lazy_chain = chain
      @__lazy_empty = empty
      # See `__lazy_ends_in_flat_map`; set here because reading a variable
      # an object does not have leaves compiled code.
      @__lazy_to_flat = false
      # External iteration (`next`, `peek`) and the natives that call the
      # payload reach the chain through `each`.
      __enumerator_init__(size) { |y| each { |v| y << v } }
      self
    end

    # CRuby's `lazy_add_method`: a new Lazy over the same base with one
    # more entry in the chain. An entry is three slots: the kind (the
    # number `each` dispatches on), the block, and the stage's argument.
    private def __lazy_add(meth, args, size, kind, blk, memo)
      chain = @__lazy_chain
      if chain
        base = @__lazy_base
        chain = chain + [kind, blk, memo]
      else
        base = @__lazy_base || self
        chain = [kind, blk, memo]
      end
      # `take(0)` never touches the source (`lazy_take_precheck`).
      empty = @__lazy_empty || (kind == 4 && memo == 0)
      lz = Lazy.allocate
      lz.__send__(:__lazy_fused, self, meth, args, base, chain, empty, size)
      lz
    end

    # `f.call(v)` for a Proc `f`, as a yield: the JIT resolves a Proc
    # block at the yield in line, where `Proc#call` is a native call.
    private def __lazy_y1(v)
      yield v
    end

    # A `flat_map` block's result with no element in it (see `each`).
    FLAT_EMPTY = ::Object.new
    private_constant :FLAT_EMPTY

    # `rb_enum_values_pack`.
    private def __lazy_pack(vals)
      if vals.size == 1
        vals[0]
      elsif vals.empty?
        nil
      else
        vals
      end
    end

    # One row of `zip` with companions that are not all Arrays.
    private def __lazy_zip_row(v, cursors)
      row = [v]
      cursors.each do |c|
        row << begin
          c.next
        rescue StopIteration
          nil
        end
      end
      row
    end

    # `flat_map`'s second half: `mapped` is the chain up to and including
    # the block; what it yields is flattened here.
    private def __lazy_flatten(source, meth, mapped)
      @__lazy_source = source
      @__lazy_method = meth
      @__lazy_args = nil
      @__lazy_flat = mapped
      @__lazy_flat_chained = false
      mapped.__send__(:__lazy_ends_in_flat_map)
      @__lazy_base = Lazy.allocate.__send__(:__lazy_flat_base, mapped)
      __enumerator_init__(nil) { |y| each { |v| y << v } }
      self
    end

    # This chain ends in the block of a `flat_map`, and only that
    # `flat_map` walks it.
    private def __lazy_ends_in_flat_map
      @__lazy_to_flat = true
    end

    # What a chain on top of a `flat_map` walks in place of the `flat_map`
    # Lazy. The two differ in what they answer the source of an element
    # (`memo_value` in CRuby): the last value the `flat_map` yielded, but
    # with a chain on top, that value as the chain left it, which is what
    # the chain's block answers. A consumer's block has no say in it.
    private def __lazy_flat_base(mapped)
      @__lazy_flat = mapped
      @__lazy_flat_chained = true
      self
    end

    # A chain runs here, on the caller's stack: one walk of the base with
    # one block, which takes each element through every stage
    # (`lazy_init_yielder` / `lazy_yielder_result`). A Lazy with nothing
    # pending (`Lazy.new`, `to_enum`, the head) is `Enumerator#each`.
    def each(*args)
      chain = @__lazy_chain
      unless chain
        flat = @__lazy_flat
        unless flat && __block_given?
          return super if flat || __block_given? || args.empty?
          return super.__send__(:__lazy_more_args, args)
        end
        chained = @__lazy_flat_chained
        # What this block answers is what `mapped` answers its source;
        # `FLAT_EMPTY` stands for the source's own element.
        flat.each do |r|
          v = FLAT_EMPTY
          if r.is_a?(::Array)
            ary = r
          elsif r.respond_to?(:force) && r.respond_to?(:each)
            # A chain on top sees that several values came.
            r.each do |*es|
              if chained
                v = yield(*es)
              else
                v = __lazy_pack(es)
                yield v
              end
            end
            next v
          elsif (ary = __check_ary(r)).nil?
            v = yield r
            next chained ? v : r
          end
          ary.each do |e|
            v = yield e
            v = e unless chained
          end
          v
        end
        return nil
      end
      return super unless __block_given?
      return nil if @__lazy_empty
      n = chain.size
      st = ::Array.new(n)
      to_flat = @__lazy_to_flat
      @__lazy_base.each do |*vals|
        if vals.size == 1
          v = vals[0]
          packed = false
        elsif vals.empty?
          v = nil
          packed = false
        else
          v = vals
          packed = true
        end
        skip = false
        brk = false
        i = 0
        while i < n
          kind = chain[i]
          if kind == 0 # map
            f = chain[i + 1]
            given = v
            v = packed ? f.call(*v) : __lazy_y1(v, &f)
            packed = false
          elsif kind == 1 # select
            f = chain[i + 1]
            unless __lazy_y1(v, &f)
              skip = true
              break
            end
          elsif kind == 2 # reject
            f = chain[i + 1]
            if __lazy_y1(v, &f)
              skip = true
              break
            end
          elsif kind == 3 # filter_map
            f = chain[i + 1]
            r = packed ? f.call(*v) : __lazy_y1(v, &f)
            unless r
              skip = true
              break
            end
            v = r
            packed = false
          elsif kind == 4 # take
            r = (st[i] || chain[i + 2]) - 1
            st[i] = r
            brk = true if r == 0
          elsif kind == 5 # take_while
            f = chain[i + 1]
            unless packed ? f.call(*v) : __lazy_y1(v, &f)
              brk = true
              skip = true
              break
            end
          elsif kind == 6 # drop
            r = st[i] || chain[i + 2]
            if r > 0
              st[i] = r - 1
              skip = true
              break
            end
          elsif kind == 7 # drop_while
            unless st[i]
              f = chain[i + 1]
              if packed ? f.call(*v) : __lazy_y1(v, &f)
                skip = true
                break
              end
              st[i] = true
            end
          elsif kind == 8 # with_index
            idx = st[i] || chain[i + 2]
            st[i] = idx + 1
            f = chain[i + 1]
            if f
              f.call(v, idx)
              packed = false
            else
              v = [v, idx]
              packed = true
            end
          elsif kind == 9 # compact
            if v.nil?
              skip = true
              break
            end
          elsif kind == 10 # grep
            unless chain[i + 2] === v
              skip = true
              break
            end
            f = chain[i + 1]
            if f
              v = __lazy_y1(v, &f)
              packed = false
            end
          elsif kind == 11 # grep_v
            if chain[i + 2] === v
              skip = true
              break
            end
            f = chain[i + 1]
            if f
              v = __lazy_y1(v, &f)
              packed = false
            end
          elsif kind == 12 # uniq
            f = chain[i + 1]
            key = f ? __lazy_y1(v, &f) : v
            seen = (st[i] ||= {})
            if seen.key?(key)
              skip = true
              break
            end
            seen[key] = true
          elsif kind == 13 # zip, Arrays only
            k = st[i] || 0
            st[i] = k + 1
            row = [v]
            chain[i + 2].each { |a| row << a[k] }
            v = row
          else # zip
            v = __lazy_zip_row(v, st[i] ||= chain[i + 2].map { |o| o.to_enum })
          end
          i += 3
        end
        r = yield v unless skip
        break if brk
        # What the source's `yield` answers: the value as the chain left
        # it (`lazy_yielder_result`), which for the chain in front of a
        # `flat_map` is up to the flattening.
        if to_flat && !skip
          FLAT_EMPTY.equal?(r) ? given : r
        else
          v
        end
      end
      nil
    end

    private def __lazy_to_int(n)
      __to_int(n)
    end

    # ---------------------------------------------------------------
    # transformations
    # ---------------------------------------------------------------

    def map(&block)
      raise ArgumentError, "tried to call lazy map without a block" unless block
      src = self
      __lazy_add(__frame_this_func, nil, -> { src.size }, 0, block, nil)
    end
    __define_twin :collect, :map

    def flat_map(&block)
      raise ArgumentError, "tried to call lazy flat_map without a block" unless block
      lz = Lazy.allocate
      lz.__send__(:__lazy_flatten, self, __frame_this_func, __lazy_add(nil, nil, nil, 0, block, nil))
      lz
    end
    __define_twin :collect_concat, :flat_map

    def select(&block)
      raise ArgumentError, "tried to call lazy select without a block" unless block
      __lazy_add(__frame_this_func, nil, nil, 1, block, nil)
    end
    __define_twin :filter, :select
    __define_twin :find_all, :select

    def reject(&block)
      raise ArgumentError, "tried to call lazy reject without a block" unless block
      __lazy_add(:reject, nil, nil, 2, block, nil)
    end

    def filter_map(&block)
      raise ArgumentError, "tried to call lazy filter_map without a block" unless block
      __lazy_add(:filter_map, nil, nil, 3, block, nil)
    end

    def grep(pattern, &block)
      __lazy_add(:grep, [pattern], nil, 10, block, pattern)
    end

    def grep_v(pattern, &block)
      __lazy_add(:grep_v, [pattern], nil, 11, block, pattern)
    end

    def compact
      __lazy_add(:compact, nil, nil, 9, nil, nil)
    end

    def uniq(&block)
      __lazy_add(:uniq, nil, nil, 12, block, nil)
    end

    def take(n)
      n = __num2long(n)
      raise ArgumentError, "attempt to take negative size" if n < 0
      src = self
      size = lambda do
        sz = src.size
        if sz.nil? || (sz.is_a?(Integer) && sz < n)
          sz
        else
          n
        end
      end
      __lazy_add(:take, [n], size, 4, nil, n)
    end

    def take_while(&block)
      raise ArgumentError, "tried to call lazy take_while without a block" unless block
      __lazy_add(:take_while, nil, nil, 5, block, nil)
    end

    def drop(n)
      n = __num2long(n)
      raise ArgumentError, "attempt to drop negative size" if n < 0
      src = self
      size = lambda do
        sz = src.size
        if sz.nil? || (sz.is_a?(Float) && sz.infinite?)
          sz
        else
          d = sz - n
          d < 0 ? 0 : d
        end
      end
      __lazy_add(:drop, [n], size, 6, nil, n)
    end

    def drop_while(&block)
      raise ArgumentError, "tried to call lazy drop_while without a block" unless block
      __lazy_add(:drop_while, nil, nil, 7, block, nil)
    end

    def with_index(offset = 0, &block)
      offset = offset.nil? ? 0 : __lazy_to_int(offset)
      src = self
      __lazy_add(:with_index, [offset], -> { src.size }, 8, block, offset)
    end

    def zip(*others, &block)
      return super if block
      all_ary = true
      lists = others.map do |o|
        ary = __check_ary(o)
        if !ary.nil?
          ary
        elsif o.respond_to?(:each)
          all_ary = false
          o
        else
          raise TypeError, "wrong argument type #{o.class} (must respond to :each)"
        end
      end
      src = self
      __lazy_add(:zip, others, -> { src.size }, all_ary ? 13 : 14, nil, lists)
    end

    # `chunk` / `chunk_while` / `slice_*` reuse the `Enumerable`
    # implementations (which stream through an Enumerator) and simply
    # re-wrap the result — CRuby's `lazy_super`.
    def chunk(*args, &block)
      super(*args, &block).lazy
    end

    def chunk_while(&block)
      super(&block).lazy
    end

    def slice_before(*args, &block)
      super(*args, &block).lazy
    end

    def slice_after(*args, &block)
      super(*args, &block).lazy
    end

    def slice_when(&block)
      super(&block).lazy
    end

    # ---------------------------------------------------------------
    # terminals / conversions
    # ---------------------------------------------------------------

    def lazy
      self
    end

    # A plain (non-lazy) Enumerator over the same chain. Declaring it
    # does not iterate anything. It is an Enumerator of this Lazy's
    # `each` (CRuby's `lazy_eager`), not a generator that relays the
    # values: the block reaches the source as it was given, which a
    # `Hash#each` at the far end tells apart (#2836).
    def eager
      src = self
      ::Enumerator.allocate.__send__(:__enum_init_method__, self, :each, [], -> { src.size })
    end

    alias force to_a

    # `to_enum(:map)` must enumerate — not build another pending stage —
    # so for the methods Lazy overrides it targets the *non-lazy*
    # implementation. CRuby keeps the same mapping in
    # `lazy_use_super_method`, pointing at private `_enumerable_*`
    # aliases of the original C functions; these forward to the same
    # place through the owning module's UnboundMethod.
    {
      map: Enumerable, collect: Enumerable, flat_map: Enumerable,
      collect_concat: Enumerable, select: Enumerable, filter: Enumerable,
      filter_map: Enumerable, find_all: Enumerable, reject: Enumerable,
      grep: Enumerable, grep_v: Enumerable, zip: Enumerable,
      take: Enumerable, take_while: Enumerable, drop: Enumerable,
      drop_while: Enumerable, uniq: Enumerable, compact: Enumerable,
      with_index: Enumerator, with_object: Enumerator
    }.each_pair do |name, owner|
      um = owner.instance_method(name)
      if owner == Enumerable && name != :compact
        # CRuby's own `_enumerable_*` (`rb_define_alias` of Enumerable's
        # method, made before Lazy overrides it): the original name is the
        # Enumerable method's.
        define_method(:"_enumerable_#{name}", um)
      else
        # Not in CRuby (`to_enum(:with_index)` names one it never defines).
        define_method(:"_enumerable_#{name}") do |*a, &b|
          um.bind(self).call(*a, &b)
        end
      end
      private :"_enumerable_#{name}"
    end

    LAZY_SUPER_METHOD = {
      map: :_enumerable_map, collect: :_enumerable_collect,
      flat_map: :_enumerable_flat_map, collect_concat: :_enumerable_collect_concat,
      select: :_enumerable_select, filter: :_enumerable_filter,
      filter_map: :_enumerable_filter_map, find_all: :_enumerable_find_all,
      reject: :_enumerable_reject, grep: :_enumerable_grep,
      grep_v: :_enumerable_grep_v, zip: :_enumerable_zip,
      take: :_enumerable_take, take_while: :_enumerable_take_while,
      drop: :_enumerable_drop, drop_while: :_enumerable_drop_while,
      uniq: :_enumerable_uniq, compact: :_enumerable_compact,
      # Not `with_object`: CRuby's `lazy_use_super_method` has no entry
      # for it, so `to_enum(:with_object, memo)` (what `with_object` makes
      # without a block) reads `…:with_object(memo)`.
      with_index: :_enumerable_with_index
    }.freeze
    private_constant :LAZY_SUPER_METHOD

    # Unlike `Enumerable#to_enum`, this yields a *Lazy* wrapping
    # `self.meth(*args)`, so `each_slice`, `cycle`, `each_cons`, … stay
    # lazy when called on a Lazy without a block.
    def to_enum(meth = :each, *args, &size_block)
      meth = LAZY_SUPER_METHOD[meth] || meth
      lz = Lazy.allocate
      lz.__send__(:__lazy_origin, self, meth, args)
      lz.__send__(:__enum_init_method__, self, meth, args, size_block)
      lz
    end
    __define_twin :enum_for, :to_enum
    # Keywords are recorded as such (`rb_keyword_given_p`):
    # `__enum_init_method__` tells them from a Hash by their flag.
    ruby2_keywords :to_enum, :enum_for

    # What the iterators of Enumerable / Enumerator call without a block
    # (`Kernel#__sized_enum`): on a Lazy they answer a Lazy, as
    # `lazy_to_enum_i` does in CRuby.
    private def __sized_enum(meth, size, *args)
      if Symbol === size
        to_enum(meth, *args) { __send__(size) }
      elsif size.nil?
        to_enum(meth, *args)
      else
        to_enum(meth, *args) { size }
      end
    end

    private def __sized_enum_with(meth, size, args)
      to_enum(meth, *args) { __send__(size) }
    end

    private def __sized_enum_by_args(meth, size, *args)
      to_enum(meth, *args) { __send__(size, *args) }
    end

    def with_object(obj, &block)
      return __sized_enum(__frame_this_func, :size, obj) unless block
      super
    end
    __define_twin :each_with_object, :with_object

    def inspect
      src = @__lazy_source
      return __sprintf_repr("#<#{self.class}: uninitialized>") if src.nil? && @__lazy_method.nil?
      s = "#<#{self.class}: #{src.inspect}"
      s = s + ":#{@__lazy_method}" if @__lazy_method
      args = @__lazy_args
      if args && !args.empty?
        # A last Hash with Symbol keys alone reads as keywords, whose
        # values go through `to_s` (`inspect_enum_args`).
        *pos, last = args
        if ::Hash === last && !last.empty? && last.each_key.all? { |k| ::Symbol === k }
          kwds = last.map { |k, v| "#{k}: #{v}" }
        else
          pos = args
        end
        s = s + "(#{[*pos.map { |a| a.inspect }, *kwds].join(', ')})"
      end
      __sprintf_repr(s + ">")
    end
  end
end
