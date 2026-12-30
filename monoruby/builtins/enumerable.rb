# monoruby-hidden-ivars: true

module Enumerable
  # Iterate `self.each`, gathering multi-value yields into a single
  # Array per iteration. CRuby's rule (block-arity-1 semantics): a
  # one-arg block called on a multi-value yield receives all values
  # as an Array; a one-value yield (Array or scalar) is passed
  # through unwrapped.
  #
  # `yield 1`        → 1
  # `yield [2]`      → [2]
  # `yield 3, 4`     → [3, 4]
  # `yield 5, 6, 7`  → [5, 6, 7]
  # `yield []`       → []
  # `yield nil`      → nil
  #
  # Used by every Enumerable method whose CRuby contract is "treats
  # multi-yields as a single gathered element" — `inject`, `map`,
  # `find`, `filter`, etc. Methods that consume the multi-yield via
  # an explicit multi-arity block (`zip`, `each_with_object`) still
  # use `self.each` directly.
  private def __gather_each
    return __sized_enum(:__gather_each, nil) unless __block_given?
    # An Array whose `each` is the builtin one yields one element at a
    # time, which the gathering below would hand on unchanged: iterate it
    # the way `Array#each` does instead, so that no `__ys` Array is made
    # per element (an `each_slice` / `inject` over an Array allocated one
    # per element where CRuby allocates none).
    if __each_is_array_each
      __i = 0
      while __i < __size
        yield __aref(__i)
        __i += 1
      end
      return self
    end
    # The rest parameter is read and its slot written again at once: the
    # inlined block then builds no Array for a single value
    # (`Array#__values_pack`, `doc/escape_analysis.md` §6).
    self.each do |*__ys|
      __ys = __ys.__values_pack
      yield __ys
    end
    self
  end

  # `each` with a block that a pair yielder hands key and value as two
  # values (`Kernel#__yield_pair_as_values?`), and which hands on what
  # it gets. CRuby's `all?`, `any?`, `none?` and `one?` call `each` with
  # such a block when the block they were given is one too
  # (`ENUM_BLOCK_CALL`: `RB_BLOCK_NO_USE_PACKED_ARGS` where
  # `rb_block_pair_yield_optimizable()`), so that
  # `h.to_enum(:all?).find(&->(k, v) { })` gets key and value (#3276).
  # A block of a program is not one (it cannot tell), so those methods
  # come here for a block of the core alone, and the JIT knows a block
  # written at the call not to be one.
  private def __each_values
    each { |*xs| yield(*xs) }
  end
  __unpacked_block_args :__each_values

  # The methods that call the block they were given the way CRuby's
  # `enum_yield` does walk `each` themselves, since they need to know how
  # many values each element was made of: they keep the packed element,
  # as `__gather_each` yields it, and call their block with
  #
  #   no value       `yield`      (so `{ |*a| }` sees `[]`, a lambda of
  #                               one parameter raises ArgumentError)
  #   one value      `yield x`
  #   several values `yield x`, the packed Array, which a block spreads
  #                  over its parameters as it does any lone Array. A
  #                  lambda given as the block binds it the same way
  #                  (`rb_yield_force_blockarg`): `__block_lambda?` is
  #                  asked once, at the first such yield, and a lambda
  #                  is then called with `*__lambda_args(x)`.
  #
  # `select`, `reject`, `find`, `partition`, `group_by`, `min_by`,
  # `max_by`, `minmax_by`, `sort_by`, `drop_while`, `each_entry`, `cycle`,
  # `grep`, `grep_v` and `zip` are these (#2717); `map`, `flat_map`,
  # `count`, `any?`, `uniq`, ... pass the values on as they came
  # (`rb_yield_values2`), and `sum`, `inject`, `each_with_object`, ...
  # yield the packed element whatever it was made of.
  #
  # The count is a constant and the packed element no Array for one
  # value where the JIT inlines the block into `each`'s `yield`
  # (`doc/escape_analysis.md` §6), so the test of the count costs
  # nothing there.

  # What a block handed to `each` answers
  # -------------------------------------
  # `each` may be a method that reads its block's value: an Enumerator
  # made without a block (`a.find`, `a.delete_if`, `a.map!`,
  # `a.take_while`) runs that method with the block it is walked with. So
  # every block below ends with what CRuby's function for it returns
  # (`collect_i`, `find_all_i`, ... in enum.c), which is nil except for
  # `each_with_index` / `each_with_object` (the value of the block they
  # were given), `each_slice` / `each_cons` (that value for an element
  # that completed a slice, nil for the others) and `to_h` (the Hash).
  # `[1, 2, 3].find.map { |x| x }` is `[1, 2, 3]` for that reason, and
  # `a.delete_if.map { true }` deletes nothing (#2837). The trailing `nil`
  # of a block is not dead code.

  # `inject` (a.k.a. `reduce`) accepts five argument shapes:
  #   inject() { |acc, x| ... }            # first element seeds acc
  #   inject(init) { |acc, x| ... }        # `init` seeds acc
  #   inject(sym)                          # acc.public_send(sym, x) per step
  #   inject(init, sym)                    # `init` seeds; symbol form
  #   inject(str_or_to_str)                # same as sym; `to_str` coerced
  # Disambiguation of single-arg call: if a block is given, the arg is
  # `init` regardless of its type — matches CRuby's
  # `12.times.reduce("ン") { |c| c.succ }`, where `"ン"` seeds the
  # accumulator and is *not* treated as a method name.
  # The method name of `inject(sym)` as `rb_check_id` leaves it: the
  # Symbol, or the String no Symbol exists for (each step then sends the
  # String, which makes no Symbol unless `method_missing` is the
  # receiver's own).
  def __inject_name(a)
    s = __check_id(a)
    s.is_a?(::Symbol) ? s : (__existing_sym(s) || s)
  end
  private :__inject_name

  # A step of `inject` with a name no Symbol exists for: CRuby's
  # `rb_f_send`, a function call (`private_call?` is true).
  def __inject_send(acc, name, x)
    acc.instance_exec(name, x) { |n, y| __send__(n, y) }
  end
  private :__inject_send

  def inject(*args)
    has_init = false
    init = nil
    sym = nil
    case args.size
    when 0
      # CRuby's `rb_check_arity(argc, block ? 0 : 1, 2)`: with no block
      # the operation is required.
      raise ArgumentError, "wrong number of arguments (given 0, expected 1..2)" unless __block_given?
    when 1
      a = args[0]
      if __block_given?
        has_init = true
        init = a
      else
        sym = __inject_name(a)
      end
    when 2
      # `rb_warning`: only under `$VERBOSE`.
      __warn_caller "warning: given block not used" if __block_given? && $VERBOSE
      has_init = true
      init = args[0]
      sym = __inject_name(args[1])
    else
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected #{__block_given? ? 0 : 1}..2)"
    end

    acc = init
    if ::String === sym
      # A name no Symbol exists for.
      first = !has_init
      __gather_each do |x|
        if first
          acc = x
          first = false
        else
          acc = __inject_send(acc, sym, x)
        end
        nil
      end
    elsif sym == :+
      # The one operator CRuby's `enum_inject` has a path of its own for.
      # `acc + x` is the call `public_send(:+, x)` makes, compiled as an
      # operator: Integer and Float operands add in line, anything else
      # dispatches through this site's inline cache (a `public_send` per
      # element costs 800 instructions more).
      if !has_init
        first = true
        __gather_each do |x|
          if first
            acc = x
            first = false
          else
            acc = acc + x
          end
          nil
        end
      else
        __gather_each { |x| acc = acc + x; nil }
      end
    elsif sym
      if !has_init
        first = true
        __gather_each do |x|
          if first
            acc = x
            first = false
          else
            acc = acc.public_send(sym, x)
          end
          nil
        end
      else
        __gather_each { |x| acc = acc.public_send(sym, x); nil }
      end
    else
      if !has_init
        first = true
        __gather_each do |x|
          if first
            acc = x
            first = false
          else
            acc = yield(acc, x)
          end
          nil
        end
      else
        __gather_each { |x| acc = yield(acc, x); nil }
      end
    end
    acc
  end
  __define_twin :reduce, :inject

  # The receiver's `size` when it answers one, else nil (CRuby's
  # `rb_check_funcall(obj, id_size, 0, 0)`). An Array or a Hash always
  # does, and calling it outright keeps `each_slice` on a small Array
  # cheap: the general probe costs several hundred instructions.
  private def __enum_size
    if Array === self || Hash === self
      size
    else
      __check_funcall(self, :size, nil)
    end
  end

  # The sizes of the Enumerators the block-less iterators below make,
  # asked with the arguments the iterator was given (`__sized_enum_by_args`:
  # CRuby's `enum_each_slice_size` and its relatives).
  private def __each_slice_size(n)
    sz = __enum_size
    return sz if sz.nil? || (Float === sz && sz.infinite?)
    (sz.to_f / n).ceil
  end

  private def __each_cons_size(n)
    sz = __enum_size
    sz.nil? ? nil : [sz - n + 1, 0].max
  end

  private def __cycle_size(n = nil)
    sz = __enum_size
    if sz.nil?
      nil
    elsif sz == 0
      0
    elsif n.nil?
      Float::INFINITY
    else
      k = __num2long(n)
      k <= 0 ? 0 : sz * k
    end
  end

  def each_slice(n)
    n = __num2long(n)
    raise ArgumentError, "invalid slice size" if n <= 0
    return __sized_enum_by_args(:each_slice, :__each_slice_size, n) unless __block_given?
    # CRuby's `limit_by_enum_size`: a slice is no longer than the
    # receiver's `size` says the whole is (an allocation bound there,
    # visible when `size` and `each` disagree). Only a Fixnum counts,
    # read as unsigned, so a negative one bounds nothing.
    sz = __enum_size
    n = sz if Integer === sz && sz >= 0 && sz < n
    slice = []
    __gather_each do |x|
      slice << x
      if slice.size == n
        v = yield slice
        slice = []
        v
      end
    end
    yield slice if !slice.empty?
    self
  end

  def each_with_index(*args)
    return __sized_enum(:each_with_index, :__enum_size, *args) unless __block_given?
    i = 0
    each(*args) do |*xs|
      xs = xs.__values_pack
      j = i
      i += 1
      yield(xs, j)
    end
    self
  end

  def each_with_object(obj)
    return __sized_enum(:each_with_object, :__enum_size, obj) unless __block_given?
    __gather_each do |x|
      yield x, obj
    end
    obj
  end

  # Only Range can use the integer loop. The JIT can fold this guard
  # away for other receivers and when Range#each has been overridden.
  private def __range_each?
    false
  end

  def map
    # `__frame_this_func` so `#collect` records itself rather than `#map` —
    # CRuby names the Enumerator with `rb_frame_this_func()`, the original
    # name of the method entry the call reached (a user's alias of `map`
    # records `map`). Same for every aliased method below.
    return __sized_enum(__frame_this_func, :__enum_size) unless __block_given?
    res = []
    # Keep the integer loop here so Range inherits both method entries
    # and the JIT can still inline the caller's block. An overridden each
    # must see the original block arity and may yield multiple values.
    if __range_each? && __integer_range?
      i = __begin
      e = __end
      e -= 1 if __exclude_end?
      while i <= e
        res.__append(yield(i))
        i += 1
      end
      return res
    end

    # The user block is called with the *original* values `each`
    # yields (arity-adaptive), not the packed element: for
    # `yield 1, 2` a `{ |e| }` block sees `1`, a `{ |a, b| }` block
    # sees `1, 2` (matches CRuby `rb_yield_values2`). Internal
    # packed-element callers use `__gather_each` directly instead.
    #
    # A literal block and a `yield`, with no `&blk` parameter: the user
    # block is never made a Proc, this frame stays on the stack, and a
    # call site can inline `each`, this block and the user's into one
    # loop (a Proc built here and `blk.call` cost 1,500 instructions per
    # element more).
    #
    # The values are read off the rest parameter and its slot is written
    # again before anything else, so that the inlined block never builds
    # the rest Array for one or two values (`doc/escape_analysis.md` §6);
    # three or more are spread from it, and `nil` spreads to nothing, for
    # none. `any?`, `all?`, `none?`, `one?`, `count`, `find_index` and
    # `take_while` pass their values on the same way.
    each do |*vs|
      n = vs.__values_size
      v = vs.__values_first
      w = vs.__values_last
      vs = vs.__values_many
      res.__append(n == 1 ? yield(v) : n == 2 ? yield(v, w) : yield(*vs))
      nil
    end
    res
  end
  # A redefined `each` that asks its block's arity sees the *user*
  # block's, as with CRuby's `enum_collect`, which copies the user
  # block's min/max argc onto its internal one. `map` and `collect` are
  # the only `Enumerable` methods CRuby does this for (#1556).
  __given_block_arity :map
  __define_twin :collect, :map

  # `*args` rather than `ifnone = nil` so that an *omitted* `ifnone` is
  # no argument at all in the Enumerator the blockless form builds:
  # CRuby's `enum_find` hands `argc` / `argv` straight to
  # `RETURN_ENUMERATOR`, so `find` records `find` and only an explicit
  # `find(nil)` records `find(nil)`.
  def find(*args)
    if args.size > 1
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 0..1)"
    end
    ifnone = args[0]
    return __sized_enum(__frame_this_func, nil, *args) unless __block_given?
    # Several values are packed for the block (`enum_yield`), which binds
    # them to a block's parameters as the values themselves would be
    # bound. Two kinds of block are handed them spread instead
    # (`__find_block_spreads?`, asked at the first yield of several): a
    # lambda, as `rb_yield_force_blockarg` binds it (#2717), and a block
    # of the core that takes key and value one by one, the stand-in of
    # an outer `find` or `map`, which CRuby's `find_i_fast` gives the
    # values as they came (`h.find.find(&->(k, v) { })`, #2836).
    asked = spread = false
    each do |*x|
      n = x.__values_size
      x = x.__values_pack
      if (n == 1 ? yield(x) : n == 0 ? yield : (asked ? spread : (asked = true; spread = __find_block_spreads?)) ? yield(*__lambda_args(x)) : yield(x))
        return x
      end
    end
    if ifnone.nil?
      nil
    else
      ifnone.call
    end
  end
  # `Hash#each`, `Struct#each_pair` and `ENV.each` hand the blocks above
  # key and value as two values, whatever block `find` itself was given
  # (CRuby's `rb_block_call2(.., RB_BLOCK_NO_USE_PACKED_ARGS)`), which is
  # what lets `h.each.find(&->(k, v) { })` bind its lambda (#2836).
  __unpacked_block_args :find
  __define_twin :detect, :find

  def find_index(*args)
    if args.empty?
      return __sized_enum(:find_index, nil) unless __block_given?
      i = 0
      each do |*xs|
        n = xs.__values_size
        x = xs.__values_first
        y = xs.__values_last
        xs = xs.__values_many
        return i if (n == 1 ? yield(x) : n == 2 ? yield(x, y) : yield(*xs))
        i += 1
        nil
      end
      nil
    else
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 1)" if args.size > 1
      __warn_caller "warning: given block not used" if __block_given?
      # When given a value, block is ignored (matches CRuby) — search by
      # `rb_equal`, which finds an element that *is* the target whatever
      # its `==` answers.
      target = args[0]
      i = 0
      __gather_each do |x|
        return i if x.equal?(target) || x == target
        i += 1
        nil
      end
      nil
    end
  end

  def filter
    return __sized_enum(__frame_this_func, :__enum_size) unless __block_given?
    res = []
    asked = lam = false
    each do |*x|
      n = x.__values_size
      x = x.__values_pack
      if (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x))
        res << x
      end
      nil
    end
    res
  end
  __define_twin :select, :filter
  __define_twin :find_all, :filter

  def filter_map
    return __sized_enum(:filter_map, :__enum_size) unless __block_given?
    res = []
    # The block is called with the values `each` yields, as `map`'s is.
    each do |*vs|
      n = vs.__values_size
      v = vs.__values_first
      w = vs.__values_last
      vs = vs.__values_many
      y = (n == 1 ? yield(v) : n == 2 ? yield(v, w) : yield(*vs))
      res << y if y
      nil
    end
    res
  end

  def take_while
    return __sized_enum(:take_while, nil) unless __block_given?
    res = []
    each do |*xs|
      n = xs.__values_size
      x = xs.__values_first
      y = xs.__values_last
      xs = xs.__values_many
      break unless (n == 1 ? yield(x) : n == 2 ? yield(x, y) : yield(*xs))
      # The element is the packed values: none is `nil`, as `x` is.
      res << (n <= 1 ? x : n == 2 ? [x, y] : xs)
      nil
    end
    res
  end

  def drop_while
    return __sized_enum(:drop_while, nil) unless __block_given?
    res = []
    dropping = true
    asked = lam = false
    each do |*x|
      n = x.__values_size
      x = x.__values_pack
      if dropping
        next if (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x))
        dropping = false
      end
      res << x
      nil
    end
    res
  end

  def take(n)
    n = __num2long(n)
    raise ArgumentError, "attempt to take negative size" if n < 0
    res = []
    return res if n == 0
    raise ArgumentError, "array size too big" if n > 0x0fff_ffff_ffff_ffff
    # CRuby allocates the result for `n` elements up front
    # (`rb_ary_new2`), so a count the allocator refuses is a
    # NoMemoryError whatever the receiver holds.
    __array_capa_check(n) if n > 0x0fff_ffff
    __gather_each do |x|
      res << x
      break if res.size >= n
    end
    res
  end

  def drop(n)
    n = __num2long(n)
    raise ArgumentError, "attempt to drop negative size" if n < 0
    res = []
    i = 0
    __gather_each do |x|
      res << x if i >= n
      i += 1
      nil
    end
    res
  end

  def any?(*pattern)
    if !pattern.empty?
      if pattern.size != 1
        raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)"
      end
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      __gather_each do |x|
        return true if pat === x
      end
    elsif __block_given?
      if __yield_pair_as_values?
        __each_values { |*xs| return true if yield(*xs) }
        return false
      end
      each do |*xs|
        n = xs.__values_size
        x = xs.__values_first
        y = xs.__values_last
        xs = xs.__values_many
        return true if (n == 1 ? yield(x) : n == 2 ? yield(x, y) : yield(*xs))
      end
    else
      __gather_each do |x|
        return true if x
      end
    end
    false
  end

  def none?(*pattern)
    if !pattern.empty?
      if pattern.size != 1
        raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)"
      end
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      __gather_each do |x|
        return false if pat === x
      end
    elsif __block_given?
      if __yield_pair_as_values?
        __each_values { |*xs| return false if yield(*xs) }
        return true
      end
      each do |*xs|
        n = xs.__values_size
        x = xs.__values_first
        y = xs.__values_last
        xs = xs.__values_many
        return false if (n == 1 ? yield(x) : n == 2 ? yield(x, y) : yield(*xs))
      end
    else
      __gather_each do |x|
        return false if x
      end
    end
    true
  end

  def one?(*pattern)
    n = 0
    if !pattern.empty?
      if pattern.size != 1
        raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)"
      end
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      __gather_each do |x|
        if pat === x
          n += 1
          return false if n > 1
        end
        nil
      end
    elsif __block_given?
      if __yield_pair_as_values?
        __each_values do |*xs|
          if yield(*xs)
            n += 1
            return false if n > 1
          end
          nil
        end
        return n == 1
      end
      each do |*xs|
        argc = xs.__values_size
        x = xs.__values_first
        y = xs.__values_last
        xs = xs.__values_many
        if (argc == 1 ? yield(x) : argc == 2 ? yield(x, y) : yield(*xs))
          n += 1
          return false if n > 1
        end
        nil
      end
    elsif pattern.empty?
      __gather_each do |x|
        if x
          n += 1
          return false if n > 1
        end
        nil
      end
    else
      raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)"
    end
    n == 1
  end

  def min_by(n = nil)
    return (n.nil? ? __sized_enum(:min_by, :__enum_size) : __sized_enum(:min_by, :__enum_size, n)) unless __block_given?
    if n.nil?
      elem = nil
      res = nil
      first = true
      asked = lam = false
      each do |*x|
        n = x.__values_size
        x = x.__values_pack
        r = (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x))
        if first
          elem = x
          res = r
          first = false
        else
          c = r <=> res
          c = __cmpint(c, r, res) unless Integer === c
          if c < 0
            elem = x
            res = r
          end
        end
        nil
      end
      elem
    else
      n = __nmin_n(n, true)
      return [] if n == 0
      asked = lam = false
      __nmin_run(n, true, false) { |x, n| (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x)) }
    end
  end

  def flat_map
    return __sized_enum(__frame_this_func, :__enum_size) unless __block_given?
    res = []
    # The block is called with the values `each` yields, as `map`'s is.
    each do |*vs|
      n = vs.__values_size
      v = vs.__values_first
      w = vs.__values_last
      vs = vs.__values_many
      r = (n == 1 ? yield(v) : n == 2 ? yield(v, w) : yield(*vs))
      if r.is_a?(Array)
        res.concat(r)
      elsif (a = __check_ary(r)).nil?
        res << r
      else
        res.concat(a)
      end
      nil
    end
    res
  end
  __define_twin :collect_concat, :flat_map

  def tally(hash = nil)
    __tally_into(hash)
  end

  # `enum_tally`, also what `Array#tally(hash)` runs (a `super` there
  # would keep the JIT from inlining the plain `tally`).
  def __tally_into(hash)
    unless hash.nil?
      hash = __to_hash(hash)
      raise FrozenError, "can't modify frozen Hash: #{hash.inspect}" if hash.frozen?
    end
    h = hash || {}
    # `tally_up` rather than `h[x] = ...`: the element is the key as it
    # is (no frozen copy of a String), whatever default the Hash has.
    __gather_each { |x| __tally_up(h, x); nil }
    h
  end
  private :__tally_into

  def chunk(&blk)
    return __sized_enum(:chunk, :__enum_size) unless blk
    # Streams: the Enumerator body walks the source on the caller's
    # stack (no fiber since #1041), so an infinite source works and only
    # as much of it as the consumer asks for is evaluated. A chunk is
    # emitted as soon as the key changes.
    src = self
    Enumerator.new do |y|
      current_key = nil
      current_ary = nil
      first = true
      src.__send__(:__gather_each) do |x|
        key = blk.call(x)
        if key.is_a?(Symbol) && key.to_s.start_with?("_")
          unless key == :_separator || key == :_alone
            raise RuntimeError, "symbol key starting with an underscore is reserved"
          end
        end
        if key.nil? || key == :_separator
          unless first
            y << [current_key, current_ary]
            first = true
            current_key = nil
            current_ary = nil
          end
        elsif key == :_alone
          y << [current_key, current_ary] unless first
          y << [:_alone, [x]]
          first = true
          current_key = nil
          current_ary = nil
        elsif first
          current_key = key
          current_ary = [x]
          first = false
        elsif key == current_key
          current_ary << x
        else
          y << [current_key, current_ary]
          current_key = key
          current_ary = [x]
        end
        nil
      end
      y << [current_key, current_ary] unless first
    end
  end

  def chunk_while(&block)
    raise ArgumentError, "tried to create Proc object without a block" unless block
    src = self
    Enumerator.new do |y|
      current = nil
      prev = nil
      first = true
      src.__send__(:__gather_each) do |x|
        if first
          current = [x]
          prev = x
          first = false
        elsif block.call(prev, x)
          current << x
          prev = x
        else
          y << current
          current = [x]
          prev = x
        end
        nil
      end
      y << current unless first
    end
  end

  def slice_when(&block)
    raise ArgumentError, "tried to create Proc object without a block" unless block
    src = self
    Enumerator.new do |y|
      current = nil
      prev = nil
      first = true
      src.__send__(:__gather_each) do |x|
        if first
          current = [x]
          prev = x
          first = false
        elsif block.call(prev, x)
          y << current
          current = [x]
          prev = x
        else
          current << x
          prev = x
        end
        nil
      end
      y << current unless first
    end
  end

  # `enum_zip`. Arguments that are all Arrays (`to_ary` is asked of each
  # up to the first that has none) are read by position, row by row. With
  # any other argument each one becomes `arg.to_enum(:each)` and gives a
  # value per row through `next`, nil once it has ended (`zip_i`): only
  # as much of an argument is run as there are rows, so one without an
  # end is fine (#2876). The receiver is walked once, by `each`.
  def zip(*others)
    n = others.size
    allary = true
    i = 0
    while i < n
      ary = __check_ary(others[i])
      if ary.nil?
        allary = false
        break
      end
      others[i] = ary
      i += 1
    end
    unless allary
      i = 0
      while i < n
        o = others[i]
        raise TypeError, "wrong argument type #{o.class} (must respond to :each)" unless o.respond_to?(:each)
        others[i] = __zip_source(o)
        i += 1
      end
    end
    result = __block_given? ? nil : []
    asked = lam = false
    idx = 0
    __gather_each do |x|
      entry = [x]
      j = 0
      if allary
        while j < n
          entry << others[j][idx]
          j += 1
        end
      else
        while j < n
          src = others[j]
          if src.nil?
            entry << nil
          elsif ::Array === src
            # An Enumerator that has ended stays ended.
            if idx < src.size
              entry << src[idx]
            else
              others[j] = nil
              entry << nil
            end
          else
            entry << __zip_next(others, j)
          end
          j += 1
        end
      end
      idx += 1
      if result
        result << entry
      elsif n == 0
        # `enum_yield_array`: the lone element of an entry of one, the
        # entry itself otherwise, which a lambda binds as a block does.
        yield x
      elsif (asked ? lam : (asked = true; lam = __block_lambda?))
        yield(*__lambda_args(entry))
      else
        yield entry
      end
      nil
    end
    result
  end

  # What `zip` takes an argument's values from when not all of them are
  # Arrays: `o.to_enum(:each)`, to be asked `next`. Two kinds of argument
  # need no Enumerator (`next` costs a switch of stacks per value), since
  # walking them runs no code of the program's: an Array whose `each` is
  # Array's, which is read by position as it is, and a Range of Integers
  # whose `each` is Range's, which cannot change and is read from its
  # `to_a`.
  private def __zip_source(o)
    if ::Array === o
      return o if o.__send__(:__each_is_array_each)
    elsif ::Range === o
      return o.to_a if ::Integer === o.begin && ::Integer === o.end && o.__send__(:__builtin_each_q)
    end
    o.to_enum(:each)
  end

  # The next value of argument *j* of `zip`, an Enumerator; nil, and no
  # Enumerator any more, once it has ended.
  private def __zip_next(others, j)
    others[j].next
  rescue ::StopIteration
    others[j] = nil
    nil
  end

  def group_by
    return __sized_enum(:group_by, :__enum_size) unless __block_given?
    h = {}
    asked = lam = false
    each do |*x|
      n = x.__values_size
      x = x.__values_pack
      key = (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x))
      (h[key] ||= []) << x
      nil
    end
    h
  end

  def sort(&block)
    __enum_to_a.sort(&block)
  end

  def sort_by
    return __sized_enum(:sort_by, :__enum_size) unless __block_given?
    # Use the *packed* element (`__gather_each`) — `sort_by` treats a
    # multi-value `yield` as a single Array element. (Public `map`
    # forwards the raw values arity-adaptively, which is the wrong
    # shape here.)
    pairs = []
    asked = lam = false
    each do |*x|
      n = x.__values_size
      x = x.__values_pack
      pairs << [(n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x)), x]
      nil
    end
    # The keys are what is compared (CRuby's `sort_by_cmp`), so two that
    # cannot be are named in the error — not the pairs holding them.
    pairs.sort_by! { |p| p[0] }
    pairs.map { |p| p[1] }
  end

  def max_by(n = nil)
    return (n.nil? ? __sized_enum(:max_by, :__enum_size) : __sized_enum(:max_by, :__enum_size, n)) unless __block_given?
    if n.nil?
      elem = nil
      res = nil
      first = true
      asked = lam = false
      each do |*x|
        n = x.__values_size
        x = x.__values_pack
        r = (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x))
        if first
          elem = x
          res = r
          first = false
        else
          c = r <=> res
          c = __cmpint(c, r, res) unless Integer === c
          if c > 0
            elem = x
            res = r
          end
        end
        nil
      end
      elem
    else
      n = __nmin_n(n, true)
      return [] if n == 0
      asked = lam = false
      __nmin_run(n, true, true) { |x, n| (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x)) }
    end
  end

  def count(*args)
    if !args.empty?
      __warn_caller "warning: given block not used" if __block_given?
      target = args[0]
      n = 0
      __gather_each { |x| n += 1 if x == target; nil }
      n
    elsif __block_given?
      n = 0
      each do |*xs|
        argc = xs.__values_size
        x = xs.__values_first
        y = xs.__values_last
        xs = xs.__values_many
        n += 1 if (argc == 1 ? yield(x) : argc == 2 ? yield(x, y) : yield(*xs))
        nil
      end
      n
    else
      n = 0
      __gather_each { |_| n += 1; nil }
      n
    end
  end

  # CRuby's `enum_sum`. Integer and Rational terms add exactly. From the
  # first Float on (an Integer / Rational / Float total meeting a Float
  # term, or a Float total meeting any of the three) the total is a
  # double summed with the Kahan-Babuska compensation, the other real
  # terms converted; a term that is none of them (a Complex, an object
  # with its own `+`) takes the plain total, without the compensation,
  # through `+`, and the sum goes on from what that answers.
  #
  # One loop for both forms, with the step written out in it: a lambda
  # shared by two loops cost 500 instructions per element and moved this
  # frame to the heap.
  #
  # What is a number is asked of the class (`::Float === x`), which calls
  # nothing, as `enum_sum` reads the type: `is_a?` is the term's own
  # method, absent from a BasicObject and free to answer anything (#2769).
  def sum(init = 0)
    v = init
    float = ::Float === v
    f = float ? v : 0.0
    c = 0.0
    given = __block_given?
    __gather_each do |x|
      x = yield(x) if given
      unless float
        # An Integer total adds with the operator (`rb_fix_plus` /
        # `rb_big_plus` in CRuby, or Integer#+ coercing a term that is no
        # number), unless a Float starts the compensated sum. Any other
        # total that does not start it is `rb_funcall(v, '+', 1, x)`, a
        # function call: a private or protected `+` is called (#2726).
        # Spelled with a literal Symbol, which the JIT compiles as the
        # call itself.
        if ::Integer === v
          unless ::Float === x
            v = v + x
            next
          end
        elsif !(::Float === x ? (::Float === v || ::Rational === v)
                              : (::Float === v && (::Integer === x || ::Rational === x)))
          v = v.__send__(:+, x)
          next
        end
        float = true
        f = v.to_f
        c = 0.0
      end
      if ::Float === x
        y = x
      elsif ::Integer === x || ::Rational === x
        y = x.to_f
      else
        float = false
        v = f + x
        next
      end
      t = f + y
      # A finite `t` says both were finite. Otherwise a NaN total stays, a
      # NaN or infinite term replaces the total (opposite infinities make
      # NaN) and an infinite total stays; what is left is two finite
      # values whose sum overflowed, an ordinary step.
      if t - t != 0.0
        next if f.nan?
        if y.nan?
          f = y
          next
        elsif y.infinite?
          f = f.infinite? && (y > 0.0) != (f > 0.0) ? ::Float::NAN : y
          next
        elsif f.infinite?
          next
        end
      end
      if (f < 0.0 ? -f : f) >= (y < 0.0 ? -y : y)
        c += (f - t) + y
      else
        c += (y - t) + f
      end
      f = t
      nil
    end
    float ? f + c : v
  end

  def include?(obj)
    # `rb_equal`: an element that *is* `obj` is found however its `==`
    # answers, and without calling it. Spelled out rather than asked of
    # the native `__rb_equal`, so that the JIT compiles both tests in
    # line (the identity test is two instructions, the `==` goes through
    # this site's own inline cache).
    __gather_each { |x| return true if x.equal?(obj) || x == obj }
    false
  end
  __define_twin :member?, :include?

  def first(*args)
    if args.size > 1
      raise ArgumentError,
            "wrong number of arguments (given #{args.size}, expected 0..1)"
    end
    if args.empty?
      __gather_each { |x| return x }
      return nil
    end
    # CRuby converts the count with NUM2LONG, before it looks at the
    # sign; a Bignum that does not fit in a C long raises RangeError.
    n = __num2long(args[0])
    raise ArgumentError, "attempt to take negative size" if n < 0
    res = []
    return res if n == 0
    raise ArgumentError, "array size too big" if n > 0x0fff_ffff_ffff_ffff
    __array_capa_check(n) if n > 0x0fff_ffff   # see `take`
    # Push-then-break so exactly `n` elements are consumed (the
    # underlying `each` is not advanced past what is needed).
    __gather_each do |x|
      res << x
      break if res.size >= n
    end
    res
  end

  def to_a(*args)
    # An ArithmeticSequence has no `to_a` of its own (CRuby's is this
    # one), but an Integer sequence has a closed form — as long as its
    # `each` is the builtin one, which is what this iterates
    # (`__direct_source` 3: not redefined, nor a singleton's).
    if ::Enumerator::ArithmeticSequence === self && args.empty? &&
       __direct_source == 3 && (res = __integer_terms)
      return res
    end
    res = []
    self.each(*args) do |*ys|
      res << ys.__values_pack
      # CRuby's internal `collect_all` returns nil; a Generator source
      # observes this as the value of `y.yield`.
      nil
    end
    res
  end
  __define_twin :entries, :to_a
  alias __enum_to_a to_a
  private :__enum_to_a
  # Keywords go on to `each` as keywords (`RB_PASS_CALLED_KEYWORDS`:
  # `io.to_a(chomp: true)`): the mark leaves them flagged at the end of
  # `args`, and a call without keywords pays nothing for it.
  ruby2_keywords :to_a, :entries, :__enum_to_a

  # Ruby 4.0 deprecates the arguments; a bare `to_set` is still the
  # ordinary way to build a Set. `warn(uplevel:)` supplies the
  # "file:line: warning: " prefix itself.
  def to_set(klass = (none = true; ::Set), *args, &block)
    return ::Set.new(self, &block) if none
    warn "passing arguments to Enumerable#to_set is deprecated", uplevel: 1
    klass.new(self, *args, &block)
  end

  def to_h(*args, &blk)
    h = {}
    self.each(*args) do |*xs|
      pair = blk ? blk.call(*xs) : xs.__values_pack
      unless pair.is_a?(Array)
        ary = __check_ary(pair)
        raise TypeError, "wrong element type #{__builtin_class_name(pair)} (expected array)" if ary.nil?
        pair = ary
      end
      raise ArgumentError, "element has wrong array length (expected 2, was #{pair.size})" unless pair.size == 2
      h[pair[0]] = pair[1]
      h
    end
    h
  end

  def reject
    return __sized_enum(:reject, :__enum_size) unless __block_given?
    res = []
    asked = lam = false
    each do |*x|
      n = x.__values_size
      x = x.__values_pack
      res << x unless (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x))
      nil
    end
    res
  end

  def all?(*pattern)
    if !pattern.empty?
      if pattern.size != 1
        raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)"
      end
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      __gather_each { |x| return false unless pat === x }
    elsif __block_given?
      if __yield_pair_as_values?
        __each_values { |*xs| return false unless yield(*xs) }
        return true
      end
      each do |*xs|
        n = xs.__values_size
        x = xs.__values_first
        y = xs.__values_last
        xs = xs.__values_many
        return false unless (n == 1 ? yield(x) : n == 2 ? yield(x, y) : yield(*xs))
      end
    else
      __gather_each { |x| return false unless x }
    end
    true
  end

  def each_cons(n)
    n = __num2long(n)
    raise ArgumentError, "invalid size" if n <= 0
    return __sized_enum_by_args(:each_cons, :__each_cons_size, n) unless __block_given?
    # CRuby's `enum_size_over_p`: nothing to yield when the receiver's
    # `size` (a Fixnum, read as unsigned) is below the window.
    sz = __enum_size
    return self if Integer === sz && sz >= 0 && sz < n
    buf = []
    __gather_each do |x|
      buf << x
      buf.shift if buf.size > n
      yield buf.dup if buf.size == n
    end
    self
  end

  # CRuby's `rb_nmin_run` (enum.c), behind `min(n)` / `max(n)` (`rev`)
  # and `min_by(n)` / `max_by(n)` (`by`, the block giving each element's
  # key), so the comparisons are the same pairs in the same order (#2014).
  # The elements are gathered into a buffer of `4 * n`; whenever it fills
  # it is cut down to the `n` best (`__nmin_filter`), and the worst of
  # those becomes a limit that later elements must beat to be let in. At
  # the end the buffer is filtered once more, sorted, and reversed for
  # `max`. Without `by` the block, if any, is the comparator.
  def __nmin_run(n, by, rev, &blk)
    bufmax = n * 4
    vals = []
    keys = by ? [] : vals
    limit = nil
    has_limit = false
    each do |*x|
      cnt = x.__values_size
      x = x.__values_pack
      k = by ? blk.call(x, cnt) : x
      if has_limit
        c = __nmin_cmp(k, limit, by, blk)
        c = -c if rev
        next if c >= 0
      end
      keys << k if by
      vals << x
      if vals.size == bufmax
        limit = __nmin_filter(keys, vals, n, by, rev, blk)
        has_limit = true
      end
      nil
    end
    __nmin_filter(keys, vals, n, by, rev, blk)
    res = if by
      (0...vals.size).to_a.sort { |i, j| __nmin_cmp(keys[i], keys[j], by, blk) }.map { |i| vals[i] }
    elsif blk
      vals.sort(&blk)
    else
      vals.sort
    end
    rev ? res.reverse : res
  end

  # `nmin_cmp` / `nmin_block_cmp`: `a <=> b`, or the comparator block, read
  # as `rb_cmpint`.
  def __nmin_cmp(a, b, by, blk)
    if blk && !by
      __cmpint(blk.call(a, b), a, b)
    else
      __cmpint(a <=> b, a, b)
    end
  end

  # `nmin_filter`: partition the buffer (a quickselect, the elements equal
  # to each pivot gathered at its side) until the `n` best are in front,
  # cut it to them and answer the last pivot.
  def __nmin_filter(keys, vals, n, by, rev, blk)
    return nil if vals.size <= n
    left = 0
    right = vals.size - 1
    store = 0
    while true
      pivot = left + (right - left) / 2
      num_pivots = 1
      __nmin_swap(keys, vals, by, pivot, right)
      pivot = right
      store = left
      i = left
      while i <= right - num_pivots
        c = __nmin_cmp(keys[i], keys[pivot], by, blk)
        c = -c if rev
        if c == 0
          __nmin_swap(keys, vals, by, i, right - num_pivots)
          num_pivots += 1
          next
        end
        if c < 0
          __nmin_swap(keys, vals, by, i, store)
          store += 1
        end
        i += 1
      end
      j = store
      i = right
      while right - num_pivots < i
        if j <= i
          __nmin_swap(keys, vals, by, j, i)
          j += 1
        end
        i -= 1
      end
      break if store <= n && n <= store + num_pivots
      if n < store
        right = store - 1
      else
        left = store + num_pivots
      end
    end
    limit = keys[store]
    keys.slice!(n..) if by
    vals.slice!(n..)
    limit
  end

  def __nmin_swap(keys, vals, by, i, j)
    vals[i], vals[j] = vals[j], vals[i]
    keys[i], keys[j] = keys[j], keys[i] if by
  end
  private :__nmin_run, :__nmin_cmp, :__nmin_filter, :__nmin_swap

  def min(n = nil)
    if n.nil?
      m = nil
      first = true
      if __block_given?
        __gather_each do |x|
          if first
            m = x
            first = false
          else
            cmp = yield(x, m)
            cmp = __cmpint(cmp, x, m) unless Integer === cmp
            m = x if cmp < 0
          end
          nil
        end
      else
        __gather_each do |x|
          if first
            m = x
            first = false
          else
            cmp = x <=> m
            cmp = __cmpint(cmp, x, m) unless Integer === cmp
            m = x if cmp < 0
          end
          nil
        end
      end
      m
    else
      n = __nmin_n(n)
      return [] if n == 0
      if __block_given?
        __nmin_run(n, false, false) { |a, b| yield(a, b) }
      else
        __nmin_run(n, false, false)
      end
    end
  end

  def max(n = nil)
    if n.nil?
      m = nil
      first = true
      if __block_given?
        __gather_each do |x|
          if first
            m = x
            first = false
          else
            cmp = yield(x, m)
            cmp = __cmpint(cmp, x, m) unless Integer === cmp
            m = x if cmp > 0
          end
          nil
        end
      else
        __gather_each do |x|
          if first
            m = x
            first = false
          else
            cmp = x <=> m
            cmp = __cmpint(cmp, x, m) unless Integer === cmp
            m = x if cmp > 0
          end
          nil
        end
      end
      m
    else
      n = __nmin_n(n)
      return [] if n == 0
      if __block_given?
        __nmin_run(n, false, true) { |a, b| yield(a, b) }
      else
        __nmin_run(n, false, true)
      end
    end
  end

  # CRuby's `enum_minmax` (`minmax_i` / `minmax_ii`): the elements are
  # taken two at a time. The pair is ordered with one comparison, then the
  # smaller is compared with the minimum and the larger with the maximum —
  # three comparisons for two elements where comparing each element with
  # both would take four.
  def minmax
    mn = mx = nil
    seen = false
    j = nil
    pending = false
    if __block_given?
      __gather_each do |i|
        unless pending
          j = i
          pending = true
          next
        end
        pending = false
        c = yield(j, i)
        c = __cmpint(c, j, i) unless Integer === c
        if c == 0
          i = j
        elsif c < 0
          i, j = j, i
        end
        if seen
          c = yield(i, mn)
          c = __cmpint(c, i, mn) unless Integer === c
          mn = i if c < 0
          c = yield(j, mx)
          c = __cmpint(c, j, mx) unless Integer === c
          mx = j if c > 0
        else
          mn = i
          mx = j
          seen = true
        end
        nil
      end
      if pending
        if seen
          c = yield(j, mn)
          c = __cmpint(c, j, mn) unless Integer === c
          mn = j if c < 0
          c = yield(j, mx)
          c = __cmpint(c, j, mx) unless Integer === c
          mx = j if c > 0
        else
          mn = mx = j
        end
      end
    else
      __gather_each do |i|
        unless pending
          j = i
          pending = true
          next
        end
        pending = false
        c = j <=> i
        c = __cmpint(c, j, i) unless Integer === c
        if c == 0
          i = j
        elsif c < 0
          i, j = j, i
        end
        if seen
          c = i <=> mn
          c = __cmpint(c, i, mn) unless Integer === c
          mn = i if c < 0
          c = j <=> mx
          c = __cmpint(c, j, mx) unless Integer === c
          mx = j if c > 0
        else
          mn = i
          mx = j
          seen = true
        end
        nil
      end
      if pending
        if seen
          c = j <=> mn
          c = __cmpint(c, j, mn) unless Integer === c
          mn = j if c < 0
          c = j <=> mx
          c = __cmpint(c, j, mx) unless Integer === c
          mx = j if c > 0
        else
          mn = mx = j
        end
      end
    end
    [mn, mx]
  end

  def uniq
    h = {}
    res = []
    if __block_given?
      # The block is called with the values `each` yields, as `map`'s is
      # (`uniq_iter`: `rb_yield_values2`); the element is the packed one.
      each do |*xs|
        n = xs.__values_size
        x = xs.__values_first
        y = xs.__values_last
        xs = xs.__values_many
        key = (n == 1 ? yield(x) : n == 2 ? yield(x, y) : yield(*xs))
        unless h.key?(key)
          h[key] = true
          res << (n <= 1 ? x : n == 2 ? [x, y] : xs)
        end
        nil
      end
    else
      __gather_each do |x|
        unless h.key?(x)
          h[x] = true
          res << x
        end
        nil
      end
    end
    res
  end

  # The head of a lazy chain: an Enumerator over `self.each` (CRuby's
  # `enumerable_lazy`), so it forwards every source yield untouched. It
  # carries the source's `size` (resolved on demand, so an expensive or
  # nil `size` is never computed here).
  def lazy
    src = self
    Enumerator::Lazy.allocate.__send__(:__lazy_head, self, -> { __check_funcall(src, :size, nil) })
  end

  ##
  ## --- Methods added by claude/enumerable-stage1-2 ---
  ##

  # Returns a new Array with nil elements removed.
  def compact
    res = []
    __gather_each { |x| res << x unless x.nil?; nil }
    res
  end

  # Returns `[truthy_array, falsey_array]`.
  def partition
    return __sized_enum(:partition, :__enum_size) unless __block_given?
    yes_arr = []
    no_arr = []
    asked = lam = false
    each do |*x|
      n = x.__values_size
      x = x.__values_pack
      if (n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x))
        yes_arr << x
      else
        no_arr << x
      end
      nil
    end
    [yes_arr, no_arr]
  end

  # Returns `[obj_with_smallest_score, obj_with_largest_score]` after
  # mapping each element through the block.
  def minmax_by
    return __sized_enum(:minmax_by, :__enum_size) unless __block_given?
    # CRuby's `minmax_by_i`: pairwise, like `minmax` above, over the
    # block's values.
    min_elem = max_elem = nil
    min_score = max_score = nil
    seen = false
    j = vj = nil
    pending = false
    asked = lam = false
    each do |*i|
      n = i.__values_size
      i = i.__values_pack
      vi = (n == 1 ? yield(i) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(i)) : yield(i))
      unless pending
        j = i
        vj = vi
        pending = true
        next
      end
      pending = false
      c = vj <=> vi
      c = __cmpint(c, vj, vi) unless Integer === c
      if c == 0
        i = j
        vi = vj
      elsif c < 0
        i, j = j, i
        vi, vj = vj, vi
      end
      if seen
        c = vi <=> min_score
        c = __cmpint(c, vi, min_score) unless Integer === c
        if c < 0
          min_score = vi
          min_elem = i
        end
        c = vj <=> max_score
        c = __cmpint(c, vj, max_score) unless Integer === c
        if c > 0
          max_score = vj
          max_elem = j
        end
      else
        min_score = vi
        min_elem = i
        max_score = vj
        max_elem = j
        seen = true
      end
      nil
    end
    if pending
      if seen
        c = vj <=> min_score
        c = __cmpint(c, vj, min_score) unless Integer === c
        min_elem = j if c < 0
        c = vj <=> max_score
        c = __cmpint(c, vj, max_score) unless Integer === c
        max_elem = j if c > 0
      else
        min_elem = max_elem = j
      end
    end
    [min_elem, max_elem]
  end

  # Pass each element of `self` to the block, treating multi-value
  # yields as Arrays (matches CRuby's `each_entry`). Mostly useful on
  # enumerables whose `each` yields more than one value at a time.
  def each_entry(*args)
    return __sized_enum(:each_entry, :__enum_size, *args) unless __block_given?
    asked = lam = false
    self.each(*args) do |*x|
      n = x.__values_size
      x = x.__values_pack
      n == 1 ? yield(x) : n == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x)
      nil
    end
    self
  end

  # Walk the enumerable in reverse order. Materialises via `to_a`
  # because a generic `Enumerable` has no random access. Objects with
  # an efficient native `reverse_each` (Array, String, …) override
  # this on their own class.
  def reverse_each(*args)
    unless __block_given?
      return __sized_enum(:reverse_each, :__enum_size) if args.empty?
      return __sized_enum_with(:reverse_each, :__enum_size, args)
    end
    # `enum_to_a` is a C function there: a class's own `to_a` is not asked.
    __enum_to_a(*args).reverse_each { |x| yield(x) }
    self
  end
  # As `to_a`, whose arguments these are.
  ruby2_keywords :reverse_each

  # Cycle through the enumerable `n` times, calling the block each
  # round. `nil` (the default) cycles forever. Non-positive `n`
  # returns `nil` without calling `each`.
  def cycle(n = nil)
    # CRuby hands out the Enumerator before it converts the count:
    # `cycle("x")` without a block raises only once it is iterated or
    # sized (`enum_cycle_size`, which asks the receiver's size first).
    unless __block_given?
      return __sized_enum_by_args(:cycle, :__cycle_size) if n.nil?
      return __sized_enum_by_args(:cycle, :__cycle_size, n)
    end
    unless n.nil?
      n = __num2long(n)
      return nil if n <= 0
    end
    cache = []
    # How many values each element was made of, kept only once one was
    # not made of exactly one: the later rounds call the block the way
    # the first did (`enum_yield_array`).
    counts = nil
    asked = lam = false
    # The first round collects and yields at once, so that a `break`
    # stops it early.
    each do |*x|
      c = x.__values_size
      x = x.__values_pack
      if c != 1 || counts
        counts ||= ::Array.new(cache.size, 1)
        counts << c
      end
      cache << x
      c == 1 ? yield(x) : c == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x)
      nil
    end
    return nil if cache.empty?
    while n.nil? || (n -= 1) > 0
      if counts
        i = 0
        len = cache.size
        while i < len
          x = cache[i]
          c = counts[i]
          c == 1 ? yield(x) : c == 0 ? yield : (asked ? lam : (asked = true; lam = __block_lambda?)) ? yield(*__lambda_args(x)) : yield(x)
          i += 1
        end
      else
        cache.each { |x| yield x }
      end
    end
    nil
  end

  # Returns an Array of elements for which `pattern === element` is
  # truthy. With a block, transforms each match through the block.
  def grep(pattern, &block)
    res = []
    if ::Regexp === pattern && !block
      # No block: Regexp#match? avoids setting $~ / Regexp.last_match.
      __gather_each do |x|
        # grep_regexp_i checks convertibility, then matches x itself.
        res << x if (::String === x || ::Symbol === x || __check_str(x)) && pattern.match?(x)
        nil
      end
    else
      # With block, `===` sets $~ so the block can use it.
      asked = lam = false
      each do |*x|
        n = x.__values_size
        x = x.__values_pack
        if pattern === x
          res << (block ? (n == 1 ? block.call(x) : n == 0 ? block.call : (asked ? lam : (asked = true; lam = __block_lambda?)) ? block.call(*__lambda_args(x)) : block.call(x)) : x)
        end
        nil
      end
    end
    res
  end

  # Inverse of `grep`: keeps elements where `pattern === element` is
  # false.
  def grep_v(pattern, &block)
    res = []
    if ::Regexp === pattern && !block
      __gather_each do |x|
        res << x unless (::String === x || ::Symbol === x || __check_str(x)) && pattern.match?(x)
        nil
      end
    else
      asked = lam = false
      each do |*x|
        n = x.__values_size
        x = x.__values_pack
        unless pattern === x
          res << (block ? (n == 1 ? block.call(x) : n == 0 ? block.call : (asked ? lam : (asked = true; lam = __block_lambda?)) ? block.call(*__lambda_args(x)) : block.call(x)) : x)
        end
        nil
      end
    end
    res
  end

  # Splits `self` into Arrays whenever the boundary triggers. With a
  # `pattern` argument, the boundary fires before any element where
  # `pattern === x` is truthy. With a block, the boundary fires before
  # any element for which `yield(x)` is truthy. The two argument
  # forms are mutually exclusive (matches CRuby's ArgumentError).
  def slice_before(*args, &blk)
    if blk
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 0)" unless args.empty?
      pattern = nil
    else
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 1)" if args.size != 1
      pattern = args[0]
    end
    src = self
    # Streams (see `chunk`): the chunk is emitted as soon as the next
    # boundary is hit, so infinite sources and `.lazy` chains work.
    # `size` is nil, which `Enumerator.new` gives us for free.
    Enumerator.new do |y|
      current = nil
      src.__send__(:__gather_each) do |x|
        hit = pattern.nil? ? blk.call(x) : (pattern === x)
        if hit
          y << current if current
          current = [x]
        else
          current ||= []
          current << x
        end
        nil
      end
      y << current if current
    end
  end

  # Mirror of `slice_before`: the boundary fires *after* an element
  # that matches. The first emitted chunk therefore always contains
  # the first element (no leading empty Array).
  def slice_after(*args, &blk)
    if blk
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 0)" unless args.empty?
      pattern = nil
    else
      raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 1)" if args.size != 1
      pattern = args[0]
    end
    src = self
    Enumerator.new do |y|
      current = []
      src.__send__(:__gather_each) do |x|
        current << x
        hit = pattern.nil? ? blk.call(x) : (pattern === x)
        if hit
          y << current
          current = []
        end
        nil
      end
      y << current unless current.empty?
    end
  end

  # Concatenates `self` with each enumerable in `enums`. Returns an
  # Enumerator that walks all of them in sequence. CRuby returns an
  # `Enumerator::Chain`, but a plain `Enumerator` satisfies every
  # `Enumerable::Chain` assertion except the class check.
  def chain(*enums)
    Enumerator::Chain.new(self, *enums)
  end
end

class Enumerator
  # Enumerator::Chain walks `self` and the provided enumerables in
  # sequence. Returned by `Enumerable#chain` and `Enumerator#+`.
  #
  # Subclasses Enumerator (as in CRuby) and points the inherited payload
  # at its own `#__chain_each`, so `#next` / `#peek` / `#+` all work
  # without further plumbing.
  class Chain < Enumerator
    # External iteration is undefined on a Chain, as in CRuby
    # (`rb_undef_method`): `chain.each.next` is the way (#2038).
    undef_method :next, :peek, :next_values, :peek_values, :feed

    def initialize(*enums)
      @__enums = enums
      # How far `#each` got, so `#rewind` only rewinds what was actually
      # iterated (CRuby's `enum_chain_rewind` walks `pos` downwards).
      @__pos = -1
      __enum_init_method__(self, :__chain_each, [], -> { size })
      self
    end
    private :initialize

    # CRuby's `enum_chain_init_copy`: an uninitialized chain says so in
    # its own words; the rest is `Enumerator#initialize_copy`, and the
    # members come along with the ivars (#1624).
    private def initialize_copy(other)
      return self if other.equal?(self)
      if __frozen?
        raise FrozenError, "can't modify frozen #{self.class}"
      end
      unless other.instance_of?(self.class)
        raise TypeError, "initialize_copy should take same class object"
      end
      raise ArgumentError, "uninitialized chain" if other.__send__(:__chain_enums).nil?
      super
    end

    private def __chain_enums
      @__enums
    end

    private def __chain_each(&block)
      each(&block)
    end

    # The arguments go to the `each` of every member (`enum_chain_each`).
    def each(*args, &block)
      unless block
        return __sized_enum(:each, args.empty? ? :size : nil, *args)
      end
      @__pos = -1
      pr = __block_object? ? block : nil
      @__enums.each_with_index do |e, i|
        @__pos = i
        if pr
          e.each(*args, &pr)
        else
          e.each(*args) { |*x| block.call(*x) }
        end
      end
      self
    end

    # CRuby hands every member the block as a Proc (`rb_block_proc` in
    # `enum_chain_each`), and a `Hash#each` among the members asks a Proc
    # another question than a block: the stand-in of `map` over
    # `->(k, v) { }` is handed two values, the one over
    # `->(k, v, *r) { }` and the one of `find` the pair (#2836). A block
    # that came as an object (a lambda, a Proc, a Symbol:
    # `Kernel#__block_object?`) is handed on as that, so a member that
    # binds a lambda its own way gets the lambda (#3278). For a block
    # written at the call, the block above says that it is that Proc,
    # and calls the block where a Proc of it would move the frame of the
    # program's block to the heap.
    __block_as_proc :each

    def size
      total = 0
      @__enums.each do |e|
        s = __check_funcall(e, :size, nil)
        return s if s.nil? || (s.respond_to?(:infinite?) && s.infinite?)
        total += s
      end
      total
    end

    # Rewinds — in reverse order — only the sources `#each` reached, and
    # only those that respond to `rewind`.
    def rewind
      i = @__pos
      while i >= 0
        e = @__enums[i]
        __check_funcall(e, :rewind, nil)
        i -= 1
      end
      @__pos = -1
      self
    end

    def inspect
      return __sprintf_repr("#<#{self.class}: uninitialized>") if @__enums.nil?
      __sprintf_repr("#<#{self.class}: #{@__enums.inspect}>")
    end
  end

end

# (Enumerator::ArithmeticSequence lives in `arithmetic_sequence.rb`,
# loaded from `startup.rb` right after this file.)

