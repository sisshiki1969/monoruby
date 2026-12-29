# Every member read / write below goes through the private `__slot_get`
# / `__slot_set` builtins (the raw slot vector), not the member
# accessors: CRuby's `Struct#to_a` / `#[]` / `#each` / ... read
# `RSTRUCT_GET` directly, so a subclass overriding an accessor (Rails'
# `ParamsWrapper::Options#name` computes a default over `to_h`) still
# sees the stored value here.
class Struct
  include Enumerable

  # Yield each value.
  # Returns self when a block is given, an Enumerator (sized to size)
  # otherwise.
  def each
    return __sized_enum(:each, :__size) unless __block_given?
    __size.times { |i| yield __slot_get(i) }
    self
  end

  # Yield [name, value] for each member.
  #
  # CRuby yields `key, value` as two values when the block can take two
  # (`rb_block_pair_yield_optimizable`: not a lambda, and more than one
  # argument required), and the pair otherwise. A block written in Ruby
  # that requires two binds the pair exactly as it binds the two values,
  # so the pair is what it gets here; the blocks that can tell are the
  # ones of the core that stand in for CRuby's C blocks
  # (`__yield_pair_as_values?`): the one of `find`, and the one of `map`
  # over a block that requires two, which may be a lambda or a Method
  # that refuses the pair (`s.each_pair.map(&->(k, v) { })`, #2836).
  #
  # No `&blk` parameter, as in `Hash#map`: a Proc of the block is not
  # needed for the question, and making one moves the caller's frame to
  # the heap.
  def each_pair
    return __sized_enum(:each_pair, :__size) unless __block_given?
    if __yield_pair_as_values?
      __members.each_with_index { |m, i| yield m, __slot_get(i) }
    else
      __members.each_with_index { |m, i| yield [m, __slot_get(i)] }
    end
    self
  end

  # Array of values, in member order.
  def to_a
    Array.new(__size) { |i| __slot_get(i) }
  end
  __define_twin :values, :to_a
  # What `select` walks: the members, whatever a subclass's `to_a` answers.
  alias __to_a to_a
  private :__to_a
  __define_twin :deconstruct, :to_a

  # Index access: by Integer, Symbol, or String. Negative indices count
  # from the end. Anything that is not a Symbol or a String is read as
  # an integer index with NUM2LONG, as CRuby's `rb_struct_pos` reads it:
  # a Float truncates, `#to_int` is called, and a `#to_int` that answers
  # a non-Integer is "can't convert X to Integer (X#to_int gives Y)".
  def [](key)
    unless key.is_a?(Integer)
      if key.is_a?(Symbol) || key.is_a?(String)
        # A String no Symbol exists for names no member (`rb_check_id`).
        sym = __existing_sym(key)
        i = sym && __members.index(sym)
        raise NameError.__showing("no member '", key, "' in struct", self) unless i
        return __slot_get(i)
      end
      key = __num2long(key)
    end
    i = key
    i += __size if i < 0
    __invalid_struct_pos(key, i) if i < 0 || i >= __size
    __slot_get(i)
  end

  # An integer index outside the struct. The index is an Integer here but
  # not necessarily a C long: a Bignum is NUM2LONG's RangeError, not an
  # offset (kept out of `[]` / `[]=`, whose in-range path then never
  # calls the conversion for an Integer).
  def __invalid_struct_pos(key, i)
    __num2long(key)
    raise IndexError, "offset #{key} too small for struct(size:#{__size})" if i < 0
    raise IndexError, "offset #{key} too large for struct(size:#{__size})"
  end
  private :__invalid_struct_pos

  def []=(key, value)
    unless key.is_a?(Integer)
      if key.is_a?(Symbol) || key.is_a?(String)
        # A String no Symbol exists for names no member (`rb_check_id`).
        sym = __existing_sym(key)
        i = sym && __members.index(sym)
        raise NameError.__showing("no member '", key, "' in struct", self) unless i
        raise FrozenError.new("can't modify frozen #{self.class}: #{inspect}", receiver: self) if __frozen?
        return __slot_set(i, value)
      end
      key = __num2long(key)
    end
    i = key
    i += __size if i < 0
    __invalid_struct_pos(key, i) if i < 0 || i >= __size
    raise FrozenError.new("can't modify frozen #{self.class}: #{inspect}", receiver: self) if __frozen?
    __slot_set(i, value)
  end

  def values_at(*indices)
    result = []
    indices.each do |idx|
      if idx.is_a?(Range)
        first = idx.begin
        last = idx.end
        first = 0 if first.nil?
        last = __size - 1 if last.nil?
        first += __size if first < 0
        raise RangeError, "#{idx} out of range" if first < 0
        last += __size if last < 0
        last -= 1 if idx.exclude_end?
        (first..last).each do |i|
          result << (i < __size ? __slot_get(i) : nil)
        end
      else
        i = __num2long(idx)
        adj = i
        adj += __size if adj < 0
        if adj < 0
          raise IndexError, "offset #{i} too small for struct(size:#{__size})"
        elsif adj >= __size
          raise IndexError, "offset #{i} too large for struct(size:#{__size})"
        end
        result << __slot_get(adj)
      end
    end
    result
  end

  def dig(key, *rest)
    val =
      if key.is_a?(Integer)
        idx = __num2long(key)
        idx += __size if idx < 0
        if idx < 0 || idx >= __size
          nil
        else
          __slot_get(idx)
        end
      elsif key.is_a?(Symbol) || key.is_a?(String)
        key = __existing_sym(key) if key.is_a?(String)
        idx = key && __members.index(key)
        idx ? __slot_get(idx) : nil
      else
        # `rb_struct_lookup`: an index is read with NUM2LONG, and one
        # out of range is nil.
        idx = __num2long(key)
        idx += __size if idx < 0
        idx < 0 || idx >= __size ? nil : __slot_get(idx)
      end
    return val if rest.empty? || val.nil?
    # `rb_obj_dig`: the next level is asked by `rb_check_funcall`.
    return val.dig(*rest) if val.is_a?(::Array) || val.is_a?(::Hash)
    undef_ = __undef
    cur = val
    val = __check_funcall(cur, :dig, undef_, *rest)
    raise TypeError, "#{cur.class} does not have #dig method" if undef_.equal?(val)
    val
  end

  # Filter / select: Enumerable's version returns Array; Struct's spec
  # also expects an Array (not a Struct).
  def select(&block)
    return __sized_enum(__frame_this_func, :__size) unless block
    __to_a.select(&block)
  end
  __define_twin :filter, :select
end

