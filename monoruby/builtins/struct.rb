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
    return to_enum(:each) { size } unless block_given?
    size.times { |i| yield __slot_get(i) }
    self
  end

  # Yield [name, value] for each member.
  def each_pair(&blk)
    return to_enum(:each_pair) { size } unless block_given?
    # CRuby yields `key, value` as two values only when the block can
    # actually take two (`rb_block_pair_yield_optimizable`, i.e. min
    # arity > 1); otherwise it yields a single `[key, value]` pair. That
    # is what makes `s.each_pair { |k, v| }` and
    # `s.each_pair.map { |pair| pair }` both behave correctly — the
    # latter reaches here through Enumerable's internal `|*vs|` block.
    if blk.arity > 1
      __members.each_with_index { |m, i| yield m, __slot_get(i) }
    else
      __members.each_with_index { |m, i| yield [m, __slot_get(i)] }
    end
    self
  end

  # Array of values, in member order.
  def to_a
    Array.new(size) { |i| __slot_get(i) }
  end
  __define_twin :values, :to_a
  __define_twin :deconstruct, :to_a

  # Hash of {member => value}. Block form mirrors Hash#to_h.
  def to_h
    return Hash[each_pair.to_a] unless block_given?
    h = {}
    each_pair do |k, v|
      pair = yield k, v
      unless pair.is_a?(Array)
        ary = __check_ary(pair)
        raise TypeError, "wrong element type #{pair.class} (expected array)" if ary.nil?
        pair = ary
      end
      raise ArgumentError, "element has wrong array length (expected 2, was #{pair.size})" unless pair.size == 2
      h[pair[0]] = pair[1]
    end
    h
  end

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
    i += size if i < 0
    __invalid_struct_pos(key, i) if i < 0 || i >= size
    __slot_get(i)
  end

  # An integer index outside the struct. The index is an Integer here but
  # not necessarily a C long: a Bignum is NUM2LONG's RangeError, not an
  # offset (kept out of `[]` / `[]=`, whose in-range path then never
  # calls the conversion for an Integer).
  def __invalid_struct_pos(key, i)
    __num2long(key)
    raise IndexError, "offset #{key} too small for struct(size:#{size})" if i < 0
    raise IndexError, "offset #{key} too large for struct(size:#{size})"
  end
  private :__invalid_struct_pos

  def []=(key, value)
    unless key.is_a?(Integer)
      if key.is_a?(Symbol) || key.is_a?(String)
        # A String no Symbol exists for names no member (`rb_check_id`).
        sym = __existing_sym(key)
        i = sym && __members.index(sym)
        raise NameError.__showing("no member '", key, "' in struct", self) unless i
        raise FrozenError.new("can't modify frozen #{self.class}: #{inspect}", receiver: self) if frozen?
        return __slot_set(i, value)
      end
      key = __num2long(key)
    end
    i = key
    i += size if i < 0
    __invalid_struct_pos(key, i) if i < 0 || i >= size
    raise FrozenError.new("can't modify frozen #{self.class}: #{inspect}", receiver: self) if frozen?
    __slot_set(i, value)
  end

  def values_at(*indices)
    result = []
    indices.each do |idx|
      if idx.is_a?(Range)
        first = idx.begin
        last = idx.end
        first = 0 if first.nil?
        last = size - 1 if last.nil?
        first += size if first < 0
        raise RangeError, "#{idx} out of range" if first < 0
        last += size if last < 0
        last -= 1 if idx.exclude_end?
        (first..last).each do |i|
          result << (i < size ? __slot_get(i) : nil)
        end
      else
        i = __num2long(idx)
        adj = i
        adj += size if adj < 0
        if adj < 0
          raise IndexError, "offset #{i} too small for struct(size:#{size})"
        elsif adj >= size
          raise IndexError, "offset #{i} too large for struct(size:#{size})"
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
        idx += size if idx < 0
        if idx < 0 || idx >= size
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
        idx += size if idx < 0
        idx < 0 || idx >= size ? nil : __slot_get(idx)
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

  def deconstruct_keys(keys)
    return to_h if keys.nil?
    raise TypeError, "wrong argument type #{keys.class} (expected Array or nil)" unless keys.is_a?(Array)
    # CRuby drops the partial result entirely when the number of requested
    # keys exceeds the struct size.
    return {} if keys.size > size
    h = {}
    keys.each do |k|
      if k.is_a?(Symbol) || k.is_a?(String)
        idx = __members.index(k.to_sym)
        return h unless idx
        # Preserve the caller-supplied key (Symbol stays Symbol, String
        # stays String) per CRuby `rb_struct_deconstruct_keys`.
        h[k] = __slot_get(idx)
      else
        idx = __num2long(k)
        idx += size if idx < 0
        return h if idx < 0 || idx >= size
        # Position numbers are returned AS the original key in the output.
        h[k] = __slot_get(idx)
      end
    end
    h
  end

  # Filter / select: Enumerable's version returns Array; Struct's spec
  # also expects an Array (not a Struct).
  def select(&block)
    return to_enum(__frame_this_func) { size } unless block
    to_a.select(&block)
  end
  __define_twin :filter, :select
end

# True alias required by ruby/spec's strict
# `Klass.instance_method(:a) == Klass.instance_method(:b)` identity checks
# (the 2026-06 "rely less on shared examples" refactoring wave). The
# aliased original must already be defined (natively or above) by now.

class Struct
  __define_twin :inspect, :to_s
end
