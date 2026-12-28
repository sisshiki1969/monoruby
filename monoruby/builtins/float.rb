class Float
  def to_f
    self
  end

  # Whether the counted loop of `for v in a..self` stands for
  # `(a..self).each` (`Integer#__for_counted_q`, asked where the loop is
  # entered): as for an Integer end, unless this is a NaN, which is no
  # end of a Range (`bad value for range`). Written here so that
  # compiled code has it in line: a compare and a constant.
  private def __for_counted_q = self == self && __for_counted_num_q

  # With no digit count: the truncation `__to_i` (`to_i`, compiled in
  # line), one step down or up when it is on the wrong side. NaN and the
  # infinities raise in `__to_i` as they do in CRuby's `floor` (a native
  # call costs ~175 Ir, this ~25). A count goes to the native `__floor`
  # & co (src/builtins/numeric/float.rs).
  def floor(ndigits = (none = true; nil))
    if none
      i = __to_i
      return i > self ? i - 1 : i
    end
    __floor(ndigits)
  end

  def ceil(ndigits = (none = true; nil))
    if none
      i = __to_i
      return i < self ? i + 1 : i
    end
    __ceil(ndigits)
  end

  def truncate(ndigits = (none = true; nil))
    return __to_i if none
    __truncate(ndigits)
  end

  # Halves away from zero: the truncation, one step out when the
  # fraction (`self - i`, exact) is at least a half. A digit count or a
  # `half:` mode goes to the native `__round`.
  def round(ndigits = (none = true; nil), half: nil)
    if none && half.nil?
      i = __to_i
      f = self - i
      return f >= 0.5 ? i + 1 : (f <= -0.5 ? i - 1 : i)
    end
    __round(none ? 0 : ndigits, half)
  end

  def zero?
    self == 0.0
  end

  def positive?
    self > 0.0
  end

  def negative?
    self < 0.0
  end

  # truncate and ceil are defined in Rust for JIT compatibility

  def integer?
    false
  end

  # `flo_coerce`: the argument through `rb_Float`.
  def coerce(other)
    return [other, self] if other.is_a?(Float)
    return [other.to_f, self] if other.is_a?(Integer)
    [__Float(other), self]
  end

  def numerator
    return self if nan? || infinite?
    to_r.numerator
  end

  def denominator
    return 1 if nan?
    return 1 if infinite?
    to_r.denominator
  end

  def fdiv(other)
    self / other
  end
end

# True alias required by ruby/spec's strict
# `Klass.instance_method(:a) == Klass.instance_method(:b)` identity checks
# (the 2026-06 "rely less on shared examples" refactoring wave). The
# aliased original must already be defined (natively or above) by now.

class Float
  __define_twin :modulo, :%
  __define_twin :quo, :fdiv
end
