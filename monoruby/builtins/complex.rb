class Complex
  # Keep the component reads independent of redefinitions of real,
  # imaginary and denominator. The arithmetic still dispatches normally.
  Parts.freeze
  private_constant :Parts

  def denominator
    Parts.__real(self).denominator.lcm(Parts.__imag(self).denominator)
  end

  def numerator
    r = Parts.__real(self)
    i = Parts.__imag(self)
    d = r.denominator.lcm(i.denominator)
    # Keep the order of the component methods, then both divisions,
    # then the multiplications. A Numeric may implement any of them.
    rn = r.numerator
    rd = r.denominator
    inum = i.numerator
    id = i.denominator
    x = d / rd
    y = d / id
    Parts.__build(rn * x, inum * y)
  end

  # marshal_dump is a private instance method per CRuby.
  private :marshal_dump

  # What `Init_Complex` undefines: the Numeric methods that need an
  # ordering or a rounding, and Comparable's — a Complex answers `<=>`
  # only for a real value, and none of these.
  undef_method :%, :div, :divmod, :floor, :ceil, :modulo, :remainder,
               :round, :step, :truncate, :i
  undef_method :positive?, :negative?
  undef_method :<, :<=, :>, :>=, :between?, :clamp

  class << self
    undef_method :allocate
    undef_method :new
  end
end
