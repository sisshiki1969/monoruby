class Complex
  # The imaginary unit.
  I = Complex(0, 1)

  # The component denominators are positive integers. CRuby computes
  # their least common multiple internally, bypassing Integer#lcm (#3263).
  def Parts.__gcd(a, b)
    while b != 0
      a, b = b, a % b
    end
    a
  end
  Parts.freeze
  private_constant :Parts

  # Read the component fractions directly even when their public
  # numerator or denominator methods have changed (#3255).
  def denominator
    rd = Parts.__denominator(Parts.__real(self))
    id = Parts.__denominator(Parts.__imag(self))
    return id if rd == 1
    return rd if id == 1 || rd == id
    rd / Parts.__gcd(rd, id) * id
  end

  def numerator
    r = Parts.__real(self)
    i = Parts.__imag(self)
    rd = Parts.__denominator(r)
    id = Parts.__denominator(i)
    # Cancel the gcd before scaling to avoid forming a large common
    # denominator only to divide it by each component denominator.
    real_scale = id
    imag_scale = rd
    if rd != 1 && id != 1
      gcd = Parts.__gcd(rd, id)
      real_scale = id / gcd
      imag_scale = rd / gcd
    end
    Parts.__build(Parts.__numerator(r) * real_scale, Parts.__numerator(i) * imag_scale)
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

    # `Complex()` under the name CRuby's own C calls it by
    # (`nucomp_s_convert`). It takes no `exception:`.
    private def convert(*args)
      __Complex(*args)
    end
  end
end
