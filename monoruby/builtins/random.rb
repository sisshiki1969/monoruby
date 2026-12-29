# Random::Formatter wiring.
#
# CRuby wires the (initially method-less) `Random::Formatter` module into
# `Random::Base` and `Random`'s singleton class at boot (random.c): both
# instances and the class itself dispatch through it, and requiring
# `random/formatter` (directly, or via `securerandom`) fills the module in
# with the formatting helpers — `hex`, `base64`, `alphanumeric`, `uuid`, …
# The primitives those helpers build on (`rand` / `random_number`) are native
# (`src/builtins/random.rs`), defined directly on Random and its superclass,
# so they win over the module for Random itself while still backing
# SecureRandom, which only extends the module.
class Random
  module Formatter
    # CRuby implements these two in C (random.c) for any receiver that
    # provides `bytes` — that is what lets `SecureRandom` (which only
    # `extend`s this module and defines `bytes`) answer `random_number` /
    # `alphanumeric` / `uuid`, …  Random itself never reaches these: its
    # native `rand` / `random_number` are defined directly on the class
    # (src/builtins/random.rs) and win over the included module.
    def random_number(n = nil)
      # rand_random_number: a limit that gives no value (nil, zero, a
      # negative number, an empty range) falls back to a float in
      # [0, 1); anything that is not a limit at all is an error.
      v = __formatter_rand(n)
      return __formatter_float if v.nil?
      raise ArgumentError, "invalid argument - #{n}" if v == false
      v
    end
    alias rand random_number

    # rand_random: a number in 0...n for an Integer limit, a float in
    # [0, n) for a Float one, a member of a Range, nil when the limit gives
    # no value and false when it is not one.
    private def __formatter_rand(n)
      return nil if n.nil?
      unless n.is_a?(Float)
        i = __formatter_check_int(n)
        unless i.nil?
          return nil if i <= 0
          return __formatter_uint(i - 1)
        end
      end
      f = __formatter_check_float(n)
      unless f.nil?
        raise Errno::EDOM unless f.finite?
        return nil if f < 0.0
        r = __formatter_float
        return f > 0.0 ? r * f : r
      end
      __formatter_range(n)
    end

    # rand_range (random.c).
    private def __formatter_range(range)
      if range.is_a?(Range)
        b = range.begin
        e = range.end
        excl = range.exclude_end?
      elsif range.respond_to?(:begin) && range.respond_to?(:end) &&
            range.respond_to?(:exclude_end?) && !range.is_a?(Enumerator::ArithmeticSequence)
        b = range.begin
        e = range.end
        excl = range.exclude_end?
      else
        return false
      end
      raise Errno::EDOM if b.nil? || e.nil?
      return false unless e.respond_to?(:-)
      vmax = e - b
      raise Errno::EDOM if vmax.nil?
      v = nil
      if !vmax.is_a?(Float) && !(i = __formatter_check_int(vmax)).nil?
        max = excl ? i - 1 : i
        v = __formatter_uint(max) if max >= 0
      elsif !(f = __formatter_check_float(vmax)).nil?
        max = f
        if max.infinite?
          min = __Float(b) / 2.0
          max = __Float(e) / 2.0
          mid = max + min
          max -= min
          if max > 0.0
            return (__formatter_float(excl) - 0.5) * max * 2 + mid
          end
        elsif max.nan?
          raise Errno::EDOM
        end
        if max > 0.0
          v = __formatter_float(excl) * max
        elsif max == 0.0 && !excl
          v = 0.0
        end
      end
      return nil if v.nil?
      if v.is_a?(Float) && !(bf = __formatter_check_float(b)).nil?
        return v + bf
      end
      b + v
    end

    # rb_check_to_int: an Integer, or what #to_int answers if that is one.
    private def __formatter_check_int(x)
      return x if x.is_a?(Integer)
      return nil unless x.respond_to?(:to_int, true)
      i = x.__send__(:to_int)
      i.is_a?(Integer) ? i : nil
    end

    # rb_check_to_float: a Numeric's #to_f, nil for anything else.
    private def __formatter_check_float(x)
      return x if x.is_a?(Float)
      return nil unless x.is_a?(Numeric)
      f = x.to_f
      unless f.is_a?(Float)
        raise TypeError, "can't convert #{x.class} to Float (#{x.class}#to_f gives #{f.class})"
      end
      f
    end

    # A uniform Integer in 0..max: rejection sampling over the minimal bit
    # width (rb_random_ulong_limited / limited_big_rand).
    private def __formatter_uint(max)
      return 0 if max == 0
      bits = max.bit_length
      nbytes = (bits + 7) / 8
      mask = (1 << bits) - 1
      loop do
        v = bytes(nbytes).unpack1("H*").to_i(16) & mask
        return v if v <= max
      end
    end

    # 53 random bits -> float in [0, 1), the standard IEEE-754 recipe; in
    # [0, 1] when *excl* is false.
    private def __formatter_float(excl = true)
      bits = bytes(8).unpack1("Q>") >> 11
      excl ? bits * (1.0 / (1 << 53)) : bits * (1.0 / ((1 << 53) - 1))
    end
  end

  Base.include Formatter
  class << self
    include Random::Formatter
  end
end
