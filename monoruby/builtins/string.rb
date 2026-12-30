# The namespace of `unicode_normalize/normalize`, which CRuby makes at
# start and fills when the file is loaded. `String#unicode_normalize`
# does not need it here (it is native).
module UnicodeNormalize
end

class String
  # CRuby's String is Comparable, and `between?` / `clamp` come from it —
  # they were simply missing here. The ordering operators stay native
  # (builtins/string.rs): a method defined on the class wins over the
  # module's, so including this adds the two methods without moving
  # `<` / `<=` / `>` / `>=` onto the slower `<=>`-based path.
  include Comparable

  class << self
    # CRuby's String has a `new` of its own (`rb_str_s_new`, a singleton
    # method of String), so `String.method(:new)` is `String.new` and
    # not `Class#new`. The body is `Class#new`'s, and compiles the same
    # way (see builtins/class.rb).
    def new(...)
      o = __builtin_allocate__
      o.__builtin_initialize__(...)
      o
    end
  end

  # `rb_str_to_s`: a String is its own `to_s`, but a *subclass*
  # instance converts to a plain String.
  def to_s
    instance_of?(String) ? self : String.new(self)
  end
  __define_twin :to_str, :to_s

  def insert(index, other)
    # `rb_str_insert`: -1 appends, any other negative index counts from
    # one past the end, and the rest is `rb_str_update(str, pos, 0,
    # other)` -- `[]=`, which converts `other` before it range-checks
    # the index and names the index it was given in its IndexError.
    index = __num2long(index)
    if index == -1
      __shl(other.is_a?(String) ? other : __to_str(other))
    else
      index += 1 if index < 0
      self[index, 0] = other
    end
    self
  end

  # `rb_str_each_byte`: the length is re-read every iteration, so a
  # block that shrinks the receiver stops early, as in CRuby. Written as
  # a plain loop rather than `bytes.each(&block)` — that built a
  # bytesize-element Array and a Proc per call, and the JIT inlines
  # `bytesize` / `getbyte` / `yield` here, which makes this about 3x
  # faster per byte.
  def each_byte
    return __sized_enum(:each_byte, :__bytesize) unless __block_given?
    i = 0
    while i < __bytesize
      yield __getbyte(i)
      i += 1
    end
    self
  end

  # Keep the no-block bulk copy. As in each_byte, yield directly so the
  # JIT can inline the block and re-read the length after every yield.
  def bytes
    return __byte_array unless __block_given?
    i = 0
    while i < __bytesize
      yield __getbyte(i)
      i += 1
    end
    self
  end

  # Empties the string in place. Encoding is preserved.
  def clear
    __bytesplice(0, __bytesize, "")
    self
  end

  # `rb_str_upto_each`'s "both ends are all digits" test.
  def __all_digits?
    n = __bytesize
    return false if n == 0
    i = 0
    while i < n
      b = __getbyte(i)
      return false if b < 48 || b > 57
      i += 1
    end
    true
  end

  def upto(max, exclusive = false)
    # CRuby coerces `max` via `to_str`; anything else (Integer,
    # Symbol, an object without `to_str`) raises TypeError before
    # we look at length / `<=>`.
    max = __to_str(max) unless max.is_a?(String)
    return __sized_enum(:upto, nil, max, exclusive) unless __block_given?
    # Encoding compatibility: CRuby raises `Encoding::CompatibilityError`
    # when the receiver and `max` have incompatible encodings (matters
    # for non-ASCII content; pure-ASCII strings remain compatible
    # across all ASCII-compatible encodings).
    # Two ASCII-only Strings are compatible whatever their encodings.
    if !(__ascii_only? && max.ascii_only?) && Encoding.compatible?(self, max).nil?
      raise Encoding::CompatibilityError,
            "incompatible character encodings: #{self.encoding} and #{max.encoding}"
    end
    # Two CRuby special cases:
    #   1. Both ends are all-digit strings → iterate as integers
    #      (`"8".upto("11")` yields "8".."11"). Falls through to
    #      `Integer#upto` so we get the same iteration count even when
    #      the strings differ in length.
    #   2. Both ends are single ASCII characters → iterate by byte
    #      (`"9".upto("A")` yields "9", ":", ";", "<", "=", ">", "?",
    #      "@", "A"). The default `succ` would jump "9"→"10", which
    #      would never reach a single-char max.
    if __all_digits? && max.__all_digits?
      from = self.to_i
      to = max.to_i
      width = __length
      if exclusive
        from.upto(to - 1) { |i| yield i.to_s.rjust(width, "0") }
      else
        from.upto(to) { |i| yield i.to_s.rjust(width, "0") }
      end
      return self
    end
    if __length == 1 && max.length == 1 && __ascii_only? && max.ascii_only?
      from = bytes[0]
      to = max.bytes[0]
      stop = exclusive ? to - 1 : to
      (from..stop).each { |b| yield b.chr }
      return self
    end
    # CRuby's `rb_str_upto_each` walks until the current value equals
    # `max.succ`, not until it passes `max`, and stops as soon as the
    # successor outgrows `max` or comes back empty. Both guards matter
    # for an empty receiver: `"".succ` is `""`, so `"".upto("")` would
    # otherwise yield for ever (it is `[]` in CRuby, since `""` is
    # already `max.succ`), and `"".upto("a")` yields exactly once.
    n = __cmp(max)
    return self if n > 0 || (exclusive && n == 0)
    after_end = max.succ
    current = self
    while current != after_end
      # The successor is taken before the block runs, as CRuby does, so
      # a block that mutates the yielded string cannot steer the walk.
      nxt = (exclusive || current != max) ? current.succ : nil
      yield current
      break if nxt.nil?
      current = nxt
      break if exclusive && current == max
      break if current.length > max.length || current.empty?
    end
    self
  end

  # +@ is a Rust builtin (it must detect chilled strings, which have
  # no Ruby-level predicate).
end
