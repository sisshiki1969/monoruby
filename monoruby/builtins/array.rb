class Array
  include Enumerable

  # Use the same operations even when an Array subclass has its own
  # __aref, or the index has a singleton class. None of those lookups
  # should be visible to Ruby code.
  IndexAccess.freeze
  private_constant :IndexAccess

  def [](index, length = (single = true; nil))
    return IndexAccess.__read(self, index, length) unless single
    if IndexAccess.__sequence?(index)
      IndexAccess.__slice_array(self, index)
    else
      IndexAccess.__read(self, index)
    end
  end
  __define_twin :slice, :[]

  # NOTE: no `def self.new` here. It used to be defined as
  # `o = allocate; o.__send__(:initialize, ...); o`, which predates the
  # Ruby-level `Class#new`. That override is now both slower and less
  # correct than inheriting `Class#new`:
  #   * `__send__` is registered with rest + kwrest, so the forwarded
  #     `initialize` call missed every JIT forwarding fast path and fell
  #     back to the generic argument re-parse plus an eagerly
  #     materialized rest Array per call (~8x slower than the inherited
  #     trampoline, which reaches `Array#initialize` — 0/2 positionals,
  #     no rest, no keywords — through the inline path); and
  #   * it dispatched the *public* `allocate`, so a user-defined
  #     `self.allocate` on an Array subclass was honoured. CRuby's
  #     `Array.new` bypasses it, which is what `Class#new` does via
  #     `__builtin_allocate__`.

  # NOTE: `sample`, `shuffle` and `shuffle!` are native
  # (`builtins/array.rs`). They share one `random:` resolver and one
  # `RAND_UPTO`, so the keyword behaves identically across all three.

  # Array#initialize
  # new(size = 0, val = nil) / new(ary) / new(size) {|index| ... }
  #
  # In Ruby so a hot `Array.new` site gets JIT-specialized argument
  # binding and, for the block form, an inlined `yield` per element
  # (the native version paid a native->Ruby block invocation each).
  # The heavy legs stay native: `__init_fill` (bulk fill + size
  # checks), `__init_from` (the `#to_ary` contents protocol),
  # and `__size_to_int` (implicit
  # `#to_int` coercion). This is the only definition — nothing in the
  # startup sequence constructs an Array with arguments before this
  # file loads, so no native fallback exists.
  #
  # The `#to_ary` probe is gated on the argument NOT being an Integer,
  # mirroring CRuby's `!FIXNUM_P` fast path in `rb_ary_initialize`:
  # defining `Integer#to_ary` never hijacks `Array.new(5)`. (For a
  # Bignum CRuby would still probe; monoruby's Integer is one class,
  # so a Bignum skips the probe too — `__init_fill`'s size checks then
  # reject it: ArgumentError within the i64 range, RangeError beyond,
  # matching CRuby's NUM2LONG + "array size too big" order.)
  private def initialize(size = (no_size = true; nil), val = (no_val = true; nil))
    if no_size
      __init_fill(0, nil)
      # CRuby: rb_warning — emitted only when $VERBOSE is true (-w/-W).
      __warn_caller "warning: given block not used" if __block_given? && $VERBOSE
      return self
    end
    if size.is_a?(Integer)
      n = size
    else
      if no_val
        r = __init_from(size)
        return r if r
      end
      n = __size_to_int(size)
    end
    if n < 0
      # CRuby's NUM2LONG runs before its negative check, so a negative
      # Bignum below the `long` range is a RangeError, not ArgumentError.
      raise RangeError, "bignum too big to convert into 'long'" if n < -9223372036854775808
      raise ArgumentError, "negative array size"
    end
    if __block_given?
      # CRuby: rb_warn — shown at the default warning level, silent
      # only under -W0 ($VERBOSE == nil).
      unless no_val || $VERBOSE.nil?
        __warn_caller "warning: block supersedes default value argument"
      end
      # `yield` here specializes against the literal block at the
      # user's `Array.new { .. }` site: `resolve_given_block` follows
      # the `Class#new` forwarding chain, so each element is an inlined
      # block call. Incremental push keeps CRuby's partial-contents
      # semantics when the block `break`s.
      # CRuby checks the size, and allocates the Array, before running
      # the block: the `long` range, ARY_MAX_SIZE, then a NoMemoryError
      # when the allocator refuses it (as `__init_fill` does).
      if n > 16777216
        raise RangeError, "bignum too big to convert into 'long'" if n > 9223372036854775807
        raise ArgumentError, "array size too big" if n > 0x0fff_ffff_ffff_ffff
        __array_capa_check(n)
      end
      __init_fill(0, nil)
      i = 0
      while i < n
        self << yield(i)
        i += 1
      end
      return self
    end
    __init_fill(n, val)
    self
  end

  # The methods below read and write the receiver with `__size`,
  # `__aref` and `__aset` (private, builtins/array.rs), never with
  # `size`, `[]` and `[]=`: those are ordinary method calls, which an
  # Array subclass may have overridden, and CRuby's C calls no method
  # to walk an Array (`RARRAY_LEN` / `RARRAY_AREF`). `__aref(i)` takes an
  # Integer (`rb_ary_entry`), and `__aref(start, len)` answers a plain
  # Array whatever the receiver's class, which is also how a working
  # copy is taken (`self.dup` would keep the subclass).
  #
  # The exception is the size of the Enumerator that `each_with_index`,
  # `partition`, `flat_map` and `filter_map` answer without a block:
  # those are Enumerable's methods in CRuby, whose `enum_size` does call
  # `size`.

  # `first` / `last` as CRuby's array.rb writes them: the no-argument
  # form never leaves Ruby, so the JIT compiles it to an element load
  # (`a.first` 81 -> ~25 Ir), and `first(n)` goes to the native
  # `__first` (builtins/array.rs).
  def first(n = (none = true; nil))
    return __aref(0) if none
    __first(n)
  end

  def last(n = (none = true; nil))
    return __aref(-1) if none
    __last(n)
  end

  # `rb_enum_values_pack` on the values a block was called with, gathered
  # by a `*rest` parameter: `nil` for none, the value itself for one, the
  # Array for more. Enumerable's blocks call it on their rest parameter;
  # where the JIT hands that parameter over without building it
  # (`doc/escape_analysis.md`), none and one make no Array at all.
  def __values_pack
    n = __size
    n > 1 ? self : n == 1 ? __aref(0) : nil
  end

  # The other half of the same: a block that passes its values on as they
  # came reads `size`, `first` and `last`, yields one or two values as
  # they are, and spreads the Array only for three or more (`nil` spreads
  # to nothing, for none).
  def __values_many
    __size > 2 ? self : nil
  end

  # The first and the last of those values, under names of the core's own:
  # `first` and `last` are the program's to redefine.
  def __values_first = __aref(0)
  def __values_last = __aref(-1)

  # `rb_ary_to_a`: the receiver itself, or a plain Array of the elements
  # of an instance of a subclass.
  def to_a
    instance_of?(::Array) ? self : __aref(0, __size)
  end

  # `rb_ary_fetch`. The warning comes first, whether or not the index is
  # in range, and the block is given the argument as it was passed, not
  # the Integer it converted to.
  def fetch(index, default = (no_default = true; nil))
    if __block_given? && !no_default
      __warn_caller "warning: block supersedes default value argument"
    end
    i = __num2long(index)
    n = __size
    j = i < 0 ? i + n : i
    return __aref(j) if j >= 0 && j < n
    return yield(index) if __block_given?
    return default unless no_default
    raise IndexError, "index #{i} outside of array bounds: #{-n}...#{n}"
  end

  def each
    return __sized_enum(:each, :__size) unless __block_given?
    i = 0
    while i < __size
      yield __aref(i)
      i += 1
    end
    self
  end

  # `each` as defined here, for code that walks an Array's storage
  # whatever its class's `each` says (`Set.new(ary)`).
  alias __builtin_each each
  private :__builtin_each

  def reverse_each
    return __sized_enum(:reverse_each, :__size) unless __block_given?
    # `rb_ary_reverse_each`: the length is read again after every
    # element, so a block that shrinks the receiver moves the walk down
    # to what is left.
    i = __size - 1
    while i >= 0
      yield __aref(i)
      i -= 1
      i = __size - 1 if i >= __size
    end
    self
  end

  # `each_with_index`, `partition`, `flat_map` / `collect_concat`,
  # `filter_map`, `find_all` and `tally` are Enumerable's in CRuby, which
  # walk the elements with `each`: an Array subclass that overrides
  # `each` gets Enumerable's method (#2219). (`group_by` below and
  # `grep`, `inject` / `reduce` and `sort_by`, written in Rust, make the
  # same test.) Arguments are `each`'s, so with any it is Enumerable's
  # method as well: `Array#each` refuses them, a subclass's may not.
  def each_with_index(*args)
    return super unless args.empty? && __each_basic?
    return __sized_enum(:each_with_index, :size) unless __block_given?
    i = 0
    while i < __size
      yield __aref(i), i
      i += 1
    end
    self
  end

  # `max_by` / `min_by` with a block and no count: Enumerable's in CRuby
  # (`max_by_i` / `min_by_i` under `each`), a loop over the storage here,
  # so that the JIT compiles the block and the `<=>` of its values into
  # it. The first element's value is the first extreme, and a later
  # element replaces it only when its value is strictly greater (less),
  # so the first of several equals wins. Everything else (no block, a
  # count, a subclass with its own `each`: #2219) is Enumerable's method.
  def max_by(n = nil)
    return super unless __block_given? && n.nil? && __each_basic?
    return nil if __size == 0
    elem = __aref(0)
    key = yield(elem)
    i = 1
    while i < __size
      x = __aref(i)
      k = yield(x)
      c = k <=> key
      c = __cmpint(c, k, key) unless c.is_a?(::Integer)
      if c > 0
        elem = x
        key = k
      end
      i += 1
    end
    elem
  end

  def min_by(n = nil)
    return super unless __block_given? && n.nil? && __each_basic?
    return nil if __size == 0
    elem = __aref(0)
    key = yield(elem)
    i = 1
    while i < __size
      x = __aref(i)
      k = yield(x)
      c = k <=> key
      c = __cmpint(c, k, key) unless c.is_a?(::Integer)
      if c < 0
        elem = x
        key = k
      end
      i += 1
    end
    elem
  end

  # `sort_by` on an Array: the block's values are gathered by a loop
  # here, so that the JIT compiles the block into it, and the elements
  # are ordered by them natively (`__sort_by_keys`). The elements are
  # taken as the block is given them, the receiver being the block's to
  # change. Without a block, or for a subclass with its own `each`
  # (#2219), it is Enumerable's method.
  def sort_by
    return super unless __block_given? && __each_basic?
    keys = []
    vals = []
    i = 0
    while i < __size
      x = __aref(i)
      keys << yield(x)
      vals << x
      i += 1
    end
    __sort_by_keys(keys, vals)
  end

  def sort_by!
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    __modify_check if __frozen?
    # CRuby's is `replace(sort_by { .. })`, which a subclass's `each` is
    # part of.
    return __sort_by_keys!(nil, sort_by { |x| yield(x) }) unless __each_basic?
    keys = []
    vals = []
    i = 0
    while i < __size
      x = __aref(i)
      keys << yield(x)
      vals << x
      i += 1
    end
    __sort_by_keys!(keys, vals)
  end

  # The block forms of `max` / `min`: what `ary.max { |a, b| .. }` runs
  # in place of the native method, so that the JIT compiles the block
  # into this loop (`Store::block_form_name`). Nothing else reaches them:
  # the names resolve to the native methods, which do the same from Rust
  # (`min_max_block` in src/builtins/array.rs) — the element is the
  # block's first argument and the running extreme its second, and the
  # length is read every round, the block being free to change the
  # receiver. Their frames are named after the methods.
  def __max_block
    return nil if __size == 0
    best = __aref(0)
    i = 1
    while i < __size
      x = __aref(i)
      c = yield(x, best)
      c = __cmpint(c, x, best) unless c.is_a?(::Integer)
      best = x if c > 0
      i += 1
    end
    best
  end

  def __min_block
    return nil if __size == 0
    best = __aref(0)
    i = 1
    while i < __size
      x = __aref(i)
      c = yield(x, best)
      c = __cmpint(c, x, best) unless c.is_a?(::Integer)
      best = x if c < 0
      i += 1
    end
    best
  end
  private :__max_block, :__min_block

  def map!
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    __modify_check if __frozen?
    i = 0
    while i < __size
      __aset(i, yield(__aref(i)))
      i += 1
    end
    self
  end
  __define_twin :collect!, :map!

  def map
    # `__frame_this_func`, not `:map`: the Enumerator records the method
    # entry the call reached, so `[1, 2].collect` reads `…:collect` while a
    # user's `alias my_map map` reads `…:map` (CRuby names it with
    # `rb_frame_this_func()`).
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    n = __size
    res = Array.new(n)
    i = 0
    while i < __size
      res[i] = yield(__aref(i))
      i += 1
    end
    # `rb_ary_collect` pushes one value per element it yielded: a block
    # that shrank the receiver leaves a shorter result, not one padded
    # with nil.
    res = res[0, i] if i < n
    res
  end
  __define_twin :collect, :map

  #def product(*lists)
  #  if lists.empty?
  #    return self.map {|x| [x] }
  #  end
  #  l = lists.shift
  #  res = []
  #  for e1 in self
  #    for e2 in l.product(*lists)
  #      res << [e1, *e2]
  #    end
  #  end
  #  res
  #end

  def bsearch
    return __sized_enum(:bsearch, nil) unless __block_given?
    low = 0
    high = __size
    mode = nil
    while low < high
      mid = (low + high) / 2
      val = __aref(mid)
      res = yield(val)

      if mode.nil?
        if res == true || res == false || res.nil?
          mode = :find_min
        elsif res.is_a?(Numeric)
          mode = :find_exact
        else
          raise TypeError, "wrong argument type #{res.class} (must be numeric, true, false or nil)"
        end
      end

      case mode
      when :find_min
        if res
          high = mid
        else
          low = mid + 1
        end
      when :find_exact
        # A negative answer says the wanted element is smaller than
        # this one (`{ |x| target <=> x }`): search the left half.
        if res.nil?
          low = mid + 1
        elsif res < 0
          high = mid
        elsif res > 0
          low = mid + 1
        else
          return val
        end
      end
    end
    mode == :find_min ? __aref(low) : nil
  end

  def dig(idx, *rest)
    val = __aref(idx)
    return val if rest.empty? || val.nil?
    # `rb_obj_dig`: the next level is asked by `rb_check_funcall`.
    return val.dig(*rest) if val.is_a?(::Array) || val.is_a?(::Hash)
    undef_ = __undef
    cur = val
    val = __check_funcall(cur, :dig, undef_, *rest)
    raise TypeError, "#{cur.class} does not have #dig method" if undef_.equal?(val)
    val
  end

  # `rb_ary_sum`. Without a block it is native (`__sum`,
  # builtins/array.rs), where a scan over Fixnums costs a few
  # instructions an element; with one it is the same three phases here,
  # so that the JIT compiles the block into the loop.
  #
  # While the initial value and the block's values are Integers or
  # Rationals, the sum is exact. From the first Float on it is the
  # Kahan-Babuska compensated summation over doubles, into which Integers
  # and Rationals are converted; the compensation is added once, at the
  # end. A value that is no number ends that too (dropping the
  # compensation, as CRuby does), and the rest is `+` on whatever the
  # values are, which is also where an initial value that is no number
  # starts.
  #
  # A Float initial value is the first term of the compensated sum, ahead
  # of the value that ended the exact phase. CRuby 4.0 runs the block a
  # second time for that element; here it runs once (as on ruby master).
  #
  # What is a number is asked of the class (`::Float === e`), which calls
  # nothing, as `rb_ary_sum` reads the type: `is_a?` is the term's own
  # method, absent from a BasicObject and free to answer anything (#2769).
  def sum(init = (no_init = true; 0))
    # Each arm hands the call on with the arguments it came with, which is
    # the shape the JIT compiles as a call of `__sum` itself.
    return (no_init ? __sum : __sum(init)) unless __block_given?
    return init if __size == 0
    i = 0
    v = init
    float_init = ::Float === init
    if float_init || ::Integer === init || ::Rational === init
      v = 0 if float_init
      ints = 0
      rats = nil
      e = nil
      exact = true
      while i < __size
        e = yield(__aref(i))
        i += 1
        if ::Integer === e
          ints += e
        elsif ::Rational === e
          rats = rats.nil? ? e : rats + e
        else
          exact = false
          break
        end
      end
      v = ints + v if ints != 0
      v = rats + v unless rats.nil?
      return float_init ? init + v : v if exact
      if float_init || ::Float === e
        f = __num2dbl(v)
        c = 0.0
        x = float_init ? init : e
        again = float_init
        number = true
        while true
          if x - x == 0.0 && f - f == 0.0
            # Both finite, which is the usual case.
            t = f + x
            if (f < 0.0 ? -f : f) >= (x < 0.0 ? -x : x)
              c += (f - t) + x
            else
              c += (x - t) + f
            end
            f = t
          elsif f != f
            # NaN stays.
          elsif x != x
            f = x
          elsif x - x != 0.0
            # An infinity: NaN against the opposite one.
            f = (f - f != 0.0 && (x > 0.0) != (f > 0.0)) ? ::Float::NAN : x
          end
          if again
            again = false
          else
            break unless i < __size
            e = yield(__aref(i))
            i += 1
          end
          if ::Float === e
            x = e
          elsif ::Integer === e || ::Rational === e
            x = __num2dbl(e)
          else
            number = false
            break
          end
        end
        return f + c if number
        v = f
      end
      v = v.__send__(:+, e)
    end
    # `rb_funcall(v, '+', 1, e)`, a function call: a private or protected
    # `+` is called (#2726). Spelled with a literal Symbol, which the JIT
    # compiles as the call itself.
    while i < __size
      v = v.__send__(:+, yield(__aref(i)))
      i += 1
    end
    v
  end

  def tally(hash = nil)
    return __tally_into(hash) unless hash.nil? && __each_basic?
    h = {}
    # `tally_up`: the element is the key as it is (see `__tally_into`).
    each { |x| __tally_up(h, x) }
    h
  end

  # `select` / `reject` / `partition` / `flat_map` are Ruby so that the
  # JIT compiles the block into the loop: written in Rust, every element
  # costs a call out to the block and back, and the collected values
  # have to be rooted by hand across it. Here they sit in the frame.
  def select
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    res = []
    i = 0
    while i < __size
      # The element is read again after the block, as `rb_ary_select`
      # reads it: what the block stored there (or nil, once the block
      # shrank the receiver) is what is collected.
      res << __aref(i) if yield(__aref(i))
      i += 1
    end
    res
  end
  __define_twin :filter, :select

  # `select!` / `filter!`, `keep_if`, `reject!` and `delete_if`: CRuby's
  # `select_bang_i` / `reject_bang_i` under `rb_ensure`. The elements that
  # stay are moved to the front as the walk goes, and `__close_gap`
  # (`select_bang_ensure`) drops what is left between them and the
  # elements not looked at yet, however the method is left: at the end, by
  # a `break` or by an exception, which keeps the element whose block
  # raised and everything after it.
  def select!
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    __modify_check if __frozen?
    seen = 0
    kept = 0
    begin
      while seen < __size
        x = __aref(seen)
        if yield(x)
          __aset(kept, x) if kept != seen
          kept += 1
        end
        seen += 1
      end
    ensure
      __close_gap(kept, seen) if kept < seen
    end
    kept == seen ? nil : self
  end
  __define_twin :filter!, :select!

  def keep_if
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    __modify_check if __frozen?
    seen = 0
    kept = 0
    begin
      while seen < __size
        x = __aref(seen)
        if yield(x)
          __aset(kept, x) if kept != seen
          kept += 1
        end
        seen += 1
      end
    ensure
      __close_gap(kept, seen) if kept < seen
    end
    self
  end

  def reject!
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    __modify_check if __frozen?
    seen = 0
    kept = 0
    begin
      while seen < __size
        x = __aref(seen)
        unless yield(x)
          __aset(kept, x) if kept != seen
          kept += 1
        end
        seen += 1
      end
    ensure
      __close_gap(kept, seen) if kept < seen
    end
    kept == seen ? nil : self
  end

  def delete_if
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    __modify_check if __frozen?
    seen = 0
    kept = 0
    begin
      while seen < __size
        x = __aref(seen)
        unless yield(x)
          __aset(kept, x) if kept != seen
          kept += 1
        end
        seen += 1
      end
    ensure
      __close_gap(kept, seen) if kept < seen
    end
    self
  end

  # Enumerable's in CRuby, unlike `select`: it collects each element as
  # `each` yielded it.
  def find_all
    return super unless __each_basic?
    return __sized_enum(:find_all, :size) unless __block_given?
    res = []
    i = 0
    while i < __size
      x = __aref(i)
      res << x if yield(x)
      i += 1
    end
    res
  end

  # Enumerable's too (`group_by_i`): a group is the Array found under the
  # key, and anything else there is replaced by a new one.
  def group_by
    return super unless __each_basic?
    return __sized_enum(:group_by, :size) unless __block_given?
    h = {}
    i = 0
    while i < __size
      x = __aref(i)
      key = yield(x)
      if (group = h[key])
        group << x
      else
        h[key] = [x]
      end
      i += 1
    end
    h
  end

  # `any?`, `all?`, `find` and the block form of `count` are Array's own
  # in CRuby (`rb_ary_any_p`, `rb_ary_all_p`, `rb_ary_find`,
  # `rb_ary_count`), and `inject` is Enumerable's. They are Ruby here so
  # that the JIT compiles the block into the loop. Like CRuby's, they
  # re-read the size every step, so a block that grows or shrinks the
  # receiver is followed. The block-less `any?` / `all?` are native
  # (`__any_truthy?` / `__all_truthy?`): nothing runs between the
  # elements, and the native scan is about half the cost per element of
  # a JIT-compiled `while` loop.
  def any?(pattern = (no_pattern = true; nil))
    if !no_pattern
      __warn_caller "warning: given block not used" if __block_given?
      i = 0
      while i < __size
        return true if pattern === __aref(i)
        i += 1
      end
    elsif __block_given?
      i = 0
      while i < __size
        return true if yield(__aref(i))
        i += 1
      end
    else
      return __any_truthy?
    end
    false
  end

  def all?(pattern = (no_pattern = true; nil))
    if !no_pattern
      __warn_caller "warning: given block not used" if __block_given?
      i = 0
      while i < __size
        return false unless pattern === __aref(i)
        i += 1
      end
    elsif __block_given?
      i = 0
      while i < __size
        return false unless yield(__aref(i))
        i += 1
      end
    else
      return __all_truthy?
    end
    true
  end

  # `ifnone`, when given and not nil, is called once nothing matched. An
  # Enumerator carries the argument only when one was given (CRuby:
  # `[1].find(nil)` is `#<Enumerator: [1]:find(nil)>`).
  def find(ifnone = (no_ifnone = true; nil))
    unless __block_given?
      return no_ifnone ? __sized_enum(__frame_this_func, nil) : __sized_enum(__frame_this_func, nil, ifnone)
    end
    i = 0
    while i < __size
      x = __aref(i)
      return x if yield(x)
      i += 1
    end
    ifnone.nil? ? nil : ifnone.call
  end
  __define_twin :detect, :find

  # `rb_ary_rfind`: from the last element down. After each block the
  # index is brought back inside a receiver the block shrank.
  def rfind(ifnone = (no_ifnone = true; nil))
    unless __block_given?
      return no_ifnone ? __sized_enum(__frame_this_func, nil) : __sized_enum(__frame_this_func, nil, ifnone)
    end
    i = __size
    while i > 0
      i -= 1
      x = __aref(i)
      return x if yield(x)
      n = __size
      i = n if i > n
    end
    ifnone.nil? ? nil : ifnone.call
  end

  # `find_index(item)` is `__index_eq` (`rb_equal` with the element as
  # the receiver, as `include?`).
  def find_index(item = (no_item = true; nil))
    unless no_item
      __warn_caller "warning: given block not used" if __block_given?
      return __index_eq(item)
    end
    return __sized_enum(__frame_this_func, nil) unless __block_given?
    i = 0
    while i < __size
      return i if yield(__aref(i))
      i += 1
    end
    nil
  end
  __define_twin :index, :find_index

  # `count(item)` is `__count_eq` (`rb_equal` with the element as the
  # receiver, as `include?`).
  def count(item = (no_item = true; nil))
    unless no_item
      __warn_caller "warning: given block not used" if __block_given?
      return __count_eq(item)
    end
    return __size unless __block_given?
    n = 0
    i = 0
    while i < __size
      n += 1 if yield(__aref(i))
      i += 1
    end
    n
  end

  # The block form walks the storage; `inject(sym)` / `inject(init, sym)`
  # are `__inject`, which runs Enumerable's itself for a subclass with
  # its own `each` (#2219), as the block form does here. A block given
  # with both arguments is ignored, with a warning only under `$VERBOSE`
  # (CRuby's `rb_warning`).
  def inject(init = (no_init = true; nil), op = (no_op = true; nil))
    unless no_op
      __warn_caller "warning: given block not used" if __block_given? && $VERBOSE
      return __inject(init, op)
    end
    unless __block_given?
      return no_init ? __inject : __inject(init)
    end
    return (no_init ? super() : super(init)) unless __each_basic?
    if no_init
      return nil if __size == 0
      acc = __aref(0)
      i = 1
    else
      acc = init
      i = 0
    end
    while i < __size
      acc = yield(acc, __aref(i))
      i += 1
    end
    acc
  end
  # CRuby's `rb_scan_args(argc, argv, block ? "02" : "11", …)`: an arity
  # error reports 0..2 with a block and 1..2 without one.
  __block_arity :inject, 0..2, 1..2
  __define_twin :reduce, :inject

  # `none?`, `one?` and `take_while` are Array's own in CRuby
  # (`rb_ary_none_p`, `rb_ary_one_p`, `rb_ary_take_while`), which walk
  # the storage and never call `each` (#2219).
  def none?(*pattern)
    if pattern.size > 1
      raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)"
    end
    if !pattern.empty?
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      i = 0
      while i < __size
        return false if pat === __aref(i)
        i += 1
      end
    elsif __block_given?
      i = 0
      while i < __size
        return false if yield(__aref(i))
        i += 1
      end
    else
      i = 0
      while i < __size
        return false if __aref(i)
        i += 1
      end
    end
    true
  end

  def one?(*pattern)
    if pattern.size > 1
      raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)"
    end
    return false if __size == 0
    found = false
    if !pattern.empty?
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      i = 0
      while i < __size
        if pat === __aref(i)
          return false if found
          found = true
        end
        i += 1
      end
    elsif __block_given?
      i = 0
      while i < __size
        if yield(__aref(i))
          return false if found
          found = true
        end
        i += 1
      end
    else
      i = 0
      while i < __size
        if __aref(i)
          return false if found
          found = true
        end
        i += 1
      end
    end
    found
  end

  def take_while
    return __sized_enum(:take_while, nil) unless __block_given?
    i = 0
    while i < __size
      break unless yield(__aref(i))
      i += 1
    end
    # `rb_ary_take`: what the receiver holds now, up to that point.
    __aref(0, i)
  end

  def reject
    return __sized_enum(:reject, :__size) unless __block_given?
    res = []
    i = 0
    while i < __size
      x = __aref(i)
      res << x unless yield(x)
      i += 1
    end
    res
  end

  def partition
    return super unless __each_basic?
    return __sized_enum(:partition, :size) unless __block_given?
    first = []
    second = []
    i = 0
    while i < __size
      x = __aref(i)
      if yield(x)
        first << x
      else
        second << x
      end
      i += 1
    end
    [first, second]
  end

  def flat_map
    return super unless __each_basic?
    return __sized_enum(__frame_this_func, :size) unless __block_given?
    res = []
    i = 0
    while i < __size
      r = yield(__aref(i))
      if r.instance_of?(Array)
        # Up to three elements, what most blocks return, are pushed here:
        # reading and pushing one is some 40 to 50 instructions, the call
        # out to `__concat_to` about 200. Only for an Array proper, whose
        # `size` and `[]` are Array's own.
        n = r.size
        if n == 1
          res << r[0]
        elsif n == 2
          res << r[0]
          res << r[1]
        elsif n == 3
          res << r[0]
          res << r[1]
          res << r[2]
        elsif n != 0
          __concat_to(res, r)
        end
      elsif (a = __check_ary(r)).nil?
        res << r
      else
        __concat_to(res, a)
      end
      i += 1
    end
    res
  end
  __define_twin :collect_concat, :flat_map

  def filter_map
    return super unless __each_basic?
    return __sized_enum(:filter_map, :size) unless __block_given?
    res = []
    each do |x|
      y = yield(x)
      res << y if y
    end
    res
  end

  # The size of the Enumerator a block-less `cycle` makes, asked
  # with the arguments it was given.
  private def __cycle_size(n = (no_n = true; nil))
    len = __size
    if len == 0
      0
    elsif no_n || n.nil?
      Float::INFINITY
    else
      k = __num2long(n)
      k <= 0 ? 0 : len * k
    end
  end

  def cycle(n = (no_n = true; nil))
    unless __block_given?
      # Size hint:
      #   * empty array            -> 0
      #   * cycle()/cycle(nil)     -> Float::INFINITY
      #   * cycle(n) with n >= 0   -> length * n
      #   * cycle(n) with n  < 0   -> 0
      # The count is converted (CRuby's NUM2LONG) only here and when the
      # Enumerator is iterated: `cycle("x")` itself raises nothing.
      return __sized_enum_by_args(:cycle, :__cycle_size) if no_n
      return __sized_enum_by_args(:cycle, :__cycle_size, n)
    end
    # `rb_ary_cycle`: the length is read again for every round and for
    # every element, so a block that empties the receiver ends the walk.
    if n.nil?
      while __size > 0
        i = 0
        while i < __size
          yield __aref(i)
          i += 1
        end
      end
    else
      n = __num2long(n)
      while n > 0 && __size > 0
        i = 0
        while i < __size
          yield __aref(i)
          i += 1
        end
        n -= 1
      end
    end
    nil
  end

  # The size of the Enumerator a block-less `combination` makes, asked
  # with the arguments it was given.
  private def __combination_size(n)
    k = __num2long(n)
    len = __size
    if k < 0 || k > len
      0
    elsif k == 0
      1
    else
      k = len - k if k > len - k
      v = 1
      1.upto(k) { |i| v = v * (len - k + i) / i }
      v
    end
  end

  def combination(n)
    unless __block_given?
      # Lazily compute the binomial coefficient C(self.size, k) the
      # same way CRuby's enumerator does: 0 for k < 0 or k > size, 1
      # for k == 0, otherwise the multiplicative form so we never
      # build the full factorial.
      return __sized_enum_by_args(:combination, :__combination_size, n)
    end
    n = __num2long(n)
    # Defensive copy: CRuby snapshots the receiver before iterating,
    # so mutations from the block don't change the generated combos.
    pool = __aref(0, __size)
    len = pool.size
    if n == 0
      yield []
    elsif n == 1
      pool.each { |x| yield [x] }
    elsif n > 0 && n <= len
      # iterative combination generation
      indices = (0...n).to_a
      while true
        yield indices.map { |i| pool[i] }
        # find rightmost index that can be incremented
        i = n - 1
        i -= 1 while i >= 0 && indices[i] == len - n + i
        break if i < 0
        indices[i] += 1
        (i + 1...n).each { |j| indices[j] = indices[j - 1] + 1 }
      end
    end
    self
  end

  def bsearch_index
    return __sized_enum(:bsearch_index, nil) unless __block_given?
    low = 0
    high = __size
    mode = nil
    while low < high
      mid = (low + high) / 2
      val = __aref(mid)
      res = yield(val)

      if mode.nil?
        if res == true || res == false || res.nil?
          mode = :find_min
        elsif res.is_a?(Numeric)
          mode = :find_exact
        else
          raise TypeError, "wrong argument type #{res.class} (must be numeric, true, false or nil)"
        end
      end

      case mode
      when :find_min
        if res
          high = mid
        else
          low = mid + 1
        end
      when :find_exact
        # A negative answer says the wanted element is smaller than
        # this one (`{ |x| target <=> x }`): search the left half.
        if res.nil?
          low = mid + 1
        elsif res < 0
          high = mid
        elsif res > 0
          low = mid + 1
        else
          return mid
        end
      end
    end
    mode == :find_min ? low < __size ? low : nil : nil
  end

  # The size of the Enumerator a block-less `permutation` makes, asked
  # with the arguments it was given.
  private def __permutation_size(n = (no_n = true; nil))
    k = no_n ? __size : __num2long(n)
    len = __size
    if k < 0 || k > len
      0
    elsif k == 0
      1
    else
      v = 1
      k.times { |i| v *= (len - i) }
      v
    end
  end

  # A count that is given as nil is "the whole length" to iterate, but
  # the Enumerator's size function converts whatever was given
  # (`rb_ary_permutation_size`): `permutation(nil).size` is a TypeError.
  def permutation(n = (no_n = true; nil))
    unless __block_given?
      # When called with no argument the Enumerator must use the
      # receiver's size *at iteration time*, not freeze it now — CRuby
      # reflects later mutations (`a.permutation; a << x; enum.to_a`).
      # Replay with no arg so `self.size` is recomputed; with an
      # explicit `n` the Enumerator is built with that fixed length.
      # Descending factorial size = n * (n-1) * ... * (n-k+1).
      return __sized_enum_by_args(:permutation, :__permutation_size) if no_n
      return __sized_enum_by_args(:permutation, :__permutation_size, n)
    end
    n = n.nil? ? __size : __num2long(n)
    if n == 0
      yield []
      return self
    end
    return self if n < 0 || n > __size
    if n == __size
      # Generate all permutations
      pool = __aref(0, __size)
      indices = (0...n).to_a
      yield indices.map { |i| pool[i] }
      cycles = (__size.downto(__size - n + 1)).to_a
      while true
        found = false
        (n - 1).downto(0) do |i|
          cycles[i] -= 1
          if cycles[i] == 0
            # Move index at i to end
            tmp = indices[i]
            (i...n - 1).each { |j| indices[j] = indices[j + 1] }
            indices[n - 1] = tmp
            cycles[i] = __size - i
          else
            j = -cycles[i]
            indices[i], indices[j] = indices[j], indices[i]
            yield indices[0, n].map { |idx| pool[idx] }
            found = true
            break
          end
        end
        return self unless found
      end
    else
      pool = __aref(0, __size)
      indices = (0...__size).to_a
      cycles = (__size.downto(__size - n + 1)).to_a
      yield indices[0, n].map { |i| pool[i] }
      while true
        found = false
        (n - 1).downto(0) do |i|
          cycles[i] -= 1
          if cycles[i] == 0
            tmp = indices[i]
            (i...__size - 1).each { |j| indices[j] = indices[j + 1] }
            indices[__size - 1] = tmp
            cycles[i] = __size - i
          else
            j = -cycles[i]
            indices[i], indices[j] = indices[j], indices[i]
            yield indices[0, n].map { |idx| pool[idx] }
            found = true
            break
          end
        end
        return self unless found
      end
    end
    self
  end

  def at(index)
    __aref(index)
  end

  def to_ary
    self
  end

  def deconstruct
    self
  end

  def drop_while
    return __sized_enum(:drop_while, nil) unless __block_given?
    i = 0
    while i < __size
      break unless yield(__aref(i))
      i += 1
    end
    __aref(i, __size - i)
  end

  # CRuby dispatches fetch for every index, including on subclasses.
  # Let fetch handle NUM2LONG and yield the original argument on a miss.
  def fetch_values(*indexes, &block)
    indexes.map! { |index| fetch(index, &block) }
    indexes
  end

  def rindex(val = (no_val = true; nil))
    unless no_val
      __warn_caller "warning: given block not used" if __block_given?
      i = __size - 1
      while i >= 0
        if i >= __size
          i = __size - 1
          next
        end
        # rb_equal, not a bare `==`: an element that *is* `val` is found
        # however its `==` answers (CRuby's identity step).
        return i if __rb_equal(__aref(i), val)
        i -= 1
      end
      return nil
    end
    if __block_given?
      i = __size - 1
      while i >= 0
        if i >= __size
          i = __size - 1
          next
        end
        return i if yield(__aref(i))
        i -= 1
      end
      return nil
    end
    return __sized_enum(:rindex, nil)
  end

  def assoc(key)
    i = 0
    while i < __size
      elem = __aref(i)
      if elem.is_a?(Array)
        return elem if elem.size > 0 && __rb_equal(elem[0], key)
      elsif (ary = Array.try_convert(elem))
        return ary if ary.size > 0 && __rb_equal(ary[0], key)
      end
      i += 1
    end
    nil
  end

  def rassoc(key)
    i = 0
    while i < __size
      elem = __aref(i)
      if elem.is_a?(Array)
        return elem if elem.size > 1 && __rb_equal(elem[1], key)
      elsif (ary = Array.try_convert(elem))
        return ary if ary.size > 1 && __rb_equal(ary[1], key)
      end
      i += 1
    end
    nil
  end

  def each_index
    return __sized_enum(:each_index, :__size) unless __block_given?
    i = 0
    while i < __size
      yield i
      i += 1
    end
    self
  end

  # The size of the Enumerator a block-less `repeated_permutation` makes, asked
  # with the arguments it was given.
  private def __repeated_permutation_size(n)
    k = __num2long(n)
    if k < 0
      0
    elsif k == 0
      1
    else
      __size ** k
    end
  end

  def repeated_permutation(n)
    unless __block_given?
      # size**n; 0 when n < 0 (no permutations); 1 when n == 0
      # (the empty permutation), even for an empty receiver.
      return __sized_enum_by_args(:repeated_permutation, :__repeated_permutation_size, n)
    end
    n = __num2long(n)
    copy = __aref(0, __size)
    len = copy.size
    if n == 0
      yield []
    elsif len == 0
      # nothing
    elsif n > 0
      indices = [0] * n
      while true
        yield indices.map { |i| copy[i] }
        # Increment from the rightmost
        i = n - 1
        while i >= 0
          indices[i] += 1
          if indices[i] < len
            break
          end
          indices[i] = 0
          i -= 1
        end
        break if i < 0
      end
    end
    self
  end

  # The size of the Enumerator a block-less `repeated_combination` makes, asked
  # with the arguments it was given.
  private def __repeated_combination_size(n)
    k = __num2long(n)
    len = __size
    if k < 0
      0
    elsif k == 0
      1
    elsif len == 0
      0
    else
      # C(len + k - 1, k) using the multiplicative form.
      v = 1
      1.upto(k) { |i| v = v * (len + k - i) / i }
      v
    end
  end

  def repeated_combination(n)
    unless __block_given?
      # C(size + k - 1, k); 0 for k < 0; 1 for k == 0; the full
      # multiplicative form to avoid factorials of large arrays.
      return __sized_enum_by_args(:repeated_combination, :__repeated_combination_size, n)
    end
    n = __num2long(n)
    # Defensive copy (see #combination): ignore block mutations.
    pool = __aref(0, __size)
    len = pool.size
    if n == 0
      yield []
    elsif n == 1
      pool.each { |x| yield [x] }
    elsif len > 0 && n > 0
      indices = [0] * n
      while true
        yield indices.map { |i| pool[i] }
        # Increment
        i = n - 1
        while i >= 0
          indices[i] += 1
          if indices[i] < len
            # Fill all subsequent indices with the same value
            ((i + 1)...n).each { |j| indices[j] = indices[i] }
            break
          end
          i -= 1
        end
        break if i < 0
      end
    end
    self
  end
end
class Array
  def values_at(*selectors)
    result = []
    selectors.each do |s|
      if s.is_a?(Range)
        b = s.begin
        e = s.end
        b = b.nil? ? 0 : b.to_int
        endless = e.nil?
        e = endless ? __size - 1 : e.to_int
        b += __size if b < 0
        e += __size if e < 0
        e -= 1 if !endless && s.exclude_end?
        next if b < 0
        i = b
        while i <= e
          result << __aref(i)
          i += 1
        end
      else
        result << __aref(s)
      end
    end
    result
  end

  # Pull up to +n+ leading items from +obj+ for Array#zip — CRuby's
  # `rb_ary_zip` / `take_items` protocol: collect with `each` and stop
  # early with a plain `break`. Unlike an `Enumerator#next` pull there is
  # no fiber in the path, and every exception the argument's `each`
  # raises — StopIteration included — reaches the caller instead of
  # being mistaken for end-of-iteration (issue #1080). A multi-value
  # yield packs into an Array, a single value stays bare, matching what
  # `#next` used to return.
  private def __zip_pull(obj, n)
    buf = []
    return buf if n == 0
    obj.each do |*x|
      buf << x.__values_pack
      break if buf.size >= n
    end
    buf
  end
end
