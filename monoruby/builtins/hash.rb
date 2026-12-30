class Hash
  include Enumerable

  def to_hash
    self
  end

  # Hash#each / Hash#each_pair
  # each {|key, value| block } -> self
  # each -> Enumerator
  #
  # Written in Ruby, not Rust, so that a `h.each { .. }` call site can
  # inline it: the JIT only specializes `FuncKind::ISeq` callees, and
  # specializing `each` is what lets the block be inlined into the `yield`
  # in turn. A Rust builtin can never reach that, so its block pays a full
  # invocation per entry.
  #
  # Deleting during iteration is allowed and follows CRuby: while the
  # traversal is live a delete tombstones its entry in place instead of
  # compacting, so positions stay stable, a deleted not-yet-visited entry
  # is not yielded, and deleting the current or a visited one skips
  # nothing. An iteration reference is held across the yields, which is
  # what makes *adding* a key during iteration raise; a single
  # `[key, value]` array is yielded, so an arity-1 block receives the
  # pair (CRuby's `rb_yield(rb_assoc_new(k, v))`). The exception is a
  # block of the core that takes key and value as two values (`two`
  # below, CRuby's `rb_yield_values(2, k, v)`).
  def each
    # `__frame_this_func` so `#each_pair` records itself rather than `#each`.
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    # Whether the block is one of the core's that CRuby's `Hash#each`
    # hands key and value as two values (`rb_block_pair_yield_optimizable`):
    # the stand-in of `find`, or of `map` over a block that requires two,
    # which may be a lambda or a Method the pair would not do for
    # (`h.each.find(&->(k, v) { })`, #2836). A block written by a program
    # binds the pair as it binds two values, so it is not asked for: the
    # JIT answers false at compile time where it knows the block, and
    # the branch in the walk goes with it. (Writing the walk twice, one
    # loop per answer, measured slower: +24 instructions a call against
    # +7 to +18.)
    two = __yield_pair_as_values?
    guard = __iter_begin
    begin
      # Walk the live entry vector by position. A delete during the loop
      # tombstones its entry in place (positions stay stable, `__live_at`
      # turns false for it), so a deleted not-yet-visited entry is skipped
      # and deleting the current or an already-visited one skips nothing —
      # CRuby's semantics. `__entry_count` is the raw bound, tombstones
      # included. *Adding* a key raises, except through `tally(hash)`
      # (#2271): the inner loop walks up to the bound the Hash had, and
      # `__walk_bound` says what pairs appended that way do to it — a
      # large Hash's walk goes on to them (CRuby's st_table), a small
      # one's does not (ar_table), and one that has outgrown that size
      # raises. Asked once the bound is reached, it costs the walk nothing
      # per pair. A large Hash drained from the front (`shift`, `delete`
      # of the first pair) leads with tombstones; the walk starts past
      # them (`__walk_head`). A small one has none worth a call to skip.
      i = __entry_count > 8 ? __walk_head : 0
      # A literal block that splits the pair anyway (`{ |k, v| }`) takes
      # key and value straight from the yield's argument temporaries: the
      # JIT yields `[k, v]` without building it (`CallSiteInfo::yield_expanded`).
      bound = __entry_count
      while i < bound
        while i < bound
          if __live_at(i)
            if two
              yield __key_at(i), __value_at(i)
            else
              yield [__key_at(i), __value_at(i)]
            end
          end
          i += 1
        end
        bound = __walk_bound(bound) if __entry_count != bound
      end
    ensure
      __iter_end(guard)
    end
    self
  end

  __define_twin :each_pair, :each
  # The walk of the methods that CRuby writes over `rb_hash_foreach`,
  # which a subclass's own `each` is no part of.
  alias __each each
  private :__each

  # Hash#each_key / Hash#each_value
  # each_key {|key| block } -> self / each_value {|value| block } -> self
  #
  # In Ruby for the same reason as `each`: a hot call site specializes the
  # method and inlines the block into the yield. The traversal is the same
  # live positional walk — a delete during the block tombstones in place,
  # so a deleted not-yet-visited entry is skipped (CRuby) — and the
  # iteration reference makes adding a key raise.
  def each_key
    return __sized_enum(:each_key, :__size) unless __block_given?
    guard = __iter_begin
    begin
      i = __entry_count > 8 ? __walk_head : 0
      bound = __entry_count
      while i < bound
        while i < bound
          yield __key_at(i) if __live_at(i)
          i += 1
        end
        bound = __walk_bound(bound) if __entry_count != bound
      end
    ensure
      __iter_end(guard)
    end
    self
  end

  def each_value
    return __sized_enum(:each_value, :__size) unless __block_given?
    guard = __iter_begin
    begin
      i = __entry_count > 8 ? __walk_head : 0
      bound = __entry_count
      while i < bound
        while i < bound
          yield __value_at(i) if __live_at(i)
          i += 1
        end
        bound = __walk_bound(bound) if __entry_count != bound
      end
    ensure
      __iter_end(guard)
    end
    self
  end

  # The block may change the original hash. Walk a detached copy and
  # apply the decisions in one pass, without hashing or comparing keys.
  Table.freeze
  private_constant :Table

  def select
    return __sized_enum(__frame_this_func, :__size) unless __block_given?
    h = Table.__copy(self)
    keep = []
    i = 0
    n = h.__entry_count
    while i < n
      keep.__append(yield(h.__key_at(i), h.__value_at(i)) ? true : false)
      i += 1
    end
    Table.__retain(h, keep)
  end
  __define_twin :filter, :select

  # Hash#to_h
  # to_h -> self
  # to_h {|key, value| block } -> Hash
  def to_h
    unless __block_given?
      return self if __instance_of?(::Hash)
      return __plain_hash
    end
    h = __new_hash_with_capacity(__size)
    # Iterate the entries here rather than through `each`. Going through
    # `each` costs two block entries per pair — `each`'s own block and then
    # this method's `yield` — where one is enough. It also lets the pair be
    # yielded as two values, which is what `to_h` does anyway (unlike `each`,
    # whose block receives a single `[k, v]`), so no array has to be built
    # per element at all.
    #
    # The traversal is the same live positional walk as `each` — deleting
    # during the block tombstones in place, so a deleted not-yet-visited
    # entry is skipped (CRuby) — and an iteration reference is held so that
    # *adding* a key raises. `ensure` balances the reference when the block
    # raises or breaks.
    guard = __iter_begin
    begin
      i = __entry_count > 8 ? __walk_head : 0
      bound = __entry_count
      while i < bound
        while i < bound
          if __live_at(i)
            pair = yield __key_at(i), __value_at(i)
            unless pair.is_a?(Array)
              ary = __check_ary(pair)
              raise TypeError, "wrong element type #{__builtin_class_name(pair)} (expected array)" if ary.nil?
              pair = ary
            end
            raise ArgumentError, "element has wrong array length (expected 2, was #{pair.size})" unless pair.size == 2
            h[pair[0]] = pair[1]
          end
          i += 1
        end
        bound = __walk_bound(bound) if __entry_count != bound
      end
    ensure
      __iter_end(guard)
    end
    h
  end

  # CRuby's rb_to_hash_type: an explicitly passed mapping — nil included —
  # goes through implicit `to_hash` conversion and raises TypeError when it
  # has none. Only a genuinely absent argument means "no mapping".
  private def __to_hash_type(obj)
    h = Hash.try_convert(obj)
    return h if h
    name = obj.nil? ? "nil" : obj.equal?(true) ? "true" : obj.equal?(false) ? "false" : obj.class.to_s
    raise TypeError, "no implicit conversion of #{name} into Hash"
  end

  # The block is taken with `yield`, not a captured `&block`: a `block.call`
  # is a Proc invocation, which the JIT cannot inline into the call site,
  # while a `yield` in a method specialized for a hot caller gets the block
  # inlined. `block_given?` is hoisted out of the loops so the per-element
  # path stays a plain `yield`.
  #
  # The result hash is pre-sized to the receiver's size (CRuby's
  # rb_hash_new_with_size) so filling it never walks the
  # inline→boxed→indexed growth ladder, and the entries are read with the
  # same live positional walk as `each` / `to_h` — one block entry per
  # pair and no `[k, v]` array — with an iteration reference held so a
  # delete during the block tombstones in place and adding a key raises.
  def transform_keys(hash = (no_arg = true; nil))
    hash = __to_hash_type(hash) unless no_arg
    return __sized_enum(:transform_keys, :__size) unless __block_given? || hash
    h = __new_hash_with_capacity(__size)
    guard = __iter_begin
    begin
      i = __entry_count > 8 ? __walk_head : 0
      if hash && __block_given?
        bound = __entry_count
        while i < bound
          while i < bound
            if __live_at(i)
              k = __key_at(i)
              new_k = hash.__key?(k) ? hash.__aref(k) : yield(k)
              h[new_k] = __value_at(i)
            end
            i += 1
          end
          bound = __walk_bound(bound) if __entry_count != bound
        end
      elsif hash
        # Separate loop so the common block-less `transform_keys(map)`
        # walk carries no per-pair block test and no yield call site —
        # and maps each key with a single probe (`__get_or_key` returns
        # the key itself on a miss, so no key?-then-[] double lookup).
        bound = __entry_count
        while i < bound
          while i < bound
            if __live_at(i)
              h[hash.__get_or_key(__key_at(i))] = __value_at(i)
            end
            i += 1
          end
          bound = __walk_bound(bound) if __entry_count != bound
        end
      else
        bound = __entry_count
        while i < bound
          while i < bound
            h[yield(__key_at(i))] = __value_at(i) if __live_at(i)
            i += 1
          end
          bound = __walk_bound(bound) if __entry_count != bound
        end
      end
    ensure
      __iter_end(guard)
    end
    h
  end

  # CRuby (`rb_hash_transform_keys_bang`) snapshots the pairs into a flat
  # array and then, pair by pair, deletes the old key (unless an earlier
  # pair already produced it) and stores the new one in place. Here the
  # snapshot pairs are mapped into a fresh table, which then replaces the
  # receiver's (`__take_table` moves it, copying nothing). That gives
  # CRuby's result whenever no new key is another original key of the
  # receiver: each pair is then removed and re-appended in order, which is
  # the order of the fresh table. No `[k, v]` Array per pair, no `delete`
  # (which shifts the entries behind it) and no new-keys Hash.
  #
  # The snapshot keeps each new key next to its pair, so that the cases
  # the fresh table cannot express fall back to CRuby's in-place steps
  # with the block never called twice for a pair:
  # - a new key that is another original key (`{a: 1, b: 2}.
  #   transform_keys!(&:succ)`): CRuby updates that key where it stands,
  #   so every pair goes through the in-place steps, the mapped ones with
  #   their logged keys;
  # - a `break` / exception out of the block: CRuby leaves the pairs done
  #   so far transformed in place, so those go through the steps;
  # - a block that added or removed keys of the receiver, or a caller
  #   iterating it (`__take_table` answers false): all of them, so the
  #   block's changes are kept and a new key raises under iteration.
  def transform_keys!(hash = (no_arg = true; nil))
    hash = __to_hash_type(hash) unless no_arg
    return __sized_enum(:transform_keys!, :__size) unless __block_given? || hash
    __modify_check if __frozen?
    size0 = __size
    return self if size0 == 0
    ident = __compare_by_identity?
    bound = __entry_count
    # Old key, value, new key: three slots per pair. No Ruby code runs
    # while the snapshot is taken.
    log = Array.new(size0 * 3)
    n = 0
    i = __entry_count > 8 ? __walk_head : 0
    while i < bound
      if __live_at(i)
        log[n] = __key_at(i)
        log[n + 1] = __value_at(i)
        n += 3
      end
      i += 1
    end
    h = __new_hash_with_capacity(size0)
    h.compare_by_identity if ident
    j = 0
    finished = false
    begin
      if hash && __block_given?
      while j < n
        k = log[j]
        nk = hash.__key?(k) ? hash.__aref(k) : yield(k)
        log[j + 2] = nk
        break if !nk.equal?(k) && __key?(nk) && (ident || !nk.eql?(k))
        h[nk] = log[j + 1]
        j += 3
      end
      elsif hash
      while j < n
        k = log[j]
        nk = hash.__get_or_key(k)
        log[j + 2] = nk
        break if !nk.equal?(k) && __key?(nk) && (ident || !nk.eql?(k))
        h[nk] = log[j + 1]
        j += 3
      end
      else
      while j < n
        k = log[j]
        nk = yield(k)
        log[j + 2] = nk
        break if !nk.equal?(k) && __key?(nk) && (ident || !nk.eql?(k))
        h[nk] = log[j + 1]
        j += 3
      end
      end
      finished = true
    ensure
      # A break / raise out of the block at pair j.
      __transform_keys_in_place(log, j, j, hash, ident) unless finished
    end
    if j < n
      # A new key that is another original key, at pair j.
      if __block_given?
        __transform_keys_in_place(log, j + 3, n, hash, ident) { |k| yield(k) }
      else
        __transform_keys_in_place(log, j + 3, n, hash, ident)
      end
      return self
    end
    # Did the block change the receiver's keys?
    same = __size == size0 && __entry_count == bound
    if same
      i = __entry_count > 8 ? __walk_head : 0
      j = 0
      while i < bound
        if __live_at(i)
          unless __key_at(i).equal?(log[j])
            same = false
            break
          end
          j += 3
        end
        i += 1
      end
    end
    __transform_keys_in_place(log, n, n, hash, ident) unless same && __take_table(h)
    self
  end

  # CRuby's in-place `transform_keys!` steps over the snapshot pairs in
  # `log` below slot `stop`: those below slot `mapped` take their logged
  # new key, the others are mapped here.
  private def __transform_keys_in_place(log, mapped, stop, hash, ident)
    seen = {}
    seen.compare_by_identity if ident
    j = 0
    while j < stop
      k = log[j]
      nk = if j < mapped
        log[j + 2]
      elsif hash&.__key?(k)
        hash.__aref(k)
      elsif __block_given?
        yield(k)
      else
        k
      end
      __delete(k) unless seen.key?(k)
      __aset(nk, log[j + 1])
      seen[nk] = true
      j += 3
    end
  end

  # The keys don't change, so instead of inserting into a fresh hash
  # (per-pair digest + probe), dup the table and overwrite the value
  # slots in place — CRuby's `rb_hash_transform_values` shape. The dup
  # carries the entries and the compare_by_identity mode but not the
  # default or the subclass, and the walk runs over the dup (a detached
  # copy the block can't reach), so no iteration guard is needed and
  # every position is live.
  def transform_values
    return __sized_enum(:transform_values, :__size) unless __block_given?
    h = __dup_table
    i = 0
    n = h.__entry_count
    while i < n
      h.__set_value_at(i, yield(h.__value_at(i)))
      i += 1
    end
    h
  end

  # The same positional overwrite on self. Here the block can mutate the
  # receiver, so the walk takes the iteration guard (adding a key raises,
  # a delete tombstones in place) and skips dead positions; a store to a
  # position the block just deleted is a no-op.
  def transform_values!
    return __sized_enum(:transform_values!, :__size) unless __block_given?
    __modify_check if __frozen?
    guard = __iter_begin
    begin
      i = __entry_count > 8 ? __walk_head : 0
      bound = __entry_count
      while i < bound
        while i < bound
          __set_value_at(i, yield(__value_at(i))) if __live_at(i)
          i += 1
        end
        bound = __walk_bound(bound) if __entry_count != bound
      end
    ensure
      __iter_end(guard)
    end
    self
  end

  # Kept in Ruby on purpose. A Rust `dig` used to be registered here and
  # was shadowed by this one; reviving it measured *slower* (0.133s vs
  # 0.118s for three levels x 300k, CRuby 0.037s), because this body is
  # JIT-compiled and inlined while a builtin is an opaque native call that
  # allocates a rest Array per level. Without the JIT the Rust one does
  # win (0.158s vs 0.245s), which is what made the swap look attractive.
  def dig(key, *rest)
    val = __aref(key)
    return val if rest.empty? || val.nil?
    # `rb_obj_dig`: the next level is asked by `rb_check_funcall`.
    return val.dig(*rest) if val.is_a?(::Array) || val.is_a?(::Hash)
    undef_ = __undef
    cur = val
    val = __check_funcall(cur, :dig, undef_, *rest)
    raise TypeError, "#{cur.class} does not have #dig method" if undef_.equal?(val)
    val
  end

  def each_with_object(obj)
    return __sized_enum(:each_with_object, :size, obj) unless __block_given?
    return super unless __each_basic?
    each { |k, v| yield [k, v], obj }
    obj
  end

  def any?(*pattern)
    if !pattern.empty?
      raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)" if pattern.size != 1
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      __each { |k, v| return true if pat === [k, v] }
    elsif __block_given?
      # `rb_hash_any_p` asks its block as `each` does (`any_p_i_fast`):
      # a block of the core that takes key and value as two values is
      # handed them (`h.to_enum(:any?).find(&->(k, v) { })`, #2836).
      if __yield_pair_as_values?
        __each { |k, v| return true if yield(k, v) }
      else
        __each { |k, v| return true if yield([k, v]) }
      end
    else
      return __size != 0
    end
    false
  end

  # `all?`, `count` and `each_with_object` are Enumerable's in CRuby, so
  # they walk a subclass's own `each` where there is one: Enumerable's
  # code then.
  def all?(*pattern)
    return super unless __each_basic?
    if !pattern.empty?
      raise ArgumentError, "wrong number of arguments (given #{pattern.size}, expected 0..1)" if pattern.size != 1
      __warn_caller "warning: given block not used" if __block_given?
      pat = pattern[0]
      each { |k, v| return false unless pat === [k, v] }
    elsif __block_given?
      # As `Enumerable#all?` (`ENUM_BLOCK_CALL`): a block of the core
      # that takes key and value as two values is handed them (#3276).
      if __yield_pair_as_values?
        each { |k, v| return false unless yield(k, v) }
      else
        each { |k, v| return false unless yield([k, v]) }
      end
    else
      each { |k, v| return false unless [k, v] }
    end
    true
  end

  def count(*args)
    return super unless __each_basic?
    if __block_given?
      n = 0
      each { |k, v| n += 1 if yield([k, v]) }
      n
    elsif args.empty?
      __size
    else
      n = 0
      target = args[0]
      each { |k, v| n += 1 if [k, v] == target }
      n
    end
  end

  # No `&blk` parameter: capturing the block would allocate a Proc on every
  # call, and — because reading a block parameter compiles to a `BlockArg`
  # bytecode — would also bar this method from JIT specialization
  # (`Iseq::has_block_arg`) and move its frame to the heap, which is exactly
  # what writing `map` in Ruby is for. The one thing the block object was
  # needed for, its shape, `__block_splits_pair?` answers off the frame.
  def map
    return __sized_enum(__frame_this_func, :size) unless __block_given?
    # An overridden `each` may yield anything, and may hand its block on
    # to this Hash's own `each` (`def each(&b) = super(&b)`), which then
    # has to see the block of Enumerable's `map`, the one that stands in
    # for CRuby's (#2836).
    return super unless __each_basic?
    result = []
    # Own `each` — not overridden by a subclass or a singleton method —
    # so every element is exactly one [k, v] pair, and the block shape can
    # be decided once out here, leaving a plain block in the loop. That
    # matters for speed: a `|*vs|` rest parameter disqualifies a block
    # from the specialized-yield fast path (simple parameter lists are
    # bound in line by the JIT; rest params take the generic runtime
    # binding on every element).
    #
    # Only a *lambda* needs the pair split in two. It binds strictly, so
    # one that requires at least two positional arguments (`->(a, b, *c)`)
    # would raise on the whole pair, while one that does not (`->(a, *b)`,
    # a Symbol proc) must receive it whole. A proc always takes the pair
    # whole and auto-splats it across its own parameters when it has more
    # than one — which reproduces CRuby's split for `{ |a, b| }` /
    # `{ |a, *b| }` and its non-split for `{ |k| }` / `{ |*a| }` alike. So
    # the arity half of CRuby's rule (rb_block_pair_yield_optimizable) buys
    # nothing here: that auto-splat is what the JIT inlines
    # (`AsmInst::YieldArrayExpand`), and splitting up front only moves the
    # same work from the caller's block to ours.
    #
    # The other block that needs it is the stand-in of an outer `map` for
    # a block that requires two values (`h.map.map(&->(k, v) { })`): it
    # hands on what it is given.
    if __block_splits_pair?
      each { |k, v| result << yield(k, v) }
    else
      each { |pair| result << yield(pair) }
    end
    result
  end
  __define_twin :collect, :map

  # `Enumerable#find`, `#flat_map` and `#min_by` over Hash's own `each`
  # (`__pair_block`; with another `each` they are Enumerable's). The block
  # is owed the `[key, value]` that `each` yields. One that takes the pair
  # apart itself (`{ |k, v| }`) is given key and value instead, which
  # binds the same and builds no pair per entry.
  #
  # CRuby's `find` (with `map`) is where `Hash#each` hands key and value
  # over as two values (`RB_BLOCK_NO_USE_PACKED_ARGS`), which `enum_yield`
  # packs and gives to the block through `rb_yield_force_blockarg`. So a
  # lambda has the pair bound to its parameters the way a block's are:
  # `->(k, v) { }` takes key and value here, and refuses the pair
  # everywhere else.
  #
  # A block of the core that stands in for a C block which takes key and
  # value as two values (`__pair_block` answers 4: the block of an outer
  # `find`, or of an outer `map` over a block that requires two) is
  # handed them by `find` as they are, as by CRuby's `find_i_fast`
  # (`h.find.find(&->(k, v) { })`, #2836); to the other methods it is a
  # block like any other.
  def find(ifnone = (no_ifnone = true; nil))
    kind = __block_given? ? __pair_block : 0
    if kind == 1 || kind == 4
      each { |k, v| return [k, v] if yield(k, v) }
    elsif kind == 2
      each { |pair| return pair if yield(*__lambda_args(pair)) }
    elsif kind == 3
      each { |pair| return pair if yield(pair) }
    else
      return no_ifnone ? super() : super
    end
    ifnone.nil? ? nil : ifnone.call
  end
  __define_twin :detect, :find

  def flat_map
    kind = __block_given? ? __pair_block : 0
    return super if kind == 0
    res = []
    if kind == 1
      each { |k, v|
        r = yield(k, v)
        if r.is_a?(Array)
          res.concat(r)
        else
          res << r
        end
      }
    else
      each { |pair|
        r = yield(pair)
        if r.is_a?(Array)
          res.concat(r)
        else
          res << r
        end
      }
    end
    res
  end

  def min_by(*n)
    # With a count this is Enumerable's (`min_by(2) { }`); the loop below
    # is the single-entry form only.
    return super unless n.empty? && __block_given? && __pair_block == 1
    min_entry = nil
    min_val = nil
    each do |k, v|
      val = yield(k, v)
      if min_entry.nil?
        min_entry = [k, v]
        min_val = val
      else
        c = val <=> min_val
        c = __cmpint(c, val, min_val) unless Integer === c
        if c < 0
          min_entry = [k, v]
          min_val = val
        end
      end
    end
    min_entry
  end

  def deconstruct_keys(keys)
    self
  end

  def flatten(level = 1)
    level = __to_int(level)
    __to_a.flatten(level)
  end

  def to_proc
    hash = self
    ->(k) { hash.__aref(k) }
  end

end

# True alias required by ruby/spec's strict
# `Klass.instance_method(:a) == Klass.instance_method(:b)` identity checks
# (the 2026-06 "rely less on shared examples" refactoring wave). The
# aliased original must already be defined (natively or above) by now.

class Hash
  __define_twin :store, :[]=
end
