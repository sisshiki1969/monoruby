//! The rest `Array` of a block's `|*xs|` handed over un-built at an inlined
//! `yield` (`doc/escape_analysis.md` §6, #2612): `Enumerable`'s gathering
//! blocks read its size and its value (`Array#__values_pack`) and no Array
//! is made per element; a block of the program's own gets the same.
//! Everything here is compared with CRuby, over each number of values a
//! `yield` can pass, each form of block, and every way the Array is needed
//! after all.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
class Shapes
  include Enumerable
  def each
    yield 1
    yield 2, 3
    yield 4, 5, 6
    yield [7, 8]
    yield nil
    yield [9]
    yield []
    yield 10, [11, 12]
    self
  end
end
# As `Shapes`, with a `yield` of no value.
class Zero
  include Enumerable
  def each
    yield
    yield 1
    yield 2, 3
    yield [7, 8]
    yield
    self
  end
end
class Ones
  include Enumerable
  def initialize(*a) = @a = a
  def each
    i = 0
    while i < @a.size
      yield @a[i]
      i += 1
    end
    self
  end
end
class Twos
  include Enumerable
  def initialize(*a) = @a = a
  def each
    @a.each { |x| yield x, x * 2 }
    self
  end
end
def guard
  yield
rescue => e
  e.class
end
"##;

/// Every method whose gathering block was rewritten, over every number of
/// values and every shape of the caller's block.
#[test]
fn gathering_methods_over_every_yield_shape() {
    run_test_with_prelude(
        r##"
        s = Shapes.new
        o = Ones.new(3, 1, 2)
        t = Twos.new(3, 1, 2)
        r = []
        [s, o, t].each do |e|
          r << e.to_a << e.entries << e.each_entry.to_a
          r << e.map { |x| x } << e.map { |x, y| [x, y] } << e.map { |*a| a } << e.map { |x, *b| [x, b] } << e.map { 0 }
          r << e.collect { |x, (y, z)| [x, y, z] }
          r << e.any? { |x| x == 2 } << e.any? { |x, y| y == 3 } << e.any? { |*a| a.size == 3 } << e.any? { false }
          r << e.all? { |x| x } << e.all? { |x, y| y } << e.all? { |*a| a.size < 9 } << e.all? { true }
          r << e.none? { |x| x == 5 } << e.none? { |x, y| y == 5 } << e.none? { |*a| a.empty? }
          r << e.one? { |x| x == 2 } << e.one? { |x, y| y == 2 } << e.one? { |*a| a.size == 2 } << e.one? { true }
          r << e.count { |x| x } << e.count { |x, y| y } << e.count { |*a| a.size > 1 } << e.count { true }
          r << e.find_index { |x| x == 4 } << e.find_index { |x, y| y == 5 } << e.find_index { |*a| a == [nil] } << e.find_index { false }
          r << e.each_with_index.to_a << e.each_with_index.map { |x, i| [i, x] }
          w = []; e.each_with_index { |x, i| w << [x, i] }; r << w
          w = []; e.each_with_index { |(x, y), i| w << [x, y, i] }; r << w
          w = []; e.each_entry { |x| w << x }; r << w
          w = []; e.each_entry { |x, y| w << [x, y] }; r << w
          r << e.take_while { |x| x != 4 } << e.take_while { |x, y| y != 5 } << e.take_while { |*a| a.size < 3 } << e.take_while { true }
          w = []; n = 0; e.cycle { |x| w << x; break if (n += 1) > 12 }; r << w
          w = []; e.cycle(2) { |x| w << x }; r << w
          w = []; e.cycle(2) { |x, y| w << [x, y] }; r << w
          r << guard { e.to_h { |x| [x, 1] } } << guard { e.to_h { |x, y| [y, x] } } << guard { e.to_h { |*a| [a.size, a] } } << guard { e.to_h }
          r << [1, 2, 3].zip(e) << [1, 2, 3].zip(e, e) << e.zip(e).first(4)
          r << e.select { |x| x } << e.reject { |x, y| y } << e.find { |x| x.is_a?(Array) } << e.partition { |x| x.nil? }
          r << e.group_by { |x| x.class } << e.each_slice(2).to_a << e.each_cons(3).first << e.first << e.first(3)
          r << e.include?([2, 3]) << e.include?(2) << e.include?(nil) << e.min_by { |x| x.to_s } << e.sort_by { |x| x.to_s }
          r << e.inject([]) { |a, x| a << x } << e.each_with_object([]) { |x, a| a << x }
          r << e.tally << e.uniq << e.drop(2) << e.take(2) << e.drop_while { |x| x.nil? } << e.chunk_while { |a, b| a.class == b.class }.to_a
          r << e.lazy.map { |x| x }.to_a << e.each_entry.next << e.to_set.size << e.min(1) { |a, b| a.to_s <=> b.to_s }
        end
        r
        "##,
        PRELUDE,
    );
}

/// The methods that forward the values as they came (`map`, the
/// predicates, `count`, `find_index`, `take_while`, `to_h`) over a
/// `yield` of no value: the block is called with none.
#[test]
fn forwarding_methods_over_a_yield_of_no_value() {
    run_test_with_prelude(
        r##"
        e = Zero.new
        r = []
        w = []; r << e.map { |*a| w << a; a.size } << w
        w = []; r << e.count { |*a| w << a; a.empty? } << w
        w = []; r << e.find_index { |*a| w << a; false } << w
        w = []; r << e.take_while { |*a| w << a; true } << w
        w = []; r << e.to_h { |*a| w << a; [a.size, a] } << w
        w = []; r << e.any? { |*a| w << a; false } << w
        w = []; r << e.all? { |*a| w << a; true } << w
        w = []; r << e.none? { |*a| w << a; false } << w
        w = []; r << e.one? { |*a| w << a; a == [1] } << w
        r << e.map { |x| x } << e.map { |x, y| [x, y] } << e.map { 0 } << e.to_a << e.entries
        r << e.each_with_index.to_a << e.each_entry.to_a << e.first(2) << e.zip(e) << [1, 2].zip(e)
        r << guard { e.map(&->(x) { x }) } << guard { e.count(&->() { 1 }) } << guard { e.any?(&->(*a) { a.size > 1 }) }
        r << e.each_slice(2).to_a << e.each_with_object([]) { |x, a| a << x } << e.inject([]) { |a, x| a << x }
        r
        "##,
        PRELUDE,
    );
}

/// The caller's block as a lambda, a proc, a Method and a Symbol: the
/// arity errors and the lambda's own argument rules are CRuby's.
#[test]
fn gathering_methods_with_every_form_of_block() {
    run_test_with_prelude(
        r##"
        s = Shapes.new
        o = Ones.new(3, 1, 2)
        t = Twos.new(3, 1, 2)
        la1 = ->(x) { x }
        la2 = ->(x, y) { [x, y] }
        lav = ->(*a) { a }
        pr2 = proc { |x, y| [x, y] }
        r = []
        [s, o, t].each do |e|
          [la1, la2, lav, pr2, method(:two), method(:one), method(:any), :itself.to_proc, :class.to_proc].each do |b|
            r << guard { e.map(&b) } << guard { e.any?(&b) } << guard { e.all?(&b) } << guard { e.none?(&b) } << guard { e.one?(&b) }
            r << guard { e.count(&b) } << guard { e.find_index(&b) } << guard { e.take_while(&b) }
            # Several values to a lambda of as many parameters: #2717.
            next if b.equal?(la2)
            r << guard { w = []; e.each_entry(&b); w } << guard { e.each_with_index(&b).class } << guard { e.select(&b) }
          end
          r << guard { e.map(&:itself) } << guard { e.count(&:nil?) } << guard { e.any?(&:nil?) } << guard { e.find_index(&:nil?) }
        end
        r
        "##,
        &format!(
            r##"{PRELUDE}
        def two(a, b) = [a, b]
        def one(a) = [a]
        def any(*a) = a
        "##
        ),
    );
}

/// Type changes in the middle of an iteration, exceptions, `break` /
/// `next` / `throw` and `retry` through a gathering block whose rest is
/// not built, and one such call nested in another's block.
#[test]
fn gathering_methods_leave_by_every_exit() {
    run_test_with_prelude(
        r##"
        # Type changes mid-iteration, exceptions, break / next / throw through the
        # gathering block while its rest is not built.
        mixed = Ones.new(1, 2, 3, 4.5, "s", :sym, nil, [1, 2], 2**70, 7r, 1.0e300, true)
        ints = Ones.new(*(1..40).to_a)
        twos = Twos.new(*(1..10).to_a)
        r = []
        3.times do |k|
          src = k == 0 ? ints : k == 1 ? mixed : twos
          r << src.map { |x| x.class.to_s.size } << src.any? { |x| x.nil? } << src.count { |x| x.is_a?(Integer) }
          r << src.find_index { |x| x.is_a?(String) } << src.all? { |x| x } << src.none? { |x| x == :sym }
          r << src.one? { |x| x == 2 } << src.to_a.size << src.each_entry.to_a.last << src.take_while { |x| x.is_a?(Integer) }.size
          r << src.each_with_index.map { |x, i| x.is_a?(Integer) ? x + i : i }
          r << (src.map { |x| raise "boom" if x == 3; x } rescue $!.message)
          r << (src.any? { |x| raise TypeError if x == :sym; false } rescue $!.class)
          r << src.map { |x| next 0 if x == 2; x.hash.class }
          r << src.each_with_index { |x, i| break [x, i] if i == 3 }.class
          r << src.each_entry { |x| break x if x == 4.5 }.class
          r << catch(:done) { src.count { |x| throw :done, x if x == 3; true } }
          r << catch(:done) { src.to_a.each { |x| throw :done, 9 if x == 2 }; 1 }
          r << src.find_index { |x| x.respond_to?(:nan?) && !x.is_a?(Rational) && x > 4 }
          r << [1, 2].zip(src) << src.cycle(1) { |x| break x }
        end
        # a redo / retry around the calls
        n = 0
        r << begin
          n += 1
          ints.map { |x| raise ArgumentError if n < 3 && x == 20; x * 2 }.sum
        rescue ArgumentError
          retry
        end
        # nested: the block of one call runs another over the same receiver
        r << ints.map { |x| x < 4 ? ints.count { |y| y > x } : ints.find_index { |y| y == x } }
        r << twos.map { |x, y| twos.any? { |a, b| b == x } }
        r << ints.each_slice(7).map { |s| s.sum } << ints.each_cons(39).to_a.size
        r
        "##,
        PRELUDE,
    );
}

/// Floats kept in registers, heap values and a collection while the
/// block runs: the values a rest stands for are the caller's, and stay
/// reachable.
#[test]
fn gathering_methods_with_floats_and_gc() {
    run_test_with_prelude(
        r##"
        # Floats in registers, heap values and collections while the block runs.
        f = Fl.new(30)
        g = Fl2.new(30)
        h = Heap.new(30)
        r = []
        r << f.map { |x| x * 2.0 } << f.count { |x| x > 10.0 } << f.any? { |x| x > 40.0 } << f.find_index { |x| x > 20.0 }
        r << f.to_a << f.each_with_index.map { |x, i| x + i } << f.sum << f.min << f.take_while { |x| x < 5.0 } << f.all? { |x| x >= 0.25 }
        r << g.map { |a, b| a + b } << g.to_a.last << g.count { |a, b| b > a } << g.each_entry.first(2) << g.none? { |a, b| a > b && b > 100.0 }
        r << g.map { |x| x } .first(2) << g.find_index { |a, b| a + b > 20.0 } << g.each_with_index.to_a[3]
        r << h.map { |s| GC.start if s == "s7"; s + "!" } << h.to_a.last << h.count { |s| GC.start if s == "s20"; s.size == 3 }
        r << h.each_with_index.map { |s, i| GC.start if i == 11; s * 2 }.last << h.any? { |s| s.frozen? }
        r << h.each_entry.to_a.size << h.take_while { |s| GC.start if s == "s3"; s < "s5" }
        r
        "##,
        &format!(
            r##"{PRELUDE}
        class Fl
          include Enumerable
          def initialize(n) = @n = n
          def each
            i = 0
            while i < @n
              yield i * 1.5 + 0.25
              i += 1
            end
            self
          end
        end
        class Fl2
          include Enumerable
          def initialize(n) = @n = n
          def each
            i = 0
            while i < @n
              yield i * 0.5, i * 2.0 - 1.0
              i += 1
            end
          end
        end
        class Heap
          include Enumerable
          def initialize(n) = @n = n
          def each
            i = 0
            while i < @n
              yield "s#{{i}}"
              i += 1
            end
          end
        end
        "##
        ),
    );
}

const USER_BLOCKS: &str = r##"
class Ev
  alias_method :get, :binding
  alias_method :+, :eval
  alias_method :==, :eval
  public :get, :+, :==
end
class Shapes
  def u_rest = (r = []; each { |*a| r << a.size << a.first << a.last }; r)
  def u_lead = (r = []; each { |x, *a| r << x << a.size << a.first }; r)
  def u_lead2 = (r = []; each { |x, y, *a| r << x << y << a.size << a.last }; r)
  def u_post = (r = []; each { |*a, z| r << z << a.size << a.first }; r)
  def u_kw = (r = []; each { |*a, k: 1| r << k << a.size << a.first }; r)
  def u_kwrest = (r = []; each { |*a, **kw| r << kw << a.size << a.last }; r)
  def u_blk = (r = []; each { |*a, &b| r << b << a.size << a.first }; r)
  def u_whole = (r = []; each { |*a| r << a }; r)
  def u_empty = (r = []; each { |*a| r << a.empty? << (a.size == 1 ? a.first : a.size) }; r)
  def u_cond = (r = []; each { |*a| if a.size > 1 then r << a.last else r << a end }; r)
  def u_idx = (r = []; each { |*a| r << a[0] << a[-1] << a[1] }; r)
  def u_send(o) = (r = []; each { |*a| s = a.size; r << send(:eval, "a") << s }; r)
  def u_incl(o) = (r = []; each { |*a| s = a.size; r << [o].include?("a") << s }; r)
  def u_op(o) = (r = []; each { |*a| s = a.size; r << (o + "a") << s }; r)
  def u_splat = (r = []; each { |*a| r << [*a, 0] }; r)
  def u_pass = (r = []; each { |*a| r << take(*a) }; r)
  def take(*b) = b.size
  def u_mut = (r = []; each { |*a| a << 1 if a.size == 2; r << a.size }; r)
  def u_dup = (r = []; each { |*a| b = a; r << b.size << a.equal?(b) }; r)
  def u_pack = (r = []; each { |*a| a = a.size == 1 ? a.first : a; r << a }; r)
end
class Relay
  include Enumerable
  def initialize(*a) = @a = a
  def each
    i = 0
    while i < @a.size
      yield @a[i], i
      i += 1
    end
    self
  end
  def sizes = (r = []; each { |*a| r << a.size }; r)
  def firsts = (r = []; each { |*a| r << a.first }; r)
  def lasts = (r = []; each { |*a| r << a.last << a.empty? }; r)
  def maxes = (r = []; each { |*a| r << a.max << a.min }; r)
  def fwd = each { |*a| yield a.first, a.size }
  def fwd_all = each { |*a| yield(*a) }
  def later = each { |*a| x = a.size; yield x; yield a }
  def esc = (r = []; each { |*a| r << a; a << 0 }; r)
  def kept = (r = []; each { |*a| r << a.size; r << a if a.first == :b }; r)
  def reassigned = (r = []; each { |*a| a = a.first; r << a }; r)
  def with_rescue = (r = []; each { |*a| begin; r << a.size; raise "x" if a.last == 1; rescue; r << a; end }; r)
  def nested = (r = []; each { |*a| [1].each { r << a.size } }; r)
  def guarded = (r = []; each { |*a| next if a.first.nil?; r << a.last }; r)
  # Captures of the block's frame while its rest is not built.
  def cap(o) = each { |*a| return o.get.local_variable_get(:a) if a.last == 1 }
  def ev(o) = (r = []; each { |*a| s = a.size; r << (o + "a") << s }; r)
  def by_yield = each { |*a| b = yield(a.first); return b.local_variable_get(:a) if b }
  # (`<<`, not an Array literal of the two: after such a capture a compiled
  # frame goes on with its stack copy, #2762.)
  def by_yield_read = each { |*a| s = a.size; b = yield(a.first); return b.local_variable_get(:a) << s if b }
  def by_yield_const(o) = each { |*a| b = yield(o); return b.local_variable_get(:a) if b }
  def by_yield_eval(o) = (r = []; each { |*a| s = a.last; r << yield(o, "a") << s }; r)
end
"##;

/// A block of the program's own with a rest parameter, in every shape of
/// parameter list, over every number of values: the reads that need no
/// Array (`size`, `first`, `last`, `empty?`, `[]`), and each use that
/// needs it.
#[test]
fn user_block_with_a_rest_parameter() {
    run_test_with_prelude(
        r##"
        o = Ev.new
        s = Shapes.new
        [s.u_rest, s.u_lead, s.u_lead2, s.u_post, s.u_kw, s.u_kwrest, s.u_blk, s.u_whole, s.u_empty,
         s.u_cond, s.u_idx, s.u_send(o), s.u_incl(o), s.u_op(o), s.u_splat, s.u_pass, s.u_mut,
         s.u_dup, s.u_pack]
        "##,
        &format!("{PRELUDE}{USER_BLOCKS}"),
    );
}

/// The same over a receiver yielding two values, with the block
/// yielding on, keeping the Array, rescuing and nesting a block.
#[test]
fn user_block_keeps_or_forwards_its_rest() {
    run_test_with_prelude(
        r##"
        e = Relay.new(:a, :b, nil, "s", 1.5, [1, 2])
        e2 = Relay.new(5, 0, 9, 2.5)
        r = []
        r << e.sizes << e.firsts << e.lasts << e2.maxes << e2.sizes
        w = []; e.fwd { |x, n| w << [x, n] }; r << w
        w = []; e.fwd_all { |x, i| w << [x, i] }; r << w
        w = []; e.fwd_all { |*x| w << x }; r << w
        w = []; e.later { |x| w << x }; r << w
        r << e.esc << e.kept << e.reassigned << e.with_rescue << e.nested << e.guarded
        r
        "##,
        &format!("{PRELUDE}{USER_BLOCKS}"),
    );
}

/// `binding` and `eval` reaching the block's frame while its rest is not
/// built: by a call the compiler sees as a capture, by an operator and a
/// native method calling back (the frame is converted in place, #2069),
/// and by a `yield` to `&:name` with `name` an alias of `binding` or
/// `eval`, in front of which the Array is built.
#[test]
fn capture_of_a_block_frame_with_an_elided_rest() {
    run_test_with_prelude(
        r##"
        o = Ev.new
        e = Relay.new(:a, :b, nil)
        g = Relay.new(o, o)
        x = g.by_yield(&:get)
        y = g.by_yield_read(&:get)
        z = e.by_yield_const(o, &:get)
        [e.cap(o), e.ev(o), [x.size, x.last], [y.size, y[1], y.last], z,
         e.by_yield_eval(o, &:+),
         e.by_yield { nil }.class, e.by_yield_const(o) { |v| nil }.class]
        "##,
        &format!("{PRELUDE}{USER_BLOCKS}"),
    );
}

/// A guard failing inside the block, and a basic operation redefined
/// under it, while the rest is not built: the exit builds the Array from
/// the yielding frame's slots and the interpreter goes on with it.
#[test]
fn deopt_inside_a_block_with_an_elided_rest() {
    run_test_once(
        r##"
        class Pairs
          include Enumerable
          def initialize(n) = @n = n
          def each
            i = 0
            while i < @n
              yield i, i * 2
              i += 1
            end
            self
          end
          def sums = (r = []; each { |*a| y = helper(a.size); r << a.first + a.last + y }; r)
          def kept = (r = []; each { |*a| y = helper(a.last); r << a << y }; r)
        end
        def helper(x) = x + 1
        e = Pairs.new(40)
        res = []
        30.times { res << e.sums.sum << e.kept.size << e.map { |x, y| helper(x) + y }.sum << e.count { |*a| helper(a.size) > 2 } }
        def helper(x) = x + 100
        res << e.sums.sum << e.kept.last << e.map { |x, y| helper(x) + y }.sum << e.count { |*a| helper(a.size) > 200 }
        30.times { res << e.sums.sum << e.kept.size }
        class Integer
          alias_method :__plus, :+
          def +(o) = __plus(o).__plus(1000)
        end
        res << e.sums.last << e.map { |x, y| x + y }.last << e.each_with_index.map { |(x, y), i| x + i }.last
        class Integer
          alias_method :+, :__plus
        end
        res << e.sums.last
        res.last(12)
        "##,
    );
}

/// The basic operation redefined by the block itself, called from inside
/// a gathering method: the gathering block's frame is converted with its
/// rest pending.
#[test]
fn bop_redefinition_under_a_gathering_block() {
    run_test_once(
        r##"
        class Pairs
          include Enumerable
          def initialize(n) = @n = n
          def each
            i = 0
            while i < @n
              yield i, i + 1
              i += 1
            end
            self
          end
          def sizes(at) = (r = []; each { |*a| redefine if a.first == at; r << a.size + a.last }; r)
        end
        def redefine
          Integer.class_eval do
            alias_method :__plus, :+
            def +(o) = __plus(o).__plus(1000)
          end
        end
        def restore = Integer.class_eval { alias_method :+, :__plus }
        e = Pairs.new(20)
        res = []
        30.times { res << e.sizes(-1).sum << e.map { |x, y| x + y }.sum << e.any? { |x, y| y > 30 } }
        res << e.sizes(7)
        restore
        res << e.map { |x, y| redefine if x == 5; x + y }
        restore
        res << e.count { |x, y| redefine if x == 9; (x + y) > 1000 }
        restore
        res << e.each_with_index.map { |(x, y), i| redefine if i == 3; x + i }
        restore
        res << e.sizes(-1) << e.to_a.last
        res.last(8)
        "##,
    );
}

/// No Array per element, for an `each` yielding one value and, in the
/// methods that pass the values on, for one yielding two: the count of
/// objects allocated over 100 calls on 1,000 elements stays far under
/// one per element.
#[test]
fn no_array_per_element() {
    let res = run_test_no_result_check(
        r##"
        class Ones
          include Enumerable
          def initialize(n) = @n = n
          def each
            i = 0
            while i < @n
              yield i
              i += 1
            end
            self
          end
          def sizes = (n = 0; each { |*a| n += a.size + a.first }; n)
        end
        class Pairs
          include Enumerable
          def initialize(n) = @n = n
          def each
            i = 0
            while i < @n
              yield i, i + 1
              i += 1
            end
            self
          end
          def lasts = (n = 0; each { |*a| n += a.size + a.last }; n)
        end
        def run2(e)
          n = 0
          n += 1 if e.any? { |a, b| b < 0 }
          n += e.count { |a, b| a < b }
          n += 1 if e.all? { |a, b| a < b }
          n += 1 if e.none? { |a, b| a > b }
          n += 1 if e.one? { |a, b| b == 5 }
          n += e.find_index { |a, b| b == 1000 }
          n + e.lasts
        end
        def run(e)
          n = 0
          n += 1 if e.any? { |x| x < 0 }
          n += e.count { |x| x > 10 }
          n += 1 if e.all? { |x| x >= 0 }
          n += 1 if e.none? { |x| x < 0 }
          n += 1 if e.one? { |x| x == 5 }
          n += e.find_index { |x| x == 999 }
          e.each_entry { |x| n += x }
          e.each_with_index { |x, i| n += i }
          n + e.sizes
        end
        e = Ones.new(1000)
        e2 = Pairs.new(1000)
        300.times { run(e); run2(e2) }
        s = GC.stat(:total_allocated_objects)
        100.times { run(e); run2(e2) }
        GC.stat(:total_allocated_objects) - s
        "##,
    );
    let n = res.try_fixnum().unwrap();
    assert!(n < 20_000, "{n} objects for 1,600,000 elements");
}

/// `__values_pack` and its relatives are internal helpers: reflection
/// does not show them, and a program's own `first`, `last` and `size`
/// are not what the gathering blocks call.
#[test]
fn values_helpers_are_hidden() {
    run_test(
        r##"
        [Array.instance_methods.include?(:__values_pack), [].methods.include?(:__values_pack),
         [].public_methods.include?(:__values_pack), Array.instance_methods(false).grep(/pack|__values/)]
        "##,
    );
    run_test_once(
        r##"
        class Twos
          include Enumerable
          def each
            yield 1, 2
            yield 3, 4
            yield 5
            self
          end
        end
        class Array
          alias_method :__first0, :first
          alias_method :__last0, :last
          alias_method :__size0, :size
          def first(*) = :first
          def last(*) = :last
          def size = 99
        end
        e = Twos.new
        r = [e.map { |a, b| [a, b] }, e.any? { |a, b| b == 4 }, e.count { |a, b| b }, e.to_a,
             e.find_index { |a, b| a == 5 }, e.take_while { |a, b| b }, e.all? { |a, b| a }]
        class Array
          alias_method :first, :__first0
          alias_method :last, :__last0
          alias_method :size, :__size0
        end
        r
        "##,
    );
}
