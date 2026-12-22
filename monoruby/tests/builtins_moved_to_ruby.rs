//! Methods that moved from Rust to Ruby (builtins/array.rb, range.rb,
//! exception.rb) so that the JIT compiles the block into the loop, or
//! reads the answer without a call: `Array#select!` / `filter!` /
//! `keep_if` / `reject!` / `delete_if`, `rfind`, `find_index` / `index`,
//! `fetch`, `sum`, `group_by`, `to_a`, `Range#count` / `all?` / `first` /
//! `last`, and `Exception#message`. Whatever the form, they answer as
//! CRuby's do. Every case is rendered to a String (`inspect`, or the
//! class and message of what was raised), so that a NaN or an Enumerator
//! compares too.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
    def t(label = nil)
      v = begin
        yield.inspect
      rescue Exception => e
        "#{e.class}: #{e.message}"
      end
      $r << v
    end
    class WarnCatch
      def initialize = @s = +""
      def write(*a)
        a.each { |x| @s << x.to_s }
        0
      end
      def text = @s.gsub(/^.*?: warning: /, "warning: ")
    end
    def w
      old = $stderr
      $stderr = c = WarnCatch.new
      r = yield
      [r, c.text]
    ensure
      $stderr = old
    end
    class Sub < Array; end
    class SubEach < Array; def each; yield 10; yield 20; end; end
    class SubSz < Array; def size = 42; end
    class RR < Range; def each; yield 1; yield nil; yield 3, 4; end; end
    def sel_ret(a) = a.select! { |x| return [x, a.size] if x == 120; x.even? }
    def all_ret(r) = r.all? { |x| return x if x == 120; true }
"##;

/// `select!` / `filter!` / `keep_if` / `reject!` / `delete_if`: results, a
/// `break`, an exception or a `throw` out of the block, a block that
/// changes or freezes the receiver, the Enumerators and a subclass.
#[test]
fn array_select_bang_family() {
    run_test_with_prelude(
        r##"
        $r = []
        %i[select! filter! keep_if reject! delete_if].each do |m|
          t(m) { a = [1, 2, 3, 4, 5, 6]; [a.send(m) { |x| x.even? }, a] }
          t(m) { a = [1, 2, 3]; [a.send(m) { true }, a] }
          t(m) { a = [1, 2, 3]; [a.send(m) { false }, a] }
          t(m) { a = []; [a.send(m) { true }, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = (a.send(m) { |x| break :brk if x == 4; x.odd? }); [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = (a.send(m) { |x| raise "boom" if x == 4; x.odd? } rescue $!.message); [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = (a.send(m) { |x| raise "boom" if x == 4; x.even? } rescue $!.message); [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = a.send(m) { |x| a << 9 if x == 2 && a.size < 8; x.odd? }; [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = a.send(m) { |x| a.pop if x == 2; x.odd? }; [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = a.send(m) { |x| a.clear if x == 3; x.odd? }; [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = a.send(m) { |x| a.clear if x == 3; x.even? }; [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = a.send(m) { |x| a.shift if x == 3; x.even? }; [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = a.send(m) { |x| a[4] = 40 if x == 2; a[0] = 7 if x == 3; x.even? }; [r, a] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = (a.send(m) { |x| a.freeze if x == 3; x.even? } rescue $!.class); [r, a, a.frozen?] }
          t(m) { a = [1, 2, 3, 4, 5, 6]; r = (a.send(m) { |x| a.freeze if x == 3; x.odd? } rescue $!.class); [r, a, a.frozen?] }
          t(m) { a = [1, 2, 3].freeze; a.send(m) { true } }
          t(m) { a = [1, 2, 3].freeze; a.send(m) { false } }
          t(m) { a = [].freeze; a.send(m) { false } }
          t(m) { a = [1, 2, 3].freeze; (a.send(m) { true }) rescue [$!.class, $!.receiver.equal?(a)] }
          t(m) { a = [1, 2, 3].freeze; e = a.send(m); [e.class, e.size, e.inspect] }
          t(m) { a = [1, 2, 3]; e = a.send(m); [e.class, e.size, e.inspect, e.each { |x| x > 1 }, a] }
          t(m) { a = Sub[1, 2, 3, 4]; r = a.send(m) { |x| x > 2 }; [r, r.class, a, a.class] }
          t(m) { a = SubEach[1, 2, 3, 4]; r = a.send(m) { |x| x > 2 }; [r, a] }
          t(m) { a = [1, 2, 3, 4]; a.send(m) { |x, y| y.nil? && x > 2 }; a }
          t(m) { a = [[1, 2], [3, 4]]; a.send(m) { |x, y| y == 2 }; a }
          t(m) { a = [1, 2, 3, 4]; a.send(m, 1) { true } }
          t(m) { a = [1, 2, 3, 4]; a.send(m, &:even?); a }
          t(m) { a = [1, 2, 3, 4]; pr = proc { |x| x > 1 }; a.send(m, &pr); a }
          t(m) { a = [1, 2, 3, 4]; l = lambda { |x| x > 1 }; a.send(m, &l); a }
          t(m) { a = (1..50).to_a; a.send(m) { |x| x % 3 == 0 }; a }
          t(m) { a = (1..50).to_a; a.send(m) { |x| throw :t if x == 30; x % 3 == 0 } rescue 0; a } rescue 0
          t(m) { a = (1..50).to_a; catch(:t) { a.send(m) { |x| throw :t if x == 30; x % 3 == 0 } }; a }
          t(m) { a = (1..10).to_a; e = a.send(m); r = e.with_index { |x, i| i.even? }; [r, a] }
          t(m) { def o(a, m) = a.send(m) { |x| return :ret if x == 3; x.odd? }; a = [1, 2, 3, 4, 5]; [o(a, m), a] }
        end
        t { [1, 2, 3].method(:select!).owner }
        t { [1, 2, 3].method(:filter!).name }
        t { [1, 2, 3].method(:select!).arity }
        t { [1, 2, 3].method(:keep_if).arity }
        $r
        "##,
        PRELUDE,
    );
}

/// `rfind`: the `ifnone` argument, the Enumerator, and a block that
/// shrinks or grows the receiver under the walk.
#[test]
fn array_rfind() {
    run_test_with_prelude(
        r##"
        $r = []
        t { [1, 2, 3, 4].rfind { |x| x.odd? } }
        t { [1, 2, 3, 4].rfind { |x| x > 9 } }
        t { [].rfind { true } }
        t { [1, 2, 3, 4].rfind(-> { :none }) { |x| x > 9 } }
        t { [1, 2, 3, 4].rfind(nil) { |x| x > 9 } }
        t { [1, 2, 3, 4].rfind(:sym) { |x| x > 9 } }
        t { [1, 2, 3, 4].rfind(-> { :none }) { |x| x > 1 } }
        t { e = [1, 2, 3].rfind; [e.class, e.size, e.inspect] }
        t { e = [1, 2, 3].rfind(nil); [e.class, e.size, e.inspect] }
        t { e = [1, 2, 3].rfind(5); e.inspect }
        t { [1, 2, 3].rfind.each { |x| x < 3 } }
        t { [1, 2, 3].rfind(1, 2) { } }
        t { a = [1, 2, 3, 4, 5, 6]; s = []; r = a.rfind { |x| s << x; a.pop(3) if x == 6; false }; [r, s, a] }
        t { a = [1, 2, 3, 4, 5, 6]; s = []; r = a.rfind { |x| s << x; a.clear if x == 5; false }; [r, s, a] }
        t { a = [1, 2, 3]; s = []; r = a.rfind { |x| s << x; a.unshift(0) if s.size < 3; false }; [r, s, a] }
        t { a = [1, 2, 3]; s = []; r = a.rfind { |x| s << x; a.push(9) if s.size < 3; false }; [r, s, a] }
        t { [[1, 2], [3, 4]].rfind { |a, b| b == 2 } }
        t { Sub[1, 2, 3].rfind { |x| x < 3 } }
        t { SubEach[1, 2, 3].rfind { |x| x < 3 } }
        t { [1, 2, 3].rfind { |x| break :b if x == 2; false } }
        t { [1, 2, 3].method(:rfind).arity }
        $r
        "##,
        PRELUDE,
    );
}

/// `find_index` / `index`: the argument form (`rb_equal`, the element as
/// the receiver), the block form, the Enumerator named after the method
/// that was called, and the warning for a block next to an argument.
#[test]
fn array_find_index() {
    run_test_with_prelude(
        r##"
        $r = []
        %i[find_index index].each do |m|
          t(m) { [1, 2, 3, 2].send(m, 2) }
          t(m) { [1, 2, 3, 2].send(m, 9) }
          t(m) { [1, 2, 3, 2].send(m) { |x| x > 1 } }
          t(m) { [1, 2, 3, 2].send(m) { |x| x > 9 } }
          t(m) { [].send(m) { true } }
          t(m) { [].send(m, 1) }
          t(m) { [nil, false].send(m, nil) }
          t(m) { [nil, false].send(m, false) }
          t(m) { [nil, false].send(m) { |x| x == false } }
          t(m) { e = [1, 2].send(m); [e.class, e.size, e.inspect] }
          t(m) { [1, 2, 3].send(m).each { |x| x == 3 } }
          t(m) { [1, 2, 3].send(m, 1, 2) }
          t(m) { [1.0, 2, 3].send(m, 1) }
          t(m) { n = Float::NAN; [[n].send(m, n), [n].send(m, Float::NAN)] }
          t(m) { o = Object.new; def o.==(x) = true; [[1, 2].send(m, o), [o, 2].send(m, 5)] }
          t(m) { a = [1, 2, 3, 4]; a.send(m) { |x| a.clear if x == 2; x == 4 } }
          t(m) { a = [1, 2, 3]; a.send(m) { |x| a << 7 if a.size < 6; x == 7 } }
          t(m) { [[1, 2], [3, 4]].send(m) { |a, b| b == 4 } }
          t(m) { [[1, 2], [3, 4]].send(m, [3, 4]) }
          t(m) { Sub[1, 2, 3].send(m) { |x| x == 3 } }
          t(m) { SubEach[1, 2, 3].send(m) { |x| x == 3 } }
          t(m) { SubEach[1, 2, 3].send(m, 3) }
          t(m) { [1, 2, 3].send(m) { |x| break :b if x == 2; false } }
          t(m) { [1, 2, 3].method(m).arity }
          t(m) { w { [1, 2, 3].send(m, 2) { true } } }
        end
        $r
        "##,
        PRELUDE,
    );
}

/// `fetch`: the index conversions and their errors, the default, the
/// block (given the argument as it was passed), and the warning, which
/// comes whether or not the index is in range.
#[test]
fn array_fetch() {
    run_test_with_prelude(
        r##"
        $r = []
        t { [1, 2, 3].fetch(0) }
        t { [1, 2, 3].fetch(2) }
        t { [1, 2, 3].fetch(-1) }
        t { [1, 2, 3].fetch(-3) }
        t { [1, 2, 3].fetch(3) }
        t { [1, 2, 3].fetch(-4) }
        t { [].fetch(0) }
        t { [1, 2, 3].fetch(3, :d) }
        t { [1, 2, 3].fetch(-4, :d) }
        t { [1, 2, 3].fetch(1, :d) }
        t { [1, 2, 3].fetch(3, nil) }
        t { [1, 2, 3].fetch(3) { |i| i * 2 } }
        t { [1, 2, 3].fetch(-9) { |i| i * 2 } }
        t { [1, 2, 3].fetch(1) { |i| i * 2 } }
        t { [1, 2, 3].fetch(1.9) }
        t { [1, 2, 3].fetch(3.9) { |i| i } }
        t { [1, 2, 3].fetch(-0.5) }
        t { [1, 2, 3].fetch("1") }
        t { [1, 2, 3].fetch(nil) }
        t { [1, 2, 3].fetch(2**64) }
        t { [1, 2, 3].fetch(-(2**64)) { 1 } }
        t { [1, 2, 3].fetch(2**62) }
        t { [1, 2, 3].fetch(-(2**62)) }
        t { [1, 2, 3].fetch(2**62 - 1) }
        t { [1, 2, 3].fetch(1r) }
        t { [1, 2, 3].fetch(Float::NAN) }
        t { [1, 2, 3].fetch(1e30) }
        t { o = Object.new; def o.to_int = 1; [1, 2, 3].fetch(o) }
        t { o = Object.new; def o.to_int = 5; [1, 2, 3].fetch(o) { |i| i.equal?(o) } }
        t { o = Object.new; def o.to_int = "x"; [1, 2, 3].fetch(o) }
        t { a = [1, 2, 3]; o = Object.new; o.define_singleton_method(:to_int) { a.clear; 1 }; a.fetch(o) }
        t { [1, 2, 3].fetch }
        t { [1, 2, 3].fetch(1, 2, 3) }
        t { w { [1, 2, 3].fetch(1, :d) { 9 } } }
        t { w { [1, 2, 3].fetch(5, :d) { 9 } } }
        t { w { [1, 2, 3].fetch("x", :d) { 9 } } }
        t { w { v = $VERBOSE; $VERBOSE = nil; begin; [1, 2, 3].fetch(5, :d) { 9 }; ensure; $VERBOSE = v; end } }
        t { Sub[1, 2, 3].fetch(1) }
        t { [1, 2, 3].fetch(5) { break :b } }
        t { begin; [1, 2].fetch(9); rescue IndexError => e; [e.class, e.message]; end }
        t { a = [1, 2, 3].freeze; a.fetch(1) }
        $r
        "##,
        PRELUDE,
    );
}

/// `group_by`: Enumerable's in CRuby, so a subclass's own `each` and
/// `size` are honoured.
#[test]
fn array_group_by() {
    run_test_with_prelude(
        r##"
        $r = []
        t { [1, 2, 3, 4, 5].group_by { |x| x % 2 } }
        t { [].group_by { |x| x } }
        t { e = [1, 2].group_by; [e.class, e.size, e.inspect] }
        t { [1, 2, 3].group_by.each { |x| x.odd? } }
        t { [1, 2, 3].group_by.with_index { |x, i| i } }
        t { %w[a bb c dd].group_by(&:size) }
        t { [[1, 2], [1, 3], [2, 4]].group_by { |a, b| a } }
        t { [[1, 2], [1, 3], [2, 4]].group_by { |a| a } }
        t { [1, 2, 3].group_by { nil } }
        t { [1, 2, 3].group_by { |x| x == 2 ? [1] : [1] } }
        t { [1.0, 1, 2].group_by { |x| x } }
        t { h = [1, 2, 3].group_by { |x| x.odd? }; [h.default, h.default_proc, h.compare_by_identity?, h.keys] }
        t { a = [1, 2, 3]; a.group_by { |x| a << 9 if a.size < 5; x } }
        t { a = [1, 2, 3, 4]; a.group_by { |x| a.clear if x == 2; x } }
        t { SubEach[1, 2, 3].group_by { |x| x } }
        t { Sub[1, 2, 3].group_by { |x| x.odd? } }
        t { SubEach[1, 2, 3].group_by.size }
        t { SubSz[1, 2].group_by.size }
        t { [1, 2, 3].group_by(1) { } }
        t { [1, 2, 3].group_by { |x| break :b } }
        t { [1, 2, 3].group_by { |x| raise "x" } }
        t { k = "a"; h = [1].group_by { k }; [h.keys[0].frozen?, h.keys[0].equal?(k)] }
        t { [1, 2, 3].method(:group_by).arity }
        $r
        "##,
        PRELUDE,
    );
}

/// `to_a`: the receiver itself, or a plain Array for a subclass.
#[test]
fn array_to_a() {
    run_test_with_prelude(
        r##"
        $r = []
        t { a = [1, 2]; a.to_a.equal?(a) }
        t { a = Sub[1, 2]; b = a.to_a; [b, b.class, b.equal?(a)] }
        t { a = [1, 2].freeze; [a.to_a.equal?(a), a.to_a.frozen?] }
        t { a = Sub[1, 2].freeze; [a.to_a.frozen?, a.to_a.class] }
        t { [1].to_a(1) }
        t { a = [1, 2]; def a.foo; end; [a.to_a.equal?(a), a.to_a.class] }
        t { a = Sub[]; [a.to_a, a.to_a.class] }
        t { a = Sub[1, 2]; a.instance_variable_set(:@x, 1); a.to_a.instance_variables }
        t { [1].method(:to_a).arity }
        t { a = [3, 4]; x, y = *a; [x, y] }
        t { a = Sub[3, 4]; b = [*a]; [b, b.class] }
        $r
        "##,
        PRELUDE,
    );
}

/// `sum`, with and without a block: the exact phase (Integers and
/// Rationals), the compensated Float phase, the infinities and NaN, and
/// the `+` phase of everything else.
#[test]
fn array_sum() {
    run_test_with_prelude(
        r##"
        $r = []
        t { [1, 2, 3].sum }
        t { [1, 2, 3].sum { |x| x * 2 } }
        t { [].sum }
        t { [].sum { 1 } }
        t { [].sum(0.0) }
        t { [].sum("x") { 1 } }
        t { [1, 2, 3].sum(10) }
        t { [1, 2, 3].sum(10) { |x| x * 2 } }
        t { [1, 2, 3].sum(0.0) }
        t { [1, 2, 3].sum(0.0) { |x| x } }
        t { [0.1, 0.2, 0.3].sum }
        t { [0.1, 0.2, 0.3].sum { |x| x } }
        t { [0.1, 0.2, 0.3].sum(0.0) { |x| x } }
        t { [3, 0.1, 0.2, 0.3].sum { |x| x } }
        t { [0.1, 0.2, 0.3, 1, 2**70, 1r/3].sum { |x| x } }
        t { [1, 2**64, 3].sum { |x| x } }
        t { [2**62, 2**62, 2**62].sum { |x| x } }
        t { [2**64, -(2**64)].sum { |x| x } }
        t { [2**64, -(2**64)].sum(1r/2) { |x| x } }
        t { [1r/3, 2r/3].sum { |x| x } }
        t { [1r/3, 2r/3].sum(1) { |x| x } }
        t { [1r/3, 2r/3, 1].sum(1r) { |x| x } }
        t { [1r/2, 0.5].sum { |x| x } }
        t { [1, 1r/2, 0.25].sum(0.125) { |x| x } }
        t { [1e100, 1.0, -1e100].sum { |x| x } }
        t { [1e100, 1.0, -1e100].sum(0.0) { |x| x } }
        t { [1e100, -1e100].sum(5) { |x| x } }
        t { [0.2, 0.1, 0.3].sum(5) { |x| x } }
        t { [Float::INFINITY, 1.0].sum { |x| x } }
        t { [Float::INFINITY, -Float::INFINITY].sum { |x| x } }
        t { [Float::INFINITY, Float::INFINITY].sum { |x| x } }
        t { [Float::NAN, 1.0].sum { |x| x }.nan? }
        t { [1.0, Float::NAN, Float::INFINITY].sum { |x| x }.nan? }
        t { [Float::INFINITY, 1, 2**70, 1r/2].sum { |x| x } }
        t { [-0.0].sum { |x| x } }
        t { [-0.0].sum(-0.0) { |x| x } }
        t { [-0.0, -0.0].sum(-0.0) }
        t { [0.0].sum(-0.0) }
        t { %w[a b c].sum("") { |x| x * 2 } }
        t { %w[a b c].sum { |x| x } }
        t { [[1], [2]].sum([]) { |x| x + x } }
        t { [1, "a"].sum { |x| x } }
        t { [1.5, "a"].sum { |x| x } }
        t { [0.1, 0.2, 0.3, "a"].sum { |x| x } }
        t { [1, 2].sum(nil) { |x| x } }
        t { [1, 2].sum("a") { |x| x } }
        t { [1, 2].sum(1, 2) { } }
        t { c = 0; [[1.5, 2].sum(0.0) { |x| c += 1; x }, c > 1] }
        t { c = 0; [[1, "a"].sum(0.0) { |x| c += 1; x.to_s.size }, c] }
        t { [1, 2].sum(0.0) { |x| x.to_s } }
        t { [1, 2].sum(0.5) { |x| x == 2 ? "s" : x } }
        t { o = Object.new; def o.+(x) = [:plus, x]; [1, 2].sum(o) { |x| x } }
        t { o = Object.new; def o.coerce(x) = [x, 10]; [1, o, 2.5].sum { |x| x } }
        t { o = Object.new; def o.coerce(x) = [x, 10]; [1.5, o, 2.5].sum { |x| x } }
        t { [1, 2, 3].sum { |x| x.to_c } }
        t { [1, 2.5, 3].sum { |x| x.to_c } }
        t { [1, 2.5].sum(1i) { |x| x } }
        t { a = [1, 2, 3]; a.sum { |x| a << 10 if a.size < 5; x } }
        t { a = [1, 2, 3, 4]; a.sum { |x| a.clear if x == 2; x } }
        t { a = [1.5, 2.5, 3.5, 4.5]; a.sum { |x| a.clear if x == 2.5; x } }
        t { [1, 2, 3].sum { |x| break :b if x == 2; x } }
        t { [[1, 2], [3, 4]].sum { |a, b| a * b } }
        t { Sub[1, 2, 3].sum { |x| x } }
        t { SubEach[1, 2, 3].sum { |x| x } }
        t { SubEach[1, 2, 3].sum }
        t { [1, 2, 3].sum(&:to_f) }
        t { [10**400, 1.5].sum { |x| x } }
        t { [1, 2, 3].method(:sum).arity }
        t { [0.1] * 10 == [0.1] * 10 && ([0.1] * 10).sum { |x| x } }
        t { ([0.1] * 10).sum(1) { |x| x } }
        t { [3, 5].sum(0.0) { |x| x / 2r } }
        t { [1, 2, 3.0, 4, 5r/2, 6.5].sum }
        t { [1, 2, 3.0, 4, 5r/2, 6.5, "x"].sum }
        t { [1, 2, nil].sum }
        t { [nil].sum(0.0) }
        t { [1.5, nil].sum(0.0) }
        t { [2**64, 1.5].sum }
        t { [1r/3, 1.5, 1r/3].sum }
        t { [1.0, 1e-16, 1e-16, 1e-16, 1e-16].sum }
        t { [1.0, 1e-16, 1e-16, 1e-16, 1e-16].sum { |x| x } }
        t { [1, 2, 3].sum(1.0) }
        t { [2**64].sum(1.0) }
        t { [1r/2].sum(1.0) }
        t { [1r/2, 2**64, 3].sum(1.0) }
        t { [1, 2, 3].sum(2**64) }
        t { [1, 2, 3].sum(1r/2) }
        t { [4611686018427387903, 1].sum }
        t { [4611686018427387903, 4611686018427387903, -4611686018427387903].sum }
        t { [1, 2].sum("") }
        $r
        "##,
        PRELUDE,
    );
}

/// `Range#count`: by itself only without an argument and a block.
#[test]
fn range_count() {
    run_test_with_prelude(
        r##"
        $r = []
        t { (1..10).count }
        t { (1...10).count }
        t { (1..10).count { |x| x.even? } }
        t { (1...10).count { |x| x.even? } }
        t { (5..1).count }
        t { (5..1).count { true } }
        t { (1..10).count(3) }
        t { (1..10).count(30) }
        t { (1..).count }
        t { (..1).count }
        t { (nil..nil).count }
        t { (1..3.5).count }
        t { (1.0..3.0).count }
        t { (1.0..3.0).count { true } }
        t { ('a'..'e').count }
        t { ('a'..'e').count { |x| x > 'b' } }
        t { ('a'..'e').count('c') }
        t { (2**64..2**64 + 5).count }
        t { (2**64..2**64 + 5).count { |x| x.even? } }
        t { (1..2**64).count }
        t { (1..Float::INFINITY).count }
        t { (1..5).count { |x| break :b if x == 3; true } }
        t { w { (1..5).count(3) { true } } }
        t { RR.new(1, 5).count { |a, b| b } }
        t { RR.new(1, 5).count }
        t { RR.new(1, 5).count(nil) }
        t { RR.new(1, 5).all? }
        t { RR.new(1, 5).all? { |a, b| a || b } }
        t { (1..10).method(:count).arity }
        t { (Time.at(0)..Time.at(5)).count rescue $!.class }
        t { (1..3).count.class }
        $r
        "##,
        PRELUDE,
    );
}

/// `Range#all?`: Enumerable's, whatever the Range is made of.
#[test]
fn range_all_p() {
    run_test_with_prelude(
        r##"
        $r = []
        t { (1..10).all? { |x| x > 0 } }
        t { (1..10).all? { |x| x < 5 } }
        t { (1...1).all? { false } }
        t { (1..10).all? }
        t { (1..10).all?(Integer) }
        t { (1..10).all?(1..5) }
        t { ('a'..'e').all? { |x| x < 'f' } }
        t { ('a'..'e').all?(/[a-c]/) }
        t { (1..).all? { |x| x < 5 } }
        t { (1.0..2.0).all? { true } }
        t { (1.0..2.0).all? }
        t { (..5).all? { true } }
        t { (2**64..2**64 + 2).all? { |x| x > 5 } }
        t { (1..10).all?(1, 2) }
        t { (1..5).all? { |x| break :b if x == 3; true } }
        t { def ra = (1..5).all? { |x| return :r if x == 3; true }; ra }
        t { w { (1..5).all?(Integer) { false } } }
        t { (1..10).method(:all?).arity }
        $r
        "##,
        PRELUDE,
    );
}

/// `Range#first` / `#last`, with and without a count.
#[test]
fn range_first_last() {
    run_test_with_prelude(
        r##"
        $r = []
        t { (1..10).first }
        t { (1..10).last }
        t { (1...10).last }
        t { (1..10).first(3) }
        t { (1..10).last(3) }
        t { (1...10).last(3) }
        t { (1..10).last(30) }
        t { (1..10).last(0) }
        t { (1..10).first(0) }
        t { (5..1).last(3) }
        t { (5..1).last(-1) }
        t { (1..5).last(-1) }
        t { (1..5).first(-1) }
        t { ('a'..'e').last(2) }
        t { ('a'..'e').first(2) }
        t { ('a'..'e').last }
        t { (..5).last(2) }
        t { (...5).last(2) }
        t { (..5).last }
        t { (..5).first }
        t { (..5).first(1) }
        t { (1..).last }
        t { (1..).last(2) }
        t { (1..).first }
        t { (1..).first(2) }
        t { (2**64..2**64 + 5).last(2) }
        t { (2**64..2**64 + 5).first(2) }
        t { (1..2**64).last(2) }
        t { (1..5.5).last(2) }
        t { (1.0..5.0).last(2) }
        t { (1.0..5.0).last }
        t { (1.0..5.0).first }
        t { (1.0..5.0).first(1) }
        t { (1..5).last(2.9) }
        t { (1..5).last("a") }
        t { (1..5).last(nil) }
        t { (1..5).last(2**64) }
        t { (1..5).first(2**64) }
        t { (1...1).last(2) }
        t { (1...1).last("a") }
        t { RR.new(1, 5).first(2) }
        t { RR.new(1, 5).last }
        t { RR.new(1, 5).first }
        t { o = Object.new; def o.to_int = 2; [(1..5).last(o), (1..5).first(o)] }
        t { (1..5).method(:first).arity }
        t { (1..5).method(:last).arity }
        t { r = (1..5).freeze; [r.first, r.last, r.first(2), r.last(2)] }
        t { (nil..nil).first }
        t { (nil..nil).last }
        $r
        "##,
        PRELUDE,
    );
}

/// `Exception#message` is `to_s`, a subclass's or a singleton's included.
#[test]
fn exception_message() {
    run_test_with_prelude(
        r##"
        $r = []
        t { RuntimeError.new("a").message }
        t { RuntimeError.new.message }
        t { RuntimeError.new(nil).message }
        t { RuntimeError.new(42).message }
        t { RuntimeError.new(:sym).message }
        t { c = Class.new(StandardError) { def to_s = 42 }; c.new("x").message }
        t { c = Class.new(StandardError) { def message = "m" }; [c.new("x").message, c.new("x").to_s, c.new("x").full_message(highlight: false).lines.first.chomp.sub(/\A.*?: /, "")] }
        t { e = RuntimeError.new("a"); e.message.equal?(e.message) }
        t { e = RuntimeError.new("a"); e.message.frozen? }
        t { e = (1 / 0 rescue $!); e.message }
        t { e = (nil.foo rescue $!); e.message }
        t { e = (Integer("x") rescue $!); e.message }
        t { e = (raise "x" rescue $!); e.message(1) }
        t { Exception.instance_method(:message).arity }
        t { e = KeyError.new("k", receiver: {}, key: 1); e.message }
        t { e = (throw :x rescue $!); [e.class, e.message] }
        t { e = SystemExit.new(3, "bye"); [e.message, e.status] }
        t { e = NameError.new("nm", :foo); [e.message, e.name] }
        t { e = (foo_undefined_zzz rescue $!); e.message }
        t { e = SyntaxError.new; e.message }
        t { e = StopIteration.new; e.message }
        t { e = Class.new(StandardError).new; e.message.class }
        t { e = RuntimeError.new("a"); def e.to_s = "single"; e.message }
        t { e = RuntimeError.new("abc"); e.detailed_message(highlight: false) }
        t { c = Class.new(StandardError) { def to_s = "custom" }; c.new("x").detailed_message(highlight: false) }
        $r
        "##,
        PRELUDE,
    );
}

/// The same methods called directly from hot code, so that each runs
/// compiled with the caller's block in its loop: over Arrays long enough
/// for the loops themselves to be compiled, with a block that leaves by
/// `break`, `next`, `return` and `raise`, and with blocks of several
/// kinds at one call site.
#[test]
fn moved_methods_in_compiled_code() {
    run_test_with_prelude(
        r##"
        $r = []
        big = (1..300).to_a
        a = big.dup; t { [a.select! { |x| x % 3 == 0 }.size, a.size, a[0, 3], a[-1]] }
        a = big.dup; t { [a.filter! { |x| x < 1000 }, a.size] }
        a = big.dup; t { [a.keep_if { |x| x.odd? }.equal?(a), a.size, a[0, 3]] }
        a = big.dup; t { [a.reject! { |x| x % 3 == 0 }.size, a[0, 4]] }
        a = big.dup; t { [a.reject! { |x| x > 1000 }, a.size] }
        a = big.dup; t { [a.delete_if { |x| x > 10 }, a.size] }
        a = big.dup; t { [(a.select! { |x| break x if x == 200; x.even? }), a.size, a[99, 3]] }
        a = big.dup; t { [(a.reject! { |x| raise "at #{x}" if x == 250; x.even? } rescue $!.message), a.size, a[124, 3]] }
        a = big.dup; t { [a.delete_if { |x| next true if x < 290; false }, a.size] }
        t { sel_ret(big.dup) }
        t { [big.rfind { |x| x % 7 == 0 }, big.rfind { |x| x > 300 }, big.rfind(-> { :none }) { |x| x < 0 }] }
        t { [big.find_index { |x| x * x > 5000 }, big.index { |x| x > 300 }, big.index(250), big.find_index(0)] }
        t { [big.fetch(5), big.fetch(-5), big.fetch(300, :d), big.fetch(-301) { |i| i * 2 }, (big.fetch(300) rescue $!.message)] }
        t { [big.sum, big.sum { |x| x * 2 }, big.sum(0.0) { |x| x / 2.0 }, big.sum { |x| x.odd? ? x : x + 0.5 }, big.sum(1r/3) { |x| x }] }
        t { [big.sum { |x| x.to_s }.size] }
        t { big.sum("") { |x| x.to_s }.size }
        t { h = big.group_by { |x| x % 7 }; [h.size, h[0].size, h[3][0, 3], h.keys] }
        t { [big.to_a.equal?(big), Sub.new(big).to_a.class, Sub.new(big).to_a.size] }
        r = (1..300)
        t { [r.count { |x| x.even? }, r.count, r.count(7), r.all? { |x| x > 0 }, r.all? { |x| x < 300 }, r.first, r.last, r.first(2), r.last(2)] }
        t { [(1...300).count { |x| x > 290 }, (1...300).all? { |x| x < 300 }, (1...300).last, (1...300).last(2)] }
        t { [r.count { |x| break :b if x == 150; true }, r.all? { |x| break :b if x == 150; true }, all_ret(r)] }
        t { [(r.count { |x| raise "c#{x}" if x == 200; true } rescue $!.message), (r.all? { |x| raise "a#{x}" if x == 200; true } rescue $!.message)] }
        t { [-> x { x > 290 }, proc { |x| x < 5 }, :even?.to_proc, 7.method(:<)].map { |blk| [big.dup.select!(&blk).size, big.dup.reject!(&blk).size, big.rfind(&blk), big.index(&blk), big.sum { |x| blk.call(x) ? 1 : 0 }, big.group_by(&blk).keys, r.count(&blk), r.all?(&blk)] } }
        e = RuntimeError.new("msg")
        t { [e.message, e.message.equal?(e.message), (raise "x" rescue $!.message), (1 / 0 rescue $!.message)] }
        $r
        "##,
        PRELUDE,
    );
}

/// `Array#sum` against CRuby's on mixed Arrays: Floats, Integers,
/// Bignums, Rationals, the infinities and NaN, with each of several
/// initial values, with and without a block (which must agree).
#[test]
fn array_sum_mixed_numbers() {
    run_test_with_prelude(
        r##"
        $r = []
        seed = 12345
        600.times do
          a = Array.new(1 + (seed >> 8) % 7) { seed = (seed * 1103515245 + 12345) % 2147483648; POOL[(seed >> 8) % POOL.size] }
          seed = (seed * 1103515245 + 12345) % 2147483648
          init = INITS[(seed >> 8) % INITS.size]
          x = init.nil? ? a.sum : a.sum(init)
          y = init.nil? ? a.sum { |e| e } : a.sum(init) { |e| e }
          $r << [x.inspect, x.class, y.inspect, y.class].join(" ")
        end
        $r
        "##,
        r##"
        POOL = [0.1, 0.2, 0.3, 1e100, -1e100, 1.0, 3, 7, 2**64, 1r/3, 2r/7, 1e-20, 0.7, 123456789.123,
                Float::INFINITY, -Float::INFINITY, Float::NAN, -0.0, 1e16, 3.14, -5, 4611686018427387903]
        INITS = [nil, 0, 0.0, 0.1, 5, 1r/2, 2**70, -0.0, 1e100]
        "##,
    );
}
