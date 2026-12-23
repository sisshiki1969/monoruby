//! `send(name, ...)` in a method that passes on what it was given: the
//! JIT compiles it as the forwarding call it amounts to, `target(...)`,
//! through a twin call site that forwards the same rest, `**kwrest` and
//! block (`Store::new_send_twin`, `CallSiteInfo::send_twin_shape`). The
//! twin is named by the literal (`send(:foo, ...)`) or by the names the
//! site is interpreted with (`send(n, ...)`, `Store::note_symbol_send`).
//! A method written `(n, *a, **k, &b)` that only passes them on is the
//! same site (a delegator, #2898).
//!
//! Every site here is one method, called with every operand in turn. A
//! site's results are compared as one number (`sig`): the lists are long,
//! and the site's name is what a failure needs.
extern crate monoruby;
use monoruby::tests::*;

/// Targets of every parameter shape, a private and a protected one, a
/// name only `method_missing` answers and one nothing answers; and per
/// target `f_` a literal name, `g_` with a leading argument. `fd*` are
/// sites that meet every name, `FDeleg*` forward from `method_missing`.
/// The attribute pair is not among the names: with keywords CRuby counts
/// their arguments in its own way on this path (#2988), so they have a
/// test without keywords.
const PRELUDE: &str = r##"
    class O
      def m0 = :m0
      def m1(a) = a
      def m2(a, b) = [a, b]
      def mo(a, b = 5) = [a, b]
      def mr(*r) = r
      def mar(a, *r) = [a, r]
      def mp(a, *r, z) = [a, r, z]
      def mk(a, k: 0) = [a, k]
      def mkr(a = 1, **kw) = [a, kw]
      def mrk(*r, k: 0, **kw) = [r, k, kw]
      def mreq(a, k:) = [a, k]
      def mb(a = 1, b = 5, &blk) = [a, b, blk ? blk.call(a) : nil]
      def my(a = 1, b = 2) = [a, b, block_given? ? yield(a, b) : :none]
      def mfw(...) = mrk(...)
      define_method(:dm) { |a, b = 5, *r| [a, b, r] }
      def who(*a) = [__method__, __callee__, a]
      alias who2 who
      def sup(a = 1, b = 5) = [:o, a, b]
      attr_reader :ar
      attr_writer :aw
      private def pv(a = 1, b = 5) = [:pv, a, b]
      protected def pt(a = 1, b = 5) = [:pt, a, b]
      def fself(n, ...) = send(n, ...)
      def method_missing(n, *a, **k, &b) = n.start_with?("mm") ? [:mm, n, a, k, b ? b.call : nil] : super
      def respond_to_missing?(n, p = false) = n.start_with?("mm") || super
    end
    class O2 < O
      def sup(*a) = [:o2, super]
      alias sup2 sup
      def mo(a, b = 7, *r) = [:o2, a, b, r]
    end
    OBJ = O.new
    OBJ2 = O2.new
    NAMES = %i(m0 m1 m2 mo mr mar mp mk mkr mrk mreq mb my mfw dm who who2 sup pv pt mmx nope)
    def fn(n) = n.to_s.tr('=', 'E')
    NAMES.each do |n|
      eval "def f_#{fn(n)}(...) = OBJ.send(:#{n}, ...)"
      eval "def g_#{fn(n)}(...) = OBJ.__send__(:#{n}, 0, ...)"
    end
    def fd(o, n, ...) = o.send(n, ...)
    def fdl(o, n, ...) = o.__send__(n, 0, ...)
    def fps(o, n, ...) = o.public_send(n, ...)
    def fall(...) = OBJ.send(...)
    def dd(o, n, *a, **k, &b) = o.send(n, *a, **k, &b)
    def ddn(o, n, *a, **k) = o.send(n, *a, **k)
    class FDeleg
      def initialize(o) = @o = o
      def method_missing(n, ...) = @o.send(n, ...)
      def respond_to_missing?(*) = true
    end
    class FDeleg2
      def initialize(o) = @o = o
      def method_missing(n, *a, **k, &b) = @o.__send__(n, *a, **k, &b)
      def respond_to_missing?(*) = true
    end
    DEL, DEL2 = FDeleg.new(OBJ), FDeleg2.new(OBJ2)
    ruby2_keywords def cap(*a) = a
    class Nm; def initialize(s) = @s = s; def to_str = @s; end
    OPS = [
      [], [1], [1, 2], [1, 2, 3], [1, 2, 3, 4], [nil], [[1, 2]], ["s", :s], [{ a: 1 }], [1, { k: 3 }],
      (1..40).to_a,
    ]
    FLAGGED = [cap(k: 1), cap(1, k: 1), cap(1, 2, k: 1)]
    KWS = [{}, { k: 1 }, { k: 1, z: 2 }, { "s" => 1 }]
    BLOCKS = [nil, proc { |*x| [:p, x] }, lambda { |*x| [:l, x] }, :itself, OBJ.method(:mr)]
    def try
      yield
    rescue Exception => e
      [e.class, e.message]
    end
    def tryc
      yield
    rescue Exception => e
      [e.class, e.message[/\A[a-z: ]+'\w+'/]]
    end
    def sig(x)
      h = 7
      x.inspect.each_byte { |b| h = (h * 31 + b) % 1000000007 }
      h
    end
"##;

fn hot(code: &str) {
    run_test_with_prelude("t", &format!("{PRELUDE}\ndef t\n{code}\nend"));
}

fn once(code: &str) {
    run_test_once(&format!("{PRELUDE}\n{code}"));
}

#[test]
fn literal_name() {
    hot(r##"
        NAMES.map do |n|
          f, g = method(:"f_#{fn(n)}"), method(:"g_#{fn(n)}")
          [
            n,
            sig((OPS + FLAGGED).map { |v| try { f.call(*v) } }),
            sig((OPS + FLAGGED).map { |v| try { g.call(*v) } }),
            sig(KWS.map { |h| try { f.call(1, **h) } }),
            sig(KWS.map { |h| try { f.call(**h) { |*x| [:b, x] } } }),
            sig(BLOCKS.map { |b| try { f.call(1, &b) } }),
          ]
        end.inspect
        "##);
}

/// The name is an argument of the forwarding method: sites that meet
/// every name, on two receivers, with a leading argument, with
/// keywords, with a block, and as an implicit-receiver `send`.
#[test]
fn name_from_a_parameter() {
    hot(r##"
        NAMES.map do |n|
          [
            n,
            sig((OPS + FLAGGED).map { |v| try { fd(OBJ, n, *v) } }),
            sig((OPS + FLAGGED).map { |v| try { fd(OBJ2, n, *v) } }),
            sig((OPS + FLAGGED).map { |v| try { fdl(OBJ, n, *v) } }),
            sig(KWS.map { |h| try { fd(OBJ, n, 1, **h) } }),
            sig(KWS.map { |h| try { fd(OBJ, n, **h) } }),
            sig(OPS.map { |v| try { fd(OBJ, n, *v, k: 2) } }),
            sig(OPS.map { |v| try { fd(OBJ, n, *v) { |*x| [:b, x] } } }),
            sig(BLOCKS.map { |b| try { fd(OBJ, n, 1, &b) } }),
            sig((OPS + FLAGGED).map { |v| try { fps(OBJ, n, *v) } }),
            sig(OPS.map { |v| try { OBJ.fself(n, *v) } }),
          ]
        end.inspect
        "##);
}

/// The same site written with named parameters that are only passed on
/// (a delegator), with and without the block.
#[test]
fn delegator_spelling() {
    hot(r##"
        NAMES.map do |n|
          [
            n,
            sig((OPS + FLAGGED).map { |v| try { dd(OBJ, n, *v) } }),
            sig(KWS.map { |h| try { dd(OBJ, n, 1, **h) } }),
            sig(OPS.map { |v| try { dd(OBJ, n, *v) { |*x| [:b, x] } } }),
            sig(OPS.map { |v| try { ddn(OBJ, n, *v) { |*x| [:b, x] } } }),
            sig(KWS.map { |h| try { ddn(OBJ, n, 1, **h) } }),
          ]
        end.inspect
        "##);
}

#[test]
fn delegation_from_method_missing() {
    hot(r##"
        NAMES.map do |n|
          [
            n,
            sig((OPS + FLAGGED).map { |v| try { DEL.send(n, *v) } }),
            sig(KWS.map { |h| try { DEL.send(n, 1, **h) } }),
            sig((OPS + FLAGGED).map { |v| try { DEL2.__send__(n, *v) { :blk } } }),
            sig(KWS.map { |h| try { DEL2.__send__(n, 1, **h) } }),
          ]
        end.inspect
        "##);
}

/// What the target gets is spelled out for a few shapes, so that a wrong
/// answer is readable.
#[test]
fn spelled_out() {
    hot(r##"
        [
          fd(OBJ, :m2, 1, 2),
          fd(OBJ, :mo, 1),
          fd(OBJ, :mrk, 1, 2, k: 3, z: 4),
          fd(OBJ, :mk, 1, k: 3),
          fd(OBJ, :mkr, { a: 1 }),
          fd(OBJ, :mkr, a: 1),
          fd(OBJ, :mb, 3) { |x| x * 2 },
          fd(OBJ, :my, 3) { |x, y| x + y },
          fd(OBJ, :mfw, 1, k: 2, z: 3),
          fd(OBJ, :who2, 1),
          fd(OBJ2, :sup2, 1),
          fd(OBJ, :pv, 1),
          fd(OBJ, :mmx, 1, k: 2) { 7 },
          fdl(OBJ, :mar, 1, 2),
          f_mrk(1, k: 2),
          g_mrk(1, z: 2),
          f_my { |x, y| [y, x] },
          DEL.mrk(1, 2, k: 3),
          DEL.my(4) { |x, y| x * y },
          OBJ.fself(:pv, 2),
          fall(:mrk, 1, k: 2),
          fall(:my, 3) { |x, y| x - y },
          try { fall },
          try { fd(OBJ, :m2, 1) },
          try { fd(OBJ, :mreq, 1) },
          try { fd(OBJ, :nope, 1) },
          try { fps(OBJ, :pv, 1) },
          try { fd(OBJ, :mk, 1, z: 1) },
        ]
        "##);
}

/// An attribute reader and writer, with every count of plain arguments.
#[test]
fn attributes() {
    hot(r##"
        OPS.map do |v|
          [
            try { fd(OBJ, :ar, *v) },
            try { fd(OBJ, :aw=, *v) },
            try { fdl(OBJ, :aw=, *v) },
            try { dd(OBJ, :aw=, *v) },
            try { DEL.send(:aw=, *v) },
            try { fd(OBJ, :ar, *v) { } },
            OBJ.ar,
          ].inspect
        end
        "##);
}

/// Names that are no Symbol, receivers of other classes at one site, and
/// native targets.
#[test]
fn names_receivers_and_natives() {
    hot(r##"
        [
          fd(OBJ, "m2", 1, 2),
          fd(OBJ, Nm.new("mo"), 1),
          try { fd(OBJ, 5, 1) },
          try { fd(OBJ, nil) },
          fd(3, :+, 4),
          fd([3, 1, 2], :sort),
          fd([3, 1, 2], :map) { |x| x * 2 },
          fd("abc", :sub, "b", "x"),
          fd({ a: 1 }, :fetch, :b, 2),
          fd([1, 2], :push, 3, 4),
          fd(Struct.new(:a, keyword_init: true), :new, a: 1).a,
          fd(Object, :const_get, :OBJ).equal?(OBJ),
          [OBJ, OBJ2, OBJ, OBJ2].map { |o| fd(o, :mo, 1) },
          [1, "a", :b, 2.5, nil].map { |o| fd(o, :to_s) },
        ]
        "##);
}

/// Sites compiled for one target meet another: a redefinition with other
/// parameters, a private one, a singleton method, no method at all; and
/// then a `send` of the receiver's own.
#[test]
fn target_and_send_change_after_warm_up() {
    once(
        r##"
        class C
          def a(x, y = 2) = [:a, x, y]
          def b(*r, **k) = [:b, r, k]
        end
        c = C.new
        r = []
        run = -> { (0...150).map { |i| [tryc { fd(c, :a, i) }, tryc { fd(c, :b, i, k: i) }, tryc { fd(c, i.odd? ? :a : :b, i) }] }.last }
        r << run.call
        class C; def a(x, y = 3, *z, k: 0) = [:a2, x, y, z, k]; end
        r << run.call
        class C; private :b; end
        r << run.call
        def c.a(*x, **k) = [:single, *super]
        r << run.call
        class C; remove_method :a; undef_method :b; end
        r << run.call
        class C; def send(n, *a, **k) = [:my_send, n, a, k]; end
        r << run.call
        r
        "##,
    );
}

/// The name a site is called with changes after the site was compiled
/// with the names it had seen, and a site meets more names than it keeps
/// arms for.
#[test]
fn name_changes_after_warm_up() {
    once(
        r##"
        r = []
        150.times { |i| r << fd(OBJ, :m1, i) } 
        r = [r.sum]
        NAMES.each { |n| r << sig((0...70).map { |i| try { fd(OBJ, n, i, i) } }) }
        many = (0...30).map { |i| :"gen#{i}" }
        many.each { |n| O.define_method(n) { |*a, **k| [n, a, k] } }
        r << sig((0...300).map { |i| fd(OBJ, many[i % 30], i, k: i) })
        r
        "##,
    );
}
