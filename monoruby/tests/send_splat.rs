//! `send(:name, *args)`, `send(name, *args)` and the same with a `&blk`:
//! the JIT compiles such a `send` as the call it amounts to, through a
//! twin call site (`CallSiteInfo::send_direct` for a literal name,
//! `Store::note_symbol_send` for the names a site is interpreted with),
//! when the arguments past the name are plain positionals, at most one
//! splat at the end, and a block argument. The twin is an ordinary call
//! site with a trailing splat, so the Array is bound in line as for
//! `recv.name(*args)` (`tests/splat_call.rs`).
//!
//! Every site here is one method, called with every operand in turn. A
//! site's results are compared as one number (`sig`): the lists are long,
//! and the site's name is what a failure needs.
extern crate monoruby;
use monoruby::tests::*;

/// Targets of every parameter shape, a private and a protected one, an
/// attribute pair, a name only `method_missing` answers and one nothing
/// answers; and per target one calling method per kind of site: `x_` a
/// literal name and a splat, `y_` with a leading argument, `z_` / `w_`
/// with a block argument (the method's own block, or any object), `q_` a
/// block argument alone, `n_` the name in a variable. `d*` are sites that
/// meet every name, `Deleg*` forward from `method_missing`.
const PRELUDE: &str = r##"
    class O
      def m0 = :m0
      def m1(a) = a
      def m2(a, b) = [a, b]
      def mo(a, b = 5) = [a, b]
      def mo3(a = 1, b = 2, c = 3) = [a, b, c]
      def mr(*r) = r
      def mar(a, *r) = [a, r]
      def maor(a, b = 5, *r) = [a, b, r]
      def mp(a, *r, z) = [a, r, z]
      def mk(a, k: 0) = [a, k]
      def mkr(a, **kw) = [a, kw]
      def mrk(*r, k: 0, **kw) = [r, k, kw]
      def mreq(a, k:) = [a, k]
      def mb(a, b = 5, &blk) = [a, b, blk ? blk.call(a) : nil]
      def mrb(*r, &blk) = [r, blk ? blk.call(*r) : nil]
      def my(a = 1, b = 2) = [a, b, block_given? ? yield(a, b) : :none]
      define_method(:dm) { |a, b = 5, *r| [a, b, r] }
      def who(*a) = [__method__, __callee__, a]
      alias who2 who
      def sup(a, b = 5) = [:o, a, b]
      attr_reader :ar
      attr_writer :aw
      private def pv(a, b = 5) = [:pv, a, b]
      protected def pt(a, b = 5) = [:pt, a, b]
      def method_missing(n, *a, &b) = n.start_with?("mm") ? [:mm, n, a, b ? b.call : nil] : super
      def respond_to_missing?(n, p = false) = n.start_with?("mm") || super
    end
    class O2 < O
      def sup(*a) = [:o2, super]
      alias sup2 sup
      def mo(a, b = 7, *r) = [:o2, a, b, r]
    end
    OBJ = O.new
    OBJ2 = O2.new
    NAMES = %i(m0 m1 m2 mo mo3 mr mar maor mp mk mkr mrk mreq mb mrb my dm who who2 sup pv pt ar aw= mmx nope)
    NAMES.each do |n|
      eval "def x_#{n.to_s.tr('=', 'E')}(v) = OBJ.send(:#{n}, *v)"
      eval "def y_#{n.to_s.tr('=', 'E')}(v) = OBJ.__send__(:#{n}, 0, *v)"
      eval "def z_#{n.to_s.tr('=', 'E')}(v, &b) = OBJ.send(:#{n}, *v, &b)"
      eval "def w_#{n.to_s.tr('=', 'E')}(v, b) = OBJ.send(:#{n}, *v, &b)"
      eval "def n_#{n.to_s.tr('=', 'E')}(nm, v) = OBJ.send(nm, *v)"
      eval "def q_#{n.to_s.tr('=', 'E')}(&b) = OBJ.send(:#{n}, &b)"
    end
    def d(o, n, v) = o.send(n, *v)
    def dl(o, n, v) = o.__send__(n, 0, *v)
    def db(o, n, v, &b) = o.send(n, *v, &b)
    def dq(o, n, &b) = o.send(n, &b)
    def ps(o, n, v) = o.public_send(n, *v)
    def psl(v) = OBJ.public_send(:pv, *v)
    class Deleg
      def initialize(o) = @o = o
      def method_missing(n, *a, &b) = @o.send(n, *a, &b)
      def respond_to_missing?(*) = true
    end
    class Deleg2
      def initialize(o) = @o = o
      def method_missing(n, *a, &) = @o.__send__(n, *a, &)
      def respond_to_missing?(*) = true
    end
    DEL, DEL2 = Deleg.new(OBJ), Deleg2.new(OBJ2)
    ruby2_keywords def cap(*a) = a
    class ToA; def to_a = [:a, :b]; def inspect = "#<ToA>"; end
    class ToP; def to_proc = proc { |*x| [:top, x] }; end
    class Nm; def initialize(s) = @s = s; def to_str = @s; end
    OPS = [
      [], [1], [1, 2], [1, 2, 3], [1, 2, 3, 4], [nil], [[1, 2]], ["s", :s], [{ a: 1 }], [1, { k: 3 }],
      (1..40).to_a, nil, 5, ToA.new, { a: 1 }, [1, 2].freeze,
    ]
    FLAGGED = [cap(k: 1), cap(1, k: 1), cap(1, 2, k: 1)]
    BLOCKS = [nil, proc { |*x| [:p, x] }, lambda { |*x| [:l, x] }, :itself, OBJ.method(:mr), ToP.new, 5]
    def fn(n) = n.to_s.tr('=', 'E')
    def try
      yield
    rescue Exception => e
      [e.class, e.message]
    end
    def tryc
      yield
    rescue Exception => e
      e.class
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
fn literal_name_and_splat() {
    hot(r##"
        NAMES.map do |n|
          x, y = method(:"x_#{fn(n)}"), method(:"y_#{fn(n)}")
          [
            n,
            sig((OPS + FLAGGED).map { |v| try { x.call(v) } }),
            sig((OPS + FLAGGED).map { |v| try { y.call(v) } }),
          ]
        end.inspect
        "##);
}

#[test]
fn literal_name_splat_and_block_argument() {
    hot(r##"
        NAMES.map do |n|
          z, w, q = method(:"z_#{fn(n)}"), method(:"w_#{fn(n)}"), method(:"q_#{fn(n)}")
          [
            n,
            sig((OPS + FLAGGED).map { |v| try { z.call(v) } }),
            sig((OPS + FLAGGED).map { |v| try { z.call(v) { |*x| [:b, x] } } }),
            sig(BLOCKS.map { |b| [[], [1], [1, 2]].map { |v| try { w.call(v, b) } } }),
            sig(BLOCKS.first(5).map { |b| try { q.call(&b) } }),
          ]
        end.inspect
        "##);
}

/// The name is an argument of the calling method: a site that only ever
/// sees one name, and sites that see all of them.
#[test]
fn name_from_a_variable() {
    hot(r##"
        NAMES.map do |n|
          m = method(:"n_#{fn(n)}")
          [
            n,
            sig((OPS + FLAGGED).map { |v| try { m.call(n, v) } }),
            sig((OPS + FLAGGED).map { |v| try { d(OBJ, n, v) } }),
            sig((OPS + FLAGGED).map { |v| try { d(OBJ2, n, v) } }),
            sig((OPS + FLAGGED).map { |v| try { dl(OBJ, n, v) } }),
            sig((OPS + FLAGGED).map { |v| try { db(OBJ, n, v) } }),
            sig((OPS + FLAGGED).map { |v| try { db(OBJ, n, v) { |*x| [:b, x] } } }),
            sig(BLOCKS.first(5).map { |b| try { dq(OBJ, n, &b) } }),
            sig((OPS + FLAGGED).map { |v| try { ps(OBJ, n, v) } }),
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
            sig((OPS + FLAGGED).map { |v| try { DEL2.__send__(n, *v) { :blk } } }),
          ]
        end.inspect
        "##);
}

/// What the target gets is spelled out for a few shapes, so that a wrong
/// answer is readable.
#[test]
fn spelled_out() {
    hot(r##"
        ops = [[], [1], [1, 2], [1, 2, 3], nil, 5, ToA.new]
        [
          ops.map { |v| tryc { x_mo(v) } },
          ops.map { |v| tryc { y_mo(v) } },
          ops.map { |v| tryc { x_maor(v) } },
          ops.map { |v| tryc { x_mrk(v) } },
          ops.map { |v| tryc { x_pv(v) } },
          ops.map { |v| tryc { x_pt(v) } },
          ops.map { |v| tryc { x_mmx(v) } },
          ops.map { |v| tryc { x_nope(v) } },
          ops.map { |v| tryc { x_awE(v) } },
          ops.map { |v| tryc { z_mb(v) { |a| [:b, a] } } },
          ops.map { |v| tryc { z_mrb(v) { |*a| [:b, a] } } },
          ops.map { |v| tryc { z_my(v) { |a, b| [:b, a, b] } } },
          ops.map { |v| tryc { w_my(v, :itself) } },
          ops.map { |v| tryc { w_my(v, 5) } },
          ops.map { |v| tryc { n_mo(:mo, v) } },
          ops.map { |v| tryc { d(OBJ2, :mo, v) } },
          ops.map { |v| tryc { DEL.mo(*v) } },
          ops.map { |v| tryc { DEL2.mmy(*v) { :blk } } },
          ops.map { |v| tryc { psl(v) } },
          FLAGGED.map { |v| tryc { x_mo(v) } },
          FLAGGED.map { |v| tryc { x_mrk(v) } },
          FLAGGED.map { |v| tryc { y_mkr(v) } },
        ].inspect
        "##);
}

/// Names that are no Symbol, receivers of other classes at one site,
/// native targets, and targets that look at the name they were called by
/// (`__method__`, an implicit `super` from an alias).
#[test]
fn names_receivers_and_natives() {
    run_test_with_prelude(
        "t",
        &format!(
            "{PRELUDE}{}",
            r##"
        def nat(o, n, v) = o.send(n, *v)
        def nat1(v) = 1.send(:+, *v)
        def nat2(v) = [].send(:push, 0, *v)
        def nat3(v) = Array.send(:new, *v)
        def nat4(v) = "abc".send(:center, *v)
        def nat5(v, &b) = [3, 1, 2].send(:max, *v, &b)
        def nat6(v, &b) = [3, 1, 2].send(:map, *v, &b)
        def str(v) = OBJ.send("mo", *v)
        S = Struct.new(:x, :y)
        def nat7(v) = S.send(:new, *v).to_a
        def t
          [[], [1], [2, 3], [1.5], ["a"], nil, [nil]].map do |v|
            [
              tryc { nat1(v) }, tryc { nat2(v) }, tryc { nat3(v) }, tryc { nat4(v) },
              tryc { nat5(v) }, tryc { nat5(v) { |a, b| b <=> a } }, tryc { nat6(v) { |x| x * 2 } },
              tryc { nat7(v) }, try { str(v) },
              tryc { nat(1, :+, v) }, tryc { nat([4, 5], :first, v) }, tryc { nat("x", :*, v) },
              try { nat(OBJ, :mo, v) }, try { nat(OBJ2, :mo, v) }, try { nat(OBJ, "mo", v) },
              try { nat(OBJ, Nm.new("mar"), v) }, try { nat(OBJ, 5, v) }, try { nat(OBJ, nil, v) },
              try { nat(OBJ, "no such", v) }, try { psl(v) },
              try { OBJ.send(:sup, *v) }, try { OBJ2.send(:sup, *v) }, try { OBJ2.send(:sup2, *v) },
              try { d(OBJ2, :sup2, v) }, try { d(OBJ, :who2, v) }, try { d(OBJ, :who, v) },
              try { x_who2(v) }, try { z_who2(v) { 1 } },
            ]
          end.inspect
        end
        "##
        ),
    );
}

/// Sites compiled for one target meet another: a redefinition with other
/// parameters, a private one, a singleton method, no method at all; and
/// then a `send` and a `__send__` of the receiver's own.
#[test]
fn target_and_send_change_after_warm_up() {
    once(
        r##"
        ops = [[], [1], [1, 2], [1, 2, 3], nil]
        run = -> do
          ops.map do |v|
            [
              tryc { x_mo(v) }, tryc { y_mo(v) }, tryc { z_mo(v) { 1 } }, tryc { d(OBJ, :mo, v) },
              tryc { n_mo(:mo, v) }, tryc { DEL.mo(*v) },
            ]
          end
        end
        res = []
        200.times { res[0] = run.() }
        class O; def mo(a, *r) = [:rest, a, r]; end
        200.times { res[1] = run.() }
        class O; def mo(a, k: 1) = [:kw, a, k]; end
        200.times { res[2] = run.() }
        class O; private def mo(*r, z) = [:post, r, z]; end
        200.times { res[3] = run.() }
        def OBJ.mo(a = 1, b = 2) = [:single, a, b]
        200.times { res[4] = run.() }
        class O; undef_method :mo; end
        class << OBJ; remove_method :mo; end
        200.times { res[5] = run.() }
        class O; def send(*a) = [:my_send, a]; end
        200.times { res[6] = run.() }
        class O; remove_method :send; def __send__(*a) = [:my__send__, a]; end
        200.times { res[7] = run.() }
        res.inspect
        "##,
    );
}

/// The name a site is called with changes after the site was compiled
/// with the names it had seen.
#[test]
fn name_changes_after_warm_up() {
    once(
        r##"
        ops = [[], [1], [1, 2], [1, 2, 3]]
        run = ->(n) { ops.map { |v| [tryc { n_m1(n, v) }, tryc { db(OBJ, n, v) { 1 } }, tryc { DEL.send(n, *v) }] } }
        res = []
        200.times { res[0] = run.(:mo) }
        200.times { res[1] = run.(:maor) }
        200.times { res[2] = run.("mo") }
        200.times { res[3] = run.(:pv) }
        200.times { res[4] = run.(:mmz) }
        200.times { res[5] = run.(:nope) }
        200.times { |i| res[6] = run.(%i(mo mr mar mk my who)[i % 6]) }
        res.inspect
        "##,
    );
}
