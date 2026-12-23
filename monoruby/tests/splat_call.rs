//! A call whose last positional argument is a splat: `g(*ary)`,
//! `g(x, *ary)`, the `g(...)` of a forwarding method, an implicit `super`.
//!
//! The JIT binds such an Array in line when the callee has no post
//! parameter (`AsmInst::SetArgumentsForwarded`, `FuncInfo::splat_layout`):
//! the elements go to the required and optional parameters, the optional
//! parameters they do not reach are left for the callee to default, the
//! surplus becomes the rest Array, keyword parameters stay unbound. What
//! it does not take — an operand that is no Array, a length the callee
//! raises for, a `ruby2_keywords` Hash at the end, keywords at the site —
//! is the runtime binder's.
//!
//! Every site here is one method, called with every operand in turn, so
//! the compiled code meets lengths and kinds it was not compiled from.
//! A site's results are compared as one number (`sig`): the lists are long,
//! and the site's name is what a failure needs.
extern crate monoruby;
use monoruby::tests::*;

/// Callees of every parameter shape, and one calling method per callee and
/// kind of site: `s_` a lone splat, `l_` a leading argument and a splat,
/// `b_` a splat and a block, `f_` / `g_` a forwarding method without and
/// with a leading argument. `Sub*` reach the callees through an implicit
/// `super`: of a rest parameter alone, with a keyword parameter (whose
/// keyword the super call passes on, #2817), with a `**kwrest`, and of a
/// `ruby2_keywords` method.
const PRELUDE: &str = r##"
    class O
      attr_reader :ar
      def m0 = :m0
      def m1(a) = a
      def m2(a, b) = [a, b]
      def m3(a, b, c) = [a, b, c]
      def mo(a, b = 5) = [a, b]
      def mo3(a = 1, b = 2, c = 3) = [a, b, c]
      def moe(a, b = a.inspect, c = [a, b]) = [a, b, c]
      def mr(*r) = r
      def mar(a, *r) = [a, r]
      def maor(a, b = 5, *r) = [a, b, r]
      def mp(a, *r, z) = [a, r, z]
      def mop(a, b = 5, z) = [a, b, z]
      def mk(a, k: 0) = [a, k]
      def mok(a, b = 5, k: 0, l: a) = [a, b, k, l]
      def mkr(a, **kw) = [a, kw]
      def mrk(*r, k: 0, **kw) = [r, k, kw]
      def mreq(a, k:) = [a, k]
      def mb(a, b = 5, &blk) = [a, b, blk ? blk.call : nil]
      def mrb(*r, &blk) = [r, blk ? blk.call : nil]
      define_method(:dm) { |a, b = 5, *r| [a, b, r] }
      define_method(:dm2) { |a, b| [a, b] }
      eval "def mbig(#{(0...36).map { |i| i == 0 ? "a0" : "a#{i} = #{i}" }.join(", ")}, *r) = [a0, a1, a34, a35, r]"
      eval "def mbigk(#{(0...36).map { |i| i == 0 ? "a0" : "a#{i} = #{i}" }.join(", ")}, k: 7, **kw) = [a0, a35, k, kw]"
    end
    OBJ = O.new
    NAMES = %i(ar m0 m1 m2 m3 mo mo3 moe mr mar maor mp mop mk mok mkr mrk mreq mb mrb dm dm2 mbig mbigk)
    NAMES.each do |n|
      eval "def s_#{n}(v) = OBJ.#{n}(*v)"
      eval "def l_#{n}(v) = OBJ.#{n}(0, *v)"
      eval "def b_#{n}(v) = OBJ.#{n}(*v) { :blk }"
      eval "def f_#{n}(...) = OBJ.#{n}(...)"
      eval "def g_#{n}(...) = OBJ.#{n}(0, ...)"
    end
    class Sub < O
      (NAMES - %i(ar dm dm2)).each do |n|
        eval "def #{n}(*a) = super"
      end
    end
    class SubK < O
      (NAMES - %i(ar dm dm2)).each do |n|
        eval "def #{n}(*a, k: 9) = super"
      end
    end
    class SubR < O
      (NAMES - %i(ar dm dm2)).each do |n|
        eval "def #{n}(*a, **o) = super"
      end
    end
    class SubF < O
      (NAMES - %i(ar dm dm2)).each do |n|
        eval "ruby2_keywords def #{n}(*a) = super"
      end
    end
    SUB, SUBK, SUBR, SUBF = Sub.new, SubK.new, SubR.new, SubF.new
    ruby2_keywords def cap(*a) = a
    class ToA; def to_a = [:a, :b]; def inspect = "#<ToA>"; end
    class SubAry < Array; end
    OPS = [
      [], [1], [1, 2], [1, 2, 3], [1, 2, 3, 4], [nil], [[1, 2]], [[]], ["s", :s], [1.5, 2**70],
      [{ a: 1 }], [1, { a: 1 }], [1, 2, { k: 3 }], SubAry[1, 2], (1..12).to_a, (1..40).to_a,
      (1..80).to_a, nil, 5, ToA.new, { a: 1 }, 1..3, [1, 2, 3].freeze,
    ]
    FLAGGED = [cap(k: 1), cap(1, k: 1), cap(1, 2, k: 1), cap(1, 2, 3, z: 1)]
    ARGS = OPS.select { |v| v.is_a?(Array) }
    def try
      yield
    rescue => e
      [e.class, e.message]
    end
    def tryc
      yield
    rescue => e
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
fn lone_splat_every_callee_shape() {
    hot(r##"
        NAMES.map do |n|
          m = method(:"s_#{n}")
          [n, sig((OPS + FLAGGED).map { |v| try { m.call(v) } })]
        end.inspect
        "##);
}

#[test]
fn leading_argument_and_splat_every_callee_shape() {
    hot(r##"
        NAMES.map do |n|
          m = method(:"l_#{n}")
          [n, sig((OPS + FLAGGED).map { |v| try { m.call(v) } })]
        end.inspect
        "##);
}

#[test]
fn splat_and_block_every_callee_shape() {
    hot(r##"
        NAMES.map do |n|
          m = method(:"b_#{n}")
          [n, sig((OPS + FLAGGED).map { |v| try { m.call(v) } })]
        end.inspect
        "##);
}

/// What the callee gets is spelled out for a few shapes, so that a wrong
/// answer is readable.
#[test]
fn lone_splat_spelled_out() {
    hot(r##"
        ops = [[], [1], [1, 2], [1, 2, 3], [1, 2, 3, 4], [nil], [[1, 2]], nil, 5, ToA.new]
        [
          ops.map { |v| tryc { s_mo(v) } },
          ops.map { |v| tryc { s_mo3(v) } },
          ops.map { |v| tryc { s_moe(v) } },
          ops.map { |v| tryc { s_mr(v) } },
          ops.map { |v| tryc { s_maor(v) } },
          ops.map { |v| tryc { s_mok(v) } },
          ops.map { |v| tryc { s_mrk(v) } },
          ops.map { |v| tryc { l_mo(v) } },
          ops.map { |v| tryc { l_maor(v) } },
          ops.map { |v| tryc { l_mrk(v) } },
          ops.map { |v| tryc { b_mb(v) } },
          ops.map { |v| tryc { b_mrb(v) } },
          FLAGGED.map { |v| tryc { s_mo(v) } },
          FLAGGED.map { |v| tryc { s_mok(v) } },
          FLAGGED.map { |v| tryc { s_mrk(v) } },
          FLAGGED.map { |v| tryc { l_mkr(v) } },
        ].inspect
        "##);
}

#[test]
fn forwarding_every_callee_shape() {
    hot(r##"
        NAMES.map do |n|
          %w(f g).map do |k|
            m = method(:"#{k}_#{n}")
            [
              n,
              sig(ARGS.map { |v| try { m.call(*v) } }),
              sig(ARGS.map { |v| try { m.call(*v, k: 4) } }),
              sig(ARGS.map { |v| try { m.call(*v, z: 4) } }),
              sig(ARGS.map { |v| try { m.call(*v) { :blk } } }),
            ]
          end
        end.inspect
        "##);
}

/// An implicit `super` whose method has a keyword parameter passes that
/// keyword on: nothing of it may be lost when the rest Array happens to
/// fill the super method's parameters (#2817).
#[test]
fn implicit_super_every_callee_shape() {
    hot(r##"
        names = NAMES - %i(ar dm dm2)
        [
          names.map { |n| [n, sig(ARGS.map { |v| try { SUB.send(n, *v) } })] },
          [SUBK, SUBR, SUBF].map do |o|
            names.map do |n|
              [
                n,
                sig(ARGS.map { |v| try { o.send(n, *v) } }),
                sig(ARGS.map { |v| try { o.send(n, *v, k: 4) } }),
                sig(ARGS.map { |v| try { o.send(n, *v, z: 4) } }),
              ]
            end
          end,
        ].inspect
        "##);
}

#[test]
fn implicit_super_passes_its_keyword_parameter() {
    hot(r##"
        [
          tryc { SUBK.m2(1, 2) }, tryc { SUBK.m2(1) }, tryc { SUBK.m1 }, tryc { SUBK.m3(1, 2) },
          tryc { SUBK.mo(1) }, tryc { SUBK.mo(1, 2) }, tryc { SUBK.mr(1, 2) }, tryc { SUBK.mr },
          tryc { SUBK.mk(1) }, tryc { SUBK.mk(1, k: 3) }, tryc { SUBK.mkr(1) },
          tryc { SUBK.mrk(1, 2) }, tryc { SUBK.mrk(1, k: 3) }, tryc { SUBK.maor(1, 2, 3) },
        ].inspect
        "##);
}

/// Natives take their arguments in the same frame slots. Only the class of
/// an error is compared: the wording of a native's own complaint is not
/// what this is about.
#[test]
fn native_callees() {
    run_test_with_prelude(
        "t",
        &format!(
            "{PRELUDE}{}",
            r##"
        P = Struct.new(:x, :y)
        PK = Struct.new(:x, :y, keyword_init: true)
        class Ini; def initialize(a, b = 5, *r) = @v = [a, b, r]; attr_reader :v; end
        class IniK; def initialize(a, k: 0) = @v = [a, k]; attr_reader :v; end
        def n_first(v) = [5, 6, 7].first(*v)
        def n_last(v) = [5, 6, 7].last(*v)
        def n_push(v) = [].push(*v)
        def n_values_at(v) = [5, 6, 7, 8].values_at(*v)
        def n_max(v) = [3, 1, 2].max(*v)
        def n_ary_new(v) = Array.new(*v)
        def n_ljust(v) = "abc".ljust(*v)
        def n_start_with(v) = "1abc".start_with?(*v)
        def n_round(v) = 12345.round(*v)
        def n_fround(v) = 2.5.round(*v)
        def n_clamp(v) = 5.clamp(*v)
        def n_plus(v) = 1.+(*v)
        def n_dig(v) = [[1, [2, 3]], 4].dig(*v)
        def n_struct_new(v) = P.new(*v).to_a
        def n_struct_kw(v) = PK.new(*v).to_a
        def n_ini(v) = Ini.new(*v).v
        def n_inik(v) = IniK.new(*v).v
        def n_str_new(v) = String.new(*v)
        def n_format(v) = format("%s-%s", *v)
        def n_lead_values_at(v) = [5, 6, 7, 8].values_at(0, *v)
        def n_lead_push(v) = [].push(0, *v)
        def n_lead_ini(v) = Ini.new(0, *v).v
        def n_range_step(v) = (1..10).step(*v).to_a
        def n_hash_fetch(v) = { 1 => 2 }.fetch(*v)
        def n_integer(v) = Integer(*v)
        NAT = %i(first last push values_at max ary_new ljust start_with round fround clamp plus
                 dig struct_new struct_kw ini inik str_new format lead_values_at lead_push
                 lead_ini range_step hash_fetch integer)
        def t
          NAT.map do |n|
            m = method(:"n_#{n}")
            [n, sig((OPS + FLAGGED).map { |v| tryc { m.call(v) } })]
          end.inspect
        end
        "##
        ),
    );
}

/// The rest Array made in line is a new one at every call, and its
/// elements are the operand's from the first one the fixed parameters did
/// not take.
#[test]
fn rest_array_is_fresh_at_every_call() {
    hot(r##"
        strs = Array.new(8) { |i| "v#{i}" }
        seen = []
        res = (0..8).map do |n|
          v = strs.first(n)
          r = s_mr(v)
          GC.start if n == 5
          a, b, r2 = n > 0 ? s_maor(v) : [nil, nil, []]
          r << :mine
          r2 << :mine
          seen << r << r2
          [r, a, b, r2, r.equal?(v), s_mr(v).equal?(s_mr(v)), l_mrk(v)]
        end
        [res, strs, seen.map(&:size), seen.uniq(&:object_id).size].inspect
        "##);
}

/// Sites compiled for one callee meet another: a redefinition with other
/// parameters, a singleton method, a subclass's override.
#[test]
fn callee_changes_after_warm_up() {
    once(
        r##"
        ops = [[], [1], [1, 2], [1, 2, 3], [1, { a: 1 }], nil, 5]
        run = -> { ops.map { |v| [tryc { s_mo(v) }, tryc { l_mo(v) }, tryc { f_mo(*v) }, tryc { SUB.mo(*v) }] } }
        res = []
        200.times { res[0] = run.() }
        class O; def mo(a, *r) = [:rest, a, r]; end
        200.times { res[1] = run.() }
        class O; def mo(a, b = 5, c = 6, k: 1) = [:kw, a, b, c, k]; end
        200.times { res[2] = run.() }
        class O; def mo(a, k:) = [:req, a, k]; end
        200.times { res[3] = run.() }
        class O; def mo(*r, z) = [:post, r, z]; end
        200.times { res[4] = run.() }
        def OBJ.mo(a = 1, b = 2) = [:single, a, b]
        200.times { res[5] = run.() }
        res.inspect
        "##,
    );
}

/// An Array that stops being a plain one between two calls of one site.
#[test]
fn operand_changes_between_calls() {
    hot(r##"
        v = [1]
        res = []
        res << s_maor(v) << s_mo(v)
        v << 2
        res << s_maor(v) << s_mo(v)
        v << 3
        res << s_maor(v) << tryc { s_mo(v) }
        v.concat((4..40).to_a)
        res << s_maor(v) << s_mbig(v) << l_mbig(v)
        v.clear
        res << tryc { s_maor(v) } << s_mr(v) << l_mo(v)
        v << cap(k: 1).last
        res << tryc { s_mk(v) } << tryc { s_mok(v) } << s_mrk(v) << tryc { s_mkr(v) } << l_mk(v)
        res.inspect
        "##);
}
