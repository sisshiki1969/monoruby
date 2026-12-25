//! `super` and refinements (#3111).
//!
//! `super` finds a method of a refinement active where the `super` is
//! *written*, as a method call does; and `super` in a refined method means
//! the method the refinement hid: that of another refinement its own scope
//! had activated, or else the refined class's.

extern crate monoruby;
use monoruby::tests::*;

/// The classes and refinements most tests here share. `$warm` runs a call
/// often enough for the method and the caller to be compiled.
const PRELUDE: &str = r##"
    class RsA
      def a = [:A]
      def b = [:Ab]
      def c(*a, **k, &z) = [:Ac, a, k, z&.call]
      def d(x, y = 2, *r, k: 1) = [:Ad, x, y, r, k]
      def each2 = (yield 1; yield 2)
      def self.s = [:As]
      private def pr = [:Apr]
    end
    class RsBefore < RsA; def a = [:Before] + super; def new_only = [:Bnew] + super; end
    module RsR1
      refine(RsA) do
        def a = [:R1] + super
        def b = [:R1b]
        def new_only = [:R1new]
      end
    end
    using RsR1
    module RsR2
      refine(RsA) do
        def a = [:R2] + super
        def new_only = [:R2new] + super
        def c(*a, **k, &z) = [:R2c] + super
        def d(x, y = 5, *r, k: 9) = (x += 1; [:R2d] + super)
        def each2 = super { |v| yield v * 10 }
        def pr = [:R2pr] + super
        define_method(:b) { [:R2b] + super() }
        alias bb b
      end
      refine(RsA.singleton_class) { def s = [:R2s] + super }
    end
    def rs_warm(o, m, *a, **k, &b)
      res = nil
      80.times { res = o.__send__(m, *a, **k, &b) }
      res
    rescue NoMethodError
      :none
    end
"##;

/// `super` in a class's method reaches a refinement of the superclass, and
/// `super` in there the refinement below it, then the class.
#[test]
fn super_reaches_refined_method() {
    run_test_once(&format!(
        r##"{PRELUDE}
        class RsV1 < RsA
          def a = [:V1] + super
          def b = [:V1b] + super
          def new_only = [:V1new] + super
        end
        using RsR2
        class RsV2 < RsA
          def a = [:V2] + super
          def b = [:V2b] + super
          def bb = [:V2bb] + super
          def new_only = [:V2new] + super
          def c(...) = [:V2c] + super(...)
          def d(x, y = 3, *r, k: 4) = [:V2d] + super
          def each2 = super() {{ |v| yield v + 1 }}
          def pr = [:V2pr] + super
          def self.s = [:V2s] + super
        end
        class RsW2 < RsV2
          def a = [1].flat_map {{ [:W2] + super() }}
          define_method(:b) {{ [:W2b] + super() }}
        end
        v1, v2, w2, a, z = RsV1.new, RsV2.new, RsW2.new, RsA.new, RsBefore.new
        each2 = nil
        80.times {{ each2 = []; v2.each2 {{ |v| each2 << v }} }}
        direct = nil
        80.times {{ direct = [v1.a, v2.a, w2.a, w2.b, a.a, a.b, a.bb, a.new_only, z.a] }}
        [
          %i[a b new_only].map {{ |m| rs_warm(v1, m) }},
          %i[a b bb new_only pr].map {{ |m| rs_warm(v2, m) }},
          rs_warm(v2, :c, 1, 2, k: 3) {{ :blk }}, rs_warm(v2, :d, 1),
          %i[a b].map {{ |m| rs_warm(w2, m) }},
          %i[a new_only].map {{ |m| rs_warm(z, m) }},
          rs_warm(RsV2, :s), each2, direct,
          v2.method(:a).call, v2.method(:b).unbind.bind(v2).call, [v2].map(&:b),
          RsV2.instance_method(:a).bind_call(w2),
        ]
        "##
    ));
}

/// Where in the chain a refinement is: ahead of the modules prepended to
/// the class it refines, and of an included module, but not of what a
/// subclass has.
#[test]
fn super_with_prepended_and_included_modules() {
    run_test_once(
        r##"
        module RsPre; def a = [:Pre] + super; end
        class RsP; def a = [:P]; prepend RsPre; end
        module RsM; def m = [:M]; end
        class RsQ; include RsM; end
        module RsRP
          refine(RsP) { def a = [:RP] + super }
          refine(RsM) { def m = [:RM] + super }
        end
        using RsRP
        module RsPre; def a = [:Pre2] + super; end
        class RsP2 < RsP; def a = [:P2] + super; end
        class RsQ2 < RsQ; def m = [:Q2] + super; end
        # one module twice in a chain, below and above the class's method
        module RsTwice; def a = [:Tw] + super; end
        class RsT < RsP; def a = [:T] + super; include RsTwice; prepend RsTwice; end
        class RsT2 < RsT; def a = [:T2] + super; end
        o = [RsP.new, RsP2.new, RsT.new, RsT2.new]
        q = [RsQ.new, RsQ2.new]
        res = nil
        80.times { res = [o.map { _1.a }, q.map { _1.m }] }
        res
        "##,
    );
}

/// One block is the body of several methods, in several refinements: the
/// `super` in it goes by the entry the call came through.
#[test]
fn super_in_a_body_shared_by_refinements() {
    run_test_once(
        r##"
        class RsSA; def a = [:A]; def b = [:Ab]; end
        class RsSB < RsSA; def e = [:Be]; end
        module RsSh
          sh = proc { [:SH] + super() }
          refine(RsSA) { %i[a b].each { |n| define_method(n, &sh) } }
          refine(RsSB) { %i[a b e].each { |n| define_method(n, &sh) } }
        end
        using RsSh
        class RsSC < RsSB
          def a = [:C] + super
          def b = [:Cb] + super
          def e = [:Ce] + super
        end
        res = nil
        [RsSC.new, RsSB.new].map do |o|
          80.times { res = [o.a, o.b, o.e, o.send(:b), [o].map(&:b), o.method(:b).call] }
          res
        end
        "##,
    );
}

/// Compiled code that called through `super` notices what changes the
/// answer, and only that.
#[test]
fn compiled_super_follows_redefinitions() {
    run_test_once(&format!(
        r##"{PRELUDE}
        class RsV < RsA; def a = [:V] + super; def b = [:Vb] + super; end
        o = RsV.new
        run = -> {{ r = nil; 100.times {{ r = [o.a, o.b] }}; r }}
        res = [run.()]
        class RsUnrelated; def a = 1; def b = 2; end
        res << run.()
        module RsR1; refine(RsA) {{ def a = [:R1new] + super }}; end
        res << run.()
        class RsA; def a = [:A2]; end
        res << run.()
        module RsR1; refine(RsA) {{ remove_method :b }}; end
        res << run.()
        class RsV; remove_method :a; end
        res << run.()
        "##
    ));
}

/// `super` in methods of built-in classes' refinements, and in operators.
#[test]
fn super_from_refined_builtin() {
    run_test_once(
        r##"
        class RsStr < String; def upcase = super; end
        module RsRS
          refine(String) { def upcase = "<" + super + ">"; def size = super + 100 }
          refine(Integer) { def +(o) = [:plus, super(o)]; def to_s(*) = "i" + super }
          refine(Object) { def to_s = "o" + super[0, 3] }
        end
        using RsRS
        class RsStr2 < String; def upcase = super; def size = super; end
        class RsObj; def to_s = "O" + super; end
        res = nil
        80.times do
          res = ["a".upcase, "ab".size, RsStr.new("x").upcase, RsStr.new("x").size,
                 RsStr2.new("x").upcase, RsStr2.new("x").size, 1 + 2, 12.to_s, "#{12}",
                 RsObj.new.to_s]
        end
        res
        "##,
    );
}

/// `defined?(super)` does not count a method only a refinement has.
#[test]
fn defined_super_and_refinements() {
    run_test_once(&format!(
        r##"{PRELUDE}
        class RsD < RsA
          def a = defined?(super)
          def b = [defined?(super()), super()]
          def new_only = [defined?(super), super]
        end
        o = RsD.new
        res = nil
        80.times {{ res = [o.a, o.b, o.new_only] }}
        res
        "##
    ));
}

/// Imported methods and methods written by `eval` and in blocks.
#[test]
fn super_in_imported_and_evaluated_methods() {
    run_test_once(&format!(
        r##"{PRELUDE}
        module RsImp; def a = [:Imp] + super; def b = [:Impb] + super; end
        module RsR3; refine(RsA) {{ import_methods RsImp }}; end
        using RsR3
        class RsE < RsA
          class_eval "def a = [:Ea] + super"
          def b = eval("[:Eb] + super()")
          def twice = yield
          def c = twice {{ method(:a).super_method.call }}
        end
        class RsE2 < RsE; def b = instance_eval {{ [:E2] + super() }}; end
        [rs_warm(RsE.new, :a), rs_warm(RsE.new, :b), rs_warm(RsE2.new, :b), RsE.new.c]
        "##
    ));
}

/// `super_method` goes by the refinements active where it is called:
/// `RsSmP#a`, written before `using`, does not call the refined method its
/// `super_method` is. From a refined method it goes on to the method the
/// refinement hides. (CRuby stays at the refined method for ever.)
#[test]
fn super_method_goes_through_refinements() {
    run_test_no_result_check(
        r##"
        module RsSmPre; def a = [:Pre] + super; end
        class RsSmA; def a = [:A]; end
        class RsSmP < RsSmA; def a = [:P] + super; prepend RsSmPre; end
        module RsSm
          refine(RsSmA) { def a = [:RA] + super }
          refine(RsSmP) { def a = [:RP] + super }
        end
        using RsSm
        class RsSmV < RsSmP; def a = [:V] + super; end
        def rs_chain(m)
          res = []
          while m && res.size < 10
            res << yield(m)
            m = m.super_method
          end
          res
        end
        all = [
          [:V, :RP, :Pre, :P, :A], [:RP, :Pre, :P, :A], [:Pre, :P, :A], [:P, :A],
          [:RA, :A], [:A],
        ]
        got = rs_chain(RsSmV.new.method(:a)) { |m| m.call }
        raise got.inspect unless got == all
        got = rs_chain(RsSmV.instance_method(:a)) { |m| m.bind_call(RsSmV.new) }
        raise got.inspect unless got == all
        "##,
    );
}

/// `super` in a method of a refined *module* goes on through the ancestors
/// of the class the module is in. (CRuby loses the place there, and raises
/// NoMethodError.)
#[test]
fn super_past_a_refined_module() {
    run_test_no_result_check(
        r##"
        class RsMA; def a = [:A]; end
        module RsMM; def a = [:M] + super; end
        class RsMB < RsMA; include RsMM; end
        module RsMR; refine(RsMM) { def a = [:RM] + super }; end
        using RsMR
        class RsMC < RsMB; def a = [:C] + super; end
        res = nil
        80.times { res = [RsMC.new.a, RsMB.new.a] }
        raise res.inspect unless res == [[:C, :RM, :M, :A], [:RM, :M, :A]]
        "##,
    );
}

/// Aliases in a refinement: of the refined class's own method, of an
/// inherited one and of the refinement's, under the same name or another.
#[test]
fn super_through_aliases_in_a_refinement() {
    run_test_once(
        r##"
        class RsAZ; def a = [:Z]; def b = [:Zb]; end
        class RsAA < RsAZ; def a = [:A] + super; end
        class RsAB < RsAA; end
        module RsAR
          refine(RsAA) do
            alias a a
            alias b b
            def c = [:Rc] + a
            alias c2 c
            define_method(:d) { [:Rd] + b }
          end
          refine(RsAB) { alias_method :a4, :a; private def pv = [:pv] }
        end
        using RsAR
        class RsAV < RsAB
          def a = [:V] + super
          def b = [:Vb] + super
          def c = [:Vc] + super
          def c2 = [:Vc2] + super
          def d = [:Vd] + super
          def a4 = [:V4] + super
          def pv = [:Vpv] + super
        end
        # The super of a `define_method` goes by the entry it came through.
        class RsAW < RsAV
          %i[a b c d a4].each { |n| define_method(n) { [n] + super() } }
        end
        [RsAA, RsAB, RsAV, RsAW].map do |k|
          o = k.new
          res = nil
          80.times { res = [o.a, o.b] }
          res << [o.c, o.c2, o.d, o.a4, o.pv] if k <= RsAV
          res
        end
        "##,
    );
}
