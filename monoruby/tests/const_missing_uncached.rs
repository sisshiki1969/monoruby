extern crate monoruby;
use monoruby::tests::*;

/// #2336: the value a `const_missing` hook answers is not the constant's
/// value, and CRuby calls the hook again on every evaluation of the
/// reference — it is never stored in the reference's inline cache.
#[test]
fn const_missing_answer_is_not_cached() {
    run_test(
        r#"
        $c = 0
        module CmN
          def self.const_missing(n)
            $c += 1
          end
        end
        class CmO
          def self.const_missing(n)
            $c += 100
          end
          def self.h
            Foo
          end
        end
        def cm_g
          CmN::Z
        end
        [cm_g, cm_g, cm_g, CmO.h, CmO.h]
        "#,
    );
}

/// The JIT compiles a site a `const_missing` hook answered to a call of
/// the resolver (no fold, no deopt): a hot loop and a hot method keep
/// calling the hook, with a Float live in a register across the call,
/// an exception from the hook leaves the compiled code, and a constant
/// defined later is read like any other.
#[test]
fn const_missing_site_in_jit_code() {
    run_test_once(
        r#"
        $c = 0
        module CmM; def self.const_missing(n) = ($c += 1); end
        class CmC
          def get = CmM::Q
          def fl(x) = x * 1.5 + CmM::Q + x * 2.0
        end
        def cm_loop
          i = 0; s = 0
          while i < 1000
            s += CmM::Z
            i += 1
          end
          s
        end
        res = []
        res << 30.times.map { cm_loop }.last
        c = CmC.new
        r = []
        50.times { |i| r << c.get; CmM.const_set(:Q, 100) if i == 30 }
        res << r
        CmM.send(:remove_const, :Q)
        res << 20.times.map { c.get }
        res << 20.times.map { |i| c.fl(i.to_f) }
        module CmE
          def self.const_missing(n) = ($c > 30100 ? raise("boom #{n}") : ($c += 1))
        end
        def cm_e = CmE::W
        res << (begin; 200.times.map { cm_e }.size; rescue => ex; [ex.message, $c]; end)
        def cm_b(m) = m::ZZ
        res << 30.times.map { |i| cm_b(i.even? ? CmM : CmE) rescue :err }
        res << $c
        res
        "#,
    );
}

/// A private constant read through a qualified path goes to
/// `const_missing` too, and that answer is not cached either.
#[test]
fn const_missing_private_constant_not_cached() {
    run_test(
        r#"
        $c = 0
        class CmP
          X = 1
          private_constant :X
          def self.const_missing(n)
            $c += 1
          end
        end
        def cm_pr
          CmP::X
        end
        [cm_pr, cm_pr, cm_pr]
        "#,
    );
}

/// The scope of `A::B::C = v` is read like any other constant path: along
/// the ancestors, and through `const_missing`.
#[test]
fn constant_store_scope_lookup() {
    run_test_once(
        r#"
        class CsS; module A; end; end; class CsT < CsS; end
        CsT::A::B = 1
        $n = 0
        module CsO; def self.const_missing(n) = ($n += 1; Module.new); end
        CsO::Q::R = 2
        res = [CsS::A::B, $n]
        begin
          eval("class CsP; module X; end; private_constant :X; end; CsP::X::Y = 1")
        rescue NameError => e
          res << e.message
        end
        res
        "#,
    );
}

/// #2340: in `A::B::C op= v` the scope `A::B` is resolved once, for both
/// the read and the store, as in CRuby — a `const_missing` hook answering
/// it runs once.
#[test]
fn constant_path_op_assign_resolves_scope_once() {
    run_test_once(
        r#"
        $n = 0
        module CpO
          def self.const_missing(n)
            $n += 1
            Module.new
          end
        end
        res = []
        CpO::A::B ||= 5
        res << $n
        begin
          CpO::A::B &&= 5
        rescue NameError
          res << :ne
        end
        begin
          CpO::A::B += 1
        rescue NameError
          res << :ne
        end
        res << $n
        module CpK; module L; end; end
        res << (CpK::L::M ||= 1) << (CpK::L::M ||= 2) << (CpK::L::M &&= 9) << CpK::L::M
        res << (::CpK::L::N ||= 4) << (::CpK::N ||= 5) << CpK::N
        begin
          CpK::Q::R ||= 1
        rescue NameError => e
          res << e.message
        end
        def cp_f
          CpK::L::Z ||= 0
          CpK::L.send(:remove_const, :Z)
        end
        res << 30.times.map { cp_f }.uniq
        res
        "#,
    );
}
