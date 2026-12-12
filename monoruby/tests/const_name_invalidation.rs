extern crate monoruby;
use monoruby::tests::*;

// A compiled unit's const guard fails only when a constant whose name its
// folds involve changes (or a lookup chain is reshaped), not on every
// constant definition anywhere. These check that the folds that *must*
// be dropped still are.

#[test]
fn folded_constant_follows_its_own_name_only() {
    run_test_once(
        r#"
        module CniA
          X = 1
          module Inner
            V = :inner
          end
        end
        def cni_x = CniA::X
        def cni_v = CniA::Inner::V
        r = []
        120.times do |i|
          # Unrelated names: the folds above stand.
          Object.const_set("CniUnrelated#{i}", i)
          if i % 30 == 29
            CniA.send(:remove_const, :X)
            CniA.const_set(:X, i)
          end
          if i == 90
            CniA::Inner.send(:remove_const, :V)
            CniA::Inner.const_set(:V, :redefined)
          end
          r << cni_x << cni_v
        end
        r.uniq
        "#,
    );
}

#[test]
fn folded_constant_sees_an_inner_definition_of_the_same_name() {
    run_test_once(
        r#"
        CNI_Y = :outer
        module CniB
          def self.y = CNI_Y
        end
        r = []
        100.times do |i|
          CniB.const_set(:CNI_Y, :inner) if i == 70
          r << CniB.y
        end
        r.uniq
        "#,
    );
}

#[test]
fn folded_constant_sees_an_include() {
    run_test_once(
        r#"
        CNI_Z = :top
        module CniM
          CNI_Z = :from_module
        end
        class CniC
          def z = CNI_Z
        end
        o = CniC.new
        r = []
        100.times do |i|
          CniC.include(CniM) if i == 70
          r << o.z
        end
        r.uniq
        "#,
    );
}

/// #2468: `private_constant` / `public_constant` / `deprecate_constant`
/// change how a cached reference must behave.
#[test]
fn constant_visibility_change_drops_the_caches() {
    run_test_once(
        r#"
        class CniP
          X = 1
        end
        def cni_p = CniP::X
        r = []
        60.times { r << cni_p }
        CniP.send(:private_constant, :X)
        3.times { r << (cni_p rescue $!.class) }
        CniP.send(:public_constant, :X)
        3.times { r << cni_p }
        r.uniq
        "#,
    );
    run_test_once(
        r#"
        $cni_w = []
        cni_err = Object.new
        def cni_err.write(*a) = ($cni_w << a.join.sub(/\A.*?warning: /, "")).size
        $stderr = cni_err
        Warning[:deprecated] = true
        class CniD
          X = 1
        end
        def cni_d = CniD::X
        60.times { cni_d }
        CniD.deprecate_constant(:X)
        3.times { cni_d }
        Warning[:deprecated] = false
        $stderr = STDERR
        $cni_w
        "#,
    );
}

/// #2470: a `class` / `module` body that defines a constant shadowing an
/// outer one must drop the caches that resolved to the outer constant,
/// in the interpreter and in compiled code alike.
#[test]
fn class_body_shadowing_an_outer_constant_drops_the_caches() {
    run_test_once(
        r#"
        CniShadowA = 1
        CniShadowB = 2
        module CniShadow
          def self.a = CniShadowA
          def self.b = CniShadowB
        end
        r = []
        100.times do |i|
          if i == 40
            module CniShadow; module CniShadowA; end; end
          end
          if i == 80
            module CniShadow; class CniShadowB; end; end
          end
          r << CniShadow.a << CniShadow.b
        end
        # An interpreted reference too: the first read fills the cache.
        CniShadowC = 3
        module CniShadow2
          def self.c = CniShadowC
        end
        r << CniShadow2.c
        module CniShadow2; class CniShadowC; end; end
        r << CniShadow2.c
        r.uniq.map(&:to_s)
        "#,
    );
}
