extern crate monoruby;
use monoruby::tests::*;

// The class a protected call is checked against is the one the method
// *entry* belongs to (CRuby's `me->defined_class`), not the class the
// body was written in (#2745): `protected :name` in a subclass, for a
// method it inherits, makes the method protected for that subclass, so a
// caller that is a kind of the superclass only is refused.

const HELPER: &str = r#"
  t = ->(&b) { begin; b.call; rescue NoMethodError => e; [e.class.to_s, e.message[0, 30]]; end }
  class PsA
    def foo = 1
    def call_foo(o) = o.foo
    def send_foo(o) = o.send(:foo)
    def psend_foo(o) = o.public_send(:foo)
    def def_foo(o) = defined?(o.foo)
    def resp_foo(o) = o.respond_to?(:foo)
    def self_foo = self.foo
    def bare_foo = foo
    def meth_foo(o) = o.method(:foo).call
    def amp_foo(o) = [o].map(&:foo)
    def safe_foo(o) = o&.foo
  end
  class PsB < PsA; protected :foo; end
  class PsC < PsB; end
  class PsD < PsB; public :foo; end
  class PsE < PsD; protected :foo; end
"#;

fn run(body: &str) {
    run_test(&format!("{HELPER}{body}"));
}

#[test]
fn checked_against_the_class_that_rescoped_the_method() {
    run(r#"
        cs = [PsA, PsB, PsC, PsD, PsE]
        cs.map { |caller| cs.map { |recv| t.() { caller.new.call_foo(recv.new) } } } +
          [t.() { PsB.new.foo }, t.() { PsD.new.foo }, t.() { PsE.new.foo }]
    "#);
}

#[test]
fn every_form_of_the_call() {
    run(r#"
        %i[call_foo send_foo psend_foo def_foo resp_foo meth_foo amp_foo safe_foo].map do |m|
          [PsA, PsB, PsC].map { |caller| [PsB, PsC, PsA].map { |recv| t.() { caller.new.send(m, recv.new) } } }
        end + [PsB.new.self_foo, PsB.new.bare_foo, PsC.new.self_foo]
    "#);
}

#[test]
fn reflection_names_the_subclass() {
    run(r#"
        [PsB.instance_method(:foo).owner, PsB.protected_instance_methods(false), PsC.protected_instance_methods(false),
         PsA.public_method_defined?(:foo), PsB.protected_method_defined?(:foo), PsD.public_method_defined?(:foo)]
    "#);
}

#[test]
fn method_of_a_module_rescoped_by_the_class_that_includes_it() {
    run(r#"
        module PsM; def bar = 2; def call_bar(o) = o.bar; end
        class PsF; include PsM; protected :bar; end
        class PsG; include PsM; end
        [PsF, PsG].map { |caller| [PsF, PsG].map { |recv| t.() { caller.new.call_bar(recv.new) } } }
    "#);
}

#[test]
fn inherited_operator_made_protected() {
    run(r#"
        class PsH; end
        class PsI < PsH
          protected :==
          def eq(o) = self == o
          def eq2(o) = o == self
          def ne(o) = o != self
        end
        i = PsI.new
        [t.() { i == 1 }, t.() { PsI.new.eq(i) }, t.() { PsI.new.eq2(i) }, t.() { PsI.new.ne(i) }, t.() { i != 1 },
         t.() { [i].include?(i) }, t.() { [i] == [i] }]
    "#);
}

#[test]
fn alias_keeps_the_class_of_the_method_it_was_made_of() {
    run(r#"
        class PsJ; def baz = 3; protected :baz; def call_qux(o) = o.qux; def call_baz(o) = o.baz; def def_qux(o) = defined?(o.qux); end
        class PsK < PsJ; alias qux baz; alias_method :baz, :baz; end
        class PsK3 < PsJ; end
        # an alias of a method the subclass only re-scoped
        class PsAl < PsB; alias qux foo; def call_qux(o) = o.qux; end
        class PsA; def call_qux(o) = o.qux; def def_qux(o) = defined?(o.qux); end
        [[PsJ, PsK, PsK3].map { |caller| [t.() { caller.new.call_qux(PsK.new) }, t.() { caller.new.call_baz(PsK.new) }, caller.new.def_qux(PsK.new)] },
         [PsA, PsB, PsAl].map { |caller| [t.() { caller.new.call_qux(PsAl.new) }, caller.new.def_qux(PsAl.new)] }]
    "#);
}

#[test]
fn alias_of_a_method_of_a_module_is_the_class_s_own() {
    run(r#"
        module PsN; def bar = 2; protected :bar; def call_bar(o) = o.bar; def call_qux(o) = o.qux; def def_qux(o) = defined?(o.qux); end
        class PsO; include PsN; alias qux bar; end
        class PsP; include PsN; end
        [PsO, PsP].map { |caller| [t.() { caller.new.call_bar(PsO.new) }, t.() { caller.new.call_qux(PsO.new) }, caller.new.def_qux(PsO.new)] }
    "#);
}

#[test]
fn method_of_a_refinement_is_checked_against_the_refined_class() {
    run_test_once(
        r#"
        class PsRc; def r = 1; end
        class PsRd < PsRc; end
        class PsRe; end
        module PsRef
          refine PsRc do
            def r = 2
            protected :r
          end
        end
        using PsRef
        class PsRc; def call_r(o) = o.r; end
        class PsRe; def call_r(o) = o.r; end
        [PsRc, PsRd, PsRe].map do |caller|
          [PsRc, PsRd].map { |recv| (caller.new.call_r(recv.new) rescue $!.class) }
        end
        "#,
    );
}

#[test]
fn body_installed_again_by_a_subclass() {
    run(r#"
        class PsQ; def v = 6; def call_v(o) = o.v; end
        class PsR < PsQ; define_method(:v, PsQ.instance_method(:v)); protected :v; end
        [PsQ, PsR].map { |caller| [PsQ, PsR].map { |recv| t.() { caller.new.call_v(recv.new) } } }
    "#);
}

#[test]
fn rescoped_in_a_singleton_class() {
    run(r#"
        o = PsA.new
        class << o; protected :foo; def me = (x = self; x.foo); end
        [(PsA.new.call_foo(o) rescue $!.class), o.call_foo(o), o.me, PsA.new.call_foo(PsA.new)]
    "#);
}

#[test]
fn superclass_redefines_or_rescopes_afterwards() {
    run(r#"
        class PsS; def zed = 4; def call_zed(o) = o.zed; end
        class PsT < PsS; protected :zed; end
        r = [PsS, PsT].map { |caller| [PsS, PsT].map { |recv| t.() { caller.new.call_zed(recv.new) } } }
        class PsS; def zed = 40; end
        r << [PsS, PsT].map { |caller| [PsS, PsT].map { |recv| t.() { caller.new.call_zed(recv.new) } } }
        class PsS; protected :zed; end
        r << [PsS, PsT].map { |caller| [PsS, PsT].map { |recv| t.() { caller.new.call_zed(recv.new) } } }
        class PsT; public :zed; end
        r << [PsS, PsT].map { |caller| [PsS, PsT].map { |recv| t.() { caller.new.call_zed(recv.new) } } }
        r << t.() { PsT.new.zed }
        class PsS; public :zed; def zed = 4; end
        r
    "#);
}

// The site is compiled while every caller may make the call; the subclass
// re-scopes the method afterwards, and the compiled call of a caller that
// is no longer allowed has to go.
#[test]
fn rescoped_after_the_site_was_compiled() {
    run(r#"
        class PsW
          def h = 1
          def run(o, n) = (s = 0; i = 0; while i < n; s += o.h; i += 1; end; s)
          def tally(o, n) = (ok = 0; ng = 0; n.times { begin; o.h; ok += 1; rescue NoMethodError; ng += 1; end }; [ok, ng])
        end
        class PsX < PsW; end
        w = PsW.new; x = PsX.new
        all = -> { [w, x].map { |c| [w, x].map { |o| [t.() { c.run(o, 400) }, c.tally(o, 400)] } } }
        r = [all.()]
        class PsX; protected :h; end
        r << all.()
        class PsW; protected :h; end
        r << all.()
        class PsX; public :h; end
        r << all.()
        class PsX; protected :h; end
        r << all.()
        class PsX; public :h; end
        class PsW; public :h; end
        r << all.()
    "#);
}

// Two changes the compiled code does not see between them: the method is
// protected before and after, and resolves to the same body, but another
// class answers for it.
#[test]
fn class_answering_for_a_protected_method_changes() {
    run(r#"
        class PsY
          def h = 1
          protected :h
          def run(o, n) = (s = 0; i = 0; while i < n; s += o.h; i += 1; end; s)
          def get(o) = o.h
          def outer(c, o, n) = (s = 0; i = 0; while i < n; s += c.get(o); i += 1; end; s)
        end
        class PsZ < PsY; end
        y = PsY.new; z = PsZ.new
        all = -> { [y, z].map { |c| [y, z].map { |o| [t.() { c.run(o, 400) }, t.() { y.outer(c, o, 400) }, t.() { z.outer(c, o, 400) }] } } }
        r = [all.()]
        class PsZ; public :h; end
        class PsZ; protected :h; end
        r << all.()
        class PsZ; remove_method :h; end
        r << all.()
    "#);
}
