//! `super` in a block whose `self` is not the method's receiver
//! (`o.instance_eval { super() }`, #3153): CRuby raises a TypeError when
//! that object is no instance of the class or module the method is in.

use monoruby::tests::*;

const CLASSES: &str = r##"
        class SfsA
          def foo = :a_foo
          def bar = :a_bar
          def self.cl = :a_cl
        end
        class SfsX
          def foo = :x_foo
          def bar = :x_bar
          def self.cl = :x_cl
        end
        module SfsM
          def bar(o = nil) = o ? o.instance_eval { super() } : [:m, super()]
        end
        class SfsB < SfsA
          def foo(o) = o.instance_eval { super() }
          def zsuper(o) = o.instance_eval { super }
          def nosuper(o) = o.instance_eval { super() }
          def nested(o) = o.instance_eval { [1].map { super() } }
          def evaled(o) = o.instance_eval("super()")
          def defd(o) = o.instance_eval { defined?(super) }
          alias foo2 foo
          define_method(:dm) { |o| o.instance_eval { super() } }
          def self.cl(o) = o.instance_eval { super() }
          def self.ce(o) = o.class_eval { super() }
          def self.dcl(o) = o.class_eval { defined?(super) }
        end
        class SfsC < SfsB; def foo(*) = :c_foo; end
        class SfsD < SfsA; end
        class SfsE < SfsA; include SfsM; end
        class SfsH < SfsE; end
        def report
          yield
        rescue TypeError, NameError, RuntimeError => e
          [e.class, e.message]
        end
        "##;

#[test]
fn instance_methods() {
    run_test_with_prelude(
        r##"
        b = SfsB.new
        others = [SfsX.new, SfsA.new, SfsD.new, SfsB.new, SfsC.new, 1, nil, SfsB]
        [:foo, :foo2, :zsuper, :nosuper, :nested, :evaled, :defd, :dm].map do |name|
          others.map { |o| report { b.send(name, o) } }
        end
        "##,
        CLASSES,
    );
}

#[test]
fn singleton_and_class_methods() {
    run_test_with_prelude(
        r##"
        s = SfsA.new
        def s.foo(o) = o.instance_eval { super() }
        [:cl, :ce, :dcl].map { |name|
          [SfsX, SfsA, SfsC, SfsB].map { |o| report { SfsB.send(name, o) } }
        } + [
          report { SfsB.cl(SfsB.new) },
          report { s.foo(s) },
          report { s.foo(SfsX.new) }.then { |k, m| [k, m[/.*\(expected #<Class:/]] },
        ]
        "##,
        CLASSES,
    );
}

/// The class named is the one the module was included in.
#[test]
fn module_methods() {
    run_test_with_prelude(
        r##"
        [SfsE.new, SfsH.new].map { |e|
          [SfsE.new, SfsH.new, SfsX.new, SfsA.new].map { |o| report { e.bar(o) } }
        } + [report { SfsE.new.bar }]
        "##,
        CLASSES,
    );
}

/// The error of one call is not the site's answer for the next one.
#[test]
fn one_block_in_two_classes() {
    run_test_with_prelude(
        r##"
        pr = proc { |o| o ? o.instance_eval { super() } : super() }
        k1 = Class.new { def w = :k1w; def v = :k1v }
        k2, k3 = Class.new(k1), Class.new(k1)
        k2.define_method(:w, &pr)
        k3.define_method(:v, &pr)
        err = ->(&b) { b.call rescue $!.class }
        [
          k2.new.w(nil), k3.new.v(nil),
          err.() { k2.new.w(k3.new) }, err.() { k3.new.v(k2.new) },
          k2.new.w(k2.new), k3.new.v(k3.new),
        ]
        "##,
        CLASSES,
    );
}

/// The check holds in compiled code, where the site has seen only good
/// receivers so far.
#[test]
fn compiled() {
    run_test_with_prelude(
        r##"
        def sfs_loop(b, good, bad)
          res = []
          i = 0
          while i < 400
            res << report { b.foo(i < 350 ? good : bad) }
            i += 1
          end
          res.uniq
        end
        [
          sfs_loop(SfsB.new, SfsB.new, SfsX.new),
          sfs_loop(SfsB.new, SfsC.new, SfsD.new),
          (1..200).map { |i| report { SfsB.new.defd(i > 150 ? SfsX.new : SfsB.new) } }.uniq,
        ]
        "##,
        CLASSES,
    );
}
