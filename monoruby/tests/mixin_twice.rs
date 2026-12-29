//! `include` / `prepend` into a module reaches every copy of it that is in
//! an ancestor chain, not only one per class (#3227).

extern crate monoruby;
use monoruby::tests::*;

/// Fresh modules and classes for each round; `show` names them.
const PRELUDE: &str = r##"
    class MixinLab
      def initialize = @names = {}.compare_by_identity
      def m(*names) = names.map { |n| Module.new.tap { @names[it] = n } }
      def k(name, s = Object, &b) = Class.new(s, &b).tap { @names[it] = name }
      def show(*cs) = cs.map { |c| c.ancestors.take_while { it != Object }.map { @names[it] || :singleton } }
    end
"##;

#[test]
fn a_module_that_is_in_a_class_twice() {
    run_test_with_prelude(
        r##"
        r = []
        l = MixinLab.new
        m, m2, m3 = l.m(:M, :M2, :M3)
        e = l.k(:E) { include m }
        f = l.k(:F, e) { prepend m }
        g = l.k(:G) { include m; prepend m }
        m.include m2
        r << l.show(f, g, m)
        m.prepend m3
        r << l.show(f, g, m)
        r
        "##,
        PRELUDE,
    );
}

#[test]
fn super_reaches_what_was_mixed_in() {
    run_test_with_prelude(
        r##"
        m = Module.new { def z = [:m, *super] }
        m2 = Module.new { def z = [:m2, *(super rescue nil)] }
        m3 = Module.new { def z = [:m3, *super] }
        f = Class.new(Class.new { include m }) { prepend m }
        g = Class.new { include m; prepend m }
        fo, go = f.new, g.new
        before = [(fo.z rescue :none), (go.z rescue :none)]
        m.include m2
        mid = [fo.z, go.z]
        m.prepend m3
        [before, mid, fo.z, go.z, f.new.z]
        "##,
        PRELUDE,
    );
}

/// Which copies see the module depends on the order the classes were made
/// in, as in CRuby (`rb_include_module` walks the subclasses newest first).
#[test]
fn the_order_of_the_mixins() {
    run_test_with_prelude(
        r##"
        r = []
        l = MixinLab.new
        m, m2, m3 = l.m(:M, :M2, :M3)
        f = l.k(:F) { prepend m }
        g = l.k(:G) { prepend m; include m }
        e = l.k(:E)
        h = l.k(:H, e) { prepend m }
        e.include m
        m.include m2
        r << l.show(f, g, h)
        m.prepend m3
        r << l.show(f, g, h)

        a, z, b = l.m(:A, :Z, :B)
        b.include z
        b.include a
        e = l.k(:E) { include a }
        f = l.k(:F, e) { include b }
        r << l.show(f, e)
        r
        "##,
        PRELUDE,
    );
}

#[test]
fn modules_in_modules() {
    run_test_with_prelude(
        r##"
        r = []
        l = MixinLab.new
        m, n, x, y, x2, y2, y3 = l.m(:M, :N, :X, :Y, :X2, :Y2, :Y3)
        n.include m
        c = l.k(:C) { include n }
        d = l.k(:D) { prepend n }
        m.include x
        r << l.show(c, d, n)
        m.prepend y
        r << l.show(c, d, n)
        x.include x2
        r << l.show(c, d, n, m)
        y.include y2
        r << l.show(c, d, n, m)
        y.prepend y3
        r << l.show(c, d, n, m)

        m, a1, a2, a3 = l.m(:M, :A1, :A2, :A3)
        a1.include a2
        a2.include a3
        a1.include a3
        c = l.k(:C) { include m; include a2 }
        d = l.k(:D, c) { include m }
        j = l.k(:J) { include a2; include m }
        s = l.k(:S) { include a2 }
        t = l.k(:T, s) { include m }
        m.include a1
        r << l.show(c, d, j, s, t)
        r
        "##,
        PRELUDE,
    );
}

#[test]
fn a_superclass_that_has_the_module() {
    run_test_with_prelude(
        r##"
        r = []
        l = MixinLab.new
        m, x = l.m(:M, :X)
        c = l.k(:C) { include m }
        d = l.k(:D, c) { include x }
        m.include x
        r << l.show(c, d)
        m, x, k = l.m(:M, :X, :K)
        c = l.k(:C)
        d = l.k(:D, c) { prepend m }
        c.include x
        m.prepend x
        r << l.show(c, d)
        x.include k
        r << l.show(c, d, m)
        r
        "##,
        PRELUDE,
    );
}

#[test]
fn singleton_classes_and_copies() {
    run_test_with_prelude(
        r##"
        r = []
        l = MixinLab.new
        m, p, x = l.m(:M, :P, :X)
        o = Object.new.extend(m)
        q = Object.new
        q.singleton_class.include m
        m.prepend p
        r << l.show(o.singleton_class, q.singleton_class)
        m.include x
        r << l.show(o.singleton_class, q.singleton_class)

        m, x, y = l.m(:M, :X, :Y)
        c = l.k(:C) { include m; prepend m }
        copy = c.dup
        m.include x
        m.prepend y
        r << l.show(c)
        r << l.show(copy)

        m, x, y = l.m(:M, :X, :Y)
        m.extend m
        m.include x
        m.prepend y
        r << m.singleton_class.ancestors.include?(x) << m.singleton_class.ancestors.include?(y)
        r
        "##,
        PRELUDE,
    );
}
