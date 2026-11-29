extern crate monoruby;
use monoruby::tests::*;

// Issue #1942: `obj.extend(M)` on an object without a singleton class
// moves it to a hidden class shared by every object of its class extended
// with the same modules in the same order (`ModuleType::Extension`). The
// shared class does not refer to the object, so an extended temporary is
// collected; a real singleton class is made only when something asks for
// one. Everything here is compared with CRuby.

/// The scenario of the issue: a call site warmed up with receivers
/// extended with one module lets them die, then sees receivers extended
/// with another, whose method of the same name the compiled code must
/// not take for the first one's.
#[test]
fn extended_receivers_die_and_guards_tell_them_apart() {
    run_test(
        r##"
        require "weakref"
        module ExtA; def ext_v = :a; end
        module ExtB; def ext_v = :b; end
        class ExtNode; def initialize(i) = @i = i; def i = @i; end
        def ext_call(o) = [o.ext_v, o.i]
        refs = []
        res = []
        50.times { |i| o = ExtNode.new(i).extend(ExtA); res << ext_call(o); refs << WeakRef.new(o) }
        GC.start
        alive = refs.count(&:weakref_alive?)
        50.times { |i| res << ext_call(ExtNode.new(i).extend(ExtB)) }
        50.times { |i| res << ext_call(ExtNode.new(i).extend(ExtA, ExtB)) }
        [alive < 10, res.uniq.size, res.last(3), res[49], res[99]]
        "##,
    );
}

/// Objects extended alike are not kept alive by the extension.
#[test]
fn extended_objects_are_collected() {
    run_test_once(
        r##"
        module ExtC; def ext_c = 1; end
        class ExtLeaf; def initialize = @a = "x" * 100; end
        3.times { 2000.times { ExtLeaf.new.extend(ExtC).ext_c }; GC.start }
        ObjectSpace.each_object(ExtLeaf).count < 100
        "##,
    );
}

/// What an extended object shows of its classes, before and after a
/// singleton class is asked for.
#[test]
fn extended_object_reflection() {
    run_test_once(
        r##"
        module ExtM; def foo = :m; end
        module ExtN; def bar = :n; def foo = [:n, super]; end
        class ExtObj; def initialize = @a = 1; attr_accessor :a, :b; end
        o = ExtObj.new.extend(ExtM)
        res = []
        res << o.class << o.is_a?(ExtM) << o.instance_of?(ExtObj) << (ExtM === o)
        res << o.singleton_methods << o.singleton_methods(false) << o.methods(false)
        res << o.singleton_method(:foo).call << o.method(:foo).owner
        res << o.method(:foo).inspect.sub(/0x\h+/, "X").sub(/\) .*>/, ")>")
        res << o.to_s.sub(/0x\h+/, "X") << o.inspect.sub(/0x\h+/, "X")
        res << (begin; o.ext_zork; rescue NoMethodError => e; e.message.sub(/0x\h+/, "X"); end)
        res << ExtObj.subclasses
        res << ObjectSpace.each_object(Class).any? { |c| c < ExtObj && !c.singleton_class? }
        res << o.singleton_class.ancestors.take(3).drop(1)
        res << o.singleton_class.singleton_class?
        res << o.singleton_class.superclass
        res << o.singleton_class.attached_object.equal?(o)
        res << o.foo << o.class
        o2 = ExtObj.new.extend(ExtM).extend(ExtN)
        res << o2.foo << o2.bar << o2.singleton_methods.sort
        res << o2.singleton_class.ancestors.take(4).drop(1)
        res << (ExtObj.new.extend(ExtM).singleton_class == ExtObj.new.extend(ExtM).singleton_class)
        res
        "##,
    );
}

/// Every way of reaching an extended object's singleton class gives it a
/// real one that still has the modules.
#[test]
fn extended_object_gets_a_singleton_class_on_demand() {
    run_test_once(
        r##"
        module ExtP; def foo = :p; end
        class ExtQ; end
        res = []
        r = ExtQ.new.extend(ExtP); def r.foo = [:own, super]; res << r.foo
        r = ExtQ.new.extend(ExtP); r.define_singleton_method(:x) { :x }; res << r.x << r.singleton_methods.sort
        r = ExtQ.new.extend(ExtP); r.instance_eval { def y = :y }; res << r.y << r.singleton_methods.sort
        r = ExtQ.new.extend(ExtP); class << r; def z = [:z, foo]; end; res << r.z
        r = ExtQ.new.extend(ExtP); r.singleton_class.include(Comparable); res << r.is_a?(Comparable)
        res << ExtQ.new.extend(ExtP).is_a?(Comparable)
        mod = Module.new { def self.extended(b) = $ext_sc = b.singleton_class; def hi = :hi }
        r = ExtQ.new.extend(mod); res << r.hi << $ext_sc.equal?(r.singleton_class)
        res
        "##,
    );
}

/// Instance variables survive joining a shared class, also when the
/// layouts of the shared class and the object's class have drifted apart.
#[test]
fn extended_object_ivars() {
    run_test_once(
        r##"
        module ExtI; def get(n) = instance_variable_get(n); end
        class ExtIv; def initialize = @a = 1; end
        res = []
        r = ExtIv.new.extend(ExtI); r.instance_variable_set(:@d, 4)
        s = ExtIv.new; s.instance_variable_set(:@e, 5); s.instance_variable_set(:@f, 6); s.extend(ExtI)
        t = ExtIv.new; t.instance_variable_set(:@d, 7); t.extend(ExtI)
        res << s.instance_variables << s.get(:@e) << s.get(:@f) << s.get(:@a)
        res << r.get(:@d) << r.instance_variables << t.get(:@d) << t.instance_variables
        u = s.dup; res << u.is_a?(ExtI) << u.instance_variables << u.instance_variable_get(:@f)
        c = s.clone; res << c.is_a?(ExtI) << c.get(:@e) << c.singleton_class.include?(ExtI)
        f = ExtIv.new.extend(ExtI).freeze; fc = f.clone
        res << fc.frozen? << fc.singleton_class.frozen? << f.singleton_class.frozen?
        res << (begin; ExtIv.new.freeze.extend(ExtI); rescue => e; e.class; end)
        res
        "##,
    );
}

/// Marshal writes the extended modules of an object in a shared class
/// as it does for a singleton class, and reads them back.
#[test]
fn extended_object_marshal() {
    run_test_once(
        r##"
        module ExtMa; end
        module ExtMb; end
        class ExtMo; def initialize = @v = [1, 2]; attr_reader :v; end
        o = ExtMo.new.extend(ExtMa, ExtMb)
        d = Marshal.dump(o)
        l = Marshal.load(d)
        [d.bytes, l.singleton_class.ancestors.take(3).drop(1), l.v,
         Marshal.load(Marshal.dump([1].extend(ExtMa))).singleton_class.include?(ExtMa)]
        "##,
    );
}

/// Built-in objects and exceptions are extended through a shared class
/// too; a module included into an extending module later reaches objects
/// extended before and after.
#[test]
fn extended_builtins_and_late_include() {
    run_test_once(
        r##"
        module ExtBi; def foo = :bi; end
        module ExtLate; def late = :late; end
        res = []
        a = [1, 2].extend(ExtBi); res << a.foo << a.class << a.map { _1 * 2 } << (a + [3])
        s = +"ab"; s.extend(ExtBi); res << s.foo << s.class << (s + "c")
        h = {a: 1}.extend(ExtBi); res << h.foo << h[:a]
        e = (raise "x" rescue $!); e.extend(ExtBi); res << e.foo << e.class << e.message
        before = Object.new.extend(ExtBi)
        ExtBi.include(ExtLate)
        res << before.late << Object.new.extend(ExtBi).late
        k = Class.new { include ExtBi }
        res << k.new.extend(ExtBi).singleton_class.ancestors.count(ExtBi)
        res
        "##,
    );
}

/// A callee that extends an object its compiled caller has proved the
/// class of (see `doc/singleton_class_facts.md`).
#[test]
fn extend_in_callee_under_class_proof() {
    run_test(
        r##"
        module ExtR; def size = :ext; end
        class ExtS; def size = :plain; end
        def ext_h(o, i) = (o.extend(ExtR) if i == 30)
        def ext_g(i)
          o = ExtS.new
          a = o.size
          ext_h(o, i)
          [a, o.size]
        end
        res = []
        40.times { |i| res << ext_g(i) }
        res.uniq
        "##,
    );
}
