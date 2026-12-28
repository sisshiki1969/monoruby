//! `Module#dup` / `#clone`: a class of its own with everything the original
//! has.

use monoruby::tests::*;

/// A class with an instance variable, a class variable, a constant, a
/// singleton class with contents of its own, an `extend` and a `prepend`.
const FOO: &str = r##"
    module Ext; def ext = :ext; end
    module Pre; def m = [:pre, super]; end
    class Foo
      include Comparable
      attr_accessor :v
      K = 1
      @@cv = 5
      @ci = [1]
      class << self
        attr_accessor :ci
        def s = :s
        SC = 2
      end
      def m = :m
      protected def prot = 1
      private def priv = 2
    end
    Foo.extend Ext
    class Sub < Foo
      prepend Pre
      def m = [:sub, super]
      def self.s = [:sub, super]
    end
    def attempt
      yield
    rescue Exception => e
      [e.class, e.message]
    end
"##;

fn check(code: &str) {
    run_test_with_prelude_rounds(code, FOO, 1);
}

#[test]
fn a_copy_has_what_the_original_has() {
    check(
        r##"
        %i[clone dup].flat_map do |op|
          c = Foo.send(op)
          o = c.new
          o.v = 1
          s = Sub.send(op)
          [
            c.name, c.class, c == Foo, c.superclass, c.include?(Comparable),
            o.m, o.v, o.is_a?(Foo), o.class == c,
            c.s, c.ext, c.ci, c.ci.equal?(Foo.ci), c::K, c.singleton_class::SC,
            c.class_variables, c.instance_method(:m).owner == c,
            c.method(:s).owner == c.singleton_class,
            attempt { o.priv }[0], attempt { o.prot }[0],
            c.instance_methods(false).sort,
            s.new.m, s.s, s.ancestors.size, s.ancestors[0], s.superclass,
          ]
        end
        "##,
    );
}

#[test]
fn a_copy_is_apart_from_the_original() {
    check(
        r##"
        res = %i[clone dup].flat_map do |op|
          c = Foo.send(op)
          c.define_method(:y) { 2 }
          class << c; def zz = 1; end
          c.const_set(:Z, 1)
          c.class_variable_set(:@@cv, 6)
          c.ci = 3
          c.include(Enumerable)
          c.prepend(Pre)
          [
            Foo.method_defined?(:y), Foo.respond_to?(:zz), Foo.const_defined?(:Z),
            Foo.class_variable_get(:@@cv), Foo.ci, Foo.include?(Enumerable),
            Foo.new.m, c.new.m, c.new.y, c.zz, c.ci,
          ]
        end
        # A module that is mixed in later goes to the one it was given to.
        a = Class.new { include Comparable; prepend Pre; def m = 0 }
        b = a.clone
        b.include(Enumerable)
        res << a.include?(Enumerable) << b.new.m << b.ancestors.size - a.ancestors.size
        x = Class.new
        y = Class.new(x)
        z = [y.clone, y.dup]
        res << x.subclasses.size
        Named = Foo.clone
        res << Named.name << Foo.name
        "##,
    );
}

/// Structs, Data and exceptions, whose classes keep what they need in
/// hidden instance variables, and the built-in classes.
#[test]
fn copies_of_built_in_classes() {
    check(
        r##"
        S = Struct.new(:a, :b)
        D = Data.define(:a)
        res = %i[clone dup].flat_map do |op|
          s, d, e = S.send(op), D.send(op), Class.new(NameError).send(op)
          str = String.send(op)
          x = e.new("m", :nm, receiver: 3)
          m = Comparable.send(op)
          [
            s.name, s.new(1, 2).to_a, s.members, d.new(a: 1).a, d.members,
            x.message, x.name, x.receiver, (begin; raise e, "x"; rescue e => r; r.message; end),
            str.new("a"), str.new("a").class == str, str.superclass,
            Array.send(op).new(2), Hash.send(op).new(3)[1], Integer.send(op).name,
            m.name, m.class, m.instance_methods.sort == Comparable.instance_methods.sort,
            attempt { BasicObject.send(op) }, attempt { Foo.singleton_class.send(op) },
          ]
        end
        r = nil
        Module.new { r = refine(String) {} }
        res << r.clone.class << r.clone.target << r.dup.class
        "##,
    );
}

#[test]
fn a_clone_and_freeze() {
    check(
        r##"
        f = Class.new.freeze
        g = Class.new
        c = f.clone(freeze: false)
        c.define_method(:x) { 1 }
        [
          f.clone.frozen?, f.dup.frozen?, c.frozen?, f.clone(freeze: true).frozen?,
          g.clone.frozen?, g.clone(freeze: true).frozen?, g.clone(freeze: nil).frozen?,
          c.new.x, f.clone.singleton_class.frozen?,
          attempt { f.clone.define_method(:x) { 1 } }[0], attempt { g.clone(freeze: 1) },
        ]
        "##,
    );
}

#[test]
fn the_copy_hooks_of_a_class() {
    check(
        r##"
        $log = []
        class H
          class << self
            def initialize_copy(o) = ($log << [:copy, o.equal?(H)]; super)
            def initialize_clone(o, **k) = ($log << [:clone, k]; super)
            def initialize_dup(o) = ($log << :dup; super)
          end
        end
        H.clone
        H.clone(freeze: true)
        H.dup
        class Mod < Module
          attr_accessor :q
          def initialize_copy(o) = (super; @q = [:copied, o.q])
        end
        m = Mod.new
        m.q = 1
        n = Mod.new { def self.a = 1 }
        [$log, m.clone.q, m.dup.q, m.clone.class, n.clone.a, n.clone.class]
        "##,
    );
}

/// The singleton class of an ordinary object is copied the same way.
#[test]
fn a_clone_keeps_a_prepend_of_the_singleton_class() {
    check(
        r##"
        a = Object.new
        class << a
          prepend Pre
          include Ext
          def m = 1
        end
        b = a.clone
        def b.other = 1
        [a.m, b.m, b.ext, a.respond_to?(:other), b.singleton_class.include?(Pre)]
        "##,
    );
}
