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

/// Compares `code` run on a copy that `dup` and one that `clone` makes.
fn run_on_copies(code: &str, prelude: &str) {
    for op in ["dup", "clone"] {
        let code = code.replace("COPY", op);
        run_test_with_prelude_rounds(&code, prelude, 1);
    }
}

/// The body of a method of the copy sees the constants and the class
/// variables of the copy (#3224).
#[test]
fn the_methods_of_a_copy_have_its_scope() {
    run_on_copies(
        r#"
        c = CV.COPY
        c.send(:remove_const, :K)
        c.const_set(:K, :copy)
        o, i = CV.new, c.new
        i.setx(5)
        nest = ->(l) { l.map { |m| m.equal?(c) ? :copy : m.equal?(c.singleton_class) ? :meta : m.to_s } }
        i.mkdef
        i.newk
        res = [
          [o.x, i.x, c.class_variable_get(:@@n), CV.class_variable_get(:@@n)],
          [o.k, i.k, i.k2, i.send(:prot), i.pr.call, i.lit, i.cd, i.bk],
          [i.blk, o.blk, i.ev, o.ev, i.bnd.eval("[K, @@n]")],
          [nest[i.nest], nest[o.nest], nest[c.cnest], nest[c.snest], nest[CV.cnest]],
          [i.made, c.method_defined?(:made, false), CV.method_defined?(:made, false)],
          [c.const_defined?(:ZZ, false), CV.const_defined?(:ZZ, false)],
          # These keep the scope of the original.
          [c.sk, c.sn, c.ck, c.csk, c.cn, i.dk, i.dn],
        ]
        d = c.dup
        d.send(:remove_const, :K)
        d.const_set(:K, :two)
        res << [d.new.k, i.k, o.k, Class.new(d).new.k]
        res << [i.method(:k).owner.equal?(c), i.method(:k) == o.method(:k),
                i.method(:k).source_location == o.method(:k).source_location]
        res
        "#,
        r#"
        class B0; @@b = :b0; BK = :b0; end
        class CV < B0
          @@n = 1
          K = :orig
          def setx(v); @@n = v; end
          def x = @@n
          def k = K
          alias k2 k
          def nest = Module.nesting
          def blk = [1].map { [K, @@n] }
          def ev = eval("[K, @@n]")
          def bnd = binding
          def mkdef; def made = K; end
          def cd = defined?(@@n)
          def newk = eval("ZZ = 1")
          def bk = [BK, @@b]
          def pr = proc { K }
          def lit = "a#{K}"
          def self.sk = K
          def self.sn = @@n
          def self.snest = Module.nesting
          class << self
            SK = :s
            def ck = K
            def csk = SK
            def cn = @@n
            def cnest = Module.nesting
          end
          define_method(:dk) { K }
          define_method(:dn) { @@n }
          protected def prot = K
        end
        "#,
    );
}

/// Every kind of parameters and body once more, in the copy.
#[test]
fn the_bodies_of_a_copy() {
    run_on_copies(
        r#"
        b = A.COPY
        b.send(:remove_const, :V)
        b.const_set(:V, 7)
        res = [A, b].map do |c|
          i = c.new
          500.times { i.big; i.rec(1) }
          [i.r(k: 1), i.o(1, 2), i.o(1, 2, 3, 4, k: 5, z: 1) { 9 }, i.y { |v| v },
           i.fw(1, 2, 3, q: 1) { 3 }, i.ano(1, 2, j: 1) { 4 }, i.rec(50), i.ens { 5 },
           i.instance_variable_get(:@z), (i.raise_ rescue $!.message), i.big, i.lam[1],
           i.nested, i.cc, (i.sup rescue $!.class), i.bt, i.respond_to?(:priv), i.vis, i.id(3),
           i.method(:o).arity, i.method(:o).parameters]
        end
        # A constant that changes after the body ran.
        i = b.new
        b.send(:remove_const, :V)
        b.const_set(:V, 8)
        res << [i.rec(0), A.new.rec(0)]
        # One that is made private, and a method that is taken away.
        A.private_constant :V
        d = A.COPY
        d.send(:undef_method, :y)
        res << [d.new.rec(1), (d::V rescue $!.class), (d.new.y { 1 } rescue $!.class), A.new.y { 1 }]
        # A copy of a method that itself was never called.
        res << A.COPY.dup.new.lam[1]
        res
        "#,
        r#"
        class A
          V = 1
          ruby2_keywords def r(*a) = [V, Hash.ruby2_keywords_hash?(a.last)]
          def o(a, b = V, *c, d, k: V, **o, &blk) = [a, b, c, d, k, o, blk&.call]
          def y = yield(V)
          def fw(...) = o(...)
          def ano(*, **, &) = o(*, **, &)
          def rec(n) = n == 0 ? V : rec(n - 1)
          def ens; yield; ensure; @z = V; end
          def raise_ = raise(ArgumentError, "x#{V}")
          def big = (1..20).sum { |i| i * V }
          def lam = ->(x) { x + V }
          def nested; self.class.class_eval { def inner = V }; inner; end
          def cc; class << self; def s1 = V; end; s1; end
          def sup = super
          def bt = caller_locations(0, 1)[0].lineno
          def id(x) = x
          private def priv = V
          def vis = priv
        end
        "#,
    );
}

/// The scope of a module, of what an `eval` or a refinement defined, and of
/// an object's singleton class.
#[test]
fn the_scope_of_other_copies() {
    run_on_copies(
        r#"
        set = ->(c, k) { c.send(:remove_const, k); c.const_set(k, 2) }
        res = []
        m = M.COPY
        set[m, :K]
        res << [Object.new.extend(m).k, Object.new.extend(M).k, m.f, M.f]
        e = Class.new
        e.class_eval("K = 1; def k = K")
        d = e.COPY
        set[d, :K]
        res << [d.new.k, e.new.k]
        d = Outer::In.COPY
        set[d, :K]
        res << [d.new.a, d.new.nest.size, d.new.nest[1]]
        d = Sub.COPY
        set[d, :K]
        res << [d.new.s, Sub.new.s]
        d = Pre.COPY
        set[d, :K]
        res << [d.new.s, Pre.new.s]
        res << U::X.COPY.new.twice
        Cv.class_variable_set(:@@c, 0)
        d = Cv.COPY
        i = d.new
        500.times { i.inc }
        Cv.new.inc
        res << [d.class_variable_get(:@@c), Cv.class_variable_get(:@@c)]
        o = Object.new
        class << o
          K = 1
          def k = K
          def nest = Module.nesting
        end
        d = o.clone
        set[d.singleton_class, :K]
        res << [d.k, o.k, d.nest == [d.singleton_class], o.nest == [o.singleton_class]]
        res
        "#,
        r#"
        module M; K = 1; def k = K; module_function def f = K; end
        module Outer
          OK = 1
          class In; K = 1; def a = [OK, K]; def nest = Module.nesting; end
        end
        class Sup; def s = :sup; end
        class Sub < Sup; K = 1; def s = [K, super]; end
        class Pre; K = 1; def s = K; prepend(Module.new { def s = [super] }); end
        module R; refine(Integer) { def twice = self * 2 }; end
        module U; using R; class X; def twice = 21.twice; end; end
        class Cv; @@c = 0; def inc = @@c += 1; end
        "#,
    );
}

/// `Coverage` counts the methods of a copy as methods of their own, on the
/// lines and the branches of the original's, called or not.
#[test]
fn coverage_of_a_copy() {
    run_test_once(
        r##"
        require "coverage"
        Coverage.start(lines: true, branches: true, methods: true, eval: true)
        eval(<<~'RUBY', TOPLEVEL_BINDING, "copy_cov.rb", 1)
          class CopyCov
            K = 1
            def a(x)
              if x
                K
              else
                2
              end
            end
            def never = K
          end
          $copy_cov = CopyCov.dup
          CopyCov.new.a(1)
          3.times { $copy_cov.new.a(1) }
          $copy_cov.new.a(nil)
        RUBY
        r = Coverage.result["copy_cov.rb"]
        [r[:lines], r[:branches],
         r[:methods].map { |k, v| [k[0].equal?($copy_cov) ? :copy : k[0].inspect, *k[1..], v] }.sort_by(&:inspect)]
        "##,
    );
}

/// The `def`s of a source that is not UTF-8 are not found again: the copy
/// shares the bodies.
#[test]
fn a_copy_of_a_class_in_another_encoding() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_class_copy_#{$$}.rb"
        File.binwrite(path, "# encoding: euc-jp\nclass CopyEuc; K = '\xA4\xA2'; def k = K + '\xA4\xA4'; end\n".b)
        load path
        File.delete(path)
        r = CopyEuc.dup.new.k
        [r.bytes, r.encoding.to_s]
        "##,
    );
}
