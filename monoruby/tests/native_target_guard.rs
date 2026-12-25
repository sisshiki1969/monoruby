//! A call site that has seen several receiver classes and one builtin that
//! needs none of them (`JitContext::native_target_call`): `nil?`, `is_a?`,
//! `class`, `frozen?`, … ask the receiver's class only whether it still
//! calls the builtin, and `respond_to?(:name)` looks the class up in a
//! table of answers.
//!
//! What is answered without a call here is decided by method tables, so the
//! scripts change those behind the back of the compiled code, and are
//! compared with CRuby.

extern crate monoruby;
use monoruby::tests::*;

/// Two classes, four, and more than any class guard takes, every kind of
/// receiver among them: the same code serves all of them.
#[test]
fn every_kind_of_receiver() {
    run_test(
        r##"
        module Mark; end
        sub = Class.new(Array)
        single = "single"
        def single.foo = 1
        all = [
          1, 2**70, 1.5, 1e300, nil, true, false, :sym, "str", "fz".freeze, single, [], sub.new,
          {}, 1..2, Object.new, Object.new.extend(Mark), Object, Mark, 3r, 2i, ->{},
        ] + 12.times.map { |n| Class.new { include Comparable if n.even? }.new }
        def nil_p(o) = (r = o.nil?)
        def is_a(o) = (r = o.is_a?(Comparable))
        def is_int(o) = (r = o.kind_of?(Integer))
        def inst(o) = (r = o.instance_of?(Array))
        def inst_i(o) = (r = o.instance_of?(Integer))
        def inst_f(o) = (r = o.instance_of?(Float))
        def inst_m(o) = (r = o.instance_of?(Comparable))
        def frozen(o) = (r = o.frozen?)
        def cls(o) = (r = o.class)
        def same(o, x) = (r = o.equal?(x))
        def not_(o) = (r = !o)
        def resp(o) = (r = o.respond_to?(:each))
        def resp2(o) = (r = o.respond_to?(:foo, true))
        res = []
        [2, 4, all.size].each do |n|
          objs = all.first(n)
          i = 0
          while i < 1500
            o = objs[i % n]
            a = [nil_p(o), is_a(o), is_int(o), inst(o), inst_i(o), inst_f(o), inst_m(o), frozen(o),
                 cls(o).to_s.sub(/0x\h+/, ""), same(o, o), same(o, nil), not_(o), resp(o), resp2(o)]
            res << a if i < n || i > 1500 - n
            i += 1
          end
        end
        res
        "##,
    );
}

/// The answer decides a branch (both ways, alone and in `&&` / `||`), is
/// thrown away, or outlives the branch it decides.
#[test]
fn every_use_of_the_answer() {
    run_test(
        r##"
        sub = Class.new(Hash)
        objs = [1, "s", nil, :a, 1.5, [], {}, sub.new, true, false, 2**70, 1..2, Object.new]
        def branch(o)
          a = o.nil? ? 1 : 2
          b = if o.is_a?(Numeric) then 1 else 2 end
          c = 0
          c = 1 unless o.instance_of?(Hash)
          d = o.instance_of?(Array) || o.instance_of?(Hash) ? 1 : 2
          e = o.respond_to?(:each) && o.is_a?(Enumerable) ? 1 : 2
          f = (r = o.instance_of?(Hash)) ? [1, r] : [2, r]
          g = o.frozen? ? 1 : 2
          [a, b, c, d, e, f, g]
        end
        def discard(o)
          o.nil?; o.is_a?(String); o.instance_of?(String); o.class; o.respond_to?(:each)
          :done
        end
        res = Hash.new(0)
        i = 0
        while i < 1300
          o = objs[i % objs.size]
          res[[o.class.to_s.sub(/0x\h+/, ""), branch(o), discard(o)]] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// A class (or one object) with a method of its own among the receivers:
/// from the start, so that the site is a dispatch, and only once the site
/// is compiled, so that it leaves and is compiled again.
#[test]
fn a_method_of_its_own_is_called() {
    run_test(
        r##"
        own = Class.new do
          def nil? = :own_nil
          def is_a?(k) = [:own_is_a, k]
          def instance_of?(k) = [:own_instance_of, k]
          def class = :own_class
          def frozen? = :own_frozen
          def respond_to?(n, p = false) = [:own_respond_to, n, p]
          def equal?(o) = :own_equal
          def ! = :own_not
        end
        single = Object.new
        def single.nil? = :single_nil
        def single.is_a?(k) = :single_is_a
        def single.respond_to?(*a) = [:single_respond_to, a]
        mod = Module.new { def nil? = [:mod, super]; def is_a?(k) = [:mod, super] }
        ext = Object.new.extend(mod)
        pre = Class.new { prepend mod }.new
        base = [1, "s", nil, :a, 1.5, [], {}]
        res = [true, false].map do |late|
          probe = Object.new
          probe.instance_eval <<~RUBY
            def self.a(o) = (r = o.nil?)
            def self.b(o) = (r = o.is_a?(String))
            def self.c(o) = (r = o.instance_of?(String))
            def self.d(o) = (r = o.class)
            def self.e(o) = (r = o.frozen?)
            def self.f(o) = (r = o.respond_to?(:upcase))
            def self.g(o) = (r = o.equal?(nil))
            def self.h(o) = (r = !o)
          RUBY
          seen = []
          objs = late ? base : base + [own.new, single, ext, pre]
          i = 0
          while i < 1200
            objs = base + [own.new, single, ext, pre] if i == 600
            o = objs[i % objs.size]
            x = [probe.a(o), probe.b(o), probe.c(o), probe.d(o), probe.e(o), probe.f(o),
                 probe.g(o), probe.h(o)].map { |y| y.to_s.sub(/0x\h+/, "") }
            seen << x if i < 11 || (600...611) === i || i > 1180
            i += 1
          end
          seen
        end
        res
        "##,
    );
}

/// Definitions made after the site is compiled, on classes it has seen: in
/// the class, in a module it includes, by a `prepend`, on `Object`, and
/// taken back again.
#[test]
fn definitions_after_the_site_is_compiled() {
    run_test_once(
        r##"
        module M; end
        class A; include M; end
        class B; end
        class C < B; end
        def nil_p(o) = (r = o.nil?)
        def is_a(o) = (r = o.is_a?(Comparable))
        def inst(o) = (r = o.instance_of?(B))
        def resp(o) = (r = o.respond_to?(:zork))
        def resp_all(o) = (r = o.respond_to?(:zork, true))
        $objs = [A.new, B.new, C.new, 1, "s", nil, :a, 1.5, [], true, false]
        $res = []
        def round
          i = 0
          last = nil
          while i < 330
            last = [] if i % 11 == 0
            o = $objs[i % 11]
            last << [nil_p(o), is_a(o), inst(o), resp(o), resp_all(o)]
            i += 1
          end
          $res << last
        end
        round
        class A; def nil? = :a; end
        round
        module M; def zork = 1; def is_a?(k) = :m; end
        round
        class B; include Comparable; private def zork = 1; end
        round
        class C; prepend(Module.new { def nil? = :c; def zork = 2 }); end
        round
        class A; remove_method :nil?; end
        round
        class B; def respond_to_missing?(n, all) = n == :zork; end
        round
        class C; undef_method :zork; end
        round
        class Object; def zork = 0; end
        round
        class Object; private :zork; end
        round
        class Object; undef_method :zork; end
        round
        $res
        "##,
    );
}

/// The classes of the immediates are checked when the site is compiled, and
/// not again: a definition there has to throw the code away.
#[test]
fn definitions_on_the_classes_of_immediates() {
    run_test_once(
        r##"
        def nil_p(o) = (r = o.nil?)
        def is_a(o) = (r = o.is_a?(Enumerable))
        def cls(o) = (r = o.class)
        def resp(o) = (r = o.respond_to?(:zork))
        $objs = [1, "s", nil, :a, 1.5, true, false, [], 2**70, 1e300]
        $res = []
        def round
          i = 0
          last = nil
          while i < 300
            last = [] if i % 10 == 0
            o = $objs[i % 10]
            last << [nil_p(o), is_a(o), cls(o), resp(o)]
            i += 1
          end
          $res << last
        end
        round
        class Integer; def nil? = :int; end
        round
        class Integer; remove_method :nil?; end
        class Symbol; include Enumerable; def zork = 1; end
        round
        class NilClass; def nil? = :nil; def class = :nil_class; end
        round
        class TrueClass; def zork = 1; end
        round
        class FalseClass; def zork = 1; end
        round
        class Float; def is_a?(k) = :float; end
        round
        $res
        "##,
    );
}

/// `respond_to?`: every visibility, `include_all` given as a literal and
/// not, a name that is not a literal, and the three kinds of
/// `respond_to_missing?` (the default, one that returns a constant, one
/// that has to run).
#[test]
fn respond_to() {
    run_test(
        r##"
        ks = [
          Class.new { def m = 1 },
          Class.new { private def m = 1 },
          Class.new { protected def m = 1 },
          Class.new { def respond_to_missing?(n, all) = true },
          Class.new { def respond_to_missing?(n, all) = false },
          Class.new { def respond_to_missing?(n, all) = [n, all] == [:m, true] },
          Class.new { def respond_to_missing?(n, all) = (@n = (@n || 0) + 1) > 20 },
          Class.new { def m = 1; undef_method :m },
          Class.new,
        ]
        def none(o) = (r = o.respond_to?(:m))
        def f(o) = (r = o.respond_to?(:m, false))
        def t(o) = (r = o.respond_to?(:m, true))
        def n(o) = (r = o.respond_to?(:m, nil))
        def v(o, all) = (r = o.respond_to?(:m, all))
        def name(o, m) = (r = o.respond_to?(m))
        def str(o) = (r = o.respond_to?("m"))
        # The first five answer from their class alone, the rest do not.
        res = [ks.first(5), ks].map do |classes|
          objs = classes.map(&:new) + [1, nil, true, false, "s"]
          seen = Hash.new(0)
          i = 0
          while i < 1400
            o = objs[i % objs.size]
            seen[[i % objs.size, none(o), f(o), t(o), n(o), v(o, i.even?), name(o, :m),
                  name(o, :to_s), str(o)]] += 1
            i += 1
          end
          seen.to_a
        end
        res
        "##,
    );
}

/// The caller inlined into others that ask about different names: one call
/// site, one table for each name.
#[test]
fn a_name_that_comes_with_the_caller() {
    run_test(
        r##"
        def ask(o, name) = o.respond_to?(name)
        def each_p(o) = (r = ask(o, :each))
        def upcase_p(o) = (r = ask(o, :upcase))
        def kind(o, k) = o.is_a?(k)
        def int_p(o) = (r = kind(o, Integer))
        def enum_p(o) = (r = kind(o, Enumerable))
        objs = [1, "s", nil, :a, 1.5, [], {}, 1..2, true, Object.new]
        res = Hash.new(0)
        i = 0
        while i < 1500
          o = objs[i % objs.size]
          res[[o.class, each_p(o), upcase_p(o), int_p(o), enum_p(o)]] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// Receivers without the builtin at all: a `BasicObject`, whose class has
/// a `method_missing` or none, reaching a site compiled without it.
#[test]
fn a_receiver_without_the_method() {
    run_test(
        r##"
        proxy = Class.new(BasicObject) { def method_missing(n, *a) = [:missing, n, a] }
        bare = Class.new(BasicObject)
        priv = Class.new { private def nil? = true }
        def nil_p(o) = (r = o.nil?)
        def is_a(o) = (r = o.is_a?(String))
        def resp(o) = (r = o.respond_to?(:foo))
        base = [1, "s", nil, :a, []]
        try = ->(&b) { b.call rescue $!.class }
        res = []
        i = 0
        while i < 1000
          objs = i < 500 ? base : base + [proxy.new, bare.new, priv.new]
          o = objs[i % objs.size]
          x = [try.() { nil_p(o) }, try.() { is_a(o) }, try.() { resp(o) }]
          res << x if i < 5 || i >= 984
          i += 1
        end
        res
        "##,
    );
}

/// A refinement active at the site decides for it, on classes the method
/// tables say nothing about.
#[test]
fn a_refined_site() {
    run_test_once(
        r##"
        module Ref
          refine(String) { def nil? = :refined; def is_a?(k) = :refined }
        end
        def plain(o) = (r = [o.nil?, o.is_a?(Integer), o.respond_to?(:upcase)])
        using Ref
        def refined(o) = (r = [o.nil?, o.is_a?(Integer), o.respond_to?(:upcase)])
        objs = [1, "s", nil, :a, 1.5, []]
        res = Hash.new(0)
        i = 0
        while i < 600
          o = objs[i % 6]
          res[[o, plain(o), refined(o)]] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// More classes than the table of answers holds: a class without its own
/// place is looked up each time.
#[test]
fn more_classes_than_the_table_holds() {
    run_test(
        r##"
        ks = 100.times.map { |n| Class.new { define_method(:"m#{n % 3}") { n } } }
        objs = ks.map(&:new)
        def m0(o) = (r = o.respond_to?(:m0))
        def m1(o) = o.respond_to?(:m1) ? 1 : 0
        res = Hash.new(0)
        i = 0
        while i < 1500
          n = i % 100
          res[[n % 3, m0(objs[n]), m1(objs[n])]] += 1
          i += 1
        end
        res.sort_by(&:first)
        "##,
    );
}

/// The dispatch that serves a site where one class has a method of its own:
/// the classes that share the builtin share an arm, and a `prepend` on any
/// of them, which names no method, has to reach the compiled code.
#[test]
fn a_prepend_on_a_class_that_shares_an_arm() {
    run_test_once(
        r##"
        class A; def nil? = :a; end
        class B; end
        class C; end
        def nil_p(o) = (r = o.nil?)
        $objs = [A.new, B.new, C.new]
        $res = []
        def round
          300.times { |i| nil_p($objs[i % 3]) }
          $res << $objs.map { |o| nil_p(o) }
        end
        round
        class C; prepend(Module.new { def nil? = :c }); end
        round
        class B; prepend(Module.new { def nil? = :b }); end
        round
        $res
        "##,
    );
}

/// `respond_to?` answered at compile time: `true` and `false`, which the
/// caches do not tell apart, and a method re-scoped after the compile.
#[test]
fn respond_to_of_a_known_class() {
    run_test_once(
        r##"
        class FalseClass; def only_false = 1; end
        class A; def zork = 1; end
        def to_s_p(o) = (r = o.respond_to?(:to_s))
        def and_p(o) = (r = o.respond_to?(:&))
        def only_p(o) = (r = o.respond_to?(:only_false))
        def zork_p(o) = (r = o.respond_to?(:zork))
        def zork_all_p(o) = (r = o.respond_to?(:zork, true))
        a = A.new
        res = []
        round = ->(bools) do
          seen = nil
          600.times do |i|
            o = bools[i % bools.size]
            seen = [to_s_p(o), and_p(o), only_p(o), zork_p(a), zork_all_p(a)]
            res << seen if i < 2
          end
          res << seen
        end
        round.([true])
        round.([true, false])
        class A; private :zork; end
        round.([false])
        class A; public :zork; end
        round.([false, true])
        class A; protected :zork; end
        round.([false, true])
        res
        "##,
    );
}
