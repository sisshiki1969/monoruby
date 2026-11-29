extern crate monoruby;
use monoruby::tests::*;

// The name a method was *invoked by* — CRuby's `rb_frame_this_func()`,
// behind `__callee__` and the method name an Enumerator records — under
// indirect dispatch (#1505). monoruby recovered it from the caller's call
// site only, so `a.send(:select)` made `…:filter`, and `C.new.send(:m2)`
// on an alias reported the definition name. It now follows `send` /
// `__send__` / `public_send`, `Method#call` / `UnboundMethod#bind_call`
// and `super`, in the interpreter and in JIT-compiled callers alike (the
// loops below run long enough to compile).

const PRELUDE: &str = r#"
  class C1505
    def m1 = __callee__
    alias m2 m1
    def blk = [1].map { __callee__ }.first
    alias blk2 blk
  end
  class D1505 < C1505
    def m2 = super
  end
"#;

fn run(body: &str) {
    run_test_once(&format!("{PRELUDE}\n{body}"));
}

/// An Enumerator made by `send` / `Method#call` names the method it was
/// asked for, not the definition it shares with an alias.
#[test]
fn an_enumerator_records_the_name_it_was_sent() {
    run(r#"
        a = [1, 2]
        res = []
        res << a.select.inspect
        res << a.send(:select).inspect
        res << a.__send__(:select).inspect
        res << a.public_send(:select).inspect
        res << a.method(:select).call.inspect
        res << a.method(:select).to_proc.call.inspect
        res << Array.instance_method(:select).bind_call(a).inspect
        res << Array.instance_method(:select).bind(a).call.inspect
        res << a.send(:filter).inspect
        res << a.send(:collect).inspect
        res << a.send("collect").inspect
        res << a.send(:each_slice, 1).inspect
        res << {a: 1}.send(:select).inspect
        o = Object.new
        def o.method_missing(n, *args) = [1, 2].send(n)
        res << o.select.inspect
        res << a.tap { |v| break v.select.inspect }
        n = :select
        r = nil; 300.times { r = [a.send(n).inspect, a.send(:collect).inspect, a.method(:select).call.inspect] }
        res << r
        res
    "#);
}

/// `__callee__` through the same paths, `super` included, from compiled
/// and interpreted callers.
#[test]
fn callee_under_indirect_dispatch() {
    run(r#"
        c = C1505.new
        res = []
        res << c.m2
        res << c.send(:m2)
        res << c.__send__(:m2)
        res << c.public_send(:m2)
        res << c.send("m2")
        res << c.method(:m2).call
        res << c.method(:m1).call
        res << c.method(:m2).to_proc.call
        res << C1505.instance_method(:m2).bind_call(c)
        res << c.send(:m1)
        res << c.send(:blk2)
        res << c.send(:send, :m2)
        res << D1505.new.m2
        res << D1505.new.send(:m2)
        res << [:m1, :m2].map { |n| c.send(n) }
        o = Object.new
        def o.method_missing(n, *a) = C1505.new.send(n)
        res << o.m2
        r = nil; 300.times { r = [:m1, :m2].map { |n| c.send(n) } }
        res << r
        m = c.method(:m2)
        r = nil; 300.times { r = [m.call, m[], c.public_send(:m2), c.send(:m2)] }
        res << r
        def call_it(o, n) = o.send(n)
        r = nil; 300.times { r = call_it(c, :m2) }
        res << r
        res
    "#);
}

/// A user's `alias` of a core method shares the core method's definition,
/// so the Enumerator it makes records the *original* name, as CRuby's
/// `rb_frame_this_func()` answers `def->original_id` (#2035). A core
/// method CRuby defines under two names (`Array#map` / `#collect`, both
/// `rb_define_method`) is two methods there, and here too: each records
/// its own name, and an alias of `collect` records `collect`.
#[test]
fn an_enumerator_made_through_a_user_alias_records_the_original_name() {
    run_test(
        r#"
        class Array; alias my_map map; alias my_each each; alias my_collect collect; end
        class Enumerator; alias wi with_index; alias wo with_object; end
        module Enumerable; alias my_emap map; end
        class Hash; alias my_each_pair each_pair; alias my_hmap map; end
        class Enumerator::Lazy; alias lmap map; alias lwo with_object; end
        class Range; alias my_rmap map; end
        S2035 = Struct.new(:a) unless defined?(S2035)
        class S2035; alias my_filter filter; end
        res = []
        res << [1].my_map << [1].my_each << [1].my_collect << [1].collect << [1].map
        res << [1].each.wi << [1].each.wo(:m)
        res << {a: 1}.my_each_pair << {a: 1}.each_pair << {a: 1}.each << {a: 1}.my_hmap
        res << (1..2).each_entry.my_emap << (1..2).each_entry.collect
        res << (1..2).lazy.lmap { _1 } << (1..2).lazy.collect { _1 }
        res << (1..2).lazy.lwo(1) << (1..2).lazy.with_object(1) << (1..2).lazy.each_with_object(1)
        res << (1..2).my_rmap << (1..2).collect
        res << S2035.new(1).filter << S2035.new(1).my_filter << S2035.new(1).select
        res << [1].send(:my_map) << [1].method(:my_map).call << {a: 1}.send(:my_each_pair)
        res.map(&:inspect)
    "#,
    );
}

/// `original_name` of a core method CRuby defines under each of two names
/// is its own, and an alias of it names it (#2035).
#[test]
fn a_core_twin_is_its_own_original_name() {
    run_test_once(
        r#"
        class Array; alias my_collect collect; end
        [
          [].method(:collect).original_name, [].method(:my_collect).original_name,
          [].method(:collect) == [].method(:map), [].method(:filter).original_name,
          [].method(:collect_concat).original_name, {}.method(:each_pair).original_name,
          {}.method(:store).original_name, (1..2).method(:collect).original_name,
          (1..2).method(:member?).original_name, 1.method(:to_int).original_name,
          1.0.method(:modulo).original_name, "".method(:to_str).original_name,
          Kernel.method(:fail).original_name, method(:format).original_name,
          File.method(:empty?).original_name, FileTest.method(:zero?).original_name,
          File.method(:empty?) == File.method(:zero?),
          Thread.method(:fork).original_name, Time.now.method(:asctime).original_name,
          [1].each_entry.method(:each_with_object).original_name,
          Enumerable.instance_method(:reduce).original_name,
          Enumerable.instance_method(:select).original_name,
          nil.method(:^).original_name, false.method(:|).original_name,
        ]
    "#,
    );
}

/// `__callee__` still answers the alias a user method was called by.
#[test]
fn callee_still_reports_the_alias() {
    run_test(
        r#"
        class C2035; def m = __callee__; alias m2 m; end
        class Array; def m2035 = __callee__; alias m2035b m2035; end
        [C2035.new.m2, C2035.new.m, [].m2035b, [].send(:m2035b)]
    "#,
    );
}

/// Core methods CRuby defines with `rb_define_alias` name the original
/// (#2282): `original_name`, `Method#inspect`'s `name(original)` form, and
/// the Enumerator an alias makes.
#[test]
fn a_core_alias_names_the_original() {
    run_test_once(
        r#"
        q = Thread::Queue.new
        sq = Thread::SizedQueue.new(1)
        [
          [].method(:append).original_name, [].method(:prepend).original_name,
          [].method(:to_s).original_name, Fiber.current.method(:inspect).original_name,
          1.0.method(:inspect).original_name, 1.0.method(:magnitude).original_name,
          {}.method(:to_s).original_name, $stdout.method(:to_i).original_name,
          1.method(:inspect).original_name, 1.method(:magnitude).original_name,
          Marshal.method(:restore).original_name, Module.instance_method(:inspect).original_name,
          Numeric.instance_method(:conj).original_name, Numeric.instance_method(:imag).original_name,
          proc {}.method(:inspect).original_name, SignalException.instance_method(:signm).original_name,
          "".method(:dedup).original_name, Struct.instance_method(:to_s).original_name,
          q.method(:size).original_name, sq.method(:deq).original_name, sq.method(:shift).original_name,
          Thread::SizedQueue.instance_method(:pop).owner,
          Time.now.method(:iso8601).original_name, Time.method(:gm).original_name,
          Time.method(:mktime).original_name, (1..2).lazy.method(:force).original_name,
          Ractor.private_instance_methods(false).include?(:recv),
          Ractor.instance_method(:recv).original_name,
          Enumerator::Lazy.private_instance_methods(false).grep(/_enumerable_(map|zip)/).sort,
          Enumerator::Lazy.instance_method(:_enumerable_map).original_name,
          [].method(:append) == [].method(:push), Marshal.method(:restore) == Marshal.method(:load),
          Time.method(:gm) == Time.method(:utc), Time.now.method(:xmlschema).inspect.sub(/\(.*/, ""),
        ]
    "#,
    );
}

/// A `super` from a core twin dispatches by the twin's name, and the
/// Enumerator the method it reaches makes names it so (#2282).
#[test]
fn super_from_a_core_twin_names_the_twin() {
    run_test(
        r#"
        class A2282 < Array; def each; super { |x| yield x * 10 }; end; end
        [A2282[1].collect_concat.inspect, A2282[1, 2].collect_concat { [_1] },
         A2282[1].flat_map.inspect, (1..2).collect.inspect]
    "#,
    );
}
