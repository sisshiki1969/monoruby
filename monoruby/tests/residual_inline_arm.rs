//! The inline arm of a residual (`JitContext::residual_arm`): where a
//! megamorphic call site's residual receivers mostly call one builtin
//! whose inline form needs no receiver class (`is_a?`, `nil?`, `class`,
//! `frozen?`, …), the admission test of the generic send is followed by a
//! comparison of the admitted target with that builtin, and a receiver
//! that passes it takes the inline form instead of the call.
//!
//! The proof is made at run time, per call: every script here changes what
//! a class resolves the name to, or what the answer is, behind the back of
//! the compiled code, and is compared with CRuby.

extern crate monoruby;
use monoruby::tests::*;

/// More classes than the class-set guard takes (eight) and than the
/// generic send's table holds without collisions (sixteen), every kind of
/// receiver representation among them: the residual sees immediates, heap
/// numbers, singleton classes and plain objects.
#[test]
fn every_kind_of_receiver() {
    run_test(
        r##"
        module Mark; end
        ks = 14.times.map { |n| Class.new { include Comparable if n.even? } }
        marked = Object.new.extend(Mark)
        single = "single"
        def single.foo = 1
        objs = ks.map(&:new) + [
          nil, true, false, 1, 2**70, 1.5, 1e300, :sym, "str", "fz".freeze, [], {}, 1..2,
          marked, single, Object, Mark, 3r, 2i, ->{},
        ]
        def probe(o)
          [o.nil?, o.is_a?(Comparable), o.kind_of?(Mark), o.is_a?(Integer), o.is_a?(Module),
           o.instance_of?(String), o.instance_of?(Integer), o.instance_of?(Class),
           o.frozen?, o.class.to_s.sub(/0x\h+/, ""), !o, o.!, o.equal?(o), o.equal?(nil),
           o.object_id == o.__id__]
        end
        res = Hash.new(0)
        i = 0
        while i < 5000
          res[probe(objs[(i * 7) % objs.size])] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// `object_id` / `__id__` (a helper call inside the arm) and `equal?`:
/// identity, which needs nothing but the receiver's word.
#[test]
fn identity_methods() {
    run_test(
        r##"
        ks = 14.times.map { Class.new }
        objs = ks.map(&:new) + [nil, 1, "s", :s, 1.5, [], 2**70, true]
        def a(o) = o.object_id
        def b(o) = o.__id__
        def c(o, x) = o.equal?(x)
        res = Hash.new(0)
        i = 0
        while i < 5000
          o = objs[(i * 5) % objs.size]
          x = objs[(i * 3) % objs.size]
          res[[a(o) == b(o), a(o) == a(x), c(o, x), c(o, o), a(1), b(nil)]] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// The answers feed a conditional branch, are thrown away, or are stored:
/// the arm ends in the branch itself, in nothing, or in the merge.
#[test]
fn every_use_of_the_answer() {
    run_test(
        r##"
        ks = 12.times.map { Class.new }
        objs = ks.map(&:new) + [nil, 1, 2**70, 1.5, :sym, "str", [], {}, true, false]
        def branch(o)
          a = o.nil? ? :nil : :obj
          b = if o.is_a?(Numeric) then :num else :other end
          c = :unfrozen
          c = :frozen if o.frozen?
          d = o.instance_of?(Array) || o.instance_of?(Hash)
          e = :truthy
          e = :falsy unless !o == false
          [a, b, c, d, e]
        end
        def discard(o)
          o.nil?
          o.is_a?(String)
          o.class
          o.frozen?
          o.instance_of?(String)
          o.equal?(o)
          :done
        end
        res = Hash.new(0)
        i = 0
        while i < 5000
          o = objs[(i * 5) % objs.size]
          res[[branch(o), discard(o)]] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// `nil` has a `nil?` of its own (`NilClass#nil?`), which is not the
/// method the other classes call: both are served by the one inline form.
/// And a class with its own `nil?` / `is_a?` / `class` / `frozen?` / `!`
/// is called, not answered inline.
#[test]
fn a_class_with_its_own_method_is_called() {
    run_test(
        r##"
        ks = 12.times.map { Class.new }
        own = Class.new do
          def nil? = :own_nil
          def is_a?(k) = [:own_is_a, k]
          def kind_of?(k) = [:own_kind_of, k]
          def instance_of?(k) = [:own_instance_of, k]
          def class = :own_class
          def frozen? = :own_frozen
          def ! = :own_not
          def equal?(o) = :own_equal
        end
        objs = ks.map(&:new) + [nil, own.new, 1, nil, own.new, "s", nil, :s]
        def probe(o)
          [o.nil?, o.is_a?(String), o.kind_of?(Integer), o.instance_of?(Symbol),
           o.class.to_s.sub(/0x\h+/, ""), o.frozen?, !o, o.equal?(o)]
        end
        res = Hash.new(0)
        i = 0
        while i < 5000
          res[probe(objs[(i * 3) % objs.size])] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// Methods defined, and a module included, after the site was compiled:
/// the next call of each class resolves again (the table's entries carry
/// the class version), and the inline `is_a?` reads a heap value's chain
/// as it is and has the answers of the immediates' classes re-checked.
/// Run once: what it does to `Integer` and the others stays done.
#[test]
fn definitions_after_the_site_is_compiled() {
    run_test_once(
        r##"
        module Late; end
        ks = 14.times.map { Class.new }
        objs = ks.map(&:new) + [nil, 1, "s", :s, 1.5, []]
        def probe(o) = [o.nil?, o.is_a?(Late), o.frozen?, o.class.to_s.sub(/0x\h+/, ""), !o, o.instance_of?(Array)]
        res = Hash.new(0)
        run = ->(tag) {
          i = 0
          while i < 3000
            res[[tag, probe(objs[(i * 7) % objs.size])]] += 1
            i += 1
          end
        }
        run.(:before)
        ks[9].include(Late)
        String.include(Late)
        run.(:included)
        # The classes of immediates: their answers are compiled in.
        Integer.include(Late)
        NilClass.include(Late)
        run.(:included_in_immediates)
        Symbol.include(Late)
        Float.include(Late)
        run.(:included_in_more)
        ks[10].class_eval { def nil? = :late_nil; def frozen? = :late_frozen }
        ks[11].class_eval { def is_a?(k) = :late_is_a; def class = :late_class; def ! = :late_not }
        Array.class_eval { def instance_of?(k) = :late_instance_of }
        run.(:defined)
        ks[10].class_eval { remove_method :nil?; remove_method :frozen? }
        ks[11].class_eval { remove_method :is_a?; remove_method :class; remove_method :! }
        Array.class_eval { remove_method :instance_of? }
        run.(:removed)
        objs[3].extend(Late) rescue res[:extend_refused] += 1
        objs[0].extend(Late)
        objs[2].extend(Late)
        run.(:extended)
        res.to_a
        "##,
    );
}

/// A redefinition in `Kernel` itself, and its removal: every receiver's
/// target changes, to a method that is not the one compiled inline.
#[test]
fn the_shared_method_is_redefined() {
    run_test(
        r##"
        ks = 14.times.map { Class.new }
        objs = ks.map(&:new) + [nil, 1, "s", :s]
        def probe(o) = [o.nil?, o.is_a?(String), o.frozen?]
        res = Hash.new(0)
        run = ->(tag) {
          i = 0
          while i < 3000
            res[[tag, probe(objs[(i * 5) % objs.size])]] += 1
            i += 1
          end
        }
        run.(:before)
        module Kernel
          alias __orig_is_a? is_a?
          alias __orig_frozen? frozen?
          def is_a?(k) = [:kernel, __orig_is_a?(k)]
          def frozen? = [:kernel, __orig_frozen?]
        end
        class Object; def nil? = :object_nil; end
        run.(:redefined)
        module Kernel
          alias is_a? __orig_is_a?
          alias frozen? __orig_frozen?
        end
        class Object; remove_method :nil?; end
        run.(:restored)
        res.to_a
        "##,
    );
}

/// A private method, a missing one (`BasicObject` has no `nil?`,
/// `is_a?`, `class` or `frozen?`) and `method_missing` are the
/// interpreter's: the admission test turns them away before the arm.
#[test]
fn refused_targets_keep_raising() {
    run_test(
        r##"
        ks = 12.times.map { Class.new }
        priv = Class.new { private; def nil? = true; def is_a?(k) = true; def class = 1; def frozen? = 1 }
        bare = Class.new(BasicObject)
        mm = Class.new(BasicObject) { def method_missing(name, *args) = [:mm, name, args.size] }
        objs = ks.map(&:new) + [nil, priv.new, bare.new, mm.new, 1, "s"]
        def probe(o)
          [(o.nil? rescue :raised), (o.is_a?(String) rescue :raised),
           ((c = o.class; ::Module === c ? :a_class : c) rescue :raised), (o.frozen? rescue :raised)]
        end
        res = Hash.new(0)
        i = 0
        while i < 5000
          res[probe(objs[(i * 5) % objs.size])] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// Under a refinement of the shared method for one class, that class is
/// resolved through the refinement and called; the others stay inline.
#[test]
fn under_a_refinement() {
    run_test(
        r##"
        module Ref
          refine String do
            def nil? = :refined_nil
            def is_a?(k) = :refined_is_a
            def frozen? = :refined_frozen
          end
        end
        using Ref
        ks = 12.times.map { Class.new }
        objs = ks.map(&:new) + [nil, 1, "s", :s, 1.5]
        def probe(o) = [o.nil?, o.is_a?(Symbol), o.frozen?]
        res = Hash.new(0)
        i = 0
        while i < 5000
          res[probe(objs[(i * 5) % objs.size])] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// `is_a?` with an argument that is not a constant class, and one that is
/// not a class at all: the generator declines, and the call raises.
#[test]
fn arguments_the_inline_form_does_not_take() {
    run_test(
        r##"
        ks = 12.times.map { Class.new }
        objs = ks.map(&:new) + [nil, 1, "s", :s, 1.5, []]
        targets = [String, Integer, Comparable, Object, BasicObject, NilClass]
        def probe(o, k)
          [o.is_a?(k), o.instance_of?(k), (o.is_a?(1) rescue :type_error),
           (o.instance_of?("x") rescue :type_error), o.equal?(k), o.equal?(o)]
        end
        res = Hash.new(0)
        i = 0
        while i < 5000
          res[probe(objs[(i * 5) % objs.size], targets[i % targets.size])] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// An IO changes class under `reopen`: its `class` is read, never folded.
#[test]
fn class_of_a_reopened_io() {
    run_test(
        r##"
        ks = 12.times.map { Class.new }
        r, w = IO.pipe
        objs = ks.map(&:new) + [nil, 1, "s", r, :s]
        def probe(o) = o.class.to_s.sub(/0x\h+/, "")
        res = Hash.new(0)
        run = -> {
          i = 0
          while i < 3000
            res[probe(objs[(i * 5) % objs.size])] += 1
            i += 1
          end
        }
        run.()
        f = File.open(__FILE__) rescue File.open("/dev/null")
        r.reopen(f)
        run.()
        f.close
        w.close
        res.to_a.sort_by(&:to_s)
        "##,
    );
}
