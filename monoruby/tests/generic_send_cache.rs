//! The cache of a JIT generic send — the residual arm of a call site with
//! more receiver classes than its compiled dispatch covers — is a table of
//! thirty-two entries indexed by a hash of the receiver's class id, which
//! changes when classes collide (`runtime::GenericSendCache`), filled by
//! `runtime::jit_generic_send_check`, whose hit counts choose the members
//! of the site's class-set guard at the next compile
//! (`JitContext::pmc_same_target_classes`).
//!
//! Each script drives one call site with more classes than the dispatch
//! arms hold, long enough for the site to be compiled and recompiled, and
//! is compared with CRuby.

extern crate monoruby;
use monoruby::tests::*;

/// Thirty classes: they nearly fill the table, so some of them share an
/// entry and displace each other. One target (`Kernel#nil?`,
/// `Kernel#is_a?`, …) for every class but `nil`.
#[test]
fn one_builtin_target_for_many_classes() {
    run_test(
        r##"
        ks = 20.times.map { Class.new }
        objs = ks.map(&:new) + [nil, 1, 2.0, :s, "s", [], {}, true, false, 1..2]
        def probe(o) = [o.nil?, o.is_a?(Comparable), o.instance_of?(String), o.respond_to?(:each), o.frozen?]
        res = Hash.new(0)
        i = 0
        while i < 3000
          res[probe(objs[i % objs.size])] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// Every class has its own method: the entries hold different targets, and
/// a hit must call the entry's, not the last one resolved.
#[test]
fn a_target_per_class() {
    run_test(
        r##"
        ks = 20.times.map { |n| Class.new { define_method(:tag) { n } } }
        ks.each_with_index { |k, n| k.class_eval "def id2 = #{n} * 2" }
        objs = ks.map(&:new)
        sum = 0
        i = 0
        while i < 4000
          o = objs[(i * 7) % 20]
          sum += o.id2 * 100 + o.tag
          i += 1
        end
        sum
        "##,
    );
}

/// Many more classes than the table has entries, each with its own method:
/// the search for a hash that keeps them apart fails, and entries are
/// displaced on nearly every call. Later the site sees few of them again.
#[test]
fn more_classes_than_entries() {
    run_test(
        r##"
        ks = 60.times.map { |n| Class.new.class_eval "def tag = #{n}; self" }
        objs = ks.map(&:new)
        def probe(o) = o.tag
        sum = 0
        i = 0
        while i < 4000
          sum += probe(objs[(i * 7) % 60]) * (i % 5)
          i += 1
        end
        while i < 7000
          sum += probe(objs[(i * 3) % 14 + 20]) * (i % 5)
          i += 1
        end
        sum
        "##,
    );
}

/// `true` and `false` share the probe's key (`BOOL_CLASS`) but not every
/// method: `to_s`, `&` and `!` resolve per class, and must not be answered
/// from an entry the other one filled (#713).
#[test]
fn true_and_false_with_their_own_methods() {
    run_test(
        r##"
        ks = 8.times.map { Class.new { def to_s = "k"; def &(o) = :k; def nil? = :no } }
        objs = ks.map(&:new) + [true, false, nil, true, false, false, true]
        res = Hash.new(0)
        i = 0
        while i < 3000
          o = objs[i % objs.size]
          res[[o.to_s, o & true, o.nil?]] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// A heap Integer shares the `Integer` entry with the fixnums.
#[test]
fn fixnum_and_bignum_receivers() {
    run_test(
        r##"
        ks = 8.times.map { Class.new { def succ = 0; def even? = nil } }
        objs = ks.map(&:new) + [1, 2**70, 3, 2**80 + 1, -(2**64), 4]
        res = Hash.new(0)
        i = 0
        while i < 3000
          o = objs[i % objs.size]
          res[[o.succ, o.even?]] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// A method defined while the site is hot moves the class version: every
/// entry is stale at once, and each class must resolve again.
#[test]
fn a_redefinition_reaches_every_entry() {
    run_test(
        r##"
        ks = 12.times.map { |n| Class.new { define_method(:n) { n } } }
        objs = ks.map(&:new)
        def call(o) = o.n
        res = []
        3.times do |round|
          sum = 0
          i = 0
          while i < 1500
            sum += call(objs[i % 12])
            i += 1
          end
          res << sum
          ks[round * 3].class_eval { def n = 1000 }
          ks[round * 3 + 1].send(:remove_method, :n)
          ks[round * 3 + 1].class_eval { def method_missing(*) = -5 }
        end
        res
        "##,
    );
}

/// What the admission test refuses goes back to the interpreter each time:
/// a private target, a missing one, `method_missing`.
#[test]
fn refused_targets_keep_raising() {
    run_test(
        r##"
        ks = 10.times.map { Class.new { def m = 1 } }
        priv = Class.new { private def m = 2 }
        none = Class.new
        mm = Class.new { def method_missing(name, *) = name == :m ? 3 : super }
        objs = ks.map(&:new) + [priv.new, none.new, mm.new]
        res = Hash.new(0)
        i = 0
        while i < 3000
          o = objs[i % objs.size]
          r = begin
            o.m
          rescue NoMethodError => e
            e.message[0, 7]
          end
          res[r] += 1
          i += 1
        end
        res.to_a
        "##,
    );
}

/// Objects with a singleton class have a class id of their own.
#[test]
fn singleton_class_receivers() {
    run_test(
        r##"
        k = Class.new { def m = 0 }
        objs = 24.times.map do |n|
          o = k.new
          o.define_singleton_method(:m) { n } if n.odd?
          o
        end
        sum = 0
        i = 0
        while i < 3000
          sum += objs[i % 24].m
          i += 1
        end
        sum
        "##,
    );
}

/// A scope with a refinement active resolves through it.
#[test]
fn under_a_refinement() {
    run_test_once(
        r##"
        ks = 10.times.map { |n| Class.new { define_method(:m) { n } } }
        R = Module.new do
          refine(Integer) { def m = -1 }
          refine(String) { def m = -2 }
        end
        module User
          using R
          def self.run(objs)
            sum = 0
            i = 0
            while i < 3000
              sum += objs[i % objs.size].m
              i += 1
            end
            sum
          end
        end
        User.run(ks.map(&:new) + [1, "s", 2])
        "##,
    );
}

/// The classes that come first are rare later on. The ones the residual
/// serves most join the class-set guard at a recompile; the answers stay
/// the same whichever arm gives them.
#[test]
fn late_classes_take_over_the_site() {
    run_test(
        r##"
        early = 4.times.map { Class.new }.map(&:new)
        late = 6.times.map { Class.new }.map(&:new)
        odd = Class.new { def nil? = :odd; def is_a?(k) = :odd }.new
        def probe(o) = [o.nil?, o.is_a?(Object)]
        def other(x) = x + 1
        res = Hash.new(0)
        i = 0
        while i < 400
          res[probe(early[i % 4])] += 1
          i += 1
        end
        # A class guard that fails in `other` recompiles what inlined it.
        [1, 1.5, 2r, 3i].each do |x|
          i = 0
          while i < 1500
            o = i % 97 == 0 ? odd : late[i % 6]
            res[probe(o)] += 1
            res[probe(nil)] += 1 if i % 50 == 0
            other(x)
            i += 1
          end
        end
        res.to_a
        "##,
    );
}

/// A target that captures its caller's frame is never admitted.
#[test]
fn a_capturing_target_is_left_to_the_interpreter() {
    run_test(
        r##"
        ks = 10.times.map { Class.new { def binding = 7 } }
        objs = ks.map(&:new)
        def run(objs, me)
          local = 41
          sum = 0
          i = 0
          while i < 600
            o = i % 50 == 49 ? me : objs[i % 10]
            b = o.binding
            sum += b.is_a?(Binding) ? b.local_variable_get(:local) : b
            i += 1
          end
          sum
        end
        o = Object.new
        o.singleton_class.send(:public, :binding)
        run(objs, o)
        "##,
    );
}
