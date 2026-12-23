//! `==` / `!=` at a site whose receivers are of several classes
//! (#2652).
//!
//! Such a site runs the generic helper, which used to look the method up
//! on every execution — also for the classes whose `==` is
//! `BasicObject#==`, which the lookup then called. Now the helper reads
//! the class's own memo of its `==` and compares identity itself
//! (`Executor::plain_eq`), and compiled code branches on the receiver's
//! class into a bit compare for the classes the VM saw that compare by
//! identity (`JitContext::identity_cmp_classes`). These tests are about
//! what must not change: every way a class can make its `==` something
//! else, before or after the site was compiled.

extern crate monoruby;
use monoruby::tests::*;

/// Classes that compare by identity next to ones that do not, at the
/// same sites: the value form, the condition form and `!=`.
#[test]
fn identity_and_other_receivers_at_one_site() {
    run_test_once(
        r##"
        log = []
        class A; end
        class B; end
        class C; end
        class D; end
        class E; end
        class V; attr_reader :v; def initialize(v) = @v = v; def ==(o) = V === o && v == o.v; end
        def eq(x, y) = x == y
        def ne(x, y) = x != y
        def eq_if(x, y) = x == y ? 1 : 2
        def ne_if(x, y) = x != y ? 1 : 2
        def eq_and(x, y) = x == y && x
        a = A.new; b = B.new; c = C.new; d = D.new; e = E.new
        objs = [a, b, c, d, e, A.new, V.new(1), V.new(1), nil, 1, "s", :s, 2.5, [a], true]
        out = []
        6.times do |k|
          objs.each do |x|
            objs.each do |y|
              r = [eq(x, y), ne(x, y), eq_if(x, y), ne_if(x, y), eq_and(x, y) ? 1 : 0]
              out << r if k == 5
            end
          end
        end
        log << [out]
        log
        "##,
    );
}

/// `==`, then `!=`, defined on one of the classes after the sites were
/// compiled for the identity test.
#[test]
fn a_later_eq_or_ne_takes_over() {
    run_test_once(
        r##"
        log = []
        class A; end
        class B; end
        def eq(x, y) = x == y
        def ne(x, y) = x != y
        def eq_if(x, y) = x == y ? 1 : 2
        def ne_if(x, y) = x != y ? 1 : 2
        def all(x, y) = [eq(x, y), ne(x, y), eq_if(x, y), ne_if(x, y)]
        a = A.new; b = B.new
        out = []
        60.times { out = [all(a, a), all(a, b), all(b, b), all(b, a)] }
        log << [out]
        class A; def ==(o) = :late; end
        log << [all(a, a), all(a, b), all(b, b), all(b, a)]
        60.times { out = [all(a, a), all(a, b), all(b, b), all(b, a)] }
        log << [out]
        class B; def !=(o) = :late_ne; end
        log << [all(a, a), all(a, b), all(b, b), all(b, a)]
        60.times { out = [all(a, a), all(a, b), all(b, b), all(b, a)] }
        log << [out]
        log
        "##,
    );
}

/// `private :==` changes no resolution — the method is still
/// `BasicObject#==` — and turns the operator into a NoMethodError
/// everywhere but at a `self == o` site.
#[test]
fn a_private_eq_raises_after_the_site_warmed_up() {
    run_test_once(
        r##"
        log = []
        class A; def t(o) = self == o; def u(o) = o == self; def n(o) = self != o; end
        class B < A; end
        class C; end
        def eq(x, y) = x == y
        def ne(x, y) = x != y
        def eq_if(x, y) = x == y ? 1 : 2
        def try = (yield) rescue $!.class
        a = A.new; b = B.new; c = C.new
        out = nil
        60.times { out = [eq(a, a), eq(b, a), eq(c, c), ne(a, b), ne(c, a), eq_if(b, b), a.t(b), b.u(a), a.n(b), b.t(b)] }
        log << [out]
        class A; private :==; end
        log << [try { eq(a, a) }, try { eq(b, a) }, try { eq(c, c) }, try { ne(a, b) }, try { eq_if(b, b) }, try { a.t(b) }, try { b.u(a) }, try { a.n(b) }, try { b.t(b) }]
        60.times { out = [try { eq(a, a) }, try { eq(b, a) }, eq(c, c), try { ne(a, b) }, ne(c, a), try { eq_if(b, b) }, a.t(b), try { b.u(a) }, a.n(b), b.t(b)] }
        log << [out]
        log
        "##,
    );
}

/// A protected `==` is callable only where `self` is of the class: left
/// to the ordinary path, which checks it.
#[test]
fn a_protected_eq_asks_the_caller() {
    run_test_once(
        r##"
        log = []
        class A; def t(o) = self == o; def u(o) = o == self; def n(o) = self != o; end
        class B < A; protected def ==(o) = equal?(o) ? :same : :other; end
        class C; end
        def eq(x, y) = x == y
        def ne(x, y) = x != y
        def eq_if(x, y) = x == y ? 1 : 2
        def try = (yield) rescue $!.class
        a = A.new; b = B.new; c = C.new
        out = nil
        60.times do
          out = [eq(a, a), try { eq(b, a) }, eq(a, b), eq(c, a), try { ne(b, a) }, ne(a, b), try { eq_if(b, b) }, eq_if(c, c),
                 a.t(b), try { a.u(b) }, b.u(b), b.t(a), b.n(a), b.n(b)]
        end
        log << out
        log
        "##,
    );
}

/// One object with a singleton `==`, a `BasicObject` subclass, a class
/// with no `==` at all (`method_missing`), and more receiver classes
/// than a site's profile holds.
#[test]
fn singleton_basic_object_and_missing_eq() {
    run_test_once(
        r##"
        log = []
        class A; end
        class B; end
        class BO < BasicObject; end
        class MM; undef_method :==; def method_missing(n, *a) = [:mm, n, a.size]; def respond_to_missing?(*) = true; end
        K = 8.times.map { Class.new }
        def eq(x, y) = x == y
        def ne(x, y) = x != y
        def eq_if(x, y) = x == y ? 1 : 2
        a = A.new; a2 = A.new; b = B.new; bo = BO.new; mm = MM.new
        def a2.==(o) = :sing
        ks = K.map(&:new)
        out = nil
        60.times do
          out = [eq(a, a), eq(a2, a), eq(a, a2), eq(b, b), eq(bo, bo), eq(bo, a), eq(a, bo), eq(mm, 1), ne(a2, a), ne(bo, bo), ne(bo, 1),
                 (ne(mm, 1) rescue $!.class), eq_if(a2, 1), eq_if(bo, bo), eq_if(mm, 1)]
          out << ks.map { |x| ks.count { |y| eq(x, y) } + ks.count { |y| ne(x, y) } * 10 + ks.count { |y| eq_if(x, y) == 1 } * 100 }
        end
        log << [out]
        log
        "##,
    );
}

/// A refinement of `==` / `!=` is seen by the sites written under its
/// `using` and by no other — nor by the `==` a builtin asks.
#[test]
fn a_refined_eq_is_seen_in_its_scope_only() {
    run_test_once(
        r##"
        log = []
        class A; end
        class B; end
        module R
          refine(A) { def ==(o) = :refined; def !=(o) = :refined_ne }
        end
        def eq(x, y) = x == y
        def ne(x, y) = x != y
        def eq_if(x, y) = x == y ? 1 : 2
        module Scoped
          using R
          def self.eq(x, y) = x == y
          def self.ne(x, y) = x != y
          def self.eq_if(x, y) = x == y ? 1 : 2
          def self.arr(x, y) = [x] == [y]
        end
        a = A.new; b = B.new
        out = nil
        60.times do
          out = [eq(a, a), eq(a, b), eq(b, b), ne(a, a), ne(b, a), eq_if(a, b), eq_if(b, b),
                 Scoped.eq(a, a), Scoped.eq(a, b), Scoped.eq(b, b), Scoped.eq(b, a), Scoped.ne(a, a), Scoped.ne(b, a), Scoped.ne(b, b),
                 Scoped.eq_if(a, b), Scoped.eq_if(b, a), Scoped.eq_if(b, b), Scoped.arr(a, a), Scoped.arr(a, b)]
        end
        log << [out]
        log
        "##,
    );
}

/// `Array#==` hands the question to an argument that responds to
/// `to_ary` and answers false for any other, without asking a class
/// that leaves `respond_to?` alone.
#[test]
fn array_eq_against_a_non_array() {
    run_test_once(
        r##"
        log = []
        class Plain; end
        class ToAry; def to_ary = [1, 2]; def ==(o) = :to_ary_eq; end
        class RespTo; def respond_to?(n, p = false) = n == :to_ary; def ==(o) = :resp_eq; end
        class RespMissing; def respond_to_missing?(n, p) = n == :to_ary; def ==(o) = :rm_eq; end
        class MM; def method_missing(n, *a) = n == :to_ary ? [1, 2] : super; def ==(o) = :mm_eq; end
        class BO < BasicObject; end
        def eq(x, y) = x == y
        def ne(x, y) = x != y
        others = [Plain.new, ToAry.new, RespTo.new, RespMissing.new, MM.new, BO.new, nil, 1, :a, "a", 1.5, {}, 1..2]
        out = nil
        60.times { out = others.map { |o| [eq([1, 2], o), ne([1, 2], o), eq([], o)] } }
        log << [out]
        class Plain; def to_ary = [1, 2]; def ==(o) = :late; end
        log << [eq([1, 2], Plain.new), ne([1, 2], Plain.new)]
        log
        "##,
    );
}

/// A site that sees every kind of receiver once, so that each pair runs
/// in the interpreter's helper.
#[test]
fn every_kind_of_receiver_through_the_helper() {
    run_test_once(
        r##"
        log = []
        class A; end
        class B; end
        class V; def ==(o) = o.class; end
        class P; private def ==(o) = :priv; def t(o) = self == o; end
        objs = [A.new, B.new, V.new, Object.new, [], {}, "s", nil, 1, :s, 1.0, 1 << 70, 1r, Class, Comparable, P.new]
        out = objs.map { |x| objs.map { |y| [(x == y rescue 0), (x != y rescue 0)] } }
        log << [out, P.new.t(1)]
        log
        "##,
    );
}
