extern crate monoruby;
use monoruby::tests::*;

// A protected method called through a receiver is allowed or refused by
// the `self` of the calling frame (#2666). One call site is run by
// callers of several classes (a method of a module, or of a superclass),
// so the answer of one caller is not the next one's: neither "allowed"
// nor "refused" may stay in the site's cache, in the interpreter or in
// compiled code.

const HELPER: &str = r#"
  t = ->(&b) { begin; b.call; rescue NoMethodError => e; [e.class.to_s, e.message]; end }
  module PcsM
    def cmp(o) = o.secret
    def set(o) = (o.val = 5)
    def safe(o) = o&.secret
    def blk(o) = [o].map { |x| x.secret }
    def dfn(o) = defined?(o.secret)
  end
  class PcsO
    protected
    def secret = 1
    def val=(v); @v = v; end
  end
  class PcsA < PcsO; include PcsM; end
  class PcsA2 < PcsO; include PcsM; end
  class PcsB; include PcsM; end
  class PcsP < PcsO
    include PcsM
    def method_missing(n, *a) = [:mm, n]
  end
"#;

fn run(body: &str) {
    run_test(&format!("{HELPER}{body}"));
}

#[test]
fn allowed_caller_then_refused_caller() {
    run(r#"
        a = PcsA.new
        [t.() { PcsA.new.cmp(a) }, t.() { PcsB.new.cmp(a) }, t.() { PcsA.new.cmp(a) }]
    "#);
}

#[test]
fn refused_caller_then_allowed_caller() {
    run(r#"
        a = PcsA.new
        [PcsB.new, PcsA.new, PcsA.new, PcsB.new].map { |c| t.() { c.cmp(a) } }
    "#);
}

#[test]
fn every_form_of_the_call_asks_the_caller() {
    run(r#"
        a = PcsA.new
        %i[cmp set safe blk dfn].map do |m|
          [PcsA.new, PcsB.new, PcsA.new, PcsB.new].map { |c| t.() { c.send(m, a) } }
        end
    "#);
}

#[test]
fn refused_caller_reaches_method_missing() {
    run(r#"
        pp = PcsP.new
        [PcsA.new, PcsB.new, pp, PcsB.new, PcsA.new].map { |c| t.() { c.cmp(pp) } }
    "#);
}

#[test]
fn callers_alternate_in_compiled_code() {
    run(r#"
        a = PcsA.new
        b = PcsB.new
        r = Hash.new(0)
        900.times { |i| c = i % 3 == 0 ? b : a; r[t.() { c.cmp(a) }] += 1 }
        600.times { |i| c = i < 300 ? a : b; r[t.() { c.cmp(a) }] += 1 }
        600.times { |i| c = i < 300 ? b : a; r[t.() { c.cmp(a) }] += 1 }
        r.to_a
    "#);
}

#[test]
fn two_allowed_caller_classes_and_several_receiver_classes() {
    run(r#"
        # `PcsA3#secret` is `PcsA3`'s own: a `PcsA` may not call it.
        class PcsA3 < PcsO; include PcsM; def secret = 3; protected :secret; end
        class PcsA4 < PcsO; include PcsM; end
        ys = [PcsA.new, PcsA2.new]
        xs = [PcsA.new, PcsA2.new, PcsA4.new, PcsP.new]
        s = 0
        i = 0
        while i < 2000
          s += ys[i & 1].cmp(xs[i & 3])
          i += 1
        end
        xs[2] = PcsA3.new
        r = Hash.new(0)
        i = 0
        while i < 2000
          r[t.() { ys[i & 1].cmp(xs[i & 3]) }] += 1
          i += 1
        end
        [s, r.to_a]
    "#);
}

#[test]
fn caller_extended_with_the_owner() {
    run(r#"
        module PcsOwn; protected def sec = :own; end
        class PcsC1; include PcsOwn; end
        class PcsC2; def call(o) = o.sec; end
        c1 = PcsC1.new
        c2 = PcsC2.new
        c3 = PcsC2.new
        r = [t.() { c2.call(c1) }]
        c2.extend(PcsOwn)
        r << t.() { c2.call(c1) } << t.() { c3.call(c1) }
        300.times { c2.call(c1) }
        r << t.() { c3.call(c1) } << t.() { c2.call(c1) }
    "#);
}

#[test]
fn visibility_changed_after_the_site_warmed_up() {
    run(r#"
        class PcsV; def x = 1; def get(o) = o.x; end
        v = PcsV.new
        w = PcsV.new
        300.times { v.get(w) }
        class PcsV; protected :x; end
        r = [t.() { v.get(w) }, t.() { Object.new.instance_exec(w) { |o| o.x } }]
        class PcsV; private :x; end
        r << t.() { v.get(w) }
        class PcsV; public :x; end
        r << t.() { v.get(w) }
    "#);
}

#[test]
fn one_block_run_with_selves_of_two_classes() {
    run(r#"
        a = PcsA.new
        b = PcsB.new
        blk = proc { |o| o.secret }
        r = [a, b, a, b].map { |c| t.() { c.instance_exec(a, &blk) } }
        h = Hash.new(0)
        600.times { |i| c = i % 2 == 0 ? a : b; h[t.() { c.instance_exec(a, &blk) }] += 1 }
        [r, h.to_a]
    "#);
}

// The residual of a compiled site with receivers of many classes keeps
// the protected targets it called in a table per class of the caller's
// `self` (#2886): what one class of caller may call must not be answered
// to another from it.

/// Receivers of eight classes, more than a site remembers one by one
/// (`ProtectedTarget`), and callers of four: two may call all of them, one
/// calls only its own override, and one may call nothing.
#[test]
fn many_receiver_classes_and_callers_that_may_and_may_not() {
    run(r#"
        ks = 8.times.map { |n| Class.new(PcsO) { include PcsM } }
        # The override belongs to `ks[7]`: the other callers may not.
        ks[7].class_eval { def secret = 70; protected :secret }
        xs = ks.map(&:new)
        cs = [xs[0], xs[1], xs[7], PcsB.new]
        r = Hash.new(0)
        i = 0
        while i < 4000
          c = cs[(i >> 3) & 3]
          o = xs[i & 7]
          v = begin; c.cmp(o); rescue NoMethodError; :refused; end
          r[[(i >> 3) & 3, i & 7, v]] += 1
          i += 1
        end
        r.to_a
    "#);
}

/// A method per receiver class: an entry answers its own target.
#[test]
fn a_protected_target_per_receiver_class() {
    run(r#"
        class PcsT
          def run(xs, n)
            s = 0
            i = 0
            while i < n
              s = (s * 3 + xs[i % xs.size].tag(i)) % 1_000_003
              i += 1
            end
            s
          end
          protected def tag(i) = i
        end
        # A redefinition in a module every class includes keeps the owner
        # one all of them descend from; five such modules, five targets.
        ms = 5.times.map { |n| Module.new { class_eval "protected def tag(i) = i * #{n + 2}" } }
        ks = 20.times.map { |n| Class.new(PcsT) { include ms[n % 5] } }
        xs = ks.map(&:new)
        all = Class.new(PcsT) { ms.each { |m| include m } }.new
        one = begin; xs[0].run(xs, 1500); rescue NoMethodError; :refused; end
        [all.run(xs, 1500), one, all.run(xs + [all], 1500), xs[0].run(xs.values_at(0, 5, 10, 15), 1500)]
    "#);
}

/// The visibility and the body change while the site's table is warm.
#[test]
fn redefinition_with_a_warm_table() {
    run(r#"
        class PcsW
          def run(xs, n)
            r = Hash.new(0)
            i = 0
            while i < n
              v = begin; xs[i & 7].w; rescue NoMethodError; :refused; end
              r[v] += 1
              i += 1
            end
            r.to_a
          end
          def w = 1
          protected :w
        end
        xs = 8.times.map { Class.new(PcsW).new }
        r = [xs[0].run(xs, 1000)]
        class PcsW; protected def w = 2; end
        r << xs[0].run(xs, 1000)
        xs[2].class.class_eval { private :w }
        r << xs[0].run(xs, 1000)
        xs[2].class.class_eval { public :w }
        xs[5].class.class_eval { protected def w = 5 }
        r << xs[0].run(xs, 1000) << xs[5].run(xs, 1000)
        class PcsW; public :w; end
        r << xs[0].run(xs, 1000)
        class PcsW; protected def w = 1; end
        r
    "#);
}

/// The caller gets a singleton class, and then an ancestor that lets it
/// call, while the compiled loop runs in its frame.
#[test]
fn caller_changes_its_class_inside_the_loop() {
    run(r#"
        module PcsN; protected def n1 = 1; end
        class PcsX
          def run(xs, n)
            r = []
            i = 0
            while i < n
              if i == n / 3
                def self.foo = 1
              elsif i == n * 2 / 3
                extend(PcsN)
              end
              v = begin; xs[i & 7].n1; rescue NoMethodError; :refused; end
              r << [i, v] if r.empty? || r[-1][1] != v
              i += 1
            end
            r
          end
        end
        xs = 8.times.map { Class.new { include PcsN }.new }
        ys = 8.times.map { Class.new(PcsX) { include PcsN }.new }
        [PcsX.new.run(xs, 1500), ys[0].run(xs, 1500), PcsX.new.run(xs, 1500), ys[1].run(ys, 1500)]
    "#);
}

/// The site is compiled while every receiver's method is public, and meets
/// protected ones later.
#[test]
fn a_site_that_meets_protected_receivers_late() {
    run(r#"
        class PcsL
          def run(xs, n)
            s = 0
            i = 0
            while i < n
              s += begin; xs[i % xs.size].l; rescue NoMethodError; 1000; end
              i += 1
            end
            s
          end
          def l = 1
        end
        pub = 6.times.map { Class.new(PcsL).new }
        prot = 6.times.map { |n| Class.new(PcsL) { class_eval "protected def l = #{n} + 2" }.new }
        [pub[0].run(pub, 1500), pub[0].run(pub + prot, 1500), prot[0].run(pub + prot, 1500),
         prot[1].run(pub + prot, 1500), pub[1].run(pub, 1500)]
    "#);
}

/// A protected builtin-made method (an attribute, a `define_method`) and a
/// call with arguments, from inlined callers of several classes.
#[test]
fn protected_attributes_and_arguments_on_many_classes() {
    run(r#"
        class PcsQ
          def initialize(v) = @v = v
          def ==(o) = o.is_a?(PcsQ) && v == o.v
          def add(o, k:) = o.plus(@v, k: k)
          def dm(o) = o.made(1)
          protected attr_reader :v
          protected def plus(a, b = 10, k:) = @v + a + b + k
          protected
          define_method(:made) { |x| [x, @v] }
        end
        xs = 8.times.map { |n| Class.new(PcsQ).new(n) }
        s = 0
        i = 0
        while i < 2000
          a = xs[(i >> 3) & 7]
          b = xs[i & 7]
          s += 1 if a == b
          s += a.add(b, k: 2)
          s += a.dm(b)[1]
          i += 1
        end
        s
    "#);
}
