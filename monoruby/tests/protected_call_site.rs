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
