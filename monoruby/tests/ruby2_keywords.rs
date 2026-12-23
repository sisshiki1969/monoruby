extern crate monoruby;
use monoruby::tests::*;

#[test]
fn hash_ruby2_keywords_hash_flag() {
    run_test_once(
        r#"
        h = Hash.ruby2_keywords_hash(a: 1)
        res = [Hash.ruby2_keywords_hash?(h), Hash.ruby2_keywords_hash?({a: 1}), h == {a: 1}]
        # positional pass keeps identity and flag
        def bar(a); a; end
        res << bar(h).equal?(h) << Hash.ruby2_keywords_hash?(h)
        # dup drops the flag; subclass and ivars are preserved
        res << Hash.ruby2_keywords_hash?(h.dup)
        klass = Class.new(Hash)
        sub = klass.new
        sub[:a] = 1
        sub.instance_variable_set(:@x, 42)
        marked = Hash.ruby2_keywords_hash(sub)
        res << marked.class.equal?(klass) << marked.instance_variable_get(:@x)
        res
        "#,
    );
}

#[test]
fn ruby2_keywords_delegation() {
    run_test_once(
        r#"
        def target(*args, **kw); [args, kw]; end
        class << self
          ruby2_keywords def m_call(*args); target(*args); end
        end
        res = []
        empty = {}
        res << m_call(**empty) << Hash.ruby2_keywords_hash?(empty)
        res << m_call(empty) << m_call(a: 1) << m_call({a: 1})

        class R2KSuperTgt; def t(*args, **kw); [args, kw]; end; end
        class R2KSuperSub < R2KSuperTgt
          ruby2_keywords def t(*args); super(*args); end
        end
        class R2KZSuperSub < R2KSuperTgt
          ruby2_keywords def t(*args); super; end
        end
        res << R2KSuperSub.new.t(a: 1) << R2KSuperSub.new.t({a: 1})
        res << R2KZSuperSub.new.t(a: 1) << R2KZSuperSub.new.t({a: 1})

        class << self
          def y(args, &blk); yield(*args); end
          ruby2_keywords def m_yield(*outer)
            y(outer, &-> *args, **kwargs { target(*args, **kwargs) })
          end
        end
        res << m_yield(a: 1) << m_yield({a: 1})
        res
        "#,
    );
}

#[test]
fn ruby2_keywords_flag_propagation_rules() {
    run_test_once(
        r#"
        h = Hash.ruby2_keywords_hash(a: 1)
        res = []
        # splat into an unmarked no-keyword callee: unflagged copy
        def take(*args); args; end
        r = take(*[1, h])
        res << Hash.ruby2_keywords_hash?(r.last) << r.last.equal?(h) << r.last
        def take2(a, b); [a, b]; end
        r2 = take2(*[1, h])
        res << Hash.ruby2_keywords_hash?(r2[1]) << r2[1].equal?(h)
        # splat into a marked callee: same object, flag kept
        ruby2_keywords def marked(*args); args; end
        r4 = marked(*[1, h])
        res << Hash.ruby2_keywords_hash?(r4.last) << r4.last.equal?(h)
        # splat into a keyword-accepting callee: becomes the keywords
        def kw_target(*args, **kw); [args, kw]; end
        res << kw_target(*[1, h])
        res
        "#,
    );
}

#[test]
fn proc_ruby2_keywords() {
    run_test_once(
        r#"
        res = []
        f = -> *a { a.last }
        res << f.ruby2_keywords.equal?(f)
        res << Hash.ruby2_keywords_hash?(f.call(1, 2, a: "a"))
        f1 = -> *a { a.last }
        f1.ruby2_keywords
        f2 = f1.dup
        res << Hash.ruby2_keywords_hash?(f2.call(1, a: "a"))
        # incompatible signature warns (message compared via capture)
        saved = $stderr
        buf = +""
        io = Object.new
        io.define_singleton_method(:write) { |*x| x.each { |v| buf << v.to_s }; nil }
        $stderr = io
        (-> a, b { }).ruby2_keywords
        $stderr = saved
        res << (buf =~ /Skipping set of ruby2_keywords flag for proc/ ? "warned" : "silent")
        # define_method + ruby2_keywords by name
        klass = Class.new do
          def bar(a, foo: nil); [a, foo]; end
          def self.setup
            send :define_method, :foo, &make_proc
            send :ruby2_keywords, :foo
          end
          def self.make_proc = proc { |a, *args| bar(a, *args) }
        end
        klass.setup
        res << klass.new.foo(1, foo: 2)
        res
        "#,
    );
}

#[test]
fn ruby2_keywords_jit_tier() {
    // Hot loop so the JIT compiles the marked method and the delegation
    // call; the flagged-hash promotion happens on the IC-miss/argument
    // marshaling path and must keep working under the JIT.
    run_test(
        r#"
        def target(*args, **kw); [args, kw]; end
        class << self
          ruby2_keywords def m(*args); target(*args); end
        end
        res = []
        40.times do |i|
          res << m(a: i) << m({b: i})
        end
        res.last(4)
        "#,
    );
}

#[test]
fn flagged_hash_through_a_splat_into_a_callee_without_keywords() {
    // A `ruby2_keywords` Hash that ends a splatted argument list reaches
    // a callee that takes no keywords as an unflagged copy. The JIT's
    // in-line copy of a trailing splat into required parameters, and the
    // direct build of a forwarding call (zsuper), handed over the flagged
    // Hash itself.
    run_test_with_prelude(
        r#"
        res = []
        100.times do
          res = [c1(A1), c2(A1), c3(A2), c1(A0), c3(A3), y1(A1) { |h| flagged(h) },
                 y1(A1, &PK), B.new.m(k: 1), B.new.n(1, k: 1), B.new.o(1, k: 1),
                 Hash.ruby2_keywords_hash?(A1.last), d1(A1), d2(A2)]
        end
        res
        "#,
        r#"
        ruby2_keywords def cap(*a) = a
        def flagged(h) = h.is_a?(Hash) ? [h, Hash.ruby2_keywords_hash?(h)] : h
        def g1(h) = flagged(h)
        def g2(a, h) = [a, flagged(h)]
        def c1(a) = g1(*a)
        def c2(a) = g2(1, *a)
        def c3(a) = g2(*a)
        def y1(a) = yield(*a)
        def k1(a = nil, k: 0) = [a, k]
        def d1(a) = k1(*a)
        def d2(a) = k1(*a)
        class A
          def m(h) = Hash.ruby2_keywords_hash?(h)
          def n(a, h) = Hash.ruby2_keywords_hash?(h)
          def o(a, h = nil, *r) = Hash.ruby2_keywords_hash?(h)
        end
        class B < A
          ruby2_keywords def m(*args) = super
          ruby2_keywords def n(*args) = super(*args)
          ruby2_keywords def o(*args) = super
        end
        A0 = [{k: 1}]
        A1 = cap(k: 1)
        A2 = cap(1, k: 1)
        A3 = [1, {k: 1}]
        PK = proc { |h| flagged(h) }
        "#,
    );
}

/// #2793: a `**nil` callee takes no keywords, so a flagged Hash with
/// keywords in it is refused when a rest parameter would hold it, and
/// stays a positional argument (unflagged) when there is none.
#[test]
fn flagged_hash_splatted_into_a_nokey_callee() {
    run_test(
        r#"
        def mn(a, **nil) = [a]
        def mn2(*a, **nil) = a
        def mn3(a, b, **nil) = [a, b, Hash.ruby2_keywords_hash?(b)]
        def mn4(a, b = 5, **nil) = [a, b]
        def mn5(a, *r, **nil) = [a, r]
        ruby2_keywords def r2k(*a) = a
        fl = r2k(1, k: 9)
        fe = r2k(1, **{})
        res = []
        [
          -> { mn(*fl) }, -> { mn2(*fl) }, -> { mn3(*fl) }, -> { mn4(*fl) }, -> { mn5(*fl) },
          -> { mn(*fe) }, -> { mn2(*fe) }, -> { mn4(*fe) }, -> { mn5(*fe) },
          -> { mn2(0, *fl) }, -> { mn3(*fl, 2) }, -> { mn(1, k: 9) }, -> { mn(1, **{k: 9}) },
        ].each do |f|
          res << (f.call rescue [$!.class, $!.message])
        end
        res << fl << Hash.ruby2_keywords_hash?(fl.last)
        res
        "#,
    );
}

/// #2874: an empty flagged Hash at the tail of a splat passes no
/// keywords and is dropped, whatever the callee (a `ruby2_keywords` one
/// too). A block of required parameters alone then spreads a lone Array
/// that is left; any other block spreads nothing after a flagged Hash.
///
/// (Not here: a method or lambda with an optional parameter next to a
/// keyword, a `&blk` or a `**nil`, and no rest parameter. CRuby counts
/// the Hash out and still binds it to the optional parameter,
/// `def m(a, b = 5, k: 0)` answering `[1, {}, 0]` where `def m(a, b = 5)`
/// answers `[1, 5]`; monoruby drops it for both.)
#[test]
fn empty_flagged_hash_at_the_tail_of_a_splat_is_dropped() {
    run_test(
        r#"
        class R2kEmpty
          def pos(*a) = a
          def opt(a, b = 5) = [a, b]
          def req2(a, b) = [a, b]
          def post(a, *r, z) = [a, r, z]
          def kw(*a, **k) = [a, k]
          def kwo(*a, k: 0) = [a, k]
          def nk(*a, **nil) = a
          def y(a) = yield(*a)
          def y0(a) = yield(0, *a)
          ruby2_keywords def r(*a) = [a, a.last.is_a?(Hash) && Hash.ruby2_keywords_hash?(a.last)]
          def run
            fe = [1, Hash.ruby2_keywords_hash({})]
            fa = [[1, 2], Hash.ruby2_keywords_hash({})]
            f0 = [Hash.ruby2_keywords_hash({})]
            out = [
              -> { pos(*fe) }, -> { opt(*fe) }, -> { req2(*fe) }, -> { req2(0, *fe) },
              -> { post(*fe) }, -> { post(0, *fe) }, -> { pos(*f0) }, -> { pos(0, *f0) },
              -> { kw(*fe) }, -> { kwo(*fe) }, -> { nk(*fe) }, -> { nk(0, *fe) },
              -> { r(*fe) }, -> { r(0, *fe) }, -> { r(*f0) },
              -> { y(fe) { |*a| a } }, -> { y(fe) { |a, b| [a, b] } },
              -> { y(fe) { |a, b = 5| [a, b] } }, -> { y(fe) { |a| a } },
              -> { y0(fe) { |*a| a } }, -> { y0(fe) { |a, b, c| [a, b, c] } },
              -> { y(fa) { |a, b| [a, b] } }, -> { y(fa) { |a, b = 5| [a, b] } },
              -> { y(fa) { |a, *r| [a, r] } }, -> { y(fa) { |a| a } },
              -> { y(fa) { |a, b, k: 0| [a, b, k] } }, -> { y(fa) { |a, (b, c), d| [a, b, c, d] } },
              -> { y(f0) { |a, b| [a, b] } }, -> { y(f0) { |*a| a } },
              -> { proc { |a, b| [a, b] }.call(*fa) }, -> { proc { |a, b = 5| [a, b] }.call(*fa) },
              -> { proc { |a, *r| [a, r] }.call(*fa) }, -> { proc { |a, b, k: 0| [a, b, k] }.call(*fa) },
              -> { proc { |*a| a }.call(*fe) }, -> { proc { |a, b = 5| [a, b] }.(*fa) },
              -> { proc { |a, b = 5| [a, b] }.yield(*fa) }, -> { proc { |a, b = 5| [a, b] }[*fa] },
              -> { lambda { |a| a }.call(*fe) }, -> { lambda { |a, *r| [a, r] }.call(*fe) },
              -> { lambda { |a, b| [a, b] }.call(*fe) },
            ].map { |f| (f.call rescue [$!.class, $!.message]) }
            out << fe << Hash.ruby2_keywords_hash?(fe.last)
            out
          end
        end
        R2kEmpty.new.run
        "#,
    );
}
