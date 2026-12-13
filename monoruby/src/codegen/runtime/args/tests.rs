use crate::tests::*;

/// The inlined block-style single-Array auto-splat (`YieldArrayExpand`):
/// a hot specialized `yield` of one value into a plain multi-parameter
/// block fills the parameters from the Array in machine code. Every
/// shape the fill has to get right is driven through one hot call site
/// per case and pinned to CRuby: exact length, short (nil-fill), empty
/// (whose heap data pointer may be dangling — the bounds check must keep
/// it unread), long (extras dropped), inline vs heap storage, and a
/// three-parameter block.
#[test]
fn yield_array_expand_jit() {
    run_test(
        r#"
            def drive(a)
              acc = []
              a.each_with_yield { |k, v| acc << [k, v] }
              acc
            end
            class Array
              def each_with_yield
                i = 0
                n = size
                while i < n
                  yield self[i]
                  i += 1
                end
                self
              end
            end
            exact = [[1, 2], [:a, :b]]
            short = [[1], []]
            long  = [[1, 2, 3, 4]]
            heap  = [(1..10).to_a]          # > inline capacity
            out = []
            n = 0
            while n < 30
              out = [drive(exact), drive(short), drive(long), drive(heap)]
              n += 1
            end
            out
            "#,
    );
    // Three parameters, same machinery.
    run_test(
        r#"
            def drive3(a)
              acc = []
              a.each_with_yield3 { |x, y, z| acc << [x, y, z] }
              acc
            end
            class Array
              def each_with_yield3
                i = 0
                n = size
                while i < n
                  yield self[i]
                  i += 1
                end
                self
              end
            end
            r = nil
            n = 0
            while n < 30
              r = drive3([[1, 2, 3], [1, 2], [1], [], [1, 2, 3, 4, 5]])
              n += 1
            end
            r
            "#,
    );
}

/// The values the inline fast path must NOT swallow: a non-Array scalar
/// (first param takes it, rest nil), a `#to_ary` respondent (whose
/// coercion runs Ruby code), and an Array subclass (splatted directly,
/// `#to_ary` NOT consulted). One call site sees all of them interleaved
/// with plain Arrays, so the compiled fast path and its slow branch are
/// both exercised in a single unit.
#[test]
fn yield_array_expand_jit_slow_paths() {
    run_test(
        r#"
            def drive(a)
              acc = []
              a.each_with_yield { |k, v| acc << [k, v] }
              acc
            end
            class Array
              def each_with_yield
                i = 0
                n = size
                while i < n
                  yield self[i]
                  i += 1
                end
                self
              end
            end
            class Pairish
              def initialize(k, v); @k = k; @v = v; end
              def to_ary; [@k, @v]; end
            end
            class MyArray < Array; end

            sub = MyArray.new
            sub << :s1 << :s2 << :s3
            mixed = [[1, 2], :scalar, Pairish.new(:pk, :pv), sub, nil, 4.5]
            out = nil
            n = 0
            while n < 30
              out = drive(mixed)
              n += 1
            end
            out
            "#,
    );
}

#[test]
fn lazy_forwarding() {
    // The lazy `(...)`-forwarding convention: a flat call into a pure
    // forwarding trampoline defers the rest-Array materialization
    // (Fixnum(callid) marker in the rest slot), resolved at the
    // forwarding call from the original caller's argument slots.
    run_test(
        r#"
            def t(a, b = :d, *r, k: 1, &blk); [a, b, r, k, blk ? blk.call : nil]; end
            def f(...) = t(...)
            def lead(x, ...) = t(x, ...)
            def g2(...) = t(...)
            def nested(...) = g2(...)
            res = []
            res << f(1)
            res << f(1, 2, 3, 4)
            res << f(1, 2, k: 9)
            res << (f(1) { :blk })
            res << lead(10, 20, 30)
            res << nested(5, 6, 7, k: 2)
            res
            "#,
    );
}

#[test]
fn lazy_forwarding_escape() {
    // Escapes from the lazy convention must observe a materialized
    // rest: a zsuper of a reassigned named rest (a genuine user
    // Fixnum in a splat slot), zsuper reached through string-eval
    // and through a captured Binding, and `send` forwarding.
    run_test(
        r#"
            class A
              def m(*a, **k); [:A, a, k]; end
            end
            class B < A
              def m(*r); r = 7; super; end
            end
            class C < A
              def m(...); eval("super"); end
            end
            class D < A
              def m(...); b = binding; b.eval("super"); end
            end
            def t(*a, **k) = [:t, a, k]
            def fs(...) = send(:t, ...)
            res = []
            res << B.new.m(1, 2)
            res << C.new.m(1, 2, x: 9)
            res << C.new.m
            res << D.new.m(3, 4)
            res << fs(1, 2, z: 3)
            res << fs
            res
            "#,
    );
}

#[test]
fn lazy_forwarding_class_new() {
    // The motivating shape: a Ruby-level `Class#new` trampoline
    // (allocate + forwarded initialize). Positional, keyword, and
    // arity-error behavior must match an eager forward.
    run_test(
        r#"
            class Foo
              attr_reader :a, :b, :k
              def initialize(a = nil, b = nil, **k); @a = a; @b = b; @k = k; end
            end
            class Class
              def rnew(...)
                o = allocate
                o.send(:initialize, ...)
                o
              end
            end
            def strict(x, y) = [x, y]
            def fwd(...) = strict(...)
            res = []
            o = Foo.rnew(1, 2)
            res << [o.a, o.b, o.k]
            o = Foo.rnew(7, x: 5)
            res << [o.a, o.b, o.k]
            res << (begin; fwd(1); rescue ArgumentError => e; e.message; end)
            res << fwd(1, 2)
            res
            "#,
    );
}

#[test]
fn lazy_forwarding_keywords() {
    // Literal keywords into a lazy `(...)` trampoline (the Ruby
    // `Class#new`, user-defined forwarders) defer like positionals:
    // the `**kwrest` slot holds the marker and the consume binds the
    // original site's keyword window. Everything a direct call would
    // do — defaults, duplicate keys, `**rest` surplus, errors — must
    // hold, as must the shapes that still materialize (a callee that
    // takes no keywords, a `**h` site) and an observer (`binding`).
    run_test(
        r#"
            class LK1; def initialize(a:, b: 2); @a = a; @b = b; end; def v = [@a, @b]; end
            class LK2; def initialize(x, a:, **rest); @v = [x, a, rest]; end; def v = @v; end
            class LK3; def initialize(h); @h = h; end; def v = @h; end
            class LK4; def initialize(x = 0, k: :d); @v = [x, k]; end; def v = @v; end
            class LK5; def initialize(a:); @v = [a, yield]; end; def v = @v; end
            LKS ||= Struct.new(:a, :b, keyword_init: true)
            class LK6; def initialize(a:); @v = binding.local_variable_get(:a); end; def v = @v; end
            class LK7; def self.new(...) = super(...); def initialize(a:) = @a = a; def v = @a; end
            class LK8; def initialize(a, b:); @v = [a, b]; end; def v = @v; end
            def lk_mk(...) = LK8.new(...)
            res = []
            30.times do |i|
              res << LK1.new(a: i).v
              res << LK1.new(b: 5, a: 1).v
              res << LK2.new(1, a: 2, z: 3, y: 4).v
              res << LK3.new(a: 1).v
              res << LK4.new(k: 9).v
              res << LK4.new(1).v
              res << LK5.new(a: 1) { :blk }.v
              res << LKS.new(a: 1, b: 2).to_a
              res << LK6.new(a: 4).v
              res << LK7.new(a: 7).v
              res << lk_mk(1, b: 2).v
              h = {a: 3}
              res << LK1.new(**h).v
              res << (begin; LK1.new(b: 1); rescue ArgumentError => e; e.message; end)
              res << (begin; LK1.new(a: 1, c: 1); rescue ArgumentError => e; e.message; end)
              res << (begin; LK1.new(1, a: 1); rescue ArgumentError => e; e.message; end)
              res << (begin; Object.new(a: 1); rescue ArgumentError => e; e.message; end)
            end
            res.uniq
            "#,
    );
}

#[test]
fn class_new_native_initialize() {
    // With the Ruby-level `Class#new`, an argument-less class's
    // `initialize` resolves to the native `BasicObject#initialize`
    // (arity 0) — the forward must dispatch there (D1 source-routes
    // natives too) and keep CRuby's strict arity: `Object.new(1)`
    // raises ArgumentError instead of being silently accepted (the
    // old Ruby-level `Object#initialize(...)` swallowed anything).
    run_test(
        r#"
            class NoArg; end
            res = []
            res << NoArg.new.class.to_s
            res << (begin; Object.new(1); rescue ArgumentError => e; e.message; end)
            res << (begin; NoArg.new(k: 1); rescue ArgumentError => e; e.class.to_s; end)
            res << Object.instance_method(:initialize).owner.to_s
            res
            "#,
    );
}

#[test]
fn forwarded_bare_kwrest_callee() {
    // A callee whose only keyword surface is a bare `**kwrest` (no
    // declared keyword names) is admitted to the forwarding fast
    // path; the kwrest slot must still be initialized. An iseq
    // callee sees `{}` (its prologue's `CheckKwRest` turns the
    // stored nil into an empty Hash), and forwarded keywords must
    // still arrive intact.
    run_test(
        r#"
            class K; def initialize(*a, **kw); @a = a; @kw = kw; end
                     attr_reader :a, :kw; end
            class F; def initialize(x, **kw); @x = x; @kw = kw; end
                     attr_reader :x, :kw; end
            def fwd(...) = K.new(...)
            res = []
            o = K.new;            res << [o.a, o.kw]
            o = K.new(1, 2);      res << [o.a, o.kw]
            o = K.new(1, x: 3);   res << [o.a, o.kw]
            o = fwd(5, y: 6);     res << [o.a, o.kw]
            o = fwd;              res << [o.a, o.kw]
            o = F.new(7);         res << [o.x, o.kw]
            o = F.new(7, z: 8);   res << [o.x, o.kw]
            res
            "#,
    );
}

#[test]
fn forwarded_struct_construction() {
    // `Struct#initialize` is a native registered with rest + kwrest
    // (for `keyword_init:`), which used to disqualify it from every
    // forwarding fast path. It now takes the specialized helper, so
    // exercise the shapes that path has to get right.
    run_test(
        r#"
            S = Struct.new(:a, :b)
            K = Struct.new(:x, keyword_init: true)
            U = Struct.new(:v) do
              def initialize(v); super(v * 2); end
            end
            res = []
            res << S.new(1, 2).to_a
            res << S.new(1).to_a
            res << S[3, 4].to_a
            res << K.new(x: 9).x
            res << K[x: 8].x
            res << U.new(21).v
            res << (begin; S.new(1, 2, 3); rescue ArgumentError => e; e.message; end)
            res << S.new(1, 2).frozen?
            res
            "#,
    );
}

#[test]
fn no_keywords_parameter() {
    // `**nil` accepts no keywords: passing any keyword raises
    // ArgumentError("no keywords accepted"), while no keywords / an
    // empty `**{}` splat is fine. Applies to lambdas and methods.
    run_test(
        r#"
            def rescue_msg
              yield; :no_error
            rescue ArgumentError => e
              e.message
            end
            l1 = ->(**nil) { :ok }
            l2 = lambda { |a, **nil| a }
            def m(**nil); :mok; end
            full = { a: 1 }
            empty = {}
            [
              rescue_msg { l1.call(a: 1) },
              l1.call,
              l1.call(**{}),
              l1.call(**empty),
              rescue_msg { l1.call(**full) },   # non-empty hash splat
              l2.call(3),
              rescue_msg { l2.call(3, b: 4) },
              m,                                 # method dispatch, no kw
              rescue_msg { m(x: 1) },            # method dispatch, literal kw
              rescue_msg { m(**full) },          # method dispatch, hash splat
              m(**empty),                        # method dispatch, empty splat
            ]
            "#,
    );
}

#[test]
fn no_keywords_parameter_with_positional() {
    // With a required positional param, `**nil` still rejects keywords
    // with "no keywords accepted" — the keyword must NOT be reinterpreted
    // as the positional argument (which would raise a bogus "wrong
    // number of arguments"). A hash passed positionally still binds.
    run_test(
        r#"
            def rescue_msg
              yield; :no_error
            rescue ArgumentError => e
              e.message
            end
            def m(a, **nil); a; end
            [
              m({a: 1}),                       # positional hash binds to `a`
              m({"a" => 1}),                   # string-key positional hash
              rescue_msg { m(a: 1) },          # literal keyword -> rejected
              rescue_msg { m(**{a: 1}) },      # hash splat -> rejected
              rescue_msg { m("a" => 1) },      # non-symbol keyword -> rejected
              m(7),                            # plain positional
            ]
            "#,
    );
}

#[test]
fn no_keywords_parameter_local_variables_and_parameters() {
    // `**nil` binds no local (it must not appear in `local_variables`)
    // but `#parameters` still reports it as `[:nokey]`.
    run_test(
        r#"
            def m(a, **nil); local_variables; end
            m(1)
            "#,
    );
    run_test(
        r#"
            def m(a, **nil); end
            method(:m).parameters
            "#,
    );
}

#[test]
fn zsuper_reassigned_scalar_rest() {
    // `def m(*r); r = scalar; super; end` forwards the reassigned
    // rest via zsuper. CRuby wraps a scalar into `[scalar]` and
    // treats `nil` as empty; previously this aborted the process
    // (`expect("splat must be array")`).
    run_test(
        r#"
            class A; def a(*r); r; end; end
            class B < A; def a(*r); r = "foo"; super; end; end
            B.new.a("bar")
            "#,
    );
    run_test(
        r#"
            class A2; def a(*r, **k); [r, k]; end; end
            class B2 < A2; def a(*r); r = 7; super; end; end
            B2.new.a(1, 2)
            "#,
    );
    run_test(
        r#"
            class A3; def a(*r); r; end; end
            class B3 < A3; def a(*r); r = nil; super; end; end
            B3.new.a(1, 2)
            "#,
    );
}

/// The generic keyword-binding path (`hash_splat_and_kw_rest`) with
/// every source it merges: literal `k: v` pairs, one or more `**hash`
/// splats, declared keyword parameters and a `**kwrest`; a
/// keyword-less callee reached through a splat; and the error order
/// (a missing required keyword before an unknown one). Compared
/// against CRuby, with the JIT warm.
#[test]
fn keyword_binding_sources() {
    run_tests(&[
        r#"def m(a:, **rest) = [a, rest]; h = {a: 1, b: 2, "c" => 3}; [m(**h), m(z: 0, **h), m(**h, **{d: 4}), m(a: 5), m(a: 6, **{})]"#,
        // (A literal pair *after* a `**hash` is not covered: bytecodegen
        // lays literal pairs out ahead of every splat, so `n(**h, b: 2)`
        // yields `{b: 2, a: 1}` where CRuby keeps source order.)
        r#"def n(**o) = o; h = {a: 1}; r = n(**h); [r, r.equal?(h), n(b: 2, **h), n(**h, **{c: 3}), n(**{}), n]"#,
        r#"def pw(x, *r) = [x, r]; a = [1, 2]; [pw(*a, k: 3), pw(1, k: 3), pw(*a), pw(*a, **{})]"#,
        r#"def q(x:, y: 2) = [x, y]; g = {x: 1}; h = {y: 9}; [q(**g), q(**g, **h), q(**h, x: 0)]"#,
        r#"def m(x:) = x; e = []; e << (m(y: 1) rescue $!.message); e << (m(**{y: 1}) rescue $!.message); e << (m(x: 1, y: 2) rescue $!.message); e << (m(**{x: 1, "y" => 2}) rescue $!.message); e"#,
        r#"def f(**nil) = :ok; e = [f, f(**{})]; e << (f(k: 1) rescue $!.message); e << (f(**{k: 1}) rescue $!.message); e"#,
        r#"class Kw; def initialize(a, b: 1, **o) = (@v = [a, b, o]); attr_reader :v; end; h = {b: 2, c: 3}; [Kw.new(1).v, Kw.new(1, **h).v, Kw.new(1, c: 4, **{d: 5}).v, Kw.new(*[1], **h).v]"#,
        // `**obj` goes through `#to_hash` (and its two failure shapes),
        // and a key present in two `**` sources takes the later value.
        r#"class ToH; def initialize(h) = (@h = h); def to_hash = @h; end; class BadH; def to_hash = 42; end; def m(a:, **r) = [a, r]; e = [m(**ToH.new({a: 1, b: 2})), m(x: 0, **ToH.new({a: 3}))]; e << (m(**BadH.new) rescue [$!.class, $!.message]); e << (m(**Object.new) rescue [$!.class, $!.message]); e << m(**{a: 1, b: 2}, **{a: 9}); e"#,
        // The invoker path (a call the runtime starts, here `send`)
        // binds keywords too, and reports an unknown one as the
        // call-site path does.
        r#"def m(a:, **r) = [a, r]; def n(a: 1) = a; e = [send(:m, a: 1, **{c: 2}), send(:m, a: 5, c: 6), send(:n, a: 2)]; e << (send(:n, b: 1) rescue [$!.class, $!.message]); e << (send(:n, b: 1, c: 2) rescue [$!.class, $!.message]); e << (send(:n, **{"b" => 1}) rescue [$!.class, $!.message]); e"#,
        // A ruby2_keywords forward delivers the flagged trailing hash
        // as keywords; a plain Hash argument stays positional.
        r#"def m(a:, **r) = [a, r]; def fwd(*args) = m(*args); ruby2_keywords :fwd; e = [fwd(a: 7, b: 8)]; e << (fwd({a: 7}) rescue [$!.class, $!.message]); e"#,
    ]);
}

/// Calls the runtime starts (the invoker path: `send`, a `==` from
/// `Array#include?`, a builtin yielding into a block, `method_missing`
/// reached from a runtime call) bind positionals through
/// `invoker_arguments_inner`; its keyword-less fast path must give
/// every arity shape the same answer as the general path, and stay
/// out of the block auto-splat case.
#[test]
fn positional_invoker_shapes() {
    run_tests(&[
        r#"def m2(a, b) = [a, b]; def mo(a, b = 2) = [a, b]; def mr(a, *r) = [a, r]; def mp(a, *r, z) = [a, r, z]; def m0 = :none; [send(:m2, 1, 2), send(:mo, 1), send(:mo, 1, 3), send(:mr, 1), send(:mr, 1, 2, 3), send(:mp, 1, 2), send(:mp, 1, 2, 3, 4), send(:m0)]"#,
        r#"def m2(a, b) = [a, b]; e = []; e << (send(:m2, 1) rescue $!.message); e << (send(:m2, 1, 2, 3) rescue $!.message); e << (send(:m0x) rescue $!.class); e"#,
        r#"class Eq; attr_reader :v; def initialize(v) = (@v = v); def ==(o) = o.is_a?(Eq) && o.v == @v; end; a = [Eq.new(1), Eq.new(2)]; [a.include?(Eq.new(2)), a.include?(Eq.new(3)), a.index(Eq.new(1)), [1, [2, 3]].include?([2, 3])]"#,
        r#"r = []; [[1, 2], [3, 4]].each { |a, b| r << [a, b] }; [[1, 2]].each { |a| r << a }; {k: 1}.each { |k, v| r << [k, v] }; {k: 1}.each { |kv| r << kv }; [[1, [2, 3]]].each { |a, (b, c)| r << [a, b, c] }; r"#,
        r#"class MM; def method_missing(n, *a) = [n, a]; def respond_to_missing?(*) = true; end; o = MM.new; [o.send(:zz, 1, 2), o.zz(3), [o].map { |x| x.yy }, o.public_send(:ww)]"#,
        r#"def blk = yield(1, 2); def blk1 = yield([1, 2]); [blk { |a, b| [a, b] }, blk1 { |a, b| [a, b] }, blk1 { |a| a }, blk { |a| a }, blk { |*a| a }, blk1 { |a, *b| [a, b] }]"#,
    ]);
}

#[test]
fn missing_required_keyword() {
    // issue #707: a call without one of the required keyword
    // arguments must raise ArgumentError (`missing keyword: :x`)
    // instead of silently binding nil. Compare the exact message
    // with CRuby via the rescue idiom; `run_test`'s warm-up loop
    // also exercises the JIT path.
    let msg = "def msg; yield; \"no error\"; rescue ArgumentError => e; e.message; end;";
    run_test(&format!(
        "{msg} def m(x:, y: 10) = [x, y]; msg {{ m(y: 1) }}"
    ));
    run_test(&format!("{msg} def m(x:, y:) = [x, y]; msg {{ m() }}"));
    run_test(&format!("{msg} def m(x:, **r) = [x, r]; msg {{ m(a: 1) }}"));
    run_test(&format!("{msg} def m(x:) = x; msg {{ m(**{{}}) }}"));
    // A hash splat *can* supply the required keyword.
    run_test(&format!(
        "{msg} def m(x:) = x; h = {{x: 5}}; [msg {{ m(**h) }}, m(**h)]"
    ));
    // Positional arity errors win and mention the required keywords.
    run_test(&format!("{msg} def m(a, x:) = [a, x]; msg {{ m() }}"));
    run_test(&format!("{msg} msg {{ lambda {{ |a, x:, y:| }}.call }}"));
    // Native forwarding (Class#new), send, Method#call, procs,
    // blocks, and define_method all take the invoker/blocks paths.
    run_test(&format!(
        "{msg} class KwOnly; def initialize(x:, y: 10) = @x = x; end; msg {{ KwOnly.new(y: 1) }}"
    ));
    run_test(&format!("{msg} def m(x:) = x; msg {{ send(:m) }}"));
    run_test(&format!("{msg} def m(x:) = x; msg {{ method(:m).call }}"));
    run_test(&format!("{msg} msg {{ proc {{ |x:| x }}.call }}"));
    run_test(&format!("{msg} msg {{ [1].each {{ |x:| x }} }}"));
    run_test(&format!(
        "{msg} define_method(:dm) {{ |x:| x }}; msg {{ dm }}"
    ));
    run_test(&format!(
        "{msg} def m(x:, y: 10) = [x, y]; def fw(...) = m(...); [msg {{ fw(y: 2) }}, fw(x: 9)]"
    ));
    // Optional-only keywords still default without error.
    run_test("def m(y: 10) = y; [m, m(y: 1)]");
}

#[test]
fn kwarg_nonsymbol_key_no_panic() {
    // A non-Symbol key passed where keyword params are expected
    // (no **rest) is an "unknown keyword" reported via inspect;
    // previously `as_symbol().unwrap()` aborted the process.
    run_test_error(r#"def m(a:); a; end; m("a"=>1)"#);
    run_test_error(r#"def m(a:); end; m(:a=>1, "b"=>2)"#);
    run_test_error(r#"def m(a:); end; m(:a=>1, :c=>2)"#);
    // **rest accepts non-Symbol keys verbatim.
    run_test(r#"def m(**k); k; end; m("a"=>1, :b=>2)"#);
    run_test(r#"def m(a:); a; end; m(a: 5)"#);
}
