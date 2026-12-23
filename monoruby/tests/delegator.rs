//! A method that takes `*rest, **kwrest[, &blk]` only to pass them on —
//! `def f(*a, **k, &b) = g(*a, **k, &b)` — is compiled as `def f(...) =
//! g(...)` is (`parser/prism_backend/delegator.rs`,
//! `ParamsInfo::forwards`): no rest `Array`, no keyword `Hash`, the bind
//! decided when the call is compiled. What must not change with it: what
//! the callee receives, which calls pass the block, how the method
//! reads (`parameters`, `arity`), and what its parameters are to code
//! that reaches them by name (`binding`, `eval`, a TracePoint).
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
    class T
      def m0 = :m0
      def mo(a = :none, b = 1) = [a, b]
      def mk(a = 0, k: 1, **r) = [a, k, r]
      def mreq(a, k:) = [a, k]
      def mr(*r, **k) = [r, k]
      def mp(a, *r, z) = [a, r, z]
      def mh(h) = h
      def mb(*a, **k) = [a, k, block_given? ? yield(*a) : :noblock]
      define_method(:dm) { |a, b = 5, *r, **k| [a, b, r, k] }

      def d_m0(*a, **k) = m0(*a, **k)
      def d_mo(*a, **k) = mo(*a, **k)
      def d_mk(*a, **k) = mk(*a, **k)
      def d_mreq(*a, **k) = mreq(*a, **k)
      def d_mr(*a, **k) = mr(*a, **k)
      def d_mp(*a, **k) = mp(*a, **k)
      def d_mh(*a, **k) = mh(*a, **k)
      def d_dm(*a, **k) = dm(*a, **k)
      def d_lead(x, *a, **k) = mr(x, :lead, *a, **k)
      def d_anon(*, **) = mr(*, **)
      def d_recv(*a, **k) = TGT.mo(*a, **k)
      def d_new(*a, **k) = Tgt.new(*a, **k).v
      def d_send(n, *a, **k, &b) = send(n, *a, **k, &b)
      def d_psend(n, *a, **k, &b) = TGT.public_send(n, *a, **k, &b)
      def d_two(*a, **k)
        @n = 1
        r = mr(*a, **k)
        [r, mr(0, *a, **k), mk(*a, **k)]
      end

      def b_no(*a, **k) = mb(*a, **k)
      def b_yes(*a, **k, &b) = mb(*a, **k, &b)
      def b_drop(*a, **k, &b) = mb(*a, **k)
      def b_anon(*, **, &) = mb(*, **, &)
      def b_anon_no(*, **) = mb(*, **)
      def b_both(*a, **k, &b) = [mb(*a, **k, &b), mb(*a, **k)]
    end
    class Tgt
      attr_reader :v
      def initialize(a = 1, k: 2) = @v = [a, k]
      def mo(a, b = 1) = [a, b]
      private def pv(a) = a
    end
    class U < T
      def mr(*a, **k, &b) = [:u, super(*a, **k, &b)]
      def mb(*a, **k) = [:u, super(*a, **k)]
      def mo(*a, **k)
        r = super(*a, **k)
        [:u, r]
      end
    end
    TGT = Tgt.new
    O = T.new
    OU = U.new
    H = {x: 1}
    SH = {"s" => 1}
    def t
      yield
    rescue => e
      [e.class, e.message[0, 48]]
    end
"##;

#[test]
fn delegator_passes_what_it_is_given() {
    run_test_with_prelude(
        r##"
        %i(d_m0 d_mo d_mk d_mreq d_mr d_mp d_mh d_dm d_lead d_anon d_recv d_new d_two).map do |n|
          [n,
           t { O.send(n) },
           t { O.send(n, 1) },
           t { O.send(n, 1, 2) },
           t { O.send(n, 1, 2, 3) },
           t { O.send(n, k: 5) },
           t { O.send(n, 1, k: 5) },
           t { O.send(n, 1, k: 5, z: 6) },
           t { O.send(n, 1, z: 6) },
           t { O.send(n, H) },
           t { O.send(n, 1, H) },
           t { O.send(n, 1, **H) },
           t { O.send(n, **{}) },
           t { O.send(n, *[1, 2]) },
           t { O.send(n, *[1, H]) },
           t { O.send(n, SH) },
           t { O.send(n, "s" => 1) },
           t { O.send(n, [1, 2]) },
           t { O.send(n, nil) }]
        end
        "##,
        PRELUDE,
    );
}

/// The same sites written out, so that each delegator is entered by a
/// call the JIT compiles (and inlines the delegator into).
#[test]
fn delegator_at_compiled_call_sites() {
    run_test_with_prelude(
        r##"
        [O.d_mo, O.d_mo(1), O.d_mo(1, 2), t { O.d_mo(1, 2, 3) }, t { O.d_mo(1, z: 2) }, O.d_mo(H), O.d_mo(*[1, 2]),
         O.d_mk, O.d_mk(1), O.d_mk(1, k: 2), O.d_mk(1, k: 2, z: 3), O.d_mk(k: 4), O.d_mk(1, **H), O.d_mk(**{}), t { O.d_mk(1, 2) },
         t { O.d_mreq(1) }, O.d_mreq(1, k: 2), t { O.d_mreq(1, k: 2, z: 3) },
         O.d_mr, O.d_mr(1, 2, k: 3), O.d_mr(H), O.d_mr("s" => 1), O.d_mr(*[1, 2], **H),
         t { O.d_mp(1) }, O.d_mp(1, 2), O.d_mp(1, 2, 3, 4),
         O.d_mh(H), O.d_mh(x: 1), t { O.d_mh },
         O.d_dm(1), O.d_dm(1, 2, 3, z: 4),
         O.d_lead(1), O.d_lead(1, 2, z: 3), t { O.d_lead },
         O.d_anon, O.d_anon(1, z: 2),
         O.d_recv(1), O.d_recv(1, 2), t { O.d_recv }, t { O.d_recv(1, z: 2) },
         O.d_new, O.d_new(5), O.d_new(5, k: 6), t { O.d_new(5, z: 6) },
         O.d_send(:mo, 1), O.d_send(:mk, 1, k: 3), O.d_send(:mb, 1) { |x| x * 2 }, t { O.d_send(:nope, 1) }, t { O.d_send },
         O.d_psend(:mo, 1), t { O.d_psend(:pv, 1) }, t { O.d_psend(:nope) },
         O.d_two, O.d_two(1, z: 2), O.d_two(1, k: 2),
         OU.d_mr(1, z: 2), OU.d_mo(1), OU.d_mo(1, 2), t { OU.d_mo(1, 2, 3) }, OU.d_two(3)]
        "##,
        PRELUDE,
    );
}

/// `g(*a, **k)` passes no block where `g(...)` would; `g(*a, **k, &b)`
/// passes the method's, and a `super(*a, **k)` passes it either way.
#[test]
fn delegator_passes_the_block_only_where_it_says() {
    run_test_with_prelude(
        r##"
        pr = proc { |x| [:pr, x] }
        %i(b_no b_yes b_drop b_anon b_anon_no b_both).map do |n|
          [n,
           O.send(n, 1),
           O.send(n, 1) { |x| x + 1 },
           O.send(n, 1, z: 2) { |x| x + 1 },
           O.send(n, 1, &pr),
           O.send(n, 1, &:succ),
           O.send(n, 1, &nil),
           OU.send(n, 1) { |x| x + 2 }]
        end + [O.b_no(1) { 2 }, O.b_yes(1) { |x| x + 2 }, O.b_drop(1) { 2 }, O.b_anon(1) { |x| x + 2 },
               O.b_anon_no(1) { 2 }, O.b_both(1) { |x| x + 2 }, OU.b_no(1) { |x| x + 3 }, OU.b_yes(1) { |x| x + 3 }]
        "##,
        PRELUDE,
    );
}

/// Entered by calls that do not inline it: a `Method` object, and a site
/// that meets more classes than it specializes for.
#[test]
fn delegator_entered_without_inlining() {
    run_test_with_prelude(
        r##"
        m = %i(d_mo d_mk d_mr b_no b_yes d_send d_new).to_h { |n| [n, O.method(n)] }
        ks = [T, U, Class.new(T), Class.new(T), Class.new(U), Class.new(T) { def mr(*a, **k) = [:own, a, k] }]
        r = []
        6.times do |i|
          r << [m[:d_mo].call(i), m[:d_mk].call(i, k: 2), m[:d_mk].call(k: 7, q: i), m[:d_mk].call,
                m[:d_mr].call(*[1, 2][0, i % 3]), m[:b_no].call(i) { 9 }, m[:b_yes].call(i) { |x| x + 9 },
                m[:d_send].call(:mr, i, z: 1), m[:d_new].call(i),
                ks[i].new.d_mr(i % 3, z: i % 2), ks[i].new.d_mr(*[1, 2][0, i % 3]), ks[i].new.d_two(i)]
        end
        r
        "##,
        PRELUDE,
    );
}

/// The parameters have names, and whatever reaches them by name finds
/// the `Array` and the `Hash` there: a `Binding`, a string `eval`, a
/// TracePoint's binding of the frame it stopped.
#[test]
fn delegator_parameters_by_name() {
    run_test_with_prelude(
        r##"
        seen = []
        tp = TracePoint.new(:call) do |tp|
          if %i(d_mo d_mk bnd).include?(tp.method_id)
            b = tp.binding
            seen << [tp.method_id, b.local_variable_get(:a), b.local_variable_get(:k), b.local_variables]
          end
        end
        tp.enable { O.d_mo(1); O.d_mk(1, k: 2, z: 3); N.bnd(4) }
        [N.bnd, N.bnd(1), N.bnd(1, z: 2), N.bnd(*[1, 2], **H),
         N.evl, N.evl(1), N.evl(z: 1),
         N.lv(1), N.lv(1) { 2 },
         N.snd(:binding).local_variables, N.snd(:binding).local_variable_get(:k), N.snd(:binding).local_variable_get(:a),
         N.snd(:binding) { 2 }.local_variables, t { N.snd(:binding, 1) }, t { N.snd(:binding, z: 1) },
         N.set(1), N.set(1, z: 2),
         seen]
        "##,
        &format!(
            "{PRELUDE}{}",
            r##"
    class Named < T
      def bnd(*a, **k) = [binding.local_variable_get(:a), binding.local_variable_get(:k), mr(*a, **k)]
      def evl(*a, **k) = [mr(*a, **k), eval("[a, k]"), mr(*a, **k)]
      def lv(*a, **k, &b) = [local_variables, mr(*a, **k, &b)]
      def snd(n, *a, **k, &b) = send(n, *a, **k, &b)
      def set(*a, **k)
        b = binding
        b.local_variable_set(:a, [:set])
        b.local_variable_set(:k, {set: 1})
        mr(*a, **k)
      end
    end
    N = Named.new
            "##
        ),
    );
}

/// Still `*a, **k, &b` to whoever asks.
#[test]
fn delegator_reads_as_written() {
    run_test_with_prelude(
        r##"
        %i(d_mo d_lead d_anon d_send b_yes b_anon b_no).map do |n|
          m = T.instance_method(n)
          [n, m.parameters, m.arity, O.method(n).to_proc.arity, O.method(n).to_proc.lambda?]
        end + %i(d_mo d_lead d_send b_yes).map { |n| T.instance_method(n).inspect.sub(/ \S+:\d+>\z/, ">") }
        "##,
        PRELUDE,
    );
}

/// Methods of the same parameters that are *not* delegators: one that
/// reads a parameter anywhere else, passes only one of the two, puts
/// something between them, or has a block literal in its body.
#[test]
fn not_a_delegator() {
    run_test_with_prelude(
        r##"
        %i(n1 n2 n3 n4 n5 n6 n7 n8 n9 n10 n11 n12).map do |n|
          [n, t { X.send(n) }, t { X.send(n, 1) }, t { X.send(n, 1, 2, z: 3) }, t { X.send(n, 1, k: 3) }, t { X.send(n, 1) { |x| x } }]
        end
        "##,
        &format!(
            "{PRELUDE}{}",
            r##"
    class Not < T
      def n1(*a, **k) = [a, k]
      def n2(*a, **k) = (a.size > 5 ? nil : mr(*a, **k))
      def n3(*a, **k) = mr(*a)
      def n4(*a, **k) = mr(**k)
      def n5(*a, **k) = (k = k.merge(q: 1); mr(*a, **k))
      def n6(*a, **k) = [1].map { mr(*a, **k) }
      def n7(*a, **k) = mr(*a, q: 1, **k)
      def n8(*a, **k, &b) = mb(*a, **k, &b) + [b.class]
      def n9(*a, **k) = mr(*a, **k, **k)
      def n10(*a, **k) = mr(*k, **{})
      def n11(*a, **k) = [mr(*a, **k), a, k]
      def n12(*a, **k) = [mr(*a, **k), [1].map { |x| x + 1 }]
    end
    X = Not.new
            "##
        ),
    );
}
