//! A block called where the JIT did not inline it: the generic `yield`,
//! and `Proc#call` compiled as one.
//!
//! * A `yield` to the block literal of a caller (a proxy in the frame's
//!   block slot) finds the literal's frame in machine code — the shared
//!   `yield_block` / `yield_proxy` of the VM and the JIT — and asks
//!   `runtime::get_yield_data` only for what that does not answer.
//! * `recv.call(..)` on a Proc with no block (`.()`, `[]`, `yield`, `===`
//!   too) is the same block call with the Proc read from the receiver's
//!   slot (`builtins::proc::proc_call_inline`), without the native
//!   method's frame.
//!
//! Neither may change an answer, so every case here runs long enough to
//! be compiled (`t` reports each distinct result of its block in order:
//! an interpreted answer that differed from the compiled one would show
//! up as a second element) and is compared with CRuby.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
def t(n = N)
  r = []
  n.times do
    v = begin
      yield
    rescue Exception => e
      "#{e.class}: #{e.message}"
    end
    r << v if r.empty? || r.last != v
  end
  r
end

def mk_ret = proc { return 1 }
def mk_brk = proc { break 2 }
def mk_nxt = proc { next 3 }
def mk_raise = proc { |x| raise "boom#{x}" }
RET = mk_ret; BRK = mk_brk; NXT = mk_nxt; RAISE = mk_raise
L1 = lambda { |x| x + 1 }
L0 = lambda { 0 }
L2 = lambda { |x, y| [x, y] }
LO = lambda { |x, y = 9| [x, y] }
LR = lambda { |x, *y| [x, y] }
LK = lambda { |x, k: 1| [x, k] }
P1 = proc { |x| x }
P2 = proc { |x, y| [x, y] }
PR = proc { |x, *y| [x, y] }
PO = proc { |x, y = 9| [x, y] }
PK = proc { |x, k: 1| [x, k] }
PB = proc { |x, &b| b ? b.call(x) : x }
PN = proc { _1 * 2 }
PI = proc { it * 3 }
PD = proc { |(a, b), c| [a, b, c] }
SYM = :upcase.to_proc
SYM2 = :+.to_proc
METH = 1.method(:+).to_proc
CUR = lambda { |a, b| a + b }.curry
class MyProc < Proc; end
SUB = MyProc.new { |x| x * 2 }
class Callable; def call(x) = x + 100; end

def c1(f, *a) = f.call(*a)
def c_0(f) = f.call
def c_1(f, a) = f.call(a)
def c_2(f, a, b) = f.call(a, b)
def c_3(f, a, b, c) = f.call(a, b, c)
def d_1(f, a) = f.(a)
def i_1(f, a) = f[a]
def y_1(f, a) = f.yield(a)
def e_1(f, a) = f === a
def cw(f, a) = (case a; when f then :hit; else :miss; end)
def k_1(f, a) = f.call(a, k: 5)
def k_s(f, h) = f.call(1, **h)
def s_2(f, v) = f.call(0, *v)
def s_k(f, v, h) = f.call(*v, **h)
def b_1(f, a) = f.call(a) { |x| x * 10 }
def ba_1(f, a, &b) = f.call(a, &b)
"##;

fn check(body: &str) {
    // Enough turns for `t`, its block and the helpers to be compiled
    // under the harness's thresholds, fewer where every safepoint
    // collects.
    let n = if cfg!(feature = "gc-stress") { 50 } else { 150 };
    run_test_once(&format!("N = {n}\n{PRELUDE}\n{body}"));
}

#[test]
fn proc_call_plain_arguments() {
    check(
        r##"
        [
          t { [c_1(L1, 1), d_1(L1, 2), i_1(L1, 3), y_1(L1, 4), e_1(L1, 5), cw(L1, 6)] },
          t { c_0(L0) },
          t { c_2(L2, 1, 2) },
          t { [c_1(LO, 1), c_2(LO, 1, 2)] },
          t { [c_1(LR, 1), c_3(LR, 1, 2, 3)] },
          t { [c_1(LK, 1), c_1(LK, {k: 2})] },
          t { [c_0(P1), c_1(P1, 1), c_2(P1, 1, 2), c_1(P1, [3, 4]), c_1(P1, nil)] },
          t { [c_0(P2), c_1(P2, 1), c_2(P2, 1, 2), c_3(P2, 1, 2, 3), c_1(P2, [3, 4]),
               c_1(P2, [5]), c_1(P2, []), c_2(P2, [1, 2], 3)] },
          t { [c_0(PR), c_1(PR, 1), c_3(PR, 1, 2, 3), c_1(PR, [3, 4])] },
          t { [c_0(PO), c_1(PO, 1), c_2(PO, 1, 2), c_1(PO, [3, 4]), c_1(PO, [5])] },
          t { [c_1(PK, 1), c_1(PK, {k: 2}), c_2(PK, 1, {k: 2}), c_1(PK, [1, {k: 3}])] },
          t { [c_1(PN, 2), c_1(PI, 2), c_2(PD, [1, 2], 3), c_1(PD, [[1, 2], 3])] },
          t { o = Object.new; def o.to_ary = [7, 8]; [c_1(P2, o), (c_1(L2, o) rescue :err)] },
          t { [c_1(SUB, 4), SUB.class.to_s] },
          t { c_1(L1.dup.freeze, 1) },
        ]
        "##,
    );
}

#[test]
fn proc_call_arity_errors() {
    check(
        r##"
        [
          t { c_0(L1) },
          t { c_2(L1, 1, 2) },
          t { c_1(L2, [1, 2]) },
          t { c_1(L0, 1) },
          t { c_3(LO, 1, 2, 3) },
          t { c_0(LR) },
          t { c_2(LK, 1, {k: 2}) },
          t { c_1(nil, 1) },
        ]
        "##,
    );
}

#[test]
fn proc_call_splat_and_keyword_sites() {
    check(
        r##"
        [
          t { [c1(L1, 1), c1(P2, 1, 2), c1(P2)] },
          t { [k_1(PK, 1), k_1(LK, 1), k_1(P2, 1), (k_1(L1, 1) rescue $!.class.to_s), k_1(PR, 1)] },
          t { [k_s(PK, {k: 7}), k_s(PK, {}), k_s(P2, {}), k_s(P2, {z: 1}),
               (k_s(LK, {z: 1}) rescue $!.message)] },
          t { [s_2(P2, [1]), s_2(P2, []), s_2(PR, [1, 2]), s_2(L2, [1]),
               (s_2(L2, [1, 2]) rescue $!.message), s_2(P2, nil), s_2(SYM2, [5])] },
          t { [s_k(PK, [1], {k: 2}), s_k(PK, [], {}), s_k(SYM, ["a"], {}),
               (s_k(L1, [], {}) rescue $!.message), s_k(METH, [3], {})] },
          t { o = Object.new; def o.to_a = [8, 9]; s_2(PR, o) },
        ]
        "##,
    );
}

#[test]
fn proc_call_symbol_method_and_curried_procs() {
    check(
        r##"
        def poly(fs, a) = fs.map { |f| f.call(a) }
        [
          t { [c_1(SYM, "a"), c_2(SYM2, 1, 2), (c_0(SYM) rescue "#{$!.class}: #{$!.message}")] },
          t { k_1(:to_s.to_proc, 1) rescue "#{$!.class}: #{$!.message}" },
          t { c_1(SYM, 1) },
          t { [c_1(METH, 2), (c_0(METH) rescue $!.class.to_s)] },
          t { c_1(c_1(CUR, 1), 2) },
          t { poly([L1, P1, SYM2.curry(2).call(1), SUB, METH], 3) },
          t { [c_1(Callable.new, 1), c_1(L1, 1), c_1(Callable.new, 2)] },
        ]
        "##,
    );
}

/// A `Symbol#to_proc` Proc has no block body: its `call` stays the native
/// method, whose frame is where `__callee__` in the named method reads
/// the Symbol from. The compiled yield deopts on one; a site that keeps
/// meeting them goes back to the ordinary call, and still calls a block
/// Proc correctly afterwards.
#[test]
fn proc_call_on_a_symbol_proc_stays_a_method_call() {
    check(
        r##"
        class Who
          def who = [__method__, __callee__]
          alias who2 who
          def add(a, b = 1) = [__callee__, a + b]
          alias plus add
          private def hidden = 1
        end
        w = Who.new
        pr = :who2.to_proc
        pl = :plus.to_proc
        def mixed(f, *a) = f.call(*a)
        def fixed(f, a) = f.call(a)
        [
          t { [pr.call(w), pr.(w), pr[w], pr.yield(w), pr === w] },
          t { [pl.call(w, 1), pl.call(w, 1, 2), (pl.call rescue $!.class.to_s)] },
          t { [c_1(pr, w), c_1(L1, 2), c_1(pr, w), c_1(P1, 3)] },
          (i = 0; t { i += 1; fixed(i % 3 == 0 ? pr : L1, i % 3 == 0 ? w : i) }.last(4)),
          t { [mixed(pl, w, 2), mixed(L1, 5), mixed(pr, w)] },
          t { c_1(:hidden.to_proc, w) rescue "#{$!.class}: #{$!.message}" },
          t { c_1(:nope.to_proc, w) rescue "#{$!.class}: #{$!.message[0, 22]}" },
        ]
        "##,
    );
}

/// Procs that are not a block literal's: a method's (a lambda around a
/// method body, Ruby or native), a `define_method` body, `Hash#to_proc`,
/// compositions and curried ones.
#[test]
fn proc_call_on_method_hash_and_composed_procs() {
    check(
        r##"
        def s_1(f, v) = f.call(*v)
        def two(a, b) = [a, b]
        def opt(a, b = 2) = [a, b]
        def rest(*a) = a
        def kw(a, k: 1) = [a, k]
        def blk(a) = block_given? ? yield(a) : a
        class DM
          define_method(:dm) { |a, b = 9| [self.class.to_s, a, b] }
          define_method(:dml, &lambda { |a| a * 2 })
        end
        m2 = method(:two).to_proc
        mo = method(:opt).to_proc
        mr = method(:rest).to_proc
        mk = method(:kw).to_proc
        mb = method(:blk).to_proc
        dmp = DM.new.method(:dm).to_proc
        dml = DM.new.method(:dml).to_proc
        h = {1 => :one, [1, 2] => :pair}.to_proc
        comp = proc { |x| x + 1 } >> proc { |x| x * 2 }
        comp2 = method(:two) << proc { |x| [x, x] }
        compl = lambda { |x| x + 1 } << lambda { |x, y| x * y }
        cur = method(:two).curry
        r2k = proc { |*a| a }.ruby2_keywords
        unb = 5.method(:+).unbind.bind(7).to_proc
        [
          t { [c_2(m2, 1, 2), (c_1(m2, [1, 2]) rescue $!.message), (c_0(m2) rescue $!.message)] },
          t { [c_1(mo, 1), c_2(mo, 1, 3), c_1(mo, [1, 2])] },
          t { [c_0(mr), c_1(mr, 1), c_1(mr, [1, 2]), c_2(mr, 1, 2), s_1(mr, [1, 2])] },
          t { [c_1(mk, 1), k_1(mk, 1), (k_1(m2, 1) rescue $!.message), c_1(mk, {k: 2})] },
          t { [c_1(mb, 1), mb.call(2) { |x| x * 10 }] },
          t { [c_1(dmp, 1), c_2(dmp, 1, 2), (c_0(dmp) rescue $!.message), c_1(dml, 4),
               (c_2(dml, 1, 2) rescue $!.message)] },
          t { [c_1(h, 1), c_1(h, [1, 2]), c_1(h, 3), (c_2(h, 1, 2) rescue $!.message)] },
          t { [c_1(comp, 1), c_1(comp2, 3), c_2(compl, 2, 3), (c_1(compl, 2) rescue $!.message)] },
          t { [c_1(c_1(cur, 1), 2), c_2(cur, 1, 2)] },
          t { [k_1(r2k, 1), c_1(r2k, {k: 1})] },
          t { c_1(unb, 1) },
          t { s_1(proc { |a, (b, c), *d, e: 1, **f, &g| [a, b, c, d, e, f, g] }, [1, [2, 3], 4, {e: 5, z: 6}]) },
          t { [c_1(proc { |a, | a }, [1, 2]), c_1(proc { |*a, **k| [a, k] }, {x: 1}),
               c_1(lambda { |*a, **k| [a, k] }, {x: 1})] },
          t { pr = proc { |a, b = a| [a, b] }; [c_1(pr, 1), c_1(pr, [1]), c_1(pr, [1, 2, 3])] },
          t { pr = proc { |a| a }; [c_1(pr, 1.5), c_1(pr, 2**70), c_1(pr, nil), c_1(pr, :s), c_1(pr, "s")] },
        ]
        "##,
    );
}

#[test]
fn proc_call_with_a_block_stays_a_method_call() {
    check(
        r##"
        [
          t { [c_1(PB, 1), b_1(PB, 2), ba_1(PB, 3), ba_1(PB, 4) { |x| -x }] },
          t { [b_1(SYM2, [1]), ba_1(:map.to_proc, [1, 2]) { |x| x + 1 }] },
          t { b_1(P1, 5) },
        ]
        "##,
    );
}

#[test]
fn proc_call_return_break_next() {
    check(
        r##"
        def live_ret; pr = proc { return 10 }; c_0(pr); 20; end
        def live_ret2; pr = proc { |x| return x }; pr.call(7); 20; end
        def live_brk; pr = proc { break 10 }; r = pr.call; [20, r]; end
        def lam_ret; l = lambda { return 5 }; [l.call, 6]; end
        def lam_brk; l = lambda { break 5 }; [l.call, 6]; end
        def ret_multi; pr = proc { |x| next x, x + 1 }; pr.call(1); end
        def redo_; n = 0; pr = proc { |x| n += 1; redo if n < 3; n }; pr.call(0); end
        def late(pr, i) = pr.call(i)
        def mk_late = proc { |x| return x if x > N - 3; x }
        def live_late
          pr = proc { |x| return x * 2 if x == N - 5; x }
          N.times { |i| late(pr, i) }
          :not_reached
        end
        def orphan(pr)
          r = []
          N.times do |i|
            r << begin
              late(pr, i)
            rescue LocalJumpError => e
              [e.class.to_s, e.message, e.reason, e.exit_value]
            end
          end
          r.last(4)
        end
        [
          t { c_0(RET) },
          t { c_0(BRK) },
          t { c_0(NXT) },
          t { live_ret },
          t { live_ret2 },
          t { live_brk },
          t { lam_ret },
          t { lam_brk },
          t { ret_multi },
          t { redo_ },
          orphan(mk_late),
          live_late,
          Thread.new { orphan(mk_late) }.value,
        ]
        "##,
    );
}

#[test]
fn proc_call_frames_and_closures() {
    check(
        r##"
        def cap; x = 0; pr = proc { |d| x += d }; i = 0; while i < 10; pr.call(i); i += 1; end; x; end
        def fact = (f = lambda { |n| n <= 1 ? 1 : n * f.call(n - 1) }; f.call(10))
        def exc(f) = (begin; f.call(1); rescue => e; [e.message, e.backtrace[0][/in .*/], e.backtrace[1][/in .*/]]; end)
        def md; pr = proc { |s| s =~ /(\d+)/; $1 }; [pr.call("a12"), $~.to_s]; end
        def blk_in; pr = proc { |x| yield(x) + 1 }; pr.call(5); end
        def clr; pr = proc { caller(0, 2).map { |s| s[/in .*/] } }; pr.call; end
        def bnd; z = 3; pr = proc { binding.local_variable_get(:z) }; pr.call; end
        def gc; pr = proc { |x| [x, "s" * 10, {a: x}] }; i = 0; r = nil; while i < 200; r = pr.call(i); i += 1; end; r; end
        def ens; r = []; pr = proc { |x| begin; raise "e" if x == 1; x; ensure; r << x; end }; a = (pr.call(0) rescue :r0); b = (pr.call(1) rescue :r1); [a, b, r]; end
        def fib; pr = proc { |x| Fiber.yield(x); x + 1 }; f = Fiber.new { pr.call(1) }; [f.resume, f.resume]; end
        def float_; pr = proc { |x| x * 1.5 }; s = 0.0; i = 0; while i < 50; s += pr.call(i.to_f); i += 1; end; s; end
        def thr; pr = proc { |x| x * 2 }; Thread.new { c_1(pr, 21) }.value; end
        [
          t { cap },
          t { fact },
          t { exc(RAISE) },
          t { exc(lambda { |x| raise "lam#{x}" }) },
          t { md },
          t { blk_in { |x| x * 2 } },
          t { clr },
          t { bnd },
          t { gc },
          t { ens },
          t { fib },
          t { float_ },
          t(8) { thr },
          t { 5.instance_exec(2, &proc { |x| self + x }) },
          t { o = Object.new; pr = o.instance_eval { proc { |x| self.class.to_s } }; c_1(pr, 1) == o.class.to_s },
        ]
        "##,
    );
}

#[test]
fn proc_call_stack_overflow() {
    check(
        r##"
        def deep(lim) = (f = lambda { |n| n >= lim ? n : f.call(n + 1) }; f.call(0))
        [t { deep(20) }, (begin; deep(100_000_000); rescue SystemStackError => e; e.class.to_s; end)]
        "##,
    );
}

#[test]
fn proc_call_redefined_and_traced() {
    check(
        r##"
        before = t { c_1(L1, 1) }
        class Proc
          alias __orig_call call
          def call(*a) = [:redef, __orig_call(*a)]
        end
        during = t { [c_1(L1, 1), d_1(L1, 1), i_1(L1, 1)] }
        class Proc
          alias call __orig_call
        end
        after = t { c_1(L1, 1) }
        ev = []
        tp = TracePoint.new(:c_call, :call, :b_call) do |x|
          ev << [x.event, x.method_id] if x.method_id == :call || x.event == :b_call
        end
        tp.enable { c_1(L1, 1) }
        [before, during, after, ev, t { c_1(L1, 2) }]
        "##,
    );
}

/// `yield` from code whose caller is not compiled, so the iterator's
/// `yield` is the generic one: to a block literal one frame up, from
/// inside a block, through `&b` handed down, and to every other kind of
/// handler the same site can meet.
#[test]
fn yield_to_a_block_literal_of_a_caller() {
    check(
        r##"
        def y1(x) = yield(x)
        def y2(x) = yield(x, x + 1)
        def twice(x) = [yield(x), yield(x + 1)]
        def in_block(x) = [1, 2].map { |i| yield(x + i) }
        def in_block_mul(x) = [1, 2].map { |i| yield(x * i) }
        def in_block2(x) = [1].map { |i| [2].map { |j| yield(x + i + j) } }
        def fwd(x, &b) = y1(x, &b)
        def fwd2(x, &b) = fwd(x, &b)
        def fwd_blk(x, &b) = [3].map { |i| fwd(x + i, &b) }
        def lit(x) = y1(x) { |v| yield(v) * 2 }
        def rec(n, &b) = n == 0 ? yield(:bottom) : rec(n - 1, &b)
        def rec_lit(n) = n == 0 ? yield(0) : rec_lit(n - 1) { |v| yield(v + 1) }
        def given = block_given?
        def given_in_block = [1].map { block_given? }
        def none = yield(1)
        def none_in_block = [1].each { yield(1) }
        s = 0
        [
          t { y1(3) { |v| v * 2 } },
          t { y2(3) { |a, b| [a, b] } },
          t { y2(3) { |a| a } },
          t { y1([1, 2]) { |a, b| [b, a] } },
          t { (twice(1) { |v| s += v }).size },
          t { in_block(1) { |v| v * 2 } },
          t { in_block2(1) { |v| v * 2 } },
          t { fwd(1) { |v| v + 1 } },
          t { fwd2(1) { |v| v + 2 } },
          t { fwd_blk(1) { |v| v + 3 } },
          t { lit(4) { |v| v + 1 } },
          t { rec(30) { |v| v } },
          t { rec_lit(30) { |v| v } },
          t { [given, given {}, given_in_block, given_in_block {}] },
          t { none },
          t { none_in_block },
          t { [y1(1, &L1), y1(2, &P2), y1("a", &:upcase), y1(3, &SYM2.curry(2).call(1)), y1(4, &METH)] },
          t { [in_block(1, &L1), in_block_mul("a", &:upcase), in_block(1, &METH), in_block_mul(2, &P2)] },
          t { y1(1, &Callable.new.method(:call)) },
          t { y1(1, &7) },
        ]
        "##,
    );
}

#[test]
fn yield_break_next_return_and_ensure() {
    check(
        r##"
        def y1(x) = yield(x)
        def in_block(x) = [1, 2].map { |i| yield(x + i) }
        def with_ensure(log)
          yield(1)
        ensure
          log << :ensured
        end
        def brk = y1(1) { |v| break v + 10 }
        def brk_in_block = in_block(1) { |v| break v + 20 }
        def nxt = in_block(1) { |v| next v + 30; 0 }
        def ret = (in_block(1) { |v| return v + 40 }; :not_reached)
        def ret_deep = ([1].each { in_block(1) { |v| return v + 50 } }; :not_reached)
        def ens_brk = (log = []; r = with_ensure(log) { |v| break v + 60 }; [r, log])
        def ens_raise = (log = []; r = (with_ensure(log) { raise "x" } rescue :rescued); [r, log])
        def thrown = catch(:t) { in_block(1) { |v| throw :t, v + 70 } }
        [t { brk }, t { brk_in_block }, t { nxt }, t { ret }, t { ret_deep }, t { ens_brk },
         t { ens_raise }, t { thrown }]
        "##,
    );
}

/// The frame of the block literal moves to the heap while the iterator
/// runs (a Proc or a Binding captures it): the next `yield` must reach the
/// live copy, not the stack slot it left.
#[test]
fn yield_to_a_frame_that_moved_to_the_heap() {
    check(
        r##"
        def each3 = (yield(1); yield(2); yield(3))
        def each3_in_block = [1, 2, 3].each { |i| yield(i) }
        def capture_midway
          acc = 0
          keep = nil
          each3 do |i|
            acc += i
            keep = proc { acc } if i == 1
          end
          [acc, keep.call]
        end
        def binding_midway
          acc = 0
          b = nil
          each3_in_block do |i|
            acc += i
            b = binding if i == 2
          end
          [acc, b.local_variable_get(:acc)]
        end
        def write_through
          acc = []
          add = nil
          each3 do |i|
            add ||= proc { |v| acc << v }
            add.call(i * 10)
            acc << i
          end
          acc
        end
        [t { capture_midway }, t { binding_midway }, t { write_through }]
        "##,
    );
}

/// The literal's frame is not on the yielding control-frame chain: a
/// `yield` inside a Fiber (an Enumerator's too) or a Thread to the block
/// of the method that made it, which the machine-code walk leaves to the
/// helper.
#[test]
fn yield_across_fibers_and_threads() {
    check(
        r##"
        def from_fiber
          f = Fiber.new { 3.times { |i| yield(i) }; :done }
          r = []
          4.times { r << f.resume }
          r
        end
        def each2 = (yield(1); yield(2); self)
        def nested_fiber
          f = Fiber.new { Fiber.new { yield(:inner) }.resume; yield(:outer) }
          f.resume
        end
        def from_thread = Thread.new { yield(1) }.value
        def from_thread_block = Thread.new { [1, 2].map { |i| yield(i) } }.value
        def from_thread_fiber = Thread.new { Fiber.new { yield(5) }.resume }.value
        acc = []
        [
          t { from_fiber { |v| v * 2 } },
          t { e = to_enum(:each2); [e.next, e.next] },
          t { nested_fiber { |v| acc << v; v } },
          acc.uniq,
          t(8) { [from_thread { |v| v + 1 }, from_thread_block { |v| v * 2 }, from_thread_fiber { |v| v * 3 }] },
        ]
        "##,
    );
}

#[test]
fn yield_in_define_method_and_lambda_bodies() {
    check(
        r##"
        class DM
          def self.build
            define_method(:dm) { |x| yield(x) }
          end
          def via_lambda = lambda { |x| yield(x) }.call(5)
          def via_proc_call(f) = f.call(6) { |v| v }
        end
        DM.build { |v| v * 3 }
        o = DM.new
        [t { o.dm(2) }, t { o.via_lambda { |v| v + 1 } }, t { o.dm(3) { :ignored } }]
        "##,
    );
}

/// 2,000 levels of `&b` handed down: the proxy's depth, counted in
/// control frames, at a size no ordinary program reaches.
#[test]
fn yield_through_deep_forwarding() {
    check(
        r##"
        def down(n, &b) = n == 0 ? yield(n) : down(n - 1, &b)
        [t(4) { down(2000) { |v| v + 1 } }, t { down(40) { |v| v + 2 } }]
        "##,
    );
}
