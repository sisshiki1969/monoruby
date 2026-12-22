N = 150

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

p((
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
        ))
