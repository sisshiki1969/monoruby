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
        ))
