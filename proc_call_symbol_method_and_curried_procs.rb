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
        ))
