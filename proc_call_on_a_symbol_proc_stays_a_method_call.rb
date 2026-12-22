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
        ))
