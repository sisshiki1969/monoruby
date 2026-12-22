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
        ))
