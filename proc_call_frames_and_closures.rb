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
        ))
