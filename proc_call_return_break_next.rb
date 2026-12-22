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
        ))
