//! `yield(x, *xs)` and Arrays yielded to blocks with optional and rest
//! parameters.
//!
//! What a splat holds decides, for a block, only which parameters stay
//! nil and what is dropped or left for the rest, so the JIT binds the
//! values in line: into the frame of the block
//! (`AsmInst::YieldArrayExpand`), or into the window of one that runs
//! without a frame (`AsmInst::YieldExpandWindow`). A lone argument of a
//! block that takes one apart — `x` before an empty splat is one too —
//! still has to be looked at.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
    class Sub < Array; end
    class Conv
      def initialize(a) = @a = a
      def to_ary = @a
      def inspect = "#<Conv>"
    end
    class ToA
      def to_a = [:to_a, 1]
      def inspect = "#<ToA>"
    end
    def r2k(*a) = a
    ruby2_keywords :r2k
    XS = [1, [1, 2], [], [[3, 4]], Sub[5], nil, "s", 2.5, :sym, Conv.new([7, 8, 9]), {q: 1}]
    AS = [[], [1], [[1, 2]], [1, 2], [nil], [1, 2, 3], (1..7).to_a, Array.new(40) { |i| i }, nil, 5,
          Sub[4, 5], [Conv.new([7, 8])], [{a: 1}], ToA.new, r2k(1, k: 2), r2k(k: 3)]

    def show
      yield.inspect.gsub(/0x[0-9a-f]+/, "0x")
    rescue => e
      "#{e.class}: #{e.message[0, 60]}"
    end
    # A string of any length as one number.
    def roll(h, s)
      s.each_byte { |c| h = (h * 31 + c) & 0xffff_ffff_ffff }
      h
    end
    # Warm the site on values bound in line, then everything, and the
    # first ones again: a site may have been compiled anew by then.
    def sig
      h = 7
      90.times { |i| h = roll(h, show { yield(i, AS[i % 4]) }) }
      2.times { XS.each { |x| AS.each { |a| h = roll(h, show { yield(x, a) }) } } }
      90.times { |i| h = roll(h, show { yield(i, AS[i % 8]) }) }
      h
    end
"##;

const YIELDS: [&str; 10] = [
    "yield(*a)",
    "yield(a)",
    "yield(x, *a)",
    "yield(x, x, *a)",
    "yield(1, x, 3, *a)",
    "yield(:c, *a)",
    "yield(1.5.+(a.nil? ? 1 : 2), *a)",
    "yield(a, *a)",
    "blk.call(x, *a)",
    "blk.call(*a)",
];

// Not `|a, *|`: CRuby 4.0.9 shifts the caller's own Array when it takes
// `x` apart for that one in `yield(x, *[])` (`x` is `[2]` afterwards).
const BLOCKS: [&str; 25] = [
    "|a| a",
    "|a, b| [a, b]",
    "|a, b| b",
    "|a, b, c, d| [a, b, c, d]",
    "|a,| a",
    "|a, b,| [a, b]",
    "|*r| r",
    "|a, *r| [a, r]",
    "|a, *r| r << a; r",
    "|a, b, *r| [a, b, r]",
    "|a, b = 2| [a, b]",
    "|a, b = a| [b, a]",
    "|a = 1| a",
    "|a = 1, b = 2| [a, b]",
    "|a = 1, *r| [a, r]",
    "|a, b = 2, c = 3, *r| [a, b, c, r]",
    "|a, *r, z| [a, r, z]",
    "|*r, z| [r, z]",
    "|a, b = 2, z| [a, b, z]",
    "|a, (b, c)| [a, b, c]",
    "|a, k: 1| [a, k]",
    "|a, b, **k| [a, b, k]",
    "|a, *r, &b| [a, r, b]",
    "|a, b| x = a; [1].each { x = [x, b] }; x",
    ":nothing",
];

/// Every way to pass the values into every kind of parameter list, each
/// at a site of its own.
#[test]
fn every_yield_into_every_block() {
    for yields in YIELDS.chunks(5) {
        let mut prelude = PRELUDE.to_string();
        let mut body = "[".to_string();
        for (i, y) in yields.iter().enumerate() {
            for (j, block) in BLOCKS.iter().enumerate() {
                prelude += &format!(
                    "class Y{i}_{j}; def y(x, a{}) = {y}; end\nO{i}_{j} = Y{i}_{j}.new\n\
                     def c{i}_{j}(x, a) = O{i}_{j}.y(x, a) {{ {block} }}\n",
                    if y.starts_with("blk") { ", &blk" } else { "" }
                );
                body += &format!("sig {{ |x, a| c{i}_{j}(x, a) }},\n");
            }
        }
        run_test_once(&format!("{prelude}\n{body}]"));
    }
}

/// A block given with `&` is bound the same way, a lambda counts its
/// arguments.
#[test]
fn procs_and_lambdas() {
    run_test_once(&format!(
        r##"{PRELUDE}
        def y1(x, a) = yield(x, *a)
        def y2(a) = yield(*a)
        def p1(x, a, &b) = y1(x, a, &b)
        def p2(a, &b) = y2(a, &b)
        P1 = proc {{ |a, *r| [a, r] }}
        P2 = proc {{ |a, b = 3| [a, b] }}
        L1 = lambda {{ |a, *r| [a, r] }}
        L2 = lambda {{ |a, b| [a, b] }}
        [
          sig {{ |x, a| y1(x, a, &P1) }}, sig {{ |x, a| p1(x, a, &P1) }},
          sig {{ |x, a| y1(x, a, &P2) }}, sig {{ |x, a| p1(x, a, &P2) }},
          sig {{ |x, a| y1(x, a, &L1) }}, sig {{ |x, a| p1(x, a, &L1) }},
          sig {{ |x, a| y1(x, a, &L2) }}, sig {{ |x, a| p1(x, a, &L2) }},
          sig {{ |x, a| y1(x, a, &->(q, *s) {{ [q, s] }}) }},
          sig {{ |x, a| y1(x, a, &->(q, s) {{ [q, s] }}) }},
          sig {{ |x, a| y2(a, &P1) }}, sig {{ |x, a| p2(a, &P2) }},
          sig {{ |x, a| y2(a, &->(q, s = 1) {{ [q, s] }}) }},
        ]
        "##
    ));
}

/// The rest is an Array of its own, whatever the splatted one is.
#[test]
fn the_rest_is_a_copy() {
    run_test_with_prelude(
        r##"
        src = [1, 2, 3]
        pairs = [[1, 2, 3], [4], []]
        out = []
        60.times do
          out << lead(0, src) { |a, *r| r << 9; r.pop; r.unshift(a); r }
          out << spl(src) { |a, *r| r.clear; a }
          pairs.each { |a, *r| r << a; out << r }
          pairs.each { |a, *| out << a }
          spl(src) { |a, *| out << a }
        end
        [src, pairs, out.uniq, src.frozen?]
        "##,
        r##"
        def lead(x, a) = yield(x, *a)
        def spl(a) = yield(*a)
        "##,
    );
}

/// The arguments before the splat may be anything the compiler keeps
/// elsewhere than in the frame: a float in a register, a constant, a
/// local that is live after the `yield`.
#[test]
fn arguments_before_the_splat() {
    run_test_with_prelude(
        r##"
        r = []
        120.times do |i|
          a = [i, i + 1]
          r << floats(i * 0.5, a) << consts(a) << locals(i, a) << huge(a) << wide(i, a)
        end
        r.each_slice(5).to_a.values_at(0, 1, 60, 119)
        "##,
        r##"
        def y1(x, a) = yield(x, *a)
        def y2(x, y, a) = yield(x, y, *a)
        def floats(f, a)
          g = f * 2.0
          s = 0.0
          i = 0
          while i < 3
            s += y1(g + i, a) { |x, y| x + y }
            s += y2(g, f + i, a) { |x, y, z| x * y + z }
            i += 1
          end
          [s, f, g]
        end
        def consts(a)
          [y1(nil, a) { |x, y| [x, y] }, y2(:k, 7, a) { |x, y, z| [x, y, z] },
           y2(1, 2, a) { |x| x }, y2(1, 2, a) { 3 }, y1(true, a) { |x, *r| [x, r] }]
        end
        def locals(i, a)
          x = i + 1
          y = x * 2
          u = y1(x, a) { |p, q| p + q }
          v = y2(y, x, a) { |p, *q| q.size + p }
          [x, y, u, v]
        end
        def huge(a) = y1(1e300 * 1e10, a) { |x, y| [x, y] }
        def wide(i, a) = y1(i, a * 5) { |a, b, c, d, e, f, g, h, i, j, k, l| [a, b, k, l] }
        "##,
    );
}

/// A `to_ary` that arrives after the site has been compiled is asked
/// for: `x` before an empty splat is a lone argument.
#[test]
fn to_ary_defined_later() {
    run_test_once(
        r##"
        def y1(x, a) = yield(x, *a)
        def both(x, a) = y1(x, a) { |p, q| [p, q] }
        def rest(x, a) = y1(x, a) { |p, *q| [p, q] }
        class C; end
        c = C.new
        name = ->(v) { v.map { |e| e.equal?(c) ? :c : e } }
        r = []
        100.times { r << name[both(c, [])] << name[rest(c, [])] << both(1, []) << rest(1, []) }
        class C; def to_ary = [:one, :two]; end
        100.times { r << name[both(c, [])] << name[rest(c, [])] << name[both(c, [5])] }
        class Integer; def to_ary = [:int, self]; end
        100.times { r << both(1, []) << rest(1, []) << both(1, [5]) }
        class Integer; undef_method :to_ary; end
        [r.tally.to_a, both(1, []), rest(1, [])]
        "##,
    );
}

/// The block leaves in the middle of the iteration: through the
/// interpreter, by an exception, `break`, `next` and `throw`.
#[test]
fn blocks_that_leave() {
    run_test_with_prelude(
        r##"
        (0..7).map { |n| [brk(n), nxt(n), rai(n), thr(n), cap(n)] }
        "##,
        r##"
        def each_l(n)
          i = 0
          while i < 40
            yield(i, *[n, i])
            i += 1
          end
          :done
        end
        def brk(n) = each_l(n) { |i, *r| break r if i == n }
        def nxt(n)
          s = 0
          each_l(n) { |i, j, k| next if i.even?; s += j + k }
          s
        end
        def rai(n)
          s = 0
          each_l(n) { |i, j = 0, *r| raise ArgumentError, "#{i} #{r}" if i == n + 20; s += j }
        rescue ArgumentError => e
          [s, e.message]
        end
        def thr(n) = catch(:t) { each_l(n) { |i, j| throw :t, [i, j] if i == n * 3 } }
        def cap(n)
          b = nil
          each_l(n) { |i, *r| b = binding if i == n }
          b.local_variable_get(:r)
        end
        "##,
    );
}
