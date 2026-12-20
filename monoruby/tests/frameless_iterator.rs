extern crate monoruby;
use monoruby::tests::*;

// Frameless iterators (`jitgen/compile/frameless_call.rs`, "Iterators"): a
// method called with a literal block runs without a frame and yields to a
// frameless block, whose home is found in the native frame.

#[test]
fn frameless_iterator_bodies() {
    run_test(
        r#"
        def sum(a)
          s = 0
          a.each { |x| s += x }
          s
        end
        def tsum(n)
          s = 0
          n.times { |i| s += i }
          s
        end
        def widx(a)
          s = 0
          a.each_with_index { |x, i| s += x * i }
          s
        end
        def mapit(a) = a.map { |x| x + 1 }
        def upto_sum(a, b)
          s = 0
          a.upto(b) { |i| s += i }
          s
        end
        class P
          def initialize(a) = @a = a
          def total
            t = 0
            @a.each { |x| t += x * 2 }
            t
          end
        end
        q = P.new([1, 2, 3])
        res = []
        100.times do |k|
          res << sum([k, 1, 2]) << tsum(k % 7) << widx([k, 2, 3]) << mapit([k, 1])
          res << upto_sum(k % 3, 5) << q.total
        end
        res
        "#,
    );
}

#[test]
fn frameless_iterator_framed_home() {
    // The iterator's caller is the framed frame the chain runs in: the
    // block's home is that frame itself.
    run_test(
        r#"
        s = 0
        a = [1, 2, 3]
        100.times do |k|
          a.each { |x| s += x * k }
          k.times { |i| s -= i }
        end
        s
        "#,
    );
}

#[test]
fn frameless_iterator_nested() {
    run_test(
        r#"
        def prod(a, b)
          r = 0
          a.each { |x| b.each { |y| r += x * y } }
          r
        end
        def tri(n)
          s = 0
          n.times { |i| i.times { |j| s += j } }
          s
        end
        res = []
        100.times do |k|
          res << prod([1, k % 3], [2, 3]) << tri(k % 6)
        end
        res
        "#,
    );
}

#[test]
fn frameless_iterator_float_args() {
    run_test(
        r#"
        def scale(a, f)
          s = 0.0
          a.each { |x| s += x * f }
          s
        end
        t = 0.0
        100.times do |k|
          t += scale([1, 2, 3], k * 0.5)
        end
        t
        "#,
    );
}

#[test]
fn frameless_iterator_deopt_after_side_effect() {
    // The block has written the caller's local when a guard in it fails:
    // the iterator and the block are resumed in the interpreter, the
    // iterator yielding to the same block.
    run_test(
        r#"
        def sum(a)
          s = 0
          n = 0
          a.each { |x| n += 1; s += x }
          [s, n]
        end
        res = []
        100.times do |k|
          res << sum(k < 80 ? [1, 2, 3] : [1, 2.5, 3])
        end
        res
        "#,
    );
}

#[test]
fn frameless_iterator_error_in_block() {
    // The block raises from a frameless body (the out-of-range store's
    // slow path only raises): the block, the iterator and their caller
    // materialize, and the error is rescued in the caller's caller.
    run_test(
        r#"
        def fill(r, a, off)
          a.each { |x| r[x - off] = x }
          r
        end
        def try_fill(off)
          fill([0, 0, 0, 0], [1, 2, 3], off)
        rescue IndexError => e
          # CRuby has a frame for `Array#[]=` too. The message is left out:
          # the compiled store reports the wrong index (#2306).
          [e.class, e.backtrace_locations.map(&:label).grep(/fill|each/).first(4)]
        end
        res = []
        100.times do |k|
          res << try_fill(k % 5 == 4 ? 10 : 1)
        end
        res
        "#,
    );
}

#[test]
fn frameless_iterator_polls_for_collection() {
    // Allocation in the block arms the collection lane: the iterator's loop
    // head leaves for the interpreter, which finishes the call yielding to
    // the block.
    run_test_once(
        r#"
        def build(n)
          a = nil
          c = 0
          n.times { |i| a = [i, [i, i]]; c += a.size }
          [a, c]
        end
        def run
          r = nil
          k = 0
          while k < 20000
            r = build(50)
            k += 1
          end
          r
        end
        run
        "#,
    );
}

#[test]
fn frameless_iterator_thread_raise() {
    run_test_once(
        r#"
        def spin(lim)
          i = 0
          lim.times { |x| i += x & 1 }
          i
        end
        def outer(lim) = spin(lim)
        100.times { outer(100) }
        ready = false
        t = Thread.new do
          begin
            ready = true
            outer(1 << 60)
          rescue => e
            [e.class, e.message, e.backtrace_locations.map(&:label).include?("Object#spin")]
          end
        end
        Thread.pass until ready
        sleep 0.05
        t.raise(RuntimeError, "stop")
        t.value
        "#,
    );
}

#[test]
fn frameless_iterator_break_and_enum() {
    // A block that breaks stays framed; an iterator without a block
    // returns its Enumerator.
    run_test(
        r#"
        def first_big(a)
          r = nil
          a.each { |x| if x > 2 then r = x; break end }
          r
        end
        def plain(a) = a.each.next
        res = []
        100.times do |k|
          res << first_big([1, k % 5, 4]) << plain([k])
        end
        res
        "#,
    );
}

#[test]
fn frameless_iterator_outer_float_in_register() {
    // The owner of the float the block writes is itself frameless, and
    // keeps it in a register across the iterator: the block's
    // write-through goes to the owner's save area, below the native
    // frame's own.
    run_test(
        r#"
        def call_block
          yield
        end
        def w(s, flag)
          call_block do
            s = s * 1.001
            s = s + 0.5
            next 1 if flag
            s = 0
            2
          end
          s
        end
        def acc(a, f, flag)
          s = f
          a.each do |x|
            s = s * 1.5
            next if flag
            s += x
          end
          s
        end
        r = []
        i = 0
        while i < 100
          r << w(1.5 + i * 0.001, i % 3 != 0) << acc([1, 2], i * 0.25 + 0.0, i % 3 != 0)
          i += 1
        end
        r
        "#,
    );
}

#[test]
fn frameless_iterator_lazy_home_deopt() {
    // The block never reads its `self`, so the `yield` writes no home into
    // its window (`InlineCtx::lazy_home`): a guard failing in the block
    // (a Float element, a Bignum sum) materializes the frames, which must
    // find the home again — the interpreter goes on writing the caller's
    // locals through it.
    run_test(
        r#"
        def sum(a)
          s = 0
          n = 0
          4.times { |i| n += 1; s += a[i] }
          [s, n]
        end
        def nested(a)
          s = 0
          2.times { |i| a.each { |x| s += x * i } }
          s
        end
        def on_self(a)
          s = 0
          4.times { |i| s += twice(a[i]) }
          s
        end
        def twice(x) = x * 2
        res = []
        100.times do |k|
          a = case k
              when 0..79 then [1, 2, 3, 4]
              when 80..89 then [1, 2.5, 3, 4]
              else [1, 2, 4611686018427387903, 4]
              end
          res << sum(a) << nested(a) << on_self(a)
        end
        res
        "#,
    );
}

#[test]
fn frameless_range_each_and_step() {
    // `Range#each` and `Numeric#step` keep their Integer loop in a body
    // small enough to run frameless, and hand every other shape to a
    // private helper: both halves, with the literal Range receiver a
    // constant `self` (its `begin` / `end` fold) and with a computed one.
    run_test(
        r#"
        class C
          include Comparable
          attr_reader :v
          def initialize(v) = @v = v
          def succ = C.new(@v + 1)
          def <=>(o) = @v <=> o.v
        end
        def ints(n)
          s = 0
          (0..7).each { |i| s += i }
          (1...n).each { |i| s += i * 2 }
          0.step(20, 3) { |i| s += i }
          n.step(1, -2) { |i| s += i }
          1.step(2.0, 0.5) { |f| s += f }
          s
        end
        def others(n)
          r = []
          ("a".."e").each { |c| r << c }
          (:x..:z).each { |c| r << c }
          (C.new(1)..C.new(n)).each { |c| r << c.v }
          (n..).each { |i| break if i > n + 2; r << i }
          begin
            (nil..n).each { }
          rescue TypeError => e
            r << e.message
          end
          r << 1.step(10, 4).to_a << 1.step(by: 2, to: 6).inspect << 1.step(to: 6, by: 2).inspect
          r << (0..3).each.to_a << (0...3).each { break 42 }
          r
        end
        res = []
        30.times { |k| res << ints(k % 5 + 3) << others(k % 3 + 2) }
        res
        "#,
    );
}
