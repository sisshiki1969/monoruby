//! Loop pinning (`gp_alloc::LoopPin`): an innermost loop keeps its
//! most-read integer local in a fixed register across its blocks.

use monoruby::tests::*;

#[test]
fn pinned_index_and_counter() {
    // The pinned local is the counter: read by the compare and the
    // element accesses in several blocks, written by `+=` into the pin
    // register on two paths.
    run_test(
        r#"
        def f(a, n)
          s = 0
          i = 0
          while i < n
            if a[i] > 3
              s += a[i]
              i += 1
            else
              s -= 1
              i += 2
            end
          end
          [s, i]
        end
        a = (0..9).to_a * 4
        res = []
        30.times { |k| res << f(a, 40 - k % 7) }
        res
        "#,
    );
}

#[test]
fn pinned_local_overflows_and_deopts() {
    // `i += d` on the pin register overflows into a Bignum: the side exit
    // must resume with the old value from the home.
    run_test(
        r#"
        def f(start, d, n)
          i = start
          c = 0
          while c < n
            i += d
            c += 1
          end
          i
        end
        res = []
        30.times { |k| res << f(k, 3, 20) }
        res << f(2**62 - 10, 3, 20)
        res << f(-(2**62) + 10, -3, 20)
        30.times { |k| res << f(k, 3, 20) }
        res
        "#,
    );
}

#[test]
fn pinned_local_copied_multiplied_and_divided() {
    // A copy of the pinned local takes a register of its own; `*` and `/`
    // clobber their rhs, which may be the pin register.
    run_test(
        r#"
        def f(n)
          i = 1
          acc = 0
          while i < n
            j = i
            acc += 1000 / i + j * i - (acc / (i + 1))
            j += 1
            acc -= j
            i += 1
          end
          acc
        end
        res = []
        30.times { |k| res << f(10 + k) }
        res
        "#,
    );
}

#[test]
fn pinned_local_across_a_call_and_nested_loops() {
    // A call clobbers the pin register (loops that call are not pinned,
    // but an inner loop is, inside an outer one that calls); the inner
    // loop's pin is reloaded on entry.
    run_test(
        r#"
        def g(x) = x * 2
        def f(n)
          s = 0
          k = 0
          while k < n
            i = 0
            while i < k
              s += i & 3
              i += 1
            end
            s += g(k)
            k += 1
          end
          s
        end
        res = []
        30.times { |k| res << f(5 + k % 4) }
        res
        "#,
    );
}

#[test]
fn nested_loop_pins_after_integer_arithmetic() {
    // The outer block leaves results in registers the inner loop wants
    // to pin. Its analysis must release them just as code generation does.
    // A contained compile panic would still give the right Ruby result.
    run_test_once(
        r#"
        def nested(n, a, b)
          k = sum = 0
          while k < n
            i = a / b
            j = a * b
            while i < 15 && j > 0
              i += 1
              j -= 1
            end
            sum += i - j
            k += 1
          end
          sum
        end
        nested(400, 30, 3)
        "#,
    );
}

#[test]
fn pinned_local_seen_by_a_thread() {
    // A local the loop pins but a block captures (the frame may be
    // captured): another thread writes it while this one waits at the
    // loop's poll, and the loop must see the write.
    run_test_once(
        r#"
        def f
          i = 0
          t = Thread.new { sleep 0.01; i = 1_000_000 }
          n = 0
          while i < 1_000_000
            i += 1 if i % 2 == 0 || i < 10
            n += 1
          end
          t.join
          i >= 1_000_000
        end
        f
        "#,
    );
}

#[test]
fn two_pinned_locals_under_register_pressure() {
    // `i` and `j` are both pinned (R11, R10). `s / (t + i)` loads two
    // operands into the two registers left and wants a distinct result
    // register, so the block hands the second pin's register over; the
    // next block of the loop reloads the pin. The last call starts `j`
    // at 2**61, so `j * 2` overflows into a Bignum and deopts with both
    // pins live.
    run_test(
        r#"
        def f(n, j)
          i = 0
          s = 1
          t = 7
          while i < n && j > 0
            a = s / (t + i)
            b = s * t - a * (j % 13)
            s = (s + a - b + i * (j % 5)) % 1000003
            s += 1 if j * 2 < 0
            i += 1
            j -= 1
          end
          [s, i, j]
        end
        res = 30.times.map { |k| f(50 + k, 100) }
        res << f(10, 2**61)
        res
        "#,
    );
}

#[test]
fn two_pins_and_a_product_of_temporaries() {
    // With i and sum pinned, a five-register pool can hold both
    // operands and a distinct destination for the multiply.
    run_test_no_result_check(
        r#"
        def products(n)
          i = sum = 0
          while i < n
            x = i + 7
            y = i ^ 11
            z = x * y
            sum += z
            sum += 1
            i += 1
          end
          sum
        end
        got = products(1000)
        raise got.inspect unless got == 336_360_916
        "#,
    );
}

#[test]
fn array_element_lands_in_a_register() {
    // The element `a[i]` goes straight into a GP register (no store and
    // reload of its slot); an index past either end gives nil there.
    // Inline (<= 5 elements), heap and shared-view Arrays take the same
    // branchless path; writes go through the generic path for a shared
    // view (copy first) and a frozen Array (FrozenError).
    run_test(
        r#"
        def sum(a)
          s = 0
          i = -a.size - 2
          while i < a.size + 2
            s += (a[i] || 100) * 3
            i += 1
          end
          s
        end
        def bump(a)
          i = 0
          while i < a.size
            a[i] = a[i] + 1
            i += 1
          end
          a
        rescue => e
          e.class
        end
        heap = (0..20).to_a
        view = heap[2, 15]
        res = []
        30.times do
          res << sum([1, 2, 3]) << sum(heap) << sum(view)
          res << bump([1, 2]).sum << bump(heap).sum << bump(view).sum
        end
        res << heap << view << bump([1, 2, 3].freeze)
        res
        "#,
    );
}

#[test]
fn pinned_counter_across_an_inlined_yield() {
    // A loop whose `yield` runs its block in line is pinned too: the
    // counter is compared from the pin register at the head, handed to
    // the block from it, and loaded again after the block (which may have
    // used the register) for the `+= 1`.
    run_test(
        r#"
        def t1(n); s = 0; n.times { |i| s += i }; s; end
        def t2(n); s = 0; 1.step(n, 2) { |i| s += i }; s; end
        def t3(a, n); s = 0; 0.upto(n) { |i| s += a[i] }; s; end
        def t4(a, n); s = 0; (0...n).each { |i| s += a[i] * i }; s; end
        def t5(n); r = []; n.downto(1) { |i| r << i * 2 }; r; end
        def t6(n); s = 0.0; n.times { |i| s += i * 0.5 }; s; end
        a = Array.new(50) { |i| i * 3 }
        res = nil
        30.times do
          res = [t1(50), t2(99), t3(a, 49), t4(a, 50), t5(5), t6(20)]
        end
        res
        "#,
    );
}

#[test]
fn pinned_locals_of_an_iterator_written_in_the_program() {
    // Two pins, both handed to the block, one of them twice; the block
    // writes its own parameters, which are not the loop's locals.
    run_test(
        r#"
        def each_pair(n)
          i = 0
          j = 1
          while i < n
            yield i, j, i
            i += 1
            j += i
            j += 1
          end
          [i, j]
        end
        def f(n)
          s = 0
          r = each_pair(n) { |a, b, c| a += 100; c -= b; s += a + b + c }
          [s, r]
        end
        res = []
        30.times { |k| res << f(10 + k % 5) }
        res
        "#,
    );
}

#[test]
fn pinned_counter_with_several_yields_and_a_fresh_value() {
    // The second `yield` of a trip finds the pin dropped by the first and
    // takes its argument from the slot; a `yield` right after the counter
    // is written takes it from the pin register.
    run_test(
        r#"
        def twice(n)
          i = 0
          while i < n
            yield i
            yield i
            i += 1
            yield i
          end
          i
        end
        def f(n)
          r = []
          twice(n) { |x| r << x }
          r
        end
        res = nil
        30.times { |k| res = f(4 + k % 3) }
        res
        "#,
    );
}

#[test]
fn pinned_counter_leaves_the_compiled_loop() {
    // The counter overflows into a Bignum in the loop of `upto`, with the
    // block in line; and the block leaves (its sum overflows, it raises)
    // while the loop's pin is dropped.
    run_test(
        r#"
        def count(from, to)
          c = 0
          from.upto(to) { |i| c += 1 }
          c
        end
        def sum(from, n)
          s = from
          n.times { |i| s += i }
          s
        end
        def upto_raise(n, bad)
          s = 0
          n.times { |i| raise ArgumentError, "at #{i}" if i == bad; s += i }
          s
        rescue => e
          [s, e.message]
        end
        res = []
        30.times do |k|
          res << count(k, k + 20) << sum(k, 20) << upto_raise(20, -1)
        end
        res << count(2**62 - 5, 2**62 + 5)
        res << sum(2**62 - 40, 20)
        res << upto_raise(20, 7)
        30.times do |k|
          res << count(k, k + 20) << sum(k, 20) << upto_raise(20, -1)
        end
        res
        "#,
    );
}

#[test]
fn pinned_counter_and_blocks_that_are_not_run_in_line() {
    // No pin where the block has a loop of its own or iterates in turn;
    // a block that takes its one argument apart is expanded at the
    // `yield`, which has the registers to itself; a `break` out of the
    // block ends the loop.
    run_test(
        r#"
        def inner_loop(n)
          s = 0
          n.times { |i| j = 0; while j < i; s += j; j += 1; end }
          s
        end
        def nested(n)
          s = 0
          n.times { |i| n.times { |j| s += i * j } }
          s
        end
        def pairs(n)
          i = 0
          while i < n
            yield [i, i * 2]
            i += 1
          end
        end
        def apart(n)
          s = 0
          pairs(n) { |a, b| s += a + b }
          s
        end
        def broken(n, at)
          n.times { |i| break i * 10 if i == at }
        end
        res = nil
        30.times do |k|
          res = [inner_loop(12), nested(9), apart(15), broken(20, 7), broken(20, 50)]
        end
        res
        "#,
    );
}
