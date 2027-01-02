//! Values live in the local GP pool across readers, calls and side exits.

use monoruby::tests::run_test_no_result_check;

#[test]
fn failed_range_assignment_preserves_destination_and_other_residents() {
    // The helper may overwrite any of the dirty locals' registers. A failed
    // assignment must also leave the previous value of a visible to rescue.
    run_test_no_result_check(
        r#"
        def build_range(i, last)
          a = i + 1
          b = i + 2
          c = i + 3
          d = i + 4
          e = i + 5
          a = (1..last)
          [a.end, b, c, d, e]
        rescue ArgumentError
          [a, b, c, d, e]
        end
        200.times { |i| build_range(i, i) }
        got = build_range(166, "bad")
        raise unless got == [167, 168, 169, 170, 171]
        "#,
    );
}

#[test]
fn live_gp_results_across_inline_and_heap_readers() {
    // R15 can hold an unrelated arithmetic result across these reads.
    // An unset inline ivar must also preserve it on deopt.
    run_test_no_result_check(
        r#"
        class Record
          attr_reader :head, :tail
          def initialize(x)
            @head = x
            @a = @b = @c = @d = @e = 0
            @tail = x + 3
          end
        end
        def probe(i, obj, small, large)
          a = i + 7
          b = i ^ 11
          c = i + 13
          d = i ^ 19
          head = obj.head
          tail = obj.tail
          small.first
          left = small.last
          right = large.last
          [head, tail, left, right, a, b, c, d]
        end
        small = Struct.new(:first, :last).new(101, 102)
        large = Struct.new(:a, :b, :c, :d, :e, :last).new(1, 2, 3, 4, 5, 206)
        1001.times do |i|
          obj = i == 1000 ? Record.allocate : Record.new(i + 41)
          got = probe(i, obj, small, large)
          head, tail = i == 1000 ? [nil, nil] : [i + 41, i + 44]
          expected = [head, tail, 102, 206, i + 7, i ^ 11, i + 13, i ^ 19]
          raise got.inspect unless got == expected
        end
        "#,
    );
}

#[test]
fn dirty_locals_survive_yield_proc_and_splat_send() {
    // Refresh seven distinct values before each call. The AArch64 eight-GP
    // pool shares x25/x26 with the call frame and argument setup code.
    run_test_no_result_check(
        r#"
        def gp_collect(*xs)
          xs
        end
        def gp_calls(x, callback, dispatch)
          a = x + 1; b = x + 2; c = x + 3; d = x + 4
          e = x + 5; f = x + 6; g = x + 7
          first = yield(a, b, c, d, e, f, g)
          a += 1; b += 1; c += 1; d += 1; e += 1; f += 1; g += 1
          second = callback.call(a, b, c, d, e, f, g)
          a += 1; b += 1; c += 1; d += 1; e += 1; f += 1; g += 1
          third = send(*dispatch)
          [first, second, third, [a, b, c, d, e, f, g]]
        end
        callback = proc { |*xs| xs.reverse }
        80.times do |i|
          x = i - 40
          got = gp_calls(x, callback, [:gp_collect, x, i]) { |*xs| xs }
          expected = [(x+1..x+7).to_a, (x+2..x+8).to_a.reverse,
                      [x, i], (x+3..x+9).to_a]
          raise got.inspect unless got == expected
        end
        "#,
    );
}

#[test]
fn yielded_registers_survive_inline_readers() {
    run_test_no_result_check(
        r#"
        def deliver(n)
          yield n + 1, n + 2, n + 3, n + 4
        end
        def total(n, pair)
          deliver(n) { |a, b, c, d| pair.first + a + b + c + d + pair.last }
        end
        pair = Struct.new(:first, :last).new(5, 6)
        100.times do |n|
          got = total(n, pair)
          raise got.inspect unless got == 4 * n + 21
        end
        "#,
    );
}
