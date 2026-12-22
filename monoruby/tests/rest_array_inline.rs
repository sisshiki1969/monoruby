//! The Array of a `*rest` parameter, allocated in line by the JIT.
//!
//! A rest Array of up to five elements (the inline buffer) is built by the
//! compiled code itself rather than by a runtime call, both where a callee's
//! frame is filled (`AsmInst::CreateArray`) and where a rest that was handed
//! over as a window of the caller's slots has to exist after all
//! (`AsmInst::CreateArrayFrom`). These tests pin what must not change: the
//! elements and their order at every length on both sides of the inline
//! limit, a fresh and mutable Array per call, and contents that survive a
//! collection.
extern crate monoruby;
use monoruby::tests::*;

#[test]
fn rest_of_every_length_through_methods() {
    run_test(
        r#"
        def r(*a) = a
        def r1(x, *a) = a
        def r2(x, y = :y, *a, z) = [x, y, a, z]
        def size(*a) = a.size
        out = nil
        40.times do |i|
          out = [
            r, r(i), r(i, 1), r(i, 1, 2), r(i, 1, 2, 3), r(i, 1, 2, 3, 4),
            r(i, 1, 2, 3, 4, 5), r(i, 1, 2, 3, 4, 5, 6),
            r1(i), r1(i, :a), r1(i, :a, :b, :c, :d, :e), r1(i, :a, :b, :c, :d, :e, :f),
            r2(i, 1), r2(i, 1, 2), r2(i, 1, 2, 3), r2(i, 1, 2, 3, 4, 5, 6, 7, 8),
            size, size(i), size(i, i, i, i, i, i),
            r(nil), r([]), r([i]), r(*[i, 2]), r(*[]), r(i, *[1, 2, 3, 4, 5]),
          ]
        end
        out
        "#,
    );
}

#[test]
fn rest_of_every_length_through_blocks() {
    run_test(
        r#"
        def y0 = yield
        def y1(a) = yield(a)
        def y2(a, b) = yield(a, b)
        def y5(a) = yield(a, 1, 2, 3, 4)
        def y6(a) = yield(a, 1, 2, 3, 4, 5)
        def ya(a) = yield([a, a + 1])
        def pass(a, b)
          y2(a, b) { |*xs| yield(*xs) }
        end
        out = nil
        40.times do |i|
          out = [
            y0 { |*xs| xs }, y1(i) { |*xs| xs }, y2(i, :b) { |*xs| xs },
            y5(i) { |*xs| xs }, y6(i) { |*xs| xs }, ya(i) { |*xs| xs },
            y0 { |a, *xs| [a, xs] }, y1(i) { |a, *xs| [a, xs] },
            y2(i, :b) { |a, *xs| [a, xs] }, y6(i) { |a, *xs, z| [a, xs, z] },
            ya(i) { |a, *xs| [a, xs] },
            pass(i, 2) { |*xs| xs }, pass(i, 2) { |a, b| a + b },
            y1(i) { |*xs| xs.size == 1 ? xs.first : xs },
          ]
        end
        out
        "#,
    );
}

#[test]
fn rest_is_a_fresh_mutable_array_per_call() {
    run_test(
        r#"
        def r(*a) = a
        def grow(*a)
          6.times { |k| a << k }
          a
        end
        def same(*a) = a.equal?(a)
        kept = []
        prev = nil
        diff = 0
        50.times do |i|
          x = r(i, i + 1)
          diff += 1 unless x.equal?(prev)
          prev = x
          x << :pushed
          x[0] = -i
          kept << x << grow(i) << grow << r.frozen? << same(i)
        end
        [diff, kept.size, kept.first(5), kept.last(5), r(1).class, r(1) == [1]]
        "#,
    );
}

#[test]
fn rest_holds_floats_and_heap_values() {
    // The elements are read from the callee's frame slots: a value the
    // caller still has in a register (a Float, most of all) must be
    // written there first.
    run_test(
        r#"
        def r(*a) = a
        def mix(x, y)
          a = x * 1.5
          b = y + 0.25
          r(a, b, a + b, x, "s#{y}")
        end
        def sum(*a)
          s = 0.0
          a.each { |v| s += v }
          s
        end
        out = nil
        acc = 0.0
        60.times do |i|
          out = mix(i, i * 2.0)
          acc += sum(i * 0.5, i + 0.5, 1.0e300 * 0.0, i)
        end
        [out, acc]
        "#,
    );
}

#[test]
fn rest_contents_survive_a_collection() {
    // Enough rest Arrays to leave the free list, bump through whole pages
    // (the inline path's hand-back to the runtime) and be collected, with
    // every other one kept alive across explicit collections.
    run_test(
        r#"
        def r(*a) = a
        def pair(i) = r("k#{i}", [i], i)
        def tail(i) = yield(i, "v#{i}")
        kept = []
        12_000.times do |i|
          x = pair(i)
          y = tail(i) { |*xs| xs }
          if i.even?
            kept << x << y
          end
          GC.start if i % 4000 == 3999
        end
        bad = 0
        kept.each_slice(2).with_index do |(x, y), k|
          i = k * 2
          bad += 1 unless x == ["k#{i}", [i], i] && y == [i, "v#{i}"]
        end
        [kept.size, bad, kept[0], kept[-1]]
        "#,
    );
}

#[test]
fn enumerable_on_a_user_class() {
    // What the rest Array is paid for most: `Enumerable` on a class with
    // its own `each`, whose methods gather the yielded values through a
    // `|*xs|` block.
    run_test_with_prelude(
        r#"
        e = C.new((1..40).to_a)
        m = M.new((1..40).to_a)
        [
          e.any? { |x| x > 39 }, e.all? { |x| x > 0 }, e.to_a.size, e.select(&:even?).size,
          e.each_with_index.to_a.last, e.count { |x| x % 3 == 0 }, e.find { |x| x > 20 },
          e.inject { |a, b| a + b }, e.each_slice(7).to_a.last, e.first(3), e.min, e.sort.last,
          m.to_a.last(2), m.map { |a, b| a + b }.last, m.select { |a, b| b == a * 2 }.size,
          m.each_with_index.to_a.last, m.first, m.first(2), m.include?([3, 6]),
        ]
        "#,
        r#"
        class C
          include Enumerable
          def initialize(a) = @a = a
          def each
            i = 0
            while i < @a.size
              yield @a[i]
              i += 1
            end
            self
          end
        end
        class M
          include Enumerable
          def initialize(a) = @a = a
          def each
            i = 0
            while i < @a.size
              yield @a[i], @a[i] * 2
              i += 1
            end
            self
          end
        end
        "#,
    );
}
