extern crate monoruby;
use monoruby::tests::*;

/// A JIT-compiled `a[i] = v` / `a << v` whose stored value the abstract
/// state proves immediate (a Fixnum result, `nil`, `true`, a Symbol) leaves
/// the GC write barrier out, on the inline and the spilled buffer alike.
/// The arrays are promoted first, so a barrier that was needed and left out
/// would lose the heap children stored next to them at the next minor GC.
#[test]
fn array_store_immediate_skips_write_barrier() {
    run_test(
        r#"
        def set_int(a, i) = a[i] = i * 3
        def set_nil(a, i) = a[i] = nil
        def set_true(a, i) = a[i] = true
        def set_sym(a, i) = a[i] = :s
        def set_obj(a, i) = a[i] = "s#{i}"
        def shl_int(a, i) = a << (i + 1)
        def shl_sym(a, i) = a << :t
        def shl_obj(a, i) = a << [i]
        small = [0, 0, 0, 0]
        big = Array.new(12, 0)
        GC.start; GC.start; GC.start
        30.times do |i|
          j = i % 4
          set_int(small, j); set_nil(small, (j + 1) % 4)
          set_true(big, j); set_sym(big, j + 4); set_int(big, j + 8)
        end
        set_obj(small, 3); set_obj(big, 11)
        s = []
        t = [0, 1, 2, 3, 4, 5]
        GC.start; GC.start; GC.start
        10.times do |i|
          shl_int(s, i); shl_sym(s, i); shl_obj(s, i)
          shl_int(t, i); shl_obj(t, i)
        end
        GC.start
        [small, big, s, t, s.map(&:class).tally, t.last.class]
        "#,
    );
}

/// The loop-JIT twin: a store inside a hot `while` of a promoted array.
#[test]
fn array_store_immediate_in_loop() {
    run_test_once(
        r#"
        a = Array.new(64, 0)
        b = [nil, nil, nil]
        GC.start; GC.start; GC.start
        i = 0
        while i < 300
          a[i & 63] = i
          a[(i + 1) & 63] = nil
          b[i % 3] = :x if i.odd?
          a << i if i % 50 == 0
          i += 1
        end
        a[5] = "heap"
        GC.start
        [a.size, a.compact.sum { |x| x.is_a?(Integer) ? x : x.size }, b, a[5]]
        "#,
    );
}
