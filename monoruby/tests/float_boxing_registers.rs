//! Boxing a Float that does not fit a flonum allocates, and the code around
//! it may hold values in registers the allocation is free to overwrite: the
//! receiver an inlined `Array#<<` has loaded, and the locals the JIT keeps in
//! registers. Which allocation overwrites them depends on the state of the
//! heap (a new page, a sweep), so each test allocates across many of them,
//! from several starting points (#3334).

use monoruby::tests::*;

/// Iterations per call; the heap runs through a page every few thousand
/// cells. Under `gc-stress` every safepoint collects.
const N: usize = if cfg!(feature = "gc-stress") {
    300
} else {
    4000
};

#[test]
fn receiver_survives_boxing_the_pushed_float() {
    for offset in [0, 700, 1500, 2300] {
        run_test_with_prelude(
            &format!("20.times {{ pushes(7) }}; pushes({N})"),
            &format!(
                r#"
                {offset}.times {{ Object.new }}
                def pushes(n)
                  a = []
                  i = 0
                  x = 1.5
                  while (i += 1) < n
                    x += 0.5
                    a << x
                    x *= 1.1
                  end
                  [a.size, a[0], a[-1], x]
                end
                "#
            ),
        );
    }
}

#[test]
fn locals_in_registers_survive_boxing_a_float() {
    for offset in [0, 700, 1500, 2300] {
        run_test_with_prelude(
            &format!("residents({N}, 1.5e200)"),
            &format!(
                r#"
                {offset}.times {{ Object.new }}
                def residents(n, x)
                  wrong = 0
                  keep = []
                  i = 0
                  while i < n
                    a = []
                    x *= 1.0000001
                    p1 = i + 1
                    p2 = i + 2
                    p3 = i + 3
                    p4 = i + 4
                    a << x
                    wrong += 1 unless p1 == i + 1 && p2 == i + 2 && p3 == i + 3 && p4 == i + 4 && a[0] == x
                    keep << a if i % 3 == 0
                    i += 1
                  end
                  [wrong, keep.size, x]
                end
                "#
            ),
        );
    }
}
