use crate::tests::*;

#[test]
fn empty_pages_go_back_to_the_os() {
    // Grow the heap with garbage, collect, and the pages that emptied
    // out beyond the resident reserve are handed back: they still
    // count as empty pages (reusable), and on Linux the memory behind
    // them is gone at once. The residency check asks `mincore` about
    // this thread's arena rather than reading the process RSS, which
    // every other test thread's arena moves too.
    let res = run_test_no_result_check(
        r##"
            keep = []
            400.times { |i| keep << Array.new(2000) { |j| [i, j] } }
            pages_peak = GC.stat(:heap_allocated_pages)
            keep = nil
            GC.start
            GC.start
            [pages_peak, GC.stat(:heap_allocated_pages), GC.stat(:heap_empty_pages)]
            "##,
    );
    let v: Vec<i64> = res
        .as_array()
        .iter()
        .map(|v| v.try_fixnum().unwrap())
        .collect();
    let (pages_peak, pages_after, empty) = (v[0], v[1], v[2]);
    assert!(pages_peak > 100, "heap did not grow: {v:?}");
    assert!(
        pages_after < pages_peak / 4,
        "pages stayed in service: {v:?}"
    );
    assert!(
        empty > pages_peak / 2,
        "salvaged pages not accounted as empty: {v:?}"
    );
    // The allocator is thread-local and outlives the `Globals` above,
    // so it still holds the post-collection page lists here.
    let (released, resident) = crate::alloc::ALLOC.with(|alloc| {
        let alloc = alloc.borrow();
        (
            alloc.released_page_count() as i64,
            #[cfg(any(target_os = "linux", target_os = "macos"))]
            alloc.resident_released_pages(),
            #[cfg(not(any(target_os = "linux", target_os = "macos")))]
            0,
        )
    });
    assert!(
        released > pages_peak / 2,
        "salvaged pages not released: {v:?} released={released}"
    );
    if cfg!(target_os = "linux") {
        assert_eq!(
            resident, 0,
            "released pages still resident: {v:?} released={released}"
        );
    }
}

#[test]
fn gc_compact_is_a_full_gc_noop() {
    // The `GC.compact if GC.respond_to?(:compact)` guard idiom must
    // run the call, and the return keeps CRuby's shape (per-type
    // tables, empty here because nothing ever moves).
    run_test_once(r#"(GC.compact if GC.respond_to?(:compact)).class.to_s"#);
    run_test_once(r#"GC.compact.keys"#);
    run_test_once(r#"GC.latest_compact_info.keys"#);
}

#[test]
fn gc_stat() {
    run_test("GC.stat.class");
    run_test("GC.stat.is_a?(Hash)");
    run_test("GC.stat(:count).is_a?(Integer)");
}

#[test]
fn gc_count() {
    run_test("GC.count.is_a?(Integer)");
}

#[test]
fn gc_enable_disable() {
    run_test("GC.enable; GC.disable; GC.disable");
    run_test("GC.enable; GC.disable; GC.enable");
}

#[test]
fn gc_start() {
    run_test("GC.start");
}

#[test]
fn gc_stat_variants() {
    run_test("GC.stat(:count).is_a?(Integer)");
    run_test("GC.stat(nil).is_a?(Hash)");
    run_test("GC.stat.values.all? { |v| v.is_a?(Integer) }");
    run_test(
        "h = { count: \"x\", __other__: \"y\" }; r = GC.stat(h); \
             [r.equal?(h), h[:count].is_a?(Integer), h[:__other__]]",
    );
    run_test("(GC.stat(7) rescue $!.class)");
    run_test("(GC.stat(:bogus_key) rescue $!.class)");
}

#[test]
fn gc_stat_is_consistent() {
    // The counters describe one heap, so they have to agree with
    // each other — that is what makes them worth reporting.
    run_test_once(
        r##"
            GC.start
            s = GC.stat
            [
              s[:heap_live_slots] <= s[:heap_available_slots],
              s[:heap_free_slots] <= s[:heap_available_slots],
              s[:heap_allocatable_slots] <= s[:heap_available_slots],
              s[:total_allocated_objects] >= s[:total_freed_objects],
              s[:total_allocated_pages] >= s[:total_freed_pages],
              s[:count] == s[:minor_gc_count] + s[:major_gc_count],
              s[:major_gc_count] > 0,
              s[:heap_allocated_pages] > 0,
              s[:heap_available_slots] > 0,
              s[:old_objects] <= s[:heap_live_slots],
              s[:malloc_increase_bytes_limit] > 0,
              s[:time] >= s[:marking_time],
              s[:time] >= s[:sweeping_time],
              s.values.all? { |v| v.is_a?(Integer) && v >= 0 },
            ]
            "##,
    );
}

#[test]
fn gc_start_is_synchronous() {
    // `GC.start` must have collected by the time it returns, with no
    // loop of the caller's own to reach a safepoint.
    run_test_once(
        r##"
            before = GC.count
            GC.start
            after = GC.count
            major = GC.stat(:major_gc_count)
            GC.start
            [after > before, GC.stat(:major_gc_count) > major]
            "##,
    );
}

#[test]
fn gc_start_full_mark_selects_the_kind() {
    // Under per-safepoint stress, a threshold-triggered major can fire
    // inside the measurement window when the suite runs in one process
    // (heap state accumulated by earlier tests), so the "no major
    // during a minor request" equality races. Compiled out (not a
    // runtime branch) so the unused arm doesn't show as uncovered in
    // the CI coverage build: check only the monotonic effects under
    // stress, the full equality otherwise.
    #[cfg(feature = "gc-stress")]
    run_test_once(
        r##"
            minor = GC.stat(:minor_gc_count)
            GC.start(full_mark: false)
            a = GC.stat(:minor_gc_count) > minor
            major = GC.stat(:major_gc_count)
            GC.start
            [a, GC.stat(:major_gc_count) > major]
            "##,
    );
    // `full_mark: false` asks for a young-generation collection; the
    // default asks for a full one.
    #[cfg(not(feature = "gc-stress"))]
    run_test_once(
        r##"
            minor = GC.stat(:minor_gc_count)
            major = GC.stat(:major_gc_count)
            GC.start(full_mark: false)
            a = [GC.stat(:minor_gc_count) > minor, GC.stat(:major_gc_count) == major]
            major = GC.stat(:major_gc_count)
            GC.start
            [a, GC.stat(:major_gc_count) > major]
            "##,
    );
}

#[test]
fn gc_time_measurement() {
    // `GC.total_time` is nanoseconds and only moves while
    // `measure_total_time` is on.
    run_test_once(
        r##"
            GC.measure_total_time = false
            frozen = GC.total_time
            GC.start
            a = GC.total_time == frozen
            GC.measure_total_time = true
            before = GC.total_time
            GC.start
            b = GC.total_time > before
            [GC.total_time.is_a?(Integer), a, b, GC.measure_total_time]
            "##,
    );
}

#[test]
fn gc_stress_collects() {
    // Stress mode collects far more often than allocation pressure
    // alone would.
    run_test_once(
        r##"
            GC.stress = false
            before = GC.count
            GC.stress = true
            100.times { Object.new }
            grew = GC.count - before
            GC.stress = false
            [GC.stress, grew > 10]
            "##,
    );
}

#[test]
fn gc_auto_compact() {
    // Round-trips the stored value; monoruby never actually compacts
    // but the API must be compatible with callers that set it freely.
    run_test_once("[true, false].include?(GC.auto_compact)");
    run_test_once("GC.auto_compact = false; GC.auto_compact");
    run_test_once("GC.auto_compact = true; GC.auto_compact");
}

#[test]
fn gc_config() {
    run_test("GC.config.is_a?(Hash)");
    run_test("GC.config[:implementation]");
    run_test("GC.config({}) == GC.config");
    run_test("GC.config(nil) == GC.config");
    run_test("(GC.config(implementation: \"x\") rescue $!.class)");
    // `:rgengc_allow_full_mark` round-trips, unknown keys are ignored
    // and the value is coerced to a boolean.
    run_test_once(
        r##"
            was = GC.config[:rgengc_allow_full_mark]
            begin
              a = GC.config(rgengc_allow_full_mark: nil)[:rgengc_allow_full_mark]
              b = GC.config[:rgengc_allow_full_mark]
              c = GC.config(rgengc_allow_full_mark: 1.23)[:rgengc_allow_full_mark]
              d = GC.config(foo: "bar")[:rgengc_allow_full_mark]
              [a, b, c, d]
            ensure
              GC.config(rgengc_allow_full_mark: was)
            end
            "##,
    );
}

#[test]
fn gc_config_suppresses_self_chosen_major() {
    // With full marking off the collector only ever picks a minor
    // collection; an explicit `GC.start` still forces a major.
    //
    // The big loop exists to organically drive collections in a normal
    // build; under gc-stress every safepoint collects already, and the
    // full-size loop runs for >5min on CI.
    let n = if cfg!(feature = "gc-stress") {
        5_000
    } else {
        200_000
    };
    run_test_once(&format!(
        r##"
            GC.config(rgengc_allow_full_mark: false)
            begin
              major = GC.stat(:major_gc_count)
              {n}.times {{ Object.new }}
              a = GC.stat(:major_gc_count) == major
              GC.start
              [a, GC.stat(:major_gc_count) > major]
            ensure
              GC.config(rgengc_allow_full_mark: true)
            end
            "##
    ));
}

#[test]
fn gc_budget_scales_with_the_heap() {
    // The same amount of garbage, churned once against a small live
    // set and once against a large one. What a collection costs is
    // set by how much is live, so the allocation it is amortised over
    // has to grow with the heap: the big-heap run must collect
    // *fewer* times than the small-heap one, not more. Under a fixed
    // budget the second run collects at least as often as the first.
    if cfg!(feature = "gc-stress") {
        // Every safepoint collects, so `GC.count` measures the stress
        // mode rather than the trigger policy.
        return;
    }
    // The budget floor is `PAGES_PER_GC_TRIGGER` (32) pages, so the
    // large run has to hold more than `32 * GC_HEAP_FRACTION` (512)
    // pages — about 2M cells — before the heap-scaled budget exceeds
    // the floor; 4M single-element Arrays (~1000 pages) put the budget
    // at ~60 pages against the small run's 32.
    run_test_once(
        r##"
            def churn(n) = n.times { |i| [i, i] }
            churn(50_000); GC.start
            b = GC.count; churn(1_200_000); small = GC.count - b
            keep = Array.new(4_000_000) { |i| [i] }
            GC.start
            b = GC.count; churn(1_200_000); large = GC.count - b
            [small > 0, large < small, keep.size == 4_000_000]
            "##,
    );
}

#[test]
fn old_generation_retires_with_its_objects() {
    // A major GC keeps the old generation across the cycle, so the
    // only place an old cell leaves `old_bits`/`old_objects` is where
    // it is actually reclaimed (sweep, or a salvaged all-dead page).
    // If either accounting path were missing, `old_objects` would
    // ratchet upwards instead of following the live old set down.
    let n = if cfg!(feature = "gc-stress") {
        2_000
    } else {
        50_000
    };
    run_test_once(&format!(
        r##"
            big = Array.new({n}) {{ |i| [i] }}
            5.times {{ GC.start }}
            high = GC.stat(:old_objects)
            big = nil
            5.times {{ GC.start }}
            low = GC.stat(:old_objects)
            [high > {n} * 4 / 5, low + {n} * 4 / 5 < high]
            "##
    ));
}

#[test]
fn old_to_young_edges_survive_across_a_major() {
    // The remembered set is no longer rebuilt from scratch by every
    // major, so a store into an object that was old *before* that
    // major has to be covered by the write barrier alone. Attach the
    // young children after the majors, then collect only the young
    // generation: each child is reachable from an old parent and
    // nothing else.
    let n = if cfg!(feature = "gc-stress") {
        200
    } else {
        2_000
    };
    run_test_once(&format!(
        r##"
            parents = Array.new({n}) {{ [] }}
            5.times {{ GC.start }}
            parents.each_with_index {{ |a, i| a << "child#{{i}}" }}
            2.times {{ GC.start(full_mark: false) }}
            [parents.map {{ |a| a[0] }}.uniq.size, parents.all? {{ |a| a.size == 1 }}]
            "##
    ));
}

#[test]
fn gc_garbage_collect() {
    run_test("o = Object.new; o.extend(GC); o.garbage_collect");
}

#[test]
fn gc_profiler() {
    run_test(
        "GC::Profiler.enable; r = GC::Profiler.enabled?; \
             GC::Profiler.disable; [r, GC::Profiler.enabled?]",
    );
    run_test("GC::Profiler.result.is_a?(String)");
    run_test("GC::Profiler.total_time.is_a?(Float)");
    run_test("GC::Profiler.clear");
}

#[test]
fn gc_profiler_records_each_collection() {
    // One record per collection while enabled, none once cleared or
    // disabled, and `raw_data` carries the per-cycle numbers.
    run_test_once(
        r##"
            GC::Profiler.clear
            GC::Profiler.enable
            begin
              GC.start
              GC.start
              data = GC::Profiler.raw_data
              # The header counts every collection the process ran, so
              # only its shape is comparable across implementations.
              head = GC::Profiler.result.lines[0]
              header = head.start_with?("GC ") && head.end_with?(" invokes.\n")
              keys = data[0].keys.sort
              ok = data.all? do |r|
                r[:GC_TIME].is_a?(Float) && r[:GC_TIME] >= 0 &&
                  r[:GC_INVOKE_TIME].is_a?(Float) &&
                  r[:HEAP_USE_SIZE] <= r[:HEAP_TOTAL_SIZE] &&
                  r[:HEAP_TOTAL_OBJECTS] > 0
              end
              total = GC::Profiler.total_time
              GC::Profiler.clear
              [data.size >= 2, ok, header, keys.include?(:GC_TIME),
               total.is_a?(Float), total >= 0, GC::Profiler.result.lines[0]]
            ensure
              GC::Profiler.disable
              GC::Profiler.clear
            end
            "##,
    );
}

#[test]
fn gc_profiler_raw_data_is_nil_when_disabled() {
    run_test_once("GC::Profiler.disable; GC::Profiler.raw_data");
}

// Every link of a chain used to cost a nested `mark` →
// `mark_children` → `mark` frame, so a graph a few tens of thousands
// deep overflowed the native stack and aborted the process *inside*
// the collector. 150K is comfortably past where that happened (~75K
// on an 8MB main stack), and each shape below exercises a different
// `mark_children` arm.
//
// Skipped under `gc-stress`: the point of the test is the depth, and
// 600K allocations each forcing a full collection of a heap that
// never stops growing is quadratic.
#[test]
#[cfg_attr(feature = "gc-stress", ignore)]
fn mark_survives_deeply_nested_object_graphs() {
    run_test_once(
        r##"
            N = 150_000

            class DeepNode
              attr_accessor :nxt
              def initialize(n) = @nxt = n
            end
            DeepStruct = Struct.new(:nxt)

            def chain_depth(head)
              d = 0
              while head
                d += 1
                head = yield(head)
              end
              d
            end

            depths = []

            a = nil
            N.times { a = [a] }
            GC.start
            depths << chain_depth(a) { |x| x[0] }

            h = nil
            N.times { h = { nxt: h } }
            GC.start
            depths << chain_depth(h) { |x| x[:nxt] }

            o = nil
            N.times { o = DeepNode.new(o) }
            GC.start
            depths << chain_depth(o) { |x| x.nxt }

            s = nil
            N.times { s = DeepStruct.new(s) }
            GC.start
            depths << chain_depth(s) { |x| x.nxt }

            depths
            "##,
    );
}

#[test]
fn a_collection_leaves_the_sweep_to_the_allocator() {
    // The pause is the mark plus the page being filled: everything
    // else the collection found dead is reclaimed afterwards, by the
    // allocator or by `GC.start(immediate_sweep: true)`.
    let mut globals = crate::Globals::new_test();
    let res = globals.run(
        r#"
            a = Array.new(200_000) { |i| [i] }
            b = Array.new(200_000) { |i| i.even? ? [i] : nil }
            a = nil
            b = nil
            GC.start(immediate_sweep: false)
            nil
            "#
        .to_string(),
        std::path::Path::new("."),
    );
    assert!(res.is_ok(), "{:?}", res.err());
    crate::alloc::ALLOC.with(|a| {
        let mut a = a.borrow_mut();
        // Under per-safepoint stress the program's own tail collects
        // again, so what is left pending is not the point there.
        if !cfg!(feature = "gc-stress") {
            assert!(
                a.garbage_pending(),
                "the collection swept everything itself"
            );
        }
        let before = a.total_freed();
        a.complete_sweep();
        assert!(!a.garbage_pending());
        if !cfg!(feature = "gc-stress") {
            // `b`'s odd half at least, which died scattered among
            // survivors. (Most of `a`'s pages died whole; the ones
            // past the free-page reserve are released to the OS, and
            // their cells dropped, within the collection.)
            assert!(
                a.total_freed() >= before + 100_000,
                "{} -> {}",
                before,
                a.total_freed()
            );
        }
    });
}

#[test]
fn each_object_does_not_see_unswept_garbage() {
    // A dead cell on a page waiting for its sweep still has a live
    // header; the heap walk must finish the sweep before reading it.
    run_test_once(
        r##"
            class LazyFoo; def initialize(i) = @i = i; end
            a = Array.new(100_000) { |i| LazyFoo.new(i) }
            keep = a.each_slice(1000).map(&:first)
            a = nil
            GC.start(immediate_sweep: false)
            n = ObjectSpace.each_object(LazyFoo).count
            [n >= 100, n < 1_000]
            "##,
    );
}

#[test]
fn the_fstring_table_does_not_resurrect_unswept_garbage() {
    // The table is weak: a key copy a dead Hash held is still in it
    // after the mark that found it dead, until its page is swept.
    // Handing it to a new Hash would have that sweep free a key the
    // new Hash holds.
    run_test_once(
        r##"
            h = {}
            20_000.times { |i| h["lazykey#{i}"] = i }
            h = nil
            GC.start(immediate_sweep: false)
            h2 = {}
            20_000.times { |i| h2["lazykey#{i}"] = i }
            junk = nil
            300_000.times { |i| junk = "junk#{i}" }
            GC.start
            h2.keys.each_with_index.all? { |k, i| k == "lazykey#{i}" && k.frozen? }
            "##,
    );
}

/// A program that leaves garbage of every kind the sweep tells apart
/// (payload in the cell or outside it, an ivar table or none)
/// scattered among survivors of the same kinds, so that no page
/// dies whole. Everything is alive when it ends: `keep` holds one
/// object in four, and `all = nil` kills the rest together.
fn mixed_garbage(rounds: usize) -> String {
    format!(
        r##"
            SweepS = Struct.new(:a, :b)
            SweepL = Struct.new(:a, :b, :c, :d, :e, :f, :g, :h)
            class SweepP
              def initialize(i) = @i = i
              def v = @i
            end
            class SweepQ
              def initialize(i)
                @a = @b = @c = @d = @e = @f = @g = @h = i
              end
              def v = @a + @h
            end
            make = [
              ->(i) {{ SweepP.new(i) }},
              ->(i) {{ SweepQ.new(i) }},
              ->(i) {{ i * 1.0e200 }},
              ->(i) {{ (i..i + 2) }},
              ->(i) {{ proc {{ i }} }},
              ->(i) {{ i.method(:+) }},
              ->(i) {{ i.method(:+).unbind }},
              ->(i) {{ Complex(i, 1) }},
              ->(i) {{ Rational(i, 7) }},
              ->(i) {{ (1 << 80) + i }},
              ->(i) {{ [i, i] }},
              ->(i) {{ Array.new(12, i) }},
              ->(i) {{ Array.new(12, i)[2, 8] }},
              ->(i) {{ "s#{{i}}" }},
              ->(i) {{ "a long string #{{i}} " * 4 }},
              ->(i) {{ ("a long string #{{i}} " * 4)[3, 50] }},
              ->(i) {{ {{ a: i }} }},
              ->(i) {{ {{ a: i, b: i, c: i, d: i, e: i }} }},
              ->(i) {{ {{ "key#{{i}}" => i }} }},
              ->(i) {{ SweepS.new(i, i) }},
              ->(i) {{ SweepL.new(i, i, i, i, i, i, i, i) }},
              ->(i) {{ o = Object.new; o.instance_variable_set(:@extra, i); o }},
            ]
            keep = []
            all = []
            {rounds}.times do |i|
              make.each_with_index do |m, k|
                o = m.(i)
                all << o
                keep << o if (i + k) % 4 == 0
              end
            end
            "##
    )
}

#[test]
fn the_sweep_spares_the_survivors_of_every_kind() {
    // The allocator sweeps the pages as the loop below asks for
    // cells, and reuses what it frees: a cell released by mistake
    // would be overwritten under its holder.
    let rounds = if cfg!(feature = "gc-stress") {
        60
    } else {
        2_000
    };
    let code = mixed_garbage(rounds)
        + r##"
            all = nil
            GC.start(immediate_sweep: false)
            junk = nil
            150_000.times { |i| junk = [i, i.to_s] }
            GC.start
            keep.map { |o|
              case o
              when Proc then o.call
              when Method then o.call(1)
              when UnboundMethod then o.name
              when SweepP, SweepQ then o.v
              when Struct then o.to_a
              when Hash, Array, String, Numeric, Range then o
              else o.instance_variable_get(:@extra)
              end
            }.inspect.bytes.sum
            "##;
    run_test_once(&code);
}

#[test]
fn the_sweep_counts_the_dead_of_every_kind() {
    let rounds = if cfg!(feature = "gc-stress") {
        60
    } else {
        2_000
    };
    let mut globals = crate::Globals::new_test();
    let res = globals.run(
        mixed_garbage(rounds)
            + r##"
                before = GC.stat(:total_freed_objects)
                all = nil
                GC.start(immediate_sweep: false)
                before
                "##,
        std::path::Path::new("."),
    );
    let before = res.unwrap().try_fixnum().unwrap() as usize;
    crate::alloc::ALLOC.with(|a| {
        let mut a = a.borrow_mut();
        // Whatever part of the sweep the allocator has not done yet.
        a.complete_sweep();
        assert!(!a.garbage_pending());
        // Three of four objects of each of the 22 kinds died in that
        // collection, among survivors, and not before it.
        let freed = a.total_freed() - before;
        assert!(freed >= rounds * 22 * 3 / 4, "freed {freed}");
    });
}
