use super::*;

//
// GC module
//

pub(super) fn init(globals: &mut Globals) {
    let klass = globals.define_toplevel_module("GC").id();
    globals.define_builtin(klass, builtin("stat", stat, 0).max(1).module_function());
    globals.define_builtin_module_func(klass, "enable", enable, 0);
    globals.define_builtin_module_func(klass, "disable", disable, 0);
    globals.define_builtin_module_func(klass, "count", count, 0);
    globals.define_builtin_module_func(klass, "total_time", total_time, 0);
    globals.define_builtin_module_func(klass, "measure_total_time", measure_total_time, 0);
    globals.define_builtin_module_func(klass, "measure_total_time=", set_measure_total_time, 1);
    globals.define_builtin_module_func(klass, "stress", stress, 0);
    globals.define_builtin_module_func(klass, "stress=", set_stress, 1);
    // Internals the Ruby-level `GC.start` / `GC.config` in
    // `builtins/gc.rb` drive; see there for why they are split.
    globals.define_builtin_module_func(klass, "__request_gc", request_gc, 1);
    globals.define_builtin_module_func(klass, "__complete_sweep", complete_sweep, 0);
    globals.define_builtin_module_func(klass, "__allow_full_mark", allow_full_mark, 0);
    globals.define_builtin_module_func(klass, "__latest_gc_major", latest_gc_major, 0);
    globals.define_builtin_module_func(klass, "__allow_full_mark=", set_allow_full_mark, 1);

    let profiler = globals
        .define_module_with_identid(IdentId::get_id("Profiler"), klass)
        .id();
    globals.define_builtin_module_func(profiler, "enabled?", profiler_enabled, 0);
    globals.define_builtin_module_func(profiler, "enable", profiler_enable, 0);
    globals.define_builtin_module_func(profiler, "disable", profiler_disable, 0);
    globals.define_builtin_module_func(profiler, "clear", profiler_clear, 0);
    globals.define_builtin_module_func(profiler, "result", profiler_result, 0);
    globals.define_builtin_module_func(profiler, "total_time", profiler_total_time, 0);
    globals.define_builtin_module_func(profiler, "raw_data", profiler_raw_data, 0);
}

/// The `GC.stat` keys, in CRuby 4.0 order.
///
/// Everything monoruby's collector actually has an answer for is a real
/// allocator counter (see [`stat_value`]). The rest — compaction and
/// finalizer bookkeeping, and CRuby's separate old-generation malloc
/// accounting — is reported as 0 because monoruby has no equivalent
/// concept, not because the number is unavailable.
const STAT_KEYS: &[&str] = &[
    "count",
    "time",
    "marking_time",
    "sweeping_time",
    "heap_allocated_pages",
    "heap_empty_pages",
    "heap_allocatable_slots",
    "heap_available_slots",
    "heap_live_slots",
    "heap_free_slots",
    "heap_final_slots",
    "heap_marked_slots",
    "heap_eden_pages",
    "total_allocated_pages",
    "total_freed_pages",
    "total_allocated_objects",
    "total_freed_objects",
    "malloc_increase_bytes",
    "malloc_increase_bytes_limit",
    "minor_gc_count",
    "major_gc_count",
    "compact_count",
    "read_barrier_faults",
    "total_moved_objects",
    "remembered_wb_unprotected_objects",
    "remembered_wb_unprotected_objects_limit",
    "old_objects",
    "old_objects_limit",
    "oldmalloc_increase_bytes",
    "oldmalloc_increase_bytes_limit",
];

/// Value of a `GC.stat` key. `None` for keys we don't recognise, so
/// `GC.stat(:bogus)` can raise.
fn stat_value(name: &str) -> Option<i64> {
    crate::alloc::ALLOC.with(|alloc| {
        let alloc = alloc.borrow();
        Some(match name {
            "count" => alloc.total_gc_counter() as i64,
            // CRuby reports the three timers in milliseconds.
            "time" => (alloc.gc_time_ns() / 1_000_000) as i64,
            "marking_time" => (alloc.mark_time_ns() / 1_000_000) as i64,
            "sweeping_time" => (alloc.sweep_time_ns() / 1_000_000) as i64,
            "heap_allocated_pages" | "heap_eden_pages" => alloc.page_count() as i64,
            "heap_empty_pages" => alloc.empty_page_count() as i64,
            "heap_allocatable_slots" => alloc.allocatable_slots() as i64,
            "heap_available_slots" => alloc.available_slots() as i64,
            "heap_live_slots" | "heap_marked_slots" => alloc.live_count() as i64,
            "heap_free_slots" => alloc.free_count() as i64,
            "total_allocated_pages" => alloc.total_allocated_pages() as i64,
            "total_freed_pages" => alloc.total_freed_pages() as i64,
            "total_allocated_objects" => alloc.total_allocated() as i64,
            "total_freed_objects" => alloc.total_freed() as i64,
            "malloc_increase_bytes" => crate::alloc::malloc_amount() as i64,
            "malloc_increase_bytes_limit" => crate::alloc::malloc_gc_threshold() as i64,
            "minor_gc_count" => alloc.minor_gc_count() as i64,
            "major_gc_count" => alloc.major_gc_count() as i64,
            "remembered_wb_unprotected_objects" => alloc.remembered_count() as i64,
            "old_objects" => alloc.old_count() as i64,
            "old_objects_limit" => alloc.old_objects_limit() as i64,
            // No finalizers, no compaction, no separate old-gen malloc
            // accounting.
            "heap_final_slots"
            | "compact_count"
            | "read_barrier_faults"
            | "total_moved_objects"
            | "remembered_wb_unprotected_objects_limit"
            | "oldmalloc_increase_bytes"
            | "oldmalloc_increase_bytes_limit" => 0,
            _ => return None,
        })
    })
}

///
/// ### GC.stat
///
/// - stat -> Hash
/// - stat(key) -> Integer
/// - stat(hash) -> Hash
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC/s/stat.html]
#[monoruby_builtin]
fn stat(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    match lfp.try_arg(0) {
        // `GC.stat(nil)` behaves like the no-argument form.
        Some(arg) if arg.is_nil() => stat_full_hash(vm, globals),
        // `GC.stat(hash)` fills the given hash (preserving keys we don't
        // set) and returns the *same* hash object.
        Some(arg) if arg.try_hash_ty().is_some() => {
            let mut hash = arg.try_hash_ty().unwrap();
            for key in STAT_KEYS {
                let v = Value::integer(stat_value(key).unwrap_or(0));
                hash.insert(Value::symbol_from_str(key), v, vm, globals)?;
            }
            Ok(arg)
        }
        // `GC.stat(:key)` / `GC.stat("key")` returns a single Integer.
        Some(arg) if arg.try_symbol().is_some() || arg.is_str().is_some() => {
            let key_name = arg.expect_symbol_or_to_str(vm, globals)?;
            let name = key_name.to_string();
            match stat_value(&name) {
                Some(v) => Ok(Value::integer(v)),
                None => Err(MonorubyErr::argumenterr(format!("unknown key: {}", name))),
            }
        }
        // Anything else (Integer, Array, …) is a TypeError in CRuby.
        Some(_) => Err(MonorubyErr::typeerr("non-hash or symbol given")),
        None => stat_full_hash(vm, globals),
    }
}

/// Build the full `GC.stat` Hash (all keys → Integer values).
fn stat_full_hash(vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
    let mut inner = HashmapInner::default();
    for key in STAT_KEYS {
        let v = Value::integer(stat_value(key).unwrap_or(0));
        inner.insert(Value::symbol_from_str(key), v, vm, globals)?;
    }
    Ok(Value::hash_from_inner(inner))
}

///
/// ### GC.count
///
/// - count -> Integer
///
/// The number of times GC has run so far.
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC/s/count.html]
#[monoruby_builtin]
fn count(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let n = crate::alloc::ALLOC.with(|alloc| alloc.borrow().total_gc_counter());
    Ok(Value::integer(n as i64))
}

///
/// Internal: ask for a collection at the next VM safepoint.
///
/// Running one inline here would be unsafe — only at a safepoint are the
/// JIT caller's live registers spilled where the root scan can see them
/// — so `GC.start` (Ruby side, `builtins/gc.rb`) requests here and then
/// crosses a safepoint before returning. A truthy `full_mark` forces the
/// pending collection to be a major one; otherwise the collector picks
/// minor or major as usual.
#[monoruby_builtin]
fn request_gc(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    crate::alloc::request_gc(lfp.arg(0).as_bool());
    Ok(Value::nil())
}

/// `GC.start(immediate_sweep: true)`: the collection `GC.start` caused
/// left most of its sweep to the allocator (lazy sweep); finish it now,
/// so everything the collection found dead is reclaimed by the time
/// `GC.start` returns, as on CRuby.
#[monoruby_builtin]
fn complete_sweep(_vm: &mut Executor, _globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().complete_sweep());
    Ok(Value::nil())
}

///
/// Internal: whether the latest collection was a major one, nil before
/// the first. `GC.latest_gc_info` (`builtins/gc.rb`) builds on it.
#[monoruby_builtin]
fn latest_gc_major(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let major = crate::alloc::ALLOC.with(|alloc| alloc.borrow().latest_gc_major());
    Ok(major.map_or(Value::nil(), Value::bool))
}

///
/// ### GC.total_time
///
/// - total_time -> Integer
///
/// Nanoseconds spent collecting so far. Frozen while
/// `GC.measure_total_time` is false.
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC/s/total_time.html]
#[monoruby_builtin]
fn total_time(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ns = crate::alloc::ALLOC.with(|alloc| alloc.borrow().gc_time_ns());
    Ok(Value::integer(ns as i64))
}

///
/// ### GC.measure_total_time
///
/// - measure_total_time -> bool
/// - measure_total_time=(flag) -> flag
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC/s/measure_total_time.html]
#[monoruby_builtin]
fn measure_total_time(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let flag = crate::alloc::ALLOC.with(|alloc| alloc.borrow().measure_time());
    Ok(Value::bool(flag))
}

#[monoruby_builtin]
fn set_measure_total_time(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let flag = lfp.arg(0).as_bool();
    crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().set_measure_time(flag));
    Ok(lfp.arg(0))
}

///
/// ### GC.stress
///
/// - stress -> bool
/// - stress=(flag) -> flag
///
/// With stress on, every VM safepoint collects: the poll flag is put
/// back into its trigger band at the end of each collection. CRuby
/// collects once per *allocation*; monoruby cannot, because the JIT
/// inlines the allocation fast path, but collecting at every safepoint
/// shakes out missing roots the same way.
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC/s/stress.html]
#[monoruby_builtin]
fn stress(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let flag = crate::alloc::ALLOC.with(|alloc| alloc.borrow().stress());
    Ok(Value::bool(flag))
}

#[monoruby_builtin]
fn set_stress(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let flag = lfp.arg(0).as_bool();
    crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().set_stress(flag));
    Ok(lfp.arg(0))
}

///
/// Internal: `GC.config[:rgengc_allow_full_mark]` accessors. Off means
/// `decide_gc_kind` never picks a major collection on its own.
#[monoruby_builtin]
fn allow_full_mark(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let flag = crate::alloc::ALLOC.with(|alloc| alloc.borrow().allow_full_mark());
    Ok(Value::bool(flag))
}

#[monoruby_builtin]
fn set_allow_full_mark(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let flag = lfp.arg(0).as_bool();
    crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().set_allow_full_mark(flag));
    Ok(lfp.arg(0))
}

//
// GC::Profiler
//

#[monoruby_builtin]
fn profiler_enabled(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let flag = crate::alloc::ALLOC.with(|alloc| alloc.borrow().profile_enabled());
    Ok(Value::bool(flag))
}

#[monoruby_builtin]
fn profiler_enable(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().set_profile_enabled(true));
    Ok(Value::nil())
}

#[monoruby_builtin]
fn profiler_disable(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().set_profile_enabled(false));
    Ok(Value::nil())
}

#[monoruby_builtin]
fn profiler_clear(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().clear_profile());
    Ok(Value::nil())
}

///
/// ### GC::Profiler.result
///
/// - result -> String
///
/// The collected records in CRuby's report layout.
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC=3a=3aProfiler/s/result.html]
#[monoruby_builtin]
fn profiler_result(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let s = crate::alloc::ALLOC.with(|alloc| {
        let alloc = alloc.borrow();
        let records = alloc.profile_records();
        // CRuby reports nothing at all unless the profiler is running
        // and has something to show.
        if !alloc.profile_enabled() || records.is_empty() {
            return String::new();
        }
        // The header counts every collection the process has run (CRuby
        // prints `GC.count` here); the rows are the ones recorded since
        // the profiler was enabled.
        let mut s = format!("GC {} invokes.\n", alloc.total_gc_counter());
        s += "Index    Invoke Time(sec)       Use Size(byte)     Total Size(byte)         Total Object                    GC Time(ms)\n";
        for (i, r) in records.iter().enumerate() {
            s += &format!(
                "{:5} {:19.3} {:20} {:20} {:20} {:30.20}\n",
                i + 1,
                r.invoke_time,
                r.heap_use_size,
                r.heap_total_size,
                r.heap_total_objects,
                r.gc_time_ns as f64 / 1_000_000.0,
            );
        }
        s
    });
    Ok(Value::string(s))
}

///
/// ### GC::Profiler.total_time
///
/// - total_time -> Float
///
/// Seconds spent in the collections the profiler recorded.
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC=3a=3aProfiler/s/total_time.html]
#[monoruby_builtin]
fn profiler_total_time(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let secs = crate::alloc::ALLOC.with(|alloc| {
        alloc
            .borrow()
            .profile_records()
            .iter()
            .map(|r| r.gc_time_ns as f64)
            .sum::<f64>()
            / 1_000_000_000.0
    });
    Ok(Value::float(secs))
}

///
/// ### GC::Profiler.raw_data
///
/// - raw_data -> [Hash] | nil
///
/// One Hash per recorded collection; `nil` while the profiler is off.
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC=3a=3aProfiler/s/raw_data.html]
#[monoruby_builtin]
fn profiler_raw_data(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let (enabled, records) = crate::alloc::ALLOC.with(|alloc| {
        let alloc = alloc.borrow();
        (alloc.profile_enabled(), alloc.profile_records().to_vec())
    });
    if !enabled {
        return Ok(Value::nil());
    }
    let mut ary = vec![];
    for r in records {
        let mut inner = HashmapInner::default();
        let mut put = |k: &str, v: Value| -> Result<()> {
            inner.insert(Value::symbol_from_str(k), v, vm, globals)?;
            Ok(())
        };
        put("GC_TIME", Value::float(r.gc_time_ns as f64 / 1e9))?;
        put("GC_INVOKE_TIME", Value::float(r.invoke_time))?;
        put("HEAP_USE_SIZE", Value::integer(r.heap_use_size as i64))?;
        put("HEAP_TOTAL_SIZE", Value::integer(r.heap_total_size as i64))?;
        put(
            "HEAP_TOTAL_OBJECTS",
            Value::integer(r.heap_total_objects as i64),
        )?;
        // monoruby never collects lazily, so every recorded cycle marked;
        // the informative bit is whether it was a full-heap one.
        put("GC_IS_MARKED", Value::bool(true))?;
        put("MAJOR_GC", Value::bool(r.major))?;
        ary.push(Value::hash_from_inner(inner));
    }
    Ok(Value::array_from_vec(ary))
}

///
/// ### GC.enable
///
/// - enable -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC/s/enable.html]
#[monoruby_builtin]
fn enable(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let was_disabled = !Globals::gc_enable(true);
    Ok(Value::bool(was_disabled))
}

///
/// ### GC.disable
///
/// - disable -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/GC/s/disable.html]
#[monoruby_builtin]
fn disable(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let was_disabled = !Globals::gc_enable(false);
    Ok(Value::bool(was_disabled))
}

#[cfg(test)]
mod tests {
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
        assert!(pages_after < pages_peak / 4, "pages stayed in service: {v:?}");
        assert!(empty > pages_peak / 2, "salvaged pages not accounted as empty: {v:?}");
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
        let n = if cfg!(feature = "gc-stress") { 2_000 } else { 50_000 };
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
        let n = if cfg!(feature = "gc-stress") { 200 } else { 2_000 };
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
                assert!(a.garbage_pending(), "the collection swept everything itself");
            }
            let before = a.total_freed();
            a.complete_sweep();
            assert!(!a.garbage_pending());
            if !cfg!(feature = "gc-stress") {
                // `b`'s odd half at least, which died scattered among
                // survivors. (Most of `a`'s pages died whole; the ones
                // past the free-page reserve are released to the OS, and
                // their cells dropped, within the collection.)
                assert!(a.total_freed() >= before + 100_000, "{} -> {}", before, a.total_freed());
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
}
