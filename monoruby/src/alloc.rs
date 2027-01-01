use crate::RValue;
#[cfg(not(feature = "mimalloc"))]
use std::alloc::System;
use std::alloc::{GlobalAlloc, Layout};
use std::collections::VecDeque;
use std::sync::atomic::{AtomicIsize, AtomicUsize, Ordering};

pub struct RurubyAlloc;

impl RurubyAlloc {
    /// What `alloc` and `alloc_zeroed` do before handing the request on:
    /// the hard cap and the malloc-driven GC trigger.
    #[inline(always)]
    fn before_alloc(layout: &Layout) {
        // Optional hard cap (MONORUBY_MALLOC_HARD_LIMIT): abort with a
        // report instead of letting a runaway allocation OOM-kill the
        // machine. Checked against layout.size() itself too, so even a
        // single multi-GB request (which a polling watchdog can never
        // catch in time) trips it. Costs one relaxed load when disabled.
        let limit = malloc_hard_limit();
        if limit != 0 && !MALLOC_ABORTING.load(Ordering::Relaxed) {
            let projected = malloc_amount_relaxed() + layout.size();
            if projected > limit {
                malloc_hard_limit_abort(layout.size(), projected, limit);
            }
        }
        // Only object-scale buffers count toward the malloc-driven GC trigger;
        // huge one-shot reservations are skipped (see `MALLOC_TRACK_LIMIT`).
        // The same size test gates `dealloc`, so the accounting stays
        // symmetric.
        if layout.size() < MALLOC_TRACK_LIMIT {
            if let Some(total) = malloc_account(layout.size() as isize) {
                request_gc_if_malloc_over(total);
            }
        }
        #[cfg(feature = "gc-log")]
        malloc_stats::record_alloc(layout.size());
    }
}

unsafe impl GlobalAlloc for RurubyAlloc {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        #[cfg(feature = "prof")]
        let _phase = crate::prof::enter_malloc(layout.size());
        Self::before_alloc(&layout);
        #[cfg(feature = "mimalloc")]
        unsafe {
            mimalloc::MiMalloc.alloc(layout)
        }
        #[cfg(not(feature = "mimalloc"))]
        unsafe {
            System.alloc(layout)
        }
    }

    /// Overridden so that a zeroed buffer reaches `calloc`, which skips
    /// the `memset` for memory fresh from the kernel (already zero). The
    /// default would `alloc` and then write every byte, faulting in each
    /// page of a large buffer even when the caller only ever writes the
    /// first few (`rb_str_new(NULL, 65536)` for a `recv`).
    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        #[cfg(feature = "prof")]
        let _phase = crate::prof::enter_malloc(layout.size());
        Self::before_alloc(&layout);
        #[cfg(feature = "mimalloc")]
        unsafe {
            mimalloc::MiMalloc.alloc_zeroed(layout)
        }
        #[cfg(not(feature = "mimalloc"))]
        unsafe {
            System.alloc_zeroed(layout)
        }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        #[cfg(feature = "prof")]
        let _phase = crate::prof::enter_free(layout.size());
        if layout.size() < MALLOC_TRACK_LIMIT {
            malloc_account(-(layout.size() as isize));
        }
        #[cfg(feature = "gc-log")]
        malloc_stats::record_dealloc(layout.size());
        #[cfg(feature = "mimalloc")]
        unsafe {
            mimalloc::MiMalloc.dealloc(ptr, layout)
        }
        #[cfg(not(feature = "mimalloc"))]
        unsafe {
            System.dealloc(ptr, layout)
        }
    }
}

#[global_allocator]
pub static GLOBAL_ALLOC: RurubyAlloc = RurubyAlloc;

/// Size-class histogram of everything that passes through the global
/// allocator (`gc-log` builds only). This is the measurement the payload-
/// locality work keys off: which buffer sizes churn, and how much of the
/// traffic a small-size pool (or a wider inline representation) would
/// absorb. Counter tier — two relaxed atomic adds per alloc/dealloc,
/// printed once at exit next to the GC profile.
#[cfg(feature = "gc-log")]
pub(crate) mod malloc_stats {
    use std::sync::atomic::{AtomicUsize, Ordering};

    /// Bucket i covers sizes up to `16 << i`; the last bucket is open-ended.
    pub(crate) const BUCKETS: usize = 13; // 16B .. 32KB, then >32KB
    static ALLOC_COUNT: [AtomicUsize; BUCKETS] = [const { AtomicUsize::new(0) }; BUCKETS];
    static ALLOC_BYTES: [AtomicUsize; BUCKETS] = [const { AtomicUsize::new(0) }; BUCKETS];
    static DEALLOC_COUNT: [AtomicUsize; BUCKETS] = [const { AtomicUsize::new(0) }; BUCKETS];

    fn bucket(size: usize) -> usize {
        // 0..=16 -> 0, 17..=32 -> 1, ... 16KB+1..=32KB -> 11, larger -> 12
        let b = (usize::BITS - size.max(1).saturating_sub(1).leading_zeros()) as usize;
        b.saturating_sub(4).min(BUCKETS - 1)
    }

    pub(crate) fn record_alloc(size: usize) {
        let b = bucket(size);
        ALLOC_COUNT[b].fetch_add(1, Ordering::Relaxed);
        ALLOC_BYTES[b].fetch_add(size, Ordering::Relaxed);
        // Temporary: MONORUBY_ALLOC_TRACE=<bucket> samples call sites for a
        // size class, to attribute the histogram. Symbolizing here is not an
        // option — `Backtrace::force_capture` allocates (re-entering this
        // function) and symbolizing this binary takes long enough to look
        // like a hang. Instead walk the frame-pointer chain, which
        // `-Cforce-frame-pointers=yes` guarantees, record raw return
        // addresses, and resolve them with addr2line after the run.
        if let Some(t) = trace_bucket()
            && t == b
        {
            static N: AtomicUsize = AtomicUsize::new(0);
            if N.fetch_add(1, Ordering::Relaxed) % 20_000 == 0 {
                record_frames();
            }
        }
    }

    /// Ring of sampled call chains: `TRACE_DEPTH` return addresses each.
    const TRACE_DEPTH: usize = 6;
    const TRACE_SLOTS: usize = 64;
    static TRACE_BUF: [[AtomicUsize; TRACE_DEPTH]; TRACE_SLOTS] =
        [const { [const { AtomicUsize::new(0) }; TRACE_DEPTH] }; TRACE_SLOTS];
    static TRACE_USED: AtomicUsize = AtomicUsize::new(0);

    #[cfg(target_arch = "x86_64")]
    fn record_frames() {
        let slot = TRACE_USED.fetch_add(1, Ordering::Relaxed);
        if slot >= TRACE_SLOTS {
            return;
        }
        let mut rbp: usize;
        // SAFETY: reads the frame-pointer register; the walk below only
        // dereferences it while it stays plausible (non-null, aligned,
        // monotonically increasing), so a frameless callee truncates the
        // chain instead of faulting.
        unsafe { std::arch::asm!("mov {}, rbp", out(reg) rbp, options(nomem, nostack)) };
        for d in 0..TRACE_DEPTH {
            if rbp == 0 || rbp % 8 != 0 {
                break;
            }
            // SAFETY: `rbp` points at a saved-rbp/return-address pair in a
            // live frame of this thread's stack.
            let (next, ret) = unsafe { (*(rbp as *const usize), *((rbp + 8) as *const usize)) };
            if next <= rbp {
                break;
            }
            TRACE_BUF[slot][d].store(ret, Ordering::Relaxed);
            rbp = next;
        }
    }

    #[cfg(not(target_arch = "x86_64"))]
    fn record_frames() {}

    fn dump_traces() {
        let used = TRACE_USED.load(Ordering::Relaxed).min(TRACE_SLOTS);
        if used == 0 {
            return;
        }
        // The load base turns runtime addresses into file offsets for
        // addr2line (the binary is position-independent).
        let base = std::fs::read_to_string("/proc/self/maps")
            .ok()
            .and_then(|m| {
                m.lines()
                    .next()
                    .map(|l| l.split('-').next().unwrap_or("0").to_string())
            })
            .unwrap_or_else(|| "0".to_string());
        eprintln!("alloc-trace: {used} samples, load base 0x{base}");
        for slot in 0..used {
            let chain: Vec<String> = (0..TRACE_DEPTH)
                .map(|d| format!("{:#x}", TRACE_BUF[slot][d].load(Ordering::Relaxed)))
                .collect();
            eprintln!("  {}", chain.join(" "));
        }
    }

    /// Read `MONORUBY_ALLOC_TRACE` without allocating.
    ///
    /// This runs inside the global allocator, so it must not allocate:
    /// `std::env::var` returns a `String`, and reaching it through a
    /// `OnceLock` re-entered the initializer from the very allocation it
    /// was making and deadlocked the process on its first allocation.
    /// `getenv` hands back a borrowed C string instead.
    fn trace_bucket() -> Option<usize> {
        // 0 = not read yet, 1 = read, no bucket, 2.. = bucket + 2.
        static B: AtomicUsize = AtomicUsize::new(0);
        let cached = B.load(Ordering::Relaxed);
        if cached != 0 {
            return (cached >= 2).then(|| cached - 2);
        }
        // SAFETY: `getenv` returns a pointer into the environment block,
        // valid until the environment is mutated; it is only read here.
        let v = unsafe {
            let p = libc::getenv(c"MONORUBY_ALLOC_TRACE".as_ptr());
            if p.is_null() {
                None
            } else {
                std::ffi::CStr::from_ptr(p)
                    .to_str()
                    .ok()
                    .and_then(|s| s.parse::<usize>().ok())
            }
        };
        B.store(v.map_or(1, |b| b + 2), Ordering::Relaxed);
        v
    }

    pub(crate) fn record_dealloc(size: usize) {
        DEALLOC_COUNT[bucket(size)].fetch_add(1, Ordering::Relaxed);
    }

    pub(crate) fn dump() {
        dump_traces();
        eprintln!("global-allocator size classes (alloc / dealloc / alloc-bytes):");
        let mut label = 16usize;
        for i in 0..BUCKETS {
            let (a, d, by) = (
                ALLOC_COUNT[i].load(Ordering::Relaxed),
                DEALLOC_COUNT[i].load(Ordering::Relaxed),
                ALLOC_BYTES[i].load(Ordering::Relaxed),
            );
            if a == 0 && d == 0 {
                label <<= 1;
                continue;
            }
            if i == BUCKETS - 1 {
                eprintln!("  >{:>6}B: {:>12} / {:>12} / {:>14}", label >> 1, a, d, by);
            } else {
                eprintln!("  {:>7}B: {:>12} / {:>12} / {:>14}", label, a, d, by);
            }
            label <<= 1;
        }
    }
}

/// Allocations of at least this size are excluded from `MALLOC_AMOUNT` (and
/// from the GC trigger). They are one-shot infrastructure reservations, not
/// Ruby-object churn the GC could reclaim — chiefly monoasm's JIT memory,
/// which reserves three 256 MB pages (768 MB of mostly-untouched virtual
/// address space) at startup. Counting that reservation would peg the malloc
/// threshold near a gigabyte, so real String/Array/Hash growth would never
/// trip a collection. No legitimate single Ruby object buffer approaches this
/// size, and the cap gates `dealloc` identically, so a buffer is always
/// tracked or skipped consistently and the accounting stays balanced.
const MALLOC_TRACK_LIMIT: usize = 64 * 1024 * 1024;

/// Net live bytes handed out through the global allocator for object-scale
/// buffers (those under `MALLOC_TRACK_LIMIT`). Tracked so the GC can be
/// triggered by external-buffer growth (large Strings/Arrays/Hashes), not
/// only by GC-arena (`RValue`) pressure — a `String#<<` loop allocates almost
/// no `RValue`s yet can balloon malloc memory unboundedly.
///
/// Signed, because each thread batches its own changes (see
/// [`malloc_account`]): bytes one thread allocated but has not flushed yet
/// can be freed, and flushed, by another, so the shared sum may dip below
/// zero for a moment. Readers clamp it ([`malloc_amount`]).
pub static MALLOC_AMOUNT: AtomicIsize = AtomicIsize::new(0);

/// How far a thread's unflushed malloc delta may drift before it is added
/// to `MALLOC_AMOUNT`. A locked read-modify-write on every `malloc` and
/// `free` costs ~20 cycles apiece, and a Rails request makes ~2000 of
/// them; batching makes it one per 32 KiB of net growth or shrinkage. The
/// GC trigger is at least `MALLOC_THRESHOLD` (far larger), so it moves by
/// at most this much per thread.
const MALLOC_FLUSH: isize = 32 * 1024;

thread_local! {
    /// This thread's malloc delta not yet in `MALLOC_AMOUNT`. Const-initialized
    /// and without a destructor, so the global allocator can touch it at any
    /// point of the thread's life (including its own teardown).
    static MALLOC_DELTA: std::cell::Cell<isize> = const { std::cell::Cell::new(0) };
}

thread_local! {
    /// What this thread has moved out of `MALLOC_DELTA` into
    /// `MALLOC_AMOUNT` so far (see [`thread_malloc_net`]). Written only
    /// when a batch is flushed.
    static MALLOC_FLUSHED: std::cell::Cell<isize> = const { std::cell::Cell::new(0) };
}

/// Net tracked bytes the calling thread has allocated (and not freed)
/// through the global allocator so far. A difference of two reads is
/// exactly what the thread allocated minus what it freed in between,
/// which `MALLOC_AMOUNT` mixes with what every other thread did: the
/// sweep reads it to learn what it freed, and a test to see its own
/// allocations.
pub(crate) fn thread_malloc_net() -> isize {
    MALLOC_FLUSHED.try_with(|f| f.get()).unwrap_or(0)
        + MALLOC_DELTA.try_with(|d| d.get()).unwrap_or(0)
}

/// Record `delta` bytes of tracked malloc growth (negative: shrinkage).
/// Returns the new shared total when this call flushed a batch of growth,
/// which is the only time the GC trigger needs checking.
#[inline]
fn malloc_account(delta: isize) -> Option<usize> {
    match MALLOC_DELTA.try_with(|d| {
        let v = d.get() + delta;
        if v.abs() < MALLOC_FLUSH {
            d.set(v);
            None
        } else {
            d.set(0);
            Some(v)
        }
    }) {
        Ok(None) => None,
        Ok(Some(v)) => flush_malloc_delta(v),
        // The thread-local is gone (cannot happen for a const-initialized
        // `Cell`, but stay correct): account directly.
        Err(_) => flush_malloc_delta(delta),
    }
}

/// Count the regexp engine's C heap in `MALLOC_AMOUNT`, from the first
/// call on.
///
/// naraku allocates with libc's `malloc`, behind the global allocator's
/// back, so a compiled pattern (a few kilobytes) weighed nothing on the
/// malloc-driven GC trigger: a loop making Regexps ran a collection only
/// when the arena filled, and held hundreds of megabytes of dead patterns
/// in between (#2578). Called ahead of every compile; what naraku holds
/// at the first one (an encoding's tables, at most) is charged here.
pub(crate) fn count_regexp_heap() {
    /// naraku allocated (or, negative, freed) `delta` bytes. Runs on
    /// naraku's C stack: nothing here can panic.
    unsafe extern "C" fn hook(delta: isize) {
        if let Some(total) = malloc_account(delta) {
            request_gc_if_malloc_over(total);
        }
    }
    static ONCE: std::sync::Once = std::sync::Once::new();
    ONCE.call_once(|| {
        let held = naraku_regex::set_heap_hook(hook);
        malloc_account(held as isize);
    });
}

/// Count `delta` bytes (negative: given back) of memory that does not
/// come from the global allocator but is held by objects only a
/// collection frees, so that it weighs on the malloc-driven GC trigger:
/// the stack of a fiber (`rvalue::fiber::stack`).
pub(crate) fn count_external_memory(delta: isize) {
    if let Some(total) = malloc_account(delta) {
        request_gc_if_malloc_over(total);
    }
}

#[cold]
fn flush_malloc_delta(v: isize) -> Option<usize> {
    let _ = MALLOC_FLUSHED.try_with(|f| f.set(f.get() + v));
    let total = MALLOC_AMOUNT.fetch_add(v, Ordering::Relaxed) + v;
    (v > 0).then_some(total.max(0) as usize)
}

/// `MALLOC_AMOUNT` as a byte count, without flushing this thread's batch.
fn malloc_amount_relaxed() -> usize {
    MALLOC_AMOUNT.load(Ordering::Relaxed).max(0) as usize
}

/// Optional hard ceiling on malloc'd memory, set via the
/// `MONORUBY_MALLOC_HARD_LIMIT` environment variable (bytes, with an
/// optional K/M/G suffix, e.g. `3G`; unset/unparsable = disabled, returns
/// 0). When an allocation would push the live tracked total past the
/// limit, the process prints the requested size plus a backtrace and
/// aborts — converting a runaway allocation into a *diagnosable, named*
/// crash before the OS kills the whole machine. Motivated by the darwin
/// CI runner (7 GB RAM), whose OOM death destroys every log and artifact:
/// a polling memory watchdog can never catch a single multi-GB request in
/// time, but this check sees each allocation synchronously. The GC
/// arena's up-front reservation and monoasm's JIT pages call
/// `System.alloc` directly (or exceed `MALLOC_TRACK_LIMIT`), mirroring
/// what `MALLOC_AMOUNT` tracks, so only real buffer growth counts —
/// though a single oversized request trips the cap regardless via
/// `layout.size()`.
#[inline]
fn malloc_hard_limit() -> usize {
    // Every allocation asks: the answer, once known, is one load in the
    // caller.
    let v = MALLOC_HARD_LIMIT.load(Ordering::Relaxed);
    if v != usize::MAX {
        return v;
    }
    malloc_hard_limit_init()
}

// usize::MAX = "not initialized yet".
static MALLOC_HARD_LIMIT: AtomicUsize = AtomicUsize::new(usize::MAX);

#[cold]
#[inline(never)]
fn malloc_hard_limit_init() -> usize {
    // Initialization reads the environment, which itself allocates;
    // IN_INIT makes those nested allocations skip the cap instead of
    // recursing unboundedly (and OnceLock::get_or_init would deadlock on
    // such reentrancy).
    static IN_INIT: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
    if IN_INIT.swap(true, Ordering::Relaxed) {
        // Nested allocation during init (or a racing thread): treat as
        // unlimited for this one call; LIMIT is stored momentarily.
        return 0;
    }
    let parsed = std::env::var("MONORUBY_MALLOC_HARD_LIMIT")
        .ok()
        .and_then(|s| parse_byte_size(s.trim()))
        .unwrap_or(0);
    MALLOC_HARD_LIMIT.store(parsed, Ordering::Relaxed);
    parsed
}

/// Would a single allocation of `size` bytes trip the
/// `MONORUBY_MALLOC_HARD_LIMIT` guard?
///
/// The guard *aborts* rather than returning null, so code that means to
/// answer an over-large request with `NoMemoryError` rather than a crash
/// — `String.new(capacity:)` — has to ask before it allocates; a
/// `try_reserve` never gets to report the failure. Always false when no
/// limit is set, which is every build outside CI, and there an
/// unsatisfiable request fails in the allocator as usual.
///
/// Approximate in one direction: `size` is what the caller asked for,
/// while a growing collection may round it up. A request that clears
/// this check and still trips the cap aborts as before — which is the
/// guard working, since by then the process really is near the ceiling.
pub(crate) fn would_exceed_malloc_hard_limit(size: usize) -> bool {
    let limit = malloc_hard_limit();
    limit != 0 && malloc_amount_relaxed().saturating_add(size) > limit
}

/// May a buffer of `bytes` bytes be asked of the allocator at all?
///
/// The pre-check of every place that answers an over-large request with
/// `NoMemoryError` instead of an abort (an Array or String built at a
/// size, `pack` padding, `Random.bytes`, `String.new(capacity:)`); the
/// caller still does its own `try_reserve` after it. Two refusals come
/// first, because the allocator cannot report either:
///
/// - Past the `MONORUBY_MALLOC_HARD_LIMIT` cap, which aborts rather than
///   failing ([`would_exceed_malloc_hard_limit`]).
/// - Larger than the machine's physical memory. The buffer is about to
///   be filled, and one that size never can be. macOS hands out such a
///   reservation lazily — `try_reserve` of 8 TiB succeeds — and the fill
///   then eats memory until the kernel kills processes
///   (`[].send(:__init_fill, 1 << 40, nil)`, `[0].pack("x#{2**40}")`);
///   Linux's overcommit heuristic already refuses it up front, so this
///   is what makes macOS answer the way Linux does.
pub(crate) fn may_allocate(bytes: usize) -> bool {
    bytes <= physical_memory() && !would_exceed_malloc_hard_limit(bytes)
}

/// `"123"`, `"512K"`, `"64M"`, `"3G"` → bytes. Anything else → None.
fn parse_byte_size(s: &str) -> Option<usize> {
    let (num, mult) = match s.as_bytes().last()? {
        b'k' | b'K' => (&s[..s.len() - 1], 1usize << 10),
        b'm' | b'M' => (&s[..s.len() - 1], 1 << 20),
        b'g' | b'G' => (&s[..s.len() - 1], 1 << 30),
        _ => (s, 1),
    };
    num.parse::<usize>().ok()?.checked_mul(mult)
}

#[cfg(test)]
mod malloc_limit_tests {
    use super::parse_byte_size;

    #[test]
    fn parses_plain_and_suffixed_sizes() {
        assert_eq!(parse_byte_size("123"), Some(123));
        assert_eq!(parse_byte_size("512K"), Some(512 << 10));
        assert_eq!(parse_byte_size("512k"), Some(512 << 10));
        assert_eq!(parse_byte_size("64M"), Some(64 << 20));
        assert_eq!(parse_byte_size("64m"), Some(64 << 20));
        assert_eq!(parse_byte_size("3G"), Some(3usize << 30));
        assert_eq!(parse_byte_size("3g"), Some(3usize << 30));
    }

    #[test]
    fn rejects_garbage_and_overflow() {
        assert_eq!(parse_byte_size(""), None);
        assert_eq!(parse_byte_size("abc"), None);
        assert_eq!(parse_byte_size("G"), None);
        assert_eq!(parse_byte_size("12x"), None);
        // numeric part parses, multiplication overflows
        assert_eq!(parse_byte_size("99999999999999999G"), None);
    }
}

/// Set for the duration of the hard-limit crash report, so the report's
/// own allocations (eprintln formatting, backtrace capture) bypass the
/// cap instead of re-tripping it and aborting mid-report.
static MALLOC_ABORTING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

#[cold]
#[coverage(off)] // crash handler: aborts the process, uncoverable in-test
fn malloc_hard_limit_abort(size: usize, projected: usize, limit: usize) -> ! {
    MALLOC_ABORTING.store(true, Ordering::SeqCst);
    eprintln!(
        "monoruby: MONORUBY_MALLOC_HARD_LIMIT exceeded: \
         requested {size} B (live tracked total would be {projected} B, limit {limit} B) — aborting"
    );
    eprintln!("{}", std::backtrace::Backtrace::force_capture());
    std::process::abort();
}

/// `MALLOC_AMOUNT` ceiling above which a GC is requested. Recomputed after
/// each GC from the post-collection live amount (see `Allocator::gc`).
static MALLOC_GC_THRESHOLD: AtomicUsize = AtomicUsize::new(MALLOC_THRESHOLD);

/// Mirror of `Allocator::gc_enabled`, readable from the global allocator
/// without touching the (non-reentrant) thread-local `Allocator`. When GC is
/// disabled (`--no-gc`), `gc()` voids the request instead of collecting;
/// skipping the request here just avoids even that no-op poll.
static GC_ENABLED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(true);

/// Keep `GC_ENABLED` in step with `Allocator::gc_enabled` (see `Globals::gc_enable`).
pub(crate) fn set_gc_enabled(enabled: bool) {
    GC_ENABLED.store(enabled, Ordering::Relaxed);
}

/// Set by `GC.start` so the next safepoint collection is a Major
/// (full) one — running a collection inline from a builtin is
/// unsafe, so `GC.start` asks for one at the next poll via
/// [`request_gc`]. Per interpreter like the allocator itself: each
/// test thread runs its own interpreter, and a process-global flag
/// let one thread's `GC.start` turn another thread's next
/// collection into a Major (observable through
/// `GC.stat(:major_gc_count)` — deterministic under `gc-stress`).
use crate::vm::GC_FORCE_MAJOR;

/// Live bytes in tracked `malloc` buffers (`GC.stat`'s
/// `malloc_increase_bytes`).
pub(crate) fn malloc_amount() -> usize {
    // Fold in this thread's pending batch first, so a thread reading the
    // amount around its own allocations sees them exactly.
    if let Ok(v) = MALLOC_DELTA.try_with(|d| d.replace(0)) {
        let _ = MALLOC_FLUSHED.try_with(|f| f.set(f.get() + v));
        MALLOC_AMOUNT.fetch_add(v, Ordering::Relaxed);
    }
    malloc_amount_relaxed()
}

/// The `malloc_amount` ceiling that triggers the next collection
/// (`GC.stat`'s `malloc_increase_bytes_limit`).
pub(crate) fn malloc_gc_threshold() -> usize {
    MALLOC_GC_THRESHOLD.load(Ordering::Relaxed)
}

/// Request a garbage collection at the next VM safepoint (`GC.start`).
///
/// Only arms the poll word's GC lane (and, when `force_major`, records
/// that the pending collection must be Major); the actual collection runs
/// from the safepoint poll where live registers are spilled, so this is
/// safe to call from inside a builtin.
pub(crate) fn request_gc(force_major: bool) {
    if force_major {
        GC_FORCE_MAJOR.with(|f| f.set(true));
    }
    ALLOC.with(|alloc| alloc.borrow_mut().explicit_request = true);
    crate::poll_flag::set_gc();
}

/// Whether `cell` is garbage the collector has found but not reclaimed
/// yet: it sits on a page still waiting for its lazy sweep and was not
/// marked. Nothing can reach such a cell except a table that does not
/// trace its entries (the fstring table), which must not hand it out
/// again — the sweep is about to free it. Reads the page header behind
/// the cell, so it needs no borrow of the allocator.
pub(crate) fn is_unswept_garbage<T: GCBox>(cell: &T) -> bool {
    let ptr = cell as *const T;
    let page = (ptr as usize & !(ALLOC_SIZE - 1)) as *const Page<T>;
    // SAFETY: every `T` lives in a page of the arena, which starts at an
    // `ALLOC_SIZE` boundary, and the page header fields are only read.
    unsafe {
        if !(*page).sweep_pending {
            return false;
        }
        let index = (*page).get_index(ptr);
        (*page).mark_bits[index / 64] & (1 << (index % 64)) == 0
    }
}

/// The `MALLOC_AMOUNT` at which the next collection is requested, when
/// `live` bytes of it are known (or, while a sweep is pending, assumed)
/// to be live and the last collection left `cells` cells alive: half as
/// much again as what a collection can free, at least
/// [`MALLOC_HEADROOM_PER_CELL`] for each live cell, and at least
/// `MALLOC_THRESHOLD` more.
///
/// What a collection can free leaves out the interpreter's own records
/// of the code it loaded ([`metadata_amount`]), which are most of `live`
/// on an application: 64% on railsbench, where counting them gave 90 MB
/// of headroom to an object heap of 60 MB (#3293).
fn malloc_trigger(live: usize, cells: usize) -> usize {
    malloc_trigger_with(live, metadata_amount(), cells)
}

/// [`malloc_trigger`] for `metadata` bytes of `live` that no collection
/// frees.
fn malloc_trigger_with(live: usize, metadata: usize, cells: usize) -> usize {
    let headroom = (live.saturating_sub(metadata) / 2)
        .max(cells.saturating_mul(MALLOC_HEADROOM_PER_CELL))
        .max(MALLOC_THRESHOLD);
    live.saturating_add(headroom)
}

/// Bytes of `MALLOC_AMOUNT` that describe loaded code rather than
/// objects: what parsing and compiling to bytecode left allocated (the
/// source text, `ISeqInfo`, bytecode, call sites, literals' tables).
/// Process-wide like `MALLOC_AMOUNT` itself. Signed, because a scope can
/// end having freed more than it allocated: a compile drops the syntax
/// tree its parse was counted for.
static METADATA_AMOUNT: AtomicIsize = AtomicIsize::new(0);

thread_local! {
    /// How many [`MetadataScope`]s are open on this thread, and
    /// [`thread_malloc_net`] when the outermost one opened.
    /// Const-initialized and without a destructor.
    static METADATA_SCOPE: std::cell::Cell<(u32, isize)> =
        const { std::cell::Cell::new((0, 0)) };
}

#[cfg(test)]
thread_local! {
    /// What this thread has added to `METADATA_AMOUNT`, which the other
    /// tests of the process move too.
    static METADATA_BY_THREAD: std::cell::Cell<isize> = const { std::cell::Cell::new(0) };
}

/// What the calling thread has counted as metadata so far.
#[cfg(test)]
pub(crate) fn thread_metadata_net() -> isize {
    METADATA_BY_THREAD.with(|n| n.get())
}

/// The bytes counted as metadata so far ([`MetadataScope`]).
pub(crate) fn metadata_amount() -> usize {
    METADATA_AMOUNT.load(Ordering::Relaxed).max(0) as usize
}

/// Count `bytes` more (or, negative, fewer) as metadata.
pub(crate) fn add_metadata(bytes: isize) {
    METADATA_AMOUNT.fetch_add(bytes, Ordering::Relaxed);
    #[cfg(test)]
    let _ = METADATA_BY_THREAD.try_with(|n| n.set(n.get() + bytes));
}

/// While one is alive on a thread, what the thread allocates and does
/// not free is metadata ([`metadata_amount`]): the parser and the
/// bytecode compiler open one. Scopes nest; only the outermost has a
/// figure, and it is counted when that scope closes.
///
/// The figure is net over the scope, so the compiler's working memory,
/// freed before the scope ends, is not in it. Two scopes can share a
/// structure the same way: a parse is counted for its syntax tree, and
/// the compile that drops the tree counts that much less.
///
/// A parse does not count its own figure. Its tree may never be
/// compiled (a syntax check, an error on the way), and it frees buffers
/// it was handed when it fails; [`MetadataScope::into_net`] hands the
/// figure to the parse result instead, and the compile entry points
/// count it with their own ([`add_metadata`]).
pub(crate) struct MetadataScope(());

impl MetadataScope {
    pub(crate) fn new() -> Self {
        let _ = METADATA_SCOPE.try_with(|scope| {
            let (depth, start) = scope.get();
            if depth == 0 {
                scope.set((1, thread_malloc_net()));
            } else {
                scope.set((depth + 1, start));
            }
        });
        MetadataScope(())
    }

    /// Close the scope and return its figure for the caller to count,
    /// or to drop. `None` inside another scope, which has the figure.
    pub(crate) fn into_net(self) -> Option<isize> {
        let net = Self::close();
        std::mem::forget(self);
        net
    }

    /// Leave the scope: the net bytes of the outermost one.
    fn close() -> Option<isize> {
        METADATA_SCOPE
            .try_with(|scope| {
                let (depth, start) = scope.get();
                scope.set((depth.saturating_sub(1), start));
                (depth == 1).then(|| thread_malloc_net() - start)
            })
            .ok()
            .flatten()
    }
}

impl Drop for MetadataScope {
    fn drop(&mut self) {
        if let Some(net) = Self::close() {
            add_metadata(net);
        }
    }
}

/// A line for `MONORUBY_STORE_STATS`: what the malloc trigger goes by.
pub(crate) fn malloc_trigger_report() -> String {
    let mb = |bytes: usize| bytes as f64 / (1 << 20) as f64;
    format!(
        "malloc trigger: {:.2} MB live, {:.2} MB of it counted as metadata, next collection at {:.2} MB\n",
        mb(malloc_amount()),
        mb(metadata_amount()),
        mb(malloc_gc_threshold()),
    )
}

/// What a buffer of `bytes` weighs in `MALLOC_AMOUNT`: nothing from
/// `MALLOC_TRACK_LIMIT` up.
pub(crate) fn tracked_bytes(bytes: usize) -> usize {
    if bytes < MALLOC_TRACK_LIMIT { bytes } else { 0 }
}

/// Request a GC at the next VM safepoint when live malloc has crossed the
/// threshold. Cheap and allocation-free (just a flag store), so it is safe
/// to call from inside the global allocator.
///
/// The requested collection is left minor-eligible (it is not forced to be a
/// major): the buffers behind transient String/Array growth die young, so a
/// minor GC reclaims them, while genuinely old-generation garbage is still
/// caught by the existing major triggers (old-gen growth and
/// `MAX_MINORS_PER_MAJOR`). Forcing a major on every malloc trigger instead
/// made full-heap marking dominate any workload with a large stable old
/// generation, for no memory benefit over minor collection here.
#[inline]
fn request_gc_if_malloc_over(total: usize) {
    if total < MALLOC_GC_THRESHOLD.load(Ordering::Relaxed) {
        return;
    }
    if !GC_ENABLED.load(Ordering::Relaxed) {
        return;
    }
    // Idempotent lane set: staying over threshold across many mallocs
    // re-arms the same request, never anything unbounded. Racing the async
    // signal handler is harmless too — the lanes are separate bytes.
    crate::poll_flag::set_gc();
}

/// The interpreter's heap, one per [`crate::vm::Vm`].
pub(crate) use crate::vm::ALLOC;

const SIZE: usize = 64;
const GCBOX_SIZE: usize = std::mem::size_of::<RValue>();
const PAGE_LEN: usize = 64 * SIZE;
const DATA_LEN: usize = 64 * (SIZE - 1);
const THRESHOLD: usize = 64 * (SIZE - 2);

/// Floor for the allocation budget between collections: pages filling to
/// `THRESHOLD` before the arena requests a collection (32 pages ≈ 127K
/// `RValue`s, 8 MB of cells). Small heaps use exactly this; see
/// [`GC_HEAP_FRACTION`].
///
/// Was 8 (the old `>= 8` poll band). Every minor collection re-scans the
/// whole root set — every ISeq's literals, every class — so on a program
/// that has loaded a Rails-sized amount of code the fixed cost per
/// collection dwarfs the young generation it reclaims: erubi ran 7.3
/// collections per iteration, activerecord 3.8, on a 6 MB heap. Raising
/// the floor to 32 measured graphql -8%, activerecord -6.5%, rack -2%
/// (yjit-bench, x86-64, single runs on a machine that drifts ±10%; erubi
/// did not move in a 3-round rerun) for +3..10 MB RSS, still below
/// CRuby's on the same programs
/// (see doc/yjit_bench_slow_investigation_2026-09.md §8).
const PAGES_PER_GC_TRIGGER: u32 = 32;

/// Above `PAGES_PER_GC_TRIGGER * GC_HEAP_FRACTION` pages in service, the
/// budget instead scales with the heap: a collection is requested once
/// `1/GC_HEAP_FRACTION` of the pages in service have filled since the last
/// one.
///
/// What a collection costs is set by how much is *live* — the root scan,
/// the remembered-set scan and the bitmap walk are all proportional to it
/// — while a fixed budget amortises that over a constant amount of
/// allocation, so a program whose live set keeps growing pays
/// O(live × total allocation). Tying the budget to the heap keeps the
/// ratio of collector work to mutator work bounded instead.
///
/// The cost is floating garbage: up to a `1/GC_HEAP_FRACTION` of the heap
/// is retained longer than it needs to be, which is what the constant
/// trades. 1/16 measured as the knee on a large-heap workload (plb2
/// bedcov: 202 → 83 minor GCs, GC time −32%, RSS +23% and still below
/// CRuby's on the same program); a smaller divisor buys less and less time
/// for steeply more memory.
const GC_HEAP_FRACTION: u32 = 16;
pub(crate) const ALLOC_SIZE: usize = PAGE_LEN * GCBOX_SIZE; // 2^18 = 256kb
const MALLOC_THRESHOLD: usize = 256 * 1024;

/// The least the malloc trigger leaves between two collections, in
/// bytes for each cell the last one left alive.
///
/// Half of the live buffers is room in proportion to the *bytes* that
/// are live. A heap of many small objects has few of those for what a
/// collection costs, which is the marking of its cells: splay keeps
/// 1.03 million objects alive that own 41 MB (its leaves are Arrays of
/// ten elements and Strings of 35 bytes), allocates 16 MB of buffers in
/// an iteration, and was collected after every 20 MB, with half of its
/// object heap free each time (#3369). With this floor the room is 41 MB
/// there; together with `major_is_cheap` its 80 iterations take 39
/// collections for 64, and 4.4 s for 6.3 s, at the same RSS (260 MiB).
///
/// The floor binds where a live object owns less than twice this in
/// buffers. Of the 18 benchmarks it was measured on that is splay alone
/// (erubi's objects own 1.2 KB each): the others ran the same number of
/// collections. 64 bytes took splay to 30 collections and 338 MiB.
const MALLOC_HEADROOM_PER_CELL: usize = 40;
/// Pages the object arena reserves: 64 GiB of address space, about
/// 1.07 billion objects. Only the pages handed out are ever touched, so a
/// large reservation costs address space and nothing else
/// (`reserve_arena`). Where the system refuses that much, `Allocator::new`
/// halves the request down to `MIN_ARENA_PAGES`.
///
/// It was 8192 pages (2 GiB, about 33.5 million objects) until #2067: a
/// program that keeps more objects alive than that is unusual but
/// legitimate (CRuby holds 40 million empty Arrays in 1.6 GB), and it
/// segfaulted on the page past the reservation.
const MAX_PAGES: usize = 1 << 18;
/// The smallest arena `Allocator::new` settles for before giving up.
const MIN_ARENA_PAGES: usize = 1 << 10;

/// Byte offset of the cell array inside a page, and the cell stride, so the
/// JIT's inline bump fast path can compute a cell address as
/// `current_page + PAGE_DATA_OFFSET + used_in_current * CELL_SIZE` — the
/// same address `Page::get_cell` returns.
pub(crate) const PAGE_DATA_OFFSET: usize = std::mem::offset_of!(Page<RValue>, data);
pub(crate) const CELL_SIZE: usize = GCBOX_SIZE;
/// The inline path scales the bump index with a shift.
const _: () = assert!(CELL_SIZE.is_power_of_two());
pub(crate) const CELL_SIZE_SHIFT: u32 = CELL_SIZE.trailing_zeros();

/// Bump index at which the inline fast path must hand back to
/// `Allocator::alloc`: at `THRESHOLD` the runtime sets the GC alloc flag and
/// at `DATA_LEN` it starts a new page, neither of which is worth inlining
/// (together they are 64 of every 4032 allocations). Anything below this is
/// a plain bump.
pub(crate) const BUMP_INLINE_LIMIT: usize = THRESHOLD;

/// Hard cap on the number of minor (young-generation) collections between
/// two major (full-heap) collections. This is only a safety bound — to
/// rebuild the remembered set and bound floating old garbage even if the
/// adaptive trigger (`old_major_threshold`) never fires. The usual major
/// trigger is old-generation growth; see `decide_gc_kind`.
const MAX_MINORS_PER_MAJOR: usize = 64;

/// Adaptive major-GC trigger: a major GC is forced once the old generation
/// has grown to this multiple of its size right after the previous major.
/// Mirrors CRuby's `old_objects_limit` (RGENGC_OLD_OBJECT_LIMIT_FACTOR).
/// A stable old generation (e.g. a long-lived data structure) then majors
/// rarely — preserving the generational win — while a workload that keeps
/// promoting short-lived "floating" garbage majors often, reclaiming it
/// and keeping RSS down. See `doc/gc.md`.
const OLD_GROWTH_FACTOR: usize = 2;

/// Floor for the adaptive trigger: never force a major purely on old-gen
/// growth until the old generation reaches this many objects (~a handful
/// of pages). Below this, full-heap marking is cheap, so majoring eagerly
/// would only add overhead.
const OLD_OBJECT_FLOOR: usize = 16384;

/// One major collection may raise the adaptive trigger to at most this
/// multiple of what it was. A major that finds the old generation larger
/// than the trigger it has just crossed has found it more than doubled
/// since the major before, and one count cannot tell growth from a peak:
/// objects that lived through a few collections, were promoted, and are
/// about to die. Doubling from a peak leaves room for that many dead
/// old objects again (lobsters: a trigger of 627,428 over 118,817 live
/// old objects, and no major for the rest of the run, #3313). Capped, the
/// next major comes sooner and counts again; growth that is real costs
/// that one collection and is back to doubling after it.
const OLD_THRESHOLD_GROWTH_CAP: usize = 2;

/// The least room the capped trigger leaves above the old generation:
/// a quarter of it. Without it a count far above the previous trigger
/// would make the very next collection a major as well.
const OLD_MIN_HEADROOM_DIVISOR: usize = 4;

/// The adaptive major trigger for an old generation of `old` objects that
/// a major collection has just counted, `previous` being the trigger
/// before it. See [`OLD_GROWTH_FACTOR`], [`OLD_THRESHOLD_GROWTH_CAP`].
fn old_major_threshold_after(old: usize, previous: usize) -> usize {
    (old * OLD_GROWTH_FACTOR)
        .min(previous.saturating_mul(OLD_THRESHOLD_GROWTH_CAP))
        .max(old + old / OLD_MIN_HEADROOM_DIVISOR)
        .max(OLD_OBJECT_FLOOR)
}

/// A minor collection that leaves this much more alive than the last
/// major did is followed by a major at once: half as much again
/// (`1/LIVE_GROWTH_DIVISOR`), and at least `LIVE_GROWTH_MIN_CELLS`.
///
/// What a minor leaves alive is what is live plus what only a major can
/// tell is dead: old objects nothing refers to any more, and the young
/// objects those still point at (which a minor must keep, and which age
/// and are promoted in their turn). `old_major_threshold` alone waits
/// for the old generation to double, and by then:
///
/// - splay (#3342), whose tree of a million objects is promoted whole and
///   then replaced node by node, had minors keeping 3.97 million cells
///   for 1.02 million live ones, and a heap of 1,071 pages (peak RSS
///   455 MiB; 260 MiB with this rule, and 53.8% of the run in the
///   collector instead of 59.0%).
/// - hexapdf (#3343), which builds a document of 430,000 objects per
///   iteration and drops it, held two to three documents (858,000 dead
///   old objects at most, 423,000 with this rule; peak RSS 298 MiB to
///   244 MiB).
///
/// The major runs right behind the minor that saw the growth
/// (`follow_up_major`), not at the next trigger: hexapdf loads a
/// document within two or three collections, and a major that came one
/// collection later found the new document already spread over the
/// free cells of the dead one's pages, so no page emptied, the heap
/// stayed at twice its live cells and every lazy sweep walked twice the
/// free cells (sweep time 480 ms to 970 ms).
///
/// The floor is one allocation budget of cells (`PAGES_PER_GC_TRIGGER`
/// pages): a small heap grows by more than half between two collections
/// as a matter of course, and a major for each would be most of its
/// collections. Half as much again is the measured middle: a quarter
/// took splay's RSS 25 MiB further down for 13% more collector time
/// there and 10% more on hexapdf; as much again did nothing for hexapdf
/// (peak 303 MiB).
const LIVE_GROWTH_DIVISOR: usize = 2;
const LIVE_GROWTH_MIN_CELLS: usize = PAGES_PER_GC_TRIGGER as usize * DATA_LEN;

/// Whether a minor collection that left `live` cells alive should be
/// followed by a major, `after_major` being what the last major left
/// (0 before the first one). See [`LIVE_GROWTH_DIVISOR`].
fn live_growth_calls_for_major(live: usize, after_major: usize) -> bool {
    let room = (after_major / LIVE_GROWTH_DIVISOR).max(LIVE_GROWTH_MIN_CELLS);
    live >= after_major.saturating_add(room)
}

/// A collection is a major rather than a minor while a major costs
/// little more and frees what a minor cannot: while the old generation
/// is at most one `CHEAP_MAJOR_DIVISOR`th of the young survivors
/// ([`major_is_cheap`]), and the last major found at least one
/// `PAYING_MAJOR_DIVISOR`th of the old generation dead
/// ([`major_paid`]).
///
/// A minor takes the old generation for alive, and with it whatever its
/// dead objects refer to. Where objects die at any age, as the nodes of
/// splay's tree do, most of what is promoted is dead soon after (the
/// majors there find 41–45% of the old generation dead, one after the
/// other), and the minors in between keep it and its buffers: with
/// every collection a major splay's heap was 404 pages for 534 (#3370).
/// The first condition bounds what that costs: a major marks the old
/// generation on top of what the minor would have marked, a quarter
/// more at most.
///
/// The second is what keeps it to the programs it helps. Without it
/// string_malloc_pressure ran 147 majors for 3 and ruby-lsp 24 for none
/// (10–20% more collector time), and both freed nothing by them: their
/// old generation is what was loaded at start, and does not die. It is
/// measured by every major, whatever asked for it, and is off until one
/// has found the garbage. On the 18 benchmarks the two conditions
/// changed splay (46 minors and 18 majors to 7 and 32; RSS 303 MiB to
/// 260 MiB next to `MALLOC_HEADROOM_PER_CELL` alone) and added four
/// majors to hexapdf's 22 and one to string_malloc_pressure's 3.
const CHEAP_MAJOR_DIVISOR: usize = 4;
const PAYING_MAJOR_DIVISOR: usize = 4;

/// Whether marking `old` old cells on top of the young ones is little
/// more work, `live` being the cells the last collection left alive
/// (the old ones among them). See [`CHEAP_MAJOR_DIVISOR`].
fn major_is_cheap(old: usize, live: usize) -> bool {
    live != 0 && old <= live.saturating_sub(old) / CHEAP_MAJOR_DIVISOR
}

/// Whether a major that met `old_before` old cells and found `dead` of
/// them dead freed enough for the next collection to be a major too.
/// One that met none has shown nothing. See [`CHEAP_MAJOR_DIVISOR`].
fn major_paid(old_before: usize, dead: usize) -> bool {
    old_before != 0 && dead >= old_before.div_ceil(PAYING_MAJOR_DIVISOR)
}

/// How many salvaged (all-dead) pages stay resident for reuse before the
/// rest are handed back to the OS: `1/FREE_PAGE_RESERVE_FRACTION` of the
/// pages in service, never fewer than `FREE_PAGE_RESERVE_MIN`, and never
/// less than one collection's allocation budget (`gc_trigger_pages`).
///
/// A page that empties out used to sit on `free_pages` forever, so a
/// workload's *peak* heap stayed resident: lee's collector needed 22
/// pages for its live set while the arena kept ~115 touched (30 MB RSS
/// for 5.5 MB of objects). The reserve has to cover the growth between
/// two collections, otherwise the mutator re-faults the pages it just
/// released: what it allocates between collections is exactly
/// `gc_trigger_pages`, so that is the floor. The fraction alone was only
/// equal to it while the budget was `1/GC_HEAP_FRACTION` of the pages in
/// service — once `PAGES_PER_GC_TRIGGER` became the binding term (a heap
/// whose live set is small next to its allocation rate), the reserve fell
/// to `FREE_PAGE_RESERVE_MIN` while the budget stayed at 32 pages, and
/// every cycle handed back ~30 pages only to fault them in again. On a
/// 20M-`Object.new` loop that was 282K page faults and 794 ms; with the
/// budget as the floor, 5.4K faults and 456 ms.
///
/// The floor is bounded by the budget, not by the peak heap, so the
/// original problem does not come back: a program keeps at most one
/// collection's worth of pages resident (8 MB at
/// `PAGES_PER_GC_TRIGGER`), and only if it actually salvaged that many.
const FREE_PAGE_RESERVE_FRACTION: usize = 8;
const FREE_PAGE_RESERVE_MIN: usize = 2;

/// How many queue entries ahead of the one being scanned
/// `drain_mark_queue` prefetches. Marking is bound by the cache miss on
/// each object's header; the queue makes the addresses of the next
/// objects known well before they are read, so the misses overlap.
/// Eight entries is a few hundred nanoseconds of lead at the observed
/// 30 ns per object, enough to hide a DRAM access without evicting
/// what is still in use.
const MARK_PREFETCH_DISTANCE: usize = 8;

/// Hint the CPU to fetch the cache line at `p` (no-op where there is no
/// such instruction). Reading nothing, it is safe on any address.
#[inline(always)]
#[coverage(off)] // per-arch arms: only the host's runs, uncoverable together
fn prefetch_read(p: *const u8) {
    #[cfg(target_arch = "x86_64")]
    // SAFETY: a prefetch never faults, whatever the address.
    unsafe {
        core::arch::x86_64::_mm_prefetch::<{ core::arch::x86_64::_MM_HINT_T0 }>(p as *const i8)
    };
    #[cfg(target_arch = "aarch64")]
    // SAFETY: `prfm` never faults, whatever the address.
    unsafe {
        core::arch::asm!("prfm pldl1keep, [{0}]", in(reg) p, options(nostack, preserves_flags))
    };
    #[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
    let _ = p;
}

/// Number of collections an object must survive before it is promoted to
/// the old generation. Aging (rather than promoting on first survival)
/// avoids promoting short-lived objects that merely happened to be live
/// at a collection, which would otherwise accumulate as floating garbage
/// in the old generation until the next major GC. See
/// `doc/gc.md`.
///
/// CRuby's is 3, but a minor collection there waits for the heap's free
/// slots to run out; here one comes every `gc_trigger_pages` fresh pages
/// or on malloc pressure, so three of them span far fewer allocations.
/// At 3, 84% of what lee promoted and nearly all of what
/// string_malloc_pressure promoted died old; at 5 almost none does (GC
/// time of lee 17.1% -> 12.8% of the run). The price is two more marks
/// of each object that does grow old (hexapdf: 24.0% -> 25.9%), and 6
/// buys nothing more on the benchmarks measured (#3313).
pub(crate) const RGENGC_OLD_AGE: u8 = 5;

/// The layout of the heap, for `GC::INTERNAL_CONSTANTS`.
pub(crate) struct HeapLayout {
    /// Bytes of a cell before the object's own data: flags and the
    /// instance variable table.
    pub header_size: usize,
    /// Cells in a page.
    pub page_slots: usize,
    /// Bytes of a page's mark bitmap.
    pub page_bitmap_size: usize,
    /// Bytes of a page.
    pub page_size: usize,
    /// Collections an object survives before it is old.
    pub old_age: u8,
}

pub(crate) fn heap_layout() -> HeapLayout {
    HeapLayout {
        header_size: std::mem::offset_of!(RValue, kind),
        page_slots: DATA_LEN,
        page_bitmap_size: std::mem::size_of::<[u64; SIZE - 1]>(),
        page_size: ALLOC_SIZE,
        old_age: RGENGC_OLD_AGE,
    }
}

pub trait GC<T: GCBox> {
    fn mark(&self, alloc: &mut Allocator<T>);
}

pub trait GCRoot<T: GCBox>: GC<T> {
    #[cfg(feature = "gc-debug")]
    fn startup_flag(&self) -> bool;

    ///
    /// Break the weak references whose referent did not survive.
    ///
    /// Called once per collection, after the mark has drained and
    /// before anything is reclaimed — the only window in which a mark
    /// bit both means "live this cycle" and still describes a cell that
    /// exists. The default does nothing, for heaps with no weak
    /// references.
    ///
    /// It may also decide that some unreached objects live through this
    /// collection after all (objects with a finalizer still to run): it
    /// marks them and calls [`Allocator::scan_resurrected`].
    ///
    fn clear_weak_refs(&self, _alloc: &mut Allocator<T>) {}
}

pub trait GCBox: PartialEq {
    ///
    /// Drop what a dead cell holds, for the sweep; answers whether the
    /// cell held an object (`false`: it was on the free list already,
    /// and nothing is done).
    ///
    /// The header is left for the caller to overwrite: the sweep links
    /// the cell into the free list, which is the one store it takes to
    /// make the cell read as free. Called once per dead cell of every
    /// collection, so the common case — a cell that owns no memory
    /// outside itself — has to be a few inlined instructions.
    ///
    fn release(&mut self) -> bool;

    /// Whether this cell holds an object rather than sitting on the
    /// free list. A free cell's header is a `next` pointer, so the two
    /// are told apart by the header alone — no mark bit, which is only
    /// meaningful during a collection.
    fn is_alive(&self) -> bool;

    fn next(&self) -> Option<std::ptr::NonNull<Self>>;

    fn set_next_none(&mut self);

    fn set_next(&mut self, next: *mut Self);

    fn new_invalid() -> Self;

    ///
    /// Abort with forensics if `self` is a dead cell. Called on every
    /// object the mark phase takes off its queue, before its children
    /// are scanned: a dead cell reached from a live one is a missed write
    /// barrier or a stale root. The default does nothing (for cell types
    /// without a liveness flag).
    ///
    #[coverage(off)] // the no-op default: every cell type here overrides it
    fn check_live(&self, _alloc: &mut Allocator<Self>)
    where
        Self: Sized,
    {
    }

    ///
    /// Mark the objects directly referenced by `self` (its children),
    /// *without* marking `self` itself. Used to scan remembered-set
    /// entries during a minor GC, where `self` is an old object that is
    /// already (seed-)marked but whose young children must still be
    /// reached. See `doc/gc.md`.
    ///
    fn mark_children(&self, alloc: &mut Allocator<Self>)
    where
        Self: Sized;

    ///
    /// Whether this object may be promoted to the old generation when it
    /// survives a collection. Only objects that are provably safe to
    /// skip in a minor GC should return `true` — currently those with no
    /// outgoing references at promotion time. See
    /// `doc/gc.md`.
    ///
    fn is_promotable(&self) -> bool;

    ///
    /// Set this object's old-generation header flag. Called from
    /// `drain_mark_queue` through the raw queue pointer, before any
    /// `&self` to the object exists for the scan of its children, so the
    /// `&mut` is sound. See `doc/gc.md`.
    ///
    fn promote_to_old(&mut self);

    ///
    /// Increment this object's survival age and return whether it has now
    /// reached `RGENGC_OLD_AGE` and should be promoted. Called from
    /// `drain_mark_queue` under the same aliasing discipline as
    /// `promote_to_old`.
    ///
    fn age_and_check_promote(&mut self) -> bool;

    ///
    /// Mark this object as old-but-not-remembered ("barrier armed"): a
    /// young store to it must take the barrier slow path. Used at
    /// promotion (no young children) and when dropping it from the
    /// remembered set.
    ///
    fn arm_barrier(&mut self);

    ///
    /// Mark this object as recorded in the remembered set (clears the
    /// WB_ARMED flag; an old object with WB_ARMED clear *is*
    /// "remembered" — there is no separate bit). Used when it is added
    /// to the set.
    ///
    fn enter_remembered(&mut self);

    ///
    /// Whether this object currently references any *young* (non-old) heap
    /// object. Used at promotion time (`remember-on-promote`): a freshly
    /// promoted object that still points into the young generation must be
    /// added to the remembered set, because those old→young edges predate
    /// the write barrier. See `doc/gc.md`.
    ///
    fn young_child_exists(&self, alloc: &Allocator<Self>) -> bool
    where
        Self: Sized;
}

///
/// Kind of a garbage collection cycle.
///
/// - `Major`: a full-heap collection. Both bitmaps are cleared, every
///   object (old and young) is re-marked from the roots, and the whole
///   heap is swept.
/// - `Minor`: a young-generation collection. `mark_bits` is seeded from
///   `old_bits` so old-generation objects start out "already marked" —
///   they are neither swept nor re-traversed; young objects reachable
///   only from old ones are reached via the remembered set.
///
/// Promotion is not enabled yet (no object carries the `OLD` flag), so
/// `old_bits` is always empty and a `Minor` cycle currently produces
/// exactly the same result as a `Major` one. See
/// `doc/gc.md`.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum GcKind {
    Minor,
    Major,
}

pub struct Allocator<T: GCBox> {
    /// The base of the arena reservation — the first page, and what
    /// [`Allocator::drop`] unmaps. `head_page` walks away from it, so it
    /// is kept separately.
    arena_base: PageRef<T>,
    /// Pages in the arena reservation (`MAX_PAGES`, or less where the
    /// system refused that much). `new_page` never hands out one past it.
    arena_pages: usize,
    /// The part of the arena a core dump leaves out.
    arena_dump: crate::core_dump::Reservation,
    /// Current page.
    current_page: PageRef<T>,
    /// Topmost page.
    head_page: PageRef<T>,
    /// Info for allocated pages.
    pages: Vec<PageRef<T>>,
    /// Allocated number of objects in current page.
    used_in_current: usize,
    /// Total allocated objects.
    total_allocated_objects: usize,
    /// Total blocks in free list.
    free_list_count: usize,
    /// Counter of marked objects,
    mark_counter: usize,
    // Process-owned frozen strings are immutable leaves outside the arena.
    // Only Allocator<RValue> registers them. A true bit retains this VM's
    // reference until a full trace proves the string unreachable.
    external: fxhash::FxHashMap<usize, bool>,
    // Only for ObjectSpace enumeration and identity. Never swept or reset.
    permanent: fxhash::FxHashSet<usize>,
    pub(crate) symbols: crate::id_table::LocalSymbols,
    tracing_external: bool,
    /// List of free objects.
    free: Option<std::ptr::NonNull<T>>,
    /// Deallocated pages.
    free_pages: VecDeque<PageRef<T>>,
    /// Salvaged pages whose memory has been handed back to the OS
    /// (`release_page`): still part of the arena, reused after
    /// `free_pages` runs dry. Their contents are undefined until a
    /// page enters service again, which re-initialises everything it
    /// reads (`clear_old_bits`, then the bump allocator writes cells).
    released_pages: VecDeque<PageRef<T>>,
    /// Pages released to the OS so far (monotonic; `GC.stat`-style).
    total_released_pages: usize,
    /// Lazy sweep: the pages of `pages` the last collection left to be
    /// swept, in the order the allocator sweeps them; `sweep_cursor` is
    /// the next one. A collection decides what is dead (the mark bits)
    /// but reclaims only the current page; every other page with a dead
    /// cell is swept by the allocator when the free list runs dry
    /// (`lazy_sweep_step`), one page at a time, or all at once by
    /// [`Allocator::finish_sweep`]. Each page waiting here has
    /// `Page::sweep_pending` set. Pages put into service after the
    /// collection are never on this list: their cells were handed out
    /// after the mark, and their mark bits mean nothing.
    unswept: Vec<PageRef<T>>,
    sweep_cursor: usize,
    /// Cells the pages still waiting in `unswept` will put on the free
    /// list (their unmarked cells), so the stats and `has_room_for`
    /// count them as free already.
    unswept_free: usize,
    /// All-dead pages that left `pages` at a collection but whose cells
    /// have not been dropped yet (`Page::sweep_pending` set). Dropping a
    /// page's cells is most of what sweeping it costs, so this is done
    /// when the page is needed again (`take_free_page`), when it is
    /// released to the OS, or when a malloc-driven collection request
    /// asks for the memory those cells hold (`gc`).
    salvage_pending: VecDeque<PageRef<T>>,
    /// The tracked malloc amount the last collection saw, less what its
    /// sweep has freed since: the amount that is live, once nothing of
    /// that collection's garbage is left. The malloc trigger of the next
    /// collection is derived from it (`note_swept`).
    malloc_live: usize,
    /// `GC.start` asked for this collection (see [`request_gc`]): it must
    /// collect even if finishing the previous sweep already brought
    /// malloc under its threshold.
    explicit_request: bool,
    /// Counter of GC execution.
    total_gc_counter: usize,
    /// Counter of minor (young-generation) GC executions. Always 0 until
    /// minor GC lands; see `doc/gc.md`.
    minor_gc_count: usize,
    /// Counter of major (full-heap) GC executions.
    major_gc_count: usize,
    /// Minor GCs performed since the last major GC. Drives the
    /// minor/major choice in `decide_gc_kind`.
    minors_since_major: usize,
    /// Live count of old-generation objects, maintained incrementally:
    /// `+1` per promotion in `drain_mark_queue`, reset to 0 by `clear_old` at a
    /// major GC (which then re-promotes survivors). Drives the adaptive
    /// major trigger; avoids an O(pages) popcount per GC.
    old_count: usize,
    /// Adaptive major-GC threshold: when `old_count` reaches this, the next
    /// GC is a major. Recomputed at the end of each major by
    /// `old_major_threshold_after`.
    old_major_threshold: usize,
    /// How many cells the last collection found alive (`prepare_sweep`:
    /// every marked cell of the pages in service, so after a minor the
    /// old generation, dead or not, and the young survivors). Without
    /// the cells of `current_page`, which is swept on its own.
    live_after_gc: usize,
    /// `live_after_gc` as the last major collection left it: what was
    /// really alive then. 0 before the first major.
    live_after_major: usize,
    /// The minor collection that just ran left enough more alive than
    /// the last major did (`live_growth_calls_for_major`) and asked for a
    /// major: the next collection is that major, at the next safepoint.
    follow_up_major: bool,
    /// The last major collection found enough of the old generation
    /// dead ([`major_paid`]): while a major is cheap as well, the next
    /// collection is one.
    major_pays: bool,
    /// Whether the current mark phase should promote surviving
    /// promotable objects to the old generation. Set only during the
    /// real mark of a GC cycle; cleared so the `gc-verify` re-mark has
    /// no promotion side effects.
    promoting: bool,
    /// Whether the mark phase currently running belongs to a *major*
    /// collection. A major keeps the old generation (`old_bits` is not
    /// cleared) and marks old objects along with everything else, so it
    /// is the only phase that has to test `old_bits` before ageing a
    /// freshly marked cell.
    major_mark: bool,
    /// No mark bit is set and the sweep is finished
    /// ([`Allocator::collect_marked`]); the next collection ends it.
    marks_clear: bool,
    /// Where the objects were allocated, once that has been recorded
    /// (`ObjectSpace.trace_object_allocations`).
    pub(crate) trace: Option<Box<crate::alloc_trace::AllocTrace>>,
    /// Objects promoted to the old generation this cycle (aged and
    /// promoted as `drain_mark_queue` scanned them). `remember_promoted`
    /// classifies them once marking is complete, when every promotion of
    /// the cycle is visible.
    promoted: Vec<*mut T>,
    /// Mark-phase work list: objects whose mark bit is set but whose
    /// children have not been scanned yet. `mark` sets the bit and
    /// pushes; [`Allocator::drain_mark_queue`] pops front-to-back and
    /// scans, so the traversal is a **breadth-first** walk driven by this
    /// queue rather than by the native stack, and the object headers it
    /// is about to read can be prefetched from the entries ahead. See
    /// `doc/gc.md`.
    ///
    /// The queue holds one pointer per *marked but unscanned* object, so
    /// it peaks below `8 bytes × live objects` against the 64-byte cells
    /// those objects occupy — an eighth of the live heap in the worst
    /// case (every live object queued at once), and far less in practice.
    /// Its capacity is deliberately kept across collections: under
    /// `gc-stress` the mark phase runs once per allocation, and re-growing
    /// the buffer each time would dominate.
    mark_queue: VecDeque<std::ptr::NonNull<T>>,
    /// The object whose *deferred* scan is in progress — the entry
    /// `drain_mark_queue` (or `mark_remembered`) is currently on — or
    /// `None` while the walk is still in the root set.
    ///
    /// Forensics only, for the `DEAD RVALUE reached in mark` abort. The
    /// immediate referrer of a dead cell is always in the backtrace (its
    /// `mark_children` frame is what called the failing `mark`), but the
    /// ancestry above it is cut off at the most recent queue hop, because
    /// that ancestor is no longer a stack frame. This names it, which is
    /// the link the queue costs. See `RValue::mark` and `doc/gc.md`.
    mark_scanning: Option<std::ptr::NonNull<T>>,
    /// Generational GC: remembered set — old-generation objects that
    /// hold a reference into the young generation, recorded by the write
    /// barrier (`RValue::write_barrier`). A minor GC scans these as
    /// extra roots; a major GC rebuilds generation state and clears it.
    /// Empty until promotion is enabled in a later phase (no object is
    /// `OLD` yet), so the barrier is currently inert. See
    /// `doc/gc.md`.
    remembered: Vec<std::ptr::NonNull<T>>,
    /// Arena pressure toward the next GC request: pages that filled to
    /// `THRESHOLD` since the last collection. At [`PAGES_PER_GC_TRIGGER`]
    /// the poll word's GC lane is armed; a completed collection resets
    /// this (`ack_gc_request`). The counter lives here — the poll word
    /// itself carries no arithmetic, only lane bits.
    pages_since_gc: u32,
    /// Flag whether GC is enabled or not.
    pub gc_enabled: bool,
    /// Use-after-free forensics (enabled by `MONORUBY_GC_FREE_LOG=1`):
    /// ring buffer of `(address, total_gc_counter, kind, was_old)` for
    /// every slot the sweep frees. When a stale-object assertion fires
    /// (e.g. `Value::as_array` on an `INVALID` header), the crash site
    /// looks the address up to learn *which* GC freed the object — a
    /// Minor implicates the write barrier / remembered set, a Major the
    /// root set.
    free_log: Vec<(usize, u32, u8, bool)>,
    /// Write cursor into `free_log` once it reached capacity.
    free_log_pos: usize,
    /// `GcKind` of the collection currently sweeping (forensics tag).
    current_kind: u8,
    /// Reference instant for `GcProfileRecord::invoke_time`, taken when
    /// the allocator is created (as close to process start as monoruby
    /// gets). CRuby measures its profiler's "Invoke Time" the same way.
    epoch: std::time::Instant,
    /// Wall-clock time spent inside `gc()`, split by phase. Accumulated
    /// only while `measure_time` is set — that is CRuby's
    /// `GC.measure_total_time`, which is on by default.
    gc_time_ns: u64,
    mark_time_ns: u64,
    sweep_time_ns: u64,
    /// `GC.measure_total_time`.
    measure_time: bool,
    /// Objects reclaimed by every sweep so far (`GC.stat`'s
    /// `total_freed_objects`).
    total_freed_objects: usize,
    /// Pages ever put into service, and pages ever salvaged back into
    /// `free_pages`. Both monotonic, as CRuby's counterparts are.
    total_allocated_pages: usize,
    total_freed_pages: usize,
    /// `GC::Profiler`: whether to append a record per collection, and
    /// the records collected so far.
    profile_enabled: bool,
    profile: Vec<GcProfileRecord>,
    /// `GC.stress`: re-arm the poll flag at the end of every collection
    /// so the next safepoint collects again.
    stress: bool,
    /// `GC.config[:rgengc_allow_full_mark]`. When false, `decide_gc_kind`
    /// never chooses a major collection on its own; an explicit
    /// `GC.start` still forces one.
    allow_full_mark: bool,
}

///
/// One collection's profile, recorded while `GC::Profiler` is enabled.
/// The field set mirrors what CRuby's `GC::Profiler.raw_data` reports.
///
#[derive(Debug, Clone, Copy)]
pub struct GcProfileRecord {
    /// Seconds from the allocator's epoch to the start of this
    /// collection (`GC_INVOKE_TIME`).
    pub invoke_time: f64,
    /// Nanoseconds spent in this collection (`GC_TIME`).
    pub gc_time_ns: u64,
    /// Bytes held by live objects after the collection (`HEAP_USE_SIZE`).
    pub heap_use_size: usize,
    /// Bytes of heap the collector owns (`HEAP_TOTAL_SIZE`).
    pub heap_total_size: usize,
    /// Slots in that heap (`HEAP_TOTAL_OBJECTS`).
    pub heap_total_objects: usize,
    /// Whether this was a major (full-heap) collection. CRuby reports
    /// `GC_IS_MARKED`, which is true for every non-lazy collection; for
    /// monoruby the major/minor distinction is the informative bit.
    pub major: bool,
}

/// Whether `MONORUBY_GC_FREE_LOG=1` forensics are enabled (cached).
pub(crate) fn free_log_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var_os("MONORUBY_GC_FREE_LOG").is_some())
}

/// Forensics: `MONORUBY_GC_ALL_MAJOR=1` forces every collection to be a
/// Major (full-heap) GC. A generational bug (missed write barrier /
/// remembered-set entry) disappears under this switch; a plain root-scan
/// bug does not. Diagnostic only — never enable in production.
fn all_major_forced() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var_os("MONORUBY_GC_ALL_MAJOR").is_some())
}

/// Stale-object crash forensics: report when (and by which GC kind) the
/// heap slot behind `v` was last freed, per the `MONORUBY_GC_FREE_LOG`
/// ring buffer. Called from assertion sites right before panicking on a
/// dead/reused RValue; no-op unless the log is enabled.
pub(crate) fn report_stale_object(site: &str, v: crate::Value) {
    if !free_log_enabled() {
        return;
    }
    if v.is_packed_value() {
        eprintln!(
            "[{site}] stale-object report: value {:016x} is not a heap pointer",
            v.id()
        );
        return;
    }
    let addr = v.id() as usize;
    let _ = ALLOC.try_with(|a| {
        let Ok(a) = a.try_borrow() else {
            eprintln!("[{site}] stale-object report: allocator busy");
            return;
        };
        match a.lookup_free_log(addr) {
            Some((gc, kind)) => eprintln!(
                "[{site}] stale object {addr:016x}: freed by GC #{gc} ({}) — current GC #{}",
                if kind == 0 { "Minor" } else { "Major" },
                a.gc_counter(),
            ),
            None => eprintln!(
                "[{site}] stale object {addr:016x}: no free record (never swept while logging, or evicted) — current GC #{}",
                a.gc_counter(),
            ),
        }
        // Who still holds a reference to the freed slot? An `old=true,
        // remembered=false` holder is the signature of a missed write
        // barrier; no holder at all means the reference lived outside the
        // heap (frame slot, Rust local, JIT register).
        let holders = a.find_holders(addr);
        if holders.is_empty() {
            eprintln!(
                "[{site}]   no heap holder contains this address — held outside the heap"
            );
        }
        for (h, marked, old, remembered) in holders {
            // SAFETY: forensics-only read of a heap cell header.
            let ty = unsafe { &*(h as *const crate::value::rvalue::RValue) }.ty();
            eprintln!(
                "[{site}]   holder {h:016x} ty={ty:?} marked={marked} old={old} remembered={remembered}"
            );
        }
    });
}

const FREE_LOG_CAP: usize = 1 << 21;

/// Forensics: a single heap address to trace (`MONORUBY_GC_TRACK=0x…`).
/// Every allocation returning it, every mark reaching it (with the mark
/// chain via backtrace), and every sweep freeing it are reported. Used
/// with ASLR disabled (`setarch -R`) so the address reproduces across
/// runs: run once to learn the victim address from the stale-object
/// report, re-run tracking it.
pub(crate) fn tracked_addr() -> Option<usize> {
    static ADDR: std::sync::OnceLock<Option<usize>> = std::sync::OnceLock::new();
    *ADDR.get_or_init(|| {
        let v = std::env::var("MONORUBY_GC_TRACK").ok()?;
        usize::from_str_radix(v.trim_start_matches("0x"), 16).ok()
    })
}

///
/// Reserve the object arena: `size` bytes aligned to `align`, mapped
/// `MAP_NORESERVE` and committed lazily as pages are handed out.
///
/// **`MAP_NORESERVE` is the point of this function.** The arena is
/// `MAX_PAGES` pages — 64 GiB — of which a typical process touches a few
/// MiB. Linux accounts a plain private anonymous mapping against the
/// commit limit, and does so per *VMA*, merging adjacent mappings that
/// share their flags into one. So several arenas that happen to land next
/// to each other (a test binary runs a thread per test, and each
/// interpreter thread has its own allocator) become a single accounted
/// VMA tens of gigabytes wide. `fork` re-charges every accountable VMA it
/// copies, so past the machine's RAM it fails with `ENOMEM` — in a
/// process that has committed almost none of it, and with nothing the
/// Ruby program could do about it: `Kernel#fork` and `IO.popen` simply
/// stop working.
///
/// The reservation is never released (no `Drop` on `Allocator`), so there
/// is no unmapping counterpart.
///
/// Null when the system refuses the mapping (`reserve_largest_arena`
/// then asks for less).
///
fn reserve_arena(size: usize, align: usize) -> *mut u8 {
    // Over-reserve by one alignment unit so an aligned base exists inside
    // whatever address the kernel picks, then trim the slack away.
    let slack = size + align;
    let raw = unsafe {
        libc::mmap(
            std::ptr::null_mut(),
            slack,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_PRIVATE | libc::MAP_ANON | libc::MAP_NORESERVE,
            -1,
            0,
        )
    };
    if raw == libc::MAP_FAILED {
        return std::ptr::null_mut();
    }
    let raw = raw as usize;
    let base = (raw + align - 1) & !(align - 1);
    // SAFETY: both ranges are inside the mapping just made, and neither is
    // the arena itself.
    unsafe {
        if base > raw {
            libc::munmap(raw as _, base - raw);
        }
        let tail = base + size;
        if raw + slack > tail {
            libc::munmap(tail as _, raw + slack - tail);
        }
    }
    base as *mut u8
}

///
/// Reserve the arena for an `Allocator`: `MAX_PAGES` pages, or the
/// largest power-of-two share of it the system grants (a strict
/// overcommit policy charges even a `MAP_NORESERVE` mapping, and an
/// address-space limit caps it), down to `MIN_ARENA_PAGES`. Returns the
/// base and the page count.
///
fn reserve_largest_arena() -> (*mut u8, usize) {
    // Under an address-space limit (`ulimit -v`) the arena takes no more
    // than a third of it: the JIT's code reservation and `malloc` live in
    // the same budget, and an arena that took all it could get would
    // leave them nothing.
    let mut limit = std::mem::MaybeUninit::<libc::rlimit>::uninit();
    // SAFETY: getrlimit(2) writes the struct it is given, and the struct
    // is read only when it succeeded.
    let mut pages = if unsafe { libc::getrlimit(libc::RLIMIT_AS, limit.as_mut_ptr()) } == 0 {
        arena_pages_within(unsafe { limit.assume_init() }.rlim_cur)
    } else {
        MAX_PAGES
    };
    loop {
        let ptr = reserve_arena(ALLOC_SIZE * pages, ALLOC_SIZE);
        if !ptr.is_null() {
            return (ptr, pages);
        }
        assert!(
            pages > MIN_ARENA_PAGES,
            "could not reserve {} bytes for the object arena: {}",
            ALLOC_SIZE * pages,
            std::io::Error::last_os_error()
        );
        pages /= 2;
    }
}

/// The arena pages to reserve under an address-space limit of `limit`
/// bytes (`RLIM_INFINITY`: none): `MAX_PAGES`, halved until it takes at
/// most a third of the limit, but never below `MIN_ARENA_PAGES`.
fn arena_pages_within(limit: libc::rlim_t) -> usize {
    let mut pages = MAX_PAGES;
    if limit != libc::RLIM_INFINITY {
        let share = (limit as usize / 3) / ALLOC_SIZE;
        while pages > MIN_ARENA_PAGES && pages > share {
            pages /= 2;
        }
    }
    pages
}

///
/// Every page of the arena is in use and a collection freed none: the
/// object heap is full. The allocation path cannot raise, so this ends the
/// process the way CRuby does when the heap cannot grow, naming the limit
/// rather than faulting on the page past the reservation (#2067).
///
#[cold]
#[inline(never)]
fn arena_exhausted(pages: usize) -> ! {
    eprintln!(
        "[FATAL] failed to allocate memory: the object heap is full ({} objects in {} MiB)",
        pages * DATA_LEN,
        pages * ALLOC_SIZE / (1024 * 1024)
    );
    std::process::abort()
}

///
/// Tear the heap down with the thread that owns it.
///
/// `ALLOC` is thread-local, so every interpreter thread builds a heap of
/// its own — and without this, every one of them was abandoned where it
/// stood. Nothing swept it, so each live object's `malloc`'d payload (a
/// String's bytes, an Array's or Hash's table) was never freed, and the
/// arena mapping itself was never unmapped, so the pages it had touched
/// stayed resident. A process that runs many short-lived interpreters —
/// the test binary runs one per test — therefore grew without bound. Over
/// the lib suite that was **6.8 GB**: 4.8 GB of `malloc`'d buffers and
/// 2.0 GB of arena pages, on a peak RSS of 7.3 GB, none of it ever given
/// back (resident-at-exit matched the peak almost exactly).
///
/// So sweep it: run every live cell's destructor, then unmap the arena.
/// A cell is released once — `drop_inner_cells` zeroes the header of
/// each one `RValue::release` dropped, and the sweep overwrites it with
/// the free list's link — so a page that a previous salvage already
/// dropped costs a scan and nothing else, and a cell that is merely on
/// the free list is skipped.
///
/// This runs when the thread's TLS destructors do, which is after the
/// interpreter that used the heap is gone: `Globals` is a local of the
/// thread's body, so it is dropped first. A `Value` never leaves the
/// interpreter that allocated it (its threads run under its GVL), so no
/// other thread can be holding one.
///
/// Tracked `malloc` bytes released by [`Allocator::drop`], summed over
/// every heap torn down so far. Test-only: it is what
/// `a_thread_frees_its_heap_when_it_ends` measures, since the live-bytes
/// counter it is derived from is process-wide and therefore too noisy to
/// read directly while other tests are running.
#[cfg(test)]
pub(crate) static TEARDOWN_FREED: AtomicUsize = AtomicUsize::new(0);

/// Whether the calling OS thread is the process's initial thread.
///
/// The initial thread's TLS destructors run from `exit(3)`, so its heap
/// is torn down only because the whole process is ending — and in a
/// `fork` child, the thread that forked *is* the initial thread. Both are
/// answered the same way: on Linux the initial thread's tid is the pid,
/// and macOS asks `pthread_main_np`.
fn on_process_initial_thread() -> bool {
    #[cfg(target_os = "linux")]
    // SAFETY: gettid(2) takes no arguments and cannot fail.
    unsafe {
        libc::syscall(libc::SYS_gettid) == libc::getpid() as libc::c_long
    }
    #[cfg(target_os = "macos")]
    // SAFETY: pthread_main_np(3) takes no arguments and cannot fail.
    unsafe {
        libc::pthread_main_np() != 0
    }
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    false
}

impl<T: GCBox> Drop for Allocator<T> {
    fn drop(&mut self) {
        // A heap that dies with its process has nothing to give back:
        // the kernel reclaims every page and every `malloc`'d buffer in
        // one go, whereas sweeping them here first dirties (copy-on-write
        // faults, in a fork child) and frees each cell one at a time.
        // knucleotide forks seven workers per iteration and paid ~25 ms
        // of teardown per child for it. The sweep is for a *thread* that
        // ends while the process lives on.
        if on_process_initial_thread() {
            return;
        }
        #[cfg(test)]
        let before = malloc_amount();
        let base = self.arena_base.as_ptr() as usize;
        let head = self.head_page.as_ptr() as usize;
        debug_assert!(head >= base && (head - base) % ALLOC_SIZE == 0);
        let pages = (head - base) / ALLOC_SIZE + 1;
        for i in 0..pages {
            // SAFETY: every page from the base up to and including
            // `head_page` was handed out by `new_page`, so each is an
            // initialised `Page<T>` inside this arena.
            unsafe {
                let page = (base + i * ALLOC_SIZE) as *mut Page<T>;
                (*page).drop_inner_cells();
            }
        }
        // SAFETY: `arena_base` is exactly what `reserve_arena` returned
        // for this allocator, and every cell in it has just been dropped.
        unsafe {
            libc::munmap(base as *mut libc::c_void, ALLOC_SIZE * self.arena_pages);
        }
        #[cfg(test)]
        TEARDOWN_FREED.fetch_add(before.saturating_sub(malloc_amount()), Ordering::Relaxed);
    }
}

impl Allocator<RValue> {
    /// The pool keeps this cell alive until sweep_external or VM teardown.
    pub(crate) fn expose_fstring(&mut self, value: crate::Value) {
        debug_assert!(value.rvalue().is_process_string());
        self.external.insert(value.id() as usize, true);
    }

    pub(crate) fn collecting_references(&self) -> bool {
        self.marks_clear
    }

    pub(crate) fn expose_permanent(&mut self, value: crate::Value) {
        let addr = value.id() as usize;
        self.external.remove(&addr);
        self.permanent.insert(addr);
    }

    pub(crate) fn mark_symbol(&mut self, id: u32) {
        if self.tracing_external
            && let Some(v) = self.symbols.mark(id)
        {
            v.mark(self);
        }
    }

    pub(crate) fn symbol_alive(&self, id: u32) -> bool {
        self.symbols.alive(id) || crate::IdentId::promoted(id)
    }

    pub(crate) fn has_fstring(&self, value: crate::Value) -> bool {
        self.external.contains_key(&(value.id() as usize))
            || self.permanent.contains(&(value.id() as usize))
    }

    pub(crate) fn sweep_external(&mut self, globals: &crate::Globals) {
        if !self.tracing_external {
            return;
        }
        self.tracing_external = false;
        self.symbols.sweep();
        globals.prune_shared_ids(|addr| {
            self.permanent.contains(&addr) || self.external.get(&addr) == Some(&true)
        });
        self.external.retain(|&addr, marked| {
            if !*marked {
                crate::rvalue::fstring::release(addr);
            }
            *marked
        });
    }
}

impl<T: GCBox> Allocator<T> {
    pub(crate) fn new() -> Self {
        assert_eq!(64, GCBOX_SIZE);
        assert!(std::mem::size_of::<Page<T>>() <= ALLOC_SIZE);
        let (ptr, arena_pages) = reserve_largest_arena();
        let ptr: PageRef<T> = std::ptr::NonNull::new(ptr as _).unwrap();
        // The arena is freshly reserved (uninitialised as far as this code
        // is concerned). Zero the first page's old-generation bitmap so the
        // first minor GC seeds `mark_bits` from zeros rather than arena
        // garbage. (`mark_bits` is always written by a major clear / minor
        // seed before it is read, so it needs no such pre-zeroing.)
        // SAFETY: `ptr` points at `ALLOC_SIZE` bytes of owned arena; only
        // the `old_bits` field is written here.
        unsafe { (*ptr.as_ptr()).enter_service() };
        Allocator {
            arena_base: ptr,
            arena_pages,
            arena_dump: crate::core_dump::Reservation::new(
                ptr.as_ptr() as usize,
                ALLOC_SIZE * arena_pages,
                crate::core_dump::CHUNK,
            ),
            current_page: ptr,
            head_page: ptr,
            pages: vec![],
            used_in_current: 0,
            total_allocated_objects: 0,
            free_list_count: 0,
            mark_counter: 0,
            external: Default::default(),
            permanent: Default::default(),
            symbols: Default::default(),
            tracing_external: false,
            free: None,
            free_pages: VecDeque::new(),
            released_pages: VecDeque::new(),
            total_released_pages: 0,
            unswept: Vec::new(),
            sweep_cursor: 0,
            unswept_free: 0,
            salvage_pending: VecDeque::new(),
            malloc_live: 0,
            explicit_request: false,
            total_gc_counter: 0,
            minor_gc_count: 0,
            major_gc_count: 0,
            minors_since_major: 0,
            old_count: 0,
            old_major_threshold: OLD_OBJECT_FLOOR,
            live_after_gc: 0,
            live_after_major: 0,
            follow_up_major: false,
            major_pays: false,
            promoting: false,
            major_mark: false,
            marks_clear: false,
            trace: None,
            promoted: Vec::new(),
            mark_queue: VecDeque::new(),
            mark_scanning: None,
            remembered: Vec::new(),
            pages_since_gc: 0,
            gc_enabled: true,
            free_log: Vec::new(),
            free_log_pos: 0,
            current_kind: 0,
            epoch: std::time::Instant::now(),
            gc_time_ns: 0,
            mark_time_ns: 0,
            sweep_time_ns: 0,
            measure_time: true,
            total_freed_objects: 0,
            // The first page is in service from the start.
            total_allocated_pages: 1,
            total_freed_pages: 0,
            profile_enabled: false,
            profile: Vec::new(),
            // Note: `gc-stress` builds do NOT set this — the runtime
            // `GC.stress` flag keeps CRuby-identical semantics. The
            // feature forces a collection at every safepoint directly in
            // `execute_gc` (see poll_flag::StressRearm), independent of
            // this flag.
            stress: false,
            allow_full_mark: true,
        }
    }

    fn new_page(&mut self) -> PageRef<T> {
        let base = self.arena_base.as_ptr() as usize;
        let head = self.head_page.as_ptr() as usize;
        if (head - base) / ALLOC_SIZE + 1 >= self.arena_pages {
            arena_exhausted(self.arena_pages);
        }
        let ptr = unsafe { (self.head_page.as_ptr() as *mut u8).add(ALLOC_SIZE) } as _;
        let ptr = std::ptr::NonNull::new(ptr).unwrap();
        self.head_page = ptr;
        self.arena_dump
            .used_up_to(ptr.as_ptr() as usize + ALLOC_SIZE);
        ptr
    }

    ///
    /// Address of the free-list head (`self.free`), exposed so the JIT can
    /// inline the free-list allocation fast path (pop a recycled cell)
    /// without a runtime call. `self.free` is `Option<NonNull<T>>`, which is
    /// pointer-sized with a null niche, so reading/writing it as `*mut usize`
    /// is sound (`0` == `None`). The allocator is a single-threaded
    /// thread-local whose address is stable for the process lifetime, and JIT
    /// code only touches it between safepoints (never while Rust holds a
    /// borrow of `ALLOC`, and never during `gc()`), so there is no aliasing.
    ///
    pub(crate) fn free_list_head_addr(&self) -> *mut usize {
        &self.free as *const _ as *mut usize
    }

    ///
    /// Address of `self.free_list_count`, kept in sync by the inline fast
    /// path so the gc-log/gc-debug bookkeeping stays correct.
    ///
    pub(crate) fn free_list_count_addr(&self) -> *mut usize {
        &self.free_list_count as *const _ as *mut usize
    }

    ///
    /// Address of `self.total_allocated_objects`, bumped by the inline fast
    /// path so allocation stats match the runtime path.
    ///
    pub(crate) fn total_allocated_addr(&self) -> *mut usize {
        &self.total_allocated_objects as *const _ as *mut usize
    }

    ///
    /// Address of `self.current_page`, the page bump allocation is carving
    /// cells out of. A `PageRef` is a non-null pointer, so reading it as
    /// `*mut usize` yields the page address. Exposed (with
    /// `used_in_current_addr`) so the JIT can inline the bump fast path;
    /// the free list alone is not enough, because a workload whose objects
    /// stay live never refills it.
    ///
    pub(crate) fn current_page_addr(&self) -> *mut usize {
        &self.current_page as *const _ as *mut usize
    }

    ///
    /// Address of `self.used_in_current`, the bump index into
    /// `current_page`. Incremented by the inline fast path exactly as
    /// `alloc` does.
    ///
    pub(crate) fn used_in_current_addr(&self) -> *mut usize {
        &self.used_in_current as *const _ as *mut usize
    }

    ///
    /// A page just filled to `THRESHOLD`: accumulate arena pressure and
    /// arm the poll word's GC lane once enough pages have filled since
    /// the last collection.
    ///
    fn on_page_pressure(&mut self) {
        self.pages_since_gc += 1;
        if self.pages_since_gc >= self.gc_trigger_pages() {
            crate::poll_flag::set_gc();
        }
    }

    ///
    /// How many pages may fill between collections: a fixed floor for
    /// small heaps, `1/GC_HEAP_FRACTION` of the pages in service once the
    /// heap outgrows it. See [`GC_HEAP_FRACTION`].
    ///
    /// Pages salvaged by a collection have left `pages` for `free_pages`,
    /// so a heap that drops its live set shrinks its own budget back
    /// without any extra bookkeeping.
    ///
    fn gc_trigger_pages(&self) -> u32 {
        // `+1` for `current_page`, which is in service but not in `pages`.
        let in_service = (self.pages.len() as u32).saturating_add(1);
        PAGES_PER_GC_TRIGGER.max(in_service / GC_HEAP_FRACTION)
    }

    ///
    /// A collection answered (or, with GC disabled, voided) the pending
    /// request: clear the GC lane and restart the arena-pressure count.
    /// Other lanes (preempt tick, pending signal) are untouched.
    ///
    fn ack_gc_request(&mut self) {
        self.pages_since_gc = 0;
        crate::poll_flag::clear_gc();
    }

    ///
    /// Returns a number of objects in the free list.
    /// (sweeped objects in the previous GC cycle.)
    ///
    pub fn free_count(&self) -> usize {
        // The cells still waiting for their lazy sweep are free already
        // as far as the collection is concerned.
        self.free_list_count + self.unswept_free
    }

    ///
    /// Returns a number of live objects in the previous GC cycle.
    ///
    pub fn live_count(&self) -> usize {
        self.mark_counter
    }

    ///
    /// Returns a number of total allocated objects.
    ///
    pub fn total_allocated(&self) -> usize {
        self.total_allocated_objects
    }

    ///
    /// Returns a number of total gc execution count.
    ///
    pub fn total_gc_counter(&self) -> usize {
        self.total_gc_counter
    }

    ///
    /// Whether the latest collection was a major one; `None` before the
    /// first (`GC.latest_gc_info`).
    ///
    pub fn latest_gc_major(&self) -> Option<bool> {
        (self.total_gc_counter != 0).then_some(self.current_kind != 0)
    }

    ///
    /// Returns the number of minor (young-generation) GC executions.
    ///
    pub fn minor_gc_count(&self) -> usize {
        self.minor_gc_count
    }

    ///
    /// Returns the number of major (full-heap) GC executions.
    ///
    pub fn major_gc_count(&self) -> usize {
        self.major_gc_count
    }

    ///
    /// Pages currently in service: the filled ones plus the page bump
    /// allocation is carving out of.
    ///
    pub fn page_count(&self) -> usize {
        self.pages.len() + 1
    }

    /// Pages salvaged by a previous sweep and waiting to be reused
    /// (CRuby's `heap_empty_pages`).
    pub fn empty_page_count(&self) -> usize {
        self.free_pages.len() + self.released_pages.len() + self.salvage_pending.len()
    }

    /// Salvaged pages currently handed back to the OS (a subset of
    /// [`empty_page_count`](Self::empty_page_count)).
    pub fn released_page_count(&self) -> usize {
        self.released_pages.len()
    }

    /// Pages handed back to the OS so far (monotonic).
    pub fn total_released_pages(&self) -> usize {
        self.total_released_pages
    }

    /// Released pages that still have memory resident behind them, per
    /// `mincore(2)`. Linux drops an `MADV_DONTNEED` range at once, so this
    /// is zero right after a release. Test-only: it costs a syscall per
    /// page, and it is the process-independent way to check the release
    /// actually happened (a whole-process RSS reading is shared with every
    /// other test thread's arena).
    #[cfg(all(test, any(target_os = "linux", target_os = "macos")))]
    pub(crate) fn resident_released_pages(&self) -> usize {
        // SAFETY: `sysconf` has no preconditions.
        let os_page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as usize;
        let mut vec = vec![0u8; ALLOC_SIZE / os_page];
        self.released_pages
            .iter()
            .filter(|page| {
                // SAFETY: `page` is an `ALLOC_SIZE`-sized block of the arena
                // mapping and `vec` holds one byte per OS page of it.
                let rc =
                    unsafe { libc::mincore(page.as_ptr() as _, ALLOC_SIZE, vec.as_mut_ptr() as _) };
                rc == 0 && vec.iter().any(|b| b & 1 != 0)
            })
            .count()
    }

    /// Object slots the in-service pages hold in total.
    pub fn available_slots(&self) -> usize {
        self.page_count() * DATA_LEN
    }

    /// Slots that can still be handed out without putting another page
    /// into service: the free list plus the tail of the current page.
    pub fn allocatable_slots(&self) -> usize {
        self.free_count() + (DATA_LEN - self.used_in_current)
    }

    /// Whether `n` more objects fit in the arena with no collection in
    /// between: what the pages in service can still hand out, the pages
    /// waiting to be reused, and the pages the reservation has left. An
    /// allocation past the reservation has nowhere to go, so a builtin
    /// about to create that many objects in one go (`Array#product`)
    /// asks first and answers with NoMemoryError.
    ///
    /// The reservation is address space, not memory (64 GiB, #2067), so
    /// the pages it has left are counted only as far as the machine's
    /// physical memory could back them: past that the objects cannot
    /// all exist at once, and creating them would end in the kernel's
    /// OOM killer rather than an exception.
    pub fn has_room_for(&self, n: usize) -> bool {
        let base = self.arena_base.as_ptr() as usize;
        let head = self.head_page.as_ptr() as usize;
        let fresh = self.arena_pages - ((head - base) / ALLOC_SIZE + 1);
        let fresh = fresh.min(physical_memory() / ALLOC_SIZE);
        let pages = fresh + self.empty_page_count();
        n <= self.allocatable_slots() + pages * DATA_LEN
    }

    /// Bytes one object slot occupies.
    pub const fn slot_size() -> usize {
        GCBOX_SIZE
    }

    /// Objects reclaimed by every sweep so far.
    pub fn total_freed(&self) -> usize {
        self.total_freed_objects
    }

    /// Pages ever put into service / ever salvaged back.
    pub fn total_allocated_pages(&self) -> usize {
        self.total_allocated_pages
    }

    pub fn total_freed_pages(&self) -> usize {
        self.total_freed_pages
    }

    /// Old-generation objects, and the threshold at which their growth
    /// forces the next major collection.
    pub fn old_count(&self) -> usize {
        self.old_count
    }

    pub fn old_objects_limit(&self) -> usize {
        self.old_major_threshold
    }

    /// Old-generation objects currently in the remembered set (they hold
    /// a reference into the young generation).
    pub fn remembered_count(&self) -> usize {
        self.remembered.len()
    }

    /// Total / mark-phase / sweep-phase nanoseconds spent collecting.
    /// Zero while `GC.measure_total_time` is off.
    pub fn gc_time_ns(&self) -> u64 {
        self.gc_time_ns
    }

    pub fn mark_time_ns(&self) -> u64 {
        self.mark_time_ns
    }

    pub fn sweep_time_ns(&self) -> u64 {
        self.sweep_time_ns
    }

    /// `GC.measure_total_time`.
    pub fn measure_time(&self) -> bool {
        self.measure_time
    }

    pub fn set_measure_time(&mut self, flag: bool) {
        self.measure_time = flag;
    }

    /// `GC.stress`. Turning it on arms the GC lane immediately, so the
    /// next safepoint collects without waiting for allocation pressure.
    pub fn stress(&self) -> bool {
        self.stress
    }

    pub fn set_stress(&mut self, flag: bool) {
        self.stress = flag;
        if flag {
            crate::poll_flag::set_gc();
        }
    }

    /// `GC.config[:rgengc_allow_full_mark]`.
    pub fn allow_full_mark(&self) -> bool {
        self.allow_full_mark
    }

    pub fn set_allow_full_mark(&mut self, flag: bool) {
        self.allow_full_mark = flag;
    }

    /// `GC::Profiler` state and the records collected so far.
    pub fn profile_enabled(&self) -> bool {
        self.profile_enabled
    }

    pub fn set_profile_enabled(&mut self, flag: bool) {
        self.profile_enabled = flag;
    }

    pub fn profile_records(&self) -> &[GcProfileRecord] {
        &self.profile
    }

    pub fn clear_profile(&mut self) {
        self.profile.clear();
    }

    ///
    /// Returns the number of old-generation objects (popcount of every
    /// page's `old_bits`). Confirms that promotion is taking effect, and
    /// cross-checks the incrementally maintained `old_count` field.
    ///
    #[cfg(any(feature = "gc-log", feature = "gc-debug"))]
    pub(crate) fn old_count_popcount(&self) -> usize {
        let mut c = 0;
        unsafe {
            c += self.current_page.as_ref().old_count();
            for p in self.pages.iter() {
                c += p.as_ref().old_count();
            }
        }
        c
    }

    ///
    /// Call `f` with every cell in the heap that currently holds an
    /// object.
    ///
    /// This is the walk behind `ObjectSpace.each_object`. It reads the
    /// heap and allocates nothing, so it cannot itself collect; the
    /// caller is what has to keep the cells it keeps hold of alive.
    ///
    /// The cells past `used_in_current` in the page being filled have
    /// never been handed out, so the walk stops there rather than
    /// reading uninitialised memory.
    ///
    /// The last collection's sweep is finished first: a dead cell on a
    /// page still waiting for it has a live header, and must not be
    /// handed out again.
    ///
    pub(crate) fn for_each_live(&mut self, mut f: impl FnMut(&T)) {
        self.for_each_cell(|cell| {
            if cell.is_alive() {
                f(cell);
            }
        });
    }

    /// Call `f` with every cell that has ever been handed out, also those
    /// that are free now ([`Allocator::for_each_live`]).
    pub(crate) fn for_each_cell(&mut self, mut f: impl FnMut(&T)) {
        // Both each_object and dump_all need the registered process strings.
        // Roots and arena objects can refer to these cells directly.
        for &addr in self.external.keys().chain(self.permanent.iter()) {
            // SAFETY: only registered RValues can enter this map, and the
            // pool keeps their allocations stable until this VM releases them.
            f(unsafe { &*(addr as *const T) });
        }
        self.finish_sweep();
        for pinfo in self.pages.iter() {
            // SAFETY: every page in `pages` is live and fully handed
            // out, and the cells are only read.
            unsafe {
                let page = pinfo.as_ref();
                let mut ptr = page.get_first_cell();
                for _ in 0..DATA_LEN {
                    f(&*ptr);
                    ptr = ptr.add(1);
                }
            }
        }
        // SAFETY: the same, for the prefix of the current page that has
        // been handed out.
        unsafe {
            let page = self.current_page.as_ref();
            let mut ptr = page.get_first_cell();
            for _ in 0..self.used_in_current.min(DATA_LEN) {
                f(&*ptr);
                ptr = ptr.add(1);
            }
        }
    }

    /// The object whose cell starts at `addr`, if there is a live one: the
    /// address may be any number.
    pub(crate) fn live_cell(&self, addr: usize) -> Option<&T> {
        if self.external.contains_key(&addr) || self.permanent.contains(&addr) {
            // SAFETY: same lifetime as in for_each_live.
            return Some(unsafe { &*(addr as *const T) });
        }
        let start = addr & !(ALLOC_SIZE - 1);
        let (page, used) = if self.current_page.as_ptr() as usize == start {
            (&self.current_page, self.used_in_current.min(DATA_LEN))
        } else {
            let page = self.pages.iter().find(|p| p.as_ptr() as usize == start)?;
            (page, DATA_LEN)
        };
        // SAFETY: the page is one of the heap's, and its first `used` cells
        // have been handed out, so they are initialized.
        unsafe {
            let first = page.as_ref().get_first_cell() as usize;
            let offset = addr.checked_sub(first)?;
            if offset % size_of::<T>() != 0 || offset / size_of::<T>() >= used {
                return None;
            }
            let cell = &*(addr as *const T);
            (cell.is_alive() && !is_unswept_garbage(cell)).then_some(cell)
        }
    }

    /// Record where the object at *ptr*, just handed out, was allocated, if
    /// that is wanted.
    #[inline(always)]
    pub(crate) fn trace_alloc(&mut self, ptr: *mut T) {
        if let Some(trace) = &mut self.trace
            && trace.is_recording()
        {
            trace.record(ptr as usize, self.total_gc_counter);
        }
    }

    pub fn pages_len(&self) -> usize {
        self.pages.len() + 1
    }

    ///
    /// Allocate object.
    ///
    pub(crate) fn alloc(&mut self, data: T) -> *mut T {
        self.total_allocated_objects += 1;

        // The free list ran dry while the last collection's garbage is
        // still unswept: sweep pages until one gives back a cell, before
        // carving out fresh ones.
        if self.free.is_none() && self.sweep_cursor < self.unswept.len() {
            self.lazy_sweep_step();
        }

        if let Some(gcbox) = self.free {
            // Allocate from the free list.
            let gcbox = gcbox.as_ptr();
            unsafe {
                self.free = (*gcbox).next();
                std::ptr::write(gcbox, data)
            }
            self.free_list_count -= 1;
            if let Some(addr) = tracked_addr()
                && gcbox as usize == addr
            {
                eprintln!(
                    "[GC-TRACK] allocated (free list) after GC #{}:\n{}",
                    self.total_gc_counter,
                    std::backtrace::Backtrace::force_capture()
                );
            }
            return gcbox;
        }

        let gcbox = if self.used_in_current == DATA_LEN {
            // Allocate new page.
            self.used_in_current = 1;
            self.pages.push(self.current_page);
            self.current_page = match self.take_free_page() {
                Some(page) => page,
                None => {
                    self.total_allocated_pages += 1;
                    self.new_page()
                }
            };
            // A page entering service must start with a zeroed
            // old-generation bitmap: fresh arena pages are uninitialised,
            // and salvaged pages may carry stale old bits. This keeps a
            // later minor GC's seed correct. (`mark_bits` is reset by the
            // next major clear / minor seed.)
            // SAFETY: `current_page` is a live, owned page.
            unsafe { self.current_page.as_mut().enter_service() };
            unsafe { self.current_page.as_ref().get_first_cell() }
        } else {
            // Bump allocation.
            if self.used_in_current == THRESHOLD {
                self.on_page_pressure();
            }
            let ptr = unsafe { self.current_page.as_ref().get_cell(self.used_in_current) };
            self.used_in_current += 1;
            ptr
        };

        #[cfg(feature = "gc-debug")]
        {
            assert!(self.used_in_current <= DATA_LEN);
        }

        unsafe { std::ptr::write(gcbox, data) }
        gcbox
    }

    ///
    /// Decide whether the next collection is a minor or a major GC.
    ///
    /// Primary (adaptive) trigger: the old generation has grown to
    /// `old_major_threshold` (= `OLD_GROWTH_FACTOR`× its size right after
    /// the previous major, floored at `OLD_OBJECT_FLOOR` and growing by
    /// at most `OLD_THRESHOLD_GROWTH_CAP`× per major:
    /// `old_major_threshold_after`). A stable old
    /// generation majors rarely (keeping the generational win); one that
    /// keeps promoting floating garbage majors often (reclaiming it,
    /// bounding RSS). `MAX_MINORS_PER_MAJOR` is a hard safety cap so the
    /// remembered set is rebuilt and old garbage reclaimed even if the
    /// adaptive trigger never fires.
    ///
    /// A third trigger is not decided here, because it is known only
    /// once a minor has marked: what the minor left alive has grown by
    /// half since the last major (`live_growth_calls_for_major`). That
    /// minor asks for a major to follow it (`follow_up_major`).
    ///
    /// A fourth makes a major of a collection that would do as a minor:
    /// while the old generation is small next to the young survivors
    /// (`major_is_cheap`) and the last major found a good part of it
    /// dead (`major_paid`), a major costs little more and frees what the
    /// minor would have kept. See `CHEAP_MAJOR_DIVISOR`. Not for a
    /// collection the program asked for (`explicit`):
    /// `GC.start(full_mark: false)` asks for a minor.
    ///
    /// A malloc-pressure-triggered collection (see `request_gc_if_malloc_over`)
    /// is intentionally not forced major here: transient buffers die young and
    /// are reclaimed by a minor GC, and old-generation buffer garbage is still
    /// caught by the triggers above.
    ///
    fn decide_gc_kind(&self, explicit: bool) -> GcKind {
        // `GC.config[:rgengc_allow_full_mark] = false` takes the major
        // collection off the table entirely; only an explicit `GC.start`
        // can still force one.
        if !self.allow_full_mark {
            return GcKind::Minor;
        }
        if self.old_count >= self.old_major_threshold
            || self.minors_since_major >= MAX_MINORS_PER_MAJOR
            || (!explicit && self.major_pays && major_is_cheap(self.old_count, self.live_after_gc))
        {
            GcKind::Major
        } else {
            GcKind::Minor
        }
    }

    pub(crate) fn gc(&mut self, root: &impl GCRoot<T>) {
        // The collection a minor asked to be followed by, if this is it.
        let follow_up = std::mem::take(&mut self.follow_up_major);
        if !self.gc_enabled {
            // Void the request (`--no-gc`): leaving the GC lane armed
            // would send every subsequent safepoint through this no-op.
            self.ack_gc_request();
            return;
        }
        let explicit = std::mem::take(&mut self.explicit_request);
        // A collection the program asked for is the one it asked for.
        let follow_up = follow_up && !explicit && self.allow_full_mark;
        let pressure = self.pages_since_gc >= self.gc_trigger_pages();
        // The old generation as this collection meets it.
        let old_before = self.old_count;
        let had_garbage = self.garbage_pending();
        // The mark below resets the mark bits the pending sweep reads.
        self.finish_sweep();
        self.marks_clear = false;
        // Neither `GC.start`, nor the arena filling up, nor a stress mode
        // asked for this collection, so malloc did — and the previous
        // collection's garbage was still holding buffers it had found
        // dead. Free those first; that may be all the request needed.
        if had_garbage
            && !explicit
            && !follow_up
            && !pressure
            && !self.stress
            && !cfg!(feature = "gc-stress")
            && !all_major_forced()
            && !GC_FORCE_MAJOR.with(|f| f.get())
        {
            self.drop_salvage_pending();
            if malloc_amount() < malloc_gc_threshold() {
                crate::poll_flag::clear_gc();
                return;
            }
        }
        #[cfg(feature = "prof")]
        let _phase = crate::prof::phase(crate::prof::Phase::Gc);
        #[cfg(feature = "prof")]
        let prof_start = std::time::Instant::now();
        // The fiber stacks that sat in the pool since the last collection.
        crate::value::release_idle_fiber_stacks();
        // A pending `GC.start` request forces a Major collection.
        let kind = if GC_FORCE_MAJOR.with(|f| f.replace(false)) || all_major_forced() {
            GcKind::Major
        } else if follow_up {
            GcKind::Major
        } else {
            self.decide_gc_kind(explicit)
        };
        // Timing is off unless somebody is reading it: `GC.total_time`
        // (via `measure_total_time`) or `GC::Profiler`.
        let clock = (self.measure_time || self.profile_enabled).then(|| {
            (
                self.epoch.elapsed().as_secs_f64(),
                std::time::Instant::now(),
            )
        });
        self.total_gc_counter += 1;
        self.current_kind = match kind {
            GcKind::Minor => 0,
            GcKind::Major => 1,
        };
        match kind {
            GcKind::Minor => {
                self.minor_gc_count += 1;
                self.minors_since_major += 1;
            }
            GcKind::Major => {
                self.major_gc_count += 1;
                self.minors_since_major = 0;
            }
        }
        #[cfg(feature = "gc-debug")]
        if root.startup_flag() {
            eprintln!("#### GC start ({kind:?})");
            eprintln!(
                "allocated: {}  used in current page: {}  allocated pages: {}",
                self.total_allocated_objects,
                self.used_in_current,
                self.pages.len()
            );
        }
        // Prepare the mark bitmaps:
        // - Major: zero `mark_bits` only; every object becomes a
        //   collection candidate and is re-marked from the roots, but
        //   `old_bits` is *kept* — an object that was old and survives a
        //   major stays old (see below).
        // - Minor: seed `mark_bits` from `old_bits`, so old objects start
        //   "already marked" and are skipped by mark and sweep.
        match kind {
            // Surviving old objects keep their generation across a major:
            // demoting them would make the whole live old set re-age and
            // re-promote (three header writes and a
            // `young_child_exists` scan each), and would leave the minors
            // right after a major scanning a heap with no old generation
            // at all. Their `old_bits` therefore stay set here; the bits
            // of the ones that turn out to be *dead* are cleared where
            // their cells are actually reclaimed (`sweep` /
            // `salvage_empty_pages`), which is also where `old_count` is
            // decremented.
            //
            // Their remembered/armed classification (header OLD +
            // WB_ARMED, mirrored by `remembered`) is preserved for the
            // same reason: the write barrier keeps it correct for new
            // stores, entries that lost their young children are dropped
            // by `reclassify_remembered` below, and dead entries by
            // `filter_remembered` — so the set stays bounded without a
            // full-old-generation rescan.
            GcKind::Major => self.clear_mark(),
            GcKind::Minor => self.seed_marks(),
        }
        // Surviving objects may be promoted during the real mark. Not in
        // the major a minor asked for: it runs right behind that minor,
        // which aged the same survivors a moment ago. Two ages for one
        // collection's worth of allocation promoted 2.3 times the
        // objects on splay (6.6 million for 2.9 million), and what is
        // promoted early is what floats.
        self.promoting = !follow_up;
        self.major_mark = kind == GcKind::Major;
        self.tracing_external = self.major_mark;
        if self.major_mark {
            self.external.values_mut().for_each(|mark| *mark = false);
            self.symbols.clear_marks();
        }
        // The root walk sets the mark bits of the roots and queues them;
        // the drain scans the graph from there, breadth-first. Nothing may
        // read the mark bits between the two.
        root.mark(self);
        self.drain_mark_queue();
        // A minor GC must also reach young objects referenced only from
        // old (already-marked) objects, via the remembered set.
        if kind == GcKind::Minor {
            self.mark_remembered();
            self.drain_mark_queue();
        }
        self.promoting = false;
        self.major_mark = false;
        // Survivors were aged and promoted as they were scanned; classify
        // the promoted ones now that marking is complete.
        self.remember_promoted();
        // The incrementally maintained `old_count` must equal the actual
        // number of old cells (popcount of `old_bits`). Dead old cells are
        // still counted in both here; sweep drops them from each together.
        #[cfg(feature = "gc-debug")]
        debug_assert_eq!(self.old_count, self.old_count_popcount());
        #[cfg(feature = "gc-debug")]
        if root.startup_flag() {
            eprintln!("marked: {}  ", self.mark_counter);
        }
        // Marking is complete: every survivor's bit is set and nothing
        // has been reclaimed, so this is where a weak reference learns
        // whether its referent lived.
        root.clear_weak_refs(self);
        // Drop dead entries from the remembered set before sweep frees
        // them: keep only objects still marked this cycle.
        self.filter_remembered();
        // A major keeps the old generation, so nothing else would ever
        // re-examine entries whose young children have since been
        // promoted or died. Re-classify the (small) surviving set here —
        // the minor path does the same in `mark_remembered`.
        if kind == GcKind::Major {
            self.reclassify_remembered();
        }
        let mark_elapsed = clock.map(|(_, t)| t.elapsed());
        #[cfg(feature = "prof")]
        let prof_mark = prof_start.elapsed();
        if let Some(trace) = &mut self.trace {
            trace.retain_marked(|page| {
                let page = page as *const Page<T>;
                // SAFETY: a page a cell was handed out from. It stays in
                // the heap at least until the sweep of the collection that
                // finds all of it dead, and that one drops its table here.
                let page_ref = unsafe { &*page };
                let first = page_ref.get_first_cell() as usize - page as usize;
                (first / GCBOX_SIZE, &page_ref.mark_bits[..])
            });
        }
        // The old cells, the dead ones and the ones this mark promoted
        // included.
        let old_marked = self.old_count;
        self.prepare_sweep();
        // Re-arm the adaptive trigger relative to the *live* old
        // generation: major again once it has grown by
        // `OLD_GROWTH_FACTOR` (floored), the trigger itself growing by
        // at most `OLD_THRESHOLD_GROWTH_CAP`. Computed after
        // `prepare_sweep`, which is where dead old cells leave
        // `old_count`.
        if kind == GcKind::Major {
            self.old_major_threshold =
                old_major_threshold_after(self.old_count, self.old_major_threshold);
            self.live_after_major = self.live_after_gc;
            self.major_pays = major_paid(old_before, old_marked.saturating_sub(self.old_count));
        }
        #[cfg(feature = "gc-debug")]
        debug_assert_eq!(self.old_count, self.old_count_popcount());
        // gc-verify: after a minor GC, independently re-mark the whole
        // live graph from the roots (no seeding, no promotion). If the
        // minor GC freed anything still reachable — a missed write
        // barrier / remembered-set entry — this traversal reaches a freed
        // slot and the `is_live` assertion in `RValue::mark` fires.
        #[cfg(feature = "gc-verify")]
        if kind == GcKind::Minor {
            // The re-mark resets the mark bits the lazy sweep reads.
            self.finish_sweep();
            self.clear_mark();
            // Every mark bit is gone, so this re-mark must reach everything —
            // including the metadata entries a minor is allowed to skip
            // (`Allocator::is_full_mark`).
            self.major_mark = true;
            root.mark(self);
            self.drain_mark_queue();
            self.major_mark = false;
        }
        #[cfg(feature = "gc-debug")]
        if root.startup_flag() {
            assert_eq!(self.free_list_count, self.check_free_list());
            eprintln!("free list: {}", self.free_list_count);
        }
        self.ack_gc_request();
        // A minor that left half as much again alive as the last major
        // did is mostly keeping what only a major can free: have one
        // follow at the next safepoint. Not behind a collection the
        // program asked for (`GC.start(full_mark: false)`), which is to
        // be the one collection it asked for.
        if kind == GcKind::Minor
            && !explicit
            && self.allow_full_mark
            && live_growth_calls_for_major(self.live_after_gc, self.live_after_major)
        {
            self.follow_up_major = true;
            crate::poll_flag::set_gc();
        }
        if let Some((invoke_time, started)) = clock {
            let total = started.elapsed().as_nanos() as u64;
            let mark = mark_elapsed.map_or(0, |d| d.as_nanos() as u64).min(total);
            if self.measure_time {
                self.gc_time_ns += total;
                self.mark_time_ns += mark;
                self.sweep_time_ns += total - mark;
            }
            if self.profile_enabled {
                let pages = self.page_count();
                self.profile.push(GcProfileRecord {
                    invoke_time,
                    gc_time_ns: total,
                    heap_use_size: self.mark_counter * GCBOX_SIZE,
                    heap_total_size: pages * DATA_LEN * GCBOX_SIZE,
                    heap_total_objects: pages * DATA_LEN,
                    major: kind == GcKind::Major,
                });
            }
        }
        // `GC.stress`: re-arm the GC lane so the very next safepoint
        // collects again.
        if self.stress {
            crate::poll_flag::set_gc();
        }
        // Allow malloc to grow by half the live amount, metadata left
        // out (at least MALLOC_HEADROOM_PER_CELL for each live cell, and
        // at least MALLOC_THRESHOLD), before the next GC.
        // Additive-only growth would
        // GC every 256 KB even on a multi-GB heap; the multiplicative term
        // keeps the trigger proportional so large but stable heaps don't
        // thrash, while small heaps (e.g. a `String#<<` loop) stay bounded.
        //
        // What is live is not known yet: the amount still counts the
        // buffers of every dead cell the sweep has not reached. The
        // trigger starts from all of it and comes down as the sweep frees
        // them (`note_swept`).
        self.malloc_live = malloc_amount();
        MALLOC_GC_THRESHOLD.store(
            malloc_trigger(self.malloc_live, self.live_after_gc),
            Ordering::Relaxed,
        );
        #[cfg(feature = "prof")]
        crate::prof::on_gc(
            kind == GcKind::Major,
            prof_start.elapsed(),
            prof_mark,
            self.mark_counter,
        );
        #[cfg(feature = "gc-debug")]
        if root.startup_flag() {
            eprintln!("#### GC End");
        }
    }

    ///
    /// Generational GC: record `ptr` (an old-generation object that now
    /// references the young generation) in the remembered set. The
    /// caller — `RValue::write_barrier` — owns the `is_old` / dedup
    /// checks, so this just appends. See `doc/gc.md`.
    ///
    pub(crate) fn remember(&mut self, ptr: std::ptr::NonNull<T>) {
        self.remembered.push(ptr);
    }

    ///
    /// Mark `ptr`: set its mark bit and, if it was not set already, queue
    /// the object for `drain_mark_queue` to scan. Nothing of the object
    /// itself is read here — only the page bitmap, which is hot — so the
    /// cache miss on its header is taken in the drain, prefetched ahead.
    /// See `doc/gc.md` §6.3.
    ///
    pub(crate) fn mark(&mut self, ptr: &T) {
        let p = ptr as *const T;
        if !self.in_arena(p) {
            self.mark_outside_arena(ptr);
            return;
        }
        if let Some(addr) = tracked_addr()
            && p as usize == addr
        {
            self.report_tracked_mark();
        }
        let page_ptr = self.get_page(p);
        let index = unsafe { (*page_ptr).get_index(p) };
        assert!(index < DATA_LEN);
        let bit_mask = 1 << (index % 64);
        let bitmap = unsafe { &mut (*page_ptr).mark_bits[index / 64] };
        if *bitmap & bit_mask != 0 {
            return;
        }
        *bitmap |= bit_mask;
        self.mark_counter += 1;
        // SAFETY: `ptr` is a live cell inside one of our pages, so the
        // address is non-null. Nothing frees it before the queue is
        // drained: sweep runs only after the mark phase, by which point
        // the queue is empty.
        self.mark_queue
            .push_back(unsafe { std::ptr::NonNull::new_unchecked(p as *mut T) });
    }

    ///
    /// `mark` for a cell that is not in the arena: a process-owned frozen
    /// string. Out of line, so that the two hash tables it looks into do
    /// not weigh on the frame of `mark`, which every reference to a heap
    /// object goes through (#3365).
    ///
    #[cold]
    #[inline(never)]
    fn mark_outside_arena(&mut self, ptr: &T) {
        let p = ptr as *const T;
        if self.tracing_external {
            if let Some(mark) = self.external.get_mut(&(p as usize)) {
                *mark = true;
            } else {
                debug_assert!(self.permanent.contains(&(p as usize)));
            }
        } else if self.marks_clear {
            // ObjectSpace's direct-reference walk uses the queue as
            // its result list. Invert the live bit just for this walk.
            if self.permanent.remove(&(p as usize))
                || self
                    .external
                    .get_mut(&(p as usize))
                    .is_some_and(std::mem::take)
            {
                self.mark_queue.push_back(std::ptr::NonNull::from(ptr));
            }
        }
    }

    /// Forensics (`MONORUBY_GC_TRACK=addr`): the tracked cell is being
    /// marked; say by whom.
    #[coverage(off)] // forensics only, uncoverable in-test
    #[cold]
    #[inline(never)]
    fn report_tracked_mark(&self) {
        eprintln!(
            "[GC-TRACK] mark hit at GC #{} ({}):\n{}",
            self.total_gc_counter,
            if self.current_kind == 0 {
                "Minor"
            } else {
                "Major"
            },
            std::backtrace::Backtrace::force_capture()
        );
    }

    ///
    /// Scan the children of every queued object until the queue runs dry
    /// — the mark phase's main loop. Children reached here are marked and
    /// queued in turn (`mark`), so one drain reaches everything the roots
    /// did not already cover. Survivors are aged and promoted here too,
    /// on the header line the scan reads anyway.
    ///
    /// Must be called after every root-marking step and before anything
    /// reads the mark bits (`remember_promoted`, `filter_remembered`,
    /// sweep).
    ///
    fn drain_mark_queue(&mut self) {
        while let Some(ptr) = self.mark_queue.pop_front() {
            // The next few entries are known already: start fetching the
            // header of the one `MARK_PREFETCH_DISTANCE` ahead so its
            // miss overlaps with the scans in between.
            if let Some(ahead) = self.mark_queue.get(MARK_PREFETCH_DISTANCE) {
                prefetch_read(ahead.as_ptr() as *const u8);
            }
            // Forensics: record the entry, so a stale edge found below
            // can name where the walk resumed from (see `mark_scanning`).
            self.mark_scanning = Some(ptr);
            let raw = ptr.as_ptr();
            // SAFETY: entries are marked cells that sweep has not run on
            // (see `mark`). No shared reference to the cell exists at this
            // point — the `&T` that queued it was dropped when `mark`
            // returned — so the header writes of promotion below are
            // unaliased. The `&T` created afterwards for `mark_children`
            // is the only one live while it runs; marking writes only the
            // allocator's bitmaps and side tables, never the object.
            unsafe {
                // A dead cell reached from a live one is a missed write
                // barrier or a stale root: abort with the forensics.
                (*raw).check_live(self);
                // Age the survivor and promote it once it has survived
                // `RGENGC_OLD_AGE` collections. Done here, on the header
                // line the scan is about to read anyway, rather than in a
                // second pass over every survivor after the mark. Only
                // the promoted are collected — for the remember-on-promote
                // check in `remember_promoted`, which must run after all
                // of this cycle's promotions are visible. Already-old
                // objects reached by a major are left alone.
                if self.promoting && (*raw).is_promotable() {
                    let page_ptr = self.get_page(raw);
                    let index = (*page_ptr).get_index(raw);
                    let bit_mask = 1 << (index % 64);
                    let already_old =
                        self.major_mark && (*page_ptr).old_bits[index / 64] & bit_mask != 0;
                    if !already_old && (*raw).age_and_check_promote() {
                        (*page_ptr).old_bits[index / 64] |= bit_mask;
                        (*raw).promote_to_old();
                        self.old_count += 1;
                        self.promoted.push(raw);
                    }
                }
                (*raw).mark_children(self);
            }
        }
        self.mark_scanning = None;
    }

    ///
    /// Scan what the root's `clear_weak_refs` marked: the objects that
    /// died in this collection and are kept until their finalizers have
    /// run. They are not aged (`promoting` is off by then), so the next
    /// collection of their generation frees them.
    ///
    pub(crate) fn scan_resurrected(&mut self) {
        self.drain_mark_queue();
    }

    ///
    /// The objects that `visit` marks, each once and in the order it marks
    /// them, without marking them: what one object, or one table of the
    /// roots, refers to (`ObjectSpace.reachable_objects_from`).
    ///
    /// `visit` runs the code of the mark phase, so nothing has to list the
    /// references of each type a second time; the queue is taken before
    /// anything is scanned. The mark bits serve the pending sweep and the
    /// next collection sets them anew, so with the sweep finished they are
    /// free: they are cleared for the first call after a collection, and
    /// each call takes back the ones it set.
    ///
    pub(crate) fn collect_marked(
        &mut self,
        visit: impl FnOnce(&mut Self),
    ) -> Vec<std::ptr::NonNull<T>> {
        debug_assert!(self.mark_queue.is_empty());
        self.finish_sweep();
        let live_count = self.mark_counter;
        if !self.marks_clear {
            self.clear_mark();
            self.marks_clear = true;
        }
        // Every table is to be looked at, also those a minor collection
        // may skip (`is_full_mark`).
        let major_mark = std::mem::replace(&mut self.major_mark, true);
        visit(self);
        self.major_mark = major_mark;
        let found: Vec<_> = self.mark_queue.drain(..).collect();
        for ptr in &found {
            if !self.in_arena(ptr.as_ptr()) {
                let addr = ptr.as_ptr() as usize;
                if let Some(mark) = self.external.get_mut(&addr) {
                    *mark = true;
                } else {
                    self.permanent.insert(addr);
                }
                continue;
            }
            let page_ptr = self.get_page(ptr.as_ptr());
            // SAFETY: `mark` put a cell of one of our pages here.
            unsafe {
                let index = (*page_ptr).get_index(ptr.as_ptr());
                (*page_ptr).mark_bits[index / 64] &= !(1 << (index % 64));
            }
        }
        self.mark_counter = live_count;
        found
    }

    ///
    /// The queue entry whose scan is in progress, or `None` when the walk
    /// is still in the root set. Used only to report the ancestry the
    /// deferral cut out of the backtrace when marking reaches a dead cell.
    ///
    #[coverage(off)] // only read from the abort path, uncoverable in-test
    pub(crate) fn mark_referrer(&self) -> Option<std::ptr::NonNull<T>> {
        self.mark_scanning
    }

    ///
    /// Post-mark pass over this cycle's promoted objects (aged and
    /// promoted during `drain_mark_queue`): classify each as remembered or
    /// barrier-armed.
    ///
    fn remember_promoted(&mut self) {
        let promoted = std::mem::take(&mut self.promoted);
        // Remember-on-promote. A freshly promoted object that still
        // references the young generation is added to the remembered set
        // (covering old→young edges that predate the write barrier); one
        // with only old children is left "armed" so a future young store
        // takes the barrier. Runs after the mark, so every promotion of
        // this cycle is visible: an object promoted before its
        // (same-cycle) children is not needlessly remembered.
        for p in promoted {
            if unsafe { (*p).young_child_exists(self) } {
                unsafe { (*p).enter_remembered() };
                self.remembered
                    .push(unsafe { std::ptr::NonNull::new_unchecked(p) });
            } else {
                unsafe { (*p).arm_barrier() };
            }
        }
    }

    ///
    ///
    /// Whether the mark phase now running has to re-mark everything.
    ///
    /// True for a major (its `clear_mark` zeroed every mark bit) and for the
    /// `gc-verify` re-mark, which does the same. False for a minor, whose
    /// bits are seeded from the old generation — which is what lets
    /// `Store::mark` skip the metadata entries it knows hold only old
    /// values.
    ///
    pub(crate) fn is_full_mark(&self) -> bool {
        self.major_mark
    }

    /// Whether `ptr` belongs to the old generation (its `old_bits` is set).
    /// Used by `young_child_exists` for the remember-on-promote check.
    ///
    pub(crate) fn is_old(&self, ptr: &T) -> bool {
        if !self.in_arena(ptr) {
            return true;
        }
        let ptr = ptr as *const T;
        let page_ptr = self.get_page(ptr);
        let index = unsafe { (*page_ptr).get_index(ptr) };
        let bit_mask = 1 << (index % 64);
        unsafe { (*page_ptr).old_bits[index / 64] & bit_mask != 0 }
    }

    ///
    /// Forensics (stale-object reports): scan every heap cell's raw words
    /// for `addr` and return each holder cell's address together with its
    /// `(marked, old, remembered)` status. A holder that is `old` but not
    /// `remembered` is the signature of a missed write barrier. Linear in
    /// heap size; only called right before a stale-object panic.
    ///
    pub(crate) fn find_holders(&self, addr: usize) -> Vec<(usize, bool, bool, bool)> {
        let words = std::mem::size_of::<T>() / std::mem::size_of::<usize>();
        let mut out = Vec::new();
        let mut scan_page = |page: &Page<T>, len: usize| {
            for index in 0..len {
                let cell = page.get_cell(index) as usize;
                if cell == addr {
                    continue;
                }
                // SAFETY: forensics-only raw read of an initialized heap
                // cell (free-list cells are initialized too — their header
                // holds the next-pointer).
                let hit =
                    (0..words).any(|w| unsafe { (cell as *const usize).add(w).read() } == addr);
                if hit {
                    let bit = 1u64 << (index % 64);
                    let marked = page.mark_bits[index / 64] & bit != 0;
                    let old = page.old_bits[index / 64] & bit != 0;
                    let remembered = self.remembered.iter().any(|r| r.as_ptr() as usize == cell);
                    out.push((cell, marked, old, remembered));
                }
            }
        };
        for page in &self.pages {
            scan_page(unsafe { page.as_ref() }, DATA_LEN);
        }
        scan_page(unsafe { self.current_page.as_ref() }, self.used_in_current);
        out
    }
}

impl<T: GCBox> Allocator<T> {
    ///
    /// Clear all mark bitmaps.
    ///
    fn clear_mark(&mut self) {
        unsafe {
            self.current_page.as_mut().clear_bits();
            self.pages
                .iter_mut()
                .for_each(|heap| heap.as_mut().clear_bits());
        }
        self.mark_counter = 0;
    }

    ///
    /// Major GC: re-classify the surviving remembered set, dropping the
    /// entries that no longer reference the young generation (their
    /// children died, or were promoted by this very cycle) and arming
    /// their barrier again.
    ///
    /// This is the major-GC counterpart of the self-cleaning built into
    /// `mark_remembered`, and it is what keeps the set from growing
    /// monotonically now that a major no longer rebuilds it from
    /// scratch. Its cost is proportional to the remembered set — the
    /// live old→young edges — not to the whole old generation, which is
    /// exactly what the old rebuild-everything path cost.
    ///
    /// Must run after `remember_promoted` (so this cycle's promotions are
    /// visible) and after `filter_remembered` (so every entry is live).
    /// Marking is complete, so every child of a live old object is live
    /// too: reading them before sweep is sound.
    ///
    fn reclassify_remembered(&mut self) {
        if self.remembered.is_empty() {
            return;
        }
        let remembered = std::mem::take(&mut self.remembered);
        let mut kept = Vec::with_capacity(remembered.len());
        for ptr in remembered {
            // SAFETY: entries are live (dead ones were just filtered out)
            // and sweep has not run, so the cell is valid here.
            if unsafe { ptr.as_ref().young_child_exists(self) } {
                kept.push(ptr);
            } else {
                unsafe { (*ptr.as_ptr()).arm_barrier() };
            }
        }
        self.remembered = kept;
    }

    ///
    /// Seed `mark_bits` from `old_bits` on every page (minor GC): old
    /// objects start out marked, so they are neither re-traversed nor
    /// swept. See `doc/gc.md`.
    ///
    fn seed_marks(&mut self) {
        unsafe {
            self.current_page.as_mut().seed_mark_from_old();
            self.pages
                .iter_mut()
                .for_each(|heap| heap.as_mut().seed_mark_from_old());
        }
        self.mark_counter = 0;
    }

    ///
    /// Minor GC: mark the young children of every remembered (old)
    /// object. The old objects are already (seed-)marked, so we must
    /// reach their children explicitly. (Empty until promotion lands.)
    ///
    fn mark_remembered(&mut self) {
        // Take the set out so the marking closure can borrow `self`
        // mutably; marking never mutates the remembered set (the write
        // barrier is not invoked during GC), so a snapshot is sound.
        let remembered = std::mem::take(&mut self.remembered);
        let mut kept = Vec::with_capacity(remembered.len());
        for ptr in remembered {
            // SAFETY: remembered entries are live old objects (kept
            // marked across the cycle; dead ones are dropped in
            // `filter_remembered` before sweep frees them).
            self.mark_scanning = Some(ptr);
            unsafe { ptr.as_ref().mark_children(self) };
            self.mark_scanning = None;
            // Self-clean: keep the entry only while it still references a
            // young object. Once all its children have themselves been
            // promoted, it no longer needs scanning — dropping it keeps
            // the remembered set (and thus minor GC cost) proportional to
            // the live old→young edges, not to every object ever promoted
            // with a then-young child. See `doc/gc.md`.
            if unsafe { ptr.as_ref().young_child_exists(self) } {
                kept.push(ptr);
            } else {
                // No young children left: drop from the set and re-arm, so
                // a future young store takes the barrier again.
                unsafe { (*ptr.as_ptr()).arm_barrier() };
            }
        }
        self.remembered = kept;
    }

    ///
    /// Drop remembered-set entries that are not marked this cycle (they
    /// are about to be swept). Surviving entries are retained. Must run
    /// after marking and before sweep.
    ///
    fn filter_remembered(&mut self) {
        if self.remembered.is_empty() {
            return;
        }
        let mut remembered = std::mem::take(&mut self.remembered);
        // SAFETY: every entry still points at a valid (not-yet-swept)
        // cell at this point in the cycle.
        remembered.retain(|ptr| self.is_marked(unsafe { ptr.as_ref() }));
        self.remembered = remembered;
    }

    ///
    /// Test whether `ptr` is marked in the current cycle (read-only;
    /// does not set the bit).
    ///
    /// Whether `ptr`'s mark bit is set for the collection in progress.
    /// Weak references read this between the mark and the sweep to tell
    /// a survivor from a corpse.
    pub(crate) fn is_marked_ref(&self, ptr: &T) -> bool {
        self.is_marked(ptr)
    }

    fn is_marked(&self, ptr: &T) -> bool {
        if !self.in_arena(ptr) {
            let addr = ptr as *const T as usize;
            return self.permanent.contains(&addr) || self.external.get(&addr) == Some(&true);
        }
        let ptr = ptr as *const T;
        let page_ptr = self.get_page(ptr);
        let index = unsafe { (*page_ptr).get_index(ptr) };
        let bit_mask = 1 << (index % 64);
        unsafe { (*page_ptr).mark_bits[index / 64] & bit_mask != 0 }
    }

    ///
    /// The sweep half of a collection, run right after the mark. It
    /// decides everything the mark bits say — which cells died, which
    /// pages died whole, what leaves the old generation — but reclaims
    /// only the page bump allocation is carving out of. The rest is left
    /// to the allocator (`lazy_sweep_step`), so the pause is the mark
    /// plus one page, however much of the heap died. CRuby sweeps lazily
    /// for the same reason.
    ///
    /// - A page whose cells all died leaves `pages` for
    ///   `salvage_pending`; its cells are dropped when the page is
    ///   needed again.
    /// - A page with a dead cell goes on `unswept`.
    /// - A page whose cells all survived needs no sweep at all.
    ///
    /// Either way the old-generation bits of the dead cells are retired
    /// here, so `old_count` (and the major trigger computed from it) is
    /// exact the moment the collection ends.
    ///
    fn prepare_sweep(&mut self) {
        /// Retire the old-generation bits of the dead cells in one
        /// bitmap word, returning how many there were.
        ///
        /// A dead cell goes on the free list and is handed out again as a
        /// fresh *young* object, so its `old_bits` entry must not
        /// survive it: a stale bit would seed-mark the reused cell in the
        /// next minor GC, which would then never scan the new object's
        /// children. Now that a major keeps `old_bits`, this is where
        /// dead old cells leave both the bitmap and `old_count`.
        #[inline]
        fn retire_dead_old(old: &mut u64, live: u64) -> usize {
            let dead_old = *old & !live;
            if dead_old == 0 {
                return 0;
            }
            *old &= live;
            dead_old.count_ones() as usize
        }

        debug_assert!(self.sweep_cursor == self.unswept.len());
        let mut demoted = 0;
        let mut unswept = std::mem::take(&mut self.unswept);
        unswept.clear();
        let mut unswept_free = 0;
        let mut salvaged = std::mem::take(&mut self.salvage_pending);
        let before = salvaged.len();
        let mut live_cells = 0;
        self.pages.retain_mut(|pref| {
            // SAFETY: every page in `pages` is live and owned.
            let page = unsafe { pref.as_mut() };
            let mut live = 0;
            for w in 0..SIZE - 1 {
                let map = page.mark_bits[w];
                demoted += retire_dead_old(&mut page.old_bits[w], map);
                live += map.count_ones() as usize;
            }
            live_cells += live;
            if live == 0 {
                page.sweep_pending = true;
                salvaged.push_back(*pref);
                #[cfg(feature = "gc-debug")]
                eprintln!("salvage: {:?}", page);
                return false;
            }
            if live < DATA_LEN {
                page.sweep_pending = true;
                unswept.push(*pref);
                unswept_free += DATA_LEN - live;
            }
            true
        });
        self.live_after_gc = live_cells;
        self.total_freed_pages += salvaged.len() - before;
        self.salvage_pending = salvaged;
        self.unswept = unswept;
        self.sweep_cursor = 0;
        self.unswept_free = unswept_free;

        // The previous cycle's free list is dropped: every cell on it is
        // unmarked, so it is linked again when its page is swept.
        self.free = None;
        self.free_list_count = 0;

        // The current page is swept now. Bump allocation keeps carving
        // out of it after the collection, and the cells it hands out
        // would read as garbage to a later sweep of the page.
        assert!(self.used_in_current <= DATA_LEN);
        let mut anchor = T::new_invalid();
        let mut head = (&mut anchor) as *mut T;
        let mut log = free_log_enabled().then(Vec::new);
        let i = self.used_in_current / 64;
        let bit = self.used_in_current % 64;
        // SAFETY: `current_page` is live and owned.
        let page = unsafe { self.current_page.as_mut() };
        let first = page.get_first_cell();
        let mut c = 0;
        let mut freed = 0;
        for w in 0..i {
            let map = page.mark_bits[w];
            demoted += retire_dead_old(&mut page.old_bits[w], map);
            // SAFETY: word `w` covers cells `w * 64 ..` of the page.
            let base = unsafe { first.add(w * 64) };
            if let Some(log) = &mut log {
                log_swept(64, map, base, log);
            }
            sweep_bits(64, map, base, &mut head, &mut c, &mut freed);
        }
        if i < SIZE - 1 {
            let map = page.mark_bits[i];
            // Cells at or past `used_in_current` have never been handed
            // out, so their old bits are clear and the whole-word mask is
            // as accurate as the partial sweep below it.
            demoted += retire_dead_old(&mut page.old_bits[i], map);
            // SAFETY: as above.
            let base = unsafe { first.add(i * 64) };
            if let Some(log) = &mut log {
                log_swept(bit, map, base, log);
            }
            sweep_bits(bit, map, base, &mut head, &mut c, &mut freed);
        }
        debug_assert!(demoted <= self.old_count);
        self.old_count = self.old_count.saturating_sub(demoted);
        // SAFETY: `head` is the anchor or the last cell just linked; the
        // list ends there.
        unsafe { (*head).set_next_none() };
        self.free = anchor.next();
        self.free_list_count = c;
        self.total_freed_objects += freed;
        self.flush_free_log(log);
        if self.unswept.is_empty() {
            self.on_sweep_complete();
        }
        self.release_excess_free_pages();
    }

    ///
    /// Sweep one page of `unswept`: link its unmarked cells, dropping
    /// what they hold, onto the free list.
    ///
    fn sweep_page(&mut self, mut pref: PageRef<T>) {
        let held = thread_malloc_net();
        let mut anchor = T::new_invalid();
        let mut head = (&mut anchor) as *mut T;
        let mut log = free_log_enabled().then(Vec::new);
        let mut c = 0;
        let mut freed = 0;
        // SAFETY: a page on `unswept` is in `pages`: live and owned.
        let page = unsafe { pref.as_mut() };
        debug_assert!(page.sweep_pending);
        let first = page.get_first_cell();
        // A dead cell's line is rarely in the cache (nothing has read it
        // since it died), and the miss, not the handful of instructions
        // per cell, is what a sweep costs. The bitmap names the cells of
        // the next word before the loop gets there, so their misses are
        // started one word ahead and overlap with this word's work.
        prefetch_dead(page.mark_bits[0], first);
        for w in 0..SIZE - 1 {
            let map = page.mark_bits[w];
            // SAFETY: word `w` covers cells `w * 64 ..` of the page.
            let base = unsafe { first.add(w * 64) };
            if let Some(log) = &mut log {
                log_swept(64, map, base, log);
            }
            if w + 1 < SIZE - 1 {
                prefetch_dead(page.mark_bits[w + 1], base.wrapping_add(64));
            }
            sweep_bits(64, map, base, &mut head, &mut c, &mut freed);
        }
        page.sweep_pending = false;
        if c != 0 {
            // `head` is the page's last free cell: the list so far
            // follows it.
            // SAFETY: `head` is a cell of this page just linked.
            unsafe {
                match self.free {
                    Some(next) => (*head).set_next(next.as_ptr()),
                    None => (*head).set_next_none(),
                }
            }
            self.free = anchor.next();
        }
        self.free_list_count += c;
        debug_assert!(c <= self.unswept_free);
        self.unswept_free -= c;
        self.total_freed_objects += freed;
        self.flush_free_log(log);
        self.note_swept(held);
    }

    /// Whether the last collection's garbage still has pages to sweep.
    pub(crate) fn sweep_pending(&self) -> bool {
        self.sweep_cursor < self.unswept.len()
    }

    /// Whether any garbage a collection found is still unreclaimed: a
    /// page waiting for its sweep, or an all-dead page still holding its
    /// cells.
    pub(crate) fn garbage_pending(&self) -> bool {
        self.sweep_pending() || !self.salvage_pending.is_empty()
    }

    ///
    /// The allocator's share of the sweep: the free list is empty, so
    /// sweep pages until one gives back a cell.
    ///
    #[cold]
    #[inline(never)]
    fn lazy_sweep_step(&mut self) {
        #[cfg(feature = "prof")]
        let _phase = crate::prof::phase(crate::prof::Phase::Gc);
        let started = self.sweep_clock();
        while self.free.is_none() && self.sweep_cursor < self.unswept.len() {
            let page = self.unswept[self.sweep_cursor];
            self.sweep_cursor += 1;
            self.sweep_page(page);
        }
        if !self.sweep_pending() {
            self.on_sweep_complete();
        }
        self.account_sweep_time(started);
    }

    ///
    /// Sweep every page the last collection left unswept. A collection
    /// does this first, since it is about to reset the mark bits the
    /// pending sweep reads, and so does anything that walks the heap's
    /// cells (`for_each_live`): an unswept dead cell still has a live
    /// header.
    ///
    pub(crate) fn finish_sweep(&mut self) {
        if !self.sweep_pending() {
            return;
        }
        #[cfg(feature = "prof")]
        let _phase = crate::prof::phase(crate::prof::Phase::Gc);
        let started = self.sweep_clock();
        while self.sweep_cursor < self.unswept.len() {
            let page = self.unswept[self.sweep_cursor];
            self.sweep_cursor += 1;
            self.sweep_page(page);
        }
        self.on_sweep_complete();
        self.account_sweep_time(started);
    }

    ///
    /// `GC.start(immediate_sweep: true)`: finish the sweep and drop the
    /// cells of every all-dead page too, so the collection has given
    /// back everything it found dead by the time `GC.start` returns.
    ///
    pub(crate) fn complete_sweep(&mut self) {
        self.finish_sweep();
        self.drop_salvage_pending();
    }

    /// Drop the cells of every all-dead page still holding them, and
    /// keep the pages for reuse (or release them past the reserve).
    fn drop_salvage_pending(&mut self) {
        if self.salvage_pending.is_empty() {
            return;
        }
        #[cfg(feature = "prof")]
        let _phase = crate::prof::phase(crate::prof::Phase::Gc);
        let started = self.sweep_clock();
        while let Some(page) = self.salvage_pending.pop_front() {
            self.drop_pending_page(page);
            self.free_pages.push_back(page);
        }
        self.release_excess_free_pages();
        self.account_sweep_time(started);
    }

    /// Drop the cells of an all-dead page taken off `salvage_pending`.
    fn drop_pending_page(&mut self, mut page: PageRef<T>) {
        // SAFETY: a salvaged page is owned and no live object is on it.
        let page = unsafe { page.as_mut() };
        debug_assert!(page.sweep_pending);
        let held = thread_malloc_net();
        self.total_freed_objects += page.drop_inner_cells();
        page.sweep_pending = false;
        self.note_swept(held);
    }

    /// The sweep of the last collection is done: every dead cell it
    /// found is back on the free list (or on an all-dead page).
    fn on_sweep_complete(&mut self) {
        debug_assert_eq!(self.unswept_free, 0);
        self.unswept.clear();
        self.sweep_cursor = 0;
        self.unswept_free = 0;
    }

    /// A page's dead cells were just dropped; `held` is
    /// [`thread_malloc_net`] from before. What that freed was garbage in
    /// the amount the collection set the malloc trigger from, so the
    /// trigger comes down with it (never up), and is what an eager sweep
    /// would have set once the last page is done.
    ///
    /// Reading the amount itself when the sweep completes does not do
    /// this. The sweep advances only as fast as the program allocates
    /// cells, so by then the buffers it freed have been replaced by as
    /// many new ones, the amount is where the collection left it, and
    /// the trigger stays at one and a half times live *plus garbage*: a
    /// loop of short-lived Strings held ~190 MB of dead buffers (#2581).
    fn note_swept(&mut self, held: isize) {
        let freed = held - thread_malloc_net();
        if freed > 0 {
            self.malloc_live = self.malloc_live.saturating_sub(freed as usize);
            MALLOC_GC_THRESHOLD.fetch_min(
                malloc_trigger(self.malloc_live, self.live_after_gc),
                Ordering::Relaxed,
            );
        }
    }

    /// The start of a stretch of sweeping done outside the collection's
    /// pause, when anyone counts it: `GC.measure_total_time`, or the
    /// profiler.
    fn sweep_clock(&self) -> Option<std::time::Instant> {
        #[cfg(feature = "prof")]
        let on = self.measure_time || crate::prof::counts_gc();
        #[cfg(not(feature = "prof"))]
        let on = self.measure_time;
        on.then(std::time::Instant::now)
    }

    /// Count a stretch of sweeping done outside the collection's pause
    /// as GC time, as CRuby counts its lazy sweep.
    fn account_sweep_time(&mut self, started: Option<std::time::Instant>) {
        if let Some(t) = started {
            let ns = t.elapsed().as_nanos() as u64;
            if self.measure_time {
                self.gc_time_ns += ns;
                self.sweep_time_ns += ns;
            }
            #[cfg(feature = "prof")]
            crate::prof::on_lazy_sweep(ns);
        }
    }

    /// The salvaged pages kept resident: see [`FREE_PAGE_RESERVE_FRACTION`].
    fn free_page_reserve(&self) -> usize {
        (self.page_count() / FREE_PAGE_RESERVE_FRACTION)
            .max(FREE_PAGE_RESERVE_MIN)
            .max(self.gc_trigger_pages() as usize)
    }

    /// Hand every salvaged page beyond the reserve back to the OS. The
    /// pages stay in the arena (on `released_pages`) and come back into
    /// service after the resident ones are used up. Pages whose cells
    /// were dropped already go first; an all-dead page still holding its
    /// cells drops them on the way.
    fn release_excess_free_pages(&mut self) {
        let reserve = self.free_page_reserve();
        while self.free_pages.len() + self.salvage_pending.len() > reserve {
            let page = match self.free_pages.pop_back() {
                Some(page) => page,
                None => {
                    let page = self.salvage_pending.pop_back().unwrap();
                    self.drop_pending_page(page);
                    page
                }
            };
            release_page(page);
            self.released_pages.push_back(page);
            self.total_released_pages += 1;
        }
    }

    /// A salvaged page for reuse: an all-dead page still holding its
    /// cells first (dropping them now frees what they hold), then a
    /// resident one, else one that was released to the OS (its memory
    /// is reclaimed on the way).
    fn take_free_page(&mut self) -> Option<PageRef<T>> {
        if let Some(page) = self.salvage_pending.pop_front() {
            self.drop_pending_page(page);
            return Some(page);
        }
        if let Some(page) = self.free_pages.pop_front() {
            return Some(page);
        }
        let page = self.released_pages.pop_front()?;
        reclaim_page(page);
        Some(page)
    }

    /// Record the cells a sweep just freed in the forensics ring buffer.
    fn flush_free_log(&mut self, log: Option<Vec<usize>>) {
        if let Some(log) = log {
            let gc = self.total_gc_counter as u32;
            let kind = self.current_kind;
            for addr in log {
                self.push_free_log(addr, gc, kind);
            }
        }
    }

    /// Append one freed-slot record to the forensics ring buffer.
    fn push_free_log(&mut self, addr: usize, gc: u32, kind: u8) {
        if tracked_addr() == Some(addr) {
            eprintln!("[GC-TRACK] freed by sweep of GC #{gc} (kind {kind})");
        }
        if self.free_log.len() < FREE_LOG_CAP {
            self.free_log.push((addr, gc, kind, false));
        } else {
            self.free_log[self.free_log_pos] = (addr, gc, kind, false);
            self.free_log_pos = (self.free_log_pos + 1) % FREE_LOG_CAP;
        }
    }

    /// Most recent forensics record for `addr` (see `free_log`), plus the
    /// current GC counter for "how long ago" context.
    pub(crate) fn lookup_free_log(&self, addr: usize) -> Option<(u32, u8)> {
        let newest = self
            .free_log
            .iter()
            .filter(|(a, ..)| *a == addr)
            .max_by_key(|(_, gc, ..)| *gc)?;
        Some((newest.1, newest.2))
    }

    /// Current value of the GC cycle counter (forensics context).
    pub(crate) fn gc_counter(&self) -> usize {
        self.total_gc_counter
    }

    #[inline]
    fn in_arena(&self, ptr: *const T) -> bool {
        (ptr as usize).wrapping_sub(self.arena_base.as_ptr() as usize)
            < self.arena_pages * ALLOC_SIZE
    }

    fn get_page(&self, ptr: *const T) -> *mut Page<T> {
        let page_ptr: *mut Page<T> = (ptr as usize & !(ALLOC_SIZE - 1)) as _;

        #[cfg(feature = "gc-debug")]
        {
            if self.current_page.as_ptr() != page_ptr
                && self.pages.iter().all(|heap| heap.as_ptr() != page_ptr)
            {
                eprintln!("dump heap pages");
                self.pages.iter().for_each(|x| eprintln!("{:?}", x));
                eprintln!("{:?}", self.current_page);
                panic!("The ptr is not in heap pages. {:?}", ptr);
            };
        }

        page_ptr
    }
}

// For debug
#[cfg(feature = "gc-debug")]
impl<T: GCBox> Allocator<T> {
    fn check_free_list(&self) -> usize {
        let mut c = 0;
        let mut free = self.free;
        while let Some(f) = free {
            let p = f.as_ptr();
            self.get_page(p);
            free = unsafe { (*p).next() };
            c += 1;
        }
        c
    }

    /*fn print_bits(&self, bitmap: &[u64; SIZE - 1]) {
        let mut i = 0;
        bitmap.iter().for_each(|m| {
            eprint!("{:016x} ", m.reverse_bits());
            if i % 8 == 7 {
                eprintln!();
            }
            i += 1;
        });
    }*/

    /*pub(crate) fn print_mark(&self) {
        self.pages.iter().for_each(|pinfo| {
            self.print_bits(pinfo.mark_bits());
            eprintln!("\n");
        });
        self.print_bits(self.current.mark_bits());
        eprintln!("\n");
        eprintln!(
            "GC Info----------------------------------------------------------------------------"
        );
        eprintln!(
            "active pages: {} free pages:{}",
            self.pages.len() + 1,
            self.free_pages.len(),
        );
        assert_eq!(self.free_list_count, self.check_free_list());
        eprintln!(
            "free list:{} allocated:{}  used in current page:{}",
            self.free_list_count, self.allocated, self.used_in_current
        );
    }*/
}

/// Hand a whole, all-dead page back to the OS while keeping its address
/// range in the arena. Linux drops the pages outright (`MADV_DONTNEED`:
/// RSS falls now, a later touch faults in zero pages); macOS is told they
/// are reusable (`MADV_FREE_REUSABLE`, the form whose accounting also
/// lowers RSS immediately). Other platforms keep the page resident. The
/// page is a whole `ALLOC_SIZE`-aligned block, so the advice covers
/// exactly its cells and bitmaps.
fn release_page<T>(page: PageRef<T>) {
    #[cfg(target_os = "linux")]
    let advice = libc::MADV_DONTNEED;
    #[cfg(target_os = "macos")]
    let advice = libc::MADV_FREE_REUSABLE;
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    {
        let _ = page;
        return;
    }
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    // SAFETY: `page` is an `ALLOC_SIZE`-aligned, `ALLOC_SIZE`-sized block
    // of the arena mapping that no live object references (every cell was
    // dropped by `drop_inner_cells` and none is on the free list).
    // Advice failing only means the memory stays resident.
    unsafe {
        let _ = libc::madvise(page.as_ptr() as *mut libc::c_void, ALLOC_SIZE, advice);
    }
}

/// The counterpart of [`release_page`] when a released page re-enters
/// service. Linux needs nothing (the first touch faults the pages back
/// in); macOS wants `MADV_FREE_REUSE` so its accounting counts them again.
fn reclaim_page<T>(page: PageRef<T>) {
    #[cfg(target_os = "macos")]
    // SAFETY: as in `release_page`; the page is about to be re-initialised.
    unsafe {
        let _ = libc::madvise(
            page.as_ptr() as *mut libc::c_void,
            ALLOC_SIZE,
            libc::MADV_FREE_REUSE,
        );
    }
    #[cfg(not(target_os = "macos"))]
    let _ = page;
}

/// Sweep the first `bit` cells of one bitmap word, whose first cell is
/// `base`: each unmarked cell is released (which does nothing to a cell
/// that is free already) and linked after `*head`. `c` counts the cells
/// linked, `freed` the ones that held an object until now.
///
/// Only the unmarked cells are visited, and each costs one store: the
/// link written into the cell before it. The last cell linked is left
/// with its old header, so the caller must end the list at `*head`.
#[inline(always)]
pub(crate) fn sweep_bits<T: GCBox>(
    bit: usize,
    map: u64,
    base: *mut T,
    head: &mut *mut T,
    c: &mut usize,
    freed: &mut usize,
) {
    debug_assert!(bit <= 64);
    let mut dead = if bit == 64 {
        !map
    } else {
        !map & ((1u64 << bit) - 1)
    };
    *c += dead.count_ones() as usize;
    while dead != 0 {
        let i = dead.trailing_zeros() as usize;
        dead &= dead - 1;
        // SAFETY: `base.add(i)` is a cell of the page being swept and
        // `*head` the cell linked before it (or the anchor).
        unsafe {
            let cell = base.add(i);
            *freed += (*cell).release() as usize;
            (**head).set_next(cell);
            *head = cell;
        }
    }
}

/// Start fetching the cache line of every unmarked cell of one bitmap
/// word whose first cell is `base`, ahead of [`sweep_bits`] on the same
/// word. One word ahead measured best (lee's sweep 67 -> 54 ms, rubykon's
/// 277 -> 259 ms; two to eight words ahead gave back part of that).
#[inline(always)]
fn prefetch_dead<T>(map: u64, base: *mut T) {
    let mut dead = !map;
    while dead != 0 {
        let i = dead.trailing_zeros() as usize;
        dead &= dead - 1;
        prefetch_read(base.wrapping_add(i) as *const u8);
    }
}

/// The addresses [`sweep_bits`] links for the same arguments, for the
/// forensics log (`free_log_enabled`): kept out of the sweep's loop.
#[cold]
pub(crate) fn log_swept<T>(bit: usize, map: u64, base: *mut T, log: &mut Vec<usize>) {
    for i in 0..bit {
        if map >> i & 1 == 0 {
            log.push(base.wrapping_add(i) as usize);
        }
    }
}

///
/// Heap page struct.
///
/// Single page occupies `ALLOC_SIZE` bytes in memory.
/// This struct contains 64 * (`SIZE` - 1) `GCBox` cells, and bitmap (`SIZE` - 1 bytes each) for marking phase.
///
struct Page<T> {
    data: [T; DATA_LEN],
    mark_bits: [u64; SIZE - 1],
    /// Generational GC: bitmap of old-generation cells, parallel to
    /// `mark_bits`. Reserved here so the page layout is fixed up front;
    /// it is populated and consulted once minor GC lands (see
    /// `doc/gc.md`). Adding it must keep
    /// `size_of::<Page<T>>() <= ALLOC_SIZE` (asserted in `Allocator::new`).
    old_bits: [u64; SIZE - 1],
    /// The page is waiting for its lazy sweep (on `Allocator::unswept`,
    /// or all dead on `Allocator::salvage_pending`): its unmarked cells
    /// are garbage that has not been dropped yet. See
    /// [`is_unswept_garbage`].
    sweep_pending: bool,
}

impl<T: GCBox> std::fmt::Debug for Page<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Page")
    }
}

type PageRef<T> = std::ptr::NonNull<Page<T>>;

impl<T: GCBox> Page<T> {
    ///
    /// Drop all T in the page.
    ///
    fn drop_inner_cells(&self) -> usize {
        let mut freed = 0;
        let mut ptr = self.get_first_cell();
        for _ in 0..DATA_LEN {
            // SAFETY: `ptr` walks the page's own cells. A released cell
            // is not linked anywhere (the page is reused whole), so its
            // header is cleared here: it must not read as an object.
            unsafe {
                if (*ptr).release() {
                    (*ptr).set_next_none();
                    freed += 1;
                }
            };
            ptr = unsafe { ptr.add(1) };
        }
        freed
    }

    ///
    /// Reset the page's generation state as it (re-)enters service: a
    /// fresh arena page is uninitialised, and a salvaged one may carry
    /// stale old bits, which would seed-mark a reused cell in the next
    /// minor GC. (`mark_bits` is reset by the next major clear / minor
    /// seed, and read before that only while `sweep_pending` is set.)
    ///
    fn enter_service(&mut self) {
        self.clear_old_bits();
        self.sweep_pending = false;
    }

    ///
    /// Get a raw pointer of T with `index`.
    ///
    fn get_cell(&self, index: usize) -> *mut T {
        &self.data[index] as *const _ as *mut _
    }

    ///
    /// Get a raw pointer of the first T in the page.
    ///
    fn get_first_cell(&self) -> *mut T {
        self.get_cell(0)
    }

    fn get_index(&self, ptr: *const T) -> usize {
        unsafe { ptr.offset_from(self.get_first_cell()) as usize }
    }

    ///
    /// Clear marking bitmap.
    ///
    fn clear_bits(&mut self) {
        self.mark_bits.iter_mut().for_each(|e| *e = 0)
    }

    ///
    /// Clear old-generation bitmap. Used by a major GC, which demotes
    /// every object back to a collection candidate. Reserved for the
    /// generational GC phases; see `doc/gc.md`.
    ///
    fn clear_old_bits(&mut self) {
        self.old_bits.iter_mut().for_each(|e| *e = 0)
    }

    ///
    /// Seed the mark bitmap from the old-generation bitmap (minor GC):
    /// every old cell starts out marked. See `doc/gc.md`.
    ///
    fn seed_mark_from_old(&mut self) {
        self.mark_bits.copy_from_slice(&self.old_bits);
    }

    ///
    /// Number of old-generation cells in this page (popcount of `old_bits`).
    ///
    #[cfg(any(feature = "gc-log", feature = "gc-debug"))]
    fn old_count(&self) -> usize {
        self.old_bits.iter().map(|w| w.count_ones() as usize).sum()
    }
}

#[cfg(all(test, target_os = "linux"))]
mod arena_reservation_tests {
    use super::{ALLOC_SIZE, reserve_arena};

    /// The kernel's flags for the mapping containing `addr`, as
    /// `/proc/self/smaps` reports them (`nr` = `MAP_NORESERVE`, `ac` =
    /// accounted against the commit limit).
    fn vm_flags(addr: usize) -> String {
        let smaps = std::fs::read_to_string("/proc/self/smaps").unwrap();
        let mut here = false;
        for line in smaps.lines() {
            if let Some((range, _)) = line.split_once(' ')
                && let Some((lo, hi)) = range.split_once('-')
                && let (Ok(lo), Ok(hi)) =
                    (usize::from_str_radix(lo, 16), usize::from_str_radix(hi, 16))
            {
                here = (lo..hi).contains(&addr);
            }
            if here && let Some(flags) = line.strip_prefix("VmFlags:") {
                return flags.trim().to_string();
            }
        }
        panic!("no mapping contains {addr:#x}");
    }

    /// The arena must stay out of the commit accounting — see
    /// `reserve_arena` for what breaks otherwise (`fork` stops working).
    /// Linux-only: this is the only place the property is observable.
    #[test]
    fn the_arena_is_not_overcommit_accounted() {
        let size = ALLOC_SIZE * 4;
        let base = reserve_arena(size, ALLOC_SIZE);
        let flags = vm_flags(base as usize);
        assert!(
            flags.split_whitespace().any(|f| f == "nr"),
            "arena mapping is missing MAP_NORESERVE; VmFlags: {flags}"
        );
        assert_eq!(0, base as usize % ALLOC_SIZE, "arena base is misaligned");
        // SAFETY: nothing was handed out of this reservation.
        unsafe { libc::munmap(base as _, size) };
    }
}

/// Bytes of physical memory the machine has (`usize::MAX` when the
/// system does not say). Asked once.
pub(crate) fn physical_memory() -> usize {
    static PHYSICAL: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *PHYSICAL.get_or_init(query_physical_memory)
}

fn query_physical_memory() -> usize {
    // SAFETY: `sysconf` only reads system configuration.
    let (pages, page_size) = unsafe {
        (
            libc::sysconf(libc::_SC_PHYS_PAGES),
            libc::sysconf(libc::_SC_PAGESIZE),
        )
    };
    if pages <= 0 || page_size <= 0 {
        return usize::MAX;
    }
    (pages as usize).saturating_mul(page_size as usize)
}

#[cfg(all(test, target_os = "linux"))]
mod arena_size_tests {
    use super::*;

    /// The arena holds far more than the 2 GiB (about 33.5 million
    /// objects) it used to, past which the process segfaulted (#2067).
    /// Only where nothing caps the address space: under `ulimit -v` the
    /// arena deliberately takes less.
    #[test]
    fn arena_reserves_past_the_old_two_gib() {
        let mut limit = std::mem::MaybeUninit::<libc::rlimit>::uninit();
        let unlimited = unsafe { libc::getrlimit(libc::RLIMIT_AS, limit.as_mut_ptr()) } == 0
            && unsafe { limit.assume_init() }.rlim_cur == libc::RLIM_INFINITY;
        if !unlimited {
            return;
        }
        std::thread::spawn(|| {
            let alloc = Allocator::<crate::RValue>::new();
            assert_eq!(MAX_PAGES, alloc.arena_pages);
            assert!(alloc.arena_pages * DATA_LEN > 1_000_000_000);
            // Every reserved page but the first is still to be handed out.
            // What is left of it counts as far as physical memory goes.
            let fresh = (MAX_PAGES - 1).min(physical_memory() / ALLOC_SIZE);
            assert!(alloc.has_room_for(fresh * DATA_LEN));
            assert!(!alloc.has_room_for(fresh * DATA_LEN + 2 * DATA_LEN));
        })
        .join()
        .unwrap();
    }

    /// Under `ulimit -v` the arena takes at most a third of the limit,
    /// in halvings of the full size, and never less than the minimum.
    #[test]
    fn arena_pages_under_an_address_space_limit() {
        const GIB: libc::rlim_t = 1 << 30;
        assert_eq!(MAX_PAGES, arena_pages_within(libc::RLIM_INFINITY));
        assert_eq!(MAX_PAGES, arena_pages_within(192 * GIB));
        assert_eq!(MAX_PAGES / 2, arena_pages_within(192 * GIB - 1));
        // 7.5 GiB: 2.5 GiB for the arena, so 2 GiB.
        assert_eq!(
            (2 * GIB) as usize / ALLOC_SIZE,
            arena_pages_within(15 * GIB / 2)
        );
        assert_eq!(MIN_ARENA_PAGES, arena_pages_within(GIB));
        assert_eq!(MIN_ARENA_PAGES, arena_pages_within(0));
    }
}

#[cfg(test)]
mod malloc_trigger_tests {
    use super::*;
    use crate::Globals;

    /// The headroom is half of what a collection can free: the bytes
    /// that describe loaded code are in the amount, and stay there, but
    /// do not widen it (#3293).
    #[test]
    fn the_malloc_headroom_leaves_metadata_out() {
        // No metadata: half as much again.
        assert_eq!(malloc_trigger_with(1 << 30, 0, 0), 3 << 29);
        // Half of the live bytes are metadata: half of the other half.
        assert_eq!(
            malloc_trigger_with(1 << 30, 1 << 29, 0),
            (1 << 30) + (1 << 28)
        );
        // Never less than the floor, and a count that ran ahead of the
        // live bytes does not wrap.
        assert_eq!(
            malloc_trigger_with(1 << 30, (1 << 30) - 1024, 0),
            (1 << 30) + MALLOC_THRESHOLD
        );
        assert_eq!(
            malloc_trigger_with(1 << 20, 1 << 30, 0),
            (1 << 20) + MALLOC_THRESHOLD
        );
    }

    /// A heap of many small objects gets room for its cells: half of
    /// the little they own is soon allocated again (#3369).
    #[test]
    fn the_malloc_headroom_is_at_least_a_share_of_the_live_cells() {
        const MB: usize = 1 << 20;
        // splay: 1.03 million objects that own 41 MB. Half of that was
        // 20.5 MB of room; the cells ask for 41 MB.
        let cells = 1_030_000;
        assert_eq!(
            malloc_trigger_with(41 * MB, 0, cells),
            41 * MB + cells * MALLOC_HEADROOM_PER_CELL
        );
        assert!(cells * MALLOC_HEADROOM_PER_CELL > 39 * MB);
        // erubi: 26,000 objects that own 31 MB. Half of the bytes.
        assert_eq!(
            malloc_trigger_with(31 * MB, 0, 26_000),
            31 * MB + 31 * MB / 2
        );
        // A small heap: the fixed floor.
        assert_eq!(malloc_trigger_with(0, 0, 1_000), MALLOC_THRESHOLD);
        // The cells count whatever part of the bytes is metadata.
        assert_eq!(
            malloc_trigger_with(100 * MB, 100 * MB, cells),
            100 * MB + cells * MALLOC_HEADROOM_PER_CELL
        );
        assert_eq!(malloc_trigger_with(usize::MAX, 0, usize::MAX), usize::MAX);
    }

    /// Scopes nest, and the bytes are counted once, by the outermost.
    #[test]
    fn a_nested_metadata_scope_counts_once() {
        const KEPT: usize = 1 << 20;
        let before = thread_metadata_net();
        let kept;
        {
            let _outer = MetadataScope::new();
            let dropped = vec![0u8; 3 * KEPT];
            {
                let _inner = MetadataScope::new();
                kept = vec![0u8; KEPT];
                // The inner scope closing counts nothing by itself.
                drop(_inner);
                assert_eq!(thread_metadata_net(), before);
            }
            drop(dropped);
        }
        let counted = (thread_metadata_net() - before) as usize;
        assert!(counted.abs_diff(KEPT) < 4096, "{counted}");
        drop(kept);
    }

    /// A parse notes what it left on its result, source text included,
    /// for the compile that takes it. Inside another scope the figure
    /// is that scope's, and the result carries none.
    #[test]
    fn a_parse_hands_its_figure_to_its_result() {
        let source = "def f(a) = [a, 1, 2, 3].map { |x| x * 2 }\n".repeat(50);
        let parsed = crate::parser::parse_program(source.clone(), "figure.rb").unwrap();
        assert!(
            parsed.metadata >= source.len() as isize,
            "{}",
            parsed.metadata
        );
        let before = thread_metadata_net();
        let nested = {
            let _outer = MetadataScope::new();
            crate::parser::parse_program(source.clone(), "figure.rb").unwrap()
        };
        assert_eq!(nested.metadata, 0);
        assert!(thread_metadata_net() - before >= source.len() as isize);
        // A buffer too large to be in the amount weighs nothing.
        assert_eq!(tracked_bytes(1024), 1024);
        assert_eq!(tracked_bytes(MALLOC_TRACK_LIMIT), 0);
    }

    /// The line `MONORUBY_STORE_STATS` ends with.
    #[test]
    fn the_malloc_trigger_report_names_its_three_figures() {
        let report = malloc_trigger_report();
        assert!(report.starts_with("malloc trigger: "), "{report}");
        assert!(report.contains(" MB live, "), "{report}");
        assert!(
            report.contains(" MB of it counted as metadata, "),
            "{report}"
        );
        assert!(report.ends_with(" MB\n"), "{report}");
    }

    /// Compiling code is what makes metadata: every `eval` leaves a body
    /// behind, and the count follows it. Objects the program makes are
    /// not in it.
    #[test]
    fn compiled_code_is_counted_as_metadata() {
        let mut globals = Globals::new_test();
        // The first run loads the core, which is metadata too (and
        // compiles the methods the measured program is about to call).
        let res = globals.run(
            r#"Array.new(2) { "x" * 2 }; nil"#,
            std::path::Path::new("."),
        );
        assert!(res.is_ok(), "{:?}", res.err());
        let start = thread_metadata_net();
        assert!(start > 256 * 1024, "the core counted {start} bytes");
        let res = globals.run(
            r#"$kept = Array.new(2000) { "x" * 1024 }; nil"#,
            std::path::Path::new("."),
        );
        assert!(res.is_ok(), "{:?}", res.err());
        let objects = thread_metadata_net() - start;
        assert!(
            (0..256 * 1024).contains(&objects),
            "2 MB of strings counted {objects} bytes of metadata"
        );
        let before = thread_metadata_net();
        let held = thread_malloc_net();
        let res = globals.run(
            r#"500.times { |i| eval("def m#{i}(a, b) = [a + b, :s#{i}, 'x']") }; nil"#,
            std::path::Path::new("."),
        );
        assert!(res.is_ok(), "{:?}", res.err());
        let counted = thread_metadata_net() - before;
        let grown = thread_malloc_net() - held;
        // 500 bodies of two functions each: more than a kilobyte apiece.
        assert!(counted > 500 * 1024, "{counted}");
        // And not more than the heap grew by (plus what a collection in
        // between may have freed of the first program's leftovers).
        assert!(counted < grown + (1 << 20), "{counted} of {grown}");
    }

    /// A parse that compiles nothing leaves nothing counted: neither a
    /// syntax error nor a syntax check keeps its tree.
    #[test]
    fn a_parse_that_keeps_nothing_counts_nothing() {
        let mut globals = Globals::new_test();
        let run = |globals: &mut Globals, code: &str| {
            let res = globals.run(code, std::path::Path::new("."));
            assert!(res.is_ok(), "{:?}", res.err());
        };
        // Warm up: the methods used below are compiled by their first call.
        let code = r#"
            src = "def f(a)\n  [a, 1, 2, 3].map { |x| x * 2 }\nend\n" * 20
            200.times do
              Kernel.__check_syntax(src, "check.rb", 1)
              begin
                eval(src + "1 +")
              rescue SyntaxError
              end
            end
            nil"#;
        run(&mut globals, code);
        let before = thread_metadata_net();
        run(&mut globals, code);
        let counted = thread_metadata_net() - before;
        // The program itself is compiled again (a few kilobytes); 400
        // trees of 60 lines would be megabytes.
        assert!(counted.abs() < 64 * 1024, "{counted}");
    }

    /// The malloc trigger is one and a half times what is live, and a
    /// collection that leaves its sweep for later does not know what is:
    /// the amount it sees still counts the buffers of the dead cells. It
    /// has to come down by what the sweep frees, whenever that happens
    /// (#2581: read again only at the end of the sweep, when the program
    /// had replaced the freed buffers with new ones, it never came down).
    ///
    /// The bytes are counted per thread, so the other tests of this
    /// process do not show; the trigger itself is theirs too, and is not
    /// read here.
    #[test]
    fn the_sweep_takes_its_garbage_off_the_malloc_trigger() {
        const STRINGS: usize = 20_000;
        const LEN: usize = 1024;
        let mut globals = Globals::new_test();
        // The strings die together, so their pages die whole, and the
        // ones the reserve keeps hold their cells until someone wants
        // them. (A page that died in part is swept by the end of the
        // run, when the open files are looked for.)
        let code = format!(
            r#"a = Array.new({STRINGS}) {{ "x" * {LEN} }}
               a = nil
               GC.start(immediate_sweep: false)
               nil"#
        );
        let res = globals.run(code, std::path::Path::new("."));
        assert!(res.is_ok(), "{:?}", res.err());
        assert_eq!(malloc_trigger_with(0, 0, 0), MALLOC_THRESHOLD);
        assert_eq!(malloc_trigger_with(1 << 30, 0, 0), 3 << 29);
        // Under per-safepoint stress the program's own tail collects
        // again, and what is left pending is not the point there.
        if cfg!(feature = "gc-stress") {
            return;
        }
        let (pending, live) = ALLOC.with(|alloc| {
            let alloc = alloc.borrow();
            (alloc.garbage_pending(), alloc.malloc_live)
        });
        assert!(pending, "the collection swept everything itself");
        let held = thread_malloc_net();
        ALLOC.with(|alloc| alloc.borrow_mut().complete_sweep());
        let freed = held - thread_malloc_net();
        assert!(
            freed >= (STRINGS * LEN / 4) as isize,
            "the sweep freed {freed} bytes"
        );
        // (Not to the byte: the list of free pages may have grown.)
        let left = ALLOC.with(|alloc| alloc.borrow().malloc_live);
        assert!(
            (live - left).abs_diff(freed as usize) < 4096,
            "{live} - {freed} -> {left}"
        );
    }
}

#[cfg(test)]
mod old_generation_tests {
    use super::*;

    /// An old generation that a major finds at or below the trigger it
    /// crossed gets the usual room: as much again as is live.
    #[test]
    fn a_steady_old_generation_doubles_its_trigger() {
        assert_eq!(old_major_threshold_after(100_000, 100_000), 200_000);
        assert_eq!(old_major_threshold_after(60_000, 100_000), 120_000);
        // `GC.start` with a trigger far above what is live.
        assert_eq!(old_major_threshold_after(118_817, 627_428), 237_634);
        // Small heaps: the floor.
        assert_eq!(old_major_threshold_after(3_151, 16_384), OLD_OBJECT_FLOOR);
        assert_eq!(
            old_major_threshold_after(0, OLD_OBJECT_FLOOR),
            OLD_OBJECT_FLOOR
        );
    }

    /// A major that finds more old objects than the trigger it crossed
    /// may have counted a peak: the trigger at most doubles, and leaves
    /// at least a quarter of the count as room (#3313).
    #[test]
    fn a_count_above_the_trigger_does_not_double_from_it() {
        // lobsters: 313,714 old objects over a trigger of 104,812. Twice
        // the count is 627,428, twice the trigger 209,624; a quarter
        // above the count is more than that.
        assert_eq!(old_major_threshold_after(313_714, 104_812), 392_142);
        // Not far above: twice the trigger.
        assert_eq!(old_major_threshold_after(120_000, 100_000), 200_000);
        // Growth that is real is back to doubling one major later.
        let next = old_major_threshold_after(392_142, 392_142);
        assert_eq!(next, 784_284);
        // Never at or below the count, whatever the trigger was.
        for (old, previous) in [(1_000_000, 16_384), (50_000, 16_384), (17_000, 16_384)] {
            let t = old_major_threshold_after(old, previous);
            assert!(t >= old + old / 4, "{old} {previous} {t}");
            assert!(t <= old * 2, "{old} {previous} {t}");
        }
    }

    /// An object is old once it has lived through `RGENGC_OLD_AGE`
    /// collections, and not before.
    #[test]
    fn promotion_takes_old_age_collections() {
        // Under gc-stress every safepoint collects, and ages the object.
        if cfg!(feature = "gc-stress") {
            return;
        }
        let res = crate::tests::run_test_no_result_check(
            r#"
            require "objspace"
            o = Object.new
            n = 0
            before = GC.count
            until ObjectSpace.dump(o).include?('"old":true') || n == 64
              GC.start
              n += 1
            end
            # A collection that nobody asked for ages the object as well.
            GC.count - before == n ? n : -n
            "#,
        );
        let n = res.try_fixnum().unwrap();
        if n > 0 {
            assert_eq!(n, RGENGC_OLD_AGE as i64);
        } else {
            assert!(-n <= RGENGC_OLD_AGE as i64 && n != 0, "{n}");
        }
    }

    /// A minor is followed by a major once it leaves half as much again
    /// alive as the last major did, and at least one allocation budget
    /// more (#3342, #3343).
    #[test]
    fn live_growth_asks_for_a_major() {
        let floor = LIVE_GROWTH_MIN_CELLS;
        assert_eq!(floor, 32 * DATA_LEN);
        // Before the first major, and on a small heap: the floor.
        assert!(!live_growth_calls_for_major(floor - 1, 0));
        assert!(live_growth_calls_for_major(floor, 0));
        assert!(!live_growth_calls_for_major(20_000 + floor - 1, 20_000));
        assert!(live_growth_calls_for_major(20_000 + floor, 20_000));
        // hexapdf: 440,000 cells alive after a major. The next document
        // is half loaded when a minor sees 660,000.
        assert!(!live_growth_calls_for_major(659_999, 440_000));
        assert!(live_growth_calls_for_major(660_000, 440_000));
        // splay: 1,023,200 alive; its minors see 1.09, 1.24, 1.47 million
        // in the steady state (no major), and 1.6 million and more while
        // the tree built at the start is replaced.
        assert!(!live_growth_calls_for_major(1_471_093, 1_023_200));
        assert!(live_growth_calls_for_major(1_606_729, 1_023_200));
        assert!(!live_growth_calls_for_major(usize::MAX - 1, usize::MAX));
    }

    /// A major is little more work than a minor while the old
    /// generation is at most a quarter of the young survivors (#3370).
    #[test]
    fn a_major_is_cheap_next_to_a_small_old_generation() {
        // Nothing has been collected yet.
        assert!(!major_is_cheap(0, 0));
        // splay: 87,000 old cells among 950,000 alive.
        assert!(major_is_cheap(87_000, 950_000));
        // A fifth of what is alive is a quarter of the rest.
        assert!(major_is_cheap(200, 1_000));
        assert!(!major_is_cheap(201, 1_000));
        // rubykon: 16,000 old cells among 23,000.
        assert!(!major_is_cheap(16_000, 23_000));
        // A count that ran ahead of the cells the last collection saw.
        assert!(!major_is_cheap(1_000, 500));
        assert!(major_is_cheap(0, 1));
    }

    /// A major pays when a quarter of the old generation it met was
    /// dead, and one that met no old generation has shown nothing.
    #[test]
    fn a_major_pays_by_the_old_garbage_it_finds() {
        assert!(!major_paid(0, 0));
        // splay: 41–45% of the old generation, major after major.
        assert!(major_paid(87_000, 37_000));
        // ruby-lsp, string_malloc_pressure: what is old stays.
        assert!(!major_paid(21_000, 0));
        assert!(!major_paid(21_000, 2_500));
        assert!(!major_paid(100, 24));
        assert!(major_paid(100, 25));
        // Rounded up: one of three is enough, none of three is not.
        assert!(major_paid(3, 1));
        assert!(!major_paid(3, 0));
        assert!(major_paid(1, 1));
    }

    /// Minor and major collections that ran, with no `GC.start`, while
    /// `rounds` times 50,000 of the 400,000 Arrays of a pool were
    /// replaced (ten elements each, so that the malloc trigger is what
    /// collects, every half pool or so): the ones `pick` chooses (`i` counts the replacements,
    /// `n` is the pool's size, `x` is 1 at first and the program's to
    /// keep).
    fn kinds_while_replacing(pick: &str, rounds: usize) -> (i64, i64) {
        let res = crate::tests::run_test_no_result_check(&format!(
            r#"
            n = 400_000
            pool = Array.new(n) {{ |i| Array.new(10, i) }}
            i = 0
            x = 1
            # Warm-up: the collector learns what its majors find.
            ({rounds} * 50_000).times {{ pool[{pick}] = Array.new(10, i); i += 1 }}
            minors = GC.stat(:minor_gc_count)
            majors = GC.stat(:major_gc_count)
            ({rounds} * 50_000).times {{ pool[{pick}] = Array.new(10, i); i += 1 }}
            minors = GC.stat(:minor_gc_count) - minors
            majors = GC.stat(:major_gc_count) - majors
            (pool.size == n ? 1 : -1) * (minors * 1000 + majors + 1_000_000)
            "#
        ));
        let n = res.try_fixnum().unwrap();
        assert!(n > 0, "{n}");
        ((n - 1_000_000) / 1000, (n - 1_000_000) % 1000)
    }

    /// Objects that die at any age: what is promoted is dead soon
    /// after, the majors find it, and the collections are majors for as
    /// long as the old generation stays small (#3370).
    #[test]
    fn collections_are_majors_while_the_old_generation_keeps_dying() {
        // Under gc-stress every safepoint collects, and ages everything.
        if cfg!(feature = "gc-stress") {
            return;
        }
        // The object to go is any of the pool, whichever its age: a few
        // of those that live through five collections are promoted, and
        // are replaced like the others.
        let pick = "((x = (x * 1_103_515_245 + 12_345) % 2_147_483_648) >> 8) % n";
        let (minors, majors) = kinds_while_replacing(pick, 64);
        // (How many collections there are is not this test's to say:
        // the malloc trigger is the process's, and the tests next to
        // this one move it.)
        assert!(majors > minors, "{minors} minors, {majors} majors");
    }

    /// Objects that die in the order they were made are never old, and
    /// the old generation is what the program started with: a major
    /// finds nothing dead there, and the collections stay minors.
    #[test]
    fn collections_stay_minors_while_the_old_generation_lives() {
        if cfg!(feature = "gc-stress") {
            return;
        }
        let (minors, majors) = kinds_while_replacing("i % n", 64);
        assert!(
            minors >= 1 && majors * 4 <= minors,
            "{minors} minors, {majors} majors"
        );
    }

    /// The number of major collections that ran while a promoted
    /// structure of 400,000 objects was dropped and built again with no
    /// `GC.start`, and whether the old generation ended below one such
    /// structure.
    fn majors_while_rebuilding(config: &str) -> (i64, bool) {
        let res = crate::tests::run_test_no_result_check(&format!(
            r#"
            build = -> {{ Array.new(400_000) {{ |i| [i] }} }}
            doc = build.call
            # Old, all of it.
            8.times {{ GC.start }}
            one = GC.stat(:old_objects)
            {config}
            majors = GC.stat(:major_gc_count)
            doc = nil
            doc = build.call
            majors = GC.stat(:major_gc_count) - majors
            below = GC.stat(:old_objects) < one
            GC.config(rgengc_allow_full_mark: true)
            (one >= 400_000 && doc.size == 400_000 ? 1 : -1) * (majors * 2 + (below ? 1 : 0) + 1000)
            "#
        ));
        let n = res.try_fixnum().unwrap();
        assert!(n > 0, "the first structure was not promoted: {n}");
        ((n - 1000) / 2, (n - 1000) % 2 == 1)
    }

    /// The old generation's trigger is twice what is old: a structure
    /// that is dropped and built again used to stay, dead, until its
    /// replacement had been promoted as well. Now the minor that sees
    /// both asks for a major.
    #[test]
    fn a_replaced_old_structure_is_collected_while_its_replacement_is_built() {
        // Under gc-stress every safepoint collects, majors among them.
        if cfg!(feature = "gc-stress") {
            return;
        }
        let (majors, below) = majors_while_rebuilding("");
        assert!(majors >= 1, "{majors}");
        assert!(below);
    }

    /// `GC.config(rgengc_allow_full_mark: false)` takes this major off
    /// the table like the others.
    #[test]
    fn no_major_follows_a_minor_when_full_marks_are_off() {
        if cfg!(feature = "gc-stress") {
            return;
        }
        let (majors, below) = majors_while_rebuilding("GC.config(rgengc_allow_full_mark: false)");
        assert_eq!(majors, 0);
        assert!(!below);
    }
}

#[cfg(test)]
mod heap_teardown_tests {
    use crate::*;
    use std::sync::atomic::Ordering;

    /// An interpreter thread must not leave its heap behind: when the
    /// thread ends, the objects it allocated are dropped (so their
    /// `malloc`'d payloads are freed) and the arena is unmapped. Before
    /// `Allocator`'s `Drop`, a process that ran many short-lived
    /// interpreters grew without bound — the lib suite ended holding
    /// 6.8 GB it could never reuse, its resident set at exit matching its
    /// peak almost exactly.
    ///
    /// Run threads that each build a few MB of Ruby strings and keep them
    /// live, then require that tearing those threads down gave the bytes
    /// back. The assertion is a lower bound on
    /// [`super::TEARDOWN_FREED`], so the heaps other tests are tearing
    /// down at the same time can only help it — which is what makes this
    /// readable while the rest of the suite runs.
    #[test]
    fn a_thread_frees_its_heap_when_it_ends() {
        const THREADS: usize = 4;
        const PER_THREAD_MB: usize = 8;
        let held = THREADS * PER_THREAD_MB * 1024 * 1024;

        let before = super::TEARDOWN_FREED.load(Ordering::Relaxed);
        let handles: Vec<_> = (0..THREADS)
            .map(|_| {
                std::thread::spawn(move || {
                    let mut globals = Globals::new_test();
                    // No GC: the strings must still be live when the
                    // thread ends, since the teardown is what is on trial.
                    Globals::gc_enable(false);
                    let code = format!(
                        r#"a = []
                           {PER_THREAD_MB}.times {{ a << "x" * (1024 * 1024) }}
                           a.size"#
                    );
                    let res = globals.run(code, std::path::Path::new("."));
                    assert!(res.is_ok(), "{:?}", res.err());
                })
            })
            .collect();
        for h in handles {
            h.join().unwrap();
        }

        let freed = super::TEARDOWN_FREED
            .load(Ordering::Relaxed)
            .saturating_sub(before);
        // Half of what they built, not all of it: a collection may
        // still run before a thread ends (`gc_enable` is advisory, and
        // building the strings allocates intermediates), so some of the
        // bytes are freed before the teardown ever sees them. The point
        // is that the teardown frees on this scale at all — without it
        // the figure is zero.
        assert!(
            freed >= held / 2,
            "the threads' heaps outlived them: tearing them down released \
             {freed} bytes, nothing like the {held} bytes they were holding"
        );
    }
}
