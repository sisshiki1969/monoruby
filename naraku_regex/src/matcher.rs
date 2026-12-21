//! One program and the match state it is used with.
//!
//! A naraku match state (`nk_match_state_t`) holds what a matching needs
//! besides the program: its backtrack stack, its memo table, the settings
//! with the interrupt check. Making one is cheap, but growing its stacks
//! and its memo table again on every call is not, so a [`Matcher`] keeps
//! one state for its program and reuses it.
//!
//! A program that is not *stateless* (`nk_program_stateless`) also writes
//! to itself while it matches — its DFA states, the tier upgrade from the
//! fast compile — so no two matchings may use one program at once. The
//! interpreter matches one regex from one thread at a time (the GVL), but
//! the test harness runs several interpreters in one process, and a
//! compiled `Regex` may be shared between them through a cache. So the
//! matcher has a lock around the state and the program, a spin lock since
//! a matching never blocks and the lock is all but never contended.

use crate::*;
use std::cell::UnsafeCell;
use std::sync::atomic::{AtomicBool, Ordering};
#[cfg(target_arch = "x86_64")]
use std::sync::atomic::{AtomicPtr, AtomicU32};

/// The state and the settings it points to. Boxed, since naraku keeps
/// their addresses: neither may move while the state is initialized.
struct Slot {
    state: nk_match_state_t,
    settings: nk_match_settings_t,
    initialized: bool,
}

pub(crate) struct Matcher {
    program: *mut nk_program_t,
    busy: AtomicBool,
    /// Made on the first matching.
    slot: UnsafeCell<Option<Box<Slot>>>,
    #[cfg(target_arch = "x86_64")]
    jit: JitSlot,
}

/// The program's compiled code (see [`crate::jit`]) and what decides
/// whether it is worth having.
///
/// A program is compiled once [`JitConfig::threshold`] calls could have
/// used the code (an anchored match or a forward search), so that the compile, some tens of microseconds, is paid back
/// many times over. While naraku still runs the program's fast compile the
/// JIT waits for the upgrade to the full compile, whose peek tables make
/// the better code, until three times the threshold. A program the JIT
/// cannot compile is not tried again; nor is the code used any more once
/// more than one call in eight has bailed to naraku, since each bail runs
/// the call twice. The counters are plain loads and stores: a race between
/// interpreters only miscounts a call.
#[cfg(target_arch = "x86_64")]
#[derive(Default)]
struct JitSlot {
    /// The calls that could have used the code, until it is compiled.
    calls: AtomicU32,
    /// Null until compiled (a leaked `Box`, freed with the matcher).
    code: AtomicPtr<jit::Code>,
    /// No (more) code: it could not be compiled, or bailed too often.
    off: AtomicBool,
    /// Calls of the code, and how many of them bailed.
    runs: AtomicU32,
    bails: AtomicU32,
    /// Long, prefilter-assisted searches have independent bail statistics:
    /// dense searches must not disable the fast anchored/tiny path.
    prefilter_off: AtomicBool,
    prefilter_runs: AtomicU32,
    prefilter_bails: AtomicU32,
}

#[cfg(target_arch = "x86_64")]
struct JitConfig {
    /// Calls before a program is compiled; 0: no JIT.
    threshold: u32,
    /// Check every result of the code against naraku (and panic on a
    /// difference): `MONORUBY_REGEXP_JIT_VERIFY`, for testing.
    verify: bool,
    /// In verify mode report the first direct hit, miss and bail.
    trace_predicate: bool,
}

/// `MONORUBY_REGEXP_JIT`: the threshold (1000 by default), 0 for no JIT.
#[cfg(target_arch = "x86_64")]
fn jit_config() -> &'static JitConfig {
    static CONFIG: std::sync::OnceLock<JitConfig> = std::sync::OnceLock::new();
    CONFIG.get_or_init(|| JitConfig {
        threshold: std::env::var("MONORUBY_REGEXP_JIT")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(1000),
        verify: std::env::var_os("MONORUBY_REGEXP_JIT_VERIFY").is_some(),
        trace_predicate: std::env::var("MONORUBY_REGEXP_JIT_VERIFY").as_deref() == Ok("trace"),
    })
}

// SAFETY: the program and the slot are only touched under `busy`.
unsafe impl Send for Matcher {}
unsafe impl Sync for Matcher {}

impl Drop for Matcher {
    fn drop(&mut self) {
        // SAFETY: `&mut self`: nothing else uses the state or the program.
        unsafe {
            if let Some(slot) = (*self.slot.get()).as_mut()
                && slot.initialized
            {
                nk_match_state_destroy(&mut slot.state);
            }
            nk_program_free(self.program);
            #[cfg(target_arch = "x86_64")]
            {
                let code = *self.jit.code.get_mut();
                if !code.is_null() {
                    drop(Box::from_raw(code));
                }
            }
        }
    }
}

/// Releases the lock when dropped, so that a panic cannot leave it held.
struct Held<'a>(&'a AtomicBool);

impl Drop for Held<'_> {
    fn drop(&mut self) {
        self.0.store(false, Ordering::Release);
    }
}

/// The clock of a `(*timeout=...)` switch: nanoseconds since the first
/// call on any thread.
unsafe extern "C" fn clock(_: *mut std::ffi::c_void) -> u64 {
    static START: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();
    START
        .get_or_init(std::time::Instant::now)
        .elapsed()
        .as_nanos() as u64
}

impl Matcher {
    pub(crate) fn new(program: *mut nk_program_t) -> Self {
        Self {
            program,
            busy: AtomicBool::new(false),
            slot: UnsafeCell::new(None),
            #[cfg(target_arch = "x86_64")]
            jit: JitSlot::default(),
        }
    }

    /// The compiled code, compiling the program on the call that makes it
    /// hot (see [`JitSlot`]). Called only for calls that could use it.
    #[cfg(target_arch = "x86_64")]
    #[inline]
    fn jit_code(&self) -> Option<&jit::Code> {
        let code = self.jit.code.load(Ordering::Acquire);
        if !code.is_null() {
            if self.jit.off.load(Ordering::Relaxed) {
                return None;
            }
            // SAFETY: set once, freed only with the matcher.
            return Some(unsafe { &*code });
        }
        if self.jit.off.load(Ordering::Relaxed) {
            return None;
        }
        let n = self.jit.calls.load(Ordering::Relaxed).wrapping_add(1);
        self.jit.calls.store(n, Ordering::Relaxed);
        let threshold = jit_config().threshold;
        if threshold == 0 {
            self.jit.off.store(true, Ordering::Relaxed);
            return None;
        }
        if n % threshold != 0 {
            return None;
        }
        self.jit_compile(n >= threshold.saturating_mul(3))
    }

    #[cfg(target_arch = "x86_64")]
    #[cold]
    fn jit_compile(&self, allow_fast: bool) -> Option<&jit::Code> {
        let _held = self.lock();
        let code = self.jit.code.load(Ordering::Acquire);
        if !code.is_null() {
            // SAFETY: as in `jit_code`.
            return Some(unsafe { &*code });
        }
        // SAFETY: under the lock, so the program's body stays as it is.
        match jit::compile(self.program, allow_fast, jit_config().verify) {
            Ok(code) => {
                let code = Box::into_raw(Box::new(code));
                self.jit.code.store(code, Ordering::Release);
                // SAFETY: as in `jit_code`.
                Some(unsafe { &*code })
            }
            Err("fast") => None,
            Err(_) => {
                self.jit.off.store(true, Ordering::Relaxed);
                None
            }
        }
    }

    /// Counts a call of the code, and turns that route off when too many
    /// bail. The prefilter route has a separate profile from short matches.
    #[cfg(target_arch = "x86_64")]
    #[inline]
    fn jit_ran(&self, prefiltered: bool, bailed: bool) {
        let runs = if prefiltered {
            &self.jit.prefilter_runs
        } else {
            &self.jit.runs
        };
        let n = runs.load(Ordering::Relaxed).wrapping_add(1);
        runs.store(n, Ordering::Relaxed);
        if bailed {
            self.jit_bailed(prefiltered);
        }
    }

    /// The machine-code predicate has already charged the corresponding
    /// run before attempting any candidate. Count only the bail here.
    #[cfg(target_arch = "x86_64")]
    fn jit_bailed(&self, prefiltered: bool) {
        let (runs, bails, off) = if prefiltered {
            (
                &self.jit.prefilter_runs,
                &self.jit.prefilter_bails,
                &self.jit.prefilter_off,
            )
        } else {
            (&self.jit.runs, &self.jit.bails, &self.jit.off)
        };
        let b = bails.load(Ordering::Relaxed).wrapping_add(1);
        bails.store(b, Ordering::Relaxed);
        let n = runs.load(Ordering::Relaxed);
        if n >= 64 && b.saturating_mul(8) > n {
            off.store(true, Ordering::Relaxed);
        }
    }

    /// Anchored and tiny searches retain their lock-free path; a longer
    /// forward search uses the current body's prefilter. No hard length
    /// limit: how close the tries are and the shared JIT budget decide
    /// whether to fall back to naraku.
    #[cfg(target_arch = "x86_64")]
    #[inline]
    fn run_jit(
        &self,
        heystack: &[u8],
        start: usize,
        search: Search,
        captures: *mut usize,
    ) -> Option<Option<usize>> {
        let len = heystack.len();
        let anchored = match search {
            Search::At => true,
            Search::Forward { last } if last >= len => false,
            _ => return None,
        };
        let prefiltered = !anchored && len - start > jit::TINY_SEARCH;
        if prefiltered && self.jit.prefilter_off.load(Ordering::Relaxed) {
            return None;
        }
        // A long speculative search must not bypass Regexp.timeout.
        if prefiltered && timeout::deadline().is_some() {
            return None;
        }
        let code = self.jit_code()?;
        let mut costly = false;
        let outcome = if anchored {
            code.match_at(heystack, start, captures)
        } else if prefiltered {
            // Prefilter tables belong to a program body, which can be
            // replaced on the fast-to-full compilation upgrade.
            code.search_hybrid(
                self.program,
                heystack,
                start,
                captures,
                || self.lock(),
                |at| self.try_at(heystack, at, captures),
                &mut costly,
            )
        } else {
            code.search_small(heystack, start, captures)
        };
        let found = match outcome {
            jit::Outcome::Match(at) => Some(at),
            jit::Outcome::NoMatch => None,
            jit::Outcome::Bail => {
                self.jit_ran(prefiltered, true);
                return None;
            }
            jit::Outcome::Unsupported => {
                self.jit.prefilter_off.store(true, Ordering::Relaxed);
                return None;
            }
        };
        self.jit_ran(prefiltered, costly);
        if code.verify {
            self.verify(heystack, start, search, found, captures);
        }
        Some(found)
    }

    /// One try of a search in naraku, for the code: whether a match
    /// begins at `at` (its groups are in `captures` then), `None` on an
    /// error. `\G` is at `at` here, so not for a program that reads it.
    #[cfg(target_arch = "x86_64")]
    fn try_at(&self, heystack: &[u8], at: usize, captures: *mut usize) -> Option<bool> {
        self.run_engine(heystack, at, Search::At, captures)
            .ok()
            .map(|found| found.is_some())
    }

    /// Panics unless naraku finds what the code found.
    #[cfg(target_arch = "x86_64")]
    #[cold]
    fn verify(
        &self,
        heystack: &[u8],
        start: usize,
        search: Search,
        found: Option<usize>,
        captures: *mut usize,
    ) {
        // SAFETY: the program is live.
        let n = 2 * (unsafe { nk_program_num_captures(self.program) } + 1);
        let mine = if found.is_some() {
            // SAFETY: `captures` has `n` entries, written on a match.
            unsafe { std::slice::from_raw_parts(captures, n) }.to_vec()
        } else {
            vec![]
        };
        let mut theirs = vec![usize::MAX; n];
        let res = self.run_engine(heystack, start, search, theirs.as_mut_ptr());
        let theirs = if matches!(res, Ok(Some(_))) {
            theirs
        } else {
            vec![]
        };
        if let Ok(res) = res
            && (res != found || theirs != mine)
        {
            panic!(
                "regexp JIT mismatch: subject={:?} start={start} search={search:?} jit={found:?} {mine:?} naraku={res:?} {theirs:?}",
                String::from_utf8_lossy(heystack)
            );
        }
    }

    /// `nk_program_linear_time`, which compiles the whole program first
    /// (naraku compiles lazily): only asked for by `Regexp.linear_time?`.
    pub(crate) fn linear_time(&self) -> bool {
        let _held = self.lock();
        // SAFETY: under the lock.
        unsafe { nk_program_linear_time(self.program) }
    }

    fn lock(&self) -> Held<'_> {
        while self
            .busy
            .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            while self.busy.load(Ordering::Relaxed) {
                std::hint::spin_loop();
                std::thread::yield_now();
            }
        }
        Held(&self.busy)
    }

    /// Runs `f` with the initialized state under the lock. After an
    /// error (a timeout, a limit) the state is destroyed, so the next
    /// matching starts from a fresh one.
    fn with_state(&self, f: impl FnOnce(*mut nk_match_state_t) -> nk_error_t) -> nk_error_t {
        let _held = self.lock();
        // SAFETY: under the lock nothing else touches the slot; the box
        // keeps the state and the settings where `nk_match_state_init`
        // saw them.
        unsafe {
            let slot = (*self.slot.get()).get_or_insert_with(|| {
                Box::new(Slot {
                    state: nk_match_state_t::default(),
                    settings: nk_match_settings_t {
                        match_limits: std::ptr::null(),
                        match_options: std::ptr::null(),
                        clock: Some(clock),
                        clock_data: std::ptr::null_mut(),
                        interrupt_check: Some(timeout::interrupt_check),
                        interrupt_data: std::ptr::null_mut(),
                    },
                    initialized: false,
                })
            });
            if !slot.initialized {
                nk_match_state_init(&mut slot.state, self.program, &slot.settings);
                slot.initialized = true;
            }
            let err = f(&mut slot.state);
            if err != NK_SUCCESS {
                nk_match_state_destroy(&mut slot.state);
                slot.initialized = false;
            }
            err
        }
    }

    /// Runs a search or an anchored match, writing the groups to
    /// `captures` (2 × (groups + 1) entries). Returns where the matching
    /// began.
    pub(crate) fn run(
        &self,
        heystack: &[u8],
        start: usize,
        search: Search,
        captures: *mut usize,
    ) -> Result<Option<usize>, OnigmoError> {
        #[cfg(target_arch = "x86_64")]
        if let Some(found) = self.run_jit(heystack, start, search, captures) {
            return Ok(found);
        }
        self.run_engine(heystack, start, search, captures)
    }

    fn run_engine(
        &self,
        heystack: &[u8],
        start: usize,
        search: Search,
        captures: *mut usize,
    ) -> Result<Option<usize>, OnigmoError> {
        let cache = encoding_cache();
        let mut m = nk_match_t {
            captures,
            tried_at: 0,
        };
        let mut matched = false;
        let (p, len) = (heystack.as_ptr(), heystack.len());
        let err = self.with_state(|state| {
            // SAFETY: the subject is a live slice and `start` is within
            // it; `captures` has room for every group.
            unsafe {
                match search {
                    Search::Forward { last } if last >= len => {
                        nk_search(state, cache, p, len, start, &mut m, &mut matched)
                    }
                    Search::Forward { last } => {
                        nk_search_in_span(state, cache, p, len, start, last, &mut m, &mut matched)
                    }
                    Search::Backward { last: 0 } => {
                        nk_search_backward(state, cache, p, len, start, &mut m, &mut matched)
                    }
                    Search::Backward { last } => nk_search_backward_in_span(
                        state,
                        cache,
                        p,
                        len,
                        start,
                        last,
                        &mut m,
                        &mut matched,
                    ),
                    Search::At => nk_match_at(state, cache, p, len, start, &mut m, &mut matched),
                }
            }
        });
        if err != NK_SUCCESS {
            return Err(OnigmoError::from_match_error(err));
        }
        Ok(matched.then_some(match search {
            Search::At => start,
            _ => m.tried_at,
        }))
    }

    /// Whether a search from `start` finds a match (`nk_search_exists`).
    pub(crate) fn exists(&self, heystack: &[u8], start: usize) -> Result<bool, OnigmoError> {
        #[cfg(target_arch = "x86_64")]
        {
            let mut caps = std::mem::MaybeUninit::<[usize; 2 * jit::MAX_GROUPS]>::uninit();
            let search = Search::Forward {
                last: heystack.len(),
            };
            if let Some(found) =
                self.run_jit(heystack, start, search, caps.as_mut_ptr() as *mut usize)
            {
                return Ok(found.is_some());
            }
        }
        self.exists_engine_only(heystack, start)
    }

    /// Also the continuation after an inlined predicate bailed. Do not
    /// speculate twice, and never restart at the failed candidate.
    fn exists_engine_only(&self, heystack: &[u8], start: usize) -> Result<bool, OnigmoError> {
        let cache = encoding_cache();
        let mut matched = false;
        let (p, len) = (heystack.as_ptr(), heystack.len());
        // SAFETY: as in `run`.
        let err = self.with_state(|state| unsafe {
            nk_search_exists(state, cache, p, len, start, &mut matched)
        });
        if err != NK_SUCCESS {
            return Err(OnigmoError::from_match_error(err));
        }
        Ok(matched)
    }

    /// Tests: compiles the program's current body (whatever its tier) and
    /// compares the code with naraku on each subject, from each start, as
    /// an anchored match and as a search. Returns the calls the code
    /// answered itself (the others bailed), or the reason it would not
    /// compile.
    #[cfg(all(test, target_arch = "x86_64"))]
    pub(crate) fn jit_differential(&self, subjects: &[&[u8]]) -> Result<usize, &'static str> {
        let code = {
            let _held = self.lock();
            jit::compile(self.program, true, false)?
        };
        // SAFETY: the program is live.
        let n = 2 * (unsafe { nk_program_num_captures(self.program) } + 1);
        let mut answered = 0;
        for s in subjects {
            for start in 0..=s.len() {
                for (search, mode) in [
                    (Search::At, 0),
                    (Search::Forward { last: s.len() }, 0),
                    (Search::Forward { last: s.len() }, 1),
                    (Search::Forward { last: s.len() }, 2),
                ] {
                    let mut mine = vec![usize::MAX; n];
                    let caps = mine.as_mut_ptr();
                    let outcome = match search {
                        Search::At => code.match_at(s, start, caps),
                        _ if mode == 1 => code.search_prefiltered(
                            self.program,
                            s,
                            start,
                            caps,
                            || self.lock(),
                            |at| self.try_at(s, at, caps),
                        ),
                        _ if mode == 2 => code.search_hybrid(
                            self.program,
                            s,
                            start,
                            caps,
                            || self.lock(),
                            |at| self.try_at(s, at, caps),
                            &mut false,
                        ),
                        _ => code.search_small(s, start, caps),
                    };
                    let found = match outcome {
                        jit::Outcome::Match(at) => Some(at),
                        jit::Outcome::NoMatch => None,
                        jit::Outcome::Bail | jit::Outcome::Unsupported => continue,
                    };
                    // Asked for no groups, the code answers the same (a
                    // program that reads its groups keeps them itself).
                    let null = std::ptr::null_mut();
                    let bare = match (search, mode) {
                        (Search::At, _) => Some(code.match_at(s, start, null)),
                        (_, 0) => Some(code.search_small(s, start, null)),
                        _ => None,
                    };
                    match bare {
                        Some(jit::Outcome::Match(at)) => assert_eq!(
                            Some(at),
                            found,
                            "no groups: subject={:?} start={start} search={search:?}",
                            String::from_utf8_lossy(s)
                        ),
                        Some(jit::Outcome::NoMatch) => assert_eq!(
                            None,
                            found,
                            "no groups: subject={:?} start={start} search={search:?}",
                            String::from_utf8_lossy(s)
                        ),
                        _ => {}
                    }
                    answered += 1;
                    let mut theirs = vec![usize::MAX; n];
                    let res = self
                        .run_engine(s, start, search, theirs.as_mut_ptr())
                        .unwrap();
                    assert_eq!(
                        (res, if res.is_some() { theirs } else { vec![] }),
                        (found, if found.is_some() { mine } else { vec![] }),
                        "subject={:?} start={start} search={search:?} mode={mode}",
                        String::from_utf8_lossy(s)
                    );
                }
            }
        }
        Ok(answered)
    }
}

/// Borrowed by the Ruby code generator. As long as the same Regex remains
/// alive and unmoved, its Matcher and the published Code have stable
/// addresses. No pointer to a replaceable Naraku program body escapes.
#[cfg(target_arch = "x86_64")]
pub struct PredicateSite<'a>(pub(crate) &'a Matcher);

#[cfg(target_arch = "x86_64")]
impl PredicateSite<'_> {
    /// At owner + CODE, acquire-load a nullable Code pointer (plain mov
    /// on x86). Check the OFF byte and load the entry at Code + ENTRY.
    /// Call only for an ASCII slice, from zero, with no active timeout.
    /// SysV arguments: owner, bytes, len. See jit_predicate.rs.
    pub const CODE: i32 = std::mem::offset_of!(Matcher, jit.code) as i32;
    pub const OFF: i32 = std::mem::offset_of!(Matcher, jit.off) as i32;
    pub const ENTRY: i32 = std::mem::offset_of!(jit::Code, predicate) as i32;
    pub const STACK_BYTES: i32 = jit::STACK_BYTES;

    pub fn owner(&self) -> *const std::ffi::c_void {
        std::ptr::from_ref(self.0).cast()
    }

    pub fn verify(&self) -> bool {
        jit_config().verify
    }

    /// Called on a bail or for every direct result in verify mode.
    /// No JIT retry. The caller scopes the deadline.
    pub fn finish(&self, subject: &[u8], result: i64) -> Result<bool, OnigmoError> {
        if result == -1 {
            self.0.jit_bailed(subject.len() > jit::TINY_SEARCH);
        }
        let answer = self.0.exists_engine_only(subject, 0)?;
        if jit_config().trace_predicate {
            static SEEN: AtomicU32 = AtomicU32::new(0);
            let mask = match result {
                1 => 1,
                0 => 2,
                -1 => 4,
                _ => 8,
            };
            if SEEN.fetch_or(mask, Ordering::Relaxed) & mask == 0 {
                eprintln!(
                    "regexp JIT predicate len={} result={result} naraku={answer}",
                    subject.len()
                );
            }
        }
        if result >= 0 {
            assert_eq!(
                result, answer as i64,
                "regexp JIT predicate mismatch: {subject:?}"
            );
        }
        Ok(answer)
    }
}

#[cfg(target_arch = "x86_64")]
impl Matcher {
    pub(crate) const RUNS: i32 = std::mem::offset_of!(Self, jit.runs) as i32;
    pub(crate) const LONG_RUNS: i32 = std::mem::offset_of!(Self, jit.prefilter_runs) as i32;
    pub(crate) const LONG_OFF: i32 = std::mem::offset_of!(Self, jit.prefilter_off) as i32;

    #[cfg(test)]
    pub(crate) fn test_predicate(
        &self,
    ) -> Option<unsafe extern "C" fn(&Matcher, *const u8, usize) -> i64> {
        self.jit_compile(true).map(|c| c.predicate)
    }

    /// Tail call from the predicate for long, unanchored searches.
    /// The wrapper counted the call and checked both off switches.
    pub(crate) unsafe extern "C" fn predicate_long(&self, ptr: *const u8, len: usize) -> i64 {
        // SAFETY: only called through a published Code, retained for the
        // Matcher's lifetime. The caller keeps the subject live.
        let code = unsafe { &*self.jit.code.load(Ordering::Acquire) };
        let s = unsafe { std::slice::from_raw_parts(ptr, len) };
        // The code gets a buffer for the groups, as `exists` gives it,
        // although nothing reads them: with a null one it skips the
        // group stores and undo records, and each try was slower all
        // the same (0.6 ns; `(?:abc|def)([0-9]+)` over 250 candidates
        // took 1,090 ns for 910). naraku, handed a candidate, always
        // writes the groups and needs it anyway.
        let mut caps = std::mem::MaybeUninit::<[usize; 2 * jit::MAX_GROUPS]>::uninit();
        let caps = caps.as_mut_ptr() as *mut usize;
        let naraku_at = |at| self.try_at(s, at, caps);
        let mut costly = false;
        let outcome = code.search_hybrid(
            self.program,
            s,
            0,
            caps,
            || self.lock(),
            naraku_at,
            &mut costly,
        );
        if costly && matches!(outcome, jit::Outcome::Match(_) | jit::Outcome::NoMatch) {
            // As run_jit: an answer that cost more than naraku's DFA
            // counts against the route like a bail.
            self.jit_bailed(true);
        }
        match outcome {
            jit::Outcome::Match(_) => 1,
            jit::Outcome::NoMatch => 0,
            jit::Outcome::Bail => -1,
            jit::Outcome::Unsupported => {
                // Mirror run_jit. The ordinary path sees prefilter_off
                // and runs Naraku once, without charging a budget bail.
                self.jit.prefilter_off.store(true, Ordering::Relaxed);
                -2
            }
        }
    }
}
