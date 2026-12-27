//! Naraku owns the scratch state of each match. The program still needs
//! exclusive access while it fills DFA caches or upgrades its fast compile.
//! A stateless program could be shared, but we keep the same lock for both.
//! The interpreter matches one regex from one thread at a time (the GVL), but
//! the test harness runs several interpreters in one process, and a
//! compiled `Regex` may be shared between them through a cache. So the
//! matcher has a lock around the program, a spin lock since
//! a matching never blocks and the lock is all but never contended.

use crate::*;
use std::sync::atomic::{AtomicBool, Ordering};
#[cfg(target_arch = "x86_64")]
use std::sync::atomic::{AtomicPtr, AtomicU32};

// Both the Rust region and the JIT store each capture as two usize words.
// Naraku takes a C array of { size_t begin, end } over the same storage.
const _: () = {
    use std::mem::{align_of, offset_of, size_of};
    assert!(size_of::<nk_span_t>() == size_of::<[usize; 2]>());
    assert!(align_of::<nk_span_t>() == align_of::<usize>());
    assert!(offset_of!(nk_span_t, begin) == 0);
    assert!(offset_of!(nk_span_t, end) == size_of::<usize>());
};

// Naraku borrows the settings for a single call. The callbacks read the
// current clock and thread-local deadline, including on a JIT bailout.
const SETTINGS: nk_match_settings_t = nk_match_settings_t {
    match_limits: std::ptr::null(),
    match_options: std::ptr::null(),
    clock: Some(clock),
    clock_data: std::ptr::null_mut(),
    interrupt_check: Some(timeout::interrupt_check),
    interrupt_data: std::ptr::null_mut(),
};

pub(crate) struct Matcher {
    program: *mut nk_program_t,
    busy: AtomicBool,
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

// SAFETY: the program is accessed exclusively under `busy`.
unsafe impl Send for Matcher {}
unsafe impl Sync for Matcher {}

impl Drop for Matcher {
    fn drop(&mut self) {
        // SAFETY: `&mut self`: nothing else uses the program.
        unsafe {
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
        predicate: bool,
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
        if predicate && start == 0 && code.prefer_engine(heystack) {
            return None;
        }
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
        if let Some(found) = self.run_jit(heystack, start, search, captures, false) {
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
        // Both ends are inclusive and bound the *starts*, not the bytes
        // a match may read. Backward searches put \G at the upper end.
        let starts = match search {
            Search::Forward { last } => nk_span_t {
                begin: start,
                end: last,
            },
            Search::Backward { last } => nk_span_t {
                begin: last,
                end: start,
            },
            Search::At => nk_span_t {
                begin: start,
                end: start,
            },
        };
        let mut m = nk_match_t {
            captures: captures.cast(),
            tried_at: 0,
        };
        let mut matched = false;
        let (p, len) = (heystack.as_ptr(), heystack.len());
        let cache = encoding_cache();
        let _held = self.lock();
        // SAFETY: the subject and settings live through this call and
        // captures has space for the whole match and all the groups.
        let err = unsafe {
            match search {
                Search::Backward { .. } => nk_match_backward(
                    self.program,
                    &SETTINGS,
                    cache,
                    p,
                    len,
                    starts,
                    false,
                    &mut m,
                    &mut matched,
                ),
                _ => nk_match(
                    self.program,
                    &SETTINGS,
                    cache,
                    p,
                    len,
                    starts,
                    false,
                    &mut m,
                    &mut matched,
                ),
            }
        };
        if err != NK_SUCCESS {
            return Err(OnigmoError::from_match_error(err));
        }
        Ok(matched.then_some(match search {
            Search::At => start,
            _ => m.tried_at,
        }))
    }

    /// Whether a search from `start` finds a match.
    pub(crate) fn exists(&self, heystack: &[u8], start: usize) -> Result<bool, OnigmoError> {
        #[cfg(target_arch = "x86_64")]
        {
            let mut caps = std::mem::MaybeUninit::<[usize; 2 * jit::MAX_GROUPS]>::uninit();
            let search = Search::Forward {
                last: heystack.len(),
            };
            if let Some(found) = self.run_jit(
                heystack,
                start,
                search,
                caps.as_mut_ptr() as *mut usize,
                true,
            ) {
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
        let _held = self.lock();
        // SAFETY: as in run_engine. A null match requests only existence.
        let err = unsafe {
            nk_match(
                self.program,
                &SETTINGS,
                cache,
                p,
                len,
                nk_span_t {
                    begin: start,
                    end: len,
                },
                true,
                std::ptr::null_mut(),
                &mut matched,
            )
        };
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
                // A look for the needle goes on past no match.
                if let Some(next) = code.look(s, start) {
                    let all = Search::Forward { last: s.len() };
                    let mut caps = vec![usize::MAX; n];
                    let first = self.run_engine(s, start, all, caps.as_mut_ptr()).unwrap();
                    assert!(
                        first.is_none_or(|at| next.is_some_and(|next| next <= at)),
                        "look: subject={:?} start={start} next={next:?} match={first:?}",
                        String::from_utf8_lossy(s)
                    );
                }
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

    /// Called on a bail, an intentional handoff (-3), or every direct result in verify mode.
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

    /// Whether the code of a `^` program looks for a needle.
    #[cfg(test)]
    pub(crate) fn jit_looks(&self) -> bool {
        self.jit_compile(true)
            .is_some_and(|code| code.look(b"", 0).is_some())
    }

    /// Check a full class prefix, only on compiled anchored predicates.
    pub(crate) unsafe extern "C" fn predicate_run_prefix(&self, ptr: *const u8, len: usize) -> i64 {
        // SAFETY: the same published-code and subject lifetime guarantees
        // as predicate_long. The predicate has not entered its large frame.
        let code = unsafe { &*self.jit.code.load(Ordering::Acquire) };
        let s = unsafe { std::slice::from_raw_parts(ptr, len) };
        code.prefer_engine(s) as i64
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

/// Caller-provided storage, borrowed at a fixed address until the walk ends.
/// Keeping it on the caller's stack avoids a heap allocation per string.
pub struct MatchStorage(std::mem::MaybeUninit<nk_match_iter_t>);

impl Default for MatchStorage {
    fn default() -> Self {
        Self(std::mem::MaybeUninit::uninit())
    }
}

/// A forward walk of one text subject. Iterate only in code that cannot
/// call back into the same regexp: the program is locked until drop.
/// The raw pointer also keeps the walk thread-local, like its encoding cache.
pub struct MatchIter<'a> {
    iter: *mut nk_match_iter_t,
    _storage: std::marker::PhantomData<&'a mut MatchStorage>,
    _held: Held<'a>,
    groups: usize,
    done: bool,
}

impl Regex {
    /// Leave short strings, byte runs and cheap compiled searches on
    /// their normal paths. Count cold searches normally so they can warm
    /// the JIT. Once a long route has been switched off, reuse the VM
    /// scratch instead of allocating it again for each matching. Groups
    /// are no reason to do so earlier: the code finds them along with the
    /// match, where naraku runs its virtual machine after the DFA.
    pub fn prefer_iter(&self, len: usize) -> bool {
        if len < 128 || self.byte_run.is_some() {
            return false;
        }
        #[cfg(target_arch = "x86_64")]
        {
            let jit = &self.matcher.jit;
            jit.off.load(Ordering::Relaxed) || jit.prefilter_off.load(Ordering::Relaxed)
        }
        #[cfg(not(target_arch = "x86_64"))]
        true
    }

    /// A non-reentrant walk for scan, template gsub and split. Use ordinary
    /// searches for byte runs and when the program is already in use.
    pub fn match_iter<'a>(
        &'a self,
        text: &'a str,
        storage: &'a mut MatchStorage,
    ) -> Option<MatchIter<'a>> {
        if self.byte_run.is_some() {
            return None;
        }
        let busy = &self.matcher.busy;
        busy.compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .ok()?;
        let held = Held(busy);
        let iter = storage.0.as_mut_ptr();
        let settings: &'static nk_match_settings_t = &SETTINGS;
        // SAFETY: the lock, the exclusive storage borrow and both shared
        // borrows last until destroy. The settings are promoted to static
        // storage. Only the pointer moves, never the initialized C object.
        unsafe {
            nk_match_iter_init(
                iter,
                self.matcher.program,
                settings,
                encoding_cache(),
                text.as_ptr(),
                text.len(),
                nk_span_t {
                    begin: 0,
                    end: text.len(),
                },
                false,
            );
        }
        Some(MatchIter {
            iter,
            _storage: std::marker::PhantomData,
            _held: held,
            groups: self.num_captures + 1,
            done: false,
        })
    }
}

impl MatchIter<'_> {
    /// Returns the attempted position (before any `\K`). The next call
    /// starts at the previous end, subject to Naraku's empty-match rules.
    pub fn next_with_region(&mut self, region: &mut Region) -> Result<Option<usize>, OnigmoError> {
        if self.done {
            return Ok(None);
        }
        region.prepare(self.groups);
        let mut m = nk_match_t {
            captures: region.as_mut_ptr().cast(),
            tried_at: 0,
        };
        let mut matched = false;
        // SAFETY: the cursor still owns the borrow and the program lock.
        // Region has one span for the whole match and one for each group.
        let err = unsafe { nk_match_iter_next(self.iter, &mut m, &mut matched) };
        self.done = !matched || err != NK_SUCCESS;
        if err != NK_SUCCESS {
            return Err(OnigmoError::from_match_error(err));
        }
        Ok(matched.then_some(m.tried_at))
    }
}

impl Drop for MatchIter<'_> {
    fn drop(&mut self) {
        // SAFETY: exactly once after init and before releasing the lock.
        unsafe { nk_match_iter_destroy(self.iter) };
    }
}
