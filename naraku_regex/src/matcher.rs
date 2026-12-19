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
        }
    }

    /// `nk_program_linear_time`, which compiles the whole program first
    /// (naraku compiles lazily): only asked for by `Regexp.linear_time?`.
    pub(crate) fn linear_time(&self) -> bool {
        let _held = self.lock();
        // SAFETY: under the lock.
        unsafe { nk_program_linear_time(self.program) }
    }

    pub(crate) fn program_size(&self) -> usize {
        let _held = self.lock();
        // SAFETY: under the lock.
        unsafe { nk_program_size(self.program) }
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
}
