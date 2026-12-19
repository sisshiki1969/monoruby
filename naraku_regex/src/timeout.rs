//! A deadline the matchings observe.
//!
//! Catastrophic backtracking happens inside one search call, so nothing
//! outside the engine can interrupt it. naraku calls an interrupt check
//! from time to time during a matching (`nk_match_settings_t`); this module
//! is that check: it reads a thread-local deadline and, past it, stops the
//! matching, which surfaces as [`crate::OnigmoError::is_timeout`].
//!
//! The deadline is per thread and scoped, so a caller that sets one for
//! its own match cannot leak it into an unrelated match on the same
//! thread, including a nested one, since the guard restores whatever was
//! in place before it.

use std::cell::Cell;
use std::time::Instant;

thread_local! {
    /// `None` when no deadline is in force, which is the common case and
    /// the one the check makes cheapest.
    static DEADLINE: Cell<Option<Instant>> = const { Cell::new(None) };
}

/// The interrupt check of every matching. It runs on naraku's C stack,
/// so it must not unwind; everything it does is panic-free.
pub(crate) unsafe extern "C" fn interrupt_check(_: *mut std::ffi::c_void) -> bool {
    DEADLINE
        .try_with(|d| matches!(d.get(), Some(deadline) if Instant::now() >= deadline))
        .unwrap_or(false)
}

/// The Onigmo-compatible API (a C extension's `onig_search`) calls the
/// same check, through `csrc/xcheck.c`.
fn install_c_hook_once() {
    static ONCE: std::sync::Once = std::sync::Once::new();
    // SAFETY: written once, before any matching reads it under a deadline.
    ONCE.call_once(|| unsafe {
        crate::naraku_regex_interrupt_hook = Some(interrupt_check);
    });
}

/// Restores the enclosing deadline when dropped, so deadlines nest.
#[derive(Debug)]
pub struct DeadlineGuard {
    previous: Option<Instant>,
}

impl Drop for DeadlineGuard {
    fn drop(&mut self) {
        let _ = DEADLINE.try_with(|d| d.set(self.previous));
    }
}

/// Stop any matching still running on this thread at `deadline` with a
/// timeout error, until the returned guard is dropped. `None` suspends the
/// enclosing deadline rather than inheriting it.
#[must_use = "the deadline is only in force while the guard is alive"]
pub fn set_deadline(deadline: Option<Instant>) -> DeadlineGuard {
    install_c_hook_once();
    let previous = DEADLINE.with(|d| d.replace(deadline));
    DeadlineGuard { previous }
}

/// [`set_deadline`] for a duration measured from now. `None` is no
/// timeout.
#[must_use = "the deadline is only in force while the guard is alive"]
pub fn set_timeout(timeout: Option<std::time::Duration>) -> DeadlineGuard {
    set_deadline(timeout.map(|t| Instant::now() + t))
}

/// The deadline in force on this thread, if any.
pub fn deadline() -> Option<Instant> {
    DEADLINE.with(|d| d.get())
}
