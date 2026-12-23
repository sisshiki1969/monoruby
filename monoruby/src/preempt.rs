//! Timeslice preemption for Ruby threads.
//!
//! A dedicated timer OS thread arms the poll word's PREEMPT lane every
//! [`TICK`] while two or more Ruby threads are alive. The VM and JIT
//! poll that word (any non-zero lane calls `execute_gc`) at every method
//! call and loop back-edge, so the tick makes the running thread reach
//! `execute_gc`, which consumes the lane and calls `scheduler::pass` —
//! i.e. preemption is exactly "as if every thread called `Thread.pass`
//! at its next safepoint", which hands the GVL to the longest waiter.
//!
//! The lane protocol (who sets/clears which byte of the word) lives in
//! poll_flag.rs; `execute_gc` consumes the PREEMPT lane through
//! [`crate::poll_flag::consume_preempt`]. This module owns only the
//! timer thread and the stress switches.
//!
//! ## Lifetime safety
//!
//! The timer runs on another OS thread and writes into JIT memory owned
//! by this thread's `Codegen`. `flag_addr` is behind a mutex: the timer
//! locks it around every write, and [`codegen_dropped`] (called from
//! `Codegen::drop`) zeroes it under the same lock before the memory is
//! freed — after that the timer can never dereference it again. (This is
//! why the timer does not use poll_flag.rs's registries: excluding
//! teardown needs the lock.)
//!
//! ## Starting and stopping the timer
//!
//! Whether a timer thread exists is one atomic word, [`Shared::run`]
//! (`IDLE` / `RUNNING` / `STOP_REQUESTED`), and both sides decide
//! through it alone. The timer leaves only by
//! `compare_exchange(STOP_REQUESTED, IDLE)`, so its "I am exiting" is
//! one atomic step; [`ensure_timer`] wants a timer by
//! `swap(RUNNING)` and spawns one exactly when the previous state was
//! `IDLE`. A stop request that races with a new thread is therefore
//! either withdrawn before the timer looks (the timer finds `RUNNING`
//! and keeps ticking) or seen after the timer has gone (the swap finds
//! `IDLE` and spawns a new one). Asking `JoinHandle::is_finished`
//! instead, as this module once did, left a window between the timer's
//! check of a stop flag and its return in which a new thread cleared the
//! flag, saw the old timer still running and started none: two live
//! threads and no preemption, so a main thread busy-waiting on the other
//! spun forever (#2475).
//!
//! ## Env switches
//!
//! - `MONORUBY_NO_PREEMPT=1` — never start the timer (cooperative-only,
//!   for debugging and bisection).
//! - `MONORUBY_PREEMPT_STRESS=1` — treat *every* poll-site visit as a
//!   preempt request and re-arm the lane after each poll, so every
//!   safepoint performs a switch attempt: the deterministic torture
//!   mode, the scheduling analog of `gc-stress`.

use std::sync::atomic::{AtomicU8, AtomicU32, Ordering};
use std::sync::{Arc, Mutex};

use crate::native_thread;
use crate::poll_flag::PREEMPT_LANE;

/// Timeslice; the same order of magnitude as CRuby's thread quantum.
const TICK: std::time::Duration = std::time::Duration::from_millis(10);

/// Keep the 2 MiB default stack the timer had through `std::thread`.
const STACK_SIZE: usize = 2 * 1024 * 1024;

/// [`Shared::run`]: no timer thread exists (or the one that existed has
/// committed to exiting and touches nothing more).
const IDLE: u8 = 0;
/// A timer thread exists and keeps ticking.
const RUNNING: u8 = 1;
/// A timer thread exists and exits at its next tick, unless the request
/// is withdrawn (back to `RUNNING`) first.
const STOP_REQUESTED: u8 = 2;

struct Shared {
    /// `IDLE` / `RUNNING` / `STOP_REQUESTED`: whether a timer thread
    /// exists and whether it should go on (see the module docs).
    run: AtomicU8,
    /// Address of this interpreter's poll word (0 = detached). The mutex
    /// makes timer writes and detachment mutually exclusive, so the
    /// timer can never write into freed JIT memory.
    flag_addr: Mutex<usize>,
}

pub(crate) struct State {
    shared: Arc<Shared>,
    timer: Option<native_thread::JoinHandle>,
}

impl State {
    pub(crate) fn new() -> Self {
        State {
            shared: Arc::new(Shared {
                run: AtomicU8::new(IDLE),
                flag_addr: Mutex::new(0),
            }),
            timer: None,
        }
    }
}

/// Per interpreter, like `ALLOC` / `CODEGEN` / `SCHEDULER`.
use crate::vm::PREEMPT_STATE as STATE;

fn no_preempt() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var_os("MONORUBY_NO_PREEMPT").is_some())
}

pub(crate) fn stress() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var_os("MONORUBY_PREEMPT_STRESS").is_some())
}

/// Register the interpreter's poll-word address (from `Codegen` init).
pub(crate) fn register_flag(addr: *mut u32) {
    STATE.with(|st| {
        *st.borrow().shared.flag_addr.lock().unwrap() = addr as usize;
    });
    if stress() {
        // Arm the very first poll; `stress_renudge` re-arms after each one.
        // SAFETY: `addr` is the live poll word just registered.
        unsafe { &*(addr as *const AtomicU32) }.fetch_or(PREEMPT_LANE, Ordering::Relaxed);
    }
}

/// `Codegen` is being dropped: detach the flag so the timer can never
/// write into freed JIT memory, and let the timer wind down.
pub(crate) fn codegen_dropped() {
    // `try_with`: a `Codegen` dropped after its interpreter is gone
    // (`Vm::drop` detached the flag itself, see [`detach`]) or on a
    // thread that never had one has no timer to detach from.
    let _ = STATE.try_with(|st| detach(&st.borrow()));
}

/// Zero the timer's copy of the poll-word address and ask it to stop.
pub(crate) fn detach(st: &State) {
    *st.shared.flag_addr.lock().unwrap() = 0;
    request_stop(&st.shared);
}

/// Ask a running timer to exit at its next tick. Only `RUNNING` moves:
/// an `IDLE` word has no timer to stop, and turning it into
/// `STOP_REQUESTED` would make the next [`on_thread_count`] believe a
/// timer still exists.
fn request_stop(shared: &Shared) {
    let _ =
        shared
            .run
            .compare_exchange(RUNNING, STOP_REQUESTED, Ordering::AcqRel, Ordering::Acquire);
}

/// The timer's decision after a sleep: `true` to exit. Exiting is the
/// `STOP_REQUESTED -> IDLE` exchange itself, so once it succeeds the
/// next [`on_thread_count`] that wants a timer sees `IDLE` and starts
/// a new one.
fn timer_should_exit(shared: &Shared) -> bool {
    shared
        .run
        .compare_exchange(STOP_REQUESTED, IDLE, Ordering::AcqRel, Ordering::Acquire)
        .is_ok()
}

/// Have a timer running, or fail with the reason the kernel gave.
///
/// `Thread.new` asks for it *before* it starts the thread: at the
/// process's thread limit the timer may be the one that no longer fits,
/// and then the call can still raise ThreadError with nothing started
/// (#2968). Two threads without a timer would be no way out: one that
/// waits for the other in a busy loop would never let it run.
pub(crate) fn ensure_timer() -> std::io::Result<()> {
    if no_preempt() || stress() {
        return Ok(());
    }
    STATE.with(|st| {
        let mut st = st.borrow_mut();
        // `RUNNING` or `STOP_REQUESTED`: the timer is still there and
        // now keeps going. `IDLE`: it is gone, or has committed to
        // leaving, so start a new one.
        if st.shared.run.swap(RUNNING, Ordering::AcqRel) == IDLE {
            // The old timer, if any, did its last step in
            // `timer_should_exit` and only returns from here on, so
            // its handle is dropped rather than joined.
            drop(st.timer.take());
            let shared = st.shared.clone();
            // Like the Ruby thread, the timer must start in a forked
            // child even if it inherited std's stack handler lock.
            match native_thread::spawn(STACK_SIZE, move || timer_loop(shared)) {
                Ok(timer) => st.timer = Some(timer),
                Err(err) => {
                    st.shared.run.store(IDLE, Ordering::Release);
                    return Err(err);
                }
            }
        }
        Ok(())
    })
}

/// The live (non-dead) thread count changed. The timer runs exactly
/// while a timeslice switch could be useful (>= 2 live threads), so a
/// single-threaded program pays nothing: no timer, no nudges, no extra
/// poll hits.
pub(crate) fn on_thread_count(live: usize) {
    if live >= 2 {
        // `Thread.new` has started it already ([`ensure_timer`]), so
        // this only withdraws a stop request. Should it be gone after
        // all and not start, the next change of the count tries again.
        let _ = ensure_timer();
    } else if !no_preempt() && !stress() {
        STATE.with(|st| request_stop(&st.borrow().shared));
    }
}

fn timer_loop(shared: Arc<Shared>) {
    loop {
        std::thread::sleep(TICK);
        if timer_should_exit(&shared) {
            return;
        }
        let addr = shared.flag_addr.lock().unwrap();
        if *addr != 0 {
            // SAFETY: non-zero only while the owning `Codegen` is alive;
            // the lock excludes concurrent detachment.
            let flag = unsafe { &*(*addr as *const AtomicU32) };
            flag.fetch_or(PREEMPT_LANE, Ordering::Relaxed);
        }
    }
}

/// What a `fork(2)` has to hand the child instead of the timer's lock.
///
/// The timer thread takes `flag_addr`'s mutex at every tick, and it is
/// not one of the threads a child gets: a fork that catches it holding
/// the lock leaves the child a mutex nobody will ever unlock, and the
/// child then blocks the first time it touches the poll word — in
/// practice at its own exit, where dropping `Codegen` calls
/// [`codegen_dropped`]. (`fork::prepare` holds the other process-wide
/// locks across the fork instead. That does not work here: the timer is
/// not quiesced for the fork, it just ticks.)
///
/// So the child does not inherit the lock at all. The forking thread
/// reads the poll-word address here, before the fork, and
/// [`ForkState::reset_child`] gives the child a whole new [`Shared`]
/// carrying it — the inherited one is simply abandoned, locked or not.
pub(crate) struct ForkState {
    flag_addr: usize,
}

/// Snapshot the poll-word address for a `fork(2)` — see [`ForkState`].
/// Runs on the forking thread before the fork; the timer holds the lock
/// only for the length of one `fetch_or`, so this cannot wedge.
pub(crate) fn prepare_fork() -> ForkState {
    let flag_addr = STATE
        .try_with(|st| *st.borrow().shared.flag_addr.lock().unwrap())
        .unwrap_or(0);
    ForkState { flag_addr }
}

impl ForkState {
    /// Give a freshly forked child its own timer state.
    ///
    /// The parent's timer does not exist here. Even dropping its handle
    /// would call `pthread_detach` on a potentially reclaimed thread
    /// descriptor (#2423). Abandon the handle and replace `Shared` with a
    /// fresh one holding the same poll-word address. A live timer's
    /// `Arc` clone keeps the old allocation alive in the child. When the
    /// child runs two Ruby threads, [`on_thread_count`] starts a timer
    /// of its own against the new `Shared`.
    pub(crate) fn reset_child(self) {
        let _ = STATE.try_with(|st| {
            let mut st = st.borrow_mut();
            st.shared = Arc::new(Shared {
                run: AtomicU8::new(IDLE),
                flag_addr: Mutex::new(self.flag_addr),
            });
            std::mem::forget(st.timer.take());
        });
    }
}

/// Stress mode: re-arm the lane so the very next poll site fires again.
pub(crate) fn stress_renudge() {
    if !stress() {
        return;
    }
    crate::poll_flag::set_preempt();
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Install a stand-in for a timer thread that has not returned yet:
    /// a thread parked until the returned sender is dropped. Its
    /// `JoinHandle` is not finished, which is what made #2475 possible.
    fn fake_timer(run: u8) -> (libc::pthread_t, std::sync::mpsc::Sender<()>) {
        let (tx, rx) = std::sync::mpsc::channel::<()>();
        let handle = native_thread::spawn(STACK_SIZE, move || {
            let _ = rx.recv();
        })
        .unwrap();
        let id = handle.id();
        STATE.with(|st| {
            let mut st = st.borrow_mut();
            st.shared.run.store(run, Ordering::Release);
            st.timer = Some(handle);
        });
        (id, tx)
    }

    fn timer_id() -> Option<libc::pthread_t> {
        STATE.with(|st| st.borrow().timer.as_ref().map(|t| t.id()))
    }

    fn run_state() -> u8 {
        STATE.with(|st| st.borrow().shared.run.load(Ordering::Acquire))
    }

    /// Stop a real timer started by a test and wait for it to leave.
    fn wind_down() {
        on_thread_count(1);
        let t = STATE.with(|st| st.borrow_mut().timer.take());
        if let Some(t) = t {
            t.join().unwrap();
        }
        assert_eq!(run_state(), IDLE);
    }

    /// #2475: the timer commits to exiting (a thread died) and, before it
    /// has returned, a new thread makes the count 2 again. A new timer
    /// must start even though the old one's handle is not finished yet;
    /// the old code checked `is_finished`, found it running, started
    /// none, and left two threads with no preemption.
    #[test]
    fn a_timer_starts_when_the_old_one_has_committed_to_exiting() {
        if no_preempt() || stress() {
            return;
        }
        let (old, release) = fake_timer(RUNNING);
        // A thread dies.
        on_thread_count(1);
        assert_eq!(run_state(), STOP_REQUESTED);
        // The old timer wakes up and decides to exit; it has not returned.
        assert!(timer_should_exit(
            &STATE.with(|st| st.borrow().shared.clone())
        ));
        assert_eq!(run_state(), IDLE);
        // `Thread.new`.
        on_thread_count(2);
        assert_eq!(run_state(), RUNNING);
        let new = timer_id().unwrap();
        assert_ne!(new, old, "no new timer was started");
        drop(release);
        wind_down();
    }

    /// The other order: the stop request is withdrawn before the timer
    /// looks. The old timer goes on ticking and no second one starts.
    #[test]
    fn a_withdrawn_stop_keeps_the_old_timer() {
        if no_preempt() || stress() {
            return;
        }
        let (old, release) = fake_timer(RUNNING);
        on_thread_count(1);
        on_thread_count(2);
        assert_eq!(run_state(), RUNNING);
        assert!(!timer_should_exit(
            &STATE.with(|st| st.borrow().shared.clone())
        ));
        assert_eq!(timer_id(), Some(old));
        // Retire the stand-in by hand: it never looks at the word.
        STATE.with(|st| st.borrow().shared.run.store(IDLE, Ordering::Release));
        drop(release);
        let t = STATE.with(|st| st.borrow_mut().timer.take()).unwrap();
        t.join().unwrap();
    }

    /// A stop request with no timer leaves the word `IDLE`, so the next
    /// `on_thread_count(2)` still starts one.
    #[test]
    fn a_stop_without_a_timer_does_not_block_the_next_start() {
        if no_preempt() || stress() {
            return;
        }
        assert_eq!(run_state(), IDLE);
        on_thread_count(1);
        STATE.with(|st| detach(&st.borrow()));
        assert_eq!(run_state(), IDLE);
        on_thread_count(2);
        assert_eq!(run_state(), RUNNING);
        assert!(timer_id().is_some());
        wind_down();
    }

    /// The hazard [`ForkState`] exists for: a `fork(2)` that catches the
    /// timer thread holding `flag_addr`. That thread is not one of the
    /// child's, so in the child the lock is held by nobody and released
    /// by nobody — and the child blocks the first time it takes it,
    /// which is at its own exit, in [`codegen_dropped`]. Here the fork
    /// is simulated by leaking the guard: without `reset_child` the
    /// `codegen_dropped` below never returns.
    #[test]
    fn reset_child_abandons_the_lock_the_timer_held_at_the_fork() {
        let mut word: u32 = 0;
        let addr = &mut word as *mut u32;
        register_flag(addr);
        // The forking thread's snapshot, taken before the fork.
        let forked = prepare_fork();
        // The timer, caught mid-tick.
        STATE.with(|st| std::mem::forget(st.borrow().shared.flag_addr.lock().unwrap()));
        forked.reset_child();
        // The child's own state: same poll word, a lock it can take.
        STATE.with(|st| {
            assert_eq!(*st.borrow().shared.flag_addr.lock().unwrap(), addr as usize);
            assert!(st.borrow().timer.is_none());
        });
        codegen_dropped();
        STATE.with(|st| assert_eq!(*st.borrow().shared.flag_addr.lock().unwrap(), 0));
    }
}
