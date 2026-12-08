//! The Global VM Lock.
//!
//! Each Ruby `Thread` is a kernel thread, and the interpreter's shared
//! state (the heap, `Globals`, the JIT, the inline caches) is touched
//! only by the thread that holds this lock. The lock is released only at
//! safepoints and blocking regions, so a thread that does not hold it
//! always has GC-complete frames.
//!
//! Fairness matters more than throughput here: a holder that releases
//! and immediately re-acquires would starve everyone else (the classic
//! GVL convoy), so a release hands the lock *directly* to the longest
//! waiter, FIFO, and a yielding holder joins the back of the queue.

use std::collections::VecDeque;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Condvar, Mutex};

/// One kernel thread's handle on the lock. Created by
/// [`Gvl::register`], holds a parking slot the handoff wakes.
pub(crate) struct GvlThread {
    slot: Arc<Slot>,
    /// The [`CODE_EPOCH`](crate::codegen::CODE_EPOCH) this thread last
    /// serialized its instruction stream at (0: never).
    seen_code_epoch: AtomicU64,
}

/// A view of a [`GvlThread`]'s queue position, for the thread that
/// spawned it (the handle itself moves to the kernel thread).
pub(crate) struct GvlWaitProbe {
    slot: Arc<Slot>,
}

impl GvlThread {
    pub(crate) fn wait_probe(&self) -> GvlWaitProbe {
        GvlWaitProbe {
            slot: self.slot.clone(),
        }
    }
}

struct Slot {
    /// `true` once a releasing holder handed the lock to this thread.
    granted: Mutex<bool>,
    wake: Condvar,
}

struct State {
    /// Whether some thread holds the lock.
    held: bool,
    /// Threads waiting for the lock, oldest first.
    waiters: VecDeque<Arc<Slot>>,
    /// The thread that held the lock last (kept alive here, so a later
    /// thread's slot can never be mistaken for it). A thread that takes
    /// the lock back with nobody having held it in between skips the
    /// instruction-stream serialization: no other thread can have
    /// written JIT code meanwhile, since that is only done under the
    /// lock. `cpuid` exits to the hypervisor in a VM, and a C extension
    /// that releases the lock around every short library call (zlib's
    /// `rb_nogvl` per deflate step) would otherwise pay that each time.
    last: Option<Arc<Slot>>,
}

pub(crate) struct Gvl {
    state: Mutex<State>,
}

/// The GVL's state, held across a `fork(2)` by the forking thread
/// ([`Gvl::prepare_fork`]).
pub(crate) struct GvlForkGuard {
    state: std::sync::MutexGuard<'static, State>,
    /// The forking thread's slot: the child's only thread, and its
    /// holder.
    survivor: Arc<Slot>,
}

impl GvlForkGuard {
    /// The child's side: it has exactly one thread, the forking one,
    /// and that thread holds the lock. Forget every other registrant
    /// and waiter (their kernel threads do not exist here) and whatever
    /// grant was pending on the survivor's slot, then release the state
    /// on the thread that took it.
    pub(crate) fn reset_child(self) {
        let GvlForkGuard {
            mut state,
            survivor,
        } = self;
        state.held = true;
        state.waiters.clear();
        state.last = None;
        *survivor.granted.lock().unwrap_or_else(|e| e.into_inner()) = false;
    }
}

impl Gvl {
    /// A lock already held by its creator, the `Vm`'s own thread, whose
    /// handle is returned with it.
    pub(crate) fn new() -> (Self, GvlThread) {
        let gvl = Gvl {
            state: Mutex::new(State {
                held: true,
                waiters: VecDeque::new(),
                last: None,
            }),
        };
        let main = GvlThread {
            slot: Arc::new(Slot::new()),
            seen_code_epoch: AtomicU64::new(0),
        };
        (gvl, main)
    }

    /// Register a new kernel thread. It does not hold the lock yet;
    /// [`Gvl::acquire`] is its first step.
    pub(crate) fn register(&self) -> GvlThread {
        GvlThread {
            slot: Arc::new(Slot::new()),
            seen_code_epoch: AtomicU64::new(0),
        }
    }

    /// The thread is done for good. Must not hold the lock.
    pub(crate) fn unregister(&self, _th: GvlThread) {}

    /// Whether `th` is queued for the lock right now. A spawner waits
    /// for it before returning, so that its next release of the lock (a
    /// blocking call, [`Gvl::yield_now`], preemption) reaches the new
    /// thread.
    pub(crate) fn is_waiting(&self, probe: &GvlWaitProbe) -> bool {
        self.state
            .lock()
            .unwrap()
            .waiters
            .iter()
            .any(|w| Arc::ptr_eq(w, &probe.slot))
    }

    /// Whether any thread is queued for the lock.
    pub(crate) fn has_waiter(&self) -> bool {
        !self.state.lock().unwrap().waiters.is_empty()
    }

    /// Hold the lock's state across a `fork(2)`, on the forking thread
    /// (part of `crate::fork::prepare`). Another kernel thread may be
    /// inside `acquire` / `release` at the instant of the fork, holding
    /// `state`; the child, where that thread does not exist, would then
    /// block forever on its first `state.lock()`. Holding the state here
    /// makes that instant impossible. The parent drops the guard as soon
    /// as the fork returns; the child spends it on
    /// [`GvlForkGuard::reset_child`].
    pub(crate) fn prepare_fork(&'static self, th: &GvlThread) -> GvlForkGuard {
        GvlForkGuard {
            state: self.state.lock().unwrap_or_else(|e| e.into_inner()),
            survivor: th.slot.clone(),
        }
    }

    /// Take the lock, waiting FIFO behind earlier waiters.
    pub(crate) fn acquire(&self, th: &GvlThread) {
        {
            let mut st = self.state.lock().unwrap();
            if !st.held && st.waiters.is_empty() {
                st.held = true;
                let same = st.last.as_ref().is_some_and(|l| Arc::ptr_eq(l, &th.slot));
                if !same {
                    st.last = Some(th.slot.clone());
                }
                drop(st);
                if !same {
                    self.on_acquired(th);
                }
                return;
            }
            *th.slot.granted.lock().unwrap() = false;
            st.waiters.push_back(th.slot.clone());
        }
        #[cfg(feature = "prof")]
        let wait = crate::prof::wait_begin();
        let mut granted = th.slot.granted.lock().unwrap();
        while !*granted {
            granted = th.slot.wake.wait(granted).unwrap();
        }
        drop(granted);
        #[cfg(feature = "prof")]
        crate::prof::wait_end(wait, crate::prof::Wait::Gvl);
        self.on_acquired(th);
    }

    /// Give the lock up. If someone is waiting it is theirs at once
    /// (`held` never drops to `false` in between), so the releasing
    /// thread cannot snatch it back ahead of them.
    pub(crate) fn release(&self, _th: &GvlThread) {
        let mut st = self.state.lock().unwrap();
        debug_assert!(st.held);
        match st.waiters.pop_front() {
            Some(next) => {
                st.last = Some(next.clone());
                drop(st);
                *next.granted.lock().unwrap() = true;
                next.wake.notify_one();
            }
            None => st.held = false,
        }
    }

    /// Let a waiter run, if there is one: hand the lock to the oldest
    /// waiter and rejoin the queue at the back. With no waiter this is
    /// a single lock-and-look and the caller keeps the lock.
    ///
    /// The handoff and the requeue are one step under the state lock,
    /// not a `release` followed by an `acquire`: in between those the
    /// queue would be empty, and the thread just handed the lock could
    /// reach its own `yield_now` before the yielder was back in line,
    /// find nobody waiting and keep running. `Thread.pass` ping-pong
    /// (and everything built on it, such as the eviction of another
    /// thread's compiled frames while it waits here) relies on the
    /// yielder being the next in line the moment the other side runs.
    pub(crate) fn yield_now(&self, th: &GvlThread) {
        let next = {
            let mut st = self.state.lock().unwrap();
            debug_assert!(st.held);
            let Some(next) = st.waiters.pop_front() else {
                return;
            };
            st.last = Some(next.clone());
            *th.slot.granted.lock().unwrap() = false;
            st.waiters.push_back(th.slot.clone());
            next
        };
        *next.granted.lock().unwrap() = true;
        next.wake.notify_one();
        #[cfg(feature = "prof")]
        let wait = crate::prof::wait_begin();
        let mut granted = th.slot.granted.lock().unwrap();
        while !*granted {
            granted = th.slot.wake.wait(granted).unwrap();
        }
        drop(granted);
        #[cfg(feature = "prof")]
        crate::prof::wait_end(wait, crate::prof::Wait::Gvl);
        self.on_acquired(th);
    }

    /// The holder that just left may have written or patched JIT code
    /// (a compile, an entry jump reverted by a basic-op redefinition, a
    /// version word re-stamped by a salvage); it flushed on its side.
    /// This side serializes before it can execute any of it — but only
    /// when code was written since this thread last serialized: every
    /// write goes through `codegen::Jit` (emission ends in `finalize`,
    /// a patch is `apply_jmp_patch_address` or `mark_dirty`), and each of
    /// those moves `CODE_EPOCH`. Re-taking the lock nobody else held in between
    /// skips even the check (`State::last`). A warm server's threads hand
    /// the lock back and forth without compiling anything, and `cpuid`
    /// costs several microseconds in a VM.
    fn on_acquired(&self, th: &GvlThread) {
        let epoch = crate::codegen::CODE_EPOCH.load(Ordering::Acquire);
        if th.seen_code_epoch.swap(epoch, Ordering::Relaxed) != epoch {
            serialize_instruction_stream();
        }
    }
}

impl Slot {
    fn new() -> Self {
        Slot {
            granted: Mutex::new(false),
            wake: Condvar::new(),
        }
    }
}

/// Make code written by another thread visible to this one's
/// instruction fetch (the cross-modifying-code protocol: the writer
/// flushes, the executor serializes).
#[inline]
fn serialize_instruction_stream() {
    #[cfg(target_arch = "x86_64")]
    {
        // `cpuid` is used purely as a serializing instruction.
        let _ = core::arch::x86_64::__cpuid(0);
    }
    #[cfg(target_arch = "aarch64")]
    // SAFETY: `isb` has no operands and no preconditions.
    unsafe {
        core::arch::asm!("isb", options(nostack, preserves_flags));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::Ordering;
    use std::sync::atomic::AtomicUsize;
    use std::thread;
    use std::time::Duration;

    #[test]
    fn creator_holds_it() {
        let (gvl, main) = Gvl::new();
        assert!(gvl.state.lock().unwrap().held);
        gvl.yield_now(&main);
        assert!(gvl.state.lock().unwrap().held);
    }

    fn shared() -> (Arc<Gvl>, GvlThread) {
        let (gvl, main) = Gvl::new();
        (Arc::new(gvl), main)
    }

    fn waiters(gvl: &Gvl) -> usize {
        gvl.state.lock().unwrap().waiters.len()
    }

    fn wait_for_waiters(gvl: &Gvl, n: usize) {
        while waiters(gvl) < n {
            thread::sleep(Duration::from_millis(1));
        }
    }

    #[test]
    fn a_blocking_region_hands_the_lock_to_a_waiting_thread() {
        let (gvl, main) = shared();
        let ran_in_region = Arc::new(AtomicUsize::new(0));
        let other = {
            let (gvl, ran) = (gvl.clone(), ran_in_region.clone());
            let th = gvl.register();
            thread::spawn(move || {
                gvl.acquire(&th);
                ran.fetch_add(1, Ordering::SeqCst);
                gvl.release(&th);
                gvl.unregister(th);
            })
        };
        wait_for_waiters(&gvl, 1);
        assert_eq!(ran_in_region.load(Ordering::SeqCst), 0);
        gvl.release(&main);
        other.join().unwrap();
        gvl.acquire(&main);
        assert_eq!(ran_in_region.load(Ordering::SeqCst), 1);
        assert!(gvl.state.lock().unwrap().held);
    }

    #[test]
    fn waiters_are_served_in_arrival_order() {
        let (gvl, main) = shared();
        let order = Arc::new(Mutex::new(Vec::new()));
        let mut handles = vec![];
        for i in 0..3 {
            let (g, order) = (gvl.clone(), order.clone());
            let th = g.register();
            handles.push(thread::spawn(move || {
                g.acquire(&th);
                order.lock().unwrap().push(i);
                g.release(&th);
                g.unregister(th);
            }));
            // Each joins the queue before the next is spawned.
            wait_for_waiters(&gvl, i + 1);
        }
        gvl.release(&main);
        for h in handles {
            h.join().unwrap();
        }
        assert_eq!(*order.lock().unwrap(), vec![0, 1, 2]);
        gvl.acquire(&main);
    }

    #[test]
    fn yield_lets_the_waiter_run_and_rejoins_behind_it() {
        let (gvl, main) = shared();
        let order = Arc::new(Mutex::new(Vec::new()));
        let other = {
            let (gvl, order) = (gvl.clone(), order.clone());
            let th = gvl.register();
            thread::spawn(move || {
                gvl.acquire(&th);
                order.lock().unwrap().push("other");
                // The yielder is queued behind us by now; hand it back.
                gvl.release(&th);
                gvl.unregister(th);
            })
        };
        wait_for_waiters(&gvl, 1);
        gvl.yield_now(&main);
        order.lock().unwrap().push("main again");
        other.join().unwrap();
        assert_eq!(*order.lock().unwrap(), vec!["other", "main again"]);
    }

    /// A yielder is back in the queue by the time the thread it handed
    /// the lock to runs, so two threads that only ever `yield_now` to
    /// each other alternate strictly: neither side ever finds the queue
    /// empty and keeps the lock.
    #[test]
    fn a_yielder_is_queued_before_the_next_holder_runs() {
        const ROUNDS: usize = 200;
        let (gvl, main) = shared();
        let other = {
            let gvl = gvl.clone();
            let th = gvl.register();
            thread::spawn(move || {
                gvl.acquire(&th);
                for _ in 0..ROUNDS {
                    assert!(gvl.has_waiter(), "the yielder must already be in line");
                    gvl.yield_now(&th);
                }
                gvl.release(&th);
                gvl.unregister(th);
            })
        };
        wait_for_waiters(&gvl, 1);
        for _ in 0..ROUNDS {
            gvl.yield_now(&main);
            // Handed back by the other side's `yield_now`, so it is the
            // one in line now.
            assert!(gvl.has_waiter());
        }
        gvl.release(&main);
        other.join().unwrap();
        gvl.acquire(&main);
    }
}
