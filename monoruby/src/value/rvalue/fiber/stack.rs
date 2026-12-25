//! The machine stacks fibers run on.
//!
//! A stack is its own anonymous mapping, [`FIBER_STACK_SIZE`] bytes with
//! the lowest page protected as a guard, and not a buffer of the global
//! allocator: a megabyte of mostly untouched address space is not what
//! the malloc-driven GC trigger is there to weigh (#2674 — at 256 KiB
//! each, twenty of them were 5 MB of "malloc growth", so making fibers
//! ran a collection every twenty). What a stack does cost while a fiber holds it is charged to
//! that trigger as [`HELD_STACK_WEIGHT`] instead, since only a
//! collection gives back the stack of a fiber that was dropped while
//! suspended (an Enumerator after one `next`).
//!
//! Stacks that are given back are kept in a process-wide pool, as
//! CRuby's fiber pool keeps them: taking one from there is no system
//! call, and its guard page is in place already. The pool is emptied of
//! what went unused at every collection ([`release_idle`]).

use std::ptr::NonNull;
use std::sync::Mutex;

use crate::FIBER_STACK_SIZE;
const _: () = assert!(crate::FIBER_STACK_BUDGET * 2 <= FIBER_STACK_SIZE);

/// How much of the bottom of a stack is inaccessible: one page of the
/// system's, which is 16 KB on Apple Silicon. Asking for less protects
/// the whole page all the same, so this is also where the usable part
/// of the stack starts.
fn guard_size() -> usize {
    // SAFETY: sysconf has no preconditions.
    let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
    if page > 0 { page as usize } else { 4096 }
}

/// What one stack in a fiber's hands counts for in the malloc-driven GC
/// trigger, rather than the size of the mapping: the page a fiber that
/// suspended in a shallow frame has touched (an Enumerator after its
/// first `next` holds 4 KB of its stack on x86-64 Linux) and as much
/// again for what the kernel keeps per mapping.
pub(super) const HELD_STACK_WEIGHT: isize = 8 * 1024;

/// How many free stacks the pool can keep; one given back beyond that is
/// unmapped. A program that drops its fibers suspended needs as many
/// stacks at a time as it makes fibers between two collections, and
/// mapping one (`mmap`, `mprotect`, the first page faults, `munmap`) is
/// several times what the rest of a fiber costs.
const POOL_MAX: usize = 512;

/// How many stacks stay pooled however long they go unused.
const POOL_KEEP: usize = 16;

/// The free stacks, as the addresses of their mappings, last in first
/// out. A fixed array: a stack is given back from inside the sweep, which
/// should not grow a `Vec`.
struct Pool {
    len: usize,
    /// The lowest `len` since the last [`Pool::drop_idle`]: that many
    /// stacks, the first of `stacks`, have not been taken since.
    low: usize,
    stacks: [usize; POOL_MAX],
}

impl Pool {
    const fn new() -> Self {
        Self {
            len: 0,
            low: 0,
            stacks: [0; POOL_MAX],
        }
    }

    /// The stack given back last, if there is one.
    fn take(&mut self) -> Option<usize> {
        let len = self.len.checked_sub(1)?;
        self.len = len;
        self.low = self.low.min(len);
        Some(self.stacks[len])
    }

    /// Keep `stack`, unless the pool is full (`false`).
    fn give(&mut self, stack: usize) -> bool {
        let len = self.len;
        if len == POOL_MAX {
            return false;
        }
        self.stacks[len] = stack;
        self.len = len + 1;
        true
    }

    /// Hand the stacks nothing has taken since the last call to `unmap`,
    /// all but [`POOL_KEEP`] of them, and forget them.
    fn drop_idle(&mut self, mut unmap: impl FnMut(usize)) {
        let idle = self.low.saturating_sub(POOL_KEEP);
        self.stacks[..idle].iter().for_each(|stack| unmap(*stack));
        self.stacks.copy_within(idle..self.len, 0);
        self.len -= idle;
        self.low = self.len;
    }
}

/// Process-wide rather than per interpreter: a stack is plain memory.
/// Only ever `try_lock`ed, so a fork that happens while another thread
/// holds it leaves the child without a pool and nothing worse.
static POOL: Mutex<Pool> = Mutex::new(Pool::new());

/// Unmap the pooled stacks no fiber has taken since the last call, but
/// for [`POOL_KEEP`] of them. Called at every collection: the pool then
/// holds what the program used over the last GC cycle, and a pooled
/// stack keeps the pages its fibers touched no longer than that.
pub(crate) fn release_idle() {
    if let Ok(mut pool) = POOL.try_lock() {
        pool.drop_idle(unmap);
    }
}

fn unmap(bottom: usize) {
    // SAFETY: a mapping `FiberStack::map` made, which nothing runs on
    // and which its last owner (a fiber, or the pool) has let go of.
    unsafe { libc::munmap(bottom as _, FIBER_STACK_SIZE) };
}

/// A stack a fiber owns. Dropping it gives it back.
#[derive(Debug)]
pub(super) struct FiberStack(NonNull<u8>);

impl FiberStack {
    /// A stack for a fiber that is about to start: one from the pool, or
    /// a new mapping. `Err` when the system has no room for one.
    pub(super) fn acquire() -> std::io::Result<Self> {
        let pooled = POOL.try_lock().ok().and_then(|mut pool| pool.take());
        let stack = match pooled.and_then(|bottom| NonNull::new(bottom as *mut u8)) {
            Some(bottom) => Self(bottom),
            None => Self::map()?,
        };
        crate::alloc::count_external_memory(HELD_STACK_WEIGHT);
        Ok(stack)
    }

    fn map() -> std::io::Result<Self> {
        #[cfg(target_os = "linux")]
        const FLAGS: libc::c_int = libc::MAP_PRIVATE | libc::MAP_ANON | libc::MAP_STACK;
        #[cfg(not(target_os = "linux"))]
        const FLAGS: libc::c_int = libc::MAP_PRIVATE | libc::MAP_ANON;
        // Twice the size is asked for and the surplus given back, so that
        // the stack starts at a multiple of its size: the bottom of the
        // stack some code runs on is then its stack pointer rounded down
        // (`machine_stack::room`). The two extra `munmap`s are paid once
        // per mapping, and a stack is reused through the pool.
        // SAFETY: a fresh anonymous mapping, owned by the value returned
        // but for the head and the tail unmapped here, which nothing else
        // has seen.
        let bottom = unsafe {
            let start = libc::mmap(
                std::ptr::null_mut(),
                2 * FIBER_STACK_SIZE,
                libc::PROT_READ | libc::PROT_WRITE,
                FLAGS,
                -1,
                0,
            );
            if start == libc::MAP_FAILED {
                return Err(std::io::Error::last_os_error());
            }
            let start = start as usize;
            let bottom = start.next_multiple_of(FIBER_STACK_SIZE);
            if bottom > start {
                libc::munmap(start as _, bottom - start);
            }
            let tail = FIBER_STACK_SIZE - (bottom - start);
            if tail > 0 {
                libc::munmap((bottom + FIBER_STACK_SIZE) as _, tail);
            }
            bottom as *mut libc::c_void
        };
        // The guard stays for the life of the mapping. A process at its
        // limit of mappings (`vm.max_map_count`: the guard splits the
        // mapping in two) is refused it and runs this stack unguarded.
        // SAFETY: the range is the bottom of the mapping just made.
        unsafe { libc::mprotect(bottom, guard_size(), libc::PROT_NONE) };
        Ok(Self(NonNull::new(bottom as *mut u8).unwrap()))
    }

    /// One past the highest address: where the stack starts.
    pub(super) fn top(&self) -> *mut u8 {
        // SAFETY: the mapping is `FIBER_STACK_SIZE` bytes long.
        unsafe { self.0.as_ptr().add(FIBER_STACK_SIZE) }
    }

    /// The lowest address a frame may use.
    #[cfg(feature = "prof")]
    pub(super) fn usable_bottom(&self) -> *mut u8 {
        // SAFETY: inside the mapping.
        unsafe { self.0.as_ptr().add(guard_size()) }
    }
}

impl Drop for FiberStack {
    fn drop(&mut self) {
        crate::alloc::count_external_memory(-HELD_STACK_WEIGHT);
        let bottom = self.0.as_ptr() as usize;
        let pooled = POOL.try_lock().is_ok_and(|mut pool| pool.give(bottom));
        if !pooled {
            unmap(bottom);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn idle(pool: &mut Pool) -> Vec<usize> {
        let mut dropped = vec![];
        pool.drop_idle(|stack| dropped.push(stack));
        dropped
    }

    #[test]
    fn the_pool_hands_out_the_stack_given_back_last() {
        let mut pool = Pool::new();
        assert_eq!(None, pool.take());
        assert!(pool.give(0x1000));
        assert!(pool.give(0x2000));
        assert_eq!(Some(0x2000), pool.take());
        assert_eq!(Some(0x1000), pool.take());
        assert_eq!(None, pool.take());
    }

    #[test]
    fn a_full_pool_refuses_a_stack() {
        let mut pool = Pool::new();
        for i in 0..POOL_MAX {
            assert!(pool.give(i + 1));
        }
        assert!(!pool.give(POOL_MAX + 1));
        assert_eq!(Some(POOL_MAX), pool.take());
        assert!(pool.give(POOL_MAX + 1));
    }

    #[test]
    fn the_pool_drops_what_went_unused_between_two_collections() {
        let mut pool = Pool::new();
        for i in 0..100 {
            assert!(pool.give(i + 1));
        }
        // Everything was given since the last call: nothing is idle yet.
        assert_eq!(Vec::<usize>::new(), idle(&mut pool));
        // 60 of the 100 are taken and given back, 40 are not touched.
        let taken: Vec<_> = (0..60).map(|_| pool.take().unwrap()).collect();
        taken.into_iter().rev().for_each(|s| assert!(pool.give(s)));
        // The oldest of the untouched go, `POOL_KEEP` of them stay.
        let expected: Vec<usize> = (1..=40 - POOL_KEEP).collect();
        assert_eq!(expected, idle(&mut pool));
        assert_eq!(100 - expected.len(), pool.len);
        // The rest is still handed out in order. The one stack this cycle
        // takes is kept on top of the `POOL_KEEP`.
        assert_eq!(Some(100), pool.take());
        assert!(pool.give(100));
        assert_eq!(75 - POOL_KEEP, idle(&mut pool).len());
        assert_eq!(POOL_KEEP + 1, pool.len);
        // A cycle that takes nothing leaves `POOL_KEEP` stacks, for good.
        assert_eq!(1, idle(&mut pool).len());
        assert_eq!(Vec::<usize>::new(), idle(&mut pool));
        assert_eq!(POOL_KEEP, pool.len);
        assert_eq!(Some(100), pool.take());
    }

    #[test]
    fn a_stack_is_writable_down_to_its_guard_and_reused() {
        let stack = FiberStack::acquire().unwrap();
        let top = stack.top();
        // SAFETY: both bytes are inside the mapping, above the guard.
        unsafe {
            top.sub(1).write(1);
            top.sub(FIBER_STACK_SIZE - guard_size()).write(2);
            assert_eq!(1, top.sub(1).read());
        }
        // At a multiple of its size (`machine_stack` relies on it).
        assert_eq!(0, top as usize % FIBER_STACK_SIZE);
        drop(stack);
        // Whatever the other tests of the process do to the pool in
        // between, taking and giving back many stacks stays sound.
        let stacks: Vec<_> = (0..POOL_MAX + 8)
            .map(|_| FiberStack::acquire().unwrap())
            .collect();
        for stack in &stacks {
            // SAFETY: inside the mapping.
            unsafe { stack.top().sub(8).write(3) };
        }
        let mut tops: Vec<_> = stacks.iter().map(|s| s.top() as usize).collect();
        tops.sort();
        tops.dedup();
        assert_eq!(stacks.len(), tops.len());
    }
}
