//! How much of the machine stack is left: the check a native recursion
//! makes at each step.
//!
//! The interpreter guards the *Ruby* frames: pushing one compares the
//! stack pointer with `Executor::stack_limit` and raises
//! `SystemStackError`. That limit stops well above the bottom of the
//! stack (`NATIVE_STACK_HEADROOM`, `FIBER_STACK_BUDGET`), and what is
//! below it belongs to the Rust frames of whatever runs beneath the
//! deepest Ruby frame. A builtin that recurses in Rust over data or
//! source of the program's making (`Marshal.dump` of a nested Array, the
//! hash of one, lowering and compiling a nested expression) goes as deep
//! as that data, pushes no Ruby frame on the way, and so met nothing
//! before the guard page: the process died where CRuby, whose
//! SIGSEGV handler turns a machine stack overflow into the exception,
//! raises `SystemStackError` (#2743).
//!
//! [`check`] is that comparison for the machine stack. It needs no
//! `Executor` (the parser and the bytecode compiler have none): which
//! stack the caller is on is read off the stack pointer. A thread's own
//! stack is asked of the platform once per thread; anything else is the
//! stack of a fiber, and those are mapped at a multiple of their size
//! (`FiberStack::map`), so the bottom of one is its stack pointer rounded
//! down.
//!
//! The two C engines recurse too, and cannot ask: prism while it parses
//! and naraku while it compiles a pattern. Both bound their own nesting
//! (prism's `PRISM_DEPTH_MAXIMUM`, the parse depth limit of a regexp), so
//! what one call can take is known, and [`with_room`] runs the call on a
//! stack mapped for the occasion when the one at hand may be too small
//! for it: megabytes at the limit, where a fiber has one in all.

use std::cell::Cell;

use crate::{FIBER_STACK_SIZE, MonorubyErr, Result};

/// What a native recursion leaves of a thread's stack for the leaves of
/// the recursion (the conversion of an element, a collection, building
/// the error) and for unwinding.
const THREAD_RESERVE: usize = 256 * 1024;

/// The same for a fiber's stack, which is `FIBER_STACK_SIZE` in all.
const FIBER_RESERVE: usize = 128 * 1024;
const _: () = assert!(FIBER_STACK_SIZE.is_power_of_two());
const _: () = assert!(crate::FIBER_STACK_BUDGET + 4 * FIBER_RESERVE <= FIBER_STACK_SIZE);

/// The most of a thread's stack that is taken for one. Under
/// `ulimit -s unlimited` the platform's answer for the main thread
/// reaches down to the nearest mapping, where a fiber's stack may come
/// to lie later.
const THREAD_STACK_MAX: usize = 1 << 30;

/// What [`with_room`] maps beyond what it was asked for, and what a
/// check made on such a stack leaves of it.
const BORROWED_RESERVE: usize = 64 * 1024;

thread_local! {
    /// `[bottom, top)` of the calling thread's own stack. `(0, 0)` until
    /// it is asked for; `(0, usize::MAX)` where the platform does not
    /// tell, which makes every check pass.
    static THREAD_STACK: Cell<(usize, usize)> = const { Cell::new((0, 0)) };

    /// `[bottom, top)` of the stack [`with_room`] mapped and is running
    /// its closure on, `(0, 0)` when there is none.
    static BORROWED_STACK: Cell<(usize, usize)> = const { Cell::new((0, 0)) };
}

/// Roughly the stack pointer: the address of a local of the caller's
/// frame (this is inlined).
#[inline(always)]
fn stack_pointer() -> usize {
    let marker = 0u8;
    std::hint::black_box(&marker) as *const u8 as usize
}

/// The lowest address of the calling thread's native stack, when the
/// platform tells it. For the process's main thread this follows
/// `ulimit -s`.
pub(crate) fn thread_stack_bottom() -> Option<usize> {
    let (bottom, top) = thread_stack();
    (top != usize::MAX).then_some(bottom)
}

fn thread_stack() -> (usize, usize) {
    let known = THREAD_STACK.get();
    if known.1 != 0 {
        return known;
    }
    let stack = match native_thread_stack() {
        Some((bottom, top)) => (bottom.max(top.saturating_sub(THREAD_STACK_MAX)), top),
        None => (0, usize::MAX),
    };
    THREAD_STACK.set(stack);
    stack
}

/// `[bottom, top)` of the calling thread's stack, from the platform.
fn native_thread_stack() -> Option<(usize, usize)> {
    #[cfg(target_os = "linux")]
    {
        let mut attr = std::mem::MaybeUninit::<libc::pthread_attr_t>::uninit();
        // SAFETY: `pthread_getattr_np` initializes `attr` when it returns 0,
        // and it is destroyed once read.
        unsafe {
            if libc::pthread_getattr_np(libc::pthread_self(), attr.as_mut_ptr()) != 0 {
                return None;
            }
            let mut addr = std::ptr::null_mut();
            let mut size = 0;
            let r = libc::pthread_attr_getstack(attr.as_ptr(), &mut addr, &mut size);
            libc::pthread_attr_destroy(attr.as_mut_ptr());
            let bottom = addr as usize;
            (r == 0 && !addr.is_null()).then(|| (bottom, bottom.saturating_add(size)))
        }
    }
    #[cfg(target_os = "macos")]
    {
        // SAFETY: plain queries about the calling thread.
        unsafe {
            let this = libc::pthread_self();
            let top = libc::pthread_get_stackaddr_np(this) as usize;
            let size = libc::pthread_get_stacksize_np(this);
            top.checked_sub(size).map(|bottom| (bottom, top))
        }
    }
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    {
        None
    }
}

/// How much of the stack the caller runs on is left above the reserve:
/// what a native recursion may still use.
#[inline]
pub(crate) fn room() -> usize {
    let sp = stack_pointer();
    let (bottom, top) = THREAD_STACK.get();
    if bottom <= sp && sp < top {
        return (sp - bottom).saturating_sub(THREAD_RESERVE);
    }
    room_off_the_thread_stack(sp)
}

/// [`room`] when *sp* is not on the thread's stack as far as is known:
/// the thread's stack has not been asked for yet, or this is a fiber.
#[inline(never)]
fn room_off_the_thread_stack(sp: usize) -> usize {
    let (bottom, top) = thread_stack();
    if bottom <= sp && sp < top {
        return (sp - bottom).saturating_sub(THREAD_RESERVE);
    }
    let (bottom, top) = BORROWED_STACK.get();
    if bottom <= sp && sp < top {
        return (sp - bottom).saturating_sub(BORROWED_RESERVE);
    }
    // A fiber's stack: mapped at a multiple of its size, so these bits
    // are the distance from its bottom.
    (sp & (FIBER_STACK_SIZE - 1)).saturating_sub(FIBER_RESERVE)
}

/// One step of a native recursion over something the program shaped:
/// `SystemStackError` when the machine stack is about to run out.
///
/// Call it once per nesting level, where the recursion goes one deeper.
#[inline]
pub(crate) fn check() -> Result<()> {
    if room() == 0 {
        return Err(overflow());
    }
    Ok(())
}

#[cold]
#[inline(never)]
fn overflow() -> MonorubyErr {
    MonorubyErr::system_stack_error()
}

/// What one level of a native recursion answers when the error is passed
/// boxed. A `MonorubyErr` is about 200 bytes and a `Result` holding one
/// comes back through a slot of the caller's frame, which is then that
/// much larger at every level; a boxed one comes back in a register.
pub(crate) type Deep<T> = std::result::Result<T, Box<MonorubyErr>>;

/// [`check`] for a recursion whose levels answer a [`Deep`].
#[inline]
pub(crate) fn check_deep() -> Deep<()> {
    if room() == 0 {
        return Err(overflow_boxed());
    }
    Ok(())
}

#[cold]
#[inline(never)]
fn overflow_boxed() -> Box<MonorubyErr> {
    Box::new(MonorubyErr::system_stack_error())
}

/// Run *f* where it has *need* bytes of machine stack: here when
/// [`room`] says so, else on a stack mapped for this call and unmapped
/// after it.
///
/// For a call into C that recurses up to a limit of its own and cannot
/// be made to [`check`]. *f* must not run Ruby or switch fibers: frames
/// on the mapped stack are not ones the collector or an unwinding of
/// Ruby frames knows of. (A [`check`] under it is fine.)
pub(crate) fn with_room<R>(need: usize, f: impl FnOnce() -> R) -> R {
    if room() >= need {
        return f();
    }
    match borrowed::Stack::map(need) {
        Some(stack) => stack.run(f),
        // No memory for one, or no stack switch on this target.
        None => f(),
    }
}

#[cfg(all(unix, any(target_arch = "x86_64", target_arch = "aarch64")))]
mod borrowed {
    use super::{BORROWED_RESERVE, BORROWED_STACK};
    use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};

    /// A mapping to run one call on, its lowest page a guard.
    pub(super) struct Stack {
        bottom: usize,
        len: usize,
        guard: usize,
    }

    impl Stack {
        pub(super) fn map(need: usize) -> Option<Self> {
            // SAFETY: sysconf has no preconditions.
            let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
            let page = if page > 0 { page as usize } else { 4096 };
            let len = need
                .checked_add(BORROWED_RESERVE + page)?
                .checked_next_multiple_of(page)?;
            // SAFETY: a fresh anonymous mapping, owned by the value
            // returned; the guard is its lowest page.
            unsafe {
                let bottom = libc::mmap(
                    std::ptr::null_mut(),
                    len,
                    libc::PROT_READ | libc::PROT_WRITE,
                    libc::MAP_PRIVATE | libc::MAP_ANON,
                    -1,
                    0,
                );
                if bottom == libc::MAP_FAILED {
                    return None;
                }
                libc::mprotect(bottom, page, libc::PROT_NONE);
                Some(Self {
                    bottom: bottom as usize,
                    len,
                    guard: page,
                })
            }
        }

        /// Call *f* on this stack and hand back what it answers. A panic
        /// of *f* is carried over to the caller's stack.
        pub(super) fn run<R, F: FnOnce() -> R>(self, f: F) -> R {
            struct Call<F, R> {
                f: Option<F>,
                result: Option<std::thread::Result<R>>,
            }
            /// SAFETY (of a call): *arg* points to a `Call<F, R>` that
            /// nothing else uses meanwhile.
            unsafe extern "C" fn entry<R, F: FnOnce() -> R>(arg: *mut u8) {
                // SAFETY: see above.
                let call = unsafe { &mut *(arg as *mut Call<F, R>) };
                let f = call.f.take().unwrap();
                // Nothing unwinds through `call_on_stack`.
                call.result = Some(catch_unwind(AssertUnwindSafe(f)));
            }
            let mut call = Call {
                f: Some(f),
                result: None,
            };
            let top = self.bottom + self.len;
            let outer = BORROWED_STACK.replace((self.bottom + self.guard, top));
            // SAFETY: `top` is the page-aligned end of a writable mapping
            // of this value's, `entry` gets the `Call` it expects, and it
            // returns normally.
            unsafe {
                call_on_stack(
                    &mut call as *mut Call<F, R> as *mut u8,
                    entry::<R, F>,
                    top as *mut u8,
                )
            };
            BORROWED_STACK.set(outer);
            match call.result.take().unwrap() {
                Ok(result) => result,
                Err(payload) => resume_unwind(payload),
            }
        }
    }

    impl Drop for Stack {
        fn drop(&mut self) {
            // SAFETY: the mapping `map` made; `run` has returned, so
            // nothing runs on it.
            unsafe { libc::munmap(self.bottom as _, self.len) };
        }
    }

    /// Call `f(arg)` with the stack pointer at *top*, and come back to
    /// the caller's stack.
    ///
    /// SAFETY: *top* is the 16-byte-aligned end of writable memory large
    /// enough for what *f* does, and *f* does not unwind.
    #[cfg(target_arch = "x86_64")]
    #[unsafe(naked)]
    unsafe extern "C" fn call_on_stack(
        arg: *mut u8,
        f: unsafe extern "C" fn(*mut u8),
        top: *mut u8,
    ) {
        // The frame pointer stays the caller's frame, so a walk of the
        // frame chain crosses from the mapped stack to the one below it.
        core::arch::naked_asm!(
            "push rbp",
            "mov rbp, rsp",
            "mov rsp, rdx",
            "call rsi",
            "mov rsp, rbp",
            "pop rbp",
            "ret",
        )
    }

    /// See the x86-64 one.
    #[cfg(target_arch = "aarch64")]
    #[unsafe(naked)]
    unsafe extern "C" fn call_on_stack(
        arg: *mut u8,
        f: unsafe extern "C" fn(*mut u8),
        top: *mut u8,
    ) {
        core::arch::naked_asm!(
            "stp x29, x30, [sp, #-16]!",
            "mov x29, sp",
            "mov sp, x2",
            "blr x1",
            "mov sp, x29",
            "ldp x29, x30, [sp], #16",
            "ret",
        )
    }
}

#[cfg(not(all(unix, any(target_arch = "x86_64", target_arch = "aarch64"))))]
mod borrowed {
    pub(super) struct Stack;

    impl Stack {
        pub(super) fn map(_: usize) -> Option<Self> {
            None
        }

        pub(super) fn run<R, F: FnOnce() -> R>(self, f: F) -> R {
            f()
        }
    }
}

/// Run *f* with no more than *limit* bytes of [`room`] left, by
/// recursing until that is so: for the tests of what a native
/// recursion does when it runs out part-way.
#[cfg(test)]
#[inline(never)]
pub(crate) fn with_at_most(limit: usize, f: &mut dyn FnMut()) {
    let pad = [0u8; 16];
    std::hint::black_box(&pad);
    if room() > limit {
        with_at_most(limit, f);
    } else {
        f();
    }
    // Not a tail call: the frame must stay.
    std::hint::black_box(&pad);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_thread_s_stack_is_found_and_has_room() {
        let (bottom, top) = thread_stack();
        let sp = stack_pointer();
        if top != usize::MAX {
            assert!(bottom < sp && sp < top);
            assert_eq!(Some(bottom), thread_stack_bottom());
        }
        assert!(room() > 0);
        assert!(check().is_ok());
    }

    /// Recursing without end stops at the reserve, not at the guard page.
    #[test]
    fn the_check_stops_a_native_recursion_on_a_thread_s_stack() {
        #[inline(never)]
        fn recurse(depth: usize) -> Result<usize> {
            check()?;
            let pad = std::hint::black_box([depth; 16]);
            Ok(recurse(depth + 1)? + pad[0])
        }
        if thread_stack().1 == usize::MAX {
            return;
        }
        // Use the same pthread entry as Ruby workers, which do not have
        // std's stack-overflow handler (#2918).
        let (tx, rx) = std::sync::mpsc::channel();
        let handle = crate::native_thread::spawn(2 * 1024 * 1024, move || {
            let _ = tx.send(recurse(0).is_err());
        })
        .unwrap();
        handle.join().unwrap();
        assert!(rx.recv().unwrap());
    }

    /// How deep a recursion gets until less than *bytes* are left.
    #[inline(never)]
    fn depth_until(bytes: usize, depth: usize) -> usize {
        let pad = std::hint::black_box([depth; 64]);
        if room() < bytes {
            return pad[0];
        }
        let reached = depth_until(bytes, depth + 1);
        std::hint::black_box(&pad);
        reached
    }

    /// A call that needs more than is left gets a stack of its own, as
    /// large as it asked for; one that fits runs where it is.
    #[test]
    fn with_room_maps_a_stack_when_the_one_at_hand_is_too_small() {
        if thread_stack().1 == usize::MAX {
            return;
        }
        let here = stack_pointer();
        let (bottom, top) = thread_stack();
        // Fits: on the caller's stack.
        let sp = with_room(1024, stack_pointer);
        assert!(bottom <= sp && sp < top && sp <= here);
        // More than a thread's stack can hold.
        let need = (top - bottom) + (1 << 20);
        let (sp, left, depth) = with_room(need, || {
            let sp = stack_pointer();
            (sp, room(), depth_until(1 << 16, 0))
        });
        assert!(!(bottom <= sp && sp < top));
        assert!(left >= need - 8192 && left <= need + 8192);
        // It was all usable: a frame of `depth_until` is 512 bytes of
        // padding and little more.
        assert!(depth > need / 2048);
        // Back on the thread's own stack, with nothing borrowed.
        assert_eq!((0, 0), BORROWED_STACK.get());
        let sp = stack_pointer();
        assert!(bottom <= sp && sp < top);
    }

    #[test]
    fn a_panic_on_the_mapped_stack_reaches_the_caller() {
        let caught = std::panic::catch_unwind(|| {
            with_room(usize::MAX / 4, || 0);
            with_room(64 << 20, || panic!("from the mapped stack"))
        });
        let payload = caught.unwrap_err();
        assert_eq!(
            Some(&"from the mapped stack"),
            payload.downcast_ref::<&str>()
        );
        assert_eq!((0, 0), BORROWED_STACK.get());
    }

    #[test]
    fn off_the_thread_s_stack_the_room_is_what_is_above_the_fiber_reserve() {
        let (bottom, top) = thread_stack();
        if top == usize::MAX {
            return;
        }
        // An address that is not on this thread's stack.
        let base = if bottom >= 4 * FIBER_STACK_SIZE {
            (bottom - 2 * FIBER_STACK_SIZE) & !(FIBER_STACK_SIZE - 1)
        } else {
            (top + 2 * FIBER_STACK_SIZE) & !(FIBER_STACK_SIZE - 1)
        };
        assert_eq!(0, room_off_the_thread_stack(base + 4096));
        assert_eq!(0, room_off_the_thread_stack(base + FIBER_RESERVE));
        assert_eq!(8, room_off_the_thread_stack(base + FIBER_RESERVE + 8));
        assert_eq!(
            FIBER_STACK_SIZE - 16 - FIBER_RESERVE,
            room_off_the_thread_stack(base + FIBER_STACK_SIZE - 16)
        );
    }
}
