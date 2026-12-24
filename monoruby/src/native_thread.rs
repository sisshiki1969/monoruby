//! Kernel threads that can also start in a child that keeps running Ruby.
//!
//! On Unix, std's thread entry and exit code locks a process-wide table
//! for its stack-overflow diagnostics. A fork can catch another thread
//! (even one outside this interpreter) holding that lock. The child's
//! first std thread then blocks before it ever calls our closure (#2918).
//! Start directly at a pthread entry point instead. We keep pthread's
//! guard page and the VM's stack checks, but forgo std's overflow report.

use std::io;
use std::mem::MaybeUninit;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

pub(crate) struct JoinHandle {
    tid: Option<libc::pthread_t>,
    finished: Arc<AtomicBool>,
}

impl JoinHandle {
    /// The body has returned and can no longer touch the interpreter.
    /// TLS destructors may still be running, as with std's `is_finished`.
    pub(crate) fn is_finished(&self) -> bool {
        self.finished.load(Ordering::Acquire)
    }

    pub(crate) fn join(mut self) -> io::Result<()> {
        // SAFETY: this handle uniquely owns a joinable thread. Take the
        // id so Drop cannot detach it after the join.
        let tid = self.tid.take().unwrap();
        check(unsafe { libc::pthread_join(tid, std::ptr::null_mut()) })
    }

    #[cfg(test)]
    pub(crate) fn id(&self) -> libc::pthread_t {
        self.tid.unwrap()
    }
}

impl Drop for JoinHandle {
    fn drop(&mut self) {
        if let Some(tid) = self.tid {
            // SAFETY: the handle has not been joined. Fork children
            // forget inherited handles without dropping them (#2423).
            unsafe { libc::pthread_detach(tid) };
        }
    }
}

/// The pthread functions return the error number and leave `errno` alone.
fn check(err: libc::c_int) -> io::Result<()> {
    match err {
        0 => Ok(()),
        err => Err(io::Error::from_raw_os_error(err)),
    }
}

struct Start<F> {
    body: F,
    finished: Arc<AtomicBool>,
}

extern "C" fn entry<F: FnOnce()>(arg: *mut libc::c_void) -> *mut libc::c_void {
    // SAFETY: a successful pthread_create transfers this box exactly once.
    let Start { body, finished } = unsafe { *Box::from_raw(arg.cast::<Start<F>>()) };
    // An uncaught Rust panic could leave the GVL held. The non-unwinding
    // C ABI aborts in that case. Ruby exceptions are handled in the VM.
    body();
    finished.store(true, Ordering::Release);
    std::ptr::null_mut()
}

pub(crate) fn spawn<F: FnOnce() + Send + 'static>(
    stack_size: usize,
    body: F,
) -> io::Result<JoinHandle> {
    #[cfg(test)]
    if refused::take() {
        return Err(io::Error::from_raw_os_error(libc::EAGAIN));
    }
    let finished = Arc::new(AtomicBool::new(false));
    let start = Box::new(Start {
        body,
        finished: finished.clone(),
    });
    let mut attr = MaybeUninit::uninit();
    let mut tid = MaybeUninit::uninit();
    // SAFETY: attr stays in place from init through destroy. The thread
    // receives only the boxed Send + 'static closure and completion flag.
    unsafe {
        check(libc::pthread_attr_init(attr.as_mut_ptr()))?;
        let err = libc::pthread_attr_setstacksize(attr.as_mut_ptr(), stack_size);
        if err != 0 {
            libc::pthread_attr_destroy(attr.as_mut_ptr());
            return Err(io::Error::from_raw_os_error(err));
        }
        let arg = Box::into_raw(start);
        let err = libc::pthread_create(tid.as_mut_ptr(), attr.as_ptr(), entry::<F>, arg.cast());
        libc::pthread_attr_destroy(attr.as_mut_ptr());
        if err != 0 {
            // No thread was created, so the box is still ours.
            drop(Box::from_raw(arg));
            return Err(io::Error::from_raw_os_error(err));
        }
        Ok(JoinHandle {
            tid: Some(tid.assume_init()),
            finished,
        })
    }
}

/// A kernel that refuses a thread, as at the process's thread limit. A
/// test cannot use the limit itself: it counts every thread of the user,
/// and does not bind root.
#[cfg(test)]
pub(crate) mod refused {
    use std::cell::Cell;

    thread_local!(static NTH: Cell<Option<usize>> = const { Cell::new(None) });

    /// Refuse the `nth` thread (from 0) this thread asks for from now on.
    pub(crate) fn nth(nth: usize) {
        NTH.set(Some(nth));
    }

    /// Whether a refusal is still to come.
    pub(crate) fn pending() -> bool {
        NTH.get().is_some()
    }

    pub(super) fn take() -> bool {
        let left = NTH.get();
        NTH.set(left.and_then(|n| n.checked_sub(1)));
        left == Some(0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn invalid_stack_size_returns_the_error_and_drops_the_body() {
        let token = Arc::new(());
        let captured = token.clone();
        let err = spawn(1, move || drop(captured)).err().unwrap();
        assert_eq!(err.raw_os_error(), Some(libc::EINVAL));
        assert_eq!(Arc::strong_count(&token), 1);
    }

    /// The size is a valid one, but no address space holds such a stack:
    /// `pthread_create` itself fails, and the body comes back to us.
    #[test]
    fn a_thread_that_cannot_be_created_drops_the_body() {
        let token = Arc::new(());
        let captured = token.clone();
        assert!(spawn(1 << 50, move || drop(captured)).is_err());
        assert_eq!(Arc::strong_count(&token), 1);
    }
}
