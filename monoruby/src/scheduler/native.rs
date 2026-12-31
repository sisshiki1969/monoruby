//! The thread model: each Ruby `Thread` runs on a kernel thread of its
//! own, and the threads take turns under the Global VM Lock
//! (`crate::gvl`).
//!
//! The registry is the parent module's: `Scheduler::threads`, `main`,
//! `current`, the pending reports all live in the `Vm`, and only the GVL
//! holder touches them — so `current` is simply "the holder", written on
//! every acquire. A thread that waits releases the GVL and blocks in
//! `poll(2)` on its own wake pipe (the [`Parker`]) plus whatever fds it
//! is waiting for; a waker marks it runnable and writes a byte to that
//! pipe. The GVL's FIFO handoff is the ready queue.
//!
//! Every park is at a VM safepoint inside a builtin (a `sleep`, a
//! `join`, an fd wait), so a thread that does not hold the lock always
//! has GC-complete frames and the holder's collections can mark every
//! thread through the registry (`Scheduler::mark`: each thread's
//! `Executor`, and the main thread's through `main_exec`, published
//! before main lets go of the lock).
//!
//! Kernel threads serve the spawner's interpreter (`vm::adopt`), block
//! the asynchronous signals so the kernel delivers them to the main
//! thread, and die with their body: `Thread#kill` is still the queued
//! interrupt the parent module delivers at the next delivery point.

use std::cell::{Cell, RefCell};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use super::*;
use crate::gvl::{Gvl, GvlThread};

/// Machine stack of a kernel thread: room for the 3 MiB Ruby-frame
/// budget the primary context gets (`MAIN_STACK_SIZE`) and the Rust
/// frames of the builtins beneath it.
const NATIVE_STACK_SIZE: usize = 8 * 1024 * 1024;

/// The unblocking signal: sent with `pthread_kill` to a kernel thread
/// that is inside a GVL-less region (`without_gvl`) when an interrupt
/// is queued for its Ruby thread, so that the syscall it is blocked in
/// returns `EINTR` and the thread comes back under the GVL to take the
/// interrupt. Its handler does nothing; the signal exists to make the
/// kernel return. CRuby's `ubf_pthread` uses the same signal, which is
/// why `SIGVTALRM` is one of the reserved, untrappable ones.
pub(super) const UBF_SIGNAL: libc::c_int = libc::SIGVTALRM;

/// How often a waiter re-sends the unblocking signal to a target that
/// stays in `Blocking` with a deliverable interrupt queued — the heal
/// for the signal lost to the pre-syscall window (see `join`).
const UBF_RETRY_TICK: Duration = Duration::from_millis(10);

extern "C" fn ubf_handler(_: libc::c_int) {}

/// Make sure `ubf_handler` is the process's disposition for
/// `UBF_SIGNAL`, without `SA_RESTART` (the whole point is that the
/// blocked syscall is *not* restarted). Checked, not installed once:
/// the default disposition of `SIGVTALRM` terminates the process, so a
/// disposition reset by anything else must be found before a
/// `pthread_kill`, never after. A Ruby program cannot reset it (the
/// signal is reserved), but foreign code can do as it likes.
pub(super) fn ensure_ubf_handler() {
    let handler = ubf_handler as *const () as usize as libc::sighandler_t;
    // SAFETY: plain sigaction calls with a handler that lives in the
    // executable for the process lifetime.
    unsafe {
        let mut old: libc::sigaction = std::mem::zeroed();
        if libc::sigaction(UBF_SIGNAL, std::ptr::null(), &mut old) == 0 && old.sa_sigaction == handler {
            return;
        }
        let mut sa: libc::sigaction = std::mem::zeroed();
        sa.sa_sigaction = handler;
        sa.sa_flags = 0;
        libc::sigemptyset(&mut sa.sa_mask);
        libc::sigaction(UBF_SIGNAL, &sa, std::ptr::null_mut());
    }
}

/// A thread's wake pipe. The parking thread polls the read end; a waker
/// writes one byte. Both ends are non-blocking: the writer never stalls
/// on a full pipe (one byte is all a park needs), and the parker drains
/// without blocking once it holds the GVL again — no writer can add a
/// byte then, since every waker holds the GVL to write.
#[derive(Debug)]
pub(crate) struct Parker {
    read: i32,
    write: i32,
}

impl Parker {
    pub(crate) fn new() -> Self {
        let mut fds = [0i32; 2];
        // SAFETY: plain pipe(2) into a two-element array; the flags are
        // set on our own freshly created descriptors.
        unsafe {
            if libc::pipe(fds.as_mut_ptr()) != 0 {
                panic!("pipe: {}", std::io::Error::last_os_error());
            }
            for fd in fds {
                libc::fcntl(fd, libc::F_SETFL, libc::O_NONBLOCK);
                libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC);
            }
        }
        Parker {
            read: fds[0],
            write: fds[1],
        }
    }

    fn fd(&self) -> i32 {
        self.read
    }

    /// Wake the parked owner. A full pipe (`EAGAIN`) already holds a
    /// wake byte, which is all that is needed.
    pub(crate) fn unpark(&self) {
        let byte = 1u8;
        // SAFETY: writing one byte from a live local to our own pipe end.
        unsafe { libc::write(self.write, &byte as *const u8 as _, 1) };
    }

    fn drain(&self) {
        let mut buf = [0u8; 64];
        // SAFETY: reading our own non-blocking pipe read end.
        while unsafe { libc::read(self.read, buf.as_mut_ptr() as _, buf.len()) } > 0 {}
    }
}

impl Drop for Parker {
    fn drop(&mut self) {
        // SAFETY: closing the two ends this Parker created and owns.
        unsafe {
            libc::close(self.read);
            libc::close(self.write);
        }
    }
}

/// What a wait for a descriptor goes on with by itself, with the GVL
/// released: the system calls of the operation that waits ([`park`]).
///
/// An operation that finds its descriptor empty or full ends, parks its
/// thread and runs again when the descriptor is ready, and it can only
/// run under the GVL. Two threads at the ends of one pipe hand the GVL
/// to each other for every 64 KiB that way, and next to a thread that
/// computes, every 64 KiB waits for the end of that thread's time slice
/// (#3311, #3344). With a continuation, the bytes move while the thread
/// is parked, and the operation runs again once, to pick them up.
///
/// `step` runs without the GVL: it must touch nothing of the
/// interpreter, only the descriptor and buffers that nothing else can
/// reach.
pub(crate) trait Continuation {
    /// Under the GVL, right before it is released: whether the wait is
    /// to go on with the operation at all. What a pending interrupt ran
    /// (a trap handler) has run by now.
    fn begin(&mut self) -> bool;

    /// One system call on the descriptor, which poll(2) reported with
    /// `revents` (0 when the call follows another without a poll in
    /// between).
    fn step(&mut self, revents: i16) -> Step;
}

/// What [`Continuation::step`] answers.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Step {
    /// The descriptor took or gave bytes and may have more: the next
    /// call is worth making right away. A reader or a writer at the
    /// other end that keeps pace is met without a sleep and a wake-up
    /// for every piece.
    Again,
    /// The descriptor is empty or full: wait for it.
    Wait,
    /// The wait ends, and the operation runs again.
    Done,
}

/// How many system calls a [`Continuation`] makes on end before the wait
/// looks at what else may have ended it (a wake-up, a signal).
const STEPS_PER_POLL: usize = 16;

/// What stands between a thread that goes on with its descriptor in a
/// wait and a thread that closes that descriptor: each system call of
/// the first is made with `stop` locked and unset, and the second sets
/// it before close(2). A call on the descriptor's number after another
/// file took it is therefore not possible.
#[derive(Debug)]
pub(crate) struct Gate {
    stop: std::sync::Mutex<bool>,
    /// Somebody woke the waiting thread: it makes no further call before
    /// it has looked at its wake pipe.
    wanted: std::sync::atomic::AtomicBool,
    /// The kernel thread that waits.
    tid: libc::pthread_t,
}

impl Gate {
    fn new() -> Self {
        Gate {
            stop: std::sync::Mutex::new(false),
            wanted: std::sync::atomic::AtomicBool::new(false),
            // SAFETY: `pthread_self` has no preconditions.
            tid: unsafe { libc::pthread_self() },
        }
    }

    fn stopped(&self) -> std::sync::MutexGuard<'_, bool> {
        self.stop.lock().unwrap_or_else(|e| e.into_inner())
    }

    fn wanted(&self) -> bool {
        self.wanted.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Have the waiting thread look at its wake pipe before its next
    /// system call, and end the one it may be blocked in: its descriptor
    /// was not blocking when the wait began, but a child that inherited
    /// it can have made it so since.
    fn interrupt(&self) {
        self.wanted.store(true, std::sync::atomic::Ordering::Relaxed);
        ensure_ubf_handler();
        // SAFETY: the waiting thread takes its gate off its `Thread`
        // under the GVL, which the caller holds, before it can exit; the
        // signal has a no-op handler.
        unsafe { libc::pthread_kill(self.tid, UBF_SIGNAL) };
    }

    /// No system call of the waiting thread on its descriptor from here
    /// on. Called under the GVL by the thread that closes it.
    fn shut(&self) {
        let mut tries = 0;
        loop {
            match self.stop.try_lock() {
                Ok(mut stop) => {
                    *stop = true;
                    return;
                }
                Err(std::sync::TryLockError::Poisoned(e)) => {
                    *e.into_inner() = true;
                    return;
                }
                // In its system calls, which are over within
                // microseconds.
                Err(std::sync::TryLockError::WouldBlock) if tries < 64 => {
                    tries += 1;
                    std::thread::yield_now();
                }
                // Unless the descriptor has become a blocking one. Not a
                // signal per turn of the loop: a thread that takes one
                // every few microseconds gets nowhere.
                Err(std::sync::TryLockError::WouldBlock) => {
                    self.interrupt();
                    std::thread::sleep(Duration::from_micros(200));
                }
            }
        }
    }
}

thread_local! {
    /// This kernel thread's handle on the GVL, for a thread spawned by
    /// [`spawn`]. The main thread's handle lives in the `Vm`.
    static GVL_THREAD: RefCell<Option<GvlThread>> = const { RefCell::new(None) };
}

/// The GVL's part of `crate::fork::prepare`: its state, held by the
/// forking thread across the fork (see `Gvl::prepare_fork`).
pub(crate) fn gvl_fork_guard() -> crate::gvl::GvlForkGuard {
    let (gvl, main) = crate::vm::vm().gvl();
    GVL_THREAD.with(|t| match &*t.borrow() {
        Some(th) => gvl.prepare_fork(th),
        None => gvl.prepare_fork(main),
    })
}

fn with_gvl<R>(f: impl FnOnce(&Gvl, &GvlThread) -> R) -> R {
    let (gvl, main) = crate::vm::vm().gvl();
    GVL_THREAD.with(|t| match &*t.borrow() {
        Some(th) => f(gvl, th),
        None => f(gvl, main),
    })
}

/// The thread that holds the GVL from here on.
fn set_current(cur: Option<Thread>) {
    SCHEDULER.with(|s| {
        let mut s = s.borrow_mut();
        s.current = cur;
        s.sync_others();
    });
}

/// Take the GVL for `cur`, which becomes the current thread.
fn acquire(cur: Thread) {
    with_gvl(|gvl, th| gvl.acquire(th));
    set_current(Some(cur));
}

fn release() {
    with_gvl(|gvl, th| gvl.release(th));
}

/// Let a waiting thread run (if any) and come back as current.
fn yield_now(cur: Thread) {
    with_gvl(|gvl, th| gvl.yield_now(th));
    set_current(Some(cur));
}

fn current() -> Thread {
    SCHEDULER.with(|s| s.borrow().current.unwrap())
}

/// Publish the main thread's root executor for the GC of another
/// thread. Called by main right before it lets go of the GVL — and
/// only then: `ensure_main` is reached from `require` during
/// `Executor::init`, whose executor is moved out afterwards, so an
/// address taken there would go stale.
pub(super) fn publish_main_exec(vm: &mut Executor) {
    SCHEDULER.with(|s| {
        let mut s = s.borrow_mut();
        s.main_exec = Some(root_exec(vm));
    });
}

/// Write a wake byte to `thread`'s pipe (a no-op before its first park
/// gave it one).
fn unpark(thread: Thread) {
    if let Some(p) = &thread.parker {
        p.unpark();
    }
}

/// A parked thread becomes runnable: mark it and wake it. Returns
/// whether it was parked.
pub(super) fn wake_parked(mut thread: Thread) -> bool {
    let inner = &mut *thread;
    if matches!(
        inner.state(),
        ThreadState::Sleeping | ThreadState::Joining | ThreadState::IoWaiting
    ) {
        inner.state = ThreadState::Runnable;
        let gate = inner.gate.clone();
        unpark(thread);
        // A thread that goes on with its descriptor is to stop at its
        // next system call, and one that blocks is ended.
        if let Some(gate) = gate {
            gate.interrupt();
        }
        true
    } else {
        false
    }
}

/// An interrupt was queued for `thread`, which is not parked. If it is
/// inside a GVL-less region (`without_gvl`), send the unblocking signal
/// to its kernel thread: the blocked syscall returns `EINTR`, the region
/// ends, and the thread takes the interrupt on its way back under the
/// GVL. Returns whether a signal was sent. A thread that is simply
/// running Ruby needs nothing: it reaches a poll point on its own.
pub(super) fn interrupt_blocking(thread: Thread) -> bool {
    match thread.blocking_tid {
        Some(tid) => {
            ensure_ubf_handler();
            // SAFETY: `tid` is a live kernel thread of this process — it
            // clears `blocking_tid` (under the GVL, which we hold) before
            // it can exit — and the signal has a no-op handler.
            unsafe { libc::pthread_kill(tid, UBF_SIGNAL) };
            // An extension call's own unblock function, if it gave one
            // (the signal alone does not end a C loop that retries on
            // `EINTR`).
            super::run_ubf(thread);
            true
        }
        None => false,
    }
}

/// Run `f` with the GVL released, on the calling kernel thread. For a
/// syscall or foreign call that blocks in the kernel with no fd to poll
/// (`flock`, a FIFO `open`, `waitpid`, `getaddrinfo`, a blocking FFI or
/// extension call): the other Ruby threads run meanwhile, as they do
/// while this thread is parked. `f` must touch nothing of the
/// interpreter — no `Value`, no `Globals` — since another thread owns
/// them for the duration; it works on raw fds, integers and its own
/// buffers. The GVL-holding side of the protocol is the same as
/// `park`'s: `resume_exec` is published for `Thread#backtrace`, main's
/// root executor for a collection another thread starts, and
/// `blocking_tid` for an interrupt's unblocking signal. Delivery of a
/// pending interrupt is the caller's job (`deliver_pending_now` after
/// an `EINTR`), as after a park.
///
/// C code that `f` runs can come back for the GVL with
/// [`with_gvl_again`].
pub(super) fn without_gvl<R>(vm: &mut Executor, f: impl FnOnce() -> R) -> R {
    ensure_main(vm);
    let region = GvlLess {
        vm,
        cur: current(),
        hidden: Cell::new(None),
        #[cfg(feature = "prof")]
        wait: Cell::new(None),
    };
    region.leave_gvl();
    let r = f();
    region.take_gvl();
    r
}

thread_local! {
    /// The GVL-less region this kernel thread is in (null: none, or it
    /// has the GVL back for the moment, [`with_gvl_again`]).
    static REGION: Cell<*const GvlLess> = const { Cell::new(std::ptr::null()) };
}

/// A GVL-less region: what it takes to release the GVL for it and to
/// take it back.
struct GvlLess {
    vm: *mut Executor,
    cur: Thread,
    hidden: Cell<Option<crate::builtins::fiddle::HiddenCallbackTarget>>,
    #[cfg(feature = "prof")]
    wait: Cell<Option<u64>>,
}

impl GvlLess {
    fn leave_gvl(&self) {
        let mut cur = self.cur;
        // SAFETY: the executor `without_gvl` was given for the duration of
        // the region, on its own kernel thread, which holds the GVL here.
        let vm = unsafe { &mut *self.vm };
        // Asked each time: a callback can have forked, and the child's only
        // thread is its main one.
        let is_main = SCHEDULER.with(|s| s.borrow().main == Some(cur));
        let inner = &mut *cur;
        inner.resume_exec = Some(std::ptr::NonNull::from(&mut *vm));
        // SAFETY: pthread_self has no preconditions.
        inner.blocking_tid = Some(unsafe { libc::pthread_self() });
        // Ruby sees a thread blocked in the kernel as sleeping (CRuby's
        // blocking region sets THREAD_STOPPED: `#status` "sleep",
        // `#stop?` true), and specs spin on exactly that
        // (`Thread.pass while t.status != "sleep"`). `Blocking` is that
        // state without a parker behind it, so `wake_parked` leaves it
        // to `interrupt_blocking` and `check_deadlock` does not count it.
        inner.state = ThreadState::Blocking;
        if is_main {
            publish_main_exec(vm);
        }
        // C code that the region runs may call a `Fiddle::Closure` this
        // thread was given while it held the GVL: it must find no
        // interpreter to run on before it has the GVL again.
        self.hidden
            .set(Some(crate::builtins::fiddle::hide_callback_target()));
        REGION.with(|r| r.set(self));
        release();
        #[cfg(test)]
        if is_main {
            before_block_hook(BlockSite::GvlLess);
        }
        #[cfg(feature = "prof")]
        self.wait.set(crate::prof::wait_begin());
    }

    fn take_gvl(&self) {
        #[cfg(feature = "prof")]
        crate::prof::wait_end(self.wait.take(), crate::prof::Wait::Blocking);
        let mut cur = self.cur;
        acquire(cur);
        REGION.with(|r| r.set(std::ptr::null()));
        drop(self.hidden.take());
        let inner = &mut *cur;
        inner.state = ThreadState::Runnable;
        inner.blocking_tid = None;
        inner.resume_exec = None;
        if !inner.pending.is_empty() {
            // Queued while the thread was blocked, so no poll was asked
            // for, and the sender may be gone before the next tick.
            crate::poll_flag::set_preempt();
        }
    }
}

/// Whether this kernel thread is a Ruby thread inside a GVL-less region
/// and without the GVL.
pub(crate) fn in_gvl_less_region() -> bool {
    REGION.with(|r| !r.get().is_null())
}

/// Called from C code that a GVL-less region of this thread runs: take
/// the GVL back, run `f`, and release it again — CRuby's
/// `rb_thread_call_with_gvl`. `None`, with `f` not run, when the thread is
/// in no such region (it has the GVL, or is no Ruby thread).
///
/// The region is as good as over while `f` runs: the thread is running
/// Ruby, an interrupt reaches it at a poll point and not through the
/// region's unblock function, and `f` can enter regions of its own. `f`
/// must return; nothing may unwind through here.
pub(crate) fn with_gvl_again<R>(f: impl FnOnce() -> R) -> Option<R> {
    // SAFETY: set by a `without_gvl` of this kernel thread that is still
    // running.
    let region = unsafe { REGION.with(|r| r.get()).as_ref()? };
    region.take_gvl();
    let mut cur = region.cur;
    let ubf = cur.blocking_ubf.take();
    let r = f();
    cur.blocking_ubf = ubf;
    region.leave_gvl();
    Some(r)
}

/// `native_pool::run_blocking`: the operation runs on the calling kernel
/// thread with the GVL released. A signal ends the syscall early (`EINTR`) — an
/// interrupt's unblocking signal, or on main a trapped signal — and is
/// handled under the GVL like a park's: the poll point runs, a pending
/// interrupt is delivered, and the syscall is issued again (they are
/// all idempotent waits).
pub(crate) fn run_blocking(
    vm: &mut Executor,
    globals: &mut Globals,
    op: crate::native_pool::NativeOp,
) -> Result<crate::native_pool::Completion> {
    use crate::native_pool::{run_op, Completion};
    ensure_main(vm);
    let cur = current();
    deliver_pending_now(vm, globals, cur, true)?;
    loop {
        let (ret, errno) = without_gvl(vm, || run_op(&op));
        if errno == libc::EINTR {
            super::after_eintr(vm, globals)?;
            continue;
        }
        // An interrupt that arrived meanwhile is delivered before the
        // result is handed back, as CRuby checks interrupts on leaving a
        // blocking region.
        deliver_pending_now(vm, globals, cur, true)?;
        return Ok(Completion { ret, errno });
    }
}

/// Run `call`, a call into foreign C code that may block, with the GVL
/// released: an FFI function the binding declared blocking, or an
/// extension's `call_blocking` (`ext_call`). The raw-data
/// discipline of [`without_gvl`] is the caller's to keep: `call` holds C
/// data only.
///
/// Closures the C code calls take the GVL back ([`with_gvl_again`]); what
/// one of them raised is raised here, before an interrupt that is still
/// pending is looked at. An `EINTR` inside the call is the callee's own
/// business, and it is never issued again.
pub(crate) fn run_foreign(
    vm: &mut Executor,
    globals: &mut Globals,
    ext_call: Option<crate::ext::BlockingCall>,
    call: impl FnOnce() -> i64,
) -> Result<i64> {
    ensure_main(vm);
    let cur = current();
    deliver_pending_now(vm, globals, cur, true)?;
    let ret = crate::builtins::fiddle::with_blocking_context(vm, globals, ext_call, |vm| {
        without_gvl(vm, call)
    })?;
    // As in `run_blocking`: a call that the unblocking signal cut short
    // (its `EINTR` is inside `ret`) must not go on as if it had completed.
    deliver_pending_now(vm, globals, cur, true)?;
    Ok(ret)
}

/// `fd` is about to be closed. A thread parked in `poll(2)` on it would
/// not notice — the kernel keeps polling the file the descriptor
/// referred to. Wake every thread waiting on it, with a note of why: the
/// wait of a single descriptor raises "stream closed in another thread"
/// for it (`IOError`, as CRuby's `rb_thread_io_close_interrupt`), and
/// `IO.select` looks at its streams again.
pub(super) fn fd_closing(fd: i32) {
    // Reached from `FileDescriptor::drop`, possibly inside a sweep or
    // the interpreter's teardown: touch nothing that is not there.
    let threads = SCHEDULER
        .try_with(|s| s.try_borrow().ok().map(|s| s.threads.clone()))
        .flatten();
    for mut t in threads.unwrap_or_default() {
        let inner = &mut *t;
        if inner.state() == ThreadState::IoWaiting && inner.park_fds.contains(&fd) {
            inner.park_fd_closed = true;
            let gate = inner.gate.clone();
            wake_parked(t);
            // The descriptor's number can name another file once it is
            // closed: the waiting thread makes no further call on it.
            if let Some(gate) = gate {
                gate.shut();
            }
        }
    }
}

/// What the spawner hands the kernel thread. Raw addresses, since the
/// interpreter's types are not `Send`; they are valid for as long as
/// the interpreter runs, and `terminate_all` joins every kernel thread
/// before the interpreter is torn down.
struct Start {
    vm: usize,
    globals: usize,
    poll_flag: usize,
    thread: Thread,
    /// Shared with the spawner so that, if the kernel thread cannot be
    /// created, the spawner takes the handle back and unregisters it.
    gvl_thread: Arc<Mutex<Option<GvlThread>>>,
}

// SAFETY: see `Start` — the addresses are dereferenced only under the
// GVL, and `Value` is a plain word.
unsafe impl Send for Start {}

/// Register a freshly created thread object and start its kernel
/// thread, which queues itself on the GVL before this returns. The
/// caller keeps the GVL (as on CRuby, #2345): the new thread's first
/// slice starts at the caller's next blocking call, `Thread.pass` or
/// preemption, and being queued already, it is the waiter that gets it.
pub(super) fn spawn(vm: &mut Executor, globals: &mut Globals, mut thread: Thread) -> Result<()> {
    ensure_main(vm);
    ensure_ubf_handler();
    // Before the thread: once that runs, there is no way back.
    if let Err(e) = crate::preempt::ensure_timer() {
        return Err(cannot_create_thread(globals, e));
    }
    let (gvl_thread, probe) = with_gvl(|gvl, _| {
        let th = gvl.register();
        let probe = th.wait_probe();
        (th, probe)
    });
    thread.parker = Some(Parker::new());
    let gvl_thread = Arc::new(Mutex::new(Some(gvl_thread)));
    let start = Start {
        vm: crate::vm::vm() as *const crate::vm::Vm as usize,
        globals: globals as *mut Globals as usize,
        poll_flag: CODEGEN.with(|c| c.borrow().poll_flag_addr()) as usize,
        thread,
        gvl_thread: gvl_thread.clone(),
    };
    let name = format!("ruby-thread-{:x}", thread.id());
    let handle = crate::native_thread::spawn(NATIVE_STACK_SIZE, move || {
        super::set_current_native_name(name.as_bytes());
        thread_main(start);
    });
    let handle = match handle {
        Ok(h) => h,
        Err(e) => {
            if let Some(th) = gvl_thread.lock().unwrap().take() {
                with_gvl(|gvl, _| gvl.unregister(th));
            }
            // The timer started for this thread is not needed.
            notify_thread_count();
            return Err(cannot_create_thread(globals, e));
        }
    };
    SCHEDULER.with(|s| {
        let mut s = s.borrow_mut();
        s.threads.push(thread);
        s.sync_others();
        // Reap the kernel threads of threads that have died since.
        s.native_joins.retain(|(_, h)| !h.is_finished());
        s.native_joins.push((thread.id(), handle));
    });
    // Wait for the new thread to queue on the GVL. It does nothing else
    // before that, so this is a few microseconds.
    while !with_gvl(|gvl, _| gvl.is_waiting(&probe)) {
        std::thread::yield_now();
    }
    notify_thread_count();
    Ok(())
}

/// The kernel refused a thread (`Thread.new` at the thread limit).
fn cannot_create_thread(globals: &Globals, err: std::io::Error) -> MonorubyErr {
    // Always the number a pthread function returned.
    let errno = err.raw_os_error().unwrap_or(libc::EAGAIN);
    let reason = crate::builtins::errno::strerror(errno);
    MonorubyErr::threaderr(&globals.store, format!("can't create Thread: {reason}"))
}

/// Block the asynchronous signals on this kernel thread, so the kernel
/// delivers a process-directed signal to the main thread — the only
/// one that runs trap handlers (`signal_delivery_ok`). The synchronous
/// ones (a fault in this thread's own code) must stay deliverable.
fn block_async_signals() {
    // SAFETY: a signal set built and applied on this thread only.
    unsafe {
        let mut set: libc::sigset_t = std::mem::zeroed();
        libc::sigfillset(&mut set);
        for sig in [
            libc::SIGSEGV,
            libc::SIGBUS,
            libc::SIGILL,
            libc::SIGFPE,
            libc::SIGTRAP,
            libc::SIGABRT,
            libc::SIGSYS,
            UBF_SIGNAL,
        ] {
            libc::sigdelset(&mut set, sig);
        }
        libc::pthread_sigmask(libc::SIG_BLOCK, &set, std::ptr::null_mut());
    }
}

/// Apple Silicon: the JIT pages are `MAP_JIT`, and whether a thread may
/// write to them (and then not execute them) is *per thread*
/// (`pthread_jit_write_protect_np`), while monoasm keeps one `writable`
/// flag for the whole region. The flag is trustworthy across a GVL
/// handoff only if every thread agrees with it whenever it is not the
/// holder: the holder writes code only under the GVL and re-protects
/// (`set_executable`, flag cleared) before any release, so the state
/// the flag describes at a handoff is always "executable". A new
/// kernel thread must start in that state too, whatever the platform's
/// default for a fresh thread is — a thread that came up writable would
/// fault on its first compiled instruction, and the lazy flip would not
/// save it, since the flag already says so. The one thread of a forked
/// child is in the same position (`fork::code_pages_executable_in_child`).
pub(crate) fn jit_pages_executable_for_this_thread() {
    #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
    // SAFETY: a per-thread mode switch with no preconditions.
    unsafe {
        libc::pthread_jit_write_protect_np(1);
    }
}

/// The kernel thread's whole life.
fn thread_main(start: Start) {
    // SAFETY: the spawner's interpreter, alive until every kernel thread
    // has been joined (`terminate_all`).
    let vm = unsafe { &*(start.vm as *const crate::vm::Vm) };
    crate::vm::adopt(vm);
    crate::poll_flag::adopt(start.poll_flag as *mut u32);
    block_async_signals();
    jit_pages_executable_for_this_thread();
    let th = start.gvl_thread.lock().unwrap().take().unwrap();
    GVL_THREAD.with(|t| *t.borrow_mut() = Some(th));
    // SAFETY: as `vm` — and dereferenced only under the GVL.
    let globals = unsafe { &mut *(start.globals as *mut Globals) };
    let thread = start.thread;
    acquire(thread);
    run_body(globals, thread);
    // `thread` may be unrooted from here on (finalization pruned the
    // registry): nothing below touches it.
    release();
    let th = GVL_THREAD.with(|t| t.borrow_mut().take()).unwrap();
    vm.gvl().0.unregister(th);
    crate::vm::unadopt();
}

/// Run the body block on this kernel thread and finalize the thread.
fn run_body(globals: &mut Globals, mut thread: Thread) {
    let (handle, proc, args, root_lep) = {
        let inner = &mut *thread;
        debug_assert_eq!(inner.state(), ThreadState::Created);
        inner.native_tid = Some(super::current_kernel_tid());
        super::set_initial_native_name(inner);
        // Killed / raised into before the body ran: dies unstarted, the
        // first queued interrupt deciding how (FIFO).
        match inner.pending.pop_front() {
            Some(PendingInterrupt::Kill) => {
                finalize_unstarted(globals, thread, None);
                return;
            }
            Some(PendingInterrupt::Raise(err)) => {
                finalize_unstarted(globals, thread, Some(err));
                return;
            }
            None => {}
        }
        inner.state = ThreadState::Runnable;
        let proc: *const ProcInner = &**inner.proc().unwrap();
        let args = inner.args().to_vec();
        let proc_data = ProcData::from_proc(inner.proc().unwrap());
        let root_lep = proc_data.outer();
        (inner.handle() as *mut Executor, proc, args, root_lep)
    };
    // SAFETY: `handle` and `proc` point into the THREAD RValue and the
    // Proc it holds, both rooted by the registry for the whole run; the
    // RValue arena does not move objects.
    let handle = unsafe { &mut *handle };
    let proc = unsafe { &*proc };
    #[cfg(feature = "prof")]
    crate::prof::enter_thread(
        handle,
        crate::prof::active().then(|| prof_thread_label(&thread)),
    );
    let _forget = crate::builtins::fiddle::ForgetRunning;
    // This kernel thread's stack is the primary context of the body:
    // the same budget as the process main thread's.
    handle.init_stack_limit(globals);
    // The body block's LEP belongs to the spawning frame; claim it as
    // this context's root svar scope, or `$~` / `$_` would be shared
    // with the spawner in both directions (CRuby: `ec->root_lep`).
    handle.enter_root_svar_scope(root_lep);
    // The outcome is handed to the exit hook as the result word, or 0
    // with the error pending on the executor, where the hook keeps it
    // rooted while it runs Ruby (#1880).
    // `:thread_begin`, in the new thread before its body. A hook that
    // raises ends the thread with that exception, the body not run.
    let begun = if globals.trace.events & crate::builtins::tracepoint::event::THREAD_BEGIN != 0 {
        crate::builtins::tracepoint::thread_event(
            handle,
            globals,
            crate::builtins::tracepoint::event::THREAD_BEGIN,
        )
    } else {
        Ok(())
    };
    let ret = match begun.and_then(|()| handle.invoke_proc(globals, proc, &args)) {
        Ok(v) => v.id(),
        Err(mut err) => {
            // Its backtrace is this thread's stack: `join` and `value`
            // raise it again as it is (#3360).
            err.seal_trace();
            handle.set_error(err);
            0
        }
    };
    // The exit hook, in this thread's context: releases the mutexes it
    // still holds, answers the fibers that joined it through a scheduler.
    let ret = super::thread_body_exit(handle, globals, ret);
    #[cfg(feature = "prof")]
    crate::prof::leave_thread(crate::prof::active().then(|| prof_thread_label(&thread)));
    handle.set_terminated();
    finalize(globals, thread, (ret != 0).then(|| Value::from_u64(ret)));
}

/// How the profiler's report names *thread*: `Thread#name`, else
/// `Thread#to_s`'s object id and the body block's location.
#[cfg(feature = "prof")]
fn prof_thread_label(thread: &Thread) -> String {
    let name = thread.name.and_then(|v| v.is_str().map(str::to_string));
    let location = thread
        .spawn_location
        .and_then(|v| v.is_str().map(str::to_string));
    match (name, location) {
        (Some(n), Some(l)) => format!("{n} ({l})"),
        (Some(n), None) => n,
        (None, Some(l)) => format!("#<Thread:0x{:016x} {l}>", thread.id() << 1),
        (None, None) => format!("#<Thread:0x{:016x}>", thread.id() << 1),
    }
}

/// `poll(2)` on `pfds` until `deadline` (forever without one). The
/// timeout of `poll` counts whole milliseconds, which is too coarse for
/// `sleep 0.0001`: truncated, the wait would return at once and the
/// caller spin for the rest; rounded up, it would sleep ten times too
/// long. Linux has `ppoll` and its nanoseconds. Elsewhere the last
/// fraction of a millisecond is a `nanosleep` after a look at the
/// descriptors — a wake-up during it waits for it to end, which is
/// under a millisecond away.
fn poll_until(pfds: &mut [libc::pollfd], deadline: Option<Instant>) -> libc::c_int {
    let Some(deadline) = deadline else {
        // SAFETY: `pfds` is a valid array of pollfd for the duration of
        // the call.
        return unsafe { libc::poll(pfds.as_mut_ptr(), pfds.len() as _, -1) };
    };
    let left = deadline.saturating_duration_since(Instant::now());
    let left_ts = libc::timespec {
        tv_sec: left.as_secs().min(libc::time_t::MAX as u64) as libc::time_t,
        tv_nsec: left.subsec_nanos() as libc::c_long,
    };
    #[cfg(any(target_os = "linux", target_os = "android"))]
    // SAFETY: as above; a valid timespec, and no signal mask to swap.
    return unsafe {
        libc::ppoll(
            pfds.as_mut_ptr(),
            pfds.len() as _,
            &left_ts,
            std::ptr::null(),
        )
    };
    #[cfg(not(any(target_os = "linux", target_os = "android")))]
    {
        let ms = left.as_millis().min(i32::MAX as u128) as i32;
        // SAFETY: as above.
        let ret = unsafe { libc::poll(pfds.as_mut_ptr(), pfds.len() as _, ms) };
        if ret != 0 || ms != 0 || left.is_zero() {
            return ret;
        }
        // Nothing ready and less than a millisecond to go.
        // SAFETY: plain nanosleep on a valid timespec; `EINTR` is the
        // caller's, as from the poll.
        unsafe { libc::nanosleep(&left_ts, std::ptr::null_mut()) }
    }
}

#[cfg(test)]
thread_local! {
    /// Run by a parking main thread between its look at the pending
    /// signals and its poll: the window a signal used to be lost in.
    /// A test sends the signal from here.
    pub(crate) static BEFORE_POLL: std::cell::Cell<Option<fn()>> = const { std::cell::Cell::new(None) };
}

#[cfg(test)]
fn before_poll_hook(is_main: bool) {
    if is_main && let Some(hook) = BEFORE_POLL.with(|h| h.get()) {
        hook();
    }
}

/// Where a test's [`BEFORE_BLOCK`] hook runs: each is the last look at
/// the pending signals before a blocking syscall that is not a poll.
#[cfg(test)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum BlockSite {
    /// A GVL-less region (`without_gvl`), after the lock is released.
    GvlLess,
    /// `blocking_io_region`, between its look and the IO operation, for
    /// the operations that go straight to the syscall (`sysread`,
    /// `readpartial`).
    IoCall,
    /// An IO primitive that looks again itself before every kernel entry
    /// (`read`, `gets`, `write`), after that look.
    IoSyscall,
}

#[cfg(test)]
thread_local! {
    /// Run by the main thread between its look at the pending signals
    /// and a blocking syscall that is not a poll, at the one site named:
    /// the window the re-kick heals (`kicker`). A test sends the
    /// signal from here.
    pub(crate) static BEFORE_BLOCK: std::cell::Cell<Option<(BlockSite, fn())>> = const { std::cell::Cell::new(None) };
}

#[cfg(test)]
pub(crate) fn before_block_hook(site: BlockSite) {
    if let Some((at, hook)) = BEFORE_BLOCK.with(|h| h.get())
        && at == site
    {
        hook();
    }
}

/// Park the current thread `cur` — which holds the GVL — until it is
/// woken, one of `fds` is ready, or `deadline` passes. Returns whether a
/// waker moved it out of `state` (as opposed to a timeout or a signal);
/// the caller re-checks its own condition either way. Only a `deadly`
/// park with neither fds nor deadline counts towards a deadlock.
fn park(
    vm: &mut Executor,
    globals: &mut Globals,
    mut cur: Thread,
    state: ThreadState,
    fds: &[(i32, i16)],
    deadline: Option<Instant>,
    deadly: bool,
    mut cont: Option<&mut dyn Continuation>,
) -> Result<bool> {
    let indefinite = deadly && fds.is_empty() && deadline.is_none();
    // The descriptor a continuation works on is the last one polled.
    debug_assert!(cont.is_none() || fds.len() == 1);
    let gate = cont.is_some().then(|| std::sync::Arc::new(Gate::new()));
    let is_main = SCHEDULER.with(|s| s.borrow().main == Some(cur));
    let wake_fd = {
        let inner = &mut *cur;
        if inner.parker.is_none() {
            inner.parker = Some(Parker::new());
        }
        inner.state = state;
        inner.park_indefinite = indefinite;
        inner.park_fds = fds.iter().map(|(fd, _)| *fd).collect();
        inner.resume_exec = Some(std::ptr::NonNull::from(&mut *vm));
        inner.gate = gate.clone();
        inner.parker.as_ref().unwrap().fd()
    };
    if is_main {
        publish_main_exec(vm);
    }
    if indefinite && let Some(err) = check_deadlock(vm, globals, cur, is_main) {
        let inner = &mut *cur;
        inner.state = ThreadState::Runnable;
        inner.park_indefinite = false;
        inner.resume_exec = None;
        inner.gate = None;
        return Err(err);
    }
    // Main converts the signals, so main's poll also watches the pipe
    // their handler writes to (`signal_table::wake_fd`). An `EINTR` only
    // comes from a signal that arrives *during* the poll: one that
    // arrives after the look at the bitmap below and before the syscall
    // has had its handler run already, and one the kernel handled on
    // another kernel thread interrupts nothing of main's. Either would
    // leave main in the poll until something else ended it — `sleep 5`
    // slept on through a `SIGTERM` (#2816). The byte in the pipe ends
    // the poll however early it was written.
    let signal_fd = if is_main {
        crate::codegen::signal_table::wake_fd()
    } else {
        None
    };
    let mut pfds: Vec<libc::pollfd> = std::iter::once((wake_fd, libc::POLLIN))
        .chain(signal_fd.map(|fd| (fd, libc::POLLIN)))
        .chain(fds.iter().copied())
        .map(|(fd, events)| libc::pollfd {
            fd,
            events,
            revents: 0,
        })
        .collect();
    // Main with a signal already pending does not park on it: the signal
    // reached main while it was not parked, so nothing is coming to end
    // this poll (its byte in the wake pipe may have been drained by an
    // earlier park), and a trap handler another thread waits on would
    // never run. Take the `EINTR` path below at once.
    let err = if is_main && crate::codegen::signal_table::has_pending_signals() {
        Some(std::io::Error::from_raw_os_error(libc::EINTR))
    } else {
        release();
        #[cfg(test)]
        before_poll_hook(is_main);
        #[cfg(feature = "prof")]
        let wait = crate::prof::wait_begin();
        let ret = loop {
            let ret = poll_until(&mut pfds, deadline);
            let (Some(cont), Some(gate)) = (cont.as_mut(), gate.as_ref()) else {
                break ret;
            };
            // Only the descriptor ended the poll: nobody woke the thread
            // and no signal is there for it to convert.
            if ret <= 0 || pfds[0].revents != 0 || (signal_fd.is_some() && pfds[1].revents != 0) {
                break ret;
            }
            let mut revents = pfds[pfds.len() - 1].revents;
            let stop = gate.stopped();
            if *stop {
                break ret;
            }
            let mut last = Step::Wait;
            for _ in 0..STEPS_PER_POLL {
                // Woken, or a signal for the main thread to convert: the
                // wait is over, as when the poll had said so.
                if gate.wanted()
                    || (is_main && crate::codegen::signal_table::has_pending_signals())
                {
                    last = Step::Done;
                    break;
                }
                last = cont.step(revents);
                if last != Step::Again {
                    break;
                }
                revents = 0;
            }
            if last == Step::Done {
                break ret;
            }
            drop(stop);
            for pfd in pfds.iter_mut() {
                pfd.revents = 0;
            }
        };
        let err = (ret < 0).then(std::io::Error::last_os_error);
        #[cfg(feature = "prof")]
        crate::prof::wait_end(
            wait,
            match state {
                ThreadState::Joining => crate::prof::Wait::Join,
                ThreadState::IoWaiting => crate::prof::Wait::Io,
                _ => crate::prof::Wait::Sleep,
            },
        );
        acquire(cur);
        // A signal's byte ended the poll: it has done its work. Drained
        // *before* the bitmap is looked at below — a signal from here
        // on leaves a byte for the next poll.
        if signal_fd.is_some() && pfds[1].revents != 0 {
            crate::codegen::signal_table::drain_wake();
        }
        // The poll ended on something other than `EINTR`, with a signal
        // for main to convert: the wake pipe, or a timeout or a ready
        // descriptor that the signal raced. It is delivered from here,
        // inside the wait, as after an `EINTR`.
        if err.is_none() && is_main && crate::codegen::signal_table::has_pending_signals() {
            Some(std::io::Error::from_raw_os_error(libc::EINTR))
        } else {
            err
        }
    };
    // Under the GVL again: no waker can write to the pipe now, so a
    // drain leaves it empty for the next park.
    cur.parker.as_ref().unwrap().drain();
    let unpark = |mut cur: Thread| {
        let inner = &mut *cur;
        let woken = inner.state != state;
        inner.state = ThreadState::Runnable;
        inner.park_indefinite = false;
        inner.park_fds.clear();
        inner.resume_exec = None;
        inner.gate = None;
        woken
    };
    if let Some(err) = err {
        if err.raw_os_error() == Some(libc::EINTR) {
            // A signal: run the poll point — on main, the trap handler
            // (`signal_delivery_ok`). It runs with the park state still
            // in place, so a wakeup it performs on this very thread
            // (`Thread.main.wakeup`, a `Queue#push` to the queue main
            // pops) counts as a wake, as it does in CRuby, where the
            // handler runs inside the sleep loop's interrupt check.
            let r = crate::executor::execute_gc(vm, globals);
            let woken = unpark(cur);
            if r.is_none() {
                return Err(vm.take_error());
            }
            return Ok(woken);
        }
        unpark(cur);
        return Err(MonorubyErr::ioerr(format!("poll failed: {err}")));
    }
    Ok(unpark(cur))
}

/// `cur` is about to park with nothing that could ever wake it but
/// another thread. If every other live thread is in the same position,
/// nothing will: "No live threads left. Deadlock?" — an exception of
/// CRuby's class `fatal` (rescuable by `rescue Exception`) in the main
/// thread, as CRuby's, its message followed by a dump of every thread
/// ([`deadlock_dump`]). Returned to a main
/// `cur` to raise in place; queued on main (and main woken) otherwise.
fn check_deadlock(
    vm: &mut Executor,
    globals: &mut Globals,
    cur: Thread,
    is_main: bool,
) -> Option<MonorubyErr> {
    if ignore_deadlock() {
        return None;
    }
    let all_parked = SCHEDULER.with(|s| {
        s.borrow().threads.iter().all(|t| {
            let inner = &*t;
            *t == cur
                || inner.is_dead()
                || (matches!(inner.state(), ThreadState::Sleeping | ThreadState::Joining)
                    && inner.park_indefinite)
        })
    });
    if !all_parked {
        return None;
    }
    let mut msg = "No live threads left. Deadlock?".to_string();
    deadlock_dump(vm, globals, cur, &mut msg);
    let err = MonorubyErr::new(MonorubyErrKind::Other(FATAL_CLASS), msg);
    if is_main {
        return Some(err);
    }
    let mut main = SCHEDULER.with(|s| s.borrow().main.unwrap());
    main.pending.push_back(PendingInterrupt::Raise(err));
    wake_parked(main);
    None
}

/// CRuby's `debug_deadlock_check`, appended to the deadlock message: the
/// number of live threads and of sleepers (the same, at a deadlock),
/// then for each live thread, main first, its `inspect`, its control
/// block, kernel thread and interrupt flag, the threads parked in `#join`
/// on it, and its backtrace. The addresses are monoruby's own: the
/// `ThreadInner` stands for CRuby's `rb_thread_t` (so `current:`, `main
/// thread:` and `depended by:` name the threads by the address their
/// `rb_thread_t:` line shows), the kernel thread id for its `native:`.
/// CRuby's ` mutex:N cond:N` for a thread waiting on a Mutex is left out:
/// the Mutex is Ruby here and the thread just parks.
///
/// Every other thread is parked, so its frames hold still while they are
/// read; `cur` has published itself as parked too (`resume_exec`), but is
/// the one running, and its frames are read through `vm`.
fn deadlock_dump(vm: &mut Executor, globals: &mut Globals, cur: Thread, msg: &mut String) {
    use std::fmt::Write;
    let (main, threads) = SCHEDULER.with(|s| {
        let s = s.borrow();
        let main = s.main;
        let mut threads: Vec<Thread> = main.into_iter().collect();
        threads.extend(
            s.threads
                .iter()
                .copied()
                .filter(|t| Some(*t) != main && !t.is_dead()),
        );
        (main, threads)
    });
    let addr = |t: Thread| -> usize { &*t as *const ThreadInner as usize };
    let n = threads.len();
    let _ = write!(
        msg,
        "\n{n} threads, {n} sleeps current:{:#018x} main thread:{:#018x}\n",
        addr(cur),
        main.map_or(0, addr)
    );
    for t in threads {
        // `Thread#inspect` is Ruby (builtins/thread.rb), and may be the
        // program's own: whatever it raises leaves CRuby's own shape.
        let inspect =
            match vm.invoke_method_inner(globals, IdentId::INSPECT, t.as_val(), &[], None, None) {
                Ok(s) => s.to_s(&globals.store),
                Err(_) => {
                    vm.discard_error();
                    format!("#<Thread:{:#018x}>", t.id())
                }
            };
        let _ = write!(
            msg,
            "* {inspect}\n   rb_thread_t:{:#018x} native:{:#018x} int:0",
            addr(t),
            t.native_tid.unwrap_or(0)
        );
        for j in &t.joiners {
            let _ = write!(msg, "\n    depended by: tb_thread_id:{:#018x}", addr(*j));
        }
        let frames = if t == cur {
            crate::builtins::collect_backtrace(globals, vm.cfp(), 0, None, usize::MAX / 8, true, 0)
        } else if let Some(exec) = t.resume_exec {
            // SAFETY: we hold the GVL, and `t` is parked: its executor is
            // quiescent until it gets the GVL back.
            let exec = unsafe { exec.as_ref() };
            let (cfp, pc) = (exec.cfp(), exec.polling_pc());
            crate::builtins::collect_backtrace(globals, cfp, 0, None, usize::MAX / 8, true, pc)
        } else {
            vec![]
        };
        msg.push_str("\n   ");
        let lines: Vec<String> = frames.iter().map(|f| f.to_s(&globals.store)).collect();
        msg.push_str(&lines.join("\n   "));
        msg.push('\n');
    }
}

/// `Kernel#sleep` / `Thread.stop` (`scheduler::sleep_woken`). A
/// `deadly` wait with no `dur` (`Thread.stop`, and the `Queue` /
/// `Mutex` / `ConditionVariable` waits built on it) is one the deadlock
/// check counts: CRuby's `sleep_forever(SLEEP_DEADLOCKABLE)`, whose
/// thread `Thread#inspect` reports as `sleep_forever`. `Kernel#sleep`
/// without a duration is not, so a thread waiting in it for a signal
/// never makes the others a deadlock.
pub(super) fn sleep(
    vm: &mut Executor,
    globals: &mut Globals,
    dur: Option<Duration>,
    deadly: bool,
) -> Result<(Duration, bool)> {
    ensure_main(vm);
    flush_pending_reports(vm, globals);
    let cur = current();
    deliver_pending_now(vm, globals, cur, true)?;
    {
        let mut cur = cur;
        let inner = &mut *cur;
        if inner.park_permit {
            inner.park_permit = false;
            return Ok((Duration::ZERO, true));
        }
    }
    let start = Instant::now();
    let deadline = dur.and_then(|d| start.checked_add(d));
    let woken = loop {
        if park(
            vm,
            globals,
            cur,
            ThreadState::Sleeping,
            &[],
            deadline,
            deadly,
            None,
        )? {
            break true;
        }
        if let Some(dl) = deadline
            && Instant::now() >= dl
        {
            break false;
        }
        // A signal interrupted the poll: sleep on for the remainder.
    };
    flush_pending_reports(vm, globals);
    deliver_pending_now(vm, globals, cur, true)?;
    Ok((start.elapsed(), woken))
}

/// `Thread.pass`: hand the GVL to the longest waiter, if any.
pub(super) fn pass(vm: &mut Executor, globals: &mut Globals) -> Result<()> {
    ensure_main(vm);
    flush_pending_reports(vm, globals);
    let mut cur = current();
    deliver_pending_now(vm, globals, cur, false)?;
    if is_current_main() {
        publish_main_exec(vm);
    }
    // Published for the span another thread runs, as `park` does: a
    // basic-op redefinition there converts this thread's compiled
    // frames through it (`scheduler::suspended_executors`).
    cur.resume_exec = Some(std::ptr::NonNull::from(&mut *vm));
    yield_now(cur);
    cur.resume_exec = None;
    flush_pending_reports(vm, globals);
    deliver_pending_now(vm, globals, cur, false)
}

/// `Thread#join` (`scheduler::join`).
pub(super) fn join(
    vm: &mut Executor,
    globals: &mut Globals,
    mut target: Thread,
    timeout: Option<Duration>,
) -> Result<bool> {
    ensure_main(vm);
    let cur = current();
    if target == cur {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "Target thread must not be current thread",
        ));
    }
    let deadline = timeout.map(|d| Instant::now() + d);
    loop {
        flush_pending_reports(vm, globals);
        deliver_pending_now(vm, globals, cur, true)?;
        if target.is_dead() {
            return Ok(true);
        }
        if let Some(dl) = deadline
            && Instant::now() >= dl
        {
            return Ok(false);
        }
        // A queued interrupt can lose its one unblocking signal to the
        // window between the target marking itself `Blocking` and its
        // GVL-less syscall actually starting (`without_gvl` publishes
        // the state *before* releasing the lock, and the spec idiom
        // `Thread.pass while t.status != "sleep"; t.kill` keys off
        // exactly that state): the no-op handler swallows the early
        // signal, the wait then blocks with nothing left to interrupt
        // it, and this join would wait forever — the CI-load flake in
        // `a_thread_blocked_in_a_kernel_wait_is_asleep`. The joiner is
        // the one with a stake in the death, so it re-sends while the
        // target stays blocking with a deliverable interrupt, parking
        // on a short deadline so the retry is periodic rather than
        // one-shot.
        let park_deadline = if target.state() == ThreadState::Blocking
            && (super::wake_worthy(&globals.store, target) || super::ubf_io_requested(target))
        {
            interrupt_blocking(target);
            let retry = Instant::now() + UBF_RETRY_TICK;
            Some(deadline.map_or(retry, |dl| dl.min(retry)))
        } else {
            deadline
        };
        target.joiners.push(cur);
        let res = park(
            vm,
            globals,
            cur,
            ThreadState::Joining,
            &[],
            park_deadline,
            true,
            None,
        );
        // Finalization takes the joiners it wakes; a timeout or a signal
        // leaves ours behind.
        target.joiners.retain(|j| *j != cur);
        res?;
    }
}

/// Wait for fd readiness (`wait_fd` / `wait_fds`): one park; the caller
/// re-checks readiness and loops. Answers whether the park ended because
/// one of `fds` was closed ([`fd_closing`]).
pub(super) fn wait_fds(
    vm: &mut Executor,
    globals: &mut Globals,
    fds: &[(i32, i16)],
    deadline: Option<Instant>,
) -> Result<bool> {
    ensure_main(vm);
    let mut cur = current();
    deliver_pending_now(vm, globals, cur, true)?;
    cur.park_fd_closed = false;
    let parked = park(
        vm,
        globals,
        cur,
        ThreadState::IoWaiting,
        fds,
        deadline,
        false,
        None,
    );
    let closed = std::mem::take(&mut cur.park_fd_closed);
    parked?;
    deliver_pending_now(vm, globals, cur, true)?;
    Ok(closed)
}

/// [`wait_fds`] for one descriptor, with what the wait goes on with by
/// itself while the GVL is released ([`Continuation`]).
pub(super) fn wait_fd_with(
    vm: &mut Executor,
    globals: &mut Globals,
    fd: i32,
    events: i16,
    cont: &mut dyn Continuation,
) -> Result<bool> {
    ensure_main(vm);
    let mut cur = current();
    deliver_pending_now(vm, globals, cur, true)?;
    cur.park_fd_closed = false;
    let cont = if cont.begin() { Some(cont) } else { None };
    let parked = park(
        vm,
        globals,
        cur,
        ThreadState::IoWaiting,
        &[(fd, events)],
        None,
        false,
        cont,
    );
    let closed = std::mem::take(&mut cur.park_fd_closed);
    parked?;
    deliver_pending_now(vm, globals, cur, true)?;
    Ok(closed)
}

/// Kill every other live thread at process exit and join their kernel
/// threads, so none outlives the interpreter (`scheduler::terminate_all`).
/// Bounded: a thread that spins in its ensure clause forever is left
/// behind.
pub(super) fn terminate_all(vm: &mut Executor, globals: &mut Globals) {
    ensure_main(vm);
    if !is_current_main() {
        return;
    }
    let targets: Vec<Thread> = SCHEDULER.with(|s| {
        let s = s.borrow();
        s.threads
            .iter()
            .copied()
            .filter(|t| Some(*t) != s.main && !t.is_dead())
            .collect()
    });
    if !targets.is_empty() {
        // Each target is finalized — and so leaves the registry — while
        // the others are still unwinding and allocating, and the loop
        // below reads all of them at every turn.
        let _rooted = super::Terminating::root(&targets);
        for mut t in targets.iter().copied() {
            t.pending.push_back(PendingInterrupt::Kill);
            if !wake_parked(t) {
                interrupt_blocking(t);
            }
        }
        publish_main_exec(vm);
        for _ in 0..10_000 {
            if targets.iter().all(|t| t.is_dead()) {
                break;
            }
            // Same lost-wakeup as `join`'s: the one signal sent above can
            // land before the target's GVL-less syscall starts and be
            // swallowed by the no-op handler. Re-send to the ones still
            // blocking with the Kill queued — idempotent, and the loop is
            // bounded.
            for t in targets.iter().copied() {
                let inner = &*t;
                if !inner.is_dead()
                    && inner.state() == ThreadState::Blocking
                    && super::wake_worthy(&globals.store, t)
                {
                    interrupt_blocking(t);
                }
            }
            // Hand the lock over; when nobody is queued yet (a woken
            // thread still on its way out of `poll`), give it a moment.
            if !with_gvl(|gvl, _| gvl.has_waiter()) {
                with_gvl(|gvl, th| {
                    gvl.release(th);
                    std::thread::sleep(Duration::from_millis(1));
                    gvl.acquire(th);
                });
                let main = SCHEDULER.with(|s| s.borrow().main);
                set_current(main);
            } else {
                yield_now(current());
            }
        }
    }
    // Reap the kernel threads of every dead thread: after finalization
    // they only release the lock and exit, so the join is short.
    let joins = SCHEDULER.with(|s| std::mem::take(&mut s.borrow_mut().native_joins));
    let mut kept = vec![];
    for (id, h) in joins {
        if thread_alive_by_id(id) {
            kept.push((id, h));
        } else {
            h.join().expect("failed to join Ruby thread");
        }
    }
    SCHEDULER.with(|s| s.borrow_mut().native_joins = kept);
    flush_pending_reports(vm, globals);
}

/// The forking thread is the child's only thread — and its main thread
/// (CRuby's fork semantics: the others' kernel threads belong to the
/// parent).
pub(super) fn fork_child_reset_threads(cur: Option<Thread>) {
    SCHEDULER.with(|s| {
        let mut s = s.borrow_mut();
        let threads = s.threads.clone();
        for mut t in threads {
            if Some(t) != cur {
                t.mark_dead_for_fork();
            }
        }
        // Gone from `Thread.list` too, as a thread that finished is.
        s.threads.retain(|t| Some(*t) == cur);
        if cur.is_some() {
            if s.main != cur {
                // The parent's main thread is one of those the child
                // does not have: what it published is its executor, on
                // its stack. The new main publishes its own at its
                // first release of the GVL.
                s.main_exec = None;
            }
            s.main = cur;
        }
        // The parent's kernel threads do not exist here, so their handles
        // are neither joined nor dropped: dropping a `JoinHandle` is
        // `pthread_detach`, which would write into a thread descriptor on
        // a stack `fork` has already reclaimed in the child (a SIGSEGV
        // once three threads had finished, #2423).
        for (_, handle) in s.native_joins.drain(..) {
            std::mem::forget(handle);
        }
        s.sync_others();
    });
    if let Some(mut cur) = cur {
        // The wake pipe is shared with the parent (fork copies the fd
        // table): a fresh one.
        let inner = &mut *cur;
        if inner.parker.is_some() {
            inner.parker = Some(Parker::new());
        }
        // A new process, so a new kernel thread id.
        inner.native_tid = Some(super::current_kernel_tid());
    }
    // So is the pipe a signal wakes main through, and what interrupts
    // main's other waits for one (a timer, or a thread) is the parent's.
    crate::codegen::signal_table::reset_wake_pipe_in_child();
    super::kicker::reset_in_child();
    // The GVL itself was reset through the guard `crate::fork::prepare`
    // took (`GvlForkGuard::reset_child`), before this runs.
    // A non-main thread that forked is now the main thread, and must
    // receive the signals it used to leave to main.
    if GVL_THREAD.with(|t| t.borrow().is_some()) {
        // SAFETY: unblocking every signal on this (the only) thread.
        unsafe {
            let mut set: libc::sigset_t = std::mem::zeroed();
            libc::sigfillset(&mut set);
            libc::pthread_sigmask(libc::SIG_UNBLOCK, &set, std::ptr::null_mut());
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::run_test_no_result_check;

    /// A thread that is in its system call, its gate locked, holds up
    /// the one that is about to close the descriptor until the call is
    /// over; no call is made after that.
    #[test]
    fn a_gate_is_shut_once_the_call_in_progress_is_over() {
        let (gate_tx, gate_rx) = std::sync::mpsc::channel();
        let (shut_tx, shut_rx) = std::sync::mpsc::channel();
        let waiter = std::thread::spawn(move || {
            let gate = Arc::new(Gate::new());
            let stop = gate.stopped();
            gate_tx.send(gate.clone()).unwrap();
            // "In a system call" that takes its time. The closing thread
            // signals this one meanwhile (not asleep, then: every signal
            // would lengthen a relative sleep by the timer slack).
            let until = Instant::now() + Duration::from_millis(30);
            while Instant::now() < until {
                std::thread::yield_now();
            }
            let during = *stop;
            drop(stop);
            shut_rx.recv().unwrap();
            (during, *gate.stopped())
        });
        let gate: Arc<Gate> = gate_rx.recv().unwrap();
        gate.shut();
        shut_tx.send(()).unwrap();
        assert_eq!(waiter.join().unwrap(), (false, true));
        // A stream of two descriptors shuts the gate for each.
        gate.shut();
        assert!(*gate.stopped());
    }
    use std::sync::atomic::{AtomicI32, Ordering};

    /// The process the test runs in: the hook fires in its forked child.
    static PARENT: AtomicI32 = AtomicI32::new(0);

    /// [`BEFORE_POLL`] in the forked child: `SIGTERM` to itself, once.
    /// The child has one kernel thread that takes the signal, so the
    /// handler has run by the time `kill` returns — after the park's look
    /// at the pending signals, before its poll.
    fn term_self_in_the_child() {
        // SAFETY: getpid and a signal to ourselves.
        unsafe {
            if libc::getpid() != PARENT.load(Ordering::Relaxed) {
                BEFORE_POLL.with(|h| h.set(None));
                libc::kill(libc::getpid(), libc::SIGTERM);
            }
        }
    }

    /// Run `child` as the block of a forked child whose first park of
    /// the main thread is hit by a `SIGTERM` in the window, and answer
    /// what the parent's `$?` says: the signal that killed the child,
    /// or its exit status + 1000.
    fn child_signalled_in_the_window(child: &str) -> i64 {
        // SAFETY: getpid has no preconditions.
        PARENT.store(unsafe { libc::getpid() }, Ordering::Relaxed);
        BEFORE_POLL.with(|h| h.set(Some(term_self_in_the_child)));
        let started = Instant::now();
        let res = run_test_no_result_check(&format!(
            r#"
            pid = fork do
              {child}
            end
            Process.wait(pid)
            $?.signaled? ? $?.termsig : $?.exitstatus + 1000
            "#
        ));
        BEFORE_POLL.with(|h| h.set(None));
        assert!(
            started.elapsed() < Duration::from_secs(15),
            "the wait went on after the signal: {:?}",
            started.elapsed()
        );
        res.try_fixnum().expect("an Integer")
    }

    /// #2816: a signal that arrives between a wait's look at the pending
    /// signals and its poll ends the wait. Its handler has run by the
    /// time the syscall starts, so no `EINTR` comes; the byte the
    /// handler left in the wake pipe does. Each of these used to wait out
    /// its 30 seconds and exit 0.
    #[test]
    fn a_signal_just_before_the_poll_ends_the_wait() {
        for child in [
            "sleep 30",
            "sleep",
            "sleep 30.0",
            "IO.select(nil, nil, nil, 30)",
            "r, w = IO.pipe; IO.select([r], nil, nil, 30)",
            "r, w = IO.pipe; r.wait_readable(30)",
            "r, w = IO.pipe; r.wait(30)",
            // An fd left non-blocking: the read's would-block parks.
            "r, w = IO.pipe; r.read_nonblock(1, exception: false); r.read(1)",
            // Main parked in a join, another thread alive.
            "Thread.new { sleep 30 }.join",
            "m = Mutex.new; m.synchronize { m.sleep(30) }",
            "q = Queue.new; Thread.new { sleep 30 }; q.pop(timeout: 30)",
        ] {
            assert_eq!(
                child_signalled_in_the_window(child),
                libc::SIGTERM as i64,
                "{child}"
            );
        }
    }

    /// A trap handler for that signal runs inside the wait, which then
    /// goes on for the rest of its time.
    #[test]
    fn a_trapped_signal_just_before_the_poll_runs_its_handler_in_the_wait() {
        let status = child_signalled_in_the_window(
            r#"
            at = nil
            t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
            trap("TERM") { at = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0 }
            slept = sleep 1
            exit!(at && at < 0.5 && slept >= 1 ? 7 : 8)
            "#,
        );
        assert_eq!(status, 1007);
    }

    /// `poll_until` waits out a sub-millisecond deadline (it used to be
    /// truncated to a zero timeout, and the caller spun) and comes back
    /// at once on a ready descriptor, whatever the deadline.
    #[test]
    fn poll_until_counts_less_than_a_millisecond() {
        let parker = Parker::new();
        let mut pfds = [libc::pollfd {
            fd: parker.fd(),
            events: libc::POLLIN,
            revents: 0,
        }];
        for wait in [Duration::from_micros(300), Duration::from_micros(2500)] {
            let started = Instant::now();
            let deadline = started + wait;
            while Instant::now() < deadline {
                assert_eq!(poll_until(&mut pfds, Some(deadline)), 0);
            }
            assert!(started.elapsed() >= wait);
        }
        assert_eq!(poll_until(&mut pfds, Some(Instant::now())), 0);
        parker.unpark();
        for deadline in [
            None,
            Some(Instant::now()),
            Some(Instant::now() + Duration::from_micros(300)),
            Some(Instant::now() + Duration::from_secs(30)),
        ] {
            let started = Instant::now();
            assert_eq!(poll_until(&mut pfds, deadline), 1);
            assert!(started.elapsed() < Duration::from_secs(10));
        }
    }
}
