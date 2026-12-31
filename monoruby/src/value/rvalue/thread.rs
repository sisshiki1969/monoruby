use super::*;

/// An asynchronous interrupt queued for a thread (`Thread#kill` /
/// `Thread#raise`), delivered by the scheduler when the thread is next
/// resumed (or immediately, if it targets the current thread).
#[derive(Debug)]
pub(crate) enum PendingInterrupt {
    /// `Thread#kill`: unwind the thread's stack running ensure clauses,
    /// uncatchable by `rescue` — delivered as a `Throw` with a fresh
    /// object tag no `catch` can match — then die silently.
    Kill,
    /// `Thread#raise`: deliver the exception at the interrupted point.
    Raise(MonorubyErr),
}

/// `Thread.handle_interrupt` timing for one mask entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum InterruptTiming {
    /// Deliver as soon as a delivery point is reached (the default).
    Immediate,
    /// Deliver only at blocking operations (parks) — `Thread.pass` and
    /// `handle_interrupt` boundaries do not count.
    OnBlocking,
    /// Defer while the mask is in effect; the `handle_interrupt` block
    /// exit is the delivery point.
    Never,
}

/// A `Thread` object: a [`Value`] known to carry a [`ThreadInner`]
/// (`ObjTy::THREAD`, the class `Thread` or a subclass of it). It derefs
/// to the control block, and two of them are equal when they are the
/// same object.
#[monoruby_object]
#[derive(PartialEq, Eq)]
pub struct Thread(Value);

impl Thread {
    pub(crate) fn new(val: Value) -> Self {
        assert_eq!(val.ty(), Some(ObjTy::THREAD));
        Thread(val)
    }

    pub(crate) fn try_new(val: Value) -> Option<Self> {
        if val.ty() == Some(ObjTy::THREAD) {
            Some(Thread(val))
        } else {
            None
        }
    }

    /// Allocate a thread object of class `class_id` around `inner`.
    pub(crate) fn alloc(class_id: ClassId, inner: ThreadInner) -> Self {
        Thread(Value::new_thread(class_id, inner))
    }

    /// The object id (the address of the thread's `RValue`).
    pub(crate) fn id(self) -> u64 {
        self.0.id()
    }
}

/// Thread control block.
///
/// Each Ruby thread runs on a kernel thread of its own under the GVL
/// (see scheduler.rs) with an `Executor` of its own. `parent_fiber` of a
/// thread root is always `None`, so `Fiber.yield` at a thread's root
/// takes the "can't yield from main fiber" error paths.
#[derive(Debug)]
pub struct ThreadInner {
    /// The thread's own VM context. `None` for the main thread, whose
    /// `Executor` is owned by the embedder (marked via the scheduler's
    /// `main_exec` pointer while another thread holds the GVL).
    handle: Option<Box<Executor>>,
    /// The body block. `None` for the main thread and for bare
    /// `Thread.allocate` shells (e.g. `Process::Waiter`).
    proc: Option<Proc>,
    /// Arguments passed to `Thread.new`, delivered to the body block.
    args: Vec<Value>,
    pub(crate) state: ThreadState,
    /// The executor context the thread is suspended in while it does not
    /// hold the GVL — the thread root, or a fiber nested inside the thread
    /// that parked on its behalf. Only valid while parked.
    pub(crate) resume_exec: Option<std::ptr::NonNull<Executor>>,
    /// Body result (threads terminated normally).
    pub(crate) result: Option<Value>,
    /// Terminating exception (re-raised by `#join` / `#value`).
    pub(crate) exception: Option<MonorubyErr>,
    /// Threads parked in `#join` on this thread.
    pub(crate) joiners: Vec<Thread>,
    /// Fibers parked in `#join` on this thread through a fiber scheduler,
    /// as (the joining thread, the fiber). The thread's exit hook
    /// (`scheduler::thread_body_exit`) takes them and answers each with
    /// the scheduler's `unblock(joining thread, fiber)` — CRuby's
    /// `rb_threadptr_join_list_wakeup`, blocker included; what it did not
    /// take is answered at the next normal-context safepoint
    /// (`scheduler::flush_pending_reports`).
    pub(crate) fiber_joiners: Vec<(Thread, Fiber)>,
    /// Queued asynchronous interrupts (`#kill` / `#raise`), delivered
    /// FIFO at delivery points (CRuby's `pending_interrupt_queue`). A
    /// queue, not a slot: `t.raise e; t.kill` must deliver the raise
    /// first — with a single slot the kill overwrites it and the
    /// exception (and its report_on_exception output) is lost.
    pub(crate) pending: std::collections::VecDeque<PendingInterrupt>,
    /// Set when a kill was delivered: the terminating `Throw` unwind is
    /// then a clean death, not an exception (see scheduler finalize).
    pub(crate) killed: bool,
    /// `Thread.handle_interrupt` mask stack (innermost last). Each frame
    /// is the `{Class => timing}` pairs of one handle_interrupt block.
    pub(crate) masks: Vec<Vec<(Value, InterruptTiming)>>,
    /// Depth of `Thread.__uninterruptible` sections. While non-zero, ALL
    /// asynchronous interrupts (including kill, which `handle_interrupt`
    /// cannot mask) are deferred: nothing is delivered at parks and a
    /// queued interrupt does not wake this thread. The analogue of
    /// CRuby's `mutex_lock_uninterruptible` (the
    /// `rb_mutex_sleep` re-acquire), used by `Thread::Mutex#sleep` so a
    /// `ConditionVariable#wait`er killed after being signaled still
    /// re-acquires the mutex before dying.
    pub(crate) uninterruptible: u32,
    /// Park permit: set by `Thread#wakeup` / `#run` when the target is
    /// *running* (not parked); consumed by the next park, which then
    /// returns immediately. Closes the classic lost-wakeup window under
    /// preemption — "enqueue as waiter → (preempted; the waker runs and
    /// wakes a still-running thread) → park forever". The Ruby-level
    /// Mutex / ConditionVariable / Queue in builtins/startup.rb all park
    /// through patterns that need this.
    pub(crate) park_permit: bool,
    /// `$?` / `Process.last_status` for this thread. CRuby keeps the
    /// last child status per thread, so a fresh thread sees `nil` until
    /// it reaps a child of its own.
    pub(crate) last_status: Option<Value>,
    /// The thread's fiber scheduler (`Fiber.set_scheduler`), CRuby's
    /// `rb_thread_t::scheduler`: a new thread starts without one, and the
    /// thread's exit hook closes it (`scheduler::thread_body_exit`).
    pub(crate) fiber_scheduler: Option<Value>,
    /// The wake pipe (`scheduler::native`): what a parked kernel thread
    /// polls and a waker writes to. `None` until the thread's first park.
    pub(crate) parker: Option<crate::scheduler::native::Parker>,
    /// The current park has no deadline and no fd — only
    /// another thread can end it (the deadlock check's input).
    pub(crate) park_indefinite: bool,
    /// The fds the current `IoWaiting` park polls, so that
    /// closing one of them can wake the thread (`native::fd_closing`).
    pub(crate) park_fds: Vec<i32>,
    /// One of `park_fds` was closed while the thread was parked on it
    /// (`native::fd_closing`): what the wait reports as "stream closed
    /// in another thread".
    pub(crate) park_fd_closed: bool,
    /// While the thread is parked on a descriptor and goes on with its
    /// operation there (`native::Continuation`): what a thread that
    /// closes the descriptor stops it with.
    pub(crate) gate: Option<std::sync::Arc<crate::scheduler::native::Gate>>,
    /// The kernel thread this thread is running on while it
    /// is inside a GVL-less region (`scheduler::without_gvl`: a syscall
    /// or foreign call that blocks in the kernel). `Some` only for the
    /// region's duration; an interrupt sends the unblocking signal
    /// there (`native::interrupt_blocking`).
    pub(crate) blocking_tid: Option<libc::pthread_t>,
    /// The unblock function of the C extension call this thread is
    /// blocked in (`rb_thread_call_without_gvl`'s `ubf` / `data2`, via
    /// `MrApi::call_blocking_ubf`). An interrupt or `Thread#wakeup`
    /// aimed at the thread runs it once (`scheduler::run_ubf`), as
    /// CRuby's `rb_threadptr_interrupt` does. `Some` only for the
    /// call's duration.
    pub(crate) blocking_ubf: Option<crate::scheduler::Ubf>,
    /// The id of the kernel thread this thread runs on
    /// (`Thread#native_thread_id`), recorded when the body is
    /// dispatched and refreshed in a fork child. The main thread's is
    /// the creating kernel thread's.
    pub(crate) native_tid: Option<i64>,
    /// `Thread#name`: a frozen String, or `None` (CRuby's
    /// `rb_thread_t::name`). Survives the shell being replaced by
    /// `Thread#initialize`, so a subclass may name itself before `super`.
    pub(crate) name: Option<Value>,
    /// The body block's definition site, `"path:line"`, shown by
    /// `Thread#to_s` and the report_on_exception header.
    pub(crate) spawn_location: Option<Value>,
    /// `Thread#report_on_exception`, taken from the `Thread` class-level
    /// default when the thread is created (CRuby).
    pub(crate) report_on_exception: bool,
    /// `Thread#abort_on_exception` (the class-level default is consulted
    /// separately when the thread dies).
    pub(crate) abort_on_exception: bool,
    /// The fiber-local variables (`Thread#[]`) of the thread's root
    /// context; a Fiber's own are `FiberInner::locals`. A Hash, created
    /// on first store.
    pub(crate) root_locals: Option<Value>,
    /// `Thread#thread_variable_get` / `_set`: a Hash, created on first
    /// store.
    pub(crate) thread_variables: Option<Value>,
    /// `Thread#priority` (stored only; there is no priority scheduling).
    pub(crate) priority: i8,
    /// The `ThreadGroup` the thread belongs to; `None` is
    /// `ThreadGroup::Default`.
    pub(crate) group: Option<Value>,
    /// The `Ractor` the thread belongs to (`builtins/ractor.rb`); `None`
    /// is the main ractor. Inherited from the creating thread, as every
    /// CRuby thread belongs to the ractor that created it.
    pub(crate) ractor: Option<Value>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ThreadState {
    /// Not yet activated (body not started).
    Created,
    /// Runnable: holding the GVL, or waiting for it.
    Runnable,
    /// Parked in `Kernel#sleep` / `Thread.stop`.
    Sleeping,
    /// Parked in `#join` / `#value` waiting on another thread.
    Joining,
    /// Parked waiting for fd readiness.
    IoWaiting,
    /// Inside a GVL-less kernel wait
    /// (`scheduler::without_gvl` — `flock`, a FIFO `open`, `waitpid`).
    /// Sleeping as far as Ruby is concerned (`#status` "sleep",
    /// `#stop?`), but not parked: there is no parker to wake, an
    /// interrupt reaches it through `blocking_tid` (`interrupt_blocking`),
    /// and it is never a deadlock.
    Blocking,
    /// Terminated (body returned, raised, or was killed).
    Dead,
}

impl alloc::GC<RValue> for ThreadInner {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(handle) = &self.handle {
            handle.mark(alloc);
        }
        if let Some(proc) = &self.proc {
            proc.mark(alloc);
        }
        for v in &self.args {
            v.mark(alloc);
        }
        if let Some(v) = self.result {
            v.mark(alloc);
        }
        if let Some(err) = &self.exception {
            err.mark(alloc);
        }
        for v in &self.joiners {
            v.mark(alloc);
        }
        for (t, f) in &self.fiber_joiners {
            t.mark(alloc);
            f.mark(alloc);
        }
        for int in &self.pending {
            if let PendingInterrupt::Raise(err) = int {
                err.mark(alloc);
            }
        }
        for frame in &self.masks {
            for (class, _) in frame {
                class.mark(alloc);
            }
        }
        if let Some(v) = self.last_status {
            v.mark(alloc);
        }
        if let Some(v) = self.fiber_scheduler {
            v.mark(alloc);
        }
        if let Some(v) = self.name {
            v.mark(alloc);
        }
        if let Some(v) = self.spawn_location {
            v.mark(alloc);
        }
        for v in [
            self.root_locals,
            self.thread_variables,
            self.group,
            self.ractor,
        ]
        .into_iter()
        .flatten()
        {
            v.mark(alloc);
        }
    }
}

impl ThreadInner {
    /// A thread with a body, not started yet.
    pub(crate) fn new(proc: Proc, args: Vec<Value>) -> Self {
        Self {
            handle: Some(Box::new(Executor::default())),
            proc: Some(proc),
            args,
            state: ThreadState::Created,
            resume_exec: None,
            result: None,
            exception: None,
            joiners: vec![],
            fiber_joiners: vec![],
            pending: Default::default(),
            killed: false,
            masks: vec![],
            uninterruptible: 0,
            park_permit: false,
            last_status: None,
            fiber_scheduler: None,
            parker: None,
            park_indefinite: false,
            park_fds: vec![],
            park_fd_closed: false,
            gate: None,
            blocking_tid: None,
            blocking_ubf: None,
            native_tid: None,
            name: None,
            spawn_location: None,
            report_on_exception: true,
            abort_on_exception: false,
            root_locals: None,
            thread_variables: None,
            priority: 0,
            group: None,
            ractor: None,
        }
    }

    /// Hand the spawning fiber's storage snapshot to this thread's root
    /// executor, so its root Fiber object starts with it (CRuby:
    /// `Thread.new` inherits the current fiber's storage).
    pub(crate) fn seed_fiber_storage(&mut self, storage: Value) {
        if let Some(handle) = &mut self.handle {
            handle.set_inherited_storage(storage);
        }
    }

    /// The control block representing the main thread. Its `Executor` is
    /// the embedder's; the scheduler marks it through `main_exec`.
    pub(crate) fn main() -> Self {
        Self {
            handle: None,
            proc: None,
            args: vec![],
            state: ThreadState::Runnable,
            resume_exec: None,
            result: None,
            exception: None,
            joiners: vec![],
            fiber_joiners: vec![],
            pending: Default::default(),
            killed: false,
            masks: vec![],
            uninterruptible: 0,
            park_permit: false,
            last_status: None,
            fiber_scheduler: None,
            parker: None,
            park_indefinite: false,
            park_fds: vec![],
            park_fd_closed: false,
            gate: None,
            blocking_tid: None,
            blocking_ubf: None,
            native_tid: Some(crate::scheduler::current_kernel_tid()),
            name: None,
            spawn_location: None,
            report_on_exception: true,
            abort_on_exception: false,
            root_locals: None,
            thread_variables: None,
            priority: 0,
            group: None,
            ractor: None,
        }
    }

    /// An inert shell for `Thread.allocate` (never scheduled). Used by
    /// Ruby-level subclasses with their own life cycle, e.g.
    /// `Process::Waiter` returned by `Process.detach`.
    pub(crate) fn shell() -> Self {
        Self {
            handle: None,
            proc: None,
            args: vec![],
            state: ThreadState::Dead,
            resume_exec: None,
            result: None,
            exception: None,
            joiners: vec![],
            fiber_joiners: vec![],
            pending: Default::default(),
            killed: false,
            masks: vec![],
            uninterruptible: 0,
            park_permit: false,
            last_status: None,
            fiber_scheduler: None,
            parker: None,
            park_indefinite: false,
            park_fds: vec![],
            park_fd_closed: false,
            gate: None,
            blocking_tid: None,
            blocking_ubf: None,
            native_tid: None,
            name: None,
            spawn_location: None,
            report_on_exception: true,
            abort_on_exception: false,
            root_locals: None,
            thread_variables: None,
            priority: 0,
            group: None,
            ractor: None,
        }
    }

    /// Whether this is an inert, never-initialized shell (as produced by
    /// the allocator) — `Thread#initialize` refuses anything else.
    pub(crate) fn is_uninitialized_shell(&self) -> bool {
        self.handle.is_none()
            && self.proc.is_none()
            && self.state == ThreadState::Dead
            && self.result.is_none()
            && self.exception.is_none()
    }

    //pub(crate) fn is_main(&self) -> bool {
    //    self.handle.is_none() && self.proc.is_none() && self.state != ThreadState::Dead
    //}

    pub(crate) fn state(&self) -> ThreadState {
        self.state
    }

    pub(crate) fn is_dead(&self) -> bool {
        self.state == ThreadState::Dead
    }

    /// Mark this thread dead without unwinding it — used in a fork child,
    /// where the parent's other threads do not exist.
    ///
    /// Its executor is emptied, in place (a fiber it was running may
    /// still point at it). The frames the thread was suspended in are on
    /// the stack of a kernel thread the child does not have, and libc
    /// hands that stack to the next thread the child starts: a
    /// collection that walked the old frame chain from there on would
    /// read what the new thread has written over it (#2765).
    pub(crate) fn mark_dead_for_fork(&mut self) {
        self.state = ThreadState::Dead;
        self.killed = true;
        self.resume_exec = None;
        if let Some(handle) = &mut self.handle {
            **handle = Executor::default();
        }
    }

    pub(crate) fn proc(&self) -> Option<&Proc> {
        self.proc.as_ref()
    }

    pub(crate) fn args(&self) -> &[Value] {
        &self.args
    }

    pub(crate) fn handle(&mut self) -> &mut Executor {
        self.handle.as_mut().unwrap()
    }

    pub(crate) fn take_error(&mut self) -> MonorubyErr {
        self.handle.as_mut().unwrap().take_error()
    }
}

impl ThreadInner {
    /// The bytes of the control block and what it owns, but for the Ruby
    /// stack and the kernel's.
    pub(super) fn memsize(&self) -> usize {
        use std::mem::size_of;
        size_of::<Self>()
            + self.handle.as_ref().map_or(0, |_| size_of::<Executor>())
            + self.args.capacity() * size_of::<Value>()
            + self.exception.as_ref().map_or(0, |e| e.memsize())
            + self.joiners.capacity() * size_of::<Thread>()
            + self.fiber_joiners.capacity() * size_of::<(Thread, Fiber)>()
            + self.pending.capacity() * size_of::<PendingInterrupt>()
            + self.masks.capacity() * size_of::<Vec<(Value, InterruptTiming)>>()
            + self.park_fds.capacity() * size_of::<i32>()
    }
}
