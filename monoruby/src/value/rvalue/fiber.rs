use super::*;

mod stack;
use stack::FiberStack;
pub(crate) use stack::release_idle as release_idle_fiber_stacks;

#[monoruby_object]
#[derive(PartialEq, Eq)]
pub struct Fiber(Value);

impl Fiber {
    pub(crate) fn new(val: Value) -> Self {
        assert_eq!(val.ty(), Some(ObjTy::FIBER));
        Self(val)
    }

    /// A fiber driving enumerator external iteration. It deliberately
    /// keeps sharing its creator's `$~` / `$_` — see
    /// `FiberInner::svar_isolated`.
    pub(crate) fn from(proc: Proc) -> Self {
        Fiber(Value::new_fiber(FiberInner::with_svar_isolation(
            proc, 0, None, false,
        )))
    }
}

/// The executor a Fiber object runs on: fibers created by `Fiber.new` (and
/// the enumerator internals) own theirs; the per-thread *root* Fiber object
/// (`Fiber.current` at a thread's root context) aliases the already-running
/// root executor, which is owned by the embedder (main) or the thread's
/// control block.
#[derive(Debug)]
pub enum FiberHandle {
    Owned(Box<Executor>),
    Root(std::ptr::NonNull<Executor>),
}

#[derive(Debug)]
pub struct FiberInner {
    handle: FiberHandle,
    proc: Option<Proc>,
    /// The machine stack, from the first activation until the fiber is
    /// seen terminated (or is collected, whichever comes first).
    stack: Option<FiberStack>,
    /// Object id of the `Thread` this fiber belongs to (0 = unchecked:
    /// enumerator-internal fibers). Explicit Fiber API calls from another
    /// thread raise FiberError.
    owner_thread: u64,
    /// Whether the body gets its own `$~` / `$_` scope instead of
    /// sharing the container of the frame that created the block.
    ///
    /// `true` for `Fiber.new` (CRuby starts such a fiber with
    /// `ec->root_lep` set to the proc's LEP, so matches inside it stay
    /// inside). `false` for the enumerator-internal fibers: CRuby
    /// drives external iteration with a *C-function* fiber, whose
    /// `rb_vm_proc_local_ep` is NULL, so its svar lookups fall back to
    /// the frame slot and a match inside an `Enumerator.new { ... }`
    /// block *is* observable by the caller after `next`. monoruby
    /// wraps the user's Ruby proc directly, so it has to opt out here
    /// to keep that behaviour.
    svar_isolated: bool,
}

impl alloc::GC<RValue> for FiberInner {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        // A root handle merely aliases an executor that is marked through
        // its owner (the embedder's main executor / the thread's
        // control block) — and may already be gone for a dead thread.
        if let FiberHandle::Owned(handle) = &self.handle {
            handle.mark(alloc);
        }
        if let Some(proc) = &self.proc {
            proc.mark(alloc);
        }
    }
}

impl FiberInner {
    pub(crate) fn new(
        proc: Proc,
        owner_thread: u64,
        thread_root: Option<std::ptr::NonNull<Executor>>,
    ) -> Self {
        Self::with_svar_isolation(proc, owner_thread, thread_root, true)
    }

    /// [`new`](Self::new) with an explicit choice of svar scoping; see
    /// [`svar_isolated`](Self::svar_isolated).
    pub(crate) fn with_svar_isolation(
        proc: Proc,
        owner_thread: u64,
        thread_root: Option<std::ptr::NonNull<Executor>>,
        svar_isolated: bool,
    ) -> Self {
        let mut vm = Executor::default();
        if let Some(root) = thread_root {
            vm.set_thread_root(root);
        }
        let handle = Box::new(vm);
        Self {
            handle: FiberHandle::Owned(handle),
            proc: Some(proc),
            stack: None,
            owner_thread,
            svar_isolated,
        }
    }

    /// The state `Fiber.allocate` and a copy of a fiber leave behind: an
    /// owned executor with no body. CRuby answers every method of such a
    /// fiber with `FiberError: uninitialized fiber` (#1624).
    pub(crate) fn uninit() -> Self {
        Self {
            handle: FiberHandle::Owned(Box::new(Executor::default())),
            proc: None,
            stack: None,
            owner_thread: 0,
            svar_isolated: true,
        }
    }

    /// Whether this is [`Self::uninit`]'s fiber: only a root fiber has no
    /// body otherwise.
    pub(crate) fn is_uninit(&self) -> bool {
        self.proc.is_none() && !self.is_root()
    }

    /// A root Fiber object aliasing the given (running) root executor.
    pub(crate) fn root(executor: std::ptr::NonNull<Executor>, owner_thread: u64) -> Self {
        Self {
            handle: FiberHandle::Root(executor),
            proc: None,
            stack: None,
            owner_thread,
            // A root fiber *is* its thread's root context; the thread
            // entry already established the scope.
            svar_isolated: false,
        }
    }

    pub(crate) fn is_root(&self) -> bool {
        matches!(self.handle, FiberHandle::Root(_))
    }

    /// Re-anchor a root Fiber object to its executor's *current* address.
    /// `Executor::init` returns the embedder's executor by value, so a root
    /// Fiber materialized during startup (e.g. by a Mutex in the rubygems
    /// shim calling `Fiber.current`) captured a pre-move address; every
    /// `Fiber.current` lookup refreshes it from the live `vm`.
    pub(crate) fn reanchor_root(&mut self, executor: std::ptr::NonNull<Executor>) {
        debug_assert!(self.is_root());
        self.handle = FiberHandle::Root(executor);
    }

    pub(crate) fn owner_thread(&self) -> u64 {
        self.owner_thread
    }

    /// The fiber belongs to the current thread ("fiber called across
    /// threads" otherwise). CRuby's `fiber_switch` checks it after the
    /// resume / transfer preconditions, so the switch paths call it last.
    pub(crate) fn check_owner(&self, vm: &mut Executor) -> Result<()> {
        let owner = self.owner_thread();
        if owner != 0 && owner != crate::scheduler::current_thread(vm).id() {
            return Err(MonorubyErr::fibererr(
                "fiber called across threads".to_string(),
            ));
        }
        Ok(())
    }

    /// The table of the fiber-local variables, `None` for a thread's root
    /// fiber: the thread keeps that one, and its executor may be gone.
    pub(crate) fn locals(&self) -> Option<Value> {
        match &self.handle {
            FiberHandle::Owned(executor) => executor.fiber_locals(),
            FiberHandle::Root(_) => None,
        }
    }

    pub(crate) fn executor(&self) -> &Executor {
        match &self.handle {
            FiberHandle::Owned(handle) => handle,
            // SAFETY: root executors live for their thread's lifetime;
            // cross-thread API calls are rejected before dereferencing.
            FiberHandle::Root(ptr) => unsafe { ptr.as_ref() },
        }
    }

    pub(crate) fn executor_mut(&mut self) -> &mut Executor {
        match &mut self.handle {
            FiberHandle::Owned(handle) => handle,
            // SAFETY: see `executor`.
            FiberHandle::Root(ptr) => unsafe { ptr.as_mut() },
        }
    }

    pub(crate) fn executor_ptr(&mut self) -> *mut Executor {
        self.executor_mut() as *mut _
    }

    pub fn state(&self) -> FiberState {
        self.executor().fiber_state()
    }

    /// The block the fiber runs, `None` for a root fiber.
    pub(crate) fn body(&self) -> Option<Proc> {
        self.proc
    }

    pub fn func_id(&self) -> Option<FuncId> {
        self.proc.as_ref().map(|p| p.func_id())
    }

    pub fn is_terminated(&self) -> bool {
        self.state() == FiberState::Terminated
    }
}

impl Fiber {
    ///
    /// `Fiber#resume` (CRuby `fiber_resume_kw`): validity checks, link
    /// bookkeeping, then a resume-style switch. The switch-back side
    /// (yield or termination) is handled in [`Self::receive_switch_back`].
    ///
    pub fn resume(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        arg0: Array,
    ) -> Result<Value> {
        self.check_resumable(vm)?;
        self.check_owner(vm)?;
        match self.state() {
            // Pass the arguments individually so block-parameter binding
            // applies (`|a|` receives `:first`, not `[:first]`).
            FiberState::Created => self.invoke_fiber(vm, globals, &arg0),
            FiberState::Suspended if self.executor().is_killed() => {
                self.deliver_pending_kill(vm, globals, true, arg0.peel())
            }
            FiberState::Suspended => self.resume_fiber(vm, globals, arg0.peel()),
            FiberState::Terminated => unreachable!(),
        }
    }

    /// The CRuby `fiber_resume_kw` precondition ladder, in message order.
    #[inline(always)]
    fn check_resumable(&self, vm: &mut Executor) -> Result<()> {
        let target = self.executor() as *const Executor;
        if self.state() == FiberState::Terminated {
            return Err(MonorubyErr::fibererr(
                "attempt to resume a terminated fiber".to_string(),
            ));
        }
        if target == (vm as *const Executor) {
            return Err(MonorubyErr::fibererr(
                "attempt to resume the current fiber".to_string(),
            ));
        }
        if self.executor().parent_fiber().is_some() {
            return Err(MonorubyErr::fibererr(
                "attempt to resume a resumed fiber (double resume)".to_string(),
            ));
        }
        if self.executor().resuming_fiber().is_some() {
            return Err(MonorubyErr::fibererr(
                "attempt to resume a resuming fiber".to_string(),
            ));
        }
        // CRuby 3.1+: what matters is how the fiber is *suspended*, not
        // whether it was ever transferred to. One parked in a `transfer`
        // cannot be resumed; one that came back by transfer and then
        // stopped in `Fiber.yield` can.
        if self.state() == FiberState::Suspended && !self.executor().is_yielding() {
            return Err(MonorubyErr::fibererr(
                "attempt to resume a transferring fiber".to_string(),
            ));
        }
        Ok(())
    }

    ///
    /// `Fiber#transfer` (CRuby `rb_fiber_transfer_kw`): the target must not
    /// be on a resume chain nor suspended in `Fiber.yield`; a self-transfer
    /// is a no-op that passes its arguments through. Where the target's
    /// body *terminates* is computed here (CRuby's `return_fiber`): its
    /// `prev` if it was resumed, otherwise the deepest fiber on the current
    /// thread root's resuming chain.
    ///
    pub fn transfer(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        args: &[Value],
    ) -> Result<Value> {
        {
            let target = self.executor();
            if target.resuming_fiber().is_some() {
                return Err(MonorubyErr::fibererr(
                    "attempt to transfer to a resuming fiber".to_string(),
                ));
            }
            if target.is_yielding() {
                return Err(MonorubyErr::fibererr(
                    "attempt to transfer to a yielding fiber".to_string(),
                ));
            }
        }
        // CRuby's `fiber_switch` order: a self-transfer, then the thread,
        // then a dead target.
        if self.executor_ptr() == (vm as *mut Executor) {
            // Transferring to the currently running fiber: continue in
            // place, the call evaluating to its own arguments.
            let val = Self::passing_arg(args);
            vm.set_switch_value(val);
            return Ok(val);
        }
        self.check_owner(vm)?;
        if self.state() == FiberState::Terminated {
            return Err(MonorubyErr::fibererr("dead fiber called".to_string()));
        }
        // CRuby return_fiber(terminate=true), evaluated eagerly: nothing
        // that runs while the target is on top can change this answer (its
        // own nested switches restore the links before it continues).
        let return_to = match self.executor().parent_fiber() {
            Some(prev) => prev,
            None => {
                let mut cur = vm.thread_root_or_self();
                // SAFETY: resuming-chain members are suspended executors,
                // valid while their fibers are alive.
                while let Some(next) = unsafe { cur.as_ref() }.resuming_fiber() {
                    cur = next;
                }
                cur
            }
        };
        let val = Self::passing_arg(args);
        match self.state() {
            // The first activation hands the arguments to the block
            // parameters; what the switch brought is nil then (CRuby's
            // `rb_fiber_start` clears `cont.value`).
            FiberState::Created => {
                self.prepare_activation(vm, return_to, false)?;
                let res = self.invoke_fiber_inner(vm, globals, args, None, false);
                self.receive_switch_back(vm, globals, res)
            }
            FiberState::Suspended if self.executor().is_killed() => {
                self.deliver_pending_kill(vm, globals, false, val)
            }
            FiberState::Suspended => {
                {
                    let child = self.executor_mut();
                    child.set_return_to(return_to);
                    child.set_yielding(false);
                    child.set_switch_value(val);
                }
                let invoker = CODEGEN.with(|codegen| codegen.borrow().transfer_fiber);
                #[cfg(feature = "prof")]
                crate::prof::set_executor(self.executor_ptr());
                crate::builtins::fiddle::fiber_running(self.executor_mut());
                let res = invoker(vm as _, self.executor_mut(), val);
                self.receive_switch_back(vm, globals, res)
            }
            FiberState::Terminated => unreachable!(),
        }
    }

    /// The preconditions of the switch `Fiber#raise` / `Fiber#kill` make
    /// into a fiber that is neither current nor an active ancestor, in
    /// CRuby's order (`fiber_raise`): one suspended in a transfer is
    /// switched into as by `transfer`, which has nothing left to refuse
    /// here; any other — suspended in `Fiber.yield`, or running on
    /// another thread — as by `resume`, with its whole ladder (a fiber
    /// running elsewhere is a double resume). The thread check is last.
    pub(crate) fn check_injectable(&self, vm: &mut Executor, resume_style: bool) -> Result<()> {
        if resume_style || self.executor().parent_fiber().is_some() {
            self.check_resumable(vm)?;
        }
        self.check_owner(vm)
    }

    /// Switch into a suspended fiber that a `Fiber#kill` marked without
    /// unwinding it (the kill came from another thread and failed there,
    /// or it was killed already and its `ensure` suspended it again):
    /// CRuby's `fiber_switch` checks `fiber->killed` as soon as the fiber
    /// is back (`fiber_check_killed`), so the fiber unwinds from its
    /// suspension point instead of continuing, and the switch evaluates
    /// to *val* — what it passed in, which the fiber hands back when it
    /// terminates (`switch_value`). Delivered here, on the switching
    /// side, as the kill injection `Fiber#kill` itself does; nothing of
    /// the fiber runs in between, so the two are indistinguishable.
    pub(crate) fn deliver_pending_kill(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        resume_style: bool,
        val: Value,
    ) -> Result<Value> {
        self.executor_mut().set_switch_value(val);
        let err = MonorubyErr::new(MonorubyErrKind::FiberKill, "killed");
        self.inject_error(vm, globals, err, resume_style)
    }

    /// The value a switch call evaluates to on the target side: nil for no
    /// args, the argument itself for one, an Array for several.
    fn passing_arg(args: &[Value]) -> Value {
        match args.len() {
            0 => Value::nil(),
            1 => args[0],
            _ => Value::array_from_iter(args.iter().cloned()),
        }
    }

    ///
    /// Inject `err` into this *suspended* fiber, resuming it so its pending
    /// suspension point (a `Fiber.yield`, or the switch primitive of a
    /// `transfer`/`resume` it is parked in) raises the error there —
    /// `Fiber#raise` / `Fiber#kill` delivery. The injected error is placed
    /// in the fiber's own executor and the switch value is the null
    /// sentinel, which every receive path maps to "take the error from my
    /// own executor".
    ///
    pub(crate) fn inject_error(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        err: MonorubyErr,
        resume_style: bool,
    ) -> Result<Value> {
        // The switch primitives pass the resume value through verbatim as
        // their own return value; `Value` (NonZeroU64) cannot spell the null
        // sentinel, so reinterpret the invoker as taking a raw u64 —
        // identical ABI (`Value` is a transparent u64).
        type RawSwitch = extern "C" fn(*mut Executor, &mut Executor, u64) -> Option<Value>;
        if resume_style {
            // Resume-style (yielding fiber): establish the prev link like a
            // normal resume so an unwind returns to us.
            vm.set_resuming_fiber(std::ptr::NonNull::new(self.executor_ptr()));
            {
                let vm_ptr = std::ptr::NonNull::new(vm as *mut Executor).unwrap();
                let child = self.executor_mut();
                child.set_return_to(vm_ptr);
                child.set_yielding(false);
                child.set_error(err);
            }
            let invoker = CODEGEN.with(|codegen| codegen.borrow().resume_fiber);
            // SAFETY: same ABI, see `RawSwitch`.
            let invoker: RawSwitch = unsafe { std::mem::transmute(invoker) };
            #[cfg(feature = "prof")]
            crate::prof::set_executor(self.executor_ptr());
            crate::builtins::fiddle::fiber_running(self.executor_mut());
            let res = invoker(vm as _, self.executor_mut(), 0);
            self.receive_switch_back(vm, globals, res)
        } else {
            // Transfer-style (fiber suspended in a transfer): same return
            // target computation as a transfer.
            let return_to = match self.executor().parent_fiber() {
                Some(prev) => prev,
                None => {
                    let mut cur = vm.thread_root_or_self();
                    // SAFETY: see `transfer`.
                    while let Some(next) = unsafe { cur.as_ref() }.resuming_fiber() {
                        cur = next;
                    }
                    cur
                }
            };
            {
                let child = self.executor_mut();
                child.set_return_to(return_to);
                child.set_error(err);
            }
            let invoker = CODEGEN.with(|codegen| codegen.borrow().transfer_fiber);
            // SAFETY: same ABI, see `RawSwitch`.
            let invoker: RawSwitch = unsafe { std::mem::transmute(invoker) };
            #[cfg(feature = "prof")]
            crate::prof::set_executor(self.executor_ptr());
            crate::builtins::fiddle::fiber_running(self.executor_mut());
            let res = invoker(vm as _, self.executor_mut(), 0);
            self.receive_switch_back(vm, globals, res)
        }
    }

    pub fn enum_yield_values(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        self_val: Enumerator,
        val: Value,
    ) -> Result<Value> {
        let v = match self.state() {
            FiberState::Created => {
                // Made for this very call: by a TracePoint hook when the
                // call is in one (see `Fiber.new`).
                self.executor_mut().trace_active = vm.trace_active;
                self.invoke_fiber_with_self(vm, globals, &[], self_val.into())?
            }
            FiberState::Suspended => self.resume_fiber(vm, globals, val)?,
            FiberState::Terminated => {
                return Err(MonorubyErr::stopiterationerr(
                    "iteration reached an end".to_string(),
                ))
            }
        };
        Ok(v)
    }

    pub fn generator_yield_values(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        yielder: Value,
    ) -> Result<Value> {
        match self.state() {
            // First activation: the yielder is the block parameter (`|y|`).
            FiberState::Created => self.invoke_fiber(vm, globals, &[yielder]),
            // Subsequent resumes: this value becomes the return value of the
            // `y.yield(...)` that suspended the generator. For `each`/`to_a`
            // nothing is fed back, so it must be `nil` (CRuby's `Yielder#yield`
            // returns nil) — NOT the yielder itself, which previously leaked a
            // `Yielder` into user code (e.g. `r << y.yield(1)`) and then
            // aborted the process when that value was inspected.
            FiberState::Suspended => self.resume_fiber(vm, globals, Value::nil()),
            FiberState::Terminated => Err(MonorubyErr::stopiterationerr(
                "iteration reached an end".to_string(),
            )),
        }
    }

    /// Take the stack the fiber is going to run on.
    fn initialize(&mut self) -> Result<()> {
        let stack = FiberStack::acquire().map_err(|err| {
            MonorubyErr::fibererr(format!("can't alloc machine stack to fiber: {err}"))
        })?;
        let stack_top = stack.top();
        #[cfg(feature = "prof")]
        let prof_stack = (stack.usable_bottom() as usize, stack_top as usize);
        self.stack = Some(stack);
        let handle = self.executor_mut();
        handle.save_rsp(stack_top);
        handle.set_stack_limit(stack_top);
        #[cfg(feature = "prof")]
        {
            handle.prof_stack = prof_stack;
        }
        Ok(())
    }

    /// Give the stack of a terminated fiber back at once, without waiting
    /// for the fiber to be collected (CRuby's `fiber_stack_release`): the
    /// body has returned, so nothing runs on it or points into it any
    /// more. Called on another stack than the fiber's own.
    #[inline]
    fn release_stack(&mut self) {
        debug_assert_eq!(FiberState::Terminated, self.state());
        debug_assert!(self.executor().try_cfp().is_none());
        self.stack = None;
    }

    /// Pre-switch bookkeeping shared by first activations: allocate the
    /// stack, record the Fiber identity, set the termination target and
    /// (for resume-style activations) the resume links.
    fn prepare_activation(
        &mut self,
        vm: &mut Executor,
        return_to: std::ptr::NonNull<Executor>,
        resume_style: bool,
    ) -> Result<()> {
        assert_eq!(FiberState::Created, self.state());
        let fiber_val = self.0;
        self.initialize()?;
        if resume_style {
            vm.set_resuming_fiber(std::ptr::NonNull::new(self.executor_ptr()));
        }
        let handle = self.executor_mut();
        handle.set_current_fiber(fiber_val);
        handle.set_return_to(return_to);
        Ok(())
    }

    ///
    /// Initialize and invoke the fiber (resume-style: the caller becomes
    /// both `prev` and the termination target).
    ///
    /// - the fiber must be FiberState::Created.
    ///
    pub(super) fn invoke_fiber(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        arg: &[Value],
    ) -> Result<Value> {
        let vm_ptr = std::ptr::NonNull::new(vm as *mut Executor).unwrap();
        self.prepare_activation(vm, vm_ptr, true)?;
        let res = self.invoke_fiber_inner(vm, globals, arg, None, true);
        self.receive_switch_back(vm, globals, res)
    }

    ///
    /// Initialize and invoke the fiber with *self* (enumerator internals).
    ///
    /// - the fiber must be FiberState::Created.
    ///
    pub(super) fn invoke_fiber_with_self(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        arg: &[Value],
        self_val: Value,
    ) -> Result<Value> {
        let vm_ptr = std::ptr::NonNull::new(vm as *mut Executor).unwrap();
        self.prepare_activation(vm, vm_ptr, true)?;
        let res = self.invoke_fiber_inner(vm, globals, arg, Some(self_val), true);
        self.receive_switch_back(vm, globals, res)
    }

    fn invoke_fiber_inner(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        arg: &[Value],
        self_val: Option<Value>,
        resume_style: bool,
    ) -> Option<Value> {
        let proc = ProcData::from_proc(self.proc.as_ref().unwrap());
        // A `Fiber.new` body owns its special variables (CRuby sets
        // `ec->root_lep` to the proc's LEP when the fiber starts);
        // enumerator-internal fibers opt out and stay shared.
        let root_lep = if self.svar_isolated { proc.outer() } else { None };
        let invoker = match (self_val.is_some(), resume_style) {
            (true, _) => globals.invokers.fiber_with_self,
            (false, true) => globals.invokers.fiber,
            (false, false) => globals.invokers.fiber_transfer,
        };
        // A hook of `:fiber_switch` runs on the new fiber before its
        // frame takes the arguments (`tracepoint::fiber_started`): they
        // are kept alive from here meanwhile.
        let temp = vm.temp_len();
        if globals.trace.events & crate::builtins::tracepoint::event::FIBER_SWITCH != 0 {
            for v in arg {
                vm.temp_push(*v);
            }
            if let Some(self_val) = self_val {
                vm.temp_push(self_val);
            }
        }
        let handle = self.executor_mut();
        handle.enter_root_svar_scope(root_lep);
        #[cfg(feature = "prof")]
        crate::prof::set_executor(handle);
        crate::builtins::fiddle::fiber_running(handle);
        let res = invoker(
            vm,
            globals,
            &proc,
            self_val.unwrap_or_default(),
            arg.as_ptr(),
            arg.len(),
            handle,
        );
        #[cfg(feature = "prof")]
        crate::prof::set_executor(vm);
        vm.temp_clear(temp);
        res
    }

    pub(super) fn resume_fiber(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        val: Value,
    ) -> Result<Value> {
        self.check_not_across_resume(vm)?;
        vm.set_resuming_fiber(std::ptr::NonNull::new(self.executor_ptr()));
        {
            let vm_ptr = std::ptr::NonNull::new(vm as *mut Executor).unwrap();
            let child = self.executor_mut();
            child.set_return_to(vm_ptr);
            child.set_yielding(false);
            child.set_switch_value(val);
        }
        let invoker = CODEGEN.with(|codegen| codegen.borrow().resume_fiber);
        #[cfg(feature = "prof")]
        crate::prof::set_executor(self.executor_ptr());
        crate::builtins::fiddle::fiber_running(self.executor_mut());
        let res = invoker(vm as _, self.executor_mut(), val);
        self.receive_switch_back(vm, globals, res)
    }

    /// Guard the enumerator-internal resume path (which skips
    /// `check_resumable`) against switching into a live executor: resuming
    /// the current context or an executor already on the active chain would
    /// switch the native stack into a live frame (SIGSEGV).
    fn check_not_across_resume(&mut self, vm: &mut Executor) -> Result<()> {
        let target = self.executor_ptr() as *const Executor;
        if target == (vm as *const Executor) {
            return Err(MonorubyErr::fibererr(
                "attempt to resume the current fiber".to_string(),
            ));
        }
        let mut cur = vm.parent_fiber();
        while let Some(p) = cur {
            if (p.as_ptr() as *const Executor) == target {
                return Err(MonorubyErr::fibererr(
                    "attempt to resume a resumed fiber (double resume)".to_string(),
                ));
            }
            cur = unsafe { p.as_ref().parent_fiber() };
        }
        Ok(())
    }

    ///
    /// Post-switch bookkeeping: runs on the *receiving* side of every
    /// switch-back into `vm` (yield-back, termination, or a value passed
    /// back through a transfer).
    ///
    /// - Clears the resume links CRuby's `return_fiber` clears (the child's
    ///   `prev` and our `resuming_fiber`) and marks a yield-suspension.
    /// - Maps the null switch value to "an error was relayed into MY
    ///   executor" (termination relay / raise injection).
    /// - Records the value the switch brought as `vm`'s `switch_value`.
    /// - Swallows the kill unwind of a killed child (`Fiber#kill`), the
    ///   switch evaluating to the child's own `switch_value`, as CRuby's
    ///   `rb_fiber_terminate` passes `cont.value` on.
    /// - Delivers a `Fiber#kill` that targeted *us* while we were an active
    ///   ancestor on the resume chain, or while we were switched away
    ///   with a kill already marked on us.
    ///
    /// What the switch back from a child a kill ended evaluates to: the
    /// value of the child's last switch in, which `vm` now holds as its
    /// own.
    fn killed_switch_value(&self, vm: &mut Executor) -> Value {
        let val = self.executor().switch_value();
        vm.set_switch_value(val);
        val
    }

    fn receive_switch_back(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        res: Option<Value>,
    ) -> Result<Value> {
        // The untraced path hands the result straight on.
        if globals.trace.events & crate::builtins::tracepoint::event::FIBER_SWITCH == 0 {
            return self.switched_back(vm, res);
        }
        self.switched_back_traced(vm, globals, res)
    }

    /// `:fiber_switch`, in the fiber switched (back) to, in front of
    /// what the switch brought.
    #[cold]
    #[inline(never)]
    fn switched_back_traced(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        res: Option<Value>,
    ) -> Result<Value> {
        let res = self.switched_back(vm, res);
        crate::builtins::tracepoint::fiber_switched(vm, globals, res, None)
    }

    #[inline(always)]
    fn switched_back(&mut self, vm: &mut Executor, res: Option<Value>) -> Result<Value> {
        #[cfg(feature = "prof")]
        crate::prof::set_executor(vm);
        crate::builtins::fiddle::fiber_running(vm);
        vm.set_resuming_fiber(None);
        if self.stack.is_some() && self.is_terminated() {
            self.release_stack();
        }
        {
            let child = self.executor_mut();
            if child.fiber_state() == FiberState::Suspended {
                // The only way a *resume-style* call returns without the
                // child terminating is a `Fiber.yield`; for a transfer,
                // control legitimately comes back through third parties, in
                // which case the child's links were already maintained at
                // its own switch points and these writes are no-ops.
                if child.parent_fiber().map(|p| p.as_ptr())
                    == Some(vm as *mut Executor)
                {
                    child.set_parent_fiber(None);
                    child.set_yielding(true);
                }
            }
        }
        if vm.is_killed() {
            // We are a killed fiber that switched away — from an `ensure`
            // its kill runs, or before a kill from another thread could
            // reach it — and are now back: CRuby's `fiber_switch` unwinds
            // such a fiber again at once (`fiber_check_killed`), whatever
            // the switch brought back, an error relayed to us included.
            if res.is_none() && vm.has_error() {
                vm.discard_error();
            }
            return Err(MonorubyErr::new(MonorubyErrKind::FiberKill, "killed"));
        }
        match res {
            Some(val) => {
                vm.set_switch_value(val);
                Ok(val)
            }
            None => {
                let killed = self.executor().is_killed();
                if vm.has_error() {
                    let mut err = vm.take_error();
                    if killed && matches!(err.kind(), MonorubyErrKind::FiberKill) {
                        Ok(self.killed_switch_value(vm))
                    } else {
                        // Raised again on this side of the switch, as
                        // CRuby's `fiber_switch` does (`rb_exc_raise`):
                        // `:raise` is announced here once more.
                        err.raise_traced = false;
                        Err(err)
                    }
                } else if killed {
                    Ok(self.killed_switch_value(vm))
                } else if self.executor().has_error() {
                    // Legacy activation-error path: the error stayed on the
                    // child executor.
                    Err(self.executor_mut().take_error())
                } else {
                    Err(MonorubyErr::fibererr("fiber switch failed".to_string()))
                }
            }
        }
    }
}

impl FiberInner {
    /// The bytes of the fiber's context, and what its stack counts for
    /// while it holds one (most of the mapping is never touched).
    pub(super) fn memsize(&self) -> usize {
        let handle = match &self.handle {
            FiberHandle::Owned(_) => std::mem::size_of::<Executor>(),
            FiberHandle::Root(_) => 0,
        };
        handle + self.stack.as_ref().map_or(0, |_| stack::HELD_STACK_WEIGHT as usize)
    }
}
