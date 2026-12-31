use super::*;
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};

//
// Fiber class
//

/// Hidden ivar carrying the fiber-local storage Hash (`Fiber#storage`).
const STORAGE_IVAR: &str = "/fiber_storage";

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Fiber", FIBER_CLASS, ObjTy::FIBER);
    globals.store[FIBER_CLASS].set_alloc_func(fiber_alloc_func);
    globals.define_builtin(
        FIBER_CLASS,
        builtin_sig("new", FIBER_NEW_SIG)
            .class_method()
            .effect(Effect::CAPTURE),
    );
    let init_fid = globals.define_builtin(
        FIBER_CLASS,
        builtin_sig("initialize", FIBER_INITIALIZE_SIG)
            .private()
            .effect(Effect::CAPTURE),
    );
    globals.store.record_fiber_initialize_fid(init_fid);
    globals.define_builtin(
        FIBER_CLASS,
        builtin_sig("yield", FIBER_YIELD_SIG)
            .class_method()
            .inline(inline_gen2!(fiber_yield_inline)),
    );
    globals.define_builtin(
        FIBER_CLASS,
        builtin("current", current, 0)
            .class_method()
            .inline(inline_gen2!(fiber_current_gen)),
    );
    // The fiber running on this executor, or nil at a thread's root context
    // (where `Fiber.current` substitutes the root Fiber object). Internal:
    // `Thread#[]`'s fiber-local tables key off it (`:root` for nil).
    globals.define_builtin_class_func(FIBER_CLASS, "__current_fiber", current_fiber, 0);
    globals.define_builtin_class_func(FIBER_CLASS, "blocking?", class_blocking_p, 0);
    globals.define_builtin_class_func(FIBER_CLASS, "blocking", class_blocking, 0);
    globals.define_builtin_class_func(FIBER_CLASS, "scheduler", scheduler_get, 0);
    globals.define_builtin_class_func(FIBER_CLASS, "current_scheduler", current_scheduler, 0);
    globals.define_builtin(
        FIBER_CLASS,
        builtin_sig("set_scheduler", SET_SCHEDULER_SIG).class_method(),
    );
    globals.define_builtin(
        FIBER_CLASS,
        builtin_sig("schedule", SCHEDULE_SIG).class_method(),
    );
    globals.define_builtin(
        FIBER_CLASS,
        builtin_sig("[]", CLASS_STORAGE_GET_SIG).class_method(),
    );
    globals.define_builtin(
        FIBER_CLASS,
        builtin_sig("[]=", CLASS_STORAGE_SET_SIG).class_method(),
    );
    globals.define_builtin(FIBER_CLASS, builtin_sig("resume", RESUME_SIG));
    globals.define_builtin(FIBER_CLASS, builtin_sig("transfer", TRANSFER_SIG));
    globals.define_builtin_func(FIBER_CLASS, "alive?", alive_p, 0);
    globals.define_builtin_func(FIBER_CLASS, "kill", kill, 0);
    globals.define_builtin(FIBER_CLASS, builtin_sig("raise", FIBER_RAISE_SIG));
    globals.define_builtin_func(FIBER_CLASS, "blocking?", blocking_p, 0);
    globals.define_builtin_func(FIBER_CLASS, "storage", storage_get, 0);
    globals.define_builtin(FIBER_CLASS, builtin_sig("storage=", STORAGE_SET_SIG));
    globals.define_builtin_func(FIBER_CLASS, "to_s", inspect, 0);
    globals.define_builtin_func(FIBER_CLASS, "__suspended_frames", suspended_frames, 0);
    globals.define_builtin_alias(FIBER_CLASS, "inspect", "to_s");
}

/// Allocator for `Fiber` and its subclasses: the uninitialized fiber
/// CRuby's `Fiber.allocate` returns, which every method refuses. A plain
/// object in its place tripped the `FIBER` assertion the first time one
/// was resumed (#1624).
pub(crate) extern "C" fn fiber_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::new_fiber_with_class(FiberInner::uninit(), class_id)
}

/// The receiver as a fiber that has a body, or CRuby's `FiberError:
/// uninitialized fiber` for the one `Fiber.allocate` and a copy of a
/// fiber (`dup` / `clone`) leave behind (#1624).
fn initialized_fiber(val: Value) -> Result<Fiber> {
    if val.ty() == Some(ObjTy::FIBER) && !val.as_fiber_inner().is_uninit() {
        Ok(Fiber::new(val))
    } else {
        Err(MonorubyErr::fibererr("uninitialized fiber".to_string()))
    }
}

fn storage_ivar_id() -> IdentId {
    IdentId::get_id(STORAGE_IVAR)
}

///
/// The `Fiber` object of the current execution context: the fiber running
/// on this executor, or — at a thread's root context — a lazily created
/// root Fiber object aliasing the root executor itself, so root identity
/// is stable (`Fiber.current == Fiber.current`) and per thread.
///
pub(crate) fn current_fiber_obj(vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
    if let Some(f) = vm.current_fiber() {
        return Ok(f);
    }
    if let Some(obj) = vm.root_fiber_obj() {
        // The cached object may have captured a pre-move executor address
        // (the embedder's executor is returned by value from
        // `Executor::init`); re-anchor it to the live one.
        let ptr = std::ptr::NonNull::new(vm as *mut Executor).unwrap();
        Fiber::new(obj).reanchor_root(ptr);
        return Ok(obj);
    }
    let owner = crate::scheduler::current_thread(vm).id();
    let ptr = std::ptr::NonNull::new(vm as *mut Executor).unwrap();
    let inner = FiberInner::root(ptr, owner);
    let obj = Value::new_fiber(inner);
    if let Some(storage) = vm.inherited_storage() {
        globals.store.set_ivar(obj, storage_ivar_id(), storage)?;
    }
    vm.set_root_fiber_obj(obj);
    // A GC triggered while an ordinary fiber runs marks only the running
    // executor; keep the root Fiber reachable through Globals regardless of
    // which executor triggers the collection.
    globals.root_fiber_objs.push(obj);
    Ok(obj)
}

/// A copy of the current fiber's storage (`Thread.new` / `Fiber.new`
/// inheritance), or `None` when it has none.
pub(crate) fn current_fiber_storage(
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Option<Value>> {
    // Read without materializing a root Fiber object: at an untouched root
    // context the storage (if any) is still the thread-creation snapshot.
    let cur = if let Some(f) = vm.current_fiber() {
        f
    } else if let Some(obj) = vm.root_fiber_obj() {
        obj
    } else {
        return Ok(vm.inherited_storage().map(|v| v.dup()));
    };
    Ok(globals
        .store
        .get_ivar(cur, storage_ivar_id())
        .filter(|v| !v.is_nil())
        .map(|v| v.dup()))
}

/// Explicit Fiber API calls (resume/transfer/raise/kill) are only legal from
/// the thread the fiber was created on (CRuby: "fiber called across
/// threads"). The switch paths check it last, as CRuby's `fiber_switch`
/// does after the resume / transfer preconditions
/// ([`FiberInner::check_owner`]); this is the up-front form for the root
/// fiber, which is never switched into this way.
fn check_same_thread(vm: &mut Executor, fiber: &FiberInner) -> Result<()> {
    fiber.check_owner(vm)
}

/// Validate a storage Hash (`Fiber.new(storage:)` / `Fiber#storage=`):
/// Hash-typed, unfrozen, Symbol keys only.
fn validate_storage(globals: &Globals, hash: Value) -> Result<()> {
    let Some(h) = hash.try_hash_ty() else {
        return Err(MonorubyErr::typeerr("storage must be a hash"));
    };
    if hash.is_frozen() {
        return Err(MonorubyErr::frozenerr("storage must not be frozen"));
    }
    for k in h.keys() {
        if k.try_symbol().is_none() {
            return Err(MonorubyErr::typeerr(format!(
                "wrong argument type {} (expected Symbol)",
                k.builtin_class_name(&globals.store)
            ))
            .quoting(&globals.store, k));
        }
    }
    Ok(())
}

/// Storage keys: Symbols pass through; String / `#to_str` convertibles are
/// interned (Ruby 3.4 semantics); anything else is a TypeError. `#to_sym`
/// is deliberately not consulted.
fn storage_key(vm: &mut Executor, globals: &mut Globals, key: Value) -> Result<Value> {
    if key.try_symbol().is_some() {
        return Ok(key);
    }
    let id = key.coerce_to_symbol_or_string(vm, globals)?;
    Ok(Value::symbol(id))
}

///
/// ### Fiber.current
///
/// - current -> Fiber
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/current.html]
#[monoruby_builtin]
fn current(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    current_fiber_obj(vm, globals)
}

fn fiber_current_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    super::hash::inline_helper_call(
        state,
        ir,
        store,
        callid,
        0,
        fiber_current_c as *const () as u64,
        true,
    )
}

/// [`current`] for the JIT, in the `Hash#[]` helper ABI.
extern "C" fn fiber_current_c(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Value,
    _: Value,
) -> Option<Value> {
    match current_fiber_obj(vm, globals) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

/// `Fiber.__current_fiber` — see `init`.
#[monoruby_builtin]
fn current_fiber(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(vm.current_fiber().unwrap_or_default())
}

///
/// ### Fiber.new
///
/// - new(blocking: false, storage: true) {|obj| ... } -> Fiber
///
/// `Class#new` for fibers: allocates one and runs its `initialize`, which
/// may be a subclass's (#3174). It is a method of its own for speed: the
/// `(...)` of the one in class.rb costs more than all of this for a native
/// `initialize` that takes keywords.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/new.html]
#[monoruby_builtin]
fn fiber_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[variadic] args: &[Value],
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let kw = kw.and_then(|kw| kw.try_hash_ty());
    let obj = fiber_alloc_func(class_id, globals);
    vm.temp_push(obj);
    let initialize = globals
        .store
        .check_method_for_class(class_id, IdentId::INITIALIZE)
        .and_then(|entry| entry.func_id());
    let res = if kw.is_none() && initialize == globals.store.fiber_initialize_fid() {
        initialize_fiber(vm, globals, obj, lfp.block(), pc, None, None)
    } else {
        vm.invoke_method_inner(globals, IdentId::INITIALIZE, obj, args, lfp.block(), kw)
    };
    vm.temp_pop();
    res?;
    Ok(obj)
}

///
/// ### Fiber#initialize
///
/// - initialize(blocking: false, storage: true) {|obj| ... } -> self
///
/// Gives an allocated fiber its body. One whose subclass's `initialize`
/// never gets here stays uninitialized (#3174). Positional arguments are
/// ignored, as in CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/new.html]
#[monoruby_builtin]
fn fiber_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[variadic] _args: &[Value],
    #[kw] blocking: Option<Value>,
    #[kw] storage: Option<Value>,
) -> Result<Value> {
    initialize_fiber(
        vm,
        globals,
        lfp.self_val(),
        lfp.block(),
        pc,
        blocking,
        storage,
    )
}

/// The work of [`fiber_initialize`], for the fiber *self_val*.
fn initialize_fiber(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_val: Value,
    bh: Option<BlockHandler>,
    pc: BytecodePtr,
    blocking: Option<Value>,
    storage: Option<Value>,
) -> Result<Value> {
    // CRuby's `rb_block_proc()`.
    let Some(bh) = bh else {
        return Err(MonorubyErr::create_proc_no_block());
    };
    let storage = match storage {
        // `storage: nil` — start empty, lazily materialized; no inheritance.
        Some(v) if v.is_nil() => None,
        Some(v) if v != Value::bool(true) => {
            validate_storage(globals, v)?;
            Some(v.dup())
        }
        // Default: inherit a copy of the creating fiber's storage.
        _ => current_fiber_storage(vm, globals)?,
    };
    if !self_val.as_fiber_inner().is_uninit() {
        return Err(MonorubyErr::runtimeerr("cannot initialize twice"));
    }
    let proc = vm.generate_proc(globals, bh, pc)?;
    let owner = crate::scheduler::current_thread(vm).id();
    let thread_root = vm.thread_root_or_self();
    // The fiber may be an old object by now, and the proc is a new one.
    self_val.rvalue_mut().write_barrier(proc.as_val());
    let inner = self_val.as_fiber_inner_mut();
    inner.set_body(proc, owner, thread_root);
    inner
        .executor_mut()
        .set_fiber_blocking(blocking.is_some_and(|v| v.as_bool()));
    // A fiber made by a TracePoint hook raises no event, ever: CRuby
    // copies the execution context it is made in, "inside a hook"
    // included. That is also what keeps a `:fiber_switch` hook that
    // runs a fiber from calling itself without end.
    inner.executor_mut().trace_active = vm.trace_active;
    if let Some(st) = storage {
        globals.store.set_ivar(self_val, storage_ivar_id(), st)?;
    }
    Ok(self_val)
}

///
/// ### Fiber.yield
///
/// - yield(*arg = nil) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/yield.html]
#[monoruby_builtin]
fn fiber_yield(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    if vm.parent_fiber().is_none() {
        return Err(MonorubyErr::fibererr(
            "attempt to yield on a not resumed fiber".to_string(),
        ));
    }
    let len = rest.len();
    let val = if len == 0 {
        Value::nil()
    } else if len == 1 {
        rest[0]
    } else {
        rest.as_val()
    };
    vm.yield_fiber(globals, val)
}

/// Out-of-line error path for the inlined `Fiber.yield`: yielding with
/// no parent fiber (the main fiber, a thread's root, or a
/// transferred fiber) raises FiberError instead of switching through a
/// null parent pointer.
pub(crate) extern "C" fn fiber_yield_no_parent(vm: &mut Executor) -> Option<Value> {
    vm.set_error(MonorubyErr::fibererr(
        "attempt to yield on a not resumed fiber".to_string(),
    ));
    None
}

///
/// `:fiber_switch` for a fiber that is back from a `Fiber.yield` compiled
/// code ran in line (`emit_fiber_yield_call`, which tests the event's bit
/// after the switch stub returns): *res* is what the stub answered and
/// *pc* the call site in the body *iseq* (that of a method inlined into
/// the compiled frame, possibly), which stand in for the frame and the
/// caller's pc that the interpreter's `Fiber.yield` has.
///
/// Null with the exception pending on *vm* when the switch brought one
/// (which the compiled code's error exit reads there already) or when a
/// hook raised.
///
pub(crate) extern "C" fn fiber_yield_traced(
    vm: &mut Executor,
    res: Option<Value>,
    globals: &mut Globals,
    pc: BytecodePtr,
    iseq: ISeqId,
) -> Option<Value> {
    let res = match res {
        Some(val) => Ok(val),
        None if vm.has_error() => Err(vm.take_error()),
        // An error of the switch itself: nothing to run a hook in front of.
        None => return None,
    };
    match tracepoint::fiber_switched(vm, globals, res, Some((iseq, pc))) {
        Ok(val) => Some(val),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

fn fiber_yield_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        args, pos_num, dst, ..
    } = *callsite;
    // `Fiber.yield` suspends this fiber: control returns to the resumer
    // and arbitrary code (including GCs) runs while this frame stays live
    // on the fiber's stack. Unlike a normal call, the inlined yield does
    // not otherwise spill register/literal-resident slots, so the
    // suspended frame would not be GC-complete and a collection in the
    // resumer could free a value the frame still holds (e.g. an
    // interpolation operand). Write the frame back (the standard GC
    // safepoint) before yielding so every live slot is materialised.
    // The poll precedes the yield, so if it finds the body evicted the
    // interpreter resumes at this very call and performs the yield.
    let pc = state.pc();
    let iseq: usize = ctx.iseq_id().into();
    state.exec_gc(ir, false, pc, pc);
    let using_fpr = state.get_using_fpr(ir);
    let error = ir.new_error(state);
    ir.fpr_save(using_fpr);
    if pos_num == 0 {
        ir.inline(move |r#gen, _, _, _| r#gen.emit_fiber_yield_value_nil());
    } else if pos_num == 1 {
        state.load(ir, args, GP::Rsi);
    } else {
        state.write_back_recv_and_callargs(ir, callsite);
        let args_off = jitgen::conv(args) as usize;
        ir.inline(move |r#gen, _, _, _| r#gen.emit_fiber_yield_value_array(args_off, pos_num));
    }
    ir.inline(move |r#gen, _, _, _| {
        let yield_fiber = r#gen.yield_fiber as *const () as u64;
        let no_parent = fiber_yield_no_parent as *const () as u64;
        let traced = fiber_yield_traced as *const () as u64;
        r#gen.emit_fiber_yield_call(yield_fiber, no_parent, traced, pc, iseq)
    });
    ir.fpr_restore(using_fpr);
    ir.handle_error(error);
    state.def_rax2acc(ir, dst);
    // The resumer ran arbitrary Ruby while this frame was suspended: a
    // method may have been redefined, a constant assigned, an ivar written
    // with a value a typed or folded load relied on. Nothing checked before
    // the yield still holds, as after any call (#2528).
    state.unset_class_version_guard();
    state.unset_const_version_guard();
    true
}

///
/// ### Fiber#resume
///
/// - resume(*arg = nil) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/resume.html]
#[monoruby_builtin]
fn resume(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let mut self_val = initialized_fiber(lfp.self_val())?;
    self_val.resume(vm, globals, rest)
}

///
/// ### Fiber#transfer
///
/// - transfer(*args) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/transfer.html]
#[monoruby_builtin]
fn transfer(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let mut self_val = initialized_fiber(lfp.self_val())?;
    let binding = rest.as_val();
    let args = binding.as_array();
    self_val.transfer(vm, globals, &args)
}

///
/// ### Fiber#alive?
///
/// - alive? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/alive=3f.html]
#[monoruby_builtin]
fn alive_p(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let fiber = initialized_fiber(lfp.self_val())?;
    // A thread's root fiber lives as long as the thread does — and a root
    // Fiber object is only obtainable from code running on that thread, so
    // it reads as alive.
    let alive = fiber.is_root() || !fiber.is_terminated();
    Ok(Value::bool(alive))
}

///
/// ### Fiber#__suspended_frames (monoruby intrinsic)
///
/// The frames of a fiber that is not running, as `Kernel.__caller_frames`
/// has them: `[yielded_in_line, rows]`. *yielded_in_line* says that the
/// fiber is in a `Fiber.yield` that compiled code ran with no frame, which
/// the rows then lack. nil for the current fiber.
///
#[monoruby_builtin]
fn suspended_frames(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut fiber = initialized_fiber(lfp.self_val())?;
    if fiber.executor_ptr() == (vm as *mut Executor) {
        return Ok(Value::nil());
    }
    // A root fiber's executor is its thread's, gone with the thread.
    let gone = fiber.is_root() && !crate::scheduler::is_thread_live(fiber.owner_thread());
    let (in_line, rows) = if gone || fiber.is_terminated() {
        (false, vec![])
    } else if let Some(cfp) = fiber.executor().try_cfp() {
        // SAFETY (of the walk): a fiber that is not the current one is
        // quiescent while this thread holds the GVL.
        let in_line = fiber.executor().is_yielding()
            && globals.store[cfp.lfp().func_id()].is_iseq().is_some();
        let pc = if in_line { fiber.executor().yield_pc() } else { 0 };
        (
            in_line,
            super::kernel::collect_frames(globals, cfp, 0, false, None, pc),
        )
    } else {
        (false, vec![])
    };
    let rows = Value::array_from_vec(rows);
    Ok(Value::array_from_vec(vec![Value::bool(in_line), rows]))
}

///
/// ### Fiber#kill
///
/// - kill -> self | false
///
/// Unwinds the fiber (running `ensure` clauses, skipping every `rescue`)
/// and terminates it. Killing a created fiber marks it dead without
/// running the body; killing an active ancestor is deferred until control
/// returns to it.
///
/// Answers the fiber, or `false` when it was killed before (CRuby's
/// `rb_fiber_m_kill` tests and sets `fiber->killed` first). A fiber that
/// already terminated is left as it is.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/kill.html]
#[monoruby_builtin]
fn kill(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let mut fiber = initialized_fiber(self_val)?;
    if fiber.is_root() {
        check_same_thread(vm, &fiber)?;
        return Err(MonorubyErr::fibererr(
            "attempt to kill the fiber of the main thread".to_string(),
        ));
    }
    if fiber.executor().is_killed() {
        return Ok(Value::bool(false));
    }
    // CRuby marks the fiber before anything else, so a kill refused below
    // as a call across threads stays pending: the fiber unwinds the next
    // time it is switched into (`Fiber::deliver_pending_kill`).
    fiber.executor_mut().set_killed();
    // A fiber that never started, or has finished, is only marked: no
    // switch happens, so neither needs to belong to this thread.
    if fiber.is_terminated() {
        return Ok(self_val);
    }
    if fiber.state() == FiberState::Created {
        // Never started: dead immediately, no body, no ensure.
        fiber.executor_mut().set_terminated();
        return Ok(self_val);
    }
    if fiber.executor_ptr() == (vm as *mut Executor) {
        // Kill myself: unwind in place; the pending resume/transfer on the
        // other side swallows the kill when this fiber's body terminates.
        return Err(MonorubyErr::new(MonorubyErrKind::FiberKill, "killed"));
    }
    if fiber.executor().resuming_fiber().is_some() {
        check_same_thread(vm, &fiber)?;
        // An active ancestor on the resume chain (CRuby): the kill unwinds
        // the *current* fiber immediately; the FiberKill propagates through
        // each intermediate fiber's pending `resume` up to the target,
        // whose own receiver — seeing the target's `killed` flag — swallows
        // it. Code after this call in the current fiber does not run.
        return Err(MonorubyErr::new(MonorubyErrKind::FiberKill, "killed"));
    }
    let resume_style = fiber.executor().is_yielding();
    fiber.check_injectable(vm, resume_style)?;
    // CRuby switches in with `fiber_raise(fiber, Qnil)`: the switch brings
    // nil.
    fiber.executor_mut().set_switch_value(Value::nil());
    let err = MonorubyErr::new(MonorubyErrKind::FiberKill, "killed");
    fiber.inject_error(vm, globals, err, resume_style)?;
    Ok(self_val)
}

///
/// ### Fiber#raise
///
/// - raise -> object
/// - raise(message, cause: $!) -> object
/// - raise(exception, message = nil, backtrace = nil, cause: $!) -> object
///
/// Delivers the exception at the fiber's suspension point; raising on the
/// current fiber (or an active ancestor) is equivalent to `Kernel#raise`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/raise.html]
#[monoruby_builtin]
fn fiber_raise(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
    #[kw(cause)] cause_kwarg: Option<Value>,
    #[kw_rest] kw_rest_: Option<Value>,
) -> Result<Value> {
    // Same keyword layout as Kernel#raise / Thread#raise: `cause:` at slot
    // 3, leftover keywords (kw_rest, slot 4) act as a trailing positional
    // Hash.
    let kw_rest = kw_rest_.filter(|v| v.try_hash_ty().is_some_and(|h| h.len() != 0));
    let mut args = vec![];
    if let Some(a0) = arg0 {
        args.push(a0);
        if let Some(a1) = arg1 {
            args.push(a1);
            if let Some(a2) = arg2 {
                args.push(a2);
            }
        }
    }
    if let Some(kw) = kw_rest {
        args.push(kw);
    }
    let mut fiber = initialized_fiber(lfp.self_val())?;
    let mut err = super::thread::build_async_error(vm, globals, &args, cause_kwarg)?;
    // The cause comes from the *calling* context: pin the caller's `$!`
    // (or its absence) so delivery in the target never picks up the
    // target's own `$!`.
    if cause_kwarg.is_none() && err.explicit_cause.is_none() {
        let errinfo = vm.current_exception();
        let cause = if errinfo.is_exception().is_some()
            && err.original.map(|o| o.id()) != Some(errinfo.id())
        {
            errinfo
        } else {
            Value::nil()
        };
        err.explicit_cause = Some(cause);
    }
    if fiber.executor_ptr() == (vm as *mut Executor) {
        // Raising on the current fiber is Kernel#raise.
        return Err(err);
    }
    match fiber.state() {
        FiberState::Created => Err(MonorubyErr::fibererr(
            "cannot raise exception on unborn fiber".to_string(),
        )),
        FiberState::Terminated => Err(MonorubyErr::fibererr(
            "attempt to resume a terminated fiber".to_string(),
        )),
        FiberState::Suspended => {
            if fiber.executor().resuming_fiber().is_some() {
                // An active ancestor waiting inside `resume`: equivalent to
                // Kernel#raise here — the unwind naturally reaches it
                // through the resume chain.
                check_same_thread(vm, &fiber)?;
                return Err(err);
            }
            let resume_style = fiber.executor().is_yielding();
            fiber.check_injectable(vm, resume_style)?;
            if fiber.executor().is_killed() {
                // A pending kill wins over the raise (see
                // `Fiber::deliver_pending_kill`), and CRuby's `fiber_raise`
                // then answers the exception it was handed, which the
                // switch left as the fiber's transfer value.
                vm.set_error(err);
                let exc = vm.take_ex_obj(globals);
                return vm.with_temp_scope(|vm| {
                    vm.temp_push(exc);
                    fiber.deliver_pending_kill(vm, globals, resume_style, exc)?;
                    Ok(exc)
                });
            }
            fiber.inject_error(vm, globals, err, resume_style)
        }
    }
}

///
/// ### Fiber#blocking?
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/blocking=3f.html]
#[monoruby_builtin]
fn blocking_p(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let fiber = initialized_fiber(lfp.self_val())?;
    Ok(Value::bool(fiber.executor().is_fiber_blocking()))
}

///
/// ### Fiber.blocking?
///
/// Returns `1` when the current fiber is blocking, `false` otherwise.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/blocking=3f.html]
#[monoruby_builtin]
fn class_blocking_p(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(if vm.is_fiber_blocking() {
        Value::integer(1)
    } else {
        Value::bool(false)
    })
}

///
/// ### Fiber.blocking
///
/// Runs the block with the current fiber temporarily blocking, passing the
/// current fiber to it.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/blocking.html]
#[monoruby_builtin]
fn class_blocking(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let cur = current_fiber_obj(vm, globals)?;
    let old = vm.is_fiber_blocking();
    vm.set_fiber_blocking(true);
    let res = vm.invoke_block_once(globals, bh, &[cur]);
    vm.set_fiber_blocking(old);
    res
}

///
/// ### Fiber.scheduler
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/scheduler.html]
#[monoruby_builtin]
fn scheduler_get(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(thread_fiber_scheduler(vm).unwrap_or_default())
}

///
/// ### Fiber.current_scheduler
///
/// The scheduler, when the current fiber is non-blocking; nil otherwise.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/current_scheduler.html]
#[monoruby_builtin]
fn current_scheduler(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(if vm.is_fiber_blocking() {
        Value::nil()
    } else {
        thread_fiber_scheduler(vm).unwrap_or_default()
    })
}

///
/// ### Fiber.set_scheduler
///
/// Validates the scheduler interface (`#block`, `#unblock`,
/// `#kernel_sleep`, `#io_wait`; a missing `#fiber_interrupt` is only
/// warned about) and installs it as the current thread's; `nil` clears.
/// The scheduler it replaces is closed first ([`close_scheduler`]), so that
/// it runs to completion before another one takes over; when that close
/// raises, no scheduler is left installed and the new one is not set
/// (CRuby's `rb_fiber_scheduler_set`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/set_scheduler.html]
#[monoruby_builtin]
fn set_scheduler(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    scheduler: Value,
) -> Result<Value> {
    if !scheduler.is_nil() {
        for method in ["block", "unblock", "kernel_sleep", "io_wait"] {
            if globals
                .check_method(scheduler, IdentId::get_id(method))
                .is_none()
            {
                return Err(MonorubyErr::argumenterr(format!(
                    "Scheduler must implement #{method}"
                )));
            }
        }
        if globals
            .check_method(scheduler, IdentId::get_id("fiber_interrupt"))
            .is_none()
            && Executor::warnings_enabled(globals)
        {
            vm.ruby_warn_caller(
                globals,
                "warning: Scheduler should implement #fiber_interrupt",
            )?;
        }
    }
    close_scheduler(vm, globals)?;
    let mut thread = crate::scheduler::current_thread(vm);
    thread.fiber_scheduler = (!scheduler.is_nil()).then_some(scheduler);
    if thread.fiber_scheduler.is_some() {
        SCHEDULER_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    }
    Ok(scheduler)
}

/// Whether any thread of the process has ever been given a fiber
/// scheduler. Every read and write asks for the current one
/// ([`thread_fiber_scheduler`]); a program that never installs one
/// answers with this byte instead of a look at the thread.
static SCHEDULER_SEEN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// The current thread's fiber scheduler (`Fiber.scheduler`; CRuby keeps
/// it on the thread, `rb_thread_t::scheduler`).
#[inline]
pub(crate) fn thread_fiber_scheduler(vm: &mut Executor) -> Option<Value> {
    if !SCHEDULER_SEEN.load(std::sync::atomic::Ordering::Relaxed) {
        return None;
    }
    crate::scheduler::current_thread(vm).fiber_scheduler
}

///
/// Close the current thread's fiber scheduler, if it has one, and uninstall
/// it: its `#scheduler_close` is called when it has one, else its
/// `#close` (CRuby's `rb_fiber_scheduler_close`: a legacy scheduler's
/// `close` calls `Fiber.set_scheduler(nil)` itself, and that nested call
/// must reach `scheduler_close` rather than `close` again). The scheduler
/// stays installed during the call and is uninstalled after it, whether
/// or not it raised.
///
/// Run when a scheduler is replaced, when a thread's body has ended
/// (`scheduler::thread_body_exit`) and at process exit, before the
/// `at_exit` handlers ([`Executor::run_at_exit_handlers`]).
pub(crate) fn close_scheduler(vm: &mut Executor, globals: &mut Globals) -> Result<()> {
    let mut thread = crate::scheduler::current_thread(vm);
    let Some(scheduler) = thread.fiber_scheduler else {
        return Ok(());
    };
    // The thread (rooted by the thread registry) keeps the scheduler
    // rooted across the call; it is cleared only once the call is over.
    let res = match crate::value::coerce::check_funcall(
        vm,
        globals,
        scheduler,
        IdentId::get_id("scheduler_close"),
    ) {
        Ok(Some(_)) => Ok(()),
        Ok(None) => {
            crate::value::coerce::check_funcall(vm, globals, scheduler, IdentId::get_id("close"))
                .map(|_| ())
        }
        Err(err) => Err(err),
    };
    thread.fiber_scheduler = None;
    res
}

///
/// ### Fiber.schedule
///
/// - schedule(*args) { ... } -> Fiber
///
/// Hands the arguments and the block to the scheduler's `#fiber` hook,
/// which is what decides how — and on which fiber — the block runs, and
/// answers whatever that hook does. There is no default: without a
/// scheduler there is nothing to schedule on, and CRuby raises rather
/// than falling back to running the block inline.
///
/// The scheduler is the *thread's* (`Fiber.scheduler`), not the current
/// fiber's (`Fiber.current_scheduler`) — so this works from a blocking
/// fiber as well, where the latter answers nil.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/schedule.html]
#[monoruby_builtin]
fn schedule(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let Some(scheduler) = thread_fiber_scheduler(vm) else {
        return Err(MonorubyErr::runtimeerr("No scheduler is available!"));
    };
    let args = rest.to_vec();
    let kw = kw_rest
        .filter(|v| v.try_hash_ty().is_some_and(|h| h.len() != 0))
        .map(Hashmap::new);
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("fiber"),
        scheduler,
        &args,
        lfp.block(),
        kw,
    )
}

///
/// ### Fiber.[]
///
/// Reads `key` from the current fiber's storage.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/=5b=5d.html]
#[monoruby_builtin]
fn class_storage_get(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let key = storage_key(vm, globals, arg0)?;
    let cur = current_fiber_obj(vm, globals)?;
    let Some(storage) = globals
        .store
        .get_ivar(cur, storage_ivar_id())
        .filter(|v| !v.is_nil())
    else {
        return Ok(Value::nil());
    };
    let h = storage.try_hash_ty().unwrap();
    Ok(h.get(key, vm, globals)?.unwrap_or_default())
}

///
/// ### Fiber.[]=
///
/// Writes `key` into the current fiber's storage, materializing it on
/// first write; assigning `nil` deletes the key.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/=5b=5d=3d.html]
#[monoruby_builtin]
fn class_storage_set(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    val: Value,
) -> Result<Value> {
    let key = storage_key(vm, globals, arg0)?;
    let cur = current_fiber_obj(vm, globals)?;
    let storage = match globals
        .store
        .get_ivar(cur, storage_ivar_id())
        .filter(|v| !v.is_nil())
    {
        Some(s) => s,
        None => {
            let s = Value::hash(RubyMap::default());
            globals.store.set_ivar(cur, storage_ivar_id(), s)?;
            s
        }
    };
    let mut h = storage.try_hash_ty().unwrap();
    if val.is_nil() {
        h.remove(key, vm, globals)?;
    } else {
        h.insert(key, val, vm, globals)?;
    }
    Ok(val)
}

///
/// ### Fiber#storage
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/storage.html]
#[monoruby_builtin]
fn storage_get(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    initialized_fiber(lfp.self_val())?;
    let cur = current_fiber_obj(vm, globals)?;
    if cur.id() != lfp.self_val().id() {
        return Err(MonorubyErr::argumenterr(
            "Fiber storage can only be accessed from the Fiber it belongs to",
        ));
    }
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), storage_ivar_id())
        .unwrap_or_default())
}

///
/// ### Fiber#storage=
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/storage=3d.html]
#[monoruby_builtin]
fn storage_set(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    hash: Value,
) -> Result<Value> {
    initialized_fiber(lfp.self_val())?;
    if hash.is_nil() {
        globals
            .store
            .set_ivar(lfp.self_val(), storage_ivar_id(), Value::nil())?;
        return Ok(Value::nil());
    }
    validate_storage(globals, hash)?;
    globals
        .store
        .set_ivar(lfp.self_val(), storage_ivar_id(), hash)?;
    Ok(hash)
}

///
/// ### Fiber#inspect
///
/// `#<Fiber:0x.... FILE:LINE (status)>`, FILE as `__FILE__` has it and the
/// class's own name for a subclass; the root fiber has no location. The
/// status of a fiber waiting for one it resumed ends in ` by resuming`.
///
#[monoruby_builtin]
fn inspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let obj = lfp.self_val();
    let fiber = initialized_fiber(obj)?;
    let state = if fiber.executor() as *const Executor == vm as *const Executor {
        "resumed"
    } else {
        match fiber.state() {
            FiberState::Created => "created",
            FiberState::Suspended => "suspended",
            FiberState::Terminated => "terminated",
        }
    };
    let by_resuming = if fiber.executor().resuming_fiber().is_some() {
        " by resuming"
    } else {
        ""
    };
    let info = format!(" ({state}{by_resuming})");
    if let Some(proc) = fiber.body() {
        return Ok(proc::block_to_s(globals, obj, proc, &info));
    }
    let class_name = globals
        .store
        .get_class_name(obj.real_class(&globals.store).id());
    Ok(Value::string_sprintf(format!(
        "#<{class_name}:0x{:016x}{info}>",
        obj.id()
    )))
}

#[cfg(test)]
mod tests;
