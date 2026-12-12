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
        builtin("new", fiber_new, 0)
            .max(1)
            .class_method()
            .effect(Effect::CAPTURE),
    );
    globals.define_builtin(
        FIBER_CLASS,
        builtin("yield", fiber_yield, 0)
            .rest()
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
    globals.define_builtin_class_func(FIBER_CLASS, "set_scheduler", set_scheduler, 1);
    globals.define_builtin(
        FIBER_CLASS,
        builtin("schedule", schedule, 0)
            .rest()
            .kw_rest()
            .class_method(),
    );
    globals.define_builtin_class_func(FIBER_CLASS, "[]", class_storage_get, 1);
    globals.define_builtin_class_func(FIBER_CLASS, "[]=", class_storage_set, 2);
    globals.define_builtin(FIBER_CLASS, builtin("resume", resume, 0).rest());
    globals.define_builtin(FIBER_CLASS, builtin("transfer", transfer, 0).rest());
    globals.define_builtin_func(FIBER_CLASS, "alive?", alive_p, 0);
    globals.define_builtin_func(FIBER_CLASS, "kill", kill, 0);
    globals.define_builtin(
        FIBER_CLASS,
        builtin("raise", fiber_raise, 0)
            .max(3)
            .kw(&["cause"])
            .kw_rest(),
    );
    globals.define_builtin_func(FIBER_CLASS, "blocking?", blocking_p, 0);
    globals.define_builtin_func(FIBER_CLASS, "storage", storage_get, 0);
    globals.define_builtin_func(FIBER_CLASS, "storage=", storage_set, 1);
    globals.define_builtin_func(FIBER_CLASS, "to_s", inspect, 0);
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
        return Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into Hash",
            hash.builtin_class_name(&globals.store)
        )));
    };
    if hash.is_frozen() {
        return Err(MonorubyErr::frozenerr("can't modify frozen Hash"));
    }
    for k in h.keys() {
        if k.try_symbol().is_none() {
            return Err(MonorubyErr::typeerr(format!(
                "wrong argument type {} (expected Symbol)",
                k.builtin_class_name(&globals.store)
            )));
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
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/s/new.html]
#[monoruby_builtin]
fn fiber_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::argumenterr(
            "tried to create a Fiber without a block",
        ));
    };
    // Keywords (`blocking:`, `storage:`) arrive as a trailing hash.
    let mut blocking = false;
    let mut storage_kw: Option<Value> = None;
    if let Some(arg) = lfp.try_arg(0)
        && let Some(h) = arg.try_hash_ty()
    {
        if let Some(v) = h.get(Value::symbol(IdentId::get_id("blocking")), vm, globals)? {
            blocking = v.as_bool();
        }
        if let Some(v) = h.get(Value::symbol(IdentId::get_id("storage")), vm, globals)? {
            storage_kw = Some(v);
        }
    }
    let storage = match storage_kw {
        // `storage: nil` — start empty, lazily materialized; no inheritance.
        Some(v) if v.is_nil() => None,
        Some(v) => {
            validate_storage(globals, v)?;
            Some(v.dup())
        }
        // Default: inherit a copy of the creating fiber's storage.
        None => current_fiber_storage(vm, globals)?,
    };
    let proc = vm.generate_proc(globals, bh, pc)?;
    let owner = crate::scheduler::current_thread(vm).id();
    let thread_root = Some(vm.thread_root_or_self());
    let mut inner = FiberInner::new(proc, owner, thread_root);
    inner.executor_mut().set_fiber_blocking(blocking);
    // A fiber made by a TracePoint hook raises no event, ever: CRuby
    // copies the execution context it is made in, "inside a hook"
    // included. That is also what keeps a `:fiber_switch` hook that
    // runs a fiber from calling itself without end.
    inner.executor_mut().trace_active = vm.trace_active;
    let class_id = lfp.self_val().as_class_id();
    let obj = Value::new_fiber_with_class(inner, class_id);
    if let Some(st) = storage {
        globals.store.set_ivar(obj, storage_ivar_id(), st)?;
    }
    Ok(obj)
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
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if vm.parent_fiber().is_none() {
        return Err(MonorubyErr::fibererr(
            "attempt to yield on a not resumed fiber".to_string(),
        ));
    }
    let len = lfp.arg(0).as_array().len();
    let val = if len == 0 {
        Value::nil()
    } else if len == 1 {
        lfp.arg(0).as_array()[0]
    } else {
        lfp.arg(0)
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
    state.exec_gc(ir, false, pc);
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
    true
}

///
/// ### Fiber#resume
///
/// - resume(*arg = nil) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/resume.html]
#[monoruby_builtin]
fn resume(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut self_val = initialized_fiber(lfp.self_val())?;
    self_val.resume(vm, globals, lfp)
}

///
/// ### Fiber#transfer
///
/// - transfer(*args) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiber/i/transfer.html]
#[monoruby_builtin]
fn transfer(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut self_val = initialized_fiber(lfp.self_val())?;
    let binding = lfp.arg(0);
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
fn fiber_raise(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Same keyword layout as Kernel#raise / Thread#raise: `cause:` at slot
    // 3, leftover keywords (kw_rest, slot 4) act as a trailing positional
    // Hash.
    let cause_kwarg = lfp.try_arg(3);
    let kw_rest = lfp
        .try_arg(4)
        .filter(|v| v.try_hash_ty().is_some_and(|h| h.len() != 0));
    let mut args = vec![];
    if let Some(a0) = lfp.try_arg(0) {
        args.push(a0);
        if let Some(a1) = lfp.try_arg(1) {
            args.push(a1);
            if let Some(a2) = lfp.try_arg(2) {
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
        let errinfo = vm.errinfo();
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
fn set_scheduler(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let scheduler = lfp.arg(0);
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
    Ok(scheduler)
}

/// The current thread's fiber scheduler (`Fiber.scheduler`; CRuby keeps
/// it on the thread, `rb_thread_t::scheduler`).
pub(crate) fn thread_fiber_scheduler(vm: &mut Executor) -> Option<Value> {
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
fn schedule(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let Some(scheduler) = thread_fiber_scheduler(vm) else {
        return Err(MonorubyErr::runtimeerr("No scheduler is available!"));
    };
    let args = lfp.arg(0).as_array().to_vec();
    let kw = lfp
        .try_arg(1)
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
fn class_storage_get(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let key = storage_key(vm, globals, lfp.arg(0))?;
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
fn class_storage_set(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let key = storage_key(vm, globals, lfp.arg(0))?;
    let val = lfp.arg(1);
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
fn storage_set(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    initialized_fiber(lfp.self_val())?;
    let hash = lfp.arg(0);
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
/// `#<Fiber:0x.... file:line (status)>`; the root fiber has no location.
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
    let loc = fiber
        .func_id()
        .and_then(|fid| globals.store[fid].is_iseq())
        .map(|iseq| globals.store[iseq].get_location());
    let s = match loc {
        Some(loc) => format!("#<Fiber:0x{:016x} {} ({})>", obj.id(), loc, state),
        None => format!("#<Fiber:0x{:016x} ({})>", obj.id(), state),
    };
    Ok(Value::string_sprintf(s))
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn fiber_svar_scope() {
        // A `Fiber.new` body owns its `$~` / `$1`, like a thread body:
        // nothing leaks in on entry, nothing leaks back on yield.
        run_test(
            r#"
            "foo" =~ /(o+)/
            r = []
            f = Fiber.new do
              r << ["initial", $1]
              "zzz" =~ /(z+)/
              r << ["after-match", $1]
              Fiber.yield
            end
            f.resume
            r << ["creator-after-resume", $1]
            r
            "#,
        );
        // Enumerator external iteration must NOT isolate: CRuby drives
        // it with a C-function fiber (root_lep = NULL), so a match
        // inside the block *is* visible to the caller after `next`.
        run_test(
            r#"
            "foo" =~ /(o+)/
            e = Enumerator.new { |y| "bb" =~ /(b+)/; y << 1; "cc" =~ /(c+)/; y << 2 }
            a = (e.next; $1)
            b = (e.next; $1)
            [a, b]
            "#,
        );
        // ... and neither does the plain block form (no fiber at all).
        run_test(
            r#"
            "foo" =~ /(o+)/
            Enumerator.new { |y| "dd" =~ /(d+)/; y << 1 }.each { }
            $1
            "#,
        );
    }

    #[test]
    fn fiber_yield_multi_arg() {
        // `Fiber.yield(a, b, ...)` with >=2 args exercises the inlined
        // `emit_fiber_yield_value_array` (builds the yielded array from the
        // arg slots). Warm the fiber body so the yield JIT-compiles; the >=2
        // arg array-build path (aarch64 addresses the arg slots through a
        // scratch register for any frame offset) must match CRuby.
        run_test(
            r#"
            def run
              out = []
              50.times do |k|
                f = Fiber.new do
                  a = Fiber.yield(k, k + 1)
                  b = Fiber.yield(k + 2, k + 3, k + 4)
                  [a, b]
                end
                out << f.resume
                out << f.resume(100)
                out << f.resume(200)
              end
              out
            end
            run
            "#,
        );
    }

    #[test]
    fn fiber_error() {
        run_test_error("Fiber.yield");
        run_test_error(
            r#"
            f = Fiber.new do
            end
            f.resume
            f.resume
        "#,
        );
    }

    #[test]
    fn fiber_resume_self_or_ancestor() {
        // Resuming the currently-running fiber, or a still-active
        // ancestor on the resume chain, must raise `FiberError` (was
        // SIGSEGV from native-stack switching into a live frame).
        // CRuby:
        //   self-resume      ⇒ "attempt to resume the current fiber"
        //   ancestor-resume  ⇒ "attempt to resume a resumed fiber (double resume)"
        run_test_error(
            r#"
            f = nil
            f = Fiber.new { f.resume }
            f.resume
        "#,
        );
        run_test_error(
            r#"
            outer = nil
            inner = nil
            outer = Fiber.new {
              inner = Fiber.new { outer.resume }
              inner.resume
            }
            outer.resume
        "#,
        );
    }

    #[test]
    fn fiber() {
        run_test(
            r##"
            answer = []
            f = Fiber.new do
                outer = 42
                answer << "invoked #{outer}"
                30.times {|i|
                    answer << "yield = #{Fiber.yield}"
                    answer << "yield = #{Fiber.yield i}"
                    answer << "yield = #{Fiber.yield i, i+1, i+2}"
                }
                "terminated #{outer}"
            end
            31.times do |i|
              answer << "resume = #{f.resume i}"
            end
            answer
        "##,
        );
    }

    #[test]
    fn fiber_closure() {
        run_test_with_prelude(
            r#"
            create_fiber.resume
        "#,
            r#"
            def create_fiber
              a = 100
              Fiber.new do
                Fiber.yield a
              end
            end
        "#,
        )
    }

    #[test]
    fn fib() {
        run_test(
            r##"
            fib = Fiber.new do
                a = b = 1
                loop do
                    Fiber.yield a
                    a, b = a + b, a
                end
            end

            30.times do fib.resume end
            fib.resume
        "##,
        );
    }

    #[test]
    fn fiber_current() {
        run_test("Fiber.current.is_a?(Fiber)");
        // Root identity is stable, and a fiber sees itself.
        run_test(
            r##"
            root = Fiber.current
            inner = nil
            f = Fiber.new { inner = Fiber.current }
            f.resume
            [root.equal?(Fiber.current), inner.equal?(f), root.equal?(f)]
            "##,
        );
    }

    #[test]
    fn fiber_transfer_basic() {
        // Termination of a transferred fiber returns to the deepest
        // resuming fiber (fiber2 here), not to the transferrer chain root.
        run_test(
            r##"
            fiber1 = Fiber.new { :fiber1 }
            fiber2 = Fiber.new { fiber1.transfer; :fiber2 }
            fiber2.resume
            "##,
        );
        // Root-transfer round trip: control comes back to the root fiber
        // with the transferred fiber's terminal value.
        run_test(
            r##"
            f1 = Fiber.new { :fiber_1 }
            f2 = Fiber.new { f1.transfer; :fiber_2 }
            a = f2.transfer
            b = f2.transfer
            [a, b]
            "##,
        );
        // Self-transfer is a no-op continuing in place.
        run_test(
            r##"
            states = []
            fiber = Fiber.new { states << :start; fiber.transfer; states << :end }
            fiber.transfer
            states
            "##,
        );
    }

    #[test]
    fn fiber_transfer_errors() {
        // Transfer to a fiber suspended in Fiber.yield.
        run_test_error(
            r##"
            fiber2 = Fiber.new { Fiber.yield }
            fiber2.resume
            fiber2.transfer
            "##,
        );
        // Yield inside a transferred fiber has no resumer.
        run_test_error(
            r##"
            f = Fiber.new { Fiber.yield }
            f.transfer
            "##,
        );
        // Dead fiber.
        run_test_error(
            r##"
            f = Fiber.new { }
            f.transfer
            f.transfer
            "##,
        );
        // A fiber parked in a transfer cannot be resumed.
        run_test_error(
            r##"
            root = Fiber.current
            f = Fiber.new { root.transfer }
            f.transfer
            f.resume
            "##,
        );
    }

    #[test]
    fn fiber_transfer_mixed_with_yield() {
        // Fiber#resume driving a fiber that first transfers elsewhere and
        // then yields (ruby/spec "can work with Fiber#transfer").
        run_test(
            r##"
            fiber1 = Fiber.new { true }
            fiber2 = Fiber.new { fiber1.transfer; Fiber.yield 10; Fiber.yield 20 }
            a = fiber2.resume
            b = fiber2.resume
            [a, b]
            "##,
        );
        // Transferred away and back before its first `Fiber.yield`: the
        // fiber is yielding, so it can be resumed again.
        run_test_once(
            r##"
            other = nil
            fiber = Fiber.new do
              other.transfer
              Fiber.yield :yielded
              :done
            end
            other = Fiber.new { fiber.transfer }
            [fiber.resume, fiber.resume]
            "##,
        );
    }

    #[test]
    fn fiber_alive_and_kill() {
        run_test(
            r##"
            res = []
            f = Fiber.new { Fiber.yield }
            res << f.alive?
            f.resume
            res << f.alive?
            f.kill
            res << f.alive?
            g = Fiber.new { }
            g.kill
            res << g.alive?
            res
            "##,
        );
        // ensure runs on kill; rescue does not.
        run_test(
            r##"
            ensured = false
            rescued = false
            f = Fiber.new do
              begin
                while true; Fiber.yield; end
              rescue Exception
                rescued = true
              ensure
                ensured = true
              end
            end
            f.resume
            f.kill
            [ensured, rescued, f.alive?]
            "##,
        );
        // kill myself terminates the fiber without raising at the resumer.
        run_test(
            r##"
            f = nil
            f = Fiber.new { Fiber.current.kill; :unreachable }
            v = f.resume
            [v, f.alive?]
            "##,
        );
        // killing an active ancestor is deferred until control returns.
        run_test(
            r##"
            log = []
            parent = nil
            parent = Fiber.new do
              child = Fiber.new do
                parent.kill
                log << parent.alive?
              end
              child.resume
              log << :not_reached
            end
            parent.resume
            log << parent.alive?
            log
            "##,
        );
    }

    #[test]
    fn fiber_raise() {
        // Deliver at the yield point; unhandled -> propagates to the
        // raiser; the fiber dies.
        run_test(
            r##"
            f = Fiber.new { Fiber.yield :first; :second }
            f.resume
            begin
              f.raise "boom"
            rescue => e
              [e.class.to_s, e.message, f.alive?]
            end
            "##,
        );
        // Rescued inside the fiber: raise returns the next yielded value.
        run_test(
            r##"
            f = Fiber.new do
              begin
                Fiber.yield :a
              rescue => e
                Fiber.yield [:rescued, e.message]
              end
            end
            f.resume
            f.raise("caught")
            "##,
        );
        run_test_error("Fiber.new { true }.raise");
        // raise on itself is Kernel#raise.
        run_test(
            r##"
            begin
              Fiber.current.raise "self"
            rescue => e
              e.message
            end
            "##,
        );
    }

    #[test]
    fn fiber_inspect_states() {
        run_test(
            r##"
            created = Fiber.new {}
            res = [created.inspect =~ /\A#<Fiber:0x\h+ .+ \(created\)>\z/ ? true : false]
            resumed = Fiber.new { Fiber.current.inspect }
            res << (resumed.resume =~ /\(resumed\)>\z/ ? true : false)
            suspended = Fiber.new { Fiber.yield }
            suspended.resume
            res << (suspended.inspect =~ /\(suspended\)>\z/ ? true : false)
            done = Fiber.new {}
            done.resume
            res << (done.inspect =~ /\(terminated\)>\z/ ? true : false)
            res << (Fiber.current.inspect =~ /\A#<Fiber:0x\h+ \(resumed\)>\z/ ? true : false)
            res
            "##,
        );
    }

    /// Fiber-local storage: class-method sugar, `storage:` keyword,
    /// inheritance, and validation.
    #[test]
    fn fiber_storage() {
        run_test(
            r##"
            Fiber[:a] = 1
            Fiber[:b] = "x"
            [Fiber.current.storage, Fiber[:a], Fiber[:missing]]
            "##,
        );
        // String keys convert to Symbols (Ruby 3.4).
        run_test(
            r##"
            Fiber["skey"] = 7
            Fiber[:skey]
            "##,
        );
        run_test_error(r##"Fiber[Object.new]"##);
        run_test(
            r##"
            f = Fiber.new(storage: {life: 42}) { Fiber.current.storage }
            f.resume
            "##,
        );
        // Default storage inherits a copy from the creating fiber.
        run_test(
            r##"
            f = Fiber.new(storage: {life: 42}) do
              inner = Fiber.new { Fiber[:life] = 43; Fiber[:life] }.resume
              [inner, Fiber[:life]]
            end
            f.resume
            "##,
        );
        // nil value deletes the key; storage: nil starts fresh.
        run_test(
            r##"
            f = Fiber.new(storage: {life: 42}) { Fiber[:life] = nil; Fiber.current.storage }
            g = Fiber.new(storage: nil) { Fiber[:x] = 10; Fiber.current.storage }
            [f.resume, g.resume]
            "##,
        );
        run_test_error(r##"Fiber.new(storage: 42) {}"##);
        run_test_error(r##"Fiber.new(storage: {life: 43}.freeze) {}"##);
        run_test_error(r##"Fiber.new(storage: {Object.new => 44}) {}"##);
        // Cross-fiber storage read is rejected.
        run_test_error(
            r##"
            f = Fiber.new(storage: {life: 42}) { nil }
            f.storage
            "##,
        );
        run_test_error(r##"Fiber.current.storage = 1"##);
        run_test(
            r##"
            f = Fiber.current
            f.storage = {c: 3}
            r = f.storage
            f.storage = nil
            [r, f.storage]
            "##,
        );
        // Thread.new inherits the spawning fiber's storage.
        run_test(
            r##"
            fiber = Fiber.new(storage: {life: 42}) do
              Thread.new { Fiber.current.storage }.value
            end
            fiber.resume
            "##,
        );
    }

    /// Per-fiber blocking flags: `Fiber.new` defaults to non-blocking,
    /// roots are blocking, and `Fiber.blocking` temporarily flips it.
    #[test]
    fn fiber_blocking() {
        run_test_once(
            r##"
            res = []
            res << Fiber.scheduler
            res << Fiber.set_scheduler(nil)
            res << Fiber.scheduler
            res << Fiber.current_scheduler
            res << Fiber.blocking?
            res << Fiber.current.blocking?
            res << Fiber.new { Fiber.blocking? }.resume
            res << Fiber.new { Fiber.current.blocking? }.resume
            res << Fiber.new(blocking: true) { Fiber.blocking? }.resume
            res << Fiber.new(blocking: false) do
              Fiber.blocking { |f| f.blocking? ? :blocking : :non_blocking }
            end.resume
            res
            "##,
        );
    }

    /// `Fiber.set_scheduler` closes the scheduler it replaces —
    /// `scheduler_close` in preference to `close` — even when the new one
    /// is the same object or nil; a close that raises leaves no scheduler
    /// installed. (The exit-time close is in tests/fiber_scheduler_close.rs.)
    #[test]
    fn fiber_scheduler_replaced_is_closed() {
        run_test_once(
            r##"
            $log = []
            def mk(name, sclose: false)
              s = Object.new
              [:block, :unblock, :kernel_sleep, :io_wait, :fiber_interrupt].each { |m| s.define_singleton_method(m) {} }
              s.define_singleton_method(:close) { $log << [:close, name, Fiber.scheduler.equal?(self)] }
              s.define_singleton_method(:scheduler_close) { $log << [:scheduler_close, name] } if sclose
              s
            end
            a = mk(:a)
            b = mk(:b, sclose: true)
            $log << Fiber.set_scheduler(a).equal?(a)
            $log << Fiber.set_scheduler(b).equal?(b)
            $log << Fiber.set_scheduler(b).equal?(b)
            $log << Fiber.set_scheduler(nil)
            $log << Fiber.set_scheduler(nil)
            e = mk(:e)
            e.define_singleton_method(:close) { raise "boom" }
            Fiber.set_scheduler(e)
            $log << (Fiber.set_scheduler(a) rescue $!.message)
            $log << Fiber.scheduler
            # A legacy scheduler's close calls set_scheduler(nil) itself,
            # which reaches its scheduler_close.
            l = mk(:l, sclose: true)
            l.define_singleton_method(:close) { $log << :legacy_close; Fiber.set_scheduler(nil) }
            Fiber.set_scheduler(l)
            l.close
            $log << Fiber.scheduler
            $log
            "##,
        );
    }

    /// The scheduler belongs to the thread that set it: a new thread
    /// starts without one, and a thread's scheduler is closed when its
    /// body ends — an exception from that close becomes the thread's.
    #[test]
    fn fiber_scheduler_per_thread() {
        run_test_once(
            r##"
            $log = []
            def mk(name)
              s = Object.new
              [:block, :unblock, :kernel_sleep, :io_wait, :fiber_interrupt].each { |m| s.define_singleton_method(m) {} }
              s.define_singleton_method(:close) { $log << [:close, name, Thread.current == Thread.main] }
              s
            end
            main = mk(:main)
            Fiber.set_scheduler(main)
            $log << Thread.new { Fiber.scheduler }.value
            $log << Thread.new { Fiber.set_scheduler(mk(:t1)); Fiber.scheduler.nil? }.value
            $log << Fiber.scheduler.equal?(main)
            t = Thread.new do
              Thread.current.report_on_exception = false
              s = mk(:t2)
              s.define_singleton_method(:close) { raise "close boom" }
              Fiber.set_scheduler(s)
              :value
            end
            $log << (t.value rescue $!.message)
            t = Thread.new do
              Thread.current.report_on_exception = false
              Fiber.set_scheduler(mk(:t3))
              raise "body"
            end
            $log << (t.value rescue $!.message)
            t = Thread.new do
              Fiber.set_scheduler(mk(:t4))
              sleep
            end
            Thread.pass until t.status == "sleep"
            t.kill
            t.join
            Fiber.set_scheduler(nil)
            $log
            "##,
        );
    }

    #[test]
    fn fiber_scheduler_validation() {
        run_test_once(
            r##"
            required = [:block, :unblock, :kernel_sleep, :io_wait]
            res = []
            required.each do |missing|
              s = Object.new
              (required - [missing]).each { |m| s.define_singleton_method(m) {} }
              begin
                Fiber.set_scheduler(s)
                res << :accepted
              rescue ArgumentError => e
                res << e.message
              end
            end
            good = Object.new
            required.each { |m| good.define_singleton_method(m) {} }
            Fiber.set_scheduler(good)
            res << (Fiber.scheduler == good)
            Fiber.set_scheduler(nil)
            res << Fiber.scheduler
            res
            "##,
        );
    }

    /// Explicit Fiber API calls from a foreign thread are rejected, and the
    /// fiber stays usable from its owning thread afterwards.
    #[test]
    fn fiber_cross_thread_calls() {
        run_test(
            r##"
            res = []
            f1 = Fiber.new { :r }
            f2 = Fiber.new { :t }
            f3 = Fiber.new { Fiber.yield }
            f3.resume
            f4 = Fiber.new { Fiber.yield }
            f4.resume
            Thread.new do
              [-> { f1.resume }, -> { f2.transfer }, -> { f3.raise "x" }, -> { f4.kill }].each do |op|
                begin
                  op.call
                  res << :no_raise
                rescue FiberError => e
                  res << e.message
                end
              end
            end.join
            res << f1.resume
            res
            "##,
        );
    }

    /// The thread check comes after the resume / transfer preconditions,
    /// as in CRuby's `fiber_switch`: a dead or running fiber reports that
    /// first, even from another thread.
    #[test]
    fn fiber_cross_thread_check_order() {
        run_test_once(
            r##"
            res = []
            d = Fiber.new { }
            d.resume
            c = Fiber.new { }
            y = Fiber.new { Fiber.yield }
            y.resume
            Thread.new do
              [-> { d.resume }, -> { d.transfer }, -> { d.raise "x" }, -> { c.raise "x" },
               -> { y.transfer }].each do |op|
                op.call
                res << :no_raise
              rescue FiberError => e
                res << e.message
              end
            end.join
            q = Thread::Queue.new
            r = Thread::Queue.new
            h = nil
            t = Thread.new do
              h = Fiber.new { q << 1; r.pop }
              h.resume
            end
            q.pop
            [-> { h.resume }, -> { h.raise "x" }, -> { h.transfer }].each do |op|
              op.call
              res << :no_raise
            rescue FiberError => e
              res << e.message
            end
            r << 1
            t.join
            res
            "##,
        );
    }

    /// A kill refused as a call across threads stays pending (CRuby sets
    /// `fiber->killed` first): a second kill answers false, and the next
    /// switch into the fiber — resume, transfer, raise — unwinds it from
    /// its suspension point instead. So does a switch back into a fiber
    /// whose kill is unwinding it, from inside its `ensure`.
    #[test]
    fn fiber_pending_kill() {
        run_test_once(
            r##"
            res = []
            t = Fiber.new do
              Fiber.yield
              res << :t_after_yield
            ensure
              res << :t_ensure
            end
            t.resume
            res << (Thread.new { t.kill rescue $!.message }.value)
            res << t.alive? << t.resume << t.alive?
            root = Fiber.current
            g = Fiber.new do
              root.transfer
              res << :g_after
            ensure
              res << :g_ensure
            end
            g.transfer
            Thread.new { g.kill rescue nil }.join
            res << g.transfer << g.alive?
            h = Fiber.new do
              Fiber.yield
            rescue => e
              res << [:h_rescued, e.message]
            ensure
              res << :h_ensure
            end
            h.resume
            Thread.new { h.kill rescue nil }.join
            res << h.raise("x").message << h.alive?
            i = Fiber.new do
              Fiber.yield
            ensure
              res << :i_ensure
            end
            i.resume
            Thread.new { i.kill rescue nil }.join
            res << i.kill << i.alive?
            f = Fiber.new do
              Fiber.yield
            ensure
              res << :f_ensure
              Fiber.yield :in_ensure
              res << :f_after
            end
            f.resume
            res << f.kill.equal?(f) << f.alive? << f.resume << f.alive?
            k = Fiber.new do
              Fiber.yield
            ensure
              child = Fiber.new { Fiber.yield 1 }
              res << [:k_child, child.resume]
              res << :k_after
            end
            k.resume
            res << k.kill.equal?(k) << k.alive?
            res
            "##,
        );
    }

    /// Raise into a fiber suspended in `Fiber#transfer` (transfer-style
    /// injection), and the unborn / dead / no-op-kill edges.
    #[test]
    fn fiber_raise_kill_edges() {
        run_test(
            r##"
            root = Fiber.current
            fiber = Fiber.new { root.transfer; :not_reached }
            fiber.transfer
            begin
              fiber.raise "msg"
            rescue => e
              [e.class.to_s, e.message, fiber.alive?]
            end
            "##,
        );
        // Raising on a dead fiber.
        run_test_error(
            r##"
            f = Fiber.new { }
            f.resume
            f.raise "boom"
            "##,
        );
        // `kill` answers the fiber, or false once it was killed before;
        // killing a dead fiber only marks it (CRuby 4.0's
        // `rb_fiber_m_kill`, ruby/spec core/fiber/kill_spec.rb).
        run_test(
            r##"
            res = []
            f = Fiber.new { Fiber.yield }
            f.resume
            res << f.kill.equal?(f) << f.kill << f.alive?
            g = Fiber.new { }
            res << g.kill.equal?(g) << g.kill << g.alive?
            h = Fiber.new { :done }
            h.resume
            res << h.kill.equal?(h) << h.kill << h.alive?
            i = Fiber.new { Fiber.current.kill; :x }
            res << i.resume << i.alive? << i.kill
            j = Fiber.new do
              Fiber.yield
            ensure
              res << Fiber.current.kill
            end
            j.resume
            res << j.kill.equal?(j)
            res
            "##,
        );
        // A created or dead fiber is marked from another thread too; a
        // suspended one is not reachable from there.
        run_test_once(
            r##"
            c = Fiber.new { }
            d = Fiber.new { }
            d.resume
            t = Fiber.new { Fiber.yield }
            t.resume
            Thread.new do
              [c.kill.equal?(c), c.alive?, d.kill.equal?(d), (t.kill rescue $!.class)]
            end.value
            "##,
        );
        // Killing a thread's root fiber is refused (intentional divergence:
        // CRuby terminates the thread; monoruby raises FiberError).
        let v = run_test_no_result_check(
            r##"
            begin
              Fiber.current.kill
              :no_raise
            rescue FiberError
              :fiber_error
            end
            "##,
        );
        assert!(format!("{v:?}").contains("fiber_error"));
    }

    /// `Kernel#sleep` inside a non-blocking fiber delegates to the
    /// installed scheduler's `kernel_sleep` hook; `Fiber.current_scheduler`
    /// is visible from the non-blocking fiber.
    #[test]
    fn fiber_scheduler_kernel_sleep() {
        run_test_once(
            r##"
            log = []
            sched = Object.new
            [:block, :unblock, :io_wait].each { |m| sched.define_singleton_method(m) {} }
            sched.define_singleton_method(:kernel_sleep) { |*a| log << a; :slept }
            Fiber.set_scheduler(sched)
            r = Fiber.new { [Fiber.current_scheduler.equal?(sched), sleep(5)] }.resume
            Fiber.set_scheduler(nil)
            [r, log]
            "##,
        );
    }

    /// `#to_str`-convertible storage keys (Ruby 3.4) and `Thread.start`
    /// inheriting the spawning fiber's storage.
    #[test]
    fn fiber_storage_edges() {
        run_test(
            r##"
            key = Object.new
            def key.to_str = "kk"
            Fiber[key] = 5
            Fiber[:kk]
            "##,
        );
        run_test(
            r##"
            fiber = Fiber.new(storage: {life: 42}) do
              Thread.start { Fiber.current.storage }.value
            end
            fiber.resume
            "##,
        );
    }

    /// `Fiber.schedule` hands everything to the scheduler's `#fiber`
    /// hook, and raises when there is none.
    #[test]
    fn fiber_schedule() {
        run_test_error("Fiber.scheduler.nil? ? Fiber.schedule { } : nil");
        run_test_with_prelude(
            r#"
            s = Sched.new
            begin
              Fiber.set_scheduler(s)
              scheduled = nil
              fiber = Fiber.schedule(1, :two) { scheduled = Fiber.current; :body }
              # the hook was called, once, on the calling fiber, with the
              # arguments passed on, and its answer is what came back
              [s.log, fiber.equal?(scheduled), fiber.class.to_s,
               # …and the scheduler is the thread's, so a *blocking*
               # fiber can schedule too, where `current_scheduler` is nil
               Fiber.new(blocking: true) {
                 [Fiber.current_scheduler.nil?, Fiber.schedule { }.class.to_s]
               }.resume]
            ensure
              Fiber.set_scheduler(nil)
            end
            "#,
            r#"
            class Sched
              attr_reader :log
              def initialize = @log = []
              def block(*) = Fiber.yield
              def unblock(*) = nil
              def kernel_sleep(*) = nil
              def io_wait(*) = nil
              def fiber(*args, &block)
                @log << args
                Fiber.new(blocking: false, &block).tap(&:resume)
              end
            end
            "#,
        );
    }

    #[test]
    fn fiber_new_edge_cases() {
        run_test_error("Fiber.new");
        run_test_with_prelude(
            r#"
            f = MyFiber.new { :done }
            [f.class.to_s, f.resume]
        "#,
            r#"
            class MyFiber < Fiber
            end
        "#,
        );
    }

    /// A fiber that a kill unwinds to its end hands its resumer the value
    /// of the last switch into it (CRuby's `cont.value` through
    /// `rb_fiber_terminate`): the `resume` / `transfer` arguments, or what
    /// a child yielded back to it — nil for a kill of the first
    /// activation, whose arguments went to the block parameters (#2301).
    #[test]
    fn fiber_killed_resume_value() {
        run_test_once(
            r##"
            res = []
            j = Fiber.new { |x| Fiber.yield; Fiber.current.kill; :x }
            j.resume(5)
            res << j.resume(6)
            f = Fiber.new { begin; Fiber.yield; ensure; Fiber.yield :in_ensure; end }
            f.resume
            f.kill
            res << f.resume(42)
            t = Fiber.new { Fiber.yield }
            t.resume
            Thread.new { t.kill rescue nil }.join
            res << t.resume(7)
            k = Fiber.new do
              Fiber.yield
            ensure
              Fiber.new { Fiber.yield 1 }.resume
            end
            k.resume
            res << k.kill.equal?(k)
            a = Fiber.new { |x| Fiber.current.kill }
            res << a.resume(9)
            b = Fiber.new { Fiber.yield; Fiber.new { Fiber.yield 3 }.resume; Fiber.current.kill }
            b.resume
            res << b.resume(1)
            c = Fiber.new { Fiber.yield; Fiber.current.kill }
            c.resume
            res << c.resume(1, 2)
            root = Fiber.current
            d = Fiber.new { root.transfer; Fiber.current.kill }
            d.transfer
            res << d.transfer(:tr)
            GC.start
            res
            "##,
        );
    }
}
