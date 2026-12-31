use super::*;
use crate::scheduler;
use crate::value::rvalue::{InterruptTiming, PendingInterrupt, ThreadInner, ThreadState};
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};

//
// Thread class
//
// Each monoruby thread is a kernel thread of its own, and the threads
// take turns under the GVL (src/scheduler.rs, src/gvl.rs). `Thread.new`
// starts the kernel thread and queues it on the GVL; the creator keeps
// running until it blocks, passes or is preempted. Blocking APIs
// park the calling thread with the GVL released instead of blocking the
// process.
//
// Ruby-level surface that is pure bookkeeping (name, thread/fiber-local
// storage, `Process::Waiter` for `Process.detach`) stays in
// monoruby/builtins/startup.rb.

pub(super) fn init(globals: &mut Globals) {
    globals
        .store
        .define_builtin_class_under_obj("Thread", THREAD_CLASS, ObjTy::THREAD);
    globals.store[THREAD_CLASS].set_alloc_func(thread_alloc_func);

    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("new", THREAD_NEW_SIG).class_method(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("initialize", THREAD_INITIALIZE_SIG),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("start", THREAD_START_SIG).class_method(),
    );
    // `fork` is re-pointed at `start` as a true alias in builtins/thread.rb
    // (ruby/spec checks `Thread.method(:fork) == Thread.method(:start)`).
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("fork", THREAD_START_SIG).class_method(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin("current", thread_current, 0)
            .class_method()
            .inline(inline_gen2!(thread_current_gen)),
    );
    globals.define_builtin_class_func(THREAD_CLASS, "main", thread_main, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "pass", thread_pass, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "list", thread_list, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "stop", thread_stop, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "__stop", thread_park_forever, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("__sleep", THREAD_SLEEP_WOKEN_SIG).class_method(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("__time_interval", THREAD_TIME_INTERVAL_SIG).class_method(),
    );
    globals.define_builtin_class_func(THREAD_CLASS, "ignore_deadlock", thread_ignore_deadlock, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("ignore_deadlock=", THREAD_SET_IGNORE_DEADLOCK_SIG).class_method(),
    );

    globals.define_builtin(THREAD_CLASS, builtin_sig("join", THREAD_JOIN_SIG));
    globals.define_builtin_func(THREAD_CLASS, "value", thread_value, 0);
    globals.define_builtin_func(THREAD_CLASS, "status", thread_status, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin("__status_detail", thread_status_detail, 0).private(),
    );
    // Raw, unsliced form; the public Thread#backtrace /
    // #backtrace_locations (argument slicing, Location wrapping) are
    // Ruby (builtins/thread.rb).
    globals.define_builtin_func(THREAD_CLASS, "__backtrace", thread_backtrace, 0);
    globals.define_builtin_func(
        THREAD_CLASS,
        "__backtrace_frames",
        thread_backtrace_frames,
        0,
    );
    globals.define_builtin_func(THREAD_CLASS, "alive?", thread_alive, 0);
    globals.define_builtin_func(THREAD_CLASS, "native_thread_id", thread_native_thread_id, 0);
    globals.define_builtin_func(THREAD_CLASS, "stop?", thread_stop_p, 0);
    globals.define_builtin_func(THREAD_CLASS, "wakeup", thread_wakeup, 0);
    globals.define_builtin_func(THREAD_CLASS, "__wakeup_permit", thread_wakeup_permit, 0);
    globals.define_builtin_func(THREAD_CLASS, "__fiber_scheduler", thread_fiber_scheduler, 0);
    globals.define_builtin_func(THREAD_CLASS, "name", thread_name, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("__fiber_local_table", THREAD_FIBER_LOCAL_TABLE_SIG).private(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("__thread_variables", THREAD_THREAD_VARIABLES_SIG).private(),
    );
    globals.define_builtin_func(THREAD_CLASS, "priority", thread_priority, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("__set_priority", THREAD_SET_PRIORITY_SIG).private(),
    );
    globals.define_builtin_func(THREAD_CLASS, "__group", thread_group, 0);
    globals.define_builtin(THREAD_CLASS, builtin_sig("__group=", THREAD_SET_GROUP_SIG));
    globals.define_builtin_class_func(THREAD_CLASS, "__current_ractor", thread_current_ractor, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("__set_current_ractor", THREAD_SET_CURRENT_RACTOR_SIG).class_method(),
    );
    globals.define_builtin(THREAD_CLASS, builtin_sig("__set_name", THREAD_SET_NAME_SIG));
    globals.define_builtin_func(THREAD_CLASS, "__spawn_location", thread_spawn_location, 0);
    globals.define_builtin_func(THREAD_CLASS, "report_on_exception", thread_report_on_exception, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("report_on_exception=", THREAD_SET_REPORT_ON_EXCEPTION_SIG),
    );
    globals.define_builtin_func(THREAD_CLASS, "abort_on_exception", thread_abort_on_exception, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("abort_on_exception=", THREAD_SET_ABORT_ON_EXCEPTION_SIG),
    );
    globals.define_builtin_class_func(THREAD_CLASS, "report_on_exception", thread_class_report_on_exception, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig(
            "report_on_exception=",
            THREAD_CLASS_SET_REPORT_ON_EXCEPTION_SIG,
        )
        .class_method(),
    );
    globals.define_builtin_class_func(THREAD_CLASS, "abort_on_exception", thread_class_abort_on_exception, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig(
            "abort_on_exception=",
            THREAD_CLASS_SET_ABORT_ON_EXCEPTION_SIG,
        )
        .class_method(),
    );
    globals.define_builtin_func(THREAD_CLASS, "run", thread_run, 0);
    globals.define_builtin(THREAD_CLASS, builtin_sig("raise", THREAD_RAISE_SIG));
    globals.define_builtin_func(THREAD_CLASS, "kill", thread_kill, 0);
    globals.define_builtin_func(THREAD_CLASS, "exit", thread_kill, 0);
    globals.define_builtin_func(THREAD_CLASS, "terminate", thread_kill, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("kill", THREAD_CLASS_KILL_SIG).class_method(),
    );
    globals.define_builtin_class_func(THREAD_CLASS, "exit", thread_class_exit, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("handle_interrupt", HANDLE_INTERRUPT_SIG).class_method(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("__uninterruptible", THREAD_UNINTERRUPTIBLE_SIG).class_method(),
    );
    globals.define_builtin_class_func(THREAD_CLASS, "__uninterruptible_begin", thread_uninterruptible_begin, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "__uninterruptible_end", thread_uninterruptible_end, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("pending_interrupt?", CLASS_PENDING_INTERRUPT_P_SIG).class_method(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("pending_interrupt?", PENDING_INTERRUPT_P_SIG),
    );
}

/// Parse a `{Class => :immediate | :on_blocking | :never}` mask hash.
fn parse_interrupt_mask(
    vm: &mut Executor,
    globals: &mut Globals,
    hash: Value,
) -> Result<Vec<(Value, InterruptTiming)>> {
    // CRuby's `rb_to_hash_type`.
    let h = hash.coerce_to_hash(vm, globals)?;
    let mut mask = vec![];
    let _guard = h.iter_guard();
    for (k, v) in h.iter() {
        if k.is_class_or_module().is_none() {
            return Err(MonorubyErr::typeerr(
                "class or module required for rescue clause",
            ));
        }
        let timing = match v.try_symbol().map(|id| id.get_name()) {
            Some(name) if name == "immediate" => InterruptTiming::Immediate,
            Some(name) if name == "on_blocking" => InterruptTiming::OnBlocking,
            Some(name) if name == "never" => InterruptTiming::Never,
            _ => return Err(MonorubyErr::argumenterr("unknown mask signature")),
        };
        mask.push((k, timing));
    }
    Ok(mask)
}

///
/// ### Thread.handle_interrupt
///
/// - handle_interrupt(hash) { ... } -> object
///
/// Runs the block under an interrupt mask (`Class => :immediate /
/// :on_blocking / :never`). Pending interrupts allowed by the new mask
/// fire on entry; interrupts deferred by the mask fire at block exit
/// (under the outer mask).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/handle_interrupt.html]
#[monoruby_builtin]
fn handle_interrupt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // The block is asked for before the mask is looked at.
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::argumenterr("block is needed."));
    };
    let mask = parse_interrupt_mask(vm, globals, arg0)?;
    let cur = scheduler::current_thread(vm);
    scheduler::push_interrupt_mask(vm, mask);
    // Entry delivery point (non-blocking): a pending interrupt the new
    // mask allows fires before the block runs.
    let res = match scheduler::deliver_pending_now(vm, globals, cur, false) {
        Err(err) => Err(err),
        Ok(()) => vm.invoke_block_once(globals, bh, &[]),
    };
    scheduler::pop_interrupt_mask(vm);
    // Exit delivery point, under the outer mask: interrupts the block's
    // mask deferred fire here — even when the block itself raised, and
    // the delivered interrupt takes precedence over the block's own
    // exception (CRuby).
    scheduler::deliver_pending_now(vm, globals, cur, false)?;
    res
}

///
/// ### Thread.__uninterruptible(at_blocking = false) { ... }
///
/// Internal: run the block with ALL asynchronous interrupts — including
/// kill, which `handle_interrupt` cannot mask — deferred. Nothing is
/// delivered at parks inside the block and a queued interrupt does not
/// wake this thread (its ordinary wake source, e.g. `Mutex#unlock`'s
/// permit, still does). Deferred interrupts fire at block exit, taking
/// precedence over the block's own exception (as `handle_interrupt`).
///
/// The analogue of CRuby's `mutex_lock_uninterruptible`
/// (the `rb_mutex_sleep` re-acquire): `Thread::Mutex#sleep` wraps its
/// ensure-side `lock` in this so a `ConditionVariable#wait`er killed
/// after being signaled still re-acquires the mutex before dying.
///
/// `at_blocking` describes the *enclosing* operation, because that is
/// what the exit delivery point belongs to: the section is an
/// implementation detail of whatever Ruby-level call contains it, and a
/// `handle_interrupt(... => :on_blocking)` interrupt must fire there
/// only if that call is itself a blocking one. `Mutex#sleep`'s ensure
/// passes `true` (the sleep blocked); `Mutex#synchronize`'s ensure
/// leaves it `false`, so a non-blocking `Queue#pop(true)` — which is a
/// `synchronize` that raises `ThreadError` without ever parking — does
/// not become an `:on_blocking` delivery point.
#[monoruby_builtin]
fn thread_uninterruptible(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let at_blocking = arg0.map(|v| v.as_bool()).unwrap_or(false);
    let cur = scheduler::current_thread(vm);
    scheduler::set_uninterruptible(cur, true);
    let res = vm.invoke_block_once(globals, bh, &[]);
    scheduler::set_uninterruptible(cur, false);
    scheduler::deliver_pending_now(vm, globals, cur, at_blocking)?;
    res
}

///
/// ### Thread.__uninterruptible_begin / Thread.__uninterruptible_end
///
/// Internal: a `Thread.__uninterruptible` section without the block, for
/// a section short enough that calling a block would be most of its cost
/// (`Monitor#exit`: two instance variables and a `Mutex#unlock`). The
/// caller pairs them itself, `__uninterruptible_end` in an `ensure`;
/// that is where the interrupts deferred meanwhile are delivered — not
/// as a blocking point — and one takes precedence over an exception the
/// section raised, as at the end of the block form.
#[monoruby_builtin]
fn thread_uninterruptible_begin(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let cur = scheduler::current_thread(vm);
    scheduler::set_uninterruptible(cur, true);
    Ok(Value::nil())
}

#[monoruby_builtin]
fn thread_uninterruptible_end(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let cur = scheduler::current_thread(vm);
    scheduler::set_uninterruptible(cur, false);
    scheduler::deliver_pending_now(vm, globals, cur, false)?;
    Ok(Value::nil())
}

fn pending_filter(globals: &Globals, arg0: Option<Value>) -> Result<Option<Module>> {
    match arg0 {
        None => Ok(None),
        Some(v) => match v.is_class_or_module() {
            Some(m) => Ok(Some(m)),
            None => {
                let _ = globals;
                Err(MonorubyErr::typeerr(
                    "class or module required for rescue clause",
                ))
            }
        },
    }
}

///
/// ### Thread.pending_interrupt?
///
/// Whether the current thread has queued asynchronous interrupts
/// (optionally filtered by exception class).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/pending_interrupt=3f.html]
#[monoruby_builtin]
fn class_pending_interrupt_p(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let filter = pending_filter(globals, arg0)?;
    let cur = scheduler::current_thread(vm);
    Ok(Value::bool(scheduler::pending_interrupt_p(
        &globals.store,
        cur,
        filter,
    )))
}

///
/// ### Thread#pending_interrupt?
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/pending_interrupt=3f.html]
#[monoruby_builtin]
fn pending_interrupt_p(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let filter = pending_filter(globals, arg0)?;
    Ok(Value::bool(scheduler::pending_interrupt_p(
        &globals.store,
        Thread::new(lfp.self_val()),
        filter,
    )))
}

/// Build the exception for a `Thread#raise` (CRuby's
/// `rb_make_exception`, shared with `Kernel#raise`): no args -> a fresh
/// `RuntimeError` with an empty message (NOT Kernel#raise's `$!`
/// re-raise); otherwise exception object / class / String / duck-typed
/// `#exception`, with optional message-override, backtrace, and the
/// `cause:` keyword.
pub(super) fn build_async_error(
    vm: &mut Executor,
    globals: &mut Globals,
    args: &[Value],
    cause_kwarg: Option<Value>,
) -> Result<MonorubyErr> {
    if args.is_empty() {
        if cause_kwarg.is_some() {
            return Err(MonorubyErr::argumenterr(
                "only cause is given with no arguments",
            ));
        }
        return Ok(MonorubyErr::runtimeerr(""));
    }
    super::kernel::make_exception_error(vm, globals, args, cause_kwarg)
}

///
/// ### Thread#raise
///
/// - raise -> nil
/// - raise(error_type, message = nil) -> nil
///
/// Delivers an exception into the receiver thread: immediately when it
/// targets the current thread, otherwise at the target's park point.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/raise.html]
#[monoruby_builtin]
fn thread_raise(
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
    // Same keyword layout as Kernel#raise: `cause:` at slot 3,
    // leftover keywords (kw_rest, slot 4) act as a trailing positional
    // Hash — while a literal positional `{cause: ...}` stays a
    // positional message argument (and TypeErrors after a String),
    // matching CRuby's keyword separation.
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
    let mut err = build_async_error(vm, globals, &args, cause_kwarg)?;
    // The cause comes from the *calling* context: with no explicit
    // `cause:`, the caller's `$!` (or its absence) is pinned here so
    // delivery in the target never picks up the target's own `$!`
    // (CRuby captures the cause in `rb_threadptr_raise`).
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
    let target = Thread::new(lfp.self_val());
    scheduler::interrupt(vm, globals, target, PendingInterrupt::Raise(err))?;
    Ok(Value::nil())
}

///
/// ### Thread#kill / #exit / #terminate
///
/// Unwinds the receiver thread (running its ensure clauses, uncatchable
/// by rescue) and terminates it as a clean death. Killing the main
/// thread terminates the process.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/kill.html]
#[monoruby_builtin]
fn thread_kill(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    scheduler::interrupt(vm, globals, Thread::new(lfp.self_val()), PendingInterrupt::Kill)?;
    Ok(lfp.self_val())
}

///
/// ### Thread.kill(thread)
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/kill.html]
#[monoruby_builtin]
fn thread_class_kill(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let Some(target) = Thread::try_new(arg0) else {
        return Err(MonorubyErr::wrong_argument_type(
            &globals.store,
            arg0,
            "VM/thread",
        ));
    };
    scheduler::interrupt(vm, globals, target, PendingInterrupt::Kill)?;
    Ok(target.as_val())
}

///
/// ### Thread.exit
///
/// Kills the current thread.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/exit.html]
#[monoruby_builtin]
fn thread_class_exit(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let cur = scheduler::current_thread(vm);
    scheduler::interrupt(vm, globals, cur, PendingInterrupt::Kill)?;
    Ok(cur.as_val())
}

/// Allocator: an inert shell (never scheduled). Exists for Ruby-level
/// subclasses with their own life cycle — `Process::Waiter.allocate` from
/// `Process.detach` — not for user `Thread.allocate` + `#run`.
pub(crate) extern "C" fn thread_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::new_thread(class_id, ThreadInner::shell())
}

///
/// ### Thread.new
///
/// - new(*args) {|*args| ... } -> Thread
///
/// Creates a thread running the block and starts it, without handing it
/// the GVL: as on CRuby (#2345), the creator keeps running and the body
/// starts at the creator's next blocking call, `Thread.pass`, or the
/// next preemption tick (`preempt::TICK`), whichever comes first. The
/// tick bounds the wait even for a creator that never blocks again.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/new.html]
#[monoruby_builtin]
fn thread_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _pc: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    // Two-phase construction (CRuby): allocate an uninitialized shell,
    // dispatch #initialize (a subclass override runs and must reach the
    // native initialize below via super), then verify it did.
    let class_id = lfp.self_val().as_class_id();
    let obj = Thread::alloc(class_id, ThreadInner::shell());
    let args: Vec<Value> = rest.to_vec();
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("initialize"),
        obj.as_val(),
        &args,
        lfp.block(),
        None,
    )?;
    // Note: not a state check — a subclass's #initialize may block
    // after `super`, and the body may have run to completion (Dead).
    if obj.is_uninitialized_shell() {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "uninitialized thread - check 'Thread#initialize'",
        ));
    }
    Ok(obj.as_val())
}

///
/// ### Thread#initialize
///
/// The queueing half of `Thread.new`: requires a block (ThreadError
/// otherwise), refuses a live or already-initialized receiver, then
/// installs the body and starts the thread. Records the block's
/// definition site for `#to_s` (CRuby shows `file:line` there).
#[monoruby_builtin]
fn thread_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let mut self_ = Thread::new(lfp.self_val());
    let bh = match lfp.block() {
        Some(bh) => bh,
        None => {
            return Err(MonorubyErr::threaderr(
                &globals.store,
                "must be called with a block",
            ));
        }
    };
    if !self_.is_uninitialized_shell() {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "already initialized thread",
        ));
    }
    let proc = vm.generate_proc(globals, bh, pc)?;
    let args = rest.to_vec();
    // What the shell was given before `super` (a subclass's #initialize
    // may set them first) carries over, as CRuby's thread struct exists
    // from allocation on.
    let name = self_.name;
    let abort_on_exception = self_.abort_on_exception;
    let root_locals = self_.root_locals;
    let thread_variables = self_.thread_variables;
    *self_ = ThreadInner::new(proc, args);
    self_.name = name;
    self_.abort_on_exception = abort_on_exception;
    self_.root_locals = root_locals;
    self_.thread_variables = thread_variables;
    init_new_thread(vm, globals, &mut self_);
    if let Some(storage) = super::fiber::current_fiber_storage(vm, globals)? {
        self_.seed_fiber_storage(storage);
    }
    // The creator keeps running, as on CRuby (#2345): the new thread is
    // queued on the GVL and gets it at the creator's next blocking
    // call, `Thread.pass` or preemption, so `Thread.new`'s caller can
    // finish setting it up (`report_on_exception = false`, assigning
    // it to a variable a hook compares against) before its body runs.
    scheduler::spawn(vm, globals, self_)?;
    Ok(self_.as_val())
}

/// What `Thread.new` / `Thread.start` set on a thread about to be
/// spawned: the body block's definition site (shown by `Thread#to_s`),
/// the class-level `report_on_exception` default (CRuby snapshots it at
/// creation), and the creating thread's priority, group and ractor,
/// which a new thread inherits (`thread_create_core`).
fn init_new_thread(vm: &mut Executor, globals: &Globals, thread: &mut Thread) {
    thread.report_on_exception = scheduler::default_report_on_exception();
    let creator = scheduler::current_thread(vm);
    thread.priority = creator.priority;
    thread.group = creator.group;
    thread.ractor = creator.ractor;
    if let Some(iseq) = thread
        .proc()
        .and_then(|proc| globals.store.resolve_iseq(proc.func_id()))
    {
        let info = &globals.store[iseq];
        let path = crate::globals::display_path(&info.sourceinfo).to_string();
        let line = info.sourceinfo.get_line(&info.loc);
        thread.spawn_location = Some(Value::string(format!("{path}:{line}")));
    }
}

/// `Thread.start` / `Thread.fork`: same as `Thread.new`, but a missing
/// block is an `ArgumentError` ("tried to create Proc object without a
/// block") rather than `Thread.new`'s `ThreadError` (CRuby).
#[monoruby_builtin]
fn thread_start(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let bh = match lfp.block() {
        Some(bh) => bh,
        None => {
            return Err(MonorubyErr::argumenterr(
                "tried to create Proc object without a block",
            ));
        }
    };
    // Unlike Thread.new, CRuby's Thread.start does NOT call #initialize:
    // construct and queue directly.
    let proc = vm.generate_proc(globals, bh, pc)?;
    let class_id = lfp.self_val().as_class_id();
    let args = rest.to_vec();
    let mut thread = Thread::alloc(class_id, ThreadInner::new(proc.clone(), args));
    if let Some(storage) = super::fiber::current_fiber_storage(vm, globals)? {
        thread.seed_fiber_storage(storage);
    }
    init_new_thread(vm, globals, &mut thread);
    // No hand-over: the creator keeps running (see `thread_initialize`).
    scheduler::spawn(vm, globals, thread)?;
    Ok(thread.as_val())
}

///
/// ### Thread.current
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/current.html]
#[monoruby_builtin]
fn thread_current(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(scheduler::current_thread(vm).as_val())
}

fn thread_current_gen(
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
        thread_current_c as *const () as u64,
        false,
    )
}

/// [`thread_current`] for the JIT, in the `Hash#[]` helper ABI.
extern "C" fn thread_current_c(
    vm: &mut Executor,
    _: &mut Globals,
    _: Value,
    _: Value,
) -> Option<Value> {
    Some(scheduler::current_thread(vm).as_val())
}

///
/// ### Thread.main
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/main.html]
#[monoruby_builtin]
fn thread_main(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(scheduler::main_thread(vm).as_val())
}

///
/// ### Thread.pass
///
/// Gives every runnable thread a chance to run, then returns nil.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/pass.html]
#[monoruby_builtin]
fn thread_pass(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    scheduler::pass(vm, globals)?;
    Ok(Value::nil())
}

///
/// ### Thread.list
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/list.html]
#[monoruby_builtin]
fn thread_list(vm: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let threads = scheduler::thread_list(vm);
    Ok(Value::array_from_iter(threads.into_iter().map(Thread::as_val)))
}

///
/// ### Thread.stop
///
/// Parks the current thread until another thread wakes it with
/// `#wakeup` / `#run`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/stop.html]
#[monoruby_builtin]
fn thread_stop(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby (`rb_thread_stop`): the only live thread cannot stop — no
    // one could ever wake it. `sleep` is the way to wait forever.
    if !scheduler::has_other_live_threads() {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "stopping only thread\n\tnote: use sleep to stop forever",
        ));
    }
    scheduler::stop(vm, globals)?;
    Ok(Value::nil())
}

/// `Thread.__stop`: park until woken, without `Thread.stop`'s only-thread
/// check — the wait of the pure-Ruby `Mutex` / `ConditionVariable`
/// (builtins/thread.rb), where waiting alone is a deadlock for the
/// detector to report, not a `ThreadError`.
#[monoruby_builtin]
fn thread_park_forever(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    scheduler::stop(vm, globals)?;
    Ok(Value::nil())
}

/// `Thread.__sleep(sec)`: `Kernel#sleep(sec)` for the pure-Ruby
/// `Mutex#sleep` (builtins/thread.rb), answering what ended the wait
/// instead of how long it took — `true` if the thread was woken, `false`
/// if `sec` ran out. CRuby's `rb_mut_sleep` reports the second as `nil`.
#[monoruby_builtin]
fn thread_sleep_woken(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let woken = super::kernel::sleep_thread(vm, globals, Some(arg0))?;
    Ok(Value::bool(woken))
}

/// `Thread.__time_interval(sec)`: `rb_time_interval` for the Ruby half
/// (`Mutex#sleep` validates its timeout before it unlocks). Answers the
/// interval as a Float, so that an object converted through `divmod`
/// is asked only once.
#[monoruby_builtin]
fn thread_time_interval(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let dur = super::kernel::time_interval(vm, globals, arg0)?;
    Ok(Value::float(dur.as_secs_f64()))
}

///
/// ### Thread.ignore_deadlock
///
/// - ignore_deadlock -> bool
/// - ignore_deadlock = flag -> flag
///
/// While truthy, the deadlock detector ("No live threads left.
/// Deadlock?") is off: a program whose threads all wait forever keeps
/// waiting, for a signal handler to wake one of them.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/ignore_deadlock.html]
#[monoruby_builtin]
fn thread_ignore_deadlock(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(scheduler::ignore_deadlock()))
}

#[monoruby_builtin]
fn thread_set_ignore_deadlock(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    scheduler::set_ignore_deadlock(v.as_bool());
    Ok(v)
}

/// The limit of `Thread#join`, as CRuby's `thread_join_m` reads it: not
/// a time interval (`rb_time_interval`), since a negative limit and an
/// infinite one are both accepted. An Integer is whole seconds, anything
/// else goes through `rb_num2dbl`; zero or less has already run out,
/// and a Float beyond what a clock holds is no limit at all.
fn join_timeout(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Option<Value>,
) -> Result<Option<std::time::Duration>> {
    use std::time::Duration;
    let v = match arg0 {
        Some(v) if !v.is_nil() => v,
        _ => return Ok(None),
    };
    let limit = if let Some(i) = v.try_fixnum() {
        Duration::from_secs(i.max(0) as u64)
    } else {
        let secs = num2dbl(vm, globals, v)?;
        if secs <= 0.0 {
            Duration::ZERO
        } else if secs < 9_223_372_036_854_775_808.0 {
            Duration::from_secs_f64(secs)
        } else {
            // Too long to count, or NaN (which CRuby's cast turns into
            // the longest wait there is on x86-64).
            return Ok(None);
        }
    };
    // A deadline no clock can hold is no deadline.
    Ok(std::time::Instant::now().checked_add(limit).map(|_| limit))
}

/// CRuby's `rb_num2dbl`: a Float from a number, `to_f` for other
/// objects that have one, and its own wording for the ones that are
/// never a number.
pub(crate) fn num2dbl(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<f64> {
    if v.is_str().is_some() {
        return Err(MonorubyErr::typeerr(
            "no implicit conversion to float from string",
        ));
    }
    // A special constant that is no number: named by what it is.
    let special = match v.unpack() {
        RV::Nil => Some("nil"),
        RV::Bool(true) => Some("true"),
        RV::Bool(false) => Some("false"),
        _ => None,
    };
    if let Some(special) = special {
        return Err(MonorubyErr::typeerr(format!(
            "no implicit conversion to float from {special}"
        )));
    }
    if let RV::Fixnum(_) | RV::Float(_) | RV::BigInt(_) = v.unpack() {
        return v.coerce_to_f64(vm, globals);
    }
    // `rb_convert_type_with_id(val, T_FLOAT, "Float", id_to_f)`: asked
    // by `rb_check_funcall`, and the answer has to be a Float.
    match crate::coerce::check_funcall(vm, globals, v, IdentId::TO_F)? {
        None => Err(MonorubyErr::cant_convert_into_float(&globals.store, v)),
        Some(res) => match res.try_float() {
            Some(f) => Ok(f),
            None => Err(MonorubyErr::cant_convert_error_f(globals, v, res)),
        },
    }
}

/// `Thread#join` / `#value`: in a non-blocking fiber with a fiber
/// scheduler installed the wait goes through the scheduler (CRuby's
/// `thread_join_sleep`); otherwise the thread parks natively.
fn join(
    vm: &mut Executor,
    globals: &mut Globals,
    target: Thread,
    timeout: Option<std::time::Duration>,
) -> Result<bool> {
    if !vm.is_fiber_blocking()
        && let Some(scheduler) = crate::builtins::thread_fiber_scheduler(vm)
    {
        return join_through_scheduler(vm, globals, target, scheduler, timeout);
    }
    scheduler::join(vm, globals, target, timeout)
}

/// The joining fiber registers on the target (`ThreadInner::fiber_joiners`)
/// and parks with `scheduler.block(target, time left)`, the time left as
/// a Float (CRuby 4.0; a limit already spent joins nothing and asks
/// nothing); the target's exit hook takes the registration and answers it
/// with `unblock(this thread, fiber)`. A registration still in place when
/// `block` returns is a wake from elsewhere: the fiber parks again, with
/// the time left recomputed (CRuby's thread_join_sleep does the same).
/// One taken means the target is on its way out: the native join waits
/// out that moment — the fiber can run before the exiting thread is
/// marked dead.
fn join_through_scheduler(
    vm: &mut Executor,
    globals: &mut Globals,
    mut target: Thread,
    scheduler: Value,
    timeout: Option<std::time::Duration>,
) -> Result<bool> {
    let cur = scheduler::current_thread(vm);
    if target == cur {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "Target thread must not be current thread",
        ));
    }
    let fiber = Fiber::new(super::fiber::current_fiber_obj(vm, globals)?);
    let deadline = timeout.map(|d| std::time::Instant::now() + d);
    loop {
        if target.is_dead() {
            return Ok(true);
        }
        let left = match deadline {
            None => Value::nil(),
            Some(dl) => {
                let left = dl.saturating_duration_since(std::time::Instant::now());
                if left.is_zero() {
                    return Ok(false);
                }
                Value::float(left.as_secs_f64())
            }
        };
        target.fiber_joiners.push((cur, fiber));
        let res = vm.invoke_method_inner(
            globals,
            IdentId::get_id("block"),
            scheduler,
            &[target.as_val(), left],
            None,
            None,
        );
        let taken = {
            let joiners = &mut target.fiber_joiners;
            let before = joiners.len();
            joiners.retain(|(_, f)| *f != fiber);
            before == joiners.len()
        };
        res?;
        if taken {
            scheduler::join(vm, globals, target, None)?;
            return Ok(true);
        }
    }
}

///
/// ### Thread#join
///
/// - join -> self
/// - join(limit) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/join.html]
#[monoruby_builtin]
fn thread_join(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_ = Thread::new(lfp.self_val());
    let timeout = join_timeout(vm, globals, arg0)?;
    let dead = join(vm, globals, self_, timeout)?;
    if !dead {
        return Ok(Value::nil());
    }
    // A thread that terminated with an exception re-raises it in the
    // joiner (CRuby).
    if let Some(mut err) = self_.exception.clone() {
        // A raise of its own in this thread, as far as `:raise` goes.
        err.raise_traced = false;
        return Err(err);
    }
    Ok(self_.as_val())
}

///
/// ### Thread#value
///
/// Joins the thread and returns the body's value, re-raising a
/// terminating exception.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/value.html]
#[monoruby_builtin]
fn thread_value(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = Thread::new(lfp.self_val());
    join(vm, globals, self_, None)?;
    let inner = &*self_;
    if let Some(mut err) = inner.exception.clone() {
        err.raise_traced = false;
        return Err(err);
    }
    Ok(inner.result.unwrap_or_default())
}

///
/// ### Thread#status
///
/// "run" | "sleep" | "aborting" | false (normal termination) | nil
/// (terminated with exception).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/status.html]
#[monoruby_builtin]
fn thread_status(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(status_value(Thread::new(lfp.self_val()), false))
}

/// `Thread#__status_detail`: `#status` as `Thread#inspect` words it
/// (CRuby's `thread_status_name(th, TRUE)`): `"sleep_forever"` for a
/// thread in a wait only another thread can end and the deadlock check
/// counts (`Thread.stop`, `#join`, `Queue#pop`, `Mutex#lock`), and
/// `"dead"` for a finished one.
#[monoruby_builtin]
fn thread_status_detail(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(status_value(Thread::new(lfp.self_val()), true))
}

fn status_value(self_: Thread, detail: bool) -> Value {
    let inner = &*self_;
    match inner.state() {
        ThreadState::Dead if detail => Value::string_from_str("dead"),
        ThreadState::Dead => {
            if inner.exception.is_some() {
                Value::nil()
            } else {
                Value::bool(false)
            }
        }
        ThreadState::Sleeping
        | ThreadState::Joining
        | ThreadState::IoWaiting
        | ThreadState::Blocking => {
            // A killed thread parked inside its ensure clauses still
            // reports "sleep" (CRuby: the sleep state wins over
            // to_kill), and so does one whose kill is queued but not
            // yet delivered.
            if detail
                && matches!(inner.state(), ThreadState::Sleeping | ThreadState::Joining)
                && inner.park_indefinite
            {
                Value::string_from_str("sleep_forever")
            } else {
                Value::string_from_str("sleep")
            }
        }
        // Running with the kill delivered — the unrescuable unwind is
        // executing ensure clauses — reports "aborting" (CRuby's
        // to_kill flag).
        ThreadState::Created | ThreadState::Runnable if inner.killed => {
            Value::string_from_str("aborting")
        }
        ThreadState::Created | ThreadState::Runnable => {
            // The current thread reports "run"; queued-but-not-yet-run
            // threads also report "run" (CRuby: runnable == "run").
            Value::string_from_str("run")
        }
    }
}

///
/// ### Thread#backtrace
///
/// - backtrace -> [String] | nil
///
/// The target thread's current Ruby backtrace: `nil` for a dead
/// thread, `[]` for one not yet started (`frames_start`). A native frame
/// with no Ruby frame below it (a thread whose body is a method object of
/// a C function, `Thread.new(&method(:sleep))`) is at the program's name,
/// `-e:in 'Kernel#sleep'` (`Store::root_frame_line`).
#[monoruby_builtin]
fn thread_backtrace(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(thread_frames(vm, globals, lfp.self_val(), false))
}

///
/// ### Thread#__backtrace_frames (monoruby intrinsic)
///
/// [`thread_backtrace`] as the rows `Kernel.__caller_frames` has, which
/// `Thread#backtrace_locations` makes its Locations of.
///
#[monoruby_builtin]
fn thread_backtrace_frames(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(thread_frames(vm, globals, lfp.self_val(), true))
}

/// The frames of *thread*, as lines or (*rows*) as the rows of
/// `kernel::collect_frames`: nil for a dead thread.
fn thread_frames(vm: &mut Executor, globals: &mut Globals, thread: Value, rows: bool) -> Value {
    let thread = Thread::new(thread);
    if thread.state() == ThreadState::Dead {
        return Value::nil();
    }
    let frames = match frames_start(vm, thread) {
        Some((cfp, level, pc)) if rows => {
            super::kernel::collect_frames(globals, cfp, level, false, None, pc)
        }
        Some((cfp, level, pc)) => {
            super::kernel::collect_backtrace(globals, cfp, level, None, 64, true, pc)
        }
        None => vec![],
    };
    Value::array_from_vec(frames)
}

/// Where the walk of *thread*'s frames starts: the innermost frame, how
/// many frames to skip, and the pc that frame is stopped at when it is
/// known (0 otherwise). `None` for a thread with no frames to show: one
/// not yet started, or one waiting for the GVL with no context published
/// (no frames are reported rather than guessed).
///
/// For the current thread the live frame chain is walked, past the
/// builtin that asks; for a parked thread the frames come from its
/// suspended executor, and for the parked main thread from the
/// scheduler's published main executor.
fn frames_start(vm: &mut Executor, thread: Thread) -> Option<(crate::executor::Cfp, usize, u64)> {
    if thread.state() == ThreadState::Created {
        return None;
    }
    if scheduler::current_thread(vm) == thread {
        return Some((vm.cfp(), 1, 0));
    }
    // Main without the GVL: its root executor is published whenever it
    // lets go of the lock.
    let exec = thread.resume_exec.or_else(|| {
        (thread == scheduler::main_thread(vm))
            .then(scheduler::main_exec_ptr)
            .flatten()
    })?;
    // SAFETY: we hold the GVL — a parked thread's executor is quiescent
    // until it gets the GVL back, so its frame chain cannot change under
    // us.
    let exec = unsafe { exec.as_ref() };
    Some((exec.cfp(), 0, exec.polling_pc()))
}

///
/// ### Thread#alive?
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/alive=3f.html]
#[monoruby_builtin]
fn thread_alive(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(!Thread::new(lfp.self_val()).is_dead()))
}

///
/// `Thread#__fiber_scheduler`: the thread's fiber scheduler (nil when it
/// has none), which a waiter it left in a Mutex's or a
/// ConditionVariable's list is woken through (`SchedulerWaiter`).
#[monoruby_builtin]
fn thread_fiber_scheduler(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let thread = Thread::new(lfp.self_val());
    Ok(thread.fiber_scheduler.unwrap_or_default())
}

///
/// ### Thread#name
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/name.html]
#[monoruby_builtin]
fn thread_name(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Thread::new(lfp.self_val()).name.unwrap_or_default())
}

/// The storing half of `Thread#name=` (builtins/thread.rb coerces and
/// validates): a frozen copy of the String, or nil to clear the name.
#[monoruby_builtin]
fn thread_set_name(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    name: Value,
) -> Result<Value> {
    let mut thread = Thread::new(lfp.self_val());
    thread.name = if name.is_nil() {
        None
    } else {
        let mut copy = name.dup();
        copy.set_frozen();
        Some(copy)
    };
    // The kernel thread takes the name too; nil names it "" (CRuby).
    let bytes = name.is_rstring_inner().map_or(&[][..], |s| s.as_bytes());
    scheduler::set_native_thread_name(thread, bytes);
    Ok(name)
}

/// The fiber-local table `Thread#[]` and friends read on `thread`
/// (builtins/thread.rb): for the current thread, the running fiber's —
/// kept on its executor, which is `vm` — or the thread's own at its root
/// context; for another thread, its root context's, which is where a
/// plain thread body's locals live (its current fiber is not observable
/// from outside). With *create*, a missing table is made; otherwise
/// `None`.
pub(crate) fn fiber_local_table(vm: &mut Executor, mut thread: Thread, create: bool) -> Option<Value> {
    let in_fiber = thread == scheduler::current_thread(vm) && vm.current_fiber().is_some();
    let table = if in_fiber {
        vm.fiber_locals()
    } else {
        thread.root_locals
    };
    if table.is_some() || !create {
        return table;
    }
    let table = Value::hash(RubyMap::default());
    if in_fiber {
        vm.set_fiber_locals(table);
    } else {
        thread.root_locals = Some(table);
    }
    Some(table)
}

/// `Thread#__fiber_local_table(create)`: [`fiber_local_table`], nil
/// when there is none.
#[monoruby_builtin]
fn thread_fiber_local_table(
    vm: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let thread = Thread::new(lfp.self_val());
    Ok(fiber_local_table(vm, thread, arg0.as_bool()).unwrap_or_default())
}

/// `Thread#__thread_variables(create)`: the thread-variable Hash, made
/// on demand with *create*; nil when there is none.
#[monoruby_builtin]
fn thread_thread_variables(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut thread = Thread::new(lfp.self_val());
    if thread.thread_variables.is_none() && arg0.as_bool() {
        thread.thread_variables = Some(Value::hash(RubyMap::default()));
    }
    Ok(thread.thread_variables.unwrap_or_default())
}

///
/// ### Thread#priority
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/priority.html]
#[monoruby_builtin]
fn thread_priority(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(Thread::new(lfp.self_val()).priority as i64))
}

/// The storing half of `Thread#priority=` (builtins/thread.rb converts
/// the argument): clamped to -3..3, as CRuby does.
#[monoruby_builtin]
fn thread_set_priority(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    let n = v.try_fixnum().unwrap_or(0).clamp(-3, 3);
    Thread::new(lfp.self_val()).priority = n as i8;
    Ok(v)
}

/// `Thread#__group`: the thread's group, nil for `ThreadGroup::Default`.
#[monoruby_builtin]
fn thread_group(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Thread::new(lfp.self_val()).group.unwrap_or_default())
}

/// `ThreadGroup#add`'s half of the move.
#[monoruby_builtin]
fn thread_set_group(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    g: Value,
) -> Result<Value> {
    Thread::new(lfp.self_val()).group = Some(g);
    Ok(g)
}

/// `Thread.__current_ractor`: the ractor of the running thread, nil for
/// the main ractor (`Ractor.current`, `builtins/ractor.rb`).
#[monoruby_builtin]
fn thread_current_ractor(
    vm: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(scheduler::current_thread(vm).ractor.unwrap_or_default())
}

/// `Thread.__set_current_ractor(r)`: makes the running thread, and the
/// threads it creates from now on, belong to *r* (the body of a thread
/// `Ractor.new` starts).
#[monoruby_builtin]
fn thread_set_current_ractor(
    vm: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    r: Value,
) -> Result<Value> {
    let mut thread = scheduler::current_thread(vm);
    thread.ractor = Some(r);
    Ok(r)
}

/// `"path:line"` of the body block, or nil (`Thread#to_s`).
#[monoruby_builtin]
fn thread_spawn_location(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Thread::new(lfp.self_val()).spawn_location.unwrap_or_default())
}

///
/// ### Thread#report_on_exception
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/report_on_exception.html]
#[monoruby_builtin]
fn thread_report_on_exception(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(Thread::new(lfp.self_val()).report_on_exception))
}

#[monoruby_builtin]
fn thread_set_report_on_exception(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    Thread::new(lfp.self_val()).report_on_exception = v.as_bool();
    Ok(v)
}

///
/// ### Thread#abort_on_exception
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/abort_on_exception.html]
#[monoruby_builtin]
fn thread_abort_on_exception(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(Thread::new(lfp.self_val()).abort_on_exception))
}

#[monoruby_builtin]
fn thread_set_abort_on_exception(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    Thread::new(lfp.self_val()).abort_on_exception = v.as_bool();
    Ok(v)
}

///
/// ### Thread.report_on_exception
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/report_on_exception.html]
#[monoruby_builtin]
fn thread_class_report_on_exception(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(scheduler::default_report_on_exception()))
}

#[monoruby_builtin]
fn thread_class_set_report_on_exception(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    scheduler::set_default_report_on_exception(v.as_bool());
    Ok(v)
}

///
/// ### Thread.abort_on_exception
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/s/abort_on_exception.html]
#[monoruby_builtin]
fn thread_class_abort_on_exception(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(scheduler::default_abort_on_exception()))
}

#[monoruby_builtin]
fn thread_class_set_abort_on_exception(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    scheduler::set_default_abort_on_exception(v.as_bool());
    Ok(v)
}

///
/// ### Thread#native_thread_id
///
/// The id of the kernel thread this thread runs on (`gettid(2)`;
/// `pthread_threadid_np` on Darwin), nil once it is dead.
///
/// [https://docs.ruby-lang.org/en/master/Thread.html#method-i-native_thread_id]
#[monoruby_builtin]
fn thread_native_thread_id(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(match scheduler::native_thread_id(Thread::new(lfp.self_val())) {
        Some(tid) => Value::integer(tid),
        None => Value::nil(),
    })
}

///
/// ### Thread#stop?
///
/// True when the thread is dead or parked.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/stop=3f.html]
#[monoruby_builtin]
fn thread_stop_p(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let state = Thread::new(lfp.self_val()).state();
    Ok(Value::bool(matches!(
        state,
        ThreadState::Dead
            | ThreadState::Sleeping
            | ThreadState::Joining
            | ThreadState::IoWaiting
            | ThreadState::Blocking
    )))
}

///
/// ### Thread#wakeup
///
/// Marks a sleeping thread eligible to run. Raises ThreadError on a dead
/// thread.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/wakeup.html]
#[monoruby_builtin]
fn thread_wakeup(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = Thread::new(lfp.self_val());
    if !scheduler::wakeup(self_) {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "killed thread",
        ));
    }
    Ok(self_.as_val())
}

/// Internal: wake used by the Ruby-level sync primitives in startup.rb.
/// Unlike `#wakeup`, arms the target's park permit when it is running,
/// so a wake racing the target's own park is never lost (see
/// `scheduler::wakeup_permit`).
#[monoruby_builtin]
fn thread_wakeup_permit(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = Thread::new(lfp.self_val());
    if !scheduler::wakeup_permit(self_) {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "killed thread",
        ));
    }
    Ok(self_.as_val())
}

///
/// ### Thread#run
///
/// Wakes the thread and gives it (and other runnable threads) a chance
/// to run immediately.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Thread/i/run.html]
#[monoruby_builtin]
fn thread_run(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = Thread::new(lfp.self_val());
    if !scheduler::wakeup(self_) {
        return Err(MonorubyErr::threaderr(
            &globals.store,
            "killed thread",
        ));
    }
    scheduler::pass(vm, globals)?;
    Ok(self_.as_val())
}

#[cfg(test)]
mod tests;
