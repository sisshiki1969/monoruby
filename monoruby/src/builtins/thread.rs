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
        builtin("new", thread_new, 0).rest().class_method(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin("initialize", thread_initialize, 0).rest(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin("start", thread_start, 0).rest().class_method(),
    );
    // `fork` is re-pointed at `start` as a true alias in builtins/thread.rb
    // (ruby/spec checks `Thread.method(:fork) == Thread.method(:start)`).
    globals.define_builtin(
        THREAD_CLASS,
        builtin("fork", thread_start, 0).rest().class_method(),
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
    globals.define_builtin_class_func(THREAD_CLASS, "__sleep", thread_sleep_woken, 1);
    globals.define_builtin_class_func(THREAD_CLASS, "__time_interval", thread_time_interval, 1);
    globals.define_builtin_class_func(THREAD_CLASS, "ignore_deadlock", thread_ignore_deadlock, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "ignore_deadlock=", thread_set_ignore_deadlock, 1);

    globals.define_builtin(THREAD_CLASS, builtin("join", thread_join, 0).max(1));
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
    globals.define_builtin_func(THREAD_CLASS, "alive?", thread_alive, 0);
    globals.define_builtin_func(THREAD_CLASS, "native_thread_id", thread_native_thread_id, 0);
    globals.define_builtin_func(THREAD_CLASS, "stop?", thread_stop_p, 0);
    globals.define_builtin_func(THREAD_CLASS, "wakeup", thread_wakeup, 0);
    globals.define_builtin_func(THREAD_CLASS, "__wakeup_permit", thread_wakeup_permit, 0);
    globals.define_builtin_func(THREAD_CLASS, "__fiber_scheduler", thread_fiber_scheduler, 0);
    globals.define_builtin_func(THREAD_CLASS, "name", thread_name, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin("__fiber_local_table", thread_fiber_local_table, 1).private(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin("__thread_variables", thread_thread_variables, 1).private(),
    );
    globals.define_builtin_func(THREAD_CLASS, "priority", thread_priority, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin("__set_priority", thread_set_priority, 1).private(),
    );
    globals.define_builtin_func(THREAD_CLASS, "__group", thread_group, 0);
    globals.define_builtin_func(THREAD_CLASS, "__group=", thread_set_group, 1);
    globals.define_builtin_func(THREAD_CLASS, "__set_name", thread_set_name, 1);
    globals.define_builtin_func(THREAD_CLASS, "__spawn_location", thread_spawn_location, 0);
    globals.define_builtin_func(THREAD_CLASS, "report_on_exception", thread_report_on_exception, 0);
    globals.define_builtin_func(THREAD_CLASS, "report_on_exception=", thread_set_report_on_exception, 1);
    globals.define_builtin_func(THREAD_CLASS, "abort_on_exception", thread_abort_on_exception, 0);
    globals.define_builtin_func(THREAD_CLASS, "abort_on_exception=", thread_set_abort_on_exception, 1);
    globals.define_builtin_class_func(THREAD_CLASS, "report_on_exception", thread_class_report_on_exception, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "report_on_exception=", thread_class_set_report_on_exception, 1);
    globals.define_builtin_class_func(THREAD_CLASS, "abort_on_exception", thread_class_abort_on_exception, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "abort_on_exception=", thread_class_set_abort_on_exception, 1);
    globals.define_builtin_func(THREAD_CLASS, "run", thread_run, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin("raise", thread_raise, 0)
            .max(3)
            .kw(&["cause"])
            .kw_rest(),
    );
    globals.define_builtin_func(THREAD_CLASS, "kill", thread_kill, 0);
    globals.define_builtin_func(THREAD_CLASS, "exit", thread_kill, 0);
    globals.define_builtin_func(THREAD_CLASS, "terminate", thread_kill, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "kill", thread_class_kill, 1);
    globals.define_builtin_class_func(THREAD_CLASS, "exit", thread_class_exit, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "handle_interrupt", handle_interrupt, 1);
    globals.define_builtin(
        THREAD_CLASS,
        builtin("__uninterruptible", thread_uninterruptible, 0)
            .max(1)
            .class_method(),
    );
    globals.define_builtin_class_func(THREAD_CLASS, "__uninterruptible_begin", thread_uninterruptible_begin, 0);
    globals.define_builtin_class_func(THREAD_CLASS, "__uninterruptible_end", thread_uninterruptible_end, 0);
    globals.define_builtin(
        THREAD_CLASS,
        builtin("pending_interrupt?", class_pending_interrupt_p, 0)
            .max(1)
            .class_method(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin("pending_interrupt?", pending_interrupt_p, 0).max(1),
    );
}

/// Parse a `{Class => :immediate | :on_blocking | :never}` mask hash.
fn parse_interrupt_mask(
    globals: &mut Globals,
    hash: Value,
) -> Result<Vec<(Value, InterruptTiming)>> {
    let Some(h) = hash.try_hash_ty() else {
        return Err(MonorubyErr::argumenterr("unknown mask signature"));
    };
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
    let _ = globals;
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
) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let mask = parse_interrupt_mask(globals, lfp.arg(0))?;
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
) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let at_blocking = lfp.try_arg(0).map(|v| v.as_bool()).unwrap_or(false);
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

fn pending_filter(globals: &Globals, lfp: Lfp) -> Result<Option<Module>> {
    match lfp.try_arg(0) {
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
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let filter = pending_filter(globals, lfp)?;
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
) -> Result<Value> {
    let filter = pending_filter(globals, lfp)?;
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
fn thread_raise(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Same keyword layout as Kernel#raise: `cause:` at slot 3,
    // leftover keywords (kw_rest, slot 4) act as a trailing positional
    // Hash — while a literal positional `{cause: ...}` stays a
    // positional message argument (and TypeErrors after a String),
    // matching CRuby's keyword separation.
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
    let mut err = build_async_error(vm, globals, &args, cause_kwarg)?;
    // The cause comes from the *calling* context: with no explicit
    // `cause:`, the caller's `$!` (or its absence) is pinned here so
    // delivery in the target never picks up the target's own `$!`
    // (CRuby captures the cause in `rb_threadptr_raise`).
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
fn thread_class_kill(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let Some(target) = Thread::try_new(lfp.arg(0)) else {
        return Err(MonorubyErr::wrong_argument_type(
            &globals.store,
            lfp.arg(0),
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
fn thread_new(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _pc: BytecodePtr) -> Result<Value> {
    // Two-phase construction (CRuby): allocate an uninitialized shell,
    // dispatch #initialize (a subclass override runs and must reach the
    // native initialize below via super), then verify it did.
    let class_id = lfp.self_val().as_class_id();
    let obj = Thread::alloc(class_id, ThreadInner::shell());
    let args: Vec<Value> = lfp.arg(0).as_array().to_vec();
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
    let args = lfp.arg(0).as_array().to_vec();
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
/// creation), and the creating thread's priority and group, which a new
/// thread inherits (`thread_create_core`).
fn init_new_thread(vm: &mut Executor, globals: &Globals, thread: &mut Thread) {
    thread.report_on_exception = scheduler::default_report_on_exception();
    let creator = scheduler::current_thread(vm);
    thread.priority = creator.priority;
    thread.group = creator.group;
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
    let args = lfp.arg(0).as_array().to_vec();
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
fn thread_sleep_woken(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let woken = super::kernel::sleep_thread(vm, globals, Some(lfp.arg(0)))?;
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
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let dur = super::kernel::time_interval(vm, globals, lfp.arg(0))?;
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
fn thread_set_ignore_deadlock(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let v = lfp.arg(0);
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
    lfp: Lfp,
) -> Result<Option<std::time::Duration>> {
    use std::time::Duration;
    let v = match lfp.try_arg(0) {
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
fn thread_join(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = Thread::new(lfp.self_val());
    let timeout = join_timeout(vm, globals, lfp)?;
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
/// thread, `[]` for one not yet started. For the current thread the
/// live frame chain is walked (like `Kernel#caller`); for a parked
/// thread the frames come from its suspended executor, and for the
/// parked main thread from the scheduler's published main executor.
/// Native frames (e.g. the parked `TCPServer#accept`) render as
/// `<internal>:in 'label'` — mspec's TimeoutAction and specs that
/// match `/in 'accept'/` rely on the label being present.
#[monoruby_builtin]
fn thread_backtrace(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = Thread::new(lfp.self_val());
    match self_.state() {
        ThreadState::Dead => return Ok(Value::nil()),
        ThreadState::Created => return Ok(Value::array_from_vec(vec![])),
        _ => {}
    }
    let frames = if scheduler::current_thread(vm) == self_ {
        // Skip this builtin's own frame.
        super::kernel::collect_backtrace(globals, vm.cfp(), 1, None, 64, true)
    } else if let Some(exec) = self_.resume_exec {
        // SAFETY: we hold the GVL — a parked thread's executor is
        // quiescent until it gets the GVL back, so its frame chain cannot
        // change under us.
        let cfp = unsafe { exec.as_ref() }.cfp();
        super::kernel::collect_backtrace(globals, cfp, 0, None, 64, true)
    } else if self_ == scheduler::main_thread(vm)
        && let Some(exec) = scheduler::main_exec_ptr()
    {
        // Main without the GVL: its root executor is published whenever
        // it lets go of the lock.
        // SAFETY: as above — main is quiescent while we hold the GVL.
        let cfp = unsafe { exec.as_ref() }.cfp();
        super::kernel::collect_backtrace(globals, cfp, 0, None, 64, true)
    } else {
        // Runnable-but-not-current, waiting for the GVL with no context
        // published — report no frames rather than guess.
        vec![]
    };
    Ok(Value::array_from_vec(frames))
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
fn thread_set_name(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut thread = Thread::new(lfp.self_val());
    let name = lfp.arg(0);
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
fn thread_fiber_local_table(vm: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let thread = Thread::new(lfp.self_val());
    Ok(fiber_local_table(vm, thread, lfp.arg(0).as_bool()).unwrap_or_default())
}

/// `Thread#__thread_variables(create)`: the thread-variable Hash, made
/// on demand with *create*; nil when there is none.
#[monoruby_builtin]
fn thread_thread_variables(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut thread = Thread::new(lfp.self_val());
    if thread.thread_variables.is_none() && lfp.arg(0).as_bool() {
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
fn thread_set_priority(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let v = lfp.arg(0);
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
fn thread_set_group(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let g = lfp.arg(0);
    Thread::new(lfp.self_val()).group = Some(g);
    Ok(g)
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
fn thread_set_report_on_exception(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let v = lfp.arg(0);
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
fn thread_set_abort_on_exception(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let v = lfp.arg(0);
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
fn thread_class_set_report_on_exception(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let v = lfp.arg(0);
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
fn thread_class_set_abort_on_exception(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let v = lfp.arg(0);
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
mod tests {
    use crate::tests::*;

    #[test]
    fn thread_svar_scope_is_per_thread() {
        // A thread body owns its `$~` / `$1` / `$_`: the spawner's
        // values don't leak in, and the body's don't leak back out
        // (CRuby gives the new context its own root svar container).
        run_test(
            r#"
            "foo" =~ /(o+)/
            r = []
            t = Thread.new do
              r << ["initial", $~.to_a, $1]
              "bar" =~ /(a)/
              r << ["after-match", $~.to_a, $1]
              [1].each { "zzz" =~ /(z+)/ }
              r << ["after-nested-block", $1]
              r << ["in-method", (def __h; "q" =~ /(q)/; $1; end; __h)]
              r << ["after-method-call", $1]
            end
            t.join
            r << ["spawner-after-join", $~.to_a, $1]
            r
            "#,
        );
        // `$_` is scoped the same way (same container, index 1).
        run_test(
            r#"
            $_ = "main"
            t = Thread.new { $_ = "child"; $_ }
            v = t.value
            [v, $_]
            "#,
        );
        // Two threads started from the *same* proc still get separate
        // containers.
        run_test(
            r#"
            body = proc { "x#{Thread.current[:n]}" =~ /(x\d)/; $1 }
            a = Thread.new { Thread.current[:n] = 1; body.call }
            b = Thread.new { Thread.current[:n] = 2; body.call }
            [a.value, b.value].sort
            "#,
        );
    }

    #[test]
    fn thread_value_survives_a_collection_in_the_exit_hooks() {
        // The body's heap result is unrooted until the thread records it;
        // the exit hooks (`__unlock_on_exit`) run Ruby in between (#1880).
        run_test_once(
            r#"
            begin
              GC.stress = true
              a = Thread.new { "abc" + "d" }.value
              b = Thread.new { sleep 0.01; [1, "x" * 3] }.value
              m = Mutex.new
              c = Thread.new { m.lock; { k: "v" * 2 } }.value
              [a, b, c]
            ensure
              GC.stress = false
            end
            "#,
        );
    }

    #[test]
    fn thread_exception_survives_a_collection_in_the_exit_hooks() {
        // The body's terminating error is the only reference to its
        // exception object while the exit hooks run Ruby (#1880).
        run_test_once(
            r#"
            class E1880 < StandardError
              def initialize(tag) = (@tag = tag; super("boom " + tag))
              attr_reader :tag
            end
            def ret1880 = Thread.new { return "r" * 2 }
            begin
              Thread.report_on_exception = false
              GC.stress = true
              res = []
              begin
                Thread.new { raise E1880.new("t" * 3) }.join
              rescue E1880 => e
                res << [e.message, e.tag]
              end
              m = Mutex.new
              begin
                Thread.new { m.lock; raise E1880.new("u" * 3) }.value
              rescue E1880 => e
                res << [e.message, e.tag]
              end
              begin
                ret1880.value
              rescue LocalJumpError => e
                res << [e.message, e.exit_value, e.reason]
              end
              res
            ensure
              GC.stress = false
              Thread.report_on_exception = true
            end
            "#,
        );
    }

    #[test]
    fn thread_new_join_value() {
        run_test(r#"Thread.new { 42 }.value"#);
        run_test(
            r#"
            counter = [0]
            t = Thread.new { counter[0] += 1 }
            t.value
            counter[0]
            "#,
        );
        run_test_once(
            r#"
            t = Thread.new { 3 * 4 }
            [t.is_a?(Thread), t.value, t.join == t, t.alive?, t.status]
            "#,
        );
        run_test_once(r#"Thread.new(1, 2, 3) { |a, b, c| a + b + c }.value"#);
    }

    #[test]
    fn thread_concurrency_with_queue_like_handoff() {
        // Both threads make progress and join works.
        run_test_once(
            r#"
            order = []
            t = Thread.new { order << :thread }
            t.join
            order << :main
            order
            "#,
        );
        // The creator keeps running after Thread.new (#2345): the body
        // starts at the creator's first blocking call (here, the join).
        run_test_once(
            r#"
            order = []
            t = Thread.new { order << :thread }
            order << :main
            t.join
            order
            "#,
        );
        // ... so a thread can be set up before its body runs.
        run_test_once(
            r#"
            t = Thread.new { raise "boom" }
            t.report_on_exception = false
            [(t.join rescue $!.message), t.status]
            "#,
        );
        // Two threads interleave at sleep points.
        run_test_once(
            r#"
            log = []
            t1 = Thread.new { 3.times { |i| log << [:a, i]; sleep 0.01 } }
            t2 = Thread.new { 3.times { |i| log << [:b, i]; sleep 0.01 } }
            t1.join
            t2.join
            log.sort
            "#,
        );
    }

    #[test]
    fn thread_status_and_pass() {
        run_test_once(
            r#"
            t = Thread.new { sleep }
            Thread.pass while t.status != "sleep"
            st = t.status
            t.wakeup
            t.join
            [st, t.status, t.stop?, t.alive?]
            "#,
        );
        run_test_once(r#"Thread.pass"#);
        run_test_once(r#"[Thread.current == Thread.main, Thread.current.alive?]"#);
        run_test_once(r#"Thread.current.status"#);
        // `wakeup` on a thread that is not sleeping (here the caller
        // itself) does nothing and answers the thread.
        run_test_once(r#"Thread.current.wakeup.equal?(Thread.current)"#);
    }

    #[test]
    fn thread_backtrace_states() {
        // Live parked thread: an Array whose Ruby frames match CRuby's
        // (block in <main>); dead thread: nil; current thread: contains
        // the calling frame. Native frames render as <internal>:… in
        // monoruby, so compare only CRuby-portable properties.
        run_test_once(
            r#"
            res = []
            t = Thread.new { sleep }
            Thread.pass while t.status != "sleep"
            bt = t.backtrace
            res << bt.class.to_s
            res << bt.any? { |l| l.include?("block in <main>") }
            res << bt.any? { |l| l.include?("sleep") }
            t.kill
            t.join
            res << t.backtrace.inspect
            res << Thread.current.backtrace.any? { |l| l.include?("<main>") }
            res
            "#,
        );
        // The mspec TimeoutAction shape: a watchdog thread dumps
        // every thread's backtrace, including the parked main thread's.
        run_test_once(
            r#"
            res = nil
            watcher = Thread.new do
              res = Thread.list.map { |th| th.backtrace.class.to_s }
            end
            watcher.join
            res
            "#,
        );
    }

    #[test]
    fn thread_exception_propagates_on_join() {
        run_test(
            r#"
            t = Thread.new { raise ArgumentError, "boom" }
            begin
              t.join
              :no_error
            rescue ArgumentError => e
              e.message
            end
            "#,
        );
        run_test(
            r#"
            t = Thread.new { raise "boom" }
            Thread.pass until t.status.nil?
            [t.status, t.alive?]
            "#,
        );
    }

    #[test]
    fn thread_join_timeout() {
        run_test_once(
            r#"
            t = Thread.new { sleep }
            r = t.join(0.05)
            t.wakeup
            t.join
            [r, t.status]
            "#,
        );
    }

    #[test]
    fn thread_join_self_raises() {
        run_test_error(r#"Thread.current.join"#);
        run_test_error(r#"Thread.new"#);
    }

    #[test]
    fn thread_sleep_interleaves_with_main() {
        // The interleave is enforced by handshakes, not by racing two
        // timers: the old shape (`sleep 0.05` in the thread vs `sleep
        // 0.01` in main) flaked on loaded CI runners whenever either
        // side overslept past the other, on the CRuby reference run as
        // much as on monoruby. Reaching `status == "sleep"` proves the
        // first leg ran and the thread is parked; `v << 2` lands while
        // it sleeps (the property under test); `wakeup` resumes it
        // deterministically.
        run_test_once(
            r#"
            v = []
            t = Thread.new { v << 1; sleep; v << 3 }
            Thread.pass while t.status != "sleep"
            v << 2
            t.wakeup
            t.join
            v
            "#,
        );
        // A *timed* sleep expires on its own — no ordering asserted, so
        // no load sensitivity: `join` waits however long the runner
        // takes, and only the resumption is checked.
        run_test_once(
            r#"
            t = Thread.new { sleep 0.01; :woke }
            t.value
            "#,
        );
    }

    #[test]
    fn thread_body_bare_return_raises_localjumperror() {
        run_test(
            r#"
            begin
              Thread.new { return }.value
              :no_error
            rescue LocalJumpError
              :local_jump
            end
            "#,
        );
    }

    #[test]
    fn thread_current_and_locals() {
        run_test_once(
            r#"
            Thread.current[:k] = 42
            Thread.current.thread_variable_set(:tv, 7)
            [Thread.current[:k], Thread.current.thread_variable_get(:tv)]
            "#,
        );
    }

    #[test]
    fn thread_blocking_io_yields_to_scheduler() {
        // The copy_stream partial-read pattern: a thread copies into a
        // pipe while the main thread drains it one byte at a time.
        run_test_once(
            r#"
            from_out, from_in = IO.pipe
            to_out, to_in = IO.pipe
            from_in.write "1234"
            from_in.close
            th = Thread.new { IO.copy_stream(from_out, to_in) }
            copied = ""
            4.times { copied += to_out.read(1) }
            th.join
            copied
            "#,
        );
        // A thread parked in gets is fed by main.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.gets }
            Thread.pass while t.status != "sleep"
            w.puts "hello"
            t.value
            "#,
        );
        // Main parked in read is fed by a thread.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.02; w.write "x"; w.close }
            v = r.read
            t.join
            v
            "#,
        );
        // IO.select waits without blocking the writer thread.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.02; w.write "z" }
            ready = IO.select([r], nil, nil, 5)
            v = [ready[0][0] == r, r.read(1)]
            t.join
            v
            "#,
        );
        // Two threads ping-pong over a pair of pipes.
        run_test_once(
            r#"
            a_r, a_w = IO.pipe
            b_r, b_w = IO.pipe
            t = Thread.new { 3.times { v = a_r.gets.chomp; b_w.puts (v.to_i + 1).to_s } }
            res = []
            3.times { |i| a_w.puts (i*10).to_s; res << b_r.gets.chomp.to_i }
            t.join
            res
            "#,
        );
    }

    #[test]
    fn thread_blocking_io_midway_yields_to_scheduler() {
        // read(n) needing more bytes than the pipe holds: the reader
        // consumes the first chunk, parks *mid-operation*, and finishes
        // when the rest arrives (entry-only parking would block the
        // process here).
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.read(6) }
            w.write "abc"
            Thread.pass while t.status != "sleep"
            w.write "def"
            t.value
            "#,
        );
        // gets parking mid-line: the separator arrives after a partial
        // line was already consumed.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.gets }
            w.write "hel"
            Thread.pass while t.status != "sleep"
            w.write "lo\n"
            t.value
            "#,
        );
        // Slurping read (no length) across several chunks, then EOF.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.read }
            w.write "a" * 100
            Thread.pass while t.status != "sleep"
            w.write "b" * 100
            Thread.pass while t.status != "sleep"
            w.close
            t.value
            "#,
        );
        // A write larger than the pipe capacity: the writer parks
        // mid-write while main drains; nothing is lost or duplicated.
        run_test_once(
            r#"
            r, w = IO.pipe
            data = "xyz" * 70_000
            t = Thread.new { n = w.write(data); w.close; n }
            got = r.read
            [t.value, got.size, got == data]
            "#,
        );
        // readpartial parking mid-operation (needs at least one byte).
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.readpartial(10) }
            Thread.pass while t.status != "sleep"
            w.write "pq"
            t.value
            "#,
        );
        // An fd left non-blocking by read_nonblock: buffered reads on it
        // must still act blocking (CRuby waits instead of raising EAGAIN),
        // including with no other live threads.
        run_test_once(
            r#"
            r, w = IO.pipe
            a = r.read_nonblock(1, exception: false)
            w.write "hello"
            w.close
            [a, r.read]
            "#,
        );
        // Same, with the wait actually exercised: the reader parks on the
        // non-blocking fd until the writer thread supplies data.
        run_test_once(
            r#"
            r, w = IO.pipe
            a = r.read_nonblock(1, exception: false)
            t = Thread.new { sleep 0.02; w.write "k"; w.close }
            v = r.read
            t.join
            [a, v]
            "#,
        );
        // ... and with NO other live threads (the single-thread poll(2)
        // wait): the data is produced by a child process instead.
        run_test_once(
            r#"
            io = IO.popen("sleep 0.05; echo hi")
            a = io.read_nonblock(1, exception: false)
            v = io.gets
            io.close
            [a, v]
            "#,
        );
        // Writing to a popen'd child stdin past the pipe capacity: the
        // POLLOUT park resolves to the write-side fd (not the fd
        // `fileno` reports), while another thread stays live.
        run_test_once(
            r#"
            io = IO.popen("sleep 0.05; cat > /dev/null", "w")
            t = Thread.new { sleep 0.3 }
            n = io.write("x" * 200_000)
            io.close
            t.join
            n
            "#,
        );
        // gets with a multi-byte custom separator split across chunks
        // (the byte-at-a-time getline loop parks and re-reads pushback).
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.gets("!!") }
            w.write "ab!"
            Thread.pass while t.status != "sleep"
            w.write "!cd"
            v = t.value
            w.close
            [v, r.read]
            "#,
        );
        // Paragraph-mode gets parking mid-paragraph.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.gets("") }
            w.write "para\n"
            Thread.pass while t.status != "sleep"
            w.write "\nnext"
            t.value
            "#,
        );
    }

    #[test]
    fn thread_exception_forwarding_to_main() {
        // SystemExit escaping a thread is re-raised in the main thread
        // (CRuby: `exit` from a thread terminates the process through
        // main). Previously main slept forever and the scheduler's
        // deadlock detector aborted with an uncatchable FatalError —
        // which killed entire mspec runs at core/kernel/exit_spec.rb.
        run_test_once(
            r#"
            r = []
            ready = false
            t = Thread.new {
              Thread.pass until ready
              begin
                exit 42
              rescue SystemExit => e
                r << :in_thread
                raise e
              end
            }
            begin
              ready = true
              sleep
            rescue SystemExit
              r << :in_main
            end
            r << (begin; t.value; rescue SystemExit; :value_raises; end)
            r
            "#,
        );
        // Thread#abort_on_exception: the terminating exception is
        // forwarded to main (net-http's spec fixture server threads set
        // this; the method was missing entirely).
        run_test_once(
            r#"
            t = Thread.new { Thread.current.abort_on_exception = true; sleep 0.02; raise "boom" }
            v = begin
              sleep
            rescue => e
              e.message
            end
            t.join rescue nil
            [v, t.abort_on_exception]
            "#,
        );
        // Thread.abort_on_exception (the global default) does the same.
        run_test_once(
            r#"
            Thread.abort_on_exception = true
            t = Thread.new { sleep 0.02; raise ArgumentError, "global" }
            v = begin
              sleep
            rescue ArgumentError => e
              e.message
            end
            Thread.abort_on_exception = false
            t.join rescue nil
            [v, Thread.abort_on_exception]
            "#,
        );
    }

    #[test]
    fn thread_fd_waiters_not_starved_by_busy_threads() {
        // A busy thread that never blocks (only `Thread.pass`es) keeps the
        // ready queue non-empty forever; fd-parked threads must still be
        // woken when their fd becomes ready (issue #950: the scheduler
        // only polled fds in its idle branch, live-locking this pattern).
        run_test_once(
            r#"
            r, w = IO.pipe
            stop = false
            busy = Thread.new { Thread.pass until stop }
            t = Thread.new { r.read(2) }
            w.write "hi"
            v = t.value
            stop = true
            busy.join
            v
            "#,
        );
        // Main spinning in `Thread.pass while …` never reaches the
        // scheduler's idle branch either; fd waiters must be promoted
        // from the pass path too.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { r.read(2) }
            feeder = Thread.new { w.write "ok" }
            Thread.pass while t.alive?
            feeder.join
            t.value
            "#,
        );
    }

    #[test]
    fn queue_pop_timeout_validation() {
        // `timeout:` must be nil or Numeric. `false` in particular must
        // not be treated as "no timeout" — it used to fall through to the
        // unbounded park branch and block forever (deadlock FatalError in
        // ruby/spec shared/queue/deque.rb).
        run_test_once(
            r#"
            q = Thread::Queue.new
            r = []
            begin; q.pop(timeout: "1"); rescue TypeError => e; r << e.message; end
            begin; q.pop(timeout: false); rescue TypeError => e; r << e.message; end
            begin; q.pop(timeout: true); rescue TypeError => e; r << e.message; end
            begin; q.pop(true, timeout: 1); rescue ArgumentError => e; r << e.message; end
            begin; q.pop(timeout: :sym); rescue TypeError => e; r << e.message; end
            sq = Thread::SizedQueue.new(1)
            begin; sq.push(1, timeout: "1"); rescue TypeError => e; r << e.message; end
            class TimeoutConv; def to_f; 0.001; end; end
            class TimeoutBad; def to_f; "x"; end; end
            begin; q.pop(timeout: TimeoutBad.new); rescue TypeError => e; r << e.message; end
            q << 1
            r << q.pop(timeout: TimeoutConv.new)
            q << 2
            r << q.pop(timeout: 5)
            r
            "#,
        );
    }

    #[test]
    fn native_offload_flock_and_fifo() {
        // Kernel-blocking syscalls must hold up only the calling thread,
        // not the process (they run with the GVL released,
        // doc/threads.md §9). Both of these hang the whole
        // interpreter without it.
        run_test_once(
            r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_flock_test_#{Process.pid}")
            f1 = File.open(path, "w")
            f2 = File.open(path, "w")
            f1.flock(File::LOCK_EX)
            r = []
            t = Thread.new { f2.flock(File::LOCK_EX); r << :locked; f2.flock(File::LOCK_UN); :done }
            sleep 0.05
            r << t.alive?
            r << (r.include?(:locked) ? :early : :blocked_ok)
            f1.flock(File::LOCK_UN)
            r << t.value
            f1.close; f2.close; File.delete(path)
            r
            "#,
        );
        run_test_once(
            r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_fifo_test_#{Process.pid}")
            File.mkfifo(path)
            r = []
            t = Thread.new { File.open(path, "r") { |io| r << io.read } }
            sleep 0.05
            r << t.alive?
            File.open(path, "w") { |io| io.write "hi" }
            t.join
            File.delete(path)
            r
            "#,
        );
    }

    #[test]
    fn preempt_busy_main_lets_thread_run() {
        // Timeslice preemption: a busy-looping main thread must not
        // starve a runnable thread forever. This also probes the
        // JIT captured-local protocol: `done` is captured by the thread
        // block, so the loop condition must re-read the (heap) frame
        // slot every iteration — a stale register cache would spin
        // forever. Hangs without preemption.
        run_test(
            r#"
            done = false
            i = 0
            t = Thread.new { done = true }
            until done
              i += 1
            end
            t.join
            [done, i >= 0]
            "#,
        );
        // Float (xmm-cached) loop variant of the same pattern. The
        // do-while form guarantees at least one iteration, so the
        // assertion does not depend on whether the thread got scheduled
        // before the loop started.
        run_test(
            r#"
            stop = false
            t = Thread.new { stop = true }
            sum = 0.0
            begin
              sum += 1.0
            end until stop
            t.join
            [stop, sum >= 1.0]
            "#,
        );
    }

    #[test]
    fn preempt_kill_busy_thread() {
        // `Thread#kill` must reach a thread spinning in a loop that
        // never parks: the kill is delivered at the target's next
        // timeslice boundary. Hangs without preemption (the target
        // never yields, and pre-preemption main's `sleep` was never
        // woken because the busy thread kept the scheduler loop
        // dispatching it).
        run_test_once(
            r#"
            t = Thread.new { loop {} }
            sleep 0.05
            t.kill
            t.join
            [t.alive?, t.status]
            "#,
        );
    }

    #[test]
    fn preempt_sleeper_wakes_under_busy_main() {
        // A thread's expired `sleep` must be noticed even though main
        // never parks.
        run_test_once(
            r#"
            r = []
            t = Thread.new { sleep 0.05; r << :woke }
            x = 0
            x += 1 while r.empty?
            t.join
            [r, x >= 0]
            "#,
        );
    }

    #[test]
    fn thread_gc_while_main_parked_inside_fiber() {
        // Main parks *inside a fiber* (`sleep` in an Enumerator body); a
        // thread then runs and triggers GC. The scheduler used to
        // publish the parking (fiber) executor as `main_exec`, so the GC
        // marked only the fiber's frame chain — every object referenced
        // solely from the main thread's root frames (here `arr`, and the
        // Enumerator itself) was freed and later used: a use-after-free
        // that killed full ruby/spec core runs.
        // `arr` must live in a frame that is NOT on the fiber block's
        // lexical outer chain (the outer chain is marked through the
        // fiber's own frames); only the cfp chain of the main root
        // executor reaches it.
        run_test_once(
            r#"
            def make_enum
              Enumerator.new { |y| sleep 0.05; y << :done }
            end

            def hold_and_wait(e)
              arr = Array.new(64) { |i| [i, i.to_s] }
              v = e.next
              [v, arr.all? { |a| a[0] == a[1].to_i }, arr.size]
            end

            t = Thread.new { 20.times { GC.start; Thread.pass } }
            r = hold_and_wait(make_enum)
            t.join
            r
            "#,
        );
    }

    #[test]
    fn thread_block_param_of_cross_thread_frame() {
        // Reading a `&block` parameter (lazily materialized by monoruby)
        // from inside a thread: the parameter's lexical home is a
        // heap-promoted frame owned by the *main* thread's frame chain.
        // Used to abort the whole process on `parent_fiber.unwrap()` while
        // searching the thread's own chain for it (issue #950).
        run_test_once(
            r#"
            def go(&block)
              t = Thread.new { block.call { :x } }
              t.value
            end
            go { |&pause| pause.call }
            "#,
        );
        // The ruby/spec kernel_raise pattern that surfaced it: Thread#raise
        // into a thread parked via a block-provided pause, then join.
        run_test_once(
            r#"
            class BlockRaiser
              def self.raise_in_thread(*args, &block)
                t = Thread.new do
                  Thread.current.report_on_exception = false
                  if block_given?
                    block.call do
                      sleep
                    end
                  else
                    sleep
                  end
                end
                Thread.pass until t.stop?
                t.raise(*args)
                begin
                  t.join
                ensure
                  t.kill if t.alive?
                  Thread.pass while t.alive?
                end
              end
            end
            begin; raise "raised"; rescue => e; end
            begin
              BlockRaiser.raise_in_thread(e) { |&pause| pause.call }
            rescue => reraised
            end
            [reraised.class, reraised == e]
            "#,
        );
    }

    #[test]
    fn thread_handle_interrupt_masking() {
        // Shared driver mirroring ruby/spec's handle_interrupt fixture:
        // raise into a thread inside a handle_interrupt block, observe
        // whether it fires inside (:interrupted) or at exit (:deferred).
        const DRIVER: &str = r#"
            def run_masked(timing, blocking = true)
              klass = Class.new(RuntimeError)
              pad = []
              in_hi = Queue.new
              cont = Queue.new
              th = Thread.new do
                begin
                  Thread.handle_interrupt(klass => timing) do
                    begin
                      in_hi << true
                      if blocking
                        Thread.pass
                        cont.pop
                      else
                        begin
                          cont.pop(true)
                        rescue ThreadError
                          Thread.pass
                          retry
                        end
                      end
                    rescue klass
                      pad << :interrupted
                    end
                  end
                rescue klass
                  pad << :deferred
                end
              end
              in_hi.pop
              Thread.pass while blocking && !th.stop?
              th.raise klass, "interrupt"
              cont << true
              th.join
              pad
            end
        "#;
        run_test_once(&format!("{DRIVER}\nrun_masked(:never)"));
        run_test_once(&format!("{DRIVER}\nrun_masked(:on_blocking)"));
        // Thread.pass is NOT a blocking call: :on_blocking defers when
        // the block never really blocks.
        run_test_once(&format!("{DRIVER}\nrun_masked(:on_blocking, false)"));
        run_test_once(&format!("{DRIVER}\nrun_masked(:immediate)"));
        // Entry delivery: unmasking with pending interrupts fires them
        // before the block runs; pending_interrupt? reflects the queue.
        run_test_once(
            r#"
            Thread.handle_interrupt(RuntimeError => :never) do
              current = Thread.current
              Thread.new { current.raise "interrupt immediate" }.join
              a = Thread.pending_interrupt?
              b = begin
                Thread.handle_interrupt(RuntimeError => :immediate) { :not_reached }
              rescue RuntimeError => e
                e.message
              end
              [a, b, Thread.pending_interrupt?]
            end
            "#,
        );
        // Class-filtered pending_interrupt? and hierarchy matching.
        run_test_once(
            r#"
            Thread.handle_interrupt(StandardError => :never) do
              current = Thread.current
              Thread.new { current.raise ArgumentError, "x" }.join
              r = [Thread.pending_interrupt?, Thread.pending_interrupt?(ArgumentError),
                   Thread.pending_interrupt?(TypeError)]
              begin
                Thread.handle_interrupt(Exception => :immediate) {}
              rescue ArgumentError
                r << :fired
              end
              r
            end rescue nil
            "#,
        );
        // Invalid mask arguments.
        run_test_error(r#"Thread.handle_interrupt(RuntimeError => :sometimes) {}"#);
        run_test_error(r#"Thread.handle_interrupt(1 => :never) {}"#);
    }

    #[test]
    fn thread_io_select_edges() {
        // Timeout expiry with live threads returns nil.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.2 }
            v = IO.select([r], nil, nil, 0.02)
            t.kill; t.join
            v.inspect
            "#,
        );
        // Write-ready set while another thread is alive.
        run_test_once(
            r#"
            r, w = IO.pipe
            t = Thread.new { sleep 0.2 }
            ready = IO.select(nil, [w], nil, 5)
            t.kill; t.join
            ready[1][0] == w
            "#,
        );
        // #to_io conversion of non-IO entries.
        run_test_once(
            r#"
            r, w = IO.pipe
            w.write "x"
            box = Object.new
            box.define_singleton_method(:to_io) { r }
            t = Thread.new { sleep 0.2 }
            ready = IO.select([box], nil, nil, 5)
            t.kill; t.join
            ready[0][0] == box
            "#,
        );
        // All-empty select parks with status "sleep" until killed.
        run_test_once(
            r#"
            t = Thread.new { IO.select(nil, nil, nil, nil) }
            Thread.pass while t.status && t.status != "sleep"
            st = t.status
            t.kill
            t.join
            [st, t.status]
            "#,
        );
        // Enormous timeouts must not overflow (treated as forever).
        run_test_once(
            r#"
            t = Thread.new { IO.select(nil, nil, nil, 2**62) }
            Thread.pass while t.status && t.status != "sleep"
            t.kill
            t.join
            t.status
            "#,
        );
        run_test_once(
            r#"
            t = Thread.new { sleep(2**62) }
            Thread.pass while t.status && t.status != "sleep"
            t.kill
            t.join
            t.status
            "#,
        );
    }

    #[test]
    fn thread_kill_semantics() {
        // kill runs ensure clauses, is not rescuable, dies cleanly.
        run_test_once(
            r#"
            r = []
            t = Thread.new { begin; sleep; rescue Exception => e; r << e.class; ensure; r << :ensure; end }
            Thread.pass while t.status != "sleep"
            t.kill
            t.join
            [r, t.status, t.alive?]
            "#,
        );
        // Killing a just-created thread: whether the body ran before the
        // kill is scheduling-dependent (in CRuby too, and under
        // preemption here), so assert only the convergent facts.
        run_test_once(
            r#"
            t = Thread.new { :body }
            t.kill
            t.join
            [t.status, t.alive?]
            "#,
        );
        // Thread.exit kills the current thread mid-body.
        run_test_once(
            r#"
            r = []
            t = Thread.new { r << 1; Thread.exit; r << 2 }
            t.join
            [r, t.status]
            "#,
        );
        // killing a dead thread is a no-op returning the thread.
        run_test_once(
            r#"
            t = Thread.new { :x }
            t.join
            [t.kill == t, Thread.kill(t) == t]
            "#,
        );
        // Thread.kill takes a Thread only.
        run_test_once(
            r#"
            [1, nil, Object.new].map { |x| (Thread.kill(x) rescue [$!.class, $!.message]) }
            "#,
        );
    }

    #[test]
    fn thread_run_and_pending_interrupt_of_another_thread() {
        run_test_once(
            r#"
            r = []
            t = Thread.new { sleep }
            sleep 0.01 until t.stop?
            r << t.pending_interrupt?
            t.kill
            t.join
            t = Thread.new { Thread.stop; :woke }
            sleep 0.01 until t.stop?
            r << (t.run == t) << t.value
            r
            "#,
        );
    }

    #[test]
    fn thread_raise_semantics() {
        run_test_once(
            r#"
            t = Thread.new { begin; sleep; rescue ArgumentError => e; e.message; end }
            Thread.pass while t.status != "sleep"
            t.raise(ArgumentError, "boom")
            t.value
            "#,
        );
        // raise with a plain string -> RuntimeError; uncaught -> join re-raises.
        run_test(
            r#"
            t = Thread.new { sleep }
            t.report_on_exception = false
            Thread.pass while t.status != "sleep"
            t.raise("bang")
            begin
              t.join
              :no_error
            rescue RuntimeError => e
              e.message
            end
            "#,
        );
        // kill during ConditionVariable#wait re-locks then unlocks via ensure.
        run_test_once(
            r#"
            m = Mutex.new
            cv = ConditionVariable.new
            t = Thread.new { m.synchronize { cv.wait(m) } }
            Thread.pass while t.status != "sleep"
            t.kill
            t.join
            [t.status, m.locked?]
            "#,
        );
        // raise on the current thread raises in place.
        run_test(
            r#"
            begin
              Thread.current.raise(ArgumentError, "self")
            rescue ArgumentError => e
              e.message
            end
            "#,
        );
    }

    #[test]
    fn mutex_lock_unlock_contention() {
        run_test_once(
            r#"
            m = Mutex.new
            counter = 0
            ts = 4.times.map do
              Thread.new { 50.times { m.synchronize { c = counter; sleep 0.0001; counter = c + 1 } } }
            end
            ts.each(&:join)
            counter
            "#,
        );
        run_test_once(
            r#"
            m = Mutex.new
            r = [m.locked?, m.try_lock, m.locked?, m.owned?, m.try_lock]
            m.unlock
            r << m.locked?
            begin; m.unlock; rescue ThreadError; r << :not_locked; end
            m.lock
            begin; m.lock; rescue ThreadError; r << :recursive; end
            m.unlock
            r
            "#,
        );
        run_test_once(
            r#"
            m = Mutex.new
            slept = false
            t = Thread.new { m.synchronize { m.sleep(0.01); slept = m.owned? } }
            t.join
            [slept, m.locked?]
            "#,
        );
    }

    #[test]
    fn queue_producer_consumer() {
        run_test_once(
            r#"
            q = Queue.new
            prod = Thread.new { 5.times { |i| q.push i }; q.close }
            out = []
            while v = q.pop
              out << v
            end
            prod.join
            [out, q.closed?, q.pop]
            "#,
        );
        run_test_once(
            r#"
            q = Queue.new
            r = [q.pop(timeout: 0.02)]
            begin; q.pop(true); rescue ThreadError; r << :empty; end
            q.push 1
            q.close
            begin; q.push 2; rescue ClosedQueueError; r << :closed; end
            r << q.pop << q.pop
            r
            "#,
        );
        run_test_once(
            r#"
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass until q.num_waiting == 1
            q.push :v
            [t.value, q.num_waiting]
            "#,
        );
    }

    #[test]
    fn sized_queue_backpressure() {
        run_test_once(
            r#"
            q = SizedQueue.new(2)
            pushed = 0
            t = Thread.new { 5.times { |i| q.push(i); pushed += 1 } }
            Thread.pass until q.num_waiting == 1
            first = pushed
            3.times { q.pop }
            t.join
            [q.max, first, pushed, q.size]
            "#,
        );
        run_test_once(
            r#"
            begin; SizedQueue.new(0); rescue ArgumentError; :nonpositive; end
            "#,
        );
    }

    #[test]
    fn condition_variable_wait_signal() {
        run_test_once(
            r#"
            m = Mutex.new
            cv = ConditionVariable.new
            log = []
            t = Thread.new do
              m.synchronize { log << :waiting; cv.wait(m); log << :woken; m.owned? }
            end
            Thread.pass until m.synchronize { log.include?(:waiting) }
            m.synchronize { cv.signal }
            [t.value, log]
            "#,
        );
        run_test_once(
            r#"
            m = Mutex.new
            cv = ConditionVariable.new
            woken = 0
            ts = 3.times.map { Thread.new { m.synchronize { cv.wait(m); woken += 1 } } }
            Thread.pass until ts.all? { |t| t.status == "sleep" }
            m.synchronize { cv.broadcast }
            ts.each(&:join)
            woken
            "#,
        );
        run_test_once(
            r#"
            m = Mutex.new
            cv = ConditionVariable.new
            m.synchronize { cv.wait(m, 0.02) }
            :timeout_ok
            "#,
        );
    }

    /// `Thread::Mutex#sleep` answers nil when its timeout ran out and the
    /// seconds slept when the sleeper was woken; `ConditionVariable#wait`
    /// answers whatever `sleep` on its argument did. (This is what tells
    /// `MonitorMixin::ConditionVariable#wait` true from false, #1927.)
    #[test]
    fn mutex_sleep_and_condvar_wait_results() {
        run_test_once(
            r#"
            res = []
            m = Thread::Mutex.new
            cv = Thread::ConditionVariable.new
            res << m.synchronize { m.sleep(0.01) }
            res << m.synchronize { m.sleep(0) }
            res << m.synchronize { m.sleep(1.2r / 100) }
            res << m.synchronize { cv.wait(m, 0.01) }
            res << m.synchronize { cv.wait(m, 0) }
            res << (th = Thread.new { m.synchronize { m.sleep } }; Thread.pass until th.status == "sleep"; th.wakeup; th.value)
            res << (th = Thread.new { m.synchronize { m.sleep(5) } }; Thread.pass until th.status == "sleep"; th.wakeup; th.value)
            res << (th = Thread.new { m.synchronize { cv.wait(m) } }; Thread.pass until th.status == "sleep"; m.synchronize { cv.signal }; th.value)
            res << (th = Thread.new { m.synchronize { cv.wait(m, 5) } }; Thread.pass until th.status == "sleep"; m.synchronize { cv.signal }; th.value)
            res << (th = Thread.new { m.synchronize { cv.wait(m, 5) } }; Thread.pass until th.status == "sleep"; th.wakeup; th.value)
            o = Object.new
            def o.sleep(t) = [:slept, t]
            res << [cv.wait(o, 0.01), cv.wait(o)]
            res << [m.locked?, sleep(0.01), sleep(0.001r)]
            res
            "#,
        );
    }

    /// `Monitor` (the fuller set is tests/monitor.rs): other threads are
    /// kept out, a timed `wait` answers false and a signaled
    /// one true, each with the monitor held again.
    #[test]
    fn monitor_excludes_and_waits() {
        run_test_once(
            r#"
            require "monitor"
            m = Monitor.new
            c = m.new_cond
            inside = overlap = total = 0
            work = -> {
              100.times do
                m.synchronize do
                  inside += 1
                  overlap += 1 if inside > 1
                  Thread.pass
                  m.synchronize { total += 1 }
                  inside -= 1
                end
              end
            }
            ts = 3.times.map { Thread.new(&work) }
            work.call
            ts.each(&:join)
            timed = m.synchronize { [c.wait(0.01), m.mon_owned?] }
            log = []
            th = Thread.new { m.synchronize { log << :w; [c.wait, c.wait(5), m.mon_owned?] } }
            Thread.pass until log.first == :w && th.status == "sleep"
            m.synchronize { c.signal }
            Thread.pass until th.status == "sleep"
            m.synchronize { c.broadcast }
            [overlap, total, inside, timed, th.value, m.mon_locked?]
            "#,
        );
    }

    #[test]
    fn thread_fiber_yield_at_thread_root_errors() {
        // Fiber.yield at a thread root has no parent fiber: FiberError,
        // exactly like at the main fiber.
        run_test(
            r#"
            t = Thread.new { Fiber.yield rescue $!.class.to_s }
            t.value
            "#,
        );
    }

    #[test]
    fn thread_nested_fiber_inside_thread() {
        // A fiber created inside a thread keeps its own resume chain
        // across GVL handoffs.
        // NOTE: resume(arg) with a one-param fiber block hits a
        // pre-existing (master) destructure bug, so this test passes the
        // value through the yield instead.
        run_test_once(
            r#"
            t = Thread.new do
              f = Fiber.new { Fiber.yield 1; :done }
              a = f.resume
              sleep 0.01
              b = f.resume
              [a, b]
            end
            t.value
            "#,
        );
    }

    #[test]
        fn thread_new_initialize_protocol() {
        // Thread.new dispatches #initialize (subclass overrides run and
        // must reach super); missing super or block raise ThreadError;
        // re-initializing a live thread raises; Thread#to_s carries the
        // block's file:line; fiber-locals are per-fiber.
        run_test_once(
            r##"
            r = []
            arr = []
            sub = Class.new(Thread) do
              def initialize(a); a << :init; super() { a << :body }; end
            end
            st = sub.new(arr); st.join
            r << arr << (st.class == sub)
            noinit = Class.new(Thread) { def initialize; end }
            r << (begin; noinit.new; rescue ThreadError; :uninitialized; end)
            r << (begin; Thread.new; rescue ThreadError => e; e.message; end)
            q = Thread::Queue.new
            th = Thread.new { q.pop }
            r << (begin; th.instance_eval { initialize {} }; rescue ThreadError; :already; end)
            q.push(nil); th.join
            r << !!(Thread.new {}.tap(&:join).to_s =~ /\A#<Thread:0x[0-9a-f]+ .*:\d+ (run|dead)>\z/)
            Thread.current[:fl] = 1
            f = Fiber.new { Thread.current[:fl] = 2; Thread.current[:fl] }
            r << f.resume
            r << Thread.current[:fl]
            r
            "##,
        );
    }

    #[test]
    fn thread_raise_same_thread_matrix() {
        run_test_once(
            r##"
            def t; yield; rescue Exception => e; [e.class.to_s, e.message[0, 50], (e.cause && e.cause.class.to_s)]; end
            r = []
            r << t { Thread.current.raise }
            r << t { begin; raise "orig"; rescue; Thread.current.raise; end }
            r << t { Thread.current.raise("msg", "extra") }[0]
            o = Object.new
            def o.exception(*a); StandardError.new(a.inspect); end
            r << t { Thread.current.raise(o, "foo") }
            b = Object.new
            def b.exception(*a); "notex"; end
            r << t { Thread.current.raise(b) }[0..1]
            r << t { Thread.current.raise(RuntimeError, "m", cause: TypeError.new("c")) }
            r << t { Thread.current.raise(cause: TypeError.new("c")) }[0..1]
            r << (begin; Thread.current.raise(RuntimeError, "m", ["bt.rb:9"]); rescue => e; e.backtrace; end)
            r
            "##,
        );
    }

    #[test]
    fn thread_cross_thread_raise_stays_in_caller() {
        // A raise inside a Ruby-implemented Thread instance method must
        // surface in the *caller*, not be queued into the receiver thread
        // (a bare `raise` there would dispatch to the async Thread#raise
        // since `self` is the receiver Thread — see builtins/thread.rb).
        run_test_once(
            r##"
            q = Thread::Queue.new
            th = Thread.new { q.pop }
            r = []
            begin; th.thread_variable_get(123); rescue TypeError => e; r << e.message; end
            begin; th.fetch(:cat); rescue KeyError => e; r << e.class.to_s; end
            begin; th.priority = Object.new; rescue TypeError => e; r << e.message; end
            begin; th.name = 123; rescue TypeError => e; r << e.message; end
            begin; th.name = "a\0b"; rescue ArgumentError => e; r << e.message; end
            q.push(nil); th.join
            r << th.status.inspect
            r
            "##,
        );
    }

    #[test]
    fn thread_aliases_and_limits() {
        run_test(
            r#"[Thread.instance_method(:terminate) == Thread.instance_method(:kill),
                Thread.instance_method(:exit) == Thread.instance_method(:kill),
                Thread.method(:fork) == Thread.method(:start),
                Thread::Backtrace.limit]"#,
        );
        // Thread.start / .fork queue the body directly (no #initialize)
        // and forward arguments; to_s carries the spawn site.
        run_test_once(
            r#"
            a = Thread.start(1, 2) { |x, y| x + y }.value
            b = Thread.fork { :forked }.value
            c = !!(Thread.start {}.tap(&:join).to_s =~ /:\d+ (run|dead)>\z/)
            [a, b, c]
            "#,
        );
        // Thread.allocate: allocator undefined (TypeError); Thread.start
        // without a block: ArgumentError (unlike Thread.new's ThreadError).
        run_test_error(r#"Thread.allocate"#);
        run_test_error(r#"Thread.start"#);
        run_test_error(r#"Thread.new"#);
    }

    #[test]
    fn thread_variable_set_nil_removes() {
        // Assigning nil makes thread_variable? false while the key stays
        // listed in #thread_variables (CRuby); false is a real value.
        run_test_once(
            r#"
            t = Thread.new {}.join
            t.thread_variable_set(:a, 1)
            t.thread_variable_set(:a, nil)
            t.thread_variable_set(:b, false)
            [t.thread_variable?(:a), t.thread_variable?(:b), t.thread_variables, t.thread_variable_get(:a)]
            "#,
        );
    }

    #[test]
    fn thread_raise_async_protocol() {
        // Async Thread#raise argument protocol: Hash messages, the
        // caller-context cause, and the two-sided #exception dispatch
        // (once in the caller with the message, once in the target
        // with no arguments).
        run_test_once(
            r#"
            r = []
            de = Class.new(StandardError) { attr_reader :data; def initialize(d); @data = d; end }
            t = Thread.new { Thread.current.report_on_exception = false; sleep }
            Thread.pass until t.stop?
            t.raise(de, {data: 42})
            begin; t.join; rescue Exception => e; r << [e.class.equal?(de), e.data]; end
            t2 = Thread.new { Thread.current.report_on_exception = false; sleep }
            Thread.pass until t2.stop?
            begin
              raise "ctx"
            rescue => ctx
              t2.raise(RuntimeError, "async")
            end
            begin; t2.join; rescue => e; r << [e.message, e.cause && e.cause.message]; end
            cls = Class.new(Exception) do
              attr_accessor :log
              def initialize(*a); @log = []; super; end
              def exception(*a); @log << [Thread.current == Thread.main, a]; super; end
            end
            exc = cls.new
            t3 = Thread.new { Thread.current.report_on_exception = false; begin; sleep; rescue Exception => e; e; end }
            Thread.pass until t3.stop?
            t3.raise exc, "both"
            v = t3.value
            r << [exc.log, v.class.equal?(cls), v.message, v.equal?(exc)]
            r
            "#,
        );
    }

    #[test]
    fn thread_kill_aborting_status() {
        // A killed thread reports "aborting" from inside its ensure
        // clauses while running, and false once dead; a queued kill on
        // a parked thread still reports "sleep" from outside.
        run_test_once(
            r#"
            r = []
            q = []
            t = Thread.new { begin; q << 1; sleep; ensure; q << Thread.current.status; end }
            Thread.pass until t.stop?
            r << t.status
            t.kill
            t.join
            r << q.last << t.status
            r
            "#,
        );
    }

    #[test]
    fn thread_report_on_exception_format() {
        // The report goes through the (replaceable) $stderr in regular
        // backtrace order: header line mirroring Thread#inspect, then
        // `frame: message (Class)`, then `	from frame` lines. Only
        // structural properties are compared — frame labels differ
        // from CRuby's in block-nesting detail.
        run_test_once(
            r##"
            require 'stringio'
            orig = $stderr
            $stderr = StringIO.new
            t = Thread.new { Thread.pass; raise "boom" }
            begin; t.join; rescue; end
            Thread.pass
            s = $stderr.string
            $stderr = orig
            lines = s.lines
            [lines[0].include?(" terminated with exception (report_on_exception is true):"),
             lines[0].start_with?("#<Thread:0x"),
             (lines[1] =~ /:\d+:in '/ ? true : false),
             lines[1].include?("boom (RuntimeError)")]
            "##,
        );
    }

    #[test]
    fn thread_backtrace_parked_in_builtin_ruby() {
        // A thread parked inside a method of builtins/*.rb (`Queue#pop`
        // ends in the native `Thread.__stop`): the `__` helper has no
        // frame, and no frame shows a builtins path — they are at the
        // caller's line, as CRuby shows its C methods. (The steps between
        // are Ruby here and C in CRuby, so only these properties compare.)
        run_test_once(
            r#"
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass while t.status != "sleep"
            bt = t.backtrace
            locs = t.backtrace_locations
            t.kill
            t.join
            [
              bt.none? { |l| l.include?("__stop") || l.include?("<internal") },
              bt.last(2).map { |l| l[/in '.*'/] },
              locs.map(&:lineno).uniq.size,
            ]
            "#,
        );
    }

    #[test]
    fn thread_backtrace_locations_first_frame() {
        // The receiver's own #backtrace_locations call is the first
        // location, rendered at its call site; [1..] matches
        // caller_locations(0..). each_caller_location yields exactly
        // caller_locations, supports break, and validates its
        // arguments.
        run_test_once(
            r#"
            r = []
            def tbl_probe
              locs = Thread.current.backtrace_locations(0..1)
              [locs[0].label, locs[0].lineno, locs[1].label]
            end
            first, line, second = tbl_probe
            r << first << second
            def tbl_cmp
              a = Thread.current.backtrace_locations(1..-1).map(&:to_s)
              b = caller_locations(0..-1).map(&:to_s)
              a == b
            end
            r << tbl_cmp
            def tbl_each
              ar = []
              Thread.each_caller_location { |l| ar << l }
              [ar.map(&:to_s) == caller_locations.map(&:to_s), ar[0].class.to_s]
            end
            r << tbl_each
            broke = []
            i = 0
            res = Thread.each_caller_location { |l| broke << l; i += 1; break :stopped if i == 1 }
            r << (res == :stopped || res.nil?)
            def tbl_no_block
              Thread.each_caller_location
            rescue LocalJumpError => e
              e.message
            end
            r << tbl_no_block
            r
            "#,
        );
    }

    #[test]
    fn thread_to_s_location_and_encoding() {
        run_test_once(
            r#"
            t = Thread.new { "x" }
            t.join
            s = t.to_s
            r = [s.encoding.to_s, (s =~ /^#<Thread:0x\h+ .+:\d+ \w+>$/ ? true : false)]
            t2 = Thread.new { "x" }.join
            t2.name = "平仮名"
            r << t2.to_s.include?("@平仮名") << t2.to_s.encoding.to_s
            r
            "#,
        );
    }

    #[test]
    fn mutex_synchronize_release_is_uninterruptible() {
        // A `Mutex#synchronize` unwound by an asynchronous raise must
        // still release the mutex — including when the *next* raise in
        // the stream lands inside the ensure that does the releasing.
        // It used to abandon the mutex there, and the same thread's
        // next `lock` on it then reported "deadlock; recursive locking"
        // against itself. Shaped after
        // `core/mutex/lock_spec.rb`'s "does not raise deadlock if a
        // fiber's attempt to lock was interrupted".
        run_test_once(
            r#"
            lock = Mutex.new
            errs = []
            t2 = nil
            t1 = Thread.new do
              loop do
                sleep 0.001
                t2.raise if t2
              end
            end
            t2 = Thread.new do
              10.times do
                Fiber.new do
                  begin
                    loop { lock.synchronize {} }
                  rescue RuntimeError
                  rescue ThreadError => e
                    errs << e.message
                  end
                end.resume
                Fiber.new do
                  begin
                    lock.synchronize {}
                  rescue ThreadError => e
                    errs << e.message
                  end
                end.resume
              rescue RuntimeError
                retry
              end
            end
            t2.join
            t1.kill
            t1.join
            errs
            "#,
        );
    }

    #[test]
    fn on_blocking_interrupt_ignores_a_non_blocking_pop() {
        // `Queue#pop(true)` on an empty queue is a `Mutex#synchronize`
        // that raises `ThreadError` without ever parking, so it is not
        // a blocking call and an interrupt masked `:on_blocking` must
        // stay deferred across it — the release inside `synchronize`'s
        // ensure runs uninterruptibly, but that is an implementation
        // detail and not a delivery point of its own.
        // (`core/thread/handle_interrupt_spec.rb`, the `:on_blocking`
        // non-blocking half.)
        run_test_once(
            r#"
            r = []
            q = Queue.new
            ready = Queue.new
            t = Thread.new do
              begin
                Thread.handle_interrupt(RuntimeError => :on_blocking) do
                  begin
                    ready << true
                    begin
                      q.pop(true)
                    rescue ThreadError
                      Thread.pass
                      retry
                    end
                  rescue RuntimeError
                    r << :interrupted
                  end
                end
              rescue RuntimeError
                r << :deferred
              end
            end
            ready.pop
            t.raise RuntimeError, "interrupt"
            q << true
            t.join
            r
            "#,
        );
    }

    #[test]
    fn thread_killed_or_raised_before_it_starts() {
        // A kill / raise queued on a thread whose body has not run yet
        // decides how the thread dies (FIFO); the spawner still holds the
        // GVL when it queues them.
        run_test_once(
            r#"
            r = []
            t = Thread.new { sleep }
            t.kill
            t.join
            r << t.status << t.alive?
            t2 = Thread.new { sleep }
            t2.raise(ArgumentError, "before start")
            begin
              t2.join
            rescue ArgumentError => e
              r << e.message
            end
            r << t2.status
            r
            "#,
        );
    }

    /// `native_thread_id` is the kernel thread's id: an Integer while
    /// the thread is alive, nil once it is dead.
    #[test]
    fn native_thread_id_is_the_kernel_thread() {
        run_test_once(
            r#"
            t = Thread.new { sleep }
            Thread.pass until t.status == "sleep"
            a = [Thread.current.native_thread_id.is_a?(Integer), t.native_thread_id.is_a?(Integer)]
            t.kill
            t.join
            a << t.native_thread_id
            "#,
        );
        // Each thread has a kernel thread of its own.
        run_test_once(
            r#"
            t = Thread.new { sleep }
            Thread.pass until t.status == "sleep"
            r = t.native_thread_id != Thread.current.native_thread_id
            t.kill
            t.join
            r
            "#,
        );
    }

    /// `Thread#name=` names the kernel thread too, cut to 15 bytes, and
    /// nil names it "" (#2431); a thread named before its body runs
    /// takes the name when it does, and an unnamed one is named after
    /// the body block's location (`basename:line`).
    #[cfg(target_os = "linux")]
    #[test]
    fn thread_name_names_the_kernel_thread() {
        run_test_once(
            r#"
            def comm(t) = File.read("/proc/self/task/#{t.native_thread_id}/comm").chomp
            r = []
            t = Thread.new { sleep }
            Thread.pass until t.status == "sleep"
            r << comm(t).match?(/\A[^\/]+:\d+\z/)
            t.name = "worker 001"
            r << comm(t)
            t.name = "a-very-long-thread-name-here"
            r << comm(t)
            t.name = nil
            r << comm(t)
            t.name = "あいうえおか"
            r << comm(t).b
            u = Thread.new { Thread.current.name = "self-named"; sleep }
            Thread.pass until u.status == "sleep"
            r << comm(u)
            q = Queue.new
            v = Thread.new { q.pop; sleep }
            v.name = "pre"
            q << 1
            Thread.pass until v.status == "sleep"
            r << comm(v)
            [t, u, v].each { it.kill; it.join }
            v.name = "dead"
            r << v.name
            r
            "#,
        );
    }

    /// A fork child is a new process, and the forking thread is its
    /// only (main) thread: its id is the child's pid (Linux tids).
    #[cfg(target_os = "linux")]
    #[test]
    fn a_fork_child_reports_its_own_kernel_thread() {
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              w.syswrite((Thread.current.native_thread_id == Process.pid).to_s)
              exit!(0)
            end
            w.close
            s = r.read
            Process.wait(pid)
            s
            "#,
        );
    }

    #[test]
    fn threads_left_running_are_killed_at_exit() {
        // The program ends with one thread parked forever and one that
        // already finished: `terminate_all` kills the first (its ensure
        // clause runs) and reaps the second.
        run_test_once(
            r#"
            done = Thread.new { 1 }
            done.join
            t = Thread.new { begin; sleep; ensure; $ensured = true; end }
            Thread.pass until t.stop?
            [done.value, t.status]
            "#,
        );
    }

    /// #2027: the threads killed at exit die one after another, each
    /// leaving the registry as it does, and nothing else refers to these
    /// (`Thread.new` with the result dropped). A collection run by the
    /// ensure clause of one that dies later must not free the ones that
    /// died before it: `terminate_all` still reads their state to learn
    /// that they are all gone.
    #[test]
    fn threads_killed_at_exit_stay_rooted_until_all_are_dead() {
        run_test_once(
            r#"
            4.times { Thread.new { begin; sleep; ensure; GC.start; end } }
            Thread.list.size
            "#,
        );
    }

    #[test]
    fn deadlock_detected_by_main() {
        // Main parks forever while the only other thread is already parked
        // forever: main's own park entry reports the deadlock.
        run_test_error(
            r#"
            t = Thread.new { Thread.stop }
            Thread.pass until t.stop?
            t.join
            "#,
        );
    }

    #[test]
    fn deadlock_detected_by_a_non_main_thread() {
        // Main parks first, then the other thread parks forever: that
        // thread finds every thread parked and raises the fatal error
        // into main.
        run_test_error(
            r#"
            Thread.new { Thread.pass until Thread.main.stop?; Thread.stop }
            Thread.stop
            "#,
        );
    }

    #[test]
    fn thread_stop_as_the_only_thread_raises() {
        // CRuby: the only live thread cannot `Thread.stop` (nothing could
        // wake it) — a ThreadError, not the deadlock detector's fatal.
        // With another thread alive it parks and can be woken as usual.
        run_test_once(
            r#"
            r = []
            begin; Thread.stop; rescue ThreadError => e; r << e.message; end
            t = Thread.new { Thread.stop; :woken }
            Thread.pass until t.stop?
            t.wakeup
            r << t.value
            r
            "#,
        );
    }

    #[test]
    fn ignore_deadlock_round_trips() {
        run_test_once(
            r#"
            r = [Thread.ignore_deadlock]
            r << (Thread.ignore_deadlock = 1)
            r << Thread.ignore_deadlock
            r << (Thread.ignore_deadlock = false)
            r << Thread.ignore_deadlock
            r
            "#,
        );
    }

    #[test]
    fn ignore_deadlock_waits_for_a_signal_instead_of_aborting() {
        // The flag's purpose: every thread waits forever, and a signal
        // handler is what wakes one of them — here it runs while main is
        // parked (inside the park's EINTR return). Forked, so a regression (the detector
        // aborting, or the handler never running) fails by timeout
        // rather than wedging the harness.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              Thread.ignore_deadlock = true
              q = Thread::Queue.new
              Signal.trap(:USR1) { q << :sig }
              Thread.new { sleep }             # another thread, parked forever
              sender = fork { sleep 0.2; Process.kill(:USR1, Process.ppid) }
              v = q.pop                        # main waiting forever too
              Process.wait(sender)
              w.write(v.to_s)
              w.close
              exit
            end
            w.close
            got = nil
            100.times do
              break if (got = r.read_nonblock(64, exception: false)) && got != :wait_readable
              sleep 0.1
            end
            if got.nil? || got == :wait_readable
              Process.kill(:KILL, pid) rescue nil
              got = "starved"
            end
            Process.wait(pid)
            [got, $?.exitstatus]
            "#,
        );
    }

    #[test]
    fn signal_reaches_a_parked_main_while_another_thread_runs() {
        // A trap handler runs on main while main is parked in `sleep`
        // and another thread keeps the CPU: the kernel delivers the
        // signal to the main kernel thread (the others block it), whose
        // `poll` returns EINTR; the holder hands the GVL over at its
        // next poll point, and main runs the handler before going back
        // to sleep — CRuby's timing, not the end of the sleep.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
              at = nil
              Signal.trap(:USR1) { at = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0 }
              Thread.new { i = 0; loop { i += 1 } }
              sender = fork { sleep 0.2; Process.kill(:USR1, Process.ppid) }
              sleep 1
              Process.wait(sender)
              w.write(at && at < 0.7 ? "prompt" : "late")
              w.close
              exit
            end
            w.close
            got = nil
            100.times do
              break if (got = r.read_nonblock(64, exception: false)) && got != :wait_readable
              sleep 0.1
            end
            if got.nil? || got == :wait_readable
              Process.kill(:KILL, pid) rescue nil
              got = "starved"
            end
            Process.wait(pid)
            [got, $?.exitstatus]
            "#,
        );
    }

    #[test]
    fn a_thread_blocked_in_a_kernel_wait_is_asleep() {
        // A thread inside a GVL-less kernel wait (`flock`, a FIFO `open`)
        // reports "sleep" / `stop?` like CRuby's blocking region, so a
        // `Thread.pass while t.status != "sleep"` spin ends — and the
        // kill still reaches it through the unblocking signal.
        run_test_once(
            r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_flock_status_#{Process.pid}")
            f1 = File.open(path, "w")
            f2 = File.open(path, "w")
            f1.flock(File::LOCK_EX)
            r = []
            t = Thread.new { f2.flock(File::LOCK_EX); :locked }
            Thread.pass while t.status != "sleep"
            r << t.status << t.stop? << t.alive?
            t.kill
            t.join
            r << t.status
            fifo = File.join(Dir.tmpdir, "mrb_fifo_status_#{Process.pid}")
            File.mkfifo(fifo)
            t2 = Thread.new { File.open(fifo, "r") { |io| io.read } }
            Thread.pass while t2.status != "sleep"
            r << t2.status << t2.stop?
            t2.kill
            t2.join
            f1.flock(File::LOCK_UN)
            f1.close; f2.close; File.delete(path); File.delete(fifo)
            r
            "#,
        );
    }

    #[test]
    fn a_child_spawned_from_a_thread_starts_with_an_empty_signal_mask() {
        // A non-main kernel thread blocks the
        // asynchronous signals; a child it spawns must not inherit that
        // mask (CRuby's children start with an empty one). `sleep` keeps
        // whatever mask it is given, so with the mask inherited the TERM
        // stays pending and it exits normally after its 3 seconds.
        run_test_once(
            r#"
            Thread.new do
              r = []
              pid = Process.spawn("sleep", "3")
              sleep 0.1
              Process.kill(:TERM, pid)
              Process.wait(pid)
              r << $?.signaled? << $?.termsig
              IO.popen(["sleep", "3"]) do |io|
                sleep 0.1
                Process.kill(:TERM, io.pid)
                io.read
              end
              r << $?.signaled? << $?.termsig
              r
            end.value
            "#,
        );
    }

    #[test]
    fn closing_a_popen_io_does_not_hold_the_gvl() {
        // `IO#close` on a popen stream waits for the child. That wait
        // lasts as long as the child runs, so it has to happen outside
        // the GVL: with the GVL held, every other Ruby thread stopped for
        // the child's whole lifetime, and the order below came out
        // reversed — the close finished before the 0.1 s sleep that
        // started a second after it.
        run_test_once(
            r#"
            order = []
            io = IO.popen(["sleep", "1"])
            t = Thread.new { io.close; order << :closed }
            sleep 0.1
            order << :main_ran
            t.join
            order
            "#,
        );
        // Same for the block form, which closes the stream on exit.
        run_test_once(
            r#"
            order = []
            t = Thread.new { IO.popen(["sleep", "1"]) { |io| io.read }; order << :closed }
            sleep 0.1
            order << :main_ran
            t.join
            order
            "#,
        );
    }

    #[test]
    fn interrupt_a_thread_blocked_in_a_kernel_wait() {
        // `Thread#kill` / `#raise` reach a thread blocked in a syscall
        // that polls nothing (`flock`, a FIFO `open`): the unblocking
        // signal reaches the kernel thread (EINTR, then delivery).
        run_test_once(
            r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_flock_kill_#{Process.pid}")
            f1 = File.open(path, "w")
            f2 = File.open(path, "w")
            f1.flock(File::LOCK_EX)
            r = []
            t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
            t = Thread.new { f2.flock(File::LOCK_EX); :locked }
            sleep 0.05
            r << t.alive?
            t.kill
            t.join
            r << t.status << t.value
            r << ((Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0) < 2)
            fifo = File.join(Dir.tmpdir, "mrb_fifo_raise_#{Process.pid}")
            File.mkfifo(fifo)
            t2 = Thread.new do
              begin
                File.open(fifo, "r") { |io| io.read }
              rescue ArgumentError => e
                e.message
              end
            end
            sleep 0.05
            r << t2.alive?
            t2.raise(ArgumentError, "unblocked")
            r << t2.value
            f1.flock(File::LOCK_UN)
            f1.close; f2.close; File.delete(path); File.delete(fifo)
            r
            "#,
        );
    }

    /// A basic-op redefinition converts the compiled frames of the
    /// *other* threads too (`Codegen::check_bop_redefine` over
    /// `scheduler::suspended_executors`): `m` is compiled with `+`
    /// inlined, `t` is parked inside it (at `q.pop`, a call site, so its
    /// compiled frame is a convertible caller), and main replaces
    /// `Integer#+` while it waits. Without the walk `m` resumes its
    /// compiled body and returns 11.
    #[test]
    fn bop_redefinition_reaches_a_thread_parked_in_jit_code() {
        run_test_once(
            r#"
            def m(q, x)
              y = q.pop
              x + y
            end
            q = Queue.new
            40.times { q << 1 }
            40.times { m(q, 1) }
            q2 = Queue.new
            t = Thread.new { m(q2, 10) }
            Thread.pass until t.status == "sleep"
            class Integer
              def +(o) = 999
            end
            q2 << 1
            t.value
            "#,
        );
    }

    /// The same with the roles swapped, and main parked inside a fiber:
    /// the walk starts from the context main parked in and follows the
    /// fiber's parent links, so the frame of `m` is found even though
    /// the published root executor is the fiber's resumer.
    #[test]
    fn bop_redefinition_reaches_a_main_parked_in_a_fiber() {
        run_test_once(
            r#"
            def m(q, x)
              y = q.pop
              x + y
            end
            q = Queue.new
            40.times { q << 1 }
            40.times { m(q, 1) }
            q2 = Queue.new
            t = Thread.new do
              Thread.pass until Thread.main.status == "sleep"
              class Integer
                def +(o) = 999
              end
              q2 << 1
            end
            f = Fiber.new { m(q2, 10) }
            r = f.resume
            t.join
            r
            "#,
        );
    }

    /// A thread that let go through `Thread.pass` (a call site inside
    /// compiled code) is converted like a parked one.
    #[test]
    fn bop_redefinition_reaches_a_thread_that_passed_from_jit_code() {
        run_test_once(
            r#"
            def m(x, n)
              s = 0
              n.times { Thread.pass }
              x + s
            end
            40.times { m(1, 1) }
            r = nil
            t = Thread.new { r = m(10, 200) }
            Thread.pass
            class Integer
              def +(o) = 999
            end
            t.join
            r
            "#,
        );
    }

    /// Several threads drive the same methods across the JIT thresholds
    /// at once, handing control back and forth mid-warm-up, so every
    /// compile, entry patch and class-version stamp happens while other
    /// threads hold frames in the code being replaced; then `foo` is
    /// redefined under threads that keep calling it, and each sees the
    /// definition current at its call (the class-version guard, read
    /// after every GVL handoff).
    #[test]
    fn threads_compile_the_same_methods_concurrently() {
        run_test_once(
            r#"
            def fib(n) = n < 2 ? n : fib(n - 1) + fib(n - 2)
            def work(k)
              s = 0
              200.times { |i| s += fib(10) + i * k; Thread.pass if i % 7 == 0 }
              s
            end
            ths = 8.times.map { |k| Thread.new { work(k) } }
            r = [ths.map(&:value)]
            def foo = 1
            seen = Array.new(4) { [] }
            ths = 4.times.map do |i|
              Thread.new do
                300.times { seen[i] << foo; Thread.pass if rand(3) == 0 }
              end
            end
            50.times { Thread.pass }
            def foo = 2
            50.times { Thread.pass }
            def foo = 3
            ths.each(&:join)
            # Each thread saw 1, then 2, then 3, in that order and nothing else.
            r << seen.map { |a| a.chunk_while { |x, y| x == y }.map(&:first) }.all? { |a| a == [1, 2, 3] || a == [1, 3] || a == [1, 2] || a == [1] }
            r
            "#,
        );
    }

    /// The frame the eviction walk cannot rewrite: `t` is inside compiled
    /// `m` with nothing above it but its loop, so when the timeslice tick
    /// takes it off at the loop's safepoint poll its innermost frame is
    /// `m` itself. Main redefines `+` while `t` waits for the GVL; on the
    /// way back the poll finds
    /// `m`'s body evicted (`executor::POLL_DEOPT`) and `m` resumes in the
    /// interpreter, where both the loop's `+= 1` and the final `+` are
    /// the new method. Without that exit `m` finishes its compiled body
    /// and returns 10.
    #[test]
    fn bop_redefinition_reaches_a_thread_preempted_at_a_poll() {
        run_test_once(
            r#"
            $stop = true
            def m(x)
              i = 0
              i += 1 until $stop
              x + 0
            end
            40.times { m(1) }
            $stop = false
            t = Thread.new { m(10) }
            sleep 0.05
            class Integer
              def +(o) = 999
            end
            $stop = true
            t.value
            "#,
        );
    }

    /// The fiber scheduler's `block` / `unblock` on the synchronization
    /// primitives, in the shape of ruby/spec's examples: `Queue#pop` on
    /// an empty queue and `SizedQueue#push` on a full one park the
    /// non-blocking fiber with `block(queue, nil)` (counted by
    /// `num_waiting`), the push / pop that makes room answers it with
    /// `unblock(queue, fiber)`, and a `close` while parked ends the push
    /// with ClosedQueueError. The scheduler's `unblock` yields, as the
    /// spec fixture's does, so the fibers are driven to the end by hand.
    #[test]
    fn queues_block_through_the_fiber_scheduler() {
        run_test_once(
            r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(blocker, timeout = nil)
                @events << [:block, Fiber.current, blocker, timeout]
                Fiber.yield
              end
              def unblock(blocker, fiber)
                @events << [:unblock, Fiber.current, blocker, fiber]
                Fiber.yield
              end
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
              def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            q = Queue.new
            result = nil
            popper = Fiber.schedule { result = q.pop }
            res << (sched.events.last == [:block, popper, q, nil]) << q.num_waiting
            pusher = Fiber.schedule { q << 42 }
            res << (sched.events.last == [:unblock, pusher, q, popper])
            [pusher, popper].each { |f| f.resume while f.alive? }
            res << result << q.num_waiting
            sq = SizedQueue.new(1)
            sq << 1
            pusher = Fiber.schedule { sq << 2 }
            res << (sched.events.last == [:block, pusher, sq, nil]) << sq.num_waiting
            popper = Fiber.schedule { res << sq.pop }
            res << (sched.events.last == [:unblock, popper, sq, pusher])
            [popper, pusher].each { |f| f.resume while f.alive? }
            res << sq.pop
            sq = SizedQueue.new(1)
            sq << 1
            error = nil
            pusher = Fiber.schedule { begin; sq << 2; rescue ClosedQueueError => e; error = e.class; end }
            closer = Fiber.schedule { sq.close }
            [closer, pusher].each { |f| f.resume while f.alive? }
            res << error
            Fiber.set_scheduler(nil)
            res
            "#,
        );
    }

    /// `ConditionVariable#wait` in a non-blocking fiber: the mutex is
    /// released and the fiber parked through `Mutex#sleep`, which is the
    /// scheduler's `kernel_sleep(timeout)`; `#signal` answers it with
    /// `unblock(mutex, fiber)`, and the woken fiber holds the mutex again
    /// before `wait` returns.
    #[test]
    fn condition_variable_waits_through_the_fiber_scheduler() {
        run_test_once(
            r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << [:block, a]; Fiber.yield)
              def unblock(*a) = @events << [:unblock, a]
              def kernel_sleep(*a) = (@events << [:kernel_sleep, a]; Fiber.yield)
              def io_wait(*) = Fiber.yield
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            m = Mutex.new
            cv = ConditionVariable.new
            waiter = Fiber.new(blocking: false) { m.synchronize { cv.wait(m, 5); [m.owned?, :woken] } }
            res << waiter.resume << (sched.events.last == [:kernel_sleep, [5]]) << m.locked?
            signaler = Fiber.new(blocking: false) { m.synchronize { cv.signal } }
            signaler.resume
            res << (sched.events.last == [:unblock, [m, waiter]]) << m.locked?
            res << waiter.resume << m.locked?
            Fiber.set_scheduler(nil)
            res
            "#,
        );
    }

    /// `Mutex#lock` held by another thread parks the non-blocking fiber
    /// with `block(mutex, nil)`. A thread releases the mutexes it still
    /// holds when it ends (CRuby's rb_threadptr_unlock_all_locking_mutexes),
    /// and that release answers the fiber with `unblock(mutex, fiber)` from
    /// the dying thread — also when the scheduler's `unblock` locks a mutex
    /// of its own there, and every lock of the thread is released. A
    /// thread parked on the mutex is woken by the same release.
    #[test]
    fn a_dying_thread_releases_its_mutexes_and_unblocks_the_waiting_fiber() {
        run_test_once(
            r#"
            class Sched
              attr_reader :unblocked
              def initialize = @unblocked = Thread::Queue.new
              def block(blocker, timeout = nil) = Fiber.yield
              def unblock(blocker, fiber) = @unblocked << [blocker, fiber]
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            res = []
            m = Mutex.new
            locked = Queue.new
            finish = Queue.new
            holder = Thread.new { m.lock; locked << true; finish.pop }
            locked.pop
            sched = Sched.new
            Fiber.set_scheduler(sched)
            waiter = Fiber.new(blocking: false) { m.lock; :locked }
            res << waiter.resume << m.locked?
            finish << true
            holder.join
            res << m.locked? << (sched.unblocked.pop == [m, waiter]) << waiter.resume << m.locked?
            Fiber.set_scheduler(nil)
            # unblock locks a mutex of its own, in the dying thread
            sched = Sched.new
            scheduler_lock = Mutex.new
            sched.define_singleton_method(:unblock) { |blocker, fiber| scheduler_lock.synchronize { super(blocker, fiber) } }
            m1 = Mutex.new
            m2 = Mutex.new
            holder = Thread.new { m1.lock; m2.lock; locked << true; finish.pop }
            locked.pop
            Fiber.set_scheduler(sched)
            waiter = Fiber.new(blocking: false) { m1.lock; :locked }
            waiter.resume
            finish << true
            holder.join
            res << m2.locked? << scheduler_lock.locked? << (sched.unblocked.pop == [m1, waiter]) << waiter.resume
            Fiber.set_scheduler(nil)
            # a thread waiter
            m = Mutex.new
            holder = Thread.new { m.lock; locked << true; finish.pop }
            locked.pop
            t = Thread.new { m.lock; m.owned? }
            Thread.pass until t.stop?
            finish << true
            res << t.value
            res
            "#,
        );
    }

    /// `Thread#join` in a non-blocking fiber parks it with `block(thread,
    /// time left)` — nil without a limit, the seconds left otherwise —
    /// and the ending thread answers with `unblock(joining thread, fiber)`:
    /// the *joining* thread as the blocker, as CRuby passes it. The
    /// spec's `unblock` runs in the ending thread and must not yield.
    #[test]
    fn thread_join_blocks_through_the_fiber_scheduler() {
        run_test_once(
            r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << [:block, Fiber.current, a]; Fiber.yield)
              def unblock(*a) = @events << [:unblock, Thread.current, a]
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            res = []
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass until t.stop?
            sched = Sched.new
            Fiber.set_scheduler(sched)
            joiner = Fiber.new(blocking: false) { t.join }
            res << joiner.resume << (sched.events == [[:block, joiner, [t, nil]]])
            q << :done
            Thread.pass until sched.events.size == 2
            res << (sched.events.last == [:unblock, t, [Thread.current, joiner]])
            res << joiner.resume.equal?(t) << t.alive?
            t = Thread.new { q.pop }
            Thread.pass until t.stop?
            joiner = Fiber.new(blocking: false) { t.join(10) }
            joiner.resume
            ev = sched.events.last
            res << ev[0] << ev[2][0].equal?(t) << (ev[2][1].is_a?(Numeric) && ev[2][1] <= 10)
            q << :done
            t.join
            Fiber.set_scheduler(nil)
            res
            "#,
        );
    }

    /// The edges of `Thread#join` through the scheduler: the current
    /// thread is refused, a dead target joins without asking the
    /// scheduler, a spent limit (0) answers nil without asking either, and
    /// a `block` that returns with the target still alive is a spurious
    /// wake, with or without a limit: the fiber parks again.
    #[test]
    fn thread_join_through_the_fiber_scheduler_edges() {
        run_test_once(
            r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << [:block, a[0]]; Fiber.yield)
              def unblock(*a) = @events << [:unblock, a[1]]
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            res << Fiber.new(blocking: false) { begin; Thread.current.join; rescue ThreadError => e; e.message; end }.resume
            d = Thread.new {}
            d.join
            res << Fiber.new(blocking: false) { d.join.equal?(d) }.resume << sched.events.size
            q = Queue.new
            t = Thread.new { q.pop }
            Thread.pass until t.stop?
            res << Fiber.new(blocking: false) { t.join(0) }.resume << sched.events.size
            f = Fiber.new(blocking: false) { t.join }
            f.resume
            res << f.resume << f.alive? << sched.events.map(&:first)
            g = Fiber.new(blocking: false) { t.join(10) }
            g.resume
            res << g.resume << g.alive? << sched.events.map(&:first)
            q << :done
            t.join
            res << f.resume.equal?(t)
            Fiber.set_scheduler(nil)
            res
            "#,
        );
    }

    /// Scheduler joiners of a thread that is killed: a GC while they are
    /// registered keeps them alive (`ThreadInner::mark`), the kill unwinds
    /// the thread and its exit hook answers every one of them (two fibers
    /// here), and with the scheduler gone by the time the thread ends
    /// there is nobody to tell, so the fiber stays parked. (`Thread.new`
    /// lets the new thread run up to its first park, in both models, so
    /// the kill never finds it unstarted: the safepoint-deferred answer
    /// for a thread finalized without its hook has no deterministic test.)
    #[test]
    fn scheduler_joiners_of_a_killed_thread() {
        run_test_once(
            r#"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*a) = (@events << :block; Fiber.yield)
              def unblock(*a) = (GC.start; @events << :unblock)
              def kernel_sleep(*) = Fiber.yield
              def io_wait(*) = Fiber.yield
            end
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            t = Thread.new { sleep }
            f1 = Fiber.new(blocking: false) { t.join }
            f2 = Fiber.new(blocking: false) { t.join }
            f1.resume
            f2.resume
            GC.start
            t.kill
            Thread.pass until sched.events.size == 4
            res << sched.events << f1.resume.equal?(t) << f2.resume.equal?(t) << t.alive?
            t2 = Thread.new { sleep }
            g = Fiber.new(blocking: false) { t2.join }
            g.resume
            Fiber.set_scheduler(nil)
            t2.kill
            Thread.pass while t2.alive?
            res << g.alive? << sched.events.size
            res
            "#,
        );
    }

    #[test]
    fn thread_aset_nil_removes_key() {
        run_test_once(
            r#"
            t = Thread.current
            t[:monoruby_tl_nil] = 1
            a = t.key?(:monoruby_tl_nil)
            t[:monoruby_tl_nil] = nil
            [a, t.key?(:monoruby_tl_nil), t.keys.include?(:monoruby_tl_nil)]
            "#,
        );
    }

    #[test]
    fn fatal_is_an_exception_class_no_constant_names() {
        // CRuby's `rb_eFatal`: named `fatal`, a direct subclass of
        // `Exception`, and reachable only through an instance.
        run_test_once(
            r#"
            c = ObjectSpace.each_object(Class).find { _1.name == "fatal" }
            r = [c.inspect, c.superclass, c.ancestors.include?(StandardError)]
            r << Object.constants.include?(:fatal)
            r << (Object.const_get(:fatal) rescue $!.message)
            r << [c.new("x").message, c.allocate.message, c.exception("y").inspect]
            r << begin; raise c, "boom"; rescue Exception => e; [e.class.name, e.message]; end
            r << begin; begin; raise c; rescue => e; :std; end; rescue Exception => e; e.class.name; end
            r
            "#,
        );
    }

    #[test]
    fn deadlock_raises_fatal_in_main() {
        // Main joins a thread that stops forever: the deadlock is an
        // exception of class `fatal`, which `rescue Exception` catches
        // and a bare `rescue` does not. The stopped thread is still
        // there to be woken afterwards. (One deadlock per test: CRuby
        // 4.0.9 does not always detect a second one in the same process.)
        run_test_once(
            r#"
            t = Thread.new { Thread.stop; :woken }
            r = begin
              begin
                t.join
              rescue => e
                :std
              end
            rescue Exception => e
              [e.class.inspect, e.class.superclass, e.message.lines.first.chomp]
            end
            t.wakeup
            [r, t.value]
            "#,
        );
    }

    #[test]
    fn deadlock_detected_on_another_thread_raises_fatal_in_main() {
        // Main is already joining when the other thread stops forever:
        // that thread detects the deadlock and raises it in main.
        run_test_once(
            r#"
            t = Thread.new { sleep 0.05; Thread.stop; :woken }
            r = begin
              t.join
            rescue Exception => e
              [e.class.inspect, e.message.lines.first.chomp]
            end
            t.wakeup
            [r, t.value]
            "#,
        );
    }

    #[test]
    fn deadlock_message_dumps_every_thread() {
        // #2314: CRuby's `debug_deadlock_check` follows the message with
        // a dump of every live thread, main first: its inspect, its
        // control block, the threads joining it and its backtrace.
        // Addresses and paths differ; the shape must not.
        run_test_once(
            r#"
            t = Thread.new { Thread.stop; :woken }
            Thread.pass until t.stop?
            m = begin
              t.join
            rescue Exception => e
              e.message
            end
            t.wakeup
            t.value
            m.gsub(/0x\h+/, "ADDR").gsub(/\S+:\d+:in /, "in ").gsub(/ \S+:\d+ (sleep\w*)>/, ' \1>')
            "#,
        );
    }

    #[test]
    fn deadlock_dump_names_mutex_waiters_and_joiners() {
        run_test_once(
            r#"
            m = Thread::Mutex.new
            m.lock
            t = Thread.new { m.lock; m.unlock; :t }
            t2 = Thread.new { t.join; :t2 }
            Thread.pass until t.stop? && t2.stop?
            msg = begin
              t2.join
            rescue Exception => e
              e.message
            end
            m.unlock
            [t.value, t2.value]
            # CRuby adds ` mutex:N cond:N` to a thread waiting on a Mutex.
            msg.gsub(/ mutex:\d+ cond:\d+/, "").gsub(/0x\h+/, "ADDR").gsub(/\S+:\d+:in /, "in ").gsub(/ \S+:\d+ (sleep\w*)>/, ' \1>').lines
            "#,
        );
    }

    #[test]
    fn inspect_shows_sleep_forever_and_the_subclass() {
        // #2477: the detailed status of `Thread#inspect`, and the class's
        // own name for a subclass; `#status` stays "sleep".
        run_test_once(
            r#"
            class InspectT2477 < Thread; end
            q = Thread::Queue.new
            ts = [
              Thread.new { Thread.stop },
              Thread.new { sleep },
              Thread.new { sleep 100 },
              Thread.new { q.pop },
              InspectT2477.new { Thread.stop },
            ]
            Thread.pass until ts.all?(&:stop?)
            r = ts.map { |t| [t.inspect[/\A#<\w+/], t.inspect[/ (\w+)>\z/, 1], t.status] }
            ts.each(&:kill).each(&:join)
            r << ts[0].inspect[/ (\w+)>\z/, 1]
            r << Thread.current.inspect[/ (\w+)>\z/, 1]
            r
            "#,
        );
    }

    #[test]
    fn deadlock_on_queue_pop_raises_fatal() {
        run_test_once(
            r#"
            begin
              Thread::Queue.new.pop
            rescue Exception => e
              [e.class.inspect, e.message.lines.first.chomp]
            end
            "#,
        );
    }

    #[test]
    fn deadlock_on_mutex_lock_raises_fatal() {
        run_test_once(
            r#"
            m = Thread::Mutex.new
            th = Thread.new { m.lock; Thread.stop; m.unlock; :done }
            Thread.pass until th.stop?
            r = begin
              m.lock
            rescue Exception => e
              [e.class.inspect, e.message.lines.first.chomp]
            end
            th.wakeup
            [r, th.value]
            "#,
        );
    }
}
