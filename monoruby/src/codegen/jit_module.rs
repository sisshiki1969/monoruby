use super::*;
#[cfg(target_arch = "x86_64")]
use monoasm_macro::monoasm;

impl JitModule {
    #[cfg(target_arch = "x86_64")]
    pub fn jit_check_stack(&mut self, wb: &jitgen::WriteBack, error: &DestLabel, base: usize) {
        let overflow = self.jit.label();
        assert_eq!(0, self.jit.get_page());
        monoasm! { &mut self.jit,
            cmpq rsp, [rbx + (EXECUTOR_STACK_LIMIT)];
            jle  overflow;
        }
        self.jit.select_page(1);
        self.jit.bind_label(overflow);
        self.gen_write_back(wb, base);
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rax, (stack_overflow);
            call rax;
            jmp error;
        }
        self.jit.select_page(0);
    }
}

#[cfg(target_arch = "x86_64")]
pub(in crate::codegen) extern "C" fn unimplemented_inst(
    vm: &mut Executor,
    _: &mut Globals,
    opcode: u16,
) -> Option<Value> {
    vm.set_error(MonorubyErr::fatal(format!(
        "internal error: unimplemented instruction. {:04x}",
        opcode
    )));
    None
}

///
/// Generational GC write barrier slow path, reached through the shared
/// `JitModule::write_barrier` stub from JIT inline stores.
///
/// The inline fast path has already verified that `parent` is old, not yet
/// remembered, and that the stored child is a heap object; this records
/// `parent` in the remembered set. See `doc/gc.md`.
///
pub(in crate::codegen) extern "C" fn jit_write_barrier(parent: *mut crate::rvalue::RValue) {
    // SAFETY: `parent` is the live `&RValue` the store wrote into. The
    // inline fast path has already checked it is `wb_armed` with a heap
    // child, so `write_barrier_bulk` records it in the remembered set.
    unsafe { (*parent).write_barrier_bulk() };
}

#[repr(C)]
pub(super) struct ErrorReturn {
    value: Option<Value>,
    dest: Option<BytecodePtr>,
}

impl ErrorReturn {
    fn return_err() -> Self {
        Self {
            value: None,
            dest: None,
        }
    }

    fn return_normal(val: Value) -> Self {
        Self {
            value: Some(val),
            dest: None,
        }
    }

    fn goto(dest: BytecodePtr) -> Self {
        Self {
            value: None,
            dest: Some(dest),
        }
    }
}

/// Restore `$!` from the region-entry saves of every rescue clause the
/// suspended *pc* sits inside (innermost first; the outermost save
/// wins) — used when a non-local exit (`return` from a block, `break`)
/// leaves a frame whose execution stopped inside a rescue clause.
fn restore_errinfo_on_exit(
    vm: &mut Executor,
    info: &crate::globals::ISeqInfo,
    pc: crate::bytecodegen::BcIndex,
    lfp: Lfp,
) {
    for slot in info.errinfo_restore_slots(pc) {
        if let Some(v) = lfp.register(slot) {
            vm.set_errinfo(v);
        }
    }
}

pub(super) extern "C" fn handle_error(
    vm: &mut Executor,
    globals: &mut Globals,
    meta: Meta,
    pc: BytecodePtr,
) -> ErrorReturn {
    use crate::builtins::tracepoint::{self, event};
    let ret = handle_error_inner(vm, globals, meta, pc);
    // The frame is left, by a `return` that has reached its method or
    // unwinding: `:return` / `:b_return` (trace mode; a `Ret` raises its
    // own, `tracepoint::trace_step`).
    if globals.trace.events & (event::RETURN | event::B_RETURN) != 0
        && ret.dest.is_none()
        && !meta.is_native()
        && tracepoint::frame_left(vm, globals, pc, ret.value).is_err()
    {
        // A hook raised: the frame unwinds with that exception.
        let lfp = vm.cfp().lfp();
        vm.discard_deferred_unwind(lfp);
        return ErrorReturn::return_err();
    }
    ret
}

fn handle_error_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    meta: Meta,
    pc: BytecodePtr,
) -> ErrorReturn {
    if vm.exception().is_none() {
        runtime::_dump_stacktrace(vm, globals);
        vm.set_error(MonorubyErr::fatal(
            "internal error: unknown exception.",
        ));
    }
    let func_info = &globals.store[meta.func_id()];
    match &func_info.kind {
        FuncKind::ISeq(info) => {
            let bc_base = globals.store[*info].get_top_pc();
            // A capture reached this compiled frame inside a frameless
            // helper (`runtime::convert_frame_for_capture`): the error exit
            // has written the frame back, so run the same instruction again
            // in the interpreter.
            if let MonorubyErrKind::JitReenter = vm.exception().unwrap().kind() {
                vm.take_error();
                return ErrorReturn::goto(pc);
            }
            // check Retry/Redo first.
            // Retry/Redo opcode encodes disp in the lower 32 bits of op1.
            // handle_error receives pc pointing to the retry/redo instruction itself
            // (entry_raise subtracts 16 from r13).
            // dest = pc + 1 + disp
            //
            // They are back edges, and the loop they make may hold no
            // other safepoint, so this is one (#3152). What the poll
            // raises (a trap handler's exception, `Thread#raise`, a kill)
            // is raised at this instruction, whose `ensure` bodies have
            // been replayed already (`emit_replayed_back_edge`), and is
            // handled below like any other.
            let iseq_id = *info;
            if let MonorubyErrKind::Retry | MonorubyErrKind::Redo = vm.exception().unwrap().kind() {
                vm.take_error();
                if !crate::poll_flag::armed()
                    || crate::executor::poll(vm, globals, PollSite::Interpreter(pc)).is_some()
                {
                    let disp = pc.op1() as i32;
                    let dest = pc + (1 + disp as isize);
                    return ErrorReturn::goto(dest);
                }
            }
            vm.leave_c_errinfo();
            let pc_ptr = pc;
            let pc = pc - bc_base;
            let mut lfp = vm.cfp().lfp();
            let info = &globals.store[iseq_id];
            // check exception table.
            // First, we check method_return.
            let method_return = match vm.exception().unwrap().kind() {
                MonorubyErrKind::MethodReturn(val, target_lfp) => Some((*val, *target_lfp)),
                _ => None,
            };
            if let Some((val, target_lfp)) = method_return {
                // Leaving a frame suspended inside a rescue clause
                // (whether passing through or returning from it)
                // restores `$!` to the region-entry save — the inline
                // bytecodegen restore only covers local exits. (An
                // exception that leaves the frame does the same at the
                // end of this function, `leave_rescue_clauses`.)
                //
                // Both lookups already know when the exiting frame's own
                // regions are settled: bytecodegen replays them inline
                // ahead of a non-local exit and the replay spans cover the
                // exit instruction, so they answer nothing for those.
                restore_errinfo_on_exit(vm, info, pc, lfp);
                return if let Some(ensure) = info.covering_ensure(pc) {
                    // Suspend the non-local return across the ensure body so
                    // the body can `raise` (set_error) without tripping the
                    // empty-exception guard; `EnsureEnd` restores it.
                    vm.defer_unwind(lfp);
                    ErrorReturn::goto(bc_base + ensure)
                } else if lfp == target_lfp {
                    // Stop unwinding at the matching target LFP. (A
                    // `return` written inside a `define_method` body
                    // already targets that frame — `Lfp::outermost`
                    // stops at the proc-method boundary — so a
                    // MethodReturn merely *passing through* a
                    // define_method frame toward an outer target, e.g.
                    // a closure's `return` routed through
                    // `define_method(:m) { |&b| b.call }`, must NOT be
                    // stopped here.)
                    vm.take_error();
                    // This frame returns now; abandon any deferral it owns.
                    vm.discard_deferred_unwind(lfp);
                    ErrorReturn::return_normal(val)
                } else {
                    // Propagating past this frame; its deferral (if any) can
                    // no longer reach its `EnsureEnd`.
                    vm.discard_deferred_unwind(lfp);
                    ErrorReturn::return_err()
                };
            }
            if let MonorubyErrKind::Throw(..) | MonorubyErrKind::FiberKill =
                vm.exception().unwrap().kind()
            {
                return if let Some(ensure) = info.covering_ensure(pc) {
                    vm.defer_unwind(lfp);
                    ErrorReturn::goto(bc_base + ensure)
                } else {
                    vm.discard_deferred_unwind(lfp);
                    ErrorReturn::return_err()
                };
            }
            // `break` escaping a block (see `MonorubyErrKind::BlockBreak`):
            // stop at the block's defining frame. If that frame's
            // in-progress call site is the one that received this block
            // literal, resume it with the call returning the break value
            // (CRuby's BREAK catch table). Otherwise the block escaped as
            // a Proc — degrade to LocalJumpError and let the normal
            // rescue machinery below handle it in this very frame.
            let block_break = match vm.exception().unwrap().kind() {
                MonorubyErrKind::BlockBreak(val, block_fid, outer) => {
                    Some((*val, *block_fid, *outer))
                }
                _ => None,
            };
            if let Some((val, block_fid, outer)) = block_break {
                if lfp != outer {
                    // An intermediate frame: run its ensure body (the
                    // break passes through it), then keep unwinding.
                    // Same `$!` restore as the MethodReturn path — but
                    // only for frames being *exited*; the defining
                    // frame below resumes inside its rescue clause and
                    // must keep the caught exception in `$!`.
                    restore_errinfo_on_exit(vm, info, pc, lfp);
                    if let Some(ensure) = info.covering_ensure(pc) {
                        vm.defer_unwind(lfp);
                        return ErrorReturn::goto(bc_base + ensure);
                    }
                    vm.discard_deferred_unwind(lfp);
                    return ErrorReturn::return_err();
                }
                // The defining frame: check the call site *before* any
                // ensure handling — a matching break resumes right after
                // the call, still inside the same begin region, so this
                // frame's ensure must NOT run now (it runs when control
                // leaves the region normally).
                // The suspended pc may point at the call instruction or
                // its trailing InlineCache slot — check both.
                let mut candidates = vec![pc];
                if pc.to_usize() > 0 {
                    candidates.push(pc + (-1i64));
                }
                let call_pos = candidates.into_iter().find(|cand| {
                    globals.store.get_callsite_id(iseq_id, *cand).is_some_and(|id| {
                        globals.store[id].block_fid == Some(block_fid)
                    })
                });
                if let Some(call_pos) = call_pos {
                    let dst = {
                        let id = globals.store.get_callsite_id(iseq_id, call_pos).unwrap();
                        globals.store[id].dst
                    };
                    vm.take_error();
                    vm.discard_deferred_unwind(lfp);
                    if let Some(dst) = dst {
                        unsafe { lfp.set_register(dst, Some(val)) };
                    }
                    // Skip the call instruction + its InlineCache slot.
                    return ErrorReturn::goto(bc_base + call_pos + 2isize);
                }
                // Defining frame reached via a materialized Proc: the
                // original receiving call is gone.
                #[cfg(feature = "emit-bc")]
                eprintln!(
                    "block-break no-match: pc={pc:?} candidates checked, block_fid={block_fid:?}, map={:?}",
                    (0..40).filter_map(|i| globals.store.get_callsite_id(iseq_id, crate::bytecodegen::BcIndex::from(i)).map(|id| (i, globals.store[id].block_fid))).collect::<Vec<_>>()
                );
                vm.take_error();
                vm.set_error(MonorubyErr::break_from_proc_closure(val));
                // fall through to the ordinary exception handling below
                // (rescue table of this frame, or propagate).
            }
            // A FrozenError shows its receiver by the receiver's `inspect`,
            // asked in the first frame the error reaches. That runs Ruby,
            // which can move this frame to the heap and can raise.
            vm.show_frozen_receiver(globals);
            lfp = vm.cfp().lfp();
            let info = &globals.store[iseq_id];
            let sourceinfo = info.sourceinfo.clone();
            let loc = info.sourcemap[pc.to_usize()];
            let fid = info.func_id();
            vm.push_error_location(&globals.store, loc, sourceinfo, fid, lfp.self_val());
            // `:raise`, on the first frame the exception reaches. The hook
            // runs Ruby: it can move this frame to the heap (`tp.binding`,
            // the debug inspector) and it can raise, which replaces the
            // pending exception by one that left the hook in this frame.
            if globals.trace.events & crate::builtins::tracepoint::event::RAISE != 0 {
                let replaced = crate::builtins::tracepoint::raise(vm, globals, Some(pc_ptr));
                lfp = vm.cfp().lfp();
                if replaced {
                    let sourceinfo = globals.store[iseq_id].sourceinfo.clone();
                    vm.push_error_location(&globals.store, loc, sourceinfo, fid, lfp.self_val());
                }
            }
            let info = &globals.store[iseq_id];
            // Fatal errors (Rust panics caught at an `extern "C"` boundary)
            // must never be caught by `rescue`, and we also skip `ensure`
            // since the interpreter/VM state may be inconsistent after a
            // panic. Propagate straight up to the top.
            if vm.exception().unwrap().is_fatal() {
                vm.discard_deferred_unwind(lfp);
                return ErrorReturn::return_err();
            }
            // A `break` / non-local `return` that raised LocalJumpError at
            // the exit instruction itself is rescued by the regions around
            // it (see `ISeqInfo::invalid_exit_dest`).
            let invalid_exit = matches!(vm.exception().unwrap().kind(), MonorubyErrKind::LocalJump)
                && matches!(
                    info.get_pc(pc).op(),
                    Some(Opcode::MethodRet | Opcode::BlockBreak)
                );
            let dest = if invalid_exit {
                info.invalid_exit_dest(pc)
            } else {
                info.get_exception_dest(pc)
            };
            if let Some((Some(rescue), _, err_reg)) = dest {
                // Fill in the callers of this rescuing frame so the
                // backtrace matches CRuby's raise-time stack even when
                // the exception is raised and rescued in the same
                // method. Cheap tuple walk; formatting stays lazy.
                vm.complete_backtrace_for_rescue(globals);
                let err_val = vm.take_ex_obj(globals);
                vm.set_errinfo(err_val);
                if let Some(err_reg) = err_reg {
                    unsafe { lfp.set_register(err_reg, Some(err_val)) };
                }
                return ErrorReturn::goto(bc_base + rescue);
            }
            // Nothing here rescues it: the exception leaves this frame,
            // and with it every rescue clause the frame stopped inside.
            if let Some(outermost) = info
                .errinfo_slots_outermost_first(pc)
                .find_map(|slot| lfp.register(slot))
            {
                vm.leave_rescue_clauses(outermost);
            }
        }
        FuncKind::Builtin { .. } => {
            let lfp = vm.cfp().lfp();
            // First, we check method_return.
            if let MonorubyErrKind::MethodReturn(val, target_lfp) = vm.exception().unwrap().kind() {
                return if lfp == *target_lfp {
                    let val = *val;
                    vm.take_error();
                    ErrorReturn::return_normal(val)
                } else {
                    ErrorReturn::return_err()
                };
            }
            if let MonorubyErrKind::Throw(..)
            | MonorubyErrKind::FiberKill
            | MonorubyErrKind::BlockBreak(..) =
                vm.exception().unwrap().kind()
            {
                return ErrorReturn::return_err();
            }
            // Render this native frame at its call site (CRuby's C-frame
            // form); invocation trampolines stay invisible.
            let mut err = vm.take_error();
            crate::builtins::kernel::push_builtin_trace(vm, globals, &mut err, meta.func_id());
            vm.set_error(err);
            // `:raise` for an exception a native method raised: CRuby
            // announces it in the C frame. The raise machinery and the
            // invocation trampolines have no frame there, so the event
            // waits for the frame that called them.
            if globals.trace.events & crate::builtins::tracepoint::event::RAISE != 0 {
                crate::builtins::tracepoint::builtin_raised(vm, globals, meta.func_id());
            }
        }
        _ => unreachable!(),
    }
    // A normal exception is propagating out of this frame: its `EnsureEnd`
    // (if any) will not run, so drop a deferral it may still own.
    let lfp = vm.cfp().lfp();
    vm.discard_deferred_unwind(lfp);
    ErrorReturn::return_err()
}
