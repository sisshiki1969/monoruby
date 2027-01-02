use super::*;
use monoasm_macro::monoasm;
use paste::paste;

mod definition;
pub mod init_method;
mod method_call;
mod variables;

// Fields of the current instruction, as byte offsets from `r13`, which
// points at the *next* instruction (`bytecode::layout`).
/// The `opcode_sub` profile byte; or-ing `OPCODE_SUB_POLY` in marks the
/// site polymorphic for the JIT (`BytecodePtr::opcode_sub()`).
const OPCODE_SUB: i64 = (OPCODE_SUB_BYTE - BC_SIZE) as i64;
/// An operator site's cached operand classes.
const CLASS1: i64 = (CACHED_CLASS1 - BC_SIZE) as i64;
const CLASS2: i64 = (CACHED_CLASS2 - BC_SIZE) as i64;
/// `LoopStart`'s iteration counter and compiled-loop entry.
const LOOP_COUNT: i64 = (LOOP_COUNTER - BC_SIZE) as i64;
const LOOP_ENTRY: i64 = (LOOP_JIT_ENTRY - BC_SIZE) as i64;
/// The instruction's own cache word (constant and variable sites).
const CACHE: i64 = (CACHE_WORD - BC_SIZE) as i64;
use crate::bytecode::layout::{
    BC_SIZE, CACHE_WORD, CACHED_CLASS1, CACHED_CLASS2, LOOP_COUNTER, LOOP_JIT_ENTRY,
    OPCODE_SUB_BYTE,
};
use crate::bytecode::{BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT, OPCODE_SUB_POLY};

macro_rules! vm_cmp_opt {
  ($op:ident, $bop:ident) => {
      paste! {
          fn [<vm_ $op _opt_rr>](&mut self) -> CodePtr {
              let label = self.jit.get_current_address();
              let generic = self.jit.label();
              self.fetch3();
              self.vm_get_slot_value(GP::Rdi);
              self.vm_get_slot_value(GP::Rsi);
              self.guard_rdi_rsi_fixnum(&generic);
              self.vm_bop_guard(VmBop::$bop, &generic);
              self.vm_save_binary_integer(&generic);

              self.[<icmp_ $op>]();
              self.vm_store_r15(GP::Rax);
              self.fetch_and_dispatch();

              self.vm_generic_binop(&generic, [<cmp_ $op _values>] as _);
              self.fetch_and_dispatch();

              label
          }

      }
  };
  ($($op:ident: $bop:ident),+ $(,)?) => {
      $( vm_cmp_opt!($op, $bop); )+
  };
}

impl Codegen {
    vm_cmp_opt!(eq: Eq, ne: Ne, gt: Gt, ge: Ge, lt: Lt, le: Le, teq: TEq);

    /// RescueTEq: no fixnum fast path (a non-Module clause must raise
    /// TypeError, so every operand pair goes through the runtime
    /// helper).
    fn vm_teq_rescue_rr(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let generic = self.jit.label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        self.vm_get_slot_value(GP::Rsi);
        self.vm_save_binary_integer(&generic);
        self.vm_generic_binop(&generic, runtime::rescue_teq as _);
        self.fetch_and_dispatch();
        label
    }

    /// Same shape as the macro-generated `vm_teq_opt_rr`, but backed
    /// by `cmp_teq_case_values` (funcall semantics) — the handler for
    /// the optimizable TEq opcode, which only case/when emits.
    fn vm_teq_case_opt_rr(&mut self) -> CodePtr {
        self.vm_teq_case_rr(cmp_teq_case_values as _)
    }

    /// The handler for the CaseTEq opcode (a `when` value of a `case`
    /// whose `when` values are all literals): `vm_teq_case_opt_rr` over
    /// `cmp_teq_dispatch_values`.
    fn vm_teq_dispatch_rr(&mut self) -> CodePtr {
        self.vm_teq_case_rr(cmp_teq_dispatch_values as _)
    }

    fn vm_teq_case_rr(&mut self, func: BinaryOpFn) -> CodePtr {
        let label = self.jit.get_current_address();
        let generic = self.jit.label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        self.vm_get_slot_value(GP::Rsi);
        self.guard_rdi_rsi_fixnum(&generic);
        self.vm_bop_guard(VmBop::TEq, &generic);
        self.vm_save_binary_integer(&generic);

        self.icmp_eq();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();

        self.vm_generic_binop(&generic, func);
        self.fetch_and_dispatch();

        label
    }

    ///
    /// Emit the shared chain-deopt post-call continuation stub
    /// (`doc/chain_deopt.md` §9.3) — the single address every converted
    /// frame's return-address slot points at.
    ///
    /// Entered by `ret` from the frame's callee: `rbp` is this frame's frame
    /// pointer again (the callee's `leave` did that), `rax` holds the
    /// callee's result (0 = error signal), and `rsp` points at the cont
    /// frame — `[rsp]` the call-site pc (`ContFramePc`), `[rsp + 8]` the
    /// per-site continuation word the chain-deopt walk stored
    /// (`ChainReplay::cont_data`: high 32 bits `conv(dst)` or 0, low 32 bits
    /// the byte advance to the next instruction). The frame's write-back was
    /// already replayed at deopt time, so all that is left of the post-call
    /// continuation is: restore the frame registers, store the result, and
    /// resume the fetch loop — or hand the call-site pc to `entry_raise` on
    /// the error signal (a raise or non-local exit unwinds through this stub
    /// too, since unwinding `ret`s through the rewritten slot with 0 in
    /// `rax`).
    ///
    /// The VM's own send continuation cannot serve here: it re-derives `dst`
    /// and the resume pc from the bytecode assuming a 2-unit send, which is
    /// wrong for the 1-unit operator sites (`BinOp` / `Index` / …) that also
    /// dispatch through the `send` emitter — hence the pad-slot word.
    ///
    /// `pop_frame` (rbp-derived, so correct regardless of what the callee
    /// left in the global registers) restores `Executor::cfp` and `r14`
    /// before anything else; the stub itself never allocates. The `FprSave`
    /// area above the cont frame is dead (the replay consumed it) and is
    /// simply left below the frame, like every side exit does.
    ///
    pub(in crate::codegen) fn gen_chain_cont_stub(&mut self) {
        let label = self.jit.label();
        let fetch = self.vm_fetch();
        let raise = self.entry_raise();
        let error = self.jit.label();
        let no_store = self.jit.label();
        self.jit.bind_label(label.clone());
        self.pop_frame();
        monoasm! { &mut self.jit,
            movq rdi, [rsp + 8];
            movq r13, [rsp];
            addq rsp, 16;
            testq rax, rax;
            jeq  error;
            // Resume pc: call-site pc + per-opcode-size advance (low 32 bits;
            // `movl` zero-extends).
            movl rcx, rdi;
            addq r13, rcx;
            // conv(dst) (0 = no destination slot).
            shrq rdi, 32;
            testq rdi, rdi;
            jeq  no_store;
            negq rdi;
            movq [r14 + rdi], rax;
        no_store:
            jmp  fetch;
        // Error / non-local-exit signal: `entry_raise` subtracts one unit
        // from r13, so hand it the call-site pc + 1 unit — the same
        // convention as `gen_handle_error`.
        error:
            addq r13, 16;
            jmp  raise;
        };
        self.chain_cont_stub = label;
    }

    ///
    /// The pre-instruction stub while allocations are recorded: note in
    /// *places* (`alloc_trace::Places`) that the running frame is at the
    /// instruction about to run, then go on to its handler in *next*.
    ///
    /// Entered where a handler is, so with `r13` past the instruction and
    /// nothing else live.
    ///
    pub(in crate::codegen) fn gen_alloc_step(&mut self, places: u64, next: u64) -> CodePtr {
        let label = self.jit.get_current_address();
        monoasm! { &mut self.jit,
            movq rax, [rbx + (crate::executor::EXECUTOR_CFP)];
            movq rdi, rax;
            andq rdi, (crate::alloc_trace::PLACE_MASK as i32);
            movq rsi, (places);
            addq rdi, rsi;
            movq [rdi], rax;
            lea  rax, [r13 - 16];
            movq [rdi + 8], rax;
            // What `fetch_and_dispatch` leaves for the handler.
            movq r15, (next);
            movzxb rax, [r13 - 10];  // OPECODE - 16
            jmp [r15 + rax * 8];
        };
        label
    }

    ///
    /// Trace mode's pre-instruction stub (`Codegen::set_trace_level`):
    /// hand the instruction about to run to `tracepoint::trace_step`,
    /// then go on to its real handler.
    ///
    /// Entered where a handler is, so with `r13` past the instruction and
    /// nothing else live. The hook runs Ruby: the frame can have moved to
    /// the heap when it comes back (`TracePoint#binding`), and an
    /// exception of the hook is raised from this instruction.
    ///
    pub(in crate::codegen) fn gen_trace_step(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let raise = self.entry_raise();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            lea  rdx, [r13 - 16];
            movq rax, (crate::builtins::tracepoint::trace_step);
            call rax;
        };
        self.restore_lfp();
        let table = self.trace_base.as_ptr();
        monoasm! { &mut self.jit,
            testq rax, rax;
            jeq  raise;
            // What `fetch_and_dispatch` leaves for the handler.
            movq r15, (table);
            movzxb rax, [r13 - 10];  // OPECODE - 16
            jmp [r15 + rax * 8];
        };
        label
    }

    ///
    /// Trace mode's `Init`: the frame is set up as `vm_init` does, and
    /// then `:call` / `:b_call` is raised — not before, since the hook
    /// runs Ruby (and so the collector) over this frame.
    ///
    pub(in crate::codegen) fn gen_trace_init(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let raise = self.entry_raise();
        self.vm_init_body();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            lea  rdx, [r13 - 16];
            movq rax, (crate::builtins::tracepoint::trace_enter);
            call rax;
        };
        self.restore_lfp();
        monoasm! { &mut self.jit,
            testq rax, rax;
            jeq  raise;
        };
        self.fetch_and_dispatch();
        label
    }

    ///
    /// Trace mode's `LoopStart`: the back-edge poll alone. Nothing is
    /// compiled in trace mode, and the ordinary handler would mark a loop
    /// whose compile was declined as never to be compiled.
    ///
    pub(in crate::codegen) fn gen_trace_loop_start(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.vm_execute_gc();
        self.fetch_and_dispatch();
        label
    }

    ///
    /// Emit the VM entry and every bytecode-opcode handler, returning their
    /// entry points. The arch-neutral [`Codegen::construct_vm`] lays the
    /// returned [`VmHandlers`] into the `dispatch` table.
    ///
    pub(in crate::codegen) fn gen_vm_handlers(&mut self) -> VmHandlers {
        let vm_entry = self.jit.label();
        let entry_fetch = self.jit.label();

        //
        // VM entry
        //
        // argument registers:
        //   rdx: args len
        //
        // global registers:
        //   rbx: &mut Interp
        //   r12: &mut Globals
        //   r13: pc
        //
        monoasm! { &mut self.jit,
        vm_entry:
            pushq rbp;
            movq rbp, rsp;
        entry_fetch:
        };
        self.fetch_and_dispatch();

        // Bind unconditionally: this label is the class-guard chain's miss
        // exit (`class_guard_stub` → `gen_compile_patch`'s `no_compile_exit`).
        // It used to be bound only inside the `profile` block below, so in
        // ordinary builds every `jne jit_class_guard_fail` kept its zeroed
        // rel32 placeholder (monoasm's `fill_relocs` silently retains
        // relocations of never-bound labels) — a no-op branch. The chain's
        // miss then fell through into `jit_profile_patch` on every walk,
        // double-sampling the receiver class past `PROFILE_THRESHOLD` and
        // force-compiling a specialization for *every* class that ever
        // missed: 16k `Object#should` bodies (~300MB) in ruby/spec's
        // concurrent-subclasses example alone.
        let jit_class_guard_fail = self.jit.label();
        self.jit.bind_label(jit_class_guard_fail.clone());
        //
        // Under `profile` the miss is recorded against the class of `self`,
        // read back from the frame. `rdi` holds `self` only on a pass
        // through the stub that still had count left: once the counter runs
        // out the stub calls `jit_profile_patch` and, when that neither
        // compiles nor patches the chain, takes this exit with whatever the
        // call left in `rdi` (#2309).
        #[cfg(feature = "profile")]
        monoasm! { &mut self.jit,
            movq rdx, [r14 - (LFP_SELF)];
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (guard_fail);
            subq rsp, 4088;
            call rax;
            addq rsp, 4088;
        }
        monoasm! { &mut self.jit,
            jmp vm_entry;
        }

        let div_by_zero = self.jit.label();
        let vm_raise = self.entry_raise.clone();
        monoasm!( &mut self.jit,
        div_by_zero:
            movq rdi, rbx;
            movq rax, (runtime::err_divide_by_zero);
            call rax;
            jmp vm_raise;
        );

        self.vm_fetch = entry_fetch;
        self.vm_entry = vm_entry;
        self.jit_class_guard_fail = jit_class_guard_fail;
        self.div_by_zero = div_by_zero;

        //BcOp::Ret
        let ret = self.jit.get_current_address();
        // A frame returning normally while it owns the parked deferral
        // (`next` / `return` written inside its `ensure` handler) overrides
        // the deferred unwind — discard it, or the stale per-lfp entry
        // misfires on whatever frame recycles this stack address (#1186).
        // One load + compare on the hot path; the call is all but never
        // taken.
        let no_defer = self.jit.label();
        monoasm! { &mut self.jit,
            movq rax, [rbx + (EXECUTOR_DEFERRED_TOP)];
            cmpq rax, r14;
            jne  no_defer;
            movq rdi, rbx;
            movq rax, (runtime::discard_deferred_on_ret);
            call rax;
        no_defer:
        };
        self.fetch_addr_r15();
        monoasm! { &mut self.jit,
            movq rax, [r15];
        };
        self.epilogue();

        //BcOp::MethodRet
        let method_ret = self.jit.get_current_address();
        self.fetch_val_r15();
        monoasm! { &mut self.jit,
            movq rax, r15;
        };
        self.method_return();

        //BcOp::Break
        let block_break = self.jit.get_current_address();
        self.fetch_val_r15();
        monoasm! { &mut self.jit,
            movq rax, r15;
        };
        self.block_break();

        //BcOp::CheckExit
        //
        // +---+---+---+---++---+---+---+---+
        // | op|val|knd|   ||       |       |
        // +---+---+---+---++---+---+---+---+
        let check_exit = self.jit.get_current_address();
        self.fetch_val_r15();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movzxw rdx, [r13 - 14];  // rdx <- :2 (NonlocalExitKind)
            movq rcx, r15;
            movq rax, (runtime::check_nonlocal_exit);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();

        //BcOp::Raise
        let raise_err = self.jit.get_current_address();
        let raise = self.entry_raise();
        self.fetch_val_r15();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r15;
            movq rax, (runtime::raise_err);
            call rax;
            jmp raise;
        };

        //BcOp::Retry
        let retry = self.jit.get_current_address();
        let raise = self.entry_raise();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rax, (runtime::err_retry);
            call rax;
            jmp raise;
        };

        //BcOp::Redo
        let redo = self.jit.get_current_address();
        let raise = self.entry_raise();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rax, (runtime::err_redo);
            call rax;
            jmp raise;
        };

        //BcOp::EnsureEnd
        let ensure_end = self.jit.get_current_address();
        let raise = self.entry_raise();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rax, (runtime::ensure_end);
            call rax;
            testq rax, rax;
            jne  raise;
        };
        self.fetch_and_dispatch();

        //BcOp::ToA
        let toa = self.jit.get_current_address();
        let raise = self.entry_raise();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rdx, rdi;
            movq rdi, rbx;
            movq rsi, r12;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::to_a);
            call rax;
        };
        // `to_a` may run Ruby code that moves this frame to the heap
        // (`binding` / `eval`), so the slot address is taken after the call
        // from the reloaded LFP.
        self.restore_lfp();
        monoasm! { &mut self.jit,
            testq rax, rax;
            je  raise;
        };
        self.vm_get_slot_addr(GP::R15);
        monoasm! { &mut self.jit,
            movq [r15], rax;
        };
        self.fetch_and_dispatch();

        //BcOp::BlockCode
        // `nil` and a Proc pass as they are with no call; anything else
        // asks `runtime::vm_block_code`. A Symbol comes back unchanged
        // unless this frame's scope activated refinements or
        // `Symbol#to_proc` was redefined; any other value passes what its
        // `to_proc` answers, which runs Ruby and can fail.
        let block_code = self.jit.get_current_address();
        let raise = self.entry_raise();
        let store = self.jit.label();
        let call = self.jit.label();
        let class_version = self.class_version_label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rax, rdi;
            cmpq rdi, (NIL_VALUE);
            jeq  store;
            testq rdi, 0b111;
            jnz  call;
            cmpb [rdi + (RVALUE_OFFSET_TY)], (ObjTy::PROC.get());
            jeq  store;
        call:
            movq rdx, rdi;
            movq rdi, rbx;
            movq rsi, r12;
            lea  rcx, [r13 - 16];
            movl r8, [rip + class_version];
            movq rax, (runtime::vm_block_code);
            call rax;
        };
        // `to_proc` may run Ruby code that moves this frame to the heap.
        self.restore_lfp();
        monoasm! { &mut self.jit,
            testq rax, rax;
            je  raise;
        store:
        };
        self.vm_get_slot_addr(GP::R15);
        monoasm! { &mut self.jit,
            movq [r15], rax;
        };
        self.fetch_and_dispatch();

        //BcOp::Mov
        let mov = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_addr(GP::R15);
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq [r15], rdi;
        };
        self.fetch_and_dispatch();

        let br_inst = self.jit.get_current_address();
        let branch = self.jit.label();
        monoasm! { &mut self.jit,
            movsxl rdi, [r13 - 16];  // rdi <- :2:3
        branch:
            shlq rdi, 4;
            lea r13, [r13 + rdi];
        };
        self.fetch_and_dispatch();

        let add_rr = self.vm_binops_opt(Self::int_add, add_values, VmBop::Add);
        let sub_rr = self.vm_binops_opt(Self::int_sub, sub_values, VmBop::Sub);
        let or_rr = self.vm_binops(bitor_values);
        let and_rr = self.vm_binops(bitand_values);
        let xor_rr = self.vm_binops(bitxor_values);
        let div_rr = self.vm_binops(div_values);
        let mul_rr = self.vm_binops(mul_values);
        let rem_rr = self.vm_binops(rem_values);
        let pow_rr = self.vm_binops(pow_values);
        let shl_rr = self.vm_binops(shl_values);
        let shr_rr = self.vm_binops(shr_values);
        let vm_send_simple = self.vm_send(true);
        let vm_send = self.vm_send(false);

        // x86 emits a distinct copy of condbr/condnotbr (ops 4/12, 5/13) and of
        // each comparison (ops 140-146, 150-156) per opcode; the unified
        // dispatch mapping points both opcodes of each pair at the single copy
        // emitted here (as aarch64 already does).
        VmHandlers {
            singleton_method_def: self.vm_singleton_method_def(),
            method_def: self.vm_method_def(),
            br_inst,
            condbr: self.vm_condbr(&branch),
            condnotbr: self.vm_condnotbr(&branch),
            immediate: self.vm_immediate(),
            literal: self.vm_literal(),
            string_freeze: self.vm_string_freeze(),
            load_const: self.vm_load_const(),
            store_const: self.vm_store_const(),
            loop_start: self.vm_loop_start(),
            loop_end: self.vm_loop_end(),
            cover: self.vm_cover(),
            load_ivar: self.vm_load_ivar(),
            store_ivar: self.vm_store_ivar(),
            check_const: self.vm_check_const(),
            check_kw_rest: self.vm_check_kw_rest(),
            check_local: self.vm_check_local(&branch),
            block_arg_proxy: self.vm_block_arg_proxy(),
            singleton_class_def: self.vm_singleton_class_def(),
            block_arg: self.vm_block_arg(),
            block_param_truth: self
                .vm_block_param_op(runtime::block_param_truth as *const () as u64),
            block_param_yields: self
                .vm_block_param_op(runtime::block_param_yields_op as *const () as u64),
            block_param_recv: self.vm_block_param_op(runtime::block_param_recv as *const () as u64),
            block_param_recheck: self
                .vm_block_param_op(runtime::block_param_recheck as *const () as u64),
            check_cvar: self.vm_check_cvar(),
            load_gvar: self.vm_load_gvar(),
            store_gvar: self.vm_store_gvar(),
            load_cvar: self.vm_load_cvar(),
            alias_gvar: self.vm_alias_gvar(),
            store_cvar: self.vm_store_cvar(),
            send_simple: vm_send_simple,
            send: vm_send,
            yield_: self.vm_yield(true),
            yield2: self.vm_yield(false),
            optcase: self.vm_optcase(&branch),
            nilbr: self.vm_nilbr(&branch),
            lambda: self.vm_lambda(),
            array: self.vm_array(),
            array_teq: self.vm_array_teq(runtime::array_teq as *const u8 as _),
            rescue_array_teq: self.vm_array_teq(runtime::rescue_array_teq as *const u8 as _),
            array_any: self.vm_array_any(),
            array_concat: self.vm_array_concat(),
            hash_insert: self.vm_hash_insert(),
            defined_yield: self.vm_defined_yield(),
            defined_const: self.vm_defined_const(),
            defined_method: self.vm_defined_method(),
            defined_gvar: self.vm_defined_gvar(),
            defined_ivar: self.vm_defined_ivar(),
            defined_super: self.vm_defined_super(),
            defined_cvar: self.vm_defined_cvar(),
            class_def: self.vm_class_def(false),
            module_def: self.vm_class_def(true),
            ret,
            method_ret,
            block_break,
            raise_err,
            retry,
            ensure_end,
            redo,
            check_exit,
            concat_regexp: self.vm_concat_regexp(),
            pos: self.vm_pos(),
            neg: self.vm_neg(),
            bitnot: self.vm_bitnot(),
            not: self.vm_not(),
            index: self.vm_index(),
            index_assign: self.vm_index_assign(),
            eq: self.vm_eq_opt_rr(),
            ne: self.vm_ne_opt_rr(),
            lt: self.vm_lt_opt_rr(),
            le: self.vm_le_opt_rr(),
            gt: self.vm_gt_opt_rr(),
            ge: self.vm_ge_opt_rr(),
            teq: self.vm_teq_opt_rr(),
            teq_case: self.vm_teq_case_opt_rr(),
            teq_dispatch: self.vm_teq_dispatch_rr(),
            teq_rescue: self.vm_teq_rescue_rr(),
            load_dvar: self.vm_load_dvar(),
            store_dvar: self.vm_store_dvar(),
            add: add_rr,
            sub: sub_rr,
            mul: mul_rr,
            div: div_rr,
            bitor: or_rr,
            bitand: and_rr,
            bitxor: xor_rr,
            rem: rem_rr,
            pow: pow_rr,
            shl: shl_rr,
            shr: shr_rr,
            init: self.vm_init(),
            expand_array: self.vm_expand_array(),
            undef_method: self.vm_undef_method(),
            alias_method: self.vm_alias_method(),
            hash: self.vm_hash(),
            to_a: toa,
            block_code,
            mov,
            range_incl: self.vm_range(false),
            range_excl: self.vm_range(true),
            concat: self.vm_concat(),
        }
    }

    /// Emit the inline basic-op guard: if `Integer#<bop>` has been replaced,
    /// leave the inline path for `generic` (which dispatches honestly).
    /// Placed *after* the fixnum guard, so it only costs the path it
    /// protects. See `VmBop`.
    fn vm_bop_guard(&mut self, bop: VmBop, generic: &DestLabel) {
        let flag = self.bop_flags.clone();
        monoasm! { &mut self.jit,
            testq [rip + flag], (bop.bit());
            jnz  generic;
        };
    }

    fn fetch2(&mut self) {
        monoasm! { &mut self.jit,
            movsxl rdi, [r13 - 16];  // rdi <- :2:3
            movzxw r15, [r13 - 12];  // r15 <- :1
        };
    }

    fn fetch3(&mut self) {
        monoasm! { &mut self.jit,
            movsxw rsi, [r13 - 16];    // rsi <- :3
            movzxw rdi, [r13 - 14];    // rdi <- :2
            movzxw r15, [r13 - 12];  // r15 <- :1
        };
    }
    ///
    /// Get an address of the slot specified by *reg*.
    ///
    /// ### in
    /// - *reg*: GP which has the slot number.
    ///
    /// ### return
    /// - *reg*: address of the slot
    ///
    fn vm_get_slot_addr(&mut self, reg: GP) {
        let r = reg as u64;
        monoasm! { &mut self.jit,
            negq R(r);
            lea R(r), [r14 + R(r) * 8 - (LFP_SELF)];
        };
    }

    ///
    /// Get a value of the slot specified by *reg*.
    ///
    /// #### in
    /// - *reg*: GP which has the slot number.
    ///
    /// #### out
    /// - *reg*: value of the slot
    ///
    fn vm_get_slot_value(&mut self, reg: GP) {
        let r = reg as u64;
        monoasm! { &mut self.jit,
            negq R(r);
            movq R(r), [r14 + R(r) * 8 - (LFP_SELF)];
        };
    }

    ///
    /// Get a value of the slot specified by *reg* if *reg* is not zero.
    ///
    /// #### in
    /// - *reg*: GP which has the slot number.
    ///
    /// #### out
    /// - *reg*: value of the slot or 0.
    ///
    fn vm_get_slot_value_if_nonzero(&mut self, reg: GP) {
        let r = reg as u64;
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            cmpw R(r), 0;
            jeq exit;
        }
        self.vm_get_slot_value(reg);
        self.jit.bind_label(exit);
    }

    fn fetch_r15(&mut self) {
        monoasm! { &mut self.jit,
            movzxw r15, [r13 - 12];  // r15 <- :1
        };
    }

    fn fetch_addr_r15(&mut self) {
        monoasm! { &mut self.jit,
            movzxw r15, [r13 - 12];  // r15 <- :1
            negq r15;
            lea r15, [r14 + r15 * 8 - (LFP_SELF)];
        };
    }

    fn fetch_val_r15(&mut self) {
        monoasm! { &mut self.jit,
            movzxw r15, [r13 - 12];  // r15 <- :1
            negq r15;
            movq r15, [r14 + r15 * 8 - (LFP_SELF)];
        };
    }

    fn vm_store_r15(&mut self, reg: GP) {
        let exit = self.jit.label();
        let r = reg as u64;
        monoasm! { &mut self.jit,
            testq r15, r15;
            jeq exit;
        };
        self.vm_get_slot_addr(GP::R15);
        monoasm! { &mut self.jit,
            movq [r15], R(r);
        exit:
        };
    }

    fn vm_store_rdi(&mut self, reg: GP) {
        let exit = self.jit.label();
        let r = reg as u64;
        monoasm! { &mut self.jit,
            testq rdi, rdi;
            jeq exit;
        };
        self.vm_get_slot_addr(GP::Rdi);
        monoasm! { &mut self.jit,
            movq [rdi], R(r);
        exit:
        };
    }

    ///
    /// Save a class of the left-hand side value in the inline cache.
    ///
    /// ### in
    /// - rdi: Value
    ///
    /// ### out
    /// - rax: ClassId
    ///
    ///
    /// Save the class of the unary operand in the inline cache, with the
    /// same polymorphic detection as `vm_save_binary_class`: once the cache
    /// is populated, a class change marks the site polymorphic via
    /// opcode_sub.
    ///
    /// ### in
    /// - rdi: Value
    ///
    /// ### destroy
    /// - rax, r8 (+ caller-saved except rdi on the record branch)
    ///
    fn vm_save_lhs_class(&mut self) {
        let get_class = self.get_class.clone();
        let skip = self.jit.label();
        let record = self.jit.label();
        let keep = self.jit.label();
        monoasm! { &mut self.jit,
            call  get_class;
            // Representation refinement (see `BIGNUM_CLASS`): a heap Integer
            // is recorded under the Bignum tag, so a fixnum-profiled site
            // stays monomorphic and the first Bignum operand reads as a
            // class change (POLY stamp + PMC entry) instead of vanishing
            // into `Integer`. `get_class` preserves rdi (the operand).
            cmpl  rax, (INTEGER_CLASS.u32());
            jne   keep;
            testq rdi, 0x1;
            jne   keep;
            movl  rax, (BIGNUM_CLASS.u32());
        keep:
            // r8 <- cached class (0 if the inline cache is empty)
            movl  r8, [r13 + (CLASS1)];
            movl  [r13 + (CLASS1)], rax;
            testq r8, r8;
            jeq   record;      // first population: record without the flag
            cmpl  r8, rax;
            jeq   skip;
            orb   [r13 + (OPCODE_SUB)], (OPCODE_SUB_POLY as i8);
        record:
            // Feed the call site's polymorphic method cache — population and
            // transitions only, see `vm_save_binary_class`. The caller keeps
            // the operand Value in rdi; preserve it (rax as padding). The
            // displaced class rides along in r8 so a class the fixnum fast
            // path stamped (without recording) is captured on displacement.
            pushq rdi;
            pushq rax;
            movq rdi, rbx;
            movq rsi, r12;
            lea  rdx, [r13 - 16];
            movq rcx, r8;          // displaced class (0 = cache was empty)
            movq rax, (runtime::pmc_record_unary);
            call rax;
            popq rax;
            popq rdi;
        skip:
        };
    }

    ///
    /// Save classes of the binary valuees in the inline cache.
    ///
    /// ### in
    /// - rdi: Value
    /// - rsi: Value
    ///
    /// ### destroy
    /// - rax, r8, r9 (+ caller-saved except rdi/rsi/r15 on the record branch)
    ///
    fn vm_save_binary_class(&mut self) {
        let get_class = self.get_class.clone();
        let skip = self.jit.label();
        let set_poly = self.jit.label();
        let record = self.jit.label();
        let keep_l = self.jit.label();
        let keep_r = self.jit.label();
        monoasm! { &mut self.jit,
            call  get_class;
            // Representation refinement (see `BIGNUM_CLASS`): a heap Integer
            // is recorded under the Bignum tag, so a fixnum-profiled site
            // stays monomorphic and the first Bignum operand reads as a
            // class change (POLY stamp + PMC entry) instead of vanishing
            // into `Integer`. `get_class` preserves rdi (the operand).
            cmpl  rax, (INTEGER_CLASS.u32());
            jne   keep_l;
            testq rdi, 0x1;
            jne   keep_l;
            movl  rax, (BIGNUM_CLASS.u32());
        keep_l:
            // r8 <- cached lhs class (0 if the inline cache is empty)
            movl  r8, [r13 + (CLASS1)];
            movl  [r13 + (CLASS1)], rax;
            xchgq rdi, rsi;
            //movq  rdi, rsi;
            call  get_class;
            cmpl  rax, (INTEGER_CLASS.u32());
            jne   keep_r;
            testq rdi, 0x1;
            jne   keep_r;
            movl  rax, (BIGNUM_CLASS.u32());
        keep_r:
            // r9 <- cached rhs class
            movl  r9, [r13 + (CLASS2)];
            movl  [r13 + (CLASS2)], rax;
            xchgq rdi, rsi;
            // Polymorphic detection: once the cache is populated
            // (cached lhs class != 0), if either operand's class
            // differs from what was cached, mark this binop/cmp site
            // polymorphic via opcode_sub so the JIT emits a
            // non-deoptimizing dispatch instead of a monomorphic
            // class guard.
            testq r8, r8;
            jeq   record;      // first population: record without the flag
            cmpl  r8, [r13 + (CLASS1)];
            jne   set_poly;
            cmpl  r9, [r13 + (CLASS2)];
            jne   set_poly;
            jmp   skip;
        set_poly:
            orb   [r13 + (OPCODE_SUB)], (OPCODE_SUB_POLY as i8);
        record:
            // Feed the call site's polymorphic method cache. Population and
            // transitions only — the steady state never gets here — so the
            // C call is off every hot path. The caller contract keeps the
            // operand Values in rdi/rsi (and vm_index_assign's src in r15);
            // preserve them across the call, rcx as alignment padding. The
            // displaced pair still sits in r8/r9 and rides along so classes
            // the fixnum fast path stamped (without recording) are captured
            // the moment they leave the inline cache.
            pushq rdi;
            pushq rsi;
            pushq r15;
            pushq rcx;
            movq rdi, rbx;
            movq rsi, r12;
            lea  rdx, [r13 - 16];  // r13 = next instruction; the cache is ours
            movq rcx, r8;          // displaced lhs class (0 = cache was empty)
            movq r8, r9;           // displaced rhs class
            movq rax, (runtime::pmc_record_binary);
            call rax;
            popq rcx;
            popq r15;
            popq rsi;
            popq rdi;
        skip:
        };
    }

    /// CLASS2 is unused by unary lookup. Remember the first fixnum there
    /// so alternation with a Float need not call the generic helper on
    /// every fixnum. If it came first, vm_save_lhs_class records it on
    /// displacement. Otherwise the generic path records both classes now.
    /// After that, leave CLASS1 to track the other receivers.
    fn vm_save_unary_integer(&mut self, generic: &DestLabel) {
        let int_class = INTEGER_CLASS.u32();
        let done = self.jit.label();
        monoasm! { &mut self.jit,
            cmpl  [r13 + (CLASS2)], (int_class);
            jeq   done;
            movl  [r13 + (CLASS2)], (int_class);
            cmpl  [r13 + (CLASS1)], 0;
            jne   generic;
            movl  [r13 + (CLASS1)], (int_class);
        done:
        };
    }

    /// Fixnum-fast-path IC stamp. Not an unconditional store: a cached
    /// non-Integer pair being displaced by a fixnum/fixnum execution is a
    /// class change the profile must not lose — the old silent overwrite is
    /// how a site mono-compiled for a `NilClass` operand (dewasm DOOM's
    /// first-frame `@prev` fill) kept failing its guard 296k times while
    /// never reading as polymorphic: every deopt re-executed right here,
    /// which re-stamped `Integer`/`Integer` without touching POLY, so the
    /// `BecamePolymorphic` heal's gate never opened and the PMC never
    /// learned the site takes Integer receivers at all. On displacement,
    /// route this one execution through *generic* — the slow path stamps
    /// POLY, records both pairs in the PMC (displaced pair included), and
    /// computes the same result the fast path would have — preserving the
    /// invariant the compile-time gates rest on: a POLY site's PMC always
    /// holds every observed class. Steady state is two compares and no
    /// stores. Clobbers only the flags.
    fn vm_save_binary_integer(&mut self, generic: &DestLabel) {
        let int_class: u32 = INTEGER_CLASS.into();
        let stamp = self.jit.label();
        let done = self.jit.label();
        monoasm! { &mut self.jit,
            cmpl  [r13 + (CLASS1)], 0;
            jeq   stamp;           // first population: record without the flag
            cmpl  [r13 + (CLASS1)], (int_class);
            jne   generic;         // displacing a non-Integer pair: full save
            cmpl  [r13 + (CLASS2)], (int_class);
            jne   generic;
            jmp   done;            // steady state: already Integer/Integer
        stamp:
            movl  [r13 + (CLASS1)], (int_class);
            movl  [r13 + (CLASS2)], (int_class);
        done:
        };
    }

    ///
    /// Check the result of a runtime helper (`None` = error) after reloading
    /// the LFP.
    ///
    /// A helper may run Ruby code (an operator, `[]`, `hash`, `to_s`, ...)
    /// that is `binding` / `eval` or calls them on this frame, which moves the
    /// frame to the heap and redirects the cfp's LFP slot. r14 must be read
    /// again before the result is stored or any local is touched, and before
    /// `raise` reads the frame's meta.
    ///
    fn vm_handle_error(&mut self) {
        self.restore_lfp();
        self.vm_handle_error_no_reload();
    }

    ///
    /// Check the result of a call whose return path already reloaded the LFP
    /// (`pop_frame`).
    ///
    fn vm_handle_error_no_reload(&mut self) {
        let raise = self.entry_raise();
        monoasm! { &mut self.jit,
            testq rax, rax;
            jeq  raise;
        };
    }

    fn vm_generic_unop(&mut self, generic: &DestLabel, func: UnaryOpFn) {
        self.jit.bind_label(generic.clone());
        self.vm_save_lhs_class();
        // is_func_call = (operand slot == self slot 0); the operand slot is the
        // `:2` bytecode operand at [r13 - 14]. Passed to the helper in rcx (the
        // 4th C-arg) for its method-visibility fallback.
        monoasm! { &mut self.jit,
            movzxw rax, [r13 - 14];
            xorq  rcx, rcx;
            testq rax, rax;
            seteq cl;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
        };
        self.call_unop(func);
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
    }

    fn vm_generic_binop(&mut self, generic: &DestLabel, func: BinaryOpFn) {
        self.jit.bind_label(generic.clone());
        self.vm_save_binary_class();
        // is_func_call = (lhs slot == self slot 0); the lhs slot is the `:2`
        // bytecode operand at [r13 - 14]. Passed to the helper in r8 (the 5th
        // C-arg) for its method-visibility fallback.
        monoasm! { &mut self.jit,
            movzxw rax, [r13 - 14];
            xorq  r8, r8;
            testq rax, rax;
            seteq r8;
            // The operator's pc, for the helper (`Executor::site_pc`).
            lea   rax, [r13 - 16];
            movq  [rbx + (EXECUTOR_SITE_PC)], rax;
        };
        self.call_binop(func);
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
    }

    /// Expand array
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// |len|dst|src| op||rst|   |       |
    /// +---+---+---+---++---+---+---+---+
    ///
    /// src: the source resister
    /// dst: the start of destination reginsters
    /// len: the number of destination registers
    /// rst: the position of *rest* register.
    ///
    /// ex)
    ///     a, *b, c = ...
    ///     len = 3
    ///     rst = 1
    /// ~~~
    fn vm_expand_array(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        monoasm! { &mut self.jit,
            // r9 <- rst
            movzxw r9, [r13 - 8];
            // r8 <- len
            movq r8, rsi;
            // rcx <- dst
            negq rdi;
            lea rcx, [r14 + rdi * 8 - (LFP_SELF)];
            // rdx <- *src
            negq r15;
            movq rdx, [r14 + r15 * 8 - (LFP_SELF)];
            // rdi <- &mut Executor, rsi <- &mut Globals
            movq rdi, rbx;
            movq rsi, r12;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::expand_array);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    /// Undef method
    ///
    /// ~~~text
    ///                  -8      -4
    /// +---+---+---+---++---+---+---+---+
    /// | undef |   | op||       |       |
    /// +---+---+---+---++---+---+---+---+
    ///
    /// undef: a symbol
    /// ~~~
    fn vm_undef_method(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, [r13 - 16];
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::undef_method);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    /// Alias method
    /// Alias method
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | op|new|old|   ||       |       |
    /// +---+---+---+---++---+---+---+---+
    ///
    /// new: register holding the new name (Symbol or String Value)
    /// old: register holding the old name (Symbol or String Value)
    /// ~~~
    fn vm_alias_method(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_value(GP::R15);
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rdx, rdi;  // old
            movq rcx, r15;  // new
            movq rdi, rbx;
            movq rsi, r12;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::alias_method);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    /// Concatenate string
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | op|ret|reg|len||       |       |
    /// +---+---+---+---++---+---+---+---+
    ///
    /// ret: return register
    /// reg: the start of argument registers
    /// len: the number of argument registers
    /// ~~~
    fn vm_concat(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_addr(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rcx, rsi;
            movq rdx, rdi;
            movq rdi, rbx;
            movq rsi, r12;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::concatenate_string);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_concat_regexp(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_addr(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rcx, rsi;
            movq rdx, rdi;
            movq rdi, rbx;
            movq rsi, r12;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::concatenate_regexp);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_loop_start(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let compile = self.jit.label();
        let cont = self.jit.label();
        self.vm_execute_gc();
        {
            let count = self.jit.label();
            let low = self.jit.label();
            self.jit.branch_if_captured(&cont);
            // The codeptr slot holds 0 (not yet compiled — count toward the
            // threshold), the 1-sentinel (a compile bailed — keep
            // interpreting, never retry; see `gen_compile_loop`), or the
            // compiled loop's address. Without the sentinel a bailing loop
            // (e.g. a body containing `eval`) re-fired the compiler on
            // every iteration once the counter crossed the threshold —
            // ~100k aborted compiles for a 100k-iteration loop. Mirrors
            // the aarch64 `vm_loop_start`, which has carried the sentinel
            // all along (`clear_loop_jit_entries` already preserves it).
            monoasm! { &mut self.jit,
                movq rax, [r13 + (LOOP_ENTRY)];
                cmpq rax, 1;
                jbe  low;
                jmp rax;
            low:
                jne  count;
                jmp  cont;
            count:
                addl [r13 + (LOOP_COUNT)], 1;
                cmpl [r13 + (LOOP_COUNT)], (count_loop_start_compile());
                jae   compile;
            };
        };
        self.jit.bind_label(cont.clone());
        self.fetch_and_dispatch();
        self.gen_compile_loop(&compile, &cont);
        label
    }

    fn vm_loop_end(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_and_dispatch();
        label
    }

    /// op 9 `Cover`: add one to the counter at the address in the second
    /// word (`crate::coverage`).
    fn vm_cover(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        monoasm! { &mut self.jit,
            movq rax, [r13 - 8];
            addq [rax], 1;
        };
        self.fetch_and_dispatch();
        label
    }

    fn vm_immediate(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_r15();
        monoasm! { &mut self.jit,
            movq rax, [r13 - 8];
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_literal(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_r15();
        monoasm! { &mut self.jit,
            movq rdi, [r13 - 8];
            movq rax, (Value::value_deep_copy);
            call rax;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    /// op 8 `StringFreeze`: slot[:1] <- string_freeze_literal(vm, globals,
    /// the literal Value at [pc - 8]) -> Option (the redefined `freeze` may
    /// raise).
    fn vm_string_freeze(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_r15();
        monoasm! { &mut self.jit,
            movq rdx, [r13 - 8];
            movq rdi, rbx;
            movq rsi, r12;
            // The redefined method's caller is the literal's call site.
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::string_freeze_literal);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_array(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        monoasm! { &mut self.jit,
            movl rdx, rdi;
            movq rdi, rbx;
            movq rsi, r12;
            lea  rcx, [r14 - (LFP_SELF)];
            movq rax, (runtime::gen_array);
            call rax;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    /// Shared generator for op 40 (`ArrayTEq`, `f` = runtime::array_teq)
    /// and op 44 (rescue-splat variant, `f` = runtime::rescue_array_teq).
    fn vm_array_teq(&mut self, f: u64) -> CodePtr {
        let label = self.jit.get_current_address();
        monoasm! { &mut self.jit,
            movzxw rdi, [r13 - 14];     // rdi <- :2
            movsxw rsi, [r13 - 16];     // rsi <- :3
            movl   r15, rdi;
        }
        self.vm_get_slot_value(GP::Rdi);
        self.vm_get_slot_value(GP::Rsi);
        monoasm! { &mut self.jit,
            movq rdx, rdi;
            movq rcx, rsi;
            movq rdi, rbx;
            movq rsi, r12;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (f);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_array_any(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        monoasm! { &mut self.jit,
            movzxw rdi, [r13 - 14];     // rdi <- :2 (reg, also dst)
            movl   r15, rdi;
        }
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rdx, rdi;
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::array_any);
            call rax;
        };
        // array_any returns a plain `Value` and cannot raise.
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_lambda(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        self.vm_get_slot_addr(GP::R15);
        monoasm! { &mut self.jit,
            movl rdx, rdi;
            movq rdi, rbx;
            movq rsi, r12;
            lea  rcx, [r13 - 16];
            movq rax, (runtime::gen_lambda);
            call rax;
        }
        self.restore_lfp();
        monoasm! { &mut self.jit,
            movzxw rdi, [r13 - 12];  // r15 <- :1
            negq rdi;
            lea  rdi, [r14 + rdi * 8 - (LFP_SELF)];
            movq [rdi], rax;
        }
        self.fetch_and_dispatch();
        label
    }

    fn vm_hash(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_addr(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rdx, rdi;      // src: *const Value
            movzxw rcx, rsi;    // len: usize
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::gen_hash);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    /// op 42 `HashInsert`: hash_insert(vm, globals, src, len, hash). The
    /// hash slot (:1) doubles as the destination (the runtime returns the
    /// same hash).
    fn vm_hash_insert(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_addr(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rdx, rdi;      // src: *const Value
            movzxw rcx, rsi;    // len: usize
            // r8 <- hash value (from slot r15, keeping r15 for the store)
            movq r8, r15;
            negq r8;
            movq r8, [r14 + r8 * 8 - (LFP_SELF)];
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::hash_insert);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    /// op 41 `ArrayConcat`: array_concat(vm, globals, dst, src). The dst
    /// slot (:1) doubles as the destination (the runtime returns dst).
    fn vm_array_concat(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rcx, rdi;      // src: Value
            // rdx <- dst value (from slot r15, keeping r15 for the store)
            movq rdx, r15;
            negq rdx;
            movq rdx, [r14 + rdx * 8 - (LFP_SELF)];
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::array_concat);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_range(&mut self, exclude_end: bool) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        self.vm_get_slot_value(GP::Rsi);
        monoasm! { &mut self.jit,
            movq rdx, rbx;
            movq rcx, r12;
            movl r8, (if exclude_end {1} else {0});
            movq rax, (runtime::gen_range);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    //
    // +---+---+---+---++---+---+---+---+
    // | op|ret|bas|idx||basecls|idxclas|
    // +---+---+---+---++---+---+---+---+
    //
    fn vm_index(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi); // base: Value
        self.vm_get_slot_value(GP::Rsi); // idx: Value
        // Record (base, idx) classes into the inline cache and mark the
        // site polymorphic on a class change — same machine-level
        // bookkeeping as the binops, so the helper no longer needs the
        // ClassIdSlot pointer.
        self.vm_save_binary_class();
        // is_func_call = (base slot == self, slot 0): a literal `self[i]`
        // reaches a private `#[]`; any other receiver enforces visibility.
        // The base slot is the `:2` bytecode operand at [r13 - 14].
        monoasm! { &mut self.jit,
            movzxw rax, [r13 - 14];
            xorq r8, r8;
            testq rax, rax;
            seteq r8;
            movq rdx, rdi; // base: Value
            movq rcx, rsi; // idx: Value
            movq rdi, rbx; // &mut Interp
            movq rsi, r12; // &mut Globals
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::get_index);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_index_assign(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_value(GP::R15); // src: Value
        self.vm_get_slot_value(GP::Rdi); // base: Value
        self.vm_get_slot_value(GP::Rsi); // idx: Value
        // Record (base, idx) classes and mark polymorphic on change — see
        // `vm_index`. Destroys rax/r8/r9 only; r15 (src) survives.
        self.vm_save_binary_class();
        // is_func_call = (base slot == self, slot 0): `self[i] = v` reaches a
        // private `#[]=`. The base slot is the `:2` operand at [r13 - 14].
        monoasm! { &mut self.jit,
            movzxw rax, [r13 - 14];
            xorq r9, r9;
            testq rax, rax;
            seteq r9;
            movq rdx, rdi; // base: Value
            movq rcx, rsi; // idx: Value
            movq r8, r15;  // src: Value
            movq rdi, rbx; // &mut Interp
            movq rsi, r12; // &mut Globals
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::set_index);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    //
    // +---+---+---+---++---+---+---+---+
    // | op|dst| outer ||               |
    // +---+---+---+---++---+---+---+---+
    //
    //
    // +---+---+---+---++---+---+---+---+
    // | op|dst|out|slt||               |
    // +---+---+---+---++---+---+---+---+
    //
    // The `&block` parameter's slot (`slt`, 0: anonymous) in the frame
    // `out` levels up: an assigned value is forwarded as is; an empty slot
    // (0, never assigned) means the frame's block handler, a proxy
    // re-encoded with the extra depth. `out == 0` is done here (the depth
    // grows by exactly 1); `out > 0` counts the frames in between at run
    // time (`runtime::block_arg_forward`).
    fn vm_block_arg_proxy(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let raise = self.entry_raise();
        let forward = self.jit.label();
        let from_frame = self.jit.label();
        let exit = self.jit.label();
        self.fetch3();
        monoasm! { &mut self.jit,
            testq rdi, rdi;
            jnz  forward;
            movq rax, r14;
            testq rsi, rsi;
            jz   from_frame;
            negq rsi;
            movq rdx, [rax + rsi * 8 - (LFP_SELF)];
            testq rdx, rdx;
            jz   from_frame;
            movq rax, rdx;
            jmp  exit;
        from_frame:
            movq rax, [rax - (LFP_BLOCK)];
            movq rdi, (Value::nil().id());
            testq rax, rax;
            cmoveqq rax, rdi;
            testq rax, 0b1;
            jeq exit;
            addq rax, 0b10;
            jmp  exit;
        forward:
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, r14;
            lea  rcx, [r13 - 16];
            movq rax, (runtime::block_arg_forward);
            call rax;
            testq rax, rax;
            jz raise;
        exit:
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    //
    // +---+---+---+---++---+---+---+---+
    // | op|dst| outer ||               |
    // +---+---+---+---++---+---+---+---+
    //
    fn vm_block_arg(&mut self) -> CodePtr {
        self.vm_block_param_op(runtime::block_arg as *const () as u64)
    }

    /// An instruction with `BlockArg`'s operands, answered by
    /// `func(vm, globals, lfp, pc) -> Option<Value>`: `BlockArg` itself
    /// and the `BlockParam*` family.
    fn vm_block_param_op(&mut self, func: u64) -> CodePtr {
        let label = self.jit.get_current_address();
        let raise = self.entry_raise();
        self.fetch2();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, r14;
            lea  rcx, [r13 - 16];
            movq rax, (func);
            call rax;
            testq rax, rax;
            jz raise;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    fn vm_defined_const(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_addr_r15();
        monoasm! { &mut self.jit,
            movq rdx, r15;
            movl rcx, [r13 - 8];
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::defined_const);
            call rax;
        };
        self.fetch_and_dispatch();
        label
    }

    fn vm_defined_gvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_addr_r15();
        monoasm! { &mut self.jit,
            movl rdx, [r13 - 8];
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::defined_gvar);
            call rax;
            movq [r15], rax;
        }
        self.fetch_and_dispatch();
        label
    }

    fn vm_defined_cvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_addr_r15();
        monoasm! { &mut self.jit,
            movl rdx, [r13 - 8];
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::defined_cvar);
            call rax;
            movq [r15], rax;
        }
        self.fetch_and_dispatch();
        label
    }

    fn vm_defined_ivar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_addr_r15();
        monoasm! { &mut self.jit,
            movq rdx, r15;
            movl rcx, [r13 - 8];
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::defined_ivar);
            call rax;
        };
        self.fetch_and_dispatch();
        label
    }

    fn vm_defined_method(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_addr(GP::R15);
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq rdx, r15;
            movq rcx, rdi;
            movl r8, [r13 - 8];
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            // The instruction's pc, for the helper (`Executor::site_pc`).
            lea  rax, [r13 - 16];
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            movq rax, (runtime::defined_method);
            call rax;
        };
        self.fetch_and_dispatch();
        label
    }

    fn vm_defined_yield(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_addr_r15();
        monoasm! { &mut self.jit,
            movq rdx, r15;
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::defined_yield);
            call rax;
            movq [r15], rax;
        }
        self.fetch_and_dispatch();
        label
    }

    fn vm_defined_super(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch_addr_r15();
        monoasm! { &mut self.jit,
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::defined_super);
            call rax;
            movq [r15], rax;
        }
        self.fetch_and_dispatch();
        label
    }

    fn vm_not(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let generic = self.jit.label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi); // rdi <- lhs
        self.vm_generic_unop(&generic, not_value);
        label
    }

    fn vm_bitnot(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let generic = self.jit.label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi); // rdi <- lhs
        self.vm_generic_unop(&generic, bitnot_value);
        label
    }

    fn vm_neg(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let generic = self.jit.label();
        let overflow = self.jit.label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi); // rdi <- lhs
        self.guard_rdi_fixnum(&generic);
        self.vm_bop_guard(VmBop::Neg, &generic);
        self.vm_save_unary_integer(&generic);
        monoasm! { &mut self.jit,
            movq rax, rdi;  // save original tagged value for overflow case
            sarq rdi, 1;
            negq rdi;
            jo   overflow;  // i64 negation overflow (MIN_I64)
            // Check if result fits in i63: add rdi to itself and check overflow
            addq rdi, rdi;
            jo   overflow;  // value doesn't fit in i63
            orq  rdi, 1;    // set fixnum tag bit
        };
        self.vm_store_r15(GP::Rdi);
        self.fetch_and_dispatch();
        // Overflow path: restore original tagged value and fall through to generic
        self.jit.bind_label(overflow);
        monoasm! { &mut self.jit,
            movq rdi, rax;
        };
        self.vm_generic_unop(&generic, neg_value);
        label
    }

    fn vm_pos(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let generic = self.jit.label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi); // rdi <- lhs
        monoasm! { &mut self.jit,
            testq rdi, 0x1;
            jz generic;
        }
        self.vm_bop_guard(VmBop::Pos, &generic);
        self.vm_save_unary_integer(&generic);
        self.vm_store_r15(GP::Rdi);
        self.fetch_and_dispatch();
        self.vm_generic_unop(&generic, pos_value);
        label
    }

    fn int_add(&mut self, generic: DestLabel) {
        monoasm! { &mut self.jit,
            movq rax, rdi;
            subb rax, 1;
            addq rax, rsi;
            jo generic;
        };
    }

    fn int_sub(&mut self, generic: DestLabel) {
        monoasm! { &mut self.jit,
            movq rax, rdi;
            subq rax, rsi;
            jo generic;
            addb rax, 1;
        };
    }

    fn vm_binops_opt(
        &mut self,
        opt_func: fn(&mut Codegen, DestLabel),
        generic_func: BinaryOpFn,
        bop: VmBop,
    ) -> CodePtr {
        let common = self.jit.label();
        let ptr = self.jit.get_current_address();
        let generic = self.jit.label();
        let exit = self.jit.label();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        self.vm_get_slot_value(GP::Rsi);
        self.guard_rdi_rsi_fixnum(&generic);
        self.vm_bop_guard(bop, &generic);
        self.jit.bind_label(common.clone());
        self.vm_save_binary_integer(&generic);
        opt_func(self, generic.clone());
        self.vm_store_r15(GP::Rax);
        self.jit.bind_label(exit.clone());
        self.fetch_and_dispatch();

        self.vm_generic_binop(&generic, generic_func);
        monoasm! { &mut self.jit, jmp exit; };

        ptr
    }

    fn vm_binops(&mut self, func: BinaryOpFn) -> CodePtr {
        let common = self.jit.label();
        let ptr = self.jit.get_current_address();
        self.fetch3();
        self.vm_get_slot_value(GP::Rdi);
        self.vm_get_slot_value(GP::Rsi);
        self.vm_generic_binop(&common, func);
        self.fetch_and_dispatch();

        ptr
    }

    fn vm_check_local(&mut self, branch: &DestLabel) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            testq r15, r15;
            jne  branch;
        };
        self.fetch_and_dispatch();
        label
    }

    fn vm_check_kw_rest(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let exit = self.jit.label();
        self.fetch2();
        self.vm_get_slot_addr(GP::R15);
        monoasm! { &mut self.jit,
            cmpq [r15], (NIL_VALUE);
            jne  exit;
            movq rax, (runtime::empty_hash);
            call rax;
            movq [r15], rax;
        exit:
        };
        self.fetch_and_dispatch();
        label
    }

    // `CondBr` counts which way it goes in its second word
    // (`bytecode::BRANCH_TAKEN_COUNT`); `r13` is past the instruction once
    // `fetch2` has run.
    fn vm_condbr(&mut self, branch: &DestLabel) -> CodePtr {
        let label = self.jit.get_current_address();
        let taken = self.jit.label();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            orq r15, 0x10;
            cmpq r15, (FALSE_VALUE);
            jne taken;
            addl [r13 - (16 - BRANCH_NOT_TAKEN_COUNT)], 1;
        };
        self.fetch_and_dispatch();
        monoasm! { &mut self.jit,
        taken:
            addl [r13 - (16 - BRANCH_TAKEN_COUNT)], 1;
            jmp branch;
        };
        label
    }

    fn vm_nilbr(&mut self, branch: &DestLabel) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            cmpq r15, (NIL_VALUE);
            je branch;
        };
        self.fetch_and_dispatch();
        label
    }

    fn vm_condnotbr(&mut self, branch: &DestLabel) -> CodePtr {
        let label = self.jit.get_current_address();
        let taken = self.jit.label();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            orq r15, 0x10;
            cmpq r15, (FALSE_VALUE);
            jeq taken;
            addl [r13 - (16 - BRANCH_NOT_TAKEN_COUNT)], 1;
        };
        self.fetch_and_dispatch();
        monoasm! { &mut self.jit,
        taken:
            addl [r13 - (16 - BRANCH_TAKEN_COUNT)], 1;
            jmp branch;
        };
        label
    }

    fn vm_optcase(&mut self, branch: &DestLabel) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        self.vm_get_slot_addr(GP::R15);
        monoasm! { &mut self.jit,
            movl rdx, rdi;
            movq rcx, [r15];
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::opt_case);
            call rax;
            movl rdi, rax;
            jmp branch;
        };
        label
    }
}

