//! aarch64 VM construction (`construct_vm`), every bytecode opcode
//! handler (`a64_op_*`), and BOP de-optimization.
//!
//! Counterpart of `arch/x86_64/vmgen.rs` (+ its `vmgen/` submodules).

use super::*;
use monoasm_macro::monoasm_arm64;
use crate::bytecode::layout::{
    CACHED_CLASS1, CACHED_CLASS2, LOOP_COUNTER, LOOP_JIT_ENTRY, OPCODE_SUB_BYTE,
};
use crate::bytecode::{BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT, OPCODE_SUB_POLY};

mod definition;
pub mod init_method;
mod method_call;
mod variables;



impl Codegen {
    /// Emit the shared chain-deopt post-call continuation stub — twin of the
    /// x86 `gen_chain_cont_stub` (see its doc for the contract). Entered by
    /// `ret` from a converted frame's callee: `x29` is this frame's frame
    /// pointer again, `x0` holds the result (0 = error signal), `sp` points
    /// at the cont frame (`[sp]` call-site pc, `[sp + 8]` the walk's
    /// per-site continuation word). aarch64's `entry_raise` takes the pc
    /// unchanged in x21, so the error branch needs no `+1` adjustment.
    pub(in crate::codegen) fn gen_chain_cont_stub(&mut self) {
        let label = self.jit.label();
        let fetch = self.vm_fetch();
        let raise = self.entry_raise();
        let error = self.jit.label();
        let no_store = self.jit.label();
        self.jit.bind_label(label.clone());
        monoasm_arm64!(&mut self.jit,
            // pop_frame: EXEC.cfp + LFP from x29 (x29-derived, so correct
            // regardless of what the callee left in the global registers).
            sub x10, x29, #(BP_CFP as u32);
            str x10, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];
            ldr x9, [sp, #(8)];
            ldr x(PC.0), [sp];
            add sp, sp, #(16);
            cbz x0, error;
            // Resume pc: call-site pc + per-opcode-size advance (low 32 bits
            // of the continuation word).
            lsl x10, x9, #(32);
            lsr x10, x10, #(32);
            add x(PC.0), x(PC.0), x10;
            // conv(dst) (0 = no destination slot).
            lsr x9, x9, #(32);
            cbz x9, no_store;
            sub x10, x(LFP.0), x9;
            str x0, [x10];
        no_store:
            b fetch;
        error:
            b raise;
        );
        self.chain_cont_stub = label;
    }

    pub(in crate::codegen) fn gen_vm_handlers(&mut self) -> VmHandlers {
        self.a64_gen_entry_raise();
        self.a64_gen_stack_overflow();
        self.a64_gen_exec_gc();
        self.a64_gen_write_barrier();
        self.a64_gen_ivar_ty_observe();
        // f64_to_val helper (D0 f64 -> X0 boxed Value), used by `FprToStack`.
        let f64_to_val = self.f64_to_val.clone();
        self.a64_gen_f64_to_val(&f64_to_val);
        self.a64_gen_yield_block();
        self.a64_gen_vm_bind_args();
        let vm_entry = self.jit.label();
        let entry_fetch = self.jit.label();
        // vm_entry: establish the frame pointer (x86: `pushq rbp; movq rbp,rsp`).
        monoasm_arm64!(&mut self.jit,
            vm_entry:
            stp x29, x30, [sp, #(-16)]!;
            mov x29, sp;
            entry_fetch:
        );
        self.a64_fetch_and_dispatch();
        self.vm_fetch = entry_fetch;
        self.vm_entry = vm_entry;

        let init_method = self.a64_op_init_method();
        let immediate = self.a64_op_immediate();
        let literal = self.a64_op_literal();
        let string_freeze = self.a64_op_string_freeze();
        let mov = self.a64_op_mov();
        let ret = self.a64_op_ret();
        let add_rr = self.a64_op_iadd(false);
        let sub_rr = self.a64_op_iadd(true);
        let mul_rr = self.a64_op_muldiv(mul_values);
        let div_rr = self.a64_op_muldiv(div_values);

        // loop_end (15): just advance to the next instruction.
        // loop_start (14): drives the loop (partial) JIT and polls GC/signals
        // on the back-edge (see `a64_op_loop_start`).
        let loop_end = self.a64_op_loop();
        let cover = self.a64_op_cover();
        let loop_start = self.a64_op_loop_start();

        // branches (the shared `branch` target lives inside `br_inst`).
        let (br_inst, branch) = self.a64_op_br();
        let condbr = self.a64_op_condbr(&branch, false);
        let condnotbr = self.a64_op_condbr(&branch, true);
        let check_local = self.a64_op_check_local(&branch);
        let nilbr = self.a64_op_nilbr(&branch);
        let optcase = self.a64_op_optcase(&branch);
        let lambda = self.a64_op_lambda();

        // integer comparisons (fixnum fast path; generic runtime fallback).
        // ops 140-146 and 150-156 share these single copies (the latter range
        // is emitted when the result feeds a branch).
        let eq = self.a64_op_cmp(Cond::Eq, cmp_eq_values as *const () as u64, VmBop::Eq);
        let ne = self.a64_op_cmp(Cond::Ne, cmp_ne_values as *const () as u64, VmBop::Ne);
        let lt = self.a64_op_cmp(Cond::Lt, cmp_lt_values as *const () as u64, VmBop::Lt);
        let le = self.a64_op_cmp(Cond::Le, cmp_le_values as *const () as u64, VmBop::Le);
        let gt = self.a64_op_cmp(Cond::Gt, cmp_gt_values as *const () as u64, VmBop::Gt);
        let ge = self.a64_op_cmp(Cond::Ge, cmp_ge_values as *const () as u64, VmBop::Ge);
        let teq = self.a64_op_cmp(Cond::Eq, cmp_teq_values as *const () as u64, VmBop::TEq);
        // Funcall-semantics TEq for the optimizable opcode (case/when
        // and rescue matching).
        let teq_case = self.a64_op_cmp(Cond::Eq, cmp_teq_case_values as *const () as u64, VmBop::TEq);
        let teq_dispatch = self.a64_op_cmp(
            Cond::Eq,
            cmp_teq_dispatch_values as *const () as u64,
            VmBop::TEq,
        );
        // RescueTEq: no fixnum fast path (a non-Module clause must
        // raise TypeError, so everything goes through the runtime
        // helper).
        let teq_rescue = self.a64_op_cmp_generic(runtime::rescue_teq as *const () as u64);
        let method_def = self.a64_op_method_def();
        let send_simple = self.a64_op_send(true);
        let send = self.a64_op_send(false);

        let yield_simple = self.a64_op_yield(true);
        let yield_op = self.a64_op_yield(false);

        // break / raise / retry / redo / ensure-end: set an error and route
        // through entry_raise, which handle_error turns into the right control
        // flow (break value / re-raise / retry / redo).
        let method_ret = self.a64_op_err1(runtime::err_method_return as *const () as u64, true);
        let block_break = self.a64_op_err1(runtime::err_block_break as *const () as u64, true);
        let raise_err = self.a64_op_err_raise();
        let retry_op = self.a64_op_err1(runtime::err_retry as *const () as u64, false);
        let redo_op = self.a64_op_err1(runtime::err_redo as *const () as u64, false);
        let ensure_end = self.a64_op_ensure_end();
        let check_exit = self.a64_op_check_exit();

        let class_def = self.a64_op_class_def(false);
        let module_def = self.a64_op_class_def(true);
        let singleton_class_def = self.a64_op_singleton_class_def();

        let load_const = self.a64_op_load_const(runtime::vm_get_constant as *const () as u64);
        let check_const = self.a64_op_load_const(runtime::vm_check_constant as *const () as u64);
        let store_const = self.a64_op_store_const();

        let load_ivar = self.a64_op_load_ivar();
        let store_ivar = self.a64_op_store_ivar();

        // `defined?` family (ops 64-69): each computes a truthy/nil result.
        // const/method/ivar write through a *mut Value (dst address);
        // yield/super return the Value and we store it.
        let defined_yield = self.a64_op_defined_to_dst(runtime::defined_yield as *const () as u64);
        let defined_super = self.a64_op_defined_to_dst(runtime::defined_super as *const () as u64);
        let defined_const = self.a64_op_defined_const();
        let defined_method = self.a64_op_defined_method();
        let defined_gvar = self.a64_op_defined_gvar();
        let defined_ivar = self.a64_op_defined_ivar();
        let defined_cvar = self.a64_op_defined_cvar();

        // literal constructors / aggregate ops
        let array = self.a64_op_array();
        let array_teq = self.a64_op_array_teq(runtime::array_teq as *const () as u64);
        let rescue_array_teq = self.a64_op_array_teq(runtime::rescue_array_teq as *const () as u64);
        let array_any = self.a64_op_array_any();
        let array_concat = self.a64_op_array_concat();
        let hash = self.a64_op_hash();
        let hash_insert = self.a64_op_hash_insert();
        let concat = self.a64_op_concat(runtime::concatenate_string as *const () as u64);
        let concat_regexp = self.a64_op_concat(runtime::concatenate_regexp as *const () as u64);
        let range_incl = self.a64_op_range(false);
        let range_excl = self.a64_op_range(true);
        let expand_array = self.a64_op_expand_array();

        let index = self.a64_op_index();
        let index_assign = self.a64_op_index_assign();

        let singleton_method_def = self.a64_op_singleton_method_def();

        let alias_method = self.a64_op_alias_method();
        let undef_method = self.a64_op_undef_method();

        let load_gvar = self.a64_op_load_gvar();
        let store_gvar = self.a64_op_store_var(runtime::set_global_var as *const () as u64);
        let load_cvar = self.a64_op_load_cvar();
        let store_cvar = self.a64_op_store_var(runtime::set_class_var as *const () as u64);
        let alias_gvar = self.a64_op_alias_gvar();

        let block_arg = self.a64_op_block_arg();
        let block_param_truth =
            self.a64_op_block_param(runtime::block_param_truth as *const () as u64);
        let block_param_yields =
            self.a64_op_block_param(runtime::block_param_yields_op as *const () as u64);
        let block_param_recv =
            self.a64_op_block_param(runtime::block_param_recv as *const () as u64);
        let block_param_recheck =
            self.a64_op_block_param(runtime::block_param_recheck as *const () as u64);
        let check_cvar = self.a64_op_check_cvar();
        let check_kw_rest = self.a64_op_check_kw_rest();

        let load_dvar = self.a64_op_load_dvar();
        let store_dvar = self.a64_op_store_dvar();

        let block_arg_proxy = self.a64_op_block_arg_proxy();

        let to_a = self.a64_op_to_a();
        let block_code = self.a64_op_block_code();

        // remaining binary operators (ops 164-170): bitor/bitand/bitxor/
        // rem/pow/shl/shr -- no fixnum fast path, straight to the runtime op.
        let bitor = self.a64_op_binop(bitor_values);
        let bitand = self.a64_op_binop(bitand_values);
        let bitxor = self.a64_op_binop(bitxor_values);
        let rem = self.a64_op_binop(rem_values);
        let pow = self.a64_op_binop(pow_values);
        let shl = self.a64_op_binop(shl_values);
        let shr = self.a64_op_binop(shr_values);

        // unary operators (ops 121-124): pos, neg, bitnot, not
        let pos = self.a64_op_unop(pos_value as *const () as u64);
        let neg = self.a64_op_unop(neg_value as *const () as u64);
        let bitnot = self.a64_op_unop(bitnot_value as *const () as u64);
        let not = self.a64_op_unop(not_value as *const () as u64);

        VmHandlers {
            singleton_method_def,
            method_def,
            br_inst,
            condbr,
            condnotbr,
            immediate,
            literal,
            string_freeze,
            load_const,
            store_const,
            loop_start,
            loop_end,
            cover,
            load_ivar,
            store_ivar,
            check_const,
            check_kw_rest,
            check_local,
            block_arg_proxy,
            singleton_class_def,
            block_arg,
            block_param_truth,
            block_param_yields,
            block_param_recv,
            block_param_recheck,
            check_cvar,
            load_gvar,
            store_gvar,
            load_cvar,
            alias_gvar,
            store_cvar,
            send_simple,
            send,
            yield_: yield_simple,
            yield2: yield_op,
            optcase,
            nilbr,
            lambda,
            array,
            array_teq,
            rescue_array_teq,
            array_any,
            array_concat,
            hash_insert,
            defined_yield,
            defined_const,
            defined_method,
            defined_gvar,
            defined_ivar,
            defined_super,
            class_def,
            module_def,
            ret,
            method_ret,
            block_break,
            raise_err,
            retry: retry_op,
            ensure_end,
            concat_regexp,
            redo: redo_op,
            check_exit,
            defined_cvar,
            pos,
            neg,
            bitnot,
            not,
            index,
            index_assign,
            eq,
            ne,
            lt,
            le,
            gt,
            ge,
            teq,
            teq_case,
            teq_dispatch,
            teq_rescue,
            load_dvar,
            store_dvar,
            add: add_rr,
            sub: sub_rr,
            mul: mul_rr,
            div: div_rr,
            bitor,
            bitand,
            bitxor,
            rem,
            pow,
            shl,
            shr,
            init: init_method,
            expand_array,
            undef_method,
            alias_method,
            hash,
            to_a,
            block_code,
            mov,
            range_incl,
            range_excl,
            concat,
        }
    }

    /// ops 121-124 `UnOp` (pos/neg/bitnot/not): fn(vm, globals, src `[pc+2]`)
    /// -> dst `[pc+4]`.
    /// aarch64 twin of x86's `vm_bop_guard`: leave the inline path when
    /// `Integer#<bop>` has been replaced. Placed after the fixnum guard.
    /// See `VmBop`.
    fn a64_bop_guard(&mut self, bop: VmBop, generic: &DestLabel) {
        let flag_addr = self.jit.get_label_address(&self.bop_flags).as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            mov x9, (flag_addr);
            ldr x9, [x9];
        );
        self.jit.tbnz_label(X9, bop as u32, generic);
    }

    pub(in crate::codegen) fn a64_op_unop(&mut self, abs: u64) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x2, [x(PC.0), #(2)];
        );
        self.a64_slot_value(X2); // src (for get_class)
        // Fill the UnOp inline cache (operand class @ classid1 = [PC+8]) so the
        // JIT can type the operand instead of bailing NotCached. Mirrors x86
        // vm_save_lhs_class. NB: get_class clobbers x1/x2 for immediate
        // receivers (nil/bool/symbol), so the operand is reloaded below before
        // the op call.
        self.a64_save_lhs_class();
        monoasm_arm64!(&mut self.jit,
            ldrh x2, [x(PC.0), #(2)];
        );
        self.a64_slot_value(X2); // reload src (get_class clobbered x2)
        monoasm_arm64!(&mut self.jit,
            // is_func_call = (operand slot == self slot 0). The operand slot is
            // the `[PC+2]` bytecode operand; passed in x3 (4th C-arg).
            ldrh x3, [x(PC.0), #(2)];
            cmp x3, #(0);
            cset x3, eq;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (abs);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 20 `CheckLocal`: branch by disp `[pc+0]` if local `[pc+4]` is set
    /// (non-zero); otherwise fall through (used for optional-param defaults).
    pub(in crate::codegen) fn a64_op_check_local(&mut self, branch: &DestLabel) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldrsw x10, [x(PC.0)];  // disp (for the shared branch target)
            ldrh x12, [x(PC.0), #(4)];  // local slot
        );
        self.a64_slot_value(X12);
        monoasm_arm64!(&mut self.jit,
            cbnz x12, branch;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 36 `OptCase`: dense `case`/`when` jump table. opt_case returns the
    /// branch displacement for cond slot `[pc+4]` against OptCaseId `[pc+0]`,
    /// which feeds the shared branch target.
    pub(in crate::codegen) fn a64_op_optcase(&mut self, branch: &DestLabel) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldr w2, [x(PC.0)];  // OptCaseId
            ldrh x10, [x(PC.0), #(4)];  // cond slot
        );
        self.a64_slot_value(X10);
        monoasm_arm64!(&mut self.jit,
            mov x3, x10;  // cond value
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x9, (runtime::opt_case as *const () as u64);
            blr x9;
            lsl x10, x0, #(32);  // zero-extend u32 disp into X10
            lsr x10, x10, #(32);
            b branch;
        );
        p
    }

    /// op 38 `Lambda`: dst `[pc+4]` <- a lambda Proc for func_id `[pc+0]`.
    /// gen_lambda may promote the current frame to the heap, so LFP is
    /// reloaded from the cfp afterward.
    pub(in crate::codegen) fn a64_op_lambda(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr w2, [x(PC.0)];  // func_id
            mov x3, x(PC.0);  // call-site pc
            mov x9, (runtime::gen_lambda as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // restore (possibly heap-promoted) LFP
            ldrh x10, [x(PC.0), #(4)];  // dst slot
            cbz x10, skip;
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            stur x0, [x11, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 37 `NilBr`: branch by disp `[pc+0]` if cond slot `[pc+4]` is nil.
    pub(in crate::codegen) fn a64_op_nilbr(&mut self, branch: &DestLabel) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldrsw x10, [x(PC.0)];  // disp (for shared branch target)
            ldrh x11, [x(PC.0), #(4)];  // cond slot
        );
        self.a64_slot_value(X11);
        monoasm_arm64!(&mut self.jit,
            cmp x11, #(NIL_VALUE as u32);
        );
        self.jit.bcond_label(Cond::Eq, branch);
        monoasm_arm64!(&mut self.jit,
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// Count a `CondBr`'s way (`bytecode::BRANCH_TAKEN_COUNT`): add one to
    /// the `u32` at *offset* from the instruction (`PC`). Clobbers x12; the
    /// shared `branch` tail reads only x10.
    fn a64_count_branch(&mut self, offset: i32) {
        monoasm_arm64!(&mut self.jit,
            ldr w12, [x(PC.0), #(offset as u32)];
            add w12, w12, #(1);
            str w12, [x(PC.0), #(offset as u32)];
        );
    }

    /// op 23 `BlockArg`: block_arg(vm, globals, lfp, pc) -> dst `[pc+4]`.
    pub(in crate::codegen) fn a64_op_block_arg(&mut self) -> CodePtr {
        self.a64_op_block_param(runtime::block_arg as *const () as u64)
    }

    /// An instruction with `BlockArg`'s operands, answered by
    /// `func(vm, globals, lfp, pc) -> Option<Value>`: `BlockArg` itself
    /// and the `BlockParam*` family. (x86 `vm_block_param_op`.)
    pub(in crate::codegen) fn a64_op_block_param(&mut self, func: u64) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);
            mov x3, x(PC.0);  // BytecodePtr (instruction start)
            mov x9, (func);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 177 `ToA`: dst `[pc+4]` <- `to_a(src `[pc+2]`)` (splat coercion).
    pub(in crate::codegen) fn a64_op_to_a(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(2)];
        );
        self.a64_slot_value(X2); // src
        monoasm_arm64!(&mut self.jit,
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::to_a as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 182 `BlockCode`: dst `[pc+4]` <- the block the `&expr` value in
    /// src `[pc+2]` passes. `nil` and a Proc pass as they are with no call;
    /// anything else asks `runtime::vm_block_code`, which may run Ruby
    /// (`to_proc`) and fail. (x86 `BcOp::BlockCode`.)
    pub(in crate::codegen) fn a64_op_block_code(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        let call = self.jit.label();
        let store = self.jit.label();
        let cv_addr = self
            .jit
            .get_label_address(&self.class_version_label())
            .as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0), #(2)];  // src slot
        );
        self.a64_slot_value(X10); // X10 = slot[src]
        // `nil` and a Proc pass as they are; anything else calls.
        monoasm_arm64!(&mut self.jit,
            mov x0, x10;
            cmp x10, #(NIL_VALUE as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &store);
        monoasm_arm64!(&mut self.jit,
            mov x9, #7;
            and x9, x10, x9;
            cbnz x9, call;              // an immediate other than nil
            ldrb w9, [x10, #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::PROC.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &store);
        monoasm_arm64!(&mut self.jit,
            call:
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x10;
            mov x3, x(PC.0);
            mov x4, (cv_addr);
            ldr w4, [x4];
            mov x9, (runtime::vm_block_code as *const () as u64);
            blr x9;
        );
        // Reloads the LFP (`to_proc` may have moved this frame to the
        // heap) and raises on a zero result.
        self.a64_checked_store_next(&raise);
        monoasm_arm64!(&mut self.jit,
            store:
            ldrh x11, [x(PC.0), #(4)];  // dst slot
            neg x11, x11;
            add x12, x(LFP.0), x11, lsl #(3);
            stur x0, [x12, #(-(LFP_SELF as i32))];
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 21 `BlockArgProxy`: dst `[pc+4]` <- the `&block` parameter of the
    /// frame `[pc+2]` levels up: its slot `[pc+0]` (0: anonymous) once
    /// assigned, else that frame's block handler with a proxy's depth
    /// re-encoded. Level 0 is done here (the depth grows by exactly 1);
    /// a deeper level counts the frames in between at run time
    /// (`runtime::block_arg_forward`). (x86 `vm_block_arg_proxy`.)
    pub(in crate::codegen) fn a64_op_block_arg_proxy(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        let forward = self.jit.label();
        let from_frame = self.jit.label();
        let notzero = self.jit.label();
        let exit = self.jit.label();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrh w11, [x(PC.0), #(2)];  // outer level
            cbnz x11, forward;
            mov x10, x(LFP.0);
        // the parameter's slot: an assigned value is the answer.
            ldrh w12, [x(PC.0)];  // slot
            cbz x12, from_frame;
            neg x12, x12;
            add x12, x10, x12, lsl #(3);
            ldur x12, [x12, #(-(LFP_SELF as i32))];
            cbz x12, from_frame;
            mov x10, x12;
            b exit;
            from_frame:
        // block handler = [lfp - LFP_BLOCK]
            ldur x10, [x10, #(-(LFP_BLOCK as i32))];
            cbnz x10, notzero;
            mov x10, (NIL_VALUE);  // no block -> nil
            notzero:
        // if bit0 == 0 (Proc/nil), keep as-is; else the proxy's depth + 1.
            tbz x10, #(0), exit;
            add x10, x10, #(2);
            exit:
        // store X10 to dst [pc+4]
            ldrh x11, [x(PC.0), #(4)];
            cbz x11, skip;
            neg x11, x11;
            add x12, x(LFP.0), x11, lsl #(3);
            stur x10, [x12, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        monoasm_arm64!(&mut self.jit,
            forward:
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);
            mov x3, x(PC.0);  // BytecodePtr (instruction start)
            mov x9, (runtime::block_arg_forward as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 19 `CheckKwRest`: if the kw-rest slot `[pc+4]` is nil, replace it
    /// with a fresh empty hash.
    pub(in crate::codegen) fn a64_op_check_kw_rest(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0), #(4)];
        );
        self.a64_slot_addr(X10); // &slot
        monoasm_arm64!(&mut self.jit,
            ldr x11, [x10];
            cmp x11, #(NIL_VALUE as u32);
        );
        self.jit.bcond_label(Cond::Ne, &exit);
        monoasm_arm64!(&mut self.jit,
            mov x9, (runtime::empty_hash as *const () as u64);
            blr x9;
            ldrh x10, [x(PC.0), #(4)];
        );
        self.a64_slot_addr(X10); // re-compute (clobbered by call)
        monoasm_arm64!(&mut self.jit,
            str x0, [x10];
            exit:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 175 `AliasMethod`: alias_method(vm, globals, old `[pc+2]`,
    /// new `[pc+4]`).
    pub(in crate::codegen) fn a64_op_alias_method(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(2)];
        );
        self.a64_slot_value(X2); // old
        monoasm_arm64!(&mut self.jit,
            ldrh x3, [x(PC.0), #(4)];
        );
        self.a64_slot_value(X3); // new
        monoasm_arm64!(&mut self.jit,
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::alias_method as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // reload LFP (see `a64_checked_store_next`)
            cbz x0, raise;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 174 `UndefMethod`: undef_method(vm, globals, name `[pc+0]`).
    pub(in crate::codegen) fn a64_op_undef_method(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr w2, [x(PC.0)];  // name
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::undef_method as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // reload LFP (see `a64_checked_store_next`)
            cbz x0, raise;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 132 `Index`: dst[`[pc+4]`] <- base[`[pc+2]`][idx[`[pc+0]`]], with an
    /// inline ClassId cache at `[pc+8]`.
    pub(in crate::codegen) fn a64_op_index(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x2, [x(PC.0), #(2)];  // base slot
        );
        self.a64_slot_value(X2); // base
        monoasm_arm64!(&mut self.jit,
            mov x13, x2;               // keep base across the class save
            ldrh x3, [x(PC.0)];        // idx slot
        );
        self.a64_slot_value(X3); // idx
        monoasm_arm64!(&mut self.jit,
            mov x14, x3;               // keep idx
        );
        // Record (base, idx) classes into the inline cache and mark the site
        // polymorphic on a class change — same machine-level bookkeeping as
        // the binops, so the helper no longer needs the ClassIdSlot pointer.
        self.a64_save_binary_class();
        monoasm_arm64!(&mut self.jit,
            // is_func_call = (base slot == self, slot 0): a literal `self[i]`
            // reaches a private `#[]`; any other receiver enforces visibility.
            ldrh x4, [x(PC.0), #(2)];
            cmp x4, #(0);
        );
        self.jit.cset(X4, Cond::Eq); // x4 <- (base slot == 0)
        monoasm_arm64!(&mut self.jit,
            mov x2, x13;               // base
            mov x3, x14;               // idx
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::get_index as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 133 `IndexAssign`: base[`[pc+2]`][idx[`[pc+0]`]] <- src[`[pc+4]`],
    /// with an inline ClassId cache at `[pc+8]`.
    pub(in crate::codegen) fn a64_op_index_assign(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x2, [x(PC.0), #(2)];  // base slot
        );
        self.a64_slot_value(X2); // base
        monoasm_arm64!(&mut self.jit,
            mov x13, x2;               // keep base across the class save
            ldrh x3, [x(PC.0)];        // idx slot
        );
        self.a64_slot_value(X3); // idx
        monoasm_arm64!(&mut self.jit,
            mov x14, x3;               // keep idx
        );
        // Record (base, idx) classes and mark polymorphic on change — see
        // `a64_op_index`.
        self.a64_save_binary_class();
        monoasm_arm64!(&mut self.jit,
            ldrh x4, [x(PC.0), #(4)];
        );
        self.a64_slot_value(X4); // src
        monoasm_arm64!(&mut self.jit,
            // is_func_call = (base slot == self, slot 0): `self[i] = v` reaches
            // a private `#[]=`; any other receiver enforces visibility.
            ldrh x5, [x(PC.0), #(2)];
            cmp x5, #(0);
        );
        self.jit.cset(X5, Cond::Eq); // x5 <- (base slot == 0)
        monoasm_arm64!(&mut self.jit,
            mov x2, x13;               // base
            mov x3, x14;               // idx
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::set_index as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // reload LFP (see `a64_checked_store_next`)
            cbz x0, raise;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// Store the Option<Value> result in X0 to the dst slot `[pc+4]`: branch
    /// to `raise` if it is 0 (error), else store, advance PC, and dispatch.
    ///
    /// LFP is reloaded from the cfp first. The helper just called may have run
    /// Ruby code (an operator, `[]`, `hash`, `to_s`, ...) that is `binding` /
    /// `eval` or calls them on this frame, which moves the frame to the heap
    /// and redirects the cfp's LFP slot; the stack copy LFP still points at
    /// is no longer the frame (nor a GC root). x86's `vm_handle_error` does
    /// the same.
    pub(in crate::codegen) fn a64_checked_store_next(&mut self, raise: &DestLabel) {
        let skip = self.jit.label();
        let ok = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];
        );
        // `cbz x0, raise` but long-range. `remove_vm_bop_optimization`
        // regenerates the binop/cmp/unop handlers at runtime, far (> ±1MB)
        // from the startup `entry_raise`, so a bare conditional branch (imm19)
        // to `raise` overflows. Invert past a near label and reach `raise`
        // with an unconditional `b` (±128MB).
        monoasm_arm64!(&mut self.jit,
            cbnz x0, ok;   // result != 0 -> ok
            b raise;       // result 0 -> error (long range)
            ok:
            ldrh x10, [x(PC.0), #(4)];
            cbz x10, skip;
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            stur x0, [x11, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
    }

    /// op 39 `Array`: gen_array(vm, globals, callid `[pc+0]`, &self).
    pub(in crate::codegen) fn a64_op_array(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr w2, [x(PC.0)];  // callid
            sub x3, x(LFP.0), #(LFP_SELF as u32);  // &self
            mov x9, (runtime::gen_array as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 40 `ArrayTEq`: %lhs = (%lhs === %rhs). If %lhs is an Array, returns
    /// true iff some element matches %rhs (via `===`). The result overwrites
    /// the lhs slot. Bytecode: `+0` rhs, `+2` lhs (also dst).
    /// Shared generator for op 40 (`ArrayTEq`, `f` = runtime::array_teq)
    /// and op 44 (rescue-splat variant, `f` = runtime::rescue_array_teq).
    pub(in crate::codegen) fn a64_op_array_teq(&mut self, f: u64) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0)];  // rhs slot
            ldrh x11, [x(PC.0), #(2)];  // lhs slot (also dst)
        );
        self.a64_load_slot(X11, X3, X12); // X3 = lhs value
        self.a64_load_slot(X10, X4, X12); // X4 = rhs value
        // array_teq / rescue_array_teq (vm, globals, lhs, rhs) -> Option<Value>
        monoasm_arm64!(&mut self.jit,
            mov x2, x3;  // lhs (arg #3)
            mov x3, x4;  // rhs (arg #4)
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (f);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // reload LFP (see `a64_checked_store_next`)
            cbz x0, raise;
        // dst slot = lhs slot from [PC+2]
            ldrh x10, [x(PC.0), #(2)];
            cbz x10, skip;
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            stur x0, [x11, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 43 `ArrayAny`: %reg = any element of the array in %reg is truthy.
    /// The result overwrites the reg slot. Bytecode: `+2` reg (also dst).
    /// `array_any` returns a plain `Value` and cannot raise.
    pub(in crate::codegen) fn a64_op_array_any(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrh x11, [x(PC.0), #(2)];  // reg slot (also dst)
        );
        self.a64_load_slot(X11, X3, X12); // X3 = val
        // array_any(vm, globals, val) -> Value
        monoasm_arm64!(&mut self.jit,
            mov x2, x3;  // val (arg #3)
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x9, (runtime::array_any as *const () as u64);
            blr x9;
        // dst slot = reg slot from [PC+2]
            ldrh x10, [x(PC.0), #(2)];
            cbz x10, skip;
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            stur x0, [x11, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 176 `Hash`: gen_hash(vm, globals, src `[pc+2]`, len `[pc+0]`).
    pub(in crate::codegen) fn a64_op_hash(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(2)];
        );
        self.a64_slot_addr(X2); // src
        monoasm_arm64!(&mut self.jit,
            ldrh x3, [x(PC.0)];  // len
            mov x9, (runtime::gen_hash as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 42 `HashInsert`: hash_insert(vm, globals, src `[pc+2]`,
    /// len `[pc+0]`, hash `[pc+4]`). The hash slot doubles as the
    /// destination (the runtime returns the same hash).
    pub(in crate::codegen) fn a64_op_hash_insert(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(2)];
        );
        self.a64_slot_addr(X2); // src
        monoasm_arm64!(&mut self.jit,
            ldrh x3, [x(PC.0)];      // len
            ldrh x10, [x(PC.0), #(4)];  // hash slot
        );
        self.a64_load_slot(X10, X4, X11); // x4 = hash value
        monoasm_arm64!(&mut self.jit,
            mov x9, (runtime::hash_insert as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 41 `ArrayConcat`: array_concat(vm, globals, dst `[pc+4]`,
    /// src `[pc+2]`). The dst slot doubles as the destination (the runtime
    /// returns dst).
    pub(in crate::codegen) fn a64_op_array_concat(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0), #(4)];  // dst slot
            ldrh x11, [x(PC.0), #(2)];  // src slot
        );
        self.a64_load_slot(X10, X2, X12); // x2 = dst value
        self.a64_load_slot(X11, X3, X12); // x3 = src value
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x9, (runtime::array_concat as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 181 `ConcatStr` / op 86 `ConcatRegexp`: fn(vm, globals,
    /// args `[pc+2]`, len `[pc+0]`).
    pub(in crate::codegen) fn a64_op_concat(&mut self, abs: u64) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(2)];
        );
        self.a64_slot_addr(X2); // args
        monoasm_arm64!(&mut self.jit,
            ldrh x3, [x(PC.0)];  // len
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (abs);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 179/180 `Range`: gen_range(start `[pc+2]`, end `[pc+0]`, vm,
    /// globals, exclude_end).
    pub(in crate::codegen) fn a64_op_range(&mut self, exclude_end: bool) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x0, [x(PC.0), #(2)];
        );
        self.a64_slot_value(X0); // start
        monoasm_arm64!(&mut self.jit,
            ldrh x1, [x(PC.0)];
        );
        self.a64_slot_value(X1); // end
        monoasm_arm64!(&mut self.jit,
            mov x2, x(EXEC.0);
            mov x3, x(GLOBALS.0);
            mov x4, (if exclude_end { 1 } else { 0 });
            mov x9, (runtime::gen_range as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 173 `ExpandArray`: expand_array(vm, globals, src `[pc+4]`,
    /// &dst `[pc+2]`, len `[pc+0]`, rest `[pc+8]`). May dispatch `#to_ary`
    /// and raise, so the `X0 == 0` error path branches to `entry_raise`.
    pub(in crate::codegen) fn a64_op_expand_array(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(4)];
        );
        self.a64_slot_value(X2); // src
        monoasm_arm64!(&mut self.jit,
            ldrh x3, [x(PC.0), #(2)];
        );
        self.a64_slot_addr(X3); // &dst
        monoasm_arm64!(&mut self.jit,
            ldrh x4, [x(PC.0)];  // len
            ldrh x5, [x(PC.0), #(8)];  // rest
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::expand_array as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // reload LFP (see `a64_checked_store_next`)
            cbz x0, raise;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// Store `X0` (a Value) into the dst slot at `[pc+4]`, advance PC, dispatch.
    pub(in crate::codegen) fn a64_store_dst_and_next(&mut self, skip: &DestLabel) {
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0), #(4)];
            cbz x10, skip;
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            stur x0, [x11, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
    }

    /// `defined?` ops 64/69 (yield/super): fn(vm, globals) -> Value, stored to
    /// the dst slot `[pc+4]`.
    pub(in crate::codegen) fn a64_op_defined_to_dst(&mut self, abs: u64) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x9, (abs);
            blr x9;
        );
        self.a64_store_dst_and_next(&skip);
        p
    }

    /// op 65 `DefinedConst`: defined_const(vm, globals, &dst, site_id `[pc+8]`).
    pub(in crate::codegen) fn a64_op_defined_const(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(4)];
        );
        self.a64_slot_addr(X2); // &dst
        monoasm_arm64!(&mut self.jit,
            ldr w3, [x(PC.0), #(8)];  // site_id
            mov x9, (runtime::defined_const as *const () as u64);
            blr x9;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 66 `DefinedMethod`: defined_method(vm, globals, &dst, recv `[pc+2]`,
    /// name `[pc+8]`).
    pub(in crate::codegen) fn a64_op_defined_method(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(4)];
        );
        self.a64_slot_addr(X2); // &dst
        monoasm_arm64!(&mut self.jit,
            ldrh x3, [x(PC.0), #(2)];
        );
        self.a64_slot_value(X3); // recv
        monoasm_arm64!(&mut self.jit,
            ldr w4, [x(PC.0), #(8)];  // name
            // The instruction's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::defined_method as *const () as u64);
            blr x9;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 67 `DefinedGvar`: defined_gvar(vm, globals, name `[pc+8]`) -> Value.
    pub(in crate::codegen) fn a64_op_defined_gvar(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr w2, [x(PC.0), #(8)];  // name
            mov x9, (runtime::defined_gvar as *const () as u64);
            blr x9;
        );
        self.a64_store_dst_and_next(&skip);
        p
    }

    /// op 88 `DefinedCvar`: defined_cvar(vm, globals, name `[pc+8]`) -> Value.
    pub(in crate::codegen) fn a64_op_defined_cvar(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr w2, [x(PC.0), #(8)];  // name
            mov x9, (runtime::defined_cvar as *const () as u64);
            blr x9;
        );
        self.a64_store_dst_and_next(&skip);
        p
    }

    /// op 68 `DefinedIvar`: defined_ivar(vm, globals, &dst, name `[pc+8]`).
    pub(in crate::codegen) fn a64_op_defined_ivar(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(4)];
        );
        self.a64_slot_addr(X2); // &dst
        monoasm_arm64!(&mut self.jit,
            ldr w3, [x(PC.0), #(8)];  // name
            mov x9, (runtime::defined_ivar as *const () as u64);
            blr x9;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// ops 82/84/87 `BlockBreak`/`Retry`/`Redo`: call `f(vm[, globals, val])`
    /// to set the control-flow error, then enter entry_raise. `with_val`
    /// passes slot `[pc+4]`'s value as a 3rd argument (BlockBreak).
    pub(in crate::codegen) fn a64_op_err1(&mut self, abs: u64, with_val: bool) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
        );
        if with_val {
            monoasm_arm64!(&mut self.jit,
                mov x1, x(GLOBALS.0);
                ldrh x2, [x(PC.0), #(4)];
            );
            self.a64_slot_value(X2); // val
        }
        monoasm_arm64!(&mut self.jit,
            mov x9, (abs);
            blr x9;
            b raise;
        );
        p
    }

    /// op 83 `Raise`: raise_err(vm, exc `[pc+4]`), then enter entry_raise.
    pub(in crate::codegen) fn a64_op_err_raise(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            ldrh x1, [x(PC.0), #(4)];
        );
        self.a64_slot_value(X1); // exception value
        monoasm_arm64!(&mut self.jit,
            mov x9, (runtime::raise_err as *const () as u64);
            blr x9;
            b raise;
        );
        p
    }

    /// op 89 `CheckExit`: check_nonlocal_exit(vm, globals, kind `[pc+2]`,
    /// val `[pc+4]`); enter entry_raise on LocalJumpError, else continue.
    pub(in crate::codegen) fn a64_op_check_exit(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x3, [x(PC.0), #(4)];
        );
        self.a64_slot_value(X3); // val
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldrh x2, [x(PC.0), #(2)];  // kind
            mov x9, (runtime::check_nonlocal_exit as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // reload LFP (see `a64_checked_store_next`)
            cbz x0, raise;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 85 `EnsureEnd`: if an error is still pending after an ensure block,
    /// re-enter entry_raise; otherwise continue.
    pub(in crate::codegen) fn a64_op_ensure_end(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x9, (runtime::ensure_end as *const () as u64);
            blr x9;
            cbnz x0, raise;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 9 `Cover`: add one to the counter at the address in the second
    /// word (`crate::coverage`). x86 `vm_cover`.
    pub(in crate::codegen) fn a64_op_cover(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x(PC.0), #(8)];
            ldr x10, [x9];
            add x10, x10, #(1);
            str x10, [x9];
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// loop_end (op 15): plain advance + dispatch.
    pub(in crate::codegen) fn a64_op_loop(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// loop_start (op 14) with loop (partial) JIT. Mirrors x86 `vm_loop_start`.
    ///
    /// The loop_start bytecode reserves two operand slots: a per-loop hit
    /// counter at `[PC+0]` (i32) and the compiled-loop codeptr at `[PC+8]`
    /// (written by `compile_partial` via `BytecodePtr::write2`). When the
    /// codeptr is set, jump straight into the compiled loop. Otherwise bump the
    /// counter and, once it reaches `count_loop_start_compile()`, call
    /// `jit_compile_loop` to compile the loop body. A captured (on-heap /
    /// invalidated) frame skips the JIT — its locals may be aliased on the
    /// heap, which the register-caching JIT can't honour.
    ///
    /// The compiled loop is entered with PC advanced 16 bytes past the
    /// loop_start op, matching x86 (whose `fetch_and_dispatch` advanced r13 by
    /// 16 before dispatching to the handler).
    ///
    /// The codeptr slot at `[PC+8]` is tri-state: `0` = not compiled yet, `1` =
    /// a disabled sentinel (the compile did not publish an entry — never retry,
    /// just keep interpreting), any other value = the real compiled entry.
    /// Without the sentinel such a hot loop would re-run the (failed,
    /// non-trivial) compile every time the counter crosses the threshold —
    /// thousands of times per call — which is far slower than just interpreting
    /// it.
    ///
    /// aarch64-only, but no longer because of unported instructions: the
    /// backend lowers every `AsmInst`. What it can still hit is branch range —
    /// a large loop body can put a `TBZ`/`TBNZ` further from its deopt than
    /// imm14 (+/-32 KiB) reaches, which panics the emit.
    /// `compiler::jit_compile_loop` catches that and leaves the codeptr
    /// unpublished. x86's branches reach far enough that it never needs this.
    pub(in crate::codegen) fn a64_op_loop_start(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let compile = self.jit.label();
        let cont = self.jit.label();
        let count = self.jit.label();
        let enter = self.jit.label();
        let f = crate::codegen::compiler::jit_compile_loop as *const () as u64;
        // GC + signal poll on the loop back-edge (x86 `vm_loop_start` calls
        // `vm_execute_gc` first). A tight loop that never calls a method would
        // otherwise never reach a safepoint, so a pending Signal.trap callback
        // (or the GC the signal handler requested) could not run. The non-opt
        // loop_start (`a64_op_loop`, also used for loop_end)
        // omits this, mirroring x86 `vm_loop_start_no_opt`.
        self.a64_vm_execute_gc();
        monoasm_arm64!(&mut self.jit,
            // Skip the JIT for a captured frame: the meta `kind` byte at
            // [LFP - (LFP_META - META_KIND)] has bit7 = on_heap, bit3 = invalidated.
            sub x10, x(LFP.0), #((LFP_META - META_KIND as i32) as u32);
            ldrb x10, [x10];
            tbnz x10, #(7), cont;
            tbnz x10, #(3), cont;
            ldr x10, [x(PC.0), #(LOOP_JIT_ENTRY as u32)];      // codeptr slot (0 / 1-sentinel / codeptr)
            cbz x10, count;                // 0 -> count toward the threshold
            cmp x10, #(1);
        );
        self.jit.bcond_label(Cond::Eq, &cont); // 1 -> compile bailed, interpret
        monoasm_arm64!(&mut self.jit,
            enter:
            add x(PC.0), x(PC.0), #(16);   // PC past loop_start (x86 r13 convention)
            br x10;                         // real codeptr -> enter the compiled loop
            count:
            ldr w11, [x(PC.0), #(LOOP_COUNTER as u32)];            // per-loop hit counter (i32)
            add w11, w11, #(1);
            str w11, [x(PC.0), #(LOOP_COUNTER as u32)];
            cmp w11, #(count_loop_start_compile());
        );
        self.jit.bcond_label(Cond::Ge, &compile);
        monoasm_arm64!(&mut self.jit,
            cont:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        monoasm_arm64!(&mut self.jit,
            // Threshold reached: compile the loop body now.
            compile:
            mov x0, x(GLOBALS.0);          // globals
            mov x1, x(LFP.0);              // lfp
            mov x2, x(PC.0);               // pc (loop_start)
            mov x9, (f);
            blr x9;
            ldr x10, [x(PC.0), #(LOOP_JIT_ENTRY as u32)];      // codeptr written on success, else 0
            cbnz x10, enter;
            // Bail: stamp the sentinel so this loop is never re-compiled.
            mov x10, #(1);
            str x10, [x(PC.0), #(LOOP_JIT_ENTRY as u32)];
            b cont;
        );
        p
    }

    /// Unconditional branch (op 3) + the shared `branch` target used by the
    /// conditional branches. `pc += disp*16 + 16` (x86 `br_inst`/`branch:`).
    pub(in crate::codegen) fn a64_op_br(&mut self) -> (CodePtr, DestLabel) {
        let p = self.jit.get_current_address();
        let branch = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrsw x10, [x(PC.0)];  // disp (signed, instruction-relative)
            branch:
            lsl x10, x10, #(4);
            add x(PC.0), x(PC.0), x10;
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        (p, branch)
    }

    /// Conditional branch (op 4/12 `condbr`, op 5/13 `condnotbr`). Bytecode:
    /// `+0` disp (i32), `+4` cond slot. Truthiness: `(v | 0x10) != FALSE_VALUE`
    /// (both nil and false collapse to FALSE_VALUE). `not` = branch-if-falsy.
    /// `+8` / `+12` count the taken / fall-through side (`a64_count_branch`).
    pub(in crate::codegen) fn a64_op_condbr(&mut self, branch: &DestLabel, not: bool) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldrsw x10, [x(PC.0)];  // disp (kept in X10 for `branch`)
            ldrh x11, [x(PC.0), #(4)];  // cond slot
        );
        self.a64_load_slot(X11, X12, X13); // cond value
        monoasm_arm64!(&mut self.jit,
            mov x13, (0x10);
            orr x12, x12, x13;
            cmp x12, #(FALSE_VALUE as u32);
        );
        let cond = if not { Cond::Eq } else { Cond::Ne };
        let taken = self.jit.label();
        self.jit.bcond_label(cond, &taken);
        self.a64_count_branch(BRANCH_NOT_TAKEN_COUNT);
        monoasm_arm64!(&mut self.jit,
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        self.jit.bind_label(taken);
        self.a64_count_branch(BRANCH_TAKEN_COUNT);
        monoasm_arm64!(&mut self.jit, b branch;);
        p
    }

    /// Integer comparison (ops 140-146): `%dst = (%lhs <cond> %rhs)` as a Ruby
    /// boolean. Bytecode: `+0` rhs, `+2` lhs, `+4` dst. Non-fixnum traps
    /// (generic runtime fallback TODO).
    /// Comparison handler with no fixnum fast path: every operand pair goes
    /// straight to the runtime helper. `RescueTEq` needs it because a
    /// non-Module rescue clause must raise `TypeError` rather than compare.
    /// (Before the per-operator guard word this shape was also the swap-in
    /// target for redefined operators; the handlers now guard themselves, so
    /// `RescueTEq` is its only remaining user.)
    pub(in crate::codegen) fn a64_op_cmp_generic(&mut self, cmp_fn: u64) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0)];  // rhs slot
            ldrh x11, [x(PC.0), #(2)];  // lhs slot
        );
        self.a64_load_slot(X11, X13, X14); // X13 = lhs
        self.a64_load_slot(X10, X14, X15); // X14 = rhs
        monoasm_arm64!(&mut self.jit,
            mov x2, x13;
            mov x3, x14;
            // is_func_call = (lhs slot == self slot 0); the lhs slot is the
            // `[PC+2]` bytecode operand. Passed in x4 (5th C-arg).
            ldrh x4, [x(PC.0), #(2)];
            cmp x4, #(0);
            cset x4, eq;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            // The operator's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (cmp_fn);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    pub(in crate::codegen) fn a64_op_cmp(
        &mut self,
        cond: Cond,
        cmp_fn: u64,
        bop: VmBop,
    ) -> CodePtr {
        let p = self.jit.get_current_address();
        let generic = self.jit.label();
        let skip = self.jit.label();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0)];  // rhs slot
            ldrh x11, [x(PC.0), #(2)];  // lhs slot
            ldrh x12, [x(PC.0), #(4)];  // dst slot
        );
        self.a64_load_slot(X11, X13, X14); // lhs
        self.a64_load_slot(X10, X14, X15); // rhs
        monoasm_arm64!(&mut self.jit,
            tbz x13, #(0), generic;
            tbz x14, #(0), generic;
        );
        self.a64_bop_guard(bop, &generic);
        self.a64_save_binary_integer(&generic);
        monoasm_arm64!(&mut self.jit,
            cmp x13, x14;
        );
        self.jit.cset(X13, cond);
        monoasm_arm64!(&mut self.jit,
            lsl x13, x13, #(3);
            mov x14, (FALSE_VALUE);
            orr x13, x13, x14;  // FALSE_VALUE | (result << 3)
            cbz x12, skip;
            neg x12, x12;
            add x10, x(LFP.0), x12, lsl #(3);
            stur x13, [x10, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        monoasm_arm64!(&mut self.jit,
            generic:
        );
        // Fill the BinOp inline cache on the generic (non-fixnum) path too, so
        // the JIT can type non-integer comparisons (Float/String/...) instead
        // of bailing NotCached and recompiling forever. Reads X13/X14 (they
        // survive get_class), clobbers x0/x1/x2 and x10/x11/x12.
        self.a64_save_binary_class();
        monoasm_arm64!(&mut self.jit,
        // cmp_*_values(vm, globals, lhs=X13, rhs=X14, is_func_call) -> Option<Value>
            mov x2, x13;  // lhs
            mov x3, x14;  // rhs
            // is_func_call = (lhs slot == self slot 0); the lhs slot is the
            // `[PC+2]` bytecode operand. Passed in x4 (5th C-arg).
            ldrh x4, [x(PC.0), #(2)];
            cmp x4, #(0);
            cset x4, eq;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            // The operator's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (cmp_fn);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// Load the value of the slot whose (positive) index is in `idx`, into
    /// `dst`. `idx` is clobbered. (the `[r14+reg*8-LFP_SELF]` idiom.)
    pub(in crate::codegen) fn a64_load_slot(&mut self, idx: GReg, dst: GReg, scratch: GReg) {
        monoasm_arm64!(&mut self.jit,
            neg x(idx.0), x(idx.0);
            add x(scratch.0), x(LFP.0), x(idx.0), lsl #(3);
            sub x(scratch.0), x(scratch.0), #(LFP_SELF as u32);
            ldr x(dst.0), [x(scratch.0)];
        );
    }

    /// Generic binary-op fallback: call the runtime `func(vm, globals, lhs,
    /// rhs)` and store the result. Expects lhs in X13, rhs in X14, dst slot in
    /// X12 (all intact). VM globals are callee-saved so no register save is
    /// needed. On a Ruby error (result 0) jumps to entry_raise.
    /// ops 164-170: a binary operator with no fixnum fast path. Loads
    /// lhs `[pc+2]`, rhs `[pc+0]`, dst `[pc+4]` and calls the runtime op.
    pub(in crate::codegen) fn a64_op_binop(&mut self, func: BinaryOpFn) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0)];  // rhs slot
            ldrh x11, [x(PC.0), #(2)];  // lhs slot
            ldrh x12, [x(PC.0), #(4)];  // dst slot
        );
        self.a64_load_slot(X11, X13, X14); // X13 = lhs
        self.a64_load_slot(X10, X14, X15); // X14 = rhs
        self.a64_generic_binop(func);
        p
    }

    /// Record the runtime operand classes into the BinOp inline cache so the
    /// JIT can type the site (e.g. classify a Float `+`): `[PC+8]` = classid1,
    /// `[PC+12]` = classid2. Mirrors x86 `vm_save_binary_class`, including the
    /// polymorphic-flag bookkeeping (sets `opcode_sub` = 1 when an operand
    /// class changes after the cache is populated). Operands are the Values in
    /// X13 (lhs) / X14 (rhs); `get_class` reads X0 only, so X13/X14 survive.
    /// Clobbers x0/x1/x2 and x10/x11/x12 and the link register.
    /// Record the unary operand's class into the UnOp inline cache (classid1
    /// `[PC+8]`) so the JIT can type the site, with the same polymorphic
    /// detection as `a64_save_binary_class`: once the cache is populated, a
    /// class change sets `opcode_sub` = 1. Mirrors x86 `vm_save_lhs_class`.
    /// Operand is the Value in x2. NB: `get_class` clobbers x1/x2 for
    /// immediate receivers, so callers must reload the operand afterwards.
    /// Clobbers x0/x1/x2, x10/x11 and the link register.
    pub(in crate::codegen) fn a64_save_lhs_class(&mut self) {
        let get_class = self.get_class.clone();
        let skip = self.jit.label();
        let record = self.jit.label();
        let keep = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldr w10, [x(PC.0), #(CACHED_CLASS1 as u32)]; // old classid1 (0 = cache empty)
            // Stash the operand: `get_class` clobbers x2 for immediate
            // receivers, and the representation refinement below needs its
            // fixnum bit. x11 is in this helper's clobber set and is not
            // read again until the poly-stamp below.
            mov x11, x2;
            mov x0, x2;
            bl get_class;             // x0 = class(operand)
            // Representation refinement (see `BIGNUM_CLASS`): record a heap
            // Integer under the Bignum tag — mirrors `a64_save_binary_class`.
            cmp w0, #(INTEGER_CLASS.u32());
        );
        self.jit.bcond_label(Cond::Ne, &keep);
        monoasm_arm64!(&mut self.jit,
            tbnz x11, #(0), keep;
            mov x0, (BIGNUM_CLASS.u32() as u64);
        keep:
            str w0, [x(PC.0), #(CACHED_CLASS1 as u32)];  // classid1
            cbz w10, record;          // first population: record, no flag
            cmp w10, w0;
        );
        self.jit.bcond_label(Cond::Eq, &skip);
        monoasm_arm64!(&mut self.jit,
            ldrb w11, [x(PC.0), #(OPCODE_SUB_BYTE as u32)];
            tbnz w11, #(OPCODE_SUB_POLY.trailing_zeros()), record; // already stamped
            add w11, w11, #(OPCODE_SUB_POLY as u32);
            strb w11, [x(PC.0), #(OPCODE_SUB_BYTE as u32)]; // opcode_sub |= POLY
            record:
            // Feed the call site's polymorphic method cache — population and
            // transitions only. The operand (x2) is already documented as
            // clobbered here; callers reload it afterwards. The displaced
            // class rides along in w10 so a class the fixnum fast path
            // stamped (without recording) is captured on displacement.
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(PC.0);           // the executing instruction
            mov x3, x10;               // displaced class (0 = empty)
            mov x9, (runtime::pmc_record_unary as *const () as u64);
            blr x9;
            skip:
        );
    }

    pub(in crate::codegen) fn a64_save_binary_class(&mut self) {
        let get_class = self.get_class.clone();
        let set_poly = self.jit.label();
        let skip = self.jit.label();
        let record = self.jit.label();
        let keep_l = self.jit.label();
        let keep_r = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            // Read the previously-cached operand classes before overwriting
            // them (x10 = old classid1, x12 = old classid2; 0 = cache empty),
            // for polymorphic detection. get_class only touches x0/x1/x2/x9/lr,
            // so x10/x12/x13/x14 survive across the calls below.
            ldr w10, [x(PC.0), #(CACHED_CLASS1 as u32)];   // old classid1
            ldr w12, [x(PC.0), #(CACHED_CLASS2 as u32)];  // old classid2
            mov x0, x13;
            bl get_class;             // x0 = class(lhs)
            // Representation refinement (see `BIGNUM_CLASS`): a heap
            // Integer is recorded under the Bignum tag, so a
            // fixnum-profiled site stays monomorphic and the first Bignum
            // operand reads as a class change (POLY stamp + PMC entry)
            // instead of vanishing into `Integer`. x13/x14 survive
            // `get_class`, so the operand's fixnum bit is still testable.
            cmp w0, #(INTEGER_CLASS.u32());
        );
        self.jit.bcond_label(Cond::Ne, &keep_l);
        monoasm_arm64!(&mut self.jit,
            tbnz x13, #(0), keep_l;
            mov x0, (BIGNUM_CLASS.u32() as u64);
        keep_l:
            str w0, [x(PC.0), #(CACHED_CLASS1 as u32)];  // classid1
            mov x0, x14;
            bl get_class;             // x0 = class(rhs)
            cmp w0, #(INTEGER_CLASS.u32());
        );
        self.jit.bcond_label(Cond::Ne, &keep_r);
        monoasm_arm64!(&mut self.jit,
            tbnz x14, #(0), keep_r;
            mov x0, (BIGNUM_CLASS.u32() as u64);
        keep_r:
            str w0, [x(PC.0), #(CACHED_CLASS2 as u32)]; // classid2
            // Polymorphic detection (mirrors x86 `vm_save_binary_class`): once
            // the cache is populated (old classid1 != 0), if either operand's
            // class changed, mark the site polymorphic (opcode_sub = 1, offset
            // +7) so the JIT emits a non-deoptimizing dispatch instead of a
            // monomorphic class guard.
            cbz w10, record;            // first population: record, no flag
            ldr w11, [x(PC.0), #(CACHED_CLASS1 as u32)];
            cmp w10, w11;
        );
        self.jit.bcond_label(Cond::Ne, &set_poly);
        monoasm_arm64!(&mut self.jit,
            ldr w11, [x(PC.0), #(CACHED_CLASS2 as u32)];
            cmp w12, w11;
        );
        self.jit.bcond_label(Cond::Ne, &set_poly);
        monoasm_arm64!(&mut self.jit,
            b skip;
            set_poly:
            ldrb w11, [x(PC.0), #(OPCODE_SUB_BYTE as u32)];
            tbnz w11, #(OPCODE_SUB_POLY.trailing_zeros()), record; // already stamped
            add w11, w11, #(OPCODE_SUB_POLY as u32);
            strb w11, [x(PC.0), #(OPCODE_SUB_BYTE as u32)];  // opcode_sub |= POLY
            record:
            // Feed the call site's polymorphic method cache — population and
            // transitions only, never the steady state. Preserve the operand
            // Values in x13/x14 (the caller contract) across the C call. The
            // displaced pair still sits in w10/w12 and rides along so classes
            // the fixnum fast path stamped (without recording) are captured
            // the moment they leave the inline cache.
            stp x13, x14, [sp, #-16]!;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(PC.0);            // the executing instruction
            mov x3, x10;                // displaced lhs class (0 = empty)
            mov x4, x12;                // displaced rhs class
            mov x9, (runtime::pmc_record_binary as *const () as u64);
            blr x9;
            ldp x13, x14, [sp], #16;
            skip:
        );
    }

    /// Fixnum-fast-path counterpart of [`Self::a64_save_binary_class`]: stamp
    /// `Integer`/`Integer` into the BinOp inline cache (`[PC+8]` classid1,
    /// `[PC+12]` classid2) so the JIT can type integer arithmetic/compare
    /// sites. Without this the cache stays empty (`<INVALID>`) and the JIT
    /// deopts every integer binop.
    ///
    /// Not an unconditional store: displacing a cached non-Integer pair is a
    /// class change the profile must not lose (the old silent overwrite kept
    /// `NilClass`-mono-compiled sites deopting forever while never reading
    /// as polymorphic, and their PMC never learned the site takes Integer
    /// receivers at all) — so that one execution is routed through *generic*
    /// instead, whose class saver stamps POLY, records both pairs in the
    /// PMC, and computes the same result the fast path would have. This
    /// preserves the invariant the compile-time gates rest on: a POLY
    /// site's PMC always holds every observed class. Steady state is two
    /// compares and no stores. Mirrors x86 `vm_save_binary_integer`.
    /// Clobbers X10 and the NZCV flags (both call sites set their own flags
    /// afterwards).
    pub(in crate::codegen) fn a64_save_binary_integer(&mut self, generic: &DestLabel) {
        let int_class: u32 = INTEGER_CLASS.into();
        let stamp = self.jit.label();
        let done = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldr w10, [x(PC.0), #(CACHED_CLASS1 as u32)];   // cached classid1 (0 = empty)
            cbz w10, stamp;             // first population: record, no flag
            cmp w10, #(int_class);
        );
        self.jit.bcond_label(Cond::Ne, generic);
        monoasm_arm64!(&mut self.jit,
            ldr w10, [x(PC.0), #(CACHED_CLASS2 as u32)];  // cached classid2
            cmp w10, #(int_class);
        );
        self.jit.bcond_label(Cond::Ne, generic);
        monoasm_arm64!(&mut self.jit,
            b done;                     // steady state: already Integer/Integer
            stamp:
            mov x10, (int_class);
            str w10, [x(PC.0), #(CACHED_CLASS1 as u32)];   // classid1
            str w10, [x(PC.0), #(CACHED_CLASS2 as u32)];  // classid2
            done:
        );
    }

    pub(in crate::codegen) fn a64_generic_binop(&mut self, func: BinaryOpFn) {
        let raise = self.entry_raise.clone();
        self.a64_save_binary_class();
        monoasm_arm64!(&mut self.jit,
            mov x2, x13;  // lhs
            mov x3, x14;  // rhs
            // is_func_call = (lhs slot == self slot 0). The lhs slot is the
            // `[PC+2]` bytecode operand; passed in x4 (5th C-arg).
            ldrh x4, [x(PC.0), #(2)];
            cmp x4, #(0);
            cset x4, eq;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            // The operator's pc, for the helper (`Executor::site_pc`).
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (func as u64);
            blr x9;
        // The dst slot is re-read from PC (callee-saved): `func` may re-enter
        // the VM (e.g. string `+` dispatches a method), clobbering the
        // caller-saved dst register held before the call.
        );
        self.a64_checked_store_next(&raise);
    }

    /// op 162/163 `mul_rr`/`div_rr`: no fixnum fast path — straight to the
    /// runtime fallback (matches x86 `vm_binops`). Bytecode: `+0` rhs, `+2`
    /// lhs, `+4` dst.
    pub(in crate::codegen) fn a64_op_muldiv(&mut self, func: BinaryOpFn) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0)];
            ldrh x11, [x(PC.0), #(2)];
            ldrh x12, [x(PC.0), #(4)];
        );
        self.a64_load_slot(X11, X13, X14); // lhs
        self.a64_load_slot(X10, X14, X15); // rhs
        self.a64_generic_binop(func);
        p
    }

    /// op 160/161 `add_rr`/`sub_rr`: fixnum fast path (`%dst = %lhs ± %rhs`)
    /// with a runtime fallback on non-fixnum/overflow. Operands are kept in
    /// X13/X14 so the fallback can use them; the result is computed in X9.
    pub(in crate::codegen) fn a64_op_iadd(&mut self, is_sub: bool) -> CodePtr {
        let bop = if is_sub { VmBop::Sub } else { VmBop::Add };
        let p = self.jit.get_current_address();
        let generic = self.jit.label();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0)];  // rhs slot
            ldrh x11, [x(PC.0), #(2)];  // lhs slot
            ldrh x12, [x(PC.0), #(4)];  // dst slot
        );
        self.a64_load_slot(X11, X13, X14); // X13 = lhs
        self.a64_load_slot(X10, X14, X15); // X14 = rhs
        monoasm_arm64!(&mut self.jit,
            tbz x13, #(0), generic;
            tbz x14, #(0), generic;
        );
        self.a64_bop_guard(bop, &generic);
        self.a64_save_binary_integer(&generic);
        if is_sub {
            monoasm_arm64!(&mut self.jit,
                subs x9, x13, x14;
            );
            self.jit.bcond_label(Cond::Vs, &generic);
            monoasm_arm64!(&mut self.jit,
                add x9, x9, #(1);  // re-tag
            );
        } else {
            monoasm_arm64!(&mut self.jit,
                sub x9, x13, #(1);  // untag one
                adds x9, x9, x14;
            );
            self.jit.bcond_label(Cond::Vs, &generic);
        }
        monoasm_arm64!(&mut self.jit,
            cbz x12, skip;
            neg x12, x12;
            add x10, x(LFP.0), x12, lsl #(3);
            stur x9, [x10, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        monoasm_arm64!(&mut self.jit,
            generic:
        );
        self.a64_generic_binop(if is_sub {
            sub_values
        } else {
            add_values
        });
        p
    }

    /// op 6 `immediate`: slot[`[pc+4]`] <- the immediate Value at `[pc+8]`.
    /// (x86 `vm_immediate`: `fetch_r15; movq rax,[r13-8]; vm_store_r15`.)
    pub(in crate::codegen) fn a64_op_immediate(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0), #(4)];  // dst slot index
            ldr x11, [x(PC.0), #(8)];  // immediate value
            cbz x10, skip;  // slot 0 => discard
            neg x10, x10;
            add x12, x(LFP.0), x10, lsl #(3);
            stur x11, [x12, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 7 `literal`: slot[`[pc+4]`] <- a deep copy of the literal Value at
    /// `[pc+8]`. Each evaluation yields a fresh object (mutable literals like
    /// strings/arrays). x86 `vm_literal`: `movq rdi,[r13-8]; value_deep_copy`.
    pub(in crate::codegen) fn a64_op_literal(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldr x0, [x(PC.0), #(8)];  // literal Value
            mov x9, (Value::value_deep_copy as *const () as u64);
            blr x9;  // x0 = deep copy (PC/LFP are callee-saved)
            ldrh x10, [x(PC.0), #(4)];  // dst slot index
            cbz x10, skip;  // slot 0 => discard
            neg x10, x10;
            add x12, x(LFP.0), x10, lsl #(3);
            stur x0, [x12, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 8 `StringFreeze`: slot[`[pc+4]`] <- string_freeze_literal(vm,
    /// globals, the literal Value at `[pc+8]`) -> Option (the redefined
    /// `freeze` may raise). x86 `vm_string_freeze`.
    pub(in crate::codegen) fn a64_op_string_freeze(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr x2, [x(PC.0), #(8)];  // literal Value
            // The redefined method's caller is the literal's call site.
            str x(PC.0), [x(EXEC.0), #(EXECUTOR_SITE_PC as u32)];
            mov x9, (runtime::string_freeze_literal as *const () as u64);
            blr x9;
        );
        self.a64_checked_store_next(&raise);
        p
    }

    /// op 178 `Mov`: slot[`[pc+4]`] <- slot[`[pc+2]`]. (x86 `fetch3` +
    /// slot copy.)
    pub(in crate::codegen) fn a64_op_mov(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0), #(2)];  // src slot
        );
        self.a64_slot_value(X10); // X10 = slot[src]
        monoasm_arm64!(&mut self.jit,
            ldrh x11, [x(PC.0), #(4)];  // dst slot
            cbz x11, skip;
            neg x11, x11;
            add x12, x(LFP.0), x11, lsl #(3);
            stur x10, [x12, #(-(LFP_SELF as i32))];
            skip:
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// op 80 `ret`: return slot[`[pc+4]`]'s value (x86 `fetch_addr_r15;
    /// movq rax,[r15]; epilogue`).
    pub(in crate::codegen) fn a64_op_ret(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let no_defer = self.jit.label();
        let f = runtime::discard_deferred_on_ret as *const () as u64;
        // Same as the x86 twin: a frame returning normally while it owns
        // the parked deferral (`next` / `return` inside its `ensure`
        // handler) overrides the deferred unwind — discard it, or the
        // stale per-lfp entry misfires on a recycled frame (#1186). x30 is
        // dead here (the epilogue below reloads it), so the call needs no
        // save.
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_DEFERRED_TOP as u32)];
            cmp x10, x(LFP.0);
            b.ne no_defer;
            mov x0, x19;
            mov x9, (f);
            blr x9;
            no_defer:
            ldrh x10, [x(PC.0), #(4)];  // slot index
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            ldur x0, [x11, #(-(LFP_SELF as i32))];  // return value
        // epilogue (x86 `leave; ret`): restore the frame pointer and return.
            mov sp, x29;
            ldp x29, x30, [sp], #(16);
            ret;
        );
        p
    }
}
