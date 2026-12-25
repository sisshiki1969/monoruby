use super::*;
use monoasm_macro::monoasm_arm64;

impl Codegen {

    /// op 172 `init_method`: allocate the method's stack frame and nil-fill the
    /// uninitialized local slots. Bytecode (relative to instruction start):
    /// `+0` stack-offset, `+2` arg_num, `+4` reg_num. (x86 `vm_init`.)
    pub(in crate::codegen) fn a64_op_init_method(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        self.a64_init_method_body();
        self.a64_fetch_and_dispatch();
        p
    }

    /// `Init` up to its callee-entry poll (PC is past the instruction
    /// afterwards), shared with trace mode's handler (`gen_trace_init`).
    pub(in crate::codegen) fn a64_init_method_body(&mut self) {
        let skip = self.jit.label();
        let loop_ = self.jit.label();
        let dskip = self.jit.label();
        let dloop = self.jit.label();
        let bskip = self.jit.label();
        let even = self.jit.label();
        // allocate stack: sp -= stack_offset * 16
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0)];
            lsl x10, x10, #(4);
            mov x13, sp;  // sp -= X10 (A64 sub can't take SP as a
            sub x13, x13, x10;  // shifted-reg operand, so via a GPR)
            mov sp, x13;
        // Skip the nil-fill for a captured (on-heap / invalidated) frame.
        // Its locals live on the heap and may already hold values written in
        // by `new_binding_frame` — e.g. a binding-eval frame that introduced a
        // brand-new local in a previous eval; nil-filling would wipe it.
        // Mirrors x86 `fill_nil`'s leading `branch_if_captured`. The `kind`
        // byte sits at `[LFP - (LFP_META - META_KIND)]`; bit 7 = on_heap,
        // bit 3 = invalidated.
            sub x10, x(LFP.0), #((LFP_META - META_KIND as i32) as u32);
            ldrb x13, [x10];
            tbnz x13, #(7), skip;  // on_heap
            tbnz x13, #(3), skip;  // invalidated
        // Destructured-parameter slots (`|(a, b)|`): inside the argument
        // area (missed by the arg_num..reg_num fill below), written only
        // by the `expand`s after entry — nil-fill them so the entry GC
        // poll never marks stack garbage. Range rides in the second
        // instruction word: start at `[PC+8]`, len at `[PC+10]`.
            ldrh x12, [x(PC.0), #(10)];  // destruct_len
            cbz x12, dskip;
            ldrh x11, [x(PC.0), #(8)];   // destruct_start
            neg x11, x11;
            add x11, x(LFP.0), x11, lsl #(3);
            sub x11, x11, #(LFP_ARG0 as u32);  // &slot[destruct_start]
            mov x14, (NIL_VALUE);
            dloop:
            str x14, [x11];
            sub x11, x11, #(8);
            sub x12, x12, #(1);
            cbnz x12, dloop;
            dskip:
        // count = reg_num - arg_num
            ldrh x15, [x(PC.0), #(4)];  // reg_num
            ldrh x11, [x(PC.0), #(2)];  // arg_num
            sub x12, x15, x11;
            cbz x12, skip;
        // base = lfp - reg_num*8 - LFP_ARG0: the run is [base + 8,
        // base + 8 + count*8), filled upward from x10 = base + 8.
            neg x15, x15;
            add x15, x(LFP.0), x15, lsl #(3);
            sub x15, x15, #(LFP_ARG0 as u32);
            mov x14, (NIL_VALUE);
            add x10, x15, #(8);
        // An odd count stores one slot alone ...
            tbz x12, #(0), even;
            str x14, [x10];
            add x10, x10, #(8);
            sub x12, x12, #(1);
            cbz x12, skip;
            even:
        );
        // ... the rest goes through v0 (scratch) holding nil twice: a
        // 16-byte store if the count is 2 mod 4, then 32 bytes per
        // `stp q0, q0`.
        self.a64_dup_2d(0, 14);
        monoasm_arm64!(&mut self.jit,
            tbz x12, #(1), loop_;
        );
        self.a64_str_q_post16(0, 10);
        monoasm_arm64!(&mut self.jit,
            sub x12, x12, #(2);
            cbz x12, skip;
            loop_:
        );
        self.a64_stp_q_post32(0, 10);
        monoasm_arm64!(&mut self.jit,
            subs x12, x12, #(4);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &loop_);
        monoasm_arm64!(&mut self.jit,
            skip:
        // The named `&block` parameter's slot (`[PC+12]`, 0: none) starts
        // cleared to 0: "not assigned, the frame's block handler is the
        // value" (x86 `clear_block_param`).
            ldrh x10, [x(PC.0), #(12)];
            cbz x10, bskip;
            neg x10, x10;
            add x10, x(LFP.0), x10, lsl #(3);
            mov x14, (0u64);
            stur x14, [x10, #(-(LFP_SELF as i32))];
            bskip:
            add x(PC.0), x(PC.0), #(16);
        );
        // Callee-entry GC/preempt poll, mirroring x86 `vm_init`: frame
        // linked, sp adjusted, locals nil-filled — a fully
        // frame-consistent poll point on every entry path (including
        // the poll-free Rust invokers).
        self.a64_vm_execute_gc();
    }

    ///
    /// The pre-instruction stub while allocations are recorded: note in
    /// *places* that the running frame is at the instruction about to run,
    /// then go on to its handler in *next*. (x86 `gen_alloc_step`.)
    ///
    /// Entered where a handler is: PC at the instruction, x30 dead.
    ///
    pub(in crate::codegen) fn gen_alloc_step(&mut self, places: u64, next: u64) -> CodePtr {
        let p = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            ldr  x9, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
            mov  x10, (crate::alloc_trace::PLACE_MASK);
            and  x10, x9, x10;
            mov  x11, (places);
            add  x10, x11, x10;
            str  x9, [x10];
            str  x(PC.0), [x10, #(8)];
            // What `a64_fetch_and_dispatch` leaves for the handler.
            mov  x(TBL.0), (next);
            ldrb x(OP.0), [x(PC.0), #(OPECODE)];
            ldr  x(TGT.0), [x(TBL.0), x(OP.0), lsl #3];
            br   x(TGT.0);
        );
        p
    }

    ///
    /// Trace mode's pre-instruction stub (`Codegen::set_trace_level`):
    /// hand the instruction about to run to `tracepoint::trace_step`,
    /// then go on to its real handler. (x86 `gen_trace_step`.)
    ///
    /// Entered where a handler is: PC at the instruction, x30 dead.
    ///
    pub(in crate::codegen) fn gen_trace_step(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        let table = self.trace_base.as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(PC.0);
            mov x9, (crate::builtins::tracepoint::trace_step as *const () as u64);
            blr x9;
            // The hook runs Ruby: the frame can have moved to the heap.
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];
            cbz x0, raise;
            // What `a64_fetch_and_dispatch` leaves for the handler.
            mov  x(TBL.0), (table);
            ldrb x(OP.0), [x(PC.0), #(OPECODE)];
            ldr  x(TGT.0), [x(TBL.0), x(OP.0), lsl #3];
            br   x(TGT.0);
        );
        p
    }

    ///
    /// Trace mode's `Init`: the frame is set up as `a64_op_init_method`
    /// does, and then `:call` / `:b_call` is raised. (x86 `gen_trace_init`.)
    ///
    pub(in crate::codegen) fn gen_trace_init(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        let raise = self.entry_raise.clone();
        let ok = self.jit.label();
        self.a64_init_method_body();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            sub x2, x(PC.0), #(16);
            mov x9, (crate::builtins::tracepoint::trace_enter as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];
            cbnz x0, ok;
            // `entry_raise` takes the pc of the raising instruction.
            sub x(PC.0), x(PC.0), #(16);
            b raise;
            ok:
        );
        self.a64_fetch_and_dispatch();
        p
    }

    /// Trace mode's `LoopStart`: the back-edge poll alone. (x86
    /// `gen_trace_loop_start`.)
    pub(in crate::codegen) fn gen_trace_loop_start(&mut self) -> CodePtr {
        let p = self.jit.get_current_address();
        self.a64_vm_execute_gc();
        monoasm_arm64!(&mut self.jit,
            add x(PC.0), x(PC.0), #(16);
        );
        self.a64_fetch_and_dispatch();
        p
    }
}
