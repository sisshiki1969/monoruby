use super::*;
use monoasm_macro::monoasm_arm64;
use crate::bytecode::OPCODE_SUB_POLY;
use crate::bytecode::layout::{
    IC_CLASS, IC_FUNCID, IC_VERSION, OPCODE_SUB_BYTE, SEND_ARG, SEND_CALLSITE_ID, SEND_LEN,
    SEND_POS_NUM, SEND_RECV, SEND_RET,
};

impl Codegen {

    /// op 30-33 `send`/`send_simple`: method call. Reads the monomorphic inline
    /// cache on the VM fast path (mirrors x86 `vm_send`): if the receiver class
    /// and `class_version` match the cached pair, the cached FuncId is used
    /// directly; otherwise the slow path calls `find_method` and refills the
    /// cache (FuncId/class/version via [`Self::a64_save_method_cache`]), which
    /// also lets the JIT specialize the site. A cached FuncId of 0 means
    /// method_missing. Handles the simple case (no kw/block/splat). The send
    /// and its inline cache (32 bytes) are laid out as `bytecode::layout`'s
    /// `SEND_*` / `IC_*` say.
    pub(in crate::codegen) fn a64_op_send(&mut self, is_simple: bool) -> CodePtr {
        let p = self.jit.get_current_address();
        let mm = self.jit.label();
        let argloop = self.jit.label();
        let argdone = self.jit.label();
        let generic = self.jit.label();
        let docall = self.jit.label();
        let skip = self.jit.label();
        let after_call = self.jit.label();
        let exec = self.jit.label();
        let slow_class = self.jit.label();
        let slow_ver = self.jit.label();
        let raise = self.entry_raise.clone();
        let get_class = self.get_class.clone();
        let ic_class = self.jit.label();
        // Absolute address of the global `class_version` (aarch64 has no
        // RIP-relative addressing, so we bake the data label's address in).
        let cv_addr = self
            .jit
            .get_label_address(&self.class_version_label())
            .as_ptr() as u64;
        // Raise SystemStackError before pushing the new frame (so the caller's
        // LFP is still intact when entry_raise inspects it for a rescue).
        // No call-site GC/preempt poll here: the callee entry
        // (`a64_op_init_method` / JIT `InitMethod`) polls on every
        // invocation, which covers all Ruby-level callees; native callees
        // are bounded between the caller's loop-edge/entry polls.
        self.a64_check_stack();
        // push_cont_frame: save caller PC (sp -= 16; [sp] = PC)
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(16);
            str x(PC.0), [sp];
        // receiver
            ldrh x10, [x(PC.0), #(SEND_RECV as u32)];
        );
        self.a64_load_slot(X10, X4, X11); // X4 = recv
        // callee self slot
        monoasm_arm64!(&mut self.jit,
            stur x4, [sp, #(-((RSP_LOCAL_FRAME + LFP_SELF) as i32))];
        // Monomorphic inline-cache fast path (mirrors x86 `vm_send`): compute
        // the receiver class and compare it against the cached (class,
        // class_version); on a hit, use the cached FuncId directly instead of
        // calling find_method. Inline-cache layout is PC-relative and absolute
        // (aarch64 does not pre-advance PC): +16 FuncId, +24 class, +28 version.
        // get_class: x0 = recv in, w0 = class out (clobbers x1/x2/x9/lr; x4 is
        // preserved but recv is reloaded from its slot where needed).
            mov x0, x4;
            bl get_class;
            // Representation refinement (see `BIGNUM_CLASS`; mirrors x86
            // `vm_send`): a heap Integer's cache tag is the Bignum tag.
            cmp w0, #(INTEGER_CLASS.u32());
        );
        self.jit.bcond_label(Cond::Ne, &ic_class);
        monoasm_arm64!(&mut self.jit,
            tbnz x4, #(0), ic_class;
            mov x0, (BIGNUM_CLASS.u32() as u64);
        ic_class:
            ldr w11, [x(PC.0), #(IC_CLASS as u32)];  // CACHED_CLASS
            cmp w0, w11;
        );
        self.jit.bcond_label(Cond::Ne, &slow_class); // class mismatch (maybe polymorphic)
        monoasm_arm64!(&mut self.jit,
            mov x11, (cv_addr);
            ldr w11, [x11];             // current class_version
            ldr w12, [x(PC.0), #(IC_VERSION as u32)];  // CACHED_VERSION
            cmp w11, w12;
        );
        self.jit.bcond_label(Cond::Ne, &slow_ver); // version mismatch -> plain refill
        monoasm_arm64!(&mut self.jit,
        // cache hit: load the cached FuncId. 0 means method_missing was cached.
            exec:
            ldr w0, [x(PC.0), #(IC_FUNCID as u32)];   // CACHED_FUNCID
            cbz x0, mm;
        // get_func_data: X15 = funcinfo_base + funcid*64 + FUNCINFO_DATA
            lsl x10, x0, #(6);
            mov x11, (GLOBALS_FUNCINFO as u64);
            add x11, x(GLOBALS.0), x11;
            ldr x11, [x11];
            add x10, x10, x11;
            add x15, x10, #(FUNCINFO_DATA as u32);
        // set_method_outer: zero outer/svar; set meta (kept in X14).
            mov x12, (0);
            stur x12, [sp, #(-((RSP_LOCAL_FRAME + LFP_OUTER) as i32))];
            stur x12, [sp, #(-((RSP_LOCAL_FRAME + LFP_SVAR) as i32))];
            ldr x14, [x15, #(FUNCDATA_META as u32)];
            stur x14, [sp, #(-((RSP_LOCAL_FRAME + LFP_META) as i32))];
        // Simple-send opcodes (no block/splat/kw at the call site) may take
        // the fast positional-copy path when the callee is also simple and
        // arity matches. The full-send opcodes always go generic so that
        // set_frame_block / splat / keyword handling runs.
            ldrh x9, [x(PC.0), #(SEND_POS_NUM as u32)];  // pos_num
        );
        if is_simple {
            monoasm_arm64!(&mut self.jit,
                lsr x16, x14, #(56);  // kind byte
                tbz x16, #(4), generic;
                ldrh x16, [x15, #(FUNCDATA_MIN as u32)];
                cmp x9, x16;
            );
            self.jit.bcond_label(Cond::Ne, &generic);
        } else {
            monoasm_arm64!(&mut self.jit,
                b generic;
            );
        }
        // --- simple path: zero block + copy positional args directly ---
        monoasm_arm64!(&mut self.jit,
            stur x12, [sp, #(-((RSP_LOCAL_FRAME + LFP_BLOCK) as i32))];  // block = 0
        );
        self.a64_send_args_base();
        monoasm_arm64!(&mut self.jit,
            cbz x9, argdone;
            neg x9, x9;
            argloop:
            add x11, x10, x9, lsl #(3);
            ldr x12, [x11, #(8)];  // src = [base + i*8 + 8]
            sub x13, sp, #((RSP_LOCAL_FRAME + LFP_SELF) as u32);
            add x13, x13, x9, lsl #(3);
            str x12, [x13];  // dst = callee self slot + i*8
            add x9, x9, #(1);
            cbnz x9, argloop;
            argdone:
            b docall;
            generic:
        );
        if is_simple {
            // The second in-line binding (`JitModule::vm_bind_args`):
            // optional parameters, defaulted keywords, a `&block`
            // parameter.
            let bind = self.vm_bind_args.clone();
            self.a64_send_args_base();
            monoasm_arm64!(&mut self.jit,
                bl bind;
                cbnz x0, docall;
            );
        }
        monoasm_arm64!(&mut self.jit,
        // --- generic path: vm_handle_arguments(exec, globals, caller_lfp,
        // callee_lfp, callid). Handles rest/optional/keyword/splat + block. ---
            sub x3, sp, #(RSP_LOCAL_FRAME as u32);  // callee lfp
        // Reserve scratch below the callee frame (= ofs*16 + 16, 16-aligned)
        // so the C call's frame can't trample the callee frame being built.
        // Save the pre-reservation SP (X25) and funcdata ptr (X26) in
        // callee-saved registers (AAPCS64 preserves x19-x28); X15 is
        // caller-saved so it would otherwise be lost. Restore SP directly
        // from X25 afterwards.
            mov x25, sp;  // X25 = SP before reservation
            mov x26, x15;
            ldrh x10, [x15, #(FUNCDATA_OFS as u32)];
            lsl x10, x10, #(4);
            add x10, x10, #(16);
            sub x11, x25, x10;
            mov sp, x11;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);  // caller lfp
            ldr w4, [x(PC.0), #(SEND_CALLSITE_ID as u32)];  // callid
            mov x9, (runtime::vm_handle_arguments as *const () as u64);
            blr x9;
            mov x15, x26;  // restore funcdata ptr
            mov sp, x25;  // restore SP directly
            cbz x0, raise;
            docall:
        // call_funcdata: push_frame + set_lfp + pc + blr codeptr + restore cfp
            ldr x10, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
            sub x11, sp, #(RSP_CFP as u32);
            str x10, [x11];
            str x11, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
            sub x(LFP.0), sp, #(RSP_LOCAL_FRAME as u32);
            stur x(LFP.0), [sp, #(-((RSP_CFP + CFP_LFP) as i32))];
        // 4th arg (X3) = call-site BytecodePtr, for with-pc builtins (x86
        // sets `rcx = r13 - 16`); aarch64 PC is already the call site.
            mov x3, x(PC.0);
            ldr x(PC.0), [x15, #(FUNCDATA_PC as u32)];
            ldr x10, [x15, #(FUNCDATA_CODEPTR as u32)];
            blr x10;
        );
        monoasm_arm64!(&mut self.jit,
        // pop_frame: EXEC.cfp = (X29 - BP_CFP). Mirrors x86 `lea r14,[rbp-8]`
        // — set EXEC.cfp to the *address* of this frame's CFP descriptor (set
        // up by the caller's push_frame before our vm_entry). We must NOT
        // reload from `[SP - RSP_CFP]`: AAPCS64 has no red zone, so the inner
        // BLR's callee may use that slot as a local and clobber it. The
        // descriptor at `[X29 - BP_CFP]` lives in this frame's "header" area
        // (above the locals/LFP) and is safe across nested calls.
            sub x10, x29, #(BP_CFP as u32);
            str x10, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
        // restore caller LFP from its own frame (x86 `restore_lfp`):
        // LFP = [x29 - (BP_CFP + CFP_LFP)]. The callee clobbers LFP, so we
        // reload it from the caller's stable frame pointer (x29 == x86 rbp).
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];
        // pop_cont_frame: restore PC, advance past the 32-byte send
            after_call:
            ldr x(PC.0), [sp];
            add sp, sp, #(16);
            cbz x0, raise;  // result 0 => error
            ldrh x10, [x(PC.0), #(SEND_RET as u32)];  // ret slot
            add x(PC.0), x(PC.0), #(SEND_LEN as u32);
            cbz x10, skip;
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            stur x0, [x11, #(-(LFP_SELF as i32))];
            skip:
        );
        self.a64_fetch_and_dispatch();
        // method_missing: invoke_method_missing(vm, globals, recv, lfp,
        // callid) -> Option, then join the result path. The receiver register
        // was clobbered by find_method, so reload it from the recv slot.
        // invoke_method_missing manages its own frames and preserves PC/LFP
        // (callee-saved), but `method_missing` may turn the block literal
        // passed here into a Proc (`def method_missing(*, &b)`), which moves
        // this frame to the heap: the preserved LFP is then the abandoned
        // stack copy, so reload it from the cfp (x86 `restore_lfp`).
        monoasm_arm64!(&mut self.jit,
            mm:
            ldrh x10, [x(PC.0), #(SEND_RECV as u32)];  // recv slot
        );
        self.a64_slot_value(X10);
        monoasm_arm64!(&mut self.jit,
            mov x2, x10;  // receiver
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x3, x(LFP.0);
            ldr w4, [x(PC.0), #(SEND_CALLSITE_ID as u32)];  // callid
            mov x9, (crate::codegen::runtime::invoke_method_missing as *const () as u64);
            blr x9;
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];
            b after_call;
        );
        // --- slow path: inline-cache miss. Look up the method, populate the
        // inline cache (FuncId/class/version via a64_save_method_cache) so the
        // JIT can type the site, then rejoin at `exec`. A method_missing result
        // (FuncId 0) is cached as well, so repeated misses hit the fast path and
        // fall through to `mm` without re-running find_method.
        //
        // `slow_class` is the class-mismatch entry (mirrors x86 `slow_path1`):
        // if a FuncId was already cached, the call site has now seen >=2
        // receiver classes, so mark it polymorphic by writing 1 to the
        // `opcode_sub` byte (offset +7; PC points at the op start on aarch64).
        // The JIT reads this back via `BytecodePtr::opcode_sub()` and emits a
        // non-deoptimizing dispatch instead of a monomorphic class guard. The
        // version-mismatch entry (`slow_ver`, x86 `slow_path2`) skips this:
        // the class still matched, so a stale class_version is not polymorphism.
        monoasm_arm64!(&mut self.jit,
            slow_class:
            ldr w11, [x(PC.0), #(IC_FUNCID as u32)];  // CACHED_FUNCID
            cbz w11, slow_ver;          // nothing cached yet -> first resolution
            ldrb w11, [x(PC.0), #(OPCODE_SUB_BYTE as u32)];
            tbnz w11, #(OPCODE_SUB_POLY.trailing_zeros()), slow_ver; // already stamped
            add w11, w11, #(OPCODE_SUB_POLY as u32);
            strb w11, [x(PC.0), #(OPCODE_SUB_BYTE as u32)];  // opcode_sub |= POLY
            slow_ver:
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr w2, [x(PC.0), #(SEND_CALLSITE_ID as u32)];  // callid
        // reload recv from the callee self slot (get_class/find_method clobber
        // the caller-saved receiver register; recv was stored there above).
            ldur x3, [sp, #(-((RSP_LOCAL_FRAME + LFP_SELF) as i32))];
        // Reserve scratch below the callee frame being built: its slots
        // (LFP_SELF in particular) live *below* SP, and AAPCS64 has no
        // red zone, so find_method's C frame would otherwise overwrite
        // them — boot-breaking once the callee's frame happens to reach
        // that depth. Mirrors x86 `subq rsp, 1016` around the same call
        // and the vm_handle_arguments reservation below.
            sub sp, sp, #(1024);
            mov x9, (runtime::find_method as *const () as u64);
            // x0 = (ClassId to tag the cache with) << 32 | FuncId
            // (low 32 = 0 -> method_missing). The tag is the receiver's
            // IC class, or its real class for a bool receiver whose
            // method is not unified across TrueClass/FalseClass (#713).
            blr x9;
            add sp, sp, #(1024);
        );
        // Populate the inline cache (X0 = FuncId, preserved across the call).
        self.a64_save_method_cache();
        monoasm_arm64!(&mut self.jit,
            b exec;
        );
        p
    }

    /// op 34/35 `Yield`: invoke the current block. Bytecode (32 bytes):
    /// `+0` callid, `+4` ret slot. The block's func/outer come from
    /// `get_yield_data`; self is the block's captured self. Args are set up
    /// via the runtime arg massager (callsite-driven).
    pub(in crate::codegen) fn a64_op_yield(&mut self, is_simple: bool) -> CodePtr {
        let p = self.jit.get_current_address();
        let docall = self.jit.label();
        let raise = self.entry_raise.clone();
        let skip = self.jit.label();
        let symbol = self.jit.label();
        let done = self.jit.label();
        // Stack check only, mirroring x86 `vm_yield` (and `a64_op_send`).
        // The block body's entry poll (`a64_op_init_method` / JIT
        // `InitMethod`) fires on every yield, so signals / GC / preemption
        // get a per-iteration safepoint without a call-site poll here.
        self.a64_check_stack();
        let yield_block = self.yield_block.clone();
        let resolved = self.jit.label();
        // push_cont_frame: save caller PC
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(16);
            str x(PC.0), [sp];
        // A Proc or the block literal of a caller is resolved in machine
        // code (`yield_block`): x0 = outer (Lfp), x1 = func_id.
            bl yield_block;
            cbnz x0, resolved;
        // The rest, and the errors: get_yield_data(vm, globals) -> x0, x1.
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x9, (runtime::get_yield_data as *const () as u64);
            blr x9;
            cbz x0, raise;  // no block -> error set
        );
        // Forward an outer frame already moved to the heap to its live
        // copy, as the x86-64 `vm_yield` does (`get_proc_data`). Clobbers
        // X9-X11 only; X1 (the FuncId) survives.
        self.a64_resolve_invalidated_outer(0);
        monoasm_arm64!(&mut self.jit,
            resolved:
        // `&:sym` answers no FuncId, the symbol's frame in x0: the named
        // method is called straight from this frame, with no block frame
        // between (`yield_symbol_proc`).
            cbz x1, symbol;
            mov x25, x0;  // X25 = outer (callee-saved across later calls)
        // get_func_data from func_id (X1) -> X15
            lsl x10, x1, #(32);
            lsr x10, x10, #(32);
            lsl x10, x10, #(6);
            mov x11, (GLOBALS_FUNCINFO as u64);
            add x11, x(GLOBALS.0), x11;
            ldr x11, [x11];
            add x10, x10, x11;
            add x15, x10, #(FUNCINFO_DATA as u32);
        // block frame setup: outer = X25, self = outer.self, svar/block 0.
            mov x12, (0);
            stur x25, [sp, #(-((RSP_LOCAL_FRAME + LFP_OUTER) as i32))];
            stur x12, [sp, #(-((RSP_LOCAL_FRAME + LFP_SVAR) as i32))];
            stur x12, [sp, #(-((RSP_LOCAL_FRAME + LFP_BLOCK) as i32))];
            ldur x10, [x25, #(-(LFP_SELF as i32))];  // self = outer.self
            stur x10, [sp, #(-((RSP_LOCAL_FRAME + LFP_SELF) as i32))];
            ldr x14, [x15, #(FUNCDATA_META as u32)];
            stur x14, [sp, #(-((RSP_LOCAL_FRAME + LFP_META) as i32))];
        );
        if is_simple {
            // A site with positional arguments only (`YieldSimple`) and a
            // block with required parameters only: bound in line
            // (`JitModule::vm_bind_args`), whatever the count, except a
            // lone value for several parameters.
            let bind = self.vm_bind_args.clone();
            monoasm_arm64!(&mut self.jit,
                ldrh x9, [x(PC.0), #(SEND_POS_NUM as u32)];  // pos_num
            );
            self.a64_send_args_base();
            monoasm_arm64!(&mut self.jit,
                bl bind;
                cbnz x0, docall;
            );
        }
        monoasm_arm64!(&mut self.jit,
        // generic arg setup: vm_handle_arguments(vm, globals, caller_lfp,
        // callee_lfp, callid). Reserve scratch; preserve SP/funcdata.
            sub x3, sp, #(RSP_LOCAL_FRAME as u32);  // callee_lfp
            mov x25, sp;
            mov x26, x15;
            ldrh x10, [x15, #(FUNCDATA_OFS as u32)];
            lsl x10, x10, #(4);
            add x10, x10, #(16);
            sub x11, x25, x10;
            mov sp, x11;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);  // caller lfp
            ldr w4, [x(PC.0), #(SEND_CALLSITE_ID as u32)];  // callid
            mov x9, (runtime::vm_handle_arguments as *const () as u64);
            blr x9;
            mov x15, x26;
            mov sp, x25;
            cbz x0, raise;
            docall:
        // call_funcdata
            ldr x10, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
            sub x11, sp, #(RSP_CFP as u32);
            str x10, [x11];
            str x11, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
            sub x(LFP.0), sp, #(RSP_LOCAL_FRAME as u32);
            stur x(LFP.0), [sp, #(-((RSP_CFP + CFP_LFP) as i32))];
            mov x3, x(PC.0);  // call-site pc for with-pc builtins
            ldr x(PC.0), [x15, #(FUNCDATA_PC as u32)];
            ldr x10, [x15, #(FUNCDATA_CODEPTR as u32)];
            blr x10;
            ldur x10, [sp, #(-(RSP_CFP as i32))];
            str x10, [x(EXEC.0), #(EXECUTOR_CFP as u32)];
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];  // restore caller LFP
        // pop_cont_frame + store result to ret slot [pc+4]
            done:
            ldr x(PC.0), [sp];
            add sp, sp, #(16);
            cbz x0, raise;
            ldrh x10, [x(PC.0), #(SEND_RET as u32)];  // ret slot
            add x(PC.0), x(PC.0), #(SEND_LEN as u32);
            cbz x10, skip;
            neg x10, x10;
            add x11, x(LFP.0), x10, lsl #(3);
            stur x0, [x11, #(-(LFP_SELF as i32))];
            skip:
        );
        self.a64_fetch_and_dispatch();

        // yield_symbol_proc(vm, globals, callid, caller_lfp, outer) -> x0 =
        // Option<Value>; the cont frame above is still pushed, so it rejoins
        // the epilogue that pops it.
        self.jit.bind_label(symbol);
        monoasm_arm64!(&mut self.jit,
            mov x4, x0;                 // outer: the symbol's frame
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldr w2, [x(PC.0), #(SEND_CALLSITE_ID as u32)];          // callid
            mov x3, x(LFP.0);
            mov x9, (runtime::yield_symbol_proc as *const () as u64);
            blr x9;
            // The named method runs with this frame as its caller, so it may
            // have moved the frame to the heap (`binding` / `eval`).
            ldur x(LFP.0), [x29, #(-((BP_CFP + CFP_LFP) as i32))];
        );
        self.jit.b_label(&done);
        p
    }

    /// x10 <- the address of the first argument of the send / yield at PC
    /// (the caller's register `SEND_ARG`).
    fn a64_send_args_base(&mut self) {
        monoasm_arm64!(&mut self.jit,
            ldrh x10, [x(PC.0), #(SEND_ARG as u32)];  // arg slot
            neg x10, x10;
            add x10, x(LFP.0), x10, lsl #(3);
            sub x10, x10, #(LFP_SELF as u32);
        );
    }

    /// `vm_bind_args` (see the field doc), the twin of the x86-64
    /// `gen_vm_bind_args`. Entered by `bl`, so the callee frame under
    /// construction is where the call site has it.
    pub(in crate::codegen) fn a64_gen_vm_bind_args(&mut self) {
        let vm_bind_args = self.vm_bind_args.clone();
        let block = self.jit.label();
        let block_ok = self.jit.label();
        let copy = self.jit.label();
        let copy_loop = self.jit.label();
        let fill_head = self.jit.label();
        let fill_loop = self.jit.label();
        let bound = self.jit.label();
        let runtime = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            vm_bind_args:
            ldrh x16, [x15, #(FUNCDATA_INL_MIN as u32)];
            cmp x9, x16;
        );
        self.jit.bcond_label(Cond::Lo, &block);
        monoasm_arm64!(&mut self.jit,
            ldrh x16, [x15, #(FUNCDATA_MAX as u32)];
            cmp x9, x16;
        );
        self.jit.bcond_label(Cond::Hi, &runtime);
        monoasm_arm64!(&mut self.jit,
        // A method or a native function: `None` up to the last optional /
        // keyword slot.
            ldrh x16, [x15, #(FUNCDATA_INL_FILL as u32)];
            mov x17, (0);
            copy:
        // x9: the number of values to copy
        // x16: the last slot to fill
        // x17: the value for the slots past the values
            mov x12, (0);
            stur x12, [sp, #(-((RSP_LOCAL_FRAME + LFP_BLOCK) as i32))];  // block = 0
            sub x13, sp, #((RSP_LOCAL_FRAME + LFP_SELF) as u32);  // the callee's self slot
            neg x16, x16;
            neg x11, x9;
            cbz x9, fill_head;
            neg x9, x9;
            copy_loop:
            add x12, x10, x9, lsl #(3);
            ldr x12, [x12, #(8)];  // src = [base + i*8 + 8]
            add x0, x13, x9, lsl #(3);
            str x12, [x0];  // dst = callee self slot + i*8
            add x9, x9, #(1);
            cbnz x9, copy_loop;
            fill_head:
            cmp x11, x16;
        );
        self.jit.bcond_label(Cond::Eq, &bound);
        monoasm_arm64!(&mut self.jit,
            fill_loop:
            sub x11, x11, #(1);
            add x0, x13, x11, lsl #(3);
            str x17, [x0];
            cmp x11, x16;
        );
        self.jit.bcond_label(Cond::Ne, &fill_loop);
        monoasm_arm64!(&mut self.jit,
            bound:
            mov x0, (1);
            ret;
            block:
        // A block (bit 2 of the kind byte) with required parameters only
        // (bit 4).
            tbz x14, #(60), runtime;
            tbz x14, #(58), runtime;
            ldrh x16, [x15, #(FUNCDATA_MIN as u32)];
        // A lone value for several parameters may be an Array to spread.
            cmp x9, #(1);
        );
        self.jit.bcond_label(Cond::Ne, &block_ok);
        monoasm_arm64!(&mut self.jit,
            cmp x16, #(1);
        );
        self.jit.bcond_label(Cond::Hi, &runtime);
        monoasm_arm64!(&mut self.jit,
            block_ok:
            mov x17, (NIL_VALUE);
            cmp x9, x16;
        );
        self.jit.bcond_label(Cond::Ls, &copy);
        monoasm_arm64!(&mut self.jit,
        // More values than parameters: the excess is dropped.
            mov x9, x16;
            b copy;
            runtime:
            mov x0, (0);
            ret;
        );
    }

    /// Stamp the method-call inline cache so the JIT can specialize this call
    /// site (otherwise `pc.method_cache()` stays `None` and every call deopts).
    /// Mirrors x86 `save_cache`. On entry X0 = `runtime::find_method`'s packed
    /// result: the cache-tag ClassId in the high 32 bits and the resolved
    /// FuncId in the low 32 (the tag is the receiver's IC class, or its real
    /// class for a bool receiver with a non-unified method — #713). Writes
    /// FuncId @ `[PC+16]`, the tag ClassId @ `[PC+24]` and the current
    /// class_version @ `[PC+28]` (the layout `method_cache()` reads). On exit
    /// X0 = the FuncId (zero-extended); clobbers X1/X11.
    pub(in crate::codegen) fn a64_save_method_cache(&mut self) {
        let cv_addr = self
            .jit
            .get_label_address(&self.class_version_label())
            .as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            str w0, [x(PC.0), #(IC_FUNCID as u32)];   // CACHED_FUNCID (low 32 bits)
            lsr x1, x0, #(32);
            str w1, [x(PC.0), #(IC_CLASS as u32)];   // CACHED_CLASS (cache tag)
            mov x11, (cv_addr);
            ldr w1, [x11];              // class_version (i32)
            str w1, [x(PC.0), #(IC_VERSION as u32)];   // CACHED_VERSION
            ldr w0, [x(PC.0), #(IC_FUNCID as u32)];   // X0 = FuncId (u32, zero-ext)
        );
    }
}
