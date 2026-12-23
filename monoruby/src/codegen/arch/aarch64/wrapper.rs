//! aarch64 per-method entry wrappers: `gen_wrapper`, attr/struct
//! accessors, and the native (builtin) function wrapper.
//!
//! Counterpart of `arch/x86_64/wrapper.rs`.

use super::*;
use monoasm_macro::monoasm_arm64;

impl Codegen {
    /// Per-method entry wrapper. For ISeq methods this installs the method-JIT
    /// trigger, or — under `--no-jit` — the vm-stub `b vm_entry` (x86
    /// `gen_vm_stub`). TODO(aarch64): other FuncKinds
    /// (Builtin/AttrReader/ConstReturn/…).
    pub(crate) fn gen_wrapper(&mut self, globals: &Globals, fid: FuncId) -> DestLabel {
        let no_jit = globals.no_jit;
        let entry = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            entry:
        );
        match &globals.store[fid].kind {
            // The hint is consumed only for real methods — a block's
            // wrapper must keep its entry safepoint poll (see the x86
            // twin's comment).
            FuncKind::ISeq(iseq) => match if globals.store[fid].is_not_block() {
                globals.store[*iseq].hint
            } else {
                ISeqHint::Normal
            } {
                // Trivial methods: return the constant / self immediately with
                // no frame creation or bytecode execution (mirrors x86
                // `gen_wrapper`). Reached from the VM tier, invokers
                // (send / Method#call / block yields), and non-foldable
                // polymorphic JIT sites; foldable JIT'd call sites already
                // const-fold the hint in the front-end.
                ISeqHint::ConstReturn(imm) => {
                    monoasm_arm64!(&mut self.jit,
                        mov x0, (imm.id());
                        ret;
                    );
                }
                ISeqHint::SelfReturn => {
                    monoasm_arm64!(&mut self.jit,
                        ldur x0, [x(LFP.0), #(-(LFP_SELF as i32))];
                        ret;
                    );
                }
                // Bound into the frame by the caller before we run (see the
                // x86 twin); `ARG_RETURN_MAX` keeps the offset within
                // `ldur`'s 9-bit immediate.
                ISeqHint::ArgReturn(n) => {
                    let offset = LFP_ARG0 + 8 * n as i32;
                    monoasm_arm64!(&mut self.jit,
                        ldur x0, [x(LFP.0), #(-(offset))];
                        ret;
                    );
                }
                ISeqHint::Normal => {
                let vm_entry = self.vm_entry();
                // JIT trigger (Phase 3a/3b). Per-method JIT-entry slot + call
                // counter (both heap-leaked so their absolute addresses are
                // known at emit time — aarch64 `adr` can't reach a JIT data
                // label from the lazily-generated wrapper). On each call:
                //   - if the slot is non-zero, the method was compiled → branch
                //     to the JIT code (indirect-dispatch install; aarch64 has no
                //     runtime branch patching);
                //   - else decrement the counter; when it hits 0 call
                //     jit_profile_patch, which runs the front-end + aarch64
                //     lowering and, on success, writes the compiled entry into
                //     the slot. Unsupported AsmInsts bail → stays VM.
                // x19..x23 are callee-saved across the `extern "C"` call; LR is
                // saved across `blr`.
                if no_jit {
                    // `--no-jit`: never install the JIT trigger; stay in the VM
                    // (mirrors x86 `gen_wrapper` emitting `gen_vm_stub`). Without
                    // this gate the method JIT — and its class-version recompile
                    // path — fires regardless of the flag.
                    self.a64_far_branch(&vm_entry, false);
                } else {
                    let counter_addr = Box::into_raw(Box::new(count_start_compile())) as u64;
                    let entry_addr = self.jit.get_label_address(&entry).as_ptr() as u64;
                    self.jit_stubs.insert(
                        entry_addr,
                        JitStub {
                            counter: counter_addr,
                        },
                    );
                    let jit_slot = Box::into_raw(Box::new(0u64)) as u64;
                    let run_jit = self.jit.label();
                    let compile_hot = self.jit.label();
                    monoasm_arm64!(&mut self.jit,
                        mov x9, (jit_slot);
                        ldr x10, [x9];
                        cbnz x10, run_jit;       // already compiled → JIT code
                        mov x9, (counter_addr);
                        ldr w11, [x9];           // 32-bit counter (zero-extended)
                        sub x11, x11, #1;
                        str w11, [x9];
                        // not hot yet → VM. `vm_entry` lives in the startup VM
                        // blob, but this wrapper is generated lazily and can sit
                        // >1MB away, out of a conditional branch's ±1MB (imm19)
                        // range. So branch over a *near* label and reach
                        // `vm_entry` with an unconditional `b` (±128MB).
                        cbz x11, compile_hot;    // hot → fall through to compile
                    );
                    // not hot yet → VM (long range; see `a64_far_branch`)
                    self.a64_far_branch(&vm_entry, false);
                    monoasm_arm64!(&mut self.jit,
                    compile_hot:
                        // hot enough overall: profile this self-class and
                        // compile only if *it* (not just any class) is hot.
                        // jit_profile_patch(globals=x20, lfp=x22, slot, &counter)
                        mov x0, x(GLOBALS.0);
                        mov x1, x(LFP.0);
                        mov x2, (jit_slot);      // where to publish the entry
                        mov x3, (counter_addr);  // re-armed if this class isn't hot yet
                        str x30, [sp, #-16]!;    // save LR
                        // Reserve scratch below SP so the (deep) compile C-call
                        // can't trample the just-built callee Ruby frame, which
                        // sits just below SP and which compile_patch inspects
                        // (mirrors x86 `subq rsp, 4088`). 4080 fits a 12-bit imm
                        // and is 16-aligned.
                        sub sp, sp, #(4080);
                        mov x9, (crate::codegen::compiler::jit_profile_patch as *const () as u64);
                        blr x9;
                        add sp, sp, #(4080);
                        ldr x30, [sp], #16;      // restore LR
                        b entry;                 // retry: slot now set if compiled
                    run_jit:
                        br x10;                  // tail-call the JIT code
                    );
                }
                }
            }
            FuncKind::Builtin { abs_address } => {
                let abs = *abs_address;
                self.a64_gen_native_func_wrapper(abs, globals.store[fid].meta().reg_num());
            }
            FuncKind::AttrReader { ivar_name } => {
                let name = *ivar_name;
                self.a64_gen_attr_reader(name);
            }
            FuncKind::AttrWriter { ivar_name } => {
                let name = *ivar_name;
                self.a64_gen_attr_writer(name);
            }
            FuncKind::StructReader { slot_index, inline } => {
                let (slot_index, inline) = (*slot_index, *inline);
                self.a64_gen_struct_reader(slot_index, inline);
            }
            FuncKind::StructWriter { slot_index, .. } => {
                let slot_index = *slot_index;
                self.a64_gen_struct_writer(slot_index);
            }
            FuncKind::Proc(proc) => {
                // Wrapper for a Proc converted into a method (via
                // `define_method(:m, a_proc)`): patch the caller-set frame so
                // that the proc's outer LFP is wired up and the meta carries
                // PROC_METHOD_MASK (so a `return` from inside the proc behaves
                // as a method-return rather than a non-local block exit), then
                // tail-call the proc's codeptr.
                let outer_ptr = match proc.outer_lfp() {
                    Some(outer) => outer.as_ptr() as u64,
                    None => 0,
                };
                let funcid = proc.func_id().get();
                // `Coverage`: the call of a covered `define_method` method.
                if let Some(addr) = globals.store.coverage.bmethod_addr(fid) {
                    monoasm_arm64!(&mut self.jit,
                        mov x9, (addr as u64);
                        ldr x10, [x9];
                        add x10, x10, #1;
                        str x10, [x9];
                    );
                }
                // Pre-load the outer pointer into X12 (caller-saved, but we
                // don't call anything between this and the str below).
                monoasm_arm64!(&mut self.jit,
                    mov x12, (outer_ptr);
                // X2 = FuncId, then resolve &FuncData into X9 (clobbers X10/X11).
                    mov x2, (funcid as u64);
                );
                self.a64_get_func_data_x2();
                // [LFP - LFP_OUTER] = outer  (LFP_OUTER == 0)
                monoasm_arm64!(&mut self.jit,
                    str x12, [x(LFP.0)];
                // [LFP - LFP_META]  = funcdata.meta | PROC_METHOD_MASK
                    ldr x10, [x9, #(FUNCDATA_META as u32)];
                    mov x11, (Meta::PROC_METHOD_MASK);
                    orr x10, x10, x11;
                    stur x10, [x(LFP.0), #(-(LFP_META as i32))];
                // PC = funcdata.pc; tail-call funcdata.codeptr (preserve lr so
                // the proc body returns to the original caller).
                    ldr x(PC.0), [x9, #(FUNCDATA_PC as u32)];
                    ldr x10, [x9, #(FUNCDATA_CODEPTR as u32)];
                    br x10;
                );
            }
        }
        self.jit.finalize();
        entry
    }

    /// Self-class guard stub fronting a freshly compiled method `jit_entry`
    /// (compiled for `self_class`). Mirrors the x86 `class_guard_stub`, but
    /// because aarch64 has no runtime branch patching the per-receiver-class
    /// specializations are chained through an indirect pointer slot rather
    /// than by rewriting jump targets.
    ///
    /// An inherited (shared) method has one `FuncId` reached by every receiver
    /// class, yet the JIT body assumes `self == self_class` (slot %0 is hard
    /// `S(Class(self_class))`, so inner `self.foo` calls resolve monomorphically
    /// and skip their receiver guard). Without this stub a method compiled for
    /// one subclass would be wrongly reused for a sibling subclass.
    ///
    /// ```text
    /// guard:  self.class == self_class ? -> jit_entry
    ///   miss: next_slot set ? -> br it
    ///         else countdown; hot -> compile this new class (extends chain)
    ///                         cold -> vm_entry
    /// ```
    ///
    /// Returns the guard and its miss half — the end of the chain until the
    /// next class is compiled, which is where the class → entry table sends
    /// a class it does not hold (`a64_class_dispatch_stub`).
    pub(in crate::codegen) fn a64_gen_class_guard_stub(
        &mut self,
        self_class: ClassId,
        jit_entry: &DestLabel,
    ) -> (DestLabel, DestLabel) {
        let vm_entry = self.vm_entry();
        let guard = self.jit.label();
        let miss = self.jit.label();
        let run_next = self.jit.label();
        let compile_next = self.jit.label();
        // Per-class chain link (init 0 = not compiled) + recompile counter.
        // Heap-leaked so their absolute addresses can be baked into the stub
        // (aarch64 ADR can't reach a JIT data label from a lazily-emitted stub).
        let next_slot = Box::into_raw(Box::new(0u64)) as u64;
        let next_counter = Box::into_raw(Box::new(COUNT_RECOMPILE_ARECV_CLASS)) as u64;
        monoasm_arm64!(&mut self.jit,
            guard:
            ldur x0, [x(LFP.0), #(-(LFP_SELF as i32))];  // self (GP::Rax == x0; the guard uses x9/x10)
        );
        // self.class != self_class -> miss; a heap Integer (BigNum) receiver is
        // routed straight to vm_entry by `a64_guard_class2` rather than the miss
        // chain (the JIT body only handles fixnum Integer).
        self.a64_guard_class2(GP::Rax, CachedClass::from_class(self_class), &miss);
        monoasm_arm64!(&mut self.jit,
            b jit_entry;             // matched -> tail-call the JIT code
        miss:
            mov x9, (next_slot);
            ldr x10, [x9];
            cbnz x10, run_next;      // chain already extended -> dispatch on
            mov x9, (next_counter);
            ldr w11, [x9];
            sub x11, x11, #1;
            str w11, [x9];
            cbz x11, compile_next;   // hot for this new class -> compile it
        );
        self.a64_far_branch(&vm_entry, false); // still cold -> VM
        monoasm_arm64!(&mut self.jit,
        compile_next:
            // profile this new class; compile a specialization only once it is
            // hot (re-arming next_counter otherwise — see jit_profile_patch).
            // jit_profile_patch(globals=x20, lfp=x22, slot=next_slot, &next_counter)
            mov x0, x(GLOBALS.0);
            mov x1, x(LFP.0);
            mov x2, (next_slot);     // publish the new class's guard here
            mov x3, (next_counter);  // re-armed if this class isn't hot yet
            str x30, [sp, #-16]!;    // save LR
            sub sp, sp, #(4080);     // scratch below the callee frame (see gen_wrapper)
            mov x9, (crate::codegen::compiler::jit_profile_patch as *const () as u64);
            blr x9;
            add sp, sp, #(4080);
            ldr x30, [sp], #16;      // restore LR
            b guard;                 // retry: next_slot now holds the new guard
        run_next:
            br x10;
        );
        (guard, miss)
    }

    ///
    /// The stub a method's dispatch slot holds once its class-guard chain
    /// is long: one probe of the class → entry table instead of a walk
    /// (see `class_dispatch.rs`; mirrors the x86 `class_dispatch_stub`).
    ///
    /// ```text
    /// stub:
    ///     x0 <- self
    ///     immediate?                      -> the chain
    ///     probe the table for self's class
    ///       found                         -> the class's entry
    ///       not found, Integer or Float   -> the chain
    ///       not found                     -> the end of the chain
    /// ```
    ///
    /// Uses x0 and x9-x15, which the guards and the wrapper's own counting
    /// code are free to use as well.
    pub(in crate::codegen) fn a64_class_dispatch_stub(&mut self, header: u64) -> DestLabel {
        let stub = self.jit.label();
        let probe = self.jit.label();
        let hit = self.jit.label();
        let miss = self.jit.label();
        let chain = self.jit.label();
        monoasm_arm64!(&mut self.jit,
        stub:
            ldur x0, [x(LFP.0), #(-(LFP_SELF as i32))];
            mov x9, (0b111);
            and x9, x0, x9;
            cbnz x9, chain;
            ldr w9, [x0, #(RVALUE_OFFSET_CLASS as u32)];
            mov x10, (header);
            ldr x11, [x10, #(CLASS_DISPATCH_TABLE as u32)];
            ldr x12, [x10, #(CLASS_DISPATCH_MASK as u32)];
            mov x13, x9;
        probe:
            and x13, x13, x12;
            add x14, x11, x13, lsl #(CLASS_DISPATCH_SLOT_SHIFT as u32);
            ldr w15, [x14, #(0)];
            cmp x15, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &hit);
        monoasm_arm64!(&mut self.jit,
            cbz x15, miss;
            add x13, x13, #1;
            b probe;
        hit:
            ldr x10, [x14, #(CLASS_DISPATCH_SLOT_TARGET as u32)];
            br x10;
        miss:
            // A heap Integer or Float is not in the table: its class's
            // guard does more than compare the class word.
            sub x9, x9, #(INTEGER_CLASS.u32());
            cmp x9, #(FLOAT_CLASS.u32() - INTEGER_CLASS.u32());
        );
        self.jit.bcond_label(monoasm::Cond::Ls, &chain);
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x10, #(CLASS_DISPATCH_MISS as u32)];
            br x10;
        chain:
            mov x10, (header);
            ldr x10, [x10, #(CLASS_DISPATCH_CHAIN as u32)];
            br x10;
        );
        stub
    }

    ///
    /// The stub of [`Codegen::lazy_entry`].
    ///
    /// ### in
    /// - x22 (`LFP`): the method's frame, laid out by the caller
    ///
    /// The caller's frame data below `sp` is stepped over as the JIT
    /// trigger of `gen_wrapper` does. An error of the compile is the
    /// method's own: zero in `x0`, with the frame still the caller's to
    /// pop.
    ///
    pub(in crate::codegen) fn gen_lazy_entry(&mut self) -> DestLabel {
        let entry = self.jit.label();
        let raise = self.jit.label();
        monoasm_arm64!(&mut self.jit,
        entry:
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);
            str x30, [sp, #-16]!;    // save LR
            sub sp, sp, #(4080);
            mov x9, (runtime::lazy_compile_entry as *const () as u64);
            blr x9;
            add sp, sp, #(4080);
            ldr x30, [sp], #16;      // restore LR
            cbz x0, raise;
            ldr x(PC.0), [x0, #(FUNCDATA_PC as u32)];
            ldr x10, [x0, #(FUNCDATA_CODEPTR as u32)];
            br x10;
        raise:
            ret;                     // x0 == 0: the error is set
        );
        entry
    }

    ///
    /// The traced stub of `:c_call` / `:c_return` (x86
    /// `gen_native_trace_stub`): `tracepoint::native_enter`, the method's
    /// own entry it answers (0: a hook raised) with the call-site pc back
    /// in x3, then `tracepoint::native_leave` on what the method answered.
    ///
    pub(in crate::codegen) fn gen_native_trace_stub(&mut self) -> CodePtr {
        let entry = self.jit.get_current_address();
        let error = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            stp x29, x30, [sp, #(-16)]!;
            mov x29, sp;
        );
        self.a64_reserve_callee_frame();
        monoasm_arm64!(&mut self.jit,
            // The call-site pc of a with-pc builtin.
            str x3, [sp, #(-16)]!;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);
            mov x9, (crate::builtins::tracepoint::native_enter as *const () as u64);
            blr x9;
            cbz x0, error;
            mov x10, x0;
            ldr x3, [sp];
            blr x10;
            mov x3, x0;
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);
            mov x9, (crate::builtins::tracepoint::native_leave as *const () as u64);
            blr x9;
            mov sp, x29;
            ldp x29, x30, [sp], #(16);
            ret;
        error:
            mov x0, #(0);
            mov sp, x29;
            ldp x29, x30, [sp], #(16);
            ret;
        );
        entry
    }

    /// attr_reader: return `self.@ivar_name` via the cached ivar accessor.
    pub(in crate::codegen) fn a64_gen_attr_reader(&mut self, ivar_name: IdentId) {
        // Per-method inline cache (InstanceVarCache, 8 bytes, init -1 = miss).
        // Leaked on the heap so its address is known at emit time; aarch64 ADR
        // can't reach a JIT data label from the lazily-generated wrapper.
        let cache_addr = Box::into_raw(Box::new(-1i64)) as u64;
        monoasm_arm64!(&mut self.jit,
            stp x29, x30, [sp, #(-16)]!;
            mov x29, sp;
        );
        // Step `sp` past the callee frame before calling into Rust (see
        // `a64_gen_native_func_wrapper`): an invoker lays the frame out
        // below its `sp` and reads the saved cfp back from it after the
        // call, so the Rust callee's own stack use must not overlap it.
        self.a64_reserve_callee_frame();
        monoasm_arm64!(&mut self.jit,
            ldur x0, [x(LFP.0), #(-(LFP_SELF as i32))];  // self
            mov x1, (ivar_name.get() as u64);  // name
            mov x2, x(GLOBALS.0);
            mov x3, (cache_addr);  // &cache
            mov x9, (get_instance_var_with_cache as *const () as u64);
            blr x9;
            mov sp, x29;
            ldp x29, x30, [sp], #(16);
            ret;
        );
    }

    /// `sp -= RSP_LOCAL_FRAME + LFP_ARG0 + 8 * reg_num` (16-byte
    /// aligned): reserve the callee frame `meta` declares, as the native
    /// wrapper does, so a Rust call from a wrapper cannot trample it.
    fn a64_reserve_callee_frame(&mut self) {
        monoasm_arm64!(&mut self.jit,
            sub x10, x(LFP.0), #(LFP_REGNUM as u32);
            ldrh x10, [x10];  // reg_num
            add x10, x10, #(((RSP_LOCAL_FRAME + LFP_ARG0) / 8 + 1) as u32);
            mov x11, (!1u64);
            and x10, x10, x11;
            lsl x10, x10, #(3);
            mov x11, sp;
            sub x11, x11, x10;
            mov sp, x11;
        );
    }

    /// attr_writer: `self.@ivar_name = arg0` via the cached ivar setter.
    pub(in crate::codegen) fn a64_gen_attr_writer(&mut self, ivar_name: IdentId) {
        let cache_addr = Box::into_raw(Box::new(-1i64)) as u64;
        monoasm_arm64!(&mut self.jit,
            stp x29, x30, [sp, #(-16)]!;
            mov x29, sp;
        );
        self.a64_reserve_callee_frame();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldur x2, [x(LFP.0), #(-(LFP_SELF as i32))];  // self
            mov x3, (ivar_name.get() as u64);  // name
            ldur x4, [x(LFP.0), #(-(LFP_ARG0 as i32))];  // val
            mov x5, (cache_addr);  // &cache
            mov x9, (set_instance_var_with_cache as *const () as u64);
            blr x9;
            mov sp, x29;
            ldp x29, x30, [sp], #(16);
            ret;
        );
    }

    /// Struct member reader: read inline slot or heap slot directly (no call).
    pub(in crate::codegen) fn a64_gen_struct_reader(&mut self, slot_index: u16, inline: bool) {
        monoasm_arm64!(&mut self.jit,
            ldur x0, [x(LFP.0), #(-(LFP_SELF as i32))];  // self
        );
        if inline {
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x0, #((slot_index as u32) * 8 + RVALUE_OFFSET_INLINE as u32)];
            );
        } else {
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x0, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                ldr x0, [x0, #((slot_index as u32) * 8)];
            );
        }
        monoasm_arm64!(&mut self.jit,
            ret;
        );
    }

    /// Struct member writer: route through set_struct_slot_with_check.
    ///
    /// The helper is a Rust call, so `sp` first steps past the callee
    /// frame, as in `a64_gen_attr_reader` (which has the reason).
    pub(in crate::codegen) fn a64_gen_struct_writer(&mut self, slot_index: u16) {
        monoasm_arm64!(&mut self.jit,
            stp x29, x30, [sp, #(-16)]!;
            mov x29, sp;
        );
        self.a64_reserve_callee_frame();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            ldur x2, [x(LFP.0), #(-(LFP_SELF as i32))];  // self
            ldur x3, [x(LFP.0), #(-(LFP_ARG0 as i32))];  // val
            mov x4, (slot_index as u64);
        );
        self.jit.mov_imm(
            X9,
            crate::builtins::struct_class::set_struct_slot_with_check as *const () as u64,
        );
        monoasm_arm64!(&mut self.jit,
            blr x9;
            mov sp, x29;
            ldp x29, x30, [sp], #(16);
            ret;
        );
    }

    /// Native (builtin) method wrapper: allocate the arg stack region and call
    /// the Rust builtin `fn(vm, globals, lfp)`. Mirrors x86
    /// `gen_native_func_wrapper`, including its constant frame size (the
    /// builtin's `reg_num` never changes after definition; debug builds check
    /// the frame's `meta` agrees).
    pub(in crate::codegen) fn a64_gen_native_func_wrapper(
        &mut self,
        abs_address: u64,
        reg_num: u16,
    ) {
        // ((reg_num + (RSP_LOCAL_FRAME+LFP_ARG0)/8 + 1) & !1) * 8
        let frame_size =
            ((reg_num as u64 + ((RSP_LOCAL_FRAME + LFP_ARG0) / 8 + 1) as u64) & !1) * 8;
        monoasm_arm64!(&mut self.jit,
            stp x29, x30, [sp, #(-16)]!;
            mov x29, sp;
        );
        #[cfg(debug_assertions)]
        {
            let ok = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                sub x10, x(LFP.0), #(LFP_REGNUM as u32);
                ldrh x10, [x10];  // reg_num
                mov x11, (reg_num as u64);
                cmp x10, x11;
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &ok);
            monoasm_arm64!(&mut self.jit,
                brk #(0);
            );
            self.jit.bind_label(ok);
        }
        if frame_size < 4096 {
            monoasm_arm64!(&mut self.jit,
                sub sp, sp, #(frame_size as u32);
            );
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x10, (frame_size);
                mov x11, sp;
                sub x11, x11, x10;
                mov sp, x11;
            );
        }
        monoasm_arm64!(&mut self.jit,
        // builtin(vm, globals, lfp)
            mov x0, x(EXEC.0);
            mov x1, x(GLOBALS.0);
            mov x2, x(LFP.0);
            mov x9, (abs_address);
            blr x9;
            mov sp, x29;
            ldp x29, x30, [sp], #(16);
            ret;
        );
    }
}
