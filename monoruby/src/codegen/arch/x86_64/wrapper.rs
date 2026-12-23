use super::*;
use monoasm_macro::monoasm;

impl Codegen {
    pub(crate) fn gen_wrapper(&mut self, globals: &Globals, fid: FuncId) -> DestLabel {
        let no_jit = globals.no_jit;
        let entry = self.jit.label();
        self.jit.bind_label(entry.clone());
        match &globals.store[fid].kind {
            FuncKind::ISeq(iseq) => {
                // Consume the trivial-body hint only for real methods: a
                // BLOCK's wrapper is reached by iterator invokers whose
                // native loops rely on the block's entry safepoint poll —
                // fast-returning would make `Thread#kill` unable to reach
                // a `loop {}` spinner. (Block hints exist for the
                // define_method proc-method fold, which elides the call
                // inside a JIT caller that has its own polls.)
                let hint = if globals.store[fid].is_not_block() {
                    globals.store[*iseq].hint
                } else {
                    ISeqHint::Normal
                };
                match hint {
                    ISeqHint::ConstReturn(imm) => {
                        // Trivial method: return constant immediately without
                        // frame creation or bytecode execution.
                        monoasm!( &mut self.jit,
                            movq rax, (imm.id());
                            ret;
                        );
                    }
                    ISeqHint::SelfReturn => {
                        // Trivial method: return self (LFP_SELF) immediately.
                        monoasm!( &mut self.jit,
                            movq rax, [r14 - (LFP_SELF)];
                            ret;
                        );
                    }
                    // The caller has already bound the positionals into
                    // the new frame and checked the arity (`vm_call`'s
                    // simple copy, or `vm_handle_arguments`), so the
                    // argument is in its slot by the time we run.
                    ISeqHint::ArgReturn(n) => {
                        let offset = LFP_ARG0 + 8 * n as i32;
                        monoasm!( &mut self.jit,
                            movq rax, [r14 - (offset)];
                            ret;
                        );
                    }
                    ISeqHint::Normal => {
                        if !no_jit {
                            self.gen_jit_stub();
                        } else {
                            self.gen_vm_stub()
                        }
                    }
                }
            }
            FuncKind::Proc(proc) => {
                let cover = globals.store.coverage.bmethod_addr(fid);
                //self.vm_execute_gc();
                let outer_ptr = match proc.outer_lfp() {
                    Some(outer) => outer.as_ptr() as usize,
                    None => 0,
                };
                // `Coverage`: the call of a covered `define_method` method.
                if let Some(addr) = cover {
                    monoasm! { &mut self.jit,
                        movq rax, (addr);
                        addq [rax], 1;
                    }
                }
                monoasm! { &mut self.jit,
                    movl rdx, (proc.func_id().get());
                    movq rax, (outer_ptr);
                }
                // rax: outer, rdx: FuncId
                self.get_func_data();
                // rax: outer, r15: &FuncData
                monoasm! { &mut self.jit,
                    // set outer
                    movq [r14 - (LFP_OUTER)], rax;
                    // use given self
                    // set meta; tag with the proc-method bit so that
                    // `handle_error` absorbs `MethodReturn` at this
                    // frame (define_method's `return` acts like a
                    // lambda-style method return).
                    movq rax, [r15 + (FUNCDATA_META)];
                    movq rdi, (Meta::PROC_METHOD_MASK);
                    orq  rax, rdi;
                    movq [r14 - (LFP_META)], rax;
                    // set pc
                    movq r13, [r15 + (FUNCDATA_PC)];
                    jmp [r15 + (FUNCDATA_CODEPTR)];    // CALL_SITE
                }
            }
            FuncKind::Builtin { abs_address } => {
                self.gen_native_func_wrapper(*abs_address, globals.store[fid].meta().reg_num())
            }
            FuncKind::AttrReader { ivar_name } => self.gen_attr_reader(*ivar_name),
            FuncKind::AttrWriter { ivar_name } => self.gen_attr_writer(*ivar_name),
            FuncKind::StructReader { slot_index, inline } => {
                self.gen_struct_reader(*slot_index, *inline)
            }
            FuncKind::StructWriter { slot_index, inline } => {
                self.gen_struct_writer(*slot_index, *inline)
            }
        };
        self.jit.finalize();
        entry
    }

    ///
    /// The stub of [`Codegen::lazy_entry`].
    ///
    /// ### in
    /// - r14: the method's frame, laid out by the caller
    ///
    /// The caller's frame data below `rsp` is stepped over as the JIT
    /// warm-up stub does (`gen_compile_patch`). An error of the compile is
    /// the method's own: zero in `rax`, with the frame still the caller's
    /// to pop.
    ///
    pub(in crate::codegen) fn gen_lazy_entry(&mut self) -> DestLabel {
        let entry = self.jit.label();
        let raise = self.jit.label();
        monoasm! { &mut self.jit,
        entry:
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, r14;
            subq rsp, 4088;
            movq rax, (runtime::lazy_compile_entry as *const ());
            call rax;
            addq rsp, 4088;
            testq rax, rax;
            jeq  raise;
            movq r13, [rax + (FUNCDATA_PC)];
            jmp  [rax + (FUNCDATA_CODEPTR)];
        raise:
            xorq rax, rax;
            ret;
        }
        entry
    }

    ///
    /// Set jit compilation stub code for an entry point of each Ruby methods.
    ///
    fn gen_jit_stub(&mut self) {
        let vm_entry = self.vm_entry();
        let entry = self.jit.label();
        let entry_addr = self.jit.get_current_address().as_ptr() as u64;
        let (cont, counter) = self.gen_compile_patch(&vm_entry, &entry, count_start_compile());
        self.jit_stubs.insert(entry_addr, JitStub { cont, counter });
    }

    fn gen_vm_stub(&mut self) {
        let vm_entry = self.vm_entry();
        monoasm!( &mut self.jit,
            jmp vm_entry;
        );
    }

    ///
    /// Generate a wrapper for a native function with C ABI.
    ///
    /// - stack layout at the point of just after a wrapper was called.
    /// ~~~text
    ///       +-------------+
    ///  0x00 | return addr | <- rsp
    ///       +-------------+
    /// -0x08 |             |
    ///       +-------------+
    /// -0x10 |    meta     |
    ///       +-------------+
    /// -0x18 |  %0 (self)  |
    ///       +-------------+
    /// -0x20 | %1(1st arg) |
    ///       +-------------+
    ///
    ///  meta
    /// +-------------------+ -0x08
    /// |     2:Native      |
    /// +-------------------+ -0x0a
    /// |    register_len   |
    /// +-------------------+ -0x0c
    /// |                   |
    /// +      FuncId       + -0x0e
    /// |                   |
    /// +-------------------+ -0x10
    ///
    /// argument registers:
    ///   rdx: number of args
    ///
    /// global registers:
    ///   rbx: &mut Interp
    ///   r12: &mut Globals
    ///   r13: pc (dummy for builtin funcions)
    /// ~~~
    ///
    /// The frame a builtin is entered with is laid out from its own `meta`
    /// (`reg_num`), which never changes after definition, so the size the
    /// callee frame takes below `rsp` is a constant here
    /// ([`native_frame_size`]); debug builds check the frame's `meta` agrees.
    fn gen_native_func_wrapper(&mut self, abs_address: u64, reg_num: u16) {
        let frame_size = native_frame_size(reg_num);
        monoasm!( &mut self.jit,
            pushq rbp;
            movq rbp, rsp;
        );
        #[cfg(debug_assertions)]
        {
            let ok = self.jit.label();
            monoasm!( &mut self.jit,
                movzxw rax, [r14 - (LFP_REGNUM)];
                cmpq rax, (reg_num as i32);
                jeq ok;
                int3;
            ok:
            );
        }
        monoasm!( &mut self.jit,
            subq rsp, (frame_size);

            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, r14;    // rdx <- lfp
            movq rax, (abs_address);
            call rax;   // CALL_SITE

            leave;
            ret;
        );
    }

    ///
    /// The traced stub of `:c_call` / `:c_return`: what every native
    /// method (an attribute or `Struct` accessor included) is entered
    /// through while they are traced (`Globals::set_native_trace`).
    ///
    /// Entered as the method's own wrapper is, with its frame pushed:
    /// `tracepoint::native_enter` raises `:c_call` and answers the
    /// method's own entry (0 when a hook raised), which is called with
    /// the call-site pc of a with-pc builtin back in rcx, and
    /// `tracepoint::native_leave` raises `:c_return` on what it answered.
    /// The callee frame below the caller's `rsp` is stepped over first,
    /// as `gen_native_func_wrapper` does, since the hooks run Ruby.
    ///
    pub(in crate::codegen) fn gen_native_trace_stub(&mut self) -> CodePtr {
        let entry = self.jit.get_current_address();
        let error = self.jit.label();
        self.attr_wrapper_prologue();
        monoasm!( &mut self.jit,
            // The call-site pc, twice to keep `rsp` 16-byte aligned.
            pushq rcx;
            pushq rcx;
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, r14;
            movq rax, (crate::builtins::tracepoint::native_enter);
            call rax;
            testq rax, rax;
            jeq  error;
            movq rcx, [rsp];
            call rax;
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, r14;
            movq rcx, rax;
            movq rax, (crate::builtins::tracepoint::native_leave);
            call rax;
            leave;
            ret;
        error:
            xorq rax, rax;
            leave;
            ret;
        );
        entry
    }

    ///
    /// Generate attr_reader.
    ///
    /// The wrapper calls into Rust, so it must first step `rsp` past the
    /// callee frame exactly as `gen_native_func_wrapper` does: an invoker
    /// (`Executor::invoke_func` — `ary.sum(&:attr)`) lays the frame out
    /// *below* its `rsp` and reads the saved cfp back from
    /// `[rsp - RSP_CFP]` after the call, so a plain `sub rsp, 8; call`
    /// would push the C return address straight over that slot and
    /// leave `Executor::cfp` pointing into machine code.
    ///
    fn gen_attr_reader(&mut self, ivar_name: IdentId) {
        let cache = self.jit.data_i64(-1);
        self.attr_wrapper_prologue();
        monoasm!( &mut self.jit,
            movq rdi, [r14 - (LFP_SELF)];  // self: Value
            movq rsi, (ivar_name.get()); // name: IdentId
            movq rdx, r12; // &mut Globals
            lea  rcx, [rip + cache];
            movq rax, (get_instance_var_with_cache);
            call rax;
            leave;
            ret;
        );
    }

    ///
    /// Generate attr_writer (same frame discipline as `gen_attr_reader`).
    ///
    fn gen_attr_writer(&mut self, ivar_name: IdentId) {
        let cache = self.jit.data_i64(-1);
        self.attr_wrapper_prologue();
        monoasm!( &mut self.jit,
            movq rdi, rbx; //&mut Executor
            movq rsi, r12; //&mut Globals
            movq rdx, [r14 - (LFP_SELF)];  // self: Value
            movq rcx, (ivar_name.get()); // name: IdentId
            movq r8, [r14 - (LFP_ARG0)];  //val: Value
            lea  r9, [rip + cache];
            movq rax, (set_instance_var_with_cache);
            call rax;
            leave;
            ret;
        );
    }

    /// `push rbp; mov rbp, rsp; sub rsp, <frame>` — reserve the callee
    /// frame (`RSP_LOCAL_FRAME` + the registers `meta` declares, rounded
    /// to keep `rsp` 16-byte aligned) before calling out to Rust.
    fn attr_wrapper_prologue(&mut self) {
        monoasm!( &mut self.jit,
            pushq rbp;
            movq rbp, rsp;
            movzxw rax, [r14 - (LFP_REGNUM)];
            addq rax, ((RSP_LOCAL_FRAME + LFP_ARG0) / 8 + 1);
            andq rax, (-2);
            shlq rax, 3;
            subq rsp, rax;
        );
    }

    ///
    /// Generate a `Struct` member reader. With the slot vector now
    /// stored as a `SmallVec<[Value; STRUCT_INLINE_SLOTS]>` directly
    /// in the RValue's `kind` union (no Box), the inline case is a
    /// **single mov** matching the inline-ivar `attr_reader` codegen.
    /// The heap case dereferences `RVALUE_OFFSET_HEAP_PTR` once.
    ///
    /// Inline:
    /// ```asm
    ///   mov rdi, [r14 - LFP_SELF]
    ///   mov rax, [rdi + RVALUE_OFFSET_INLINE + slot*8]
    ///   ret
    /// ```
    /// Heap:
    /// ```asm
    ///   mov rdi, [r14 - LFP_SELF]
    ///   mov rdi, [rdi + RVALUE_OFFSET_HEAP_PTR]
    ///   mov rax, [rdi + slot*8]
    ///   ret
    /// ```
    fn gen_struct_reader(&mut self, slot_index: u16, inline: bool) {
        if inline {
            monoasm!( &mut self.jit,
                movq rdi, [r14 - (LFP_SELF)];
                movq rax, [rdi + ((slot_index as i32) * 8 + RVALUE_OFFSET_INLINE as i32)];
                ret;
            );
        } else {
            monoasm!( &mut self.jit,
                movq rdi, [r14 - (LFP_SELF)];
                movq rdi, [rdi + (RVALUE_OFFSET_HEAP_PTR as i32)];
                movq rax, [rdi + ((slot_index as i32) * 8)];
                ret;
            );
        }
    }

    ///
    /// Generate a `Struct` member writer. Routes through a small
    /// runtime helper (`set_struct_slot_with_check`) to keep the
    /// frozen check + error-flag plumbing in Rust. The helper itself
    /// figures out inline vs. heap from the receiver's `SmallVec`,
    /// so the wrapper-level codegen is identical for both cases.
    ///
    /// The helper is a Rust call, so the callee frame is reserved first,
    /// as in `gen_attr_reader` (which has the reason).
    fn gen_struct_writer(&mut self, slot_index: u16, _inline: bool) {
        self.attr_wrapper_prologue();
        monoasm!( &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, [r14 - (LFP_SELF)];
            movq rcx, [r14 - (LFP_ARG0)];
            movq r8, (slot_index as u32);
            movq rax, (crate::builtins::struct_class::set_struct_slot_with_check);
            call rax;
            leave;
            ret;
        );
    }
}

/// The bytes a native wrapper reserves below its frame pointer for the
/// callee frame of a builtin with `reg_num` registers, rounded to keep `rsp`
/// 16-byte aligned: `((reg_num + (RSP_LOCAL_FRAME + LFP_ARG0) / 8 + 1) & !1) * 8`.
pub(in crate::codegen) fn native_frame_size(reg_num: u16) -> i32 {
    ((reg_num as i32 + (RSP_LOCAL_FRAME + LFP_ARG0) / 8 + 1) & !1) * 8
}
