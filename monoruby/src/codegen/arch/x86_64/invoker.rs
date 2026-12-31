use super::*;
use crate::codegen::runtime::{PROCDATA_FUNCID, PROCDATA_OUTER};
use monoasm_macro::monoasm;

impl JitModule {
    ///
    /// The method invoker.
    ///
    /// `at_site`: the variant an operator's generic helper calls a method
    /// through (`Executor::at_site`). A send leaves a cont
    /// frame under the callee — its pc and a pad word — and this variant
    /// does the same with the operator's pc (`Executor::site_pc`), so
    /// that the callee's `Cfp::caller_pc_slot` is the line of the
    /// operator. Under the plain variant that slot is one of the
    /// registers the prologue saved.
    ///
    pub(in crate::codegen) fn method_invoker(&mut self, at_site: bool) -> MethodInvoker {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        // rdi: &mut Executor
        // rsi: &mut Globals
        // rdx: FuncId
        // rcx: receiver: Value
        // r8:  *args: *const Value
        // r9:  len: usize
        // r10: Option<Hashmap>
        // r11: Option<BlockHandler>
        let error_exit = self.jit.label();
        let site_exit = self.jit.label();
        monoasm! { &mut self.jit,
            movq r10, [rsp + 16];
            movq r11, [rsp + 8];
        }
        self.invoker_prologue(&error_exit);
        if at_site {
            monoasm! { &mut self.jit,
                // The cont frame: pad, then the operator's pc.
                movq rax, [rbx + (EXECUTOR_SITE_PC)];
                pushq rax;
                pushq rax;
            }
        }
        self.invoker_frame_setup(false, true);
        self.invoker_args_setup(if at_site { &site_exit } else { &error_exit }, true);
        self.call_invoker();
        if at_site {
            monoasm! { &mut self.jit,
            site_exit:
                addq rsp, 16;
            }
        }
        self.invoker_epilogue(&error_exit);

        #[cfg(feature = "perf")]
        self.perf_info(pair, "method-invoker");

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }

    ///
    /// The block invoker.
    ///
    /// `at_site`: the variant a helper yields through when it runs a block
    /// for its instruction (`Executor::at_site`) — a Hash's default proc
    /// reached from `h[k]`. Like the `at_site` method invoker, it leaves a
    /// cont frame holding the instruction's pc (`Executor::site_pc`) under
    /// the block's frame (#2285).
    ///
    pub(in crate::codegen) fn block_invoker(&mut self, at_site: bool) -> BlockInvoker {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        // rdi: &mut Executor
        // rsi: &mut Globals
        // rdx: &BlockData
        // rcx: <dummy>
        // r8:  *args: *const Value
        // r9:  len: usize
        // r10: Option<Hashmap>
        let error_exit = self.jit.label();
        let site_exit = self.jit.label();
        monoasm! { &mut self.jit,
            movq r10, [rsp + 8];
        }
        self.invoker_prologue(&error_exit);
        if at_site {
            monoasm! { &mut self.jit,
                // The cont frame: pad, then the instruction's pc.
                movq rax, [rbx + (EXECUTOR_SITE_PC)];
                pushq rax;
                pushq rax;
            }
        }
        self.invoker_frame_setup(true, false);
        self.invoker_args_setup(if at_site { &site_exit } else { &error_exit }, true);
        self.call_invoker();
        if at_site {
            monoasm! { &mut self.jit,
            site_exit:
                addq rsp, 16;
            }
        }
        self.invoker_epilogue(&error_exit);

        #[cfg(feature = "perf")]
        self.perf_info(pair, "block-invoker");

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }

    /// `at_site`: as for [`Self::block_invoker`], for the String command
    /// of a `trap` evaluated in the frame that polls
    /// (`Executor::at_poll_site`).
    pub(in crate::codegen) fn block_invoker_with_self(&mut self, at_site: bool) -> BlockInvoker {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        // rdi: &mut Executor
        // rsi: &mut Globals
        // rdx: &BlockData
        // rcx: self: Value
        // r8:  *args: *const Value
        // r9:  len: usize
        // r10: Option<Hashmap>
        let error_exit = self.jit.label();
        let site_exit = self.jit.label();
        monoasm! { &mut self.jit,
            movq r10, [rsp + 8];
        }
        self.invoker_prologue(&error_exit);
        if at_site {
            monoasm! { &mut self.jit,
                // The cont frame: pad, then the poll's pc.
                movq rax, [rbx + (EXECUTOR_SITE_PC)];
                pushq rax;
                pushq rax;
            }
        }
        self.invoker_frame_setup(true, true);
        monoasm! { &mut self.jit,
            // The definition scope of the frame (`ScopeWord`).
            movq rax, [rbx + (EXECUTOR_BLOCK_SCOPE)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], rax;
        }
        self.invoker_args_setup(if at_site { &site_exit } else { &error_exit }, true);
        self.call_invoker();
        if at_site {
            monoasm! { &mut self.jit,
            site_exit:
                addq rsp, 16;
            }
        }
        self.invoker_epilogue(&error_exit);

        #[cfg(feature = "perf")]
        self.perf_info(pair, "block-invoker-with-self");

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }

    pub(in crate::codegen) fn binding_invoker(&mut self) -> BindingInvoker {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        // rdi: &mut Executor
        // rsi: &mut Globals
        // rdx: Lfp
        let error_exit = self.jit.label();
        self.invoker_prologue(&error_exit);
        monoasm! { &mut self.jit,
            // set lfp
            movq r14, rdx;
            // set FuncId
            movl rdx, [r14 - (LFP_FUNCID)];
        };
        self.get_func_data();
        self.call_invoker_with_binding();
        self.invoker_epilogue(&error_exit);

        #[cfg(feature = "perf")]
        self.perf_info(pair, "binding-invoker");

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }

    /// First activation of a fiber.
    ///
    /// `write_parent` distinguishes the resume-style activation (the caller
    /// becomes CRuby's `prev`, so `Fiber.yield` returns to it) from a
    /// `Fiber#transfer` activation, which must leave `parent_fiber` unset so
    /// a yield inside the transferred fiber raises FiberError.
    ///
    /// On body termination (and on an activation error, whose unwind used to
    /// pop garbage from the child stack), `fiber_on_terminate` marks the
    /// child dead, relays a pending error to the return target's executor,
    /// and yields the executor whose saved context is restored — the eagerly
    /// maintained `return_to`, which for a transferred fiber is *not* the
    /// activator.
    fn fiber_invoker_inner(&mut self, with_self: bool, write_parent: bool) -> FiberInvoker {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        // rdi: &mut Executor
        // rsi: &mut Globals
        // rdx: &BlockkData
        // rcx: Value (self) or unused
        // r8:  *args: *const Value
        // r9:  len: usize
        // [rsp + 8]: *mut Executor
        let error_exit = self.jit.label();
        monoasm! { &mut self.jit,
            movq rax, [rsp + 8];
        };
        self.push_callee_save();
        monoasm! { &mut self.jit,
            movq [rdi + (EXECUTOR_RSP_SAVE)], rsp; // [vm.rsp_save] <- rsp
            movq rsp, [rax + (EXECUTOR_RSP_SAVE)]; // rsp <- [child_vm.rsp_save]
        }
        if write_parent {
            monoasm! { &mut self.jit,
                movq [rax + (EXECUTOR_PARENT_FIBER)], rdi; // [child_vm.parent_fiber] <- vm
            }
        }
        // `:fiber_switch` of a fiber that is starting, raised here on its
        // own stack before its body has a frame. A hook that raises ends
        // the fiber (rax = 0 with the exception pending on it).
        let start = self.jit.label();
        const _: () = assert!(crate::builtins::tracepoint::event::FIBER_SWITCH == 0x1000);
        monoasm! { &mut self.jit,
            movq rbx, rax;
            movq r12, rsi;
            testb [r12 + (GLOBALS_TRACE_EVENTS as i32 + 1)], 0x10;
            jeq  start;
            pushq rdx;
            pushq rcx;
            pushq r8;
            pushq r9;
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (crate::builtins::tracepoint::fiber_started as *const () as u64);
            call rax;
            popq r9;
            popq r8;
            popq rcx;
            popq rdx;
            testq rax, rax;
            jeq  error_exit;
        start:
            xorq r10, r10;
        }
        self.invoker_frame_setup(true, with_self);
        self.invoker_args_setup(&error_exit, true);
        self.call_invoker();
        monoasm! { &mut self.jit,
        error_exit:
            // rax: body result, or 0 when an error is pending on the child.
            movq r15, rax; // r15 is restored from the target's stack below
            movq rdi, rbx;
            movq rax, (crate::executor::fiber_on_terminate as *const () as u64);
            call rax;      // rax <- return-target executor
            movq rsp, [rax + (EXECUTOR_RSP_SAVE)];
            movq rax, r15;
        }
        self.pop_callee_save();
        monoasm! { &mut self.jit,
            ret;
        };

        #[cfg(feature = "perf")]
        self.perf_info(
            pair,
            match (with_self, write_parent) {
                (true, _) => "fiber-invoker-with-self",
                (false, true) => "fiber-invoker",
                (false, false) => "fiber-invoker-transfer",
            },
        );

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }

    pub(in crate::codegen) fn fiber_invoker(&mut self) -> FiberInvoker {
        self.fiber_invoker_inner(false, true)
    }

    pub(in crate::codegen) fn fiber_invoker_with_self(&mut self) -> FiberInvoker {
        self.fiber_invoker_inner(true, true)
    }

    pub(in crate::codegen) fn fiber_invoker_transfer(&mut self) -> FiberInvoker {
        self.fiber_invoker_inner(false, false)
    }

    pub(in crate::codegen) fn resume_fiber(
        &mut self,
    ) -> extern "C" fn(*mut Executor, &mut Executor, Value) -> Option<Value> {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        self.push_callee_save();
        monoasm! { &mut self.jit,
            movq [rdi + (EXECUTOR_RSP_SAVE)], rsp; // [vm.rsp_save] <- rsp
            movq rsp, [rsi + (EXECUTOR_RSP_SAVE)]; // rsp <- [child_vm.rsp_save]
            movq [rsi + (EXECUTOR_PARENT_FIBER)], rdi; // [child_vm.parent_fiber] <- vm
        }
        self.pop_callee_save();
        monoasm! { &mut self.jit,
            movq rax, rdx;
            ret;
        };

        #[cfg(feature = "perf")]
        self.perf_info(pair, "resume-fiber");

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }

    /// `Fiber#transfer` switch primitive: like `resume_fiber` but does NOT
    /// establish the child's `parent_fiber` (CRuby `prev`) link — a
    /// transferred fiber must not `Fiber.yield` back to its transferrer.
    /// All link bookkeeping (including the eager termination target) is done
    /// on the Rust side before this is called.
    pub(in crate::codegen) fn transfer_fiber(
        &mut self,
    ) -> extern "C" fn(*mut Executor, &mut Executor, Value) -> Option<Value> {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        self.push_callee_save();
        monoasm! { &mut self.jit,
            movq [rdi + (EXECUTOR_RSP_SAVE)], rsp; // [vm.rsp_save] <- rsp
            movq rsp, [rsi + (EXECUTOR_RSP_SAVE)]; // rsp <- [child_vm.rsp_save]
        }
        self.pop_callee_save();
        monoasm! { &mut self.jit,
            movq rax, rdx;
            ret;
        };

        #[cfg(feature = "perf")]
        self.perf_info(pair, "transfer-fiber");

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }

    pub(in crate::codegen) fn yield_fiber(&mut self) -> extern "C" fn(*mut Executor, Value) -> Option<Value> {
        let codeptr = self.jit.get_current_address();

        #[cfg(feature = "perf")]
        let pair = self.get_address_pair();

        self.push_callee_save();
        monoasm! { &mut self.jit,
            movq [rdi + (EXECUTOR_RSP_SAVE)], rsp; // [vm.rsp_save] <- rsp
            movq rdi, [rdi + (EXECUTOR_PARENT_FIBER)]; // rdi <- [vm.parent_fiber]
            movq rsp, [rdi + (EXECUTOR_RSP_SAVE)]; // rsp <- [parent.rsp_save]
        }
        self.pop_callee_save();
        monoasm! { &mut self.jit,
            movq rax, rsi;
            ret;
        };

        #[cfg(feature = "perf")]
        self.perf_info(pair, "yield-fiber");

        unsafe { std::mem::transmute(codeptr.as_ptr()) }
    }
}

impl JitModule {
    ///
    /// Get *ClassId* of the *Value*.
    ///
    /// #### in
    /// - rdi: Value
    ///
    /// #### out
    /// - rax: ClassId
    ///
    pub(in crate::codegen) fn get_class(&mut self) -> DestLabel {
        let label = self.label();
        let l1 = self.label();
        let err = self.label();
        let fixnum = self.label();
        let flonum = self.label();
        let symbol = self.label();
        let nil = self.label();
        let bool_ = self.label();
        monoasm!(&mut self.jit,
        label:
            testq rdi, 0b001;
            jnz   fixnum;
            testq rdi, 0b010;
            jnz   flonum;
            testq rdi, 0b111;
            jnz   l1;
            testq rdi, rdi;
            jz    err;
            movl  rax, [rdi + (RVALUE_OFFSET_CLASS)];
            ret;
        l1:
            cmpb  rdi, (TAG_SYMBOL);
            je    symbol;
            cmpq  rdi, (NIL_VALUE);
            je    nil;
            // TRUE_VALUE and FALSE_VALUE differ only in bit 3, so test with
            // the bit forced on and a single compare. Both true and false
            // therefore report `BOOL_CLASS` for inline-cache purposes.
            movq  rax, rdi;
            orq   rax, 8;
            cmpq  rax, (TRUE_VALUE);
            je    bool_;
        err:
            movq  rax, (illegal_classid);  // rdi: Value
            call  rax;
            // no return
            ret;
        fixnum:
            movl  rax, (INTEGER_CLASS.u32());
            ret;
        flonum:
            movl  rax, (FLOAT_CLASS.u32());
            ret;
        symbol:
            movl  rax, (SYMBOL_CLASS.u32());
            ret;
        nil:
            movl  rax, (NIL_CLASS.u32());
            ret;
        bool_:
            movl  rax, (BOOL_CLASS.u32());
            ret;
        );
        label
    }

    /*pub(super) fn entry_panic(&mut self) -> DestLabel {
        let label = self.label();
        monoasm! {&mut self.jit,
        label:
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::_dump_stacktrace);
            call rax;
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::panic);
            jmp rax;
            leave;
            ret;
        }
        label
    }*/
}

extern "C" fn illegal_classid(v: Value) {
    panic!("illegal Value for get_class(): {:016x}", v.id());
}

impl JitModule {
    fn invoker_prologue(&mut self, error: &DestLabel) {
        // rdi: &mut Interp
        // rsi: &mut Globals
        let overflow = self.jit.label();
        monoasm! { &mut self.jit,
            pushq rbx;
            pushq r12;
            pushq r13;
            pushq r14;
            pushq r15;
            cmpq rsp, [rdi + (EXECUTOR_STACK_LIMIT)];
            jle  overflow;
            movq rbx, rdi;
            movq r12, rsi;
        }

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        overflow:
            movq rax, (stack_overflow);
            call rax;
            jmp error;
        }
        self.jit.select_page(0);
    }

    ///
    /// Frame preparation.
    ///
    /// ### in
    /// - rcx: `self` (if *specify_self* is true)
    /// - rdx: FuncId (if *invoke_block* is false) or &BlockData (if *invoke_block* is true)
    /// - r11: BlockHandler (if *invoke_block* is false)
    ///
    /// ### out
    /// - r15: &FuncData
    /// - rsi: Meta
    /// - rcx: self
    ///
    fn invoker_frame_setup(&mut self, invoke_block: bool, specify_self: bool) {
        if invoke_block {
            if specify_self {
                // rcx holds self here, not a block handler: the
                // with-self invoker forwards no block (as on aarch64).
                // A Method#to_proc body reads this slot to forward a
                // block, so it must not see self there.
                monoasm! { &mut self.jit,
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
                };
            } else {
                monoasm! { &mut self.jit,
                    // set block (rcx holds optional block handler passed from caller)
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], rcx;
                };
            }
            monoasm! { &mut self.jit,
                movq rax, [rdx + (PROCDATA_OUTER)];        // rax <- outer_lfp
                movl rdx, [rdx + (PROCDATA_FUNCID)];    // rdx <- FuncId
            };
            // ProcData.outer may have been cached when the owner
            // frame was still on the stack (e.g. `Kernel#loop`
            // captures before iterating) and been invalidated since
            // by `move_frame_to_heap`. Forward to the heap copy so
            // the invoked block sees a consistent outer.
            self.resolve_invalidated_outer(GP::Rax);
            self.get_func_data();
            // r15: &FuncData
            self.set_block_outer();
            if !specify_self {
                monoasm! { &mut self.jit,
                    // set self
                    movq  rcx, [rax - (LFP_SELF)];
                };
            }
        } else {
            self.get_func_data();
            monoasm! { &mut self.jit,
                // set block
                movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], r11;
            };
            self.set_method_outer()
        }
        monoasm! { &mut self.jit,
            // set self
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rcx;
            // set meta
            movq rsi, [r15 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rsi;
        };
    }

    ///
    /// Handle arguments.
    ///
    /// In invoker call, CallSiteInfo is not available.
    /// All invoker callsites have no splat arguments, no keyword arguments, and no hash splat arguments (thus, no extra positional arguments).
    /// So conditions below are met, we can optimize this.
    /// - the callee is_simple (no optional, no post, no rest, no keyword, no keyword rest, no block arguments)
    /// - req == pos_num
    /// - thus, no single argument expansion
    ///
    /// ### in
    /// - rdi: arg_num
    /// - rsi: Meta
    /// - r15: &FuncData
    /// - r8: args: *const Value
    /// - r9: len: usize
    /// - r10: Option<Hashmap>
    /// - r15: &FuncData
    ///
    /// ### destroy
    /// - caller save registers
    ///
    fn invoker_args_setup(&mut self, error_exit: &DestLabel, upward: bool) {
        let generic = self.jit.label();
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            // check whether the callee is_simple
            shrq rsi, 56;
            testq rsi, 0b1_0000;
            jz  generic;
            // check whether req == pos_num
            cmpw r9, [r15 + (FUNCDATA_MIN)];
            jne generic;
            // check keyword arguments
            testq r10, r10;
            jnz generic;
        }

        let loop_ = self.jit.label();
        monoasm! { &mut self.jit,
            // r8 : *args
            // r9 : len
            testq r9, r9;
            jeq  exit;
        };
        if upward {
            monoasm! { &mut self.jit,
                movq rdi, r9;
                negq r9;
            loop_:
                movq rax, [r8 + rdi * 8 - 8];
                movq [rsp + r9 * 8 - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
                subq rdi, 1;
                addq r9, 1;
                jne  loop_;
                jmp exit;
            };
        } else {
            monoasm! { &mut self.jit,
                negq r9;
            loop_:
                movq rax, [r8 + r9 * 8 + 8];
                movq [rsp + r9 * 8 - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
                addq r9, 1;
                jne  loop_;
                jmp exit;
            };
        }

        monoasm! { &mut self.jit,
        generic:
            lea  rdx, [rsp - (RSP_LOCAL_FRAME)]; // callee lfp: Lfp
        }
        self.push_stack_offset();
        monoasm! { &mut self.jit,
            movq rcx, r9; // arg_num
            movq rdi, rbx; // &mut Executor
            movq rsi, r12; // &mut Globals
            movq r9, r10;
            movq rax, (if upward {runtime::handle_invoker_arguments} else {runtime::handle_invoker_arguments2});
            call rax;
        }
        self.pop_stack_offset();
        monoasm! { &mut self.jit,
            testq rax, rax;
            jz  error_exit;
        }
        self.jit.bind_label(exit);
    }

    fn invoker_epilogue(&mut self, error_exit: &DestLabel) {
        monoasm! { &mut self.jit,
        error_exit:
            popq r15;
            popq r14;
            popq r13;
            popq r12;
            popq rbx;
            ret;
        }
    }
}
