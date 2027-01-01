use super::*;

// ~~~text
// MethodCall
//  0   2   4   6    8  10  12  14
// +---+---+---+---++---+---+---+---+
// |callid |ret| op||  fid  |   -   |
// +---+---+---+---++---+---+---+---+
// InlineCache
// 16  18  20  22   24  26  28  30
// +---+---+---+---++---+---+---+---+
// |pos|arg|rcv| op|| class |version|
// +---+---+---+---++---+---+---+---+
// ~~~

impl Codegen {
    /*///
    /// generate JIT code for a method call which was not cached.
    ///
    pub(super) fn send_not_cached(
        &mut self,
        store: &Store,
        callid: CallSiteId,
        self_class: ClassId,
        pc: BytecodePtr,
        error: DestLabel,
    ) -> CodePtr {
        let callsite = &store[callid];
        let resolved = self.jit.label();
        let slow_path = self.jit.label();
        let global_class_version = self.class_version;

        // r15 <- recv's class
        if callsite.recv.is_self() {
            // If recv is *self*, a recv's class is guaranteed to be ctx.self_class.
            monoasm!( &mut self.jit,
                movl r15, (self_class.u32());
            );
        } else {
            self.load_rdi(callsite.recv);
            let get_class = self.get_class;
            monoasm!( &mut self.jit,
                call get_class;
                movl r15, rax;  // r15: receiver's ClassId
            );
        }
        monoasm! { &mut self.jit,
            movq r13, (pc.as_ptr());
            // check inline cache
            cmpl [r13 + (BC_OFFSET_CACHED_FUNCID)], 0;
            jeq  slow_path;
            // class guard
            cmpl r15, [r13 + (BC_OFFSET_CACHED_CLASS)];
            jne  slow_path;
            // version guard
            movl rax, [rip + global_class_version];
            cmpl [r13 + (BC_OFFSET_CACHED_VERSION)], rax;
            jne  slow_path;
        resolved:
            movl rdx, [r13 + (BC_OFFSET_CACHED_FUNCID)];    // FuncId
        }
        self.get_func_data();
        // r15 <- &FuncData

        monoasm! { &mut self.jit,
            subq  rsp, 16;
            // set prev_cfp
            pushq [rbx + (EXECUTOR_CFP)];
            // set lfp
            lea   rax, [rsp + (24 - RSP_LOCAL_FRAME)];
            pushq rax;
            // set outer
            xorq rax, rax;
            pushq rax;
            // set meta.
            pushq [r15 + (FUNCDATA_META)];
        };
        // set block
        self.push_block(callsite.block_fid, callsite.block_arg);
        // set self
        monoasm!( &mut self.jit,
            pushq [rbp - (jrbp_local(callsite.recv))];
            addq  rsp, 64;
        );

        let return_addr = self.generic_call(callid, callsite.args, error);

        // slow path
        // r15: receiver's ClassId
        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        slow_path:
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, (callid.get()); // CallSiteId
            movq rax, (runtime::find_method);
            call rax;
        }
        self.handle_error(&error);
        monoasm! { &mut self.jit,
            // FuncId was returned to rax.
            movl [r13 + (BC_OFFSET_CACHED_FUNCID)], rax;

            movl rax, [rip + global_class_version];
            movl [r13 + (BC_OFFSET_CACHED_VERSION)], rax;
            movl [r13 + (BC_OFFSET_CACHED_CLASS)], r15;
            jmp resolved;
        }
        self.jit.select_page(0);

        return_addr
    }*/

    ///
    /// The guard in front of a `recv.call(..)` compiled as a yield
    /// (`AsmInst::Yield` with `proc`): the value in *slot* is a Proc with
    /// a block body of its own, over an outer frame. Anything else leaves
    /// through *deopt* — a `Symbol#to_proc` Proc above all, which calls
    /// the named method and is left to the native `Proc#call`:
    /// `__callee__` and its relatives in that method read the Symbol off
    /// that method's frame.
    ///
    /// ### destroy
    /// - rdi
    ///
    pub(crate) fn guard_block_proc(&mut self, slot: SlotId, deopt: &DestLabel) {
        monoasm! { &mut self.jit,
            movq rdi, [r14 - (conv(slot))];
            testq rdi, 0b111;
            jnz  deopt;
            cmpb [rdi + (RVALUE_OFFSET_TY)], (ObjTy::PROC.get());
            jne  deopt;
            cmpl [rdi + (PROC_FUNCID_OFFSET)], (SYMBOL_TO_PROC_BODY_FUNCID.get());
            jeq  deopt;
            cmpq [rdi + (PROC_OUTER_OFFSET)], 0;
            jeq  deopt;
        }
    }

    ///
    /// Set up a callee block frame for yield.
    ///
    /// *proc* is the slot of the Proc to call, for a `recv.call(..)`
    /// compiled as a yield (`proc_call_inline`); `None` is a `yield` to
    /// the frame's block.
    ///
    /// ### out
    /// - rax: return value
    ///
    /// ### destroy
    /// - caller save registers
    /// - r15
    ///
    pub(super) fn gen_yield(
        &mut self,
        callid: CallSiteId,
        simple: Option<(SlotId, usize)>,
        proc: Option<SlotId>,
        splat: Option<SlotId>,
        error: &DestLabel,
    ) -> CodePtr {
        let symbol = self.jit.label();
        let done = self.jit.label();
        let slow = self.jit.label();
        let resolved = self.jit.label();
        // rax <- outer, rdx <- FuncId at `resolved`.
        //
        // A Proc carries its outer frame (always a heap frame, so never
        // an invalidated one) and FuncId, so it is resolved here: the
        // receiver of a `call`, or the block of a method body, which
        // sits in the frame itself. The block literal of a caller (a
        // proxy) and a `yield` written inside a block go through the
        // shared `yield_block` / `yield_proxy`, still without leaving
        // machine code. `get_yield_data` is left with a Symbol, an
        // object to convert, a literal in another fiber, and the errors.
        //
        // `yield x` to a bare `&:sym`: `x.sym`, with no call site to read.
        let symbol1 = match simple {
            Some((args, 1)) if proc.is_none() => Some((args, self.jit.label())),
            _ => None,
        };
        if let Some(proc) = proc {
            // A Proc with a body of its own and an outer frame:
            // `guard_block_proc` has just said so.
            monoasm! { &mut self.jit,
                movq rax, [r14 - (conv(proc))];
                movl rdx, [rax + (PROC_FUNCID_OFFSET)];
                movq rax, [rax + (PROC_OUTER_OFFSET)];
            }
        } else {
            let in_block = self.jit.label();
            let proxy = self.jit.label();
            let yield_block = self.yield_block.clone();
            let yield_proxy = self.yield_proxy.clone();
            monoasm! { &mut self.jit,
                movq rax, [r14 - (LFP_OUTER)];
                testq rax, rax;
                jnz  in_block;
                movq rax, [r14 - (LFP_BLOCK)];
            }
            if let Some((_, symbol1)) = &symbol1 {
                monoasm! { &mut self.jit,
                    movzxb rdx, [r14 - (LFP_BLOCK)];
                    cmpq rdx, (TAG_SYMBOL);
                    jeq  symbol1;
                }
            }
            monoasm! { &mut self.jit,
                testq rax, 0b1;
                jnz  proxy;
                testq rax, rax;
                jz   slow;
                testq rax, 0b111;
                jnz  slow;
            }
            self.jit.select_page(1);
            monoasm! { &mut self.jit,
            in_block:
                call yield_block;
                testq rax, rax;
                jnz  resolved;
                jmp  slow;
            proxy:
                movq rdi, r14;
                call yield_proxy;
                testq rax, rax;
                jnz  resolved;
                jmp  slow;
            }
            self.jit.select_page(0);
            monoasm! { &mut self.jit,
                cmpb [rax + (RVALUE_OFFSET_TY)], (ObjTy::PROC.get());
                jne  slow;
                movl rdx, [rax + (PROC_FUNCID_OFFSET)];
                movq rax, [rax + (PROC_OUTER_OFFSET)];
                testq rax, rax;
                jz   slow;
                // A `Symbol#to_proc` Proc: the named method is called
                // from this frame, rax being the symbol's frame.
                cmpl rdx, (SYMBOL_TO_PROC_BODY_FUNCID.get());
                jeq  symbol;
            }
        }
        self.jit.bind_label(resolved.clone());
        self.jit.select_page(1);
        if proc.is_none() {
            self.jit.bind_label(slow);
            self.get_proc_data();
            self.handle_error(&error);
            monoasm! { &mut self.jit,
                jmp  resolved;
            }
        }
        if let Some((args, symbol1)) = symbol1 {
            // `yield x` to `&:sym`: `x.sym`.
            monoasm! { &mut self.jit,
            symbol1:
                movq rcx, rax;
                movq rdx, [r14 - (conv(args))];
                movq rdi, rbx;
                movq rsi, r12;
                movl r8, (callid.get());
                // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
                movq rax, [rbx + (EXECUTOR_CFP)];
                movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
                movq rax, (runtime::yield_symbol_proc1);
                call rax;
                movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
                jmp  done;
            }
        }
        self.jit.select_page(0);
        // rax <- outer, rdx <- FuncId
        // `&:sym` answers no FuncId, the symbol's frame in rax: the named
        // method is called straight from this frame, with no block frame
        // between (`yield_symbol_proc`).
        monoasm! { &mut self.jit,
            testq rdx, rdx;
            jeq  symbol;
            movq rdi, rax;
        }
        // rdi <- outer, rdx <- FuncId
        self.get_func_data();
        // rdi <- outer, r15 <- &FuncData

        monoasm! { &mut self.jit,
            movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], rdi;
            movq rax, [r15 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rax;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
            movq rax, [rdi - (LFP_SELF)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
        };

        match simple {
            // A block taking exactly the values yielded, and nothing else
            // (no optional, rest, keyword or block parameter): they are
            // copied into its frame here. A block of that kind handed
            // another count of values is bound in machine code too:
            // nothing at all for one without a parameter (`n.times do ..
            // end`, which is yielded a value it has no name for), and
            // otherwise by the stub the interpreter's `yield` binds it
            // with (`vm_bind_args`: the excess dropped, `nil` for the
            // parameters left over). What is left for the helper is what
            // a block does beyond that: the auto-splat of a single Array
            // (a lone value for several parameters), optional, rest and
            // keyword parameters, and the arity error of a lambda.
            Some((args, pos_num)) if pos_num <= 8 => {
                let helper = self.jit.label();
                let other = self.jit.label();
                let stub = self.jit.label();
                let cont = self.jit.label();
                let bind = self.vm_bind_args.clone();
                monoasm! { &mut self.jit,
                    movzxb rax, [r15 + ((FUNCDATA_META + META_KIND) as i32)];
                    testq rax, 0b1_0000;
                    jz   helper;
                    movzxw rax, [r15 + (FUNCDATA_MIN)];
                    cmpw rax, (pos_num);
                    jne  other;
                }
                for i in 0..pos_num {
                    monoasm! { &mut self.jit,
                        movq rax, [r14 - (conv(args + i))];
                        movq [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + 8 * i as i32)], rax;
                    }
                }
                self.jit.bind_label(cont.clone());
                self.jit.select_page(1);
                // rax: the callee's required parameters, another count
                // than the values; the flags are still the comparison's.
                self.jit.bind_label(other);
                if pos_num == 1 {
                    // A lone value for several parameters may be an
                    // Array to spread.
                    monoasm! { &mut self.jit,
                        ja   helper;
                    }
                }
                monoasm! { &mut self.jit,
                    // A block (bit 2 of the kind byte) without a
                    // parameter: nothing to bind.
                    testq rax, rax;
                    jnz  stub;
                    testb [r15 + ((FUNCDATA_META + META_KIND) as i32)], 0b100;
                    jnz  cont;
                stub:
                    // rax: the callee's kind byte, r9: the number of
                    // values, rdx: the address of the first one.
                    movzxb rax, [r15 + ((FUNCDATA_META + META_KIND) as i32)];
                    movq r9, (pos_num);
                    lea  rdx, [r14 - (conv(args))];
                    call bind;
                    jeq  cont;
                helper:
                    movl r8, (callid.get()); // CallSiteId
                }
                self.generic_handle_arguments(runtime::jit_handle_arguments_no_block_for_yield);
                self.handle_error(error);
                monoasm! { &mut self.jit,
                    jmp  cont;
                }
                self.jit.select_page(0);
            }
            // `yield(*vs)` to a block taking exactly `vs.size` values
            // and nothing else: copied from the Array's buffer. One
            // parameter or several, such a block spreads nothing (a lone
            // value goes to a lone parameter). An Array that ends with a
            // `ruby2_keywords` Hash, any other length, any other block:
            // the helper.
            None if let Some(arg) = splat => {
                let generic = self.jit.label();
                let cont = self.jit.label();
                let copy = self.jit.label();
                let copy_loop = self.jit.label();
                monoasm! { &mut self.jit,
                    movzxb rax, [r15 + ((FUNCDATA_META + META_KIND) as i32)];
                    testq rax, 0b1_0000;
                    jz   generic;
                    movq rsi, [r14 - (conv(arg))];
                    testq rsi, 0b111;
                    jnz  generic;
                    cmpb [rsi + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
                    jne  generic;
                    movq rax, [rsi + (RVALUE_OFFSET_ARY_CAPA)];
                    lea  rcx, [rsi + (RVALUE_OFFSET_INLINE)];
                    cmpq rax, (ARRAY_INLINE_CAPA);
                    cmovgtq rax, [rsi + (RVALUE_OFFSET_HEAP_LEN)];
                    cmovgtq rcx, [rsi + (RVALUE_OFFSET_HEAP_PTR)];
                    movzxw rsi, [r15 + (FUNCDATA_MIN)];
                    cmpq rax, rsi;
                    jne  generic;
                    testq rax, rax;
                    jz   cont;
                    movq rsi, [rcx + rax * 8 - 8];
                    testq rsi, 0b111;
                    jnz  copy;
                    cmpb [rsi + (RVALUE_OFFSET_TY)], (ObjTy::HASH.get());
                    jne  copy;
                    testb [rsi + ((RVALUE_OFFSET_TY + 1) as i32)], (HASH_R2K_BIT as i32);
                    jnz  generic;
                copy:
                    lea  rdx, [rsp - (RSP_LOCAL_FRAME + LFP_ARG0)];
                copy_loop:
                    movq rsi, [rcx];
                    movq [rdx], rsi;
                    addq rcx, 8;
                    subq rdx, 8;
                    subq rax, 1;
                    jnz  copy_loop;
                }
                self.jit.bind_label(cont.clone());
                self.jit.select_page(1);
                self.jit.bind_label(generic);
                monoasm! { &mut self.jit,
                    movl r8, (callid.get()); // CallSiteId
                }
                self.generic_handle_arguments(runtime::jit_handle_arguments_no_block);
                self.handle_error(error);
                monoasm! { &mut self.jit,
                    jmp  cont;
                }
                self.jit.select_page(0);
            }
            _ => {
                monoasm! { &mut self.jit,
                    movl r8, (callid.get()); // CallSiteId
                }
                self.generic_handle_arguments(if simple.is_some() {
                    runtime::jit_handle_arguments_no_block_for_yield
                } else {
                    runtime::jit_handle_arguments_no_block
                });
                self.handle_error(error);
            }
        }
        let return_addr = self.call_funcdata();
        monoasm! { &mut self.jit,
        done:
        }

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        symbol:
            movq r8, rax;                   // outer: the symbol's frame
        }
        self.lfp_into(GP::Rcx);
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, (callid.get());
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::yield_symbol_proc);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
            jmp  done;
        }
        self.jit.select_page(0);
        return_addr
    }

    ///
    /// Lower `YieldArrayExpand`: block-style binding of the yielded value in
    /// `rdi`, or of the arguments before a `*splat` and its operand in `rdi`.
    ///
    /// When the value is an Array by ty — exactly the test the runtime's
    /// `check_single_arg_expand` applies, so Array subclasses take the same
    /// path — its elements fill the callee's parameter slots directly
    /// (`SpreadFill`): nil or unset past the end, extras dropped or made
    /// the rest Array. The element loads are
    /// branchy rather than `cmov`ed because a `cmov` memory operand always
    /// reads, and an empty heap array's data pointer is dangling.
    ///
    /// A value that is not an Array is the first parameter, the others nil,
    /// when its class never converts with `to_ary`: `yield_arg_is_scalar`
    /// answers that from a memo, and with the flag of `YieldFill::lone` (the compiler proved
    /// it of the six immediate classes, under the unit's class-version
    /// guard) an immediate is not even asked about. The value is stored
    /// into the first parameter before the question, so nothing has to
    /// survive the call.
    ///
    /// Anything else branches to the same `jit_generic_set_arguments` call
    /// the generic arm uses (its `#to_ary` coercion can run arbitrary Ruby),
    /// so `rax` carries that helper's error signal; the fast paths report a
    /// constant non-error for the shared `HandleError` that follows.
    ///
    /// ### destroy
    /// - rax, rcx, rdx (+ caller-save where something is called)
    pub(in crate::codegen::jitgen) fn gen_yield_array_expand(
        &mut self,
        callid: CallSiteId,
        fid: FuncId,
        fill: &YieldFrameFill,
        offset: usize,
    ) {
        let slow = self.jit.label();
        let done = self.jit.label();
        let ask = self.jit.label();
        let scalar = self.jit.label();
        let spread = self.jit.label();
        let slot = |i: usize| RSP_LOCAL_FRAME + LFP_ARG0 + (8 * i) as i32;
        let lead = fill.fill.lead();
        let imm_scalar = fill.fill.lone == Some(true);
        // Where an immediate goes: straight to the scalar fill, or to the
        // question like any other value that is not an Array.
        let packed = if imm_scalar {
            self.jit.label()
        } else {
            ask.clone()
        };
        // Where an Array goes whose elements bind one for one.
        let elements = if fill.spread.is_some() {
            spread.clone()
        } else {
            slow.clone()
        };
        if fill.fill.splat.is_some() {
            // The arguments before the splat, as far as there are
            // parameters for them (they go to no rest: `yield_frame_fill`).
            let reqopt = fill.spread.map_or(0, |to| to.reqopt);
            for i in 0..lead.min(reqopt) {
                monoasm! { &mut self.jit,
                    movq rax, [rbp - (jrbp_local(fill.args + i))];
                    movq [rsp - (slot(i))], rax;
                }
            }
            // rdi: the operand of `*splat`. Not an Array: the runtime.
            let plain = self.jit.label();
            let empty = if fill.fill.lone_lead() {
                self.jit.label()
            } else {
                elements.clone()
            };
            monoasm! { &mut self.jit,
                testq rdi, (0b111);
                jne  slow;
                cmpb [rdi + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
                jne  slow;
                movq rax, [rdi + (RVALUE_OFFSET_ARY_CAPA)];
                lea  rcx, [rdi + (RVALUE_OFFSET_INLINE)];
                cmpq rax, (ARRAY_INLINE_CAPA);
                cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
                cmovgtq rcx, [rdi + (RVALUE_OFFSET_HEAP_PTR)];
                testq rax, rax;
                jz   empty;
                // A last element that is a `ruby2_keywords` Hash is
                // keywords in flight: the runtime decides what it becomes.
                movq rdx, [rcx + rax * 8 - 8];
                testq rdx, (0b111);
                jne  plain;
                cmpb [rdx + (RVALUE_OFFSET_TY)], (ObjTy::HASH.get());
                jne  plain;
                testb [rdx + ((RVALUE_OFFSET_TY + 1) as i32)], (HASH_R2K_BIT as i32);
                jnz  slow;
            plain:
            }
            if fill.fill.lone_lead() {
                // Nothing in the splat: `x` is a lone argument.
                monoasm! { &mut self.jit,
                    jmp  elements;
                empty:
                    movq rdi, [rbp - (jrbp_local(fill.args))];
                }
            } else if fill.fill.lone.is_some() {
                // One element stands for itself.
                monoasm! { &mut self.jit,
                    cmpq rax, 1;
                    jne  elements;
                    movq rdi, [rcx];
                }
            } else {
                monoasm! { &mut self.jit,
                    jmp  elements;
                }
            }
        }
        if fill.fill.lone.is_some() {
            // An Array before an empty splat: rare, and its elements would
            // go to other parameters than those of the splat.
            let array = if lead == 0 { elements } else { slow.clone() };
            monoasm! { &mut self.jit,
                testq rdi, (0b111);
                jne  packed;
                cmpb [rdi + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
                jne  ask;
                // len -> rax, data ptr -> rcx (inline vs heap storage select)
                movq rax, [rdi + (RVALUE_OFFSET_ARY_CAPA)];
                lea  rcx, [rdi + (RVALUE_OFFSET_INLINE)];
                cmpq rax, (ARRAY_INLINE_CAPA);
                cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
                cmovgtq rcx, [rdi + (RVALUE_OFFSET_HEAP_PTR)];
                jmp  array;
            }
            if imm_scalar {
                monoasm! { &mut self.jit,
                packed:
                    movq [rsp - (slot(fill.value))], rdi;
                    jmp  scalar;
                }
            }
            monoasm! { &mut self.jit,
            ask:
                movq [rsp - (slot(fill.value))], rdi;
                movq rsi, rdi;
                movq rdi, r12;
                subq rsp, (offset);
                movq rax, (crate::runtime::yield_arg_is_scalar);
                call rax;
                addq rsp, (offset);
                testq rax, rax;
                jz   slow;
            scalar:
            }
            for i in &fill.nil {
                monoasm! { &mut self.jit,
                    movq [rsp - (slot(*i))], (NIL_VALUE);
                }
            }
            for i in &fill.unset {
                monoasm! { &mut self.jit,
                    movq [rsp - (slot(*i))], 0;
                }
            }
            if let Some(rest) = fill.rest {
                // An empty Array, with the stack pointer below the frame
                // being built in case the allocation goes to the runtime.
                monoasm! { &mut self.jit,
                    subq rsp, (offset);
                }
                self.emit_create_array(SlotId(0), 0);
                monoasm! { &mut self.jit,
                    addq rsp, (offset);
                    movq [rsp - (slot(rest))], rax;
                }
            }
            monoasm! { &mut self.jit,
                movq rax, (NIL_VALUE);
                jmp  done;
            }
        }
        if let Some(to) = fill.spread {
            self.jit.bind_label(spread);
            self.bind_block_elements(to, lead, offset);
            monoasm! { &mut self.jit,
                movq rax, (NIL_VALUE);
                jmp  done;
            }
        }
        monoasm! { &mut self.jit,
        slow:
        }
        self.jit_set_arguments(callid, fid, offset);
        self.jit.bind_label(done);
    }

    ///
    /// Bind the elements of an Array to the parameters of a block from the
    /// *lead*th on, in the frame under construction (`SpreadFill`).
    ///
    /// ### in
    /// - rax: the Array's length
    /// - rcx: its first element
    ///
    /// ### destroy
    /// - rax, rcx, rdx (+ caller-save for an explicit rest)
    fn bind_block_elements(&mut self, to: SpreadFill, lead: usize, offset: usize) {
        let slot = |i: usize| RSP_LOCAL_FRAME + LFP_ARG0 + (8 * i) as i32;
        let fixed = to.reqopt.saturating_sub(lead);
        // Branchy rather than `cmov`ed: a `cmov` memory operand always
        // reads, and an empty heap array's data pointer is dangling.
        for i in 0..fixed {
            let short = self.jit.label();
            let store = self.jit.label();
            let missing = if lead + i < to.req { NIL_VALUE } else { 0 };
            monoasm! { &mut self.jit,
                cmpq rax, (i as i32);
                jle  short;
                movq rdx, [rcx + ((8 * i) as i32)];
                jmp  store;
            short:
                movq rdx, (missing);
            store:
                movq [rsp - (slot(lead + i))], rdx;
            }
        }
        match to.rest {
            None => {}
            Some((pos, false)) => monoasm! { &mut self.jit,
                movq [rsp - (slot(pos))], (NIL_VALUE);
            },
            Some((pos, true)) => {
                // The surplus. Its elements stay reachable through the
                // operand while the Array is built, with the stack
                // pointer below the frame being built.
                let empty = self.jit.label();
                let built = self.jit.label();
                monoasm! { &mut self.jit,
                    subq rsp, (offset);
                    subq rax, (fixed as i32);
                    jle  empty;
                    lea  rdi, [rcx + ((8 * fixed) as i32)];
                    movq rsi, rax;
                    movq rax, (runtime::splat_rest_array);
                    call rax;
                    jmp  built;
                empty:
                }
                self.emit_create_array(SlotId(0), 0);
                monoasm! { &mut self.jit,
                built:
                    addq rsp, (offset);
                    movq [rsp - (slot(pos))], rax;
                }
            }
        }
    }

    ///
    /// Lower `YieldExpandWindow`: what [`Self::gen_yield_array_expand`]
    /// does for a block frame under construction, for the window of a
    /// block that runs frameless. The parameters are slots of this frame
    /// (*dst* and the `len - 1` below it), and there is no frame to hand
    /// to the runtime: whatever the in-line cases do not cover leaves
    /// through *deopt* with nothing of the yield done.
    ///
    /// The value is stored into the first parameter before the question
    /// (`yield_arg_is_scalar`), so nothing has to survive that call but
    /// the FP pool (*using_fpr*), which the exit's write-back reads.
    ///
    /// ### in
    /// - rdi: the value, or the operand of `*splat`
    /// - rsi: the argument before the splat (`YieldFill::lone_lead`)
    ///
    /// ### destroy
    /// - rax, rcx, rdx, rdi, rsi (+ caller-save where the value is asked about)
    pub(in crate::codegen::jitgen) fn gen_yield_expand_window(
        &mut self,
        dst: SlotId,
        len: usize,
        fill: YieldFill,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
    ) {
        // Whether the site has a `*splat`, and whether a lone value is
        // taken apart, with or without asking about an immediate.
        let YieldFill { splat, lone } = fill;
        let lead = fill.lead();
        let done = self.jit.label();
        let spread = self.jit.label();
        // `dst` descends: parameter `i` sits `i * 8` below `&dst`.
        let slot = |i: usize| jrbp_local(dst) + (8 * i) as i32;
        let ask = self.jit.label();
        let scalar = self.jit.label();
        let packed = match lone {
            Some(true) => self.jit.label(),
            _ => ask.clone(),
        };
        if splat.is_some() {
            let plain = self.jit.label();
            let empty = if fill.lone_lead() {
                self.jit.label()
            } else {
                spread.clone()
            };
            monoasm! { &mut self.jit,
                testq rdi, (0b111);
                jne  deopt;
                cmpb [rdi + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
                jne  deopt;
                movq rax, [rdi + (RVALUE_OFFSET_ARY_CAPA)];
                lea  rcx, [rdi + (RVALUE_OFFSET_INLINE)];
                cmpq rax, (ARRAY_INLINE_CAPA);
                cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
                cmovgtq rcx, [rdi + (RVALUE_OFFSET_HEAP_PTR)];
                testq rax, rax;
                jz   empty;
                // A last element that is a `ruby2_keywords` Hash is
                // keywords in flight: the runtime decides what it becomes.
                movq rdx, [rcx + rax * 8 - 8];
                testq rdx, (0b111);
                jne  plain;
                cmpb [rdx + (RVALUE_OFFSET_TY)], (ObjTy::HASH.get());
                jne  plain;
                testb [rdx + ((RVALUE_OFFSET_TY + 1) as i32)], (HASH_R2K_BIT as i32);
                jnz  deopt;
            plain:
            }
            if fill.lone_lead() {
                monoasm! { &mut self.jit,
                    movq [rbp - (slot(0))], rsi;
                    jmp  spread;
                empty:
                    // Nothing in the splat: `x` is a lone argument. An
                    // Array is rare here, and its elements would go to
                    // other parameters than those of the splat.
                    movq rdi, rsi;
                    testq rdi, (0b111);
                    jne  packed;
                    cmpb [rdi + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
                    jne  ask;
                    jmp  deopt;
                }
            } else if lone.is_some() {
                monoasm! { &mut self.jit,
                    cmpq rax, 1;
                    jne  spread;
                    // One element stands for itself.
                    movq rdi, [rcx];
                }
            }
        }
        if lone.is_some() && !fill.lone_lead() {
            monoasm! { &mut self.jit,
                testq rdi, (0b111);
                jne  packed;
                cmpb [rdi + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
                jne  ask;
                // len -> rax, data ptr -> rcx (inline vs heap storage select)
                movq rax, [rdi + (RVALUE_OFFSET_ARY_CAPA)];
                lea  rcx, [rdi + (RVALUE_OFFSET_INLINE)];
                cmpq rax, (ARRAY_INLINE_CAPA);
                cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
                cmovgtq rcx, [rdi + (RVALUE_OFFSET_HEAP_PTR)];
            }
        }
        self.jit.bind_label(spread);
        // Branchy rather than `cmov`ed, as in `gen_yield_array_expand`: an
        // empty heap array's data pointer is dangling.
        for i in 0..len.saturating_sub(lead) {
            let fill_nil = self.jit.label();
            let store = self.jit.label();
            monoasm! { &mut self.jit,
                cmpq rax, (i as i32);
                jle  fill_nil;
                movq rdx, [rcx + ((8 * i) as i32)];
                jmp  store;
            fill_nil:
                movq rdx, (NIL_VALUE);
            store:
                movq [rbp - (slot(lead + i))], rdx;
            }
        }
        let Some(imm_scalar) = lone else {
            // The elements one for one: nothing else to tell apart.
            self.jit.bind_label(done);
            return;
        };
        monoasm! { &mut self.jit,
            jmp  done;
        }
        if imm_scalar {
            monoasm! { &mut self.jit,
            packed:
                movq [rbp - (slot(0))], rdi;
                jmp  scalar;
            }
        }
        monoasm! { &mut self.jit,
        ask:
            movq [rbp - (slot(0))], rdi;
            movq rsi, rdi;
            movq rdi, r12;
        }
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rax, (crate::runtime::yield_arg_is_scalar);
            call rax;
        }
        self.fpr_restore(using_fpr);
        monoasm! { &mut self.jit,
            testq rax, rax;
            jz   deopt;
        scalar:
        }
        for i in 1..len {
            monoasm! { &mut self.jit,
                movq [rbp - (slot(i))], (NIL_VALUE);
            }
        }
        self.jit.bind_label(done);
    }

    /// Set up a callee method frame for send.
    ///
    /// ### destroy
    /// - rax
    ///
    pub(super) fn setup_method_frame(
        &mut self,
        meta: Meta,
        outer_lfp: Option<Lfp>,
        block_fid: Option<FuncId>,
        block_arg: Option<SlotId>,
    ) {
        if let Some(outer_lfp) = outer_lfp {
            monoasm! { &mut self.jit,
                movq rax, (outer_lfp.as_ptr());
                movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], rax;
            }
        } else {
            monoasm! { &mut self.jit,
                movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], 0;
            }
        }
        monoasm! { &mut self.jit,
            movq rax, (meta.get());
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rax;
            // SVAR slot — zero-fill so the GC mark walker never
            // dereferences uninitialised stack memory. Lazy `$~`
            // allocation rewrites SVAR on first MatchData.
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
        }
        self.set_block(block_fid, block_arg);
        monoasm! { &mut self.jit,
        }
    }

    ///
    /// Set up a callee block frame for yield.
    ///
    /// ### destroy
    /// - rax, rdi
    ///
    pub(in crate::codegen::jitgen) fn setup_yield_frame(&mut self, meta: Meta, outer: usize) {
        let outer = outer - 1;
        monoasm! { &mut self.jit,
            movq rdi, [rbx + (EXECUTOR_CFP)];
        }
        for _ in 0..outer {
            monoasm! { &mut self.jit,
                movq rdi, [rdi];
            }
        }
        monoasm! { &mut self.jit,
            movq rdi, [rdi - (CFP_LFP)];
            // rdi <- outer LFP
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rsp - (RSP_CFP)], rax;
            // set lfp
            lea   rax, [rsp + (24 - RSP_LOCAL_FRAME)];
            movq [rsp - (RSP_CFP + CFP_LFP)], rax;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], rdi;
            movq  rax, (meta.get());
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rax;
            // Yield builds a block frame — SVAR is unused by
            // block-style callees (they resolve via outer chain),
            // but zero it so the GC mark walker stays sound.
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
            movq rax, [rdi - (LFP_SELF)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
        };
    }

    /// `YieldOuterLfp`: rax <- the LFP of the frame `outer` control-frame
    /// hops up (the home of the block a frameless `yield` runs), rdi <- its
    /// `self`. The same walk `setup_yield_frame` makes, with the result left
    /// in registers for the yield site to store into the block's window
    /// (`AbstractState::fill_yield_window`).
    pub(in crate::codegen::jitgen) fn yield_outer_lfp(&mut self, outer: usize) {
        monoasm! { &mut self.jit,
            movq rax, [rbx + (EXECUTOR_CFP)];
        }
        for _ in 0..outer {
            monoasm! { &mut self.jit,
                movq rax, [rax];
            }
        }
        monoasm! { &mut self.jit,
            movq rax, [rax - (CFP_LFP)];
            movq rdi, [rax - (LFP_SELF)];
        }
    }

    /// `YieldWindowLfp`: rax <- the LFP of the frame being emitted, *up*
    /// bytes up (the home of the block a frameless `yield` runs, when it
    /// is a frame of this native frame's frameless chain), rdi <- its
    /// `self`.
    pub(in crate::codegen::jitgen) fn yield_window_lfp(&mut self, up: i32) {
        let disp = fdisp() - up;
        debug_assert!(disp >= 0);
        monoasm! { &mut self.jit,
            lea rax, [r14 - (disp)];
            movq rdi, [rax - (LFP_SELF)];
        }
    }

    /// The call itself: enter the callee and record the return address under
    /// `evict`, so the following `ChainExit` can register this site for chain
    /// deopt. Store/frame-dependent target info is pre-resolved
    /// by the dispatcher (codeptr / is_iseq / pcs / JIT entry), so this is
    /// store-free.
    ///
    /// Returns the address of the `call` (a 5-byte `call rel32`) when an
    /// iseq callee was entered through its wrapper, so that the caller can
    /// have it repatched to a body compiled later (`late_direct`).
    pub(in crate::codegen::jitgen) fn emit_call(
        &mut self,
        codeptr: CodePtr,
        is_iseq: bool,
        callee_pc: Option<BytecodePtrBase>,
        call_site_bc_ptr: BytecodePtr,
        jit_entry: Option<DestLabel>,
        // aarch64 guard-free dispatch slot; x86 dispatches via `jit_entry`.
        _jit_slot: Option<u64>,
        evict: AsmEvict,
    ) -> Option<CodePtr> {
        self.set_lfp();
        self.push_frame();

        let mut wrapper_call = None;
        if is_iseq {
            match jit_entry {
                Some(dest) => {
                    monoasm! { &mut self.jit,
                        call dest;  // CALL_SITE
                    }
                }
                None => {
                    // set pc.
                    monoasm! { &mut self.jit,
                        movq r13, (callee_pc.unwrap().as_ptr());
                    }
                    wrapper_call = Some(self.jit.get_current_address());
                    self.call_codeptr(codeptr);
                }
            };
        } else {
            // builtin: always set rcx to call site bc ptr
            let call_site_ptr_val = call_site_bc_ptr.as_ptr() as u64;
            monoasm! { &mut self.jit,
                movq rcx, (call_site_ptr_val);
            }
            self.call_codeptr(codeptr)
        }
        let return_addr = self.jit.get_current_address();

        self.pop_frame();
        self.set_deopt_with_return_addr(return_addr, evict);
        wrapper_call
    }

    pub(in crate::codegen::jitgen) fn do_specialized_call(&mut self, entry: DestLabel) -> CodePtr {
        self.set_lfp();
        self.push_frame();

        monoasm! { &mut self.jit,
            call entry;    // CALL_SITE
        }
        let return_addr = self.jit.get_current_address();

        self.pop_frame();
        return_addr
    }

    ///
    /// Set block.
    ///
    /// ### destroy
    /// - rax
    ///
    fn set_block(&mut self, block_fid: Option<FuncId>, block_arg: Option<SlotId>) {
        if let Some(func_id) = block_fid {
            let bh = BlockHandler::from_caller(func_id);
            monoasm!( &mut self.jit,
                movq rax, (bh.id());
                movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], rax;
            );
        } else if let Some(block) = block_arg {
            monoasm!( &mut self.jit,
                movq rax, [rbp - (jrbp_local(block))];
                movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], rax;
            );
        } else {
            monoasm!( &mut self.jit,
                movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
            );
        }
    }

    fn call_codeptr(&mut self, codeptr: CodePtr) {
        let src_point = self.jit.get_current_address();
        monoasm! { &mut self.jit,
            call (codeptr - src_point - 5); // CALL_SITE
        }
    }
}

const CACHE_SIZE: usize = 4;
const CACHE_METHOD: usize = std::mem::offset_of!(CacheEntry, method);
const CACHE_FID: usize = std::mem::offset_of!(CacheEntry, fid);
const CACHE_COUNTER: usize = std::mem::offset_of!(CacheEntry, counter);

#[repr(C)]
struct CacheEntry {
    method: Option<IdentId>,
    fid: Option<FuncId>,
    counter: usize,
}

impl std::fmt::Debug for CacheEntry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some(method) = self.method {
            write!(
                f,
                "method: {:?}, fid: {:?}, counter: {}",
                method, self.fid, self.counter
            )
        } else {
            write!(f, "method: None")
        }
    }
}

#[repr(C)]
#[derive(Debug)]
struct Cache([CacheEntry; CACHE_SIZE]);

extern "C" fn no_method_name(vm: &mut Executor) -> Option<Value> {
    let err = MonorubyErr::argumenterr("no method name given");
    vm.set_error(err);
    None
}

/// The arity error of an inlined `send` / `Method#call` whose callee
/// `callee` is a simple iseq: raised from the callee's frame, as CRuby
/// raises it, so the backtrace starts at the callee's `def` line.
extern "C" fn wrong_number_of_arg(
    vm: &mut Executor,
    globals: &Globals,
    expected: usize,
    given: usize,
    callee: FuncId,
) -> Option<Value> {
    let mut err = MonorubyErr::wrong_number_of_arg(expected, given);
    err.push_callee_trace(&globals.store, callee);
    vm.set_error(err);
    None
}

extern "C" fn find(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    func_name: IdentId,
) -> Option<FuncId> {
    // The inlined `send` has no frame of its own: the frame running is
    // the one that wrote it, whose refinements `send` honours. Not
    // `find_method_at_site`: `send(:new)` is `Class#new` the method, not
    // the `new` of a call site (`Store::site_target`).
    let set = vm.site_refinements(globals);
    vm.find_method_in(globals, recv, func_name, true, set)
        .map_err(|err| vm.set_error(err))
        .ok()
}

impl Codegen {
    pub(crate) fn object_send_inline(
        &mut self,
        callid: CallSiteId,
        store: &Store,
        using_fpr: UsingFpr,
        error: &DestLabel,
        no_splat: bool,
        call_site_pc: u64,
        evict: AsmEvict,
        recv_class: Option<ClassId>,
    ) {
        let CallSiteInfo {
            recv,
            args,
            pos_num,
            block_fid,
            block_arg,
            ..
        } = store[callid];
        let cache = self.jit.data(std::mem::size_of::<Cache>());
        // Where an unresolvable name goes: `send` to a method that does
        // not exist is `method_missing`, not an error, and this inline
        // path cannot express that call — see `object_send_missing`.
        let missing = self.jit.label();
        let done = self.jit.label();

        self.check_version_with_cache(&cache, recv, recv_class);

        // Cont mode: the callee's frame gets the call-site pc (#1505).
        self.fpr_save_with_cont(using_fpr, true);
        self.emit_cont_frame_pc(call_site_pc, None);
        if no_splat {
            // The generator (`builtins::object_send`) declines a site with
            // no argument to take the name from.
            assert!(pos_num >= 1);
            monoasm! { &mut self.jit,
                movq rcx, [rbp - (jrbp_local(args))];
            }
            self.object_send_inner(recv, callid, cache, &missing, &error);
        } else {
            self.object_send_splat_arg0(args, &error);
            self.object_send_inner(recv, callid, cache, &missing, &error);
        }
        self.handle_error(&error);
        monoasm! { &mut self.jit,
            // FuncId was returned to rax.
            movl rdx, rax;
        }
        self.get_func_data();
        // r15 <- &FuncData

        monoasm! { &mut self.jit,
            movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], 0;
            movq rax, [r15 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rax;
            // Zero SVAR — method-introducing frame's lazy `$~`
            // container is allocated on first MatchData write.
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
        };
        self.set_block(block_fid, block_arg);
        monoasm!( &mut self.jit,
            movq rax, [rbp - (jrbp_local(recv))];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
        );

        if no_splat {
            self.object_send_handle_arguments(args, pos_num, callid, &error);
        } else {
            self.object_send_handle_splat(args, callid, error);
        }
        // `call_funcdata` hands a with-pc builtin `r13 - 16` as the call
        // site's bytecode pointer.
        monoasm! { &mut self.jit,
            movq r13, (call_site_pc + 16);
        }
        let return_addr = self.call_funcdata();
        // Registered for chain deopt by the generator's `ChainExit`
        // (`AbstractState::inline_call_epilogue`).
        self.set_deopt_with_return_addr(return_addr, evict);
        monoasm! { &mut self.jit,
        done:
        }
        self.fpr_restore_with_cont(using_fpr, true);
        self.handle_error(&error);

        // The name resolved to nothing: hand the whole call to the
        // general dispatch, which falls back to `method_missing`. Cold,
        // so it lives on page 1 and rejoins at `done` with the result in
        // rax — the same place the inlined call leaves it.
        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        missing:
            // rcx already holds the resolved IdentId — the name the
            // helper would otherwise have to read and convert again.
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, (callid.get());
            movq r8, r14;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::object_send_missing);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
            jmp  done;
        }
        self.jit.select_page(0);
    }

    ///
    /// Inlined `Method#call` / `Method#[]` / `Method#===`.
    ///
    /// The receiver's class was proved `Method` by the call site's own
    /// guard, and a `Method` already holds a resolved `FuncId` and the
    /// receiver it is bound to. So unlike `send` there is no name to
    /// resolve and no cache to keep: read both fields, build the callee
    /// frame and call it. That replaces the builtin's rest-`Array`
    /// allocation and its re-entry through `invoke_func_inner`.
    ///
    /// A `method_missing` proxy Method is the one shape this cannot
    /// express (it has to prepend the target name), so it leaves for
    /// `method_object_call_proxy` and rejoins at `done`.
    ///
    /// ### out
    /// - rax: the call's result
    ///
    pub(crate) fn method_object_call_inline(
        &mut self,
        callid: CallSiteId,
        store: &Store,
        using_fpr: UsingFpr,
        error: &DestLabel,
        call_site_pc: u64,
        evict: AsmEvict,
    ) {
        let CallSiteInfo {
            recv,
            args,
            pos_num,
            block_fid,
            block_arg,
            ..
        } = store[callid];
        let proxy = self.jit.label();
        let done = self.jit.label();

        // Cont mode: the callee's frame gets the call-site pc (#1505).
        self.fpr_save_with_cont(using_fpr, true);
        self.emit_cont_frame_pc(call_site_pc, None);
        monoasm! { &mut self.jit,
            movq rdi, [rbp - (jrbp_local(recv))];
            cmpl [rdi + (METHOD_MM_NAME_OFFSET as i32)], 0;
            jne  proxy;
            movl rdx, [rdi + (METHOD_FUNC_ID_OFFSET as i32)];
        }
        // `Kernel#binding` refuses a caller that is not a Ruby frame, so
        // it must see `Method#call`'s own frame, which only the builtin
        // pushes (#1665) — likewise `send`, which would forward to it.
        for fid in store.method_call_inline_bails() {
            monoasm! { &mut self.jit,
                cmpl rdx, (fid.get());
                jeq  proxy;
            }
        }
        self.get_func_data();
        // r15 <- &FuncData

        monoasm! { &mut self.jit,
            movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], 0;
            movq rax, [r15 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rax;
            // Zero SVAR — method-introducing frame's lazy `$~`
            // container is allocated on first MatchData write.
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
        };
        self.set_block(block_fid, block_arg);
        monoasm!( &mut self.jit,
            movq rax, [rbp - (jrbp_local(recv))];
            movq rax, [rax + (METHOD_RECEIVER_OFFSET as i32)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
        );
        self.method_object_call_handle_arguments(args, pos_num, callid, error);
        // `call_funcdata` hands a with-pc builtin `r13 - 16` as the call
        // site's bytecode pointer.
        monoasm! { &mut self.jit,
            movq r13, (call_site_pc + 16);
        }
        let return_addr = self.call_funcdata();
        // Registered for chain deopt by the generator's `ChainExit`
        // (`AbstractState::inline_call_epilogue`).
        self.set_deopt_with_return_addr(return_addr, evict);
        monoasm! { &mut self.jit,
        done:
        }
        self.fpr_restore_with_cont(using_fpr, true);
        self.handle_error(error);

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        proxy:
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, (callid.get());
            movq rcx, r14;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::method_object_call_proxy);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
            jmp  done;
        }
        self.jit.select_page(0);
    }

    ///
    /// Argument transfer for an inlined `Method#call`: the same
    /// exact-arity slot copy `object_send_handle_arguments` does, without
    /// the leading method-name slot to skip.
    ///
    fn method_object_call_handle_arguments(
        &mut self,
        args: SlotId,
        pos_num: usize,
        callid: CallSiteId,
        error: &DestLabel,
    ) {
        let loop0 = self.jit.label();
        let not_simple = self.jit.label();
        let arg_error = self.jit.label();
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            movzxb rax, [r15 + ((FUNCDATA_META + META_KIND) as i32)];
            testq rax, 0b1_0000;
            jz   not_simple;
            movzxw rax, [r15 + (FUNCDATA_MIN)];
            cmpw  rax, (pos_num);
            jne  arg_error;
        }
        if pos_num > 0 {
            monoasm! { &mut self.jit,
                lea  rdi, [rbp - (jrbp_local(args))];
                lea  rdx, [rsp - (RSP_LOCAL_FRAME + LFP_ARG0)];
                movq r8, (pos_num + 1);
            loop0:
                subq r8, 1;
                jz  exit;
                movq rax, [rdi];
                movq [rdx], rax;
                subq rdi, 8;
                subq rdx, 8;
                jmp  loop0;
            }
        }
        monoasm! { &mut self.jit,
        exit:
        }

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        arg_error:
            movq rdx, rax;
            movq rdi, rbx;
            movq rsi, r12;
            movq rcx, (pos_num);
            movl r8, [r15 + ((FUNCDATA_META + META_FUNCID) as i32)];
            movq rax, (wrong_number_of_arg);
            call rax;
            jmp  error;
        not_simple:
            movl r8, (callid.get()); // CallSiteId
        }
        self.generic_handle_arguments(runtime::jit_handle_arguments_no_block_for_method_object);
        self.handle_error(error);
        monoasm! { &mut self.jit,
            jmp exit;
        }
        self.jit.select_page(0);
    }

    ///
    /// Call `method_missing` for a call site whose method does not exist,
    /// through the same runtime helper the VM uses: what
    /// `JitContext::compile_method_missing` leaves to the runtime.
    ///
    /// ### out
    /// - rax: the call's result
    ///
    pub(crate) fn method_missing_call(
        &mut self,
        recv: SlotId,
        callid: CallSiteId,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) {
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rdi, rbx;                        // vm
            movq rsi, r12;                        // globals
            movq rdx, [rbp - (jrbp_local(recv))];  // receiver
            movq rcx, r14;                        // this frame's LFP
            movl r8, (callid.get());              // CallSiteId
            movq rax, (runtime::invoke_method_missing);
            call rax;
        }
        // `method_missing` may have moved this frame to the heap (a block
        // literal turned into a Proc), and the invoker hands r14 back as it
        // found it: reload it from the cfp, as `pop_frame` does after a
        // regular call.
        self.restore_lfp();
        self.fpr_restore(using_fpr);
        self.handle_error(error);
    }

    ///
    /// Say how a call that `method_missing` answers is written
    /// (`Executor::method_missing_call`), before the call.
    ///
    pub(crate) fn set_method_missing_call(&mut self, style: MethodMissingStyle) {
        let word = MethodMissingCall::plain_word(style);
        monoasm! { &mut self.jit,
            movl [rbx + (EXECUTOR_METHOD_MISSING_CALL)], (word as i32);
        }
    }

    ///
    /// Look the class with the id in rax up in the table at *cache*
    /// (`runtime::GenericSendCache`): go on when its entry holds that class
    /// as of the current class version, with r11 <- the table and rsi <-
    /// twice the entry's number, or leave for *miss*.
    ///
    /// ### destroy
    /// - rax
    ///
    fn probe_class_table(&mut self, cache: u64, miss: &DestLabel) {
        // An entry is 16 bytes: the index register holds twice the entry
        // number, scaled by 8.
        const _: () = assert!(runtime::GENERIC_SEND_WAY_SHIFT == 4);
        let ways = runtime::GENERIC_SEND_CACHE_WAYS;
        let class_version = self.class_version_label();
        monoasm! { &mut self.jit,
            movq r11, (cache);
            movq rsi, [r11 + (runtime::GENERIC_SEND_CACHE_MULTIPLIER)];
            imul rsi, rax;
            shrq rsi, (runtime::GENERIC_SEND_INDEX_SHIFT);
            addq rsi, rsi;
            cmpl rax, [r11 + rsi * 8 + (ways)];
            jne  miss;
            movl rax, [rip + class_version];
            cmpl rax, [r11 + rsi * 8 + (ways + runtime::GENERIC_SEND_WAY_VERSION)];
            jne  miss;
        }
    }

    ///
    /// Emit *f* out of line, between the labels *entry* and *exit*, on the
    /// cold page. Code that is itself being emitted there gets it in line,
    /// jumped over.
    ///
    fn out_of_line(&mut self, entry: DestLabel, exit: &DestLabel, f: impl FnOnce(&mut Self)) {
        let cold = self.jit.get_page() != 0;
        if cold {
            monoasm! { &mut self.jit, jmp exit; }
        } else {
            self.jit.select_page(1);
        }
        self.jit.bind_label(entry);
        f(self);
        if !cold {
            monoasm! { &mut self.jit, jmp exit; }
            self.jit.select_page(0);
        }
    }

    /// See `AsmInst::GuardNativeTarget`.
    pub(in crate::codegen::jitgen) fn emit_guard_native_target(
        &mut self,
        bit: u32,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
    ) {
        let miss = self.jit.label();
        let exit = self.jit.label();
        let class_version = self.class_version_label();
        monoasm! { &mut self.jit,
            testq rdi, 0b111;
            jnz  exit;
            movl rax, [rdi + (RVALUE_OFFSET_CLASS)];
            movq rcx, [r12 + (GLOBALS_NATIVE_TARGETS)];
            movq rax, [rcx + rax * 8];
            cmpl rax, [rip + class_version];
            jne  miss;
            shrq rax, (NativeTargets::BITS_SHIFT);
            testq rax, (1i64 << bit);
            jz   miss;
        }
        self.out_of_line(miss, &exit, |this| {
            monoasm! { &mut this.jit,
                subq rsp, 16;
                movq [rsp], rdi;
            }
            this.fpr_save(using_fpr);
            monoasm! { &mut this.jit,
                movq rsi, rdi;
                movq rdi, r12;
                movl rdx, (bit);
                movq rax, (runtime::jit_native_target);
                call rax;
            }
            this.fpr_restore(using_fpr);
            monoasm! { &mut this.jit,
                movq rdi, [rsp];
                addq rsp, 16;
                testq rax, rax;
                jz   deopt;
            }
        });
        self.jit.bind_label(exit);
    }

    /// See `AsmInst::RespondTo`.
    pub(in crate::codegen::jitgen) fn emit_respond_to(
        &mut self,
        cache: u64,
        name: IdentId,
        include_all: bool,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
    ) {
        let miss = self.jit.label();
        let exit = self.jit.label();
        let get_class = self.get_class.clone();
        let answer = runtime::GENERIC_SEND_CACHE_WAYS + runtime::GENERIC_SEND_WAY_FID;
        monoasm! { &mut self.jit,
            call get_class;                       // rax <- receiver's ClassId
        }
        self.probe_class_table(cache, &miss);
        monoasm! { &mut self.jit,
            movl rax, [r11 + rsi * 8 + (answer)];
        }
        self.out_of_line(miss, &exit, |this| {
            this.fpr_save(using_fpr);
            monoasm! { &mut this.jit,
                movq rsi, rdi;
                movq rdi, r12;
                movq rdx, (cache);
                movl rcx, (name.get());
                movl r8, (include_all as u32);
                movq rax, (runtime::jit_respond_to);
                call rax;
            }
            this.fpr_restore(using_fpr);
            monoasm! { &mut this.jit,
                testq rax, rax;
                jz   deopt;
            }
        });
        self.jit.bind_label(exit);
    }

    ///
    /// The admission test of a generic send: a hit on its cache admits.
    /// The cache (`runtime::GenericSendCache`) is a direct-mapped table
    /// indexed by the top bits of the receiver's class id times the table's
    /// multiplier (`GenericSendCache::index`, which this must agree with);
    /// an entry hits on the class and the VM class version, as the VM's own
    /// send cache checks them, and the hit is counted in the entry and
    /// leaves the entry's target where `emit_generic_send` reads it. A miss
    /// asks `runtime::jit_generic_send_check`, which refills the entry, and
    /// deopts on its refusal. The miss path is laid out inline rather than
    /// on page 1: the residual arm this sits in may itself be emitted in a
    /// cold block.
    ///
    pub(in crate::codegen::jitgen) fn emit_guard_send_resolvable(
        &mut self,
        callid: CallSiteId,
        recv: SlotId,
        using_fpr: UsingFpr,
        cache: u64,
        deopt: &DestLabel,
        split: Option<(Box<[FuncId]>, DestLabel)>,
    ) {
        let miss = self.jit.label();
        let hit = self.jit.label();
        let get_class = self.get_class.clone();
        let ways = runtime::GENERIC_SEND_CACHE_WAYS;
        monoasm! { &mut self.jit,
            movq rdi, [rbp - (jrbp_local(recv))];
            call get_class;                       // rax <- receiver's ClassId
        }
        self.probe_class_table(cache, &miss);
        monoasm! { &mut self.jit,
            addl [r11 + rsi * 8 + (ways + runtime::GENERIC_SEND_WAY_HITS)], 1;
            movl rax, [r11 + rsi * 8 + (ways + runtime::GENERIC_SEND_WAY_FID)];
            movl [r11 + (runtime::GENERIC_SEND_CACHE_FID)], rax;
            jmp  hit;
        miss:
        }
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rdi, rbx;                        // vm
            movq rsi, r12;                        // globals
            movl rdx, (callid.get());             // CallSiteId
            movq rcx, [rbp - (jrbp_local(recv))];  // receiver
            movq r8, (cache);
            movq rax, (runtime::jit_generic_send_check);
            call rax;
        }
        self.fpr_restore(using_fpr);
        monoasm! { &mut self.jit,
            testq rax, rax;
            jeq  deopt;
        hit:
        }
        // Either way the admitted target is in eax.
        if let Some((fids, other)) = split {
            let same = self.jit.label();
            let (last, init) = fids.split_last().unwrap();
            for fid in init {
                monoasm! { &mut self.jit,
                    cmpl rax, (fid.get());
                    jeq  same;
                }
            }
            monoasm! { &mut self.jit,
                cmpl rax, (last.get());
                jne  other;
            same:
            }
        }
    }

    ///
    /// A send whose target is resolved at run time — the VM's own call
    /// sequence (`vm_send` + `vm_call`), minus its inline cache: resolve,
    /// build the method frame, bind the arguments with
    /// `runtime::vm_handle_arguments` (which also installs the block), and
    /// call the target's entry. The preceding `GuardSendResolvable` has
    /// already admitted this receiver's target into *cache*, and no Ruby
    /// code has run since, so the target is read straight from it.
    ///
    /// ### in
    /// - the cont frame is reserved (`FprSave(_, true)` + `ContFramePc`)
    ///
    /// ### out
    /// - rax: the call's result
    ///
    pub(in crate::codegen::jitgen) fn emit_generic_send(
        &mut self,
        callid: CallSiteId,
        recv: SlotId,
        cache: u64,
        simple_args: Option<(SlotId, usize)>,
        error: &DestLabel,
        evict: AsmEvict,
        pc: BytecodePtr,
    ) {
        monoasm! { &mut self.jit,
            movq rax, (cache);
            movl rdx, [rax + (runtime::GENERIC_SEND_CACHE_FID)];
        }
        self.get_func_data();
        // r15 <- &FuncData
        monoasm! { &mut self.jit,
            movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], 0;
            movq rax, [r15 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rax;
            // Zero SVAR — method-introducing frame's lazy `$~`
            // container is allocated on first MatchData write.
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
            movq rax, [rbp - (jrbp_local(recv))];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
        }
        if let Some((args, pos_num)) = simple_args {
            // A plain positional call site into a simple callee taking
            // exactly that many arguments (`vm_call`'s fast path): copy the
            // arguments into the callee frame. Anything else binds through
            // the runtime.
            let generic = self.jit.label();
            let exit = self.jit.label();
            monoasm! { &mut self.jit,
                movzxb rax, [r15 + ((FUNCDATA_META + META_KIND) as i32)];
                testq rax, 0b1_0000;
                jz   generic;
                movzxw rax, [r15 + (FUNCDATA_MIN)];
                cmpw  rax, (pos_num);
                jne  generic;
            }
            for i in 0..pos_num {
                monoasm! { &mut self.jit,
                    movq rax, [rbp - (jrbp_local(args + i))];
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + 8 * i as i32)], rax;
                }
            }
            monoasm! { &mut self.jit,
            exit:
            }
            self.jit.select_page(1);
            monoasm! { &mut self.jit,
            generic:
                movl r8, (callid.get()); // CallSiteId
            }
            self.generic_handle_arguments(runtime::vm_handle_arguments);
            self.handle_error(error);
            monoasm! { &mut self.jit,
                jmp  exit;
            }
            self.jit.select_page(0);
        } else {
            monoasm! { &mut self.jit,
                movl r8, (callid.get()); // CallSiteId
            }
            self.generic_handle_arguments(runtime::vm_handle_arguments);
            self.handle_error(error);
        }
        // `call_funcdata` hands a with-pc builtin `r13 - 16` as the call
        // site's bytecode pointer.
        monoasm! { &mut self.jit,
            movq r13, (pc.as_ptr() as u64 + crate::bytecode::layout::BC_SIZE as u64);
        }
        let return_addr = self.call_funcdata();
        self.set_deopt_with_return_addr(return_addr, evict);
    }

    ///
    /// Retire the per-call-site symbol cache when its answers no longer
    /// apply — before anything reads it.
    ///
    /// Two things invalidate it. A *class version* change, because a
    /// definition anywhere may have moved the name; and a change of
    /// *receiver class*, because the cache maps a name to a `FuncId`, and
    /// that is only ever one class's answer. The second check was missing:
    /// a `send` site that saw two classes kept the first one's entries and
    /// called its method on the other's receiver — `b.send(:m)` running
    /// `A#m` with `self` a `B`.
    ///
    /// A polymorphic site therefore clears and re-resolves as the receiver
    /// class alternates; correctness first, and the shape this cache exists
    /// for (one receiver class, many names) is untouched.
    ///
    ///
    /// *recv_class*: the receiver's class when the JIT has proven it, which
    /// spares the call that reads it.
    ///
    fn check_version_with_cache(
        &mut self,
        cache: &DestLabel,
        recv: SlotId,
        recv_class: Option<ClassId>,
    ) {
        let cached_version = self.jit.data_i32(-1);
        // 0 is never a valid ClassId, so an untouched cache misses.
        let cached_class = self.jit.data_i32(0);
        let global_version = self.class_version_label();
        let clear_cache = self.jit.label();
        let exit = self.jit.label();
        let get_class = self.get_class.clone();
        // rcx: receiver's ClassId. Free here — arg0 is loaded into it
        // only after this check.
        if let Some(class) = recv_class {
            monoasm! {&mut self.jit,
                movl rcx, (class.u32());
            }
        } else {
            monoasm! {&mut self.jit,
                movq rdi, [rbp - (jrbp_local(recv))];
                call get_class;
                movl rcx, rax;
            }
        }
        monoasm! {&mut self.jit,
            cmpl rcx, [rip + cached_class];
            jne  clear_cache;
            movl rax, [rip + global_version];
            cmpl rax, [rip + cached_version];
            jne  clear_cache;
        exit:
        }

        self.jit.select_page(1);
        monoasm! {&mut self.jit,
        clear_cache:
            movl [rip + cached_class], rcx;
            movl rax, [rip + global_version];
            movl [rip + cached_version], rax;
            xorq rax, rax;
            lea  rdi, [rip + cache];
            movq [rdi], rax;
            movq [rdi + 16], rax;
            movq [rdi + 32], rax;
            movq [rdi + 48], rax;
            jmp exit;
        }
        self.jit.select_page(0);
    }

    /// Resolve the splat slot to an element base (rsi) and length (rax).
    /// On the non-Array branch rcx holds the original value.
    fn object_send_splat_array(&mut self, args: SlotId, not_array: &DestLabel) {
        monoasm! { &mut self.jit,
            movq rcx, [rbp - (jrbp_local(args))];
            testq rcx, 0b111;
            jnz  not_array;
            cmpb [rcx + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
            jne  not_array;
            movq rax, [rcx + (RVALUE_OFFSET_ARY_CAPA)];
            lea  rsi, [rcx + (RVALUE_OFFSET_INLINE)];
            cmpq rax, (ARRAY_INLINE_CAPA);
            cmovgtq rax, [rcx + (RVALUE_OFFSET_HEAP_LEN)];
            cmovgtq rsi, [rcx + (RVALUE_OFFSET_HEAP_PTR)];
        }
    }

    /// Extract the name into rcx. Even a heap array can be empty.
    fn object_send_splat_arg0(&mut self, args: SlotId, error: &DestLabel) {
        let exit = self.jit.label();
        let empty = self.jit.label();
        self.object_send_splat_array(args, &exit);
        monoasm! { &mut self.jit,
            testq rax, rax;
            jz   empty;
            movq rcx, [rsi];
        exit:
        }
        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        empty:
            movq rdi, rbx;
            movq rax, (no_method_name);
            call rax;
            jmp error;
        }
        self.jit.select_page(0);
    }

    /// For a simple callee, copy ary[1..] directly to the descending
    /// argument slots. Reload the array after name resolution: a non-Symbol
    /// name can run Ruby during coercion. All guards precede the first store.
    fn object_send_handle_splat(&mut self, args: SlotId, callid: CallSiteId, error: &DestLabel) {
        let slow = self.jit.label();
        let copy = self.jit.label();
        let done = self.jit.label();
        monoasm! { &mut self.jit,
            movzxb rax, [r15 + ((FUNCDATA_META + META_KIND) as i32)];
            testq rax, 0b1_0000;
            jz   slow;
        }
        self.object_send_splat_array(args, &slow);
        monoasm! { &mut self.jit,
            movzxw rcx, [r15 + (FUNCDATA_MIN)];
            subq rax, 1;
            cmpq rax, rcx;
            jne  slow;
            cmpb [rsi], (TAG_SYMBOL);
            jne  slow;
            testq rcx, rcx;
            jz   done;
            lea  rdx, [rsp - (RSP_LOCAL_FRAME + LFP_ARG0)];
        copy:
            movq rax, [rsi + 8];
            movq [rdx], rax;
            addq rsi, 8;
            subq rdx, 8;
            subq rcx, 1;
            jnz  copy;
        done:
        }
        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        slow:
            movl r8, (callid.get());
        }
        self.generic_handle_arguments(runtime::jit_handle_arguments_no_block_for_send_splat);
        self.handle_error(error);
        monoasm! { &mut self.jit, jmp done; }
        self.jit.select_page(0);
    }

    fn object_send_handle_arguments(
        &mut self,
        args: SlotId,
        pos_num: usize,
        callid: CallSiteId,
        error: &DestLabel,
    ) {
        let loop0 = self.jit.label();
        let not_simple = self.jit.label();
        let arg_error = self.jit.label();
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            movzxb rax, [r15 + ((FUNCDATA_META + META_KIND) as i32)];
            testq rax, 0b1_0000;
            jz   not_simple;
            movzxw rax, [r15 + (FUNCDATA_MIN)];
            cmpw  rax, (pos_num - 1);
            jne  arg_error;
            lea  rdi, [rbp - (jrbp_local(args + 1usize))];
            lea  rdx, [rsp - (RSP_LOCAL_FRAME + LFP_ARG0)];
            movq r8, (pos_num);
            // src: rdi, dst: rdx
        loop0:
            subq r8, 1;
            jz  exit;
            movq rax, [rdi];
            movq [rdx], rax;
            subq rdi, 8;
            subq rdx, 8;
            jmp  loop0;
        exit:
        }

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        arg_error:
            // `wrong_number_of_arg(vm, globals, expected, given, callee)`:
            // the callee's min arity is what it expects, the call site's
            // count is what it was given.
            movq rdx, rax;
            movq rdi, rbx;
            movq rsi, r12;
            movq rcx, (pos_num - 1);
            movl r8, [r15 + ((FUNCDATA_META + META_FUNCID) as i32)];
            movq rax, (wrong_number_of_arg);
            call rax;
            jmp  error;
        not_simple:
            movl r8, (callid.get()); // CallSiteId
        }
        self.generic_handle_arguments(runtime::jit_handle_arguments_no_block_for_send);
        self.handle_error(&error);
        monoasm! { &mut self.jit,
            jmp exit;
        }
        self.jit.select_page(0);
    }

    ///
    /// Specialized argument setup for a forwarding call `g(x.., ...)`.
    ///
    /// `f`'s `...` rest is already an `Array` at slot `args + lead_num`,
    /// with `lead_num` ordinary leading args at `args .. args+lead_num`.
    /// If, at runtime, that value is an `Array` of a length `g` takes
    /// (`splat`: exactly `expected_len` = `g`'s required arity −
    /// `lead_num` for a req-only callee, a range or a lower bound for
    /// one with optional parameters or a `*rest`) and the forwarded
    /// kw-rest is nil (for the `**h` of a plain `g(x.., *ary, **h)`:
    /// nil or an empty Hash), copy the leading args and then the array elements
    /// straight into the callee frame with no `Array` re-parse. A miss
    /// of any guard is a jump to the runtime binder (the forwarding
    /// helper for a *forwarding* site, `jit_generic_set_arguments` for
    /// a plain `g(x.., *ary)`), which binds the whole frame again, so
    /// there is nothing to roll back.
    ///
    /// ### out
    /// - rax: NIL_VALUE on success (non-zero), None(0) for error.
    ///   The `deferred_src` (D1) path cannot fail, so it produces no
    ///   sentinel at all — its caller emits no `HandleError`.
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(super) fn jit_set_arguments_forwarded(
        &mut self,
        callid: CallSiteId,
        fid: FuncId,
        offset: usize,
        args: SlotId,
        lead_num: usize,
        expected_len: usize,
        layout: Option<ForwardedLayout>,
        recv: SlotId,
        kwrest_guard: Option<SlotId>,
        deferred_src: Option<(SlotId, u16)>,
        kw_route: Option<(SlotId, Box<[Option<SlotId>]>)>,
        splat: SplatLayout,
        forwarding: bool,
    ) {
        if let Some((src, _len)) = deferred_src {
            let layout = layout.expect("a source-routed forward always carries its layout");
            // D1: the `...` rest `Array` is an elided object. `recv` and the
            // `lead_num` leading args are `f`'s own slots (`f`'s rbp).
            // The forwarded positionals come from the *caller* frame:
            // `f` established its own rbp (`init_func`), so the caller's
            // rbp is the value `f` saved at `[rbp]`; the gate guarantees
            // the caller is exactly one (outermost) level up, so the
            // source lives at `[caller_rbp - rbp_local(src + j)]`.
            // Statically-bound arity and a nil forwarded `**kwrest` are
            // gate invariants, hence no length/kw guard and no fallback.
            // The `none_fill` trailing optional slots (statically not
            // covered by the forwarded args) get `None` (0), exactly as
            // `fill_positional_args` writes for an absent optional — the
            // callee prologue's `CheckLocal` then runs the defaults.
            //
            // A `*rest` callee gets its `Array` built straight off the
            // caller's slots, with no intermediate: the elements are a
            // contiguous tail of the forwarded window (see
            // `forwarded_deferred_layout`), which is exactly the shape
            // `create_array` consumes. It is emitted *first*, before any
            // callee slot is written, so the call cannot disturb the
            // frame under construction: `rsp` is lowered past the whole
            // callee frame for the duration (as `jit_set_arguments`
            // does), and nothing of the frame exists yet anyway. It is
            // GC-safe for the same reason the side-exit materialization
            // (`gen_virtual_materialize`) is: every element is
            // still live in the caller's frame slots, which are on the
            // control-frame chain and scanned.
            if let Some(rest) = layout.rest {
                let elem0 = rbp_local(src + rest.src_offset);
                monoasm! { &mut self.jit,
                    movq rcx, [rbp];            // caller rbp
                    lea  rdi, [rcx - (elem0)];  // highest-address element
                    movq rsi, (rest.len);
                    subq rsp, (offset);
                    movq rax, (runtime::create_array);
                    call rax;
                    addq rsp, (offset);
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + (8 * rest.pos as usize) as i32)], rax;
                }
            }
            // A bare `**kwrest` gets `nil` — "no keyword arguments"
            // everywhere downstream, matching the runtime's
            // `store_empty_kw_rest`.
            if let Some(kw_rest) = layout.kw_rest {
                monoasm! { &mut self.jit,
                    movq rax, (NIL_VALUE);
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF + (8 * kw_rest.0 as usize) as i32)], rax;
                }
            }
            monoasm! { &mut self.jit,
                movq rax, [rbp - (jrbp_local(recv))];
                movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
            }
            for i in 0..lead_num {
                monoasm! { &mut self.jit,
                    movq rax, [rbp - (jrbp_local(args + i))];
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + (8 * i) as i32)], rax;
                }
            }
            monoasm! { &mut self.jit,
                movq rcx, [rbp];
            }
            for j in 0..expected_len {
                monoasm! { &mut self.jit,
                    movq rax, [rcx - (rbp_local(src + j))];
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + (8 * (lead_num + j)) as i32)], rax;
                }
            }
            for j in 0..layout.none_fill {
                monoasm! { &mut self.jit,
                    movq [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + (8 * (lead_num + expected_len + j)) as i32)], 0;
                }
            }
            // K1: routed literal keywords — copy each bound caller kw
            // slot straight into the callee's kw register (rcx still
            // holds the caller rbp), 0-fill the absent optionals (their
            // defaults run in the callee prologue, exactly as
            // `ordinary_keyword` binds None).
            if let Some((kw_reg_pos, route)) = &kw_route {
                for (i, src) in route.iter().enumerate() {
                    let ofs = RSP_LOCAL_FRAME + LFP_SELF + 8 * (kw_reg_pos.0 as i32 + i as i32);
                    match src {
                        Some(slot) => monoasm! { &mut self.jit,
                            movq rax, [rcx - (rbp_local(*slot))];
                            movq [rsp - (ofs)], rax;
                        },
                        None => monoasm! { &mut self.jit,
                            movq [rsp - (ofs)], 0;
                        },
                    }
                }
            }
            // No success sentinel: nothing above can fail, and the caller
            // emits no `HandleError` for D1/K1.
            return;
        }
        // The eager path never routes keywords (a kw-declaring callee is
        // only admitted with an active deferral).
        assert!(kw_route.is_none());
        let fallback = self.jit.label();
        let heap = self.jit.label();
        let got = self.jit.label();
        let loop0 = self.jit.label();
        let done = self.jit.label();
        let exit = self.jit.label();
        let rest_slot = args + lead_num;
        monoasm! { &mut self.jit,
            // set self
            movq rax, [rbp - (jrbp_local(recv))];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
        }
        // copy `lead_num` ordinary leading args (unrolled; lead_num is a
        // small compile-time constant). They were spilled to their frame
        // slots by `write_back_recv_and_callargs`.
        for i in 0..lead_num {
            monoasm! { &mut self.jit,
                movq rax, [rbp - (jrbp_local(args + i))];
                movq [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + (8 * i) as i32)], rax;
            }
        }
        monoasm! { &mut self.jit,
            // load forwarded `...` rest array
            movq rcx, [rbp - (jrbp_local(rest_slot))];
            testq rcx, 0b111;
            jnz  fallback;
            cmpb [rcx + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
            jne  fallback;
            // rax = len, rsi = element base (inline vs heap)
            movq rax, [rcx + (RVALUE_OFFSET_ARY_CAPA)];
            cmpq rax, (ARRAY_INLINE_CAPA);
            jgt  heap;
            lea  rsi, [rcx + (RVALUE_OFFSET_INLINE)];
            jmp  got;
        heap:
            movq rax, [rcx + (RVALUE_OFFSET_HEAP_LEN)];
            movq rsi, [rcx + (RVALUE_OFFSET_HEAP_PTR)];
        got:
        }
        if let Some(kw) = kwrest_guard {
            if forwarding {
                monoasm! { &mut self.jit,
                    // only fast-path when no keywords are actually forwarded
                    cmpq [rbp - (jrbp_local(kw))], (NIL_VALUE);
                    jne  fallback;
                }
            } else {
                // The `**h` of a plain `g(x.., *ary, **h)`: its method
                // made `h` itself, so "no keywords" is an empty Hash
                // (the in-line form with no pair) as well as nil.
                let none = self.jit.label();
                monoasm! { &mut self.jit,
                    movq r8, [rbp - (jrbp_local(kw))];
                    cmpq r8, (NIL_VALUE);
                    je   none;
                    testq r8, 0b111;
                    jnz  fallback;
                    cmpb [r8 + (RVALUE_OFFSET_TY)], (ObjTy::HASH.get());
                    jne  fallback;
                    testb [r8 + ((RVALUE_OFFSET_TY + 1) as i32)], (HASH_REP_MASK as i32);
                    jnz  fallback;
                none:
                }
            }
        }
        if splat.is_exact() {
            monoasm! { &mut self.jit,
                // speculative length guard (expected_len baked as immediate)
                cmpq rax, (expected_len);
                jne  fallback;
            }
            if expected_len != 0 {
                // A last element that is a `ruby2_keywords` Hash is keywords
                // in flight, whatever the call site looks like: the runtime
                // hands the callee an unflagged copy (or the keywords).
                let plain = self.jit.label();
                monoasm! { &mut self.jit,
                    movq r8, [rsi + ((8 * (expected_len - 1)) as i32)];
                    testq r8, 0b111;
                    jnz  plain;
                    cmpb [r8 + (RVALUE_OFFSET_TY)], (ObjTy::HASH.get());
                    jne  plain;
                    testb [r8 + ((RVALUE_OFFSET_TY + 1) as i32)], (HASH_R2K_BIT as i32);
                    jnz  fallback;
                plain:
                }
            }
            monoasm! { &mut self.jit,
                // two-pointer copy of the `...` array into callee slots
                // [lead_num ..]: src ascends, dst (callee LFP) descends
                lea  rdx, [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + (8 * lead_num) as i32)];
                movq r8, (expected_len);
                testq r8, r8;
                jz   done;
            loop0:
                movq rax, [rsi];
                movq [rdx], rax;
                addq rsi, 8;
                subq rdx, 8;
                subq r8, 1;
                jnz  loop0;
            done:
            }
        } else {
            self.bind_splat_of_any_length(offset, lead_num, &splat, &fallback);
        }
        monoasm! { &mut self.jit,
            movq rax, (NIL_VALUE);   // success sentinel for handle_error
            jmp  exit;
        }
        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        fallback:
        }
        // What the in-line bind leaves — an operand that is no `Array`, a
        // length the callee does not take (the runtime raises), keywords
        // in flight — goes to the binder the site had without it: a
        // forwarding site (`g(...)`, zsuper) to the forwarding one, which
        // hands a `ruby2_keywords` Hash to a rest-taking callee as it is.
        if forwarding {
            self.jit_set_arguments_forwarded_helper(callid, fid, offset);
        } else {
            self.jit_set_arguments(callid, fid, offset);
        }
        monoasm! { &mut self.jit,
            jmp  exit;
        }
        self.jit.select_page(0);
        monoasm! { &mut self.jit,
        exit:
        }
    }

    ///
    /// The run-time-length half of `jit_set_arguments_forwarded`: bind
    /// a splat `Array` to a callee with optional parameters, a `*rest`
    /// or keyword parameters the site passes nothing to (`SplatLayout`).
    ///
    /// Every check comes before the first write past the leading
    /// arguments, so *fallback* finds nothing to undo.
    ///
    /// ### in
    /// - rax: the Array's length
    /// - rsi: its first element
    ///
    /// ### destroy
    /// - caller save registers
    ///
    fn bind_splat_of_any_length(
        &mut self,
        offset: usize,
        lead_num: usize,
        splat: &SplatLayout,
        fallback: &DestLabel,
    ) {
        let SplatLayout { min, max, rest, kw, kw_rest } = *splat;
        let fallback = fallback.clone();
        let plain = self.jit.label();
        let copy = self.jit.label();
        let copied = self.jit.label();
        if min != 0 {
            monoasm! { &mut self.jit,
                cmpq rax, (min);
                jlt  fallback;
            }
        }
        if rest.is_none() {
            monoasm! { &mut self.jit,
                cmpq rax, (max);
                jgt  fallback;
            }
        }
        monoasm! { &mut self.jit,
            // A last element that is a `ruby2_keywords` Hash is keywords
            // in flight: the runtime's.
            testq rax, rax;
            jz   plain;
            movq r8, [rsi + rax * 8 - 8];
            testq r8, 0b111;
            jnz  plain;
            cmpb [r8 + (RVALUE_OFFSET_TY)], (ObjTy::HASH.get());
            jne  plain;
            testb [r8 + ((RVALUE_OFFSET_TY + 1) as i32)], (HASH_R2K_BIT as i32);
            jnz  fallback;
        plain:
            // rdi: the number of elements for the fixed slots
            movq rdi, rax;
        }
        if rest.is_some() {
            monoasm! { &mut self.jit,
                movq r8, (max);
                cmpq rdi, r8;
                cmovgtq rdi, r8;
            }
        }
        monoasm! { &mut self.jit,
            // src (rsi) ascends, dst (rdx, the callee's slots) descends
            lea  rdx, [rsp - (RSP_LOCAL_FRAME + LFP_ARG0 + (8 * lead_num) as i32)];
            movq r8, rdi;
            testq r8, r8;
            jz   copied;
        copy:
            movq r9, [rsi];
            movq [rdx], r9;
            addq rsi, 8;
            subq rdx, 8;
            subq r8, 1;
            jnz  copy;
        copied:
        }
        if max != min {
            // The optional parameters the Array does not reach: `None`,
            // for the callee's prologue to default.
            let fill = self.jit.label();
            let filled = self.jit.label();
            monoasm! { &mut self.jit,
                movq r8, (max);
                subq r8, rdi;
                jz   filled;
            fill:
                movq [rdx], 0;
                subq rdx, 8;
                subq r8, 1;
                jnz  fill;
            filled:
            }
        }
        if let Some((pos, variadic)) = rest {
            // The surplus, as the rest `Array`. Its elements stay
            // reachable through the operand while it is built.
            let ofs = RSP_LOCAL_FRAME + LFP_ARG0 + 8 * pos as i32;
            let none = self.jit.label();
            let stored = self.jit.label();
            monoasm! { &mut self.jit,
                subq rax, rdi;
            }
            if variadic {
                monoasm! { &mut self.jit,
                    jz   none;
                }
            }
            monoasm! { &mut self.jit,
                movq rdi, rsi;
                movq rsi, rax;
                subq rsp, (offset);
                movq rax, (runtime::splat_rest_array);
                call rax;
                addq rsp, (offset);
                movq [rsp - (ofs)], rax;
            }
            if variadic {
                monoasm! { &mut self.jit,
                    jmp  stored;
                none:
                    movq [rsp - (ofs)], 0;
                stored:
                }
            }
        }
        for i in 0..kw.1 {
            let ofs = RSP_LOCAL_FRAME + LFP_SELF + 8 * (kw.0.0 as i32 + i as i32);
            monoasm! { &mut self.jit,
                movq [rsp - (ofs)], 0;
            }
        }
        if let Some(slot) = kw_rest {
            let ofs = RSP_LOCAL_FRAME + LFP_SELF + 8 * slot.0 as i32;
            monoasm! { &mut self.jit,
                movq rax, (NIL_VALUE);
                movq [rsp - (ofs)], rax;
            }
        }
    }

    ///
    /// ### in
    /// - rcx: arg0
    ///
    /// ### out
    /// - rax: Some(FuncId)
    ///
    ///
    /// Resolve the `send` target name (in rcx) to a `FuncId` in rax,
    /// through the per-call-site symbol cache.
    ///
    /// A name that resolves to nothing branches to *missing* rather than
    /// raising: that is a `method_missing` call, which this inline path
    /// cannot build.
    ///
    fn object_send_inner(
        &mut self,
        recv: SlotId,
        callid: CallSiteId,
        cache: DestLabel,
        missing: &DestLabel,
        error: &DestLabel,
    ) {
        let not_symbol = self.jit.label();
        let l1 = self.jit.label();
        let found = self.jit.label();
        let not_found = self.jit.label();
        let loop0 = self.jit.label();
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            cmpb rcx, (TAG_SYMBOL);
            jne  not_symbol;
            shrq rcx, 32;
        l1:
        // rdi: &Cache
        // rcx: IdentId
        // rdx: min &Cache
            lea  rdi, [rip + cache];
            movq rdx, rdi;
            movl rax, [rdi + (CACHE_METHOD)];
            testq rax, rax;
            jz   not_found;
            cmpl rcx, rax;
            jeq  found;
            movq r8, (CACHE_SIZE - 1);

        loop0:
            movq rax, [rdi + (CACHE_COUNTER)];
            cmpq rax, [rdx + (CACHE_COUNTER)];
            cmovltq rdx, rdi;
            addq rdi, 16;
            movl rax, [rdi + (CACHE_METHOD)];
            testq rax, rax;
            jz   not_found;
            cmpl rcx, rax;
            jeq  found;
            subq r8, 1;
            jz   not_found;
            jmp  loop0;
        found:
        // rdi: cur &mut Cache
        // rdx: min &mut Cache
            movl rax, [rdi + (CACHE_FID)];
            addq [rdi + (CACHE_COUNTER)], 1;
            movq rsi, [rdi + (CACHE_COUNTER)];
            cmpq rsi, [rdx + (CACHE_COUNTER)];
            jle  exit;
        // swap cur, min (plain moves: `xchg` with memory is a locked
        // read-modify-write). r8 is free (the probe's counter).
            movq rsi, [rdi];
            movq r8, [rdx];
            movq [rdx], rsi;
            movq [rdi], r8;
            movq rsi, [rdi + 8];
            movq r8, [rdx + 8];
            movq [rdx + 8], rsi;
            movq [rdi + 8], r8;
        exit:
        }
        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        // rdi: &Cache
        // rdx: min &Cache
        not_found:
            pushq rdi;
            pushq rcx;
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, [rbp - (jrbp_local(recv))];
            lea  r8, [rip + cache];
            movq rax, (find);
            call rax;
            popq rcx;
            popq rdi;
            // rax: Option<FuncId>
            movl rax, rax;
            testq rax, rax;
            jz   missing;
            movl [rdi + (CACHE_FID)], rax;
            movl [rdi + (CACHE_METHOD)], rcx;
            movq [rdi + (CACHE_COUNTER)], 1;
            jmp  exit;
        not_symbol:
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, rcx;
            movl rcx, (callid.get());
            movq r8, r14;
            movq rax, (runtime::object_send_name);
            call rax;
            movl rax, rax;
        }
        self.handle_error(&error);
        monoasm! { &mut self.jit,
            movq rcx, rax;
            jmp  l1;
        }
        self.jit.select_page(0);
    }
}
