//! x86-64 `JitModule` asm methods: VM construction primitives, frame
//! setup, register save/restore, and the safepoint poll.
//!
//! Counterpart of `arch/aarch64/jit_module.rs`. These are inherent
//! `impl JitModule` methods on the arch-neutral `JitModule` defined in
//! `crate::codegen`; only the x86-64 implementations live here.

use super::*;
use crate::codegen::jit_module::{handle_error, unimplemented_inst};
use monoasm_macro::monoasm;

impl JitModule {
    pub(in crate::codegen) fn new() -> Self {
        let mut jit = JitMemory::new();
        let class_version = jit.data_i32(1);
        let jit_class_version = jit.data_i32(1);
        let bop_redefined_flags = jit.data_i32(0);
        // One bit per `VmBop`, tested inline by the VM handler that assumes
        // that operator (see `VmBop`).
        let bop_flags = jit.data_i64(0);
        let const_version = jit.data_i64(1);
        let jit_const_version = jit.data_i64(1);
        // The poll word (poll_flag.rs). Under `gc-stress` the GC lane
        // starts armed so the very first safepoint collects.
        let poll_flag = jit.data_i32(if cfg!(feature = "gc-stress") {
            crate::poll_flag::GC_LANE as i32
        } else {
            0
        });
        let entry_raise = jit.label();
        let entry_panic = jit.label();
        let exec_gc = jit.label();
        let f64_to_val = jit.label();
        let stack_overflow = jit.label();
        let write_barrier = jit.label();
        let ivar_ty_observe = jit.label();
        let yield_block = jit.label();
        let yield_proxy = jit.label();
        let vm_bind_args = jit.label();
        let recompile_thunk = jit.label();

        // dispatch table.
        let entry_unimpl = jit.get_current_address();
        monoasm! { &mut jit,
                movq rdi, rbx;
                movq rsi, r12;
                movzxw rdx, [r13 - 10];
                movq rax, (unimplemented_inst);
                call rax;
                leave;
                ret;
        }
        let dispatch = vec![entry_unimpl; 256];
        let mut j = Self {
            jit: Jit::new(jit),
            class_version,
            unit_version_patch_sites: Vec::new(),
            version_imm_sites: std::collections::HashMap::default(),
            jit_class_version,
            const_version,
            jit_const_version,
            poll_flag,
            entry_raise,
            exec_gc,
            f64_to_val,
            vm_stack_overflow: stack_overflow,
            entry_panic,
            write_barrier,
            ivar_ty_observe,
            yield_block,
            yield_proxy,
            vm_bind_args,
            recompile_thunk,
            vm_dispatch: dispatch.clone().into_boxed_slice().try_into().unwrap(),
            trace_base: dispatch.clone().into_boxed_slice().try_into().unwrap(),
            dispatch: dispatch.into_boxed_slice().try_into().unwrap(),
            bop_redefined_flags,
            bop_flags,
        };
        j.init();
        j.jit.finalize();
        j
    }
    ///
    /// Generate code for GC.
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    /// ### out
    /// - rax: None if Interrupt is thrown.
    ///
    /// ### destroy
    /// - stack
    ///
    pub(in crate::codegen) fn init(&mut self) {
        let raise = self.entry_raise.clone();
        let overflow = self.vm_stack_overflow.clone();
        let goto = self.jit.label();
        monoasm! { &mut self.jit,
        raise:
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, [r14 - (LFP_META)];
            movq rcx, r13;
            subq rcx, 16;
            movq rax, (handle_error);
            call rax;
            // rax: Option<Value>
            // rdx: Option<BytecodePtr>
            testq rdx, rdx;
            jne  goto;
            leave;
            ret;
        goto:
            movq r13, rdx;
        }
        // A `:raise` hook runs Ruby inside `handle_error` and can move this
        // frame to the heap (`TracePoint#binding`, the debug inspector).
        self.restore_lfp();
        self.fetch_and_dispatch();

        let label = self.entry_panic.clone();
        self.gen_entry_panic(label);

        let label = self.f64_to_val.clone();
        self.gen_f64_to_val(label);

        monoasm! { &mut self.jit,
        overflow:
            movq rdi, rbx;
            movq rax, (stack_overflow);
            call rax;
            jmp raise;
        };

        let label = self.exec_gc.clone();
        // The GC poll fires from VM dispatch and JIT code at points where
        // frame data can still live in the red zone just below the
        // caller's rsp (e.g. a callee frame staged at `rsp - 40 - …`
        // before `call_funcdata` lowers rsp past it). `save_registers`'
        // 192-byte scratch would overwrite those slots, so drop rsp by a
        // generous cushion first — the same trick as `slow_path2`'s
        // `subq rsp, 1016` around `find_method`. (Exposed by
        // MONORUBY_PREEMPT_STRESS, which makes every poll site fire:
        // language/super_spec's zsuper kw-forwarding read a slot this
        // scratch had zeroed.)
        monoasm! { &mut self.jit,
        label:
            subq rsp, 1032;
        }
        self.save_registers();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            // Who polls (`execute_gc_inner`).
            movq rdx, rax;
            movq rax, (executor::execute_gc_from_code);
            call rax;
        }
        self.restore_registers();
        monoasm! { &mut self.jit,
            addq rsp, 1032;
            ret;
        }

        // The write barrier's shared out-of-line half (see the field doc in
        // `codegen.rs`): parent in rdi, preserves every register. The
        // leading `pushq rax` both saves rax (`save_registers` skips it)
        // and keeps the inner C call's stack alignment identical to the
        // former inline blob (ret-addr + push = 16 bytes).
        let label = self.write_barrier.clone();
        monoasm! { &mut self.jit,
        label:
            pushq rax;
        }
        self.save_registers();
        monoasm! { &mut self.jit,
            movq rax, (crate::codegen::jit_module::jit_write_barrier);
            call rax;
        }
        self.restore_registers();
        monoasm! { &mut self.jit,
            popq rax;
            ret;
        }

        // The ivar type check's out-of-line half (see the field doc): the
        // site pushed the value and the ivar id; rdi is the object.
        // [rsp]: saved rax (+192 after `save_registers`), then the return
        // address, the ivar id and the value.
        let label = self.ivar_ty_observe.clone();
        monoasm! { &mut self.jit,
        label:
            pushq rax;
        }
        self.save_registers();
        monoasm! { &mut self.jit,
            movq rsi, [rsp + 208];
            movq rdx, [rsp + 216];
            movq rax, (crate::ivar_ty::jit_ivar_ty_observe);
            call rax;
        }
        self.restore_registers();
        monoasm! { &mut self.jit,
            popq rax;
            ret;
        }

        self.gen_yield_block();
        self.gen_vm_bind_args();
        // The shared half of every recompile / salvage point (see the field
        // doc): the request is in rax. The site's rsp is 16-byte aligned and
        // the `call` that got here pushed 8 bytes, hence the extra 8.
        let label = self.recompile_thunk.clone();
        monoasm! { &mut self.jit,
        label:
            subq rsp, 8;
        }
        self.save_registers();
        monoasm! { &mut self.jit,
            movq rdi, r12;
            movq rsi, r14;
            movq rdx, rax;
            movq rax, (crate::codegen::compiler::jit_recompile_request);
            call rax;
        }
        self.restore_registers();
        monoasm! { &mut self.jit,
            addq rsp, 8;
            ret;
        }
    }

    ///
    /// Generate `vm_bind_args` (see the field doc). It is entered by a
    /// `call`, so the callee frame under construction is 8 bytes further
    /// from `rsp` than at the call site.
    ///
    fn gen_vm_bind_args(&mut self) {
        // The callee's `self` slot, and its block slot.
        const SELF: i32 = RSP_LOCAL_FRAME + LFP_SELF - 8;
        const BLOCK: i32 = RSP_LOCAL_FRAME + LFP_BLOCK - 8;
        let vm_bind_args = self.vm_bind_args.clone();
        let block = self.jit.label();
        let block_ok = self.jit.label();
        let copy = self.jit.label();
        let copy_loop = self.jit.label();
        let fill_head = self.jit.label();
        let fill_loop = self.jit.label();
        let bound = self.jit.label();
        let runtime = self.jit.label();
        monoasm! { &mut self.jit,
        vm_bind_args:
            cmpw r9, [r15 + (FUNCDATA_INL_MIN)];
            jb   block;
            cmpw r9, [r15 + (FUNCDATA_MAX)];
            ja   runtime;
            // A method or a native function: `None` up to the last
            // optional / keyword slot.
            movzxw rdi, [r15 + (FUNCDATA_INL_FILL)];
            xorq r8, r8;
        copy:
            // r9: the number of values to copy
            // rdi: the last slot to fill
            // r8: the value for the slots past the values
            movq [rsp - (BLOCK)], 0;
            negq rdi;
            movq rsi, r9;
            negq rsi;
            testq r9, r9;
            jeq  fill_head;
            negq r9;
        copy_loop:
            movq rax, [rdx + r9 * 8 + 8];
            movq [rsp + r9 * 8 - (SELF)], rax;
            addq r9, 1;
            jne  copy_loop;
        fill_head:
            cmpq rsi, rdi;
            jeq  bound;
        fill_loop:
            subq rsi, 1;
            movq [rsp + rsi * 8 - (SELF)], r8;
            cmpq rsi, rdi;
            jne  fill_loop;
        bound:
            xorq rax, rax;  // ZF <- 1
            ret;
        block:
            // A block (bit 2) with required parameters only (bit 4).
            andq rax, 0b1_0100;
            cmpq rax, 0b1_0100;
            jne  runtime;
            movzxw rdi, [r15 + (FUNCDATA_MIN)];
            // A lone value for several parameters may be an Array to
            // spread.
            cmpq r9, 1;
            jne  block_ok;
            cmpq rdi, 1;
            ja   runtime;
        block_ok:
            movq r8, (NIL_VALUE);
            cmpq r9, rdi;
            jbe  copy;
            // More values than parameters: the excess is dropped.
            movq r9, rdi;
            jmp  copy;
        runtime:
            testq rsp, rsp;  // ZF <- 0
            ret;
        }
    }

    ///
    /// Generate `yield_block` and `yield_proxy` (see the field docs): the
    /// block resolution `runtime::get_yield_data` does, for the two
    /// handlers that need nothing but loads — a Proc, and the block
    /// literal of a caller.
    ///
    /// The literal's frame is found as `Executor::get_block` and
    /// `resolve_block_target` find it: from the control frame of the
    /// frame the block was given to, `depth` control frames up. Its
    /// control frame's LFP slot is read, not a pointer kept from an
    /// earlier yield, because the frame moves to the heap when a Proc or
    /// a Binding captures it. A chain that ends first belongs to a fiber
    /// (the rest is the parent's), which is left to the helper.
    ///
    fn gen_yield_block(&mut self) {
        let yield_block = self.yield_block.clone();
        let yield_proxy = self.yield_proxy.clone();
        let home_loop = self.jit.label();
        let home = self.jit.label();
        let proc_ret = self.jit.label();
        let find = self.jit.label();
        let found = self.jit.label();
        let hop = self.jit.label();
        let fail = self.jit.label();
        monoasm! { &mut self.jit,
        yield_block:
            movq rdi, r14;
        home_loop:
            movq rax, [rdi - (LFP_OUTER)];
            testq rax, rax;
            jz   home;
            movq rdi, rax;
            jmp  home_loop;
        home:
            movq rax, [rdi - (LFP_BLOCK)];
            testq rax, 0b1;
            jnz  yield_proxy;
            testq rax, rax;
            jz   fail;
            testq rax, 0b111;
            jnz  fail;
            cmpb [rax + (RVALUE_OFFSET_TY)], (ObjTy::PROC.get());
            jne  fail;
            // A Proc: its own outer frame (0: not answered) and FuncId.
            movl rdx, [rax + (PROC_FUNCID_OFFSET)];
            movq rax, [rax + (PROC_OUTER_OFFSET)];
            cmpl rdx, (SYMBOL_TO_PROC_BODY_FUNCID.get());
            jne  proc_ret;
            xorq rdx, rdx;
        proc_ret:
            ret;
        yield_proxy:
            movq rsi, [rbx + (EXECUTOR_CFP)];
        find:
            cmpq rdi, [rsi - (CFP_LFP)];
            jeq  found;
            movq rsi, [rsi];
            testq rsi, rsi;
            jnz  find;
        fail:
            xorq rax, rax;
            ret;
        found:
            movq rcx, rax;
            shrq rcx, 1;
            andq rcx, 0xffff;
            jz   fail;
        hop:
            movq rsi, [rsi];
            testq rsi, rsi;
            jz   fail;
            subq rcx, 1;
            jnz  hop;
            movq rdx, rax;
            shrq rdx, 17;
            movq rax, [rsi - (CFP_LFP)];
            ret;
        }
    }

    ///
    /// Dump stack trace and go panic.
    ///
    /// #### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    pub(in crate::codegen) fn gen_entry_panic(&mut self, label: DestLabel) {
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
    }
    ///
    /// Convert f64 to Value.
    ///
    /// ### in
    /// - xmm0: f64
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - rcx
    ///
    pub(in crate::codegen) fn gen_f64_to_val(&mut self, label: DestLabel) {
        let normal = self.label();
        let heap_alloc = self.label();
        monoasm! {&mut self.jit,
        label:
            // Only +0.0 (all bits clear) has the FLOAT_ZERO encoding. -0.0
            // compares equal to 0.0, so the test must be on the bits: it
            // falls through to the exponent check, fails it and is
            // heap-allocated with its sign kept, as `Value::float` does.
            vmovq rax, xmm0;
            testq rax, rax;
            jne normal;
            movq rax, (FLOAT_ZERO);
            ret;
        normal:
            movq rcx, rax;
            shrq rcx, 60;
            addl rcx, 1;
            andl rcx, 6;
            cmpl rcx, 4;
            jne heap_alloc;
            rolq rax, 3;
            andq rax, (-4);
            orq rax, 2;
            ret;
        heap_alloc:
        // The caller may hold values in any of these: rdi for
        // log_deoptimize and the inline generators (`Array#<<` loads its
        // receiver before it boxes the argument), r8-r11 for the slots the
        // GP allocator keeps in registers (`GP_ALLOC_SET`).
            subq rsp, 168;
            movq [rsp + 160], r11;
            movq [rsp + 152], r10;
            movq [rsp + 144], r9;
            movq [rsp + 136], r8;
            movq [rsp + 128], rdx;
            movq [rsp + 120], rsi;
            movq [rsp + 112], rdi;
            vmovq [rsp + 104], xmm15;
            vmovq [rsp + 96], xmm14;
            vmovq [rsp + 88], xmm13;
            vmovq [rsp + 80], xmm12;
            vmovq [rsp + 72], xmm11;
            vmovq [rsp + 64], xmm10;
            vmovq [rsp + 56], xmm9;
            vmovq [rsp + 48], xmm8;
            vmovq [rsp + 40], xmm7;
            vmovq [rsp + 32], xmm6;
            vmovq [rsp + 24], xmm5;
            vmovq [rsp + 16], xmm4;
            vmovq [rsp + 8], xmm3;
            vmovq [rsp + 0], xmm2;
            movq rax, (Value::float_heap);
            call rax;
            vmovq xmm2, [rsp + 0];
            vmovq xmm3, [rsp + 8];
            vmovq xmm4, [rsp + 16];
            vmovq xmm5, [rsp + 24];
            vmovq xmm6, [rsp + 32];
            vmovq xmm7, [rsp + 40];
            vmovq xmm8, [rsp + 48];
            vmovq xmm9, [rsp + 56];
            vmovq xmm10, [rsp + 64];
            vmovq xmm11, [rsp + 72];
            vmovq xmm12, [rsp + 80];
            vmovq xmm13, [rsp + 88];
            vmovq xmm14, [rsp + 96];
            vmovq xmm15, [rsp + 104];
            movq rdi, [rsp + 112];
            movq rsi, [rsp + 120];
            movq rdx, [rsp + 128];
            movq r8, [rsp + 136];
            movq r9, [rsp + 144];
            movq r10, [rsp + 152];
            movq r11, [rsp + 160];
            addq rsp, 168;
            ret;
        }
    }
    ///
    /// Execute GC.
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    /// ### out
    /// - rax: None if Interrupt is thrown.
    ///
    /// ### destroy
    /// - rax, rcx
    /// - stack
    ///
    /// Emit the GC poll. `write_back` emits any register write-back into the
    /// cold (page-1) path before the GC call; the VM passes a no-op, the JIT
    /// passes the spill write-back. Taking a closure keeps the JIT-only
    /// `WriteBack` type out of this VM-tier helper's signature.
    ///
    /// `deopt` is the compiled poll's exit for `executor::POLL_DEOPT`
    /// (the frame's body was evicted while it waited at the poll, or a
    /// trap command waits for the frame to be an interpreter frame), with
    /// the poll's instruction; the VM passes `None` and ignores that
    /// answer, its frame being an interpreter frame already.
    pub(in crate::codegen) fn execute_gc_inner(
        &mut self,
        error: &DestLabel,
        deopt: Option<(&DestLabel, BytecodePtr)>,
        write_back: impl FnOnce(&mut Self),
    ) {
        let poll_flag = self.poll_flag.clone();
        let gc = self.jit.label();
        let exit = self.jit.label();
        let exec_gc = self.exec_gc.clone();
        assert_eq!(0, self.jit.get_page());
        // Any armed lane (GC / preempt / signal) sends the poll through
        // `execute_gc`; the hot path is one fused compare-and-branch.
        monoasm! { &mut self.jit,
            cmpl [rip + poll_flag], 0;
            jne  gc;
        exit:
        };
        self.jit.select_page(1);
        self.jit.bind_label(gc);
        write_back(self);
        // `executor::PollSite`, in rax for the `exec_gc` stub: the poll's
        // instruction, tagged with `POLL_SITE_COMPILED` by a compiled
        // poll.
        if let Some((_, site)) = deopt {
            let site = site.as_ptr() as u64 | executor::POLL_SITE_COMPILED as u64;
            monoasm! { &mut self.jit,
                movq rax, (site);
            }
        } else {
            monoasm! { &mut self.jit,
                lea  rax, [r13 - 16];
            }
        }
        monoasm! { &mut self.jit,
            call exec_gc;
            testq rax, rax;
            jeq  error;
        }
        if let Some((deopt, _)) = deopt {
            let poll_deopt = Value::integer(executor::POLL_DEOPT).id() as i32;
            monoasm! { &mut self.jit,
                cmpq rax, (poll_deopt);
                jne  exit;
                movq rdi, (Value::symbol_from_str("_poll_evicted").id());
                jmp  deopt;
            }
        } else {
            // A trap command the poll ran is an `eval` in this frame, and
            // what it made (a Proc, a Binding) may have moved the frame
            // to the heap.
            self.restore_lfp();
            monoasm! { &mut self.jit,
                jmp  exit;
            }
        }
        self.jit.select_page(0);
    }

    ///
    /// Save caller-save registers (except rax) in stack.
    ///
    pub(in crate::codegen) fn save_registers(&mut self) {
        monoasm! { &mut self.jit,
            subq rsp, 192;
            //movq [rsp + 176], rax;
            movq [rsp + 168], r11;
            movq [rsp + 160], r10;
            movq [rsp + 152], r9;
            movq [rsp + 144], r8;
            movq [rsp + 136], rcx;
            movq [rsp + 128], rdx;
            movq [rsp + 120], rsi;
            movq [rsp + 112], rdi;
            vmovq [rsp + 104], xmm15;
            vmovq [rsp + 96], xmm14;
            vmovq [rsp + 88], xmm13;
            vmovq [rsp + 80], xmm12;
            vmovq [rsp + 72], xmm11;
            vmovq [rsp + 64], xmm10;
            vmovq [rsp + 56], xmm9;
            vmovq [rsp + 48], xmm8;
            vmovq [rsp + 40], xmm7;
            vmovq [rsp + 32], xmm6;
            vmovq [rsp + 24], xmm5;
            vmovq [rsp + 16], xmm4;
            vmovq [rsp + 8], xmm3;
            vmovq [rsp + 0], xmm2;
        }
    }

    ///
    /// Restore caller-save registers (except rax) from stack.
    ///
    pub(in crate::codegen) fn restore_registers(&mut self) {
        monoasm! { &mut self.jit,
            vmovq xmm2, [rsp + 0];
            vmovq xmm3, [rsp + 8];
            vmovq xmm4, [rsp + 16];
            vmovq xmm5, [rsp + 24];
            vmovq xmm6, [rsp + 32];
            vmovq xmm7, [rsp + 40];
            vmovq xmm8, [rsp + 48];
            vmovq xmm9, [rsp + 56];
            vmovq xmm10, [rsp + 64];
            vmovq xmm11, [rsp + 72];
            vmovq xmm12, [rsp + 80];
            vmovq xmm13, [rsp + 88];
            vmovq xmm14, [rsp + 96];
            vmovq xmm15, [rsp + 104];
            movq rdi, [rsp + 112];
            movq rsi, [rsp + 120];
            movq rdx, [rsp + 128];
            movq rcx, [rsp + 136];
            movq r8, [rsp + 144];
            movq r9, [rsp + 152];
            movq r10, [rsp + 160];
            movq r11, [rsp + 168];
            //movq rax, [rsp + 176];
            addq rsp, 192;
        }
    }

    ///
    /// Test whether the current local frame has been "captured" —
    /// either already promoted to heap (bit 7 `on_heap`) or still at
    /// its stack address but content has been moved to heap with a
    /// tombstone (bit 3 `invalidated`). Both cases violate the JIT's
    /// stack-layout assumptions for register-cached locals / the
    /// specialised rbp-relative outer access and require a deopt.
    ///
    /// The `invalidated` case arises when a method call (often an
    /// inlined wrapper like the Ruby `Integer#downto`) promotes an
    /// ancestor frame via `move_frame_to_heap` but JIT-inlined code
    /// never does a `pop_frame` to reload r14 from the updated
    /// `cfp.lfp` slot. The tombstone bit lets the guard catch that
    /// case too.
    ///
    /// if the frame is captured, jump to *label*.
    ///
    pub(in crate::codegen) fn branch_if_captured(&mut self, label: &DestLabel) {
        let kind = LFP_META - META_KIND as i32 + crate::codegen::jitgen::fdisp();
        monoasm! { &mut self.jit,
            testb [r14 - (kind)], (0b1000_1000_u8 as i8);
            jnz label;
        }
    }
    ///
    /// Fetch instruction and dispatch.
    ///
    /// ### in
    /// - r13: BcPc
    ///
    /// ### destroy
    /// - rax, r15
    ///
    pub(in crate::codegen) fn fetch_and_dispatch(&mut self) {
        monoasm! { &mut self.jit,
            movq r15, (self.dispatch.as_ptr());
            movzxb rax, [r13 + (OPECODE)]; // rax <- :0
            addq r13, 16;
            jmp [r15 + rax * 8];
        };
    }
    /// Set outer and self for block.
    ///
    /// ### in
    /// - rax: outer_lfp
    ///
    /// ### destroy
    /// - rsi
    ///
    pub(in crate::codegen) fn set_block_self_outer(&mut self) {
        self.set_block_outer();
        monoasm! { &mut self.jit,
            // set self
            movq rsi, [rax - (LFP_SELF)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rsi;
        };
    }

    /// Set outer for block.
    ///
    /// ### in
    /// - rax: outer_lfp
    ///
    pub(in crate::codegen) fn set_block_outer(&mut self) {
        monoasm! { &mut self.jit,
            // set outer
            movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], rax;
            // Block frames walk the outer chain to the LEP for `$~`;
            // their SVAR slot has a `ScopeWord` or, as here, zero for
            // none.
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
        };
    }

    /// Set outer.
    pub(in crate::codegen) fn set_method_outer(&mut self) {
        monoasm! { &mut self.jit,
            movq [rsp - (RSP_LOCAL_FRAME + LFP_OUTER)], 0;
            // Method-introducing frame: own SVAR slot starts unset
            // (zero = "no MatchData captured").
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
        };
    }

    ///
    /// Set lfp(r14) for callee.
    ///
    /// the local frame MUST BE on the stack.
    ///
    /// This, `push_frame`, `pop_frame` and `restore_lfp` are also what a
    /// leaf builtin call made from a frameless window uses (`emit_call`):
    /// the callee's frame is addressed from rsp, and rbp / r14 are the host
    /// frame's there (the window is a displacement, `fdisp`), so the code
    /// is the same with a window open. The other call sequences below
    /// (`call_funcdata`, the invokers, `generic_handle_arguments`) pass
    /// r14 as the caller's LFP and stay out of frameless bodies.
    pub(in crate::codegen) fn set_lfp(&mut self) {
        monoasm!( &mut self.jit,
            // set lfp
            lea  r14, [rsp - (RSP_LOCAL_FRAME)];
            movq [rsp - (RSP_CFP + CFP_LFP)], r14;
        );
    }

    /// Push control frame and set outer.
    ///
    /// ### destroy
    /// - rdi, rsi
    ///
    pub(in crate::codegen) fn push_frame(&mut self) {
        monoasm!( &mut self.jit,
            // push cfp
            movq rdi, [rbx + (EXECUTOR_CFP)];
            lea  rsi, [rsp - (RSP_CFP)];
            movq [rsi], rdi;
            movq [rbx + (EXECUTOR_CFP)], rsi;
        );
    }

    pub(in crate::codegen) fn restore_lfp(&mut self) {
        monoasm!( &mut self.jit,
            // restore lfp
            movq r14, [rbp - (BP_CFP + CFP_LFP)];
        );
    }

    /// Pop control frame
    pub(in crate::codegen) fn pop_frame(&mut self) {
        monoasm!( &mut self.jit,
            // pop cfp
            lea  r14, [rbp - (BP_CFP)];
            movq [rbx + (EXECUTOR_CFP)], r14;
        );
        self.restore_lfp();
    }

    ///
    /// Get FuncData.
    ///
    /// ### in
    /// - r12: &Globals
    /// - rdx: FuncId
    ///
    /// ### out
    /// - r15: &FuncData
    ///
    pub(in crate::codegen) fn get_func_data(&mut self) {
        monoasm! { &mut self.jit,
            movl rdx, rdx;
            // assumes size_of::<FuncInfo>() is 64,
            shlq rdx, 6;
            addq rdx, [r12 + (GLOBALS_FUNCINFO)];
            lea  r15, [rdx + (FUNCINFO_DATA)];
        };
    }

    ///
    /// Get the two return registers of `get_yield_data`.
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &Globals
    ///
    /// ### out
    /// - rax: outer_lfp: Option<LFP>
    /// - rdx: zero-extended FuncId, or zero for a Symbol block
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(in crate::codegen) fn get_proc_data(&mut self) {
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::get_yield_data);
            call rax;
        }
        self.resolve_invalidated_outer(GP::Rax);
    }

    ///
    /// If the outer LFP in `R(reg)` points at a stack frame whose
    /// content has already been copied to heap by `move_frame_to_heap`
    /// (flagged `invalidated` on the tombstone), forward the pointer
    /// to the live heap copy via the owning CFP's LFP slot.
    ///
    /// - `invalidated` bit = bit 3 of the `kind` byte in Meta; `kind`
    ///   lives at `lfp - (LFP_META - META_KIND)` = `lfp - 1`.
    /// - the LFP's CFP is at `lfp + 16`, and `cfp.lfp` slot is at
    ///   `cfp - 8` = `lfp + 8`. Reading 8 bytes there gives the heap
    ///   pointer that `cfp.set_lfp(heap)` stored at promotion time.
    ///
    /// Emits 3 instructions + 1 conditional branch on the happy
    /// (not-invalidated) path.
    pub(in crate::codegen) fn resolve_invalidated_outer(&mut self, reg: GP) {
        let skip = self.jit.label();
        monoasm! { &mut self.jit,
            // Skip if outer is NULL (e.g. `get_yield_data` returned
            // the default YieldData on a no-block-given error). The
            // ASM callers handle that via a subsequent error check,
            // but we must not dereference a null lfp here.
            testq R(reg as _), R(reg as _);
            jz   skip;
            testb [R(reg as _) - 1], (0b0000_1000_u8 as i8);
            jz   skip;
            movq R(reg as _), [R(reg as _) + 8];
        skip:
        }
    }

    ///
    /// ### in
    /// - r15: &FuncData
    ///
    pub(in crate::codegen) fn call_funcdata(&mut self) -> CodePtr {
        debug_assert_eq!(0, crate::codegen::jitgen::fdisp(), "a frameless body makes no call");
        self.push_frame();
        self.set_lfp();
        monoasm! { &mut self.jit,
            // set call site bc ptr in rcx for with_pc builtins (r13 = InlineCache = call_site + 16)
            lea  rcx, [r13 - 16];
            // set pc
            movq r13, [r15 + (FUNCDATA_PC)];
            call [r15 + (FUNCDATA_CODEPTR)];    // CALL_SITE
        }
        let return_addr = self.jit.get_current_address();
        self.pop_frame();
        return_addr
    }

    ///
    /// Invoke the function.
    ///
    /// There is no call site here: a with-pc builtin gets
    /// `BytecodePtr::no_call_site`.
    ///
    /// ### in
    /// - r15: &FuncData
    ///
    /// ### out
    /// - rax: return value
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(in crate::codegen) fn call_invoker(&mut self) {
        debug_assert_eq!(0, crate::codegen::jitgen::fdisp(), "a frameless body makes no call");
        self.push_frame();
        self.set_lfp();
        monoasm! { &mut self.jit,
            movq rcx, (BytecodePtr::no_call_site().as_ptr());
            // r15 : &FuncData
            // set pc
            movq r13, [r15 + (FUNCDATA_PC)];
            call [r15 + (FUNCDATA_CODEPTR)];    // CALL_SITE
            movq rdi, [rsp - (RSP_CFP)];
            movq [rbx + (EXECUTOR_CFP)], rdi;
        };
    }

    ///
    /// Invoke the function.
    ///
    /// ### in
    /// - r15: &FuncData
    /// - r14: callee's Lfp
    ///
    /// ### out
    /// - rax: return value
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(in crate::codegen) fn call_invoker_with_binding(&mut self) {
        debug_assert_eq!(0, crate::codegen::jitgen::fdisp(), "a frameless body makes no call");
        self.push_frame();
        monoasm! { &mut self.jit,
            // set lfp
            movq [rsp - (RSP_CFP + CFP_LFP)], r14;
            movq rcx, (BytecodePtr::no_call_site().as_ptr());
            // r15 : &FuncData
            // set pc
            movq r13, [r15 + (FUNCDATA_PC)];
            call [r15 + (FUNCDATA_CODEPTR)];    // CALL_SITE
            movq rdi, [rsp - (RSP_CFP)];
            movq [rbx + (EXECUTOR_CFP)], rdi;
        };
    }

    pub(in crate::codegen) fn push_callee_save(&mut self) {
        monoasm! { &mut self.jit,
            pushq r15;
            pushq r14;
            pushq r13;
            pushq r12;
            pushq rbx;
            pushq rbp;
        };
    }

    pub(in crate::codegen) fn pop_callee_save(&mut self) {
        monoasm! { &mut self.jit,
            popq rbp;
            popq rbx;
            popq r12;
            popq r13;
            popq r14;
            popq r15;
        };
    }

    ///
    /// Push stack offset for callee.
    ///
    /// ### in
    /// - r15: &FuncData
    ///
    /// ### destoroy
    /// - rdi
    ///
    pub(in crate::codegen) fn push_stack_offset(&mut self) {
        monoasm! { &mut self.jit,
            movzxw rdi, [r15 + (FUNCDATA_OFS)];
            shlq rdi, 4;
            addq rdi, 8;
            subq rsp, rdi;
            pushq rdi;
        }
    }

    ///
    /// Pop stack offset for callee.
    ///
    /// ### destoroy
    /// - rdi
    ///
    pub(in crate::codegen) fn pop_stack_offset(&mut self) {
        monoasm! { &mut self.jit,
            popq rdi;
            addq rsp, rdi;
        }
    }

    ///
    /// Execute GC. (for interpreter)
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    /// - r13: PC + 1
    /// - r14: LFP
    ///
    /// ### out
    /// - rax: None if Interrupt is thrown.
    ///
    /// ### destroy
    /// - rax
    /// - stack
    ///
    pub(in crate::codegen) fn vm_execute_gc(&mut self) {
        let raise = self.entry_raise.clone();
        self.execute_gc_inner(&raise, None, |_| {});
    }

    ///
    /// Check stack overflow.
    ///
    /// raise StackOverFlow error if the stack pointer is below the stack limit.
    ///
    pub(in crate::codegen) fn vm_check_stack(&mut self) {
        let overflow = self.vm_stack_overflow.clone();
        monoasm! { &mut self.jit,
            cmpq rsp, [rbx + (EXECUTOR_STACK_LIMIT)];
            jle overflow;
        };
    }

}
