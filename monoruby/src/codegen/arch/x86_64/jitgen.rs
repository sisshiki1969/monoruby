//! The x86-64 half of the JIT driver (`codegen/jitgen.rs`): the emission
//! helpers the arch-neutral driver and the x86-64 `compile` / `guard`
//! backends call (frame-relative slot addressing, write-back and
//! materialization of virtual values, side exits and recompile hooks,
//! inline-frame shifts, error handling and the chain-deopt replay stub).
//! The aarch64 counterparts live in `arch/aarch64/compile/mod.rs`.

use super::*;

/// `conv` for the frame being emitted: `[r14 - jconv(slot)]`.
pub(crate) fn jconv(reg: SlotId) -> i32 {
    conv(reg) + fdisp()
}

/// `rbp_local` for the frame being emitted: `[rbp - jrbp_local(slot)]`.
pub(crate) fn jrbp_local(reg: SlotId) -> i32 {
    rbp_local(reg) + fdisp()
}

impl Codegen {
    /// `reg <- ` the LFP of the frame being emitted: r14, less the frame
    /// displacement inside a frameless body that left r14 alone (`fdisp`).
    pub(in crate::codegen) fn lfp_into(&mut self, reg: GP) {
        let disp = fdisp();
        if disp == 0 {
            monoasm! { &mut self.jit, movq R(reg as _), r14; }
        } else {
            monoasm! { &mut self.jit, lea R(reg as _), [r14 - (disp)]; }
        }
    }

    /// Enter an inline callee's window, *delta* below the frame being
    /// emitted: rbp / r14 stay where they are, and the body is emitted
    /// with the frame displacement grown by *delta* (`fdisp`), so every
    /// frame-relative access of it lands in the window.
    pub(super) fn inline_frame_enter(&mut self, delta: i32) {
        set_fdisp(fdisp() + delta);
    }

    /// Leave the window `inline_frame_enter` entered.
    pub(super) fn inline_frame_leave(&mut self, delta: i32) {
        set_fdisp(fdisp() - delta);
    }

    /// Move the native frame pointer and the LFP down into an inline
    /// callee's window (for real: a materializing exit).
    pub(super) fn inline_frame_shift(&mut self, delta: i32) {
        monoasm! { &mut self.jit,
            subq rbp, (delta);
            subq r14, (delta);
        }
    }

    pub(super) fn inline_frame_unshift(&mut self, delta: i32) {
        monoasm! { &mut self.jit,
            addq rbp, (delta);
            addq r14, (delta);
        }
    }

    pub(super) fn inline_fpr_restore(&mut self, using_fpr: UsingFpr) {
        self.fpr_restore(using_fpr);
    }

    /// The cold way out of an inline body: bring the caller's fprs back
    /// and take the caller's deopt (rbp / r14 never moved). On the cold
    /// page, so the hot path falls straight through to *cont*.
    pub(super) fn inline_redo_trampoline(
        &mut self,
        redo: DestLabel,
        _delta: i32,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
        _cont: &DestLabel,
    ) {
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        self.jit.bind_label(redo);
        self.inline_fpr_restore(using_fpr);
        monoasm! { &mut self.jit,
            jmp deopt;
        }
        self.jit.select_page(0);
    }

    /// `LInst::InlineRet`: leave the inline callee's body for the
    /// continuation of the `InlineCall` running it.
    pub(in crate::codegen) fn emit_inline_ret(&mut self) {
        let done = self
            .inline_ctx
            .last()
            .expect("InlineRet outside an inline body")
            .done
            .clone();
        monoasm! { &mut self.jit,
            jmp done;
        }
    }
}

macro_rules! store_reg {
    ($reg: ident) => {
        paste! {
            ///
            /// store $reg to *reg*
            ///
            pub(crate) fn [<store_ $reg>](&mut self, reg: impl Into<Option<SlotId>>) {
                let reg = reg.into();
                if let Some(reg) = reg {
                    monoasm!{ &mut self.jit,
                        movq [rbp - (jrbp_local(reg))], $reg;
                    }
                }
            }
        }
    };
}

macro_rules! load_reg {
    ($reg: ident) => {
        paste! {
            ///
            /// load *reg* to $reg
            ///
            pub(crate) fn [<load_ $reg>](&mut self, reg: SlotId) {
                monoasm!( &mut self.jit,
                    movq $reg, [rbp - (jrbp_local(reg))];
                );
            }
        }
    };
}

impl JitModule {
    store_reg!(rax);
    load_reg!(rdi);
    load_reg!(rsi);
    load_reg!(rdx);
    load_reg!(rcx);

    pub(crate) fn fpr_save(&mut self, using_fpr: UsingFpr) {
        self.fpr_save_with_cont(using_fpr, false);
    }

    ///
    /// Save floating point registers in use.
    ///
    /// ### stack pointer adjustment
    /// - -`using_fpr`.offset()
    ///
    /// With `cont`, additionally reserve the 16-byte continuation
    /// frame at the bottom (`[rsp, rsp+16)` = the callee frame's
    /// CFP+16..+32 region) and place the xmm saves *above* it, so the
    /// call-site pc store (`ContFramePc`, `[rsp]`) and the callee
    /// never touch a live saved float.
    pub(crate) fn fpr_save_with_cont(&mut self, using_fpr: UsingFpr, cont: bool) {
        if using_fpr.not_any() && !cont {
            return;
        }
        let pad = if cont { CONTINUATION_FRAME_SIZE as i32 } else { 0 };
        let sp_offset = using_fpr.offset() + pad as usize;
        monoasm!( &mut self.jit,
            subq rsp, (sp_offset);
        );
        let mut i = 0;
        for (x, b) in using_fpr.iter().enumerate() {
            if *b {
                monoasm!( &mut self.jit,
                    vmovq [rsp + (pad + 8 * i)], xmm(x as u64 + 2);
                );
                i += 1;
            }
        }
    }

    pub(crate) fn fpr_restore(&mut self, using_fpr: UsingFpr) {
        self.fpr_restore_with_cont(using_fpr, false);
    }

    ///
    /// Restore floating point registers in use.
    ///
    pub(crate) fn fpr_restore_with_cont(&mut self, using_fpr: UsingFpr, cont: bool) {
        if using_fpr.not_any() && !cont {
            return;
        }
        let pad = if cont { CONTINUATION_FRAME_SIZE as i32 } else { 0 };
        let sp_offset = using_fpr.offset() + pad as usize;
        let mut i = 0;
        for (x, b) in using_fpr.iter().enumerate() {
            if *b {
                monoasm!( &mut self.jit,
                    vmovq xmm(x as u64 + 2), [rsp + (pad + 8 * i)];
                );
                i += 1;
            }
        }
        monoasm!( &mut self.jit,
            addq rsp, (sp_offset);
        );
    }

    ///
    /// Convert fpr to stack slots *v*. Spill-aware: when *fpr* is
    /// pool-resident the value is moved into xmm0 directly; when it
    /// is spilled it is loaded from `[rbp - spill_off]` into xmm0
    /// before the call to f64_to_val.
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - rcx
    ///
    pub(super) fn fpr_to_stack(&mut self, fpr: FPReg, v: &[SlotId], base: usize) {
        if v.is_empty() {
            return;
        }
        #[cfg(feature = "jit-debug")]
        eprintln!("      wb: {:?}->{:?}", fpr, v);
        self.load_fpr_into_xmm0(fpr, base);
        let f64_to_val = self.f64_to_val.clone();
        monoasm!( &mut self.jit,
            call f64_to_val;
        );
        for reg in v {
            self.store_rax(*reg);
        }
    }

    pub(super) fn fpr_to_stack2(&mut self, fpr: FPReg, v: &[SlotId], base: usize) {
        if v.is_empty() {
            return;
        }
        #[cfg(feature = "jit-debug")]
        eprintln!("      wb: {:?}->{:?}", fpr, v);
        self.load_fpr_into_xmm0(fpr, base);
        let f64_to_val = self.f64_to_val.clone();
        monoasm!( &mut self.jit,
            call f64_to_val;
        );
        for reg in v {
            monoasm! { &mut self.jit,
                movq [r14 - (jconv(*reg))], rax;
            }
        }
    }

    ///
    /// Move a `VirtFPReg` value into xmm0, choosing the cheapest
    /// instruction based on whether the operand is in the phys pool
    /// or a spill slot. Used by call-trampoline preludes (fpr_to_stack
    /// and CFunc_*) where the helper expects its argument in xmm0.
    ///
    pub(crate) fn load_fpr_into_xmm0(&mut self, fpr: FPReg, base: usize) {
        let pool = PHYS_FPR_POOL;
        if fpr.0 < pool {
            let p = fpr.0 as u64 + 2;
            monoasm!( &mut self.jit,
                vmovaps xmm0, xmm(p);
            );
        } else {
            let n = fpr.0 - pool;
            let off = (base as i32) - 24 + 8 * (n as i32) + fdisp();
            monoasm!( &mut self.jit,
                vmovq xmm0, [rbp - (off)];
            );
        }
    }

    ///
    /// Move a `VirtFPReg` value into xmm1 — the second SysV f64 arg
    /// register, used by CFunc_FF_F. Pool ids resolve to xmm2..xmm15
    /// so a Phys source never aliases xmm1.
    ///
    pub(crate) fn load_fpr_into_xmm1(&mut self, fpr: FPReg, base: usize) {
        let pool = PHYS_FPR_POOL;
        if fpr.0 < pool {
            let p = fpr.0 as u64 + 2;
            monoasm!( &mut self.jit,
                vmovaps xmm1, xmm(p);
            );
        } else {
            let n = fpr.0 - pool;
            let off = (base as i32) - 24 + 8 * (n as i32) + fdisp();
            monoasm!( &mut self.jit,
                vmovq xmm1, [rbp - (off)];
            );
        }
    }

    ///
    /// Store xmm0 (a C-call's f64 return value) into the destination
    /// `VirtFPReg`'s home — phys reg or spill slot.
    ///
    pub(crate) fn store_fpr_into_xmm(&mut self, fpr: FPReg, base: usize) {
        let pool = PHYS_FPR_POOL;
        if fpr.0 < pool {
            let p = fpr.0 as u64 + 2;
            monoasm!( &mut self.jit,
                vmovaps xmm(p), xmm0;
            );
        } else {
            let n = fpr.0 - pool;
            let off = (base as i32) - 24 + 8 * (n as i32) + fdisp();
            monoasm!( &mut self.jit,
                vmovq [rbp - (off)], xmm0;
            );
        }
    }

    ///
    /// Move Value *v* to stack slot *reg*.
    ///
    /// ### destroy
    /// - rax
    ///
    pub(super) fn literal_to_stack(&mut self, reg: SlotId, v: Value) {
        let i = v.id() as i64;
        if i32::try_from(i).is_ok() {
            monoasm! { &mut self.jit,
                movq [rbp - (jrbp_local(reg))], (v.id());
            }
        } else {
            monoasm! { self,
                movq rax, (v.id());
                movq [rbp - (jrbp_local(reg))], rax;
            }
        }
    }

    ///
    /// Move Value *v* to stack slot *reg*.
    ///
    /// ### destroy
    /// - rax
    ///
    pub(super) fn literal_to_stack2(&mut self, reg: SlotId, v: Value) {
        let i = v.id() as i64;
        if i32::try_from(i).is_ok() {
            monoasm! { &mut self.jit,
                movq [r14 - (jconv(reg))], (v.id());
            }
        } else {
            monoasm! { &mut self.jit,
                movq rax, (v.id());
                movq [r14 - (jconv(reg))], rax;
            }
        }
    }

    ///
    /// Deep copy *v* and store it to `rax`.
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(super) fn deepcopy_literal(&mut self, v: Value, using_fpr: UsingFpr) {
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
          movq rdi, (v.id());
          movq rax, (v.literal_copy_fn() as u64);
          call rax;
        );
        self.fpr_restore(using_fpr);
    }

    //
    // Test whether the current local frame is on the stack.
    //
    // if the frame is not on the heap, jump to *label*.
    //
    //fn branch_if_not_captured(&mut self, label: &DestLabel) {
    //    monoasm! { &mut self.jit,
    //        testb [r14 - (LFP_META - META_KIND)], (0b1000_0000_u8 as i8);
    //        jz label;
    //    }
    //}

    ///
    /// Generate a code which write back all fpr registers to corresponding stack slots.
    ///
    /// fprs are not deallocated.
    ///
    /// ### destroy
    ///
    /// - rax, rcx
    ///
    pub(in crate::codegen) fn gen_write_back(&mut self, wb: &WriteBack, base: usize) {
        // GP residents first: the fpr and literal stores below use rax as
        // scratch.
        for (reg, slot) in &wb.gp {
            monoasm! { &mut *self,
                movq [rbp - (jrbp_local(*slot))], R(*reg as _);
            }
        }
        for (fpr, v) in &wb.fpr {
            self.fpr_to_stack(*fpr, v, base);
        }
        for (v, slot) in &wb.literal {
            self.literal_to_stack(*slot, *v);
        }
        for slot in &wb.void {
            self.literal_to_stack(*slot, Value::nil());
        }
    }

    ///
    /// Generate a code which write back all fpr registers to corresponding stack slots for deopt.
    ///
    /// We must use r14-based addressing here, because the local frame can be on the heap just after returning from a method.
    ///
    /// fprs are not deallocated.
    ///
    /// ### destroy
    ///
    /// - rax, rcx
    ///
    pub(in crate::codegen) fn gen_write_back_for_deopt(&mut self, wb: &WriteBack, base: usize) {
        // GP residents first: the fpr and literal stores below use rax as
        // scratch.
        for (reg, slot) in &wb.gp {
            monoasm! { &mut *self,
                movq [r14 - (jconv(*slot))], R(*reg as _);
            }
        }
        for (fpr, v) in &wb.fpr {
            self.fpr_to_stack2(*fpr, v, base);
        }
        for (v, slot) in &wb.literal {
            self.literal_to_stack2(*slot, *v);
        }
        for slot in &wb.void {
            self.literal_to_stack2(*slot, Value::nil());
        }
        // K1: materialize deferred `**kwrest` Hashes (each helper call
        // may allocate; every not-yet-written deferred slot still
        // physically holds the `nil` the caller stored, so the frame
        // stays GC-consistent throughout).
        for (dst, table) in wb.forward_kwrest.clone() {
            self.gen_forward_kwrest_materialize(dst, &table);
        }
        // Elided allocations last of all: every slot is homed, so the frame
        // is GC-consistent across each allocating call, and an elided
        // object's own slot holds the `nil` of its `void` entry until its
        // turn.
        for (dst, src) in wb.virtual_obj.clone() {
            self.gen_virtual_materialize(dst, src);
        }
    }

    /// Perform an elided allocation at a side exit (`WriteBack::virtual_obj`).
    pub(super) fn gen_virtual_materialize(&mut self, dst: SlotId, src: VirtualSrc) {
        match src {
            VirtualSrc::Slots { src, len, .. } => {
                monoasm! { &mut self.jit,
                    lea  rdi, [r14 - (jconv(src))];
                    movq rsi, (len as usize);
                    movq rax, (runtime::create_array);
                    call rax;
                }
            }
            // The elements are in the caller's frame, which has not
            // returned (this frame is still running), reached through the
            // frame pointer this frame saved or the window offset. The
            // caller spilled them before the call, and its frame is on the
            // control-frame chain, so the allocation is GC-safe.
            VirtualSrc::CallerSlots { src, len, base } => {
                self.caller_slot_addr(base, src, GP::Rdi);
                monoasm! { &mut self.jit,
                    movq rsi, (len as usize);
                    movq rax, (runtime::create_array);
                    call rax;
                }
            }
            VirtualSrc::Literal(v) => {
                monoasm! { &mut self.jit,
                    movq rdi, (v.id());
                    movq rax, (Value::value_deep_copy);
                    call rax;
                }
            }
            VirtualSrc::Range {
                start,
                end,
                exclude_end,
            } => {
                self.load_range_end(GP::Rdi, start);
                self.load_range_end(GP::Rsi, end);
                monoasm! { &mut self.jit,
                    movl rdx, (exclude_end as u32);
                    movq rax, (runtime::create_range);
                    call rax;
                }
            }
        }
        monoasm! { &mut self.jit,
            movq [r14 - (jconv(dst))], rax;
        }
    }

    /// `reg <- the endpoint`: its constant, or the frame slot holding it.
    pub(crate) fn load_range_end(&mut self, reg: GP, end: RangeEnd) {
        match end {
            RangeEnd::Const(v) => {
                monoasm! { &mut self.jit,
                    movq R(reg as _), (v.id());
                }
            }
            RangeEnd::Slot(slot) => {
                monoasm! { &mut self.jit,
                    movq R(reg as _), [r14 - (jconv(slot))];
                }
            }
        }
    }

    /// K1: rebuild a deferred `**kwrest` Hash from the caller's kw
    /// slots and store it into `dst` (the trampoline's kwrest local).
    /// Same caller addressing as `caller_slot_addr` (`SavedFp`); the
    /// caller `Lfp` handed to `correct_rest_kw` is derived from the
    /// saved caller rbp (`lfp == rbp - RBP_LOCAL_FRAME` in every JIT
    /// frame).
    pub(super) fn gen_forward_kwrest_materialize(
        &mut self,
        dst: SlotId,
        table: &[(IdentId, SlotId)],
    ) {
        let data = self.const_align8();
        for (name, slot) in table {
            self.const_i32(name.get() as i32);
            self.const_i32(slot.0 as i32);
        }
        self.const_i32(0);
        self.const_i32(0);
        debug_assert_eq!(0, fdisp(), "a frameless body has no saved fp");
        monoasm! { self,
            movq rsi, [rbp];
            subq rsi, (RBP_LOCAL_FRAME);
            lea  rdi, [rip + data];
            movq rax, (runtime::correct_rest_kw);
            call rax;
            movq [r14 - (jconv(dst))], rax;
        }
    }

    ///
    /// Emit this call site's chain-deopt conversion as machine code, once,
    /// at compile time, and return its entry.
    ///
    /// This is the compiled form of the former Rust-side replay + the two
    /// frame stores that followed it: everything the conversion does is fixed when
    /// the site is compiled (which slots, which spill offsets, which
    /// literals, the continuation word), so a walk that reaches this frame
    /// has nothing left to decide — it calls here.
    ///
    /// ### calling convention
    /// - `rdi` — the *callee* frame's bp (the suspended call's own frame)
    /// - `rsi` — the *caller* frame's bp (the frame being converted)
    /// - `rdx` — the caller frame's `Lfp` (read from its CFP, so a frame
    ///   promoted to the heap is followed correctly)
    ///
    /// Clobbers the C caller-saved set; the walk passes nothing else live.
    ///
    pub(in crate::codegen) fn gen_chain_replay_stub(
        &mut self,
        replay: &ChainReplay,
        cont_stub: CodePtr,
    ) -> CodePtr {
        let entry = self.jit.get_current_address();
        let wb = replay.write_back_all();
        let base = replay.base();
        // Floats first: each is loaded from wherever the call left it and
        // boxed, exactly as the Rust-side replay did. A pool-resident
        // `FPReg` was spilled by the call's `FprSave` into the callee's save
        // area; the rest sit in the caller's own spill slots.
        for (fpr, slots) in wb.fpr_entries() {
            if slots.is_empty() {
                continue;
            }
            let i = replay.fpr_save_index(*fpr);
            match i {
                Some(i) => {
                    let off = 32 + 8 * i as i32;
                    monoasm! { &mut *self, vmovq xmm0, [rdi + (off)]; }
                }
                None => {
                    let off = (base as i32) - 24 + 8 * ((fpr.0 - PHYS_FPR_POOL) as i32);
                    monoasm! { &mut *self, vmovq xmm0, [rsi - (off)]; }
                }
            }
            // `f64_to_val` can allocate a heap Float, so keep the frame
            // pointers across it. Three pushes leave rsp 16-aligned for the
            // call: the stub was entered with rsp ≡ 8 (mod 16) and 24 bytes
            // of pushes bring it back to ≡ 0.
            let f64_to_val = self.f64_to_val.clone();
            monoasm! { &mut *self,
                pushq rdi;
                pushq rsi;
                pushq rdx;
                call  f64_to_val;
                popq  rdx;
                popq  rsi;
                popq  rdi;
            }
            for slot in slots {
                monoasm! { &mut *self, movq [rdx - (conv(*slot))], rax; }
            }
        }
        for (v, slot) in wb.literal_entries() {
            monoasm! { &mut self.jit,
                movq rax, (v.id());
                movq [rdx - (conv(*slot))], rax;
            }
        }
        for slot in wb.void_entries() {
            monoasm! { &mut *self,
                movq rax, (Value::nil().id());
                movq [rdx - (conv(*slot))], rax;
            }
        }
        debug_assert!(wb.gp_is_empty());
        // Elided allocations and deferred kwrest last, so the literal
        // stores above have already homed each `dst` and the frame stays
        // GC-consistent across the allocating calls. An elided object in a
        // suspended frame is one a specialized callee was handed in a
        // parameter (`doc/escape_analysis.md` §6): its un-built rest
        // `Array` or an elided literal with elements in the frame's *own*
        // caller (`VirtualSrc::CallerSlots`, reached through the bp it
        // saved — `[rsi]`, matching `caller_slot_addr`'s `[rbp]`), a
        // literal template (`VirtualSrc::Literal`).
        for (dst, src) in wb.virtual_obj_entries() {
            monoasm! { &mut *self,
                pushq rdi;
                pushq rsi;
                pushq rdx;
            }
            match *src {
                VirtualSrc::CallerSlots { src, len, base } => {
                    match base {
                        SlotBase::SavedFp => {
                            monoasm! { &mut *self,
                                movq  rcx, [rsi];
                                lea   rdi, [rcx - (rbp_local(src))];
                            }
                        }
                        SlotBase::Window(delta) => {
                            monoasm! { &mut *self,
                                lea   rdi, [rdx + (delta - conv(src))];
                            }
                        }
                        SlotBase::Own => unreachable!(),
                    }
                    monoasm! { &mut *self,
                        movq  rsi, (len as usize);
                        movq  rax, (runtime::create_array);
                        call  rax;
                    }
                }
                VirtualSrc::Literal(v) => {
                    monoasm! { &mut *self,
                        movq  rdi, (v.id());
                        movq  rax, (Value::value_deep_copy);
                        call  rax;
                    }
                }
                // A temporary's object never lives across a call, and a
                // Range is never handed over.
                VirtualSrc::Slots { .. } | VirtualSrc::Range { .. } => unreachable!(),
            }
            monoasm! { &mut *self,
                popq  rdx;
                popq  rsi;
                popq  rdi;
                movq  [rdx - (conv(*dst))], rax;
            }
        }
        for (dst, table) in wb.forward_kwrest_entries() {
            // Same table-in-JIT-memory shape as
            // `gen_forward_kwrest_materialize`, terminated by a zero pair.
            let data = self.const_align8();
            for (name, slot) in table.iter() {
                self.const_i32(name.get() as i32);
                self.const_i32(slot.0 as i32);
            }
            self.const_i32(0);
            self.const_i32(0);
            monoasm! { &mut *self,
                pushq rdi;
                pushq rsi;
                pushq rdx;
                movq  rsi, [rsi];
                subq  rsi, (RBP_LOCAL_FRAME);
                lea   rdi, [rip + data];
                movq  rax, (runtime::correct_rest_kw);
                call  rax;
                popq  rdx;
                popq  rsi;
                popq  rdi;
                movq  [rdx - (conv(*dst))], rax;
            }
        }
        // The two frame stores the walk used to make itself: the per-site
        // continuation word into the callee's cont-frame pad (CFP+32 ==
        // callee_bp - BP_CFP + 32), and the callee's return address (the
        // slot above its saved bp) pointed at the shared VM stub.
        let cont = replay.cont_data();
        let pad_off = 32 - BP_CFP;
        monoasm! { &mut *self,
            movq rax, (cont);
            movq [rdi + (pad_off)], rax;
            movq rax, (cont_stub.as_ptr() as u64);
            movq [rdi + 8], rax;
            ret;
        }
        entry
    }

    /// `reg <- &slot`, *slot* addressed in the frame *base* names.
    pub(in crate::codegen) fn caller_slot_addr(&mut self, base: SlotBase, slot: SlotId, reg: GP) {
        match base {
            SlotBase::Own => {
                monoasm! { &mut self.jit,
                    lea  R(reg as _), [r14 - (jconv(slot))];
                }
            }
            // This frame established its own `rbp` (`init_func`'s
            // `pushq rbp; movq rbp, rsp`), so the caller's `rbp` is the
            // value saved at `[rbp]`, and the caller's slot is at
            // `[caller_rbp - rbp_local(slot)]`.
            SlotBase::SavedFp => {
                debug_assert_eq!(0, fdisp(), "a frameless body has no saved fp");
                monoasm! { &mut self.jit,
                    movq R(reg as _), [rbp];
                    lea  R(reg as _), [R(reg as _) - (rbp_local(slot))];
                }
            }
            // A frameless callee's lfp is the caller's shifted down by
            // `delta`, so the caller's slot is `delta` above.
            SlotBase::Window(delta) => {
                monoasm! { &mut self.jit,
                    lea  R(reg as _), [r14 + (delta - conv(slot) - fdisp())];
                }
            }
        }
    }
}

impl Codegen {
    pub(in crate::codegen) fn gen_handle_error(
        &mut self,
        pc: BytecodePtr,
        wb: WriteBack,
        entry: DestLabel,
        base: usize,
        chain: u32,
    ) {
        let raise = self.entry_raise();
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        entry:
        );
        self.gen_write_back_for_deopt(&wb, base);
        // Chain escalation (`doc/chain_deopt.md` §5 step 4): the raise may be
        // rescued *inside* this frame (resuming it in the interpreter) or
        // unwind through the suspended callers — either way this unit's own
        // suspended frames must be converted first. `chain` is how many
        // (this frame's depth in the compilation); frames below the unit's
        // root keep their compiled error handling, which is what a
        // root-frame raise has always done. The write-back has run, so the
        // frame is fully homed for the walk.
        if chain != 0 {
            monoasm!( &mut self.jit,
                movq rdi, rbx;
                movl rsi, (chain);
                movq rax, (runtime::chain_deopt);
                call rax;
            );
        }
        monoasm!( &mut self.jit,
            movq r13, ((pc + 1).as_ptr());
            jmp  raise;
        );
        self.jit.select_page(0);
    }

    ///
    /// Get *DestLabel* for fallback to interpreter by deoptimization.
    ///
    /// ### in
    /// - rdi: deopt-reason:Value
    ///
    pub(in crate::codegen) fn gen_deopt_with_label(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        entry: DestLabel,
        loop_jit_spill_bytes: usize,
        base: usize,
        chain: u32,
        #[cfg(feature = "deopt")] exit_id: u32,
    ) {
        self.side_exit_with_label(
            pc,
            wb,
            entry,
            false,
            None,
            loop_jit_spill_bytes,
            base,
            chain,
            #[cfg(feature = "deopt")]
            exit_id,
        )
    }

    ///
    /// Like `gen_deopt_with_label`, but after the deopt write-back
    /// (so all live Ruby values are on the LFP and GC-safe) and
    /// before falling back to the interpreter, recompile the
    /// method/loop with *reason* once a small miss counter is
    /// exhausted. Used for the receiver-class guard of
    /// monomorphic-compiled BinCmp sites so they flip to the
    /// non-deopting polymorphic path (Part B).
    ///
    pub(in crate::codegen) fn gen_recompile_deopt_with_label(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        reason: RecompileReason,
        target: RecompileTarget,
        entry: DestLabel,
        loop_jit_spill_bytes: usize,
        base: usize,
        chain: u32,
        #[cfg(feature = "deopt")] exit_id: u32,
    ) {
        self.side_exit_with_label(
            pc,
            wb,
            entry,
            false,
            Some((reason, target)),
            loop_jit_spill_bytes,
            base,
            chain,
            #[cfg(feature = "deopt")]
            exit_id,
        )
    }

    ///
    /// Get *DestLabel* for fallback to interpreter by immediate eviction.
    ///
    pub(in crate::codegen) fn gen_evict_with_label(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        entry: DestLabel,
        loop_jit_spill_bytes: usize,
        base: usize,
        #[cfg(feature = "deopt")] exit_id: u32,
    ) {
        // Evict handlers are only entered through a chain-wide eviction walk,
        // which converts (or patches) every suspended frame in one pass — no
        // per-handler escalation needed.
        self.side_exit_with_label(
            pc,
            wb,
            entry,
            true,
            None,
            loop_jit_spill_bytes,
            base,
            0,
            #[cfg(feature = "deopt")]
            exit_id,
        )
    }

    ///
    /// The counter-gated, one-shot recompile a `RecompileDeoptimize` exit
    /// runs before it leaves the compiled code (see `side_exit_with_label`).
    /// Falls through when it does not recompile, and after it did.
    ///
    pub(super) fn gen_recompile_hook(
        &mut self,
        pc: BytecodePtr,
        reason: RecompileReason,
        target: RecompileTarget,
    ) {
        let recompile_lbl = self.jit.label();
        let skip = self.jit.label();
        let counter = self.jit.data_i32(match target {
            RecompileTarget::Whole(_) => COUNT_DEOPT_RECOMPILE,
            RecompileTarget::Specialized(_) => COUNT_DEOPT_RECOMPILE_SPECIALIZED,
        });
        // `BecamePolymorphic` is checked, not assumed: recompile only
        // once the VM has actually stamped the site's POLY byte
        // (`opcode_sub`, op1 bits 63:56 — the interpreter sets it on an
        // operand/receiver *class* change). A miss the profile cannot
        // describe as a class change re-executes in the VM without
        // moving the byte, and a recompile against an unchanged profile
        // would reproduce the same guard: the activerecord
        // `out_of_range?` shape recompiled 8,756 times that way. With
        // the gate such a site just deopts plainly, byte-for-byte the
        // pre-heal behavior. (Binop/cmp ICs record a heap Integer under
        // the `BIGNUM_CLASS` tag, so a Bignum miss *is* a class change
        // there and heals into the dispatch; the gate still protects
        // the send-side exits, whose ICs class every Integer alike.)
        let poly_byte = pc.as_ptr() as usize + crate::bytecode::layout::OPCODE_SUB_BYTE as usize;
        if reason == RecompileReason::BecamePolymorphic {
            monoasm!( &mut self.jit,
                movq rax, (poly_byte);
                testb [rax], (crate::bytecode::OPCODE_SUB_POLY as i8);
                jeq  skip;
            );
        }
        // The site's own arithmetic exit is the only witness of its
        // overflow: stamp the site so the recompile compiles it in the
        // two-arm form (`compile_binary` 2a), and so it is never
        // converted to this exit again.
        if let Some(bit) = reason.site_stamp() {
            monoasm!( &mut self.jit,
                movq rax, (poly_byte);
                orb  [rax], (bit as i8);
            );
        }
        monoasm!( &mut self.jit,
            cmpl [rip + counter], 0;
            jle  skip;
            subl [rip + counter], 1;
            jne  skip;
        );
        match target {
            RecompileTarget::Whole(position) => {
                self.gen_recompile(position, recompile_lbl, reason, None)
            }
            RecompileTarget::Specialized(idx) => {
                self.gen_recompile_specialized(self.specialized_base + idx, recompile_lbl, reason)
            }
        }
        monoasm!( &mut self.jit,
        skip:
        );
    }

    ///
    /// The side exit of a frameless specialized callee (`AsmInfo::frameless`).
    ///
    /// The callee has no frame to write back into and nothing to resume:
    /// it leaves for the redo trampoline of the `InlineCall` running it
    /// (`Codegen::gen_inline_call`), which re-executes the whole call in
    /// the interpreter from the caller's frame. Sound because every such
    /// exit precedes the callee's first side effect. A recompile exit still
    /// runs its counter first, so a guard that keeps missing heals the unit
    /// as it would anywhere else.
    ///
    pub(in crate::codegen) fn gen_frameless_redo(
        &mut self,
        pc: BytecodePtr,
        entry: DestLabel,
        recompile: Option<(RecompileReason, RecompileTarget)>,
    ) {
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        self.jit.bind_label(entry);
        if let Some((reason, target)) = recompile {
            self.gen_recompile_hook(pc, reason, target);
        }
        let redo = self
            .inline_ctx
            .last()
            .expect("frameless redo outside an inline body")
            .redo
            .clone();
        monoasm!( &mut self.jit,
            jmp redo;
        );
        self.jit.select_page(0);
    }

    ///
    /// The side exit of a frameless specialized callee that cannot redo the
    /// call (`LSideExitKind::Materialize`): the callee has done something
    /// observable, so it is resumed in the interpreter where it is, in a
    /// frame of its own, and its callers are converted as a deopt converts
    /// a suspended chain (`doc/chain_deopt.md`).
    ///
    /// The window already has the layout of a frame
    /// (`JitContext::inline_window_delta`); what it lacks is written here:
    ///
    /// 1. the callee's write-back, like any deopt's (the frame pointer and
    ///    the LFP are the callee's: they are moved into its window first,
    ///    as the body addressed it through the frame displacement);
    /// 2. for every inline level, innermost first: the LFP header (outer
    ///    `0` — or, for a block run by a frameless `yield`, the home LFP
    ///    the yield site already stored —, the callee's meta, svar `0`,
    ///    the block the call site passed, `InlineCtx::block_handler`), the
    ///    control words
    ///    (prev cfp = the enclosing frame's, the lfp slot, the saved frame
    ///    pointer, the return address = the VM continuation stub, the
    ///    call-site pc, the continuation word with the result slot and the
    ///    resume advance — what a chain conversion stores for a suspended
    ///    call site), then the enclosing frame's registers (undo the
    ///    shift, bring its fprs back) and its write-back at the call
    ///    (`InlineCtx::replay`). The innermost frame becomes `Executor::cfp`;
    /// 3. with the framed caller's registers restored: the deopt log, the
    ///    chain walk for *its* callers (`chain` counts the materialized
    ///    frames too — the walk skips them by their VM return address —
    ///    and then the framed caller's depth in the unit), the recompile
    ///    hook;
    /// 4. the frame pointer and the LFP back to the callee's, and the VM
    ///    fetch at `pc` — or `entry_raise`, for an error exit.
    ///
    /// When the callee `ret`s in the interpreter it `leave`s its window and
    /// lands in the continuation stub, which stores its result into the
    /// enclosing frame's result slot and resumes that frame, interpreted,
    /// after the call: the stack pointer it leaves at is the enclosing
    /// frame's own VM depth, since the window sits exactly where the
    /// interpreter would have built the frame.
    ///
    pub(in crate::codegen) fn gen_frameless_materialize(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        entry: DestLabel,
        base: usize,
        chain: u32,
        recompile: Option<(RecompileReason, RecompileTarget)>,
        error: bool,
        #[cfg(feature = "deopt")] exit_id: u32,
    ) {
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        self.jit.bind_label(entry);
        // From here on the frames are real ones: move rbp / r14 to the
        // callee's window if the body left them where they were
        // (`gen_inline_call`), and address everything from there.
        let disp = set_fdisp(0);
        debug_assert_ne!(0, disp, "frameless materialize outside an inline body");
        self.inline_frame_shift(disp);
        self.gen_write_back_for_deopt(wb, base);
        let cont_stub = self.jit.get_label_address(&self.chain_cont_stub).as_ptr() as u64;
        let levels: Vec<(i32, UsingFpr, ChainReplay, u64, bool, u64, Option<i32>)> = self
            .inline_ctx
            .iter()
            .rev()
            .map(|ctx| {
                (
                    ctx.delta,
                    ctx.using_fpr,
                    ctx.replay.clone(),
                    ctx.meta,
                    ctx.block,
                    ctx.block_handler,
                    ctx.lazy_home,
                )
            })
            .collect();
        assert!(!levels.is_empty(), "frameless materialize outside an inline body");
        let mut total_delta = 0;
        for (i, (delta, using_fpr, replay, meta, block, block_handler, lazy_home)) in
            levels.into_iter().enumerate()
        {
            // The caller's residents were flushed before the window was
            // filled; the body has clobbered every register since.
            debug_assert!(replay.write_back_all().gp_is_empty());
            let site_pc = replay.pc().as_ptr() as u64;
            let cont_data = replay.cont_data();
            // LFP header. A block's outer is already in the window
            // (`InlineCtx::block`).
            if !block {
                monoasm! { &mut self.jit,
                    movq [r14 - (LFP_OUTER)], 0;
                }
            } else if let Some(up) = lazy_home {
                // The yield site left the home out of the window
                // (`InlineCtx::lazy_home`): its LFP as the outer, its
                // `self` as the block's.
                monoasm! { &mut self.jit,
                    lea  rax, [r14 + (up)];
                    movq [r14 - (LFP_OUTER)], rax;
                    movq rax, [rax - (LFP_SELF)];
                    movq [r14 - (LFP_SELF)], rax;
                }
            }
            monoasm! { &mut self.jit,
                movq rax, (meta);
                movq [r14 - (LFP_META)], rax;
                movq [r14 - (LFP_SVAR)], 0;
                movq rax, (block_handler);
                movq [r14 - (LFP_BLOCK)], rax;
                // Control frame: lfp, prev cfp.
                movq [rbp - (BP_CFP + CFP_LFP)], r14;
                lea  rax, [rbp + (delta - BP_CFP)];
                movq [rbp - (BP_CFP)], rax;
                // Continuation frame: saved frame pointer, return address,
                // call-site pc, continuation word.
                lea  rax, [rbp + (delta)];
                movq [rbp], rax;
                movq rax, (cont_stub);
                movq [rbp + 8], rax;
                movq rax, (site_pc);
                movq [rbp + 16], rax;
                movq rax, (cont_data);
                movq [rbp + 24], rax;
            }
            if i == 0 {
                monoasm! { &mut self.jit,
                    lea  rax, [rbp - (BP_CFP)];
                    movq [rbx + (EXECUTOR_CFP)], rax;
                }
            }
            self.inline_frame_unshift(delta);
            self.inline_fpr_restore(using_fpr);
            self.gen_write_back_for_deopt(replay.write_back_all(), replay.base());
            total_delta += delta;
        }
        monoasm!( &mut self.jit,
            movq r13, (pc.as_ptr());
        );
        // An error exit is no deopt: the framed one (`gen_handle_error`)
        // logs none either, and no exit is registered for it — its
        // `exit_id` is `u32::MAX`, which `movl` cannot encode (#2657).
        #[cfg(any(feature = "deopt", feature = "profile"))]
        if !error {
            monoasm!( &mut self.jit,
                movq rdi, rbx;
                movq rsi, r12;
                movq rdx, r13;
            );
            #[cfg(feature = "deopt")]
            monoasm!( &mut self.jit,
                movl rcx, (exit_id);
            );
            monoasm!( &mut self.jit,
                movq rax, (crate::globals::log_deoptimize);
                call rax;
            );
        }
        if chain != 0 {
            monoasm!( &mut self.jit,
                movq rdi, rbx;
                movl rsi, (chain);
                movq rax, (runtime::chain_deopt);
                call rax;
            );
        }
        // After the walk and with every frame homed, as in
        // `side_exit_with_label`: the recompile can run a GC.
        if let Some((reason, target)) = recompile {
            self.gen_recompile_hook(pc, reason, target);
        }
        self.inline_frame_shift(total_delta);
        if error {
            let raise = self.entry_raise();
            monoasm!( &mut self.jit,
                movq r13, ((pc + 1).as_ptr());
                jmp  raise;
            );
        } else {
            let fetch = self.vm_fetch();
            monoasm!( &mut self.jit,
                jmp fetch;
            );
        }
        self.jit.select_page(0);
        set_fdisp(disp);
    }

    ///
    /// Get *DestLabel* for fallback to interpreter.
    ///
    /// ### in
    /// - rdi: deopt-reason:Value
    ///
    pub(super) fn side_exit_with_label(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        entry: DestLabel,
        _is_evict: bool,
        recompile: Option<(RecompileReason, RecompileTarget)>,
        loop_jit_spill_bytes: usize,
        base: usize,
        chain: u32,
        #[cfg(feature = "deopt")] exit_id: u32,
    ) {
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        self.jit.bind_label(entry);
        // Deopt write-back FIRST, while the Loop-JIT rsp bump is still
        // in effect. The write-back boxes spilled floats with `call`s
        // (e.g. `f64_to_val`), and a `call` pushes its return address at
        // `[rsp-8]`. The bump is what keeps rsp *below* the spill region
        // (`[rbp - (base-24+8n)]`); if we undid it first, those pushed
        // return addresses would land on the very spill slots the
        // write-back is about to read, corrupting a live float (it would
        // box a code pointer back to the VM).
        self.gen_write_back_for_deopt(wb, base);
        // Now release the spill region that Loop JIT entry pinned rsp
        // below (see `AsmInst::LoopJitRspBump`). Method / specialized
        // JITs restore rsp implicitly via their `leave; ret` epilogue, so
        // the adjustment is Loop-specific. `loop_jit_spill_bytes` is `0`
        // for non-Loop frames or Loop frames without spill.
        //
        // This is not the inverse of the entry, which pins an absolute
        // depth rather than subtracting: adding the spill region back to
        // `rbp - (total - PROLOGUE_OVERHEAD)` lands at
        // `rbp - (base - PROLOGUE_OVERHEAD)` — the local area the VM's
        // `init_method` reserves — whichever producer built the frame.
        // Deliberate: the VM resumes here, and that is its own depth.
        if loop_jit_spill_bytes > 0 {
            monoasm!( &mut self.jit,
                addq rsp, (loop_jit_spill_bytes as i32);
            );
        }
        monoasm!( &mut self.jit,
            movq r13, (pc.as_ptr());
        );

        // The call site keeps its original position — after the write-back,
        // with nothing live in registers and the VM re-entry next. What the
        // guard was looking at no longer has to survive in a register to be
        // reported: its trampoline copied it into the `Executor` *before*
        // the write-back ran (see `jitgen::deopt_log`), which is what makes
        // the reported cause trustworthy now. Under `profile` alone the call
        // is byte-for-byte what it always was.
        #[cfg(any(feature = "deopt", feature = "profile"))]
        {
            let _ = _is_evict;
            let _ = &recompile;
            monoasm!( &mut self.jit,
                movq rdi, rbx;
                movq rsi, r12;
                movq rdx, r13;
            );
            #[cfg(feature = "deopt")]
            monoasm!( &mut self.jit,
                movl rcx, (exit_id);
            );
            monoasm!( &mut self.jit,
                movq rax, (crate::globals::log_deoptimize);
                call rax;
            );
        }
        // Chain escalation (`doc/chain_deopt.md` §5 step 4): convert this
        // compilation unit's `chain` suspended frames before this frame
        // resumes in the interpreter. Runs after the write-back (the frame is
        // fully homed in the LFP) and before the recompile hook / fetch.
        if chain != 0 {
            monoasm!( &mut self.jit,
                movq rdi, rbx;
                movl rsi, (chain);
                movq rax, (runtime::chain_deopt);
                call rax;
            );
        }
        // Part B: counter-gated, one-shot recompile. Emitted AFTER
        // the write-back above (LFP holds all live Ruby values, so a
        // GC inside `jit_recompile_loop` is safe) and BEFORE the
        // interpreter fallback. The counter lets the interpreter run
        // the generic op a few times first (so the VM has set the
        // site's POLY bit) before we recompile; once exhausted it
        // never recompiles again (monotone / one-shot).
        if let Some((reason, target)) = recompile {
            self.gen_recompile_hook(pc, reason, target);
        }
        let fetch = self.vm_fetch();
        monoasm!( &mut self.jit,
            jmp fetch;
        );
        self.jit.select_page(0);
    }
}

#[test]
fn float_test() {
    let r#gen = Codegen::new();

    let from_f64_entry = r#gen.jit.get_label_address(&r#gen.f64_to_val);
    let from_f64: fn(f64) -> Value = unsafe { std::mem::transmute(from_f64_entry.as_ptr()) };

    for lhs in [
        0.0,
        4.2,
        35354354354.2135365,
        -3535354345111.5696876565435432,
        f64::MAX,
        f64::MAX / 10.0,
        f64::MIN * 10.0,
        f64::NAN,
    ] {
        let v = from_f64(lhs);
        let rhs = match v.unpack() {
            RV::Float(f) => f,
            _ => panic!(),
        };
        if lhs.is_nan() {
            assert!(rhs.is_nan());
        } else {
            assert_eq!(lhs, rhs);
        }
    }
}

#[test]
fn float_test2() {
    let mut r#gen = Codegen::new();

    let assume_int_to_f64 = r#gen.jit.label();
    let x = 2;
    monoasm!(&mut r#gen.jit,
    assume_int_to_f64:
        pushq rbp;
    );
    r#gen.integer_val_to_f64(GP::Rdi, x);
    monoasm!(&mut r#gen.jit,
        vmovaps xmm0, xmm(x);
        popq rbp;
        ret;
    );
    r#gen.jit.finalize();
    let int_to_f64_entry = r#gen.jit.get_label_address(&assume_int_to_f64);

    let int_to_f64: fn(Value) -> f64 = unsafe { std::mem::transmute(int_to_f64_entry.as_ptr()) };
    assert_eq!(143.0, int_to_f64(Value::integer(143)));
    assert_eq!(14354813558.0, int_to_f64(Value::integer(14354813558)));
    assert_eq!(-143.0, int_to_f64(Value::integer(-143)));
}
