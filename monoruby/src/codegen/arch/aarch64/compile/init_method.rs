use super::*;
use monoasm_macro::monoasm_arm64;

/// Slot count from which the prologue's nil fill goes through v0 (`dup`
/// + 32-byte `stp q0, q0`). Below it the per-slot `stur`s are no more
/// instructions than the address set-up and the broadcast.
const SIMD_FILL_MIN: usize = 4;

impl Codegen {

    /// Method prologue: establish fp/lr, reserve the local frame, and nil-fill
    /// the non-argument locals/temps. Mirrors x86 `init_func` (rbp == lfp +
    /// RBP_LOCAL_FRAME, so slots are lfp-relative here). Bails (`false`) if the
    /// frame exceeds the 12-bit `sub sp, sp, #imm` immediate.
    pub(in crate::codegen::jitgen) fn emit_init(
        &mut self,
        info: FnInitInfo,
        prologue_offset: PrologueOffset,
    ) {
        debug_assert_eq!(0, fdisp(), "a frameless body has no prologue");
        let lfp = GP::R14.a64().0;
        let prologue_bytes = prologue_offset.unwrap_concrete();
        monoasm_arm64!(&mut self.jit,
            stp x29, x30, [sp, #-16]!;
            mov x29, sp;
        );
        self.a64_sp_sub(prologue_bytes as u32);
        let clear_len = info.reg_num - info.arg_num;
        if clear_len > 0 || info.destruct_len > 0 {
            monoasm_arm64!(&mut self.jit, mov x9, (NIL_VALUE););
            if clear_len >= SIMD_FILL_MIN {
                // The run descends from slot `arg_num + 1`; its lowest
                // address is the last register's. Broadcast nil into v0
                // (scratch, never a pool register) and store it upward
                // from there, 32 bytes per `stp q0, q0`.
                let low = (info.reg_num - 1) as u32 * 8 + LFP_ARG0 as u32;
                self.a64_addr_sub(10, lfp, low);
                self.a64_dup_2d(0, 9);
                self.a64_fill_slots_q(10, clear_len, 0, 9);
            } else {
                for i in 0..clear_len {
                    let off = (info.arg_num + i) as u32 * 8 + LFP_ARG0 as u32;
                    self.a64_frame_store(9, lfp, off);
                }
            }
            // Destructured block params (`|(a, b)|`): inside the argument
            // area (missed by the loop above) and written only by the
            // `expand`s after entry — nil-fill them so the entry GC poll
            // never marks stack garbage. Mirrors x86 `init_func`.
            for i in 0..info.destruct_len {
                let off = (info.destruct_start + i) as u32 * 8 + LFP_ARG0 as u32;
                self.a64_frame_store(9, lfp, off);
            }
        }
        // The named `&block` parameter's slot starts cleared to 0 (x86
        // `init_func`).
        if info.block_param_slot != 0 {
            let off = info.block_param_slot as u32 * 8 + LFP_SELF as u32;
            monoasm_arm64!(&mut self.jit, mov x9, (0u64););
            self.a64_frame_store(9, lfp, off);
        }
    }

    /// Per-method ivar-cache prep: when the method accesses heap ivars, ensure
    /// self's var-table is large enough (so the later `Load/StoreIVarHeap` fast
    /// paths can write straight to a slot); grow it via `extend_ivar` otherwise.
    /// A no-op when no heap ivar is accessed or self is always-frozen. Mirrors
    /// x86 `emit_preparation` (inline cold path instead of a page-1 split).
    ///
    /// *keep_pool*: a frameless block entered with parameters in the GP
    /// pool. Save its caller-saved registers around `extend_ivar`. AAPCS64
    /// already preserves x25–x28.
    pub(in crate::codegen::jitgen) fn emit_preparation(
        &mut self,
        heap_len: Option<usize>,
        keep_pool: bool,
    ) {
        let Some(heap_len) = heap_len else {
            return;
        };
        let lfp = GP::R14.a64().0; // x22
        let rdi = GP::Rdi.a64().0; // x4
        let f = extend_ivar as *const () as u64;
        let extend = self.jit.label();
        let exit = self.jit.label();
        // x0 = self (&RValue) and x1 = heap_len are also the `extend_ivar` args,
        // so they are set up *before* the var-table checks (which may branch to
        // `extend` straight away on a None table). `self` goes through rdi
        // (x4) so that, as on x86, the register holds it afterwards on both
        // paths: a frameless callee's entry relies on that
        // (`note_rdi_holds` in the frameless `InitMethod`).
        self.a64_frame_load(rdi, lfp, LFP_SELF as u32); // self
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);
            mov x1, (heap_len as u64);                  // heap_len
            ldr x9, [x0, #(RVALUE_OFFSET_VAR as u32)];  // var_table ptr
            cbz x9, extend;                             // None -> grow
            ldr x10, [x9, #(MONOVEC_CAPA as u32)];
            cbz x10, extend;                            // capa 0 -> grow
            ldr x10, [x9, #(MONOVEC_LEN as u32)];
            cmp x10, x1;                                // len vs heap_len
        );
        self.jit.bcond_label(monoasm::Cond::Lt, &extend); // len < heap_len -> grow
        monoasm_arm64!(&mut self.jit, b exit;);
        // cold: extend_ivar(self, heap_len). At method prologue, so no live FP
        // pool register to preserve (matches x86, which also omits xmm save).
        monoasm_arm64!(&mut self.jit,
            extend:
            str x30, [sp, #-16]!;
        );
        if keep_pool {
            debug_assert_eq!(
                crate::codegen::jitgen::gp_alloc::GP_ALLOC_SET
                    .iter()
                    .map(|r| r.a64().0)
                    .filter(|r| !(19..=28).contains(r))
                    .collect::<Vec<_>>(),
                [5, 6, 7, 8]
            );
            monoasm_arm64!(&mut self.jit,
                stp x5, x6, [sp, #(-16)]!;
                stp x7, x8, [sp, #(-16)]!;
            );
        }
        monoasm_arm64!(&mut self.jit,
            mov x9, (f);
            blr x9;
        );
        if keep_pool {
            monoasm_arm64!(&mut self.jit,
                ldp x7, x8, [sp], #(16);
                ldp x5, x6, [sp], #(16);
            );
        }
        monoasm_arm64!(&mut self.jit,
            ldr x30, [sp], #16;
        );
        // The call clobbered rdi (x4, caller-saved); put `self` back.
        self.a64_frame_load(rdi, lfp, LFP_SELF as u32);
        monoasm_arm64!(&mut self.jit,
            exit:
        );
    }
}
