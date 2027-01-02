use super::*;

mod binary_op;
mod builtin;
mod constants;
mod definition;
mod index;
mod init_method;
mod method_call;
mod variables;

use super::compile_shared::{extend_ivar, unreachable};
use crate::alloc::{BUMP_INLINE_LIMIT, CELL_SIZE_SHIFT, PAGE_DATA_OFFSET};
use crate::codegen::jitgen::deopt_log::DeoptCause;
use crate::codegen::jitgen::lir::{
    LAluOp, LArg, LCond, LInst, LMem, LOperand, LReg, LSideExitKind, LSplicedArm, Lir,
};

/// Resolve a LIR register operand to its x86 register number. The scratch
/// pointer is `rdx`.
fn x86_lreg(r: LReg) -> u64 {
    match r {
        LReg::Gp(v) => v.phys() as u64,
        LReg::Scratch => GP::Rdx as u64,
    }
}

impl Codegen {
    ///
    /// Generate machine code for *inst*.
    ///
    ///
    /// Per-arch (x86-64) lowering for every `AsmInst` not handled by the
    /// arch-neutral `compile_asmir` dispatcher. Always emits (returns `true`).
    ///
    pub(in crate::codegen::jitgen) fn compile_asmir_arch(
        &mut self,
        store: &Store,
        _frame: &mut AsmInfo,
        labels: &SideExitLabels,
        inst: AsmInst,
        class_version: DestLabel,
    ) {
        match inst {
            // Handled by the arch-neutral `compile_asmir` dispatcher.
            AsmInst::BcIndex(..)
            | AsmInst::Label(..)
            | AsmInst::RegMove(..)
            | AsmInst::RegToStack(..)
            | AsmInst::RegToLfpStack(..)
            | AsmInst::StackToReg(..)
            | AsmInst::LitToReg(..)
            | AsmInst::LitToStack(..)
            | AsmInst::CondBr(..)
            | AsmInst::NilBr(..)
            | AsmInst::Br(..)
            | AsmInst::BrClassNe(..)
            | AsmInst::BrFlags { .. }
            | AsmInst::ColdBranch { .. }
            | AsmInst::CheckLocal(..)
            | AsmInst::OptCase { .. }
            | AsmInst::GuardClass(..)
            | AsmInst::GuardClassIn(..)
            | AsmInst::BrClassNotIn(..)
            | AsmInst::Deopt(..)
            | AsmInst::HandleError(..)
            | AsmInst::DeoptIfNull(..)
            | AsmInst::CheckStack { .. }
            | AsmInst::PollExit(..)
            | AsmInst::GuardProcCall(..)
            | AsmInst::Cover(..)
            | AsmInst::ExecGc { .. }
            | AsmInst::GuardConstBaseClass { .. }
            | AsmInst::GuardConstVersion { .. }
            | AsmInst::StoreConstant { .. }
            | AsmInst::LoadGVar { .. }
            | AsmInst::LoadErrinfo
            | AsmInst::StoreErrinfo { .. }
            | AsmInst::StoreGVar { .. }
            | AsmInst::LoadCVar { .. }
            | AsmInst::LoadDynVar { .. }
            | AsmInst::StoreDynVar { .. }
            | AsmInst::CreateArray { .. }
            | AsmInst::NewArray { .. }
            | AsmInst::ArrayMinMax { .. }
            | AsmInst::CreateArrayFrom { .. }
            | AsmInst::LoadCallerSlot { .. }
            | AsmInst::NewHash(..)
            | AsmInst::HashInsert { .. }
            | AsmInst::ArrayConcat { .. }
            | AsmInst::NewRange { .. }
            | AsmInst::CreateRange { .. }
            | AsmInst::RangeCover { .. }
            | AsmInst::RangeOp { .. }
            | AsmInst::ConcatStr { .. }
            | AsmInst::LoadConstGeneric { .. }
            | AsmInst::ToA { .. }
            | AsmInst::BlockCode { .. }
            | AsmInst::DeepCopyLit(..)
            | AsmInst::FprMove(..)
            | AsmInst::FprSwap(..)
            | AsmInst::F64ToFpr(..)
            | AsmInst::FixnumToFpr(..)
            | AsmInst::FloatToFpr(..)
            | AsmInst::NumericToFpr(..)
            | AsmInst::FprToStack(..)
            | AsmInst::FloatRetStore(..)
            | AsmInst::FloatRetLoad(..)
            | AsmInst::FloatArgMove { .. }
            | AsmInst::FprSave(..)
            | AsmInst::FprRestore(..)
            | AsmInst::IntegerBinOpReg { .. }
            | AsmInst::IntegerCmpReg { .. }
            | AsmInst::IntegerCmpImm { .. }
            | AsmInst::CmpFlags { .. }
            | AsmInst::CmpImmFlags { .. }
            | AsmInst::TestBitFlags { .. }
            | AsmInst::IntegerBinOpImm { .. }
            | AsmInst::IntegerDouble { .. }
            | AsmInst::FloatBinOp { .. }
            | AsmInst::FloatBinOpImm { .. }
            | AsmInst::FloatUnOp { .. }
            | AsmInst::I64ToBoth(..)
            | AsmInst::FloatCmp { .. }
            | AsmInst::FloatCmp3 { .. }
            | AsmInst::FloatCmpImm { .. }
            | AsmInst::FloatCmpFlags { .. }
            | AsmInst::FloatCmpFlagsImm { .. }
            | AsmInst::Ret
            | AsmInst::MethodRet(..)
            | AsmInst::BlockBreak(..)
            | AsmInst::ChainExit { .. }
            | AsmInst::GuardClassVersion { .. }
            | AsmInst::ContFramePc { .. }
            | AsmInst::SetupMethodFrame { .. }
            | AsmInst::SetArguments { .. }
            | AsmInst::CheckBOP { .. }
            | AsmInst::RecompileDeopt { .. }
            | AsmInst::Call { .. }
            | AsmInst::Init { .. }
            | AsmInst::Preparation
            | AsmInst::FixnumNeg { .. }
            | AsmInst::FixnumBitNot { .. }
            | AsmInst::GuardObjTy(..)
            | AsmInst::KindOfConst { .. }
            | AsmInst::ClassInToBool(..)
            | AsmInst::GuardFrozen { .. }
            | AsmInst::LoadIVarInline { .. }
            | AsmInst::StoreIVarInline { .. }
            | AsmInst::IvarTyCheck { .. }
            | AsmInst::IvarUnset { .. }
            | AsmInst::LoadStructSlotInline { .. }
            | AsmInst::StoreStructSlotInline { .. }
            | AsmInst::LoadStructSlotHeap { .. }
            | AsmInst::StoreStructSlotHeap { .. }
            | AsmInst::RegAdd(..)
            | AsmInst::RegSub(..)
            | AsmInst::RegToRSPOffset(..)
            | AsmInst::ZeroToRSPOffset(..)
            | AsmInst::U64ToRSPOffset(..)
            | AsmInst::GuardCapture(..)
            | AsmInst::ReloadIfCaptured(..)
            | AsmInst::BlockArgProxy { .. }
            | AsmInst::BlockArg { .. }
            | AsmInst::BlockParamTest { .. }
            | AsmInst::BlockParamRecv { .. }
            | AsmInst::LoopJitRspBump { .. }
            | AsmInst::StoreSelfIVarHeap { .. }
            | AsmInst::LoadSelfIVarBase
            | AsmInst::ReleaseSelfIVarBase { .. }
            | AsmInst::LoadSelfIVarHeap { .. }
            | AsmInst::StoreIVarHeap { .. }
            | AsmInst::LoadIVarHeap { .. }
            | AsmInst::UndefMethod { .. }
            | AsmInst::CheckExit { .. }
            | AsmInst::AliasGvar { .. }
            | AsmInst::CheckCVar { .. }
            | AsmInst::StoreCVar { .. }
            | AsmInst::AliasMethod { .. }
            | AsmInst::DefinedConst { .. }
            | AsmInst::DefinedMethod { .. }
            | AsmInst::DefinedSuper { .. }
            | AsmInst::DefinedGvar { .. }
            | AsmInst::DefinedIvar { .. }
            | AsmInst::DefinedCvar { .. }
            | AsmInst::GenericBinOp { .. }
            | AsmInst::ArrayTEq { .. }
            | AsmInst::ArrayAny { .. }
            | AsmInst::ConcatRegexp { .. }
            | AsmInst::CheckKwRest(..)
            | AsmInst::ExpandArray { .. }
            | AsmInst::ExpandArrayGuarded { .. }
            | AsmInst::YieldExpandWindow { .. }
            | AsmInst::OptEqCmp { .. }
            | AsmInst::CFunc_F_F { .. }
            | AsmInst::CFunc_FF_F { .. }
            | AsmInst::MethodDef { .. }
            | AsmInst::SingletonMethodDef { .. }
            | AsmInst::Raise
            | AsmInst::EnsureEnd { .. }
            | AsmInst::SplicedExitToOuter { .. }
            | AsmInst::SplicedExitLanding { .. }
            | AsmInst::Yield { .. }
            | AsmInst::GuardSendResolvable { .. }
            | AsmInst::GuardNativeTarget { .. }
            | AsmInst::RespondTo { .. }
            | AsmInst::GenericSend { .. }
            | AsmInst::MethodRetSpecialized { .. }
            | AsmInst::BlockBreakSpecialized { .. }
            | AsmInst::YieldArrayExpand { .. }
            | AsmInst::SetupYieldFrame { .. }
            | AsmInst::YieldOuterLfp { .. }
            | AsmInst::YieldWindowLfp { .. }
            | AsmInst::SpecializedCall { .. }
            | AsmInst::InlineCall { .. }
            | AsmInst::U64ToStack(..)
            | AsmInst::SpecializedYield { .. }
            | AsmInst::LoadDynVarSpecialized { .. }
            | AsmInst::StoreOuterFprHomeF { .. }
            | AsmInst::LoadOuterFprHomeF { .. }
            | AsmInst::GuardFloatToOuterHomeF { .. }
            | AsmInst::BoxOuterHomeToDynVar { .. }
            | AsmInst::StoreDynVarSpecialized { .. }
            | AsmInst::Inline(..)
            | AsmInst::ArrayIndex { .. }
            | AsmInst::ArrayIndexAssign { .. }
            | AsmInst::LoadFieldToReg { .. }
            | AsmInst::BoolFieldToReg { .. }
            | AsmInst::ArrayLenFixnum { .. }
            | AsmInst::StringLenFixnum { .. }
            | AsmInst::HashLenFixnum { .. }
            | AsmInst::HashEntryAt { .. }
            | AsmInst::HashLiveAt { .. }
            | AsmInst::HashProbe { .. }
            | AsmInst::HashCompareByIdentity { .. }
            | AsmInst::HashDefault { .. }
            | AsmInst::IsNilToBool { .. }
            | AsmInst::NotToBool { .. }
            | AsmInst::BoolBinOp { .. }
            | AsmInst::MathSqrt { .. }
            | AsmInst::IntegerSucc { .. }
            | AsmInst::BlockGiven { .. }
            | AsmInst::ClassDef { .. }
            | AsmInst::SingletonClassDef { .. }
            | AsmInst::SetArgumentsForwardedHelper { .. }
            | AsmInst::Unreachable
            | AsmInst::RestKw { .. } => {
                unreachable!("handled by the shared compile_asmir dispatcher")
            }
            AsmInst::GuardClassVersionSpecialized { idx, deopt } => {
                let deopt = &self.deopt_label(
                    labels,
                    deopt,
                    DeoptCause::Static("class version (specialized)"),
                );
                self.guard_class_version_specialized(
                    class_version,
                    self.specialized_base + idx,
                    deopt,
                );
            }
            AsmInst::GuardConstVersionSpecialized {
                const_version,
                idx,
                deopt,
            } => {
                let deopt = &self.deopt_label(
                    labels,
                    deopt,
                    DeoptCause::Static("const version (specialized)"),
                );
                self.guard_const_version_specialized(
                    const_version,
                    self.specialized_base + idx,
                    deopt,
                );
            }
            AsmInst::RecompileDeoptSpecialized { idx, deopt, reason } => {
                let deopt = &self.deopt_label(
                    labels,
                    deopt,
                    DeoptCause::Static("recompile counter (specialized)"),
                );
                self.recompile_and_deopt_specialized(deopt, self.specialized_base + idx, reason)
            }
            AsmInst::SetArgumentsForwarded {
                callid,
                callee_fid,
                recv,
                args,
                lead_num,
                kwrest_guard,
                deferred_src,
                kw_route,
            } => {
                let offset = store[callee_fid].get_offset();
                // D1 source-routed: the whole bind is a compile-time
                // constant (see `forwarded_deferred_layout`). Eager: the
                // length is the operand's at run time (`splat_layout`); a
                // plain req-only callee takes exactly `req_num() - lead_num`
                // elements, which the lowering guards on.
                let layout = deferred_src.map(|(_, len)| {
                    store[callee_fid].forwarded_deferred_layout(lead_num, len as usize)
                });
                let expected_len = match &layout {
                    Some(l) => l.from_src,
                    None => store[callee_fid].req_num().saturating_sub(lead_num),
                };
                let splat = store[callee_fid].splat_layout(lead_num);
                let forwarding = store[callid].forwarding;
                // K1: pair the routed caller slots with the callee's kw
                // register base.
                let kw_route = kw_route.map(|route| (store[callee_fid].kw_reg_pos(), route));
                self.jit_set_arguments_forwarded(
                    callid,
                    callee_fid,
                    offset,
                    args,
                    lead_num,
                    expected_len,
                    layout,
                    recv,
                    kwrest_guard,
                    deferred_src,
                    kw_route,
                    splat,
                    forwarding,
                );
            }
        }
    }

    // ---- emission primitives (x86-64) -------------------------------------
    // Tiny arch-specific helpers the arch-neutral `compile_asmir` dispatcher
    // calls. The aarch64 twins live in `arch/aarch64/compile.rs`.

    /// Trap for statically-unreachable code: call the panicking helper.
    pub(in crate::codegen::jitgen) fn emit_unreachable(&mut self) {
        monoasm!( &mut self.jit,
            movq rax, (unreachable);
            call rax;
        );
    }

    /// `**kwrest` fixup: build a const table of (name, slot) pairs and call
    /// `correct_rest_kw(&table, lfp) -> kwrest Hash`.
    pub(in crate::codegen::jitgen) fn emit_rest_kw(&mut self, table: DestLabel) {
        self.lfp_into(GP::Rsi);
        monoasm!( &mut self.jit,
            lea  rdi, [rip + table];
            movq rax, (runtime::correct_rest_kw);
            call rax;
        );
    }

    ///
    /// Per-arch (x86-64) LIR encoder seam (Phase-1 Stage 2).
    ///
    /// Lower one already-register-allocated `LInst` to machine code via
    /// `monoasm!`, emitting byte-identical output to the hand-written `emit_*`
    /// primitive it replaces. Only the migrated families are implemented; the
    /// rest `todo!()` until their `AsmInst` family is ported onto LIR. See
    /// `doc/lir.md`.
    ///
    pub(in crate::codegen::jitgen) fn encode_linst(&mut self, inst: LInst) {
        match inst {
            // dst <- src (elided when src == dst)
            LInst::Mov { dst, src } => {
                let (src, dst) = (src.phys(), dst.phys());
                if src != dst {
                    let (src, dst) = (src as u64, dst as u64);
                    monoasm!( &mut self.jit,
                        movq R(dst), R(src);
                    );
                }
            }
            // dst <- imm (full 64-bit immediate; x86 movq r64, imm64)
            LInst::LoadImm { dst, imm } => {
                let r = dst.phys() as u64;
                monoasm!( &mut self.jit,
                    movq R(r), (imm);
                );
            }
            // dst <- [lfp - slot]
            LInst::Load {
                dst,
                mem: LMem::Slot(slot),
            } => {
                let r = x86_lreg(dst);
                monoasm!( &mut self.jit,
                    movq R(r), [rbp - (jrbp_local(slot))];
                );
            }
            // dst <- [r14 - slot] (LFP relative; follows a heap-moved frame)
            LInst::Load {
                dst,
                mem: LMem::LfpSlot(slot),
            } => {
                let r = x86_lreg(dst);
                monoasm!( &mut self.jit,
                    movq R(r), [r14 - (jconv(slot))];
                );
            }
            // dst <- [base + disp] (object field; no immediate-range limit on x86)
            LInst::Load {
                dst,
                mem: LMem::Field { base, disp },
            } => {
                let (d, b) = (x86_lreg(dst), x86_lreg(base));
                monoasm!( &mut self.jit,
                    movq R(d), [R(b) + (disp)];
                );
            }
            // dst <- bool([base + disp]): 32-bit raw-bool field → Ruby bool Value
            LInst::BoolFieldToReg { dst, base, disp } => {
                let (d, b) = (dst as u64, base as u64);
                monoasm!( &mut self.jit,
                    movl R(d), [R(b) + (disp)];
                    shlq R(d), 3;
                    orq  R(d), (FALSE_VALUE);
                );
            }
            // dst <- fixnum(Array#size): inline-or-heap length, fixnum-tagged.
            LInst::ArrayLenFixnum { dst, base } => {
                let (d, b) = (dst as u64, base as u64);
                monoasm!( &mut self.jit,
                    movq R(d), [R(b) + (RVALUE_OFFSET_ARY_CAPA)];
                    cmpq R(d), (ARRAY_INLINE_CAPA);
                    cmovgtq R(d), [R(b) + (RVALUE_OFFSET_HEAP_LEN)];
                    salq R(d), 1;
                    orq  R(d), 1;
                );
            }
            // dst <- fixnum(String#bytesize): inline-or-heap byte length, tagged.
            LInst::StringLenFixnum { dst, base } => {
                let (d, b) = (dst as u64, base as u64);
                monoasm!( &mut self.jit,
                    movq R(d), [R(b) + (RVALUE_OFFSET_ARY_CAPA)];
                    cmpq R(d), (STRING_INLINE_CAP);
                    cmovgtq R(d), [R(b) + (RVALUE_OFFSET_HEAP_LEN)];
                    salq R(d), 1;
                    orq  R(d), 1;
                );
            }
            // dst <- (src == nil) ? true : false (Ruby bool). Rsi scratch.
            LInst::IsNilToBool { dst, src } => {
                let (d, s, sc) = (dst as u64, src as u64, GP::Rsi as u64);
                monoasm!( &mut self.jit,
                    movq R(d), (FALSE_VALUE);
                    movq R(sc), (TRUE_VALUE);
                    cmpq R(s), (NIL_VALUE);
                    cmoveqq R(d), R(sc);
                );
            }
            // dst <- (!src) ? true : false (Ruby bool). Destroys src; Rsi scratch.
            LInst::NotToBool { dst, src } => {
                let (d, s, sc) = (dst as u64, src as u64, GP::Rsi as u64);
                monoasm!( &mut self.jit,
                    orq  R(s), (0x10);
                    movq R(d), (TRUE_VALUE);
                    movq R(sc), (FALSE_VALUE);
                    cmpq R(s), (FALSE_VALUE);
                    cmovneq R(d), R(sc);
                );
            }
            // dst <- lhs <kind> !!rhs, lhs a Ruby bool. Destroys rhs;
            // dst, lhs, rhs distinct.
            LInst::BoolBinOp {
                kind,
                dst,
                lhs,
                rhs,
            } => {
                let (d, l, r) = (dst as u64, lhs as u64, rhs as u64);
                debug_assert!(d != l && d != r && l != r);
                // nil / false are the only words with `w | 0x10 == 0x14`.
                monoasm!( &mut self.jit,
                    orq  R(r), (0x10);
                    movq R(d), (FALSE_VALUE);
                    cmpq R(r), (FALSE_VALUE);
                    movq R(r), (TRUE_VALUE);
                    cmoveqq R(r), R(d);
                    movq R(d), R(l);
                );
                match kind {
                    BinOpK::BitAnd => monoasm!( &mut self.jit, andq R(d), R(r); ),
                    BinOpK::BitOr => monoasm!( &mut self.jit, orq R(d), R(r); ),
                    BinOpK::BitXor => monoasm!( &mut self.jit,
                        xorq R(d), R(r);
                        orq  R(d), (FALSE_VALUE);
                    ),
                    _ => unreachable!("BoolBinOp {kind:?}"),
                }
            }
            // Math.sqrt: ucomisd sets PF for NaN and CF for val < 0. NaN -> sqrt,
            // negative -> deopt. The source is read in place (a spilled one
            // through xmm0) and `vsqrtsd` writes the result's register
            // directly; it takes the upper half from the source too, so it
            // depends on nothing else.
            LInst::MathSqrt {
                fsrc,
                fret,
                deopt,
                base,
            } => {
                let do_sqrt = self.jit.label();
                let s = match PhysMap::new(base).resolve(fsrc) {
                    FPRegLoc::Xmm(p) => p,
                    FPRegLoc::Spill(off) => {
                        monoasm!( &mut self.jit, vmovq xmm0, [rbp - (off)]; );
                        0
                    }
                };
                monoasm!( &mut self.jit,
                    vxorpd xmm1, xmm1, xmm1;
                    vucomisd xmm(s), xmm1;
                    jp do_sqrt;
                    jb deopt;
                do_sqrt:
                );
                if let Some(fret) = fret {
                    match PhysMap::new(base).resolve(fret) {
                        FPRegLoc::Xmm(d) => monoasm!( &mut self.jit,
                            vsqrtsd xmm(d), xmm(s), xmm(s);
                        ),
                        FPRegLoc::Spill(off) => monoasm!( &mut self.jit,
                            vsqrtsd xmm0, xmm(s), xmm(s);
                            vmovq [rbp - (off)], xmm0;
                        ),
                    }
                }
            }
            // Integer#succ: tagged +1 (= +2), deopt on signed overflow.
            LInst::IntegerSucc { reg, deopt } => {
                let r = reg as u64;
                monoasm!( &mut self.jit,
                    addq R(r), 2;
                    jo   deopt;
                );
            }
            // Kernel#block_given? / defined?(yield): walk to the outermost method frame, then
            // report whether its block slot is set & non-nil.
            LInst::BlockGiven { dst, given, none } => {
                let d = dst as u64;
                let exit = self.jit.label();
                let walk = self.jit.label();
                let found = self.jit.label();
                // `block_given?` reports whether the frame `yield` would
                // read its block from was given one. That is the *end* of
                // the outer chain — mirroring `Lfp::yield_home`: unlike
                // `Lfp::outermost` there is NO stop at a `proc_method`
                // (define_method body) boundary; yield keeps block
                // semantics there and ignores the call-site block (CRuby).
                self.lfp_into(GP::Rdi); // rdi = current LFP
                monoasm!( &mut self.jit,
                walk:
                    movq rax, [rdi - (LFP_OUTER)];              // rax = outer LFP (0 = none)
                    testq rax, rax;
                    jz found;                                   // no outer -> rdi is the home
                    movq rdi, rax;
                    jmp walk;
                found:
                    movq R(d), (none.id());
                    movq rdi, [rdi - (LFP_BLOCK)];
                    testq rdi, rdi;
                    jz exit;
                    cmpq rdi, (NIL_VALUE);
                    jeq exit;
                    movq R(d), (given.id());
                exit:
                );
            }
            // [rbp - slot] <- src (native-frame relative)
            LInst::Store {
                src,
                mem: LMem::Slot(slot),
            } => {
                let r = src as u64;
                monoasm!( &mut self.jit,
                    movq [rbp - (jrbp_local(slot))], R(r);
                );
            }
            // [r14 - slot] <- src (LFP relative; follows a heap-moved frame)
            LInst::Store {
                src,
                mem: LMem::LfpSlot(slot),
            } => {
                let r = src as u64;
                monoasm!( &mut self.jit,
                    movq [r14 - (jconv(slot))], R(r);
                );
            }
            // [base + disp] <- src (object field; no immediate-range limit on x86)
            LInst::Store {
                src,
                mem: LMem::Field { base, disp },
            } => {
                let (s, b) = (src as u64, x86_lreg(base));
                monoasm!( &mut self.jit,
                    movq [R(b) + (disp)], R(s);
                );
            }
            // [rsp + (disp - RSP_LOCAL_FRAME)] <- src (callee-frame arg slot)
            LInst::Store {
                src,
                mem: LMem::RspRel { disp },
            } => {
                let s = src as u64;
                monoasm!( &mut self.jit,
                    movq [rsp + (disp - RSP_LOCAL_FRAME)], R(s);
                );
            }
            // [lfp - slot] <- imm. Legalization: a 64-bit immediate that does
            // not fit x86's imm32 store form is staged through rax (mirrors
            // `literal_to_stack`).
            LInst::StoreImm {
                imm,
                mem: LMem::Slot(slot),
            } => {
                if i32::try_from(imm as i64).is_ok() {
                    monoasm!( &mut self.jit,
                        movq [rbp - (jrbp_local(slot))], (imm);
                    );
                } else {
                    monoasm!( &mut self.jit,
                        movq rax, (imm);
                        movq [rbp - (jrbp_local(slot))], rax;
                    );
                }
            }
            // [rsp + (disp - RSP_LOCAL_FRAME)] <- imm (callee-frame arg slot)
            LInst::StoreImm {
                imm,
                mem: LMem::RspRel { disp },
            } => {
                monoasm!( &mut self.jit,
                    movq [rsp + (disp - RSP_LOCAL_FRAME)], (imm);
                );
            }
            // dst <op>= imm (in-place register/immediate ALU; the only Alu
            // shape produced so far, from RegAdd/RegSub). No-op when imm == 0.
            LInst::Alu {
                op,
                dst,
                lhs,
                rhs: LOperand::Imm(i),
            } if dst == lhs => {
                if i != 0 {
                    let r = dst.phys() as u64;
                    let imm = i as i32;
                    match op {
                        LAluOp::Add => monoasm! { &mut self.jit, addq R(r), (imm); },
                        LAluOp::Sub => monoasm! { &mut self.jit, subq R(r), (imm); },
                        _ => todo!(
                            "LIR encode (x86-64): Alu {op:?} imm not yet migrated (Phase-1 Stage > 2-C)"
                        ),
                    }
                }
            }
            // Set flags from `lhs - rhs`. An `Imm` is the operand's raw bit
            // pattern (a tagged fixnum), passed as u64 so the encoding matches
            // the hand-written `cmp_integer`.
            LInst::Cmp { lhs, rhs } => {
                let l = lhs.phys() as u64;
                match rhs {
                    LOperand::Reg(r) => {
                        monoasm! { &mut self.jit, cmpq R(l), R(r.phys() as u64); }
                    }
                    LOperand::Imm(i) => monoasm! { &mut self.jit, cmpq R(l), (i as u64); },
                }
            }
            // Signed conditional branch on the preceding `Cmp` (mirrors
            // `condbr_int`; the BrKind inversion is folded into `cond` by the
            // builder).
            // Unconditional branch (a dispatch arm funnelling into its merge).
            LInst::Br(target) => monoasm! { &mut self.jit, jmp target; },
            LInst::CondBr { cond, target } => match cond {
                LCond::Eq => monoasm! { &mut self.jit, jeq target; },
                LCond::Ne => monoasm! { &mut self.jit, jne target; },
                LCond::Lt => monoasm! { &mut self.jit, jlt target; },
                LCond::Le => monoasm! { &mut self.jit, jle target; },
                LCond::Gt => monoasm! { &mut self.jit, jgt target; },
                LCond::Ge => monoasm! { &mut self.jit, jge target; },
            },
            LInst::TestBit { reg, bit } => {
                let r = reg as u64;
                let mask = 1u64 << bit;
                monoasm!( &mut self.jit,
                    testq R(r), (mask);
                );
            }
            // Ruby-truthiness branch: `orq 0x10` folds nil(0x04)/false(0x14) to
            // FALSE_VALUE; truthy (non-FALSE) takes jnz, falsy takes jz.
            LInst::BranchTruthy { negate, target } => {
                monoasm! { &mut self.jit,
                    orq  rax, 0x10;
                    cmpq rax, (FALSE_VALUE);
                };
                if negate {
                    monoasm! { &mut self.jit, jz  target; }
                } else {
                    monoasm! { &mut self.jit, jnz target; }
                }
            }
            LInst::BranchIfNil { target } => {
                monoasm! { &mut self.jit,
                    cmpq rax, (NIL_VALUE);
                    jeq  target;
                }
            }
            LInst::BranchIfNonzero { target } => {
                monoasm! { &mut self.jit,
                    testq rax, rax;
                    jnz  target;
                }
            }
            // GC write barrier (parent is fixed in rdi on x86).
            LInst::WriteBarrier { parent, value } => {
                debug_assert_eq!(parent, GP::Rdi, "x86 write barrier expects parent in rdi");
                self.emit_write_barrier_rdi(value);
            }
            LInst::IvarTyCheck {
                src,
                ivarid,
                expect,
                state,
                recheck,
            } => self.emit_ivar_ty_check(src, ivarid, expect, state, recheck),
            LInst::IvarUnset {
                reg,
                ivarid,
                self_obj,
                deopt,
            } => self.emit_ivar_unset(reg, ivarid, self_obj, &deopt),
            // reg <- nil if reg == 0 (x86: branch over the nil mov).
            LInst::NilIfZero { reg } => {
                let r = reg as u64;
                let skip = self.jit.label();
                monoasm! { &mut self.jit,
                    testq R(r), R(r);
                    jne  skip;
                    movq R(r), (NIL_VALUE);
                skip:
                }
            }
            // Type / class guards: deopt (jump to the side-exit) on a mismatch.
            LInst::GuardClass { reg, class, deopt } => self.guard_class_deopt(reg, class, &deopt),
            // Dispatch arm: the miss is the next arm, not a side exit.
            LInst::BrClassNe { reg, class, target } => self.guard_class(reg, class, &target),
            // Same membership chain as `GuardClassIn`, with the last
            // candidate's miss going to the next arm instead of a side exit.
            LInst::BrClassNotIn {
                reg,
                classes,
                target,
            } => {
                let ok = self.jit.label();
                let len = classes.len();
                for (i, class) in classes.iter().enumerate() {
                    if i + 1 < len {
                        let next = self.jit.label();
                        self.guard_class(reg, *class, &next);
                        monoasm!( &mut self.jit,
                            jmp ok;
                        );
                        self.jit.bind_label(next);
                    } else {
                        self.guard_class(reg, *class, &target);
                    }
                }
                self.jit.bind_label(ok);
            }
            LInst::GuardClassIn {
                reg,
                classes,
                deopt,
            } => {
                // Membership chain built from the single-class guard: each
                // class's check falls through on match (jump to ok) and
                // branches to the next candidate on mismatch; the last
                // candidate's mismatch is the real deopt.
                let ok = self.jit.label();
                let len = classes.len();
                for (i, class) in classes.iter().enumerate() {
                    if i + 1 < len {
                        let next = self.jit.label();
                        self.guard_class(reg, *class, &next);
                        monoasm!( &mut self.jit,
                            jmp ok;
                        );
                        self.jit.bind_label(next);
                    } else {
                        // Only the last candidate's miss is the real guard
                        // failure; the earlier ones are chain steps.
                        self.guard_class_deopt(reg, *class, &deopt);
                    }
                }
                self.jit.bind_label(ok);
            }
            LInst::GuardObjTy { reg, ty, deopt } => self.guard_obj_ty(reg, ty, &deopt),
            LInst::KindOfConst {
                reg,
                class,
                imm,
                depth,
                exact,
                flags,
            } => self.kind_of_const(reg, class, imm, depth, exact, flags),
            // The `GuardClassIn` chain with a boolean in rax instead of a
            // side exit: a hit on any candidate is `true`, falling off the
            // end is `false`.
            LInst::ClassInToBool { reg, classes } => {
                assert!(!matches!(reg, GP::Rax));
                let hit = self.jit.label();
                let exit = self.jit.label();
                for class in classes.iter() {
                    let next = self.jit.label();
                    self.guard_class(reg, *class, &next);
                    monoasm!( &mut self.jit,
                        jmp hit;
                    );
                    self.jit.bind_label(next);
                }
                monoasm!( &mut self.jit,
                    movq rax, (FALSE_VALUE);
                    jmp exit;
                hit:
                    movq rax, (TRUE_VALUE);
                exit:
                );
            }
            LInst::GuardFrozen { deopt } => self.guard_frozen(&deopt),
            // Constant-load base-class guard: deopt unless the accumulator equals
            // the cached base class.
            LInst::GuardConstBaseClass { base_class, deopt } => {
                let cached_base_class = self.jit.const_i64(base_class.id() as _);
                monoasm! { &mut self.jit,
                    cmpq rax, [rip + cached_base_class];
                    jne  deopt;
                }
            }
            LInst::GuardConstVersion {
                const_version: _,
                miss,
                deopt,
            } => {
                self.guard_const_version(miss, &deopt);
            }
            // Fixnum fast-path arithmetic with an overflow deopt.
            LInst::IntegerBinOp {
                kind,
                lhs,
                rhs,
                deopt,
                no_overflow,
            } => {
                self.integer_binop(lhs, rhs, kind, &deopt, no_overflow);
            }
            LInst::IntegerBinOpImm {
                kind,
                lhs,
                imm,
                deopt,
                no_overflow,
            } => {
                self.integer_binop_imm(lhs, imm, kind, &deopt, no_overflow);
            }
            LInst::IntegerDouble { reg, deopt } => {
                self.integer_double(reg, &deopt);
            }
            // Fixnum unary negate (tagged); deopt on i63 overflow.
            LInst::FixnumNeg { reg, deopt } => {
                let r = reg as u64;
                monoasm! { &mut self.jit,
                    sarq  R(r), 1;
                    negq  R(r);
                    jo    deopt;
                    addq  R(r), R(r);
                    jo    deopt;
                    orq   R(r), 1;
                }
            }
            // Fixnum bitwise-not (tagged); cannot overflow.
            LInst::FixnumBitNot { reg } => {
                let r = reg as u64;
                monoasm! { &mut self.jit,
                    sarq  R(r), 1;
                    notq  R(r);
                    salq  R(r), 1;
                    orq   R(r), 1;
                }
            }
            // ---- FP transfer / convert (spill-aware) -------------------------
            LInst::FprMove { src, dst, base } => {
                if src != dst {
                    match (
                        PhysMap::new(base).resolve(src),
                        PhysMap::new(base).resolve(dst),
                    ) {
                        (FPRegLoc::Xmm(s), FPRegLoc::Xmm(d)) => monoasm!( &mut self.jit,
                            vmovaps xmm(d), xmm(s);
                        ),
                        (FPRegLoc::Xmm(s), FPRegLoc::Spill(d_off)) => monoasm!( &mut self.jit,
                            vmovq [rbp - (d_off)], xmm(s);
                        ),
                        (FPRegLoc::Spill(s_off), FPRegLoc::Xmm(d)) => monoasm!( &mut self.jit,
                            vmovq xmm(d), [rbp - (s_off)];
                        ),
                        (FPRegLoc::Spill(s_off), FPRegLoc::Spill(d_off)) => {
                            monoasm!( &mut self.jit,
                                vmovq xmm0, [rbp - (s_off)];
                                vmovq [rbp - (d_off)], xmm0;
                            )
                        }
                    }
                }
            }
            LInst::F64ToFpr { f, dst, base } => {
                let f_const = self.jit.const_f64(f);
                match PhysMap::new(base).resolve(dst) {
                    FPRegLoc::Xmm(p) => monoasm!( &mut self.jit,
                        vmovq xmm(p), [rip + f_const];
                    ),
                    FPRegLoc::Spill(off) => monoasm!( &mut self.jit,
                        vmovq xmm0, [rip + f_const];
                        vmovq [rbp - (off)], xmm0;
                    ),
                }
            }
            LInst::FixnumToFpr { src, dst, base } => {
                let (work, spill_off) = match PhysMap::new(base).resolve(dst) {
                    FPRegLoc::Xmm(p) => (p, None),
                    FPRegLoc::Spill(off) => (0u64, Some(off)),
                };
                self.integer_val_to_f64(src, work);
                if let Some(off) = spill_off {
                    monoasm!( &mut self.jit,
                        vmovq [rbp - (off)], xmm(work);
                    );
                }
            }
            LInst::FprToStack { src, slot, base } => {
                self.fpr_to_stack(src, &[slot], base);
            }
            LInst::FloatRetStore { src, base } => {
                match src {
                    OuterFprSrc::Fpr(src) => match PhysMap::new(base).resolve(src) {
                        FPRegLoc::Xmm(p) => monoasm!( &mut self.jit, vmovaps xmm1, xmm(p); ),
                        FPRegLoc::Spill(off) => {
                            monoasm!( &mut self.jit, vmovq xmm1, [rbp - (off)]; )
                        }
                    },
                    OuterFprSrc::Imm(bits) => monoasm!( &mut self.jit,
                        movq rax, (bits);
                        vmovq xmm1, rax;
                    ),
                }
                // The call site tests rax for the error signal; the value
                // itself travels in xmm1, so rax only has to be non-zero.
                monoasm!( &mut self.jit, movq rax, (NIL_VALUE); );
            }
            LInst::FloatArgMove { src, dst, base } => {
                let (FPRegLoc::Xmm(d), s) = (
                    PhysMap::new(base).resolve(dst),
                    PhysMap::new(base).resolve(src),
                ) else {
                    unreachable!("float-argument destination is not pool-resident: {dst:?}")
                };
                match s {
                    FPRegLoc::Xmm(p) => monoasm!( &mut self.jit, vmovaps xmm(d), xmm(p); ),
                    FPRegLoc::Spill(off) => monoasm!( &mut self.jit, vmovq xmm(d), [rbp - (off)]; ),
                }
            }
            LInst::FloatRetLoad { dst, base } => match PhysMap::new(base).resolve(dst) {
                FPRegLoc::Xmm(p) => monoasm!( &mut self.jit, vmovaps xmm(p), xmm1; ),
                FPRegLoc::Spill(off) => monoasm!( &mut self.jit, vmovq [rbp - (off)], xmm1; ),
            },
            LInst::FprSwap { lhs, rhs, base } => {
                if lhs != rhs {
                    match (
                        PhysMap::new(base).resolve(lhs),
                        PhysMap::new(base).resolve(rhs),
                    ) {
                        (FPRegLoc::Xmm(lp), FPRegLoc::Xmm(rp)) => monoasm!( &mut self.jit,
                            vmovaps xmm0, xmm(lp);
                            vmovaps xmm(lp), xmm(rp);
                            vmovaps xmm(rp), xmm0;
                        ),
                        (FPRegLoc::Xmm(lp), FPRegLoc::Spill(r_off)) => monoasm!( &mut self.jit,
                            vmovq xmm0, [rbp - (r_off)];
                            vmovq [rbp - (r_off)], xmm(lp);
                            vmovaps xmm(lp), xmm0;
                        ),
                        (FPRegLoc::Spill(l_off), FPRegLoc::Xmm(rp)) => monoasm!( &mut self.jit,
                            vmovq xmm0, [rbp - (l_off)];
                            vmovq [rbp - (l_off)], xmm(rp);
                            vmovaps xmm(rp), xmm0;
                        ),
                        (FPRegLoc::Spill(l_off), FPRegLoc::Spill(r_off)) => {
                            monoasm!( &mut self.jit,
                                vmovq xmm0, [rbp - (l_off)];
                                vmovq xmm1, [rbp - (r_off)];
                                vmovq [rbp - (r_off)], xmm0;
                                vmovq [rbp - (l_off)], xmm1;
                            )
                        }
                    }
                }
            }
            LInst::FloatToFpr {
                src,
                dst,
                deopt,
                base,
            } => {
                let (work, spill_off) = match PhysMap::new(base).resolve(dst) {
                    FPRegLoc::Xmm(p) => (p, None),
                    FPRegLoc::Spill(off) => (0u64, Some(off)),
                };
                // A float unbox is a Float class guard in all but name — it is
                // what `guard_recv_class` emits for a `FLOAT_CLASS` receiver —
                // and its miss paths leave the offending value in rdi, so book
                // it alongside the `GuardClass` misses. This is the guard the
                // mixed Integer/Float arithmetic sites fail on.
                #[cfg(feature = "profile")]
                let deopt = self.class_guard_fail_recorder(&deopt);
                self.float_to_f64(src, work, &deopt);
                if let Some(off) = spill_off {
                    monoasm!( &mut self.jit,
                        vmovq [rbp - (off)], xmm(work);
                    );
                }
            }
            LInst::NumericToFpr {
                src,
                dst,
                deopt,
                exact,
                base,
            } => {
                let (work, spill_off) = match PhysMap::new(base).resolve(dst) {
                    FPRegLoc::Xmm(p) => (p, None),
                    FPRegLoc::Spill(off) => (0u64, Some(off)),
                };
                self.numeric_to_f64(src, work, &deopt, exact);
                if let Some(off) = spill_off {
                    monoasm!( &mut self.jit,
                        vmovq [rbp - (off)], xmm(work);
                    );
                }
            }
            LInst::I64ToBoth { i, slot, dst, base } => {
                let f = self.jit.const_f64(i as f64);
                monoasm! {&mut self.jit,
                    movq [rbp - (jrbp_local(slot))], (Value::integer(i).id());
                }
                match PhysMap::new(base).resolve(dst) {
                    FPRegLoc::Xmm(p) => monoasm!( &mut self.jit,
                        vmovq xmm(p), [rip + f];
                    ),
                    FPRegLoc::Spill(off) => monoasm!( &mut self.jit,
                        vmovq xmm0, [rip + f];
                        vmovq [rbp - (off)], xmm0;
                    ),
                }
            }
            // ---- FP arithmetic / comparison ----------------------------------
            LInst::FloatBinOp {
                kind,
                lhs,
                rhs,
                dst,
                base,
            } => {
                self.float_binop(kind, dst, (lhs, rhs), base);
            }
            LInst::FloatUnOp {
                kind,
                src,
                dst,
                base,
            } => match kind {
                // `dst <- src ^ sign bit`, with no copy of `src` first.
                UnOpK::Neg => {
                    let imm = self.jit.const_i64(0x8000_0000_0000_0000u64 as i64);
                    let s = match PhysMap::new(base).resolve(src) {
                        FPRegLoc::Xmm(p) => p,
                        FPRegLoc::Spill(off) => {
                            monoasm!( &mut self.jit, vmovq xmm0, [rbp - (off)]; );
                            0
                        }
                    };
                    match PhysMap::new(base).resolve(dst) {
                        FPRegLoc::Xmm(d) => monoasm!( &mut self.jit,
                            vxorps xmm(d), xmm(s), [rip + imm];
                        ),
                        FPRegLoc::Spill(off) => monoasm!( &mut self.jit,
                            vxorps xmm0, xmm(s), [rip + imm];
                            vmovq  [rbp - (off)], xmm0;
                        ),
                    }
                }
                // `+@` is an `FprMove`.
                _ => unreachable!(),
            },
            LInst::FloatCmp {
                kind,
                lhs,
                rhs,
                base,
            } => {
                monoasm! { &mut self.jit,
                    xorq rax, rax;
                };
                self.cmp_float((lhs, rhs), base);
                self.setflag_float(kind);
            }
            LInst::FloatCmp3 { lhs, rhs, base } => {
                self.cmp_float((lhs, rhs), base);
                self.setcmp3_float();
            }
            LInst::FloatCmpFlags { lhs, rhs, base } => self.cmp_float((lhs, rhs), base),
            LInst::FloatBinOpImm {
                kind,
                lhs,
                rhs,
                dst,
                base,
            } => self.float_binop_imm(kind, dst, lhs, rhs, base),
            LInst::FloatCmpImm {
                kind,
                lhs,
                rhs,
                base,
            } => {
                monoasm! { &mut self.jit,
                    xorq rax, rax;
                };
                self.cmp_float_imm(lhs, rhs, base);
                self.setflag_float(kind);
            }
            LInst::FloatCmpFlagsImm { lhs, rhs, base } => self.cmp_float_imm(lhs, rhs, base),
            LInst::FloatCondBr { kind, brkind, dest } => self.condbr_float(kind, dest, brkind),
            // ---- FP pool save/restore + FP C-calls ---------------------------
            LInst::FprSave { using_fpr, cont } => self.fpr_save_with_cont(using_fpr, cont),
            LInst::FprRestore { using_fpr, cont } => self.fpr_restore_with_cont(using_fpr, cont),
            LInst::CFunc_F_F {
                f,
                src,
                dst,
                using_fpr,
                base,
            } => {
                self.fpr_save(using_fpr);
                self.load_fpr_into_xmm0(src, base);
                monoasm!( &mut self.jit,
                    movq rax, (f);
                    call rax;
                );
                self.fpr_restore(using_fpr);
                self.store_fpr_into_xmm(dst, base);
            }
            LInst::CFunc_FF_F {
                f,
                lhs,
                rhs,
                dst,
                using_fpr,
                base,
            } => {
                self.fpr_save(using_fpr);
                self.load_fpr_into_xmm0(lhs, base);
                self.load_fpr_into_xmm1(rhs, base);
                monoasm!( &mut self.jit,
                    movq rax, (f);
                    call rax;
                );
                self.fpr_restore(using_fpr);
                self.store_fpr_into_xmm(dst, base);
            }
            LInst::GuardCapture { deopt } => self.guard_capture(&deopt),
            LInst::BrIfNotCaptured { dest } => {
                monoasm! { &mut self.jit,
                    testb [r14 - (LFP_META - META_KIND as i32 + fdisp())], (0b1000_1000_u8 as i8);
                    jz dest;
                }
            }
            // BOP-redefinition guard: outline the deopt path (page 1) so the hot
            // path is a single load + branch.
            LInst::CheckBOP { deopt, version } => {
                let bop_flag = self.bop_redefined_flags.clone();
                let l1 = self.jit.label();
                assert_eq!(0, self.jit.get_page());
                monoasm!(
                    &mut self.jit,
                    cmpl [rip + bop_flag], (version as i32);
                    jne l1;
                );
                self.jit.select_page(1);
                monoasm!( &mut self.jit,
                l1:
                    movq rdi, (Value::symbol_from_str("_bop_guard").id());
                    jmp  deopt;
                );
                self.jit.select_page(0);
            }
            // Cold side-exit (deopt) handler blocks. Dispatch on the kind to the
            // existing x86 handler emitters (defined in `jitgen.rs`).
            // Per-branch deopt trampoline (see `jitgen::deopt_log`). rbx is
            // `&mut Executor` for the whole body, so recording the cause
            // needs no scratch register, no stack traffic, and — crucially
            // for a guard that has just done its compare — no instruction
            // that touches the flags.
            #[cfg(all(feature = "deopt", target_arch = "x86_64"))]
            LInst::DeoptTrampoline {
                entry,
                deopt,
                cause,
                site,
            } => {
                use crate::codegen::jitgen::deopt_log::DeoptCause;
                // Page discipline mirrors `class_guard_fail_recorder`: from
                // the hot page, park the stub on the cold one; when already
                // emitting cold (bridge blocks), jump over it in place.
                let inline = self.jit.get_page() != 0;
                let skip = self.jit.label();
                if inline {
                    monoasm!( &mut self.jit, jmp skip; );
                } else {
                    self.jit.select_page(1);
                }
                self.jit.bind_label(entry);
                match cause {
                    DeoptCause::Value(r)
                    | DeoptCause::ClassGuard(r, _)
                    | DeoptCause::ValueVsBaked(r, _)
                    | DeoptCause::Raw(r) => {
                        monoasm!( &mut self.jit,
                            movq [rbx + (EXECUTOR_DEOPT_CAUSE)], R(r as u64);
                        );
                    }
                    DeoptCause::Static(_) => {
                        // No operand: zero the word so a previous branch's
                        // value cannot be mistaken for this one's.
                        monoasm!( &mut self.jit,
                            movq [rbx + (EXECUTOR_DEOPT_CAUSE)], 0;
                        );
                    }
                }
                monoasm!( &mut self.jit,
                    movl [rbx + (EXECUTOR_DEOPT_SITE)], (site as i32);
                    jmp  deopt;
                );
                if inline {
                    self.jit.bind_label(skip);
                } else {
                    self.jit.select_page(0);
                }
            }
            LInst::SideExit {
                kind,
                pc,
                wb,
                entry,
                loop_jit_spill_bytes,
                base,
                #[cfg(feature = "deopt")]
                exit_id,
            } => match kind {
                LSideExitKind::Deopt { chain } => self.gen_deopt_with_label(
                    pc,
                    &wb,
                    entry,
                    loop_jit_spill_bytes,
                    base,
                    chain,
                    #[cfg(feature = "deopt")]
                    exit_id,
                ),
                LSideExitKind::Evict => self.gen_evict_with_label(
                    pc,
                    &wb,
                    entry,
                    loop_jit_spill_bytes,
                    base,
                    #[cfg(feature = "deopt")]
                    exit_id,
                ),
                LSideExitKind::RecompileDeopt {
                    reason,
                    target,
                    chain,
                } => self.gen_recompile_deopt_with_label(
                    pc,
                    &wb,
                    reason,
                    target,
                    entry,
                    loop_jit_spill_bytes,
                    base,
                    chain,
                    #[cfg(feature = "deopt")]
                    exit_id,
                ),
                LSideExitKind::Error { chain } => self.gen_handle_error(pc, wb, entry, base, chain),
                LSideExitKind::Redo { recompile } => self.gen_frameless_redo(pc, entry, recompile),
                LSideExitKind::Materialize {
                    recompile,
                    chain,
                    error,
                } => self.gen_frameless_materialize(
                    pc,
                    &wb,
                    entry,
                    base,
                    chain,
                    recompile,
                    error,
                    #[cfg(feature = "deopt")]
                    exit_id,
                ),
            },
            LInst::CallRuntime {
                func,
                args,
                using_fpr,
                site_pc,
                helper_cfp,
            } => self.encode_call_runtime(func, args, using_fpr, site_pc, helper_cfp),
            // Macro-ops (irreducible runtime-call shapes) are delegated to the
            // arch-neutral fallback, which dispatches to the per-arch `emit_*`.
            other => self.encode_linst_macro(other),
        }
    }

    /// `LInst::CallRuntime`: the arguments go to `rdi`, `rsi`, `rdx`, `rcx`,
    /// `r8` and `r9`, the result comes back in `rax`.
    fn encode_call_runtime(
        &mut self,
        func: u64,
        args: Vec<LArg>,
        using_fpr: UsingFpr,
        site_pc: Option<BytecodePtr>,
        helper_cfp: bool,
    ) {
        const ARG_REGS: [u64; 6] = [7, 6, 2, 1, 8, 9];
        assert!(args.len() <= ARG_REGS.len());
        self.fpr_save(using_fpr);
        for (arg, r) in args.into_iter().zip(ARG_REGS) {
            match arg {
                LArg::Executor => monoasm!( &mut self.jit, movq R(r), rbx; ),
                LArg::Globals => monoasm!( &mut self.jit, movq R(r), r12; ),
                LArg::Imm(i) if i <= u32::MAX as u64 => {
                    monoasm!( &mut self.jit, movl R(r), (i); )
                }
                LArg::Imm(i) => monoasm!( &mut self.jit, movq R(r), (i); ),
                LArg::Mem(LMem::Slot(slot)) => {
                    monoasm!( &mut self.jit, movq R(r), [rbp - (jrbp_local(slot))]; )
                }
                LArg::Mem(LMem::LfpSlot(slot)) => {
                    monoasm!( &mut self.jit, movq R(r), [r14 - (jconv(slot))]; )
                }
                LArg::Addr(LMem::Slot(slot)) => {
                    monoasm!( &mut self.jit, lea R(r), [rbp - (jrbp_local(slot))]; )
                }
                LArg::Addr(LMem::LfpSlot(slot)) => {
                    monoasm!( &mut self.jit, lea R(r), [r14 - (jconv(slot))]; )
                }
                LArg::LabelWord(label) => {
                    monoasm!( &mut self.jit, movq R(r), [rip + label]; )
                }
                LArg::Mem(mem) | LArg::Addr(mem) => {
                    unreachable!("CallRuntime: a frame slot is expected, got {mem:?}")
                }
            }
        }
        if let Some(pc) = site_pc {
            // The instruction's pc, for the helper (`Executor::site_pc`).
            monoasm!( &mut self.jit,
                movq rax, (pc.as_ptr() as u64);
                movq [rbx + (EXECUTOR_SITE_PC)], rax;
            );
        }
        if helper_cfp {
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            monoasm!( &mut self.jit,
                movq rax, [rbx + (EXECUTOR_CFP)];
                movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            );
        }
        monoasm!( &mut self.jit,
            movq rax, (func);
            call rax;
        );
        if helper_cfp {
            monoasm!( &mut self.jit,
                movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
            );
        }
        self.fpr_restore(using_fpr);
    }

    ///
    /// The out-of-line half of `AsmInst::ColdBranch`, on the cold page:
    /// count the rare side (the `u32` at *cold* from *branch*), then go to
    /// *recompile* once the counts call the side cold (*watch*) or no
    /// longer call it cold (a pruned side; `Bytecode::cold_branch_side`),
    /// to *other* until then. Returns the stub's entry, for the branch.
    ///
    pub(in crate::codegen::jitgen) fn emit_cold_branch_stub(
        &mut self,
        branch: BytecodePtr,
        cold: i32,
        recompile: DestLabel,
        other: DestLabel,
        watch: bool,
    ) -> DestLabel {
        use crate::bytecode::{BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT, COLD_BRANCH_SHIFT};
        let stub = self.jit.label();
        let base = branch.as_ptr() as u64;
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        stub:
            movq rax, (base);
            addl [rax + (cold)], 1;
            movl rdi, [rax + (BRANCH_TAKEN_COUNT)];
            movl rsi, [rax + (BRANCH_NOT_TAKEN_COUNT)];
            addq rdi, rsi;
            movl rax, [rax + (cold)];
            shlq rax, (COLD_BRANCH_SHIFT);
            cmpq rax, rdi;
        );
        if watch {
            monoasm!( &mut self.jit, jle recompile; );
        } else {
            monoasm!( &mut self.jit, jgt recompile; );
        }
        monoasm!( &mut self.jit,
            jmp  other;
        );
        self.jit.select_page(0);
        stub
    }

    ///
    /// Count a branch side in compiled code: add one to the `u32` at
    /// *offset* from *branch* (`bytecode::BRANCH_TAKEN_COUNT`).
    ///
    pub(in crate::codegen::jitgen) fn emit_branch_count(
        &mut self,
        branch: BytecodePtr,
        offset: i32,
    ) {
        let addr = branch.as_ptr() as u64 + offset as u64;
        monoasm!( &mut self.jit,
            movq rax, (addr);
            addl [rax], 1;
        );
    }

    ///
    /// The warm side's half of a watched branch (`ColdExit::Watch`), right
    /// after `emit_branch_count` counted it (rax holds the counter's
    /// address; rax, rdi and rsi are free here): once in
    /// 2^`WATCH_WARM_CHECK_SHIFT` runs, leave through *warm_recompile* if
    /// the counts now call the rare side (the `u32` at *cold* from
    /// *branch*) cold.
    ///
    /// Each look halves both counts first, so that they weigh recent runs:
    /// a side that ran often while the program started and never after
    /// (optcarrot's `Fiber.yield` in `PPU#wait_one_clock`: 4,700 times in
    /// the first 20 frames) turns cold after a few looks, where the raw
    /// counts would take millions of warm runs to outweigh it. Halving
    /// both keeps their ratio, which is what the interpreter's own
    /// decisions (`Bytecode::cold_branch_side`) read.
    ///
    pub(in crate::codegen::jitgen) fn emit_watch_warm_check(
        &mut self,
        branch: BytecodePtr,
        cold: i32,
        warm_recompile: DestLabel,
    ) {
        use crate::bytecode::{
            BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT, COLD_BRANCH_SHIFT, WATCH_WARM_CHECK_SHIFT,
        };
        let stub = self.jit.label();
        let back = self.jit.label();
        let base = branch.as_ptr() as u64;
        let mask = (1u32 << WATCH_WARM_CHECK_SHIFT) - 1;
        monoasm!( &mut self.jit,
            movl rax, [rax];
            testq rax, (mask);
            jz   stub;
        back:
        );
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        stub:
            movq rax, (base);
            movl rdi, [rax + (BRANCH_TAKEN_COUNT)];
            shrq rdi, 1;
            movl [rax + (BRANCH_TAKEN_COUNT)], rdi;
            movl rsi, [rax + (BRANCH_NOT_TAKEN_COUNT)];
            shrq rsi, 1;
            movl [rax + (BRANCH_NOT_TAKEN_COUNT)], rsi;
            addq rdi, rsi;
            movl rax, [rax + (cold)];
            shlq rax, (COLD_BRANCH_SHIFT);
            cmpq rax, rdi;
            jle  warm_recompile;
            jmp  back;
        );
        self.jit.select_page(0);
    }

    /// [lfp - slot] <- reg
    /// Unconditional jump to a side-exit (deopt) label.
    pub(in crate::codegen::jitgen) fn emit_deopt(&mut self, deopt: &DestLabel) {
        monoasm!( &mut self.jit,
            jmp deopt;
        );
    }

    /// Branch to the error handler if the accumulator (rax) is null (the
    /// preceding runtime call failed).
    pub(in crate::codegen::jitgen) fn emit_handle_error(&mut self, error: &DestLabel) {
        self.handle_error(error);
    }

    /// Stack-overflow check. Always succeeds on x86 (the bool result exists for
    /// the aarch64 twin, which bails on an unsupported write-back).
    pub(in crate::codegen::jitgen) fn emit_check_stack(
        &mut self,
        write_back: WriteBack,
        error: &DestLabel,
        base: usize,
    ) {
        self.jit_check_stack(&write_back, error, base);
    }

    /// GC safepoint. Always succeeds on x86 (see `emit_check_stack`).
    /// `AsmInst::Cover`: add one to the counter at *addr*.
    pub(in crate::codegen::jitgen) fn emit_cover(&mut self, addr: usize) {
        monoasm! { &mut self.jit,
            movq rax, (addr as u64);
            addq [rax], 1;
        };
    }

    /// `AsmInst::PollExit`: jump to *deopt* when the poll word is armed.
    pub(in crate::codegen::jitgen) fn emit_poll_exit(&mut self, deopt: &DestLabel) {
        let poll_flag = self.poll_flag.clone();
        let deopt = deopt.clone();
        monoasm! { &mut self.jit,
            cmpl [rip + poll_flag], 0;
            jne  deopt;
        };
    }

    /// `AsmInst::GuardProcCall`: jump to *deopt* once `Proc#call` is no
    /// longer the builtin.
    pub(in crate::codegen::jitgen) fn emit_guard_proc_call(&mut self, deopt: &DestLabel) {
        let deopt = deopt.clone();
        monoasm! { &mut self.jit,
            testb [r12 + (GLOBALS_PROC_CALL_REDEFINED as i32)], 1;
            jnz  deopt;
        };
    }

    pub(in crate::codegen::jitgen) fn emit_exec_gc(
        &mut self,
        write_back: WriteBack,
        error: &DestLabel,
        deopt: &DestLabel,
        site: BytecodePtr,
        base: usize,
    ) {
        self.jit_execute_gc(&write_back, error, deopt, site, base);
    }

    /// Store the accumulator to a constant and bump the global constant
    /// version. Always succeeds on x86 (the bool result exists for the aarch64
    /// twin, which bails if any xmm is live).
    pub(in crate::codegen::jitgen) fn emit_store_constant(
        &mut self,
        id: ConstSiteId,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) {
        self.store_constant(id, using_fpr);
        self.handle_error(error);
    }

    // ---- variable-access primitives (x86-64) ------------------------------

    /// `rax <- $!`. The whole of `AsmInst::LoadErrinfo`: `$!` is a plain
    /// `Value` field of the `Executor` that rbx already points at.
    pub(in crate::codegen::jitgen) fn emit_load_errinfo(&mut self) {
        monoasm! { &mut self.jit,
            movq rax, [rbx + (EXECUTOR_ERRINFO)];
        };
    }

    /// `$! <- src`. The whole of `AsmInst::StoreErrinfo`.
    pub(in crate::codegen::jitgen) fn emit_store_errinfo(&mut self, src: SlotId) {
        monoasm! { &mut self.jit,
            movq rax, [rbp - (jrbp_local(src))];
            movq [rbx + (EXECUTOR_ERRINFO)], rax;
        };
    }

    /// rax <- dynamic (outer-frame) local.
    pub(in crate::codegen::jitgen) fn emit_load_dyn_var(&mut self, src: DynVar) {
        self.load_dyn_var(src);
    }

    /// dynamic (outer-frame) local <- src.
    pub(in crate::codegen::jitgen) fn emit_store_dyn_var(&mut self, dst: DynVar, src: GP) {
        self.store_dyn_var(dst, src);
    }

    // ---- runtime allocation primitives (x86-64) ---------------------------
    // All build a heap object via a runtime call and always succeed (the bool
    // result exists for the aarch64 twins, which bail on a live xmm / range
    // overflow).

    /// rax <- Array of the `len` slots starting at `src` (the `*rest` of a
    /// callee whose frame is being filled).
    ///
    /// One that fits the inline buffer is allocated in line, as an Array
    /// literal is (`new_array_inline`, which has the correctness
    /// argument): the runtime call costs about 190 instructions for one
    /// element, and every `{ |*xs| .. }` block and `def f(*rest)` method
    /// pays it per call.
    pub(in crate::codegen::jitgen) fn emit_create_array(&mut self, src: SlotId, len: usize) {
        let cont = self.jit.label();
        if self.inline_array_ok(len) {
            let slow = self.jit.label();
            self.emit_inline_array_cell(len, &slow);
            for k in 0..len {
                let slot = SlotId(src.0 + k as u16);
                let off = RVALUE_OFFSET_INLINE as i32 + (k as i32) * 8;
                monoasm! { &mut self.jit,
                    movq rcx, [r14 - (jconv(slot))];
                    movq [rax + (off)], rcx;
                }
            }
            monoasm! { &mut self.jit,
                jmp  cont;
            slow:
            }
        }
        monoasm!( &mut self.jit,
            lea  rdi, [r14 - (jconv(src))];
            movq rsi, (len);
            movq rax, (runtime::create_array);
            call rax;
        cont:
        );
    }

    /// Whether an Array of `len` elements is built in line
    /// (`emit_inline_array_cell`): it fits the inline buffer and the
    /// allocator's addresses were captured at startup.
    fn inline_array_ok(&self, len: usize) -> bool {
        len <= ARRAY_INLINE_CAPA && !self.alloc_free_head_addr.is_null()
    }

    /// rax <- a fresh inline-storage Array cell of `len`
    /// (`<= ARRAY_INLINE_CAPA`) elements: header, `var_table` and length
    /// written, the elements left to the caller, who must store all of
    /// them before the next GC safepoint. Jumps to `slow` where the
    /// runtime must allocate (`emit_alloc_cell`).
    ///
    /// #### destroy
    /// - rdi, rcx
    fn emit_inline_array_cell(&mut self, len: usize, slow: &DestLabel) {
        // 8-byte object header: flag=1 (live) | ty=ARRAY<<16 | class=ARRAY_CLASS<<32.
        let header: u64 =
            ((ARRAY_CLASS.u32() as u64) << 32) | ((ObjTy::ARRAY.get() as u64) << 16) | 1;
        self.emit_alloc_cell(CellHeader::Imm(header), slow);
        monoasm! { &mut self.jit,
            movq [rax + (RVALUE_OFFSET_VAR)], 0;      // var_table = None
            movq [rax + (RVALUE_OFFSET_ARY_CAPA)], (len as i32);  // inline length (capa == len <= 5)
        }
    }

    /// rax <- Array literal (splat-aware) via the call site.
    pub(in crate::codegen::jitgen) fn emit_new_array(
        &mut self,
        callid: CallSiteId,
        inline: Option<(SlotId, u16)>,
        using_fpr: UsingFpr,
    ) {
        match inline {
            // Inline the common case (small no-splat literal) when the
            // allocator free-list addresses were captured at startup.
            Some((args, len)) if !self.alloc_free_head_addr.is_null() => {
                self.new_array_inline(callid, args, len, using_fpr);
            }
            _ => self.new_array(callid, using_fpr),
        }
    }

    /// Inline GC-cell allocation, shared by every inline constructor (array
    /// literals, plain objects). Mirrors `Allocator::alloc`'s two fast
    /// paths — pop a recycled cell from the free list, else bump-allocate
    /// out of the current page — and writes the 8-byte object header,
    /// leaving `var_table` and the type-specific body to the caller.
    ///
    /// Jumps to `slow` only where the runtime does real work: at
    /// `BUMP_INLINE_LIMIT` the allocator sets the GC alloc flag and starts a
    /// new page. The caller must emit a runtime fallback there.
    ///
    /// Callers must first check that `alloc_free_head_addr` is non-null (the
    /// allocator addresses are captured once at `Codegen::new`).
    ///
    /// #### out
    /// - rax: the fresh cell, header already stored
    ///
    /// #### destroy
    /// - rdi, rcx
    pub(crate) fn emit_alloc_cell(&mut self, header: CellHeader, slow: &DestLabel) {
        // The cell acquisition itself (free-list pop / bump) lives in the
        // shared `alloc_cell` stub; only the null test and the per-site
        // header write are laid inline.
        let alloc_cell = self.alloc_cell.clone();
        monoasm! { &mut self.jit,
            call alloc_cell;
            testq rax, rax;
            jz   slow;                // alloc-flag / new-page territory
        }
        self.emit_cell_header(header);
    }

    /// `emit_alloc_cell` with the cell acquisition laid out at the site
    /// instead of called: no call/ret, and the stub's "0 = take the slow
    /// path" result test folds into the acquisition's own branch. Used by
    /// the object constructors (`Class#allocate`, `Foo.new`), whose sites
    /// are few and hot; the far more numerous literal sites keep the
    /// shared stub for code size.
    ///
    /// #### out
    /// - rax: the fresh cell, header already stored
    ///
    /// #### destroy
    /// - rdi, rcx
    pub(crate) fn emit_alloc_cell_inline(&mut self, header: CellHeader, slow: &DestLabel) {
        self.emit_cell_acquire(slow);
        self.emit_cell_header(header);
    }

    fn emit_cell_header(&mut self, header: CellHeader) {
        match header {
            CellHeader::Imm(h) => monoasm! { &mut self.jit,
                movq rdi, (h);
            },
            CellHeader::NewbornOf(src) => {
                let mask = crate::rvalue::NEWBORN_LITERAL_MASK;
                monoasm! { &mut self.jit,
                    movq rdi, (src);
                    movq rdi, [rdi];
                    movq rcx, (mask);
                    andq rdi, rcx;
                }
            }
        }
        monoasm! { &mut self.jit,
            movq [rax + (RVALUE_OFFSET_FLAG)], rdi;   // header (offset 0); overwrites the free link
        }
    }

    /// `Allocator::alloc`'s two fast paths: pop a recycled cell from the
    /// free list, else bump-allocate out of the current page. Leaves the
    /// fresh cell (its header still the free link / garbage) in rax, or
    /// jumps to `fail` where the runtime must take over
    /// (`BUMP_INLINE_LIMIT`: alloc-flag / new-page territory) with the
    /// allocator state untouched. Every field is addressed off one base
    /// (`AllocFastState`).
    ///
    /// #### destroy
    /// - rdi, rcx
    fn emit_cell_acquire(&mut self, fail: &DestLabel) {
        // `prof`'s allocation profile counts every object in
        // `RValue::pack`, so the runtime must see every allocation.
        #[cfg(feature = "prof")]
        if crate::prof::alloc_enabled() {
            monoasm! { &mut self.jit,
                jmp fail;
            }
            return;
        }
        let st = self.alloc_fast;
        let (free, count, total, used, page) = (
            st.free as i32,
            st.free_count as i32,
            st.total as i32,
            st.used as i32,
            st.page as i32,
        );
        let bump = self.jit.label();
        let done = self.jit.label();
        monoasm! { &mut self.jit,
            movq rdi, (st.base);
            movq rax, [rdi + (free)];   // rax = free-list head (cell ptr, or 0 = None)
            testq rax, rax;
            jz   bump;
            movq rcx, [rax];            // rcx = (*cell).header.next (free link @ offset 0)
            movq [rdi + (free)], rcx;   // free = next
            subq [rdi + (count)], 1;
            jmp  done;
        bump:
            movq rcx, [rdi + (used)];   // rcx = used_in_current
            cmpq rcx, (BUMP_INLINE_LIMIT);
            jae  fail;                  // alloc-flag / new-page territory
            addq [rdi + (used)], 1;     // used_in_current += 1
            shlq rcx, (CELL_SIZE_SHIFT);
            movq rax, [rdi + (page)];   // rax = current page
            addq rax, rcx;              // + used_in_current * CELL_SIZE
        }
        if PAGE_DATA_OFFSET != 0 {
            monoasm! { &mut self.jit,
                addq rax, (PAGE_DATA_OFFSET);
            }
        }
        monoasm! { &mut self.jit,
        done:
            addq [rdi + (total)], 1;
        }
    }

    /// Bind the shared `alloc_cell` stub (see the field doc in
    /// `codegen.rs`): `emit_cell_acquire`, returning the fresh cell in
    /// rax, or 0 when the runtime must take over. Emitted at the end of
    /// `Codegen::new`, after the allocator addresses are captured.
    pub(in crate::codegen) fn gen_alloc_cell_stub(&mut self) {
        let label = self.alloc_cell.clone();
        let fail = self.jit.label();
        self.jit.bind_label(label);
        self.emit_cell_acquire(&fail);
        monoasm! { &mut self.jit,
            ret;
        fail:
            xorq rax, rax;
            ret;
        }
    }

    /// Inline allocation of a small (`0..=ARRAY_INLINE_CAPA`) no-splat array
    /// literal: pop a recycled cell from the GC free list and initialise it
    /// directly as an inline-storage Array, with no runtime call. When the
    /// free list is empty, fall back to the runtime `gen_array` (which also
    /// handles bump allocation, page growth, and the alloc flag).
    ///
    /// The elements have already been written back to consecutive stack
    /// slots starting at `args` (see `TraceIr::Array`). A freshly allocated
    /// young Array needs no write barrier for its elements (the barrier
    /// guards old→young stores), and there is no GC safepoint between the
    /// free-list pop and the field initialisation, so the partially built
    /// object is never observed by a collection.
    fn new_array_inline(
        &mut self,
        callid: CallSiteId,
        args: SlotId,
        len: u16,
        using_fpr: UsingFpr,
    ) {
        let slow = self.jit.label();
        let cont = self.jit.label();
        self.emit_inline_array_cell(len as usize, &slow);
        for k in 0..len {
            let slot = SlotId(args.0 + k);
            let off = RVALUE_OFFSET_INLINE as i32 + (k as i32) * 8;
            monoasm! { &mut self.jit,
                movq rcx, [rbp - (jrbp_local(slot))];
                movq [rax + (off)], rcx;
            }
        }
        monoasm! { &mut self.jit,
            jmp  cont;
        slow:
        }
        self.new_array(callid, using_fpr);
        monoasm! { &mut self.jit,
        cont:
        }
    }

    /// rax <- Hash literal from the `len` key/value slots at `args`.
    pub(in crate::codegen::jitgen) fn emit_new_hash(
        &mut self,
        args: SlotId,
        len: usize,
        using_fpr: UsingFpr,
    ) {
        if len <= HASH_INLINE_CAP && !self.alloc_free_head_addr.is_null() {
            self.new_hash_inline(args, len, using_fpr);
        } else {
            self.new_hash(args, len, using_fpr);
        }
    }

    /// Inline allocation of a small (`0..=HASH_INLINE_CAP` pairs) Hash
    /// literal: pop a recycled cell from the GC free list and initialise it
    /// directly as an inline-representation Hash, with no runtime call.
    ///
    /// The fast path requires every key to be a packed immediate — for
    /// those eql? is exactly bit equality and no `#hash` dispatch is
    /// observable (see `is_inline_key`) — and the keys to be pairwise
    /// distinct (a duplicate needs last-wins overwrite). Anything else
    /// (heap keys with their `frozen_hash_key` and user-`#hash` protocol,
    /// duplicates, an empty free list) falls back to the runtime
    /// `gen_hash`, which the following `handle_error` already covers; on
    /// the fast path no error is possible.
    ///
    /// The pairs have been written back to consecutive slots (key0, val0,
    /// key1, …) starting at `args` (see `TraceIr::Hash`). Unused inline
    /// pairs are written nil-nil, per the `HashBody::inline` contract that
    /// the whole payload stays initialised. A freshly allocated young Hash
    /// needs no write barrier and there is no GC safepoint between the
    /// free-list pop and the field initialisation (same argument as
    /// `new_array_inline`).
    fn new_hash_inline(&mut self, args: SlotId, len: usize, using_fpr: UsingFpr) {
        let slow = self.jit.label();
        let cont = self.jit.label();
        for i in 0..len {
            let key = SlotId(args.0 + 2 * i as u16);
            // Heap iff (bits & 0b111) == 0 (`Value::is_packed_value`).
            monoasm! { &mut self.jit,
                movq rax, [rbp - (jrbp_local(key))];
                andq rax, 0b111;
                jz   slow;
            }
        }
        for j in 1..len {
            for i in 0..j {
                let ki = SlotId(args.0 + 2 * i as u16);
                let kj = SlotId(args.0 + 2 * j as u16);
                monoasm! { &mut self.jit,
                    movq rax, [rbp - (jrbp_local(ki))];
                    cmpq rax, [rbp - (jrbp_local(kj))];
                    jeq  slow;
                }
            }
        }
        // 8-byte object header: flag=1 (live) | ty=HASH<<16 | rep<<24 |
        // class=HASH_CLASS<<32. The ty_flags byte (bits 24-31) carries the
        // inline representation: rep = pair count, eql?-keyed, no live
        // iteration, no ruby2_keywords.
        let header: u64 = ((HASH_CLASS.u32() as u64) << 32)
            | ((len as u64) << 24)
            | ((ObjTy::HASH.get() as u64) << 16)
            | 1;
        self.emit_alloc_cell(CellHeader::Imm(header), &slow);
        monoasm! { &mut self.jit,
            movq [rax + (RVALUE_OFFSET_VAR)], 0;      // var_table = None
        }
        // Two or more unused pairs: one `movups` of the shared `nil_pair`
        // constant per pair (a pair is 16 contiguous bytes).
        let simd_nil = HASH_INLINE_CAP - len >= 2;
        if simd_nil {
            let nil_pair = self.nil_pair.clone();
            monoasm! { &mut self.jit,
                vmovups xmm0, [rip + nil_pair];
            }
        }
        for i in 0..HASH_INLINE_CAP {
            let pair = HASH_INLINE_PAIRS_OFFSET + i * HASH_INLINE_PAIR_STRIDE;
            let key_off = (pair + HASH_INLINE_KEY_OFFSET) as i32;
            let val_off = (pair + HASH_INLINE_VALUE_OFFSET) as i32;
            if i >= len && simd_nil {
                monoasm! { &mut self.jit,
                    vmovups [rax + (pair as i32)], xmm0;
                }
            } else if i < len {
                let key = SlotId(args.0 + 2 * i as u16);
                let val = SlotId(args.0 + 2 * i as u16 + 1);
                monoasm! { &mut self.jit,
                    movq rcx, [rbp - (jrbp_local(key))];
                    movq [rax + (key_off)], rcx;
                    movq rcx, [rbp - (jrbp_local(val))];
                    movq [rax + (val_off)], rcx;
                }
            } else {
                monoasm! { &mut self.jit,
                    movq [rax + (key_off)], (NIL_VALUE);
                    movq [rax + (val_off)], (NIL_VALUE);
                }
            }
        }
        monoasm! { &mut self.jit,
            jmp  cont;
        slow:
        }
        self.new_hash(args, len, using_fpr);
        monoasm! { &mut self.jit,
        cont:
        }
    }

    /// rax <- min/max of the `len` values at `args` (addressed in the
    /// frame `base` names), computed in place — the allocation-free
    /// `[a, b, …].min` / `.max` (`doc/escape_analysis.md`).
    pub(in crate::codegen::jitgen) fn emit_array_min_max(
        &mut self,
        base: SlotBase,
        args: SlotId,
        len: u16,
        min: MinMaxOp,
        using_fpr: UsingFpr,
    ) {
        let f = min.func();
        self.fpr_save(using_fpr);
        self.caller_slot_addr(base, args, GP::Rdx);
        monoasm!( &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rcx, (len as usize);
            movq rax, (f);
            call rax;
        );
        self.fpr_restore(using_fpr);
    }

    /// rax <- Array of the `len` slots at `src`, addressed in the frame
    /// `base` names (`AsmInst::CreateArrayFrom`).
    pub(in crate::codegen::jitgen) fn emit_create_array_from(
        &mut self,
        base: SlotBase,
        src: SlotId,
        len: u16,
        using_fpr: UsingFpr,
    ) {
        // In line when it fits the inline buffer, as `emit_create_array`.
        let cont = self.jit.label();
        if self.inline_array_ok(len as usize) {
            let slow = self.jit.label();
            self.emit_inline_array_cell(len as usize, &slow);
            if len != 0 {
                // The window runs down from `src`.
                self.caller_slot_addr(base, src, GP::Rdx);
            }
            for k in 0..len as i32 {
                let off = RVALUE_OFFSET_INLINE as i32 + k * 8;
                monoasm! { &mut self.jit,
                    movq rcx, [rdx - (k * 8)];
                    movq [rax + (off)], rcx;
                }
            }
            monoasm! { &mut self.jit,
                jmp  cont;
            slow:
            }
        }
        self.fpr_save(using_fpr);
        self.caller_slot_addr(base, src, GP::Rdi);
        monoasm!( &mut self.jit,
            movq rsi, (len as usize);
            movq rax, (runtime::create_array);
            call rax;
        );
        self.fpr_restore(using_fpr);
        monoasm!( &mut self.jit,
        cont:
        );
    }

    /// rax <- the value of `slot`, addressed in the frame `base` names
    /// (`AsmInst::LoadCallerSlot`).
    pub(in crate::codegen::jitgen) fn emit_load_caller_slot(
        &mut self,
        base: SlotBase,
        slot: SlotId,
    ) {
        self.caller_slot_addr(base, slot, GP::Rax);
        monoasm!( &mut self.jit,
            movq rax, [rax];
        );
    }

    /// rax <- Range(start, end, exclude_end).
    pub(in crate::codegen::jitgen) fn emit_new_range(
        &mut self,
        start: SlotId,
        end: SlotId,
        exclude_end: bool,
        using_fpr: UsingFpr,
    ) {
        self.load_rdi(start);
        self.load_rsi(end);
        self.new_range(exclude_end, using_fpr);
    }

    /// rax <- Range(start, end, exclude_end) of an elided object
    /// (`AsmInst::CreateRange`): no compare, nothing can fail.
    pub(in crate::codegen::jitgen) fn emit_create_range(
        &mut self,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        using_fpr: UsingFpr,
    ) {
        self.fpr_save(using_fpr);
        self.load_range_end(GP::Rdi, start);
        self.load_range_end(GP::Rsi, end);
        monoasm! { &mut self.jit,
            movl rdx, (exclude_end as u32);
            movq rax, (runtime::create_range);
            call rax;
        };
        self.fpr_restore(using_fpr);
    }

    /// `cmpq rdi, endpoint` — a Fixnum endpoint compares as a tagged word
    /// (the tag is the same constant bit on both sides, so the order is
    /// the integers'); `None` for a nil endpoint, which bounds nothing.
    fn cmp_range_end(&mut self, end: RangeEnd) -> bool {
        match end {
            RangeEnd::Const(v) if v.is_nil() => false,
            RangeEnd::Const(v) => {
                monoasm! { &mut self.jit,
                    movq rax, (v.id());
                    cmpq rdi, rax;
                }
                true
            }
            RangeEnd::Slot(slot) => {
                monoasm! { &mut self.jit,
                    cmpq rdi, [r14 - (jconv(slot))];
                }
                true
            }
        }
    }

    /// rax <- `Value::bool((start..end).include?(arg))` on an elided Range
    /// (`AsmInst::RangeCover`): `start <= arg && arg <(=) end` inline for a
    /// Fixnum `arg` when `inline`, `runtime::range_cover` otherwise.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::codegen::jitgen) fn emit_range_cover(
        &mut self,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        arg: SlotId,
        fid: FuncId,
        inline: bool,
        pure: bool,
        flags: bool,
        using_fpr: UsingFpr,
    ) {
        let slow = self.jit.label();
        let no = self.jit.label();
        let exit = self.jit.label();
        debug_assert!(!pure || inline);
        debug_assert!(!flags || pure);
        if flags {
            // The flags of the last compare are the answer
            // (`range_cover_flags_kind`). A start compare that fails
            // leaves for the cold page, which sets flags reading false for
            // `Lt` and `Le` (rsp is nonzero and positive: ZF = SF = OF = 0)
            // and comes back.
            monoasm! { &mut self.jit,
                movq rdi, [r14 - (jconv(arg))];
            }
            let has_end = !matches!(end, RangeEnd::Const(v) if v.is_nil());
            if self.cmp_range_end(start) && has_end {
                let fail = self.jit.label();
                monoasm! { &mut self.jit,
                    jlt  fail;
                }
                assert_eq!(0, self.jit.get_page());
                self.jit.select_page(1);
                monoasm! { &mut self.jit,
                fail:
                    testq rsp, rsp;
                    jmp  exit;
                }
                self.jit.select_page(0);
            }
            self.cmp_range_end(end);
            self.jit.bind_label(exit);
            return;
        }
        if inline {
            monoasm! { &mut self.jit,
                movq rdi, [r14 - (jconv(arg))];
            }
            if !pure {
                monoasm! { &mut self.jit,
                    testq rdi, 0b001;
                    jz   slow;
                }
            }
            if self.cmp_range_end(start) {
                monoasm! { &mut self.jit,
                    jlt  no;
                }
            }
            if self.cmp_range_end(end) {
                if exclude_end {
                    monoasm! { &mut self.jit,
                        jge  no;
                    }
                } else {
                    monoasm! { &mut self.jit,
                        jgt  no;
                    }
                }
            }
            monoasm! { &mut self.jit,
                movq rax, (TRUE_VALUE);
                jmp  exit;
            no:
                movq rax, (FALSE_VALUE);
                jmp  exit;
            }
        }
        if pure {
            self.jit.bind_label(slow);
            self.jit.bind_label(exit);
            return;
        }
        self.jit.bind_label(slow);
        self.fpr_save(using_fpr);
        self.load_range_end(GP::Rdx, start);
        self.load_range_end(GP::Rcx, end);
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq r8, [r14 - (jconv(arg))];
            movq r9, (runtime::range_op_info(fid, exclude_end));
            movq rax, (runtime::range_cover);
            call rax;
        };
        self.fpr_restore(using_fpr);
        self.jit.bind_label(exit);
    }

    /// rax <- `(start..end).op` on an elided Range through the helper
    /// `runtime::range_op_fn(op)` (`AsmInst::RangeOp`).
    pub(in crate::codegen::jitgen) fn emit_range_op(
        &mut self,
        op: ElementsOp,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        fid: FuncId,
        using_fpr: UsingFpr,
    ) {
        self.fpr_save(using_fpr);
        self.load_range_end(GP::Rdx, start);
        self.load_range_end(GP::Rcx, end);
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq r8, (runtime::range_op_info(fid, exclude_end));
            movq rax, (runtime::range_op_fn(op));
            call rax;
        };
        self.fpr_restore(using_fpr);
    }

    /// rax <- `src` coerced to an Array (`Array(x)` / splat).
    pub(in crate::codegen::jitgen) fn emit_to_a(
        &mut self,
        src: SlotId,
        using_fpr: UsingFpr,
        dst: SlotId,
        deopt: DestLabel,
        version: u32,
        pc: BytecodePtr,
    ) {
        self.to_a(src, using_fpr, dst, deopt, version, pc);
    }

    /// rax <- `runtime::jit_block_code(vm, globals, [src], set, pc)`: the
    /// block a `&expr` value passes from a body whose refinements are
    /// `set`. With `general` (`AsmInst::BlockCode`), the block goes to
    /// `dst` instead: `nil` and a Proc pass inline, and the call, which may
    /// fail or run Ruby, is out of line, followed by the error check and
    /// the basic-op check against `version`.
    pub(in crate::codegen::jitgen) fn emit_block_code(
        &mut self,
        src: SlotId,
        set: RefinementSetId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
        general: Option<(SlotId, DestLabel, u32, DestLabel)>,
    ) {
        let Some((dst, deopt, version, error)) = general else {
            monoasm!( &mut self.jit,
                movq rdx, [rbp - (jrbp_local(src))];
            );
            self.block_code_call(set, pc, using_fpr);
            return;
        };
        let packed = self.jit.label();
        let call = self.jit.label();
        let exit = self.jit.label();
        let bop_flag = self.bop_redefined_flags.clone();
        monoasm!( &mut self.jit,
            movq rax, [rbp - (jrbp_local(src))];
            testq rax, 0b111;
            jnz  packed;
            cmpb [rax + (RVALUE_OFFSET_TY)], (ObjTy::PROC.get());
            jne  call;
        exit:
        );
        if dst != src {
            monoasm!( &mut self.jit,
                movq [rbp - (jrbp_local(dst))], rax;
            );
        }
        self.select_page(1);
        monoasm!( &mut self.jit,
        packed:
            cmpq rax, (NIL_VALUE);
            jeq  exit;
        call:
            movq rdx, rax;
        );
        self.block_code_call(set, pc, using_fpr);
        // The Ruby `to_proc` ran may have redefined a basic operator
        // (#2198).
        monoasm!( &mut self.jit,
            testq rax, rax;
            jz   error;
            movq [rbp - (jrbp_local(dst))], rax;
            cmpl [rip + bop_flag], (version as i32);
            jeq  exit;
            movq rdi, (Value::symbol_from_str("_bop_guard").id());
            jmp  deopt;
        );
        self.select_page(0);
    }

    /// rax <- `runtime::jit_block_code(vm, globals, rdx, set, pc)`.
    fn block_code_call(&mut self, set: RefinementSetId, pc: BytecodePtr, using_fpr: UsingFpr) {
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rcx, (set.get() as u64);
            movq r8, (pc.as_ptr() as u64);
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::jit_block_code);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
        );
        self.fpr_restore(using_fpr);
    }

    /// rax <- a deep copy of literal `v` (fresh mutable object per evaluation).
    ///
    /// A short all-immediate Array literal (`[1, 2]` and friends, which
    /// `bytecodegen` bakes as a constant rather than compiling to
    /// `NewArray`) is copied inline: its deep copy is just a header, the
    /// inline length, and the element words. Everything else calls
    /// `value_deep_copy`.
    pub(in crate::codegen::jitgen) fn emit_deep_copy_lit(&mut self, v: Value, using_fpr: UsingFpr) {
        if self.emit_inline_string_lit(v, using_fpr) {
            return;
        }
        if self.emit_heap_array_lit(v, using_fpr) {
            return;
        }
        let Some(elems) = v
            .inline_copyable_array()
            .filter(|_| !self.alloc_free_head_addr.is_null())
        else {
            self.deepcopy_literal(v, using_fpr);
            return;
        };
        let slow = self.jit.label();
        let cont = self.jit.label();
        self.emit_alloc_cell(CellHeader::NewbornOf(v.id()), &slow);
        monoasm! { &mut self.jit,
            movq [rax + (RVALUE_OFFSET_VAR)], 0;  // var_table = None
            movq [rax + (RVALUE_OFFSET_ARY_CAPA)], (elems.len() as i32);  // inline length
        }
        for (k, e) in elems.iter().enumerate() {
            let off = RVALUE_OFFSET_INLINE as i32 + (k as i32) * 8;
            monoasm! { &mut self.jit,
                movq rcx, (e.id());
                movq [rax + (off)], rcx;
            }
        }
        monoasm! { &mut self.jit,
            jmp  cont;
        slow:
        }
        self.deepcopy_literal(v, using_fpr);
        monoasm! { &mut self.jit,
        cont:
        }
    }

    ///
    /// An all-immediate Array literal too long for the inline buffer
    /// (`[0, 1, …, 9]`, `Value::heap_copyable_array`): allocate the cell
    /// and its header inline, as for a short one, and leave the body —
    /// the exact-size element buffer, the one malloc that remains — to
    /// `Value::fill_immediate_array_cell`. Through `value_deep_copy`
    /// this cost a generic dispatch per element and a second trip
    /// through the allocator for the cell (`RValue::pack`).
    ///
    /// Returns false when the shape does not qualify.
    ///
    fn emit_heap_array_lit(&mut self, v: Value, using_fpr: UsingFpr) -> bool {
        if self.alloc_free_head_addr.is_null() || !v.heap_copyable_array() {
            return false;
        }
        let slow = self.jit.label();
        let cont = self.jit.label();
        self.emit_alloc_cell(CellHeader::NewbornOf(v.id()), &slow);
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rdi, rax;
            movq rsi, (v.id());
            movq rax, (Value::fill_immediate_array_cell as *const () as u64);
            call rax;
        }
        self.fpr_restore(using_fpr);
        monoasm! { &mut self.jit,
            jmp  cont;
        slow:
        }
        self.deepcopy_literal(v, using_fpr);
        monoasm! { &mut self.jit,
        cont:
        }
        true
    }

    ///
    /// A String literal whose bytes fit the copy's own inline buffer:
    /// allocate the cell and write the bytes, encoding and code range
    /// straight into it, instead of calling `value_deep_copy`. String
    /// literals were the one common literal without this path — an
    /// Array or Hash literal costs ~10 ns and an empty *string* literal
    /// cost 41, all of it the call and the generic copy's dispatch.
    ///
    /// Returns false when the shape does not qualify, leaving the
    /// caller to emit whatever it would have.
    ///
    fn emit_inline_string_lit(&mut self, v: Value, using_fpr: UsingFpr) -> bool {
        if self.alloc_free_head_addr.is_null() {
            return false;
        }
        // `value_deep_copy` records each copy's origin under
        // `--debug-frozen-string-literal`; this path cannot, so it
        // stands aside while that is on.
        if crate::value::debug_frozen_string_log() {
            return false;
        }
        let Some(data) = v.inline_copyable_string() else {
            return false;
        };
        self.emit_short_string(CellHeader::NewbornOf(v.id()), data, |this| {
            this.deepcopy_literal(v, using_fpr);
        });
        true
    }

    /// Resolve GP::Rsi through this VM's permanent or dynamic name cache.
    /// Symbol#name returns the cached Value; Symbol#to_s makes a fresh copy.
    pub(crate) fn emit_symbol_name(&mut self, copy: bool, using_fpr: UsingFpr) {
        use crate::globals::{SYMBOL_PAGE_BITS, SYMBOL_PAGES_OFFSET};
        use crate::id_table::{CHUNK_BITS, DYNAMIC_BASE, PAGE_BITS};
        let resolved = self.jit.label();
        let slow = self.jit.label();
        let done = self.jit.label();
        let chunks = self.symbol_chunks_addr;
        if chunks != 0 && (!copy || !self.alloc_free_head_addr.is_null()) {
            let dynamic = self.jit.label();
            let pages_len = SYMBOL_PAGES_OFFSET + MONOVEC_LEN;
            let pages_ptr = SYMBOL_PAGES_OFFSET + MONOVEC_PTR;
            let slot = self.jit.label();
            monoasm! { &mut self.jit,
                movq rax, rsi;
                shrq rax, 32;
                cmpq rax, (DYNAMIC_BASE);
                jae dynamic;
                movq rcx, rax;
                shrq rcx, (SYMBOL_PAGE_BITS);
                cmpq rcx, [r12 + (pages_len)];
                jae slow;
                movq rdx, [r12 + (pages_ptr)];
                movq rdx, [rdx + rcx * 8];
                andq rax, ((1 << SYMBOL_PAGE_BITS) - 1);
                jmp slot;
            dynamic:
                subq rax, (DYNAMIC_BASE);
                movq rcx, rax;
                shrq rcx, (PAGE_BITS + CHUNK_BITS);
                movq rdx, (chunks);
                cmpq rcx, [rdx + (MONOVEC_LEN)];
                jae slow;
                movq rdx, [rdx + (MONOVEC_PTR)];
                movq rdx, [rdx + rcx * 8];
                testq rdx, rdx;
                jz slow;
                movq rcx, rax;
                shrq rcx, (PAGE_BITS);
                andq rcx, ((1 << CHUNK_BITS) - 1);
                movq rdx, [rdx + rcx * 8];
                andq rax, ((1 << PAGE_BITS) - 1);
            slot:
                testq rdx, rdx;
                jz slow;
                movq rdx, [rdx + rax * 8];
                testq rdx, rdx;
                jz slow;
            }
            if copy {
                self.emit_fstring_copy(true, &resolved);
                monoasm! { &mut self.jit, jmp done; }
            } else {
                monoasm! { &mut self.jit,
                    movq rax, rdx;
                    jmp done;
                }
            }
        }
        let f = if copy {
            crate::builtins::symbol::runtime_symbol_to_string as *const () as u64
        } else {
            crate::builtins::symbol::runtime_symbol_name as *const () as u64
        };
        // Third argument is the name on a hit, None on a miss.
        monoasm! { &mut self.jit,
        slow:
            xorq rdx, rdx;
        resolved:
        }
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rdi, r12;
            movq rax, (f);
            call rax;
        }
        self.fpr_restore(using_fpr);
        monoasm! { &mut self.jit, done: }
    }

    /// GP::Rdx holds an exact String. A var table requires generic dup
    /// (copy hooks and finalizers), so exit before clobbering any state.
    pub(crate) fn emit_string_dup(&mut self, using_fpr: UsingFpr, deopt: &DestLabel) {
        let slow = self.jit.label();
        let done = self.jit.label();
        let f = crate::builtins::kernel::dup_bare_string as *const () as u64;
        let deopt = deopt.clone();
        monoasm! { &mut self.jit,
            cmpq [rdx + (RVALUE_OFFSET_VAR)], 0;
            jne deopt;
        }
        if !self.alloc_free_head_addr.is_null() {
            self.emit_fstring_copy(false, &slow);
            monoasm! { &mut self.jit, jmp done; }
        }
        monoasm! { &mut self.jit, slow: }
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rdi, rdx;
            movq rax, (f);
            call rax;
        }
        self.fpr_restore(using_fpr);
        monoasm! { &mut self.jit, done: }
    }

    /// Only process fstrings are guaranteed to own terminated buffers.
    fn guard_process_fstring(&mut self, slow: &DestLabel) {
        use crate::rvalue::PROCESS_FSTRING_MASK;
        let slow = slow.clone();
        monoasm! { &mut self.jit,
            movl rcx, [rdx + (RVALUE_OFFSET_FLAG)];
            andq rcx, (PROCESS_FSTRING_MASK);
            cmpq rcx, (PROCESS_FSTRING_MASK);
            jne slow;
        }
    }

    /// Copy GP::Rdx into a new String in GP::Rax. Symbol#to_s also
    /// accepts inline VM-local names. For dup, require a process fstring
    /// even on the inline path. The source survives allocator refill.
    fn emit_fstring_copy(&mut self, chilled: bool, slow: &DestLabel) {
        use crate::rvalue::{STRING_SHARED_ROOT_OFFSET, STRING_SHARED_TAG};
        let header = if chilled {
            RValue::symbol_string_header()
        } else {
            self.guard_process_fstring(slow);
            RValue::dup_string_header()
        };
        let long = self.jit.label();
        let tail = self.jit.label();
        monoasm! { &mut self.jit,
            cmpq [rdx + (RVALUE_OFFSET_ARY_CAPA)], (STRING_INLINE_CAP);
            ja long;
        }
        // No safepoint between lookup and copy. The stub preserves
        // rdx and returns null on refill rather than running GC.
        self.emit_alloc_cell(CellHeader::Imm(header), slow);
        monoasm! { &mut self.jit,
            movq [rax + (RVALUE_OFFSET_VAR)], 0;
        }
        // Copy length and inline storage; never inherit C API c_term.
        for off in (RVALUE_OFFSET_ARY_CAPA..crate::rvalue::STRING_TY_OFFSET).step_by(8) {
            monoasm! { &mut self.jit,
                movq rcx, [rdx + (off)];
                movq [rax + (off)], rcx;
            }
        }
        monoasm! { &mut self.jit,
            jmp tail;
        long:
        }
        if chilled {
            self.guard_process_fstring(slow);
        }
        self.emit_alloc_cell(CellHeader::Imm(header), slow);
        monoasm! { &mut self.jit,
            movq [rax + (RVALUE_OFFSET_VAR)], 0;
            movq rcx, (STRING_SHARED_TAG);
            movq [rax + (RVALUE_OFFSET_ARY_CAPA)], rcx;
            movq rcx, [rdx + (RVALUE_OFFSET_HEAP_PTR)];
            movq [rax + (RVALUE_OFFSET_HEAP_PTR)], rcx;
            movq rcx, [rdx + (RVALUE_OFFSET_HEAP_LEN)];
            movq [rax + (RVALUE_OFFSET_HEAP_LEN)], rcx;
            movq [rax + (STRING_SHARED_ROOT_OFFSET)], rdx;
        tail:
            movq rcx, [rdx + (crate::rvalue::STRING_TY_OFFSET)];
            andq rcx, (0xffffff);
            movq [rax + (crate::rvalue::STRING_TY_OFFSET)], rcx;
        }
    }

    pub(crate) fn emit_symbol_to_s(
        &mut self,
        sym: Value,
        data: (Vec<u8>, crate::value::Encoding, u8),
        using_fpr: UsingFpr,
    ) {
        let header = CellHeader::Imm(RValue::symbol_string_header());
        self.emit_short_string(header, data, |this| {
            let f = crate::builtins::symbol::symbol_to_string as *const () as u64;
            this.fpr_save(using_fpr);
            monoasm! { &mut this.jit,
                movq rdi, (sym.id());
                movq rax, (f);
                call rax;
            }
            this.fpr_restore(using_fpr);
        });
    }

    fn emit_short_string(
        &mut self,
        header: CellHeader,
        (bytes, ty, cr): (Vec<u8>, crate::value::Encoding, u8),
        fallback: impl FnOnce(&mut Self),
    ) {
        if self.alloc_free_head_addr.is_null() {
            fallback(self);
            return;
        }
        let slow = self.jit.label();
        let cont = self.jit.label();
        self.emit_alloc_cell(header, &slow);
        monoasm! { &mut self.jit,
            movq [rax + (RVALUE_OFFSET_VAR)], 0;  // var_table = None
            // The inline `SmallVec`'s capacity slot holds its length.
            movq [rax + (RVALUE_OFFSET_ARY_CAPA)], (bytes.len() as i32);
        }
        // Whole words, zero-padded past the end: the tail bytes sit
        // beyond the recorded length inside the same inline buffer.
        for (k, chunk) in bytes.chunks(8).enumerate() {
            let mut word = [0u8; 8];
            word[..chunk.len()].copy_from_slice(chunk);
            let off = RVALUE_OFFSET_INLINE as i32 + (k as i32) * 8;
            let w = u64::from_le_bytes(word);
            monoasm! { &mut self.jit,
                movq rcx, (w);
                movq [rax + (off)], rcx;
            }
        }
        monoasm! { &mut self.jit,
            movq [rax + (crate::rvalue::STRING_TY_OFFSET)], (crate::rvalue::string_tail_word(ty, cr) as i32);
            jmp  cont;
        slow:
        }
        fallback(self);
        monoasm! { &mut self.jit,
        cont:
        }
    }

    /// Store the call-site pc into the outgoing cont-frame slot
    /// (`[rsp]` = the callee frame's CFP+24). The 16-byte region was
    /// reserved by the preceding cont-mode `FprSave`, whose xmm saves
    /// sit above it — so this is a plain store, no rsp adjustment.
    /// See `AsmInst::ContFramePc`.
    pub(in crate::codegen) fn emit_cont_frame_pc(
        &mut self,
        call_site_pc: u64,
        window: Option<ISeqId>,
    ) {
        let pc = match window {
            Some(iseq) => {
                let iseq: usize = iseq.into();
                monoasm! { &mut self.jit,
                    movq [rsp + 8], (iseq as i32);
                }
                call_site_pc | crate::executor::LEAF_CALL_PC_TAG
            }
            None => call_site_pc,
        };
        if pc == 0 {
            // Clearing the slot after a leaf call (`AbstractState::send`).
            monoasm! { &mut self.jit,
                movq [rsp], 0;
            }
            return;
        }
        monoasm! { &mut self.jit,
            movq r11, (pc);
            movq [rsp], r11;
        }
    }

    /// Record `return_addr` — the address the callee will `ret` to — under
    /// this call site's `evict` id, so the `AsmInst::ChainExit` pushed just
    /// after the call can key its replay data by it (`register_chain_exit`).
    pub(super) fn set_deopt_with_return_addr(&mut self, return_addr: CodePtr, evict: AsmEvict) {
        self.asm_return_addr_table.insert(evict, return_addr);
    }

    ///
    /// Get method lfp.
    ///
    /// ### in
    /// - r14: lfp
    ///
    /// ### out
    /// - rax: method lfp
    ///
    fn get_method_lfp(&mut self, outer: usize) {
        if outer == 0 {
            self.lfp_into(GP::Rax);
        } else {
            monoasm!( &mut self.jit,
                movq rax, [r14 - (LFP_OUTER + fdisp())];
            );
            for _ in 0..outer - 1 {
                monoasm!( &mut self.jit,
                    movq rax, [rax];
                );
            }
        }
    }

    ///
    /// `==` / `!=` with an inline immediate fast path.
    ///
    /// `rdx = lhs`, `rcx = rhs`. If BOTH are non-heap, non-flonum
    /// immediates (Fixnum / nil / true / false / Symbol) the Ruby
    /// `==`/`!=` result is exactly bit (identity) equality, so it is
    /// produced inline. Float (`-0.0`/`0.0`, `NaN`), heap (`String`
    /// content, custom `==`), `BigInt`, and mixed numeric all fall
    /// through to the generic `cmp_*_values` C-call, which is
    /// correct for them. No receiver-class guard.
    ///
    /// ### out
    /// - rax: bool `Value` (fast path) or `Option<Value>` (slow)
    ///
    fn opt_eq_cmp(
        &mut self,
        lhs: SlotId,
        rhs: SlotId,
        kind: CmpKind,
        func: crate::executor::BinaryOpFn,
        is_func_call: bool,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    ) {
        self.load_rdx(lhs);
        self.load_rcx(rhs);
        let slow = self.jit.label();
        let done = self.jit.label();
        // Heap iff (bits & 0b111) == 0; Flonum iff (bits & 0b011) == 0b010.
        // Either operand heap/flonum -> generic C-call.
        monoasm!( &mut self.jit,
            movq rax, rdx;
            andq rax, 0b111;
            jz   slow;
            movq rax, rdx;
            andq rax, 0b011;
            cmpq rax, 0b010;
            jeq  slow;
            movq rax, rcx;
            andq rax, 0b111;
            jz   slow;
            movq rax, rcx;
            andq rax, 0b011;
            cmpq rax, 0b010;
            jeq  slow;
            // both identity-comparable immediates: result = bit-eq
            xorq rax, rax;
            cmpq rdx, rcx;
        );
        match kind {
            CmpKind::Eq => self.set_eq(),
            CmpKind::Ne => self.set_ne(),
            _ => unreachable!("opt_eq_cmp only handles Eq/Ne"),
        }
        monoasm!( &mut self.jit,
            jmp  done;
        slow:
        );
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq r8, (is_func_call as u64);
            // The operator's pc, for the helper (`Executor::site_pc`).
            movq rax, (pc.as_ptr() as u64);
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (func);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
        );
        self.fpr_restore(using_fpr);
        monoasm!( &mut self.jit,
        done:
        );
    }

    ///
    /// Generate new Array object according to `callid`.
    ///
    /// ### out
    ///
    /// - rax: result Option<Value>
    ///
    /// ### destroy
    ///
    /// - caller save registers
    ///
    fn new_array(&mut self, callid: CallSiteId, using_fpr: UsingFpr) {
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            movl rdx, (callid.get());
            lea  rcx, [r14 - (LFP_SELF + fdisp())];
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (runtime::gen_array);
            call rax;
        );
        self.fpr_restore(using_fpr);
    }

    fn new_hash(&mut self, args: SlotId, len: usize, using_fpr: UsingFpr) {
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            lea  rdx, [rbp - (jrbp_local(args))];
            movq rcx, (len);
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::gen_hash);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
        );
        self.fpr_restore(using_fpr);
    }

    fn new_range(&mut self, exclude_end: bool, using_fpr: UsingFpr) {
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rdx, rbx; // &mut Executor
            movq rcx, r12; // &mut Globals
            movl r8, (exclude_end as u32);
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::gen_range);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
        };
        self.fpr_restore(using_fpr);
    }

    fn to_a(
        &mut self,
        src: SlotId,
        using_fpr: UsingFpr,
        dst: SlotId,
        deopt: DestLabel,
        version: u32,
        pc: BytecodePtr,
    ) {
        let toa = self.jit.label();
        let exit = self.jit.label();
        let bop = self.jit.label();
        let bop_flag = self.bop_redefined_flags.clone();
        monoasm!( &mut self.jit,
            movq rax, [rbp - (jrbp_local(src))];
        );
        self.guard_rvalue(GP::Rax, ARRAY_CLASS, &toa);
        self.bind_label(exit.clone());

        self.select_page(1);
        self.bind_label(toa);
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, rax;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            movq rax, (pc.as_ptr() as u64);
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::to_a);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
        );
        self.fpr_restore(using_fpr);
        // An error is the main line's to handle. Otherwise the Ruby
        // `to_a` ran may have redefined a basic operator (#2198).
        monoasm!( &mut self.jit,
            testq rax, rax;
            jz   exit;
            cmpl [rip + bop_flag], (version as i32);
            jeq  exit;
        bop:
            movq [rbp - (jrbp_local(dst))], rax;
            movq rdi, (Value::symbol_from_str("_bop_guard").id());
            jmp  deopt;
        );
        self.select_page(0);
    }

    ///
    /// Get block handler of a current method frame.
    ///
    /// ### in
    /// - rax: method lfp
    ///
    /// ### out
    /// - rax: block handler
    ///
    /// `slot` (0: none): the `&block` parameter's slot in that frame; an
    /// assigned value is the answer, an empty slot (0, never assigned)
    /// means the block handler.
    ///
    /// ### destroy
    /// - rax, rdi
    ///
    fn block_arg_proxy(&mut self, outer: usize, slot: SlotId) {
        let exit = self.jit.label();
        if slot.0 != 0 {
            let from_frame = self.jit.label();
            let off = slot.0 as i32 * 8 + LFP_SELF;
            monoasm! { &mut self.jit,
                movq rdi, [rax - (off)];
                testq rdi, rdi;
                jz   from_frame;
                movq rax, rdi;
                jmp  exit;
            from_frame:
            };
        }
        monoasm! { &mut self.jit,
            movq rax, [rax - (LFP_BLOCK)];
            testq rax, 0b1;
            jeq exit;
            addq rax, ((outer << 2) + 2);
        exit:
        };
    }

    ///
    /// Get a block argument of current frame: as a value, or with
    /// `forward`, as a block handler to pass on.
    ///
    fn block_arg(&mut self, using_fpr: UsingFpr, call_site_bc_ptr: BytecodePtr, forward: bool) {
        let call_site_ptr_val = call_site_bc_ptr.as_ptr() as u64;
        let func = if forward {
            runtime::block_arg_forward as *const () as u64
        } else {
            runtime::block_arg as *const () as u64
        };
        self.fpr_save(using_fpr);
        self.lfp_into(GP::Rdx);
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rcx, (call_site_ptr_val);
            movq rax, (func);
            call rax;
        };
        self.fpr_restore(using_fpr);
    }

    ///
    /// Set self, req, opt and rest arguments on the callee frame.
    ///
    /// ### out
    /// - rax: None for error.
    ///
    /// ### destroy
    /// - caller save registers
    ///
    fn jit_set_arguments(&mut self, callid: CallSiteId, fid: FuncId, offset: usize) {
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, (callid.get());
            lea  rcx, [rsp - (RSP_LOCAL_FRAME)];   // callee_lfp
            movl r8, (fid.get());
            subq rsp, (offset);
            movq rax, (crate::runtime::jit_generic_set_arguments);
            call rax;
            addq rsp, (offset);
        }
    }

    ///
    /// Same proven asm shape as `jit_set_arguments`, but dispatches to
    /// the specialized `jit_forwarded_set_arguments` runtime helper.
    ///
    /// ### out
    /// - rax: None for error.
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(in crate::codegen::jitgen) fn jit_set_arguments_forwarded_helper(
        &mut self,
        callid: CallSiteId,
        fid: FuncId,
        offset: usize,
    ) {
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, (callid.get());
            lea  rcx, [rsp - (RSP_LOCAL_FRAME)];   // callee_lfp
            movl r8, (fid.get());
            subq rsp, (offset);
            movq rax, (crate::runtime::jit_forwarded_set_arguments);
            call rax;
            addq rsp, (offset);
        }
    }

    /// Integer comparison; result Value lands in the accumulator.
    pub(in crate::codegen::jitgen) fn emit_integer_cmp(&mut self, kind: CmpKind, lhs: GP, rhs: GP) {
        self.integer_cmp(kind, lhs, rhs);
    }

    /// Integer comparison against a tagged immediate; result Value lands in
    /// the accumulator.
    pub(in crate::codegen::jitgen) fn emit_integer_cmp_imm(
        &mut self,
        kind: CmpKind,
        lhs: GP,
        imm: i32,
    ) {
        self.integer_cmp_imm(kind, lhs, imm);
    }

    /// Method epilogue: tear down the frame and return.
    pub(in crate::codegen::jitgen) fn emit_ret(&mut self, check_deferred: bool) {
        // See the VM `Ret` opcode's twin gate (#1186): a frame returning
        // normally while owning the parked deferral (reachable in compiled
        // code via an OSR'd loop inside an `ensure` handler executing a
        // local `return`) must discard it. Emitted only for
        // handler-carrying iseqs; the call preserves rax (the return
        // value) around itself.
        if check_deferred {
            debug_assert_eq!(0, fdisp(), "a frameless body has no handler");
            let no_defer = self.jit.label();
            monoasm! { &mut self.jit,
                movq rdi, [rbx + (EXECUTOR_DEFERRED_TOP)];
                cmpq rdi, r14;
                jne  no_defer;
                pushq rax;
                movq rdi, rbx;
                movq rax, (runtime::discard_deferred_on_ret);
                call rax;
                popq rax;
            no_defer:
            };
        }
        self.epilogue();
    }

    /// Return through the method-return path, resuming the caller at `pc + 1`.
    // `_loop_jit_spill_bytes` is deliberately unused, like the other
    // `entry_raise` exits (`emit_raise` etc.): x86's VM frames are
    // rbp-relative, so a stale `rsp` at the resume is unobservable.
    pub(in crate::codegen::jitgen) fn emit_method_ret(
        &mut self,
        pc: BytecodePtr,
        _loop_jit_spill_bytes: usize,
    ) {
        monoasm! { &mut self.jit,
            movq r13, ((pc + 1).as_ptr());
        };
        self.method_return();
    }

    /// Non-local exit through the block-break path, resuming at `pc + 1`.
    pub(in crate::codegen::jitgen) fn emit_block_break(
        &mut self,
        pc: BytecodePtr,
        _loop_jit_spill_bytes: usize,
    ) {
        monoasm! { &mut self.jit,
            movq r13, ((pc + 1).as_ptr());
        };
        self.block_break();
    }

    /// Dense-integer `case` dispatch (cond fixnum in rdi). Build a jump table of
    /// absolute branch-target addresses, range-check `[min, max]`, then index
    /// it with `cond - min`.
    pub(in crate::codegen::jitgen) fn emit_opt_case(
        &mut self,
        max: u16,
        min: u16,
        else_dest: DestLabel,
        branch_dests: Box<[DestLabel]>,
    ) {
        // generate a jump table.
        let jump_table = self.jit.const_align8();
        for dest_label in branch_dests.iter() {
            self.jit.abs_address(dest_label.clone());
        }

        monoasm! {&mut self.jit,
            sarq rdi, 1;
            cmpq rdi, (max);
            jgt  else_dest;
            subq rdi, (min);
            jlt  else_dest;
            lea  rax, [rip + jump_table];
            jmp  [rax + rdi * 8];
        };
    }

    /// Inline-cache class-version guard: deopt if the global class version moved
    /// since compilation. `position`/`with_recovery` drive x86 recompilation.
    pub(in crate::codegen::jitgen) fn emit_guard_class_version(
        &mut self,
        class_version: DestLabel,
        position: Option<BytecodePtr>,
        with_recovery: bool,
        deopt: DestLabel,
    ) {
        self.guard_class_version(class_version, position, with_recovery, &deopt);
    }

    /// Write the callee frame's meta/outer/block fields before a call. The
    /// store-dependent block info is pre-resolved by the dispatcher.
    pub(in crate::codegen::jitgen) fn emit_setup_method_frame(
        &mut self,
        meta: Meta,
        outer_lfp: Option<Lfp>,
        block_fid: Option<FuncId>,
        block_arg: Option<SlotId>,
    ) {
        self.setup_method_frame(meta, outer_lfp, block_fid, block_arg);
    }

    /// Marshal the call arguments into the callee frame (`offset` is the callee
    /// scratch-area size, pre-resolved by the dispatcher).
    pub(in crate::codegen::jitgen) fn emit_set_arguments(
        &mut self,
        callid: CallSiteId,
        callee_fid: FuncId,
        offset: usize,
    ) {
        self.jit_set_arguments(callid, callee_fid, offset);
    }

    /// Main-body recompile point (`AsmInst::RecompileDeopt`): deopt now and
    /// recompile the method/loop once the unit's one shared budget word
    /// (`Codegen::unit_recompile_counter`, see `unit_recompile_budget`) runs
    /// out — every such exit of the unit draws on it.
    pub(in crate::codegen::jitgen) fn emit_unit_recompile_deopt(
        &mut self,
        position: Option<BytecodePtr>,
        deopt: &DestLabel,
        // x86 recompiles in place (no extern-boundary panic surfaced here), so
        // the aarch64-only error side-exit is unused.
        _error: Option<&DestLabel>,
        reason: RecompileReason,
    ) {
        let counter = self
            .unit_recompile_counter
            .clone()
            .expect("RecompileDeopt lowered outside jit_compile");
        self.recompile_and_deopt(position, deopt, reason, counter)
    }

    /// Method prologue. Always succeeds on x86 (the bool result mirrors the
    /// aarch64 twin, which bails on an over-large frame).
    pub(in crate::codegen::jitgen) fn emit_init(
        &mut self,
        info: FnInitInfo,
        prologue_offset: PrologueOffset,
    ) {
        self.init_func(&info, prologue_offset.unwrap_concrete());
    }

    /// Per-method ivar-cache preparation: ensure the heap ivar table is large
    /// enough (extending it via a runtime call if not). `heap_len` is `None`
    /// for a frozen / inline-only self (no-op); the value is pre-resolved by the
    /// dispatcher.
    ///
    /// *keep_pool*: the GP pool registers are live across the check (a
    /// frameless block entered with parameters in them), so the call
    /// that extends the table saves them.
    ///
    pub(in crate::codegen::jitgen) fn emit_preparation(
        &mut self,
        heap_len: Option<usize>,
        keep_pool: bool,
    ) {
        if let Some(heap_len) = heap_len {
            let fail = self.jit.label();
            let exit = self.jit.label();
            monoasm!(&mut self.jit,
                movq rdi, [r14 - (LFP_SELF + fdisp())];
                movq rsi, (heap_len);
                movq rdx, [rdi + (RVALUE_OFFSET_VAR as i32)];
                // check var_table is not None
                testq rdx, rdx;
                jz   fail;
                // check capa is not 0
                cmpq [rdx + (MONOVEC_CAPA)], 0; // capa
                jz   fail;
                // check len >= heap_len
                cmpq [rdx + (MONOVEC_LEN)], rsi; // len
                jlt  fail;
            exit:
            );
            assert_eq!(0, self.jit.get_page());
            self.jit.select_page(1);
            monoasm!( &mut self.jit,
            fail:
            );
            if keep_pool {
                // Four words: the stack stays aligned as it was.
                monoasm!( &mut self.jit,
                    pushq r8;
                    pushq r9;
                    pushq r10;
                    pushq r11;
                );
            }
            monoasm!( &mut self.jit,
                movq rax, (extend_ivar);
                call rax;
            );
            if keep_pool {
                monoasm!( &mut self.jit,
                    popq r11;
                    popq r10;
                    popq r9;
                    popq r8;
                );
            }
            monoasm!( &mut self.jit,
                // The call clobbered rdi; the fall-through path leaves
                // `self` in it, and a frameless callee's entry relies on
                // that (`note_rdi_holds` in the frameless `InitMethod`).
                movq rdi, [r14 - (LFP_SELF + fdisp())];
                jmp exit;
            );
            self.jit.select_page(0);
        }
    }

    /// Loop-JIT entry stack setup: pin `rsp` to this frame's canonical depth.
    pub(in crate::codegen::jitgen) fn emit_loop_jit_rsp_bump(&mut self, offset: LoopRspOffset) {
        // Pin rather than subtract, for the same reason aarch64 does: this
        // body is reached from *either* producer of a frame — the VM's
        // `init_method`, which reserves the iseq's local area and knows
        // nothing of spill slots, or a JIT prologue, which reserves that
        // plus this unit's spill region — so subtracting from the inherited
        // `rsp` would count the spill region twice on the prologue path.
        //
        // x86 is insensitive to the *addressing* consequences (its frames
        // are rbp-relative, so a body at the wrong depth still reads its own
        // slots correctly), but the inlined frames it builds below `rsp` do
        // move, and `resolve_specialized_id_chain`'s rbp-to-rbp distances
        // are fixed at compile time.
        let below = offset.unwrap_concrete();
        debug_assert_eq!(0, fdisp(), "a frameless body has no loop");
        monoasm! { &mut self.jit, lea rsp, [rbp - (below as i32)]; }
    }

    /// Load a heap-spilled instance variable into `dst`, substituting
    /// nil for an out-of-range (non-self) or unset slot.
    pub(in crate::codegen::jitgen) fn emit_load_ivar_heap(
        &mut self,
        ivarid: IvarId,
        is_object_ty: bool,
        self_: bool,
        dst: GP,
    ) {
        self.load_ivar_heap(ivarid, is_object_ty, self_, dst);
    }

    // ---- defined? runtime-call family (delegate to the existing helpers) ----

    // ---- generic binary-op runtime calls (delegate to the helpers) ----

    pub(in crate::codegen::jitgen) fn emit_opt_eq_cmp(
        &mut self,
        lhs: SlotId,
        rhs: SlotId,
        kind: CmpKind,
        func: crate::executor::BinaryOpFn,
        is_func_call: bool,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    ) {
        self.opt_eq_cmp(lhs, rhs, kind, func, is_func_call, pc, using_fpr);
    }

    // ---- regexp build / kw-rest fixup runtime calls ----

    pub(in crate::codegen::jitgen) fn emit_check_kw_rest(&mut self, slot: SlotId) {
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            cmpq [rbp - (jrbp_local(slot))], (NIL_VALUE);
            jne  exit;
            movq rax, (runtime::empty_hash);
            call rax;
            movq [rbp - (jrbp_local(slot))], rax;
        exit:
        };
    }

    pub(in crate::codegen::jitgen) fn emit_expand_array(
        &mut self,
        dst: SlotId,
        len: usize,
        rest_pos: Option<usize>,
        using_fpr: UsingFpr,
        bop: DestLabel,
        version: u32,
        pc: BytecodePtr,
    ) {
        let rest = if let Some(rest_pos) = rest_pos {
            rest_pos + 1
        } else {
            0
        };
        let bop_flag = self.bop_redefined_flags.clone();
        let bop_exit = self.jit.label();
        let done = self.jit.label();
        // The fast path (when emitted) falls through to the runtime call
        // below on `slow`, and jumps past it on success.
        let fast = self.expand_array_fast_path(dst, len, rest_pos);
        self.fpr_save(using_fpr);
        // `src` is already in rdx (loaded by the caller). Args:
        // rdi = &mut Executor, rsi = &mut Globals, rdx = src, rcx = &dst,
        // r8 = len, r9 = rest.
        monoasm!( &mut self.jit,
            lea rcx, [rbp - (jrbp_local(dst))];
            movq r8, (len);
            movq r9, (rest);
            movq rdi, rbx;
            movq rsi, r12;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            movq rax, (pc.as_ptr() as u64);
            movq [rbx + (EXECUTOR_SITE_PC)], rax;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            movq rax, [rbx + (EXECUTOR_CFP)];
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], rax;
            movq rax, (runtime::expand_array);
            call rax;
            movq [rbx + (EXECUTOR_JIT_HELPER_CFP)], 0;
        );
        self.fpr_restore(using_fpr);
        // An error is the main line's to handle. Otherwise the `#to_ary`
        // the call ran may have redefined a basic operator (#2198).
        monoasm!( &mut self.jit,
            testq rax, rax;
            jz   done;
            cmpl [rip + bop_flag], (version as i32);
            jne  bop_exit;
        done:
        );
        self.select_page(1);
        monoasm!( &mut self.jit,
        bop_exit:
            movq rdi, (Value::symbol_from_str("_bop_guard").id());
            jmp  bop;
        );
        self.select_page(0);
        if let Some(exit) = fast {
            self.jit.bind_label(exit);
        }
    }

    ///
    /// `AsmInst::ExpandArrayGuarded`: the fast path below alone, its slow
    /// side leaving through *deopt*.
    ///
    pub(in crate::codegen::jitgen) fn emit_expand_array_guarded(
        &mut self,
        dst: SlotId,
        len: usize,
        deopt: &DestLabel,
    ) {
        let exit = self
            .expand_array_fast_path(dst, len, None)
            .expect("a guarded expansion is one the fast path covers");
        monoasm! { &mut self.jit,
            jmp deopt;
        }
        self.jit.bind_label(exit);
    }

    ///
    /// The no-`#to_ary`, no-rest fast path of `AsmInst::ExpandArray`: when
    /// `src` (rdx) is already an `Array` holding at least `len` elements,
    /// destructuring is just `len` moves onto the destination slots — no
    /// `respond_to?`/`#to_ary` dispatch, no nil padding, nothing that can
    /// raise. Everything else jumps to `slow` (the full `runtime::expand_array`
    /// call, which re-derives its own view of `src`).
    ///
    /// Returns the `exit` label the caller must bind after the runtime call
    /// (which doubles as the fall-through `slow` target), or `None` when no
    /// fast path was emitted and the runtime call stands alone as before.
    ///
    /// A `rest_pos` site (`a, *b = …`) allocates the rest `Array`, so it stays
    /// on the runtime path, as do wide destructurings whose unrolled copy
    /// would outweigh the call it replaces.
    ///
    fn expand_array_fast_path(
        &mut self,
        dst: SlotId,
        len: usize,
        rest_pos: Option<usize>,
    ) -> Option<DestLabel> {
        const MAX_INLINE_EXPAND: usize = 8;
        if rest_pos.is_some() || len == 0 || len > MAX_INLINE_EXPAND {
            return None;
        }
        let heap = self.jit.label();
        let copy = self.jit.label();
        let slow = self.jit.label();
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            testq rdx, 0b111;                                   // immediate?
            jnz  slow;
            cmpb [rdx + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
            jne  slow;
            movq rax, [rdx + (RVALUE_OFFSET_ARY_CAPA)];
            cmpq rax, (ARRAY_INLINE_CAPA);
            jgt  heap;
            // Inline buffer: rax is the length, the elements follow in place.
            cmpq rax, (len);
            jlt  slow;
            lea  rcx, [rdx + (RVALUE_OFFSET_INLINE)];
        copy:
        }
        // `dst` descends: slot `dst.0 + i` sits `i * 8` below `&dst`.
        for i in 0..len {
            let src_disp = (i * 8) as i32;
            let dst_disp = jrbp_local(dst) + (i * 8) as i32;
            monoasm! { &mut self.jit,
                movq rax, [rcx + (src_disp)];
                movq [rbp - (dst_disp)], rax;
            }
        }
        monoasm! { &mut self.jit,
            // Non-null rax: `expand_array` signals errors with a null return,
            // and the caller's `handle_error` checks it.
            movq rax, 1;
            jmp  exit;
        }

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        heap:
            // Spilled buffer: rax is the capacity, the length lives beside
            // the pointer.
            movq rcx, [rdx + (RVALUE_OFFSET_HEAP_LEN)];
            cmpq rcx, (len);
            jlt  slow;
            movq rcx, [rdx + (RVALUE_OFFSET_HEAP_PTR)];
            jmp  copy;
        }
        self.jit.select_page(0);
        // The runtime call the caller emits next *is* the slow path.
        self.jit.bind_label(slow);
        Some(exit)
    }

    // ---- method definition (the former per-arch arms, verbatim) ----

    // ---- exception / non-local control flow (former per-arch arms) ----

    // The `_loop_jit_spill_bytes` params mirror the aarch64 twins, which undo
    // the loop-JIT sp-bump before resuming the VM. x86's VM frame is
    // rbp-relative, so a stale rsp is harmless and the bump is ignored here.
    pub(in crate::codegen::jitgen) fn emit_raise(&mut self, _loop_jit_spill_bytes: usize) {
        let raise = self.entry_raise();
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, rax;
            movq rax, (runtime::raise_err);
            call rax;
            jmp  raise;
        };
    }

    pub(in crate::codegen::jitgen) fn emit_ensure_end(
        &mut self,
        pc: BytecodePtr,
        _loop_jit_spill_bytes: usize,
        spliced_break: Option<LSplicedArm>,
        spliced_ret: Option<LSplicedArm>,
    ) -> bool {
        let raise = self.entry_raise();
        debug_assert_eq!(0, fdisp(), "a frameless body has no ensure");
        if spliced_break.is_none() && spliced_ret.is_none() {
            // The plain form asks one question — "is a deferred unwind
            // parked for this frame?" — and the answer reaching *compiled*
            // code is always no. `defer_unwind` has five call sites: three
            // in `handle_error`, each immediately followed by
            // `ErrorReturn::goto(ensure)`, which resumes the **VM** (so the
            // body and its `EnsureEnd` run interpreted from there), and two
            // in the splice helpers, which pair with `ensure_end_spliced`
            // below rather than with this call. Nor can the body's own
            // raise arrive here: bytecodegen compiles a *separate* copy of
            // the body for the exception edge, ending in `raise`
            // (`rescue_pc`), so an exception never reaches this
            // `EnsureEnd` at all.
            //
            // Rather than rest on that, gate the call on the same one-word
            // mirror `emit_ret` tests (#1186): a compare and a not-taken
            // branch on the normal path, with the old sequence intact
            // behind it. When the mirror *does* name this frame,
            // `finish_ensure` re-raises the deferral, so the gate's taken
            // path always ends in the raise — it is a slow path, never a
            // second way to continue.
            let cont = self.jit.label();
            monoasm! { &mut self.jit,
                movq rdi, [rbx + (EXECUTOR_DEFERRED_TOP)];
                cmpq rdi, r14;
                jne  cont;
                movq rdi, rbx;
                movq rax, (runtime::ensure_end);
                call rax;
                testq rax, rax;
                jz   cont;
                movq r13, (pc.as_ptr());
                jmp  raise;
            cont:
            };
            return true;
        }
        // Spliced form (#1185): the runtime dispatch classifies the deferred
        // unwind — rax = code (0 continue / 1 re-raise / 2 deliver break /
        // 3 deliver return / 4 hand break on / 5 hand return on), rdx = the
        // delivered value for 2 / 3. A delivery arm is the same machine
        // sequence as `BlockBreakSpecialized` / `MethodRetSpecialized` with
        // the value moved into rax first; a hand-on arm is the tail of
        // `emit_spliced_exit_to_outer` — the marker in rax, teardown to the
        // frame the next host called, whose `ret` lands at that host's
        // landing. A code whose arm was not emitted falls through to the
        // re-raise, whose `entry_raise` surfaces the (error-less) state as
        // a fatal — by construction the runtime only returns codes for the
        // kinds and arms this unit spliced.
        //
        // The same one-word gate as the plain form first: the region's
        // *normal* completion reaches this `EnsureEnd` far more often than
        // a spliced exit does, and with no deferral parked for this frame
        // the dispatch could only answer "continue".
        //
        // For each kind whose arm hands on, the dispatch is given the next
        // host's LFP (read off the chain at the arm's static offset, as the
        // exit read this host's) to re-key the deferral on; null means
        // this arm delivers.
        let cont = self.jit.label();
        let reraise = self.jit.label();
        monoasm! { &mut self.jit,
            movq rdi, [rbx + (EXECUTOR_DEFERRED_TOP)];
            cmpq rdi, r14;
            jne  cont;
            movq rdi, rbx;
        };
        match spliced_break {
            Some(LSplicedArm::Hop { host, .. }) => monoasm! { &mut self.jit,
                lea  rsi, [rbp + (host as i32 - fdisp())];
                movq rsi, [rsi - (BP_CFP + CFP_LFP)];
            },
            _ => monoasm! { &mut self.jit,
                xorq rsi, rsi;
            },
        }
        match spliced_ret {
            Some(LSplicedArm::Hop { host, .. }) => monoasm! { &mut self.jit,
                lea  rdx, [rbp + (host as i32 - fdisp())];
                movq rdx, [rdx - (BP_CFP + CFP_LFP)];
            },
            _ => monoasm! { &mut self.jit,
                xorq rdx, rdx;
            },
        }
        monoasm! { &mut self.jit,
            movq rax, (runtime::ensure_end_spliced);
            call rax;
            testq rax, rax;
            jz   cont;
            cmpq rax, 1;
            jeq  reraise;
        };
        for (kind, arm) in [
            (SplicedExitKind::Break, spliced_break),
            (SplicedExitKind::MethodReturn, spliced_ret),
        ] {
            let Some(arm) = arm else { continue };
            let skip = self.jit.label();
            match arm {
                LSplicedArm::Final { teardown } => {
                    let code: i64 = match kind {
                        SplicedExitKind::Break => 2,
                        SplicedExitKind::MethodReturn => 3,
                    };
                    monoasm! { &mut self.jit,
                        cmpq rax, (code);
                        jne  skip;
                        movq rax, rdx;
                    };
                    self.method_return_specialized(teardown);
                }
                LSplicedArm::Hop { callee, .. } => {
                    let code: i64 = match kind {
                        SplicedExitKind::Break => 4,
                        SplicedExitKind::MethodReturn => 5,
                    };
                    let tag = kind.outer_tag();
                    monoasm! { &mut self.jit,
                        cmpq rax, (code);
                        jne  skip;
                        movq rax, (tag);
                    };
                    self.method_return_specialized(callee);
                }
            }
            self.jit.bind_label(skip);
        }
        monoasm! { &mut self.jit,
        reraise:
            movq r13, (pc.as_ptr());
            jmp  raise;
        cont:
        };
        true
    }

    /// Stage 1' write-through: store the raw f64 in `src` (this frame's
    /// fpr, pool or spill) to `[rbp + disp]` — an outer frame's `Sf`
    /// home. `None` elides the store (the binding was widened after
    /// emission). Goes through rax: a plain 8-byte copy, no boxing.
    pub(in crate::codegen::jitgen) fn emit_store_outer_fpr_home_f(
        &mut self,
        src: OuterFprSrc,
        disp: Option<i64>,
        base: usize,
    ) {
        let Some(disp) = disp else { return };
        let disp =
            i32::try_from(disp).expect("outer fpr home displacement out of i32 range") - fdisp();
        match src {
            OuterFprSrc::Fpr(src) => match PhysMap::new(base).resolve(src) {
                FPRegLoc::Xmm(p) => monoasm! { &mut self.jit,
                    vmovq [rbp + (disp)], xmm(p);
                },
                FPRegLoc::Spill(off) => monoasm! { &mut self.jit,
                    movq rax, [rbp - (off)];
                    movq [rbp + (disp)], rax;
                },
            },
            OuterFprSrc::Imm(bits) => monoasm! { &mut self.jit,
                movq rax, (bits);
                movq [rbp + (disp)], rax;
            },
        }
    }

    /// Stage-C loop-entry init: guard that the Value in `src` is a Float
    /// (jump to `deopt` otherwise, offending value in rdi), unbox it into
    /// xmm0, and store the raw f64 to `[rbp + disp]` — the adopted outer
    /// view's spill home.
    ///
    /// ### destroy
    /// - rax, rdi, xmm0
    pub(in crate::codegen::jitgen) fn emit_guard_float_to_outer_home_f(
        &mut self,
        src: GP,
        disp: i64,
        deopt: &DestLabel,
    ) {
        let disp = i32::try_from(disp).expect("outer home displacement out of i32 range") - fdisp();
        self.float_to_f64(src, 0, deopt);
        monoasm! { &mut self.jit,
            vmovq [rbp + (disp)], xmm0;
        }
    }

    /// Stage 1'' surrender write: raw f64 at `[rbp + disp]` (the owner's
    /// spill home) into xmm0, boxed via `f64_to_val`, and stored to the
    /// owner's slot through the chain (same addressing as
    /// `store_dyn_var_specialized`).
    ///
    /// ### destroy
    /// - rax, rcx, xmm0
    pub(in crate::codegen::jitgen) fn emit_box_outer_home_to_dynvar(
        &mut self,
        disp: i64,
        offset: usize,
        reg: SlotId,
    ) {
        let disp = i32::try_from(disp).expect("outer home displacement out of i32 range") - fdisp();
        let f64_to_val = self.f64_to_val.clone();
        monoasm! { &mut self.jit,
            vmovq xmm0, [rbp + (disp)];
            call f64_to_val;
        }
        self.store_dyn_var_specialized(offset, reg, GP::Rax);
    }

    /// Stage 3a home read: raw f64 from `[rbp + disp]` into `dst` (this
    /// frame's fpr, pool or spill). Twin of `emit_store_outer_fpr_home_f`.
    pub(in crate::codegen::jitgen) fn emit_load_outer_fpr_home_f(
        &mut self,
        dst: FPReg,
        disp: i64,
        base: usize,
    ) {
        let disp =
            i32::try_from(disp).expect("outer fpr home displacement out of i32 range") - fdisp();
        match PhysMap::new(base).resolve(dst) {
            FPRegLoc::Xmm(p) => monoasm! { &mut self.jit,
                vmovq xmm(p), [rbp + (disp)];
            },
            FPRegLoc::Spill(off) => monoasm! { &mut self.jit,
                movq rax, [rbp + (disp)];
                movq [rbp - (off)], rax;
            },
        }
    }

    ///
    /// `SplicedExitToOuter` (#1185, stage 2) — the exit's own frame has no
    /// `ensure`, but an intermediate frame of the inlined chain does.
    ///
    /// Build the break / method-return error here, where `vm.cfp()` is
    /// still the exiting frame (that is what resolves a `break`'s target),
    /// but key the deferral on the *host* frame's LFP, which sits at
    /// `[host_rbp - (BP_CFP + CFP_LFP)]`. Then set rbp to the frame the
    /// host called and `leave; ret`: that lands at the host's call site
    /// with `kind.outer_tag()` in rax, which `emit_spliced_exit_landing`
    /// picks up. A degenerate error (`LocalJumpError`) tears nothing down
    /// and raises generically from this exit's own pc.
    ///
    /// ### in
    /// - rdx: the exit value
    ///
    pub(in crate::codegen::jitgen) fn emit_spliced_exit_to_outer(
        &mut self,
        kind: SplicedExitKind,
        host: usize,
        callee: usize,
        expect: usize,
        pc: BytecodePtr,
    ) {
        debug_assert_eq!(0, fdisp(), "a frameless body has no spliced exit");
        let raise = self.entry_raise();
        let f = match kind {
            SplicedExitKind::Break => runtime::defer_block_break_at as *const u8,
            SplicedExitKind::MethodReturn => runtime::defer_method_return_at as *const u8,
        };
        let tag = kind.outer_tag();
        let cont = self.jit.label();
        monoasm! { &mut self.jit,
            lea  rcx, [rbp + (host as i32 - fdisp())];
            movq rcx, [rcx - (BP_CFP + CFP_LFP)];
            lea  r8, [rbp + (expect as i32 - fdisp())];
            movq r8, [r8 - (BP_CFP + CFP_LFP)];
            movq rdi, rbx;
            movq rsi, r12;
            movq rax, (f);
            call rax;
            testq rax, rax;
            jz   cont;
            movq r13, (pc.as_ptr());
            jmp  raise;
        cont:
            movq rax, (tag);
        };
        self.method_return_specialized(callee);
    }

    ///
    /// The host-side half of the same splice: recognize the marker a
    /// `SplicedExitToOuter` returned with and branch to *dest*, the
    /// outline bridge into this frame's `ensure` body. A normal return
    /// value can never equal the marker (see `SplicedExitKind::outer_tag`),
    /// so this falls through untouched.
    ///
    pub(in crate::codegen::jitgen) fn emit_spliced_exit_landing(
        &mut self,
        kind: SplicedExitKind,
        dest: &DestLabel,
    ) {
        let tag = kind.outer_tag();
        monoasm! { &mut self.jit,
            cmpq rax, (tag);
            jeq  dest;
        };
    }

    // ---- generic yield (former per-arch arm) ----

    pub(in crate::codegen::jitgen) fn emit_yield(
        &mut self,
        callid: CallSiteId,
        simple: Option<(SlotId, usize)>,
        proc: Option<SlotId>,
        splat: Option<SlotId>,
        error: &DestLabel,
        evict: AsmEvict,
    ) {
        let return_addr = self.gen_yield(callid, simple, proc, splat, error);
        self.set_deopt_with_return_addr(return_addr, evict);
    }

    // ---- &block forwarding (former per-arch arms) ----

    pub(in crate::codegen::jitgen) fn emit_block_arg_proxy(
        &mut self,
        ret: SlotId,
        outer: usize,
        slot: SlotId,
    ) {
        self.get_method_lfp(outer);
        self.block_arg_proxy(outer, slot);
        self.store_rax(ret);
    }

    pub(in crate::codegen::jitgen) fn emit_block_arg(
        &mut self,
        ret: SlotId,
        using_fpr: UsingFpr,
        call_site_bc_ptr: BytecodePtr,
        error: &DestLabel,
        forward: bool,
    ) {
        self.block_arg(using_fpr, call_site_bc_ptr, forward);
        self.handle_error(error);
        self.store_rax(ret);
    }

    ///
    /// rax <- the `&block` parameter as a condition, or with `yields`,
    /// whether `blk.call` on it is a `yield` (`AsmInst::BlockParamTest`).
    ///
    /// ### destroy
    /// - rdi
    ///
    pub(in crate::codegen::jitgen) fn emit_block_param_test(
        &mut self,
        outer: usize,
        slot: SlotId,
        yields: bool,
    ) {
        let exit = self.jit.label();
        let off = slot.0 as i32 * 8 + LFP_SELF;
        self.get_method_lfp(outer);
        monoasm! { &mut self.jit,
            movq rdi, rax;
        };
        if yields {
            monoasm! { &mut self.jit,
                movq rax, (FALSE_VALUE);
            };
            if slot.0 != 0 {
                monoasm! { &mut self.jit,
                    cmpq [rdi - (off)], 0;
                    jne  exit;
                };
            }
            monoasm! { &mut self.jit,
                movq rdi, [rdi - (LFP_BLOCK)];
                // A literal block's proxy or a bare Symbol is an immediate;
                // no block is 0 or nil, and a Proc is called as one.
                testq rdi, 0b111;
                jz   exit;
                cmpq rdi, (NIL_VALUE);
                jeq  exit;
                testb [r12 + (GLOBALS_PROC_CALL_REDEFINED as i32)], 1;
                jnz  exit;
                movq rax, (TRUE_VALUE);
            };
        } else {
            if slot.0 != 0 {
                monoasm! { &mut self.jit,
                    movq rax, [rdi - (off)];
                    testq rax, rax;
                    jnz  exit;
                };
            }
            monoasm! { &mut self.jit,
                movq rdi, [rdi - (LFP_BLOCK)];
                movq rax, (NIL_VALUE);
                testq rdi, rdi;
                jz   exit;
                cmpq rdi, (NIL_VALUE);
                jeq  exit;
                movq rax, (TRUE_VALUE);
            };
        }
        self.jit.bind_label(exit);
    }

    ///
    /// *ret* <- the receiver of `blk.call` on the `&block` parameter
    /// (`AsmInst::BlockParamRecv`).
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(in crate::codegen::jitgen) fn emit_block_param_recv(
        &mut self,
        ret: SlotId,
        outer: usize,
        slot: SlotId,
        using_fpr: UsingFpr,
        pc: BytecodePtr,
        deopt: &DestLabel,
    ) {
        let slow = self.jit.label();
        let exit = self.jit.label();
        self.get_method_lfp(outer);
        if slot.0 != 0 {
            let off = slot.0 as i32 * 8 + LFP_SELF;
            monoasm! { &mut self.jit,
                cmpq [rax - (off)], 0;
                jne  slow;
            };
        }
        monoasm! { &mut self.jit,
            movq rax, [rax - (LFP_BLOCK)];
            testq rax, 0b111;
            jz   slow;
            cmpq rax, (NIL_VALUE);
            jeq  slow;
            testb [r12 + (GLOBALS_PROC_CALL_REDEFINED as i32)], 1;
            jnz  slow;
            // The call is a `yield`: nothing reads the receiver.
            movq rax, (TRUE_VALUE);
        exit:
        };
        self.store_rax(ret);

        self.select_page(1);
        self.jit.bind_label(slow);
        self.fpr_save(using_fpr);
        self.lfp_into(GP::Rdx);
        monoasm! { &mut self.jit,
            movq rdi, rbx;
            movq rsi, r12;
            movq rcx, (pc.as_ptr() as u64);
            movq rax, (runtime::block_param_recv_ready);
            call rax;
        };
        self.fpr_restore(using_fpr);
        monoasm! { &mut self.jit,
            testq rax, rax;
            jz   deopt;
            jmp  exit;
        };
        self.select_page(0);
    }

    // ---- heap instance-variable store (former per-arch arm) ----

    pub(in crate::codegen::jitgen) fn emit_store_ivar_heap(
        &mut self,
        src: GP,
        ivarid: IvarId,
        is_object_ty: bool,
        using_fpr: UsingFpr,
        wb: bool,
    ) {
        self.store_ivar_heap(src, ivarid, is_object_ty, using_fpr, wb);
    }
}

impl Codegen {
    ///
    /// Generate machine code for *ir*. (x86 half of the per-arch `gen_asm`
    /// the shared `gen_machine_code` driver calls; the aarch64 half is in
    /// `arch/aarch64/compile/mod.rs`.)
    ///
    pub(in crate::codegen::jitgen) fn gen_asm(
        &mut self,
        ir: AsmIr,
        store: &Store,
        frame: &mut AsmInfo,
        entry: Option<DestLabel>,
        exit: Option<BasicBlockId>,
        class_version: DestLabel,
        // Whether this block is fall-through reachable. Only the aarch64 backend
        // acts on it (to drop a dead `b skip` over inline side-exit handlers);
        // x86 lays its handlers on the cold page via `select_page`, so there is
        // no skip branch to elide and the flag is unused here.
        _fallthrough_in: bool,
    ) {
        let ends_unconditionally = ir.ends_unconditionally();
        let mut side_exits = SideExitLabels::new();
        #[cfg(feature = "deopt")]
        let mut deopt_table: HashMap<(BytecodePtr, WriteBack, u32, bool), (DestLabel, u32)> =
            HashMap::default();
        #[cfg(not(feature = "deopt"))]
        let mut deopt_table: HashMap<(BytecodePtr, WriteBack, u32, bool), DestLabel> =
            HashMap::default();
        type RecompileKey = (
            BytecodePtr,
            WriteBack,
            RecompileReason,
            RecompileTarget,
            u32,
            bool,
        );
        #[cfg(feature = "deopt")]
        let mut recompile_table: HashMap<RecompileKey, (DestLabel, u32)> = HashMap::default();
        #[cfg(not(feature = "deopt"))]
        let mut recompile_table: HashMap<RecompileKey, DestLabel> = HashMap::default();
        let loop_jit_spill_bytes = frame.loop_jit_spill_bytes;
        let base = frame.base_stack_offset;
        // §9 (9a, first brick): reify the isolated side-exit handler block into a
        // whole-region `Lir` buffer, then drain it through `encode_linst` below
        // instead of emitting each handler inline. Byte-identical (immediate
        // drain, no allocation pass yet); the labels are still created eagerly so
        // the main body can reference them. This is the seam the future
        // physical-allocation pass slots into (between buffering and the drain).
        let mut lir = Lir::new();
        #[cfg(feature = "deopt")]
        let mut created_at_iter = ir.created_at.into_iter();
        for side_exit in ir.side_exit {
            #[cfg(feature = "deopt")]
            let created_at = created_at_iter.next().flatten();
            #[cfg(feature = "deopt")]
            let mut exit_id = u32::MAX;
            let label = match side_exit {
                SideExit::Evict(Some((pc, wb))) => {
                    let label = self.jit.label();
                    #[cfg(feature = "deopt")]
                    {
                        exit_id = deopt_log::register_exit(deopt_log::DeoptExit::Evict);
                    }
                    lir.push(LInst::SideExit {
                        kind: LSideExitKind::Evict,
                        pc,
                        wb,
                        entry: label.clone(),
                        loop_jit_spill_bytes,
                        base,
                        #[cfg(feature = "deopt")]
                        exit_id,
                    });
                    label
                }
                SideExit::Deoptimize(pc, wb, chain, materialize) => {
                    let t = (pc, wb, chain, materialize);
                    if let Some(entry) = deopt_table.get(&t) {
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = entry.1;
                        }
                        #[cfg(feature = "deopt")]
                        let label = entry.0.clone();
                        #[cfg(not(feature = "deopt"))]
                        let label = entry.clone();
                        label
                    } else {
                        let label = self.jit.label();
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = deopt_log::register_exit(deopt_log::DeoptExit::Deopt {
                                chain: t.2,
                            });
                        }
                        lir.push(LInst::SideExit {
                            kind: if !frame.frameless {
                                LSideExitKind::Deopt { chain: t.2 }
                            } else if t.3 {
                                LSideExitKind::Materialize {
                                    recompile: None,
                                    chain: t.2,
                                    error: false,
                                }
                            } else {
                                LSideExitKind::Redo { recompile: None }
                            },
                            pc: t.0,
                            wb: t.1.clone(),
                            entry: label.clone(),
                            loop_jit_spill_bytes,
                            base,
                            #[cfg(feature = "deopt")]
                            exit_id,
                        });
                        #[cfg(feature = "deopt")]
                        deopt_table.insert(t, (label.clone(), exit_id));
                        #[cfg(not(feature = "deopt"))]
                        deopt_table.insert(t, label.clone());
                        label
                    }
                }
                SideExit::RecompileDeoptimize(pc, wb, reason, target, chain, materialize) => {
                    // Deduplicated like `Deoptimize`: the `IntegerOverflow`
                    // conversion makes every exit of a fixnum arithmetic
                    // site one of these, and a site's guards and overflow
                    // check share one snapshot.
                    let t = (pc, wb, reason, target, chain, materialize);
                    if let Some(entry) = recompile_table.get(&t) {
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = entry.1;
                        }
                        #[cfg(feature = "deopt")]
                        let label = entry.0.clone();
                        #[cfg(not(feature = "deopt"))]
                        let label = entry.clone();
                        label
                    } else {
                        let label = self.jit.label();
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = deopt_log::register_exit(deopt_log::DeoptExit::Recompile {
                                reason,
                                chain,
                            });
                        }
                        lir.push(LInst::SideExit {
                            kind: if !frame.frameless {
                                LSideExitKind::RecompileDeopt {
                                    reason,
                                    target,
                                    chain,
                                }
                            } else if materialize {
                                LSideExitKind::Materialize {
                                    recompile: Some((reason, target)),
                                    chain,
                                    error: false,
                                }
                            } else {
                                LSideExitKind::Redo {
                                    recompile: Some((reason, target)),
                                }
                            },
                            pc: t.0,
                            wb: t.1.clone(),
                            entry: label.clone(),
                            loop_jit_spill_bytes,
                            base,
                            #[cfg(feature = "deopt")]
                            exit_id,
                        });
                        #[cfg(feature = "deopt")]
                        recompile_table.insert(t, (label.clone(), exit_id));
                        #[cfg(not(feature = "deopt"))]
                        recompile_table.insert(t, label.clone());
                        label
                    }
                }
                SideExit::Error(pc, wb, chain) => {
                    let label = self.jit.label();
                    lir.push(LInst::SideExit {
                        kind: if frame.frameless {
                            LSideExitKind::Materialize {
                                recompile: None,
                                chain,
                                error: true,
                            }
                        } else {
                            LSideExitKind::Error { chain }
                        },
                        pc,
                        wb,
                        entry: label.clone(),
                        loop_jit_spill_bytes,
                        base,
                        #[cfg(feature = "deopt")]
                        exit_id,
                    });
                    label
                }
                // No handler: the "exit" is the dispatch's residual arm.
                // (`exit_id` stays `u32::MAX`, which is how `deopt_label`
                // knows not to interpose a logging trampoline.)
                SideExit::Branch(label) => frame.resolve_label(&mut self.jit, label),
                _ => unreachable!("unexpected {side_exit:?}"),
            };
            side_exits.push(
                label,
                #[cfg(feature = "deopt")]
                exit_id,
                #[cfg(feature = "deopt")]
                created_at,
            );
        }
        for inst in lir.into_insts() {
            self.encode_linst(inst);
        }

        // An outlined bridge is cold code — except in an inline callee,
        // whose return segments are its only way to the continuation and
        // run on every call: those stay on the hot page.
        let cold = entry.is_some() && exit.is_some() && !frame.frameless;
        if cold {
            self.encode_linst(LInst::SelectPage(1));
        }

        if let Some(entry) = &entry {
            self.encode_linst(LInst::BindLabel(entry.clone()));
        }

        for inst in ir.inst {
            #[cfg(feature = "emit-asm")]
            self.record_asmir(store, frame.iseq_id, &inst);
            self.compile_asmir(store, frame, &side_exits, inst, class_version.clone());
        }

        // A bridge that already left (a `Ret`, a deopt) has nothing to
        // branch to its exit block.
        if let Some(exit) = exit
            && !ends_unconditionally
        {
            let exit = frame.resolve_bb_label(&mut self.jit, exit);
            monoasm! { &mut self.jit,
                jmp exit;
            }
        }
        if cold {
            self.encode_linst(LInst::SelectPage(0));
        }
    }

    ///
    /// Handle error.
    ///
    /// Check *rax*, and if it is 0, go to 'error'.
    ///
    pub(crate) fn handle_error(&mut self, error: &DestLabel) {
        monoasm! { &mut self.jit,
            testq rax, rax;
            jeq   error;
        }
    }
}
