//! Arch-neutral `AsmInst` lowering dispatcher (step ① of x86/aarch64 JIT
//! emission sharing).
//!
//! The AsmIR→machine-code lowering used to be two fully parallel matches —
//! `arch/x86_64/compile/*.rs` (x86, `monoasm!`) and `arch/aarch64/compile.rs`
//! (aarch64, `monoasm_arm64!`). Instructions whose lowering is identical in
//! *structure* (only the emitted bytes differ) are handled here ONCE: each is
//! lowered to one or more arch-neutral `LInst`s and handed to the per-arch
//! `Codegen::encode_linst` (the single machine-code emission seam; see
//! `doc/lir.md`). Macro-op `LInst`s that still wrap a substantive per-arch
//! helper are routed through `encode_linst_macro` below. Everything else is
//! forwarded to the per-arch `compile_asmir_arch`. Coverage of the shared match
//! grows one instruction family at a time; see `doc/arch_difference.md`.

use super::*;
use crate::codegen::jitgen::deopt_log::DeoptCause;
use crate::codegen::jitgen::lir::{LAluOp, LArg, LCond, LInst, LMem, LOperand, LReg, LSplicedArm};

/// The most positional arguments a generic send copies straight into a
/// simple callee's frame (unrolled, one load/store pair each); a wider
/// simple site binds through the runtime like any other.
const GENERIC_SEND_COPY_MAX: usize = 8;

impl Codegen {
    ///
    /// Lower one `AsmInst`. The single entry point both backends' drivers call.
    ///
    /// Both backends lower every `AsmInst`, so this never bails and returns
    /// nothing (it once returned a "decline this compile" `bool`).
    ///
    pub(in crate::codegen::jitgen) fn compile_asmir(
        &mut self,
        store: &Store,
        frame: &mut AsmInfo,
        labels: &SideExitLabels,
        inst: AsmInst,
        class_version: DestLabel,
    ) {
        match inst {
            // Source-position record (no machine code).
            AsmInst::BcIndex(i) => {
                self.encode_linst_frame(LInst::SourcePos { idx: i }, frame);
            }
            // Bind a JIT label at the current position.
            AsmInst::Label(label) => {
                let label = frame.resolve_label(&mut self.jit, label);
                self.encode_linst(LInst::BindLabel(label));
            }
            // dst <- src
            AsmInst::RegMove(src, dst) => self.encode_linst(LInst::Mov {
                dst: dst.into(),
                src: src.into(),
            }),
            // [slot] <- reg
            AsmInst::RegToStack(r, slot) => self.encode_linst(LInst::Store {
                src: r,
                mem: LMem::Slot(slot),
            }),
            // [lfp - slot] <- reg (LFP-relative; follows a heap-moved frame)
            AsmInst::RegToLfpStack(r, slot) => self.encode_linst(LInst::Store {
                src: r,
                mem: LMem::LfpSlot(slot),
            }),
            // reg <- [slot]
            AsmInst::StackToReg(slot, r) => self.encode_linst(LInst::Load {
                dst: r.into(),
                mem: LMem::Slot(slot),
            }),
            // reg <- literal Value (immediate)
            AsmInst::LitToReg(v, r) => self.encode_linst(LInst::LoadImm {
                dst: r.into(),
                imm: v.id(),
            }),
            // [slot] <- literal Value. The encoder legalizes the immediate
            // (aarch64 stages an over-large frame offset through a scratch reg).
            AsmInst::LitToStack(v, slot) => self.encode_linst(LInst::StoreImm {
                imm: v.id(),
                mem: LMem::Slot(slot),
            }),
            // Conditional branch on the truthiness of the accumulator.
            AsmInst::CondBr(brkind, dest) => {
                let target = frame.resolve_label(&mut self.jit, dest);
                self.encode_linst(LInst::BranchTruthy {
                    negate: brkind == BrKind::BrIfNot,
                    target,
                });
            }
            // Branch to dest if the accumulator is nil.
            AsmInst::NilBr(dest) => {
                let target = frame.resolve_label(&mut self.jit, dest);
                self.encode_linst(LInst::BranchIfNil { target });
            }
            // Unconditional branch (a dispatch arm funnelling into its merge).
            AsmInst::Br(dest) => {
                let target = frame.resolve_label(&mut self.jit, dest);
                self.encode_linst(LInst::Br(target));
            }
            // Class dispatch arm: the same comparison a guard emits, but the
            // miss is ordinary control flow, so it lowers through its own LIR
            // op rather than `GuardClass` (which books a miss as a guard
            // failure under `profile`).
            AsmInst::BrClassNe(r, class, dest) => {
                let target = frame.resolve_label(&mut self.jit, dest);
                self.encode_linst(LInst::BrClassNe {
                    reg: r,
                    class,
                    target,
                });
            }
            // Branch to dest if the local (accumulator) is already set (non-zero).
            AsmInst::CheckLocal(dest) => {
                let target = frame.resolve_label(&mut self.jit, dest);
                self.encode_linst(LInst::BranchIfNonzero { target });
            }
            // Dense-integer `case`: range-check the (fixnum) condition against
            // `[min, max]`, then dispatch through a jump table of absolute
            // branch-target addresses (else for out-of-range). Terminates the
            // basic block (no fallthrough).
            AsmInst::OptCase {
                max,
                min,
                else_label,
                branch_labels,
            } => {
                let branch_dests: Box<[DestLabel]> = branch_labels
                    .iter()
                    .map(|l| frame.resolve_label(&mut self.jit, *l))
                    .collect();
                let else_dest = frame.resolve_label(&mut self.jit, else_label);
                self.emit_opt_case(max, min, else_dest, branch_dests);
            }
            // Type guard: deopt if `r`'s runtime class is not `class`.
            AsmInst::GuardClass(r, class, deopt) => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::ClassGuard(r, class));
                self.encode_linst(LInst::GuardClass {
                    reg: r,
                    class,
                    deopt,
                });
            }
            // Dispatch arm over a class set: any listed class falls through,
            // everything else goes to the next arm.
            AsmInst::BrClassNotIn(r, classes, dest) => {
                let target = frame.resolve_label(&mut self.jit, dest);
                self.encode_linst(LInst::BrClassNotIn {
                    reg: r,
                    classes,
                    target,
                });
            }
            // Class-set guard: any listed class passes, everything else
            // deopts.
            AsmInst::GuardClassIn(r, classes, deopt) => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(r));
                self.encode_linst(LInst::GuardClassIn {
                    reg: r,
                    classes,
                    deopt,
                });
            }
            // Unconditional jump to a side-exit (deopt) label.
            AsmInst::Deopt(deopt) => {
                // Hoisted out of the struct literal: `deopt_label` takes
                // `&mut self`, which cannot be borrowed inside one.
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("unconditional deopt"));
                self.emit_deopt(&deopt);
            }
            // Branch to the error handler if the preceding runtime call failed
            // (returned a null/None result in the accumulator).
            AsmInst::HandleError(error) => self.encode_linst(LInst::HandleError {
                error: labels[error].clone(),
            }),
            // The same test against a deopt: a pure helper that declined.
            AsmInst::DeoptIfNull(deopt) => {
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("pure helper declined"));
                self.encode_linst(LInst::HandleError { error: deopt })
            }
            // Stack-overflow check before establishing a callee frame (aarch64
            // bails if the write-back needs an unsupported feature).
            AsmInst::CheckStack { write_back, error } => {
                let error = labels[error].clone();
                let base = frame.base_stack_offset;
                self.emit_check_stack(write_back, &error, base);
            }
            AsmInst::Cover(addr) => self.emit_cover(addr),
            // A frameless loop head: leave when a poll is due.
            AsmInst::PollExit(deopt) => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("poll due in a frameless loop"));
                self.emit_poll_exit(&deopt);
            }
            AsmInst::GuardProcCall(deopt) => {
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("Proc#call redefined"));
                self.emit_guard_proc_call(&deopt);
            }
            // GC safepoint.
            AsmInst::ExecGc {
                write_back,
                error,
                deopt,
            } => {
                let error = labels[error].clone();
                let deopt = self.deopt_label(
                    labels,
                    deopt,
                    DeoptCause::Static("basic op redefined (evicted at a poll)"),
                );
                let base = frame.base_stack_offset;
                self.emit_exec_gc(write_back, &error, &deopt, base);
            }
            // Constant base-class guard: deopt if the constant's base class (in
            // the accumulator) is not the cached one.
            AsmInst::GuardConstBaseClass { base_class, deopt } => {
                // The compare is against a `Value` baked at compile time;
                // logging both sides is what turns "this guard missed" into
                // a statement that can be checked.
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::ValueVsBaked(GP::Rax, base_class));
                self.encode_linst(LInst::GuardConstBaseClass { base_class, deopt });
            }
            // Constant version guard: deopt if the global constant version moved
            // since compilation.
            AsmInst::GuardConstVersion {
                const_version,
                miss,
                deopt,
            } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("const version"));
                self.encode_linst(LInst::GuardConstVersion {
                    const_version,
                    miss,
                    deopt,
                });
            }
            // Store to a constant, bumping the global constant version (aarch64
            // bails if any fpr is live, hence the bool result).
            AsmInst::StoreConstant {
                id,
                using_fpr,
                error,
            } => {
                let error = labels[error].clone();
                self.emit_store_constant(id, using_fpr, &error);
            }
            // Variable access. gvar/cvar go via a runtime call; dynvar walks the
            // outer-LFP chain.
            AsmInst::LoadErrinfo => {
                self.emit_load_errinfo();
            }
            AsmInst::StoreErrinfo { src } => {
                self.emit_store_errinfo(src);
            }
            AsmInst::LoadGVar {
                name,
                pc,
                using_fpr,
            } => {
                self.emit_load_gvar(name, pc.cache_word_addr(), using_fpr);
            }
            AsmInst::StoreGVar {
                name,
                pc,
                src,
                using_fpr,
            } => {
                self.emit_store_gvar(name, pc.cache_word_addr(), src, using_fpr);
            }
            AsmInst::LoadCVar {
                name,
                pc,
                using_fpr,
            } => {
                self.emit_load_cvar(name, pc.cache_word_addr(), using_fpr);
            }
            AsmInst::LoadDynVar { src } => {
                self.emit_load_dyn_var(src);
            }
            AsmInst::StoreDynVar { dst, src } => {
                self.emit_store_dyn_var(dst, src);
            }
            // Runtime allocation / C-call family: each builds a heap object via a
            // runtime call.
            AsmInst::CreateArray { src, len } => {
                self.emit_create_array(src, len);
            }
            AsmInst::NewArray {
                callid,
                inline,
                using_fpr,
            } => {
                self.emit_new_array(callid, inline, using_fpr);
            }
            AsmInst::ArrayMinMax {
                base,
                args,
                len,
                min,
                using_fpr,
            } => {
                self.emit_array_min_max(base, args, len, min, using_fpr);
            }
            AsmInst::CreateArrayFrom {
                base,
                src,
                len,
                using_fpr,
            } => {
                self.emit_create_array_from(base, src, len, using_fpr);
            }
            AsmInst::LoadCallerSlot { base, slot } => {
                self.emit_load_caller_slot(base, slot);
            }
            AsmInst::NewHash(args, len, using_fpr) => {
                self.emit_new_hash(args, len, using_fpr);
            }
            AsmInst::HashInsert {
                hash,
                args,
                len,
                using_fpr,
            } => {
                self.emit_hash_insert(hash, args, len, using_fpr);
            }
            AsmInst::ArrayConcat {
                dst,
                src,
                using_fpr,
            } => {
                self.emit_array_concat(dst, src, using_fpr);
            }
            AsmInst::NewRange {
                start,
                end,
                exclude_end,
                using_fpr,
            } => {
                self.emit_new_range(start, end, exclude_end, using_fpr);
            }
            AsmInst::CreateRange {
                start,
                end,
                exclude_end,
                using_fpr,
            } => {
                self.emit_create_range(start, end, exclude_end, using_fpr);
            }
            AsmInst::RangeCover {
                start,
                end,
                exclude_end,
                arg,
                fid,
                inline,
                pure,
                flags,
                using_fpr,
            } => {
                self.emit_range_cover(
                    start,
                    end,
                    exclude_end,
                    arg,
                    fid,
                    inline,
                    pure,
                    flags,
                    using_fpr,
                );
            }
            AsmInst::RangeOp {
                op,
                start,
                end,
                exclude_end,
                fid,
                using_fpr,
            } => {
                self.emit_range_op(op, start, end, exclude_end, fid, using_fpr);
            }
            AsmInst::ConcatStr {
                arg,
                len,
                using_fpr,
                pc,
            } => {
                self.emit_concat_str(arg, len, using_fpr, pc);
            }
            AsmInst::LoadConstGeneric {
                site,
                using_fpr,
                pc,
            } => {
                self.emit_load_const_generic(site, using_fpr, pc);
            }
            AsmInst::ToA {
                src,
                using_fpr,
                bop: (dst, deopt),
                pc,
            } => {
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("basic op redefined"));
                let version = self.bop_redefine_version();
                self.emit_to_a(src, using_fpr, dst, deopt, version, pc);
            }
            AsmInst::BlockCode {
                src,
                set,
                pc,
                using_fpr,
                general,
            } => {
                let general = general.map(|(dst, deopt, error)| {
                    let deopt =
                        self.deopt_label(labels, deopt, DeoptCause::Static("basic op redefined"));
                    (
                        dst,
                        deopt,
                        self.bop_redefine_version(),
                        labels[error].clone(),
                    )
                });
                self.emit_block_code(src, set, pc, using_fpr, general);
            }
            AsmInst::DeepCopyLit(v, using_fpr) => {
                self.emit_deep_copy_lit(v, using_fpr);
            }
            // Floating-point register transfer/convert family (aarch64 bails if
            // the FP pool register is not lowerable, hence the bool results).
            // `base` is the spill base; deopt is a side-exit label.
            AsmInst::FprMove(src, dst) => self.encode_linst(LInst::FprMove {
                src,
                dst,
                base: frame.base_stack_offset,
            }),
            AsmInst::FprSwap(l, r) => self.encode_linst(LInst::FprSwap {
                lhs: l,
                rhs: r,
                base: frame.base_stack_offset,
            }),
            AsmInst::F64ToFpr(f, x) => self.encode_linst(LInst::F64ToFpr {
                f,
                dst: x,
                base: frame.base_stack_offset,
            }),
            AsmInst::FixnumToFpr(r, x) => self.encode_linst(LInst::FixnumToFpr {
                src: r,
                dst: x,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatToFpr(reg, x, deopt) => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(reg));
                self.encode_linst(LInst::FloatToFpr {
                    src: reg,
                    dst: x,
                    deopt,
                    base: frame.base_stack_offset,
                });
            }
            AsmInst::NumericToFpr(reg, x, deopt, exact) => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(reg));
                self.encode_linst(LInst::NumericToFpr {
                    src: reg,
                    dst: x,
                    deopt,
                    exact,
                    base: frame.base_stack_offset,
                });
            }
            AsmInst::FprToStack(x, slot) => self.encode_linst(LInst::FprToStack {
                src: x,
                slot,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatRetStore(x) => self.encode_linst(LInst::FloatRetStore {
                src: x,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatRetLoad(x) => self.encode_linst(LInst::FloatRetLoad {
                dst: x,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatArgMove { src, dst } => self.encode_linst(LInst::FloatArgMove {
                src,
                dst,
                base: frame.base_stack_offset,
            }),
            // Save / restore live FP pool registers around a C-call.
            AsmInst::FprSave(using_fpr, cont) => {
                self.encode_linst(LInst::FprSave { using_fpr, cont })
            }
            AsmInst::FprRestore(using_fpr, cont) => {
                self.encode_linst(LInst::FprRestore { using_fpr, cont })
            }
            // Register-form binop. `Add`/`Sub`/`Mul` compute in place in their
            // `lhs`, so move `lhs` into `dst` first when they differ, then run
            // the shared `IntegerBinOp` on `dst` (overflow -> deopt). `Div` reads
            // `lhs` (preserved) and clobbers `rhs`, producing the quotient in
            // `rax`; copy it to `dst` afterwards.
            AsmInst::IntegerBinOpReg {
                kind,
                dst,
                lhs,
                rhs,
                deopt,
                no_overflow,
            } => {
                // Every edge into this exit sets rdi first: the overflow and
                // divide-by-zero paths each stamp their own marker symbol
                // there (`arch/x86_64/compile/binary_op.rs`), so the cause
                // distinguishes the two without splitting the instruction.
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                if matches!(kind, BinOpK::Div) {
                    self.encode_linst(LInst::IntegerBinOp {
                        kind,
                        lhs,
                        rhs,
                        deopt,
                        no_overflow: false,
                    });
                    self.encode_linst(LInst::Mov {
                        dst: dst.into(),
                        src: GP::Rax.into(),
                    });
                } else {
                    if dst != lhs {
                        self.encode_linst(LInst::Mov {
                            dst: dst.into(),
                            src: lhs.into(),
                        });
                    }
                    self.encode_linst(LInst::IntegerBinOp {
                        kind,
                        lhs: dst,
                        rhs,
                        deopt,
                        no_overflow,
                    });
                }
            }
            // Fixnum doubling (`x + x`): move the shared operand into `dst`
            // when they differ, then the tagged-order add/sub sequence.
            AsmInst::IntegerDouble { dst, lhs, deopt } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                if dst != lhs {
                    self.encode_linst(LInst::Mov {
                        dst: dst.into(),
                        src: lhs.into(),
                    });
                }
                self.encode_linst(LInst::IntegerDouble { reg: dst, deopt });
            }
            // Immediate-form binop: like `IntegerBinOpReg`, but the constant is
            // folded into the instruction (no rhs register, no untag).
            AsmInst::IntegerBinOpImm {
                kind,
                dst,
                lhs,
                imm,
                deopt,
                no_overflow,
            } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                if dst != lhs {
                    self.encode_linst(LInst::Mov {
                        dst: dst.into(),
                        src: lhs.into(),
                    });
                }
                self.encode_linst(LInst::IntegerBinOpImm {
                    kind,
                    lhs: dst,
                    imm,
                    deopt,
                    no_overflow,
                });
            }
            // Register-form comparison. Operands are already in GP registers and
            // fixnum-guarded, so just compare (result in rax) and store the
            // boolean to `dst`'s slot.
            AsmInst::IntegerCmpReg {
                kind,
                dst,
                lhs,
                rhs,
            } => {
                self.emit_integer_cmp(kind, lhs, rhs);
                if let Some(dst) = dst {
                    self.encode_linst(LInst::Store {
                        src: GP::Rax,
                        mem: LMem::Slot(dst),
                    });
                }
            }
            // Immediate-form comparison against a tagged constant.
            AsmInst::IntegerCmpImm {
                kind,
                dst,
                lhs,
                imm,
            } => {
                self.emit_integer_cmp_imm(kind, lhs, imm);
                if let Some(dst) = dst {
                    self.encode_linst(LInst::Store {
                        src: GP::Rax,
                        mem: LMem::Slot(dst),
                    });
                }
            }
            // Flag-setting compares: no result, only the condition flags the
            // following `BrFlags` reads (see `CondFlags`).
            AsmInst::CmpFlags { lhs, rhs } => self.encode_linst(LInst::Cmp {
                lhs: lhs.into(),
                rhs: rhs.into(),
            }),
            AsmInst::CmpImmFlags { lhs, imm } => self.encode_linst(LInst::Cmp {
                lhs: lhs.into(),
                rhs: LOperand::Imm(imm as i64),
            }),
            AsmInst::TestBitFlags { r, bit } => self.encode_linst(LInst::TestBit { reg: r, bit }),
            AsmInst::FloatCmpFlags { lhs, rhs } => self.encode_linst(LInst::FloatCmpFlags {
                lhs,
                rhs,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatCmpFlagsImm { lhs, rhs } => self.encode_linst(LInst::FloatCmpFlagsImm {
                lhs,
                rhs,
                base: frame.base_stack_offset,
            }),
            // Branch on the flags the preceding flag-setting instruction left.
            AsmInst::BrFlags {
                flags,
                brkind,
                dest,
            } => {
                let target = frame.resolve_label(&mut self.jit, dest);
                self.encode_br_flags(flags, brkind, target);
            }
            // A branch whose cold side leaves for the interpreter: the
            // branch goes to an out-of-line stub that counts the cold side
            // and picks the exit; the warm side is counted where it falls
            // through.
            AsmInst::ColdBranch {
                cond,
                branch,
                cold_taken,
                exit,
            } => {
                use crate::bytecode::{BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT};
                let cause = DeoptCause::Static("ColdBranch");
                let (cold, warm) = if cold_taken {
                    (BRANCH_TAKEN_COUNT, BRANCH_NOT_TAKEN_COUNT)
                } else {
                    (BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT)
                };
                let (recompile, other, watch) = match exit {
                    ColdExit::Prune { deopt, recompile } => {
                        (recompile, self.deopt_label(labels, deopt, cause), None)
                    }
                    ColdExit::Watch {
                        recompile,
                        resume,
                        warm_recompile,
                    } => (
                        recompile,
                        frame.resolve_label(&mut self.jit, resume),
                        Some(self.deopt_label(labels, warm_recompile, cause)),
                    ),
                };
                let recompile = self.deopt_label(labels, recompile, cause);
                let stub =
                    self.emit_cold_branch_stub(branch, cold, recompile, other, watch.is_some());
                match cond {
                    ColdCond::Flags(flags, brkind) => self.encode_br_flags(flags, brkind, stub),
                    ColdCond::Truthy(brkind) => self.encode_linst(LInst::BranchTruthy {
                        negate: brkind == BrKind::BrIfNot,
                        target: stub,
                    }),
                }
                self.emit_branch_count(branch, warm);
                if let Some(warm_recompile) = watch {
                    self.emit_watch_warm_check(branch, cold, warm_recompile);
                }
            }
            AsmInst::FloatBinOp {
                kind,
                binary_fpr,
                dst,
            } => self.encode_linst(LInst::FloatBinOp {
                kind,
                lhs: binary_fpr.0,
                rhs: binary_fpr.1,
                dst,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatBinOpImm { kind, lhs, rhs, dst } => self.encode_linst(LInst::FloatBinOpImm {
                kind,
                lhs,
                rhs,
                dst,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatUnOp { kind, src, dst } => self.encode_linst(LInst::FloatUnOp {
                kind,
                src,
                dst,
                base: frame.base_stack_offset,
            }),
            // [slot] <- Value::integer(i) and fpr(x) <- i as f64 (constant int
            // materialized as both a boxed integer and a double).
            AsmInst::I64ToBoth(i, slot, x) => self.encode_linst(LInst::I64ToBoth {
                i,
                slot,
                dst: x,
                base: frame.base_stack_offset,
            }),
            // Float comparison. NaN compares false (except `!=`); each backend
            // picks NaN-correct condition codes (x86 ucomisd + setp tricks,
            // aarch64 fcmp + MI/LS conditions).
            AsmInst::FloatCmp { kind, lhs, rhs } => self.encode_linst(LInst::FloatCmp {
                kind,
                lhs,
                rhs,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatCmp3 { lhs, rhs } => self.encode_linst(LInst::FloatCmp3 {
                lhs,
                rhs,
                base: frame.base_stack_offset,
            }),
            AsmInst::FloatCmpImm { kind, lhs, rhs } => self.encode_linst(LInst::FloatCmpImm {
                kind,
                lhs,
                rhs,
                base: frame.base_stack_offset,
            }),
            // Method return family. `Ret` tears down the frame and returns;
            // `MethodRet` sets the resume PC then returns through the
            // method-return path; `BlockBreak` does the same through the
            // block-break path (a non-local `break` out of a block).
            // An inline callee has no frame of its own to leave: its `Ret`
            // jumps to the continuation of the `InlineCall` it runs under.
            AsmInst::Ret if frame.frameless => self.encode_linst(LInst::InlineRet),
            AsmInst::Ret => {
                // Only a handler-carrying iseq can ever own a parked
                // deferral at its own `Ret` (#1186) — e.g. an OSR'd loop
                // inside an `ensure` handler returning while the deferral
                // is parked. Handler-free iseqs pay nothing.
                let check_deferred = store[frame.iseq_id].has_exception_handler();
                self.emit_ret(check_deferred);
            }
            AsmInst::MethodRet(pc) => self.encode_linst(LInst::MethodRet {
                pc,
                loop_jit_spill_bytes: frame.loop_jit_spill_bytes,
            }),
            AsmInst::BlockBreak(pc) => {
                let loop_jit_spill_bytes = frame.loop_jit_spill_bytes;
                self.emit_block_break(pc, loop_jit_spill_bytes);
            }
            // Emits nothing; registers this call's return address -> replay
            // data so `Codegen::chain_deopt` can convert a frame suspended
            // here from its return-address slot alone (`doc/chain_deopt.md`
            // §3.4 / §9.3). The frame's spill `base` completes the spec here,
            // where it is known.
            AsmInst::ChainExit { evict, spec } => {
                let replay = spec.into_replay(frame.base_stack_offset);
                self.encode_linst(LInst::ChainExit { evict, replay });
            }
            // Method-call prologue: class-version guard, callee frame fields,
            // argument massage. (aarch64 SetArguments bails on a not-yet-ported
            // argument shape, hence the bool result; the guard ignores the x86
            // recompile params it has no recompiler for.)
            AsmInst::GuardClassVersion {
                position,
                with_recovery,
                deopt,
            } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("class version"));
                self.emit_guard_class_version(class_version, position, with_recovery, deopt);
            }
            AsmInst::ContFramePc {
                call_site_pc,
                window,
            } => {
                self.emit_cont_frame_pc(call_site_pc, window);
            }
            AsmInst::SetupMethodFrame {
                meta,
                callid,
                outer_lfp,
            } => {
                let callsite = &store[callid];
                let block_fid = callsite.block_fid;
                let block_arg = callsite.block_arg;
                self.emit_setup_method_frame(meta, outer_lfp, block_fid, block_arg);
            }
            AsmInst::SetArguments { callid, callee_fid } => {
                let offset = store[callee_fid].get_offset();
                self.emit_set_arguments(callid, callee_fid, offset);
            }
            // Basic-operator-redefinition guard: deopt if any BOP was redefined.
            AsmInst::CheckBOP { deopt } => {
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("basic op redefined"));
                let version = self.bop_redefine_version();
                self.encode_linst(LInst::CheckBOP { deopt, version });
            }
            // Recompile-or-deopt point: both arches recompile the whole method
            // (or loop body) once a small miss counter warms, then deopt.
            // (Specialized frames recompile via RecompileDeoptSpecialized /
            // GuardClassVersionSpecialized in the per-arch lowering.)
            AsmInst::RecompileDeopt {
                position,
                deopt,
                error,
                reason,
            } => {
                let error = error.map(|e| labels[e].clone());
                // Hoisted out of the struct literal: `deopt_label` needs
                // `&mut self`, which cannot be borrowed inside one. The
                // counter-gated recompile stub zeroes rdi before falling
                // through, so there is no operand to report here.
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("recompile counter"));
                // Main-body recompile point (`AsmInst::RecompileDeopt`): always
                // a whole-method/loop target — the specialized main-body twin
                // is `AsmInst::RecompileDeoptSpecialized`. Every one of
                // them in the unit shares the unit's recompile budget.
                self.emit_unit_recompile_deopt(position, &deopt, error.as_ref(), reason);
            }
            // The call itself. x86 records a return-address deopt patch point;
            // aarch64 has no branch patching (class-version guards cover it).
            AsmInst::Call {
                callee_fid,
                recv_class,
                evict,
                pc,
            } => {
                let callee = &store[callee_fid];
                let is_iseq = callee.is_iseq();
                let (_, codeptr, callee_pc) = callee.get_data();
                // Class-keyed direct-entry lookups are only sound when the
                // call site *proved* a single receiver class (`recv_class`
                // is `Some`) — a set-guarded site must go through the
                // wrapper (`codeptr`), which re-dispatches at runtime. See
                // the field's doc on `AsmInst::Call`.
                // x86 JIT-entry lookup (aarch64 ignores it; the lookup is a
                // side-effect-free table read, so pre-resolving here is safe).
                let jit_entry = recv_class
                    .and_then(|rc| is_iseq.and_then(|iseq| store[iseq].get_jit_entry(rc)));
                // aarch64 guard-free dispatch-slot lookup (x86 ignores it).
                // A `Some` recv_class is statically established at this call
                // site (class-version + single-class receiver guard precede
                // it), which is exactly the precondition for skipping the
                // wrapper's `self.class` re-guard — same soundness argument
                // as x86's direct `call jit_entry`.
                //
                // A callee is usually compiled *after* its first caller, so a
                // proven-class site often finds no body yet. Such a site is
                // remembered and pointed at the body once one exists
                // (`Codegen::late_direct_calls`): x86 repatches the `call`,
                // aarch64 reads a guard-free slot made for the pair now and
                // filled by `compile_patch`. A permanently un-JIT-able
                // callee never gets a body, so it is not remembered.
                let late = recv_class.and_then(|rc| {
                    is_iseq.and_then(|iseq| (!store[iseq].jit_invalidated()).then_some((iseq, rc)))
                });
                #[cfg(target_arch = "aarch64")]
                let jit_slot = late.map(|(iseq, rc)| {
                    store[iseq]
                        .get_jit_guard_free_slot(rc)
                        .unwrap_or_else(|| self.late_guard_free_slot(iseq, rc))
                });
                #[cfg(target_arch = "aarch64")]
                let late_direct = None;
                #[cfg(not(target_arch = "aarch64"))]
                let jit_slot = None;
                #[cfg(not(target_arch = "aarch64"))]
                let late_direct = if jit_entry.is_none() { late } else { None };
                let is_iseq = is_iseq.is_some();
                let call_site_bc_ptr = pc;
                let call = self.emit_call(
                    codeptr,
                    is_iseq,
                    callee_pc,
                    call_site_bc_ptr,
                    jit_entry,
                    jit_slot,
                    evict,
                );
                if let (Some((iseq, class)), Some(call)) = (late_direct, call) {
                    self.late_direct_calls
                        .push((iseq, class, call.as_ptr() as u64));
                }
            }
            // Method prologue: establish fp/lr, reserve the local frame, nil-fill
            // non-argument locals (aarch64 bails if the frame exceeds the 12-bit
            // sub-sp immediate).
            // An inline callee's frame is the window its caller filled,
            // addressed through the frame displacement (`InlineCall`,
            // `jitgen::fdisp`): no prologue. Its non-argument locals are not
            // nil-filled either — the abstract state binds them to `nil`
            // and nothing reads a slot it has not written, since the body
            // has no safepoint to scan the window; the one exit that makes
            // the window a frame (`LSideExitKind::Materialize`) writes the
            // `nil`s itself, from its write-back.
            AsmInst::Init { .. } if frame.frameless => {}
            AsmInst::Init {
                info,
                prologue_offset,
            } => {
                self.emit_init(info, prologue_offset);
            }
            // Per-method ivar-cache prep. The store/frame-dependent heap length
            // is resolved here; the encoder only emits the table-extend guard.
            AsmInst::Preparation => {
                let heap_len = if !frame.self_class.is_always_frozen() && frame.ivar_heap_accessed {
                    let ivar_len = store[frame.self_class].ivar_len();
                    Some(if frame.self_ty == Some(ObjTy::OBJECT) {
                        ivar_len - OBJECT_INLINE_IVAR
                    } else {
                        ivar_len
                    })
                } else {
                    None
                };
                // A frameless callee on its caller's `self` whose caller's
                // entry already sized the table (`self_ivars_prepared`):
                // the caller's check dominates this one (it sits at the
                // caller's method / loop entry) and covered the same
                // length, so this one would always pass. `self` is in rdi
                // either way (`fill_window` loads it last).
                let n = self.self_ivars_prepared.len();
                let covered = frame.frameless
                    && frame.self_is_callers
                    && n >= 2
                    && self.self_ivars_prepared[n - 2];
                let heap_len = if covered { None } else { heap_len };
                // This frame's own entry, pushed by `gen_machine_code`
                // (the only caller of `gen_asm`).
                *self.self_ivars_prepared.last_mut().unwrap() = covered || heap_len.is_some();
                self.emit_preparation(heap_len);
                // Such a callee is entered with its caller's ivar buffer in
                // the base register (`send_frameless`), and the check may
                // have grown the table: load it afresh.
                if frame.frameless && frame.self_is_callers && heap_len.is_some() {
                    self.encode_load_self_ivar_base();
                }
            }
            // Fixnum unary ops on the tagged value. Negate deopts on i63
            // overflow (e.g. -i63::MIN); bitwise-not cannot overflow.
            AsmInst::FixnumNeg { reg, deopt } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(reg));
                self.encode_linst(LInst::FixnumNeg { reg, deopt });
            }
            AsmInst::FixnumBitNot { reg } => self.encode_linst(LInst::FixnumBitNot { reg }),
            // Type guards: deopt unless `reg` is an Array / the receiver in rdi
            // is unfrozen.
            AsmInst::GuardArrayTy(reg, deopt) => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(reg));
                self.encode_linst(LInst::GuardArrayTy { reg, deopt });
            }
            AsmInst::KindOfConst {
                reg,
                class,
                imm,
                depth,
                exact,
                flags,
            } => {
                self.encode_linst(LInst::KindOfConst {
                    reg,
                    class,
                    imm,
                    depth,
                    exact,
                    flags,
                });
            }
            AsmInst::ClassInToBool(reg, classes) => {
                self.encode_linst(LInst::ClassInToBool { reg, classes });
            }
            AsmInst::GuardFrozen { deopt } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                self.encode_linst(LInst::GuardFrozen { deopt });
            }
            // Inline instance-variable / struct-member access on the receiver in
            // rdi (no Box deref). aarch64 bails if the field offset exceeds the
            // 12-bit scaled load/store immediate.
            // Inline ivar load: `dst <- self.@ivar` at a fixed field offset on
            // the receiver (rdi); an unset slot reads as 0 and becomes nil.
            AsmInst::LoadIVarInline {
                ivarid,
                dst,
                nil_if_unset,
            } => {
                let disp = RVALUE_OFFSET_KIND as i32 + ivarid.get() as i32 * 8;
                self.encode_linst(LInst::Load {
                    dst: dst.into(),
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp,
                    },
                });
                if nil_if_unset {
                    self.encode_linst(LInst::NilIfZero { reg: dst });
                }
            }
            AsmInst::IvarUnset {
                reg,
                ivarid,
                self_obj,
                deopt,
            } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("ivar unset"));
                self.encode_linst(LInst::IvarUnset {
                    reg,
                    ivarid,
                    self_obj,
                    deopt,
                });
            }
            AsmInst::IvarTyCheck {
                src,
                ivarid,
                expect,
                state,
                recheck,
            } => {
                let recheck = recheck.map(|deopt| {
                    (
                        self.deopt_label(
                            labels,
                            deopt,
                            DeoptCause::Static("ivar type widened (store)"),
                        ),
                        class_version.clone(),
                    )
                });
                self.encode_linst(LInst::IvarTyCheck {
                    src,
                    ivarid,
                    expect,
                    state,
                    recheck,
                })
            }
            // Inline ivar store: `self.@ivar = src` at a fixed field offset on
            // the receiver (rdi), followed by the GC write barrier.
            AsmInst::StoreIVarInline { src, ivarid, wb } => {
                let disp = RVALUE_OFFSET_KIND as i32 + ivarid.get() as i32 * 8;
                self.encode_linst(LInst::Store {
                    src,
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp,
                    },
                });
                // A stored value the abstract state proves immediate needs
                // no barrier (the barrier itself would skip on its tag test).
                if wb {
                    self.encode_linst(LInst::WriteBarrier {
                        parent: GP::Rdi,
                        value: src,
                    });
                }
            }
            // Inline struct-member load: `r15 <- self.@slot` at a fixed field
            // offset on the receiver (rdi). Lowered to a field load whose
            // (positive) displacement the encoder legalizes per arch.
            AsmInst::LoadStructSlotInline { slot_index } => {
                let disp = slot_index as i32 * 8 + RVALUE_OFFSET_INLINE as i32;
                self.encode_linst(LInst::Load {
                    dst: GP::R15.into(),
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp,
                    },
                });
            }
            // Inline struct-member store: field store + write barrier, with the
            // stored value also returned in the accumulator (rax).
            AsmInst::StoreStructSlotInline {
                src,
                slot_index,
                wb,
            } => {
                let disp = slot_index as i32 * 8 + RVALUE_OFFSET_INLINE as i32;
                self.encode_linst(LInst::Store {
                    src,
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp,
                    },
                });
                if wb {
                    self.encode_linst(LInst::WriteBarrier {
                        parent: GP::Rdi,
                        value: src,
                    });
                }
                self.encode_linst(LInst::Mov {
                    dst: GP::Rax.into(),
                    src: src.into(),
                });
            }
            // Heap (Box-spilled) Struct member access: deref the heap buffer
            // pointer into rdi, then load/store the slot at `slot_index * 8`.
            AsmInst::LoadStructSlotHeap { slot_index } => {
                self.encode_linst(LInst::Load {
                    dst: GP::Rdi.into(),
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp: RVALUE_OFFSET_HEAP_PTR as i32,
                    },
                });
                self.encode_linst(LInst::Load {
                    dst: GP::R15.into(),
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp: slot_index as i32 * 8,
                    },
                });
            }
            AsmInst::StoreStructSlotHeap {
                src,
                slot_index,
                wb,
            } => {
                // Barrier first: it needs rdi = the struct (parent), before the
                // deref repoints rdi at the heap buffer.
                if wb {
                    self.encode_linst(LInst::WriteBarrier {
                        parent: GP::Rdi,
                        value: src,
                    });
                }
                self.encode_linst(LInst::Load {
                    dst: GP::Rdi.into(),
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp: RVALUE_OFFSET_HEAP_PTR as i32,
                    },
                });
                self.encode_linst(LInst::Store {
                    src,
                    mem: LMem::Field {
                        base: GP::Rdi.into(),
                        disp: slot_index as i32 * 8,
                    },
                });
                self.encode_linst(LInst::Mov {
                    dst: GP::Rax.into(),
                    src: src.into(),
                });
            }
            // reg += i / reg -= i (no-op when i == 0).
            AsmInst::RegAdd(reg, i) => self.encode_linst(LInst::Alu {
                op: LAluOp::Add,
                dst: reg.into(),
                lhs: reg.into(),
                rhs: LOperand::Imm(i as i64),
            }),
            AsmInst::RegSub(reg, i) => self.encode_linst(LInst::Alu {
                op: LAluOp::Sub,
                dst: reg.into(),
                lhs: reg.into(),
                rhs: LOperand::Imm(i as i64),
            }),
            // Loop-JIT entry: pin the stack pointer to the frame's local-area
            // depth, which `offset` already carries.
            AsmInst::LoopJitRspBump { offset } => {
                self.emit_loop_jit_rsp_bump(offset);
            }
            // Inline argument-setup stores into the callee frame, at a
            // (raw) rsp-relative offset the encoder legalizes per arch.
            AsmInst::RegToRSPOffset(r, ofs) => self.encode_linst(LInst::Store {
                src: r,
                mem: LMem::RspRel { disp: ofs },
            }),
            AsmInst::ZeroToRSPOffset(ofs) => self.encode_linst(LInst::StoreImm {
                imm: 0,
                mem: LMem::RspRel { disp: ofs },
            }),
            AsmInst::U64ToRSPOffset(i, ofs) => self.encode_linst(LInst::StoreImm {
                imm: i,
                mem: LMem::RspRel { disp: ofs },
            }),
            // Side-effect guard for block-passing calls: deopt if the frame was
            // captured/promoted.
            AsmInst::GuardCapture(deopt) => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("frame captured"));
                self.encode_linst(LInst::GuardCapture { deopt });
            }
            AsmInst::ReloadIfCaptured(slot) => {
                let cont = self.jit.label();
                self.encode_linst(LInst::BrIfNotCaptured { dest: cont.clone() });
                self.encode_linst(LInst::Load {
                    dst: GP::Rax.into(),
                    mem: LMem::LfpSlot(slot),
                });
                self.encode_linst(LInst::Store {
                    src: GP::Rax,
                    mem: LMem::Slot(slot),
                });
                self.encode_linst(LInst::BindLabel(cont));
            }
            // `&block` forwarding: proxy the block handler, or materialize it
            // into a Proc value (aarch64 bails on a live fpr / range overflow).
            AsmInst::BlockArgProxy { ret, outer, slot } => {
                self.emit_block_arg_proxy(ret, outer, slot);
            }
            AsmInst::BlockParamTest {
                outer,
                slot,
                yields,
            } => self.emit_block_param_test(outer, slot, yields),
            AsmInst::BlockParamRecv {
                ret,
                outer,
                slot,
                using_fpr,
                pc,
                deopt,
            } => {
                let deopt = self.deopt_label(
                    labels,
                    deopt,
                    DeoptCause::Static("block parameter needs its Proc"),
                );
                self.emit_block_param_recv(ret, outer, slot, using_fpr, pc, &deopt);
            }
            AsmInst::BlockArg {
                ret,
                _outer: _,
                using_fpr,
                error,
                call_site_bc_ptr,
                forward,
            } => {
                let error = labels[error].clone();
                self.emit_block_arg(ret, using_fpr, call_site_bc_ptr, &error, forward);
            }
            // `self`'s ivar buffer: `self.var_table.ptr`, two loads off self.
            AsmInst::LoadSelfIVarBase => self.encode_load_self_ivar_base(),
            #[cfg(target_arch = "x86_64")]
            AsmInst::ReleaseSelfIVarBase { pc } => self.encode_linst(LInst::LoadImm {
                dst: SELF_IVAR_BASE.into(),
                imm: pc.as_ptr() as u64,
            }),
            #[cfg(target_arch = "aarch64")]
            AsmInst::ReleaseSelfIVarBase { .. } => {}
            // `dst <- self.@ivar` from the cached buffer; an unset slot
            // reads as 0 and becomes nil.
            AsmInst::LoadSelfIVarHeap {
                ivarid,
                is_object_ty,
                dst,
                nil_if_unset,
            } => {
                self.encode_linst(LInst::Load {
                    dst: dst.into(),
                    mem: LMem::Field {
                        base: SELF_IVAR_BASE.into(),
                        disp: self_heap_ivar_index(ivarid, is_object_ty) * 8,
                    },
                });
                if nil_if_unset {
                    self.encode_linst(LInst::NilIfZero { reg: dst });
                }
            }
            // `self.@ivar = src` into the cached buffer (the table is known
            // large enough, so no bounds check / runtime extend), then the
            // barrier with self (rdi) as the parent.
            AsmInst::StoreSelfIVarHeap {
                src,
                ivarid,
                is_object_ty,
                wb,
            } => {
                self.encode_linst(LInst::Store {
                    src,
                    mem: LMem::Field {
                        base: SELF_IVAR_BASE.into(),
                        disp: self_heap_ivar_index(ivarid, is_object_ty) * 8,
                    },
                });
                if wb {
                    self.encode_linst(LInst::WriteBarrier {
                        parent: GP::Rdi,
                        value: src,
                    });
                }
            }
            // Store into a heap-spilled ivar of another object (bounds-checked;
            // grows the table via a runtime call on miss). aarch64 bails on an
            // out-of-range field offset.
            AsmInst::StoreIVarHeap {
                src,
                ivarid,
                is_object_ty,
                using_fpr,
                wb,
            } => {
                self.emit_store_ivar_heap(src, ivarid, is_object_ty, using_fpr, wb);
            }
            // Load a heap-spilled instance variable (bounds-checked unless self),
            // substituting nil for an out-of-range / unset slot.
            AsmInst::LoadIVarHeap {
                ivarid,
                is_object_ty,
                self_,
                dst,
            } => {
                self.emit_load_ivar_heap(ivarid, is_object_ty, self_, dst);
            }
            // Runtime-call definition ops (undef a method / alias a global var).
            // aarch64 bails when an fpr pool register is live (no fpr save yet).
            AsmInst::UndefMethod {
                undef,
                pc,
                using_fpr,
            } => {
                self.emit_undef_method(undef, using_fpr, pc);
            }
            AsmInst::CheckExit {
                kind,
                val,
                using_fpr,
            } => {
                self.emit_check_exit(kind, val, using_fpr);
            }
            AsmInst::AliasGvar {
                new,
                old,
                using_fpr,
            } => {
                self.emit_alias_gvar(new, old, using_fpr);
            }
            // Runtime-call class-variable / method-alias ops.
            AsmInst::CheckCVar {
                name,
                pc,
                using_fpr,
            } => {
                self.emit_check_cvar(name, pc.cache_word_addr(), using_fpr);
            }
            AsmInst::StoreCVar {
                name,
                pc,
                src,
                using_fpr,
            } => {
                self.emit_store_cvar(name, pc.cache_word_addr(), src, using_fpr);
            }
            AsmInst::AliasMethod {
                new,
                old,
                pc,
                using_fpr,
            } => {
                self.emit_alias_method(new, old, using_fpr, pc);
            }
            // defined? runtime-call family.
            AsmInst::DefinedYield { dst, using_fpr } => {
                self.emit_defined_yield(dst, using_fpr);
            }
            AsmInst::DefinedSuper { dst, using_fpr } => {
                self.emit_defined_super(dst, using_fpr);
            }
            AsmInst::DefinedGvar {
                dst,
                name,
                using_fpr,
            } => {
                self.emit_defined_gvar(dst, name, using_fpr);
            }
            AsmInst::DefinedCvar {
                dst,
                name,
                using_fpr,
            } => {
                self.emit_defined_cvar(dst, name, using_fpr);
            }
            AsmInst::DefinedConst {
                dst,
                siteid,
                using_fpr,
            } => {
                self.emit_defined_const(dst, siteid, using_fpr);
            }
            AsmInst::DefinedMethod {
                dst,
                recv,
                name,
                using_fpr,
                pc,
            } => {
                self.emit_defined_method(dst, recv, name, using_fpr, pc);
            }
            AsmInst::DefinedIvar {
                dst,
                name,
                using_fpr,
            } => {
                self.emit_defined_ivar(dst, name, using_fpr);
            }
            // Generic binary-op / Array=== runtime calls.
            AsmInst::GenericBinOp {
                lhs,
                rhs,
                func,
                is_func_call,
                pc,
                using_fpr,
            } => {
                self.emit_generic_binop(lhs, rhs, func, is_func_call, pc, using_fpr);
            }
            AsmInst::OptEqCmp {
                lhs,
                rhs,
                kind,
                func,
                is_func_call,
                pc,
                using_fpr,
            } => {
                self.emit_opt_eq_cmp(lhs, rhs, kind, func, is_func_call, pc, using_fpr);
            }
            AsmInst::ArrayTEq {
                lhs,
                rhs,
                using_fpr,
                pc,
            } => {
                self.emit_array_teq(lhs, rhs, using_fpr, pc);
            }
            AsmInst::ArrayAny { reg, using_fpr } => {
                self.emit_array_any(reg, using_fpr);
            }
            // Regexp interpolation / keyword-rest fixup runtime calls.
            AsmInst::ConcatRegexp {
                arg,
                len,
                using_fpr,
                pc,
            } => {
                self.emit_concat_regexp(arg, len, using_fpr, pc);
            }
            AsmInst::CheckKwRest(slot) => {
                self.emit_check_kw_rest(slot);
            }
            // Multiple-assignment array expansion.
            AsmInst::ExpandArray {
                dst,
                len,
                rest_pos,
                using_fpr,
                bop,
                pc,
            } => {
                let bop = self.deopt_label(labels, bop, DeoptCause::Static("basic op redefined"));
                let version = self.bop_redefine_version();
                self.emit_expand_array(dst, len, rest_pos, using_fpr, bop, version, pc);
            }
            AsmInst::ExpandArrayGuarded { dst, len, deopt } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdx));
                self.emit_expand_array_guarded(dst, len, &deopt);
            }
            AsmInst::YieldExpandWindow {
                dst,
                len,
                fill,
                using_fpr,
                deopt,
            } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("yield expansion"));
                self.gen_yield_expand_window(dst, len, fill, using_fpr, &deopt);
            }
            // Float C-function calls (Math.sqrt/sin/…): save the live FP pool
            // around the call.
            AsmInst::CFunc_F_F {
                f,
                src,
                dst,
                using_fpr,
            } => self.encode_linst(LInst::CFunc_F_F {
                f,
                src,
                dst,
                using_fpr,
                base: frame.base_stack_offset,
            }),
            AsmInst::CFunc_FF_F {
                f,
                lhs,
                rhs,
                dst,
                using_fpr,
            } => self.encode_linst(LInst::CFunc_FF_F {
                f,
                lhs,
                rhs,
                dst,
                using_fpr,
                base: frame.base_stack_offset,
            }),
            // Method definition (`def`). aarch64 bails on a live fpr pool reg.
            AsmInst::MethodDef {
                name,
                func_id,
                using_fpr,
                error,
            } => {
                let error = labels[error].clone();
                self.emit_method_def(name, func_id, using_fpr, &error);
            }
            AsmInst::SingletonMethodDef {
                obj,
                name,
                func_id,
                using_fpr,
                error,
            } => {
                let error = labels[error].clone();
                self.emit_singleton_method_def(obj, name, func_id, using_fpr, &error);
            }
            // Exception / non-local control flow (raise / retry / redo / ensure).
            // All branch into the shared entry_raise unwind path.
            AsmInst::Raise => {
                let loop_jit_spill_bytes = frame.loop_jit_spill_bytes;
                self.emit_raise(loop_jit_spill_bytes);
            }
            AsmInst::Retry(pc) => {
                let loop_jit_spill_bytes = frame.loop_jit_spill_bytes;
                self.emit_retry(pc, loop_jit_spill_bytes);
            }
            AsmInst::EnsureEnd {
                pc,
                spliced_break,
                spliced_ret,
            } => {
                let loop_jit_spill_bytes = frame.loop_jit_spill_bytes;
                let spliced_break = spliced_break.map(lower_spliced_arm);
                let spliced_ret = spliced_ret.map(lower_spliced_arm);
                self.emit_ensure_end(pc, loop_jit_spill_bytes, spliced_break, spliced_ret);
            }
            // The same splice across an *intermediate* frame's `ensure`:
            // defer keyed on that frame, tear down to its call site and
            // return into it tagged (#1185, stage 2).
            AsmInst::SplicedExitToOuter {
                kind,
                host,
                callee,
                expect,
                pc,
            } => {
                let host = host.unwrap_concrete();
                let callee = callee.unwrap_concrete();
                let expect = expect.unwrap_concrete();
                self.emit_spliced_exit_to_outer(kind, host, callee, expect, pc);
            }
            AsmInst::SplicedExitLanding { kind, dest } => {
                let dest = frame.resolve_label(&mut self.jit, dest);
                self.emit_spliced_exit_landing(kind, &dest);
            }
            // Generic `yield` (block target resolved at runtime). aarch64 builds
            // the block frame and calls the funcdata indirectly; both arches
            // record the block call's return address under `evict` for the
            // following `ChainExit`.
            AsmInst::Yield {
                callid,
                simple,
                proc,
                splat,
                error,
                evict,
            } => {
                let error = labels[error].clone();
                self.emit_yield(callid, simple, proc, splat, &error, evict);
            }
            // Generic send (target resolved at runtime): the admission test
            // deopts before anything is reserved; the send itself records its
            // return address under `evict`, like `Yield`.
            AsmInst::GuardSendResolvable {
                callid,
                recv,
                using_fpr,
                cache,
                deopt,
                split,
            } => {
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("generic send target"));
                let split =
                    split.map(|(fids, other)| (fids, frame.resolve_label(&mut self.jit, other)));
                self.emit_guard_send_resolvable(callid, recv, using_fpr, cache, &deopt, split);
            }
            AsmInst::GuardNativeTarget {
                bit,
                using_fpr,
                deopt,
            } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                self.emit_guard_native_target(bit, using_fpr, &deopt);
            }
            AsmInst::RespondTo {
                cache,
                name,
                include_all,
                using_fpr,
                deopt,
            } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("respond_to?"));
                self.emit_respond_to(cache, name, include_all, using_fpr, &deopt);
            }
            AsmInst::GenericSend {
                callid,
                recv,
                cache,
                error,
                evict,
                pc,
            } => {
                let error = labels[error].clone();
                let cs = &store[callid];
                let simple_args = (cs.splat_pos().is_empty()
                    && cs.kw_args().is_empty()
                    && cs.hash_splat_pos().is_empty()
                    && !cs.forwarding
                    && cs.block_fid.is_none()
                    && cs.block_arg.is_none()
                    && cs.pos_num <= GENERIC_SEND_COPY_MAX)
                    .then_some((cs.args, cs.pos_num));
                self.emit_generic_send(callid, recv, cache, simple_args, &error, evict, pc);
            }
            // ---- Specialized inlined-frame family ------------------------------
            // These lower an inlined callee / block frame. Each arm is identical
            // on both arches and dispatches to a per-arch method of the same name
            // (defined in `arch/x86_64/compile/` for x86, `arch/aarch64/compile.rs` for aarch64).
            // Clean return / block-break out of an inlined frame.
            AsmInst::MethodRetSpecialized { rbp_offset }
            | AsmInst::BlockBreakSpecialized { rbp_offset } => {
                let off = rbp_offset.unwrap_concrete();
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.method_return_specialized(off);
                    },
                );
            }
            // Outer-scope local access at a pre-resolved frame offset.
            AsmInst::StoreOuterFprHomeF { src, home } => {
                let disp = home.unwrap_concrete();
                let base = frame.base_stack_offset;
                self.emit_store_outer_fpr_home_f(src, disp, base);
            }
            AsmInst::LoadOuterFprHomeF { dst, home } => {
                let disp = home.unwrap_concrete().expect(
                    "home read of an unsaved fpr — the widen path leaves the \
                     reverse-map entry, so a referenced pool home is always saved",
                );
                let base = frame.base_stack_offset;
                self.emit_load_outer_fpr_home_f(dst, disp, base);
            }
            AsmInst::BoxOuterHomeToDynVar {
                home, offset, reg, ..
            } => {
                let disp = home.unwrap_concrete().expect(
                    "deferred outer home is always a spill slot — its resolve is unconditional",
                );
                let offset = offset.unwrap_concrete();
                self.emit_box_outer_home_to_dynvar(disp, offset, reg);
            }
            AsmInst::GuardFloatToOuterHomeF { home, deopt } => {
                let disp = home.unwrap_concrete().expect(
                    "adopted outer home is always a spill slot — its resolve is unconditional",
                );
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                let src = GP::Rdi;
                self.emit_guard_float_to_outer_home_f(src, disp, &deopt);
            }
            AsmInst::LoadDynVarSpecialized { offset, reg } => {
                let off = offset.unwrap_concrete();
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.load_dyn_var_specialized(off, reg);
                    },
                );
            }
            AsmInst::StoreDynVarSpecialized { offset, dst, src } => {
                let off = offset.unwrap_concrete();
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.store_dyn_var_specialized(off, dst, src);
                    },
                );
            }
            // Direct call into an inlined method entry; the return address is
            // recorded under `evict` so the following `ChainExit` can register
            // this site. Labels are resolved now (frame); the call runs at drain
            // time, where `do_specialized_call`'s return address is the correct
            // position.
            AsmInst::SpecializedCall { entry, evict } => {
                let entry_label = frame.resolve_label(&mut self.jit, entry);
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        let return_addr = cg.do_specialized_call(entry_label);
                        cg.set_deopt_with_return_addr(return_addr, evict);
                    },
                );
            }
            // The body of a frameless callee, emitted here inside the caller's
            // (`Codegen::gen_inline_call`). A callee side exit lands on the
            // caller's deopt at this call, or — after a side effect — makes
            // the window a frame and converts this one by `spec`.
            AsmInst::InlineCall {
                spec_id,
                delta,
                redo,
                using_fpr,
                spec,
                block_handler,
                lazy_home,
            } => {
                let redo = self.deopt_label(labels, redo, DeoptCause::Static("inline redo"));
                let replay = spec.into_replay(frame.base_stack_offset);
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, store, _, _| {
                        cg.gen_inline_call(
                            store,
                            spec_id,
                            delta,
                            redo,
                            using_fpr,
                            replay,
                            block_handler,
                            lazy_home,
                            class_version,
                        );
                    },
                );
            }
            AsmInst::U64ToStack(imm, slot) => self.encode_linst(LInst::StoreImm {
                imm,
                mem: LMem::Slot(slot),
            }),
            // Specialized `yield`: build the block frame, then branch into the
            // inlined block entry (no patch point).
            AsmInst::YieldArrayExpand {
                callid,
                callee_fid,
                fill,
            } => {
                let offset = store[callee_fid].get_offset();
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_yield_array_expand(callid, callee_fid, &fill, offset);
                    },
                );
            }
            AsmInst::SetupYieldFrame { meta, outer } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.setup_yield_frame(meta, outer);
                    },
                );
            }
            AsmInst::YieldOuterLfp { outer } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.yield_outer_lfp(outer);
                    },
                );
            }
            AsmInst::YieldWindowLfp { up } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.yield_window_lfp(up);
                    },
                );
            }
            AsmInst::SpecializedYield { entry, evict } => {
                let entry_label = frame.resolve_label(&mut self.jit, entry);
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        let return_addr = cg.do_specialized_call(entry_label);
                        cg.set_deopt_with_return_addr(return_addr, evict);
                    },
                );
            }
            // Inlined builtin method body: lower to `LInst::Inline`, the
            // context-carrying escape hatch. Unlike every other `LInst` (which
            // is store-free and goes through `encode_linst`), its emit needs
            // `store`/`labels`/`base`, so it is dispatched here via
            // `encode_linst_inline` — the one LIR op whose machine-code emit
            // lives at the lowering boundary rather than in `encode_linst`.
            AsmInst::Inline(proc) => self.encode_linst_inline(
                LInst::Inline(proc),
                store,
                labels,
                frame.base_stack_offset,
            ),
            // §20 (B): typed array integer-index read/assign (replaces the
            // `ir.inline` closures, so `AsmInst` is `Clone`). The per-arch
            // index-register setup + `array_index*` call lives in
            // `gen_array_index*`.
            AsmInst::ArrayIndex {
                kind,
                dst,
                base,
                idx,
            } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_array_index(kind, dst, base, idx);
                    },
                );
            }
            AsmInst::ArrayIndexAssign {
                kind,
                using_fpr,
                error,
                wb,
            } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, labels, _| {
                        cg.gen_array_index_assign(kind, using_fpr, &labels[error], wb);
                    },
                );
            }
            // Typed field-load (replaces the `ir.inline` escape hatch for trivial
            // field-reader inline builtins). Goal-2 proof: an inline builtin's
            // codegen expressed once in arch-neutral LIR via an existing op.
            AsmInst::LoadFieldToReg { dst, base, disp } => self.encode_linst(LInst::Load {
                dst: dst.into(),
                mem: LMem::Field {
                    base: base.into(),
                    disp,
                },
            }),
            // Typed bool-field load (replaces the `emit_*_exclude_end` closures).
            AsmInst::BoolFieldToReg { dst, base, disp } => {
                self.encode_linst(LInst::BoolFieldToReg { dst, base, disp })
            }
            // Typed container-length-as-fixnum (replaces `emit_array_size` /
            // `emit_string_bytesize`).
            AsmInst::ArrayLenFixnum { dst, base } => {
                self.encode_linst(LInst::ArrayLenFixnum { dst, base })
            }
            AsmInst::StringLenFixnum { dst, base } => {
                self.encode_linst(LInst::StringLenFixnum { dst, base })
            }
            // The hash intrinsics branch on the representation, so they are
            // emitted per arch rather than as straight-line LIR.
            AsmInst::HashLenFixnum {
                dst,
                base,
                layout,
                sub_dead,
            } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_hash_len_fixnum(dst, base, layout, sub_dead);
                    },
                );
            }
            AsmInst::HashCompareByIdentity { dst, base } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_hash_compare_by_identity(dst, base);
                    },
                );
            }
            AsmInst::HashDefault {
                dst,
                base,
                want_proc,
            } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_hash_default(dst, base, want_proc);
                    },
                );
            }
            AsmInst::HashEntryAt { want_key, layout } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_hash_entry_at(want_key, layout);
                    },
                );
            }
            AsmInst::HashProbe {
                layout,
                hashindex,
                digest,
                key_eq,
            } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_hash_probe(layout, hashindex, digest, key_eq);
                    },
                );
            }
            AsmInst::HashLiveAt { layout } => {
                self.lower_via_inline(
                    store,
                    labels,
                    frame.base_stack_offset,
                    move |cg, _, _, _| {
                        cg.gen_hash_live_at(layout);
                    },
                );
            }
            // Typed bool predicates (replace `emit_kernel_nil` / `emit_object_not`).
            AsmInst::IsNilToBool { dst, src } => self.encode_linst(LInst::IsNilToBool { dst, src }),
            AsmInst::NotToBool { dst, src } => self.encode_linst(LInst::NotToBool { dst, src }),
            AsmInst::BoolBinOp {
                kind,
                dst,
                lhs,
                rhs,
            } => self.encode_linst(LInst::BoolBinOp {
                kind,
                dst,
                lhs,
                rhs,
            }),
            // `Math.sqrt` (replaces the `emit_math_sqrt` closure). Resolve the
            // deopt label and pass the frame base, like the guard family.
            AsmInst::MathSqrt { fsrc, fret, deopt } => {
                let deopt =
                    self.deopt_label(labels, deopt, DeoptCause::Static("Math.sqrt: not a float"));
                self.encode_linst(LInst::MathSqrt {
                    fsrc,
                    fret,
                    deopt,
                    base: frame.base_stack_offset,
                });
            }
            // `Integer#succ` (replaces `emit_integer_succ`): resolve the deopt.
            AsmInst::IntegerSucc { reg, deopt } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Value(reg));
                self.encode_linst(LInst::IntegerSucc { reg, deopt });
            }
            // `Kernel#block_given?` (replaces `emit_block_given`).
            AsmInst::BlockGiven { dst } => self.encode_linst(LInst::BlockGiven { dst }),
            // ---- Class/module definition + misc runtime-call ops --------------
            // `class`/`module` (re)definition + body, and `class << obj`. aarch64
            // bails on a live fpr pool reg / out-of-range frame offset.
            AsmInst::ClassDef {
                base,
                superclass,
                dst,
                name,
                func_id,
                is_module,
                using_fpr,
                error,
            } => {
                let error = labels[error].clone();
                self.class_def(
                    base, superclass, dst, name, func_id, is_module, using_fpr, &error,
                );
            }
            AsmInst::SingletonClassDef {
                base,
                dst,
                func_id,
                using_fpr,
                error,
            } => {
                let error = labels[error].clone();
                self.singleton_class_def(base, dst, func_id, using_fpr, &error);
            }
            // Forwarding-trampoline helper frame setup (aarch64 bails on an
            // out-of-range frame offset).
            AsmInst::SetArgumentsForwardedHelper { callid, callee_fid } => {
                let offset = store[callee_fid].get_offset();
                self.jit_set_arguments_forwarded_helper(callid, callee_fid, offset);
            }
            // Trap for statically-unreachable code: call the panicking helper.
            AsmInst::Unreachable => {
                self.emit_unreachable();
            }
            // `**kwrest` fixup: call `correct_rest_kw(&table, lfp)`, which
            // answers the Hash. The (name, slot) table was laid down before
            // this unit's code (`Codegen::resolve_rest_kw_tables`).
            AsmInst::RestKw { table, .. } => {
                let table = table.expect("kwrest table laid down before codegen");
                self.emit_rest_kw(table);
            }
            // Not a shared instruction: hand off to the per-arch backend.
            other => {
                self.compile_asmir_arch(store, frame, labels, other, class_version);
            }
        }
    }

    ///
    /// Resolve the deopt handler a guard should branch to.
    ///
    /// **This is the only way to reach a deopt handler from a JIT body**, and
    /// it demands a [`DeoptCause`] — the caller is the one place that knows
    /// which register (if any) still holds a meaningful operand on every
    /// edge into the branch. `SideExitLabels` deliberately has no
    /// `Index<AsmDeopt>` impl, so a new guard cannot skip the question.
    ///
    /// In normal builds this is the bare handler label and the `cause`
    /// argument is discarded, so not one byte of emitted code changes. Under
    /// `deopt` on x86-64 it returns a per-branch trampoline that records the
    /// cause and the branch identity before jumping on to the (still
    /// deduplicated) handler — see [`crate::codegen::jitgen::deopt_log`].
    ///
    #[cfg_attr(feature = "deopt", track_caller)]
    #[cfg_attr(not(feature = "deopt"), inline)]
    pub(crate) fn deopt_label(
        &mut self,
        labels: &SideExitLabels,
        idx: AsmDeopt,
        cause: DeoptCause,
    ) -> DestLabel {
        #[cfg(all(feature = "deopt", target_arch = "x86_64"))]
        {
            let (exit_id, created_at) = labels.deopt_meta(idx);
            // A `SideExit::Branch` is ordinary control flow, not an exit:
            // nothing to log.
            if exit_id == u32::MAX {
                return labels.raw_deopt(idx).clone();
            }
            let site = deopt_log::register_site(deopt_log::DeoptSite {
                lowered_at: std::panic::Location::caller(),
                created_at,
                cause,
            });
            let _ = exit_id;
            let entry = self.jit.label();
            self.encode_linst(LInst::DeoptTrampoline {
                entry: entry.clone(),
                deopt: labels.raw_deopt(idx).clone(),
                cause,
                site,
            });
            return entry;
        }
        #[cfg(not(all(feature = "deopt", target_arch = "x86_64")))]
        {
            let _ = cause;
            labels.raw_deopt(idx).clone()
        }
    }

    ///
    /// Branch to *target* when the condition flags read as *flags* say
    /// *brkind* (`AsmInst::BrFlags`).
    ///
    fn encode_br_flags(&mut self, flags: CondFlags, brkind: BrKind, target: DestLabel) {
        match flags {
            CondFlags::Int(kind) => {
                let mut cond = LCond::from_int_cmp(kind).unwrap_or(LCond::Eq);
                if brkind == BrKind::BrIfNot {
                    cond = cond.invert();
                }
                self.encode_linst(LInst::CondBr { cond, target });
            }
            CondFlags::Float(kind) => self.encode_linst(LInst::FloatCondBr {
                kind,
                brkind,
                dest: target,
            }),
        }
    }

    ///
    /// Emit the one context-carrying `LInst`: `LInst::Inline`. The wrapped
    /// generator closure emits arch-appropriate asm directly and, unlike the
    /// store-free `encode_linst`, needs the compile context (`store`, the
    /// side-exit `labels`, and the frame `base`). It is therefore dispatched
    /// from the AsmIR→LIR lowering boundary (`compile_asmir`) rather than from
    /// `encode_linst`. Accessing `InlineProcedure::proc` is sound here because
    /// `compile_shared` is a child module of `asmir`, where the field is
    /// declared.
    ///
    pub(in crate::codegen::jitgen) fn encode_linst_inline(
        &mut self,
        inst: LInst,
        store: &Store,
        labels: &SideExitLabels,
        base: usize,
    ) {
        match inst {
            LInst::Inline(proc) => (proc.proc)(self, store, labels, base),
            _ => unreachable!("encode_linst_inline only handles LInst::Inline"),
        }
    }

    /// (§9 9a) Emit a frame-needing ordering pseudo-op. Unlike `encode_linst`
    /// (frameless) and `encode_linst_inline` (`store`/`labels`/`base`), this
    /// reproduces the position-metadata side effects that read/write the frame.
    pub(in crate::codegen::jitgen) fn encode_linst_frame(
        &mut self,
        inst: LInst,
        frame: &mut AsmInfo,
    ) {
        match inst {
            LInst::SourcePos { idx } => {
                let pos = self.jit.get_current() - frame.start_codepos;
                frame.sourcemap.push((idx, pos));
            }
            _ => unreachable!("encode_linst_frame only handles frame-needing pseudo-ops"),
        }
    }

    /// (§9a) Lower a not-yet-typed family op (specialized inlined-frame ops,
    /// `gen_array_index*`) through the `LInst::Inline` escape hatch, so every
    /// `AsmInst` produces an `LInst`. Resolve any frame `JitLabel`s to
    /// `DestLabel`s *before* calling — the closure runs at drain time with only
    /// `(store, labels, base)`, exactly like the inline-builtin generators.
    /// `self`'s ivar buffer into [`SELF_IVAR_BASE`]:
    /// `self.var_table.ptr`, two loads off self (`AsmInst::LoadSelfIVarBase`).
    fn encode_load_self_ivar_base(&mut self) {
        let base: LReg = SELF_IVAR_BASE.into();
        self.encode_linst(LInst::Load {
            dst: base,
            mem: LMem::Slot(SlotId::self_()),
        });
        self.encode_linst(LInst::Load {
            dst: base,
            mem: LMem::Field {
                base,
                disp: RVALUE_OFFSET_VAR as i32,
            },
        });
        self.encode_linst(LInst::Load {
            dst: base,
            mem: LMem::Field {
                base,
                disp: MONOVEC_PTR as i32,
            },
        });
    }

    fn lower_via_inline(
        &mut self,
        store: &Store,
        labels: &SideExitLabels,
        base: usize,
        f: impl FnOnce(&mut Codegen, &Store, &SideExitLabels, usize) + 'static,
    ) {
        self.encode_linst_inline(LInst::Inline(InlineProcedure::new(f)), store, labels, base);
    }

    ///
    /// Arch-neutral fallback of `encode_linst` for the macro-op `LInst`s — the
    /// irreducible per-arch sequences that delegate to an existing `emit_*`
    /// helper. Routing them here (rather than duplicating the delegation in each
    /// backend's `encode_linst`) keeps the per-arch encoder for the decomposed
    /// ops while still funnelling *all* emission through `encode_linst`.
    ///
    pub(in crate::codegen::jitgen) fn encode_linst_macro(&mut self, inst: LInst) {
        match inst {
            // (§9 9a) Ordering pseudo-ops: reproduce the inline jit calls at
            // drain time. Arch-neutral (pure `self.jit` ops), so they live here
            // rather than in each backend's `encode_linst`.
            LInst::SelectPage(page) => self.jit.select_page(page),
            LInst::BindLabel(label) => self.jit.bind_label(label),

            LInst::HandleError { error } => {
                self.emit_handle_error(&error);
            }

            LInst::InlineRet => {
                self.emit_inline_ret();
            }
            LInst::MethodRet {
                pc,
                loop_jit_spill_bytes,
            } => {
                self.emit_method_ret(pc, loop_jit_spill_bytes);
            }

            LInst::ChainExit { evict, replay } => {
                self.register_chain_exit(evict, replay);
            }

            other => unreachable!("encode_linst_macro: unexpected {other:?}"),
        }
    }
}

///
/// Runtime calls whose lowering is the same on both backends: the
/// arguments are executor / globals, immediates and frame slots, so each
/// lowers to one `LInst::CallRuntime` (plus a store of the result for the
/// `defined?` family that returns it).
///
impl Codegen {
    fn call_runtime(&mut self, func: u64, args: Vec<LArg>, using_fpr: UsingFpr) {
        self.encode_linst(LInst::CallRuntime {
            func,
            args,
            using_fpr,
            site_pc: None,
            helper_cfp: false,
        });
    }

    /// A runtime call that may run Ruby: it records the instruction's pc
    /// and brackets the call with `Executor::jit_helper_cfp`.
    fn call_runtime_at(
        &mut self,
        func: u64,
        args: Vec<LArg>,
        using_fpr: UsingFpr,
        pc: BytecodePtr,
    ) {
        self.encode_linst(LInst::CallRuntime {
            func,
            args,
            using_fpr,
            site_pc: Some(pc),
            helper_cfp: true,
        });
    }

    /// A runtime call that may run Ruby but reports no pc of its own: it
    /// brackets the call with `Executor::jit_helper_cfp`.
    fn call_runtime_helper(&mut self, func: u64, args: Vec<LArg>, using_fpr: UsingFpr) {
        self.encode_linst(LInst::CallRuntime {
            func,
            args,
            using_fpr,
            site_pc: None,
            helper_cfp: true,
        });
    }

    /// `[dst] <- result`.
    fn store_runtime_result(&mut self, dst: SlotId) {
        self.encode_linst(LInst::Store {
            src: GP::Rax,
            mem: LMem::Slot(dst),
        });
    }

    /// result <- `runtime::concatenate_string(vm, globals, &[arg], len)`.
    fn emit_concat_str(&mut self, arg: SlotId, len: u16, using_fpr: UsingFpr, pc: BytecodePtr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Addr(LMem::Slot(arg)),
            LArg::Imm(len as u64),
        ];
        self.call_runtime_at(
            runtime::concatenate_string as *const () as u64,
            args,
            using_fpr,
            pc,
        );
    }

    /// result <- `runtime::concatenate_regexp(vm, globals, &[arg], len)`.
    fn emit_concat_regexp(&mut self, arg: SlotId, len: u16, using_fpr: UsingFpr, pc: BytecodePtr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Addr(LMem::Slot(arg)),
            LArg::Imm(len as u64),
        ];
        self.call_runtime_at(
            runtime::concatenate_regexp as *const () as u64,
            args,
            using_fpr,
            pc,
        );
    }

    /// result <- `runtime::vm_get_constant(vm, globals, site, const_version)`
    /// (`AsmInst::LoadConstGeneric`).
    fn emit_load_const_generic(&mut self, site: ConstSiteId, using_fpr: UsingFpr, pc: BytecodePtr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(site.0 as u64),
            LArg::LabelWord(self.const_version_label()),
        ];
        self.call_runtime_at(
            runtime::vm_get_constant as *const () as u64,
            args,
            using_fpr,
            pc,
        );
    }

    /// `undef`: `runtime::undef_method(vm, globals, id)`.
    fn emit_undef_method(&mut self, undef: IdentId, using_fpr: UsingFpr, pc: BytecodePtr) {
        let args = vec![LArg::Executor, LArg::Globals, LArg::Imm(undef.get() as u64)];
        self.call_runtime_at(
            runtime::undef_method as *const () as u64,
            args,
            using_fpr,
            pc,
        );
    }

    /// `CheckExit`: `runtime::check_nonlocal_exit(vm, globals, kind, val)`.
    /// The Option<Value> result (None == error) is checked by the trailing
    /// HandleError.
    fn emit_check_exit(&mut self, kind: NonlocalExitKind, val: SlotId, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(kind as u64),
            LArg::Mem(LMem::LfpSlot(val)),
        ];
        self.call_runtime(
            runtime::check_nonlocal_exit as *const () as u64,
            args,
            using_fpr,
        );
    }

    /// `alias $new $old`: `runtime::alias_global_var(globals, new, old)`.
    fn emit_alias_gvar(&mut self, new: IdentId, old: IdentId, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Globals,
            LArg::Imm(new.get() as u64),
            LArg::Imm(old.get() as u64),
        ];
        self.call_runtime(
            runtime::alias_global_var as *const () as u64,
            args,
            using_fpr,
        );
    }

    /// `alias new old`: `runtime::alias_method(vm, globals, old, new)`, the
    /// names read from frame slots.
    fn emit_alias_method(
        &mut self,
        new: SlotId,
        old: SlotId,
        using_fpr: UsingFpr,
        pc: BytecodePtr,
    ) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Mem(LMem::LfpSlot(old)),
            LArg::Mem(LMem::LfpSlot(new)),
        ];
        self.call_runtime_at(
            runtime::alias_method as *const () as u64,
            args,
            using_fpr,
            pc,
        );
    }

    /// result <- @@name, through `runtime::check_class_var(vm, globals, name,
    /// &cache)`.
    fn emit_check_cvar(&mut self, name: IdentId, cache: u64, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(name.get() as u64),
            LArg::Imm(cache),
        ];
        self.call_runtime(
            runtime::check_class_var as *const () as u64,
            args,
            using_fpr,
        );
    }

    /// @@name <- [src], through `runtime::set_class_var(vm, globals, name,
    /// val, &cache)`.
    fn emit_store_cvar(&mut self, name: IdentId, cache: u64, src: SlotId, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(name.get() as u64),
            LArg::Mem(LMem::Slot(src)),
            LArg::Imm(cache),
        ];
        self.call_runtime(runtime::set_class_var as *const () as u64, args, using_fpr);
    }

    /// result <- $name, through `runtime::get_global_var(vm, globals, name,
    /// &cache)`; `cache` is the site's cache word (the `LoadGvar`
    /// instruction's second word).
    fn emit_load_gvar(&mut self, name: IdentId, cache: u64, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(name.get() as u64),
            LArg::Imm(cache),
        ];
        self.call_runtime(runtime::get_global_var as *const () as u64, args, using_fpr);
    }

    /// $name <- [src], through `runtime::set_global_var(vm, globals, name,
    /// val, &cache)`.
    fn emit_store_gvar(&mut self, name: IdentId, cache: u64, src: SlotId, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(name.get() as u64),
            LArg::Mem(LMem::Slot(src)),
            LArg::Imm(cache),
        ];
        self.call_runtime(runtime::set_global_var as *const () as u64, args, using_fpr);
    }

    /// result <- @@name, through `runtime::get_class_var(vm, globals, name,
    /// &cache)`.
    fn emit_load_cvar(&mut self, name: IdentId, cache: u64, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(name.get() as u64),
            LArg::Imm(cache),
        ];
        self.call_runtime(runtime::get_class_var as *const () as u64, args, using_fpr);
    }

    /// result <- `func(vm, globals, [lhs], [rhs], is_func_call)`: a binary
    /// operator through its generic runtime function.
    fn emit_generic_binop(
        &mut self,
        lhs: SlotId,
        rhs: SlotId,
        func: crate::executor::BinaryOpFn,
        is_func_call: bool,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    ) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Mem(LMem::Slot(lhs)),
            LArg::Mem(LMem::Slot(rhs)),
            LArg::Imm(is_func_call as u64),
        ];
        self.call_runtime_at(func as u64, args, using_fpr, pc);
    }

    /// result <- `runtime::array_teq(vm, globals, [lhs], [rhs])`.
    fn emit_array_teq(&mut self, lhs: SlotId, rhs: SlotId, using_fpr: UsingFpr, pc: BytecodePtr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Mem(LMem::Slot(lhs)),
            LArg::Mem(LMem::Slot(rhs)),
        ];
        self.call_runtime_at(runtime::array_teq as *const () as u64, args, using_fpr, pc);
    }

    /// result <- whether any element of the Array in [reg] is truthy
    /// (`runtime::array_any(vm, globals, [reg])`).
    fn emit_array_any(&mut self, reg: SlotId, using_fpr: UsingFpr) {
        let args = vec![LArg::Executor, LArg::Globals, LArg::Mem(LMem::Slot(reg))];
        self.call_runtime(runtime::array_any as *const () as u64, args, using_fpr);
    }

    /// `def name`: `runtime::define_method(vm, globals, name, func_id)`; an
    /// error goes to *error*.
    fn emit_method_def(
        &mut self,
        name: IdentId,
        func_id: FuncId,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(name.get() as u64),
            LArg::Imm(func_id.get() as u64),
        ];
        self.call_runtime(runtime::define_method as *const () as u64, args, using_fpr);
        self.encode_linst(LInst::HandleError {
            error: error.clone(),
        });
    }

    /// `def obj.name`: `runtime::singleton_define_method(vm, globals, name,
    /// func_id, [obj])`; an error goes to *error*.
    fn emit_singleton_method_def(
        &mut self,
        obj: SlotId,
        name: IdentId,
        func_id: FuncId,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Imm(name.get() as u64),
            LArg::Imm(func_id.get() as u64),
            LArg::Mem(LMem::Slot(obj)),
        ];
        self.call_runtime(
            runtime::singleton_define_method as *const () as u64,
            args,
            using_fpr,
        );
        self.encode_linst(LInst::HandleError {
            error: error.clone(),
        });
    }

    /// result <- the Hash in [hash] after inserting the `len` key/value
    /// pairs at `args` (a chunked Hash literal), through
    /// `runtime::hash_insert(vm, globals, &[args], len, [hash])`.
    fn emit_hash_insert(&mut self, hash: SlotId, args: SlotId, len: usize, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Addr(LMem::Slot(args)),
            LArg::Imm(len as u64),
            LArg::Mem(LMem::Slot(hash)),
        ];
        self.call_runtime_helper(runtime::hash_insert as *const () as u64, args, using_fpr);
    }

    /// result <- the Array in [dst] after concatenating the Array in [src]
    /// (a chunked Array literal), through `runtime::array_concat`.
    fn emit_array_concat(&mut self, dst: SlotId, src: SlotId, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Mem(LMem::Slot(dst)),
            LArg::Mem(LMem::Slot(src)),
        ];
        self.call_runtime_helper(runtime::array_concat as *const () as u64, args, using_fpr);
    }

    // ---- defined? ----
    //
    // Two shapes: the result comes back and is stored to `dst`
    // (yield / super / gvar / cvar), or `dst` is an out-pointer the runtime
    // writes through (const / method / ivar).

    /// [dst] <- "yield" if a block is callable, else nil.
    fn emit_defined_yield(&mut self, dst: SlotId, using_fpr: UsingFpr) {
        let args = vec![LArg::Executor, LArg::Globals];
        self.call_runtime(runtime::defined_yield as *const () as u64, args, using_fpr);
        self.store_runtime_result(dst);
    }

    /// [dst] <- "super" if `super` is callable, else nil.
    fn emit_defined_super(&mut self, dst: SlotId, using_fpr: UsingFpr) {
        let args = vec![LArg::Executor, LArg::Globals];
        self.call_runtime(runtime::defined_super as *const () as u64, args, using_fpr);
        self.store_runtime_result(dst);
    }

    /// [dst] <- "global-variable" if $name exists, else nil.
    fn emit_defined_gvar(&mut self, dst: SlotId, name: IdentId, using_fpr: UsingFpr) {
        let args = vec![LArg::Executor, LArg::Globals, LArg::Imm(name.get() as u64)];
        self.call_runtime(runtime::defined_gvar as *const () as u64, args, using_fpr);
        self.store_runtime_result(dst);
    }

    /// [dst] <- "class variable" if @@name exists, else nil.
    fn emit_defined_cvar(&mut self, dst: SlotId, name: IdentId, using_fpr: UsingFpr) {
        let args = vec![LArg::Executor, LArg::Globals, LArg::Imm(name.get() as u64)];
        self.call_runtime(runtime::defined_cvar as *const () as u64, args, using_fpr);
        self.store_runtime_result(dst);
    }

    /// defined?(Const), written through `dst`.
    fn emit_defined_const(&mut self, dst: SlotId, siteid: ConstSiteId, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Addr(LMem::Slot(dst)),
            LArg::Imm(siteid.0 as u64),
        ];
        self.call_runtime(runtime::defined_const as *const () as u64, args, using_fpr);
    }

    /// defined?(recv.name), written through `dst`.
    fn emit_defined_method(
        &mut self,
        dst: SlotId,
        recv: SlotId,
        name: IdentId,
        using_fpr: UsingFpr,
        pc: BytecodePtr,
    ) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Addr(LMem::Slot(dst)),
            LArg::Mem(LMem::Slot(recv)),
            LArg::Imm(name.get() as u64),
        ];
        // `respond_to?` / `respond_to_missing?` may run Ruby.
        self.call_runtime_at(
            runtime::defined_method as *const () as u64,
            args,
            using_fpr,
            pc,
        );
    }

    /// defined?(@name), written through `dst`.
    fn emit_defined_ivar(&mut self, dst: SlotId, name: IdentId, using_fpr: UsingFpr) {
        let args = vec![
            LArg::Executor,
            LArg::Globals,
            LArg::Addr(LMem::Slot(dst)),
            LArg::Imm(name.get() as u64),
        ];
        self.call_runtime(runtime::defined_ivar as *const () as u64, args, using_fpr);
    }
}

// Arch-neutral runtime helpers called (as function pointers) from both
// backends' emission primitives. The asm that loads and calls them differs per
// arch, but the Rust bodies are identical, so they live here once rather than
// being duplicated in `arch/x86_64/compile/*.rs` (x86) and `arch/aarch64/compile.rs` (aarch64).

/// Index of a heap-spilled ivar in its table: an `ObjTy::OBJECT` keeps the
/// first `OBJECT_INLINE_IVAR` in the cell.
fn self_heap_ivar_index(ivarid: IvarId, is_object_ty: bool) -> i32 {
    let ivar = ivarid.get() as i32;
    if is_object_ty {
        ivar - OBJECT_INLINE_IVAR as i32
    } else {
        ivar
    }
}

/// `self.@ivar = val` cold path (StoreIVarHeap): set via IvarId, growing the
/// var-table as needed.
pub(in crate::codegen::jitgen) extern "C" fn set_ivar(base: &mut RValue, id: IvarId, val: Value) {
    base.set_ivar_by_ivarid(id, val)
}

/// Grow `rvalue`'s heap ivar var-table to at least `heap_len` slots.
pub(in crate::codegen::jitgen) extern "C" fn extend_ivar(rvalue: &mut RValue, heap_len: usize) {
    rvalue.extend_ivar(heap_len);
}

/// Trap target for the `Unreachable` AsmInst (statically-unreachable code).
pub(in crate::codegen::jitgen) extern "C" fn unreachable() {
    unreachable!("reached unreachable code");
}

/// Generic `Array#[]=` fallback (out-of-fast-path index, shared view, or a
/// frozen receiver). Returns `None` and sets the error on failure (frozen,
/// or a negative index past the start).
///
/// An Array proper is stored into as the index-assign instruction does
/// it ([`Array::store`]: the index is checked before the frozen
/// receiver); the generator keeps a frozen one away from here when the
/// site is a method call (`array_index_assign` in builtins/array.rs). An
/// instance of a subclass is `Array#[]=` called as a method, which checks
/// the receiver first.
pub(in crate::codegen::jitgen) extern "C" fn set_array_integer_index(
    base: Value,
    index: i64,
    vm: &mut Executor,
    globals: &mut Globals,
    src: Value,
) -> Option<Value> {
    if base.class() == ARRAY_CLASS {
        Array::store(&globals.store, base, index, src)
    } else {
        base.as_array_mut(&globals.store)
            .and_then(|mut ary| ary.set_index(index, src))
    }
    .map_err(|err| vm.set_error(err))
    .ok()
}

/// Resolve a [`SplicedArm`]'s offsets for the lowering (#1185).
fn lower_spliced_arm(arm: SplicedArm) -> LSplicedArm {
    match arm {
        SplicedArm::Final { teardown } => LSplicedArm::Final {
            teardown: teardown.unwrap_concrete(),
        },
        SplicedArm::Hop { host, callee } => LSplicedArm::Hop {
            host: host.unwrap_concrete(),
            callee: callee.unwrap_concrete(),
        },
    }
}
