//!
//! The numeric binop / comparison **emission primitives** — the
//! register-allocated fixnum paths (`binop_integer*`, `gen_cmp*_integer*`),
//! the xmm float paths (`binop_float`, `gen_cmp*_float`), their constant
//! folds, and the operand-load discipline (`gp_ensure`,
//! `load_binary_(ret_)fpr`). Moved here from `compile/binary_op.rs` so the
//! per-method inline generators in `builtins/numeric/` can drive them while
//! the register-allocator internals stay private to `state`.
//!

use crate::codegen::jitgen::lir::ImmediateIsA;
use num::Zero;

use crate::bytecodegen::{BinOpK, UnOpK};

use super::*;

///
/// §18 handler separation: the allocation-free **decision** a float binary op
/// reduces to (the Layer-① result of `plan_binop_float`). `binop_float` then
/// executes it (Layer-② allocation + emission). Holding the decision as a value —
/// rather than branching straight into `def_C_float` / `load_binary_ret_fpr` —
/// is what makes the type/representation choice separable from the placement.
///
enum FloatBinOpPlan {
    /// Both operands are constant floats and the folded result is a flonum
    /// immediate: a pure constant, no fpr. Carries the folded `f64`.
    Fold(f64),
    /// The fpr path: load operands into fpr, allocate the destination, emit.
    FprOp,
    /// One operand is a constant: only `var` is loaded into an fpr, and the
    /// constant `imm` is the op's right operand as it stands
    /// (`FloatBinOpImm`). The constant may come from the left side for a
    /// commutative op.
    ImmRhs(ImmOperand),
}

///
/// A float binary op or comparison with exactly one constant operand:
/// the variable operand to load, and the constant, which the backend reads
/// from memory instead of an fpr. `swapped` when the constant was the
/// left operand.
///
#[derive(Clone, Copy)]
struct ImmOperand {
    var: SlotId,
    class: FOpClass,
    imm_slot: SlotId,
    imm_class: FOpClass,
    imm: f64,
    swapped: bool,
}

fn cmp<T>(kind: CmpKind, lhs: T, rhs: T) -> bool
where
    T: PartialEq + PartialOrd,
{
    match kind {
        CmpKind::Eq | CmpKind::TEq => lhs == rhs,
        CmpKind::Ne => lhs != rhs,
        CmpKind::Lt => lhs < rhs,
        CmpKind::Le => lhs <= rhs,
        CmpKind::Gt => lhs > rhs,
        CmpKind::Ge => lhs >= rhs,
    }
}

/// The magnitude bound below which every integer converts to f64 exactly.
const F64_EXACT_INT: i64 = 1 << 53;

impl AbstractState {
    fn fold_constant_cmp<T>(&mut self, kind: CmpKind, lhs: T, rhs: T, dst: Option<SlotId>)
    where
        T: PartialEq + PartialOrd,
    {
        let b = cmp(kind, lhs, rhs);
        self.def_C(dst, Immediate::bool(b));
    }

    pub(crate) fn check_concrete_i64(&self, lhs: SlotId, rhs: SlotId) -> Option<(i64, i64)> {
        let lhs = self.is_fixnum_literal(lhs)?.get();
        let rhs = self.is_fixnum_literal(rhs)?.get();
        Some((lhs, rhs))
    }

    #[allow(non_snake_case)]
    pub(crate) fn check_binary_C_f64(&self, lhs: SlotId, rhs: SlotId) -> Option<(f64, f64)> {
        let lhs = self.coerce_C_f64(lhs)?;
        let rhs = self.coerce_C_f64(rhs)?;
        Some((lhs, rhs))
    }

    ///
    /// `Float#%` and `Integer#%` with a Float divisor: `f(lhs, rhs)` on two
    /// doubles, with the zero divisor left to the builtin, which raises
    /// ZeroDivisionError (`flodivmod`; issue #2042).
    ///
    /// A constant divisor is tested here: zero declines (the ordinary call
    /// raises), anything else needs no guard. A divisor known only at run
    /// time is compared with `0.0` and deopts when equal, so that the
    /// interpreter runs the operator again and raises — also when the
    /// result is discarded.
    ///
    /// *int_recv*: the receiver is an Integer (converted to a double).
    ///
    pub(crate) fn float_rem(
        &mut self,
        ir: &mut AsmIr,
        f: extern "C" fn(f64, f64) -> f64,
        dst: Option<SlotId>,
        recv: SlotId,
        args: SlotId,
        int_recv: bool,
    ) -> bool {
        // A constant divisor that is neither an Integer nor a Float has no
        // FP load (see `is_C_non_f64`).
        if self.is_C_non_f64(args) {
            return false;
        }
        let divisor = self.coerce_C_f64(args);
        if divisor == Some(0.0) {
            return false;
        }
        if divisor.is_some()
            && let Some((lhs, rhs)) = self.check_binary_C_f64(recv, args)
        {
            let res = f(lhs, rhs);
            if match dst {
                Some(dst) => self.def_C_float(dst, res),
                None => true,
            } {
                return true;
            }
        }
        if divisor.is_some() && dst.is_none() {
            // Nothing to raise and nothing to compute.
            return true;
        }
        // Pin each operand across the loads and the dst alloc that follow:
        // the allocator may otherwise pick its fpr as the spill victim.
        let lhs = if int_recv {
            self.load_fpr_fixnum(ir, recv)
        } else {
            self.load_fpr(ir, recv)
        };
        self.pin_fpr(lhs);
        let rhs = self.load_fpr(ir, args);
        self.pin_fpr(rhs);
        if divisor.is_none() {
            let deopt = ir.new_deopt(self);
            ir.inline(move |r#gen, _, labels, base| {
                let deopt = r#gen.deopt_label(
                    labels,
                    deopt,
                    crate::codegen::jitgen::deopt_log::DeoptCause::Static("float modulo by zero"),
                );
                r#gen.guard_fpr_nonzero(rhs, &deopt, base);
            });
        }
        if let Some(dst) = dst {
            self.discard(dst);
            let using_fpr = self.get_using_fpr(ir);
            let dst = self.def_F(dst);
            ir.push(AsmInst::CFunc_FF_F {
                f,
                lhs,
                rhs,
                dst,
                using_fpr,
            });
        }
        self.unpin_fpr(rhs);
        self.unpin_fpr(lhs);
        true
    }

    fn binop_integer_folded(&mut self, kind: BinOpK, lhs: i64, rhs: i64) -> Option<Immediate> {
        match kind {
            BinOpK::Add => {
                if let Some(result) = lhs.checked_add(rhs) {
                    return Immediate::check_fixnum(result);
                }
            }
            BinOpK::Sub => {
                if let Some(result) = lhs.checked_sub(rhs) {
                    return Immediate::check_fixnum(result);
                }
            }
            BinOpK::Mul => {
                if let Some(result) = lhs.checked_mul(rhs) {
                    return Immediate::check_fixnum(result);
                }
            }
            BinOpK::Div => {
                if rhs.is_zero() {
                    return None;
                }
                return Immediate::check_fixnum(lhs.ruby_div(&rhs));
            }
            // Bitwise ops on two i63 fixnums always yield an i63 fixnum.
            BinOpK::BitOr => return Immediate::check_fixnum(lhs | rhs),
            BinOpK::BitAnd => return Immediate::check_fixnum(lhs & rhs),
            BinOpK::BitXor => return Immediate::check_fixnum(lhs ^ rhs),
            BinOpK::Rem | BinOpK::Exp | BinOpK::Shl | BinOpK::Shr => unreachable!(),
        }
        None
    }

    ///
    /// Integer binary operations
    ///
    /// ### in
    /// - rdi: lhs
    /// - rsi: rhs
    ///
    /// ### out
    /// - r15: dst
    ///
    pub(crate) fn binop_integer(
        &mut self,
        ir: &mut AsmIr,
        kind: BinOpK,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
    ) {
        if let Some((lhs, rhs)) = self.check_concrete_i64(lhs, rhs)
            && let Some(result) = self.binop_integer_folded(kind, lhs, rhs)
        {
            // The fold redefines `dst` as a constant; drop any stale GP cache of
            // it so a later op does not reuse the register's old value. Other
            // residents stay live (the fold emits nothing and reads no slot).
            if let Some(dst) = dst {
                self.gp_regfile.invalidate(dst);
            }
            self.def_C(dst, result);
            return;
        };

        // All four fixnum ops keep their operands and result in GP registers
        // (the local allocator), reusing residents across consecutive ops.
        self.binop_integer_gp(ir, kind, dst, lhs, rhs);
    }

    /// The register-allocated fixnum binop. Operands are brought into GP
    /// registers (reusing a resident copy, else materialized to the stack home
    /// and loaded + fixnum-guarded), the result is allocated a register (evicting
    /// the oldest resident if full), and the op runs in registers (overflow ->
    /// deopt). The result stays resident — its stack home is written only when
    /// the file is flushed (before a non-binop or at the block boundary) or
    /// re-homed by a deopt write-back.
    ///
    /// `Mul` and `Div` destroy the `rhs` register (Mul untags it in place; Div's
    /// `idiv` sequence sarq's it), and `Div` produces its quotient in `rax`. So
    /// for those two the `rhs` resident is written back to its home (if dirty and
    /// still live) before the op and dropped from the file afterwards, and `Div`
    /// pins both operands so the result lands in a distinct register.
    fn binop_integer_gp(
        &mut self,
        ir: &mut AsmIr,
        kind: BinOpK,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
    ) {
        // Immediate form: `Add`/`Sub` with a compile-time fixnum constant on
        // one side (either side for the commutative `Add`) folds the constant
        // into the instruction's immediate operand — no register
        // materialization, no untag adjustment (`(2a+1) ± 2k = 2(a±k)+1`),
        // overflow detection preserved. Constant-constant was already folded
        // by `binop_integer`.
        if matches!(kind, BinOpK::Add | BinOpK::Sub) {
            let var_imm = if let Some(k) = self.is_fixnum_literal(rhs) {
                Some((lhs, k.get()))
            } else if kind == BinOpK::Add
                && let Some(k) = self.is_fixnum_literal(lhs)
            {
                Some((rhs, k.get()))
            } else {
                None
            };
            if let Some((var, k)) = var_imm
                && let Some(imm) = k.checked_mul(2).and_then(|v| i32::try_from(v).ok())
            {
                self.binop_integer_imm(ir, kind, dst, var, imm);
                return;
            }
        }
        // Division by a positive power-of-two constant `2^s`: Ruby's floored
        // quotient is an arithmetic right shift, which on the tagged value
        // is `(2a+1) >> s | 1` — no `idiv`, no divide-by-zero check, and it
        // cannot overflow. `imm` carries the shift count `s`.
        if kind == BinOpK::Div
            && let Some(k) = self.is_fixnum_literal(rhs)
            && let k = k.get()
            && k > 1
            && (k as u64).is_power_of_two()
        {
            let s = k.trailing_zeros() as i32;
            let dst_range = IntRange::div(self.int_range(lhs), self.int_range(rhs));
            self.binop_integer_imm_inner(ir, kind, dst, lhs, s, dst_range, true);
            return;
        }
        // Bitwise ops with a constant on either side: the constant goes into
        // the instruction as an immediate applied to the tagged value. `&` and
        // `|` take the tagged constant `2k+1` (`(2a+1) & (2k+1) = 2(a&k)+1`),
        // `^` takes `2k` (`(2a+1) ^ 2k = 2(a^k)+1`), so the result is tagged
        // with no fix-up. Only when that fits a sign-extended 32-bit immediate.
        if matches!(kind, BinOpK::BitAnd | BinOpK::BitOr | BinOpK::BitXor) {
            let var_lit = if let Some(k) = self.is_fixnum_literal(rhs) {
                Some((lhs, rhs, k.get()))
            } else if let Some(k) = self.is_fixnum_literal(lhs) {
                Some((rhs, lhs, k.get()))
            } else {
                None
            };
            if let Some((var, lit, k)) = var_lit {
                let operand = if kind == BinOpK::BitXor {
                    k.checked_mul(2)
                } else {
                    k.checked_mul(2).and_then(|v| v.checked_add(1))
                };
                if let Some(imm) = operand.and_then(|v| i32::try_from(v).ok()) {
                    let var_range = self.int_range(var);
                    let lit_range = self.int_range(lit);
                    let dst_range = if kind == BinOpK::BitAnd {
                        IntRange::bit_and(var_range, lit_range)
                    } else {
                        IntRange::bit_or(var_range, lit_range)
                    };
                    self.binop_integer_imm_inner(ir, kind, dst, var, imm, dst_range, true);
                    return;
                }
            }
        }
        // The operands' ranges, read before `dst` (possibly one of them) is
        // redefined (`doc/jit_int_range.md`).
        let lhs_range = self.int_range(lhs);
        let rhs_range = self.int_range(rhs);
        let (dst_range, no_overflow) = match kind {
            BinOpK::Add => (
                IntRange::add(lhs_range, rhs_range),
                IntRange::binop_cannot_overflow(lhs_range, rhs_range, false),
            ),
            BinOpK::Sub => (
                IntRange::UNKNOWN,
                IntRange::binop_cannot_overflow(lhs_range, rhs_range, true),
            ),
            BinOpK::Mul => (IntRange::mul(lhs_range, rhs_range), false),
            BinOpK::Div => (IntRange::div(lhs_range, rhs_range), false),
            BinOpK::BitAnd => (IntRange::bit_and(lhs_range, rhs_range), false),
            BinOpK::BitOr | BinOpK::BitXor => (IntRange::bit_or(lhs_range, rhs_range), false),
            _ => (IntRange::UNKNOWN, false),
        };
        // `Mul` and `Div` destroy the `rhs` register before their overflow /
        // divide-by-zero side-exit (Mul `sarq`s it; Div's idiv sequence too).
        let rhs_clobbered = matches!(kind, BinOpK::Mul | BinOpK::Div);
        // 1. Load the operands into registers (reusing a resident copy).
        let (lhs_gp, lhs_guard) = self.gp_ensure(ir, lhs, &[]);
        let (rhs_gp, rhs_guard) = self.gp_ensure(ir, rhs, &[lhs_gp]);
        // Same slot on both sides (`x + x`): one guard proves both operands.
        let rhs_guard = rhs_guard && lhs != rhs;
        // 1b. For `Mul`/`Div`: the op clobbers `rhs_gp` before the side-exit,
        //     so every holder of that register — `rhs` and any slot copied from
        //     it — is written to its home if dirty and forgotten *before* the
        //     deopt snapshot. The snapshot must re-home them from their
        //     (now-current) stack homes, not from the dead register — a
        //     `dirty_residents()` entry would otherwise store garbage to the slot
        //     on deopt (e.g. the untagged divisor, an invalid `Value`). A fresh /
        //     constant operand is already recoverable (its home is current, or it
        //     re-materializes from `LinkMode::C`). The register still physically
        //     holds `rhs` for the op itself.
        if rhs_clobbered {
            for (reg, slot) in self.gp_regfile.evict_reg(rhs_gp) {
                ir.reg2stack(reg, slot);
            }
        }
        // 2. Plan the result register and make room for it *before* the deopt
        //    snapshot (see `plan_dst_reg`). `Add`/`Sub` compute in the dst
        //    position, preferring `lhs_gp` itself (in place, or a binding
        //    transfer from a clean live resident — no move), and fall back to a
        //    distinct register when `lhs` is dirty (its register must survive
        //    to the side exit for the deopt write-back) or shared with other
        //    slots. `Mul`/`Div` clobber `rhs` and (Div) produce in `rax`, so
        //    pin both operands and take a distinct register. `x + x` (both
        //    operands in one register) uses the tagged-order doubling
        //    sequence, which reads the shared operand before any untag — so it
        //    may compute in place in the shared register too.
        let double = kind == BinOpK::Add && lhs_gp == rhs_gp;
        let extra_pinned: &[GP] = if double && !rhs_clobbered {
            &[]
        } else {
            &[rhs_gp]
        };
        let plan = self.plan_dst_reg(ir, lhs, lhs_gp, !rhs_clobbered, extra_pinned, dst);
        // 3. Snapshot the deopt write-back *before* clearing: it must re-home the
        //    dirty residents that are live at this op's PC — which includes a
        //    dirty operand that is itself a dead-after temporary (a prior binop
        //    result consumed here). The guards and the overflow check below all
        //    side-exit to this point, where the interpreter re-reads the operands
        //    from their stack homes, so they have to be recoverable.
        let deopt = ir.new_deopt(self);
        // 4. `dst` is about to be redefined: drop any stale GP cache of it (done
        //    after the snapshot, so a `dst` that aliases a dirty operand is still
        //    re-homed for the re-execution). Then clear `next_sp`: every
        //    temporary the stack pointer has popped is now dead. `next_sp` is
        //    the sp *after* this op, so the operands — already read into
        //    registers in step 1 — are freed here too. This must run after the
        //    load (which still reads them) and before the result allocation (so
        //    the result can reuse a freed operand's register).
        let dst_gp = self.take_dst_reg(ir, plan, lhs, lhs_gp, extra_pinned, dst);
        // An operand not yet proven a fixnum is only speculatively an integer,
        // so guard it; the guard then *proves* it a fixnum, so refine its
        // abstract type in place (keeping the resident) — a later integer op on
        // the same slot consumes it guard-free via `is_fixnum`, resident or not.
        if lhs_guard {
            ir.push(AsmInst::GuardClass(lhs_gp, CachedClass::INTEGER, deopt));
            self.refine_S_fixnum(lhs);
        }
        if rhs_guard {
            ir.push(AsmInst::GuardClass(rhs_gp, CachedClass::INTEGER, deopt));
            self.refine_S_fixnum(rhs);
        }
        if double {
            ir.push(AsmInst::IntegerDouble {
                dst: dst_gp,
                lhs: lhs_gp,
                deopt,
            });
        } else {
            ir.integer_binop_reg(kind, dst_gp, lhs_gp, rhs_gp, deopt, no_overflow);
        }
        if let Some(dst) = dst {
            // Define first (this clears any stale resident of `dst` via `clear`),
            // then bind the result register.
            self.def_S_guarded(dst, Guarded::Fixnum);
            self.set_int_range(dst, dst_range);
            self.gp_regfile.bind(dst_gp, dst, /* dirty */ true);
        }
    }

    /// Immediate-form fixnum `Add`/`Sub`: `dst = lhs <kind> k` with the
    /// constant folded into the instruction (see `AsmInst::IntegerBinOpImm`).
    /// `imm` is the doubled untagged constant `2k` (i32-gated by the caller).
    fn binop_integer_imm(
        &mut self,
        ir: &mut AsmIr,
        kind: BinOpK,
        dst: Option<SlotId>,
        lhs: SlotId,
        imm: i32,
    ) {
        // `imm` is `2k`; the range is of the untagged `k`.
        let k = (imm / 2) as i64;
        let k = if kind == BinOpK::Sub { -k } else { k };
        let lhs_range = self.int_range(lhs);
        let dst_range = IntRange::add_imm(lhs_range, k);
        let no_overflow = IntRange::add_imm_cannot_overflow(lhs_range, k);
        self.binop_integer_imm_inner(ir, kind, dst, lhs, imm, dst_range, no_overflow);
    }

    /// Emit an `AsmInst::IntegerBinOpImm` for `dst = lhs <kind> imm`, with
    /// the result's range and overflow proof already worked out.
    /// `lhs % 2^k` for a fixnum `lhs`: `lhs & mask` on the tagged value
    /// (`mask = 2^(k+1) - 1`, Ruby's floored modulo for either sign), in the
    /// local GP file like the other immediate-operand ops, so the result
    /// stays in a register. `false` when the mask does not fit an
    /// immediate.
    pub(crate) fn rem_pow2_gp(
        &mut self,
        ir: &mut AsmIr,
        dst: Option<SlotId>,
        lhs: SlotId,
        divisor: i64,
    ) -> bool {
        let Some(imm) = divisor
            .checked_mul(2)
            .and_then(|v| i32::try_from(v - 1).ok())
        else {
            return false;
        };
        self.binop_integer_imm_inner(
            ir,
            BinOpK::BitAnd,
            dst,
            lhs,
            imm,
            IntRange::rem_imm(divisor),
            true,
        );
        true
    }

    fn binop_integer_imm_inner(
        &mut self,
        ir: &mut AsmIr,
        kind: BinOpK,
        dst: Option<SlotId>,
        lhs: SlotId,
        imm: i32,
        dst_range: IntRange,
        no_overflow: bool,
    ) {
        let (lhs_gp, lhs_guard) = self.gp_ensure(ir, lhs, &[]);
        // Plan and reserve the result register before the snapshot, then
        // snapshot, then clear — the same three steps as `binop_integer_gp`.
        let plan = self.plan_dst_reg(ir, lhs, lhs_gp, true, &[], dst);
        let deopt = ir.new_deopt(self);
        let dst_gp = self.take_dst_reg(ir, plan, lhs, lhs_gp, &[], dst);
        if lhs_guard {
            ir.push(AsmInst::GuardClass(lhs_gp, CachedClass::INTEGER, deopt));
            self.refine_S_fixnum(lhs);
        }
        ir.push(AsmInst::IntegerBinOpImm {
            kind,
            dst: dst_gp,
            lhs: lhs_gp,
            imm,
            deopt,
            no_overflow,
        });
        if let Some(dst) = dst {
            self.def_S_guarded(dst, Guarded::Fixnum);
            self.set_int_range(dst, dst_range);
            self.gp_regfile.bind(dst_gp, dst, /* dirty */ true);
        }
    }

    /// Plan the result register of an integer op, **before** its deopt
    /// snapshot, and make room for it. Returns whether the op computes in
    /// place in `lhs_gp`; otherwise a distinct register is reserved (any
    /// eviction that requires is spilled *now*, so the snapshot taken next
    /// lists no register the result will overwrite — see
    /// `GpRegFile::reserve`). The decision reads the file as it will be after
    /// the post-snapshot clearing (`invalidate(dst)`, `free_above_sp`).
    ///
    /// In place (`in_place_ok` only — `Mul`/`Div` never qualify) when:
    /// * `lhs` is **clean** (or unbound — a dead-after temp, a dst-aliasing
    ///   operand, or a constant's load register): a live clean resident
    ///   transfers its register to the result with no data move (its stack
    ///   home is current, so nothing is lost); the slot simply drops to `S`.
    ///   A **dirty** `lhs` is re-homed *from `lhs_gp`* by the deopt
    ///   write-back, and the op would clobber that register before the
    ///   overflow side-exit — the interpreter would then re-execute the op
    ///   with a corrupted operand — so it gets a distinct register (the
    ///   lowering's `mov dst, lhs` preserves the operand register).
    /// * `lhs_gp` will hold nothing but `lhs`: a register **shared** with
    ///   other slots (copies of `lhs` whose stores are still owed) carries
    ///   their only copy, so it must survive.
    /// * `lhs_gp` carries no other live operand (`x + x`: lhs and rhs share
    ///   one register — clobbering it in place would corrupt the rhs read).
    fn plan_dst_reg(
        &mut self,
        ir: &mut AsmIr,
        lhs: SlotId,
        lhs_gp: GP,
        in_place_ok: bool,
        extra_pinned: &[GP],
        dst: Option<SlotId>,
    ) -> DstPlan {
        // The loop's pinned local is computed straight into the pin
        // register (in place when it is the clean `lhs` itself), so that it
        // is current there for the rest of the loop with no move.
        if let Some(p) = self.gp_regfile.pin_dst(dst)
            && !extra_pinned.contains(&p)
            && (lhs_gp != p || (in_place_ok && self.gp_regfile.dirty_reg_of(lhs).is_none()))
        {
            return DstPlan::Pin(p);
        }
        let next_sp = self.next_sp();
        let in_place = in_place_ok
            && self.gp_regfile.dirty_reg_of(lhs).is_none()
            && !extra_pinned.contains(&lhs_gp)
            && self.gp_regfile.will_hold_at_most(lhs_gp, lhs, next_sp, dst);
        if !in_place {
            let mut pinned = vec![lhs_gp];
            pinned.extend_from_slice(extra_pinned);
            for (reg, slot) in self.gp_regfile.reserve(&pinned, next_sp, dst) {
                ir.reg2stack(reg, slot);
            }
        }
        if in_place {
            DstPlan::InPlace
        } else {
            DstPlan::Fresh
        }
    }

    /// The post-snapshot half of [`Self::plan_dst_reg`]: drop the stale cache
    /// of `dst` and the popped temporaries, then hand out the planned result
    /// register — `lhs_gp` itself (in place), or a register `reserve` left
    /// free, so no spill lands after the snapshot.
    fn take_dst_reg(
        &mut self,
        ir: &mut AsmIr,
        plan: DstPlan,
        lhs: SlotId,
        lhs_gp: GP,
        extra_pinned: &[GP],
        dst: Option<SlotId>,
    ) -> GP {
        if let Some(dst) = dst {
            self.gp_regfile.invalidate(dst);
        }
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        if let DstPlan::Pin(p) = plan {
            return p;
        }
        if plan == DstPlan::InPlace {
            debug_assert!(
                self.gp_regfile
                    .will_hold_at_most(lhs_gp, lhs, next_sp, None)
            );
            self.gp_regfile.invalidate(lhs);
            return lhs_gp;
        }
        let mut pinned = vec![lhs_gp];
        pinned.extend_from_slice(extra_pinned);
        let (gp, spills) = self.gp_regfile.alloc_reg(&pinned);
        debug_assert!(
            spills.is_empty(),
            "reserve() must have made room before the snapshot"
        );
        for (reg, slot) in spills {
            ir.reg2stack(reg, slot);
        }
        gp
    }

    /// Bring `slot` into a GP register, reusing its resident copy when present
    /// (no reload) and otherwise materializing it to its stack home and loading
    /// it. The returned bool asks the caller to emit a fixnum guard; it is
    /// decided by the slot's abstract type (`is_fixnum`), never by residency —
    /// a reloaded slot that an earlier guard/def already proved a fixnum (e.g.
    /// an evicted binop result) is consumed guard-free, exactly like a resident
    /// one.
    fn gp_ensure(&mut self, ir: &mut AsmIr, slot: SlotId, pinned: &[GP]) -> (GP, bool) {
        if let Some(gp) = self.gp_regfile.reg_of(slot) {
            // Reuse the resident copy. Whether it needs a fixnum class guard is
            // the slot's abstract type, not a per-resident flag: a resident
            // produced by an integer op is `Guarded::Fixnum` (no guard), while one
            // produced by a `call`/`yield` result or a frozen literal is a general
            // `Value` / heap class (`is_fixnum == false`) and must be guarded
            // before integer use.
            return (gp, !self.is_fixnum(slot));
        }
        // Compile-time fixnum constant: load the tagged immediate straight into a
        // register, skipping the stack-home round-trip (`%1 = %2 + 1` loads `1`
        // as `movabs gp, 0x3` rather than materializing it to a slot and reading
        // it back). The value is a known fixnum, so it needs no guard.
        if let Some(v) = self.fixnum_literal_value(slot) {
            let (gp, spills) = self.gp_regfile.alloc_reg(pinned);
            for (reg, s) in spills {
                ir.reg2stack(reg, s);
            }
            ir.lit2reg(v, gp);
            self.gp_regfile.bind(gp, slot, /* dirty */ false);
            return (gp, false);
        }
        // Not resident and not a constant: put the value at its canonical stack
        // home (a no-op for an `S` slot; materializes a boxed float), then load it.
        self.write_back(ir, slot, Keep::All);
        // The loop's pinned local reloads into the pin register, where the
        // rest of the loop's blocks find it.
        if let Some(gp) = self.gp_regfile.stale_pin_of(slot) {
            ir.stack2reg(slot, gp);
            self.gp_regfile.validate_pin(gp);
            return (gp, !self.is_fixnum(slot));
        }
        let (gp, spills) = self.gp_regfile.alloc_reg(pinned);
        for (reg, s) in spills {
            ir.reg2stack(reg, s);
        }
        ir.stack2reg(slot, gp);
        self.gp_regfile.bind(gp, slot, /* dirty */ false);
        // Guard iff the slot is not already a proven fixnum — the same criterion
        // as the resident path above. An `S(Fixnum)` slot's stack home always
        // holds the proven-fixnum value, so reloading it (after an eviction or
        // a flush) needs no re-guard.
        (gp, !self.is_fixnum(slot))
    }

    /// prepare the GP register file for a float op that keeps
    /// the residents alive (it computes in xmm without clobbering them). The op
    /// reads its operands from their stack homes, so a GP-resident operand — the
    /// integer side of a mixed `Integer <op> Float` — is written back to its home
    /// and marked clean (it stays cached for a following integer op). Finally any
    /// stale GP cache of the result slot is dropped.
    fn binop_float_folded(&self, kind: BinOpK, lhs: f64, rhs: f64) -> Option<f64> {
        Some(match kind {
            BinOpK::Add => lhs + rhs,
            BinOpK::Sub => lhs - rhs,
            BinOpK::Mul => lhs * rhs,
            BinOpK::Div => lhs.ruby_div(&rhs),
            _ => return None,
        })
    }

    ///
    /// §18 handler separation: the **decision** half of `binop_float`, a pure
    /// (`&self`, allocation-free) function of the operand state — the Layer-①
    /// part. It chooses between a constant fold (both operands constant floats and
    /// the result is a flonum immediate) and the fpr path, *without* allocating an
    /// fpr or emitting. `binop_float` then *executes* the chosen plan (the Layer-②
    /// allocation + emission). Separating the two is the template for un-welding
    /// each float-op handler's type/representation decision from its
    /// allocation+emission.
    ///
    fn plan_binop_float(&self, kind: BinOpK, info: FBinOpInfo) -> FloatBinOpPlan {
        if let Some((lhs, rhs)) = self.check_binary_C_f64(info.lhs, info.rhs)
            && let Some(result) = self.binop_float_folded(kind, lhs, rhs)
            && Immediate::flonum(result).is_some()
        {
            FloatBinOpPlan::Fold(result)
        } else if let Some(op) = self.imm_operand(info, matches!(kind, BinOpK::Add | BinOpK::Mul)) {
            FloatBinOpPlan::ImmRhs(op)
        } else {
            FloatBinOpPlan::FprOp
        }
    }

    ///
    /// The [`ImmOperand`] of *info* when exactly one operand is a numeric
    /// constant: the right one, or the left one when *swappable*.
    ///
    fn imm_operand(&self, info: FBinOpInfo, swappable: bool) -> Option<ImmOperand> {
        match (self.coerce_C_f64(info.lhs), self.coerce_C_f64(info.rhs)) {
            (None, Some(imm)) => Some(ImmOperand {
                var: info.lhs,
                class: info.lhs_class,
                imm_slot: info.rhs,
                imm_class: info.rhs_class,
                imm,
                swapped: false,
            }),
            (Some(imm), None) if swappable => Some(ImmOperand {
                var: info.rhs,
                class: info.rhs_class,
                imm_slot: info.lhs,
                imm_class: info.lhs_class,
                imm,
                swapped: true,
            }),
            _ => None,
        }
    }

    ///
    /// Load the variable operand of *op* into an fpr; the constant stays a
    /// constant (its slot keeps `C`), read only for liveness.
    ///
    fn load_imm_operand(&mut self, ir: &mut AsmIr, op: ImmOperand, exact: bool) -> FPReg {
        let fpr = self.fetch_float_assume(ir, op.var, op.class, exact);
        match op.imm_class {
            FOpClass::Float => self.use_as_float(op.imm_slot),
            FOpClass::Integer | FOpClass::Numeric => self.use_as_value(op.imm_slot),
        }
        fpr
    }

    pub(crate) fn binop_float(
        &mut self,
        ir: &mut AsmIr,
        kind: BinOpK,
        dst: Option<SlotId>,
        info: FBinOpInfo,
    ) {
        match self.plan_binop_float(kind, info) {
            FloatBinOpPlan::Fold(result) => {
                // `plan_binop_float` already verified `Immediate::flonum`, so this
                // always succeeds — a pure Layer-① constant, no fpr.
                let folded = self.def_C_float(dst, result);
                debug_assert!(folded);
            }
            FloatBinOpPlan::FprOp => {
                let (lhs, rhs, dst) = self.load_binary_ret_fpr(ir, dst, info);
                if let Some(dst) = dst {
                    ir.fpr_binop(kind, lhs, rhs, dst);
                }
            }
            FloatBinOpPlan::ImmRhs(op) => {
                let lhs = self.load_imm_operand(ir, op, false);
                // As in `load_binary_ret_fpr`: in place only when nothing
                // else holds the operand's fpr, and the operand pinned while
                // the destination is allocated.
                self.pin_fpr(lhs);
                let dst = dst.map(|dst| {
                    if dst == op.var && !self.fpr_shared(lhs, dst) {
                        self.def_F_with_fpr(dst, lhs)
                    } else {
                        self.def_F(dst)
                    }
                });
                self.unpin_fpr(lhs);
                if let Some(dst) = dst {
                    ir.fpr_binop_imm(kind, lhs, op.imm, dst);
                }
            }
        }
    }

    pub(crate) fn gen_cmp_integer(
        &mut self,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
    ) {
        if let Some((lhs, rhs)) = self.check_concrete_i64(lhs, rhs) {
            // The fold redefines `dst`; drop any stale GP cache of it.
            if let Some(dst) = dst {
                self.gp_regfile.invalidate(dst);
            }
            self.fold_constant_cmp(kind, lhs, rhs, dst);
            return;
        };
        // One operand a bignum constant (`x <= 0xffff_ffff_ffff_ffff`, the
        // dewasm mask idiom): guard the other operand fixnum and the result
        // is decided by the constant's sign alone. Without this the fixnum
        // guard lands on the constant itself and fails on every execution.
        if self.fold_bigint_const_cmp(ir, kind, dst, lhs, rhs) {
            return;
        }
        self.gen_cmp_integer_gp(ir, kind, dst, lhs, rhs);
    }

    /// The (variable side, folded answer) of a comparison with a bignum
    /// constant on the other side: `fixnum <op> B` orders by B's sign
    /// alone (equality never holds), flipped when B is the lhs. `None`
    /// when neither side is a bignum constant.
    fn bigint_cmp_fold_plan(
        &self,
        kind: CmpKind,
        lhs: SlotId,
        rhs: SlotId,
    ) -> Option<(SlotId, bool)> {
        let (var, const_above, const_on_lhs) = if let Some(pos) = self.is_bigint_literal_sign(rhs) {
            (lhs, pos, false)
        } else if let Some(pos) = self.is_bigint_literal_sign(lhs) {
            (rhs, pos, true)
        } else {
            return None;
        };
        let var_is_less = const_above != const_on_lhs;
        let b = match kind {
            CmpKind::Lt | CmpKind::Le => var_is_less,
            CmpKind::Gt | CmpKind::Ge => !var_is_less,
            CmpKind::Eq | CmpKind::TEq => false,
            CmpKind::Ne => true,
        };
        Some((var, b))
    }

    /// The fixnum guard a bignum-constant fold's answer depends on: a
    /// bignum in the variable operand must still deopt. Skipped when the
    /// slot is already fixnum-proven or itself a fixnum constant.
    fn guard_fixnum_for_fold(&mut self, ir: &mut AsmIr, var: SlotId) {
        if self.is_fixnum_literal(var).is_none() {
            let (var_gp, var_guard) = self.gp_ensure(ir, var, &[]);
            if var_guard {
                let deopt = ir.new_deopt(self);
                ir.push(AsmInst::GuardClass(var_gp, CachedClass::INTEGER, deopt));
                self.refine_S_fixnum(var);
            }
        }
    }

    /// The `gen_cmp_integer` bignum-constant fold: when one operand is a
    /// compile-time bignum constant, emit only the fixnum guard for the
    /// other operand and link `dst` to the constant boolean answer.
    /// Returns false (emitting nothing) when neither side qualifies.
    pub(crate) fn fold_bigint_const_cmp(
        &mut self,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
    ) -> bool {
        let Some((var, b)) = self.bigint_cmp_fold_plan(kind, lhs, rhs) else {
            return false;
        };
        self.guard_fixnum_for_fold(ir, var);
        if let Some(dst) = dst {
            self.gp_regfile.invalidate(dst);
        }
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        self.def_C(dst, Value::bool(b));
        true
    }

    /// the register-allocated fixnum comparison. Operands are
    /// brought into GP registers (reusing residents from a prior binop), guarded,
    /// and compared in registers; the boolean result is stored to `dst`'s stack
    /// home (a bool is never a GP resident, so the file shrinks by the operands
    /// the stack pointer has popped and gains nothing).
    fn gen_cmp_integer_gp(
        &mut self,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
    ) {
        // Immediate form: a compile-time fixnum constant rhs is folded into
        // the compare as its tagged value `2k+1` (tagged fixnums compare in
        // the same order as their untagged values) — no register
        // materialization. Constant-constant was folded by the caller.
        if let Some(k) = self.is_fixnum_literal(rhs)
            && let Some(imm) = k
                .get()
                .checked_mul(2)
                .and_then(|v| v.checked_add(1))
                .and_then(|v| i32::try_from(v).ok())
        {
            let (lhs_gp, lhs_guard) = self.gp_ensure(ir, lhs, &[]);
            let deopt = ir.new_deopt(self);
            if let Some(dst) = dst {
                self.gp_regfile.invalidate(dst);
            }
            let next_sp = self.next_sp();
            self.gp_regfile.free_above_sp(next_sp);
            if lhs_guard {
                ir.push(AsmInst::GuardClass(lhs_gp, CachedClass::INTEGER, deopt));
                self.refine_S_fixnum(lhs);
            }
            ir.push(AsmInst::IntegerCmpImm {
                kind,
                dst,
                lhs: lhs_gp,
                imm,
            });
            if let Some(dst) = dst {
                self.def_S(dst);
            }
            return;
        }
        let (lhs_gp, lhs_guard) = self.gp_ensure(ir, lhs, &[]);
        let (rhs_gp, rhs_guard) = self.gp_ensure(ir, rhs, &[lhs_gp]);
        // Snapshot the deopt write-back before clearing (the guards side-exit to
        // a point where the interpreter re-reads the operands from their homes).
        let deopt = ir.new_deopt(self);
        // The result `dst` is redefined as a bool: drop any stale GP cache of it.
        if let Some(dst) = dst {
            self.gp_regfile.invalidate(dst);
        }
        // Clear the popped operand temporaries so a following binop can reuse
        // their registers.
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        // Guard-then-refine, as in `binop_integer_gp`: the guard proves the
        // operand a fixnum, so record that on the slot and later integer ops
        // consume it guard-free.
        if lhs_guard {
            ir.push(AsmInst::GuardClass(lhs_gp, CachedClass::INTEGER, deopt));
            self.refine_S_fixnum(lhs);
        }
        if rhs_guard {
            ir.push(AsmInst::GuardClass(rhs_gp, CachedClass::INTEGER, deopt));
            self.refine_S_fixnum(rhs);
        }
        ir.integer_cmp_reg(kind, dst, lhs_gp, rhs_gp);
        if let Some(dst) = dst {
            self.def_S(dst);
        }
    }

    pub(crate) fn gen_cmp_float(
        &mut self,
        ir: &mut AsmIr,
        dst: Option<SlotId>,
        info: FBinOpInfo,
        kind: CmpKind,
    ) {
        if let Some((lhs, rhs)) = self.check_binary_C_f64(info.lhs, info.rhs) {
            self.fold_constant_cmp(kind, lhs, rhs, dst);
            return;
        };
        self.guard_float_cmp_exact(ir, info);
        if let Some(op) = self.imm_operand(info, true) {
            let lhs = self.load_imm_operand(ir, op, true);
            let kind = if op.swapped {
                int_range::flip(kind)
            } else {
                kind
            };
            ir.push(AsmInst::FloatCmpImm {
                kind,
                lhs,
                rhs: op.imm,
            });
        } else {
            let binary_fpr = self.load_binary_fpr(ir, info, true);
            ir.push(AsmInst::FloatCmp {
                kind,
                lhs: binary_fpr.0,
                rhs: binary_fpr.1,
            });
        }
        self.def_rax2acc(ir, dst);
    }

    ///
    /// `lhs <=> rhs` for two fixnums: the Fixnum `-1`, `0` or `1` in `dst`.
    /// An operand the state has not proven a fixnum is guarded (a deopt, or
    /// the residual arm of `JitContext::cmp3_dispatch`).
    ///
    pub(crate) fn gen_cmp3_integer(
        &mut self,
        ir: &mut AsmIr,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
    ) {
        if let Some((lhs, rhs)) = self.check_concrete_i64(lhs, rhs) {
            // The fold redefines `dst`; drop any stale GP cache of it.
            if let Some(dst) = dst {
                self.gp_regfile.invalidate(dst);
            }
            self.def_C(dst, Value::from_ord(lhs.cmp(&rhs)));
            return;
        }
        self.load_fixnum(ir, lhs, GP::Rdi);
        self.load_fixnum(ir, rhs, GP::Rcx);
        ir.inline_keeping_ivar_base(|r#gen, _, _, _| r#gen.gen_fixnum_cmp3());
        self.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    }

    ///
    /// `lhs <=> rhs` on doubles (a fixnum operand converted, within the
    /// range where that is exact): the Fixnum `-1`, `0` or `1` in `dst`, or
    /// `nil` when either operand is NaN.
    ///
    pub(crate) fn gen_cmp3_float(&mut self, ir: &mut AsmIr, dst: Option<SlotId>, info: FBinOpInfo) {
        if let Some((lhs, rhs)) = self.check_binary_C_f64(info.lhs, info.rhs) {
            if let Some(dst) = dst {
                self.gp_regfile.invalidate(dst);
            }
            let res = lhs.partial_cmp(&rhs).map_or(Value::nil(), Value::from_ord);
            self.def_C(dst, res);
            return;
        };
        self.guard_float_cmp_exact(ir, info);
        let (lhs, rhs) = self.load_binary_fpr(ir, info, true);
        ir.push(AsmInst::FloatCmp3 { lhs, rhs });
        self.def_rax2acc(ir, dst);
    }

    /// The register-allocated fixnum compare whose answer is consumed only by
    /// the following conditional branch: like `gen_cmp_integer_gp`, but the
    /// boolean is never materialized — the compare leaves it in the condition
    /// flags, which this returns for the caller to report
    /// (`JitContext::set_cond_flags`), and the dead `dst` temp is parked as
    /// `nil`.
    ///
    /// The branch terminates the basic block, so the register file is
    /// **flushed** — every dirty resident spilled to its stack home — *before*
    /// the compare (nothing may come between the flags and the branch), and
    /// both successor blocks see slots in their canonical homes. The operands
    /// stay in their registers for the compare.
    ///
    /// `None`, emitting nothing, when the comparison folds at compile time
    /// (both operands constant, or a bignum constant on one side): the caller
    /// takes [`gen_cmp_integer`](Self::gen_cmp_integer), which links `dst` to
    /// the answer, and the branch resolves statically.
    pub(crate) fn gen_cmp_integer_flags(
        &mut self,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: SlotId,
        lhs: SlotId,
        rhs: SlotId,
    ) -> Option<CondFlags> {
        if self.check_concrete_i64(lhs, rhs).is_some()
            || self.bigint_cmp_fold_plan(kind, lhs, rhs).is_some()
        {
            return None;
        }
        // Immediate form, as in `gen_cmp_integer_gp`: fold a constant rhs
        // into the compare as its tagged value `2k+1`.
        let imm = self.is_fixnum_literal(rhs).and_then(|k| {
            k.get()
                .checked_mul(2)
                .and_then(|v| v.checked_add(1))
                .and_then(|v| i32::try_from(v).ok())
        });
        let (lhs_gp, lhs_guard) = self.gp_ensure(ir, lhs, &[]);
        let rhs_gp = match imm {
            Some(_) => None,
            None => Some(self.gp_ensure(ir, rhs, &[lhs_gp])),
        };
        // Snapshot the deopt write-back before the flush (the guards
        // side-exit to a point where the interpreter re-reads the operands).
        let deopt = ir.new_deopt(self);
        // Guard-then-refine, as in `binop_integer_gp`. The refinement is
        // recorded on the slot (not the register file), so it survives the
        // block-terminator flush below and propagates to the successor blocks.
        if lhs_guard {
            ir.push(AsmInst::GuardClass(lhs_gp, CachedClass::INTEGER, deopt));
            self.refine_S_fixnum(lhs);
        }
        if let Some((rhs_gp, true)) = rhs_gp {
            ir.push(AsmInst::GuardClass(rhs_gp, CachedClass::INTEGER, deopt));
            self.refine_S_fixnum(rhs);
        }
        // Block terminator: spill the dirty residents to their stack homes
        // before the compare (the operands' registers still hold their values
        // for it), leaving the file empty for both successors.
        self.gp_regfile.invalidate(dst);
        // The operands popped past this instruction are read by the compare
        // from their registers and by no one after it: not stored home.
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        self.flush_gp_keep_pin(ir);
        match rhs_gp {
            Some((rhs_gp, _)) => ir.cmp_flags(lhs_gp, rhs_gp),
            None => ir.cmp_imm_flags(lhs_gp, imm.unwrap()),
        }
        // The temp is the branch's sole use; park a nil so any later
        // write-back of the dead slot is still a Value.
        self.def_C(dst, Value::nil());
        Some(CondFlags::Int(kind))
    }

    ///
    /// `lhs == rhs` (*kind* `Eq`) or `lhs != rhs` (`Ne`) decided by the raw
    /// words alone, for receivers whose equality is identity (`Symbol#==` /
    /// `#===`, `BasicObject#==`, and the default `!=` on top of either): no
    /// guards. Leaves the answer in the condition flags for the following
    /// branch; `dst` is the branch's temp.
    ///
    pub(crate) fn gen_identity_cmp_flags(
        &mut self,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: SlotId,
        lhs: SlotId,
        rhs: SlotId,
    ) -> CondFlags {
        debug_assert!(matches!(kind, CmpKind::Eq | CmpKind::Ne));
        let (lhs_gp, _) = self.gp_ensure(ir, lhs, &[]);
        let (rhs_gp, _) = self.gp_ensure(ir, rhs, &[lhs_gp]);
        // Block terminator, as in `gen_cmp_integer_flags`.
        self.gp_regfile.invalidate(dst);
        // The operands popped past this instruction are read by the compare
        // from their registers and by no one after it: not stored home.
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        self.flush_gp_keep_pin(ir);
        ir.cmp_flags(lhs_gp, rhs_gp);
        self.def_C(dst, Value::nil());
        CondFlags::Int(kind)
    }

    ///
    /// `subject.is_a?(class)`, or `instance_of?` with *exact*
    /// (`AsmInst::KindOfConst`), with the answer left
    /// in the condition flags for the branch that follows; `dst` is the
    /// branch's temp. The block-terminator protocol of
    /// [`Self::gen_cmp_integer_flags`].
    ///
    pub(in crate::codegen::jitgen) fn gen_kind_of_flags(
        &mut self,
        ir: &mut AsmIr,
        dst: SlotId,
        subject: SlotId,
        class: ClassId,
        imm: ImmediateIsA,
        depth: Option<u32>,
        exact: bool,
    ) -> CondFlags {
        let (reg, _) = self.gp_ensure(ir, subject, &[]);
        self.gp_regfile.invalidate(dst);
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        self.flush_gp_keep_pin(ir);
        ir.push(AsmInst::KindOfConst {
            reg,
            class,
            imm,
            depth,
            exact,
            flags: true,
        });
        self.def_C(dst, Value::nil());
        CondFlags::Int(CmpKind::Eq)
    }

    ///
    /// `dst = lhs == rhs` (or `!=`) as a bool, decided by the raw words
    /// alone; see [`Self::gen_identity_cmp_flags`].
    ///
    pub(crate) fn gen_identity_cmp(
        &mut self,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
    ) {
        debug_assert!(matches!(kind, CmpKind::Eq | CmpKind::Ne));
        let (lhs_gp, _) = self.gp_ensure(ir, lhs, &[]);
        let (rhs_gp, _) = self.gp_ensure(ir, rhs, &[lhs_gp]);
        if let Some(dst) = dst {
            self.gp_regfile.invalidate(dst);
        }
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        ir.integer_cmp_reg(kind, dst, lhs_gp, rhs_gp);
        if let Some(dst) = dst {
            self.def_S(dst);
        }
    }

    pub(in crate::codegen::jitgen) fn load_binary_fpr(
        &mut self,
        ir: &mut AsmIr,
        info: FBinOpInfo,
        // A comparison: a fixnum the conversion would round leaves.
        exact: bool,
    ) -> (FPReg, FPReg) {
        let FBinOpInfo {
            lhs,
            rhs,
            lhs_class,
            rhs_class,
            ..
        } = info;
        if lhs != rhs {
            // Loading lhs may set an `Sf` mode on its fpr. Without pinning,
            // the next allocator call (when loading rhs) can demote that
            // same fpr via Phase-1 of `try_alloc_fpr_demote` and hand it
            // back as the rhs fpr — so the consumer would compare /
            // arithmetic the value with itself. Pin lhs across the rhs
            // load to force the allocator to pick a different physical
            // register.
            let lhs_fpr = self.fetch_float_assume(ir, lhs, lhs_class, exact);
            self.pin_fpr(lhs_fpr);
            let rhs_fpr = self.fetch_float_assume(ir, rhs, rhs_class, exact);
            self.unpin_fpr(lhs_fpr);
            (lhs_fpr, rhs_fpr)
        } else {
            let lhs = self.fetch_float_assume(ir, lhs, lhs_class, exact);
            (lhs, lhs)
        }
    }

    fn load_binary_ret_fpr(
        &mut self,
        ir: &mut AsmIr,
        dst: Option<SlotId>,
        info: FBinOpInfo,
    ) -> (FPReg, FPReg, Option<FPReg>) {
        let (lhs, rhs) = self.load_binary_fpr(ir, info, false);
        // Pin both operands while allocating the destination — `def_F` calls
        // `alloc_fpr`, which can otherwise pick `lhs` or `rhs` as the spill
        // victim and alias dst onto an operand the consumer still needs.
        self.pin_fpr(lhs);
        self.pin_fpr(rhs);
        let dst = dst.map(|dst| {
            // In place only when nothing else holds `lhs`'s fpr: a copy
            // (`y = x`) shares it with its source (#1726).
            if dst == info.lhs && !self.fpr_shared(lhs, dst) {
                self.def_F_with_fpr(dst, lhs);
                lhs
            } else {
                self.def_F(dst)
            }
        });
        self.unpin_fpr(rhs);
        self.unpin_fpr(lhs);
        (lhs, rhs, dst)
    }

    ///
    /// `Integer#-@`: fold a state-known fixnum (unless negating it leaves
    /// the fixnum range), else guard the operand and negate in place —
    /// `FixnumNeg` deopts on the `FIXNUM_MIN` overflow.
    ///
    pub(crate) fn unop_integer_neg(&mut self, ir: &mut AsmIr, dst: Option<SlotId>, src: SlotId) {
        if let Some(i) = self.is_fixnum_literal(src)
            && let Some(res) = i.get().checked_neg()
            && let Some(res) = Immediate::check_fixnum(res)
        {
            self.def_C(dst, res);
            return;
        }
        self.load_fixnum(ir, src, GP::Rdi);
        let deopt = ir.new_deopt(self);
        ir.push(AsmInst::FixnumNeg {
            reg: GP::Rdi,
            deopt,
        });
        self.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    }

    ///
    /// `Integer#~`: the complement of an i63 fixnum always fits i63, so the
    /// fold never overflows and the register form needs no deopt beyond the
    /// operand guard.
    ///
    pub(crate) fn unop_integer_bitnot(&mut self, ir: &mut AsmIr, dst: Option<SlotId>, src: SlotId) {
        if let Some(i) = self.is_fixnum_literal(src) {
            self.def_C(dst, Immediate::check_fixnum(!i.get()).unwrap());
            return;
        }
        self.load_fixnum(ir, src, GP::Rdi);
        ir.push(AsmInst::FixnumBitNot { reg: GP::Rdi });
        self.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    }

    ///
    /// `Integer#+@`: the identity, but the destination still has to be
    /// defined — and the operand still guarded, so a slot the state only
    /// *believes* to be a fixnum is checked before `dst` is typed as one.
    ///
    pub(crate) fn unop_integer_pos(&mut self, ir: &mut AsmIr, dst: Option<SlotId>, src: SlotId) {
        if let Some(i) = self.is_fixnum_literal(src) {
            self.def_C(dst, Immediate::check_fixnum(i.get()).unwrap());
            return;
        }
        self.load_fixnum(ir, src, GP::Rdi);
        self.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    }

    ///
    /// Fold a flonum immediate when the result is itself a flonum.
    /// Unary minus computes a new Float, while unary plus returns self.
    ///
    pub(crate) fn unop_float(
        &mut self,
        ir: &mut AsmIr,
        kind: UnOpK,
        dst: Option<SlotId>,
        src: SlotId,
    ) {
        debug_assert!(matches!(kind, UnOpK::Neg | UnOpK::Pos));
        if let Some(f) = self.is_flonum_literal(src) {
            let res = if kind == UnOpK::Neg {
                -f.get()
            } else {
                f.get()
            };
            if self.def_C_float(dst, res) {
                return;
            }
        }
        if kind == UnOpK::Pos {
            // Keep the original Value. For an F source, load boxes it once
            // and leaves the same Value in the source slot. An S(Float)
            // result also crosses a specialized return boxed, so the
            // caller never has to reconstruct it from the f64.
            self.load(ir, src, GP::Rdi);
            if self.class(src) != Some(FLOAT_CLASS) {
                let deopt = ir.new_deopt(self);
                self.guard_class(ir, src, GP::Rdi, CachedClass::FLOAT, deopt);
            }
            self.def_reg2acc_class(ir, GP::Rdi, dst, FLOAT_CLASS);
            return;
        }
        let fsrc = self.load_fpr(ir, src);
        if let Some(dst) = dst {
            self.pin_fpr(fsrc);
            let dst = self.def_F(dst);
            self.unpin_fpr(fsrc);
            ir.push(AsmInst::FloatUnOp {
                kind,
                src: fsrc,
                dst,
            });
        }
    }

    ///
    /// Guard the receiver's class ahead of an inline generator, so the
    /// generator may assume it (the direct-fire dispatchers call this before
    /// firing, mirroring the guard `compile_method_call` emits on the
    /// ordinary path).
    ///
    /// Emits nothing when the class is already proven (a constant operand, or
    /// a slot an earlier guard already refined — so a foldable site never
    /// materializes anything).
    ///
    /// Otherwise the guard is emitted **through the primitive that class's
    /// generators use to hold the value**, so that establishing the receiver
    /// costs nothing beyond what the generator was going to pay anyway:
    ///
    /// * `Integer` — `gp_ensure`, which brings the value into an
    ///   allocator-chosen GP register and reports whether it still needs the
    ///   fixnum guard. Guard-then-refine keeps the resident, so the
    ///   generator's own `gp_ensure` is a pure hit: same register, no reload,
    ///   no second guard. (Materializing into `Rdi` instead would make the
    ///   generator reload the value into a pool register — measurably slower
    ///   on integer-heavy code.)
    /// * `Float` — `load_fpr`, whose guarded unbox *is* the class check; the
    ///   generator's later `load_fpr` then finds the slot already in an fpr
    ///   and emits nothing.
    /// * anything else — materialize into `Rdi` and compare the class id.
    ///
    pub(crate) fn guard_recv_class(
        &mut self,
        ir: &mut AsmIr,
        slot: SlotId,
        class: CachedClass,
        // `Some`: a guard miss exits through a counter-gated recompile of
        // *target* (reason `BecamePolymorphic`) instead of a plain deopt,
        // so a site compiled before the VM saw class variance flips to the
        // polymorphic treatment instead of side-exiting forever.
        heal: Option<RecompileTarget>,
    ) {
        if self.class(slot) == Some(class.id()) {
            return;
        }
        // NOTE: a compile-time heap constant of the right class (a bignum
        // receiver, say) must NOT skip this guard: for INTEGER it doubles
        // as the fixnum-representation proof the inline generators build
        // on (a skipped guard let `BIGNUM_CONST >> 4` shift the raw heap
        // pointer). Bignum-constant sites are instead intercepted before
        // the dispatch (`compile_binary`'s fold / the generators' decline).
        let new_deopt = |state: &Self, ir: &mut AsmIr| match heal {
            Some(target) => {
                ir.new_recompile_deopt(state, RecompileReason::BecamePolymorphic, target)
            }
            None => ir.new_deopt(state),
        };
        match class {
            CachedClass::INTEGER => {
                let (gp, needs_guard) = self.gp_ensure(ir, slot, &[]);
                if needs_guard {
                    let deopt = new_deopt(self, ir);
                    ir.push(AsmInst::GuardClass(gp, CachedClass::INTEGER, deopt));
                    self.refine_S_fixnum(slot);
                }
            }
            CachedClass::FLOAT => {
                // The unboxing guard admits both float representations
                // (flonum and heap Float), so its misses are genuine class
                // misses — but the deopt is welded into `load_fpr`; healing
                // it is a separate plumbing job. Left plain for now.
                self.load_fpr(ir, slot);
            }
            _ => {
                // Snapshot before the guard: the side exit re-reads the
                // operands from their stack homes, so the write-back must be
                // the pre-guard placement.
                let deopt = new_deopt(self, ir);
                self.load(ir, slot, GP::Rdi);
                self.guard_class(ir, slot, GP::Rdi, class, deopt);
            }
        }
    }

    /// The float compare consumed only by the following conditional branch:
    /// the xmm mirror of [`gen_cmp_integer_flags`](Self::gen_cmp_integer_flags).
    /// As a block terminator it flushes the GP residents to their homes before
    /// the compare (after the operand loads, which read a resident operand
    /// from its register), then compares in xmm and leaves the answer in the
    /// condition flags. `None`, emitting nothing, when both operands
    /// are constant: the caller folds through
    /// [`gen_cmp_float`](Self::gen_cmp_float).
    pub(crate) fn gen_cmp_float_flags(
        &mut self,
        ir: &mut AsmIr,
        dst: SlotId,
        info: FBinOpInfo,
        kind: CmpKind,
    ) -> Option<CondFlags> {
        if self.check_binary_C_f64(info.lhs, info.rhs).is_some() {
            return None;
        }
        // Load the operands before dropping `dst`'s resident: `dst` is the
        // rhs itself for a `_%n = %m > %n` compare, and an operand that lives
        // only in a GP register (an ivar just loaded) must be read from
        // there (`FprLoad::FromStack`'s `gp`), not from its stale home.
        self.guard_float_cmp_exact(ir, info);
        if let Some(op) = self.imm_operand(info, true) {
            let lhs = self.load_imm_operand(ir, op, true);
            self.gp_regfile.invalidate(dst);
            let next_sp = self.next_sp();
            self.gp_regfile.free_above_sp(next_sp);
            self.flush_gp_keep_pin(ir);
            ir.push(AsmInst::FloatCmpFlagsImm { lhs, rhs: op.imm });
            self.def_C(dst, Value::nil());
            let kind = if op.swapped {
                int_range::flip(kind)
            } else {
                kind
            };
            return Some(CondFlags::Float(kind));
        }
        let mode = self.load_binary_fpr(ir, info, true);
        self.gp_regfile.invalidate(dst);
        // The operands popped past this instruction are read by the compare
        // from their registers and by no one after it: not stored home.
        let next_sp = self.next_sp();
        self.gp_regfile.free_above_sp(next_sp);
        self.flush_gp_keep_pin(ir);
        ir.float_cmp_flags(mode);
        self.def_C(dst, Value::nil());
        Some(CondFlags::Float(kind))
    }

    /// Can an Integer/Float comparison be lowered to an xmm compare at all?
    /// Converting a fixnum to f64 rounds once `|n| > 2**53`, and Ruby
    /// compares Integer with Float exactly (`2**53 + 1 > 2.0**53`). A
    /// variable fixnum operand gets a runtime range guard
    /// ([`Self::guard_float_cmp_exact`]); a fixnum *literal* outside the
    /// exact range would fail that guard on every execution, so the
    /// generators decline such a site to the ordinary method call instead.
    pub(crate) fn float_cmp_literals_exact(&self, info: FBinOpInfo) -> bool {
        [(info.lhs, info.lhs_class), (info.rhs, info.rhs_class)]
            .into_iter()
            .all(|(slot, class)| {
                class != FOpClass::Integer
                    || self
                        .is_fixnum_literal(slot)
                        .is_none_or(|n| (-F64_EXACT_INT..F64_EXACT_INT).contains(&n.get()))
            })
    }

    /// Deopt unless every variable fixnum operand of an Integer/Float
    /// comparison lies in `[-2**53, 2**53)`, where its f64 conversion is
    /// exact; the interpreter compares the rest exactly
    /// (`op::fixnum_cmp_float`). Literal operands were vetted by
    /// [`Self::float_cmp_literals_exact`].
    fn guard_float_cmp_exact(&mut self, ir: &mut AsmIr, info: FBinOpInfo) {
        for (slot, class) in [(info.lhs, info.lhs_class), (info.rhs, info.rhs_class)] {
            // An operand that is a fixnum or a Float (`FOpClass::Numeric`)
            // is whichever the state has proven it, if it has.
            let class = if class == FOpClass::Numeric {
                if self.is_fixnum(slot) {
                    FOpClass::Integer
                } else if self.class(slot) == Some(FLOAT_CLASS) {
                    FOpClass::Float
                } else {
                    FOpClass::Numeric
                }
            } else {
                class
            };
            if class == FOpClass::Numeric {
                // A boxed slot is checked by its load (`load_fpr_numeric`
                // with *exact*). One that already has its float shadow is
                // checked here, from the boxed value in its home.
                if matches!(self.mode(slot), LinkMode::Sf(_, SfGuarded::FixnumOrFloat)) {
                    self.load(ir, slot, GP::Rdi);
                    let deopt = ir.new_deopt(self);
                    ir.inline(move |r#gen, _, labels, _| {
                        let d = r#gen.deopt_label(
                            labels,
                            deopt,
                            crate::codegen::jitgen::deopt_log::DeoptCause::Static(
                                "fixnum beyond f64 precision",
                            ),
                        );
                        r#gen.guard_numeric_f64_exact(&d)
                    });
                }
                if info.lhs == info.rhs {
                    break;
                }
                continue;
            }
            if class != FOpClass::Integer || self.is_fixnum_literal(slot).is_some() {
                continue;
            }
            self.load_fixnum(ir, slot, GP::Rdi);
            let deopt = ir.new_deopt(self);
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(
                    labels,
                    deopt,
                    crate::codegen::jitgen::deopt_log::DeoptCause::Static(
                        "fixnum beyond f64 precision",
                    ),
                );
                r#gen.guard_fixnum_f64_exact(&d)
            });
            if info.lhs == info.rhs {
                break;
            }
        }
    }

    fn fetch_float_assume(
        &mut self,
        ir: &mut AsmIr,
        rhs: SlotId,
        class: FOpClass,
        exact: bool,
    ) -> FPReg {
        match class {
            FOpClass::Integer => self.load_fpr_fixnum(ir, rhs),
            FOpClass::Float => self.load_fpr(ir, rhs),
            FOpClass::Numeric => self.load_fpr_numeric(ir, rhs, exact),
        }
    }
}

/// Where an integer op's result goes (`plan_dst_reg`).
#[derive(Clone, Copy, PartialEq, Eq)]
enum DstPlan {
    /// In `lhs`'s register.
    InPlace,
    /// In a register `reserve` made room for.
    Fresh,
    /// In the loop pin's register: the result is the pinned local.
    Pin(GP),
}
