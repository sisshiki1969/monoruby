//!
//! The `[]` / `[]=` **emission primitives** — the Array fast paths the
//! `Array#[]` / `Array#[]=` inline generators drive, kept here beside the
//! numeric ones (`state/binop.rs`) so the register-file and guard internals
//! they touch stay private to `state`.
//!
//! Both arches lower the same `AsmInst::ArrayIndex` / `ArrayIndexAssign`, so
//! there is one copy of each primitive; the per-arch asm lives in
//! `Codegen::gen_array_index` / `array_index_assign`.
//!

use super::*;
use crate::codegen::jitgen::asmir::ArrayIndexKind;

impl AbstractFrame {
    /// The pool register caching *slot*'s current value, for a lowering
    /// that can read its operand from any register.
    fn resident_for_read(&mut self, slot: SlotId) -> Option<GP> {
        if !matches!(self.mode(slot), LinkMode::S(_) | LinkMode::Sf(_, _)) {
            return None;
        }
        let r = self.gp_regfile.reg_of(slot)?;
        self.use_as_value(slot);
        Some(r)
    }

    /// A runtime index whose range proves it non-negative skips the
    /// negative-index normalization (`doc/jit_int_range.md`). Read before
    /// `load_fixnum`, whose guard resets an unproven slot's range.
    fn fixnum_index_kind(&self, idx: SlotId) -> ArrayIndexKind {
        if self.int_range(idx).is_nonneg() {
            ArrayIndexKind::NonNegFixnum
        } else {
            ArrayIndexKind::Fixnum
        }
    }

pub(crate) fn array_integer_index(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        dst: SlotId,
        base: SlotId,
        idx: SlotId,
    ) {
        // An operand already in a pool register is read from there, not
        // moved into rdi / rsi first.
        let base_reg = match self
            .is_array_ty(store, base)
            .then(|| self.resident_for_read(base))
            .flatten()
        {
            Some(r) => r,
            None => {
                self.load_array_ty(ir, store, base, GP::Rdi);
                GP::Rdi
            }
        };
        let (kind, idx_reg) = if let Some(idx) = self.is_u16(idx) {
            (ArrayIndexKind::U16(idx), GP::Rsi)
        } else {
            let kind = self.fixnum_index_kind(idx);
            let r = match self.resident_for_read(idx) {
                Some(r) => {
                    self.guard_fixnum(ir, idx, r);
                    r
                }
                None => {
                    self.load_fixnum(ir, idx, GP::Rsi);
                    GP::Rsi
                }
            };
            (kind, r)
        };
        // The element goes straight into a pool register, bound as `dst`'s
        // (dirty) resident: an integer op in the same block consumes it
        // without the store and reload through `dst`'s home, and a dead
        // temporary is never stored at all. The lowering touches no pool
        // register, so the other residents survive; `alloc_gp_for` comes
        // after the operand loads, which may read residents (a victim it
        // spills keeps its value in the register until the store).
        let gp = self.alloc_gp_for(ir, dst, Guarded::Value);
        ir.push(AsmInst::ArrayIndex {
            kind,
            dst: gp,
            base: base_reg,
            idx: idx_reg,
        });
        self.bind_gp_resident(gp, dst);
    }

    ///
    /// Aray index assign operation.
    ///
    /// ### in
    /// - rsi: index Fixnum
    /// - rdx: result Value
    ///
    /// ### destroy
    /// - caller save registers except fpr's
    ///
pub(crate) fn array_integer_index_assign(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        src: SlotId,
        base: SlotId,
        idx: SlotId,
        // The site is a method call, not the index-assign instruction: a
        // frozen receiver deopts instead of reaching the slow path, whose
        // order of checks is the instruction's.
        frozen_deopt: bool,
    ) {
        // A provably-immediate stored value needs no GC write barrier (the
        // barrier itself would skip on its tag test).
        let wb = !self.is_guarded_immediate(src);
        self.load_array_ty(ir, store, base, GP::Rdi);
        if frozen_deopt {
            let deopt = ir.new_deopt(self);
            ir.guard_frozen(deopt);
        }
        if let Some(idx) = self.is_u16(idx) {
            self.load(ir, src, GP::Rdx);
            let using_fpr = self.get_using_fpr(ir);
            // The slow path (`set_index`) only raises: no Ruby code runs
            // before the exit, so a frameless body may take it.
            let error = ir.new_error_pure(self);
            ir.push(AsmInst::ArrayIndexAssign {
                kind: ArrayIndexKind::U16(idx),
                using_fpr,
                error,
                wb,
            });
        } else {
            let kind = self.fixnum_index_kind(idx);
            self.load_fixnum(ir, idx, GP::Rsi);
            self.load(ir, src, GP::Rdx);
            let using_fpr = self.get_using_fpr(ir);
            // The slow path (`set_index`) only raises: no Ruby code runs
            // before the exit, so a frameless body may take it.
            let error = ir.new_error_pure(self);
            ir.push(AsmInst::ArrayIndexAssign {
                kind,
                using_fpr,
                error,
                wb,
            });
        }
    }
}
