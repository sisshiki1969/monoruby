//!
//! Integer value ranges of `S(Fixnum)` slots (`doc/jit_int_range.md`).
//!
//! A small finite lattice the abstract state carries beside a slot's
//! `LinkMode`: how many low bits a non-negative fixnum can occupy, and
//! whether the value is known to sit below some other fixnum. It drops the
//! negative-index fix-up of `Array#[]` / `#[]=` and the overflow check of
//! fixnum `+` / `-` where it proves them dead.
//!

use super::*;

/// The largest fixnum.
const FIXNUM_MAX: i64 = (1 << 62) - 1;

///
/// What is known about the value of a fixnum slot.
///
/// `bits` is `0` when nothing is known about the sign; `1..=62` means the
/// value is in `[0, 2^bits)`. A non-negative fixnum is always below `2^62`,
/// so `62` ([`IntRange::NONNEG`]) is "non-negative, no upper bound".
///
/// `below` means the value is smaller than some fixnum, so `value + 1` is
/// a fixnum too. It is what a loop test `i < n` leaves on `i`; a bound of
/// 61 bits or less implies it.
///
/// The lattice is finite (`bits` only grows at a join, `below` only goes
/// false), so the back-edge fixpoint needs no widening; the transfer
/// functions keep it that way by sending every operation that can grow a
/// value (`+`, `*`, `<<`) straight to [`IntRange::NONNEG`].
///
#[derive(Clone, Copy, Default, PartialEq, Eq, Hash)]
pub(crate) struct IntRange {
    bits: u8,
    below: bool,
}

impl std::fmt::Debug for IntRange {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match (self.bits, self.below) {
            (0, false) => write!(f, "?"),
            (0, true) => write!(f, "<fix"),
            (b, _) => write!(f, "[0,2^{b})"),
        }
    }
}

impl IntRange {
    pub(crate) const UNKNOWN: Self = Self {
        bits: 0,
        below: false,
    };
    pub(crate) const NONNEG: Self = Self {
        bits: 62,
        below: false,
    };

    /// `[0, 2^bits)` (`bits` clamped to `1..=62`).
    pub(crate) fn bits(bits: u32) -> Self {
        let bits = bits.clamp(1, 62) as u8;
        Self {
            bits,
            below: bits <= 61,
        }
    }

    /// The range of the single value `v`.
    pub(crate) fn of_const(v: i64) -> Self {
        if v >= 0 {
            let mut r = Self::bits(64 - (v as u64).leading_zeros());
            r.below = v < FIXNUM_MAX;
            r
        } else {
            Self {
                bits: 0,
                below: true,
            }
        }
    }

    /// `[0, n]` for a non-negative `n`.
    fn up_to(n: i64) -> Self {
        Self::of_const(n.max(0))
    }

    pub(crate) fn is_unknown(self) -> bool {
        self == Self::UNKNOWN
    }

    pub(crate) fn is_nonneg(self) -> bool {
        self.bits != 0
    }

    /// `value + 1` cannot overflow.
    pub(crate) fn is_below_max(self) -> bool {
        self.below || (self.bits != 0 && self.bits <= 61)
    }

    /// The least range holding both (the merge of two paths).
    pub(crate) fn join(self, other: Self) -> Self {
        Self {
            bits: if self.bits == 0 || other.bits == 0 {
                0
            } else {
                self.bits.max(other.bits)
            },
            below: self.is_below_max() && other.is_below_max(),
        }
    }

    /// Only the sign: [`IntRange::NONNEG`] or [`IntRange::UNKNOWN`].
    pub(crate) fn coarse(self) -> Self {
        if self.is_nonneg() {
            Self::NONNEG
        } else {
            Self::UNKNOWN
        }
    }

    /// Both hold (a branch's proof added to what was known).
    fn meet(self, other: Self) -> Self {
        Self {
            bits: match (self.bits, other.bits) {
                (0, b) | (b, 0) => b,
                (a, b) => a.min(b),
            },
            below: self.below || other.below,
        }
    }

    // ---- transfer functions. `None` operands are of unknown range.

    /// `lhs + rhs`, given that it did not overflow.
    pub(crate) fn add(lhs: Self, rhs: Self) -> Self {
        if lhs.is_nonneg() && rhs.is_nonneg() {
            Self::NONNEG
        } else {
            Self::UNKNOWN
        }
    }

    /// `lhs + k`, given that it did not overflow.
    pub(crate) fn add_imm(lhs: Self, k: i64) -> Self {
        if lhs.is_nonneg() && k >= 0 {
            Self::NONNEG
        } else {
            Self::UNKNOWN
        }
    }

    /// `lhs * rhs`, given that it did not overflow.
    pub(crate) fn mul(lhs: Self, rhs: Self) -> Self {
        Self::add(lhs, rhs)
    }

    /// `lhs / rhs` (floored), given that it did not raise.
    pub(crate) fn div(lhs: Self, rhs: Self) -> Self {
        if lhs.is_nonneg() && rhs.is_nonneg() {
            Self {
                below: false,
                ..lhs
            }
            .normalize()
        } else {
            Self::UNKNOWN
        }
    }

    /// `lhs % rhs`: Ruby's remainder takes the divisor's sign, so a
    /// non-negative divisor bounds it whatever the dividend.
    pub(crate) fn rem(_lhs: Self, rhs: Self) -> Self {
        if rhs.is_nonneg() {
            Self {
                below: false,
                ..rhs
            }
            .normalize()
        } else {
            Self::UNKNOWN
        }
    }

    /// `lhs % c` for a constant `c > 0`: `[0, c)`.
    pub(crate) fn rem_imm(c: i64) -> Self {
        if c > 0 {
            Self::up_to(c - 1)
        } else {
            Self::UNKNOWN
        }
    }

    /// `lhs & rhs`: a non-negative mask bounds the result.
    pub(crate) fn bit_and(lhs: Self, rhs: Self) -> Self {
        match (lhs.bits, rhs.bits) {
            (0, 0) => Self::UNKNOWN,
            (0, b) | (b, 0) => Self::bits(b as u32),
            (a, b) => Self::bits(a.min(b) as u32),
        }
    }

    /// `lhs | rhs`, `lhs ^ rhs`.
    pub(crate) fn bit_or(lhs: Self, rhs: Self) -> Self {
        match (lhs.bits, rhs.bits) {
            (0, _) | (_, 0) => Self::UNKNOWN,
            (a, b) => Self::bits(a.max(b) as u32),
        }
    }

    /// `lhs >> k` for a constant `k >= 0`.
    pub(crate) fn shr_imm(lhs: Self, k: u32) -> Self {
        match lhs.bits {
            0 => Self::UNKNOWN,
            b => Self::bits((b as u32).saturating_sub(k)),
        }
    }

    /// `lhs << k`, given that it did not overflow.
    pub(crate) fn shl(lhs: Self) -> Self {
        if lhs.is_nonneg() {
            Self::NONNEG
        } else {
            Self::UNKNOWN
        }
    }

    fn normalize(self) -> Self {
        if self.bits == 0 {
            self
        } else {
            Self::bits(self.bits as u32)
        }
    }

    // ---- overflow proofs.

    /// `lhs + rhs` (or `lhs - rhs` when `sub`) cannot overflow.
    pub(crate) fn binop_cannot_overflow(lhs: Self, rhs: Self, sub: bool) -> bool {
        if lhs.is_nonneg() && rhs.is_nonneg() {
            // Below 2^61 each: the sum is below 2^62. Non-negative
            // operands: the difference is above -2^62.
            sub || (lhs.bits <= 61 && rhs.bits <= 61)
        } else {
            false
        }
    }

    /// `lhs + k` cannot overflow (`k` is the untagged constant; `lhs - k`
    /// is `lhs + (-k)`).
    pub(crate) fn add_imm_cannot_overflow(lhs: Self, k: i64) -> bool {
        match k {
            0 => true,
            1 => lhs.is_below_max(),
            k if k > 0 => lhs.bits != 0 && lhs.bits <= 61 && k < (1 << 61),
            // Subtracting from a non-negative value stays above -2^62.
            k => lhs.is_nonneg() && k > -(1 << 61),
        }
    }

    // ---- narrowing at a branch.

    ///
    /// What `x <kind> y` being true proves about `x`, where `y` is the
    /// constant `yc` or a value of range `yr`.
    ///
    pub(crate) fn narrow(self, kind: CmpKind, yr: Self, yc: Option<i64>) -> Self {
        let proven = match (kind, yc) {
            (CmpKind::Lt, Some(c)) => {
                let mut r = if self.is_nonneg() && c >= 1 {
                    Self::up_to(c - 1)
                } else {
                    Self::UNKNOWN
                };
                r.below = true;
                r
            }
            (CmpKind::Le, Some(c)) => {
                let mut r = if self.is_nonneg() && c >= 0 {
                    Self::up_to(c)
                } else {
                    Self::UNKNOWN
                };
                r.below = c < FIXNUM_MAX;
                r
            }
            (CmpKind::Ge, Some(c)) if c >= 0 => Self::NONNEG,
            (CmpKind::Gt, Some(c)) if c >= -1 => Self::NONNEG,
            (CmpKind::Eq, Some(c)) => Self::of_const(c),
            (CmpKind::Lt, None) => Self {
                bits: if self.is_nonneg() { yr.bits } else { 0 },
                below: true,
            },
            (CmpKind::Le, None) => Self {
                bits: if self.is_nonneg() { yr.bits } else { 0 },
                below: yr.is_below_max(),
            },
            (CmpKind::Ge | CmpKind::Gt, None) if yr.is_nonneg() => Self::NONNEG,
            (CmpKind::Eq, None) => yr,
            _ => Self::UNKNOWN,
        };
        self.meet(proven)
    }
}

///
/// The operands of an integer compare that a branch on its flags reads,
/// captured when the compare was emitted (`gen_cmp_integer_flags`): the
/// compare's result temporary may reuse an operand's slot, so by the
/// branch the operand's constant or range may be gone from the state.
///
#[derive(Clone, Copy, Debug)]
pub(crate) struct CmpOperands {
    pub(super) kind: CmpKind,
    /// The operand slot and the local it is a live copy of, if any.
    pub(super) lhs: (SlotId, Option<SlotId>),
    pub(super) rhs: (SlotId, Option<SlotId>),
    pub(super) lhs_range: IntRange,
    pub(super) rhs_range: IntRange,
    pub(super) lhs_const: Option<i64>,
    pub(super) rhs_const: Option<i64>,
}

/// The test that holds where `kind` does not.
fn negate(kind: CmpKind) -> CmpKind {
    match kind {
        CmpKind::Eq => CmpKind::Ne,
        CmpKind::Ne => CmpKind::Eq,
        CmpKind::Lt => CmpKind::Ge,
        CmpKind::Ge => CmpKind::Lt,
        CmpKind::Le => CmpKind::Gt,
        CmpKind::Gt => CmpKind::Le,
        CmpKind::TEq => CmpKind::TEq,
    }
}

/// The same test with the operands swapped.
pub(super) fn flip(kind: CmpKind) -> CmpKind {
    match kind {
        CmpKind::Lt => CmpKind::Gt,
        CmpKind::Gt => CmpKind::Lt,
        CmpKind::Le => CmpKind::Ge,
        CmpKind::Ge => CmpKind::Le,
        k => k,
    }
}

impl SlotState {
    /// The range of a fixnum slot ([`IntRange::UNKNOWN`] for anything that
    /// is not a fixnum constant or `S(Fixnum)`).
    pub(crate) fn int_range(&self, slot: SlotId) -> IntRange {
        match self.mode(slot) {
            LinkMode::C(v) => match v.try_fixnum() {
                Some(i) => IntRange::of_const(i),
                None => IntRange::UNKNOWN,
            },
            LinkMode::S(Guarded::Fixnum) => self.slot_range(slot),
            _ => IntRange::UNKNOWN,
        }
    }

    /// Record the range of `S(Fixnum)` *slot* (anything else keeps none).
    pub(crate) fn set_int_range(&mut self, slot: SlotId, range: IntRange) {
        if self.mode(slot) == LinkMode::S(Guarded::Fixnum) {
            self.set_slot_range(slot, range);
        }
    }

    /// The operands of the integer compare `lhs <kind> rhs` for the branch
    /// that will read its flags.
    pub(crate) fn cmp_operands(&self, kind: CmpKind, lhs: SlotId, rhs: SlotId) -> CmpOperands {
        let konst = |s: SlotId| match self.mode(s) {
            LinkMode::C(v) => v.try_fixnum(),
            _ => None,
        };
        CmpOperands {
            kind,
            lhs: (lhs, self.copy_source(lhs)),
            rhs: (rhs, self.copy_source(rhs)),
            lhs_range: self.int_range(lhs),
            rhs_range: self.int_range(rhs),
            lhs_const: konst(lhs),
            rhs_const: konst(rhs),
        }
    }

    ///
    /// Apply what the branch on `ops` proves on one side (`truth`: the side
    /// where the compare held) to the operands and the locals they copy.
    ///
    pub(crate) fn narrow_int_cmp(&mut self, ops: &CmpOperands, truth: bool) {
        if ops.kind == CmpKind::TEq {
            return;
        }
        let kind = if truth { ops.kind } else { negate(ops.kind) };
        let targets = |(s, src): (SlotId, Option<SlotId>)| [Some(s), src].into_iter().flatten();
        for x in targets(ops.lhs) {
            let r = self.int_range(x).narrow(kind, ops.rhs_range, ops.rhs_const);
            self.set_int_range(x, r);
        }
        for y in targets(ops.rhs) {
            let r = self
                .int_range(y)
                .narrow(flip(kind), ops.lhs_range, ops.lhs_const);
            self.set_int_range(y, r);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lattice() {
        let n = IntRange::NONNEG;
        let b8 = IntRange::bits(8);
        assert_eq!(IntRange::of_const(0), IntRange::bits(1));
        assert_eq!(IntRange::of_const(255), b8);
        assert_eq!(b8.join(IntRange::bits(3)), b8);
        assert_eq!(b8.join(IntRange::UNKNOWN), IntRange::UNKNOWN);
        assert!(!n.is_below_max());
        assert!(b8.is_below_max());
        assert!(IntRange::of_const(-5).is_below_max());
        assert!(!IntRange::of_const(-5).is_nonneg());
        assert_eq!(
            IntRange::bit_and(IntRange::UNKNOWN, IntRange::of_const(0x7ff)),
            IntRange::bits(11)
        );
        assert_eq!(IntRange::rem_imm(10), IntRange::bits(4));
        assert_eq!(IntRange::shr_imm(n, 4), IntRange::bits(58));
        assert!(IntRange::binop_cannot_overflow(b8, b8, false));
        assert!(!IntRange::binop_cannot_overflow(n, b8, false));
        assert!(IntRange::binop_cannot_overflow(n, n, true));
        assert!(!IntRange::binop_cannot_overflow(
            IntRange::UNKNOWN,
            b8,
            true
        ));
        assert!(IntRange::add_imm_cannot_overflow(n, -100));
        assert!(!IntRange::add_imm_cannot_overflow(n, 1));
        assert!(!IntRange::add_imm_cannot_overflow(IntRange::UNKNOWN, -1));
    }

    #[test]
    fn narrowing() {
        let u = IntRange::UNKNOWN;
        let n = IntRange::NONNEG;
        // `k >= 0`
        assert_eq!(u.narrow(CmpKind::Ge, u, Some(0)), n);
        assert_eq!(u.narrow(CmpKind::Gt, u, Some(-1)), n);
        assert_eq!(u.narrow(CmpKind::Ge, u, Some(-1)), u);
        // `i < n` on a non-negative `i`: `i + 1` is safe.
        assert!(n.narrow(CmpKind::Lt, u, None).is_below_max());
        assert!(u.narrow(CmpKind::Lt, u, None).is_below_max());
        assert!(!u.narrow(CmpKind::Lt, u, None).is_nonneg());
        // `i < 100`
        assert_eq!(n.narrow(CmpKind::Lt, u, Some(100)), IntRange::bits(7));
        // `i < y` with `y` in `[0, 2^5)`
        assert_eq!(
            n.narrow(CmpKind::Lt, IntRange::bits(5), None),
            IntRange::bits(5)
        );
        // `x >= y` with `y` non-negative
        assert_eq!(u.narrow(CmpKind::Ge, IntRange::bits(3), None), n);
        assert_eq!(u.narrow(CmpKind::Eq, u, Some(7)), IntRange::bits(3));
        assert_eq!(n.narrow(CmpKind::Ne, u, Some(7)), n);
    }
}
