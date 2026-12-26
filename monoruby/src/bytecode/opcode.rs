//!
//! The bytecode opcode numbers, in one place.
//!
//! An instruction is one 16-byte `Bytecode`; its opcode is the top byte of
//! the first word (`BytecodePtr::opcode`). The encoder
//! (`bytecodegen/encode.rs`), the TraceIR decoder (`jitgen/trace_ir.rs`),
//! the VM dispatch table (`Codegen::construct_vm`) and the few runtime
//! paths that look at a suspended pc all name opcodes through [`Opcode`].
//!
//! The numbering carries structure that the decoder and the VM rely on, so
//! the values are fixed, not assigned:
//!
//! - Opcodes below 64 (`op & 0xc0 == 0`) put a 16-bit slot and a 32-bit
//!   operand in the first word (`enc_wl`); the rest put up to three 16-bit
//!   slots there (`enc_www`).
//! - Families are contiguous runs indexed by an operator kind:
//!   `OptCondBr + BrKind`, `Pos + UnOpK`, `Eq + CmpKind`,
//!   `OptEq + CmpKind`, `Add + BinOpK`, `RangeIncl + exclude_end`.
//! - Send-family instructions (`SendSimple ..= Yield`) are followed by an
//!   `InlineCache` instruction ([`Opcode::has_inline_cache`]).
//!

macro_rules! opcodes {
    ($($(#[$m:meta])* $name:ident = $val:literal,)*) => {
        #[derive(Clone, Copy, Debug, PartialEq, Eq)]
        #[repr(u8)]
        pub(crate) enum Opcode {
            $($(#[$m])* $name = $val,)*
        }

        const OPCODE_TABLE: [Option<Opcode>; 256] = {
            let mut t = [None; 256];
            $(
                assert!(t[$val].is_none(), "duplicate opcode number");
                t[$val] = Some(Opcode::$name);
            )*
            t
        };
    };
}

opcodes! {
    SingletonMethodDef = 1,
    MethodDef = 2,
    Br = 3,
    /// `CondBr + BrKind`.
    CondBr = 4,
    CondNotBr = 5,
    FrozenLiteral = 6,
    Literal = 7,
    StringFreeze = 8,
    /// `Coverage`: add one to the counter whose address is the second
    /// word (`crate::coverage`).
    Cover = 9,
    LoadConst = 10,
    StoreConst = 11,
    /// Optimizable conditional branch (fused with a preceding compare):
    /// `OptCondBr + BrKind`.
    OptCondBr = 12,
    OptCondNotBr = 13,
    LoopStart = 14,
    LoopEnd = 15,
    LoadIvar = 16,
    StoreIvar = 17,
    /// `LoadConst` that only checks the constant is defined.
    CheckConst = 18,
    CheckKwRest = 19,
    CheckLocal = 20,
    BlockArgProxy = 21,
    SingletonClassDef = 22,
    BlockArg = 23,
    CheckCvar = 24,
    LoadGvar = 25,
    StoreGvar = 26,
    LoadCvar = 27,
    AliasGvar = 28,
    StoreCvar = 29,
    /// Method call whose call site passes no block, splat or keywords.
    SendSimple = 30,
    Send = 31,
    SuperSimple = 32,
    Super = 33,
    YieldSimple = 34,
    Yield = 35,
    OptCase = 36,
    NilBr = 37,
    Lambda = 38,
    Array = 39,
    ArrayTEq = 40,
    ArrayConcat = 41,
    HashInsert = 42,
    ArrayAny = 43,
    /// `ArrayTEq` of a `rescue` clause.
    RescueArrayTEq = 44,
    /// The truth of a `&block` parameter, without making a Proc
    /// (`if blk`): the parameter's value once assigned, else whether the
    /// frame was given a block. Operands as `BlockArg`.
    BlockParamTruth = 45,
    /// `blk.call(..)` on a `&block` parameter of the enclosing method:
    /// whether the call is a `yield` (the parameter is unassigned, the
    /// block is a literal or `&:sym`, `Proc#call` is the builtin).
    /// Operands as `BlockArg`.
    BlockParamYields = 46,
    /// The receiver of that call when it is not a `yield`, as `BlockArg`
    /// answers it; a placeholder (`true`) when it is.
    BlockParamRecv = 47,
    /// After the arguments of that call, when it is a `yield` and an
    /// argument may have run code: `nil` while `Proc#call` is still the
    /// builtin, else the Proc of the block the method was given, whose
    /// `call` is the program's. Operands as `BlockArg`.
    BlockParamRecheck = 48,

    DefinedYield = 64,
    DefinedConst = 65,
    DefinedMethod = 66,
    DefinedGvar = 67,
    DefinedIvar = 68,
    DefinedSuper = 69,
    ClassDef = 70,
    ModuleDef = 71,
    Ret = 80,
    MethodRet = 81,
    BlockBreak = 82,
    Raise = 83,
    Retry = 84,
    EnsureEnd = 85,
    ConcatRegexp = 86,
    Redo = 87,
    DefinedCvar = 88,
    CheckExit = 89,

    /// `Pos + UnOpK`.
    Pos = 121,
    Neg = 122,
    BitNot = 123,
    Not = 124,

    /// The cache word pair that follows a send-family instruction.
    InlineCache = 130,
    Index = 132,
    IndexAssign = 133,

    /// `Eq + CmpKind`.
    Eq = 140,
    Ne = 141,
    Lt = 142,
    Le = 143,
    Gt = 144,
    Ge = 145,
    TEq = 146,

    LoadDynVar = 148,
    StoreDynVar = 149,

    /// Optimizable compare: `OptEq + CmpKind`.
    OptEq = 150,
    OptNe = 151,
    OptLt = 152,
    OptLe = 153,
    OptGt = 154,
    OptGe = 155,
    /// The `===` of a `case`/`when` (funcall semantics).
    OptTEq = 156,
    /// The `===` of a `rescue` clause.
    RescueTEq = 157,
    /// `===` dispatched through a method, never folded.
    TEqDispatch = 158,

    /// `Add + BinOpK`.
    Add = 160,
    Sub = 161,
    Mul = 162,
    Div = 163,
    BitOr = 164,
    BitAnd = 165,
    BitXor = 166,
    Rem = 167,
    Pow = 168,
    Shl = 169,
    Shr = 170,

    InitMethod = 172,
    ExpandArray = 173,
    UndefMethod = 174,
    AliasMethod = 175,
    Hash = 176,
    ToA = 177,
    Mov = 178,
    /// `RangeIncl + exclude_end`.
    RangeIncl = 179,
    RangeExcl = 180,
    ConcatStr = 181,
    BlockCode = 182,
}

impl Opcode {
    /// The opcode with number *op*, if there is one.
    #[inline]
    pub(crate) const fn from_u8(op: u8) -> Option<Self> {
        OPCODE_TABLE[op as usize]
    }

    #[inline]
    pub(crate) const fn u8(self) -> u8 {
        self as u8
    }

    #[inline]
    pub(crate) const fn u16(self) -> u16 {
        self as u16
    }

    #[inline]
    pub(crate) const fn index(self) -> usize {
        self as usize
    }

    /// Method call or `super` (with or without the simple-site fast path).
    pub(crate) const fn is_send(self) -> bool {
        matches!(
            self,
            Self::SendSimple | Self::Send | Self::SuperSimple | Self::Super
        )
    }

    /// `super` (with or without the simple-site fast path).
    pub(crate) const fn is_super(self) -> bool {
        matches!(self, Self::SuperSimple | Self::Super)
    }

    /// A send-family instruction, which is followed by an `InlineCache`.
    pub(crate) const fn has_inline_cache(self) -> bool {
        self.is_send() || matches!(self, Self::YieldSimple | Self::Yield)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::CmpKind;
    use crate::bytecodegen::inst::BrKind;
    use crate::bytecodegen::{BinOpK, UnOpK};

    #[test]
    fn families_follow_their_kind_enums() {
        for (k, op) in [
            (BrKind::BrIf, Opcode::CondBr),
            (BrKind::BrIfNot, Opcode::CondNotBr),
        ] {
            assert_eq!(Opcode::CondBr.u8() + k as u8, op.u8());
            assert_eq!(
                Opcode::OptCondBr.u8() + k as u8,
                op.u8() + (Opcode::OptCondBr.u8() - Opcode::CondBr.u8())
            );
        }
        for (k, op) in [
            (UnOpK::Pos, Opcode::Pos),
            (UnOpK::Neg, Opcode::Neg),
            (UnOpK::BitNot, Opcode::BitNot),
            (UnOpK::Not, Opcode::Not),
        ] {
            assert_eq!(Opcode::Pos.u8() + k as u8, op.u8());
        }
        for (k, op, opt) in [
            (CmpKind::Eq, Opcode::Eq, Opcode::OptEq),
            (CmpKind::Ne, Opcode::Ne, Opcode::OptNe),
            (CmpKind::Lt, Opcode::Lt, Opcode::OptLt),
            (CmpKind::Le, Opcode::Le, Opcode::OptLe),
            (CmpKind::Gt, Opcode::Gt, Opcode::OptGt),
            (CmpKind::Ge, Opcode::Ge, Opcode::OptGe),
            (CmpKind::TEq, Opcode::TEq, Opcode::OptTEq),
        ] {
            assert_eq!(Opcode::Eq.u8() + k as u8, op.u8());
            assert_eq!(Opcode::OptEq.u8() + k as u8, opt.u8());
        }
        for (k, op) in [
            (BinOpK::Add, Opcode::Add),
            (BinOpK::Sub, Opcode::Sub),
            (BinOpK::Mul, Opcode::Mul),
            (BinOpK::Div, Opcode::Div),
            (BinOpK::BitOr, Opcode::BitOr),
            (BinOpK::BitAnd, Opcode::BitAnd),
            (BinOpK::BitXor, Opcode::BitXor),
            (BinOpK::Rem, Opcode::Rem),
            (BinOpK::Exp, Opcode::Pow),
            (BinOpK::Shl, Opcode::Shl),
            (BinOpK::Shr, Opcode::Shr),
        ] {
            assert_eq!(Opcode::Add.u8() + k as u8, op.u8());
        }
        assert_eq!(Opcode::RangeIncl.u8() + 1, Opcode::RangeExcl.u8());
    }

    #[test]
    fn table_round_trips() {
        for n in 0..=255u8 {
            if let Some(op) = Opcode::from_u8(n) {
                assert_eq!(op.u8(), n);
            }
        }
        assert_eq!(Opcode::from_u8(0), None);
        assert_eq!(Opcode::from_u8(171), None);
    }
}
