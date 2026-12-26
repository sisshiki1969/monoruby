use super::*;
use crate::ast::CmpKind;

///
/// The non-local exit a `CheckExit` instruction validates ahead of its
/// replayed `ensure` bodies (issue #1801).
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum NonlocalExitKind {
    /// A `return` compiled to `MethodRet` (inside a block).
    MethodRet = 0,
    /// A `break` out of a block (`BlockBreak`).
    BlockBreak = 1,
}

impl NonlocalExitKind {
    pub fn from(i: u16) -> Self {
        match i {
            0 => Self::MethodRet,
            1 => Self::BlockBreak,
            _ => unreachable!(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum BrKind {
    BrIf = 0,
    BrIfNot = 1,
}

impl BrKind {
    pub fn from(i: u8) -> Self {
        match i {
            0 => Self::BrIf,
            1 => Self::BrIfNot,
            _ => unreachable!(),
        }
    }

    #[cfg(feature = "dump-traceir")]
    pub(crate) fn to_s(self) -> &'static str {
        match self {
            Self::BrIf => "",
            Self::BrIfNot => "not",
        }
    }
}

pub(crate) struct BytecodeIr(Vec<(BytecodeInst, Loc)>);

impl BytecodeIr {
    pub(super) fn new(ir: Vec<(BytecodeInst, Loc)>) -> Self {
        Self(ir)
    }

    pub(crate) fn is_loop_start(&self, index: usize) -> bool {
        matches!(self.0[index].0, BytecodeInst::LoopStart)
    }

    pub(crate) fn is_loop_end(&self, index: usize) -> bool {
        matches!(self.0[index].0, BytecodeInst::LoopEnd)
    }

    pub(crate) fn is_terminal(&self, index: usize) -> bool {
        self.0[index].0.is_terminal()
    }
}

///
/// bytecode Ir.
///
#[derive(Debug, Clone)]
pub(super) enum BytecodeInst {
    /// Immediate, or a frozen heap object
    FrozenLiteral(BcReg, Value),
    /// Heap object (not frozen)
    Literal(BcReg, Value),
    /// `"lit".freeze` (CRuby's `opt_str_freeze`): the interned frozen
    /// literal while `String#freeze` is the builtin, otherwise a chilled
    /// copy of the literal handed to the redefined `freeze`.
    StringFreeze(BcReg, Value),
    Array(BcReg, Box<CallSite>),
    /// Concatenate the Array in `src` onto the Array in `dst` (used for the
    /// 2nd and later chunks of a chunked Array literal).
    ArrayConcat {
        dst: BcReg,
        src: BcReg,
    },
    Hash {
        ret: BcReg,
        args: BcReg,
        len: u16,
    },
    /// Insert `len` key/value pairs starting at `args` into the Hash in
    /// `hash` (used for the 2nd and later chunks of a chunked Hash literal).
    HashInsert {
        hash: BcReg,
        args: BcReg,
        len: u16,
    },
    Range {
        ret: BcReg,
        start: BcReg,
        end: BcReg,
        exclude_end: bool,
    },
    Lambda {
        dst: BcReg,
        func_id: FuncId,
    },
    Index(BcReg, BcReg, BcReg), // ret, base, index
    StoreIndex {
        base: BcReg,
        index: BcReg,
        src: BcReg,
    },
    LoadConst {
        dst: BcReg,
        base: Option<BcReg>,
        toplevel: bool,
        prefix: Vec<IdentId>,
        name: IdentId,
    },
    CheckConst {
        dst: BcReg,
        base: Option<BcReg>,
        toplevel: bool,
        prefix: Vec<IdentId>,
        name: IdentId,
    },
    StoreConst {
        src: BcReg,
        toplevel: bool,
        base: Option<BcReg>,
        prefix: Vec<IdentId>,
        name: IdentId,
    },
    LoadGvar {
        dst: BcReg,
        name: IdentId,
    },
    StoreGvar {
        val: BcReg,
        name: IdentId,
    },
    LoadCvar {
        dst: BcReg,
        name: IdentId,
    },
    CheckCvar {
        dst: BcReg,
        name: IdentId,
    },
    StoreCvar {
        val: BcReg,
        name: IdentId,
    },
    /// `dst`, the frame depth of the parameter's frame, and its local slot
    /// in that frame (`SlotId(0)`: an anonymous `&` / `...`, no slot).
    BlockArgProxy(BcReg, usize, SlotId),
    BlockArg(BcReg, usize, SlotId),
    /// The truth of the `&block` parameter (dst, outer, slot), read
    /// without materializing a Proc. See `doc/block_param.md`.
    BlockParamTruth(BcReg, usize, SlotId),
    /// Whether `blk.call` on the `&block` parameter is a `yield`.
    BlockParamYields(BcReg, usize, SlotId),
    /// The receiver of `blk.call` when it is not a `yield`.
    BlockParamRecv(BcReg, usize, SlotId),
    /// After the arguments of a `blk.call` that is a `yield`: `nil`, or
    /// the block's Proc when one of them redefined `Proc#call`.
    BlockParamRecheck(BcReg, usize, SlotId),
    LoadDynVar {
        /// return register of the current frame.
        dst: BcReg,
        /// source register of the outer frame.
        src: BcReg,
        /// outer frame count.
        outer: usize,
    },
    StoreDynVar {
        /// destination register of the outer frame.
        dst: BcReg,
        /// outer frame count.
        outer: usize,
        /// source register of the current frame.
        src: BcReg,
    },
    LoadIvar(BcReg, IdentId),  // ret, id  - %ret = @id
    StoreIvar(BcReg, IdentId), // src, id  - @id = %src
    UnOp {
        kind: UnOpK,
        dst: BcReg,
        recv: BcReg,
    },
    BinOp(BinOpK, Option<BcReg>, (BcReg, BcReg)), // kind, ret, (lhs, rhs)
    ///
    /// Check equality of `lhs` and `rhs`.( `lhs` === `rhs`)
    ///
    /// If `lhs` is Array, check equiality of `rhs` and each element of `lhs`,
    /// and return true in `lhs` if any of them is equal.
    ///
    ArrayTEq {
        lhs: BcReg,
        rhs: BcReg,
        /// Splatted `rescue *list` clause: each element must be a
        /// Class or Module (TypeError otherwise) and `===` dispatches
        /// with funcall semantics. Encoded as `RescueArrayTEq` instead of
        /// `ArrayTEq`.
        rescue_clause: bool,
    },
    /// `rescue` clause match: `lhs = lhs === rhs` where `lhs` (the
    /// clause) must be a Class or Module (TypeError otherwise) and
    /// `===` is dispatched with funcall semantics.
    RescueTEq {
        lhs: BcReg,
        rhs: BcReg,
    },
    /// `lhs = lhs === rhs` for a `when` value of a `case` whose `when`
    /// values are all literals: CRuby's `opt_case_dispatch`, which
    /// compares a key of a literal's class by value and calls no `===`
    /// (`op::cmp_teq_dispatch_values`). Like the optimizable `Cmp`, only
    /// the following `CondBr` reads the result.
    CaseTEq {
        lhs: BcReg,
        rhs: BcReg,
    },
    /// Subject-less `case`/`when *arr` match: set `reg` to `true` if any
    /// element of the array in `reg` is truthy, `false` otherwise.
    ArrayAny {
        reg: BcReg,
    },
    Cmp(CmpKind, Option<BcReg>, (BcReg, BcReg), bool), // kind, dst, (lhs, rhs), optimizable
    Mov(BcReg, BcReg),                                 // dst, offset
    ToA {
        dst: BcReg,
        src: BcReg,
    },
    /// The block a `&expr` block argument passes, from the value of
    /// `expr` in `src`: a Symbol becomes the refined symbol proc of the
    /// scope's refinements when that scope activated any (CRuby's
    /// `vm_caller_setup_arg_block`); anything else passes as it is.
    BlockCode {
        dst: BcReg,
        src: BcReg,
    },
    CheckLocal(BcReg, Label),
    CheckKwRest(BcReg),
    Br(Label),
    CondBr(BcReg, Label, bool, BrKind),
    /// when *BcReg* is nil, goto *Label*.
    NilBr(BcReg, Label),
    OptCase {
        // a register for cond and ret.
        reg: BcReg,
        min: u16,
        max: u16,
        table: Vec<(u16, Label)>,
        /// destination labels.
        /// it is guaranteed then labels.len() >= 1 and labels[0] is the label for else clause.
        labels: Vec<Label>,
    },
    Ret(BcReg),
    MethodRet(BcReg),
    BlockBreak(BcReg),
    /// Raise LocalJumpError here, ahead of the `ensure` bodies a
    /// `MethodRet` / `BlockBreak` replays, when that exit would turn out
    /// to be invalid (issue #1801). The operand is the exit's value.
    CheckExit(NonlocalExitKind, BcReg),
    Raise(BcReg),
    Retry(Label),
    Redo(Label),
    EnsureEnd,
    MethodCall(Box<CallSite>),
    Super(Box<CallSite>),
    Yield(Box<CallSite>),
    InlineCache,
    InitMethod(FnInitInfo),
    MethodDef {
        name: IdentId,
        func_id: FuncId,
    },
    ClassDef {
        ret: Option<BcReg>,
        base: Option<BcReg>,
        superclass: Option<BcReg>,
        name: IdentId,
        func_id: FuncId,
    },
    ModuleDef {
        ret: Option<BcReg>,
        base: Option<BcReg>,
        name: IdentId,
        func_id: FuncId,
    },
    SingletonClassDef {
        ret: Option<BcReg>,
        base: BcReg,
        func_id: FuncId,
    },
    SingletonMethodDef {
        obj: BcReg,
        name: IdentId,
        func_id: FuncId,
    },
    ConcatStr(Option<BcReg>, BcTemp, usize), // (ret, args, args_len)
    ConcatRegexp(Option<BcReg>, BcTemp, usize), // (ret, args, args_len)
    ExpandArray(BcReg, BcReg, u16, Option<u16>), // (src, dst, len, rest_pos)
    AliasMethod {
        new: BcReg,
        old: BcReg,
    },
    AliasGvar {
        new: IdentId,
        old: IdentId,
    },
    UndefMethod {
        undef: IdentId,
    },
    DefinedYield {
        dst: BcReg,
    },
    DefinedConst {
        ret: BcReg,
        base: Option<BcReg>,
        toplevel: bool,
        prefix: Vec<IdentId>,
        name: IdentId,
    },
    DefinedMethod {
        ret: BcReg,
        recv: BcReg,
        name: IdentId,
    },
    ///
    /// Check if `super` is callable.
    ///
    /// Set `dst` to "super" if callable, `nil` if not.
    ///
    DefinedSuper {
        dst: BcReg,
    },
    ///
    /// Check if global var `name` exists.
    ///
    /// Set `dst`` to "global-variable" if exists, `nil` if not.
    ///
    DefinedGvar {
        dst: BcReg,
        name: IdentId,
    },
    DefinedIvar {
        ret: BcReg,
        name: IdentId,
    },
    DefinedCvar {
        dst: BcReg,
        name: IdentId,
    },
    LoopStart,
    LoopEnd,
    /// `Coverage`: add one to the counter at this address.
    Cover(usize),
}

impl BytecodeInst {
    pub fn is_terminal(&self) -> bool {
        match self {
            // Br or Ret or MethodRet or Break or Raise or OptCase
            Self::Br(_)
            | Self::Ret(_)
            | Self::MethodRet(_)
            | Self::BlockBreak(_)
            | Self::Raise(_)
            | Self::Retry(_)
            | Self::Redo(_)
            | Self::OptCase { .. } => true,
            _ => false,
        }
    }
}

#[derive(Clone, PartialEq, Default)]
pub(crate) struct FnInitInfo {
    /// number of registers (including arguments, locals and temps, and not `self`).
    pub reg_num: usize,
    /// number of arguments (not including `self`).
    pub arg_num: usize,
    /// stack offset (in 16 bytes unit) for local frame.
    pub stack_offset: usize,
    /// First arg-area slot of the destructured-parameter locals
    /// (`|(a, b)|`), and their count. These slots are inside the
    /// argument area (so the `arg_num..reg_num` nil-fill misses them)
    /// but no caller writes them — the prologue `expand` instructions
    /// do, *after* the callee-entry GC poll — so the init must nil-fill
    /// them too or the poll's root scan reads stack garbage.
    pub destruct_start: usize,
    pub destruct_len: usize,
    /// The local slot of a named `&block` parameter (0: none). The
    /// prologue clears it to 0 (`None`: "not assigned, the frame's block
    /// handler is the value") after the nil-fill.
    pub block_param_slot: u16,
}

impl std::fmt::Debug for FnInitInfo {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let FnInitInfo {
            reg_num,
            arg_num,
            stack_offset,
            ..
        } = *self;
        write!(f, "reg:{reg_num} arg:{arg_num} stack_offset:{stack_offset}",)
    }
}

impl FnInitInfo {
    pub(super) fn new(
        total_reg_num: usize,
        params: &ParamsInfo,
        destructed_args: std::ops::Range<usize>,
        block_param_slot: Option<SlotId>,
    ) -> Self {
        let reg_num = total_reg_num - 1;
        let arg_num = params.args_names.len();
        let stack_offset = (reg_num * 8 + (RSP_LOCAL_FRAME + LFP_ARG0) as usize + 31) / 16;
        FnInitInfo {
            reg_num,
            arg_num,
            stack_offset,
            destruct_start: destructed_args.start,
            destruct_len: destructed_args.len(),
            block_param_slot: block_param_slot.map_or(0, |s| s.0),
        }
    }
}

#[derive(Clone, PartialEq)]
pub(crate) struct DynVar {
    pub reg: SlotId,
    pub outer: usize,
}

impl std::fmt::Debug for DynVar {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "dynvar({}, {:?})", self.outer, self.reg)
    }
}
