use super::*;
use crate::bytecodegen::{BinOpK, UnOpK, inst::*};

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum FOpClass {
    Float,
    Integer,
    /// A fixnum or a Float, decided at run time.
    Numeric,
}

impl Into<ClassId> for FOpClass {
    fn into(self) -> ClassId {
        match self {
            FOpClass::Float => FLOAT_CLASS,
            FOpClass::Integer => INTEGER_CLASS,
            FOpClass::Numeric => unreachable!(),
        }
    }
}

impl From<ClassId> for FOpClass {
    fn from(class_id: ClassId) -> Self {
        match class_id {
            FLOAT_CLASS => FOpClass::Float,
            INTEGER_CLASS => FOpClass::Integer,
            _ => unreachable!(),
        }
    }
}

///
/// Float binary op info.
///
/// lhs and rhs are always floats or integers.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct FBinOpInfo {
    pub lhs: SlotId,
    pub rhs: SlotId,
    pub lhs_class: FOpClass,
    pub rhs_class: FOpClass,
}

#[derive(Debug, Clone)]
pub(crate) struct MethodCacheEntry {
    pub recv_class: CachedClass,
    pub func_id: FuncId,
    pub version: u32,
}

impl std::cmp::PartialEq for MethodCacheEntry {
    fn eq(&self, other: &Self) -> bool {
        self.recv_class == other.recv_class && self.func_id == other.func_id
    }
}

/// State of a method call's inline cache, as read from the bytecode at JIT
/// compile time.
#[derive(Debug, Clone)]
pub(crate) enum MethodCache {
    /// Both the receiver class and the resolved func are cached.
    Cached(MethodCacheEntry),
    /// The receiver class is cached, but the call dispatches via
    /// `method_missing` (the cached func_id slot is null). The VM handles this
    /// fine; the JIT has no lowering for it, so it must plain-deopt here rather
    /// than request a recompile (which would re-read the null fid → `NotCached`
    /// → recompile, looping forever). `version` is the class version at the time
    /// the VM populated the cache.
    MethodMissing {
        recv_class: CachedClass,
        version: u32,
    },
    /// Nothing cached yet (the call site has not been executed by the VM).
    None,
}

///
/// IR for JIT compiler.
///
#[derive(Debug, Clone)]
pub(crate) enum TraceIr {
    /// branch(disp)
    Br(i32),
    /// conditional branch(%reg, disp, optimizable)  : branch when reg was true.
    CondBr(SlotId, i32, bool, BrKind),
    /// conditional branch(%reg, disp)  : branch when reg is nil.
    NilBr(SlotId, i32),
    /// check local var(%reg, dest)  : branch when reg was None.
    CheckLocal(SlotId, i32),
    OptCase {
        cond: SlotId,
        min: u16,
        max: u16,
        /// The `else` body: a Fixnum key no `when` names.
        else_disp: i32,
        /// The `when` values compared one by one (`OptCaseInfo::find`).
        fallback_disp: i32,
        branch_table: Box<[i32]>,
    },
    CheckKwRest(SlotId),

    /// literal(%ret, value)
    FrozenLiteral(SlotId, Value),
    /// `"lit".freeze`: the interned frozen literal while `String#freeze` is
    /// the builtin (see `BytecodeInst::StringFreeze`).
    StringFreeze(SlotId, Value),
    /// literal(%ret, value)
    Literal(SlotId, Value),
    Array {
        dst: SlotId,
        callid: CallSiteId,
    },
    /// Concatenate the Array in `src` onto the Array in `dst` (2nd and later
    /// chunks of a chunked Array literal).
    ArrayConcat {
        dst: SlotId,
        src: SlotId,
    },
    Lambda,
    Hash {
        dst: SlotId,
        args: SlotId,
        len: u16,
    },
    /// Insert `len` key/value pairs starting at `args` into the Hash in
    /// `hash` (2nd and later chunks of a chunked Hash literal).
    HashInsert {
        hash: SlotId,
        args: SlotId,
        len: u16,
    },
    Range {
        dst: SlotId,
        start: SlotId,
        end: SlotId,
        exclude_end: bool,
    },

    /// `dst`, the frame depth of the `&block` parameter's frame, and the
    /// parameter's local slot there (`SlotId(0)`: anonymous, no slot).
    BlockArgProxy(SlotId, usize, SlotId),
    BlockArg(SlotId, usize, SlotId),
    /// The truth of the `&block` parameter, read without a Proc.
    BlockParamTruth(SlotId, usize, SlotId),
    /// Whether `blk.call` on the `&block` parameter is a `yield`.
    BlockParamYields(SlotId, usize, SlotId),
    /// The receiver of `blk.call` when it is not a `yield`.
    BlockParamRecv(SlotId, usize, SlotId),
    /// `nil` while that `yield` stands after its arguments ran, else the
    /// receiver of the call (an argument redefined `Proc#call`).
    BlockParamRecheck(SlotId, usize),

    LoadConst(SlotId, ConstSiteId),
    StoreConst(SlotId, ConstSiteId),
    LoadDynVar(SlotId, DynVar),
    StoreDynVar(DynVar, SlotId),
    LoadIvar(SlotId, IdentId, Option<(ClassId, IvarId)>), // ret, id  - %ret = @id
    StoreIvar(SlotId, IdentId, Option<(ClassId, IvarId)>), // src, id  - @id = %src
    LoadGvar {
        dst: SlotId,
        name: IdentId,
    },
    StoreGvar {
        src: SlotId,
        name: IdentId,
    },
    LoadCvar {
        dst: SlotId,
        name: IdentId,
    },
    CheckCvar {
        dst: SlotId,
        name: IdentId,
    },
    StoreCvar {
        src: SlotId,
        name: IdentId,
    },
    UnOp {
        kind: UnOpK,
        /// The result slot as encoded. The generators read the destination
        /// from the call site instead (it knows when the result is
        /// discarded), so this is only used by the TraceIR dump.
        _dst: SlotId,
        src: SlotId,
        ic: Option<CachedClass>,
        /// The VM observed operand-class variance at this site
        /// (`opcode_sub`). Not yet consumed by the JIT — reserved for the
        /// polymorphic-cache lowering (see `doc/polymorphic_call.md`).
        _polymorphic: bool,
    },

    BinOp {
        kind: BinOpK,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        /// The VM saw this site with more than one operand class. Set by the
        /// *same* `vm_save_binary_class` that marks `BinCmp`, so it has
        /// always been recorded here — it simply had no consumer until the
        /// dispatchers were unified.
        polymorphic: bool,
        /// A JIT body compiled for fixnum operands left this site through
        /// its arithmetic exit (`BytecodePtr::integer_overflowed`,
        /// `RecompileReason::IntegerOverflow`): compile the two-arm form.
        overflowed: bool,
    },
    BinCmp {
        kind: crate::ast::CmpKind,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        polymorphic: bool,
        /// Opcodes 150–156: bytecodegen marked the result as consumed only
        /// by the optimizable `CondBr` that follows (an `if` / `while` /
        /// `case`-`when` condition). The comparison then may leave its
        /// answer in the condition flags for that branch instead of a
        /// boolean (see `CondFlags`), and `===` takes `case`/`when`'s
        /// funcall semantics.
        fused: bool,
    },
    ArrayTEq {
        lhs: SlotId,
        rhs: SlotId,
    },
    ArrayAny {
        reg: SlotId,
    },
    Index {
        _dst: SlotId,
        base: SlotId,
        idx: SlotId,
        class: Option<(CachedClass, CachedClass)>, // (base_class, idx_class)
        /// The VM observed operand-class variance at this site
        /// (`opcode_sub`) — see `UnOp::_polymorphic`. Consumed by
        /// `JitContext::index`, which answers a polymorphic site with a
        /// two-arm dispatch instead of a class guard that would deopt on
        /// every off-class receiver.
        polymorphic: bool,
    },
    IndexAssign {
        base: SlotId,
        idx: SlotId,
        src: SlotId,
        class: Option<(CachedClass, CachedClass)>, // (base_class, idx_class)
        /// See `UnOp::_polymorphic`.
        _polymorphic: bool,
    },
    MethodCall {
        _polymorphic: bool,
        callid: CallSiteId,
        cache: MethodCache,
    },

    /// return(%src)
    Ret(SlotId),
    ///
    /// Return from method.
    ///
    /// method_return(%src)
    MethodRet(SlotId),
    ///
    /// Break from block.
    ///
    /// break(%src)
    BlockBreak(SlotId),
    ///
    /// Raise LocalJumpError if the `MethodRet` / `BlockBreak` that follows
    /// its replayed `ensure` bodies would be invalid (issue #1801).
    ///
    /// check_exit(kind, %val)
    CheckExit(NonlocalExitKind, SlotId),
    /// raise(%src)
    Raise(SlotId),
    /// retry
    Retry,
    /// redo
    Redo,
    /// ensure_end
    EnsureEnd,
    /// toa{%src, %dst}
    ToA {
        dst: SlotId,
        src: SlotId,
    },
    /// `dst = ` the block `src` passes as a `&expr` argument
    /// (`BytecodeInst::BlockCode`).
    BlockCode {
        dst: SlotId,
        src: SlotId,
    },
    /// move(%dst, %src)
    Mov(SlotId, SlotId),
    /// initialize_method
    InitMethod(FnInitInfo),
    InlineCache,
    Yield {
        callid: CallSiteId,
    },
    /// method definition(method_name, func_id)
    MethodDef {
        name: IdentId,
        func_id: FuncId,
    },
    /// method definition(method_name, func_id)
    SingletonMethodDef {
        obj: SlotId,
        name: IdentId,
        func_id: FuncId,
    },
    /// class definition(method_name, func_id)
    ClassDef {
        dst: Option<SlotId>,
        base: Option<SlotId>,
        superclass: Option<SlotId>,
        name: IdentId,
        func_id: FuncId,
    },
    ModuleDef {
        dst: Option<SlotId>,
        base: Option<SlotId>,
        name: IdentId,
        func_id: FuncId,
    },
    SingletonClassDef {
        dst: Option<SlotId>,
        base: SlotId,
        func_id: FuncId,
    },
    /// concatenate strings(ret, args, args_len)
    ConcatStr(Option<SlotId>, SlotId, u16),
    ConcatRegexp(Option<SlotId>, SlotId, u16),
    ExpandArray {
        src: SlotId,
        dst: (SlotId, u16, Option<u16>),
    },
    UndefMethod {
        undef: IdentId,
    },
    AliasMethod {
        new: SlotId,
        old: SlotId,
    },
    AliasGvar {
        new: IdentId,
        old: IdentId,
    },
    ///
    /// Check if `yield` is callable.
    ///
    /// Set `dst` to "yield" if callable, `nil` if not.
    ///
    DefinedYield {
        dst: SlotId,
    },
    DefinedConst {
        dst: SlotId,
        siteid: ConstSiteId,
    },
    DefinedMethod {
        dst: SlotId,
        recv: SlotId,
        name: IdentId,
    },
    ///
    /// Check if `super` is callable.
    ///
    /// Set `dst` to "super" if callable, `nil` if not.
    ///
    DefinedSuper {
        dst: SlotId,
    },
    ///
    /// Check if global var `name` exists.
    ///
    /// Set `dst`` to "global-variable" if exists, `nil` if not.
    ///
    DefinedGvar {
        dst: SlotId,
        name: IdentId,
    },
    DefinedIvar {
        dst: SlotId,
        name: IdentId,
    },
    DefinedCvar {
        dst: SlotId,
        name: IdentId,
    },
    /// loop start marker
    LoopStart {
        #[cfg(feature = "dump-traceir")]
        counter: u32,
        #[cfg(feature = "dump-traceir")]
        jit_addr: *const u8,
    },
    LoopEnd,
    /// `Coverage`: add one to the counter at this address.
    Cover(usize),
}

impl TraceIr {
    pub(crate) fn from_pc(pc: BytecodePtr, store: &Store) -> Self {
        let op1 = pc.op1();
        let op2 = pc.op2();
        let opcode = pc.opcode();
        let Some(op) = Opcode::from_u8(opcode) else {
            unreachable!("{:016x}", op1)
        };
        if opcode & 0xc0 == 0 {
            let (op1_w, op1_l) = dec_wl(op1);
            match op {
                Opcode::SingletonMethodDef => TraceIr::SingletonMethodDef {
                    obj: SlotId::new(op1_w),
                    name: IdentId::from(op2 as u32),
                    func_id: FuncId::new((op2 >> 32) as u32),
                },
                Opcode::MethodDef => TraceIr::MethodDef {
                    name: IdentId::from((op2) as u32),
                    func_id: FuncId::new((op2 >> 32) as u32),
                },
                Opcode::Br => TraceIr::Br(op1_l as i32),
                Opcode::CondBr => {
                    TraceIr::CondBr(SlotId::new(op1_w), op1_l as i32, false, BrKind::BrIf)
                }
                Opcode::CondNotBr => {
                    TraceIr::CondBr(SlotId::new(op1_w), op1_l as i32, false, BrKind::BrIfNot)
                }
                Opcode::FrozenLiteral => {
                    TraceIr::FrozenLiteral(SlotId::new(op1_w), Value::from_u64(op2))
                }
                Opcode::Literal => TraceIr::Literal(SlotId::new(op1_w), Value::from_u64(op2)),
                Opcode::Cover => TraceIr::Cover(op2 as usize),
                Opcode::StringFreeze => {
                    TraceIr::StringFreeze(SlotId::new(op1_w), Value::from_u64(op2))
                }
                Opcode::LoadConst | Opcode::CheckConst => {
                    TraceIr::LoadConst(SlotId::new(op1_w), ConstSiteId(op1_l))
                }
                Opcode::StoreConst => TraceIr::StoreConst(SlotId::new(op1_w), ConstSiteId(op1_l)),
                Opcode::OptCondBr | Opcode::OptCondNotBr => TraceIr::CondBr(
                    SlotId::new(op1_w),
                    op1_l as i32,
                    true,
                    BrKind::from(opcode - Opcode::OptCondBr.u8()),
                ),
                Opcode::LoopStart => TraceIr::LoopStart {
                    #[cfg(feature = "dump-traceir")]
                    counter: op1_l,
                    #[cfg(feature = "dump-traceir")]
                    jit_addr: pc.into_jit_addr(),
                },
                Opcode::LoopEnd => TraceIr::LoopEnd,
                Opcode::LoadIvar => TraceIr::LoadIvar(
                    SlotId::new(op1_w),
                    IdentId::from(op1_l),
                    // An ivar cache holds the receiver's *object* class —
                    // no bool/fixnum receiver owns ivars, so the cache
                    // domain's unifications never apply; leave it at once.
                    if let Some(class) = pc.cached_class0() {
                        let ivar = pc.cached_ivarid();
                        Some((class.id(), ivar))
                    } else {
                        None
                    },
                ),
                Opcode::StoreIvar => TraceIr::StoreIvar(
                    SlotId::new(op1_w),
                    IdentId::from(op1_l),
                    if let Some(class) = pc.cached_class0() {
                        let ivar = pc.cached_ivarid();
                        Some((class.id(), ivar))
                    } else {
                        None
                    },
                ),
                Opcode::CheckKwRest => TraceIr::CheckKwRest(SlotId::new(op1_w)),
                Opcode::CheckLocal => TraceIr::CheckLocal(SlotId::new(op1_w), op1_l as i32),
                Opcode::BlockArgProxy => {
                    let (dst, outer, slot) = dec_www(op1);
                    TraceIr::BlockArgProxy(SlotId::new(dst), outer as usize, SlotId::new(slot))
                }
                Opcode::SingletonClassDef => TraceIr::SingletonClassDef {
                    dst: SlotId::from(op1_w),
                    base: SlotId::new(op1_l as u16),
                    func_id: FuncId::new((op2 >> 32) as u32),
                },
                Opcode::BlockArg => {
                    let (dst, outer, slot) = dec_www(op1);
                    TraceIr::BlockArg(SlotId::new(dst), outer as usize, SlotId::new(slot))
                }
                Opcode::BlockParamTruth => {
                    let (dst, outer, slot) = dec_www(op1);
                    TraceIr::BlockParamTruth(SlotId::new(dst), outer as usize, SlotId::new(slot))
                }
                Opcode::BlockParamYields => {
                    let (dst, outer, slot) = dec_www(op1);
                    TraceIr::BlockParamYields(SlotId::new(dst), outer as usize, SlotId::new(slot))
                }
                Opcode::BlockParamRecv => {
                    let (dst, outer, slot) = dec_www(op1);
                    TraceIr::BlockParamRecv(SlotId::new(dst), outer as usize, SlotId::new(slot))
                }
                Opcode::BlockParamRecheck => {
                    let (dst, outer, _) = dec_www(op1);
                    TraceIr::BlockParamRecheck(SlotId::new(dst), outer as usize)
                }
                Opcode::CheckCvar => TraceIr::CheckCvar {
                    dst: SlotId::new(op1_w),
                    name: IdentId::from(op1_l),
                },
                Opcode::LoadGvar => TraceIr::LoadGvar {
                    dst: SlotId::new(op1_w),
                    name: IdentId::from(op1_l),
                },
                Opcode::StoreGvar => TraceIr::StoreGvar {
                    src: SlotId::new(op1_w),
                    name: IdentId::from(op1_l),
                },
                Opcode::LoadCvar => TraceIr::LoadCvar {
                    dst: SlotId::new(op1_w),
                    name: IdentId::from(op1_l),
                },
                Opcode::AliasGvar => TraceIr::AliasGvar {
                    new: IdentId::from(op1_l),
                    old: IdentId::from(op2 as u32),
                },
                Opcode::StoreCvar => TraceIr::StoreCvar {
                    src: SlotId::new(op1_w),
                    name: IdentId::from(op1_l),
                },
                Opcode::SendSimple | Opcode::Send | Opcode::SuperSimple | Opcode::Super => {
                    let callid = op1_l.into();
                    let polymorphic = pc.polymorphic();
                    let cache = pc.method_cache_state();
                    TraceIr::MethodCall {
                        _polymorphic: polymorphic,
                        callid,
                        cache,
                    }
                }
                Opcode::YieldSimple | Opcode::Yield => TraceIr::Yield {
                    callid: op1_l.into(),
                },
                Opcode::OptCase => {
                    let optid = OptCaseId::from(op1_l);
                    let OptCaseInfo {
                        min,
                        max,
                        offsets,
                        branch_table,
                    } = &store[optid];
                    let fallback_disp = offsets[0] as i32;
                    let else_disp = offsets[1] as i32;
                    let branch_table: Box<[_]> =
                        branch_table.iter().map(|ofs| *ofs as i32).collect();
                    TraceIr::OptCase {
                        cond: SlotId::new(op1_w),
                        min: *min,
                        max: *max,
                        else_disp,
                        fallback_disp,
                        branch_table,
                    }
                }
                Opcode::NilBr => TraceIr::NilBr(SlotId::new(op1_w), op1_l as i32),
                Opcode::Lambda => TraceIr::Lambda,
                Opcode::Array => TraceIr::Array {
                    dst: SlotId::new(op1_w),
                    callid: CallSiteId::from(op1_l),
                },
                Opcode::ArrayTEq => {
                    let (_, op1_w2, op1_w3) = dec_www(op1);
                    TraceIr::ArrayTEq {
                        lhs: SlotId::new(op1_w2),
                        rhs: SlotId::new(op1_w3),
                    }
                }
                Opcode::ArrayAny => {
                    let (_, op1_w2, _) = dec_www(op1);
                    TraceIr::ArrayAny {
                        reg: SlotId::new(op1_w2),
                    }
                }
                Opcode::ArrayConcat => {
                    let (op1_w1, op1_w2, _) = dec_www(op1);
                    TraceIr::ArrayConcat {
                        dst: SlotId::new(op1_w1),
                        src: SlotId::new(op1_w2),
                    }
                }
                Opcode::HashInsert => {
                    let (op1_w1, op1_w2, op1_w3) = dec_www(op1);
                    TraceIr::HashInsert {
                        hash: SlotId::new(op1_w1),
                        args: SlotId::new(op1_w2),
                        len: op1_w3,
                    }
                }
                _ => unreachable!("{:016x}", op1),
            }
        } else {
            let (op1_w1, op2_w2, op3_w3) = dec_www(op1);
            match op {
                Opcode::DefinedYield => TraceIr::DefinedYield {
                    dst: SlotId::new(op1_w1),
                },
                Opcode::DefinedConst => TraceIr::DefinedConst {
                    dst: SlotId::new(op1_w1),
                    siteid: ConstSiteId(op2 as u32),
                },
                Opcode::DefinedMethod => TraceIr::DefinedMethod {
                    dst: SlotId::new(op1_w1),
                    recv: SlotId::new(op2_w2),
                    name: IdentId::from(op2 as u32),
                },
                Opcode::DefinedGvar => TraceIr::DefinedGvar {
                    dst: SlotId::new(op1_w1),
                    name: IdentId::from(op2 as u32),
                },
                Opcode::DefinedIvar => TraceIr::DefinedIvar {
                    dst: SlotId::new(op1_w1),
                    name: IdentId::from(op2 as u32),
                },
                Opcode::DefinedSuper => TraceIr::DefinedSuper {
                    dst: SlotId::new(op1_w1),
                },
                Opcode::ClassDef => TraceIr::ClassDef {
                    dst: SlotId::from(op1_w1),
                    base: SlotId::from(op2_w2),
                    superclass: SlotId::from(op3_w3),
                    name: IdentId::from((op2) as u32),
                    func_id: FuncId::new((op2 >> 32) as u32),
                },
                Opcode::ModuleDef => TraceIr::ModuleDef {
                    dst: SlotId::from(op1_w1),
                    base: SlotId::from(op2_w2),
                    name: IdentId::from(op2 as u32),
                    func_id: FuncId::new((op2 >> 32) as u32),
                },
                Opcode::Ret => TraceIr::Ret(SlotId::new(op1_w1)),
                Opcode::MethodRet => TraceIr::MethodRet(SlotId::new(op1_w1)),
                Opcode::BlockBreak => TraceIr::BlockBreak(SlotId::new(op1_w1)),
                Opcode::Raise => TraceIr::Raise(SlotId::new(op1_w1)),
                Opcode::CheckExit => {
                    TraceIr::CheckExit(NonlocalExitKind::from(op2_w2), SlotId::new(op1_w1))
                }
                Opcode::Retry => TraceIr::Retry,
                Opcode::EnsureEnd => TraceIr::EnsureEnd,
                Opcode::Redo => TraceIr::Redo,
                Opcode::ConcatRegexp => {
                    TraceIr::ConcatRegexp(SlotId::from(op1_w1), SlotId::new(op2_w2), op3_w3)
                }
                Opcode::DefinedCvar => TraceIr::DefinedCvar {
                    dst: SlotId::new(op1_w1),
                    name: IdentId::from(op2 as u32),
                },
                Opcode::Pos | Opcode::Neg | Opcode::BitNot | Opcode::Not => {
                    let kind = UnOpK::from(opcode - Opcode::Pos.u8());
                    let dst = SlotId::new(op1_w1);
                    let src = SlotId::new(op2_w2);
                    TraceIr::UnOp {
                        kind,
                        _dst: dst,
                        src,
                        ic: pc.classid1(),
                        _polymorphic: pc.polymorphic(),
                    }
                }
                Opcode::InlineCache => TraceIr::InlineCache,
                Opcode::Index => TraceIr::Index {
                    _dst: SlotId::new(op1_w1),
                    base: SlotId::new(op2_w2),
                    idx: SlotId::new(op3_w3),
                    class: if let Some(base_class) = pc.classid1()
                        && let Some(idx_class) = pc.classid2()
                    {
                        Some((base_class, idx_class))
                    } else {
                        None
                    },
                    polymorphic: pc.polymorphic(),
                },
                Opcode::IndexAssign => TraceIr::IndexAssign {
                    base: SlotId::new(op2_w2),
                    idx: SlotId::new(op3_w3),
                    src: SlotId::new(op1_w1),
                    class: if let Some(base_class) = pc.classid1()
                        && let Some(idx_class) = pc.classid2()
                    {
                        Some((base_class, idx_class))
                    } else {
                        None
                    },
                    _polymorphic: pc.polymorphic(),
                },
                Opcode::Eq
                | Opcode::Ne
                | Opcode::Lt
                | Opcode::Le
                | Opcode::Gt
                | Opcode::Ge
                | Opcode::TEq => {
                    let kind = CmpKind::from(opcode - Opcode::Eq.u8());
                    let dst = SlotId::from(op1_w1);
                    let lhs = SlotId::new(op2_w2);
                    let rhs = SlotId::new(op3_w3);
                    let ic = if let Some(lhs_class) = pc.classid1()
                        && let Some(rhs_class) = pc.classid2()
                    {
                        Some((lhs_class, rhs_class))
                    } else {
                        None
                    };
                    TraceIr::BinCmp {
                        kind,
                        dst,
                        lhs,
                        rhs,
                        ic,
                        polymorphic: pc.polymorphic(),
                        fused: false,
                    }
                }

                Opcode::LoadDynVar => TraceIr::LoadDynVar(
                    SlotId::new(op1_w1),
                    DynVar {
                        reg: SlotId::new(op2_w2),
                        outer: op3_w3 as usize,
                    },
                ),
                Opcode::StoreDynVar => TraceIr::StoreDynVar(
                    DynVar {
                        reg: SlotId::new(op1_w1),
                        outer: op2_w2 as usize,
                    },
                    SlotId::new(op3_w3),
                ),
                // 158: CaseTEq, a fused TEq whose generic fallback is the
                // `opt_case_dispatch` compare (`compile_binary` reads the
                // opcode back for that).
                Opcode::OptEq
                | Opcode::OptNe
                | Opcode::OptLt
                | Opcode::OptLe
                | Opcode::OptGt
                | Opcode::OptGe
                | Opcode::OptTEq
                | Opcode::TEqDispatch => {
                    let kind = if op == Opcode::TEqDispatch {
                        CmpKind::TEq
                    } else {
                        CmpKind::from(opcode - Opcode::OptEq.u8())
                    };
                    let dst = SlotId::from(op1_w1);
                    let lhs = SlotId::new(op2_w2);
                    let rhs = SlotId::new(op3_w3);
                    let ic = if let Some(lhs_class) = pc.classid1()
                        && let Some(rhs_class) = pc.classid2()
                    {
                        Some((lhs_class, rhs_class))
                    } else {
                        None
                    };
                    TraceIr::BinCmp {
                        kind,
                        dst,
                        lhs,
                        rhs,
                        ic,
                        polymorphic: pc.polymorphic(),
                        fused: true,
                    }
                }
                Opcode::RescueArrayTEq => {
                    // Rescue-splat clause match: handler-side only,
                    // same invariant as `RescueTEq` below.
                    unreachable!(
                        "rescue-splat ArrayTEq is handler-side only; the JIT does not visit exception-handler blocks"
                    )
                }
                Opcode::RescueTEq => {
                    // RescueTEq: the rescue-clause match. It only ever
                    // executes inside an exception handler, and the
                    // JIT's BB graph has no edge into handler blocks
                    // (see `taint_for_unmodeled_rescue`), so the
                    // compiler can never reach this opcode — exception
                    // dispatch always side-exits to the interpreter,
                    // whose opcode-157 handler does the clause
                    // validation and funcall-`===`.
                    unreachable!(
                        "RescueTEq is handler-side only; the JIT does not visit exception-handler blocks"
                    )
                }
                Opcode::Add
                | Opcode::Sub
                | Opcode::Mul
                | Opcode::Div
                | Opcode::BitOr
                | Opcode::BitAnd
                | Opcode::BitXor
                | Opcode::Rem
                | Opcode::Pow
                | Opcode::Shl
                | Opcode::Shr => {
                    let kind = BinOpK::from(opcode - Opcode::Add.u8());
                    let dst = SlotId::from(op1_w1);
                    let lhs = SlotId::new(op2_w2);
                    let rhs = SlotId::new(op3_w3);
                    let ic = if let Some(lhs_class) = pc.classid1()
                        && let Some(rhs_class) = pc.classid2()
                    {
                        Some((lhs_class, rhs_class))
                    } else {
                        None
                    };
                    TraceIr::BinOp {
                        kind,
                        dst,
                        lhs,
                        rhs,
                        ic,
                        polymorphic: pc.polymorphic(),
                        overflowed: pc.integer_overflowed(),
                    }
                }

                Opcode::InitMethod => TraceIr::InitMethod(FnInitInfo {
                    reg_num: op1_w1 as usize,
                    arg_num: op2_w2 as usize,
                    stack_offset: op3_w3 as usize,
                    destruct_start: (op2 as u16) as usize,
                    destruct_len: ((op2 >> 16) as u16) as usize,
                    block_param_slot: (op2 >> 32) as u16,
                }),
                Opcode::ExpandArray => TraceIr::ExpandArray {
                    src: SlotId::new(op1_w1),
                    dst: (SlotId::new(op2_w2), op3_w3, {
                        let rest = op2 as u16;
                        if rest == 0 { None } else { Some(rest - 1) }
                    }),
                },
                Opcode::UndefMethod => {
                    let undef = IdentId::from(dec_wl(op1).1);
                    TraceIr::UndefMethod { undef }
                }
                Opcode::AliasMethod => TraceIr::AliasMethod {
                    new: SlotId::new(op1_w1),
                    old: SlotId::new(op2_w2),
                },
                Opcode::Hash => TraceIr::Hash {
                    dst: SlotId::new(op1_w1),
                    args: SlotId::new(op2_w2),
                    len: op3_w3,
                },
                Opcode::ToA => TraceIr::ToA {
                    dst: SlotId::new(op1_w1),
                    src: SlotId::new(op2_w2),
                },
                Opcode::BlockCode => TraceIr::BlockCode {
                    dst: SlotId::new(op1_w1),
                    src: SlotId::new(op2_w2),
                },
                Opcode::Mov => TraceIr::Mov(SlotId::new(op1_w1), SlotId::new(op2_w2)),
                Opcode::RangeIncl | Opcode::RangeExcl => TraceIr::Range {
                    dst: SlotId::new(op1_w1),
                    start: SlotId::new(op2_w2),
                    end: SlotId::new(op3_w3),
                    exclude_end: match opcode - Opcode::RangeIncl.u8() {
                        0 => false,
                        1 => true,
                        _ => unreachable!(),
                    },
                },
                Opcode::ConcatStr => {
                    TraceIr::ConcatStr(SlotId::from(op1_w1), SlotId::new(op2_w2), op3_w3)
                }
                _ => unreachable!("{:016x}", op1),
            }
        }
    }
}

fn dec_wl(op: u64) -> (u16, u32) {
    ((op >> 32) as u16, op as u32)
}

fn dec_www(op: u64) -> (u16, u16, u16) {
    ((op >> 32) as u16, (op >> 16) as u16, op as u16)
}

/// What [`TraceIr::read_slots`] answers. It is asked once per instruction
/// of every walk, and an instruction rarely reads more than a few slots,
/// so the answer is stored inline.
pub(crate) type ReadSlots = smallvec::SmallVec<[SlotId; 8]>;

impl TraceIr {
    ///
    /// Whether the instruction at *pc* only ever executes inside an
    /// exception handler (the rescue-clause matches, `RescueArrayTEq` and
    /// `RescueTEq`):
    /// `from_pc` refuses to decode one, since the JIT never visits a
    /// handler block, so a table over a whole iseq skips it.
    ///
    pub(crate) fn is_handler_only(pc: BytecodePtr) -> bool {
        matches!(
            Opcode::from_u8(pc.opcode()),
            Some(Opcode::RescueArrayTEq | Opcode::RescueTEq)
        )
    }

    ///
    /// Whether the interpreter, running this instruction, may send a
    /// message: call a method looked up by name on a value of the frame,
    /// which a program can make `binding` or `eval` under another name
    /// (`alias_method :-@, :binding`; `alias_method :[], :eval`), or run a
    /// block (`yield` to `&:name`). Such a callee sees every local of the
    /// frame that executes the instruction, so the frame liveness
    /// (`SlotAnalysis::frame_live_out`, `doc/escape_analysis.md` §10)
    /// counts the instruction as a read of every local.
    ///
    /// Exhaustive by construction: a new instruction has to say which it
    /// is. The ones that answer `false` run no method of the program:
    /// control flow, moves, literals, and the variable loads and stores
    /// that reach no hook. (A constant load can run `const_missing` or an
    /// autoload, a global store a `trace_var` hook, a definition
    /// `method_added` / `inherited`: all `true`.)
    ///
    pub(crate) fn may_dispatch(&self) -> bool {
        match self {
            TraceIr::Br(..)
            | TraceIr::CondBr(..)
            | TraceIr::NilBr(..)
            | TraceIr::CheckLocal(..)
            | TraceIr::OptCase { .. }
            | TraceIr::CheckKwRest(..)
            | TraceIr::FrozenLiteral(..)
            | TraceIr::StringFreeze(..)
            | TraceIr::Literal(..)
            | TraceIr::Array { .. }
            | TraceIr::Lambda
            | TraceIr::BlockArgProxy(..)
            | TraceIr::BlockArg(..)
            | TraceIr::BlockParamTruth(..)
            | TraceIr::BlockParamYields(..)
            | TraceIr::BlockParamRecv(..)
            | TraceIr::BlockParamRecheck(..)
            | TraceIr::LoadDynVar(..)
            | TraceIr::StoreDynVar(..)
            | TraceIr::LoadIvar(..)
            | TraceIr::StoreIvar(..)
            | TraceIr::LoadGvar { .. }
            | TraceIr::LoadCvar { .. }
            | TraceIr::CheckCvar { .. }
            | TraceIr::StoreCvar { .. }
            | TraceIr::Ret(..)
            | TraceIr::MethodRet(..)
            | TraceIr::BlockBreak(..)
            | TraceIr::CheckExit(..)
            | TraceIr::Retry
            | TraceIr::Redo
            | TraceIr::EnsureEnd
            | TraceIr::Mov(..)
            | TraceIr::BlockCode { .. }
            | TraceIr::InitMethod(..)
            | TraceIr::InlineCache
            | TraceIr::AliasGvar { .. }
            | TraceIr::DefinedYield { .. }
            | TraceIr::DefinedSuper { .. }
            | TraceIr::DefinedGvar { .. }
            | TraceIr::DefinedIvar { .. }
            | TraceIr::DefinedCvar { .. }
            | TraceIr::LoopStart { .. }
            | TraceIr::LoopEnd
            | TraceIr::Cover(..) => false,
            TraceIr::ArrayConcat { .. }
            | TraceIr::Hash { .. }
            | TraceIr::HashInsert { .. }
            | TraceIr::Range { .. }
            | TraceIr::LoadConst(..)
            | TraceIr::StoreConst(..)
            | TraceIr::StoreGvar { .. }
            | TraceIr::UnOp { .. }
            | TraceIr::BinOp { .. }
            | TraceIr::BinCmp { .. }
            | TraceIr::ArrayTEq { .. }
            | TraceIr::ArrayAny { .. }
            | TraceIr::Index { .. }
            | TraceIr::IndexAssign { .. }
            | TraceIr::MethodCall { .. }
            | TraceIr::Raise(..)
            | TraceIr::ToA { .. }
            | TraceIr::Yield { .. }
            | TraceIr::MethodDef { .. }
            | TraceIr::SingletonMethodDef { .. }
            | TraceIr::ClassDef { .. }
            | TraceIr::ModuleDef { .. }
            | TraceIr::SingletonClassDef { .. }
            | TraceIr::ConcatStr(..)
            | TraceIr::ConcatRegexp(..)
            | TraceIr::ExpandArray { .. }
            | TraceIr::UndefMethod { .. }
            | TraceIr::AliasMethod { .. }
            | TraceIr::DefinedConst { .. }
            | TraceIr::DefinedMethod { .. } => true,
        }
    }

    ///
    /// The slot this instruction defines (writes without reading), for
    /// the instructions whose destination is plain; `None` for the rest,
    /// which the liveness scans treat as neither a read nor a kill
    /// (conservative: the slot stays live past them).
    ///
    pub(crate) fn defined_slot(&self, store: &Store) -> Option<SlotId> {
        match self {
            TraceIr::Mov(dst, _)
            | TraceIr::Literal(dst, _)
            | TraceIr::FrozenLiteral(dst, _)
            | TraceIr::StringFreeze(dst, _)
            | TraceIr::Array { dst, .. }
            | TraceIr::Hash { dst, .. }
            | TraceIr::Range { dst, .. }
            | TraceIr::LoadConst(dst, _)
            | TraceIr::LoadDynVar(dst, _)
            | TraceIr::LoadIvar(dst, ..)
            | TraceIr::LoadGvar { dst, .. }
            | TraceIr::LoadCvar { dst, .. }
            | TraceIr::UnOp { _dst: dst, .. }
            | TraceIr::Index { _dst: dst, .. }
            | TraceIr::BlockArgProxy(dst, ..)
            | TraceIr::BlockArg(dst, ..)
            | TraceIr::BlockParamTruth(dst, ..)
            | TraceIr::BlockParamYields(dst, ..)
            | TraceIr::BlockParamRecv(dst, ..)
            | TraceIr::BlockParamRecheck(dst, ..)
            | TraceIr::BlockCode { dst, .. } => Some(*dst),
            TraceIr::BinOp { dst, .. } | TraceIr::BinCmp { dst, .. } => *dst,
            TraceIr::ConcatStr(dst, ..) => *dst,
            TraceIr::MethodCall { callid, .. } => store[*callid].dst,
            _ => None,
        }
    }

    ///
    /// The slots of the current frame this instruction reads, for the
    /// loop liveness (`Liveness`). Exhaustive by construction: a new
    /// instruction has to say what it reads. Reads through the frame
    /// chain (`LoadDynVar`) are not this frame's and are left out, as are
    /// the slots a `Hash`/`ConcatStr`-style instruction only writes.
    ///
    pub(crate) fn read_slots(&self, store: &Store) -> ReadSlots {
        use smallvec::smallvec;
        fn range(start: SlotId, len: usize) -> impl Iterator<Item = SlotId> {
            (start.0..start.0 + len as u16).map(SlotId)
        }
        fn callsite(store: &Store, callid: CallSiteId, recv: bool) -> ReadSlots {
            let cs = &store[callid];
            let mut v = ReadSlots::new();
            if recv {
                v.push(cs.recv);
            }
            v.extend(range(cs.args, cs.pos_num));
            v.extend(range(cs.kw_pos, cs.kw_len()));
            v.extend(cs.hash_splat_pos().iter().copied());
            v.extend(cs.block_arg);
            v
        }
        match self {
            TraceIr::Br(_)
            | TraceIr::FrozenLiteral(..)
            | TraceIr::StringFreeze(..)
            | TraceIr::Literal(..)
            | TraceIr::Lambda
            | TraceIr::BlockArgProxy(..)
            | TraceIr::BlockArg(..)
            | TraceIr::BlockParamTruth(..)
            | TraceIr::BlockParamYields(..)
            | TraceIr::BlockParamRecv(..)
            | TraceIr::BlockParamRecheck(..)
            | TraceIr::LoadConst(..)
            | TraceIr::LoadDynVar(..)
            | TraceIr::LoadIvar(..)
            | TraceIr::LoadGvar { .. }
            | TraceIr::LoadCvar { .. }
            | TraceIr::CheckCvar { .. }
            | TraceIr::Retry
            | TraceIr::Redo
            | TraceIr::EnsureEnd
            | TraceIr::InitMethod(_)
            | TraceIr::InlineCache
            | TraceIr::MethodDef { .. }
            | TraceIr::UndefMethod { .. }
            | TraceIr::AliasGvar { .. }
            | TraceIr::DefinedYield { .. }
            | TraceIr::DefinedConst { .. }
            | TraceIr::DefinedSuper { .. }
            | TraceIr::DefinedGvar { .. }
            | TraceIr::DefinedIvar { .. }
            | TraceIr::DefinedCvar { .. }
            | TraceIr::LoopStart { .. }
            | TraceIr::LoopEnd
            | TraceIr::Cover(..) => ReadSlots::new(),
            TraceIr::CondBr(slot, ..)
            | TraceIr::NilBr(slot, _)
            | TraceIr::CheckLocal(slot, _)
            | TraceIr::OptCase { cond: slot, .. }
            | TraceIr::CheckKwRest(slot)
            | TraceIr::StoreConst(slot, _)
            | TraceIr::StoreDynVar(_, slot)
            | TraceIr::StoreIvar(slot, ..)
            | TraceIr::StoreGvar { src: slot, .. }
            | TraceIr::StoreCvar { src: slot, .. }
            | TraceIr::UnOp { src: slot, .. }
            | TraceIr::ArrayAny { reg: slot }
            | TraceIr::Ret(slot)
            | TraceIr::MethodRet(slot)
            | TraceIr::BlockBreak(slot)
            | TraceIr::Raise(slot)
            | TraceIr::CheckExit(_, slot)
            | TraceIr::ToA { src: slot, .. }
            | TraceIr::BlockCode { src: slot, .. }
            | TraceIr::Mov(_, slot)
            | TraceIr::SingletonMethodDef { obj: slot, .. }
            | TraceIr::SingletonClassDef { base: slot, .. }
            | TraceIr::ExpandArray { src: slot, .. }
            | TraceIr::DefinedMethod { recv: slot, .. } => smallvec![*slot],
            TraceIr::ArrayConcat { dst: a, src: b }
            | TraceIr::Range {
                start: a, end: b, ..
            }
            | TraceIr::BinOp { lhs: a, rhs: b, .. }
            | TraceIr::BinCmp { lhs: a, rhs: b, .. }
            | TraceIr::ArrayTEq { lhs: a, rhs: b }
            | TraceIr::Index {
                base: a, idx: b, ..
            }
            | TraceIr::AliasMethod { new: a, old: b } => smallvec![*a, *b],
            TraceIr::IndexAssign { base, idx, src, .. } => smallvec![*base, *idx, *src],
            // `len` counts key/value pairs.
            TraceIr::Hash { args, len, .. } => range(*args, *len as usize * 2).collect(),
            TraceIr::HashInsert { hash, args, len } => std::iter::once(*hash)
                .chain(range(*args, *len as usize * 2))
                .collect(),
            TraceIr::ConcatStr(_, args, len) | TraceIr::ConcatRegexp(_, args, len) => {
                range(*args, *len as usize).collect()
            }
            TraceIr::ClassDef {
                base, superclass, ..
            } => base.iter().chain(superclass.iter()).copied().collect(),
            TraceIr::ModuleDef { base, .. } => base.iter().copied().collect(),
            TraceIr::Array { callid, .. } | TraceIr::Yield { callid } => {
                callsite(store, *callid, false)
            }
            TraceIr::MethodCall { callid, .. } => callsite(store, *callid, true),
        }
    }
}

impl TraceIr {
    #[cfg(feature = "dump-traceir")]
    pub(crate) fn format(store: &Store, iseq_id: ISeqId, pc: BytecodePtr) -> Option<String> {
        fn optstr(opt: bool) -> &'static str {
            if opt { "_" } else { "" }
        }

        fn ret_str(slot: Option<SlotId>) -> String {
            match slot {
                None => "_".to_string(),
                Some(ret) => format!("{:?}", ret),
            }
        }

        fn fmt(store: &Store, s: String, class: Option<(CachedClass, CachedClass)>) -> String {
            format!(
                "{:36} [{}][{}]",
                s,
                store.debug_class_name(class.map(|(lhs, _)| lhs.id())),
                store.debug_class_name(class.map(|(_, rhs)| rhs.id())),
            )
        }

        fn cmp_fmt(
            store: &Store,
            kind: crate::ast::CmpKind,
            dst: Option<SlotId>,
            lhs: SlotId,
            rhs: SlotId,
            class: impl Into<Option<(CachedClass, CachedClass)>>,
            optimizable: bool,
            polymorphic: bool,
        ) -> String {
            let class: Option<(CachedClass, CachedClass)> = class.into();
            let s = format!(
                "{}{}{} = {:?} {:?} {:?}",
                if polymorphic { "POLY " } else { "" },
                optstr(optimizable),
                ret_str(dst),
                lhs,
                kind,
                rhs,
            );
            fmt(store, s, class)
        }

        fn binop_fmt(
            store: &Store,
            kind: BinOpK,
            dst: Option<SlotId>,
            lhs: SlotId,
            rhs: SlotId,
            class: impl Into<Option<(CachedClass, CachedClass)>>,
            polymorphic: bool,
            overflowed: bool,
        ) -> String {
            let class: Option<_> = class.into();
            let op1 = format!(
                "{}{}{} = {:?} {} {:?}",
                if polymorphic { "POLY " } else { "" },
                if overflowed { "OVF " } else { "" },
                ret_str(dst),
                lhs,
                kind,
                rhs
            );
            fmt(store, op1, class)
        }

        let iseq = &store[iseq_id];
        let bc_pos = iseq.get_pc_index(Some(pc));
        let s = match Self::from_pc(pc, store) {
            TraceIr::InitMethod(info) => {
                format!("init_method {info:?}")
            }
            TraceIr::CheckLocal(local, disp) => {
                let dest = iseq.get_bb(bc_pos + 1 + disp);
                format!("check_local({local:?}) =>{dest:?}")
            }
            TraceIr::CheckKwRest(local) => {
                format!("check_kw_rest({:?})", local)
            }
            TraceIr::Br(disp) => {
                let dest = iseq.get_bb(bc_pos + 1 + disp);
                format!("br => {dest:?}")
            }
            TraceIr::CondBr(reg, disp, opt, kind) => {
                let dest = iseq.get_bb(bc_pos + 1 + disp);
                format!("cond{}br {}{reg:?} => {dest:?}", kind.to_s(), optstr(opt),)
            }
            TraceIr::NilBr(reg, disp) => {
                let dest = iseq.get_bb(bc_pos + 1 + disp);
                format!("nilbr {reg:?} => {dest:?}")
            }
            TraceIr::OptCase {
                cond,
                min,
                max,
                else_disp,
                branch_table,
                ..
            } => {
                let else_dest = iseq.get_bb(bc_pos + 1 + else_disp);
                let branch_table: Vec<String> = branch_table
                    .iter()
                    .map(|disp| {
                        let dest = iseq.get_bb(bc_pos + 1 + *disp);
                        format!("{dest:?}")
                    })
                    .collect();
                format!(
                    "opt_case {cond:?}: else -> {else_dest:?}  {min}..{max} -> branch_table:{branch_table:?}",
                )
            }
            TraceIr::FrozenLiteral(reg, val) => format!("{:?} = {}", reg, val.debug(store)),
            TraceIr::StringFreeze(reg, val) => {
                format!("{:?} = {}.freeze", reg, val.debug(store))
            }
            TraceIr::Literal(reg, val) => {
                format!("{:?} = literal[{}]", reg, val.debug(store))
            }
            TraceIr::Range {
                dst,
                start,
                end,
                exclude_end,
            } => format!(
                "{:?} = {:?} {} {:?}",
                dst,
                start,
                if exclude_end { "..." } else { ".." },
                end
            ),
            TraceIr::Array { dst, callid } => {
                let splat_pos = store[callid].splat_pos();
                let CallSiteInfo { args, pos_num, .. } = &store[callid];
                let mut s = format!("{:?} = array[", dst);
                for i in 0..*pos_num {
                    let prefix = if splat_pos.contains(&i) { "*" } else { "" };
                    if i != 0 {
                        s += ",";
                    }
                    s += &format!("{prefix}{:?}", *args + i);
                }
                format!("{s}]")
            }
            TraceIr::Lambda => {
                format!("lambda (JIT aborted)")
            }
            TraceIr::Hash { dst, args, len } => {
                format!("{:?} = hash[{:?}; {}]", dst, args, len)
            }
            TraceIr::HashInsert { hash, args, len } => {
                format!("{:?}.insert[{:?}; {}]", hash, args, len)
            }
            TraceIr::ArrayConcat { dst, src } => {
                format!("{:?}.concat({:?})", dst, src)
            }
            TraceIr::Index {
                _dst: dst,
                base,
                idx,
                class,
                polymorphic: _,
            } => {
                let op1 = format!("{:?} = {:?}.[{:?}]", dst, base, idx);
                fmt(store, op1, class)
            }
            TraceIr::IndexAssign {
                base,
                idx,
                src,
                class,
                _polymorphic: _,
            } => {
                let op1 = format!("{:?}:.[{:?}:] = {:?}", base, idx, src,);
                fmt(store, op1, class)
            }
            TraceIr::LoadConst(reg, id) => {
                let op = store[id].format();
                let op1 = format!("{:?} = {op}", reg);
                format!(
                    "{:36} [{}]",
                    op1,
                    match store.const_cache(id) {
                        None => "<INVALID>".to_string(),
                        Some(cache) => cache.value.debug(store),
                    }
                )
            }
            TraceIr::StoreConst(src, id) => {
                let op = store[id].format();
                format!("{op} = {:?}", src)
            }
            TraceIr::BlockArgProxy(dst, outer, slot) => {
                format!("{:?} = block_proxy({outer}, {:?})", dst, slot)
            }
            TraceIr::BlockArg(dst, outer, slot) => {
                format!("{:?} = block_arg({outer}, {:?})", dst, slot)
            }
            TraceIr::BlockParamTruth(dst, outer, slot) => {
                format!("{:?} = block_param_truth({outer}, {:?})", dst, slot)
            }
            TraceIr::BlockParamYields(dst, outer, slot) => {
                format!("{:?} = block_param_yields({outer}, {:?})", dst, slot)
            }
            TraceIr::BlockParamRecv(dst, outer, slot) => {
                format!("{:?} = block_param_recv({outer}, {:?})", dst, slot)
            }
            TraceIr::BlockParamRecheck(dst, outer) => {
                format!("{:?} = block_param_recheck({outer})", dst)
            }
            TraceIr::LoadDynVar(dst, src) => {
                format!("{:?} = {:?}", dst, src)
            }
            TraceIr::StoreDynVar(dst, src) => {
                format!("{:?} = {:?}", dst, src)
            }
            TraceIr::LoadIvar(reg, id, Some((class_id, ivar_id))) => {
                format!(
                    "{:?} = {id}: {}",
                    reg,
                    format!("{}[{:?}]", store.debug_class_name(class_id), ivar_id)
                )
            }
            TraceIr::LoadIvar(reg, id, None) => {
                format!("{:?} = {id}: {}", reg, format!("-[-]"))
            }
            TraceIr::StoreIvar(reg, id, Some((class_id, ivar_id))) => {
                format!(
                    "{id}: {} = {:?}",
                    format!("{}[{:?}]", store.debug_class_name(class_id), ivar_id),
                    reg
                )
            }
            TraceIr::StoreIvar(reg, id, None) => {
                format!("{id}: {} = {:?}", format!("-[-]"), reg)
            }
            TraceIr::LoadGvar { dst: ret, name } => {
                format!("{:?} = {name}", ret)
            }
            TraceIr::StoreGvar { src, name } => {
                format!("{name} = {:?}", src)
            }
            TraceIr::LoadCvar { dst: ret, name } => {
                format!("{:?} = {name}", ret)
            }
            TraceIr::CheckCvar { dst: ret, name } => {
                format!("{:?} = {name}?", ret)
            }
            TraceIr::StoreCvar { src, name } => {
                format!("{name} = {:?}", src)
            }
            TraceIr::UnOp {
                kind,
                _dst: dst,
                src,
                ic: src_class,
                _polymorphic: _,
            } => {
                let op1 = format!("{:?} = {}{:?}", dst, kind, src);
                format!(
                    "{:36} [{}]",
                    op1,
                    store.debug_class_name(src_class.map(CachedClass::id)),
                )
            }
            TraceIr::BinOp {
                kind,
                dst,
                lhs,
                rhs,
                ic,
                polymorphic,
                overflowed,
            } => binop_fmt(
                store,
                kind,
                dst,
                lhs,
                rhs,
                ic.clone(),
                polymorphic,
                overflowed,
            ),

            TraceIr::BinCmp {
                kind,
                dst,
                lhs,
                rhs,
                ic,
                polymorphic,
                fused,
            } => cmp_fmt(
                store,
                kind,
                dst,
                lhs,
                rhs,
                ic.clone(),
                fused,
                polymorphic,
            ),

            TraceIr::ArrayTEq { lhs, rhs } => {
                format!("{lhs:?} = *{lhs:?} === {rhs:?}")
            }

            TraceIr::ArrayAny { reg } => {
                format!("{reg:?} = any_truthy(*{reg:?})")
            }

            TraceIr::Ret(reg) => format!("ret {:?}", reg),
            TraceIr::MethodRet(reg) => format!("method_ret {:?}", reg),
            TraceIr::BlockBreak(reg) => format!("break {:?}", reg),
            TraceIr::Raise(reg) => format!("raise {:?}", reg),
            TraceIr::CheckExit(kind, reg) => format!("check_exit {kind:?} {reg:?}"),
            TraceIr::Retry => format!("retry"),
            TraceIr::Redo => format!("redo"),
            TraceIr::EnsureEnd => format!("ensure_end"),
            TraceIr::ToA { dst, src } => format!("{dst:?} = {src:?}.to_a"),
            TraceIr::BlockCode { dst, src } => format!("{dst:?} = block_code({src:?})"),
            TraceIr::Mov(dst, src) => format!("{dst:?} = {src:?}"),
            TraceIr::MethodCall {
                _polymorphic: polymorphic,
                callid,
                cache,
            } => {
                let callsite = &store[callid];
                let name = if let Some(name) = callsite.name {
                    name.to_string()
                } else {
                    "super".to_string()
                };
                let CallSiteInfo { recv, dst, .. } = callsite;
                let s = callsite.format_args();
                let op1 = format!("{} = {:?}.{name}{s}", ret_str(*dst), recv);
                let (cache_class, cache_fid) = match &cache {
                    MethodCache::Cached(entry) => {
                        (Some(entry.recv_class), format!("{:?}", entry.func_id))
                    }
                    MethodCache::MethodMissing { recv_class, .. } => {
                        (Some(*recv_class), "method_missing".to_string())
                    }
                    MethodCache::None => (None, "-".to_string()),
                };
                format!(
                    "{:36} {}[{}] {}",
                    op1,
                    if polymorphic { "POLYMORPHIC " } else { "" },
                    store.debug_class_name(cache_class.map(CachedClass::id)),
                    cache_fid
                )
            }
            TraceIr::Yield { callid } => {
                let dst = store[callid].dst;
                let s = store[callid].format_args();
                format!("{} = yield{s}", ret_str(dst))
            }
            TraceIr::InlineCache => return None,
            TraceIr::MethodDef { name, func_id } => {
                format!("method_def {name}: {:?}", func_id)
            }
            TraceIr::SingletonMethodDef { obj, name, func_id } => {
                format!("singleton_method_def {:?}.{name}: {:?}", obj, func_id)
            }
            TraceIr::ClassDef {
                dst,
                base,
                superclass,
                name,
                func_id,
            } => {
                format!(
                    "{} = class_def {}{name}{}: {:?}",
                    ret_str(dst),
                    if let Some(base) = base {
                        format!("{:?}::", base)
                    } else {
                        "".to_string()
                    },
                    if let Some(superclass) = superclass {
                        format!(" < {:?}", superclass)
                    } else {
                        "".to_string()
                    },
                    func_id
                )
            }
            TraceIr::ModuleDef {
                dst,
                base,
                name,
                func_id,
            } => {
                format!(
                    "{} = module_def {}{name}: {:?}",
                    ret_str(dst),
                    if let Some(base) = base {
                        format!("{:?}::", base)
                    } else {
                        "".to_string()
                    },
                    func_id
                )
            }
            TraceIr::SingletonClassDef {
                dst: ret,
                base,
                func_id,
            } => {
                format!(
                    "{} = singleton_class_def << {:?}: {:?}",
                    ret_str(ret),
                    base,
                    func_id
                )
            }
            TraceIr::ConcatStr(ret, args, len) => {
                format!("{} = concat({:?}; {})", ret_str(ret), args, len)
            }
            TraceIr::ConcatRegexp(ret, args, len) => {
                format!("{} = concat_regexp({:?}; {})", ret_str(ret), args, len)
            }
            TraceIr::ExpandArray {
                src,
                dst: (dst, len, rest_pos),
            } => {
                let mut s = String::new();
                for i in 0..len {
                    let prefix = if rest_pos == Some(i) { "*" } else { "" };
                    if i != 0 {
                        s += ",";
                    }
                    s += &format!("{prefix}{:?}", dst + i);
                }
                format!("{s} = expand({src:?})")
            }
            TraceIr::UndefMethod { undef } => {
                format!("undef_method({:?})", undef)
            }
            TraceIr::AliasMethod { new, old } => {
                format!("alias_method({:?}<-{:?})", new, old)
            }
            TraceIr::AliasGvar { new, old } => {
                format!("alias_gvar({}<-{})", new, old)
            }
            TraceIr::DefinedYield { dst } => format!("{:?} = defined?(yield)", dst),
            TraceIr::DefinedConst { dst, siteid } => {
                let s = store[siteid].format();
                format!("{:?} = defined?(constant) {s}", dst)
            }
            TraceIr::DefinedMethod { dst, recv, name } => {
                format!("{:?} = defined?(method) {:?}.{}", dst, recv, name)
            }
            TraceIr::DefinedSuper { dst } => {
                format!("{:?} = defined?(super)", dst)
            }
            TraceIr::DefinedGvar { dst, name } => {
                format!("{:?} = defined?(gvar) {}", dst, name)
            }
            TraceIr::DefinedIvar { dst, name } => {
                format!("{:?} = defined?(ivar) {}", dst, name)
            }
            TraceIr::DefinedCvar { dst, name } => {
                format!("{:?} = defined?(cvar) {}", dst, name)
            }
            TraceIr::LoopStart { counter, jit_addr } => {
                format!("loop_start counter={counter} jit-addr={:?}", jit_addr)
            }
            TraceIr::LoopEnd => "loop_end".to_string(),
            TraceIr::Cover(addr) => format!("cover {addr:#x}"),
        };
        Some(s)
    }
}
