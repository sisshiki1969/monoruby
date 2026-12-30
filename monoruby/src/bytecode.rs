use crate::codegen::jitgen::trace_ir::{MethodCache, MethodCacheEntry};

use super::*;

pub(crate) mod layout;
mod opcode;
pub(crate) use opcode::Opcode;

///
/// an index of bytecode instruction.
///
#[derive(Clone, Copy, PartialEq, Eq, Hash, Default, PartialOrd, Ord)]
#[repr(transparent)]
pub(crate) struct BcIndex(u32);

impl std::fmt::Debug for BcIndex {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, ":{:05}", self.0)
    }
}

impl std::fmt::Display for BcIndex {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, ":{:05}", self.0)
    }
}

impl std::ops::Add<usize> for BcIndex {
    type Output = Self;
    fn add(self, rhs: usize) -> Self::Output {
        Self((self.0 as usize + rhs) as u32)
    }
}

impl std::ops::Add<i64> for BcIndex {
    type Output = Self;
    fn add(self, rhs: i64) -> Self::Output {
        Self((self.0 as i64 + rhs) as u32)
    }
}

impl std::ops::Add<i32> for BcIndex {
    type Output = Self;
    fn add(self, rhs: i32) -> Self::Output {
        Self((self.0 as i64 + rhs as i64) as u32)
    }
}

impl std::ops::Sub<Self> for BcIndex {
    type Output = isize;
    fn sub(self, rhs: Self) -> Self::Output {
        (self.0 as isize) - (rhs.0 as isize)
    }
}

impl std::iter::Step for BcIndex {
    fn steps_between(start: &Self, end: &Self) -> (usize, Option<usize>) {
        if start > end {
            (0, None)
        } else {
            let d = end.0 as usize - start.0 as usize;
            (d, Some(d))
        }
    }

    fn forward_checked(start: Self, count: usize) -> Option<Self> {
        Some(start + count)
    }

    fn backward_checked(start: Self, count: usize) -> Option<Self> {
        if (start.0 as usize) < count {
            None
        } else {
            Some(BcIndex((start.0 as usize - count) as _))
        }
    }

    fn forward_overflowing(start: Self, count: usize) -> (Self, bool) {
        (start + count, false)
    }

    fn backward_overflowing(start: Self, count: usize) -> (Self, bool) {
        match Self::backward_checked(start, count) {
            Some(next) => (next, false),
            None => (start, true),
        }
    }
}

impl BcIndex {
    pub(crate) fn from(i: usize) -> Self {
        Self(i as u32)
    }

    pub(crate) fn to_usize(self) -> usize {
        self.0 as usize
    }
}

#[derive(Clone, Copy, PartialEq)]
#[repr(C)]
pub struct Bytecode {
    op1: u64,
    op2: Bc2,
}

impl Bytecode {
    /// The opcode of this instruction as an [`Opcode`] (`None` for a
    /// number no instruction has).
    pub(crate) fn op(&self) -> Option<Opcode> {
        Opcode::from_u8((self.op1 >> 48) as u8)
    }

    pub fn op1(&self) -> u64 {
        self.op1
    }

    pub fn op2(&self) -> u64 {
        self.op2.0
    }

    pub fn classid1(&self) -> Option<CachedClass> {
        ClassId::from(self.op2.0 as u32).map(CachedClass::from_class)
    }

    pub fn classid2(&self) -> Option<CachedClass> {
        ClassId::from((self.op2.0 >> 32) as u32).map(CachedClass::from_class)
    }

    ///
    /// Is this a conditional branch the interpreter counts
    /// ([`BRANCH_TAKEN_COUNT`]): `CondBr` / `CondNotBr`, and their fused
    /// forms after a comparison (`OptCondBr` / `OptCondNotBr`)?
    ///
    pub(crate) fn is_counted_branch(&self) -> bool {
        matches!(
            self.op(),
            Some(Opcode::CondBr | Opcode::CondNotBr | Opcode::OptCondBr | Opcode::OptCondNotBr)
        )
    }

    ///
    /// How often a counted branch ([`Self::is_counted_branch`]) went each
    /// way: `(taken, not_taken)`.
    ///
    pub(crate) fn branch_counts(&self) -> (u32, u32) {
        (self.op2.0 as u32, (self.op2.0 >> 32) as u32)
    }

    ///
    /// The rare side of a counted branch that is not cold
    /// ([`Self::cold_branch_side`]) but ran at most once in
    /// 2^[`WATCH_BRANCH_SHIFT`] executions of a branch that ran at least
    /// [`COLD_BRANCH_MIN_WARM`] times, if it has one: `Some(true)` for the
    /// taken side. A framed callee that failed to be frameless only because
    /// of such a side watches it (`ColdSide::Watch`).
    ///
    pub(crate) fn watch_branch_side(&self) -> Option<bool> {
        if self.cold_branch_side().is_some() {
            return None;
        }
        let (taken, not_taken) = self.branch_counts();
        let total = taken as u64 + not_taken as u64;
        if total < COLD_BRANCH_MIN_WARM as u64 {
            return None;
        }
        let (rare, rare_taken) = if taken <= not_taken {
            (taken, true)
        } else {
            (not_taken, false)
        };
        ((rare as u64) << WATCH_BRANCH_SHIFT <= total).then_some(rare_taken)
    }

    ///
    /// The side of a counted branch the counts call cold, if either:
    /// `Some(true)` for the taken side, `Some(false)` for the
    /// fall-through. A side is cold when it ran at most once in
    /// 2^[`COLD_BRANCH_SHIFT`] of all the branch's executions, and the
    /// other side at least [`COLD_BRANCH_MIN_WARM`] times. The exit of a
    /// pruned side (`AsmInst::ColdBranch`) applies the same test, so a side
    /// it lets through compiles again at the next compile.
    ///
    pub(crate) fn cold_branch_side(&self) -> Option<bool> {
        let (taken, not_taken) = self.branch_counts();
        let total = taken as u64 + not_taken as u64;
        let cold = |n: u32| (n as u64) << COLD_BRANCH_SHIFT <= total;
        if cold(taken) && not_taken >= COLD_BRANCH_MIN_WARM {
            Some(true)
        } else if cold(not_taken) && taken >= COLD_BRANCH_MIN_WARM {
            Some(false)
        } else {
            None
        }
    }

    pub fn cached_version(&self) -> u32 {
        let op = self.op2.0;
        (op >> 32) as u32
    }

    pub fn cached_ivarid(&self) -> IvarId {
        let op = self.op2.0;
        IvarId::new((op >> 32) as u32)
    }

    fn fid(&self) -> Option<FuncId> {
        let op = self.op1 as u32;
        if op == 0 { None } else { Some(FuncId::new(op)) }
    }

    #[cfg(feature = "dump-traceir")]
    pub fn into_jit_addr(self) -> *const u8 {
        self.op2.0 as _
    }

    pub fn from(op1: u64) -> Self {
        Self {
            op1,
            op2: Bc2::from(0),
        }
    }

    pub fn from_u16(op1: u64, op2: u16) -> Self {
        Self {
            op1,
            op2: Bc2::from(op2 as u64),
        }
    }

    pub fn from_u32(op1: u64, op2: u32) -> Self {
        Self {
            op1,
            op2: Bc2::from(op2 as u64),
        }
    }

    pub fn from_u64(op1: u64, op2: u64) -> Self {
        Self {
            op1,
            op2: Bc2::from(op2),
        }
    }

    pub fn from_with_value(op1: u64, val: Value) -> Self {
        Self {
            op1,
            op2: Bc2::from(val.id()),
        }
    }

    pub fn from_with_func_name_id(op1: u64, name: Option<IdentId>, func_id: FuncId) -> Self {
        Self {
            op1,
            op2: Bc2::from(
                ((func_id.get() as u64) << 32)
                    + (if let Some(name) = name {
                        name.get() as u64
                    } else {
                        0
                    }),
            ),
        }
    }

    pub fn from_with_class_and_version(op1: u64, class_id: Option<ClassId>, version: u32) -> Self {
        Self {
            op1,
            op2: Bc2::class_and_version(class_id, version),
        }
    }

    pub fn from_with_class2(op1: u64) -> Self {
        Self {
            op1,
            op2: Bc2::class2(None, None),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
#[repr(transparent)]
pub(crate) struct Bc2(pub u64);

impl Bc2 {
    fn from(op: u64) -> Self {
        Self(op)
    }

    fn class_and_version(class_id: Option<ClassId>, version: u32) -> Self {
        let id: u32 = if let Some(class) = class_id {
            class.into()
        } else {
            0
        };
        Self(((version as u64) << 32) + (id as u64))
    }

    fn class2(class_id1: Option<ClassId>, class_id2: Option<ClassId>) -> Self {
        let id1: u32 = if let Some(class) = class_id1 {
            class.into()
        } else {
            0
        };
        let id2: u32 = if let Some(class) = class_id2 {
            class.into()
        } else {
            0
        };
        Self(((id2 as u64) << 32) + (id1 as u64))
    }
}

///
/// Program counter base.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub(crate) struct BytecodePtrBase(std::ptr::NonNull<Bytecode>);

impl std::ops::Add<usize> for BytecodePtrBase {
    type Output = BytecodePtr;
    fn add(self, rhs: usize) -> BytecodePtr {
        // SAFETY: Pointer arithmetic within the bytecode buffer is safe as long as
        // the offset stays within the allocated bytecode array bounds.
        BytecodePtr::new(unsafe { self.as_ptr().add(rhs) })
    }
}

impl std::ops::Add<BcIndex> for BytecodePtrBase {
    type Output = BytecodePtr;
    fn add(self, rhs: BcIndex) -> BytecodePtr {
        // SAFETY: Pointer arithmetic within the bytecode buffer is safe as long as
        // the offset stays within the allocated bytecode array bounds.
        BytecodePtr(unsafe {
            std::ptr::NonNull::new(self.as_ptr().offset(rhs.0 as isize)).unwrap()
        })
    }
}

impl BytecodePtrBase {
    pub fn from_bc(bc: &Bytecode) -> Self {
        Self(std::ptr::NonNull::from(bc))
    }

    pub fn as_ptr(&self) -> *mut Bytecode {
        self.0.as_ptr()
    }
}

///
/// Program counter
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[repr(transparent)]
pub struct BytecodePtr(std::ptr::NonNull<Bytecode>);

impl std::ops::Sub<BytecodePtrBase> for BytecodePtr {
    type Output = BcIndex;
    fn sub(self, rhs: BytecodePtrBase) -> BcIndex {
        // SAFETY: Both pointers point into the same bytecode buffer, so offset_from
        // is valid. The assert ensures the result is non-negative.
        let offset = unsafe { self.as_ptr().offset_from(rhs.as_ptr()) };
        assert!(offset >= 0, "self:{:?} rhs:{:?}", self, rhs);
        BcIndex(offset as u32)
    }
}

impl std::ops::Add<isize> for BytecodePtr {
    type Output = BytecodePtr;
    fn add(self, rhs: isize) -> BytecodePtr {
        // SAFETY: Pointer arithmetic within the bytecode buffer is safe as long as
        // the offset stays within bounds.
        BytecodePtr::new(unsafe { self.as_ptr().offset(rhs) })
    }
}

/// A conditional branch (`CondBr`; see `Bytecode::is_counted_branch`) has
/// no use for its second word, and the
/// interpreter counts in it how the branch goes: the byte offset, from the
/// instruction, of the `u32` counting the taken side. The fall-through's
/// count follows ([`BRANCH_NOT_TAKEN_COUNT`]). The JIT reads the counts to
/// prune a cold side of a frameless body (`AsmInst::ColdBranch`), whose
/// compiled code keeps both counts going. They wrap.
pub const BRANCH_TAKEN_COUNT: i32 = 8;
/// See [`BRANCH_TAKEN_COUNT`].
pub const BRANCH_NOT_TAKEN_COUNT: i32 = 12;
/// A branch side is cold while it ran at most once in `1 << COLD_BRANCH_SHIFT`
/// executions of the branch (`Bytecode::cold_branch_side`).
pub const COLD_BRANCH_SHIFT: u32 = 10;
/// ... and the other side at least this often.
pub const COLD_BRANCH_MIN_WARM: u32 = 16;
/// A branch side that is not cold but ran at most once in
/// `1 << WATCH_BRANCH_SHIFT` executions is watched
/// (`Bytecode::watch_branch_side`).
pub const WATCH_BRANCH_SHIFT: u32 = 3;

/// The warm side of a watched branch (`ColdExit::Watch`) looks at the
/// counts once in `1 << WATCH_WARM_CHECK_SHIFT` of its runs.
pub const WATCH_WARM_CHECK_SHIFT: u32 = 13;

/// `opcode_sub` bit: the site's receiver / operand class changed (set by the
/// interpreter's inline-cache slow paths).
pub const OPCODE_SUB_POLY: u8 = 1;
/// `opcode_sub` bit: a fixnum-compiled Integer arithmetic site took its
/// arithmetic exit (set by the `IntegerOverflow` recompile exit). On a
/// comparison, which has no such exit: the one float compare of a site
/// mixing fixnums and Floats met a pair it cannot answer.
pub const OPCODE_SUB_OVERFLOW: u8 = 2;
/// `opcode_sub` bit: a frameless body's pure helper call at this site
/// declined (set by the `ImpureHelper` recompile exit).
pub const OPCODE_SUB_IMPURE: u8 = 4;
/// `opcode_sub` bit: a `+ - * /` or comparison site compiled for one
/// pair of fixnum / Float operands, or a `+ - * /` site compiled for the
/// pairs with a Float in them, met another pair (set by the `NumericMix`
/// recompile exit).
pub const OPCODE_SUB_NUMERIC: u8 = 8;

impl std::ops::Sub<isize> for BytecodePtr {
    type Output = BytecodePtr;
    fn sub(self, rhs: isize) -> BytecodePtr {
        // SAFETY: Pointer arithmetic within the bytecode buffer is safe as long as
        // the offset stays within bounds.
        BytecodePtr::new(unsafe { self.as_ptr().offset(-rhs) })
    }
}

impl std::ops::AddAssign<i32> for BytecodePtr {
    fn add_assign(&mut self, offset: i32) {
        // SAFETY: Pointer arithmetic within the bytecode buffer is safe as long as
        // the offset stays within bounds.
        unsafe {
            *self = BytecodePtr::new(self.as_ptr().offset(offset as isize));
        }
    }
}

impl std::ops::Deref for BytecodePtr {
    type Target = Bytecode;
    fn deref(&self) -> &Self::Target {
        // SAFETY: NonNull guarantees the pointer is non-null and properly aligned.
        // The bytecode buffer is valid for the lifetime of this reference.
        unsafe { self.0.as_ref() }
    }
}

impl BytecodePtr {
    fn new(ptr: *mut Bytecode) -> Self {
        Self(std::ptr::NonNull::new(ptr).unwrap())
    }

    /// The pc a native function gets when no bytecode calls it: the
    /// invokers, which enter a function from Rust, have no call site to
    /// name. It is in no ISeq's bytecode, so a reader that range-validates
    /// the pc of a call site takes it for none.
    pub(crate) fn no_call_site() -> Self {
        #[repr(align(16))]
        struct Word([u64; 2]);
        const _: () = assert!(std::mem::size_of::<Word>() == std::mem::size_of::<Bytecode>());
        static NO_CALL_SITE: Word = Word([0; 2]);
        Self(std::ptr::NonNull::from(&NO_CALL_SITE.0).cast())
    }

    /// Reconstruct from a raw address (e.g. a cont-frame slot). Returns
    /// `None` for null. The caller must range-validate the result
    /// against an ISeq's bytecode span before dereferencing.
    pub(crate) unsafe fn from_raw(ptr: *mut Bytecode) -> Option<Self> {
        Some(Self(std::ptr::NonNull::new(ptr)?))
    }

    pub fn opcode(&self) -> u8 {
        (self.op1 >> 48) as u8
    }

    ///
    /// The constant site this instruction reads through, when it is a
    /// constant read (`LoadConst` or `CheckConst`; see `TraceIr::from_pc`).
    ///
    pub(crate) fn const_read_site(&self) -> Option<ConstSiteId> {
        matches!(self.op(), Some(Opcode::LoadConst | Opcode::CheckConst))
            .then(|| ConstSiteId(self.op1 as u32))
    }

    ///
    /// Whether this instruction only ever runs inside an exception
    /// handler: the `rescue` clause matches (`RescueTEq`, and the
    /// splatted-clause `RescueArrayTEq`). The JIT's basic-block
    /// graph has no edge into handler blocks, so `TraceIr::from_pc`
    /// refuses them; a *linear* scan over a bytecode range (a loop body,
    /// an `ensure` body) that may span a handler steps over them with
    /// this test instead.
    ///
    pub(crate) fn is_handler_only(&self) -> bool {
        matches!(self.op(), Some(Opcode::RescueArrayTEq | Opcode::RescueTEq))
    }

    ///
    /// The instruction's profile byte (op1 bits 63:56). A bit set:
    /// [`OPCODE_SUB_POLY`] by the interpreter when a site's receiver /
    /// operand class changed, [`OPCODE_SUB_OVERFLOW`] / [`OPCODE_SUB_IMPURE`]
    /// / [`OPCODE_SUB_NUMERIC`] by a JIT side exit
    /// (`RecompileReason::IntegerOverflow` / `ImpureHelper` /
    /// `NumericMix`). Every writer `or`s its bit in.
    ///
    pub fn opcode_sub(&self) -> u8 {
        (self.op1 >> 56) as u8
    }

    /// The VM saw more than one receiver / operand class here.
    pub fn polymorphic(&self) -> bool {
        self.opcode_sub() & OPCODE_SUB_POLY != 0
    }

    /// A fixnum-compiled Integer arithmetic site here left through its
    /// arithmetic exit, or a mixed comparison through its float
    /// compare's (see `RecompileReason::IntegerOverflow`).
    pub fn integer_overflowed(&self) -> bool {
        self.opcode_sub() & OPCODE_SUB_OVERFLOW != 0
    }

    /// An arithmetic or comparison site here, compiled for some pairs of
    /// fixnum / Float operands, met another one (see
    /// `RecompileReason::NumericMix`).
    pub fn numeric_mixed(&self) -> bool {
        self.opcode_sub() & OPCODE_SUB_NUMERIC != 0
    }

    /// A pure helper call a frameless body made here declined (see
    /// `RecompileReason::ImpureHelper`).
    pub fn impure_helper(&self) -> bool {
        self.opcode_sub() & OPCODE_SUB_IMPURE != 0
    }

    pub fn as_ptr(&self) -> *mut Bytecode {
        self.0.as_ptr()
    }

    pub fn from_bc(bc: &Bytecode) -> Self {
        Self(std::ptr::NonNull::from(bc))
    }

    pub fn write2(self, data: u64) {
        // SAFETY: Writing to the second u64 slot of the bytecode instruction.
        // The bytecode buffer has sufficient space for this write.
        unsafe { *((self.as_ptr() as *mut u64).add(1)) = data }
    }

    pub fn cached_fid(self) -> Option<FuncId> {
        (*(self + 1)).fid()
    }

    pub fn cached_class1(self) -> Option<CachedClass> {
        (*(self + 1)).classid1()
    }

    pub fn cached_class0(self) -> Option<CachedClass> {
        self.classid1()
    }

    pub(crate) fn method_cache_state(self) -> MethodCache {
        if let Some(recv_class) = self.cached_class1() {
            let version = (self + 1).cached_version();
            match self.cached_fid() {
                Some(func_id) => MethodCache::Cached(MethodCacheEntry {
                    recv_class,
                    func_id,
                    version,
                }),
                // class cached but func_id slot is null → the VM resolved this
                // call to `method_missing`.
                None => MethodCache::MethodMissing {
                    recv_class,
                    version,
                },
            }
        } else {
            MethodCache::None
        }
    }
}

impl BytecodePtr {
    /// The address of this instruction's second word, where `LoadGvar` /
    /// `StoreGvar` / `LoadCvar` / `StoreCvar` keep their site cache — what
    /// the JIT passes the runtime for it (the VM passes `pc + 8`).
    pub(crate) fn cache_word_addr(&self) -> u64 {
        self.as_ptr() as u64 + layout::CACHE_WORD as u64
    }

    pub(crate) fn next(&self) -> BytecodePtr {
        // A send-family instruction is followed by its `InlineCache`.
        match self.op() {
            Some(op) if op.has_inline_cache() => {
                *self + (layout::SEND_LEN / layout::BC_SIZE) as isize
            }
            _ => *self + 1,
        }
    }
}
