#[cfg(target_arch = "x86_64")]
use std::collections::HashSet;

#[cfg(target_arch = "x86_64")]
use monoasm_macro::monoasm;
#[cfg(target_arch = "x86_64")]
use paste::paste;

use crate::ast::CmpKind;

use crate::{
    bytecodegen::{BcIndex, UnOpK},
    codegen::jitgen::context::{AsmInfo, JitStackFrame},
};

pub(crate) use crate::basic_block::{BasicBlockId, BasicBlockInfoEntry};
pub(crate) use self::context::JitContext;
use self::context::CondBrSink;
pub(in crate::codegen) use self::context::SplicePlan;
pub(crate) use self::state::{AbstractFrame, AbstractState, IntRange};
use state::{DeoptPoint, FrameRef, Keep, LinkMode, ReturnState};

use super::*;
use asmir::*;
use context::{JitArgumentInfo, JitType};
#[cfg(feature = "jit-log")]
use state::ClimbDirection;
use state::Liveness;
use trace_ir::*;

/// A frameless compile as far as its outcome can be told in advance: the
/// call site, the callee, and a digest of the classes the site knows for
/// the receiver and the arguments (`JitContext::frameless_site`).
pub(in crate::codegen) type FramelessSite = (CallSiteId, ISeqId, u64);

/// The frameless compiles that were abandoned — see
/// `Codegen::frameless_failed` — each with whether the callee needed its
/// frame only on branch sides that run rarely (`FramelessPolicy::watch`).
pub(in crate::codegen) type FramelessFailed = std::rc::Rc<HashMap<FramelessSite, bool>>;

/// What a call seen by the interpreter would cost the frameless chain it
/// joined, by call site and callee: the bytecodes of the callee's tree
/// (`frameless_call::tree_cost`), or `None` when the callee is not one to
/// try there (`frameless_call::eligible`).
///
/// One table serves a whole compilation, its analysis walks included: it
/// is a function of the bytecode, the inline caches and the branch counts,
/// none of which moves while the compiler runs.
type FramelessCosts =
    std::rc::Rc<std::cell::RefCell<HashMap<(CallSiteId, FuncId), Option<usize>>>>;

pub mod asmir;
mod compile;
pub(in crate::codegen) mod context;
mod definition;
pub(crate) mod deopt_log;
mod gp_alloc;
#[cfg(target_arch = "x86_64")]
#[path = "arch/x86_64/deoptimize.rs"]
mod deoptimize;
// Type / class guards, split per arch (mirrors the asmir `compile` backend):
// each arch's lowering lives under `arch/<arch>/guard.rs`.
#[cfg(target_arch = "x86_64")]
#[path = "arch/x86_64/guard.rs"]
mod guard;
#[cfg(target_arch = "aarch64")]
#[path = "arch/aarch64/guard.rs"]
mod guard;
// The x86-64 emission helpers of this driver (aarch64 keeps its own in
// `arch/aarch64/compile`).
#[cfg(target_arch = "x86_64")]
#[path = "arch/x86_64/jitgen.rs"]
mod arch_jitgen;
#[cfg(target_arch = "x86_64")]
pub(crate) use arch_jitgen::{jconv, jrbp_local};
// Unified low-level IR (Phase-1 Stage 1: data model only, not yet wired in).
pub(in crate::codegen) mod lir;
mod merge;
pub(crate) mod slot_analysis;
mod spec_memo;
mod state;
pub mod trace_ir;

type JitResult<T> = std::result::Result<T, CompileError>;

pub(super) struct CompileError;

const RBP_LOCAL_FRAME: i32 = 24;

///
/// Compile result of the current instruction.
///
///
#[derive(Debug)]
enum CompileResult {
    /// continue to the next instruction.
    Continue,
    /// exit from the loop.
    ExitLoop,
    /// jump to another basic block.
    Branch(BasicBlockId),
    Cease,
    /// raise error.
    Raise,
    /// return from the current method/block.
    Return(ReturnState),
    /// method return from the current method/block.
    MethodReturn(ReturnState),
    /// break from the current method/block.
    Break(ReturnState),
    /// deoptimize and recompile.
    Recompile(RecompileReason),
    /// deoptimize to the VM without recompiling (e.g. a `method_missing`
    /// dispatch site, which the JIT cannot lower but the VM handles — recompiling
    /// would loop forever on `NotCached`).
    Deopt,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct JitLabel(usize);

///
/// What the CPU condition flags hold after a flag-setting AsmIR instruction
/// (`CmpFlags` / `CmpImmFlags` / `TestBitFlags` / `FloatCmpFlags`), i.e. how
/// to read a Ruby truth value out of them.
///
/// A comparison or predicate whose boolean is consumed only by the following
/// conditional branch (bytecodegen marked that `CondBr` optimizable) leaves
/// its answer here instead of materializing a `true`/`false` `Value`: the
/// producer records the flags in the [`JitContext`]
/// (`JitContext::set_cond_flags`) and the `CondBr` branches on them directly
/// (`AsmInst::BrFlags`).
///
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum CondFlags {
    /// Integer flags: the predicate is true when the signed integer
    /// condition `kind` holds (`TEq` reads as `Eq`). After a bit test
    /// (`TestBitFlags`), `Ne` means the bit is set.
    Int(CmpKind),
    /// Float flags (`ucomisd` / `fcmp`): the predicate is `kind`, NaN-aware
    /// (an unordered result is false for everything but `!=`).
    Float(CmpKind),
}

///
/// When an [`AsmInst::ColdBranch`] leaves: the condition its branch takes
/// the cold side on.
///
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum ColdCond {
    /// The condition flags a flag-setting instruction left, read as
    /// `AsmInst::BrFlags` reads them.
    Flags(CondFlags, BrKind),
    /// The Ruby truthiness of `rax`, as `AsmInst::CondBr`.
    Truthy(BrKind),
}

///
/// What the compile does with the rare side of a counted branch
/// (`JitContext::cold_side`). The `bool` is `true` when that side is the
/// branch's taken one.
///
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum ColdSide {
    /// Leave it to the interpreter (a frameless body).
    Prune(bool),
    /// Compile it, count both sides, and recompile once it has turned
    /// cold (a framed callee that could be frameless).
    Watch(bool),
}

impl ColdCond {
    /// The condition that holds exactly when `self` does not.
    pub(crate) fn invert(self) -> Self {
        let inv = |brkind| match brkind {
            BrKind::BrIf => BrKind::BrIfNot,
            BrKind::BrIfNot => BrKind::BrIf,
        };
        match self {
            Self::Flags(flags, brkind) => Self::Flags(flags, inv(brkind)),
            Self::Truthy(brkind) => Self::Truthy(inv(brkind)),
        }
    }
}

///
/// What a binary inline generator did.
///
pub(crate) enum BinaryInlineOutcome {
    /// Code (or a constant fold) was emitted; state updated. A comparison
    /// whose result feeds the next conditional branch may have left it in
    /// the condition flags instead (`JitContext::set_cond_flags`).
    Done,
    /// The generator declined; the caller rolls back and takes the ordinary
    /// method-call path.
    Declined,
}

#[derive(Debug, Clone, PartialEq)]
enum BranchMode {
    ///
    /// Continuation branch.
    ///
    /// 'continuation' means the destination is adjacent to the source basic block on the bytecode.
    ///
    Continue,
    ///
    /// Side branch. (conditional branch)
    ///
    /// The machine code for the branch is outlined.
    ///
    Side { dest: JitLabel },
    ///
    /// Branch. (unconditional branch)
    ///
    /// The machine code for the branch is inlined.
    ///
    Branch,
}

///
/// The information for branches.
///
#[derive(Debug, Clone)]
struct BranchEntry {
    /// source BasicBlockId of the branch.
    src_bb: Option<BasicBlockId>,
    /// the abstract state of the source basic block.
    state: AbstractState,
    /// true if the branch is a continuation branch.
    /// 'continuation' means the destination is adjacent to the source basic block on the bytecode.
    mode: BranchMode,
    /// [`asmir::SELF_IVAR_BASE`] holds `self`'s heap ivar buffer where the
    /// branch leaves (`AsmIr::self_ivar_base_live`): a block whose every
    /// entry says so, through bridges that keep it, starts with it.
    ivar_base: bool,
    /// `self` is proven not frozen where the branch leaves
    /// (`AsmIr::self_unfrozen_live`): a block whose every entry says so,
    /// through bridges that keep it, starts with the proof.
    self_unfrozen: bool,
    /// The `self` slot of the frame's inline window holds `self` where
    /// the branch leaves (`AsmIr::window_self_live`).
    window_self: bool,
}

/// The branches flowing into one basic block. Almost every block has one
/// or two, and a list is built and torn down for every block of every
/// walk, so they are stored inline.
type BranchEntries = smallvec::SmallVec<[BranchEntry; 2]>;

/// Per entry of a merge, the code its bridge starts with
/// (`JitContext::settle_entries`).
type PreBridges = smallvec::SmallVec<[AsmIr; 1]>;

thread_local! {
    /// x86-64: how far below the native frame pointer and the LFP the frame
    /// whose code is being emitted lives. Zero, except while the body of a
    /// frameless callee entered without moving rbp / r14 is emitted
    /// (`Codegen::gen_inline_call`): every frame-relative access of that
    /// body adds it, as the moved registers would have.
    static FRAME_DISP: std::cell::Cell<i32> = const { std::cell::Cell::new(0) };
}

/// The current frame displacement (`FRAME_DISP`).
pub(crate) fn fdisp() -> i32 {
    FRAME_DISP.with(|c| c.get())
}

/// Set the frame displacement and answer the previous one.
pub(crate) fn set_fdisp(disp: i32) -> i32 {
    FRAME_DISP.with(|c| c.replace(disp))
}

pub(crate) fn conv(reg: SlotId) -> i32 {
    reg.0 as i32 * 8 + LFP_SELF
}

pub(crate) fn rbp_local(reg: SlotId) -> i32 {
    RBP_LOCAL_FRAME + reg.0 as i32 * 8 + LFP_SELF
}

///
/// The struct holds information for writing back Value's in fpr registers or pool registers to the corresponding stack slots.
///
/// Currently supports `literal`s, `fpr` registers and `gp` pool registers.
///
#[derive(Clone, PartialEq, Eq)]
pub(crate) struct WriteBack {
    fpr: Vec<(FPReg, Vec<SlotId>)>,
    literal: Vec<(Value, SlotId)>,
    void: Vec<SlotId>,
    /// §9 9d-B: slots resident in the allocatable GP pool (x86-64 `r8`–`r11`),
    /// each paired with the physical register holding it. Written back to the
    /// slot's frame home at every flush / deopt / GC safepoint. Empty until
    /// the GP allocator places a pool slot, so shipping
    /// builds carry an always-empty vec and emit byte-identical code.
    gp: Vec<(GP, SlotId)>,
    /// Deferred forwarding-kwrest materialization (K1). Each entry
    /// `(dst, [(name, caller slot)])`: the `**kwrest` slot `dst` of a
    /// forwarding-trampoline frame was *not* materialized as a Hash on
    /// the fast path (the caller passed only literal keywords, routed
    /// straight to the forwarded callee); a side exit rebuilds the Hash
    /// from the caller's kw slots via `correct_rest_kw`.
    forward_kwrest: Vec<(SlotId, Box<[(IdentId, SlotId)]>)>,
    /// Allocations elided by the escape analysis (`doc/escape_analysis.md`)
    /// that a side exit has to perform after all: each `(dst, src)` stores
    /// the object `src` describes into `dst`. Runs last, like
    /// `forward_kwrest`, so the frame is GC-consistent across the
    /// allocation. A `CallerSlots` entry is the un-built rest `Array` (or
    /// an argument's elided literal) of a specialized callee, whose
    /// elements sit in the caller's frame.
    virtual_obj: Vec<(SlotId, VirtualSrc)>,
}

///
/// What an elided allocation would have produced (`doc/escape_analysis.md`).
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum VirtualSrc {
    ///
    /// The Array literal `callid` (no splat), whose `len` elements are still
    /// in this frame's slots `src .. src + len`.
    ///
    Slots {
        src: SlotId,
        len: u16,
        callid: CallSiteId,
    },
    ///
    /// A copy of the literal Array `Value` (whose elements are all
    /// immediates), i.e. what `TraceIr::Literal` would have deep-copied.
    ///
    Literal(Value),
    ///
    /// An Array whose `len` elements are in the *caller's* frame, at the
    /// caller's slots `src .. src + len`, reached through `base`: the rest
    /// `Array` a specialized callee's `*rest` parameter would hold, or an
    /// elided literal the caller passed as an argument
    /// (`doc/escape_analysis.md` §6). `base` is never `SlotBase::Own`.
    ///
    CallerSlots {
        src: SlotId,
        len: u16,
        base: SlotBase,
    },
    ///
    /// The Range `start..end` / `start...end` of a `TraceIr::Range` whose
    /// endpoints were proven Fixnum or `nil` when it was compiled (so
    /// building it can neither dispatch `<=>` nor fail). An endpoint is a
    /// compile-time constant or a slot of this frame that still holds it
    /// — the literal's own temporaries (pinned like an Array's elements)
    /// or a local (materialized before anything writes it).
    ///
    Range {
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
    },
}

///
/// An endpoint of an elided Range (`VirtualSrc::Range`).
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum RangeEnd {
    /// A Fixnum or `nil` known at compile time.
    Const(Value),
    /// A slot of this frame holding a Fixnum.
    Slot(SlotId),
}

impl RangeEnd {
    pub(crate) fn slot(&self) -> Option<SlotId> {
        match self {
            RangeEnd::Const(_) => None,
            RangeEnd::Slot(s) => Some(*s),
        }
    }
}

impl VirtualSrc {
    /// Every slot of *this* frame the object's materialization reads: an
    /// Array literal's element slots, an elided Range's endpoint slots.
    pub(crate) fn own_slots(&self) -> impl Iterator<Item = SlotId> + '_ {
        let (range, ends) = match self {
            VirtualSrc::Slots { src, len, .. } => (src.0..src.0 + len, [None, None]),
            VirtualSrc::Range { start, end, .. } => (0..0, [start.slot(), end.slot()]),
            VirtualSrc::Literal(_) | VirtualSrc::CallerSlots { .. } => {
                (0..0, [None, None])
            }
        };
        range.map(SlotId).chain(ends.into_iter().flatten())
    }

    /// Whether *slot* is one of [`Self::own_slots`].
    pub(crate) fn owns_slot(&self, slot: SlotId) -> bool {
        self.own_slots().any(|s| s == slot)
    }

    /// The class of the object the allocation would have produced.
    pub(crate) fn class_id(&self) -> ClassId {
        match self {
            VirtualSrc::Slots { .. } | VirtualSrc::CallerSlots { .. } => ARRAY_CLASS,
            VirtualSrc::Range { .. } => RANGE_CLASS,
            VirtualSrc::Literal(v) => v.class(),
        }
    }
}

///
/// Which frame a slot range is addressed in.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum SlotBase {
    /// This frame: `[lfp - conv(slot)]`.
    Own,
    /// The frame of this frame's direct caller, through the frame pointer
    /// this frame saved on entry: `[[fp] - rbp_local(slot)]`. A framed
    /// specialized callee.
    SavedFp,
    /// The frame of this frame's direct caller, which holds this frameless
    /// callee's window `delta` bytes under its own lfp
    /// (`AsmInst::InlineCall::delta`): `[lfp + delta - conv(slot)]`.
    Window(i32),
}

impl Hash for WriteBack {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        for (fpr, slots) in &self.fpr {
            fpr.hash(state);
            for slot in slots {
                slot.hash(state);
            }
        }
        for (val, slot) in &self.literal {
            val.id().hash(state);
            slot.hash(state);
        }
        for slot in &self.void {
            slot.hash(state);
        }
        for (reg, slot) in &self.gp {
            reg.hash(state);
            slot.hash(state);
        }
        for (dst, table) in &self.forward_kwrest {
            dst.hash(state);
            for (name, slot) in table.iter() {
                name.hash(state);
                slot.hash(state);
            }
        }
        for (dst, src) in &self.virtual_obj {
            dst.hash(state);
            src.hash(state);
        }
    }
}

impl std::fmt::Debug for WriteBack {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut s = String::new();
        for (fpr, slots) in &self.fpr {
            s.push_str(&format!(" {:?}->", fpr));
            for slot in slots {
                s.push_str(&format!("{:?}", slot));
            }
        }
        for (val, slot) in &self.literal {
            s.push_str(&format!(" {:?}->{:?}", val, slot));
        }
        for slot in &self.void {
            s.push_str(&format!(" nil->{:?}", slot));
        }
        for (reg, slot) in &self.gp {
            s.push_str(&format!(" {:?}->{:?}", reg, slot));
        }
        for (dst, table) in &self.forward_kwrest {
            s.push_str(&format!(" fwdkwrest[{:?}]->{:?}", table, dst));
        }
        for (dst, src) in &self.virtual_obj {
            s.push_str(&format!(" virtual[{:?}]->{:?}", src, dst));
        }
        write!(f, "WriteBack({})", s)
    }
}

impl WriteBack {
    /// A write-back of nothing: what the analysis pass hands out, whose
    /// side exits are never emitted (`AsmIr::exit_write_back`).
    pub(crate) fn empty() -> Self {
        Self::new(vec![], vec![], vec![], vec![], vec![], vec![])
    }

    /// Read-only views for the compiled replay stub, which needs the same
    /// data the interpreted replay walked.
    pub(crate) fn fpr_entries(&self) -> &[(FPReg, Vec<SlotId>)] {
        &self.fpr
    }

    pub(crate) fn literal_entries(&self) -> &[(Value, SlotId)] {
        &self.literal
    }

    pub(crate) fn void_entries(&self) -> &[SlotId] {
        &self.void
    }

    pub(crate) fn gp_is_empty(&self) -> bool {
        self.gp.is_empty()
    }

    pub(crate) fn set_void(&mut self, void: Vec<SlotId>) {
        self.void = void;
    }

    pub(crate) fn forward_kwrest_entries(&self) -> &[(SlotId, Box<[(IdentId, SlotId)]>)] {
        &self.forward_kwrest
    }

    pub(crate) fn virtual_obj_entries(&self) -> &[(SlotId, VirtualSrc)] {
        &self.virtual_obj
    }


    fn new(
        fpr: Vec<(FPReg, Vec<SlotId>)>,
        literal: Vec<(Value, SlotId)>,
        void: Vec<SlotId>,
        gp: Vec<(GP, SlotId)>,
        forward_kwrest: Vec<(SlotId, Box<[(IdentId, SlotId)]>)>,
        virtual_obj: Vec<(SlotId, VirtualSrc)>,
    ) -> Self {
        Self {
            fpr,
            literal,
            void,
            gp,
            forward_kwrest,
            virtual_obj,
        }
    }
}

#[derive(Clone, Copy, PartialEq)]
pub(crate) struct UsingFpr {
    inner: bitvec::prelude::BitArr!(for 14, in u16),
}

impl std::fmt::Debug for UsingFpr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut s = String::new();
        for i in 0..14 {
            if self.inner[i] {
                s.push_str(&format!("%{i}"));
            }
        }
        write!(f, "UsingFpr({})", s)
    }
}

impl std::ops::Deref for UsingFpr {
    type Target = bitvec::prelude::BitArr!(for 14, in u16);
    fn deref(&self) -> &Self::Target {
        &self.inner
    }
}

impl std::ops::DerefMut for UsingFpr {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.inner
    }
}

impl Default for UsingFpr {
    fn default() -> Self {
        Self::new()
    }
}

impl UsingFpr {
    fn new() -> Self {
        Self {
            inner: bitvec::prelude::BitArray::new([0; 1]),
        }
    }

    fn offset(&self) -> usize {
        let len = self.count_ones();
        (len + len % 2) * 8
    }

    /// Every register in *other* is in `self`.
    pub(crate) fn is_superset_of(&self, other: &Self) -> bool {
        (0..PHYS_FPR_POOL).all(|i| !other.inner[i] || self.inner[i])
    }
}

///
/// Compile-time half of a call site's chain-deopt registration
/// (`doc/chain_deopt.md` §2/§9.3): everything the eager replay needs that is
/// known while building `AsmIr`. The frame's spill `base` is attached at
/// lowering time (`AsmInst::ChainExit` → [`ChainReplay`]), where
/// `base_stack_offset` is available.
///
#[derive(Debug, Clone)]
pub(crate) struct ChainExitSpec {
    wb: WriteBack,
    using_fpr: UsingFpr,
    dst: Option<SlotId>,
    pc: BytecodePtr,
    /// The calling frame's depth in its compilation unit
    /// (`JitContext::chain_deopt_frames`).
    frames: u32,
}

impl ChainExitSpec {
    ///
    /// Capture this call site's replay data. Must be called at the point
    /// where the outgoing frame is fully set up and `dst` has already been
    /// discarded — i.e. next to `new_error` — so the write-back describes the
    /// frame exactly as the post-call continuation expects to find it: every
    /// live value homed in the LFP, `dst` still untouched (the continuation
    /// stores it from the callee's return value).
    ///
    /// `using_fpr` is the call's `FprSave` set, which fixes the layout of the
    /// save area the replay reads the pool-resident floats out of.
    ///
    pub(crate) fn new(
        ir: &AsmIr,
        state: &AbstractFrame,
        using_fpr: UsingFpr,
        dst: Option<SlotId>,
    ) -> Self {
        Self {
            wb: ir.plain_write_back(state),
            using_fpr,
            dst,
            pc: state.pc(),
            frames: ir.chain_frames(),
        }
    }

    /// The same snapshot from a write-back taken by the caller — one that
    /// also covers the window's unwritten slots when the frame is itself
    /// frameless (`AsmIr::exit_write_back`), for `AsmInst::InlineCall`.
    pub(crate) fn new_with(
        ir: &AsmIr,
        wb: WriteBack,
        using_fpr: UsingFpr,
        dst: Option<SlotId>,
        pc: BytecodePtr,
    ) -> Self {
        Self {
            wb,
            using_fpr,
            dst,
            pc,
            frames: ir.chain_frames(),
        }
    }

    pub(in crate::codegen) fn into_replay(self, base: usize) -> ChainReplay {
        ChainReplay {
            wb: self.wb,
            base,
            using_fpr: self.using_fpr,
            dst: self.dst,
            pc: self.pc,
            frames: self.frames,
        }
    }
}

///
/// Runtime half of a call site's chain-deopt registration: the value of
/// `Codegen::chain_deopt_table`, keyed by the call's return address. Carries
/// what [`Codegen::gen_chain_replay_stub`] compiles into the site's
/// conversion stub: (a) the suspended caller frame's write-back replay and
/// (b) the per-site post-call data (`dst`, resume-pc advance) the stub hands
/// the shared VM continuation stub through the cont-frame pad slot.
///
#[derive(Debug, Clone)]
pub(crate) struct ChainReplay {
    wb: WriteBack,
    /// The caller frame's spill `base` (`base_stack_offset`), which fixes the
    /// `[rbp/x29 - (base - 24 + 8n)]` addresses of its spilled `FPReg`s.
    base: usize,
    using_fpr: UsingFpr,
    dst: Option<SlotId>,
    /// The call-site pc.
    pc: BytecodePtr,
    /// The calling frame's depth in its compilation unit.
    frames: u32,
}

impl ChainReplay {
    pub(crate) fn frames(&self) -> u32 {
        self.frames
    }


    pub(crate) fn write_back_all(&self) -> &WriteBack {
        &self.wb
    }

    pub(crate) fn base(&self) -> usize {
        self.base
    }

    /// The call-site pc.
    pub(crate) fn pc(&self) -> BytecodePtr {
        self.pc
    }

    /// Where the call's `FprSave` put a pool-resident `FPReg`: one slot per
    /// set bit of `using_fpr`, in bit order, from `callee_bp + 32`. `None`
    /// for a register outside the pool, whose value stayed in the caller's
    /// own spill slot.
    pub(crate) fn fpr_save_index(&self, fpr: FPReg) -> Option<usize> {
        (fpr.0 < PHYS_FPR_POOL).then(|| self.using_fpr[..fpr.0].count_ones())
    }

    ///
    /// The word the walk stores into the callee frame's cont-frame pad slot
    /// for the shared continuation stub: high 32 bits = `conv(dst)` (`0` =
    /// no destination slot; `conv` is never 0 since `conv(SlotId(0)) ==
    /// LFP_SELF`), low 32 bits = the byte advance from the call-site pc to
    /// the next instruction (16 or 32 — `BytecodePtr::next` is
    /// per-opcode-size aware, which is what makes one shared stub correct
    /// for both 2-unit sends and 1-unit operator sites).
    ///
    pub(crate) fn cont_data(&self) -> u64 {
        let dst = match self.dst {
            Some(dst) => conv(dst) as u64,
            None => 0,
        };
        let advance = (self.pc.next().as_ptr() as u64) - (self.pc.as_ptr() as u64);
        (dst << 32) | advance
    }
}

#[allow(dead_code)]
#[derive(Debug)]
pub(super) struct SpecializedCodeInfo {
    iseq_id: ISeqId,
    self_class: ClassId,
    childs: Vec<SpecializedCodeInfo>,
}

impl SpecializedCodeInfo {
    fn from(info: &AsmInfo) -> Self {
        let childs = info
            .specialized_methods
            .iter()
            .map(|context::SpecializeInfo { info, .. }| Self::from(&**info))
            .collect();
        Self {
            iseq_id: info.iseq_id,
            self_class: info.self_class,
            childs,
        }
    }

    #[cfg(feature = "jit-log")]
    pub(super) fn format(&self, store: &Store) -> String {
        let mut buf = String::new();
        self.format_inner(store, &mut buf, 0);
        buf
    }

    #[cfg(feature = "jit-log")]
    fn format_inner(&self, store: &Store, buf: &mut String, level: usize) {
        let indent = " ".repeat(level * 2);
        buf.push_str(&format!(
            "{}- [{:?}] <{}> self_class:{}\n",
            indent,
            self.iseq_id,
            store.func_description(store[self.iseq_id].func_id()),
            store.debug_class_name(self.self_class)
        ));
        for child in &self.childs {
            child.format_inner(store, buf, level + 1);
        }
    }
}

impl Codegen {
    pub(super) fn jit_compile(
        &mut self,
        store: &Store,
        iseq_id: ISeqId,
        self_class: ClassId,
        position: Option<BytecodePtr>,
        entry_label: DestLabel,
        jit_class_version: u32,
        const_version: u64,
    ) -> JitResult<(
        Vec<InlineCacheEntry>,
        Vec<ClassId>,
        SpecializedCodeInfo,
        DestLabel,
        Vec<(ClassId, IdentId)>,
        ConstSalvageMap,
    )> {
        let jit_type = if let Some(pos) = position {
            JitType::Loop(pos)
        } else {
            JitType::Entry
        };
        // The set each frame of the unit resolves under is a compile-time
        // constant of its iseq (`JitStackFrame::refinements`,
        // `doc/refinements.md` §6.1); `using` moves the class version,
        // which is what re-checks it.
        // Two version words, two jobs. The context validates the VM's
        // inline caches, which the VM stamps with *its* word, so it gets
        // that one; the unit's own snapshot and guards (below) take the
        // JIT's word, `jit_class_version`, which is what they compare.
        let vm_class_version = self.class_version();
        // The front end runs again when it ended a float local's
        // deferred boxing inside the call the deferral was made under
        // (`context::NoDeferral`): where a deferral ends is known only
        // once the callee is compiled, and the code is right only if the
        // local was never deferred. Each run adds the locals it found. A
        // run that finds only locals already listed turns deferral off
        // altogether for the next one, which is the last, so the loop
        // ends.
        let mut no_deferral = context::NoDeferral::default();
        let (mut ctx, mut frame) = loop {
            let frame = JitStackFrame::new(
                store,
                jit_type.clone(),
                0,
                iseq_id,
                None,
                self_class,
                None,
            );
            let mut ctx = JitContext::new(
                store,
                true,
                vm_class_version,
                const_version,
                vec![],
            );
            ctx.loop_hoist_disabled = self.loop_hoist_disabled();
            ctx.frameless.failed = self.frameless_failed();
            ctx.no_deferral = std::rc::Rc::new(no_deferral.clone());
            let frame = ctx.traceir_to_asmir(frame, None);
            // A callee whose body is still to be compiled was reported to
            // this run as unresolved (`JitContext::ready`): what it built
            // is not the code of this unit. Nothing of it is kept; the
            // caller compiles those bodies and comes back.
            let lazy = std::mem::take(&mut *ctx.lazy_callees.borrow_mut());
            if !lazy.is_empty() {
                self.lazy_callees = lazy;
                return Err(CompileError);
            }
            // Only now: every walk of this compilation answered from the
            // same set (`FramelessPolicy::failed`).
            // The snapshot goes first: while it shares the set, adding to the
            // set copies all of it.
            let frameless = std::mem::take(&mut ctx.frameless);
            self.frameless_replays += frameless.unit_failed.replays.get();
            self.frameless_summary_replays += frameless.summaries.replays.get();
            let failures = frameless.new_failures;
            drop(frameless.failed);
            self.note_frameless_failures(failures);
            let mut frame = frame?;

            // Now that every frame's `stack_offset` has been finalised
            // and recorded in `JitContext::specialized_frame_sizes`,
            // rewrite every `DynVarOffset::Hint(...)` in the AsmIr tree
            // into a concrete byte offset before code generation runs.
            ctx.resolve_dyn_var_offsets(&mut frame.asm_info);
            let cuts = ctx.deferral_cuts.take();
            if cuts.is_empty() || no_deferral.all {
                break (ctx, frame);
            }
            #[cfg(feature = "jit-log")]
            if self.startup_flag {
                eprintln!("    deferral cut under a call: {cuts:?}, compiling again");
            }
            let known = no_deferral.slots.len();
            no_deferral.slots.extend(cuts);
            if no_deferral.slots.len() == known {
                no_deferral.all = true;
            }
        };
        let specialized_info = SpecializedCodeInfo::from(&frame);

        let mut inline_cache = std::mem::take(&mut ctx.deps.inline_method_cache);
        inline_cache.extend(ctx.deps.inline_cache_extra.take());
        let ancestry_deps = ctx.deps.ancestry_deps.take();
        let singleton_deps = std::mem::take(&mut ctx.deps.singleton_deps);
        let ivar_ty_deps = std::mem::take(&mut ctx.deps.ivar_ty_deps);
        let const_folds = std::mem::take(&mut ctx.deps.const_fold_cache);
        // The basic-op invariants this body inlined without a runtime guard.
        // Handed back so the iseq can remember what a later redefinition
        // would actually invalidate (see `JitContext::assume_basic_op`).
        let bop_deps = std::mem::take(&mut ctx.deps.bop_deps);

        // Front-end (TraceIR→AsmIR) is arch-neutral and has run by here. The
        // shared `gen_machine_code` driver then drives the per-arch `gen_asm`
        // lowering, which lowers every `AsmInst` on both arches — so machine-code
        // generation never bails (the front-end's `?` above is the only way to
        // fall back to the interpreter).
        self.jit.finalize();
        let class_version_label = self.jit.const_i32(jit_class_version as _);
        // The unit's single const-version snapshot word: only materialized
        // when the body folded a constant (otherwise no const guard exists
        // and there is nothing to patch). All const guards in the unit —
        // children included — read this one word. Like the class version,
        // the guards compare the JIT's word (`jit_const_version`), not the
        // VM's `const_version` the context validated the caches with.
        let jit_const_version = self.jit_const_version();
        let const_version_label =
            (!const_folds.is_empty()).then(|| self.jit.const_i64(jit_const_version as _));
        self.unit_const_version = const_version_label.clone();
        // Every `**kwrest` call site's table, for the same reason: laid down
        // now so the emission site can name it by address.
        self.resolve_rest_kw_tables(&mut frame.asm_info);
        // Bind the fresh snapshot words now: the aarch64 lowering bakes their
        // *addresses* into the guard sequences as immediates, so the labels
        // must be resolved before `gen_machine_code` runs (x86 reads them
        // rip-relative and doesn't care).
        self.jit.finalize();
        // aarch64 branch relaxation (see `Codegen::far_branch_mode`): decided
        // once for the whole unit, root and inlined callees together, from the
        // unit's total AsmIr instruction count. 64 bytes per AsmInst is a
        // generous per-instruction bound, so 8192 instructions stays
        // comfortably inside the ±1 MiB Imm19/Adr reach even doubled by the
        // long forms; anything larger emits BB edges in long form and inlines
        // opt_case's jump tables. The reach that matters is not frame-local:
        // constants — opt_case's near-form jump tables among them — are
        // emitted at finalize behind the *entire* unit, so an `adr` in a
        // small inlined frame still spans everything emitted after it. A
        // per-frame decision let exactly that overflow (a generated sqlite
        // module placed a jump table 1.55 MiB past its `adr`).
        let unit_insts = unit_inst_len(&mut frame.asm_info);
        #[cfg(target_arch = "aarch64")]
        {
            self.far_branch_mode = unit_insts > 8192;
        }
        // One recompile budget for the whole unit's `RecompileDeopt` exits,
        // sized by what a recompile of this unit costs (see
        // `unit_recompile_budget`).
        let budget = unit_recompile_budget(unit_insts);
        #[cfg(feature = "jit-log")]
        if self.startup_flag {
            eprintln!("    unit insts:{unit_insts} recompile budget:{budget}");
        }
        #[cfg(target_arch = "x86_64")]
        {
            self.unit_recompile_counter = Some(self.jit.data_i32(budget));
        }
        #[cfg(target_arch = "aarch64")]
        {
            self.unit_recompile_counter = Some(Box::into_raw(Box::new(budget)) as u64);
        }
        // x86: collect this unit's class-version imm32 patch sites (one per
        // emitted guard, root and inlined children alike — one compilation
        // is atomic at one version). Cleared here so an earlier aborted
        // compile can't leak stale labels into this unit's list.
        self.unit_version_patch_sites.clear();
        self.gen_machine_code(
            frame.asm_info,
            store,
            entry_label,
            0,
            class_version_label.clone(),
            (iseq_id, self_class, position),
        );
        // x86 finalizes the freshly emitted code here (the old `gen_machine_code`
        // did this internally); aarch64's outer caller (`compile` /
        // `compile_partial` / `compile_patch`) finalizes after any trailing
        // emission (e.g. the class-guard stub).
        #[cfg(target_arch = "x86_64")]
        self.jit.finalize();
        // Stamp the unit's real class version over every guard's
        // emission-time `VERSION_IMM_SENTINEL` (resolvable only now,
        // after `finalize`; the code is not yet published, so nothing
        // can execute a sentinel compare), and register the sites under
        // the unit's snapshot-word address — `set_class_version` looks
        // them up by the same `DestLabel` the salvage records carry, so
        // the salvage plumbing stays word-keyed. Empty on aarch64 (its
        // guards read the word).
        {
            let sites = std::mem::take(&mut self.unit_version_patch_sites);
            if !sites.is_empty() {
                self.stamp_version_imm_sites(&sites, jit_class_version);
                self.jit.set_executable();
                let key = self.jit.get_label_address(&class_version_label).as_ptr() as u64;
                self.version_imm_sites.insert(key, sites);
            }
        }
        {
            let addr = self.jit.get_label_address(&class_version_label).as_ptr() as u64;
            crate::ivar_ty::register_unit(ivar_ty_deps, &class_version_label, addr);
            crate::ancestry::register_unit(ancestry_deps, addr);
        }
        self.unit_const_version = None;
        self.unit_recompile_counter = None;
        // Snapshot the involved names' epochs *at compile time*; a later
        // guard failure compares against these to prove the folds unchanged.
        let mut name_epochs: Vec<(IdentId, u64)> = vec![];
        for site in &const_folds {
            for &name in &site.names {
                if !name_epochs.iter().any(|(n, _)| *n == name) {
                    name_epochs.push((name, crate::globals::const_epoch::name_epoch(name)));
                }
            }
        }
        // A later definition of any of these names fails this unit's
        // guards (and only those names: `Codegen::invalidate_const_name`).
        if let Some(word) = &const_version_label {
            self.register_const_names(word, name_epochs.iter().map(|(n, _)| *n));
        }
        let const_map = ConstSalvageMap {
            name_epochs,
            wildcard: crate::globals::const_epoch::wildcard(),
            sites: const_folds,
            version_word: const_version_label,
            stale_defers: 0,
        };
        Ok((
            inline_cache,
            singleton_deps,
            specialized_info,
            class_version_label,
            bop_deps,
            const_map,
        ))
    }

    /// Lay down every `RestKw`'s (name, slot-id) table in the constant area
    /// and record its label in the instruction, before any of the unit's
    /// code is emitted.
    ///
    /// The emission site needs the table's *address*, and nothing else. On
    /// aarch64 it cannot take that address PC-relatively: constants are
    /// emitted at `finalize`, behind the whole unit, and `adr` reaches
    /// ±1 MiB, so a call site early in a large unit could not name its own
    /// table. Resolving the label first lets the backend bake an absolute
    /// address instead, which has no range at all — what the unit's
    /// class-version word beside this already does. x86 reads the table
    /// rip-relative either way; building it here keeps one path.
    fn resolve_rest_kw_tables(&mut self, info: &mut AsmInfo) {
        for (_, ir) in info.iter_ir_mut() {
            self.build_rest_kw_table_in(ir);
        }
        for (ir, _, _) in info.iter_outline_bridges_mut() {
            self.build_rest_kw_table_in(ir);
        }
        for (ir, _) in info.iter_inline_bridges_mut() {
            self.build_rest_kw_table_in(ir);
        }
        for context::SpecializeInfo { info, .. } in info.iter_specialized_methods_mut() {
            self.resolve_rest_kw_tables(info);
        }
    }

    fn build_rest_kw_table_in(&mut self, ir: &mut AsmIr) {
        for inst in ir.inst_iter_mut() {
            if let AsmInst::RestKw { rest_kw, table, .. } = inst {
                let data = self.jit.const_align8();
                for (slot, name) in rest_kw.iter() {
                    self.jit.const_i32(name.get() as i32);
                    self.jit.const_i32(slot.0 as i32);
                }
                // Terminator: `correct_rest_kw` reads until a zero name.
                self.jit.const_i32(0);
                self.jit.const_i32(0);
                *table = Some(data);
            }
        }
    }
}

/// Total AsmIr instruction count of a whole compilation unit: the frame's
/// blocks and bridges plus, recursively, every inlined specialized callee's.
fn unit_inst_len(info: &mut AsmInfo) -> usize {
    let mut total: usize = info
        .iter_ir_mut()
        .map(|(_, ir)| ir.inst_len())
        .sum::<usize>()
        + info
            .iter_outline_bridges_mut()
            .map(|(ir, _, _)| ir.inst_len())
            .sum::<usize>()
        + info
            .iter_inline_bridges_mut()
            .map(|(ir, _)| ir.inst_len())
            .sum::<usize>();
    for specialized in info.specialized_methods.iter_mut() {
        total += unit_inst_len(&mut specialized.info);
    }
    total
}

impl Codegen {
    /// Arch-neutral driver: emit machine code for a whole method and its
    /// inlined specialized callees (recursively), calling the per-arch
    /// `gen_asm` per basic block / bridge. Both arches lower every `AsmInst`,
    /// so this never bails. Does not `finalize`; `jit_compile` does that (x86)
    /// or the outer caller does (aarch64).
    fn gen_machine_code(
        &mut self,
        frame: AsmInfo,
        store: &Store,
        entry_label: DestLabel,
        level: usize,
        class_version: DestLabel,
        root: (ISeqId, ClassId, Option<BytecodePtr>),
    ) {
        // `prof`: a frame of its own hosts the frameless bodies emitted
        // inside it.
        self.self_ivars_prepared.push(false);
        #[cfg(feature = "prof")]
        let prof_host = !frame.frameless;
        #[cfg(feature = "prof")]
        if prof_host {
            self.prof_hosts.push(store[frame.iseq_id].func_id());
        }
        // `jit-log`: time this method's back-end run, the callees emitted
        // from inside it excluded (`codegen/jit_timing.rs`).
        #[cfg(feature = "jit-log")]
        {
            let key = (frame.iseq_id, frame.self_class);
            crate::codegen::jit_timing::time(
                key.0,
                key.1,
                crate::codegen::jit_timing::Phase::BackEnd,
                || {
                    self.gen_machine_code_inner(
                        frame,
                        store,
                        entry_label,
                        level,
                        class_version,
                        root,
                    )
                },
            )
        }
        #[cfg(not(feature = "jit-log"))]
        self.gen_machine_code_inner(frame, store, entry_label, level, class_version, root);
        #[cfg(feature = "prof")]
        if prof_host {
            self.prof_hosts.pop();
        }
        self.self_ivars_prepared.pop();
    }

    fn gen_machine_code_inner(
        &mut self,
        mut frame: AsmInfo,
        store: &Store,
        entry_label: DestLabel,
        level: usize,
        class_version: DestLabel,
        root: (ISeqId, ClassId, Option<BytecodePtr>),
    ) {
        for context::SpecializeInfo {
            entry: specialized_entry,
            info: specialized_info,
        } in std::mem::take(&mut frame.specialized_methods)
        {
            // Only a top-level specialized callee gets an entry: it names
            // the unit a recompile request rebuilds, and a body nested
            // inside another specialized body is rebuilt with it.
            if !frame.is_specialized() {
                self.specialized_info.push(SpecializedPatchEntry {
                    iseq_id: specialized_info.iseq_id,
                    owner: Some(root),
                    class_version_label: class_version.clone(),
                });
            }
            // A frameless callee is not a function of its own: its body is
            // emitted inside this frame's, where the `InlineCall` that runs
            // it is lowered (`gen_inline_call`). It still took its patch
            // entry above, so the indices the frame's exits were compiled
            // with (`RecompileTarget::Specialized`) stay in step.
            if specialized_info.frameless {
                let id = specialized_info.specialized_id;
                let prev = self.inline_bodies.insert(id, (specialized_info, root));
                assert!(prev.is_none(), "inline body {id:?} parked twice");
                continue;
            }
            let entry = frame.resolve_label(&mut self.jit, specialized_entry);
            // A function of its own: its frame is where rbp / r14 point.
            let disp = set_fdisp(0);
            self.gen_machine_code(
                *specialized_info,
                store,
                entry,
                level + 1,
                class_version.clone(),
                root,
            );
            set_fdisp(disp);
        }

        self.jit.bind_label(entry_label);
        #[cfg(any(feature = "jit-log"))]
        {
            if self.startup_flag {
                let iseq = &store[frame.iseq_id];
                let name = store.func_description(iseq.func_id());
                let indent = " ".repeat(level * 3);
                eprintln!(
                    "  {indent}>>> [{}] {:?} <{}> self_class:{} {}:{}",
                    frame.specialize_level(),
                    frame.iseq_id,
                    name,
                    store.debug_class_name(frame.self_class),
                    iseq.sourceinfo.file_name(),
                    iseq.sourceinfo.get_line(&iseq.loc),
                );
                if let Some(ivars) = crate::ivar_ty::describe_class(store, frame.self_class) {
                    eprintln!("  {indent}    ivars: {ivars}");
                }
            }
        }

        // Sourcemap base for the shared `BcIndex` lowering (correctness-
        // neutral; the emit-asm listing records its own positions,
        // `record_asmir`). Set unconditionally so both arches agree.
        frame.start_codepos = self.jit.get_current();
        frame.side_exit_watermark = self.jit.get_current();
        // A unit of its own starts its AsmIr listing; an inline body is
        // listed in its caller's.
        #[cfg(feature = "emit-asm")]
        if self.startup_flag && self.inline_ctx.is_empty() {
            self.asmir_dump.push(vec![]);
        }
        // A compile panic that was contained (`contain_compile_panic`)
        // leaves its unit's not-yet-emitted island material behind.
        #[cfg(target_arch = "aarch64")]
        if self.inline_ctx.is_empty() {
            self.pending_redo_trampolines.clear();
            self.pending_cold_stubs.clear();
            self.outer_side_exits.clear();
        }

        #[cfg(all(feature = "perf", target_arch = "x86_64"))]
        let pair = self.get_address_pair();

        let mut ir_vec = frame.detach_ir();

        // §21 — AsmIR optimization seam (Path 2). `inst` is the ordered,
        // replayable instruction stream; this is the arch-neutral layer where
        // peephole/optimization passes run, between AsmIR construction
        // (`traceir_to_asmir`) and machine-code emission below. The pass runs
        // over every main block and over the inline/outline bridges (their own
        // `AsmIr`s, still held by `frame`), so the seam covers every emitted
        // stream. Optimizing the bridges *before* `thread_empty_outline_bridges`
        // lets a bridge that collapses to nothing be jump-threaded away as usual.
        let peephole_removed: usize = ir_vec
            .iter_mut()
            .map(|(_, ir)| ir.optimize_peephole())
            .sum::<usize>()
            + frame
                .iter_outline_bridges_mut()
                .map(|(ir, _, _)| ir.optimize_peephole())
                .sum::<usize>()
            + frame
                .iter_inline_bridges_mut()
                .map(|(ir, _)| ir.optimize_peephole())
                .sum::<usize>();
        #[cfg(feature = "jit-log")]
        if peephole_removed > 0 {
            eprintln!("  [peephole] removed {peephole_removed} self-move(s)");
        }
        #[cfg(not(feature = "jit-log"))]
        let _ = peephole_removed;

        // Jump-threading: drop empty outline-bridge forwarders and alias their
        // entry labels straight to the destination block. Done *before* the
        // main emission loop so the source branches (emitted there) resolve
        // through the alias. The surviving non-empty bridges are emitted after
        // the main loop as before.
        let outline_bridges = frame.thread_empty_outline_bridges();

        // The first outlined bridge is laid down right after the last main
        // block. Where that block ends with a branch to the bridge's entry
        // (an inline callee's single `ret` edge: `Br(seg)` then the segment
        // at `seg`), the branch is to the next instruction and goes; the
        // bridge is then fall-through reachable. Only where the bridges
        // are hot code: x86 outlines them to the cold page except inside
        // an inline callee, aarch64 has no cold page.
        let mut first_bridge_fallthrough = false;
        // The same for a body with no bridge at all whose last main block
        // ends in the `Ret` (see `elide_last_ret` below).
        if frame.frameless
            && outline_bridges.is_empty()
            && let Some((bbid, ir)) = ir_vec.last_mut()
            && !frame.inline_bridge_exists_for(*bbid)
            && ir.ends_with_ret()
        {
            ir.pop_trailing_ret();
        }
        if (cfg!(target_arch = "aarch64") || frame.frameless)
            && let Some((_, entry, _)) = outline_bridges.first()
            && let Some((bbid, ir)) = ir_vec.last_mut()
            && !frame.inline_bridge_exists_for(*bbid)
            && ir
                .trailing_br()
                .is_some_and(|l| frame.canonical_label(l) == frame.canonical_label(*entry))
        {
            ir.pop_trailing_br();
            first_bridge_fallthrough = true;
        }

        let mut live_bb: HashSet<BasicBlockId> = HashSet::default();
        ir_vec.iter().for_each(|(bb, ir)| {
            if let Some(bb) = bb {
                if !ir.is_empty() || frame.inline_bridge_exists(*bb) {
                    live_bb.insert(*bb);
                }
            }
        });

        // generate machine code for a main context and inlined bridges.
        //
        // `fallthrough_in` tracks whether the next emission is reachable by
        // fall-through from the code just laid down. The first block is
        // entered from the prologue (which falls into it) and via
        // `entry_label`, both of which land *before* the block's inline
        // side-exit handlers, so it starts `true`. Once a block ends in an
        // unconditional terminator (or a bridge ends in an unconditional
        // `b exit`), the following block is reached only by branches to its
        // body label — which bind *after* the handlers — so its `b skip`
        // over those handlers is dead and `gen_asm` (aarch64) drops it.
        let mut fallthrough_in = true;
        for (bbid, ir) in ir_vec.into_iter() {
            let main_ends = ir.ends_unconditionally();
            self.gen_asm(ir, store, &mut frame, None, None, class_version.clone(), fallthrough_in);
            fallthrough_in = !main_ends;
            // generate machine code for the inlined bridge
            if let Some((ir, exit)) = frame.remove_inline_bridge(bbid) {
                let exit = if let Some(bbid) = bbid {
                    if let Some(exit) = exit
                        && (bbid >= exit || ((bbid + 1)..exit).any(|bb| live_bb.contains(&bb)))
                    {
                        Some(exit)
                    } else {
                        None
                    }
                } else {
                    None
                };
                let bridge_ends = exit.is_some() || ir.ends_unconditionally();
                self.gen_asm(ir, store, &mut frame, None, exit, class_version.clone(), fallthrough_in);
                fallthrough_in = !bridge_ends;
            }
        }

        // generate machine code for the surviving (non-empty) outlined
        // bridges. Each is reached only via its `entry` label (it is
        // *outlined* cold code, never fallen into) and ends in an
        // unconditional `b exit`, so neither it nor its successor is
        // fall-through reachable.
        let had_outline_bridges = !outline_bridges.is_empty();
        // An inline callee's `Ret` is a jump to the `InlineCall`'s
        // continuation (`emit_inline_ret`), which `gen_inline_call` binds
        // right after this body; nothing else of the body goes on the hot
        // page after the last bridge, so a `Ret` ending the last bridge
        // (or, with no bridge, the last main block) is a jump to the next
        // instruction and goes. aarch64 lays its side-exit island after the
        // bridges: the body then falls into the island's `b skip`, which is
        // the same jump, and into nothing when the island is empty.
        let elide_last_ret = frame.frameless;
        let n = outline_bridges.len();
        let mut last_bridge_falls = false;
        for (i, (mut ir, entry, exit)) in outline_bridges.into_iter().enumerate() {
            let entry = frame.resolve_label(&mut self.jit, entry);
            let mut exit = Some(exit);
            if elide_last_ret && i + 1 == n && ir.ends_with_ret() {
                ir.pop_trailing_ret();
                exit = None;
                last_bridge_falls = !ir.ends_unconditionally();
            }
            self.gen_asm(
                ir,
                store,
                &mut frame,
                Some(entry),
                exit,
                class_version.clone(),
                i == 0 && first_bridge_fallthrough,
            );
        }

        // aarch64: emit the frame's remaining side-exit handlers as the
        // final outlined island (see `a64_drain_side_exits`; x86 outlines
        // its handlers to the cold page inside its own `gen_asm`). An
        // outline bridge ends in `b exit`, so after a bridge the island
        // cannot be fallen into unless that was an inline callee's `Ret`
        // and went (`elide_last_ret`); with no bridge the last main block
        // decides.
        #[cfg(target_arch = "aarch64")]
        {
            let island_fallthrough = if had_outline_bridges {
                last_bridge_falls
            } else {
                fallthrough_in
            };
            self.a64_drain_side_exits(&mut frame, island_fallthrough);
        }
        // The pending jump tables are the whole unit's, and an inline body
        // ends with its caller's still referencing blocks not yet emitted;
        // the outermost frame patches them all.
        #[cfg(target_arch = "aarch64")]
        if self.inline_ctx.is_empty() {
            self.a64_patch_jump_tables();
            debug_assert!(self.pending_redo_trampolines.is_empty());
            debug_assert!(self.pending_cold_stubs.is_empty());
        }
        #[cfg(not(target_arch = "aarch64"))]
        let _ = (had_outline_bridges, last_bridge_falls);

        if !frame.is_specialized() {
            self.specialized_base = self.specialized_info.len();
        }

        // An inline body is listed as part of its caller's code (and a
        // `finalize` here would meet the caller's unresolved forward
        // branches).
        #[cfg(feature = "emit-asm")]
        if self.startup_flag && self.inline_ctx.is_empty() {
            // Resolve branch displacements so the listing shows real targets
            // (the real `finalize` happens in `jit_compile` / the outer caller).
            self.jit.finalize();
            #[cfg(target_arch = "aarch64")]
            {
                let fid = store[frame.iseq_id].func_id();
                eprintln!("  >>> JIT (aarch64) <{}>", store.func_description(fid));
            }
            let asmir_dump = self.asmir_dump.pop().unwrap_or_default();
            self.dump_disas(store, &asmir_dump);
            eprintln!("  <<<");
        }

        #[cfg(all(feature = "perf", target_arch = "x86_64"))]
        {
            let iseq_id = frame.iseq_id;
            let fid = store[iseq_id].func_id();
            let desc = format!("JIT:<{}>", store.func_description(fid));
            self.perf_info(pair, &desc);
        }
    }
}

impl Codegen {
    ///
    /// emit-asm: note *inst* in the listing of the unit being emitted, at the
    /// position its machine code is about to start (`dump_disas` prints it
    /// right above that code). Called just before the instruction is lowered.
    ///
    #[cfg(feature = "emit-asm")]
    pub(in crate::codegen::jitgen) fn record_asmir(
        &mut self,
        store: &Store,
        iseq_id: ISeqId,
        inst: &AsmInst,
    ) {
        if !self.startup_flag {
            return;
        }
        let kind = match inst {
            AsmInst::BcIndex(bc_pos) => crate::codegen::AsmIrDumpKind::Bc(iseq_id, *bc_pos),
            _ => crate::codegen::AsmIrDumpKind::Inst(inst.dump(store)),
        };
        let entry = crate::codegen::AsmIrDumpEntry {
            page: self.jit.get_page(),
            pos: self.jit.get_current(),
            depth: self.inline_ctx.len(),
            kind,
        };
        if let Some(unit) = self.asmir_dump.last_mut() {
            unit.push(entry);
        }
    }

    ///
    /// Emit the body of the frameless callee *spec_id* in place
    /// (`AsmInst::InlineCall`). The caller has filled the callee's window
    /// (`AbstractState::fill_window`) and saved its live fprs
    /// (`using_fpr`); from here:
    ///
    /// ```text
    ///     <callee body>            Ret -> done, every side exit -> redo
    /// done:
    ///     <restore fprs>
    /// cont:
    ///
    /// redo:  (cold: the x86 cold page, or the next side-exit island on
    ///         aarch64, `Codegen::pending_redo_trampolines`)
    ///     <restore fprs>; jmp deopt
    /// ```
    ///
    /// The body addresses the window as a frame of its own, prologue and
    /// `ret` aside (`LInst::InlineRet`, the `Init` lowering). The native
    /// frame pointer and the LFP stay where they are: the body is emitted
    /// with the frame displacement (`fdisp`) grown by *delta*, and every
    /// frame-pointer-relative access (slots, spill slots, an outer frame's
    /// locals) and every LFP-relative one (the header, `self`, a helper's
    /// `lfp` argument) adds it, so the entry and the exit cost nothing.
    /// Nothing in the body reads the native frame link above the frame
    /// pointer: that is what `frameless_call::eligible` and the frameless
    /// violations keep out of it. A side exit after a side effect does not
    /// come back this way: it makes the window a frame and leaves for the
    /// interpreter (`Self::gen_frameless_materialize`, which does move the
    /// registers to the window first), with *replay* — this frame's state
    /// at the call — to convert this frame by.
    ///
    fn gen_inline_call(
        &mut self,
        store: &Store,
        spec_id: context::SpecializedId,
        delta: i32,
        deopt: DestLabel,
        using_fpr: UsingFpr,
        replay: ChainReplay,
        block_handler: u64,
        lazy_home: Option<i32>,
        class_version: DestLabel,
    ) {
        let (info, root) = self
            .inline_bodies
            .remove(&spec_id)
            .unwrap_or_else(|| panic!("inline body {spec_id:?} was not parked"));
        debug_assert!(info.frameless);
        let func = &store[store[info.iseq_id].func_id()];
        let meta = func.meta().get();
        let block = func.is_block_style();
        let done = self.jit.label();
        let redo = self.jit.label();
        let cont = self.jit.label();
        let level = self.inline_ctx.len() + 1;
        #[cfg(feature = "jit-log")]
        if self.startup_flag {
            eprintln!(
                "  {}>>> frameless {} <{}> delta:{delta}",
                " ".repeat(level * 3),
                if block { "yield" } else { "call" },
                store.func_description(store[info.iseq_id].func_id()),
            );
        }
        self.inline_frame_enter(delta);
        self.inline_ctx.push(InlineCtx {
            done: done.clone(),
            redo: redo.clone(),
            delta,
            using_fpr,
            replay,
            meta,
            block,
            block_handler,
            lazy_home,
        });
        let entry = self.jit.label();
        // `prof`: the body's code, for charging samples in it to the
        // callee (`MONORUBY_PROF_INLINE`).
        #[cfg(feature = "prof")]
        let prof_body = crate::prof::inline_enabled()
            .then(|| (store[info.iseq_id].func_id(), self.code_page_extents()));
        self.gen_machine_code(*info, store, entry, level, class_version, root);
        #[cfg(feature = "prof")]
        if let Some((callee, before)) = prof_body
            && let Some(host) = self.prof_hosts.last().copied()
        {
            crate::prof::on_inline_body(callee, host, before, self.code_page_extents());
        }
        self.inline_ctx.pop();
        self.jit.bind_label(done);
        self.inline_frame_leave(delta);
        self.inline_fpr_restore(using_fpr);
        self.inline_redo_trampoline(redo, delta, using_fpr, &deopt, &cont);
        self.jit.bind_label(cont);
    }
}
