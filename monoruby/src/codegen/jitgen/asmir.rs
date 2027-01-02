use crate::bytecodegen::BinOpK;
use crate::executor::inline::ElementsOp;

use super::*;
use crate::codegen::jitgen::lir::{ConstMiss, ImmediateIsA};

// AsmIR→machine-code lowering. The per-arch backend (`compile`) provides the
// emission primitives + `compile_asmir_arch`; the arch-neutral dispatcher
// (`compile_shared`) owns the shared instruction arms and forwards the rest.
// x86 emits via `monoasm!`, aarch64 via `monoasm_arm64!`; both lower every
// `AsmInst`, so neither bails (see doc/aarch64-jitgen-plan.md).
#[cfg(target_arch = "x86_64")]
#[path = "../arch/x86_64/compile/mod.rs"]
mod compile;
#[cfg(target_arch = "aarch64")]
#[path = "../arch/aarch64/compile/mod.rs"]
mod compile;
mod compile_shared;

pub(super) struct InlineProcedure {
    proc: Box<dyn FnOnce(&mut Codegen, &Store, &SideExitLabels, usize)>,
    /// The code neither writes `SELF_IVAR_BASE` nor calls out
    /// (`AsmIr::inline_keeping_ivar_base`).
    keeps_ivar_base: bool,
}

impl InlineProcedure {
    /// Wrap a context-carrying generator as an `LInst::Inline` payload. Lets the
    /// `compile_asmir` lowering route the not-yet-typed families (specialized
    /// inlined-frame ops, `gen_array_index*`) through the same `LInst::Inline`
    /// escape hatch as the inline-builtin generators, so *every* `AsmInst`
    /// lowers to an `LInst` (the §9a whole-region-buffering prerequisite).
    pub(in crate::codegen::jitgen) fn new(
        f: impl FnOnce(&mut Codegen, &Store, &SideExitLabels, usize) + 'static,
    ) -> Self {
        InlineProcedure {
            proc: Box::new(f),
            keeps_ivar_base: false,
        }
    }
}

impl std::fmt::Debug for InlineProcedure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "InlineProcedure")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct AsmDeopt(usize);

///
/// The facts about `self` a branch carries to its target block, which the
/// block starts with when every way in carries them (`incoming_context`).
///
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct EdgeFacts {
    /// [`SELF_IVAR_BASE`] holds `self`'s heap ivar buffer
    /// ([`AsmIr::self_ivar_base_live`]).
    pub ivar_base: bool,
    /// `self` is proven not frozen ([`AsmIr::self_unfrozen_live`]).
    pub self_unfrozen: bool,
    /// The `self` slot of the frame's inline window holds `self`
    /// ([`AsmIr::window_self_live`]).
    pub window_self: bool,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct AsmError(usize);

/// §20 (B): how an array index reached the `ArrayIndex`/`ArrayIndexAssign`
/// records — a `u16` compile-time immediate, or a runtime `Fixnum` already loaded
/// into the index register (Rsi / x3). The data the old `ir.inline` closures
/// captured, now a plain `Clone` value.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum ArrayIndexKind {
    U16(u16),
    Fixnum,
    /// A runtime `Fixnum` whose range proves it non-negative
    /// (`doc/jit_int_range.md`): no negative-index normalization.
    NonNegFixnum,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct AsmEvict(usize);

pub(crate) struct SideExitLabels {
    labels: Vec<DestLabel>,
    /// Parallel to `labels`: the exit-registry id of each handler, and the
    /// emitter that created the exit. Several entries may name the same
    /// handler (deopt exits are deduplicated), which is exactly why a
    /// branch cannot be identified from here alone — see
    /// [`Codegen::deopt_label`].
    #[cfg(feature = "deopt")]
    exit_id: Vec<u32>,
    #[cfg(feature = "deopt")]
    created_at: Vec<Option<&'static std::panic::Location<'static>>>,
    /// aarch64: parallel to `labels` — the index of each handler in the
    /// frame's `pending_side_exits` accumulator, recorded by `gen_asm` right
    /// after `push`. Lets [`Self::raw_deopt`] note *which* handler a lowering
    /// just referenced.
    #[cfg(target_arch = "aarch64")]
    pending_idx: Vec<usize>,
    /// aarch64: pending indices referenced since the last drain by the
    /// thunk pass (`Codegen::a64_thunk_side_exits`). Interior-mutable
    /// because `raw_deopt` runs under a shared borrow.
    #[cfg(target_arch = "aarch64")]
    touched: std::cell::RefCell<Vec<usize>>,
}

impl SideExitLabels {
    /// aarch64 range-extension support: point entry *idx* at the handler's
    /// thunk-chain successor (see `Codegen::a64_thunk_side_exits`). Index
    /// addressing, not label equality — `DestLabel`'s `PartialEq` compares
    /// the shared `LabelInfo`, under which two distinct unresolved labels
    /// are equal.
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) fn set(&mut self, idx: usize, label: DestLabel) {
        self.labels[idx] = label;
    }

    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) fn len(&self) -> usize {
        self.labels.len()
    }

    fn new() -> Self {
        Self {
            labels: vec![],
            #[cfg(feature = "deopt")]
            exit_id: vec![],
            #[cfg(feature = "deopt")]
            created_at: vec![],
            #[cfg(target_arch = "aarch64")]
            pending_idx: vec![],
            #[cfg(target_arch = "aarch64")]
            touched: std::cell::RefCell::new(vec![]),
        }
    }

    fn push(
        &mut self,
        label: DestLabel,
        #[cfg(feature = "deopt")] exit_id: u32,
        #[cfg(feature = "deopt")] created_at: Option<&'static std::panic::Location<'static>>,
    ) {
        self.labels.push(label);
        #[cfg(feature = "deopt")]
        {
            self.exit_id.push(exit_id);
            self.created_at.push(created_at);
        }
    }

    ///
    /// The raw handler label for a deopt index.
    ///
    /// Private on purpose: everything in the JIT body reaches a deopt
    /// handler through [`Codegen::deopt_label`], which under `deopt`
    /// interposes a trampoline that records *which* branch was taken.
    /// There is deliberately no `Index<AsmDeopt>` impl — its absence is
    /// what makes a new guard fail to compile until it declares a
    /// [`DeoptCause`].
    ///
    pub(crate) fn raw_deopt(&self, index: AsmDeopt) -> &DestLabel {
        #[cfg(target_arch = "aarch64")]
        self.note_touched(index.0);
        &self.labels[index.0]
    }

    /// aarch64: a lowering referenced entry *idx*; remember its handler for
    /// the thunk pass — unless the entry is a [`SideExit::Branch`], which
    /// has no handler (sentinel `usize::MAX`).
    #[cfg(target_arch = "aarch64")]
    fn note_touched(&self, idx: usize) {
        let pending = self.pending_idx[idx];
        if pending != usize::MAX {
            self.touched.borrow_mut().push(pending);
        }
    }

    /// aarch64: record the accumulator index of the handler just pushed —
    /// see the `pending_idx` field.
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) fn note_pending_idx(&mut self, idx: usize) {
        self.pending_idx.push(idx);
        debug_assert_eq!(self.pending_idx.len(), self.labels.len());
    }

    /// aarch64: drain the handler indices referenced since the last call.
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) fn take_touched(&self) -> Vec<usize> {
        std::mem::take(&mut *self.touched.borrow_mut())
    }

    #[cfg(feature = "deopt")]
    pub(crate) fn deopt_meta(
        &self,
        index: AsmDeopt,
    ) -> (u32, Option<&'static std::panic::Location<'static>>) {
        (self.exit_id[index.0], self.created_at[index.0])
    }
}

impl std::ops::Index<AsmError> for SideExitLabels {
    type Output = DestLabel;

    fn index(&self, index: AsmError) -> &Self::Output {
        // Every fetch is a (potential) reference — record it for the
        // aarch64 thunk pass, like `raw_deopt`.
        #[cfg(target_arch = "aarch64")]
        self.note_touched(index.0);
        &self.labels[index.0]
    }
}

impl std::ops::Index<AsmEvict> for SideExitLabels {
    type Output = DestLabel;

    fn index(&self, index: AsmEvict) -> &Self::Output {
        #[cfg(target_arch = "aarch64")]
        self.note_touched(index.0);
        &self.labels[index.0]
    }
}

#[derive(Debug)]
pub(crate) struct AsmIr {
    codegen_mode: bool,
    inst: Vec<AsmInst>,
    side_exit: Vec<SideExit>,
    /// Parallel to `side_exit`: where each exit was created, captured by
    /// the `#[track_caller]` constructors. Kept in lockstep with
    /// `side_exit` (including on `restore`) so an index is valid for both.
    #[cfg(feature = "deopt")]
    created_at: Vec<Option<&'static std::panic::Location<'static>>>,
    /// Set when this IR has emitted at least one deopt-able side exit
    /// (via [`Self::new_deopt`] / [`Self::new_deopt_with_pc`]). Read by
    /// the enclosing frame to taint any `ReturnValue::Const` it would
    /// otherwise propagate to its caller — see
    /// `JitStackFrame::had_deopt`.
    had_deopt: bool,
    /// K1: set by the forwarding consumer when it routed the
    /// trampoline's deferred literal keywords straight from the caller's
    /// kw window (`kw_forward_route`).
    kw_routed: bool,
    /// K1 veto: a forwarding consume in a keyword-deferring trampoline
    /// frame that is NOT source-routed (it reads `f`'s `**kwrest` as a
    /// real `Hash`: array-path / helper / generic / native callee). The
    /// producer skips building the Hash only when
    /// `kw_routed && !kw_vetoed`.
    kw_vetoed: bool,
    /// How many suspended frames every interpreter-resuming side exit built
    /// through this IR converts after its write-back (`doc/chain_deopt.md`
    /// §5 step 4 / §6); `0` = no escalation. It is this frame's depth in the
    /// compilation, so the walk covers the unit's own frames and stops.
    /// Stamped once from [`JitContext::chain_deopt_frames`] so the side-exit
    /// constructors are the single consultation point.
    chain_frames: u32,
    /// This IR belongs to a frameless specialized callee (see
    /// `AsmInfo::frameless`). A side exit of it either re-executes the
    /// whole call (a *redo*, while the callee has done nothing observable)
    /// or makes the callee's window a real frame and resumes the callee in
    /// the interpreter (a *materializing* exit, after a side effect); the
    /// constructors below decide which, and carry a write-back that covers
    /// the window's unwritten slots.
    frameless: bool,
    /// Set when something was compiled here that a frameless callee cannot
    /// run: an eviction point, a safepoint poll, an error exit of a path
    /// that can run Ruby code, or a call that needs a frame of its own. The
    /// frame's compile is then abandoned and the call site falls back to an
    /// ordinary specialized call. Sticky across `save` / `restore`: a
    /// rolled-back attempt only makes the verdict more conservative.
    frameless_violation: bool,
    /// While `Some`, every deopt exit created through this IR is a
    /// [`SideExit::Branch`] to this label instead (see there). Set and
    /// cleared explicitly around a dispatch arm's generator by
    /// [`Self::redirect_deopts`] / [`Self::end_deopt_redirect`]; not part
    /// of `save` / `restore`.
    deopt_redirect: Option<JitLabel>,
    /// While `Some`, every deopt exit created here is a counter-gated
    /// `RecompileDeoptimize` with this reason and target instead of a plain
    /// `Deoptimize` — the `IntegerOverflow` conversion of a fixnum
    /// arithmetic site's exits (`compile_binary` step 4). Scoped like
    /// `deopt_redirect`, which takes precedence.
    deopt_recompile: Option<(RecompileReason, RecompileTarget)>,
    /// What rdi and rax (in that order, see [`TRACKED_REGS`]) are known to
    /// hold at the end of the stream: set by a GP load of a slot into the
    /// register or a store of the register to a slot's home, and valid only
    /// while `inst.len()` still equals its `len` — any other instruction may
    /// clobber the register, and a `Label` may be reached with something
    /// else in it. Source-position records (`BcIndex`) emit no code and keep
    /// both; class tests on rdi keep rdi (they fall through with it
    /// untouched). Lets [`AbstractFrame::load`] skip re-loading the receiver
    /// a call site's guard has just loaded (the inline generators load it
    /// again), and a `ret` skip re-loading a result just stored from rax.
    reg_holds: [Option<RegHolds>; 2],
    /// [`SELF_IVAR_BASE`] holds the buffer of `self`'s heap ivar table while
    /// this equals `inst.len()`: set by [`Self::self_ivar_base`], carried
    /// across the instructions [`keeps_self_ivar_base`] admits, and dropped
    /// by any other.
    ivar_base_at: Option<usize>,
    /// `self` is proven not frozen while this equals `inst.len()`: set
    /// where a frozen guard on `self` passed (or a block is reached only
    /// with the proof, [`Self::assume_self_unfrozen`]), carried across the
    /// same instructions as [`Self::ivar_base_at`] — which run no Ruby
    /// code and reach no safepoint, so nothing can `freeze` it — and
    /// dropped by any other.
    self_unfrozen_at: Option<usize>,
    /// The `self` slot of this frame's inline window (the callee's slot 0,
    /// [`AsmInst::InlineCall`]) holds this frame's `self` while this
    /// equals `inst.len()`: set where a frameless call on `self` stored it
    /// there (`AbstractState::fill_window`), carried across the
    /// instructions [`keeps_self_ivar_base`] admits — none of them writes
    /// the window — and across an `InlineCall`, whose body never writes
    /// its own `self` slot (every frameless call of a frame uses the same
    /// window, `JitContext::inline_window_delta`, and a nested one's
    /// window lies below the callee's frame), and dropped by any other. A
    /// following frameless call on `self` then leaves the slot as it is.
    window_self_at: Option<usize>,
    /// See [`Self::entry_rdi_used`].
    entry_rdi_used: std::cell::Cell<bool>,
    /// A bytecode pointer of the unit being compiled, written into the base
    /// register ahead of the instructions that read it as a pc (x86-64
    /// only, see [`AsmInst::ReleaseSelfIVarBase`]).
    ivar_base_release_pc: BytecodePtr,
}

/// The register that caches the buffer of `self`'s heap ivar table: `r13`
/// on x86-64, `x24` on aarch64 (see `GP::a64`). Both are callee-saved in the
/// C ABI and saved by every invoker, and JIT code touches them only in call
/// sequences, which end a cached run.
pub(super) const SELF_IVAR_BASE: GP = GP::R13;

///
/// Whether [`SELF_IVAR_BASE`] still holds `self`'s heap ivar buffer after
/// *inst*: the instruction neither writes the register nor can reach code
/// that grows an ivar table (`RValue::set_ivar_by_ivarid` /
/// `RValue::extend_ivar`) — no Ruby code, no GVL release, no `set_ivar`
/// slow path. Calls into Rust helpers (Float boxing, the write barrier, an
/// integer helper) are fine: they preserve callee-saved registers, and the
/// collector never moves or reallocates an ivar table. Anything not listed
/// ends the run, which only costs a reload.
///
fn keeps_self_ivar_base(inst: &AsmInst) -> bool {
    matches!(
        inst,
        AsmInst::BcIndex(_)
            | AsmInst::Cover(..)
            | AsmInst::RegToStack(..)
            | AsmInst::StackToReg(..)
            | AsmInst::LitToReg(..)
            | AsmInst::LitToStack(..)
            | AsmInst::RegMove(..)
            | AsmInst::FprMove(..)
            | AsmInst::FprSwap(..)
            | AsmInst::FloatBinOp { .. }
            | AsmInst::FloatBinOpImm { .. }
            | AsmInst::FloatUnOp { .. }
            | AsmInst::F64ToFpr(..)
            | AsmInst::I64ToBoth(..)
            | AsmInst::FprToStack(..)
            | AsmInst::FixnumToFpr(..)
            | AsmInst::FloatToFpr(..)
            | AsmInst::NumericToFpr(..)
            | AsmInst::GuardClass(..)
            | AsmInst::GuardClassIn(..)
            | AsmInst::GuardNativeTarget { .. }
            | AsmInst::GuardFrozen { .. }
            | AsmInst::LoadIVarInline { .. }
            | AsmInst::StoreIVarInline { .. }
            | AsmInst::IvarTyCheck { .. }
            | AsmInst::IvarUnset { .. }
            | AsmInst::LoadSelfIVarBase
            | AsmInst::LoadSelfIVarHeap { .. }
            | AsmInst::StoreSelfIVarHeap { .. }
            | AsmInst::IntegerBinOpReg { .. }
            | AsmInst::IntegerBinOpImm { .. }
            | AsmInst::IntegerDouble { .. }
            | AsmInst::IntegerCmpReg { .. }
            | AsmInst::IntegerCmpImm { .. }
            | AsmInst::FloatCmp { .. }
            | AsmInst::FloatCmpImm { .. }
            | AsmInst::FloatCmp3 { .. }
            | AsmInst::CmpFlags { .. }
            | AsmInst::CmpImmFlags { .. }
            | AsmInst::TestBitFlags { .. }
            | AsmInst::FloatCmpFlags { .. }
            | AsmInst::FloatCmpFlagsImm { .. }
            | AsmInst::FixnumNeg { .. }
            | AsmInst::FixnumBitNot { .. }
            // Branches leave the register alone on both paths (a cold
            // side's stub uses rax, rdi and rsi / x9-x12 only); where they
            // go, the target block decides (`BranchEntry::ivar_base`).
            | AsmInst::CondBr(..)
            | AsmInst::NilBr(..)
            | AsmInst::Br(..)
            | AsmInst::CheckLocal(..)
            | AsmInst::BrFlags { .. }
            | AsmInst::ColdBranch { .. }
            // A frameless callee's `Ret` jumps to its call's continuation
            // (`InlineCall`'s return hand-over, `ReturnEdge::ivar_base`).
            | AsmInst::Ret
            // Element read: in place, or nil (no call).
            | AsmInst::ArrayIndex { .. }
            | AsmInst::GuardClassVersionSpecialized { .. }
            | AsmInst::GuardProcCall(..)
            | AsmInst::U64ToStack(..)
            // A method's entry: only a frameless callee on its caller's
            // `self` starts with the base (`InlineCall`'s entry
            // hand-over); its `Preparation`, when it is not covered by the
            // caller's, reloads the base after the check, which may grow
            // the table (see its lowering). Neither touches the register
            // otherwise.
            | AsmInst::Init { .. }
            | AsmInst::Preparation
            | AsmInst::BoolBinOp { .. }
            // Element write: in place, or `set_array_integer_index` (grows
            // the Array or raises; no Ruby code).
            | AsmInst::ArrayIndexAssign { .. }
            // Spills of the xmm registers around a call.
            | AsmInst::FprSave(..)
            | AsmInst::FprRestore(..)
            // Version guards: their miss paths salvage or recompile in Rust
            // (callee-saved registers survive) and resume here or leave.
            | AsmInst::GuardClassVersion { .. }
            | AsmInst::GuardConstVersion { .. }
            | AsmInst::GuardConstVersionSpecialized { .. }
            // Tests of rax that leave the unit.
            | AsmInst::HandleError(..)
            | AsmInst::DeoptIfNull(..)
            // Field loads into a scratch register.
            | AsmInst::LoadFieldToReg { .. }
            | AsmInst::BoolFieldToReg { .. }
            | AsmInst::ArrayLenFixnum { .. }
    ) || matches!(inst, AsmInst::Inline(p) if p.keeps_ivar_base)
}

/// A point of an [`AsmIr`] to go back to ([`AsmIr::save`] /
/// [`AsmIr::restore`]).
#[derive(Debug, Clone, Copy)]
pub(super) struct IrSave {
    inst: usize,
    side_exit: usize,
    codegen_mode: bool,
    had_deopt: bool,
    kw_routed: bool,
    kw_vetoed: bool,
    reg_holds: [Option<RegHolds>; 2],
    ivar_base_at: Option<usize>,
    self_unfrozen_at: Option<usize>,
    window_self_at: Option<usize>,
}

/// The registers [`AsmIr::reg_holds`] tracks.
const TRACKED_REGS: [GP; 2] = [GP::Rdi, GP::Rax];

/// See [`AsmIr::reg_holds`].
#[derive(Debug, Clone, Copy, PartialEq)]
struct RegHolds {
    slot: SlotId,
    src: GpSrc,
    len: usize,
    /// Noted by a frameless body's entry, which counts on the caller
    /// having left `self` in rdi ([`AsmIr::entry_rdi_used`]).
    entry: bool,
}

/// Where a GP load of a slot took its value from. Two loads of the same slot
/// with no instruction between them read the same value only if they read
/// it from the same place: an abstract-only transition in between (say a
/// slot that became a known constant) shows up as a different source.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(in crate::codegen::jitgen) enum GpSrc {
    /// The slot's stack home (including a boxed `F` written back there).
    Home,
    /// A register the slot is resident in.
    Reg(GP),
    /// A compile-time constant.
    Lit(Value),
}

impl std::ops::Index<AsmEvict> for AsmIr {
    type Output = SideExit;

    fn index(&self, index: AsmEvict) -> &Self::Output {
        &self.side_exit[index.0]
    }
}

/// Codegen mode only: the analysis pass keeps no exit table
/// (`AsmIr::new_label`).
impl std::ops::IndexMut<AsmEvict> for AsmIr {
    fn index_mut(&mut self, index: AsmEvict) -> &mut Self::Output {
        &mut self.side_exit[index.0]
    }
}

// private interface
impl AsmIr {
    #[cfg_attr(feature = "deopt", track_caller)]
    fn new_label(&mut self, side_exit: SideExit) -> usize {
        if !self.codegen_mode {
            // The analysis pass emits nothing, so its exits are never
            // read. It keeps the facts the walk reads off them
            // (`had_deopt`, `frameless_violation`, set by the callers) and
            // leaves the table empty: every handle is `0`, and nothing may
            // index the table with one (`immediate_evict`).
            return 0;
        }
        let label = self.side_exit.len();
        self.side_exit.push(side_exit);
        #[cfg(feature = "deopt")]
        self.created_at.push(Some(std::panic::Location::caller()));
        label
    }
}

// public interface
impl AsmIr {
    pub(super) fn new(ctx: &JitContext) -> Self {
        Self {
            codegen_mode: ctx.codegen_mode(),
            inst: vec![],
            side_exit: vec![],
            #[cfg(feature = "deopt")]
            created_at: vec![],
            had_deopt: false,
            kw_routed: false,
            kw_vetoed: false,
            chain_frames: ctx.chain_deopt_frames(),
            frameless: ctx.in_frameless_frame(),
            frameless_violation: false,
            deopt_redirect: None,
            deopt_recompile: None,
            reg_holds: [None; 2],
            ivar_base_at: None,
            self_unfrozen_at: None,
            window_self_at: None,
            entry_rdi_used: std::cell::Cell::new(false),
            ivar_base_release_pc: ctx.get_pc(BcIndex::from(0)),
        }
    }

    ///
    /// Until [`Self::end_deopt_redirect`], every deopt exit created here
    /// (`new_deopt`, `new_deopt_with_pc`, `deopt_from_point`) becomes a
    /// branch to *label* — see [`SideExit::Branch`]. Recompiling, poll and
    /// error exits are not redirected.
    ///
    /// The caller guarantees that nothing emitted under the redirect has an
    /// observable effect before its exits: a value loaded into a scratch
    /// register, a resident written back to its own home, a guard, an
    /// arithmetic check — never a call, a store into an object or a slot
    /// definition the branch target's state does not know about.
    ///
    pub(super) fn redirect_deopts(&mut self, label: JitLabel) {
        debug_assert!(self.deopt_redirect.is_none());
        self.deopt_redirect = Some(label);
    }

    /// Whether a [`redirect_deopts`](Self::redirect_deopts) is in force.
    pub(super) fn deopts_redirected(&self) -> bool {
        self.deopt_redirect.is_some()
    }

    pub(super) fn end_deopt_redirect(&mut self) {
        self.deopt_redirect = None;
    }

    ///
    /// Until [`Self::end_deopt_recompile`], every deopt exit created here
    /// (`new_deopt`, `new_deopt_with_pc`, `deopt_from_point`) is a
    /// counter-gated recompile of *target* for *reason* — see the
    /// `deopt_recompile` field. A redirect in force wins.
    ///
    pub(super) fn recompile_deopts(&mut self, reason: RecompileReason, target: RecompileTarget) {
        debug_assert!(self.deopt_recompile.is_none());
        self.deopt_recompile = Some((reason, target));
    }

    pub(super) fn end_deopt_recompile(&mut self) {
        self.deopt_recompile = None;
    }

    pub(super) fn frameless_violation(&self) -> bool {
        self.frameless_violation
    }

    ///
    /// Record that this frameless callee compiled something it cannot run
    /// without a frame. A no-op outside a frameless frame.
    ///
    pub(super) fn set_frameless_violation(&mut self) {
        if self.frameless {
            self.frameless_violation = true;
        }
    }

    ///
    /// Does a deopt exit of this frame materialize the callee's frame?
    /// Re-executing the call from its start (a redo) is only sound while
    /// the callee has done nothing observable yet (`side_effect_guard`);
    /// after that the exit has to resume the callee where it is, in a frame
    /// of its own (`LSideExitKind::Materialize`). Always `false` outside a
    /// frameless frame.
    ///
    fn materializes(&self, side_effect_free: bool) -> bool {
        self.frameless && !side_effect_free
    }

    ///
    /// The write-back of a side exit of this frame. A frameless callee's
    /// window was never nil-filled (the `Init` lowering skips it), so an
    /// exit that makes the window a frame must also write `nil` into every
    /// slot the state holds nothing for, or the interpreter and the
    /// collector would read whatever the window held before. A framed body
    /// needs none of that: its prologue filled the slots.
    ///
    /// Empty in the analysis pass, which builds no side exit
    /// (`new_label`).
    ///
    pub(crate) fn exit_write_back(&self, state: &AbstractFrame) -> WriteBack {
        if !self.codegen_mode {
            return WriteBack::empty();
        }
        if self.frameless {
            state.get_write_back_with_void()
        } else {
            state.get_write_back()
        }
    }

    ///
    /// [`AbstractFrame::get_write_back`], for an exit that never makes a
    /// frameless window a frame. Empty in the analysis pass, like
    /// [`Self::exit_write_back`].
    ///
    /// This frame's depth in the compilation unit (`chain_frames`).
    pub(crate) fn chain_frames(&self) -> u32 {
        self.chain_frames
    }

    pub(crate) fn plain_write_back(&self, state: &AbstractFrame) -> WriteBack {
        if self.codegen_mode {
            state.get_write_back()
        } else {
            WriteBack::empty()
        }
    }

    ///
    /// [`AbstractFrame::get_gc_write_back`]; empty in the analysis pass.
    ///
    pub(crate) fn gc_write_back(&self, state: &AbstractFrame) -> WriteBack {
        if self.codegen_mode {
            state.get_gc_write_back()
        } else {
            WriteBack::empty()
        }
    }

    fn tracked_index(reg: GP) -> Option<usize> {
        TRACKED_REGS.iter().position(|&r| r == reg)
    }

    ///
    /// Does *reg* (rdi or rax) already hold *slot*, read from *src*, at this
    /// point of the stream? Only ever true in codegen mode.
    ///
    pub(in crate::codegen::jitgen) fn reg_holds(&self, reg: GP, slot: SlotId, src: GpSrc) -> bool {
        self.codegen_mode
            && Self::tracked_index(reg).is_some_and(|i| match self.reg_holds[i] {
                Some(h) if h.slot == slot && h.src == src && h.len == self.inst.len() => {
                    if h.entry {
                        self.entry_rdi_used.set(true);
                    }
                    true
                }
                _ => false,
            })
    }

    ///
    /// The rdi hold just noted is the one a frameless body's entry has
    /// from its caller (`fill_window`): a load it saves makes the caller
    /// load `self` into rdi ([`Self::entry_rdi_used`]).
    ///
    pub(in crate::codegen::jitgen) fn mark_entry_rdi(&mut self) {
        let len = self.inst.len();
        if let Some(h) = &mut self.reg_holds[0]
            && h.len == len
        {
            h.entry = true;
        }
    }

    ///
    /// Did this IR rely on rdi holding `self` at a frameless body's entry
    /// (a load of `self` skipped on the strength of [`Self::mark_entry_rdi`])?
    /// When no IR of the body did, its caller need not load rdi for it.
    ///
    pub(in crate::codegen::jitgen) fn entry_rdi_used(&self) -> bool {
        self.entry_rdi_used.get()
    }

    ///
    /// Record that *reg* holds *slot* (read from *src*) at this point of the
    /// stream — right after loading or storing it, or right after a `Label`
    /// every incoming edge of which has it there. A no-op for a register
    /// that is not tracked.
    ///
    pub(in crate::codegen::jitgen) fn set_reg_holds(&mut self, reg: GP, slot: SlotId, src: GpSrc) {
        if self.codegen_mode
            && let Some(i) = Self::tracked_index(reg)
        {
            self.reg_holds[i] = Some(RegHolds {
                slot,
                src,
                len: self.inst.len(),
                entry: false,
            });
        }
    }

    /// Whether this IR is in codegen mode (vs the analysis pre-pass). The
    /// transfer/eviction emit wrappers ([`Self::spill`] / [`Self::fp_xfer`] /
    /// [`Self::gp_load`] / [`Self::fpr_load`] / [`Self::fpr_fixnum_load`]) skip
    /// emission when this is `false`: the analysis pass discards its `AsmIr`, and
    /// skipping stops the dead `side_exit` growth a guarded record's
    /// `deopt_from_point` would otherwise cause (doc §9 step 2 / §10).
    pub(in crate::codegen::jitgen) fn codegen_mode(&self) -> bool {
        self.codegen_mode
    }

    pub(super) fn had_deopt(&self) -> bool {
        self.had_deopt
    }

    ///
    /// Record that this frame can deopt, without materializing a side exit.
    ///
    /// Only for the analysis pass. A guarded transfer record is not emitted
    /// there (see [`Self::codegen_mode`]), so the `deopt_from_point` that
    /// would have set the flag never runs — and the flag is not merely
    /// bookkeeping for the emitted code: `specialized_iseq` reads it to
    /// decide whether a block-passing call may keep this frame's constants.
    /// Left unset, the analysis pass predicts a kept constant that the real
    /// pass gives up, and the loop-entry target it produces then disagrees
    /// with the back edge the real pass actually reaches.
    ///
    pub(in crate::codegen::jitgen) fn note_analysis_deopt(&mut self) {
        debug_assert!(!self.codegen_mode);
        self.had_deopt = true;
    }

    pub(super) fn kw_routed(&self) -> bool {
        self.kw_routed
    }

    pub(super) fn set_kw_routed(&mut self) {
        self.kw_routed = true;
    }

    pub(super) fn kw_vetoed(&self) -> bool {
        self.kw_vetoed
    }

    pub(super) fn set_kw_vetoed(&mut self) {
        self.kw_vetoed = true;
    }

    pub(super) fn push(&mut self, inst: AsmInst) {
        if self.codegen_mode {
            // These hand the base register on as a pc: give them one, as
            // whatever ran before (possibly a cached run, possibly in an
            // earlier block) may have left a buffer pointer there.
            if matches!(
                inst,
                AsmInst::Yield { .. } | AsmInst::ClassDef { .. } | AsmInst::SingletonClassDef { .. }
            ) {
                self.push(AsmInst::ReleaseSelfIVarBase {
                    pc: self.ivar_base_release_pc,
                });
            }
            // A source-position record emits no code. A class test on rdi
            // leaves it as it was on the fall-through path (both backends
            // test or compare it in place, using scratch registers), so what
            // rdi held before still holds after.
            let (keeps_rdi, keeps_rax) = match inst {
                AsmInst::BcIndex(_) => (true, true),
                AsmInst::GuardClass(GP::Rdi, ..)
                | AsmInst::GuardClassIn(GP::Rdi, ..)
                | AsmInst::BrClassNe(GP::Rdi, ..)
                | AsmInst::BrClassNotIn(GP::Rdi, ..)
                | AsmInst::ClassInToBool(GP::Rdi, ..)
                | AsmInst::GuardNativeTarget { .. } => (true, false),
                // An inline ivar access addresses through rdi and writes
                // only its destination (and scratch other than rdi); a
                // store's write barrier may call out, which does not.
                AsmInst::LoadIVarInline { dst, .. } if dst != GP::Rdi => (true, false),
                AsmInst::StoreIVarInline { wb: false, .. } => (true, false),
                // The cached-base ivar accesses address through the base
                // register only.
                AsmInst::LoadSelfIVarHeap { dst, .. } if dst != GP::Rdi => (true, false),
                AsmInst::StoreSelfIVarHeap { wb: false, .. } => (true, false),
                AsmInst::LoadSelfIVarBase | AsmInst::ReleaseSelfIVarBase { .. } => (true, true),
                AsmInst::IvarTyCheck { .. } | AsmInst::IvarUnset { .. } => (true, true),
                _ => (false, false),
            };
            let len = self.inst.len();
            let keeps = keeps_self_ivar_base(&inst);
            let keeps_base = keeps && self.ivar_base_at == Some(len);
            let keeps_unfrozen = keeps && self.self_unfrozen_at == Some(len);
            let keeps_window_self = (keeps || matches!(inst, AsmInst::InlineCall { .. }))
                && self.window_self_at == Some(len);
            self.inst.push(inst);
            if keeps_base {
                self.ivar_base_at = Some(len + 1);
            }
            if keeps_unfrozen {
                self.self_unfrozen_at = Some(len + 1);
            }
            if keeps_window_self {
                self.window_self_at = Some(len + 1);
            }
            for (holds, keeps) in self.reg_holds.iter_mut().zip([keeps_rdi, keeps_rax]) {
                if let Some(h) = holds
                    && keeps
                    && h.len == len
                {
                    h.len += 1;
                }
            }
        }
    }

    /// Number of `AsmInst`s in the stream — the frame-size estimate the
    /// aarch64 branch-relaxation decision reads (`Codegen::far_branch_mode`),
    /// and the size the unit's recompile budget scales with.
    pub(super) fn inst_len(&self) -> usize {
        self.inst.len()
    }

    /// See [`AsmInfo::shrink`](super::context::AsmInfo::shrink).
    pub(super) fn shrink(&mut self) {
        self.inst.shrink_to_fit();
        self.side_exit.shrink_to_fit();
    }

    pub(super) fn inst_iter_mut(&mut self) -> std::slice::IterMut<'_, AsmInst> {
        self.inst.iter_mut()
    }

    pub(super) fn inst_iter(&self) -> std::slice::Iter<'_, AsmInst> {
        self.inst.iter()
    }

    ///
    /// §21 — the record-stream optimization seam (Path 2).
    ///
    /// `inst` *is* the ordered, replayable instruction stream: handlers build it
    /// during the analysis/codegen walk (`traceir_to_asmir`) and
    /// `gen_machine_code` replays it afterwards to emit machine code
    /// (`compile_asmir` per `AsmInst`). This method is the arch-neutral layer
    /// boundary where optimization passes over that typed stream belong — run
    /// once per block (and per bridge) between AsmIR construction and emission.
    /// `inst` is private to this module, so passes live here.
    ///
    /// Dropping instructions is sound: branch targets are *labels* (`JitLabel`)
    /// and deopt targets index the `side_exit` vec (`AsmEvict`/`AsmDeopt`),
    /// never `inst` positions, so a removal cannot perturb control-flow or
    /// deopt resolution.
    ///
    /// **Pass 1 — self-move elimination.** A `RegMove`/`FprMove` whose source
    /// and destination coincide is a no-op (see [`AsmInst::is_self_move`]).
    /// Returns the number of instructions removed (instrumentation for the
    /// `jit-log` feature, which confirms the seam fires).
    ///
    pub(super) fn optimize_peephole(&mut self) -> usize {
        let before = self.inst.len();
        self.inst.retain(|inst| !inst.is_self_move());
        self.ivar_base_at = None;
        self.self_unfrozen_at = None;
        self.window_self_at = None;
        before - self.inst.len()
    }

    pub(super) fn is_empty(&self) -> bool {
        self.inst.is_empty()
    }

    ///
    /// Does this block's instruction stream end with an unconditional
    /// terminator (so the code physically following it is not reached by
    /// fall-through)? See [`AsmInst::is_unconditional_terminator`]; the
    /// answer is conservative (an empty stream, or one ending in any
    /// non-terminator, is treated as fall-through).
    ///
    pub(super) fn ends_unconditionally(&self) -> bool {
        self.inst
            .last()
            .is_some_and(AsmInst::is_unconditional_terminator)
    }

    ///
    /// The target of the unconditional branch this block ends with, if it
    /// ends with one.
    ///
    pub(super) fn trailing_br(&self) -> Option<JitLabel> {
        match self.inst.last() {
            Some(AsmInst::Br(label)) => Some(*label),
            _ => None,
        }
    }

    ///
    /// Drop the unconditional branch this block ends with (`trailing_br`):
    /// its target is laid down right after the block, so the fall-through
    /// reaches it.
    ///
    pub(super) fn pop_trailing_br(&mut self) {
        debug_assert!(matches!(self.inst.last(), Some(AsmInst::Br(_))));
        self.inst.pop();
        self.ivar_base_at = None;
        self.self_unfrozen_at = None;
        self.window_self_at = None;
    }

    ///
    /// Whether this IR (a return segment) emits nothing but its `Ret`.
    ///
    pub(super) fn is_bare_ret(&self) -> bool {
        matches!(self.inst.last(), Some(AsmInst::Ret))
            && self.inst[..self.inst.len() - 1]
                .iter()
                .all(|i| matches!(i, AsmInst::BcIndex(_)))
    }

    ///
    /// Turn every branch to one of *segs* — return segments that are a
    /// bare `Ret` (`JitContext::build_return_segments`) — into the `Ret`
    /// itself.
    ///
    pub(super) fn thread_bare_returns(&mut self, segs: &[JitLabel]) {
        for inst in self.inst.iter_mut() {
            if let AsmInst::Br(l) = inst
                && segs.contains(l)
            {
                *inst = AsmInst::Ret;
            }
        }
    }

    pub(super) fn ends_with_ret(&self) -> bool {
        matches!(self.inst.last(), Some(AsmInst::Ret))
    }

    ///
    /// Drop the `Ret` this block ends with: in an inline callee it is a
    /// branch to the `InlineCall`'s continuation, which is laid down right
    /// after the block.
    ///
    pub(super) fn pop_trailing_ret(&mut self) {
        debug_assert!(self.ends_with_ret());
        self.inst.pop();
        self.ivar_base_at = None;
        self.self_unfrozen_at = None;
        self.window_self_at = None;
    }

    ///
    /// If this block's whole body is a label, optional source-position
    /// markers, and a single trailing `Deopt` (e.g. a loop's natural exit
    /// block, which only deopts to the interpreter), return the block label
    /// and the deopt. Such a block is a pure indirection to its deopt handler,
    /// so the aarch64 backend emits the deopt inline at the block label rather
    /// than laying a cold handler and branching to it — letting predecessors
    /// land straight on the deopt code. `BcIndex` markers emit no machine code
    /// (they only feed the perf/emit-asm source map) and are ignored here.
    ///
    /// aarch64-only: x86 lays deopt handlers on the cold page and has no
    /// inline-handler indirection to collapse.
    ///
    #[cfg(target_arch = "aarch64")]
    pub(super) fn as_pure_deopt(&self) -> Option<(JitLabel, AsmDeopt)> {
        let (first, rest) = self.inst.split_first()?;
        let AsmInst::Label(bb) = first else {
            return None;
        };
        let (last, middle) = rest.split_last()?;
        let AsmInst::Deopt(deopt) = last else {
            return None;
        };
        middle
            .iter()
            .all(|i| matches!(i, AsmInst::BcIndex(_)))
            .then_some((*bb, *deopt))
    }

    ///
    /// The single `SideExit` of a pure-deopt block (see [`Self::as_pure_deopt`])
    /// when it is a plain `Deoptimize(pc, write_back)` and the block's only side
    /// exit, returned as `(pc, write_back)`. `None` otherwise (e.g. an evict /
    /// recompile-deopt, or extra side exits), so callers fall back to the
    /// ordinary cold-handler path. aarch64-only (see [`Self::as_pure_deopt`]).
    ///
    #[cfg(target_arch = "aarch64")]
    pub(super) fn pure_deopt_target(
        &self,
        deopt: AsmDeopt,
    ) -> Option<(BytecodePtr, &WriteBack, u32)> {
        if self.side_exit.len() == 1
            && let SideExit::Deoptimize(pc, wb, chain, false) = &self.side_exit[deopt.0]
        {
            Some((*pc, wb, *chain))
        } else {
            None
        }
    }

    pub(super) fn save(&mut self) -> IrSave {
        IrSave {
            inst: self.inst.len(),
            side_exit: self.side_exit.len(),
            codegen_mode: self.codegen_mode,
            had_deopt: self.had_deopt,
            kw_routed: self.kw_routed,
            kw_vetoed: self.kw_vetoed,
            reg_holds: self.reg_holds,
            ivar_base_at: self.ivar_base_at,
            self_unfrozen_at: self.self_unfrozen_at,
            window_self_at: self.window_self_at,
        }
    }

    ///
    /// Take the stream back to [`Self::save`]. What the run trackers
    /// (`reg_holds`, the ivar base, the unfrozen `self`, the window
    /// `self`) knew there holds again, since the code after it is gone.
    ///
    pub(super) fn restore(&mut self, save: IrSave) {
        let IrSave {
            inst,
            side_exit,
            codegen_mode,
            had_deopt,
            kw_routed,
            kw_vetoed,
            reg_holds,
            ivar_base_at,
            self_unfrozen_at,
            window_self_at,
        } = save;
        self.inst.truncate(inst);
        self.reg_holds = reg_holds;
        self.ivar_base_at = ivar_base_at;
        self.self_unfrozen_at = self_unfrozen_at;
        self.window_self_at = window_self_at;
        self.side_exit.truncate(side_exit);
        #[cfg(feature = "deopt")]
        self.created_at.truncate(side_exit);
        self.codegen_mode = codegen_mode;
        self.had_deopt = had_deopt;
        self.kw_routed = kw_routed;
        self.kw_vetoed = kw_vetoed;
    }

    pub(crate) fn new_evict(&mut self) -> AsmEvict {
        self.set_frameless_violation();
        let i = self.new_label(SideExit::Evict(None));
        AsmEvict(i)
    }

    /// [`Self::new_evict`] for a call that is no frameless violation: a
    /// leaf builtin (`globals::LeafCall`), which the chain walk never
    /// finds suspended.
    pub(crate) fn new_evict_leaf(&mut self) -> AsmEvict {
        let i = self.new_label(SideExit::Evict(None));
        AsmEvict(i)
    }

    /// The exit a safepoint poll takes when its body was evicted by a
    /// basic-op redefinition while the frame sat at the poll
    /// (`executor::POLL_DEOPT`; resumes the interpreter at `pc`).
    ///
    /// Unlike every other deopt this one leaves `had_deopt` alone. That
    /// flag tells a caller that the callee may resume in the interpreter
    /// behind its back and reach the caller's frame through a block or a
    /// return (`forget_constants` at the call); this exit cannot be taken
    /// that way. It fires only after `Codegen::check_bop_redefine` ran with
    /// this frame suspended at the poll, and that walk had already
    /// rewritten every caller on the chain — inside the unit and across
    /// units — to the VM continuation, so no compiled continuation exists
    /// for the interpreter to surprise. Marking it would put `had_deopt`
    /// on every body (every method entry polls) and cost the constant
    /// keeping it guards everywhere.
    #[cfg_attr(feature = "deopt", track_caller)]
    pub(crate) fn new_poll_deopt(&mut self, state: &AbstractFrame, pc: BytecodePtr) -> AsmDeopt {
        self.set_frameless_violation();
        let i = self.new_label(SideExit::Deoptimize(
            pc,
            self.plain_write_back(state),
            self.chain_frames,
            false,
        ));
        AsmDeopt(i)
    }

    #[cfg_attr(feature = "deopt", track_caller)]
    pub(crate) fn new_deopt_with_pc(&mut self, state: &AbstractFrame, pc: BytecodePtr) -> AsmDeopt {
        if let Some(label) = self.deopt_redirect {
            return AsmDeopt(self.new_label(SideExit::Branch(label)));
        }
        if let Some((reason, target)) = self.deopt_recompile {
            return self.new_recompile_deopt_with_pc(state, pc, reason, target);
        }
        let materialize = self.materializes(state.side_effect_guard());
        let i = self.new_label(SideExit::Deoptimize(
            pc,
            self.exit_write_back(state),
            self.chain_frames,
            materialize,
        ));
        self.had_deopt = true;
        AsmDeopt(i)
    }

    #[cfg_attr(feature = "deopt", track_caller)]
    pub(crate) fn new_deopt(&mut self, state: &AbstractFrame) -> AsmDeopt {
        let pc = state.pc();
        self.new_deopt_with_pc(state, pc)
    }

    ///
    /// Value-identity guard: deopt unless the accumulator holds exactly
    /// `v`. Used by inline generators whose compile speculates on a
    /// *specific object* rather than a class — e.g. the inlined
    /// `__builtin_allocate__` bakes the attached class of the receiver's
    /// dispatch class, but an object's singleton class shares that
    /// dispatch class with the attached object's class, so only an
    /// identity check tells `Foo` from `foo_instance.singleton_class`.
    /// (Reuses the `GuardConstBaseClass` lowering, which is exactly an
    /// accumulator-vs-baked-`Value` identity compare.)
    ///
    pub(crate) fn guard_value_identity(&mut self, v: Value, deopt: AsmDeopt) {
        self.push(AsmInst::GuardConstBaseClass {
            base_class: v,
            deopt,
        });
    }

    ///
    /// Materialize a guarded transfer record's deopt **program point** (a
    /// [`DeoptPoint`], recorded by the analysis half — doc §9) into a `side_exit`
    /// label, returning its `AsmDeopt`. The emit/codegen half calls this so that
    /// `side_exit` construction lives entirely on the codegen side and the
    /// guarded transfer records stay codegen-independent. Equivalent to
    /// `new_deopt`, but driven by the recorded `(pc, write_back)` rather than
    /// reading the live `AbstractFrame`.
    ///
    #[cfg_attr(feature = "deopt", track_caller)]
    pub(super) fn deopt_from_point(&mut self, point: &DeoptPoint) -> AsmDeopt {
        if let Some(label) = self.deopt_redirect {
            return AsmDeopt(self.new_label(SideExit::Branch(label)));
        }
        let materialize = self.materializes(point.side_effect_free());
        let mut wb = point.write_back().clone();
        if self.frameless {
            // As `exit_write_back`: the window's unwritten slots.
            wb.set_void(point.void().to_vec());
        }
        let exit = if let Some((reason, target)) = self.deopt_recompile {
            SideExit::RecompileDeoptimize(
                point.pc(),
                wb,
                reason,
                target,
                self.chain_frames,
                materialize,
            )
        } else {
            SideExit::Deoptimize(point.pc(), wb, self.chain_frames, materialize)
        };
        let i = self.new_label(exit);
        self.had_deopt = true;
        AsmDeopt(i)
    }

    ///
    /// Like `new_deopt`, but the side exit recompiles *target* after a
    /// few misses (reason *reason*) before continuing to fall back to
    /// the interpreter. Used for the receiver-class guard of
    /// monomorphic-compiled sends: BinCmp sites (Part B) and general
    /// method calls whose PMC has not yet observed class variance.
    ///
    /// *target* names what to recompile — the enclosing method/loop or
    /// the enclosing specialized entry — NOT the deopt site `pc`.
    ///
    #[cfg_attr(feature = "deopt", track_caller)]
    pub(crate) fn new_recompile_deopt(
        &mut self,
        state: &AbstractFrame,
        reason: RecompileReason,
        target: RecompileTarget,
    ) -> AsmDeopt {
        let materialize = self.materializes(state.side_effect_guard());
        let pc = state.pc();
        let i = self.new_label(SideExit::RecompileDeoptimize(
            pc,
            self.exit_write_back(state),
            reason,
            target,
            self.chain_frames,
            materialize,
        ));
        self.had_deopt = true;
        AsmDeopt(i)
    }

    ///
    /// [`Self::new_recompile_deopt`] resuming at *pc* instead of the
    /// state's own pc.
    ///
    pub(crate) fn new_recompile_deopt_with_pc(
        &mut self,
        state: &AbstractFrame,
        pc: BytecodePtr,
        reason: RecompileReason,
        target: RecompileTarget,
    ) -> AsmDeopt {
        let materialize = self.materializes(state.side_effect_guard());
        let i = self.new_label(SideExit::RecompileDeoptimize(
            pc,
            self.exit_write_back(state),
            reason,
            target,
            self.chain_frames,
            materialize,
        ));
        self.had_deopt = true;
        AsmDeopt(i)
    }

    pub(crate) fn new_error_with_pc(&mut self, state: &AbstractFrame, pc: BytecodePtr) -> AsmError {
        // The path that can take this exit can run Ruby code before it
        // does (a generic helper dispatching a user-defined method), and
        // a frameless callee's window is invisible to the collector and
        // to the frame walk while that code runs. Such a path is kept out
        // of a frameless body; see `new_error_pure` for the other kind.
        self.set_frameless_violation();
        let i = self.new_label(SideExit::Error(
            pc,
            self.plain_write_back(state),
            self.chain_frames,
        ));
        AsmError(i)
    }

    ///
    /// Like `new_error`, for the error exit of a path that runs no Ruby
    /// code before taking it — a Rust helper that only raises (`Array#[]=`
    /// on an out-of-range index). Allowed in a frameless callee: the exit
    /// makes the window a real frame before the raise
    /// (`LSideExitKind::Materialize`), so the error is reported from, and
    /// can be rescued in, the callee's own frame.
    ///
    pub(crate) fn new_error_pure(&mut self, state: &AbstractFrame) -> AsmError {
        let pc = state.pc();
        let i = self.new_label(SideExit::Error(
            pc,
            self.exit_write_back(state),
            self.chain_frames,
        ));
        AsmError(i)
    }

    pub(crate) fn new_error(&mut self, state: &AbstractFrame) -> AsmError {
        let pc = state.pc();
        self.new_error_with_pc(state, pc)
    }
}

impl AsmIr {
    ///
    /// Does any instruction of this IR read its frame's LFP header (outer,
    /// meta, svar, block) while it runs compiled?
    ///
    /// Asked of a frameless callee's body (`AsmInfo::reads_frame_header`):
    /// its window gets the header written at the call only when this
    /// holds. Nothing else in a frameless body looks above `self`: a
    /// materializing exit writes the whole header itself before the window
    /// becomes a frame (`Codegen::gen_frameless_materialize`), a redo exit
    /// abandons the window, and the runtime helpers a body calls find the
    /// *caller's* frame through `Executor::cfp`, never the window's. The
    /// instructions below are the ones whose lowering reads `[lfp - ..]`
    /// above slot 0 or hands the LFP to the runtime; the frame-pushing ones
    /// are frameless violations, listed only so that the answer does not
    /// rest on that.
    ///
    pub(super) fn reads_frame_header(&self) -> bool {
        self.inst.iter().any(|inst| {
            matches!(
                inst,
                // The capture bit of the meta.
                AsmInst::GuardCapture(..)
                    | AsmInst::ReloadIfCaptured(..)
                    // The outer chain and the block word.
                    | AsmInst::BlockGiven { .. }
                    | AsmInst::BlockArgProxy { .. }
                    | AsmInst::BlockArg { .. }
                    | AsmInst::BlockParamTest { .. }
                    | AsmInst::BlockParamRecv { .. }
                    // Not the outer locals (`LoadDynVar` and friends): they
                    // read the outer word alone, which a block's window
                    // always gets (`fill_yield_window`), and a method has
                    // none to read.
                    //
                    // The LFP handed to the runtime.
                    | AsmInst::RestKw { .. }
                    | AsmInst::Raise
                    | AsmInst::SetArguments { .. }
                    | AsmInst::SetArgumentsForwarded { .. }
                    | AsmInst::SetArgumentsForwardedHelper { .. }
                    | AsmInst::SetupMethodFrame { .. }
                    | AsmInst::SetupYieldFrame { .. }
                    | AsmInst::Call { .. }
                    | AsmInst::SpecializedCall { .. }
                    | AsmInst::Yield { .. }
                    | AsmInst::SpecializedYield { .. }
                    | AsmInst::GenericSend { .. }
            )
        })
    }

    ///
    /// Does this body read its own `LFP_OUTER` word while it runs compiled:
    /// the generic outer-local accesses (`LoadDynVar` / `StoreDynVar`, which
    /// walk the chain from it), or anything that reads the header
    /// ([`Self::reads_frame_header`])? A frameless block whose body does
    /// not, and does not read its `self`, gets no home written into its
    /// window at the `yield` (`AbstractState::fill_yield_window`).
    ///
    pub(super) fn reads_outer_word(&self) -> bool {
        self.reads_frame_header()
            || self.inst.iter().any(|inst| {
                matches!(
                    inst,
                    AsmInst::LoadDynVar { .. } | AsmInst::StoreDynVar { .. }
                )
            })
    }

    ///
    /// Save floating point registers in use.
    ///
    /// ### stack pointer adjustment
    /// - -`using_fpr`.offset()
    ///
    pub(crate) fn fpr_save(&mut self, using_fpr: UsingFpr) {
        self.push(AsmInst::FprSave(using_fpr, false));
    }

    pub(crate) fn fpr_save_cont(&mut self, using_fpr: UsingFpr) {
        self.push(AsmInst::FprSave(using_fpr, true));
    }

    ///
    /// Restore floating point registers in use.
    ///
    pub(crate) fn fpr_restore(&mut self, using_fpr: UsingFpr) {
        self.push(AsmInst::FprRestore(using_fpr, false));
    }

    pub(crate) fn fpr_restore_cont(&mut self, using_fpr: UsingFpr) {
        self.push(AsmInst::FprRestore(using_fpr, true));
    }

    ///
    /// Execute GC.
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    /// ### destroy
    /// - rax, rcx
    /// - stack
    ///
    pub(super) fn exec_gc(
        &mut self,
        write_back: WriteBack,
        error: AsmError,
        deopt: AsmDeopt,
        site: BytecodePtr,
        check_stack: bool,
    ) {
        if check_stack {
            self.push(AsmInst::CheckStack {
                write_back: Box::new(write_back.clone()),
                error,
            });
        }
        self.push(AsmInst::ExecGc {
            write_back: Box::new(write_back),
            error,
            deopt,
            site,
        });
    }

    ///
    /// Check native stack depth and raise SystemStackError on overflow,
    /// without a GC/preempt poll (call sites rely on the callee's entry
    /// poll for that).
    ///
    pub(super) fn check_stack(&mut self, write_back: WriteBack, error: AsmError) {
        self.push(AsmInst::CheckStack {
            write_back: Box::new(write_back),
            error,
        });
    }

    pub(super) fn reg_move(&mut self, src: GP, dst: GP) {
        if src != dst {
            self.push(AsmInst::RegMove(src, dst));
        }
    }

    ///
    /// Before the call of *callsite*, when that is a `method_missing`
    /// standing in for the method called (`CallSiteInfo::lead`): say how
    /// the call is written, as `Executor::set_method_missing_call` does.
    /// Such a site is compiled only where no refinement is in effect.
    ///
    pub(super) fn method_missing_call(&mut self, callsite: &CallSiteInfo) {
        if let Some((_, style)) = callsite.lead() {
            self.inline(move |r#gen, _, _, _| r#gen.set_method_missing_call(style));
        }
    }

    pub(super) fn reg_add(&mut self, r: GP, i: i32) {
        self.push(AsmInst::RegAdd(r, i));
    }

    pub(super) fn reg_sub(&mut self, r: GP, i: i32) {
        self.push(AsmInst::RegSub(r, i));
    }

    pub(super) fn loop_jit_rsp_bump(&mut self, offset: LoopRspOffset) {
        self.push(AsmInst::LoopJitRspBump { offset });
    }

    /// movq [rsp + (ofs)], R(r);
    pub(super) fn reg2rsp_offset(&mut self, r: GP, ofs: i32) {
        self.push(AsmInst::RegToRSPOffset(r, ofs));
    }

    /// movq [rsp + (ofs)], 0;
    pub(super) fn zero2rsp_offset(&mut self, ofs: i32) {
        self.push(AsmInst::ZeroToRSPOffset(ofs));
    }

    /// movq [rsp + (ofs)], (i);
    pub(super) fn u64torsp_offset(&mut self, i: u64, ofs: i32) {
        self.push(AsmInst::U64ToRSPOffset(i, ofs));
    }

    pub(crate) fn reg2stack(&mut self, src: GP, dst: impl Into<Option<SlotId>>) {
        if let Some(dst) = dst.into() {
            self.push(AsmInst::RegToStack(src, dst));
            // `src` now holds what `dst`'s home holds.
            self.set_reg_holds(src, dst, GpSrc::Home);
        }
    }

    /// Like `reg2stack`, but addresses the slot via the LFP (r14) so the store
    /// follows the frame across a `move_frame_to_heap`. Used for the result of
    /// a possibly-capturing call (see `AsmInst::RegToLfpStack`).
    pub(crate) fn reg2lfp_stack(&mut self, src: GP, dst: impl Into<Option<SlotId>>) {
        if let Some(dst) = dst.into() {
            self.push(AsmInst::RegToLfpStack(src, dst));
        }
    }

    pub(crate) fn stack2reg(&mut self, src: SlotId, dst: GP) {
        self.push(AsmInst::StackToReg(src, dst));
    }

    ///
    /// Make [`SELF_IVAR_BASE`] hold the buffer of `self`'s heap ivar table,
    /// reusing the one loaded earlier in this run if nothing since could
    /// have moved it. The caller guarantees the table exists (the frame's
    /// `Preparation` extends it on entry, see `set_ivar_heap_accessed`).
    ///
    ///
    /// Whether [`SELF_IVAR_BASE`] holds `self`'s heap ivar buffer at the
    /// end of the stream.
    ///
    pub(crate) fn self_ivar_base_live(&self) -> bool {
        self.codegen_mode && self.ivar_base_at == Some(self.inst.len())
    }

    ///
    /// What a branch leaving at the end of the stream carries to its
    /// target block (`BranchEntry::facts`).
    ///
    pub(crate) fn edge_facts(&self) -> EdgeFacts {
        EdgeFacts {
            ivar_base: self.self_ivar_base_live(),
            self_unfrozen: self.self_unfrozen_live(),
            window_self: self.window_self_live(),
        }
    }

    ///
    /// Whether `self` is proven not frozen at the end of the stream (see
    /// [`Self::self_unfrozen_at`]).
    ///
    pub(crate) fn self_unfrozen_live(&self) -> bool {
        self.codegen_mode && self.self_unfrozen_at == Some(self.inst.len())
    }

    ///
    /// `self` was just proven not frozen (a frozen guard on it passed, or
    /// the block is reached only with the proof).
    ///
    pub(crate) fn window_self_live(&self) -> bool {
        self.codegen_mode && self.window_self_at == Some(self.inst.len())
    }

    ///
    /// The `self` slot of this frame's inline window holds this frame's
    /// `self` (it was just stored there) — or, with *holds* false, holds
    /// something else from here on (see [`Self::window_self_at`]).
    ///
    pub(crate) fn note_window_self(&mut self, holds: bool) {
        self.window_self_at = (self.codegen_mode && holds).then_some(self.inst.len());
    }

    pub(crate) fn assume_self_unfrozen(&mut self) {
        if self.codegen_mode {
            self.self_unfrozen_at = Some(self.inst.len());
        }
    }

    ///
    /// The block this stream starts (its `Label` just pushed) is reached
    /// only with [`SELF_IVAR_BASE`] holding `self`'s heap ivar buffer
    /// (`JitContext::incoming_context`).
    ///
    pub(crate) fn assume_self_ivar_base(&mut self) {
        if self.codegen_mode {
            self.ivar_base_at = Some(self.inst.len());
        }
    }

    ///
    /// Whether this whole stream (a bridge) leaves [`SELF_IVAR_BASE`] as
    /// it found it.
    ///
    pub(crate) fn keeps_self_ivar_base_throughout(&self) -> bool {
        self.inst.iter().all(keeps_self_ivar_base)
    }

    pub(crate) fn self_ivar_base(&mut self) {
        if self.codegen_mode && self.ivar_base_at != Some(self.inst.len()) {
            self.push(AsmInst::LoadSelfIVarBase);
            self.ivar_base_at = Some(self.inst.len());
        }
    }

    pub(crate) fn self2reg(&mut self, dst: GP) {
        // Skipped where *dst* is known to hold `self` already (a tracked
        // register, loaded from its home and untouched since).
        let slot = SlotId::self_();
        if !self.reg_holds(dst, slot, GpSrc::Home) {
            self.push(AsmInst::StackToReg(slot, dst));
            self.set_reg_holds(dst, slot, GpSrc::Home);
        }
    }

    pub(super) fn fpr_move(&mut self, src: FPReg, dst: FPReg) {
        self.push(AsmInst::FprMove(src, dst));
    }

    ///
    /// Generate convert code from fpr to stack slots.
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - rcx
    ///
    pub fn fpr2stack(&mut self, fpr: FPReg, reg: SlotId) {
        self.push(AsmInst::FprToStack(fpr, reg));
    }

    pub fn float_ret_store(&mut self, src: OuterFprSrc) {
        self.push(AsmInst::FloatRetStore(src));
    }

    pub fn float_ret_load(&mut self, fpr: FPReg) {
        self.push(AsmInst::FloatRetLoad(fpr));
    }

    pub fn float_arg_move(&mut self, src: FPReg, dst: FPReg) {
        self.push(AsmInst::FloatArgMove { src, dst });
    }

    pub fn lit2stack(&mut self, v: Value, reg: SlotId) {
        self.push(AsmInst::LitToStack(v, reg));
    }

    pub fn lit2reg(&mut self, v: Value, reg: GP) {
        self.push(AsmInst::LitToReg(v, reg));
    }

    ///
    /// Convert Fixnum to f64.
    ///
    /// ### in
    /// - R(*reg*): Value
    ///
    /// ### out
    /// - fpr(*fpr*)
    ///
    /// ### destroy
    /// - R(*reg*)
    ///
    pub fn fixnum2fpr(&mut self, reg: GP, x: FPReg) {
        self.push(AsmInst::FixnumToFpr(reg, x));
    }

    ///
    /// Float guard and unboxing.
    ///
    /// Unbox a Float Value and return f64.
    ///
    /// If the input Value was not Float, go to *deopt*.
    ///
    /// ### in
    ///
    /// - R(*reg*): Value
    ///
    /// ### out
    ///
    /// - fpr(*fpr*)
    ///
    /// ### destroy
    ///
    /// - rax, rdi
    ///
    pub fn float_to_fpr(&mut self, reg: GP, x: FPReg, deopt: AsmDeopt) {
        self.push(AsmInst::FloatToFpr(reg, x, deopt));
    }

    ///
    /// Move *f*(f64) to VirtFPReg(*x*).
    ///
    pub fn f64_to_fpr(&mut self, f: f64, x: FPReg) {
        self.push(AsmInst::F64ToFpr(f, x));
    }

    ///
    /// Move *i*(i63) to the stack *slot* and VirtFPReg(*x*).
    ///
    pub fn i64_to_stack_and_fpr(&mut self, i: i64, slot: SlotId, x: FPReg) {
        self.push(AsmInst::I64ToBoth(i, slot, x));
    }

    ///
    /// Deep copy *v* and store it to `rax`.
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - caller save registers
    ///
    pub(super) fn deep_copy_lit(&mut self, using_fpr: UsingFpr, val: Value) {
        self.push(AsmInst::DeepCopyLit(val, using_fpr));
    }

    pub(super) fn guard_array_ty(&mut self, r: GP, deopt: AsmDeopt) {
        self.guard_obj_ty(r, ObjTy::ARRAY, deopt);
    }

    pub(crate) fn guard_obj_ty(&mut self, r: GP, ty: ObjTy, deopt: AsmDeopt) {
        self.push(AsmInst::GuardObjTy(r, ty, deopt));
    }

    pub(super) fn guard_capture(&mut self, deopt: AsmDeopt) {
        self.push(AsmInst::GuardCapture(deopt));
    }

    pub(super) fn deopt(&mut self, state: &AbstractFrame) {
        let exit = self.new_deopt(state);
        self.push(AsmInst::Deopt(exit));
    }

    pub(super) fn check_bop(&mut self, state: &AbstractFrame) {
        let deopt = self.new_deopt(state);
        self.push(AsmInst::CheckBOP { deopt });
    }

    ///
    /// [`Self::check_bop`] after a helper call that ran Ruby code and whose
    /// result the state has already defined: the exit resumes at the next
    /// instruction. With a *target* the exit recompiles the unit after a
    /// few misses (`RecompileReason::BopRedefined`), so a redefinition the
    /// unit's code does not depend on costs a few deopts, not one per pass.
    ///
    pub(super) fn check_bop_after(
        &mut self,
        state: &AbstractFrame,
        target: Option<RecompileTarget>,
    ) {
        let deopt = self.bop_deopt_after(state, target);
        self.push(AsmInst::CheckBOP { deopt });
    }

    /// The exit [`Self::check_bop_after`] takes, for a lowering that puts
    /// the check on its own slow path (`AsmInst::ToA`). `state` is the
    /// state after the instruction.
    pub(super) fn bop_deopt_after(
        &mut self,
        state: &AbstractFrame,
        target: Option<RecompileTarget>,
    ) -> AsmDeopt {
        let pc = state.pc().next();
        match target {
            Some(target) if self.deopt_redirect.is_none() && self.deopt_recompile.is_none() => {
                self.new_recompile_deopt_with_pc(state, pc, RecompileReason::BopRedefined, target)
            }
            _ => self.new_deopt_with_pc(state, pc),
        }
    }

    pub(super) fn block_arg(
        &mut self,
        state: &AbstractFrame,
        ret: SlotId,
        outer: usize,
        call_site_bc_ptr: BytecodePtr,
        forward: bool,
    ) {
        let using_fpr = state.using_fpr_offset();
        let error = self.new_error(state);
        self.push(AsmInst::BlockArg {
            ret,
            _outer: outer,
            using_fpr,
            error,
            call_site_bc_ptr,
            forward,
        });
    }

    /// rax <- the block the `&expr` value in `src` passes from a scope
    /// whose refinement set is `set` (`runtime::jit_block_code`).
    /// `general`: see [`AsmInst::BlockCode`].
    pub(super) fn block_code(
        &mut self,
        state: &AbstractFrame,
        src: SlotId,
        set: RefinementSetId,
        pc: BytecodePtr,
        general: Option<(SlotId, AsmDeopt, AsmError)>,
    ) {
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::BlockCode {
            src,
            set,
            pc,
            using_fpr,
            general,
        });
    }

    /// `bop`: the result's slot and the exit to take, with the result
    /// stored there, when the conversion ran Ruby that redefined a basic
    /// operator (see [`Self::check_bop_after`]).
    pub(super) fn to_a(&mut self, state: &AbstractFrame, src: SlotId, bop: (SlotId, AsmDeopt)) {
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::ToA {
            src,
            using_fpr,
            bop,
            pc: state.pc(),
        });
    }

    pub(super) fn concat_str(&mut self, state: &AbstractFrame, arg: SlotId, len: u16) {
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::ConcatStr {
            arg,
            len,
            using_fpr,
            pc: state.pc(),
        });
    }

    pub(super) fn load_constant_generic(&mut self, state: &AbstractFrame, site: ConstSiteId) {
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::LoadConstGeneric {
            site,
            using_fpr,
            pc: state.pc(),
        });
    }

    pub(super) fn concat_regexp(&mut self, state: &AbstractFrame, arg: SlotId, len: u16) {
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::ConcatRegexp {
            arg,
            len,
            using_fpr,
            pc: state.pc(),
        });
    }

    pub(super) fn expand_array(
        &mut self,
        state: &AbstractFrame,
        dst: SlotId,
        len: u16,
        rest_pos: Option<u16>,
        bop: AsmDeopt,
    ) {
        let using_fpr = state.using_fpr_offset();
        let len = len as _;
        let rest_pos = rest_pos.map(|v| v as _);
        self.push(AsmInst::ExpandArray {
            dst,
            len,
            rest_pos,
            using_fpr,
            bop,
            pc: state.pc(),
        });
    }

    pub(super) fn expand_array_guarded(&mut self, dst: SlotId, len: u16, deopt: AsmDeopt) {
        self.push(AsmInst::ExpandArrayGuarded {
            dst,
            len: len as _,
            deopt,
        });
    }

    pub(super) fn create_array(&mut self, src: SlotId, len: usize) {
        self.push(AsmInst::CreateArray { src, len });
    }

    pub(super) fn kw_rest(&mut self, rest_kw: Vec<(SlotId, IdentId)>) {
        self.push(AsmInst::RestKw {
            rest_kw,
            table: None,
        });
    }

    ///
    /// Compare `lhs and `rhs` with "===" and return the result in rax.
    ///
    /// If `lhs` is Array, compare `rhs` and each element of `lhs`.
    ///
    pub(super) fn array_teq(&mut self, state: &AbstractFrame, lhs: SlotId, rhs: SlotId) {
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::ArrayTEq {
            lhs,
            rhs,
            using_fpr,
            pc: state.pc(),
        });
    }

    ///
    /// Set rax to true iff any element of the array in `reg` is truthy.
    ///
    pub(super) fn array_any(&mut self, state: &AbstractFrame, reg: SlotId) {
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::ArrayAny { reg, using_fpr });
    }

    pub(crate) fn generic_binop(
        &mut self,
        state: &AbstractFrame,
        lhs: SlotId,
        rhs: SlotId,
        func: crate::executor::BinaryOpFn,
        is_func_call: bool,
    ) {
        // This takes no `&mut` state, so it cannot flush the GP register
        // file itself as `get_using_fpr` does: the caller has to
        // (`flush_gp`), before it makes its error exit. A generator that
        // forgot left a local in r8-r11 across the helper (#2610).
        debug_assert!(
            state.gp_regfile.is_flushed(),
            "generic_binop: the GP register file is not flushed before the C call"
        );
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::GenericBinOp {
            lhs,
            rhs,
            func,
            is_func_call,
            pc: state.pc(),
            using_fpr,
        });
    }

    ///
    /// `==` / `!=` with a YJIT-`opt_eq`-style inline fast path: when
    /// both operands are non-heap, non-flonum immediates (Fixnum /
    /// nil / true / false / Symbol) the result is exactly bit
    /// equality; anything else (Float, heap, mixed numeric, custom
    /// `==`) falls back to the generic `cmp_*_values` C-call. No
    /// receiver-class guard (Part C, layered on Part 3-B).
    ///
    pub(super) fn opt_eq_cmp(
        &mut self,
        state: &AbstractFrame,
        lhs: SlotId,
        rhs: SlotId,
        kind: CmpKind,
        func: crate::executor::BinaryOpFn,
        is_func_call: bool,
    ) {
        // As in `generic_binop`: the slow path is a C call.
        debug_assert!(
            state.gp_regfile.is_flushed(),
            "opt_eq_cmp: the GP register file is not flushed before the C call"
        );
        let using_fpr = state.using_fpr_offset();
        self.push(AsmInst::OptEqCmp {
            lhs,
            rhs,
            kind,
            func,
            is_func_call,
            pc: state.pc(),
            using_fpr,
        });
    }

    pub(super) fn undef_method(&mut self, state: &AbstractFrame, undef: IdentId) {
        let using_fpr = state.using_fpr_offset();
        let error = self.new_error(state);
        self.push(AsmInst::UndefMethod {
            undef,
            pc: state.pc(),
            using_fpr,
        });
        self.handle_error(error);
    }

    pub(super) fn alias_gvar(&mut self, state: &AbstractFrame, new: IdentId, old: IdentId) {
        let using_fpr = state.using_fpr_offset();
        let error = self.new_error(state);
        self.push(AsmInst::AliasGvar {
            new,
            old,
            using_fpr,
        });
        self.handle_error(error);
    }

    pub(super) fn check_exit(&mut self, state: &AbstractFrame, kind: NonlocalExitKind, val: SlotId) {
        let using_fpr = state.using_fpr_offset();
        let error = self.new_error(state);
        self.push(AsmInst::CheckExit {
            kind,
            val,
            using_fpr,
        });
        self.handle_error(error);
    }

    pub(super) fn alias_method(&mut self, state: &AbstractFrame, new: SlotId, old: SlotId) {
        let using_fpr = state.using_fpr_offset();
        let error = self.new_error(state);
        self.push(AsmInst::AliasMethod {
            new,
            old,
            pc: state.pc(),
            using_fpr,
        });
        self.handle_error(error);
    }

    pub(super) fn opt_case(
        &mut self,
        max: u16,
        min: u16,
        else_label: JitLabel,
        branch_labels: Box<[JitLabel]>,
    ) {
        self.push(AsmInst::OptCase {
            max,
            min,
            else_label,
            branch_labels,
        });
    }

    ///
    /// Handle error.
    ///
    /// Check *rax*, and if it is 0, go to 'error'.
    ///
    pub(crate) fn handle_error(&mut self, error: AsmError) {
        self.push(AsmInst::HandleError(error));
    }

    ///
    /// Deopt to *deopt* if the preceding pure helper call declined
    /// (returned 0 in rax). See [`AsmInst::DeoptIfNull`].
    ///
    pub(crate) fn deopt_if_null(&mut self, deopt: AsmDeopt) {
        self.push(AsmInst::DeoptIfNull(deopt));
    }

    ///
    /// Guard that the object in *rdi* is not frozen.
    ///
    pub(crate) fn guard_frozen(&mut self, deopt: AsmDeopt) {
        self.push(AsmInst::GuardFrozen { deopt });
    }
}

//
// binary operations
//
impl AsmIr {
    /// register-form fixnum binop `dst = lhs <kind> rhs` with
    /// all three operands in physical GP registers chosen by the local
    /// allocator. The result computes in place in `lhs`; the lowering moves
    /// `lhs` into `dst` first when they differ. Only the non-`rhs`-clobbering
    /// `Add`/`Sub` use this form (Mul/Div go through the slot path).
    pub(in crate::codegen::jitgen) fn integer_binop_reg(
        &mut self,
        kind: BinOpK,
        dst: GP,
        lhs: GP,
        rhs: GP,
        deopt: AsmDeopt,
        no_overflow: bool,
    ) {
        self.push(AsmInst::IntegerBinOpReg {
            kind,
            dst,
            lhs,
            rhs,
            deopt,
            no_overflow,
        });
    }

    /// Register-form fixnum comparison `dst = lhs <kind> rhs` (a boolean
    /// `Value`), operands already in GP registers chosen by the local allocator
    /// and fixnum-guarded. The lowering compares and stores the bool to `dst`'s
    /// stack home (the result is a bool, never a GP resident).
    pub(in crate::codegen::jitgen) fn integer_cmp_reg(
        &mut self,
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: GP,
        rhs: GP,
    ) {
        self.push(AsmInst::IntegerCmpReg {
            kind,
            dst,
            lhs,
            rhs,
        });
    }

    /// Flag-setting fixnum compare, operands already in GP registers and
    /// fixnum-guarded; the flags are read by the following
    /// [`AsmInst::BrFlags`].
    pub(in crate::codegen::jitgen) fn cmp_flags(&mut self, lhs: GP, rhs: GP) {
        self.push(AsmInst::CmpFlags { lhs, rhs });
    }

    /// Flag-setting compare of `lhs` against an immediate; see
    /// [`AsmInst::CmpImmFlags`].
    pub(crate) fn cmp_imm_flags(&mut self, lhs: GP, imm: i32) {
        self.push(AsmInst::CmpImmFlags { lhs, imm });
    }

    /// Flag-setting bit test; see [`AsmInst::TestBitFlags`].
    pub(crate) fn test_bit_flags(&mut self, r: GP, bit: u8) {
        self.push(AsmInst::TestBitFlags { r, bit });
    }

    ///
    /// Float binary operation
    ///
    /// ### in
    /// - depends on *mode*
    ///
    /// ### out
    /// - fpr(*dst*): dst
    ///
    /// ### destroy
    /// - caller save registers
    /// - stack
    ///
    pub(super) fn fpr_binop(&mut self, kind: BinOpK, lhs: FPReg, rhs: FPReg, dst: FPReg) {
        self.push(AsmInst::FloatBinOp {
            kind,
            binary_fpr: (lhs, rhs),
            dst,
        });
    }

    pub(super) fn float_cmp_flags(&mut self, binary_fpr: (FPReg, FPReg)) {
        self.push(AsmInst::FloatCmpFlags {
            lhs: binary_fpr.0,
            rhs: binary_fpr.1,
        });
    }

    /// `dst <- lhs <op> rhs` with a constant `rhs`, which the backend reads
    /// as a memory operand from the constant pool (x86-64) instead of
    /// loading it into an FP register first.
    pub(super) fn fpr_binop_imm(&mut self, kind: BinOpK, lhs: FPReg, rhs: f64, dst: FPReg) {
        self.push(AsmInst::FloatBinOpImm { kind, lhs, rhs, dst });
    }
}

///
/// index operations
///

impl AsmIr {
    pub(super) fn new_array(
        &mut self,
        using_fpr: UsingFpr,
        callid: CallSiteId,
        inline: Option<(SlotId, u16)>,
    ) {
        self.push(AsmInst::NewArray {
            callid,
            inline,
            using_fpr,
        });
    }

    ///
    /// Build the Array literal *callid* from its *len* elements in the
    /// slots from *src*: inline when they fit the inline buffer.
    ///
    pub(super) fn new_array_of_slots(
        &mut self,
        using_fpr: UsingFpr,
        callid: CallSiteId,
        src: SlotId,
        len: u16,
    ) {
        let inline = (len as usize <= ARRAY_INLINE_CAPA).then_some((src, len));
        self.new_array(using_fpr, callid, inline);
    }

    pub(super) fn array_min_max(
        &mut self,
        using_fpr: UsingFpr,
        base: SlotBase,
        args: SlotId,
        len: u16,
        min: MinMaxOp,
    ) {
        self.push(AsmInst::ArrayMinMax {
            base,
            args,
            len,
            min,
            using_fpr,
        });
    }

    /// rax <- Array of the `len` slots at `src`, addressed in the frame
    /// `base` names (the materialization of an elided object whose
    /// elements are in the caller's frame; `doc/escape_analysis.md`).
    pub(super) fn create_array_from(
        &mut self,
        using_fpr: UsingFpr,
        base: SlotBase,
        src: SlotId,
        len: u16,
    ) {
        self.push(AsmInst::CreateArrayFrom {
            base,
            src,
            len,
            using_fpr,
        });
    }

    /// rax <- the value of `slot`, addressed in the frame `base` names.
    pub(super) fn load_caller_slot(&mut self, base: SlotBase, slot: SlotId) {
        self.push(AsmInst::LoadCallerSlot { base, slot });
    }

    pub(super) fn new_hash(&mut self, using_fpr: UsingFpr, args: SlotId, len: usize) {
        self.push(AsmInst::NewHash(args, len, using_fpr));
    }

    pub(super) fn hash_insert(
        &mut self,
        using_fpr: UsingFpr,
        hash: SlotId,
        args: SlotId,
        len: usize,
    ) {
        self.push(AsmInst::HashInsert {
            hash,
            args,
            len,
            using_fpr,
        });
    }

    pub(super) fn array_concat(&mut self, using_fpr: UsingFpr, dst: SlotId, src: SlotId) {
        self.push(AsmInst::ArrayConcat {
            dst,
            src,
            using_fpr,
        });
    }

    /// rax <- the Range `start..end` of an elided object materialized in
    /// the body (`VirtualSrc::Range`): no compare, nothing can fail.
    pub(super) fn create_range(
        &mut self,
        using_fpr: UsingFpr,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
    ) {
        self.push(AsmInst::CreateRange {
            start,
            end,
            exclude_end,
            using_fpr,
        });
    }

    /// rax <- `Value::bool((start..end).include?(arg))` on an elided Range
    /// (`doc/escape_analysis.md`); `Option<Value>` as the generic helpers
    /// leave it, followed by a `HandleError`.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn range_cover(
        &mut self,
        using_fpr: UsingFpr,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        arg: SlotId,
        fid: FuncId,
        inline: bool,
        pure: bool,
        flags: bool,
    ) {
        self.push(AsmInst::RangeCover {
            start,
            end,
            exclude_end,
            arg,
            fid,
            inline,
            pure,
            flags,
            using_fpr,
        });
    }

    /// rax <- `(start..end).op` on an elided Range, through the runtime
    /// helper `runtime::range_op_fn(op)`; `Option<Value>`.
    pub(super) fn range_op(
        &mut self,
        using_fpr: UsingFpr,
        op: ElementsOp,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        fid: FuncId,
    ) {
        self.push(AsmInst::RangeOp {
            op,
            start,
            end,
            exclude_end,
            fid,
            using_fpr,
        });
    }

    pub(super) fn new_range(
        &mut self,
        start: SlotId,
        end: SlotId,
        exclude_end: bool,
        using_fpr: UsingFpr,
        error: AsmError,
    ) {
        self.push(AsmInst::NewRange {
            start,
            end,
            exclude_end,
            using_fpr,
        });
        self.handle_error(error);
    }

    pub(super) fn block_arg_proxy(&mut self, ret: SlotId, outer: usize, slot: SlotId) {
        self.push(AsmInst::BlockArgProxy { ret, outer, slot });
    }

    /// rax <- the truth of the `&block` parameter, or with `yields`,
    /// whether `blk.call` on it is a `yield` ([`AsmInst::BlockParamTest`]).
    pub(super) fn block_param_test(&mut self, outer: usize, slot: SlotId, yields: bool) {
        self.push(AsmInst::BlockParamTest {
            outer,
            slot,
            yields,
        });
    }

    /// *ret* <- the receiver of `blk.call` on the `&block` parameter
    /// ([`AsmInst::BlockParamRecv`]).
    pub(super) fn block_param_recv(
        &mut self,
        state: &AbstractFrame,
        ret: SlotId,
        outer: usize,
        slot: SlotId,
        pc: BytecodePtr,
    ) {
        let using_fpr = state.using_fpr_offset();
        let deopt = self.new_deopt(state);
        self.push(AsmInst::BlockParamRecv {
            ret,
            outer,
            slot,
            using_fpr,
            pc,
            deopt,
        });
    }

    pub(crate) fn inline(
        &mut self,
        f: impl FnOnce(&mut Codegen, &Store, &SideExitLabels, usize) + 'static,
    ) {
        self.inst.push(AsmInst::Inline(InlineProcedure {
            proc: Box::new(f),
            keeps_ivar_base: false,
        }));
    }

    ///
    /// [`Self::inline`] for code that only computes in the scratch
    /// registers and branches to its deopt / error labels, or calls a
    /// runtime helper that runs no Ruby code, reaches no safepoint and
    /// never touches an ivar table (the Array mutators: `ary_shl`,
    /// `ary_concat1`, ...): no write of `SELF_IVAR_BASE`, which is
    /// callee-saved on both arches, so `self`'s ivar buffer stays in the
    /// base register across it (`keeps_self_ivar_base`).
    ///
    pub(crate) fn inline_keeping_ivar_base(
        &mut self,
        f: impl FnOnce(&mut Codegen, &Store, &SideExitLabels, usize) + 'static,
    ) {
        self.push(AsmInst::Inline(InlineProcedure {
            proc: Box::new(f),
            keeps_ivar_base: true,
        }));
    }

    /// Emit `dst <- [base + disp]` (load a heap-object field into a GP register).
    /// A typed alternative to `inline` for trivial field-reader inline builtins,
    /// so their codegen flows through LIR (`LInst::Load { Field }`) instead of
    /// hand-written per-arch asm.
    pub(crate) fn load_field_to_reg(&mut self, dst: GP, base: GP, disp: i32) {
        self.push(AsmInst::LoadFieldToReg { dst, base, disp });
    }

    /// Emit `dst <- bool([base + disp])`: load a 32-bit raw-bool field and
    /// convert it to a Ruby `true`/`false` `Value`. Typed alternative to
    /// `inline` for the `exclude_end?` field-reader inline builtins.
    pub(crate) fn bool_field_to_reg(&mut self, dst: GP, base: GP, disp: i32) {
        self.push(AsmInst::BoolFieldToReg { dst, base, disp });
    }

    /// Emit `dst <- fixnum(Array#size)`: the fixnum-tagged length of the array
    /// receiver in `base`. Typed alternative to `inline` for `Array#size`.
    pub(crate) fn array_len_fixnum(&mut self, dst: GP, base: GP) {
        self.push(AsmInst::ArrayLenFixnum { dst, base });
    }

    /// Emit `dst <- fixnum(Hash#size)`: the fixnum-tagged entry count of the
    /// hash receiver in `base`. `sub_dead` subtracts the tombstone count
    /// (true for the user-facing `Hash#size`; false for `__entry_count`,
    /// whose walk needs the raw entry-vector length, tombstones included).
    /// Typed alternative to `inline`.
    pub(crate) fn hash_len_fixnum(
        &mut self,
        dst: GP,
        base: GP,
        layout: rubymap::EntriesLayout,
        sub_dead: bool,
    ) {
        self.inst.push(AsmInst::HashLenFixnum {
            dst,
            base,
            layout: Box::new(layout),
            sub_dead,
        });
    }

    /// Emit `Rax <- Hash#__live_at(Rcx)` for the hash in `Rdx`: Ruby `true`
    /// when the entry at that position exists and is not tombstoned. Typed
    /// alternative to the out-of-line C-ABI call.
    pub(crate) fn hash_live_at(&mut self, layout: rubymap::EntriesLayout) {
        self.inst.push(AsmInst::HashLiveAt {
            layout: Box::new(layout),
        });
    }

    /// Emit `dst <- Hash#compare_by_identity?` for the hash in `base`.
    /// Typed alternative to the out-of-line call. `dst` must differ from `base`.
    pub(crate) fn hash_compare_by_identity(&mut self, dst: GP, base: GP) {
        debug_assert_ne!(dst, base);
        self.inst.push(AsmInst::HashCompareByIdentity { dst, base });
    }

    /// Emit `dst <- Hash#default` / `#default_proc` for the hash in `base`.
    /// Typed alternative to the out-of-line call. `dst` must differ from `base`.
    pub(crate) fn hash_default(&mut self, dst: GP, base: GP, want_proc: bool) {
        debug_assert_ne!(dst, base);
        self.inst.push(AsmInst::HashDefault {
            dst,
            base,
            want_proc,
        });
    }

    /// Emit `Rax <- Hash#__key_at(Rcx)` / `#__value_at(Rcx)` for the hash in
    /// `Rdx`. Typed alternative to the out-of-line C-ABI call.
    pub(crate) fn hash_entry_at(&mut self, want_key: bool, layout: rubymap::EntriesLayout) {
        self.inst.push(AsmInst::HashEntryAt {
            want_key,
            layout: Box::new(layout),
        });
    }

    /// See [`AsmInst::HashProbe`].
    pub(crate) fn hash_probe(
        &mut self,
        layout: rubymap::EntriesLayout,
        hashindex: u64,
        digest: ProbeDigest,
        key_eq: Option<u64>,
    ) {
        self.inst.push(AsmInst::HashProbe {
            layout: Box::new(layout),
            hashindex,
            digest,
            key_eq,
        });
    }

    /// Emit `dst <- fixnum(String#bytesize)`: the fixnum-tagged byte length of
    /// the string receiver in `base`. Typed alternative to `inline`.
    pub(crate) fn string_len_fixnum(&mut self, dst: GP, base: GP) {
        self.inst.push(AsmInst::StringLenFixnum { dst, base });
    }

    /// `rax <- Value::bool(src == fixnum(0))` for a fixnum-tagged `src`
    /// (`Array#empty?` / `Hash#empty?` on a length). Destroys `GP::Rsi`
    /// when `src` is `GP::Rax`, which the compare must not read.
    pub(crate) fn fixnum_zero_to_bool(&mut self, src: GP) {
        let lhs = if src == GP::Rax {
            self.reg_move(GP::Rax, GP::Rsi);
            GP::Rsi
        } else {
            src
        };
        self.push(AsmInst::IntegerCmpImm {
            kind: CmpKind::Eq,
            dst: None,
            lhs,
            // fixnum(0)
            imm: 1,
        });
    }

    /// Emit `dst <- (src == nil)` as a Ruby bool `Value` (`Object#nil?`). Typed
    /// alternative to `inline`; destroys the `GP::Rsi` scratch.
    pub(crate) fn is_nil_to_bool(&mut self, dst: GP, src: GP) {
        self.inst.push(AsmInst::IsNilToBool { dst, src });
    }

    /// `rax <- Value::bool(class(reg) ∈ classes)`; see
    /// [`AsmInst::ClassInToBool`].
    pub(crate) fn class_in_to_bool(&mut self, reg: GP, classes: Box<[CachedClass]>) {
        self.push(AsmInst::ClassInToBool(reg, classes));
    }

    /// Emit `dst <- !src` as a Ruby bool `Value` (`BasicObject#!`). Typed
    /// alternative to `inline`; destroys `src` and the `GP::Rsi` scratch.
    pub(crate) fn not_to_bool(&mut self, dst: GP, src: GP) {
        self.inst.push(AsmInst::NotToBool { dst, src });
    }

    /// Emit `dst <- lhs <kind> !!rhs` on a Ruby bool `lhs`; see
    /// [`AsmInst::BoolBinOp`].
    pub(crate) fn bool_binop(&mut self, kind: BinOpK, dst: GP, lhs: GP, rhs: GP) {
        self.inst.push(AsmInst::BoolBinOp { kind, dst, lhs, rhs });
    }

    /// Emit `Math.sqrt`: `fret <- sqrt(fsrc)`, deopting on a negative argument.
    /// Typed alternative to `inline`.
    pub(crate) fn math_sqrt(&mut self, fsrc: FPReg, fret: Option<FPReg>, deopt: AsmDeopt) {
        self.inst.push(AsmInst::MathSqrt { fsrc, fret, deopt });
    }

    /// Emit `Integer#succ`: `reg <- reg + 1` (tagged), deopting on overflow.
    /// Typed alternative to `inline`.
    pub(crate) fn integer_succ(&mut self, reg: GP, deopt: AsmDeopt) {
        self.inst.push(AsmInst::IntegerSucc { reg, deopt });
    }

    /// Emit `Kernel#block_given?` / `defined?(yield)`: `dst <- (a block was
    /// passed) ? given : none`. Typed alternative to `inline`; destroys
    /// `GP::Rdi`. The two values are baked into the code: they must be
    /// immediates or live forever.
    pub(crate) fn block_given(&mut self, dst: GP, given: Value, none: Value) {
        self.inst.push(AsmInst::BlockGiven { dst, given, none });
    }

    pub(crate) fn bc_index(&mut self, index: BcIndex) {
        self.push(AsmInst::BcIndex(index));
    }
}

///
/// Chain-based stack offset hint reused by every AsmInst that needs
/// "sum of frame sizes between frame A and frame B" — DynVar
/// access ([`AsmInst::LoadDynVarSpecialized`] /
/// [`AsmInst::StoreDynVarSpecialized`]) and specialized return /
/// break ([`AsmInst::MethodRetSpecialized`] /
/// [`AsmInst::BlockBreakSpecialized`]).
///
/// Pass 1 emits `Hint { ids, extra }`:
///
/// * `ids` — the chain of [`SpecializedId`]s. Resolved at the
///   pre-codegen pass into `sum(map[id])` — the frame *base* sizes.
/// * `extra` — bytes captured at AsmIr emission time that the
///   per-frame map cannot reproduce after pop. Currently this is
///   the cumulative `using_fpr.offset()` bump applied by every
///   active specialized call up the chain (each call temporarily
///   `+=`s its `using_fpr.offset()` to the caller frame's
///   `stack_offset`; we capture `current - base` for every frame in
///   the chain and sum the differences). Once
///   [`JitContext::specialized_compile`] stops doing the dynamic
///   `+=`/`-=` (e.g. when VirtFPReg-aware spill replaces
///   `using_fpr`), `extra` will be 0.
///
/// The pre-codegen resolve pass rewrites each `Hint` into
/// `Concrete(sum(map[id]) + extra)`. Code generation asserts
/// `Concrete(_)` and panics on a stray `Hint`.
///
///
/// Which non-local exit a JIT splice (issue #1185) is deferring across its
/// own frame's `ensure` body.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SplicedExitKind {
    /// `break` out of a block — delivered by `BlockBreakSpecialized`'s
    /// teardown at the region's `EnsureEnd`.
    Break,
    /// Non-local `return` out of a block — delivered by
    /// `MethodRetSpecialized`'s teardown at the region's `EnsureEnd`.
    MethodReturn,
}

impl SplicedExitKind {
    ///
    /// The marker a [`AsmInst::SplicedExitToOuter`] leaves in the return
    /// register so the landing at the host frame's call site recognizes
    /// the arrival (#1185, stage 2).
    ///
    /// A specialized call returns either a `Value` (never zero — `Value`
    /// is a `NonZeroU64`) or 0 for "error pending", which
    /// [`AsmInst::HandleError`] tests for. These two markers are neither:
    /// their low three bits are `000`, so a `Value` reading them would be
    /// a raw `*const RValue` — and no `RValue` ever lives at address 8 or
    /// 16 (the arena hands out 64-byte-aligned cells inside 256 KB pages).
    ///
    pub(crate) fn outer_tag(self) -> u64 {
        match self {
            Self::Break => 8,
            Self::MethodReturn => 16,
        }
    }
}

///
/// What a spliced region's `EnsureEnd` does with a parked exit of one
/// kind (issue #1185).
///
#[derive(Clone, Debug)]
pub(super) enum SplicedArm {
    /// The last `ensure` on the way out: tear down to the exit's target
    /// frame with the value in the accumulator (`BlockBreakSpecialized` /
    /// `MethodRetSpecialized`'s sequence) and `ret` it into the target's
    /// caller.
    Final { teardown: DynVarOffset },
    /// Another `ensure` is still owed further out: re-key the deferral on
    /// that host (`host` locates its LFP), tear down to the frame it
    /// called and `ret` the kind's marker into its landing — the tail of
    /// [`AsmInst::SplicedExitToOuter`], run from here instead of from the
    /// exit.
    Hop { host: DynVarOffset, callee: DynVarOffset },
}

///
/// Where an *outer* frame's `Sf` float view lives while the current frame
/// runs — the raw-f64 home a write-through store refreshes (outer-F
/// roadmap, stage 1'). A pool-resident fpr was saved into the owner's
/// in-progress call-site FP save area; a spilled one stayed in the
/// owner's own spill slot. Emitted as `Hint` (the callee's save layout is
/// recorded only when the call site is emitted, after this instruction);
/// the pre-codegen resolve pass turns it into a single rbp-relative
/// displacement — or `Concrete(None)` when the binding was widened after
/// emission (the recorded layout no longer saves the fpr), which elides
/// the now-dead store.
///
///
/// The raw-f64 value a [`AsmInst::StoreOuterFprHomeF`] writes: a
/// current-frame fpr, or an immediate (a const-folded Float store — e.g.
/// `x = n * 0.5` with a monomorphic `n` folds to `C`, so there is no fpr
/// to read).
///
#[derive(Debug, Clone, Copy)]
pub(crate) enum OuterFprSrc {
    Fpr(crate::codegen::FPReg),
    /// `f64::to_bits` of the folded value.
    Imm(u64),
}

#[derive(Debug, Clone)]
pub(crate) enum OuterFprHome {
    Hint {
        /// Chain to the owner frame's rbp (same encoding as [`DynVarOffset`]).
        ids: Vec<super::context::SpecializedId>,
        extra: usize,
        /// The owner frame (`ids[0]`), for the frame-size lookup.
        owner: super::context::SpecializedId,
        /// The owner's direct-callee instance — the call site whose FP
        /// save area holds the owner's pool registers.
        callee: super::context::SpecializedId,
        /// The owner-file fpr whose home is refreshed.
        fpr: crate::codegen::FPReg,
        /// Where the owner's pool registers are saved when the owner is a
        /// frameless frame (`compile/frameless_call.rs`, "Iterators"): its
        /// call-site save area is not at the bottom of a native frame of
        /// its own, but below the native frame it runs in (`framed`) and
        /// every frameless call's save between that frame and the owner
        /// (`windows`, the frameless frames up to and including the owner,
        /// whose window displacements sum to `deltas`). `None` for a
        /// framed owner.
        windowed: Option<WindowedOwner>,
    },
    Concrete(Option<i64>),
}

/// See `OuterFprHome::Hint::windowed`.
#[derive(Debug, Clone)]
pub(crate) struct WindowedOwner {
    pub(crate) framed: super::context::SpecializedId,
    pub(crate) windows: Vec<super::context::SpecializedId>,
    pub(crate) deltas: usize,
}

impl OuterFprHome {
    pub(crate) fn unwrap_concrete(&self) -> Option<i64> {
        match self {
            OuterFprHome::Concrete(o) => *o,
            OuterFprHome::Hint { .. } => {
                panic!("OuterFprHome::Hint reached code generation — resolve pass did not run")
            }
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) enum DynVarOffset {
    Hint {
        ids: Vec<super::context::SpecializedId>,
        extra: usize,
    },
    Concrete(usize),
}

impl DynVarOffset {
    pub(crate) fn unwrap_concrete(&self) -> usize {
        match self {
            DynVarOffset::Concrete(o) => *o,
            DynVarOffset::Hint { ids, extra } => panic!(
                "DynVarOffset::Hint(ids={:?}, extra={}) reached code generation — resolve pass did not run",
                ids, extra
            ),
        }
    }
}

///
/// Bytes the JIT prologue should subtract from `rsp` for a frame.
///
/// Pass 1 emits `Hint(id)` — the current frame's [`SpecializedId`].
/// The pre-codegen resolve pass derives the byte count from the
/// frame's recorded `stack_offset` once it is finalised (so that
/// future spill slots growing the frame size feed through to the
/// prologue subq automatically). Code generation asserts
/// `Concrete(_)`.
///
#[derive(Debug, Clone)]
pub(crate) enum PrologueOffset {
    Hint(super::context::SpecializedId),
    Concrete(usize),
}

impl PrologueOffset {
    pub(crate) fn unwrap_concrete(&self) -> usize {
        match self {
            PrologueOffset::Concrete(o) => *o,
            PrologueOffset::Hint(id) => panic!(
                "PrologueOffset::Hint({:?}) reached code generation — resolve pass did not run",
                id
            ),
        }
    }
}

///
/// How far below `rbp`/`x29` the Loop JIT entry should pin `rsp`/`sp`:
/// the frame's local area, `total - PROLOGUE_OVERHEAD`.
///
/// It is an *absolute* depth rather than a delta because the entry
/// cannot trust the `sp` it inherits: a loop body is reached by
/// `loop_start` from either producer of a Ruby frame, and the two do not
/// reserve the same thing (see `Codegen::emit_loop_jit_rsp_bump`).
///
/// Pass 1 emits `Hint(id)` — the current frame's [`SpecializedId`]. The
/// pre-codegen resolve pass reads that frame's recorded `total`, so
/// VirtFPReg spill space added to the frame's size flows through to the
/// pinned depth automatically.
///
#[derive(Debug, Clone)]
pub(crate) enum LoopRspOffset {
    Hint(super::context::SpecializedId),
    Concrete(usize),
}

impl LoopRspOffset {
    pub(crate) fn unwrap_concrete(&self) -> usize {
        match self {
            LoopRspOffset::Concrete(o) => *o,
            LoopRspOffset::Hint(id) => panic!(
                "LoopRspOffset::Hint({:?}) reached code generation — resolve pass did not run",
                id
            ),
        }
    }
}

/// How `AsmInst::HashProbe` obtains the key's bucketing digest.
#[derive(Debug, Clone, Copy)]
pub(crate) enum ProbeDigest {
    /// Call the digest leaf (`fn(key_bits) -> digest`) at run time.
    Call(u64),
    /// Like `Call`, through a site-local last-key memo: the emitted
    /// probe keeps one `(last_key, last_digest)` word pair in JIT data,
    /// answers an identity-matching key without calling the leaf, and
    /// re-memoizes only *frozen* keys (identity + frozen permanence is
    /// what makes a later hit's digest valid without re-reading the
    /// bytes; a mutable key is digested every time, exactly as `Call`).
    /// The key must be a heap value — the emitter reads its header
    /// flag. The GC zeroes every registered key word
    /// (`vm::zero_probe_memos`) so a collected key's recycled address
    /// can never alias a hit.
    CallMemoized(u64),
    /// The digest, computed at compile time from a `LinkMode::C` key —
    /// a frozen String literal or a folded constant. The mixer seed is
    /// per process (`RubyRandomState::new`), and the JIT compiles in
    /// the process it emits for, so the baked value is the map's.
    Const(u64),
}

///
/// Which extreme an elided `[a, b, …].min` / `.max` computes, and in which
/// order it hands each pair to `<=>` (`AsmInst::ArrayMinMax`).
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum MinMaxOp {
    /// `Array#min` on an Array: `best <=> v`.
    Min,
    /// `Array#max` on an Array: `best <=> v`.
    Max,
    /// `[a, b].min` written on the literal (`CallSiteInfo::newarray_recv`):
    /// `v <=> best`.
    NewarrayMin,
    /// `[a, b].max` written on the literal: `v <=> best`.
    NewarrayMax,
}

impl MinMaxOp {
    pub(crate) fn new(is_min: bool, newarray: bool) -> Self {
        match (is_min, newarray) {
            (true, false) => Self::Min,
            (false, false) => Self::Max,
            (true, true) => Self::NewarrayMin,
            (false, true) => Self::NewarrayMax,
        }
    }

    /// The runtime function that computes it.
    pub(crate) fn func(self) -> usize {
        use crate::codegen::runtime;
        (match self {
            Self::Min => runtime::opt_array_min,
            Self::Max => runtime::opt_array_max,
            Self::NewarrayMin => runtime::opt_newarray_min,
            Self::NewarrayMax => runtime::opt_newarray_max,
        }) as *const () as usize
    }
}

/// How the arguments of a `yield` become the parameters of its block
/// when that is known at run time only
/// (`compile::method_call::yield_fill`).
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct YieldFill {
    /// `yield(x.., *xs)`: the number of arguments before the `*splat`,
    /// the site's last one. `None`: `yield x`.
    pub splat: Option<usize>,
    /// The block takes a lone argument apart (`{ |a, b| .. }`), and what
    /// the site passes can be one: an Array is spread, any other value
    /// is the first parameter. The flag inside: the compiler has proved
    /// that none of the six immediate classes converts with `to_ary`, so
    /// an immediate is bound without the question.
    pub lone: Option<bool>,
}

impl YieldFill {
    /// The number of arguments before a `*splat`.
    pub(crate) fn lead(&self) -> usize {
        self.splat.unwrap_or(0)
    }

    /// Whether the one argument before the `*splat` has to be looked at
    /// when the splat is empty: it is then a lone argument.
    pub(crate) fn lone_lead(&self) -> bool {
        self.splat == Some(1) && self.lone.is_some()
    }
}

/// What `AsmInst::YieldArrayExpand` puts into the frame of a block.
/// Parameters are named by their index (`LFP_ARG0 + 8 * index`).
#[derive(Debug, Clone)]
pub(crate) struct YieldFrameFill {
    pub fill: YieldFill,
    /// The site's first argument.
    pub args: SlotId,
    /// Where the elements of an Array go. `None`: to the runtime.
    pub spread: Option<SpreadFill>,
    /// The parameter a value that is not spread binds to.
    pub value: usize,
    /// The parameters that are then nil (required and post ones).
    pub nil: Vec<usize>,
    /// The optional parameters left unset, for the block to default.
    pub unset: Vec<usize>,
    /// The rest parameter, which is then an empty Array.
    pub rest: Option<usize>,
}

/// The parameters of a block without post parameters, for values that
/// bind to them one for one: nil (required) or unset (optional) past the
/// last value, and the surplus into the rest.
#[derive(Debug, Clone, Copy)]
pub(crate) struct SpreadFill {
    pub req: usize,
    pub reqopt: usize,
    /// The rest parameter; not an explicit one (`|a,|`), it is there to
    /// drop the surplus and nothing reads it.
    pub rest: Option<(usize, bool)>,
}

///
/// One instruction of the AsmIR.
///
/// A unit holds one of these per instruction of every body inlined into
/// it until its back end has run — 468,015 of them for ruby-bench's
/// 30k_methods, whose 31,000 inlined bodies are one unit — so its size is
/// the size of the largest variant times that. The payloads only a few
/// variants carry (a [`WriteBack`], a [`ChainExitSpec`], an
/// [`OuterFprHome`], a `rubymap::EntriesLayout`) are boxed for that
/// reason: by value they made every instruction 208 bytes.
///
#[derive(Debug)]
pub(super) enum AsmInst {
    BcIndex(BcIndex),
    Label(JitLabel),
    Unreachable,
    /// move reg to stack
    RegToStack(GP, SlotId),
    /// move reg to the slot's home addressed via the **LFP (r14)**, not the
    /// native frame pointer (rbp). On x86 ordinary `RegToStack` writes
    /// `[rbp - rbp_local(slot)]`; that is the *stack* frame, which becomes
    /// stale after a callee moves this frame to the heap (`move_frame_to_heap`,
    /// e.g. a block captured into a Proc). The result of such a capturing call
    /// must instead land on whichever frame is live afterwards — the heap copy
    /// when captured, the stack frame otherwise — which is exactly what the LFP
    /// (reloaded from `cfp.lfp` after the call) points at. aarch64 already
    /// addresses every slot via the LFP, so there this is identical to
    /// `RegToStack`. See the capture-deopt analysis in `doc/arch_difference.md`.
    RegToLfpStack(GP, SlotId),

    /// move reg to stack
    StackToReg(SlotId, GP),
    LitToReg(Value, GP),

    /// move reg to reg
    RegMove(GP, GP),
    RegAdd(GP, i32),
    RegSub(GP, i32),
    /// movq [rsp + (ofs)], R(r);
    RegToRSPOffset(GP, i32),
    /// movq [rsp + (ofs)], 0;
    ZeroToRSPOffset(i32),
    /// movq [rsp + (ofs)], (i);
    U64ToRSPOffset(u64, i32),

    FprMove(FPReg, FPReg),
    FprSwap(FPReg, FPReg),
    FloatBinOp {
        kind: BinOpK,
        binary_fpr: (FPReg, FPReg),
        dst: FPReg,
    },
    /// `dst <- lhs <op> rhs` where `rhs` is a constant: no FP register
    /// holds it (x86-64 reads it as `[rip + const]`).
    FloatBinOpImm {
        kind: BinOpK,
        lhs: FPReg,
        rhs: f64,
        dst: FPReg,
    },
    /// `dst <- <op> src`. `src` and `dst` may be the same register.
    FloatUnOp {
        kind: UnOpK,
        src: FPReg,
        dst: FPReg,
    },

    ///
    /// Move f64 to fpr.
    ///
    F64ToFpr(f64, FPReg),
    ///
    /// Move *i*(i63) to the stack slot *reg* and VirtFPReg(*x*).
    ///
    I64ToBoth(i64, SlotId, FPReg),
    ///
    /// Generate convert code from VirtFPReg to Both.
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - rcx
    ///
    FprToStack(FPReg, SlotId),
    ///
    /// Hand the specialized body's return value to its call site as a raw
    /// f64 in the float-return register, in place of a boxed `rax`.
    ///
    /// Emitted as the last instruction of a return segment, after every
    /// bridge write: `f64_to_val` uses the same scratch registers, so
    /// anything emitted afterwards would destroy the value.
    ///
    /// ### out
    /// - float-return register: f64
    /// - rax: a non-zero placeholder, so the call site's `handle_error`
    ///   (which tests rax for the error signal) reads "no error"
    ///
    FloatRetStore(OuterFprSrc),
    ///
    /// Read back what [`AsmInst::FloatRetStore`] left, into this frame's
    /// *dst*. Emitted at the call site after the fpr save area is
    /// restored, which touches only the pool.
    ///
    FloatRetLoad(FPReg),
    ///
    /// Stage a specialized call's float argument in the pool register the
    /// callee's entry state binds it to (`JitContext::plan_float_args`).
    /// Both ids are pool ids, whose physical register is the same in
    /// every frame, so this one instruction spans the call boundary.
    ///
    /// Emitted last in `set_arguments`: everything the pool survives from
    /// here to the callee's entry poll is the plan's premise.
    ///
    FloatArgMove { src: FPReg, dst: FPReg },
    ///
    /// Move Value *v* to stack slot *reg*.
    ///
    /// ### destroy
    /// - rax
    ///
    LitToStack(Value, SlotId),
    ///
    /// Deep copy *v* and store it to `rax`.
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - caller save registers
    ///
    DeepCopyLit(Value, UsingFpr),
    /*///
    /// Convert Value to f64.
    ///
    /// go to *deopt* if *reg* was neither Float nor Fixnum(i63).
    ///
    /// ### in
    ///
    /// - R(*reg*): Value
    ///
    /// ### out
    ///
    /// - fpr(*fpr*)
    ///
    /// ### destroy
    ///
    /// - rax, rdi, R(*reg*)
    ///
    NumToFpr(GP, VirtFPReg, AsmDeopt),*/
    ///
    /// Convert Fixnum to f64.
    ///
    /// ### in
    /// - R(*reg*): Value
    ///
    /// ### out
    /// - fpr(*fpr*)
    ///
    /// ### destroy
    /// - R(*reg*)
    ///
    FixnumToFpr(GP, FPReg),
    ///
    /// Float guard and unboxing.
    ///
    /// Unbox a Float Value and return f64.
    ///
    /// If the input Value was not Float, go to *deopt*.
    ///
    /// ### in
    ///
    /// - R(*reg*): Value
    ///
    /// ### out
    ///
    /// - fpr(*fpr*)
    ///
    /// ### destroy
    ///
    /// - rax, rdi
    ///
    FloatToFpr(GP, FPReg, AsmDeopt),
    /// As `FloatToFpr`, converting a fixnum instead of leaving. With the
    /// flag (a comparison), a fixnum outside `[-2**53, 2**53)`, which the
    /// conversion would round, leaves too.
    NumericToFpr(GP, FPReg, AsmDeopt, bool),

    ///
    /// Class version guard for JIT.
    ///
    /// Check the cached class version.
    /// If different, jump to `deopt`.
    ///
    /// ### destroy
    /// - rax
    ///
    GuardClassVersion {
        position: Option<BytecodePtr>,
        with_recovery: bool,
        deopt: AsmDeopt,
    },
    GuardClassVersionSpecialized {
        idx: usize,
        deopt: AsmDeopt,
    },
    ///
    /// Type guard.
    ///
    /// Generate type guard for *class_id*.
    /// If the type was not matched, go to *deopt*.
    ///
    /// ### in
    /// - R(*reg*): Value
    ///
    GuardClass(GP, CachedClass, AsmDeopt),
    /// Class-set guard: pass when R(*reg*)'s runtime class is any of the
    /// listed classes, deopt otherwise. For polymorphic call sites whose
    /// observed receiver classes (PMC ∪ inline cache) all re-resolve to one
    /// `FuncId` at compile time — the whole set shares a single target, so
    /// one membership guard replaces the per-class deopt.
    GuardClassIn(GP, Box<[CachedClass]>, AsmDeopt),
    GuardObjTy(GP, ObjTy, AsmDeopt),
    ///
    /// `R(reg).is_a?(class)`: the inline `Module#===` behind `case … when
    /// Klass` / `Klass === v` with a constant receiver. With *flags* the
    /// answer is left in the condition flags for the branch that follows
    /// (equal: it is one), otherwise `rax <- Value::bool(answer)`.
    ///
    /// - An immediate is answered from *imm*, the answers of the six
    ///   classes immediates have, which the emitter worked out at compile
    ///   time and recorded for the class-version salvage
    ///   (`JitContext::assume_ancestry`): one test of the tag bits when
    ///   they all agree, as for every class but the numeric and the
    ///   special ones.
    /// - A heap value's class id is read from its header. For a class
    ///   target, *depth* is where the target stands in the class displays
    ///   (`ClassInfoTable::displays`) and the answer is one compare of
    ///   the display of the value's class at that depth. Otherwise
    ///   (a module, a singleton class) the class object — from the
    ///   class-object mirror (`GLOBALS_CLASS_OBJECTS`) — is walked up the
    ///   superclass chain (`MODULE_OFFSET_SUPERCLASS` /
    ///   `MODULE_OFFSET_CLASS_ID`) until *class* or the root.
    ///
    /// The heap half reads everything at run time, so an `include` after
    /// compile is seen without a recompile; the baked assumptions are that
    /// `class.===` is the builtin and *imm*, which the emitter records.
    /// With *exact* the question is `instance_of?` instead: *class* has to
    /// be the last entry of the display, which is the class the value was
    /// made of whether it has a singleton class or not. Only for a class
    /// with a *depth*, and with an *imm* that answers the same question.
    ///
    /// Clobbers rax and rcx (x9–x11 on aarch64); *reg* must be neither.
    ///
    KindOfConst {
        reg: GP,
        class: ClassId,
        imm: ImmediateIsA,
        depth: Option<u32>,
        exact: bool,
        flags: bool,
    },
    ///
    /// Deopt unless the value in rdi calls the any-receiver builtin of name
    /// *bit* (`InlineTable::native_target_bit`) by that name, whatever its
    /// class: the one guard of a call site that has seen several classes
    /// and one builtin (`JitContext::native_target_call`).
    ///
    /// An immediate passes: that the classes immediates have call the
    /// builtin is the emitter's to check and to record, and the code runs
    /// behind a class version guard. A heap value's class id selects a word
    /// of `ClassInfoTable::native_targets`, which has the class version it
    /// was filled in at and a bit per name. A bit that is not there is asked
    /// for out of line (`runtime::jit_native_target`), saving and restoring
    /// *using_fpr* around the C call.
    ///
    /// Keeps rdi; clobbers rax and rcx (x9-x11 on aarch64), and whatever a C
    /// call does.
    ///
    GuardNativeTarget {
        bit: u32,
        using_fpr: UsingFpr,
        deopt: AsmDeopt,
    },
    ///
    /// `rax <- Value::bool(rdi.respond_to?(name, include_all))` by the
    /// receiver's class, from the site's table of answers (*cache*, a
    /// `runtime::GenericSendCache` by address, with an answer in the place
    /// of a target). A class that is not in it, or not as of this class
    /// version, is asked about by `runtime::jit_respond_to`; deopt when it
    /// cannot tell without running Ruby code.
    ///
    RespondTo {
        cache: u64,
        name: IdentId,
        include_all: bool,
        using_fpr: UsingFpr,
        deopt: AsmDeopt,
    },
    ///
    /// `rax <- Value::bool(class(reg) ∈ classes)`: the class-membership
    /// test of `GuardClassIn` as a boolean instead of a side exit. The
    /// predicate generators (`is_a?` / `instance_of?` / `respond_to?`)
    /// emit it under a membership guard whose classes answer differently,
    /// chaining over whichever of the answering sets is smaller. Clobbers
    /// rax (x86 also scratches it mid-chain); *reg* must not be rax.
    ///
    ClassInToBool(GP, Box<[CachedClass]>),
    GuardCapture(AsmDeopt),
    /// In place of `GuardCapture` when the next instruction is a plain
    /// `ret` of *slot*: if the frame was captured, copy *slot* from the
    /// live copy (via the LFP) back into the stack slot the `ret` reads,
    /// instead of deopting to run that `ret` in the VM.
    ReloadIfCaptured(SlotId),

    Ret,
    BlockBreak(BytecodePtr),
    MethodRet(BytecodePtr),
    BlockBreakSpecialized {
        /// Bytes between the current rbp and the iter caller's rbp.
        /// Emitted as `DynVarOffset::Hint(...)` and resolved before
        /// code generation — see [`DynVarOffset`].
        rbp_offset: DynVarOffset,
    },
    MethodRetSpecialized {
        /// Bytes between the current rbp and the method caller's
        /// rbp. Emitted as `DynVarOffset::Hint(...)` and resolved
        /// before code generation — see [`DynVarOffset`].
        rbp_offset: DynVarOffset,
    },
    Raise,
    EnsureEnd {
        /// The `EnsureEnd` instruction's own pc, for the re-raise path's
        /// exception-table lookup in `handle_error`.
        pc: BytecodePtr,
        /// When this region has JIT-spliced non-local exits (issue #1185),
        /// what the dispatch does with a parked exit of each kind — deliver
        /// it, or hand it on to the next `ensure` on the way out. Both
        /// `None` keeps the plain two-way (continue / re-raise) form.
        spliced_break: Option<Box<SplicedArm>>,
        spliced_ret: Option<Box<SplicedArm>>,
    },
    ///
    /// A JIT-spliced non-local exit whose `ensure` body lives in an
    /// *intermediate* frame of the inlined chain (issue #1185, stage 2).
    ///
    /// Build and defer the break / method-return error for the value in
    /// rdx — keyed on the host frame's LFP, which `host` locates — then
    /// tear the machine frames down to the host's call site and return
    /// into it with [`SplicedExitKind::outer_tag`] in the return register,
    /// where the host's [`Self::SplicedExitLanding`] takes over. When the
    /// error degenerates (a `LocalJumpError`), or resolves to a target
    /// other than the one the static teardown was built for, nothing is
    /// torn down and the generic raise runs from this exit's own `pc`.
    ///
    /// ### in
    /// - rdx: the exit value
    ///
    SplicedExitToOuter {
        kind: SplicedExitKind,
        /// Bytes between the current rbp and the *host* frame's rbp —
        /// the frame whose `ensure` runs. Used to read the host's LFP.
        host: Box<DynVarOffset>,
        /// Bytes between the current rbp and the rbp of the frame the
        /// host called: the teardown sets rbp there and `leave; ret`s,
        /// which lands exactly at the host's call site.
        callee: Box<DynVarOffset>,
        /// Bytes between the current rbp and the rbp of the frame the
        /// exit's *target* is, as the JIT laid the chain out: the
        /// defining frame for a `break`, the home method for a `return`.
        /// Its LFP is handed to the runtime, which built the error from
        /// the frame's style at run time, to confirm the two agree before
        /// anything is torn down.
        expect: DynVarOffset,
        pc: BytecodePtr,
    },
    ///
    /// The host-side half of [`Self::SplicedExitToOuter`]: emitted right
    /// after a specialized call that a nested exit splices through, it
    /// recognizes the marker in the return register and branches to
    /// *dest* — the outline bridge into this frame's shared `ensure`
    /// body. A normal return falls through untouched.
    ///
    SplicedExitLanding {
        kind: SplicedExitKind,
        dest: JitLabel,
    },
    ///
    /// Conditional branch
    ///
    /// When *kind* is BrKind::BrIf, jump to *dst* if the Value in `rax` is true.
    ///
    /// ### in
    /// - rax: Value
    ///
    CondBr(BrKind, JitLabel),
    NilBr(JitLabel),
    ///
    /// Unconditional branch to *dst*.
    ///
    /// Unlike [`Self::Deopt`] this targets ordinary code, so it is *not* an
    /// `is_unconditional_terminator`: a class-dispatch arm ends with one to
    /// funnel into the shared merge point, and the merge label that follows
    /// is reached by fall-through from the last arm.
    ///
    Br(JitLabel),
    /// Class dispatch arm: fall through when *r*'s runtime class is *class*,
    /// branch to *dst* otherwise.
    ///
    /// The same comparison [`Self::GuardClass`] emits, but the miss lands on
    /// an ordinary label — the next arm of a class dispatch, e.g. the
    /// polymorphic `[]` in `compile/index.rs` — rather than a side exit.
    /// Unlike a guard it therefore proves nothing about the value on the
    /// *branch-taken* path; the taken path's state is the caller's
    /// business.
    ///
    BrClassNe(GP, CachedClass, JitLabel),
    ///
    /// Dispatch arm over a *set* of classes: fall through when `GP`'s runtime
    /// class is any of them, branch to the label otherwise.
    ///
    /// [`AsmInst::GuardClassIn`] with the miss sent to the next arm instead of
    /// a side exit — the same relationship [`AsmInst::BrClassNe`] has to
    /// `GuardClass`. A miss here is control flow, not a guard failure, so the
    /// `profile` recorder must not book it as one.
    ///
    BrClassNotIn(GP, Box<[CachedClass]>, JitLabel),
    CheckLocal(JitLabel),
    CheckKwRest(SlotId),
    OptCase {
        max: u16,
        min: u16,
        else_label: JitLabel,
        branch_labels: Box<[JitLabel]>,
    },

    Preparation,
    ///
    /// [`SELF_IVAR_BASE`] <- the buffer of `self`'s heap ivar table
    /// (`self.var_table.ptr`). Emitted by [`AsmIr::self_ivar_base`] only.
    ///
    LoadSelfIVarBase,
    ///
    /// Put a bytecode pointer of this unit into [`SELF_IVAR_BASE`]. On
    /// x86-64 the register is `r13`, which `yield` and `class` definitions
    /// hand on (minus 16) as the call site's bytecode pointer without
    /// setting it first (`call_funcdata`); a cached run may have left an
    /// ivar buffer there. No code on aarch64, whose base register is x24.
    ///
    ReleaseSelfIVarBase {
        // Read by the x86-64 lowering only.
        #[cfg_attr(target_arch = "aarch64", allow(dead_code))]
        pc: BytecodePtr,
    },
    ///
    /// Loop JIT entry rsp bump. Emits `subq rsp, X` where `X` is the
    /// JIT-managed spill region for this Loop frame (the existing
    /// invoker / interpreter prologue is left untouched). The
    /// matching `addq rsp, X` is emitted by `side_exit_with_label`
    /// at every deopt / loop-natural-exit handler, using the same
    /// resolved value (carried through `AsmInfo::loop_jit_spill_bytes`).
    ///
    LoopJitRspBump {
        offset: LoopRspOffset,
    },

    ///
    /// Initialize function frame.
    ///
    /// ### stack pointer adjustment
    /// - `prologue_offset` bytes (resolved before code generation)
    ///
    Init {
        info: Box<FnInitInfo>,
        ///
        /// Byte count for the prologue `subq rsp, _`. Emitted as
        /// `PrologueOffset::Hint(current_frame_id)` and rewritten
        /// to `PrologueOffset::Concrete(_)` by the resolve pass once
        /// the frame's final `stack_offset` is known. `info.stack_offset`
        /// is retained for non-JIT callers; the JIT codegen uses this
        /// field instead.
        ///
        prologue_offset: PrologueOffset,
    },
    ///
    /// Deoptimize and fallback to interpreter.
    ///
    Deopt(AsmDeopt),
    ///
    /// Deoptimize and after several times, recompile whole method or loop..
    ///
    RecompileDeopt {
        position: Option<BytecodePtr>,
        deopt: AsmDeopt,
        /// Error side-exit reached when the recompile itself raises (a Rust
        /// `panic!` during recompilation, caught at the `extern "C"` boundary
        /// and turned into a Ruby `FatalError`). `None` on x86, which
        /// recompiles in place and never returns an error here.
        error: Option<AsmError>,
        reason: RecompileReason,
    },
    RecompileDeoptSpecialized {
        idx: usize,
        deopt: AsmDeopt,
        reason: RecompileReason,
    },
    ///
    /// Handle error.
    ///
    /// Check *rax*, and if it is 0, go to 'error'.
    ///
    HandleError(AsmError),
    ///
    /// Check *rax*, and if it is 0, deopt: the exit of a pure helper
    /// (one that runs no Ruby code) that declined to answer.
    ///
    DeoptIfNull(AsmDeopt),
    ///
    /// Save floating point registers in use.
    ///
    /// ### stack pointer adjustment
    /// - -`using_fpr`.offset()
    ///
    FprSave(UsingFpr, bool),
    ///
    /// Restore floating point registers in use.
    ///
    FprRestore(UsingFpr, bool),
    ///
    /// Execute GC.
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    /// ### destroy
    /// - rax, rcx
    /// - stack
    ///
    ExecGc {
        write_back: Box<WriteBack>,
        error: AsmError,
        /// Taken when the poll returns `executor::POLL_DEOPT`: the body
        /// was evicted while the frame waited here. See
        /// [`AsmIr::new_poll_deopt`].
        deopt: AsmDeopt,
        /// The poll's instruction (`executor::PollSite::Compiled`).
        site: BytecodePtr,
    },
    ///
    /// The loop-head poll of a frameless body: take *deopt* (a
    /// materializing exit) when the poll word is armed, and do nothing
    /// else. See the "Loops" section of `compile/frameless_call.rs`.
    ///
    PollExit(AsmDeopt),
    ///
    /// Take *deopt* unless `Proc#call` is still the builtin
    /// (`Store::proc_call_redefined`): what lets a frameless method fold
    /// `blk.call` on its `&block` parameter into a `yield`
    /// (`JitContext::frameless_block_param`). Touches no register but a
    /// scratch one (aarch64: x9) and the flags.
    ///
    GuardProcCall(AsmDeopt),
    ///
    /// `Coverage`: add one to the counter at this address
    /// (`crate::coverage`). Uses rax / x9, x10 and the flags only.
    ///
    Cover(usize),
    ///
    /// Check stack overflow.
    ///
    /// ### in
    /// - rbx: &mut Executor
    ///
    CheckStack {
        write_back: Box<WriteBack>,
        error: AsmError,
    },
    ///
    /// Set self, req, opt and rest arguments on the callee frame.
    ///
    /// ### out
    /// - rax: None for error.
    ///
    /// ### destroy
    /// - caller save registers
    ///
    SetArguments {
        callid: CallSiteId,
        callee_fid: FuncId,
    },

    ///
    /// Specialized argument setup for a forwarding call `g(x.., ...)`
    /// and for a plain trailing-splat call `g(x.., *ary)`.
    ///
    /// `f`'s `...` rest (or the splat operand) is already an `Array` at
    /// `args + lead_num`, with `lead_num` ordinary leading args at
    /// `args .. args+lead_num`. When the runtime array length is one `g`
    /// takes (`FuncInfo::splat_layout`: its required arity minus
    /// `lead_num` exactly for a req-only callee, anything its optional
    /// parameters or its `*rest` cover otherwise), copy the leading args
    /// and then the array elements straight into the callee frame with
    /// no `Array` re-parse; optional parameters past the elements get
    /// the `None` sentinel, the surplus becomes the rest `Array`, keyword
    /// parameters stay unbound. Any guard miss (`args+lead_num` not an
    /// `Array`, a length `g` does not take, a `ruby2_keywords` Hash as
    /// the last element, or a non-nil forwarded kw-rest) goes to the
    /// runtime binder — the forwarding helper for a forwarding site,
    /// `jit_generic_set_arguments` otherwise — which binds the whole
    /// frame again, so no rollback is needed.
    ///
    /// ### out
    /// - rax: None for error.
    ///
    /// ### destroy
    /// - caller save registers
    ///
    SetArgumentsForwarded {
        callid: CallSiteId,
        callee_fid: FuncId,
        recv: SlotId,
        args: SlotId,
        lead_num: usize,
        kwrest_guard: Option<SlotId>,
        /// D1: when `Some((src, len))` the trampoline's `...` rest array
        /// is an elided object (`VirtualSrc::CallerSlots` over the caller's
        /// window) — copy the `len` forwarded positionals straight
        /// from the caller source slots `src..src+len` (read via the
        /// caller `rbp` saved at `[rbp]`) instead of loading/length-
        /// guarding `f`'s rest `Array`. No fallback (the structural gate
        /// guarantees exact arity and a nil forwarded `**kwrest`).
        deferred_src: Option<(SlotId, u16)>,
        /// K1: per-callee-kw-param caller source slots when the
        /// trampoline's deferred literal keywords statically bind to the
        /// callee's declaration. `route[i]` is the caller slot feeding
        /// callee kw param `i` (at `kw_reg_pos() + i`), or `None` for an
        /// absent optional keyword (0-filled; the callee prologue runs
        /// its default). Only ever `Some` together with `deferred_src`.
        kw_route: Option<Box<[Option<SlotId>]>>,
    },

    ///
    /// Argument setup for a forwarding call `g(x.., ...)` whose callee
    /// is a `no_keyword` iseq with opt/post/rest (rest-array allocation
    /// is unavoidable, so handled by the specialized runtime helper
    /// `jit_forwarded_set_arguments` rather than inline asm). Same asm
    /// shape as `SetArguments`, different call target.
    ///
    /// ### out
    /// - rax: None for error.
    ///
    /// ### destroy
    /// - caller save registers
    ///
    SetArgumentsForwardedHelper {
        callid: CallSiteId,
        callee_fid: FuncId,
    },

    ///
    /// Set up a callee method frame for send.
    ///
    /// ### destroy
    /// - rax
    ///
    SetupMethodFrame {
        meta: Meta,
        callid: CallSiteId,
        outer_lfp: Option<Lfp>,
    },
    ///
    /// Set up a callee block frame for yield.
    ///
    /// ### destroy
    /// - rax, rdi
    ///
    SetupYieldFrame {
        meta: Meta,
        outer: usize,
    },
    ///
    /// The home of the block a frameless `yield` runs
    /// (`compile/frameless_call.rs`): rax <- the LFP of the frame `outer`
    /// control-frame hops above the current one (the frame that owns the
    /// block literal), rdi <- its `self`. The yield site stores them into
    /// the block's window — the LFP as the window's `LFP_OUTER` header word,
    /// which a materializing exit of the block keeps, and `self` as its
    /// slot 0.
    ///
    /// ### destroy
    /// - rax, rdi
    ///
    YieldOuterLfp {
        outer: usize,
    },
    ///
    /// `YieldOuterLfp` for a block whose home is a frameless frame of the
    /// unit, or the framed frame the frameless chain runs in: a `yield`
    /// from a frameless iterator (`compile/frameless_call.rs`, "Iterators").
    /// The home has no control frame of its own to walk to — or it does,
    /// but it is the native frame being emitted — so its LFP is static:
    /// rax <- the LFP of the frame being emitted, `up` bytes up (the sum
    /// of the window displacements between it and the home), rdi <- its
    /// `self`.
    ///
    /// ### destroy
    /// - rax, rdi
    ///
    YieldWindowLfp {
        up: i32,
    },

    ///
    /// Call method
    ///
    /// ### in
    /// - r13: receiver: Value.
    ///
    /// ### destroy
    /// - caller save registers
    ///
    Call {
        callee_fid: FuncId,
        /// The receiver class this call site *proved* (class-version +
        /// single-class receiver guard precede the call) — the precondition
        /// for dispatching straight to that class's JIT body, skipping the
        /// wrapper's `self.class` re-guard. `None` when the site only
        /// narrowed the receiver to a *set* (a `GuardClassIn` class-set
        /// guard, a multi-class PIC dispatch arm): the call must then go
        /// through the callee's wrapper entry, which re-dispatches on the
        /// actual class at runtime. Baking one member's body in would run
        /// it for every other member — observed as `nil` ivar reads when
        /// two subclasses with different ivar layouts shared an inherited
        /// method behind one dispatch arm.
        recv_class: Option<ClassId>,
        evict: AsmEvict,
        pc: BytecodePtr,
    },
    ///
    /// Call specialized method
    ///
    /// ### in
    /// - rdi: receiver: Value
    ///
    /// ### destroy
    /// - caller save registers
    ///
    SpecializedCall {
        entry: JitLabel,
        evict: AsmEvict,
    },
    ///
    /// Run a frameless specialized callee (`AsmInfo::frameless`) inline:
    /// its body (`Codegen::inline_bodies[spec_id]`) is emitted right here,
    /// addressing the window the caller reserved for it `delta` bytes down
    /// through a frame displacement (`jitgen::fdisp`), so the callee's
    /// slots, header and spills are addressed exactly as they would be in
    /// a frame of its own. The caller's live fprs (`using_fpr`, saved before the
    /// window was filled) are restored on both ways out: the callee's
    /// `Ret` lands on the continuation with rax the return value (or xmm1
    /// the raw float). A side exit of the callee lands on `redo`, the
    /// caller's deopt at this very call, while the callee has done nothing
    /// observable; after that it *materializes* instead: it writes the
    /// control words that make the window a real frame, converts this
    /// frame to the interpreter as a call site would be by a chain deopt —
    /// `spec` is this frame's replay data at the call, exactly what a
    /// `ChainExit` carries — and resumes the callee in the interpreter
    /// (`Codegen::gen_frameless_materialize`).
    ///
    /// ### destroy
    /// - caller save registers
    ///
    InlineCall {
        spec_id: super::context::SpecializedId,
        delta: i32,
        redo: AsmDeopt,
        using_fpr: UsingFpr,
        spec: Box<ChainExitSpec>,
        /// The `LFP_BLOCK` word a frame of the callee would carry: the
        /// call site's literal block as `BlockHandler::from_caller`, or 0.
        /// A materializing exit writes it into the window's header, so the
        /// interpreter finds the block the call passed.
        block_handler: u64,
        /// A block run by a frameless `yield` whose window the yield site
        /// left without its home (`AbstractState::fill_yield_window`): the
        /// home's LFP is this many bytes above the block's LFP, and a
        /// materializing exit writes it as `LFP_OUTER` and the home's
        /// `self` as slot 0 (`InlineCtx::lazy_home`).
        lazy_home: Option<i32>,
    },
    /// `[slot] <- imm`, any 64-bit word: the header words of an inline
    /// callee's window (`0` and the callee's `Meta`), which `LitToStack`
    /// cannot write since they are not `Value`s.
    U64ToStack(u64, SlotId),
    /// Store the call-site bytecode pc into the outgoing cont-frame
    /// slot (`[rsp]` / `[sp]` == the callee frame's CFP+24, the slot
    /// Kernel#caller reads). The 16-byte cont-frame region itself is
    /// reserved by the preceding `FprSave(_, cont: true)` — whose xmm
    /// saves live *above* that region precisely so this store cannot
    /// clobber a live saved float — so this emits a plain store with
    /// no stack-pointer adjustment, keeping every frame-size /
    /// specialized-frame-distance computation unchanged.
    ContFramePc {
        call_site_pc: u64,
        /// A leaf call from a frameless body (`JitContext::leaf_call`):
        /// the body's iseq. The pc is then stored tagged
        /// (`executor::LEAF_CALL_PC_TAG`) with this word in the pad slot
        /// next to it, since the frame the callee finds as its caller is
        /// not the one the pc belongs to (`kernel::native_call_site`).
        window: Option<ISeqId>,
    },
    Yield {
        callid: CallSiteId,
        /// Statically simple call site: plain positional args, so the
        /// argument transfer takes the direct-copy path. The first
        /// argument slot and the number of arguments.
        simple: Option<(SlotId, usize)>,
        /// `recv.call(..)` on a Proc compiled as a yield
        /// (`proc_call_inline`): the slot of the Proc, called instead of
        /// the frame's block.
        proc: Option<SlotId>,
        /// The site's whole argument list is one `*splat`, in this slot:
        /// an Array of exactly the count a block with required
        /// parameters only takes is copied in line.
        splat: Option<SlotId>,
        error: AsmError,
        evict: AsmEvict,
    },
    ///
    /// Admission test of a generic send: deopt unless the receiver in
    /// `recv`'s stack home resolves the call site's name to a target the
    /// compiled residual may call. A hit on the call site's cache (a table
    /// indexed by the receiver's class id; class + class version) admits
    /// inline; a miss asks
    /// `runtime::jit_generic_send_check`, which refills the entry, saving
    /// and restoring `using_fpr` around the C call itself, so it may sit
    /// anywhere the operands are homed.
    ///
    /// With `split`, the admitted receivers part by target: one whose
    /// target is none of the given methods leaves for the label (where
    /// the `GenericSend` is), and the fall-through runs only for
    /// receivers that resolve the name to one of them, whatever their
    /// class: the residual's inline arm (`JitContext::residual_arm`).
    ///
    GuardSendResolvable {
        callid: CallSiteId,
        recv: SlotId,
        using_fpr: UsingFpr,
        /// The call site's `runtime::GenericSendCache`, by address.
        cache: u64,
        deopt: AsmDeopt,
        split: Option<(Box<[FuncId]>, JitLabel)>,
    },
    ///
    /// A send whose target is resolved at run time: take the target the
    /// admission test left in the cache, build the method frame and bind the arguments with
    /// the VM's own `vm_handle_arguments`, then call the target's entry
    /// (its wrapper, which re-dispatches on the receiver class). The
    /// residual arm of a receiver-class dispatch, for receivers no compiled
    /// arm covers. Framed like `Yield`: the operands are homed, the
    /// cont frame is reserved by a preceding `FprSave(_, true)` +
    /// `ContFramePc`, and the call's return address is recorded under
    /// `evict` for the following `ChainExit`.
    ///
    GenericSend {
        callid: CallSiteId,
        recv: SlotId,
        /// The cache the preceding `GuardSendResolvable` just filled: the
        /// target is read from it.
        cache: u64,
        error: AsmError,
        evict: AsmEvict,
        pc: BytecodePtr,
    },
    SpecializedYield {
        entry: JitLabel,
        evict: AsmEvict,
    },
    Inline(InlineProcedure),
    /// §20 (B): array integer-index **read** (`ary[idx]`), a typed data record
    /// replacing the `ir.inline(|gen| …)` closure escape hatch — so `AsmInst`
    /// carries no `FnOnce` and becomes `Clone` (the prerequisite for the unified,
    /// shadow-checkable record stream). The per-arch index-register setup +
    /// `array_index` call is dispatched in `gen_array_index`.
    ArrayIndex {
        kind: ArrayIndexKind,
        /// Receives the element (nil when out of range): a pool register the
        /// caller binds as the result's resident, so a consumer in the same
        /// block reads it without a stack round trip.
        dst: GP,
        /// Holds the Array: rdi, or the pool register already caching it.
        base: GP,
        /// Holds the tagged index (not read for `U16`): rsi, or the pool
        /// register already caching it.
        idx: GP,
    },
    /// §20 (B): array integer-index **assign** (`ary[idx] = src`). Typed twin of
    /// `ArrayIndex`; carries the `using_fpr` save-set and the generic-path error
    /// side-exit. Dispatched in `gen_array_index_assign`.
    ArrayIndexAssign {
        kind: ArrayIndexKind,
        using_fpr: UsingFpr,
        error: AsmError,
        /// Emit the GC write barrier after the inline store. `false` when the
        /// abstract state proves the stored value immediate
        /// (`is_guarded_immediate`): the barrier would skip on its tag test.
        wb: bool,
    },
    /// `dst <- [base + disp]`: load a field of a heap object into a GP register.
    /// A typed replacement for the `ir.inline(|gen| gen.emit_*())` escape hatch
    /// used by trivial field-reader inline builtins (e.g. `Range#begin/end`),
    /// so their codegen is expressed once in arch-neutral LIR rather than as
    /// per-arch hand-written asm. Lowers to `LInst::Load { mem: Field }`.
    LoadFieldToReg {
        dst: GP,
        base: GP,
        disp: i32,
    },
    /// `dst <- bool([base + disp])`: load a 32-bit raw-bool field of a heap
    /// object and convert it to a Ruby `true`/`false` `Value` (`(b << 3) |
    /// FALSE_VALUE`). A typed replacement for the `emit_*_exclude_end` closures
    /// (`Range#exclude_end?`, `ArithmeticSequence#exclude_end?`), which were
    /// byte-identical bar the offset. Lowers to `LInst::BoolFieldToReg`.
    BoolFieldToReg {
        dst: GP,
        base: GP,
        disp: i32,
    },
    /// `dst <- fixnum(Array#size)`: the fixnum-tagged length of the array
    /// receiver in `base` (inline `capa`, or the heap length when `capa` exceeds
    /// `ARRAY_INLINE_CAPA`), `(n << 1) | 1`. Typed replacement for the
    /// `emit_array_size` closure. Lowers to `LInst::ArrayLenFixnum`.
    ArrayLenFixnum {
        dst: GP,
        base: GP,
    },
    /// `dst <- fixnum(String#bytesize)`: as `ArrayLenFixnum` but for a string
    /// receiver (inline threshold `STRING_INLINE_CAP`). Typed replacement for the
    /// `emit_string_bytesize` closure. Lowers to `LInst::StringLenFixnum`.
    StringLenFixnum {
        dst: GP,
        base: GP,
    },
    /// `dst <- fixnum(Hash#size)` for the hash receiver in `base`.
    ///
    /// Unlike `ArrayLenFixnum` this cannot be a `cmov`: a small hash keeps its
    /// length in the header's representation bits, while a boxed one keeps it in
    /// the entry vector, and the pointer that vector hangs off is only valid on
    /// the boxed side — so the two lengths cannot both be loaded speculatively.
    HashLenFixnum {
        dst: GP,
        base: GP,
        layout: Box<rubymap::EntriesLayout>,
        /// Subtract the tombstone count: true for `Hash#size`, false for
        /// the raw `__entry_count`.
        sub_dead: bool,
    },
    /// The parameters of the block of a specialized `yield`, where the
    /// value that is passed decides which of them gets what
    /// ([`YieldFrameFill`]): `yield x` into a block that takes a lone
    /// argument apart, `yield(x.., *xs)` into any block that takes
    /// positional parameters only. In `Rdi`: `x`, or the operand of the
    /// `*splat`; the arguments before a splat are read from this frame.
    ///
    /// The values of a splat, and the elements of a lone Array, bind the
    /// way a block takes them ([`SpreadFill`]): nil past the end, extras
    /// dropped or in the rest. A lone value that is not an Array and
    /// whose class never converts with `to_ary`
    /// (`runtime::yield_arg_is_scalar`) is the first parameter.
    /// Anything else takes the generic `SetArguments` runtime call
    /// instead, inside the same lowering, so `Rax` carries the helper's
    /// error signal either way (the fast paths report a constant
    /// non-error).
    YieldArrayExpand {
        callid: CallSiteId,
        callee_fid: FuncId,
        fill: Box<YieldFrameFill>,
    },
    /// The window counterpart of `YieldArrayExpand`: bind the one value of
    /// a `yield` (in `Rdi`) to the `len` required parameters of a block
    /// that runs frameless (`AbstractState::fill_yield_window`), whose
    /// slots in this frame's window start at *dst* and descend. Arguments
    /// before a `*splat` are stored by `fill_yield_window` afterwards —
    /// but for the only one of a block that takes a lone argument apart
    /// (`YieldFill::lone_lead`): that one is in `Rsi`, and stored here.
    ///
    /// What becomes of the value is *fill* ([`YieldFill`]). An Array (by
    /// ty) is spread: its elements, `nil` past the end, extras dropped.
    /// Where the block takes a lone value apart, a value of a class that
    /// never converts with `to_ary` is the first parameter, the others
    /// `nil`: an immediate without asking when that is proved, anything
    /// else by `runtime::yield_arg_is_scalar`, called with *using_fpr*
    /// saved around it.
    ///
    /// What is left has to run Ruby or is the runtime's to decide — a
    /// value that must be asked for `to_ary`, a splat operand that is not
    /// an Array, a splatted Array ending in a `ruby2_keywords` Hash, a
    /// lone Array before an empty splat — and
    /// a window has no frame for that: it leaves through *deopt*, with
    /// nothing of the yield done, and the interpreter yields.
    ///
    /// ### destroy
    /// - rax, rcx, rdx, rdi (+ caller-save where the value is asked about)
    YieldExpandWindow {
        dst: SlotId,
        len: usize,
        fill: YieldFill,
        using_fpr: UsingFpr,
        deopt: AsmDeopt,
    },
    /// `dst <- Hash#compare_by_identity?` for the hash in `base`, as a Ruby bool.
    ///
    /// The flag has two homes: a `ty_flags` bit while the hash is inline, and
    /// the `HashContent` discriminant once it is boxed. `dst` and `base` must
    /// differ — `base` is still live when `dst` is first written.
    HashCompareByIdentity {
        dst: GP,
        base: GP,
    },
    /// `dst <- Hash#default` (`want_proc == false`) or `Hash#default_proc` for
    /// the hash in `base`.
    ///
    /// Both read one `Option<Box<HashDefault>>` slot and differ only in which
    /// discriminant they accept; a null slot, the other discriminant, or an
    /// inline hash (which never carries a default) all answer `nil`, which is
    /// what the builtins produce via `unwrap_or_default`.
    HashDefault {
        dst: GP,
        base: GP,
        want_proc: bool,
    },
    /// `Rax <- Hash#__key_at(Rcx)` / `Hash#__value_at(Rcx)` for the hash in `Rdx`,
    /// with the index arriving as a fixnum `Value`.
    ///
    /// Total by construction: a negative or out-of-range index answers `nil`
    /// exactly as the builtin does, so the Ruby-level `while` loops these
    /// intrinsics exist for need no error edge and no generic fallback.
    HashEntryAt {
        want_key: bool,
        layout: Box<rubymap::EntriesLayout>,
    },
    /// `Rax <- Hash#__live_at(Rcx)` for the hash in `Rdx`, with the index
    /// arriving as a fixnum `Value`: Ruby `true` when the position is in
    /// range and the entry is not a tombstone, else `false`. Total by
    /// construction, like `HashEntryAt` — no error edge, no fallback.
    HashLiveAt {
        layout: Box<rubymap::EntriesLayout>,
    },
    ///
    /// `Rax <- Hash#[](Rcx)` for the hash in `Rdx`, with the probe emitted
    /// as machine code. The boxed map is probed the way `IndexMapCore`
    /// probes it: a map within its linear size scans the entries for the
    /// key's digest; a larger one walks the hashbrown indices table
    /// (control-byte groups matched a word at a time, triangular probe
    /// sequence, an empty control byte ending the walk). A candidate whose
    /// stored digest matches is then compared as the key kind demands, and
    /// a hit reads the value straight out of the entry. No Rust runs on a
    /// hit except the digest (`digest`, a leaf) and, for a String key that
    /// is not the stored object itself, the byte comparison (`key_eq`, a
    /// leaf). A miss answers `nil` in line when the Hash has no default; a
    /// default value / default proc goes to `hashindex`, which owns them —
    /// and so does a shape the probe does not handle (an inline or
    /// identity-keyed representation). Total by construction: nothing here
    /// exits, because a deopt would not recompile and the site would then
    /// exit on every lookup.
    ///
    /// The key must already be class-guarded to what `digest` / `key_eq`
    /// expect: one of the immediates the inliner admits (`Symbol`, `nil`,
    /// `true`, `false`) with `key_eq: None` — the key is then compared by
    /// its bits — or `String` itself (not a subclass, whose `eql?` is
    /// dispatched) with `key_eq` naming the byte-equality leaf.
    ///
    HashProbe {
        layout: Box<rubymap::EntriesLayout>,
        /// `hashindex`'s address — the miss path.
        hashindex: u64,
        /// How the probe gets the key's digest.
        digest: ProbeDigest,
        /// The equality leaf's address, `fn(stored_key_bits, key_bits) -> 0 | 1`,
        /// for a key kind not decided by its bits; `None` compares bits.
        key_eq: Option<u64>,
    },
    /// `dst <- (src == nil) ? true : false` as a Ruby bool `Value` (`Object#nil?`).
    /// Typed replacement for the `emit_kernel_nil` closure. Uses `GP::Rsi` as a
    /// scratch and destroys it; `dst`/`src` must not be `Rsi`. Lowers to
    /// `LInst::IsNilToBool`.
    IsNilToBool {
        dst: GP,
        src: GP,
    },
    /// `dst <- (!src) ? true : false` as a Ruby bool `Value` (`BasicObject#!`):
    /// `true` when `src` is nil/false, else `false`. Typed replacement for the
    /// `emit_object_not` closure. Destroys `src` and the `GP::Rsi` scratch.
    /// Lowers to `LInst::NotToBool`.
    NotToBool {
        dst: GP,
        src: GP,
    },
    /// `dst <- lhs <kind> !!rhs` for `TrueClass#&` / `#|` / `#^` and their
    /// `FalseClass` twins: `lhs` is a Ruby bool (`true` / `false`), `rhs` any
    /// value, first reduced in place to its truthiness bool. `kind` is
    /// `BitAnd`, `BitOr` or `BitXor`. `TRUE_VALUE` and `FALSE_VALUE` differ in
    /// one bit, so `&` / `|` on the raw words are already the right bool;
    /// `^` clears the shared bits and ORs `FALSE_VALUE` back in. Destroys
    /// `rhs`; the three registers must be distinct. Lowers to
    /// `LInst::BoolBinOp`.
    BoolBinOp {
        kind: BinOpK,
        dst: GP,
        lhs: GP,
        rhs: GP,
    },
    /// `Math.sqrt`: `fret <- sqrt(fsrc)`, guarding the domain. NaN passes through
    /// (`sqrt(NaN) = NaN`); a negative argument branches to `deopt` (the
    /// interpreter re-runs and raises `Math::DomainError`); `-0.0` yields `-0.0`.
    /// Typed replacement for the `emit_math_sqrt` closure. Carries the deopt as an
    /// `AsmDeopt` (resolved to a label by the dispatcher, like `GuardClass`).
    MathSqrt {
        fsrc: FPReg,
        fret: Option<FPReg>,
        deopt: AsmDeopt,
    },
    /// `Integer#succ`: `reg <- reg + 1` on the tagged fixnum in `reg` (`+2` in
    /// tagged form), branching to `deopt` on signed overflow (the interpreter
    /// re-runs and promotes to Bignum). Typed replacement for `emit_integer_succ`.
    IntegerSucc {
        reg: GP,
        deopt: AsmDeopt,
    },
    /// `Kernel#block_given?` and `defined?(yield)`: `dst <- given` if the block
    /// slot is set and non-nil, `none` if not. Reads `[LFP - LFP_BLOCK]`;
    /// destroys `GP::Rdi`. Lowers to `LInst::BlockGiven`.
    BlockGiven {
        dst: GP,
        given: Value,
        none: Value,
    },
    #[allow(non_camel_case_types)]
    CFunc_F_F {
        f: unsafe extern "C" fn(f64) -> f64,
        src: FPReg,
        dst: FPReg,
        using_fpr: UsingFpr,
    },
    #[allow(non_camel_case_types)]
    CFunc_FF_F {
        f: extern "C" fn(f64, f64) -> f64,
        lhs: FPReg,
        rhs: FPReg,
        dst: FPReg,
        using_fpr: UsingFpr,
    },
    ///
    /// Register this call site's replay data in the runtime table
    /// (`doc/chain_deopt.md` §5 step 1 / §9.3). Emits no machine code: it
    /// looks the call's return address up by `evict` (recorded moments
    /// earlier by `set_deopt_with_return_addr`) and maps it to `spec`
    /// (completed with the frame's spill `base` at lowering), so the
    /// chain-deopt walk can replay the suspended frame's write-back from a
    /// return-address slot alone.
    ///
    /// Must be emitted after the call instruction it belongs to.
    ///
    ChainExit {
        evict: AsmEvict,
        spec: Box<ChainExitSpec>,
    },
    CheckBOP {
        deopt: AsmDeopt,
    },

    FixnumNeg {
        reg: GP,
        deopt: AsmDeopt,
    },
    FixnumBitNot {
        reg: GP,
    },

    ///
    /// Register-form fixnum binop `dst = lhs <kind> rhs`, all in physical GP
    /// registers from the local allocator (overflow / divide-by-zero -> `deopt`).
    /// `Add`/`Sub`/`Mul` compute in place in the `lhs` position (the lowering
    /// moves `lhs` into `dst` first when they differ); `Div` reads `lhs`, clobbers
    /// `rhs`, and produces the quotient in `rax`, which the lowering copies to
    /// `dst`.
    ///
    IntegerBinOpReg {
        kind: BinOpK,
        dst: GP,
        lhs: GP,
        rhs: GP,
        deopt: AsmDeopt,
        /// `Add`/`Sub` proven not to overflow by the operands' ranges
        /// (`doc/jit_int_range.md`): the overflow check is not emitted.
        no_overflow: bool,
    },
    ///
    /// Immediate-form fixnum `dst = lhs <kind> imm2k` (`Add`/`Sub`/`Div`).
    /// For `Add`/`Sub`, `imm` is the doubled untagged constant `2k`, folded
    /// straight into the instruction: no register materialization and no
    /// untag adjustment (`(2a+1) ± 2k = 2(a±k)+1`), overflow still detected.
    /// For `Div`, `imm` is a shift count `s` (the divisor is `2^s`, `s >= 1`):
    /// the floored quotient is `(2a+1) >> s | 1` (arithmetic shift), which
    /// cannot overflow and never deopts. For `BitAnd` / `BitOr`, `imm` is the
    /// tagged constant `2k+1`, for `BitXor` it is `2k`: applied to the tagged
    /// value as it is, the result needs no re-tag. Computes in place
    /// in the `dst` position (the lowering moves `lhs` into `dst` first when
    /// they differ).
    ///
    IntegerBinOpImm {
        kind: BinOpK,
        dst: GP,
        lhs: GP,
        imm: i32,
        deopt: AsmDeopt,
        /// Proven not to overflow (see `IntegerBinOpReg::no_overflow`).
        no_overflow: bool,
    },
    ///
    /// Fixnum doubling `dst = lhs + lhs` (both operands share one register).
    /// The tagged-order sequence (`add; jo; sub 1`) reads the shared operand
    /// before any untag, so computing in place in the shared register is
    /// safe (when `lhs` is clean — the usual dirty rule applies).
    ///
    IntegerDouble {
        dst: GP,
        lhs: GP,
        deopt: AsmDeopt,
    },
    ///
    /// register-form fixnum comparison `dst = lhs <kind> rhs`
    /// (a bool `Value`), operands already in GP registers and fixnum-guarded.
    /// The lowering compares and stores the boolean to `dst`'s stack home.
    ///
    IntegerCmpReg {
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: GP,
        rhs: GP,
    },
    ///
    /// Immediate-form fixnum comparison `dst = lhs <kind> imm` (a bool
    /// `Value`). `imm` is the tagged constant `2k+1` (tagged fixnums compare
    /// in the same order as their untagged values).
    ///
    IntegerCmpImm {
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: GP,
        imm: i32,
    },
    FloatCmp {
        kind: CmpKind,
        lhs: FPReg,
        rhs: FPReg,
    },
    /// [`Self::FloatCmp`] against the constant `rhs`.
    FloatCmpImm {
        kind: CmpKind,
        lhs: FPReg,
        rhs: f64,
    },
    ///
    /// `lhs <=> rhs` on two doubles: the Fixnum `-1`, `0` or `1` in the
    /// accumulator, or `nil` when either is NaN.
    ///
    FloatCmp3 {
        lhs: FPReg,
        rhs: FPReg,
    },
    ///
    /// Flag-setting integer compare `cmp lhs, rhs`: no result register, only
    /// the CPU condition flags, which the following [`Self::BrFlags`] reads.
    /// Emitted for a comparison whose boolean is consumed only by the next
    /// conditional branch (see [`CondFlags`]).
    ///
    CmpFlags {
        lhs: GP,
        rhs: GP,
    },
    ///
    /// Flag-setting integer compare against an immediate (a tagged fixnum
    /// `2k+1`, or a raw immediate such as `NIL_VALUE`).
    ///
    CmpImmFlags {
        lhs: GP,
        imm: i32,
    },
    ///
    /// Flag-setting bit test of the raw word in `r`: afterwards `Ne` holds
    /// exactly when bit `bit` is set.
    ///
    TestBitFlags {
        r: GP,
        bit: u8,
    },
    ///
    /// Flag-setting float compare `lhs <=> rhs` (`ucomisd` / `fcmp`), read
    /// by a [`Self::BrFlags`] carrying [`CondFlags::Float`].
    ///
    FloatCmpFlags {
        lhs: FPReg,
        rhs: FPReg,
    },
    /// [`Self::FloatCmpFlags`] against the constant `rhs`.
    FloatCmpFlagsImm {
        lhs: FPReg,
        rhs: f64,
    },
    ///
    /// Conditional branch on the condition flags a preceding flag-setting
    /// instruction (`CmpFlags`, `CmpImmFlags`, `TestBitFlags`,
    /// `FloatCmpFlags`) left: jump to `dest` when the predicate the flags
    /// describe is true (`BrIf`) / false (`BrIfNot`). Nothing that may touch
    /// the flags is emitted between the two.
    ///
    BrFlags {
        flags: CondFlags,
        brkind: BrKind,
        dest: JitLabel,
    },
    ///
    /// A conditional branch with a rare side (`JitContext::cold_side`):
    /// when *cond* holds, count that side in the `branch` instruction's
    /// counts (`bytecode::BRANCH_TAKEN_COUNT`; *cold_taken* says which
    /// side it is) and go on as *exit* says. Falls through on the other
    /// side, counting it, so that the counts keep the ratio the
    /// interpreter would have seen.
    ///
    /// ### destroy
    /// - rax, rdi, rsi (x86-64); x9 - x12 (aarch64)
    ///
    ColdBranch {
        cond: ColdCond,
        branch: BytecodePtr,
        cold_taken: bool,
        exit: ColdExit,
    },
    ///
    /// Generic binary operation through a `BinaryOpFn` C helper.
    ///
    /// Calls `func(vm, globals, lhs, rhs) -> Option<Value>`; the
    /// result (or 0 = error) is left in rax. Emits **no**
    /// receiver-class guard, so the site never deopts on receiver
    /// class variance — used for polymorphic BinCmp/BinOp.
    ///
    /// ### out
    /// - rax: result `Option<Value>`
    ///
    /// ### destroy
    /// - caller save registers
    ///
    GenericBinOp {
        lhs: SlotId,
        rhs: SlotId,
        func: crate::executor::BinaryOpFn,
        /// Call site's func-call flag, passed to the helper for its
        /// method-visibility fallback (a private operator is callable
        /// only from a func-call site).
        is_func_call: bool,
        /// The operator's pc, left in `Executor::site_pc` for the helper:
        /// the call site of whatever method it has to call.
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    },

    ///
    /// `==` / `!=` with an inline immediate fast path (YJIT
    /// `opt_eq` style), generic `cmp_*_values` C-call fallback.
    /// *kind* is `CmpKind::Eq` or `CmpKind::Ne`. Result `Value`
    /// (fast path) or `Option<Value>` (slow path) in rax.
    ///
    OptEqCmp {
        lhs: SlotId,
        rhs: SlotId,
        kind: CmpKind,
        func: crate::executor::BinaryOpFn,
        is_func_call: bool,
        /// As in [`AsmInst::GenericBinOp`]; stored on the slow path only.
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    },

    ///
    /// Compare `lhs and `rhs` with "===" and return the result in rax.
    ///
    /// If `lhs` is Array, compare `rhs` and each element of `lhs`.
    ///
    ArrayTEq {
        lhs: SlotId,
        rhs: SlotId,
        using_fpr: UsingFpr,
        /// The instruction's pc, left in `Executor::site_pc` for the
        /// helper (see [`AsmInst::GenericBinOp`]).
        pc: BytecodePtr,
    },

    ///
    /// Subject-less `when *arr`: rax = true iff any element of the array in
    /// `reg` is truthy.
    ///
    ArrayAny {
        reg: SlotId,
        using_fpr: UsingFpr,
    },

    ///
    /// Guard for the base class of the constant.
    ///
    /// ### in
    /// - rax: Class
    ///
    GuardConstBaseClass {
        base_class: Value,
        deopt: AsmDeopt,
    },
    ///
    /// Guard for constant version.
    ///
    /// ### destroy
    /// - rax
    ///
    GuardConstVersion {
        const_version: usize,
        /// What the miss tries before deopting — see [`ConstMiss`].
        miss: ConstMiss,
        deopt: AsmDeopt,
    },
    ///
    /// Constant-version guard inside a specialized (inlined-frame) body: on a
    /// version move, recompile this specialized entry via its `idx` (re-pointing
    /// the caller's patch point at the fresh body), then side-exit. The whole /
    /// loop shapes instead recompile through their `RecompileDeoptimize` side
    /// exit — see `guard_const_version` in `jitgen/compile/variables.rs`.
    ///
    /// ### destroy
    /// - rax
    ///
    GuardConstVersionSpecialized {
        // x86-64 compares against it; aarch64 reloads the global word.
        #[cfg_attr(target_arch = "aarch64", allow(dead_code))]
        const_version: usize,
        idx: usize,
        deopt: AsmDeopt,
    },
    StoreConstant {
        id: ConstSiteId,
        using_fpr: UsingFpr,
        error: AsmError,
    },

    /// `[a, b, …].min` / `.max` with the Array elided: compare the
    /// literal's elements in their slots. See `doc/escape_analysis.md`.
    ArrayMinMax {
        /// The frame the `len` slots at `args` are addressed in: this
        /// one, or the caller's for an elided object handed over as an
        /// argument (`VirtualSrc::CallerSlots`).
        base: SlotBase,
        args: SlotId,
        len: u16,
        min: MinMaxOp,
        using_fpr: UsingFpr,
    },
    ///
    /// rax <- Array of the `len` slots at `src`, addressed in the frame
    /// `base` names: an elided object materialized in the body (its
    /// elements are in the caller's frame, `VirtualSrc::CallerSlots`).
    /// Saves/restores `using_fpr` around the allocation.
    ///
    CreateArrayFrom {
        base: SlotBase,
        src: SlotId,
        len: u16,
        using_fpr: UsingFpr,
    },
    ///
    /// rax <- the value of `slot`, addressed in the frame `base` names
    /// (an element of an elided object handed over by the caller).
    ///
    LoadCallerSlot {
        base: SlotBase,
        slot: SlotId,
    },
    NewArray {
        callid: CallSiteId,
        /// `Some((args, len))` when the literal has no splat and `len <=
        /// ARRAY_INLINE_CAPA` (0 = the empty literal `[]`), enabling the JIT
        /// inline free-list fast path (elements live in consecutive slots
        /// starting at `args`). `None` falls back to the runtime `gen_array`
        /// call.
        inline: Option<(SlotId, u16)>,
        using_fpr: UsingFpr,
    },
    ///
    /// Create a new Hash object and store it to *rax*. The backends
    /// inline-allocate a literal of `0..=HASH_INLINE_CAP` pairs (guarded at
    /// runtime on packed, pairwise-distinct keys) and fall back to the
    /// `gen_hash` runtime call otherwise.
    ///
    NewHash(SlotId, usize, UsingFpr),
    ///
    /// Insert `len` key/value pairs at `args` into the Hash in `hash`
    /// (chunked Hash literal); the hash is returned in *rax*.
    ///
    HashInsert {
        hash: SlotId,
        args: SlotId,
        len: usize,
        using_fpr: UsingFpr,
    },
    ///
    /// Concatenate the Array in `src` onto the Array in `dst` (chunked
    /// Array literal); dst is returned in *rax*.
    ///
    ArrayConcat {
        dst: SlotId,
        src: SlotId,
        using_fpr: UsingFpr,
    },
    ///
    /// Create a new Range object and store it to *rax*
    ///
    NewRange {
        start: SlotId,
        end: SlotId,
        exclude_end: bool,
        using_fpr: UsingFpr,
    },
    ///
    /// rax <- the Range of an elided object materialized in the body
    /// (`VirtualSrc::Range`): each endpoint a constant or a frame slot,
    /// no compare (`runtime::create_range`). Saves/restores `using_fpr`.
    ///
    CreateRange {
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        using_fpr: UsingFpr,
    },
    ///
    /// ### destroy
    ///
    /// - caller save registers
    ///
    /// rax <- `Value::bool((start..end).include?(arg))` on an elided Range
    /// (`doc/escape_analysis.md`). With `inline`, a Fixnum `arg` is
    /// answered by two tagged compares against the endpoints (the Fixnum /
    /// nil endpoints compare as tagged words); everything else — and
    /// everything, without `inline` — goes through `runtime::range_cover`,
    /// which dispatches the resolved method `fid` on a Range built after
    /// all when the numeric answer does not apply. `Option<Value>`,
    /// followed by a `HandleError`.
    ///
    RangeCover {
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        arg: SlotId,
        fid: FuncId,
        inline: bool,
        /// `arg` is a proven Fixnum and `inline` holds: the two compares
        /// are the whole answer, with no helper behind them (and no
        /// `HandleError` after it).
        pure: bool,
        /// With `pure`: leave the answer in the condition flags for the
        /// conditional branch that consumes it (`CondFlags::Int` of
        /// [`range_cover_flags_kind`]) instead of a boolean in rax.
        flags: bool,
        using_fpr: UsingFpr,
    },
    ///
    /// ### destroy
    ///
    /// - caller save registers
    ///
    /// rax <- `(start..end).op` on an elided Range: `size`, `count`, `sum`,
    /// `min`, `max`, `first`, `last` through `runtime::range_op_fn(op)`,
    /// which folds Fixnum endpoints in place and dispatches `fid` on a
    /// Range built after all otherwise. `Option<Value>`, followed by a
    /// `HandleError`.
    ///
    RangeOp {
        op: ElementsOp,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        fid: FuncId,
        using_fpr: UsingFpr,
    },
    /// rax <- `[src]` if it is an Array, else `runtime::to_a`. The call
    /// (only) is followed by the basic-op check: `bop` is the result's
    /// slot and the exit taken, with the result stored there, when the
    /// Ruby it ran redefined a basic operator.
    ToA {
        src: SlotId,
        using_fpr: UsingFpr,
        bop: (SlotId, AsmDeopt),
        /// As in [`AsmInst::ArrayTEq`]; stored on the call path only.
        pc: BytecodePtr,
    },
    /// rax <- `runtime::jit_block_code(vm, globals, [src], set, pc)`.
    ///
    /// `general` is for a value of any class, and stores the result in its
    /// slot rather than rax: `nil` and a Proc pass inline and only anything
    /// else calls, out of line, which may fail (to the error exit) or run
    /// Ruby (`#to_proc`). That call is followed by the basic-op check,
    /// whose exit is taken when the Ruby redefined a basic operator.
    /// Without it, the value is a Symbol that the call converts without
    /// running Ruby.
    BlockCode {
        src: SlotId,
        set: RefinementSetId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
        general: Option<(SlotId, AsmDeopt, AsmError)>,
    },
    ConcatStr {
        arg: SlotId,
        len: u16,
        using_fpr: UsingFpr,
        /// As in [`AsmInst::ArrayTEq`].
        pc: BytecodePtr,
    },
    /// rax <- `runtime::vm_get_constant(vm, globals, site, const_version)`:
    /// a constant read with nothing folded, for a site a `const_missing`
    /// hook answers (`ConstSiteInfo::uncacheable`). May run Ruby; rax is
    /// 0 on error.
    LoadConstGeneric {
        site: ConstSiteId,
        using_fpr: UsingFpr,
        /// As in [`AsmInst::ArrayTEq`].
        pc: BytecodePtr,
    },
    ConcatRegexp {
        arg: SlotId,
        len: u16,
        using_fpr: UsingFpr,
        /// As in [`AsmInst::ArrayTEq`].
        pc: BytecodePtr,
    },

    /// `&block` forwarding: the `&block` parameter's slot value if it has
    /// been assigned, else the block handler of the frame `outer` levels
    /// up (`slot` is `SlotId(0)` when the parameter is known unassigned or
    /// anonymous: no slot check).
    BlockArgProxy {
        ret: SlotId,
        outer: usize,
        slot: SlotId,
    },
    /// rax <- the `&block` parameter of the frame `outer` levels up as a
    /// condition, read without a Proc: its slot's value once assigned
    /// (`slot` as in `BlockArgProxy`), else `true` / `nil` for a frame
    /// with / without a block. With `yields`, `true` / `false`: whether
    /// `blk.call(..)` on the parameter is a `yield` — unassigned, a
    /// literal block or a `&:sym` no Proc stands for yet, and `Proc#call`
    /// the builtin (`runtime::block_param_yields`).
    ///
    /// #### destroy
    /// - rdi
    BlockParamTest {
        outer: usize,
        slot: SlotId,
        yields: bool,
    },
    /// *ret* <- the receiver of `blk.call(..)` on that parameter: `true`,
    /// a placeholder, when the call is a `yield` (the test above, made
    /// again in line); otherwise what `runtime::block_param_recv_ready`
    /// has at hand (the assigned value, `nil`, the block's Proc), and a
    /// deopt when a Proc would have to be made, which captures the
    /// caller's frame.
    BlockParamRecv {
        ret: SlotId,
        outer: usize,
        slot: SlotId,
        using_fpr: UsingFpr,
        /// The instruction, for the helper to read its operands from.
        pc: BytecodePtr,
        deopt: AsmDeopt,
    },
    /// The `&block` parameter of the frame `outer` levels up (the operands
    /// are read off `call_site_bc_ptr`): as a value, materialized into a
    /// Proc (`runtime::block_arg`), or with `forward`, as a block handler
    /// to pass on (`runtime::block_arg_forward`, `BlockArgProxy` with
    /// `outer > 0`).
    BlockArg {
        ret: SlotId,
        _outer: usize,
        using_fpr: UsingFpr,
        error: AsmError,
        call_site_bc_ptr: BytecodePtr,
        forward: bool,
    },

    /// Load instance var *ivarid* of the object *rdi* into register *dst*.
    ///
    /// #### in
    /// - rdi: &RValue
    ///
    /// #### out
    /// - dst: Value
    ///
    /// #### destroy
    /// - rdi, rsi
    ///
    LoadIVarHeap {
        ivarid: IvarId,
        is_object_ty: bool,
        self_: bool,
        dst: GP,
    },
    ///
    /// Load ivar embedded to RValue. (only for object type)
    ///
    /// #### in
    /// - rdi: &RValue
    ///
    /// #### out
    /// - dst: Value
    ///
    /// #### destroy
    /// - rdi
    ///
    LoadIVarInline {
        ivarid: IvarId,
        dst: GP,
        /// Substitute nil for an unset slot (0). `false` when a following
        /// [`AsmInst::IvarUnset`] handles it.
        nil_if_unset: bool,
    },
    ///
    /// Store *src* in an instance var *ivarid* of the object *rdi*.
    ///
    /// #### in
    /// - rdi: &RValue
    ///
    /// #### destroy
    /// - caller-save registers
    ///
    StoreIVarHeap {
        src: GP,
        ivarid: IvarId,
        is_object_ty: bool,
        using_fpr: UsingFpr,
        /// Emit the GC write barrier after the store. `false` when the
        /// abstract state proves the stored value immediate
        /// (`AbstractState::is_guarded_immediate`).
        wb: bool,
    },
    ///
    /// Load `self`'s heap-spilled ivar *ivarid* into *dst* (nil if unset).
    ///
    /// #### in
    /// - [`SELF_IVAR_BASE`]: `self`'s ivar buffer ([`AsmInst::LoadSelfIVarBase`])
    ///
    LoadSelfIVarHeap {
        ivarid: IvarId,
        is_object_ty: bool,
        dst: GP,
        /// See [`AsmInst::LoadIVarInline::nil_if_unset`].
        nil_if_unset: bool,
    },
    ///
    /// *reg* holds a raw ivar slot (0 = unset) whose type the unit assumed
    /// non-nil (`crate::ivar_ty`). An unset slot reads as nil, which the
    /// assumption excludes: record that nil into the type state (widening
    /// it, poisoning the assuming units) and deoptimize.
    ///
    /// #### in
    /// - rdi: the object, unless `self_obj` (then it is `self`)
    ///
    IvarUnset {
        reg: GP,
        ivarid: IvarId,
        self_obj: bool,
        deopt: AsmDeopt,
    },
    ///
    /// Store *src* in `self`'s heap-spilled ivar *ivarid*. The table is
    /// known large enough (`Preparation`).
    ///
    /// #### in
    /// - rdi: self (the write barrier's parent)
    /// - [`SELF_IVAR_BASE`]: `self`'s ivar buffer ([`AsmInst::LoadSelfIVarBase`])
    ///
    StoreSelfIVarHeap {
        src: GP,
        ivarid: IvarId,
        is_object_ty: bool,
        /// See [`AsmInst::StoreIVarHeap::wb`].
        wb: bool,
    },
    ///
    /// Check *src*, about to be stored into ivar *ivarid* of the object in
    /// `rdi`, against the slot's type state *expect* and widen the state on
    /// a mismatch (`crate::ivar_ty`). Preserves every register.
    ///
    /// *expect* is the state at compile time; a later widening does not
    /// recompile the unit, so before calling out the mismatch path reads
    /// the live state word at address *state* (`ivar_ty::state_word`) and
    /// accepts the value if that already covers it (Top, or nil with the
    /// nil bit).
    ///
    /// #### in
    /// - rdi: &RValue
    ///
    /// With *recheck*, the out-of-line half re-checks this unit's class
    /// version after a widening call and deoptimizes on a miss (the call
    /// poisons the units that assumed the state), so the typed ivar loads
    /// after it need no version guard of their own
    /// (`Invariants::ivar_ty_guard` survives the store).
    ///
    IvarTyCheck {
        src: GP,
        ivarid: IvarId,
        expect: crate::ivar_ty::IvarTy,
        state: u64,
        recheck: Option<AsmDeopt>,
    },
    ///
    /// Store *src* in ivar embedded to RValue `rdi`. (only for object type)
    ///
    /// #### in
    /// - rdi: &RValue
    ///
    StoreIVarInline {
        src: GP,
        ivarid: IvarId,
        /// See [`AsmInst::StoreIVarHeap::wb`].
        wb: bool,
    },
    ///
    /// Load slot `slot_index` of a `Struct` subclass instance whose
    /// slot vector is INLINE in the RValue's `kind` union (i.e. the
    /// class has at most `STRUCT_INLINE_SLOTS` members). Single mov.
    ///
    /// #### in
    /// - rdi: receiver (a Value pointing at an `ObjTy::STRUCT` RValue)
    ///
    /// #### out
    /// - GP::READER_RESULT: Value at slot `slot_index`
    ///
    LoadStructSlotInline {
        slot_index: u16,
    },
    ///
    /// Load slot `slot_index` of a `Struct` subclass instance whose
    /// slot vector is on the HEAP (`> STRUCT_INLINE_SLOTS` members).
    /// Two movs: heap-pointer deref + slot index.
    ///
    /// #### in
    /// - rdi: receiver
    /// #### out
    /// - GP::READER_RESULT: Value
    /// #### destroy
    /// - rdi
    ///
    LoadStructSlotHeap {
        slot_index: u16,
    },
    ///
    /// Store *src* into the inline slot `slot_index` of the `Struct`
    /// subclass instance `rdi`. Caller must have emitted `GuardFrozen`.
    ///
    /// #### in
    /// - rdi: receiver
    /// - src: Value to store
    /// #### out
    /// - rax: src (return value of the writer)
    ///
    StoreStructSlotInline {
        src: GP,
        slot_index: u16,
        /// Emit the GC write barrier. `false` when the stored value is
        /// proven immediate, or the struct is young by construction (just
        /// allocated, no safepoint since).
        wb: bool,
    },
    ///
    /// Store *src* into the heap-allocated slot `slot_index` of the
    /// `Struct` subclass instance `rdi`. Caller must have emitted
    /// `GuardFrozen`.
    ///
    /// #### in
    /// - rdi: receiver
    /// - src: Value to store
    /// #### out
    /// - rax: src
    /// #### destroy
    /// - rdi
    ///
    StoreStructSlotHeap {
        src: GP,
        slot_index: u16,
        /// As for `StoreStructSlotInline`.
        wb: bool,
    },
    ///
    /// Guard that the object in *rdi* is neither frozen nor a chilled
    /// String. If it is, deoptimize to the interpreter (which raises
    /// FrozenError, or warns about the chilled String and stores).
    ///
    /// #### in
    /// - rdi: &RValue
    ///
    GuardFrozen {
        deopt: AsmDeopt,
    },

    /// rax = DynVar(src)
    LoadDynVar {
        src: DynVar,
    },
    /// rax = DynVar(src)
    ///
    /// Write-through refresh (outer-F roadmap, stage 1'): store the raw
    /// f64 in `src` (a current-frame fpr) into an outer frame's `Sf`
    /// home, so the owner's kept register view is current when its
    /// `fpr_restore_cont` reloads it after this call chain returns. The
    /// boxed slot store (`StoreDynVarSpecialized`) stays authoritative
    /// and precedes this.
    ///
    StoreOuterFprHomeF {
        src: OuterFprSrc,
        home: Box<OuterFprHome>,
    },
    ///
    /// Stage 3a: read the raw f64 of an outer frame's Float-guarded `Sf`
    /// view straight from its home — the owner's call-site save slot for
    /// a pool-resident fpr, its spill slot otherwise — into a fresh `F`
    /// of the reading frame. No slot load, no Float guard, no unbox: the
    /// `Sf(Float)` binding at the read point guarantees the type, and the
    /// home is current on every path that reaches the read (a widen
    /// leaves the fpr's reverse-map entry, so the call-site save always
    /// covers a referenced pool home).
    ///
    LoadOuterFprHomeF {
        dst: FPReg,
        home: Box<OuterFprHome>,
    },
    ///
    /// Stage-C loop adoption, the entry-edge init: the boxed Value in
    /// `GP::Rdi` (loaded from the owner's slot by a preceding
    /// `LoadDynVarSpecialized`) is guarded to be a Float (deopt
    /// otherwise), unboxed, and its raw f64 stored to the owner's spill
    /// home. Establishes the adopted `Sf(Float)` view on every path into
    /// the loop head, so the body's home reads are covered.
    ///
    GuardFloatToOuterHomeF {
        home: Box<OuterFprHome>,
        deopt: AsmDeopt,
    },
    ///
    /// Stage 1'' (deferred outer boxing), the surrender write: the frame
    /// *pos* levels down holds a deferred `F(spill home)` claim this path
    /// is giving up — load the raw f64 from the home, box it
    /// (`f64_to_val`), and store the Value into the owner's slot through
    /// the chain. The claim's dual of the kept-`C` surrender: emitted on
    /// exactly the paths where the join demotes the claim, so every
    /// resuming path arrives with the slot current.
    ///
    /// *at_break* marks the one a `break` emits on its way out, which
    /// leaves the claim standing: the others end the deferral where
    /// they are (`context::NoDeferral`).
    ///
    /// ### destroy
    /// - rax, rcx (x86-64) / x0, x9, x10 (aarch64), xmm0/d0
    ///
    BoxOuterHomeToDynVar {
        home: Box<OuterFprHome>,
        offset: DynVarOffset,
        reg: SlotId,
        at_break: bool,
    },
    LoadDynVarSpecialized {
        /// Machine stack offset in bytes. Emitted as a
        /// `DynVarOffset::Hint(...)` chain by Pass 1; the pre-codegen
        /// resolve pass replaces it with `DynVarOffset::Concrete(_)`
        /// once every frame's final size is known.
        offset: DynVarOffset,
        reg: SlotId,
        /// The register loaded into: `rax`, or the pool register the
        /// value is bound to as a resident (the `LoadDynVar` arm).
        dst: GP,
    },
    /// DynVar(dst) = src
    StoreDynVar {
        dst: DynVar,
        src: GP,
    },
    /// DynVar(dst) = src
    StoreDynVarSpecialized {
        /// Machine stack offset in bytes — see
        /// [`AsmInst::LoadDynVarSpecialized`].
        offset: DynVarOffset,
        dst: SlotId,
        src: GP,
    },
    ///
    /// `rax <- @@name`. `pc` is the `LoadCvar` instruction, whose second
    /// word is the site's cache (`Executor::find_class_variable_cached`).
    ///
    LoadCVar {
        name: IdentId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    },
    /// `rax <- @@name` or nil; `pc` as in [`Self::LoadCVar`].
    CheckCVar {
        name: IdentId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    },
    /// `@@name <- src`; `pc` as in [`Self::LoadCVar`].
    StoreCVar {
        name: IdentId,
        pc: BytecodePtr,
        src: SlotId,
        using_fpr: UsingFpr,
    },
    ///
    /// `rax <- $name`. `pc` is the `LoadGvar` instruction, whose second
    /// word is the site's cache (`GvarTable::get_cached`).
    ///
    LoadGVar {
        name: IdentId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    },
    ///
    /// `rax <- $!`, the fast form of [`Self::LoadGVar`] for
    /// `/errinfo` — the internal name bytecodegen emits for a protected
    /// region's entry save, once per invocation of every method carrying
    /// one.
    ///
    /// `$!` is a plain `Value` field of the `Executor` and its hook is
    /// `vm.errinfo()`, so the generic path's runtime call (plus its FP
    /// save set and GP flush) buys nothing. The name is interned as
    /// `IdentId::GVAR_ERRINFO_INTERNAL` and cannot be written, aliased or
    /// traced from Ruby — it is not a `$` name, which the parser,
    /// `trace_var` and the C API's `rb_gv_*` all require — so there is no
    /// hook for a program to install in the way.
    ///
    /// ### out
    /// - rax: the current `$!`
    ///
    LoadErrinfo,
    ///
    /// `$! <- src`, the store counterpart of [`Self::LoadErrinfo`]: a
    /// protected region's exit restores `/errinfo`, and its hook only
    /// writes the `Executor` field.
    ///
    StoreErrinfo {
        src: SlotId,
    },
    /// `$name <- src`; `pc` as in [`Self::LoadGVar`].
    StoreGVar {
        name: IdentId,
        pc: BytecodePtr,
        src: SlotId,
        using_fpr: UsingFpr,
    },

    ClassDef {
        base: Option<SlotId>,
        superclass: Option<SlotId>,
        dst: Option<SlotId>,
        name: IdentId,
        func_id: FuncId,
        is_module: bool,
        using_fpr: UsingFpr,
        error: AsmError,
    },
    SingletonClassDef {
        base: SlotId,
        dst: Option<SlotId>,
        func_id: FuncId,
        using_fpr: UsingFpr,
        error: AsmError,
    },
    MethodDef {
        name: IdentId,
        func_id: FuncId,
        using_fpr: UsingFpr,
        error: AsmError,
    },
    SingletonMethodDef {
        obj: SlotId,
        name: IdentId,
        func_id: FuncId,
        using_fpr: UsingFpr,
        error: AsmError,
    },

    /// The runtime call (only, not the inline fast path) is followed by
    /// the basic-op check: `bop` is the exit taken when the `#to_ary` it
    /// ran redefined a basic operator.
    ExpandArray {
        dst: SlotId,
        len: usize,
        rest_pos: Option<usize>,
        using_fpr: UsingFpr,
        bop: AsmDeopt,
        /// As in [`AsmInst::ArrayTEq`]; stored on the call path only.
        pc: BytecodePtr,
    },
    /// `ExpandArray` of a frameless body, which may not call the runtime
    /// helper (it can dispatch `#to_ary` and raise): *src* (rdx) must be
    /// an `Array` holding at least `len` elements, copied onto `len`
    /// slots from *dst*; anything else leaves through *deopt*.
    ExpandArrayGuarded {
        dst: SlotId,
        len: usize,
        deopt: AsmDeopt,
    },
    CreateArray {
        src: SlotId,
        len: usize,
    },
    /// Hand `correct_rest_kw` the `**kwrest` Hash built from the listed
    /// slots. `table` is where those (name, slot-id) pairs live: it is
    /// filled in by `Codegen::resolve_rest_kw_tables` before any of the
    /// unit's code is emitted, so the emission site can name the table by
    /// an absolute address rather than a PC-relative one.
    RestKw {
        rest_kw: Vec<(SlotId, IdentId)>,
        table: Option<DestLabel>,
    },

    UndefMethod {
        undef: IdentId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    },
    /// `CheckExit`: `check_nonlocal_exit(vm, globals, kind, val)`; the
    /// trailing HandleError takes the LocalJumpError (issue #1801).
    CheckExit {
        kind: NonlocalExitKind,
        val: SlotId,
        using_fpr: UsingFpr,
    },
    AliasMethod {
        new: SlotId,
        old: SlotId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
    },
    AliasGvar {
        new: IdentId,
        old: IdentId,
        using_fpr: UsingFpr,
    },
    DefinedConst {
        dst: SlotId,
        siteid: ConstSiteId,
        using_fpr: UsingFpr,
    },
    /// `defined?(recv.name)`; `respond_to?` / `respond_to_missing?` may
    /// run, with the instruction at `pc` as their call site.
    DefinedMethod {
        dst: SlotId,
        recv: SlotId,
        name: IdentId,
        using_fpr: UsingFpr,
        pc: BytecodePtr,
    },
    ///
    /// Check if `super` is callable.
    ///
    /// Set `dst` to "super" if callable, `nil` if not.
    ///
    DefinedSuper {
        dst: SlotId,
        using_fpr: UsingFpr,
    },
    ///
    /// Check if global var `name` exists.
    ///
    /// Set `dst`` to "global-variable" if exists, `nil` if not.
    ///
    DefinedGvar {
        dst: SlotId,
        name: IdentId,
        using_fpr: UsingFpr,
    },
    DefinedIvar {
        dst: SlotId,
        name: IdentId,
        using_fpr: UsingFpr,
    },
    DefinedCvar {
        dst: SlotId,
        name: IdentId,
        using_fpr: UsingFpr,
    },
}

// A variant that grows past this grows every instruction of every unit.
const _: () = assert!(std::mem::size_of::<AsmInst>() <= 64);

impl AsmInst {
    ///
    /// Does this instruction unconditionally transfer control away, so that
    /// the instruction physically following it is *not* reached by
    /// fall-through?
    ///
    /// Conservative: returns `true` only for variants that are definitely
    /// unconditional terminators. Anything uncertain returns `false` (the
    /// caller then assumes the next block *is* fall-through reachable). A
    /// false negative only keeps a harmless `b skip` over the aarch64
    /// inline side-exit handlers; a false positive would drop a *needed*
    /// `b skip` and let control fall into the cold handlers, so the bias
    /// must stay on the safe side.
    ///
    pub(super) fn is_unconditional_terminator(&self) -> bool {
        matches!(
            self,
            Self::Ret
                | Self::BlockBreak(_)
                | Self::MethodRet(_)
                | Self::BlockBreakSpecialized { .. }
                | Self::MethodRetSpecialized { .. }
                | Self::SplicedExitToOuter { .. }
                | Self::Raise
                | Self::Deopt(_)
                | Self::RecompileDeopt { .. }
                | Self::RecompileDeoptSpecialized { .. }
        )
    }

    ///
    /// Is this a register-to-itself move (`RegMove(r, r)` / `FprMove(r, r)`,
    /// i.e. `dst == src`)? Such a move emits a no-op (`mov r, r` does not even
    /// touch the flags; `movapd x, x` is likewise inert), so the §21 peephole
    /// drops it. Both variants store their operands as `(src, dst)` — see the
    /// `Debug` formatters that render them as `dst = src`.
    ///
    fn is_self_move(&self) -> bool {
        match self {
            Self::RegMove(src, dst) => src == dst,
            Self::FprMove(src, dst) => src == dst,
            _ => false,
        }
    }

    ///
    /// Enumerate every `VirtFPReg` operand referenced by this
    /// instruction (in any role — read, write, or read-write).
    /// Used by `pop_frame` to compute the frame's max
    /// `VirtFPReg` id (and thus the stack-spill region size) and
    /// — once Phase 2's codegen-side spill expansion lands — to
    /// detect operands that need swap-load-swap-store.
    ///
    pub(super) fn fpr_operands(&self) -> Vec<FPReg> {
        match self {
            Self::FprMove(a, b) | Self::FprSwap(a, b) => vec![*a, *b],
            Self::FloatBinOp {
                binary_fpr: (l, r),
                dst,
                ..
            } => vec![*l, *r, *dst],
            Self::FloatBinOpImm { lhs, dst, .. } => vec![*lhs, *dst],
            Self::FloatUnOp { src, dst, .. } => vec![*src, *dst],
            Self::F64ToFpr(_, x) => vec![*x],
            Self::I64ToBoth(_, _, x) => vec![*x],
            Self::FprToStack(x, _) => vec![*x],
            // The home fpr rides along so the recursive `max_virt_fpreg_id`
            // scan sizes the *owner's* spill region for a home issued
            // under its call (the scan attributes every id in a subtree to each
            // enclosing frame — over-reservation by design).
            Self::StoreOuterFprHomeF { src, home } => {
                let mut v = match src {
                    OuterFprSrc::Fpr(f) => vec![*f],
                    OuterFprSrc::Imm(_) => vec![],
                };
                if let OuterFprHome::Hint { fpr, .. } = home {
                    v.push(*fpr);
                }
                v
            }
            Self::LoadOuterFprHomeF { dst, home } => {
                let mut v = vec![*dst];
                if let OuterFprHome::Hint { fpr, .. } = home {
                    v.push(*fpr);
                }
                v
            }
            // Same over-reservation as the two above: the adopted home's
            // id must size the owner's spill region.
            Self::GuardFloatToOuterHomeF { home, .. } | Self::BoxOuterHomeToDynVar { home, .. } => {
                if let OuterFprHome::Hint { fpr, .. } = home {
                    vec![*fpr]
                } else {
                    vec![]
                }
            }
            Self::FixnumToFpr(_, x) => vec![*x],
            Self::FloatToFpr(_, x, _) | Self::NumericToFpr(_, x, _, _) => vec![*x],
            Self::CFunc_F_F { src, dst, .. } => vec![*src, *dst],
            Self::CFunc_FF_F { lhs, rhs, dst, .. } => vec![*lhs, *rhs, *dst],
            Self::FloatCmp { lhs, rhs, .. } => vec![*lhs, *rhs],
            Self::FloatCmp3 { lhs, rhs } => vec![*lhs, *rhs],
            Self::FloatCmpFlags { lhs, rhs } => vec![*lhs, *rhs],
            Self::FloatCmpImm { lhs, .. } | Self::FloatCmpFlagsImm { lhs, .. } => vec![*lhs],
            _ => vec![],
        }
    }

    #[cfg(feature = "emit-asm")]
    pub fn dump(&self, store: &Store) -> String {
        match self {
            Self::RegToStack(gpr, slot) => format!("{:?} = {:?}", slot, gpr),
            Self::StackToReg(slot, gpr) => format!("{:?} = {:?}", gpr, slot),
            Self::LitToReg(val, gpr) => format!("{:?} = {}", gpr, val.debug(store)),
            Self::RegMove(src, dst) => format!("{:?} = {:?}", dst, src),
            Self::RegAdd(gpr, i) => format!("{:?} += {i}", gpr),
            Self::RegSub(gpr, i) => format!("{:?} -= {i}", gpr,),
            Self::RegToRSPOffset(gpr, offset) => format!("RSP[{offset}] = {:?}", gpr),
            Self::FprMove(src, dst) => format!("{:?} = {:?}", dst, src),
            Self::FprSwap(fp1, fp2) => format!("{:?} <-> {:?}", fp1, fp2),
            Self::FloatBinOp {
                kind,
                binary_fpr,
                dst,
            } => format!(
                "{:?} = {:?} {:?} {:?}",
                dst, binary_fpr.0, kind, binary_fpr.1
            ),
            Self::FloatBinOpImm { kind, lhs, rhs, dst } => {
                format!("{:?} = {:?} {:?} {rhs}", dst, lhs, kind)
            }
            Self::FloatUnOp { kind, src, dst } => format!("{:?} = {:?} {:?}", dst, kind, src),

            Self::F64ToFpr(f, dst) => format!("{:?} = {}", dst, f),
            Self::I64ToBoth(i, slot, fpr) => format!("{:?}:{:?} = {i}", slot, fpr),
            Self::FprToStack(fpr, slots) => format!("{:?} = {:?}", slots, fpr),
            Self::LitToStack(val, slot) => format!("{:?} = {}", slot, val.debug(store)),
            Self::DeepCopyLit(val, _using_fpr) => format!("DeepCopyLiteral {}", val.debug(store)),
            Self::FloatToFpr(gpr, fpr, _deopt) => format!("{:?} = {:?} Float to f64", fpr, gpr),
            Self::NumericToFpr(gpr, fpr, _deopt, _) => {
                format!("{:?} = {:?} Numeric to f64", fpr, gpr)
            }
            Self::GuardClassVersion {
                position: _,
                with_recovery: _,
                deopt: _,
            } => {
                format!("GuardClassVersion")
            }
            Self::GuardClass(gpr, class, _deopt) => format!("GuardClass {:?} {:?}", class, gpr),
            Self::GuardCapture(_deopt) => format!("Guard Capture"),
            Self::ReloadIfCaptured(slot) => format!("ReloadIfCaptured {:?}", slot),

            Self::CondBr(kind, label) => format!("condbr {:?} {:?}", kind, label),
            Self::NilBr(label) => format!("nil_br {:?}", label),
            Self::Br(label) => format!("br {:?}", label),
            Self::BrClassNe(gpr, class, label) => {
                format!("br_class_ne {:?} {:?} {:?}", gpr, class, label)
            }
            Self::BrClassNotIn(gpr, classes, label) => {
                format!("br_class_not_in {:?} {:?} {:?}", gpr, classes, label)
            }
            Self::ClassInToBool(gpr, classes) => {
                format!("class_in_to_bool {:?} {:?}", gpr, classes)
            }
            Self::CheckLocal(label) => format!("check_local {:?}", label),
            Self::OptCase {
                max,
                min,
                else_label,
                branch_labels,
            } => format!(
                "opt_case {:?}..{:?} {:?} else {:?}",
                min, max, branch_labels, else_label
            ),
            Self::Deopt(deopt) => format!("deopt {:?}", deopt),
            Self::RecompileDeopt {
                position,
                deopt: _,
                error: _,
                reason,
            } => {
                format!("recompile_deopt {:?} {:?}", position, reason)
            }
            Self::HandleError(error) => format!("handle_error {:?}", error),
            Self::DeoptIfNull(deopt) => format!("deopt_if_null {:?}", deopt),
            Self::FprSave(using_fpr, cont) => format!("fpr_save {:?} {cont}", using_fpr),
            Self::FprRestore(using_fpr, cont) => format!("fpr_restore {:?} {cont}", using_fpr),
            Self::ExecGc {
                write_back,
                error: _,
                deopt: _,
                site: _,
            } => format!("exec_gc {:?}", write_back),
            _ => format!("{:?}", self),
        }
    }
}

#[derive(Debug)]
pub enum SideExit {
    Evict(Option<(BytecodePtr, WriteBack)>),
    /// The trailing `u32` is the **chain-escalation frame count**
    /// (`doc/chain_deopt.md` §5 step 4 / §6), on `Deoptimize` /
    /// `RecompileDeoptimize` / `Error` alike: `0` does not escalate, `n`
    /// makes the handler call `runtime::chain_deopt` after its write-back
    /// to convert the `n` suspended frames of this compilation unit before
    /// this frame resumes in the interpreter (or starts unwinding).
    /// The trailing `bool` on `Deoptimize` / `RecompileDeoptimize` is
    /// meaningful in a frameless callee only: `true` makes the exit
    /// materialize the callee's frame and resume it in the interpreter
    /// (`LSideExitKind::Materialize`), `false` re-executes the whole call
    /// (`LSideExitKind::Redo`). An `Error` exit of a frameless callee
    /// always materializes. See [`AsmIr::materializes`].
    Deoptimize(BytecodePtr, WriteBack, u32, bool),
    ///
    /// A deopt that, after a small number of misses, recompiles the
    /// target (whole method/loop, or one specialized entry) with the
    /// given reason instead of falling back to the interpreter
    /// forever. Used as the receiver-class-guard miss target for
    /// monomorphic-compiled sends — BinCmp sites (Part B) and general
    /// method calls whose PMC has not yet observed class variance — so
    /// they flip to the non-deopting polymorphic path (class-set guard
    /// or PIC) once the VM has recorded a second receiver class.
    ///
    RecompileDeoptimize(
        BytecodePtr,
        WriteBack,
        RecompileReason,
        RecompileTarget,
        u32,
        bool,
    ),
    Error(BytecodePtr, WriteBack, u32),
    ///
    /// Not an exit at all: a "deopt" that is really a branch to an in-body
    /// label. Created in place of every `Deoptimize` while
    /// [`AsmIr::redirect_deopts`] is in force — inside the typed arm of a
    /// dispatch (`binary_dispatch`), whose argument guards and overflow /
    /// shift / divide-by-zero checks then fall to the residual (generic)
    /// arm instead of leaving the compiled code. The residual arm starts
    /// from the dispatch's entry state (operands at their stack homes, GP
    /// pool empty), which is exactly what a deopt write-back would have
    /// re-established — minus the trip through the interpreter.
    ///
    Branch(JitLabel),
}

///
/// What a `RecompileDeoptimize` side exit recompiles once its miss counter
/// is exhausted.
///
/// A whole-method / loop JIT recompiles by position (`None` = method entry,
/// `Some(pc)` = loop header); a specialized entry recompiles through its
/// `specialized_info` slot (the *relative* index this compile assigned —
/// the emitter adds `specialized_base`), which re-points the caller's patch
/// point at the fresh body.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum RecompileTarget {
    Whole(Option<BytecodePtr>),
    Specialized(usize),
}

///
/// Where an [`AsmInst::ColdBranch`] goes once it has counted its rare side.
///
#[derive(Clone, Copy, Debug)]
pub(crate) enum ColdExit {
    /// The side is pruned (`ColdSide::Prune`): leave through *recompile*
    /// once the counts no longer call it cold, through *deopt* until then.
    Prune {
        deopt: AsmDeopt,
        recompile: AsmDeopt,
    },
    /// The side is compiled at *resume* (`ColdSide::Watch`): leave through
    /// *recompile* once the counts call it cold, go on to *resume* until
    /// then.
    ///
    /// The rare side may stop running altogether, and then its stub never
    /// runs again to see that the counts call it cold: optcarrot's
    /// `PPU#wait_one_clock` reaches `Fiber.yield` only while the game
    /// boots. So the warm side looks at the counts too, once in
    /// 2^`WATCH_WARM_CHECK_SHIFT` of its runs, and leaves through
    /// *warm_recompile* (the warm side's own state and pc) once they call
    /// the rare side cold.
    Watch {
        recompile: AsmDeopt,
        resume: JitLabel,
        warm_recompile: AsmDeopt,
    },
}

///
/// The flags a `RangeCover { flags: true }` leaves: the predicate of the
/// last endpoint compare it makes. A failed compare against the start
/// (when there is an end compare after it) leaves flags that read false
/// for `Lt` / `Le`; with no end, the start compare is the whole answer.
/// `None` when neither endpoint bounds anything (the answer is `true`).
///
pub(crate) fn range_cover_flags_kind(
    start: RangeEnd,
    end: RangeEnd,
    exclude_end: bool,
) -> Option<crate::ast::CmpKind> {
    use crate::ast::CmpKind;
    let bounded = |e: RangeEnd| !matches!(e, RangeEnd::Const(v) if v.is_nil());
    if bounded(end) {
        Some(if exclude_end { CmpKind::Lt } else { CmpKind::Le })
    } else if bounded(start) {
        Some(CmpKind::Ge)
    } else {
        None
    }
}
