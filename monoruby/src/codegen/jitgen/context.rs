//
// Just-in-time compiler module.
//

use super::*;
use crate::codegen::jitgen::state::{CmpOperands, Guarded, IntRange};

mod cond_fusion;
mod deps;
mod frame_cfg;
mod frameless;

use cond_fusion::CondFusion;
pub(in crate::codegen) use deps::UnitDeps;
use frame_cfg::FrameCfg;
pub(in crate::codegen) use frameless::FramelessPolicy;
pub(in crate::codegen::jitgen) use frameless::UnitFailure;

///
/// Unique identifier for a specialized method / block frame within a
/// single JIT compilation. Used by [`AsmInst::LoadDynVarSpecialized`] /
/// [`AsmInst::StoreDynVarSpecialized`] hints to defer concrete stack
/// offset computation until after every frame's size is finalized.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct SpecializedId(pub(super) usize);

///
/// Per-frame stack-size pair recorded in
/// [`JitContext::specialized_frame_sizes`]. `total` is the dynamic
/// `stack_offset` at pop time (`base` plus any JIT-managed spill);
/// `base` is the immutable value snapshotted at frame creation. The
/// difference is what the Loop-JIT-side rsp bump consumes.
///
///
/// K1 keyword-deferral record for a specialized pure trampoline frame
/// (`def f(...) = g(...)`) whose caller passes literal keywords: the
/// caller's kw window that backs `f`'s un-materialized `**kwrest` Hash.
/// (The positional half of the forward — `f`'s rest `Array` — is an
/// elided object, `VirtualSrc::CallerSlots`, and needs no record here;
/// see `doc/escape_analysis.md`.)
///
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(crate) struct DeferredForward {
    /// K1: `(f's **kwrest local, caller kw base, names in slot order)` —
    /// `names[i]`'s value lives at caller slot `kw_pos + i`.
    pub kw: Option<(SlotId, SlotId, Box<[IdentId]>)>,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct FrameSizes {
    pub(super) total: usize,
    pub(super) base: usize,
}

///
/// Walk every `AsmIr` reachable from `asm_info` (main inst stream,
/// inline / outline bridges, and recursively the
/// `specialized_methods`) and return the maximum `VirtFPReg.0` seen
/// in any `fpr` operand. `None` if no `VirtFPReg` is referenced.
///
pub(super) fn max_virt_fpreg_id(asm_info: &AsmInfo) -> Option<usize> {
    let mut max: Option<usize> = None;
    let mut bump = |id: usize| {
        max = Some(match max {
            Some(m) if m >= id => m,
            _ => id,
        });
    };
    for (_, ir) in &asm_info.ir {
        for inst in ir.inst_iter() {
            for v in inst.fpr_operands() {
                bump(v.0);
            }
        }
    }
    for (ir, _, _) in &asm_info.outline_bridges {
        for inst in ir.inst_iter() {
            for v in inst.fpr_operands() {
                bump(v.0);
            }
        }
    }
    for (ir, _) in asm_info.inline_bridges.values().map(|b| &**b) {
        for inst in ir.inst_iter() {
            for v in inst.fpr_operands() {
                bump(v.0);
            }
        }
    }
    for SpecializeInfo { info, .. } in &asm_info.specialized_methods {
        if let Some(id) = max_virt_fpreg_id(info) {
            bump(id);
        }
    }
    max
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) enum JitType {
    /// JIT for method / block.
    Entry,
    /// specialized JIT for method / block.
    Specialized {
        idx: usize,
        args_info: JitArgumentInfo,
    },
    /// JIT for loop.
    Loop(BytecodePtr),
}

#[derive(Debug)]
pub(super) struct SpecializeInfo {
    pub(super) entry: JitLabel,
    /// Boxed: a frame with one callee holds a `Vec` of these with room
    /// for four.
    pub(super) info: Box<AsmInfo>,
}

///
/// The information of the given block for the frame.
///
pub struct JitBlockInfo {
    ///
    /// `FuncId` of the block.
    ///
    pub block_fid: FuncId,
    ///
    /// `ClassId` of the *self*.
    ///
    pub self_class: ClassId,
    ///
    /// Offset of the outer frame. this must be > 0.
    ///
    pub outer: usize,
}

impl JitBlockInfo {
    pub(super) fn new(block_fid: FuncId, self_class: ClassId, outer: usize) -> Self {
        Self {
            block_fid,
            self_class,
            outer,
        }
    }

    pub(super) fn add(&self, outer: usize) -> Self {
        Self {
            block_fid: self.block_fid,
            self_class: self.self_class,
            outer: self.outer + outer,
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub(super) struct JitArgumentInfo(
    pub Option<Vec<LinkMode>>,
    ///
    /// The parameters this call hands over in a register instead of in
    /// the callee's frame slot, with the pool register each arrives in
    /// (`JitContext::plan_float_args`). Part of the callee's identity:
    /// it is the callee's entry state that binds them.
    ///
    pub Vec<(SlotId, FPReg)>,
    ///
    /// The parameters this call hands over as elided objects
    /// (`doc/escape_analysis.md`): the callee's `*rest` parameter, whose
    /// `Array` is not built, and the elided literals the caller passes as
    /// arguments. Each one's slot is `V` in the callee's entry state, the
    /// object registered under it (`SlotState::new_method`). Part of the
    /// callee's identity like the register-passed floats.
    ///
    pub Vec<(SlotId, VirtualSrc)>,
    ///
    /// The value ranges of the fixnum parameters the call site knows
    /// something about (`IntRange`): a loop counter handed to a method or
    /// a block stays a proven index there. Part of the callee's identity:
    /// its entry state records them.
    ///
    pub Vec<(SlotId, IntRange)>,
);

impl JitArgumentInfo {
    pub(super) fn new(
        slot: Vec<LinkMode>,
        virtuals: Vec<(SlotId, VirtualSrc)>,
        ranges: Vec<(SlotId, IntRange)>,
    ) -> Self {
        Self(Some(slot), vec![], virtuals, ranges)
    }
}

#[derive(Debug)]
pub(in crate::codegen) struct AsmInfo {
    ///
    /// Type of compilation for this frame.
    ///
    jit_type: JitType,
    ///
    /// A specialized callee compiled *frameless*: called without a Ruby
    /// frame of its own (no control frame, no header), and every side
    /// exit hands the whole call back to the caller, which re-executes it
    /// in the interpreter. See `compile/frameless_call.rs`.
    ///
    pub(super) frameless: bool,
    ///
    /// A frameless callee whose `self` is an object its caller allocated
    /// just before the call and nothing has seen since (the `initialize`
    /// body `inline_class_new` drives): `self` is proven unfrozen at the
    /// head of every basic block until the first instruction that could
    /// run Ruby code, which drops the proof and clears this. See
    /// `compile_basic_block`.
    ///
    pub(super) self_fresh: bool,
    ///
    /// A loop-free frameless callee on its caller's `self`, called where
    /// the caller had proven `self` unfrozen: like [`Self::self_fresh`]
    /// for the frozen guard of its ivar stores (`self` is proven unfrozen
    /// at the head of every basic block until the first instruction that
    /// could run Ruby code), but `self` is not young.
    ///
    pub(super) self_unfrozen: bool,
    ///
    /// A framed callee specialized at a call site where it could not be
    /// frameless only because of a branch side that runs rarely: the
    /// side is watched (`ColdSide::Watch`, `FramelessPolicy::watch`).
    ///
    pub(super) watch_branches: bool,
    ///
    /// A frameless callee whose receiver is its caller's own `self` (same
    /// object, so same class): the caller's entry check of `self`'s heap
    /// ivar table covers this frame too (`Codegen::self_ivars_prepared`).
    ///
    pub(super) self_is_callers: bool,
    ///
    /// A frameless callee on its caller's `self` whose call site holds
    /// `self`'s ivar buffer in the base register (so the table exists):
    /// the callee is entered with the base live (`send_frameless`).
    ///
    pub(super) entry_ivar_base: bool,
    ///
    /// The version guards (class, ivar type, constant) a frameless callee's
    /// call site holds: its entry starts from them
    /// (`AbstractState::adopt_version_guards`).
    ///
    pub(super) entry_guards: [bool; 3],
    ///
    /// Level of inlining.
    ///
    specialize_level: usize,
    ///
    /// `ISeqId` of the frame.
    ///
    pub iseq_id: ISeqId,
    ///
    /// `ClassId`` of *self*.
    ///
    pub self_class: ClassId,
    ///
    /// Object type of *self*.
    ///
    pub self_ty: Option<ObjTy>,

    ///
    /// Information for `JitLabel`s`.
    ///
    labels: Vec<Option<DestLabel>>,
    ///
    /// Destination labels for each BasicBlock.
    ///
    basic_block_labels: HashMap<BasicBlockId, JitLabel>,
    ///
    /// Jump-threading aliases: a `JitLabel` mapped here resolves to its
    /// target instead of itself. Populated for the entry labels of
    /// *empty* outline bridges (a `Side` edge whose write-back glue is a
    /// no-op): rather than emit a one-instruction `b dest_bb` forwarder,
    /// the branch that targeted the bridge resolves straight to the
    /// destination block. `resolve_label` chases the chain.
    ///
    label_alias: HashMap<JitLabel, JitLabel>,

    ///
    /// Generated AsmIr.
    ///
    ir: Vec<(Option<BasicBlockId>, AsmIr)>,
    ///
    /// Information for inlined bridges. A value is boxed so that a body
    /// with one bridge does not hold four buckets of `AsmIr`s.
    ///
    inline_bridges: HashMap<Option<BasicBlockId>, Box<(AsmIr, Option<BasicBlockId>)>>,
    ///
    /// Information for outlined bridges.
    ///
    outline_bridges: Vec<(AsmIr, JitLabel, BasicBlockId)>,

    ///
    /// Flag whether ivar on the heap is accessed in this context.
    ///
    pub ivar_heap_accessed: bool,

    ///
    /// Information for specialized method / block.
    ///
    pub(super) specialized_methods: Vec<SpecializeInfo>,

    ///
    /// For `JitType::Loop`, the bytes the JIT itself adds to `rsp`
    /// at loop entry (matching the `addq rsp, _` emitted at every
    /// side-exit handler). Populated by the pre-codegen resolve
    /// pass; `0` for non-Loop frames or Loop frames with no
    /// JIT-managed spill space.
    ///
    pub(super) loop_jit_spill_bytes: usize,

    ///
    /// Identifier of the [`JitStackFrame`] that owns this `AsmInfo`.
    /// Set by [`JitContext::push_frame`]. Used by `expand_spills` to
    /// look up the frame's `base_stack_offset` from
    /// [`JitContext::specialized_frame_sizes`] when resolving spill
    /// slot offsets.
    ///
    pub(super) specialized_id: SpecializedId,

    ///
    /// Snapshot of the frame's immutable `base_stack_offset` taken
    /// at `pop_frame`. Lets codegen-side spill-aware lowerings (e.g.
    /// `FprBinOp`) compute the rbp-relative offset of a spilled
    /// `VirtFPReg` directly without re-querying
    /// [`JitContext::specialized_frame_sizes`].
    ///
    pub(super) base_stack_offset: usize,

    ///
    /// Source map for bytecode index and machine code position.
    ///
    pub(super) sourcemap: Vec<(BcIndex, usize)>,
    ///
    /// Start position of the machine code in `JitMemory`.
    ///
    pub(super) start_codepos: usize,
    /// aarch64: side-exit handler `LInst`s accumulated by `gen_asm` and
    /// emitted in one outlined island — at the frame's end, or mid-stream
    /// when the hot run since the last island approaches the `TBZ`/`TBNZ`
    /// imm14 range (see `a64_drain_side_exits`). Compiled out on x86-64,
    /// which outlines its handlers to the cold page instead.
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) pending_side_exits: Vec<crate::codegen::jitgen::lir::LInst>,
    /// aarch64: code position of the last side-exit island (or the frame
    /// start), the base the hot-run length is measured from.
    pub(in crate::codegen) side_exit_watermark: usize,
    /// aarch64: indices into `pending_side_exits` whose labels have been
    /// referenced since their last thunk — the only ones a thunk island has
    /// to bind (binding all of them made the island itself outgrow the
    /// `TBZ` reach on handler-heavy frames).
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) touched_side_exits: std::collections::HashSet<usize>,
}

impl AsmInfo {
    ///
    /// Give back the spare capacity of a finished frame's containers.
    ///
    /// A unit keeps the `AsmInfo` of every body inlined into it until its
    /// back end has run, and a small body's vectors — a block or two, one
    /// bridge, one side exit, one callee, each element a few hundred
    /// bytes — were grown to room for four. For the 31,000 bodies that
    /// are one unit of ruby-bench's 30k_methods that spare room was most
    /// of 300 MB.
    ///
    pub(super) fn shrink(&mut self) {
        for (_, ir) in self.ir.iter_mut() {
            ir.shrink();
        }
        for b in self.inline_bridges.values_mut() {
            b.0.shrink();
        }
        for (ir, _, _) in self.outline_bridges.iter_mut() {
            ir.shrink();
        }
        self.ir.shrink_to_fit();
        self.outline_bridges.shrink_to_fit();
        self.inline_bridges.shrink_to_fit();
        self.labels.shrink_to_fit();
        self.basic_block_labels.shrink_to_fit();
        self.specialized_methods.shrink_to_fit();
    }

    ///
    /// Does this body read its own LFP header while it runs compiled
    /// ([`AsmIr::reads_frame_header`])? A frameless callee's window gets
    /// the header written at the call only when it does
    /// (`AbstractState::fill_window`).
    ///
    pub(super) fn entry_rdi_used(&self) -> bool {
        self.ir.iter().any(|(_, ir)| ir.entry_rdi_used())
            || self.inline_bridges.values().any(|b| b.0.entry_rdi_used())
            || self
                .outline_bridges
                .iter()
                .any(|(ir, _, _)| ir.entry_rdi_used())
    }

    /// See [`AsmIr::thread_bare_returns`].
    fn thread_bare_returns(&mut self, segs: &[JitLabel]) {
        for (_, ir) in self.ir.iter_mut() {
            ir.thread_bare_returns(segs);
        }
        for (ir, _) in self.inline_bridges.values_mut().map(|b| &mut **b) {
            ir.thread_bare_returns(segs);
        }
        for (ir, _, _) in self.outline_bridges.iter_mut() {
            ir.thread_bare_returns(segs);
        }
    }

    pub(super) fn reads_frame_header(&self) -> bool {
        self.ir.iter().any(|(_, ir)| ir.reads_frame_header())
            || self
                .inline_bridges
                .values()
                .any(|b| b.0.reads_frame_header())
            || self
                .outline_bridges
                .iter()
                .any(|(ir, _, _)| ir.reads_frame_header())
    }

    /// See [`AsmIr::reads_outer_word`].
    pub(super) fn reads_outer_word(&self) -> bool {
        self.ir.iter().any(|(_, ir)| ir.reads_outer_word())
            || self.inline_bridges.values().any(|b| b.0.reads_outer_word())
            || self
                .outline_bridges
                .iter()
                .any(|(ir, _, _)| ir.reads_outer_word())
    }

    fn dup(&self) -> Self {
        Self {
            jit_type: self.jit_type.clone(),
            frameless: self.frameless,
            self_fresh: self.self_fresh,
            self_unfrozen: self.self_unfrozen,
            watch_branches: self.watch_branches,
            self_is_callers: self.self_is_callers,
            entry_ivar_base: self.entry_ivar_base,
            entry_guards: self.entry_guards,
            specialize_level: self.specialize_level,
            iseq_id: self.iseq_id,
            self_class: self.self_class,
            self_ty: self.self_ty,
            labels: self.labels.clone(),
            basic_block_labels: self.basic_block_labels.clone(),
            label_alias: HashMap::default(),
            ir: vec![],
            outline_bridges: vec![],
            inline_bridges: HashMap::default(),
            specialized_methods: vec![],
            loop_jit_spill_bytes: 0,
            specialized_id: SpecializedId(usize::MAX),
            base_stack_offset: 0,
            ivar_heap_accessed: false,
            sourcemap: vec![],
            start_codepos: 0,
            #[cfg(target_arch = "aarch64")]
            pending_side_exits: Vec::new(),
            side_exit_watermark: 0,
            #[cfg(target_arch = "aarch64")]
            touched_side_exits: std::collections::HashSet::default(),
        }
    }

    pub(super) fn is_specialized(&self) -> bool {
        matches!(self.jit_type, JitType::Specialized { .. })
    }

    #[cfg(any(feature = "emit-asm", feature = "jit-log"))]
    pub(super) fn specialize_level(&self) -> usize {
        self.specialize_level
    }

    ///
    /// Resolve *JitLabel* and return *DestLabel*.
    ///
    pub(super) fn resolve_label(&mut self, jit: &mut JitMemory, label: JitLabel) -> DestLabel {
        // Follow jump-threading aliases first (bounded: aliases only ever
        // point at a real BB label, which is never itself aliased, so the
        // chain is at most one hop — the loop is just defensive).
        let mut label = label;
        let mut guard = self.label_alias.len() + 1;
        while let Some(&next) = self.label_alias.get(&label) {
            label = next;
            guard -= 1;
            if guard == 0 {
                break;
            }
        }
        match &self.labels[label.0] {
            Some(l) => l.clone(),
            None => {
                let l = jit.label();
                self.labels[label.0] = Some(l.clone());
                l
            }
        }
    }

    ///
    /// Partition the outline bridges into *empty* (no write-back glue) and
    /// the rest. For each empty one, install a jump-threading alias from the
    /// bridge's entry label to its destination block, so the branch that
    /// targeted the bridge resolves straight through (the empty `b dest_bb`
    /// forwarder is never emitted). Returns the non-empty bridges, which the
    /// caller still emits.
    ///
    pub(super) fn thread_empty_outline_bridges(&mut self) -> Vec<(AsmIr, JitLabel, BasicBlockId)> {
        let bridges = std::mem::take(&mut self.outline_bridges);
        let mut keep = Vec::with_capacity(bridges.len());
        for (ir, dest, bbid) in bridges {
            if ir.is_empty() {
                let target = self.basic_block_labels.get(&bbid).copied().unwrap();
                self.label_alias.insert(dest, target);
            } else {
                keep.push((ir, dest, bbid));
            }
        }
        keep
    }

    ///
    /// The label *label* resolves to once jump-threading aliases are
    /// followed (`resolve_label`), as a `JitLabel`: two labels are the same
    /// emission point when their canonical forms agree.
    ///
    pub(super) fn canonical_label(&self, label: JitLabel) -> JitLabel {
        let mut label = label;
        let mut guard = self.label_alias.len() + 1;
        while let Some(&next) = self.label_alias.get(&label) {
            label = next;
            guard -= 1;
            if guard == 0 {
                break;
            }
        }
        label
    }

    pub(super) fn resolve_bb_label(&mut self, jit: &mut JitMemory, bb: BasicBlockId) -> DestLabel {
        let label = self.basic_block_labels.get(&bb).copied().unwrap();
        self.resolve_label(jit, label)
    }

    pub(super) fn detach_ir(&mut self) -> Vec<(Option<BasicBlockId>, AsmIr)> {
        std::mem::take(&mut self.ir)
    }

    // bridge operations

    pub(super) fn inline_bridge_exists(&self, src_bb: BasicBlockId) -> bool {
        self.inline_bridges.contains_key(&Some(src_bb))
    }

    pub(super) fn inline_bridge_exists_for(&self, src_bb: Option<BasicBlockId>) -> bool {
        self.inline_bridges.contains_key(&src_bb)
    }

    pub(super) fn remove_inline_bridge(
        &mut self,
        src_bb: Option<BasicBlockId>,
    ) -> Option<(AsmIr, Option<BasicBlockId>)> {
        self.inline_bridges.remove(&src_bb).map(|b| *b)
    }

    // pre-codegen rewrite helpers

    pub(super) fn iter_ir_mut(&mut self) -> std::slice::IterMut<'_, (Option<BasicBlockId>, AsmIr)> {
        self.ir.iter_mut()
    }

    ///
    /// Some stream of this frame — a block, or a bridge between blocks —
    /// compiled something a frameless callee cannot run
    /// ([`AsmIr::frameless_violation`]).
    ///
    pub(super) fn has_frameless_violation(&self) -> bool {
        self.ir.iter().any(|(_, ir)| ir.frameless_violation())
            || self
                .outline_bridges
                .iter()
                .any(|(ir, ..)| ir.frameless_violation())
            || self
                .inline_bridges
                .values()
                .any(|b| b.0.frameless_violation())
    }

    pub(super) fn iter_outline_bridges_mut(
        &mut self,
    ) -> std::slice::IterMut<'_, (AsmIr, JitLabel, BasicBlockId)> {
        self.outline_bridges.iter_mut()
    }

    pub(super) fn iter_inline_bridges_mut(
        &mut self,
    ) -> impl Iterator<Item = &mut (AsmIr, Option<BasicBlockId>)> {
        self.inline_bridges.values_mut().map(|b| &mut **b)
    }

    pub(super) fn iter_specialized_methods_mut(
        &mut self,
    ) -> std::slice::IterMut<'_, SpecializeInfo> {
        self.specialized_methods.iter_mut()
    }
}

///
/// How a JIT-spliced non-local exit reaches the `ensure` body it must run
/// (issue #1185) — see [`JitContext::try_splice_exit`].
///
/// The region belongs to a *suspended* frame the unwind crosses: tear down
/// to that frame's in-progress call site and land there. Both offsets are
/// distances from the current rbp — to the host frame (whose LFP keys the
/// deferral) and to the frame the host called (where the teardown's
/// `leave; ret` returns from).
///
/// There was a second shape, `SameFrame`: the region belonging to the
/// frame being compiled, reached by an ordinary forward branch into its
/// shared `ensure` body (stage 1, #1187). It became unreachable when
/// bytecodegen started replaying a frame's own `ensure` bodies inline
/// ahead of the exit (#1370) — the exit then crosses no region of its own
/// — and was removed.
///
pub(in crate::codegen) struct SplicePlan {
    pub host: DynVarOffset,
    pub callee: DynVarOffset,
    /// The frame the exit's target is in the JIT's layout — see
    /// [`AsmInst::SplicedExitToOuter`]'s `expect`.
    pub expect: DynVarOffset,
}

///
/// What a host's `EnsureEnd` does with a spliced exit of one kind once
/// its body has run (issue #1185): the position it tears down to, and
/// whether that is the end of the road.
///
/// A host's recorded route for one kind of spliced exit: where it goes,
/// and what the exits taking it claimed about their value (joined).
pub(super) type SplicedRoute = (SpliceHop, ReturnState);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum SpliceHop {
    /// Deliver: pop down to the frame at this position and `ret` the
    /// value into its caller.
    Final(usize),
    /// Hand on: the host at this position has an `ensure` to run too.
    /// Re-key the deferral on it, pop down to the frame it called and
    /// `ret` the marker into its landing, exactly as the exit did.
    Next(usize),
}

///
/// Virtual Stack frame for specialized compilation.
///
///
/// One plain `Ret` of a specialized frame, recorded as an incoming edge
/// of its call site's continuation (`JitStackFrame::return_edges`).
///
pub(super) struct ReturnEdge {
    /// The segment label the `Ret` branched to.
    seg: JitLabel,
    /// The chain prefix (every frame through the caller) at the return.
    chain: Vec<FrameRef>,
    /// The returning frame's own state at the return.
    inner: AbstractFrame,
    /// The returned slot.
    ret_slot: SlotId,
    /// The return's basic block.
    bbid: BasicBlockId,
    /// The elided object the returned slot holds, left in place for the
    /// segment to drop or allocate (`doc/escape_analysis.md` §8).
    virt: Option<VirtualSrc>,
    /// [`SELF_IVAR_BASE`](super::asmir::SELF_IVAR_BASE) holds `self`'s
    /// ivar buffer at the branch to the segment.
    ivar_base: bool,
}

pub(super) struct JitStackFrame {
    pub asm_info: AsmInfo,

    ///
    /// Outer frame. (None for methods)
    ///
    outer: Option<usize>,
    ///
    /// Callsite Id.
    ///
    callid: Option<CallSiteId>,
    ///
    /// Snapshot of `AbstractScopeState`` when the child method is called.
    ///
    /// Publishing a nested compile's view of this frame *into* this field
    /// is not available and must not be added back: this is where the
    /// frame's own compile parks the state it will resume from, and
    /// overwriting it with a view taken at a different program point, in
    /// a different frame's terms, resumed garbage — three levels of
    /// nested blocks segfaulted in generated code. What a nested compile
    /// has to tell an outer frame is only that a slot was widened, and
    /// that arrives through `widen_outer_slot` / `widen_outer_at_pos`.
    ///
    abstract_state: Option<AbstractFrame>,
    ///
    /// The refinement set the code written in this frame's iseq resolves
    /// under (`Store::iseq_refinements`): the snapshot its `def` took for
    /// a method, the home scope's live cell for a block.
    ///
    /// Per frame, not per compilation unit: a callee inlined into a scope
    /// that activated refinements was still written outside it, and a
    /// refined method inlined into an unrefined caller sees its own
    /// refinement's siblings (`doc/refinements.md` §3.5). `EMPTY` for
    /// every frame of a program that never refines anything, which keeps
    /// the emitted code what it was before refinements existed. Recorded
    /// with each compile-time resolution in
    /// [`UnitDeps::inline_method_cache`], so the class-version repair
    /// re-asks the question the frame asked (§6.6).
    ///
    refinements: RefinementSetId,

    ///
    /// The Symbol this (method) frame was handed as its block: the call
    /// site it is specialized for passes `&:sym`, and a `yield x` in it is
    /// the call `x.sym` (`JitContext::symbol_yield`). `None` for a frame
    /// that is not a method specialized for such a site.
    ///
    given_symbol: Option<IdentId>,

    ///
    /// The parameters of this (frameless block) frame that the `yield`
    /// running it hands over in a pool register, with nothing stored in
    /// the window (`JitContext::yield_entry_regs`): bound at the frame's
    /// `InitMethod`.
    ///
    entry_regs: Vec<(GP, SlotId)>,

    ///
    /// Whether this (method) frame's `self` is its caller's: a specialized
    /// method body called on `self` from a frame of the same class. Its
    /// entry then starts from the caller's proven-set ivar slots, and its
    /// return hands its own back (`Invariants::self_ivars_set`).
    ///
    same_self: bool,
    ///
    /// Whether this frame is a block whose `self` is its lexical parent's
    /// (any inlined block but a `define_method` body): its entry starts
    /// from the parent's proven-set ivar slots.
    ///
    block_self: bool,

    ///
    /// Whether this function is a method, a class definition, or a top-level.
    ///
    is_not_block: bool,
    /// The frame's own walk over its control-flow graph (see
    /// [`FrameCfg`]).
    cfg: FrameCfg,
    ///
    /// The frame-global ledger of persistent spill-home ids: one past the
    /// highest id ever issued as a raw-f64 *home* in this frame's file
    /// (loop-entry adoptions, made while the frame is suspended). Context-side — a `JitStackFrame` exists once
    /// per frame and is never cloned per branch — because a home id is a
    /// physical resource (a stack slot in the frame, baked into callee
    /// code as an address), not a per-path belief: two branches handing
    /// out the same id to different homes could never be repaired by a
    /// join. Issued ids stay reserved for the life of the frame: on
    /// resume the frame's file is grown to this mark, so a home whose
    /// claim was dropped at a join is never re-issued to a transient —
    /// spill-resident values are not saved across calls, and the callee
    /// code that established the home still writes it at runtime.
    ///
    spill_home_watermark: usize,
    ///
    /// The ids that ledger actually issued as homes, as opposed to the
    /// ordinary allocator's spills, which share this file and this id
    /// space. `FPReg(id) >= PHYS_FPR_POOL` says only "spill-resident":
    /// under register pressure the plain allocator spills too, so it is
    /// not the predicate for "this is a home". The loop-entry adoption
    /// needs the exact set, since it force-binds the id at the loop head
    /// (`keep_backedge_floats`' `adopt_deferred`) instead of asking the
    /// allocator for one.
    ///
    spill_home_ids: std::collections::HashSet<usize>,
    ///
    /// Contexts for returning from this frame.
    ///
    return_context: HashMap<usize, ReturnState>,
    ///
    /// The paths that leave this frame's subtree other than by a plain
    /// return and land in a frame of the unit: a `break`, which lands
    /// where the block was handed over, and a `return` out of a block,
    /// which lands where its method was called. Keyed by the stack
    /// position of the frame they land in; the value is the join of
    /// those paths' chains up to and including that frame.
    ///
    /// The landing is the continuation of a call, the same code a plain
    /// return of that call resumes, so these are edges of the same
    /// merge: [`JitContext::build_return_segments`] joins them with the
    /// return edges. They travel up one frame per finished callee, like
    /// `return_context`.
    ///
    exit_chains: HashMap<usize, Vec<FrameRef>>,

    ///
    /// Machine stack offset for this frame. May be temporarily bumped
    /// by [`JitContext::specialized_compile`] for the duration of a
    /// nested specialized call (`+= using_fpr.offset()` then `-=`),
    /// so this is the *dynamic* value at any moment. The base value
    /// is preserved in [`Self::base_stack_offset`].
    ///
    stack_offset: usize,

    ///
    /// Initial (immutable) value of [`Self::stack_offset`] at frame
    /// creation. The dynamic field gets `+=`/`-=` adjustments inside
    /// `specialized_compile`; this snapshot lets emit-time helpers
    /// recover the bump (`stack_offset - base_stack_offset`) that
    /// [`JitContext::specialized_frame_sizes`] alone does not capture.
    ///
    base_stack_offset: usize,

    ///
    /// The bytes this frame's native frame grows by to hold the virtual
    /// frames of its inline (frameless) callees: the largest window any of
    /// them needs ([`JitContext::note_inline_window`]). The window sits
    /// right below the slot area, where the spill region would otherwise
    /// begin, so the frame's own spills move down by this much
    /// ([`JitContext::pop_frame`]). Inline callees of this frame's inline
    /// callees are inside *their* windows, which their totals account for.
    ///
    window_bytes: usize,

    ///
    /// Unique identifier assigned by [`JitContext::push_frame`]. After
    /// the frame is popped via [`JitContext::pop_frame`], the
    /// finalised `stack_offset` is recorded in
    /// [`JitContext::specialized_frame_sizes`] under this id and used
    /// by the pre-codegen pass to resolve `DynVarOffset::Hint`
    /// hints into concrete byte offsets.
    ///
    specialized_id: SpecializedId,

    ///
    /// True iff any deopt-able side exit was emitted during this
    /// frame's compilation, including from inlined sub-iseqs whose
    /// compile-time deopt fact has been propagated up. Used by
    /// `compile_specialized_func` to taint a `ReturnValue::Const`
    /// before it leaks to the caller — see
    /// `ReturnState::taint_for_unmodeled_rescue` for the dual case.
    ///
    /// Aggregated from `AsmIr::had_deopt()` at every
    /// `push_ir`/`add_inline_bridge`/`add_outline_bridge`, and
    /// propagated from inlined sub-iseqs in
    /// `compile_specialized_func`.
    ///
    pub(super) had_deopt: bool,

    ///
    /// Some `yield` in this frame was lowered as a generic call rather
    /// than inlined ([`JitContext::compile_yield_specialized`]), so the
    /// block it invokes runs as a compilation unit of its own and any
    /// store it makes into an outer frame is invisible here.
    ///
    pub(super) generic_yield: bool,
    ///
    /// The caller's FP save set frozen when this frame's specialized
    /// compile began (`specialized_compile`): the callee's static
    /// frame-chain offsets are laid out over it, so the call emission
    /// must save exactly this set. Filled by `specialized_compile`.
    ///
    pub(super) call_site_using_fpr: UsingFpr,
    /// K1: set when a trampoline forwarding consumer routed the caller's
    /// literal keywords straight from the caller's kw window (elided
    /// `f`'s `**kwrest` Hash). Aggregated from `AsmIr::kw_routed()` like
    /// `had_deopt`, surfaced via `compile_specialized_func`.
    pub(super) kw_routed: bool,
    /// K1 veto (see `AsmIr::kw_vetoed`): some forwarding consume needs
    /// the real `**kwrest` Hash. Aggregated like `kw_routed`; the
    /// producer skips building the Hash only when
    /// `kw_routed && !kw_vetoed`.
    pub(super) kw_vetoed: bool,

    ///
    /// Some path returns out of this frame with a boxed `rax` that no
    /// return segment emitted: a non-local `return` or a `break`, whose
    /// teardown returns on its own. Their value cannot follow the
    /// float-return convention, so its presence anywhere in the subtree
    /// rules the convention out for this frame. Propagated one level up
    /// in `compile_specialized_func`, like `had_deopt`.
    ///
    pub(super) has_boxed_return: bool,

    ///
    /// Every compiled return of this frame reaches its call site's
    /// continuation with `self`'s ivar buffer in the base register: each
    /// branches to its segment with it (`ReturnEdge::ivar_base`), no
    /// segment touches it, and no `break` / non-local `return` lands at
    /// the continuation. Decided in `build_return_segments`; read only for
    /// a frameless callee on its caller's `self` (`send_frameless`).
    ///
    pub(super) ret_ivar_base: bool,

    ///
    /// Every compiled return of this frame is reached with `self` proven
    /// unfrozen (the unfrozen-slot proofs, `JitContext::unfrozen_slots`),
    /// and no `break` / non-local `return` lands at the continuation.
    /// Read only for a frameless callee on its caller's `self`, whose
    /// caller then keeps the proof past the call (`send_frameless`).
    ///
    pub(super) ret_unfrozen: bool,

    ///
    /// This frame's compiled return segments hand the value to the call
    /// site as a raw f64 in the float-return register rather than boxed
    /// in rax (`AsmInst::FloatRetStore`). Decided once, in
    /// `build_return_segments`, and binding on the call site: a site that
    /// read rax here would read the placeholder.
    ///
    pub(super) float_return: bool,

    ///

    ///
    /// `ensure` regions of this frame with JIT-spliced non-local exits
    /// (issue #1185), keyed by the region's `EnsureEnd` bc index. Each
    /// half records the *stack position* the exit of that kind unwinds
    /// to, so the `EnsureEnd` arm knows which specialized-teardown
    /// dispatch arms to emit and where each hands the exit: `(break,
    /// method_return)`, each a [`SpliceHop`] with the join of the claims
    /// the exits routed through it made about their value, which the
    /// delivering host's return context carries to the target.
    ///
    /// The position is recorded at splice time because the exit may not
    /// live in this frame at all: a stage-2 splice is requested by a
    /// *nested* frame whose unwind crosses this one, and its home is
    /// resolved there, not here (`iter_caller_pos` asked at the
    /// `EnsureEnd` would answer for this frame).
    ///
    pub(super) spliced_ensures: HashMap<BcIndex, (Option<SplicedRoute>, Option<SplicedRoute>)>,
    ///
    /// Stage-2 splice (#1185): the landing this frame's *in-progress*
    /// specialized call must emit, requested by the nested compile
    /// running inside it. `(ensure body's entry block, break, return)`.
    /// Consumed — and cleared — by the call site once the nested compile
    /// returns.
    ///
    pub(super) pending_splice_landing: Option<(BasicBlockId, bool, bool)>,
    ///
    /// Whether the specialized call this frame is currently compiling
    /// emits a stage-2 landing after it. Only the two call sites that
    /// push a specialized frame set it (a method send and an inlined
    /// `yield`); a nested exit refuses to splice through a frame whose
    /// call site would have nowhere to receive the tagged return.
    ///
    pub(super) landing_sink: bool,
}

impl std::fmt::Debug for JitStackFrame {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("JitStackFrame")
            .field("jit_type", &self.jit_type)
            .field("outer", &self.outer)
            .field("stack_offset", &self.stack_offset)
            .finish()
    }
}

impl std::ops::Deref for JitStackFrame {
    type Target = AsmInfo;
    fn deref(&self) -> &AsmInfo {
        &self.asm_info
    }
}

impl std::ops::DerefMut for JitStackFrame {
    fn deref_mut(&mut self) -> &mut AsmInfo {
        &mut self.asm_info
    }
}

impl Clone for JitStackFrame {
    fn clone(&self) -> Self {
        self.dup()
    }
}

impl JitStackFrame {
    /// Record the pinned locals of the loop `start..=end` (all `None`
    /// drops them).
    pub(super) fn set_loop_pin(
        &mut self,
        start: BasicBlockId,
        end: BasicBlockId,
        slots: crate::codegen::jitgen::gp_alloc::PinSlots,
    ) {
        self.cfg.loop_pins.retain(|(s, _, _)| *s != start);
        if slots.iter().any(Option::is_some) {
            self.cfg.loop_pins.push((start, end, slots));
        }
    }

    /// The locals pinned in the loop *bb* belongs to (all `None` outside a
    /// pinned loop).
    pub(super) fn loop_pin_of(
        &self,
        bb: BasicBlockId,
    ) -> crate::codegen::jitgen::gp_alloc::PinSlots {
        self.cfg
            .loop_pins
            .iter()
            .find(|(s, e, _)| *s <= bb && bb <= *e)
            .map(|(_, _, slots)| *slots)
            .unwrap_or([None; crate::codegen::jitgen::gp_alloc::MAX_PINS])
    }

    ///
    /// Mark this frame as a define_method proc-method body: `return`
    /// targets the frame itself (lambda-style) and `current_method_frame`
    /// must stop here, exactly as for a real method frame.
    ///
    pub(super) fn set_bmethod_home(&mut self) {
        self.is_not_block = true;
    }

    pub(super) fn set_given_symbol(&mut self, symbol: Option<IdentId>) {
        self.given_symbol = symbol;
    }

    pub(super) fn set_entry_regs(&mut self, regs: Vec<(GP, SlotId)>) {
        self.entry_regs = regs;
    }

    pub(super) fn entry_regs(&self) -> Vec<(GP, SlotId)> {
        self.entry_regs.clone()
    }

    pub(super) fn set_same_self(&mut self) {
        self.same_self = true;
    }

    pub(super) fn set_block_self(&mut self) {
        self.block_self = true;
    }

    pub(super) fn new(
        store: &Store,
        jit_type: JitType,
        specialize_level: usize,
        iseq_id: ISeqId,
        outer: Option<usize>,
        self_class: ClassId,
        abstract_state: Option<AbstractFrame>,
    ) -> Self {
        let self_ty = store[self_class].instance_ty();
        let is_not_block = store[store[iseq_id].func_id()].is_not_block();
        let bb_num = store[iseq_id].bb_info.len();
        let mut basic_block_labels = HashMap::with_capacity_and_hasher(bb_num, Default::default());
        let mut labels = Vec::with_capacity(bb_num);
        for i in 0..bb_num {
            let idx = BasicBlockId::new(i);
            basic_block_labels.insert(idx, JitLabel(labels.len()));
            labels.push(None);
        }
        let stack_offset = store[iseq_id].stack_offset() + CONTINUATION_FRAME_SIZE; // size of continuation frame
        // One load in a program that refines nothing. A body of the
        // Ruby-written core resolves its call sites under no refinement,
        // whatever its iseq is stamped with (`Executor::
        // frame_site_refinements`, the interpreter's twin): a class body
        // is seeded from the nearest *user* frame, which for a builtin
        // file loaded by an autoload (`Enumerator::Lazy`, `Pathname`, …)
        // is the scope that first named the class, `using` and all.
        let refinements = if store.refinements().is_active()
            && !store[store[iseq_id].func_id()].meta().is_internal_builtin()
        {
            store.iseq_refinements(iseq_id)
        } else {
            RefinementSetId::EMPTY
        };
        Self {
            asm_info: AsmInfo {
                jit_type,
                frameless: false,
                self_fresh: false,
                self_unfrozen: false,
                watch_branches: false,
                self_is_callers: false,
                entry_ivar_base: false,
                entry_guards: [false; 3],
                specialize_level,
                iseq_id,
                self_class,
                self_ty,
                labels,
                basic_block_labels,
                label_alias: HashMap::default(),
                ir: vec![],
                outline_bridges: vec![],
                inline_bridges: HashMap::default(),
                ivar_heap_accessed: false,
                specialized_methods: vec![],
                loop_jit_spill_bytes: 0,
                specialized_id: SpecializedId(usize::MAX),
                base_stack_offset: 0,
                sourcemap: vec![],
                start_codepos: 0,
                #[cfg(target_arch = "aarch64")]
                pending_side_exits: Vec::new(),
                side_exit_watermark: 0,
                #[cfg(target_arch = "aarch64")]
                touched_side_exits: std::collections::HashSet::default(),
            },
            outer,
            callid: None,
            abstract_state,
            refinements,
            given_symbol: None,
            entry_regs: vec![],
            same_self: false,
            block_self: false,
            is_not_block,
            cfg: FrameCfg::default(),
            spill_home_watermark: 0,
            spill_home_ids: std::collections::HashSet::default(),
            return_context: HashMap::default(),
            exit_chains: HashMap::default(),
            stack_offset,
            base_stack_offset: stack_offset,
            window_bytes: 0,
            // Sentinel — overwritten by [`JitContext::push_frame`].
            specialized_id: SpecializedId(usize::MAX),
            had_deopt: false,
            generic_yield: false,
            call_site_using_fpr: UsingFpr::default(),
            kw_routed: false,
            kw_vetoed: false,
            has_boxed_return: false,
            ret_ivar_base: false,
            ret_unfrozen: true,
            float_return: false,
            spliced_ensures: HashMap::default(),
            pending_splice_landing: None,
            landing_sink: false,
        }
    }

    fn dup(&self) -> Self {
        Self {
            asm_info: self.asm_info.dup(),
            outer: self.outer,
            callid: self.callid,
            abstract_state: self.abstract_state.clone(),
            refinements: self.refinements,
            given_symbol: self.given_symbol,
            entry_regs: self.entry_regs.clone(),
            same_self: self.same_self,
            block_self: self.block_self,
            is_not_block: self.is_not_block,
            cfg: FrameCfg::default(),
            // Analysis walks allocate home ids too; starting from the
            // live mark keeps their ids consistent with what codegen
            // will issue, and the clone's bumps die with it.
            spill_home_watermark: self.spill_home_watermark,
            spill_home_ids: self.spill_home_ids.clone(),
            return_context: HashMap::default(),
            exit_chains: HashMap::default(),
            stack_offset: self.stack_offset,
            base_stack_offset: self.base_stack_offset,
            window_bytes: self.window_bytes,
            // Preserve the source frame's id — the dup is used by
            // [`JitContext::loop_analysis`] which performs read-only
            // walks over a snapshot of the stack and never reaches
            // the codegen resolve pass, so id reuse is safe.
            specialized_id: self.specialized_id,
            had_deopt: self.had_deopt,
            generic_yield: self.generic_yield,
            call_site_using_fpr: self.call_site_using_fpr,
            kw_routed: self.kw_routed,
            kw_vetoed: self.kw_vetoed,
            has_boxed_return: self.has_boxed_return,
            ret_ivar_base: self.ret_ivar_base,
            ret_unfrozen: self.ret_unfrozen,
            float_return: self.float_return,
            spliced_ensures: self.spliced_ensures.clone(),
            pending_splice_landing: self.pending_splice_landing,
            landing_sink: self.landing_sink,
        }
    }

    // accessors

    pub(super) fn iseq_id(&self) -> ISeqId {
        self.iseq_id
    }

    // bridge operations

    pub(super) fn detach_return_context(&mut self) -> HashMap<usize, ReturnState> {
        std::mem::take(&mut self.return_context)
    }

    pub(super) fn detach_exit_chains(&mut self) -> HashMap<usize, Vec<FrameRef>> {
        std::mem::take(&mut self.exit_chains)
    }

    // handling labels

    ///
    /// Create a new *JitLabel*.
    ///
    pub(super) fn label(&mut self) -> JitLabel {
        let id = self.labels.len();
        self.labels.push(None);
        JitLabel(id)
    }

    pub(super) fn get_bb_label(&self, bb: BasicBlockId) -> JitLabel {
        self.basic_block_labels.get(&bb).copied().unwrap()
    }
}

///
/// A conditional branch that consumes the result of the instruction being
/// compiled: the `CondBr` bytecodegen marked optimizable right after a
/// comparison (`Cmp`, `OptEq ..= OptTEq`) or a method call, testing that
/// instruction's `dst` and nothing else.
///
/// The producing instruction's arm in `compile_instruction` installs it
/// (`JitContext::swap_cond_sink`) for the duration of its own lowering.
/// While it is installed, an inline generator answering for that `dst` may
/// leave its result in the condition flags instead of a boolean
/// (`JitContext::wants_cond_flags` / `set_cond_flags`), and an intra-block
/// dispatch declared for that `dst` emits the branch at the end of every
/// arm (`declare_merge` / `end_arm`).
///
#[derive(Clone, Copy, Debug)]
pub(super) struct CondBrSink {
    /// The slot the branch tests — the producer's `dst`.
    pub(super) cond: SlotId,
    /// The position of the `CondBr` itself.
    pub(super) pos: BcIndex,
    pub(super) brkind: BrKind,
    pub(super) dest_bb: BasicBlockId,
    /// `stack_frame_len()` of the producer's frame: a nested (specialized)
    /// compile running underneath it never matches.
    pub(super) depth: usize,
}

///
/// "The condition flags currently hold the truth value of `slot`": left by
/// an inline generator for a [`CondBrSink`] it answered, read by the
/// `CondBr` (or by the dispatch arm's own branch) that follows.
///
#[derive(Clone, Copy, Debug)]
struct PendingFlags {
    slot: SlotId,
    flags: CondFlags,
    depth: usize,
    /// What the branch on these flags proves about another slot.
    narrow: Option<FlagsNarrow>,
    /// The flags are an integer compare's: what each side of the branch
    /// proves about the operands' value ranges.
    int_cmp: Option<CmpOperands>,
}

///
/// A fact the branch reading pending condition flags establishes about a
/// slot other than the condition itself: a predicate whose answer is a
/// function of the receiver's class (`x.is_a?(K)` under a membership
/// guard) tells the branch which classes `x` can still have on each side.
/// `emit_cond_branch` applies it to the taken and fall-through states —
/// state only, no machine code.
///
#[derive(Clone, Copy, Debug)]
pub(crate) struct FlagsNarrow {
    pub(super) slot: SlotId,
    /// The slot's type where the predicate is true / false.
    pub(super) when_true: Guarded,
    pub(super) when_false: Guarded,
}

///
/// Context for JIT compilation.
///
pub(crate) struct JitContext<'a> {
    pub store: &'a Store,
    codegen_mode: bool,
    /// What the unit assumed, for its invalidation and salvage.
    pub(in crate::codegen) deps: UnitDeps,
    /// The frameless-call decisions of this compilation.
    pub(in crate::codegen) frameless: FramelessPolicy,
    /// A conditional branch fused into the instruction that feeds it.
    cond: CondFusion,
    ///
    /// Layer B of the slot liveness tables, per iseq of this compilation
    /// (`slot_analysis::UnitLiveness`): the capture verdicts of the
    /// inline caches as they stand now, applied to the iseq's structural
    /// table. Shared with the analysis clones, which see the same caches.
    ///
    pub(super) unit_liveness:
        std::cell::RefCell<HashMap<ISeqId, std::rc::Rc<slot_analysis::UnitLiveness>>>,
    /// "the object in this slot is proven not frozen on the current path"
    /// (④-b): `SlotId::self_()` after a `StoreIvar` guard, an attr_writer
    /// receiver after its guard. Consumed by the next self-ivar store /
    /// attr_writer on the same object slot to skip the redundant re-check.
    /// Only sound while nothing in between can freeze the object or
    /// redefine the slot, so `compile_instruction` takes the set into
    /// [`Self::instr_unfrozen`] on every instruction and only arms that
    /// compiled a provably-transparent lowering — no Ruby code, no
    /// safepoint (a preemption could let another thread call
    /// `freeze`) — restore it (minus any slot they redefine).
    /// `compile_basic_block` clears it at BB entry (merges and loop heads
    /// make no path promise, and the loop-head safepoint is a preemption
    /// point), and `traceir_to_asmir` clears it when a (possibly nested,
    /// specialized) compile finishes, so callee-frame proofs never leak
    /// into the caller.
    pub(super) unfrozen_slots: Vec<SlotId>,
    /// The proof set taken at the head of the instruction currently being
    /// compiled (see [`Self::unfrozen_slots`]). Read via
    /// `instr_unfrozen_contains`, published back via `restore_unfrozen`.
    pub(super) instr_unfrozen: Vec<SlotId>,

    ///
    /// Set while an intra-block dispatch arm is being emitted
    /// (`compile/pic.rs`), which suppresses callee specialization.
    ///
    /// An arm is emitted after its predecessors are already in the
    /// instruction stream, so it has no way to back out: a
    /// `compile_specialized_func` that answers `CompileError` would abandon
    /// the whole compile, and one that answers `Cease` would leave the arm
    /// with no path to the merge. Specialization is also the wrong shape
    /// here — a dispatch arm exists to keep the chain short, and inlining a
    /// callee body into each of up to four arms is the opposite.
    ///
    in_dispatch_arm: bool,
    ///
    /// Inside a dispatch arm whose receiver class is *not* proven: the arm
    /// covers several classes, all resolving to the arm's target, and the
    /// membership test that admitted them has already been emitted.
    ///
    /// `compile_method_call` reads this to skip its own receiver guard (the
    /// arm's test is the guard) and to restrict itself to class-independent
    /// inline generators, which is the same treatment the class-set guard
    /// gets, for the same reason.
    ///
    in_set_guarded_arm: bool,
    ///
    /// Inside an arm of a `send` name dispatch
    /// (`JitContext::compile_send_name_dispatch`): a dispatch arm that may
    /// still expand its call frameless. A frameless body needs none of what
    /// the arm rules out — it asks for no splice landing and spawns no
    /// branch entry into this frame's CFG, and a body that fails to compile
    /// rolls back to the ordinary call — and it is compiled as any other
    /// (`try_frameless_iseq` leaves the arm for it).
    ///
    frameless_arm: bool,
    ///
    /// How many calls a frameless body has handed back to its caller so
    /// far (`index_dispatch`): a call it would have made, which a frameless
    /// body may not, became a redo of the whole frameless call. The framed
    /// caller of such a body serves the redo with an ordinary call instead
    /// of a deopt (`specialized_iseq`).
    ///
    pub(super) frameless_redo_calls: usize,

    ///
    /// Class version at compile time.
    ///
    class_version: u32,

    ///
    /// Const version at compile time.
    ///
    const_version: u64,
    ///
    /// Stack frame for specialized compilation. (iseq, outer_scope, block_iseq)
    ///
    stack_frame: Vec<JitStackFrame>,

    ///
    /// Counter for handing out fresh [`SpecializedId`]s to frames as
    /// they are pushed. Monotonic across the whole compilation.
    ///
    next_specialized_id: usize,

    ///
    /// Map from each frame's [`SpecializedId`] to its finalised
    /// stack-size pair (`total` = base + spill, `base` = invariant
    /// from frame creation). Populated when [`Self::pop_frame`] hands
    /// the frame back to the caller. Read by
    /// [`Self::resolve_dyn_var_offsets`] before code generation:
    /// `total` resolves DynVar / chain hints and method-JIT
    /// prologues, `total - base` resolves Loop-JIT rsp bumps.
    ///
    specialized_frame_sizes: HashMap<SpecializedId, FrameSizes>,
    ///
    /// The final `UsingFpr` each specialized call site saved (keyed by the
    /// *callee instance*), recorded when the call is emitted. The resolve
    /// pass reads it to place a write-through refresh
    /// (`AsmInst::StoreOuterFprHomeF`) into the owner's save area.
    call_site_fpr_saves: HashMap<SpecializedId, UsingFpr>,
    ///
    /// Outer-frame `Sf` views kept alive by write-through stores
    /// (stage 1'), as `(stack position, slot)`. A specialized call whose
    /// subtree had a deopt-able exit or a generic yield drains its marks
    /// and re-widens them — the same bet-confirmation the kept constants
    /// go through (#1140), for the same reason: a salvage re-entry runs
    /// compiled continuations without a chain conversion.
    kept_outer_views: Vec<(usize, SlotId)>,
    ///
    /// Stage-C loop adoption: set when this context compiled anything
    /// that can rewrite an outer frame's slot *invisibly* — a call that
    /// hands a block out of the unit (`unbox_to_S_for_outgoing_block`), a call
    /// site forwarding an explicit `&blk`, or a capture event. A loop
    /// analysed while this fires must not adopt an outer view: the
    /// compile-time widen hooks do not cover such stores, so the adopted
    /// home could go stale between iterations.
    ///
    outer_claim_barrier: bool,
    ///
    /// Stage-C loop adoption: every `(stack position, slot)` an outer
    /// widen reached during this context's walk
    /// ([`Self::widen_outer_slot`]). A loop analysis excludes these pairs
    /// from adoption — the body contains a store the write-through keep
    /// could not hold onto, so an adopted home would be stale on the next
    /// iteration.
    ///
    widened_outer_log: Vec<(usize, SlotId)>,
    ///
    /// What the analysis walks of this compilation have already compiled
    /// at each specialized call site, shared with every throwaway
    /// context ([`Self::analysis_clone`]) so a walk answers a call site
    /// the previous walks already reached — see [`spec_memo::SpecMemo`].
    ///
    spec_memo: std::rc::Rc<std::cell::RefCell<spec_memo::SpecMemo>>,
    /// The receiver-class set the current call's same-target membership
    /// guard admits — what `recv_class: None` *means* to an inline
    /// generator asked under that guard. Present only while that call's
    /// generators run (`compile_method_call` scopes it around the
    /// dispatch); a generator that can answer uniformly over the whole
    /// set (`kernel_is_a`) folds on it, everyone else keeps ignoring it.
    same_target_classes: Option<Box<[CachedClass]>>,
    /// Set by `inline_class_new` for the frameless compile it is about to
    /// start: the callee's `self` is the object just allocated, so its
    /// frame is marked `AsmInfo::self_fresh`. Taken by the frame's
    /// creation (`compile_specialized_func_uncached`).
    pub(super) pending_fresh_self: bool,
    ///
    /// The frameless call being compiled is made where `self` is proven
    /// unfrozen; taken by the callee's frame (`AsmInfo::self_unfrozen`).
    ///
    pub(super) pending_unfrozen_self: bool,
    ///
    /// Set by a frameless call site whose `self`'s ivar buffer is in the
    /// base register; taken by the callee's compile
    /// (`AsmInfo::entry_ivar_base`).
    ///
    pub(super) pending_entry_ivar_base: bool,
    ///
    /// The same, for the version guards (`AsmInfo::entry_guards`).
    ///
    pub(super) pending_entry_guards: [bool; 3],
    ///
    /// The ivar slots an unset check was emitted for (`IvarUnset`), each
    /// with the frame its `self` comes from (`Self::self_origin`): what a
    /// loop's analysis collects to check once at the loop's entry instead
    /// (`incoming_context`).
    ///
    pub(super) unset_checks: Vec<(usize, IvarId)>,
    ///
    /// The `yield`s an analysis walk ran frameless, each with the depth of
    /// the frame that yields ([`Self::note_frameless_yield`]). The code
    /// generation pass holds here what the last walk of the loop it is
    /// entering found (`analyse_backedge_fixpoint`), for the loop's pins
    /// (`loop_pin_candidate`).
    ///
    pub(super) frameless_yields: Vec<(usize, CallSiteId)>,
    /// Set by `compile_yield_frameless` for the block it is about to
    /// compile: the parameters that arrive in a pool register
    /// (`yield_entry_regs`). Taken by the frame's creation
    /// (`JitStackFrame::entry_regs`).
    pub(super) pending_entry_regs: Vec<(GP, SlotId)>,
    /// Set by `call` for the specialized compile it is about to start:
    /// the call site passes `&:sym`, the Symbol a compile-time constant.
    /// Taken by the frame's creation as its `given_symbol`.
    pub(super) pending_given_symbol: Option<IdentId>,
    /// Also set by `inline_class_new` for that compile: the exit its
    /// callee's side exits hand the call back to. Taken before the
    /// allocation is emitted, with the receiver slot bound to the class
    /// it was identity-guarded to be — the result slot of `new` may be
    /// that very slot, and by the time the body runs it holds the new
    /// object, which a snapshot taken then would hand the interpreter as
    /// the receiver of the re-executed `new`.
    /// Keyed by the twin call site: the body may make frameless calls of
    /// its own, whose exits are their own.
    pub(super) pending_class_new_redo: Option<(CallSiteId, AsmDeopt)>,
    /// Iseqs whose loops do not hoist type guards onto their entries
    /// (`merge.rs`): a hoisted guard of theirs kept missing.
    pub(in crate::codegen) loop_hoist_disabled: std::rc::Rc<std::collections::HashSet<ISeqId>>,
    /// The locals whose float stores from an inlined block are not
    /// deferred in this compilation — see [`NoDeferral`].
    pub(in crate::codegen) no_deferral: std::rc::Rc<NoDeferral>,
    /// The methods this compilation resolved a call to whose bodies are
    /// not compiled yet ([`Self::ready`]). Shared with the walks, which
    /// resolve call sites too.
    pub(in crate::codegen) lazy_callees: std::rc::Rc<std::cell::RefCell<Vec<FuncId>>>,
    /// The deferrals this compilation ended inside the call they were
    /// made under, as the owner's iseq and slot
    /// ([`Self::resolve_dyn_var_offsets`], `store_dynvar`). A `RefCell`
    /// because the resolve pass sees the context by shared reference.
    pub(in crate::codegen) deferral_cuts: std::cell::RefCell<Vec<(ISeqId, SlotId)>>,
    /// The iseq of each frame of the unit, for the resolve pass to name
    /// the owner of a home by.
    specialized_iseqs: HashMap<SpecializedId, ISeqId>,
    /// The deferred homes a `break` boxed on its way out, as `(stack
    /// position, slot, home)`, until the frame at that position resumes
    /// from the call the `break` ran under
    /// ([`Self::confirm_break_boxes`]).
    break_boxes: Vec<(usize, SlotId, crate::codegen::FPReg)>,
}

///
/// The locals a compilation keeps out of stage-1'' deferred boxing.
///
/// A deferral leaves the local's slot stale and its raw-f64 home
/// authoritative, and the frame that owns the local has one chain-exit
/// write-back for the whole call it is suspended at, taken from its
/// state when the call is over. That write-back is right at every exit
/// under the call only while the deferral lasts to the end of the call:
/// then it boxes the home, which every store kept current. A deferral
/// that ends earlier — a block leaves the unit and the home is boxed for
/// it (`proc { }`, `binding`, a block handed to a callee that is not
/// inlined), a join surrenders the claim, a `break` — leaves the owner
/// at "slot current", and an exit taken while the deferral was still on
/// found the slot stale: `t = 1.5; m { |v| s = v.to_s; t += 1.0; pr =
/// proc { } }` read `t` as `nil` once `v.to_s` deoptimized.
///
/// Where a deferral ends is known only once the callee is compiled, so
/// the compilation finds out afterwards (`JitContext::deferral_cuts`)
/// and is run again with the local listed here: its slot is made current
/// when the call begins and every store keeps it current, the stage-1'
/// write-through.
///
#[derive(Debug, Clone, Default)]
pub(in crate::codegen) struct NoDeferral {
    /// No local is deferred: where the per-local list did not settle.
    pub(in crate::codegen) all: bool,
    pub(in crate::codegen) slots: std::collections::HashSet<(ISeqId, SlotId)>,
}

/// Join *other* into *joined*, frame by frame.
fn join_chain(joined: &mut [FrameRef], other: &[FrameRef]) {
    debug_assert_eq!(joined.len(), other.len());
    for (t, e) in joined.iter_mut().zip(other.iter()) {
        // Identity fast path: the frame no path has touched joins with
        // itself — a pointer compare instead of a slot walk.
        if FrameRef::ptr_eq(t, e) {
            continue;
        }
        FrameRef::make_mut(t).join_no_alloc(e);
    }
}

impl NoDeferral {
    pub(in crate::codegen) fn refuses(&self, iseq: ISeqId, slot: SlotId) -> bool {
        self.all || self.slots.contains(&(iseq, slot))
    }
}

///
/// The loop information `JitContext::take_loop_infos` removed.
///
pub(super) struct SavedLoopInfos {
    infos: Vec<(BasicBlockId, (Liveness, Option<AbstractState>))>,
    outer_reads: Option<(BasicBlockId, (bool, Vec<(usize, SlotId)>))>,
}

impl<'a> JitContext<'a> {
    pub(super) fn new(
        store: &'a Store,
        codegen_mode: bool,
        class_version: u32,
        const_version: u64,
        stack_frame: Vec<JitStackFrame>,
    ) -> Self {
        Self {
            store,
            codegen_mode,
            unit_liveness: Default::default(),
            unfrozen_slots: Vec::new(),
            instr_unfrozen: Vec::new(),
            in_dispatch_arm: false,
            in_set_guarded_arm: false,
            frameless_arm: false,
            frameless_redo_calls: 0,
            class_version,
            const_version,
            deps: UnitDeps::default(),
            frameless: FramelessPolicy::default(),
            cond: CondFusion::default(),
            stack_frame,
            next_specialized_id: 0,
            specialized_frame_sizes: HashMap::default(),
            call_site_fpr_saves: HashMap::default(),
            kept_outer_views: vec![],
            same_target_classes: None,
            pending_fresh_self: false,
            pending_unfrozen_self: false,
            pending_entry_ivar_base: false,
            pending_entry_guards: [false; 3],
            unset_checks: vec![],
            frameless_yields: vec![],
            pending_entry_regs: vec![],
            pending_given_symbol: None,
            pending_class_new_redo: None,
            outer_claim_barrier: false,
            widened_outer_log: vec![],
            spec_memo: Default::default(),
            loop_hoist_disabled: Default::default(),
            no_deferral: Default::default(),
            lazy_callees: Default::default(),
            deferral_cuts: Default::default(),
            specialized_iseqs: HashMap::default(),
            break_boxes: vec![],
        }
    }

    ///
    /// The throwaway context for one analysis walk over the loop headed at
    /// *loop_start* (whose `LoopStart` is at *pc*). The walk merges every
    /// inner loop head with the back edge recorded for it by the previous
    /// walks, so those entries come along; the walked loop's own entry
    /// does not — its recorded back edge is joined into the walk's entry
    /// state by `analyse_loop`, and its liveness belongs to the real merge.
    ///
    pub(super) fn loop_analysis(&self, pc: BytecodePtr, loop_start: BasicBlockId) -> Self {
        let mut ctx = self.analysis_clone();
        let frame = ctx.stack_frame.last_mut().unwrap();
        frame.jit_type = JitType::Loop(pc);
        frame.cfg.loop_info = self
            .current_frame()
            .cfg
            .loop_info
            .iter()
            .filter(|(head, _)| **head != loop_start)
            .map(|(head, info)| (*head, info.clone()))
            .collect();
        ctx
    }

    ///
    /// A throwaway copy of this context for an analysis pass: same frames,
    /// `codegen_mode` off, so the `AsmIr` it produces is never emitted.
    ///
    pub(super) fn analysis_clone(&self) -> Self {
        let stack_frame = self.stack_frame.clone();
        Self {
            store: self.store,
            codegen_mode: false,
            unit_liveness: self.unit_liveness.clone(),
            call_site_fpr_saves: HashMap::default(),
            kept_outer_views: vec![],
            outer_claim_barrier: false,
            widened_outer_log: vec![],
            unfrozen_slots: Vec::new(),
            instr_unfrozen: Vec::new(),
            in_dispatch_arm: false,
            in_set_guarded_arm: false,
            frameless_arm: false,
            frameless_redo_calls: 0,
            class_version: self.class_version,
            const_version: self.const_version,
            // Only the code generation pass records what the unit assumed.
            deps: UnitDeps::default(),
            frameless: self.frameless.walk_clone(),
            // Scoped to one instruction; never live across a context clone.
            cond: CondFusion::default(),
            stack_frame,
            // The cloned context emits AsmIr only for analysis (it is
            // never codegen'd), so the id counter / size map can stay
            // empty — the resolve pass never runs against this ir.
            next_specialized_id: 0,
            specialized_frame_sizes: HashMap::default(),
            // Shared, not reset: answering one walk's call sites from
            // what the previous walks compiled is the whole point.
            spec_memo: self.spec_memo.clone(),
            // Scoped per call around the inline-generator dispatch; never
            // live across a context clone.
            same_target_classes: None,
            pending_fresh_self: false,
            pending_unfrozen_self: false,
            pending_entry_ivar_base: false,
            pending_entry_guards: [false; 3],
            unset_checks: vec![],
            frameless_yields: vec![],
            pending_entry_regs: vec![],
            pending_given_symbol: None,
            pending_class_new_redo: None,
            loop_hoist_disabled: self.loop_hoist_disabled.clone(),
            // A walk must place the floats where the code generation
            // pass will. It finds no cuts: only emitted code has them.
            no_deferral: self.no_deferral.clone(),
            lazy_callees: self.lazy_callees.clone(),
            deferral_cuts: Default::default(),
            specialized_iseqs: HashMap::default(),
            break_boxes: vec![],
        }
    }

    pub(super) fn codegen_mode(&self) -> bool {
        self.codegen_mode
    }

    ///
    /// The `yield` at *callid* of the frame being compiled ran its block
    /// frameless. Only an analysis walk keeps the note: it is the loop
    /// being analysed that asks (`Self::frameless_yields`).
    ///
    pub(super) fn note_frameless_yield(&mut self, callid: CallSiteId) {
        if !self.codegen_mode {
            let depth = self.stack_frame.len();
            self.frameless_yields.push((depth, callid));
        }
    }

    ///
    /// How many suspended frames an interpreter-resuming side exit emitted
    /// for the frame currently being compiled must convert before falling
    /// back to the interpreter (`doc/chain_deopt.md` §5 step 4 / §6).
    /// `0` means the exit does not escalate at all.
    ///
    /// The count is the frame's own depth in this compilation, so the walk
    /// converts exactly the unit's frames — depth `d-1` down to the root —
    /// and stops. Everything below the root belongs to other compilations
    /// and needs nothing from us; see the confinement argument below. The
    /// depth is a compile-time constant of the site because a specialized
    /// body is compiled per call site, and it matches the runtime control
    /// frames one-for-one because `do_specialized_call` emits a real
    /// `push_frame` + `call` for each (`trace_contexts` states the same
    /// 1:1).
    ///
    /// This is the "mechanical guarantee" §6 asks for: the flag is consulted
    /// in exactly one place — [`AsmIr::new`], which stamps it onto the IR so
    /// every side-exit constructor (`new_deopt` / `new_recompile_deopt` /
    /// `new_error` / `deopt_from_point`) picks it up — rather than relying on
    /// each emitter to remember.
    ///
    /// Escalation used to be unconditional. `doc/chain_deopt.md` §6 warned
    /// against exactly that ("blanket escalation would make today's cheap
    /// per-frame deopts pay a chain walk ... so gate it per site"), and the
    /// activerecord measurement put the cost at 1.2M conversions per three
    /// iterations, 94.7% of them with nothing at all to replay.
    ///
    /// Both things escalation buys are confined to a single compilation
    /// unit, so a side exit in the unit's root frame needs none of it:
    ///
    /// * §6's return-state narrowing. A narrowed `ReturnState` is applied
    ///   only by `def_rax2acc_return`, which only the specialized-compile
    ///   path reaches; an ordinary send types its result `Guarded::Value`.
    ///   Type information never crosses a unit boundary, so no caller
    ///   outside this unit can be holding a tag this frame's deopt would
    ///   invalidate.
    /// * An unboxed local read across a frame boundary. Only a specialized
    ///   block frame inside the unit can read an outer frame's unboxed
    ///   `Float` (`doc/trace_chain_joins.md` §5), never a caller outside it.
    ///
    /// A frame at depth 0 is the unit's root: everything above it was
    /// entered through a call this compiler did not compile, holding no
    /// narrowed tag and no unboxed local of ours. Frames deeper than that
    /// still escalate — the callers they have to convert are the
    /// specialized frames this same compilation built above them, and
    /// those are exactly the `d` frames this count names.
    ///
    /// The same confinement covers an `Error` exit's unwind. `entry_raise`
    /// unwinds by `leave; ret` with the error signal in rax, through the
    /// frame's return-address slot — so an *unrewritten* slot lands in the
    /// caller's compiled post-call error check, the ordinary JIT error
    /// path a root-frame raise has always taken.
    ///
    /// Basic-op redefinition is unaffected: it evicts through
    /// `Codegen::check_bop_redefine`, a separate entry point, and it does
    /// have to convert frames across unit boundaries — so it walks the
    /// whole chain instead of passing a count.
    ///
    pub(super) fn chain_deopt_frames(&self) -> u32 {
        self.current_frame_pos() as u32
    }

    pub(super) fn in_dispatch_arm(&self) -> bool {
        self.in_dispatch_arm
    }

    /// ④-b: is *slot* in the unfrozen-proof set taken at the head of the
    /// current instruction?
    pub(super) fn instr_unfrozen_contains(&self, slot: SlotId) -> bool {
        self.instr_unfrozen.contains(&slot)
    }

    /// ④-b: the current instruction compiled to a provably-transparent
    /// lowering (no Ruby code, no safepoint) — publish the instruction-head
    /// proof set back, minus the slot the instruction redefined (its value
    /// changed, so any proof about the old value is void).
    ///
    /// Inside a dispatch / class-set-guarded arm the set stays empty: the
    /// arms merge afterwards, and a proof holding on one arm's path says
    /// nothing about its siblings.
    pub(super) fn restore_unfrozen(&mut self, redefined: Option<SlotId>) {
        if self.in_dispatch_arm || self.in_set_guarded_arm {
            self.instr_unfrozen.clear();
            return;
        }
        let mut set = std::mem::take(&mut self.instr_unfrozen);
        if let Some(d) = redefined {
            set.retain(|&s| s != d);
        }
        self.unfrozen_slots = set;
    }

    /// ④-b: record that the current path just guarded (or re-proved) the
    /// frozen bit of the object in *slot*. No-op inside dispatch /
    /// set-guarded arms (see `restore_unfrozen`).
    pub(super) fn prove_unfrozen(&mut self, slot: SlotId) {
        if self.in_dispatch_arm || self.in_set_guarded_arm {
            return;
        }
        if !self.unfrozen_slots.contains(&slot) {
            self.unfrozen_slots.push(slot);
        }
    }

    pub(super) fn in_set_guarded_arm(&self) -> bool {
        self.in_set_guarded_arm
    }

    ///
    /// Run *f* with the dispatch-arm flag set, restoring it afterwards.
    ///
    ///
    /// Run *f* inside a dispatch arm, recording whether the arm's receiver
    /// class is proven (`set_guarded == false`) or merely known to be one of
    /// the arm's set.
    ///
    pub(super) fn with_arm<R>(&mut self, set_guarded: bool, f: impl FnOnce(&mut Self) -> R) -> R {
        let saved = std::mem::replace(&mut self.in_dispatch_arm, true);
        let saved_set = std::mem::replace(&mut self.in_set_guarded_arm, set_guarded);
        let saved_frameless = std::mem::replace(&mut self.frameless_arm, false);
        let r = f(self);
        self.in_dispatch_arm = saved;
        self.in_set_guarded_arm = saved_set;
        self.frameless_arm = saved_frameless;
        r
    }

    ///
    /// Run *f* inside an arm of a `send` name dispatch: a dispatch arm with
    /// a proven receiver whose call may still expand frameless (see
    /// `frameless_arm`).
    ///
    pub(super) fn with_frameless_arm<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let saved = std::mem::replace(&mut self.in_dispatch_arm, true);
        let saved_set = std::mem::replace(&mut self.in_set_guarded_arm, false);
        let saved_frameless = std::mem::replace(&mut self.frameless_arm, true);
        let r = f(self);
        self.in_dispatch_arm = saved;
        self.in_set_guarded_arm = saved_set;
        self.frameless_arm = saved_frameless;
        r
    }

    /// May a call in this arm expand frameless? (See `frameless_arm`.)
    pub(super) fn frameless_allowed_in_arm(&self) -> bool {
        !self.in_dispatch_arm || self.frameless_arm
    }

    ///
    /// Run *f* outside any dispatch arm: the body of a frameless callee
    /// expanded inside a `send` name-dispatch arm is compiled as any other
    /// (see `frameless_arm`).
    ///
    pub(super) fn outside_arm<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let saved = std::mem::replace(&mut self.in_dispatch_arm, false);
        let saved_set = std::mem::replace(&mut self.in_set_guarded_arm, false);
        let saved_frameless = std::mem::replace(&mut self.frameless_arm, false);
        let r = f(self);
        self.in_dispatch_arm = saved;
        self.in_set_guarded_arm = saved_set;
        self.frameless_arm = saved_frameless;
        r
    }

    pub(crate) fn iseq_id(&self) -> ISeqId {
        self.current_frame().iseq_id
    }

    pub(super) fn iseq(&self) -> &ISeqInfo {
        &self.store[self.current_frame().iseq_id]
    }

    ///
    /// Whether the frame being compiled is one of monoruby's Ruby-written
    /// core builtins (`builtins/*.rb`) — see [`Meta::set_internal_builtin`].
    /// The compile-time twin of `Executor::in_internal_builtin`.
    ///
    pub(super) fn in_internal_builtin(&self) -> bool {
        self.store[self.func_id()].meta().is_internal_builtin()
    }

    pub(super) fn func_id(&self) -> FuncId {
        self.iseq().func_id()
    }

    pub(crate) fn self_class(&self) -> ClassId {
        self.current_frame().self_class
    }

    pub(super) fn self_ty(&self) -> Option<ObjTy> {
        self.current_frame().self_ty
    }

    //pub(super) fn is_block(&self) -> bool {
    //    !self.store[self.func_id()].is_not_block()
    //}

    pub(super) fn specialized_methods_len(&self) -> usize {
        self.current_frame().specialized_methods.len()
    }

    pub(super) fn specialized_methods_push(&mut self, info: SpecializeInfo) {
        self.current_frame_mut().specialized_methods.push(info);
    }

    ///
    /// Drop the specialized callees pushed since *len*
    /// ([`Self::specialized_methods_len`]): the part of a rollback that
    /// `ir.restore` cannot do. An abandoned attempt's callee bodies have no
    /// call left in the instruction stream, and a frameless one would stay
    /// parked for an `InlineCall` that is never lowered; the next callee
    /// pushed takes the dropped one's index (`JitType::Specialized::idx`),
    /// which is right, since its code is the only one at that position.
    ///
    pub(super) fn specialized_methods_truncate(&mut self, len: usize) {
        self.current_frame_mut().specialized_methods.truncate(len);
    }

    pub(super) fn push_return_context(&mut self, pos: usize, ret: ReturnState) {
        if let Some(frame) = self.current_frame_mut().return_context.get_mut(&pos) {
            frame.join(&ret);
        } else {
            self.current_frame_mut().return_context.insert(pos, ret);
        }
    }

    pub(super) fn unset_return_context_side_effect_guard(&mut self) {
        let pos = if let Some(pos) = self.caller_pos() {
            pos
        } else {
            return;
        };
        if let Some(frame) = self.current_frame_mut().return_context.get_mut(&pos) {
            frame.unset_side_effect_guard();
        } else {
            self.current_frame_mut()
                .return_context
                .insert(pos, ReturnState::may_side_effect());
        }
    }

    pub(super) fn merge_return_context(&mut self, context: HashMap<usize, ReturnState>) {
        for (pos, res) in context {
            if let Some(frame) = self.current_frame_mut().return_context.get_mut(&pos) {
                frame.join(&res);
            } else {
                self.current_frame_mut().return_context.insert(pos, res);
            }
        }
    }

    ///
    /// A `break` or a `return` out of a block leaves here for the
    /// continuation of the frame at *landing*, with the chain *state*
    /// holds: one more edge of the merge that continuation is
    /// (`JitStackFrame::exit_chains`).
    ///
    /// Unlike a return edge it gets no bridge to the join, which is not
    /// known until the landing frame resumes. It needs none: the exit
    /// boxed every deferred float home of the frames it lands on
    /// (`AbstractState::box_deferred_homes_before_exit`), and a constant
    /// one of those frames keeps unwritten across its call is written
    /// ahead of that call as soon as the frame resumes without the claim
    /// (`held` in `specialized_iseq`) — which it does once this edge or
    /// any other of the join gave it up. So whatever the join says of a
    /// slot is true on this path.
    ///
    pub(super) fn record_exit_edge(&mut self, landing: usize, state: &AbstractState) {
        let chain = state.chain_prefix(landing);
        self.merge_exit_chains(HashMap::from_iter([(landing, chain)]));
    }

    pub(super) fn merge_exit_chains(&mut self, chains: HashMap<usize, Vec<FrameRef>>) {
        for (pos, chain) in chains {
            match self.current_frame_mut().exit_chains.get_mut(&pos) {
                Some(joined) => join_chain(joined, &chain),
                None => {
                    self.current_frame_mut().exit_chains.insert(pos, chain);
                }
            }
        }
    }

    // handling frame

    /// The innermost frame is a frameless specialized callee.
    pub(super) fn in_frameless_frame(&self) -> bool {
        self.stack_frame.last().is_some_and(|frame| frame.frameless)
    }

    pub(super) fn current_frame(&self) -> &JitStackFrame {
        self.stack_frame.last().unwrap()
    }

    pub(super) fn current_frame_mut(&mut self) -> &mut JitStackFrame {
        self.stack_frame.last_mut().unwrap()
    }

    pub(super) fn current_frame_pos(&self) -> usize {
        self.stack_frame.len() - 1
    }

    pub(super) fn push_frame(&mut self, mut frame: JitStackFrame) {
        // Hand out a fresh id; codegen-mode contexts use this to wire
        // every frame into [`Self::specialized_frame_sizes`] when the
        // frame is popped. Loop-analysis contexts never codegen, so
        // they reuse the cloned id from `JitStackFrame::dup`.
        if frame.specialized_id.0 == usize::MAX {
            frame.specialized_id = SpecializedId(self.next_specialized_id);
            self.next_specialized_id += 1;
        }
        // Mirror onto AsmInfo so `expand_spills` can look up the
        // frame's base_stack_offset from `specialized_frame_sizes`
        // by reading the AsmInfo alone.
        frame.asm_info.specialized_id = frame.specialized_id;
        self.stack_frame.push(frame);
    }

    ///
    /// Drop the innermost frame of a compile that is being abandoned
    /// (`traceir_to_asmir` answering `Err`): nothing of it is finalized or
    /// handed back, and the proofs it accumulated must not leak into the
    /// enclosing compile any more than a finished frame's would.
    ///
    pub(super) fn discard_frame(&mut self) {
        self.stack_frame.pop().unwrap();
        self.unfrozen_slots.clear();
        self.instr_unfrozen.clear();
    }

    pub(super) fn pop_frame(&mut self) -> JitStackFrame {
        let mut frame = self.stack_frame.pop().unwrap();
        // A stage-2 landing is owed to the call this frame was compiling
        // (#1185); reaching the pop with one outstanding would mean a
        // nested exit's teardown returns into a call site with nothing to
        // catch its marker.
        debug_assert!(frame.pending_splice_landing.is_none());
        // Grow `stack_offset` by the JIT-owned spill region — every
        // `VirtFPReg(N)` with `N >= PHYS_FPR_POOL` claims 8 bytes
        // at the top of the frame's local area. Walk the
        // freshly-finalised AsmIr to find the max id used; this
        // works regardless of which `AbstractFrame` branch produced
        // the alloc (the per-state allocator counter is local to
        // each branch, but the resulting AsmInst is committed once
        // and we can find the same value by scanning).
        let spill_count = max_virt_fpreg_id(&frame.asm_info)
            .map(|m| (m + 1).saturating_sub(PHYS_FPR_POOL))
            .unwrap_or(0);
        // Each spill slot is 8 bytes; round the spill region up to a
        // 16-byte multiple so that any external `call` (e.g. into
        // Rust runtime helpers that emit movapd) keeps a 16-byte
        // aligned rsp under the SysV x86-64 ABI.
        let spill_bytes = (spill_count * 8 + 15) & !15;
        // The inline callees' window comes first, right below the slot
        // area; the spill region follows it. `base` names where the spill
        // region begins for every spill-addressing lowering (`PhysMap`),
        // so it is the shifted value that is handed on from here.
        let base = frame.base_stack_offset + frame.window_bytes;
        frame.stack_offset += frame.window_bytes + spill_bytes;
        // Record the finalised frame sizes for the resolve pass.
        // After this point, `frame.stack_offset` will not be modified
        // (the `+=`/`-=` adjustments inside `specialized_compile`
        // are always paired around the recursive `traceir_to_asmir`
        // call), so this snapshot is the canonical pair for the id.
        self.specialized_frame_sizes.insert(
            frame.specialized_id,
            FrameSizes {
                total: frame.stack_offset,
                base,
            },
        );
        self.specialized_iseqs
            .insert(frame.specialized_id, frame.iseq_id());
        // Stamp the JIT-owned spill bytes onto the AsmInfo so that
        // `side_exit_with_label` can emit the matching `addq rsp, _`
        // without re-walking the AsmIr. Method / specialized frames
        // restore rsp implicitly via `leave; ret`, so we leave it
        // at `0` for them.
        if matches!(frame.asm_info.jit_type, JitType::Loop(_)) {
            frame.asm_info.loop_jit_spill_bytes = frame.stack_offset - frame.base_stack_offset;
        }
        // Mirror the (window-shifted) spill base onto the AsmInfo so that
        // codegen-side spill-aware lowerings can compute spill slot
        // offsets directly.
        frame.asm_info.base_stack_offset = base;
        frame
    }

    ///
    /// Reserve room in the current frame for the virtual frame of the
    /// inline callee *callee*, just compiled and popped: its whole frame,
    /// `total` bytes — the local area below its (virtual) frame pointer,
    /// `total - PROLOGUE_OVERHEAD` bytes, exactly what its own prologue
    /// would have reserved, plus the four control words above it (saved
    /// frame pointer, return address, caller pc, pad). The window is placed
    /// where the interpreter would have built the callee's frame
    /// (`Self::inline_window_delta`), so the spill region has to move down
    /// by the whole frame. A frameless body never writes the control
    /// words, but a *materializing* exit (`LSideExitKind::Materialize`)
    /// does, turning the window into a real frame in place, and nothing of
    /// this frame may sit under them.
    ///
    pub(super) fn note_inline_window(&mut self, callee: SpecializedId) {
        let total = self.frame_sizes_or_panic(callee).total;
        debug_assert_eq!(total % 16, 0);
        let frame = self.current_frame_mut();
        frame.window_bytes = frame.window_bytes.max(total);
    }

    ///
    /// How far below this frame's native frame pointer an inline callee's
    /// virtual frame pointer sits (`AsmInst::InlineCall::delta`).
    ///
    /// The window is exactly where the interpreter would build the
    /// callee's frame: the VM's local area of this frame ends at
    /// `rbp - (base - PROLOGUE_OVERHEAD)` (the depth `init_method` reserves),
    /// a call reserves the 16-byte continuation frame under it, and the
    /// `call` and the callee prologue push the return address and the
    /// saved frame pointer below that — so the callee's frame pointer lands
    /// `base` bytes under this frame's. `pop_frame` moves this frame's spill
    /// region down by the window, so the callee's bottom word sits right
    /// above this frame's first spill slot. `base` is a multiple of 16, so
    /// the window frame pointer keeps the alignment of a real one — which a
    /// materialized callee needs when it returns through `leave; ret` into
    /// the interpreted caller.
    ///
    pub(super) fn inline_window_delta(&self) -> i32 {
        let base = self.current_frame().base_stack_offset;
        debug_assert_eq!(base % 16, 0);
        base as i32
    }

    pub(super) fn current_frame_id(&self) -> SpecializedId {
        self.current_frame().specialized_id
    }

    ///
    /// Compile specialized method / block.
    ///
    pub(super) fn specialized_compile(
        &mut self,
        state: &mut AbstractState,
        callid: CallSiteId,
        frame: JitStackFrame,
    ) -> JitResult<JitStackFrame> {
        // Stage-B home-aliased reads: the callee can store through the
        // frame chain, so no alias survives a specialized call either.
        state.clear_dynvar_aliases();
        // The call site's FP save set, frozen *here*: the callee's static
        // frame-chain offsets (`extra`) are laid out over `stack_offset`,
        // so the call emission after this compile must save exactly this
        // set — not the set the caller's state holds *then*. The callee
        // can widen the caller's slots while it compiles (a `StoreDynVar`
        // through the chain drops an `Sf`/`F` view to `S`), which would
        // shrink a freshly derived set and shift every offset the callee
        // already baked in. It rides back to the call site on the compiled
        // frame (`call_site_using_fpr`).
        let using_fpr = state.using_fpr_offset();
        let stack_offset = using_fpr.offset();
        // The live chain's invariants are maintained lexically (see
        // `unset_lexical_no_capture_guard`), so the entry chain is simply
        // this path's live frames.
        let entry_chain = state.frames_cloned();
        // For the no-return-path fallback below: the entry chain again,
        // and where the widen log stood when the callee's compile began.
        let fallback_chain = entry_chain.clone();
        let widen_mark = self.widened_outer_log.len();
        let caller = self.current_frame_mut();
        caller.stack_offset += stack_offset;
        caller.callid = Some(callid);
        let scope = std::mem::take(&mut **state);
        assert!(std::mem::replace(&mut caller.abstract_state, Some(scope)).is_none());
        // A landing is taken by the call site right after each specialized
        // call, so none is outstanding when the next one begins.
        debug_assert!(caller.pending_splice_landing.is_none());

        let mut frame = match self.traceir_to_asmir(frame, Some(entry_chain)) {
            Ok(frame) => frame,
            Err(e) => {
                // The callee's frame is already gone (`traceir_to_asmir`
                // discards it on the way out); put this frame back the way
                // the call found it, so a caller that catches the error
                // resumes compiling from an intact context (#1666). What
                // the aborted compile logged for the outer frames
                // (widenings, kept views, capture events) stays: every
                // entry only ever makes a later consumer more conservative.
                let caller = self.current_frame_mut();
                let scope = caller.abstract_state.take().unwrap();
                caller.callid = None;
                caller.stack_offset -= stack_offset;
                // A landing the aborted subtree requested has no exit to
                // serve.
                caller.pending_splice_landing = None;
                **state = scope;
                return Err(e);
            }
        };
        frame.call_site_using_fpr = using_fpr;

        // Every plain `Ret` in the callee branched to a return segment;
        // build them (and the join of the return-path chains) now, while
        // the call-site stack bump is still applied. The `break`s and
        // non-local `return`s under the call that land in this frame
        // arrive at the same continuation, and join with them.
        let landing = self.current_frame_pos();
        let exits = frame.exit_chains.remove(&landing);
        let resume = self.build_return_segments(&mut frame, exits);
        let current = self.current_frame_mut();
        let innermost = current.abstract_state.take().unwrap();
        current.callid = None;
        current.stack_offset -= stack_offset;
        if let Some(mut chain) = resume {
            // Resume from the join of the paths that come back here: the
            // callee's compiled return paths and the exits that land in
            // this frame — with one asymmetry the first attempt's
            // bisection taught us.
            // The *resuming* frame's own bookkeeping beyond slot modes
            // (pc, liveness, hints) belongs to its own compile timeline:
            // replacing the whole frame with the callee's view of it broke
            // real code, so that level keeps the parked frame and adopts
            // only the slot claims the join validated — today the kept-`C`
            // constants (every resuming path either still holds the claim
            // or emitted its surrender write on its return segment, so a
            // kept `C` is true and a demoted slot is current). The outer
            // levels take the joined chains whole: their own-timeline
            // bookkeeping is not consumed here — each becomes "the
            // resuming level" only at its own caller's resume, where this
            // same rule applies.
            let joined_caller = chain.last().unwrap().clone();
            *chain.last_mut().unwrap() = FrameRef::new(innermost);
            state.set_frames(chain);
            state.overlay_kept_constants_innermost(joined_caller.slot_state());
        } else {
            // No compiled path comes back, by a return or by an exit
            // landing here: the caller's continuation is unreachable on
            // compiled paths. Resume from this path's own
            // entry chain, re-widened by everything the callee's compile
            // widened (the log delta — position-addressed, and positions
            // below the caller's are stable across the call). Any claim
            // the placeholder still carries is vacuous — no execution
            // arrives here — and every later merge's claims are
            // established by its *reachable* entries' bridges.
            //
            // The claims are vacuous, but this frame's chain exit for
            // the call is built from this state, and an exit taken under
            // the call does run it. A float local the frame entered the
            // call with deferred to a spill home is therefore kept
            // deferred: the callee's stores wrote the home only (and
            // widened the parked copy, as a store does), so a write-back
            // that took the slot for current left it stale. `t = 1.0;
            // m { |v| s = k.to_s; t += v; return t }` read `t` as `nil`
            // once `k.to_s` deoptimized. Where the deferral did end
            // under the call, the unit is compiled again without it
            // (`NoDeferral`), as on any other path.
            let mut chain = fallback_chain;
            let entry = std::mem::replace(chain.last_mut().unwrap(), FrameRef::new(innermost));
            state.set_frames(chain);
            for (pos, slot) in self.widened_outer_log[widen_mark..].to_vec() {
                state.invalidate_at(pos, slot);
            }
            state.keep_deferred_homes_innermost(entry.slot_state());
        }
        // Sync every frame's file with its home ledger: ids issued while
        // the frame was suspended stay reserved even when the claim they
        // carried was dropped at a join — the callee code that
        // established such a home still writes it at runtime, so a
        // transient re-issued into it would be clobbered across the next
        // call (spill-resident values are not saved at call boundaries).
        for pos in 0..self.stack_frame.len() {
            state.grow_frame_fpr_to(pos, self.stack_frame[pos].spill_home_watermark);
        }
        self.confirm_break_boxes(state);
        Ok(frame)
    }

    pub(crate) fn current_method_given_block(&self) -> Option<JitBlockInfo> {
        self.resolve_given_block().flatten()
    }

    ///
    /// The Symbol the current method was handed as its block, when the
    /// method is compiled for a call site that passes `&:sym` (see
    /// `JitStackFrame::given_symbol`).
    ///
    pub(crate) fn current_method_given_symbol(&self) -> Option<IdentId> {
        let offset = self.current_method_frame()?.1;
        let method_pos = self.stack_frame.len().checked_sub(1 + offset)?;
        self.stack_frame[method_pos].given_symbol
    }

    ///
    /// Resolve the block effectively given to the current method,
    /// following block-forwarding caller call sites.
    ///
    /// The immediate method caller's call site may not pass a literal
    /// block yet still provably determine one: a `(...)` forwarding call
    /// (`def f(...) = g(...)` — e.g. `Class#new` driving
    /// `__builtin_initialize__`) passes its own method's incoming block
    /// onward, so the effective block is whatever *that* method was
    /// given, one specialization level up. Walking the chain lets a
    /// `yield` inside e.g. `Array#initialize` specialize against the
    /// literal block written at the user's `Array.new { .. }` site, and
    /// lets `block_given?` / the block-param proxy constant-fold when no
    /// block exists anywhere up the chain.
    ///
    /// The returned `JitBlockInfo::outer` is the specialization-stack
    /// distance from the current frame to the frame that owns the block
    /// literal — the same distance `setup_yield_frame` hops on the
    /// runtime CFP chain (specialized calls push real frames, so the two
    /// stacks coincide), and the lexical-home distance for `break` /
    /// non-local `return` bookkeeping.
    ///
    /// - `Some(Some(info))`: a literal block, `info.outer` frames up.
    /// - `Some(None)`: provably no block.
    /// - `None`: statically unknown (unspecialized root frame, or an
    ///   explicit `&blk` argument somewhere in the chain).
    ///
    pub(crate) fn resolve_given_block(&self) -> Option<Option<JitBlockInfo>> {
        // The frame whose incoming block `yield` / `block_given?` / the
        // block-param proxy refer to: the current *method* frame.
        let offset = self.current_method_frame()?.1;
        let method_pos = self.stack_frame.len().checked_sub(1 + offset)?;
        Some(
            self.resolve_given_block_at(method_pos)?
                .map(|(block_fid, owner)| {
                    let self_class = self.stack_frame[owner].self_class;
                    let outer = self.stack_frame.len() - 1 - owner;
                    JitBlockInfo::new(block_fid, self_class, outer)
                }),
        )
    }

    ///
    /// [`Self::resolve_given_block`] for the method frame at *method_pos*
    /// of the specialization stack: the block literal and the position
    /// of the frame that owns it.
    ///
    fn resolve_given_block_at(&self, mut method_pos: usize) -> Option<Option<(FuncId, usize)>> {
        loop {
            let caller = method_pos.checked_sub(1)?;
            let callid = self.stack_frame[caller].callid?;
            let callsite = &self.store[callid];
            if let Some(block_fid) = callsite.block_fid {
                return Some(Some((block_fid, caller)));
            }
            if callsite.block_arg.is_none() {
                return Some(None);
            }
            // A dynamic block argument. Only the `(...)` forwarding
            // shape, and the method's own `&b` handed on untouched
            // (`passes_own_block`), provably pass the enclosing method's
            // own block onward; any other `&blk` stays unknown.
            if !callsite.forwarding && !self.passes_own_block(caller, callid) {
                return None;
            }
            // The forwarded block belongs to the method lexically
            // enclosing the forwarding call site: hop the caller
            // frame's outer links up to its method frame and resolve
            // that method's own block.
            let mut pos = caller;
            while let Some(o) = self.stack_frame[pos].outer {
                pos = pos.checked_sub(o)?;
            }
            method_pos = pos;
        }
    }

    ///
    /// The frames (positions of the specialization stack, innermost
    /// first) that are home to a block which runs out of the unit when
    /// the block given to the current method does.
    ///
    /// That block's own home is the first. If it is a literal whose body
    /// reaches the block of *its* method (a `yield`, a `super`, an `&b`
    /// forward: `Store::block_reaches_given_block`), that one runs out of
    /// the unit with it, and so on up: `Enumerable#min`'s block is run
    /// by `__gather_each`'s `each do |*ys| yield ys end` wherever that
    /// block is run.
    ///
    /// Empty when the block's home lies outside the unit.
    ///
    pub(crate) fn outgoing_block_homes(&self) -> Vec<usize> {
        let mut homes = vec![];
        let Some((_, offset)) = self.current_method_frame() else {
            return homes;
        };
        let Some(mut method_pos) = self.stack_frame.len().checked_sub(1 + offset) else {
            return homes;
        };
        while let Some(Some((block_fid, owner))) = self.resolve_given_block_at(method_pos) {
            homes.push(owner);
            if !self.store.block_reaches_given_block(block_fid) {
                break;
            }
            // The method the literal is written in.
            let mut pos = owner;
            while let Some(o) = self.stack_frame[pos].outer {
                match pos.checked_sub(o) {
                    Some(p) => pos = p,
                    None => return homes,
                }
            }
            if !self.stack_frame[pos].is_not_block {
                break;
            }
            method_pos = pos;
        }
        homes
    }

    ///
    /// Does the call site *callid*, written in the frame at *pos* of the
    /// specialization stack, pass on the block that frame's method was
    /// given: `recv.m(&b)` with `b` the method's own `&b` parameter (or
    /// an anonymous `&`), which nothing in the method assigns?
    ///
    /// Such a site is to the block what a `(...)` site is: the callee
    /// runs the block of the method's caller.
    ///
    pub(crate) fn passes_own_block(&self, pos: usize, callid: CallSiteId) -> bool {
        let callsite = &self.store[callid];
        let Some(block_arg) = callsite.block_arg else {
            return false;
        };
        let frame = &self.stack_frame[pos];
        if frame.outer.is_some() || !frame.is_not_block {
            return false;
        }
        let iseq_id = frame.iseq_id;
        let iseq = &self.store[iseq_id];
        // `TraceIr::from_pc` does not read a handler's instructions, and
        // `block_param_assigned` answers "assigned" for such a body.
        if iseq.outer.is_some() || iseq.has_exception_handler() {
            return false;
        }
        // bytecodegen lays the proxy out right before the call.
        let bc_pos = callsite.bc_pos;
        if bc_pos == BcIndex::from(0usize) || iseq.bb_info.is_bb_head(bc_pos).is_some() {
            return false;
        }
        let prev = bc_pos + (-1i64);
        match TraceIr::from_pc(iseq.get_pc(prev), self.store) {
            TraceIr::BlockArgProxy(ret, 0, slot) if ret == block_arg => {
                slot.0 == 0
                    || (iseq.block_param_slot() == Some(slot)
                        && !super::compile::block_param_assigned(self.store, iseq_id))
            }
            _ => false,
        }
    }

    ///
    /// `Some(given?)` when [`Self::resolve_given_block`] statically
    /// determines whether a block was given; `None` when unknown.
    ///
    pub(crate) fn resolve_block_given(&self) -> Option<bool> {
        self.resolve_given_block().map(|b| b.is_some())
    }

    pub(crate) fn method_caller_callsite(&self) -> Option<CallSiteId> {
        let caller = self.method_caller_pos()?;
        self.stack_frame[caller].callid
    }

    pub(super) fn set_ivar_heap_accessed(&mut self) {
        self.current_frame_mut().ivar_heap_accessed = true;
    }

    /// The depth of the specialization stack.
    pub(super) fn stack_frame_len(&self) -> usize {
        self.stack_frame.len()
    }

    /// How many frameless frames sit on top of the specialization stack,
    /// up to the innermost framed one.
    pub(super) fn frameless_chain_len(&self) -> usize {
        self.stack_frame
            .iter()
            .rev()
            .take_while(|f| f.asm_info.frameless)
            .count()
    }

    /// Where the home of the block a `yield` of the current frame runs is,
    /// at run time, for a frameless `yield` (`compile/frameless_call.rs`):
    /// *outer* is the block's `JitBlockInfo::outer`, the specialization
    /// stack distance from the current frame to its home.
    ///
    /// Every frame above the innermost framed one is frameless (a
    /// frameless body pushes no frame), so a home below that frame is
    /// reached through the control-frame chain, that many hops up from the
    /// current control frame (which is the innermost framed frame's), and
    /// any other home sits in the native frame being emitted, at the sum
    /// of the window displacements between the current frame and it.
    pub(super) fn yield_home(&self, outer: usize) -> super::compile::YieldHome {
        let top = self.stack_frame.len() - 1;
        let home = top - outer;
        let framed = top - self.frameless_chain_len();
        if home < framed {
            super::compile::YieldHome::Cfp(framed - home)
        } else {
            let up: usize = self.stack_frame[home..top]
                .iter()
                .map(|f| f.base_stack_offset)
                .sum();
            super::compile::YieldHome::Window(up as i32)
        }
    }

    /// Whether `iseq_id` is already one of the frames of this compilation
    /// unit, i.e. specializing a call to it now would inline a method into
    /// itself. A call without a block to a method already in the unit is
    /// called, never specialized again: inlining one level of a recursion
    /// buys nothing. (A block-carrying call is gated on the call site
    /// instead, see `callsite_on_specialization_stack`.)
    pub(super) fn iseq_on_specialization_stack(&self, iseq_id: ISeqId) -> bool {
        self.stack_frame.iter().any(|f| f.iseq_id == iseq_id)
    }

    /// Whether a frame on the specialization stack is itself in the middle
    /// of specializing the callee of *callid*: reaching the same call site
    /// again below it means the specialization is recursing through that
    /// site. The site, not the callee: `[1].each { [2].each { .. } }`
    /// nests the same method under itself through two different sites and
    /// terminates, while any chain of specializations without end repeats
    /// a site, the program having finitely many. This is the backstop for
    /// block-carrying calls, which are allowed to specialize a method that
    /// is already a frame of the unit (a tree walk's
    /// `children.each { |c| c.traverse { |e| yield e } }` stops at the
    /// second `traverse`, whose site is the one it is being compiled at).
    pub(super) fn callsite_on_specialization_stack(&self, callid: CallSiteId) -> bool {
        self.stack_frame.iter().any(|f| f.callid == Some(callid))
    }

    pub(super) fn caller_pos(&self) -> Option<usize> {
        self.stack_frame.len().checked_sub(2)
    }

    pub(super) fn method_caller_pos(&self) -> Option<usize> {
        let offset = self.current_method_frame()?.1 + 1;
        let len = self.stack_frame.len();
        len.checked_sub(1)?.checked_sub(offset)
    }

    pub(super) fn iter_caller_pos(&self) -> Option<usize> {
        // `break` exits the method the current block was *passed to* (the
        // "iter method"); the iter caller is that method's caller, which is
        // exactly the block's immediate lexical-outer frame. Derive it from
        // the frame's `outer` link (the stack-frame distance to the lexical
        // parent) instead of assuming a single intervening frame.
        //
        // For a block yielded directly by the method it was passed to
        // (e.g. `Array#each { break }`) the parent sits at `len - 3`, which
        // the old hard-coded `len - 3` happened to match. But blocks reached
        // through nested iterator frames (e.g. `Enumerable#find` ->
        // `__gather_each` -> `Array#each` -> block) have their lexical parent
        // much deeper, so `len - 3` pointed at an unrelated intermediate
        // frame — corrupting both the specialized break rbp offset and the
        // break return context, which dropped the break value (returned
        // `nil`).
        let len = self.stack_frame.len();
        let outer = self.current_frame().outer?;
        len.checked_sub(1)?.checked_sub(outer)
    }

    pub(super) fn outer_pos(&self, outer: usize) -> Option<usize> {
        let mut i = self.stack_frame.len() - 1;
        for _ in 0..outer {
            i -= self.stack_frame[i].outer?;
        }
        Some(i)
    }

    ///
    /// Record that a `StoreDynVar` has written an unknown value into
    /// *slot* of the frame *outer* levels out, so nothing downstream keeps
    /// believing a mode this store just invalidated.
    ///
    /// A frame's locals cross a call boundary with their `Guarded` intact
    /// (`unbox_to_S_for_outgoing_block`), which is only sound if a callee that
    /// writes one of them says so: an `S(Guarded::Float)` a callee stores
    /// a String into would otherwise still be read as a Float once the
    /// call returns.
    ///
    /// Conservative on purpose: the slot drops to `S(Guarded::Value)`
    /// rather than taking the stored value's own mode.
    ///
    /// This is the context half. The live chain in `AbstractState` is the
    /// one this compile reasons about and has its own
    /// [`AbstractState::widen_outer_slot`]; both are written, because the
    /// frame that owns the slot reads the context copy back when the
    /// nested compile it is waiting on returns.
    ///
    /// Record that a `yield` in the current frame was not inlined.
    pub(super) fn set_generic_yield(&mut self) {
        self.current_frame_mut().generic_yield = true;
    }

    ///
    /// Stage-C loop adoption: everything an adoption decision needs to
    /// know about the loop body it just analysed — see the field docs.
    ///
    pub(super) fn set_outer_claim_barrier(&mut self) {
        self.outer_claim_barrier = true;
    }

    ///
    /// Stage-C loop adoption: the id chain + live bump for addressing the
    /// frame at stack position *pos* from the current frame — the
    /// pos-addressed sibling of [`Self::outer_specialized_ids`], for the
    /// loop-entry init whose owner is reachable through a *block's*
    /// lexical chain but not the (method) frame the loop head sits in.
    ///
    pub(super) fn specialized_ids_at_pos(&self, pos: usize) -> (Vec<SpecializedId>, usize) {
        let end = self.stack_frame.len() - 1;
        let mut ids = vec![];
        let mut extra = 0;
        // Each link of the chain is the distance from a frame's frame
        // pointer to its callee's. A framed callee sits below the whole
        // native frame of its caller (`total`, resolved after the caller
        // pops, plus the call site's bump); a frameless one runs in a
        // window at its caller's `base_stack_offset`
        // (`inline_window_delta`), a constant already known.
        for (i, f) in self.stack_frame[pos..end].iter().enumerate() {
            if self.stack_frame[pos + i + 1].asm_info.frameless {
                extra += f.base_stack_offset;
            } else {
                ids.push(f.specialized_id);
                extra += f.stack_offset - f.base_stack_offset;
            }
        }
        (ids, extra)
    }

    ///
    /// Stage-C loop adoption: the [`OuterFprHome`] hint for the frame at
    /// stack position *pos* — the pos-addressed sibling of
    /// [`Self::outer_fpr_home_hint`].
    ///
    pub(super) fn outer_fpr_home_hint_at_pos(
        &self,
        pos: usize,
        fpr: crate::codegen::FPReg,
    ) -> Option<OuterFprHome> {
        let owner = self.stack_frame[pos].specialized_id;
        let callee = self.stack_frame.get(pos + 1)?.specialized_id;
        let (ids, extra) = self.specialized_ids_at_pos(pos);
        Some(OuterFprHome::Hint {
            ids,
            extra,
            owner,
            callee,
            fpr,
            windowed: self.windowed_owner(pos),
        })
    }

    ///
    /// `OuterFprHome::Hint::windowed` for the frame at stack position
    /// *pos*: `None` when it is framed.
    ///
    fn windowed_owner(&self, pos: usize) -> Option<super::asmir::WindowedOwner> {
        let mut p = pos;
        let mut windows = vec![];
        let mut deltas = 0;
        while self.stack_frame[p].asm_info.frameless {
            windows.push(self.stack_frame[p].specialized_id);
            deltas += self.stack_frame[p - 1].base_stack_offset;
            p -= 1;
        }
        if windows.is_empty() {
            return None;
        }
        Some(super::asmir::WindowedOwner {
            framed: self.stack_frame[p].specialized_id,
            windows,
            deltas,
        })
    }

    ///
    /// Stage-C loop adoption, the analysis-side export: after one
    /// `analyse_loop` walk on this throwaway clone, report what
    /// disqualifies adoption — `poisoned` when the body raised the claim
    /// barrier or lowered a generic yield (adopt nothing), plus every
    /// `(stack position, slot)` an outer widen reached (a store the
    /// write-through could not keep — an adopted home would be stale on
    /// the next iteration). The float-read *marks* themselves now travel
    /// on the states (`AbstractState::mark_outer_float_read`) and are
    /// read off the back edge at the merge.
    ///
    pub(super) fn export_loop_adoption_vetoes(
        &self,
        base: &JitContext,
    ) -> (bool, Vec<(usize, SlotId)>) {
        let gy = |c: &JitContext| c.stack_frame.last().is_some_and(|f| f.generic_yield);
        let poisoned = self.outer_claim_barrier || (gy(self) && !gy(base));
        (poisoned, self.widened_outer_log.clone())
    }

    pub(super) fn record_loop_adoption_vetoes(
        &mut self,
        entry_bb: BasicBlockId,
        vetoes: (bool, Vec<(usize, SlotId)>),
    ) {
        self.current_frame_mut()
            .cfg
            .loop_outer_reads
            .insert(entry_bb, vetoes);
    }

    ///
    /// Issue a persistent spill-home id for the frame at stack position
    /// *pos*, from its frame-global ledger (see
    /// [`JitStackFrame::spill_home_watermark`]). *live_len* is the
    /// allocating path's current view of that frame's file length —
    /// taking the max keeps the id clear of every transient the path
    /// has live; the caller then binds the id on the live chain (which
    /// grows the file past it).
    ///
    pub(super) fn alloc_spill_home_at(
        &mut self,
        pos: usize,
        live_len: usize,
    ) -> crate::codegen::FPReg {
        let frame = &mut self.stack_frame[pos];
        let id = frame.spill_home_watermark.max(live_len);
        frame.spill_home_watermark = id + 1;
        frame.spill_home_ids.insert(id);
        crate::codegen::FPReg(id)
    }

    ///
    /// Whether the spill home *fpr* of the frame *outer* levels out was
    /// issued while that frame has been waiting on its current call,
    /// rather than held by it when the call began.
    ///
    /// The frame's parked view is the state it entered the call with (a
    /// nested compile widens its slots, never grows its file), and
    /// [`Self::alloc_spill_home_at`] issues ids past every live view of
    /// the file, so an id beyond the parked file is a new one.
    ///
    pub(super) fn outer_home_issued_under_call(
        &self,
        outer: usize,
        fpr: crate::codegen::FPReg,
    ) -> bool {
        self.outer_pos(outer)
            .and_then(|pos| self.stack_frame[pos].abstract_state.as_ref())
            .is_none_or(|parked| fpr.0 >= parked.fpr_len())
    }

    ///
    /// Whether a float store into *slot* of the frame *outer* levels out
    /// keeps the boxed slot current, because this compilation found the
    /// local's deferral ending under the owner's call ([`NoDeferral`]).
    ///
    pub(super) fn outer_deferral_refused(&self, outer: usize, slot: SlotId) -> bool {
        self.outer_pos(outer).is_none_or(|pos| {
            self.no_deferral
                .refuses(self.stack_frame[pos].iseq_id(), slot)
        })
    }

    ///
    /// A `break` boxed the deferred home *fpr* of *slot* in the frame at
    /// *pos* and left the claim standing.
    ///
    pub(super) fn note_break_box(&mut self, pos: usize, slot: SlotId, fpr: crate::codegen::FPReg) {
        if self.codegen_mode() {
            self.break_boxes.push((pos, slot, fpr));
        }
    }

    ///
    /// The current frame resumes from a specialized call, in *state*:
    /// answer for the `break`s under that call that boxed one of its
    /// deferred homes.
    ///
    /// Such a `break` leaves the deferral on, which is right when the
    /// frame resumes still deferred to that home: the home was current
    /// all through the call, the `break`'s path included, and the
    /// frame's chain exit boxes it. A frame that resumes any other way —
    /// no path but the `break` comes back (`loop { t += 1.5; break if
    /// done }`), or the paths that do never deferred — resumes at "slot
    /// current", and an exit taken between a deferred store and the
    /// `break` found the slot stale. That is a deferral ending under the
    /// call ([`NoDeferral`]).
    ///
    fn confirm_break_boxes(&mut self, state: &AbstractState) {
        let pos = self.current_frame_pos();
        let iseq = self.iseq_id();
        let mut cuts = vec![];
        self.break_boxes.retain(|&(p, slot, fpr)| {
            if p == pos && !matches!(state.mode(slot), LinkMode::F(f) if f == fpr) {
                cuts.push((iseq, slot));
            }
            // What is left belongs to the frames still suspended.
            p < pos
        });
        self.deferral_cuts.borrow_mut().extend(cuts);
    }

    ///
    /// The deferral of *slot* of the frame *outer* levels out ends here,
    /// under the owner's call, with no box for the resolve pass to find.
    ///
    pub(super) fn note_deferral_cut(&self, outer: usize, slot: SlotId) {
        if self.codegen_mode()
            && let Some(pos) = self.outer_pos(outer)
        {
            self.deferral_cuts
                .borrow_mut()
                .push((self.stack_frame[pos].iseq_id(), slot));
        }
    }

    ///
    /// The home ids the ledger issued in the frame at *pos* (see
    /// [`JitStackFrame::spill_home_ids`]).
    ///
    pub(super) fn spill_home_ids_at(&self, pos: usize) -> std::collections::HashSet<usize> {
        self.stack_frame[pos].spill_home_ids.clone()
    }

    ///
    /// Stage-C loop adoption, the decision itself (called from the
    /// loop-entry merge, codegen pass only): for every outer-frame slot
    /// the loop's subtree read as a raw f64 — read straight off the back
    /// edge's state marks, minus the analysis's vetoes — and that is
    /// still a plain `S`, reserve a spill-resident raw-f64 home in the
    /// owner's file and bind the slot `Sf(Float)` *on the live loop-entry
    /// state*. The entry edges establish the home (chain load, Float
    /// guard, unbox, store); the claim's scope is handled by the joins
    /// themselves — a path that bypassed the head meets it back to `S`.
    /// The id comes from the owner's frame-global ledger
    /// ([`JitStackFrame::spill_home_watermark`]), which keeps it clear
    /// of the owner's own allocations for the life of the frame.
    ///
    pub(super) fn adopt_outer_loop_views(
        &mut self,
        entry_bb: BasicBlockId,
        target: &mut AbstractState,
        entries: &[BranchEntry],
        backedge: &AbstractState,
        incoming: &AbstractState,
    ) -> Vec<(Vec<SpecializedId>, usize, SlotId, OuterFprHome)> {
        let mut inits = vec![];
        if !self.codegen_mode() {
            return inits;
        }
        let Some((poisoned, widened)) = self
            .current_frame_mut()
            .cfg
            .loop_outer_reads
            .remove(&entry_bb)
        else {
            return inits;
        };
        if poisoned {
            return inits;
        }
        // The loop-scoped subtree reads: marked on the back edge's outer
        // frames but not yet at the loop entry.
        let depth = backedge.depth();
        for pos in 0..depth.saturating_sub(1) {
            for slot in backedge[pos].subtree_float_read_slots() {
                if incoming.depth() > pos && incoming[pos].subtree_float_read(slot) {
                    continue;
                }
                if widened.contains(&(pos, slot)) {
                    continue;
                }
                if pos + 1 >= self.stack_frame.len() {
                    continue;
                }
                // Chain addressing must be valid for the owner, the slot
                // still a plain boxed `S` at the entry, and current
                // (`S`/`Sf`, never a kept `C`) on every entry path — the
                // init loads it.
                if !target[pos].no_capture_guard()
                    || !matches!(target[pos].mode(slot), LinkMode::S(_))
                    || !entries.iter().all(|e| {
                        matches!(e.state[pos].mode(slot), LinkMode::S(_) | LinkMode::Sf(_, _))
                    })
                {
                    continue;
                }
                let fpr = self.alloc_spill_home_at(pos, target[pos].fpr_len());
                let Some(home) = self.outer_fpr_home_hint_at_pos(pos, fpr) else {
                    continue;
                };
                let (ids, extra) = self.specialized_ids_at_pos(pos);
                target.set_outer_sf_at(pos, slot, fpr);
                inits.push((ids, extra, slot, home));
            }
        }
        inits
    }

    ///
    /// Position-addressed twin of [`Self::widen_outer_slot`], for callers
    /// that walk the trace chain (whose positions align with
    /// `stack_frame`) rather than a lexical distance.
    ///
    ///
    /// The current end of [`Self::widened_outer_log`], to be paired with
    /// [`Self::widened_outer_since`] around a nested compile.
    ///
    pub(super) fn widen_log_mark(&self) -> usize {
        self.widened_outer_log.len()
    }

    ///
    /// Every `(stack position, slot)` a widen reached since *mark*.
    ///
    pub(super) fn widened_outer_since(&self, mark: usize) -> Vec<(usize, SlotId)> {
        self.widened_outer_log[mark..].to_vec()
    }

    ///
    /// The locals of the frame at stack position *pos* that a block
    /// written in its iseq assigns (`ISeqInfo::block_assigned`).
    ///
    pub(super) fn block_assigned_at_pos(&self, pos: usize) -> BlockAssigned {
        self.stack_frame
            .get(pos)
            .map(|frame| self.store[frame.iseq_id()].block_assigned())
            .unwrap_or_default()
    }

    pub(super) fn widen_outer_at_pos(&mut self, pos: usize, slot: SlotId) {
        if pos + 1 >= self.stack_frame.len() {
            return;
        }
        if let Some(frame) = self
            .stack_frame
            .get_mut(pos)
            .and_then(|f| f.abstract_state.as_mut())
        {
            frame.invalidate_slot(slot);
        }
        self.widened_outer_log.push((pos, slot));
    }

    pub(super) fn widen_outer_slot(&mut self, outer: usize, slot: SlotId) {
        let Some(pos) = self.outer_pos(outer) else {
            // The chain leaves this compilation: the frame is not one of
            // ours, so there is no abstract state of ours to invalidate.
            return;
        };
        if let Some(frame) = self.stack_frame[pos].abstract_state.as_mut() {
            frame.invalidate_slot(slot);
        }
        // Stage-C loop adoption: a loop analysis excludes pairs a widen
        // reached — see `widened_outer_log`.
        self.widened_outer_log.push((pos, slot));
    }

    ///
    /// The abstract frames of this compilation's lexical chain, **outermost
    /// first** — the order [`AbstractState`] keeps them in, so that
    /// `frames[len - 1 - outer]` is the frame `outer` levels out, agreeing
    /// with [`Self::outer_pos`].
    ///
    /// The walk itself goes inward-out, so it is reversed before returning.
    /// Without that, `AbstractState::outer_no_capture_guard(1)` answered for
    /// the *outermost* frame rather than the immediate one as soon as the
    /// chain was three deep — and that answer gates whether a dynvar access
    /// may use the static frame-chain offset.
    ///
    ///
    /// The abstract frames of the **whole trace** (every suspended frame of
    /// this compilation, outermost first, 1:1 with `stack_frame`), each
    /// annotated with its lexical link — join unification, step B2: the
    /// state chain mirrors the specialization stack, so suspended method
    /// callers and lexical outer scopes are the same kind of entry and the
    /// merge machinery (join / equiv / bridge, which already walk every
    /// frame) covers both. Lexical (dynvar) addressing walks the per-frame
    /// links, exactly as [`Self::outer_pos`] walks `stack_frame`.
    ///
    pub(super) fn trace_contexts(&self) -> Vec<FrameRef> {
        let end = self.stack_frame.len() - 1;
        (0..end)
            .map(|pos| {
                let mut f = self.stack_frame[pos].abstract_state.clone().unwrap();
                f.set_lexical_outer(self.stack_frame[pos].outer);
                FrameRef::new(f)
            })
            .collect()
    }

    pub(super) fn current_frame_lexical_outer(&self) -> Option<usize> {
        self.stack_frame.last().unwrap().outer
    }

    ///
    /// The chain-relative distance to the frame whose `self` the current
    /// frame's is, when it is another frame's of the chain: the caller
    /// for a method called on `self`, the lexical parent for a block.
    ///
    pub(super) fn current_frame_self_source(&self) -> Option<usize> {
        let frame = self.stack_frame.last().unwrap();
        if frame.same_self {
            Some(1)
        } else if frame.block_self {
            frame.outer
        } else {
            None
        }
    }

    ///
    /// The index of the frame whose `self` the current frame's is: follow
    /// the same-`self` links (a method called on its caller's `self`, a
    /// block on its lexical parent's) as far as they go.
    ///
    pub(super) fn self_origin(&self) -> usize {
        let mut i = self.stack_frame.len() - 1;
        loop {
            let frame = &self.stack_frame[i];
            let up = if frame.same_self {
                Some(1)
            } else if frame.block_self {
                frame.outer
            } else {
                None
            };
            match up.and_then(|d| i.checked_sub(d)) {
                Some(j) => i = j,
                None => return i,
            }
        }
    }

    ///
    /// An unset check of `self`'s slot *ivarid* is being emitted
    /// (`Self::unset_checks`).
    ///
    pub(super) fn note_unset_check(&mut self, ivarid: IvarId) {
        let origin = self.self_origin();
        if !self.unset_checks.contains(&(origin, ivarid)) {
            self.unset_checks.push((origin, ivarid));
        }
    }

    fn current_method_frame(&self) -> Option<(&JitStackFrame, usize)> {
        let mut i = self.stack_frame.len() - 1;
        loop {
            let frame = &self.stack_frame[i];
            if let Some(outer) = frame.outer {
                i -= outer;
            } else {
                return if frame.is_not_block {
                    Some((frame, self.stack_frame.len() - 1 - i))
                } else {
                    None
                };
            }
        }
    }

    ///
    /// Unset frame capture guard in the outer `JitFrame`s.
    ///
    pub(super) fn unset_outer_no_capture_guard(&mut self) {
        // Stage-C loop adoption: deliberately *not* a claim barrier. This
        // fires conservatively at every block-literal call site (the
        // callee could heapify), but every such site also emits a runtime
        // capture guard whose miss deopts — and a deopt abandons the
        // compiled loop continuation (chain escalation) before the next
        // iteration's home read could consume a stale home. An actual
        // out-of-unit block run is what invisibly stores without a guard,
        // and that is the `all_frames_unbox` barrier's job.
        let mut i = self.stack_frame.len() - 1;
        loop {
            let frame = &mut self.stack_frame[i];
            if let Some(outer) = frame.outer {
                i -= outer;
                let frame = &mut self.stack_frame[i];
                frame
                    .abstract_state
                    .as_mut()
                    .unwrap()
                    .unset_no_capture_guard();
            } else {
                return;
            }
        }
    }

    ///
    /// Whether any *suspended* frame of `[begin..end)` would need the
    /// generic unwind at its in-progress call site — an `ensure` to run, or
    /// a `$!` restore owed because it stopped inside a `rescue` clause. The
    /// specialized teardown is a pure machine-level frame pop and does
    /// neither, so either one forces the whole exit onto the generic path.
    ///
    /// It used to be *any* covering exception-table entry. A plain
    /// `begin`..`rescue` the exit merely passes through is not one: a
    /// `rescue` does not intercept a non-local exit, so nothing of that
    /// region runs on the way out (#1185).
    ///
    fn check_exception_handler(&self, begin: usize, end: usize) -> bool {
        self.stack_frame[begin..end].iter().any(|f| {
            let pc = self.store[f.callid.unwrap()].bc_pos;
            self.store[f.iseq_id()].nonlocal_exit_needs_vm_unwind(pc)
        })
    }

    ///
    /// Whether the *current* frame's instruction at `bc_pos` needs the
    /// generic unwind: an `ensure` of its own iseq covers it, or it sits
    /// inside a `rescue` clause whose `$!` save must be restored on the way
    /// out.
    ///
    /// The companion to [`Self::check_exception_handler`], which covers only
    /// the chain's *suspended* frames (each at its in-progress call site) —
    /// the frame currently being compiled is not in that range, so a
    /// non-local exit (`MethodRet` / `BlockBreak`) written inside a
    /// `begin`..`ensure` region asks this before choosing the specialized
    /// teardown: that teardown is a pure machine-level frame pop, and only
    /// the generic path's `handle_error` unwind runs the `ensure` bodies
    /// (#1179).
    ///
    /// Both checks used to refuse on *any* covering table entry. A region
    /// the exit merely passes through is not a reason to: a `rescue` does
    /// not intercept a non-local exit, so nothing of it runs on the way out
    /// (#1185).
    ///
    pub(super) fn in_protected_region(&self, bc_pos: BcIndex) -> bool {
        self.iseq().nonlocal_exit_needs_vm_unwind(bc_pos)
    }

    ///
    /// Try to arrange a JIT-spliced non-local exit (issue #1185): a
    /// `break` / non-local `return` whose unwind crosses a
    /// `begin`..`ensure` region can *defer* its unwind and reach the
    /// shared `ensure` body as ordinary compiled code, whose `EnsureEnd`
    /// then delivers it through the specialized teardown. That models the
    /// unwind edge in the CFG (the `ensure`'s writes become visible to the
    /// abstract interpreter) and skips the whole generic unwind /
    /// chain-deopt / VM stint.
    ///
    /// The region is owned by a *suspended* frame the unwind crosses. Its
    /// `ensure` body is ordinary compiled code too, but of a frame whose
    /// compile is parked at the call that leads here, so the exit tears
    /// the machine frames down to that call and returns into it tagged;
    /// the landing there branches into the body.
    ///
    /// The exit's *own* frame is never a host: bytecodegen replays that
    /// frame's `ensure` bodies inline ahead of the exit (#1370), so
    /// `covering_ensure` names nothing there.
    ///
    /// `None` refuses and the caller falls back to the generic lowering,
    /// which handles every case.
    ///
    /// *claim* is what the exit's own state says about the value it
    /// leaves with (`as_return`): it rides to the delivering host's
    /// return context, so the target's continuation learns the value's
    /// class or constant exactly as it would from a plain specialized
    /// exit.
    pub(super) fn try_splice_exit(
        &mut self,
        bc_pos: BcIndex,
        kind: SplicedExitKind,
        claim: ReturnState,
    ) -> Option<SplicePlan> {
        // A dispatch arm compiles straight-line per-class code at one call
        // site; it must not spawn branch entries into the frame's CFG.
        // Context-wide, so this covers a suspended host frame too.
        if self.in_dispatch_arm() {
            return None;
        }
        // A loop-rooted frame compiles only the loop's basic blocks, and
        // the shared `ensure` body may lie outside that range. (The common
        // case — an exit in a specialized inlined frame — compiles the
        // whole iseq.)
        if matches!(self.jit_type(), JitType::Loop(_)) {
            return None;
        }
        // Where this exit unwinds to: the first frame the teardown pops.
        // The frames it flies over are `[target, current)`.
        let target_pos = match kind {
            SplicedExitKind::Break => self.iter_caller_pos()? + 1,
            SplicedExitKind::MethodReturn => {
                let (_, dist) = self.current_method_frame()?;
                self.stack_frame.len() - 1 - dist
            }
        };
        let current_pos = self.stack_frame.len() - 1;
        // Every region the unwind passes through that actually runs
        // something, innermost first. A `$!` restore anywhere is a hard
        // refusal: only the generic unwind replays those saves.
        if !self.iseq().errinfo_restore_slots(bc_pos).is_empty() {
            return None;
        }
        let mut hosts = vec![];
        for pos in (target_pos..current_pos).rev() {
            let frame = &self.stack_frame[pos];
            let pc = self.store[frame.callid?].bc_pos;
            let iseq = &self.store[frame.iseq_id()];
            if !iseq.errinfo_restore_slots(pc).is_empty() {
                return None;
            }
            if iseq.covering_ensure(pc).is_some() {
                hosts.push(pos);
            }
        }
        // Nothing to run: the caller keeps the plain specialized teardown.
        // More than one: chaining hop by hop is the natural extension of
        // this protocol (each `EnsureEnd` would tear down to the next
        // host instead of to the target), but stage 2 does one.
        //
        // The exit's *own* frame is never a host — bytecodegen replays its
        // regions inline ahead of the exit (#1370), so `covering_ensure`
        // names nothing there — but the loop above deliberately leaves it
        // out and this refuses if it ever has one, rather than assuming.
        // The stage-1 splice that used to serve that case is gone, and the
        // code below would index `current_pos + 1`, off the end of the
        // frame stack.
        if hosts.is_empty() || self.iseq().covering_ensure(bc_pos).is_some() {
            return None;
        }
        // Every host must be able to receive a landing and hand the exit
        // on, or deliver it: the checks stage 2 made of its one host, made
        // of each — and all of them before anything is recorded, so a
        // refusal leaves no half-registered chain behind.
        let mut chain = Vec::with_capacity(hosts.len());
        for &host_pos in &hosts {
            // The host is suspended at the call that (transitively)
            // reached this exit; its landing rides on that call site,
            // which must be one of the two shapes that emit one.
            if !self.stack_frame[host_pos].landing_sink {
                return None;
            }
            // A loop-rooted host compiles only its loop's blocks — same
            // reason as the current frame's check above.
            if matches!(self.stack_frame[host_pos].jit_type, JitType::Loop(_)) {
                return None;
            }
            let host_callid = self.stack_frame[host_pos].callid?;
            let host_pc = self.store[host_callid].bc_pos;
            let (dest_bb, end) =
                self.spliceable_ensure_region(self.stack_frame[host_pos].iseq_id(), host_pc)?;
            chain.push((host_pos, dest_bb, end));
        }
        // `hosts` is innermost first, so each host hands the exit to the
        // one after it in the list, and the last delivers to the target.
        let hops: Vec<SpliceHop> = (0..chain.len())
            .map(|i| match chain.get(i + 1) {
                Some(&(next_pos, ..)) => SpliceHop::Next(next_pos),
                None => SpliceHop::Final(target_pos),
            })
            .collect();
        // A host's arm is static: one destination per kind. An exit that
        // already routed this kind elsewhere through the same host keeps
        // it, and this one takes the generic unwind.
        for (&(pos, _, end), &hop) in chain.iter().zip(&hops) {
            if self.spliced_ensure_conflicts(pos, end, kind, hop) {
                return None;
            }
        }
        let host_pos = chain[0].0;
        // The teardown reads the host's LFP and pops down to the frame
        // the host called, whose `ret` lands at the host's call site.
        let host = self.specialized_ids_at_pos(host_pos);
        let callee = self.specialized_ids_at_pos(host_pos + 1);
        // Where the exit ends up, as this compile laid the chain out: the
        // last host's `EnsureEnd` pops down to `target_pos` and `ret`s
        // into its caller, so a `break` is delivered into the defining
        // frame one below the popped iter frame, and a `return` returns
        // from the popped home method itself. The runtime resolves the
        // same target from the frame's *current* style (a block promoted
        // to a lambda, a `define_method` body the static walk passed
        // through) and refuses the splice — before any teardown — unless
        // they agree.
        let expect = self.specialized_ids_at_pos(match kind {
            SplicedExitKind::Break => target_pos - 1,
            SplicedExitKind::MethodReturn => target_pos,
        });
        // Every hop returns into a host's call site with a *boxed* marker
        // in the return register — from the frame that host called, whose
        // convention the call site reads — so every frame above the
        // outermost host must be off the raw-f64 return convention
        // (`float_return_ok`). `new_break` / `new_method_return` would
        // have said this for the exiting frame; here the whole flown-over
        // run says it, since none of them returns normally on this path.
        // (The target frame's own `ret`, which delivers the value, is
        // covered by the return context the last host registers.)
        for pos in chain.last().unwrap().0 + 1..=current_pos {
            self.stack_frame[pos].has_boxed_return = true;
        }
        for (&(pos, dest_bb, end), &hop) in chain.iter().zip(&hops) {
            self.record_spliced_ensure(pos, end, kind, hop, claim.clone());
            let landing = self.stack_frame[pos]
                .pending_splice_landing
                .get_or_insert((dest_bb, false, false));
            debug_assert_eq!(landing.0, dest_bb);
            match kind {
                SplicedExitKind::Break => landing.1 = true,
                SplicedExitKind::MethodReturn => landing.2 = true,
            }
        }
        Some(SplicePlan {
            host: DynVarOffset::Hint {
                ids: host.0,
                extra: host.1,
            },
            callee: DynVarOffset::Hint {
                ids: callee.0,
                extra: callee.1,
            },
            expect: DynVarOffset::Hint {
                ids: expect.0,
                extra: expect.1,
            },
        })
    }

    /// Whether the host at *pos* already routes this kind of exit from
    /// the region ending at *end* somewhere other than *hop*. The arm the
    /// host emits is static, one destination per kind, so a second route
    /// cannot be honoured — it used to be silently overwritten.
    fn spliced_ensure_conflicts(
        &self,
        pos: usize,
        end: BcIndex,
        kind: SplicedExitKind,
        hop: SpliceHop,
    ) -> bool {
        let Some((brk, mret)) = self.stack_frame[pos].spliced_ensures.get(&end) else {
            return false;
        };
        let existing = match kind {
            SplicedExitKind::Break => brk,
            SplicedExitKind::MethodReturn => mret,
        };
        existing.as_ref().is_some_and(|(h, _)| *h != hop)
    }

    /// Record the route, joining *claim* with what earlier exits through
    /// the same host claimed (the route itself is the same by
    /// [`Self::spliced_ensure_conflicts`]).
    fn record_spliced_ensure(
        &mut self,
        pos: usize,
        end: BcIndex,
        kind: SplicedExitKind,
        hop: SpliceHop,
        claim: ReturnState,
    ) {
        let entry = self.stack_frame[pos]
            .spliced_ensures
            .entry(end)
            .or_insert((None, None));
        let slot = match kind {
            SplicedExitKind::Break => &mut entry.0,
            SplicedExitKind::MethodReturn => &mut entry.1,
        };
        match slot {
            Some((_, joined)) => joined.join(&claim),
            None => *slot = Some((hop, claim)),
        }
    }

    /// The arm a spliced region's `EnsureEnd` emits for one kind
    /// (#1185), from the route recorded for it: a delivery registers the
    /// exit's return context at the target — carrying the exits' own
    /// claim about the value, so the target learns its class or constant
    /// exactly as from a plain specialized exit — while a hand-on
    /// registers nothing, as the exit itself did not: the next host's
    /// landing is a branch edge of that host's own CFG.
    ///
    /// A delivery is also where the exit becomes an edge of its
    /// landing's merge (`JitStackFrame::exit_chains`), with the state
    /// the `ensure` body left. The boxes of the deferred homes go ahead
    /// of the `EnsureEnd`, so the body's plain completion runs them as
    /// well, which costs it a few stores and changes nothing.
    pub(super) fn spliced_arm(
        &mut self,
        route: SplicedRoute,
        state: &AbstractState,
        ir: &mut AsmIr,
    ) -> SplicedArm {
        let (hop, claim) = route;
        match hop {
            SpliceHop::Final(pos) => {
                self.unset_return_context_side_effect_guard();
                self.new_spliced_exit_return(pos, state.as_return_like(&claim));
                if let Some(landing) = pos.checked_sub(1) {
                    state.box_deferred_homes_before_exit(self, ir, landing);
                    self.record_exit_edge(landing, state);
                }
                SplicedArm::Final {
                    teardown: self.spliced_teardown_offset(pos),
                }
            }
            SpliceHop::Next(pos) => SplicedArm::Hop {
                host: self.spliced_teardown_offset(pos),
                callee: self.spliced_teardown_offset(pos + 1),
            },
        }
    }

    ///
    /// The `ensure` region of *iseq* covering *pc*, when it is one a
    /// non-local exit can be spliced into: `(the body's entry block, the
    /// region's `EnsureEnd`)`.
    ///
    fn spliceable_ensure_region(
        &self,
        iseq_id: ISeqId,
        pc: BcIndex,
    ) -> Option<(BasicBlockId, BcIndex)> {
        let iseq = &self.store[iseq_id];
        // Exactly one covering region, and it has an `ensure`.
        let ensure_pc = iseq.single_covering_ensure(pc)?;
        // The shared `ensure` copy practically always heads a basic block
        // (rescue clauses branch to it; without rescue it coincides with
        // the `else` join) — but refuse rather than assume.
        let dest_bb = iseq.bb_info.is_bb_head(ensure_pc)?;
        // Pair the body with its `EnsureEnd` by forward scan.
        let mut end = None;
        // Bound the scan by the sp table (one entry per instruction).
        let limit = iseq.sp_table_len().min(ensure_pc.to_usize() + 1024);
        let mut i = ensure_pc;
        while i.to_usize() < limit {
            let pc = iseq.get_pc(i);
            // A `rescue` nested in the body puts its handler, whose
            // clause-match opcodes `from_pc` refuses, inside the scan;
            // the nested handler itself is rejected below.
            if pc.is_handler_only() {
                i = i + 1;
                continue;
            }
            match TraceIr::from_pc(pc, self.store) {
                TraceIr::EnsureEnd => {
                    end = Some(i);
                    break;
                }
                // The spliced deferral is consumed only by the region's
                // `EnsureEnd` (or discarded by `handle_error` on a raise).
                // An exit that leaves the frame *without* raising — a `next`
                // (`Ret`), another `break` / non-local `return`, `retry` /
                // `redo` — would tear the frame down with the deferral still
                // parked, leaking a stale per-lfp entry. The VM path runs
                // these under `handle_error`, which discards; the compiled
                // teardowns do not. Refuse the splice for such a body.
                TraceIr::Ret(..)
                | TraceIr::MethodRet(..)
                | TraceIr::BlockBreak(..)
                | TraceIr::Retry
                | TraceIr::Redo => return None,
                _ => {}
            }
            i = i + 1;
        }
        let end = end?;
        // A nested handler inside the body would put its own `EnsureEnd`
        // between the two and break the pairing; refuse.
        if iseq.any_handler_intersects(ensure_pc..end) {
            return None;
        }
        Some((dest_bb, end))
    }

    ///
    /// Hint variant of stack-offset computation for `LoadDynVar` /
    /// `StoreDynVar`. Returns the chain of [`SpecializedId`]s for
    /// frames `[outer..current)` together with `extra` — the sum
    /// of the dynamic `stack_offset - base_stack_offset` per frame
    /// at *this* AsmIr emission time. The pre-codegen resolve pass
    /// computes `sum(map[id]) + extra`. The boolean mirrors the
    /// `not_captured` flag from `state.outer_no_capture_guard`.
    ///
    pub(super) fn outer_specialized_ids(
        &self,
        state: &AbstractState,
        outer: usize,
    ) -> Option<(Vec<SpecializedId>, usize, bool)> {
        let not_captured = state.outer_no_capture_guard(outer)?;
        let outer = self.outer_pos(outer)?;
        let (ids, extra) = self.specialized_ids_at_pos(outer);
        Some((ids, extra, not_captured))
    }

    ///
    /// Record the `UsingFpr` a specialized call site's `fpr_save_cont`
    /// will save, keyed by the callee instance (stage 1' write-through).
    ///
    pub(super) fn record_call_site_fpr_save(&mut self, callee: SpecializedId, using: UsingFpr) {
        self.call_site_fpr_saves.insert(callee, using);
    }

    ///
    /// Build the [`OuterFprHome`] hint for a write-through refresh of the
    /// frame `outer` levels out, and record the kept view for the
    /// bet-confirmation drain.
    ///
    pub(super) fn keep_outer_sf_view(
        &mut self,
        ids: Vec<SpecializedId>,
        extra: usize,
        outer: usize,
        slot: SlotId,
        fpr: crate::codegen::FPReg,
    ) -> Option<OuterFprHome> {
        let pos = self.outer_pos(outer)?;
        self.kept_outer_views.push((pos, slot));
        self.outer_fpr_home_hint(ids, extra, outer, fpr)
    }

    ///
    /// Build the [`OuterFprHome`] hint for the frame `outer` levels out —
    /// without recording a kept view. A home *read* (stage 3a) records
    /// nothing: its validity is a fact about the paths reaching it (the
    /// `Sf(Float)` binding at the read point), not a claim the owner's
    /// continuation consumes.
    ///
    pub(super) fn outer_fpr_home_hint(
        &self,
        ids: Vec<SpecializedId>,
        extra: usize,
        outer: usize,
        fpr: crate::codegen::FPReg,
    ) -> Option<OuterFprHome> {
        let pos = self.outer_pos(outer)?;
        let owner = self.stack_frame[pos].specialized_id;
        let callee = self.stack_frame.get(pos + 1)?.specialized_id;
        Some(OuterFprHome::Hint {
            ids,
            extra,
            owner,
            callee,
            fpr,
            windowed: self.windowed_owner(pos),
        })
    }

    /// Mark for [`Self::drain_kept_outer_views`].
    pub(super) fn kept_outer_views_mark(&self) -> usize {
        self.kept_outer_views.len()
    }

    // ===== Specialized-call memo (analysis walks only) =====

    ///
    /// The frame at *pos* as one floor of the abstract-frame tower.
    ///
    /// The exhaustive pattern is the contract: a new `JitStackFrame`
    /// field has to be classified here (part of the tower, part of the
    /// call site's identity, or out of the memo's reach) rather than
    /// silently left out.
    ///
    fn frame_state(&self, pos: usize) -> spec_memo::FrameState {
        let JitStackFrame {
            // The emission side: `AsmIr`, labels, the specialized-method
            // list, the frame's own sizes. All codegen, and the memo is
            // consulted only where no code is emitted. `jit_type` and
            // `ivar_heap_accessed` are read out of it through the
            // `Deref` below. `window_bytes` is a frame size too, grown
            // only by inline callees this frame emits.
            asm_info: _,
            window_bytes: _,
            // The frame's identity, carried by
            // [`spec_memo::SpecCallSite::chain`]. `callid` is set and
            // cleared around the call by `specialized_compile`, so at
            // a call site it is back to what the chain recorded.
            outer: _,
            specialized_id: _,
            callid: _,
            given_symbol: _,
            // Read at the frame's entry only (its `InitMethod`), which is
            // behind every call site in it; what it bound there is in the
            // frame's register file.
            entry_regs: _,
            // Set from the call site that entered the frame (its receiver
            // slot and classes), which the chain names.
            same_self: _,
            block_self: _,
            // A function of the frame's iseq, which the chain names: the
            // store does not change under a compilation.
            refinements: _,
            // Per-frame compile state of the frame's *own* walk. A
            // nested compile addresses `current_frame_mut()`, which is
            // the callee's frame for the whole call, so none of these
            // is reachable from one (`loop_count` is read only through
            // `JitContext::loop_count`, i.e. of the frame being compiled).
            cfg: _,
            call_site_using_fpr: _,
            // Splice bookkeeping (#1185). Unlike the rest of this group
            // a nested compile *can* reach these — a stage-2 splice
            // records on the suspended host frame — but both are pure
            // emission steering (which `EnsureEnd` dispatch arms to
            // build, which landing the call site owes), and the memo is
            // consulted only where no code is emitted.
            spliced_ensures: _,
            pending_splice_landing: _,
            landing_sink: _,
            kw_routed: _,
            kw_vetoed: _,
            // Set once, in `build_return_segments`, on the frame whose
            // segments are being built — never on a suspended outer
            // frame, so a nested call cannot move it.
            float_return: _,
            // The tower itself.
            is_not_block,
            stack_offset,
            base_stack_offset,
            spill_home_watermark,
            had_deopt,
            generic_yield,
            has_boxed_return,
            spill_home_ids,
            return_context,
            exit_chains,
            abstract_state,
            ret_ivar_base: _,
            ret_unfrozen: _,
        } = &self.stack_frame[pos];
        spec_memo::FrameState {
            is_not_block: *is_not_block,
            stack_offset: *stack_offset,
            base_stack_offset: *base_stack_offset,
            spill_home_watermark: *spill_home_watermark,
            had_deopt: *had_deopt,
            generic_yield: *generic_yield,
            has_boxed_return: *has_boxed_return,
            ivar_heap_accessed: self.stack_frame[pos].ivar_heap_accessed,
            spill_home_ids: spill_home_ids.clone(),
            return_context: return_context.clone(),
            exit_chains: spec_memo::MemoExits(exit_chains.clone()),
            jit_type: self.stack_frame[pos].jit_type.clone(),
            abstract_state: spec_memo::MemoFrame(abstract_state.clone()),
        }
    }

    ///
    /// Put the frame at *pos* back on the floor *state* describes. The
    /// fields a specialized call cannot write are bound and dropped:
    /// the tower they belong to was compared before the replay, so they
    /// already hold these values.
    ///
    fn restore_frame_state(&mut self, pos: usize, state: &spec_memo::FrameState) {
        let spec_memo::FrameState {
            is_not_block: _,
            base_stack_offset: _,
            jit_type: _,
            stack_offset: _,
            spill_home_watermark,
            had_deopt,
            generic_yield,
            has_boxed_return,
            ivar_heap_accessed,
            spill_home_ids,
            return_context,
            exit_chains,
            abstract_state,
        } = state;
        let frame = &mut self.stack_frame[pos];
        frame.spill_home_watermark = *spill_home_watermark;
        frame.had_deopt = *had_deopt;
        frame.generic_yield = *generic_yield;
        frame.has_boxed_return = *has_boxed_return;
        frame.ivar_heap_accessed = *ivar_heap_accessed;
        frame.spill_home_ids = spill_home_ids.clone();
        frame.return_context = return_context.clone();
        frame.exit_chains = exit_chains.0.clone();
        frame.abstract_state = abstract_state.0.clone();
    }

    ///
    /// The inlining path the current compile stands on, by identity.
    /// See [`spec_memo::SpecCallSite::chain`].
    ///
    pub(super) fn spec_call_chain(&self) -> Vec<spec_memo::ChainStep> {
        self.stack_frame
            .iter()
            .map(|f| spec_memo::ChainStep {
                iseq_id: f.iseq_id,
                self_class: f.self_class,
                callid: f.callid,
                outer: f.outer,
                specialize_level: f.specialize_level,
                specialized_id: f.specialized_id,
                given_symbol: f.given_symbol,
            })
            .collect()
    }

    ///
    /// The abstract-frame tower as it stands right now, over *state* as
    /// the live chain.
    ///
    pub(super) fn tower(&self, state: &AbstractState) -> spec_memo::Tower {
        spec_memo::Tower {
            flags: spec_memo::CtxFlags {
                in_dispatch_arm: self.in_dispatch_arm,
                in_set_guarded_arm: self.in_set_guarded_arm,
                unfrozen_slots: self.unfrozen_slots.clone(),
                instr_unfrozen: self.instr_unfrozen.clone(),
            },
            frames: (0..self.stack_frame.len())
                .map(|p| self.frame_state(p))
                .collect(),
            state: spec_memo::MemoChain(state.clone()),
        }
    }

    ///
    /// A digest of [`Self::tower`], over the same live data and without
    /// copying it. A lookup rejects entries by digest and snapshots
    /// only when one matches; the tower comparison, not the digest,
    /// decides the answer, so a digest that misses a field costs hits
    /// and never correctness.
    ///
    pub(super) fn tower_hash(&self, state: &AbstractState) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut h = fxhash::FxHasher64::default();
        self.in_dispatch_arm.hash(&mut h);
        self.in_set_guarded_arm.hash(&mut h);
        self.unfrozen_slots.hash(&mut h);
        self.instr_unfrozen.hash(&mut h);
        spec_memo::hash_chain(state, &mut h);
        for frame in &self.stack_frame {
            frame.jit_type.hash(&mut h);
            frame.is_not_block.hash(&mut h);
            frame.stack_offset.hash(&mut h);
            frame.base_stack_offset.hash(&mut h);
            spec_memo::hash_parked(&frame.abstract_state, &mut h);
            frame.spill_home_watermark.hash(&mut h);
            frame.spill_home_ids.len().hash(&mut h);
            frame.had_deopt.hash(&mut h);
            frame.generic_yield.hash(&mut h);
            frame.ivar_heap_accessed.hash(&mut h);
            frame.return_context.len().hash(&mut h);
            frame.exit_chains.len().hash(&mut h);
        }
        h.finish()
    }

    /// The frames on the stack, as the key of a frameless callee's
    /// summary has them (`compile/frameless_summary.rs`).
    pub(super) fn summary_path(
        &self,
    ) -> Vec<(ISeqId, ClassId, Option<CallSiteId>, Option<usize>, bool)> {
        self.stack_frame
            .iter()
            .map(|f| {
                (
                    f.iseq_id,
                    f.self_class,
                    f.callid,
                    f.outer,
                    f.asm_info.frameless,
                )
            })
            .collect()
    }

    /// `in_dispatch_arm`, `in_set_guarded_arm`, `frameless_arm`.
    pub(super) fn summary_arms(&self) -> [bool; 3] {
        [
            self.in_dispatch_arm,
            self.in_set_guarded_arm,
            self.frameless_arm,
        ]
    }

    pub(super) fn summary_same_target_classes(&self) -> Option<Box<[CachedClass]>> {
        self.same_target_classes.clone()
    }

    pub(super) fn summary_break_boxes(&self) -> usize {
        self.break_boxes.len()
    }

    ///
    /// A digest of the abstract frames of the tower, live and parked, and
    /// of what the stack frames hold that a callee's compile can change:
    /// [`spec_memo::tower_hash`] without the context's flags, which the
    /// key of a summary has, and without the calling frame's sticky flags,
    /// which a summary records.
    ///
    pub(super) fn summary_digest(&self, state: &AbstractState) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut h = fxhash::FxHasher64::default();
        spec_memo::hash_chain(state, &mut h);
        let last = self.stack_frame.len() - 1;
        for (i, frame) in self.stack_frame.iter().enumerate() {
            frame.jit_type.hash(&mut h);
            frame.is_not_block.hash(&mut h);
            frame.stack_offset.hash(&mut h);
            frame.base_stack_offset.hash(&mut h);
            spec_memo::hash_parked(&frame.abstract_state, &mut h);
            frame.spill_home_watermark.hash(&mut h);
            frame.spill_home_ids.len().hash(&mut h);
            if i != last {
                frame.had_deopt.hash(&mut h);
                frame.generic_yield.hash(&mut h);
                frame.ivar_heap_accessed.hash(&mut h);
                frame.has_boxed_return.hash(&mut h);
            }
            frame.return_context.len().hash(&mut h);
            frame.exit_chains.len().hash(&mut h);
        }
        h.finish()
    }

    /// The calling frame's flags a callee's compile sets: `had_deopt`,
    /// `generic_yield`, `has_boxed_return`, `ivar_heap_accessed`.
    pub(super) fn summary_frame_flags(&self) -> [bool; 4] {
        let f = self.current_frame();
        [
            f.had_deopt,
            f.generic_yield,
            f.has_boxed_return,
            f.ivar_heap_accessed,
        ]
    }

    /// [`Self::summary_frame_flags`], lowering them.
    pub(super) fn summary_take_frame_flags(&mut self) -> [bool; 4] {
        let flags = self.summary_frame_flags();
        let f = self.current_frame_mut();
        f.had_deopt = false;
        f.generic_yield = false;
        f.has_boxed_return = false;
        f.ivar_heap_accessed = false;
        flags
    }

    pub(super) fn summary_set_frame_flags(&mut self, flags: [bool; 4]) {
        let f = self.current_frame_mut();
        f.had_deopt |= flags[0];
        f.generic_yield |= flags[1];
        f.has_boxed_return |= flags[2];
        f.ivar_heap_accessed |= flags[3];
    }

    pub(super) fn summary_frame_sizes(&self, id: SpecializedId) -> (usize, usize) {
        let sizes = self.frame_sizes_or_panic(id);
        (sizes.total, sizes.base)
    }

    ///
    /// A specialized instance for a call whose callee was not compiled
    /// (its summary was taken): the frame sizes are what the call site
    /// asks of one in an analysis walk.
    ///
    pub(super) fn summary_spec(&mut self, sizes: (usize, usize)) -> SpecializedId {
        let id = SpecializedId(self.next_specialized_id);
        self.next_specialized_id += 1;
        self.specialized_frame_sizes.insert(
            id,
            FrameSizes {
                total: sizes.0,
                base: sizes.1,
            },
        );
        id
    }

    /// What was logged for the outer frames since *marks*.
    pub(super) fn summary_outer_since(
        &self,
        marks: &spec_memo::CallMarks,
    ) -> (Vec<(usize, SlotId)>, Vec<(usize, SlotId)>, bool) {
        (
            self.widened_outer_log[marks.widened..].to_vec(),
            self.kept_outer_views[marks.kept..].to_vec(),
            self.outer_claim_barrier && !marks.claim_barrier,
        )
    }

    ///
    /// Log what a summarized compile logged for the outer frames. Every
    /// entry is about a frame the compile pushed and popped (the summary
    /// was not made otherwise), so there is no frame to apply it to.
    ///
    pub(super) fn summary_outer_replay(
        &mut self,
        widened: &[(usize, SlotId)],
        kept: &[(usize, SlotId)],
        claim_barrier: bool,
    ) {
        self.widened_outer_log.extend_from_slice(widened);
        self.kept_outer_views.extend_from_slice(kept);
        self.outer_claim_barrier |= claim_barrier;
    }

    ///
    /// Add the unset checks and frameless `yield`s a callee's compile
    /// noted to the walk's lists (`Self::unset_checks`,
    /// `Self::frameless_yields`), as the compile itself does.
    ///
    pub(super) fn summary_note(
        &mut self,
        unset_checks: &[(usize, IvarId)],
        frameless_yields: &[(usize, CallSiteId)],
    ) {
        for &check in unset_checks {
            if !self.unset_checks.contains(&check) {
                self.unset_checks.push(check);
            }
        }
        for &site in frameless_yields {
            if !self.frameless_yields.contains(&site) {
                self.frameless_yields.push(site);
            }
        }
    }

    pub(super) fn spec_memo_marks(&self) -> spec_memo::CallMarks {
        spec_memo::CallMarks {
            widened: self.widened_outer_log.len(),
            kept: self.kept_outer_views.len(),
            claim_barrier: self.outer_claim_barrier,
        }
    }

    ///
    /// What the compile left behind that its returned tower does not
    /// hold.
    ///
    pub(super) fn spec_call_effect(
        &self,
        marks: spec_memo::CallMarks,
        result: spec_memo::SpecializedCompileResultMemo,
    ) -> spec_memo::Effect {
        spec_memo::Effect {
            widened: self.widened_outer_log[marks.widened..].to_vec(),
            kept: self.kept_outer_views[marks.kept..].to_vec(),
            claim_barrier: self.outer_claim_barrier && !marks.claim_barrier,
            result,
        }
    }

    ///
    /// Stand the recorded tower back up, and apply the effect that goes
    /// with it, in place of running the compile. The caller has already
    /// established that the tower entered matches the one the pair was
    /// recorded under.
    ///
    fn spec_memo_replay(
        &mut self,
        state: &mut AbstractState,
        returned: &spec_memo::Tower,
        effect: &spec_memo::Effect,
    ) -> spec_memo::SpecializedCompileResultMemo {
        debug_assert_eq!(self.stack_frame.len(), returned.frames.len());
        for (pos, frame) in returned.frames.iter().enumerate() {
            self.restore_frame_state(pos, frame);
        }
        let spec_memo::CtxFlags {
            in_dispatch_arm,
            in_set_guarded_arm,
            unfrozen_slots,
            instr_unfrozen,
        } = returned.flags.clone();
        self.in_dispatch_arm = in_dispatch_arm;
        self.in_set_guarded_arm = in_set_guarded_arm;
        self.unfrozen_slots = unfrozen_slots;
        self.instr_unfrozen = instr_unfrozen;
        *state = returned.state.0.clone();
        self.widened_outer_log.extend_from_slice(&effect.widened);
        self.kept_outer_views.extend_from_slice(&effect.kept);
        if effect.claim_barrier {
            self.outer_claim_barrier = true;
        }
        effect.result.clone()
    }

    ///
    /// Replay the pair recorded for this call site under the tower it
    /// is entering with, if one is recorded. `None` leaves *state* and
    /// the context untouched, so the caller compiles the call for real.
    ///
    pub(super) fn spec_memo_try_replay(
        &mut self,
        site: &spec_memo::SpecCallSite,
        hash: u64,
        state: &mut AbstractState,
    ) -> Option<spec_memo::SpecializedCompileResultMemo> {
        // The table outlives every throwaway context, so take a handle
        // to it before borrowing `self` mutably for the replay.
        let memo = self.spec_memo.clone();
        if !memo.borrow().may_have(site, hash) {
            spec_memo::count_miss();
            return None;
        }
        let entered = self.tower(state);
        let table = memo.borrow();
        let Some((returned, effect)) = table.get(site, hash, &entered) else {
            spec_memo::count_miss();
            return None;
        };
        spec_memo::count_hit();
        Some(self.spec_memo_replay(state, returned, effect))
    }

    pub(super) fn spec_memo_is_full(&self, site: &spec_memo::SpecCallSite) -> bool {
        self.spec_memo.borrow().is_full(site)
    }

    pub(super) fn spec_memo_insert(
        &self,
        site: spec_memo::SpecCallSite,
        hash: u64,
        entered: spec_memo::Tower,
        returned: spec_memo::Tower,
        effect: spec_memo::Effect,
    ) {
        self.spec_memo
            .borrow_mut()
            .insert(site, hash, entered, returned, effect);
    }

    ///
    /// Bet-confirmation for the write-through keeps a call's subtree made
    /// (stage 1'): the subtree had a generic yield, so a block may have
    /// run outside the unit, writing the kept slots with nothing
    /// refreshing the raw homes. Re-widen every view the subtree kept:
    /// the boxed slot stores were emitted either way, so the slots are
    /// current and `S` is sound; the emitted refreshes go dead (their
    /// resolve keeps the store — it targets the owner's save area or
    /// spill slot, both dead once nothing reads the view).
    ///
    /// Not a view whose boxing the subtree *deferred* (stage 1'', the
    /// owner at `F(spill home)`): there the stores compiled into this unit
    /// wrote the home and nothing else, so the slot is the stale half and
    /// `S` would read whatever it held before (#2184 — `t = 0.0; m { |v| t
    /// += v }; t` answered `nil` once `m` handed a block of its own on). A
    /// block that leaves the unit and can reach the local ends the
    /// deferral where it leaves, boxing the home on that path
    /// (`AbstractState::unbox_to_S_for_outgoing_block`); a claim still
    /// deferred here is one no such block reached.
    ///
    // Reached when a specialized callee hands its own block on (`g(&b)`,
    // a generic `yield` in a block of the unit's root): the mark travels
    // up one frame per return, past the frames that block can reach.
    #[coverage(off)]
    pub(super) fn drain_kept_outer_views(&mut self, mark: usize, state: &mut AbstractState) {
        let current = self.stack_frame.len() - 1;
        for (pos, slot) in self.kept_outer_views.split_off(mark) {
            if pos > current {
                // The target frame was popped with its subtree; its state
                // died with it.
                continue;
            }
            let mode = if pos == current {
                Some(state.mode(slot))
            } else {
                state.outer_mode(current - pos, slot)
            };
            if matches!(mode, Some(LinkMode::F(fpr)) if fpr.0 >= crate::codegen::PHYS_FPR_POOL) {
                continue;
            }
            if pos == current {
                state.invalidate_innermost(slot);
            } else {
                // Through the logging widen: the no-return-path fallback
                // in `specialized_compile` replays the log delta onto its
                // entry-chain copies, which this drain would otherwise
                // bypass.
                self.widen_outer_at_pos(pos, slot);
                state.widen_outer_slot(current - pos, slot);
            }
        }
    }

    ///
    /// Resolve a `DynVarOffset::Hint` chain: the distance from the current
    /// frame's `rbp`/`x29` out to the target frame's, summed frame by
    /// frame. Used by [`Self::resolve_dyn_var_offsets`].
    ///
    /// Each frame in the chain contributes its local area
    /// (`total - PROLOGUE_OVERHEAD`) plus what an inlined callee consumes to
    /// establish a frame on top of it, and the caller adds the `extra` (the
    /// `FprSave` areas live at the call). Every frame kind reaches that one
    /// local area: it is what the `Init` prologue reserves, and what the
    /// loop-JIT entry pins `sp`/`rsp` to — see `emit_loop_jit_rsp_bump`,
    /// whose two producers would otherwise disagree by this unit's spill
    /// region.
    ///
    pub(super) fn resolve_specialized_id_chain(&self, ids: &[SpecializedId]) -> usize {
        ids.iter()
            .map(|id| self.frame_sizes_or_panic(*id).total)
            .sum()
    }

    fn frame_sizes_or_panic(&self, id: SpecializedId) -> FrameSizes {
        *self.specialized_frame_sizes.get(&id).unwrap_or_else(|| {
            panic!(
                "frame-size hint references {:?} but no frame sizes were recorded",
                id
            )
        })
    }

    ///
    /// Walk every `AsmIr` reachable from `asm_info` (the main inst
    /// stream, inline / outline bridges, and recursively the
    /// `specialized_methods`) and rewrite each
    /// `DynVarOffset::Hint(...)` into `DynVarOffset::Concrete(...)`
    /// using [`Self::specialized_frame_sizes`]. Must be called after
    /// every frame has been popped (so the size map is fully
    /// populated) and before `gen_machine_code` runs — code
    /// generation [`unwrap_concrete`s](DynVarOffset::unwrap_concrete)
    /// each hint and would panic otherwise.
    ///
    pub(super) fn resolve_dyn_var_offsets(&self, asm_info: &mut AsmInfo) {
        for (_, ir) in asm_info.iter_ir_mut() {
            for inst in ir.inst_iter_mut() {
                self.resolve_dyn_var_offset_in(inst);
            }
        }
        for (ir, _, _) in asm_info.iter_outline_bridges_mut() {
            for inst in ir.inst_iter_mut() {
                self.resolve_dyn_var_offset_in(inst);
            }
        }
        for (ir, _) in asm_info.iter_inline_bridges_mut() {
            for inst in ir.inst_iter_mut() {
                self.resolve_dyn_var_offset_in(inst);
            }
        }
        for SpecializeInfo { info, .. } in asm_info.iter_specialized_methods_mut() {
            self.resolve_dyn_var_offsets(info);
        }
    }

    fn resolve_dyn_var_offset_in(&self, inst: &mut AsmInst) {
        match inst {
            AsmInst::LoadDynVarSpecialized { offset, .. }
            | AsmInst::StoreDynVarSpecialized { offset, .. }
            | AsmInst::MethodRetSpecialized {
                rbp_offset: offset, ..
            }
            | AsmInst::BlockBreakSpecialized {
                rbp_offset: offset, ..
            } => {
                if let DynVarOffset::Hint { ids, extra } = offset {
                    let resolved = self.resolve_specialized_id_chain(ids) + *extra;
                    *offset = DynVarOffset::Concrete(resolved);
                }
            }
            AsmInst::SplicedExitToOuter {
                host,
                callee,
                expect,
                ..
            } => {
                for off in [host, callee, expect] {
                    if let DynVarOffset::Hint { ids, extra } = off {
                        let resolved = self.resolve_specialized_id_chain(ids) + *extra;
                        *off = DynVarOffset::Concrete(resolved);
                    }
                }
            }
            AsmInst::Init {
                prologue_offset, ..
            } => {
                if let PrologueOffset::Hint(id) = prologue_offset {
                    let sizes = self.frame_sizes_or_panic(*id);
                    // Reserve exactly what the VM's `init_method` reserves
                    // for the same iseq, plus this compile's spill region.
                    //
                    // The VM reserves the bytecode operand,
                    // `FnInitInfo::stack_offset * 16`. Note that this is
                    // *not* `ISeqInfo::stack_offset()`, which is the same
                    // expression plus a further 16 — so the VM's reservation
                    // is `base_stack_offset - PROLOGUE_OVERHEAD`, and adding
                    // the spill region (the rest of `total`) gives
                    // `total - PROLOGUE_OVERHEAD`.
                    let prologue_bytes = sizes.total - PROLOGUE_OVERHEAD;
                    *prologue_offset = PrologueOffset::Concrete(prologue_bytes);
                }
            }
            AsmInst::EnsureEnd {
                spliced_break,
                spliced_ret,
                ..
            } => {
                for arm in [spliced_break, spliced_ret].into_iter().flatten() {
                    let offs: Vec<&mut DynVarOffset> = match arm {
                        SplicedArm::Final { teardown } => vec![teardown],
                        SplicedArm::Hop { host, callee } => vec![host, callee],
                    };
                    for off in offs {
                        if let DynVarOffset::Hint { ids, extra } = off {
                            let resolved = self.resolve_specialized_id_chain(ids) + *extra;
                            *off = DynVarOffset::Concrete(resolved);
                        }
                    }
                }
            }
            AsmInst::BoxOuterHomeToDynVar {
                home,
                offset,
                reg,
                at_break,
            } => {
                if let DynVarOffset::Hint { ids, extra } = offset {
                    let resolved = self.resolve_specialized_id_chain(ids) + *extra;
                    *offset = DynVarOffset::Concrete(resolved);
                }
                if let OuterFprHome::Hint {
                    ids,
                    extra,
                    owner,
                    fpr,
                    ..
                } = home
                {
                    debug_assert!(fpr.0 >= crate::codegen::PHYS_FPR_POOL);
                    // Every box of a deferred home that made it into the
                    // unit's code ends a deferral under the owner's call
                    // (`NoDeferral`), but for a `break`'s, which the
                    // owner answers for when it resumes
                    // (`confirm_break_boxes`). Read here, off the code
                    // that is kept: a merge builds bridges it then
                    // throws away.
                    if !*at_break && let Some(&iseq) = self.specialized_iseqs.get(owner) {
                        self.deferral_cuts.borrow_mut().push((iseq, *reg));
                    }
                    let sigma = (self.resolve_specialized_id_chain(ids) + *extra) as i64;
                    let sizes = self.frame_sizes_or_panic(*owner);
                    **home = OuterFprHome::Concrete(Some(
                        sigma
                            - (sizes.base as i64 - 24
                                + 8 * (fpr.0 - crate::codegen::PHYS_FPR_POOL) as i64),
                    ));
                }
            }
            AsmInst::StoreOuterFprHomeF { home, .. }
            | AsmInst::LoadOuterFprHomeF { home, .. }
            | AsmInst::GuardFloatToOuterHomeF { home, .. } => {
                if let OuterFprHome::Hint {
                    ids,
                    extra,
                    owner,
                    callee,
                    fpr,
                    windowed,
                } = home
                {
                    let sigma = (self.resolve_specialized_id_chain(ids) + *extra) as i64;
                    let disp = if fpr.0 < crate::codegen::PHYS_FPR_POOL {
                        // Pool-resident: the home is the owner's call-site
                        // save slot — present only if the emitted save still
                        // covers the fpr (a later widen may have shrunk the
                        // set; the refresh is then dead and elided).
                        match self.call_site_fpr_saves.get(callee) {
                            Some(using) if using[fpr.0] => {
                                let rank = using[..fpr.0].count_ones() as i64;
                                // The stack pointer the owner's call saved
                                // below: the bottom of its native frame, or
                                // for a frameless owner the bottom of the
                                // frame it runs in, less every frameless
                                // call's save on the way to the owner.
                                let (frame, sigma, saves) = match windowed {
                                    None => (*owner, sigma, 0),
                                    Some(w) => (
                                        w.framed,
                                        sigma + w.deltas as i64,
                                        w.windows
                                            .iter()
                                            .map(|id| {
                                                self.call_site_fpr_saves
                                                    .get(id)
                                                    .map_or(0, |u| u.offset() as i64)
                                            })
                                            .sum::<i64>(),
                                    ),
                                };
                                let sizes = self.frame_sizes_or_panic(frame);
                                Some(
                                    sigma
                                        - (sizes.total as i64 - PROLOGUE_OVERHEAD as i64)
                                        - saves
                                        - using.offset() as i64
                                        + 8 * rank,
                                )
                            }
                            _ => None,
                        }
                    } else {
                        // Spilled: the home is the owner's own spill slot,
                        // valid regardless of the save set.
                        let sizes = self.frame_sizes_or_panic(*owner);
                        Some(
                            sigma
                                - (sizes.base as i64 - 24
                                    + 8 * (fpr.0 - crate::codegen::PHYS_FPR_POOL) as i64),
                        )
                    };
                    **home = OuterFprHome::Concrete(disp);
                }
            }
            AsmInst::LoopJitRspBump { offset } => {
                if let LoopRspOffset::Hint(id) = offset {
                    let sizes = self.frame_sizes_or_panic(*id);
                    // The depth to pin `rsp`/`sp` to, not a delta: the
                    // frame this body runs in may have been built by
                    // either producer, and only one of them reserved
                    // this unit's spill region (see
                    // `Codegen::emit_loop_jit_rsp_bump`). Both reach the
                    // same local area, which is the one rule
                    // `resolve_specialized_id_chain` relies on.
                    debug_assert!(sizes.total >= PROLOGUE_OVERHEAD);
                    *offset = LoopRspOffset::Concrete(sizes.total - PROLOGUE_OVERHEAD);
                }
            }
            _ => {}
        }
    }

    ///
    /// Hint-form chain of [`SpecializedId`]s between the method
    /// caller and the current frame. Returns `(ids, extra)` where
    /// `extra` is the live `stack_offset - base_stack_offset` sum
    /// captured at AsmIr emission time — see
    /// [`Self::outer_specialized_ids`] for the rationale.
    ///
    pub(super) fn method_caller_specialized_ids(&self) -> Option<(Vec<SpecializedId>, usize)> {
        // Method specialization is lowered on both arches now, so the caller
        // chain is encoded for `MethodRetSpecialized` on aarch64 too — as is
        // block inlining, see `iter_caller_specialized_ids`.
        //
        // The chain starts at the HOME method frame itself, so the home may
        // sit anywhere in the unit — including the compile root. The
        // teardown (`method_return_specialized`: `lea rbp += Σ; leave; ret`)
        // only needs the frames between the current frame and the home; the
        // final `ret` returns from the home to its *dynamic* caller, whose
        // post-call frame pop is rbp-derived and therefore correct no matter
        // how many inlined frames were flown over. Requiring the home's
        // caller to be in-unit (the previous form) sent every root-homed
        // non-local return down the runtime `err_method_return` unwind —
        // which, with side-exit escalation unconditional, ran a chain-deopt
        // walk per `return` (the `throw` benchmark: one walk per call).
        let home = {
            let (_, dist) = self.current_method_frame()?;
            self.stack_frame.len() - 1 - dist
        };
        let begin = home;
        let end = self.stack_frame.len() - 1;
        if self.check_exception_handler(begin, end) {
            return None;
        }
        let chain = &self.stack_frame[begin..end];
        let ids = chain.iter().map(|f| f.specialized_id).collect();
        let extra = chain
            .iter()
            .map(|f| f.stack_offset - f.base_stack_offset)
            .sum();
        Some((ids, extra))
    }

    ///
    /// Hint-form chain of [`SpecializedId`]s between the iter caller
    /// and the current frame. Returns `(ids, extra)` — see
    /// [`Self::method_caller_specialized_ids`].
    ///
    ///
    /// Whether the frame a `MethodRet` / `BlockBreak` of the current frame
    /// exits to is part of this compilation unit — and so certainly on the
    /// stack while this code runs, making the exit valid (`CheckExit`,
    /// issue #1801).
    ///
    pub(super) fn nonlocal_exit_target_in_unit(&self, kind: NonlocalExitKind) -> bool {
        match kind {
            NonlocalExitKind::MethodRet => self.current_method_frame().is_some(),
            NonlocalExitKind::BlockBreak => self.iter_caller_pos().is_some(),
        }
    }

    pub(super) fn iter_caller_specialized_ids(&self) -> Option<(Vec<SpecializedId>, usize)> {
        // Block inlining is lowered on aarch64 now, so `break` out of an inlined
        // block can encode its caller chain for `BlockBreakSpecialized` too.
        let caller = self.iter_caller_pos()?;
        let begin = caller + 1;
        let end = self.stack_frame.len() - 1;
        if self.check_exception_handler(begin, end) {
            return None;
        }
        let chain = &self.stack_frame[begin..end];
        let ids = chain.iter().map(|f| f.specialized_id).collect();
        let extra = chain
            .iter()
            .map(|f| f.stack_offset - f.base_stack_offset)
            .sum();
        Some((ids, extra))
    }

    pub(super) fn get_pc(&self, i: BcIndex) -> BytecodePtr {
        self.iseq().get_pc(i)
    }

    pub(super) fn jit_type(&self) -> &JitType {
        &self.current_frame().jit_type
    }

    pub(super) fn is_specialized(&self) -> bool {
        matches!(self.jit_type(), JitType::Specialized { .. })
    }

    ///
    /// Get a number of non-temp registers. (includes arguments and local variables, not self)
    ///
    pub(super) fn local_num(&self) -> usize {
        self.iseq().local_num()
    }

    pub(super) fn locals(&self) -> std::ops::Range<SlotId> {
        SlotId(1)..SlotId(self.local_num() as u16 + 1)
    }

    pub(super) fn args(&self) -> std::ops::Range<SlotId> {
        SlotId(1)..SlotId(self.store[self.func_id()].params().total_args() as u16 + 1)
    }

    ///
    /// Get a number of slots. (including `self`, arguments, local variables, and temp registers)
    ///
    pub(super) fn total_reg_num(&self) -> usize {
        self.iseq().total_reg_num()
    }

    /// The refinement set the frame being compiled resolves under: its
    /// own, whatever frame it is inlined into (see
    /// [`JitStackFrame::refinements`]).
    pub(crate) fn refinements(&self) -> RefinementSetId {
        self.current_frame().refinements
    }

    ///
    /// The scope a pure `==` / `!=` helper called from the body being
    /// compiled has to answer for (`executor::op::PureScope`), `None`
    /// when no helper can.
    ///
    /// A helper that resolves an operator at run time asks the nearest
    /// control frame which refinements are active and whether it is the
    /// Ruby-written core (`Executor::site_refinements`,
    /// `Executor::dispatch_redefined_op`). A frameless body has no
    /// control frame, so that walk answers for the frame *hosting* it —
    /// right only while the two were written under the same set, on the
    /// same side of the core's boundary. Where they were not (a callee
    /// inlined across a `using`, a user's block run inside `Array#each`)
    /// the helper is told instead, in the one case that needs no frame to
    /// describe: user code with no refinement active. Any other body
    /// gets no helper, and with it a frame of its own.
    ///
    pub(super) fn pure_eq_scope(&self) -> Option<crate::executor::op::PureScope> {
        use crate::executor::op::PureScope;
        let internal = |frame: &JitStackFrame| {
            self.store[self.store[frame.iseq_id].func_id()]
                .meta()
                .is_internal_builtin()
        };
        let cur = self.current_frame();
        let host = self.stack_frame.iter().rev().find(|frame| !frame.frameless);
        if host.is_none_or(|host| {
            host.refinements == cur.refinements && internal(host) == internal(cur)
        }) {
            Some(PureScope::Frame)
        } else if !internal(cur) && cur.refinements.is_empty() {
            Some(PureScope::Plain)
        } else {
            None
        }
    }

    pub(crate) fn class_version(&self) -> u32 {
        self.class_version
    }

    pub(crate) fn const_version(&self) -> u64 {
        self.const_version
    }

    /// See the `same_target_classes` field: the class set the current
    /// call's membership guard admits, while its inline generators run.
    pub(crate) fn same_target_classes(&self) -> Option<&[CachedClass]> {
        self.same_target_classes.as_deref()
    }

    pub(super) fn set_same_target_classes(&mut self, classes: Option<Box<[CachedClass]>>) {
        self.same_target_classes = classes;
    }

    /// Install the conditional branch that consumes the current
    /// instruction's result (see [`CondBrSink`]), returning what was there
    /// before. The producer's arm brackets its lowering with two calls, so
    /// nothing of an enclosing instruction's sink survives into — or leaks
    /// out of — a nested compile.
    pub(super) fn swap_cond_sink(&mut self, sink: Option<CondBrSink>) -> Option<CondBrSink> {
        std::mem::replace(&mut self.cond.sink, sink)
    }

    /// The installed sink, if it consumes `dst` in the frame being compiled.
    pub(super) fn cond_sink_for(&self, dst: Option<SlotId>) -> Option<CondBrSink> {
        let sink = self.cond.sink?;
        (Some(sink.cond) == dst && sink.depth == self.stack_frame_len()).then_some(sink)
    }

    /// The inline generators' half of the flags protocol: `Some(dst)` when
    /// the result the generator is about to produce in `dst` is consumed
    /// only by the conditional branch that follows. Such a generator may
    /// leave its answer in the condition flags (emitting nothing that
    /// touches them afterwards) and report them with
    /// [`set_cond_flags`](Self::set_cond_flags) instead of materializing a
    /// boolean; it is free to ignore the offer and produce the value as
    /// usual.
    pub(crate) fn wants_cond_flags(&self, dst: Option<SlotId>) -> Option<SlotId> {
        self.cond_sink_for(dst).map(|sink| sink.cond)
    }

    /// Report that the condition flags now hold the truth value of `slot`
    /// (which [`wants_cond_flags`](Self::wants_cond_flags) offered).
    pub(crate) fn set_cond_flags(&self, slot: SlotId, flags: CondFlags) {
        self.set_cond_flags_narrowing(slot, flags, None);
    }

    /// [`set_cond_flags`](Self::set_cond_flags), plus what the branch on
    /// the flags proves about another slot (see [`FlagsNarrow`]).
    pub(crate) fn set_cond_flags_narrowing(
        &self,
        slot: SlotId,
        flags: CondFlags,
        narrow: Option<FlagsNarrow>,
    ) {
        debug_assert_eq!(self.wants_cond_flags(Some(slot)), Some(slot));
        self.cond.flags.set(Some(PendingFlags {
            slot,
            flags,
            depth: self.stack_frame_len(),
            narrow,
            int_cmp: None,
        }));
    }

    /// [`set_cond_flags`](Self::set_cond_flags) for a fixnum compare: the
    /// branch narrows the operands' value ranges (`IntRange`) on each side.
    pub(crate) fn set_cond_flags_int_cmp(&self, slot: SlotId, flags: CondFlags, ops: CmpOperands) {
        debug_assert_eq!(self.wants_cond_flags(Some(slot)), Some(slot));
        self.cond.flags.set(Some(PendingFlags {
            slot,
            flags,
            depth: self.stack_frame_len(),
            narrow: None,
            int_cmp: Some(ops),
        }));
    }

    /// [`set_cond_flags`](Self::set_cond_flags) for a class predicate on
    /// `recv` lowered under a membership guard: the branch narrows `recv`
    /// to the join of the classes answering `true` on its true side and of
    /// those answering `false` on the other.
    pub(crate) fn set_cond_flags_class_split(
        &self,
        slot: SlotId,
        flags: CondFlags,
        recv: SlotId,
        when_true: &[CachedClass],
        when_false: &[CachedClass],
    ) {
        self.set_cond_flags_narrowing(
            slot,
            flags,
            Some(FlagsNarrow {
                slot: recv,
                when_true: Guarded::from_cached_set(when_true),
                when_false: Guarded::from_cached_set(when_false),
            }),
        );
    }

    /// Record that this unit's code assumes `class`'s instances answer
    /// `is_a?(target)` with `answer` (see `crate::ancestry`).
    pub(crate) fn assume_ancestry(&self, class: ClassId, target: ClassId, answer: bool) {
        let dep = crate::ancestry::AncestryDep {
            class,
            target,
            answer,
        };
        let mut deps = self.deps.ancestry_deps.borrow_mut();
        if !deps.contains(&dep) {
            deps.push(dep);
        }
    }

    /// Record that this unit's code assumes `name` resolves to `func_id`
    /// on `class` (`None`: no such method), a question the class-version
    /// salvage re-asks like a call site's own resolution.
    pub(crate) fn assume_resolution(
        &self,
        class: CachedClass,
        name: IdentId,
        func_id: Option<FuncId>,
    ) {
        self.assume_resolution_under(class, name, self.refinements(), func_id);
    }

    /// Whether no instance of any of *classes* converts with *name*
    /// (`to_ary`, `to_str`, ..: `Store::no_conversion`), recorded as this
    /// unit's assumption when so: the four resolutions the answer rests
    /// on, which the class-version salvage re-asks. The caller emits the
    /// class-version guard. `false` (nothing recorded) for a class that
    /// may convert, and for a synthetic class tag, which has no module
    /// to ask.
    pub(crate) fn assume_no_conversion(&self, classes: &[ClassId], name: IdentId) -> bool {
        let version = self.class_version();
        if !classes.iter().all(|c| {
            self.store[*c].try_get_module().is_some() && self.store.no_conversion(*c, name, version)
        }) {
            return false;
        }
        for c in classes {
            for (m, fid) in self.store.no_conversion_facts(*c, name, version) {
                self.assume_funcall_resolution(CachedClass::from_class(*c), m, fid);
            }
        }
        true
    }

    /// Do `initialize_copy`, `initialize_dup` and `initialize_clone` of
    /// *class* do nothing to a fresh shallow copy
    /// (`Store::uses_default_copy_hooks`)? A `true` is an assumption of
    /// this unit: the inlined `Array#dup` / `#clone` run no hook, so the
    /// three resolutions are recorded and a hook defined later retires
    /// the code.
    pub(crate) fn assume_default_copy_hooks(&self, class: ClassId) -> bool {
        let version = self.class_version();
        if !self.store.uses_default_copy_hooks(class, version) {
            return false;
        }
        for (m, fid) in self.store.copy_hook_facts(class, version) {
            self.assume_funcall_resolution(CachedClass::from_class(class), m, fid);
        }
        true
    }

    /// [`assume_resolution`](Self::assume_resolution) for a method C code
    /// calls with `rb_funcall`: resolved with no refinement active,
    /// whatever this unit's scope activated.
    pub(crate) fn assume_funcall_resolution(
        &self,
        class: CachedClass,
        name: IdentId,
        func_id: Option<FuncId>,
    ) {
        self.assume_resolution_under(class, name, RefinementSetId::EMPTY, func_id);
    }

    /// [`assume_funcall_resolution`](Self::assume_funcall_resolution) where
    /// the visibility of the method matters too (`respond_to?`).
    pub(crate) fn assume_funcall_method(
        &self,
        class: CachedClass,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
    ) {
        self.assume_entry(InlineCacheEntry {
            recv_class: class,
            name: Some(name),
            refinements: RefinementSetId::EMPTY,
            func_id: Some(func_id),
            super_of: None,
            visibility: Some(visibility),
            // The method's own, whoever asks.
            caller: None,
        });
    }

    /// Record that this unit's code assumes a call of `name` with a
    /// receiver of `class` calls `func_id`, which has `visibility` for the
    /// frame the call is in.
    pub(super) fn assume_call(
        &self,
        class: CachedClass,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
    ) {
        self.assume_entry(InlineCacheEntry {
            recv_class: class,
            name: Some(name),
            refinements: self.refinements(),
            func_id: Some(func_id),
            super_of: None,
            visibility: Some(visibility),
            caller: Some(self.self_class()),
        });
    }

    fn assume_resolution_under(
        &self,
        class: CachedClass,
        name: IdentId,
        refinements: RefinementSetId,
        func_id: Option<FuncId>,
    ) {
        let entry = InlineCacheEntry {
            recv_class: class,
            name: Some(name),
            refinements,
            func_id,
            super_of: None,
            visibility: None,
            caller: None,
        };
        self.assume_entry(entry);
    }

    fn assume_entry(&self, entry: InlineCacheEntry) {
        let mut extra = self.deps.inline_cache_extra.borrow_mut();
        if !extra.contains(&entry) {
            extra.push(entry);
        }
    }

    /// Take the flags left for `slot` in the frame being compiled, if any,
    /// with the narrowing the branch on them establishes.
    pub(super) fn take_cond_flags(
        &self,
        slot: SlotId,
    ) -> Option<(CondFlags, Option<FlagsNarrow>, Option<CmpOperands>)> {
        let pending = self
            .cond
            .flags
            .get()
            .filter(|p| p.slot == slot && p.depth == self.stack_frame_len())?;
        self.cond.flags.set(None);
        Some((pending.flags, pending.narrow, pending.int_cmp))
    }

    /// Whether flags are pending in the frame being compiled.
    pub(super) fn cond_flags_pending(&self) -> bool {
        self.cond
            .flags
            .get()
            .is_some_and(|p| p.depth == self.stack_frame_len())
    }

    /// Clear pending flags: a generator that left them and then declined
    /// (its code was rolled back with them).
    pub(super) fn clear_cond_flags(&self) {
        self.cond.flags.set(None);
    }

    /// Forget whatever a producer left for its branch — flags or the per-arm
    /// mark — when its code was rolled back or its block ended before the
    /// branch. Nothing else can be pending then: a producer runs only right
    /// after the previous one's branch consumed its results.
    pub(super) fn discard_cond_results(&mut self) {
        self.clear_cond_flags();
        self.cond.done = None;
    }

    pub(super) fn set_condbr_done(&mut self, pos: BcIndex) {
        self.cond.done = Some((pos, self.stack_frame_len()));
    }

    /// Whether the `CondBr` at `pos` was already emitted by the dispatch
    /// that produced its operand; consumes the mark.
    pub(super) fn take_condbr_done(&mut self, pos: BcIndex) -> bool {
        if self.cond.done == Some((pos, self.stack_frame_len())) {
            self.cond.done = None;
            true
        } else {
            false
        }
    }

    /// Whether a `CondBr` mark is pending in the frame being compiled.
    pub(super) fn condbr_done_pending(&self) -> bool {
        self.cond
            .done
            .is_some_and(|(_, depth)| depth == self.stack_frame_len())
    }

    pub(super) fn specialize_level(&self) -> usize {
        self.current_frame().specialize_level
    }

    ///
    /// K1: the keyword-deferral record of this frame, if it is a
    /// specialized pure forwarding trampoline (`def f(...) = g(...)`,
    /// `Store::forwarding_trampoline_rest`) entered through a simple,
    /// splat-free call site. The caller's literal keywords are then not
    /// built into `f`'s `**kwrest` Hash when every forwarding consume of
    /// the frame routes them straight from the caller's kw window
    /// (`kw_forward_route`); the record names that window. `src` is the
    /// caller call site's kw base in the caller's register numbering,
    /// read via the saved caller frame pointer.
    ///
    /// The positional half (`f`'s rest `Array`) takes no record: it is
    /// an elided object handed over by `LinkMode::from_caller`
    /// (`VirtualSrc::CallerSlots`), consumed or materialized by `f`'s
    /// own body.
    ///
    ///
    /// The `**kwrest` table of this frame, if it is a specialized callee
    /// with a `**kwrest` parameter entered through a call site whose
    /// keywords are all literal: `(the kwrest local, [(name, the caller's
    /// slot of its value)])` for the keywords the callee declares no
    /// parameter for, in source order.
    ///
    pub(super) fn caller_kw_table(&self) -> Option<(SlotId, Box<[(IdentId, SlotId)]>)> {
        if !self.is_specialized() {
            return None;
        }
        let fid = self.func_id();
        let kwrest = self.store[fid].kw_rest()?;
        let cid = self.method_caller_callsite()?;
        let cs = &self.store[cid];
        if !cs.hash_splat_pos().is_empty() {
            return None;
        }
        let names = self.store[fid].kw_names();
        let table = cs
            .kw_args()
            .iter()
            .filter(|(name, _)| !names.contains(name))
            .map(|(name, offset)| (*name, cs.kw_pos + *offset))
            .collect();
        Some((kwrest, table))
    }

    pub(super) fn forward_kw_deferral(&self) -> Option<DeferredForward> {
        if !self.is_specialized() {
            return None;
        }
        let fid = self.func_id();
        self.store.forwarding_trampoline_rest(fid)?;
        let cid = self.method_caller_callsite()?;
        if !self.store.is_simple_call(fid, cid) {
            return None;
        }
        let cs = &self.store[cid];
        // Literal keywords at the caller are recorded as (f's `**kwrest`
        // local, the caller's kw base, the names in slot order) and
        // either source-routed into the forwarded callee's declared kw
        // params by the consume or vetoed as a whole (`kw_vetoed`). A
        // `**hash` splat stays on the generic path: its keys are dynamic.
        if !cs.hash_splat_pos().is_empty() || cs.block_arg.is_some() {
            return None;
        }
        let kw = if cs.kw_args().is_empty() {
            None
        } else {
            // `def f(...)` always declares `**kwrest`.
            let kwrest_local = self.store[fid].kw_rest()?;
            // kw_args maps name -> offset from kw_pos; record names in
            // offset order so `names[i]` lives at `kw_pos + i`. Sized by
            // the window, not by the entry count: a key written twice
            // holds two registers but one entry, and the register its
            // earlier mention holds keeps the empty name, which
            // `kw_forward_route` refuses to route (the call then takes
            // the generic path).
            let mut names = vec![IdentId::get_id(""); cs.kw_len()];
            for (name, i) in cs.kw_args() {
                names[*i] = *name;
            }
            Some((kwrest_local, cs.kw_pos, names.into_boxed_slice()))
        };
        Some(DeferredForward { kw })
    }

    pub(super) fn position(&self) -> Option<BytecodePtr> {
        match &self.jit_type() {
            JitType::Loop(pos) => Some(*pos),
            _ => None,
        }
    }
    pub(super) fn is_loop(&self) -> bool {
        matches!(self.jit_type(), JitType::Loop(_))
    }

    /// Whether `bc_pos` sits in the basic block holding this loop
    /// compile's terminating `loop_end` (the structural pair of
    /// `position()`'s `loop_start`). The nesting counter alone cannot
    /// detect the region end: an inner loop's `loop_end` swallowed by
    /// dead code (e.g. behind an unconditional deopt on a
    /// never-profiled path) leaves the counter high, and counting alone
    /// would let the compile run off the end of the region without
    /// emitting the exit bridge.
    pub(super) fn is_loop_region_end(&self, bc_pos: BcIndex) -> bool {
        let Some(pc) = self.position() else {
            return false;
        };
        let iseq = self.iseq();
        let start_pos = iseq.get_pc_index(Some(pc));
        let bb_begin = iseq.bb_info.get_bb_id(start_pos);
        let (_, bb_end) = iseq.bb_info.is_loop_begin(bb_begin).unwrap();
        iseq.bb_info.get_bb_id(bc_pos) == bb_end
    }

    pub(super) fn get_bb_label(&self, bb: BasicBlockId) -> JitLabel {
        self.current_frame().get_bb_label(bb)
    }

    ///
    /// Create a new *JitLabel*.
    ///
    pub(super) fn label(&mut self) -> JitLabel {
        self.current_frame_mut().label()
    }

    pub(super) fn loop_info(
        &self,
        entry_bb: BasicBlockId,
    ) -> Option<&(Liveness, Option<AbstractState>)> {
        self.current_frame().cfg.loop_info.get(&entry_bb)
    }

    pub(super) fn loop_backedge(&self, entry_bb: BasicBlockId) -> Option<&AbstractState> {
        self.current_frame()
            .cfg
            .loop_info
            .get(&entry_bb)
            .and_then(|(_, be)| be.as_ref())
    }

    ///
    /// Remove (and return) what the back-edge fixpoints recorded for the
    /// loop heads in `loop_start..=loop_end`, so that the next fixpoint of
    /// that loop starts from scratch rather than from the recorded back
    /// edges (`JitContext::analyse_loop_head`).
    ///
    pub(super) fn take_loop_infos(
        &mut self,
        loop_start: BasicBlockId,
        loop_end: BasicBlockId,
    ) -> SavedLoopInfos {
        let heads: Vec<BasicBlockId> = self
            .iseq()
            .bb_info
            .loops_within(loop_start, loop_end)
            .into_iter()
            .map(|(begin, _)| begin)
            .collect();
        let frame = self.current_frame_mut();
        let infos = heads
            .into_iter()
            .filter_map(|head| frame.cfg.loop_info.shift_remove(&head).map(|i| (head, i)))
            .collect();
        let outer_reads = frame
            .cfg
            .loop_outer_reads
            .remove(&loop_start)
            .map(|r| (loop_start, r));
        SavedLoopInfos { infos, outer_reads }
    }

    /// Put back what `take_loop_infos` removed.
    pub(super) fn restore_loop_infos(&mut self, saved: SavedLoopInfos) {
        let frame = self.current_frame_mut();
        for (head, info) in saved.infos {
            frame.cfg.loop_info.insert(head, info);
        }
        if let Some((head, r)) = saved.outer_reads {
            frame.cfg.loop_outer_reads.insert(head, r);
        }
    }

    pub(super) fn add_loop_info(
        &mut self,
        entry_bb: BasicBlockId,
        liveness: Liveness,
        backedge: Option<AbstractState>,
    ) {
        self.current_frame_mut()
            .cfg
            .loop_info
            .insert(entry_bb, (liveness, backedge));
    }

    pub(super) fn loop_count(&self) -> usize {
        self.current_frame().cfg.loop_count
    }

    pub(super) fn inc_loop_count(&mut self) {
        self.current_frame_mut().cfg.loop_count += 1;
    }

    pub(super) fn dec_loop_count(&mut self) {
        self.current_frame_mut().cfg.loop_count -= 1;
    }

    pub(super) fn branch_continue(
        &mut self,
        bb_begin: BasicBlockId,
        state: AbstractState,
        facts: EdgeFacts,
    ) {
        self.current_frame_mut().cfg.branch_map.insert(
            bb_begin,
            smallvec::smallvec![BranchEntry {
                src_bb: None,
                state,
                mode: BranchMode::Continue,
                ivar_base: facts.ivar_base,
                self_unfrozen: facts.self_unfrozen,
                window_self: facts.window_self,
            }],
        );
    }

    pub(super) fn remove_branch(&mut self, bb: BasicBlockId) -> Option<BranchEntries> {
        self.current_frame_mut().cfg.branch_map.remove(&bb)
    }

    pub(super) fn remove_backedge(&mut self, bb: BasicBlockId) -> Option<Vec<FrameRef>> {
        self.current_frame_mut().cfg.backedge_map.remove(&bb)
    }

    pub(super) fn detach_branch_map(&mut self) -> HashMap<BasicBlockId, BranchEntries> {
        std::mem::take(&mut self.current_frame_mut().cfg.branch_map)
    }

    fn branch(
        &mut self,
        src_bb: BasicBlockId,
        dest_bb: BasicBlockId,
        state: AbstractState,
        mode: BranchMode,
        facts: EdgeFacts,
    ) {
        self.current_frame_mut()
            .cfg
            .branch_map
            .entry(dest_bb)
            .or_default()
            .push(BranchEntry {
                src_bb: Some(src_bb),
                state,
                mode,
                ivar_base: facts.ivar_base,
                self_unfrozen: facts.self_unfrozen,
                window_self: facts.window_self,
            });
    }

    ///
    /// Add new branch from *src_idx* to *dest* with `state`. *ivar_base*:
    /// [`SELF_IVAR_BASE`](super::asmir::SELF_IVAR_BASE) holds `self`'s
    /// heap ivar buffer at the instruction that branches to *dest*.
    ///
    pub(super) fn new_side_branch(
        &mut self,
        src_idx: BcIndex,
        dest_bb: BasicBlockId,
        mut state: AbstractState,
        dest: JitLabel,
        facts: EdgeFacts,
    ) {
        state.clear_above_next_sp();
        let src_bb = self.iseq().bb_info.get_bb_id(src_idx);
        #[cfg(feature = "jit-debug")]
        eprintln!(
            "   new_side branch: {src_idx}->{dest_bb:?} {:?}",
            state.slot_state()
        );
        self.branch(src_bb, dest_bb, state, BranchMode::Side { dest }, facts);
    }

    ///
    /// Add new branch from *src_idx* to *dest* with `state`.
    ///
    pub(super) fn new_branch(
        &mut self,
        bc_pos: BcIndex,
        dest_bb: BasicBlockId,
        mut state: AbstractState,
        facts: EdgeFacts,
    ) {
        state.clear_above_next_sp();
        let src_bb = self.iseq().bb_info.get_bb_id(bc_pos);
        #[cfg(feature = "jit-debug")]
        eprintln!(
            "   new_branch: {bc_pos}->{dest_bb:?} {:?}",
            state.slot_state()
        );
        self.branch(src_bb, dest_bb, state, BranchMode::Branch, facts);
    }

    ///
    /// Add new continuation branch from *src_idx* to *dest* with `state`.
    ///
    pub(super) fn new_continue(
        &mut self,
        src_idx: BcIndex,
        dest_bb: BasicBlockId,
        mut state: AbstractState,
        facts: EdgeFacts,
    ) {
        state.clear_above_next_sp();
        let src_bb = self.iseq().bb_info.get_bb_id(src_idx);
        #[cfg(feature = "jit-debug")]
        eprintln!(
            "   new_continue: {src_idx}->{dest_bb:?} {:?}",
            state.slot_state()
        );
        self.branch(src_bb, dest_bb, state, BranchMode::Continue, facts);
    }

    ///
    /// Add new backward branch from *src_idx* to *dest* with `state`.
    ///
    pub(super) fn new_backedge(&mut self, target: Vec<FrameRef>, bb_pos: BasicBlockId) {
        #[cfg(feature = "jit-debug")]
        eprintln!("   new_backedge:{bb_pos:?} {target:?}");
        self.current_frame_mut()
            .cfg
            .backedge_map
            .insert(bb_pos, target);
    }

    ///
    /// Add new return branch with `state`.
    ///
    pub(super) fn new_return(&mut self, ret: ReturnState) {
        if let Some(pos) = self.caller_pos() {
            #[cfg(feature = "jit-debug")]
            eprintln!("   new_return:{:?}", ret);
            self.push_return_context(pos, ret);
        }
    }

    ///
    /// The id chain + live bump for addressing the frame at stack
    /// position *pos* from the just-popped callee's frame pointer: every
    /// frame from *pos* through the caller inclusive. Must run while the
    /// caller's call-site bump (`stack_offset += using`) is still
    /// applied, i.e. before `specialized_compile` restores it.
    ///
    /// The links are those of [`Self::specialized_ids_at_pos`]: a
    /// frameless frame — the callee itself (*callee_frameless*) or one in
    /// between — runs in a window of its caller's frame, not below it.
    /// Counting the caller's whole frame for a frameless callee sent the
    /// write of a surrendered literal past the owner's frame, into the
    /// frame of the unit's caller.
    ///
    fn ids_spanning_from_callee(
        &self,
        pos: usize,
        callee_frameless: bool,
    ) -> (Vec<SpecializedId>, usize) {
        let mut ids = vec![];
        let mut extra = 0;
        for (i, f) in self.stack_frame[pos..].iter().enumerate() {
            let frameless = match self.stack_frame.get(pos + i + 1) {
                Some(below) => below.asm_info.frameless,
                None => callee_frameless,
            };
            if frameless {
                extra += f.base_stack_offset;
            } else {
                ids.push(f.specialized_id);
                extra += f.stack_offset - f.base_stack_offset;
            }
        }
        (ids, extra)
    }

    ///
    /// Join unification: the caller's continuation is a merge point and
    /// the callee's plain returns are its incoming edges. Compute the
    /// join of the return-path chains, and emit one outline segment per
    /// edge — the bridge reconciling that path with the join (a
    /// surrendered kept-`C` claim owes its deferred literal write here,
    /// chain-addressed into the owner's slot), then the value load and
    /// the `ret`. Returns the join, which is what the caller resumes
    /// from. `None` when the callee has no plain return path (the
    /// compiled continuation is unreachable; the caller falls back to
    /// the parked rebuild as a conservative placeholder).
    ///
    /// Runs after the callee frame is popped but before the caller's
    /// call-site stack bump is restored (the segments' chain addressing
    /// captures the live bump, like every other dynvar hint emitted
    /// under the call).
    ///
    ///
    /// Per-level chain addressing for the bridge-time stage-1'' surrender
    /// writes ([`AbstractFrame::bridge_at`]'s deferred-`F` demotion arms):
    /// for every suspended level, the specialized-id chain that addresses
    /// its frame from the innermost, plus its unit id (the spill-home
    /// owner). `None` for the innermost frame (its own bridges box
    /// through the ordinary own-frame arms).
    ///
    pub(super) fn chain_surrender_table(&self) -> crate::codegen::jitgen::state::ChainSurrender {
        if !self.codegen_mode() {
            return crate::codegen::jitgen::state::ChainSurrender {
                per_level: vec![],
                analysis: true,
            };
        }
        let len = self.stack_frame.len();
        let per_level = (0..len)
            .map(|level| {
                if level + 1 >= len {
                    return None;
                }
                let (ids, extra) = self.specialized_ids_at_pos(level);
                Some((ids, extra, self.stack_frame[level].specialized_id))
            })
            .collect();
        crate::codegen::jitgen::state::ChainSurrender {
            per_level,
            analysis: false,
        }
    }

    ///
    /// Whether this specialized body may hand its return value to the
    /// call site as a raw f64 instead of boxing it (`AsmInst::FloatRetStore`).
    ///
    /// Three things have to hold, and each is load-bearing.
    ///
    /// * Every return edge already holds the value in an fpr. A boxed
    ///   `S(Float)` would have to be unboxed here to be re-boxed at the
    ///   call site, which is the round trip this exists to remove.
    /// * No path returns out of this frame with a boxed `rax` of its own
    ///   (`has_boxed_return`): the convention is per frame, and the call
    ///   site cannot tell the two kinds of return apart.
    /// * The iseq carries no exception handler. `AsmInst::Ret` then emits
    ///   the parked-deferral check (see `emit_ret`), whose call clobbers
    ///   the register the value travels in.
    ///
    fn float_return_ok(&self, frame: &JitStackFrame, edges: &[ReturnEdge]) -> bool {
        !frame.has_boxed_return
            && !self.store[frame.iseq_id].has_exception_handler()
            && edges
                .iter()
                .all(|e| float_ret_src(e.inner.mode(e.ret_slot)).is_some())
    }

    ///
    /// Does the call site a plain `Ret` of *callee* resumes discard the
    /// result, so that an elided object returned there can be dropped
    /// (`doc/escape_analysis.md` §8)? The frame is a method's (a block's
    /// return resumes a `yield`), rescues nothing (the return context
    /// would be tainted), cannot capture the frames (`binding`), and the
    /// call site passes no block and has no destination.
    ///
    fn return_discarded_of(&self, callee: &JitStackFrame, pos: usize) -> bool {
        if callee.outer.is_some() {
            return false;
        }
        let iseq = &self.store[callee.iseq_id];
        if iseq.has_exception_handler()
            || self.store[iseq.func_id()].possibly_capture_without_block()
        {
            return false;
        }
        self.stack_frame[pos].callid.is_some_and(|callid| {
            let cs = &self.store[callid];
            cs.block_fid.is_none() && cs.block_arg.is_none() && cs.dst.is_none()
        })
    }

    ///
    /// Does the call site the frame being compiled returns to discard the
    /// result? Then a plain `Ret` of an elided object drops it: the
    /// segment returns `nil` in its place, and the allocation never
    /// happens (`doc/escape_analysis.md` §8).
    ///
    pub(super) fn return_discarded(&self) -> bool {
        self.caller_pos()
            .is_some_and(|pos| self.return_discarded_of(self.current_frame(), pos))
    }

    ///
    /// Does the `yield` that runs *callee*, a block compiled frameless,
    /// drop its value? Then no return path of the block loads it: nothing
    /// reads the return register after a frameless body, as after a
    /// frameless call whose result is discarded. (`return_discarded_of`
    /// is about more than the register — an elided object is dropped
    /// there — and stays a method's.) *pos* is the yielding frame.
    ///
    fn yield_value_unused(&self, callee: &JitStackFrame, pos: usize) -> bool {
        callee.outer.is_some()
            && callee.asm_info.frameless
            && !self.store[callee.iseq_id].has_exception_handler()
            && self.stack_frame[pos].callid.is_some_and(|callid| {
                let cs = &self.store[callid];
                cs.block_fid.is_none() && cs.block_arg.is_none() && cs.dst.is_none()
            })
    }

    fn build_return_segments(
        &mut self,
        frame: &mut JitStackFrame,
        exits: Option<Vec<FrameRef>>,
    ) -> Option<Vec<FrameRef>> {
        let edges = std::mem::take(&mut frame.cfg.return_edges);
        frame.ret_unfrozen &= exits.is_none() && !edges.is_empty();
        if edges.is_empty() {
            // Only exits come back (`loop { ...; break if done }`): the
            // caller resumes from their join.
            return exits;
        }
        frame.float_return = self.float_return_ok(frame, &edges);
        let discarded = self.return_discarded_of(frame, self.current_frame_pos());
        let unused = self.yield_value_unused(frame, self.current_frame_pos());
        let mut target: Vec<FrameRef> = edges[0].chain.clone();
        for ReturnEdge { chain, .. } in edges.iter().skip(1) {
            join_chain(&mut target, chain);
        }
        // The exits landing in the caller are edges of this merge too
        // (`JitStackFrame::exit_chains`). Joined before the segments are
        // built, so a claim an exit path gave up — it stored `t = 7`
        // over a Float `t` and left with `break` — is given up by every
        // return path as well, each with its surrender write below.
        // Without them the continuation went on reading `t` as the
        // Float the return paths still claimed (#2201).
        if let Some(exits) = &exits {
            join_chain(&mut target, exits);
        }
        let callee_frameless = frame.asm_info.frameless;
        let mut ret_ivar_base = exits.is_none();
        // When some return path keeps `self`'s ivar buffer in the base
        // register, the others load it before they return, so that the
        // caller's continuation starts with it. The frame's entry then
        // sizes the table (`Preparation`), which those paths may not have
        // made.
        // Only a frameless callee on its caller's `self` hands it back.
        let mut bare = vec![];
        let want_ivar_base = ret_ivar_base
            && callee_frameless
            && frame.asm_info.self_is_callers
            && edges.iter().any(|e| e.ivar_base);
        for ReturnEdge {
            seg,
            chain,
            mut inner,
            ret_slot,
            bbid,
            virt,
            ivar_base,
        } in edges
        {
            let mut ir = AsmIr::new(self);
            for (lvl, (ef, tf)) in chain.iter().zip(target.iter()).enumerate() {
                let mut ids_extra: Option<(Vec<SpecializedId>, usize)> = None;
                for slot in ef.slot_state().locals() {
                    match (ef.mode(slot), tf.mode(slot)) {
                        (LinkMode::C(l), LinkMode::C(r)) if l == r => {}
                        // The join surrendered this path's kept `C`: the
                        // deferred literal write happens on this edge, so
                        // the resumed `S` reads a current slot.
                        (LinkMode::C(v), _) => {
                            let (ids, extra) = ids_extra
                                .get_or_insert_with(|| {
                                    self.ids_spanning_from_callee(lvl, callee_frameless)
                                })
                                .clone();
                            ir.lit2reg(v, GP::Rax);
                            ir.push(AsmInst::StoreDynVarSpecialized {
                                offset: DynVarOffset::Hint { ids, extra },
                                dst: slot,
                                src: GP::Rax,
                            });
                        }
                        // Stage 1'': this path's deferred-boxing home was
                        // demoted by the join — box it into the owner's
                        // slot on this edge, the write-side twin of the
                        // kept-`C` surrender above.
                        (LinkMode::F(l), tfm)
                            if l.0 >= crate::codegen::PHYS_FPR_POOL
                                && !matches!(tfm, LinkMode::F(r) if l == r) =>
                        {
                            let (ids, extra) = ids_extra
                                .get_or_insert_with(|| {
                                    self.ids_spanning_from_callee(lvl, callee_frameless)
                                })
                                .clone();
                            let owner = self.stack_frame[lvl].specialized_id;
                            ir.push(AsmInst::BoxOuterHomeToDynVar {
                                home: Box::new(OuterFprHome::Hint {
                                    ids: ids.clone(),
                                    extra,
                                    owner,
                                    // Unused for a spill home (only the
                                    // pool save-set branch reads it).
                                    callee: owner,
                                    fpr: l,
                                    windowed: None,
                                }),
                                offset: DynVarOffset::Hint { ids, extra },
                                reg: slot,
                                at_break: false,
                            });
                        }
                        // A suspended pool `F` is path-invariant (its only
                        // copy sits in a call-site save area nothing here
                        // can address); the join must have kept it. A kept
                        // spill `F` matches the join by the arm above.
                        (LinkMode::F(l), tfm) => {
                            debug_assert!(
                                matches!(tfm, LinkMode::F(r) if l == r),
                                "return-edge F diverged: lvl{lvl} {slot:?} {l:?} vs {tfm:?}"
                            );
                        }
                        // Everything else is a pure state demotion (the
                        // slot already holds the value) or identical.
                        _ => {}
                    }
                }
            }
            // Last thing before the `ret`: `f64_to_val`, which the bridge
            // writes above call, clobbers the same scratch registers the
            // value travels in.
            if frame.float_return {
                let src = float_ret_src(inner.mode(ret_slot))
                    .expect("float_return edge carries no raw f64");
                ir.float_ret_store(src);
            } else if (discarded || unused) && callee_frameless {
                // Nothing reads the result of a frameless call that
                // discards it (or of a block whose `yield` does,
                // `yield_value_unused`), nor tests rax for an error return (a
                // frameless body has none: its exits leave by redo or
                // materialization), so the register is left as it is —
                // an elided object kept in the slot is never built.
            } else if virt.is_some() {
                // The call site discards the result (an edge keeps the
                // object only then, `return_discarded`): it is never
                // built. The return register still has to carry a value
                // (zero is the error return).
                debug_assert!(discarded);
                ir.lit2reg(Value::nil(), GP::Rax);
            } else {
                inner.load(&mut ir, ret_slot, GP::Rax);
            }
            // The segment runs no Ruby code either, or `self` comes back
            // with no proof of being unfrozen.
            frame.ret_unfrozen &= ir.keeps_self_ivar_base_throughout();
            let mut ends_with_base = ivar_base && ir.keeps_self_ivar_base_throughout();
            if want_ivar_base && !ends_with_base && ir.codegen_mode() {
                ir.self_ivar_base();
                frame.ivar_heap_accessed = true;
                ends_with_base = true;
            }
            ir.push(AsmInst::Ret);
            ret_ivar_base &= ends_with_base;
            // A segment of a frameless body that is nothing but its `Ret`
            // (a jump to the call's continuation): the path branches
            // there straight away.
            // The segment itself goes: nothing else branches to it.
            if callee_frameless && ir.is_bare_ret() {
                bare.push(seg);
            } else {
                frame.outline_bridges.push((ir, seg, bbid));
            }
        }
        if !bare.is_empty() {
            frame.asm_info.thread_bare_returns(&bare);
        }
        frame.ret_ivar_base = ret_ivar_base;
        Some(target)
    }

    ///
    /// Record a plain `Ret` as a resume edge: the caller's continuation is
    /// a merge point and this is one of its incoming edges. The actual
    /// value load and `ret` are emitted later, per edge, behind `seg`,
    /// prefixed with the bridge that reconciles this path's chain with the
    /// join of all return paths (`build_return_segments`).
    ///
    pub(super) fn record_return_edge(
        &mut self,
        seg: JitLabel,
        state: &AbstractState,
        ret_slot: SlotId,
        bbid: BasicBlockId,
        virt: Option<VirtualSrc>,
        ivar_base: bool,
    ) -> bool {
        let Some(pos) = self.caller_pos() else {
            return false;
        };
        let chain = state.chain_prefix(pos);
        let inner = state.innermost_clone();
        self.current_frame_mut().cfg.return_edges.push(ReturnEdge {
            seg,
            chain,
            inner,
            ret_slot,
            bbid,
            virt,
            ivar_base,
        });
        true
    }

    ///
    /// Add new return branch with `state`.
    ///
    pub(super) fn new_method_return(&mut self, ret: ReturnState) {
        self.current_frame_mut().has_boxed_return = true;
        if let Some(pos) = self.method_caller_pos() {
            #[cfg(feature = "jit-debug")]
            eprintln!("   new_method_return:{:?}", ret);
            self.push_return_context(pos, ret);
        }
    }

    ///
    /// Add new return branch with `state`.
    ///
    ///
    /// The return context a JIT-spliced exit's `EnsureEnd` delivers into
    /// (#1185): the frame below *target_pos*, i.e. the one the teardown's
    /// `leave; ret` returns to. `new_break` / `new_method_return` are the
    /// same call with the position re-derived from the current frame;
    /// this form takes it from the splice record, which is the only way a
    /// stage-2 splice — requested by a nested frame — can be honoured
    /// here.
    ///
    pub(super) fn new_spliced_exit_return(&mut self, target_pos: usize, ret: ReturnState) {
        self.current_frame_mut().has_boxed_return = true;
        if let Some(pos) = target_pos.checked_sub(1) {
            #[cfg(feature = "jit-debug")]
            eprintln!("   new_spliced_exit_return:{:?}", ret);
            self.push_return_context(pos, ret);
        }
    }

    ///
    /// The teardown distance a spliced `EnsureEnd` arm runs: from the
    /// frame being compiled down to *target_pos*, whose `leave; ret`
    /// returns to its caller.
    ///
    pub(super) fn spliced_teardown_offset(&self, target_pos: usize) -> DynVarOffset {
        let (ids, extra) = self.specialized_ids_at_pos(target_pos);
        DynVarOffset::Hint { ids, extra }
    }

    pub(super) fn new_break(&mut self, ret: ReturnState) {
        self.current_frame_mut().has_boxed_return = true;
        if let Some(pos) = self.iter_caller_pos() {
            #[cfg(feature = "jit-debug")]
            eprintln!("   new_break:{:?}", ret);
            self.push_return_context(pos, ret);
        }
    }

    pub(super) fn push_ir(&mut self, bb: Option<BasicBlockId>, ir: AsmIr) {
        let frame = self.current_frame_mut();
        frame.had_deopt |= ir.had_deopt();
        frame.kw_routed |= ir.kw_routed();
        frame.kw_vetoed |= ir.kw_vetoed();
        frame.ir.push((bb, ir));
    }

    pub(super) fn add_inline_bridge(
        &mut self,
        src_bb: Option<BasicBlockId>,
        ir: AsmIr,
        dest_bb: Option<BasicBlockId>,
    ) {
        let frame = self.current_frame_mut();
        frame.had_deopt |= ir.had_deopt();
        frame.kw_routed |= ir.kw_routed();
        frame.kw_vetoed |= ir.kw_vetoed();
        frame.inline_bridges.insert(src_bb, Box::new((ir, dest_bb)));
    }

    pub(super) fn add_outline_bridge(&mut self, ir: AsmIr, dest: JitLabel, bbid: BasicBlockId) {
        let frame = self.current_frame_mut();
        frame.had_deopt |= ir.had_deopt();
        frame.kw_routed |= ir.kw_routed();
        frame.kw_vetoed |= ir.kw_vetoed();
        frame.outline_bridges.push((ir, dest, bbid));
    }
}

///
/// The raw f64 a return edge can hand to its call site, if it has one
/// without emitting a guard.
///
/// `S` is deliberately absent even when its guard says Float: reading it
/// back means an unbox, which is the very round trip the convention
/// exists to remove, and the unbox is guarded, so it would put a deopt on
/// a path that had none.
///
fn float_ret_src(mode: LinkMode) -> Option<crate::codegen::jitgen::asmir::OuterFprSrc> {
    use crate::codegen::jitgen::asmir::OuterFprSrc;
    use crate::codegen::jitgen::state::SfGuarded;
    match mode {
        // Not an `Sf` that is (or may be) an Integer: its register holds
        // the float copy an arithmetic instruction made of the Integer,
        // and the call site would resume with a Float.
        LinkMode::F(fpr) | LinkMode::Sf(fpr, SfGuarded::Float) => Some(OuterFprSrc::Fpr(fpr)),
        LinkMode::C(v) => v.try_float().map(|f| OuterFprSrc::Imm(f.to_bits())),
        _ => None,
    }
}
