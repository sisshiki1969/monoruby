use super::*;

///
/// A frame's own walk over its control-flow graph: the loops it has
/// analysed, the states recorded on the edges into each basic block, and
/// its returns. Per walk: a copy of the frame for an analysis walk
/// ([`JitStackFrame::dup`]) starts with an empty one.
///
#[derive(Default)]
pub(super) struct FrameCfg {
    ///
    /// Loop information.
    ///
    /// ### key
    /// the entry basic block of the loop.
    ///
    /// ### value
    /// liveness and backedge info in the loop head.
    ///
    pub(super) loop_info: indexmap::IndexMap<BasicBlockId, (Liveness, Option<AbstractState>)>,
    ///
    /// Stage-C loop adoption: per loop head, the outer-frame slots the
    /// loop's inlined subtree read as raw f64s — `(stack position,
    /// slot)`, exported by the back-edge fixpoint's analysis walk
    /// (whose own context clone would otherwise take the marks to its
    /// grave). Consumed once by the loop-entry merge.
    ///
    pub(super) loop_outer_reads: HashMap<BasicBlockId, (bool, Vec<(usize, SlotId)>)>,
    ///
    /// The loop pins (`gp_alloc::LoopPin`): per innermost loop
    /// `(loop_start, loop_end)`, the local its blocks keep in the pin
    /// register. Chosen by the loop-entry merge.
    ///
    pub(super) loop_pins: Vec<(
        BasicBlockId,
        BasicBlockId,
        crate::codegen::jitgen::gp_alloc::PinSlots,
    )>,
    ///
    /// Kept-claim surrender per return path (join unification): one entry
    /// per plain `Ret` this frame compiled, recorded so the caller's
    /// resume can join the return-path chains and emit, on each path, the
    /// bridge that reconciles it with the join — including the deferred
    /// literal writes a surrendered `C` claim owes. `(segment label,
    /// chain prefix at the return, the returning frame's own state, the
    /// returned slot, the return's basic block, the elided object the
    /// returned slot holds)`.
    ///
    pub(super) return_edges: Vec<ReturnEdge>,
    ///
    /// Nested loop count.
    ///
    pub(super) loop_count: usize,

    ///
    /// Map for forward branches.
    ///
    pub(super) branch_map: HashMap<BasicBlockId, BranchEntries>,
    ///
    /// Map for target contexts of backward branches.
    ///
    /// Loop-entry target state, one `SlotState` per frame of this
    /// compilation, innermost last — the shape
    /// [`AbstractState::gen_bridge_all`] bridges every back edge to.
    /// Outer frames are carried because a block handed out of the unit can
    /// write their locals, so their modes have to be merged (and written
    /// back) at the loop head like the innermost frame's.
    pub(super) backedge_map: HashMap<BasicBlockId, Vec<FrameRef>>,
}
