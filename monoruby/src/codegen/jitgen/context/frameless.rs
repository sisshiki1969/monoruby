use super::*;

///
/// The frameless-call decisions of one compilation
/// (`compile/frameless_call.rs`): which callees it gave up on, the chain
/// budget spent so far, and the hints one attempt leaves for the next.
///
#[derive(Default)]
pub(in crate::codegen) struct FramelessPolicy {
    /// Callees whose frameless compile was abandoned in this unit
    /// (`compile/frameless_call.rs`): not tried frameless again, so a
    /// callee that is not frameless costs one failed attempt, not one per
    /// call site and nesting level. The value says whether the other call
    /// sites of the unit specialize it framed to watch its rare branch
    /// sides (`FramelessPolicy::watch`).
    pub(in crate::codegen) rejected: HashMap<ISeqId, bool>,
    /// The bytecodes of the frameless bodies compiled so far in the
    /// frameless chain being built (`FRAMELESS_CHAIN_BUDGET` in
    /// `compile/frameless_call.rs`).
    pub(in crate::codegen) chain_bc: usize,
    /// Callees whose frameless compile was abandoned while a callee
    /// beneath them did not fit the chain budget, by the chain's count
    /// when they were entered: they may still fit in a shorter chain, so
    /// they are tried again only from a smaller count.
    pub(in crate::codegen) budget_rejected: HashMap<ISeqId, usize>,
    /// How many times a body was refused for the chain budget in this
    /// compile (`frameless_chain_enter`, `frameless_refused`).
    pub(in crate::codegen) budget_hits: usize,
    /// How many times a body was refused because this unit had already
    /// abandoned it somewhere else (`frameless_refused`).
    pub(in crate::codegen) unit_refusals: usize,
    /// A frameless body being compiled leaves a branch side its
    /// interpreter counts call cold (`Bytecode::cold_branch_side`) for the
    /// interpreter (`AsmInst::ColdBranch`). Set for the second attempt at a
    /// frameless callee whose first one needed a frame
    /// (`try_frameless_iseq`): a cold side is mostly where the frame is
    /// needed (a `Fiber.yield`, a `raise`), and elsewhere an exit would only
    /// cost.
    pub(in crate::codegen) prune_cold_branches: bool,
    /// Where the last frameless compile that was abandoned committed its
    /// violation, when a basic block did: the callee and the block
    /// (`try_frameless_iseq` asks whether pruning would cut it off).
    pub(in crate::codegen) violation_at: Option<(ISeqId, BasicBlockId)>,
    /// Set by a frameless attempt that failed (`try_frameless_iseq`)
    /// when the callee needed its frame only on branch sides that run
    /// rarely: the call site then specializes it framed, watching them
    /// (`AsmInfo::watch_branches`). Taken by that frame's creation.
    pub(in crate::codegen) watch: bool,
    /// The frameless compiles an earlier compilation abandoned
    /// (`Codegen::frameless_failed`): not tried again.
    /// A snapshot taken when this compilation began, so that its
    /// analysis walks and its code generation pass make the same frameless
    /// calls; what this compilation finds goes to
    /// `new_failures` and joins the set once it is over.
    pub(in crate::codegen) failed: FramelessFailed,
    /// See `failed`. Only the code generation pass's list is
    /// kept; an analysis walk abandons the same compiles.
    pub(in crate::codegen) new_failures: Vec<(FramelessSite, bool)>,
    /// What the calls looked at so far would cost a frameless chain, for
    /// the whole compilation (`compile/frameless_call.rs`).
    pub(in crate::codegen::jitgen) costs: FramelessCosts,
}

impl FramelessPolicy {
    ///
    /// The policy an analysis walk starts with: the decisions are per
    /// walk, like the code they shape, so a walk makes the same frameless
    /// calls the code generation pass will; what carries over is the
    /// chain the walk may start inside, the pruning mode, the earlier
    /// compilations' failures, and the cost estimates.
    ///
    pub(super) fn walk_clone(&self) -> Self {
        Self {
            chain_bc: self.chain_bc,
            prune_cold_branches: self.prune_cold_branches,
            failed: self.failed.clone(),
            costs: self.costs.clone(),
            ..Default::default()
        }
    }
}
