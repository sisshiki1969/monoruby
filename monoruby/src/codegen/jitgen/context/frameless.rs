use super::*;
use crate::codegen::jitgen::compile::frameless_summary::SummaryTable;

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
    /// The frameless compiles this compilation has abandoned on their own
    /// account so far, in any of its walks or in its code generation pass
    /// (`UnitFailed`): the next one to reach such a site takes over what
    /// the attempt left behind instead of compiling the body again.
    pub(in crate::codegen) unit_failed: UnitFailed,
    /// Every entry `rejected` was given, in order, so that an abandoned
    /// compile can tell which are its own (`UnitFailure::rejected`).
    pub(in crate::codegen::jitgen) rejected_log: Vec<(ISeqId, bool)>,
    /// Every callee a frameless chain took in (`frameless_chain_enter`),
    /// in order, whether or not its compile was then abandoned: the
    /// callees a summarized compile inlined are its entries here
    /// (`Summary::entered`).
    pub(in crate::codegen::jitgen) entered_log: Vec<ISeqId>,
    /// What the compiles of this compilation's frameless callees left
    /// behind, for its analysis walks to take instead of compiling them
    /// again (`compile/frameless_summary.rs`).
    pub(in crate::codegen::jitgen) summaries: std::rc::Rc<SummaryTable>,
}

///
/// The frameless compiles one compilation has abandoned on their own
/// account, shared by its analysis walks and its code generation pass.
///
/// A loop's body is walked once or twice by the analysis and then once
/// more to generate code, an inner loop's once for each of those, and
/// every one of them starts with nothing rejected
/// (`FramelessPolicy::walk_clone`), so that it makes the same frameless
/// calls as the others. A callee that is not frameless was therefore
/// compiled and rolled back once per walk. An abandoned compile that met
/// neither the chain budget nor a refusal (`frameless_reject`) depends on
/// the site, the classes and the pruning mode alone, which is the key
/// here, so the next one would be abandoned too.
///
/// What is replayed (`JitContext::frameless_replay`) is the compile's
/// entries in `rejected` and `new_failures`, which keeps the walks'
/// decisions what they were. A rolled-back compile can leave more than
/// that in the context — widenings and kept views logged for the outer
/// frames, the claim barrier, flags of the calling frame — and a walk
/// that skipped it would then differ from the walk that made it, which
/// the analysis does not allow of two walks from one entry
/// (`analyse_backedge_fixpoint`). Such a compile is not recorded
/// (`JitContext::frameless_residue`) and is made again by every walk.
///
pub(in crate::codegen) type UnitFailed = std::rc::Rc<UnitFailedTable>;

/// See `UnitFailed`.
#[derive(Default)]
pub(in crate::codegen) struct UnitFailedTable {
    /// By the site and the pruning mode the compile started in
    /// (`FramelessPolicy::prune_cold_branches`).
    pub(in crate::codegen::jitgen) table:
        std::cell::RefCell<HashMap<(FramelessSite, bool), std::rc::Rc<UnitFailure>>>,
    /// How many compiles were answered from the table
    /// (`Codegen::frameless_replays`).
    pub(in crate::codegen) replays: std::cell::Cell<usize>,
}

/// What an abandoned frameless compile left behind (`UnitFailed`).
pub(in crate::codegen::jitgen) struct UnitFailure {
    /// `FramelessPolicy::watch` after it.
    pub(in crate::codegen::jitgen) watch: bool,
    /// What it added to `FramelessPolicy::rejected`: the callee, and the
    /// callees beneath it that were abandoned on the way.
    pub(in crate::codegen::jitgen) rejected: Vec<(ISeqId, bool)>,
    /// What it added to `FramelessPolicy::new_failures`, likewise.
    pub(in crate::codegen::jitgen) failures: Vec<(FramelessSite, bool)>,
}

impl FramelessPolicy {
    ///
    /// The policy an analysis walk starts with: the decisions are per
    /// walk, like the code they shape, so a walk makes the same frameless
    /// calls the code generation pass will; what carries over is the
    /// chain the walk may start inside, the pruning mode, the earlier
    /// compilations' failures, the cost estimates, and what this
    /// compilation's abandoned compiles left behind (`UnitFailed`), which
    /// the walk replays where it would have abandoned them again, and
    /// the summaries of the callees it did compile frameless
    /// (`SummaryTable`).
    ///
    pub(super) fn walk_clone(&self) -> Self {
        Self {
            chain_bc: self.chain_bc,
            prune_cold_branches: self.prune_cold_branches,
            failed: self.failed.clone(),
            costs: self.costs.clone(),
            unit_failed: self.unit_failed.clone(),
            summaries: self.summaries.clone(),
            ..Default::default()
        }
    }
}
