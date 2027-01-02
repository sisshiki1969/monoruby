//!
//! What a frameless callee's compile left behind, kept for the analysis
//! walks of one compilation.
//!
//! A loop's body is walked once or twice by the back-edge analysis
//! (`analyse_backedge_fixpoint`), an inner loop's body once for each walk
//! of the loops around it, and every walk compiles the frameless callees
//! of the body again: the abstract state is what a walk is for, and it is
//! only known once the callee's body has been walked. On optcarrot 58% of
//! the instructions the walks visit are in a frameless callee that takes
//! no block and that the same compilation had already compiled with the
//! same callee, receiver class and arguments; on lee 42%.
//!
//! The memo of specialized calls (`spec_memo`) does not answer these: it
//! is keyed by the whole tower of abstract frames, which it has to be
//! where the callee can reach any of them, and a tower does not come
//! back (nine replays in nine benchmarks). A method that is compiled
//! frameless and is handed no block reaches much less. What it reads of
//! its caller is in [`SummaryKey`]; what it leaves there is in
//! [`Summary`], and only a compile that left the tower itself untouched
//! is recorded at all (`JitContext::frameless_summary_call`). A walk that
//! meets the key again takes the summary and does not compile the body.
//!
//! Analysis only. The code generation pass compiles every callee: the
//! machine code is what it is there for.
//!
//! Debug builds compile every second callee they have a summary for
//! anyway and compare the outcome with the summary, so the test suite
//! checks the key (does anything else decide the outcome?) and the replay
//! (is that all the compile left?) on the programs it runs.
//!

use super::method_call::SpecializedCompileResult;
use super::*;
use crate::codegen::jitgen::context::JitArgumentInfo;
use crate::codegen::jitgen::state::InvariantsKey;
use std::cell::{Cell, RefCell};
use std::rc::Rc;

///
/// What the compile of a frameless callee that is handed no block reads
/// of the context it is called in.
///
/// Not the abstract state of the caller: the callee's frame starts from
/// the arguments and the receiver (`args_info`, `self_class`), and what
/// the call site found out for it besides arrives in the `pending_*`
/// flags. The frames above are there as the path of calls that led here,
/// which decides what is inlined under the callee in turn (recursion, the
/// chain's budget) and what the positions in a [`Summary`] mean.
///
#[derive(PartialEq, Eq, Hash)]
struct SummaryKey {
    iseq_id: ISeqId,
    self_class: ClassId,
    callid: CallSiteId,
    args_info: JitArgumentInfo,
    /// The frames on the stack: iseq, `self`'s class, the call being
    /// compiled in it, its outer frame, whether it is frameless.
    path: Vec<(ISeqId, ClassId, Option<CallSiteId>, Option<usize>, bool)>,
    /// `JitContext::unfrozen_slots` and `instr_unfrozen`.
    unfrozen: (Vec<SlotId>, Vec<SlotId>),
    /// `pending_fresh_self`, `pending_unfrozen_self`,
    /// `pending_entry_ivar_base`, `pending_entry_guards`,
    /// `pending_given_symbol`, the call site `pending_class_new_redo` is
    /// for, and `FramelessPolicy::watch`.
    pending: (
        bool,
        bool,
        bool,
        [bool; 3],
        Option<IdentId>,
        Option<CallSiteId>,
        bool,
    ),
    /// `FramelessPolicy::chain_bc` and `prune_cold_branches`.
    policy: (usize, bool),
    /// `in_dispatch_arm`, `in_set_guarded_arm`, `frameless_arm`.
    arms: [bool; 3],
    same_target_classes: Option<Box<[CachedClass]>>,
    /// The caller's invariants: the callee's frame takes `self`'s proven
    /// instance variables from them when `self` is the caller's, and the
    /// guards standing at the call.
    invariants: InvariantsKey,
    /// The class proofs of heap objects in the frames of the chain
    /// (`AbstractState::class_proofs_key`). A callee's frame is on top of
    /// its callers' in the chain, and what it does after a call of its own
    /// goes through all of them: the proofs are settled in every frame
    /// (`JitContext::settle_class_proofs`, which guards the class version
    /// when any is left standing), and an `eval` drops them in every
    /// frame.
    class_proofs: Vec<(u16, SlotId, u64)>,
    no_capture: bool,
}

///
/// What the compile of a frameless callee left in the context, besides
/// the abstract state of the frames, which it left as it found them.
///
struct Summary {
    result: SpecializedCompileResult,
    /// The callees the compile went on to compile frameless under this
    /// one (`FramelessPolicy::entered_log`). A walk in which one of them
    /// has been rejected since would not inline it, so the summary is not
    /// for that walk.
    entered: Vec<ISeqId>,
    /// What it added to `widened_outer_log` and `kept_outer_views`, all
    /// of it about frames it pushed itself.
    widened: Vec<(usize, SlotId)>,
    kept: Vec<(usize, SlotId)>,
    /// It set `outer_claim_barrier`.
    claim_barrier: bool,
    /// `unfrozen_slots` and `instr_unfrozen` after it.
    unfrozen_after: (Vec<SlotId>, Vec<SlotId>),
    /// What it added to `FramelessPolicy::chain_bc` and to
    /// `frameless_redo_calls`.
    chain_bc: usize,
    redo_calls: usize,
    /// The flags it set on the calling frame, whatever they were before:
    /// `had_deopt`, `generic_yield`, `has_boxed_return`,
    /// `ivar_heap_accessed`.
    frame_flags: [bool; 4],
    /// The callee's frame sizes (`FrameSizes`), which the call site
    /// reserves its window by.
    sizes: (usize, usize),
    /// The unset checks it noted (`JitContext::unset_checks`) and the
    /// `yield`s it ran frameless (`frameless_yields`).
    unset_checks: Vec<(usize, IvarId)>,
    frameless_yields: Vec<(usize, CallSiteId)>,
}

impl Summary {
    /// What differs from *other*, a summary of the same key.
    fn difference(&self, other: &Summary) -> Option<&'static str> {
        let (a, b) = (&self.result, &other.result);
        let flags = |r: &SpecializedCompileResult| {
            (
                r.kw_routed,
                r.kw_vetoed,
                r.had_deopt,
                r.generic_yield,
                r.float_return,
            )
        };
        let body = |r: &SpecializedCompileResult| {
            (
                r.reads_header,
                r.reads_outer,
                r.entry_rdi,
                r.self_ivar_base,
                r.ret_unfrozen,
            )
        };
        let outer = self.widened == other.widened
            && self.kept == other.kept
            && self.claim_barrier == other.claim_barrier;
        [
            ("the return state", a.return_state == b.return_state),
            ("the result's flags", flags(a) == flags(b)),
            ("what the frameless body uses", body(a) == body(b)),
            (
                "the callees inlined under it",
                self.entered == other.entered,
            ),
            ("the outer-frame logs", outer),
            (
                "the unfrozen slots",
                self.unfrozen_after == other.unfrozen_after,
            ),
            ("the chain's size", self.chain_bc == other.chain_bc),
            ("the redo calls", self.redo_calls == other.redo_calls),
            (
                "the calling frame's flags",
                self.frame_flags == other.frame_flags,
            ),
            ("the frame sizes", self.sizes == other.sizes),
            ("the unset checks", self.unset_checks == other.unset_checks),
            (
                "the frameless yields",
                self.frameless_yields == other.frameless_yields,
            ),
        ]
        .into_iter()
        .find_map(|(what, same)| (!same).then_some(what))
    }
}

///
/// The summaries of one compilation, shared by its walks
/// (`FramelessPolicy::summaries`).
///
#[derive(Default)]
pub(in crate::codegen::jitgen) struct SummaryTable {
    /// `None`: a compile under this key changed the tower, or met a
    /// rejection or the budget; it is not summarized, and not tried again.
    table: RefCell<HashMap<SummaryKey, Option<Rc<Summary>>>>,
    /// How many compiles were answered from the table
    /// (`Codegen::frameless_summary_replays`).
    pub(in crate::codegen::jitgen) replays: Cell<usize>,
    /// How many times a summary was found, for the debug builds' check.
    found: Cell<usize>,
}

/// Where the context stood when a compile began (`Summary`).
struct SummaryMarks {
    outer: spec_memo::CallMarks,
    entered: usize,
    /// The events that make a compile depend on more than its key: a
    /// rejection (its own or one it met), the budget, a refusal.
    policy: [usize; 5],
    chain_bc: usize,
    redo_calls: usize,
    break_boxes: usize,
}

impl<'a> JitContext<'a> {
    ///
    /// Is the call of *iseq_id* at *callid*, about to be compiled
    /// frameless, one that [`Self::frameless_summary_call`] answers?
    /// A method body handed no block, in an analysis walk.
    ///
    pub(super) fn frameless_summarized(
        &self,
        callid: CallSiteId,
        outer: Option<usize>,
        bmethod: bool,
    ) -> bool {
        let callsite = &self.store[callid];
        !self.codegen_mode()
            && outer.is_none()
            && !bmethod
            && callsite.block_fid.is_none()
            && callsite.block_arg.is_none()
            && self.pending_entry_regs.is_empty()
    }

    fn summary_key(
        &self,
        state: &AbstractState,
        iseq_id: ISeqId,
        self_class: ClassId,
        args_info: &JitArgumentInfo,
        callid: CallSiteId,
    ) -> SummaryKey {
        SummaryKey {
            iseq_id,
            self_class,
            callid,
            args_info: args_info.clone(),
            path: self.summary_path(),
            unfrozen: (self.unfrozen_slots.clone(), self.instr_unfrozen.clone()),
            pending: (
                self.pending_fresh_self,
                self.pending_unfrozen_self,
                self.pending_entry_ivar_base,
                self.pending_entry_guards,
                self.pending_given_symbol,
                self.pending_class_new_redo.as_ref().map(|(site, _)| *site),
                self.frameless.watch,
            ),
            policy: (self.frameless.chain_bc, self.frameless.prune_cold_branches),
            arms: self.summary_arms(),
            same_target_classes: self.summary_same_target_classes(),
            invariants: state.invariants_key(),
            class_proofs: state.class_proofs_key(),
            no_capture: state.no_capture_guard(),
        }
    }

    fn summary_marks(&self) -> SummaryMarks {
        let frameless = &self.frameless;
        SummaryMarks {
            outer: self.spec_memo_marks(),
            entered: frameless.entered_log.len(),
            policy: [
                frameless.rejected_log.len(),
                frameless.budget_rejected.len(),
                frameless.budget_hits,
                frameless.unit_refusals,
                frameless.new_failures.len(),
            ],
            chain_bc: frameless.chain_bc,
            redo_calls: self.frameless_redo_calls,
            break_boxes: self.summary_break_boxes(),
        }
    }

    ///
    /// Compile the frameless callee *iseq_id* for the call at *callid*
    /// ([`Self::frameless_summarized`]), or take what an earlier compile
    /// under the same key left ([`Summary`]).
    ///
    /// A compile is recorded when it left every abstract frame of the
    /// tower as it found it (the digest `summary_digest`, over the live
    /// chain and the parked frames), met neither a rejection nor the
    /// budget, and logged nothing about a frame that is still there. What
    /// such a compile did to the context is then a list: the logs it
    /// appended to, the counters it moved, the flags it set. A replay
    /// repeats the list.
    ///
    pub(super) fn frameless_summary_call(
        &mut self,
        state: &mut AbstractState,
        iseq_id: ISeqId,
        self_class: ClassId,
        args_info: JitArgumentInfo,
        callid: CallSiteId,
    ) -> JitResult<SpecializedCompileResult> {
        let key = self.summary_key(state, iseq_id, self_class, &args_info, callid);
        let table = self.frameless.summaries.clone();
        let known = table.table.borrow().get(&key).cloned();
        // What is known of the key, and whether this compile checks it.
        let check = match known {
            Some(Some(summary)) if self.summary_applies(&summary) => {
                let found = table.found.get();
                table.found.set(found + 1);
                if !(cfg!(debug_assertions) && found % 2 == 1) {
                    table.replays.set(table.replays.get() + 1);
                    return Ok(self.summary_replay(state, &summary));
                }
                Some(summary)
            }
            Some(_) => {
                return self.compile_specialized_func_uncached(
                    state, iseq_id, self_class, args_info, None, callid, false, true,
                );
            }
            None => None,
        };

        let digest = self.summary_digest(state);
        #[cfg(debug_assertions)]
        let tower = self.tower(state);
        let marks = self.summary_marks();
        let outer_checks = std::mem::take(&mut self.unset_checks);
        let outer_yields = std::mem::take(&mut self.frameless_yields);
        // The calling frame's flags only ever go up, and the compile reads
        // none of them: lowered for its duration, they come back as the
        // ones it raises.
        let outer_flags = self.summary_take_frame_flags();
        let res = self.compile_specialized_func_uncached(
            state, iseq_id, self_class, args_info, None, callid, false, true,
        );
        let frame_flags = self.summary_frame_flags();
        self.summary_set_frame_flags(outer_flags);
        let unset_checks = std::mem::replace(&mut self.unset_checks, outer_checks);
        let frameless_yields = std::mem::replace(&mut self.frameless_yields, outer_yields);
        self.summary_note(&unset_checks, &frameless_yields);
        let res = match res {
            Ok(res) => res,
            Err(err) => {
                assert!(
                    check.is_none(),
                    "a frameless callee with a summary failed to compile: {}",
                    self.store.func_description(self.store[iseq_id].func_id())
                );
                return Err(err);
            }
        };
        let depth = self.stack_frame_len();
        let now = self.summary_marks();
        let (widened, kept, claim_barrier) = self.summary_outer_since(&marks.outer);
        let untouched = digest == self.summary_digest(state)
            && marks.policy == now.policy
            && marks.break_boxes == now.break_boxes
            && marks.chain_bc <= now.chain_bc
            && widened.iter().chain(&kept).all(|&(pos, _)| pos >= depth);
        #[cfg(debug_assertions)]
        if untouched {
            // The digest stands for the tower, less what a summary holds:
            // the unfrozen slots and the calling frame's flags.
            let mut after = self.tower(state);
            after.flags = tower.flags.clone();
            if let (Some(after), Some(before)) = (after.frames.last_mut(), tower.frames.last()) {
                after.had_deopt = before.had_deopt;
                after.generic_yield = before.generic_yield;
                after.has_boxed_return = before.has_boxed_return;
                after.ivar_heap_accessed = before.ivar_heap_accessed;
            }
            assert!(
                tower == after,
                "a frameless compile changed the tower under an equal digest: {}",
                self.store.func_description(self.store[iseq_id].func_id())
            );
        }
        let summary = untouched.then(|| {
            Rc::new(Summary {
                result: res.clone(),
                entered: self.frameless.entered_log[marks.entered..].to_vec(),
                widened,
                kept,
                claim_barrier,
                unfrozen_after: (self.unfrozen_slots.clone(), self.instr_unfrozen.clone()),
                chain_bc: now.chain_bc - marks.chain_bc,
                redo_calls: now.redo_calls - marks.redo_calls,
                frame_flags,
                sizes: self.summary_frame_sizes(res.spec_id),
                unset_checks,
                frameless_yields,
            })
        });
        match check {
            Some(old) => {
                let difference = match &summary {
                    Some(new) => old.difference(new),
                    None => Some("whether it leaves the tower alone"),
                };
                assert!(
                    difference.is_none(),
                    "the summary of a frameless callee does not hold for a call with its key: {} differs in {}",
                    self.store.func_description(self.store[iseq_id].func_id()),
                    difference.unwrap_or_default()
                );
            }
            None => {
                table.table.borrow_mut().insert(key, summary);
            }
        }
        Ok(res)
    }

    ///
    /// Is *summary* for this walk as it stands? Not when a callee that was
    /// inlined under the summarized one has been rejected here since.
    ///
    fn summary_applies(&self, summary: &Summary) -> bool {
        let frameless = &self.frameless;
        summary.entered.iter().all(|iseq| {
            !frameless.rejected.contains_key(iseq) && !frameless.budget_rejected.contains_key(iseq)
        })
    }

    ///
    /// Leave the context as the compile that made *summary* left it, and
    /// hand the call site that compile's result.
    ///
    fn summary_replay(
        &mut self,
        state: &mut AbstractState,
        summary: &Summary,
    ) -> SpecializedCompileResult {
        // As `specialized_compile` begins.
        state.clear_dynvar_aliases();
        // What the callee's frame takes on its creation.
        self.frameless.watch = false;
        self.pending_fresh_self = false;
        self.pending_unfrozen_self = false;
        self.pending_entry_ivar_base = false;
        self.pending_entry_guards = [false; 3];
        self.pending_given_symbol = None;
        self.unfrozen_slots = summary.unfrozen_after.0.clone();
        self.instr_unfrozen = summary.unfrozen_after.1.clone();
        self.frameless
            .entered_log
            .extend_from_slice(&summary.entered);
        self.frameless.chain_bc += summary.chain_bc;
        self.frameless_redo_calls += summary.redo_calls;
        self.summary_outer_replay(&summary.widened, &summary.kept, summary.claim_barrier);
        self.summary_set_frame_flags(summary.frame_flags);
        self.summary_note(&summary.unset_checks, &summary.frameless_yields);
        let mut result = summary.result.clone();
        result.entry = self.label();
        result.spec_id = self.summary_spec(summary.sizes);
        // Frozen where `specialized_compile` freezes it.
        result.using_fpr = state.using_fpr_offset();
        result
    }
}
