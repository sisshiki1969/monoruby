use super::*;
use crate::codegen::jitgen::context::DeferredForward;

mod binop;
mod index;
mod int_range;
mod join;
mod liveness;
mod read_slot;
mod slot;

pub(crate) use int_range::{CmpOperands, IntRange};
use liveness::IsUsed;
pub(super) use liveness::Liveness;
pub(super) use read_slot::DeoptPoint;
pub(in crate::codegen::jitgen) use slot::NonNil;
pub(in crate::codegen::jitgen) use slot::SfGuarded;
pub(in crate::codegen::jitgen) use slot::DynVarAliasLoad;
pub(super) use slot::{ClassProofScan, Guarded, Keep, LinkMode, SlotState};
use slot::LINK_MODE_CHAIN;

/// A frame of the abstract-state chain, shared by reference.
///
/// The `Rc` pointer is the frame's *identity*: a chain clone bumps
/// refcounts instead of deep-copying `SlotState`s, a mutation goes
/// through `Rc::make_mut` (copy-on-write — untouched sharers keep the
/// old version), and `Rc::ptr_eq` is the O(1) same-frame check the
/// merge machinery uses to skip frames no path has touched. In a deep
/// specialization tower the outer frames — the *largest* ones, with the
/// root at the far end — are exactly the ones nothing touches, so every
/// per-slot walk over them collapses to a pointer compare.
pub(in crate::codegen::jitgen) type FrameRef = std::rc::Rc<AbstractFrame>;

///
/// How a loop's recorded back edge moved from one fixpoint walk to the
/// next ([`AbstractState::climb_direction`]; `jit-log` statistics).
///
#[cfg(feature = "jit-log")]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::codegen::jitgen) enum ClimbDirection {
    /// Wider (or equal) in every slot and flag, and wider somewhere.
    Rise,
    /// Narrower (or equal) everywhere, and narrower somewhere.
    Descent,
    /// `equiv`, as far as the order can tell.
    Same,
    /// Wider in one place and narrower in another, or a sentinel moved.
    Incomparable,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(crate) struct AbstractState {
    frames: Vec<FrameRef>,
}

impl AbstractState {
    /// `SlotState::forget_heap_object_classes` on every frame of the
    /// specialization tower, for a call after which no heap object's class
    /// can be trusted (an `eval`-family callee may have attached a
    /// singleton class to any object a frame holds).
    pub(in crate::codegen::jitgen) fn forget_heap_object_classes_all_frames(&mut self) {
        for frame in self.frames.iter_mut() {
            FrameRef::make_mut(frame).forget_heap_object_classes();
        }
    }
}

impl AbstractState {
    ///
    /// The slots of the chain's frames that hold a class proof of a heap
    /// object, with the class or the constant: what
    /// [`Self::settle_class_proofs`] and
    /// [`Self::forget_heap_object_classes_all_frames`] read of the frames
    /// under the innermost one, as the frame, the slot and the proof.
    ///
    pub(in crate::codegen::jitgen) fn class_proofs_key(&self) -> Vec<(u16, SlotId, u64)> {
        let mut key = vec![];
        for (level, frame) in self.frames.iter().enumerate() {
            frame.class_proofs_key(level as u16, &mut key);
        }
        key
    }
}

impl AbstractState {
    /// The frame-walking half of `JitContext::settle_class_proofs`: drop,
    /// in every frame of the chain, the class proofs of heap objects whose
    /// class some instance has already left for a singleton class, and
    /// report the rest. `self` and constants are reported for the innermost
    /// frame only (see `SlotState::scan_class_proofs`); an outer frame's
    /// latched constant is left alone — it is only ever re-read after the
    /// outer frame's own call returns, which settles it again.
    pub(in crate::codegen::jitgen) fn settle_class_proofs(
        &mut self,
        store: &Store,
    ) -> ClassProofScan {
        let innermost = self.frames.len() - 1;
        let mut total = ClassProofScan::default();
        for (i, frame) in self.frames.iter_mut().enumerate() {
            let scan = frame.scan_class_proofs(store, i == innermost);
            if !scan.latched.is_empty() {
                FrameRef::make_mut(frame).forget_latched_class_proofs(&scan.latched);
            }
            total.kept.extend(scan.kept);
            if i == innermost {
                total.latched_consts = scan.latched_consts;
                total.latched_self = scan.latched_self;
            }
        }
        total
    }
}

impl std::ops::Deref for AbstractState {
    type Target = AbstractFrame;
    fn deref(&self) -> &Self::Target {
        self.frames.last().unwrap()
    }
}

impl std::ops::DerefMut for AbstractState {
    fn deref_mut(&mut self) -> &mut Self::Target {
        FrameRef::make_mut(self.frames.last_mut().unwrap())
    }
}

impl std::ops::Index<usize> for AbstractState {
    type Output = AbstractFrame;
    fn index(&self, index: usize) -> &Self::Output {
        &self.frames[index]
    }
}

impl std::ops::IndexMut<usize> for AbstractState {
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        FrameRef::make_mut(&mut self.frames[index])
    }
}

impl AbstractState {
    /// Nested compile entry from the caller's live chain (B3a, gated).
    pub(super) fn with_chain(jitctx: &JitContext, chain: Vec<FrameRef>) -> Self {
        let mut frames = chain;
        let mut current = AbstractFrame::new(jitctx);
        current.set_lexical_outer(jitctx.current_frame_lexical_outer());
        // A method called on the caller's own `self`, or a block: what the
        // frame with the same `self` proved set is set here too.
        if let Some(distance) = jitctx.current_frame_self_source()
            && let Some(level) = frames.len().checked_sub(distance)
        {
            current.invariants.self_ivars_set = frames[level].invariants.self_ivars_set;
        }
        frames.push(FrameRef::new(current));
        AbstractState { frames }
    }

    pub(super) fn frames_cloned(&self) -> Vec<FrameRef> {
        self.frames.clone()
    }

    /// The frames of the chain, outermost first.
    pub(super) fn frames(&self) -> &[FrameRef] {
        &self.frames
    }

    pub(super) fn new(jitctx: &JitContext) -> Self {
        // Join unification, step B2: the chain spans the whole trace
        // (every suspended frame, 1:1 with the specialization stack), not
        // just the lexical ancestors. Lexical (dynvar) addressing walks
        // the per-frame links; the merge machinery walks every frame
        // either way.
        let mut frames = jitctx.trace_contexts();
        let mut current = AbstractFrame::new(jitctx);
        current.set_lexical_outer(jitctx.current_frame_lexical_outer());
        frames.push(FrameRef::new(current));
        AbstractState { frames }
    }

    ///
    /// The index of the frame *outer* lexical levels out from the
    /// innermost, following the per-frame lexical links — the state-side
    /// twin of [`JitContext::outer_pos`]. `outer == 0` is the innermost
    /// frame itself; a link leaving the chain answers `None`.
    ///
    pub(super) fn outer_level(&self, outer: usize) -> Option<usize> {
        let mut level = self.frames.len().checked_sub(1)?;
        for _ in 0..outer {
            level = level.checked_sub(self.frames[level].lexical_outer()?)?;
        }
        Some(level)
    }

    ///
    /// Adopt the join-validated kept-`C` claims onto the innermost frame
    /// (the resume overlay — see `specialized_compile`).
    ///
    pub(super) fn overlay_kept_constants_innermost(&mut self, joined: &SlotState) {
        FrameRef::make_mut(self.frames.last_mut().unwrap()).overlay_kept_constants(joined);
    }

    ///
    /// Keep the innermost frame's float locals deferred to the spill
    /// homes *entry* holds them in (the no-return-path resume — see
    /// `specialized_compile`).
    ///
    pub(super) fn keep_deferred_homes_innermost(&mut self, entry: &SlotState) {
        FrameRef::make_mut(self.frames.last_mut().unwrap()).keep_deferred_homes(entry);
    }

    ///
    /// Bind an outer frame's slot to `Sf(Float)` in the spill home
    /// *fpr*, for the loop-entry adoption, whose owner is found by trace
    /// position. The id comes from the owner's frame-global ledger and
    /// may lie past this file's length: grow it so the id resolves (the
    /// merge machinery reconciles differing lengths between sibling
    /// clones, `grow_fpr_to`).
    ///
    pub(super) fn set_outer_sf_at(&mut self, pos: usize, slot: SlotId, fpr: FPReg) {
        let frame = FrameRef::make_mut(&mut self.frames[pos]);
        frame.grow_fpr_to(fpr.0 + 1);
        frame.set_Sf(slot, fpr, SfGuarded::Float);
    }

    ///
    /// An upper bound on how many times one recorded loop back edge over
    /// this chain can change before it has nowhere left to go — the
    /// length of the longest chain the back-edge fixpoint
    /// (`analyse_backedge_fixpoint`) can climb, per loop head.
    ///
    /// A back edge is compared by `equiv`: every slot of every frame
    /// through its type, plus each frame's invariant flags. A slot moves
    /// at most [`LINK_MODE_CHAIN`] times and a flag once (the join only
    /// ever clears it), and a head's first recording is one more step.
    ///
    /// The bound depends on the number of slots, not on the number of
    /// loop heads alone: a type reaches one more slot per walk when the
    /// body copies along a chain of locals (`a0 = a1; a1 = a2; ...`), so
    /// a body with *n* such locals needs *n* + 1 walks to settle.
    ///
    pub(super) fn backedge_chain_len(&self) -> usize {
        let slots: usize = self
            .frames
            .iter()
            .map(|f| f.slot_state().slots_len())
            .sum();
        LINK_MODE_CHAIN * slots + Invariants::FLAGS * self.frames.len() + 1
    }

    pub(super) fn depth(&self) -> usize {
        self.frames.len()
    }

    ///
    /// Grow the file of the frame at chain position *pos* to *len* —
    /// the resume-time sync with the frame's home ledger
    /// (`JitStackFrame::spill_home_watermark`): every id the ledger has
    /// issued stays reserved in the file, so a home whose claim was
    /// dropped at a join is never re-issued to a transient.
    ///
    pub(super) fn grow_frame_fpr_to(&mut self, pos: usize, len: usize) {
        // Growing to the current length must not break sharing.
        if self.frames[pos].fpr_len() < len {
            FrameRef::make_mut(&mut self.frames[pos]).grow_fpr_to(len);
        }
    }

    ///
    /// Position-addressed widen, for replaying a `widened_outer_log`
    /// delta onto a chain (the no-return-path fallback in
    /// `specialized_compile`). Positions past the chain's end are
    /// frames that no longer exist — ignored.
    ///
    pub(super) fn invalidate_at(&mut self, pos: usize, slot: SlotId) {
        if let Some(frame) = self.frames.get_mut(pos) {
            FrameRef::make_mut(frame).invalidate_slot(slot);
        }
    }

    pub(super) fn innermost_clone(&self) -> AbstractFrame {
        (**self.frames.last().unwrap()).clone()
    }

    pub(super) fn chain_prefix(&self, pos: usize) -> Vec<FrameRef> {
        debug_assert!(pos < self.frames.len());
        self.frames[..=pos].to_vec()
    }

    pub(super) fn set_frames(&mut self, frames: Vec<FrameRef>) {
        debug_assert_eq!(frames.len(), self.frames.len());
        self.frames = frames;
    }

    /// Widen the innermost frame's `slot` to `S` (stage 1' drain: the
    /// boxed slot store made the slot current, so `S` is sound).
    #[coverage(off)] // only called from the dormant drain — see `drain_kept_outer_views`
    pub(super) fn invalidate_innermost(&mut self, slot: SlotId) {
        FrameRef::make_mut(self.frames.last_mut().unwrap()).invalidate_slot(slot);
    }

    ///
    /// Stage-A use propagation, state side: land a raw-f64 read of the
    /// slot *outer* lexical levels out on the owner frame's mark bits.
    /// The marks then travel exactly like any other monotone hint —
    /// through joins (ORed), return chains, and the resume overlay.
    ///
    pub(super) fn mark_outer_float_read(&mut self, outer: usize, slot: SlotId) {
        if let Some(level) = self.outer_level(outer) {
            // A monotone hint: skip the copy-on-write when already set.
            if !self.frames[level].subtree_float_read(slot) {
                FrameRef::make_mut(&mut self.frames[level]).mark_subtree_float_read(slot);
            }
        }
    }

    pub(super) fn widen_outer_slot(&mut self, outer: usize, slot: SlotId) {
        if outer == 0 {
            return;
        }
        if let Some(level) = self.outer_level(outer) {
            FrameRef::make_mut(&mut self.frames[level]).invalidate_slot(slot);
        }
    }

    ///
    /// The class of the local *slot* of the frame *outer* levels out,
    /// where the frame's state has one that a value cannot leave:
    /// Integer for a Fixnum, Float.
    ///
    /// The state of a suspended frame is kept current for what this
    /// compilation stores into it (`widen_outer_slot`,
    /// `type_outer_slot`) and for the blocks that leave the unit
    /// (`unbox_to_S_for_outgoing_block`, which gives up the class of
    /// every local a block assigns). It is not for an object that is
    /// given a singleton class while the frame is suspended
    /// (`settle_class_proofs` sees to that when the frame resumes), so
    /// the class of a heap object is not answered here.
    ///
    pub(super) fn outer_stable_class(&self, outer: usize, slot: SlotId) -> Option<Guarded> {
        match self.outer_mode(outer, slot)? {
            LinkMode::S(guarded @ (Guarded::Fixnum | Guarded::Float)) => Some(guarded),
            _ => None,
        }
    }

    ///
    /// The value of the innermost frame's *src* was just stored into the
    /// local *slot* of the frame *outer* levels out, in its slot: the
    /// frame's state in this chain says so, where the class is one
    /// [`Self::outer_stable_class`] answers.
    ///
    /// Called right after [`Self::widen_outer_slot`], which left the slot
    /// `S(Value)`.
    ///
    pub(super) fn type_outer_slot(&mut self, outer: usize, slot: SlotId, src: SlotId) {
        // A parameter that may not have been passed (`MaybeNone`) has no
        // class to ask for.
        let guarded = matches!(
            self.mode(src),
            LinkMode::S(_) | LinkMode::Sf(_, _) | LinkMode::F(_) | LinkMode::C(_)
        )
        .then(|| self.guarded(src));
        if let Some(guarded @ (Guarded::Fixnum | Guarded::Float)) = guarded
            && let Some(level) = self.outer_level(outer)
        {
            let frame = FrameRef::make_mut(&mut self.frames[level]);
            debug_assert!(matches!(frame.mode(slot), LinkMode::S(Guarded::Value)));
            frame.set_mode(slot, LinkMode::S(guarded));
        }
    }



    ///
    /// Bridge every frame of this compilation to *target*, not just the
    /// innermost one.
    ///
    /// A block handed out of the unit can store into an outer frame's
    /// local, so an outer slot's mode can differ between two paths into a
    /// merge exactly as an inner one can. Same rules per frame; only the
    /// emitted store differs, since an outer slot is addressed through the
    /// frame chain — though beyond the innermost frame that comes to
    /// nothing emitted; see [`AbstractFrame::bridge_at`].
    ///
    /// Nothing is reported to the context here. A bridge relocates or
    /// materialises a value; it never *changes* one, so it has nothing to
    /// tell the frame that owns the slot. Only a store the compiler cannot
    /// see behind does — `store_dynvar` and `unbox_to_S_for_outgoing_block`.
    ///
    pub(super) fn gen_bridge_all(
        mut self,
        ir: &mut AsmIr,
        target: &[FrameRef],
        pc: BytecodePtr,
        sur: &ChainSurrender,
    ) {
        #[cfg(feature = "jit-debug")]
        eprintln!("      from:{:?}", &self);
        let depth = self.frames.len();
        debug_assert_eq!(depth, target.len());
        for (level, tgt) in target.iter().enumerate().rev() {
            // Identity fast path: bridging a frame to itself moves
            // nothing — a pointer compare instead of a slot walk over
            // every suspended frame at every merge edge.
            if FrameRef::ptr_eq(&self.frames[level], tgt) {
                continue;
            }
            let tgt: &SlotState = tgt;
            // `level` counts from the outermost frame; `outer` is the
            // distance from the innermost, which is what the frame-chain
            // addressing takes.
            let outer = depth - 1 - level;
            let frame = FrameRef::make_mut(&mut self.frames[level]);
            // The target may have allocated more spill slots than us (a
            // sibling branch reached the merge with a wider spill region).
            // Grow to match so a `LinkMode::F(VirtFPReg(N))` in `tgt` with
            // `N` past our length can be looked up without panicking.
            frame.grow_fpr_to(tgt.fpr_len());
            // Locals only beyond the innermost frame: an outer frame's
            // temps lie under the callee frame that sits on top of them,
            // so a bridge must never write there.
            let slots = if outer == 0 {
                frame.all_regs()
            } else {
                frame.locals()
            };
            for slot in slots {
                frame.bridge_at(ir, tgt, slot, pc, outer, sur, level);
            }
        }
    }

    ///
    /// Whether [`Self::gen_bridge_all`] to *target* creates a deopt exit.
    /// Only the innermost frame's bridge can: an outer frame's is pure
    /// state (`AbstractFrame::bridge_at`).
    ///
    pub(super) fn bridge_deopts(&self, target: &[FrameRef]) -> bool {
        let (Some(src), Some(tgt)) = (self.frames.last(), target.last()) else {
            return false;
        };
        !FrameRef::ptr_eq(src, tgt) && src.all_regs().any(|slot| src.bridge_deopts(tgt, slot))
    }

    ///
    /// Home every unboxed local of *this* frame in its slot, keeping the
    /// rest of the abstract state — each `C` and each `Sf` view included.
    ///
    /// Only for a callee whose every store into this frame the compiler
    /// can see; the bet is confirmed after the fact in `specialized_iseq`.
    ///
    #[allow(non_snake_case)]
    pub(super) fn locals_unbox_to_S_keeping_claims(
        &mut self,
        ir: &mut AsmIr,
        slot_current: impl Fn(SlotId) -> bool,
    ) {
        // The callee's float stores into a local refresh the local's
        // register (its raw-f64 home) in place, so the register must be
        // that local's alone. Slots copied from one float share it (`t =
        // a; u = a`), and a store into one then changed the others: `m {
        // t -= 0.5; u += t }` added `t` to itself. A local that shares
        // its register gives the claim up here (boxed into its slot if
        // it was not); the last of the sharers keeps the register.
        for i in self.locals() {
            if let LinkMode::F(fpr) | LinkMode::Sf(fpr, _) = self.mode(i)
                && self.fpr_shared(fpr, i)
            {
                self.write_back(ir, i, Keep::Type);
            }
        }
        // A float local *slot_current* names crosses the call boxed in
        // its slot as well (`Sf`), not as a deferred `F(spill home)`:
        // the callee's stores then keep the slot current
        // (`context::NoDeferral`).
        for i in self.locals() {
            if matches!(self.mode(i), LinkMode::F(_)) && slot_current(i) {
                self.write_back(ir, i, Keep::All);
            }
        }
        for i in self.locals() {
            self.write_back(ir, i, Keep::Claims);
        }
    }

    ///
    /// The same over the frames an outgoing block can actually reach:
    /// its home frame (chain position `home_level`) and the home's
    /// *lexical* ancestors, keeping no constant there.
    ///
    /// What a call that hands a block to a callee outside this unit needs.
    /// The block is compiled on its own, so its stores never reach
    /// `store_dynvar`'s hook — but the frames those stores (and reads)
    /// can land in are exactly the block's own outer chain, which is the
    /// home's lexical chain, not the whole state chain. A suspended
    /// *method* caller outside that chain keeps its views and claims —
    /// the same reachability argument `unbox_to_S_at` already makes for
    /// the pool-`F` binding, and the blanket walk's demotion of those
    /// frames was pure pessimization (the same lesson
    /// `unset_lexical_no_capture_guard` records for the invariants).
    ///
    /// `home_level == None` means the block's home lies outside this
    /// unit (the root's own block argument reaching a generic `yield`):
    /// no in-chain frame is reachable, so only the adoption barrier is
    /// raised — mirroring what an explicit `&blk` hand-off has always
    /// done (`compile_method_call`'s entry).
    ///
    #[allow(non_snake_case)]
    pub(super) fn unbox_to_S_for_outgoing_block(
        &mut self,
        jitctx: &mut JitContext,
        ir: &mut AsmIr,
        home_level: Option<usize>,
    ) {
        // Stage-C loop adoption: a block leaves the unit here — its
        // runtime stores bypass every compile-time widen hook, and its
        // lexical chain can reach frames this state chain does not
        // (a forwarded block's home). No outer view adopts across this.
        jitctx.set_outer_claim_barrier();
        let Some(home_level) = home_level else {
            return;
        };
        let depth = self.frames.len();
        let levels = self.home_chain(home_level);
        let mut widened = vec![];
        for &level in &levels {
            let outer = depth - 1 - level;
            for i in self.frames[level].locals() {
                match FrameRef::make_mut(&mut self.frames[level]).unbox_to_S_at(ir, i, outer) {
                    crate::codegen::jitgen::state::slot::OuterBarrier::Kept => {}
                    crate::codegen::jitgen::state::slot::OuterBarrier::Widened => {
                        widened.push((level, i));
                    }
                    crate::codegen::jitgen::state::slot::OuterBarrier::BoxHome(fpr) => {
                        // Stage 1'': the deferred home's slot is stale and
                        // the outgoing block can read it — box the home
                        // into the slot through the chain, on this (the
                        // only) path into the call. Addressing is still
                        // valid here: the claim was created under the
                        // no-capture invariant, and this site's own unset
                        // happens after the barrier.
                        let (ids, extra) = jitctx.specialized_ids_at_pos(level);
                        if let Some(home) = jitctx.outer_fpr_home_hint_at_pos(level, fpr) {
                            ir.push(crate::codegen::jitgen::asmir::AsmInst::BoxOuterHomeToDynVar {
                                home: Box::new(home),
                                offset: crate::codegen::jitgen::DynVarOffset::Hint { ids, extra },
                                reg: i,
                                at_break: false,
                            });
                        }
                        widened.push((level, i));
                    }
                }
            }
        }
        // The chain's positions align with the context's `stack_frame`
        // (join unification, step B2), so the report is positional.
        for (pos, slot) in widened {
            jitctx.widen_outer_at_pos(pos, slot);
        }
        self.forget_block_assigned_classes(jitctx, home_level);
    }

    ///
    /// The frames a block whose home is chain position *home_level* can
    /// store to: the home and its lexical ancestors, innermost first —
    /// the same walk as `unset_lexical_no_capture_guard`.
    ///
    fn home_chain(&self, home_level: usize) -> Vec<usize> {
        let mut levels = vec![];
        let mut level = home_level;
        loop {
            levels.push(level);
            match self.frames[level].lexical_outer() {
                Some(o) if level >= o && o > 0 => level -= o,
                _ => break,
            }
        }
        levels
    }

    ///
    /// A block whose home is chain position *home_level* runs, or may
    /// run, where the compiler does not see its stores: keep no class
    /// for a local it can assign, in its home and in the home's lexical
    /// ancestors.
    ///
    /// Which locals those are is a property of the bytecode
    /// (`ISeqInfo::block_assigned`: the targets of the `StoreDynVar`s
    /// that address the frame), so a local the block only reads keeps
    /// what is known of it. Another way to write the slot from outside
    /// the unit is through a Binding or a Proc, and that moves the frame
    /// to the heap, which the capture guard after the call answers with
    /// a deopt.
    ///
    /// Before this the class survived the call (`Keep::Type`), and `k =
    /// n + 1; catch(:x) { k = nil }; k > 0` compared `nil` as an Integer
    /// (#3380).
    ///
    pub(super) fn forget_block_assigned_classes(
        &mut self,
        jitctx: &mut JitContext,
        home_level: usize,
    ) {
        let depth = self.frames.len();
        for level in self.home_chain(home_level) {
            let assigned = jitctx.block_assigned_at_pos(level);
            if assigned.is_empty() {
                continue;
            }
            for slot in self.frames[level].locals() {
                if assigned.contains(slot)
                    && FrameRef::make_mut(&mut self.frames[level]).forget_class(slot)
                    && level + 1 < depth
                {
                    jitctx.widen_outer_at_pos(level, slot);
                }
            }
        }
    }

    ///
    /// Before a `break` or a non-local `return` whose landing is the
    /// frame at chain position *landing*: box every stage-1'' deferred
    /// home of the frames the exit resumes, that frame and everything
    /// under it, into its slot.
    ///
    /// The exit returns straight into the landing frame's call-site
    /// continuation, past every return segment, so none of the surrender
    /// writes a return join emits runs on this path. This path is an
    /// edge of that join all the same (`JitContext::record_exit_edge`),
    /// and the join can say plain `S` for a slot whose current value
    /// this path wrote only to the home: `y = 1.0; my_once { y += 1.0;
    /// break }; y` read the stale slot. Boxing here makes the slot
    /// current while the home stays current too, so whichever the
    /// continuation reads is right. The modes are left alone: this path
    /// ends at the exit.
    ///
    /// Every frame, not only the landing frame's lexical chain: a frame
    /// the exiting block cannot reach has its locals stored by the
    /// blocks that can, on the same path.
    ///
    pub(super) fn box_deferred_homes_before_exit(
        &self,
        jitctx: &mut JitContext,
        ir: &mut AsmIr,
        landing: usize,
    ) {
        for level in 0..=landing {
            for i in self.frames[level].locals() {
                if let LinkMode::F(fpr) = self.frames[level].mode(i)
                    && fpr.0 >= crate::codegen::PHYS_FPR_POOL
                    && let Some(home) = jitctx.outer_fpr_home_hint_at_pos(level, fpr)
                {
                    let (ids, extra) = jitctx.specialized_ids_at_pos(level);
                    ir.push(crate::codegen::jitgen::asmir::AsmInst::BoxOuterHomeToDynVar {
                        home: Box::new(home),
                        offset: crate::codegen::jitgen::DynVarOffset::Hint { ids, extra },
                        reg: i,
                        at_break: true,
                    });
                    jitctx.note_break_box(level, i, fpr);
                }
            }
        }
    }

    /// Chain position of the innermost (current) frame.
    pub(super) fn innermost_level(&self) -> usize {
        self.frames.len() - 1
    }

    pub(super) fn equiv(&self, other: &Self) -> bool {
        self.frames
            .iter()
            .zip(other.frames.iter())
            .all(|(lhs, rhs)| FrameRef::ptr_eq(lhs, rhs) || lhs.equiv(rhs))
    }

    ///
    /// Which way a loop's recorded back edge moved when `self` (the newer
    /// back edge) replaced `older`, in the order [`Self::equiv`] sees:
    /// every slot through [`LinkMode::climbs_to`], every invariant flag
    /// with cleared above set. `jit-log` statistics only
    /// (`doc/fixpoint_engine_plan.md` §2.4, step B).
    ///
    #[cfg(feature = "jit-log")]
    pub(super) fn climb_direction(&self, older: &Self) -> ClimbDirection {
        if self.frames.len() != older.frames.len() {
            return ClimbDirection::Incomparable;
        }
        let pairs = || self.frames.iter().zip(older.frames.iter());
        let up = pairs().all(|(new, old)| old.climbs_to(new));
        let down = pairs().all(|(new, old)| new.climbs_to(old));
        match (up, down) {
            (true, false) => ClimbDirection::Rise,
            (false, true) => ClimbDirection::Descent,
            (true, true) => ClimbDirection::Same,
            (false, false) => ClimbDirection::Incomparable,
        }
    }

    pub(super) fn unset_no_capture_guard(&mut self, jitctx: &mut JitContext) {
        jitctx.unset_outer_no_capture_guard();
        self.unset_lexical_no_capture_guard();
    }

    ///
    /// Drop the no-capture invariant on the frames a capture born here
    /// can actually reach: this frame and its *lexical* ancestors (the
    /// handed block's home chain) — the state-side twin of
    /// [`JitContext::unset_outer_no_capture_guard`]'s walk. Unsetting
    /// every trace frame instead (the old blanket) poisoned suspended
    /// method callers a capture cannot touch, and — since only the
    /// innermost is ever re-proved by its own guards — permanently
    /// degraded the live chain's invariants relative to the parked
    /// copies, which is what broke the specialized dynvar addressing
    /// when nested compiles started reading the live chain.
    ///
    ///
    /// The re-proving twin of [`Self::unset_lexical_no_capture_guard`]:
    /// after a capture guard passes, this frame *and its lexical
    /// ancestors* are proven un-captured — the guard's meta check covers
    /// ancestor promotions too (an ancestor's `move_frame_to_heap`
    /// tombstones the frame, see `branch_if_captured`), which is exactly
    /// the property the specialized rbp-relative outer access needs.
    /// Re-proving only the innermost (the old behavior) left the live
    /// chain's outer flags permanently false after the conservative
    /// per-call unset, killing the specialized addressing in loop bodies.
    ///
    pub(super) fn set_lexical_no_capture_guard(&mut self) {
        let mut level = self.frames.len() - 1;
        loop {
            // Monotone bit: skip the copy-on-write when already set, so a
            // re-proof does not fork a shared frame for a no-op.
            if !self.frames[level].no_capture_guard() {
                FrameRef::make_mut(&mut self.frames[level]).set_no_capture_guard();
            }
            match self.frames[level].lexical_outer() {
                Some(o) if level >= o => level -= o,
                _ => break,
            }
        }
    }

    pub(super) fn unset_lexical_no_capture_guard(&mut self) {
        let mut level = self.frames.len() - 1;
        loop {
            if self.frames[level].no_capture_guard() {
                FrameRef::make_mut(&mut self.frames[level]).unset_no_capture_guard();
            }
            match self.frames[level].lexical_outer() {
                Some(o) if level >= o => level -= o,
                _ => break,
            }
        }
    }

    /// The mode *slot* has in the frame *outer* levels out, if that frame
    /// belongs to this compilation.
    ///
    /// The live chain's Float-guarded `Sf` view of the slot *outer*
    /// lexical levels out, if it holds one — the path-sensitive
    /// replacement for the parked-copy consultation (B3b): an `Sf` here
    /// means every path into this program point kept the home current.
    ///
    pub(super) fn outer_sf_float(&self, outer: usize, slot: SlotId) -> Option<FPReg> {
        match self.outer_mode(outer, slot)? {
            LinkMode::Sf(fpr, SfGuarded::Float) => Some(fpr),
            _ => None,
        }
    }

    ///
    /// The live chain's raw-f64 home of the slot *outer* lexical levels
    /// out, if it holds one — `Sf(Float)` (home and slot both current) or
    /// a stage-1'' deferred `F(spill home)` (home current, slot stale).
    /// Either licenses a home-directed read; only `Sf` licenses the
    /// slot-reading alias (stage B).
    ///
    pub(super) fn outer_float_home(&self, outer: usize, slot: SlotId) -> Option<FPReg> {
        match self.outer_mode(outer, slot)? {
            LinkMode::Sf(fpr, SfGuarded::Float) => Some(fpr),
            LinkMode::F(fpr) if fpr.0 >= crate::codegen::PHYS_FPR_POOL => Some(fpr),
            _ => None,
        }
    }

    ///
    /// Stage 1'' — defer the boxing of a float store into the frame
    /// *outer* levels out: the owner's `Sf(spill home)` weakens to
    /// `F(home)` (home authoritative, slot stale). The caller emits only
    /// the raw home refresh; the boxed slot store moves to the surrender
    /// paths (return-join demotions, the claim barrier) and the deopt
    /// write-backs (an `F` entry boxes from its spill slot natively).
    ///
    pub(super) fn defer_outer_boxing_to(&mut self, outer: usize, slot: SlotId, hfpr: FPReg) {
        debug_assert!(hfpr.0 >= crate::codegen::PHYS_FPR_POOL);
        if let Some(level) = self.outer_level(outer) {
            let frame = FrameRef::make_mut(&mut self.frames[level]);
            match frame.mode(slot) {
                // Already deferred to this home by an earlier store.
                LinkMode::F(fpr) if fpr == hfpr => {}
                // Upgrade (spill `Sf` keeps its home) or migrate (a pool
                // view moves to the fresh ledger home the caller's store
                // initializes).
                LinkMode::Sf(_, SfGuarded::Float) | LinkMode::F(_) => {
                    frame.grow_fpr_to(hfpr.0 + 1);
                    frame.set_F(slot, hfpr);
                }
                m => debug_assert!(false, "defer_outer_boxing_to on {m:?}"),
            }
        }
    }

    pub(super) fn outer_mode(&self, outer: usize, slot: SlotId) -> Option<LinkMode> {
        if outer == 0 {
            return None;
        }
        Some(self.frames[self.outer_level(outer)?].mode(slot))
    }

    pub(super) fn outer_no_capture_guard(&self, outer: usize) -> Option<bool> {
        Some(self.frames[self.outer_level(outer)?].no_capture_guard())
    }

    /// [`AbstractFrame::set_entry_pin`] on the innermost frame, leaving
    /// the frame alone when it already carries that pin. A block with one
    /// entry starts from that entry's own frame, still shared with the
    /// entry until its bridge is done, and writing the pin it already has
    /// (none, outside a pinned loop) would copy the frame for nothing.
    pub(in crate::codegen::jitgen) fn set_entry_pin(
        &mut self,
        slots: crate::codegen::jitgen::gp_alloc::PinSlots,
    ) {
        let frame: &AbstractFrame = self;
        let (new, old) = (frame.entry_pin(slots), frame.gp_regfile.pins());
        let same = new.iter().zip(old.iter()).all(|pair| match pair {
            (None, None) => true,
            (Some(a), Some(b)) => a.reg == b.reg && a.slot == b.slot && a.valid == b.valid,
            _ => false,
        });
        if !same {
            std::ops::DerefMut::deref_mut(self).set_entry_pin(slots);
        }
    }

    pub(super) fn join_entries(entries: &[BranchEntry]) -> Self {
        let mut merge_ctx = entries.last().unwrap().state.clone();
        for BranchEntry { state, .. } in entries.iter() {
            merge_ctx.join(state);
        }
        merge_ctx
    }

}

///
/// Context of an each basic block.
///
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub(crate) struct AbstractFrame {
    /// current program counter on the bytecode.
    pc: Option<BytecodePtr>,
    /// state stack slots.
    slot_state: SlotState,
    /// stack top register.
    next_sp: SlotId,
    /// assumptions
    invariants: Invariants,
    /// K1 keyword deferral: the forwarding-trampoline `**kwrest` slot
    /// whose materialization is deferred to the consumer. Fixed for the
    /// compile unit (set once at frame creation), so it lives here next
    /// to the other per-frame constants rather than in the per-path slot
    /// state. The slot's `LinkMode` stays at its baseline (`S`): when
    /// the deferral activates the caller-side `set_arguments` physically
    /// stores a real `nil` there (GC-safe) and the consumer routes from
    /// the caller's kw window; deopts rebuild the Hash via
    /// `forward_kwrest`. When it does *not* activate the caller builds
    /// the Hash normally and the (still-`S`) slot holds it — no spurious
    /// `C(nil)` write-back can clobber it. The annotation only routes
    /// the consumer and adds the deopt materialization while live. (The
    /// rest `Array` is an elided object, `VirtualSrc::CallerSlots`, in
    /// the slot state.)
    deferred_forward: Option<DeferredForward>,
    /// The `**kwrest` table of a specialized callee
    /// (`JitContext::caller_kw_table`), fixed for the compile unit like
    /// `deferred_forward`: a forward of the `**kwrest` knows from it that
    /// the parameter is empty.
    caller_kw: Option<(SlotId, Box<[(IdentId, SlotId)]>)>,
    /// Chain-relative distance to this frame's *lexical* parent within
    /// the state chain (`None` for a method / the chain root) — the
    /// state-side twin of `JitStackFrame::outer`, set when the frame
    /// enters a chain. Dynvar addressing walks these links instead of
    /// assuming the chain holds only lexical ancestors, which is what
    /// lets the chain grow to the whole trace (join unification).
    lexical_outer: Option<usize>,
}

///
/// Per-level chain addressing for bridge-time stage-1'' surrender writes
/// — built by [`JitContext::chain_surrender_table`], consumed by
/// [`AbstractFrame::bridge_at`]'s deferred-`F` demotion arms.
///
pub(super) struct ChainSurrender {
    /// `(ids, extra, owner unit)` per chain level; `None` for the
    /// innermost frame.
    pub(super) per_level: Vec<Option<(Vec<crate::codegen::jitgen::context::SpecializedId>, usize, crate::codegen::jitgen::context::SpecializedId)>>,
    /// The analysis pass emits no surrender write, so its table carries
    /// no addressing.
    pub(super) analysis: bool,
}

impl ChainSurrender {
    ///
    /// Emit the box-from-home surrender write for the deferred `F(spill)`
    /// claim of *slot* on the frame at chain position *level*. Returns
    /// false when the table has no addressing for that level (never the
    /// case for a genuinely suspended frame).
    ///
    pub(super) fn emit_box(
        &self,
        ir: &mut AsmIr,
        level: usize,
        fpr: FPReg,
        slot: SlotId,
    ) -> bool {
        if self.analysis {
            return true;
        }
        let Some(Some((ids, extra, owner))) = self.per_level.get(level) else {
            return false;
        };
        ir.push(crate::codegen::jitgen::asmir::AsmInst::BoxOuterHomeToDynVar {
            home: Box::new(crate::codegen::jitgen::OuterFprHome::Hint {
                ids: ids.clone(),
                extra: *extra,
                owner: *owner,
                // Unused for a spill home (only the pool save-set branch
                // reads it at resolve).
                callee: *owner,
                fpr,
                windowed: None,
            }),
            offset: crate::codegen::jitgen::DynVarOffset::Hint {
                ids: ids.clone(),
                extra: *extra,
            },
            reg: slot,
            at_break: false,
        });
        true
    }
}

impl std::ops::Deref for AbstractFrame {
    type Target = SlotState;
    fn deref(&self) -> &Self::Target {
        &self.slot_state
    }
}

impl std::ops::DerefMut for AbstractFrame {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.slot_state
    }
}

impl AbstractFrame {
    fn new(cc: &JitContext) -> Self {
        let next_sp = SlotId(cc.local_num() as u16 + 1);
        match cc.jit_type() {
            JitType::Entry => {
                let pc = cc.get_pc(BcIndex::default());
                AbstractFrame {
                    pc: Some(pc),
                    slot_state: SlotState::new_method(cc),
                    next_sp,
                    invariants: Invariants::new_entry(cc),
                    deferred_forward: cc.forward_kw_deferral(),
                    caller_kw: cc.caller_kw_table(),
                    lexical_outer: None,
                }
            }
            JitType::Loop(_) => AbstractFrame {
                pc: cc.position(),
                slot_state: SlotState::new_loop(cc),
                next_sp,
                invariants: Invariants::new_loop(),
                deferred_forward: None,
                caller_kw: None,
                lexical_outer: None,
            },
            JitType::Specialized { .. } => {
                let pc = cc.get_pc(BcIndex::default());
                AbstractFrame {
                    pc: Some(pc),
                    slot_state: SlotState::new_method(cc),
                    next_sp,
                    invariants: Invariants::new_specialized(cc),
                    deferred_forward: cc.forward_kw_deferral(),
                    caller_kw: cc.caller_kw_table(),
                    lexical_outer: None,
                }
            }
        }
    }

    fn equiv(&self, other: &Self) -> bool {
        self.slot_state.equiv(&other.slot_state) && self.invariants == other.invariants
    }

    /// A frame over *modes* alone, with default invariants
    /// ([`SlotState::for_test`]).
    #[cfg(test)]
    pub(super) fn for_test(modes: &[LinkMode]) -> Self {
        AbstractFrame {
            pc: None,
            slot_state: SlotState::for_test(modes),
            next_sp: SlotId(modes.len() as u16),
            invariants: Invariants::default(),
            deferred_forward: None,
            caller_kw: None,
            lexical_outer: None,
        }
    }

    /// [`AbstractState::climb_direction`] for one frame: `self` at or
    /// below `other`.
    #[cfg(feature = "jit-log")]
    fn climbs_to(&self, other: &Self) -> bool {
        self.slot_state.climbs_to(&other.slot_state) && self.invariants.climbs_to(&other.invariants)
    }

    ///
    /// Equality at the granularity a specialized-call memo needs: see
    /// [`SlotState::memo_eq`]. `pc`, `next_sp`, `deferred_forward` and
    /// `lexical_outer` are fixed by the call site and the inlining path
    /// a memo entry is keyed on, so comparing them costs nothing.
    ///
    pub(in crate::codegen::jitgen) fn memo_eq(&self, other: &Self) -> bool {
        self.pc == other.pc
            && self.next_sp == other.next_sp
            && self.invariants == other.invariants
            && self.deferred_forward == other.deferred_forward
            && self.caller_kw == other.caller_kw
            && self.lexical_outer == other.lexical_outer
            && self.slot_state.memo_eq(&other.slot_state)
    }

    /// See [`Self::memo_eq`].
    pub(in crate::codegen::jitgen) fn memo_hash<H: std::hash::Hasher>(&self, state: &mut H) {
        use std::hash::Hash;
        self.pc.hash(state);
        self.next_sp.hash(state);
        self.invariants.hash(state);
        self.deferred_forward.hash(state);
        self.lexical_outer.hash(state);
        self.slot_state.memo_hash(state);
    }

    pub(in crate::codegen::jitgen) fn slot_state(&self) -> &SlotState {
        &self.slot_state
    }

    pub(super) fn lexical_outer(&self) -> Option<usize> {
        self.lexical_outer
    }

    /// K1: the frame's keyword-deferral annotation, if any. Used by
    /// forwarding consumers to source-route or to veto the caller-side
    /// skip (`set_kw_vetoed`).
    pub(in crate::codegen::jitgen) fn deferred_forward_info(&self) -> Option<&DeferredForward> {
        self.deferred_forward.as_ref()
    }

    /// The `**kwrest` table of this specialized callee
    /// (`JitContext::caller_kw_table`).
    pub(in crate::codegen::jitgen) fn caller_kw_table(
        &self,
    ) -> Option<&(SlotId, Box<[(IdentId, SlotId)]>)> {
        self.caller_kw.as_ref()
    }

    pub(super) fn set_lexical_outer(&mut self, link: Option<usize>) {
        self.lexical_outer = link;
    }

    /// The bytecode being compiled — `pub(crate)` so an inline generator
    /// can record its call site in the callee frame (`ContFramePc`).
    pub(crate) fn pc(&self) -> BytecodePtr {
        self.pc.unwrap()
    }

    pub(super) fn set_pc(&mut self, pc: BytecodePtr) {
        self.pc = Some(pc);
    }

    pub(in crate::codegen::jitgen) fn set_next_sp(&mut self, slot: SlotId) {
        self.next_sp = slot;
    }

    pub(in crate::codegen::jitgen) fn next_sp(&self) -> SlotId {
        self.next_sp
    }

    pub(super) fn no_capture_guard(&self) -> bool {
        self.invariants.no_capture_guard
    }

    pub(super) fn set_no_capture_guard(&mut self) {
        self.invariants.no_capture_guard = true;
    }

    pub(super) fn unset_no_capture_guard(&mut self) {
        self.invariants.no_capture_guard = false;
    }

    pub(super) fn class_proofs_settled(&self) -> bool {
        self.invariants.class_proofs_settled
    }

    pub(super) fn set_class_proofs_settled(&mut self) {
        self.invariants.class_proofs_settled = true;
    }

    pub(super) fn class_version_guard(&self) -> bool {
        self.invariants.class_version_guard
    }

    pub(super) fn set_class_version_guard(&mut self) {
        self.invariants.class_version_guard = true;
        self.invariants.ivar_ty_guard = true;
    }

    pub(crate) fn unset_class_version_guard(&mut self) {
        self.invariants.class_version_guard = false;
        self.invariants.class_proofs_settled = false;
        self.invariants.ivar_ty_guard = false;
    }

    /// See `Invariants::ivar_ty_guard`.
    pub(super) fn ivar_ty_guard(&self) -> bool {
        self.invariants.ivar_ty_guard
    }

    /// Is `self`'s ivar slot *ivarid* proven set here? (See
    /// `Invariants::self_ivars_set`.)
    pub(super) fn self_ivar_set(&self, ivarid: IvarId) -> bool {
        let i = ivarid.get();
        i < 64 && self.invariants.self_ivars_set & (1 << i) != 0
    }

    /// `self`'s ivar slot *ivarid* is set from here on.
    pub(super) fn set_self_ivar_set(&mut self, ivarid: IvarId) {
        let i = ivarid.get();
        if i < 64 {
            self.invariants.self_ivars_set |= 1 << i;
        }
    }

    /// The loop head is entered with the class version checked: every
    /// forward entry checks it in its bridge (`JitContext::incoming_context`)
    /// and the back edge arrives with it checked whatever the head had.
    pub(super) fn set_loop_head_version_guard(&mut self, ivar_ty_guard: bool) {
        self.invariants.class_version_guard = true;
        self.invariants.ivar_ty_guard = ivar_ty_guard;
    }

    /// Make the next `guard_class_version` emit even though the version
    /// was checked already (for `ivar_ty_guard`, which one re-establishes).
    pub(super) fn force_class_version_recheck(&mut self) {
        self.invariants.class_version_guard = false;
    }

    pub(super) fn const_version_guard(&self) -> bool {
        self.invariants.const_version_guard
    }

    pub(super) fn set_const_version_guard(&mut self) {
        self.invariants.const_version_guard = true;
    }

    /// The invariants standing here, as a key
    /// (`compile/frameless_summary.rs`).
    pub(super) fn invariants_key(&self) -> InvariantsKey {
        InvariantsKey(self.invariants.clone())
    }

    /// The version guards standing here: class, ivar type, constant.
    pub(super) fn version_guards(&self) -> [bool; 3] {
        let inv = &self.invariants;
        [
            inv.class_version_guard,
            inv.ivar_ty_guard,
            inv.const_version_guard,
        ]
    }

    /// Start a frameless callee from the version guards its caller holds
    /// at the call (`AsmInfo::entry_guards`): nothing runs between the
    /// call site and the callee's entry, and a miss of the caller's guard
    /// leaves the whole unit.
    pub(super) fn adopt_version_guards(&mut self, [class, ivar_ty, constant]: [bool; 3]) {
        let inv = &mut self.invariants;
        inv.class_version_guard |= class;
        inv.ivar_ty_guard |= ivar_ty;
        inv.const_version_guard |= constant;
    }

    pub(crate) fn unset_const_version_guard(&mut self) {
        self.invariants.const_version_guard = false;
    }

    pub(super) fn unset_side_effect_guard(&mut self) {
        self.invariants.side_effect_guard = false;
    }

    /// Nothing observable has happened in this frame yet (see
    /// `Invariants::side_effect_guard`).
    pub(super) fn side_effect_guard(&self) -> bool {
        self.invariants.side_effect_guard
    }

    pub(super) fn as_return(&self, slot: SlotId) -> ReturnState {
        let ret = self.mode(slot).as_return();
        ReturnState {
            ret,
            invariants: self.invariants.clone(),
            same_self: false,
        }
    }

    /// The return state of a plain `return` of an elided object to a call
    /// site that discards the result (`doc/escape_analysis.md` §8): an
    /// instance of the object's class, under this state's invariants.
    /// The discarding call site ignores the value claim.
    pub(super) fn as_return_virtual(&self, src: VirtualSrc) -> ReturnState {
        ReturnState {
            ret: ReturnValue::from_guarded(Guarded::from_class(src.class_id())),
            invariants: self.invariants.clone(),
            same_self: false,
        }
    }

    /// A return state with no compile-time claim about the value.
    pub(super) fn as_return_any(&self) -> ReturnState {
        ReturnState {
            ret: ReturnValue::Value,
            invariants: self.invariants.clone(),
            same_self: false,
        }
    }

    /// [`Self::as_return`], but a slot with no value yet claims nothing
    /// instead of being an error — for an exit that may be taken before
    /// its operand is defined.
    pub(super) fn as_return_or_any(&self, slot: SlotId) -> ReturnState {
        match self.mode(slot) {
            LinkMode::MaybeNone | LinkMode::None | LinkMode::V => self.as_return_any(),
            _ => self.as_return(slot),
        }
    }

    /// *claim*'s value claim under *this* state's invariants — for a
    /// spliced non-local exit (issue #1185): the value the exit's
    /// `EnsureEnd` delivers is exactly the one the exit had in its slot,
    /// so the claim the exit's own state made about it holds at delivery;
    /// the invariants do not travel, because the `ensure` bodies run in
    /// between, and are this state's — the delivering `EnsureEnd`'s.
    ///
    /// The delivering frame need not be the one whose call the exit
    /// returns from, so its `self_ivars_set` (about its own `self`) is
    /// dropped.
    pub(super) fn as_return_like(&self, claim: &ReturnState) -> ReturnState {
        ReturnState {
            ret: claim.ret,
            invariants: Invariants {
                self_ivars_set: 0,
                ..self.invariants.clone()
            },
            same_self: false,
        }
    }

    pub(crate) fn def_rax2acc(&mut self, ir: &mut AsmIr, dst: impl Into<Option<SlotId>>) {
        self.def_reg2acc(ir, GP::Rax, dst);
    }

    /// Define `dst` from the call result in rax, for a call that may capture
    /// (heap-move) this frame. The result is stored to `dst`'s home via the
    /// **LFP (r14)** rather than parked in a GP-pool register or written
    /// rbp-relative: if the callee captured the frame (e.g. turned a block into
    /// a Proc), the live frame afterwards is the heap copy that the LFP points
    /// at, and an rbp-relative store would land on the abandoned stack frame —
    /// losing the result (the capture-deopt re-homes only register-resident
    /// slots, so an `S` slot stored rbp-relative is never re-homed). Skipping
    /// the pool keeps this correct with an empty `GP_ALLOC_POOL` too.
    pub(crate) fn def_rax2acc_capturing(
        &mut self,
        ir: &mut AsmIr,
        dst: impl Into<Option<SlotId>>,
    ) {
        if let Some(dst) = dst.into() {
            ir.reg2lfp_stack(GP::Rax, dst);
            self.def_S_guarded(dst, slot::Guarded::Value);
        }
    }

    /// Define `dst` from a call/yield result in rax: the result is stored
    /// to `dst`'s stack home (rbp-relative). It is a general `Value` of
    /// unknown class (`dst` is set to `Guarded::Value`), so the first integer
    /// op to consume it re-guards. Only sound when the frame is *not*
    /// capturable — a capturing call must use `def_rax2acc_capturing`
    /// (LFP-relative store).
    pub(crate) fn def_rax2gp(&mut self, ir: &mut AsmIr, dst: impl Into<Option<SlotId>>) {
        if let Some(dst) = dst.into() {
            ir.reg2stack(GP::Rax, dst);
            self.def_S_guarded(dst, slot::Guarded::Value);
        }
    }

    /// Allocate a pool GP register to receive a freshly-produced general `Value`
    /// for `dst`: clear `dst`'s stale link (refining it to `guarded`), evict and
    /// spill a victim resident if the pool is full, and return the (still
    /// **unbound**) register. The caller emits the value-producing instruction
    /// into it and then calls [`Self::bind_gp_resident`] — binding only after the
    /// value is in the register keeps a victim spill from clobbering it and
    /// matches the binop-result ordering.
    pub(in crate::codegen::jitgen) fn alloc_gp_for(
        &mut self,
        ir: &mut AsmIr,
        dst: SlotId,
        guarded: slot::Guarded,
    ) -> GP {
        self.def_S_guarded(dst, guarded);
        let (gp, spills) = self.gp_regfile.alloc_reg(&[]);
        for (reg, slot) in spills {
            ir.reg2stack(reg, slot);
        }
        gp
    }

    /// Bind `gp` as the live (dirty) resident of `dst` after the value has been
    /// produced in it. `dst`'s abstract type (`Guarded`) records whether it is a
    /// known fixnum, so the first integer op to consume a general-`Value` resident
    /// re-guards (`gp_ensure` keys off `is_fixnum(slot)`).
    pub(in crate::codegen::jitgen) fn bind_gp_resident(&mut self, gp: GP, dst: SlotId) {
        self.gp_regfile.bind(gp, dst, /* dirty */ true);
    }

    /// Define `dst` from a concrete (non-immediate) literal by loading it
    /// straight into a GP-pool register (a resident) rather than through rax to
    /// the stack home. The literal is a heap value (frozen String/Array/…), so
    /// the resident is `fixnum = false`; it carries its concrete guarded type.
    /// The slot is `LinkMode::S`, so it is re-homed at a deopt / GC safepoint
    /// purely as a **dirty** resident (`dirty_residents` spills the register to
    /// the stack home, where GC then scans the heap pointer), and spilled at the
    /// next `flush_gp` — exactly as the old `def_reg2acc_concrete_value` path
    /// left the pointer physically in the stack slot.
    pub(crate) fn def_lit2gp(&mut self, _ir: &mut AsmIr, dst: SlotId, v: Value) {
        // `LinkMode::C`, like a Bignum literal or a folded constant: the
        // identity is the interned literal's own, every execution. Reads
        // materialize the pointer per use (`GpLoad::Lit`, one `movabs`),
        // GC safety is the const fold's (`wb_literal` homes the pointer
        // before every safepoint) — and carrying the *value* instead of
        // just its class is what lets a consumer fold on it (a frozen
        // String literal as a Hash key bakes its digest at compile time).
        self.def_C(dst, v);
    }

    pub(crate) fn def_reg2acc(&mut self, ir: &mut AsmIr, src: GP, dst: impl Into<Option<SlotId>>) {
        self.def_reg2acc_guarded(ir, src, dst, slot::Guarded::Value)
    }

    pub(crate) fn def_reg2acc_fixnum(
        &mut self,
        ir: &mut AsmIr,
        src: GP,
        dst: impl Into<Option<SlotId>>,
    ) {
        self.def_reg2acc_guarded(ir, src, dst, slot::Guarded::Fixnum)
    }

    pub(crate) fn def_reg2acc_class(
        &mut self,
        ir: &mut AsmIr,
        src: GP,
        dst: impl Into<Option<SlotId>>,
        class: ClassId,
    ) {
        self.def_reg2acc_guarded(ir, src, dst, slot::Guarded::from_class(class))
    }

    pub(crate) fn def_reg2acc_concrete_value(
        &mut self,
        ir: &mut AsmIr,
        src: GP,
        dst: impl Into<Option<SlotId>>,
        v: Value,
    ) {
        self.def_reg2acc_guarded(ir, src, dst, Guarded::from_concrete_value(v))
    }

    pub(in crate::codegen::jitgen) fn def_reg2acc_guarded(
        &mut self,
        ir: &mut AsmIr,
        src: GP,
        dst: impl Into<Option<SlotId>>,
        guarded: slot::Guarded,
    ) {
        if let Some(dst) = dst.into() {
            // GP-pool residence (`LinkMode::G`) is abolished: with the R15
            // accumulator retired and no allocatable GP pool, a defined value
            // is always stored straight to its stack home (`LinkMode::S`).
            ir.reg2stack(src, dst);
            self.def_S_guarded(dst, guarded);
        }
    }

    ///
    /// Store a specialized call's result, as the compiled callee left it.
    ///
    /// `float_return` is the callee's own verdict
    /// ([`JitStackFrame::float_return`]), not a preference: when it holds,
    /// rax carries only a placeholder and the value is in the
    /// float-return register, so every arm below that reads rax is wrong.
    ///
    pub(in crate::codegen::jitgen) fn def_rax2acc_return(
        &mut self,
        ir: &mut AsmIr,
        dst: impl Into<Option<SlotId>>,
        return_state: Option<ReturnState>,
        float_return: bool,
    ) -> CompileResult {
        if let Some(return_state) = return_state {
            // The callee's `self_ivars_set` is about the callee's `self`:
            // this frame keeps its own, and adds the callee's only when the
            // two are the same object.
            let own = self.invariants.self_ivars_set;
            self.invariants.join(&return_state.invariants);
            self.invariants.self_ivars_set = if return_state.same_self {
                own | return_state.invariants.self_ivars_set
            } else {
                own
            };
            if float_return {
                // The callee's deopt paths never reach here (a side exit
                // under the call converts the chain, which rewrites this
                // site's return address), so the joined `ret` those paths
                // widened is not the value that arrives: what arrives is
                // always the Float the return segments emitted.
                if let Some(dst) = dst.into() {
                    let fpr = self.def_F(dst);
                    ir.float_ret_load(fpr);
                }
                return CompileResult::Continue;
            }
            match return_state.ret {
                ReturnValue::UD => {
                    ir.push(AsmInst::Unreachable);
                    return CompileResult::Cease;
                }
                // Reaching this arm means `compile_specialized_func`
                // confirmed the callee's body is genuinely deopt-free
                // (and has no rescue/ensure). Speculative `Const`
                // returns are tainted to `Value` upstream by
                // `taint_for_unmodeled_rescue`, so what arrives here is
                // a true compile-time constant — safe to fold into the
                // caller's abstract state. (No machine store happens, so
                // a capture during the call is harmless here: deopt
                // write-backs address slots via the LFP.)
                ReturnValue::Const(v) => {
                    self.def_C(dst, v);
                }
                ReturnValue::Typed(guarded) => {
                    self.def_return_store_guarded(ir, GP::Rax, dst, guarded);
                }
                ReturnValue::Value => {
                    self.def_return_store_guarded(ir, GP::Rax, dst, slot::Guarded::Value);
                }
            }
            CompileResult::Continue
        } else {
            ir.push(AsmInst::Unreachable);
            CompileResult::Cease
        }
    }

    /// Store a specialized-call / specialized-yield result from `src`.
    /// On the fast path (`no_capture_guard` holds) this is the ordinary
    /// rbp-relative slot store. When the invariant is broken — the callee
    /// may have moved this frame to the heap during the call, e.g. by
    /// capturing its own frame with `Proc.new`, which makes
    /// `materialize_escaped_block_handlers` promote this frame too when
    /// the call site passed a block literal — the store must go via the
    /// LFP (r14, reloaded from `cfp.lfp` after the call) so it lands on
    /// whichever frame is live, exactly like `def_rax2acc_capturing`.
    /// The `GuardCapture` deopt that `immediate_evict` emits afterwards
    /// only re-homes register residents, never an rbp-stored `S` slot.
    fn def_return_store_guarded(
        &mut self,
        ir: &mut AsmIr,
        src: GP,
        dst: impl Into<Option<SlotId>>,
        guarded: slot::Guarded,
    ) {
        if let Some(dst) = dst.into() {
            if self.no_capture_guard() {
                ir.reg2stack(src, dst);
            } else {
                ir.reg2lfp_stack(src, dst);
            }
            self.def_S_guarded(dst, guarded);
        }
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
    /// `deopt_pc` is where the interpreter resumes if the poll finds this
    /// frame's body evicted (`AsmIr::new_poll_deopt`): the poll's own
    /// instruction where re-executing it is harmless (`LoopStart`), the
    /// one after it where it is not (`InitMethod` fills and destructures
    /// arguments; the poll follows the prologue, so the state at the poll
    /// is exactly "about to run the next instruction").
    ///
    /// `site` is the poll's own instruction, which the poll hands over
    /// (`executor::PollSite::Compiled`): where the frame is, for the
    /// `caller` of a signal handler or a finalizer that runs at the poll.
    pub fn exec_gc(
        &self,
        ir: &mut AsmIr,
        check_stack: bool,
        site: BytecodePtr,
        deopt_pc: BytecodePtr,
    ) {
        let wb = ir.gc_write_back(self);
        let error = ir.new_error(self);
        let deopt = ir.new_poll_deopt(self, deopt_pc);
        ir.exec_gc(wb, error, deopt, site, check_stack);
    }

    ///
    /// Stack-overflow check only (no GC/preempt poll) — used at call
    /// sites, where the callee's entry poll (`InitMethod`) provides the
    /// safepoint.
    ///
    pub fn check_stack(&self, ir: &mut AsmIr) {
        self.check_stack_with(ir, false);
    }

    /// [`Self::check_stack`]; with *pure*, as the stack check of a call a
    /// frameless body may make (a leaf builtin): the overflow only raises.
    pub fn check_stack_with(&self, ir: &mut AsmIr, pure: bool) {
        let wb = ir.gc_write_back(self);
        let error = if pure {
            ir.new_error_pure(self)
        } else {
            ir.new_error(self)
        };
        ir.check_stack(wb, error);
    }
}

impl AbstractFrame {
    ///
    /// Discard slots above *next_sp*.
    ///
    /// The element slots of an elided object that is gone (materialized or
    /// dead) are dead too where they lie above the stack top — except the
    /// object's own slot *obj*, which may double as an element (the start
    /// of a Range built where it was) and now holds whatever replaced the
    /// object.
    pub(in crate::codegen::jitgen) fn discard_dead_elements(&mut self, src: VirtualSrc, obj: SlotId) {
        for slot in src.own_slots() {
            if slot != obj && slot >= self.next_sp && !self.is_virtual_src(slot) {
                self.discard(slot);
            }
        }
    }

    /// Write back the element slots `src..src+len` of an elided object in
    /// this frame, leaving a `V` one alone: that is the object's own slot
    /// doubling as its first element, whose value is on the stack already.
    pub(in crate::codegen::jitgen) fn write_back_elements(&mut self, ir: &mut AsmIr, src: SlotId, len: u16) {
        for reg in src.0..src.0 + len {
            let slot = SlotId::new(reg);
            if !matches!(self.mode(slot), LinkMode::V) {
                self.write_back(ir, slot, Keep::All);
            }
        }
    }

    pub(in crate::codegen::jitgen) fn clear_above_next_sp(&mut self) {
        self.clear_above(self.next_sp);
    }

    /// Discard the slots at and above *sp*.
    pub(in crate::codegen::jitgen) fn clear_above(&mut self, sp: SlotId) {
        self.discard_above(sp);
    }
}

// write back operations
impl AbstractFrame {
    /// Write back the given slots according to their current state.
    pub(crate) fn write_back_slots(&mut self, ir: &mut AsmIr, slot: &[SlotId]) {
        slot.iter().for_each(|r| self.write_back(ir, *r, Keep::All));
    }

    /// Flush the per-block local GP register file (the local GP allocator): spill every
    /// dirty resident to its stack home and clear the file. Called up front by
    /// every instruction that is not GP-aware, and at block boundaries, so the
    /// rest of codegen always observes a slot in its canonical stack home. The
    /// GP-aware operations that keep the file live across instructions are the
    /// integer binops (`binop_integer_gp`), the integer compares /
    /// flag-setting compares (`gen_cmp_integer_gp` / `gen_cmp_integer_flags`),
    /// concrete-literal defs (`def_lit2gp`); generic slot reads and write-backs consult the residents
    /// without flushing. A no-op when the file is empty.
    /// Snapshot the `(reg, slot)` pairs currently in the local GP file,
    /// for the call sites' direct-argument-store hints (captured just
    /// before the flush inside `get_using_fpr`; after the spill the
    /// registers still hold their slots' home-equal values). Read-only.
    pub(in crate::codegen::jitgen) fn peek_gp_residents(&self) -> Vec<(GP, SlotId)> {
        self.gp_regfile.residents()
    }

    /// The same for the loop pins that are valid: a pin register is a
    /// copy of its slot's home too, and the flush only forgets that it is.
    pub(in crate::codegen::jitgen) fn peek_valid_pins(&self) -> Vec<(GP, SlotId)> {
        self.gp_regfile
            .pins()
            .into_iter()
            .flatten()
            .filter(|p| p.valid)
            .map(|p| (p.reg, p.slot))
            .collect()
    }

    /// The pool register that holds the value of *slot*, a slot held as a
    /// `Value`: a resident's, or a valid loop pin's.
    pub(in crate::codegen::jitgen) fn gp_holding(&self, slot: SlotId) -> Option<GP> {
        if !matches!(self.mode(slot), LinkMode::S(_)) {
            return None;
        }
        self.gp_regfile.reg_of(slot)
    }

    pub(crate) fn flush_gp(&mut self, ir: &mut AsmIr) {
        // What follows may clobber the caller-saved registers, the loop
        // pin's included.
        self.gp_regfile.invalidate_pin();
        if self.gp_regfile.is_empty() {
            return;
        }
        for (reg, slot) in self.gp_regfile.take_dirty_spills() {
            ir.reg2stack(reg, slot);
        }
    }

    /// Install the loop pins of a block's entry state: `slots` are the
    /// locals the enclosing loop pins (none outside a pinned loop). The
    /// entry state claims a pin register valid wherever the slot's home is
    /// current, and every edge into the block makes it so
    /// ([`Self::bridge_pin`]).
    pub(in crate::codegen::jitgen) fn set_entry_pin(
        &mut self,
        slots: crate::codegen::jitgen::gp_alloc::PinSlots,
    ) {
        let pins = self.entry_pin(slots);
        self.gp_regfile.set_pins(pins);
    }

    /// The pins [`Self::set_entry_pin`] installs for `slots`.
    fn entry_pin(
        &self,
        slots: crate::codegen::jitgen::gp_alloc::PinSlots,
    ) -> crate::codegen::jitgen::gp_alloc::Pins {
        use crate::codegen::jitgen::gp_alloc::{LoopPin, PIN_REGS};
        std::array::from_fn(|k| {
            slots[k].map(|slot| LoopPin {
                reg: PIN_REGS[k],
                slot,
                valid: matches!(self.mode(slot), LinkMode::S(_) | LinkMode::Sf(_, _)),
            })
        })
    }

    /// The pin half of an edge's bridge into a block whose entry state is
    /// `target`, appended to the bridge `ir` (after it has made the homes
    /// current): when the entry claims the pin valid, reload it unless
    /// this edge carries it valid and the bridge emitted nothing — any
    /// emitted code (a materialization, a boxing, a guard load) may have
    /// clobbered the register.
    ///
    /// `src` is the edge's own pin, taken before the bridge consumed its
    /// state.
    pub(in crate::codegen::jitgen) fn bridge_pin(
        src: crate::codegen::jitgen::gp_alloc::Pins,
        ir: &mut AsmIr,
        target: &SlotState,
    ) {
        // Whether the bridge emitted nothing is decided once, before the
        // first reload: a reload into one pin register clobbers no other.
        let empty = ir.is_empty();
        for p in target.gp_regfile.pins().into_iter().flatten() {
            if !p.valid {
                continue;
            }
            let carried = empty
                && src
                    .iter()
                    .flatten()
                    .any(|q| q.valid && q.slot == p.slot && q.reg == p.reg);
            if !carried {
                ir.stack2reg(p.slot, p.reg);
            }
        }
    }

    /// The flush at a block boundary (a branch or the fall-through into
    /// the next block): the residents go home, the loop pin stays — and is
    /// refilled from a holder of its slot when stale, so that the edge
    /// into the next block of the loop needs no reload.
    /// The register holding `slot`, a temporary that is dead past the
    /// instruction being compiled (at or above its stack top), with the
    /// holder dropped: the caller reads the value from the register ahead
    /// of the block-boundary flush, which then does not store it.
    pub(crate) fn take_dead_gp(&mut self, slot: SlotId) -> Option<GP> {
        let reg = self.gp_regfile.holder_reg_of(slot)?;
        self.gp_regfile.invalidate(slot);
        Some(reg)
    }

    /// Drop the register copies of the temporaries in `slots` that no
    /// one reads past the instruction being compiled — those at or above
    /// its stack top, and `dst`, which the result overwrites — so that the
    /// call-out flush (`get_using_fpr`) does not store them home.
    ///
    /// Only for a lowering that has already read them into its argument
    /// registers and has no exit left that resumes at this instruction
    /// (the interpreter would read the stale homes), and whose call-out
    /// reaches no safepoint (a GC would not see the values).
    pub(crate) fn drop_consumed_gp(&mut self, slots: &[SlotId], dst: Option<SlotId>) {
        let next_sp = self.next_sp();
        let temp_start = self.temp_start();
        for &slot in slots {
            if slot >= next_sp || (Some(slot) == dst && slot >= temp_start) {
                self.gp_regfile.invalidate(slot);
            }
        }
    }

    pub(crate) fn flush_gp_keep_pin(&mut self, ir: &mut AsmIr) {
        if self.gp_regfile.is_empty() {
            return;
        }
        let (spills, refill) = self.gp_regfile.take_dirty_spills_keep_pin();
        for (reg, slot) in spills {
            ir.reg2stack(reg, slot);
        }
        for (src, pin) in refill {
            ir.reg_move(src, pin);
            self.gp_regfile.validate_pin(pin);
        }
    }

    ///
    /// Fetch from *args* to *args* + *len* - 1 and store in corresponding stack slots.
    ///
    pub(super) fn write_back_range(&mut self, ir: &mut AsmIr, args: SlotId, len: u16) {
        for reg in args.0..args.0 + len {
            self.write_back(ir, SlotId::new(reg), Keep::All)
        }
    }

    pub(crate) fn write_back_recv_and_callargs(&mut self, ir: &mut AsmIr, callsite: &CallSiteInfo) {
        self.write_back(ir, callsite.recv, Keep::All);
        self.write_back_args(ir, callsite);
    }

    pub(super) fn write_back_args(&mut self, ir: &mut AsmIr, callsite: &CallSiteInfo) {
        let CallSiteInfo {
            args,
            pos_num,
            kw_pos,
            block_arg,
            ..
        } = callsite;
        self.write_back_range(ir, *args, *pos_num as u16);
        self.write_back_range(ir, *kw_pos, callsite.kw_len() as u16);
        if let Some(block_arg) = block_arg {
            self.write_back(ir, *block_arg, Keep::All);
        }
    }

    #[allow(non_snake_case)]
    pub(super) fn locals_to_S(&mut self, ir: &mut AsmIr) {
        for i in self.locals() {
            self.write_back(ir, i, Keep::Nothing);
        }
    }

}

#[derive(Debug, Clone, PartialEq)]
pub(super) struct ReturnState {
    ret: ReturnValue,
    invariants: Invariants,
    /// Whether the callee's `self` is the caller's (`JitStackFrame::same_self`):
    /// then the caller takes over the callee's `self_ivars_set` too.
    same_self: bool,
}

#[derive(Debug, Clone, Copy, PartialEq)]
enum ReturnValue {
    UD,
    Const(Value),
    /// A non-constant claim carried on the type lattice itself. Never
    /// `Guarded::Value` (that is [`Self::Value`]); constructed only by
    /// [`Self::from_guarded`]. Carrying `Guarded` keeps the lattice's own
    /// distinctions (`Fixnum` is not `Class(INTEGER_CLASS)`, nil-ness is
    /// explicit) instead of re-encoding them in a bare `ClassId` with
    /// conventions on the side.
    Typed(Guarded),
    Value,
}

impl ReturnValue {
    /// The value claim as a [`Guarded`].
    fn to_guarded(self) -> Guarded {
        match self {
            ReturnValue::UD => unreachable!(),
            ReturnValue::Const(v) => Guarded::from_concrete_value(v),
            ReturnValue::Typed(g) => g,
            ReturnValue::Value => Guarded::Value,
        }
    }

    pub(super) fn from_guarded(g: Guarded) -> Self {
        match g {
            Guarded::Value => ReturnValue::Value,
            g => ReturnValue::Typed(g),
        }
    }
}

impl ReturnState {
    pub(super) fn may_side_effect() -> Self {
        ReturnState {
            ret: ReturnValue::UD,
            invariants: Invariants {
                class_version_guard: true,
                const_version_guard: true,
                side_effect_guard: false,
                class_proofs_settled: true,
                ivar_ty_guard: false,
                no_capture_guard: true,
                self_ivars_set: 0,
            },
            same_self: false,
        }
    }

    /// Mark the state as returned by a callee whose `self` is the caller's.
    pub(in crate::codegen::jitgen) fn set_same_self(&mut self) {
        self.same_self = true;
    }

    pub(super) fn unset_side_effect_guard(&mut self) {
        self.invariants.side_effect_guard = false;
    }

    /// Forget what the abstract interpreter inferred about the return
    /// value and side effects. Used whenever the iseq has control-flow
    /// paths the BB graph doesn't model, so the actual return at
    /// runtime can differ from what the analysis computed.
    ///
    /// Two cases trigger this taint today:
    ///
    /// 1. **rescue/ensure handlers** — the BB graph has no edge into
    ///    them, so the analysis only sees the happy path (issue #405).
    ///
    /// 2. **deopt-able guards** — speculation can fail at runtime, in
    ///    which case the interpreter resumes from the deopt PC and
    ///    runs the bytecode (including paths the JIT eliminated as
    ///    dead). The rax it leaves behind may differ from the static
    ///    `Const` the analyzer derived on the happy path — see
    ///    `Array#assoc` / PR #505. The trigger is
    ///    `JitStackFrame::had_deopt`.
    pub(in crate::codegen::jitgen) fn taint_for_unmodeled_rescue(&mut self) {
        self.ret = ReturnValue::Value;
        self.invariants.side_effect_guard = false;
    }

    pub(in crate::codegen::jitgen) fn join(&mut self, other: &Self) {
        self.invariants.join(&other.invariants);
        self.same_self &= other.same_self;
        match (&self.ret, &other.ret) {
            (ReturnValue::UD, _) => {
                self.ret = other.ret;
                return;
            }
            (_, ReturnValue::UD) => return,
            (ReturnValue::Const(l), ReturnValue::Const(r)) if l.id() == r.id() => {
                return;
            }
            _ => {}
        }

        // Join the value claims on the `Guarded` lattice (the mapping is the
        // one `as_return` inverts), so a `return nil` path folds into
        // `NilOr` instead of widening the whole method to `Value`. This also
        // routes `Const`s through `from_concrete_value`, which keeps a
        // Bignum constant at `Value` — `v.class()`-based comparison used to
        // meet it with a `Fixnum` path as `Class(INTEGER_CLASS)`, which the
        // caller reads back as `Guarded::Fixnum`.
        let joined = self.ret.to_guarded().join(&other.ret.to_guarded());
        self.ret = ReturnValue::from_guarded(joined);
    }
}

/// A frame's [`Invariants`] at one point, to be compared with those at
/// another.
#[derive(PartialEq, Eq, Hash)]
pub(in crate::codegen::jitgen) struct InvariantsKey(Invariants);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Invariants {
    /// guard for class version. true if guaranteed the class version is not changed.
    class_version_guard: bool,
    /// guard for const version. true if a `GuardConstVersion` has already
    /// been emitted in this trace and nothing that could change the const
    /// version has executed since. The global const version is monotonic
    /// and every folded constant is gated to the compile-time snapshot
    /// (see `JitContext::load_constant`), so one guard covers them all —
    /// hence a bare boolean, mirroring `class_version_guard`.
    const_version_guard: bool,
    /// guard for frame capture. true if guaranteed the frame is not captured.
    no_capture_guard: bool,
    /// guard for side effect. true if guaranteed no side effects are not occurred.
    ///
    /// all of the following conditions must be satisfied:
    /// 1) no exceptions
    /// 2) no modifications to global variables, class variables, instance variables, and constans.
    /// 3) no method calls that may have side effects.
    /// 4) no ensure clauses
    side_effect_guard: bool,
    /// guard for class proofs. true if guaranteed no Ruby code has run since
    /// the class proofs of heap objects were last settled — see
    /// `JitContext::settle_class_proofs`. Unset together with every
    /// `unset_class_version_guard`, set again by the settle at the head of
    /// the next instruction.
    class_proofs_settled: bool,
    /// The class version has been checked since the last point where an
    /// ivar type state could have changed (`crate::ivar_ty`): a call, or a
    /// safepoint poll (another thread may run). An inline store whose type
    /// check may widen keeps it, by re-checking the version after the
    /// widening call (`AsmInst::IvarTyCheck::recheck`). A typed ivar load
    /// needs it — a change poisons
    /// the assuming units' version words, so this guard is what makes a
    /// frame already running such a unit stop before the stale load.
    /// Implied by every class-version guard emitted.
    ivar_ty_guard: bool,
    /// The instance variable slots of this frame's `self` proven set on
    /// every path here, one bit per `IvarId` below 64: a load from such a
    /// slot needs no unset check (`AsmInst::IvarUnset`). Set by a passed
    /// check and by a store into the slot, and kept across calls: a set
    /// slot becomes unset only through `remove_instance_variable`, which
    /// records `nil` into the slot's type state
    /// (`Store::remove_ivar`). Every load that relies on the slot being
    /// set is typed non-nil or folded to a constant, so it recorded that
    /// state, and the removal poisons the unit; such a load re-checks the
    /// class version after a call, and a safepoint poll deoptimizes on a
    /// poison (`ivar_ty::poison_epoch`). A fact about this frame's `self`
    /// only, so joining a callee's return state leaves it as it is
    /// (`def_rax2acc_return`).
    self_ivars_set: u64,
}

impl Default for Invariants {
    fn default() -> Self {
        Self {
            class_version_guard: false,
            const_version_guard: false,
            no_capture_guard: false,
            side_effect_guard: false,
            class_proofs_settled: true,
            ivar_ty_guard: false,
            self_ivars_set: 0,
        }
    }
}

impl Invariants {
    fn new_entry(cc: &JitContext) -> Self {
        // `rescue` is also a control-flow side effect: an exception
        // raised in the protected range diverts control to the rescue
        // body, which the abstract interpreter doesn't model (its BB
        // graph has no edge into the rescue handler). Treat any
        // exception handler — `rescue` or `ensure` — as breaking the
        // side-effect guard. See issue #405.
        let side_effect_guard = !cc.iseq().has_exception_handler();
        Self {
            class_version_guard: false,
            const_version_guard: false,
            no_capture_guard: true,
            side_effect_guard,
            class_proofs_settled: true,
            ivar_ty_guard: false,
            self_ivars_set: 0,
        }
    }

    fn new_loop() -> Self {
        Self {
            class_version_guard: false,
            const_version_guard: false,
            // loop compilation is started only if the current local frame is not captured.
            no_capture_guard: true,
            side_effect_guard: false,
            class_proofs_settled: true,
            ivar_ty_guard: false,
            self_ivars_set: 0,
        }
    }

    fn new_specialized(cc: &JitContext) -> Self {
        // See `new_entry` for why we widen the guard from `no_ensure`
        // to `!has_exception_handler` (issue #405).
        let side_effect_guard = !cc.iseq().has_exception_handler();
        Self {
            class_version_guard: false,
            const_version_guard: false,
            // specialized methods and blocks are always guarded frame capture.
            no_capture_guard: true,
            side_effect_guard,
            class_proofs_settled: true,
            ivar_ty_guard: false,
            self_ivars_set: 0,
        }
    }

    /// The number of flags; each is cleared at most once by `join` (the
    /// 64 bits of `self_ivars_set` count one each).
    const FLAGS: usize = 6 + 64;

    /// Whether `join`ing `self` into `other` leaves `other` as it is: every
    /// flag `other` holds, `self` holds too (the join is an AND, so a
    /// cleared flag is the top).
    #[cfg(feature = "jit-log")]
    fn climbs_to(&self, other: &Self) -> bool {
        let Invariants {
            class_version_guard,
            const_version_guard,
            no_capture_guard,
            side_effect_guard,
            class_proofs_settled,
            ivar_ty_guard,
            self_ivars_set,
        } = *other;
        self_ivars_set & !self.self_ivars_set == 0
            && (!class_version_guard || self.class_version_guard)
            && (!const_version_guard || self.const_version_guard)
            && (!no_capture_guard || self.no_capture_guard)
            && (!side_effect_guard || self.side_effect_guard)
            && (!class_proofs_settled || self.class_proofs_settled)
            && (!ivar_ty_guard || self.ivar_ty_guard)
    }

    fn join(&mut self, other: &Self) {
        // Keep `FLAGS` in step: this destructuring fails to compile when
        // a field is added.
        let Invariants {
            class_version_guard: _,
            const_version_guard: _,
            no_capture_guard: _,
            side_effect_guard: _,
            class_proofs_settled: _,
            ivar_ty_guard: _,
            self_ivars_set: _,
        } = *self;
        self.class_version_guard &= other.class_version_guard;
        self.const_version_guard &= other.const_version_guard;
        self.no_capture_guard &= other.no_capture_guard;
        self.side_effect_guard &= other.side_effect_guard;
        self.class_proofs_settled &= other.class_proofs_settled;
        self.ivar_ty_guard &= other.ivar_ty_guard;
        self.self_ivars_set &= other.self_ivars_set;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A call/yield result consumed by every kind of consumer (a `ret`, a
    /// truthiness test, an integer op, an array literal, a loop condition),
    /// a result of each representation, and a class redefinition after
    /// warmup, which fails the version guards a `CondBr` leaves to its
    /// successors.
    #[test]
    fn call_result_consumers() {
        crate::tests::run_test(
            r#"
            class Foo
              def initialize(v) = @v = v
              def get = @v
              def nxt = Foo.new(@v.is_a?(Integer) ? @v + 1 : @v)
              def each_v = yield(@v)
            end
            def r1(x) = x.nxt
            def r2(x) = (if x.get then :t else :f end)
            def r3(x) = (x.get || 7)
            def r4(x) = x.nxt.get
            def r5(x) = x.get + 1
            def r6(x) = [x.get, x.get]
            def r7(x)
              i = 0
              while x.get
                i += 1
                break if i > 3
              end
              i
            end
            def r8(x) = x.each_v { |v| v }
            def r9(x) = x.each_v { |v| v.nil? ? 0 : v }
            res = []
            [Foo.new(1), Foo.new(nil), Foo.new(false), Foo.new(2.5), Foo.new("s")].each do |f|
              30.times do
                res << r1(f).get << r2(f) << r3(f) << r4(f) << r6(f) << r7(f) << r8(f) << r9(f)
                res << r5(f) if f.get.is_a?(Integer)
              end
            end
            class Foo
              def get = :redefined
            end
            res << r1(Foo.new(1)).get << r2(Foo.new(nil)) << r3(Foo.new(nil)) << r4(Foo.new(1)) << r7(Foo.new(nil))
            res
            "#,
        );
    }

    /// `taint_for_unmodeled_rescue` must downgrade `Const`/`Class` to
    /// `Value` so `def_rax2acc_return` falls into the `ReturnValue::Value`
    /// branch and uses `rax`, AND clear `side_effect_guard` so no caller
    /// treats the result as a folded constant. Both halves are
    /// load-bearing for the issue #405 fix.
    #[test]
    fn taint_for_unmodeled_rescue_drops_const_and_side_effect_guard() {
        let mut s = ReturnState {
            ret: ReturnValue::Const(Value::nil()),
            invariants: Invariants {
                class_version_guard: true,
                const_version_guard: false,
                no_capture_guard: true,
                side_effect_guard: true,
                class_proofs_settled: true,
                ivar_ty_guard: false,
                self_ivars_set: 0,
            },
            same_self: false,
        };
        // Pre-condition: a folded constant under an intact guard.
        assert!(matches!(s.ret, ReturnValue::Const(_)));
        assert!(s.invariants.side_effect_guard);
        s.taint_for_unmodeled_rescue();
        // Post-condition: ret is `Value` and const-folding is suppressed.
        assert!(matches!(s.ret, ReturnValue::Value));
        assert!(!s.invariants.side_effect_guard);
    }

    /// A typed claim is also unsafe — the rescue path may return a
    /// different class — so it must be downgraded to `Value` too.
    #[test]
    fn taint_for_unmodeled_rescue_downgrades_class() {
        let mut s = ReturnState {
            ret: ReturnValue::Typed(Guarded::Class(crate::SYMBOL_CLASS)),
            invariants: Invariants {
                class_version_guard: true,
                const_version_guard: false,
                no_capture_guard: true,
                side_effect_guard: true,
                class_proofs_settled: true,
                ivar_ty_guard: false,
                self_ivars_set: 0,
            },
            same_self: false,
        };
        s.taint_for_unmodeled_rescue();
        assert!(matches!(s.ret, ReturnValue::Value));
    }

    /// Already-tainted (`Value` ret with cleared side-effect guard) is a
    /// fixed point — the helper is idempotent.
    #[test]
    fn taint_for_unmodeled_rescue_is_idempotent() {
        let mut s = ReturnState {
            ret: ReturnValue::Value,
            invariants: Invariants {
                class_version_guard: true,
                const_version_guard: false,
                no_capture_guard: true,
                side_effect_guard: false,
                class_proofs_settled: true,
                ivar_ty_guard: false,
                self_ivars_set: 0,
            },
            same_self: false,
        };
        s.taint_for_unmodeled_rescue();
        assert!(matches!(s.ret, ReturnValue::Value));
        assert!(!s.invariants.side_effect_guard);
    }
}
