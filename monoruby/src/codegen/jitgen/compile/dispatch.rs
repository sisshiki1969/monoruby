//! Intra-block dispatch: several arms inside one basic block, rejoined.
//!
//! The CFG-driven merge machinery (`branch_map` / `gen_bridges_for_branches`)
//! keys on `BasicBlockId`, so it cannot describe a merge *inside* a block.
//! That is what a class dispatch needs — the arms are not basic blocks, they
//! are alternatives within one instruction's lowering:
//!
//! ```text
//!         br_class_ne recv, C0 -> L1
//!         <arm 0>              ; state refined to C0
//!         br merge
//!   L1:   br_class_ne recv, C1 -> L2
//!         <arm 1>
//!         br merge
//!   L2:   <residual>           ; guard -> deopt, or a generic call
//!   merge:
//! ```
//!
//! **The merge state is declared, not computed.** A true join would have to
//! see every arm's exit state, which means compiling them all before deciding
//! what to bridge to — and the arms have already been emitted by then. So the
//! merge is fixed up front, conservatively: the operands are flushed to their
//! stack homes before the split, `dst` becomes an unknown `Value`, and every
//! cached invariant is dropped because any arm may have run arbitrary Ruby.
//! Each arm then bridges from wherever it happens to have landed
//! ([`AbstractState::gen_bridge_all`] handles the rest).
//!
//! Declaring rather than joining costs precision, and only that: `S(Value)` is
//! the top of the lattice, so every arm can reach it. Two arms that both left
//! a `Fixnum` in a register have it boxed at the merge where a real join would
//! have kept the type. For the dispatches built on this so far — a polymorphic
//! `[]` and a polymorphic send, both of which end in a call whose result is an
//! opaque `Value` anyway — that costs nothing. A *numeric* dispatch (fixnum
//! arm / float arm / generic residual) would care, and the lattice already has
//! the element it wants: `LinkMode::Sf(fpr, SfGuarded::FixnumOrFloat)`, a
//! boxed slot with a live float shadow. Teaching `declare_merge` to take a
//! caller-supplied merge shape is the natural next step.
//!
//! **A dispatch whose result feeds a conditional branch branches per arm.**
//! When `dst` is consumed only by the optimizable `CondBr` that follows (the
//! installed [`CondBrSink`]), each arm emits that branch itself at its end —
//! on the condition flags its inline generator left, on a state-known truth
//! value, or on the truthiness of its own result — and only the fall-through
//! reaches the merge. The arms never have to agree on a boolean `Value`, and
//! the taken edge of each carries that arm's own refinements:
//!
//! ```text
//!         br_class_ne recv, C0 -> L1
//!         <arm 0>  cmp / test         ; flags only
//!         j<cc> taken
//!         br merge
//!   L1:   <residual>  call            ; Value in rax
//!         <truthiness test> -> taken
//!   merge:                            ; the CondBr itself emits nothing
//! ```

use super::escape::DeadLocal;
use super::*;

///
/// The merge point of an intra-block dispatch, declared before the arms are
/// emitted. Threaded from [`JitContext::declare_merge`] through each
/// [`JitContext::end_arm`] to [`JitContext::bind_merge`].
///
pub(super) struct DispatchMerge {
    /// The state every arm bridges to.
    target: AbstractState,
    /// Where the arms converge.
    merge: JitLabel,
    /// The bytecode position the bridges are emitted at: the unit before
    /// the next instruction, since a bridge's guard resumes at `pc + 1`
    /// (the arms have done the instruction's work by then).
    pc: BytecodePtr,
    /// The conditional branch consuming the dispatch's `dst`, emitted at the
    /// end of every arm (see the module docs).
    sink: Option<CondBrSink>,
    /// Whether the merge is reached with `self` in the inline window
    /// (`AsmIr::window_self_live`): decided by the first arm to reach it,
    /// and kept by every later one, an arm that lost it (an ordinary call)
    /// storing it again.
    window_self: std::cell::Cell<Option<bool>>,
}

impl<'a> JitContext<'a> {
    ///
    /// Open an intra-block dispatch.
    ///
    /// Flushes *operands* to their stack homes — the arms diverge, so a value
    /// left in a register by one of them is not where the next one, or the
    /// merge, expects it — and returns the entry state each arm should clone
    /// plus the declared merge.
    ///
    pub(super) fn declare_merge(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        operands: &[SlotId],
        dst: Option<SlotId>,
    ) -> (AbstractState, DispatchMerge) {
        // Not `state.pc()`: a call is two units long (its `InlineCache`
        // follows it), and a bridge's exit must not resume in the middle
        // of it.
        let pc = state.pc().next() - 1;
        let sink = self.cond_sink_for(dst);
        // No arm takes an elided object over (`doc/escape_analysis.md`):
        // one among the operands is materialized before the split (each
        // arm reads them from their stack homes). And a dispatch that
        // branches per arm (a sink) ends the basic block for every live
        // object of this frame — a parameter's object would otherwise
        // reach the branch target through the arm's side-branch state
        // while the fall-through materializes it, and the merge of the
        // two would drop the object — so those are performed here too,
        // as at a block's last instruction. A local's object nothing can
        // observe after the branch is performed as well: the dispatch is
        // still to run, and a receiver that misses every arm sends a
        // message the interpreter resolves (`doc/escape_analysis.md` §10).
        for slot in operands {
            if state.virtual_at(*slot).is_some() {
                self.materialize_virtual(state, ir, *slot);
            }
        }
        if let Some(sink) = sink {
            self.settle_virtuals_before_branch(state, ir, sink.pos, &[], DeadLocal::Build);
        }
        state.write_back_slots(ir, operands);
        state.flush_gp(ir);
        let entry = state.clone();

        let mut target = entry.clone();
        if let Some(dst) = dst {
            target.def_S(dst);
        }
        // `next_sp` is the *post*-instruction stack top (the compile loop sets
        // it before lowering and clears above it afterwards), so the operand
        // slots an arm consumed are already dead at the merge. Kill them here
        // too: an arm that dropped one — `send` frees everything above sp —
        // would otherwise have to bridge `V` back to a live mode, which is not
        // a direction the lattice has.
        target.clear_above_next_sp();
        // Any arm may have called into Ruby, so nothing cached survives the
        // merge. Conservative in the same direction as `send`.
        target.unset_class_version_guard();
        target.unset_const_version_guard();
        target.unset_side_effect_guard();

        let merge = self.label();
        (
            entry,
            DispatchMerge {
                target,
                merge,
                pc,
                sink,
                window_self: std::cell::Cell::new(None),
            },
        )
    }

    ///
    /// Close one arm: bridge its state to the declared merge, and jump there.
    ///
    /// The last arm may fall through instead (`jump` false), which saves a
    /// branch when the merge label is emitted immediately after it.
    ///
    /// Under a [`CondBrSink`] the arm first emits the conditional branch on
    /// its own result ([`emit_cond_branch`](Self::emit_cond_branch)); an arm
    /// whose result is statically known to take the branch jumps straight to
    /// it and never reaches the merge.
    ///
    pub(super) fn end_arm(
        &mut self,
        mut arm: AbstractState,
        ir: &mut AsmIr,
        m: &DispatchMerge,
        jump: bool,
    ) {
        // The GP-pool residency is a layer *below* the link modes, and
        // the bridge does not see it: a slot both states call `S` bridges to
        // nothing even when this arm's only copy of its value is parked in a
        // pool register (which is exactly where a call result lands). The
        // merge state inherited an empty file from `declare_merge`, so every
        // arm has to pay its own residents back to their stack homes first.
        // (An arm that left the condition flags flushed before setting them;
        // nothing may come between the flags and their branch.)
        if let Some(sink) = m.sink
            // An inner dispatch for the same `dst` already branched per arm.
            && !self.take_condbr_done(sink.pos)
        {
            if !self.cond_flags_pending() {
                arm.flush_gp(ir);
            }
            if self.emit_cond_branch(
                &mut arm,
                ir,
                sink.cond,
                None,
                sink.pos,
                sink.dest_bb,
                sink.brkind,
                None,
            ) {
                // Statically taken: this arm leaves for the branch target.
                arm.flush_gp(ir);
                let dest = self.label();
                ir.push(AsmInst::Br(dest));
                arm.set_next_sp(self.iseq().get_sp(sink.pos));
                self.new_side_branch(sink.pos, sink.dest_bb, arm, dest, ir.edge_facts());
                return;
            }
        }
        arm.flush_gp(ir);
        arm.gen_bridge_all(ir, m.target.frames(), m.pc, &self.chain_surrender_table());
        match m.window_self.get() {
            None => m.window_self.set(Some(ir.window_self_live())),
            Some(true) if !ir.window_self_live() => self.store_window_self(ir),
            _ => {}
        }
        if jump {
            ir.push(AsmInst::Br(m.merge));
        }
    }

    ///
    /// Put this frame's `self` into the `self` slot of its inline window
    /// (`AsmIr::window_self_at`), on a path that lost it and leads where
    /// the others bring it.
    ///
    pub(in crate::codegen::jitgen) fn store_window_self(&self, ir: &mut AsmIr) {
        let window_self = SlotId((self.inline_window_delta() / 8) as u16);
        ir.self2reg(GP::Rdi);
        ir.push(AsmInst::RegToStack(GP::Rdi, window_self));
        ir.note_window_self(true);
    }

    ///
    /// Close the dispatch: bind the merge label and install the merge state.
    ///
    pub(super) fn bind_merge(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        m: DispatchMerge,
    ) {
        ir.push(AsmInst::Label(m.merge));
        if m.window_self.get() == Some(true) {
            ir.note_window_self(true);
        }
        *state = m.target;
        if let Some(sink) = m.sink {
            // Every arm branched on its own result: the `CondBr` emits nothing.
            self.set_condbr_done(sink.pos);
        }
    }
}
