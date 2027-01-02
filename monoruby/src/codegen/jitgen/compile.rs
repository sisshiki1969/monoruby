use crate::codegen::jitgen::state::{Guarded, LinkMode};

use super::*;

pub(in crate::codegen) use method_call::RecvMissMode;
pub(in crate::codegen::jitgen) use frameless_call::YieldHome;
pub(in crate::codegen::jitgen) use frameless_call::block_param_assigned;

mod binary_op;
mod dispatch;
mod unary_op;
#[cfg(feature = "emit-cfg")]
mod dump_cfg;
pub(in crate::codegen::jitgen) mod escape;
mod forward;
mod frameless_call;
pub(in crate::codegen::jitgen) mod frameless_summary;
mod index;
mod loop_analysis;
mod method_call;
mod pic;
mod send_dispatch;
mod variables;

/// What the compiler knows of a `&block` parameter's slot
/// (`JitContext::block_param_slot`).
enum BlockParamSlot {
    /// Assigned this literal, which the slot may not hold yet.
    Const(Value),
    /// Assigned a Float by an outer frame of the unit, which holds it raw:
    /// the slot is stale.
    StaleFloat,
    /// The memory slot is current (0: not assigned).
    Memory,
}

impl<'a> JitContext<'a> {
    /// The `&block` parameter's slot value when the abstract state knows
    /// it as a constant (a literal assigned to the parameter on this
    /// path): only this frame's (`outer == 0`), named (`slot != 0`)
    /// parameter. An unassigned parameter (the slot is 0) is never a
    /// constant: the memory slot decides at run time.
    fn block_param_slot_constant(
        &self,
        state: &AbstractState,
        outer: usize,
        slot: SlotId,
    ) -> Option<Value> {
        if outer != 0 || slot.0 == 0 {
            return None;
        }
        match state.mode(slot) {
            LinkMode::C(v) => Some(v),
            _ => None,
        }
    }

    /// What the compiler knows of the slot of the `&block` parameter of
    /// the frame `outer` lexical levels out, for the instructions that
    /// read it in place (`BlockParamTruth` / `Yields` / `Recv`). The
    /// memory slot is current unless a frame of this unit still holds the
    /// value it assigned: a literal (never written out while the claim
    /// stands) or a raw float. This frame's float is written out here.
    fn block_param_slot(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        outer: usize,
        slot: SlotId,
    ) -> BlockParamSlot {
        if slot.0 == 0 {
            return BlockParamSlot::Memory;
        }
        let mode = if outer == 0 {
            Some(state.mode(slot))
        } else {
            state.outer_mode(outer, slot)
        };
        match mode {
            Some(LinkMode::C(v)) => BlockParamSlot::Const(v),
            Some(LinkMode::F(_)) if outer == 0 => {
                state.write_back_range(ir, slot, 1);
                BlockParamSlot::Memory
            }
            Some(LinkMode::F(_)) => BlockParamSlot::StaleFloat,
            _ => BlockParamSlot::Memory,
        }
    }

    /// Is this the `&block` parameter of the frameless method being
    /// compiled? Nothing assigns it there (`frameless_call::eligible`
    /// asks that of the body, and a frameless body calls nothing that
    /// could reach its window), so what the call site passes answers the
    /// instructions that read the parameter in place: `Some(given)`, a
    /// literal block or none (`resolve_given_block`).
    fn frameless_block_param(&self, outer: usize, slot: SlotId) -> Option<bool> {
        if outer != 0 || !self.in_frameless_frame() {
            return None;
        }
        let iseq = self.iseq();
        if iseq.outer.is_some()
            || iseq.block_param_slot() != Some(slot)
            || frameless_call::block_param_assigned(self.store, self.iseq_id())
        {
            return None;
        }
        self.resolve_block_given()
    }

    /// Does the `BlockParamYields` of the same parameter come right before
    /// *bc_pos* in its basic block, as bytecodegen lays out `blk.call`?
    /// Then its answer, and the guard it took, stand at *bc_pos* too.
    fn follows_block_param_yields(&self, bc_pos: BcIndex, outer: usize, slot: SlotId) -> bool {
        if bc_pos == BcIndex::from(0usize) {
            return false;
        }
        let prev = bc_pos + (-1i64);
        let iseq = self.iseq();
        // Not a block's head: only its predecessor in line reaches it.
        iseq.bb_info.is_bb_head(bc_pos).is_none()
            && matches!(
                TraceIr::from_pc(iseq.get_pc(prev), self.store),
                TraceIr::BlockParamYields(_, o, s) if o == outer && s == slot
            )
    }

    pub(super) fn traceir_to_asmir(
        &mut self,
        frame: JitStackFrame,
        entry_chain: Option<Vec<FrameRef>>,
    ) -> JitResult<JitStackFrame> {
        // `jit-log`: time this method's front-end run, its callees' runs
        // (nested in it) excluded (`codegen/jit_timing.rs`).
        #[cfg(feature = "jit-log")]
        {
            let key = (frame.asm_info.iseq_id, frame.asm_info.self_class);
            crate::codegen::jit_timing::time(
                key.0,
                key.1,
                crate::codegen::jit_timing::Phase::FrontEnd,
                || self.traceir_to_asmir_inner(frame, entry_chain),
            )
        }
        #[cfg(not(feature = "jit-log"))]
        self.traceir_to_asmir_inner(frame, entry_chain)
    }

    fn traceir_to_asmir_inner(
        &mut self,
        frame: JitStackFrame,
        entry_chain: Option<Vec<FrameRef>>,
    ) -> JitResult<JitStackFrame> {
        self.push_frame(frame);

        // A nested compile's view of the suspended frames is the caller's
        // *live* chain at the call — the path this call sits on — with
        // each suspended frame's invariants restored from its parked copy
        // (`restore_invariants_from`: the live outer invariants only
        // ratchet down, every block-literal call conservatively unsetting
        // no-capture on every frame with only the innermost re-proved by
        // its guards; handing the degraded flags to the callee silently
        // turned the specialized dynvar addressing — and with it the
        // home-read machinery — back into generic chain walks, +22% on
        // the times-loop shapes until the restoration).
        let mut state = match entry_chain {
            Some(chain) => AbstractState::with_chain(&self, chain),
            None => AbstractState::new(&self),
        };
        state.adopt_version_guards(self.current_frame().asm_info.entry_guards);
        let iseq = self.iseq();
        let (bb_begin, bb_end) = if let Some(pc) = self.position() {
            let start_pos = iseq.get_pc_index(Some(pc));
            let bb_begin = iseq.bb_info.get_bb_id(start_pos);
            iseq.bb_info.is_loop_begin(bb_begin).unwrap()
        } else {
            let start_pos = BcIndex::default();
            let bb_begin = iseq.bb_info.get_bb_id(start_pos);
            let bb_end = BasicBlockId::new(iseq.bb_info.len() - 1);
            (bb_begin, bb_end)
        };

        let mut ir = AsmIr::new(self);
        if let Some(pc) = self.position() {
            // Loop JIT runs inside an existing invoker / interpreter
            // frame, so its prologue isn't JIT-emitted. Any
            // JIT-managed stack space (VirtFPReg spill slots, the
            // windows of frameless callees) needs its own `subq rsp, _`
            // here, paired with an `addq rsp, _` of the same value at
            // every deopt / side-exit handler. The size is resolved by
            // the pre-codegen pass from this frame's
            // `stack_offset - base_stack_offset`.
            //
            // The bump comes *first*, before anything that can exit:
            // every exit of the unit undoes it, the self-class guard's
            // below included, and an exit taken before the bump would
            // leave the interpreter's `rsp` above its own local area,
            // where the next call it makes builds its frame over the
            // caller's (#1840).
            ir.loop_jit_rsp_bump(LoopRspOffset::Hint(self.current_frame_id()));
            // generate class guard of *self* for loop JIT
            // We must pass pc + 1 because pc (= LoopStart) cause an infinite loop.
            let deopt = ir.new_deopt_with_pc(&state, pc + 1);
            ir.self2reg(GP::Rdi);
            ir.push(AsmInst::GuardClass(
                GP::Rdi,
                CachedClass::from_class(self.self_class()),
                deopt,
            ));
            ir.push(AsmInst::Preparation);
        };

        //assert!(self.ir.is_empty());
        self.push_ir(None, ir);

        // A frameless callee on its caller's `self` is entered with the
        // caller's ivar buffer in the base register (`send_frameless`).
        let entry_ivar_base =
            self.position().is_none() && self.current_frame().asm_info.entry_ivar_base;
        // A fresh `self` (`AsmInfo::self_fresh`), or one its caller proved
        // unfrozen (`AsmInfo::self_unfrozen`), enters proven.
        let entry_unfrozen = self.position().is_none()
            && (self.current_frame().self_fresh || self.current_frame().self_unfrozen);
        self.branch_continue(
            bb_begin,
            state,
            EdgeFacts {
                ivar_base: entry_ivar_base,
                self_unfrozen: entry_unfrozen,
                window_self: false,
            },
        );

        for bbid in bb_begin..=bb_end {
            let ir = match self.compile_basic_block(bbid, bbid == bb_end) {
                Ok(ir) => ir,
                Err(e) => {
                    // The compile is being abandoned: leave the context as
                    // it was before this frame was pushed. A caller that
                    // catches the error and compiles the site another way
                    // (`method_call_with_residual`) must find its own frame
                    // innermost again — with this frame left behind, its
                    // remaining instructions would be read from THIS iseq
                    // and its chain-position arithmetic would go past the
                    // end of its state chain (#1666).
                    self.discard_frame();
                    return Err(e);
                }
            };
            let violated = ir.frameless_violation();
            self.push_ir(Some(bbid), ir);
            // A frameless callee that has compiled something it cannot run
            // without a frame is abandoned at once (below), not after the
            // rest of its body — and the frameless callees inside it — has
            // been compiled for nothing.
            if violated && self.current_frame().frameless {
                self.frameless.violation_at = Some((self.iseq_id(), bbid));
                self.discard_frame();
                return Err(CompileError);
            }
        }

        self.backedge_branches();

        // A frameless callee compiled something it cannot run without a
        // frame: abandon it like any other failed compile, and the call
        // site calls it the ordinary way.
        if self.current_frame().frameless && self.current_frame().has_frameless_violation() {
            self.discard_frame();
            return Err(CompileError);
        }

        // ④-b: a (possibly nested, specialized) compile is done — its
        // frame's unfrozen-slot proofs must not leak into the enclosing
        // compile's slots.
        self.unfrozen_slots.clear();
        self.instr_unfrozen.clear();

        #[cfg(feature = "emit-cfg")]
        dump_cfg::dump_cfg(&self.store, self.iseq_id(), bb_begin, bb_end);

        Ok(self.pop_frame())
    }

    fn compile_basic_block(&mut self, bbid: BasicBlockId, last: bool) -> JitResult<AsmIr> {
        let mut ir = AsmIr::new(self);
        // The unfrozen-slot proofs are straight-line facts: a merge makes
        // no promise about every incoming path, and a loop head's safepoint
        // is a preemption point where another thread can `freeze` an object.
        self.unfrozen_slots.clear();
        // A fresh `self` (`AsmInfo::self_fresh`) is the one fact that does
        // hold on every incoming path: the frame is loop-free (only such a
        // frameless body is given the flag),
        // its blocks are compiled in bytecode order with only forward
        // edges between them, and the flag is cleared the moment any block
        // compiles an instruction that could run Ruby code — so a block
        // reached with the flag still set has no such instruction on any
        // path from the entry.
        if self.current_frame().self_fresh || self.current_frame().self_unfrozen {
            self.unfrozen_slots.push(SlotId::self_());
        }

        let (mut state, facts) = match self.incoming_context(bbid, false)? {
            Some(bb) => bb,
            None => {
                #[cfg(feature = "jit-debug")]
                eprintln!("=== no entry {bbid:?}");
                return Ok(ir);
            }
        };
        ir.push(AsmInst::Label(self.get_bb_label(bbid)));
        if facts.ivar_base {
            ir.assume_self_ivar_base();
        }
        if facts.self_unfrozen {
            ir.assume_self_unfrozen();
        }
        if facts.window_self {
            ir.note_window_self(true);
        }

        let BasicBlockInfoEntry { begin, end, .. } = self.iseq().bb_info[bbid];
        for bc_pos in begin..=end {
            ir.bc_index(bc_pos);
            state.set_next_sp(self.iseq().get_sp(bc_pos));

            let res = self.compile_instruction(&mut ir, &mut state, bc_pos)?;
            // The instruction dropped the proofs (it could run Ruby code,
            // or compiled inside a dispatch arm): `self` is fresh no more.
            if !self.unfrozen_slots.contains(&SlotId::self_()) {
                let frame = self.current_frame_mut();
                frame.self_fresh = false;
                frame.self_unfrozen = false;
            }
            match res {
                CompileResult::Continue => {}
                CompileResult::Raise => {
                    self.unset_return_context_side_effect_guard();
                    return Ok(ir);
                }
                CompileResult::Cease => {
                    return Ok(ir);
                }
                CompileResult::Branch(dest_bb) => {
                    self.finish_block(&mut ir, state, bc_pos, Some(dest_bb));
                    return Ok(ir);
                }
                CompileResult::Return(ret) => {
                    self.new_return(ret);
                    return Ok(ir);
                }
                CompileResult::MethodReturn(ret) => {
                    self.unset_return_context_side_effect_guard();
                    self.new_method_return(ret);
                    return Ok(ir);
                }
                CompileResult::Break(ret) => {
                    self.unset_return_context_side_effect_guard();
                    self.new_break(ret);
                    return Ok(ir);
                }
                CompileResult::ExitLoop => {
                    state.clear_above_next_sp();
                    break;
                }
                // A block ended by a deopt adds nothing to the caller's
                // return context. It used to add a `ReturnState::default()`
                // — any value, every invariant dropped — for the caller's
                // continuation to be sound when the callee came back from
                // the interpreter. It never does: every side exit under a
                // specialized call converts the caller by the chain walk
                // (`doc/chain_deopt.md` §8.6), and a frameless callee's
                // exit redoes or materializes the call, so the compiled
                // continuation runs only after a compiled return, which is
                // what the return context describes (see the same argument
                // in `compile_specialized_func_uncached`). The default had
                // dropped `no_capture_guard` too, which put a capture guard
                // and an LFP-relative result store after every call whose
                // callee has a never-taken branch.
                CompileResult::Recompile(reason) => {
                    self.recompile_and_deopt(&mut state, &mut ir, reason);
                    return Ok(ir);
                }
                CompileResult::Deopt => {
                    // Temporary P0 instrumentation: like the `Recompile` arm
                    // above this ENDS the block, but with no healing path at
                    // all — every execution deopts here for the rest of the
                    // run, and the runtime cause column cannot name it (rdi
                    // is not loaded, so it logs as `UNDEFINED`).
                    ir.deopt(&mut state);
                    return Ok(ir);
                }
            }
            state.clear_above_next_sp();
        }

        if !last {
            self.finish_block(&mut ir, state, end, None);
        }

        Ok(ir)
    }

    ///
    /// Lower a non-local exit [`JitContext::try_splice_exit`] accepted
    /// (issue #1185): defer the unwind, tear the machine frames down to
    /// the suspended host's in-progress call site, and return into it
    /// tagged. The host's own compile emits the landing and the branch
    /// into its `ensure` body when that call site is reached again
    /// (`emit_spliced_landing`), so this path registers no return context
    /// of its own — the host's `EnsureEnd` delivers the value.
    ///
    fn emit_spliced_exit(
        &mut self,
        ir: &mut AsmIr,
        state: &mut AbstractState,
        plan: SplicePlan,
        kind: SplicedExitKind,
        ret: SlotId,
        pc: BytecodePtr,
    ) -> JitResult<CompileResult> {
        // The degenerate fallback inside the instruction raises
        // generically from this pc, so home the locals exactly as the
        // generic arms do.
        state.locals_to_S(ir);
        state.load(ir, ret, GP::Rdx);
        let SplicePlan {
            host,
            callee,
            expect,
        } = plan;
        ir.push(AsmInst::SplicedExitToOuter {
            kind,
            host: Box::new(host),
            callee: Box::new(callee),
            expect,
            pc,
        });
        Ok(CompileResult::Raise)
    }

    /// Record an explicit branch or the fall-through to the next block.
    /// Both loop analysis and code generation must release block-local GP
    /// residents before the successor installs its loop pins. Only the pins
    /// themselves can survive the edge, even when the IR is discarded.
    fn finish_block(
        &mut self,
        ir: &mut AsmIr,
        mut state: AbstractState,
        end: BcIndex,
        branch: Option<BasicBlockId>,
    ) {
        state.flush_gp_keep_pin(ir);
        if let Some(dest) = branch {
            self.new_branch(end, dest, state, ir.edge_facts());
        } else {
            let next = self.iseq().bb_info.is_bb_head(end + 1).unwrap();
            self.new_continue(end, next, state, ir.edge_facts());
        }
    }

    ///
    /// Settle the class proofs of heap objects after Ruby code may have run.
    ///
    /// An object proved to be of class `C` stops being of it the moment it
    /// is given a singleton class (`def obj.m`, `extend`, `singleton_class`,
    /// `define_singleton_method`, `instance_eval` with a string), and any
    /// call may do that to any object this unit holds. Carrying the proof
    /// across the call is only sound while no instance of `C` has one yet
    /// (`ClassInfo::instance_singleton`, a one-way latch). So, at the head
    /// of the first instruction after such code:
    ///
    /// - a proof whose class has latched is dropped (a `self` proof, which
    ///   the unit is keyed by, is checked at run time instead: a class
    ///   guard that deopts if `self` has changed class);
    /// - every other proof is kept, and the unit records its class
    ///   (`singleton_deps`). The first singleton class given to an
    ///   instance of it poisons the unit's version word, so the
    ///   class-version guard emitted here — right after the call, before
    ///   any use of the proof — fails, and salvage refuses to re-stamp
    ///   (`Store::singleton_deps_hold`): the unit is recompiled, now
    ///   without the proof.
    ///
    /// The guard is the one the next call site would have emitted anyway,
    /// moved forward; what it newly covers is the guard-free uses in
    /// between — a folded `respond_to?`, an inlined `Array#[]`.
    /// See `doc/singleton_class_facts.md`.
    ///
    pub(super) fn settle_class_proofs(&mut self, state: &mut AbstractState, ir: &mut AsmIr) {
        state.set_class_proofs_settled();
        let state::ClassProofScan {
            kept,
            latched_consts,
            latched_self,
            ..
        } = state.settle_class_proofs(self.store);
        for (slot, v) in latched_consts {
            ir.lit2stack(v, slot);
            state.def_S(slot);
        }
        if !kept.is_empty() {
            for class in kept {
                if !self.deps.singleton_deps.contains(&class) {
                    self.deps.singleton_deps.push(class);
                }
            }
            self.guard_class_version(state, ir, true);
        }
        if let Some(class) = latched_self {
            let deopt = ir.new_deopt(state);
            ir.self2reg(GP::Rdi);
            ir.push(AsmInst::GuardClass(GP::Rdi, CachedClass::from_class(class), deopt));
        }
    }


    fn compile_instruction(
        &mut self,
        ir: &mut AsmIr,
        state: &mut AbstractState,
        bc_pos: BcIndex,
    ) -> JitResult<CompileResult> {
        let res = self.compile_instruction_inner(ir, state, bc_pos)?;
        // No elided allocation crosses a basic-block boundary
        // (`doc/escape_analysis.md`): one the block's last instruction left
        // is performed before the fall-through.
        if matches!(res, CompileResult::Continue) && !state.virtuals().is_empty() {
            self.settle_virtuals_at_bb_end(state, ir, bc_pos);
        }
        Ok(res)
    }

    fn compile_instruction_inner(
        &mut self,
        ir: &mut AsmIr,
        state: &mut AbstractState,
        bc_pos: BcIndex,
    ) -> JitResult<CompileResult> {
        assert!(state.no_capture_guard());
        let pc = self.get_pc(bc_pos);
        state.set_pc(pc);
        let trace_ir = TraceIr::from_pc(pc, self.store);
        // Materialize the elided allocations this instruction could observe
        // (`doc/escape_analysis.md`).
        self.settle_virtuals(state, ir, &trace_ir, bc_pos);
        state.begin_instruction(matches!(
            trace_ir,
            TraceIr::Mov(..) | TraceIr::FrozenLiteral(..) | TraceIr::Literal(..)
        ));
        let reads = trace_ir.read_slots(self.store);
        for &slot in &reads {
            state.note_read(slot);
            if !matches!(state.mode(slot), LinkMode::F(_)) {
                continue;
            }
            // A Float from an outer home borrows the owner's identity.
            // Capture the original Value before a call or store can
            // invalidate the link. If the owner deferred the box, ask
            // the next walk to keep its slot current.
            if let Some((outer, reg)) = state.dynvar_src(slot) {
                if !self.needs_float_identity(&trace_ir) {
                    continue;
                }
                if matches!(state.outer_mode(outer as usize, reg), Some(LinkMode::F(_))) {
                    self.note_deferral_cut(outer as usize, reg);
                }
            } else if !matches!(trace_ir, TraceIr::Mov(..) | TraceIr::MethodCall { .. })
                || self.float_consumed(bc_pos, slot)
            {
                continue;
            }
            // A live copy (including a folded SelfReturn / ArgReturn)
            // must share one box with its source.
            state.flush_gp(ir);
            state.load(ir, slot, GP::Rax);
        }
        // Ruby code ran since the last instruction (a call, a yield, a
        // generic operator): re-examine what the state believes about the
        // classes of the objects it holds before anything relies on it. A
        // `ret` relies on nothing — the caller settles what it gets back.
        // (Nor can the guards go on a call's trailing `InlineCache` word:
        // the VM cannot resume there.)
        // Condition flags left for the `CondBr` ahead (or that `CondBr`
        // already emitted by a dispatch) may only be crossed by words that
        // emit nothing: the call's trailing `InlineCache`.
        let flags_live = self.cond_flags_pending() || self.condbr_done_pending();
        debug_assert!(
            !flags_live
                || matches!(
                    trace_ir,
                    TraceIr::InlineCache | TraceIr::CondBr(_, _, true, _)
                ),
            "condition flags left for a CondBr crossed {bc_pos:?}"
        );
        // The settling guards would clobber the flags; the branch relies on
        // no class proof, and both of its successors still see the state
        // unsettled and settle at their first instruction.
        // A `CondBr` relies on no class proof (its successors settle at their
        // first instruction, as when the flags are live): skipping it keeps
        // a call result the previous instruction left in rax there for a
        // `ret` or a truthiness test.
        if !state.class_proofs_settled()
            && !flags_live
            && !matches!(
                trace_ir,
                TraceIr::Ret(_) | TraceIr::InlineCache | TraceIr::CondBr(..)
            )
        {
            self.settle_class_proofs(state, ir);
        }
        // ④-b: the unfrozen-slot proofs survive only across instructions
        // that provably execute no Ruby code and reach no safepoint — either
        // could freeze an object (a callee via `freeze`, a safepoint via
        // preemption into a thread that freezes it). Take the
        // set here; arms that compiled a transparent lowering publish it
        // back via `restore_unfrozen` (minus the slot they redefine), the
        // ivar-store arms consume it (skipping a redundant frozen guard)
        // and re-prove their receiver. Every other arm drops it.
        self.instr_unfrozen.clear();
        std::mem::swap(&mut self.instr_unfrozen, &mut self.unfrozen_slots);
        #[cfg(feature = "jit-debug")]
        if let Some(fmt) = TraceIr::format(self.store, self.iseq_id(), pc) {
            eprintln!("{fmt}");
        }
        // An arm flushes the local GP register file at its head only when it can
        // clobber the caller-saved pool (a C-ABI helper) *without* passing the
        // `get_using_fpr` chokepoint first — `get_using_fpr` itself flushes (see
        // `SlotState::get_using_fpr`), so an arm that reaches it (directly, via the
        // cached `send`, or inside its `ir.<helper>` / `jit_*` builder) before any
        // clobber needs no head flush. Every slot *read* goes through the
        // GP-resident-aware `load` / `write_back` / `copy_slot`, each of which
        // re-homes a live resident rather than reading a stale stack home, so
        // leaving a resident live into such an arm is safe. (That
        // resident-awareness was missing from the write-backs and `copy_slot`
        // and showed up as `string_scrub_block_form`
        // / `hash_*` JIT miscompiles until fixed.) A head flush is also a no-op when
        // the register file is empty.
        //
        // So the arms that omit the head flush are: the GP-aware integer `BinOp` /
        // `BinCmp`; the register-only / self-chokepointing
        // `FrozenLiteral` / `LoadConst` / `StoreConst` / `LoadIvar` / `StoreIvar` /
        // `Ret`; `MethodCall` / `Yield` / `Index` / `IndexAssign` (route through
        // `send` / the yield lowerings); and every arm whose body reaches
        // `get_using_fpr` (the `new_*` builders, cvar/gvar accessors, `*Def`,
        // `Defined*`).
        //
        // `LoadIvar` omits the head flush: it loads the ivar straight into a pool
        // register (a resident) and its emission clobbers no other pool register
        // (the load writes only its `dst` and rdi/rdx/rsi scratch). The earlier
        // `core/math` regression that looked like a "prior resident corrupted
        // across the load" was really the `S -> Sf` stale-home bug, fixed in
        // `FprLoad`/`FprFixnumLoad::FromStack` (flush the resident home before the
        // float conversion); with that fix a resident living across `LoadIvar` is
        // sound, so the value can feed a following op without a stack round-trip.
        match trace_ir {
            TraceIr::InitMethod(info) => {
                state.flush_gp(ir);
                assert!(!self.is_loop());
                ir.push(AsmInst::Init {
                    info: Box::new(info),
                    prologue_offset: PrologueOffset::Hint(self.current_frame_id()),
                });
                ir.push(AsmInst::Preparation);
                // Callee-entry GC/preempt poll, mirroring the VM's
                // `vm_init` (see init_method.rs): the prologue has just
                // completed — frame linked, rsp adjusted, non-arg
                // registers nil-filled, nothing register-resident yet —
                // so this is a fully frame-consistent poll point that
                // fires on every entry regardless of the caller
                // (including the poll-free Rust invokers).
                //
                // A frameless callee has no frame to make consistent, and
                // makes no call: its caller's own polls cover it, and its
                // loops' heads leave through an exit when one is due.
                if !self.in_frameless_frame() {
                    state.exec_gc(ir, false, pc, pc + 1isize);
                } else {
                    // No poll, no call: the entry is transparent to the
                    // unfrozen proofs (a fresh `self`, `AsmInfo::self_fresh`).
                    self.restore_unfrozen(None);
                    // `Preparation` loads `self` into rdi for its var-table
                    // check, and its table-extending cold path reloads it
                    // after the call, so rdi holds `self` on both paths.
                    state.note_rdi_holds(ir, SlotId::self_());
                    ir.mark_entry_rdi();
                    // The positionals a `yield` handed over in registers
                    // of the pool (`yield_entry_regs`): the register is
                    // the parameter's only copy, so a dirty holder. The
                    // window slot is written when the holder is spilled
                    // (an eviction, the end of the block, an exit that
                    // makes the window a frame), and never for a
                    // parameter that is dead by then.
                    for (reg, param) in self.current_frame().entry_regs() {
                        // The yield stored nothing for it.
                        assert!(
                            matches!(state.mode(param), LinkMode::S(_)),
                            "{param:?} arrives in {reg:?} as {:?}",
                            state.mode(param)
                        );
                        state.bind_gp_resident(reg, param);
                    }
                }
            }
            TraceIr::LoopStart { .. } => {
                // The poll preserves every caller-saved register, so the
                // loop pin survives it — unless the frame's locals may be
                // captured: another thread scheduled at the poll could
                // then store to the pinned local through the capture.
                if state.no_capture_guard() {
                    state.flush_gp_keep_pin(ir);
                } else {
                    state.flush_gp(ir);
                }
                state.unset_side_effect_guard();
                self.inc_loop_count();
                if self.in_frameless_frame() {
                    // A frameless body cannot poll: the collector, the
                    // scheduler and the frame walks cannot see its window.
                    // When the poll word is armed the body leaves instead,
                    // through a materializing exit (the guard is down from
                    // here on) that resumes the interpreter at this
                    // `loop_start`, which polls in a frame of its own.
                    // The word is armed rarely (a collection request, a
                    // timeslice tick, a signal), so the rest of such a call
                    // running in the interpreter costs next to nothing.
                    let exit = ir.new_deopt_with_pc(state, pc);
                    ir.push(AsmInst::PollExit(exit));
                } else {
                    // Another thread may run at the poll and widen an ivar
                    // type; the poll deopts then (`ivar_ty::poison_epoch`),
                    // so the typed loads after it need no new guard.
                    state.exec_gc(ir, false, pc, pc);
                }
            }
            // Touches no slot and no allocated register. But a counted
            // hit is observable: a frameless body that left after it by a
            // redo exit (the caller performs the whole call again) would
            // count it twice, so from here on its exits materialize.
            TraceIr::Cover(addr) => {
                state.unset_side_effect_guard();
                ir.push(AsmInst::Cover(addr));
            }
            TraceIr::LoopEnd => {
                state.flush_gp(ir);
                state.unset_side_effect_guard();
                assert_ne!(0, self.loop_count());
                self.dec_loop_count();
                // The positional check backs up the counter: when an inner
                // loop's `loop_end` sits in dead code the counter never
                // returns to zero, but the region's own `loop_end` must
                // still emit the exit bridge — otherwise execution falls
                // off the end of the compiled unit into unemitted memory.
                if self.is_loop() && (self.loop_count() == 0 || self.is_loop_region_end(bc_pos)) {
                    ir.deopt(state);
                    return Ok(CompileResult::ExitLoop);
                }
            }
            TraceIr::FrozenLiteral(dst, val) => {
                if let Some(imm) = val.is_immediate() {
                    state.def_C(dst, imm);
                } else if val.class() == RANGE_CLASS && self.try_elide_literal(state, dst, val) {
                    // A `lo..hi` literal with immediate endpoints is a
                    // template the escape analysis answers from
                    // (`doc/escape_analysis.md` §7); a use that needs the
                    // object gets the literal itself, uncopied.
                    self.restore_unfrozen(Some(dst));
                    return Ok(CompileResult::Continue);
                } else if matches!(val.unpack(), RV::BigInt(_)) {
                    // A bignum literal (`x >= 0x8000_0000_0000_0000`, the
                    // dewasm sign-test idiom) folds as `LinkMode::C` like a
                    // bignum from the constant cache (`load_constant`), so
                    // the comparison/binop lowerings see its compile-time
                    // sign instead of emitting a fixnum guard the heap
                    // Integer fails on every execution. GC safety is the
                    // const fold's: `wb_literal` writes the value back to
                    // the stack slot before every safepoint.
                    state.def_C(dst, val);
                } else {
                    // Load the literal straight into a GP-pool register resident
                    // rather than through rax to the stack home (see `def_lit2gp`).
                    state.def_lit2gp(ir, dst, val);
                }
                // Pure register/stack work.
                self.restore_unfrozen(Some(dst));
            }
            TraceIr::StringFreeze(dst, val) => {
                // After a refinement even an unrefined call site receives
                // a fresh String. Match the VM's global guard here: a
                // scope-only guard would change object identity on warm-up.
                if self.store.is_basic_op_pair(STRING_CLASS, IdentId::FREEZE)
                    && !self
                        .store
                        .basic_op_redefined_for(STRING_CLASS, IdentId::FREEZE)
                {
                    // The builtin `String#freeze`: the answer is the interned
                    // literal itself, loaded like any frozen literal. The
                    // recorded dependency evicts this body if `freeze` is
                    // later redefined.
                    self.record_bop_dep(CachedClass::STRING, IdentId::FREEZE);
                    state.def_lit2gp(ir, dst, val);
                    self.restore_unfrozen(Some(dst));
                } else {
                    // Redefined: the interpreter's helper copies the literal
                    // and calls whatever `freeze` is now. Rare enough that
                    // an unconditional exit is the whole treatment.
                    ir.deopt(state);
                    return Ok(CompileResult::Cease);
                }
            }
            TraceIr::Literal(dst, val) => {
                if self.try_elide_literal(state, dst, val) {
                    self.restore_unfrozen(Some(dst));
                    return Ok(CompileResult::Continue);
                }
                state.discard(dst);
                let using_fpr = state.get_using_fpr(ir);
                ir.deep_copy_lit(using_fpr, val);
                state.def_reg2acc_concrete_value(ir, GP::Rax, dst, val);
                // The deep copy (inline or `value_deep_copy`) is pure Rust —
                // structural copy + allocation, no Ruby dispatch, no
                // safepoint.
                self.restore_unfrozen(Some(dst));
            }
            TraceIr::Array { dst, callid } => {
                if self.try_elide_array(state, ir, dst, callid) {
                    return Ok(CompileResult::Continue);
                }
                let CallSiteInfo { args, pos_num, .. } = self.store[callid];
                state.write_back_range(ir, args, pos_num as u16);
                state.discard(dst);
                let using_fpr = state.get_using_fpr(ir);
                // A no-splat literal whose length fits the array's inline
                // storage (including the empty literal `[]`) can be allocated
                // inline from the free list, with no runtime call. Otherwise
                // fall back to `gen_array`.
                let inline = if self.store[callid].splat_pos().is_empty()
                    && pos_num <= ARRAY_INLINE_CAPA
                {
                    Some((args, pos_num as u16))
                } else {
                    None
                };
                ir.new_array(using_fpr, callid, inline);
                state.def_reg2acc_class(ir, GP::Rax, dst, ARRAY_CLASS);
            }
            TraceIr::Lambda { .. } => {
                state.flush_gp(ir);
                return Err(CompileError);
            }
            TraceIr::Hash { dst, args, len } => {
                state.write_back_range(ir, args, len * 2);
                state.discard(dst);
                let using_fpr = state.get_using_fpr(ir);
                let error = ir.new_error(state);
                ir.new_hash(using_fpr, args, len as _);
                ir.handle_error(error);
                state.def_rax2acc(ir, dst);
                self.check_bop_after_helper(state, ir);
            }
            TraceIr::HashInsert { hash, args, len } => {
                state.write_back_range(ir, args, len * 2);
                state.write_back_slots(ir, &[hash]);
                let using_fpr = state.get_using_fpr(ir);
                let error = ir.new_error(state);
                ir.hash_insert(using_fpr, hash, args, len as _);
                ir.handle_error(error);
                state.def_rax2acc(ir, hash);
                self.check_bop_after_helper(state, ir);
            }
            TraceIr::ArrayConcat { dst, src } => {
                state.write_back_slots(ir, &[dst, src]);
                let using_fpr = state.get_using_fpr(ir);
                let error = ir.new_error(state);
                ir.array_concat(using_fpr, dst, src);
                ir.handle_error(error);
                state.def_rax2acc(ir, dst);
                self.check_bop_after_helper(state, ir);
            }
            TraceIr::Range {
                dst,
                start,
                end,
                exclude_end,
            } => {
                if self.try_elide_range(state, ir, dst, start, end, exclude_end) {
                    return Ok(CompileResult::Continue);
                }
                state.write_back_slots(ir, &[start, end]);
                // Range construction can raise. Keep the old destination for
                // rescue and snapshot the frame after flushing GP residents,
                // since the helper can clobber their registers.
                let using_fpr = state.get_using_fpr(ir);
                let error = ir.new_error(state);
                ir.new_range(start, end, exclude_end, using_fpr, error);
                state.def_rax2acc(ir, dst);
                self.check_bop_after_helper(state, ir);
            }

            TraceIr::LoadConst(dst, id) => {
                return self.load_constant(state, ir, dst, id);
            }
            TraceIr::StoreConst(src, id) => {
                state.store_constant(ir, src, id);
            }
            TraceIr::LoadIvar(dst, name, cache) => {
                let self_class = self.self_class();
                if let Some(ivarid) = self.store[self_class].get_ivarid(name) {
                    if let Some((cached_class, cached_ivarid)) = cache
                        && cached_class == self_class
                    {
                        assert_eq!(ivarid, cached_ivarid);
                    }
                    self.load_ivar(state, ir, dst, self_class, ivarid);
                    // Memory reads into a pool register: transparent.
                    self.restore_unfrozen(Some(dst));
                } else {
                    return Ok(CompileResult::Recompile(RecompileReason::IvarIdNotFound));
                }
            }
            TraceIr::StoreIvar(src, name, cache) => {
                let self_class = self.self_class();
                if let Some(ivarid) = self.store[self_class].get_ivarid(name) {
                    if let Some((cached_class, cached_ivarid)) = cache
                        && cached_class == self_class
                    {
                        assert_eq!(ivarid, cached_ivarid);
                    }
                    let instr_proven = self.instr_unfrozen_contains(SlotId::self_());
                    // The proof may also come from earlier in the stream,
                    // across instructions that run no Ruby code, or from
                    // every way into this block (`AsmIr::self_unfrozen_live`).
                    let frozen_checked = instr_proven || ir.self_unfrozen_live();
                    // Still fresh at this instruction (`AsmInfo::self_fresh`):
                    // no instruction since the caller's allocation could reach
                    // a safepoint, so `self` has seen no collection and is
                    // young — a store into it needs no write barrier.
                    let self_young = instr_proven && self.current_frame().self_fresh;
                    // A hidden slot is written on a frozen object too (a
                    // frozen Mutex still locks), so its store carries no
                    // frozen guard — and proves nothing about `self`.
                    let hidden = name.is_hidden_ivar();
                    self.store_ivar(
                        state,
                        ir,
                        src,
                        self_class,
                        ivarid,
                        frozen_checked || hidden,
                        self_young,
                    );
                    // The store itself runs no Ruby code (the heap-table
                    // grow path is a Rust call), so the other proofs
                    // survive; the guard (or the carried proof) just
                    // established that self is not frozen here.
                    self.restore_unfrozen(None);
                    if frozen_checked || !hidden {
                        self.prove_unfrozen(SlotId::self_());
                        if !self.in_dispatch_arm() && !self.in_set_guarded_arm() {
                            ir.assume_self_unfrozen();
                        }
                    }
                    state.unset_side_effect_guard();
                } else {
                    return Ok(CompileResult::Recompile(RecompileReason::IvarIdNotFound));
                }
            }
            TraceIr::LoadCvar { dst, name } => {
                state.jit_load_cvar(ir, name, dst);
                state.unset_side_effect_guard();
            }
            TraceIr::CheckCvar { dst, name } => {
                state.jit_check_cvar(ir, name, dst);
            }
            TraceIr::StoreCvar { src: val, name } => {
                state.jit_store_cvar(ir, name, val);
                state.unset_side_effect_guard();
            }
            TraceIr::LoadGvar { dst, name } => {
                state.jit_load_gvar(ir, name, dst);
            }
            TraceIr::StoreGvar { src: val, name } => {
                state.jit_store_gvar(ir, name, val);
                state.unset_side_effect_guard();
            }
            TraceIr::LoadDynVar(dst, src) => {
                // A local of a frame of this unit that no closure holds is
                // one `mov` from the native frame: it is loaded into a
                // pool register, and the residents stay (as for
                // `LoadIvar`). Any other walks the LFP chain through rax
                // and stores the value in *dst*'s home.
                let in_unit =
                    matches!(self.outer_specialized_ids(state, src.outer), Some((_, _, true)));
                if !in_unit {
                    state.flush_gp(ir);
                }
                assert!(!dst.is_self());
                // The outer frame may still be *holding* this local rather
                // than keeping it in its slot — nothing writes a `C` out
                // until the claim is surrendered — so the slot would read
                // stale. Take the constant instead, which is what carrying
                // it across the call was for.
                if let Some(v) = self.dynvar_const(state, &src) {
                    state.def_C(Some(dst), v);
                    self.restore_unfrozen(Some(dst));
                    return Ok(CompileResult::Continue);
                }
                // Stage 3a/B: the outer frame holds a Float-guarded `Sf`
                // view of this local — read the raw f64 straight from the
                // view's home into a bare `F` of this frame: no slot load,
                // no guard, no unbox. The eager boxed copy the first cut
                // paid for (defining `Sf`, because a bare `F`'s Value use
                // re-boxed the copy-through pattern `zr, zi = tr, ti`) is
                // replaced by a *home alias* (stage B): the owner's slot
                // still holds the boxed twin, so a Value use loads it from
                // there — same cost as the eager copy, paid only when a
                // Value use actually occurs, and a pure-float read pays a
                // single load. The alias dies at anything that could
                // rewrite the owner's slot (chain stores, call
                // boundaries). Capture the original box before handing
                // the value across such a boundary.
                if let Some((ids, extra, true)) = self.outer_specialized_ids(state, src.outer)
                    && let Some(afpr) = state.outer_float_home(src.outer, src.reg)
                {
                    // Stage B's slot-reading alias only under `Sf` — a
                    // stage-1'' deferred `F(home)` leaves the owner's slot
                    // stale, so a Value use must re-box from the raw f64,
                    // never load the slot.
                    let alias = state
                        .outer_sf_float(src.outer, src.reg)
                        .map(|_| crate::codegen::jitgen::state::DynVarAliasLoad {
                            ids: ids.clone(),
                            extra,
                            reg: src.reg,
                        });
                    if let Some(home) = self.outer_fpr_home_hint(ids, extra, src.outer, afpr) {
                        let dfpr = state.def_F(dst);
                        ir.push(AsmInst::LoadOuterFprHomeF {
                            dst: dfpr,
                            home: Box::new(home),
                        });
                        // Remember the owner even if it has no boxed twin yet.
                        // A copy to another local can make its identity observable.
                        state.set_dynvar_src(dst, src.outer, src.reg);
                        if let Some(alias) = alias {
                            state.set_dynvar_alias(dst, alias);
                        }
                        self.restore_unfrozen(Some(dst));
                        return Ok(CompileResult::Continue);
                    }
                }
                let (src_outer, src_reg) = (src.outer, src.reg);
                if !self.load_dynvar_resident(state, ir, &src, dst) {
                    self.load_dynvar(state, ir, src);
                    state.def_rax2acc(ir, dst);
                }
                // Stage-A use propagation: remember where the value came
                // from — a later raw-f64 consumption of *dst* is float-use
                // evidence about the owner's slot, which
                // `AbstractState::use_as_float` lands on the chain.
                state.set_dynvar_src(dst, src_outer, src_reg);
                // LFP-chain walk + loads: transparent.
                self.restore_unfrozen(Some(dst));
            }
            TraceIr::StoreDynVar(dst, src) => {
                // The store of a value held in its home or in a pool
                // register to a local of a frame of this unit is one
                // `mov`, whatever the residents are. Anything else may
                // call out (boxing a Float) or walks the LFP chain.
                let in_place = matches!(state.mode(src), LinkMode::S(_))
                    && matches!(self.outer_specialized_ids(state, dst.outer), Some((_, _, true)));
                if !in_place {
                    state.flush_gp(ir);
                }
                self.store_dynvar(state, ir, dst, src, bc_pos);
                // Stage-B home-aliased reads: the store may have rewritten
                // any owner slot an alias points at. (`store_dynvar`'s own
                // `load` of the stored value consulted the aliases first,
                // which is sound — that load precedes the store.)
                state.clear_dynvar_aliases();
                state.unset_side_effect_guard();
                // Writes an *outer*-frame slot (the Float-guard miss is a
                // trace exit); this frame's slots and their proofs are
                // untouched.
                self.restore_unfrozen(None);
            }
            TraceIr::BlockArgProxy(ret, outer, slot) => {
                state.flush_gp(ir);
                // The `&block` parameter's slot decides at run time:
                // assigned (non-zero), its value is forwarded; empty, the
                // frame's block handler is. Only a literal the abstract
                // state knows was assigned on this path folds here. An
                // anonymous `&` / `...` has no slot (`slot == 0`).
                if let Some(v) = self.block_param_slot_constant(state, outer, slot) {
                    state.def_C(ret, v);
                    return Ok(CompileResult::Continue);
                }
                // When the caller chain provably passes no block —
                // including through `(...)` block-forwarding sites
                // (`resolve_given_block` walks them) — the forwarded
                // block of an anonymous parameter (which cannot be
                // assigned) is nil at compile time. Fold the proxy to a
                // constant `nil` instead of materializing it every call
                // (`outer == 0`: the proxy refers to this frame's own
                // block param). A deopt resumes the interpreter, which
                // re-runs this `BlockArgProxy` bytecode and computes the
                // same nil.
                if slot.0 == 0
                    && outer == 0
                    && self.is_specialized()
                    && let Some(None) = self.resolve_given_block()
                {
                    state.def_C(ret, Value::nil());
                } else if outer == 0 {
                    // The method's block leaves for code outside the unit
                    // (see `JitContext::note_block_handler_escape`).
                    self.note_block_handler_escape(state, ir);
                    state.def_S(ret);
                    ir.block_arg_proxy(ret, outer, slot);
                } else {
                    // A method's block forwarded from a nested block: the
                    // frames in between are counted at run time
                    // (`runtime::block_arg_forward`), which may fall back to
                    // materializing the Proc.
                    self.note_block_handler_escape(state, ir);
                    state.def_S(ret);
                    ir.block_arg(state, ret, outer, pc, true);
                    state.unset_side_effect_guard();
                }
            }
            TraceIr::BlockArg(ret, outer, slot) => {
                state.flush_gp(ir);
                // An assigned literal needs no materialization.
                if let Some(v) = self.block_param_slot_constant(state, outer, slot) {
                    state.def_C(ret, v);
                    return Ok(CompileResult::Continue);
                }
                // The method's block becomes a Proc the unit cannot
                // follow (see `JitContext::note_block_handler_escape`).
                self.note_block_handler_escape(state, ir);
                state.def_S(ret);
                ir.block_arg(state, ret, outer, pc, false);
                state.unset_side_effect_guard();
            }
            TraceIr::BlockParamTruth(ret, outer, slot) => {
                // A frameless method's parameter is what its call site
                // passes.
                if let Some(given) = self.frameless_block_param(outer, slot) {
                    let v = if given {
                        Value::bool(true)
                    } else {
                        Value::nil()
                    };
                    state.def_C(ret, v);
                    self.restore_unfrozen(Some(ret));
                    return Ok(CompileResult::Continue);
                }
                state.flush_gp(ir);
                match self.block_param_slot(state, ir, outer, slot) {
                    BlockParamSlot::Const(v) => state.def_C(ret, v),
                    // An assigned Float: true.
                    BlockParamSlot::StaleFloat => state.def_C(ret, Value::bool(true)),
                    BlockParamSlot::Memory => {
                        ir.block_param_test(outer, slot, false);
                        state.def_rax2acc(ir, ret);
                    }
                }
                // Loads and compares: transparent.
                self.restore_unfrozen(Some(ret));
            }
            TraceIr::BlockParamYields(ret, outer, slot) => {
                // A frameless method's parameter is what its call site
                // passes: with a literal block, `blk.call` is a `yield`
                // for as long as `Proc#call` is the builtin. The mark is
                // never taken back, so the exit's recompile finds it set
                // and compiles the call.
                if let Some(given) = self.frameless_block_param(outer, slot) {
                    let yields = given && !self.store.proc_call_redefined;
                    if yields {
                        let deopt = match self.recv_miss_recompile_target() {
                            Some(target) => ir.new_recompile_deopt(
                                state,
                                RecompileReason::ProcCallRedefined,
                                target,
                            ),
                            None => ir.new_deopt(state),
                        };
                        ir.push(AsmInst::GuardProcCall(deopt));
                    }
                    state.def_C(ret, Value::bool(yields));
                    self.restore_unfrozen(Some(ret));
                    return Ok(CompileResult::Continue);
                }
                state.flush_gp(ir);
                match self.block_param_slot(state, ir, outer, slot) {
                    // Assigned: `blk.call` calls what was assigned.
                    BlockParamSlot::Const(_) | BlockParamSlot::StaleFloat => {
                        state.def_C(ret, Value::bool(false))
                    }
                    // The parameter is the enclosing method's (bytecodegen
                    // emits the instruction for no other), so a call site
                    // known to pass no block leaves nothing to yield to.
                    BlockParamSlot::Memory if matches!(self.resolve_given_block(), Some(None)) => {
                        state.def_C(ret, Value::bool(false))
                    }
                    BlockParamSlot::Memory => {
                        ir.block_param_test(outer, slot, true);
                        state.def_rax2acc(ir, ret);
                    }
                }
                self.restore_unfrozen(Some(ret));
            }
            TraceIr::BlockParamRecv(ret, outer, slot) => {
                // The placeholder of a `blk.call` that yields: this very
                // answer of the `BlockParamYields` before it, under its
                // guard.
                if self.frameless_block_param(outer, slot) == Some(true)
                    && !self.store.proc_call_redefined
                    && self.follows_block_param_yields(bc_pos, outer, slot)
                {
                    state.def_C(ret, Value::bool(true));
                    self.restore_unfrozen(Some(ret));
                    return Ok(CompileResult::Continue);
                }
                state.flush_gp(ir);
                match self.block_param_slot(state, ir, outer, slot) {
                    BlockParamSlot::Const(v) => state.def_C(ret, v),
                    // `blk = 1.5` in an outer frame of the unit, then
                    // `blk.call` in a block: the interpreter's to run.
                    BlockParamSlot::StaleFloat => return Ok(CompileResult::Deopt),
                    BlockParamSlot::Memory => {
                        // Never makes a Proc here (it deopts instead), so
                        // the method's block does not leave the unit, and
                        // the helper runs no Ruby code.
                        ir.block_param_recv(state, ret, outer, slot, pc);
                        state.def_S(ret);
                    }
                }
            }
            TraceIr::BlockParamRecheck(ret, ..) => {
                // `nil`, the `yield` stands, behind a test of the mark.
                // The exit makes the Proc in the interpreter, and needs no
                // recompile: with the mark up, no later `BlockParamYields`
                // comes this way.
                //
                // A frameless body runs no code of the program that is not
                // compiled into it, so what `BlockParamYields` tested
                // still holds.
                if !(self.in_frameless_frame() && state.class_version_guard()) {
                    let deopt = ir.new_deopt(state);
                    ir.push(AsmInst::GuardProcCall(deopt));
                }
                state.def_C(ret, Value::nil());
                // A load and a compare: transparent.
                self.restore_unfrozen(Some(ret));
            }

            TraceIr::UnOp {
                kind,
                _dst: dst,
                src,
                ic,
                polymorphic,
            } => {
                return self.unary_op(state, ir, kind, dst, src, ic, polymorphic, bc_pos);
            }

            TraceIr::BinOp {
                kind,
                dst,
                lhs,
                rhs,
                ic,
                polymorphic,
                overflowed,
            } => {
                return self.binary_op(
                    state,
                    ir,
                    kind,
                    dst,
                    lhs,
                    rhs,
                    ic,
                    polymorphic,
                    overflowed,
                    bc_pos,
                );
            }
            TraceIr::BinCmp {
                kind,
                dst,
                lhs,
                rhs,
                ic,
                polymorphic,
                fused,
            } => {
                // `case v when lo..hi` with the Range elided: the compare
                // in place (`doc/escape_analysis.md`).
                if matches!(kind, CmpKind::TEq)
                    && state.virtual_at(lhs).is_some()
                    && self.consume_virtual_teq(state, ir, dst, lhs, rhs, bc_pos, fused)
                {
                    return Ok(CompileResult::Continue);
                }
                // A comparison whose boolean only the following `CondBr`
                // reads: install that branch as the sink, so the inline
                // generator may leave its answer in the condition flags
                // (and a dispatch emit the branch per arm).
                let sink = if fused { self.cond_sink_after(bc_pos, dst) } else { None };
                // Nothing may come between the flags and the branch: the
                // block end's allocations go first (issue #1837).
                if let Some(sink) = &sink {
                    self.settle_virtuals_for_sink(state, ir, &reads, sink.pos);
                }
                return self.with_cond_sink(sink, |this| {
                    this.binary_cmp(
                        state,
                        ir,
                        kind,
                        dst,
                        lhs,
                        rhs,
                        ic,
                        polymorphic,
                        fused,
                        bc_pos,
                    )
                });
            }
            TraceIr::Index {
                _dst: _,
                base,
                idx,
                class: ic,
                polymorphic,
            } => return self.index(state, ir, base, idx, ic, polymorphic, bc_pos),
            TraceIr::IndexAssign {
                base,
                idx,
                src,
                class: ic,
                _polymorphic: _,
            } => {
                assert_eq!(idx.0 + 1, src.0);
                return self.index_assign(state, ir, base, idx, src, ic, bc_pos);
            }
            TraceIr::MethodCall {
                _polymorphic: _,
                callid,
                cache,
            } => {
                // A method-call condition (`if a.even?` — bytecodegen
                // marked the following CondBr optimizable): install that
                // branch as the sink, exactly as for a comparison. A
                // predicate generator may answer in the condition flags; a
                // dispatch emits the branch at the end of every arm.
                let sink = self.cond_sink_after_call(bc_pos, self.store[callid].dst);
                // As for a comparison: the block end's allocations first.
                if let Some(sink) = &sink {
                    self.settle_virtuals_for_sink(state, ir, &reads, sink.pos);
                }
                // A predicate on an elided receiver takes the sink too
                // (`(0...n).include?(i)` answers in the flags).
                if state.virtual_at(self.store[callid].recv).is_some() {
                    let saved = self.swap_cond_sink(sink);
                    let res = self.consume_virtual(state, ir, callid, bc_pos);
                    self.swap_cond_sink(saved);
                    if let Some(res) = res {
                        if !matches!(res, CompileResult::Continue) {
                            self.discard_cond_results();
                        }
                        return Ok(res);
                    }
                    // Declined: nothing it emitted reads the sink.
                    self.discard_cond_results();
                }
                return self.with_cond_sink(sink, |this| this.method_call(state, ir, callid, cache));
            }
            TraceIr::Yield { callid } => {
                // Specialized (inlined) yield is lowered on both x86 and aarch64.
                if let Some(block_info) = self.current_method_given_block()
                    && let Some(iseq) = self.store[block_info.block_fid].is_iseq()
                {
                    // `yield [k, v]` whose Array was elided and kept for this
                    // yield (`settle_virtuals`): yield the elements through
                    // the expanded twin instead, the Array never built. The
                    // object stays in the state until the block's arguments
                    // are filled, so an exit that hands the yield back to the
                    // interpreter (a frameless block's redo) builds it.
                    let arg = self.store[callid].args;
                    let Some(src) = state.virtual_at(arg) else {
                        // One value into a block that would auto-splat it:
                        // through the scalar twin when the value provably
                        // is not expanded (`yield_lone_arg`).
                        let (callid, imm_scalar) =
                            self.yield_lone_arg(state, ir, callid, block_info.block_fid);
                        return self.compile_yield_specialized(
                            state,
                            ir,
                            callid,
                            &block_info,
                            iseq,
                            imm_scalar,
                        );
                    };
                    // `settle_virtuals` keeps an object in the argument slot
                    // only for this very consumer (`may_consume_virtual`).
                    let exp = self
                        .yield_expanded_for(callid, arg, src, bc_pos)
                        .expect("an elided yield argument without its expanded twin");
                    let res =
                        self.compile_yield_specialized(state, ir, exp, &block_info, iseq, false)?;
                    if let Some(src) = state.take_virtual(arg) {
                        state.discard_dead_elements(src, arg);
                    }
                    return Ok(res);
                }
                // Not inlined: the block becomes a unit of its own, and
                // whatever it stores it stores where we cannot see it. So
                // hand the block's home chain over in its slots and keep
                // no claim about any of it, exactly as a call that passes a
                // block to a callee outside the unit does. When
                // `resolve_given_block` pinned the block to an in-unit
                // literal (`block_info.outer` frames up — a builtin-bodied
                // block, or a dispatch arm), that home chain is in this
                // state; otherwise the block came in through the root's own
                // block argument, its home lies outside the unit, and no
                // in-chain frame is reachable through it.
                //
                // Belt and braces with the `generic_yield` flag below: the
                // flag settles what the *caller* may still believe when
                // this compile returns, which is a different frame from any
                // in this chain (a `yield` reaches the block given to the
                // enclosing method, whose home is that method's caller —
                // and the lexical chain stops at the enclosing method). One
                // does not cover the other, and neither is worth resting on
                // a per-case proof.
                //
                // A method compiled for a call site that passes `&:sym`
                // knows what the block is without having one to inline:
                // `yield x` is the call `x.sym`.
                if let Some(symbol) = self.current_method_given_symbol()
                    && let Some(res) = self.symbol_yield(state, ir, callid, symbol)?
                {
                    return Ok(res);
                }
                self.generic_yield(state, ir, callid);
            }
            TraceIr::InlineCache => {
                // The operand-carrier word of a two-word instruction: emits
                // nothing, so the ④-b proofs pass straight through.
                self.restore_unfrozen(None);
            }

            TraceIr::ArrayTEq { lhs, rhs } => {
                state.flush_gp(ir);
                state.write_back_slots(ir, &[lhs, rhs]);
                state.discard(lhs);
                let error = ir.new_error(state);
                ir.array_teq(state, lhs, rhs);
                ir.handle_error(error);
                state.def_rax2acc(ir, lhs);
                state.unset_side_effect_guard();
                self.check_bop_after_helper(state, ir);
            }

            TraceIr::ArrayAny { reg } => {
                state.flush_gp(ir);
                state.write_back_slots(ir, &[reg]);
                state.discard(reg);
                // `array_any` performs no user-visible call and cannot raise,
                // so no error edge is needed.
                ir.array_any(state, reg);
                state.def_rax2acc(ir, reg);
                state.unset_side_effect_guard();
            }

            // The operand of a `*splat` in a frameless body, which may not
            // call the helper (it can run `#to_a`): an Array passes as it
            // is, as on the helper's own fast path, and anything else
            // leaves. A site that keeps leaving is stamped and takes the
            // helper from its recompile on (`RecompileReason::ImpureHelper`).
            TraceIr::ToA { dst, src } if self.wants_pure_helper(state) => {
                state.flush_gp(ir);
                state.load(ir, src, GP::Rax);
                let deopt = self.pure_helper_miss(state, ir);
                let array = CachedClass::from_class(ARRAY_CLASS);
                state.guard_class(ir, src, GP::Rax, array, deopt);
                state.def_reg2acc_class(ir, GP::Rax, dst, ARRAY_CLASS);
            }
            TraceIr::ToA { dst, src } => {
                state.flush_gp(ir);
                let error = ir.new_error(state);
                state.write_back(ir, src, Keep::All);
                // Ruby runs only off the Array fast path, so the basic-op
                // check (`check_bop_after_helper`) is on that path alone;
                // its exit sees the result stored in `dst`.
                let mut after = state.clone();
                after.def_S(dst);
                after.unset_side_effect_guard();
                let deopt = ir.bop_deopt_after(&after, self.recv_miss_recompile_target());
                ir.to_a(state, src, (dst, deopt));
                ir.handle_error(error);
                state.def_rax2acc(ir, dst);
                state.unset_side_effect_guard();
            }
            TraceIr::BlockCode { dst, src } => {
                // `nil` and a Proc pass as they are; anything else but a
                // Symbol passes what its `to_proc` answers
                // (`runtime::jit_block_code`). A Symbol becomes something
                // else in a scope with refinements active, or once
                // `Symbol#to_proc` is redefined. The set is this body's, a
                // compile-time constant (`using` bumps the class version);
                // that `Symbol#to_proc` is the builtin is an assumption the
                // class-version guard keeps, recorded so the salvage asks
                // it again.
                let set = self.refinements();
                let class = state.class(src);
                let builtin_to_proc =
                    class == Some(SYMBOL_CLASS) && self.assume_builtin_symbol_to_proc(state, ir);
                if matches!(class, Some(NIL_CLASS) | Some(PROC_CLASS))
                    || (builtin_to_proc && set.is_empty())
                {
                    if dst != src {
                        if !matches!(state.mode(src), LinkMode::S(_) | LinkMode::C(_)) {
                            state.flush_gp(ir);
                        }
                        state.copy_slot(ir, src, dst);
                    }
                } else if builtin_to_proc {
                    // Runs no Ruby and cannot fail.
                    state.flush_gp(ir);
                    state.write_back(ir, src, Keep::All);
                    ir.block_code(state, src, set, pc, None);
                    state.def_rax2acc(ir, dst);
                } else {
                    // Any value: `nil` and a Proc pass inline, and only
                    // anything else calls, out of line. Only that call can
                    // fail or run Ruby (`to_proc`), so the error check and
                    // the basic-op check (`check_bop_after_helper`) are
                    // there too. Both paths leave the result in `dst`.
                    state.flush_gp(ir);
                    state.write_back(ir, src, Keep::All);
                    let error = ir.new_error(state);
                    let mut after = state.clone();
                    after.def_S(dst);
                    after.unset_class_version_guard();
                    after.unset_const_version_guard();
                    after.unset_side_effect_guard();
                    let deopt = ir.bop_deopt_after(&after, self.recv_miss_recompile_target());
                    ir.block_code(state, src, set, pc, Some((dst, deopt, error)));
                    state.unset_class_version_guard();
                    state.unset_const_version_guard();
                    state.unset_side_effect_guard();
                    state.def_S(dst);
                }
            }
            TraceIr::Mov(dst, src) => {
                // An elided object moving into a temporary
                // (`settle_virtuals` has materialized any the move may not
                // take).
                if state.virtual_at(src).is_some() {
                    self.consume_virtual_mov(state, dst, src, bc_pos);
                    self.restore_unfrozen(Some(dst));
                    return Ok(CompileResult::Continue);
                }
                // GP-aware for a stack-homed or constant `src`: the copy
                // becomes a shared GP register (see `copy_slot`), so the
                // residents stay live across it. The fpr forms read `src`'s
                // stack home and are not resident-aware, so they flush.
                if !matches!(state.mode(src), LinkMode::S(_) | LinkMode::C(_)) {
                    state.flush_gp(ir);
                }
                state.copy_slot(ir, src, dst);
                // Pure copy; dst now holds src's object, so src's proof
                // transfers to it.
                let src_proven = self.instr_unfrozen_contains(src);
                self.restore_unfrozen(Some(dst));
                if src_proven {
                    self.prove_unfrozen(dst);
                }
            }
            TraceIr::ConcatStr(dst, arg, len) => {
                state.flush_gp(ir);
                state.write_back_range(ir, arg, len);
                state.discard(dst);
                let error = ir.new_error(state);
                ir.concat_str(state, arg, len);
                ir.handle_error(error);
                state.def_rax2acc(ir, dst);
                state.unset_side_effect_guard();
                self.check_bop_after_helper(state, ir);
            }
            TraceIr::ConcatRegexp(dst, arg, len) => {
                state.flush_gp(ir);
                state.write_back_range(ir, arg, len);
                state.discard(dst);
                let error = ir.new_error(state);
                ir.concat_regexp(state, arg, len);
                ir.handle_error(error);
                state.def_rax2acc(ir, dst);
                state.unset_side_effect_guard();
                self.check_bop_after_helper(state, ir);
            }
            TraceIr::ExpandArray {
                src,
                dst: (dst, len, rest_pos),
            } => {
                if state.virtual_at(src).is_some() {
                    self.consume_virtual_expand(state, ir, src, dst, len);
                    return Ok(CompileResult::Continue);
                }
                state.flush_gp(ir);
                // A frameless body may not call the helper, which can
                // dispatch `#to_ary` and raise: it copies an `Array` long
                // enough in place and deopts on anything else. A site that
                // keeps deopting is stamped and takes the helper from its
                // recompile on (`RecompileReason::ImpureHelper`).
                if rest_pos.is_none() && (1..=8).contains(&len) && self.wants_pure_helper(state) {
                    state.load(ir, src, GP::Rdx);
                    let deopt = match self.recv_miss_recompile_target() {
                        Some(target) => {
                            ir.new_recompile_deopt(state, RecompileReason::ImpureHelper, target)
                        }
                        None => ir.new_deopt(state),
                    };
                    for reg in dst.0..dst.0 + len {
                        state.def_S(SlotId(reg));
                    }
                    ir.expand_array_guarded(dst, len, deopt);
                    return Ok(CompileResult::Continue);
                }
                // `expand_array` may dispatch `#to_ary` and raise, so guard it.
                state.load(ir, src, GP::Rdx);
                let error = ir.new_error(state);
                for reg in dst.0..dst.0 + len {
                    state.def_S(SlotId(reg));
                }
                // `#to_ary` runs only off the Array fast path, so the
                // basic-op check (`check_bop_after_helper`) is on that
                // path alone.
                let bop = ir.bop_deopt_after(state, self.recv_miss_recompile_target());
                ir.expand_array(state, dst, len, rest_pos, bop);
                ir.handle_error(error);
            }
            TraceIr::UndefMethod { undef } => {
                state.flush_gp(ir);
                ir.undef_method(state, undef);
                state.unset_class_version_guard();
                state.unset_const_version_guard();
                state.unset_side_effect_guard();
            }
            TraceIr::AliasMethod { new, old } => {
                state.flush_gp(ir);
                state.write_back_slots(ir, &[new, old]);
                ir.alias_method(state, new, old);
                state.unset_class_version_guard();
                state.unset_const_version_guard();
                state.unset_side_effect_guard();
            }
            TraceIr::AliasGvar { new, old } => {
                state.flush_gp(ir);
                ir.alias_gvar(state, new, old);
                state.unset_side_effect_guard();
            }

            TraceIr::MethodDef { name, func_id } => {
                let using_fpr = state.get_using_fpr(ir);
                let error = ir.new_error(state);
                ir.push(AsmInst::MethodDef {
                    name,
                    func_id,
                    using_fpr,
                    error,
                });
                ir.check_bop(state);
                state.unset_class_version_guard();
                state.unset_const_version_guard();
                state.unset_side_effect_guard();
            }
            TraceIr::SingletonMethodDef { obj, name, func_id } => {
                state.write_back_slots(ir, &[obj]);
                let using_fpr = state.get_using_fpr(ir);
                let error = ir.new_error(state);
                ir.push(AsmInst::SingletonMethodDef {
                    obj,
                    name,
                    func_id,
                    using_fpr,
                    error,
                });
                // The definition gives the object a singleton class, so
                // its class is no longer whatever the state had proved (an
                // `Object.new` a few instructions up, say): a later call
                // on it must guard the class again rather than resolve
                // against the old one — which has no such method and would
                // compile the call as `method_missing`. `obj` is a
                // temporary copy of the object's slot, so every slot that
                // could hold it forgets its class — in every frame of the
                // tower, since the object may live in a caller's slot.
                state.forget_heap_object_classes_all_frames();
                ir.check_bop(state);
                state.unset_class_version_guard();
                state.unset_const_version_guard();
                state.unset_side_effect_guard();
            }
            TraceIr::ClassDef {
                dst,
                base,
                superclass,
                name,
                func_id,
            } => {
                state.class_def(ir, dst, base, superclass, name, func_id, false);
                state.unset_class_version_guard();
                state.unset_const_version_guard();
                state.unset_side_effect_guard();
            }
            TraceIr::ModuleDef {
                dst,
                base,
                name,
                func_id,
            } => {
                state.class_def(ir, dst, base, None, name, func_id, true);
                state.unset_class_version_guard();
                state.unset_const_version_guard();
                state.unset_side_effect_guard();
            }
            TraceIr::SingletonClassDef { dst, base, func_id } => {
                state.singleton_class_def(ir, dst, base, func_id);
                state.unset_class_version_guard();
                state.unset_const_version_guard();
                state.unset_side_effect_guard();
            }

            TraceIr::DefinedYield { dst } => {
                // `Kernel#block_given?` with another pair of answers, and
                // nothing a program can redefine.
                let given = self.store.defined_answer(DefinedAnswer::Yield);
                match self.resolve_block_given() {
                    Some(true) => state.def_C(dst, given),
                    Some(false) => state.def_C(dst, Value::nil()),
                    None => {
                        ir.block_given(GP::Rax, given, Value::nil());
                        state.def_rax2acc(ir, dst);
                    }
                }
                self.restore_unfrozen(Some(dst));
            }
            TraceIr::DefinedConst { dst, siteid } => {
                state.write_back(ir, dst, Keep::Nothing);
                let using_fpr = state.get_using_fpr(ir);
                ir.push(AsmInst::DefinedConst {
                    dst,
                    siteid,
                    using_fpr,
                });
            }
            TraceIr::DefinedMethod { dst, recv, name } => {
                state.write_back_slots(ir, &[recv]);
                state.write_back(ir, dst, Keep::Nothing);
                let using_fpr = state.get_using_fpr(ir);
                ir.push(AsmInst::DefinedMethod {
                    dst,
                    recv,
                    name,
                    using_fpr,
                    pc: state.pc(),
                });
            }
            TraceIr::DefinedSuper { dst } => {
                if let Some(answer) = self.fold_defined_super(state, ir) {
                    state.def_C(dst, answer);
                    self.restore_unfrozen(Some(dst));
                } else {
                    state.def_S(dst);
                    // It asks the frame.
                    ir.set_frameless_violation();
                    let using_fpr = state.get_using_fpr(ir);
                    ir.push(AsmInst::DefinedSuper { dst, using_fpr });
                }
            }
            TraceIr::DefinedGvar { dst, name } => {
                state.def_S(dst);
                let using_fpr = state.get_using_fpr(ir);
                ir.push(AsmInst::DefinedGvar {
                    dst,
                    name,
                    using_fpr,
                });
            }
            TraceIr::DefinedIvar { dst, name } => {
                state.write_back(ir, dst, Keep::Nothing);
                let using_fpr = state.get_using_fpr(ir);
                ir.push(AsmInst::DefinedIvar {
                    dst,
                    name,
                    using_fpr,
                });
            }
            TraceIr::DefinedCvar { dst, name } => {
                state.def_S(dst);
                let using_fpr = state.get_using_fpr(ir);
                ir.push(AsmInst::DefinedCvar {
                    dst,
                    name,
                    using_fpr,
                });
            }

            TraceIr::Ret(ret) => {
                assert!(state.no_capture_guard());
                // Join unification: in a specialized (inlined) frame, a
                // plain `Ret` is one incoming edge of the caller's
                // continuation merge. The value load and the `ret` are
                // emitted per edge behind `seg`, prefixed by the bridge
                // that reconciles this path's chain with the join of all
                // return paths — including the deferred literal write a
                // surrendered kept-`C` claim owes
                // (`build_return_segments`).
                let bbid = self.iseq().bb_info.get_bb_id(bc_pos);
                let seg = self.label();
                // An elided object still in the returned slot is one the
                // call site discards (`settle_virtuals` let it through,
                // `return_discarded`): the edge keeps it, and the segment
                // drops it (`doc/escape_analysis.md` §8).
                let virt = state.virtual_at(ret);
                let ivar_base = ir.self_ivar_base_live();
                let unfrozen =
                    self.instr_unfrozen_contains(SlotId::self_()) || ir.self_unfrozen_live();
                self.current_frame_mut().ret_unfrozen &= unfrozen;
                if self.record_return_edge(seg, state, ret, bbid, virt, ivar_base) {
                    ir.push(AsmInst::Br(seg));
                } else {
                    debug_assert!(virt.is_none());
                    state.load(ir, ret, GP::Rax);
                    ir.push(AsmInst::Ret);
                }
                let result = match virt {
                    Some(virt) => {
                        state.take_virtual(ret);
                        state.discard_dead_elements(virt, ret);
                        state.as_return_virtual(virt)
                    }
                    None => state.as_return(ret),
                };
                state.discard_temps();
                return Ok(CompileResult::Return(result));
            }
            TraceIr::MethodRet(ret) => {
                state.flush_gp(ir);
                assert!(state.no_capture_guard());
                // A non-local `return` inside its own frame's protected region
                // can be *spliced* (#1185): defer the unwind and jump into the
                // shared `ensure` body — ordinary compiled code of this frame —
                // whose `EnsureEnd` delivers it through the specialized
                // teardown. The region's `ensure` then runs compiled and
                // state-visible instead of interpreted mid-unwind.
                // What this state says about the value leaving: the spliced
                // `EnsureEnd` that delivers it carries the claim to the
                // target (taken before `emit_spliced_exit` homes the locals).
                let claim = state.as_return_or_any(ret);
                if let Some(plan) = self.try_splice_exit(bc_pos, SplicedExitKind::MethodReturn, claim)
                {
                    return self.emit_spliced_exit(
                        ir,
                        state,
                        plan,
                        SplicedExitKind::MethodReturn,
                        ret,
                        pc,
                    );
                }
                // The frame that called the method resumes here as it
                // does after a plain return: see `BlockBreak` below.
                if let Some(landing) = self.method_caller_pos() {
                    state.box_deferred_homes_before_exit(self, ir, landing);
                    self.record_exit_edge(landing, state);
                }
                // A non-local `return` written inside a protected region must
                // otherwise unwind through `handle_error`, which runs this
                // frame's `ensure` (and restores `$!` when leaving a rescue
                // clause) on the way out. The specialized teardown is a pure
                // machine-level frame pop and would skip both.
                // `check_exception_handler` covers only the *suspended* frames
                // of the chain, so the exiting instruction's own coverage is
                // checked here (#1179).
                let specialized = (!self.in_protected_region(bc_pos))
                    .then(|| self.method_caller_specialized_ids())
                    .flatten();
                if specialized.is_none() {
                    // Mirror `Raise`: when this frame's own `ensure` covers
                    // the exit, `handle_error` sends the VM into it straight
                    // from `entry_raise` — *before* any error side exit has
                    // run, i.e. before the chain-deopt walk has materialized
                    // anything — so this frame's locals must be slot-true
                    // now. (An `ensure` in an *intermediate* frame is safe
                    // without this: it only runs after that frame's own side
                    // exit wrote back and escalated.)
                    state.locals_to_S(ir);
                }
                state.load(ir, ret, GP::Rax);
                if let Some((spec_ids, extra)) = specialized {
                    ir.push(AsmInst::MethodRetSpecialized {
                        rbp_offset: DynVarOffset::Hint {
                            ids: spec_ids,
                            extra,
                        },
                    });
                } else {
                    ir.push(AsmInst::MethodRet(pc));
                }
                let result = state.as_return(ret);
                state.discard_temps();
                return Ok(CompileResult::MethodReturn(result));
            }
            TraceIr::BlockBreak(ret) => {
                state.flush_gp(ir);
                assert!(state.no_capture_guard());
                // Every exit below lands in the iter caller's call-site
                // continuation without passing a return segment's
                // surrender writes, so the deferred homes of the frames
                // it resumes are boxed into their slots first.
                let landing = self.iter_caller_pos();
                if let Some(landing) = landing {
                    state.box_deferred_homes_before_exit(self, ir, landing);
                }
                // Splice first — see `MethodRet` above (#1185).
                let claim = state.as_return_or_any(ret);
                if let Some(plan) = self.try_splice_exit(bc_pos, SplicedExitKind::Break, claim) {
                    return self.emit_spliced_exit(
                        ir,
                        state,
                        plan,
                        SplicedExitKind::Break,
                        ret,
                        pc,
                    );
                }
                // This path is an edge of the landing's merge
                // (`JitStackFrame::exit_chains`). A spliced exit is one
                // where its `EnsureEnd` delivers it.
                if let Some(landing) = landing {
                    self.record_exit_edge(landing, state);
                }
                // Otherwise: a `break` inside a protected region relies on
                // `handle_error` to run this frame's `ensure` during the
                // unwind; the specialized teardown would skip it — observed as
                // issue #1179's silently-lost `c += 0.5`. And on the generic
                // path this frame's locals must be slot-true before the raise,
                // for the same pre-escalation-`ensure` reason as in
                // `MethodRet`.
                let specialized = (!self.in_protected_region(bc_pos))
                    .then(|| self.iter_caller_specialized_ids())
                    .flatten();
                if specialized.is_none() {
                    state.locals_to_S(ir);
                }
                state.load(ir, ret, GP::Rax);
                if let Some((spec_ids, extra)) = specialized {
                    ir.push(AsmInst::BlockBreakSpecialized {
                        rbp_offset: DynVarOffset::Hint {
                            ids: spec_ids,
                            extra,
                        },
                    });
                } else {
                    ir.push(AsmInst::BlockBreak(pc));
                }
                let result = state.as_return(ret);
                state.discard_temps();
                return Ok(CompileResult::Break(result));
            }
            TraceIr::CheckExit(kind, val) => {
                // Issue #1801: raise the exit's LocalJumpError ahead of its
                // replayed `ensure` bodies. A target frame inside this unit
                // is on the stack whenever this code runs (the exit lowers
                // to the specialized teardown), so there is nothing to check.
                if !self.nonlocal_exit_target_in_unit(kind) {
                    state.flush_gp(ir);
                    state.write_back_slots(ir, &[val]);
                    ir.check_exit(state, kind, val);
                }
            }
            TraceIr::Raise(ret) => {
                state.flush_gp(ir);
                state.locals_to_S(ir);
                state.load(ir, ret, GP::Rax);
                ir.push(AsmInst::Raise);
                return Ok(CompileResult::Raise);
            }
            TraceIr::Retry => {
                // Reached only by a loop inside a rescue clause (a handler
                // block is not compiled otherwise): the interpreter runs
                // the `retry` itself, with its safepoint (`handle_error`).
                let exit = ir.new_deopt_with_pc(state, pc);
                ir.push(AsmInst::Deopt(exit));
                return Ok(CompileResult::Cease);
            }
            TraceIr::Redo => {
                // A side exit like any other, whose resume pc is the
                // `redo` target instead of this instruction: the frame is
                // written back in full (the temporaries too: a `for` keeps
                // its counter in one), the suspended callers of a
                // specialized callee are converted, and the interpreter
                // runs the rest of the iteration. The loop's compiled code
                // is entered again at its next back edge. The tables count
                // every local as live in an iseq with a `redo`
                // (`SlotAnalysis::all_live`), since they do not know this
                // edge.
                let dest = pc + (1 + pc.op1() as i32 as isize);
                let exit = ir.new_deopt_with_pc(state, dest);
                ir.push(AsmInst::Deopt(exit));
                return Ok(CompileResult::Cease);
            }

            TraceIr::EnsureEnd => {
                state.flush_gp(ir);
                state.locals_to_S(ir);
                // When exits spliced into this region (#1185), emit the
                // specialized-teardown dispatch arms for the recorded kinds,
                // and register the exit edges they create exactly as the plain
                // specialized exits would. The chains are the same ones
                // `try_splice_exit` verified; if they are unexpectedly gone,
                // the un-emitted arm is covered by the runtime dispatch's
                // re-raise fallback.
                let spliced = self.current_frame().spliced_ensures.get(&bc_pos).cloned();
                let (spliced_break, spliced_ret) = match spliced {
                    Some((brk, mret)) => {
                        // Each arm's teardown is measured from THIS frame to
                        // the position the splice recorded — the exit's
                        // home, or the next host — resolved where the exit
                        // was written (a stage-2 splice was requested by a
                        // nested frame, whose `break` home is nothing this
                        // frame could re-derive).
                        let brk = brk.map(|route| self.spliced_arm(route, state, ir));
                        let mret = mret.map(|route| self.spliced_arm(route, state, ir));
                        (brk, mret)
                    }
                    None => (None, None),
                };
                ir.push(AsmInst::EnsureEnd {
                    pc,
                    spliced_break: spliced_break.map(Box::new),
                    spliced_ret: spliced_ret.map(Box::new),
                });
            }
            TraceIr::Br(disp) => {
                state.flush_gp_keep_pin(ir);
                let dest_bb = self.iseq().get_bb(bc_pos + 1 + disp);
                return Ok(CompileResult::Branch(dest_bb));
            }
            TraceIr::CondBr(cond_, disp, opt_, brkind) => {
                // Every arm of the dispatch that produced the operand has
                // already branched on its own result (`end_arm`): only the
                // fall-through reaches here.
                let done = opt_ && self.take_condbr_done(bc_pos);
                // A condition that dies here and sits in a register (an
                // `if @flag` loads the ivar into one) is tested from the
                // register: the flush would store it only for the branch
                // to load it back.
                let cond_reg = if !done
                    && !self.cond_flags_pending()
                    && cond_ >= self.iseq().get_sp(bc_pos)
                    && !state.is_truthy(cond_)
                    && !state.is_falsy(cond_)
                {
                    state.take_dead_gp(cond_)
                } else {
                    None
                };
                state.flush_gp_keep_pin(ir);
                if !done {
                    let dest_bb = self.iseq().get_bb(bc_pos + 1 + disp);
                    let cold = self.cold_side(bc_pos);
                    if self.emit_cond_branch(
                        state,
                        ir,
                        cond_,
                        cond_reg,
                        bc_pos,
                        dest_bb,
                        brkind,
                        cold,
                    ) {
                        return Ok(CompileResult::Branch(dest_bb));
                    }
                }
            }
            TraceIr::NilBr(cond_, disp) => {
                state.flush_gp_keep_pin(ir);
                let dest_bb = self.iseq().get_bb(bc_pos + 1 + disp);
                if state.is_nil(cond_) {
                    return Ok(CompileResult::Branch(dest_bb));
                } else if state.is_not_nil(cond_) {
                } else {
                    let branch_dest = self.label();
                    state.load(ir, cond_, GP::Rax);
                    ir.push(AsmInst::NilBr(branch_dest));
                    // The branch is taken exactly when the value is `nil`,
                    // so the side state knows it and, for a `NilOr`, the
                    // fall-through recovers the non-nil half. State-only;
                    // only the condition slot itself is narrowed.
                    let mut side_state = state.clone();
                    side_state.set_S_with_guard(cond_, Guarded::Class(NIL_CLASS));
                    self.new_side_branch(
                        bc_pos,
                        dest_bb,
                        side_state,
                        branch_dest,
                        ir.edge_facts(),
                    );
                    if let LinkMode::S(Guarded::NilOr(g)) = state.mode(cond_) {
                        state.set_S_with_guard(cond_, g.into());
                    }
                }
            }
            TraceIr::CheckLocal(local, disp) => {
                state.flush_gp_keep_pin(ir);
                let dest_bb = self.iseq().get_bb(bc_pos + 1 + disp);
                match state.mode(local) {
                    LinkMode::S(_) | LinkMode::C(_) => {
                        return Ok(CompileResult::Branch(dest_bb));
                    }
                    LinkMode::MaybeNone => {
                        let branch_dest = self.label();
                        state.load(ir, local, GP::Rax);
                        ir.push(AsmInst::CheckLocal(branch_dest));
                        let mut side_bb = state.clone();
                        side_bb.set_S(local);
                        self.new_side_branch(
                            bc_pos,
                            dest_bb,
                            side_bb,
                            branch_dest,
                            ir.edge_facts(),
                        );
                        state.set_None(local);
                    }
                    LinkMode::None => {}
                    _ => unreachable!(),
                }
            }
            TraceIr::CheckKwRest(local) => {
                state.flush_gp(ir);
                // K1 kwrest deferral: in a specialized pure forwarding
                // trampoline (`def f(...) = g(...)`) entered through a
                // simple call site (see `forward_kw_deferral`), skip
                // materializing an empty `Hash` for the forwarding
                // `**kwrest`. A nil `**kwrest` forwards as "no keyword
                // arguments" on every consume path (the deferred fast
                // path treats it as a gate invariant; the generic /
                // fallback / VM / deopt-resume paths all skip a nil
                // hash-splat — see `set_callee_frame_arguments` /
                // `hash_splat_and_kw_rest`), so leaving it nil is
                // universally safe and avoids a per-call `empty_hash`.
                if self.forward_kw_deferral().is_none() {
                    ir.push(AsmInst::CheckKwRest(local));
                }
            }
            TraceIr::OptCase {
                cond,
                min,
                max,
                else_disp,
                fallback_disp,
                branch_table,
            } => {
                let else_dest = self.iseq().get_bb(bc_pos + 1 + else_disp);
                // The table answers as `Integer#===` would: without it, the
                // `when` values are compared one by one.
                if !self.basic_op_assumable(CachedClass::INTEGER, IdentId::_TEQ) {
                    state.flush_gp_keep_pin(ir);
                    return Ok(CompileResult::Branch(
                        self.iseq().get_bb(bc_pos + 1 + fallback_disp),
                    ));
                }
                self.record_bop_dep(CachedClass::INTEGER, IdentId::_TEQ);
                state.flush_gp(ir);
                state.load_fixnum(ir, cond, GP::Rdi);
                let mut branch_labels = vec![];
                for disp in branch_table {
                    let branch_dest = self.label();
                    branch_labels.push(branch_dest);
                    let dest_bb = self.iseq().get_bb(bc_pos + 1 + disp);
                    self.new_side_branch(bc_pos, dest_bb, state.clone(), branch_dest, EdgeFacts::default());
                }
                let else_label = self.label();
                self.new_side_branch(bc_pos, else_dest, state.clone(), else_label, EdgeFacts::default());
                ir.opt_case(max, min, else_label, branch_labels.into());
                return Ok(CompileResult::Cease);
            }
        }
        Ok(CompileResult::Continue)
    }

    fn call_unary_method(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        recv: SlotId,
        recv_class: CachedClass,
        name: impl Into<IdentId>,
        callid: CallSiteId,
    ) -> JitResult<CompileResult> {
        if let Some((func_id, visibility)) = self.jit_check_method(recv_class, name.into()) {
            assert_eq!(self.store[callid].recv, recv);
            assert_eq!(self.store[callid].pos_num, 0);
            self.compile_method_call(
                state,
                ir,
                recv_class,
                None,
                func_id,
                visibility,
                callid,
                RecvMissMode::Learn,
            )
        } else {
            Ok(CompileResult::Recompile(RecompileReason::MethodNotFound))
        }
    }

    fn call_binary_method(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        lhs: SlotId,
        rhs: SlotId,
        lhs_class: CachedClass,
        rhs_class: Option<CachedClass>,
        name: impl Into<IdentId>,
        bc_pos: BcIndex,
        recv_miss: RecvMissMode,
    ) -> JitResult<CompileResult> {
        let name = name.into();
        if let Some((fid, visibility)) = self.jit_check_method(lhs_class, name) {
            let callid = self.store.get_callsite_id(self.iseq_id(), bc_pos).unwrap();
            assert_eq!(self.store[callid].recv, lhs);
            assert_eq!(self.store[callid].args, rhs);
            assert_eq!(self.store[callid].pos_num, 1);
            self.compile_method_call(
                state, ir, lhs_class, rhs_class, fid, visibility, callid, recv_miss,
            )
        } else {
            Ok(CompileResult::Recompile(RecompileReason::MethodNotFound))
        }
    }

    fn call_ternary_method(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        recv: SlotId,
        idx: SlotId,
        src: SlotId,
        recv_class: CachedClass,
        idx_class: Option<CachedClass>,
        name: impl Into<IdentId>,
        bc_pos: BcIndex,
    ) -> JitResult<CompileResult> {
        if let Some((fid, visibility)) = self.jit_check_method(recv_class, name.into()) {
            let callid = self.store.get_callsite_id(self.iseq_id(), bc_pos).unwrap();
            assert_eq!(self.store[callid].recv, recv);
            assert_eq!(self.store[callid].args, idx);
            assert_eq!(self.store[callid].args + 1usize, src);
            assert_eq!(self.store[callid].pos_num, 2);
            self.compile_method_call(
                state,
                ir,
                recv_class,
                idx_class,
                fid,
                visibility,
                callid,
                RecvMissMode::Plain,
            )
        } else {
            Ok(CompileResult::Recompile(RecompileReason::MethodNotFound))
        }
    }

    /// The sink for a fused comparison at `bc_pos`: the optimizable
    /// `CondBr` bytecodegen always emits right after it, testing its `dst`.
    fn cond_sink_after(&self, bc_pos: BcIndex, dst: Option<SlotId>) -> Option<CondBrSink> {
        self.cond_sink_at(bc_pos + 1, dst)
    }

    /// The sink for the call at `bc_pos`, if any: an optimizable `CondBr`
    /// on the call's `dst`, separated from it only by the call's own
    /// cache word. Only the method-call `CondBr`s bytecodegen marks
    /// optimizable can appear there.
    fn cond_sink_after_call(&self, bc_pos: BcIndex, dst: Option<SlotId>) -> Option<CondBrSink> {
        // +1 is the call's InlineCache word; the branch sits at +2.
        self.cond_sink_at(bc_pos + 2, dst)
    }

    /// An optimizable `CondBr` at `pos` testing `dst`, as a sink.
    ///
    /// Never across a basic-block head: a word with another predecessor
    /// (the safe-navigation nil edge joining at the `CondBr`, say) must
    /// keep the plain value test — a branch emitted by the producer would
    /// serve one incoming path only.
    fn cond_sink_at(&self, pos: BcIndex, dst: Option<SlotId>) -> Option<CondBrSink> {
        let dst = dst?;
        if pos.to_usize() >= self.iseq().bytecode().len()
            || self.iseq().bb_info.is_bb_head(pos).is_some()
        {
            return None;
        }
        match TraceIr::from_pc(self.iseq().get_pc(pos), self.store) {
            TraceIr::CondBr(cond, disp, true, brkind) if cond == dst => Some(CondBrSink {
                cond,
                pos,
                brkind,
                dest_bb: self.iseq().get_bb(pos + 1 + disp),
                depth: self.stack_frame_len(),
            }),
            _ => None,
        }
    }

    /// Lower the instruction producing a sink's operand with the sink
    /// installed (see [`CondBrSink`]), and restore the enclosing one after.
    /// A producer that ended the block (deopt, recompile, error) leaves the
    /// branch unreachable; whatever it left for the branch is dropped.
    fn with_cond_sink(
        &mut self,
        sink: Option<CondBrSink>,
        f: impl FnOnce(&mut Self) -> JitResult<CompileResult>,
    ) -> JitResult<CompileResult> {
        let saved = self.swap_cond_sink(sink);
        let res = f(self);
        self.swap_cond_sink(saved);
        if !matches!(res, Ok(CompileResult::Continue)) {
            self.discard_cond_results();
        }
        res
    }

    ///
    /// Branch to `dest_bb` on the truth value of `cond` — the `CondBr` at
    /// `pos`, or one dispatch arm's copy of it (`end_arm`).
    ///
    /// Reads, in order: the condition flags the producing instruction left
    /// for `cond` (`take_cond_flags`; no boolean was ever materialized), the
    /// truth value the abstract state knows, and finally the Ruby
    /// truthiness of the Value. Returns `true` when the branch is
    /// statically taken — nothing was emitted, and the caller transfers
    /// control; `false` when execution may fall through.
    ///
    /// *cold* is what to do with the branch's rare side (`cold_side`). A
    /// pruned side leaves for the interpreter (`AsmInst::ColdBranch`)
    /// instead of being compiled; a pruned fall-through makes the branch
    /// taken for the code after it, so `state` becomes the taken side's
    /// and the result is `true`.
    ///
    #[allow(clippy::too_many_arguments)]
    pub(super) fn emit_cond_branch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        cond: SlotId,
        // The register *cond* is still in, when the caller took it out of
        // the register file (a dying condition); loaded otherwise.
        cond_reg: Option<GP>,
        pos: BcIndex,
        dest_bb: BasicBlockId,
        brkind: BrKind,
        cold: Option<ColdSide>,
    ) -> bool {
        // The taken edge leaves from the `CondBr`, whose stack top a
        // dispatch arm (still inside the producer) has not reached yet.
        let sp = self.iseq().get_sp(pos);
        if let Some((flags, narrow, int_cmp)) = self.take_cond_flags(cond) {
            let mut side_state = state.clone();
            // The producer said what each side of the branch proves about
            // a slot (the receiver of a class predicate): the taken side
            // gets the predicate's truth value the branch kind selects.
            if let Some(narrow) = narrow {
                let (taken, fallthrough) = match brkind {
                    BrKind::BrIf => (narrow.when_true, narrow.when_false),
                    BrKind::BrIfNot => (narrow.when_false, narrow.when_true),
                };
                side_state.narrow_S_guarded(narrow.slot, taken);
                state.narrow_S_guarded(narrow.slot, fallthrough);
            }
            // A fixnum compare: each side knows which way it came out.
            if let Some(ops) = int_cmp {
                let taken = brkind == BrKind::BrIf;
                side_state.narrow_int_cmp(&ops, taken);
                state.narrow_int_cmp(&ops, !taken);
            }
            side_state.set_next_sp(sp);
            if let Some(cold) = cold {
                let cond = ColdCond::Flags(flags, brkind);
                return self.cold_branch_split(state, side_state, ir, cond, pos, dest_bb, cold);
            }
            let dest = self.label();
            ir.push(AsmInst::BrFlags {
                flags,
                brkind,
                dest,
            });
            self.new_side_branch(pos, dest_bb, side_state, dest, ir.edge_facts());
            return false;
        }
        if state.is_truthy(cond) {
            return brkind == BrKind::BrIf;
        }
        if state.is_falsy(cond) {
            return brkind == BrKind::BrIfNot;
        }
        let reg = match cond_reg {
            Some(reg) => reg,
            None => {
                state.load(ir, cond, GP::Rax);
                GP::Rax
            }
        };
        // A condition known to be `true` or `false` (a Boolean ivar,
        // `crate::ivar_ty`) is a compare with `false`: the general test
        // has to fold `nil` in first.
        if state.class(cond) == Some(BOOL_CLASS) {
            ir.cmp_imm_flags(reg, FALSE_VALUE as i32);
            let flags = CondFlags::Int(CmpKind::Ne);
            let mut side_state = state.clone();
            side_state.set_next_sp(sp);
            if let Some(cold) = cold {
                let cond = ColdCond::Flags(flags, brkind);
                return self.cold_branch_split(state, side_state, ir, cond, pos, dest_bb, cold);
            }
            let dest = self.label();
            ir.push(AsmInst::BrFlags {
                flags,
                brkind,
                dest,
            });
            self.new_side_branch(pos, dest_bb, side_state, dest, ir.edge_facts());
            return false;
        }
        if reg != GP::Rax {
            ir.reg_move(reg, GP::Rax);
        }
        // A `NilOr` condition splits on the branch: `NonNil` never holds a
        // falsy type, so the truthy side is exactly the non-nil half and the
        // falsy side is exactly `nil`. State-only — no extra machine code,
        // and only the condition slot itself is narrowed.
        let mut side_state = state.clone();
        if let LinkMode::S(Guarded::NilOr(g)) = state.mode(cond) {
            let (taken, fallthrough) = match brkind {
                BrKind::BrIf => (g.into(), Guarded::Class(NIL_CLASS)),
                BrKind::BrIfNot => (Guarded::Class(NIL_CLASS), g.into()),
            };
            side_state.set_S_with_guard(cond, taken);
            state.set_S_with_guard(cond, fallthrough);
        }
        side_state.set_next_sp(sp);
        if let Some(cold) = cold {
            let cond = ColdCond::Truthy(brkind);
            return self.cold_branch_split(state, side_state, ir, cond, pos, dest_bb, cold);
        }
        self.gen_cond_br(side_state, ir, pos, dest_bb, brkind);
        false
    }

    ///
    /// What to do with the less frequent side of the branch at *pos*, if
    /// anything (`ColdSide`):
    ///
    /// - In a frameless body compiled with cold sides pruned
    ///   (`prune_cold_branches`), a side the interpreter saw run at most
    ///   once in 2^`COLD_BRANCH_SHIFT` executions
    ///   (`Bytecode::cold_branch_side`) is pruned: it leaves for the
    ///   interpreter.
    /// - In a framed callee that failed to be frameless only because of a
    ///   rare side (`AsmInfo::watch_branches`), a side that runs rarely but not that
    ///   rarely is watched: the compiled code keeps counting both sides,
    ///   and recompiles the unit once the side has turned cold, so that
    ///   the callee is tried frameless again. Without it the counts stop
    ///   where the interpreter left them: optcarrot's `PPU#wait_one_clock`
    ///   reaches `Fiber.yield` once in 17 calls while the game boots and
    ///   once in 12,000 after, and the unit that left it framed at boot
    ///   would keep it framed for good.
    ///
    pub(super) fn cold_side(&self, pos: BcIndex) -> Option<ColdSide> {
        let pc = self.iseq().get_pc(pos);
        if self.in_frameless_frame() {
            if !self.frameless.prune_cold_branches {
                return None;
            }
            return pc.cold_branch_side().map(ColdSide::Prune);
        }
        if !self.current_frame().watch_branches {
            return None;
        }
        pc.watch_branch_side().map(ColdSide::Watch)
    }

    ///
    /// The cold side of the branch at *pos* leaves for the interpreter, or
    /// is watched (`cold_side`); the compile goes on with the warm one.
    /// *state* is the fall-through's state, *side_state* the taken side's.
    /// Returns `true` when the code after this continues on the taken
    /// side (a pruned fall-through): `state` is then the taken side's,
    /// and the caller transfers control.
    ///
    #[allow(clippy::too_many_arguments)]
    fn cold_branch_split(
        &mut self,
        state: &mut AbstractState,
        side_state: AbstractState,
        ir: &mut AsmIr,
        cond: ColdCond,
        pos: BcIndex,
        dest_bb: BasicBlockId,
        cold: ColdSide,
    ) -> bool {
        match cold {
            ColdSide::Prune(true) => {
                let pc = self.iseq().get_bb_pc(dest_bb);
                self.cold_branch(ir, &side_state, pc, cond, pos, true);
                false
            }
            ColdSide::Prune(false) => {
                let pc = self.iseq().get_pc(pos + 1);
                self.cold_branch(ir, state, pc, cond.invert(), pos, false);
                *state = side_state;
                true
            }
            ColdSide::Watch(true) => {
                let side = self.label();
                let pc = self.iseq().get_bb_pc(dest_bb);
                let recompile = self.cold_branch_recompile(ir, &side_state, pc);
                let warm_pc = self.iseq().get_pc(pos + 1);
                let warm_recompile = self.cold_branch_recompile(ir, state, warm_pc);
                ir.push(AsmInst::ColdBranch {
                    cond,
                    branch: self.iseq().get_pc(pos),
                    cold_taken: true,
                    exit: ColdExit::Watch {
                        recompile,
                        resume: side,
                        warm_recompile,
                    },
                });
                self.new_side_branch(pos, dest_bb, side_state, side, ir.edge_facts());
                false
            }
            ColdSide::Watch(false) => {
                // The rare fall-through is reached from the stub, which
                // comes back after the warm side's branch.
                let side = self.label();
                let back = self.label();
                let pc = self.iseq().get_pc(pos + 1);
                let recompile = self.cold_branch_recompile(ir, state, pc);
                let warm_pc = self.iseq().get_bb_pc(dest_bb);
                let warm_recompile = self.cold_branch_recompile(ir, &side_state, warm_pc);
                ir.push(AsmInst::ColdBranch {
                    cond: cond.invert(),
                    branch: self.iseq().get_pc(pos),
                    cold_taken: false,
                    exit: ColdExit::Watch {
                        recompile,
                        resume: back,
                        warm_recompile,
                    },
                });
                ir.push(AsmInst::Br(side));
                self.new_side_branch(pos, dest_bb, side_state, side, ir.edge_facts());
                ir.push(AsmInst::Label(back));
                false
            }
        }
    }

    ///
    /// Leave for the interpreter at *pc*, with *cold_state*, when *cond*
    /// holds: the pruned cold side of the branch at *pos*
    /// (`AsmInst::ColdBranch`). The exit recompiles the unit once the
    /// counts stop calling the side cold (`RecompileReason::ColdBranch`),
    /// and the recompile then compiles it.
    ///
    fn cold_branch(
        &mut self,
        ir: &mut AsmIr,
        cold_state: &AbstractState,
        pc: BytecodePtr,
        cond: ColdCond,
        pos: BcIndex,
        cold_taken: bool,
    ) {
        let deopt = ir.new_deopt_with_pc(cold_state, pc);
        let recompile = self.cold_branch_recompile(ir, cold_state, pc);
        ir.push(AsmInst::ColdBranch {
            cond,
            branch: self.iseq().get_pc(pos),
            cold_taken,
            exit: ColdExit::Prune { deopt, recompile },
        });
    }

    ///
    /// The exit of a cold branch side that recompiles the unit
    /// (`RecompileReason::ColdBranch`), resuming the interpreter at *pc*.
    ///
    fn cold_branch_recompile(
        &self,
        ir: &mut AsmIr,
        state: &AbstractState,
        pc: BytecodePtr,
    ) -> AsmDeopt {
        match self.recv_miss_recompile_target() {
            Some(target) => {
                ir.new_recompile_deopt_with_pc(state, pc, RecompileReason::ColdBranch, target)
            }
            None => ir.new_deopt_with_pc(state, pc),
        }
    }

    /// `side_state` is the abstract state of the branch-taken side — the
    /// caller builds it (usually a clone of the fall-through state, possibly
    /// narrowed differently, e.g. the `NilOr` split).
    fn gen_cond_br(
        &mut self,
        side_state: AbstractState,
        ir: &mut AsmIr,
        src_idx: BcIndex,
        dest: BasicBlockId,
        brkind: BrKind,
    ) {
        let branch_dest = self.label();
        ir.push(AsmInst::CondBr(brkind, branch_dest));
        self.new_side_branch(
            src_idx,
            dest,
            side_state,
            branch_dest,
            ir.edge_facts(),
        );
    }

    fn recompile_and_deopt(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        reason: RecompileReason,
    ) {
        // Temporary P0 instrumentation: this exit ENDS the block — the body
        // stops at this instruction and, once the counter drains, every
        // execution deopts here forever. The runtime cause column cannot name
        // it (`dec_counter` zeroes rdi, so it logs as `UNDEFINED`), so report
        // it at compile time instead.
        let deopt = ir.new_deopt(state);
        match self.jit_type() {
            JitType::Specialized { idx, .. } => ir.push(AsmInst::RecompileDeoptSpecialized {
                idx: *idx,
                deopt,
                reason,
            }),
            _ => {
                // aarch64 surfaces a recompile-time panic as a Ruby FatalError,
                // so it needs an error side-exit (write-back + raise) to branch
                // into when `jit_recompile_method` returns None. x86 recompiles
                // in place and never returns an error here.
                #[cfg(target_arch = "aarch64")]
                let error = Some(ir.new_error(state));
                #[cfg(target_arch = "x86_64")]
                let error = None;
                ir.push(AsmInst::RecompileDeopt {
                    position: self.position(),
                    deopt,
                    error,
                    reason,
                })
            }
        }
    }
}

impl<'a> JitContext<'a> {
    ///
    /// A `yield` to a block this unit does not hold: hand the block's home
    /// chain over in its slots (see the `Yield` arm of `compile_instruction`),
    /// with the home chains of the blocks it reaches in turn
    /// (`drop_claims_for_outgoing_block`), and call it through the run-time
    /// resolution.
    ///
    pub(super) fn generic_yield(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
    ) {
        self.drop_claims_for_outgoing_block(state, ir);
        self.set_generic_yield();
        state.compile_yield(ir, &self.store, callid);
    }

    ///
    /// Check whether a method or `super` of class *class_id* exists in compile time.
    ///
    fn jit_check_call(
        &mut self,
        recv_class: CachedClass,
        name: Option<IdentId>,
    ) -> Option<(FuncId, Visibility)> {
        if let Some(name) = name {
            // for method call
            self.jit_check_method(recv_class, name)
        } else {
            // for super: `super` bypasses visibility, so report it as Public.
            Some((self.jit_check_super(recv_class)?, Visibility::Public))
        }
    }

    ///
    /// Resolve method *name* of class *class_id* at compile time to its target
    /// `FuncId` **and** visibility in a single method-table probe, so callers
    /// need not look the entry up twice (once for the target, once for the
    /// visibility gate in `compile_method_call`).
    ///
    ///
    /// Resolve `class_id#name` for one of the basic-op fast paths.
    ///
    /// Inside monoruby's own Ruby-written core (`builtins/*.rb`) the answer
    /// is the definition the basic-op table armed at bootstrap, not the live
    /// one. Those bodies stand in for CRuby's C implementations, where
    /// `Array#each`'s own `i += 1` is `rb_int_plus` and a later
    /// `def Integer#+` cannot reach it; resolving live sent the compiled
    /// body into the redefinition and ended the loop after one iteration
    /// (issue #1135). `basic_op_assumable` then licenses the inline for the
    /// same frames, and `Executor::dispatch_redefined_op` is the runtime
    /// twin for the VM.
    ///
    /// Basic ops are public by definition, so the snapshot carries no
    /// visibility of its own.
    ///
    fn resolve_basic_op(&self, class_id: CachedClass, name: IdentId) -> Option<(FuncId, Visibility)> {
        if self.in_internal_builtin()
            && let Some(fid) = self.store.basic_op_armed_func(class_id.id(), name)
        {
            return Some((self.ready(fid)?, Visibility::Public));
        }
        self.jit_check_method(class_id, name)
    }

    ///
    /// What `class#==` is to C code that calls it with `rb_funcall` —
    /// `rb_obj_not_equal`, the default `!=` — which no refinement reaches,
    /// whatever the compiling scope activated (#1967). In monoruby's
    /// Ruby-written core it is the `==` the interpreter started with, as
    /// for every other operator there
    /// ([`resolve_basic_op`](Self::resolve_basic_op)).
    ///
    /// A generator that emits code on the strength of this records the
    /// resolution with [`assume_funcall_eq`](Self::assume_funcall_eq).
    ///
    pub(crate) fn funcall_eq(&self, class: CachedClass) -> Option<FuncId> {
        let name = IdentId::_EQ;
        if self.in_internal_builtin()
            && let Some(fid) = self.store.basic_op_armed_func(class.id(), name)
        {
            return self.ready(fid);
        }
        let func_id = self
            .store
            .lookup_method(class.id(), name, RefinementSetId::EMPTY, self.class_version())?
            .func_id()?;
        self.ready(func_id)
    }

    ///
    /// Record what [`funcall_eq`](Self::funcall_eq) answered, for the
    /// class-version salvage to re-ask. Not in the Ruby-written core:
    /// its answer there is no resolution of the live method table, so
    /// there is nothing of it to assume.
    ///
    pub(crate) fn assume_funcall_eq(&self, class: CachedClass, func_id: FuncId) {
        if !self.in_internal_builtin() {
            self.assume_funcall_resolution(class, IdentId::_EQ, Some(func_id));
        }
    }

    ///
    /// After a frameless runtime helper that may run Ruby code (a `#hash`,
    /// `#to_s`, `#to_a`, `#to_ary`, `#<=>`, `#===`, a user-defined
    /// operator, ...) and whose result the state has already defined:
    /// deopt to the next instruction if a basic operator was redefined
    /// meanwhile (#2198). The eviction converts the suspended compiled
    /// frames through the return addresses their callees hold, and the
    /// frame that called the helper has no such callee (the helper pushes
    /// no frame), so it has to look for itself.
    ///
    pub(super) fn check_bop_after_helper(&self, state: &AbstractState, ir: &mut AsmIr) {
        ir.check_bop_after(state, self.recv_miss_recompile_target());
    }

    ///
    /// Whether `Symbol#to_proc` is the builtin, so that a `&:sym` block
    /// argument passes the bare Symbol. When it is, the answer is an
    /// assumption of the unit: recorded in `inline_method_cache` (the
    /// salvage asks it again) and kept by the class-version guard, which
    /// any redefinition moves.
    ///
    fn assume_builtin_symbol_to_proc(&mut self, state: &mut AbstractState, ir: &mut AsmIr) -> bool {
        let func_id = self
            .store
            .lookup_method(
                SYMBOL_CLASS,
                IdentId::TO_PROC,
                RefinementSetId::EMPTY,
                self.class_version(),
            )
            .and_then(|entry| entry.func_id());
        if func_id.is_none() || func_id != self.store.symbol_to_proc_fid() {
            return false;
        }
        self.deps.inline_method_cache.push(InlineCacheEntry {
            recv_class: CachedClass::from_class(SYMBOL_CLASS),
            name: Some(IdentId::TO_PROC),
            refinements: RefinementSetId::EMPTY,
            func_id,
            super_of: None,
            visibility: None,
            caller: None,
        });
        self.guard_class_version(state, ir, true);
        true
    }

    ///
    /// *func_id* as a call target this compilation may look into — `None`
    /// for a method whose body is not compiled yet (`LazyBody`).
    ///
    /// Such a method is a header: no bytecode to inline, no hint, a pc
    /// and an entry that are the shared stub's. Nothing of the front end
    /// has to know: every resolution of a callee comes through here, the
    /// lazy one is reported as unresolved and noted, and
    /// `Codegen::compile` throws the compilation away, has the noted
    /// bodies compiled and compiles again. (A call site's own cache never
    /// names one: `runtime::find_method`.)
    ///
    pub(crate) fn ready(&self, func_id: FuncId) -> Option<FuncId> {
        if self.store.is_lazy(func_id) {
            self.lazy_callees.borrow_mut().push(func_id);
            return None;
        }
        Some(func_id)
    }

    fn jit_check_method(
        &self,
        class_id: CachedClass,
        name: IdentId,
    ) -> Option<(FuncId, Visibility)> {
        let refinements = self.refinements();
        let class_version = self.class_version();
        let entry = if refinements.is_empty() {
            self.store
                .lookup_method(class_id.id(), name, RefinementSetId::EMPTY, class_version)?
        } else {
            // The compiling body activated refinements, so resolution is
            // a function of its set too. Recorded with the result in
            // `inline_method_cache`, so the class-version repair asks the
            // same question later (`doc/refinements.md` §6.6). The
            // version is passed explicitly: the BOOL fallback inside is
            // version-stamped and must not touch the CODEGEN RefCell,
            // which this compilation already holds.
            self.store.lookup_method(
                class_id.id(),
                name,
                refinements,
                class_version,
            )?
        };
        let func_id = self.store.site_target(name, refinements, entry.func_id()?);
        // As the frame being compiled sees it: a protected method its
        // `self` may not call is private to it.
        let visibility = self.store.visibility_from(&entry, self.self_class());
        Some((self.ready(func_id)?, visibility))
    }

    ///
    /// Whether CRuby method visibility forbids compiling this call site inline,
    /// so it must instead deopt to the VM. Applied at the single dispatch choke
    /// point (`compile_method_call`), it covers both operator dispatch (`#[]`,
    /// `#[]=`, arithmetic / comparison / unary operators) and ordinary method
    /// calls whose receiver class is resolved at compile time.
    ///
    /// A `Private` method reached without a func-call receiver (`recv` is not
    /// the literal `self` slot and the site is not a visibility-bypassing send)
    /// is never a valid call, so such a site is handed to the VM, which raises
    /// `NoMethodError`. `Public` methods, func-call sites, and `super` (which
    /// `jit_check_call` resolves as `Public`) are always inlinable.
    ///
    /// A `Protected` method is one the frame being compiled may call: the
    /// resolution (`jit_check_method`) answers `Private` for a protected
    /// method whose class the frame's `self` is not a kind of
    /// (`Store::visibility_from`, CRuby's `vm_call_method`). The frame is
    /// compiled for one class of `self`, so that is a compile-time answer;
    /// when it is "no" the site is the VM's, which raises `NoMethodError`
    /// (or accepts a `self` whose singleton class includes the class).
    /// This is not left to "a hot site was already validated by the VM":
    /// a method re-scoped with `protected :name` after the site warmed up
    /// resolves to the same `FuncId` with the new visibility (#2183).
    ///
    /// *visibility* is the target method's visibility resolved alongside
    /// the target (see `jit_check_method`), so this gate performs no lookup.
    ///
    fn jit_visibility_blocks(&self, callid: CallSiteId, visibility: Visibility) -> bool {
        // A func-call receiver (literal `self` / visibility-bypassing send)
        // may call private and protected methods.
        visibility == Visibility::Private && !self.store[callid].is_func_call()
    }

    ///
    /// The `InlineCacheEntry::super_of` of a call site named *name*: for a
    /// `super` site (`None`), the method body `jit_check_super` resolves
    /// against.
    ///
    pub(super) fn super_of(&self, name: Option<IdentId>) -> Option<FuncId> {
        match name {
            Some(_) => None,
            None => Some(self.store[self.iseq().mother().0].func_id()),
        }
    }

    ///
    /// The `InlineCacheEntry::visibility` of a call site named *name* that
    /// was compiled as a call of a method with *visibility*: none for a
    /// `super` site (`None`). A `super` reaches its method whatever the
    /// visibility (`jit_check_call` answers `Public` for every one), and
    /// the salvage, which asks `Store::check_super` again, is told none to
    /// compare with: a visibility recorded here failed every salvage of
    /// the unit, so each `def` of the method's name compiled it again
    /// (#3374).
    ///
    pub(super) fn site_visibility(
        name: Option<IdentId>,
        visibility: Visibility,
    ) -> Option<Visibility> {
        name.map(|_| visibility)
    }

    ///
    /// The answer of `defined?(super)` in the body being compiled, when it
    /// is the same for every frame that runs this code: the "super" String
    /// or nil. Guards the class version and records what was assumed, as a
    /// `super` that is called does. As in `runtime::defined_super`, a
    /// method that only a refinement defines does not count.
    ///
    fn fold_defined_super(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
    ) -> Option<Value> {
        let self_class = state.class(SlotId::self_())?;
        if self.super_is_ambiguous(Some(self_class)) {
            return None;
        }
        let mother_fid = self.store[self.iseq().mother().0].func_id();
        let mother = &self.store[mother_fid];
        if !mother.is_method() {
            return None;
        }
        let func_id = self.store.check_super(
            self_class,
            mother_fid,
            mother.name()?,
            RefinementSetId::EMPTY,
        );
        self.deps.inline_method_cache.push(InlineCacheEntry {
            recv_class: CachedClass::from_class(self_class),
            name: None,
            refinements: RefinementSetId::EMPTY,
            func_id,
            super_of: Some(mother_fid),
            visibility: None,
            caller: None,
        });
        self.guard_class_version(state, ir, true);
        Some(match func_id {
            Some(_) => self.store.defined_answer(DefinedAnswer::Super),
            None => Value::nil(),
        })
    }

    ///
    /// Check whether `super` of class *class_id* exists in compile time.
    ///
    fn jit_check_super(&mut self, recv_class: CachedClass) -> Option<FuncId> {
        // for super
        let mother = self.iseq().mother().0;
        let mother_fid = self.store[mother].func_id();
        // The body of a script or of a class is no method, whatever its name
        // is (`runtime::check_super_site`).
        if !self.store[mother_fid].is_method() {
            return None;
        }
        let func_name = self.store[mother_fid].name()?;
        let func_id = self.store.check_super(
            recv_class.id(),
            mother_fid,
            func_name,
            self.refinements(),
        )?;
        self.ready(func_id)
    }
}


impl AbstractState {
    fn binary_class(
        &self,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
    ) -> (Option<CachedClass>, Option<CachedClass>) {
        // A lattice-proven class beats the IC's record; using it as a
        // dispatch/guard key is the explicit C→B crossing.
        let lhs_class = if let Some(class) = self.class(lhs) {
            Some(CachedClass::from_class(class))
        } else {
            ic.map(|(class, _)| class)
        };
        let rhs_class = if let Some(class) = self.class(rhs) {
            Some(CachedClass::from_class(class))
        } else {
            ic.map(|(_, class)| class)
        };
        (lhs_class, rhs_class)
    }

}
