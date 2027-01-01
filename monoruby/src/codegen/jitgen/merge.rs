use super::*;
use crate::codegen::jitgen::context::SpecializedId;
use state::{Guarded, SfGuarded};

impl<'a> JitContext<'a> {
    ///
    /// Generate bridge AsmIr for backedge branches.
    ///
    pub(super) fn backedge_branches(&mut self) {
        let branch_map = self.detach_branch_map();
        for (bbid, entries) in branch_map.into_iter() {
            let target = self.remove_backedge(bbid).unwrap();
            let pc = self.iseq().get_bb_pc(bbid);
            #[cfg(feature = "jit-debug")]
            eprintln!("  backedge_bridge to:{bbid:?} target:{target:?}");
            for BranchEntry {
                src_bb,
                mut state,
                mode,
                ..
            } in entries
            {
                #[cfg(feature = "jit-debug")]
                eprintln!("    {mode:?} src:{src_bb:?}");

                // No elided object crosses a block boundary
                // (`settle_entries`): a stray one is built here.
                let mut ir = AsmIr::new(self);
                let src_pin = state.gp_regfile.pins();
                self.materialize_all(&mut state, &mut ir);
                state.gen_bridge_all(&mut ir, &target, pc, &self.chain_surrender_table());
                AbstractFrame::bridge_pin(src_pin, &mut ir, target.last().unwrap());
                match mode {
                    BranchMode::Side { dest } => {
                        self.add_outline_bridge(ir, dest, bbid);
                    }
                    BranchMode::Branch => {
                        self.add_inline_bridge(src_bb, ir, Some(bbid));
                    }
                    BranchMode::Continue => unreachable!(),
                }
            }
            #[cfg(feature = "jit-debug")]
            eprintln!("  backedge_bridge end");
        }
    }

    ///
    /// Merge incoming contexts for *bbid*.
    ///
    /// ```text
    ///                    
    ///      entries       
    ///                    
    ///     \   |   /              
    ///      \  |  /  /======== backedge             
    ///       v v v  /              
    ///  +------------+      
    ///  |   target   |      
    ///  +------------+      
    ///         |
    ///         v
    ///  +------------+
    ///  |    bbid    |
    ///  +------------+
    /// ```
    pub(super) fn incoming_context(
        &mut self,
        bbid: BasicBlockId,
        no_calc_backedge: bool,
    ) -> JitResult<Option<(AbstractState, EdgeFacts)>> {
        let mut entries = if let Some(entries) = self.remove_branch(bbid) {
            entries
        } else {
            return Ok(None);
        };
        let iseq = self.iseq();
        let pc = iseq.get_bb_pc(bbid);
        let loop_head = iseq.bb_info.is_loop_begin(bbid);
        // No elided object crosses a block boundary but into a method's
        // first block (`settle_entries`).
        let pre_bridges = self.settle_entries(bbid, &mut entries);

        let res = if let Some((loop_start, loop_end)) = loop_head {
            #[cfg(feature = "jit-debug")]
            eprintln!("\n===gen_merge loop: {bbid:?}");

            // §9d-2d: loop-carried GP retention. The loop-entry merge keeps an
            // agreed `G` binding (the fixpoint no longer demotes it at the
            // back-edge, and `use_float` tolerates a `G` loop-carried slot), so a
            // value the loop carries stays in its pool register across the
            // back-edge instead of round-tripping its stack home each iteration.
            let incoming = AbstractState::join_entries(&entries);
            // Collect the unset checks the analysis of this loop emits
            // (`JitContext::unset_checks`); an enclosing loop sees them too.
            let outer_checks = std::mem::take(&mut self.unset_checks);
            // And the `yield`s it ran frameless
            // (`JitContext::frameless_yields`), which are this loop's
            // alone: none when the loop is not analysed here, inside the
            // walk of an enclosing one.
            let outer_yields = std::mem::take(&mut self.frameless_yields);
            let analysed = if !no_calc_backedge {
                self.analyse_loop_head(&incoming, &entries, bbid, loop_start, loop_end)
            } else {
                Ok(())
            };
            let loop_checks = std::mem::replace(&mut self.unset_checks, outer_checks);
            let loop_yields = std::mem::replace(&mut self.frameless_yields, outer_yields);
            analysed?;
            for &c in &loop_checks {
                if !self.unset_checks.contains(&c) {
                    self.unset_checks.push(c);
                }
            }
            let target_incoming = incoming.clone();

            // Everything the loop-entry merge does spans the chain — the
            // fixpoint's back edge is a whole `AbstractState`, `join` and
            // `equiv` walk every frame, and `gen_bridge_all` bridges every
            // frame. The float calls below are the exception, and they
            // stay innermost-only.
            //
            // `loop_used_as_float` feeding `use_float` (all
            // `liveness_analysis` does), and `keep_backedge_floats`, are
            // innermost only until an fpr can be allocated across frames.
            // `FprAllocator` is per
            // `SlotState` and its ids are positional (`FPReg(id)` is
            // `xmm{id+2}` below `PHYS_FPR_POOL`), so two frames each
            // promoting a slot would both take `FPReg(0)` and both write
            // `xmm2`. Promoting an outer frame's slot needs one id space
            // for the whole chain; that is the piece still missing, and it
            // is the same one that keeps `bridge_at` asserting no outer
            // `F`/`Sf`.
            let mut target = incoming;
            let mut hoist_version_guard = false;
            let mut hoisted_guards = vec![];
            // The slots the head adopts as `F` on the strength of being
            // dead there, which some entry cannot bridge to a float.
            let mut dead_floats: Vec<SlotId> = vec![];
            if let Some((liveness, backedge)) = self.loop_info(bbid) {
                let backedge_for_floats = backedge.as_ref().map(|b| b.slot_state().clone());
                if let Some(backedge) = backedge {
                    target.join(backedge);
                    // Loop-entry hoisting of the class-version guard. The
                    // fixpoint analysed the body from a head without the
                    // guard, so a back edge that still has it checked the
                    // version after the body's last call: it arrives with
                    // the guard whatever the head had. Checking it once on
                    // each forward entry then lets the head keep it, and
                    // the body's typed ivar loads (`crate::ivar_ty`) need no
                    // guard per iteration. Only inline entries are bridged
                    // this way (the guard is emitted on the inline page).
                    if backedge.class_version_guard()
                        && !target.class_version_guard()
                        && entries
                            .iter()
                            .all(|e| !matches!(e.mode, BranchMode::Side { .. }))
                    {
                        target.set_loop_head_version_guard(backedge.ivar_ty_guard());
                        hoist_version_guard = true;
                    }
                }

                target.liveness_analysis(liveness);

                // Loop-invariant guard hoisting: a slot the forward entries
                // bring in untyped but the back edge carries typed was
                // guarded (or typed) on every path through the body, and
                // the head's join throws that away each iteration. Guard
                // it once on the forward entries instead, so the head
                // keeps the type and the body's guards fold away.
                if !no_calc_backedge && let Some(be) = backedge {
                    hoisted_guards = self.loop_hoist_guards(&target, &entries, liveness, be);
                    for &(slot, g) in &hoisted_guards {
                        target.refine_S_guarded(slot, g);
                    }
                }

                // §15.5 loop-entry float specialization: a loop JIT enters a
                // loop-carried float from the VM as a conservative boxed
                // `S(Value)` even though the back-edge fixpoint proved it is a
                // `Float (F)`; `join(S(Value), F)` keeps `S`, so the body would
                // decode+rebox it every iteration. Re-adopt the back-edge's `F`
                // (the forward entry is unboxed once at the pre-header by the
                // `S -> F` bridge, whose `float_to_fpr` carries the runtime float
                // guard). Promote a slot only when every predecessor entry has a
                // valid `_ -> F` bridge (`F`/`S`/`Sf`/float-`C`); a non-float-`C`
                // path is genuinely not a float, so it is left boxed.
                if let Some(be) = &backedge_for_floats {
                    let float_bridgeable = |m: LinkMode| {
                        matches!(m, LinkMode::F(_) | LinkMode::S(_) | LinkMode::Sf(_, _))
                            || matches!(m, LinkMode::C(v) if v.is_float())
                    };
                    // Adoption policy (Layer-② representation decision, §16): which
                    // loop-carried slots re-adopt the back-edge fixpoint's `F`.
                    //
                    // Use the allocation-free *type + liveness* signal: the
                    // back-edge type is `Float` and the slot is used as a float in
                    // the loop (`Liveness::loop_used_as_float`). `try_set_new_F`
                    // (inside the mechanism) still self-limits to a free physical
                    // fpr, so a promotion the fixpoint could not place under
                    // pressure simply does not fire.
                    let bridgeable = |i| entries.iter().all(|e| float_bridgeable(e.state.mode(i)));
                    // A slot that is dead at the head (written before
                    // anything can observe it on every path from here,
                    // the paths out of the loop included) takes the back
                    // edge's `F` whatever the entries bring: nothing
                    // sees what an entry left there, so the entry
                    // bridges nothing (`AbstractFrame::adopt_dead_float`)
                    // and the back edge has nothing to box. A local
                    // first assigned inside the loop is the common case:
                    // the method's entry has it `C(nil)`, which no
                    // bridge turns into a float. Only a back edge that
                    // holds it in a register is taken this way: one
                    // that has it boxed would unbox, every iteration, a
                    // value nothing reads.
                    let dead = |i: SlotId| self.dead_at_loop_head(loop_start, i);
                    let promotable = |i: SlotId| {
                        bridgeable(i) || (matches!(be.mode(i), LinkMode::F(_)) && dead(i))
                    };
                    {
                        let loop_float: std::collections::HashSet<SlotId> =
                            liveness.loop_used_as_float().map(|(s, _)| s).collect();
                        // Adopt the type+liveness signal, but never adopt a
                        // *narrower* set than the fixpoint's placement: a
                        // loop-carried float the fixpoint already kept `F` must
                        // stay `F`, else the back-edge boxes it every iteration
                        // (the mandelbrot regression — the type signal misses
                        // copy-aliased carried floats). So adopt the union,
                        // keeping it ⊇ the placement-based greedy set.
                        //
                        // The `Sf(Float)` placement fallback (`adopt_sf`) is
                        // the subtree-crossing use signal: the fixpoint walk
                        // *descends into inlined blocks*, and a block that
                        // stores a float into an owner slot every iteration
                        // keeps the owner's `Sf(Float)` view through the
                        // store (the write-through keep of `store_dynvar`),
                        // which is then what the back edge holds — likewise
                        // an owner-side unbox the loop never invalidates.
                        // The owner-side liveness cannot see a block-only
                        // use — the owner's own body never touches the
                        // slot — so without it a float carried only through
                        // the block collapses to `S` here, and the block's
                        // home reads never see a parked `Sf`. Such slots re-adopt
                        // `Sf`, not `F`: the back-edge `Sf` says the slot is
                        // current on every path around the loop, and an `F`
                        // adoption's "slot stale" fiction would make every
                        // block-passing call site in the body re-box it each
                        // iteration (see `keep_backedge_floats`).
                        let adopt = |i| {
                            (be.is_float_typed(i) && loop_float.contains(&i))
                                || matches!(be.mode(i), LinkMode::F(_))
                        };
                        // Stage-A use propagation: an inlined callee's
                        // raw-f64 read of an owner slot is float-use
                        // evidence the owner-side liveness cannot see (the
                        // owner's own body never touches the slot). A
                        // read-only outer float — a loop-invariant scale
                        // factor the block consumes each iteration — leaves
                        // no store behind, so no `Sf(Float)` placement
                        // survives to the back edge and the placement arm
                        // above has nothing to adopt; the slot would stay
                        // `S` and the block would guard+unbox it every
                        // iteration. Adopt such slots (subtree-read, still
                        // `S` at the back edge) as `Sf` too: the entry
                        // bridge is the same guard+unbox the *first*
                        // iteration paid anyway, hoisted out of the loop,
                        // and the block's reads become home reads. The
                        // signal rides outside `IsUsed` and this is its
                        // only consumer, so the long-tuned `use_float` /
                        // `F`-adoption policies are untouched (folding it
                        // into the type lattice measurably regressed
                        // so_mandelbrot, whose `for` bodies are blocks).
                        let subtree_read: std::collections::HashSet<SlotId> =
                            liveness.subtree_float_reads().collect();
                        // `Sf` says the slot is current, which an entry
                        // that bridges nothing cannot make true: only
                        // the plain `F` adoption takes a dead slot.
                        let adopt_sf = |i| {
                            bridgeable(i)
                                && (matches!(be.mode(i), LinkMode::Sf(_, SfGuarded::Float))
                                    || (subtree_read.contains(&i)
                                        && matches!(be.mode(i), LinkMode::S(_))))
                        };
                        // Stage 1'': adopt a back-edge *home* view as
                        // `F(home)`, so a deferral the loop's subtree
                        // established holds across the whole loop. See
                        // `keep_backedge_floats`.
                        //
                        // The id must be one the home ledger issued —
                        // `h >= PHYS_FPR_POOL` says only "spill-resident",
                        // and the ordinary allocator spills into the same
                        // file whenever the pool runs out. Adopting one of
                        // *those* force-binds a loop-carried float to a
                        // spill id at the head, which is exactly the
                        // speculative promotion the arms below refuse
                        // under pressure (`try_set_new_F`); with
                        // `stress-spill-pool` (a pool of 2) it mislabeled
                        // ordinary floats and miscompiled nested float
                        // loops — so_mandelbrot's own, among others.
                        // Innermost frame: `keep_backedge_floats` is
                        // innermost-only (see above).
                        let homes = self
                            .outer_pos(0)
                            .map(|pos| self.spill_home_ids_at(pos))
                            .unwrap_or_default();
                        let adopt_deferred = move |i| match be.mode(i) {
                            LinkMode::Sf(h, SfGuarded::Float) | LinkMode::F(h)
                                if bridgeable(i)
                                    && h.0 >= crate::codegen::PHYS_FPR_POOL
                                    && homes.contains(&h.0) =>
                            {
                                Some(h)
                            }
                            _ => None,
                        };
                        target.keep_backedge_floats(adopt, adopt_sf, adopt_deferred, promotable);
                        dead_floats = target
                            .locals()
                            .filter(|&i| {
                                matches!(target.mode(i), LinkMode::F(_))
                                    && !bridgeable(i)
                                    && dead(i)
                            })
                            .collect();
                    }
                }
            }
            // Loop-entry hoisting of the unset checks: a slot of the loop
            // frame's `self` that the body checks for being set (a typed
            // non-nil load) is checked once on each forward entry instead,
            // and the head starts with it proven set. A slot once set stays
            // set but through `remove_instance_variable`, which poisons
            // the units that relied on it (`Invariants::self_ivars_set`),
            // so the proof holds around the back edge whatever the body
            // does. A miss records the nil, as the body's own check would
            // have, and resumes at the head's first body instruction. Only
            // at the root frame, whose entry `Preparation` sizes the table
            // the checks read.
            let hoisted_unset: Vec<IvarId> = if self.stack_frame_len() == 1
                && !self.loop_hoist_disabled.contains(&self.iseq_id())
                && entries
                    .iter()
                    .all(|e| !matches!(e.mode, BranchMode::Side { .. }))
            {
                let origin = self.self_origin();
                loop_checks
                    .iter()
                    .filter(|&&(o, id)| o == origin && id.get() < 64 && !target.self_ivar_set(id))
                    .map(|&(_, id)| id)
                    .collect()
            } else {
                vec![]
            };
            for &id in &hoisted_unset {
                target.set_self_ivar_set(id);
            }

            #[cfg(feature = "jit-debug")]
            eprintln!("  target:  {:?}\n", target.slot_state());

            // Stage-C loop adoption: the outer-frame slots the loop's
            // inlined subtree reads as raw f64s (marks read off the back
            // edge's state, vetoes from the fixpoint above) adopt a
            // spill-homed `Sf(Float)` on the live loop-entry state,
            // established by an init on every entry edge below (chain load,
            // Float guard, unbox, store to the home). The claim's scope
            // is handled by the joins themselves: a path bypassing the
            // head meets it back to `S`.
            let outer_inits = if let Some(be_state) = self.loop_backedge(bbid).cloned() {
                self.adopt_outer_loop_views(bbid, &mut target, &entries, &be_state, &target_incoming)
            } else {
                vec![]
            };

            // `bridge` adds `+1` to the deopt resume PC so it lands on
            // the first body instruction (skipping LoopStart, which
            // would re-enter the JIT and infinite-loop). Pass `pc` (=
            // LoopStart's PC) directly; an extra `+1` here would push
            // the deopt resume past the fused BinCmp into the bare
            // CondBr, which then reads a stale `%dst` — see #480.
            // Loop pinning: an innermost loop keeps its most-read integer
            // local in the pin register across its blocks.
            let pin = if self.iseq().bb_info.loops_within(loop_start, loop_end).len() == 1 {
                self.loop_pin_candidate(loop_start, loop_end, &loop_yields)
            } else {
                [None; crate::codegen::jitgen::gp_alloc::MAX_PINS]
            };
            self.current_frame_mut()
                .set_loop_pin(loop_start, loop_end, pin);
            target.set_entry_pin(pin);
            self.gen_bridges_for_branches(
                &target,
                entries,
                pre_bridges,
                bbid,
                pc,
                &outer_inits,
                hoist_version_guard,
                &hoisted_guards,
                &hoisted_unset,
                &dead_floats,
                false,
            );
            self.new_backedge(target.frames_cloned(), bbid);

            // The back edge comes from the end of the body, which has
            // rarely kept the ivar base, and is bridged after the head is
            // compiled: a loop head starts without it. (Starting with it
            // and loading it on the back edges gained nothing on optcarrot:
            // the head's poll does not keep it.)
            Some((target, EdgeFacts::default()))
        } else {
            #[cfg(feature = "jit-debug")]
            eprintln!("\n===gen_merge {bbid:?}");

            let mut target = AbstractState::join_entries(&entries);
            target.set_entry_pin(self.current_frame().loop_pin_of(bbid));
            // Every way in leaves with `self`'s ivar buffer in the base
            // register (the frame's `self` is the same on every edge), and
            // no bridge on the way touches it: the block starts with it.
            // When only some do, the others load it on their bridge.
            let want_ivar_base = entries.iter().any(|e| e.ivar_base);
            let facts = self.gen_bridges_for_branches(
                &target,
                entries,
                pre_bridges,
                bbid,
                pc,
                &[],
                false,
                &[],
                &[],
                &[],
                want_ivar_base,
            );

            Some((target, facts))
        };

        #[cfg(feature = "jit-debug")]
        eprintln!("===merge_end");
        Ok(res)
    }

    ///
    /// Generate bridge AsmIr for branches(*entries*) flowing into the basic block(*bbid*).
    ///
    #[allow(clippy::too_many_arguments)]
    fn gen_bridges_for_branches(
        &mut self,
        target: &AbstractState,
        entries: BranchEntries,
        // Per entry, the materialization of any elided object it brings
        // (`settle_entries`), which the bridge starts with.
        pre_bridges: PreBridges,
        bbid: BasicBlockId,
        pc: BytecodePtr,
        outer_inits: &[(Vec<SpecializedId>, usize, SlotId, OuterFprHome)],
        hoist_version_guard: bool,
        hoisted_guards: &[(SlotId, Guarded)],
        hoisted_unset: &[IvarId],
        dead_floats: &[SlotId],
        want_ivar_base: bool,
    ) -> EdgeFacts {
        let mut keeps_ivar_base = true;
        let mut keeps_unfrozen = true;
        let mut keeps_window_self = true;
        let want_window_self = entries.iter().any(|e| e.window_self);
        let target = target.frames();
        let surrender = self.chain_surrender_table();
        #[cfg(feature = "jit-debug")]
        eprintln!("  bridge to:{bbid:?} target:{target:?}");
        for (
            BranchEntry {
                src_bb,
                mut state,
                mode,
                ivar_base: entry_ivar_base,
                self_unfrozen: entry_unfrozen,
                window_self: entry_window_self,
            },
            mut ir,
        ) in entries.into_iter().zip(pre_bridges)
        {
            #[cfg(feature = "jit-debug")]
            eprintln!("    {mode:?} src:{src_bb:?}");

            // Loop-invariant guard hoisting (see `incoming_context`): a
            // miss resumes at the loop head's first body instruction with
            // this entry's write-back, and after a few misses recompiles
            // the unit without hoisting in this iseq.
            for &(slot, g) in hoisted_guards {
                if state.mode(slot) != LinkMode::S(Guarded::Value) {
                    continue;
                }
                let deopt = ir.new_recompile_deopt_with_pc(
                    &state,
                    pc + 1,
                    RecompileReason::LoopHoistGuardFailed,
                    self.loop_hoist_recompile_target(),
                );
                state.load(&mut ir, slot, GP::Rdi);
                state.guard_class(&mut ir, slot, GP::Rdi, hoist_cached_class(g), deopt);
            }
            // Stage-C loop adoption: establish each adopted outer view on
            // this entry edge — load the owner's boxed slot through the
            // chain, guard it a Float (a miss deopts to the loop head's
            // first body instruction with this entry's write-back, like
            // any entry-bridge guard), and unbox into the spill home.
            for (ids, extra, slot, home) in outer_inits {
                ir.push(AsmInst::LoadDynVarSpecialized {
                    offset: DynVarOffset::Hint {
                        ids: ids.clone(),
                        extra: *extra,
                    },
                    reg: *slot,
                    dst: GP::Rax,
                });
                ir.reg_move(GP::Rax, GP::Rdi);
                let deopt = ir.new_deopt_with_pc(&state, pc + 1);
                ir.push(AsmInst::GuardFloatToOuterHomeF {
                    home: Box::new(home.clone()),
                    deopt,
                });
            }
            if hoist_version_guard && !state.class_version_guard() {
                // See `incoming_context`: a miss resumes at the loop head's
                // first body instruction, like the other entry guards.
                let deopt = ir.new_deopt_with_pc(&state, pc + 1);
                ir.push(match self.jit_type() {
                    JitType::Specialized { idx, .. } => {
                        AsmInst::GuardClassVersionSpecialized { idx: *idx, deopt }
                    }
                    _ => AsmInst::GuardClassVersion {
                        position: self.position(),
                        with_recovery: true,
                        deopt,
                    },
                });
            }
            // See `incoming_context`: the head starts with these slots
            // proven set.
            for &ivarid in hoisted_unset {
                if state.self_ivar_set(ivarid) {
                    continue;
                }
                let deopt = ir.new_deopt_with_pc(&state, pc + 1);
                let is_object_ty = self.self_ty() == Some(ObjTy::OBJECT);
                let inline = is_object_ty && ivarid.is_inline();
                if inline {
                    ir.self2reg(GP::Rdi);
                    ir.push(AsmInst::LoadIVarInline {
                        ivarid,
                        dst: GP::Rax,
                        nil_if_unset: false,
                    });
                } else {
                    ir.self_ivar_base();
                    ir.push(AsmInst::LoadSelfIVarHeap {
                        ivarid,
                        is_object_ty,
                        dst: GP::Rax,
                        nil_if_unset: false,
                    });
                    self.set_ivar_heap_accessed();
                }
                ir.push(AsmInst::IvarUnset {
                    reg: GP::Rax,
                    ivarid,
                    self_obj: !inline,
                    deopt,
                });
            }
            // A float the head adopted because the slot is dead there
            // (`incoming_context`): an entry that brings no float in it
            // brings nothing anyone reads, so it takes the register as
            // it is.
            for &slot in dead_floats {
                state.adopt_dead_float(&mut ir, target.last().unwrap(), slot);
            }
            if !ir.codegen_mode() {
                // The analysis pass emits nothing and drops the source
                // state, so of a bridge it keeps one fact: whether it can
                // deopt (`JitStackFrame::had_deopt`, which decides what a
                // block-passing call may keep of this frame). Asking that
                // of the modes spares it the bridge — a copy of every
                // frame that differs from the target and a walk over its
                // slots, at every edge of every walk. A debug build
                // builds the bridge all the same and checks the answer.
                let deopts = state.bridge_deopts(target);
                #[cfg(debug_assertions)]
                {
                    let mut probe = AsmIr::new(self);
                    state.gen_bridge_all(&mut probe, target, pc, &surrender);
                    assert_eq!(
                        deopts,
                        probe.had_deopt(),
                        "bridge_deopts disagrees with the bridge to {bbid:?}"
                    );
                }
                if deopts {
                    ir.note_analysis_deopt();
                }
            } else {
                let src_pin = state.gp_regfile.pins();
                state.gen_bridge_all(&mut ir, target, pc, &surrender);
                AbstractFrame::bridge_pin(src_pin, &mut ir, target.last().unwrap());
            }
            let keeps_throughout = ir.keeps_self_ivar_base_throughout();
            // `self` stays proven unfrozen across a bridge that keeps the
            // base: it runs no Ruby code and reaches no safepoint.
            keeps_unfrozen &= entry_unfrozen && keeps_throughout;
            // Nor does such a bridge write the inline window. When another
            // way in brings `self` there, this one stores it too.
            if entry_window_self && keeps_throughout {
            } else if want_window_self && ir.codegen_mode() {
                self.store_window_self(&mut ir);
            } else {
                keeps_window_self = false;
            }
            let mut ends_with_base = entry_ivar_base && keeps_throughout;
            // Some other way in brings `self`'s ivar buffer in the base
            // register: load it on this one too, so the block starts with
            // it. This path may not have made the table (a same-`self`
            // callee did, on the other one), so the frame's entry sizes it
            // (`Preparation`).
            if want_ivar_base && !ends_with_base && ir.codegen_mode() {
                ir.self_ivar_base();
                self.set_ivar_heap_accessed();
                ends_with_base = true;
            }
            keeps_ivar_base &= ends_with_base;
            match mode {
                BranchMode::Side { dest } => {
                    self.add_outline_bridge(ir, dest, bbid);
                }
                BranchMode::Branch => {
                    self.add_inline_bridge(src_bb, ir, Some(bbid));
                }
                BranchMode::Continue => {
                    self.add_inline_bridge(src_bb, ir, None);
                }
            }
        }
        #[cfg(feature = "jit-debug")]
        eprintln!("  bridge end");
        EdgeFacts {
            ivar_base: keeps_ivar_base,
            self_unfrozen: keeps_unfrozen,
            window_self: keeps_window_self,
        }
    }
}

fn hoist_cached_class(g: Guarded) -> CachedClass {
    match g {
        Guarded::Fixnum => CachedClass::INTEGER,
        Guarded::Class(class) => CachedClass::from_class(class),
        Guarded::Float | Guarded::Value | Guarded::NilOr(_) => unreachable!(),
    }
}

impl<'a> JitContext<'a> {
    ///
    /// Whether the local *slot* of the current frame is dead at the head
    /// of the loop *loop_start*, to the point that it may hold anything
    /// there: written before anything can observe it on every path
    /// from the head, those that leave the loop included, with every
    /// capture point counted as observing every local
    /// (`table_observable_after`). Never true of `self` or a temporary.
    ///
    fn dead_at_loop_head(&self, loop_start: BasicBlockId, slot: SlotId) -> bool {
        if !self.locals().contains(&slot) {
            return false;
        }
        let table = self.slot_analysis(self.iseq_id());
        let head_pos = self.iseq().bb_info[loop_start].begin;
        !self.table_capture_at(head_pos)
            && !table.reads(head_pos).contains(&slot)
            && (table.def(head_pos) == Some(slot) || !self.table_observable_after(head_pos, slot))
    }

    ///
    /// The slots of this frame worth guarding on the forward entries of a
    /// loop head instead of in the body (loop-invariant guard hoisting):
    ///
    /// - the head's join leaves the slot `S(Value)`, but the back edge
    ///   carries it as a `Fixnum` or a non-nil, non-boolean class — every
    ///   path around the loop guarded it to that type, or wrote one;
    /// - the loop reads it (a guard on a slot it only overwrites buys
    ///   nothing and could only miss);
    /// - every forward entry has it either untyped (`S(Value)`, guarded on
    ///   that entry) or already of that type.
    ///
    /// Only inline entries are bridged this way, like the class-version
    /// guard hoisting. Floats are left to the loop-entry float adoption.
    ///
    fn loop_hoist_guards(
        &self,
        target: &AbstractState,
        entries: &[BranchEntry],
        liveness: &Liveness,
        backedge: &AbstractState,
    ) -> Vec<(SlotId, Guarded)> {
        let block_param = self.iseq().block_param_slot();
        if self.loop_hoist_disabled.contains(&self.iseq_id())
            || entries
                .iter()
                .any(|e| matches!(e.mode, BranchMode::Side { .. }))
        {
            return vec![];
        }
        (1..=self.local_num())
            .map(|i| SlotId(i as u16))
            .filter(|slot| Some(*slot) != block_param)
            .filter(|slot| target.mode(*slot) == LinkMode::S(Guarded::Value))
            .filter(|slot| liveness.is_used(*slot))
            .filter_map(|slot| {
                let g = match backedge.mode(slot) {
                    LinkMode::S(g @ Guarded::Fixnum) => g,
                    LinkMode::S(g @ Guarded::Class(c))
                        if c != NIL_CLASS
                            && c != TRUE_CLASS
                            && c != FALSE_CLASS
                            && c != BOOL_CLASS =>
                    {
                        g
                    }
                    _ => return None,
                };
                let mut needs_guard = false;
                for e in entries {
                    match e.state.mode(slot) {
                        LinkMode::S(Guarded::Value) => needs_guard = true,
                        LinkMode::S(eg) if eg == g => {}
                        LinkMode::C(v) if Guarded::from_concrete_value(v) == g => {}
                        _ => return None,
                    }
                }
                needs_guard.then_some((slot, g))
            })
            .collect()
    }

    fn loop_hoist_recompile_target(&self) -> RecompileTarget {
        match self.jit_type() {
            JitType::Specialized { idx, .. } => RecompileTarget::Specialized(*idx),
            _ => RecompileTarget::Whole(self.position()),
        }
    }
}

impl<'a> JitContext<'a> {
    ///
    /// Run the back-edge fixpoint of the loop at *head*, seeding the locals
    /// whose elements the loop reads (`a[i]`, see `loop_element_reads`) as
    /// `Array` at the head when the forward entries bring them in untyped.
    ///
    /// The walk must describe the head the real compile gets, which is
    /// `incoming ⊔ backedge` refined by the loop-invariant guard hoisting
    /// (`loop_hoist_guards`): a candidate the body keeps an `Array` arrives
    /// at the back edge as one, the hoisting guards it on the forward
    /// entries, and the body's own guards fold away. Without the seed, an
    /// untyped head would make the fixpoint re-guard it on every read, so
    /// the back edge would still carry `Array` but a `Value` head would be
    /// what the hoisting compares against. Should a candidate end up
    /// anything but `Array` at the back edge, the loop is analysed again
    /// without the seed.
    ///
    fn analyse_loop_head(
        &mut self,
        incoming: &AbstractState,
        entries: &[BranchEntry],
        head: BasicBlockId,
        loop_start: BasicBlockId,
        loop_end: BasicBlockId,
    ) -> JitResult<()> {
        let candidates = self.array_seed_candidates(incoming, entries, head, loop_start, loop_end);
        if candidates.is_empty() {
            return self.analyse_backedge_fixpoint(incoming.clone(), loop_start, loop_end);
        }
        let saved = self.take_loop_infos(loop_start, loop_end);
        let mut seeded = incoming.clone();
        for &slot in &candidates {
            seeded.refine_S_guarded(slot, Guarded::Class(ARRAY_CLASS));
        }
        self.analyse_backedge_fixpoint(seeded, loop_start, loop_end)?;
        let array = LinkMode::S(Guarded::Class(ARRAY_CLASS));
        let fits = match self.loop_info(head) {
            Some((_, Some(backedge))) => candidates.iter().all(|&slot| backedge.mode(slot) == array),
            _ => false,
        };
        if !fits {
            #[cfg(feature = "jit-log")]
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::FX_SEED_RETRIES);
            self.take_loop_infos(loop_start, loop_end);
            self.restore_loop_infos(saved);
            self.analyse_backedge_fixpoint(incoming.clone(), loop_start, loop_end)?;
        }
        Ok(())
    }

    ///
    /// The locals `analyse_loop_head` seeds: read element-wise in the loop,
    /// and brought in by the forward entries untyped (where the
    /// loop-invariant guard hoisting will guard them an `Array`) or as an
    /// `Array`. A back edge an enclosing loop's analysis already recorded
    /// for this head must carry them as an `Array` too.
    ///
    fn array_seed_candidates(
        &self,
        incoming: &AbstractState,
        entries: &[BranchEntry],
        head: BasicBlockId,
        loop_start: BasicBlockId,
        loop_end: BasicBlockId,
    ) -> Vec<SlotId> {
        if self.loop_hoist_disabled.contains(&self.iseq_id())
            || entries
                .iter()
                .any(|e| matches!(e.mode, BranchMode::Side { .. }))
        {
            return vec![];
        }
        let array = LinkMode::S(Guarded::Class(ARRAY_CLASS));
        let block_param = self.iseq().block_param_slot();
        let recorded = self.loop_backedge(head);
        // One scan of the loop for every local, not one per local: a big
        // loop body with many locals (prism's `Loader#load_nodes`, ~110
        // locals around a ~1,650-line `case`) spent a third of each of its
        // compiles decoding the body over and over (#2536).
        let read = self.loop_element_reads(loop_start, loop_end);
        (1..=self.local_num())
            .map(|i| SlotId(i as u16))
            .filter(|slot| Some(*slot) != block_param)
            .filter(|slot| match incoming.mode(*slot) {
                LinkMode::S(Guarded::Value) => entries.iter().all(|e| {
                    let m = e.state.mode(*slot);
                    m == array || m == LinkMode::S(Guarded::Value)
                }),
                _ => false,
            })
            .filter(|slot| recorded.is_none_or(|be| be.mode(*slot) == array))
            .filter(|slot| read.contains(slot))
            .collect()
    }

    ///
    /// The locals the innermost loop `loop_start..=loop_end` pins
    /// (`gp_alloc::LoopPin`): the ones read most often as an Integer
    /// operand — of an integer `BinOp` / `BinCmp`, or as the index of an
    /// `Array` element access — each read at least twice, most-read first.
    ///
    /// None in a loop that calls a method. A `yield` is let through when
    /// the loop is the innermost with the block's body in its place: the
    /// loop's analysis ran the block frameless (*frameless_yields*,
    /// `JitContext::frameless_yields`), and the block does not iterate
    /// itself ([`Self::given_block_iterates`]).
    ///
    fn loop_pin_candidate(
        &self,
        loop_start: BasicBlockId,
        loop_end: BasicBlockId,
        frameless_yields: &[(usize, CallSiteId)],
    ) -> crate::codegen::jitgen::gp_alloc::PinSlots {
        use crate::codegen::jitgen::gp_alloc::MAX_PINS;
        let none = [None; MAX_PINS];
        let iseq = self.iseq();
        let local_num = self.local_num();
        let block_param = iseq.block_param_slot();
        let is_local =
            |s: SlotId| (1..=local_num).contains(&(s.0 as usize)) && Some(s) != block_param;
        let mut counts: Vec<(SlotId, usize)> = vec![];
        let mut count = |s: SlotId| {
            if !is_local(s) {
                return;
            }
            match counts.iter_mut().find(|(x, _)| *x == s) {
                Some((_, n)) => *n += 1,
                None => counts.push((s, 1)),
            }
        };
        let int = CachedClass::INTEGER;
        let begin = iseq.bb_info[loop_start].begin;
        let end = iseq.bb_info[loop_end].end;
        let mut pos = begin;
        let depth = self.stack_frame_len();
        let mut yields = false;
        while pos <= end {
            let pc = iseq.get_pc(pos);
            if !pc.is_handler_only() {
                match TraceIr::from_pc(pc, self.store) {
                    TraceIr::BinOp {
                        lhs,
                        rhs,
                        ic: Some((lc, rc)),
                        ..
                    }
                    | TraceIr::BinCmp {
                        lhs,
                        rhs,
                        ic: Some((lc, rc)),
                        ..
                    } if lc == int && rc == int => {
                        count(lhs);
                        if rhs != lhs {
                            count(rhs);
                        }
                    }
                    TraceIr::Index {
                        idx,
                        class: Some((_, ic)),
                        ..
                    }
                    | TraceIr::IndexAssign {
                        idx,
                        class: Some((_, ic)),
                        ..
                    } if ic == int => count(idx),
                    // A call flushes the register file, the pin with it:
                    // in a loop that calls, the pin would be reloaded on
                    // every edge and only takes a register away.
                    TraceIr::MethodCall { .. } => return none,
                    // So does a `yield`, but one whose block runs in line
                    // is not a call: the loop is as hot as its block, and
                    // the pin saves it the load at the head, and the
                    // `yield` the load of its argument
                    // (`compile_yield_frameless`).
                    TraceIr::Yield { callid } => {
                        if !frameless_yields.contains(&(depth, callid)) {
                            return none;
                        }
                        yields = true;
                    }
                    _ => {}
                }
            }
            pos = pos + 1;
        }
        counts.retain(|(_, n)| *n >= 2);
        if counts.is_empty() || (yields && self.given_block_iterates()) {
            return none;
        }
        counts.sort_by_key(|(s, n)| (std::cmp::Reverse(*n), s.0));
        let mut pins = none;
        for (k, (s, _)) in counts.into_iter().take(MAX_PINS).enumerate() {
            pins[k] = Some(s);
        }
        pins
    }

    ///
    /// The block given to the current method has a loop of its own, or
    /// passes a block on (and is taken to iterate with it): a loop that
    /// yields to it is not the innermost one, even with the block's body
    /// in line. So is a block that is not known.
    ///
    fn given_block_iterates(&self) -> bool {
        let Some(block) = self.current_method_given_block() else {
            return true;
        };
        let Some(iseq) = self.store[block.block_fid].is_iseq() else {
            return true;
        };
        let iseq = &self.store[iseq];
        if iseq.bb_info.has_loop() {
            return true;
        }
        (0..iseq.bytecode().len()).any(|i| {
            let pc = iseq.get_pc(BcIndex::from(i));
            !pc.is_handler_only()
                && matches!(
                    TraceIr::from_pc(pc, self.store),
                    TraceIr::MethodCall { callid, .. } if self.store[callid].block_fid.is_some()
                )
        })
    }

    ///
    /// The locals whose elements the loop `loop_start..=loop_end` reads
    /// with an Integer index (`slot[i]`, as the inline cache saw it). Only
    /// those reads gain from the seed; an Array the loop merely carries is
    /// left to the ordinary hoisting.
    ///
    fn loop_element_reads(&self, loop_start: BasicBlockId, loop_end: BasicBlockId) -> Vec<SlotId> {
        let iseq = self.iseq();
        let begin = iseq.bb_info[loop_start].begin;
        let end = iseq.bb_info[loop_end].end;
        let mut slots = vec![];
        let mut pos = begin;
        while pos <= end {
            // The range is scanned linearly and may span a `rescue`
            // handler, whose clause-match opcodes `from_pc` refuses.
            let pc = iseq.get_pc(pos);
            if !pc.is_handler_only()
                && let TraceIr::Index {
                    base,
                    class: Some((base_class, idx_class)),
                    ..
                } = TraceIr::from_pc(pc, self.store)
                && base_class.id() == ARRAY_CLASS
                && idx_class == CachedClass::INTEGER
                && !slots.contains(&base)
            {
                slots.push(base);
            }
            pos = pos + 1;
        }
        slots
    }
}
