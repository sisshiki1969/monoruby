use super::*;
use crate::codegen::jitgen::state::Guarded;
use crate::codegen::jitgen::lir::ConstMiss;

impl<'a> JitContext<'a> {
    pub(super) fn load_ivar(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: SlotId,
        self_class: ClassId,
        ivarid: IvarId,
    ) {
        assert!(!self_class.is_always_frozen());
        if let Some(v) = self.ivar_const(state, ir, self_class, ivarid) {
            if !v.is_nil() && !state.self_ivar_set(ivarid) {
                // The constant holds for every slot that is set; an unset
                // one reads nil, which the state has not seen. Check that
                // the slot is set (recording the nil and deoptimizing if
                // not), without keeping the value — unless an earlier
                // check or store on every path here proved it set.
                let deopt = ir.new_deopt(state);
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
                state.set_self_ivar_set(ivarid);
                self.note_unset_check(ivarid);
            }
            state.def_C(dst, v);
            return;
        }
        let typed = self.ivar_ty_for_load(state, ir, self_class, ivarid);
        let guarded = typed.map_or(Guarded::Value, |(g, _)| g);
        // Allocate a pool register and load the ivar value straight into it (a
        // resident), so a following integer op consumes it without a stack
        // round-trip. `alloc_gp_for` clears `dst`'s stale link and spills an
        // evicted victim; the load writes only `gp` (its scratch is rdi/rsi/rdx,
        // none of them pool registers), so other residents survive.
        let gp = state.alloc_gp_for(ir, dst, guarded);
        // A non-nil typed load deopts on an unset slot (re-executing this
        // load in the VM): taken after the allocation, so the side exit's
        // snapshot already has the victim spilled and `dst` not yet bound.
        // A slot proven set needs neither the check nor the nil
        // conversion.
        let non_nil = matches!(typed, Some((_, true)));
        let proven = non_nil && state.self_ivar_set(ivarid);
        let unset_deopt = (non_nil && !proven).then(|| ir.new_deopt(state));
        let nil_if_unset = !non_nil;
        let is_object_ty = self.self_ty() == Some(ObjTy::OBJECT);
        let inline = is_object_ty && ivarid.is_inline();
        if inline {
            ir.self2reg(GP::Rdi);
            ir.push(AsmInst::LoadIVarInline {
                ivarid,
                dst: gp,
                nil_if_unset,
            });
        } else {
            ir.self_ivar_base();
            ir.push(AsmInst::LoadSelfIVarHeap {
                ivarid,
                is_object_ty,
                dst: gp,
                nil_if_unset,
            });
            self.set_ivar_heap_accessed();
        };
        if let Some(deopt) = unset_deopt {
            ir.push(AsmInst::IvarUnset {
                reg: gp,
                ivarid,
                self_obj: !inline,
                deopt,
            });
            state.set_self_ivar_set(ivarid);
            self.note_unset_check(ivarid);
        }
        state.bind_gp_resident(gp, dst);
    }

    /// `frozen_checked`: an earlier `StoreIvar` on this straight-line path
    /// already guarded self's frozen bit and nothing since could have frozen
    /// it (see `compile_instruction`'s ④-b whitelist), so the guard here is
    /// redundant and skipped.
    ///
    /// `self_young`: `self` is an object the caller allocated with no
    /// safepoint since (a fresh `initialize` receiver), so the store needs
    /// no write barrier.
    pub(super) fn store_ivar(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        src: SlotId,
        self_class: ClassId,
        ivarid: IvarId,
        frozen_checked: bool,
        self_young: bool,
    ) {
        assert!(!self_class.is_always_frozen());
        // A provably-immediate stored value needs no GC write barrier, and
        // neither does any store into a `self` proven young (the barrier
        // records old → young edges only).
        let wb = !self_young && !state.is_guarded_immediate(src);
        let slot = src;
        // A value in a pool register is stored from there, unless the
        // write barrier, which can call out, has to read it afterwards.
        let src = match state.gp_regfile.reg_of(slot) {
            Some(reg) if !wb => reg,
            _ => {
                state.load(ir, slot, GP::Rax);
                GP::Rax
            }
        };
        let is_object_ty = self.self_ty() == Some(ObjTy::OBJECT);
        let inline = is_object_ty && ivarid.is_inline();
        // `self` in rdi: for the frozen guard, the type check's slow path,
        // an inline store (addressed through it) and the write barrier. A
        // heap store through the base register with none of them needs
        // nothing of it.
        if !frozen_checked
            || inline
            || wb
            || Self::ivar_ty_check_needed(state, self_class, ivarid, slot)
        {
            ir.self2reg(GP::Rdi);
        }
        if !frozen_checked {
            let deopt = ir.new_deopt(state);
            ir.guard_frozen(deopt);
        }
        self.ivar_ty_check(state, ir, self_class, ivarid, slot, src);
        if inline {
            ir.push(AsmInst::StoreIVarInline { src, ivarid, wb });
        } else {
            ir.self_ivar_base();
            ir.push(AsmInst::StoreSelfIVarHeap {
                src,
                ivarid,
                is_object_ty,
                wb,
            });
            self.set_ivar_heap_accessed();
        }
        state.set_self_ivar_set(ivarid);
    }

    /// The type a load of ivar *ivarid* of a *class* instance may assume
    /// from `crate::ivar_ty`'s type state, and whether an unset slot must
    /// deoptimize (the type excludes nil). When typed, the assumption is
    /// recorded for the unit and the class version is re-checked if a
    /// state could have changed since the last check (see
    /// `Invariants::ivar_ty_guard`).
    pub(super) fn ivar_ty_for_load(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        class: ClassId,
        ivarid: IvarId,
    ) -> Option<(Guarded, bool)> {
        let ty = crate::ivar_ty::ivar_ty(class, ivarid);
        if !crate::ivar_ty::class_reliable(ty) {
            return None;
        }
        let mono = ty.mono_class()?;
        // A Float is unboxed through a flonum / heap test either way, so
        // knowing the class buys nothing over the guard at the use, and
        // the unset check would only add to it.
        if mono == FLOAT_CLASS {
            return None;
        }
        let g = Guarded::from_class(mono);
        let typed = if ty.nil() {
            (
                Guarded::NilOr(crate::codegen::jitgen::state::NonNil::from_guarded(g)?),
                false,
            )
        } else {
            (g, true)
        };
        if !state.ivar_ty_guard() {
            state.force_class_version_recheck();
            self.guard_class_version(state, ir, true);
        }
        self.assume_ivar_ty(class, ivarid, ty);
        Some(typed)
    }

    /// The one value ivar *ivarid* of every *class* instance holds, if
    /// every write so far wrote that value: `nil` (nothing but `nil` ever
    /// written; an unset slot reads `nil` too), or the value of a
    /// `Const` state without the nil bit (a set slot holds it; the caller
    /// checks that the slot is set). A load is then that constant: the
    /// assumption is recorded like a typed load's, and a write of any
    /// other value recompiles the unit. A state that has never seen
    /// even a `nil` is left alone, so that the first `nil` written into it
    /// does not throw away the unit.
    pub(super) fn ivar_const(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        class: ClassId,
        ivarid: IvarId,
    ) -> Option<Value> {
        let ty = crate::ivar_ty::ivar_ty(class, ivarid);
        let v = if ty.is_nil_only() {
            Value::nil()
        } else if !ty.nil() {
            ty.const_value()?
        } else {
            return None;
        };
        if !state.ivar_ty_guard() {
            state.force_class_version_recheck();
            self.guard_class_version(state, ir, true);
        }
        self.assume_ivar_ty(class, ivarid, ty);
        Some(v)
    }

    fn assume_ivar_ty(&mut self, class: ClassId, ivarid: IvarId, ty: crate::ivar_ty::IvarTy) {
        let dep = crate::ivar_ty::IvarTyDep { class, ivarid, ty };
        if !self.deps.ivar_ty_deps.contains(&dep) {
            self.deps.ivar_ty_deps.push(dep);
        }
    }

    /// Keep `crate::ivar_ty`'s per-(class, ivar) type state exact across
    /// an inline store of *slot* (already in *src*) into ivar *ivarid* of
    /// the *class* instance in rdi: emit a check that widens the state
    /// unless the state is already Top or the abstract state proves the
    /// value conforms.
    pub(super) fn ivar_ty_check(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        class: ClassId,
        ivarid: IvarId,
        slot: SlotId,
        src: GP,
    ) {
        if !Self::ivar_ty_check_needed(state, class, ivarid, slot) {
            return;
        }
        let expect = crate::ivar_ty::ivar_ty(class, ivarid);
        // The check's slow path may widen a state a typed load relies on.
        // While the class version stands checked, the slow path re-checks
        // it after a widening call (the call poisons the units that
        // assumed the state) and leaves before the store on a miss, so the
        // guard holds on: a frameless callee entered after the store, or
        // the next typed load, needs no version guard of its own.
        let recheck = if state.ivar_ty_guard() {
            Some(ir.new_deopt(state))
        } else {
            None
        };
        ir.push(AsmInst::IvarTyCheck {
            src,
            ivarid,
            expect,
            state: crate::ivar_ty::state_word(class, ivarid),
            recheck,
        });
        // The unit does not depend on *expect*: a check compiled against
        // one state stays correct when the state widens (it only calls out
        // more often), and its out-of-line half tests the value against
        // the live state word first, so a widened state the value conforms
        // to costs no call either. Recompiling here instead would rebuild
        // the unit for every state a store widens: a store check against
        // `Const` (one value so far) or `Empty|nil` widens at the first
        // instance that differs, and a loop that creates many classes of
        // objects (prism's `Loader#load_nodes`, 150 node classes, each
        // `@node_id` a `Const` after its first node) was recompiled once
        // per class (#2536). Typed loads and folded loads
        // (`ivar_ty_for_load`, `ivar_const`) do depend on the state, and
        // record it.
    }

    /// Does a store of *slot* into ivar *ivarid* of a *class* instance
    /// need a type check (`Self::ivar_ty_check`)?
    fn ivar_ty_check_needed(
        state: &AbstractState,
        class: ClassId,
        ivarid: IvarId,
        slot: SlotId,
    ) -> bool {
        let expect = crate::ivar_ty::ivar_ty(class, ivarid);
        !(expect.is_top() || Self::ivar_ty_conforms(state, slot, expect))
    }

    /// Does every value *slot* can hold at run time leave *expect* as is?
    fn ivar_ty_conforms(
        state: &AbstractState,
        slot: SlotId,
        expect: crate::ivar_ty::IvarTy,
    ) -> bool {
        use crate::codegen::jitgen::state::NonNil;
        if let LinkMode::C(v) = state.mode(slot) {
            return expect.joined(v) == expect;
        }
        if expect.const_value().is_some() {
            // Only the one value conforms, and only a constant proves it.
            return false;
        }
        let mono = expect.mono_class();
        let class_ok = |c: ClassId| match mono {
            Some(BOOL_CLASS) => c == TRUE_CLASS || c == FALSE_CLASS || c == BOOL_CLASS,
            Some(m) => m == c,
            None => false,
        };
        match state.guarded(slot) {
            Guarded::Value => false,
            Guarded::Fixnum => mono == Some(INTEGER_CLASS),
            Guarded::Float => mono == Some(FLOAT_CLASS),
            Guarded::Class(NIL_CLASS) => expect.nil(),
            Guarded::Class(c) => class_ok(c),
            Guarded::NilOr(nn) => {
                expect.nil()
                    && match nn {
                        NonNil::Fixnum => mono == Some(INTEGER_CLASS),
                        NonNil::Float => mono == Some(FLOAT_CLASS),
                        NonNil::Class(c) => class_ok(c),
                    }
            }
        }
    }

    pub(super) fn load_constant(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: SlotId,
        id: ConstSiteId,
    ) -> JitResult<CompileResult> {
        state.discard(dst);

        if let Some(cache) = self.store.const_cache(id) {
            // Only fold a cache that was resolved at the compile-time const
            // version. The global const version is monotonic, so a single
            // `GuardConstVersion` against that snapshot validates every
            // folded constant in the trace (mirroring how the class-version
            // guard works). A staler cache would be unsound to fold against
            // that snapshot, so bail and let the VM refresh it.
            if cache.version as u64 != self.const_version() {
                return self.load_constant_not_cached(state, ir, dst, id);
            }
            // A self-dependent resolution (singleton-cref frame) is only
            // foldable when this compilation's self class matches — the
            // dispatch guard then pins it at runtime.
            match cache.self_class {
                Some(sc) => {
                    if sc != self.store.const_self_key_for_class(self.self_class()) {
                        return self.load_constant_not_cached(state, ir, dst, id);
                    }
                }
                None => {
                    // Constant sites in singleton-lexical methods are
                    // always filled with a Some key (resolution there is
                    // self-class dependent), so a None entry can only
                    // predate this receiver's resolution — let the VM
                    // re-resolve rather than fold a value whose validity
                    // rests on a re-stampable static cref.
                    if self.iseq().in_singleton_lexical {
                        return self.load_constant_not_cached(state, ir, dst, id);
                    }
                }
            }
            let base_slot = self.store[id].base;
            if let Some(slot) = base_slot {
                if let Some(base_class) = cache.base_class {
                    state.guard_const_base_class(ir, slot, base_class);
                } else {
                    return self.load_constant_not_cached(state, ir, dst, id);
                }
            }
            self.guard_const_version(state, ir, cache.version);
            state.load_constant(ir, dst, cache);
            state.unset_side_effect_guard();
            self.settle_constant_class(state, ir, dst, cache.value);
            // Record the fold for const-version salvage: the cache tuple the
            // emitted code now relies on, and every name whose redefinition
            // could change this site's resolution (qualifiers included).
            {
                let site = &self.store[id];
                let mut names = site.prefix.clone();
                names.push(site.name);
                self.deps.const_fold_cache.push(ConstFoldSite {
                    id,
                    cache: cache.clone(),
                    names,
                });
            }
            Ok(CompileResult::Continue)
        } else {
            self.load_constant_not_cached(state, ir, dst, id)
        }
    }

    ///
    /// A constant site with no cache this compilation can fold. A site a
    /// `const_missing` hook answered never gets one (the hook runs on every
    /// evaluation), so it is compiled to a call of the resolver the VM
    /// uses (`runtime::vm_get_constant`), which may run Ruby; any other
    /// site is left to the VM to fill its cache, and recompiled.
    ///
    fn load_constant_not_cached(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: SlotId,
        id: ConstSiteId,
    ) -> JitResult<CompileResult> {
        if !self.store[id].uncacheable {
            return Ok(CompileResult::Recompile(RecompileReason::NotCached));
        }
        state.flush_gp(ir);
        if let Some(base) = self.store[id].base {
            state.write_back_slots(ir, &[base]);
        }
        let error = ir.new_error(state);
        ir.load_constant_generic(state, id);
        ir.handle_error(error);
        state.def_rax2acc(ir, dst);
        state.unset_side_effect_guard();
        self.check_bop_after_helper(state, ir);
        Ok(CompileResult::Continue)
    }

    ///
    /// The folded constant *v* in *dst* carries its class as of now into
    /// the compiled code: a call site on it resolves against that class
    /// with no receiver guard. If the object may still be given a singleton
    /// class, that is an assumption like the ones carried across calls
    /// (see `settle_class_proofs`): recorded, and checked by the version
    /// guard, when no instance of the class has a singleton class yet —
    /// and not made at all once one has, the slot then holding the value
    /// with its class unproved.
    ///
    fn settle_constant_class(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: SlotId,
        v: Value,
    ) {
        if !matches!(state.mode(dst), LinkMode::C(_))
            || v.is_packed_value()
            || v.is_frozen()
            || v.is_class_or_module().is_some()
            || !self.store.class_proof_may_break(v.class())
        {
            return;
        }
        let class = v.class();
        if self.store[class].instance_singleton() {
            ir.lit2stack(v, dst);
            state.def_S(dst);
        } else {
            if !self.deps.singleton_deps.contains(&class) {
                self.deps.singleton_deps.push(class);
            }
            self.guard_class_version(state, ir, true);
        }
    }

    ///
    /// Constant version guard.
    ///
    /// The global constant version is monotonic and every folded constant is
    /// gated on the compile-time snapshot, so one guard per trace covers them
    /// all (`AbstractState::const_version_guard` skips the rest).
    ///
    /// A miss takes the **counter-gated recompile** side exit rather than a
    /// plain deopt. That distinction is the whole point: the fold is only
    /// valid at the snapshot version, so once the version moves the guard can
    /// never pass again and a plain deopt fires on *every* subsequent
    /// execution, forever — a single `CONST = ...` anywhere in the program
    /// permanently unwinds every body that folded a constant. Recompiling
    /// re-reads the constant at the new version. The counter
    /// (`COUNT_DEOPT_RECOMPILE`) bounds the cost for programs that keep
    /// assigning constants: at worst 10 deopts and one recompile per version
    /// move, instead of one deopt per call for the rest of the run.
    ///
    pub(super) fn guard_const_version(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        version: usize,
    ) {
        if state.const_version_guard() {
            return;
        }
        // Every shape gets a healing side exit. A specialized (inlined-frame)
        // compile recompiles via its idx — the same route the class-version
        // guard takes (`GuardClassVersionSpecialized`) — re-pointing the
        // caller's patch point at a body folded against the new version.
        // Leaving it on a plain deopt used to strand every specialized body
        // compiled before a constant assignment: the folded constant's guard
        // failed on *every* call for the rest of the run (the ruby-bench
        // activerecord workload logged 78k such deopts in `Array#initialize`
        // alone). A *block* ROOT stays on the plain deopt: the whole-method
        // side exit recompiles whatever `lfp.func_id()` names, and
        // `Codegen::recompile_method` re-enters the compiler as if that were
        // a method — for a block frame that rebuilds the body under the wrong
        // argument convention, which showed up as `Kernel#caller_locations`'
        // block losing the argument it forwards to
        // `Thread::Backtrace::Location.new`. (A block compiled *specialized*
        // takes the idx route above, exactly as its class-version guard
        // already does.)
        if let JitType::Specialized { idx, .. } = self.jit_type() {
            let idx = *idx;
            let deopt = ir.new_deopt(state);
            ir.push(AsmInst::GuardConstVersionSpecialized {
                const_version: version,
                idx,
                deopt,
            });
            state.set_const_version_guard();
            return;
        }
        // Non-block roots route a miss through the (salvaging) recompile
        // entry *unconditionally* — mirroring the class-version guard's
        // shape rather than the old counter-gated `RecompileDeoptimize`
        // side exit. The one-shot counter was tuned for expensive
        // recompiles; with const salvage the entry is cheap, and gating it
        // meant the second version move after a successful salvage would
        // strand the body in the interpreter forever (the counter never
        // re-arms).
        //
        // Block roots cannot take that entry — their whole-method recompile
        // would rebuild the wrong frame shape (see above) — but they can
        // still salvage, which only re-validates the recorded folds and
        // re-stamps the unit's version word. They used to take a bare deopt
        // instead, and that never healed: the global const version does not
        // move back, so one `X = ...` anywhere left every affected block
        // failing its guard on every later call for the rest of the run.
        // On the activerecord benchmark that was 69% of all const-version
        // deopts (59,278 of 85,818 over two iterations), concentrated in a
        // handful of blocks — `ActiveRecord::Result#indexed_rows`'s block
        // alone accounted for 31,400 of them.
        //
        // That is about the block's *whole* unit, and only that one. A loop
        // unit of a block (`position()` is `Some`) is a different unit with
        // its own version word and its own salvage record, and the
        // salvage-only entry does not look at it: it asks for the whole
        // unit of the frame's function. So a loop in a block took the
        // salvage route, nothing re-stamped its word, and its guard missed
        // on every iteration for the rest of the run — the next `loop_start`
        // entered the same code again, since a block that is called a few
        // times with a long loop never gets a whole compile to replace it
        // (#2656: one `include` anywhere, and hexapdf's
        // `SimpleTextSegmentation.call` block deopted 700,000 times per
        // benchmark iteration, 18% of all instructions). The frame-shape
        // objection does not apply to a loop: its recompile entry compiles
        // the loop at `position`, whatever the function's style, and
        // salvages the loop unit first. The class-version guard has always
        // sent a loop there (`GuardClassVersion { position, .. }`).
        let miss = if self.store[self.func_id()].is_block_style() && self.position().is_none() {
            ConstMiss::Salvage
        } else {
            ConstMiss::Recompile(self.position())
        };
        let deopt = ir.new_deopt(state);
        ir.push(AsmInst::GuardConstVersion {
            const_version: version,
            miss,
            deopt,
        });
        state.set_const_version_guard();
    }

    ///
    /// The constant the outer frame still claims for *src*, if it claims
    /// one — in which case the slot has not been written and must not be
    /// read.
    ///
    pub(super) fn dynvar_const(&self, state: &AbstractState, src: &DynVar) -> Option<Value> {
        match state.outer_mode(src.outer, src.reg)? {
            LinkMode::C(v) => Some(v),
            _ => None,
        }
    }

    pub(super) fn load_dynvar(&self, state: &AbstractState, ir: &mut AsmIr, src: DynVar) {
        if let Some((spec_ids, extra, not_captured)) = self.outer_specialized_ids(state, src.outer)
            && not_captured
        {
            assert!(not_captured);
            ir.push(AsmInst::LoadDynVarSpecialized {
                offset: DynVarOffset::Hint {
                    ids: spec_ids,
                    extra,
                },
                reg: src.reg,
                dst: GP::Rax,
            });
        } else {
            ir.push(AsmInst::LoadDynVar { src });
        }
    }

    ///
    /// `LoadDynVar` of a local of a frame of this unit that no closure
    /// holds: the value goes straight into a pool register, which *dst*
    /// is bound to as a resident, so the integer op that usually follows
    /// (`s += i` in a block) reads it without a round trip through
    /// *dst*'s home. The load writes that register only, so the other
    /// residents survive it. False, with nothing emitted, for any other
    /// local.
    ///
    pub(super) fn load_dynvar_resident(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        src: &DynVar,
        dst: SlotId,
    ) -> bool {
        let Some((spec_ids, extra, true)) = self.outer_specialized_ids(state, src.outer) else {
            return false;
        };
        // What the owner's state says of the class of the local comes
        // with the value (`AbstractState::outer_stable_class`): `s += i`
        // in a block then adds without a guard on `s` in every trip.
        let guarded = state
            .outer_stable_class(src.outer, src.reg)
            .unwrap_or(Guarded::Value);
        let gp = state.alloc_gp_for(ir, dst, guarded);
        ir.push(AsmInst::LoadDynVarSpecialized {
            offset: DynVarOffset::Hint {
                ids: spec_ids,
                extra,
            },
            reg: src.reg,
            dst: gp,
        });
        state.bind_gp_resident(gp, dst);
        true
    }

    /// A numeric use can consume just the f64. Other uses may expose
    /// the object, including unary plus and a block's return to map.
    pub(super) fn needs_float_identity(&self, inst: &TraceIr) -> bool {
        use crate::bytecodegen::BinOpK;
        match inst {
            TraceIr::BinOp {
                kind:
                    BinOpK::Add | BinOpK::Sub | BinOpK::Mul | BinOpK::Div | BinOpK::Rem | BinOpK::Exp,
                ..
            }
            | TraceIr::BinCmp { .. }
            | TraceIr::UnOp {
                kind: UnOpK::Neg, ..
            }
            | TraceIr::CondBr(..)
            | TraceIr::NilBr(..) => false,
            TraceIr::Ret(_) => !self.current_yield_unused(),
            _ => true,
        }
    }

    pub(super) fn store_dynvar(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: DynVar,
        src: SlotId,
        bc_pos: BcIndex,
    ) {
        let outer_spec = self.outer_specialized_ids(state, dst.outer);
        // Write-through keep (outer-F roadmap, stage 1'): when the outer
        // frame still holds a Float-guarded `Sf` view of the target and
        // the stored value is provably a float in one of this frame's
        // fprs, refresh the view's raw-f64 home alongside the boxed slot
        // store and *keep* the binding instead of widening it — the
        // owner's `fpr_restore_cont` then reloads the current value and
        // its continuation reads the float without re-unboxing. Sound
        // under the same umbrella as the kept constants: on any deopt
        // under the call the owner's compiled continuation never runs
        // (chain escalation), and the salvage re-entry case is confirmed
        // after the fact by `drain_kept_outer_views`. The slot store
        // below stays authoritative either way.
        let mut deferred = false;
        let keep = match &outer_spec {
            Some((ids, extra, true)) => {
                // A store whose result is also observed (e.g. map) must
                // share one box. The last expression of an each block
                // normally goes straight into a discarded return.
                let fsrc = state.float_transfer(src).filter(|_| {
                    let LinkMode::F(x) = state.mode(src) else {
                        return true;
                    };
                    if state.fpr_shared(x, src) {
                        return false;
                    }
                    let next = bc_pos + 1usize;
                    self.float_consumed(bc_pos, src)
                        || (src >= state.temp_start()
                            && self.current_yield_unused()
                            && next.to_usize() < self.iseq().bytecode().len()
                            && matches!(TraceIr::from_pc(self.iseq().get_pc(next), self.store),
                                TraceIr::Ret(r) if r == src))
                });
                fsrc.and_then(|fsrc| {
                    if let Some(afpr) = state.outer_float_home(dst.outer, dst.reg) {
                        // Stage 1'' (deferred boxing): a *spill* home is
                        // addressable from everywhere that may need the
                        // boxed value later — the surrender bridges, the
                        // claim barrier, and the deopt write-backs (an
                        // `F(spill)` entry boxes from its slot natively).
                        // Weaken the owner to `F(home)` and skip the boxed
                        // slot store: the per-iteration cost of the store
                        // becomes one raw movq. Only for an owner already
                        // holding a *spill* home (the loop-entry `F(home)`
                        // adoption). A pool `Sf` keeps the stage-1' boxed
                        // store: migrating it to a fresh spill mid-callee
                        // was tried, and on shapes where the claim dies at
                        // every return join (a conditional store) it
                        // churns the owner through `S -> Sf(pool)`
                        // re-establishment bridges every iteration — the
                        // occupied-pool tmp path of that bridge is exactly
                        // the fragile-under-pressure code the loop
                        // adoption exists to avoid.
                        //
                        // And only for a home the owner already had when
                        // its call began (#2188). One issued under the
                        // call is filled only from the point that issued
                        // it on, and the owner's chain exit boxes an
                        // `F(home)` on *every* way out of the call: an
                        // exit taken before that point (the capture guard
                        // after `proc { }`, say) wrote the unfilled home
                        // over the local. Such a home keeps the boxed
                        // store, so the owner stays at `Sf` and its exit
                        // reads the slot.
                        //
                        // The other end has the same rule: a deferral
                        // must last until the call is over, and a local
                        // whose deferral this compilation saw ending
                        // earlier is not deferred (`NoDeferral`).
                        let hfpr = afpr;
                        if hfpr.0 < crate::codegen::PHYS_FPR_POOL
                            || self.outer_home_issued_under_call(dst.outer, hfpr)
                            || self.outer_deferral_refused(dst.outer, dst.reg)
                        {
                            let home = self.keep_outer_sf_view(
                                ids.clone(),
                                *extra,
                                dst.outer,
                                dst.reg,
                                hfpr,
                            )?;
                            return Some((fsrc, home));
                        }
                        let home = self
                            .keep_outer_sf_view(ids.clone(), *extra, dst.outer, dst.reg, hfpr)?;
                        deferred = true;
                        // The live chain carries the claim; the *parked*
                        // copy — the owner's conservative resume base —
                        // is widened like any other store: if the claim
                        // survives every return path, the resume overlay
                        // re-adopts the joined `F(home)`; if it dies at a
                        // join, the surrender write on the losing edges
                        // made the slot current and the owner resumes at
                        // plain `S`. Leaving the parked view in place
                        // instead resumed the owner believing its pool
                        // register still held the value this store just
                        // changed.
                        self.widen_outer_slot(dst.outer, dst.reg);
                        state.defer_outer_boxing_to(dst.outer, dst.reg, hfpr);
                        ir.push(AsmInst::StoreOuterFprHomeF {
                            src: fsrc,
                            home: Box::new(home),
                        });
                        return None; // fully handled — `deferred` skips the rest
                    } else {
                        // The owner holds only `S`: a plain boxed store.
                        // (Promoting it to `Sf` here, with a fresh spill
                        // home, was tried: it needs the store to dominate
                        // the whole call subtree, which no iterator with
                        // a loop around its `yield` allows, and it paid
                        // nowhere.)
                        None
                    }
                })
            }
            _ => None,
        };
        if deferred {
            // Stage 1'': the home refresh above is the whole store — the
            // claim (owner `F(home)`) says so, and every path that has to
            // give it up boxes from the home there.
            return;
        }
        if keep.is_none() {
            // A store of something else over a deferred float ends the
            // deferral here, with the slot written by the store itself
            // (`NoDeferral`).
            if matches!(
                state.outer_mode(dst.outer, dst.reg),
                Some(LinkMode::F(fpr)) if fpr.0 >= crate::codegen::PHYS_FPR_POOL
            ) {
                self.note_deferral_cut(dst.outer, dst.reg);
            }
            // The store invalidates whatever the outer frame's abstract
            // state claimed about this slot — in both places that track
            // it: the live chain this compile is reasoning about, and the
            // context's copy, which is what the *caller* will read back
            // when we are done.
            self.widen_outer_slot(dst.outer, dst.reg);
            state.widen_outer_slot(dst.outer, dst.reg);
            // The owner's slot now holds what was stored, and while this
            // call is compiled that is all that is known of it: the live
            // chain takes the class of the stored value, for the loads
            // that follow (`load_dynvar_resident`). The context's copy,
            // which the owner resumes from, stays widened.
            if matches!(outer_spec, Some((_, _, true))) {
                state.type_outer_slot(dst.outer, dst.reg, src);
            }
        }
        // A value in a pool register is stored from there (the
        // `StoreDynVar` arm left the residents alone for this).
        let r = match state.gp_holding(src) {
            Some(r) if matches!(outer_spec, Some((_, _, true))) => {
                state.use_as_value(src);
                r
            }
            _ => {
                state.load(ir, src, GP::Rdi);
                GP::Rdi
            }
        };
        if let Some((spec_ids, extra, not_captured)) = outer_spec
            && not_captured
        {
            assert!(not_captured);
            ir.push(AsmInst::StoreDynVarSpecialized {
                offset: DynVarOffset::Hint {
                    ids: spec_ids,
                    extra,
                },
                dst: dst.reg,
                src: r,
            });
        } else {
            debug_assert!(keep.is_none());
            ir.push(AsmInst::StoreDynVar { dst, src: r });
        }
        if let Some((fsrc, home)) = keep {
            ir.push(AsmInst::StoreOuterFprHomeF {
                src: fsrc,
                home: Box::new(home),
            });
        }
    }
}

impl AbstractState {
    fn load_constant(&mut self, ir: &mut AsmIr, dst: SlotId, cache: &ConstCache) {
        let ConstCache { value, .. } = cache;
        // The version guard is emitted by the caller
        // (`JitContext::guard_const_version`), which knows the JIT type and
        // so can pick the recompiling side exit; by here it is in place.
        debug_assert!(self.const_version_guard());
        // Heap-allocated Float: keep the Sf optimization so subsequent
        // float ops can read the f64 from fpr without re-extracting it
        // from the RValue. Immediate flonums skip this path because
        // `def_C` is already cheaper than emitting an `Sf` materialization.
        if value.is_immediate().is_none()
            && let Some(f) = value.try_float()
        {
            ir.lit2reg(*value, GP::Rax);
            let fdst = self.def_Sf_float(dst);
            ir.f64_to_fpr(f, fdst);
            ir.reg2stack(GP::Rax, dst);
            return;
        }
        // All other values (immediates, class objects, modules, strings,
        // bignums, …) are folded into the abstract state as `LinkMode::C`.
        // GC safety: the version guard above deopts on any redefinition,
        // and `wb_literal` writes the value back to the stack slot before
        // every GC safepoint, so a non-moving mark-and-sweep collector
        // sees it through the normal stack scan.
        self.def_C(dst, *value);
    }

    ///
    /// Guard for the base class object of the constant in *slot*.
    ///
    /// ### destroy
    /// - rax
    ///
    fn guard_const_base_class(&mut self, ir: &mut AsmIr, slot: SlotId, base_class: Value) {
        self.load(ir, slot, GP::Rax);
        let deopt = ir.new_deopt(self);
        ir.push(AsmInst::GuardConstBaseClass { base_class, deopt });
    }

    pub(super) fn store_constant(&mut self, ir: &mut AsmIr, src: SlotId, id: ConstSiteId) {
        self.load(ir, src, GP::Rax);
        let using_fpr = self.get_using_fpr(ir);
        let error = ir.new_error(self);
        ir.push(AsmInst::StoreConstant {
            id,
            using_fpr,
            error,
        });
        // Storing a constant bumps the global const version, so any guard
        // we'd previously emitted no longer holds.
        self.unset_const_version_guard();
        self.unset_side_effect_guard();
    }

    pub(super) fn jit_load_gvar(&mut self, ir: &mut AsmIr, name: IdentId, dst: SlotId) {
        self.discard(dst);
        // `/errinfo` — bytecodegen's name for a protected region's
        // entry save of `$!` — is read once per invocation of every
        // method carrying such a region, and `$!` is a plain `Value`
        // field of the `Executor`. Read it directly instead of paying the
        // generic hooked-global call, whose FP save set and GP flush cost
        // more than the load itself.
        if name == IdentId::GVAR_ERRINFO_INTERNAL {
            ir.push(AsmInst::LoadErrinfo);
            self.def_rax2acc(ir, dst);
            return;
        }
        let using_fpr = self.get_using_fpr(ir);
        let pc = self.pc();
        ir.push(AsmInst::LoadGVar {
            name,
            pc,
            using_fpr,
        });
        self.def_rax2acc(ir, dst);
    }

    pub(super) fn jit_store_gvar(&mut self, ir: &mut AsmIr, name: IdentId, src: SlotId) {
        self.write_back_slots(ir, &[src]);
        // The restore of `/errinfo` at a protected region's exit — the
        // store counterpart of `jit_load_gvar`'s read. Its hook only
        // writes the `Executor` field and cannot fail, and no `trace_var`
        // hook can be on the name: it is not a `$` name, so no program
        // can spell it (`ERRINFO_INTERNAL_GVAR`).
        if name == IdentId::GVAR_ERRINFO_INTERNAL {
            ir.push(AsmInst::StoreErrinfo { src });
            return;
        }
        let using_fpr = self.get_using_fpr(ir);
        let error = ir.new_error(self);
        let pc = self.pc();
        ir.push(AsmInst::StoreGVar {
            name,
            pc,
            src,
            using_fpr,
        });
        ir.handle_error(error);
    }

    pub(super) fn jit_load_cvar(&mut self, ir: &mut AsmIr, name: IdentId, dst: SlotId) {
        self.discard(dst);
        let using_fpr = self.get_using_fpr(ir);
        let error = ir.new_error(self);
        let pc = self.pc();
        ir.push(AsmInst::LoadCVar {
            name,
            pc,
            using_fpr,
        });
        ir.handle_error(error);
        self.def_rax2acc(ir, dst);
    }

    pub(super) fn jit_check_cvar(&mut self, ir: &mut AsmIr, name: IdentId, dst: SlotId) {
        self.discard(dst);
        let using_fpr = self.get_using_fpr(ir);
        let pc = self.pc();
        ir.push(AsmInst::CheckCVar {
            name,
            pc,
            using_fpr,
        });
        self.def_rax2acc(ir, dst);
    }

    pub(super) fn jit_store_cvar(&mut self, ir: &mut AsmIr, name: IdentId, src: SlotId) {
        self.write_back_slots(ir, &[src]);
        let using_fpr = self.get_using_fpr(ir);
        let error = ir.new_error(self);
        let pc = self.pc();
        ir.push(AsmInst::StoreCVar {
            name,
            pc,
            src,
            using_fpr,
        });
        ir.handle_error(error);
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// A body that folded a constant must survive a later constant
    /// assignment. The fold is only valid at the compile-time constant
    /// version, so once the global version moves the guard can never pass
    /// again — before the guard recompiled, one `CONST = ...` anywhere in
    /// the program left the body deopting on *every* call for the rest of
    /// the run. Covers a constant read after an unrelated assignment, one
    /// whose own value is reassigned, and a namespaced read.
    #[test]
    fn const_fold_survives_a_later_assignment() {
        run_test_once(
            r##"
            class Foo
              BAR = 42
              def get = BAR
              def qux = Foo::BAR
            end
            f = Foo.new
            res = []
            200.times { res << f.get }
            UNRELATED = 1
            200.times { res << f.get }
            res << f.qux
            class Foo
              remove_const(:BAR)
              BAR = 99
            end
            200.times { res << f.get }
            res << f.qux
            res.tally.sort_by { |k, _| k.to_s }
        "##,
        );
    }
}
