use crate::codegen::jitgen::lir::ImmediateIsA;
use crate::{
    codegen::jitgen::{context::JitStackFrame, state::LinkMode},
    executor::inline::InlineFuncInfo,
};

use super::{
    context::{JitArgumentInfo, JitBlockInfo},
    dispatch::DispatchMerge,
    *,
};

///
/// Minimum share of a call site's slow-path observations a receiver class
/// must hold to earn a slot in the `GuardClassIn` membership chain: a way
/// below `1 / PMC_SET_SHARE_DIVISOR` of the total is treated as a rare tail
/// and left to deopt (see [`JitContext::pmc_same_target_classes`]).
///
/// The chain is a linear compare sequence, so every member taxes the classes
/// ahead of it on each dispatch; 1/8 keeps a genuinely alternating pair or
/// quad while rejecting the "one hot class plus a handful of stragglers"
/// shape that a way count alone cannot tell apart.
///
pub(super) const PMC_SET_SHARE_DIVISOR: u32 = 8;

///
/// The most methods the inline arm of a residual is entered for
/// ([`JitContext::residual_inline_targets`]): each is one more compare
/// ahead of the generic send.
const RESIDUAL_INLINE_TARGETS: usize = 2;

/// The most classes a `GuardClassIn` membership chain is compiled with.
/// The PMC alone names five at most (its four ways and the inline cache's
/// class); the counts of the site's generic send
/// (`Store::generic_send_hits`) can add more over the recompiles, and a
/// member stays once it is in.
///
const SET_GUARD_MAX: usize = 8;

///
/// What a monomorphic receiver-class guard does when it misses.
///
/// The escape hatch from "compiled monomorphic before the VM saw class
/// variance, deopts on every off-class receiver forever": a counter-gated
/// recompile whose fresh body — compiled against the PMC as it stands *then*
/// — takes the polymorphic path (class-set guard or PIC) instead.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(in crate::codegen) enum RecvMissMode {
    /// Plain deopt. Used where the polymorphic paths were already tried at
    /// this compile (PIC dispatch arms, `#[]`/`#[]=` index sites) or are
    /// structurally unavailable.
    Plain,
    /// Part B (BinCmp): always a recompiling exit, and the class-set guard is
    /// *not* attempted at compile time — `binary_dispatch` is the polymorphic
    /// treatment these sites flip to on recompile.
    PartB,
    /// General sends: recompiling exit while the PMC is still monomorphic
    /// (the flip has never had a chance); plain deopt once the PMC shows
    /// variance the polymorphic gates already declined — a recompile would
    /// reproduce this very body, so the ratchet stops there (no
    /// recompile-per-N-misses livelock).
    Learn,
    /// Branch to the given label: the residual arm of a dispatch whose
    /// other receivers take a generic send (see
    /// [`JitContext::method_call_with_residual`]). The receiver guard
    /// becomes a branch, so this compile's body is only the fast arm.
    Residual(JitLabel),
}

///
/// What the admission test of a generic send hands to the call that
/// follows it (`AbstractState::generic_send_admit` /
/// `generic_send_call`).
///
pub(super) struct GenericSendAdmitted {
    using_fpr: UsingFpr,
    /// The call site's `runtime::GenericSendCache`, by address.
    cache: u64,
}

/// How a specialized `yield` binds its arguments when that is decided at
/// run time (`AsmInst::YieldArrayExpand`, `AsmInst::YieldExpandWindow`):
/// `yield x` into a block that takes a lone argument apart, and
/// `yield(x.., *xs)`, whose splat is the last argument and the only one.
/// `None` for any other site, and for a block that takes keywords.
///
/// A block, not a lambda literal given with `&` (`f(&->(a) { .. })`,
/// compiled as a method-style block): that one counts its arguments.
/// What a splat holds decides nothing for a block but which parameters
/// stay nil and what is dropped or left for the rest — except an Array
/// ending in a `ruby2_keywords` Hash, which the runtime has to look at,
/// and a lone argument of a block that takes one apart: one value in
/// `yield(*xs)`, or `x` before an empty splat.
///
/// *imm_scalar* is `yield_lone_arg`'s second answer.
pub(super) fn yield_fill(
    callsite: &CallSiteInfo,
    callee: &FuncInfo,
    imm_scalar: bool,
) -> Option<YieldFill> {
    if !callee.is_block_style()
        || !callee.no_keyword()
        || callee.forbid_keyword()
        || callee.ruby2_keywords()
        || callsite.kw_may_exists()
        || callsite.forwarding
        || callsite.block_arg.is_some()
        || callsite.pos_num == 0
    {
        return None;
    }
    let lead = callsite.pos_num - 1;
    let lone = (lead <= 1 && callee.single_arg_expand()).then_some(imm_scalar);
    if callsite.splat_pos() == [lead] {
        Some(YieldFill {
            splat: Some(lead),
            lone,
        })
    } else {
        (lead == 0 && lone.is_some()).then_some(YieldFill { splat: None, lone })
    }
}

///
/// Where `AsmInst::YieldArrayExpand` puts the values of *fill* in the
/// frame of *callee*. `None` when it can bind none of them in line: more
/// arguments before the splat than the parameters ahead of a rest, or
/// post parameters and no lone argument.
///
fn yield_frame_fill(callee: &FuncInfo, args: SlotId, fill: YieldFill) -> Option<YieldFrameFill> {
    let lead = fill.lead();
    let spread = (callee.post_num() == 0
        && (!callee.is_explicit_rest() || lead <= callee.reqopt_num()))
    .then(|| SpreadFill {
        req: callee.req_num(),
        reqopt: callee.reqopt_num(),
        rest: callee
            .rest_pos()
            .map(|p| (p as usize, callee.is_explicit_rest())),
    });
    if spread.is_none() && (lead != 0 || fill.lone.is_none()) {
        return None;
    }
    let (req, opt, post, _) = callee.apply_args(1);
    let value = req.chain(opt).chain(post).next();
    let post_start = callee.reqopt_num() + callee.is_rest() as usize;
    Some(YieldFrameFill {
        fill,
        args,
        spread,
        // A block that takes a lone argument apart has a positional
        // parameter; for any other, this is not read.
        value: value.unwrap_or(0),
        nil: (0..callee.req_num())
            .chain(post_start..post_start + callee.post_num())
            .filter(|i| Some(*i) != value)
            .collect(),
        unset: (callee.req_num()..callee.reqopt_num())
            .filter(|i| Some(*i) != value)
            .collect(),
        rest: callee.rest_pos().map(|p| p as usize),
    })
}

impl<'a> JitContext<'a> {
    ///
    /// Whether what `super` in the body being compiled calls, on a `self`
    /// of *recv_class*, depends on the frame that runs it, as far as it is
    /// known here: the run-time counterpart is `runtime::super_target`.
    ///
    pub(super) fn super_is_ambiguous(&self, recv_class: Option<ClassId>) -> bool {
        // The body being compiled *is* the method when it was
        // installed by `define_method` — `mother()` climbs past it to
        // the lexically enclosing method, which is registered nowhere
        // in the receiver's ancestry, so a compile-time resolution
        // from there always fails. That is exactly the frame-dependent
        // case: the super name follows the *called* name
        // (`runtime::method_position`), which only the frame knows.
        let self_fid = self.iseq().func_id();
        let mother_fid = self.store[self.iseq().mother().0].func_id();
        //
        // A Proc made a method may still be called as the block it is,
        // when `super` *is* the enclosing method's. The one compiled
        // body serves both, so it answers for neither.
        self.store.in_proc_method_body(self.iseq_id())
            || self.store[mother_fid].is_block_style()
            // A block whose `self` is an object without the method
            // (`runtime::check_super_site`).
            || (self_fid != mother_fid
                && recv_class
                    .is_some_and(|rc| !self.store.inherits_method_body(rc.into(), mother_fid)))
            || match (recv_class, self.store[mother_fid].name()) {
                (Some(rc), Some(name)) => {
                    self.store.super_occurrences(rc, mother_fid, name) > 1
                }
                _ => false,
            }
    }

    pub(super) fn method_call(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        cache: MethodCache,
    ) -> JitResult<CompileResult> {
        let callsite = &self.store[callid];
        // Stage-C loop adoption: an explicit `&blk` (or `(...)`
        // forwarding) hands a block whose lexical home may lie outside
        // this frame's state chain to a callee that can run it
        // generically — a store channel no compile-time widen hook
        // covers. No outer view adopts across such a site.
        if callsite.block_arg.is_some() || callsite.forwarding {
            self.set_outer_claim_barrier();
        }
        let recv_class = state.class(callsite.recv);
        // A frame-dependent `super` site (the method body occupies several
        // positions in the receiver's ancestor chain, or is a define_method
        // block whose super name follows the called name) cannot be resolved
        // to one target at compile time — and the VM never warms its inline
        // cache for such sites (see `runtime::find_method`). Plain-deopt to
        // the VM, which re-resolves per call; recompiling would never
        // stabilize.
        if callsite.name.is_none() && self.super_is_ambiguous(recv_class) {
            return Ok(CompileResult::Deopt);
        }
        // A site that has seen several classes and calls the one builtin on
        // all of them, by a name that hardly any class redefines (`nil?`,
        // `is_a?`, `respond_to?`, ..): ask only for that, not for the class.
        if recv_class.is_none() && self.native_target_call(state, ir, callid) {
            return Ok(CompileResult::Continue);
        }
        // A site the VM saw reaching several *different* targets: dispatch on
        // the receiver class instead of guarding it against the one class the
        // inline cache happens to hold (see `compile/pic.rs`). Only when the
        // class is not already proven — a proven class is monomorphic here
        // whatever the VM observed elsewhere.
        if recv_class.is_none() && self.compile_pic_call(state, ir, callid)? {
            return Ok(CompileResult::Continue);
        }
        let (recv_class, func_id, visibility) = if let Some(recv_class) = recv_class {
            // A lattice-proven class used as the dispatch key — the C→B
            // crossing, explicit by construction.
            let recv_class = CachedClass::from_class(recv_class);
            // A proven receiver class lets the compile-time lookup below
            // resolve a site the VM has *never run*. Doing so is what makes
            // a never-taken branch cost the branch that is taken: the
            // resolved call arrives at the join with its result in a stack
            // slot (`S`), so the meet against the hot edge's unboxed float
            // (`F`) falls to `decide_join`'s catch-all and boxes — the hot
            // path then reloads, guards and decodes a value that never left
            // its register. Hand the still-cold site to the same
            // recompile-once path an unproven receiver takes instead: the
            // block ends in a counter-gated deopt, the join keeps one
            // predecessor, and the site resolves for real on the recompile
            // its first ten executions ask for. A site that never executes
            // never pays for that, which is exactly the case this is for.
            // (A site whose cache is empty because its target is a
            // protected method has run: `ProtectedTarget`.)
            if matches!(cache, MethodCache::None) && callsite.protected_target().is_none() {
                return Ok(CompileResult::Recompile(RecompileReason::NotCached));
            }
            // the receiver class is known.
            if let Some((func_id, visibility)) = self.jit_check_call(recv_class, callsite.name) {
                (recv_class, func_id, visibility)
            } else if callsite.name.is_some() && recv_class != CachedClass::BOOL {
                // The class is known and it does not have the method: this
                // call is `method_missing`, now and until a definition
                // moves the class version. Asking for a recompile instead
                // never converged — the recompile re-resolves the same
                // missing name and asks again.
                //
                // `BOOL_CLASS` is not such a class: it is the shared
                // inline-cache identity of `true` and `false`, and a
                // lookup on it answers only while *both* resolve the name
                // to one method. `true.to_s` and `false.to_s` do not, so
                // its `None` means "ask per class", not "no such method".
                return self.compile_method_missing(state, ir, recv_class, callid);
            } else {
                return Ok(CompileResult::Recompile(RecompileReason::MethodNotFound));
            }
        } else {
            // here, recv_class is none.
            match cache {
                MethodCache::Cached(cache) => {
                    if cache.version != self.class_version() {
                        // the inline method cache is invalid.
                        let recv_class = cache.recv_class;
                        let (func_id, visibility) = if let Some(x) =
                            self.jit_check_call(recv_class, callsite.name)
                        {
                            x
                        } else {
                            return Ok(CompileResult::Recompile(RecompileReason::MethodNotFound));
                        };
                        (recv_class, func_id, visibility)
                    } else {
                        // The inline method cache is valid: the VM already
                        // enforced visibility when it warmed the cache (a
                        // private non-func-call call never caches successfully),
                        // so no compile-time visibility gate is needed here.
                        //
                        // The cache's target has run, or its call raised
                        // before the method was entered: its body is
                        // compiled either way (`runtime::find_method`).
                        // `ready` is here for the day that stops holding.
                        let Some(func_id) = self.ready(cache.func_id) else {
                            return Ok(CompileResult::Recompile(RecompileReason::NotCached));
                        };
                        (cache.recv_class, func_id, Visibility::Public)
                    }
                }
                // The VM resolved this call to `method_missing` and the cached
                // class version is still current, so compile the dispatch —
                // see `compile_method_missing`. A named call site only: a
                // `super` with no super method (`name.is_none()`) reads the
                // running method's name out of the frame, which is the VM's
                // job.
                MethodCache::MethodMissing {
                    recv_class,
                    version,
                } if version == self.class_version() && callsite.name.is_some() => {
                    return self.compile_method_missing(state, ir, recv_class, callid);
                }
                // A protected method called through a receiver is never in
                // the inline cache, whose key says nothing of the caller
                // (`ProtectedTarget`): the site names the receiver class
                // the interpreter last saw, and the call is resolved for
                // the class of `self` this unit is compiled for: protected
                // when that frame may make it, private when it may not
                // (`jit_check_method`), and then the site is the VM's
                // (`jit_visibility_blocks`, in `compile_method_call`).
                MethodCache::None
                    if let Some(target) = callsite.protected_target()
                        && let Some((func_id, visibility)) =
                            self.jit_check_call(target.recv, callsite.name)
                        && visibility != Visibility::Public =>
                {
                    (target.recv, func_id, visibility)
                }
                // No cache, or a stale method_missing cache (the resolution may
                // have changed): fall back to the recompile-once path, which
                // re-reads the cache after the VM warms it.
                _ => return Ok(CompileResult::Recompile(RecompileReason::NotCached)),
            }
        };
        // Feed the class of a single positional argument — when the abstract
        // state has *proven* it — to the inline generators. `array_index` and
        // the String `==`/`!=` constant folds gate on the argument class;
        // a generic call site (e.g. an explicit `a.[](i)` spelling) always
        // arrived here with `None` and fell back to a full non-inlined call
        // even when the argument was a known Fixnum. Restricted to simple
        // 1-positional-argument sites: the `[]=` inliner asserts `dst` is
        // absent, which only the specialized IndexAssign path guarantees.
        let arg_class = {
            let callsite = &self.store[callid];
            if callsite.is_simple() && callsite.pos_num == 1 {
                // A lattice-proven argument class, as a generator gate — the
                // C→B crossing.
                state.class(callsite.args).map(CachedClass::from_class)
            } else {
                None
            }
        };
        if let Some(outcome) = self.method_call_with_residual(
            state, ir, recv_class, arg_class, func_id, visibility, callid,
        )? {
            return Ok(outcome);
        }
        self.compile_method_call(
            state,
            ir,
            recv_class,
            arg_class,
            func_id,
            visibility,
            callid,
            RecvMissMode::Learn,
        )
    }

    ///
    /// Compile a call site that has seen several receiver classes, and one
    /// builtin that needs none of them (`BuiltinDef::any_receiver`: `nil?`,
    /// `is_a?`, `class`, ..; `respond_to?` of a literal name), without
    /// telling the classes apart. Answers whether it did.
    ///
    /// ```text
    ///         <class version guard>
    ///         an immediate                   -> ok     ; checked at compile time
    ///         its class calls the builtin    -> ok     ; one bit of the class
    ///         deopt
    ///   ok:   <the builtin's inline form>
    /// ```
    ///
    /// Such a site is megamorphic in what it is given and monomorphic in
    /// what it calls, and a dispatch on the class (the class-set guard, the
    /// PIC and the residual behind them, [`Self::residual_arm`]) answers a
    /// question nobody asked, at a cost that grows with the classes. All the
    /// inline form needs to know is that the receiver's class has not
    /// redefined the method, which the class itself says
    /// (`AsmInst::GuardNativeTarget`). And with no call left in any arm, the
    /// method around the site can be inlined without a frame.
    ///
    /// A receiver whose class does redefine it leaves by a recompiling exit
    /// that stamps the site (`RecompileReason::ImpureHelper`), and the site
    /// is compiled as a dispatch from then on; so is one where the VM has
    /// already seen another target.
    ///
    /// Which class defines what is read at run time, under the class version
    /// the bits carry. What is baked in is that the classes immediates have
    /// call the builtin, which is recorded for the class-version salvage.
    /// (`respond_to?` bakes in nothing: `AsmInst::RespondTo` looks up
    /// every class in the site's table.)
    ///
    fn native_target_call(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
    ) -> bool {
        let callsite = &self.store[callid];
        let Some(name) = callsite.name else {
            return false;
        };
        let pmc = &callsite.pmc;
        if !pmc.is_polymorphic()
            || callsite.block_fid.is_some()
            || !callsite.is_simple()
            || self.in_dispatch_arm()
            || state.pc().impure_helper()
            || !self.refinements().is_empty()
        {
            return false;
        }
        let Some(func_id) = pmc.entries().first().and_then(|entry| entry.fid) else {
            return false;
        };
        if !self.inline_arity_ok(func_id, callid) {
            return false;
        }
        if self.store.respond_to_fid() == Some(func_id) {
            return pmc.entries().iter().all(|e| e.fid == Some(func_id))
                && self.respond_to_any_class(state, ir, callid);
        }
        let store = self.store;
        let info = &store.inline_info;
        let Some(bit) = info.native_target_bit(name, func_id) else {
            return false;
        };
        let is_native = |fid: Option<FuncId>| {
            fid.is_some_and(|fid| info.native_target_bit(name, fid) == Some(bit))
        };
        if !pmc.entries().iter().all(|entry| is_native(entry.fid)) {
            return false;
        }
        let mut immediates = [None; ImmediateIsA::CLASSES.len()];
        for (class, target) in ImmediateIsA::CLASSES.into_iter().zip(&mut immediates) {
            match self.jit_check_call(CachedClass::from_class(class), Some(name)) {
                Some((fid, Visibility::Public)) if is_native(Some(fid)) => {
                    *target = Some((class, fid));
                }
                _ => return false,
            }
        }
        let recv = callsite.recv;
        let ir_save = ir.save();
        let state_save = state.clone();
        self.guard_class_version(state, ir, true);
        let using_fpr = state.get_using_fpr(ir);
        let deopt = self.pure_helper_miss(state, ir);
        state.load(ir, recv, GP::Rdi);
        ir.push(AsmInst::GuardNativeTarget {
            bit,
            using_fpr,
            deopt,
        });
        let generate = info.any_receiver_gen(func_id).unwrap();
        if !generate(state, ir, self, store, callid, None, None) {
            // An argument the inline form does not take.
            *state = state_save;
            ir.restore(ir_save);
            return false;
        }
        for (class, fid) in immediates.into_iter().flatten() {
            let class = CachedClass::from_class(class);
            self.assume_call(class, name, fid, Visibility::Public);
        }
        state.unset_side_effect_guard();
        true
    }

    /// The `respond_to?` half of [`Self::native_target_call`]: the answer
    /// for the receiver's class, from a table the site keeps.
    fn respond_to_any_class(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
    ) -> bool {
        let Some((name, include_all)) =
            crate::builtins::respond_to_question(state, self.store, callid)
        else {
            return false;
        };
        let CallSiteInfo { recv, dst, .. } = self.store[callid];
        let cache = self.store.respond_to_cache(callid, name, include_all);
        let using_fpr = state.get_using_fpr(ir);
        let deopt = self.pure_helper_miss(state, ir);
        state.load(ir, recv, GP::Rdi);
        ir.push(AsmInst::RespondTo {
            cache,
            name,
            include_all,
            using_fpr,
            deopt,
        });
        state.def_rax2acc(ir, dst);
        state.unset_side_effect_guard();
        true
    }

    ///
    /// Can *callid* take a generic send (`AsmInst::GenericSend`) as the
    /// residual arm of a receiver dispatch?
    ///
    /// No literal block (handing one out needs the outgoing-block treatment
    /// of the frame's locals, which the residual does not give). A named
    /// `(...)` forwarding site qualifies: the run-time binder is the VM's
    /// own (`vm_handle_arguments`), which reads the forwarded rest as an
    /// `Array` or resolves the lazy forwarding marker in its place, and
    /// [`Self::residual_arm`] has the rest and the `**kwrest` built
    /// when this frame took them over elided.
    ///
    /// A `super` site qualifies when written in the method body itself.
    /// Its target depends on the frame, not just the receiver, and the run
    /// time resolves it from the frame the way the VM does
    /// (`runtime::find_super` reads the current method and how it was
    /// entered), so that frame has to be the real one of the method whose
    /// `super` this is: a block's `super` resolves against its home method
    /// instead. The method must not take `(...)` either: a zsuper
    /// forwards its parameters, and there the rest may be a lazy marker.
    ///
    pub(super) fn generic_send_eligible(&self, callid: CallSiteId) -> bool {
        let callsite = &self.store[callid];
        if callsite.block_fid.is_some() {
            return false;
        }
        match callsite.name {
            Some(_) => true,
            None => {
                let iseq_id = self.iseq_id();
                self.store[iseq_id].mother().0 == iseq_id
                    && !self.store[self.func_id()].params().forwards()
            }
        }
    }

    ///
    /// *callid* is about to be lowered as a call whose arguments a run-time
    /// helper binds out of this frame's slots (a generic send, the
    /// `method_missing` helper), with no argument fill of its own: have
    /// every operand a real object.
    ///
    /// That matters for a `(...)` forwarding site in a trampoline
    /// specialized into its caller (`doc/arg_forwarding_jit.md`).
    /// `settle_virtual_args` leaves the forwarded rest to the fill, which
    /// routes the caller's window or builds the `Array` — and here there is
    /// no fill, so:
    ///
    /// - D1: an operand still elided (the rest handed over as the caller's
    ///   argument window, a `**kwrest` as its keyword window) is allocated;
    /// - K1: the caller must not skip building the rest and the `**kwrest`
    ///   on the strength of another consume having routed its keywords.
    ///
    fn settle_operands_for_runtime_binder(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
    ) {
        let callsite = &self.store[callid];
        if !callsite.forwarding {
            return;
        }
        if state.deferred_forward_info().is_some() {
            ir.set_kw_vetoed();
        }
        let positional = callsite.args..callsite.args + callsite.pos_num;
        let keywords = callsite.kw_pos..callsite.kw_pos + callsite.kw_len();
        for slot in positional.chain(keywords) {
            if state.virtual_at(slot).is_some() {
                self.materialize_virtual(state, ir, slot);
            }
        }
    }

    ///
    /// Before a call that is *not* specialized into this unit: if the
    /// call may run the enclosing method's block outside the unit, treat
    /// it as the generic `yield` it amounts to. A `super` passes that
    /// block on implicitly, and a block literal whose body reaches it
    /// (`Store::block_reaches_given_block` — a `yield`, an `&b` forward,
    /// or a nested literal doing either) hands it to whatever the callee
    /// is. Either way the block runs as a unit of its own, even when the
    /// method's own `yield` sites inlined it, and its stores land in its
    /// home frame — the method's caller, further up this chain — where
    /// the compiler cannot see them.
    ///
    /// Two things follow, both what the generic-`yield` lowering does
    /// (`TraceIr::Yield` in `compile.rs`). The home chain gives up its
    /// claims *now*, before anything compiled after this point reads
    /// them: an inlined `yield` later in this body computes with the
    /// home's constants, and `n = 0; m.traverse { |e| n += 1 }` with
    /// `traverse` doing `other { |e| yield e }` generically and then
    /// `yield self` inline read `n` as the constant 0 after the block
    /// had already counted to 2 out of the unit. And the frame takes the
    /// `generic_yield` mark, so the caller gives up what it kept across
    /// this call when the compile returns (the bet confirmation in
    /// `specialized_send`) and a loop around the call adopts no outer
    /// homes.
    ///
    /// [`Self::note_block_handler_escape`] is the same for an `&b`
    /// materialization in this frame.
    ///
    fn note_given_block_escape(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
    ) {
        let callsite = &self.store[callid];
        if callsite.name.is_none()
            || callsite
                .block_fid
                .is_some_and(|fid| self.store.block_reaches_given_block(fid))
        {
            self.note_block_handler_escape(state, ir);
        }
    }

    ///
    /// The ordinary call of the builtin *func_id* at *callid*, for a
    /// receiver proven to be of *recv_class* and a site with no block:
    /// what [`Self::compile_method_call`] ends in for such a callee,
    /// without its guards and inline attempts, for a dispatch that has
    /// made both already (`Self::cmp3_dispatch`).
    ///
    pub(super) fn builtin_call(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        func_id: FuncId,
        recv_class: CachedClass,
    ) {
        debug_assert!(matches!(self.store[func_id].kind, FuncKind::Builtin { .. }));
        debug_assert!(self.store[callid].block_fid.is_none());
        self.settle_virtual_args(state, ir, callid);
        let leaf = self
            .leaf_call(state, func_id, callid)
            .then(|| self.iseq_id());
        state.send(
            ir,
            &self.store,
            callid,
            func_id,
            func_id,
            Some(recv_class.id()),
            None,
            leaf,
        );
    }

    ///
    /// The enclosing method's block is about to run out of this unit:
    /// keep no claim about any frame it can store to.
    ///
    /// That is its own home chain, and the home chain of every block it
    /// reaches in turn (`JitContext::outgoing_block_homes`): a gathering
    /// block `each { |x| yield x }` handed on by a specialized
    /// `def each(&b) = @a.each(&b)` runs the block its method was given,
    /// whose home is that method's caller, two frames further up. Giving
    /// up the first home only left the second one's constants standing on
    /// this path, and a join further on wrote them over what the block
    /// had stored (#2786).
    ///
    pub(super) fn drop_claims_for_outgoing_block(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
    ) {
        let top = self.stack_frame_len() - 1;
        let homes: Vec<usize> = self
            .outgoing_block_homes()
            .into_iter()
            .filter_map(|pos| state.innermost_level().checked_sub(top - pos))
            .collect();
        if homes.is_empty() {
            state.unbox_to_S_for_outgoing_block(self, ir, None);
        }
        for home in homes {
            state.unbox_to_S_for_outgoing_block(self, ir, Some(home));
        }
    }

    ///
    /// The enclosing method's block leaves this unit here, for code that
    /// may run it where the compiler cannot see its stores: drop the
    /// claims on the frames it reaches and mark the frame as having
    /// yielded generically. See [`Self::note_given_block_escape`].
    ///
    pub(super) fn note_block_handler_escape(&mut self, state: &mut AbstractState, ir: &mut AsmIr) {
        self.drop_claims_for_outgoing_block(state, ir);
        self.set_generic_yield();
    }

    ///
    /// Compile a send whose receiver guard would otherwise deopt for good as
    /// a two-arm dispatch instead: the ordinary compile for *recv_class* (or
    /// its class-set guard) as the fast arm, and a generic send for every
    /// other receiver.
    ///
    /// ```text
    ///         br_class_ne recv, C -> residual    (or br_class_not_in)
    ///         <the ordinary compile for C>       ; specialized / inlined
    ///         br merge
    ///   residual:
    ///         <generic send>                     ; resolved at run time
    ///   merge:
    /// ```
    ///
    /// Only where the plain deopt is permanent: the VM has shown this site
    /// more than one receiver class (so `Learn` has nothing left to learn)
    /// and the polymorphic paths already tried at this compile — the PIC
    /// in `method_call`, the class-set guard — declined or cover only part
    /// of it. A deopt there is paid on every off-class call, and deep in a
    /// specialized chain it throws away the whole chain's frames; the
    /// residual keeps the hot class's arm exactly as it was and serves the
    /// rest the way the VM would, minus the bytecode decode.
    ///
    /// The fast arm is *not* a dispatch arm in the `in_dispatch_arm` sense:
    /// it may specialize, because nothing is emitted ahead of it that a
    /// failure would strand — any outcome but `Continue` rolls the whole
    /// attempt back (`ir.restore`) and the caller compiles the site the
    /// ordinary way. What the merge costs is precision: it is declared
    /// (`dst` an unknown `Value`), so a result the fast arm knew the type of
    /// is boxed there.
    ///
    /// `None` when the site does not qualify, with *state* and *ir*
    /// untouched.
    ///
    #[allow(clippy::too_many_arguments)]
    fn method_call_with_residual(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        recv_class: CachedClass,
        arg_class: Option<CachedClass>,
        func_id: FuncId,
        visibility: Visibility,
        callid: CallSiteId,
    ) -> JitResult<Option<CompileResult>> {
        let callsite = &self.store[callid];
        let recv = callsite.recv;
        // A capturing callee (`eval`) is kept out of the fast arm for the
        // reason the PIC drops it: its frame write-back inside the arm
        // (`unbox_to_S_for_outgoing_block`, a `C` becomes `S`) describes a
        // frame the declared merge does not share, and the bridge cannot
        // turn a value back into a constant.
        if state.class(recv) == Some(recv_class.id())
            || callsite.pmc.entries().len() < 2
            || self.in_dispatch_arm()
            || !self.generic_send_eligible(callid)
            || self.store[func_id].possibly_capture_without_block()
        {
            return Ok(None);
        }
        let CallSiteInfo {
            args,
            pos_num,
            kw_pos,
            block_arg,
            dst,
            ..
        } = *callsite;
        // Everything either arm reads out of this frame has to be at its
        // stack home before the split.
        let mut operands = Vec::with_capacity(pos_num + 2);
        operands.push(recv);
        operands.extend((0..pos_num).map(|i| args + i));
        operands.extend((0..callsite.kw_len()).map(|i| kw_pos + i));
        operands.extend(block_arg);

        let ir_save = ir.save();
        let state_save = state.clone();
        // The fast arm may specialize, and a specialized compile that gives
        // up (`CompileError`) unwinds through every nested frame it pushed
        // (`traceir_to_asmir` / `specialized_compile`), so the rollback
        // below finds the specialization stack as it left it. The
        // instruction-level proofs are the one piece of context a nested
        // compile clears rather than restores; keep this instruction's.
        let depth = self.stack_frame_len();
        let unfrozen_save = (self.unfrozen_slots.clone(), self.instr_unfrozen.clone());
        let spec_len = self.specialized_methods_len();
        let (entry, merge) = self.declare_merge(state, ir, &operands, dst);
        let residual = self.label();
        let mut fast = entry.clone();
        let outcome = self.compile_method_call(
            &mut fast,
            ir,
            recv_class,
            arg_class,
            func_id,
            visibility,
            callid,
            RecvMissMode::Residual(residual),
        );
        if !matches!(outcome, Ok(CompileResult::Continue)) {
            assert_eq!(
                self.stack_frame_len(),
                depth,
                "a rolled-back fast arm left frames on the specialization stack"
            );
            ir.restore(ir_save);
            self.specialized_methods_truncate(spec_len);
            *state = state_save;
            (self.unfrozen_slots, self.instr_unfrozen) = unfrozen_save;
            self.discard_cond_results();
            return Ok(None);
        }
        self.end_arm(fast, ir, &merge, true);
        ir.push(AsmInst::Label(residual));
        let mut rest = entry;
        // What the fast arm takes: its class, or the class set its guard
        // was just compiled with.
        let mut covered = self.store.set_guard_members(callid);
        covered.push(recv_class);
        self.residual_arm(
            &mut rest,
            ir,
            &merge,
            &covered,
            &[func_id],
            arg_class,
            callid,
        );
        self.end_arm(rest, ir, &merge, false);
        self.bind_merge(state, ir, merge);
        Ok(Some(CompileResult::Continue))
    }

    ///
    /// The residual of a receiver dispatch
    /// ([`Self::method_call_with_residual`], the PIC): a generic send,
    /// with an inline arm ahead of the call when the receivers that get
    /// here mostly resolve the name to one builtin whose generator needs
    /// no class.
    ///
    /// ```text
    ///   residual:
    ///         <admission test>                  ; target unresolvable -> deopt
    ///         br_target_ne F -> generic         ; the admitted target
    ///         <F's inline form, for any receiver>
    ///         br merge
    ///   generic:
    ///         <the call of the admitted target>
    /// ```
    ///
    /// A megamorphic site is rarely megamorphic in what it calls: `is_a?`,
    /// `nil?`, `class`, `frozen?` reach the one `Kernel` method from every
    /// class (96% of the generic sends across ruby-bench found the target
    /// of the send before them). The admission test resolves the target
    /// per class anyway and leaves it in a register, so one comparison
    /// with *F* proves at run time what a class guard proves in a fast
    /// arm — this receiver calls *F* here — with no class named. The
    /// generator then runs with no receiver class and no class set, and
    /// only one registered as answering for any receiver
    /// (`BuiltinDef::any_receiver`) is asked: a generator may otherwise
    /// take a class's guard for a proof of its representation (the Integer
    /// ones read a fixnum), which the comparison does not give.
    ///
    /// Which method is called needs no class version guard: the proof is
    /// made at run time, by the admission test, whose cache is keyed by
    /// the class version. A generator that bakes in something else emits
    /// the guard itself (`is_a?`: the answers of the classes immediates
    /// have, `Self::kind_of_any_class`).
    ///
    /// The target of the generic send is unknown here, and so is what it
    /// reaches. The admission test turns away a target that captures its
    /// caller directly (`Kernel#binding`, `eval`), but not one that gets
    /// there through a builtin that calls back by name:
    /// `x.send(:binding)`, `alias tag send`, `[x].map(&:binding)` — each
    /// anchors the Binding at the nearest Ruby frame, which is this one.
    /// So the generic send drops the frame's no-capture invariant: the
    /// result is homed through the LFP, and the capture guard after the
    /// call deopts if the frame was promoted to the heap, so the rest of
    /// the method runs against the heap copy — the one the Binding wrote
    /// — in the VM. (Without it, the compiled continuation read the
    /// abandoned stack copy: a `send`-aliased `tag` reaching `binding`
    /// answered `nil`.)
    ///
    /// *state* is the arm's entry state, and is left as the generic send
    /// leaves it, for the caller to close as the last arm.
    ///
    #[allow(clippy::too_many_arguments)]
    pub(super) fn residual_arm(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        merge: &DispatchMerge,
        // The classes the arms ahead of the residual take.
        covered: &[CachedClass],
        // Their targets, the likeliest for an unseen class first.
        arm_targets: &[FuncId],
        arg_class: Option<CachedClass>,
        callid: CallSiteId,
    ) {
        // The inline arm calls nothing, so it keeps the no-capture
        // invariant the generic send gives up below: its state is the
        // arm's entry state. (What is emitted between here and the arm —
        // the operands' write-back for the admission test — stores what
        // that state already says the slots hold; the two calls after the
        // `unset` emit nothing at a site `residual_inline_targets` takes.)
        let targets = self.residual_inline_targets(callid, covered, arm_targets);
        let arm = targets.map(|targets| (targets, state.clone()));
        state.unset_no_capture_guard(self);
        self.note_given_block_escape(state, ir, callid);
        self.settle_operands_for_runtime_binder(state, ir, callid);
        let cache = self.store.generic_send_cache(callid, self.self_class());
        let Some((targets, mut arm)) = arm else {
            state.generic_send(ir, self.store, callid, cache);
            return;
        };
        let generic = self.label();
        let target = targets[0];
        let admitted =
            state.generic_send_admit(ir, self.store, callid, cache, Some((targets, generic)));
        // The generator runs on the arm's own state, which is dropped if
        // it declines: no copy of the state is kept for that (a state is
        // the frame's every slot, and a residual is compiled at every
        // polymorphic site).
        let ir_save = ir.save();
        let store = self.store;
        let fired = self.with_arm(true, |this| {
            let f = store.inline_info.any_receiver_gen(target).unwrap();
            f(&mut arm, ir, this, store, callid, None, arg_class)
        });
        if fired {
            arm.unset_side_effect_guard();
            self.end_arm(arm, ir, merge, true);
        } else {
            // The generator declined this site (an argument its inline
            // form does not take). The admission test stays as emitted:
            // the receivers it kept for the arm fall into the call with
            // the others.
            ir.restore(ir_save);
            self.clear_cond_flags();
        }
        ir.push(AsmInst::Label(generic));
        state.generic_send_call(ir, self.store, callid, admitted);
    }

    ///
    /// The methods the inline arm of *callid*'s residual is compiled for
    /// ([`Self::residual_arm`]), if any: the first one being the method
    /// whose generator is run, the others registrations of the same
    /// native body, which the same inline form serves (`Kernel#nil?` and
    /// `NilClass#nil?`).
    ///
    /// The method is the one most of the residual's receivers resolve the
    /// name to, as far as the site has shown: the classes that went
    /// through its generic send in an earlier compile (the hit counts of
    /// its cache) and the ones the VM recorded (the PMC), leaving out
    /// those the arms ahead of the residual take now (*covered*). With
    /// nothing to go by, what those arms call (*arm_targets*): at a site
    /// that calls one method on every class, the rest calls it too.
    ///
    fn residual_inline_targets(
        &self,
        callid: CallSiteId,
        covered: &[CachedClass],
        arm_targets: &[FuncId],
    ) -> Option<Box<[FuncId]>> {
        let callsite = &self.store[callid];
        // A named call with plain positional arguments and no block: what
        // the generators take, and a site whose generic send needs no
        // preparation of its operands (`Self::residual_arm`).
        if callsite.name.is_none() || callsite.block_fid.is_some() || !callsite.is_simple() {
            return None;
        }
        let mut seen: Vec<(FuncId, u64)> = vec![];
        let observed = self
            .store
            .generic_send_targets(callid, self.self_class())
            .into_iter()
            .map(|(class, fid, hits)| (class, fid, hits as u64))
            .chain(
                callsite
                    .pmc
                    .entries()
                    .iter()
                    .filter_map(|e| Some((e.recv, e.fid?, e.count as u64))),
            );
        for (class, fid, count) in observed {
            if covered.contains(&class) {
                continue;
            }
            match seen.iter_mut().find(|(f, _)| *f == fid) {
                Some((_, n)) => *n += count,
                None => seen.push((fid, count)),
            }
        }
        seen.sort_by_key(|&(_, count)| std::cmp::Reverse(count));
        let candidates: Vec<FuncId> = seen
            .into_iter()
            .map(|(fid, _)| fid)
            .chain(arm_targets.iter().copied())
            .collect();
        let inline_info = &self.store.inline_info;
        let target = *candidates.iter().find(|&&fid| {
            inline_info.any_receiver_gen(fid).is_some() && self.inline_arity_ok(fid, callid)
        })?;
        let mut targets = vec![target];
        for fid in candidates {
            if !targets.contains(&fid)
                && targets.len() < RESIDUAL_INLINE_TARGETS
                && inline_info.same_any_receiver_body(target, fid)
            {
                targets.push(fid);
            }
        }
        Some(targets.into_boxed_slice())
    }

    ///
    /// `yield x` in a method compiled for a call site that passes `&:sym`
    /// (`JitStackFrame::given_symbol`): the call `x.sym`, guarded on the
    /// class *x* had the last time this site yielded to that symbol, with
    /// the ordinary yield as the residual for any other receiver.
    ///
    /// ```text
    ///         br_class_ne x, C -> residual
    ///         <the ordinary compile of x.sym for C>   ; inlined / specialized
    ///         br merge
    ///   residual:
    ///         <generic yield>                         ; `yield_symbol_proc1`
    ///   merge:
    /// ```
    ///
    /// The call is compiled through the site's [`SymbolTwin`], a call site
    /// carrying the name, so the target gets everything a written-out call
    /// gets, and the compile-time resolution is recorded under that name
    /// for the class-version repair like any other.
    ///
    /// What makes the two the same call: a Symbol block calls the *public*
    /// method of that name with no block and no refinements (a `&:sym`
    /// written where refinements are active is a Proc, not the Symbol this
    /// frame was compiled for), so the fast arm is only taken for a public
    /// target, in a body that has no refinements of its own to resolve the
    /// name under. Everything else — a private or protected or missing
    /// method, `method_missing` — is the residual's.
    ///
    /// `None` when the site does not qualify, with *state* and *ir*
    /// untouched.
    ///
    pub(super) fn symbol_yield(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        symbol: IdentId,
    ) -> JitResult<Option<CompileResult>> {
        let callsite = &self.store[callid];
        if !callsite.is_simple()
            || callsite.pos_num != 1
            || !self.refinements().is_empty()
            || self.in_dispatch_arm()
        {
            return Ok(None);
        }
        let Some(twin) = self.store.symbol_twin(callid, symbol) else {
            return Ok(None);
        };
        let (twin, seen) = (twin.twin, twin.class);
        let recv = callsite.args;
        let dst = callsite.dst;
        // An object still elided in the argument slot is the generic
        // yield's to build; a call would want it as its receiver.
        if state.virtual_at(recv).is_some() {
            return Ok(None);
        }
        // `true` and `false` share a guard only where they share the
        // method (`CachedClass::BOOL`); not worth telling apart here.
        let class = state.class(recv).unwrap_or(seen);
        if matches!(class, TRUE_CLASS | FALSE_CLASS | BOOL_CLASS) {
            return Ok(None);
        }
        let recv_class = CachedClass::from_class(class);
        let Some((func_id, visibility)) = self.jit_check_method(recv_class, symbol) else {
            return Ok(None);
        };
        if visibility != Visibility::Public || self.store[func_id].possibly_capture_without_block()
        {
            return Ok(None);
        }

        // As `method_call_with_residual`: any outcome of the fast arm but
        // `Continue` rolls the whole attempt back.
        let ir_save = ir.save();
        let state_save = state.clone();
        let depth = self.stack_frame_len();
        let unfrozen_save = (self.unfrozen_slots.clone(), self.instr_unfrozen.clone());
        let spec_len = self.specialized_methods_len();
        let (entry, merge) = self.declare_merge(state, ir, &[recv], dst);
        let residual = self.label();
        let mut fast = entry.clone();
        let outcome = self.compile_method_call(
            &mut fast,
            ir,
            recv_class,
            None,
            func_id,
            visibility,
            twin,
            RecvMissMode::Residual(residual),
        );
        if !matches!(outcome, Ok(CompileResult::Continue)) {
            assert_eq!(
                self.stack_frame_len(),
                depth,
                "a rolled-back fast arm left frames on the specialization stack"
            );
            ir.restore(ir_save);
            self.specialized_methods_truncate(spec_len);
            *state = state_save;
            (self.unfrozen_slots, self.instr_unfrozen) = unfrozen_save;
            self.discard_cond_results();
            return Ok(None);
        }
        self.end_arm(fast, ir, &merge, true);
        ir.push(AsmInst::Label(residual));
        let mut rest = entry;
        self.generic_yield(&mut rest, ir, callid);
        self.end_arm(rest, ir, &merge, false);
        self.bind_merge(state, ir, merge);
        Ok(Some(CompileResult::Continue))
    }

    ///
    /// The "polymorphic but single-target" test: collect the receiver
    /// classes the VM observed at this call site (its polymorphic method
    /// cache plus the current inline-cache class — the PMC alone can miss a
    /// pair the fixnum fast path stamped and never displaced), and answer
    /// the subset that re-resolves the called name to `func_id`. Resolution
    /// is re-computed per class with `jit_check_call` under the
    /// already-emitted class version guard; the FuncId the PMC recorded is
    /// deliberately not trusted (it may predate a redefinition).
    ///
    /// The set is a **subset**, not an all-or-nothing test: `GuardClassIn`
    /// deopts on any class outside the set, so leaving a class out is always
    /// sound and never worse than the single-class guard it replaces. Two
    /// kinds of class are dropped rather than disqualifying the whole site:
    ///
    /// - one that re-resolves elsewhere (or whose resolution's visibility
    ///   would block this call site) — it cannot share this body;
    /// - one whose share of the site's observations is below
    ///   `1 / PMC_SET_SHARE_DIVISOR` — a rare tail. Every member costs a
    ///   compare on the membership chain that the hot classes pay on every
    ///   dispatch, so a class that shows up once in a hundred misses is not
    ///   worth the width. `recv_class` is exempt: the rest of the compile is
    ///   arranged for it, so a set without it would deopt on the very class
    ///   it was compiled for.
    ///
    /// A megamorphic site therefore qualifies now (the overflow counts
    /// toward the denominator, so it makes the surviving ways look *less*
    /// dominant, and the unobserved fifth-and-later classes deopt as they
    /// always did) — the previous outright rejection left those sites with a
    /// single-class guard, which is the worst of both.
    ///
    /// The classes are ordered most-observed-first so the emitted
    /// membership chain tests the hottest class first. From the second
    /// compile of a site on, the members of the last one keep their places
    /// at the head, and the newcomers follow, chosen among the PMC's ways
    /// and the classes the site's generic send served
    /// (`Store::generic_send_hits`: real execution counts, and the only
    /// place a fifth-and-later class is known by name). A member is not
    /// chosen again by its share: nothing counts a class the guard lets
    /// through, so every member would look rare and the set would swing
    /// at each recompile.
    ///
    /// Restricted to **native (builtin) targets**: a shared FuncId is only
    /// a shared *implementation* for those. An ISeq target's JIT code is
    /// specialized on the receiver class (its internal `self` dispatch —
    /// `def g = f` resolving `f` per subclass — is baked in), an attr
    /// accessor's ivar slot is class-layout-dependent, and a Struct
    /// reader's slot index is per-class, so for all of them the set's
    /// members must not funnel into one compiled body.
    ///
    ///
    /// The recompile target a receiver-class-guard `Learn` exit uses for
    /// this compilation unit.
    ///
    /// Block ROOTs take the whole-recompile route like any other whole
    /// unit. They used to be excluded — an early recompile path rebuilt a
    /// block body under the method argument convention (#1127 records
    /// `Kernel#caller_locations`' block losing its argument) — but the
    /// compile pipeline has been iseq-driven and identical for the initial
    /// compile and the recompile since the abstract-state unification, and
    /// the exclusion had become the last permanent-deopt hole: a block
    /// compiled while a receiver was still `nil` (dewasm DOOM's terminal
    /// renderer compares `prev_row[cx] == key` — nil on the first frame,
    /// Integer forever after) failed its class guard on every later cell
    /// of every later frame, ~296k plain deopts per minute, with the VM
    /// interpreting the rest of each block invocation.
    ///
    pub(super) fn recv_miss_recompile_target(&self) -> Option<RecompileTarget> {
        match self.jit_type() {
            JitType::Specialized { idx, .. } => Some(RecompileTarget::Specialized(*idx)),
            _ => Some(RecompileTarget::Whole(self.position())),
        }
    }

    ///
    /// Does *callid* hand the builtin *func_id* a number of positional
    /// arguments it accepts (the bounds `runtime::args` enforces)? An
    /// inline generator stands in for the builtin's body and checks no
    /// count of its own, so where the builtin would raise ArgumentError
    /// it must not fire: the ordinary call raises (`[].empty?(1)`,
    /// `obj.class(1)`). A site with a splat, keywords or a block argument
    /// is left to the generators, which decline those.
    ///
    fn inline_arity_ok(&self, func_id: FuncId, callid: CallSiteId) -> bool {
        let callsite = &self.store[callid];
        if !callsite.is_simple() {
            return true;
        }
        let info = &self.store[func_id];
        let given = callsite.pos_num;
        given >= info.min_positional_args()
            && (given <= info.max_positional_args() || info.is_explicit_rest())
    }

    ///
    /// The side exit for an inline generator's guard on the class of its
    /// site's *argument* (`Hash#[]`'s key, say): a counter-gated
    /// `BecamePolymorphic` recompile of the enclosing unit rather than a
    /// plain deopt, for the same reason `guard_recv_class` heals — a site
    /// compiled before the program started feeding it a second class must
    /// not side-exit forever. The exit only recompiles once the VM has
    /// stamped the site's POLY byte, which an argument-class change does
    /// (`vm_save_binary_class` compares both operands), and the re-executed
    /// instruction records the new pair in the PMC, so the recompile sees
    /// the variance and the generator can take its class-independent path.
    ///
    pub(crate) fn arg_miss_deopt(&self, state: &AbstractState, ir: &mut AsmIr) -> AsmDeopt {
        match self.recv_miss_recompile_target() {
            Some(target) => {
                ir.new_recompile_deopt(state, RecompileReason::BecamePolymorphic, target)
            }
            None => ir.new_deopt(state),
        }
    }

    ///
    /// The observed receiver classes of *callid* that all resolve to
    /// *func_id*, when there are at least two of them worth a compare.
    ///
    /// The caller guards the set with one `GuardClassIn` instead of
    /// guarding the single class the inline cache happens to hold, so an
    /// off-class receiver costs a compare rather than a deopt.
    ///
    /// The target's `FuncKind` does not decide this. What a set guard
    /// gives up is the *proof* of a single receiver class, and everything
    /// downstream that needs that proof already asks for it:
    /// `same_target_set_guarded` turns off `inline_class_new`, the inline
    /// operator generators and the baked-in callee body, and
    /// `recv_class_proven` turns off the ivar-slot lowerings and callee
    /// specialization. This used to admit `FuncKind::Builtin` alone, which
    /// left every Ruby-defined shared target — a method in an included
    /// module, the common shape — deopting on each off-class receiver.
    ///
    /// What decides it is whether the proof was *worth* anything at this
    /// site, which is the one thing the list above does not say: declining
    /// a lowering is free, but declining to specialize the callee is not.
    /// So the one case held back is the target this site would specialize;
    /// see the comment on that test below for the measurements.
    ///
    fn pmc_same_target_classes(
        &mut self,
        callid: CallSiteId,
        recv_class: CachedClass,
        func_id: FuncId,
    ) -> Option<Box<[CachedClass]>> {
        // A target this site would *specialize* keeps its single-class
        // guard. The set guard is the better trade only when what it
        // replaces is a plain call: it buys one compare in place of a
        // deopt, but it gives up the proof of a receiver class, and with
        // it the callee body compiled for that class. Inlining the callee
        // for the class that dominates the traffic is worth more than
        // serving every class through the wrapper — even when the set
        // guard is doing its job. On `activerecord` the unrestricted form
        // removed 40% of the deopts (252,000 -> 151,190, recompiles
        // unchanged) and still ran 7% slower; declining here it is level,
        // and `psych-load` (-2%) and `lobsters` (-1%) keep their gains.
        //
        // `is_simple_call` is the gate `specializable` itself leads with,
        // so this declines exactly where specialization is possible and
        // nowhere else. The share the PMC reports cannot decide this
        // instead: it counts *misses*, not calls (see `pic_groups`), so
        // "does one class dominate" is not a question its numbers answer.
        if self.store[func_id].is_iseq().is_some() && self.store.is_simple_call(func_id, callid) {
            return None;
        }
        // The Bignum tag stays out of a membership set: the Integer
        // generators behind a set guard read an `Integer` member as a
        // fixnum, so a set holding both representations would hand them a
        // heap pointer. A Bignum receiver gets its own guard (a PIC arm, or
        // the single guard with a generic-send residual) instead.
        if recv_class.is(BIGNUM_CLASS) {
            return None;
        }
        let callsite = &self.store[callid];
        let name = callsite.name?;
        let pmc = &callsite.pmc;
        // The members of the last compile stay, ahead of the newcomers.
        // Nothing has counted them since: the PMC counts misses, and a
        // member does not miss.
        let mut candidates = self.store.set_guard_members(callid);
        // The newcomers are chosen by their share of what the site saw
        // *outside* those members: the PMC's observations, and the classes
        // the generic send of an earlier compile served, with how often.
        // A member's own counts are from before it was one, so they stay
        // out of both sides of the share.
        let mut classes: Vec<(CachedClass, u64)> = pmc
            .entries()
            .iter()
            .map(|e| (e.recv, e.count as u64))
            .collect();
        for (class, hits) in self.store.generic_send_hits(callid, self.self_class()) {
            match classes.iter_mut().find(|(c, _)| *c == class) {
                Some((_, count)) => *count += hits as u64,
                // A class past the PMC's four ways: this is the only
                // place it is known by name.
                None => classes.push((class, hits as u64)),
            }
        }
        classes.retain(|(c, _)| !candidates.contains(c));
        let observations = classes
            .iter()
            .fold(pmc.overflow() as u64, |acc, (_, count)| acc + *count);
        if !candidates.contains(&recv_class) && !classes.iter().any(|(c, _)| *c == recv_class) {
            classes.push((recv_class, 0));
        }
        if candidates.len() + classes.len() < 2 {
            // Monomorphic — the ordinary single-class guard is strictly
            // better (it refines the state for the inliners downstream).
            return None;
        }
        classes.sort_by_key(|(_, count)| std::cmp::Reverse(*count));
        for (class, count) in classes {
            if class != recv_class && count * (PMC_SET_SHARE_DIVISOR as u64) < observations {
                // A rare tail: not worth a compare on the hot path.
                continue;
            }
            candidates.push(class);
        }
        let mut set = Vec::with_capacity(candidates.len());
        for class in candidates {
            if class.is(BIGNUM_CLASS) {
                continue;
            }
            let Some((fid, visibility)) = self.jit_check_call(class, Some(name)) else {
                continue;
            };
            if fid != func_id || self.jit_visibility_blocks(callid, visibility) {
                continue;
            }
            set.push(class);
        }
        // `recv_class` resolved to `func_id` by construction, so it survives
        // the loop; guard the invariant anyway, because a set that omits it
        // would deopt on every receiver this compile was specialized for.
        if !set.contains(&recv_class) {
            return None;
        }
        while set.len() > SET_GUARD_MAX {
            // The tail goes first, the class this compile is arranged for
            // excepted.
            let last = set.len() - 1;
            let cut = if set[last] == recv_class { last - 1 } else { last };
            set.remove(cut);
        }
        if set.len() < 2 {
            return None;
        }
        self.store.remember_set_guard(callid, &set);
        Some(set.into_boxed_slice())
    }

    ///
    /// Compile TraceIr::MethodCall with inline method cache info.
    ///
    /// *visibility* is the resolved method's visibility, obtained together with
    /// *func_id* in the same method-table probe (see `jit_check_call`), so the
    /// visibility gate below costs no extra lookup.
    ///
    #[cfg_attr(target_arch = "aarch64", allow(unused_variables))]
    ///
    /// Compile a call site whose method does not exist: the `method_missing`
    /// dispatch.
    ///
    /// When `method_missing` is a method written in Ruby that takes the
    /// call's arguments as they stand ([`Self::missing_twin_target`]), this
    /// is an ordinary call of it, through the site's twin
    /// `method_missing(:name, ...)` (`CallSiteInfo::missing_twin`), with all
    /// an ordinary call gets: hint folding, frameless and framed
    /// specialization, the rest `Array` handed over unbuilt, the name a
    /// constant in the body. The nested call records `method_missing` as
    /// what it resolved, next to the entry pushed here for the name that is
    /// missing.
    ///
    /// Otherwise the dispatch is called the way the VM calls it,
    /// `runtime::invoke_method_missing`, in place: the frame is kept, where
    /// a deopt would leave the JIT and re-enter it once per call. Two guards
    /// make that sound, and both are already the ones an ordinary call
    /// emits: the class version (any definition retires the code) and the
    /// receiver class (another class may well have the method). The helper
    /// resolves `method_missing` itself, so nothing about *it* is baked in
    /// there.
    ///
    fn compile_method_missing(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        recv_class: CachedClass,
        callid: CallSiteId,
    ) -> JitResult<CompileResult> {
        let callsite = &self.store[callid];
        let (recv, dst, twin) = (callsite.recv, callsite.dst, callsite.missing_twin());
        // "No such method on this class" is a resolution like any other:
        // record it, so a definition of the name reaches this unit
        // (`Store::jit_method_changed`) and a salvage re-checks that it is
        // still missing.
        self.deps.inline_method_cache.push(InlineCacheEntry {
            recv_class,
            name: callsite.name,
            refinements: self.refinements(),
            func_id: None,
            super_of: self.super_of(callsite.name),
            visibility: None,
            caller: None,
        });

        if let Some(twin) = twin
            && let Some((func_id, visibility)) = self.missing_twin_target(recv_class, twin)
        {
            // The register the twin counts as its first argument is not
            // its own: an elided object there is not handed over.
            let not_ours = self.store[twin].args;
            if state.virtual_at(not_ours).is_some() {
                self.materialize_virtual(state, ir, not_ours);
            }
            return self.compile_method_call(
                state,
                ir,
                recv_class,
                None,
                func_id,
                visibility,
                twin,
                RecvMissMode::Plain,
            );
        }

        self.guard_class_version(state, ir, true);
        let deopt = ir.new_deopt(state);
        state.load(ir, recv, GP::Rdi);
        state.guard_class(ir, recv, GP::Rdi, recv_class, deopt);

        // A block literal handed to `method_missing` reaches this frame and
        // its lexical ancestors: every unboxed local is homed in its slot
        // first, as for any call that passes one. And `method_missing` may
        // turn it into a Proc (`def method_missing(*, &b)`), which moves
        // this frame to the heap in the middle of the call, so the
        // no-capture invariant is dropped: the result is homed through the
        // LFP and a capture guard follows the call (#1823).
        if self.store[callid].block_fid.is_some() {
            let home = state.innermost_level();
            state.unbox_to_S_for_outgoing_block(self, ir, Some(home));
            state.unset_no_capture_guard(self);
        }
        self.note_given_block_escape(state, ir, callid);

        // The helper reads the receiver, the arguments, the keywords and a
        // block argument out of this frame, so every one of them has to be
        // in its slot — and a real object (#1962).
        self.settle_operands_for_runtime_binder(state, ir, callid);
        let callsite = self.store[callid].clone();
        state.write_back_recv_and_callargs(ir, &callsite);
        let using_fpr = state.get_using_fpr(ir);
        let error = ir.new_error(state);
        ir.inline(move |r#gen, _, labels, _| {
            let error = &labels[error];
            r#gen.method_missing_call(recv, callid, using_fpr, error);
        });
        if state.no_capture_guard() {
            state.def_reg2acc(ir, GP::Rax, dst);
        } else {
            state.def_rax2acc_capturing(ir, dst);
        }
        state.capture_guard_after_call(ir, &self.store, dst);
        // `method_missing` runs arbitrary Ruby (it commonly defines the
        // missing method), so nothing cached survives it.
        state.unset_class_version_guard();
        state.unset_const_version_guard();
        state.unset_side_effect_guard();
        Ok(CompileResult::Continue)
    }

    ///
    /// The `method_missing` that answers the missing call *twin* stands for
    /// (`CallSiteInfo::missing_twin`), when the call of it can be compiled
    /// as an ordinary one: a method written in Ruby that binds the name and
    /// the arguments with no help from the runtime. The default one only
    /// raises, and is left to the runtime with the rest.
    ///
    fn missing_twin_target(
        &self,
        recv_class: CachedClass,
        twin: CallSiteId,
    ) -> Option<(FuncId, Visibility)> {
        // The default `method_missing` would have to be told the
        // refinements the name was looked up under.
        if !self.refinements().is_empty() {
            return None;
        }
        let (func_id, visibility) = self.jit_check_method(recv_class, IdentId::METHOD_MISSING)?;
        let callee = &self.store[func_id];
        (callee.is_iseq().is_some()
            && callee.is_not_block()
            && callee.req_num() >= 1
            && self.store.is_simple_call(func_id, twin))
        .then_some((func_id, visibility))
    }

    pub(super) fn compile_method_call(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        recv_class: CachedClass,
        arg_class: Option<CachedClass>,
        func_id: FuncId,
        visibility: Visibility,
        callid: CallSiteId,
        // What the receiver-class guard does on a miss — see
        // `RecvMissMode`.
        recv_miss: RecvMissMode,
    ) -> JitResult<CompileResult> {
        // A site with a block-form twin: the interpreter's inline cache
        // holds the form it runs there (`runtime::find_method`), where
        // everything below wants what the name resolves to — the native,
        // which the twin is then compiled for further down.
        let (func_id, visibility) = match self.store[callid].name {
            Some(name) if self.store[callid].block_form().is_some() => self
                .jit_check_method(recv_class, name)
                .unwrap_or((func_id, visibility)),
            _ => (func_id, visibility),
        };
        self.compile_method_call_as(
            state, ir, recv_class, arg_class, func_id, visibility, callid, recv_miss, None,
        )
    }

    ///
    /// [`Self::compile_method_call`], with the name *func_id* was resolved
    /// under when that is not the call site's own: the native a Ruby-defined
    /// builtin hands this call on to (`forward_target`). Such a native is
    /// private and is reached here on the builtin's behalf, so the
    /// visibility gate does not apply to it.
    ///
    fn compile_method_call_as(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        recv_class: CachedClass,
        arg_class: Option<CachedClass>,
        func_id: FuncId,
        visibility: Visibility,
        callid: CallSiteId,
        recv_miss: RecvMissMode,
        resolved_as: Option<IdentId>,
    ) -> JitResult<CompileResult> {
        // CRuby method visibility. This is the single dispatch choke point for
        // operators (`#[]`, `#[]=`, arithmetic / comparison / unary) and for
        // ordinary calls whose receiver class is known at compile time, so the
        // visibility gate lives here rather than in each caller. A private
        // method reached without a func-call receiver deopts to the VM, which
        // raises `NoMethodError` (a plain `obj[i]` / `obj + x` while an
        // explicit-`self` `self[i]` / `self + x` compiles inline).
        if resolved_as.is_none() && self.jit_visibility_blocks(callid, visibility) {
            return Ok(CompileResult::Deopt);
        }
        let callsite = &self.store[callid];
        let site_name = resolved_as.or(callsite.name);
        self.deps.inline_method_cache.push(InlineCacheEntry {
            recv_class,
            name: site_name,
            refinements: self.refinements(),
            func_id: Some(func_id),
            super_of: self.super_of(site_name),
            visibility: Self::site_visibility(site_name, visibility),
            caller: Some(self.self_class()),
        });

        // A builtin written in Ruby whose body, entered from this call
        // site, only hands the call on to its native half (`Array#sum`
        // without a block is `__sum(init)`): compile the call of the native.
        // The frame the builtin would run in is all it adds — 40 to 100
        // instructions, since a native that calls back or raises cannot be
        // called from a frameless body (issue #2618).
        //
        // The entry just pushed records that this site resolved its own
        // name to the builtin, `forward_target` records what the walk
        // assumed about `block_given?`, and the nested call pushes the
        // native under the name the builtin calls it by: redefining any of
        // the three moves the class version and fails the repair. A deopt
        // re-executes the call instruction in the interpreter, which runs
        // the builtin's Ruby body as written.
        if resolved_as.is_none()
            && let Some((name, target, visibility)) =
                self.forward_target(recv_class, func_id, callid)
        {
            return self.compile_method_call_as(
                state,
                ir,
                recv_class,
                arg_class,
                target,
                visibility,
                callid,
                recv_miss,
                Some(name),
            );
        }

        // `recv.send(:foo, ...)` with a literal method name: resolve the
        // name here and compile the direct call, instead of the runtime
        // name lookup `object_send_inline` emits (a class-version check, a
        // three-way inline-cache walk with its LRU reshuffle, and a frame
        // build — 97 instructions at the site, against 7 for the same call
        // written out). Everything past this point is then the ordinary
        // call path, so the target gets the ordinary treatment too:
        // specialization, ISeq-hint folding, the frameless expansions.
        //
        // Two things keep it sound. The entry just pushed records that
        // *this* site resolved `send` to the builtin, so redefining `send`
        // moves the class version and the repair asks that question again
        // (and re-resolution then fails to reach the builtin, so the
        // rewrite stops firing); and the recursive call pushes its own
        // entry for the resolved name, so redefining *that* is caught as
        // well. The twin call site carries `bypass_visibility`, which is
        // what lets a private target compile — that is what `send` is for,
        // and `public_send` is a different method with no twin.
        if self.store.is_object_send(func_id)
            // The receiver's class has to be *proven* for the resolution
            // below to be this receiver's. Inside a set-guarded dispatch
            // arm it is only known to be one of the arm's classes, and what
            // makes them one arm is that they agree on `send` — they say
            // nothing about what `:foo` resolves to.
            && !self.in_set_guarded_arm()
            // A site the VM has already seen take more than one receiver
            // class keeps the ordinary path: the class-set guard below
            // admits them all and the name lookup serves them all, where a
            // direct call would bake in one class's resolution and deopt
            // the rest.
            && !callsite.pmc.is_polymorphic()
            && let Some(direct) = callsite.send_direct().or_else(|| {
                // An observation alone is not a proof. The name must be a
                // constant here, e.g. a parameter of a specialized caller.
                if callsite.pos_num == 0 {
                    return None;
                }
                self.store
                    .send_twin(callid, state.is_symbol_literal(callsite.args)?)
            })
        {
            let name = self.store[direct].name.unwrap();
            // The literal bytecodegen read off the name argument must still
            // be what the slot holds. `is_symbol_literal` answers `None`
            // when the state has lost track of the constant (a merge, a
            // spill), which is no reason to decline — nothing but that
            // literal writes the slot — but a *disagreement* would mean
            // this is not the site bytecodegen saw, so leave it alone.
            if state
                .is_symbol_literal(callsite.args)
                .is_none_or(|n| n == name)
                && let Some((target, visibility)) = self.jit_check_method(recv_class, name)
            {
                if callsite.send_direct().is_none() {
                    // Alias/super lookup reads the original name slot when
                    // there is no syntactic literal on the bytecode site.
                    state.write_back_slots(ir, &[callsite.args]);
                }
                let arg_class = {
                    let direct = &self.store[direct];
                    if direct.is_simple() && direct.pos_num == 1 {
                        state.class(direct.args)
                    } else {
                        None
                    }
                };
                return self.compile_method_call(
                    state,
                    ir,
                    recv_class,
                    arg_class.map(CachedClass::from_class),
                    target,
                    visibility,
                    direct,
                    // The receiver guard the nested call emits is this
                    // site's only one, so the site keeps the miss policy it
                    // came in with. Under `Learn` a miss recompiles once —
                    // and the recompile reads the *original* site's PMC,
                    // which the VM filled while it ran the deopted `send`,
                    // so the second receiver class makes the test above
                    // decline and the site settles on the name lookup. The
                    // twin's own PMC stays empty (no bytecode executes it),
                    // which is why the ratchet has to live in that test
                    // rather than in `use_recompile`'s.
                    recv_miss,
                );
            }
        }

        // `recv.max { .. }` resolved to a native that has a block form:
        // compile the call of the form, a Ruby loop this block is
        // compiled into (`CallSiteInfo::block_form`). As with `send`
        // above, the entry just pushed records that the site resolved the
        // name to the native, and the recursive call pushes its own for
        // the form; and the same two tests keep it to a receiver whose
        // class is proven.
        if let Some(twin) = callsite.block_form()
            && !self.in_set_guarded_arm()
            && !callsite.pmc.is_polymorphic()
            && let Some(form) = self.store.block_form_of(func_id)
            && self.store[twin].name == Some(form)
            && let Some((target, visibility)) = self.jit_check_method(recv_class, form)
        {
            return self.compile_method_call(
                state, ir, recv_class, None, target, visibility, twin, recv_miss,
            );
        }

        // `send(name, ..)` with a name not known here: test the names the
        // site has been interpreted with (`compile_send_name_dispatch`).
        let name_dispatch = self.store.is_object_send(func_id)
            && !self.in_dispatch_arm()
            && !self.in_set_guarded_arm()
            && !callsite.pmc.is_polymorphic()
            && callsite.send_direct().is_none()
            && callsite.pos_num > 0
            && state.is_symbol_literal(callsite.args).is_none();
        if name_dispatch
            && let Some(res) = self.compile_send_name_dispatch(
                state, ir, recv_class, func_id, visibility, callid, recv_miss,
            )?
        {
            return Ok(res);
        }
        let callsite = &self.store[callid];
        let recv = callsite.recv;

        // A callee that can capture this frame with no block handed out:
        // `eval`, `binding`, `instance_eval` / `class_eval` with a string
        // (`Effect::EVAL` / `Effect::BINDING`). The capture moves this frame
        // — and, through the outer chain, its lexical ancestors — to the
        // heap in the middle of the call, so it gets the treatment a
        // literal block gets below: every unboxed local of those frames is
        // homed in its slot first (a `C` does not survive either: `eval`
        // can assign the local), and the no-capture invariant is dropped
        // before the call so the lowering's `immediate_evict` follows it
        // with a capture guard, which sends a promoted frame to the VM to
        // run the rest of the method against the heap copy. This used to
        // abort the whole unit instead, leaving every method that calls
        // `eval` once — and everything inlined around it — in the
        // interpreter for good.
        let captures_without_block = self.store[func_id].possibly_capture_without_block();
        if captures_without_block {
            let home = state.innermost_level();
            state.unbox_to_S_for_outgoing_block(self, ir, Some(home));
        }
        // A callee that turns its block into a Proc (a `BlockArg`
        // instruction: `def initialize(body, &block)`) promotes the block's
        // home frame — this one — when it runs. Called normally that is
        // covered: the write-back below homes the frame, `pop_frame`
        // reloads r14 from the heap copy, and the capture guard after the
        // call deopts. *Inlined* (specialized into this frame) it is not:
        // there is no `pop_frame`, so the rest of the caller would read
        // the stack tombstone through r14 while the Proc's `outer_lfp`
        // reads the heap copy, and the block-inlining bet below (the
        // compiler sees every store the block makes) is off once the
        // block escapes as a Proc. So such a callee is never specialized
        // and its block never inlined; the ordinary call is what remains.
        // (This too used to abort the whole unit.)
        let callee_forwards_block = self.store[func_id]
            .is_iseq()
            .is_some_and(|iseq| self.store[iseq].has_block_arg());
        // A call that passes a block hands the callee this frame, so every
        // unboxed local is homed in its slot first and its xmm handed back
        // — in every frame of the chain, since the block reaches them all
        // through its own outer chain. Each slot's `Guarded` survives: it
        // is a fact about the value in the slot, not about where the value
        // is kept.
        //
        // A `C` does not survive, and the reason is worth recording. `C`
        // says the slot need not be read at all, which holds only if the
        // compiler sees every write the block can make — i.e. only if the
        // block is compiled into this very unit. Three things have to be
        // true for that, and establishing them here is not enough:
        //
        //  * The callee's `yield`s must inline. That is decided inside the
        //    callee's own compile, not at this call site.
        //  * The callee's compiled body must be the only thing that runs.
        //    A deopt-able side exit means execution can leave it for the
        //    VM, which runs the rest of the callee — the block included —
        //    with nothing telling us the slot moved. #1140's `Range#each`
        //    stopped at a side exit before it ever reached its `yield`,
        //    while at runtime the block ran all thirty iterations and
        //    accumulated into the caller's `acc`.
        //  * The bridge must be able to carry the claim across a merge in
        //    a frame *below* this one, which it cannot: see `bridge_at`.
        //
        // The first two are checkable after the fact (the callee's frame
        // knows whether it inlined every yield and whether it can deopt);
        // the third is the open one.
        if callsite.block_fid.is_some() {
            // Must agree with the specialization gate below: a site that
            // is already being specialized further up the stack is
            // called, not specialized (see `block_exempt`), so its block
            // is handed out, not inlined.
            let inlined_block = matches!(self.store[func_id].kind, FuncKind::ISeq(_))
                && !callee_forwards_block
                && !self.callsite_on_specialization_stack(callid)
                && callsite
                    .block_fid
                    .and_then(|fid| self.store[fid].is_iseq())
                    .is_some()
                && !self.in_dispatch_arm()
                && state.no_capture_guard();
            if inlined_block {
                // A float literal the block accumulates into would stay
                // a kept `C` across the call, and the callee's loop head
                // would then join it with the block's store to a boxed
                // `S` — a box and an unbox per iteration. A *computed*
                // float in the same slot is carried in a spill home
                // instead (`Keep::Claims` below). Give the literal the
                // same start (doc/fixpoint_engine_plan.md §5.4).
                if state.has_flonum_literal_local()
                    && let Some(block) = callsite.block_fid.and_then(|fid| self.store[fid].is_iseq())
                {
                    for slot in self.block_float_accumulators(block) {
                        state.float_literal_to_F(ir, slot);
                    }
                }
                let iseq_id = self.iseq_id();
                let no_deferral = self.no_deferral.clone();
                state.locals_unbox_to_S_keeping_claims(ir, |slot| {
                    no_deferral.refuses(iseq_id, slot)
                });
            } else {
                // The literal block handed out here is homed in the
                // current frame: it can reach that frame and its lexical
                // ancestors, and nothing else in the chain.
                let home = state.innermost_level();
                state.unbox_to_S_for_outgoing_block(self, ir, Some(home));
            }
        }

        // class version guard
        self.guard_class_version(state, ir, true);

        // receiver class guard
        //
        // When the class-set guard below is taken, the receiver's class is
        // NOT statically refined (it may be any member of the set), so the
        // generator is handed `None` and decides for itself whether it can
        // still emit.
        // A set-guarded dispatch arm has already emitted the membership test
        // that admitted this receiver, and every class it admits resolves to
        // `func_id`. Emitting a receiver guard here would be redundant at
        // best and — since only one of the arm's classes is `recv_class` —
        // would deopt the rest at worst.
        let mut same_target_set_guarded = self.in_set_guarded_arm();
        // The membership-guarded class set, kept for the inline-generator
        // dispatch below: a generator whose answer is uniform over the
        // whole set can fold even though no single class is proven.
        let mut set_for_gens: Option<Box<[CachedClass]>> = None;
        // A compile-time heap-constant receiver of the right class needs no
        // runtime guard — its class is a static fact (`M64 - x` reaching the
        // direct-call residual: the Integer guard is a fixnum-tag test a
        // bignum can never pass). But it gets no representation refinement
        // either (a bignum constant is Integer without being a fixnum), so
        // for everything downstream it must look like the set-guarded case:
        // class known, nothing proven untagged, generators decline or
        // handle `None`, the ordinary builtin call carries boxed Values.
        let mut recv_const_unrefined = false;
        if !same_target_set_guarded
            && state.class(recv) != Some(recv_class.id())
            && state.is_const_of_class(recv, recv_class.id())
        {
            same_target_set_guarded = true;
            recv_const_unrefined = true;
        }
        if !same_target_set_guarded && state.class(recv) != Some(recv_class.id()) {
            if recv_miss != RecvMissMode::PartB
                // The set is of classes that agree on the site's own name;
                // a forwarded native was resolved for `recv_class` alone.
                && resolved_as.is_none()
                && let Some(classes) = self.pmc_same_target_classes(callid, recv_class, func_id)
            {
                // The site is polymorphic, but every receiver class the VM
                // observed (PMC ∪ the inline cache) re-resolves — at compile
                // time, `jit_check_call` per class, never the PMC's stored
                // FuncId — to this very `func_id` (`Kernel#nil?`-,
                // `Kernel#is_a?`-style sites). One membership guard over the
                // observed set replaces the single-class guard that deopted
                // on every off-class receiver; an unobserved class still
                // deopts, and a redefinition recompiles via the class
                // version guard above.
                //
                // Every member of the set reaches the cached `func_id`
                // through this body, so every member needs its own
                // inline-cache record. `update_inline_cache` re-asks the
                // resolution question once per recorded entry when the
                // class version moves; a member missing from the map would
                // let a redefinition of *that* class pass the repair
                // untouched, and the body would keep calling the target it
                // resolved at compile time. Only `recv_class` was recorded
                // above, so add the rest.
                //
                for &class in classes.iter() {
                    if class != recv_class {
                        // The member's own: a subclass may re-scope the
                        // method it inherits.
                        let visibility = self.jit_check_call(class, callsite.name).and_then(
                            |(_, visibility)| Self::site_visibility(callsite.name, visibility),
                        );
                        self.deps.inline_method_cache.push(InlineCacheEntry {
                            recv_class: class,
                            name: callsite.name,
                            refinements: self.refinements(),
                            func_id: Some(func_id),
                            super_of: self.super_of(callsite.name),
                            visibility,
                            caller: Some(self.self_class()),
                        });
                    }
                }
                // What the membership guard proves, reflected on the
                // lattice: a {NilClass, c} set — the shape of the
                // `Kernel#nil?`-style sites this path exists for — folds
                // to `NilOr(c)`, so a following branch can recover `c`.
                // State-only; the deopt snapshot above is taken first.
                let set_proof = Guarded::from_cached_set(&classes);
                set_for_gens = Some(classes.clone());
                if let RecvMissMode::Residual(residual) = recv_miss {
                    state.load(ir, recv, GP::Rdi);
                    ir.push(AsmInst::BrClassNotIn(GP::Rdi, classes, residual));
                } else {
                    let deopt = ir.new_deopt(state);
                    state.load(ir, recv, GP::Rdi);
                    ir.push(AsmInst::GuardClassIn(GP::Rdi, classes, deopt));
                }
                state.refine_S_guarded(recv, set_proof);
                same_target_set_guarded = true;
            } else {
                let use_recompile = match recv_miss {
                    RecvMissMode::PartB => true,
                    // While the PMC holds fewer than two classes the site has
                    // never had a shot at the polymorphic paths (both the
                    // class-set guard above and the PIC in `method_call` need
                    // two observed classes), so a miss is new information:
                    // recompile once the counter drains — the VM re-execution
                    // behind each deopt feeds the PMC (`find_method`'s slow
                    // path), so the fresh compile sees the variance. With two
                    // or more classes already recorded, those paths were tried
                    // at *this* compile and declined; a recompile would
                    // reproduce this very body, so deopt plainly (ratchet —
                    // no recompile-per-N-misses livelock).
                    // A miss that splits one class by representation is a
                    // class change too: `guard_class` for `Integer` is a
                    // Fixnum-immediate tag test, and the VM's method cache
                    // records a heap Integer under `BIGNUM_CLASS`, so the
                    // first Bignum receiver lands in the PMC as a second
                    // entry and the recompile gives it an arm of its own.
                    // (Before the VM told the two apart, the PMC stayed at
                    // one `Integer` entry, the ratchet never engaged, and
                    // `ActiveModel::Type::Integer#out_of_range?`, which
                    // compares against `1 << 63`, recompiled 8,756 times
                    // over 40 activerecord iterations; `Integer` sites were
                    // then excluded here and deopted forever instead.)
                    RecvMissMode::Learn => self.store[callid].pmc.entries().len() < 2,
                    RecvMissMode::Plain | RecvMissMode::Residual(_) => false,
                };
                if let RecvMissMode::Residual(residual) = recv_miss {
                    // Reaching the fast arm *is* the proof, as for a PIC arm.
                    state.load(ir, recv, GP::Rdi);
                    if state.guard_class_state(recv, recv_class) {
                        ir.push(AsmInst::BrClassNe(GP::Rdi, recv_class, residual));
                    }
                } else {
                    let deopt = if let Some(target) = use_recompile
                        .then(|| self.recv_miss_recompile_target())
                        .flatten()
                    {
                        ir.new_recompile_deopt(state, RecompileReason::BecamePolymorphic, target)
                    } else {
                        ir.new_deopt(state)
                    };
                    state.load(ir, recv, GP::Rdi);
                    state.guard_class(ir, recv, GP::Rdi, recv_class, deopt);
                }
            }
        }
        // A Bignum-tagged receiver (`BIGNUM_CLASS`): the guard above proved
        // a heap Integer, which the abstract state cannot record (see
        // `guard_class_state`), and a PIC arm for the tag is entered as a
        // set-guarded arm for the same reason. Downstream it is a receiver
        // of known class and unproven representation, exactly a heap
        // constant's case: the Integer generators read the receiver as a
        // fixnum and must not fire, and the call bakes in no JIT body.
        if recv_class.is(BIGNUM_CLASS) {
            same_target_set_guarded = true;
            recv_const_unrefined = true;
        }

        if callsite.block_fid.is_none()
            && self.inline_arity_ok(func_id, callid)
            && let Some(info) = self.store.inline_info.get_inline(func_id)
        {
            match info {
                // The generator is handed the receiver class only when the
                // site proved one: behind the class-set guard (or a
                // multi-class dispatch arm) it gets `None` and decides for
                // itself, which is how `nil?` / `frozen?` / `__id__` /
                // `object_id` keep firing there while a generator that needs
                // the class declines to the ordinary call.
                InlineFuncInfo::InlineGen(f) => {
                    // Not behind a const-receiver guard skip: the Integer
                    // generators load the receiver raw on the strength of
                    // the caller's guard (a set guard's INTEGER member is
                    // the same fixnum-tag test, so `None` there is safe) —
                    // a skipped guard for a heap constant proves no
                    // representation, so they must not fire (`999…9[0]`
                    // would shift the bignum's pointer bits); fall through
                    // to the ordinary builtin call instead.
                    if !recv_const_unrefined {
                        let proven = (!same_target_set_guarded).then_some(recv_class);
                        if set_for_gens.is_some() {
                            self.set_same_target_classes(set_for_gens.take());
                        }
                        let fired = self.inline_asm(state, ir, f, callid, proven, arg_class);
                        self.set_same_target_classes(None);
                        if fired {
                            state.unset_side_effect_guard();
                            return Ok(CompileResult::Continue);
                        }
                    }
                }
                // The operator generators still take a definite receiver
                // class, so behind the set guard they fall through to the
                // ordinary (set-guarded) builtin call.
                _ if same_target_set_guarded => {}
                // Explicit-send spelling of a numeric operator (`1.+(2)`,
                // `a.==(b)`): fire the binary generator in Value mode. The
                // class-version and receiver guards were emitted above; the
                // generator's own operand handling emits no duplicates (its
                // guard decisions are state-driven, and the receiver's class
                // was just refined). The generators emit pure register /
                // xmm code — no C call — so no guard invalidation is needed.
                // Explicit-send spelling of a numeric unary operator
                // (`1.-@`, `x.~`): same generator, guards already emitted.
                InlineFuncInfo::InlineGenUnary(f) => {
                    if self.inline_asm_unary(state, ir, f, callid, recv_class) {
                        return Ok(CompileResult::Continue);
                    }
                    // Declined: fall through to the ordinary builtin call.
                }
                InlineFuncInfo::InlineGenBinary(f) => {
                    if self.in_dispatch_arm()
                        && matches!(arg_class, Some(CachedClass::INTEGER | CachedClass::FLOAT))
                        && self.guarded_numeric_dispatch(
                            state, ir, f, callid, func_id, recv_class, arg_class,
                        )
                    {
                        return Ok(CompileResult::Continue);
                    }
                    if let BinaryInlineOutcome::Done =
                        self.inline_asm_binary(state, ir, f, callid, recv_class, arg_class)
                    {
                        return Ok(CompileResult::Continue);
                    }
                    // `<=>` with an argument of unproven class: the inline
                    // form for the likely class, with the ordinary call
                    // behind it for the rest.
                    if arg_class.is_none()
                        && self.cmp3_dispatch(state, ir, f, callid, func_id, recv_class)
                    {
                        return Ok(CompileResult::Continue);
                    }
                    // Declined: fall through to the ordinary builtin call.
                }
                // A constant operand that is neither a Fixnum nor a Float
                // (`x ** nil`, `Math.sqrt(10**30)`) has no FP load: there is
                // nothing to guard and deopt on, as there is for a slot of
                // unknown type. The ordinary builtin call converts or
                // raises (issue #1997).
                InlineFuncInfo::CFunc_F_F(_) | InlineFuncInfo::CFunc_FF_F(_)
                    if state.is_C_non_f64(callsite.args) => {}
                InlineFuncInfo::CFunc_F_F(f) => {
                    let CallSiteInfo { args, dst, .. } = *callsite;
                    if let Some(args) = state.coerce_C_f64(args) {
                        let res = unsafe { f(args) };
                        if match dst {
                            Some(dst) => state.def_C_float(dst, res),
                            None => true,
                        } {
                            return Ok(CompileResult::Continue);
                        }
                    }
                    if let Some(dst) = dst {
                        let src = state.load_fpr(ir, args);
                        state.pin_fpr(src);
                        state.discard(dst);
                        let using_fpr = state.get_using_fpr(ir);
                        let dst = state.def_F(dst);
                        state.unpin_fpr(src);
                        ir.push(AsmInst::CFunc_F_F {
                            f: *f,
                            src,
                            dst,
                            using_fpr,
                        });
                    }
                    return Ok(CompileResult::Continue);
                }
                InlineFuncInfo::CFunc_FF_F(f) => {
                    let CallSiteInfo {
                        recv, args, dst, ..
                    } = *callsite;
                    if let Some((lhs, rhs)) = state.check_binary_C_f64(recv, args) {
                        let res = f(lhs, rhs);
                        if match dst {
                            Some(dst) => state.def_C_float(dst, res),
                            None => true,
                        } {
                            return Ok(CompileResult::Continue);
                        }
                    }
                    if let Some(dst) = dst {
                        // Pin lhs across rhs load and dst alloc; otherwise the
                        // allocator can pick lhs's fpr as spill victim and the
                        // consuming CFunc gets aliased operands. Same for rhs
                        // across the dst alloc.
                        let lhs = state.load_fpr(ir, recv);
                        state.pin_fpr(lhs);
                        let rhs = state.load_fpr(ir, args);
                        state.pin_fpr(rhs);
                        state.discard(dst);
                        let using_fpr = state.get_using_fpr(ir);
                        let dst = state.def_F(dst);
                        state.unpin_fpr(rhs);
                        state.unpin_fpr(lhs);
                        ir.push(AsmInst::CFunc_FF_F {
                            f: *f,
                            lhs,
                            rhs,
                            dst,
                            using_fpr,
                        });
                    }
                    return Ok(CompileResult::Continue);
                }
            }
        }

        //
        // generate JIT code for a cached method call.
        //
        // ### in
        // - rdi: receiver: Value
        //
        // ### out
        // - rax: return value: Value
        //
        let CallSiteInfo {
            args,
            pos_num,
            dst,
            block_fid,
            ..
        } = *callsite;
        // A *legal* Ruby program can call an attr/Struct accessor with
        // extra arguments, keywords, a splat, or a block (raising
        // ArgumentError — or ignoring the block — at runtime). The inline
        // lowerings assert the plain shape, so such a site calls the
        // accessor's wrapper instead, which binds the arguments as the VM
        // does (found via ActiveRecord, whose method_missing machinery
        // probes attr_reader-named methods with arguments, and whose
        // `delegate`-made methods forward `(*args, **kw, &blk)` to attr
        // readers: those used to deopt on every call). Polymorphic sites
        // never get here with such a target: `pic_groups` drops it with
        // the same check.
        let accessor_inline = self.accessor_shape_ok(callid, func_id);
        // `Foo.new`: emit the whole construction here rather than call the
        // Ruby trampoline. Needs a *proven* receiver class — behind the
        // class-set guard the site only narrowed it to a set, and the
        // metaclass it would read is then not this receiver's.
        if !same_target_set_guarded
            && self.store.class_new_fid() == Some(func_id)
            && self.inline_class_new(state, ir, callid, recv_class)
        {
            state.unset_side_effect_guard();
            return Ok(CompileResult::Continue);
        }
        // Whether the receiver's class is *proven* to be `recv_class`, and
        // not merely narrowed to a set of classes that share this
        // `func_id`. Every lowering below that resolves an ivar slot
        // against `recv_class` needs the proof: two classes sharing one
        // method need not agree on where its ivars live, so a set-guarded
        // arm would read or write the first class's slot for all of them.
        // The lowerings that do not resolve anything class-specific (the
        // `Struct` accessors take their slot from the `FuncKind` itself)
        // are unaffected.
        let recv_class_proven = !same_target_set_guarded || state.class(recv) == Some(recv_class.id());
        // in this point, the receiver's class is guaranteed to be identical to cached_class.
        //
        // `fid` is the function the call enters; `bind_fid` the one whose
        // `FuncInfo` binds the arguments. They differ only for a
        // `define_method` proc-method (see the `FuncKind::Proc` arm).
        let (fid, outer_lfp, bind_fid) = match self.store[func_id].kind {
            FuncKind::AttrReader { ivar_name } if recv_class_proven && accessor_inline => {
                return Ok(self.attr_reader(state, ir, callid, recv_class, ivar_name));
            }
            FuncKind::AttrWriter { ivar_name } if recv_class_proven && accessor_inline => {
                return Ok(self.attr_writer(state, ir, callid, recv_class, ivar_name));
            }
            // Set-guarded: the ivar slot is not knowable here, so call the
            // accessor's wrapper, which looks the name up on the receiver's
            // own class. `pic_groups` keeps accessors out of folded arms so
            // this stays a cold corner rather than the common case. Also an
            // accessor called with an unusual argument shape (see above).
            FuncKind::AttrReader { .. } | FuncKind::AttrWriter { .. } => (func_id, None, func_id),
            FuncKind::StructReader { slot_index, inline } if accessor_inline => {
                return Ok(self.struct_slot_reader(state, ir, callid, slot_index, inline));
            }
            FuncKind::StructWriter { slot_index, inline } if accessor_inline => {
                return Ok(self.struct_slot_writer(state, ir, callid, slot_index, inline));
            }
            FuncKind::StructReader { .. } | FuncKind::StructWriter { .. } => {
                (func_id, None, func_id)
            }
            FuncKind::Builtin { .. } => (func_id, None, func_id),
            FuncKind::Proc(proc) => {
                // `Coverage`: the call of a covered `define_method` method
                // (the wrapper counts the calls that go through it).
                if let Some(addr) = self.store.coverage.bmethod_addr(func_id) {
                    ir.push(AsmInst::Cover(addr));
                }
                // A `define_method` proc-method. Its body is a real iseq,
                // so give a monomorphic site the same treatment as a plain
                // method — hint folding and specialization — with the two
                // bmethod extras at the frame: the definition-time outer
                // LFP (baked into `SetupMethodFrame`, exactly like the
                // generic path below and the wrapper) and the proc-method
                // meta bit (`Meta::as_proc_method`).
                //
                // The arguments are another matter. The block fid and the
                // entry (`func_id`) carry the same ParamsInfo, but not the
                // same binding rules: the body is still a block — it binds
                // loosely (surplus arguments dropped, missing ones `nil`)
                // and spreads a lone Array over several parameters — while
                // the method `define_method` made of it has a method's
                // strict arity and no auto-splat; that is the entry's
                // `Meta` (`set_method_style`). So the call may only be
                // specialized, or folded, when it is a simple call under
                // *both* readings: the entry's rules it out when the
                // arity is wrong (`o.q(1, 2)` for `{ |a| }` must raise),
                // the body's when the specialized binding — which runs on
                // the block fid (`from_caller`, `set_arguments`) — would
                // spread an Array (`o.n([1, 2])` for `{ |a, b = :b| }`
                // binds `a = [1, 2]`). Where both hold the two bindings
                // are the same stores. Everything else is called with the
                // entry as the binder (`bind_fid`), as the VM calls it
                // (#1961). Sites that pass a block stay generic: a block
                // flowing into a bmethod body meets `yield` resolution the
                // specialized compile does not model for proc-method
                // frames.
                let block_iseq = self.store[proc.func_id()].is_iseq();
                if let Some(iseq) = block_iseq
                    && !self.in_dispatch_arm()
                    && block_fid.is_none()
                    && callsite.block_arg.is_none()
                    && self.store.is_simple_call(func_id, callid)
                    && self.store.is_simple_call(proc.func_id(), callid)
                {
                    if self.store[proc.func_id()].no_keyword() && !callsite.kw_may_exists() {
                        // The same trivial-body folds as the ISeq arm: a
                        // body that returns a constant (or self) observes
                        // neither its outer environment nor its receiver,
                        // so eliding the call skips the bmethod frame
                        // setup entirely. Soundness rides on the site's
                        // class-version guard: re-`define_method` is a
                        // method (re)definition and bumps the version.
                        match self.store[iseq].hint {
                            ISeqHint::ConstReturn(v) => {
                                state.def_C(dst, v);
                                return Ok(CompileResult::Continue);
                            }
                            ISeqHint::SelfReturn => {
                                if let Some(dst) = dst {
                                    state.copy_slot(ir, callsite.recv, dst);
                                }
                                return Ok(CompileResult::Continue);
                            }
                            // The argument is in the caller's own slot, so
                            // the call is the copy. Only when the site
                            // passes it: a parameter the site leaves out
                            // is in no slot of the caller's, and that case
                            // must keep reading it from the real frame.
                            ISeqHint::ArgReturn(n) if callsite.pos_num > n => {
                                if let Some(dst) = dst {
                                    if state.virtual_at(callsite.args + n).is_some() {
                                        self.materialize_virtual(state, ir, callsite.args + n);
                                    }
                                    state.copy_slot(ir, callsite.args + n, dst);
                                }
                                return Ok(CompileResult::Continue);
                            }
                            ISeqHint::Normal | ISeqHint::ArgReturn(_) => {}
                        }
                    }
                    if recv_class_proven && self.specialize_level() < SPECIALIZE_DEPTH_LIMIT {
                        return self.specialized_iseq(
                            state,
                            ir,
                            callid,
                            recv_class,
                            proc.func_id(),
                            iseq,
                            true,
                            Some(proc.outer_lfp()),
                            false,
                        );
                    }
                }
                (proc.func_id(), proc.outer_lfp(), func_id)
            }
            FuncKind::ISeq(iseq) => {
                // Check ISeq hint for trivial methods. Only fold when the
                // call site's argument shape would actually dispatch
                // without raising; otherwise CRuby raises ArgumentError
                // and we must fall through to the normal path so the
                // runtime can do the same.
                //
                // `is_simple_call` covers positional arity, splats, and
                // the "callee has no kw + callsite passes kw" case, but
                // it does NOT validate keyword matching when the callee
                // accepts kwargs — required-kw-missing and unknown-kw
                // would silently fold otherwise. Restrict folding to the
                // "neither side touches kwargs" case to avoid that.
                let simple_fold = self.store.is_simple_call(func_id, callid)
                    && self.store[func_id].no_keyword()
                    && !callsite.kw_may_exists();
                // A `...`-forwarding call site never satisfies
                // `is_simple_call` (its splat and hash-splat disqualify it),
                // so the fold above never sees the
                // `o.__builtin_initialize__(...)` inside the Ruby
                // `Class#new` — i.e. the overwhelmingly common
                // `def initialize(x); end`. When the frame's forwarded `...`
                // rest is an elided object (`VirtualSrc::CallerSlots`) the
                // argument shape is a compile-time constant, which is all
                // the fold needs; see `forwarded_trivial_pos_num`.
                let forwarded_fold = !simple_fold
                    && self
                        .forwarded_trivial_pos_num(state, callsite)
                        .is_some_and(|n| {
                            let callee = &self.store[func_id];
                            callee.no_keyword()
                                && !callee.single_arg_expand()
                                && callee.positional_arity_ok(n)
                        });
                if simple_fold || forwarded_fold {
                    let folded = match self.store[iseq].hint {
                        ISeqHint::ConstReturn(v) => {
                            state.def_C(dst, v);
                            true
                        }
                        ISeqHint::SelfReturn => {
                            if let Some(dst) = dst {
                                state.copy_slot(ir, callsite.recv, dst);
                            }
                            true
                        }
                        // Reads the argument from this frame's slots, so it
                        // needs the plain shape: a `...` forward's
                        // positionals live in the caller's frame, not here.
                        ISeqHint::ArgReturn(n) if simple_fold && callsite.pos_num > n => {
                            if let Some(v) = callsite.lead_at(callsite.args + n) {
                                state.def_C(dst, v);
                            } else if let Some(dst) = dst {
                                // An elided argument is observed by the copy.
                                if state.virtual_at(callsite.args + n).is_some() {
                                    self.materialize_virtual(state, ir, callsite.args + n);
                                }
                                state.copy_slot(ir, callsite.args + n, dst);
                            }
                            true
                        }
                        ISeqHint::Normal | ISeqHint::ArgReturn(_) => false,
                    };
                    if folded {
                        // Call elided — the kept-unboxed locals were never
                        if forwarded_fold {
                            // Eliding the call *is* the forwarding consume:
                            // no one reads the rest `Array` (an elided
                            // object, dropped once the frame's reads of it
                            // are behind) nor the `**kwrest` Hash, so keep
                            // the caller-side kw skip on (K1). Deopt side
                            // exits still rebuild both.
                            ir.set_kw_routed();
                        }
                        return Ok(CompileResult::Continue);
                    }
                }
                // Frameless specialization (`compile/frameless_call.rs`),
                // tried for every small loop-free callee whatever its
                // arguments are: it is cheap enough to be worth it on the
                // call overhead alone. A callee that turns out to need a
                // frame rolls back and takes the gate below.
                //
                // Its size is not the framed budget's but its chain's
                // (`FRAMELESS_CHAIN_BUDGET`), and a callee already on the
                // specialization stack is not tried: a recursion can only
                // ever end in a call, which no frameless body may make, so
                // every level of it would be compiled only to be rolled
                // back.
                //
                // A loop-carrying callee is not tried here but below, only
                // where it would be specialized anyway: its body costs a
                // fixpoint per copy, and copying it into every call site
                // of a unit multiplied the compile of a unit that calls it
                // at a hundred sites (ruby-lsp's `Loader#load_nodes` and its
                // `load_varuint`) by ten.
                let callee_loops = self.store[iseq].bb_info.has_loop();
                // Set by a failed `try_frameless_iseq` below.
                self.frameless.watch = false;
                if recv_class_proven
                    && !callee_loops
                    && self.frameless_allowed_in_arm()
                    && !callee_forwards_block
                    && !self.iseq_on_specialization_stack(iseq)
                    && self.frameless_eligible(func_id, iseq, callid)
                    && let Some(res) =
                        self.try_frameless_iseq(state, ir, callid, recv_class, func_id, iseq)
                {
                    return Ok(res);
                }
                // Use `is_C_immediate` here, not `is_C`: heap-resident
                // `LinkMode::C` (e.g. class constants newly folded by
                // `load_constant`) would otherwise trigger specialization
                // of methods like `Array.new`, whose body contains a
                // polymorphic-on-`o` `__send__(:initialize, ...)`. The
                // JIT picks up the inline cache's currently-cached
                // receiver class, propagates it as `Guarded::Class(...)`
                // onto `o`, and the trailing `o` becomes
                // `ReturnValue::Class(...)` — overwriting the caller's
                // dst slot with the wrong class. See the
                // `attr_reader_in_different_class` regression for the
                // observable failure.
                // Always specialize calls to an argument-forwarding
                // method (`def f(...)`): forwarding bodies are thin
                // trampolines whose cost is dominated by the
                // re-parse / rest-array of the forwarded `...`, which
                // specialization (and D1) removes — so don't gate them
                // on the immediate-arg heuristic.
                let forwarding_callee = self.store[func_id].params().forwards();
                // An unboxed float argument is the other kind of thing
                // worth specializing for. The callee's entry binds the
                // parameter `Float` (`SlotState::new_method`), so its
                // first use needs no guard, and the value crosses the
                // call in a register in both directions
                // (`plan_float_args`, `JitStackFrame::float_return`)
                // instead of through `f64_to_val` and back. Without this
                // the gate is blind to exactly the code that would gain
                // most: a computed float is neither an immediate constant
                // nor a forwarded argument, so float-heavy call sites
                // never specialized at all.
                // A `*rest` or `**kwrest` callee, and an elided object
                // among the arguments, are the other things worth
                // specializing for: the callee's entry takes the object
                // over without its `Array` / `Hash` being built
                // (`doc/escape_analysis.md`).
                let specializable = self.store.is_simple_call(func_id, callid)
                    && (forwarding_callee
                        // The name `method_missing` is given is a constant.
                        || callsite.lead().is_some()
                        || self.store[func_id].is_rest()
                        || self.store[func_id].kw_rest().is_some()
                        || state.is_C_immediate(callsite.recv)
                        || (pos_num != 0
                            && (args..args + pos_num).any(|i| {
                                state.is_C_immediate(i)
                                    || state.is_fpr_resident(i)
                                    || state.virtual_at(i).is_some()
                            }))
                        // Literal keywords are parameters like any other
                        // (`LinkMode::from_caller` binds each one's mode
                        // into the callee's keyword slot): a constant or
                        // an unboxed float among them is as much worth
                        // specializing for as a positional one.
                        || (callsite.kw_len() != 0
                            && (callsite.kw_pos..callsite.kw_pos + callsite.kw_len()).any(
                                |i| state.is_C_immediate(i) || state.is_fpr_resident(i),
                            )));
                let iseq_block = block_fid.map(|fid| self.store[fid].is_iseq()).flatten();
                // The forwarded `initialize` inside the Ruby `Class#new`
                // (the privileged `recv.__builtin_initialize__(...)`
                // spelling, marked `bypass_visibility`): specialize the
                // callee for the statically-known allocated class even
                // though the forwarding splat keeps the call site
                // non-simple. Argument link-modes are NOT propagated
                // (`specializable` stays false, so `specialized_iseq`
                // uses `JitArgumentInfo::default()`); the arguments flow
                // through the same forwarded `set_arguments` (source-routed
                // from the caller's window when the trampoline's rest is an
                // elided object, `doc/escape_analysis.md` §6).
                // This turns construction into
                // allocate + direct `SpecializedCall` into an
                // initialize compiled for exactly that class.
                let forwarded_initialize = callsite.forwarding && callsite.bypass_visibility;

                // A forwarding hop does not spend the depth budget.
                //
                // The budget bounds how many callee frames one unit may
                // hold, because each one costs code. A forwarding
                // trampoline is the case where *not* inlining costs more:
                // its body is a single call, so it adds almost no code,
                // while leaving it out means the caller builds the rest
                // `Array` its `(...)` binds — only a specialized callee
                // takes it over elided (`LinkMode::from_caller`), a
                // generic `send` builds it. `Class#new` is
                // the case that matters: every `Foo.new` deeper in a call
                // tree than the budget reaches paid one `Array` per
                // construction, purely because of where it sat.
                //
                // Exempting both ends of the hop — a callee declared
                // `(...)`, and the privileged `__builtin_initialize__(...)`
                // forward inside `Class#new` — is what lets the whole
                // chain through; a partial exemption would be worse than
                // none (see `FORWARD_EXEMPT_RECURSION_CAP`).
                let forward_exempt = (forwarding_callee || forwarded_initialize)
                    && self.specialize_level() < FORWARD_EXEMPT_RECURSION_CAP;

                // A block literal at the call site is exempt from the
                // budget too, since specialized `yield` needs the callee
                // frame. That exemption has no depth of its own, so a
                // method that calls itself with a block (a tree walk's
                // `children.each { |c| c.traverse { |e| yield e } }`)
                // would re-enter its own specialization from inside the
                // block's compilation without end: every level of the
                // recursion is a new frame with a new block literal.
                // Refuse the exemption at a call site that is already
                // being specialized further up the stack, so the recursive
                // call is a plain call to the method's own entry. The
                // site, not the callee: a block-carrying call is allowed
                // to specialize a method that is already a frame of the
                // unit, since `[1].each { [2].each { } }` nests the same
                // method under itself through two different sites, must
                // keep inlining both blocks, and terminates; a chain of
                // specializations without end repeats a site, the program
                // having finitely many.
                let block_exempt =
                    iseq_block.is_some() && !self.callsite_on_specialization_stack(callid);

                // `recv.m(&:sym)` with the Symbol a compile-time constant
                // is worth the callee frame for the same reason: only a
                // callee compiled for this site knows what its `yield`
                // calls (`symbol_yield`). A Symbol written where
                // refinements are active is a Proc by now (`BlockCode`),
                // not this constant.
                // `recv.m(&b)` handing on the block this method was
                // given, when that block is a literal of the unit, is as
                // good as the literal written here
                // (`JitContext::passes_own_block`): the callee's `yield`
                // is specialized on it, and so is the `yield` of the
                // block it gathers its values with
                // (`def each(&b) = @a.each(&b)` under `Enumerable`).
                // The same refusal at a site already on the stack as for
                // a literal block, and for the same reason.
                //
                // Only for a callee of the core (`Array#each`,
                // `Hash#each`, `Integer#times`, …): those are the
                // iterators such a method delegates to, and their bodies
                // are small. A program's own chains of `m(&block)`
                // (a validation that hands its error block down through
                // five methods) stay under the budget like any other
                // call: exempt, each of them is compiled into every unit
                // that gives the first one a block (hexapdf spent
                // 400 M instructions more on compilation in a short
                // run).
                let forwarded_block = block_fid.is_none()
                    && self.store[func_id].meta().is_internal_builtin()
                    && !self.callsite_on_specialization_stack(callid)
                    && self.passes_own_block(self.stack_frame_len() - 1, callid)
                    && self
                        .current_method_given_block()
                        .is_some_and(|bi| self.store[bi.block_fid].is_iseq().is_some());

                let symbol_block = callsite
                    .block_arg
                    .and_then(|slot| state.is_symbol_literal(slot))
                    .filter(|_| {
                        block_fid.is_none() && !self.callsite_on_specialization_stack(callid)
                    });

                // A call without a block has nothing to gain from
                // re-entering a method that is already a frame of this
                // unit: that is recursion, and inlining `fib(n - 1)` into
                // `fib` one level only spends the budget on a copy of
                // the body that still has to call the method's own entry.
                // Such a callee is called, not specialized.
                let callee_in_unit = self.iseq_on_specialization_stack(iseq);

                // Method specialization (inlining a callee iseq) and block-
                // argument inlining (`iseq_block`, which drives specialized
                // `yield`) are both lowered on x86 and aarch64 now.
                // Inside a dispatch arm, specialization is off: the arm
                // cannot back out of a `CompileError`, and a `Cease` return
                // would leave it with no path to the merge.
                // A loop-free callee that could not be frameless here
                // only because of a branch side that runs rarely
                // (`watch_may_help`) is specialized framed, so that it
                // watches that side (`AsmInfo::watch_branches`).
                let watch =
                    std::mem::take(&mut self.frameless.watch) && !callee_loops && !callee_in_unit;
                if (((specializable || forwarded_initialize || watch)
                    && !callee_in_unit
                    && (forward_exempt || self.specialize_level() < SPECIALIZE_DEPTH_LIMIT))
                    || block_exempt
                    || forwarded_block
                    || symbol_block.is_some())
                    && !self.in_dispatch_arm()
                    && recv_class_proven
                    // See `callee_forwards_block` at the entry.
                    && !callee_forwards_block
                {
                    // The loop-carrying callee's frameless attempt (see the
                    // gate above).
                    if callee_loops
                        && !callee_in_unit
                        && self.frameless_eligible(func_id, iseq, callid)
                        && let Some(res) =
                            self.try_frameless_iseq(state, ir, callid, recv_class, func_id, iseq)
                    {
                        return Ok(res);
                    }
                    self.pending_given_symbol = symbol_block;
                    self.frameless.watch = watch;
                    let res = self.specialized_iseq(
                        state,
                        ir,
                        callid,
                        recv_class,
                        func_id,
                        iseq,
                        specializable,
                        None,
                        false,
                    );
                    // A replayed compile makes no frame to take them.
                    self.pending_given_symbol = None;
                    self.frameless.watch = false;
                    return res;
                }
                (func_id, None, func_id)
            }
        };

        if block_fid.is_some() || captures_without_block {
            state.unset_no_capture_guard(self);
        }
        self.note_given_block_escape(state, ir, callid);

        // Behind a class-set guard (or a multi-class dispatch arm) the
        // receiver is only narrowed to a set, so the call may not bake in
        // `recv_class`'s JIT body — hand `None` so the lowering dispatches
        // through the callee's wrapper (see `AsmInst::Call::recv_class`).
        let proven_recv_class = (!same_target_set_guarded).then_some(recv_class);
        // The generic call takes no elided argument (`doc/escape_analysis.md`).
        self.settle_virtual_args(state, ir, callid);
        let leaf = self.leaf_call(state, fid, callid).then(|| self.iseq_id());
        state.send(
            ir,
            &self.store,
            callid,
            fid,
            bind_fid,
            proven_recv_class.map(CachedClass::id),
            outer_lfp,
            leaf,
        );

        // `eval` and its family run arbitrary source against objects this
        // unit holds class facts about, and one of the things that source
        // can do is give an object its own singleton class (`def self.x`,
        // `instance_eval "def x"`). A class fact kept across such a call
        // would then fold `respond_to?` and resolve methods against the
        // object's *former* class — and salvage would keep that code, since
        // the former class's resolution did not change. What happened
        // inside is unknowable at compile time, so every heap object's class
        // fact is forgotten, in this frame and in every frame this one is
        // specialized into. (An in-unit `def obj.x` does the same at
        // `SingletonMethodDef`.)
        if captures_without_block {
            state.forget_heap_object_classes_all_frames();
        }

        Ok(CompileResult::Continue)
    }

    ///
    /// The statically-known positional-argument count of a `...`-forwarding
    /// call site, or `None` when the shape is not a compile-time constant.
    ///
    /// This is the trivial-method fold's (`ISeqHint`) entry for forwarding
    /// call sites, which `is_simple_call` rejects out of hand. It leans on
    /// the rest `Array` being an elided object (`VirtualSrc::CallerSlots`
    /// over the caller's positional window, which only a *pure forwarding
    /// trampoline* `def f(...) = g(...)` entered through a simple,
    /// splat-free call site gets — `LinkMode::from_caller`) and on the K1
    /// annotation (`forward_kw_deferral`), which only such a trampoline
    /// whose own caller passes no keywords and no `&blk` gets. So:
    ///
    /// * the forwarded positional count is exactly the caller's `pos_num`
    ///   (the object's `len` below), and
    /// * `f`'s `**kwrest` local is statically nil — the `...` forward's
    ///   hash-splat contributes no keywords, which is what lets the fold
    ///   ignore `kw_may_exists` (true here only because of that nil splat).
    ///
    /// The consuming site must therefore add no keyword of its own
    /// (`def f(...) = g(k: 1, ...)`) and no second hash-splat
    /// (`def f(...) = g(**h, ...)`), and its only splat must be the trailing
    /// `...` rest. The *callee*-side conditions (no keyword surface, arity
    /// binds without `ArgumentError`) are checked by the caller of this fn.
    ///
    fn forwarded_trivial_pos_num(
        &self,
        state: &AbstractState,
        callsite: &CallSiteInfo,
    ) -> Option<usize> {
        if !callsite.forwarding || callsite.pos_num == 0 {
            return None;
        }
        if callsite.splat_pos() != [callsite.pos_num - 1]
            || !callsite.kw_args().is_empty()
            || callsite.hash_splat_pos().len() != 1
        {
            return None;
        }
        let lead_num = callsite.pos_num - 1;
        state.deferred_forward_info()?;
        let Some(VirtualSrc::CallerSlots { len, .. }) = state.virtual_at(callsite.args + lead_num)
        else {
            return None;
        };
        Some(lead_num + len as usize)
    }

    ///
    /// How the specialized `yield` *callid* binds its argument when it
    /// passes one value to a block that auto-splats a lone argument
    /// (`FuncInfo::single_arg_expand`: `yield x` into `{ |a, b| .. }`).
    ///
    /// Whether `x` is expanded depends on `x` alone: an Array is, an
    /// object that answers `to_ary` is asked, and anything else is the
    /// block's first parameter. `Store::no_conversion` names the classes
    /// of that last kind, which is nearly every class but Array, so:
    ///
    /// - **`x`'s class is known** and never converts: the yield goes
    ///   through the site's scalar twin (`CallSiteInfo::yield_scalar`),
    ///   a simple call — the arguments are filled in line, the block can
    ///   run frameless, and it is compiled knowing its first parameter's
    ///   type and that the others are nil. Returns the twin.
    /// - **`x`'s class is not known** (an element of a collection): the
    ///   site keeps its own call site and `AsmInst::YieldArrayExpand`
    ///   decides at run time. The second answer is whether that lowering
    ///   may bind an immediate value (Integer, Float, Symbol, nil, true,
    ///   false) as a scalar without asking: none of the six classes
    ///   converts.
    ///
    /// Either answer rests on what those classes define today, so the
    /// facts are recorded for the class-version salvage and the guard is
    /// emitted here, ahead of the call sequence.
    ///
    pub(super) fn yield_lone_arg(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        block_fid: FuncId,
    ) -> (CallSiteId, bool) {
        let cs = &self.store[callid];
        let callee = &self.store[block_fid];
        if !callee.single_arg_expand() {
            return (callid, false);
        }
        if let Some(twin) = cs.yield_scalar()
            && let Some(class) = state.class(cs.args)
        {
            // The abstract state's class may be one of the synthetic
            // tags: BOOL for `true` or `false`, BIGNUM for a heap Integer.
            let classes: &[ClassId] = if class == BOOL_CLASS {
                &[TRUE_CLASS, FALSE_CLASS]
            } else if class == BIGNUM_CLASS {
                &[INTEGER_CLASS]
            } else {
                &[class]
            };
            if self.store.is_simple_call(block_fid, twin)
                && self.assume_no_conversion(classes, IdentId::TO_ARY)
            {
                self.guard_class_version(state, ir, true);
                return (twin, false);
            }
            return (callid, false);
        }
        // The shape `set_arguments` lowers as `YieldArrayExpand`.
        let imm_scalar = yield_fill(cs, callee, false).is_some_and(|fill| fill.lone.is_some())
            && self.assume_no_conversion(
                &[
                    INTEGER_CLASS,
                    FLOAT_CLASS,
                    SYMBOL_CLASS,
                    NIL_CLASS,
                    TRUE_CLASS,
                    FALSE_CLASS,
                ],
                IdentId::TO_ARY,
            );
        if imm_scalar {
            self.guard_class_version(state, ir, true);
        }
        (callid, imm_scalar)
    }

    ///
    /// Class version guard for JIT.
    ///
    /// Check the cached class version.
    /// If different, jump to `deopt`.
    ///
    /// ### destroy
    /// - rax
    ///
    pub(super) fn guard_class_version(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        with_recovery: bool,
    ) {
        if state.class_version_guard() {
            return;
        }
        let deopt = ir.new_deopt(state);
        match self.jit_type() {
            JitType::Specialized { idx, .. } => {
                ir.push(AsmInst::GuardClassVersionSpecialized { idx: *idx, deopt });
            }
            _ => {
                ir.push(AsmInst::GuardClassVersion {
                    position: self.position(),
                    with_recovery,
                    deopt,
                });
            }
        }
        state.set_class_version_guard();
    }

    ///
    /// ### in
    /// rdi: receiver: Value
    ///
    pub(super) fn compile_yield_specialized(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        block: &JitBlockInfo,
        iseq: ISeqId,
        // `yield_lone_arg`'s second answer.
        imm_scalar: bool,
    ) -> JitResult<CompileResult> {
        // A small loop-free block that never reaches its outer frame runs
        // without a frame of its own (`compile/frameless_call.rs`), as a
        // method callee of that shape does; the compile rolls back and
        // falls through to the framed yield when the body turns out to
        // need one.
        //
        // So does a block that takes its one argument apart (`yield x`
        // into `{ |a, b| .. }`) or is given the elements of a splat
        // (`yield(x, *xs)`): the expansion fills the
        // window instead of a frame, and leaves for the interpreter when
        // the value is one it cannot bind in line. A site that has left that way is
        // stamped (`RecompileReason::ImpureHelper`) and keeps the frame.
        let simple = frameless_call::yield_eligible(&self.store, block.block_fid, iseq, callid);
        let expand = (!simple && !state.pc().impure_helper() && {
            let cs = &self.store[callid];
            (cs.args..cs.args + cs.pos_num).all(|s| state.virtual_at(s).is_none())
        })
        .then(|| {
            let fid = block.block_fid;
            frameless_call::yield_expand_eligible(&self.store, fid, iseq, callid, imm_scalar)
        })
        .flatten();
        if (simple || expand.is_some())
            && let Some(res) = self.try_frameless_yield(state, ir, callid, block, iseq, expand)
        {
            self.note_frameless_yield(callid);
            return Ok(res);
        }
        let dst = self.store[callid].dst;
        let JitBlockInfo {
            block_fid: callee_fid,
            self_class,
            outer,
        } = block.add(1);
        let simple = self.store.is_simple_call(callee_fid, callid);
        let handover = {
            let cs = &self.store[callid];
            (simple
                && self.caller_slots_ok_yield(callee_fid)
                && (cs.args..cs.args + cs.pos_num).all(|s| state.virtual_at(s).is_none()))
            .then_some(SlotBase::SavedFp)
        };
        let args_info = if simple {
            let (modes, virtuals, ranges) = LinkMode::from_caller_yield(
                &self.store,
                callee_fid,
                callid,
                state,
                self_class,
                handover,
            );
            JitArgumentInfo::new(modes, virtuals, ranges)
        } else {
            JitArgumentInfo::default()
        };
        // No pre-convergence of the block's outer claims is needed here:
        // "this block may be entered again" is a real back edge of some
        // loop in the trace chain, and the chain-wide joins handle it.
        // A yield inside the compiling unit's own loop demotes the outer
        // `C`s at that loop's backedge join (`analyse_backedge_fixpoint`
        // joins every frame of the chain); straight-line repeated yields
        // thread the widen through the live chain from one to the next;
        // and a yield that re-enters through a loop *outside* the chain
        // can only be a generic yield, where the caller's
        // `forget_constants` bet-confirmation drops every claim. The old
        // `converge_block_entry` probe fixpoint approximated exactly
        // those joins from before the chain spanned the whole trace.
        // See the method-send site: this call can receive a stage-2
        // splice landing too (#1185).
        let splice_widen_mark = self.widen_log_mark();
        let SpecializedCompileResult {
            entry,
            return_state,
            kw_routed: _,
            kw_vetoed: _,
            had_deopt: _,
            generic_yield: _,
            spec_id,
            using_fpr: frozen_using_fpr,
            float_return,
            reads_header: _,
            reads_outer: _,
            entry_rdi: _,
            self_ivar_base: _,
            ret_unfrozen: _,
        } = {
            self.current_frame_mut().landing_sink = true;
            let compiled = self.compile_specialized_func(
                state,
                iseq,
                self_class,
                args_info,
                Some(outer),
                callid,
                false,
                false,
            );
            // See the method-send site: disarmed before the `?`.
            self.current_frame_mut().landing_sink = false;
            compiled?
        };
        // Stack check only: the specialized block body compiles its own
        // `InitMethod` entry poll, so no call-site GC poll is needed.
        state.check_stack(ir);
        // Pre-flush GP-pool snapshot for direct argument stores — see
        // `send`.
        let arg_hints = state.peek_gp_residents();
        // The save set was frozen when the callee's compile began (its
        // frame-chain offsets are laid out over it); the live set can only
        // have shrunk since, so saving the frozen set is sound and keeps
        // the offsets right. `get_using_fpr` still runs for its flushes.
        let live = state.get_using_fpr(ir);
        let using_fpr = frozen_using_fpr;
        debug_assert!(using_fpr.is_superset_of(&live), "{using_fpr:?} < {live:?}");
        // Stage 1': the resolve pass places write-through refreshes into
        // this site's save area by this record.
        self.record_call_site_fpr_save(spec_id, using_fpr);
        // stack pointer adjustment
        // -using_fpr.offset()
        ir.fpr_save_cont(using_fpr);
        ir.push(AsmInst::ContFramePc {
            call_site_pc: state.pc().as_ptr() as u64,
            window: None,
        });
        state.set_arguments(
            &self.store,
            ir,
            callid,
            callee_fid,
            Some(imm_scalar),
            handover.is_some(),
            false,
            &arg_hints,
            &[],
        );
        state.discard(dst);
        state.clear_above_next_sp();
        let error = ir.new_error(state);
        let evict = ir.new_evict();
        let meta = self.store[callee_fid].meta();
        ir.push(AsmInst::SetupYieldFrame { meta, outer });
        ir.push(AsmInst::SpecializedYield { entry, evict });
        state.chain_exit(ir, evict, using_fpr, dst);
        ir.fpr_restore_cont(using_fpr);
        ir.handle_error(error);
        self.emit_spliced_landing(ir, state, callid, splice_widen_mark);
        let res = state.def_rax2acc_return(ir, dst, return_state, float_return);
        state.immediate_evict(ir, &self.store, evict, dst);
        Ok(res)
    }

    ///
    /// Emit the host half of a stage-2 splice (#1185) for the specialized
    /// call just emitted, if a nested exit requested one.
    ///
    /// The exit tore the machine frames down to this call site and
    /// returned into it with its kind's marker in the return register;
    /// the `SplicedExitLanding` recognizes the marker and branches into
    /// this frame's shared `ensure` body — an ordinary side branch, so the
    /// merge at the body's entry block sees this path exactly as it sees
    /// the normal fall-through, and the `ensure`'s writes are modelled.
    ///
    /// The edge's state is this frame's state right after the call: the
    /// exit arrives through a `ret`, so the physical situation is the
    /// normal return's minus the value in the return register, which is
    /// not consumed until after this point.
    ///
    fn emit_spliced_landing(
        &mut self,
        ir: &mut AsmIr,
        state: &AbstractState,
        callid: CallSiteId,
        widen_mark: usize,
    ) {
        let Some((dest_bb, brk, mret)) = self.current_frame_mut().pending_splice_landing.take()
        else {
            return;
        };
        debug_assert!(state.peek_gp_residents().is_empty());
        let bc_pos = self.store[callid].bc_pos;
        let dest_sp = self.iseq().get_sp(self.iseq().bb_info[dest_bb].begin);
        // The resumed state is the *return* join's view: a claim the
        // callee gave up only on a non-returning path can survive into
        // it, and the spliced exit is exactly such a path. Re-apply every
        // widen the call reached, as the no-return-path resume does. This
        // is sound rather than merely conservative: a widen is caused by
        // a `StoreDynVar`, which writes the slot, so "unknown, read the
        // slot" is true at the landing.
        let widened = self.widened_outer_since(widen_mark);
        for (kind, wanted) in [
            (SplicedExitKind::Break, brk),
            (SplicedExitKind::MethodReturn, mret),
        ] {
            if !wanted {
                continue;
            }
            let dest = self.label();
            ir.push(AsmInst::SplicedExitLanding { kind, dest });
            let mut edge = state.clone();
            for &(pos, slot) in &widened {
                edge.invalidate_at(pos, slot);
            }
            // The call site's own capture guard is emitted after this
            // point (`immediate_evict`), so the state here does not yet
            // carry the invariant every instruction asserts. The splice
            // re-proves it on its own side instead: `defer_*_at` checks
            // the host frame's Meta — the same two bits
            // `branch_if_captured` tests — and degenerates to the generic
            // unwind when the callee promoted this frame to the heap, so
            // the edge is only ever taken with the frame still on the
            // stack.
            edge.set_lexical_no_capture_guard();
            // Enter the `ensure` body with the temp level its join expects.
            edge.set_next_sp(dest_sp);
            edge.clear_above_next_sp();
            // A temp the `ensure` body's entry keeps live may not be
            // defined yet at this branch: the call's own result slot
            // (`def_rax2acc_return` sits after this point) and every temp
            // the rest of the begin body would have written — a region
            // that is an *expression* (`def m; ..; ensure; ..; end` keeps
            // the body's value across the `ensure` to return it) holds
            // exactly such a slot. Leaving one void here would collapse it
            // at the merge and take the normal path's value with it.
            //
            // Claim the weakest truth instead: an unknown boxed `Value` in
            // its slot. It is true — the prologue nil-fills the frame, so
            // every slot holds a real `Value` — and on this path nothing
            // reads it: the region's `EnsureEnd` always delivers the
            // deferred exit through the teardown (the body cannot exit or
            // rescue its way to the continuation; `spliceable_ensure_region`
            // refuses such a body).
            for slot in SlotId(0)..dest_sp {
                if matches!(edge.mode(slot), LinkMode::V) {
                    edge.set_S(slot);
                }
            }
            self.new_side_branch(bc_pos, dest_bb, edge, dest, EdgeFacts::default());
        }
    }

    /// Whether `callid` has the canonical shape for `func_id` when the
    /// latter is an attr/Struct accessor — the precondition of the inline
    /// accessor lowerings below: exactly the accessor's positional arity,
    /// statically known (no splat), and no keywords or block. Non-accessor
    /// targets are always ok.
    pub(super) fn accessor_shape_ok(&self, callid: CallSiteId, func_id: FuncId) -> bool {
        let expected_pos = match self.store[func_id].kind {
            FuncKind::AttrReader { .. } | FuncKind::StructReader { .. } => 0,
            FuncKind::AttrWriter { .. } | FuncKind::StructWriter { .. } => 1,
            _ => return true,
        };
        let callsite = &self.store[callid];
        callsite.pos_num == expected_pos
            && callsite.splat_pos().is_empty()
            && !callsite.kw_may_exists()
            && callsite.block_fid.is_none()
            && callsite.block_arg.is_none()
    }

    fn attr_reader(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        recv_class: CachedClass,
        ivar_name: IdentId,
    ) -> CompileResult {
        let callsite = &self.store[callid];
        let CallSiteInfo {
            pos_num,
            dst,
            block_fid,
            recv,
            ..
        } = *callsite;
        assert_eq!(0, pos_num);
        assert!(!callsite.kw_may_exists());
        assert!(block_fid.is_none());
        assert!(callsite.block_arg.is_none());
        if recv_class.id().is_always_frozen() {
            if dst.is_some() {
                ir.lit2reg(Value::nil(), GP::READER_RESULT);
            }
        } else {
            let ivarid = if let Some(id) = self.store[recv_class.id()].get_ivarid(ivar_name) {
                id
            } else {
                return CompileResult::Recompile(RecompileReason::IvarIdNotFound);
            };
            let is_object_ty = self.store[recv_class.id()].is_object_ty_instance();
            let on_self = recv == SlotId::self_();
            let inline = is_object_ty && ivarid.is_inline();
            // Only this frame's self has its heap table sized by Preparation.
            // Use the direct @ivar load, including its cached base, type
            // dependencies and unset exit. A discarded read needs no table.
            if on_self && !inline {
                if let Some(dst) = dst {
                    self.load_ivar(state, ir, dst, recv_class.id(), ivarid);
                }
                self.restore_unfrozen(dst);
                return CompileResult::Continue;
            }
            state.load(ir, recv, GP::Rdi);
            state.discard(dst);
            // A slot whose every write wrote one value. A non-nil one is
            // folded only for an inline slot, where an unset slot reads
            // as 0 and can be told apart.
            let foldable = match crate::ivar_ty::ivar_ty(recv_class.id(), ivarid) {
                ty if ty.is_nil_only() => true,
                ty => inline && ty.const_value().is_some(),
            };
            // The receiver is this frame's `self`: a slot proven set needs
            // no unset check (`Invariants::self_ivars_set`).
            if dst.is_some()
                && foldable
                && let Some(v) = self.ivar_const(state, ir, recv_class.id(), ivarid)
            {
                if !v.is_nil() && !(on_self && state.self_ivar_set(ivarid)) {
                    // rdi still holds the receiver (a class-version
                    // re-check above clobbers rax only).
                    let deopt = ir.new_deopt(state);
                    ir.push(AsmInst::LoadIVarInline {
                        ivarid,
                        dst: GP::READER_RESULT,
                        nil_if_unset: false,
                    });
                    ir.push(AsmInst::IvarUnset {
                        reg: GP::READER_RESULT,
                        ivarid,
                        self_obj: false,
                        deopt,
                    });
                    if on_self {
                        state.set_self_ivar_set(ivarid);
                        self.note_unset_check(ivarid);
                    }
                }
                state.def_C(dst, v);
                self.restore_unfrozen(dst);
                return CompileResult::Continue;
            }
            if inline {
                let typed = if dst.is_some() {
                    self.ivar_ty_for_load(state, ir, recv_class.id(), ivarid)
                } else {
                    None
                };
                // The type check above may have re-guarded the class
                // version (rax only); rdi still holds the receiver.
                let non_nil = matches!(typed, Some((_, true)));
                let proven = non_nil && on_self && state.self_ivar_set(ivarid);
                let unset_deopt = (non_nil && !proven).then(|| ir.new_deopt(state));
                ir.push(AsmInst::LoadIVarInline {
                    ivarid,
                    dst: GP::READER_RESULT,
                    nil_if_unset: !non_nil,
                });
                if let Some(deopt) = unset_deopt {
                    ir.push(AsmInst::IvarUnset {
                        reg: GP::READER_RESULT,
                        ivarid,
                        self_obj: false,
                        deopt,
                    });
                    if on_self {
                        state.set_self_ivar_set(ivarid);
                        self.note_unset_check(ivarid);
                    }
                }
                if let Some((g, _)) = typed {
                    state.def_reg2acc_guarded(ir, GP::READER_RESULT, dst, g);
                    self.restore_unfrozen(dst);
                    return CompileResult::Continue;
                }
            } else {
                ir.push(AsmInst::LoadIVarHeap {
                    ivarid,
                    is_object_ty,
                    self_: false,
                    dst: GP::READER_RESULT,
                });
            }
        }
        state.def_reg2acc(ir, GP::READER_RESULT, dst);
        // ④-b: the inlined reader is pure loads — transparent.
        self.restore_unfrozen(dst);
        CompileResult::Continue
    }

    fn attr_writer(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        recv_class: CachedClass,
        ivar_name: IdentId,
    ) -> CompileResult {
        let callsite = &self.store[callid];
        let CallSiteInfo {
            args,
            pos_num,
            dst,
            block_fid,
            recv,
            ..
        } = *callsite;
        assert_eq!(1, pos_num);
        assert!(!callsite.kw_may_exists());
        assert!(block_fid.is_none());
        let ivarid = if let Some(id) = self.store[recv_class.id()].get_ivarid(ivar_name) {
            id
        } else {
            return CompileResult::Recompile(RecompileReason::IvarIdNotFound);
        };
        state.load(ir, recv, GP::Rdi);
        // ④-b: skip the frozen guard when an earlier ivar store on this
        // straight-line path already proved this receiver slot unfrozen.
        // A hidden slot is written on a frozen object too (see
        // `TraceIr::StoreIvar`): no guard, and nothing proven.
        let hidden = ivar_name.is_hidden_ivar();
        let unfrozen = self.instr_unfrozen_contains(recv);
        if !unfrozen && !hidden {
            let deopt = ir.new_deopt(state);
            ir.guard_frozen(deopt);
        }
        // A provably-immediate stored value needs no GC write barrier.
        let wb = !state.is_guarded_immediate(args);
        state.load(ir, args, GP::Rax);
        let src = GP::Rax;
        self.ivar_ty_check(state, ir, recv_class.id(), ivarid, args, src);
        let is_object_ty = self.store[recv_class.id()].is_object_ty_instance();
        let using_fpr = state.get_using_fpr(ir);
        if is_object_ty && ivarid.is_inline() {
            ir.push(AsmInst::StoreIVarInline { src, ivarid, wb })
        } else {
            ir.push(AsmInst::StoreIVarHeap {
                src,
                ivarid,
                using_fpr,
                is_object_ty,
                wb,
            });
        }
        state.def_rax2acc(ir, dst);
        state.unset_side_effect_guard();
        // The inlined writer runs no Ruby code (the heap-table grow path
        // is a Rust call), so the other proofs survive and the receiver is
        // now proven unfrozen — unless the call's dst redefined that very
        // slot with the stored value.
        self.restore_unfrozen(dst);
        if dst != Some(recv) && (unfrozen || !hidden) {
            self.prove_unfrozen(recv);
        }
        if recv == SlotId::self_() {
            state.set_self_ivar_set(ivarid);
        }
        CompileResult::Continue
    }

    ///
    /// Frame-free `Foo.new`.
    ///
    /// `Class#new` is a Ruby trampoline (`builtins/class.rb`):
    /// `o = __builtin_allocate__; o.__builtin_initialize__(...); o`. Both
    /// halves already compile away *inside* that trampoline — the
    /// allocation to an inline free-list pop (`emit_class_allocate`), the
    /// `initialize` to nothing at all when its body is trivial
    /// (`ISeqHint`). What is left is the
    /// trampoline's own frame: a class-version guard, a stack-overflow
    /// check, ~10 stores of frame setup and a `call`/`ret`, to run code
    /// that is a dozen instructions. This emits the same two halves as the
    /// *caller's* instructions instead, so an argument-less construction
    /// costs exactly the allocation.
    ///
    /// The trampoline also costs an `Array` per construction. Its `(...)`
    /// binds the arguments into a rest parameter, and that rest `Array` is
    /// elided only when the trampoline is specialized for the call and the
    /// forward routes it straight back out again — which needs the
    /// trampoline *inlined* into this
    /// compilation unit, i.e. a specialization-depth budget a deeply
    /// nested caller has already spent. So the very same construction loop
    /// allocated one empty `Array` per object, or none, depending on how
    /// far from the top of its unit it happened to sit (measured at 4x on
    /// ruby-bench's `string_malloc_pressure`). Emitting the construction
    /// here takes the trampoline out of the picture entirely: the site's
    /// own positionals bind straight into `initialize`, at any depth.
    ///
    /// Two plans, both of which emit the construction with no call at
    /// all:
    ///
    /// * a trivial `initialize` body (`ISeqHint::ConstReturn` /
    ///   `SelfReturn`) — nothing but the allocation is emitted. This is
    ///   every class that does not define one, since
    ///   `BasicObject#initialize` is an empty Ruby body;
    /// * a small loop-free `initialize` body — compiled as a frameless
    ///   callee of this site, in a window of this frame
    ///   (`compile/frameless_call.rs`), through the site's `initialize`
    ///   twin (`CallSiteInfo::class_new_init`).
    ///
    /// Anything else — a native `initialize` (`String`, `Hash`), a body
    /// that needs a frame — is left to the Ruby `Class#new`, which the
    /// forwarding-hop exemption specializes into this unit anyway (so its
    /// `(...)` still binds without a rest `Array`). Emitting that case as
    /// a direct call to `initialize` here was measured at 4-13 % on the
    /// shapes it covered, but it is a second implementation of `new`
    /// carrying its own receiver-override plumbing and its own backtrace
    /// shape; the Ruby definition stays the single authority instead.
    ///
    /// Declines (⇒ the ordinary specialized call *through* the
    /// trampoline) unless:
    ///
    /// * the site hands its arguments over as plain positionals, with no
    ///   block and no keywords — the trampoline's `(...)` forward is
    ///   transparent only when there is nothing to re-shape;
    /// * the receiver is (provably, see the identity guard) the attached
    ///   class object;
    /// * `initialize` is an ISeq that binds those positionals without
    ///   `ArgumentError`, and either folds away or compiles frameless.
    ///
    /// The allocator need *not* be the stock one: a class with its own
    /// `alloc_func` (String, Array, Hash, …) keeps the runtime call
    /// `Class#allocate` would have made — `emit_class_allocate` with no
    /// inline payload — and still sheds the trampoline.
    ///
    /// Soundness rides on the site's class-version guard (emitted before
    /// this point): defining `new`, `initialize`, or an `allocate` anywhere
    /// bumps the version and this code is re-validated or discarded.
    ///
    fn inline_class_new(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        recv_class: CachedClass,
    ) -> bool {
        let callsite = &self.store[callid];
        if callsite.block_fid.is_some()
            || callsite.block_arg.is_some()
            || !callsite.is_simple()
            || callsite.kw_may_exists()
        {
            return false;
        }
        let CallSiteInfo {
            recv,
            dst,
            args,
            pos_num,
            ..
        } = *callsite;

        // The receiver of `Class#new` is a class object, so its class is
        // that class's singleton (metaclass); unwrap to the attached class,
        // which is the one being instantiated.
        let mut self_module = self.store[recv_class.id()].get_module();
        if let Some(origin) = self_module.is_singleton() {
            self_module = origin.as_class();
        }
        let class_id = self_module.id();
        // `Class.new` (a fresh class) and instantiating a singleton class
        // are not this shape at all.
        if class_id == CLASS_CLASS || self.store[class_id].get_module().is_singleton().is_some() {
            return false;
        }
        let Some(alloc_func) = self.store[class_id].alloc_func() else {
            return false;
        };
        // How the allocation itself is emitted — the same choice
        // `gen_class_allocate_inline` makes for a bare `Foo.allocate`,
        // including its two pure-optimization gates (an object whose ivars
        // overflow the inline slots, a Struct whose members do, both keep
        // the call because the allocator pre-sizes a heap buffer for them).
        // A class with its own `alloc_func` (Array, Hash, String, …) builds
        // a payload this cannot write and so keeps the runtime call; that
        // still leaves the construction one call instead of a call plus the
        // trampoline frame, which is the whole point below.
        let stock_object = crate::default_alloc_func as AllocFunc;
        let inline_alloc = if std::ptr::fn_addr_eq(alloc_func, stock_object) {
            (self.store[class_id].ivar_len() <= OBJECT_INLINE_IVAR).then_some(InlineAlloc::Object)
        } else if std::ptr::fn_addr_eq(alloc_func, crate::struct_alloc_func as AllocFunc) {
            let len = crate::struct_members_len(&self.store, class_id);
            (len <= STRUCT_INLINE_SLOTS).then_some(InlineAlloc::Struct(len as u16))
        } else {
            None
        };

        // Resolve `initialize` for the allocated class. `new` reaches it
        // through the privileged spelling, so its `private` visibility is
        // not a gate here.
        let init_fid = self
            .store
            .lookup_method(
                class_id,
                IdentId::INITIALIZE,
                RefinementSetId::EMPTY,
                self.class_version(),
            )
            .and_then(|e| e.func_id())
            .and_then(|fid| self.ready(fid));
        let Some(init_fid) = init_fid else {
            return false;
        };
        // Decide the whole plan before emitting anything: both legs are
        // all-or-nothing.
        enum InitPlan {
            /// A trivial body: nothing to emit at all.
            Fold,
            /// The constructor compiled as a frameless callee of this site,
            /// through its `initialize` twin (`CallSiteInfo::class_new_init`).
            Frameless(CallSiteId, ISeqId),
            /// The native `Struct#initialize` of a positional struct: the
            /// arguments are stored straight into the first slots (the
            /// allocation already set every slot to nil). `true` when the
            /// slots are inline in the object.
            StructSlots(bool),
        }

        // Both legs consume the body itself, so they need an `initialize`
        // whose parameters are plain positionals binding exactly these
        // arguments.
        let callee = &self.store[init_fid];
        let frameless_shape = callee.no_keyword()
            && !callee.single_arg_expand()
            && callee.positional_arity_ok(pos_num);
        // A class made by `Struct.new(:a, :b)` whose `initialize` is still
        // the native one, called with positionals only: that `initialize`
        // assigns the arguments to the leading members in order and leaves
        // the rest nil, which is exactly a store per argument into the
        // fresh object. Excluded: `keyword_init: true` (the arguments are a
        // Hash to unpack) and more arguments than members (ArgumentError,
        // left to the native code). Both are fixed when `Struct.new`
        // returns, and the `initialize` resolution is recorded below.
        let struct_len = crate::struct_members_len(&self.store, class_id);
        let struct_slots = self.store.struct_initialize_fid() == Some(init_fid)
            && std::ptr::fn_addr_eq(alloc_func, crate::struct_alloc_func as AllocFunc)
            && !crate::builtins::struct_class::struct_keyword_init(&self.store, self_module)
            && pos_num <= struct_len;
        let plan = match self.store[init_fid].is_iseq().filter(|_| frameless_shape) {
            _ if struct_slots => InitPlan::StructSlots(struct_len <= STRUCT_INLINE_SLOTS),
            // `SelfReturn` is `def initialize = self`, which returns the
            // new object — and `new` discards the return value either way.
            Some(init_iseq)
                if matches!(
                    self.store[init_iseq].hint,
                    ISeqHint::ConstReturn(_) | ISeqHint::SelfReturn
                ) =>
            {
                InitPlan::Fold
            }
            // A small loop-free body runs inline in a window of this
            // frame, as any such callee would (`compile/frameless_call.rs`);
            // the twin is the call site that describes `obj.initialize(args)`
            // for it. The body is compiled only after the allocation is
            // emitted, so a body that turns out to need a frame rolls the
            // whole construction back (below) and the Ruby `Class#new`
            // handles it. The gates are the ordinary call's
            // (`compile_method_call`'s frameless block).
            Some(init_iseq)
                if let Some(init_callid) = callsite.class_new_init()
                    && !self.in_dispatch_arm()
                    && !self.frameless_refused(init_iseq)
                    && !self.iseq_on_specialization_stack(init_iseq)
                    // An `initialize` that yields to the block of `new`
                    // stays framed: its frame would find the block one
                    // frame further up than the `Class#new` it folds.
                    && self.store[init_callid].block_fid.is_none()
                    && self.frameless_eligible(init_fid, init_iseq, init_callid)
                    && self.frameless_fits(init_fid, init_iseq, init_callid) =>
            {
                InitPlan::Frameless(init_callid, init_iseq)
            }
            // Not this shape at all (a native `initialize`, an
            // `alias_method :initialize, :x=`), or a body that needs a
            // frame: the Ruby `Class#new` handles it.
            Some(_) => return false,
            None => return false,
        };

        if !matches!(plan, InitPlan::Fold) {
            // The body runs against the object this very instruction
            // allocates, so its slot must exist — and must not be one of
            // the argument slots it then reads, since the object lands in
            // `dst` *before* they run.
            match dst {
                Some(d) if !(0..pos_num).any(|i| args + i == d) => {}
                _ => return false,
            }
        }

        // Record the `initialize` resolution as an assumption of this
        // compilation unit — but only now that the emission is certain.
        // The call site's own entry says `#<Class:Foo>#new -> Class#new`,
        // which a redefinition of `Foo#initialize` leaves true — so without
        // this, `salvage_method_unit` re-validates the unit, finds nothing
        // changed, re-stamps the version word, and keeps code holding a
        // stale `initialize`: its folded body or its expanded stores.
        // Defining `initialize` where it was inherited, or overriding an
        // inherited one in a subclass, both silently kept the old behaviour
        // at an already-hot site.
        // Everything from here on is undone if the frameless leg fails
        // (its body compiles only after the allocation is emitted).
        let ir_save = ir.save();
        let state_save = state.clone();
        let cache_len = self.deps.inline_method_cache.len();
        let spec_len = self.specialized_methods_len();
        self.deps.inline_method_cache.push(InlineCacheEntry {
            recv_class: CachedClass::from_class(class_id),
            name: Some(IdentId::INITIALIZE),
            refinements: self.refinements(),
            func_id: Some(init_fid),
            super_of: None,
            visibility: None,
            caller: None,
        });

        // The slot stores read the arguments as values: an argument the
        // escape analysis kept elided (an Array literal handed to `new`)
        // is built now.
        if matches!(plan, InitPlan::StructSlots(_)) {
            for slot in args..args + pos_num {
                if state.virtual_at(slot).is_some() {
                    self.materialize_virtual(state, ir, slot);
                }
            }
        }
        // Runtime identity guard, for the same reason `Class#allocate`
        // needs one: the dispatch class is not injective over receivers —
        // for `o` an instance of `Foo`, both `Foo` and `o.singleton_class`
        // dispatch as `#<Class:Foo>`, and `o.singleton_class.new` must
        // raise TypeError rather than allocate a `Foo`. Deopt on mismatch
        // and let the interpreter do the raising.
        // A receiver the abstract state already holds as that very class
        // object (a folded constant `Foo`, guarded by the const version)
        // needs no runtime comparison.
        if state.concrete_value(recv).map(|v| v.id()) != Some(self_module.as_val().id()) {
            state.load(ir, recv, GP::Rax);
            let deopt = ir.new_deopt(state);
            ir.guard_value_identity(self_module.as_val(), deopt);
        }
        let using_fpr = state.get_using_fpr(ir);
        if let InitPlan::Frameless(init_callid, _) = plan {
            // The receiver is now known to be exactly that class object;
            // the snapshot below is to carry it as such. `self` (an
            // implicit-receiver `new(args)` in a class method) cannot be
            // rebound, and need not be: it is never the result slot, so
            // the allocation leaves it as it is.
            if !recv.is_self() {
                state.def_C(recv, self_module.as_val());
            }
            // Where the frameless body hands the call back to: this
            // instruction, with the frame as it is *now* — the class in
            // the receiver slot, the arguments untouched, the result slot
            // not yet written. Taken here, after `get_using_fpr`'s flush,
            // for the same reason `send_frameless` takes its own here:
            // the fprs it reads are the ones the `InlineCall` restores.
            // The allocation below writes the result slot, which may be
            // the receiver's, so a snapshot taken at the call would hand
            // the interpreter the new object as the receiver of `new`.
            self.pending_class_new_redo = Some((init_callid, ir.new_deopt(state)));
        }
        // The live fprs are saved only around the runtime fallback inside
        // the emitted code: the inline fast path touches no pool float
        // register (its vector zero/nil fill uses the scratch xmm0 / v0).
        ir.inline(move |r#gen, _, _, _| {
            r#gen.emit_class_allocate(
                class_id.u32(),
                alloc_func as *const () as u64,
                inline_alloc,
                using_fpr,
            )
        });
        // Stores the object to `dst`'s home, which is both what the store
        // leg below reads it back from and what roots it.
        state.def_reg2acc_class(ir, GP::Rax, dst, class_id);

        match plan {
            InitPlan::Fold => {}
            InitPlan::StructSlots(inline) => {
                // `dst` holds the object (checked above not to be one of
                // the argument slots). The stores reload it each time:
                // the heap form repoints rdi at the slot buffer. The
                // struct was allocated just above and nothing between
                // can reach a safepoint, so it has seen no collection —
                // it is young, and a young parent needs no write barrier.
                let dst = dst.unwrap();
                for i in 0..pos_num {
                    state.load(ir, dst, GP::Rdi);
                    state.load(ir, args + i, GP::Rax);
                    let slot_index = i as u16;
                    if inline {
                        ir.push(AsmInst::StoreStructSlotInline {
                            src: GP::Rax,
                            slot_index,
                            wb: false,
                        });
                    } else {
                        ir.push(AsmInst::StoreStructSlotHeap {
                            src: GP::Rax,
                            slot_index,
                            wb: false,
                        });
                    }
                }
            }
            InitPlan::Frameless(init_callid, init_iseq) => {
                // The object is fresh: the body's ivar stores need no
                // frozen guard on `self` (`AsmInfo::self_fresh`).
                self.pending_fresh_self = true;
                let res = self.try_frameless_iseq(
                    state,
                    ir,
                    init_callid,
                    CachedClass::from_class(class_id),
                    init_fid,
                    init_iseq,
                );
                self.pending_fresh_self = false;
                self.pending_class_new_redo = None;
                // `initialize` behind `new` is not specialized framed to
                // watch its sides.
                self.frameless.watch = false;
                match res {
                    Some(CompileResult::Continue) => {}
                    // The body needs a frame after all (or does not come
                    // back to the caller, which a constructor reached
                    // through `new` has no business doing): take the
                    // allocation back and leave the site to the ordinary
                    // call of the Ruby `Class#new`. `try_frameless_iseq`
                    // remembers the rejection, so the retry is cheap.
                    _ => {
                        ir.restore(ir_save);
                        self.specialized_methods_truncate(spec_len);
                        *state = state_save;
                        self.deps.inline_method_cache.truncate(cache_len);
                        return false;
                    }
                }
            }
        }
        true
    }

    /// JIT inline a `Struct` member reader. Receiver class is already
    /// guarded by the call-site cache; the JIT picks INLINE vs HEAP
    /// statically based on the class's member count, so the emitted
    /// code is exactly **1 mov** for the inline case (≤
    /// `STRUCT_INLINE_SLOTS` members) and 2 movs for the heap case.
    /// Mirrors how `attr_reader` distinguishes inline vs heap ivars.
    fn struct_slot_reader(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        slot_index: u16,
        inline: bool,
    ) -> CompileResult {
        let callsite = &self.store[callid];
        let CallSiteInfo {
            pos_num,
            dst,
            block_fid,
            recv,
            ..
        } = *callsite;
        assert_eq!(0, pos_num);
        assert!(!callsite.kw_may_exists());
        assert!(block_fid.is_none());
        assert!(callsite.block_arg.is_none());
        state.load(ir, recv, GP::Rdi);
        state.discard(dst);
        if inline {
            ir.push(AsmInst::LoadStructSlotInline { slot_index });
        } else {
            ir.push(AsmInst::LoadStructSlotHeap { slot_index });
        }
        state.def_reg2acc(ir, GP::READER_RESULT, dst);
        CompileResult::Continue
    }

    /// JIT inline a `Struct` member writer. Mirrors `attr_writer` —
    /// guard frozen, then emit a 1-mov inline store or 2-mov heap
    /// store based on the FuncKind's `inline` flag.
    fn struct_slot_writer(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        slot_index: u16,
        inline: bool,
    ) -> CompileResult {
        let callsite = &self.store[callid];
        let CallSiteInfo {
            args,
            pos_num,
            dst,
            block_fid,
            recv,
            ..
        } = *callsite;
        assert_eq!(1, pos_num);
        assert!(!callsite.kw_may_exists());
        assert!(block_fid.is_none());
        state.load(ir, recv, GP::Rdi);
        let deopt = ir.new_deopt(state);
        ir.guard_frozen(deopt);
        // A provably-immediate stored value needs no GC write barrier.
        let wb = !state.is_guarded_immediate(args);
        state.load(ir, args, GP::Rax);
        let src = GP::Rax;
        if inline {
            ir.push(AsmInst::StoreStructSlotInline { src, slot_index, wb });
        } else {
            ir.push(AsmInst::StoreStructSlotHeap { src, slot_index, wb });
        }
        state.def_rax2acc(ir, dst);
        state.unset_side_effect_guard();
        CompileResult::Continue
    }

    pub(super) fn specialized_iseq(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        recv_class: CachedClass,
        fid: FuncId,
        iseq: ISeqId,
        specializable: bool,
        // `Some` marks a define_method proc-method callee: the
        // definition-time outer LFP to bake into `SetupMethodFrame`
        // (`None` inside the option is impossible to distinguish from a
        // plain method here, so the whole option is the bmethod marker —
        // a bmethod defined at toplevel still carries its outer).
        bmethod_outer: Option<Option<Lfp>>,
        // Compile and call the callee frameless — see
        // `compile/frameless_call.rs`.
        frameless: bool,
    ) -> JitResult<CompileResult> {
        let dst = self.store[callid].dst;
        // The elided objects among the arguments go over with the call
        // (`doc/escape_analysis.md`): the callee's `*rest` parameter is one
        // (over the rest window, whose own elided members are materialized
        // first — they are elements, not parameters), and so is every
        // elided literal in a parameter position. The callee reads their
        // elements through its saved frame pointer, or through its window
        // offset when it is frameless. A callee that cannot take them
        // (`caller_slots_ok`), or a call that is not specialized on its
        // arguments at all, gets them materialized here.
        let handover = if specializable && self.caller_slots_ok(fid) {
            let callee = &self.store[fid];
            let cs = &self.store[callid];
            let (_, filled_opt, _, rest_len) = callee.apply_args(cs.pos_num);
            let rest_window = cs.args + (callee.req_num() + filled_opt.len());
            for slot in rest_window..rest_window + rest_len {
                if state.virtual_at(slot).is_some() {
                    self.materialize_virtual(state, ir, slot);
                }
            }
            Some(if frameless {
                SlotBase::Window(self.inline_window_delta())
            } else {
                SlotBase::SavedFp
            })
        } else {
            self.settle_virtual_args(state, ir, callid);
            None
        };
        let mut args_info = if specializable {
            let (modes, virtuals, ranges) =
                LinkMode::from_caller(&self.store, fid, callid, state, handover);
            JitArgumentInfo::new(modes, virtuals, ranges)
        } else {
            JitArgumentInfo::default()
        };
        let float_args = self.plan_float_args(state, &mut args_info, fid, callid, frameless);
        // What this frame is holding as a constant on the way in. The
        // callee's compile may take some of those claims away — its block
        // stores into our frame, and `store_dynvar` says so — and a claim
        // given up has to leave the value in its slot. Note them now, while
        // we still know what they were.
        let held = state.held_constants();
        // The same, for the float locals whose boxed slot store the
        // block-handing `write_back(Keep::Claims)` deferred to a spill home.
        let deferred_homes = state.deferred_float_homes();
        // #1185 stage 2: an exit compiled anywhere under this call may
        // want to run THIS frame's `ensure` on the way out, which needs a
        // landing after the call below. Say so for the duration.
        //
        // A frameless callee has no such exit (an exit there either hands
        // the whole call back or abandons the frameless compile), so it
        // never asks for one.
        self.current_frame_mut().landing_sink = !frameless;
        let splice_widen_mark = self.widen_log_mark();
        // The buffer is live here, so `self`'s table exists and the call
        // can hand it over (`AsmInfo::entry_ivar_base`).
        self.pending_entry_ivar_base = frameless && ir.self_ivar_base_live();
        // Nothing runs between the instruction head and a frameless body.
        self.pending_unfrozen_self = frameless
            && (self.instr_unfrozen_contains(SlotId::self_()) || ir.self_unfrozen_live());
        self.pending_entry_guards = if frameless {
            state.version_guards()
        } else {
            [false; 3]
        };
        let redo_calls_before = self.frameless_redo_calls;
        let compiled = self.compile_specialized_func(
            state,
            iseq,
            recv_class.id(),
            args_info,
            None,
            callid,
            bmethod_outer.is_some(),
            frameless,
        );
        // Disarmed before the `?`: the flag is only ever true while the
        // call it belongs to is compiling, so an aborted compile cannot
        // leave a later call site of this frame accepting a landing it
        // does not emit.
        self.current_frame_mut().landing_sink = false;
        let compiled = compiled?;
        // The callee is compiled but its call is not emitted yet (that is
        // `send_specialized`, below), so this is still *before* the call in
        // the instruction stream — which is the only placement that both
        // dominates every entry to the block and runs once. Inside the
        // callee will not do: its `yield` sits in its own loop, so a write
        // there would reset the caller's local on every iteration.
        for (slot, v) in held {
            if !matches!(state.mode(slot), LinkMode::C(_)) {
                ir.lit2stack(v, slot);
            }
        }
        let SpecializedCompileResult {
            entry,
            return_state,
            kw_routed,
            kw_vetoed,
            had_deopt,
            generic_yield,
            spec_id,
            using_fpr: frozen_using_fpr,
            float_return,
            reads_header,
            reads_outer: _,
            entry_rdi,
            self_ivar_base,
            ret_unfrozen,
        } = compiled;
        let rest_elided = handover.is_some();
        // The call site passes a block literal: if the callee heapifies
        // its *own* frame during the call (`Proc.new` / `lambda` /
        // `binding`), `materialize_escaped_block_handlers` turns the
        // passed block handler into a Proc — whose home is THIS frame —
        // and promotes this frame to the heap as well. Mirror the
        // generic-send rule (see `compile_method_call`): drop the
        // no-capture invariant so the result store below goes via the
        // LFP and `immediate_evict` emits a capture guard.
        if self.store[callid].block_fid.is_some() {
            state.unset_no_capture_guard(self);
            // The caller kept its constants across this call, betting that
            // the block would be compiled into this unit — see
            // `compile_method_call`. Confirm the bet now that the callee's
            // body is compiled, and give the claims up unless it holds. The
            // values are in their slots either way (the write-back wrote them
            // on the way in), so this costs no code.
            //
            // Two ways it fails. A `yield` that was not inlined runs the
            // block as a unit of its own, whose stores never reach us. And
            // a deopt-able side exit means the compiled body is not the
            // only thing that runs: execution can leave it for the VM,
            // which runs the rest of the callee — the block included — with
            // nothing telling us the slot moved. That second one is what
            // #1140 hit: a `Range#each` whose compile stopped at a side
            // exit before it ever reached the `yield`, while at runtime the
            // block ran all thirty iterations and accumulated into the
            // caller's `acc`.
            if had_deopt || generic_yield {
                state.forget_constants(ir);
                // The same for the class of a local the block assigns:
                // run out of the unit, it stores what it likes (#3380).
                let home = state.innermost_level();
                state.forget_block_assigned_classes(self, home);
                // A deferred float home is the same bet in the other
                // representation: the block reaching us from the VM reads
                // the *slot*, which the deferral left stale. Box it here,
                // on the one path into the call, exactly like the
                // constants above.
                state.home_deferred_floats(ir, &deferred_homes);
            }
        }
        if frameless {
            // A body that hands a call it would have made back to us (see
            // `frameless_redo_calls`) has its redo served here, in this
            // framed frame, by the ordinary call rather than a deopt:
            //
            //         <the frameless body>  --redo-->  fallback
            //         br merge
            //   fallback:
            //         <the call, framed>
            //   merge:
            //
            // The redo leaves the body with this frame as it stood before
            // the call, which is the dispatch's entry state.
            let fallback = if self.frameless_redo_calls > redo_calls_before
                && !self.in_frameless_frame()
                && bmethod_outer.is_none()
                && self.store[callid].is_simple()
                && self.store[callid].block_fid.is_none()
                && self
                    .pending_class_new_redo
                    .is_none_or(|(site, _)| site != callid)
            {
                let cs = &self.store[callid];
                let mut operands = vec![cs.recv];
                operands.extend((0..cs.pos_num).map(|i| cs.args + i));
                let (entry, merge) = self.declare_merge(state, ir, &operands, dst);
                *state = entry.clone();
                let label = self.label();
                ir.redirect_deopts(label);
                let redo = ir.new_deopt(state);
                ir.end_deopt_redirect();
                Some((entry, merge, label, redo))
            } else {
                None
            };
            // The callee's body runs in a window of this frame: reserve it,
            // and find where it is.
            self.note_inline_window(spec_id);
            let delta = self.inline_window_delta();
            let arg_hints = state.peek_gp_residents();
            let live = state.get_using_fpr(ir);
            let using_fpr = frozen_using_fpr;
            debug_assert!(using_fpr.is_superset_of(&live), "{using_fpr:?} < {live:?}");
            self.record_call_site_fpr_save(spec_id, using_fpr);
            let redo = match self.pending_class_new_redo {
                Some((site, redo)) if site == callid => {
                    self.pending_class_new_redo = None;
                    Some(redo)
                }
                _ => fallback.as_ref().map(|&(_, _, _, redo)| redo),
            };
            state.send_frameless(
                ir,
                &self.store,
                callid,
                fid,
                spec_id,
                delta,
                using_fpr,
                &arg_hints,
                &float_args,
                redo,
                reads_header,
                entry_rdi,
                self_ivar_base,
            );
            // The body ran no Ruby code on its way to any return.
            if ret_unfrozen {
                self.prove_unfrozen(SlotId::self_());
                ir.assume_self_unfrozen();
            }
            let res = state.def_rax2acc_return(ir, dst, return_state, float_return);
            state.capture_guard_after_call(ir, &self.store, dst);
            let Some((entry, merge, label, _)) = fallback else {
                return Ok(res);
            };
            match res {
                CompileResult::Continue => self.end_arm(state.clone(), ir, &merge, true),
                CompileResult::Cease | CompileResult::Raise => {}
                other => unreachable!("a frameless call answered {other:?}"),
            }
            ir.push(AsmInst::Label(label));
            let mut rest = entry;
            self.settle_virtual_args(&mut rest, ir, callid);
            rest.send(
                ir,
                &self.store,
                callid,
                fid,
                fid,
                Some(recv_class.id()),
                None,
                None,
            );
            self.end_arm(rest, ir, &merge, false);
            self.bind_merge(state, ir, merge);
            return Ok(CompileResult::Continue);
        }
        let evict = ir.new_evict();
        // Pre-flush GP-pool snapshot for direct argument stores — see
        // `send`. Captured before `get_using_fpr`'s flush.
        let arg_hints = state.peek_gp_residents();
        // The save set was frozen when the callee's compile began — see
        // the yield site above and `specialized_compile`.
        let live = state.get_using_fpr(ir);
        let using_fpr = frozen_using_fpr;
        debug_assert!(using_fpr.is_superset_of(&live), "{using_fpr:?} < {live:?}");
        self.record_call_site_fpr_save(spec_id, using_fpr);
        state.send_specialized(
            ir,
            &self.store,
            callid,
            fid,
            entry,
            evict,
            rest_elided,
            kw_routed && !kw_vetoed,
            bmethod_outer,
            using_fpr,
            &arg_hints,
            &float_args,
        );
        self.emit_spliced_landing(ir, state, callid, splice_widen_mark);
        let res = state.def_rax2acc_return(ir, dst, return_state, float_return);
        state.immediate_evict(ir, &self.store, evict, dst);
        return Ok(res);
    }
}

///
/// Drop the fpr pins that held a speculation set's pool floats in place
/// (see the arming site in `compile_method_call`). Idempotent via `take`.
///

#[derive(Clone)]
pub(super) struct SpecializedCompileResult {
    pub entry: JitLabel,
    pub return_state: Option<ReturnState>,
    /// K1: the trampoline body's forwarding consumer elided `f`'s
    /// `**kwrest` Hash (routed the caller's literal keywords straight from
    /// the caller's kw window); the caller-side `set_arguments` may skip
    /// building it.
    pub kw_routed: bool,
    /// K1 veto: some forwarding consume needs the real `**kwrest` Hash.
    pub kw_vetoed: bool,
    /// The compiled subtree contains a deopt-able side exit.
    pub had_deopt: bool,
    /// The compiled callee instance, keying its call site's recorded FP
    /// save layout (stage 1' write-through).
    pub spec_id: context::SpecializedId,
    /// The FP save set the call site must emit: the caller's set frozen
    /// when the callee's compile began, over which the callee's
    /// frame-chain offsets were laid out (`specialized_compile`).
    pub using_fpr: UsingFpr,
    /// A `yield` in the compiled subtree was not inlined — see
    /// [`JitStackFrame::generic_yield`].
    pub generic_yield: bool,
    /// The compiled body leaves its return value as a raw f64 in the
    /// float-return register, not boxed in rax — see
    /// [`JitStackFrame::float_return`]. Binding on this call site.
    pub float_return: bool,
    /// A frameless body reads its own LFP header, so its window needs one
    /// written at the call ([`AsmInfo::reads_frame_header`]). Always
    /// `false` for a framed callee, which builds its header itself.
    pub reads_header: bool,
    /// A frameless body reads its `LFP_OUTER` word
    /// ([`AsmInfo::reads_outer_word`]). Always `false` for a framed callee.
    pub reads_outer: bool,
    /// A frameless body counts on its caller leaving `self` in rdi
    /// ([`AsmIr::entry_rdi_used`]). Always `true` for a framed callee.
    pub entry_rdi: bool,
    /// A frameless callee on its caller's `self` (`AsmInfo::self_is_callers`):
    /// `(entry, ret)`. It is entered with the caller's ivar buffer in the
    /// base register when `entry` ([`AsmInfo::entry_ivar_base`]), and gives
    /// it back when `ret` ([`JitStackFrame::ret_ivar_base`]). `None` for any
    /// other callee.
    pub self_ivar_base: Option<(bool, bool)>,
    /// A frameless callee on its caller's `self` returns with `self`
    /// proven unfrozen ([`JitStackFrame::ret_unfrozen`]).
    pub ret_unfrozen: bool,
}

impl SpecializedCompileResult {
    fn to_memo(&self) -> spec_memo::SpecializedCompileResultMemo {
        spec_memo::SpecializedCompileResultMemo {
            return_state: self.return_state.clone(),
            kw_routed: self.kw_routed,
            kw_vetoed: self.kw_vetoed,
            had_deopt: self.had_deopt,
            generic_yield: self.generic_yield,
            spec_id: self.spec_id,
            using_fpr: self.using_fpr,
            float_return: self.float_return,
        }
    }

    fn from_memo(entry: JitLabel, memo: spec_memo::SpecializedCompileResultMemo) -> Self {
        let spec_memo::SpecializedCompileResultMemo {
            return_state,
            kw_routed,
            kw_vetoed,
            had_deopt,
            generic_yield,
            spec_id,
            using_fpr,
            float_return,
        } = memo;
        Self {
            entry,
            return_state,
            kw_routed,
            kw_vetoed,
            had_deopt,
            generic_yield,
            spec_id,
            using_fpr,
            float_return,
            // The memo never holds a frameless callee.
            reads_header: false,
            reads_outer: false,
            entry_rdi: true,
            self_ivar_base: None,
            ret_unfrozen: false,
        }
    }
}

impl<'a> JitContext<'a> {
    fn new_specialized_frame(
        &self,
        iseq_id: ISeqId,
        outer: Option<usize>,
        args_info: JitArgumentInfo,
        self_class: ClassId,
    ) -> JitStackFrame {
        let idx = match self.jit_type() {
            JitType::Specialized { idx, .. } => *idx,
            _ => self.specialized_methods_len(),
        };
        let jit_type = JitType::Specialized { idx, args_info };
        let specialize_level = self.specialize_level() + 1;
        JitStackFrame::new(
            &self.store,
            jit_type,
            specialize_level,
            iseq_id,
            outer,
            self_class,
            None,
        )
    }

    ///
    /// Compile *iseq_id* as an inlined callee of this call site.
    ///
    /// During an analysis walk the same call site is reached once per
    /// walk, and a walk can arrive on the abstract-frame tower a
    /// previous walk arrived on — in which case the compile, and the
    /// fixpoints of every loop inside the callee, would be repeated
    /// verbatim. [`spec_memo::SpecMemo`] answers such an arrival with
    /// the tower the recorded compile returned. Codegen has to run for
    /// real: its output is the emitted code, which a replay does not
    /// produce.
    ///
    pub(super) fn compile_specialized_func(
        &mut self,
        state: &mut AbstractState,
        iseq_id: ISeqId,
        self_class: ClassId,
        args_info: JitArgumentInfo,
        outer: Option<usize>,
        callid: CallSiteId,
        bmethod: bool,
        // Compile the callee frameless (`AsmInfo::frameless`). Only ever
        // asked for a loop-free callee, which the memo never holds.
        frameless: bool,
    ) -> JitResult<SpecializedCompileResult> {
        // The memo pays for itself only where the compile it stands in
        // for is the expensive kind. A tower spans the whole frame
        // chain, which a deep inlining stack makes large, while a
        // loop-free callee compiles in one pass over its blocks: below
        // the fixpoint there is nothing to save. A loop-free wrapper is
        // no loss — the loop-carrying callee it inlines is memoized at
        // its own call site.
        //
        // A frameless callee is never memoized, loop or not: the memo's
        // replay has no notion of the frameless window (the chain budget,
        // the violation rollback, `InlineCtx`), and a frameless body is
        // small by construction.
        //
        // Small, but compiled again by every analysis walk that passes
        // its call site. One that is handed no block reads little of the
        // tower, so its walks are answered by a table of their own, keyed
        // by what it does read (`frameless_summary.rs`).
        if frameless && self.frameless_summarized(callid, outer, bmethod) {
            return self.frameless_summary_call(state, iseq_id, self_class, args_info, callid);
        }
        if self.codegen_mode() || frameless || !self.store[iseq_id].bb_info.has_loop() {
            return self.compile_specialized_func_uncached(
                state, iseq_id, self_class, args_info, outer, callid, bmethod, frameless,
            );
        }
        let site = spec_memo::SpecCallSite {
            iseq_id,
            self_class,
            outer,
            callid,
            bmethod,
            args_info: args_info.clone(),
            chain: self.spec_call_chain(),
            given_symbol: self.pending_given_symbol,
        };
        let hash = self.tower_hash(state);
        if let Some(result) = self.spec_memo_try_replay(&site, hash, state) {
            // The label is the one piece a replay cannot inherit: it
            // indexes the *current* frame's label table.
            return Ok(SpecializedCompileResult::from_memo(self.label(), result));
        }
        // A site that has spent its entries records nothing more, so
        // skip the snapshot its recording would have needed.
        let entered = (!self.spec_memo_is_full(&site)).then(|| self.tower(state));
        let marks = self.spec_memo_marks();
        let res = self.compile_specialized_func_uncached(
            state, iseq_id, self_class, args_info, outer, callid, bmethod, false,
        )?;
        if let Some(entered) = entered {
            let returned = self.tower(state);
            let effect = self.spec_call_effect(marks, res.to_memo());
            self.spec_memo_insert(site, hash, entered, returned, effect);
        }
        Ok(res)
    }

    ///
    /// Decide which of this specialized call's positional arguments travel
    /// to the callee in a pool register instead of boxed into its frame
    /// slot, and record the decision in `args_info`, which the callee's
    /// entry state reads (`SlotState::new_method`).
    ///
    /// The frame slot is still written, so this buys the callee's unbox
    /// and its type guard, not the caller's box. Dropping the store, and
    /// binding the parameter `F` to say the slot is stale, measured no
    /// faster and costs the accuracy: both copies are live and agree,
    /// which is what `Sf` means, and every reader of the slot — a value
    /// use, a write-back, the entry poll — finds a `Value` there without
    /// the register having to be consulted.
    ///
    /// The enabling shape is narrow on purpose. Between the move and the
    /// callee's entry the value lives only in a register, so the call
    /// site is only eligible when nothing after the move can take the
    /// pool with it: no block argument to write back, no rest `Array` or
    /// keyword `Hash` to build. Boxing an argument is fine — `f64_to_val`
    /// works in the scratch registers and preserves the pool. The
    /// callee's registers are chosen clear of the caller's sources so the
    /// moves cannot destroy one another.
    ///
    /// The arguments must also be temps. The plan is made before the
    /// callee is compiled but read after, and a callee's compile can widen
    /// the caller's slots out from under it — but only its *locals*
    /// (`AbstractState::barrier_outer_claims` walks `locals()`, and the
    /// kept outer views it drains are of locals too), so a temp still
    /// holds at `set_arguments` what it held here. A frameless call
    /// leaves the register-passed parameter's slot unwritten
    /// (`AbstractState::fill_window`), so passing a borrowed Float that
    /// way would lose the caller's original Value.
    ///
    /// Everything from the call's `fpr_save_cont` to the callee's entry
    /// poll preserves the pool: the frame setup and the call write no fpr,
    /// the prologue's nil-fill is integer stores, and the poll's slow path
    /// saves and restores the pool around `execute_gc`.
    ///
    fn plan_float_args(
        &self,
        state: &AbstractState,
        args_info: &mut JitArgumentInfo,
        callee_fid: FuncId,
        callid: CallSiteId,
        frameless: bool,
    ) -> Vec<(SlotId, FPReg)> {
        use crate::codegen::jitgen::state::SfGuarded;
        let Some(modes) = args_info.0.as_mut() else {
            return vec![];
        };
        let callee = &self.store[callee_fid];
        let cs = &self.store[callid];
        if !self.store.is_simple_call(callee_fid, callid)
            || cs.block_arg.is_some()
            || !cs.splat_pos().is_empty()
            || cs.kw_may_exists()
            || callee.is_rest()
            || callee.kw_rest().is_some()
            || !callee.kw_names().is_empty()
            || callee.opt_num() != 0
            || callee.post_num() != 0
            || cs.pos_num != callee.req_num()
            || self.forward_kw_deferral().is_some()
        {
            return vec![];
        }
        // The receiver is fetched like any argument, so an fpr-resident
        // one would box on the way in.
        let fpr_resident =
            |slot: SlotId| matches!(state.mode(slot), LinkMode::F(_) | LinkMode::Sf(_, _));
        // A frameless iterator's block can still reach the caller's locals.
        let leaves_locals = frameless && cs.block_fid.is_none();
        if fpr_resident(cs.recv) || (!leaves_locals && cs.args < state.temp_start()) {
            return vec![];
        }
        // Only a Float travels in a register. The register of an `Sf`
        // slot that is (or may be) an Integer holds the float *copy* an
        // arithmetic instruction made of it (`i * 0.5`): the parameter
        // would be a Float in the callee. Such an argument is fetched
        // from its stack home, which needs no boxing call.
        let sources: Vec<(SlotId, FPReg)> = (0..cs.pos_num)
            .filter_map(|i| {
                let slot = cs.args + i;
                let x = match state.arg_mode(cs, slot) {
                    // A real frame also gets the boxed argument. A
                    // frameless window omits it, so only hand over
                    // unshared computed temporaries in a register.
                    LinkMode::F(x) | LinkMode::Sf(x, SfGuarded::Float) if !frameless => x,
                    LinkMode::F(x)
                        if slot >= state.temp_start()
                            && state.dynvar_src(slot).is_none()
                            && !state.fpr_shared(x, slot) =>
                    {
                        x
                    }
                    _ => return None,
                };
                Some((SlotId(1 + i as u16), x))
            })
            .collect();
        if sources.is_empty() {
            return vec![];
        }
        // Any source left behind would be boxed by `set_arguments`, which
        // calls out and takes the pool with it.
        let taken: Vec<usize> = sources
            .iter()
            .filter(|(_, x)| x.0 < crate::codegen::PHYS_FPR_POOL)
            .map(|(_, x)| x.0)
            .collect();
        let mut free = (0..crate::codegen::PHYS_FPR_POOL).filter(|id| !taken.contains(id));
        let mut plan = Vec::with_capacity(sources.len());
        for (param, _) in &sources {
            let Some(id) = free.next() else {
                return vec![];
            };
            plan.push((*param, FPReg::new(id)));
        }
        for (param, fpr) in &plan {
            modes[param.0 as usize] = LinkMode::F(*fpr);
        }
        args_info.1 = plan.clone();
        plan
    }

    pub(super) fn compile_specialized_func_uncached(
        &mut self,
        state: &mut AbstractState,
        iseq_id: ISeqId,
        self_class: ClassId,
        args_info: JitArgumentInfo,
        outer: Option<usize>,
        callid: CallSiteId,
        bmethod: bool,
        frameless: bool,
    ) -> JitResult<SpecializedCompileResult> {
        let mut frame = self.new_specialized_frame(iseq_id, outer, args_info, self_class);
        frame.asm_info.frameless = frameless;
        frame.asm_info.watch_branches = std::mem::take(&mut self.frameless.watch) && !frameless;
        // Only for a loop-free body: the proof is carried from block to
        // block in bytecode order (`compile_basic_block`), which a back
        // edge would bypass.
        let fresh = std::mem::take(&mut self.pending_fresh_self);
        frame.asm_info.self_fresh = frameless && fresh && !self.store[iseq_id].bb_info.has_loop();
        frame.set_given_symbol(self.pending_given_symbol.take());
        frame.set_entry_regs(std::mem::take(&mut self.pending_entry_regs));
        // A method body only: a block's `self` is its defining frame's,
        // whatever the yielding site's receiver slot says.
        let same_self = outer.is_none()
            && !bmethod
            && self.store[callid].recv == SlotId::self_()
            && self.self_class() == self_class;
        let unfrozen = std::mem::take(&mut self.pending_unfrozen_self);
        frame.asm_info.self_unfrozen = frameless
            && same_self
            && unfrozen
            && !self.store[iseq_id].bb_info.has_loop();
        frame.asm_info.self_is_callers = frameless && same_self;
        let entry_ivar_base = std::mem::take(&mut self.pending_entry_ivar_base);
        frame.asm_info.entry_ivar_base = frameless && same_self && entry_ivar_base;
        let entry_guards = std::mem::take(&mut self.pending_entry_guards);
        frame.asm_info.entry_guards = if frameless { entry_guards } else { [false; 3] };
        if same_self {
            frame.set_same_self();
        } else if outer.is_some() && !bmethod {
            frame.set_block_self();
        }
        if bmethod {
            // A define_method proc-method body: semantically a METHOD
            // frame even though its iseq is a block — `return` targets
            // this frame itself (lambda-style), and `Lfp::outermost`
            // stops here. Marking it not-a-block makes
            // `current_method_frame` resolve `return` to this frame, so
            // `MethodRet` compiles to the empty-chain static teardown (a
            // plain epilogue) and the value joins the caller's return
            // context like an ordinary specialized return.
            frame.set_bmethod_home();
        }

        // Stage 1' bet-confirmation mark: write-through keeps recorded by
        // this call's subtree are drained below if the subtree turns out
        // to contain a deopt-able exit or a generic yield.
        let kept_mark = self.kept_outer_views_mark();
        // The body is compiled as any other, also when its call sits in a
        // `send` name-dispatch arm (`JitContext::frameless_arm`; nothing
        // else is specialized inside an arm).
        let mut frame = self.outside_arm(|this| this.specialized_compile(state, callid, frame))?;
        // The resume chain already carries the callee's compile-time
        // capture verdicts per frame; if the resumed frame's own flag
        // dropped, propagate along its lexical chain (the frames a
        // capture through it can reach), not to unrelated trace frames.
        if !state.no_capture_guard() {
            state.unset_lexical_no_capture_guard();
        }

        let pos = self.current_frame_pos();
        let mut return_context = frame.detach_return_context();
        let return_state = return_context.remove(&pos);
        self.merge_return_context(return_context);
        // The exits that land above this frame go on up with them; the
        // ones landing here were consumed when this frame resumed.
        let exit_chains = frame.detach_exit_chains();
        self.merge_exit_chains(exit_chains);
        // Capture before `frame.asm_info` is moved below.
        let spec_id = frame.asm_info.specialized_id;
        let frame_using_fpr = frame.call_site_using_fpr;
        let frame_had_deopt = frame.had_deopt;
        let frame_kw_routed = frame.kw_routed;
        let frame_kw_vetoed = frame.kw_vetoed;
        let frame_generic_yield = frame.generic_yield;
        let frame_float_return = frame.float_return;
        let frame_has_boxed_return = frame.has_boxed_return;
        let frame_reads_header = frameless && frame.asm_info.reads_frame_header();
        let frame_reads_outer = frameless && frame.asm_info.reads_outer_word();
        let frame_entry_rdi = !frameless || frame.asm_info.entry_rdi_used();
        let frame_self_ivar_base = (frameless && frame.asm_info.self_is_callers)
            .then_some((frame.asm_info.entry_ivar_base, frame.ret_ivar_base));
        let frame_ret_unfrozen = frameless && frame.asm_info.self_is_callers && frame.ret_unfrozen;
        // `has_exception_handler` taints the return state so the caller
        // doesn't propagate a speculative `Const` past us: the BB graph
        // doesn't include rescue/ensure successors, so the computed
        // return state only reflects the happy path — and an `ensure`
        // runs on the happy path too, without any side exit in between.
        // See issue #405.
        //
        // `frame_had_deopt` used to taint as well (a deopt-able side
        // exit means the runtime can resume in the interpreter from the
        // deopt PC and produce a different rax than the abstract
        // interpreter predicted — e.g. `Array#assoc`'s block doing
        // `return elem` after the recv-class guard fails, PR #505).
        // With side-exit escalation unconditional (doc/chain_deopt.md
        // §8.6) that widening is no longer needed: every deopt or error
        // exit taken anywhere under this call walks the chain and
        // converts the caller — its return-address slot is rewritten to
        // the VM continuation stub, so the compiled continuation that
        // consumed this return state never runs on a deopt path. The
        // continuation executes only when the callee completed on the
        // compiled happy path, which is exactly what the abstract
        // return state describes. This is sound because every call and
        // yield site registers for chain conversion unconditionally
        // (`chain_exit`; the walk skips unregistered return addresses,
        // so registration is load-bearing here).
        let return_state = return_state.map(|mut s| {
            if self.store[iseq_id].has_exception_handler() {
                s.taint_for_unmodeled_rescue();
            }
            if same_self {
                s.set_same_self();
            }
            s
        });
        // Even when the specialized body has been fully const-folded,
        // we keep the call site: the asm still contains the
        // speculation's deopt-able guards and the non-local-return
        // jump targets that a deopt'd interp may use. Skipping the
        // call site (the previous `SpecializedCompileResult::Const`
        // shortcut) made those runtime paths unreachable — which
        // broke e.g. `Array#assoc`, whose block's `return elem`
        // depends on the deopt path to set rax for the non-local
        // return.
        #[cfg(feature = "jit-debug")]
        if self.codegen_mode() {
            eprintln!(
                "return: {} {:?}",
                self.store.func_description(self.store[iseq_id].func_id()),
                return_state
            );
        }
        let entry = self.label();
        // A finished frame's containers are not grown again.
        let mut info = Box::new(frame.asm_info);
        info.shrink();
        self.specialized_methods_push(context::SpecializeInfo { entry, info });
        // Propagate the deopt fact one level up: if this inlined
        // sub-iseq could deopt, the caller's compiled body also
        // contains that deopt-able path, so the caller's own
        // return-state taint check needs to see it. We are always
        // inside the caller's frame here (specialized_compile pushed
        // and popped the sub-frame internally).
        if frame_had_deopt {
            self.current_frame_mut().had_deopt = true;
        }
        // A non-local return or a break under this call returns with a
        // boxed rax of its own, so the enclosing frame cannot adopt the
        // float-return convention either.
        if frame_has_boxed_return {
            self.current_frame_mut().has_boxed_return = true;
        }
        // Same one-level propagation: a non-inlined `yield` anywhere under
        // this call means some block ran outside this unit, which the
        // caller's own kept constants have to answer for too.
        if frame_generic_yield {
            self.current_frame_mut().generic_yield = true;
        }
        // Stage 1' bet confirmation. Unlike the kept constants below,
        // `had_deopt` does NOT surrender a write-through keep: the claim
        // is consumed only by the owner's *compiled* continuation, and —
        // exactly as the return-state comment further down establishes —
        // that continuation never runs on a deopt path (side-exit
        // escalation is unconditional, §8.6; the salvage re-entries
        // resume compiled in place, so every store on a path that reaches
        // the continuation performed its write-through). The boxed slot
        // store is emitted on every path either way, so the VM always
        // reads truth. `generic_yield` is kept as a belt: an out-of-unit
        // block's runtime stores bypass the compile-time widen hooks.
        if frame_generic_yield {
            self.drain_kept_outer_views(kept_mark, state);
        }
        let _ = kept_mark;
        Ok(SpecializedCompileResult {
            entry,
            return_state,
            kw_routed: frame_kw_routed,
            kw_vetoed: frame_kw_vetoed,
            had_deopt: frame_had_deopt,
            generic_yield: frame_generic_yield,
            spec_id,
            using_fpr: frame_using_fpr,
            float_return: frame_float_return,
            reads_header: frame_reads_header,
            reads_outer: frame_reads_outer,
            entry_rdi: frame_entry_rdi,
            self_ivar_base: frame_self_ivar_base,
            ret_unfrozen: frame_ret_unfrozen,
        })
    }

    pub(super) fn inline_asm(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        f: impl Fn(
            &mut AbstractState,
            &mut AsmIr,
            &JitContext,
            &Store,
            CallSiteId,
            Option<CachedClass>,
            Option<CachedClass>,
        ) -> bool,
        callid: CallSiteId,
        // `None` when the call site could not prove the receiver's class —
        // see `InlineGen`.
        recv_class: Option<CachedClass>,
        arg_class: Option<CachedClass>,
    ) -> bool {
        // No GP flush here: a register-only inline keeps the residents live,
        // while a C-ABI-call inline flushes them at its `get_using_fpr`
        // chokepoint (see `SlotState::get_using_fpr`).
        let state_save = state.clone();
        let ir_save = ir.save();
        if f(state, ir, self, &self.store, callid, recv_class, arg_class) {
            true
        } else {
            *state = state_save;
            ir.restore(ir_save);
            // Condition flags it reported went with its code.
            self.clear_cond_flags();
            false
        }
    }

    /// [`inline_asm`](Self::inline_asm) for binary-operator generators —
    /// same transactional save/restore protocol, with the two-way
    /// [`BinaryInlineOutcome`] returned (`Declined` rolls back).
    pub(super) fn inline_asm_binary(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        f: impl Fn(
            &mut AbstractState,
            &mut AsmIr,
            &JitContext,
            &Store,
            CallSiteId,
            CachedClass,
            Option<CachedClass>,
        ) -> BinaryInlineOutcome,
        callid: CallSiteId,
        recv_class: CachedClass,
        arg_class: Option<CachedClass>,
    ) -> BinaryInlineOutcome {
        let state_save = state.clone();
        let ir_save = ir.save();
        match f(
            state,
            ir,
            self,
            &self.store,
            callid,
            recv_class,
            arg_class,
        ) {
            BinaryInlineOutcome::Declined => {
                *state = state_save;
                ir.restore(ir_save);
                self.clear_cond_flags();
                BinaryInlineOutcome::Declined
            }
            outcome => outcome,
        }
    }

    /// [`inline_asm`](Self::inline_asm) for unary-operator generators —
    /// same transactional save/restore protocol, with the receiver class
    /// passed through so a generator registered on a shared ancestor
    /// (`Numeric#+@`) can decline for receivers it does not cover.
    pub(super) fn inline_asm_unary(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        f: impl Fn(&mut AbstractState, &mut AsmIr, &JitContext, &Store, CallSiteId, CachedClass) -> bool,
        callid: CallSiteId,
        recv_class: CachedClass,
    ) -> bool {
        let state_save = state.clone();
        let ir_save = ir.save();
        if f(state, ir, self, &self.store, callid, recv_class) {
            true
        } else {
            *state = state_save;
            ir.restore(ir_save);
            false
        }
    }
}

/// How deep method specialization may keep inlining callee iseqs into one
/// compilation unit.
///
/// The cost of this number is exponential in it, not linear: every level
/// multiplies the frames one unit can hold by the specializable call sites
/// per frame. On a call tree with three such sites per level the largest
/// unit holds 363 specialized frames at 5, 120 at 4 and 39 at 3; on
/// activerecord, 61 at 5 and 29 at 3. What that buys back is not
/// measurable — across ruby-bench only 17 of 54 benchmarks compile
/// anything at all past level 3, and their run times move by less than the
/// spread of repeated runs.
const SPECIALIZE_DEPTH_LIMIT: usize = 3;

/// How deep a chain of *forwarding* frames may go, which is a recursion
/// backstop rather than a budget — see `forward_exempt` at the
/// specialization gate for why forwarding is exempt from the budget
/// itself. `def f(...) = f(...)` is a legal Ruby program whose
/// specialization would otherwise descend forever at compile time, and a
/// chain of mutually forwarding methods does the same; this number is the
/// only thing stopping it. It is set far above any forwarding chain real
/// code writes (the deepest this repo's own corpus reaches is 6, through
/// `Class#new` inside a block inside `Array#initialize`) precisely so that
/// it never acts as a budget: a chain cut half way is *worse* than one not
/// entered at all, because each forwarding frame that lands beyond the cut
/// is emitted as a generic call, and a generic call to a forwarding
/// trampoline materializes the rest `Array` that the hand-over of elided
/// objects exists to elide (a generic `send` takes none).
const FORWARD_EXEMPT_RECURSION_CAP: usize = 32;

impl AbstractState {
    ///
    /// ### in
    /// rdi: receiver: Value
    ///
    /// ### guards
    /// - unset side_effect_guard
    /// - unset class_version_guard
    ///
    fn send(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        callee_fid: FuncId,
        // The function whose `FuncInfo` binds the arguments: `callee_fid`
        // itself, except for a `define_method` proc-method, which is
        // entered at its body (a block) but binds as the method it was
        // made into — strict arity, no single-Array spread.
        bind_fid: FuncId,
        // `Some` only when the site proved this exact receiver class — the
        // licence for the class-keyed direct-entry dispatch. See
        // `AsmInst::Call::recv_class`.
        recv_class: Option<ClassId>,
        outer_lfp: Option<Lfp>,
        // A leaf builtin called from a frameless body
        // (`JitContext::leaf_call`), with the body's iseq: the callee runs
        // no Ruby code and reaches no safepoint, so nothing can look for
        // this body's frame while it runs. The call is then no frameless
        // violation: it registers no chain exit, and its error exit
        // materializes the window (`AsmIr::new_error_pure`).
        leaf: Option<ISeqId>,
    ) {
        let window = leaf;
        let leaf = leaf.is_some();
        let evict = if leaf {
            ir.new_evict_leaf()
        } else {
            ir.new_evict()
        };
        let dst = store[callid].dst;
        // Stack check only — no call-site GC/preempt poll. Ruby callees
        // poll at their entry (`InitMethod` / `vm_init`); native callees
        // are bounded between the caller's loop-edge/entry polls.
        self.check_stack_with(ir, leaf);
        // Flush the GP pool up front (folded into `get_using_fpr`), before
        // `set_arguments`. An earlier optimization deferred this for simple,
        // block-less calls — reading args straight from the pool registers and
        // letting a later flush handle it — to skip spilling the dead `dst`/temp
        // args. That deferral proved unsound under register pressure: keeping
        // locals pool-resident through `set_arguments` / `discard` /
        // `clear_above_next_sp` diverged from the up-front-flush semantics
        // (optcarrot `--opt` mis-emulated a few frames in on aarch64 `gp-alloc`,
        // e.g. a wrong PPU value broke the vblank-wait loop), so we always flush
        // before the call now.
        // Snapshot the GP-pool residents *before* the flush inside
        // `get_using_fpr`: after the spill each register still holds its
        // slot's (now home-equal) value, so `set_arguments` can store it
        // straight into the callee frame instead of round-tripping
        // through the just-written stack home — a store-forwarding hop
        // on the call's critical path (fib: the `n-1` / `n-2` argument).
        let arg_hints = self.peek_gp_residents();
        let using_fpr = self.get_using_fpr(ir);
        // stack pointer adjustment
        // -using_fpr.offset()
        ir.fpr_save_cont(using_fpr);
        ir.push(AsmInst::ContFramePc {
            call_site_pc: self.pc().as_ptr() as u64,
            window,
        });
        ir.method_missing_call(&store[callid]);
        self.set_arguments(
            store,
            ir,
            callid,
            bind_fid,
            None,
            false,
            false,
            &arg_hints,
            &[],
        );
        self.discard(dst);
        self.clear_above_next_sp();
        let error = if leaf {
            ir.new_error_pure(self)
        } else {
            ir.new_error(self)
        };
        let mut meta = store[callee_fid].meta();
        if bind_fid != callee_fid {
            // The call goes past the wrapper, which would set the bit.
            meta = meta.as_proc_method();
        }
        ir.push(AsmInst::SetupMethodFrame {
            meta,
            callid,
            outer_lfp,
        });
        ir.push(AsmInst::Call {
            callee_fid,
            recv_class,
            evict,
            pc: self.pc(),
        });
        if !leaf {
            self.chain_exit(ir, evict, using_fpr, dst);
        } else {
            // The tagged pc is gone with the call: a later native call
            // made on a path that does not write the slot must not find
            // it there (`kernel::native_call_site`).
            ir.push(AsmInst::ContFramePc {
                call_site_pc: 0,
                window: None,
            });
        }
        ir.fpr_restore_cont(using_fpr);
        ir.handle_error(error);
        if leaf {
            // Nothing a leaf does captures this frame, defines a method
            // or assigns a constant, so the version guards stand.
            self.def_rax2gp(ir, dst);
            if ir.codegen_mode() {
                ir[evict] = SideExit::Evict(Some((self.pc().next(), self.get_write_back())));
            }
            self.unset_side_effect_guard();
            return;
        }
        // When a capture guard follows (the callee may `move_frame_to_heap`,
        // e.g. by turning a block into a Proc), the result must be homed via
        // the LFP so it follows the frame onto the heap — see
        // `def_rax2acc_capturing`. Otherwise store it rbp-relative.
        if self.no_capture_guard() {
            self.def_rax2gp(ir, dst);
        } else {
            self.def_rax2acc_capturing(ir, dst);
        }
        self.immediate_evict(ir, store, evict, dst);
        self.unset_class_version_guard();
        self.unset_const_version_guard();
        self.unset_side_effect_guard();
    }

    ///
    /// A send whose target is resolved at run time: the residual arm of a
    /// receiver dispatch (see `JitContext::generic_send_eligible` for the
    /// call sites it takes). Deopts ahead of the call when the receiver's
    /// target is one the VM has to handle (`GuardSendResolvable`);
    /// otherwise framed exactly like `send`, with the lookup, the frame
    /// build and the argument binding done at run time.
    ///
    /// *cache* is the site's cache for the class of `self` this is
    /// compiled for, by address (`Store::generic_send_cache`; never freed,
    /// like the other per-site words the backends bake in by address).
    ///
    pub(super) fn generic_send(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        cache: u64,
    ) {
        let admitted = self.generic_send_admit(ir, store, callid, cache, None);
        self.generic_send_call(ir, store, callid, admitted);
    }

    ///
    /// The admission test of a generic send, which
    /// [`Self::generic_send_call`] follows. With *split*, the receivers it
    /// admits for another target than the one given leave for the label
    /// (`AsmInst::GuardSendResolvable`).
    ///
    pub(super) fn generic_send_admit(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        cache: u64,
        split: Option<(Box<[FuncId]>, JitLabel)>,
    ) -> GenericSendAdmitted {
        let callsite = &store[callid];
        let recv = callsite.recv;
        // The run-time binder reads the receiver, the arguments, the
        // keywords and a block argument out of this frame.
        self.write_back_recv_and_callargs(ir, callsite);
        let using_fpr = self.get_using_fpr(ir);
        let deopt = ir.new_deopt(self);
        ir.push(AsmInst::GuardSendResolvable {
            callid,
            recv,
            using_fpr,
            cache,
            deopt,
            split,
        });
        GenericSendAdmitted { using_fpr, cache }
    }

    ///
    /// The call of a generic send: the target
    /// [`Self::generic_send_admit`] admitted, with no Ruby code run since.
    ///
    pub(super) fn generic_send_call(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        GenericSendAdmitted { using_fpr, cache }: GenericSendAdmitted,
    ) {
        let callsite = &store[callid];
        let (recv, dst) = (callsite.recv, callsite.dst);
        let evict = ir.new_evict();
        self.check_stack(ir);
        ir.fpr_save_cont(using_fpr);
        ir.push(AsmInst::ContFramePc {
            call_site_pc: self.pc().as_ptr() as u64,
            window: None,
        });
        self.discard(dst);
        self.clear_above_next_sp();
        let error = ir.new_error(self);
        ir.push(AsmInst::GenericSend {
            callid,
            recv,
            cache,
            error,
            evict,
            pc: self.pc(),
        });
        self.chain_exit(ir, evict, using_fpr, dst);
        ir.fpr_restore_cont(using_fpr);
        ir.handle_error(error);
        if self.no_capture_guard() {
            self.def_rax2gp(ir, dst);
        } else {
            self.def_rax2acc_capturing(ir, dst);
        }
        self.immediate_evict(ir, store, evict, dst);
        self.unset_class_version_guard();
        self.unset_const_version_guard();
        self.unset_side_effect_guard();
    }

    ///
    /// ### in
    /// rdi: receiver: Value
    ///
    fn send_specialized(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        callee_fid: FuncId,
        inlined_entry: JitLabel,
        evict: AsmEvict,
        // The callee takes its `*rest` over as an elided object
        // (`LinkMode::from_caller` with a base): no `Array` is built.
        rest_elided: bool,
        // K1: the callee's forwarding consume routed the literal keywords
        // straight from this frame, and nothing vetoed it: no `**kwrest`
        // Hash is built.
        defer_kw: bool,
        bmethod_outer: Option<Option<Lfp>>,
        // The caller-computed `get_using_fpr` snapshot, taken there so it
        // can also be recorded for the resolve pass (stage 1' — the
        // recorded set must be exactly what `fpr_save_cont` emits).
        using_fpr: UsingFpr,
        // Pre-flush GP-pool residents (captured by the caller alongside
        // `using_fpr`) — see `send`'s direct argument stores.
        arg_hints: &[(GP, SlotId)],
        // The parameters handed over in a register
        // (`JitContext::plan_float_args`), by callee parameter slot.
        float_args: &[(SlotId, FPReg)],
    ) {
        // Stack check only: the specialized callee body compiles its own
        // `InitMethod` entry poll.
        self.check_stack(ir);
        // stack pointer adjustment
        // -using_fpr.offset()
        ir.fpr_save_cont(using_fpr);
        ir.push(AsmInst::ContFramePc {
            call_site_pc: self.pc().as_ptr() as u64,
            window: None,
        });
        ir.method_missing_call(&store[callid]);
        self.set_arguments(
            store,
            ir,
            callid,
            callee_fid,
            None,
            rest_elided,
            defer_kw,
            arg_hints,
            float_args,
        );
        self.discard(store[callid].dst);
        self.clear_above_next_sp();
        let error = ir.new_error(self);
        // A bmethod frame gets its definition-time outer LFP and the
        // proc-method meta bit, as the wrapper gives it.
        let mut meta = store[callee_fid].meta();
        if bmethod_outer.is_some() {
            meta = meta.as_proc_method();
        }
        ir.push(AsmInst::SetupMethodFrame {
            meta,
            callid,
            outer_lfp: bmethod_outer.flatten(),
        });
        ir.push(AsmInst::SpecializedCall {
            entry: inlined_entry,
            evict,
        });
        self.chain_exit(ir, evict, using_fpr, store[callid].dst);
        ir.fpr_restore_cont(using_fpr);
        ir.handle_error(error);
        self.unset_side_effect_guard();
    }

    pub(super) fn compile_yield(&mut self, ir: &mut AsmIr, store: &Store, callid: CallSiteId) {
        self.compile_yield_to(ir, store, callid, None)
    }

    ///
    /// `recv.call(..)` on a Proc as the generic `yield` to it
    /// (`builtins::proc::proc_call_inline`).
    ///
    /// A `Symbol#to_proc` Proc is not yielded to from here: the method it
    /// names would be entered from this frame, with no `Proc#call` frame
    /// for `__callee__` and its relatives to read the Symbol off. The
    /// guard in front deopts on one, and a site that keeps meeting them
    /// is stamped and takes the ordinary call from its recompile on
    /// (`JitContext::pure_helper_miss`, as for a helper that declines).
    ///
    pub(crate) fn compile_proc_call(
        &mut self,
        ir: &mut AsmIr,
        ctx: &JitContext,
        store: &Store,
        callid: CallSiteId,
    ) {
        self.compile_yield_to(ir, store, callid, Some(ctx))
    }

    ///
    /// The generic `yield` at the call site *callid*: to the frame's
    /// block, or, with *proc_call* ([`Self::compile_proc_call`]), to the
    /// Proc that is the site's receiver.
    ///
    fn compile_yield_to(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        proc_call: Option<&JitContext>,
    ) {
        let callinfo = &store[callid];
        let dst = callinfo.dst;
        self.write_back_recv_and_callargs(ir, &callinfo);
        let using_fpr = self.get_using_fpr(ir);
        let error = ir.new_error(self);
        let evict = ir.new_evict();
        let proc = proc_call.map(|ctx| {
            // Before the continuation frame is laid out: the exit resumes
            // the interpreter at this call.
            let recv = callinfo.recv;
            let miss = ctx.pure_helper_miss(self, ir);
            ir.inline(move |r#gen, _, labels, _| {
                let miss = r#gen.deopt_label(
                    labels,
                    miss,
                    crate::jitgen::deopt_log::DeoptCause::Value(GP::Rdi),
                );
                r#gen.guard_block_proc(recv, &miss);
            });
            recv
        });
        // Stack check only: the block body polls at its entry
        // (`InitMethod` / `vm_init`) on every yield.
        self.check_stack(ir);
        // stack pointer adjustment
        // -using_fpr.offset()
        ir.fpr_save_cont(using_fpr);
        ir.push(AsmInst::ContFramePc {
            call_site_pc: self.pc().as_ptr() as u64,
            window: None,
        });
        // A statically simple call site (plain positional arguments) can
        // hand the values to the block via the direct-copy path; the
        // callee side stays dynamic (see
        // `jit_handle_arguments_no_block_for_yield`).
        let simple = callinfo.splat_pos().is_empty()
            && callinfo.kw_args().is_empty()
            && callinfo.hash_splat_pos().is_empty()
            && !callinfo.forwarding
            && callinfo.block_fid.is_none()
            && callinfo.block_arg.is_none();
        let simple = simple.then_some((callinfo.args, callinfo.pos_num));
        // `yield(*vs)` and nothing else: see `AsmInst::Yield::splat`.
        let splat = (callinfo.pos_num == 1
            && callinfo.splat_pos() == [0]
            && !callinfo.kw_may_exists()
            && !callinfo.forwarding
            && callinfo.block_fid.is_none()
            && callinfo.block_arg.is_none())
        .then_some(callinfo.args);
        ir.push(AsmInst::Yield {
            callid,
            simple,
            proc,
            splat,
            error,
            evict,
        });
        self.chain_exit(ir, evict, using_fpr, dst);
        ir.fpr_restore_cont(using_fpr);
        ir.handle_error(error);
        // A yielded block can capture this frame; home the result via the LFP
        // when a capture guard follows (see `def_rax2acc_capturing`).
        if self.no_capture_guard() {
            self.def_rax2gp(ir, dst);
        } else {
            self.def_rax2acc_capturing(ir, dst);
        }
        self.immediate_evict(ir, store, evict, dst);
        self.unset_class_version_guard();
        self.unset_const_version_guard();
        self.unset_side_effect_guard();
    }

    ///
    /// Register this call site for chain deopt (`doc/chain_deopt.md` §2/§9.3),
    /// so the walk can convert a frame suspended here into an interpreter
    /// frame: replay its write-back and rewrite the callee's return-address
    /// slot to the shared VM continuation stub, both from the conversion stub
    /// compiled for this site.
    ///
    /// Call this immediately after the site's call instruction: the write-back
    /// is read off the live state, which must still be the post-`discard(dst)`
    /// state the post-call continuation expects (it stores the result into
    /// `dst` itself).
    ///
    /// Registration is unconditional: chain conversion is the *only* way an
    /// on-stack JIT frame is dropped to the interpreter, so every call and
    /// yield site must be convertible from its return address alone. A site
    /// the table does not know is a site the walk would have to leave
    /// running its compiled body (`doc/chain_deopt.md` §5, §10).
    ///
    fn chain_exit(
        &self,
        ir: &mut AsmIr,
        evict: AsmEvict,
        using_fpr: UsingFpr,
        dst: Option<SlotId>,
    ) {
        let spec = Box::new(ChainExitSpec::new(ir, self, using_fpr, dst));
        ir.push(AsmInst::ChainExit { evict, spec });
    }

    ///
    /// Before a call an inline generator emits itself (`send`,
    /// `Method#call`): drop `dst`, as a compiled call does before it, and
    /// reserve the site's evict id. The generator's code records the call's
    /// return address under it (`set_deopt_with_return_addr`), and
    /// [`Self::inline_call_epilogue`] registers the site for chain deopt.
    /// Without that, a capture reaching this frame through the call
    /// (`send(:eval, ...)`) could not convert it (`convert_for_capture`).
    ///
    pub(crate) fn inline_call_prologue(&mut self, ir: &mut AsmIr, dst: Option<SlotId>) -> AsmEvict {
        self.discard(dst);
        ir.new_evict()
    }

    ///
    /// After the inline call of [`Self::inline_call_prologue`] (whose code
    /// has restored the FPRs and taken the error exit): register the site,
    /// define `dst` from the result, and guard against a capture of this
    /// frame by the callee, as `compile_yield` does.
    ///
    pub(crate) fn inline_call_epilogue(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        evict: AsmEvict,
        using_fpr: UsingFpr,
        dst: Option<SlotId>,
    ) {
        self.chain_exit(ir, evict, using_fpr, dst);
        if self.no_capture_guard() {
            self.def_rax2gp(ir, dst);
        } else {
            self.def_rax2acc_capturing(ir, dst);
        }
        self.immediate_evict(ir, store, evict, dst);
    }

    /// Post-call bookkeeping: fill in the `Evict` side-exit slot this site
    /// reserved, and re-arm the capture guard.
    ///
    /// The name is historical. The `Evict` handler used to be *entered* by
    /// immediate eviction, which overwrote this site's return continuation
    /// with a `jmp` to it; that mechanism is gone (chain conversion is the
    /// only way a suspended frame is dropped to the interpreter), so nothing
    /// branches to the handler any more. The slot is still filled because
    /// `AsmEvict` is the id under which `chain_exit` finds this call's
    /// return address, and `gen_asm` requires every reserved slot to carry a
    /// write-back.
    /// Point the call's evict exit at the next instruction and, unless the
    /// frame is proven uncaptured, follow the call with a capture guard.
    ///
    /// When the next instruction only returns `dst` or `self`, a captured
    /// frame need not deopt: that `ret` reads nothing but the one slot. A
    /// result stored to a slot went through the LFP (`def_rax2acc_capturing`,
    /// `def_return_store_guarded`), so a captured frame has it copied from
    /// the live (heap) copy back into the stack slot the `ret` reads, and
    /// both paths go on to the compiled `ret`. (A block the callee keeps as
    /// a Proc — `super() { }` into `Hash#initialize` storing a default proc
    /// — promotes the frame on every call, which made this `ret` deopt every
    /// time.) Only for a frame with no lexical parent in the compile (a
    /// method, or the root): a block's capture promotes its outer frames
    /// too, and the code after a block's `ret` reads theirs.
    fn immediate_evict(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        evict: AsmEvict,
        dst: Option<SlotId>,
    ) {
        let next_pc = self.pc().next();
        // The analysis pass has no exit table to fill (`AsmIr::new_label`).
        if ir.codegen_mode() {
            ir[evict] = SideExit::Evict(Some((next_pc, self.get_write_back())));
        }
        self.capture_guard_after_call(ir, store, dst);
    }

    ///
    /// The capture half of [`Self::immediate_evict`]: when the call may
    /// have moved this frame to the heap, re-prove that it did not before
    /// the stack copy is read again.
    ///
    pub(super) fn capture_guard_after_call(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        dst: Option<SlotId>,
    ) {
        let next_pc = self.pc().next();
        if self.no_capture_guard() {
            return;
        }
        if self.lexical_outer().is_none()
            && let TraceIr::Ret(ret) = TraceIr::from_pc(next_pc, store)
            && (Some(ret) == dst || ret == SlotId::self_())
        {
            // `self` never changes, and a constant or Float result is not
            // read from the slot.
            if ret != SlotId::self_() && matches!(self.mode(ret), LinkMode::S(_)) {
                ir.push(AsmInst::ReloadIfCaptured(ret));
            }
        } else {
            let deopt = ir.new_deopt_with_pc(self, next_pc);
            ir.guard_capture(deopt);
        }
        // The guard's meta check also catches ancestor promotions (the
        // tombstone bit), so it re-proves the whole lexical chain.
        self.set_lexical_no_capture_guard();
    }

    #[allow(non_snake_case)]
    fn callsite_exists_F(&self, store: &Store, callid: CallSiteId) -> bool {
        let callsite = &store[callid];
        let args = callsite.args;
        let pos_num = callsite.pos_num;
        let kw_pos = callsite.kw_pos;
        let kw_num = callsite.kw_len();
        (args..args + pos_num).any(|reg| matches!(self.mode(reg), LinkMode::F(_)))
            || (kw_pos..kw_pos + kw_num).any(|reg| matches!(self.mode(reg), LinkMode::F(_)))
    }

    ///
    /// Set positional and keyword arguments for callee.
    ///
    /// K1: the per-callee-kw-param caller source slots when this frame's
    /// deferred literal keywords statically bind to `callee`'s keyword
    /// declaration: every passed name declared, every required name
    /// passed, and no `**kwrest` on the callee (a leftover hash would
    /// need building). `route[i]` feeds callee kw param `i` (at
    /// `kw_reg_pos() + i`); `None` 0-fills an absent optional keyword so
    /// the callee prologue runs its default.
    fn kw_forward_route(
        &self,
        _callsite: &CallSiteInfo,
        callee: &FuncInfo,
    ) -> Option<Box<[Option<SlotId>]>> {
        let df = self.deferred_forward_info()?;
        if callee.kw_rest().is_some() {
            return None;
        }
        let kw_names = callee.kw_names();
        let Some((_, kw_pos, names)) = df.kw.as_ref() else {
            // The caller passed no keywords at all: routable iff every
            // callee keyword is optional — an all-None route 0-fills
            // them so their defaults run. (A required keyword must
            // raise, which only the generic path does.)
            if (0..kw_names.len()).any(|i| callee.kw_is_required(i)) {
                return None;
            }
            return Some(vec![None; kw_names.len()].into_boxed_slice());
        };
        if !names.iter().all(|n| kw_names.contains(n)) {
            return None;
        }
        let route: Box<[Option<SlotId>]> = kw_names
            .iter()
            .map(|pn| names.iter().position(|n| n == pn).map(|idx| *kw_pos + idx))
            .collect();
        for (i, r) in route.iter().enumerate() {
            if callee.kw_is_required(i) && r.is_none() {
                return None;
            }
        }
        Some(route)
    }

    ///
    /// Fill the callee's frame with the call site's arguments. An elided
    /// object among them (`doc/escape_analysis.md`) is handed over as the
    /// `nil` its `V` parameter slot physically holds (the callee's entry
    /// state knows the object; a specialized callee only, through
    /// `LinkMode::from_caller` — every other path materialized them
    /// beforehand), and the same for the whole `*rest` when
    /// `rest_elided`. The elements stay in this frame, spilled.
    ///
    pub(super) fn set_arguments(
        &mut self,
        store: &Store,
        ir: &mut AsmIr,
        callid: CallSiteId,
        callee_fid: FuncId,
        // `Some` for a `yield` (the callee is a block and its frame's
        // `self` comes from `SetupYieldFrame`), not a method call. The
        // flag is `JitContext::yield_lone_arg`'s: a lone immediate
        // argument is bound without being asked for `to_ary`.
        yield_site: Option<bool>,
        rest_elided: bool,
        defer_kw: bool,
        arg_hints: &[(GP, SlotId)],
        // The parameters handed over in a register
        // (`JitContext::plan_float_args`), by callee parameter slot.
        float_args: &[(SlotId, FPReg)],
    ) {
        let callee = &store[callee_fid];
        let callsite = &store[callid];
        let simple = store.is_simple_call(callee_fid, callid);
        if simple {
            let args = callsite.args;
            let pos_num = callsite.pos_num;
            let kw_pos = callsite.kw_pos;
            let kw_num = callsite.kw_len();

            let (filled_req, filled_opt, filled_post, rest_len) = callee.apply_args(pos_num);
            let stack_offset = if self.callsite_exists_F(store, callid)
                || callee.is_rest()
                || callee.kw_rest().is_some()
            {
                callee.get_offset() as i32
            } else {
                0
            };
            ir.reg_sub(GP::Rsp, stack_offset);

            // Direct stores for required args whose slot was GP-pool
            // resident at the pre-flush snapshot: the register still
            // holds the slot's home-equal value, so store it straight
            // into the callee frame, skipping the reload of the home the
            // flush just wrote (a store-forwarding hop on the call's
            // critical path). Emitted *first*, before anything that can
            // issue a C call (block-arg write-back, float boxing in the
            // generic fills), which would clobber the pool — and R11 is
            // excluded, the `ContFramePc` scratch already emitted above.
            // Restricted to the required positionals: the later fill
            // kinds can interleave calls, so their hints may be stale.
            let hinted = |slot: SlotId| {
                arg_hints
                    .iter()
                    .find(|(reg, s)| *s == slot && *reg != GP::R11)
                    .map(|(reg, _)| *reg)
            };
            let mut direct_filled = vec![];
            for i in filled_req.clone() {
                if callsite.lead_at(args + i).is_none()
                    && let Some(reg) = hinted(args + i)
                {
                    let ofs = stack_offset - (LFP_ARG0 + (8 * i) as i32);
                    ir.reg2rsp_offset(reg, ofs);
                    direct_filled.push(i);
                }
            }

            // write back block argument.
            if let Some(block_arg) = callsite.block_arg {
                self.write_back(ir, block_arg, Keep::All);
            }

            // fill self.
            let ofs = stack_offset - LFP_SELF;
            self.fetch_for_callee(ir, callsite.recv, ofs);

            let req = filled_req.len();
            let opt = filled_opt.len();
            let post = filled_post.len();

            // fill required params.
            for i in filled_req {
                if direct_filled.contains(&i) {
                    continue;
                }
                // Handed over in a register instead. The slot still gets
                // a real `nil`: nothing has ever written this stack
                // address in this frame, and the frame is scannable from
                // the moment it is linked, so leaving it would hand the
                // collector whatever the previous frame left there. Same
                // reasoning as the elided rest below, and just as cheap
                // — an immediate store, no boxing call.
                let ofs = stack_offset - (LFP_ARG0 + (8 * i) as i32);
                self.fetch_arg_for_callee(ir, callsite, args + i, ofs);
            }
            if req != callee.req_num() {
                for i in req..callee.req_num() {
                    let ofs = stack_offset - (LFP_ARG0 + (8 * i) as i32);
                    ir.u64torsp_offset(NIL_VALUE, ofs);
                }
            }

            // fill optional params.
            for i in filled_opt {
                let reg = args + req + (i - callee.req_num());
                let ofs = stack_offset - (LFP_ARG0 + (8 * i) as i32);
                self.fetch_arg_for_callee(ir, callsite, reg, ofs);
            }
            if opt != callee.opt_num() {
                for i in callee.req_num() + opt..callee.reqopt_num() {
                    let ofs = stack_offset - (LFP_ARG0 + (8 * i) as i32);
                    ir.zero2rsp_offset(ofs);
                }
            }

            // fill a rest param.
            if callee.is_rest() {
                let ofs = stack_offset - (LFP_ARG0 + (8 * (callee.reqopt_num())) as i32);
                if rest_elided {
                    // The callee's entry holds the rest as an elided
                    // object over these source slots
                    // (`VirtualSrc::CallerSlots`), so no `Array` is built
                    // here. Spill the source range so it is
                    // memory-resident for the callee's reads and its
                    // deopt-time materialization, and store a real `nil`
                    // into the rest slot (keeps the frame GC-safe).
                    self.write_back_range(ir, args + req + opt, rest_len as u16);
                    ir.u64torsp_offset(NIL_VALUE, ofs);
                } else if rest_len == 0 && callee.native_rest_optional() {
                    // A variadic native takes an empty overflow as `None`
                    // (`Lfp::variadic_args`), as the runtime binding does
                    // (`runtime::args`): an empty Array here was one
                    // allocation per call of every C extension method
                    // declared with arity -1 (`StringIO#write`).
                    ir.zero2rsp_offset(ofs);
                } else {
                    self.fetch_rest_for_callee(ir, args + req + opt, rest_len, ofs);
                }
            }

            // fill post params.
            let start = filled_post.start;
            for i in filled_post {
                let reg = args + (pos_num - post) + (i - start);
                let ofs = stack_offset - (LFP_ARG0 + (8 * i) as i32);
                self.fetch_arg_for_callee(ir, callsite, reg, ofs);
            }
            // The elided arguments are the callee's now: their element
            // slots stay spilled where they are for the call's duration
            // (above this frame's stack top, out of the way of anything
            // this frame does before the call returns), and the argument
            // slots are dead once it does.
            for slot in args..args + pos_num {
                if let Some(src) = self.take_virtual(slot) {
                    self.discard_dead_elements(src, slot);
                }
            }
            if post != callee.post_num() {
                for i in start + post..start + callee.post_num() {
                    let ofs = stack_offset - (LFP_ARG0 + (8 * i) as i32);
                    ir.u64torsp_offset(NIL_VALUE, ofs);
                }
            }

            // Last: everything above can call out (a block-arg write
            // back, a rest `Array`, a boxed float), and a call takes the
            // whole pool with it.
            for (param, dst) in float_args {
                let i = param.0 as usize - 1;
                let src = match self.mode(args + i) {
                    LinkMode::F(x) | LinkMode::Sf(x, _) => x,
                    // A temp, so nothing between the plan and here could
                    // have widened it — see `plan_float_args`.
                    mode => unreachable!("float-passed argument is not fpr-resident: {mode:?}"),
                };
                self.use_as_float_at(args + i);
                ir.float_arg_move(src, *dst);
            }

            // fill keyword arguments
            let kw_args = &callsite.kw_args();
            let mut used_kw = vec![];
            for (i, param_name) in callee.kw_names().iter().enumerate() {
                let ofs = stack_offset - (LFP_SELF + (callee.kw_reg_pos() + i).0 as i32 * 8);
                match kw_args.get(param_name) {
                    Some(i) => {
                        used_kw.push(*i);
                        let slot = kw_pos + *i;
                        self.fetch_for_callee(ir, slot, ofs);
                    }
                    None => {
                        ir.zero2rsp_offset(ofs);
                    }
                }
            }

            // The literal keywords the callee declares no parameter for:
            // they go into its `**kwrest`, in source order. Walked by
            // entry rather than by window index — the window has one
            // register per keyword *source*, and a key written twice
            // (`f(a: 1, a: 2)`) holds two of them but one entry, which
            // names the later, winning register.
            let mut rest_kw = vec![];
            for (k, offset) in callsite.kw_args().iter() {
                if !used_kw.contains(offset) {
                    rest_kw.push((kw_pos + *offset, *k));
                }
            }

            // fill kw rest param.
            if let Some(kw_rest) = callee.kw_rest() {
                let ofs = stack_offset - (LFP_SELF + kw_rest.0 as i32 * 8);
                if defer_kw && !rest_kw.is_empty() {
                    // K1: the specialized trampoline body source-routed
                    // these literal keywords straight from our slots;
                    // store the same GC-safe `nil` the elided rest
                    // gets. Spill the kw window first so it is
                    // memory-resident for the routed reads and for a
                    // deopt-time Hash rebuild (`forward_kwrest`
                    // write-back), exactly as the elided rest spills
                    // its positional window.
                    self.write_back_range(ir, kw_pos, kw_num as u16);
                    ir.u64torsp_offset(NIL_VALUE, ofs);
                } else {
                    self.fetch_kwrest_for_callee(ir, rest_kw, ofs);
                }
            }

            ir.reg_add(GP::Rsp, stack_offset);
        } else if let Some(fill) = yield_site
            .and_then(|imm_scalar| yield_fill(callsite, callee, imm_scalar))
            .and_then(|fill| yield_frame_fill(callee, callsite.args, fill))
        {
            // `yield v` into a plain multi-parameter block (`h.each { |k, v| .. }`
            // receiving one `[k, v]` pair): block-style single-Array auto-splat.
            // `single_arg_expand` makes `is_simple_call` false, so without this
            // arm every such yield pays the generic runtime-call binding — and
            // this is the argument shape every `each`-style Ruby builtin yields
            // on every element. And `yield(x.., *vs)`, whose values bind to a
            // block the same way: loosely, whatever their number.
            //
            // The lowering peels the common cases in line: when the value
            // is an Array (by ty, as the runtime's `check_single_arg_expand`
            // decides it), its elements fill the parameters directly —
            // nil-filled past the end, extras dropped or made the rest.
            // A lone value of a class that never converts with `to_ary`
            // (`runtime::yield_arg_is_scalar`; an immediate without asking
            // when `imm_scalar`) is the first parameter, the others nil.
            // Anything else — an object whose `#to_ary` may run arbitrary
            // code, a splat of something that is not an Array — branches to
            // the same generic runtime helper the arm below uses, so
            // semantics never depend on the fast path.
            //
            // A `yield` only: the in-line fill stores the parameters and
            // nothing else, which is a whole frame for a block (its `self`
            // is `SetupYieldFrame`'s) and not for a method, whose `self`
            // the binder stores. A method call that binds through a
            // block-style `FuncInfo` takes the generic arm, which does.
            //
            // An Array into post parameters is left to the runtime, which
            // knows every distribution (`YieldFrameFill::spread`).
            let operand = callsite.args + fill.fill.lead();
            if fill.fill.splat.is_some() {
                self.materialize_virtual_args(ir, callsite);
            }
            self.write_back_recv_and_callargs(ir, callsite);
            self.load(ir, operand, GP::Rdi);
            let error = ir.new_error(self);
            ir.push(AsmInst::YieldArrayExpand {
                callid,
                callee_fid,
                fill: Box::new(fill),
            });
            ir.handle_error(error);
        } else if callsite.forwarding
            && callsite.pos_num >= 1
            && callsite.splat_pos() == [callsite.pos_num - 1]
            && callee.post_num() == 0
            && callee.reqopt_num() + 1 >= callsite.pos_num
            // A bare `**kwrest` is fine — the lowering stores `nil` into
            // that slot, exactly as the runtime's `store_empty_kw_rest`
            // does. Requiring the call site to carry keyword syntax is
            // what preserves ruby2_keywords (see `forwarded_fast_path_ok`
            // in runtime/args.rs, which this mirrors); a `...` forward
            // always carries the `**kwrest` hash-splat.
            //
            // K1: a callee that *declares* keywords is also allowed when
            // the frame's deferred literal keywords statically bind to
            // that declaration (`kw_forward_route`); the deferred match
            // below couples the routing with the rest source-routing.
            && (callee.no_keyword()
                || (callee.kw_names().is_empty() && callsite.kw_may_exists())
                || (callsite.kw_may_exists()
                    && self.kw_forward_route(callsite, callee).is_some()))
            // A block-style callee auto-splats a lone Array argument
            // (`single_arg_expand`); the direct fills below do not model
            // that, so leave those to the generic path — matching the
            // runtime's own fast-path gate.
            && !callee.single_arg_expand()
            // An *implicit* rest (`|a,|`) does not accept extra args, so
            // the "surplus goes to the rest" reasoning below needs an
            // explicit `*rest`.
            && (!callee.is_rest() || callee.is_explicit_rest())
        {
            // Forwarding `g(x.., ...)` where `g` takes only required (and
            // possibly optional) positionals and the only splat is the
            // trailing `...` rest (`splat_pos == [pos_num-1]`). Applies
            // to iseq and native callees alike — a native's callee-frame
            // protocol is identical (fixed slots, None for an absent
            // optional; `Class#new`'s forward to a native `initialize`
            // such as `BasicObject#initialize` lands here). The
            // `lead_num = pos_num-1` leading args sit at `callsite.args ..`,
            // the `...` Array at `args + lead_num`; copy both straight into
            // the callee frame instead of re-parsing via the runtime.
            // `reqopt_num()+1 >= pos_num` ensures `reqopt_num() >= lead_num`.
            let recv = callsite.recv;
            let args = callsite.args;
            let lead_num = callsite.pos_num - 1;
            let kwrest_guard = callsite.hash_splat_pos().first().copied();
            // K1: the deferred literal keywords' static binding to the
            // callee declaration (None when the frame defers no keywords
            // or they don't bind; the arm gate only admits a
            // kw-declaring callee in the bound case).
            let kw_route = self.kw_forward_route(callsite, callee);
            // A deferral carrying keywords routes them together with the
            // rest window or not at all: the routed reads go straight to
            // the caller frame, which is only sound while the caller-side
            // skip (one flag covers the array and the hash) is in force.
            // The routed keywords must come through this callsite's own
            // `**kwrest` hash-splat slot.
            let deferred_kw_ok = match self.deferred_forward_info().and_then(|df| df.kw.as_ref()) {
                None => true,
                Some((kwrest_local, _, _)) => {
                    kw_route.is_some() && kwrest_guard == Some(*kwrest_local)
                }
            };
            // D1: if `f`'s `...` rest `Array` is still an elided object
            // (handed over by `f`'s caller, `VirtualSrc::CallerSlots`),
            // route the copy straight from the caller's source slots.
            // Only when the forwarded arity statically binds to `g`'s
            // positional params — `req <= lead+len`, no post, and the
            // surplus over `req+opt` either absorbed by an explicit
            // `*rest` or absent — so the whole fill layout (copied slots,
            // None-filled optionals whose defaults the callee prologue
            // runs, and the rest `Array`'s contiguous source window) is a
            // compile-time constant and no `ArgumentError`-shaped case
            // remains. Also only for the `g(*rest, **kwrest, &blk)`
            // trampoline shape (`kwrest_guard.is_some()`; the structural
            // gate guarantees no kw reaches `f`, so the forwarded
            // `**kwrest` is nil). `ir.set_kw_routed` makes the
            // caller skip `create_array`. The annotation is NOT cleared:
            // the window's and the `g` call's own side exits must still
            // rebuild the array for an interpreter resuming inside `f`.
            // The routed fill has no `**kwrest` guard, so the forwarded
            // `**kwrest` must be statically empty or K1-routed: a K1
            // trampoline's (`deferred_kw_ok` above), or `f`'s own when
            // `f`'s caller passed no keyword it leaves to it (the frame's
            // `caller_kw` table). Otherwise — `f` has more than one basic
            // block, so no K1 deferral, and was called with keywords —
            // the slot holds them, and the eager fill below forwards them.
            let kwrest_empty = self.deferred_forward_info().is_some()
                || kwrest_guard.is_some_and(|k| {
                    self.caller_kw_table()
                        .is_some_and(|(local, table)| *local == k && table.is_empty())
                });
            let deferred_src = match self.virtual_at(args + lead_num) {
                Some(VirtualSrc::CallerSlots {
                    src,
                    len,
                    base: SlotBase::SavedFp,
                }) if {
                    let n = lead_num + len as usize;
                    callee.req_num() <= n && (callee.is_rest() || n <= callee.reqopt_num())
                } && kwrest_guard.is_some()
                    && kwrest_empty
                    && deferred_kw_ok =>
                {
                    ir.set_kw_routed();
                    Some((src, len))
                }
                _ => {
                    // Not source-routed (slot/arity/kwrest mismatch):
                    // this forwarding consume reads `f`'s rest slot as a
                    // real `Array` (built here if it is still elided),
                    // so veto the caller-side kw skip.
                    if self.deferred_forward_info().is_some() {
                        ir.set_kw_vetoed();
                    }
                    // The eager fill reads the `**kwrest` slot as a real
                    // `Hash` (or `nil` for none); no local holds an elided
                    // object, so it is one already.
                    self.materialize_virtual_args(ir, callsite);
                    None
                }
            };
            if deferred_src.is_some() {
                // The rest slot stays elided (`LinkMode::V`): the routed
                // fill reads the caller's window, never that slot, and a
                // side exit under the call rebuilds the `Array` from the
                // same window (`WriteBack::virtual_obj`).
                self.write_back(ir, recv, Keep::All);
                self.write_back_range(ir, args, lead_num as u16);
                self.write_back_range(ir, callsite.kw_pos, callsite.kw_len() as u16);
                if let Some(block_arg) = callsite.block_arg {
                    self.write_back(ir, block_arg, Keep::All);
                }
            } else {
                self.write_back_recv_and_callargs(ir, callsite);
            }
            if deferred_src.is_some() {
                // D1/K1 cannot fail: the gate proved the fill layout is a
                // compile-time constant, so the lowering has no length
                // guard, no fallback, and no call that can raise. Emit it
                // without an error side exit — a `HandleError` here would
                // test a constant-`nil` sentinel against a handler nothing
                // can ever branch to.
                ir.push(AsmInst::SetArgumentsForwarded {
                    callid,
                    callee_fid,
                    recv,
                    args,
                    lead_num,
                    kwrest_guard,
                    deferred_src,
                    kw_route,
                });
            } else if !callee.kw_names().is_empty() {
                // K1 admitted a kw-declaring callee but the deferral did
                // not activate: the keywords live in the real kwrest
                // Hash, which only the generic path binds.
                let error = ir.new_error(self);
                ir.push(AsmInst::SetArguments { callid, callee_fid });
                ir.handle_error(error);
            } else if !callsite.kw_args().is_empty() || callsite.hash_splat_pos().len() > 1 {
                // The site passes keywords the in-line fill's one guard
                // (`kwrest_guard`, a nil `**kwrest`) does not see: the
                // zsuper of `def m(*a, k: 1)` passes `k:`. They become
                // the callee's keywords or its last positional argument,
                // which the forwarding helper's keyword path binds.
                // (Not `kw_len()`, which counts the `**kwrest` register
                // every `g(...)` has: that one is what the guard reads.)
                let error = ir.new_error(self);
                ir.push(AsmInst::SetArgumentsForwardedHelper { callid, callee_fid });
                ir.handle_error(error);
            } else {
                // Eager (the `...` Array really was materialized): the
                // bind length is only known at run time. The lowering
                // takes any length the callee does — a range for one with
                // optional parameters, a lower bound for one with a
                // `*rest` — and initializes a bare `**kwrest` slot once it
                // has seen that no keyword is forwarded (`kwrest_guard`);
                // what it leaves goes to the forwarding helper
                // (`jit_forwarded_set_arguments`).
                let error = ir.new_error(self);
                ir.push(AsmInst::SetArgumentsForwarded {
                    callid,
                    callee_fid,
                    recv,
                    args,
                    lead_num,
                    kwrest_guard,
                    deferred_src,
                    kw_route: None,
                });
                ir.handle_error(error);
            }
        } else if callsite.forwarding
            && callsite.splat_pos().len() == 1
            && callsite.splat_pos()[0] < callsite.pos_num
            && (callee.no_keyword() || (callee.kw_names().is_empty() && callsite.kw_may_exists()))
        {
            // Forwarding with a single splat at any position — `g(x.., ...)`
            // (trailing) or implicit `super` of a `def m(a,*r,z)` method
            // (splat before post params). Handled by the specialized
            // runtime helper, which skips the generic CallSiteInfo
            // re-parse on the common no-forwarded-kw path (building
            // lead ++ splat-array ++ post directly) and delegates the
            // subtle kw case to the proven generic. Native callees share
            // the same callee-frame protocol (rest natives get their rest
            // Array materialized by the same `fill_positional_args`).
            //
            // A callee whose only keyword surface is a bare `**kwrest`
            // (no declared keyword names) is admitted too, *provided the
            // call site itself carries keyword syntax*: the helper's
            // runtime core then checks whether keywords are actually
            // being forwarded and stores `nil` into the kwrest slot when
            // they are not — the same value the generic path would
            // write. `Struct#initialize` is exactly this shape (rest +
            // kwrest, for `keyword_init:`) and a `...` forward always
            // carries the `**kwrest` hash-splat, so this is what keeps
            // `S.new(...)` off the generic re-parse.
            //
            // The `kw_may_exists()` requirement is what keeps
            // ruby2_keywords correct: promotion of a flagged trailing
            // Hash into the callee's keywords only happens when the call
            // site passes no keywords of its own (`r2k_promote` in
            // `set_callee_frame_arguments`), and the fast path does not
            // implement it. Forwarding call sites without keyword syntax
            // — `ruby2_keywords def t(*args); super; end`, or a
            // delegating block's `target(*args, **kwargs)` — must keep
            // taking the generic path.
            // Array-path forwarding consume (callee with opt/post/rest):
            // it reads `f`'s rest slot as a real `Array`, and its
            // `**kwrest` as a real `Hash`.
            if self.deferred_forward_info().is_some() {
                ir.set_kw_vetoed();
            }
            // A `**h` operand is never elided: only a positional argument
            // can be handed over, and every other read builds the object
            // first (`JitContext::settle_virtuals`).
            self.materialize_virtual_args(ir, callsite);
            self.write_back_recv_and_callargs(ir, callsite);
            let error = ir.new_error(self);
            ir.push(AsmInst::SetArgumentsForwardedHelper { callid, callee_fid });
            ir.handle_error(error);
        } else if !callsite.forwarding
            && callsite.pos_num >= 1
            && callsite.splat_pos() == [callsite.pos_num - 1]
            && (!callsite.kw_may_exists()
                || (callsite.kw_args().is_empty() && callsite.hash_splat_pos().len() == 1))
            && callee.post_num() == 0
            && !callee.single_arg_expand()
            && callee.reqopt_num() + 1 >= callsite.pos_num
            && (!callee.is_rest() || callee.is_explicit_rest())
            && (0..callee.kw_names().len()).all(|i| !callee.kw_is_required(i))
        {
            // Plain trailing-splat call `g(x.., *ary)` into a callee
            // without post parameters — `item_check(*node)`-style
            // recursion is this shape on every call, and so is every
            // `o.m(*args)` of a delegator. The eager
            // `SetArgumentsForwarded` lowering fits it: if at run time
            // the splat operand is an `Array` of a length the callee
            // takes (`FuncInfo::splat_layout`: exactly
            // `req_num - lead_num` for a req-only callee, up to
            // `reqopt_num - lead_num` with optional parameters, any
            // number from `req_num - lead_num` with an explicit `*rest`),
            // the leading args and the elements copy straight into the
            // callee frame, natives included (same frame protocol); any
            // other length or a non-Array operand (whose bind may coerce
            // or raise) falls back to the generic runtime inside the
            // emitted code. The site passes no keyword (`kw_may_exists`),
            // or its one keyword source is a `**h` — `g(*args, **opts)`,
            // what a delegator that also looks at `args` is made of —
            // which the lowering reads first (`kwrest_guard`): nil or an
            // empty Hash passes nothing, anything else is the runtime's.
            // Either way the callee's keyword
            // parameters are all left unbound — which a required keyword
            // forbids (the runtime raises for it). An Array whose last
            // element is a `ruby2_keywords` Hash still carries keywords
            // in flight: the lowering leaves that Array to the runtime
            // too. An *implicit* rest (`|a,|`) takes no surplus, and a
            // block-style callee auto-splats a lone Array
            // (`single_arg_expand`); neither is modelled. A
            // non-forwarding splat operand is an ordinary evaluated slot,
            // so no source routing applies either.
            self.materialize_virtual_args(ir, callsite);
            self.write_back_recv_and_callargs(ir, callsite);
            let error = ir.new_error(self);
            ir.push(AsmInst::SetArgumentsForwarded {
                callid,
                callee_fid,
                recv: callsite.recv,
                args: callsite.args,
                lead_num: callsite.pos_num - 1,
                kwrest_guard: callsite.hash_splat_pos().first().copied(),
                deferred_src: None,
                kw_route: None,
            });
            ir.handle_error(error);
        } else {
            // Generic path. A forwarding call here (e.g. native callee
            // such as `Array.new`'s `o.__send__(:initialize, ...)`, or
            // a leading-arg forward like `File.read(@path, ...)`) reads
            // `f`'s rest slot as a real `Array` via the runtime
            // `jit_generic_set_arguments`, so veto the skip.
            if callsite.forwarding && self.deferred_forward_info().is_some() {
                ir.set_kw_vetoed();
            }
            self.materialize_virtual_args(ir, callsite);
            self.write_back_recv_and_callargs(ir, callsite);
            let error = ir.new_error(self);
            ir.push(AsmInst::SetArguments { callid, callee_fid });
            ir.handle_error(error);
        }
    }
}

#[cfg(test)]
mod tests;
