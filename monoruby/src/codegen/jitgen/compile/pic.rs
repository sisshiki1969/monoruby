//! Polymorphic inline cache: an N-way class dispatch for a send the VM saw
//! reaching several targets or requiring receiver-specific inline code.
//!
//! The class-set guard (`GuardClassIn`, emitted by `pmc_same_target_classes`)
//! already covers polymorphic sites whose classes all resolve to **one**
//! method — `Kernel#is_a?`, `Kernel#nil?` and friends. It cannot cover a site
//! whose classes resolve to different bodies: one guard admitting the whole
//! set would then run the wrong one. Those sites keep a single-class guard and
//! deopt on every off-class receiver, for the rest of the run.
//!
//! ```text
//!         load recv -> rdi
//!         guard_class_version                 (one, dominating every arm)
//!         br_class_ne rdi, C0 -> L1
//!         <call C0#name>
//!         br merge
//!   L1:   br_class_ne rdi, C1 -> L2
//!         <call C1#name>
//!         br merge
//!   L2:   guard_class rdi, C2 -> deopt        (last arm; a miss here is a
//!         <call C2#name>                       class the VM never observed)
//!   merge:
//! ```
//!
//! The merge is the shared intra-block one (`compile/dispatch.rs`): declared
//! before the arms, bridged to from each. An earlier version of this file
//! had no such merge and instead demanded that every arm land in an
//! *equivalent* state, backing the whole chain out when they did not. That
//! restriction is what forced the gate down to argument-less sends — and it
//! still let sites through whose arms diverged in practice (a const-folding
//! `def v = 1` against a calling one), which then simply declined. With a
//! declared merge the arms may differ freely, so the gate only has to exclude
//! shapes that are unsound or that would abort the compile.
//!
//! **Scope.** Method-call deopts are a small share of what the JIT actually
//! loses: across optcarrot, rubykon, rubyboy, erubi, etanni and plb2 they are
//! ~15k against ~4.1M for binary operators. This is not where the time is —
//! the same dispatch shape applied to `+` / `<` / `==` is. What this buys is
//! the mechanism, and `compile/dispatch.rs` is deliberately the part that
//! generalizes.
//!
//! The gate is correspondingly quiet in practice: a run of rubykon compiles
//! 12 chains, of which the one that matters is `MCTS::Node#backpropagate`'s
//! `node.root?` (5,101 deopts before, none after). The dominant refusal is
//! not any of the shape rules below but "the PMC holds one class" — a site
//! whose receiver the abstract state cannot pin down, yet which the VM only
//! ever saw take one class, is monomorphic and rightly keeps its single
//! guard.

use super::{method_call::RecvMissMode, *};
use crate::executor::inline::InlineFuncInfo;

///
/// Maximum number of dispatch arms.
///
/// The chain is a linear compare sequence, so every arm taxes the ones ahead
/// of it; and the observation source cannot describe more classes than the
/// [`PMC_WAYS`] it keeps.
///
const PIC_WAYS: usize = PMC_WAYS;

///
/// One dispatch arm: the target, and every observed receiver class that
/// resolves to it.
///
/// Arms normally group by `FuncId`. Classes that share a target can
/// share an arm, so a site like `Kernel#nil?` seen on four classes emits one
/// call sequence behind a four-class membership test rather than four copies
/// of the same sequence. It also means the arm cannot refine the receiver to
/// a single class unless it holds exactly one — see `single_class`.
///
struct PicGroup {
    func_id: FuncId,
    visibility: Visibility,
    classes: Vec<CachedClass>,
    /// A profile hint, never a proof. Binary sites record operand pairs.
    arg_class: Option<CachedClass>,
    /// False when even a later class with this same target needs a separate arm.
    foldable: bool,
}

impl PicGroup {
    /// The class every receiver reaching this arm has, when there is only
    /// one. `None` for a multi-class arm, which may not refine the state and
    /// so may only fire class-independent inline generators.
    fn single_class(&self) -> Option<CachedClass> {
        match self.classes.as_slice() {
            [class] => Some(*class),
            _ => None,
        }
    }
}

///
/// What `pic_groups` decided for a site: the arms, and what the last arm's
/// miss should do.
///
struct PicPlan {
    groups: Vec<PicGroup>,
    /// PMC entries that got no arm (their target cannot be called from an
    /// arm: unresolvable, visibility-blocked, capturing, block-arg callee,
    /// non-canonical accessor shape). They deopt plainly, as they did under
    /// the monomorphic guard — and a rebuild would drop them again, so
    /// their miss must never be the one that requests it.
    dropped: Vec<CachedClass>,
    /// Whether a miss on a class the PMC has *not* seen can still be
    /// recorded: the PMC has a free way and has not overflowed. Only then
    /// can a rebuild produce a different chain, so only then is the last
    /// arm's miss worth a recompile.
    can_learn: bool,
}

impl<'a> JitContext<'a> {
    ///
    /// The dispatch arms for *callid*, or `None` when the site is not a
    /// polymorphic-inline-cache candidate.
    ///
    /// Every refusal happens here, before a single instruction is emitted.
    /// That is a requirement, not tidiness: once the chain is under way an arm
    /// that bailed would leave the emitted arms ahead of it stranded, and
    /// unlike the class-set guard there is no single-instruction fallback to
    /// rewrite it as.
    ///
    fn pic_groups(&mut self, callid: CallSiteId) -> Option<PicPlan> {
        // Temporary diagnosis (logging builds only): name every refusal, so a
        // polymorphic site that stays on the deopting mono guard can be
        // attributed to the exact gate that turned it away.
        macro_rules! refuse {
            ($why:literal) => {{
                #[cfg(feature = "deopt")]
                eprintln!(
                    "### pic refuse [{}] {}",
                    $why,
                    self.store[callid].name.map_or_else(
                        || "?".to_string(),
                        |n| format!("{:?}", n)
                    )
                );
                return None;
            }};
        }
        let callsite = &self.store[callid];
        let Some(name) = callsite.name else {
            refuse!("no-name")
        };
        // A block argument makes the callee able to capture the frame, and
        // `locals_to_S` inside one arm would describe a frame layout the other
        // arms do not share.
        if callsite.block_fid.is_some() {
            refuse!("block-fid")
        }
        let pmc = &callsite.pmc;
        let observations = pmc.observations();
        let can_learn = pmc.entries().len() < PMC_WAYS && pmc.overflow() == 0;
        // A send has one entry per receiver, but binary sites can have
        // several RHS classes for the same receiver. Count that receiver
        // once and retain an argument hint only for a stable pair.
        let mut classes: Vec<(CachedClass, u32, Option<CachedClass>)> =
            Vec::with_capacity(pmc.entries().len());
        for e in pmc.entries() {
            if let Some((_, count, arg)) = classes.iter_mut().find(|c| c.0 == e.recv) {
                *count = count.saturating_add(e.count);
                *arg = None;
            } else {
                classes.push((e.recv, e.count, e.arg));
            }
        }
        #[cfg(feature = "deopt")]
        eprintln!(
            "### pic pmc {:?} entries={:?} overflow={} observations={}",
            name,
            classes
                .iter()
                .map(|(c, n, _)| {
                    // Pseudo-class IC tags (`BIGNUM_CLASS`) have no module.
                    let name = if self.store[c.id()].try_get_module().is_some() {
                        self.store.get_class_name(c.id())
                    } else {
                        format!("{c:?}")
                    };
                    (name, *n)
                })
                .collect::<Vec<_>>(),
            pmc.overflow(),
            observations
        );
        if classes.len() < 2 {
            refuse!("pmc-mono")
        }
        classes.sort_unstable_by_key(|(_, count, _)| std::cmp::Reverse(*count));
        let mut groups: Vec<PicGroup> = Vec::with_capacity(classes.len());
        let mut dropped: Vec<CachedClass> = Vec::new();
        let mut admitted = 0usize;
        // Every recorded class gets an arm while the chain has room — no
        // share threshold. The PMC counts *misses*, not calls, so the share
        // it shows can be arbitrarily wrong about the traffic: a class that
        // misses the compiled chain re-executes in the VM, whose single-entry
        // cache then serves it without recording, so the very class that
        // deopts is the one whose count stays at 1. Under the old 1/8 rule
        // liquid's `Context#find_variable` dropped `ForloopDrop` on that
        // basis on every rebuild — 4,556 identical recompiles in an 8 s run,
        // each preceded by 10 deopts of a class one compare would have
        // served. (The class-set guard keeps its threshold: its members
        // resolve to one target, so a straggler there costs a compare and
        // saves nothing.)
        for (class, _count, arg_class) in classes {
            if admitted == PIC_WAYS {
                break;
            }
            // A class that cannot have an arm is dropped, not fatal to the
            // site: it falls past the last arm's guard and deopts, which is
            // exactly what the single-class guard did for it anyway. That
            // covers a name this class does not resolve (`jit_check_call`), a
            // resolution this call site's visibility blocks (the VM then
            // raises `NoMethodError`, as before), and a capturing callee
            // (`eval`), whose frame write-back inside one arm would
            // describe a frame layout the other arms do not share.
            let Some((func_id, visibility)) = self.jit_check_call(class, Some(name)) else {
                #[cfg(feature = "deopt")]
                eprintln!("### pic drop [no-resolve] {:?} class={:?}", name, class);
                dropped.push(class);
                continue;
            };
            if self.jit_visibility_blocks(callid, visibility)
                || self.store[func_id].possibly_capture_without_block()
            {
                #[cfg(feature = "deopt")]
                eprintln!("### pic drop [vis/capture] {:?} class={:?}", name, class);
                dropped.push(class);
                continue;
            }
            // An attr/Struct accessor target whose callsite shape is
            // non-canonical (extra arguments, keywords, a splat — a block
            // is already excluded site-wide above) answers `Deopt` in
            // `compile_method_call`, which must not fire mid-chain: drop
            // the class like the other ineligible shapes, so it falls past
            // the arms and deopts.
            if !self.accessor_shape_ok(callid, func_id) {
                dropped.push(class);
                continue;
            }
            admitted += 1;
            // Fold into the arm for this target if one is already open. The
            // groups stay in first-seen order, which is most-observed-first,
            // so the hottest target is tested first.
            //
            // An `attr_reader` / `attr_writer` target is the exception, for
            // speed rather than for correctness: the ivar it names lives at
            // a different slot in each class, so `compile_method_call`
            // declines the inline load/store unless the arm *proves* the
            // receiver's class, and a folded arm proves only membership.
            // Folding one here would trade the two-instruction accessor for
            // a call through its wrapper; an arm of its own keeps the
            // inline lowering and costs one compare.
            // `Class#new` is the same trade: `inline_class_new` needs the
            // receiver proven to be one class object, so a folded arm would
            // call the trampoline where an arm of its own emits the whole
            // construction inline.
            // The Bignum tag never shares an arm either, so the fixnum arm
            // of the same target keeps its proof (and its inline
            // generators) and the Bignum arm calls the builtin.
            // A numeric unary generator also needs a proven receiver.
            // Integer and Float inherit the same Numeric#+@ but emit
            // different code. Other receivers inheriting +@
            // can still share the builtin call. Check both sides of a
            // potential fold so observation order cannot change the plan.
            let unary_inline = matches!(class, CachedClass::INTEGER | CachedClass::FLOAT)
                && matches!(
                    self.store.inline_info.get_inline(func_id),
                    Some(InlineFuncInfo::InlineGenUnary(_))
                );
            let foldable = !matches!(
                self.store[func_id].kind,
                FuncKind::AttrReader { .. } | FuncKind::AttrWriter { .. }
            ) && self.store.class_new_fid() != Some(func_id)
                && !class.is(BIGNUM_CLASS)
                && !unary_inline;
            if foldable
                && let Some(g) = groups
                    .iter_mut()
                    .find(|g| g.func_id == func_id && g.foldable)
            {
                g.classes.push(class);
                g.arg_class = None;
            } else {
                groups.push(PicGroup {
                    func_id,
                    visibility,
                    classes: vec![class],
                    arg_class,
                    foldable,
                });
            }
        }
        #[cfg(feature = "deopt")]
        eprintln!(
            "### pic built {:?} admitted={} dropped={:?} can_learn={} arms={:?}",
            name,
            admitted,
            dropped,
            can_learn,
            groups.iter().map(|g| (g.func_id, g.classes.clone())).collect::<Vec<_>>()
        );
        let _ = observations;
        if admitted < 2 {
            refuse!("admitted<2")
        }
        // One target for every class is the class-set guard's case, and one
        // membership guard over the set beats an arm that tests the same set
        // and then falls into the only call sequence there is.
        if groups.len() < 2 {
            refuse!("single-target")
        }
        Some(PicPlan {
            groups,
            dropped,
            can_learn,
        })
    }

    ///
    /// Try to compile *callid* as a polymorphic inline cache.
    ///
    /// Answers `true` when the chain was emitted and *state* describes the
    /// merge point.
    ///
    pub(super) fn compile_pic_call(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
    ) -> JitResult<bool> {
        let Some(PicPlan {
            groups,
            dropped,
            can_learn,
        }) = self.pic_groups(callid)
        else {
            return Ok(false);
        };
        let CallSiteInfo {
            recv,
            args,
            pos_num,
            dst,
            name: Some(name),
            ..
        } = self.store[callid]
        else {
            unreachable!("`pic_groups` takes named calls only")
        };

        // One class-version guard dominates the whole chain: the arms are
        // mutually exclusive, so at most one call executes under it.
        self.guard_class_version(state, ir, true);

        // The receiver and every argument are read by each arm's own call
        // sequence, so they have to be at their stack homes before the split.
        let mut operands = Vec::with_capacity(pos_num + 1);
        operands.push(recv);
        operands.extend((0..pos_num).map(|i| args + i));
        let (entry, merge) = self.declare_merge(state, ir, &operands, dst);

        // The chain compares out of rdi, which is also where each arm's call
        // sequence wants the receiver.
        let mut probe = entry.clone();
        probe.load(ir, recv, GP::Rdi);
        let entry = probe;

        // The last arm's miss requests a rebuild (below) on the strength of
        // "the VM will record this class and the rebuilt chain will admit
        // it". A dropped class is the one receiver that breaks that: it is
        // already recorded, and a rebuild drops it again. Route it to a plain
        // deopt ahead of the arms, so it can never drain the recompile
        // counter — otherwise every body would rebuild identically, 10
        // deopts apart, for the rest of the run. Only needed while the miss
        // is a recompile exit; with a plain last-arm exit the dropped classes
        // reach that plain deopt on their own.
        let recompile_exit = can_learn
            .then(|| self.recv_miss_recompile_target())
            .flatten();
        if recompile_exit.is_some() && !dropped.is_empty() {
            let not_dropped = self.label();
            ir.push(AsmInst::BrClassNotIn(
                GP::Rdi,
                dropped.into_boxed_slice(),
                not_dropped,
            ));
            ir.deopt(&entry);
            ir.push(AsmInst::Label(not_dropped));
            // Reached only from the class test, which leaves rdi alone.
            entry.note_rdi_holds(ir, recv);
        }

        // The chain tests each arm's class set in turn and the *last* arm's
        // test is the deopting one, so a receiver is compared against the
        // union exactly once. Hoisting the deopt into a separate union guard
        // ahead of the arms reads better but compares everything twice — it
        // measured ~16% slower.
        // Once a rebuild can no longer help (the PMC is full or overflowed,
        // or this unit has no recompile target), a receiver past the last
        // arm is not a class the chain will ever learn: serve it with a
        // generic send rather than deopting on each of its calls. That is
        // also where a dropped class lands; the send's own admission test
        // still deopts the targets the VM has to run itself.
        let residual =
            (recompile_exit.is_none() && self.generic_send_eligible(callid)).then(|| self.label());
        let mut miss: Option<JitLabel> = None;
        for (i, group) in groups.iter().enumerate() {
            let last = i + 1 == groups.len();
            if let Some(miss) = miss.take() {
                ir.push(AsmInst::Label(miss));
                // Only the previous arm's class test branches here, and it
                // leaves the receiver in rdi.
                entry.note_rdi_holds(ir, recv);
            }
            let mut arm = entry.clone();
            if last && let Some(residual) = residual {
                ir.push(AsmInst::BrClassNotIn(
                    GP::Rdi,
                    group.classes.clone().into_boxed_slice(),
                    residual,
                ));
            } else if last {
                // Falling out of the last arm's set (past the dropped-class
                // filter above) is a class the VM never observed here. If
                // the PMC can still record it (`can_learn`: a free way, no
                // overflow), exit through a counter-gated recompile rather
                // than a plain deopt: each miss here re-executes in the VM,
                // whose cache miss records the class, so the rebuilt chain
                // has one more entry to admit or drop (a 3-class site that
                // warmed monomorphic used to strand its original hot class
                // in a 2-arm chain, deopting on every call — the exact shape
                // the mono guard's `Learn` exit was built to end). That makes
                // the rebuild a ratchet: every recompile this exit requests
                // is preceded by a PMC that grew, and the PMC holds at most
                // `PMC_WAYS` entries, so a site rebuilds at most `PMC_WAYS`
                // times. With the PMC full or overflowed a rebuild would see
                // the same entries and emit the same chain, so the miss
                // stays a plain deopt, exactly as the monomorphic guard did
                // for every off-class receiver. (`admitted < PIC_WAYS`, the
                // old test, is the wrong proxy: it also held when a class
                // was dropped or when a fifth class overflowed the PMC,
                // where no rebuild can ever add the arm.)
                let deopt = if let Some(target) = recompile_exit {
                    ir.new_recompile_deopt(&arm, RecompileReason::BecamePolymorphic, target)
                } else {
                    ir.new_deopt(&arm)
                };
                ir.push(AsmInst::GuardClassIn(
                    GP::Rdi,
                    group.classes.clone().into_boxed_slice(),
                    deopt,
                ));
            } else {
                let next = self.label();
                ir.push(AsmInst::BrClassNotIn(
                    GP::Rdi,
                    group.classes.clone().into_boxed_slice(),
                    next,
                ));
                miss = Some(next);
            }
            // Reaching an arm proves the receiver's class only when the arm
            // holds one. A multi-class arm proves membership — which the
            // lattice can keep when the set folds ({NilClass, c} →
            // `NilOr(c)`) — but no single class, so `compile_method_call`
            // still sees an unproven receiver and restricts itself to
            // class-independent inline generators — the same treatment the
            // class-set guard gets, for the same reason.
            let recv_class = match group.single_class() {
                Some(class) => {
                    // `guard_class_state` refines without emitting a guard,
                    // which is also what lets the arm's inline generators
                    // fire.
                    arm.guard_class_state(recv, class);
                    class
                }
                None => {
                    arm.refine_S_guarded(recv, Guarded::from_cached_set(&group.classes));
                    group.classes[0]
                }
            };
            // Every class of the arm calls the target through this body, so
            // each is an assumption of the unit: `compile_method_call`
            // records `recv_class` alone.
            for &class in &group.classes {
                if class != recv_class
                    && let Some((func_id, visibility)) = self.jit_check_call(class, Some(name))
                {
                    self.assume_call(class, name, func_id, visibility);
                }
            }
            // Specialization is suppressed inside an arm (see
            // `JitContext::in_dispatch_arm`), and every other way out of
            // `compile_method_call` was hoisted into `pic_groups`, so the arm
            // always lands on the merge.
            // A Bignum arm proves a heap Integer, which the state cannot hold
            // (`guard_class_state` refines nothing for the tag): enter it as
            // a set-guarded arm, so `compile_method_call` emits no second
            // guard and treats the receiver's representation as unproven.
            let set_guarded =
                group.single_class().is_none_or(|class| class.is(BIGNUM_CLASS));
            // Only binary operator profiles carry an argument. A known
            // operand wins. Never speculate from an overflowing profile.
            let arg_class = group.arg_class.and_then(|hint| {
                arm.class(args)
                    .map(CachedClass::from_class)
                    .or_else(|| (self.store[callid].pmc.overflow() == 0).then_some(hint))
            });
            let outcome = self.with_arm(set_guarded, |this| {
                this.compile_method_call(
                    &mut arm,
                    ir,
                    recv_class,
                    arg_class,
                    group.func_id,
                    group.visibility,
                    callid,
                    RecvMissMode::Plain,
                )
            })?;
            debug_assert!(matches!(outcome, CompileResult::Continue));
            self.end_arm(arm, ir, &merge, !last || residual.is_some());
        }
        if let Some(residual) = residual {
            ir.push(AsmInst::Label(residual));
            entry.note_rdi_holds(ir, recv);
            let mut rest = entry.clone();
            // An unseen class most likely calls what most of the seen
            // ones do.
            let covered: Vec<_> = groups.iter().flat_map(|g| g.classes.clone()).collect();
            let mut by_size: Vec<_> = groups.iter().collect();
            by_size.sort_by_key(|g| std::cmp::Reverse(g.classes.len()));
            let arm_targets: Vec<_> = by_size.iter().map(|g| g.func_id).collect();
            self.residual_arm(&mut rest, ir, &merge, &covered, &arm_targets, None, callid);
            self.end_arm(rest, ir, &merge, false);
        }
        self.bind_merge(state, ir, merge);
        Ok(true)
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// Every arm after the first is entered at a label only the previous
    /// arm's class test branches to, so the receiver is still in rdi there
    /// and the arm's guard and inline generator reuse it rather than reload
    /// it. The generators read the receiver raw out of rdi, so a wrong reuse
    /// shows up as a wrong answer — check each arm, the residual of an
    /// overflowed site, and a class arriving after warmup.
    #[test]
    fn pic_arms_reuse_receiver_in_rdi() {
        run_test(
            r#"
            class Zz; def initialize(v) = @v = v; def zero? = @v; def even? = !@v; end
            class Yy; def zero? = :yy; def even? = :yy; end
            def z(x) = (x.zero? ? 1 : 2)
            def e(x) = x.even?
            vals = [0, 1, 0.0, 2.5, Zz.new(true), Zz.new(false), Yy.new]
            res = []
            300.times { |i| v = vals[i % 7]; res << z(v) << e(v.is_a?(Float) ? 4 : v) }
            class Xx; def zero? = :xx; def even? = :xx; end
            [res.tally.sort_by(&:to_s), z(Xx.new), e(Xx.new), z(0), e(7), z(0.0)]
            "#,
        );
        run_test(
            r#"
            classes = (1..6).map { |i| Class.new { define_method(:nil?) { i } } }
            vals = classes.map(&:new) + [nil, 3]
            def n(x) = (x.nil? ? :t : x.nil?)
            res = []
            400.times { |i| res << n(vals[i % 8]) }
            res.tally.sort_by(&:to_s)
            "#,
        );
    }

    /// A site whose receiver classes resolve to *different* bodies — the case
    /// the class-set guard cannot take. Each class must dispatch its own
    /// method with no deopt, including a class arriving only after warmup (it
    /// misses every arm and deopts) and a redefinition of one arm's target
    /// (caught by the shared class-version guard).
    #[test]
    fn pic_distinct_targets() {
        run_test(
            r#"
            class Aa; def tag = :a; end
            class Bb; def tag = :b; end
            class Cc; def tag = :c; end
            def probe(x) = x.tag
            vals = [Aa.new, Bb.new, Cc.new]
            res = []
            300.times { |i| res << probe(vals[i % 3]) }
            tally = res.tally.sort_by { |k, _| k.to_s }
            class Dd; def tag = :d; end
            class Bb; def tag = :b2; end
            [tally, probe(Aa.new), probe(Bb.new), probe(Cc.new), probe(Dd.new)]
            "#,
        );
    }

    /// Arms that leave *different shapes* behind: one folds to a constant
    /// (`ISeqHint::ConstReturn`), one returns self, one really calls. The
    /// declared merge has to absorb all three — the earlier equivalence-based
    /// version refused this site outright.
    #[test]
    fn pic_divergent_arm_shapes() {
        run_test(
            r#"
            class Ka; def v = 1; end
            class Kb; def v = 2; end
            class Kc; def initialize = (@n = 0); def v = (@n += 1); end
            def probe(x) = x.v
            vals = [Ka.new, Kb.new, Kc.new]
            n = 0
            300.times { |i| n += probe(vals[i % 3]) }
            [n, probe(Ka.new), probe(Kb.new)]
            "#,
        );
    }

    /// Arms with arguments, which the equivalence-based version could not
    /// take at all. Covers a differing arity per arm and an argument that is
    /// a compile-time constant at the call site.
    #[test]
    fn pic_arms_with_arguments() {
        run_test(
            r#"
            class Wa; def f(a, b) = a + b; end
            class Wb; def f(a, b) = a * b; end
            class Wc; def f(a, b) = a - b; end
            def probe(x, i) = x.f(i, 3)
            vals = [Wa.new, Wb.new, Wc.new]
            acc = 0
            300.times { |i| acc += probe(vals[i % 3], i % 7) }
            [acc, probe(Wa.new, 10), probe(Wb.new, 10), probe(Wc.new, 10)]
            "#,
        );
    }

    /// Mixed method kinds behind one site: an attr_reader, a plain method and
    /// a builtin, plus a receiver whose `size` resolves per class.
    #[test]
    fn pic_mixed_kinds() {
        run_test(
            r#"
            class Ra
              attr_reader :tag
              def initialize = (@tag = :attr)
            end
            class Rb
              def tag = :plain
            end
            def probe(x) = x.tag
            def sizer(x) = x.size
            vals = [Ra.new, Rb.new]
            sized = [[1, 2, 3], "abcd", { a: 1 }]
            res = []
            300.times do |i|
              res << probe(vals[i % 2])
              res << sizer(sized[i % 3])
            end
            res.tally.sort_by { |k, _| k.to_s }
            "#,
        );
    }

    /// A site that goes polymorphic only *after* the JIT compiled it
    /// monomorphic: the first hot phase sees one class, so the compile
    /// guards that class alone; the second phase alternates two. The
    /// receiver guard's `Learn` exit (see `RecvMissMode`) must recompile the
    /// body — whose fresh compile sees both classes in the PMC and builds
    /// the dispatch chain — instead of deopting on every `Lb` forever.
    #[test]
    fn pic_late_polymorphism_heals() {
        run_test(
            r#"
            class La; def tag = :a; end
            class Lb; def tag = :b; end
            def probe(x) = x.tag
            res = []
            50.times { res << probe(La.new) }
            vals = [La.new, Lb.new]
            100.times { |i| res << probe(vals[i % 2]) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
        );
    }

    /// The same late-variance shape inside a *specialized* (inlined) body:
    /// `inner` is inlined into `outer`, so the receiver guard that misses
    /// lives in a specialized compile — the heal must go through
    /// `RecompileTarget::Specialized` (re-pointing the caller's patch point),
    /// not the whole-method route.
    #[test]
    fn pic_late_polymorphism_heals_specialized() {
        run_test(
            r#"
            class Sa; def tag = :sa; end
            class Sb; def tag = :sb; end
            def inner(x) = x.tag
            def outer(x) = inner(x)
            res = []
            50.times { res << outer(Sa.new) }
            vals = [Sa.new, Sb.new]
            100.times { |i| res << outer(vals[i % 2]) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
        );
    }

    /// A multi-class dispatch arm (two subclasses sharing one inherited
    /// body) must dispatch through the callee's wrapper, not bake one
    /// member's class-keyed JIT body into the arm: the subclasses here have
    /// *different ivar layouts*, so running `Pb` through the body compiled
    /// for `Pa` reads the wrong slot and silently answers `nil`. The
    /// warm-up gives `Base#val` a `Pa`-keyed body first, which is exactly
    /// what the unsound direct call used to pick up.
    #[test]
    fn pic_multiclass_arm_layout_soundness() {
        run_test(
            r#"
            class Vbase; def val = @v; end
            class Va < Vbase; def initialize = (@x = 1; @y = 2; @v = :pa); end
            class Vb < Vbase; def initialize = (@v = :pb); end
            class Vc; def val = :pc; end
            pa = Va.new
            2000.times { pa.val }
            def probe(o) = o.val
            vals = [Va.new, Vb.new, Vc.new]
            res = []
            3000.times { |i| res << probe(vals[i % 3]) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
        );
    }

    /// A site that warms monomorphic and then rotates through three classes:
    /// the class the mono compile served never misses the bytecode cache, so
    /// its PMC count sits below the share threshold at the first rebuild and
    /// the chain rejects it — the last arm's recompiling exit must then feed
    /// it back through the VM and rebuild with it admitted, instead of
    /// deopting on every one of its calls forever.
    #[test]
    fn pic_readmits_the_warmed_class() {
        run_test(
            r#"
            class Wbase; def val = @v; end
            class Wa < Wbase; def initialize = (@v = :wa); end
            class Wb < Wbase; def initialize = (@v = :wb); end
            class Wc; def val = :wc; end
            def probe(o) = o.val
            wa = Wa.new
            2000.times { probe(wa) }
            vals = [Wa.new, Wb.new, Wc.new]
            res = []
            3000.times { |i| res << probe(vals[i % 3]) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
        );
    }

    /// A private target on one of the arms must not be reachable without an
    /// explicit `self` receiver: the site is refused outright, and a plain
    /// `x.hidden` raises NoMethodError as CRuby does.
    #[test]
    fn pic_private_arm() {
        run_test_once(
            r#"
            class Pa; def hidden = :a; end
            class Pb; private def hidden = :b; end
            def probe(x) = x.hidden
            res = []
            300.times { res << probe(Pa.new) }
            begin
              probe(Pb.new)
            rescue NoMethodError
              res << :nome
            end
            [res.tally.sort_by { |k, _| k.to_s }]
            "#,
        );
    }

    /// A class the PMC undercounts still gets an arm. `Rd` reaches the site
    /// once per 30 calls, so its miss count sits far below the old 1/8
    /// share — under that rule it was dropped on every rebuild and, being
    /// the only class off the chain, deopted (and re-requested a rebuild)
    /// for the rest of the run. Every class must answer its own method, and
    /// a class the VM never saw (`Re`) still dispatches through the deopt.
    #[test]
    fn pic_admits_a_rare_class() {
        run_test(
            r#"
            class Ra; def tag = :a; end
            class Rb; def tag = :b; end
            class Rc; def tag = :c; end
            class Rd; def tag = :d; end
            class Re; def tag = :e; end
            def probe(x) = x.tag
            common = [Ra.new, Rb.new, Rc.new]
            rare = Rd.new
            res = []
            900.times { |i| res << probe(i % 30 == 29 ? rare : common[i % 3]) }
            [res.tally.sort_by { |k, _| k.to_s }, probe(Re.new), probe(rare)]
            "#,
        );
    }

    /// A recorded class whose target cannot be an arm (`Db#tag` declares a
    /// block parameter) is filtered to a plain deopt ahead of the chain, so
    /// its every call is a deopt that never drains the rebuild counter; the
    /// other three classes keep their arms and a fourth, unseen class still
    /// arrives correctly through the last arm's exit.
    #[test]
    fn pic_dropped_class_deopts_plainly() {
        run_test(
            r#"
            class Da; def tag = :a; end
            class Db; def tag(&blk) = blk ? blk.call : :b; end
            class Dc; def tag = :c; end
            class Dd; def tag = :d; end
            def probe(x) = x.tag
            vals = [Da.new, Db.new, Dc.new]
            res = []
            600.times { |i| res << probe(vals[i % 3]) }
            [res.tally.sort_by { |k, _| k.to_s }, probe(Dd.new), Db.new.tag { :blk }]
            "#,
        );
    }

    /// Past a full PMC the chain can learn nothing more, so the last arm's
    /// miss is a generic send instead of a deopt. The overflow classes here
    /// exercise what that send has to get right on its own: differing
    /// arities, optional and keyword parameters, a splat and a block
    /// argument bound at run time, `method_missing`, a private target (the
    /// admission test deopts, the VM raises), and a target that is
    /// `Kernel#binding` itself (deopted, so the Binding sees the frame).
    #[test]
    fn pic_overflow_generic_residual() {
        run_test(
            r#"
            class Ga; def tag(*a, **k, &b) = [:a, a, k, b&.call]; end
            class Gb; def tag(x = 0, k: 1) = [:b, x, k]; end
            class Gc; def tag(*r) = [:c, r]; end
            class Gd; def method_missing(n, *a, **k) = [:mm, n, a, k]; def respond_to_missing?(*) = true; end
            class Ge; private def tag(*) = :private; end
            class Gf; alias tag binding; public :tag; end
            class H1; def tag = 1; end
            class H2; def tag = 2; end
            class H3; def tag = 3; end
            class H4; def tag = 4; end
            class H5; def tag(x = 5) = x; end
            def probe(x, i) = x.tag(i, 2, k: 3)
            def probe2(x, arr, blk) = x.tag(*arr, &blk)
            def probe3(x)
              loc = 42
              x.tag
            end
            vals = [Ga.new, Gc.new, Gd.new, H5.new, Ga.new, Gc.new]
            blk = -> { :blk }
            res = []
            600.times do |i|
              v = vals[i % 6]
              res << (probe(v, i) rescue :argerr)
              res << (probe2(v, [i], blk) rescue :argerr)
            end
            hs = [H1.new, H2.new, H3.new, H4.new, H5.new, Gd.new]
            s = []
            600.times { |i| s << probe3(hs[i % 6]) }
            [
              res.map { _1.is_a?(Array) ? _1.first : _1 }.tally.sort_by(&:to_s),
              s.map { _1.is_a?(Array) ? _1.first : _1 }.tally.sort_by(&:to_s),
              probe3(Gf.new).local_variable_get(:loc),
              (probe3(Ge.new) rescue $!.class),
              (probe(Gb.new, 1) rescue $!.class),
              probe2(Gb.new, [7], nil),
            ]
            "#,
        );
    }

    /// A generic send can reach `Kernel#binding` through a builtin that
    /// calls back by name (`alias tag send`), which the admission test
    /// cannot see. The Binding then promotes *this* frame to the heap and
    /// writes the locals there; the capture guard after the send must
    /// deopt, so the rest of the method reads the heap copy — an unboxed
    /// Float local and a Fixnum local alike.
    #[test]
    fn pic_residual_indirect_binding() {
        run_test(
            r#"
            class Q1; def tag(n) = 1; end
            class Q2; def tag(n) = 2; end
            class Q3; def tag(n) = 3; end
            class Q4; def tag(n) = 4; end
            class Q5; def tag(n) = 5; end
            class Qs; alias tag send; end
            def probe(x, i)
              f = i * 0.5
              g = f * 2.0 + 0.25
              k = i + 1
              r = x.tag(:binding)
              if r.is_a?(Binding)
                r.local_variable_set(:g, 7.5)
                r.local_variable_set(:k, 70)
                [r.local_variable_get(:g) + g, k, g * 2.0]
              else
                r + g + k
              end
            end
            qs = [Q1.new, Q2.new, Q3.new, Q4.new, Q5.new]
            s = 0
            1000.times { |i| s += probe(qs[i % 5], i) }
            [s, probe(Qs.new, 5), probe(Qs.new, 6)]
            "#,
        );
    }

    /// More classes than the PMC has ways: the four recorded ones fill the
    /// chain and the overflow classes take the generic-send residual, with
    /// the site never rebuilding (`can_learn` is false once the PMC
    /// overflowed). All six must keep answering their own method.
    #[test]
    fn pic_overflowed_site_stays_put() {
        run_test(
            r#"
            class Oa; def tag = :a; end
            class Ob; def tag = :b; end
            class Oc; def tag = :c; end
            class Od; def tag = :d; end
            class Oe; def tag = :e; end
            class Of; def tag = :f; end
            def probe(x) = x.tag
            vals = [Oa.new, Ob.new, Oc.new, Od.new, Oe.new, Of.new]
            res = []
            600.times { |i| res << probe(vals[i % 6]) }
            res.tally.sort_by { |k, _| k.to_s }
            "#,
        );
    }
}
