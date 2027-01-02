use crate::builtins::FloatArithmetic;
use crate::bytecodegen::BinOpK;
use crate::codegen::jitgen::lir::ImmediateIsA;
use crate::executor::BinaryOpFn;
use crate::executor::inline::InlineFuncInfo;

use super::{method_call::PMC_SET_SHARE_DIVISOR, *};

///
/// The operator at a binary site, as the dispatcher needs to see it.
///
/// `BinOpK` and `CmpKind` describe the same shape of site — one receiver, one
/// argument, an inline cache, a PMC and a call site — and every step of
/// lowering one is a step of lowering the other. The two things that genuinely
/// differ are both reachable from here: the name to resolve, and the
/// class-independent C helper the non-inlined path calls.
///
#[derive(Clone, Copy, PartialEq, Debug)]
pub(super) enum BinaryOp {
    Arith(BinOpK),
    Cmp(CmpKind),
}

impl From<BinOpK> for BinaryOp {
    fn from(kind: BinOpK) -> Self {
        BinaryOp::Arith(kind)
    }
}

impl From<CmpKind> for BinaryOp {
    fn from(kind: CmpKind) -> Self {
        BinaryOp::Cmp(kind)
    }
}

impl From<BinaryOp> for IdentId {
    fn from(op: BinaryOp) -> Self {
        match op {
            BinaryOp::Arith(kind) => kind.into(),
            BinaryOp::Cmp(kind) => kind.into(),
        }
    }
}

impl BinaryOp {
    ///
    /// The class-independent C implementation of this operator — the same
    /// `*_values` helpers the VM's generic path calls.
    ///
    /// Every one is a **guarded entry**: it consults the basic-op flag for
    /// the receiver's class and falls back to `invoke_method`, so it is
    /// correct for *any* operand pair and needs no receiver-class guard of
    /// its own. That is the property every non-deopting path here rests on —
    /// the residual arm of a two-arm dispatch and the polymorphic fallback
    /// both end in one of these, which is why an off-class operand takes a C
    /// call instead of a side exit.
    ///
    fn generic_fn(self) -> BinaryOpFn {
        use crate::executor::op;
        match self {
            BinaryOp::Arith(kind) => match kind {
                BinOpK::Add => op::add_values,
                BinOpK::Sub => op::sub_values,
                BinOpK::Mul => op::mul_values,
                BinOpK::Div => op::div_values,
                BinOpK::Rem => op::rem_values,
                BinOpK::Exp => op::pow_values,
                BinOpK::BitOr => op::bitor_values,
                BinOpK::BitAnd => op::bitand_values,
                BinOpK::BitXor => op::bitxor_values,
                BinOpK::Shl => op::shl_values,
                BinOpK::Shr => op::shr_values,
            },
            BinaryOp::Cmp(kind) => match kind {
                CmpKind::Eq => op::cmp_eq_values,
                CmpKind::Ne => op::cmp_ne_values,
                CmpKind::Lt => op::cmp_lt_values,
                CmpKind::Le => op::cmp_le_values,
                CmpKind::Gt => op::cmp_gt_values,
                CmpKind::Ge => op::cmp_ge_values,
                CmpKind::TEq => op::cmp_teq_values,
            },
        }
    }

    fn cmp_kind(self) -> Option<CmpKind> {
        match self {
            BinaryOp::Cmp(kind) => Some(kind),
            BinaryOp::Arith(_) => None,
        }
    }
}

///
/// How far [`JitContext::compile_binary`] got, and what the caller must still
/// do to sink the result.
///
/// What is left is sinking a helper's result into `dst`; a comparison whose
/// result feeds the next conditional branch may instead have left it in the
/// condition flags (`JitContext::set_cond_flags`), or — in a dispatch —
/// branched on it at the end of every arm.
///
enum BinaryLowering {
    /// Inline code was emitted — a guarded generator, the merge of a
    /// dispatch, or the class-independent C helper with its error and
    /// basic-op checks (`emit_generic_binary`). `dst` is defined (or the
    /// answer is in the condition flags).
    Emitted,
    /// A lowering that runs no Ruby (the inline `Klass === v`) left its
    /// answer in rax for the caller to sink.
    Generic,
    /// The ordinary guarded method-call path ran.
    Called(CompileResult),
    /// Nothing was emitted for this instruction; hand the result straight
    /// back to the compile loop.
    Ceased(CompileResult),
}

///
/// The classes [`JitContext::opt_eq_assumable`] has to clear: every class
/// whose values `opt_eq_cmp`'s inline path can decide, i.e. every immediate
/// that is neither a heap pointer nor a flonum (both of which it sends to
/// the generic helper).
///
const OPT_EQ_IMMEDIATE_CLASSES: &[ClassId] = &[
    INTEGER_CLASS,
    NIL_CLASS,
    TRUE_CLASS,
    FALSE_CLASS,
    SYMBOL_CLASS,
];

///
/// What the profile of a binary site says each operand can be, as far as
/// fixnums and Floats go ([`JitContext::numeric_profile`]).
///
#[derive(Clone, Copy, Default)]
struct NumericProfile {
    /// The lhs was a Float / a fixnum.
    lf: bool,
    li: bool,
    /// The rhs was a Float / a fixnum.
    rf: bool,
    ri: bool,
    /// A pair of two fixnums was seen.
    ii: bool,
    /// A pair with another class in it (a heap Integer included), or more
    /// pairs than the PMC holds.
    other: bool,
}

impl NumericProfile {
    /// A mix: a Float on some side, and a side that is either.
    fn is_mix(&self) -> bool {
        (self.lf || self.rf) && ((self.lf && self.li) || (self.rf && self.ri))
    }

    /// The operands of the float form: each side as narrow as the profile
    /// has it.
    fn info(&self, lhs: SlotId, rhs: SlotId) -> FBinOpInfo {
        let fop = |float: bool, fixnum: bool| match (float, fixnum) {
            (true, true) => FOpClass::Numeric,
            (true, false) => FOpClass::Float,
            _ => FOpClass::Integer,
        };
        FBinOpInfo {
            lhs,
            rhs,
            lhs_class: fop(self.lf, self.li),
            rhs_class: fop(self.rf, self.ri),
        }
    }
}

impl<'a> JitContext<'a> {
    ///
    /// May the guard-free inline implementation of `class#op` be emitted?
    ///
    /// It may while `class#op` is still the builtin. Answering `false` sends
    /// the operation down the ordinary method-call path, which the
    /// class-version guard already protects — so a body recompiled after a
    /// redefinition keeps inlining every *other* operator.
    ///
    /// This is a pure check: the emitted code has no runtime check of its
    /// own, so the assumption must also be *recorded* — but only once a
    /// generator has actually emitted (or folded) code, via
    /// [`record_bop_dep`](Self::record_bop_dep). A generator that declines
    /// leaves no spurious dependency behind.
    pub(super) fn basic_op_assumable(&self, class: CachedClass, op: IdentId) -> bool {
        // The IC tag `BOOL_CLASS` stands for both TrueClass and FalseClass:
        // the inline may be assumed only while it holds for each of them.
        if class == CachedClass::BOOL {
            return self.basic_op_assumable(CachedClass::from_class(TRUE_CLASS), op)
                && self.basic_op_assumable(CachedClass::from_class(FALSE_CLASS), op);
        }
        // Only a pair the redefinition machinery tracks may be assumed: an
        // untracked pair is never marked redefined, so a guard-free inline of
        // it would outlive its own redefinition. Every pair the numeric
        // generators use is in the table; the index paths (`Hash#[]=`, which
        // deliberately has no entry) rely on this check to stay on the
        // class-version-guarded call path.
        if !self.store.is_basic_op_pair(class.id(), op) {
            return false;
        }
        // Except in monoruby's own Ruby-written core (`builtins/*.rb`),
        // which stands in for CRuby's C implementations: `Array#each`'s own
        // `i += 1` is `rb_int_plus` there, and cannot see `Integer#+` being
        // redefined *or* refined at all. The runtime twins of this are
        // `Executor::dispatch_redefined_op` (#1135) and
        // `Executor::site_refinements` (#1066), which decline for the
        // same reason; without it, the compiled body of every such method
        // dispatched into the redefinition and returned a silently short
        // result.
        if self.in_internal_builtin() {
            return true;
        }
        // An ordinary redefinition binds everywhere.
        if self.store.basic_op_globally_redefined_for(class.id(), op) {
            return false;
        }
        // A refinement binds lexically, so only a body compiled under a set
        // that actually resolves the pair differently has to give up its
        // inline path. Every other scope — including every scope in a program
        // that refines some *other* operator — keeps it.
        if self
            .store
            .basic_op_refined_in_scope(class.id(), op, self.refinements())
        {
            return false;
        }
        true
    }

    /// Record the compiled body's dependence on the builtin `class#op`:
    /// `set_bop_redefine` reads the recorded set back to find exactly the
    /// bodies a later redefinition invalidates.
    pub(super) fn record_bop_dep(&mut self, class: CachedClass, op: IdentId) {
        if class == CachedClass::BOOL {
            self.record_bop_dep(CachedClass::from_class(TRUE_CLASS), op);
            self.record_bop_dep(CachedClass::from_class(FALSE_CLASS), op);
            return;
        }
        if !self.deps.bop_deps.contains(&(class.id(), op)) {
            self.deps.bop_deps.push((class.id(), op));
        }
    }

    ///
    /// Attempt guard-free inline emission of `lhs_class#op` at this binop /
    /// comparison site through the registered binary inline generator.
    ///
    /// The shape is the one every operator dispatcher now shares: resolve
    /// `lhs_class#op`, **guard the receiver**, run the generator (which
    /// dispatches on the argument class — `Integer#+` emits the fixnum path
    /// for an Integer rhs and the xmm path for a Float one), and let anything
    /// it declines fall back to the ordinary method call.
    ///
    /// Returns `None` when the method doesn't resolve, has no generator, the
    /// basic-op license is gone (redefinition / refinement in scope, or a
    /// pair the eviction machinery doesn't track), or the generator declined.
    /// **No class-version guard** is emitted: soundness comes from the
    /// recorded bop_dep (a redefinition evicts every dependent body via
    /// `set_bop_redefine`). The dep is recorded only when the generator
    /// emitted (`Done`, which includes a constant fold — a fold bakes in the
    /// builtin's semantics just the same), so a declined generator leaves no
    /// spurious dependency.
    ///
    /// The receiver guard is emitted here rather than inside each generator
    /// so that a generator may simply assume its receiver class — which is
    /// what lets the plain [`InlineFuncInfo::InlineGen`] operators
    /// (`Integer#% ** << >>`, whose code reads the receiver unguarded) fire
    /// from here too.
    ///
    /// Visibility is deliberately not consulted, matching the ad-hoc fast
    /// paths this replaces (the interpreter's fast paths don't consult it
    /// either).
    ///
    #[allow(clippy::too_many_arguments)]
    fn fire_binary_inline(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        op: IdentId,
        lhs: SlotId,
        rhs: SlotId,
        lhs_class: CachedClass,
        rhs_class: Option<CachedClass>,
        bc_pos: BcIndex,
        // `Some`: the receiver guard exits through a counter-gated,
        // POLY-byte-checked recompile of *target* instead of a plain deopt
        // (see `compile_binary` step 4). `None` inside a dispatch arm, where
        // the state already knows the class and no guard is emitted at all.
        heal: Option<RecompileTarget>,
    ) -> Option<BinaryInlineOutcome> {
        // The Bignum tag resolves to Integer's methods, whose inline
        // generators compute raw fixnum arithmetic — firing one behind a
        // Bignum-profiled receiver would operate on a heap pointer. A
        // Bignum receiver has no inline form; the caller's residual
        // (generic helper / dispatch slow arm) is its fast path.
        if lhs_class.is(BIGNUM_CLASS) {
            return None;
        }
        let (fid, _visibility) = self.resolve_binary_inline_target(lhs_class, op)?;
        let inline = self.store.inline_info.get_inline(fid)?;
        if !matches!(
            inline,
            InlineFuncInfo::InlineGenBinary(_) | InlineFuncInfo::InlineGen(_)
        ) {
            // `Float#%` / `Float#**` are `CFunc_FF_F`, which the ordinary
            // call path already lowers to an inline xmm C call.
            return None;
        }
        if !self.basic_op_assumable(lhs_class, op) {
            return None;
        }
        // Every binop / cmp instruction carries a callsite (only RescueTEq
        // doesn't, and that opcode never reaches these dispatchers).
        let callid = self.store.get_callsite_id(self.iseq_id(), bc_pos).unwrap();
        debug_assert_eq!(self.store[callid].recv, lhs);
        debug_assert_eq!(self.store[callid].args, rhs);
        debug_assert!(self.store[callid].block_fid.is_none());
        // The receiver guard and the generator emit as one unit: a generator
        // that declines after the guard was emitted must leave no trace.
        let state_save = state.clone();
        let ir_save = ir.save();
        state.guard_recv_class(ir, lhs, lhs_class, heal);
        let outcome = match self.store.inline_info.get_inline(fid).unwrap() {
            InlineFuncInfo::InlineGenBinary(f) => {
                self.inline_asm_binary(state, ir, f, callid, lhs_class, rhs_class)
            }
            // The plain generators (`Integer#% ** << >>`).
            InlineFuncInfo::InlineGen(f) => {
                if self.inline_asm(state, ir, f, callid, Some(lhs_class), rhs_class) {
                    BinaryInlineOutcome::Done
                } else {
                    BinaryInlineOutcome::Declined
                }
            }
            _ => BinaryInlineOutcome::Declined,
        };
        match outcome {
            BinaryInlineOutcome::Declined => {
                *state = state_save;
                ir.restore(ir_save);
                None
            }
            outcome => {
                self.record_bop_dep(lhs_class, op);
                Some(outcome)
            }
        }
    }

    ///
    /// The method whose inline generator `lhs_class#op` fires at a binop
    /// site: its ordinary resolution, except for a `BOOL_CLASS` receiver of
    /// `|`. boolean.rb aliases `FalseClass#|` to `FalseClass#^` (ruby/spec
    /// checks the two are one method entry), so the two classes resolve `|`
    /// to different builtins and the unified `BOOL_CLASS` lookup fails. For
    /// a `false` receiver both answer `!!other`, so `TrueClass#|`'s
    /// generator is right for either receiver — while both pairs are still
    /// the builtins, which `basic_op_assumable(BOOL, |)` checks (and
    /// `record_bop_dep` records) for TrueClass and FalseClass alike before
    /// anything is emitted.
    ///
    fn resolve_binary_inline_target(&self, lhs_class: CachedClass, op: IdentId) -> Option<(FuncId, Visibility)> {
        if let Some(resolved) = self.resolve_basic_op(lhs_class, op) {
            return Some(resolved);
        }
        if lhs_class == CachedClass::BOOL && op == IdentId::_BOR {
            return self.resolve_basic_op(CachedClass::from_class(TRUE_CLASS), op);
        }
        None
    }

    ///
    /// May [`AsmIr::opt_eq_cmp`]'s inline fast path be emitted for *kind*?
    ///
    /// That fast path answers **bit equality** whenever neither operand is a
    /// heap object or a flonum — so it decides `==` / `!=` for every one of
    /// `Integer` (fixnum), `nil`, `true`, `false` and `Symbol` without a
    /// method lookup and, until this check existed, without consulting the
    /// basic-op flag either. A `class Integer; def ==(other) = :redefined`
    /// left a compiled `a == b` still answering `true`, and no side exit
    /// could repair it: the class-version guard fires, the body recompiles,
    /// and the recompiled body emits the same unconditional fast path. Only
    /// `==`/`!=` were affected — `<`, `<=`, `>`, `>=` go straight to the
    /// generic helper, which does consult the flag.
    ///
    /// So take the fast path only under the same licence the guard-free
    /// inline generators take, for every class it decides, and record the
    /// dependency so `set_bop_redefine` evicts this body.
    ///
    fn opt_eq_assumable(&mut self, kind: CmpKind) -> bool {
        // `==` is a tracked pair for all five. `!=` is the inherited
        // `BasicObject#!=` for every one of them, `!(a == b)`, which the
        // bit compare answers only while the class has not been given a
        // `!=`. For `Integer` that is a tracked pair too (an inherited
        // one, which also falls with `Integer#==`). For the other four it
        // is a plain method resolution, so it is asked like one and
        // recorded for the class-version salvage (the helper call this
        // fast path sits in front of is class-version guarded): a
        // `Symbol#!=` or `NilClass#!=` defined later recompiles the site
        // onto the helper, which dispatches it.
        let eq = IdentId::_EQ;
        let op: IdentId = kind.into();
        let default_neq = self.store.default_neq();
        // The Ruby-written core stands in for CRuby's C, which calls no
        // `!=` at all.
        let ask_neq = op != eq && !self.in_internal_builtin();
        let mut deps = Vec::with_capacity(OPT_EQ_IMMEDIATE_CLASSES.len() + 1);
        let mut default_neqs = Vec::new();
        for &class in OPT_EQ_IMMEDIATE_CLASSES {
            let class = CachedClass::from_class(class);
            if !self.basic_op_assumable(class, eq) {
                return false;
            }
            deps.push((class, eq));
            if op != eq && self.store.is_basic_op_pair(class.id(), op) {
                if !self.basic_op_assumable(class, op) {
                    return false;
                }
                deps.push((class, op));
            } else if ask_neq {
                let resolved = self.jit_check_method(class, op).map(|(fid, _)| fid);
                if resolved.is_none() || resolved != default_neq {
                    return false;
                }
                default_neqs.push(class);
            }
        }
        for (class, op) in deps {
            self.record_bop_dep(class, op);
        }
        for class in default_neqs {
            self.assume_resolution(class, op, default_neq);
        }
        true
    }

    ///
    /// The receiver class a polymorphic comparison site should give its
    /// *typed* arm: the one the VM observed here that actually has a working
    /// generator, most observed first.
    ///
    /// Deliberately **not** the inline cache's class, for the same reason
    /// [`index_inline_class`](Self::index_inline_class) is not: the cache
    /// holds whichever class happened to arrive last, which at an alternating
    /// site is a coin flip. rubykon's `group_id_of(id) == captured.identifier`
    /// is the motivating shape — the lhs is an `Array` element, so `Integer`
    /// on a hit and `NilClass` on a miss — and inlining the `NilClass` side
    /// would leave every real comparison on the C call.
    ///
    /// `None` when no observed class can carry the arm, in which case the
    /// caller keeps the ordinary (guarded, deopting) path.
    ///
    /// *nil_arm_eligible*: the caller will give a nil share its own raw-bit
    /// arm. That changes the economics of the share gate: a nil runner-up
    /// below 1/8 still deopts on every appearance under the monomorphic
    /// guard (dewasm DOOM's `_f262` paid 16k exits at a ~1/20 nil share),
    /// while the nil arm costs the hot class one untaken compare — so a
    /// site with any observed nil dispatches regardless of the runner-up's
    /// share. Non-nil stragglers keep the 1/8 rule: their arm is the
    /// generic *call*, which really does want a fair share of the traffic.
    ///
    /// *forced*: the site is an Integer arithmetic site stamped by its
    /// `IntegerOverflow` exit (`compile_binary` 2a). The profile is not
    /// consulted — it says "monomorphic", which is true and beside the
    /// point — and the typed arm is Integer's, if it has a generator.
    ///
    fn dispatch_inline_class(
        &mut self,
        callid: CallSiteId,
        op: IdentId,
        nil_arm_eligible: bool,
        forced: bool,
    ) -> Option<CachedClass> {
        if forced {
            return self.arm_inlinable(CachedClass::INTEGER, op).then_some(CachedClass::INTEGER);
        }
        if !self.pmc_really_alternates(callid)
            && !(nil_arm_eligible && self.store[callid].pmc.entries().len() >= 2)
        {
            return None;
        }
        let pmc = &self.store[callid].pmc;
        let mut classes: Vec<(CachedClass, u32)> =
            pmc.entries().iter().map(|e| (e.recv, e.count)).collect();
        classes.sort_unstable_by_key(|(_, count)| std::cmp::Reverse(*count));
        classes
            .into_iter()
            .map(|(class, _)| class)
            .find(|&class| self.arm_inlinable(class, op))
    }

    /// Can *class* be the typed arm of a dispatch on *op*?
    fn arm_inlinable(&mut self, class: CachedClass, op: IdentId) -> bool {
        {
            // The Bignum tag resolves to Integer's methods and would look
            // inlinable, but the arm guard proves the *fixnum*
            // representation — a Bignum can never enter it. Its share is
            // served by the residual arm (where `BrClassNe(INTEGER)`'s tag
            // test already routes every heap Integer).
            !class.is(BIGNUM_CLASS)
                // Both generator shapes `fire_binary_inline` fires: the
                // binary ones and the plain `Integer#<< >> % **`.
                && matches!(
                    self.jit_check_method(class, op)
                        .and_then(|(fid, _)| self.store.inline_info.get_inline(fid)),
                    Some(InlineFuncInfo::InlineGenBinary(_) | InlineFuncInfo::InlineGen(_))
                )
                // Same licence the guarded direct-fire path needs: the arm
                // runs without a class-version guard, so a redefinition has
                // to reach it through the recorded bop dependency.
                && self.basic_op_assumable(class, op)
        }
    }

    ///
    /// Does the PMC show this site's *receiver* genuinely alternating
    /// between classes?
    ///
    /// The POLY bit only says the site was *ever* seen with a second
    /// class; it never clears. A site that is one hot class plus a
    /// handful of stragglers is monomorphic in every way that matters,
    /// and treating it polymorphically is a pure loss — the hot class
    /// pays an extra branch (or the generic call) on every execution. So
    /// require the runner-up to be a real share of the traffic, the same
    /// 1/8 the class-set guard demands of its members. (etanni measured
    /// ~2% slower before this test existed on the two-arm dispatch.)
    ///
    /// Did the VM ever observe *class* as this site's receiver?
    fn pmc_recv_contains(&self, callid: CallSiteId, class: CachedClass) -> bool {
        self.store[callid]
            .pmc
            .entries()
            .iter()
            .any(|e| e.recv == class)
    }

    fn pmc_really_alternates(&self, callid: CallSiteId) -> bool {
        let pmc = &self.store[callid].pmc;
        if pmc.entries().len() < 2 {
            return false;
        }
        let observations = pmc.observations();
        let mut counts: Vec<u32> = pmc.entries().iter().map(|e| e.count).collect();
        counts.sort_unstable_by_key(|count| std::cmp::Reverse(*count));
        counts[1].saturating_mul(PMC_SET_SHARE_DIVISOR) >= observations
    }

    ///
    /// Did the VM only ever see one argument class at this site?
    ///
    /// The two-arm dispatch resolves the receiver; the argument is still
    /// handled by a guard inside the arm. So a varying argument is a deopt
    /// the dispatch cannot remove, and the site is better left alone.
    ///
    /// `None` (an argument whose class the VM did not record) counts as
    /// variation: it is exactly the case there is no evidence for.
    ///
    /// A Bignum argument counts as an Integer one: the Integer arm's
    /// argument guard is the fixnum tag test, and under the arm's deopt
    /// redirect its miss is the residual arm, not a side exit — so a site
    /// whose argument alternates between the two representations (`x ^
    /// (x << 13)` on a 64-bit `x`) is served without a deopt.
    ///
    fn pmc_arg_is_stable(&self, callid: CallSiteId) -> bool {
        let mut args = self.store[callid]
            .pmc
            .entries()
            .iter()
            .map(|e| e.arg.map(Self::arg_class_repr));
        let Some(Some(first)) = args.next() else {
            return false;
        };
        args.all(|a| a == Some(first))
    }

    /// The class a dispatch arm sees an argument as: the Bignum tag is a
    /// representation of Integer (see `pmc_arg_is_stable`).
    fn arg_class_repr(class: CachedClass) -> CachedClass {
        if class.is(BIGNUM_CLASS) {
            CachedClass::INTEGER
        } else {
            class
        }
    }

    ///
    /// Would every arm of this site answer the same *kind* of value?
    ///
    /// A numeric operator answers a float when either operand is one, and the
    /// arms differ only in the receiver. So they agree when the argument is a
    /// float — every arm answers a float — or when no receiver the VM observed
    /// is one, in which case every arm answers an integer. A site that mixes
    /// them can only merge as `S(Value)`, boxing the float arm's result for
    /// the next instruction to decode again.
    ///
    fn pmc_arms_agree_on_float(&self, callid: CallSiteId, rhs_class: Option<CachedClass>) -> bool {
        rhs_class == Some(CachedClass::FLOAT)
            || !self.store[callid]
                .pmc
                .entries()
                .iter()
                .any(|e| e.recv == CachedClass::FLOAT)
    }

    ///
    /// Answer a polymorphic comparison site with a two-arm dispatch:
    ///
    /// ```text
    ///         br_class_ne rdi, C -> slow
    ///         <C#op inlined>
    ///         br merge
    ///   slow: <cmp_*_values>           (correct for *any* operand pair)
    ///   merge:
    /// ```
    ///
    /// The point is the missing third option: there is no deopt.
    ///
    /// Both halves of this already existed and the dispatcher had to pick
    /// one. `fire_binary_inline` won, because it is tried first — so a
    /// polymorphic site got a single-class guard and side-exited on every
    /// off-class operand, which is rubykon's single largest deopt source
    /// (1.8M side exits on one `==`). Taking `emit_generic_cmp` instead
    /// would remove the deopt but put *every* comparison, including the hot
    /// class's, on a C call. Neither is necessary: guard the hot class into
    /// its inline arm and let everything else take the C call.
    ///
    /// Note that the arm guard is stricter than "the class matches" for
    /// `Integer`: `guard_class` tests the fixnum tag, so a `Bignum` — class
    /// `Integer` all the same — falls to the residual arm rather than
    /// deopting, which is where an overflowed operand wants to go anyway.
    ///
    /// Returns `false` (leaving *state* and *ir* untouched) when the site
    /// does not qualify, so the caller takes the ordinary path.
    ///
    #[allow(clippy::too_many_arguments)]
    fn binary_dispatch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        binop: BinaryOp,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        rhs_class: Option<CachedClass>,
        case_semantics: bool,
        // The site is stamped `IntegerOverflow` (`compile_binary` 2a): the
        // Integer arm whatever the profile says, with no argument gate —
        // the caller has checked the argument is Integer-typed.
        forced: bool,
        bc_pos: BcIndex,
    ) -> JitResult<bool> {
        let Some(callid) = self.store.get_callsite_id(self.iseq_id(), bc_pos) else {
            return Ok(false);
        };
        let op: IdentId = binop.into();
        // See the `nil_arm` comment below; computed up front because it also
        // loosens the dispatch gate (`dispatch_inline_class`).
        let nil_arm_eligible = !forced
            && matches!(binop, BinaryOp::Cmp(CmpKind::Eq | CmpKind::TEq))
            && self.pmc_recv_contains(callid, CachedClass::NIL)
            && self.basic_op_assumable(CachedClass::NIL, op);
        let Some(inline_class) =
            self.dispatch_inline_class(callid, op, nil_arm_eligible, forced)
        else {
            return Ok(false);
        };
        // The inline cache holds the last pair, so an argument that was a
        // Bignum on the VM's last visit reads as `BIGNUM`; the arm is the
        // fixnum one and guards the argument itself (a miss takes the
        // residual arm, below), so it is compiled for `Integer`.
        let rhs_class = rhs_class.map(Self::arg_class_repr);
        // The dispatch guards the *receiver*. An arithmetic arm still guards
        // its own argument internally — `Integer#+` takes a different path for
        // an Integer rhs than for a Float one — so at a site whose argument
        // class varies, that inner guard keeps failing however the receiver is
        // resolved. Dispatching such a site buys nothing and costs the extra
        // branch plus a `dst` boxed at the merge; measured at +10% on a hot
        // `Float + (Float | Integer)` site whose deopt count did not move.
        //
        // The inline cache cannot see this: it holds the last pair only, so a
        // site with an alternating argument and one whose argument is always
        // the same both report `rhs_class: Float`. The PMC keeps the whole
        // distribution, so ask it.
        //
        // Comparisons are exempt. Their generators answer any operand pair
        // without an inner guard, and their result is a flag that costs
        // nothing to merge.
        // And the arms have to agree on the *kind* of result. Numeric `op`
        // answers a float when either operand is one, and the arms differ only
        // in the receiver — so they agree when the argument is a float (both
        // answer floats) or when no observed receiver is (both answer
        // integers). When they disagree, `dst` is a float on one side and a
        // fixnum on the other, the merge can only be `S(Value)`, and the float
        // arm pays a box the next float instruction has to undo. That measured
        // +62%.
        if matches!(binop, BinaryOp::Arith(_))
            && !forced
            && (!self.pmc_arg_is_stable(callid)
                || !self.pmc_arms_agree_on_float(callid, rhs_class))
        {
            return Ok(false);
        }
        let is_func_call = self.store[callid].is_func_call();

        let state_save = state.clone();
        let ir_save = ir.save();
        let (entry, merge) = self.declare_merge(state, ir, &[lhs, rhs], dst);
        let slow = self.label();

        // A `nil` receiver needs no method call at all for `==` / `===`:
        // `NilClass#==` is identity, and nil's encoding is unique, so the
        // answer is one raw bit-compare of the *argument* against
        // `NIL_VALUE`. Give it its own arm (behind the hot class's) instead
        // of sending the nil share through the generic helper — the
        // rubykon/DOOM alternating shapes spend half their traffic there.
        // Licence: the arm bakes in the builtin, so it is gated on and
        // recorded against the (NIL_CLASS, op) basic-op pair — `!=` has no
        // such pair and is excluded by the gate itself.
        let nil_arm = nil_arm_eligible && !inline_class.is(NIL_CLASS);
        let nil_chk = self.label();
        let arm1_miss = if nil_arm { nil_chk.clone() } else { slow.clone() };

        // ---- arm 1: the class that can be compared inline.
        let mut fast = entry.clone();
        fast.load(ir, lhs, GP::Rdi);
        ir.push(AsmInst::BrClassNe(GP::Rdi, inline_class, arm1_miss));
        // Reaching the arm *is* the proof, so `fire_binary_inline`'s own
        // receiver guard sees a state that already knows the class and emits
        // nothing.
        fast.guard_class_state(lhs, inline_class);
        // Everything the arm would side-exit on — its argument guard, a
        // fixnum overflow, an over-wide shift, a zero divisor — is a case
        // the residual arm answers correctly, from the same operands (the
        // entry state has them at their stack homes, and nothing the
        // generator emits before its checks has an observable effect). So
        // the arm's exits branch there instead of leaving the compiled
        // code: a 64-bit `x ^ (x << 13)` whose operands alternate between
        // fixnum and Bignum used to deopt on every Bignum (2M exits on 2M
        // iterations of an xorshift), and never recompiled, because the
        // profile had already been consulted.
        ir.redirect_deopts(slow);
        let outcome = self.fire_binary_inline(
            &mut fast,
            ir,
            op,
            lhs,
            rhs,
            inline_class,
            rhs_class,
            bc_pos,
            None,
        );
        ir.end_deopt_redirect();
        if !matches!(outcome, Some(BinaryInlineOutcome::Done)) {
            // A generator that declined has no arm to be; back the whole
            // dispatch out and let the caller emit the ordinary form.
            ir.restore(ir_save);
            *state = state_save;
            return Ok(false);
        }
        self.end_arm(fast, ir, &merge, true);

        // ---- nil arm: `nil == x` ⇔ `x` is nil, decided by the raw bits.
        if nil_arm {
            ir.push(AsmInst::Label(nil_chk));
            // Rdi still holds the receiver: the only way here is arm 1's
            // class branch, which sits after the load.
            let mut narm = entry.clone();
            ir.push(AsmInst::BrClassNe(GP::Rdi, CachedClass::NIL, slow));
            narm.load(ir, rhs, GP::Rsi);
            // `IntegerCmpImm` is a raw `cmp` + flag-to-bool; `NIL_VALUE` is
            // not a tagged fixnum, but for `Eq` bit-equality is exactly the
            // question (no other value shares nil's encoding). `===` on nil
            // is the same identity test.
            ir.push(AsmInst::IntegerCmpImm {
                kind: CmpKind::Eq,
                dst: None,
                lhs: GP::Rsi,
                imm: crate::value::NIL_VALUE as i32,
            });
            narm.def_rax2acc(ir, dst);
            self.end_arm(narm, ir, &merge, true);
            self.record_bop_dep(CachedClass::NIL, op);
        }

        // ---- identity arm: the receivers whose `==` is `BasicObject#==`,
        // in front of the helper (see `identity_cmp_classes`).
        ir.push(AsmInst::Label(slow));
        let mut rest = entry.clone();
        if let Some(kind) = binop.cmp_kind() {
            let identity = self.identity_cmp_classes(kind, callid);
            if !identity.is_empty() {
                let miss = self.label();
                self.guard_class_version(&mut rest, ir, true);
                self.emit_identity_cmp_arm(&rest, ir, &merge, kind, identity, dst, lhs, rhs, miss);
                ir.push(AsmInst::Label(miss));
            }
        }

        // ---- residual arm: every other operand pair, through the generic
        // helper.
        self.emit_generic_binary(
            &mut rest,
            ir,
            binop,
            dst,
            lhs,
            rhs,
            case_semantics,
            is_func_call,
        );
        self.end_arm(rest, ir, &merge, false);

        self.bind_merge(state, ir, merge);
        Ok(true)
    }

    ///
    /// The receiver classes the VM saw at this `==` / `!=` site (*kind*)
    /// for which the operator is the identity test and nothing else:
    /// `==` resolves to `BasicObject#==` — and, for `!=`, `!=` to
    /// `BasicObject#!=`, which asks `==` as C does, with no refinement —
    /// through a method the site may call. Each with the visibility the
    /// operator's method has, for the record.
    ///
    /// Such a site is answered by comparing the two operands' bits; it
    /// used to run the generic helper, which finds that out with a method
    /// lookup on every execution (#2652). Empty for any other operator.
    ///
    /// Heap classes only. The immediates are what `opt_eq_cmp` decides
    /// inline in front of the helper anyway, and a Float or a Bignum is a
    /// representation no class branch tests.
    ///
    fn identity_cmp_classes(
        &self,
        kind: CmpKind,
        callid: CallSiteId,
    ) -> Vec<(CachedClass, Visibility)> {
        if !matches!(kind, CmpKind::Eq | CmpKind::Ne) {
            return vec![];
        }
        let (Some(identity), Some(default_neq)) =
            (self.store.identity_eq_fid(), self.store.default_neq())
        else {
            return vec![];
        };
        let is_func_call = self.store[callid].is_func_call();
        let mut classes: Vec<(CachedClass, Visibility)> = vec![];
        for entry in self.store[callid].pmc.entries() {
            let class = entry.recv;
            if OPT_EQ_IMMEDIATE_CLASSES.iter().any(|c| class.is(*c))
                || class == CachedClass::FLOAT
                // A synthetic tag (`BOOL_CLASS`, `BIGNUM_CLASS`).
                || self.store[class.id()].try_get_module().is_none()
                || classes.iter().any(|(c, _)| *c == class)
            {
                continue;
            }
            let resolved = if kind == CmpKind::Eq {
                self.jit_check_method(class, IdentId::_EQ)
                    .filter(|(fid, _)| *fid == identity)
            } else {
                self.jit_check_method(class, IdentId::_NEQ)
                    .filter(|(fid, _)| *fid == default_neq)
                    .filter(|_| self.funcall_eq_fid(class) == Some(identity))
            };
            if let Some((_, visibility)) = resolved
                && (is_func_call || visibility == Visibility::Public)
            {
                classes.push((class, visibility));
            }
        }
        classes
    }

    /// `class#==` as `BasicObject#!=` finds it: with no refinement.
    fn funcall_eq_fid(&self, class: CachedClass) -> Option<FuncId> {
        self.store
            .lookup_method(
                class.id(),
                IdentId::_EQ,
                RefinementSetId::EMPTY,
                self.class_version(),
            )?
            .func_id()
    }

    ///
    /// The arm of [`identity_cmp_classes`](Self::identity_cmp_classes): a
    /// receiver of one of *classes* is compared with the argument bit for
    /// bit, any other goes to *miss*.
    ///
    /// *base* is the state at the dispatch's entry with the class version
    /// guarded — the arm rests on the resolutions recorded here, which the
    /// class-version salvage re-asks (visibility included: `private :==`
    /// changes no resolution and makes the call an error).
    ///
    #[allow(clippy::too_many_arguments)]
    fn emit_identity_cmp_arm(
        &mut self,
        base: &AbstractState,
        ir: &mut AsmIr,
        merge: &super::dispatch::DispatchMerge,
        kind: CmpKind,
        classes: Vec<(CachedClass, Visibility)>,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        miss: JitLabel,
    ) {
        debug_assert!(base.class_version_guard());
        let identity = self.store.identity_eq_fid();
        let (name, func_id) = if kind == CmpKind::Eq {
            (IdentId::_EQ, identity)
        } else {
            (IdentId::_NEQ, self.store.default_neq())
        };
        for &(class, visibility) in &classes {
            self.deps.inline_method_cache.push(InlineCacheEntry {
                recv_class: class,
                name: Some(name),
                refinements: self.refinements(),
                func_id,
                super_of: None,
                visibility: Some(visibility),
                caller: Some(self.self_class()),
            });
            if kind == CmpKind::Ne {
                self.assume_funcall_resolution(class, IdentId::_EQ, identity);
            }
        }
        let classes: Box<[CachedClass]> = classes.into_iter().map(|(class, _)| class).collect();
        let mut arm = base.clone();
        arm.load(ir, lhs, GP::Rdi);
        ir.push(AsmInst::BrClassNotIn(GP::Rdi, classes, miss));
        arm.load(ir, rhs, GP::Rsi);
        if let Some(slot) = self.wants_cond_flags(dst) {
            // Only the branch that follows reads the answer: it is left
            // in the flags (a raw `cmp`, which is the question here).
            ir.cmp_flags(GP::Rdi, GP::Rsi);
            arm.def_C(slot, Value::nil());
            self.set_cond_flags(slot, CondFlags::Int(kind));
        } else {
            ir.push(AsmInst::IntegerCmpReg {
                kind,
                dst: None,
                lhs: GP::Rdi,
                rhs: GP::Rsi,
            });
            arm.def_rax2acc(ir, dst);
        }
        self.end_arm(arm, ir, merge, true);
    }

    ///
    /// Answer a polymorphic `==` / `!=` site with no inline arm whose
    /// receivers include classes that compare by identity
    /// ([`identity_cmp_classes`](Self::identity_cmp_classes)):
    ///
    /// ```text
    ///         br_class_not_in rdi, {C0, C1, ..} -> slow
    ///         cmp rdi, rsi
    ///         br merge
    ///   slow: <generic helper>               (correct for *any* operand pair)
    ///   merge:
    /// ```
    ///
    /// Returns `false` (leaving *state* and *ir* untouched) when the site
    /// does not qualify.
    ///
    #[allow(clippy::too_many_arguments)]
    fn binary_identity_dispatch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        binop: BinaryOp,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        case_semantics: bool,
        bc_pos: BcIndex,
    ) -> bool {
        let Some(kind) = binop.cmp_kind() else {
            return false;
        };
        let Some(callid) = self.store.get_callsite_id(self.iseq_id(), bc_pos) else {
            return false;
        };
        let classes = self.identity_cmp_classes(kind, callid);
        if classes.is_empty() {
            return false;
        }
        let is_func_call = self.store[callid].is_func_call();

        let (entry, merge) = self.declare_merge(state, ir, &[lhs, rhs], dst);
        let slow = self.label();
        let mut rest = entry;
        self.guard_class_version(&mut rest, ir, true);
        self.emit_identity_cmp_arm(&rest, ir, &merge, kind, classes, dst, lhs, rhs, slow);

        ir.push(AsmInst::Label(slow));
        self.emit_generic_binary(
            &mut rest,
            ir,
            binop,
            dst,
            lhs,
            rhs,
            case_semantics,
            is_func_call,
        );
        self.end_arm(rest, ir, &merge, false);

        self.bind_merge(state, ir, merge);
        true
    }

    ///
    /// The fixnum / Float profile of a binary site: the PMC plus the pair
    /// still sitting in the inline cache (*ic*) — the interpreter's fixnum
    /// fast path stamps `Integer`/`Integer` into the cache without
    /// recording, so that pair reaches the PMC only when another one
    /// displaces it. A class the abstract state proves for an operand
    /// replaces what the profile says of that side.
    ///
    /// A pair without a Float that the site took in one streak only, and
    /// is not taking now, is its history (a warm-up on Integers, an
    /// accumulator's first `nil`) rather than part of the mix, and is left
    /// out — unless the site is *stamped* by an exit of the code compiled
    /// without it (`RecompileReason::NumericMix` / `IntegerOverflow`): a
    /// stamped site counts everything it ever saw.
    ///
    /// `None` when the state proves both operands (nothing varies), or one
    /// of them to be neither a fixnum nor a Float.
    ///
    fn numeric_profile(
        &self,
        state: &AbstractState,
        callid: CallSiteId,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        stamped: bool,
    ) -> Option<NumericProfile> {
        #[derive(Clone, Copy, PartialEq)]
        enum Num {
            Fixnum,
            Float,
            Other,
        }
        let of_class = |class: CachedClass| {
            if class == CachedClass::INTEGER {
                Num::Fixnum
            } else if class == CachedClass::FLOAT {
                Num::Float
            } else {
                // A heap Integer (`BIGNUM_CLASS`) included.
                Num::Other
            }
        };
        let proven = |class: Option<ClassId>| class.map(|c| of_class(CachedClass::from_class(c)));
        let (lhs_proven, rhs_proven) = (proven(state.class(lhs)), proven(state.class(rhs)));
        if lhs_proven == Some(Num::Other)
            || rhs_proven == Some(Num::Other)
            || (lhs_proven.is_some() && rhs_proven.is_some())
        {
            return None;
        }
        let pmc = &self.store[callid].pmc;
        let mut profile = NumericProfile {
            other: pmc.overflow() != 0,
            ..Default::default()
        };
        let pairs = pmc
            .entries()
            .iter()
            // The inline cache's pair is in the PMC too, unless it is the
            // fast path's.
            .filter(|e| Some((e.recv, e.arg)) != ic.map(|(l, r)| (l, Some(r))))
            .map(|e| (e.recv, e.arg, e.count <= 1))
            .chain(ic.map(|(l, r)| (l, Some(r), false)));
        for (l, r, once) in pairs {
            let l = lhs_proven.unwrap_or_else(|| of_class(l));
            let r = rhs_proven.unwrap_or_else(|| r.map_or(Num::Other, of_class));
            let no_float = l != Num::Float && r != Num::Float;
            if once && no_float && !stamped {
                continue;
            }
            if l == Num::Other || r == Num::Other {
                profile.other = true;
                continue;
            }
            profile.lf |= l == Num::Float;
            profile.li |= l == Num::Fixnum;
            profile.rf |= r == Num::Float;
            profile.ri |= r == Num::Fixnum;
            profile.ii |= l == Num::Fixnum && r == Num::Fixnum;
        }
        Some(profile)
    }

    ///
    /// `+ - * /` at a site whose operands are a mix of fixnums and Floats:
    /// compute in an fpr whichever each operand turns out to be, instead of
    /// compiling the inline cache's last pair and leaving on every other
    /// one (#2651).
    ///
    /// The profile is [`Self::numeric_profile`]'s. A class the abstract
    /// state proves for an operand replaces what it says of that side —
    /// `s += x` with `s` a proven Float is a site whose argument alone
    /// varies, and the two-arm dispatch of step 2 is not even attempted
    /// for it. A pair without a Float that is the site's history only is
    /// left out: three arms for it would box every result of a site that
    /// computes Floats from here on. Should it come back, the exits below
    /// stamp the site.
    ///
    /// **Form A** — every observed pair holds a Float, and nothing but
    /// fixnums and Floats was seen:
    ///
    /// ```text
    ///         [both fixnums?            -> exit]   only if both sides can be
    ///         lhs, rhs -> fpr (a fixnum is converted, anything else exits)
    ///         op
    /// ```
    ///
    /// No arms, no merge: the result is an unboxed Float like a
    /// monomorphic Float site's. Its exits are counter-gated recompiles:
    /// the pair that left runs in the interpreter, which puts it in the
    /// inline cache or the PMC, so the recompile finds it in the profile
    /// and compiles form B, or a wider form A. The first of them stamps
    /// the site (`RecompileReason::NumericMix`, one-shot); at a stamped
    /// site (*mixed*) they are `BecamePolymorphic`, which the unit's
    /// recompile budget bounds.
    ///
    /// **Form B** — a fixnum-fixnum pair or another class was seen:
    ///
    /// ```text
    ///         lhs fixnum? rhs fixnum?   -> float   (only if the pair was seen)
    ///         <Integer#op>              its exits (overflow, zero divisor) -> slow
    ///         br merge
    ///  float: lhs, rhs -> fpr           anything but a fixnum / Float -> slow
    ///         op                        (two fixnums -> slow if there is no fixnum arm)
    ///         br merge
    ///   slow: <generic helper>
    ///  merge:
    /// ```
    ///
    /// The arms disagree on the kind of the result, so the merge is a
    /// boxed value — which is what `binary_dispatch` declines such a site
    /// for, to keep a Float site's result unboxed. Here the alternative is
    /// a side exit on every execution of the other pair.
    ///
    /// Returns `Ok(false)`, with *state* and *ir* untouched, for a site
    /// that is no such mix.
    ///
    #[allow(clippy::too_many_arguments)]
    fn numeric_dispatch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        kind: BinOpK,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        // The site is stamped by a fixnum body's arithmetic exit
        // (`compile_binary` 2a).
        overflowed: bool,
        bc_pos: BcIndex,
    ) -> JitResult<bool> {
        let Some(float_op) = FloatArithmetic::new(kind) else {
            return Ok(false);
        };
        // The site is stamped by an exit of a body compiled for fewer
        // pairs than it meets (`RecompileReason::NumericMix`).
        let mixed = self.iseq().get_pc(bc_pos).numeric_mixed();
        let Some(callid) = self.store.get_callsite_id(self.iseq_id(), bc_pos) else {
            return Ok(false);
        };
        if !self.store[callid].is_simple() || ir.deopts_redirected() {
            return Ok(false);
        }
        let binop = BinaryOp::Arith(kind);
        let op: IdentId = binop.into();

        // ---- what each side can be.
        let Some(profile) = self.numeric_profile(state, callid, lhs, rhs, ic, overflowed || mixed)
        else {
            return Ok(false);
        };
        if !profile.is_mix() {
            return Ok(false);
        }
        if state.is_bigint_literal_sign(lhs).is_some()
            || state.is_bigint_literal_sign(rhs).is_some()
        {
            return Ok(false);
        }
        if !self.basic_op_assumable(CachedClass::INTEGER, op)
            || !self.basic_op_assumable(CachedClass::FLOAT, op)
        {
            return Ok(false);
        }
        let info = profile.info(lhs, rhs);
        let NumericProfile {
            li, ri, ii, other, ..
        } = profile;

        if !ii && !other {
            // ---- form A.
            if let Some(target) = self.recv_miss_recompile_target() {
                let reason = if mixed || overflowed {
                    RecompileReason::BecamePolymorphic
                } else {
                    RecompileReason::NumericMix
                };
                ir.recompile_deopts(reason, target);
            }
            if li && ri {
                // Two fixnums answer an Integer, which this body cannot.
                let ok = self.label();
                state.load(ir, lhs, GP::Rdi);
                state.load(ir, rhs, GP::Rsi);
                let deopt = ir.new_deopt(state);
                ir.push(AsmInst::BrClassNe(GP::Rdi, CachedClass::INTEGER, ok));
                ir.push(AsmInst::GuardClass(GP::Rsi, CachedClass::FLOAT, deopt));
                ir.push(AsmInst::Label(ok));
            }
            float_op.emit(state, ir, dst, info);
            ir.end_deopt_recompile();
            self.record_bop_dep(CachedClass::INTEGER, op);
            self.record_bop_dep(CachedClass::FLOAT, op);
            // Pure arithmetic, as the monomorphic Integer / Float bodies.
            self.restore_unfrozen(dst);
            return Ok(true);
        }

        // ---- form B.
        //
        // The helper has an error exit, which a frameless body cannot
        // contain: it would cost the callee its frame, and a method this
        // small is mostly its call. While the profile holds nothing but
        // fixnums and Floats, such a body leaves where the others branch
        // to the helper — through the stamping exit of a fixnum body
        // (step 4), so a site that does overflow, or meets another class,
        // gets the helper, and the frame, from the recompile on.
        let exit_target = (self.in_frameless_frame() && !other && !overflowed)
            .then(|| self.recv_miss_recompile_target())
            .flatten();
        let is_func_call = self.store[callid].is_func_call();
        let state_save = state.clone();
        let ir_save = ir.save();
        let (entry, merge) = self.declare_merge(state, ir, &[lhs, rhs], dst);
        let slow = self.label();
        let float_arm = self.label();
        let arm_exits = |ir: &mut AsmIr| match exit_target {
            Some(target) => ir.recompile_deopts(RecompileReason::IntegerOverflow, target),
            None => ir.redirect_deopts(slow),
        };
        let end_arm_exits = |ir: &mut AsmIr| {
            ir.end_deopt_recompile();
            ir.end_deopt_redirect();
        };

        if ii {
            // ---- the fixnum arm.
            let mut iarm = entry.clone();
            iarm.load(ir, lhs, GP::Rdi);
            ir.push(AsmInst::BrClassNe(GP::Rdi, CachedClass::INTEGER, float_arm));
            iarm.guard_class_state(lhs, CachedClass::INTEGER);
            iarm.load(ir, rhs, GP::Rsi);
            ir.push(AsmInst::BrClassNe(GP::Rsi, CachedClass::INTEGER, float_arm));
            iarm.guard_class_state(rhs, CachedClass::INTEGER);
            // Overflow and a zero divisor are the helper's to answer.
            arm_exits(ir);
            let outcome = self.fire_binary_inline(
                &mut iarm,
                ir,
                op,
                lhs,
                rhs,
                CachedClass::INTEGER,
                Some(CachedClass::INTEGER),
                bc_pos,
                None,
            );
            end_arm_exits(ir);
            if !matches!(outcome, Some(BinaryInlineOutcome::Done)) {
                ir.restore(ir_save);
                *state = state_save;
                return Ok(false);
            }
            self.end_arm(iarm, ir, &merge, true);
        }

        // ---- the float arm: every other pair of fixnums and Floats.
        ir.push(AsmInst::Label(float_arm));
        let mut farm = entry.clone();
        if !ii && li && ri {
            // No fixnum arm: two fixnums take the helper.
            let ok = self.label();
            farm.load(ir, lhs, GP::Rdi);
            farm.load(ir, rhs, GP::Rsi);
            ir.push(AsmInst::BrClassNe(GP::Rdi, CachedClass::INTEGER, ok));
            ir.push(AsmInst::BrClassNe(GP::Rsi, CachedClass::INTEGER, ok));
            ir.push(AsmInst::Br(slow));
            ir.push(AsmInst::Label(ok));
        }
        arm_exits(ir);
        float_op.emit(&mut farm, ir, dst, info);
        end_arm_exits(ir);
        self.record_bop_dep(CachedClass::INTEGER, op);
        self.record_bop_dep(CachedClass::FLOAT, op);
        self.end_arm(farm, ir, &merge, exit_target.is_none());

        // ---- the residual arm: overflow, a zero divisor, a Bignum, any
        // other class.
        if exit_target.is_none() {
            ir.push(AsmInst::Label(slow));
            let mut rest = entry.clone();
            self.emit_generic_binary(&mut rest, ir, binop, dst, lhs, rhs, false, is_func_call);
            self.end_arm(rest, ir, &merge, false);
        }

        self.bind_merge(state, ir, merge);
        Ok(true)
    }

    ///
    /// `< <= > >= == != ===` at a site whose operands are a mix of fixnums
    /// and Floats: one compare in float registers whichever each operand
    /// turns out to be (a fixnum converted, within the range where that is
    /// exact), instead of compiling the inline cache's last pair and
    /// leaving on every other one (#2812). The comparisons' form A of
    /// [`Self::numeric_dispatch`] — and their only form, since the answer
    /// is a boolean whichever pair it is: no arms, nothing to merge, and
    /// under a `CondBr` it stays in the condition flags.
    ///
    /// ```text
    ///         lhs, rhs -> fpr           anything but a fixnum / Float,
    ///         compare                   a fixnum beyond 2**53 -> exit
    /// ```
    ///
    /// The exits are counter-gated recompiles that stamp the site
    /// (`RecompileReason::IntegerOverflow`, whose bit is free on a
    /// comparison). What left is either a class the interpreter then puts
    /// in the profile, which declines the site here from the recompile on,
    /// or a fixnum the conversion would round, which no profile shows. A
    /// site so stamped keeps its compare and puts the exits on the
    /// helper, behind a fixnum arm if two fixnums were seen (they compare
    /// exactly whatever their size):
    ///
    /// ```text
    ///         [lhs fixnum? rhs fixnum?  -> float
    ///          <Integer#op>
    ///          br merge]
    ///  float: lhs, rhs -> fpr           anything else -> slow
    ///         compare
    ///         br merge
    ///   slow: <generic helper>
    ///  merge:
    /// ```
    ///
    /// Returns `Ok(false)`, with *state* and *ir* untouched, for a site
    /// that is no such mix.
    ///
    #[allow(clippy::too_many_arguments)]
    fn numeric_cmp(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        case_semantics: bool,
        bc_pos: BcIndex,
    ) -> JitResult<bool> {
        // What the float registers compare: `===` is `==` for both classes.
        let fkind = match kind {
            CmpKind::TEq => CmpKind::Eq,
            kind => kind,
        };
        let pc = self.iseq().get_pc(bc_pos);
        // The site is stamped by an exit of a body compiled for one pair
        // (`compile_binary` step 4) / by an exit of the compare below.
        let mixed = pc.numeric_mixed();
        let inexact = pc.integer_overflowed();
        let Some(callid) = self.store.get_callsite_id(self.iseq_id(), bc_pos) else {
            return Ok(false);
        };
        if !self.store[callid].is_simple() || ir.deopts_redirected() {
            return Ok(false);
        }
        let binop = BinaryOp::Cmp(kind);
        let op: IdentId = binop.into();

        let Some(profile) = self.numeric_profile(state, callid, lhs, rhs, ic, mixed || inexact)
        else {
            return Ok(false);
        };
        if profile.other || !profile.is_mix() {
            return Ok(false);
        }
        if state.is_bigint_literal_sign(lhs).is_some()
            || state.is_bigint_literal_sign(rhs).is_some()
        {
            return Ok(false);
        }
        let Some(eq_fids) = self.numeric_cmp_licence(kind) else {
            return Ok(false);
        };
        let info = profile.info(lhs, rhs);
        if !state.float_cmp_literals_exact(info) {
            return Ok(false);
        }

        if !inexact {
            if let Some(target) = self.recv_miss_recompile_target() {
                ir.recompile_deopts(RecompileReason::IntegerOverflow, target);
            }
            self.numeric_cmp_body(state, ir, dst, info, fkind);
            ir.end_deopt_recompile();
            self.record_numeric_cmp(kind, eq_fids);
            // A pure compare, as the monomorphic Integer / Float bodies.
            self.restore_unfrozen(dst);
            return Ok(true);
        }

        let is_func_call = self.store[callid].is_func_call();
        let state_save = state.clone();
        let ir_save = ir.save();
        let (entry, merge) = self.declare_merge(state, ir, &[lhs, rhs], dst);
        let slow = self.label();
        let float_arm = self.label();

        if profile.ii {
            // ---- the fixnum arm.
            let mut iarm = entry.clone();
            iarm.load(ir, lhs, GP::Rdi);
            ir.push(AsmInst::BrClassNe(GP::Rdi, CachedClass::INTEGER, float_arm));
            iarm.guard_class_state(lhs, CachedClass::INTEGER);
            iarm.load(ir, rhs, GP::Rsi);
            ir.push(AsmInst::BrClassNe(GP::Rsi, CachedClass::INTEGER, float_arm));
            iarm.guard_class_state(rhs, CachedClass::INTEGER);
            ir.redirect_deopts(slow);
            let outcome = self.fire_binary_inline(
                &mut iarm,
                ir,
                op,
                lhs,
                rhs,
                CachedClass::INTEGER,
                Some(CachedClass::INTEGER),
                bc_pos,
                None,
            );
            ir.end_deopt_redirect();
            if !matches!(outcome, Some(BinaryInlineOutcome::Done)) {
                ir.restore(ir_save);
                *state = state_save;
                self.discard_cond_results();
                return Ok(false);
            }
            self.end_arm(iarm, ir, &merge, true);
        }

        // ---- the float arm: every other pair of fixnums and Floats the
        // conversion is exact for.
        ir.push(AsmInst::Label(float_arm));
        let mut farm = entry.clone();
        ir.redirect_deopts(slow);
        self.numeric_cmp_body(&mut farm, ir, dst, info, fkind);
        ir.end_deopt_redirect();
        self.record_numeric_cmp(kind, eq_fids);
        self.end_arm(farm, ir, &merge, true);

        // ---- the residual arm: a fixnum beyond 2**53, a Bignum, any
        // other class.
        ir.push(AsmInst::Label(slow));
        let mut rest = entry.clone();
        self.emit_generic_binary(
            &mut rest,
            ir,
            binop,
            dst,
            lhs,
            rhs,
            case_semantics,
            is_func_call,
        );
        self.end_arm(rest, ir, &merge, false);

        self.bind_merge(state, ir, merge);
        Ok(true)
    }

    ///
    /// The compare of [`Self::numeric_cmp`]: in the condition flags when
    /// only the `CondBr` ahead reads it, a boolean in *dst* otherwise.
    ///
    fn numeric_cmp_body(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: Option<SlotId>,
        info: FBinOpInfo,
        kind: CmpKind,
    ) {
        if let Some(slot) = self.wants_cond_flags(dst)
            && let Some(flags) = state.gen_cmp_float_flags(ir, slot, info, kind)
        {
            self.set_cond_flags(slot, flags);
        } else {
            state.gen_cmp_float(ir, dst, info, kind);
        }
    }

    ///
    /// May one float compare answer *kind* for a fixnum or a Float on
    /// either side? It may while `Integer#op` and `Float#op` are both the
    /// builtins — the licence the guard-free generators take
    /// ([`Self::fire_binary_inline`]), for both classes at once.
    ///
    /// `!=` is the inherited `BasicObject#!=` for both, which answers
    /// `!(a == b)` with the `==` `rb_funcall` finds: that has to be the
    /// builtin too, as `object::object_ne` asks. The two `==` are handed
    /// back for [`Self::record_numeric_cmp`] to record (`None` for every
    /// other operator).
    ///
    fn numeric_cmp_licence(&self, kind: CmpKind) -> Option<Option<[FuncId; 2]>> {
        let op: IdentId = kind.into();
        let classes = [CachedClass::INTEGER, CachedClass::FLOAT];
        for class in classes {
            let (fid, _) = self.resolve_basic_op(class, op)?;
            if !self.basic_op_assumable(class, op) {
                return None;
            }
            if kind == CmpKind::Ne && Some(fid) != self.store.default_neq() {
                return None;
            }
        }
        if kind != CmpKind::Ne {
            return Some(None);
        }
        let eq = |class: CachedClass| {
            let fid = self.funcall_eq(class)?;
            (self.store.basic_op_armed_func(class.id(), IdentId::_EQ) == Some(fid)).then_some(fid)
        };
        Some(Some([eq(classes[0])?, eq(classes[1])?]))
    }

    /// Record what [`Self::numeric_cmp_licence`] answered on, once the
    /// compare is emitted.
    fn record_numeric_cmp(&mut self, kind: CmpKind, eq_fids: Option<[FuncId; 2]>) {
        let op: IdentId = kind.into();
        let classes = [CachedClass::INTEGER, CachedClass::FLOAT];
        for class in classes {
            self.record_bop_dep(class, op);
        }
        if let Some(fids) = eq_fids {
            for (class, fid) in classes.into_iter().zip(fids) {
                self.assume_funcall_eq(class, fid);
            }
        }
    }

    ///
    /// Answer a polymorphic site whose receiver the VM only ever saw as one
    /// (non-numeric) class with a two-arm dispatch around a direct call:
    ///
    /// ```text
    ///         br_class_ne rdi, C -> slow
    ///         <call C#op>                    (class-version guarded, no deopt)
    ///         br merge
    ///   slow: <generic helper>               (correct for *any* operand pair)
    ///   merge:
    /// ```
    ///
    /// The site is polymorphic in the inline cache's terms only: the pair
    /// key changed because the *argument* did. The receiver-keyed dispatch
    /// gives the one receiver class the call it would have had at a
    /// monomorphic site, with the helper — not a deopt — behind it for a
    /// receiver the VM never saw. Numeric receivers are left to the inline
    /// arms above, which already handle their argument variance.
    ///
    /// Returns `false` (leaving *state* and *ir* untouched) when the site
    /// does not qualify.
    ///
    #[allow(clippy::too_many_arguments)]
    fn binary_recv_dispatch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        binop: BinaryOp,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        case_semantics: bool,
        bc_pos: BcIndex,
    ) -> JitResult<bool> {
        let Some(callid) = self.store.get_callsite_id(self.iseq_id(), bc_pos) else {
            return Ok(false);
        };
        let op: IdentId = binop.into();
        let mut recvs = self.store[callid].pmc.entries().iter().map(|e| e.recv);
        let Some(recv_class) = recvs.next() else {
            return Ok(false);
        };
        if recv_class == CachedClass::INTEGER
            || recv_class == CachedClass::FLOAT
            // The Bignum tag is numeric too (and `BrClassNe` cannot test a
            // representation): its sites belong to the generic helper.
            || recv_class.is(BIGNUM_CLASS)
            || !recvs.all(|c| c == recv_class)
        {
            return Ok(false);
        }
        let Some((fid, visibility)) = self.jit_check_method(recv_class, op) else {
            return Ok(false);
        };
        // The ways out of `compile_method_call` that would leave the arm
        // unfinished, hoisted (as `pic_groups` does) so the arm always lands
        // on the merge.
        if self.jit_visibility_blocks(callid, visibility)
            || self.store[fid].possibly_capture_without_block()
        {
            return Ok(false);
        }
        let is_func_call = self.store[callid].is_func_call();

        let (entry, merge) = self.declare_merge(state, ir, &[lhs, rhs], dst);
        let slow = self.label();

        // ---- arm 1: the receiver class the VM saw, called directly.
        let mut fast = entry.clone();
        fast.load(ir, lhs, GP::Rdi);
        ir.push(AsmInst::BrClassNe(GP::Rdi, recv_class, slow));
        // Reaching the arm is the proof: `compile_method_call` sees a state
        // that already knows the class and emits no receiver guard.
        fast.guard_class_state(lhs, recv_class);
        let outcome = self.with_arm(false, |this| {
            this.compile_method_call(
                &mut fast,
                ir,
                recv_class,
                None,
                fid,
                visibility,
                callid,
                RecvMissMode::Plain,
            )
        })?;
        debug_assert!(matches!(outcome, CompileResult::Continue));
        self.end_arm(fast, ir, &merge, true);

        // ---- arm 2: every other operand pair, through the generic helper.
        ir.push(AsmInst::Label(slow));
        let mut rest = entry.clone();
        self.emit_generic_binary(
            &mut rest,
            ir,
            binop,
            dst,
            lhs,
            rhs,
            case_semantics,
            is_func_call,
        );
        self.end_arm(rest, ir, &merge, false);

        self.bind_merge(state, ir, merge);
        Ok(true)
    }

    ///
    /// Lower a binary site: the shared skeleton behind `BinOp` and `BinCmp`
    /// (plain, or fused — the comparison whose result only the following
    /// `CondBr` reads).
    ///
    /// All three are the same instruction shape — one receiver, one argument,
    /// an inline cache, a PMC, a call site — and lower through the same five
    /// steps:
    ///
    /// 1. read the operand classes off the abstract state / inline cache;
    /// 2. try the two-arm dispatch, for a site the VM saw taking several
    ///    receiver classes;
    /// 3. give up (deopt, or widen under loop analysis) when the receiver
    ///    class is unknown *and* uncached;
    /// 4. fire the registered inline generator for `lhs_class#op`;
    /// 5. fall back: the guard-free generic helper once the VM has marked
    ///    the site polymorphic, a guarded call while it is still monomorphic.
    ///
    /// What is genuinely per-opcode is the *sink* of a helper's result, and
    /// that is what the caller gets back in [`BinaryLowering`] to finish. Everything above it is shared, so a fix to the
    /// license checking, the bop dependency or the deopt policy lands on all
    /// three at once instead of on whichever tail happened to be edited.
    ///
    #[allow(clippy::too_many_arguments)]
    fn compile_binary(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        binop: BinaryOp,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        polymorphic: bool,
        // A fixnum-compiled body left this site through its arithmetic
        // exit (`RecompileReason::IntegerOverflow`): give it the two-arm
        // form whatever the profile says. Arithmetic sites only.
        overflowed: bool,
        bc_pos: BcIndex,
        // The fused comparison (`OptEq ..= OptTEq`, followed by the `CondBr`
        // that consumes it).
        fused: bool,
    ) -> JitResult<BinaryLowering> {
        // The fused comparison is the case/when and rescue-matching opcode,
        // and dispatches `===` with funcall semantics; every other form is a
        // public-only call.
        let case_semantics = fused;

        // ---- 0. `Klass === v` with a constant Class / Module receiver whose
        // `===` still resolves to the builtin `Module#===`: `case … when
        // Klass` and the explicit `String === v`. Lowered to an inline
        // superclass walk (`AsmInst::KindOfConst`) — no method lookup, no
        // builtin frame — for *any* rhs class, so the site never becomes
        // polymorphic in the first place. The resolution is the only
        // assumption; it is recorded in `inline_method_cache` so the
        // class-version salvage re-asks it, and a later `def self.===`
        // (singleton), a `Module#===` redefinition or a refinement fails
        // that check and recompiles. The walk itself reads the live chain,
        // so `include` after compile needs nothing. liquid-il spent 16 % of
        // an iteration dispatching this (1.23 M calls, ~310 instructions
        // each, `doc/activerecord_liquid_il_rack_investigation_2026-09.md`).
        if matches!(binop, BinaryOp::Cmp(CmpKind::TEq))
            && let Some(target) = state.is_class_or_module_literal(lhs)
            && let Some(func_id) = self.inline_module_teq(target)
        {
            self.deps.inline_method_cache.push(InlineCacheEntry {
                recv_class: target.as_val().class_for_ic(),
                name: Some(IdentId::_TEQ),
                refinements: self.refinements(),
                func_id: Some(func_id),
                super_of: None,
                visibility: None,
                caller: None,
            });
            self.guard_class_version(state, ir, true);
            // The answer is a function of the tested value's class, so a
            // class the abstract state has proven decides it here, as
            // `Kernel#is_a?` does (`kernel_is_a`): the walk runs at compile
            // time, the `CondBr` ahead resolves on the constant and the
            // side not taken is never compiled. At a site the VM saw with
            // one class of value only, the guard that proves it is emitted
            // first; the first `when` of a `case` then decides every later
            // one, and the body it selects knows the class of the subject.
            // A value of another class leaves through the guard and, once
            // the VM has marked the site polymorphic, recompiles the unit
            // into the walk below (which no class can miss).
            // An `include` / `prepend` that changes an answer moves the
            // class version without changing a method resolution, so each
            // answer is recorded for the salvage to re-walk
            // (`crate::ancestry`).
            let mut subject = state.class(rhs);
            if subject.is_none()
                && !polymorphic
                && let Some((_, profiled)) = ic
                && !profiled.is(BIGNUM_CLASS)
                && crate::ancestry::answer(self.store, profiled.id(), target.id()).is_some()
            {
                let heal = self.recv_miss_recompile_target();
                state.guard_recv_class(ir, rhs, profiled, heal);
                subject = state.class(rhs);
            }
            if let Some(class) = subject
                && let Some(answer) = crate::ancestry::answer(self.store, class, target.id())
            {
                self.assume_ancestry(class, target.id(), answer);
                state.def_C(dst, Immediate::bool(answer));
                return Ok(BinaryLowering::Emitted);
            }
            // A value of any class: the test itself, which asks the class
            // of the value at run time. What can be settled now is the
            // answer of the classes immediates have — for most targets
            // "none of them", one test of the tag bits — and, for a class
            // target, where it stands on the chain of its subclasses, so
            // that a heap value is one compare of its class's display
            // instead of a walk to the root.
            let (imm, depth) = self.kind_of_operands(target.id());
            if let Some(slot) = self.wants_cond_flags(dst) {
                // Only the branch ahead reads the answer: left in the
                // condition flags.
                let flags = state.gen_kind_of_flags(ir, slot, rhs, target.id(), imm, depth, false);
                self.set_cond_flags(slot, flags);
                return Ok(BinaryLowering::Emitted);
            }
            state.load(ir, rhs, GP::Rdi);
            ir.push(AsmInst::KindOfConst {
                reg: GP::Rdi,
                class: target.id(),
                imm,
                depth,
                exact: false,
                flags: false,
            });
            // Leaves `Value::bool` in rax, exactly like the generic helper:
            // `binary_cmp` parks it in *dst*, for the `CondBr` to test.
            return Ok(BinaryLowering::Generic);
        }

        let (lhs_class, rhs_class) = state.binary_class(lhs, rhs, ic);

        // ---- 1. A `when` literal of a `case` whose `when` values are all
        // literals (CaseTEq) whose class's `===` cannot be assumed — a
        // redefined `NilClass#==` takes `NilClass#===` down with it. CRuby's
        // `opt_case_dispatch` still compares such a key by value, so neither
        // the inline compare nor a call of `===` is right: the helper
        // decides per key. (While the `===` can be assumed, the inline
        // compare answers as the dispatch would.)
        if case_semantics
            && matches!(binop, BinaryOp::Cmp(CmpKind::TEq))
            && state.pc().op() == Some(Opcode::TEqDispatch)
            && lhs_class.is_none_or(|c| !self.basic_op_assumable(c, IdentId::_TEQ))
        {
            state.flush_gp(ir);
            self.emit_generic_binary(state, ir, binop, dst, lhs, rhs, case_semantics, true);
            return Ok(BinaryLowering::Emitted);
        }

        // ---- 2. A site the VM saw comparing more than one lhs class, whose
        // lhs the abstract state cannot pin down: dispatch instead of
        // guarding. (A proven lhs class is monomorphic by construction,
        // whatever the VM saw at other times.)
        //
        // Not attempted for a fused comparison: its polymorphic sites get
        // the nil/Integer peel (3c) or the guard-free residual instead, and
        // are a rounding error in practice: ~24 side exits across the whole
        // benchmark set, against 1.8M for the plain `BinCmp` the dispatch
        // does take.
        //
        // Use receiver dispatch for mixed sites. Keep pure numeric sites
        // on the unboxed paths below, including overflow and heap Integers.
        // Internal builtins see bootstrap operators, not live send targets.
        let pic_site = (polymorphic
            && !fused
            && !self.in_internal_builtin()
            && !ir.deopts_redirected()
            && state.class(lhs).is_none())
            .then(|| self.store.get_callsite_id(self.iseq_id(), bc_pos))
            .flatten()
            .filter(|&id| {
                let entries = self.store[id].pmc.entries();
                entries.iter().any(|e| e.recv != entries[0].recv)
                    && entries.iter().any(|e| {
                        !matches!(e.recv, CachedClass::INTEGER | CachedClass::FLOAT)
                            && !e.recv.is(BIGNUM_CLASS)
                    })
            });
        if let Some(callid) = pic_site
            && matches!(binop, BinaryOp::Arith(_))
            && self.compile_pic_call(state, ir, callid)?
        {
            return Ok(BinaryLowering::Emitted);
        }

        // First of all, `+ - * /` over a mix of fixnums and Floats, which
        // needs no arm per pair: both kinds of operand unbox into an fpr.
        // A stamped site (2a, or `RecompileReason::NumericMix`) counts as
        // well as a polymorphic one: the exit that stamped it may have
        // left on two fixnums, which the interpreter answers on its fast
        // path without marking the site.
        let mixed = self.iseq().get_pc(bc_pos).numeric_mixed();
        if (polymorphic || overflowed || mixed)
            && !case_semantics
            && let BinaryOp::Arith(kind) = binop
            && self.numeric_dispatch(state, ir, kind, dst, lhs, rhs, ic, overflowed, bc_pos)?
        {
            return Ok(BinaryLowering::Emitted);
        }
        // And the comparisons over such a mix, fused or not: one float
        // compare. Their second stamp is that compare's own exit.
        if let BinaryOp::Cmp(kind) = binop
            && (polymorphic || mixed || self.iseq().get_pc(bc_pos).integer_overflowed())
            && self.numeric_cmp(state, ir, kind, dst, lhs, rhs, ic, case_semantics, bc_pos)?
        {
            return Ok(BinaryLowering::Emitted);
        }
        if polymorphic
            && !case_semantics
            && state.class(lhs).is_none()
            && self.binary_dispatch(
                state, ir, binop, dst, lhs, rhs, rhs_class, false, false, bc_pos,
            )?
        {
            return Ok(BinaryLowering::Emitted);
        }
        // Comparisons keep their numeric and nil-specialized arms first.
        if let Some(callid) = pic_site
            && matches!(binop, BinaryOp::Cmp(_))
            && self.compile_pic_call(state, ir, callid)?
        {
            return Ok(BinaryLowering::Emitted);
        }
        // ---- 2a. An Integer site whose fixnum body kept leaving through
        // its arithmetic exit (`1 << sq` with `sq` reaching 62, a hash
        // multiply that overflows on every byte). The interpreter never
        // saw a class change — both operands are fixnums — so the profile
        // is of no help; the `IntegerOverflow` exit stamped the site
        // instead. The two-arm form puts the fixnum arm's exits on the
        // residual generic arm, which computes the Bignum result in place.
        // The fixnum arm is unchanged from the monomorphic body, so the
        // site's steady fixnum traffic pays one class branch and a boxed
        // `dst` at the merge for never deopting again.
        if overflowed
            && matches!(binop, BinaryOp::Arith(_))
            && lhs_class == Some(CachedClass::INTEGER)
            && rhs_class.is_some_and(|c| c == CachedClass::INTEGER || c.is(BIGNUM_CLASS))
            && self.binary_dispatch(
                state, ir, binop, dst, lhs, rhs, rhs_class, false, true, bc_pos,
            )?
        {
            return Ok(BinaryLowering::Emitted);
        }

        // ---- 3. Neither the state nor the cache knows the receiver class
        // (`Other(None, _)`, or the Shl-group `None`). There is nothing to
        // compile: deopt and recompile, so the block ends here.
        //
        // Both passes end it. In the codegen pass this is an *unconditional*
        // deopt — `recompile_and_deopt` emits `RecompileDeopt`, which always
        // exits to the interpreter — so the block never reaches whatever
        // follows, including a back-edge. The loop-analysis pass has to model
        // exactly that, and modelling it any other way is what makes the two
        // disagree: an analysis that continued past this point would record a
        // back-edge the codegen pass will not emit, or (worse) widen the loop
        // head for a body that never runs.
        //
        // Ending the *analysis* mid-block leaves the loop with no proven
        // back-edge, which `analyse_backedge_fixpoint` must not confuse with
        // "this loop always exits" — see the give-up handling there. A loop
        // whose back-edge is unreachable for want of a compilable instruction
        // is simply not a loop this JIT can compile.
        let Some(lhs_class) = lhs_class else {
            return Ok(BinaryLowering::Ceased(CompileResult::Recompile(
                RecompileReason::NotCached,
            )));
        };
        // ---- 3a. A numeric receiver the state proves, at a site the VM has
        // never run, with an argument class nobody knows: the Integer /
        // Float generators pick their emission from the argument class and
        // decline without one, which would leave an out-of-line call that
        // records nothing — every later compile would find the cache just
        // as empty and call out again. Deopt instead, so the interpreter
        // runs the site once and fills it.
        if ic.is_none()
            && rhs_class.is_none()
            && (lhs_class == CachedClass::INTEGER || lhs_class == CachedClass::FLOAT)
        {
            return Ok(BinaryLowering::Ceased(CompileResult::Recompile(
                RecompileReason::NotCached,
            )));
        }

        // ---- 3b. A comparison with exactly one bignum-constant operand
        // folds to its sign-decided answer here, BEFORE the inline
        // dispatch: the receiver guard the dispatch would emit is a
        // fixnum-representation test, which a bignum constant receiver
        // (`M64 >= x`) can never pass, so the fold has to intercept — the
        // constant side needs no runtime check at all, only the variable
        // side keeps its fixnum guard. Same discipline as
        // `fire_binary_inline`: the answer bakes in the builtin
        // comparison, so it is gated on bop assumability and records the
        // dependency.
        if let BinaryOp::Cmp(kind) = binop
            && lhs_class == CachedClass::INTEGER
            && !polymorphic
        {
            let rhs_big = state.is_bigint_literal_sign(rhs).is_some();
            let lhs_big = state.is_bigint_literal_sign(lhs).is_some();
            // Exactly one constant side, and the variable side profiled
            // Integer (that's where the fold's fixnum guard lands).
            if rhs_big != lhs_big
                && (rhs_big || rhs_class == Some(CachedClass::INTEGER))
                && self.basic_op_assumable(CachedClass::INTEGER, binop.into())
            {
                // `dst` becomes the constant answer; a following `CondBr`
                // resolves statically on it.
                if state.fold_bigint_const_cmp(ir, kind, dst, lhs, rhs) {
                    self.record_bop_dep(CachedClass::INTEGER, binop.into());
                    return Ok(BinaryLowering::Emitted);
                }
            }
        }

        // ---- 3c. A *fused* comparison at a site the VM marked polymorphic
        // and whose receiver genuinely alternates. These sites used to fall
        // through to the single-class
        // guard and side-exit on every off-class operand, forever (dewasm
        // DOOM: thousands of `Integer == nil` exits per tick, the "~24
        // fused side exits" note on step 2 notwithstanding). The 1/8-share
        // gate keeps the hot-class fast path for one-hot-class sites,
        // exactly as it does for the value dispatch.
        let fused_poly_callid = (polymorphic && case_semantics && state.class(lhs).is_none())
            .then(|| self.store.get_callsite_id(self.iseq_id(), bc_pos))
            .flatten();

        // The nil/Integer alternation gets real arms, not the C helper: the
        // arms of a *fused* dispatch need no value merge, because each one
        // branches for itself at its end (`end_arm` under the `CondBr`
        // sink) — the nil arm on one raw compare of the argument against
        // `NIL_VALUE`, the Integer arm on the flags of the ordinary inline
        // compare (whose receiver guard now only ever sees the leftover
        // classes).
        // Licence as everywhere: the nil arm bakes in `NilClass#==`/`===`,
        // so it is gated on and recorded against the basic-op pair.
        if let Some(callid) = fused_poly_callid
            // The arms answer in the condition flags for the `CondBr` ahead.
            && let Some(slot) = self.wants_cond_flags(dst)
            && matches!(binop, BinaryOp::Cmp(CmpKind::Eq | CmpKind::TEq))
            && self.pmc_recv_contains(callid, CachedClass::NIL)
            && self.pmc_recv_contains(callid, CachedClass::INTEGER)
            // The peel has no generic arm: a receiver outside {nil,
            // Integer} lands on the Integer arm's guard, a plain deopt. So
            // it only serves sites whose whole observed profile is the
            // nil/Integer pair — anything richer keeps the guard-free
            // residual routing below. No share gate: the nil arm costs the
            // hot class one untaken compare, while an under-1/8 nil share
            // still deopts on every appearance under a monomorphic guard.
            && self.store[callid]
                .pmc
                .entries()
                .iter()
                .all(|e| e.recv == CachedClass::NIL || e.recv == CachedClass::INTEGER)
            && self.basic_op_assumable(CachedClass::NIL, binop.into())
        {
            let state_save = state.clone();
            let ir_save = ir.save();
            let (entry, merge) = self.declare_merge(state, ir, &[lhs, rhs], dst);
            let not_nil = self.label();

            // nil arm: `nil == x` ⇔ `x` is nil — raw bit compare.
            let mut narm = entry.clone();
            narm.load(ir, lhs, GP::Rdi);
            ir.push(AsmInst::BrClassNe(GP::Rdi, CachedClass::NIL, not_nil));
            // Reaching the arm is the proof — and recording it is what
            // lets the merge keep `NilOr(Fixnum)` for `lhs` (nil arm ⊔
            // the Integer arm's fixnum guard) instead of ⊤.
            narm.guard_class_state(lhs, CachedClass::NIL);
            narm.flush_gp(ir);
            narm.load(ir, rhs, GP::Rsi);
            // Raw `cmp`; `NIL_VALUE` is not a tagged fixnum, but for `Eq`
            // bit-equality is exactly the question (no other value shares
            // nil's encoding; `===` on nil is the same test). Left in the
            // flags for the arm's branch.
            let nil_imm = crate::value::NIL_VALUE as i32;
            ir.cmp_imm_flags(GP::Rsi, nil_imm);
            narm.def_C(slot, Value::nil());
            self.set_cond_flags(slot, CondFlags::Int(CmpKind::Eq));
            self.end_arm(narm, ir, &merge, true);

            // Integer arm: the fused inline the mono path would have
            // emitted, now behind the nil peel — its fixnum guard still
            // deopts for a class the site never showed (the profile-subset
            // gate above keeps this to genuinely unobserved classes).
            ir.push(AsmInst::Label(not_nil));
            let mut iarm = entry.clone();
            match self.fire_binary_inline(
                &mut iarm,
                ir,
                binop.into(),
                lhs,
                rhs,
                CachedClass::INTEGER,
                rhs_class,
                bc_pos,
                None,
            ) {
                Some(BinaryInlineOutcome::Done) => {
                    self.record_bop_dep(CachedClass::NIL, binop.into());
                    self.end_arm(iarm, ir, &merge, false);
                    self.bind_merge(state, ir, merge);
                    return Ok(BinaryLowering::Emitted);
                }
                // The generator declined: back the peel out and take the
                // residual routing below.
                _ => {
                    ir.restore(ir_save);
                    *state = state_save;
                    self.discard_cond_results();
                }
            }
        }

        // Residual routing for the remaining fused polymorphic shapes: the
        // generic helper, which for `==`/`!=` is `opt_eq_cmp`'s inline
        // bit-equality fast path — guard-free either way. Unlike the peel
        // (whose nil arm costs the hot class one compare, so any observed
        // nil justifies it), sending *everything* to the helper taxes the
        // hot class on each execution, so the 1/8-share gate stands here.
        let fused_poly_residual =
            fused_poly_callid.is_some_and(|callid| self.pmc_really_alternates(callid));

        // ---- 4. One path for every operator: guard the receiver, run the
        // generator registered on `lhs_class#op`, and fall back for whatever
        // it declines. The generator picks its emission from the argument
        // class — `Integer#+` computes in GP registers for an Integer rhs and
        // in xmm for a Float one — so the Integer/Float pairs are not a case
        // the dispatcher knows about. `TEq` resolves `===` — on Integer an
        // alias of `==`, on Float a distinct FuncId with the Eq generator —
        // so `case`-style compares inline too.
        //
        // The emitted code carries no per-op check that the operator is still
        // the builtin: a basic-op redefinition is handled method-wide by
        // `set_bop_redefine`, identically on both arches. Compiled method
        // entries are reverted (x86 `apply_jmp_patch_address` to `vm_entry`;
        // aarch64 dispatch-slot zeroing in `invalidate_jit_code`), the VM's
        // `loop_start` handler is swapped for the no-opt one so stale OSR
        // loop bodies are never re-entered, and on-stack frames deopt on
        // return via the eviction walk's return-address patching (see
        // `emit_call`). A `def` executed *inside* JIT code is caught by the
        // `check_bop` after `MethodDef`/`SingletonMethodDef`.
        if !fused_poly_residual {
            // A site still monomorphic in the VM's eyes gets the plain
            // single-class guard — but that guard must not deopt forever
            // once the program *does* start feeding it a second class
            // (compile-before-variance is pure timing: the DOOM shape is a
            // fused `prev == key` whose `prev` starts feeding `nil` only
            // after the site compiled). Hand the guard a counter-gated
            // recompiling exit instead: after a few misses the site
            // recompiles and, now marked polymorphic, takes the dispatch /
            // residual treatment above. The exit only actually recompiles
            // once the VM has stamped the site's POLY byte (see the
            // `BecamePolymorphic` gate in the side-exit lowering), so a
            // miss the profile cannot describe as a class change can never
            // recompile-livelock (the activerecord `out_of_range?` storm
            // shape). A Bignum miss *is* a class change here — the binop
            // ICs record heap Integers under `BIGNUM_CLASS` — so a
            // fixnum-compiled site that starts seeing Bignums heals into
            // the dispatch, whose `Integer` arm is the fixnum tag test and
            // whose residual arm is exactly where the Bignum share wants
            // to run. At a site already compiled polymorphic, reaching
            // here means the polymorphic treatments were tried at *this*
            // compile and declined; a recompile would reproduce this very
            // body, so the guard deopts plainly.
            let heal = (!polymorphic)
                .then(|| self.recv_miss_recompile_target())
                .flatten();
            // A fixnum × fixnum arithmetic site's other exits — overflow,
            // shift width, zero divisor, a non-fixnum argument — are
            // invisible to the interpreter's profile (see 2a), so they are
            // counter-gated `IntegerOverflow` recompiles of the unit rather
            // than plain deopts: the exit stamps the site, and the
            // recompile takes 2a. Never for a site already stamped (a
            // generator that declined the two-arm form would otherwise
            // recompile on every few misses), and never for the
            // comparisons, which have no such exit.
            let overflow_recompile = matches!(binop, BinaryOp::Arith(_))
                && !overflowed
                && lhs_class == CachedClass::INTEGER
                && rhs_class == Some(CachedClass::INTEGER);
            // `+ - * /` compiled for one pair of fixnum / Float with a
            // Float in it gets an exit of the same kind, with a stamp of
            // its own (`NumericMix`), for its operand guards, the
            // receiver's included: a site compiled before its operands
            // started to vary (or by a unit that read the inline cache at
            // another moment than its neighbours) must not leave on every
            // other pair for good. `BecamePolymorphic` would not do: two
            // fixnums are the interpreter's fast path, which writes the
            // inline cache without marking the site. The recompile then
            // finds the pair that left in the cache or the PMC, and
            // `numeric_dispatch` covers it. One-shot per site, as above.
            //
            // The comparisons take it for any pair of the two classes,
            // two fixnums included (they have no arithmetic exit to share
            // it with): `numeric_cmp` is their form for a mix.
            let is_cmp = matches!(binop, BinaryOp::Cmp(_));
            let numeric_recompile = !overflowed
                && !mixed
                && (matches!(
                    binop,
                    BinaryOp::Arith(kind) if FloatArithmetic::new(kind).is_some()
                ) || is_cmp)
                && !overflow_recompile
                && (lhs_class == CachedClass::INTEGER || lhs_class == CachedClass::FLOAT)
                && rhs_class.is_some_and(|c| c == CachedClass::INTEGER || c == CachedClass::FLOAT);
            let heal = if numeric_recompile { None } else { heal };
            if (overflow_recompile || numeric_recompile)
                && let Some(target) = self.recv_miss_recompile_target()
            {
                let reason = if numeric_recompile {
                    RecompileReason::NumericMix
                } else {
                    RecompileReason::IntegerOverflow
                };
                ir.recompile_deopts(reason, target);
            }
            let outcome = self.fire_binary_inline(
                state,
                ir,
                binop.into(),
                lhs,
                rhs,
                lhs_class,
                rhs_class,
                bc_pos,
                heal,
            );
            ir.end_deopt_recompile();
            match outcome {
                Some(BinaryInlineOutcome::Done) => {
                    // ④-b: the Integer/Float inline lowerings are pure
                    // arithmetic — overflow promotes via a Rust helper, guards
                    // and errors exit the trace, nothing dispatches Ruby code —
                    // so the unfrozen-slot proofs survive them. Other classes'
                    // inline generators are not audited for that; drop the
                    // proofs there.
                    if (lhs_class == CachedClass::INTEGER || lhs_class == CachedClass::FLOAT)
                        && (rhs_class == Some(CachedClass::INTEGER) || rhs_class == Some(CachedClass::FLOAT))
                    {
                        self.restore_unfrozen(dst);
                    }
                    return Ok(BinaryLowering::Emitted);
                }
                Some(BinaryInlineOutcome::Declined) | None => {}
            }
        }

        // ---- 5. The residual.
        if polymorphic {
            // A site whose *argument* class varies while the receiver stays
            // one class — `children << node` over a dozen node classes — is
            // polymorphic only because the inline cache is keyed on the
            // pair. Its receiver's operator has no guard-free inline arm
            // (`Array#<<` is a builtin the bop table does not track), so it
            // used to fall straight to the generic helper: `invoke_method`
            // and a global-method-cache probe on every execution, twenty
            // times a monomorphic call. Branch on the receiver into a direct
            // call of the one method the VM saw instead, and let anything
            // else take the helper.
            if !fused
                && self.binary_recv_dispatch(state, ir, binop, dst, lhs, rhs, case_semantics, bc_pos)?
            {
                return Ok(BinaryLowering::Emitted);
            }
            // Several receiver classes, some of which compare by identity
            // (`==` / `!=` only, so the fused form is the same question:
            // its funcall semantics are `===`'s).
            if self.binary_identity_dispatch(state, ir, binop, dst, lhs, rhs, case_semantics, bc_pos) {
                return Ok(BinaryLowering::Emitted);
            }
            // Any C-ABI call flushes at its `get_using_fpr` chokepoint; the
            // GP pool has to be spilled here because the helper clobbers it.
            state.flush_gp(ir);
            let is_func_call = self
                .store
                .get_callsite_id(self.iseq_id(), bc_pos)
                .is_some_and(|c| self.store[c].is_func_call());
            self.emit_generic_binary(
                state,
                ir,
                binop,
                dst,
                lhs,
                rhs,
                case_semantics,
                is_func_call,
            );
            return Ok(BinaryLowering::Emitted);
        }
        // A BOOL_CLASS receiver whose operator has no unified resolution
        // (TrueClass and FalseClass diverge on it — a user redefinition on
        // one class; the builtin `|`, which diverges only by boolean.rb's
        // alias, inlines through `resolve_binary_inline_target`) has
        // nothing to guard:
        // the profile tags every boolean BOOL_CLASS, so a recompile re-asks
        // the same unanswerable question and the site deopts forever.
        // Dispatch through the generic helper instead.
        if lhs_class == CachedClass::BOOL
            && self
                .jit_check_method(lhs_class, IdentId::from(binop))
                .is_none()
            && !(IdentId::from(binop) == IdentId::_BOR
                && self.basic_op_assumable(lhs_class, IdentId::_BOR))
        {
            state.flush_gp(ir);
            let is_func_call = self
                .store
                .get_callsite_id(self.iseq_id(), bc_pos)
                .is_some_and(|c| self.store[c].is_func_call());
            self.emit_generic_binary(
                state,
                ir,
                binop,
                dst,
                lhs,
                rhs,
                case_semantics,
                is_func_call,
            );
            return Ok(BinaryLowering::Emitted);
        }
        // A Bignum-profiled receiver has no inline form and nothing worth
        // guarding: a direct call would need a compound representation
        // guard, and the generic helper already dispatches a heap Integer
        // correctly. Same treatment as the unresolvable BOOL case above —
        // and a site that later turns fixnum flips polymorphic (the tag
        // change stamps POLY) and takes the dispatch, whose Integer arm
        // serves the fixnum share inline.
        if lhs_class.is(BIGNUM_CLASS) {
            state.flush_gp(ir);
            let is_func_call = self
                .store
                .get_callsite_id(self.iseq_id(), bc_pos)
                .is_some_and(|c| self.store[c].is_func_call());
            self.emit_generic_binary(
                state,
                ir,
                binop,
                dst,
                lhs,
                rhs,
                case_semantics,
                is_func_call,
            );
            return Ok(BinaryLowering::Emitted);
        }
        // Still monomorphic: make the recv-class guard recompile on a miss, so
        // the site flips to the treatment above the moment the VM observes
        // class variance rather than side-exiting forever.
        //
        // No GP flush: this is the method-call lowering, which flushes where
        // it calls out (`get_using_fpr`), so an inline generator
        // (`Array#<<`) reads its operands from their registers.
        Ok(BinaryLowering::Called(self.call_binary_method(
            state,
            ir,
            lhs,
            rhs,
            lhs_class,
            rhs_class,
            IdentId::from(binop),
            bc_pos,
            RecvMissMode::PartB,
        )?))
    }

    pub(super) fn binary_op(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        kind: BinOpK,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        polymorphic: bool,
        overflowed: bool,
        bc_pos: BcIndex,
    ) -> JitResult<CompileResult> {
        match self.compile_binary(
            state,
            ir,
            kind.into(),
            dst,
            lhs,
            rhs,
            ic,
            polymorphic,
            overflowed,
            bc_pos,
            false,
        )? {
            BinaryLowering::Emitted => Ok(CompileResult::Continue),
            BinaryLowering::Generic => {
                state.def_rax2acc(ir, dst);
                Ok(CompileResult::Continue)
            }
            BinaryLowering::Called(res) | BinaryLowering::Ceased(res) => Ok(res),
        }
    }

    pub(super) fn binary_cmp(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        kind: CmpKind,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        ic: Option<(CachedClass, CachedClass)>,
        polymorphic: bool,
        // Only the following `CondBr` reads the result (`OptEq ..= OptTEq`):
        // case/when semantics for `===`, and the inline compare may answer
        // in the condition flags.
        fused: bool,
        bc_pos: BcIndex,
    ) -> JitResult<CompileResult> {
        match self.compile_binary(
            state,
            ir,
            kind.into(),
            dst,
            lhs,
            rhs,
            ic,
            polymorphic,
            false,
            bc_pos,
            fused,
        )? {
            BinaryLowering::Emitted => Ok(CompileResult::Continue),
            BinaryLowering::Generic => {
                state.def_rax2acc(ir, dst);
                Ok(CompileResult::Continue)
            }
            BinaryLowering::Called(res) | BinaryLowering::Ceased(res) => Ok(res),
        }
    }

    ///
    /// Whether `target === v` may be lowered inline (`AsmInst::KindOfConst`):
    /// the builtin `Module#===`'s `FuncId` when `===` on *target* still
    /// resolves to it, `None` for a `def self.===` on the class, a
    /// redefined `Module#===`, or a refinement active in the compiling body.
    ///
    fn inline_module_teq(&self, target: Module) -> Option<FuncId> {
        let (fid, _) = self.jit_check_method(target.as_val().class_for_ic(), IdentId::_TEQ)?;
        // Version passed explicitly: `check_method_for_class` reads the
        // version through the CODEGEN RefCell, which this compilation
        // already holds mutably.
        let builtin = self
            .store
            .lookup_method(
                MODULE_CLASS,
                IdentId::_TEQ,
                RefinementSetId::EMPTY,
                self.class_version(),
            )?
            .func_id()?;
        (fid == builtin && matches!(self.store[fid].kind, FuncKind::Builtin { .. })).then_some(fid)
    }

    ///
    /// `recv <=> arg` at a call site that resolved to the builtin
    /// `Integer#<=>` / `Float#<=>` (*func_id*, generator *f*) and whose
    /// argument class the abstract state does not know:
    ///
    /// ```text
    ///         <f, for an argument of the receiver's class>
    ///                                   its guards -> slow
    ///         br merge
    ///   slow: <the ordinary call of the builtin>
    ///   merge:
    /// ```
    ///
    /// A method call, unlike an operator instruction, records no argument
    /// class in the VM, so there is no profile to read the class off and no
    /// way to learn it by deopting: the body compiled after the side exit
    /// would know exactly as little. The site therefore speculates —
    /// numbers are mostly compared with numbers of their own kind — and a
    /// miss (a Float against an Integer receiver, a Bignum, an operand
    /// beyond the exact f64 range, anything that is not a number) makes
    /// the call the site would have made without the generator, instead of
    /// leaving compiled code. A miss so costs what it cost before, plus the
    /// failed check.
    ///
    /// The caller has emitted the class-version and receiver guards, which
    /// stand before the split, so the receiver in the residual arm is still
    /// of the class that resolved to the builtin.
    ///
    /// In a frameless body the call would be the end of the attempt (it
    /// has an error exit, and the callee is no leaf: `coerce`). The
    /// residual arm is the pure helper there (`op::cmp_values_pure`,
    /// `Self::wants_pure_helper`): it answers every pair of numbers and
    /// deopts on an argument that is none, which stamps the site, so a
    /// site that keeps comparing with `nil` gets the call — and its frame —
    /// from the recompile on.
    ///
    /// Returns `false` (leaving *state* and *ir* untouched) when the site
    /// does not qualify, so the caller emits the ordinary call.
    ///
    pub(super) fn cmp3_dispatch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        f: &crate::globals::InlineGenBinary,
        callid: CallSiteId,
        func_id: FuncId,
        recv_class: CachedClass,
    ) -> bool {
        self.guarded_numeric_dispatch(state, ir, f, callid, func_id, recv_class, None)
    }

    /// Share the guarded split with numeric arms of a receiver PIC. A
    /// profiled RHS may change without a receiver miss. Route failed
    /// checks (including overflow) to the resolved builtin in that arm.
    /// Only the unprofiled <=> case has extra comparison-specific paths.
    pub(super) fn guarded_numeric_dispatch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        f: &crate::globals::InlineGenBinary,
        callid: CallSiteId,
        func_id: FuncId,
        recv_class: CachedClass,
        hint: Option<CachedClass>,
    ) -> bool {
        let cmp3 = hint.is_none();
        let callsite = &self.store[callid];
        if (cmp3 && callsite.name != Some(IdentId::_CMP))
            || !callsite.is_simple()
            || callsite.pos_num != 1
            || callsite.block_fid.is_some()
            // The arm's exits are redirected to the residual arm, and one
            // redirection is all `AsmIr` holds.
            || ir.deopts_redirected()
        {
            return false;
        }
        if recv_class != CachedClass::INTEGER && recv_class != CachedClass::FLOAT {
            return false;
        }
        let CallSiteInfo {
            recv, args, dst, ..
        } = *callsite;
        let is_func_call = callsite.is_func_call();

        let state_save = state.clone();
        let ir_save = ir.save();
        let (entry, merge) = self.declare_merge(state, ir, &[recv, args], dst);
        let slow = self.label();

        // ---- the speculated arm. Everything it would side-exit on is a
        // case the residual arm answers from the same operands (the entry
        // state has them at their stack homes, and the generator emits
        // nothing observable before its checks).
        //
        // A Float receiver's arm takes a fixnum argument as well as a
        // Float one (`AsmInst::NumericToFpr`): one compare in float
        // registers answers both. A fixnum receiver's arm is the integer
        // compare, with a second arm behind it for a Float argument. So
        // `x <=> y` over a mix of the two classes stays inline whichever
        // it meets (#2812); a fixnum the conversion would round goes to
        // the residual arm with everything else.
        let mut fast = entry.clone();
        let float_info = |lhs_class, rhs_class| FBinOpInfo {
            lhs: recv,
            rhs: args,
            lhs_class,
            rhs_class,
        };
        // A constant operand that is neither a fixnum nor a Float has no
        // register form to compare (`numeric_cmp3_gen`).
        let numeric_ok = !entry.is_C_non_f64(recv) && !entry.is_C_non_f64(args);
        let float_arm = (cmp3
            && recv_class == CachedClass::INTEGER
            && numeric_ok
            && entry.float_cmp_literals_exact(float_info(FOpClass::Integer, FOpClass::Float)))
        .then(|| self.label());
        ir.redirect_deopts(float_arm.unwrap_or(slow));
        let outcome = if cmp3 && recv_class == CachedClass::FLOAT && numeric_ok {
            fast.gen_cmp3_float(ir, dst, float_info(FOpClass::Float, FOpClass::Numeric));
            BinaryInlineOutcome::Done
        } else {
            self.inline_asm_binary(
                &mut fast,
                ir,
                f,
                callid,
                recv_class,
                Some(hint.unwrap_or(recv_class)),
            )
        };
        ir.end_deopt_redirect();
        if !matches!(outcome, BinaryInlineOutcome::Done) {
            ir.restore(ir_save);
            *state = state_save;
            return false;
        }
        self.end_arm(fast, ir, &merge, true);

        if let Some(float_arm) = float_arm {
            ir.push(AsmInst::Label(float_arm));
            let mut farm = entry.clone();
            ir.redirect_deopts(slow);
            farm.gen_cmp3_float(ir, dst, float_info(FOpClass::Integer, FOpClass::Float));
            ir.end_deopt_redirect();
            self.end_arm(farm, ir, &merge, true);
        }

        // ---- residual arm: every other argument.
        ir.push(AsmInst::Label(slow));
        let mut rest = entry.clone();
        if cmp3 && self.wants_pure_helper(&rest) {
            ir.generic_binop(
                &rest,
                recv,
                args,
                crate::executor::op::cmp_values_pure,
                is_func_call,
            );
            self.pure_helper_exit(&rest, ir);
            rest.def_rax2acc(ir, dst);
        } else {
            self.builtin_call(&mut rest, ir, callid, func_id, recv_class);
        }
        self.end_arm(rest, ir, &merge, false);

        self.bind_merge(state, ir, merge);
        true
    }

    ///
    /// `lhs <=> rhs` for the inline generator of `String#<=>`, whose
    /// receiver is exactly a `String`: a call of `op::string_cmp_values`,
    /// which compares a String argument without the callee frame an
    /// ordinary call builds and calls the method for any other argument.
    ///
    /// A generator runs behind its call site's class-version and receiver
    /// guards, so none is emitted here; what the helper may have run is
    /// accounted for as after any call.
    ///
    pub(crate) fn string_cmp3(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        is_func_call: bool,
    ) {
        state.write_back_slots(ir, &[lhs, rhs]);
        // The helper is a C call: no local may be left in a caller-saved
        // register across it (#2610).
        state.flush_gp(ir);
        let error = ir.new_error(state);
        ir.generic_binop(
            state,
            lhs,
            rhs,
            crate::executor::op::string_cmp_values,
            is_func_call,
        );
        ir.handle_error(error);
        state.unset_class_version_guard();
        state.unset_const_version_guard();
        state.unset_side_effect_guard();
        state.def_rax2acc(ir, dst);
        self.check_bop_after_helper(state, ir);
    }

    ///
    /// Emit the class-independent C implementation of *binop*: no
    /// receiver-class guard, so the site never side-exits on receiver class
    /// variance (the rubykon `== nil` vs `== Symbol` pattern). The
    /// class-version guard is kept — it tracks the global class-version
    /// counter, not the receiver class, so it only fires on a real
    /// redefinition, never on class variance, which preserves the monotone
    /// recompile invariant. The result `Option<Value>` is left in rax.
    ///
    fn emit_generic_binary(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        binop: BinaryOp,
        dst: Option<SlotId>,
        lhs: SlotId,
        rhs: SlotId,
        // The fused comparison (case/when and rescue matching) dispatches
        // `===` with funcall semantics; a plain `BinCmp` (`a === b`) is a
        // public-only call.
        case_semantics: bool,
        // The call site's func-call flag: for `==`/`!=`/`<=>`/plain `===` a
        // private operator is callable only from `self OP x`.
        is_func_call: bool,
    ) {
        state.write_back_slots(ir, &[lhs, rhs]);
        self.guard_class_version(state, ir, true);
        // In a frameless body, `==` / `!=` through the helper that
        // declines instead of calling a user-defined `==`
        // (`JitContext::wants_pure_helper`), for the scope the body was
        // written in (`JitContext::pure_eq_scope`). A body with no such
        // helper takes the ordinary one below, whose error exit ends the
        // frameless attempt and gives the callee a frame.
        if let Some(kind @ (CmpKind::Eq | CmpKind::Ne)) = binop.cmp_kind()
            && self.wants_pure_helper(state)
            && let Some(scope) = self.pure_eq_scope()
            && self.opt_eq_assumable(kind)
        {
            let func = crate::executor::op::pure_eq_helper(scope, kind == CmpKind::Ne);
            ir.opt_eq_cmp(state, lhs, rhs, kind, func, is_func_call);
            self.pure_helper_exit(state, ir);
            state.def_rax2acc(ir, dst);
            return;
        }
        let error = ir.new_error(state);
        match binop.cmp_kind() {
            // `==`/`!=` get an inline immediate fast path with the generic
            // C-call as its fallback, under the same basic-op license the
            // guard-free inline generators take.
            Some(kind @ (CmpKind::Eq | CmpKind::Ne)) if self.opt_eq_assumable(kind) => {
                ir.opt_eq_cmp(state, lhs, rhs, kind, binop.generic_fn(), is_func_call)
            }
            // case/when `===` is funcall regardless (the helper forces it).
            Some(CmpKind::TEq) if case_semantics => {
                let func = if state.pc().op() == Some(Opcode::TEqDispatch) {
                    crate::executor::op::cmp_teq_dispatch_values
                } else {
                    crate::executor::op::cmp_teq_case_values
                };
                ir.generic_binop(state, lhs, rhs, func, true)
            }
            _ => ir.generic_binop(state, lhs, rhs, binop.generic_fn(), is_func_call),
        }
        ir.handle_error(error);
        // The C helper can run arbitrary Ruby (a user-defined `==`, `coerce`);
        // invalidate cached guards so subsequent instructions re-establish
        // them.
        state.unset_class_version_guard();
        state.unset_const_version_guard();
        state.unset_side_effect_guard();
        state.def_rax2acc(ir, dst);
        // That Ruby may also have redefined a basic operator this body
        // inlines after the site.
        self.check_bop_after_helper(state, ir);
    }
}

#[cfg(test)]
mod tests;

impl<'a> JitContext<'a> {
    ///
    /// What `AsmInst::KindOfConst` takes of *target* from compile time:
    /// the answers of the classes immediates have, each recorded for the
    /// class-version salvage (`Self::assume_ancestry`), and where a class
    /// target stands in the class displays. The code that uses them must
    /// run behind a class version guard.
    ///
    fn kind_of_operands(&self, target: ClassId) -> (ImmediateIsA, Option<u32>) {
        let imm = ImmediateIsA::new(ImmediateIsA::CLASSES.map(|class| {
            let answer = crate::ancestry::answer(self.store, class, target)
                .expect("the classes of immediates have class objects");
            self.assume_ancestry(class, target, answer);
            answer
        }));
        (imm, self.store.display_depth(target))
    }

    ///
    /// `dst = subject.is_a?(target)` for a subject of which no class is
    /// known: the test `Klass === v` compiles to, for `Kernel#is_a?` where
    /// neither a proven class nor a class set answers (a site that has seen
    /// several classes, `Self::native_target_call`; a multi-class dispatch
    /// arm). Any Value, in any representation.
    ///
    pub(crate) fn kind_of_any_class(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: SlotId,
        subject: SlotId,
        target: ClassId,
    ) {
        // The answers of the immediates are baked in.
        self.guard_class_version(state, ir, true);
        let (imm, depth) = self.kind_of_operands(target);
        self.class_test(state, ir, dst, subject, target, imm, depth, false);
    }

    ///
    /// `dst = subject.instance_of?(target)`, as [`Self::kind_of_any_class`].
    /// `false`, with nothing emitted, when *target* is not a class the
    /// displays can tell (a module, a singleton class).
    ///
    pub(crate) fn instance_of_any_class(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: SlotId,
        subject: SlotId,
        target: ClassId,
    ) -> bool {
        let Some(depth) = self.store.display_depth(target) else {
            return false;
        };
        // What class an immediate has does not change.
        let imm = ImmediateIsA::new(ImmediateIsA::CLASSES.map(|class| class == target));
        self.class_test(state, ir, dst, subject, target, imm, Some(depth), true);
        true
    }

    /// The test of [`Self::kind_of_any_class`] and
    /// [`Self::instance_of_any_class`]: into the condition flags when only
    /// the following branch reads the answer, else a bool.
    #[allow(clippy::too_many_arguments)]
    fn class_test(
        &self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: SlotId,
        subject: SlotId,
        class: ClassId,
        imm: ImmediateIsA,
        depth: Option<u32>,
        exact: bool,
    ) {
        if let Some(slot) = self.wants_cond_flags(Some(dst)) {
            let flags = state.gen_kind_of_flags(ir, slot, subject, class, imm, depth, exact);
            self.set_cond_flags(slot, flags);
            return;
        }
        state.load(ir, subject, GP::Rdi);
        ir.push(AsmInst::KindOfConst {
            reg: GP::Rdi,
            class,
            imm,
            depth,
            exact,
            flags: false,
        });
        state.def_rax2acc(ir, dst);
    }
}
