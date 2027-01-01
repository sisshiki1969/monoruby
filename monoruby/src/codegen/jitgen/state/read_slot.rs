use super::*;

///
/// The **deopt program point** a guarded transfer record carries (doc §9): the
/// bytecode `pc` and the write-back placement snapshot needed to rebuild the
/// side-exit if the float/Integer guard fails.
///
/// This is the codegen-*independent* replacement for a frozen `AsmDeopt` (an
/// index into the codegen pass's `side_exit` table). The analysis half records
/// the point (pure values it already tracks); the emit/codegen half materializes
/// the actual side-exit from it via [`AsmIr::deopt_from_point`]. With this the
/// guarded transfer records ([`AsmIr::fpr_load`] / [`AsmIr::fpr_fixnum_load`])
/// embed no codegen-pass state — the prerequisite for replaying them from a
/// standalone lowering pass.
///
#[derive(Debug, Clone, PartialEq)]
pub(in crate::codegen::jitgen) struct DeoptPoint {
    pc: BytecodePtr,
    write_back: WriteBack,
    /// The frame's `side_effect_guard` at the point: whether a frameless
    /// callee may still hand its whole call back from here.
    side_effect_free: bool,
    /// The slots the state holds nothing for at the point (`wb_void`): what
    /// a frameless callee's materializing exit has to nil-fill, since its
    /// window never was (`AsmIr::exit_write_back`).
    void: Vec<SlotId>,
}

impl DeoptPoint {
    pub(super) fn new(
        pc: BytecodePtr,
        write_back: WriteBack,
        side_effect_free: bool,
        void: Vec<SlotId>,
    ) -> Self {
        Self {
            pc,
            write_back,
            side_effect_free,
            void,
        }
    }

    pub(in crate::codegen::jitgen) fn side_effect_free(&self) -> bool {
        self.side_effect_free
    }

    pub(in crate::codegen::jitgen) fn void(&self) -> &[SlotId] {
        &self.void
    }

    pub(in crate::codegen::jitgen) fn pc(&self) -> BytecodePtr {
        self.pc
    }

    pub(in crate::codegen::jitgen) fn write_back(&self) -> &WriteBack {
        &self.write_back
    }
}

///
/// A deopt-carrying unbox load produced by `load_fpr`: the
/// conversion to emit when materializing a slot's value into an FP register.
///
/// The `FromStack` / `FromAcc` variants need a guard (their `float_to_fpr`
/// deopts if the boxed value is not actually a `Float`); the emit half
/// materializes the side-exit from the record's [`DeoptPoint`] program point,
/// **not** a frozen `AsmDeopt` — the analysis half only decided the conversion
/// and recorded the point. The numeric-literal variants are guard-free.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(in crate::codegen::jitgen) enum FprLoad {
    /// already in an fpr (`Sf` / `F`) — nothing to emit
    None,
    /// `<load Rdi>; float_to_fpr(Rdi, x, deopt)`. When the slot has a live GP
    /// resident the value is flushed home (`reg2stack`, to keep the `Sf`
    /// invariant) and read into Rdi from the register (`reg_move`); otherwise it
    /// is read from the stack home (`stack2reg`).
    FromStack(FPReg, Option<GP>),
    /// As `FromStack`, but a fixnum is converted instead of leaving —
    /// with the flag, only one the conversion is exact for
    /// (`AsmInst::NumericToFpr`).
    FromStackNumeric(FPReg, Option<GP>, bool),
    /// `f64_to_fpr(f, x)` (guard-free)
    FromF64(f64, FPReg),
    /// `i64_to_stack_and_fpr(i, slot, x)` (guard-free)
    FromFixnum(i64, FPReg),
    /// Already in an fpr as the float of a fixnum or a Float
    /// (`Sf(_, FixnumOrFloat)`): `stack2reg(slot, Rdi)` and a guard that
    /// the boxed value is a Float. Nothing is converted.
    GuardFloat,
}

impl FprLoad {
    /// Whether [`Self::emit`] would materialize a deopt side exit. Mirrors
    /// the match below: the loads from the stack and `GuardFloat` are
    /// guarded; the rest are literal conversions with nothing to check.
    pub(in crate::codegen::jitgen) fn deopts(self) -> bool {
        matches!(
            self,
            FprLoad::FromStack(_, _) | FprLoad::FromStackNumeric(_, _, _) | FprLoad::GuardFloat
        )
    }

    /// `deopt` (the program point) is required by the guarded (`FromStack` /
    /// `FromAcc`) variants and ignored by the guard-free ones; the guard-free
    /// `load_fpr_from_C_state` path passes `None`. The side-exit is materialized
    /// here (codegen side) via [`AsmIr::deopt_from_point`], matching the old
    /// "create the deopt first" order so the `side_exit` table is identical.
    fn emit(self, ir: &mut AsmIr, slot: SlotId, deopt: Option<&DeoptPoint>) {
        match self {
            FprLoad::None => {}
            FprLoad::FromStack(x, gp) => {
                let deopt = ir.deopt_from_point(deopt.unwrap());
                match gp {
                    // The slot transitions `S -> Sf`, whose contract is that its
                    // stack home holds the canonical boxed value (a later
                    // fpr-pressure demote `Sf -> S` emits no spill — see
                    // `try_alloc_fpr_ctx` phase 1). A GP resident's value lives
                    // only in `reg`, so flush it home here before reading it into
                    // Rdi for the conversion; otherwise the home stays stale and
                    // the value is lost on demote.
                    Some(reg) => {
                        ir.reg2stack(reg, slot);
                        ir.reg_move(reg, GP::Rdi);
                    }
                    None => ir.stack2reg(slot, GP::Rdi),
                }
                ir.float_to_fpr(GP::Rdi, x, deopt);
            }
            FprLoad::FromStackNumeric(x, gp, exact) => {
                let deopt = ir.deopt_from_point(deopt.unwrap());
                match gp {
                    Some(reg) => {
                        ir.reg2stack(reg, slot);
                        ir.reg_move(reg, GP::Rdi);
                    }
                    None => ir.stack2reg(slot, GP::Rdi),
                }
                ir.push(AsmInst::NumericToFpr(GP::Rdi, x, deopt, exact));
            }
            FprLoad::FromF64(f, x) => ir.f64_to_fpr(f, x),
            FprLoad::FromFixnum(i, x) => ir.i64_to_stack_and_fpr(i, slot, x),
            FprLoad::GuardFloat => {
                let deopt = ir.deopt_from_point(deopt.unwrap());
                // The stack home of an `Sf` holds the boxed value.
                ir.stack2reg(slot, GP::Rdi);
                ir.push(AsmInst::GuardClass(GP::Rdi, CachedClass::FLOAT, deopt));
            }
        }
    }
}

///
/// A GP-register load produced by `load` (item ②, step 2): how to materialize a
/// slot's boxed `Value` into a general-purpose register. Like the other typed-IR
/// records, the *what* is decided by the analysis half (`load_state`) and
/// emitted by the codegen half via [`GpLoad::emit`].
///
#[derive(Debug, Clone, PartialEq)]
pub(in crate::codegen::jitgen) enum GpLoad {
    /// `F` slot: box the fpr to its stack home (leaving the boxed value in rax),
    /// then move rax into `dst`. `fpr2stack(fpr, slot); reg_move(rax, dst)`.
    FprBox(FPReg, SlotId, GP),
    /// Stage-B home-aliased `F` slot: the boxed twin still sits untouched
    /// in the owner's slot, so load it from there (one chain-resolved
    /// static-offset load into rax, exactly `LoadDynVarSpecialized`),
    /// write it to this slot's home — the same `F -> Sf` upgrade the
    /// `FprBox` arm performs — and move it into `dst`. No re-boxing, and
    /// no flonum-encodability branch.
    DynVarAlias(super::slot::DynVarAliasLoad, SlotId, GP),
    /// `lit2reg(value, dst)`
    Lit(Value, GP),
    /// `stack2reg(slot, dst)`
    Stack(SlotId, GP),
    /// The slot is a live GP resident (an integer binop result still in a
    /// register): move it from the resident register instead of reading its
    /// possibly-stale stack home. `reg_move(src, dst)`.
    FromGp(GP, GP),
}

impl GpLoad {
    /// Where this load reads the slot's value from.
    fn src(&self) -> GpSrc {
        match self {
            GpLoad::FprBox(..) | GpLoad::DynVarAlias(..) | GpLoad::Stack(..) => GpSrc::Home,
            GpLoad::Lit(v, _) => GpSrc::Lit(*v),
            GpLoad::FromGp(src, _) => GpSrc::Reg(*src),
        }
    }
}

impl GpLoad {
    fn emit(self, ir: &mut AsmIr) {
        match self {
            GpLoad::FprBox(fpr, slot, dst) => {
                ir.fpr2stack(fpr, slot);
                ir.reg_move(GP::Rax, dst);
            }
            GpLoad::DynVarAlias(alias, slot, dst) => {
                ir.push(AsmInst::LoadDynVarSpecialized {
                    offset: DynVarOffset::Hint {
                        ids: alias.ids,
                        extra: alias.extra,
                    },
                    reg: alias.reg,
                    dst: GP::Rax,
                });
                ir.reg2stack(GP::Rax, slot);
                ir.reg_move(GP::Rax, dst);
            }
            GpLoad::Lit(v, dst) => ir.lit2reg(v, dst),
            GpLoad::Stack(slot, dst) => ir.stack2reg(slot, dst),
            GpLoad::FromGp(src, dst) => ir.reg_move(src, dst),
        }
    }
}

///
/// A deopt-carrying *fixnum* unbox load produced by `load_fpr_fixnum` (item ②,
/// step 2). Mirrors [`FprLoad`] but the boxed value is known to be an `Integer`,
/// so the conversion is `fixnum2fpr` (no float reinterpret) preceded by an
/// explicit `Integer` class guard.
///
/// This is the case doc §9 once flagged as "needs the sequence model": its
/// `S`/`G` arms interleave a load (`stack2reg`), a `new_deopt`, a guard and the
/// conversion. The interleaving dissolves because `stack2reg`/`reg2stack` are
/// *pure emits* on `ir` that never touch the frame's placement state, so
/// `new_deopt` **commutes** with them — the deopt can be created up front (as in
/// `load_fpr`) and the load deferred into this record's emit half. The guard is
/// folded in as a bool (`guard_class_state`'s verdict); when set, the codegen
/// half pushes `GuardClass` with the wrapper-supplied deopt.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(in crate::codegen::jitgen) enum FprFixnumLoad {
    /// already in an fpr (`Sf` / `F`) — nothing to emit
    None,
    /// `<load Rdi>; [GuardClass(Rdi)]; fixnum2fpr(Rdi, x)`. When the slot has a
    /// live GP resident — the integer side of a mixed `Integer op Float` is
    /// typically still in a register from a prior integer op — the value is
    /// flushed home (`reg2stack`, to keep the `Sf` invariant) and read into Rdi
    /// from the register (`reg_move`); else it is read from its stack home
    /// (`stack2reg`).
    FromStack(FPReg, bool, Option<GP>),
    /// guard-free numeric literal (`LinkMode::C`) — reuses the [`FprLoad`] record
    Numeric(FprLoad),
}

impl FprFixnumLoad {
    /// Whether [`Self::emit`] would materialize a deopt side exit, given
    /// whether the wrapper holds a program point. Mirrors the match below:
    /// the `FromStack` arm materializes one whenever the point is `Some`
    /// (even with `guard` false), and `Numeric` emits with `None`.
    pub(in crate::codegen::jitgen) fn deopts(self, has_point: bool) -> bool {
        match self {
            FprFixnumLoad::None => false,
            FprFixnumLoad::FromStack(_, _, _) => has_point,
            FprFixnumLoad::Numeric(_) => false,
        }
    }

    /// `deopt` (the program point) is `Some` for the guarded `S` arm and
    /// `None` for the guard-free ones. The side-exit is materialized for the
    /// `S` arm whenever the point is `Some` — even if `guard` is false, so
    /// the `side_exit` table stays identical to the pre-split wrapper, which
    /// created the deopt unconditionally for those arms.
    fn emit(self, ir: &mut AsmIr, slot: SlotId, deopt: Option<&DeoptPoint>) {
        match self {
            FprFixnumLoad::None => {}
            FprFixnumLoad::FromStack(x, guard, gp) => {
                let deopt = deopt.map(|p| ir.deopt_from_point(p));
                match gp {
                    // See `FprLoad::FromStack`: the slot becomes `Sf`, so its
                    // stack home must hold the canonical boxed value. Flush the
                    // resident home before reading it into Rdi.
                    Some(reg) => {
                        ir.reg2stack(reg, slot);
                        ir.reg_move(reg, GP::Rdi);
                    }
                    None => ir.stack2reg(slot, GP::Rdi),
                }
                if guard {
                    ir.push(AsmInst::GuardClass(GP::Rdi, CachedClass::INTEGER, deopt.unwrap()));
                }
                ir.fixnum2fpr(GP::Rdi, x);
            }
            FprFixnumLoad::Numeric(load) => load.emit(ir, slot, None),
        }
    }
}

impl AsmIr {
    /// Emit a GP-register load record (a transfer/eviction primitive's
    /// analysis-half decision). A no-op in analysis mode — see
    /// [`AsmIr::codegen_mode`].
    pub(in crate::codegen::jitgen) fn gp_load(&mut self, g: GpLoad) {
        if self.codegen_mode() {
            g.emit(self);
        }
    }

    /// Emit a deopt-carrying unbox-to-float load record (`load_fpr`, always
    /// guarded). A no-op in analysis mode — skipping it also avoids the dead
    /// `side_exit` growth `deopt_from_point` would cause there. The *fact*
    /// that the record deopts is still recorded there: it is what
    /// `specialized_iseq` keys `forget_constants` on, so the two passes have
    /// to agree on it even when only one of them emits.
    pub(in crate::codegen::jitgen) fn fpr_load(
        &mut self,
        load: FprLoad,
        slot: SlotId,
        deopt: DeoptPoint,
    ) {
        if self.codegen_mode() {
            load.emit(self, slot, Some(&deopt));
        } else if load.deopts() {
            self.note_analysis_deopt();
        }
    }

    /// Emit a fixnum unbox-to-float load record (`load_fpr_fixnum`); `deopt` is
    /// present only for the guarded `S`/`G` arms. A no-op in analysis mode,
    /// bar the deopt fact — see [`Self::fpr_load`].
    pub(in crate::codegen::jitgen) fn fpr_fixnum_load(
        &mut self,
        load: FprFixnumLoad,
        slot: SlotId,
        deopt: Option<DeoptPoint>,
    ) {
        if self.codegen_mode() {
            load.emit(self, slot, deopt.as_ref());
        } else if load.deopts(deopt.is_some()) {
            self.note_analysis_deopt();
        }
    }
}

impl AbstractFrame {
    ///
    /// load *slot* into *dst*.
    ///
    /// ### destroy
    /// - rax, rcx
    ///
    /// ### panic
    /// - if *slot* is V or None.
    ///
    /// A load into rdi or rax is skipped when the register already holds
    /// *slot* from the same source with nothing emitted since that could
    /// change it — a call site's receiver guard followed by an inline
    /// generator that loads the receiver again, or a `ret` of a result just
    /// stored from rax (see [`AsmIr::reg_holds`]).
    ///
    pub(crate) fn load(&mut self, ir: &mut AsmIr, slot: SlotId, dst: GP) {
        let g = self.load_state(slot, dst);
        let src = g.src();
        if !ir.reg_holds(dst, slot, src) {
            ir.gp_load(g);
            ir.set_reg_holds(dst, slot, src);
        }
    }

    ///
    /// Note that rdi holds *slot* right here — after a `Label` all of whose
    /// incoming edges carry it in rdi — so a following [`Self::load`] of it
    /// into rdi is skipped. Only a slot held in its stack home or a resident
    /// register is noted.
    ///
    pub(in crate::codegen::jitgen) fn note_rdi_holds(&self, ir: &mut AsmIr, slot: SlotId) {
        if matches!(self.mode(slot), LinkMode::S(_) | LinkMode::Sf(_, _)) {
            let src = self.gp_regfile.reg_of(slot).map_or(GpSrc::Home, GpSrc::Reg);
            ir.set_reg_holds(GP::Rdi, slot, src);
        }
    }

    ///
    /// Analysis half of [`Self::load`] (item ②, step 2): the abstract-state
    /// transition (only the `F` arm changes state, to `Sf`) plus the GP load to
    /// emit. Pure state.
    ///
    fn load_state(&mut self, slot: SlotId, dst: GP) -> GpLoad {
        self.use_as_value(slot);
        match self.mode(slot) {
            LinkMode::F(fpr) => {
                // F -> Sf. A home-aliased read's boxed twin is still in the
                // owner's slot — load it from there instead of re-boxing
                // (take the alias first; the transition's `clear` drops it).
                if let Some(alias) = self.take_dynvar_alias(slot) {
                    self.set_Sf_float(slot, fpr);
                    GpLoad::DynVarAlias(alias, slot, dst)
                } else {
                    self.set_Sf_float(slot, fpr);
                    GpLoad::FprBox(fpr, slot, dst)
                }
            }
            LinkMode::C(v) => GpLoad::Lit(v, dst),
            LinkMode::Sf(_, _) | LinkMode::S(_) => {
                // A live GP resident holds the slot's (possibly dirty) value in a
                // register; move it from there rather than reading a stale home.
                if let Some(src) = self.gp_regfile.reg_of(slot) {
                    GpLoad::FromGp(src, dst)
                } else {
                    GpLoad::Stack(slot, dst)
                }
            }
            LinkMode::MaybeNone => GpLoad::Stack(slot, dst),
            LinkMode::V | LinkMode::None => {
                unreachable!("load() {:?} {:?}: {:?}", slot, self.mode(slot), self);
            }
        }
    }

    pub(in crate::codegen::jitgen) fn load_array_ty(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        slot: SlotId,
        dst: GP,
    ) {
        self.load(ir, slot, dst);
        if !self.is_array_ty(store, slot) {
            let deopt = ir.new_deopt(self);
            ir.guard_array_ty(dst, deopt);
        }
    }

    pub(crate) fn load_fixnum(&mut self, ir: &mut AsmIr, slot: SlotId, r: GP) {
        self.load(ir, slot, r);
        self.guard_fixnum(ir, slot, r);
    }
}

impl AbstractFrame {
    ///
    /// load *slot* as f64 into fpr register.
    ///
    /// ### destroy
    /// - rdi
    ///
    pub(crate) fn load_fpr_fixnum(&mut self, ir: &mut AsmIr, slot: SlotId) -> FPReg {
        // Only the `S`/`G` arms guard, so a deopt point is recorded only for
        // them — and *before* the state transition, so its write-back snapshot
        // is the pre-load placement (cf. `load_fpr`). `use_as_value` (below, in
        // the state half) only touches liveness, so this peek is stable; and the
        // later `stack2reg`/`reg2stack` are pure emits that don't perturb the
        // snapshot. The guard-free `Sf`/`F`/`C` arms record no deopt, exactly as
        // before. The side-exit itself is materialized in the emit half.
        let deopt = matches!(self.mode(slot), LinkMode::S(_)).then(|| self.deopt_point(ir));
        let (x, load) = self.load_fpr_fixnum_state(slot);
        ir.fpr_fixnum_load(load, slot, deopt);
        x
    }

    ///
    /// Analysis half of [`Self::load_fpr_fixnum`] (item ②, step 2): refine the
    /// slot to `Integer`, allocate the fpr and bind the slot, returning the
    /// register plus the conversion (and whether a runtime guard is needed) to
    /// emit. Pure state.
    ///
    fn load_fpr_fixnum_state(&mut self, slot: SlotId) -> (FPReg, FprFixnumLoad) {
        self.use_as_value(slot);
        match self.mode(slot) {
            LinkMode::Sf(x, _) | LinkMode::F(x) => (x, FprFixnumLoad::None),
            LinkMode::S(_) => {
                // S -> Sf. Refine the type first (its guard verdict) then take
                // the placement; `set_new_Sf` overwrites the refined `S` guarded
                // with `Sf(Fixnum)`, exactly as `guard_fixnum` + `set_new_Sf` did.
                // Capture any live GP resident *before* `set_new_Sf` clears it, so
                // the emit reads the value from the register instead of its
                // possibly-stale stack home (the conversion copies to Rdi first, so
                // the resident register survives intact).
                let gp = self.gp_regfile.reg_of(slot);
                let guard = self.guard_class_state(slot, CachedClass::INTEGER);
                let x = self.set_new_Sf(slot, SfGuarded::Fixnum);
                (x, FprFixnumLoad::FromStack(x, guard, gp))
            }
            LinkMode::C(v) => {
                let (x, load) = self.load_fpr_from_C_state(slot, v);
                (x, FprFixnumLoad::Numeric(load))
            }
            LinkMode::V | LinkMode::MaybeNone | LinkMode::None => {
                unreachable!("load_fpr_fixnum() {:?}", self.mode(slot));
            }
        }
    }

    ///
    /// load *reg* as f64 into fpr register.
    ///
    /// ### destroy
    /// - rdi, rax
    ///
    ///
    ///
    /// Capture the deopt **program point** at the current placement state (item
    /// ②, step 2 — deopt program-point-ification, doc §9): the bytecode `pc`
    /// plus the write-back snapshot `get_write_back()` — *which* values are
    /// unboxed/in-acc and must be restored to the stack if a guard fails. This is
    /// pure analysis state; the codegen half turns it into an `AsmDeopt`
    /// side-exit via [`AsmIr::deopt_from_point`]. Mirrors `AsmIr::new_deopt`'s
    /// snapshot, minus the `side_exit` push.
    ///
    /// The analysis pass emits no record, so there the point is a
    /// placeholder: only its presence is read (`FprFixnumLoad::deopts`).
    ///
    pub(in crate::codegen::jitgen) fn deopt_point(&self, ir: &AsmIr) -> DeoptPoint {
        if !ir.codegen_mode() {
            return DeoptPoint::new(self.pc(), WriteBack::empty(), true, vec![]);
        }
        DeoptPoint::new(
            self.pc(),
            self.get_write_back(),
            self.side_effect_guard(),
            self.wb_void(),
        )
    }

    #[allow(non_snake_case)]
    fn load_fpr_from_C_state(&mut self, slot: SlotId, v: Value) -> (FPReg, FprLoad) {
        // `LinkMode::C` may hold any Value; fpr loads only ever come from
        // numeric literals (fixnum / float / heap Float), so anything else
        // is a bug at the call site.
        match v.unpack() {
            RV::Float(f) => {
                // -> F
                let x = self.set_new_F(slot);
                (x, FprLoad::FromF64(f, x))
            }
            RV::Fixnum(i) => {
                // -> Sf
                let x = self.set_new_Sf(slot, SfGuarded::Fixnum);
                (x, FprLoad::FromFixnum(i, x))
            }
            _ => {
                unreachable!("load_fpr_from_C() {:?}", v);
            }
        }
    }
}

impl AbstractState {
    ///
    /// load *slot* as f64 into an fpr register. On the chain rather than
    /// the frame: consuming a value as a raw f64 is float-use evidence
    /// about the slot it was loaded from, which for a dynvar-loaded value
    /// is an *outer* frame's slot ([`Self::use_as_float`]).
    ///
    /// ### destroy
    /// - rdi, rax
    ///
    pub(crate) fn load_fpr(&mut self, ir: &mut AsmIr, slot: SlotId) -> FPReg {
        // The deopt point is recorded *before* the state transition, so its
        // write-back snapshot (`get_write_back`) is the pre-load placement. The
        // record carries the program point
        // (pc + write-back), not a frozen `AsmDeopt`; the emit half materializes
        // the side-exit from it.
        let deopt = self.deopt_point(ir);
        let (x, load) = self.load_fpr_state(slot);
        ir.fpr_load(load, slot, deopt);
        x
    }

    ///
    /// The two operands of an Integer-by-Float operation: `lhs` through
    /// [`Self::load_fpr_fixnum`], `rhs` through [`Self::load_fpr`].
    ///
    /// `lhs`'s register is pinned across the second load. Without the pin
    /// the allocator may hand it out again for `rhs` when the pool is
    /// short (see `load_binary_fpr`), and the consumer then reads `rhs`
    /// twice: `2 ** t` answered `t ** t`.
    ///
    pub(crate) fn load_fpr_fixnum_and_float(
        &mut self,
        ir: &mut AsmIr,
        lhs: SlotId,
        rhs: SlotId,
    ) -> (FPReg, FPReg) {
        let lhs_fpr = self.load_fpr_fixnum(ir, lhs);
        self.pin_fpr(lhs_fpr);
        let rhs_fpr = self.load_fpr(ir, rhs);
        self.unpin_fpr(lhs_fpr);
        (lhs_fpr, rhs_fpr)
    }

    ///
    /// load *slot*, a fixnum or a Float, as f64 into an fpr.
    /// The slot keeps its boxed value and gains a float shadow:
    /// `Sf(x, FixnumOrFloat)`.
    ///
    /// *exact* (a comparison): a fixnum outside `[-2**53, 2**53)` leaves
    /// like any other class. It covers the load emitted here; a slot that
    /// already has its shadow is checked by the caller
    /// (`guard_float_cmp_exact`).
    ///
    pub(crate) fn load_fpr_numeric(&mut self, ir: &mut AsmIr, slot: SlotId, exact: bool) -> FPReg {
        if self.is_fixnum(slot) {
            return self.load_fpr_fixnum(ir, slot);
        }
        match self.mode(slot) {
            LinkMode::S(g) if g != Guarded::Float => {
                let deopt = self.deopt_point(ir);
                self.use_as_value(slot);
                let gp = self.gp_regfile.reg_of(slot);
                let x = self.set_new_Sf(slot, SfGuarded::FixnumOrFloat);
                ir.fpr_load(FprLoad::FromStackNumeric(x, gp, exact), slot, deopt);
                x
            }
            LinkMode::Sf(x, SfGuarded::FixnumOrFloat) => {
                self.use_as_value(slot);
                x
            }
            _ => self.load_fpr(ir, slot),
        }
    }

    ///
    /// Stage-A use propagation: a raw-f64 consumption of *slot*. Besides
    /// the frame's own liveness, a value that arrived through `LoadDynVar`
    /// is float-use evidence *about the owner's slot*, so the mark lands
    /// on the owner frame on this chain right away (`outer` is resolved
    /// against the chain as it stands at the consumption, which is the
    /// chain the read was recorded under).
    ///
    /// [`Self::use_as_float`] for a consumer outside this module: a float
    /// argument handed to a specialized callee in a register is a raw-f64
    /// read of the slot it came from, exactly like any other.
    pub(in crate::codegen::jitgen) fn use_as_float_at(&mut self, slot: SlotId) {
        self.use_as_float(slot);
    }

    pub(super) fn use_as_float(&mut self, slot: SlotId) {
        if let Some((outer, src)) = self.dynvar_src(slot) {
            self.mark_outer_float_read(outer as usize, src);
        }
        self.use_as_float_liveness(slot);
    }

    ///
    /// Analysis half of [`Self::load_fpr`] (item ②, step 2): perform the
    /// abstract-state transition (allocate the fpr, bind the slot) and return
    /// the allocated register plus the conversion to emit. Pure state.
    ///
    fn load_fpr_state(&mut self, slot: SlotId) -> (FPReg, FprLoad) {
        self.use_as_float(slot);
        match self.mode(slot) {
            // The register holds the float of a fixnum or of a Float (a
            // merge of the two, or `load_fpr_numeric`), and this read is
            // of a Float: the caller computes what a Float receiver or
            // argument gives, which for a fixnum is another answer
            // (`7 + 1` is not `8.0`, #2784). So the class is checked
            // here, as the load of a boxed slot below checks it while
            // unboxing, and the slot is a Float from here on.
            LinkMode::Sf(x, SfGuarded::FixnumOrFloat) => {
                let guard = self.guard_class_state(slot, CachedClass::FLOAT);
                debug_assert!(guard);
                (x, FprLoad::GuardFloat)
            }
            LinkMode::Sf(x, _) | LinkMode::F(x) => (x, FprLoad::None),
            LinkMode::S(_) => {
                // -> Sf. Capture any live GP resident before `set_new_Sf` clears
                // it so the emit reads from the register rather than the stack
                // home (see `load_fpr_fixnum_state`).
                let gp = self.gp_regfile.reg_of(slot);
                let x = self.set_new_Sf(slot, SfGuarded::Float);
                if let Some(gp) = gp {
                    for local in self.share_unboxed_float(slot, gp, x) {
                        self.use_as_float(local);
                    }
                }
                (x, FprLoad::FromStack(x, gp))
            }
            LinkMode::C(v) => self.load_fpr_from_C_state(slot, v),
            LinkMode::V | LinkMode::MaybeNone | LinkMode::None => {
                unreachable!("load_fpr() {:?}", self.mode(slot));
            }
        }
    }

}

impl AbstractFrame {
    ///
    /// fetch *slot* and store in callee stack with `offset`.
    ///
    /// ### destroy
    /// - rax, rcx
    ///
    /// ### panic
    /// - if *slot* is V or None.
    ///
    pub(in crate::codegen::jitgen) fn fetch_for_callee(
        &mut self,
        ir: &mut AsmIr,
        slot: SlotId,
        ofs: i32,
    ) {
        self.load(ir, slot, GP::Rax);
        ir.reg2rsp_offset(GP::Rax, ofs);
    }

    ///
    /// [`Self::fetch_for_callee`] for a positional argument of a
    /// specialized call: an elided object (`doc/escape_analysis.md`) is
    /// handed over as a real `nil` in the callee's parameter slot — the
    /// callee's entry state holds the object, and the slot must hold a
    /// valid `Value` for the collector from the moment the frame is linked.
    ///
    pub(in crate::codegen::jitgen) fn fetch_arg_for_callee(
        &mut self,
        ir: &mut AsmIr,
        callsite: &CallSiteInfo,
        slot: SlotId,
        ofs: i32,
    ) {
        if let Some(v) = callsite.lead_at(slot) {
            ir.lit2reg(v, GP::Rax);
            ir.reg2rsp_offset(GP::Rax, ofs);
        } else if self.virtual_at(slot).is_some() {
            ir.u64torsp_offset(NIL_VALUE, ofs);
        } else {
            self.fetch_for_callee(ir, slot, ofs);
        }
    }

    ///
    /// How the positional argument in *slot* of *callsite* is linked: the
    /// mode of the slot, or the constant the site passes in its place.
    ///
    pub(in crate::codegen::jitgen) fn arg_mode(
        &self,
        callsite: &CallSiteInfo,
        slot: SlotId,
    ) -> LinkMode {
        match callsite.lead_at(slot) {
            Some(v) => LinkMode::C(v),
            None => self.mode(slot),
        }
    }

    pub(in crate::codegen::jitgen) fn fetch_rest_for_callee(
        &mut self,
        ir: &mut AsmIr,
        src: SlotId,
        len: usize,
        ofs: i32,
    ) {
        for i in src..src + len {
            self.use_as_value(i);
        }
        self.write_back_range(ir, src, len as u16);
        ir.create_array(src, len);
        ir.reg2rsp_offset(GP::Rax, ofs);
    }

    pub(in crate::codegen::jitgen) fn fetch_kwrest_for_callee(
        &mut self,
        ir: &mut AsmIr,
        rest_kw: Vec<(SlotId, IdentId)>,
        ofs: i32,
    ) {
        for (slot, _) in &rest_kw {
            self.use_as_value(*slot);
            self.write_back(ir, *slot, Keep::All);
        }
        if rest_kw.is_empty() {
            ir.lit2reg(Value::nil(), GP::Rax);
        } else {
            ir.kw_rest(rest_kw);
        }
        ir.reg2rsp_offset(GP::Rax, ofs);
    }
}
