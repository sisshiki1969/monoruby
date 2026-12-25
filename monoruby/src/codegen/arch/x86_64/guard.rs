use super::*;
use crate::codegen::jitgen::lir::ImmediateIsA;

impl Codegen {
    /// Compare the global class version against this unit's snapshot.
    ///
    /// The snapshot side is an *inline imm32*, not the unit's snapshot
    /// word: `cmpl [rip + global], imm32`. The immediate is emitted as
    /// the sentinel `VERSION_IMM_SENTINEL` (`0x8000_0000` — outside the
    /// imm8 range, so monoasm is pinned to the 4-byte `81 /7 id`
    /// encoding) and `jit_compile` overwrites every site with the
    /// unit's real version right after `finalize`, before the code is
    /// published; a successful salvage re-stamps them the same way (see
    /// `Codegen::set_class_version`). This removes the per-unit data
    /// load — one scattered cache line per compilation unit — from
    /// every guard on the hot path; only the shared, always-hot global
    /// word is read. The word (`cached_version`) still exists as the
    /// salvage records' key and for the aarch64 twin, which reads it.
    ///
    /// Every emitted compare registers its patch site here — this is
    /// the single choke point, so a guard shape cannot forget to (the
    /// #1157 failure mode: an unpatchable snapshot immediate silently
    /// turns every salvage into a permanent per-call deopt).
    pub(in crate::codegen) fn check_version(&mut self, _cached_version: DestLabel, fail: &DestLabel) {
        let global_version = self.jit_class_version_label();
        let patch_site = self.jit.label();
        monoasm! { &mut self.jit,
            cmpl [rip + global_version], (crate::codegen::VERSION_IMM_SENTINEL);
        }
        self.jit.bind_label(patch_site.clone());
        self.unit_version_patch_sites.push(patch_site);
        monoasm! { &mut self.jit,
            jne  fail;
        }
    }

    pub(super) fn version_guard_fail(&mut self, deopt: &DestLabel) {
        monoasm! { &mut self.jit,
            movq rdi, (Value::symbol_from_str("__version_guard").id());
            jmp  deopt;
        }
    }
    ///
    /// Class version guard for JIT.
    ///
    /// Check the cached class version.
    /// If different, recompile immediately, and jump to `deopt`.
    ///
    /// Destroys no registers (the compare is `cmp m32, imm32`).
    ///
    pub(super) fn guard_class_version(
        &mut self,
        cached_version: DestLabel,
        position: Option<BytecodePtr>,
        with_recovery: bool,
        deopt: &DestLabel,
    ) {
        assert_eq!(0, self.jit.get_page());
        let fail = self.jit.label();
        self.check_version(cached_version.clone(), &fail);
        let with_recovery = if with_recovery {
            let label = self.jit.label();
            self.jit.bind_label(label.clone());
            Some((label, cached_version))
        } else {
            None
        };

        self.jit.select_page(1);
        self.gen_recompile(
            position,
            fail,
            RecompileReason::ClassVersionGuardFailed,
            with_recovery,
        );
        self.version_guard_fail(deopt);
        self.jit.select_page(0);
    }

    pub(super) fn guard_class_version_specialized(
        &mut self,
        cached_version: DestLabel,
        idx: usize,
        deopt: &DestLabel,
    ) {
        assert_eq!(0, self.jit.get_page());
        let fail = self.jit.label();
        self.check_version(cached_version, &fail);

        self.jit.select_page(1);
        self.gen_recompile_specialized(idx, fail, RecompileReason::ClassVersionGuardFailed);
        self.version_guard_fail(deopt);
        self.jit.select_page(0);
    }

    ///
    /// Type guard.
    ///
    /// Generate type guard for *class_id*.
    /// If the type was not matched, go to *deopt*.
    ///
    /// ### in
    /// - R(*reg*): Value
    ///
    pub(super) fn guard_class(&mut self, reg: GP, class_id: CachedClass, fail: &DestLabel) {
        self.guard_class_inner(reg, class_id, fail, None)
    }

    ///
    /// Class guard used in JIT dispatch stub.
    ///
    /// if *reg* is Bignum, always dispatched to VM entry.
    ///
    pub(crate) fn guard_class2(&mut self, reg: GP, class_id: CachedClass, fail: &DestLabel) {
        let vm_entry = self.vm_entry();
        self.guard_class_inner(reg, class_id, fail, Some(&vm_entry))
    }

    ///
    /// [`Self::guard_class`], with an Integer guard that sends a Bignum to
    /// *bignum* (when given) instead of *fail*.
    ///
    fn guard_class_inner(
        &mut self,
        reg: GP,
        class_id: CachedClass,
        fail: &DestLabel,
        bignum: Option<&DestLabel>,
    ) {
        let fail = if reg != GP::Rdi {
            let label = self.jit.label();
            if self.jit.get_page() == 0 {
                self.jit.select_page(1);
                monoasm!( &mut self.jit,
                label:
                    movq rdi, R(reg as _);
                    jmp fail;
                );
                self.jit.select_page(0);
            } else {
                // Already on the cold page (an outline bridge): the stub sits
                // in place, jumped over. It must bind the *same* `label` the
                // guard below branches to.
                let exit = self.jit.label();
                monoasm!( &mut self.jit,
                    jmp exit;
                label:
                    movq rdi, R(reg as _);
                    jmp fail;
                exit:
                );
            }
            label
        } else {
            fail.clone()
        };
        match class_id.id() {
            INTEGER_CLASS => match bignum {
                None => {
                    monoasm!( &mut self.jit,
                        testq R(reg as _), 0b001;
                        jz fail;
                    );
                }
                Some(bignum) => {
                    let exit = self.jit.label();
                    monoasm!( &mut self.jit,
                        testq R(reg as _), 0b001;
                        jnz exit;
                    );
                    self.guard_rvalue(reg, INTEGER_CLASS, &fail);
                    monoasm!( &mut self.jit,
                        jmp bignum;
                    );
                    self.jit.bind_label(exit);
                }
            },
            FLOAT_CLASS => {
                let exit = self.jit.label();
                monoasm!( &mut self.jit,
                    testq R(reg as _), 0b001;
                    jnz fail;
                    testq R(reg as _), 0b010;
                    jnz exit;
                );
                self.guard_rvalue(reg, FLOAT_CLASS, &fail);
                self.jit.bind_label(exit);
            }
            NIL_CLASS => {
                monoasm!( &mut self.jit,
                    cmpq R(reg as _), (NIL_VALUE);
                    jnz fail;
                );
            }
            SYMBOL_CLASS => {
                monoasm!( &mut self.jit,
                    cmpb R(reg as _), (TAG_SYMBOL);
                    jnz fail;
                );
            }
            TRUE_CLASS => {
                monoasm!( &mut self.jit,
                    cmpq R(reg as _), (TRUE_VALUE);
                    jnz fail;
                );
            }
            FALSE_CLASS => {
                monoasm!( &mut self.jit,
                    cmpq R(reg as _), (FALSE_VALUE);
                    jnz fail;
                );
            }
            BOOL_CLASS => {
                // TRUE_VALUE (0x1c) and FALSE_VALUE (0x14) differ only in
                // bit 3, so OR'ing bit 3 in collapses both to TRUE_VALUE.
                // No other tagged value lands at 0x1c after the OR. Use
                // rax as scratch so the source register is preserved for
                // the downstream consumer.
                monoasm!( &mut self.jit,
                    movq rax, R(reg as _);
                    orq rax, 8;
                    cmpq rax, (TRUE_VALUE);
                    jnz fail;
                );
            }
            // The Bignum tag (`BIGNUM_CLASS`, a representation, not a
            // class): a heap object whose class is Integer. Every such
            // object is a Bignum, since a fixnum is never boxed.
            BIGNUM_CLASS => self.guard_rvalue(reg, INTEGER_CLASS, &fail),
            _ => self.guard_rvalue(reg, class_id.id(), &fail),
        }
        //if reg != GP::Rdi {
        //    monoasm!( &mut self.jit,
        //        xchgq R(reg as _), rdi;
        //    );
        //}
    }

    ///
    /// `R(reg).is_a?(class)` — see `AsmInst::KindOfConst`.
    ///
    /// Everything up to *exit* leaves the answer in ZF (set: it is one),
    /// and each path is laid out so that the flags it arrives with are the
    /// answer where it can: an immediate that no immediate class answers
    /// `true` for leaves on the `jnz` of its own tag test, a display too
    /// short on the `jb` of the length compare, the root of the chain on
    /// the `jb` of `cmp rcx, 1`. The others go through the two stubs.
    /// Without *flags* the answer is then made a bool in rax.
    ///
    pub(super) fn kind_of_const(
        &mut self,
        reg: GP,
        class: ClassId,
        imm: ImmediateIsA,
        depth: Option<u32>,
        exact: bool,
        flags: bool,
    ) {
        assert!(!matches!(reg, GP::Rax | GP::Rcx));
        assert!(!exact || depth.is_some());
        let heap = self.jit.label();
        let hit = self.jit.label();
        let miss = self.jit.label();
        let exit = self.jit.label();
        let class_id = class.u32();
        if imm.uniform_from(0) == Some(false) {
            monoasm!( &mut self.jit,
                testq R(reg as _), 0b111;
                jnz  exit;
            );
        } else {
            monoasm!( &mut self.jit,
                testq R(reg as _), 0b111;
                jz   heap;
            );
            // The tags in the order of `ImmediateIsA::CLASSES`, as far as
            // the answers still differ.
            for i in 0..ImmediateIsA::CLASSES.len() {
                if let Some(answer) = imm.uniform_from(i) {
                    let dest = if answer { &hit } else { &miss };
                    monoasm!( &mut self.jit, jmp dest; );
                    break;
                }
                let dest = if imm.get(i) { &hit } else { &miss };
                match i {
                    0 => monoasm!( &mut self.jit,
                        testq R(reg as _), 0b001;
                        jnz  dest;
                    ),
                    1 => monoasm!( &mut self.jit,
                        testq R(reg as _), 0b010;
                        jnz  dest;
                    ),
                    2 => monoasm!( &mut self.jit,
                        cmpb R(reg as _), (TAG_SYMBOL);
                        jeq  dest;
                    ),
                    3 => monoasm!( &mut self.jit,
                        cmpq R(reg as _), (NIL_VALUE);
                        jeq  dest;
                    ),
                    4 => monoasm!( &mut self.jit,
                        cmpq R(reg as _), (TRUE_VALUE);
                        jeq  dest;
                    ),
                    _ => unreachable!(),
                }
            }
            // r12 is `&Globals`: never zero.
            monoasm!( &mut self.jit,
            hit:
                cmpq r12, r12;
                jmp  exit;
            miss:
                testq r12, r12;
                jmp  exit;
            );
        }
        monoasm!( &mut self.jit,
        heap:
            movl rax, [R(reg as _) + (RVALUE_OFFSET_CLASS)];
        );
        match depth {
            Some(depth) => {
                let len = depth as i32 + 1;
                let at = (CLASS_DISPLAY_IDS + 4 * depth as usize) as i32;
                monoasm!( &mut self.jit,
                    movq rcx, [r12 + (GLOBALS_CLASS_DISPLAYS)];
                    movq rcx, [rcx + rax * 8];
                    cmpl [rcx], (len);
                );
                if exact {
                    monoasm!( &mut self.jit, jne exit; );
                } else {
                    monoasm!( &mut self.jit, jb  exit; );
                }
                monoasm!( &mut self.jit,
                    cmpl [rcx + (at)], (class_id);
                );
            }
            None => {
                let walk = self.jit.label();
                monoasm!( &mut self.jit,
                    cmpl rax, (class_id);
                    jeq  exit;
                    movq rcx, [r12 + (GLOBALS_CLASS_OBJECTS)];
                    movq rcx, [rcx + rax * 8];
                walk:
                    cmpq rcx, 1;
                    jb   exit;
                    movq rcx, [rcx + (MODULE_OFFSET_SUPERCLASS)];
                    cmpq rcx, 1;
                    jb   exit;
                    cmpl [rcx + (MODULE_OFFSET_CLASS_ID)], (class_id);
                    jne  walk;
                );
            }
        }
        monoasm!( &mut self.jit,
        exit:
        );
        if !flags {
            let done = self.jit.label();
            monoasm!( &mut self.jit,
                movq rax, (FALSE_VALUE);
                jne  done;
                movq rax, (TRUE_VALUE);
            done:
            );
        }
    }

    ///
    /// Route a class-guard miss through the `profile` recorder, then on to
    /// *deopt*.
    ///
    /// The dispatch stub's entry guard has always fed
    /// `jit class guard failed stats` (`class_guard_stub` jumps to
    /// `jit_class_guard_fail`), but an in-body guard just took its side exit,
    /// so the table only ever showed entry misses. That made it actively
    /// misleading: a site deopting millions of times on a receiver-class
    /// check read as "no class guard ever failed here". Now both are counted,
    /// against the class of the value that actually failed.
    ///
    /// The recorder is a C call sitting *before* the side exit's write-back,
    /// which still reads the register file, so every caller-saved register is
    /// preserved across it — `rax` included (`save_registers` deliberately
    /// skips it, and the write-back may hold a value there), and `rdi` above
    /// all, since the deopt reads it back as the reason value.
    ///
    /// Emitted on the cold page, and only under `profile`.
    ///
    #[cfg(feature = "profile")]
    pub(super) fn class_guard_fail_recorder(&mut self, deopt: &DestLabel) -> DestLabel {
        let entry = self.jit.label();
        let deopt = deopt.clone();
        let inline = self.jit.get_page() != 0;
        let skip = self.jit.label();
        if inline {
            monoasm!( &mut self.jit, jmp skip; );
        } else {
            self.jit.select_page(1);
        }
        monoasm!( &mut self.jit,
        entry:
            subq rsp, 16;
            movq [rsp], rax;
        );
        self.save_registers();
        // The guard jumps here straight out of the body, so the stack
        // parity is whatever the unit happened to run at — a Loop-JIT
        // frame with an odd spill-slot count sits 8 bytes off the parity a
        // method frame has, and a fixed `subq` would call the recorder
        // misaligned there (Rust code then faults on the first `movdqa`
        // spill — seen as a SIGSEGV inside a `HashMap::insert`). Align
        // explicitly instead of assuming, exactly as a signal handler
        // must: stash rsp below the red-zone hop, round down to 16, and
        // restore from the stash.
        monoasm!( &mut self.jit,
            movq rdx, rdi;      // the value that failed the guard
            movq rdi, rbx;      // &mut Executor
            movq rsi, r12;      // &mut Globals
            movq rax, rsp;
            subq rsp, 4112;
            andq rsp, (-16);
            movq [rsp], rax;
            movq rax, (guard_fail);
            call rax;
            movq rsp, [rsp];
        );
        self.restore_registers();
        monoasm!( &mut self.jit,
            movq rax, [rsp];
            addq rsp, 16;
            jmp deopt;
        );
        if inline {
            self.jit.bind_label(skip);
        } else {
            self.jit.select_page(0);
        }
        entry
    }

    ///
    /// [`Self::guard_class`] for a guard whose miss is a real side exit, as
    /// opposed to a dispatch arm's miss (`LInst::BrClassNe`). Identical code
    /// except that under `profile` the miss is recorded first — see
    /// [`Self::class_guard_fail_recorder`].
    ///
    pub(crate) fn guard_class_deopt(&mut self, reg: GP, class_id: CachedClass, deopt: &DestLabel) {
        #[cfg(feature = "profile")]
        {
            let recorder = self.class_guard_fail_recorder(deopt);
            self.guard_class(reg, class_id, &recorder);
        }
        #[cfg(not(feature = "profile"))]
        {
            self.guard_class(reg, class_id, deopt);
        }
    }

    pub(super) fn guard_array_ty(&mut self, r: GP, deopt: &DestLabel) {
        let label = self.set_rdi_for_deopt(r, deopt);
        monoasm! { &mut self.jit,
            testq R(r as _), 0b111;
            jnz  label;
            cmpb [R(r as _) + (RVALUE_OFFSET_TY)], (ObjTy::ARRAY.get());
            jne  label;
        }
    }

    pub(super) fn guard_capture(&mut self, deopt: &DestLabel) {
        let captured = self.jit.label();
        self.jit.branch_if_captured(&captured);
        assert_eq!(0, self.jit.get_page());
        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        captured:
            movq rdi, (Value::symbol_from_str("__capture_guard").id());
            jmp deopt;
        }
        self.jit.select_page(0);
    }

    fn set_rdi_for_deopt(&mut self, r: GP, deopt: &DestLabel) -> DestLabel {
        if r != GP::Rdi {
            assert_eq!(0, self.jit.get_page());
            self.jit.select_page(1);
            let label = self.jit.label();
            monoasm! { &mut self.jit,
            label:
                movq rdi, R(r as _);
                jmp deopt;
            }
            self.jit.select_page(0);
            label
        } else {
            deopt.clone()
        }
    }

    ///
    /// Float guard and unboxing.
    ///
    /// Unbox a Float Value and return f64.
    ///
    /// If the input Value was not Float, go to *deopt*.
    ///
    /// ### in
    ///
    /// - R(*reg*): Value
    ///
    /// ### out
    ///
    /// - xmm(*xmm*)
    ///
    /// ### destroy
    ///
    /// - rax, rdi
    ///
    pub(super) fn float_to_f64(&mut self, reg: GP, dst: u64, deopt: &DestLabel) {
        let l1 = self.jit.label();
        monoasm!( &mut self.jit,
            testq R(reg as _), 0b001;
            jnz l1;
        );
        self.float_val_to_f64(reg, dst, deopt);
        // The fixnum bailout goes to the cold page when we are emitting hot
        // code; when this conversion itself sits in cold (page-1) code — a
        // block whose receiver stayed polymorphic, e.g. behind a
        // nil-tolerant guard — it is emitted in line instead, jumped over
        // by the fall-through (same dual shape as `guard_class`'s
        // fail-wrapper).
        if self.jit.get_page() == 0 {
            self.jit.select_page(1);
            monoasm!( &mut self.jit,
            l1:
                movq rdi, R(reg as _);
                jmp deopt;
            );
            self.jit.select_page(0);
        } else {
            let skip = self.jit.label();
            monoasm!( &mut self.jit,
                jmp skip;
            l1:
                movq rdi, R(reg as _);
                jmp deopt;
            skip:
            );
        }
    }

    ///
    /// Unbox a Float or a fixnum Value as f64.
    ///
    /// As [`Self::float_to_f64`], but a fixnum is converted instead of
    /// leaving. Anything else goes to *deopt* — with *exact*, also a
    /// fixnum outside `[-2**53, 2**53)`, which the conversion would round.
    ///
    /// ### in
    ///
    /// - R(*reg*): Value
    ///
    /// ### out
    ///
    /// - xmm(*dst*)
    ///
    /// ### destroy
    ///
    /// - rax, rdi
    ///
    pub(super) fn numeric_to_f64(&mut self, reg: GP, dst: u64, deopt: &DestLabel, exact: bool) {
        let integer = self.jit.label();
        let exit = self.jit.label();
        monoasm!( &mut self.jit,
            testq R(reg as _), 0b001;
            jnz integer;
        );
        self.float_val_to_f64(reg, dst, deopt);
        monoasm!( &mut self.jit,
            jmp exit;
        integer:
        );
        if exact {
            // As `guard_fixnum_f64_exact`.
            monoasm!( &mut self.jit,
                movq rax, (1u64 << 54);
                addq rax, R(reg as _);
                shrq rax, 55;
                jnz  deopt;
            );
        }
        monoasm!( &mut self.jit,
            movq rax, R(reg as _);
            sarq rax, 1;
            // The zero idiom breaks the dependency on `dst`'s old value.
            vxorps xmm(dst), xmm(dst), xmm(dst);
            vcvtsi2sdq xmm(dst), xmm(dst), rax;
        exit:
        );
    }

    /*///
    /// Convert Value to f64.
    ///
    /// go to *deopt* if *reg* was neither Float nor Fixnum(i63).
    ///
    /// ### in
    ///
    /// - R(*reg*): Value
    ///
    /// ### out
    ///
    /// - xmm(*xmm*)
    ///
    /// ### destroy
    ///
    /// - rax, rdi, R(*reg*)
    ///
    pub(super) fn numeric_val_to_f64(&mut self, reg: GP, xmm: VirtFPReg, deopt: &DestLabel) {
        let integer = self.jit.label();
        let exit = self.jit.label();
        monoasm! { &mut self.jit,
            testq R(reg as _), 0b001;
            jnz integer;
        }
        self.float_val_to_f64(reg, xmm, deopt);
        monoasm! {&mut self.jit,
            jmp  exit;
        integer:
        };
        self.integer_val_to_f64(reg, xmm);
        self.jit.bind_label(exit);
    }*/

    ///
    /// Copy the value(f64) of Float to *xmm*.
    ///
    /// If the input Value was not Float, go to *side_exit*.
    ///
    /// ### in
    /// - R(*reg*): Value
    ///
    /// ### out
    /// - xmm(*xmm*)
    ///
    /// ### destroy
    /// - rax, rdi
    ///
    /// ### Safety
    /// - if *reg* is Fixnum, cause UB.
    ///
    fn float_val_to_f64(&mut self, reg: GP, dst: u64, side_exit: &DestLabel) {
        let heap = self.jit.label();
        let exit = self.jit.label();
        let r = reg as _;
        monoasm! { &mut self.jit,
            testq R(r), 0b010;
            jz    heap;
            vxorps xmm(dst), xmm(dst), xmm(dst);
        }
        if reg == GP::Rax {
            monoasm! { &mut self.jit,
                movq rdi, (FLOAT_ZERO);
                cmpq R(r), rdi;
                // in the case of 0.0
                je exit;
            }
        } else {
            monoasm! { &mut self.jit,
                movq rax, (FLOAT_ZERO);
                cmpq R(r), rax;
                // in the case of 0.0
                je exit;
                movq rax, R(r);
            }
        }
        monoasm! { &mut self.jit,
            movq rdi, R(r);
            sarq rax, 63;
            addq rax, 2;
            andq rdi, (-4);
            orq rdi, rax;
            rolq rdi, 61;
            vmovq xmm(dst), rdi;
        exit:
        }

        // Heap-Float load: on the cold page when emitting hot code, in line
        // (jumped over by the fall-through) when this conversion itself is
        // already in cold page-1 code — same dual shape as `float_to_f64`.
        if self.jit.get_page() == 0 {
            self.jit.select_page(1);
            self.jit.bind_label(heap);
            self.guard_rvalue(reg, FLOAT_CLASS, side_exit);
            monoasm! {&mut self.jit,
                vmovq xmm(dst), [R(r) + (RVALUE_OFFSET_KIND)];
                jmp  exit;
            }
            self.jit.select_page(0);
        } else {
            let skip = self.jit.label();
            monoasm! {&mut self.jit,
                jmp  skip;
            }
            self.jit.bind_label(heap);
            self.guard_rvalue(reg, FLOAT_CLASS, side_exit);
            monoasm! {&mut self.jit,
                vmovq xmm(dst), [R(r) + (RVALUE_OFFSET_KIND)];
            }
            self.jit.bind_label(skip);
        }
    }

    ///
    /// Class guard for RValue.
    ///
    /// If the class of *reg* was not matched *class_id*, go to *deopt*.
    ///
    /// ### in
    /// - R(*reg*): RValue
    ///
    pub(super) fn guard_rvalue(&mut self, reg: GP, class_id: ClassId, deopt: &DestLabel) {
        monoasm!( &mut self.jit,
            testq R(reg as _), 0b111;
            jnz deopt;
            cmpl [R(reg as _) + 4], (class_id.u32());
            jne deopt;
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn guard_class() {
        let mut r#gen = Codegen::new();
        let side_exit = r#gen.entry_panic.clone();

        for (class, value) in [
            (INTEGER_CLASS, Value::integer(-2558)),
            (INTEGER_CLASS, Value::integer(i32::MAX as i64)),
            (INTEGER_CLASS, Value::integer(i32::MIN as i64)),
            (FLOAT_CLASS, Value::float(1.44e-17)),
            (FLOAT_CLASS, Value::float(0.0)),
            (FLOAT_CLASS, Value::float(f64::MAX)),
            (FLOAT_CLASS, Value::float(f64::MIN)),
            (NIL_CLASS, Value::nil()),
            (SYMBOL_CLASS, Value::symbol_from_str("Ruby")),
            (TRUE_CLASS, Value::bool(true)),
            (FALSE_CLASS, Value::bool(false)),
        ] {
            let entry_point = r#gen.jit.get_current_address();
            r#gen.guard_class(GP::Rdi, CachedClass::from_class(class), &side_exit);
            monoasm!( &mut r#gen.jit,
                xorq rax, rax;
                ret;
            );
            r#gen.jit.finalize();

            let func: fn(Value) -> u64 = unsafe { std::mem::transmute(entry_point.as_ptr()) };
            assert_eq!(0, func(value));
        }
    }

    #[test]
    fn unbox_float() {
        let mut r#gen = Codegen::new();
        let side_exit = r#gen.entry_panic.clone();
        let entry_point = r#gen.jit.get_current_address();
        let x = 2;
        r#gen.float_to_f64(GP::Rdi, x, &side_exit);
        monoasm!( &mut r#gen.jit,
            vmovaps xmm0, xmm(x);
            ret;
        );
        r#gen.jit.finalize();

        for expected in [
            1.44e-17,
            16857.555,
            0.0,
            -52182.84922374,
            f64::MAX,
            f64::MIN,
            f64::NAN,
            1.0 / 0.0,
            -1.0 / 0.0,
        ] {
            let func: fn(Value) -> f64 = unsafe { std::mem::transmute(entry_point.as_ptr()) };
            let actual = func(Value::float(expected));
            if expected.is_nan() {
                assert!(actual.is_nan())
            } else {
                assert_eq!(expected, actual);
            }
        }
    }

    /*#[test]
    fn unbox_integer_float() {
        let mut gen = Codegen::new(false);
        let side_exit = gen.entry_panic();
        let entry_point = gen.jit.get_current_address();
        let x = VirtFPReg(0);
        gen.numeric_val_to_f64(GP::Rdi, x, &side_exit);
        monoasm!( &mut gen.jit,
            vmovaps xmm0, xmm(x.enc());
            ret;
        );
        gen.jit.finalize();

        for expected in [
            1.44e-17,
            16857.555,
            0.0,
            -52182.84922374,
            f64::MAX,
            f64::MIN,
            f64::NAN,
            f64::INFINITY,
            f64::NEG_INFINITY,
            1.0 / 0.0,
            -1.0 / 0.0,
        ] {
            let func: fn(Value) -> f64 = unsafe { std::mem::transmute(entry_point.as_ptr()) };
            let actual = func(Value::float(expected));
            if expected.is_nan() {
                assert!(actual.is_nan())
            } else {
                assert_eq!(expected, actual);
            }
        }

        for (expected, i) in [
            (5555555555.0, 5555555555),
            (100.0, 100),
            (0.0, 0),
            (-4444444444.0, -4444444444),
        ] {
            let func: fn(Value) -> f64 = unsafe { std::mem::transmute(entry_point.as_ptr()) };
            let actual = func(Value::integer(i));
            assert_eq!(expected, actual);
        }
    }*/
}
