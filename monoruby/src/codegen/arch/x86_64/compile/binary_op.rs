use super::*;

///
/// Integer binary operation.
///
/// ### in
/// - rdi  lhs
/// - rsi  rhs
///
/// ### out
/// - rdi  dst
///
/// ### destroy
/// - caller save registers
/// - stack
///
impl Codegen {
    pub(super) fn integer_binop(
        &mut self,
        lhs: GP,
        rhs: GP,
        kind: BinOpK,
        deopt: &DestLabel,
        no_overflow: bool,
    ) {
        let lhs_r = lhs as u64;
        let rhs_r = rhs as u64;
        assert_eq!(0, self.jit.get_page());
        match kind {
            // The operands' ranges prove the result a fixnum
            // (`doc/jit_int_range.md`): no overflow check, and the add
            // with its retag is one `lea`.
            BinOpK::Add if no_overflow => {
                monoasm!( &mut self.jit,
                    lea R(lhs_r), [R(lhs_r) + R(rhs_r) - 1];
                );
            }
            BinOpK::Sub if no_overflow => {
                monoasm!( &mut self.jit,
                    subq R(lhs_r), R(rhs_r);
                    addq R(lhs_r), 1;
                );
            }
            BinOpK::Add => {
                let overflow = self.jit.label();
                monoasm!( &mut self.jit,
                    subq R(lhs_r), 1;
                    addq R(lhs_r), R(rhs_r);
                    jo overflow;
                );
                self.jit.select_page(1);
                monoasm!( &mut self.jit,
                overflow:
                    movq rdi, (Value::symbol_from_str("_arith_overflow").id());
                    jmp deopt;
                );
                self.jit.select_page(0);
            }
            BinOpK::Mul => {
                let overflow = self.jit.label();
                monoasm!( &mut self.jit,
                    sarq R(rhs_r), 1;
                    subq R(lhs_r), 1;
                    imul R(lhs_r), R(rhs_r);
                    jo overflow;
                    orq  R(lhs_r), 1;
                );
                self.jit.select_page(1);
                monoasm!( &mut self.jit,
                overflow:
                    movq rdi, (Value::symbol_from_str("_arith_overflow").id());
                    jmp deopt;
                );
                self.jit.select_page(0);
            }
            BinOpK::Sub => {
                let overflow = self.jit.label();
                monoasm!( &mut self.jit,
                    subq R(lhs_r), R(rhs_r);
                    jo overflow;
                    addq R(lhs_r), 1;
                );
                self.jit.select_page(1);
                monoasm!( &mut self.jit,
                overflow:
                    movq rdi, (Value::symbol_from_str("_arith_overflow").id());
                    jmp deopt;
                );
                self.jit.select_page(0);
            }
            BinOpK::Div => {
                let zero_div = self.jit.label();
                let exit = self.jit.label();
                let negative_divisor = self.jit.label();
                let dec = self.jit.label();
                let overflow = self.jit.label();
                monoasm!( &mut self.jit,
                    sarq R(rhs_r), 1;
                    testq R(rhs_r), R(rhs_r);
                    jeq  zero_div;
                    movq rax, R(lhs_r);
                    sarq rax, 1;
                    cqo;
                    idiv R(rhs_r);
                    // rdx: remainder
                    // rax: quotient
                    // rhs: divisor
                    testq R(rhs_r), R(rhs_r);
                    js negative_divisor;
                    testq rdx, rdx;
                    js dec;
                    jmp exit;
                negative_divisor:
                    testq rdx, rdx;
                    jle exit;
                dec:
                    subq rax, 1;
                exit:
                    // The only quotient outside the i63 range is
                    // `FIXNUM_MIN / -1 = 2**62`, which the tagging shift
                    // overflows (OF is set exactly when the sign flips):
                    // the interpreter promotes it to a Bignum.
                    salq rax, 1;
                    jo   overflow;
                    orq  rax, 1;
                );
                self.jit.select_page(1);
                monoasm!( &mut self.jit,
                zero_div:
                    movq rdi, (Value::symbol_from_str("_divide_by_zero").id());
                    jmp deopt;
                overflow:
                    movq rdi, (Value::symbol_from_str("_arith_overflow").id());
                    jmp deopt;
                );
                self.jit.select_page(0);
            }
            // Bitwise ops on tagged fixnums need no overflow check and never
            // clobber `rhs`; the result lands in `lhs` like Add/Sub. `&`/`|` keep
            // the LSB tag (`(2a+1)&(2b+1) = 2(a&b)+1`); `^` clears it, so re-tag
            // with `+1`.
            BinOpK::BitOr => {
                monoasm!( &mut self.jit, orq R(lhs_r), R(rhs_r); );
            }
            BinOpK::BitAnd => {
                monoasm!( &mut self.jit, andq R(lhs_r), R(rhs_r); );
            }
            BinOpK::BitXor => {
                monoasm!( &mut self.jit,
                    xorq R(lhs_r), R(rhs_r);
                    addq R(lhs_r), 1;
                );
            }
            BinOpK::Rem | BinOpK::Exp | BinOpK::Shl | BinOpK::Shr => unreachable!(),
        }
    }

    ///
    /// Immediate-form fixnum Add/Sub: the constant is folded into the
    /// instruction as the doubled untagged value `2k`, so no untag adjustment
    /// is needed (`(2a+1) ± 2k = 2(a±k)+1`) and `jo` still detects i63
    /// overflow.
    ///
    /// ### in/out
    /// - lhs: tagged Fixnum operand, receives the tagged result
    ///
    pub(super) fn integer_binop_imm(
        &mut self,
        lhs: GP,
        imm: i32,
        kind: BinOpK,
        deopt: &DestLabel,
        no_overflow: bool,
    ) {
        let lhs_r = lhs as u64;
        assert_eq!(0, self.jit.get_page());
        if kind == BinOpK::Div {
            // Floored division by `2^imm`: shift the tagged value
            // arithmetically, then retag (`(2a+1) >> s` has the quotient in
            // bits 63:1). Never overflows.
            debug_assert!((1..=62).contains(&imm));
            monoasm!( &mut self.jit,
                sarq R(lhs_r), (imm);
                orq R(lhs_r), 1;
            );
            return;
        }
        match kind {
            // The tagged-operand immediate (see `LInst::IntegerBinOpImm`):
            // the result is tagged, nothing can overflow.
            BinOpK::BitAnd => {
                monoasm!( &mut self.jit, andq R(lhs_r), (imm); );
                return;
            }
            BinOpK::BitOr => {
                monoasm!( &mut self.jit, orq R(lhs_r), (imm); );
                return;
            }
            BinOpK::BitXor => {
                monoasm!( &mut self.jit, xorq R(lhs_r), (imm); );
                return;
            }
            _ => {}
        }
        if no_overflow {
            // Proven a fixnum by the operand's range: no overflow check.
            match kind {
                BinOpK::Add => monoasm!( &mut self.jit, addq R(lhs_r), (imm); ),
                BinOpK::Sub => monoasm!( &mut self.jit, subq R(lhs_r), (imm); ),
                _ => unreachable!(),
            }
            return;
        }
        let overflow = self.jit.label();
        match kind {
            BinOpK::Add => {
                monoasm!( &mut self.jit,
                    addq R(lhs_r), (imm);
                    jo overflow;
                );
            }
            BinOpK::Sub => {
                monoasm!( &mut self.jit,
                    subq R(lhs_r), (imm);
                    jo overflow;
                );
            }
            _ => unreachable!(),
        }
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        overflow:
            movq rdi, (Value::symbol_from_str("_arith_overflow").id());
            jmp deopt;
        );
        self.jit.select_page(0);
    }

    ///
    /// Fixnum doubling: `reg = reg + reg` on the tagged value, adding
    /// *before* untagging so the sequence is safe when both operands share
    /// this register: `(2a+1)+(2a+1) = 4a+2`, then `-1` retags to `2(2a)+1`.
    /// The `jo` on `4a+2` is an exact i63 overflow check (`4a+1 == i64::MAX`
    /// has no integer solution).
    ///
    pub(super) fn integer_double(&mut self, reg: GP, deopt: &DestLabel) {
        let r = reg as u64;
        assert_eq!(0, self.jit.get_page());
        let overflow = self.jit.label();
        monoasm!( &mut self.jit,
            addq R(r), R(r);
            jo overflow;
            subq R(r), 1;
        );
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        overflow:
            movq rdi, (Value::symbol_from_str("_arith_overflow").id());
            jmp deopt;
        );
        self.jit.select_page(0);
    }

    ///
    /// gen code for Integer#% (rem) of two fixnums.
    ///
    /// ### in
    /// - rdi: lhs:Fixnum (tagged)
    /// - rsi: rhs:Fixnum (tagged)
    ///
    /// ### out
    /// - rax: result:Fixnum (tagged)
    ///
    /// On zero divisor, jumps to `deopt`.
    ///
    /// ### destroy
    /// - rax, rdx, rsi
    ///
    pub(crate) fn gen_int_rem(&mut self, deopt: &DestLabel) {
        let zero_div = self.jit.label();
        let exit = self.jit.label();
        let negative_divisor = self.jit.label();
        let dec = self.jit.label();
        monoasm!( &mut self.jit,
            sarq rsi, 1;
            testq rsi, rsi;
            jeq  zero_div;
            movq rax, rdi;
            sarq rax, 1;
            cqo;
            idiv rsi;
            // rdx: remainder, rax: quotient, rsi: divisor
            testq rsi, rsi;
            js negative_divisor;
            testq rdx, rdx;
            js dec;
            jmp exit;
        negative_divisor:
            testq rdx, rdx;
            jle exit;
        dec:
            addq rdx, rsi;
        exit:
            movq rax, rdx;
            salq rax, 1;
            orq  rax, 1;
        );
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        zero_div:
            movq rdi, (Value::symbol_from_str("_divide_by_zero").id());
            jmp deopt;
        );
        self.jit.select_page(0);
    }

    ///
    /// gen code for Integer#** (exp) of two fixnums.
    ///
    /// ### in
    /// - rdi: lhs:Fixnum (tagged)
    /// - rsi: rhs:Fixnum (tagged)
    ///
    /// ### out
    /// - rax: result:Value (or 0 on error)
    ///
    /// On error (raised by `pow_ii`), jumps to `error`.
    ///
    /// ### destroy
    /// - caller-save registers
    ///
    pub(crate) fn gen_int_pow(&mut self, using_fpr: UsingFpr, error: &DestLabel) {
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            sarq rdi, 1;
            sarq rsi, 1;
            movq rdx, rbx;
            movq rax, (pow_ii as *const ());
            call rax;
        );
        self.fpr_restore(using_fpr);
        monoasm!( &mut self.jit,
            testq rax, rax;
            jeq error;
        );
    }

    ///
    /// gen code for `Integer#**` with a Float rhs.
    ///
    /// Calls `pow_ff(lhs, rhs)` and returns a `Value` (Float or Complex)
    /// in `rax`. The result may be Complex when lhs is negative and rhs
    /// is non-integer, so we cannot store it as a raw f64.
    ///
    /// ### in
    /// - xmm(*lhs_fpr*): lhs as f64
    /// - xmm(*rhs_fpr*): rhs as f64
    ///
    /// ### out
    /// - rax: result Value
    ///
    /// ### destroy
    /// - caller-save registers
    ///
    pub(crate) fn gen_int_pow_if(
        &mut self,
        lhs_fpr: FPReg,
        rhs_fpr: FPReg,
        using_fpr: UsingFpr,
        base: usize,
    ) {
        self.fpr_save(using_fpr);
        self.load_fpr_into_xmm0(lhs_fpr, base);
        self.load_fpr_into_xmm1(rhs_fpr, base);
        monoasm!( &mut self.jit,
            movq rax, (pow_ff as *const ());
            call rax;
        );
        self.fpr_restore(using_fpr);
    }
}

impl Codegen {
    ///
    /// Float binary operation with registers.
    ///
    /// ### in
    /// - xmm(*l*): lhs
    /// - xmm(*r*): rhs
    ///
    /// ### out
    /// - xmm(*dst*): dst
    ///
    /// ### destroy
    /// - xmm0, xmm1
    ///
    /// Lower `dst <- lhs op rhs` where each operand may be a
    /// pool-allocated phys xmm or a stack-spilled `VirtFPReg`, with the
    /// three-operand AVX form `vop work, lhs_reg, rhs_reg/m64`:
    ///
    /// 1. `work` = phys `dst`, or scratch `xmm0` when `dst` is spilled.
    ///    The destination may alias either source: AVX reads both before
    ///    writing, so no copy is needed for any kind.
    /// 2. `lhs` must be a register (VEX.vvvv): its own phys, or a load
    ///    into scratch `xmm1` when spilled. For a commutative kind with
    ///    only `lhs` spilled, the operands swap instead and `lhs` is read
    ///    straight from its slot.
    /// 3. `rhs` is its phys register or its spill slot as a memory operand.
    /// 4. Store-back `work` to the spill slot when `dst` was spilled.
    ///
    pub(super) fn float_binop(
        &mut self,
        kind: BinOpK,
        dst: FPReg,
        binary_fpr: (FPReg, FPReg),
        base_stack_offset: usize,
    ) {
        let (l, r) = binary_fpr;
        let lhs_loc = PhysMap::new(base_stack_offset).resolve(l);
        let rhs_loc = PhysMap::new(base_stack_offset).resolve(r);
        let dst_loc = PhysMap::new(base_stack_offset).resolve(dst);

        // Step 1: pick `work` for `dst`.
        let (work, dst_spill_off) = match dst_loc {
            FPRegLoc::Xmm(p) => (p, None),
            FPRegLoc::Spill(off) => (0u64, Some(off)),
        };
        let commutative = matches!(kind, BinOpK::Add | BinOpK::Mul);

        // Step 2: the register source and the register-or-memory source.
        let (src1, src2) = match (lhs_loc, rhs_loc) {
            (FPRegLoc::Spill(_), FPRegLoc::Xmm(_)) if commutative => (rhs_loc, lhs_loc),
            _ => (lhs_loc, rhs_loc),
        };
        let src1 = match src1 {
            FPRegLoc::Xmm(p) => p,
            FPRegLoc::Spill(off) => {
                monoasm!( &mut self.jit,
                    vmovq xmm1, [rbp - (off)];
                );
                1
            }
        };

        // Step 3: run the op.
        macro_rules! op3 {
            ($($src2:tt)*) => {
                match kind {
                    BinOpK::Add => monoasm!( &mut self.jit, vaddsd xmm(work), xmm(src1), $($src2)*; ),
                    BinOpK::Sub => monoasm!( &mut self.jit, vsubsd xmm(work), xmm(src1), $($src2)*; ),
                    BinOpK::Mul => monoasm!( &mut self.jit, vmulsd xmm(work), xmm(src1), $($src2)*; ),
                    BinOpK::Div => {
                        // A zero (or NaN) divisor leaves the line: see
                        // `float_div_by_zero`. `xmm0` is free until the
                        // division writes `work`.
                        let div = self.jit.label();
                        let done = self.jit.label();
                        let zero = self.jit.label();
                        monoasm!( &mut self.jit,
                            vxorps xmm0, xmm0, xmm0;
                            vucomisd xmm0, $($src2)*;
                            je zero;
                        div:
                            vdivsd xmm(work), xmm(src1), $($src2)*;
                        done:
                        );
                        self.float_div_by_zero(work, Some(src1), zero, div, done);
                    }
                    _ => unreachable!(),
                }
            };
        }
        match src2 {
            FPRegLoc::Xmm(p) => op3!(xmm(p)),
            FPRegLoc::Spill(off) => op3!([rbp - (off)]),
        }

        // Step 4: store-back if `dst` was spilled.
        if let Some(off) = dst_spill_off {
            monoasm!( &mut self.jit,
                vmovq [rbp - (off)], xmm(work);
            );
        }
    }

    ///
    /// `dst <- lhs <op> rhs` with a constant `rhs`, read straight from the
    /// constant pool: `vaddsd dst, lhs, [rip + c]`. No FP register holds
    /// the constant and no load precedes the op.
    ///
    pub(super) fn float_binop_imm(
        &mut self,
        kind: BinOpK,
        dst: FPReg,
        lhs: FPReg,
        rhs: f64,
        base_stack_offset: usize,
    ) {
        let (work, dst_spill_off) = match PhysMap::new(base_stack_offset).resolve(dst) {
            FPRegLoc::Xmm(p) => (p, None),
            FPRegLoc::Spill(off) => (0u64, Some(off)),
        };
        let src1 = match PhysMap::new(base_stack_offset).resolve(lhs) {
            FPRegLoc::Xmm(p) => p,
            FPRegLoc::Spill(off) => {
                monoasm!( &mut self.jit,
                    vmovq xmm1, [rbp - (off)];
                );
                1
            }
        };
        let c = self.jit.const_f64(rhs);
        match kind {
            BinOpK::Add => monoasm!( &mut self.jit, vaddsd xmm(work), xmm(src1), [rip + c]; ),
            BinOpK::Sub => monoasm!( &mut self.jit, vsubsd xmm(work), xmm(src1), [rip + c]; ),
            BinOpK::Mul => monoasm!( &mut self.jit, vmulsd xmm(work), xmm(src1), [rip + c]; ),
            // `x / 0.0` written out: only the dividend is left to look at.
            BinOpK::Div if rhs == 0.0 => {
                let div = self.jit.label();
                let done = self.jit.label();
                let zero = self.jit.label();
                monoasm!( &mut self.jit,
                    vxorps xmm0, xmm0, xmm0;
                    vucomisd xmm0, xmm(src1);
                    je zero;
                div:
                    vdivsd xmm(work), xmm(src1), [rip + c];
                done:
                );
                self.float_div_by_zero(work, None, zero, div, done);
            }
            BinOpK::Div => monoasm!( &mut self.jit, vdivsd xmm(work), xmm(src1), [rip + c]; ),
            _ => unreachable!(),
        }
        if let Some(off) = dst_spill_off {
            monoasm!( &mut self.jit,
                vmovq [rbp - (off)], xmm(work);
            );
        }
    }

    ///
    /// The cold half of a Float division whose divisor compared equal to
    /// `0.0` or unordered with it (`zero`; `xmm0` holds `0.0`).
    ///
    /// CRuby's `double_div` does not hand a zero divisor to the hardware,
    /// and the one quotient that shows it is `0.0 / 0.0` (either sign of
    /// either): `nan("")`, the NaN with the sign bit clear, where `divsd`
    /// answers the default NaN, whose sign bit is set (`[x].pack("G")`
    /// tells them apart, #3288). So `work` gets that NaN when the dividend
    /// `lhs` is a zero too, and every other case — a NaN divisor, `x /
    /// 0.0` for another `x` — goes back to the division at `div`, whose
    /// answer is CRuby's. `lhs` is `None` when the comparison that came
    /// here was the dividend's, against a divisor known to be zero.
    ///
    fn float_div_by_zero(
        &mut self,
        work: u64,
        lhs: Option<u64>,
        zero: DestLabel,
        div: DestLabel,
        done: DestLabel,
    ) {
        let nan = self.jit.const_i64(0x7ff8_0000_0000_0000);
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        zero:
            // Unordered: a NaN operand, which the division propagates.
            jp   div;
        );
        if let Some(lhs) = lhs {
            monoasm!( &mut self.jit,
                vucomisd xmm0, xmm(lhs);
                jne  div;
                jp   div;
            );
        }
        monoasm!( &mut self.jit,
            vmovq xmm(work), [rip + nan];
            jmp  done;
        );
        self.jit.select_page(0);
    }
}

macro_rules! cmp_main {
    ($op:ident) => {
        paste! {
            // `icmp_$op` lives in `codegen.rs` (VM-tier shared); only the
            // flag-to-bool `set_$op` (JIT-only, used by `flag_to_bool`)
            // is generated here.
            pub(in crate::codegen) fn [<set_ $op>](&mut self) {
                monoasm! { &mut self.jit,
                    [<set $op>] rax;
                    shlq rax, 3;
                    orq rax, (FALSE_VALUE);
                };
            }
        }
    };
    ($op1:ident, $($op2:ident),+) => {
        cmp_main!($op1);
        cmp_main!($($op2),+);
    };
}

impl Codegen {
    pub(super) fn cmp_float(&mut self, binary_fpr: (FPReg, FPReg), base_stack_offset: usize) {
        let (l, r) = binary_fpr;
        let l_loc = PhysMap::new(base_stack_offset).resolve(l);
        let r_loc = PhysMap::new(base_stack_offset).resolve(r);
        // ucomisd's first operand must be an xmm register; the second
        // can be xmm or memory. Pick the cheapest combination.
        match (l_loc, r_loc) {
            (FPRegLoc::Xmm(lp), FPRegLoc::Xmm(rp)) => monoasm! { &mut self.jit,
                vucomisd xmm(lp), xmm(rp);
            },
            (FPRegLoc::Xmm(lp), FPRegLoc::Spill(r_off)) => monoasm! { &mut self.jit,
                vucomisd xmm(lp), [rbp - (r_off)];
            },
            (FPRegLoc::Spill(l_off), FPRegLoc::Xmm(rp)) => monoasm! { &mut self.jit,
                vmovq xmm0, [rbp - (l_off)];
                vucomisd xmm0, xmm(rp);
            },
            (FPRegLoc::Spill(l_off), FPRegLoc::Spill(r_off)) => monoasm! { &mut self.jit,
                vmovq xmm0, [rbp - (l_off)];
                vucomisd xmm0, [rbp - (r_off)];
            },
        }
    }

    /// `lhs <=> rhs` for a constant `rhs`: `vucomisd lhs, [rip + c]`.
    pub(super) fn cmp_float_imm(&mut self, lhs: FPReg, rhs: f64, base_stack_offset: usize) {
        let c = self.jit.const_f64(rhs);
        match PhysMap::new(base_stack_offset).resolve(lhs) {
            FPRegLoc::Xmm(lp) => monoasm! { &mut self.jit,
                vucomisd xmm(lp), [rip + c];
            },
            FPRegLoc::Spill(l_off) => monoasm! { &mut self.jit,
                vmovq xmm0, [rbp - (l_off)];
                vucomisd xmm0, [rip + c];
            },
        }
    }

    ///
    /// The answer of `<=>` from the flags of [`cmp_float`](Self::cmp_float),
    /// in rax: the Fixnum `1`, `0` or `-1`, or `nil` when the operands are
    /// unordered. `mov` and `cmov` leave the flags alone, so the four
    /// outcomes are read off the one compare.
    ///
    /// ### destroy
    /// - rdi
    ///
    pub(super) fn setcmp3_float(&mut self) {
        // ucomisd: above → CF=0, ZF=0; below → CF=1; equal → ZF=1;
        // unordered → ZF=PF=CF=1, which `cmovb` takes for "below" and the
        // last `cmovp` corrects.
        monoasm! { &mut self.jit,
            movq rax, 1;        // Fixnum 0
            movq rdi, 3;        // Fixnum 1
            cmovaq rax, rdi;
            movq rdi, (-1);     // Fixnum -1
            cmovbq rax, rdi;
            movq rdi, (NIL_VALUE);
            cmovpq rax, rdi;
        }
    }

    ///
    /// `rdi <=> rcx` for two fixnums: the Fixnum `-1`, `0` or `1` in rdi.
    /// Tagged fixnums order as their values do, so the operands are
    /// compared as they are.
    ///
    /// ### in
    /// - rdi: lhs (Fixnum)
    /// - rcx: rhs (Fixnum)
    ///
    /// ### destroy
    /// - rcx
    ///
    pub(crate) fn gen_fixnum_cmp3(&mut self) {
        monoasm! { &mut self.jit,
            cmpq rdi, rcx;
            movq rdi, 1;        // Fixnum 0
            movq rcx, 3;        // Fixnum 1
            cmovgtq rdi, rcx;
            movq rcx, (-1);     // Fixnum -1
            cmovltq rdi, rcx;
        }
    }

    pub(super) fn setflag_float(&mut self, kind: CmpKind) {
        // ucomisd sets ZF=1, PF=1, CF=1 for NaN (unordered).
        // - Gt (seta: CF=0 && ZF=0) and Ge (setae: CF=0) are correct (NaN → false).
        // - Eq (seteq: ZF=1) is wrong for NaN → need seteq AND setnp.
        // - Ne (setne: ZF=0) is wrong for NaN → need setne OR setp.
        // - Lt (setb: CF=1) is wrong for NaN → need setb AND setnp.
        // - Le (setbe: CF=1||ZF=1) is wrong for NaN → need setbe AND setnp.
        match kind {
            CmpKind::Eq | CmpKind::TEq => monoasm! { &mut self.jit,
                seteq rax;
                setnp rcx;
                andq rax, rcx;
            },
            CmpKind::Ne => monoasm! { &mut self.jit,
                // !(equal AND not_unordered) = not_equal OR unordered
                seteq rax;
                setnp rcx;
                andq rax, rcx;
                xorq rax, 1;
            },
            CmpKind::Ge => monoasm! { &mut self.jit, setae rax; },
            CmpKind::Gt => monoasm! { &mut self.jit, seta rax; },
            CmpKind::Le => monoasm! { &mut self.jit,
                setbe rax;
                setnp rcx;
                andq rax, rcx;
            },
            CmpKind::Lt => monoasm! { &mut self.jit,
                setb rax;
                setnp rcx;
                andq rax, rcx;
            },
        }
        monoasm! { &mut self.jit,
            shlq rax, 3;
            orq rax, (FALSE_VALUE);
        };
    }

    cmp_main!(eq, ne, lt, le, gt, ge);

    pub(super) fn integer_cmp(&mut self, kind: CmpKind, lhs: GP, rhs: GP) {
        monoasm! { &mut self.jit,
            xorq rax, rax;
        };
        self.cmp_integer(lhs, rhs);
        self.flag_to_bool(kind);
    }

    /// Fixnum comparison against a tagged immediate (`2k+1`); bool Value in rax.
    pub(super) fn integer_cmp_imm(&mut self, kind: CmpKind, lhs: GP, imm: i32) {
        let l = lhs as u64;
        monoasm! { &mut self.jit,
            xorq rax, rax;
            cmpq R(l), (imm);
        };
        self.flag_to_bool(kind);
    }

    fn flag_to_bool(&mut self, kind: CmpKind) {
        match kind {
            CmpKind::Eq => self.set_eq(),
            CmpKind::Ne => self.set_ne(),
            CmpKind::Ge => self.set_ge(),
            CmpKind::Gt => self.set_gt(),
            CmpKind::Le => self.set_le(),
            CmpKind::Lt => self.set_lt(),
            CmpKind::TEq => self.set_eq(),
        }
    }

    /// Float conditional branch with proper NaN (unordered) handling.
    ///
    /// ucomisd sets ZF=1, PF=1, CF=1 for NaN. We must check PF for Eq/Ne/Lt/Le
    /// because their default jcc instructions don't exclude unordered results.
    /// Gt (ja: CF=0&&ZF=0) and Ge (jae: CF=0) naturally exclude NaN.
    pub(super) fn condbr_float(&mut self, kind: CmpKind, branch_dest: DestLabel, brkind: BrKind) {
        match (kind, brkind) {
            // Gt and Ge are correct as-is (ja/jae exclude NaN)
            // NOTE: ucomisd sets CF/ZF/PF, so we must use unsigned conditions
            // (ja/jbe/jae/jb), NOT signed conditions (jg/jle/jge/jl).
            (CmpKind::Gt, _) => match brkind {
                BrKind::BrIf => monoasm! { &mut self.jit,
                    ja branch_dest;
                },
                BrKind::BrIfNot => monoasm! { &mut self.jit,
                    jbe branch_dest;
                },
            },
            (CmpKind::Ge, _) => match brkind {
                BrKind::BrIf => monoasm! { &mut self.jit,
                    jae branch_dest;
                },
                BrKind::BrIfNot => monoasm! { &mut self.jit,
                    jb branch_dest;
                },
            },

            // Eq BrIf: branch if equal AND not unordered
            (CmpKind::Eq | CmpKind::TEq, BrKind::BrIf) => {
                let skip = self.jit.label();
                monoasm! { &mut self.jit,
                    jp skip;
                    jeq branch_dest;
                skip:
                };
            }
            // Eq BrIfNot: branch if not-equal OR unordered
            (CmpKind::Eq | CmpKind::TEq, BrKind::BrIfNot) => {
                monoasm! { &mut self.jit,
                    jp branch_dest;
                    jne branch_dest;
                };
            }

            // Ne BrIf: branch if not-equal OR unordered
            (CmpKind::Ne, BrKind::BrIf) => {
                monoasm! { &mut self.jit,
                    jp branch_dest;
                    jne branch_dest;
                };
            }
            // Ne BrIfNot: branch if equal AND not unordered
            (CmpKind::Ne, BrKind::BrIfNot) => {
                let skip = self.jit.label();
                monoasm! { &mut self.jit,
                    jp skip;
                    jeq branch_dest;
                skip:
                };
            }

            // Lt BrIf: branch if below AND not unordered
            (CmpKind::Lt, BrKind::BrIf) => {
                let skip = self.jit.label();
                monoasm! { &mut self.jit,
                    jp skip;
                    jb branch_dest;
                skip:
                };
            }
            // Lt BrIfNot: branch if above-or-equal OR unordered
            (CmpKind::Lt, BrKind::BrIfNot) => {
                monoasm! { &mut self.jit,
                    jp branch_dest;
                    jae branch_dest;
                };
            }

            // Le BrIf: branch if below-or-equal AND not unordered
            (CmpKind::Le, BrKind::BrIf) => {
                let skip = self.jit.label();
                monoasm! { &mut self.jit,
                    jp skip;
                    jbe branch_dest;
                skip:
                };
            }
            // Le BrIfNot: branch if above OR unordered
            (CmpKind::Le, BrKind::BrIfNot) => {
                monoasm! { &mut self.jit,
                    jp branch_dest;
                    ja branch_dest;
                };
            }
        }
    }

    ///
    /// Compare two values with *mode*, and set flags.
    ///
    /// ### in
    ///
    /// ~~~text
    /// +-----+--------------------+
    /// |     |        mode        |
    /// |     +--------------------+
    /// |     |  RR     RI     IR  |
    /// +--------------------------+
    /// | rdi | lhs    lhs    ---  |
    /// +--------------------------|
    /// | rsi | rhs    ---    rhs  |
    /// +--------------------------+
    /// ~~~
    ///
    /// ### destroy
    ///
    /// - rdi
    ///
    pub(super) fn cmp_integer(&mut self, lhs: GP, rhs: GP) {
        monoasm!( &mut self.jit,
            cmpq R(lhs as u64), R(rhs as u64);
        );
    }
}

impl Codegen {
    fn shift_under(&mut self, under: DestLabel, after: DestLabel) {
        self.jit.select_page(1);
        let zero = self.jit.label();
        monoasm!( &mut self.jit,
        under:
            testq rdi, rdi;
            jns zero;
            xorq rdi, rdi;
            subq rdi, 1;
            jmp after;
        zero:
            xorq rdi, rdi;
            jmp after;
        );
        self.jit.select_page(0);
    }

    ///
    /// gen code for shift-right of integer.
    ///
    /// ### in
    /// - rdi: lhs:Value
    /// - rcx: rhs:Value
    ///
    /// ### out
    /// - rdi: result:Value
    ///
    /// ### destroy
    /// - rax
    /// - rcx
    ///
    pub(crate) fn gen_shr(&mut self, deopt: &DestLabel) {
        let shl = self.jit.label();
        let after = self.jit.label();
        let under = self.jit.label();
        monoasm!( &mut self.jit,
            sarq rcx, 1;
            js shl;
            cmpq rcx, 64;
            jge under;
            sarq rdi, rcx;
        after:
            orq rdi, 1;
        );
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        shl:
            negq rcx;
            lzcntq rax, rdi;
            // Shifting `2n` left by `k` sets the sign bit once `k >= lzcnt`
            // (the same bound as `gen_shl`); `jgt` let `k == lzcnt` wrap.
            cmpq rcx, rax;
            jge deopt;
            subq rdi, 1;
            salq rdi, rcx;
            jmp after;
        );
        self.jit.select_page(0);
        self.shift_under(under, after);
    }

    pub(crate) fn gen_shr_imm(&mut self, imm: u8) {
        if imm >= 64 {
            let exit = self.jit.label();
            let zero = self.jit.label();
            monoasm! { &mut self.jit,
                testq rdi, rdi;
                jns zero;
                movq rdi, (Value::i32(-1).id());
                jmp exit;
            zero:
                movq rdi, (Value::i32(0).id());
            exit:
            }
        } else {
            monoasm! { &mut self.jit,
                sarq rdi, (imm);
                orq rdi, 1;
            }
        }
    }

    ///
    /// Inlined `Integer#[lo..hi]` for a literal range: `(self >> shift) &
    /// mask` on the tagged word. Fixnum bit *k* sits at tagged bit *k + 1*,
    /// so an arithmetic shift by `shift` and a mask of `mask << 1` leave the
    /// field in tagged position; OR-ing the tag finishes it. `mask << 1`
    /// fits an i32 immediate (`bit_field_of` keeps the field at most 30
    /// bits wide).
    ///
    /// ### in
    /// - rdi: self:Value (fixnum)
    ///
    /// ### out
    /// - rdi: result:Value (fixnum)
    ///
    pub(crate) fn gen_bit_field_imm(&mut self, shift: u8, mask: u32) {
        let mask = (mask << 1) as i32;
        monoasm! { &mut self.jit,
            sarq rdi, (shift);
            andq rdi, (mask);
            orq  rdi, 1;
        }
    }

    ///
    /// Inlined `Integer#[nth]` (single-bit extraction) for a constant,
    /// non-negative `nth`. Operand `2n+1` in rdi, result `2*bit+1` in rdi.
    ///
    /// Bit `nth` of `n` sits at bit `nth + 1` of the tagged `2n+1`, so an
    /// arithmetic shift by `nth` lands it in bit 1 — exactly where the
    /// fixnum tagging wants it. `nth >= 63` is clamped to 63, which
    /// replicates the sign bit and gives the correct answer for the
    /// out-of-range bits of a 63-bit fixnum.
    ///
    pub(crate) fn gen_bit_index_imm(&mut self, nth: u8) {
        monoasm! { &mut self.jit,
            sarq rdi, (nth.min(63));
            andq rdi, 2;
            orq  rdi, 1;
        }
    }

    ///
    /// Inlined `Integer#[nth]` for a *variable* fixnum `nth`: the same
    /// tagged-form trick as [`Self::gen_bit_index_imm`], with the shift
    /// amount clamped at run time and a negative `nth` answering 0.
    ///
    /// ### in
    /// - rdi: self:Value (fixnum)
    /// - rcx: nth:Value (fixnum, guarded by the caller)
    ///
    /// ### out
    /// - rdi: result:Value (fixnum 0 or 1)
    ///
    /// ### destroy
    /// - rcx
    ///
    pub(crate) fn gen_bit_index_var(&mut self) {
        let neg = self.jit.label();
        let sh = self.jit.label();
        let fin = self.jit.label();
        monoasm! { &mut self.jit,
            sarq rcx, 1;        // raw nth
            js   neg;           // a negative bit position always reads 0
            cmpq rcx, 63;
            jle  sh;
            movq rcx, 63;       // past the fixnum: the sign bit replicates
        sh:
            sarq rdi, rcx;      // bit nth of n = bit nth+1 of 2n+1 -> bit 1
            andq rdi, 2;
            orq  rdi, 1;
            jmp  fin;
        neg:
            movq rdi, 1;        // Fixnum 0
        fin:
        }
    }

    ///
    /// Inlined `Integer#even?` / `#odd?`: bit 0 of `n` is bit 1 of the
    /// tagged `2n+1`, so mask it, (for `even?`) flip it, and widen the
    /// 0/2 into `FALSE_VALUE` (0x14) / `TRUE_VALUE` (0x1c), which differ
    /// exactly in bit 3. Branchless.
    ///
    /// ### in/out
    /// - rdi: self:Value (fixnum) -> result:Value (true/false)
    ///
    pub(crate) fn gen_fixnum_parity(&mut self, odd: bool) {
        monoasm! { &mut self.jit,
            andq rdi, 2;
        }
        if !odd {
            monoasm! { &mut self.jit,
                xorq rdi, 2;
            }
        }
        monoasm! { &mut self.jit,
            shlq rdi, 2;
            orq  rdi, (FALSE_VALUE);
        }
    }

    ///
    /// Inlined `Integer#zero?`: the tagged fixnum 0 is exactly 1.
    ///
    /// ### in/out
    /// - rdi: self:Value (fixnum) -> result:Value (true/false)
    ///
    pub(crate) fn gen_fixnum_zero_p(&mut self) {
        let fin = self.jit.label();
        monoasm! { &mut self.jit,
            cmpq rdi, 1;
            movq rdi, (FALSE_VALUE);
            jne  fin;
            movq rdi, (TRUE_VALUE);
        fin:
        }
    }

    ///
    /// gen code for shift-left of integer.
    ///
    /// ### in
    /// - rdi: lhs:Value
    /// - rcx: rhs:Value
    ///
    /// ### out
    /// - rdi: result:Value
    ///
    /// ### destroy
    /// - rax
    /// - rcx
    ///
    pub(crate) fn gen_shl(&mut self, deopt: &DestLabel) {
        let shr = self.jit.label();
        let after = self.jit.label();
        let under = self.jit.label();
        monoasm!( &mut self.jit,
            sarq rcx, 1;
            js shr;
            lzcntq rax, rdi;
            cmpq rax, rcx;
            jle deopt;
            subq rdi, 1;
            salq rdi, rcx;
        after:
            orq rdi, 1;
        );
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        shr:
            negq rcx;
            cmpq rcx, 64;
            jge under;
            sarq rdi, rcx;
            jmp after;
        );
        self.jit.select_page(0);
        self.shift_under(under, after);
    }

    ///
    /// gen code for shift-left of integer (lhs must be a Fixnum).
    ///
    /// ### in
    /// - rdi: lhs:Fixnum
    /// - rcx: rhs:Value
    ///
    /// ### out
    /// - rdi: result:Value
    ///
    /// ### destroy
    /// - rax
    /// - rcx
    ///
    pub(crate) fn gen_shl_lhs_imm(&mut self, lhs: i64, deopt: &DestLabel) {
        let shr = self.jit.label();
        let after = self.jit.label();
        let under = self.jit.label();
        let lhs = Value::check_fixnum(lhs).unwrap();
        let lzcnt = lhs.id().leading_zeros();
        monoasm!( &mut self.jit,
            sarq rcx, 1;
            js shr;
            cmpq rcx, (lzcnt);
            // The tagged lhs's top bit sits at `63 - lzcnt`, so shifting `2n`
            // left sets the sign bit once `k >= lzcnt` — deopt there. (Was
            // `jgt`, an off-by-one that let `lit << lzcnt` overflow silently;
            // e.g. `5 << 60` yielded a wrapped negative instead of a Bignum.)
            jge deopt;
            subq rdi, 1;
            salq rdi, rcx;
        after:
            orq rdi, 1;
        );
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
        shr:
            movq rdi, (lhs.id());
            negq rcx;
            cmpq rcx, 64;
            jge under;
            sarq rdi, rcx;
            jmp after;
        );
        self.jit.select_page(0);
        self.shift_under(under, after);
    }

    ///
    /// gen code for shift-left of integer (rhs is u8).
    ///
    /// ### in
    /// - rdi: lhs:Value
    ///
    /// ### out
    /// - rdi: result:Value
    ///
    /// ### destroy
    /// - rax
    /// - rcx
    ///
    pub(crate) fn gen_shl_rhs_imm(&mut self, rhs: u8, deopt: &DestLabel) {
        monoasm!( &mut self.jit,
            lzcntq rax, rdi;
            cmpq rax, (rhs);
            jle deopt;
            subq rdi, 1;
            shlq rdi, (rhs);
            orq rdi, 1;
        );
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn rem_and_constant_folding() {
        run_tests(&[
            "a = 3456; a % 64",
            "a = 3456; a % 32",
            "a = 3456; a % 16",
            "a = 3456; a % 8",
            "a = 3456; a % 4",
            "a = 3456; a % 2",
            "584+1+5-(3+91)*56",
            "if 584+(1+5)-(3+91)*56%(1+5) == 0 then 1 else 0 end",
            "if 584+(1+5)-(3+91)*56%(1+5) != 0 then 1 else 0 end",
            "if 584+(1+5)-(3+91)*56%(1+5) < 0 then 1 else 0 end",
            "if 584+(1+5)-(3+91)*56%(1+5) <= 0 then 1 else 0 end",
            "if 584+(1+5)-(3+91)*56%(1+5) > 0 then 1 else 0 end",
            "if 584+(1+5)-(3+91)*56%(1+5) >= 0 then 1 else 0 end",
            "if 58.4+(1.7+5)-(3+91.7)*56/(0.1+5) == 0 then 1 else 0 end",
            "if 58.4+(1.7+5)-(3+91.7)*56/(0.1+5) != 0 then 1 else 0 end",
            "if 58.4+(1.7+5)-(3+91.7)*56/(0.1+5) < 0 then 1 else 0 end",
            "if 58.4+(1.7+5)-(3+91.7)*56/(0.1+5) <= 0 then 1 else 0 end",
            "if 58.4+(1.7+5)-(3+91.7)*56/(0.1+5) > 0 then 1 else 0 end",
            "if 58.4+(1.7+5)-(3+91.7)*56/(0.1+5) >= 0 then 1 else 0 end",
        ]);
    }

    /// Loop JIT spill stress. The right-associated multiplication chain
    /// forces every left operand to remain live until the innermost
    /// `s * t` is evaluated and the result bubbles back out — so all
    /// 14 input variables (plus the running result) must occupy xmm
    /// slots simultaneously. With PHYS_FPR_POOL = 14, that overflow
    /// guarantees at least one `VirtFPReg(>=14)` allocation per
    /// iteration, exercising LoadSpill/StoreSpill and the spill-aware
    /// FprBinOp memory-operand lowering. The hot `for` loop hits the
    /// loop-JIT threshold at iteration 16 (test mode).
    #[test]
    fn loop_jit_spill_stress() {
        run_test(
            r##"
            r = 0.0
            for i in 0..50
              f = i * 1.1
              g = i * 0.9
              h = i * 1.3
              j = i * 0.7
              k = i * 1.5
              l = i * 0.5
              m = i * 1.7
              n = i * 0.3
              o = i * 1.9
              p = i * 0.1
              q = i * 2.1
              s = i * 0.2
              t = i * 2.3
              u = i * 0.4
              r += f * (g * (h * (j * (k * (l * (m * (n * (o * (p * (q * (s * (t * u))))))))))))
            end
            r
            "##,
        );
    }

    /// Method JIT spill stress. Same nested-multiplication shape as
    /// `loop_jit_spill_stress`, but wrapped in a method body so the
    /// spill region lives inside the method's frame (not the loop
    /// frame). 25× call repetition inside `run_test` exceeds the
    /// method-JIT threshold (5 in test mode).
    #[test]
    fn method_jit_spill_stress() {
        run_test(
            r##"
            def calc(i)
              f = i * 1.1
              g = i * 0.9
              h = i * 1.3
              j = i * 0.7
              k = i * 1.5
              l = i * 0.5
              m = i * 1.7
              n = i * 0.3
              o = i * 1.9
              p = i * 0.1
              q = i * 2.1
              s = i * 0.2
              t = i * 2.3
              u = i * 0.4
              f * (g * (h * (j * (k * (l * (m * (n * (o * (p * (q * (s * (t * u))))))))))))
            end
            calc(7)
            "##,
        );
    }
}
