use super::*;
use monoasm_macro::monoasm_arm64;

impl Codegen {
    ///
    /// Array element read by an Integer index (`AsmInst::ArrayIndex`); the
    /// aarch64 twin of the x86-64 `gen_array_index`, where the tagged-index
    /// arithmetic is explained.
    ///
    /// Cold blocks are laid out inline, not on monoasm's second page: it is
    /// mapped past the +-128 MB range of `b` / `b.cond`.
    ///
    /// ### in
    /// - base: the Array (x4 (Rdi), or a pool register, which is kept)
    /// - idx: the index as a tagged Fixnum (x3 (Rsi), or a pool register,
    ///   which is kept; not read for `U16`)
    ///
    /// ### out
    /// - dst: the element, nil when the index is out of range
    ///
    /// ### destroy
    /// - x0, x3, x4, x9, x10, x11
    ///
    pub(crate) fn gen_array_index(&mut self, kind: ArrayIndexKind, dst: GP, base: GP, idx: GP) {
        // The x86-64 lowering reads a pool register in place; here the
        // operands are moved into the fixed registers first.
        if base != GP::Rdi {
            let b = base.a64().0;
            monoasm_arm64! { &mut self.jit, mov x4, x(b); }
        }
        if !matches!(kind, ArrayIndexKind::U16(_)) && idx != GP::Rsi {
            let i = idx.a64().0;
            monoasm_arm64! { &mut self.jit, mov x3, x(i); }
        }
        let out_range = self.jit.label();
        let load = self.jit.label();
        let exit = self.jit.label();
        let d = dst.a64().0;
        // Inline and heap storage meet without a branch: the length and the
        // element base are both selected by `capa > ARRAY_INLINE_CAPA` (the
        // `csel` sources are fields of the RValue itself, so they are
        // always readable).
        monoasm_arm64! { &mut self.jit,
            ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
            ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            ldr x10, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            add x11, x4, #(RVALUE_OFFSET_INLINE as u32);
            cmp x0, #(ARRAY_INLINE_CAPA as u32);
            csel x0, x9, x0, gt;                     // length
            csel x9, x10, x11, gt;                   // element base
        }
        if let ArrayIndexKind::U16(idx) = kind {
            monoasm_arm64! { &mut self.jit,
                mov x3, (idx as u64);
                cmp x0, x3;
                b.le out_range;
                ldr x(d), [x9, x3, lsl #3];
                b exit;
            }
        } else {
            self.cmp_x3_twice_x0();
            monoasm_arm64! { &mut self.jit,
                b.hs out_range;
            load:
                add x10, x9, x3, lsl #2;
                ldur x(d), [x10, #-4];
                b exit;
            }
        }
        self.jit.bind_label(out_range);
        if kind == ArrayIndexKind::Fixnum {
            // An index proven non-negative (`NonNegFixnum`) has no second
            // chance.
            self.adds_x3_twice_x0();
            monoasm_arm64! { &mut self.jit, b.hs load; }
        }
        monoasm_arm64! { &mut self.jit,
            mov x(d), (NIL_VALUE);
        }
        self.jit.bind_label(exit);
    }

    ///
    /// Array element write by an Integer index (`AsmInst::ArrayIndexAssign`);
    /// the aarch64 twin of the x86-64 `gen_array_index_assign`.
    ///
    /// ### in
    /// - x4 (Rdi): the Array
    /// - x3 (Rsi): the index as a tagged Fixnum (not read for `U16`)
    /// - x2 (Rdx): the value
    ///
    /// ### destroy
    /// - caller-save registers except the FP pool
    ///
    pub(crate) fn gen_array_index_assign(
        &mut self,
        kind: ArrayIndexKind,
        using_fpr: UsingFpr,
        error: &DestLabel,
        wb: bool,
    ) {
        let generic = self.jit.label();
        let out_range = self.jit.label();
        let store = self.jit.label();
        let exit = self.jit.label();
        if let ArrayIndexKind::U16(idx) = kind {
            // Ahead of the first branch to `generic`, which takes the
            // index from x3.
            monoasm_arm64! { &mut self.jit,
                mov x3, (idx as u64);
            }
        }
        monoasm_arm64! { &mut self.jit,
            // A frozen receiver raises `FrozenError` from the generic path.
            ldrb w9, [x4, #(RVALUE_OFFSET_FLAG as u32)];
            tbnz x9, #(1), generic;
            ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
            // A shared view must not be written in place: its `ptr` is the
            // root's buffer, which its other views read. The generic path
            // copies it first (`owned_mut`). The tag is never an inline
            // length, so the test needs no storage check before it.
            mov x9, (ARRAY_SHARED_TAG as u64);
            cmp x0, x9;
            b.eq generic;
            // x4 stays the Array, for the barrier and the generic path.
            ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            ldr x10, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            add x11, x4, #(RVALUE_OFFSET_INLINE as u32);
            cmp x0, #(ARRAY_INLINE_CAPA as u32);
            csel x0, x9, x0, gt;                     // length
            csel x9, x10, x11, gt;                   // element base
        }
        match kind {
            ArrayIndexKind::U16(_) => {
                monoasm_arm64! { &mut self.jit,
                    cmp x0, x3;
                    b.le generic;
                    add x9, x9, x3, lsl #3;
                    str x2, [x9];
                }
            }
            ArrayIndexKind::NonNegFixnum | ArrayIndexKind::Fixnum => {
                let miss = if kind == ArrayIndexKind::Fixnum {
                    out_range.clone()
                } else {
                    generic.clone()
                };
                self.cmp_x3_twice_x0();
                monoasm_arm64! { &mut self.jit,
                    b.hs miss;
                store:
                    add x9, x9, x3, lsl #2;
                    stur x2, [x9, #-4];
                }
            }
        }
        // Write barrier: x4 (Rdi) = the array (parent), x2 (Rdx) = stored value.
        if wb {
            self.emit_write_barrier(GP::Rdi, GP::Rdx);
        }
        monoasm_arm64! { &mut self.jit, b exit; }
        if kind == ArrayIndexKind::Fixnum {
            self.jit.bind_label(out_range);
            self.adds_x3_twice_x0();
            monoasm_arm64! { &mut self.jit, b.hs store; }
            // Outside the Array on either side: hand the generic path the
            // index as written, which its IndexError message reports
            // (#2306). `sub x3, x3, x0, lsl #1`.
            self.jit.addsub_reg(0xcb00_0000, GReg(3), GReg(3), GReg(0), 1);
        }
        self.jit.bind_label(generic);
        if !matches!(kind, ArrayIndexKind::U16(_)) {
            // `set_array_integer_index` takes the index as an i64.
            monoasm_arm64! { &mut self.jit, asr x3, x3, #1; }
        }
        self.emit_fpr_save(using_fpr, false);
        // set_array_integer_index(base, index, vm, globals, src). Source regs at
        // entry: base=x4, index=x3, src=x2. Reorder into the C ABI args
        // (x0..x4) without clobbering a still-needed source.
        let f = set_array_integer_index as *const () as u64;
        monoasm_arm64! { &mut self.jit,
            mov x0, x4;            // base -> arg0
            mov x4, x2;            // src  -> arg4   (x2 free after this)
            mov x1, x3;            // index -> arg1
            mov x3, x20;           // globals -> arg3
            mov x2, x19;           // vm -> arg2
            mov x9, (f);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        }
        self.emit_fpr_restore(using_fpr, false);
        self.emit_handle_error(error);
        self.jit.bind_label(exit);
    }

    /// `cmp x3, x0, lsl #1`: the tagged index against twice the length.
    /// monoasm's `cmp` takes no shifted operand, hence the raw emitter.
    fn cmp_x3_twice_x0(&mut self) {
        self.jit.addsub_reg(0xeb00_0000, GReg(31), GReg(3), GReg(0), 1);
    }

    /// `adds x3, x3, x0, lsl #1`: carry set exactly for an index in
    /// `-len..0`, leaving the tagged `index + len` in x3.
    fn adds_x3_twice_x0(&mut self) {
        self.jit.addsub_reg(0xab00_0000, GReg(3), GReg(3), GReg(0), 1);
    }
}
