use super::*;
use crate::codegen::jitgen::asmir::ArrayIndexKind;
use crate::codegen::jitgen::asmir::compile_shared::set_array_integer_index;

impl Codegen {
    ///
    /// Array element read by an Integer index (`AsmInst::ArrayIndex`).
    ///
    /// A Fixnum index stays tagged. With `t = 2 * i + 1` and the length
    /// `len`:
    ///
    /// - `t < 2 * len`, compared as unsigned, is `0 <= i < len`: a negative
    ///   `i` is a huge unsigned `t`.
    /// - the element is at `base + 4 * t - 4`, which is `base + 8 * i`.
    /// - on a miss, `t + 2 * len` carries exactly when `-len <= i < 0`, and
    ///   the sum is then the tagged `i + len`, ready for the same load.
    ///
    /// ### in
    /// - base: the Array (rdi, or a pool register, which is kept)
    /// - idx: the index as a tagged Fixnum (rsi, or a pool register, which
    ///   is kept; not read for `U16`)
    ///
    /// ### out
    /// - dst: the element, nil when the index is out of range
    ///
    /// ### destroy
    /// - rax, rdi, rsi
    ///
    pub(crate) fn gen_array_index(&mut self, kind: ArrayIndexKind, dst: GP, base: GP, idx: GP) {
        debug_assert!(base != GP::Rax && idx != GP::Rax && idx != GP::Rdi);
        let out_range = self.jit.label();
        let exit = self.jit.label();
        let d = dst as u64;
        let b = base as u64;
        let i = idx as u64;
        // Inline and heap storage meet without a branch: the length and the
        // element base are both selected by `capa > ARRAY_INLINE_CAPA` (the
        // `cmov` sources are fields of the RValue itself, so they are
        // always readable).
        monoasm! { &mut self.jit,
            movq rax, [R(b) + (RVALUE_OFFSET_ARY_CAPA)];
            cmpq rax, (ARRAY_INLINE_CAPA);
            cmovgtq rax, [R(b) + (RVALUE_OFFSET_HEAP_LEN)];
            // `lea` leaves the flags alone.
            lea  rdi, [R(b) + (RVALUE_OFFSET_INLINE)];
            cmovgtq rdi, [rdi + (RVALUE_OFFSET_HEAP_PTR as i32 - RVALUE_OFFSET_INLINE as i32)];
        }
        if let ArrayIndexKind::U16(idx) = kind {
            monoasm! { &mut self.jit,
                cmpq rax, (idx);
                jle  out_range;
                movq R(d), [rdi + (idx as i32 * 8)];
            }
        } else {
            monoasm! { &mut self.jit,
                addq rax, rax;
                cmpq R(i), rax;
                jae  out_range;
                movq R(d), [rdi + R(i) * 4 - 4];
            }
        }
        self.jit.bind_label(exit.clone());

        self.jit.select_page(1);
        self.jit.bind_label(out_range);
        if kind == ArrayIndexKind::Fixnum {
            // An index proven non-negative (`NonNegFixnum`) has no second
            // chance.
            let nil = self.jit.label();
            if idx != GP::Rsi {
                monoasm! { &mut self.jit, movq rsi, R(i); }
            }
            monoasm! { &mut self.jit,
                addq rsi, rax;
                jae  nil;
                movq R(d), [rdi + rsi * 4 - 4];
                jmp  exit;
            nil:
            }
        }
        monoasm! { &mut self.jit,
            movl R(d), (NIL_VALUE);
            jmp  exit;
        }
        self.jit.select_page(0);
    }

    ///
    /// Array element write by an Integer index (`AsmInst::ArrayIndexAssign`).
    ///
    /// The index is checked and the element addressed as in
    /// [`Codegen::gen_array_index`]. Everything the store cannot do in
    /// place goes to `set_array_integer_index`: a frozen receiver, a
    /// shared view, and an index outside the Array (which grows it, or
    /// raises IndexError).
    ///
    /// ### in
    /// - rdi: the Array
    /// - rsi: the index as a tagged Fixnum (not read for `U16`)
    /// - rdx: the value
    ///
    /// ### destroy
    /// - caller save registers except xmm's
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
            // index from rsi.
            monoasm! { &mut self.jit,
                movl rsi, (idx);
            }
        }
        monoasm! { &mut self.jit,
            // A frozen receiver raises `FrozenError` from the generic path.
            testb [rdi + (RVALUE_OFFSET_FLAG as i32)], (0b10);
            jnz  generic;
            movq rax, [rdi + (RVALUE_OFFSET_ARY_CAPA)];
            // A shared view must not be written in place: its `ptr` is the
            // root's buffer, which its other views read. The generic path
            // copies it first (`owned_mut`). The tag is never an inline
            // length, so the test needs no storage check before it.
            movq rcx, (ARRAY_SHARED_TAG);
            cmpq rax, rcx;
            jeq  generic;
            // rdi stays the Array, for the barrier and the generic path.
            cmpq rax, (ARRAY_INLINE_CAPA);
            cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
            lea  rcx, [rdi + (RVALUE_OFFSET_INLINE)];
            cmovgtq rcx, [rdi + (RVALUE_OFFSET_HEAP_PTR)];
        }
        match kind {
            ArrayIndexKind::U16(_) => {
                monoasm! { &mut self.jit,
                    cmpq rax, rsi;
                    jle  generic;
                    movq [rcx + rsi * 8], rdx;
                }
            }
            ArrayIndexKind::NonNegFixnum | ArrayIndexKind::Fixnum => {
                let miss = if kind == ArrayIndexKind::Fixnum {
                    &out_range
                } else {
                    &generic
                };
                monoasm! { &mut self.jit,
                    addq rax, rax;
                    cmpq rsi, rax;
                    jae  miss;
                store:
                    movq [rcx + rsi * 4 - 4], rdx;
                }
            }
        }
        // Write barrier: rdi = the array (parent), rdx = stored value.
        if wb {
            self.emit_write_barrier_rdi(GP::Rdx);
        }
        self.jit.bind_label(exit.clone());

        self.jit.select_page(1);
        if kind == ArrayIndexKind::Fixnum {
            monoasm! { &mut self.jit,
            out_range:
                addq rsi, rax;
                jb   store;
                // Outside the Array on either side: hand the generic path
                // the index as written, which its IndexError message
                // reports (#2306).
                subq rsi, rax;
            }
        }
        self.jit.bind_label(generic);
        if !matches!(kind, ArrayIndexKind::U16(_)) {
            // `set_array_integer_index` takes the index as an i64.
            monoasm! { &mut self.jit,
                sarq rsi, 1;
            }
        }
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq r8, rdx;
            movq rdx, rbx;
            movq rcx, r12;
            movq rax, (set_array_integer_index);
            call rax;
        };
        self.fpr_restore(using_fpr);
        self.handle_error(error);
        monoasm! { &mut self.jit,
            jmp  exit;
        };
        self.jit.select_page(0);
    }
}

#[cfg(test)]
mod test {
    use crate::tests::*;

    #[test]
    fn array_index() {
        run_tests(&[
            r##"
            a = [0,1,2,3,4,5]
            res = []
            -10.step(10,1) do |x| res << a[x] end
            res
        "##,
            r##"
            a = [0,1,2,3,4,5]
            [a[-100000],a[-7],a[-6],a[-5],a[-4],a[-3],a[-2],a[-1],a[0],a[1],a[2],a[3],a[4],a[5],a[6],a[7],a[8],a[9],a[100000]]
        "##,
        ]);
    }

    #[test]
    fn array_index_assign() {
        run_tests(&[
            r##"
            a = [nil, nil, nil, nil, nil]
            0.step(10,1) do |x| a[x] = x end
            a
        "##,
            r##"
            a = [nil, nil, nil, nil, nil]
            -5.step(-1,1) do |x| a[x] = x end
            a
        "##,
            r##"
            a = [0,1,2,3,4,5]
            a[-6] = 10
            a[-5] = 9
            a[-4] = 8
            a[-3] = 7
            a[-2] = 6
            a[-1] = 5
            r = a
            a[0] = 20
            a[1] = 21
            a[2] = 22
            a[3] = 23
            a[4] = 24
            a[5] = 25
            a[6] = 26
            [a,r]
        "##,
            "a = []; a[100] = 42; a",
            "a = []; a[100000] = 42; a",
        ]);
        run_test_error("a = [1,2]; a[-3] = 42");
        run_test_error("a = [1,2]; a[-100000] = 42");
    }
}
