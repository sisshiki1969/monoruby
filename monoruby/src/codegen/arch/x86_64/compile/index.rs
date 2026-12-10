use super::*;
use crate::codegen::jitgen::asmir::ArrayIndexKind;
use crate::codegen::jitgen::asmir::compile_shared::set_array_integer_index;

impl Codegen {
    ///
    /// Array index operation with non-negative i64 index.
    ///
    /// ### in
    /// - rdi: base Array
    /// - rsi: index non-negative i64
    ///
    /// ### out
    /// - dst: result Value (nil when out of range)
    ///
    /// ### destroy
    /// - rax, rdi
    ///
    pub(crate) fn array_index(&mut self, out_range: &DestLabel, dst: GP) {
        let d = dst as u64;
        let exit = self.jit.label();
        // Inline and heap storage meet without a branch: both the length and
        // the element base are selected by the `capa > ARRAY_INLINE_CAPA`
        // test (the `cmov` sources are fields of the RValue itself, so they
        // are always readable). A heap Array used to leave for the cold page
        // and come back, two taken branches per access.
        monoasm! { &mut self.jit,
            movq rax, [rdi + (RVALUE_OFFSET_ARY_CAPA)];
            cmpq rax, (ARRAY_INLINE_CAPA);
            cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
            // `lea` leaves the flags alone.
            lea  rdi, [rdi + (RVALUE_OFFSET_INLINE)];
            cmovgtq rdi, [rdi + (RVALUE_OFFSET_HEAP_PTR as i32 - RVALUE_OFFSET_INLINE as i32)];
            // rsi must be a positive integer.
            cmpq rax, rsi;
            // upper bound check
            jle  out_range;
            movq R(d), [rdi + rsi * 8];
        exit:
        }

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        out_range:
            movl R(d), (NIL_VALUE);
            jmp  exit;
        }
        self.jit.select_page(0);
    }

    ///
    /// Array index assign operation with non-negative i64 index.
    ///
    /// ### in
    /// - rdi: base: Array
    /// - rsi: index non-negative i64
    /// - rdx: result Value
    ///
    /// ### destroy
    /// - caller save registers except xmm's
    ///
    pub(crate) fn array_index_assign(
        &mut self,
        using_fpr: UsingFpr,
        generic: &DestLabel,
        error: &DestLabel,
        wb: bool,
    ) {
        let exit = self.jit.label();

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
            // Inline and heap storage meet without a branch (see
            // `array_index`); `rdi` stays the Array for the barrier.
            cmpq rax, (ARRAY_INLINE_CAPA);
            cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
            lea  rcx, [rdi + (RVALUE_OFFSET_INLINE)];
            cmovgtq rcx, [rdi + (RVALUE_OFFSET_HEAP_PTR)];
            // rsi must be a positive integer.
            cmpq rax, rsi;
            // upper bound check
            jle  generic;
            movq [rcx + rsi * 8], rdx;
        };
        // Write barrier: rdi = the array (parent), rdx = stored value.
        if wb {
            self.emit_write_barrier_rdi(GP::Rdx);
        }
        monoasm! { &mut self.jit,
        exit:
        };

        self.jit.select_page(1);
        self.jit.bind_label(generic.clone());
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq r8, rdx;
            movq rdx, rbx;
            movq rcx, r12;
            movq rax, (set_array_integer_index);
            call rax;
        };
        self.fpr_restore(using_fpr);
        self.handle_error(&error);
        monoasm! { &mut self.jit,
            jmp  exit;
        };
        self.jit.select_page(0);
    }

    ///
    /// §20 (B): emit an array integer-index **read** for `AsmInst::ArrayIndex`.
    /// The index-register setup + `array_index` call that used to live in the
    /// `ir.inline(|gen| …)` closure, now driven by the typed `ArrayIndexKind`.
    ///
    pub(crate) fn gen_array_index(&mut self, kind: ArrayIndexKind, dst: GP) {
        match kind {
            ArrayIndexKind::U16(idx) => {
                let out_range = self.jit.label();
                monoasm! { &mut self.jit,
                    movl rsi, (idx);
                }
                self.array_index(&out_range, dst);
            }
            ArrayIndexKind::NonNegFixnum => {
                let generic = self.jit.label();
                monoasm! { &mut self.jit,
                    sarq  rsi, 1;
                };
                self.array_index(&generic, dst);
            }
            ArrayIndexKind::Fixnum => {
                let generic = self.jit.label();
                let checked = self.jit.label();
                let negative = self.jit.label();
                monoasm! { &mut self.jit,
                    sarq  rsi, 1;
                    testq rsi, rsi;
                    js   negative;
                checked:
                };
                self.array_index(&generic, dst);

                self.jit.select_page(1);
                self.jit.bind_label(negative);
                self.get_array_length();
                monoasm! { &mut self.jit,
                    addq rsi, rax;
                    jns  checked;
                    jmp  generic;
                }
                self.jit.select_page(0);
            }
        }
    }

    ///
    /// §20 (B): emit an array integer-index **assign** for
    /// `AsmInst::ArrayIndexAssign`.
    ///
    pub(crate) fn gen_array_index_assign(
        &mut self,
        kind: ArrayIndexKind,
        using_fpr: UsingFpr,
        error: &DestLabel,
        wb: bool,
    ) {
        match kind {
            ArrayIndexKind::U16(idx) => {
                let generic = self.jit.label();
                monoasm! { &mut self.jit,
                    movl rsi, (idx);
                }
                self.array_index_assign(using_fpr, &generic, error, wb);
            }
            ArrayIndexKind::NonNegFixnum => {
                let generic = self.jit.label();
                monoasm! { &mut self.jit,
                    sarq  rsi, 1;
                };
                self.array_index_assign(using_fpr, &generic, error, wb);
            }
            ArrayIndexKind::Fixnum => {
                let generic = self.jit.label();
                let checked = self.jit.label();
                let negative = self.jit.label();
                monoasm! { &mut self.jit,
                    sarq  rsi, 1;
                    testq rsi, rsi;
                    js   negative;
                checked:
                };
                self.array_index_assign(using_fpr, &generic, error, wb);

                self.jit.select_page(1);
                self.jit.bind_label(negative);
                self.get_array_length();
                monoasm! { &mut self.jit,
                    addq rsi, rax;
                    jns  checked;
                    // Still negative: hand the generic path the index as
                    // written, which its IndexError message reports (#2306).
                    subq rsi, rax;
                    jmp  generic;
                }
                self.jit.select_page(0);
            }
        }
    }

    ///
    /// Get array length.
    ///
    /// ### in
    /// - rdi: Array.
    ///
    /// ### out
    /// - rdi: Array.
    /// - rax: length of the Array.
    ///
    pub(crate) fn get_array_length(&mut self) {
        monoasm! { &mut self.jit,
            movq rax, [rdi + (RVALUE_OFFSET_ARY_CAPA)];
            cmpq rax, (ARRAY_INLINE_CAPA);
            cmovgtq rax, [rdi + (RVALUE_OFFSET_HEAP_LEN)];
        }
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
