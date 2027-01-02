use super::*;
use monoasm_macro::monoasm_arm64;

impl Codegen {

    /// `Fiber.yield` with no args: the yielded value (Rsi/x3) is nil.
    pub(crate) fn emit_fiber_yield_value_nil(&mut self) {
        monoasm_arm64!(&mut self.jit,
            mov x3, (Value::nil().id());   // GP::Rsi == x3
        );
    }

    /// `Fiber.yield(*args)` with ≥2 args: build the args array, leaving it in
    /// Rsi (x3). `args_off` is `conv(args)`; any frame offset is addressable
    /// (large offsets materialize through a scratch register via `a64_addr_sub`,
    /// so the caller never has to bail).
    pub(crate) fn emit_fiber_yield_value_array(&mut self, args_off: usize, pos_num: usize) {
        let lfp = GP::R14.a64().0; // x22
        self.a64_addr_sub(0, lfp, args_off as u32); // x0 = &args (lfp - conv)
        monoasm_arm64!(&mut self.jit,
            mov x1, (pos_num);
            mov x9, (crate::runtime::create_array as *const () as u64);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
            mov x3, x0;
        );
    }

    /// `Fiber.yield`: call `yield_fiber(vm, value)` with value in Rsi (x3). The
    /// method's own LR is saved: the invoker's a64_push_callee_save stashes the
    /// *post-blr* x30, not ours, so we restore the real return address after the
    /// fiber resumes back here.
    /// A yield with no parent fiber (main fiber / a thread's root)
    /// must not reach the switch stub — it would load SP through a null
    /// `parent_fiber` — so route it to the error helper instead (returns
    /// None with a FiberError set; the inline's handle_error picks it up).
    ///
    /// The fiber is back when the stub returns. `:fiber_switch` is raised
    /// there, in the fiber switched to, so its bit is tested after the
    /// switch and `traced` (`fiber_yield_traced`) runs the hooks with what
    /// the switch brought, the call site `pc` and the body `iseq` it is
    /// in. Mirrors the x86 emit_fiber_yield_call.
    ///
    /// The yield pushes no frame, so its `pc` is left in
    /// `Executor::yield_pc` for `Fiber#backtrace`.
    pub(crate) fn emit_fiber_yield_call(
        &mut self,
        yield_fiber: u64,
        no_parent: u64,
        traced: u64,
        pc: BytecodePtr,
        iseq: usize,
    ) {
        let none = self.jit.label();
        let exit = self.jit.label();
        // Bit 12 of `TraceHooks::events`.
        const _: () = assert!(crate::builtins::tracepoint::event::FIBER_SWITCH == 0x1000);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;          // vm (EXEC)
            mov x1, x3;           // value (Rsi)
            ldr x9, [x0, #(EXECUTOR_PARENT_FIBER as u32)];
            cbz x9, none;
            mov x9, (pc.as_ptr() as u64);
            str x9, [x0, #(EXECUTOR_YIELD_PC as u32)];
            mov x9, (yield_fiber);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
            mov x9, (GLOBALS_TRACE_EVENTS as u64);
            add x9, x20, x9;      // x20: GLOBALS
            ldr w9, [x9];
            tbz x9, #(12), exit;
            mov x1, x0;           // what the switch brought
            mov x0, x19;          // vm (EXEC)
            mov x2, x20;          // GLOBALS
            mov x3, (pc.as_ptr() as u64);
            mov x4, (iseq as u64);
            mov x9, (traced);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
            b exit;
        none:
            mov x9, (no_parent);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        exit:
        );
    }

    /// Load a 64-bit tagged fixnum literal into Rsi (x3) for an `Integer` bit-op

    /// `n << k` / `n >> -k` with `k >= 64`: a non-zero `n` overflows (deopt);
    /// `0` shifts to `0`. lhs in Rdi (x4).
    pub(crate) fn emit_shl_overflow_zero(&mut self, z: i64, deopt: &DestLabel) {
        monoasm_arm64!(&mut self.jit,
            mov x9, (z as u64);
            cmp x4, x9;              // GP::Rdi == x4
        );
        self.jit.bcond_label(monoasm::Cond::Ne, deopt);
        monoasm_arm64!(&mut self.jit,
            mov x4, x9;
        );
    }

    /// `Integer#%` by a positive power of two: `lhs & mask` on the tagged
    /// fixnum in Rdi (x4).
    pub(crate) fn emit_int_rem_pow2_mask(&mut self, mask: i64) {
        monoasm_arm64!(&mut self.jit,
            mov x9, (mask as u64);
            and x4, x4, x9;          // GP::Rdi == x4
        );
    }


    /// Inlined `Float#to_i`: truncate the double in `fsrc` to i64 (`fcvtzs`),
    /// then tag it as a fixnum. `fcvtzs` saturates out-of-range doubles to
    /// i64::MIN/MAX; doubling the result (`adds`) then overflows for both the
    /// saturated case and any value that doesn't fit in a 63-bit fixnum, so a
    /// single signed-overflow branch covers both. aarch64 twin of x86
    /// `cvttsd2siq` + `addq;jo` + `orq 1`. Result Value lands in Rdi (x4).
    pub(crate) fn emit_float_to_int(&mut self, fsrc: FPReg, deopt: &DestLabel, base: usize) {
        let rdi = GP::Rdi.a64().0; // x4
        self.a64_fpr_into_d0(fsrc, base);
        let deopt = deopt.clone();
        // `fcvtzs` converts NaN to 0 (x86's `cvttsd2si` gives i64::MIN, which
        // the doubling below catches), so test for NaN first: the builtin
        // raises FloatDomainError. ±Infinity saturates and overflows below.
        monoasm_arm64!(&mut self.jit, fcmp d0, d0;);
        self.jit.bcond_label(monoasm::Cond::Vs, &deopt); // unordered -> NaN
        monoasm_arm64!(&mut self.jit,
            fcvtzs x(rdi), d0;
            adds x(rdi), x(rdi), x(rdi);   // ×2, set NZCV
        );
        self.jit.bcond_label(monoasm::Cond::Vs, &deopt); // overflow -> deopt
        monoasm_arm64!(&mut self.jit,
            add x(rdi), x(rdi), #(1);      // tag (low bit clear after ×2)
        );
    }

    /// Deopt when the double in `fsrc` is `0.0` or `-0.0` (the divisor of a
    /// float modulo, which raises). NaN is unordered and passes. aarch64
    /// twin of x86 `guard_fpr_nonzero`.
    ///
    /// ### destroy
    /// - d0
    pub(crate) fn guard_fpr_nonzero(&mut self, fsrc: FPReg, deopt: &DestLabel, base: usize) {
        self.a64_fpr_into_d0(fsrc, base);
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit, fcmp d0, #0.0;);
        // Unordered sets Z=0, so `eq` is exactly "ordered and equal".
        self.jit.bcond_label(monoasm::Cond::Eq, &deopt);
    }

    /// Deopt unless the tagged fixnum in Rdi (x4) lies in `[-2**53, 2**53)`,
    /// the range whose f64 conversion is exact (an Integer/Float
    /// comparison). aarch64 twin of x86 `guard_fixnum_f64_exact`.
    ///
    /// ### destroy
    /// - x9
    pub(crate) fn guard_fixnum_f64_exact(&mut self, deopt: &DestLabel) {
        let rdi = GP::Rdi.a64().0; // x4
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            mov x9, (1u64 << 54);
            add x9, x9, x(rdi);
            lsr x9, x9, #(55);
            cbnz x9, deopt;
        );
    }

    /// [`Self::guard_fixnum_f64_exact`] for a value in Rdi (x4) that is a
    /// fixnum or a Float: a Float passes. aarch64 twin of x86
    /// `guard_numeric_f64_exact`.
    ///
    /// ### destroy
    /// - x9
    pub(crate) fn guard_numeric_f64_exact(&mut self, deopt: &DestLabel) {
        let rdi = GP::Rdi.a64().0; // x4
        let deopt = deopt.clone();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            tbz x(rdi), #(0), skip;
            mov x9, (1u64 << 54);
            add x9, x9, x(rdi);
            lsr x9, x9, #(55);
            cbnz x9, deopt;
            skip:
        );
    }

    /// Inlined `BasicObject#object_id`: `object_id_value(self, globals)`. The
    /// receiver is in Rdi (x4); move it to the C ABI arg0 (x0) and call.
    /// Result Value lands in Rax (x0). The FP pool is saved by the surrounding
    /// AsmIr fpr_save/fpr_restore; here we only preserve LR around the `blr`.
    pub(crate) fn emit_object_id(&mut self) {
        let rdi = GP::Rdi.a64().0; // x4
        let f = crate::executor::op::object_id_value as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);       // self -> arg0
            mov x1, x20;          // globals (GLOBALS) -> arg1
            mov x9, (f);
            str x30, [sp, #-16]!; // save LR
            blr x9;               // x0 = object_id_value(self, globals)
            ldr x30, [sp], #16;
        );
    }

    /// `Object#frozen?` — the aarch64 twin of x86 `emit_frozen_pred`.
    /// Receiver Value in Rdi (x4) → Rax (x0) = true/false Value. Mirrors
    /// `Value::is_frozen`: packed values and heap Numerics (Bignum / Float /
    /// Complex / Rational) are always frozen; every other heap object tests
    /// the header FROZEN bit (bit 1). Chilled strings have that bit clear,
    /// so they report false, exactly like the builtin.
    ///
    /// ### destroy
    /// - x0 (Rax), x9
    pub(crate) fn emit_frozen_pred(&mut self) {
        let rdi = GP::Rdi.a64().0; // x4
        let rax = GP::Rax.a64().0; // x0
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x(rax), (TRUE_VALUE as u64);
            mov x9, (0b111u64);
            and x9, x(rdi), x9;
            cbnz x9, exit;                                // packed -> frozen
            ldrb w9, [x(rdi), #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::BIGNUM.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            cmp x9, #(ObjTy::FLOAT.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            cmp x9, #(ObjTy::COMPLEX.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            cmp x9, #(ObjTy::RATIONAL.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            ldrh w9, [x(rdi), #(RVALUE_OFFSET_FLAG as u32)];
            tbnz x9, #(1), exit;                          // FROZEN bit
            mov x(rax), (FALSE_VALUE as u64);
        );
        self.jit.bind_label(exit);
    }

    /// `String#<<` with the two hot argument shapes appended in line — the
    /// aarch64 twin of x86 `emit_string_shl`; see there for the full path
    /// catalogue. `hint` (the generator's argument-class proof) trims the
    /// unused path. Fixnum: a byte 0..=127 appends into any encoding; a
    /// byte with the high bit set only into ASCII-8BIT. String: a heap
    /// String argument whose (payload-free) encoding equals the receiver's
    /// — or resolves to it under `Encoding.compatible?` (both
    /// ASCII-compatible and the piece cached SevenBit, whatever the
    /// receiver holds) — is byte-copied into spare capacity, with the
    /// code-range fold of
    /// `RStringInner::extend`; a shared receiver is detached in place by
    /// `detach` = `str_detach(recv)` and the append retried. Everything
    /// else — frozen/chilled receiver, non-Fixnum/non-String argument,
    /// out-of-range byte, encoding mismatch, insufficient capacity — falls
    /// back to `f` = `string_shl(vm, globals, recv, arg)`, the builtin's
    /// full semantics (errors via the trailing HandleError).
    ///
    /// ### in
    /// - Rdi (x4): receiver: String (class-guarded)
    /// - Rsi (x3): argument: Value (unguarded)
    ///
    /// ### out
    /// - Rax (x0): the receiver (`<<` returns self) / the helper's result
    ///
    /// ### destroy
    /// - x0-x2 (Rax/Rcx/Rdx), x5-x8 (the GP pool, flushed by the
    ///   generator's `get_using_fpr`), x9-x11
    pub(crate) fn emit_string_shl(&mut self, f: u64, detach: u64, hint: StringShlHint) {
        let fallback = self.jit.label();
        let exit = self.jit.label();
        let str_entry = self.jit.label();
        // where the Fixnum tag test goes when the argument is not a Fixnum
        let not_fixnum = if hint == StringShlHint::Both {
            str_entry.clone()
        } else {
            fallback.clone()
        };
        if hint != StringShlHint::Str {
            let enc_ok = self.jit.label();
            let heap = self.jit.label();
            let stored = self.jit.label();
            let keep_cr = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                // only a Fixnum byte inlines here
                mov x9, (1u64);
                tst x3, x9;
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &not_fixnum);
            // frozen (0b010) or chilled (0b100) -> helper raises / warns
            monoasm_arm64!(&mut self.jit,
                ldrh w0, [x4, #(RVALUE_OFFSET_FLAG as u32)];
                mov x9, (0b110u64);
                tst x0, x9;
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            monoasm_arm64!(&mut self.jit,
                asr x2, x3, #(1);                                // untagged byte
                // byte range 0..=255 (unsigned compare catches negatives)
                cmp x2, #(0xff);
            );
            self.jit.bcond_label(monoasm::Cond::Hi, &fallback);
            // A raw single-byte append only answers where a 7-bit
            // codepoint *is* its byte: ASCII-8BIT / UTF-8 / US-ASCII.
            // In UTF-16 and UTF-32 it is two or four bytes, and the
            // multibyte encodings past US-ASCII build sequences the
            // fast path does not know.
            monoasm_arm64!(&mut self.jit,
                ldrb w0, [x4, #(crate::rvalue::STRING_TY_OFFSET as u32)];
                cmp x0, #(crate::rvalue::STRING_TY_MAX_INLINE_SHL as u64);
            );
            self.jit.bcond_label(monoasm::Cond::Hi, &fallback);
            monoasm_arm64!(&mut self.jit,
                cmp x2, #(0x7f);
            );
            self.jit.bcond_label(monoasm::Cond::Le, &enc_ok);
            // high byte: raw append only into ASCII-8BIT (Ascii8 == 0)
            monoasm_arm64!(&mut self.jit,
                ldrb w0, [x4, #(crate::rvalue::STRING_TY_OFFSET as u32)];
                cmp x0, #(0);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            self.jit.bind_label(enc_ok);
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)]; // capa / shared tag
                // shared (copy-on-write) buffer -> helper detaches
                mov x9, (crate::rvalue::STRING_SHARED_TAG as u64);
                cmp x0, x9;
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &fallback);
            monoasm_arm64!(&mut self.jit,
                cmp x0, #(STRING_INLINE_CAP as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Gt, &heap);
            // inline buffer: x0 is the length, STRING_INLINE_CAP the capacity
            self.jit.bcond_label(monoasm::Cond::Eq, &fallback); // full -> helper spills
            monoasm_arm64!(&mut self.jit,
                add x1, x4, #(RVALUE_OFFSET_INLINE as u32);
                add x1, x1, x0;
                strb w2, [x1];
                add x0, x0, #(1);
                str x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
                b stored;
            );
            self.jit.bind_label(heap);
            // spilled buffer: x0 is the capacity, the length lives beside the
            // pointer. A full buffer reallocates via the helper.
            monoasm_arm64!(&mut self.jit,
                ldr x1, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                cmp x1, x0;
            );
            self.jit.bcond_label(monoasm::Cond::Ge, &fallback);
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                add x0, x0, x1;
                strb w2, [x0];
                add x1, x1, #(1);
                str x1, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            );
            self.jit.bind_label(stored);
            // code range: an ASCII byte keeps the cache; a high byte (ASCII-8BIT
            // by the gate above) degrades it to Unknown.
            monoasm_arm64!(&mut self.jit,
                cmp x2, #(0x7f);
            );
            self.jit.bcond_label(monoasm::Cond::Le, &keep_cr);
            monoasm_arm64!(&mut self.jit,
                mov x9, #(crate::rvalue::CodeRange::Unknown as u32);
                strb w9, [x4, #(crate::rvalue::STRING_CR_OFFSET as u32)];
            );
            self.jit.bind_label(keep_cr);
            monoasm_arm64!(&mut self.jit,
                mov x0, x4;                                      // String#<< returns self
                b exit;
            );
        }
        if hint != StringShlHint::Fixnum {
            let retry = self.jit.label();
            let detach_path = self.jit.label();
            let recv_ready = self.jit.label();
            let arg_ready = self.jit.label();
            let copy_loop = self.jit.label();
            let copy_8 = self.jit.label();
            let copy_16 = self.jit.label();
            let copy_tail = self.jit.label();
            let copy_long = self.jit.label();
            let copy_done = self.jit.label();
            let set_valid = self.jit.label();
            let set_unknown = self.jit.label();
            let done = self.jit.label();
            self.jit.bind_label(str_entry);
            // only a heap String argument inlines here
            monoasm_arm64!(&mut self.jit,
                mov x9, (0b111u64);
                tst x3, x9;
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x3, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::STRING.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            // frozen (0b010) or chilled (0b100) -> helper raises / warns
            monoasm_arm64!(&mut self.jit,
                ldrh w9, [x4, #(RVALUE_OFFSET_FLAG as u32)];
                mov x10, (0b110u64);
                tst x9, x10;
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            // Discriminants 0..=6 (Ascii8..Utf32Be) only; the exotic
            // encodings past them (Iso8859(n), Sjis(n), …) go to the
            // helper's full negotiation. Of those seven only `Utf8`
            // carries a payload byte, checked below; the rest are one
            // byte whole. Equal encodings pass outright; a *mismatched*
            // pair still appends in place when both are ASCII-compatible
            // (0..=2: Ascii8/Utf8/UsAscii) and the piece is cached
            // SevenBit — `Encoding.compatible?` then answers the
            // receiver's encoding whatever the receiver holds (rule 1
            // when it is 7-bit too, rule 2 when only the piece is), so
            // the tag stays put, the receiver's own range is not asked
            // for (it may be uncached: #2622) and the fold below is
            // unchanged. Everything else — including a piece whose cr is
            // merely *uncached* — falls back; the helper classifies and
            // caches the piece's cr, so a repeated piece inlines from its
            // second append on.
            let enc_mixed = self.jit.label();
            let enc_same = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x4, #(crate::rvalue::STRING_TY_OFFSET as u32)];
                ldrb w10, [x3, #(crate::rvalue::STRING_TY_OFFSET as u32)];
                cmp x9, x10;
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &enc_mixed);
            monoasm_arm64!(&mut self.jit,
                cmp x9, #(6);
            );
            self.jit.bcond_label(monoasm::Cond::Gt, &fallback);
            // Same tag, and it is `Utf8`: the payload byte decides
            // whether these really are the same encoding, since UTF-8
            // and `UTF8-MAC` share the discriminant. A mismatched pair
            // takes the helper — the mixed path below reads the tags,
            // which these share (#1562).
            monoasm_arm64!(&mut self.jit,
                cmp x9, #(crate::rvalue::STRING_TY_PAYLOAD_TAG as u64);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &enc_same);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x4, #(crate::rvalue::STRING_TY_PAYLOAD_OFFSET as u32)];
                ldrb w10, [x3, #(crate::rvalue::STRING_TY_PAYLOAD_OFFSET as u32)];
                cmp x9, x10;
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            self.jit.bind_label(enc_same);
            // The piece's cr must be cached (SevenBit / Valid): folding an
            // uncached piece leaves the receiver Unknown, and the next
            // mixed-encoding append re-classifies the whole buffer (see the
            // x86-64 backend). The helper classifies and caches the piece.
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x3, #(crate::rvalue::STRING_CR_OFFSET as u32)];
                sub x9, x9, #(1);   // SevenBit->0, Valid->1; Unknown wraps, Broken->2
                cmp x9, #(1);
            );
            self.jit.bcond_label(monoasm::Cond::Hi, &fallback);
            monoasm_arm64!(&mut self.jit,
                b retry;
            );
            self.jit.bind_label(enc_mixed);
            monoasm_arm64!(&mut self.jit,
                cmp x9, #(2);
            );
            self.jit.bcond_label(monoasm::Cond::Gt, &fallback);
            monoasm_arm64!(&mut self.jit,
                cmp x10, #(2);
            );
            self.jit.bcond_label(monoasm::Cond::Gt, &fallback);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x3, #(crate::rvalue::STRING_CR_OFFSET as u32)];
                cmp x9, #(crate::rvalue::CodeRange::SevenBit as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            self.jit.bind_label(retry.clone());
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)]; // capa / shared tag
                // shared (copy-on-write) receiver: detach out of line, retry
                mov x9, (crate::rvalue::STRING_SHARED_TAG as u64);
                cmp x0, x9;
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &detach_path);
            // x1 = recv len, x2 = recv capacity, x5 = recv data,
            // x6 = recv length-slot address (inline vs heap select)
            monoasm_arm64!(&mut self.jit,
                mov x1, x0;
                mov x2, (STRING_INLINE_CAP as u64);
                add x5, x4, #(RVALUE_OFFSET_INLINE as u32);
                add x6, x4, #(RVALUE_OFFSET_ARY_CAPA as u32);
                cmp x0, #(STRING_INLINE_CAP as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Le, &recv_ready);
            monoasm_arm64!(&mut self.jit,
                mov x2, x0;
                ldr x1, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                ldr x5, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                add x6, x4, #(RVALUE_OFFSET_HEAP_LEN as u32);
            );
            self.jit.bind_label(recv_ready);
            // x7 = arg len, x8 = arg data. A *shared* argument reads fine:
            // its tag (isize::MAX) routes it onto the heap side, where
            // SharedContent's ptr/len overlay the spilled fields.
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x3, #(RVALUE_OFFSET_ARY_CAPA as u32)];
                mov x7, x0;
                add x8, x3, #(RVALUE_OFFSET_INLINE as u32);
                cmp x0, #(STRING_INLINE_CAP as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Le, &arg_ready);
            monoasm_arm64!(&mut self.jit,
                ldr x7, [x3, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                ldr x8, [x3, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            );
            self.jit.bind_label(arg_ready);
            // capacity check: growth is the helper's job
            monoasm_arm64!(&mut self.jit,
                add x0, x1, x7;                                  // new length
                cmp x0, x2;
            );
            self.jit.bcond_label(monoasm::Cond::Gt, &fallback);
            // copy arg's bytes to recv_data + recv_len. Even for `s << s`
            // the ranges cannot overlap: the source is [0, len) and the
            // destination [len, 2*len).
            //
            // Under 8 bytes: one at a time. 8..=15: two 8-byte moves that
            // overlap in the middle. 16..=STRING_SHL_INLINE_COPY_MAX: 16 at a time, the
            // last block overlapping the one before it. Every access stays
            // inside [0, len) of the piece. Longer: memcpy.
            monoasm_arm64!(&mut self.jit,
                add x5, x5, x1;                                  // dst
                mov x9, (0u64);
                cmp x7, #(8);
            );
            self.jit.bcond_label(monoasm::Cond::Lt, &copy_loop);
            monoasm_arm64!(&mut self.jit,
                cmp x7, #(16);
            );
            self.jit.bcond_label(monoasm::Cond::Lt, &copy_8);
            monoasm_arm64!(&mut self.jit,
                cmp x7, #(STRING_SHL_INLINE_COPY_MAX as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Gt, &copy_long);
            monoasm_arm64!(&mut self.jit,
                sub x9, x7, #(16);
                add x1, x8, x9;                                  // last src block
                add x2, x5, x9;                                  // last dst block
            );
            self.jit.bind_label(copy_16.clone());
            monoasm_arm64!(&mut self.jit,
                cmp x8, x1;
            );
            self.jit.bcond_label(monoasm::Cond::Hs, &copy_tail);
            monoasm_arm64!(&mut self.jit,
                ldp x10, x11, [x8];
                stp x10, x11, [x5];
                add x8, x8, #(16);
                add x5, x5, #(16);
                b copy_16;
            );
            self.jit.bind_label(copy_tail);
            monoasm_arm64!(&mut self.jit,
                ldp x10, x11, [x1];
                stp x10, x11, [x2];
                b copy_done;
            );
            self.jit.bind_label(copy_8);
            monoasm_arm64!(&mut self.jit,
                add x1, x8, x7;                                  // src end
                add x2, x5, x7;                                  // dst end
                ldr x10, [x8];
                ldur x11, [x1, #(-8)];
                str x10, [x5];
                stur x11, [x2, #(-8)];
                b copy_done;
            );
            self.jit.bind_label(copy_loop.clone());
            monoasm_arm64!(&mut self.jit,
                cmp x9, x7;
            );
            self.jit.bcond_label(monoasm::Cond::Ge, &copy_done);
            monoasm_arm64!(&mut self.jit,
                add x10, x8, x9;
                ldrb w11, [x10];
                add x10, x5, x9;
                strb w11, [x10];
                add x9, x9, #(1);
                b copy_loop;
            );
            self.jit.bind_label(copy_done.clone());
            // bump the stored length (the capa slot doubles as the length
            // while inline; x6 points at the right slot)
            monoasm_arm64!(&mut self.jit,
                str x0, [x6];
                // code-range fold, exactly `RStringInner::extend`:
                // SevenBit+SevenBit keeps SevenBit, both {SevenBit, Valid}
                // -> Valid, anything else -> Unknown.
                ldrb w9, [x4, #(crate::rvalue::STRING_CR_OFFSET as u32)];
                ldrb w10, [x3, #(crate::rvalue::STRING_CR_OFFSET as u32)];
                sub x9, x9, #(1);   // SevenBit->0, Valid->1; Unknown wraps, Broken->2
                cmp x9, #(1);
            );
            self.jit.bcond_label(monoasm::Cond::Hi, &set_unknown);
            monoasm_arm64!(&mut self.jit,
                sub x10, x10, #(1);
                cmp x10, #(1);
            );
            self.jit.bcond_label(monoasm::Cond::Hi, &set_unknown);
            monoasm_arm64!(&mut self.jit,
                orr x9, x9, x10;
                // both SevenBit: the cache is already correct
                cbz x9, done;
                mov x9, #(crate::rvalue::CodeRange::Valid as u32);
                b set_valid;
            );
            self.jit.bind_label(set_unknown);
            monoasm_arm64!(&mut self.jit,
                mov x9, #(crate::rvalue::CodeRange::Unknown as u32);
            );
            self.jit.bind_label(set_valid);
            monoasm_arm64!(&mut self.jit,
                strb w9, [x4, #(crate::rvalue::STRING_CR_OFFSET as u32)];
            );
            self.jit.bind_label(done);
            monoasm_arm64!(&mut self.jit,
                mov x0, x4;                                      // String#<< returns self
                b exit;
            );
            self.jit.bind_label(detach_path);
            // str_detach(recv): copy the shared view into an owned buffer
            // in place. Infallible, GC-free, answers nothing; recv/arg are
            // caller-saved, so keep them across the call.
            monoasm_arm64!(&mut self.jit,
                stp x3, x4, [sp, #(-16)]!;
                str x30, [sp, #-16]!;    // save LR
                mov x0, x4;
                mov x9, (detach);
                blr x9;
                ldr x30, [sp], #16;
                ldp x3, x4, [sp], #(16);
                b retry;
            );
            self.jit.bind_label(copy_long);
            // memcpy(recv_data + recv_len, arg_data, arg_len). Kept across
            // the call: recv, arg, the new length (x0) and the length-slot
            // address (x6).
            monoasm_arm64!(&mut self.jit,
                stp x3, x4, [sp, #(-16)]!;
                stp x0, x6, [sp, #(-16)]!;
                str x30, [sp, #-16]!;    // save LR
                mov x0, x5;
                mov x1, x8;
                mov x2, x7;
                mov x9, (libc::memcpy as *const () as u64);
                blr x9;
                ldr x30, [sp], #16;
                ldp x0, x6, [sp], #(16);
                ldp x3, x4, [sp], #(16);
                b copy_done;
            );
        }
        self.jit.bind_label(fallback);
        monoasm_arm64!(&mut self.jit,
            mov x2, x4;           // recv -> arg2
            // arg is already in x3 == C arg3
            mov x0, x19;          // vm (EXEC) -> arg0
            mov x1, x20;          // globals (GLOBALS) -> arg1
            mov x9, (f);
            str x30, [sp, #-16]!; // save LR
            blr x9;               // x0 = f(vm, globals, recv, arg)
            ldr x30, [sp], #16;
        );
        self.jit.bind_label(exit);
    }

    /// Direct call of a two-value runtime helper `f(vm, globals, a, b)`,
    /// skipping the Ruby method frame — the aarch64 twin of x86
    /// `emit_call_2args`. `a` is already in Rdx (x2 == C arg2) and `b` in
    /// Rcx (x1); move `b` to arg3 first (before x1 is overwritten by
    /// globals), then load vm/globals. Result Value lands in Rax (x0);
    /// errors are checked by the trailing HandleError. FP pool saved by the
    /// surrounding fpr_save/restore. Used by the `Hash#[]` and `String#<<`
    /// inliners.
    pub(crate) fn emit_call_2args(&mut self, f: u64) {
        monoasm_arm64!(&mut self.jit,
            mov x3, x1;           // b (Rcx) -> arg3   [a already in x2 == Rdx]
            mov x0, x19;          // vm (EXEC) -> arg0
            mov x1, x20;          // globals (GLOBALS) -> arg1
            mov x9, (f);
            str x30, [sp, #-16]!; // save LR
            blr x9;               // x0 = f(vm, globals, a, b)
            ldr x30, [sp], #16;
        );
    }

    /// Inlined `Hash#[]=`: `hashindex_assign(vm, globals, recv, key, val)`.
    /// The receiver is in Rdi (x4), the key in Rsi (x3 == C arg3) and the
    /// value in Rdx (x2); recv and val swap through x9 into arg2/arg4. Result
    /// Value lands in Rax (x0); errors are checked by the trailing
    /// HandleError. FP pool saved by the surrounding fpr_save/restore.
    pub(crate) fn emit_hash_index_assign(&mut self, f: u64) {
        monoasm_arm64!(&mut self.jit,
            mov x9, x2;           // val
            mov x2, x4;           // recv -> arg2   [key already in x3 == Rsi]
            mov x4, x9;           // val -> arg4
            mov x0, x19;          // vm
            mov x1, x20;          // globals
            mov x9, (f);
            str x30, [sp, #-16]!; // save LR
            blr x9;               // x0 = hashindex_assign(vm, globals, recv, key, val)
            ldr x30, [sp], #16;
        );
    }

    /// `Hash#default=`: hash in Rdi (x4), new default in Rsi (x3), result
    /// (the assigned value) in Rax (x0). aarch64 twin of the x86
    /// `emit_hash_default_assign`; see there for the shape split. The
    /// receiver's un-frozen-ness is already deopt-guarded by the caller.
    pub(crate) fn emit_hash_default_assign(&mut self, f: u64) {
        let rdi = GP::Rdi.a64().0; // x4 (hash)
        let rsi = GP::Rsi.a64().0; // x3 (new default)
        let no_box = self.jit.label();
        let slow = self.jit.label();
        let exit = self.jit.label();
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let boxed_rep = HASH_REP_BOXED as u32;
        let slot = HASH_DEFAULT_OFFSET as u32;
        let payload = HASH_DEFAULT_PAYLOAD_OFFSET as u32;
        monoasm_arm64!(&mut self.jit,
            ldrb w0, [x(rdi), #(ty_flags)];
            mov x9, (HASH_REP_MASK as u64);
            and x0, x0, x9;
            cmp x0, #(boxed_rep);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &no_box); // inline: no default
        monoasm_arm64!(&mut self.jit,
            ldr x0, [x(rdi), #(slot)];    // Option<Box<HashDefault>>: null = None
            cmp x0, #(0);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &no_box);
        monoasm_arm64!(&mut self.jit,
            mov x9, (HASH_DEFAULT_TAG_VALUE as u64);
            str x9, [x0];                 // discriminant := Value
            str x(rsi), [x0, #(payload)];
        );
        // Write barrier: x4 (Rdi) = the hash (parent), x3 (Rsi) = the default.
        self.emit_write_barrier(GP::Rdi, GP::Rsi);
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rsi);
            b exit;
        );
        self.jit.bind_label(no_box);
        monoasm_arm64!(&mut self.jit,
            mov x9, (NIL_VALUE as u64);
            cmp x(rsi), x9;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &slow);
        monoasm_arm64!(&mut self.jit,
            mov x0, #(NIL_VALUE as u32);
            b exit;
        );
        self.jit.bind_label(slow);
        monoasm_arm64!(&mut self.jit,
            mov x2, x(rdi);               // recv -> arg2 [val already in x3]
            mov x0, x19;                  // vm
            mov x1, x20;                  // globals
            mov x9, (f);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        );
        self.jit.bind_label(exit);
    }

    /// `Hash#size`: entry count of the hash in `base`, fixnum-tagged into `dst`.
    /// aarch64 twin of the x86 `gen_hash_len_fixnum`.
    ///
    /// A small hash keeps its length in the header's representation bits; a
    /// boxed one keeps it in the entry vector, behind a pointer that is only a
    /// pointer on that side of the branch — so unlike `Array#size` the two
    /// lengths cannot both be loaded and `csel`ed.
    ///
    /// ### destroy
    /// - x9
    /// `sub_dead` additionally subtracts the boxed tombstone count
    /// (`HASH_DEAD_OFFSET`) — the live size for `Hash#size`. Without it the
    /// raw entry-vector length is produced (`__entry_count`), the exclusive
    /// bound for a position-indexed walk.
    pub(crate) fn gen_hash_len_fixnum(
        &mut self,
        dst: GP,
        base: GP,
        layout: rubymap::EntriesLayout,
        sub_dead: bool,
    ) {
        let (d, b) = (dst.a64().0, base.a64().0);
        let tag = self.jit.label();
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let boxed_rep = HASH_REP_BOXED as u32;
        let map_ptr = HASH_CONTENT_MAP_OFFSET as u32;
        let len_off = layout.len_offset as u32;
        let dead_off = HASH_DEAD_OFFSET as u32;
        monoasm_arm64!(&mut self.jit,
            ldrb w(d), [x(b), #(ty_flags)];
            mov x9, (HASH_REP_MASK as u64);
            and x(d), x(d), x9;
            cmp x(d), #(boxed_rep);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &tag);
        if sub_dead {
            monoasm_arm64!(&mut self.jit,
                ldr w9, [x(b), #(dead_off)];
            );
        }
        monoasm_arm64!(&mut self.jit,
            ldr x(d), [x(b), #(map_ptr)];
            ldr x(d), [x(d), #(len_off)];
        );
        if sub_dead {
            monoasm_arm64!(&mut self.jit,
                sub x(d), x(d), x9;
            );
        }
        self.jit.bind_label(tag);
        monoasm_arm64!(&mut self.jit,
            lsl x(d), x(d), #1;
            add x(d), x(d), #1;
        );
    }

    /// `Hash#compare_by_identity?`: hash in `base`, Ruby bool into `dst`.
    /// aarch64 twin of the x86 `gen_hash_compare_by_identity`.
    ///
    /// Both representations reduce to one bit — a `ty_flags` bit while inline,
    /// and the boxed `HashContent` discriminant (0 = Map, 1 = IdentMap) — so
    /// masking bit 0 of either answers it without a comparison.
    ///
    /// ### destroy
    /// - x9
    pub(crate) fn gen_hash_compare_by_identity(&mut self, dst: GP, base: GP) {
        let (d, b) = (dst.a64().0, base.a64().0);
        let inline_case = self.jit.label();
        let tag_ready = self.jit.label();
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let boxed_rep = HASH_REP_BOXED as u32;
        let ident_shift = HASH_INLINE_IDENT_BIT.trailing_zeros();
        let content = HASH_CONTENT_OFFSET as u32;
        monoasm_arm64!(&mut self.jit,
            ldrb w(d), [x(b), #(ty_flags)];
            mov x9, (HASH_REP_MASK as u64);
            and x9, x(d), x9;
            cmp x9, #(boxed_rep);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &inline_case);
        monoasm_arm64!(&mut self.jit,
            ldr x(d), [x(b), #(content)];    // 0 = Map, 1 = IdentMap
            b tag_ready;
        inline_case:
            lsr x(d), x(d), #(ident_shift);
        tag_ready:
            // isolate bit 0, then 0/1 -> false/true (0x14 / 0x1c)
            lsl x(d), x(d), #(63);
            lsr x(d), x(d), #(63);
            lsl x(d), x(d), #(3);
            add x(d), x(d), #(FALSE_VALUE as u32);
        );
    }

    /// `Hash#default` (`want_proc == false`) / `#default_proc`: hash in `base`,
    /// result Value into `dst`. aarch64 twin of the x86 `gen_hash_default`.
    ///
    /// An inline hash never carries a default, a null slot means none is set,
    /// and the other discriminant belongs to the sibling accessor — all three
    /// answer `nil`, matching the builtins' `unwrap_or_default`.
    ///
    /// ### destroy
    /// - x9
    pub(crate) fn gen_hash_default(&mut self, dst: GP, base: GP, want_proc: bool) {
        let (d, b) = (dst.a64().0, base.a64().0);
        let nil_case = self.jit.label();
        let exit = self.jit.label();
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let boxed_rep = HASH_REP_BOXED as u32;
        let slot = HASH_DEFAULT_OFFSET as u32;
        let payload = HASH_DEFAULT_PAYLOAD_OFFSET as u32;
        let want_tag = (if want_proc {
            HASH_DEFAULT_TAG_PROC
        } else {
            HASH_DEFAULT_TAG_VALUE
        }) as u64;
        // Isolate the representation bits with a shift pair rather than a
        // mask register: `base` is still live, so `dst` must not be borrowed
        // as scratch here.
        let rep_bits = HASH_REP_MASK.count_ones();
        monoasm_arm64!(&mut self.jit,
            ldrb w9, [x(b), #(ty_flags)];
            lsl x9, x9, #(64 - rep_bits);
            lsr x9, x9, #(64 - rep_bits);
            cmp x9, #(boxed_rep);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &nil_case);
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x(b), #(slot)];         // Option<Box<HashDefault>>: null = None
            cmp x9, #(0);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &nil_case);
        monoasm_arm64!(&mut self.jit,
            ldr x(d), [x9];                  // discriminant
            cmp x(d), #(want_tag as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &nil_case);
        monoasm_arm64!(&mut self.jit,
            ldr x(d), [x9, #(payload)];
            b exit;
        nil_case:
            mov x(d), #(NIL_VALUE);
        exit:
        );
    }

    ///
    /// `Hash#[]` with the probe in line — see `AsmInst::HashProbe`. The
    /// x86-64 sequence, register for register: hash in x2 (Rdx), key in
    /// x1 (Rcx), result in x0 (Rax); x1 / x2 survive the probe for the miss
    /// path's `emit_call_2args`. x10 holds the digest; x0, x3, x4, x9,
    /// x11, x12 are scratch. The indexed regime is the same SWAR group walk
    /// as the x86-64 emitter (see its doc): the control group is two
    /// 64-bit words, each matched byte-wise against the digest's tag by the
    /// zero-byte test, an EMPTY byte after both words ends the walk.
    ///
    pub(crate) fn gen_hash_probe(
        &mut self,
        layout: rubymap::EntriesLayout,
        hashindex: u64,
        digest: crate::codegen::jitgen::asmir::ProbeDigest,
        key_eq: Option<u64>,
    ) {
        let lp = self.jit.label();
        let next = self.jit.label();
        let indexed = self.jit.label();
        let exhausted = self.jit.label();
        let miss = self.jit.label();
        let done = self.jit.label();
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let boxed_rep = HASH_REP_BOXED as u32;
        let map_ptr = HASH_CONTENT_MAP_OFFSET as u32;
        let default_slot = HASH_DEFAULT_OFFSET as u32;
        let linear_off = layout.linear_offset as u32;
        let len_off = layout.len_offset as u32;
        let ptr_off = layout.ptr_offset as u32;
        let bucket_size = layout.bucket_size as u64;
        let hash_off = layout.hash_offset as u32;
        let ctrl_off = layout.indices_ctrl_offset as u32;
        let mask_off = layout.indices_mask_offset as u32;
        let content = HASH_CONTENT_OFFSET as u32;
        monoasm_arm64!(&mut self.jit,
            ldrb w3, [x2, #(ty_flags)];
            mov x9, (HASH_REP_MASK as u64);
            and x3, x3, x9;
            cmp x3, #(boxed_rep);
        );
        // The boxed, value-keyed representation only; a shape this probe
        // does not handle is a call, not an exit — see the x86-64 twin.
        self.jit.bcond_label(monoasm::Cond::Ne, &miss);
        monoasm_arm64!(&mut self.jit,
            ldr x3, [x2, #(content)];           // 0 = Map, 1 = IdentMap
        );
        self.jit.cbnz_label(monoasm::GReg(3), &miss);
        match digest {
            crate::codegen::jitgen::asmir::ProbeDigest::Call(digest) => {
                monoasm_arm64!(&mut self.jit,
                    // digest = digest(key); keep x1 / x2 for the miss path.
                    stp x1, x2, [sp, #(-16)]!;
                    mov x0, x1;
                    mov x9, (digest);
                    str x30, [sp, #(-16)]!;
                    blr x9;
                    ldr x30, [sp], #(16);
                    ldp x1, x2, [sp], #(16);
                    mov x10, x0;                // x10 = digest
                );
            }
            crate::codegen::jitgen::asmir::ProbeDigest::CallMemoized(digest) => {
                // Site-local last-key memo (String keys) — the aarch64
                // twin of the x86 arm: identity hit loads the memoized
                // digest; the slow path digests and re-memoizes only a
                // frozen key. Key in x1, digest lands in x10.
                let memo = crate::vm::alloc_probe_memo() as u64;
                let slow = self.jit.label();
                let have = self.jit.label();
                monoasm_arm64!(&mut self.jit,
                    mov x9, (memo);
                    ldr x12, [x9];
                    cmp x1, x12;
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &slow);
                monoasm_arm64!(&mut self.jit,
                    ldr x10, [x9, #(8)];
                    b have;
                slow:
                    stp x1, x2, [sp, #(-16)]!;
                    mov x0, x1;
                    mov x9, (digest);
                    str x30, [sp, #(-16)]!;
                    blr x9;
                    ldr x30, [sp], #(16);
                    ldp x1, x2, [sp], #(16);
                    mov x10, x0;                // x10 = digest
                    ldrb w9, [x1, #(RVALUE_OFFSET_FLAG as u32)];
                    tbz x9, #(1), have;         // not frozen: no memo
                    mov x9, (memo);
                    str x1, [x9];
                    str x10, [x9, #(8)];
                have:
                );
            }
            crate::codegen::jitgen::asmir::ProbeDigest::Const(digest) => {
                // The key is a compile-time constant: its digest is too.
                monoasm_arm64!(&mut self.jit,
                    mov x10, (digest);          // x10 = digest
                );
            }
        }
        monoasm_arm64!(&mut self.jit,
            ldr x4, [x2, #(map_ptr)];
            ldrb w3, [x4, #(linear_off)];
        );
        self.jit.cbz_label(monoasm::GReg(3), &indexed);
        monoasm_arm64!(&mut self.jit,
            // Linear regime (no indices table): the entries are the whole
            // probe.
            ldr x12, [x4, #(ptr_off)];          // x12 = &entries[0]
            ldr x9, [x4, #(len_off)];
            mov x11, (bucket_size);
            mul x9, x9, x11;
            add x9, x9, x12;                    // x9 = one past the last entry
        lp:
            cmp x12, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Hs, &exhausted);
        monoasm_arm64!(&mut self.jit,
            ldr x3, [x12, #(hash_off)];
            cmp x3, x10;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &next);
        // entry in x12; x3 / x4 / x11 are free here.
        self.gen_hash_probe_key_check(&layout, key_eq, 12, 3, &next, &miss, &done);
        monoasm_arm64!(&mut self.jit,
        next:
            add x12, x12, x11;
            b lp;
        indexed:
        );
        // hashbrown's control group is 16 bytes with SSE2 and 8 with NEON
        // (aarch64) or its generic SWAR implementation, and the walk below
        // handles both: a group is one or two 64-bit control words, and the
        // triangular probe steps by the group width, as hashbrown's does.
        let group_width = layout.group_width;
        if group_width == 8 || group_width == 16 {
            // Created here, not with the others: a label is kept by
            // `JitMemory` until it is bound, so one this regime never binds
            // would stay in its list for good.
            let group = self.jit.label();
            let words = group_width / 8;
            let lo = 0x0101_0101_0101_0101u64;
            let hi = 0x8080_8080_8080_8080u64;
            monoasm_arm64!(&mut self.jit,
                ldr x3, [x4, #(mask_off)];
                and x3, x10, x3;                // x3 = pos = h1 & bucket_mask
                mov x4, #(0);                   // x4 = stride
            group:
            );
            // The words of the group at pos; x3 walks pos (, pos + 8).
            for word in 0..words {
                if word != 0 {
                    monoasm_arm64!(&mut self.jit, add x3, x3, #(8););
                }
                self.gen_hash_probe_word(&layout, key_eq, lo, hi, &miss, &done);
            }
            // An EMPTY byte in the group ends the walk.
            if words == 2 {
                monoasm_arm64!(&mut self.jit,
                    // Back to pos.
                    sub x3, x3, #(8);
                    ldr x9, [x2, #(map_ptr)];
                    ldr x9, [x9, #(ctrl_off)];
                    ldr x0, [x9, x3];
                    lsl x11, x0, #(1);
                    and x0, x0, x11;
                    add x11, x3, #(8);
                    ldr x12, [x9, x11];
                    lsl x11, x12, #(1);
                    and x12, x12, x11;
                    orr x0, x0, x12;
                    mov x11, (hi);
                    tst x0, x11;
                );
            } else {
                monoasm_arm64!(&mut self.jit,
                    ldr x9, [x2, #(map_ptr)];
                    ldr x9, [x9, #(ctrl_off)];
                    ldr x0, [x9, x3];
                    lsl x11, x0, #(1);
                    and x0, x0, x11;
                    mov x11, (hi);
                    tst x0, x11;
                );
            }
            self.jit.bcond_label(monoasm::Cond::Ne, &exhausted);
            monoasm_arm64!(&mut self.jit,
                // pos = (pos + stride) & bucket_mask, stride += group width.
                add x4, x4, #(group_width as u32);
                add x3, x3, x4;
                ldr x11, [x2, #(map_ptr)];
                ldr x11, [x11, #(mask_off)];
                and x3, x3, x11;
                b group;
            );
        } else {
            // A control group this emitter does not know how to scan: the
            // builtin walks the table.
            self.jit.b_label(&miss);
        }
        monoasm_arm64!(&mut self.jit,
        exhausted:
            // Not present: nil in line unless a default value / proc exists
            // (null `Option<Box<HashDefault>>` means neither) — see the
            // x86-64 twin.
            ldr x3, [x2, #(default_slot)];
            cmp x3, #(0);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &miss);
        monoasm_arm64!(&mut self.jit,
            mov x0, #(NIL_VALUE);
            b done;
        miss:
        );
        self.emit_call_2args(hashindex);
        self.jit.bind_label(done);
    }

    /// One control word of the indexed probe (`gen_hash_probe`): x3 is the
    /// word's position in the control bytes, x10 the digest; x0 / x9 / x11
    /// / x12 are scratch. The x86-64 `gen_hash_probe_word`, register for
    /// register (rax→x0, r9→x9, r10→x11, r11→x12).
    fn gen_hash_probe_word(
        &mut self,
        layout: &rubymap::EntriesLayout,
        key_eq: Option<u64>,
        lo: u64,
        hi: u64,
        miss: &DestLabel,
        done: &DestLabel,
    ) {
        let cand = self.jit.label();
        let cand_next = self.jit.label();
        let word_done = self.jit.label();
        let map_ptr = HASH_CONTENT_MAP_OFFSET as u32;
        let ptr_off = layout.ptr_offset as u32;
        let bucket_size = layout.bucket_size as u64;
        let hash_off = layout.hash_offset as u32;
        let ctrl_off = layout.indices_ctrl_offset as u32;
        let mask_off = layout.indices_mask_offset as u32;
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x2, #(map_ptr)];
            ldr x9, [x9, #(ctrl_off)];
            ldr x0, [x9, x3];                   // the control word
            lsr x9, x10, #(57);                 // the digest's 7-bit tag
            mov x11, (lo);
            mul x9, x9, x11;                    // ... in every byte
            eor x0, x0, x9;                     // x: a zero byte per match
            mvn x9, x0;
            sub x0, x0, x11;
            and x0, x0, x9;
            mov x11, (hi);
            and x0, x0, x11;                    // x0 = match mask (bit 7 of each byte)
            mov x9, x3;                         // x9 = position of the byte at bit 0
        cand:
        );
        self.jit.cbz_label(monoasm::GReg(0), &word_done);
        self.jit.tbz_label(monoasm::GReg(0), 7, &cand_next);
        monoasm_arm64!(&mut self.jit,
            // Candidate: bucket (x9 & mask) holds an index into the entries.
            ldr x11, [x2, #(map_ptr)];
            ldr x12, [x11, #(mask_off)];
            and x12, x9, x12;
            mvn x12, x12;                       // -(index + 1)
            ldr x11, [x11, #(ctrl_off)];
            ldr x11, [x11, x12, lsl #(3)];      // the entry's index
            mov x12, (bucket_size);
            mul x11, x11, x12;
            ldr x12, [x2, #(map_ptr)];
            ldr x12, [x12, #(ptr_off)];
            add x11, x11, x12;                  // x11 = the entry
            ldr x12, [x11, #(hash_off)];
            cmp x12, x10;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &cand_next);
        // entry in x11; x12 is free (x0 / x9 are the loop state).
        self.gen_hash_probe_key_check(layout, key_eq, 11, 12, &cand_next, miss, done);
        monoasm_arm64!(&mut self.jit,
        cand_next:
            lsr x0, x0, #(8);
            add x9, x9, #(1);
            b cand;
        word_done:
        );
    }

    /// The key comparison of `gen_hash_probe` for the entry in `x(entry)`
    /// whose stored digest matched — the x86-64 `gen_hash_probe_key_check`:
    /// a hit loads the value into x0 and jumps to `done`; a stored key that
    /// is not this key continues at `next`; a `key_eq` verdict of "not
    /// equal" goes to `miss`. `x(tmp)` is scratch.
    fn gen_hash_probe_key_check(
        &mut self,
        layout: &rubymap::EntriesLayout,
        key_eq: Option<u64>,
        entry: u32,
        tmp: u32,
        next: &DestLabel,
        miss: &DestLabel,
        done: &DestLabel,
    ) {
        let key_off = layout.key_offset as u32;
        let value_off = layout.value_offset as u32;
        match key_eq {
            None => {
                monoasm_arm64!(&mut self.jit,
                    // `Option<Value>` in `Value`'s NonZero niche: `Some(k)` is
                    // k's own bits, and a tombstone's `None` is the zero word,
                    // which no packed key equals.
                    ldr x(tmp), [x(entry), #(key_off)];
                    cmp x(tmp), x1;
                );
                self.jit.bcond_label(monoasm::Cond::Ne, next);
                monoasm_arm64!(&mut self.jit,
                    ldr x0, [x(entry), #(value_off)];
                );
                self.jit.b_label(done);
            }
            Some(key_eq) => {
                let hit = self.jit.label();
                monoasm_arm64!(&mut self.jit,
                    ldr x(tmp), [x(entry), #(key_off)];
                );
                self.jit.cbz_label(monoasm::GReg(tmp), next); // a tombstone
                monoasm_arm64!(&mut self.jit,
                    cmp x(tmp), x1;                 // the stored object itself
                );
                self.jit.bcond_label(monoasm::Cond::Eq, &hit);
                monoasm_arm64!(&mut self.jit,
                    stp x1, x2, [sp, #(-16)]!;
                    stp x(entry), x30, [sp, #(-16)]!;
                    mov x0, x(tmp);                 // (x1 = key already)
                    mov x9, (key_eq);
                    blr x9;
                    ldp x(entry), x30, [sp], #(16);
                    ldp x1, x2, [sp], #(16);
                );
                self.jit.cbz_label(monoasm::GReg(0), miss);
                monoasm_arm64!(&mut self.jit,
                hit:
                    ldr x0, [x(entry), #(value_off)];
                );
                self.jit.b_label(done);
            }
        }
    }

    /// `Hash#__key_at` / `#__value_at`: hash in Rdx (x2), fixnum index in Rcx
    /// (x1), result Value in Rax (x0). aarch64 twin of the x86
    /// `gen_hash_entry_at`.
    ///
    /// Total by construction — a negative or out-of-range index answers `nil`
    /// rather than trapping — so there is no generic fallback and no error edge.
    ///
    /// ### destroy
    /// - x0 (Rax), x1 (Rcx), x3 (Rsi), x4 (Rdi), x9
    pub(crate) fn gen_hash_entry_at(&mut self, want_key: bool, layout: rubymap::EntriesLayout) {
        let boxed = self.jit.label();
        let exit = self.jit.label();
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let boxed_rep = HASH_REP_BOXED as u32;
        let inline_field = (HASH_INLINE_PAIRS_OFFSET
            + if want_key {
                HASH_INLINE_KEY_OFFSET
            } else {
                HASH_INLINE_VALUE_OFFSET
            }) as u32;
        let stride = HASH_INLINE_PAIR_STRIDE as u64;
        let map_ptr = HASH_CONTENT_MAP_OFFSET as u32;
        let len_off = layout.len_offset as u32;
        let ptr_off = layout.ptr_offset as u32;
        let bucket_size = layout.bucket_size as u64;
        let bucket_field = (if want_key {
            layout.key_offset
        } else {
            layout.value_offset
        }) as u32;
        let key_field = layout.key_offset as u32;
        monoasm_arm64!(&mut self.jit,
            asr x1, x1, #(1);                 // untag the index
            mov x0, #(NIL_VALUE);             // nil unless a path below overwrites it
            cmp x1, #(0);
        );
        self.jit.bcond_label(monoasm::Cond::Lt, &exit); // negative -> nil
        monoasm_arm64!(&mut self.jit,
            ldrb w3, [x2, #(ty_flags)];
            mov x9, (HASH_REP_MASK as u64);
            and x3, x3, x9;                   // representation bits
            cmp x3, #(boxed_rep);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &boxed);
        // Inline: the representation bits double as the length.
        monoasm_arm64!(&mut self.jit,
            cmp x3, x1;                       // len vs idx
        );
        self.jit.bcond_label(monoasm::Cond::Ls, &exit); // len <= idx -> nil
        monoasm_arm64!(&mut self.jit,
            mov x9, (stride);
            mul x1, x1, x9;
            add x1, x1, x2;
            ldr x0, [x1, #(inline_field)];
            b exit;
        boxed:
            ldr x4, [x2, #(map_ptr)];
            ldr x9, [x4, #(len_off)];
            cmp x9, x1;                       // len vs idx
        );
        self.jit.bcond_label(monoasm::Cond::Ls, &exit);
        monoasm_arm64!(&mut self.jit,
            mov x9, (bucket_size);
            mul x1, x1, x9;
            ldr x9, [x4, #(ptr_off)];
            add x1, x1, x9;
            // A tombstoned entry answers nil like an out-of-range index —
            // user code may probe any position directly. The boxed maps are
            // keyed by `Option<Value>`, whose `None` sits in `Value`'s
            // `NonZeroU64` niche: a dead key is the all-zero word.
            ldr x3, [x1, #(key_field)];
            cmp x3, #(0);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            ldr x0, [x1, #(bucket_field)];
        exit:
        );
    }

    /// `Hash#__live_at`: hash in Rdx (x2), fixnum index in Rcx (x1), Ruby
    /// bool in Rax (x0) — `true` iff the position is in range and the entry
    /// is not a tombstone. aarch64 twin of the x86 `gen_hash_live_at`.
    /// Total by construction, like `__key_at`.
    ///
    /// ### destroy
    /// - x0 (Rax), x1 (Rcx), x3 (Rsi), x4 (Rdi), x9
    pub(crate) fn gen_hash_live_at(&mut self, layout: rubymap::EntriesLayout) {
        let boxed = self.jit.label();
        let dead = self.jit.label();
        let live = self.jit.label();
        let exit = self.jit.label();
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let boxed_rep = HASH_REP_BOXED as u32;
        let map_ptr = HASH_CONTENT_MAP_OFFSET as u32;
        let len_off = layout.len_offset as u32;
        let ptr_off = layout.ptr_offset as u32;
        let bucket_size = layout.bucket_size as u64;
        let key_off = layout.key_offset as u32;
        monoasm_arm64!(&mut self.jit,
            asr x1, x1, #(1);                 // untag the index
            cmp x1, #(0);
        );
        self.jit.bcond_label(monoasm::Cond::Lt, &dead); // negative -> false
        monoasm_arm64!(&mut self.jit,
            ldrb w3, [x2, #(ty_flags)];
            mov x9, (HASH_REP_MASK as u64);
            and x3, x3, x9;                   // representation bits
            cmp x3, #(boxed_rep);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &boxed);
        // Inline: the representation bits double as the length, and an
        // inline hash never holds a tombstone — in range means live.
        monoasm_arm64!(&mut self.jit,
            cmp x3, x1;                       // len vs idx
        );
        self.jit.bcond_label(monoasm::Cond::Hi, &live); // len > idx -> live
        monoasm_arm64!(&mut self.jit,
            b dead;
        boxed:
            ldr x4, [x2, #(map_ptr)];
            ldr x9, [x4, #(len_off)];
            cmp x9, x1;                       // len vs idx
        );
        self.jit.bcond_label(monoasm::Cond::Ls, &dead);
        monoasm_arm64!(&mut self.jit,
            mov x9, (bucket_size);
            mul x1, x1, x9;
            ldr x9, [x4, #(ptr_off)];
            add x1, x1, x9;
            ldr x3, [x1, #(key_off)];
            cmp x3, #(0);                 // None (dead) is the zero word
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &dead);
        self.jit.bind_label(live);
        monoasm_arm64!(&mut self.jit,
            mov x0, #(TRUE_VALUE as u32);
            b exit;
        dead:
            mov x0, #(FALSE_VALUE as u32);
        exit:
        );
    }

    /// Inlined `Class#allocate`: `alloc_func(class_id, globals)`. The class id
    /// (a u32) and the resolved allocator pointer are embedded as constants;
    /// arg0 = class_id, arg1 = globals (GLOBALS/x20). Result Value in Rax (x0).
    /// FP pool saved by the surrounding fpr_save.
    ///
    /// With an `inline` payload the whole allocation is emitted here
    /// instead: pop a cell (`emit_alloc_cell`) and write exactly what the
    /// stock allocator would have produced. The runtime call is kept as the
    /// fallback for the page-boundary cases.
    pub(crate) fn emit_class_allocate(
        &mut self,
        class_id: u32,
        alloc_func: u64,
        inline: Option<InlineAlloc>,
        using_fpr: UsingFpr,
    ) {
        let Some(inline) = inline.filter(|_| !self.alloc_free_head_addr.is_null()) else {
            self.class_allocate_call(class_id, alloc_func, using_fpr);
            return;
        };
        let rax = GP::Rax.a64().0; // x0 (result)
        let slow = self.jit.label();
        let cont = self.jit.label();
        // 8-byte object header: flag=1 (live) | ty<<16 | class<<32.
        let ty = match inline {
            InlineAlloc::Object => ObjTy::OBJECT,
            InlineAlloc::Struct(_) => ObjTy::STRUCT,
        };
        let header: u64 = ((class_id as u64) << 32) | ((ty.get() as u64) << 16) | 1;
        self.emit_alloc_cell_inline(CellHeader::Imm(header), &slow);
        monoasm_arm64!(&mut self.jit,
            str xzr, [x(rax), #(RVALUE_OFFSET_VAR as u32)]; // var_table = None
        );
        match inline {
            // `ObjKind::object()` == `[None; OBJECT_INLINE_IVAR]` at the
            // head of the `kind` union (the same `RVALUE_OFFSET_KIND +
            // ivarid * 8` addressing the ivar emitters use), and `None`
            // for `Option<Value>` is a zero word. Zeroed a pair at a time.
            InlineAlloc::Object => {
                let mut k = 0;
                while k + 1 < OBJECT_INLINE_IVAR {
                    let off = RVALUE_OFFSET_KIND as i32 + (k as i32) * 8;
                    monoasm_arm64!(&mut self.jit,
                        stp xzr, xzr, [x(rax), #(off)];
                    );
                    k += 2;
                }
                if k < OBJECT_INLINE_IVAR {
                    let off = RVALUE_OFFSET_KIND as u32 + (k as u32) * 8;
                    monoasm_arm64!(&mut self.jit,
                        str xzr, [x(rax), #(off)];
                    );
                }
            }
            // `StructInner::new(len)` == a `SmallVec` holding `len` nils:
            // the smallvec's capacity field doubles as the inline length,
            // and slots past `len` stay untouched, exactly as in Rust.
            InlineAlloc::Struct(len) => {
                monoasm_arm64!(&mut self.jit,
                    mov x12, (len as u64);
                    str x12, [x(rax), #(RVALUE_OFFSET_ARY_CAPA as u32)];
                    mov x12, (NIL_VALUE);
                );
                let mut k = 0;
                while k + 1 < len {
                    let off = RVALUE_OFFSET_INLINE as i32 + (k as i32) * 8;
                    monoasm_arm64!(&mut self.jit,
                        stp x12, x12, [x(rax), #(off)];
                    );
                    k += 2;
                }
                if k < len {
                    let off = RVALUE_OFFSET_INLINE as u32 + (k as u32) * 8;
                    monoasm_arm64!(&mut self.jit,
                        str x12, [x(rax), #(off)];
                    );
                }
            }
        }
        monoasm_arm64!(&mut self.jit, b cont;);
        self.jit.bind_label(slow);
        self.class_allocate_call(class_id, alloc_func, using_fpr);
        self.jit.bind_label(cont);
    }

    /// `alloc_func(class_id, globals)` → x0. Only this call clobbers the
    /// float pool, so the live fprs are saved around it alone: the inline
    /// fast path touches no FP register.
    fn class_allocate_call(&mut self, class_id: u32, alloc_func: u64, using_fpr: UsingFpr) {
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, (class_id as u64); // class_id -> arg0 (low 32 bits read)
            mov x1, x20;               // globals -> arg1
            mov x9, (alloc_func);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// Inlined `Array#concat` with one Array argument:
    /// `ary_concat1(recv, arg)`. recv (Rdi/x4) -> arg0, arg (Rsi/x3) ->
    /// arg1. Result Value in Rax (x0).
    pub(crate) fn emit_array_concat1(&mut self, f: u64) {
        let rdi = GP::Rdi.a64().0; // x4
        let rsi = GP::Rsi.a64().0; // x3
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);       // recv -> arg0
            mov x1, x(rsi);       // arg -> arg1
            mov x9, (f);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        );
    }

    /// Call f(recv, globals) with the receiver in Rdi and the result in Rax.
    /// The caller saves live floating-point registers.
    pub(crate) fn emit_call_recv_globals(&mut self, f: u64) {
        let rdi = GP::Rdi.a64().0; // x4
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);       // recv -> arg0
            mov x1, x20;          // globals -> arg1
            mov x9, (f);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        );
    }

    /// `Array#[]=` slice form, `recv[start, len] = val`. aarch64 twin of x86
    /// `emit_array_slice_assign`; see there for which shape is inlined and
    /// why. Cold blocks stay on this page (aarch64 b/b.cond cannot reach
    /// monoasm's second page).
    ///
    /// ### in
    /// - Rdi (x4): receiver: Array (class- and frozen-guarded)
    /// - Rsi (x3): start: Fixnum (tagged)
    /// - Rdx (x2): val: Value
    ///
    /// ### out
    /// - Rax (x0): non-null on success (the caller's `handle_error` checks it)
    ///
    pub(crate) fn emit_array_slice_assign(&mut self, f: u64, len: usize) {
        let rdi = GP::Rdi.a64().0; // x4  receiver
        let rsi = GP::Rsi.a64().0; // x3  start
        let rdx = GP::Rdx.a64().0; // x2  val
        let slow = self.jit.label();
        let src_heap = self.jit.label();
        let src_ready = self.jit.label();
        let dst_heap = self.jit.label();
        let dst_ready = self.jit.label();
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            asr x(rsi), x(rsi), #(1u32);       // untag start
            tbnz x(rsi), #(63), slow;          // negative: let the callee wrap it
            // A self-assignment would copy a buffer over itself; hand it to
            // the callee, which snapshots the source first.
            cmp x(rdi), x(rdx);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &slow);
        monoasm_arm64!(&mut self.jit,
            // `val` must be an Array...
            mov x9, (0b111);
            and x9, x(rdx), x9;
            cbnz x9, slow;
            ldrb w9, [x(rdx), #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::ARRAY.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &slow);
        monoasm_arm64!(&mut self.jit,
            // ...of exactly `len` elements. x11 <- its data.
            ldr x9, [x(rdx), #(RVALUE_OFFSET_ARY_CAPA as u32)];
            cmp x9, #(ARRAY_INLINE_CAPA as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Gt, &src_heap);
        monoasm_arm64!(&mut self.jit,
            cmp x9, #(len as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &slow);
        monoasm_arm64!(&mut self.jit,
            add x11, x(rdx), #(RVALUE_OFFSET_INLINE as u32);
        );
        self.jit.bind_label(src_ready.clone());
        monoasm_arm64!(&mut self.jit,
            // x9 <- the receiver's length, x12 <- its data.
            ldr x9, [x(rdi), #(RVALUE_OFFSET_ARY_CAPA as u32)];
            cmp x9, #(ARRAY_INLINE_CAPA as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Gt, &dst_heap);
        monoasm_arm64!(&mut self.jit,
            add x12, x(rdi), #(RVALUE_OFFSET_INLINE as u32);
        );
        self.jit.bind_label(dst_ready.clone());
        monoasm_arm64!(&mut self.jit,
            // The replaced run must lie inside the receiver.
            add x10, x(rsi), #(len as u32);
            cmp x10, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Gt, &slow);
        monoasm_arm64!(&mut self.jit,
            add x12, x12, x(rsi), lsl #3;      // &recv[start]
        );
        for i in 0..len {
            let disp = (i * 8) as u32;
            monoasm_arm64!(&mut self.jit,
                ldr x9, [x11, #(disp)];
                str x9, [x12, #(disp)];
            );
        }
        // Several children stored at once: remember the receiver wholesale.
        self.emit_write_barrier_bulk(GP::Rdi);
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdx);                    // `[]=` evaluates to the value
            b exit;
        );
        self.jit.bind_label(src_heap);
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x(rdx), #(RVALUE_OFFSET_HEAP_LEN as u32)];
            cmp x10, #(len as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &slow);
        monoasm_arm64!(&mut self.jit,
            ldr x11, [x(rdx), #(RVALUE_OFFSET_HEAP_PTR as u32)];
            b src_ready;
        );
        self.jit.bind_label(dst_heap);
        // A shared view is not written in place (see `array_index_assign`).
        monoasm_arm64!(&mut self.jit,
            mov x10, (ARRAY_SHARED_TAG as u64);
            cmp x9, x10;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &slow);
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x(rdi), #(RVALUE_OFFSET_HEAP_LEN as u32)];
            ldr x12, [x(rdi), #(RVALUE_OFFSET_HEAP_PTR as u32)];
            b dst_ready;
        );
        self.jit.bind_label(slow);
        // set_array_slice_pure(base, start, len, val, vm, globals). Source regs at
        // entry: base=x4, start=x3, val=x2. Reorder into the C ABI args
        // without clobbering a still-needed source.
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);       // base  -> arg0  (x4 free after this)
            mov x1, x(rsi);       // start -> arg1  (x3 free after this)
            mov x3, x(rdx);       // val   -> arg3  (x2 free after this)
            mov x2, (len as u64); // len   -> arg2
            mov x4, x19;          // vm      -> arg4
            mov x5, x20;          // globals -> arg5
            mov x9, (f);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        );
        self.jit.bind_label(exit);
    }

    /// `Array#<<` — append, with the no-grow case emitted inline. aarch64
    /// twin of x86 `emit_array_shl`; see there for why the receiver's
    /// `SmallVec` residency decides which pair of fields holds the length.
    /// Cold blocks are laid out inline rather than on page 1 (aarch64
    /// b/b.cond cannot reach it — see `gen_array_index`).
    ///
    /// ### in
    /// - Rdi (x4): receiver: Array
    /// - Rsi (x3): value: Value
    ///
    /// ### out
    /// - Rax (x0): receiver: Array (`<<` returns self)
    ///
    /// `wb`: as in x86 `emit_array_shl`.
    ///
    pub(crate) fn emit_array_shl(&mut self, f: u64, wb: bool) {
        let rdi = GP::Rdi.a64().0; // x4
        let rsi = GP::Rsi.a64().0; // x3
        let heap = self.jit.label();
        let grow = self.jit.label();
        let stored = self.jit.label();
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldr x0, [x(rdi), #(RVALUE_OFFSET_ARY_CAPA as u32)];
            cmp x0, #(ARRAY_INLINE_CAPA as u32);
            b.gt heap;
            // Inline buffer: x0 is the length, ARRAY_INLINE_CAPA the capacity.
            b.eq grow;
            add x9, x(rdi), x0, lsl #3;
            str x(rsi), [x9, #(RVALUE_OFFSET_INLINE as u32)];
            add x0, x0, #(1);
            str x0, [x(rdi), #(RVALUE_OFFSET_ARY_CAPA as u32)];
            b stored;
        );
        self.jit.bind_label(heap);
        // A shared view (tag in the capacity slot) has no room of its own:
        // `f` copies it out of the root before appending.
        monoasm_arm64!(&mut self.jit,
            mov x9, (ARRAY_SHARED_TAG as u64);
            cmp x0, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &grow);
        monoasm_arm64!(&mut self.jit,
            // Spilled buffer: x0 is the capacity, the length lives beside
            // the pointer.
            ldr x10, [x(rdi), #(RVALUE_OFFSET_HEAP_LEN as u32)];
            cmp x10, x0;
            b.ge grow;
            ldr x11, [x(rdi), #(RVALUE_OFFSET_HEAP_PTR as u32)];
            add x9, x11, x10, lsl #3;
            str x(rsi), [x9];
            add x10, x10, #(1);
            str x10, [x(rdi), #(RVALUE_OFFSET_HEAP_LEN as u32)];
        );
        self.jit.bind_label(stored);
        // Write barrier: x4 (Rdi) = the array (parent), x3 (Rsi) = appended value.
        if wb {
            self.emit_write_barrier(GP::Rdi, GP::Rsi);
        }
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);
            b exit;
        );
        self.jit.bind_label(grow);
        // Buffer full: let `ary_shl` reallocate (and run its own barrier).
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);       // recv -> arg0
            mov x1, x(rsi);       // arg  -> arg1
            mov x9, (f);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        );
        self.jit.bind_label(exit);
    }

    /// `Integer#succ` / `#next`: fixnum in Rdi (x4); tagged `+1` is `+2` on the
    /// raw bits. Deopts on i63 overflow (interpreter returns a Bignum). aarch64
    /// twin of x86 `addq;jo`.

    /// String#+@ returns the receiver unless FROZEN or MUTATION_CHECK
    /// requires the builtin check. Rdi holds a guarded String, Rax the result.
    pub(crate) fn emit_string_uplus(&mut self, f: u64) {
        let rdi = GP::Rdi.a64().0;
        let done = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);
            ldrb w9, [x(rdi), #(RVALUE_OFFSET_FLAG as u32)];
            mov x10, (0b110);
            and x9, x9, x10;
            cbz x9, done;
            mov x9, (f);
            str x30, [sp, #-16]!;
            blr x9;
            ldr x30, [sp], #16;
        );
        self.jit.bind_label(done);
    }

    /// String#-@ and #dedup on a guarded String. FSTR_BIT implies frozen
    /// and is cleared on copies. A frozen string alone can still need interning.
    pub(crate) fn emit_string_uminus(&mut self, f: u64) {
        let rdi = GP::Rdi.a64().0;
        let ty_flags = (RVALUE_OFFSET_TY + 1) as u32;
        let bit = crate::value::rvalue::FSTR_BIT.trailing_zeros();
        let done = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(rdi);
            ldrb w9, [x(rdi), #(ty_flags)];
            tbnz x9, #(bit), done;
        );
        self.emit_call_recv_globals(f);
        self.jit.bind_label(done);
    }

    /// `String#getbyte`: receiver String in Rdi (x4), fixnum index in Rsi (x3) →
    /// Rax (x0) = byte tagged as a fixnum, or nil when the (negative-adjusted)
    /// index is out of range. aarch64 twin of x86 `emit_string_getbyte`
    /// (`cmovgt` → `csel`, `jae` → `b.ls` on the swapped operands; `ldrb`/`strb`
    /// have no register-offset form here so the address is materialised first).
    ///
    /// ### destroy
    /// - x0 (Rax), x1 (Rcx), x2 (Rdx), x3 (Rsi), x9
    pub(crate) fn emit_string_getbyte(&mut self) {
        let exit = self.jit.label();
        // x4=recv(Rdi), x3=index(Rsi), x0=result(Rax), x1=data ptr(Rcx),
        // x2=tmp(Rdx), x9=scratch
        monoasm_arm64!(&mut self.jit,
            asr x3, x3, #(1);                                // untag index
            // len -> x0 (inline capa vs heap_len select)
            ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
            ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            cmp x0, #(STRING_INLINE_CAP as u32);
            csel x0, x9, x0, gt;                             // capa>cap -> heap_len
            // data ptr -> x1 (flags from the cmp above still live)
            add x1, x4, #(RVALUE_OFFSET_INLINE as u32);
            ldr x9, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            csel x1, x9, x1, gt;                             // capa>cap -> heap_ptr
            // negative index counts back from the end
            add x2, x3, x0;                                  // idx + len
            cmp x3, #(0);
            csel x3, x2, x3, lt;                             // idx<0 -> idx+len
            // unsigned bound check (also catches a still-negative index)
            cmp x0, x3;                                      // len vs idx
            mov x0, #(NIL_VALUE);
        );
        self.jit.bcond_label(monoasm::Cond::Ls, &exit); // len<=idx (unsigned) -> nil
        monoasm_arm64!(&mut self.jit,
            add x1, x1, x3;                                  // &data[idx]
            ldrb w0, [x1];
            lsl x0, x0, #(1);
            add x0, x0, #(1);
        );
        self.jit.bind_label(exit);
    }

    /// `String#setbyte`: receiver String in Rdi (x4), fixnum index in Rsi (x3),
    /// fixnum byte value in Rdx (x2). Deopts when the receiver is frozen or
    /// chilled, or the index is out of range (the interpreter raises / warns
    /// there). A shared (copy-on-write) receiver is detached in place via
    /// `runtime::str_detach` and retried — NOT deopted: `s = lit.dup;
    /// s.setbyte(..)` makes the shared miss chronic, and with side-exit
    /// escalation unconditional each deopt walks and converts the whole
    /// caller chain (the ruby-xor regression). Keeps the cached code-range
    /// classification consistent with `RStringInner::set_byte`. aarch64 twin
    /// of x86 `emit_string_setbyte`.
    ///
    /// ### destroy
    /// - x0 (Rax), x1 (Rcx), x3 (Rsi), x9
    pub(crate) fn emit_string_setbyte(&mut self, deopt: &DestLabel) {
        let exit = self.jit.label();
        let set_unknown = self.jit.label();
        let reload = self.jit.label();
        let shared = self.jit.label();
        let done = self.jit.label();
        let deopt = deopt.clone();
        // frozen (0b010) or chilled (0b100) -> deopt
        monoasm_arm64!(&mut self.jit,
            ldrh w0, [x4, #(RVALUE_OFFSET_FLAG as u32)];
            mov x9, (0b110u64);
            tst x0, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &deopt);
        monoasm_arm64!(&mut self.jit,
            asr x3, x3, #(1);                                // untag index
            asr x2, x2, #(1);                                // untag byte value
        reload:
            ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)]; // capa / shared tag
            // shared (copy-on-write) buffer -> detach out of line and retry
            mov x9, (crate::rvalue::STRING_SHARED_TAG as u64);
            cmp x0, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &shared);
        monoasm_arm64!(&mut self.jit,
            // len -> x0, data ptr -> x1 (inline vs heap select)
            ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            cmp x0, #(STRING_INLINE_CAP as u32);
            csel x0, x9, x0, gt;
            add x1, x4, #(RVALUE_OFFSET_INLINE as u32);
            ldr x9, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            csel x1, x9, x1, gt;
            // negative index counts back from the end
            add x9, x3, x0;                                  // idx + len
            cmp x3, #(0);
            csel x3, x9, x3, lt;                             // idx<0 -> idx+len
            // out of range (unsigned, covers still-negative) -> deopt
            cmp x0, x3;                                      // len vs idx
        );
        self.jit.bcond_label(monoasm::Cond::Ls, &deopt); // len<=idx (unsigned)
        monoasm_arm64!(&mut self.jit,
            add x1, x1, x3;                                  // &data[idx]
            strb w2, [x1];
            // code range cache: poking an ASCII byte into a SevenBit string
            // keeps SevenBit; anything else degrades to Unknown.
            ldrb w9, [x4, #(crate::rvalue::STRING_CR_OFFSET as u32)];
            cmp x9, #(crate::rvalue::CodeRange::SevenBit as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &set_unknown);
        monoasm_arm64!(&mut self.jit,
            mov x9, (0x80u64);
            tst x2, x9;                                      // high bit set?
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit); // ASCII -> stays SevenBit
        self.jit.bind_label(set_unknown);
        monoasm_arm64!(&mut self.jit,
            mov x9, #(crate::rvalue::CodeRange::Unknown as u32);
            strb w9, [x4, #(crate::rvalue::STRING_CR_OFFSET as u32)];
        );
        self.jit.bind_label(exit);
        monoasm_arm64!(&mut self.jit,
            b done;
        );
        // Out-of-line detach-and-retry: `str_detach(recv)` copies the viewed
        // bytes into a fresh owned buffer (plain malloc, no Value allocation,
        // no GC). The caller-saved d2-d7 FP pool, x5-x8 GP pool and the live
        // temps x2 (byte) / x3 (idx) / x4 (recv) are saved around the call
        // (the save-frame shape mirrors `a64_call_recompile`).
        self.jit.bind_label(shared);
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(112);
            str d2, [sp, #(0)];
            str d3, [sp, #(8)];
            str d4, [sp, #(16)];
            str d5, [sp, #(24)];
            str d6, [sp, #(32)];
            str d7, [sp, #(40)];
            stp x2, x3, [sp, #(48)];
            stp x4, x5, [sp, #(64)];
            stp x6, x7, [sp, #(80)];
            str x8, [sp, #(96)];
            mov x0, x4;                   // recv
            str x30, [sp, #-16]!;
            mov x9, (crate::codegen::runtime::str_detach as *const () as u64);
            blr x9;
            ldr x30, [sp], #16;
            ldr d2, [sp, #(0)];
            ldr d3, [sp, #(8)];
            ldr d4, [sp, #(16)];
            ldr d5, [sp, #(24)];
            ldr d6, [sp, #(32)];
            ldr d7, [sp, #(40)];
            ldp x2, x3, [sp, #(48)];
            ldp x4, x5, [sp, #(64)];
            ldp x6, x7, [sp, #(80)];
            ldr x8, [sp, #(96)];
            add sp, sp, #(112);
            b reload;
        );
        self.jit.bind_label(done);
    }

    /// `Fiddle.___read` integer load: untag the pointer in Rdi (x4), deopt on
    /// NULL, load a `width`-byte value (sign/zero-extended per `signed`), tag
    /// the result as a fixnum in Rax (x0). aarch64 twin of x86
    /// `emit_fiddle_read_int`; signed byte/half loads sign-extend via lsl+asr
    /// since the macro has no `ldrsb`/`ldrsh`.
    pub(crate) fn emit_fiddle_read_int(&mut self, width: u8, signed: bool, deopt: &DestLabel) {
        let null = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            asr x4, x4, #(1);     // untag ptr (Rdi == x4)
            cbz x4, null;         // NULL -> deopt
        );
        match (width, signed) {
            (1, true) => monoasm_arm64!(&mut self.jit,
                ldrb w0, [x4]; lsl x0, x0, #(56); asr x0, x0, #(56);),
            (1, false) => monoasm_arm64!(&mut self.jit, ldrb w0, [x4];),
            (2, true) => monoasm_arm64!(&mut self.jit,
                ldrh w0, [x4]; lsl x0, x0, #(48); asr x0, x0, #(48);),
            (2, false) => monoasm_arm64!(&mut self.jit, ldrh w0, [x4];),
            (4, true) => monoasm_arm64!(&mut self.jit, ldrsw x0, [x4];),
            (4, false) => monoasm_arm64!(&mut self.jit, ldr w0, [x4];),
            (8, _) => monoasm_arm64!(&mut self.jit, ldr x0, [x4];),
            _ => unreachable!(),
        }
        // Tag as Fixnum: x0 = (x0 << 1) | 1. A 64-bit load may not fit in an
        // i63, so double it with a flag-setting add and deopt to the builtin
        // (which boxes it as a Bignum) when it overflows: V is set exactly
        // when a *signed* i64 does not fit, and for an *unsigned* u64 bit 62
        // must be clear too (N after the doubling).
        if width == 8 {
            monoasm_arm64!(&mut self.jit, adds x0, x0, x0;);
            self.jit.bcond_label(monoasm::Cond::Vs, deopt);
            if !signed {
                self.jit.bcond_label(monoasm::Cond::Mi, deopt);
            }
        } else {
            monoasm_arm64!(&mut self.jit, lsl x0, x0, #(1););
        }
        monoasm_arm64!(&mut self.jit, add x0, x0, #(1););
    }

    /// `Fiddle.___read` f64 load: untag the pointer in Rdi (x4), deopt on NULL,
    /// load the double into `fret`. aarch64 twin of x86 `emit_fiddle_read_f64`.
    pub(crate) fn emit_fiddle_read_f64(&mut self, fret: FPReg, deopt: &DestLabel, base: usize) {
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            asr x4, x4, #(1);
            cbz x4, deopt;
            ldr d0, [x4];
        );
        self.a64_d0_into_fpr(fret, base);
    }

    /// `Fiddle.___write` integer store: save the tagged pointer (the return
    /// value) in Rax (x0), untag the pointer in Rdi (x4), deopt on NULL, untag
    /// the value in Rsi (x3) and store its low `width` bytes. aarch64 twin of
    /// x86 `emit_fiddle_write_int`.
    pub(crate) fn emit_fiddle_write_int(
        &mut self,
        width: u8,
        signed: bool,
        check_range: bool,
        deopt: &DestLabel,
    ) {
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x4;           // rax = tagged ptr (return value)
            asr x4, x4, #(1);     // untag ptr
            cbz x4, deopt;        // NULL -> deopt
            asr x3, x3, #(1);     // untag value (Rsi == x3)
        );
        if check_range {
            // As in `emit_io_buffer_write_int`.
            let limit: u64 = if signed { 1 << 32 } else { (1 << 32) + (1 << 31) };
            monoasm_arm64!(&mut self.jit,
                mov x9, (1u64 << 31);
                add x9, x9, x3;
                mov x10, (limit);
                cmp x9, x10;
            );
            self.jit.bcond_label(monoasm::Cond::Hs, &deopt);
        }
        match width {
            1 => monoasm_arm64!(&mut self.jit, strb w3, [x4];),
            2 => monoasm_arm64!(&mut self.jit, strh w3, [x4];),
            4 => monoasm_arm64!(&mut self.jit, str w3, [x4];),
            8 => monoasm_arm64!(&mut self.jit, str x3, [x4];),
            _ => unreachable!(),
        }
    }

    /// The address of an inlined `IO::Buffer#get_value` / `#set_value`
    /// access — aarch64 twin of x86 `emit_io_buffer_addr`: receiver in Rdi
    /// (x4), tagged offset in Rsi (x3). Leaves `&bytes[offset]` in Rax (x0)
    /// and `offset + width` (untagged) in Rcx (x1); deopts when the buffer
    /// has no stable data pointer (for a write, also when read-only), when
    /// the offset is negative, or when the access runs past the end.
    fn emit_io_buffer_addr(&mut self, width: u8, write: bool, deopt: &DestLabel) {
        let ptr_off = if write {
            crate::rvalue::IOBUF_OFFSET_FAST_WPTR
        } else {
            crate::rvalue::IOBUF_OFFSET_FAST_PTR
        };
        let len_off = crate::rvalue::IOBUF_OFFSET_FAST_LEN;
        let d = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            ldr x4, [x4, #(RVALUE_OFFSET_KIND)];   // Box<IoBufferInner>
            ldr x0, [x4, #(ptr_off)];              // fast data pointer
            cbz x0, d;                              // none -> deopt
            asr x3, x3, #(1);                       // untag offset
            cmp x3, #(0);
        );
        self.jit.bcond_label(monoasm::Cond::Mi, deopt); // negative -> deopt
        monoasm_arm64!(&mut self.jit,
            add x1, x3, #(width as u32);
            ldr x9, [x4, #(len_off)];
            cmp x1, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Hi, deopt); // offset + width > len
        monoasm_arm64!(&mut self.jit, add x0, x0, x3;);
    }

    /// Inlined `IO::Buffer#get_value` for a little-endian integer type —
    /// aarch64 twin of x86 `emit_io_buffer_read_int`. Loads through the
    /// address from `emit_io_buffer_addr` and answers the Integer in x0; a
    /// 64-bit value that needs a Bignum is built out of line by `big(raw)`,
    /// with the caller-saved FP and GP pools and the live temps preserved
    /// (`big` is 0 for the narrower types, which are always fixnums).
    pub(crate) fn emit_io_buffer_read_int(
        &mut self,
        width: u8,
        signed: bool,
        big: u64,
        deopt: &DestLabel,
    ) {
        self.emit_io_buffer_addr(width, false, deopt);
        match (width, signed) {
            (1, true) => monoasm_arm64!(&mut self.jit,
                ldrb w0, [x0]; lsl x0, x0, #(56); asr x0, x0, #(56);),
            (1, false) => monoasm_arm64!(&mut self.jit, ldrb w0, [x0];),
            (2, true) => monoasm_arm64!(&mut self.jit,
                ldrh w0, [x0]; lsl x0, x0, #(48); asr x0, x0, #(48);),
            (2, false) => monoasm_arm64!(&mut self.jit, ldrh w0, [x0];),
            (4, true) => monoasm_arm64!(&mut self.jit, ldrsw x0, [x0];),
            (4, false) => monoasm_arm64!(&mut self.jit, ldr w0, [x0];),
            (8, _) => monoasm_arm64!(&mut self.jit, ldr x0, [x0];),
            _ => unreachable!(),
        }
        if width != 8 {
            monoasm_arm64!(&mut self.jit,
                lsl x0, x0, #(1);
                add x0, x0, #(1);
            );
            return;
        }
        let bignum = self.jit.label();
        let done = self.jit.label();
        // x1 (the end offset) is dead on a read: keep the raw bits there.
        monoasm_arm64!(&mut self.jit,
            mov x1, x0;
            adds x0, x0, x0;
        );
        self.jit.bcond_label(monoasm::Cond::Vs, &bignum);
        if !signed {
            self.jit.bcond_label(monoasm::Cond::Mi, &bignum);
        }
        monoasm_arm64!(&mut self.jit,
            add x0, x0, #(1);
            b done;
        );
        // In line rather than on the cold page: aarch64's b.cond cannot
        // reach it (see `emit_string_setbyte`). The save frame is that
        // function's, rounded up to keep sp 16-byte aligned.
        self.jit.bind_label(bignum);
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(128);
            str d2, [sp, #(0)];
            str d3, [sp, #(8)];
            str d4, [sp, #(16)];
            str d5, [sp, #(24)];
            str d6, [sp, #(32)];
            str d7, [sp, #(40)];
            stp x2, x3, [sp, #(48)];
            stp x4, x5, [sp, #(64)];
            stp x6, x7, [sp, #(80)];
            str x8, [sp, #(96)];
            mov x0, x1;
            str x30, [sp, #-16]!;
            mov x9, (big);
            blr x9;
            ldr x30, [sp], #16;
            ldr d2, [sp, #(0)];
            ldr d3, [sp, #(8)];
            ldr d4, [sp, #(16)];
            ldr d5, [sp, #(24)];
            ldr d6, [sp, #(32)];
            ldr d7, [sp, #(40)];
            ldp x2, x3, [sp, #(48)];
            ldp x4, x5, [sp, #(64)];
            ldp x6, x7, [sp, #(80)];
            ldr x8, [sp, #(96)];
            add sp, sp, #(128);
        );
        self.jit.bind_label(done);
    }

    /// Inlined `IO::Buffer#get_value(:f64, offset)` — aarch64 twin of x86
    /// `emit_io_buffer_read_f64`.
    pub(crate) fn emit_io_buffer_read_f64(&mut self, fret: FPReg, deopt: &DestLabel, base: usize) {
        self.emit_io_buffer_addr(8, false, deopt);
        monoasm_arm64!(&mut self.jit, ldr d0, [x0];);
        self.a64_d0_into_fpr(fret, base);
    }

    /// Inlined `IO::Buffer#set_value` for a little-endian integer type —
    /// aarch64 twin of x86 `emit_io_buffer_write_int`: the value is in Rdx
    /// (x2), a tagged fixnum unless `big` is non-zero (a 64-bit type whose
    /// value the JIT could not prove a fixnum), when a non-fixnum's bits
    /// come from `big(v)` out of line and its refusal deopts.
    /// Narrower-than-64-bit types deopt outside CRuby's `NUM2UINT` /
    /// `NUM2INT` window. Returns `offset + width` tagged in x0.
    pub(crate) fn emit_io_buffer_write_int(
        &mut self,
        width: u8,
        signed: bool,
        check_range: bool,
        big: u64,
        deopt: &DestLabel,
    ) {
        self.emit_io_buffer_addr(width, true, deopt);
        let bignum = self.jit.label();
        let store = self.jit.label();
        let done = self.jit.label();
        if big != 0 {
            monoasm_arm64!(&mut self.jit, tbz x2, #(0), bignum;);
        }
        monoasm_arm64!(&mut self.jit, asr x2, x2, #(1););
        if width < 8 && check_range {
            let limit: u64 = if signed { 1 << 32 } else { (1 << 32) + (1 << 31) };
            monoasm_arm64!(&mut self.jit,
                mov x9, (1u64 << 31);
                add x9, x9, x2;
                mov x10, (limit);
                cmp x9, x10;
            );
            self.jit.bcond_label(monoasm::Cond::Hs, deopt);
        }
        self.jit.bind_label(store.clone());
        match width {
            1 => monoasm_arm64!(&mut self.jit, strb w2, [x0];),
            2 => monoasm_arm64!(&mut self.jit, strh w2, [x0];),
            4 => monoasm_arm64!(&mut self.jit, str w2, [x0];),
            8 => monoasm_arm64!(&mut self.jit, str x2, [x0];),
            _ => unreachable!(),
        }
        monoasm_arm64!(&mut self.jit,
            add x0, x1, x1;
            add x0, x0, #(1);
        );
        if big != 0 {
            monoasm_arm64!(&mut self.jit, b done;);
            // Out of line, in line (see the read): the helper answers the
            // bits in x0 and the verdict in x1; x0 (the address) and x1
            // (the end offset) are saved with the pools.
            self.jit.bind_label(bignum);
            monoasm_arm64!(&mut self.jit,
                sub sp, sp, #(128);
                str d2, [sp, #(0)];
                str d3, [sp, #(8)];
                str d4, [sp, #(16)];
                str d5, [sp, #(24)];
                str d6, [sp, #(32)];
                str d7, [sp, #(40)];
                stp x0, x1, [sp, #(48)];
                stp x4, x5, [sp, #(64)];
                stp x6, x7, [sp, #(80)];
                str x8, [sp, #(96)];
                mov x0, x2;
                str x30, [sp, #-16]!;
                mov x9, (big);
                blr x9;
                ldr x30, [sp], #16;
                mov x2, x0;
                mov x9, x1;
                ldr d2, [sp, #(0)];
                ldr d3, [sp, #(8)];
                ldr d4, [sp, #(16)];
                ldr d5, [sp, #(24)];
                ldr d6, [sp, #(32)];
                ldr d7, [sp, #(40)];
                ldp x0, x1, [sp, #(48)];
                ldp x4, x5, [sp, #(64)];
                ldp x6, x7, [sp, #(80)];
                ldr x8, [sp, #(96)];
                add sp, sp, #(128);
            );
            let d = deopt.clone();
            monoasm_arm64!(&mut self.jit,
                cbz x9, d;
                b store;
            );
            self.jit.bind_label(done);
        }
    }

    /// Inlined `IO::Buffer#set_value(:f64, offset, value)` — aarch64 twin
    /// of x86 `emit_io_buffer_write_f64`.
    pub(crate) fn emit_io_buffer_write_f64(&mut self, xsrc: FPReg, deopt: &DestLabel, base: usize) {
        self.a64_fpr_into_d0(xsrc, base);
        self.emit_io_buffer_addr(8, true, deopt);
        monoasm_arm64!(&mut self.jit,
            str d0, [x0];
            add x0, x1, x1;
            add x0, x0, #(1);
        );
    }

    /// `Fiddle.___write` f64 store: load the source double into d0, save the
    /// tagged pointer in Rax (x0), untag the pointer in Rdi (x4), deopt on NULL,
    /// store the double. aarch64 twin of x86 `emit_fiddle_write_f64`.
    pub(crate) fn emit_fiddle_write_f64(&mut self, xsrc: FPReg, deopt: &DestLabel, base: usize) {
        let deopt = deopt.clone();
        self.a64_fpr_into_d0(xsrc, base);
        monoasm_arm64!(&mut self.jit,
            mov x0, x4;           // rax = tagged ptr (return value)
            asr x4, x4, #(1);     // untag ptr
            cbz x4, deopt;        // NULL -> deopt
            str d0, [x4];
        );
    }
}
