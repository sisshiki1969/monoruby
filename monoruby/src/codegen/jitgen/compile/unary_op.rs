use crate::bytecodegen::UnOpK;
use crate::executor::inline::InlineFuncInfo;

use super::*;

impl<'a> JitContext<'a> {
    ///
    /// Attempt guard-free inline emission of `recv_class#op` at this unary
    /// operator site through the registered unary inline generator — the
    /// unary mirror of
    /// [`fire_binary_inline`](Self::fire_binary_inline).
    ///
    /// Returns `false` when the method doesn't resolve, has no unary
    /// generator, the basic-op license is gone (redefinition / refinement in
    /// scope), or the generator declined; the caller then takes the ordinary
    /// method call. **No class-version guard and no receiver-slot guard** are
    /// emitted: soundness comes from the recorded bop_dep (a redefinition
    /// evicts every dependent body via `set_bop_redefine`) plus the fact that
    /// the generator is found by the *resolved* FuncId — a receiver class
    /// whose `-@` / `~` / `+@` resolves anywhere else has no generator and
    /// falls back. The operand guard is the generator's own responsibility
    /// (`load_fixnum` / the float-load discipline).
    ///
    fn fire_unary_inline(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        op: IdentId,
        recv: SlotId,
        recv_class: CachedClass,
        callid: CallSiteId,
    ) -> bool {
        let Some((fid, _visibility)) = self.resolve_basic_op(recv_class, op) else {
            return false;
        };
        let Some(InlineFuncInfo::InlineGenUnary(f)) = self.store.inline_info.get_inline(fid) else {
            return false;
        };
        if !self.basic_op_assumable(recv_class, op) {
            return false;
        }
        debug_assert_eq!(self.store[callid].recv, recv);
        debug_assert_eq!(self.store[callid].pos_num, 0);
        debug_assert!(self.store[callid].block_fid.is_none());
        if self.inline_asm_unary(state, ir, f, callid, recv_class) {
            self.record_bop_dep(recv_class, op);
            true
        } else {
            false
        }
    }

    ///
    /// `TraceIr::UnOp` — `-x` / `+x` / `~x` / `!x`.
    ///
    /// The unary mirror of [`binary_op`](Self::binary_op): resolve the
    /// receiver class (abstract state first, inline cache second), try the
    /// registered unary generator guard-free, and fall back to the ordinary
    /// method call. `!` has no generator, so it always takes the call.
    ///
    pub(super) fn unary_op(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        kind: UnOpK,
        dst: SlotId,
        src: SlotId,
        ic: Option<CachedClass>,
        polymorphic: bool,
        bc_pos: BcIndex,
    ) -> JitResult<CompileResult> {
        let callid = self.store.get_callsite_id(self.iseq_id(), bc_pos).unwrap();
        let known = state.class(src);
        // A proven class wins over observations from other executions.
        // Otherwise try the same receiver dispatch as an explicit send
        // before specializing to the last class in the bytecode cache.
        // Internal builtins resolve basic operators against the bootstrap
        // definitions, whereas PIC arms resolve the live method table.
        let try_pic = known.is_none() && !self.in_internal_builtin();
        if try_pic && polymorphic && self.compile_pic_call(state, ir, callid)? {
            return Ok(CompileResult::Continue);
        }
        let Some(recv_class) = known.map(CachedClass::from_class).or(ic) else {
            return Ok(CompileResult::Recompile(RecompileReason::NotCached));
        };
        // The unary paths are not (yet) representation-aware: normalize the
        // profile's Bignum tag back to `Integer` so a Bignum-profiled site
        // compiles exactly as it did before the binop ICs learned to
        // distinguish the representations.
        let recv_class = if recv_class.is(BIGNUM_CLASS) {
            CachedClass::INTEGER
        } else {
            recv_class
        };
        // Let a site compiled before its second class appeared learn a PIC.
        // The POLY gate keeps arithmetic overflow alone from triggering a
        // rebuild. Once a PIC was tried and declined, keep plain exits.
        if try_pic
            && !polymorphic
            && let Some(target) = self.recv_miss_recompile_target()
        {
            ir.recompile_deopts(RecompileReason::BecamePolymorphic, target);
        }
        let inlined = self.fire_unary_inline(state, ir, kind.into(), src, recv_class, callid);
        ir.end_deopt_recompile();
        if inlined {
            // ④-b: the Integer/Float inline unaries are pure arithmetic
            // (guards exit the trace) — the unfrozen-slot proofs survive.
            if recv_class == CachedClass::INTEGER || recv_class == CachedClass::FLOAT {
                self.restore_unfrozen(Some(dst));
            }
            return Ok(CompileResult::Continue);
        }
        self.call_unary_method(state, ir, src, recv_class, kind, callid)
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn unary_plus_shared_target() {
        run_test_once(
            r#"
            def first_int(x) = +x
            def first_float(x) = +x
            def mixed(x) = +x
            values = [1, -0.0, 1 << 70, Rational(2, 3), Complex(1, 2)]
            ok = true
            500.times do |i|
              x = values[i % values.size]
              a, b = i.even? ? [1, -0.0] : [-0.0, 1]
              ok &&= first_int(a).equal?(a) && first_float(b).equal?(b) && mixed(x).equal?(x)
            end
            [ok, first_int(-0.0).to_s, 1.method(:+@).owner.name, 1.5.method(:+@).owner.name]
            "#,
        );
    }

    #[test]
    fn unary_plus_inherited_redefinition() {
        run_test_once(
            r#"
            def pos(x) = +x
            values = [1, 1.5]
            res = []
            500.times { |i| res << pos(values[i & 1]) }
            class Numeric
              def +@ = :changed
            end
            [res.uniq, pos(2), pos(2.5)]
            "#,
        );
    }

    #[test]
    fn unary_pic_mixed_receivers() {
        run_test_once(
            r#"
            class Token
              def -@ = :minus
              def +@ = :plus
              def ~ = :invert
              def ! = :not
            end
            def signs(x) = [-x, +x, !x]
            def invert(x) = ~x
            token = Token.new
            values = [1, 1.5, "abc", token, -(1 << 62), 1 << 70]
            bits = [1, token, 1 << 70]
            result = []
            600.times do |i|
              result << [signs(values[i % 6]), invert(bits[i % 3])]
            end
            result.uniq
            "#,
        );
    }

    #[test]
    fn unary_pic_after_monomorphic_warmup() {
        run_test_once(
            r#"
            def neg_i(x) = -x
            def neg_f(x) = -x
            def neg_big(x) = -x
            300.times { neg_i(1); neg_f(1.5); neg_big(1) }
            result = []
            400.times do |i|
              a, b = i.even? ? [1, 1.5] : [1.5, 1]
              result << [neg_i(a), neg_f(b), neg_big(i.even? ? 1 : 1 << 70)]
            end
            [result.uniq, neg_i(-(1 << 62)), neg_f(-0.0).to_s]
            "#,
        );
    }

    #[test]
    fn unary_pic_refinement() {
        run_test_once(
            r#"
            module Signs
              refine Integer do
                def -@ = :refined
              end
            end
            def normal(x) = -x
            using Signs
            def local(x) = -x
            result = []
            400.times do |i|
              x = i.even? ? 2 : 2.5
              result << [normal(x), local(x)]
            end
            result.uniq
            "#,
        );
    }

    #[test]
    fn unary_pic_redefinition() {
        run_test_once(
            r#"
            def negate(x) = -x
            result = []
            300.times { |i| result << negate(i.even? ? 2 : 2.5) }
            class Float
              def -@ = :changed
            end
            [result.uniq, negate(2.5), negate(2)]
            "#,
        );
    }

    #[test]
    fn unop_constant_folds() {
        // Regression: `y = +x` on a state-known fixnum used to leave `dst`
        // undefined once the method was JIT-compiled, so `y` kept its
        // previous value. Every fold path must define the destination.
        run_test_with_prelude(
            r##"
            drive
        "##,
            r##"
            def drive
              res = []
              j = 0
              while j < 30
                x = 5
                f = 2.5
                y = 99
                y = +x
                res << y
                z = 99
                z = +f
                res << z
                res << -x
                res << ~x
                res << -f
                j = j + 1
              end
              res
            end
        "##,
        );
    }

    #[test]
    fn unop_variable_operands() {
        // The register / xmm paths (operand not a compile-time constant),
        // including the fixnum-overflow deopt of `-@` at FIXNUM_MIN.
        run_test_with_prelude(
            r##"
            drive
        "##,
            r##"
            def u(a, b)
              [-a, +a, ~a, -b, +b]
            end
            def drive
              res = []
              j = 0
              while j < 30
                res << u(7, 1.5)
                res << u(-3, -0.25)
                res << u(-4611686018427387904, 0.0)
                j = j + 1
              end
              res
            end
        "##,
        );
    }

    #[test]
    fn unop_explicit_send_parity() {
        // The explicit-send spelling fires the same generators through
        // compile_method_call.
        run_test_with_prelude(
            r##"
            drive
        "##,
            r##"
            def drive
              res = []
              j = 0
              while j < 30
                res << 7.-@
                res << 7.+@
                res << 7.~
                res << 1.5.-@
                res << 1.5.+@
                j = j + 1
              end
              res
            end
        "##,
        );
    }

    #[test]
    fn unop_redefinition_evicts() {
        // The generator is found by the *resolved* FuncId and the body
        // records a bop_dep, so a post-warmup redefinition both evicts the
        // compiled body and stops the site from re-inlining.
        run_test_once(
            r##"
            def n(x) = -x
            a = []
            40.times { a << n(3) }
            class Integer
              def -@ = :redefined
            end
            a << n(3)
            a
        "##,
        );
    }

    #[test]
    fn unop_non_numeric_receiver() {
        // A receiver whose unary operator resolves elsewhere (String#+@ /
        // a user-defined `-@`) has no generator on the resolved FuncId, so
        // the site takes the ordinary call.
        run_test_with_prelude(
            r##"
            drive
        "##,
            r##"
            class Neg
              def -@ = :neg
              def +@ = :pos
            end
            def drive
              res = []
              n = Neg.new
              s = +"abc"
              j = 0
              while j < 30
                res << -n
                res << +n
                res << (+s).frozen?
                j = j + 1
              end
              res
            end
        "##,
        );
    }
}
