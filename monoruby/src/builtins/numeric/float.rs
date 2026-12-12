use num::{BigInt, FromPrimitive, ToPrimitive};

use super::*;
use crate::ast::CmpKind;
use crate::bytecodegen::{BinOpK, UnOpK};
use crate::executor::Visibility;
use jitgen::trace_ir::{FBinOpInfo, FOpClass};
use jitgen::{AbstractState, BinaryInlineOutcome, JitContext};
use crate::codegen::jitgen::deopt_log::DeoptCause;

//
// Float class
//

pub(super) fn init(globals: &mut Globals, numeric: Module) {
    globals.define_builtin_class("Float", FLOAT_CLASS, numeric, OBJECT_CLASS, None);
    globals.set_constant_by_str(FLOAT_CLASS, "NAN", Value::float(f64::NAN));
    globals.set_constant_by_str(FLOAT_CLASS, "INFINITY", Value::float(f64::INFINITY));
    globals.set_constant_by_str(FLOAT_CLASS, "MAX", Value::float(f64::MAX));
    globals.set_constant_by_str(FLOAT_CLASS, "MIN", Value::float(f64::MIN_POSITIVE));
    globals.set_constant_by_str(FLOAT_CLASS, "MAX_10_EXP", Value::i32(f64::MAX_10_EXP));
    globals.set_constant_by_str(FLOAT_CLASS, "MAX_EXP", Value::i32(f64::MAX_EXP));
    globals.set_constant_by_str(FLOAT_CLASS, "MIN_10_EXP", Value::i32(f64::MIN_10_EXP));
    globals.set_constant_by_str(FLOAT_CLASS, "MIN_EXP", Value::i32(f64::MIN_EXP));
    globals.set_constant_by_str(FLOAT_CLASS, "EPSILON", Value::float(f64::EPSILON));
    globals.set_constant_by_str(FLOAT_CLASS, "DIG", Value::integer(f64::DIGITS as i64));
    globals.set_constant_by_str(
        FLOAT_CLASS,
        "MANT_DIG",
        Value::integer(f64::MANTISSA_DIGITS as i64),
    );
    globals.set_constant_by_str(FLOAT_CLASS, "RADIX", Value::integer(f64::RADIX as i64));
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("to_i", toi, 0)
            .aliases(&["to_int"])
            .inline(inline_gen2!(float_toi)),
    );
    // What builtins/float.rb's `floor` / `ceil` / `truncate` convert
    // with: `to_i` with the same inline code under a private `__` name of
    // its own, which a program redefining `to_i` does not change and
    // which leaves no frame in a backtrace (`push_builtin_trace`).
    let to_i_fid = globals.define_builtin(
        FLOAT_CLASS,
        builtin("__to_i", toi, 0).inline(inline_gen2!(float_toi)),
    );
    globals.add_method(
        FLOAT_CLASS,
        IdentId::get_id("__to_i"),
        to_i_fid,
        Visibility::Private,
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("+", add, 1)
            .basic_op()
            .inline_binary(float_binop_gen(BinOpK::Add)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("-", sub, 1)
            .basic_op()
            .inline_binary(float_binop_gen(BinOpK::Sub)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("*", mul, 1)
            .basic_op()
            .inline_binary(float_binop_gen(BinOpK::Mul)),
    );
    // `/` keeps its plain-builtin entry flags (it was never a
    // `.basic_op()` registration); the binary generator gives the
    // operator spelling the inline `divsd` the ad-hoc float path emitted,
    // and upgrades the explicit send from the old `CFunc_FF_F` C call.
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("/", div, 1).inline_binary(float_binop_gen(BinOpK::Div)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("%", rem, 1).inline(inline_gen2!(float_rem)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("**", pow, 1).inline_cfunc_ff_f(pow_ff_f),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("-@", super::neg, 0).inline_unary(float_neg_gen()),
    );
    globals.define_builtin_func(FLOAT_CLASS, "hash", hash, 0);
    globals.define_builtin_func(FLOAT_CLASS, "div", div_floor, 1);
    globals.define_builtin_func(FLOAT_CLASS, "modulo", rem, 1);
    globals.define_builtin_func(FLOAT_CLASS, "divmod", divmod, 1);
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("==", eq, 1).inline_binary(float_cmp_gen(CmpKind::Eq)),
    );
    // `Float#===` is a distinct FuncId (not an alias); Eq semantics.
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("===", eq, 1).inline_binary(float_cmp_gen(CmpKind::Eq)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin(">=", ge, 1).inline_binary(float_cmp_gen(CmpKind::Ge)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin(">", gt, 1).inline_binary(float_cmp_gen(CmpKind::Gt)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("<=", le, 1).inline_binary(float_cmp_gen(CmpKind::Le)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("<", lt, 1).inline_binary(float_cmp_gen(CmpKind::Lt)),
    );
    globals.define_builtin_func(FLOAT_CLASS, "<=>", cmp, 1);
    // `floor` / `ceil` / `truncate` are Ruby (builtins/float.rb): with no
    // digit count they are `__to_i` and a comparison, which the JIT
    // compiles in line; a count comes here.
    globals.define_builtin(FLOAT_CLASS, builtin("__floor", floor, 1).private());
    globals.define_builtin(FLOAT_CLASS, builtin("__ceil", ceil, 1).private());
    globals.define_builtin(FLOAT_CLASS, builtin("__truncate", truncate, 1).private());
    // `round` is Ruby too: a digit count or `half:` comes here as
    // (ndigits, half), 0 and nil when not given.
    globals.define_builtin(FLOAT_CLASS, builtin("__round", round, 2).private());
    globals.define_builtin_func(FLOAT_CLASS, "finite?", finite, 0);
    globals.define_builtin_func(FLOAT_CLASS, "infinite?", infinite, 0);
    globals.define_builtin_func(FLOAT_CLASS, "nan?", nan, 0);
    globals.define_builtin_func(FLOAT_CLASS, "abs", abs, 0);
    globals.define_builtin_alias(FLOAT_CLASS, "magnitude", "abs");
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("angle", angle, 0).aliases(&["arg", "phase"]),
    );
    globals.define_builtin_func(FLOAT_CLASS, "next_float", next_float, 0);
    globals.define_builtin_func(FLOAT_CLASS, "prev_float", prev_float, 0);
    globals.define_builtin_func(FLOAT_CLASS, "quo", quo, 1);
    globals.define_builtin_func(FLOAT_CLASS, "eql?", float_eql, 0 + 1);
    globals.define_builtin_func(FLOAT_CLASS, "to_s", float_to_s, 0);
    globals.define_builtin_alias(FLOAT_CLASS, "inspect", "to_s");
    globals.define_builtin_func(FLOAT_CLASS, "to_r", float_to_r, 0);
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("rationalize", float_rationalize, 0).max(1),
    );
    globals.store[FLOAT_CLASS].clear_alloc_func();
    // Float.new should raise NoMethodError (not TypeError from allocate)
    let float_meta = globals.store.get_metaclass(FLOAT_CLASS).id();
    globals.add_empty_method(float_meta, IdentId::NEW, Visibility::Undefined);
}

/// The inline generator for `Float#-@` — a thin dispatch over the xmm
/// emission primitive (flonum fold, else sign-bit flip in xmm).
fn float_neg_gen() -> Box<InlineGenUnary> {
    Box::new(move |state, ir, _, store, callid, _recv_class| {
        let callsite = &store[callid];
        if !callsite.is_simple() {
            return false;
        }
        let CallSiteInfo { dst, recv, .. } = *callsite;
        state.unop_float(ir, UnOpK::Neg, dst, recv);
        true
    })
}

/// Factory for the [`InlineGenBinary`] of a Float arithmetic operator: both
/// `Float op Float` and the mixed `Float op Integer` compute in xmm via
/// `binop_float` (constant fold to a flonum immediate, else the fpr path).
fn float_binop_gen(kind: BinOpK) -> Box<InlineGenBinary> {
    Box::new(
        move |state, ir, _, store, callid, _recv_class, rhs_class| {
            let callsite = &store[callid];
            if !callsite.is_simple() {
                return BinaryInlineOutcome::Declined;
            }
            let rhs_fop = match rhs_class {
                Some(CachedClass::INTEGER) => FOpClass::Integer,
                Some(CachedClass::FLOAT) => FOpClass::Float,
                _ => return BinaryInlineOutcome::Declined,
            };
            let CallSiteInfo {
                dst, recv, args, ..
            } = *callsite;
            state.binop_float(
                ir,
                kind,
                dst,
                FBinOpInfo {
                    lhs: recv,
                    rhs: args,
                    lhs_class: FOpClass::Float,
                    rhs_class: rhs_fop,
                },
            );
            BinaryInlineOutcome::Done
        },
    )
}

/// Factory for the [`InlineGenBinary`] of a Float comparison operator: the
/// xmm mirror of `integer_cmp_gen` (`gen_cmp_float` for a value,
/// `gen_cmp_float_flags` for the next conditional branch, both-constant
/// compares folded into the dst).
fn float_cmp_gen(kind: CmpKind) -> Box<InlineGenBinary> {
    Box::new(
        move |state, ir, ctx, store, callid, _recv_class, rhs_class| {
            float_cmp_inline(kind, state, ir, ctx, store, callid, rhs_class)
        },
    )
}

/// The body of [`float_cmp_gen`]. Also `!=` on a Float while `Float#==` is
/// the builtin: `Float` has no `!=` of its own, and `BasicObject#!=`'s
/// generator (`object::object_ne`) hands the case here.
pub(in crate::builtins) fn float_cmp_inline(
    kind: CmpKind,
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    rhs_class: Option<CachedClass>,
) -> BinaryInlineOutcome {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return BinaryInlineOutcome::Declined;
    }
    let rhs_fop = match rhs_class {
        Some(CachedClass::INTEGER) => FOpClass::Integer,
        Some(CachedClass::FLOAT) => FOpClass::Float,
        _ => return BinaryInlineOutcome::Declined,
    };
    let CallSiteInfo {
        dst, recv, args, ..
    } = *callsite;
    let info = FBinOpInfo {
        lhs: recv,
        rhs: args,
        lhs_class: FOpClass::Float,
        rhs_class: rhs_fop,
    };
    if !state.float_cmp_literals_exact(info) {
        return BinaryInlineOutcome::Declined;
    }
    if let Some(slot) = ctx.wants_cond_flags(dst)
        && let Some(flags) = state.gen_cmp_float_flags(ir, slot, info, kind)
    {
        ctx.set_cond_flags(slot, flags);
        return BinaryInlineOutcome::Done;
    }
    state.gen_cmp_float(ir, dst, info, kind);
    BinaryInlineOutcome::Done
}

///
/// ### Float#to_r
///
/// - to_r -> Rational
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/to_r.html]
#[monoruby_builtin]
fn float_to_r(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() {
        return Err(float_domain_error(globals, "NaN"));
    }
    if f.is_infinite() {
        return Err(float_domain_error(
            globals,
            if f > 0.0 { "Infinity" } else { "-Infinity" },
        ));
    }
    Ok(Value::rational_from_inner(RationalInner::from_f64(f)))
}

///
/// ### Float#rationalize
///
/// - rationalize(eps = nil) -> Rational
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/rationalize.html]
#[monoruby_builtin]
fn float_rationalize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    // An epsilon that is given is asked for its `abs` before anything
    // else (`rb_flt_rationalize_with_prec`'s `f_abs`), so one that has
    // none — nil, a String — is a NoMethodError, whatever the receiver.
    let eps_arg = match lfp.try_arg(0) {
        Some(v)
            if v.try_rational().is_none()
                && !matches!(v.unpack(), RV::Float(_) | RV::Fixnum(_)) =>
        {
            Some(vm.invoke_method_inner(globals, IdentId::get_id("abs"), v, &[], None, None)?)
        }
        other => other,
    };
    if f.is_nan() {
        return Err(float_domain_error(globals, "NaN"));
    }
    if f.is_infinite() {
        return Err(float_domain_error(
            globals,
            if f > 0.0 { "Infinity" } else { "-Infinity" },
        ));
    }
    if f == 0.0 {
        return Ok(Value::rational_from_inner(RationalInner::new(0, 1)));
    }
    if let Some(eps_val) = eps_arg {
        // Explicit eps given
        let eps = if let Some(r) = eps_val.try_rational() {
            r.abs()
        } else {
            match eps_val.unpack() {
                RV::Float(e) => RationalInner::from_f64(e.abs()),
                RV::Fixnum(i) => RationalInner::new(i.abs(), 1),
                _ => {
                    let e = eps_val.coerce_to_f64(vm, globals)?;
                    RationalInner::from_f64(e.abs())
                }
            }
        };
        let value = RationalInner::from_f64(f);
        Ok(Value::rational_from_inner(RationalInner::find_simplest(
            &value, &eps,
        )))
    } else {
        // No eps: use float's inherent precision
        let exact = RationalInner::from_f64(f);
        // frexp: decompose f = mant * 2^exp where 0.5 <= |mant| < 1
        // For IEEE 754: biased_exp - 1023 gives the raw exponent (1.xxx * 2^e).
        // frexp returns exp = raw_exponent + 1 (since mant is in [0.5, 1) not [1, 2)).
        let exp = {
            let bits = f.to_bits();
            let biased_exp = ((bits >> 52) & 0x7FF) as i32;
            if biased_exp == 0 {
                // subnormal
                let normalized = f * (1u64 << 52) as f64;
                let biased2 = ((normalized.to_bits() >> 52) & 0x7FF) as i32;
                biased2 - 1022 - 52
            } else {
                biased_exp - 1022
            }
        };
        // eps = 1 / 2^(MANTISSA_DIGITS - exp + 1)
        let shift = (f64::MANTISSA_DIGITS as i32 - exp + 1) as u32;
        let eps = RationalInner::new(1, BigInt::from(1u64) << shift);
        Ok(Value::rational_from_inner(RationalInner::find_simplest(
            &exact, &eps,
        )))
    }
}

/// Helper to raise FloatDomainError
pub(super) fn float_domain_error(globals: &Globals, msg: &str) -> MonorubyErr {
    let class_id = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("FloatDomainError"))
        .map(|v| v.as_class_id());
    match class_id {
        Some(cid) => MonorubyErr::new(MonorubyErrKind::Other(cid), msg),
        None => MonorubyErr::rangeerr(msg),
    }
}

extern "C" fn pow_ff_f(lhs: f64, rhs: f64) -> f64 {
    lhs.powf(rhs)
}

/// `Float#%`: an xmm C call to `rem_ff`, behind a guard for the zero
/// divisor, which raises (see `AbstractState::float_rem`).
fn float_rem(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        dst, recv, args, ..
    } = *callsite;
    state.float_rem(ir, crate::executor::op::rem_ff, dst, recv, args, false)
}

fn float_toi(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo { dst, recv, .. } = *callsite;
    let fsrc = state.load_fpr(ir, recv);
    let deopt = ir.new_deopt(state);
    if let Some(dst) = dst {
        ir.inline(move |r#gen, _, labels, base| {
            {
            let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("float out of integer range"));
            r#gen.emit_float_to_int(fsrc, &d, base)
        }
        });
        state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    }
    true
}

///
/// ### Float#to_i
///
/// - to_i -> Integer
/// - [NOT SUPPORTED]truncate(ndigits = 0) -> Integer | Float
///
///
/// ### Float#hash
///
/// - hash -> Integer
///
/// Digests the numeric value through the per-process seeded hasher
/// (CVE-2011-4815). Hashes the canonical bit pattern (±0.0 normalized to
/// +0.0, matching `0.0.eql?(-0.0)`) so a flonum and an equal heap-allocated
/// Float agree. Without this, `Float#hash` fell back to `Kernel#hash`:
/// flonum tags are identical in every process, and equal heap Floats
/// hashed by address.
#[monoruby_builtin]
fn hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    Ok(Value::integer(if self_val.is_packed_value() {
        // A flonum is an immediate; `0.0` answers as `-0.0` does.
        self_val.identity_hash_value()
    } else {
        match self_val.unpack() {
            RV::Float(f) => Value::float_hash_value(f),
            _ => unreachable!(),
        }
    }))
}

/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/to_i.html]
#[monoruby_builtin]
fn toi(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    match lfp.self_val().unpack() {
        RV::Float(f) => {
            if f.is_nan() {
                return Err(float_domain_error(globals, "NaN"));
            }
            if f.is_infinite() {
                return Err(float_domain_error(
                    globals,
                    if f > 0.0 { "Infinity" } else { "-Infinity" },
                ));
            }
            let truncated = f.trunc();
            if (i64::MIN as f64) < truncated && truncated < (i64::MAX as f64) {
                Ok(Value::integer(truncated as i64))
            } else if let Some(b) = num::BigInt::from_f64(truncated) {
                Ok(Value::bigint(b))
            } else {
                Err(float_domain_error(globals, "float out of range of integer"))
            }
        }
        _ => unreachable!(),
    }
}

///
/// ### Float#div
///
/// - div(other) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Numeric/i/div.html]
#[monoruby_builtin]
fn div_floor(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val().try_float().unwrap();
    // CRuby has no `Float#div`: it is `Numeric#div` (`num_div`), a zero
    // check and `(self / other).floor`. The arithmetic below is that for
    // an Integer or a Float; anything else is asked.
    let arg = lfp.arg(0);
    let rhs = if let Some(i) = arg.try_fixnum() {
        i as f64
    } else if let Some(f) = arg.try_float() {
        f
    } else if let Some(real) = RealKind::try_from(arg) {
        real.to_f64()
    } else {
        if vm
            .eq_values_funcall(globals, Value::integer(0), arg)?
            .as_bool()
        {
            return Err(MonorubyErr::divide_by_zero());
        }
        let quo =
            vm.invoke_method_inner(globals, IdentId::_DIV, lfp.self_val(), &[arg], None, None)?;
        return vm.invoke_method_inner(globals, IdentId::get_id("floor"), quo, &[], None, None);
    };
    if rhs == 0.0 {
        return Err(MonorubyErr::divide_by_zero());
    }
    // `Float#floor` of the quotient: it is the quotient that is NaN or
    // infinite (`Infinity.div(-1)` is "-Infinity").
    let quo = lhs / rhs;
    if quo.is_nan() {
        return Err(float_domain_error(globals, "NaN"));
    }
    if quo.is_infinite() {
        return Err(float_domain_error(
            globals,
            if quo > 0.0 { "Infinity" } else { "-Infinity" },
        ));
    }
    Value::coerce_f64_to_int(quo.floor())
}

///
/// ### Integer#==
///
/// - self == other -> bool
/// - self === other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3d=3d.html]
#[monoruby_builtin]
fn eq(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `_raw`: this *is* `Float#==`, so it must not re-dispatch `==`.
    let b = vm
        .eq_values_raw(globals, lfp.self_val(), lfp.arg(0))?
        .as_bool();
    Ok(Value::bool(b))
}

///
/// ### Float#<=>
///
/// - self <=> other -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn cmp(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    let ord = match (lhs.try_float(), rhs.unpack()) {
        (None, _) => unreachable!(),
        (Some(lhs), RV::Fixnum(rhs)) => {
            super::super::op::fixnum_cmp_float(rhs, lhs).map(|ord| ord.reverse())
        }
        (Some(lhs), RV::BigInt(rhs)) => {
            super::super::op::bigint_cmp_float(rhs, lhs).map(|ord| ord.reverse())
        }
        (Some(lhs), RV::Float(rhs)) => lhs.partial_cmp(&rhs),
        (Some(lhs_f), _) => {
            // An infinite self asks the other side `infinite?` before any
            // coercion, as CRuby's flo_cmp does: an object that answers
            // (Date::Infinity, whose `coerce` would say otherwise) is
            // ordered by that answer -- equal when it is infinite the same
            // way, otherwise by self's sign.
            if lhs_f.is_infinite() {
                let inf_id = IdentId::get_id("infinite?");
                if let Some(other_inf) =
                    vm.invoke_method_if_exists(globals, inf_id, rhs, &[], None, None)?
                {
                    let self_inf = lhs_f > 0.0;
                    let ord = if other_inf.as_bool() {
                        let other_sign = if let Some(i) = other_inf.try_fixnum() {
                            i.signum()
                        } else {
                            let zero = Value::integer(0);
                            let gt = vm.invoke_method_inner(globals, IdentId::_GT, other_inf, &[zero], None, None)?;
                            if gt.as_bool() {
                                1
                            } else {
                                let lt = vm.invoke_method_inner(globals, IdentId::_LT, other_inf, &[zero], None, None)?;
                                if lt.as_bool() { -1 } else { 0 }
                            }
                        };
                        match (self_inf, other_sign) {
                            (true, 1) | (false, -1) => 0,
                            (true, _) => 1,
                            (false, _) => -1,
                        }
                    } else if self_inf {
                        1
                    } else {
                        -1
                    };
                    return Ok(Value::integer(ord));
                }
            }
            // `rb_num_coerce_cmp` for non-numeric types
            return crate::value::coerce::num_coerce_cmp(vm, globals, IdentId::_CMP, lhs, rhs);
        }
    };
    Ok(match ord {
        Some(ord) => Value::from_ord(ord),
        None => Value::nil(),
    })
}

///
/// ### Integer#>=
///
/// - self >= other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3e=3d.html]
#[monoruby_builtin]
fn ge(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    crate::executor::op::cmp_ge_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

///
/// ### Integer#>
///
/// - self > other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3e.html]
#[monoruby_builtin]
fn gt(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    crate::executor::op::cmp_gt_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

///
/// ### Integer#<=
///
/// - self <= other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3c=3d.html]
#[monoruby_builtin]
fn le(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    crate::executor::op::cmp_le_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

///
/// ### Integer#<
///
/// - self < other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3c.html]
#[monoruby_builtin]
fn lt(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    crate::executor::op::cmp_lt_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

// `Float#floor` / `#ceil` / `#truncate` with a positive `ndigits` are not
// simply `(f * 10**n).floor / 10**n`. That round-trip invents digits the
// receiver never had — `2.675.floor(8)` comes out `2.67499999`, because
// `2.675 * 1e8` is `267499999.99999997` — and past ~17 significant digits
// it is pure noise. CRuby guards it at both ends and corrects it in the
// middle (`rb_float_floor` / `rb_float_ceil`, numeric.c); these are those
// guards, so that the answers match.

/// The exponent `frexp` would report: the `binexp` with
/// `0.5 <= |f| / 2**binexp < 1`. Read off the exponent field rather than
/// via `log2`, so it is exact, and renormalized for subnormals (whose
/// field reads 0). `f` must be finite and non-zero.
fn frexp_exp(f: f64) -> i32 {
    let bits = f.abs().to_bits();
    let raw = ((bits >> 52) & 0x7ff) as i32;
    if raw != 0 {
        return raw - 1022;
    }
    // Subnormal: scale into the normal range and take the exponent back off.
    let scaled = (f.abs() * (2f64).powi(54)).to_bits();
    (((scaled >> 52) & 0x7ff) as i32 - 1022) - 54
}

/// `10**ndigits` is so much larger than the receiver that the product is
/// already an integer, so rounding cannot move it: the answer is the
/// receiver itself. Up to `DBL_DIG + 2` digits are needed to write a
/// double, and `binexp` bounds the receiver's decimal exponent from
/// below (`floor(binexp/4)` for a positive `binexp`, `binexp/3 - 1`
/// otherwise), which is what the comparison adds.
fn float_round_overflow(ndigits: i64, binexp: i32) -> bool {
    const FLOAT_DIG: i64 = f64::DIGITS as i64 + 2;
    let exp = if binexp > 0 { binexp / 4 } else { binexp / 3 - 1 };
    ndigits >= FLOAT_DIG - exp as i64
}

/// The mirror image: `10**ndigits` is so much smaller than the receiver
/// that every digit the receiver has falls off the end, leaving zero.
fn float_round_underflow(ndigits: i64, binexp: i32) -> bool {
    let exp = if binexp > 0 { binexp / 3 + 1 } else { binexp / 4 };
    ndigits < -(exp as i64)
}

/// `10**ndigits` as a double, the way C's `pow` computes it: one
/// correctly rounded result. `powi` would raise by repeated squaring and
/// round at each step, which from `10**23` on — the first power of ten a
/// double cannot hold exactly — lands on a different double and takes
/// every answer derived from it with it.
fn pow10(ndigits: i64) -> f64 {
    10f64.powf(ndigits as f64)
}

/// Is `10**ndigits` still exact as a double? Beyond `DBL_DIG` it is not,
/// and the round-trip below would round twice. CRuby falls back on exact
/// rational arithmetic there (`ACCURATE_POW10`, numeric.c), and so do we.
///
/// This is version-sensitive: 4.0.2 had no such fallback for `#floor` /
/// `#ceil` and computed the round-trip regardless, so `0.1.ceil(15)` was
/// `0.1` there and is `0.100000000000001` from 4.0.3-ish on. The pin is
/// 4.0.9 (`vendor/ruby-stdlib/.ruby-version`); if it ever moves back,
/// this is the switch.
fn accurate_pow10(ndigits: i64) -> bool {
    ndigits < f64::DIGITS as i64
}

/// `f`, as the exact rational it is, floored (or ceiled) at `ndigits`
/// decimal places and converted back to a double — CRuby's
/// `rb_flo_floor_by_rational` / `rb_flo_ceil_by_rational`. Reached only
/// for the band of `ndigits` above `DBL_DIG` that the overflow guard
/// does not already answer, so the exponent stays small enough to raise.
fn round_by_rational(f: f64, ndigits: i64, ceil: bool) -> f64 {
    // Both of these hold by construction — the overflow guard caps
    // `ndigits` a few hundred short of `u32::MAX`, and `f` reached here
    // finite and non-zero — so this is one belt-and-braces arm rather
    // than two: answer the receiver unrounded rather than panic.
    let Some((exp, exact)) = u32::try_from(ndigits)
        .ok()
        .zip(num::BigRational::from_float(f))
    else {
        return f;
    };
    let scale = num::BigRational::from(BigInt::from(10u32).pow(exp));
    let scaled = exact * &scale;
    let rounded = if ceil { scaled.ceil() } else { scaled.floor() };
    let q = rounded / &scale;
    rational_to_f64(&q).unwrap_or(f)
}

/// A reduced fraction as a double, the way CRuby's `nurat_to_double`
/// does it — which is not simply the correctly rounded value of the
/// fraction.
///
/// `rb_int_fdiv_double` divides the two integers *as doubles* whenever
/// the denominator is a fixnum, so each side is rounded and then the
/// quotient is rounded again; only a bignum denominator takes the
/// scaled, near-correctly-rounded `big_fdiv_int` path. The difference is
/// one ulp and shows up at `ndigits` 15 and 16, where `10**ndigits`
/// still fits a fixnum — so match the division rather than be more
/// accurate than the thing these answers exist to agree with.
fn rational_to_f64(q: &num::BigRational) -> Option<f64> {
    // CRuby's fixnum range: 63-bit signed, one bit for the tag.
    const FIXNUM_MAX: i128 = (1 << 62) - 1;
    // `fix_fdiv_double` only divides in doubles while the denominator
    // still fits the mantissa; at `2**DBL_MANT_DIG` and above it hands
    // over to `rb_big_fdiv_double`, which scales and divides the
    // integers and so lands on (near enough) the correctly rounded
    // value. That threshold is the whole difference between
    // `0.1.ceil(15)` and `0.1.ceil(16)` agreeing.
    const DBL_MANT: i128 = 1 << f64::MANTISSA_DIGITS;
    let (Some(n), Some(d)) = (q.numer().to_i128(), q.denom().to_i128()) else {
        return q.to_f64();
    };
    if n.abs() > FIXNUM_MAX || d.abs() >= DBL_MANT || d == 0 {
        return q.to_f64();
    }
    // `as f64` rounds to nearest, as C's int-to-double conversion does;
    // `BigInt::to_f64` truncates, which is a whole ulp out once the
    // numerator passes 2**53 — and here it always has.
    Some(n as f64 / d as f64)
}

/// `Float#floor` with `ndigits < 0`: zero the last `-ndigits` digits of
/// the integer part, rounding toward negative infinity. Done in `BigInt`
/// because the receiver can exceed what a double can step through one
/// integer at a time.
fn floor_neg_ndigits(f: f64, ndigits: i64) -> Value {
    let Some((quot, rem, mul, frac)) = split_at_ndigits(f, ndigits) else {
        return Value::integer(0);
    };
    let quot = if rem < BigInt::ZERO || (rem == BigInt::ZERO && frac < 0.0) {
        quot - 1
    } else {
        quot
    };
    Value::bigint(quot * mul)
}

/// `Float#ceil` with `ndigits < 0`: the same, toward positive infinity.
fn ceil_neg_ndigits(f: f64, ndigits: i64) -> Value {
    let Some((quot, rem, mul, frac)) = split_at_ndigits(f, ndigits) else {
        return Value::integer(0);
    };
    let quot = if rem > BigInt::ZERO || (rem == BigInt::ZERO && frac > 0.0) {
        quot + 1
    } else {
        quot
    };
    Value::bigint(quot * mul)
}

/// Split `f` at the `-ndigits`-th decimal place: the quotient and
/// remainder of its integer part over `10**-ndigits`, that power itself,
/// and what was left below the decimal point (which decides the tie when
/// the remainder is zero). `None` when the answer is flatly zero.
fn split_at_ndigits(f: f64, ndigits: i64) -> Option<(BigInt, BigInt, BigInt, f64)> {
    let neg_ndigits = u32::try_from(-ndigits).ok()?;
    if neg_ndigits > 308 {
        return None;
    }
    let int_val = BigInt::from_f64(f.trunc())?;
    let mul = BigInt::from(10u64).pow(neg_ndigits);
    let (quot, rem) = num::integer::div_rem(int_val, mul.clone());
    Some((quot, rem, mul, f - f.trunc()))
}

/// `Float#floor`'s positive-`ndigits` case, shared with `#truncate` for a
/// non-negative receiver. The `(mul + 1) / f` step is CRuby's correction:
/// take the next decimal up unless it overshoots the receiver, which is
/// what stops `2.675.floor(8)` from reporting `2.67499999`.
fn floor_ndigits(f: f64, ndigits: i64) -> f64 {
    if f == 0.0 {
        return f;
    }
    let binexp = frexp_exp(f);
    if float_round_overflow(ndigits, binexp) {
        return f;
    }
    if f > 0.0 && float_round_underflow(ndigits, binexp) {
        return 0.0;
    }
    if !accurate_pow10(ndigits) {
        return round_by_rational(f, ndigits, false);
    }
    let scale = pow10(ndigits);
    let mul = (f * scale).floor();
    let res = (mul + 1.0) / scale;
    if res > f { mul / scale } else { res }
}

/// `Float#ceil`'s positive-`ndigits` case, shared with `#truncate` for a
/// negative receiver. CRuby applies no correction step here.
fn ceil_ndigits(f: f64, ndigits: i64) -> f64 {
    if f == 0.0 {
        return f;
    }
    let binexp = frexp_exp(f);
    if float_round_overflow(ndigits, binexp) {
        return f;
    }
    if f < 0.0 && float_round_underflow(ndigits, binexp) {
        return 0.0;
    }
    if !accurate_pow10(ndigits) {
        return round_by_rational(f, ndigits, true);
    }
    let scale = pow10(ndigits);
    (f * scale).ceil() / scale
}

///
/// ### Float#floor
///
/// - floor([NOT SUPPORTED]ndigits = 0) -> Integer | Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/floor.html]
#[monoruby_builtin]
fn floor(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ndigits = if let Some(d) = lfp.try_arg(0) {
        d.num2long(vm, globals)?
    } else {
        0
    };
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() || f.is_infinite() {
        if ndigits > 0 {
            return Ok(lfp.self_val());
        }
        if f.is_nan() {
            return Err(float_domain_error(globals, "NaN"));
        } else {
            return Err(float_domain_error(
                globals,
                if f > 0.0 { "Infinity" } else { "-Infinity" },
            ));
        }
    }
    if ndigits == 0 {
        return Value::coerce_f64_to_int(f.floor());
    }
    if ndigits > 0 {
        Ok(Value::float(floor_ndigits(f, ndigits)))
    } else {
        Ok(floor_neg_ndigits(f, ndigits))
    }
}

///
/// ### Float#ceil
///
/// - ceil(ndigits = 0) -> Integer | Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/ceil.html]
#[monoruby_builtin]
fn ceil(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ndigits = if let Some(d) = lfp.try_arg(0) {
        d.num2long(vm, globals)?
    } else {
        0
    };
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() || f.is_infinite() {
        if ndigits > 0 {
            return Ok(lfp.self_val());
        }
        if f.is_nan() {
            return Err(float_domain_error(globals, "NaN"));
        } else {
            return Err(float_domain_error(
                globals,
                if f > 0.0 { "Infinity" } else { "-Infinity" },
            ));
        }
    }
    if ndigits == 0 {
        return Value::coerce_f64_to_int(f.ceil());
    }
    if ndigits > 0 {
        Ok(Value::float(ceil_ndigits(f, ndigits)))
    } else {
        Ok(ceil_neg_ndigits(f, ndigits))
    }
}

///
/// ### Float#truncate
///
/// - truncate(ndigits = 0) -> Integer | Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/truncate.html]
#[monoruby_builtin]
fn truncate(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ndigits = if let Some(d) = lfp.try_arg(0) {
        d.num2long(vm, globals)?
    } else {
        0
    };
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() || f.is_infinite() {
        if ndigits > 0 {
            return Ok(lfp.self_val());
        }
        if f.is_nan() {
            return Err(float_domain_error(globals, "NaN"));
        } else {
            return Err(float_domain_error(
                globals,
                if f > 0.0 { "Infinity" } else { "-Infinity" },
            ));
        }
    }
    if ndigits == 0 {
        return Value::coerce_f64_to_int(f.trunc());
    }
    if ndigits > 0 {
        // CRuby's `flo_truncate` dispatches on the sign bit: truncation
        // is `ceil` below zero and `floor` above it, guards and all.
        let f = if f.is_sign_negative() {
            ceil_ndigits(f, ndigits)
        } else {
            floor_ndigits(f, ndigits)
        };
        Ok(Value::float(f))
    } else {
        // As above, truncation is `ceil` below zero and `floor` above it.
        // Doing it as `(f / 10**n).trunc() * 10**n` in doubles instead
        // rounds twice, which shows up on values past 2**53:
        // `9.190298880313063e18.truncate(-5)` came out
        // `9190298880312999936` rather than `9190298880313000000`.
        Ok(if f.is_sign_negative() {
            ceil_neg_ndigits(f, ndigits)
        } else {
            floor_neg_ndigits(f, ndigits)
        })
    }
}

///
/// ### Float#round
///
/// - round(ndigits = 0) -> Integer | Float
/// - round(ndigits = 0, half: :up) -> Integer | Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/round.html]
#[monoruby_builtin]
fn round(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ndigits = if let Some(d) = lfp.try_arg(0) {
        d.num2long(vm, globals)?
    } else {
        0
    };
    // Parse half: keyword (arg(1) after kw processing)
    let half = if let Some(kw_val) = lfp.try_arg(1) {
        parse_half_mode(vm, globals, kw_val)?
    } else {
        None
    };
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() || f.is_infinite() {
        if ndigits > 0 {
            return Ok(lfp.self_val());
        }
        if f.is_nan() {
            return Err(float_domain_error(globals, "NaN"));
        } else {
            return Err(float_domain_error(
                globals,
                if f > 0.0 { "Infinity" } else { "-Infinity" },
            ));
        }
    }
    if ndigits == 0 {
        let rounded = round_half(f, half);
        return Value::coerce_f64_to_int(rounded);
    }
    if ndigits > 0 {
        // For very large ndigits, 10^ndigits overflows to infinity.
        // In that case, rounding is a no-op — return self.
        if ndigits > 292 {
            return Ok(Value::float(f));
        }
        let ndigits = ndigits as u32;
        let mul = 10f64.powi(ndigits as i32);
        if mul.is_infinite() {
            return Ok(Value::float(f));
        }
        let scaled = f * mul;
        if scaled.is_infinite() || scaled.is_nan() {
            // f * 10^ndigits overflows — rounding is a no-op
            return Ok(Value::float(f));
        }
        // Check if the scaled value appears to be exactly at a halfway point.
        // If so, verify whether the original f is truly at half by comparing
        // f with the exact halfway value reconstructed from the scaled floor.
        // This avoids precision loss from the f*mul multiplication.
        let effective_half = if scaled == scaled.floor() + 0.5 {
            let half_reconstructed = (scaled.floor() + 0.5) / mul;
            if f != half_reconstructed {
                // f is not truly at the halfway point — scaling introduced
                // the apparent half. Use standard rounding (no half mode).
                None
            } else {
                half // truly at half — use the requested mode
            }
        } else {
            half
        };
        let f = round_half(scaled, effective_half) / mul;
        Ok(Value::float(f))
    } else {
        let neg_ndigits = (-ndigits) as u32;
        if neg_ndigits > 308 {
            return Ok(Value::integer(0));
        }
        // Convert float to BigInt, then do integer-level rounding
        // to avoid precision loss from float division.
        let int_val = match BigInt::from_f64(f.trunc()) {
            Some(v) => v,
            None => return Ok(Value::integer(0)),
        };
        let mul_big = BigInt::from(10u64).pow(neg_ndigits);
        let (quot, rem) = num::integer::div_rem(int_val, mul_big.clone());
        // Determine rounding based on remainder
        let half_mul = &mul_big / 2;
        let abs_rem = if rem < BigInt::ZERO {
            -&rem
        } else {
            rem.clone()
        };
        let rounded_quot = if abs_rem > half_mul {
            // Not halfway — round away from zero
            if f >= 0.0 { &quot + 1 } else { &quot - 1 }
        } else if abs_rem == half_mul {
            // Exactly halfway — apply half mode, but also check
            // the fractional part of the float
            let frac_part = f - f.trunc();
            if frac_part != 0.0 {
                // There's a fractional part beyond the integer truncation;
                // if positive frac, round up; if negative frac, round down
                if f >= 0.0 { &quot + 1 } else { &quot - 1 }
            } else {
                match half {
                    Some(RoundHalf::Down) => quot.clone(),
                    Some(RoundHalf::Even) => {
                        if &quot % 2 == BigInt::ZERO {
                            quot.clone()
                        } else {
                            if f >= 0.0 { &quot + 1 } else { &quot - 1 }
                        }
                    }
                    _ => {
                        // :up (default) — round away from zero
                        if f >= 0.0 { &quot + 1 } else { &quot - 1 }
                    }
                }
            }
        } else {
            quot.clone()
        };
        let result = rounded_quot * mul_big;
        return Ok(Value::bigint(result));
    }
}

/// Parse the `half:` keyword argument for rounding mode, as CRuby's
/// `rb_num_get_rounding_option` reads it: `nil` is the default, and a
/// Symbol, a String or anything with `#to_str` names the mode, whatever
/// its case (`half: "EVEN"`).
pub(super) fn parse_half_mode(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<Option<RoundHalf>> {
    if v.is_nil() {
        return Ok(None);
    }
    fn mode(name: &[u8]) -> Option<RoundHalf> {
        [
            (&b"up"[..], RoundHalf::Up),
            (b"down", RoundHalf::Down),
            (b"even", RoundHalf::Even),
        ]
        .into_iter()
        .find_map(|(n, m)| name.eq_ignore_ascii_case(n).then_some(m))
    }
    // The Symbol is read in the table, with no copy: `round(half: :even)`
    // is the common spelling.
    let found = if let Some(sym) = v.try_symbol() {
        sym.with_ident_name(|name, _| mode(name.as_bytes()))
    } else if let Some(s) = v.is_rstring_inner() {
        mode(s.as_bytes())
    } else if let Some(s) = crate::coerce::check_funcall(vm, globals, v, IdentId::TO_STR)? {
        s.is_rstring_inner().and_then(|s| mode(s.as_bytes()))
    } else {
        None
    };
    match found {
        Some(m) => Ok(Some(m)),
        None => {
            let shown = vm.obj_as_string(globals, v)?;
            Err(MonorubyErr::argumenterr(format!(
                "invalid rounding mode: {}",
                String::from_utf8_lossy(shown.as_rstring_inner().as_bytes())
            )))
        }
    }
}

/// Round a float value with half-way rounding mode.
/// Carefully detects the exact halfway case to avoid floating-point errors.
fn round_half(f: f64, half: Option<RoundHalf>) -> f64 {
    // Check if f is exactly at a halfway point (N + 0.5 or N - 0.5).
    // Use integer comparison to avoid floating-point subtraction errors.
    let floor = f.floor();
    let ceil = f.ceil();
    let half_val = floor + 0.5;
    if f != half_val {
        // Not exactly at halfway — use standard rounding (ties away from zero).
        return f.round();
    }
    // Exactly halfway (f == floor + 0.5)
    match half {
        Some(RoundHalf::Down) => {
            // :down - round toward zero
            if f > 0.0 { floor } else { ceil }
        }
        Some(RoundHalf::Even) => {
            // :even - round to nearest even
            let f_floor = floor as i64;
            if f_floor % 2 == 0 { floor } else { ceil }
        }
        _ => {
            // :up (default) - round away from zero
            if f > 0.0 { ceil } else { floor }
        }
    }
}

///
/// ### Float#finite?
///
/// - finite? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/finite=3f.html]
#[monoruby_builtin]
fn finite(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().try_float().unwrap().is_finite()))
}

///
/// ### Float#finite?
///
/// - infinite? -> 1 | -1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/infinite=3f.html]
#[monoruby_builtin]
fn infinite(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    if f.is_infinite() {
        Ok(Value::integer(num::signum(f) as i64))
    } else {
        Ok(Value::nil())
    }
}

///
/// ### Float#nan?
///
/// - nan? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/nan=3f.html]
#[monoruby_builtin]
fn nan(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().try_float().unwrap().is_nan()))
}

///
/// ### Float#abs
///
/// - abs -> Float
/// - magnitude -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/abs.html]
#[monoruby_builtin]
fn abs(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    Ok(Value::float(f.abs()))
}

///
/// ### Float#angle
///
/// - angle -> 0 | Float
/// - arg -> 0 | Float
/// - phase -> 0 | Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/angle.html]
#[monoruby_builtin]
fn angle(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() {
        Ok(lfp.self_val())
    } else if f.is_sign_negative() {
        Ok(Value::float(std::f64::consts::PI))
    } else {
        Ok(Value::integer(0))
    }
}

/// ### Float#next_float
#[monoruby_builtin]
fn next_float(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() || (f.is_infinite() && f.is_sign_positive()) {
        return Ok(Value::float(f));
    }
    let bits = f.to_bits();
    let next_bits = if f == 0.0 {
        1u64
    } else if f > 0.0 {
        bits + 1
    } else {
        bits - 1
    };
    Ok(Value::float(f64::from_bits(next_bits)))
}

/// ### Float#prev_float
#[monoruby_builtin]
fn prev_float(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    if f.is_nan() || (f.is_infinite() && f.is_sign_negative()) {
        return Ok(Value::float(f));
    }
    let bits = f.to_bits();
    let prev_bits = if f == 0.0 {
        (1u64 << 63) | 1u64
    } else if f > 0.0 {
        bits - 1
    } else {
        bits + 1
    };
    Ok(Value::float(f64::from_bits(prev_bits)))
}

/// ### Float#quo
/// - quo(other) -> Float
///
/// Returns the quotient of self / other as a Float.
#[monoruby_builtin]
fn quo(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val().try_float().unwrap();
    let rhs = lfp.arg(0);
    // Complex: delegate to Complex division
    if let Some(_) = rhs.try_complex() {
        let div_id = IdentId::_DIV;
        let complex_self = Value::complex(lhs, 0.0);
        return vm.invoke_method_inner(globals, div_id, complex_self, &[rhs], None, None);
    }
    let rhs_f = match rhs.unpack() {
        RV::Float(f) => f,
        RV::Fixnum(i) => i as f64,
        RV::BigInt(b) => b.to_f64().unwrap_or(f64::INFINITY),
        _ => {
            if let Some((x, y)) =
                crate::value::coerce::do_coerce(vm, globals, lfp.self_val(), rhs, false)?
            {
                return vm.invoke_method_inner(globals, IdentId::_DIV, x, &[y], None, None);
            }
            return Err(MonorubyErr::cant_convert_into_float(globals, rhs));
        }
    };
    Ok(Value::float(lhs / rhs_f))
}

/// ### Float#eql?
/// - eql?(other) -> bool
///
/// Returns true only if other is a Float with the same value.
#[monoruby_builtin]
fn float_eql(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let lhs = lfp.self_val().try_float().unwrap();
    let rhs = lfp.arg(0);
    let result = match rhs.unpack() {
        RV::Float(r) => lhs == r,
        _ => false,
    };
    Ok(Value::bool(result))
}

/// ### Float#to_s / Float#inspect
///
/// - to_s -> String
/// - inspect -> String
///
/// Returns the string representation of self with US-ASCII encoding.
#[monoruby_builtin]
fn float_to_s(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(f) = lfp.self_val().try_float() {
        let s = crate::ruby_float_to_s(f);
        use crate::value::rvalue::{Encoding, RStringInner};
        Ok(Value::string_from_inner(RStringInner::from_encoding(
            s.as_bytes(),
            Encoding::UsAscii,
        )))
    } else {
        // Fallback for non-float self (e.g., Float.allocate)
        let s = lfp.self_val().to_s(&globals.store);
        Ok(Value::string(s))
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn float_round_ruby() {
        // `round` is Ruby: with no digit count and no `half:`, the
        // truncation and a step on a fraction of at least a half; the
        // rest goes to the native `__round`.
        run_test(
            r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            vals = [0.0, -0.0, 0.5, -0.5, 1.5, -1.5, 2.5, -2.5,
                    0.49999999999999994, -0.49999999999999994,
                    4503599627370495.5, -4503599627370495.5, 1e20, -1e20,
                    2.0**62, -(2.0**62), 12.345, -12.345, 2.0**63]
            [vals.map { |v| v.round }, vals.map { |v| v.round.class },
             2.5.round(half: :even), 2.5.round(half: :down), 2.5.round(half: nil),
             2.5.round(half: "up"), 12.345.round(2), 12.345.round(-1),
             12.5.round(0, half: :even),
             e { Float::NAN.round }, e { Float::INFINITY.round },
             e { (-Float::INFINITY).round }, Float::NAN.round(1).nan?,
             e { 1.5.round(nil) }, e { 1.5.round(half: :foo) },
             e { 1.5.round(foo: 1) }, e { 1.5.round(1, 2) },
             1.5.method(:round).arity]
            "##,
        );
    }

    #[test]
    fn float_floor_ceil_truncate_ruby() {
        // Ruby over `__to_i` with no digit count: negative zero and
        // fractions, values past the Fixnum range, NaN and the infinities
        // (raised in `__to_i`, reported at `floor`), a digit count, a
        // `to_i` redefinition that must not leak in.
        run_test(
            r##"
            def e = (yield rescue "#{$!.class}: #{$!.message} #{$!.backtrace_locations.first.label}")
            xs = [-0.0, -0.5, 0.5, -0.3, 2.0, 1e20, -1e20, 1.0e-300, -1.0e-300,
                  4503599627370495.5, 2.0**62, -(2.0**62), 2.0**62 - 512, 12.5, -12.5]
            r = xs.map { |x| [x.floor, x.ceil, x.truncate] }
            r << [4.75.floor(1), 4.75.ceil(1), 4.75.truncate(1), 4.7.ceil(-1), 1234.5.floor(-2)]
            r << [Float::NAN, Float::INFINITY, -Float::INFINITY].map { |x| [e { x.floor }, e { x.ceil }, e { x.truncate }] }
            r << [e { 1.5.floor(nil) }, e { 1.5.ceil("x") }, 1.5.method(:floor).arity, 1.5.method(:truncate).arity]
            class Float; alias __orig_to_i to_i; def to_i = 0; end
            r << [12.5.floor, -12.5.ceil, 7.9.truncate]
            class Float; alias to_i __orig_to_i; end
            r
            "##,
        );
    }

    #[test]
    fn angle() {
        run_tests(&[
            "1.0.angle",
            "(-1.0).angle",
            "0.0.angle",
            "(1.0/0).angle",
            "(-1.0/0).angle",
            "Float::NAN.angle.nan?",
            "1.0.arg",
            "(-1.0).arg",
            "1.0.phase",
            "(-1.0).phase",
            // NaN returns self (object identity)
            "n = Float::NAN; n.angle.equal?(n)",
            "n = Float::NAN; n.arg.equal?(n)",
            "n = Float::NAN; n.phase.equal?(n)",
            "1.angle",
            "(-1).angle",
            "0.angle",
            "4.87.to_i",
            "-2.18.to_i",
            "4.7777.to_f",
            "-725.11.to_f",
            "3.0.div(2)",
            "3.0.div(-2)",
            "(-3.0).div(2)",
            "(-3.0).div(-2)",
            "(-37.044).abs",
            "37.044.magnitude",
            "1.2.floor",
            "(-1.2).floor",
            "1.2.floor(1)",
            "(-1.2).floor(1)",
            "1.567.floor(2)",
            "1234.567.floor(-2)",
            "11.6.round",
            "11.5.round",
            "11.4.round",
            "(-11.4).round",
            "(-11.5).round",
            "(-11.6).round",
            "(1000 * Math::PI).round(3)",
            "(1000 * Math::PI).round(0)",
            "(1000 * Math::PI).round(-3)",
            // `(f * 10**n).floor / 10**n` on its own invents digits the
            // receiver never had: 2.675 is really 2.67499999999999982...,
            // so the round-trip reports 2.67499999 at 8 places. CRuby
            // guards the ends and corrects the middle; these pin it.
            "2.675.floor(8)",
            "2.675.ceil(8)",
            "2.675.truncate(8)",
            "2.675.floor(14)",
            "2.675.floor(3)",
            "2.675.floor(2)",
            "(-2.675).floor(8)",
            "(-2.675).ceil(8)",
            "(-2.675).truncate(8)",
            "8.345.floor(2)",
            "1.005.floor(2)",
            // Past 10**38 the fraction no longer fits a machine integer
            // either, so the conversion takes `BigRational`'s own rather
            // than CRuby's double division.
            "1.0e-20.floor(39)",
            "1.0e-20.ceil(39)",
            "(-1.0e-20).floor(39)",
            "1.0e-20.truncate(39)",
            // Zero short-circuits before the guards, keeping its sign.
            "0.0.floor(3)",
            "0.0.ceil(3)",
            "(-0.0).floor(3)",
            "(-0.0).ceil(3)",
            // A subnormal receiver, whose exponent field reads 0 and has
            // to be renormalised before `frexp`'s exponent falls out.
            "5.0e-324.floor(5)",
            "5.0e-324.ceil(5)",
            "5.0e-324.floor(400)",
            // ndigits past the negative cap, where the answer is zero
            // either way. (`1.0.ceil(-400)` is *not* here: that is the
            // pre-existing cap this file still has, answering 0 where
            // CRuby answers 10**400.)
            "1.0.floor(-400)",
            "1.0.truncate(-400)",
            // ndigits past the first power of ten a double cannot hold
            // exactly (10**23), where `powi` and `pow` part company.
            "1.0e-20.floor(23)",
            "(-8.378652800054612e-21).floor(23)",
            "6.755846251024234e-21.ceil(23)",
            // The overflow guard: nothing is left to round off, so the
            // receiver comes back unchanged.
            "1.123456789.floor(30)",
            "1.123456789.ceil(30)",
            "1.123456789.truncate(30)",
            // The underflow guard: every digit falls off the end.
            "1.0e-20.floor(3)",
            "(-1.0e-20).ceil(3)",
            // Negative ndigits past 2**53, where dividing in doubles
            // rounds twice.
            "9.190298880313063e18.truncate(-5)",
            "9.190298880313063e18.floor(-5)",
            "9.190298880313063e18.ceil(-5)",
            "(-9.190298880313063e18).truncate(-5)",
            // ndigits > 9 would overflow 10i32.pow() before the fix
            "1.123456789.ceil(15)",
            "1.123456789.floor(15)",
            "1.123456789.truncate(15)",
            "1.123456789.round(15)",
            // Large negative ndigits
            "123456789.0.ceil(-15)",
            "123456789.0.floor(-15)",
            "123456789.0.truncate(-15)",
            "123456789.0.round(-15)",
            "(1/0.0).finite?",
            "(-1/0.0).finite?",
            "(Float::NAN).finite?",
            "(5.5).finite?",
            "(1/0.0).infinite?",
            "(-1/0.0).infinite?",
            "(Float::NAN).infinite?",
            "(5.5).infinite?",
            "(1/0.0).nan?",
            "(-1/0.0).nan?",
            "(Float::NAN).nan?",
            "(5.5).nan?",
            "(0.0/0).nan?",
            "(0.0/0.0).nan?",
            "1.0/0 == Float::INFINITY",
            "-1.0/0 == -Float::INFINITY",
            "1.0/0.0 == Float::INFINITY",
            "1.0.next_float",
            "0.0.next_float",
            "(-1.0).next_float",
            "1.0.prev_float",
            "0.0.prev_float",
            "(-1.0).prev_float",
            "0.0.zero?",
            "1.0.zero?",
            "(-1.0).zero?",
            "1.0.positive?",
            "(-1.0).positive?",
            "0.0.positive?",
            "1.0.negative?",
            "(-1.0).negative?",
            "0.0.negative?",
        ]);
    }

    #[test]
    fn float_to_r() {
        run_tests(&[
            "1.5.to_r",
            "1.5.to_r.class",
            "0.0.to_r",
            "(-2.5).to_r",
            "0.1.to_r",
        ]);
        run_test_error("Float::NAN.to_r");
        run_test_error("Float::INFINITY.to_r");
        run_test_error("(-Float::INFINITY).to_r");
    }

    /// Fixed notation whenever the point falls inside the digits, however
    /// large; scientific only for integral values past 15 digits (#1655).
    #[test]
    fn float_inspect_notation_boundary() {
        run_tests(&[
            "[3002399751580331.5, 1234567890123456.5, -1234567890123456.5, 4503599627370497.5, 999999999999999.9, 123456789012345.67]",
            "[1e15, 1e16, 2e15, 2.5e15, 1234567890123456.0, 9999999999999998.0, 1.5e16, 123456789012345.0, 100000000000000.5]",
            "[3002399751580331.5.to_s, (-3002399751580331.5).to_s, \"#{1234567890123456.5}\", 1e15.to_s, 123456789012345.0.to_s]",
        ]);
    }

    #[test]
    fn float_inspect_to_s() {
        run_tests(&[
            // Special values
            "(1.0/0.0).inspect",
            "(-1.0/0.0).inspect",
            "(0.0/0.0).inspect",
            "(1.0/0.0).to_s",
            "(-1.0/0.0).to_s",
            "(0.0/0.0).to_s",
            // Negative zero
            "(-0.0).inspect",
            "(-0.0).to_s",
            "0.0.inspect",
            // Simple values
            "1.0.inspect",
            "100.0.inspect",
            "(-1.0).inspect",
            // Fixed notation boundaries
            "0.0001.inspect",
            "0.001.inspect",
            "100000000000000.0.inspect",
            // Scientific notation
            "0.00001.inspect",
            "(-0.00001).inspect",
            "1e15.inspect",
            "(-1e15).inspect",
            "1e16.inspect",
            "1e20.inspect",
            // Shortest round-trip representation
            "(1.0/7).inspect",
            "0.21611564636388508.inspect",
            // String interpolation uses to_s
            "\"#{1.0/0.0}\"",
            "\"#{-0.0}\"",
        ]);
    }

    #[test]
    fn float_cmp_coerce() {
        // Object with coerce method (use run_test_once to avoid JIT deopt issues)
        run_test_once(
            r#"
            class MyNum
              def initialize(n); @n = n; end
              def coerce(other); [other, @n.to_f]; end
            end
            obj = MyNum.new(2)
            1.5 <=> obj
            "#,
        );
        // Object without coerce -> nil
        run_test("1.5 <=> 'a'");
    }

    #[test]
    fn float_toi_nan_jit() {
        // The inlined `to_i` must not convert NaN (aarch64 `fcvtzs` gives 0).
        run_test_with_prelude(
            r#"
            res = []
            30.times { res << toi(1.5) << toi(-2.5) }
            [Float::NAN, Float::INFINITY, -Float::INFINITY].each do |v|
              res << begin; toi(v); rescue FloatDomainError => e; e.message; end
            end
            res
            "#,
            r#"
            def toi(x) = x.to_i
            "#,
        );
    }

    #[test]
    fn float_toi() {
        run_tests(&[
            "0.0.to_i",
            "(-0.0).to_i",
            "0.9.to_i",
            "(-0.9).to_i",
            "1.0.to_i",
            "(-1.0).to_i",
            "1234567890.5.to_i",
            "(-1234567890.5).to_i",
            // i63 boundary
            "(2.0**62 - 1).to_i",
            "(-(2.0**62)).to_i",
            // to_int alias
            "3.7.to_int",
            "(-3.7).to_int",
            // BigInt fallback (exceeds i63)
            "(2.0**62).to_i",
            "(-(2.0**62) - 1).to_i",
            "(2.0**63).to_i",
            "(1.0e18).to_i",
            "(-1.0e18).to_i",
            // NaN/Infinity raise FloatDomainError (tested through JIT warmup)
            "begin; Float::NAN.to_i; rescue => e; e.class.name; end",
            "begin; Float::INFINITY.to_i; rescue => e; e.class.name; end",
            "begin; (-Float::INFINITY).to_i; rescue => e; e.class.name; end",
        ]);
    }

    #[test]
    fn float_domain_errors() {
        // to_i/to_int raise FloatDomainError for NaN/Infinity
        run_test_error("Float::NAN.to_i");
        run_test_error("Float::INFINITY.to_i");
        run_test_error("(-Float::INFINITY).to_i");
        // floor/ceil/truncate raise for NaN/Infinity with ndigits=0
        run_test_error("Float::NAN.floor");
        run_test_error("Float::INFINITY.ceil");
    }

    // Fix 1: Float#round accepts half: keyword argument
    #[test]
    fn round_half_keyword() {
        run_tests(&[
            "2.5.round(half: :up)",
            "2.5.round(half: :down)",
            "2.5.round(half: :even)",
            "3.5.round(half: :up)",
            "3.5.round(half: :down)",
            "3.5.round(half: :even)",
            "(-2.5).round(half: :up)",
            "(-2.5).round(half: :down)",
            "(-2.5).round(half: :even)",
            "2.5.round(half: nil)",
            // half: with ndigits
            "5.55.round(1, half: :up)",
            "5.55.round(1, half: :down)",
            "5.55.round(1, half: :even)",
            "(-5.55).round(1, half: :up)",
            "(-5.55).round(1, half: :down)",
            "(-5.55).round(1, half: :even)",
        ]);
    }

    // Fix 1: Float#round half: with invalid mode raises ArgumentError
    #[test]
    fn round_half_invalid() {
        run_test_error("2.5.round(half: :invalid)");
    }

    // Fix 2: Float#round algorithm edge cases
    #[test]
    fn round_edge_cases() {
        run_tests(&[
            "(-0.49999999999999994).round",
            "42.0.round(308)",
            "1.0e307.round(2)",
            "0.42.round(2.0**30)",
            "0.42.round(2.0**23)",
            "(2.5e200).round(-200)",
            "(-2.5e200).round(-200)",
            "(2.4e200).round(-200)",
            "(-2.4e200).round(-200)",
            "120.0.round(-1)",
            "123456.78.round(-2)",
            "767573.1875850001.round(5)",
        ]);
    }

    // Fix 5: Float#<=> with infinite? objects
    #[test]
    fn float_cmp_infinite() {
        run_test(
            r#"
            obj = Object.new
            def obj.infinite?; 1; end
            Float::INFINITY <=> obj
            "#,
        );
        run_test(
            r#"
            obj = Object.new
            def obj.infinite?; -1; end
            Float::INFINITY <=> obj
            "#,
        );
        run_test(
            r#"
            obj = Object.new
            def obj.infinite?; nil; end
            Float::INFINITY <=> obj
            "#,
        );
    }

    // `infinite?` answered with something other than an Integer or nil:
    // its sign through `>` / `<` (CRuby's rb_cmpint), false as "finite",
    // and an object that also has `coerce` (Date::Infinity) is still
    // ordered by `infinite?`, which comes first.
    #[test]
    fn float_cmp_infinite_other_answers() {
        run_test(
            r#"
            def inf(v) = Object.new.tap { |o| o.define_singleton_method(:infinite?) { v } }
            [1.0, -2.5, 0.0, false, true].map { |v|
              [(Float::INFINITY <=> inf(v) rescue $!.class), (-Float::INFINITY <=> inf(v) rescue $!.class)]
            }
            "#,
        );
        run_test(
            r#"
            class Inf
              def initialize(d) = @d = d
              def infinite? = @d
              def coerce(other) = [-@d, @d]
            end
            [Float::INFINITY <=> Inf.new(1), Float::INFINITY <=> Inf.new(-1),
             -Float::INFINITY <=> Inf.new(1), -Float::INFINITY <=> Inf.new(-1),
             1.5 <=> Inf.new(1)]
            "#,
        );
    }

    // Fix 4: Float#<=> raises TypeError when coerce misbehaves
    #[test]
    fn float_cmp_coerce_typeerror() {
        run_test_error(
            r#"
            class BadCoerce
              def coerce(other); :not_an_array; end
            end
            1.0 <=> BadCoerce.new
            "#,
        );
    }

    // Fix 4: Float comparison operators propagate exceptions from coerce
    #[test]
    fn float_cmp_coerce_exception_propagation() {
        run_test_error(
            r#"
            class RaiseInCoerce
              def coerce(other)
                raise "coerce error"
              end
            end
            1.0 > RaiseInCoerce.new
            "#,
        );
        run_test_error(
            r#"
            class RaiseInCoerce
              def coerce(other)
                raise "coerce error"
              end
            end
            1.0 < RaiseInCoerce.new
            "#,
        );
    }

    // Fix 6: Float#to_s returns US-ASCII encoding
    #[test]
    fn float_to_s_encoding() {
        run_tests(&[
            "1.0.to_s.encoding.to_s",
            "(-0.0).to_s.encoding.to_s",
            "Float::NAN.to_s.encoding.to_s",
            "Float::INFINITY.to_s.encoding.to_s",
            "1.0.inspect.encoding.to_s",
            "6.0.quo(2)",
            "6.0.quo(2.0)",
            "1.0.eql?(1.0)",
            "1.0.eql?(1)",
            "1.0.eql?(1.1)",
            "Float::MIN",
            "Float::DIG",
            "Float::MANT_DIG",
            "Float::RADIX",
        ]);
    }

    #[test]
    fn float_coerce_string() {
        run_test(r#"1.0.coerce("2.5").inspect"#);
        run_test_error(r#"1.0.coerce("not_a_number")"#);
    }

    #[test]
    fn float_allocate_disabled() {
        run_test_error("Float.allocate");
        run_test_error("Float.new");
    }

    #[test]
    fn float_denominator_special() {
        run_tests(&[
            "Float::NAN.denominator",
            "Float::INFINITY.denominator",
            "(-Float::INFINITY).denominator",
            "1.5.denominator",
            "3.8.divmod(1)",
            "(-3.8).divmod(1)",
            "3.8.divmod(0.5)",
            "11.5.divmod(3)",
        ]);
    }

    #[test]
    fn float_eq_coerce_fallback() {
        run_test_with_prelude(
            "1.0 == Coercible.new",
            r#"
            class Coercible
              def ==(other); true; end
            end
            "#,
        );
        run_test_with_prelude(
            "1.0 === Coercible.new",
            r#"
            class Coercible
              def ==(other); true; end
            end
            "#,
        );
    }

    #[test]
    fn float_fdiv_complex() {
        run_test("8.0.fdiv(Complex(2, 1)).class");
        run_test_error("8.0.fdiv(Object.new)");
    }

    #[test]
    fn float_quo_complex() {
        run_test("8.0.quo(Complex(2, 1)).class");
    }

    #[test]
    fn float_fdiv() {
        run_tests(&["1.0.fdiv(2)", "1.0.fdiv(2.0)", "1.0.fdiv(0.5)"]);
        run_test_error("1.0.fdiv(:foo)");
    }

    #[test]
    fn float_rationalize() {
        run_tests(&[
            "3382729202.92822.rationalize",
            "0.3.rationalize(Rational(1,10))",
            "0.3.rationalize(0.05)",
            "0.3.rationalize(0.001)",
            "(-0.3).rationalize(Rational(1,10))",
            "(-0.3).rationalize(0.05)",
            "(-0.3).rationalize(0.001)",
            "0.0.rationalize",
        ]);
        run_test_error("Float::NAN.rationalize");
        run_test_error("Float::INFINITY.rationalize");
    }

    #[test]
    fn float_round_precision() {
        run_tests(&[
            "767573.1875850001.round(5)",
            "767573.1875850001.round(5, half: :up)",
            "767573.1875850001.round(5, half: :down)",
            "767573.1875850001.round(5, half: :even)",
            "(-767573.1875850001).round(5, half: :down)",
            "(-767573.1875850001).round(5, half: :even)",
            "767573.187585.round(5, half: :up)",
            "767573.187585.round(5, half: :down)",
            "767573.187585.round(5, half: :even)",
        ]);
    }

    #[test]
    fn float_negative_zero_in_jit() {
        // JIT code boxing an f64 result must keep the sign of -0.0 (#1660).
        run_test(
            r#"
            r = []
            50.times do
              x = 0.0
              r << (-1.0 * 0.0).to_s << (-x).to_s << (-5.2e-50 * 1e-300).to_s
              r << (0.0 * 1.0).to_s << (-0.0 + 0.0).to_s
            end
            r.uniq
            "#,
        );
    }
}
