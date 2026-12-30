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
    globals.define_builtin(FLOAT_CLASS, builtin_sig("div", DIV_FLOOR_SIG));
    globals.define_builtin_func(FLOAT_CLASS, "modulo", rem, 1);
    globals.define_builtin_func(FLOAT_CLASS, "divmod", divmod, 1);
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("==", EQ_SIG).inline_binary(float_cmp_gen(CmpKind::Eq)),
    );
    // `Float#===` is a distinct FuncId (not an alias); Eq semantics.
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("===", EQ_SIG).inline_binary(float_cmp_gen(CmpKind::Eq)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig(">=", GE_SIG).inline_binary(float_cmp_gen(CmpKind::Ge)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig(">", GT_SIG).inline_binary(float_cmp_gen(CmpKind::Gt)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("<=", LE_SIG).inline_binary(float_cmp_gen(CmpKind::Le)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("<", LT_SIG).inline_binary(float_cmp_gen(CmpKind::Lt)),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("<=>", CMP_SIG)
            .inline_binary(super::integer::numeric_cmp3_gen(FOpClass::Float)),
    );
    // `floor` / `ceil` / `truncate` are Ruby (builtins/float.rb): with no
    // digit count they are `__to_i` and a comparison, which the JIT
    // compiles in line; a count comes here.
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("__floor", FLOOR_SIG).private().serves("floor"),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("__ceil", CEIL_SIG).private().serves("ceil"),
    );
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("__truncate", TRUNCATE_SIG)
            .private()
            .serves("truncate"),
    );
    // `round` is Ruby too: a digit count or `half:` comes here as
    // (ndigits, half), 0 and nil when not given.
    globals.define_builtin(FLOAT_CLASS, builtin_sig("__round", ROUND_SIG).private());
    globals.define_builtin_func(FLOAT_CLASS, "finite?", finite, 0);
    globals.define_builtin_func(FLOAT_CLASS, "infinite?", infinite, 0);
    globals.define_builtin_func(FLOAT_CLASS, "nan?", nan, 0);
    // The half of `Float#__for_counted_q` (builtins/float.rb) that is
    // `Integer#__for_counted_q`.
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("__for_counted_num_q", super::integer::for_counted_q, 0)
            .private()
            .inline(inline_gen2!(super::integer::integer_for_counted_q)),
    );
    globals.define_builtin_func(FLOAT_CLASS, "abs", abs, 0);
    globals.define_builtin_alias(FLOAT_CLASS, "magnitude", "abs");
    globals.define_builtin(
        FLOAT_CLASS,
        builtin("angle", angle, 0).aliases(&["arg", "phase"]),
    );
    globals.define_builtin_func(FLOAT_CLASS, "next_float", next_float, 0);
    globals.define_builtin_func(FLOAT_CLASS, "prev_float", prev_float, 0);
    globals.define_builtin(FLOAT_CLASS, builtin_sig("quo", QUO_SIG));
    globals.define_builtin_func(FLOAT_CLASS, "eql?", float_eql, 0 + 1);
    globals.define_builtin_func(FLOAT_CLASS, "to_s", float_to_s, 0);
    globals.define_builtin_alias(FLOAT_CLASS, "inspect", "to_s");
    globals.define_builtin_func(FLOAT_CLASS, "to_r", float_to_r, 0);
    globals.define_builtin(
        FLOAT_CLASS,
        builtin_sig("rationalize", FLOAT_RATIONALIZE_SIG),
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
    arg0: Option<Value>,
) -> Result<Value> {
    let f = lfp.self_val().try_float().unwrap();
    // An epsilon that is given is asked for its `abs` before anything
    // else (`rb_flt_rationalize_with_prec`'s `f_abs`), so one that has
    // none — nil, a String — is a NoMethodError, whatever the receiver.
    let eps_arg = match arg0 {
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
pub(in crate::builtins) fn float_domain_error(globals: &Globals, msg: &str) -> MonorubyErr {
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
fn div_floor(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().try_float().unwrap();
    // CRuby has no `Float#div`: it is `Numeric#div` (`num_div`), a zero
    // check and `(self / other).floor`. The arithmetic below is that for
    // an Integer or a Float; anything else is asked.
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
fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // `_raw`: this *is* `Float#==`, so it must not re-dispatch `==`.
    let b = vm
        .eq_values_raw(globals, lfp.self_val(), arg0)?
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
fn cmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs: Value,
) -> Result<Value> {
    let lhs = lfp.self_val();
    if lhs.is_flonum()
        && rhs.is_flonum()
        && let (Some(l), Some(r)) = (lhs.try_float(), rhs.try_float())
    {
        return Ok(l.partial_cmp(&r).map_or(Value::nil(), Value::from_ord));
    }
    let ord = match (lhs.try_float(), super::super::op::num_cmp(lhs, rhs)) {
        (None, _) => unreachable!(),
        (Some(_), Some(ord)) => ord,
        (Some(lhs_f), None) => {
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
fn ge(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    crate::executor::op::cmp_ge_values_raw(vm, globals, lfp.self_val(), arg0, false)
        .ok_or_else(|| vm.take_error())
}

///
/// ### Integer#>
///
/// - self > other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3e.html]
#[monoruby_builtin]
fn gt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    crate::executor::op::cmp_gt_values_raw(vm, globals, lfp.self_val(), arg0, false)
        .ok_or_else(|| vm.take_error())
}

///
/// ### Integer#<=
///
/// - self <= other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3c=3d.html]
#[monoruby_builtin]
fn le(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    crate::executor::op::cmp_le_values_raw(vm, globals, lfp.self_val(), arg0, false)
        .ok_or_else(|| vm.take_error())
}

///
/// ### Integer#<
///
/// - self < other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3c.html]
#[monoruby_builtin]
fn lt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    crate::executor::op::cmp_lt_values_raw(vm, globals, lfp.self_val(), arg0, false)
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
fn floor(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    ndigits: i64,
) -> Result<Value> {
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
fn ceil(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    ndigits: i64,
) -> Result<Value> {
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
fn truncate(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    ndigits: i64,
) -> Result<Value> {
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
fn round(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    ndigits: i64,
    half: Value,
) -> Result<Value> {
    // The `half:` keyword, as builtins/float.rb hands it here.
    let half = parse_half_mode(vm, globals, half)?;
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
fn quo(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().try_float().unwrap();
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
    Ok(Value::float(lhs.ruby_div(&rhs_f)))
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
mod tests;
