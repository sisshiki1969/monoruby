//
// Binary operations.
//

use super::*;

use num::{BigInt, Signed, ToPrimitive, Zero};
use paste::paste;
use std::ops::{Add, BitAnd, BitOr, BitXor, Mul, Shl, Shr, Sub};

/// CRuby's `rb_num_coerce_bin(lhs, rhs, op)`: `rhs.coerce(lhs)` (asked as
/// `rb_check_funcall` asks, see [`crate::value::coerce::do_coerce`])
/// supplies the two operands `op` is applied to. A `rhs` that does not
/// coerce is `"<rhs> can't be coerced into <type_name>"`.
///
/// Both calls are made at the operator (`Executor::at_site_pc`): reached
/// from an operator's generic helper, `caller` sees its line, as it sees
/// the line of the operator under CRuby's `Integer#+` frame. Reached from
/// the builtin's body, the pc is a stale one nobody reads.
pub(crate) fn try_coerce_and_apply(
    vm: &mut Executor,
    globals: &mut Globals,
    op: IdentId,
    lhs: Value,
    rhs: Value,
    type_name: &'static str,
) -> Option<Value> {
    let site_pc = vm.site_pc();
    match vm.at_site_pc(site_pc, |vm| {
        crate::value::coerce::do_coerce(vm, globals, lhs, rhs, false)
    }) {
        Ok(Some((x, y))) => {
            vm.at_site_pc(site_pc, |vm| vm.invoke_method_simple(globals, op, x, &[y]))
        }
        Ok(None) => {
            let err = MonorubyErr::cant_coerced_into(globals, op, rhs, type_name);
            vm.set_error(err);
            None
        }
        Err(err) => {
            // coerce raised an error — propagate it (CRuby behavior)
            vm.set_error(err);
            None
        }
    }
}

/// Is `rhs` a real number for the purpose of `Complex#+/-/*`? Mirrors CRuby's
/// `k_numeric_p(rhs) && f_real_p(rhs)`: built-in Integer/Float/Rational, or a
/// Numeric subclass whose `real?` returns true. Errors from `real?` propagate.
fn rhs_is_real_numeric(vm: &mut Executor, globals: &mut Globals, rhs: Value) -> Result<bool> {
    match rhs.unpack() {
        RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_) => return Ok(true),
        _ => {}
    }
    if rhs.try_rational().is_some() {
        return Ok(true);
    }
    let numeric = match globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Numeric"))
    {
        Some(v) => v.as_class_id(),
        None => return Ok(false),
    };
    if !rhs.is_kind_of(&globals.store, numeric) {
        return Ok(false);
    }
    let real_q_id = IdentId::get_id("real?");
    if globals.check_method(rhs, real_q_id).is_none() {
        return Ok(false);
    }
    Ok(vm
        .invoke_method_inner(globals, real_q_id, rhs, &[], None, None)?
        .as_bool())
}

/// `Complex op real` for an Integer or Float operand, as CRuby's
/// `nucomp_add` / `nucomp_sub` / `rb_complex_mul` compute it: the real part
/// alone for `+` / `-`, each part for `*` — so `Complex(1.5, 2) * 2` is
/// `(3.0+4i)`, the imaginary part still an Integer.
/// A Complex operand with a part that is neither an Integer nor a Float
/// (`Complex(1r/3, 1r/2) + 1`): out of line, the operators' `Real`
/// arithmetic is the common case.
#[cold]
#[inline(never)]
fn complex_exact_parts(
    vm: &mut Executor,
    globals: &mut Globals,
    op: IdentId,
    lhs: Value,
    rhs: Value,
) -> Option<Value> {
    match crate::builtins::complex_exact_parts_op(vm, globals, op, lhs, rhs) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

fn complex_with_real(op: IdentId, c: &num::complex::Complex<Real>, r: Real) -> Value {
    let (re, im) = (c.re, c.im);
    if op == IdentId::_MUL {
        Value::complex(re * r, im * r)
    } else if op == IdentId::_ADD {
        Value::complex(re + r, im)
    } else {
        Value::complex(re - r, im)
    }
}

/// CRuby's `Complex#+/-/*` for a RHS that is not a built-in Integer/Float/
/// BigInt/Complex (i.e. Rational, a Numeric subclass, or an object needing
/// coercion). A real numeric RHS is applied component-wise — only the real
/// part for `+`/`-`, both parts for `*` — exactly as CRuby's `f_addsub` /
/// `rb_complex_mul`. Everything else goes through the coerce protocol.
fn complex_real_op(
    vm: &mut Executor,
    globals: &mut Globals,
    op: IdentId,
    lhs: Value,
    rhs: Value,
) -> Option<Value> {
    let is_real = match rhs_is_real_numeric(vm, globals, rhs) {
        Ok(b) => b,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    if !is_real {
        return try_coerce_and_apply(vm, globals, op, lhs, rhs, "Complex");
    }
    let c = lhs.try_complex().unwrap();
    let (re, im) = (c.re().get(), c.im().get());
    let new_re = vm.invoke_method_simple(globals, op, re, &[rhs])?;
    let new_im = if op == IdentId::_MUL {
        // `new_re` can be a fresh heap numeric only this Rust local
        // references while the imaginary-part dispatch runs — root it.
        vm.with_temp_scope(|vm| {
            vm.temp_push(new_re);
            vm.invoke_method_simple(globals, op, im, &[rhs])
        })?
    } else {
        im
    };
    let re_r = match Real::try_from(globals, new_re) {
        Ok(r) => r,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    let im_r = match Real::try_from(globals, new_im) {
        Ok(r) => r,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    Some(Value::complex(re_r, im_r))
}

/// CRuby's `rb_num_coerce_bit` for the bitwise operators of Integer
/// (`&`, `|`, `^`): `rhs.coerce(lhs)` answers `[x, y]`, and `x.op(y)` is
/// asked with `rb_check_funcall`. A `rhs` that does not coerce, or an
/// `x` that has no such operator, is `"<rhs> can't be coerced into
/// Integer"`.
pub(crate) fn try_coerce_and_apply_bit(
    vm: &mut Executor,
    globals: &mut Globals,
    op: IdentId,
    lhs: Value,
    rhs: Value,
) -> Option<Value> {
    // As in `try_coerce_and_apply`.
    let site_pc = vm.site_pc();
    match vm.at_site_pc(site_pc, |vm| {
        crate::value::coerce::do_coerce(vm, globals, lhs, rhs, false)
    }) {
        Ok(Some((x, y))) => {
            // `num_funcall_bit_1`: the operator is asked of the coerced
            // receiver with `rb_check_funcall`; one that has no such
            // operator (a Float) is the failure, shown for the original
            // operand. The pair is all that holds `x` and `y`, and a
            // redefined `respond_to?` runs before the operator's frame
            // holds them.
            let temp = vm.temp_len();
            vm.temp_push(x);
            vm.temp_push(y);
            let res = vm.at_site_pc(site_pc, |vm| {
                crate::value::coerce::check_funcall_args(vm, globals, x, op, &[y])
            });
            vm.temp_clear(temp);
            match res {
                Ok(Some(v)) => Some(v),
                Ok(None) => {
                    let err = MonorubyErr::typeerr(format!(
                        "{} can't be coerced into Integer",
                        rhs.coerce_failed_name(&globals.store),
                    ))
                    .quoting(&globals.store, rhs);
                    vm.set_error(err);
                    None
                }
                Err(err) => {
                    vm.set_error(err);
                    None
                }
            }
        }
        Ok(None) => {
            let err = MonorubyErr::cant_coerced_into(globals, op, rhs, "Integer");
            vm.set_error(err);
            None
        }
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

macro_rules! binop_values {
    (($op:ident, $op_str:expr)) => {
        paste! {
            /// Guarded entry for callers that skipped the method lookup —
            /// the VM and JIT generic paths. The VM's assembly handled
            /// fixnum/fixnum before calling here; every arm of the
            /// implementation answers a *non*-fixnum receiver (BigInt /
            /// Float / Complex) without a lookup, so it is only sound while
            /// that receiver's operator is still the builtin. One bool for a
            /// program that redefines nothing.
            pub(crate) extern "C" fn [<$op _values>](
                vm: &mut Executor,
                globals: &mut Globals,
                lhs: Value,
                rhs: Value,
                is_func_call: bool,
            ) -> Option<Value> {
                if vm.dispatch_redefined_op(globals, lhs.class(), $op_str) {
                    return vm.invoke_method_at_site(globals, $op_str, is_func_call, lhs, &[rhs]);
                }
                [<$op _values_raw>](vm, globals, lhs, rhs, is_func_call)
            }

            /// The operator itself — the body of the builtin `Integer#<op>`
            /// / `Float#<op>` / `Complex#<op>`. Reached only through a real
            /// lookup, so it must not consult the basic-op flag: an alias of
            /// the original would otherwise dispatch the name straight back
            /// to the redefinition and recurse forever.
            pub(crate) extern "C" fn [<$op _values_raw>](
                vm: &mut Executor,
                globals: &mut Globals,
                lhs: Value,
                rhs: Value,
                is_func_call: bool,
            ) -> Option<Value> {
                // Integer operands answered here rather than through
                // `RealKind`, whose `try_from` clones a BigInt receiver.
                // Two 128-bit Integers (fixnums, or Bignums held inline —
                // `rvalue::BignumInner`) compute in `i128`, before `unpack`
                // would ask either for a `BigInt`.
                if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
                    return Some(match l.[<checked_ $op>](r) {
                        Some(c) => Value::from_i128(c),
                        None => Value::bigint(BigInt::from(l).$op(BigInt::from(r))),
                    });
                }
                match (lhs.unpack(), rhs.unpack()) {
                    (RV::Fixnum(l), RV::Fixnum(r)) => {
                        return Some(match l.[<checked_ $op>](r) {
                            Some(c) => Value::integer(c),
                            None => Value::bigint(BigInt::from(l).$op(BigInt::from(r))),
                        })
                    }
                    (RV::BigInt(l), RV::Fixnum(r)) => {
                        return Some(Value::bigint(l.$op(BigInt::from(r))))
                    }
                    (RV::Fixnum(l), RV::BigInt(r)) => {
                        return Some(Value::bigint(BigInt::from(l).$op(r)))
                    }
                    (RV::BigInt(l), RV::BigInt(r)) => return Some(Value::bigint(l.$op(r))),
                    _ => {}
                }
                match (RealKind::try_from(lhs), RealKind::try_from(rhs)) {
                    (Some(lhs), Some(rhs)) => return Some((lhs.$op(rhs)).into()),
                    _ => {}
                }
                let v = match (lhs.unpack(), rhs.unpack()) {
                    // A Complex with a Rational part computes through the
                    // parts' own operators.
                    (RV::Complex(l), RV::Complex(r))
                        if crate::builtins::complex_has_exact_part(l)
                            || crate::builtins::complex_has_exact_part(r) =>
                    {
                        return complex_exact_parts(vm, globals, $op_str, lhs, rhs);
                    }
                    (RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_), RV::Complex(r))
                        if crate::builtins::complex_has_exact_part(r) =>
                    {
                        return complex_exact_parts(vm, globals, $op_str, lhs, rhs);
                    }
                    (RV::Complex(l), RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_))
                        if crate::builtins::complex_has_exact_part(l) =>
                    {
                        return complex_exact_parts(vm, globals, $op_str, lhs, rhs);
                    }
                    // `fix_plus` / `fix_mul` hand a Complex operand to
                    // the Complex's own operator, operands swapped.
                    (RV::Fixnum(lhs), RV::Complex(rhs)) if $op_str != IdentId::_SUB => {
                        complex_with_real($op_str, rhs, Real::from(lhs))
                    }
                    (RV::Fixnum(lhs), RV::Complex(rhs)) => {
                        let lhs = num::complex::Complex::from(Real::from(lhs));
                        Value::complex_from(lhs.$op(rhs))
                    }
                    (RV::BigInt(lhs), RV::Complex(rhs)) => {
                        let lhs = num::complex::Complex::from(Real::from(lhs.clone()));
                        let v = lhs.$op(rhs);
                        if $op_str == IdentId::_MUL && crate::builtins::complex_product_has_nan(&v) {
                            return Some(crate::builtins::complex_safe_mul(&lhs, rhs));
                        }
                        Value::complex_from(v)
                    }
                    (RV::Fixnum(_) | RV::BigInt(_), _) => {
                        return try_coerce_and_apply(vm, globals, $op_str, lhs, rhs, "Integer");
                    }

                    (RV::Float(lhs), RV::Complex(rhs)) => {
                        let lhs = num::complex::Complex::from(Real::from(lhs));
                        let v = lhs.$op(rhs);
                        if $op_str == IdentId::_MUL && crate::builtins::complex_product_has_nan(&v) {
                            return Some(crate::builtins::complex_safe_mul(&lhs, rhs));
                        }
                        Value::complex_from(v)
                    }
                    (RV::Float(_), _) => {
                        return try_coerce_and_apply(vm, globals, $op_str, lhs, rhs, "Float");
                    }
                    (RV::Complex(lhs), RV::Fixnum(rhs)) => {
                        complex_with_real($op_str, lhs, Real::from(rhs))
                    }
                    (RV::Complex(lhs), RV::BigInt(rhs)) => {
                        complex_with_real($op_str, lhs, Real::from(rhs.clone()))
                    }
                    (RV::Complex(lhs), RV::Float(rhs)) => {
                        complex_with_real($op_str, lhs, Real::from(rhs))
                    }
                    (RV::Complex(lhs), RV::Complex(rhs)) => {
                        let v = lhs.$op(rhs);
                        // An infinite part times a zero is taken for its
                        // sign (`comp_mul`'s `safe_mul`).
                        if $op_str == IdentId::_MUL && crate::builtins::complex_product_has_nan(&v) {
                            return Some(crate::builtins::complex_safe_mul(lhs, rhs));
                        }
                        Value::complex_from(v)
                    }
                    (RV::Complex(_), _) => {
                        return complex_real_op(vm, globals, $op_str, lhs, rhs);
                    }
                    _ => {
                        // Original receiver `lhs`: honor the call site's
                        // func-call flag (a private operator is callable only
                        // from `self OP x`).
                        return vm.invoke_method_at_site(globals, $op_str, is_func_call, lhs, &[rhs]);
                    }
                };
                Some(v)
            }
        }
    };
    (($op1:ident, $op_str1:expr), $(($op2:ident, $op_str2:expr)),+) => {
        binop_values!(($op1, $op_str1));
        binop_values!($(($op2, $op_str2)),+);
    };
}

binop_values!(
    (add, IdentId::_ADD),
    (sub, IdentId::_SUB),
    (mul, IdentId::_MUL)
);

/// Wrap a hand-written basic-op implementation in its guarded entry point,
/// for the callers that reach the operator without a method lookup. The
/// implementation itself stays unguarded — it is the builtin's body, and
/// re-dispatching the name from inside it would recurse forever when an
/// alias of the original is called. Same split as `binop_values!`.
macro_rules! bop_entry {
    ($name:ident, $raw:ident, $op:expr) => {
        pub(crate) extern "C" fn $name(
            vm: &mut Executor,
            globals: &mut Globals,
            lhs: Value,
            rhs: Value,
            is_func_call: bool,
        ) -> Option<Value> {
            if vm.dispatch_redefined_op(globals, lhs.class(), $op) {
                return vm.invoke_method_at_site(globals, $op, is_func_call, lhs, &[rhs]);
            }
            $raw(vm, globals, lhs, rhs, is_func_call)
        }
    };
}

bop_entry!(div_values, div_values_raw, IdentId::_DIV);

pub(crate) extern "C" fn div_values_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    // Two 128-bit Integers: floor division in `i128` (see `add_values_raw`).
    if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
        if r == 0 {
            vm.err_divide_by_zero();
            return None;
        }
        if let Some(q) = i128_floor_div(l, r) {
            return Some(Value::from_i128(q));
        }
    }
    match (RealKind::try_from(lhs), RealKind::try_from(rhs)) {
        (Some(lhs), Some(rhs)) => {
            if rhs.check_zero_div() && !lhs.is_float() {
                vm.err_divide_by_zero();
                return None;
            } else {
                return Some((lhs.ruby_div(&rhs)).into());
            }
        }
        _ => {}
    }
    match (lhs.unpack(), rhs.unpack()) {
        // Complex on the left: dispatch to `Complex#/` (handles Complex/Complex,
        // Complex/real, and the coerce fallback with exact Rational arithmetic).
        (RV::Complex(_), _) => vm.invoke_method_simple(globals, IdentId::_DIV, lhs, &[rhs]),
        // real / Complex (and real / non-real): use the coerce protocol, which
        // wraps the real operand into a Complex and re-dispatches to `Complex#/`.
        (RV::Float(_), _) => try_coerce_and_apply(vm, globals, IdentId::_DIV, lhs, rhs, "Float"),
        (RV::Fixnum(_) | RV::BigInt(_), _) => {
            try_coerce_and_apply(vm, globals, IdentId::_DIV, lhs, rhs, "Integer")
        }
        _ => vm.invoke_method_at_site(globals, IdentId::_DIV, is_func_call, lhs, &[rhs]),
    }
}

bop_entry!(rem_values, rem_values_raw, IdentId::_REM);

pub(crate) extern "C" fn rem_values_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    // Two 128-bit Integers: remainder in `i128` (see `add_values_raw`).
    if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
        if r == 0 {
            vm.err_divide_by_zero();
            return None;
        }
        if let Some(m) = i128_floor_rem(l, r) {
            return Some(Value::from_i128(m));
        }
    }
    match (RealKind::try_from(lhs), RealKind::try_from(rhs)) {
        (Some(lhs), Some(rhs)) => {
            // For modulo, both integer zero and float zero raise ZeroDivisionError
            if rhs.check_zero_div() || rhs.is_float_zero() {
                vm.err_divide_by_zero();
                return None;
            } else {
                return Some((lhs.ruby_mod(&rhs)).into());
            }
        }
        _ => {}
    }
    // Complex has no `%` (`Init_Complex` undefines it): a Complex on the
    // left is a NoMethodError, and one on the right is reached through
    // `coerce`, which makes the left operand a Complex with the same
    // outcome.
    match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(_) | RV::BigInt(_), _) => {
            try_coerce_and_apply(vm, globals, IdentId::_REM, lhs, rhs, "Integer")
        }
        (RV::Float(_), _) => try_coerce_and_apply(vm, globals, IdentId::_REM, lhs, rhs, "Float"),
        _ => vm.invoke_method_at_site(globals, IdentId::_REM, is_func_call, lhs, &[rhs]),
    }
}

/// Maximum result size in bits for integer exponentiation (16 GB on 64-bit).
/// Matches CRuby's BIGLEN_LIMIT in bignum.c.
const BIGLEN_LIMIT: u64 = 1u64 << 34;

/// Check if the result of base ** exp would exceed the size limit.
/// Returns true if the exponentiation is safe to perform.
fn check_pow_limit(base_bits: u64, exp: u64) -> bool {
    base_bits <= BIGLEN_LIMIT
        && exp <= BIGLEN_LIMIT
        && base_bits
            .checked_mul(exp)
            .map_or(false, |v| v <= BIGLEN_LIMIT)
}

pub(crate) extern "C" fn pow_ii(lhs: i64, rhs: i64, vm: &mut Executor) -> Option<Value> {
    if let Ok(rhs) = i32::try_from(rhs) {
        if rhs < 0 {
            if lhs == 0 {
                vm.set_error(MonorubyErr::divide_by_zero());
                return None;
            }
            if lhs == 1 {
                return Some(Value::integer(1));
            }
            if lhs == -1 {
                return Some(Value::integer(if (-rhs) & 1 == 1 { -1 } else { 1 }));
            }
            // a ** -n = Rational(1, a**n) for |a| > 1
            let neg_rhs = (-rhs) as u32;
            let denom = BigInt::from(lhs).pow(neg_rhs);
            return Some(Value::rational(1, denom));
        }
        let rhs = rhs as u32;
        match lhs.checked_pow(rhs) {
            Some(res) => Some(Value::integer(res)),
            None => {
                let base_bits = 64 - lhs.unsigned_abs().leading_zeros() as u64;
                if !check_pow_limit(base_bits, rhs as u64) {
                    vm.set_error(MonorubyErr::exponent_is_too_large());
                    return None;
                }
                Some(Value::bigint(BigInt::from(lhs).pow(rhs)))
            }
        }
    } else {
        vm.set_error(MonorubyErr::exponent_is_too_large());
        return None;
    }
}

pub(crate) extern "C" fn pow_ff(lhs: f64, rhs: f64) -> Value {
    let result = lhs.powf(rhs);
    if result.is_nan() && lhs < 0.0 {
        let abs_result = (-lhs).powf(rhs);
        let theta = rhs * std::f64::consts::PI;
        let re = abs_result * theta.cos();
        let im = abs_result * theta.sin();
        Value::complex(re, im)
    } else {
        Value::float(result)
    }
}

/// Float modulo with Ruby's floor-mod semantics.
///
/// Called by the JIT's inline `Float#%` and `Integer % Float`
/// (`AbstractState::float_rem`), which keep a zero divisor away from it.
pub(crate) extern "C" fn rem_ff(lhs: f64, rhs: f64) -> f64 {
    lhs.ruby_mod(&rhs)
}

// TODO: support rhs < 0.
bop_entry!(pow_values, pow_values_raw, IdentId::_POW);

pub(crate) extern "C" fn pow_values_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    let v = match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(lhs), RV::Fixnum(rhs)) => pow_ii(lhs, rhs, vm)?,
        (RV::Fixnum(lhs), RV::BigInt(rhs)) => {
            // Special cases: 1**n == 1, (-1)**n == 1 or -1
            if lhs == 1 {
                Value::integer(1)
            } else if lhs == -1 {
                Value::integer(if rhs.bit(0) { -1 } else { 1 })
            } else if lhs == 0 {
                if rhs.is_positive() {
                    Value::integer(0)
                } else {
                    vm.set_error(MonorubyErr::divide_by_zero());
                    return None;
                }
            } else {
                vm.set_error(MonorubyErr::exponent_is_too_large());
                return None;
            }
        }
        (RV::Fixnum(lhs), RV::Float(rhs)) => pow_ff(lhs as f64, rhs),
        (RV::BigInt(lhs), RV::Fixnum(rhs)) => {
            if rhs < 0 {
                if lhs.is_zero() {
                    vm.set_error(MonorubyErr::divide_by_zero());
                    return None;
                }
                if *lhs == BigInt::from(1) {
                    Value::integer(1)
                } else if *lhs == BigInt::from(-1) {
                    Value::integer(if (-rhs) & 1 == 1 { -1 } else { 1 })
                } else {
                    let neg_rhs = (-rhs) as u32;
                    let denom = lhs.pow(neg_rhs);
                    Value::rational(1, denom)
                }
            } else {
                let base_bits = lhs.bits();
                if !check_pow_limit(base_bits, rhs as u64) {
                    vm.set_error(MonorubyErr::exponent_is_too_large());
                    return None;
                }
                if let Ok(rhs) = u32::try_from(rhs) {
                    Value::bigint(lhs.pow(rhs))
                } else {
                    vm.set_error(MonorubyErr::exponent_is_too_large());
                    return None;
                }
            }
        }
        (RV::BigInt(lhs), RV::BigInt(rhs)) => {
            if *lhs == BigInt::from(1) {
                Value::integer(1)
            } else if *lhs == BigInt::from(-1) {
                Value::integer(if rhs.bit(0) { -1 } else { 1 })
            } else if lhs.is_zero() {
                if rhs.is_positive() {
                    Value::integer(0)
                } else {
                    vm.set_error(MonorubyErr::divide_by_zero());
                    return None;
                }
            } else {
                vm.set_error(MonorubyErr::exponent_is_too_large());
                return None;
            }
        }
        (RV::BigInt(lhs), RV::Float(rhs)) => pow_ff(lhs.to_f64().unwrap(), rhs),
        (RV::Fixnum(_) | RV::BigInt(_), _) => {
            return try_coerce_and_apply(vm, globals, IdentId::_POW, lhs, rhs, "Integer");
        }

        (RV::Float(lhs), RV::Fixnum(rhs)) => {
            //if let Ok(rhs) = i32::try_from(rhs) {
            pow_ff(lhs, rhs as f64)
            //} else {
            //    Value::new_float(lhs.powf(rhs as f64))
            //}
        }
        (RV::Float(lhs), RV::BigInt(rhs)) => pow_ff(lhs, rhs.to_f64().unwrap()),
        (RV::Float(lhs), RV::Float(rhs)) => pow_ff(lhs, rhs),
        (RV::Float(_), _) => {
            return try_coerce_and_apply(vm, globals, IdentId::_POW, lhs, rhs, "Float");
        }
        _ => {
            return vm.invoke_method_at_site(globals, IdentId::_POW, is_func_call, lhs, &[rhs]);
        }
    };
    Some(v)
}

macro_rules! int_binop_values {
    (($op:ident, $op_str:expr)) => {
        paste! {
            pub(crate) extern "C" fn [<$op _values>](
                vm: &mut Executor,
                globals: &mut Globals,
                lhs: Value,
                rhs: Value,
                is_func_call: bool,
            ) -> Option<Value> {
                // Fixnum and BigInt receivers are answered below without a
                // lookup. Unlike the arithmetic ops these have no assembly
                // fast path at all — the VM calls straight here — so this
                // check is the only thing standing between a redefined
                // `Integer#&` and a wrong answer.
                if vm.dispatch_redefined_op(globals, lhs.class(), $op_str) {
                    return vm.invoke_method_at_site(globals, $op_str, is_func_call, lhs, &[rhs]);
                }
                // Two 128-bit Integers compute in `i128` (see `add_values_raw`).
                if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
                    return Some(Value::from_i128(l.$op(r)));
                }
                let v = match (lhs.unpack(), rhs.unpack()) {
                    (RV::Fixnum(lhs), RV::Fixnum(rhs)) => Value::integer(lhs.$op(&rhs)),
                    (RV::Fixnum(lhs), RV::BigInt(rhs)) => Value::bigint(BigInt::from(lhs).$op(rhs)),
                    (RV::BigInt(lhs), RV::Fixnum(rhs)) => Value::bigint(lhs.$op(BigInt::from(rhs))),
                    (RV::BigInt(lhs), RV::BigInt(rhs)) => Value::bigint(lhs.$op(rhs)),
                    (RV::Fixnum(_) | RV::BigInt(_), _) => {
                        // CRuby-compatible: call coerce, then re-dispatch.
                        // If coerced lhs is not Integer, raise TypeError.
                        return try_coerce_and_apply_bit(vm, globals, $op_str, lhs, rhs);
                    }
                    _ => {
                        return vm.invoke_method_at_site(globals, $op_str, is_func_call, lhs, &[rhs]);
                    }
                };
                Some(v)
            }
        }
    };
    (($op1:ident, $op_str1:expr), $(($op2:ident, $op_str2:expr)),+) => {
        int_binop_values!(($op1, $op_str1));
        int_binop_values!($(($op2, $op_str2)),+);
    };
}

int_binop_values!(
    (bitor, IdentId::_BOR),
    (bitand, IdentId::_BAND),
    (bitxor, IdentId::_BXOR)
);

bop_entry!(shr_values, shr_values_raw, IdentId::_SHR);

pub(crate) extern "C" fn shr_values_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    // A 128-bit Integer shifted by a small amount computes in `i128` (see
    // `add_values_raw`); a wider shift falls through to the BigInt paths.
    if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.try_fixnum())
        && let Some(v) = i128_shift(l, -r)
    {
        return Some(v);
    }
    let v = match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(lhs), RV::Fixnum(rhs)) => {
            if rhs >= 0 {
                safe_int_shr(lhs, rhs as u64)
            } else {
                safe_int_shl(lhs, (-rhs) as u64, vm)?
            }
        }
        (RV::BigInt(lhs), RV::Fixnum(rhs)) => {
            if rhs >= 0 {
                safe_bigint_shr(lhs, rhs as u64)
            } else {
                safe_bigint_shl(lhs, (-rhs) as u64, vm)?
            }
        }
        // n >> bignum: if bignum > 0, shift right by huge amount => 0 or -1;
        // if bignum < 0, shift left by huge amount => RangeError (too large)
        (RV::Fixnum(lhs), RV::BigInt(rhs)) => {
            if rhs.is_positive() {
                Value::integer(if lhs >= 0 { 0 } else { -1 })
            } else if lhs == 0 {
                Value::integer(0)
            } else {
                vm.set_error(MonorubyErr::rangeerr("shift width too big"));
                return None;
            }
        }
        (RV::BigInt(lhs), RV::BigInt(rhs)) => {
            if rhs.is_positive() {
                Value::integer(if lhs.is_negative() { -1 } else { 0 })
            } else if lhs.is_zero() {
                Value::integer(0)
            } else {
                vm.set_error(MonorubyErr::rangeerr("shift width too big"));
                return None;
            }
        }
        (RV::Fixnum(_) | RV::BigInt(_), _) => {
            // >> requires to_int conversion (not coerce), supports BigInt shift amounts.
            // The conversion's own error is the message (CRuby's rb_to_int:
            // "no implicit conversion of Symbol into Integer").
            match rhs.coerce_to_int(vm, globals) {
                Ok(rhs_int) => return shr_values(vm, globals, lhs, rhs_int, is_func_call).into(),
                Err(err) => {
                    vm.set_error(err);
                    return None;
                }
            }
        }
        _ => {
            return vm.invoke_method_at_site(globals, IdentId::_SHR, is_func_call, lhs, &[rhs]);
        }
    };
    Some(v)
}

bop_entry!(shl_values, shl_values_raw, IdentId::_SHL);

pub(crate) extern "C" fn shl_values_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    // See `shr_values_raw`.
    if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.try_fixnum())
        && let Some(v) = i128_shift(l, r)
    {
        return Some(v);
    }
    let v = match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(lhs), RV::Fixnum(rhs)) => {
            if rhs >= 0 {
                safe_int_shl(lhs, rhs as u64, vm)?
            } else {
                safe_int_shr(lhs, (-rhs) as u64)
            }
        }
        (RV::BigInt(lhs), RV::Fixnum(rhs)) => {
            if rhs >= 0 {
                safe_bigint_shl(lhs, rhs as u64, vm)?
            } else {
                safe_bigint_shr(lhs, (-rhs) as u64)
            }
        }
        // n << bignum: if bignum > 0, shift left by huge amount => RangeError (or 0 if n==0);
        // if bignum < 0, shift right by huge amount => 0 or -1
        (RV::Fixnum(lhs), RV::BigInt(rhs)) => {
            if rhs.is_positive() {
                if lhs == 0 {
                    Value::integer(0)
                } else {
                    vm.set_error(MonorubyErr::rangeerr("shift width too big"));
                    return None;
                }
            } else {
                Value::integer(if lhs >= 0 { 0 } else { -1 })
            }
        }
        (RV::BigInt(lhs), RV::BigInt(rhs)) => {
            if rhs.is_positive() {
                if lhs.is_zero() {
                    Value::integer(0)
                } else {
                    vm.set_error(MonorubyErr::rangeerr("shift width too big"));
                    return None;
                }
            } else {
                Value::integer(if lhs.is_negative() { -1 } else { 0 })
            }
        }
        (RV::Fixnum(_) | RV::BigInt(_), _) => {
            // << requires to_int conversion (not coerce), supports BigInt shift amounts.
            // The conversion's own error is the message (CRuby's rb_to_int:
            // "no implicit conversion of Symbol into Integer").
            match rhs.coerce_to_int(vm, globals) {
                Ok(rhs_int) => return shl_values(vm, globals, lhs, rhs_int, is_func_call).into(),
                Err(err) => {
                    vm.set_error(err);
                    return None;
                }
            }
        }
        _ => {
            return vm.invoke_method_at_site(globals, IdentId::_SHL, is_func_call, lhs, &[rhs]);
        }
    };
    Some(v)
}

/// Safe shift helpers that handle shift amounts > 32 bits without truncation.
///
/// `lhs << amount` (a negative *amount* shifts right) in `i128`, when the
/// result fits one: a right shift by any amount (saturating to `0` / `-1`
/// past 127 bits), a left shift whose high bits survive the shift back.
/// `None` otherwise, for the BigInt paths.
///
#[inline]
pub(crate) fn i128_shift(lhs: i128, amount: i64) -> Option<Value> {
    if amount >= 0 {
        if amount >= 128 {
            return (lhs == 0).then(|| Value::integer(0));
        }
        let res = lhs << amount;
        (res >> amount == lhs).then(|| Value::from_i128(res))
    } else {
        let amount = amount.unsigned_abs();
        Some(if amount >= 128 {
            Value::integer(if lhs < 0 { -1 } else { 0 })
        } else {
            Value::from_i128(lhs >> amount)
        })
    }
}

/// Ruby's `/` on Integers: the quotient rounded toward negative infinity.
/// `None` only for `i128::MIN / -1`. *rhs* must not be `0`.
#[inline]
pub(crate) fn i128_floor_div(lhs: i128, rhs: i128) -> Option<i128> {
    let q = lhs.checked_div(rhs)?;
    let m = lhs % rhs;
    Some(if m != 0 && ((m < 0) != (rhs < 0)) { q - 1 } else { q })
}

/// Ruby's `%` on Integers: the remainder with the divisor's sign. `None`
/// only for `i128::MIN % -1`. *rhs* must not be `0`.
#[inline]
pub(crate) fn i128_floor_rem(lhs: i128, rhs: i128) -> Option<i128> {
    let m = lhs.checked_rem(rhs)?;
    Some(if m != 0 && ((m < 0) != (rhs < 0)) { m + rhs } else { m })
}

fn safe_int_shr(lhs: i64, rhs: u64) -> Value {
    if rhs >= 64 {
        Value::integer(if lhs >= 0 { 0 } else { -1 })
    } else {
        Value::integer(
            lhs.checked_shr(rhs as u32)
                .unwrap_or(if lhs >= 0 { 0 } else { -1 }),
        )
    }
}

fn safe_int_shl(lhs: i64, rhs: u64, vm: &mut Executor) -> Option<Value> {
    if rhs > u32::MAX as u64 {
        if lhs == 0 {
            Some(Value::integer(0))
        } else {
            vm.set_error(MonorubyErr::rangeerr("shift width too big"));
            None
        }
    } else {
        let rhs = rhs as u32;
        // `checked_shl` only fails when `rhs >= 64`; it silently drops the high
        // bits on an i64 value overflow (e.g. `5 << 62`). Detect lost bits by
        // shifting back: if `(lhs << rhs) >> rhs == lhs`, the result is exact and
        // fits in i64; otherwise promote to Bignum.
        if rhs < i64::BITS {
            let res = lhs.wrapping_shl(rhs);
            if res.wrapping_shr(rhs) == lhs {
                return Some(Value::integer(res));
            }
        }
        Some(bigint_shl(&BigInt::from(lhs), rhs))
    }
}

fn safe_bigint_shr(lhs: &BigInt, rhs: u64) -> Value {
    if rhs > u32::MAX as u64 {
        Value::integer(if lhs.is_negative() { -1 } else { 0 })
    } else {
        Value::bigint(lhs.shr(rhs as u32))
    }
}

fn safe_bigint_shl(lhs: &BigInt, rhs: u64, vm: &mut Executor) -> Option<Value> {
    if rhs > u32::MAX as u64 {
        if lhs.is_zero() {
            Some(Value::integer(0))
        } else {
            vm.set_error(MonorubyErr::rangeerr("shift width too big"));
            None
        }
    } else {
        Some(Value::bigint(lhs.shl(rhs as u32)))
    }
}

fn bigint_shl(lhs: &BigInt, rhs: u32) -> Value {
    Value::bigint(lhs.shl(rhs))
}
