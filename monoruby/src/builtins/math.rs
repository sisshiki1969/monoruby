use super::*;
use jitgen::{AbstractState, JitContext};
use num::ToPrimitive;
use std::os::raw::c_int;

unsafe extern "C" {
    #[link_name = "erf"]
    fn c_erf(x: f64) -> f64;
    #[link_name = "erfc"]
    fn c_erfc(x: f64) -> f64;
    #[link_name = "tgamma"]
    fn c_tgamma(x: f64) -> f64;
    #[link_name = "lgamma_r"]
    fn c_lgamma_r(x: f64, signp: *mut c_int) -> f64;
    #[link_name = "ldexp"]
    fn c_ldexp(x: f64, exp: c_int) -> f64;
    #[link_name = "frexp"]
    fn c_frexp(x: f64, exp: *mut c_int) -> f64;
    #[link_name = "expm1"]
    fn c_expm1(x: f64) -> f64;
    // The inverse hyperbolic functions go to the C library on purpose:
    // Rust's `f64::asinh` / `acosh` / `atanh` are formulas over `ln_1p`,
    // and their last bit can differ from libm's (glibc 2.43's correctly
    // rounded `atanh(0.5)` is one ulp above the formula), while CRuby
    // calls libm. The same library gives the same bits.
    #[link_name = "asinh"]
    fn c_asinh(x: f64) -> f64;
    #[link_name = "acosh"]
    fn c_acosh(x: f64) -> f64;
    #[link_name = "atanh"]
    fn c_atanh(x: f64) -> f64;
}

extern "C" fn extern_cos(f: f64) -> f64 {
    f.cos()
}

extern "C" fn extern_sin(f: f64) -> f64 {
    f.sin()
}

extern "C" fn extern_tan(f: f64) -> f64 {
    f.tan()
}

extern "C" fn extern_cosh(f: f64) -> f64 {
    f.cosh()
}

extern "C" fn extern_sinh(f: f64) -> f64 {
    f.sinh()
}

extern "C" fn extern_tanh(f: f64) -> f64 {
    f.tanh()
}

extern "C" fn extern_exp(f: f64) -> f64 {
    f.exp()
}

/// Helper to raise Math::DomainError
fn math_domain_err(globals: &Globals, msg: impl ToString) -> MonorubyErr {
    let math_module = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Math"))
        .map(|v| v.as_class_id());
    if let Some(math_id) = math_module {
        if let Some(domain_err) = globals
            .store
            .get_constant_noautoload(math_id, IdentId::get_id("DomainError"))
        {
            return MonorubyErr::new(MonorubyErrKind::Other(domain_err.as_class_id()), msg);
        }
    }
    // Fallback to RangeError if Math::DomainError not found
    MonorubyErr::rangeerr(msg)
}

fn numerical_argument_out_of_domain_err(globals: &Globals, method_name: &str) -> MonorubyErr {
    math_domain_err(
        globals,
        format!("Numerical argument is out of domain - {}", method_name),
    )
}

//
// Math class
//

pub(super) fn init(globals: &mut Globals) {
    let klass = globals.define_toplevel_module("Math").id();
    let standarderr = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("StandardError"))
        .unwrap()
        .as_class();
    globals.define_class("DomainError", standarderr, klass);
    globals.set_constant_by_str(klass, "PI", Value::float(std::f64::consts::PI));
    globals.set_constant_by_str(klass, "E", Value::float(std::f64::consts::E));
    globals.define_builtin(
        klass,
        builtin_sig("sqrt", SQRT_SIG)
            .module_function()
            .inline(inline_gen2!(math_sqrt)),
    );

    globals.define_builtin(
        klass,
        builtin_sig("cos", COS_SIG)
            .module_function()
            .inline_cfunc_f_f(extern_cos),
    );
    globals.define_builtin(
        klass,
        builtin_sig("sin", SIN_SIG)
            .module_function()
            .inline_cfunc_f_f(extern_sin),
    );
    globals.define_builtin(
        klass,
        builtin_sig("tan", TAN_SIG)
            .module_function()
            .inline_cfunc_f_f(extern_tan),
    );
    globals.define_builtin(
        klass,
        builtin_sig("exp", EXP_SIG)
            .module_function()
            .inline_cfunc_f_f(extern_exp),
    );
    globals.define_builtin(
        klass,
        builtin_sig("sinh", SINH_SIG)
            .module_function()
            .inline_cfunc_f_f(extern_sinh),
    );
    globals.define_builtin(
        klass,
        builtin_sig("cosh", COSH_SIG)
            .module_function()
            .inline_cfunc_f_f(extern_cosh),
    );
    globals.define_builtin(
        klass,
        builtin_sig("tanh", TANH_SIG)
            .module_function()
            .inline_cfunc_f_f(extern_tanh),
    );
    globals.define_builtin(
        klass,
        builtin_sig("erf", ERF_SIG)
            .module_function()
            .inline_cfunc_f_f(c_erf),
    );
    globals.define_builtin(
        klass,
        builtin_sig("erfc", ERFC_SIG)
            .module_function()
            .inline_cfunc_f_f(c_erfc),
    );
    globals.define_builtin(
        klass,
        builtin_sig("expm1", EXPM1_SIG)
            .module_function()
            .inline_cfunc_f_f(c_expm1),
    );

    globals.define_builtin(klass, builtin_sig("log", LOG_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("log2", LOG2_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("log10", LOG10_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("asin", ASIN_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("acos", ACOS_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("atan", ATAN_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("atan2", ATAN2_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("asinh", ASINH_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("acosh", ACOSH_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("atanh", ATANH_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("gamma", GAMMA_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("lgamma", LGAMMA_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("cbrt", CBRT_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("hypot", HYPOT_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("ldexp", LDEXP_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("frexp", FREXP_SIG).module_function());
    globals.define_builtin(klass, builtin_sig("log1p", LOG1P_SIG).module_function());
}

/// Convert a Value to f64, trying `to_f` if the value is not directly numeric.
fn coerce_to_f64(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<f64> {
    if v.is_nil() {
        return Err(MonorubyErr::typeerr("can't convert nil into Float"));
    }
    match v.unpack() {
        RV::Float(f) => Ok(f),
        RV::Fixnum(i) => Ok(i as f64),
        RV::BigInt(b) => Ok(b.to_f64().unwrap_or(f64::INFINITY)),
        _ => {
            // Only try to_f for non-String types (CRuby only calls to_f on Numeric subclasses)
            if v.is_kind_of(&globals.store, NUMERIC_CLASS)
                && let Some(result) = crate::coerce::check_funcall(vm, globals, v, IdentId::TO_F)?
            {
                match result.unpack() {
                    RV::Float(f) => Ok(f),
                    RV::Fixnum(i) => Ok(i as f64),
                    _ => Err(MonorubyErr::cant_convert_error_f(globals, v, result)),
                }
            } else {
                Err(MonorubyErr::cant_convert_into_float(globals, v))
            }
        }
    }
}

/// ### Math.#sqrt
/// - sqrt(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/sqrt.html]
#[monoruby_builtin]
fn sqrt(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < 0.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "sqrt"));
    }
    Ok(Value::float(f.sqrt()))
}

/// ### Math.#sin
/// - sin(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/sin.html]
#[monoruby_builtin]
fn sin(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.sin()))
}

/// ### Math.#cos
/// - cos(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/cos.html]
#[monoruby_builtin]
fn cos(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.cos()))
}

/// ### Math.#tan
/// - tan(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/tan.html]
#[monoruby_builtin]
fn tan(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.tan()))
}

/// ### Math.#log
/// - log(x) -> Float
/// - log(x, base) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/log.html]
#[monoruby_builtin]
fn log(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    // Handle BigInt specially for better precision
    let f = if let RV::BigInt(b) = arg.unpack() {
        if b.sign() == num::bigint::Sign::Minus {
            return Err(numerical_argument_out_of_domain_err(globals, "log"));
        }
        let shift = b.bits().saturating_sub(53);
        let top = b >> shift;
        let top_f = top.to_f64().unwrap_or(1.0);
        let result = top_f.ln() + (shift as f64) * std::f64::consts::LN_2;
        if let Some(base) = arg1 {
            let base_f = coerce_to_f64(vm, globals, base)?;
            return Ok(Value::float(result / base_f.ln()));
        }
        return Ok(Value::float(result));
    } else {
        coerce_to_f64(vm, globals, arg)?
    };
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < 0.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "log"));
    }
    let result = if let Some(base) = arg1 {
        let b = coerce_to_f64(vm, globals, base)?;
        f.log(b)
    } else {
        f.ln()
    };
    Ok(Value::float(result))
}

/// ### Math.#log2
/// - log2(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/log2.html]
#[monoruby_builtin]
fn log2(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    if let RV::BigInt(b) = arg.unpack() {
        if b.sign() == num::bigint::Sign::Minus {
            return Err(numerical_argument_out_of_domain_err(globals, "log2"));
        }
        let bits = b.bits() as f64;
        // For very large numbers, to_f64() overflows. Use the bit length approach.
        let f = b.to_f64().unwrap_or(f64::INFINITY);
        let frac = if f.is_finite() {
            (f / 2.0f64.powf(bits - 1.0)).log2()
        } else {
            // Extract top 53 bits by shifting right
            let shift = b.bits().saturating_sub(53);
            let top = b >> shift;
            let top_f = top.to_f64().unwrap_or(1.0);
            top_f.log2() - (53.0 - 1.0) + (shift as f64)
        };
        if f.is_finite() {
            return Ok(Value::float(bits - 1.0 + frac));
        } else {
            // For very large numbers: log2(n) = log2(top_bits * 2^shift) = log2(top_bits) + shift
            let shift = b.bits().saturating_sub(53);
            let top = b >> shift;
            let top_f = top.to_f64().unwrap_or(1.0);
            return Ok(Value::float(top_f.log2() + shift as f64));
        }
    }
    let f = coerce_to_f64(vm, globals, arg)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < 0.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "log2"));
    }
    Ok(Value::float(f.log2()))
}

/// Math.#log10
/// - log10(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/log10.html]
#[monoruby_builtin]
fn log10(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    if let RV::BigInt(b) = arg.unpack() {
        if b.sign() == num::bigint::Sign::Minus {
            return Err(numerical_argument_out_of_domain_err(globals, "log10"));
        }
        let shift = b.bits().saturating_sub(53);
        let top = b >> shift;
        let top_f = top.to_f64().unwrap_or(1.0);
        let result = top_f.log10() + (shift as f64) * std::f64::consts::LOG10_2;
        return Ok(Value::float(result));
    }
    let f = coerce_to_f64(vm, globals, arg)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < 0.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "log10"));
    }
    Ok(Value::float(f.log10()))
}

/// ### Math.#exp
/// - exp(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/exp.html]
#[monoruby_builtin]
fn exp(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.exp()))
}

/// ### Math.#asin
/// - asin(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/asin.html]
#[monoruby_builtin]
fn asin(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < -1.0 || f > 1.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "asin"));
    }
    Ok(Value::float(f.asin()))
}

/// ### Math.#acos
/// - acos(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/acos.html]
#[monoruby_builtin]
fn acos(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < -1.0 || f > 1.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "acos"));
    }
    Ok(Value::float(f.acos()))
}

/// ### Math.#atan
/// - atan(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/atan.html]
#[monoruby_builtin]
fn atan(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.atan()))
}

/// ### Math.#atan2
/// - atan2(y, x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/atan2.html]
#[monoruby_builtin]
fn atan2(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let y = coerce_to_f64(vm, globals, arg0)?;
    let x = coerce_to_f64(vm, globals, arg1)?;
    Ok(Value::float(y.atan2(x)))
}

/// ### Math.#sinh
/// - sinh(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/sinh.html]
#[monoruby_builtin]
fn sinh(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.sinh()))
}

/// ### Math.#cosh
/// - cosh(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/cosh.html]
#[monoruby_builtin]
fn cosh(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.cosh()))
}

/// ### Math.#tanh
/// - tanh(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/tanh.html]
#[monoruby_builtin]
fn tanh(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.tanh()))
}

/// ### Math.#asinh
/// - asinh(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/asinh.html]
#[monoruby_builtin]
fn asinh(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    // SAFETY: asinh is a standard C math function with no safety concerns.
    Ok(Value::float(unsafe { c_asinh(f) }))
}

/// ### Math.#acosh
/// - acosh(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/acosh.html]
#[monoruby_builtin]
fn acosh(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < 1.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "acosh"));
    }
    // SAFETY: acosh is a standard C math function with no safety concerns.
    Ok(Value::float(unsafe { c_acosh(f) }))
}

/// ### Math.#atanh
/// - atanh(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/atanh.html]
#[monoruby_builtin]
fn atanh(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f <= -1.0 || f >= 1.0 {
        if f == -1.0 || f == 1.0 {
            // Returns -Infinity or Infinity
            // SAFETY: atanh is a standard C math function with no safety concerns.
            Ok(Value::float(unsafe { c_atanh(f) }))
        } else {
            return Err(numerical_argument_out_of_domain_err(globals, "atanh"));
        }
    } else {
        // SAFETY: atanh is a standard C math function with no safety concerns.
        Ok(Value::float(unsafe { c_atanh(f) }))
    }
}

/// ### Math.#erf
/// - erf(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/erf.html]
#[monoruby_builtin]
fn erf(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    // SAFETY: erf is a standard C math function with no safety concerns.
    Ok(Value::float(unsafe { c_erf(f) }))
}

/// ### Math.#erfc
/// - erfc(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/erfc.html]
#[monoruby_builtin]
fn erfc(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    // SAFETY: erfc is a standard C math function with no safety concerns.
    Ok(Value::float(unsafe { c_erfc(f) }))
}

/// ### Math.#gamma
/// - gamma(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/gamma.html]
#[monoruby_builtin]
fn gamma(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f.is_infinite() {
        if f > 0.0 {
            return Ok(Value::float(f64::INFINITY));
        } else {
            return Err(numerical_argument_out_of_domain_err(globals, "tgamma"));
        }
    }
    if f < 0.0 && f == f.floor() {
        return Err(numerical_argument_out_of_domain_err(globals, "tgamma"));
    }
    // Use exact factorial table for small positive integers
    static FACTORIAL_TABLE: [f64; 23] = [
        1.0,
        1.0,
        2.0,
        6.0,
        24.0,
        120.0,
        720.0,
        5040.0,
        40320.0,
        362880.0,
        3628800.0,
        39916800.0,
        479001600.0,
        6227020800.0,
        87178291200.0,
        1307674368000.0,
        20922789888000.0,
        355687428096000.0,
        6402373705728000.0,
        121645100408832000.0,
        2432902008176640000.0,
        51090942171709440000.0,
        1124000727777607680000.0,
    ];
    if f > 0.0 && f == f.floor() && f <= 23.0 {
        let n = f as usize;
        return Ok(Value::float(FACTORIAL_TABLE[n - 1]));
    }
    // SAFETY: tgamma is a standard C math function with no safety concerns.
    Ok(Value::float(unsafe { c_tgamma(f) }))
}

/// ### Math.#lgamma
/// - lgamma(x) -> [Float, Integer]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/lgamma.html]
#[monoruby_builtin]
fn lgamma(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::array2(Value::float(f64::NAN), Value::integer(1)));
    }
    if f.is_infinite() {
        if f < 0.0 {
            return Err(numerical_argument_out_of_domain_err(globals, "lgamma"));
        }
        return Ok(Value::array2(
            Value::float(f64::INFINITY),
            Value::integer(1),
        ));
    }
    // Pole at zero: log|gamma| is +Infinity, and the sign of gamma is +1 for
    // +0.0 and -1 for -0.0. Some libm `lgamma_r` (e.g. macOS) report sign 0
    // here; normalize to match CRuby (and glibc) explicitly.
    if f == 0.0 {
        let sign = if f.is_sign_negative() { -1 } else { 1 };
        return Ok(Value::array2(Value::float(f64::INFINITY), Value::integer(sign)));
    }
    // SAFETY: lgamma_r is a standard C math function; sign is a valid pointer to a local variable.
    let mut sign: c_int = 0;
    let result = unsafe { c_lgamma_r(f, &mut sign) };
    Ok(Value::array2(
        Value::float(result),
        Value::integer(sign as i64),
    ))
}

/// ### Math.#cbrt
/// - cbrt(x) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/cbrt.html]
#[monoruby_builtin]
fn cbrt(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    Ok(Value::float(f.cbrt()))
}

/// ### Math.#hypot
/// - hypot(x, y) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/hypot.html]
#[monoruby_builtin]
fn hypot(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let x = coerce_to_f64(vm, globals, arg0)?;
    let y = coerce_to_f64(vm, globals, arg1)?;
    Ok(Value::float(x.hypot(y)))
}

/// ### Math.#ldexp
/// - ldexp(x, exp) -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/ldexp.html]
#[monoruby_builtin]
fn ldexp(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    exp_val: Value,
) -> Result<Value> {
    let x = coerce_to_f64(vm, globals, arg0)?;
    if x.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    let exp = if exp_val.is_nil() {
        return Err(MonorubyErr::typeerr(
            "no implicit conversion from nil to integer",
        ));
    } else {
        match exp_val.unpack() {
            RV::Fixnum(i) => i as i32,
            RV::Float(f) => {
                if f.is_nan() {
                    return Err(MonorubyErr::rangeerr("float NaN out of range of integer"));
                }
                if f.is_infinite() {
                    return Err(MonorubyErr::rangeerr(if f > 0.0 {
                        "float Inf out of range of integer"
                    } else {
                        "float -Inf out of range of integer"
                    }));
                }
                f as i32
            }
            RV::BigInt(b) => {
                if x == 0.0 {
                    0
                } else {
                    b.to_i32()
                        .unwrap_or(if b.sign() == num::bigint::Sign::Minus {
                            i32::MIN
                        } else {
                            i32::MAX
                        })
                }
            }
            _ => {
                // Try to_int coercion
                let to_int_id = IdentId::TO_INT;
                if let Some(fid) = globals.check_method(exp_val, to_int_id) {
                    let result = vm.invoke_func_inner(globals, fid, exp_val, &[], None, None)?;
                    match result.unpack() {
                        RV::Fixnum(i) => i as i32,
                        _ => {
                            return Err(MonorubyErr::cant_convert_into_float(globals, exp_val));
                        }
                    }
                } else {
                    return Err(MonorubyErr::no_implicit_conversion(
                        &globals.store,
                        exp_val,
                        INTEGER_CLASS,
                    ));
                }
            }
        }
    };
    // SAFETY: ldexp is a standard C math function with no safety concerns.
    Ok(Value::float(unsafe { c_ldexp(x, exp) }))
}

/// ### Math.#frexp
/// - frexp(x) -> [Float, Integer]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Math/m/frexp.html]
#[monoruby_builtin]
fn frexp(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    // SAFETY: frexp is a standard C math function; exp_val is a valid pointer to a local variable.
    let mut exp_val: c_int = 0;
    let frac = unsafe { c_frexp(f, &mut exp_val) };
    Ok(Value::array2(
        Value::float(frac),
        Value::integer(exp_val as i64),
    ))
}

/// ### Math.#expm1
/// - expm1(x) -> Float
///
/// Returns e^x - 1 with better precision for small x values.
#[monoruby_builtin]
fn expm1(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    // SAFETY: expm1 is a standard C math function with no safety concerns.
    Ok(Value::float(unsafe { c_expm1(f) }))
}

/// ### Math.#log1p
/// - log1p(x) -> Float
///
/// Returns log(1 + x) with better precision for small x values.
#[monoruby_builtin]
fn log1p(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let f = coerce_to_f64(vm, globals, arg0)?;
    if f.is_nan() {
        return Ok(Value::float(f64::NAN));
    }
    if f < -1.0 {
        return Err(numerical_argument_out_of_domain_err(globals, "log1p"));
    }
    Ok(Value::float(f.ln_1p()))
}

fn math_sqrt(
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
    let CallSiteInfo { args, dst, .. } = *callsite;
    // `Math.sqrt(nil)`, `Math.sqrt(10**30)`: the builtin raises or converts.
    if state.is_C_non_f64(args) {
        return false;
    }
    let fsrc = state.load_fpr(ir, args);
    // Create the deopt label before allocating `fret` so the write-back
    // state captured here does not include the (unmodified) dst slot.
    // On a negative argument we bail out to the interpreter, which will
    // re-execute the call via the regular builtin and raise DomainError.
    let deopt = ir.new_deopt(state);
    let fret = dst.map(|dst| state.def_F(dst));
    // Pure-LIR `Math.sqrt` (no arch-specific closure). NaN passes through
    // (sqrt(NaN) = NaN); negative values deopt (the interpreter re-runs and
    // raises DomainError). -0.0 compares equal to 0.0, so it skips the deopt and
    // yields -0.0 as CRuby does.
    ir.math_sqrt(fsrc, fret, deopt);
    true
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn math() {
        run_tests(&[
            "Math.cos 149",
            "Math.cos -14.97522",
            "Math.sin 149",
            "Math.sin -14.97522",
            "Math.tan 149",
            "Math.tan -14.97522",
            "Math.asin 0.5",
            "Math.acos 0.5",
            "Math.atan 1",
            "Math.atan2(1, 1)",
            "Math.atan2(0, -1)",
            "Math.sinh 1",
            "Math.cosh 1",
            "Math.tanh 1",
            "Math.asinh 1",
            "Math.acosh 2",
            "Math.atanh 0.5",
            "Math.log10 149",
            "Math.log10 14.9",
            "Math.log10 10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000",
            "Math.log(1)",
            "Math.log(Math::E)",
            "Math.log(10, 10)",
            "Math.log2(1)",
            "Math.log2(8)",
            "Math.exp(0)",
            "Math.exp(1)",
            "Math.exp(-1)",
            "Math.erf(0)",
            "Math.erf(1)",
            "Math.erfc(0)",
            "Math.erfc(1)",
            "Math.gamma(5)",
            "Math.gamma(1)",
            "Math.lgamma(5)",
            "Math.lgamma(1)",
            "Math.cbrt(27)",
            "Math.cbrt(-8)",
            "Math.hypot(3, 4)",
            "Math.ldexp(0.5, 2)",
            "Math.frexp(1024)",
            "Math.sqrt 128",
            "Math.sqrt 2192.56818",
            r#"
        class C
          include Math
          def f
            sqrt 2192.56818
          end
        end
        C.new.f
        "#,
            r#"
            class MyNum < Numeric
              def to_f
                2.0
              end
            end
            Math.sqrt(MyNum.new)
            "#,
            r#"
            class MyNum2 < Numeric
              def to_f
                1.0
              end
            end
            Math.sin(MyNum2.new)
            "#,
            r#"
            class MyNum3 < Numeric
              def to_f
                0.5
              end
            end
            Math.cos(MyNum3.new)
            "#,
            // Warm up the JIT with non-negative values, then invoke with a
            // negative operand to exercise the inline-asm domain check.
            r#"
            begin
              Math.sqrt(-3.7)
            rescue =>e
              e.to_s
            end
            "#,
            r#"
            begin
              Math.sqrt(-Float::INFINITY)
            rescue =>e
              e.to_s
            end
            "#,
            "Math.expm1(0)",
            "Math.log1p(0)",
            "Math.log(10**20)",
            "Math.log2(10**20)",
            "Math.log10(10**20)",
            "Math.gamma(5)",
            "Math.gamma(0.5)",
            "Math.lgamma(1)",
            "Math.lgamma(0.5)",
            "Math.atanh(0)",
            "Math.atanh(0.5)",
            "Math.asin(Float::NAN).nan?",
            "Math.acos(Float::NAN).nan?",
            "Math.ldexp(0.5, 2)",
            "Math.ldexp(1.0, 10)",
            "Math.ldexp(0.5, -1)",
        ]);
    }

    #[test]
    fn math_domain_error() {
        run_test_error("Math.sqrt(-1)");
        run_test_error("Math.log(-1)");
        run_test_error("Math.asin(2)");
        run_test_error("Math.acos(2)");
        // NaN passthrough
        run_tests(&[
            "Math.sqrt(Float::NAN).nan?",
            "Math.sqrt(Float::INFINITY).infinite?",
            "Math.log(Float::NAN).nan?",
        ]);
    }

    #[test]
    fn math_nil_typeerror() {
        run_test_error("Math.sqrt(nil)");
        run_test_error("Math.sin(nil)");
    }

    #[test]
    fn math_gamma_exact() {
        run_tests(&[
            "Math.gamma(1)",
            "Math.gamma(5)",
            "Math.gamma(10)",
        ]);
        run_test_error("Math.gamma(-Float::INFINITY)");
    }

    #[test]
    fn math_lgamma_pole() {
        // At the zero pole log|gamma| is +Infinity; the sign element is +1 for
        // +0.0 and -1 for -0.0. Guards the platform-independent pole handling
        // (some libm `lgamma_r`, e.g. macOS, report sign 0 here). Compare the
        // sign element and infinite?-ness rather than the raw Infinity float
        // (the test harness's float compare can't equate two infinities).
        run_tests(&[
            "Math.lgamma(0)[1]",
            "Math.lgamma(0.0)[1]",
            "Math.lgamma(-0.0)[1]",
            "Math.lgamma(0)[0].infinite?",
            "Math.lgamma(-0.0)[0].infinite?",
        ]);
    }

    #[test]
    fn math_atanh_poles() {
        // `atanh(±1)` is the one in-domain input the domain check routes
        // separately: libm answers ±Infinity rather than raising.
        run_test("[Math.atanh(1.0), Math.atanh(-1.0), Math.atanh(1), Math.atanh(-1)]");
        run_test_error("Math.atanh(1.0000001)");
    }

    #[test]
    fn math_acosh_domain() {
        run_test("Math.acosh(1)");
        run_test_error("Math.acosh(0)");
        run_test("Math.acosh(Float::NAN).nan?");
    }

    #[test]
    fn math_log1p_domain() {
        run_test_error("Math.log1p(-2)");
        run_test("Math.log1p(Float::NAN).nan?");
    }

    #[test]
    fn math_log_domain() {
        run_test_error("Math.log(-1)");
        run_test_error("Math.log2(-1)");
        run_test_error("Math.log10(-1)");
    }
}
