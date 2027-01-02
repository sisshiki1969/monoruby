use super::*;
use crate::bytecodegen::{BinOpK, UnOpK};
use jitgen::trace_ir::{FBinOpInfo, FOpClass};
use jitgen::{AbstractState, BinaryInlineOutcome};
use paste::paste;

pub(crate) mod complex;
mod float;
mod integer;
pub(super) use float::float_cmp_inline;
pub(super) use float::float_domain_error;
pub(super) use integer::integer_cmp_inline;
pub(super) mod rational;

/// Arithmetic supported by the Float inliner, including mixed operands.
/// Check eligibility before the dispatcher emits guards or splits arms.
#[derive(Clone, Copy)]
pub(crate) struct FloatArithmetic(BinOpK);

impl FloatArithmetic {
    pub(crate) fn new(kind: BinOpK) -> Option<Self> {
        match kind {
            BinOpK::Add | BinOpK::Sub | BinOpK::Mul | BinOpK::Div => Some(Self(kind)),
            _ => None,
        }
    }

    /// The caller excludes the two-fixnum case. Keep polymorphic operands
    /// as Numeric so the backend can convert them without boxing the result.
    pub(crate) fn emit(
        self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        dst: Option<SlotId>,
        info: FBinOpInfo,
    ) {
        debug_assert_ne!(
            (info.lhs_class, info.rhs_class),
            (FOpClass::Integer, FOpClass::Integer)
        );
        state.binop_float(ir, self.0, dst, info);
    }
}

/// Shared by Integer and Float methods. Bind the receiver class at registration.
fn numeric_binop_gen(kind: BinOpK, lhs_class: FOpClass) -> Box<InlineGenBinary> {
    Box::new(move |state, ir, _, store, callid, _recv_class, rhs_class| {
        let callsite = &store[callid];
        if !callsite.is_simple() {
            return BinaryInlineOutcome::Declined;
        }
        let rhs_class = match rhs_class {
            Some(CachedClass::INTEGER) => FOpClass::Integer,
            Some(CachedClass::FLOAT) => FOpClass::Float,
            _ => return BinaryInlineOutcome::Declined,
        };
        let CallSiteInfo {
            dst,
            recv: lhs,
            args: rhs,
            ..
        } = *callsite;
        if lhs_class == FOpClass::Integer && rhs_class == FOpClass::Integer {
            // A fixnum guard on a bignum literal would fail on every execution.
            if state.is_bigint_literal_sign(lhs).is_some()
                || state.is_bigint_literal_sign(rhs).is_some()
            {
                return BinaryInlineOutcome::Declined;
            }
            state.binop_integer(ir, kind, dst, lhs, rhs);
        } else {
            // Bitwise operators with a Float must take the Ruby call (TypeError).
            let Some(op) = FloatArithmetic::new(kind) else {
                return BinaryInlineOutcome::Declined;
            };
            let info = FBinOpInfo {
                lhs,
                rhs,
                lhs_class,
                rhs_class,
            };
            op.emit(state, ir, dst, info);
        }
        BinaryInlineOutcome::Done
    })
}

//
// Numeric class
//

pub(super) fn init(globals: &mut Globals) {
    let numeric = globals.define_builtin_class_under_obj("Numeric", NUMERIC_CLASS, None);
    integer::init(globals, numeric);
    float::init(globals, numeric);
    complex::init(globals, numeric);
    rational::init(globals, numeric);
    // The binary arithmetic operators are NOT defined on `Numeric` in
    // CRuby — each concrete subclass owns its own. `Integer`/`Float`/
    // `Rational` already do (`builtin(..).basic_op()` in their `init`), so `super`
    // from a redefined `Integer#+` must reach `Numeric`, find nothing, and
    // raise `NoMethodError` (issue #716). `Complex` is the only built-in
    // that lacked its own, so re-root the generic coerce-based `add`/`sub`/
    // `mul` directly on it (CRuby's `Complex` has `+ - * / **`; it has no
    // `%`, which now correctly becomes a `NoMethodError` here too). `/` and
    // `**` are already defined on `Complex` in `complex::init`.
    globals.define_builtin_func(COMPLEX_CLASS, "+", add, 1);
    globals.define_builtin_func(COMPLEX_CLASS, "-", sub, 1);
    globals.define_builtin_func(COMPLEX_CLASS, "*", mul, 1);
    // `Integer#-@` / `Float#-@` are registered per class in `integer::init` /
    // `float::init`, next to their inline generators.
    //
    // NOTE: `Complex#-@` is defined in `complex::init` (`neg_op`), which sends
    // `-@` to each component (required for custom Numeric parts). Do not
    // override it here with the generic `neg`/`neg_value` fast path.
    //
    // `Numeric#+@` (CRuby owns `+@` on Numeric for Integer and Float alike —
    // `1.method(:+@).owner == Numeric`) is a builtin so the JIT can hang the
    // unary inline generator on it; the generator consults the receiver class
    // and declines for anything but Integer / Float, which keeps Rational and
    // Complex on the builtin body. `~` belongs to Integer alone (CRuby has no
    // `Numeric#~`), so it is registered in `integer::init`.
    globals.define_builtin(
        NUMERIC_CLASS,
        builtin("+@", pos, 0).inline_unary(numeric_pos_gen()),
    );
    globals.define_builtin(
        NUMERIC_CLASS,
        builtin("angle", angle, 0).aliases(&["arg", "phase"]),
    );
}

macro_rules! binop {
    ($op:ident) => {
        paste! {
            #[monoruby_builtin]
            fn $op(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
                match super::op::[<$op _values_raw>](vm, globals, lfp.self_val(), lfp.arg(0), false) {
                    Some(val) => Ok(val),
                    None => {
                        let err = vm.take_error();
                        Err(err)
                    }
                }
            }
        }
    };
    ($op1:ident, $($op2:ident),+) => {
        binop!($op1);
        binop!($($op2),+);
    };
}

binop!(add, sub, mul, div, rem, pow);

///
/// ### Float#divmod
///
/// - divmod(other) -> [Numeric]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Float/i/divmod.html]
#[monoruby_builtin]
fn divmod(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    // A pair of immediates with a Float in it, as doubles without
    // building a `RealKind`.
    let as_f64 = |v: Value| -> Option<f64> {
        match v.try_fixnum() {
            Some(i) => Some(i as f64),
            None => v.try_float(),
        }
    };
    if !(lhs.is_fixnum() && rhs.is_fixnum())
        && let (Some(x), Some(y)) = (as_f64(lhs), as_f64(rhs))
    {
        return float_divmod(globals, x, y);
    }
    match (RealKind::try_from(lhs), RealKind::try_from(rhs)) {
        (Some(lhs), Some(rhs)) if lhs.is_float() || rhs.is_float() => {
            float_divmod(globals, lhs.to_f64(), rhs.to_f64())
        }
        (Some(lhs), Some(rhs)) => {
            if rhs.check_zero_div() {
                return Err(MonorubyErr::divide_by_zero());
            }
            let (div, modulo) = lhs.ruby_div_mod(&rhs);
            Ok(Value::array2(div.into(), modulo.into()))
        }
        _ => {
            // `fix_divmod` / `rb_big_divmod` / `flo_divmod`: an argument
            // that is not an Integer or a Float is
            // `rb_num_coerce_bin(x, y, id_divmod)`.
            let type_name = if lhs.is_float() { "Float" } else { "Integer" };
            crate::value::coerce::num_coerce_bin(
                vm,
                globals,
                IdentId::get_id("divmod"),
                lhs,
                rhs,
                type_name,
            )
        }
    }
}

/// CRuby's `flodivmod`, then `dbl2ival` for the quotient: the zero check
/// comes before anything is said about NaN or an infinity, and it is the
/// quotient that has to be finite.
fn float_divmod(globals: &Globals, x: f64, y: f64) -> Result<Value> {
    if y == 0.0 {
        return Err(MonorubyErr::divide_by_zero());
    }
    let (div, modulo) = if y.is_nan() {
        (y, y)
    } else {
        let mut modulo = if x == 0.0 || (y.is_infinite() && !x.is_infinite()) {
            x
        } else {
            x % y
        };
        let mut div = if x.is_infinite() && !y.is_infinite() {
            x
        } else {
            ((x - modulo) / y).round()
        };
        if y * modulo < 0.0 {
            modulo += y;
            div -= 1.0;
        }
        (div, modulo)
    };
    // Well inside i64 in the common case; NaN fails the comparison.
    let div = if div.abs() < 4.0e18 {
        Value::integer(div as i64)
    } else if div.is_nan() {
        return Err(float::float_domain_error(globals, "NaN"));
    } else if div.is_infinite() {
        return Err(float::float_domain_error(
            globals,
            if div > 0.0 { "Infinity" } else { "-Infinity" },
        ));
    } else {
        Value::coerce_f64_to_int(div)?
    };
    Ok(Value::array2(div, Value::float(modulo)))
}

macro_rules! unop {
    ($op:ident) => {
        paste! {
            #[monoruby_builtin]
            fn $op(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
                match super::op::[<$op _value_raw>](vm, globals, lfp.self_val(), false) {
                    Some(val) => Ok(val),
                    None => {
                        let err = vm.take_error();
                        Err(err)
                    }
                }
            }
        }
    };
    ($op1:ident, $($op2:ident),+) => {
        unop!($op1);
        unop!($($op2),+);
    };
}

unop!(neg, bitnot);

///
/// ### Numeric#+@
///
/// - +self -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Numeric/i/=2b=40.html]
#[monoruby_builtin]
fn pos(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(lfp.self_val())
}

/// The inline generator for `Numeric#+@`. Unary plus is the identity, but
/// only the two receiver classes whose representation the JIT models are
/// inlined — a Rational / Complex receiver keeps the builtin call, which is
/// why this generator consults `recv_class` (`Numeric#+@` is one shared
/// FuncId for every Numeric).
fn numeric_pos_gen() -> Box<InlineGenUnary> {
    Box::new(move |state, ir, _, store, callid, recv_class| {
        let callsite = &store[callid];
        if !callsite.is_simple() {
            return false;
        }
        let CallSiteInfo { dst, recv, .. } = *callsite;
        match recv_class {
            CachedClass::INTEGER => state.unop_integer_pos(ir, dst, recv),
            CachedClass::FLOAT => state.unop_float(ir, UnOpK::Pos, dst, recv),
            _ => return false,
        }
        true
    })
}

///
/// ### Numeric#angle
///
/// - angle -> 0 | Float
/// - arg -> 0 | Float
/// - phase -> 0 | Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Numeric/i/angle.html]
#[monoruby_builtin]
fn angle(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let is_negative = match super::op::cmp_lt_values(vm, globals, self_val, Value::integer(0), false) {
        Some(v) => v == Value::bool(true),
        None => return Err(vm.take_error()),
    };
    if is_negative {
        Ok(Value::float(std::f64::consts::PI))
    } else {
        Ok(Value::integer(0))
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn binop_integer() {
        let lhs_integer = [
            "0",
            "5375",
            "690426",
            "24829482958347598570210950349530597028472983429873",
        ];
        let rhs_integer = [
            "17",
            "3454",
            "25084",
            "234234645",
            "2352354645657876868978696835652452546462456245646",
        ];
        run_binop_tests(
            &lhs_integer,
            &["+", "-", "*", "/", "&", "|", "^", "%"],
            &rhs_integer,
        );
        run_test_error("3 + :aaa");
        run_test_error("3 - :aaa");
        run_test_error("3 * :aaa");
        run_test_error("3 / :aaa");
        run_test_error("3 % :aaa");
        run_test_error("3 & :aaa");
        run_test_error("3 | :aaa");
        run_test_error("3 ^ :aaa");
    }

    #[test]
    fn binop_numeric() {
        let lhs = [
            "0",
            "690426",
            "24829482958347598570210950349530597028472983429873",
            "0.0",
            "1.2e-13",
            "1.5e21",
            "690426.0",
            "12.3+45.6i",
            "123+45.6i",
            "12.3+456i",
            "12.3+347782374687589587409204209428795359385387874687i",
            "345765834750980975394579384583756387493850539458394+45.6i",
            "123+456i",
            "123+347782374687589587409204209428795359385387874687i",
            "345765834750980975394579384583756387493850539458394+456i",
            "345765834750980975394579384583756387493850539458394+347782374687589587409204209428795359385387874687i",
        ];
        let rhs = [
            "25084",
            "234234645",
            "2352354645657876868978696835652452546462456245646",
            "1.2e-10",
            "1.9e24",
            "54.679+678.234i",
            "54679+54336i",
            "54679+678.234i",
            "54679+12988593475873426874687983435698234234882342i",
            "54.679+54336i",
            "54.679+12988593475873426874687983435698234234882342i",
            "84623499894518399348254679127328445692349+54336i",
            "84623499894518399348254679127328445692349+678.234i",
            "84623499894518399348254679127328445692349+12988593475873426874687983435698234234882342i",
        ];
        run_binop_tests(&lhs, &["+", "-", "*"], &rhs);
        run_binop_tests(&lhs[0..7], &["/", "%"], &rhs[0..5]);
        run_test_error("3.1 + :aaa");
        run_test_error("3.1 - :aaa");
        run_test_error("3.1 * :aaa");
        run_test_error("3.1 / :aaa");
        run_test_error("3.1 % :aaa");
        run_test_error("3.1 & :aaa");
        run_test_error("3.1 | :aaa");
        run_test_error("3.1 ^ :aaa");
    }

    #[test]
    fn cmp_numeric() {
        let lhs = [
            "0",
            "0.0",
            "17",
            "5375",
            "25084",
            "234234645",
            "24829482958347598570210950349530597028472983429873",
            "2352354645657876868978696835652452546462456245646",
            "234.2345",
            "690426.0",
            "234234645.0",
            "0.34e-17",
            "0.34e-18",
            "Float::NAN",
        ];
        let rhs = [":aaa", "nil", "false"];
        run_binop_tests(
            &lhs,
            &["==", "!=", "<", "<=", ">", ">=", "===", "<=>"],
            &lhs,
        );
        run_binop_tests2(&lhs, &["==", "!=", "===", "<=>"], &rhs);
        run_test_error("3 < :aaa");
        run_test_error("3 <= :aaa");
        run_test_error("3 > :aaa");
        run_test_error("3 >= :aaa");
    }

    #[test]
    fn bigint_float_cmp_precision() {
        // BigInt vs near-float comparison (precision-sensitive)
        run_test_once("(0x8000_0000_0000_0000 + 39) <= (0x8000_0000_0000_0000 + 39 + 0.0)");
        run_test_once("(0x8000_0000_0000_0000 + 39) == (0x8000_0000_0000_0000 + 39 + 0.0)");
        run_test_once("(0x8000_0000_0000_0000 + 39) <=> (0x8000_0000_0000_0000 + 39 + 0.0)");
        run_test_once("(0x8000_0000_0000_0000 + 39) > (0x8000_0000_0000_0000 + 39 + 0.0)");
        // Float vs BigInt (reversed operands)
        run_test_once("(0x8000_0000_0000_0000 + 39 + 0.0) >= (0x8000_0000_0000_0000 + 39)");
        run_test_once("(0x8000_0000_0000_0000 + 39 + 0.0) == (0x8000_0000_0000_0000 + 39)");
        // BigInt exactly equal to float
        run_test_once("(1 << 53) == (1 << 53).to_f");
        run_test_once("(1 << 53) <=> (1 << 53).to_f");
        // NaN comparison
        run_test_once("(1 << 100) == Float::NAN");
        run_test_once("(1 << 100) < Float::NAN");
        run_test_once("Float::NAN > (1 << 100)");
    }

    #[test]
    fn divmod() {
        run_tests(&[
            "(11).divmod(3)",
            "(11).divmod(-3)",
            "(-11).divmod(3)",
            "(11).divmod(3.5)",
            "(11).divmod(-3.5)",
            "(-11).divmod(3.5)",
            "(11.5).divmod(3)",
            "(11.5).divmod(-3)",
            "(-11.5).divmod(3)",
            "(11.5).divmod(3.5)",
            "(11.5).divmod(-3.5)",
            "(-11.5).divmod(3.5)",
        ]);
    }

    #[test]
    fn bitnot() {
        run_tests(&[
            "~1",
            "~0",
            "~(-1)",
            "~(-2)",
            "~(0x12345678)",
            "~(0x123456789abcdef0)",
        ]);
    }

    #[test]
    fn neg() {
        run_tests(&["-1", "-0", "-(0x12345678)", "-(0x123456789abcdef0)"]);
    }

    #[test]
    fn pos() {
        run_tests(&["+1", "+0", "+(0x12345678)", "+(0x123456789abcdef0)"]);
    }

    #[test]
    fn comparable_clamp() {
        run_test_with_prelude(
            r#"
            a = MyNum.new(1)
            b = MyNum.new(3)
            c = MyNum.new(5)
            d = MyNum.new(4)
            [a.clamp(b, c).val, c.clamp(b, c).val, d.clamp(b, c).val]
        "#,
            r#"
            class MyNum
              include Comparable
              attr_reader :val
              def initialize(v); @val = v; end
              def <=>(other); @val <=> other.val; end
            end
        "#,
        );
        run_test_error(
            r#"
            class MyNum
              include Comparable
              attr_reader :val
              def initialize(v); @val = v; end
              def <=>(other); @val <=> other.val; end
            end
            MyNum.new(1).clamp(MyNum.new(0)...MyNum.new(2))
        "#,
        );
    }

    #[test]
    fn comparable_between() {
        run_test_with_prelude(
            r#"
            a = MyNum.new(3)
            lo = MyNum.new(1)
            hi = MyNum.new(5)
            [a.between?(lo, hi), MyNum.new(0).between?(lo, hi), MyNum.new(6).between?(lo, hi)]
        "#,
            r#"
            class MyNum
              include Comparable
              attr_reader :val
              def initialize(v); @val = v; end
              def <=>(other); @val <=> other.val; end
            end
        "#,
        );
    }

    #[test]
    fn float_truncate() {
        run_tests(&[
            "1.5.truncate",
            "(-1.5).truncate",
            "1.567.truncate(2)",
            "(-1.567).truncate(2)",
        ]);
    }

    #[test]
    fn float_ceil() {
        run_tests(&[
            "1.1.ceil",
            "(-1.1).ceil",
            "1.0.ceil",
            "1.123.ceil(2)",
            "1e50.ceil(-50)",
            "(-1e50).ceil(-50)",
            "1.23e20.ceil(-18)",
        ]);
    }

    #[test]
    fn float_floor_neg_ndigits() {
        run_tests(&[
            "120.0.floor(-1)",
            "(-1e50).floor(-50)",
            "1e50.floor(-50)",
            "1.23e20.floor(-18)",
        ]);
    }

    #[test]
    fn float_positive_negative() {
        run_tests(&[
            "1.0.positive?",
            "(-1.0).positive?",
            "0.0.positive?",
            "1.0.negative?",
            "(-1.0).negative?",
            "0.0.negative?",
        ]);
    }

    #[test]
    fn float_integer() {
        run_tests(&["1.0.integer?", "1.5.integer?"]);
    }

    #[test]
    fn float_coerce() {
        run_tests(&["1.0.coerce(2)", "1.0.coerce(2.5)"]);
    }

    #[test]
    fn float_remainder() {
        run_tests(&[
            "5.0.remainder(3.0)",
            "(-5.0).remainder(3.0)",
            "5.0.remainder(-3.0)",
        ]);
    }

    #[test]
    fn float_fdiv() {
        run_tests(&["1.0.fdiv(2)", "1.0.fdiv(2.0)"]);
    }

    #[test]
    fn numeric_abs() {
        run_tests(&["1.0.abs", "(-1.0).abs", "0.0.abs", "1.0.magnitude"]);
    }

    #[test]
    fn numeric_step() {
        run_tests(&[
            "res = []; 1.step(10, 2) {|i| res << i}; res",
            "res = []; 1.step(to: 5, by: 2) {|i| res << i}; res",
            "res = []; 1.0.step(2.0, 0.5) {|i| res << i}; res",
            "res = []; 5.step(1, -1) {|i| res << i}; res",
            "res = []; 1.step(5) {|i| res << i}; res",
        ]);
    }
}
