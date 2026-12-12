use super::*;
use crate::ast::CmpKind;
use crate::bytecodegen::BinOpK;
use jitgen::trace_ir::{FBinOpInfo, FOpClass};
use jitgen::{AbstractState, BinaryInlineOutcome, CondFlags, IntRange, JitContext};
use num::{BigInt, ToPrimitive, Zero};
use std::ops::{BitAnd, BitOr, BitXor};
use crate::codegen::jitgen::deopt_log::DeoptCause;

//
// Integer class
//

pub(super) fn init(globals: &mut Globals, numeric: Module) {
    globals.define_builtin_class("Integer", INTEGER_CLASS, numeric, OBJECT_CLASS, None);
    globals.store[INTEGER_CLASS].clear_alloc_func();
    // `Integer.new` is undefined (`rb_undef_method(CLASS_OF(rb_cInteger),
    // "new")`): NoMethodError, not the allocator's TypeError (#2092).
    let integer_meta = globals.store.get_metaclass(INTEGER_CLASS).id();
    globals.add_empty_method(integer_meta, IdentId::NEW, Visibility::Undefined);
    globals.define_builtin(INTEGER_CLASS, builtin("chr", chr, 0).max(1));
    globals.define_builtin_func(INTEGER_CLASS, "hash", hash, 0);
    // `next` is a true alias of `succ`.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("succ", succ, 0)
            .aliases(&["next"])
            .inline(inline_gen2!(integer_succ)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("to_f", to_f, 0).inline(inline_gen2!(integer_tof)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("+", add, 1)
            .basic_op()
            .inline_binary(integer_binop_gen(BinOpK::Add)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("-", sub, 1)
            .basic_op()
            .inline_binary(integer_binop_gen(BinOpK::Sub)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("*", mul, 1)
            .basic_op()
            .inline_binary(integer_binop_gen(BinOpK::Mul)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("/", div, 1)
            .basic_op()
            .inline_binary(integer_binop_gen(BinOpK::Div)),
    );
    // `modulo` is a true alias of `%` (ruby/spec core/integer/modulo_spec.rb).
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("%", int_rem, 1)
            .aliases(&["modulo"])
            .inline(inline_gen2!(integer_rem)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("**", int_pow, 1).inline(inline_gen2!(integer_pow)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("__fdiv_coerce", int_fdiv_coerce, 1).private(),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("&", bitand, 1).inline_binary(integer_binop_gen(BinOpK::BitAnd)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("|", bitor, 1).inline_binary(integer_binop_gen(BinOpK::BitOr)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("^", bitxor, 1).inline_binary(integer_binop_gen(BinOpK::BitXor)),
    );
    globals.define_builtin_func(INTEGER_CLASS, "divmod", divmod, 1);
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("-@", super::neg, 0).inline_unary(integer_neg_gen()),
    );
    // `~` is Integer's alone — CRuby has no `Numeric#~`, so `~1.5` must be a
    // NoMethodError rather than resolving up the ancestry.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("~", super::bitnot, 0).inline_unary(integer_bitnot_gen()),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin(">>", shr, 1).inline(inline_gen2!(integer_shr)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("<<", shl, 1).inline(inline_gen2!(integer_shl)),
    );
    // `===` is a true alias of `==` (ruby/spec core/integer/case_compare_spec.rb).
    // The alias shares the FuncId, so a `===` site fires the Eq generator —
    // identical semantics for Integer.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("==", eq, 1).inline_binary(integer_cmp_gen(CmpKind::Eq)),
    );
    // `Integer#===` is a method of its own over the same function, as in
    // CRuby (`rb_define_method(rb_cInteger, "===", rb_int_equal, 1)`): a
    // backtrace frame is labelled with the function's own name.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("===", eq, 1).inline_binary(integer_cmp_gen(CmpKind::Eq)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin(">=", ge, 1).inline_binary(integer_cmp_gen(CmpKind::Ge)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin(">", gt, 1).inline_binary(integer_cmp_gen(CmpKind::Gt)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("<=", le, 1).inline_binary(integer_cmp_gen(CmpKind::Le)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("<", lt, 1).inline_binary(integer_cmp_gen(CmpKind::Lt)),
    );
    globals.define_builtin_func(INTEGER_CLASS, "<=>", cmp, 1);
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("[]", index, 1)
            .max(2)
            .inline(inline_gen2!(integer_index)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("even?", even_, 0).inline(inline_gen2!(integer_pred(IntegerPred::Even))),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("odd?", odd_, 0).inline(inline_gen2!(integer_pred(IntegerPred::Odd))),
    );
    globals.define_builtin_func(INTEGER_CLASS, "nonzero?", nonzero_, 0);
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("zero?", zero_, 0).inline(inline_gen2!(integer_pred(IntegerPred::Zero))),
    );
    globals.define_builtin_func(INTEGER_CLASS, "size", size, 0);
    globals.define_builtin_func(INTEGER_CLASS, "bit_length", bit_length, 0);
    // `inspect` is a true alias of `to_s` (shares one FuncId), so
    // `Integer.instance_method(:inspect) == Integer.instance_method(:to_s)`
    // holds — see ruby/spec core/integer/inspect_spec.rb.
    globals.define_builtin(INTEGER_CLASS, builtin("to_s", to_s, 0).max(1));
    globals.define_builtin_alias(INTEGER_CLASS, "inspect", "to_s");
    globals.define_builtin_func(INTEGER_CLASS, "eql?", eql_, 1);
    // `abs` / `magnitude` are Ruby (builtins/integer.rb).
    globals.define_builtin(INTEGER_CLASS, builtin("pow", pow, 1).max(2));
    // `floor` / `ceil` / `truncate` are Ruby (builtins/integer.rb): with
    // no digit count they are the receiver, and a count comes here.
    globals.define_builtin(INTEGER_CLASS, builtin("__floor", int_floor, 1).private());
    globals.define_builtin(INTEGER_CLASS, builtin("__ceil", int_ceil, 1).private());
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("__truncate", int_truncate, 1).private(),
    );
    // Any keyword is taken (`kw_rest`): `int_round` returns the receiver
    // before it looks at them when no digit count is given. Not Ruby like
    // `floor`: a `**kw` would build a Hash per call and keep the body
    // framed, so the argument-less call is inlined here instead.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin("round", int_round, 0)
            .max(1)
            .kw_rest()
            .inline(inline_gen2!(integer_round)),
    );
}

/// ### Integer#chr
/// - chr -> String
/// - chr(encoding) -> String
///
///
/// ### Integer#hash
///
/// - hash -> Integer
///
/// Digests the numeric value through the per-process seeded hasher
/// (CVE-2011-4815). Without an Integer-specific `#hash`, small integers
/// fell back to `Kernel#hash` on the tagged immediate — identical in every
/// process — and equal Bignums hashed by heap address, so two equal
/// Bignums disagreed.
#[monoruby_builtin]
fn hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    Ok(Value::integer(match self_val.unpack() {
        RV::Fixnum(_) => self_val.identity_hash_value(),
        RV::BigInt(b) => Value::bignum_hash_value(b),
        _ => unreachable!(),
    }))
}

/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/chr.html]
#[monoruby_builtin]
fn chr(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    use crate::value::rvalue::{CodepointErr, Encoding, RStringInner};
    let self_ = lfp.self_val();
    // `rb_num_to_uint`: a Bignum never names a character, nor does a
    // negative or a value past `u32`.
    let Some(i) = self_.try_fixnum() else {
        return Err(MonorubyErr::rangeerr("bignum out of char range"));
    };
    let code = u32::try_from(i)
        .map_err(|_| MonorubyErr::char_out_of_range(&globals.store, self_))?;
    let enc = if let Some(enc_val) = lfp.try_arg(0) {
        // `rb_to_encoding`: an Encoding, a name, or anything `#to_str`
        // makes one of.
        super::super::encoding::value_to_encoding(vm, globals, enc_val)?
    } else {
        // Without an encoding a byte is a character of US-ASCII or,
        // above `0x7F`, of BINARY; anything wider needs
        // `Encoding.default_internal` to say which encoding to read it
        // in.
        if code <= 0xFF {
            let enc = if code < 0x80 { Encoding::UsAscii } else { Encoding::Ascii8 };
            return Ok(Value::string_from_inner(RStringInner::from_encoding(
                &[code as u8],
                enc,
            )));
        }
        match super::super::encoding::current_default_internal(globals) {
            Some(enc) => enc,
            None => return Err(MonorubyErr::char_out_of_range(&globals.store, self_)),
        }
    };
    // `rb_enc_uint_chr`.
    let bytes = crate::value::enc_mbcput(enc, code).map_err(|e| match e {
        CodepointErr::Invalid => {
            MonorubyErr::rangeerr(format!("invalid codepoint 0x{code:X} in {}", enc.name()))
        }
        CodepointErr::OutOfRange => MonorubyErr::char_out_of_range(&globals.store, self_),
    })?;
    Ok(Value::string_from_inner(RStringInner::from_encoding(&bytes, enc)))
}

///
/// ### Integer#succ / Integer#next
///
/// - succ -> Integer
/// - next -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/succ.html]
#[monoruby_builtin]
fn succ(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(match lfp.self_val().unpack() {
        RV::Fixnum(i) => Value::integer(i + 1),
        RV::BigInt(b) => Value::bigint(b + 1),
        _ => unreachable!(),
    })
}

/// JIT inliner for `Integer#succ` / `#next`: a tagged-fixnum increment.
/// The receiver-class guard already pins the receiver to a fixnum (a Bignum
/// receiver deopts there); i63 overflow deopts to the interpreter, which
/// returns a Bignum.
fn integer_succ(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 0 {
        return false;
    }
    let CallSiteInfo { dst, recv, .. } = *callsite;
    if let Some(i) = state.is_fixnum_literal(recv)
        && Value::is_i63(i.get() + 1)
    {
        state.def_C(dst, Immediate::check_fixnum(i.get() + 1).unwrap());
        return true;
    }

    let range = IntRange::add_imm(state.int_range(recv), 1);
    let deopt = ir.new_deopt(state);
    state.load(ir, recv, GP::Rdi);
    // Pure-LIR Integer#succ (no arch-specific closure): tagged +1, deopt on overflow.
    ir.integer_succ(GP::Rdi, deopt);
    state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    set_range(state, dst, range);
    true
}

/// `Integer#round` with no argument at all: the receiver.
fn integer_round(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 0 {
        return false;
    }
    let CallSiteInfo { dst, recv, .. } = *callsite;
    if let Some(dst) = dst {
        state.load(ir, recv, GP::Rdi);
        state.def_reg2acc(ir, GP::Rdi, dst);
    }
    true
}

#[monoruby_builtin]
fn to_f(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let f = match lfp.self_val().unpack() {
        RV::Fixnum(i) => i as f64,
        RV::BigInt(b) => b.to_f64().unwrap(),
        _ => unimplemented!(),
    };
    Ok(Value::float(f))
}

fn integer_tof(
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
    if let Some(ret) = dst {
        // Load `recv` BEFORE allocating `ret`'s xmm. When `ret == recv`
        // (a common slot-reuse pattern, e.g. `496.to_f` or chained
        // `v.x.to_f`), `def_F(ir, ret)` discards `recv`'s existing
        // binding and sets the slot to `F(fresh_fpr)`. A subsequent
        // `state.load(ir, recv, ..)` then sees the slot in `F` mode
        // and emits an `fpr-to-stack` write-back of the *uninitialised*
        // fresh fpr — so `rdi` ends up holding boxed-NaN garbage, the
        // `sarq` / `cvtsi2sdq` below produce NaN, and the caller sees
        // `496.to_f #=> NaN`.
        state.load(ir, recv, GP::Rdi);
        let fret = state.def_F(ret);
        // Pure-LIR fixnum→float (no arch-specific closure): untag Rdi and convert
        // into the result fpr. Reuses the existing `FixnumToFpr` op, which writes
        // straight into `fret`'s xmm (one fewer move than the old emitter's
        // unconditional `xmm0` round-trip).
        ir.fixnum2fpr(GP::Rdi, fret);
    }
    true
}

///
/// ### Integer#to_i
/// ### Integer#eql?
///
/// - eql?(other) -> bool
///
/// Returns true if other is an Integer with the same value.
#[monoruby_builtin]
fn eql_(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    if lhs.id() == rhs.id() {
        return Ok(Value::bool(true));
    }
    let res = match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(a), RV::Fixnum(b)) => a == b,
        (RV::BigInt(a), RV::BigInt(b)) => a == b,
        (RV::Fixnum(_), RV::BigInt(_)) | (RV::BigInt(_), RV::Fixnum(_)) => false,
        _ => false,
    };
    Ok(Value::bool(res))
}

// Bitwise operations.

macro_rules! binop {
    ($op:ident, $op_str:expr) => {
        paste! {
            #[monoruby_builtin]
            fn $op(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
                let lhs = lfp.self_val();
                let rhs = lfp.arg(0);
                match (lhs.unpack(), rhs.unpack()) {
                    (RV::Fixnum(lhs), RV::Fixnum(rhs)) => Ok(Value::integer(lhs.$op(rhs))),
                    (RV::Fixnum(lhs), RV::BigInt(rhs)) => Ok(Value::bigint(BigInt::from(lhs).$op(rhs))),
                    (RV::BigInt(lhs), RV::Fixnum(rhs)) => Ok(Value::bigint(lhs.$op(BigInt::from(rhs)))),
                    (RV::BigInt(lhs), RV::BigInt(rhs)) => Ok(Value::bigint(lhs.$op(rhs))),
                    _ => {
                        // CRuby-compatible: call coerce, check result is Integer
                        let op_id = IdentId::get_id($op_str);
                        match crate::executor::op::binary_ops::try_coerce_and_apply_bit(vm, globals, op_id, lhs, rhs) {
                            Some(v) => Ok(v),
                            None => Err(vm.take_error()),
                        }
                    }
                }
            }
        }
    };
    (($op1:ident, $op_str1:expr), $(($op2:ident, $op_str2:expr)),+) => {
        binop!($op1, $op_str1);
        binop!($(($op2, $op_str2)),+);
    };
    (($op1:ident, $op_str1:expr)) => {
        binop!($op1, $op_str1);
    };
}

binop!((bitand, "&"), (bitor, "|"), (bitxor, "^"));

// Compare operations.

///
/// ### Integer#==
///
/// - self == other -> bool
/// - self === other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3d=3d.html]
#[monoruby_builtin]
fn eq(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    let b = match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(l), RV::Fixnum(r)) => l == r,
        (RV::Fixnum(l), RV::BigInt(r)) => BigInt::from(l) == *r,
        (RV::Fixnum(l), RV::Float(r)) => {
            super::super::op::fixnum_cmp_float(l, r) == Some(std::cmp::Ordering::Equal)
        }
        (RV::BigInt(l), RV::Fixnum(r)) => *l == BigInt::from(r),
        (RV::BigInt(l), RV::BigInt(r)) => l == r,
        (RV::BigInt(l), RV::Float(r)) => {
            super::super::op::bigint_cmp_float(l, r) == Some(std::cmp::Ordering::Equal)
        }
        _ => {
            // Reverse dispatch: try rhs == lhs
            let result = vm.eq_values_funcall(globals, rhs, lhs)?;
            return Ok(Value::bool(result.as_bool()));
        }
    };
    Ok(Value::bool(b))
}

///
/// ### Integer#<=>
///
/// - self <=> other -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn cmp(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    let ord = match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(lhs), RV::Fixnum(rhs)) => lhs.cmp(&rhs),
        (RV::Fixnum(lhs), RV::BigInt(rhs)) => BigInt::from(lhs).cmp(rhs),
        (RV::Fixnum(lhs), RV::Float(rhs)) => match super::super::op::fixnum_cmp_float(lhs, rhs) {
            Some(ord) => ord,
            None => {
                return Ok(Value::nil());
            }
        },
        (RV::BigInt(lhs), RV::Fixnum(rhs)) => lhs.cmp(&BigInt::from(rhs)),
        (RV::BigInt(lhs), RV::BigInt(rhs)) => lhs.cmp(rhs),
        (RV::BigInt(lhs), RV::Float(rhs)) => match super::super::op::bigint_cmp_float(lhs, rhs) {
            Some(ord) => ord,
            None => return Ok(Value::nil()),
        },
        _ => {
            // `rb_num_coerce_cmp`: `rhs.coerce(lhs)`, asked as
            // `rb_check_funcall` asks (a redefined `respond_to?` is
            // consulted); exceptions propagate.
            return crate::value::coerce::num_coerce_cmp(vm, globals, IdentId::_CMP, lhs, rhs);
        }
    };
    Ok(Value::from_ord(ord))
}

macro_rules! cmpop {
    ($op:ident) => {
        paste! {
            #[monoruby_builtin]
            fn $op(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
                let lhs = lfp.self_val();
                let rhs = lfp.arg(0);
                match crate::executor::op::[<cmp_ $op _values_raw>](vm, globals, lhs, rhs, false) {
                    Some(res) => Ok(res),
                    None => {
                        let err = vm.take_error();
                        Err(err)
                    }
                }
            }
        }
    };
    ($op1:ident, $($op2:ident),+) => {
        cmpop!($op1);
        cmpop!($($op2),+);
    };
}

cmpop!(ge, gt, le, lt);

///
/// ### Integer#>>
///
/// - self >> bits -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3e=3e.html]
#[monoruby_builtin]
fn shr(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    super::op::shr_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

/// Constant-fold `lhs >> rhs` for two i63 fixnums.
///
/// Returns `Some(result)` if the result fits in an i63 fixnum and matches
/// `safe_int_shr` / `safe_int_shl` semantics. Returns `None` if folding
/// would require BigInt allocation or would error at runtime.
fn fold_shr(lhs: i64, rhs: i64) -> Option<i64> {
    if rhs >= 0 {
        // right shift never grows; always fits in i63.
        let r = if rhs >= 64 {
            if lhs >= 0 { 0 } else { -1 }
        } else {
            lhs >> rhs
        };
        Some(r)
    } else {
        // n >> -k == n << k
        let k = (-rhs) as u64;
        fold_shl_pos(lhs, k)
    }
}

/// Constant-fold `lhs << rhs` for two i63 fixnums.
///
/// Returns `Some(result)` if the result fits in an i63 fixnum. Returns
/// `None` if the result would overflow into a BigInt or if `rhs` is too
/// large for a runtime-safe shift (matching `safe_int_shl` semantics).
fn fold_shl(lhs: i64, rhs: i64) -> Option<i64> {
    if rhs >= 0 {
        let k = rhs as u64;
        fold_shl_pos(lhs, k)
    } else {
        // n << -k == n >> k; right shift always fits.
        let k = (-rhs) as u64;
        let r = if k >= 64 {
            if lhs >= 0 { 0 } else { -1 }
        } else {
            lhs >> k
        };
        Some(r)
    }
}

/// Helper: fold `lhs << k` (k >= 0). Returns `None` if the result would
/// overflow i63 (and thus require BigInt) or fail at runtime.
fn fold_shl_pos(lhs: i64, k: u64) -> Option<i64> {
    if lhs == 0 {
        return Some(0);
    }
    if k >= 63 {
        // Would overflow i63 for any non-zero lhs, or be a runtime error
        // when k > u32::MAX (handled by safe_int_shl as RangeError).
        return None;
    }
    // `checked_shl` only guards the shift amount (k >= 64), not the value
    // overflow `lhs << k` silently drops the high bits (e.g. `3 << 62`).
    // Confirm the shift is lossless by shifting back before trusting it, then
    // require the result to fit an i63 fixnum; otherwise fold is not possible.
    let k = k as u32;
    let result = lhs.wrapping_shl(k);
    if result.wrapping_shr(k) == lhs && Value::is_i63(result) {
        Some(result)
    } else {
        None
    }
}

fn integer_shr(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    rhs_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    if rhs_class != Some(CachedClass::INTEGER) {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;

    // Constant folding: both operands are concrete fixnums.
    if let Some(lhs) = state.is_fixnum_literal(recv)
        && let Some(rhs) = state.is_fixnum_literal(args)
        && let Some(folded) = fold_shr(lhs.get(), rhs.get())
    {
        state.def_C(dst, Immediate::check_fixnum(folded).unwrap());
        return true;
    }

    // `>>` keeps the sign; a right shift by a constant also drops bits.
    let recv_range = state.int_range(recv);
    let range = match state.is_fixnum_literal(args) {
        Some(k) if k.get() >= 0 => IntRange::shr_imm(recv_range, k.get().min(64) as u32),
        _ => IntRange::shl(recv_range),
    };
    state.load(ir, recv, GP::Rdi);
    if let Some(rhs) = state.is_fixnum_literal(args) {
        let rhs = rhs.get();
        if rhs >= 0 {
            // n >> k (k >= 0): right shift
            ir.inline(move |r#gen, _, _, _| r#gen.gen_shr_imm(rhs.min(64) as u8));
        } else {
            // n >> -k: equivalent to n << k
            let k = (-rhs) as u64;
            if k < 64 {
                let deopt = ir.new_deopt(state);
                ir.inline(move |r#gen, _, labels, _| {
                    {
                        let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                        r#gen.gen_shl_rhs_imm(k as u8, &d)
                    }
                });
            } else {
                // shift too large for inline: only 0 stays 0, else deopt.
                let deopt = ir.new_deopt(state);
                ir.inline(move |r#gen, _, labels, _| {
                    let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                    shl_overflow_zero(r#gen, &d)
                });
            }
        }
    } else {
        // Variable shift amount.
        state.load_fixnum(ir, args, GP::Rcx);
        let deopt = ir.new_deopt(state);
        ir.inline(move |r#gen, _, labels, _| {
            let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
            r#gen.gen_shr(&d)
        });
    }
    state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    set_range(state, dst, range);
    true
}

/// Record what an inlined integer method proved about its result
/// (`doc/jit_int_range.md`).
fn set_range(state: &mut AbstractState, dst: Option<SlotId>, range: IntRange) {
    if let Some(dst) = dst {
        state.set_int_range(dst, range);
    }
}

/// Inline body for `n << k` / `n >> -k` with `k >= 64`: a non-zero `n`
/// overflows (deopt); `0` shifts to `0`. Shared by `integer_shl`/`integer_shr`.
fn shl_overflow_zero(r#gen: &mut Codegen, deopt: &DestLabel) {
    let z = Value::i32(0).id() as i64;
    r#gen.emit_shl_overflow_zero(z, deopt);
}

///
/// ### Integer#<<
///
/// - self << bits -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=3c=3c.html]
#[monoruby_builtin]
fn shl(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    super::op::shl_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

fn integer_shl(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    rhs_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    if rhs_class != Some(CachedClass::INTEGER) {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;

    // Constant folding: both operands are concrete fixnums.
    if let Some(lhs) = state.is_fixnum_literal(recv)
        && let Some(rhs) = state.is_fixnum_literal(args)
        && let Some(folded) = fold_shl(lhs.get(), rhs.get())
    {
        state.def_C(dst, Immediate::check_fixnum(folded).unwrap());
        return true;
    }

    // `<<` keeps the sign (an overflow deopts); a left shift by a negative
    // constant is a right shift.
    let recv_range = state.int_range(recv);
    let range = match state.is_fixnum_literal(args) {
        Some(k) if k.get() < 0 => IntRange::shr_imm(recv_range, (-k.get()).min(64) as u32),
        _ => IntRange::shl(recv_range),
    };
    state.load(ir, recv, GP::Rdi);
    if let Some(rhs) = state.is_fixnum_literal(args) {
        let rhs = rhs.get();
        if rhs >= 0 && rhs < 64 {
            // n << k (0 <= k < 64): left shift
            let deopt = ir.new_deopt(state);
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                r#gen.gen_shl_rhs_imm(rhs as u8, &d)
            });
        } else if rhs < 0 {
            // n << -k: equivalent to n >> k
            let k = (-rhs) as u64;
            ir.inline(move |r#gen, _, _, _| r#gen.gen_shr_imm(k.min(64) as u8));
        } else {
            // rhs >= 64: non-zero lhs overflows (deopt); 0 stays 0.
            let deopt = ir.new_deopt(state);
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                shl_overflow_zero(r#gen, &d)
            });
        }
    } else {
        // Variable shift amount.
        state.load_fixnum(ir, args, GP::Rcx);
        let deopt = ir.new_deopt(state);
        // Literal-lhs fast path (`gen_shl_lhs_imm`, both backends): the
        // left-shift overflow bound is the literal's `leading_zeros()`, a
        // compile-time constant, so the runtime shift-back overflow check
        // folds to a single constant compare.
        if let Some(lhs) = state.is_fixnum_literal(recv) {
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                r#gen.gen_shl_lhs_imm(lhs.get(), &d)
            });
        } else {
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                r#gen.gen_shl(&d)
            });
        }
    }
    state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    set_range(state, dst, range);
    true
}

///
/// ### Integer#%
///
/// - self % other -> Numeric
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=25.html]
#[monoruby_builtin]
fn int_rem(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    super::op::rem_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

///
/// ### Integer#__fdiv_coerce
///
/// - __fdiv_coerce(other) -> Float
///
/// `Integer#fdiv` with an argument that is neither an Integer nor a
/// Float (`builtins/integer.rb`): CRuby's
/// `NUM2DBL(rb_num_coerce_bin(x, y, idFdiv))`.
#[monoruby_builtin]
fn int_fdiv_coerce(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let res = crate::coerce::num_coerce_bin(
        vm,
        globals,
        IdentId::get_id("fdiv"),
        lfp.self_val(),
        lfp.arg(0),
        "Integer",
    )?;
    if res.try_float().is_some() {
        return Ok(res);
    }
    Ok(Value::float(crate::builtins::thread::num2dbl(
        vm, globals, res,
    )?))
}

fn integer_rem(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    rhs_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;

    match rhs_class {
        Some(CachedClass::INTEGER) => integer_rem_int_rhs(state, ir, dst, recv, args),
        Some(CachedClass::FLOAT) => integer_rem_float_rhs(state, ir, dst, recv, args),
        _ => false,
    }
}

fn integer_rem_int_rhs(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    dst: Option<SlotId>,
    recv: SlotId,
    args: SlotId,
) -> bool {
    // Constant folding: both operands are concrete fixnums and rhs != 0.
    // ruby_mod of two i63 values always fits in i63.
    if let Some(lhs) = state.is_fixnum_literal(recv)
        && let Some(rhs) = state.is_fixnum_literal(args)
        && !rhs.get().is_zero()
    {
        let result = lhs.get().ruby_mod(&rhs.get());
        state.def_C(dst, Immediate::check_fixnum(result).unwrap());
        return true;
    }

    // Power-of-two RI optimization: lhs % positive_power_of_2
    // → lhs & mask, where mask = (rhs - 1) << 1 | 1 = rhs * 2 - 1
    // applied directly on the tagged fixnum (the tag bit is preserved
    // since both operands have LSB = 1). The bitwise AND matches Ruby's
    // floor-mod semantics for any sign of lhs as long as the divisor
    // is a positive power of 2 (two's-complement makes this work).
    if let Some(rhs) = state.is_fixnum_literal(args) {
        let rhs_val = rhs.get();
        if rhs_val > 0 && (rhs_val as u64).is_power_of_two() {
            state.load_fixnum(ir, recv, GP::Rdi);
            let mask = rhs_val * 2 - 1;
            // lhs % 2^k == lhs & mask, applied to the tagged fixnum.
            ir.inline(move |r#gen, _, _, _| r#gen.emit_int_rem_pow2_mask(mask));
            state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
            set_range(state, dst, IntRange::rem_imm(rhs_val));
            return true;
        }
    }

    // Ruby's `%` takes the divisor's sign: a non-negative divisor bounds
    // the remainder.
    let range = match state.is_fixnum_literal(args) {
        Some(c) => IntRange::rem_imm(c.get()),
        None => IntRange::rem(state.int_range(recv), state.int_range(args)),
    };
    state.load_fixnum(ir, recv, GP::Rdi);
    state.load_fixnum(ir, args, GP::Rsi);
    let deopt = ir.new_deopt(state);
    ir.inline(move |r#gen, _, labels, _| {
        let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
        r#gen.gen_int_rem(&d)
    });
    state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    set_range(state, dst, range);
    true
}

fn integer_rem_float_rhs(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    dst: Option<SlotId>,
    recv: SlotId,
    args: SlotId,
) -> bool {
    state.float_rem(ir, crate::executor::op::rem_ff, dst, recv, args, true)
}

///
/// ### Integer#**
///
/// - self ** other -> Numeric
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=2a=2a.html]
#[monoruby_builtin]
fn int_pow(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    super::op::pow_values_raw(vm, globals, lfp.self_val(), lfp.arg(0), false)
        .ok_or_else(|| vm.take_error())
}

fn integer_pow(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    rhs_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;

    match rhs_class {
        Some(CachedClass::INTEGER) => integer_pow_int_rhs(state, ir, dst, recv, args),
        Some(CachedClass::FLOAT) => integer_pow_float_rhs(state, ir, dst, recv, args),
        _ => false,
    }
}

fn integer_pow_int_rhs(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    dst: Option<SlotId>,
    recv: SlotId,
    args: SlotId,
) -> bool {
    // Constant folding: both operands are concrete fixnums.
    // Only fold when the result fits in i63 (matches the previous
    // hardcoded BinOpK::Exp folding).
    if let Some(lhs) = state.is_fixnum_literal(recv)
        && let Some(rhs) = state.is_fixnum_literal(args)
        && let Ok(rhs_u32) = u32::try_from(rhs.get())
        && let Some(result) = lhs.get().checked_pow(rhs_u32)
        && let Some(imm) = Immediate::check_fixnum(result)
    {
        state.def_C(dst, imm);
        return true;
    }

    state.load_fixnum(ir, recv, GP::Rdi);
    state.load_fixnum(ir, args, GP::Rsi);
    let using_fpr = state.get_using_fpr(ir);
    // `pow_ii` runs no Ruby code: it builds an Integer / Bignum / Rational
    // or raises (ZeroDivisionError, "exponent is too large").
    let error = ir.new_error_pure(state);
    ir.inline(move |r#gen, _, labels, _| r#gen.gen_int_pow(using_fpr, &labels[error]));
    state.def_reg2acc(ir, GP::Rax, dst);
    true
}

fn integer_pow_float_rhs(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    dst: Option<SlotId>,
    recv: SlotId,
    args: SlotId,
) -> bool {
    // Constant folding: both operands are concrete (Integer or Float).
    // The result of (lhs as f64).powf(rhs) is a Float for non-negative
    // base, and may be Complex (NaN-trigger) for negative base. Only
    // fold the safe Float case here; let the runtime helper handle
    // the Complex path.
    if let Some(lhs) = state.coerce_C_f64(recv)
        && let Some(rhs) = state.coerce_C_f64(args)
    {
        let result = lhs.powf(rhs);
        if !(result.is_nan() && lhs < 0.0) && state.def_C_float(dst, result) {
            return true;
        }
        // else: fall through to runtime call
    }

    let lhs_fpr = state.load_fpr_fixnum(ir, recv);
    let rhs_fpr = state.load_fpr(ir, args);
    let using_fpr = state.get_using_fpr(ir);
    ir.inline(move |r#gen, _, _, base| r#gen.gen_int_pow_if(lhs_fpr, rhs_fpr, using_fpr, base));
    state.def_reg2acc(ir, GP::Rax, dst);
    true
}

/// The inline generator for `Integer#-@` — a thin dispatch over the state
/// emission primitive (constant fold, else guard + in-place negate with an
/// overflow deopt).
fn integer_neg_gen() -> Box<InlineGenUnary> {
    Box::new(move |state, ir, _, store, callid, _recv_class| {
        let callsite = &store[callid];
        if !callsite.is_simple() {
            return false;
        }
        let CallSiteInfo { dst, recv, .. } = *callsite;
        state.unop_integer_neg(ir, dst, recv);
        true
    })
}

/// The inline generator for `Integer#~`.
fn integer_bitnot_gen() -> Box<InlineGenUnary> {
    Box::new(move |state, ir, _, store, callid, _recv_class| {
        let callsite = &store[callid];
        if !callsite.is_simple() {
            return false;
        }
        let CallSiteInfo { dst, recv, .. } = *callsite;
        state.unop_integer_bitnot(ir, dst, recv);
        true
    })
}

/// Factory for the [`InlineGenBinary`] of an Integer arithmetic / bitwise
/// operator. The generator is a thin dispatch over the state emission
/// primitives: `Integer op Integer` takes the register-allocated fixnum path
/// (`binop_integer`: constant fold, immediate form, GP path with overflow
/// deopt), and the mixed pair (`1 + 2.0` — `Integer#+` with a Float
/// argument) computes in xmm via `binop_float`, arithmetic kinds only: a
/// bitwise op with a Float rhs declines and takes the ordinary method call
/// (which raises `TypeError`, where the old `binop_type` collapse hit a
/// per-arch `unreachable!`).
fn integer_binop_gen(kind: BinOpK) -> Box<InlineGenBinary> {
    Box::new(
        move |state, ir, _, store, callid, _recv_class, rhs_class| {
            let callsite = &store[callid];
            if !callsite.is_simple() {
                return BinaryInlineOutcome::Declined;
            }
            let CallSiteInfo {
                dst, recv, args, ..
            } = *callsite;
            match rhs_class {
                Some(CachedClass::INTEGER) => {
                    // A bignum-constant operand (`x & 0xffff_ffff_ffff_ffff`,
                    // the dewasm mask idiom) has no fixnum lowering: the
                    // fixnum guard would land on the constant and fail on
                    // every execution. Decline to the direct-call residual.
                    if state.is_bigint_literal_sign(recv).is_some()
                        || state.is_bigint_literal_sign(args).is_some()
                    {
                        return BinaryInlineOutcome::Declined;
                    }
                    state.binop_integer(ir, kind, dst, recv, args);
                    BinaryInlineOutcome::Done
                }
                Some(CachedClass::FLOAT)
                    if matches!(kind, BinOpK::Add | BinOpK::Sub | BinOpK::Mul | BinOpK::Div) =>
                {
                    state.binop_float(
                        ir,
                        kind,
                        dst,
                        FBinOpInfo {
                            lhs: recv,
                            rhs: args,
                            lhs_class: FOpClass::Integer,
                            rhs_class: FOpClass::Float,
                        },
                    );
                    BinaryInlineOutcome::Done
                }
                _ => BinaryInlineOutcome::Declined,
            }
        },
    )
}

/// Factory for the [`InlineGenBinary`] of an Integer comparison operator.
/// The boolean goes to the callsite dst (`gen_cmp_integer` /
/// `gen_cmp_float`, constant compares folded there) — unless only the
/// following conditional branch reads it (`JitContext::wants_cond_flags`):
/// then the compare leaves its answer in the condition flags
/// (`gen_cmp_integer_flags` / `gen_cmp_float_flags`) for that branch.
fn integer_cmp_gen(kind: CmpKind) -> Box<InlineGenBinary> {
    Box::new(
        move |state, ir, ctx, store, callid, _recv_class, rhs_class| {
            integer_cmp_inline(kind, state, ir, ctx, store, callid, rhs_class)
        },
    )
}

/// The body of [`integer_cmp_gen`], for a receiver proven a fixnum. Also
/// `!=` on an Integer while `Integer#==` is the builtin: `Integer` has no
/// `!=` of its own, and `BasicObject#!=`'s generator (`object::object_ne`)
/// hands the case here.
pub(in crate::builtins) fn integer_cmp_inline(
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
    let CallSiteInfo {
        dst, recv, args, ..
    } = *callsite;
    let float_info = match rhs_class {
        Some(CachedClass::INTEGER) => None,
        Some(CachedClass::FLOAT) => Some(FBinOpInfo {
            lhs: recv,
            rhs: args,
            lhs_class: FOpClass::Integer,
            rhs_class: FOpClass::Float,
        }),
        _ => return BinaryInlineOutcome::Declined,
    };
    if let Some(info) = float_info
        && !state.float_cmp_literals_exact(info)
    {
        return BinaryInlineOutcome::Declined;
    }
    if let Some(slot) = ctx.wants_cond_flags(dst) {
        let flags = match float_info {
            None => {
                // Taken before the compare parks its result temporary,
                // which may be an operand's slot.
                let ops = state.cmp_operands(kind, recv, args);
                state
                    .gen_cmp_integer_flags(ir, kind, slot, recv, args)
                    .map(|flags| (flags, Some(ops)))
            }
            Some(info) => state.gen_cmp_float_flags(ir, slot, info, kind).map(|f| (f, None)),
        };
        if let Some((flags, ops)) = flags {
            match ops {
                Some(ops) => ctx.set_cond_flags_int_cmp(slot, flags, ops),
                None => ctx.set_cond_flags(slot, flags),
            }
            return BinaryInlineOutcome::Done;
        }
    }
    match float_info {
        None => state.gen_cmp_integer(ir, kind, dst, recv, args),
        Some(info) => state.gen_cmp_float(ir, dst, info, kind),
    }
    BinaryInlineOutcome::Done
}

///
/// JIT-inline `Integer#[nth]`, the single-bit-extraction form, when `nth`
/// is a compile-time fixnum literal. The receiver's `INTEGER_CLASS` guard
/// has already proven Fixnum, so the whole method collapses to a
/// shift/and/or triple (see `gen_bit_index_imm`) instead of a call into
/// `index`, which pays a `Value::unpack` and a `coerce_to_int_i64` per bit.
///
/// Only the literal-`nth` shape is inlined: emulator-style bit tests
/// (`data[7]`, `@_a[6]`) are overwhelmingly constant-indexed, and a
/// variable `nth` would need the negative / out-of-range branches inline
/// for no measured benefit.
///
fn integer_index(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    nth_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    // `self[lo..hi]` with a literal range (`@nr50[4..6]`): a bit field.
    if let Some((shift, mask)) = state
        .is_range_literal(callsite.args)
        .and_then(|range| bit_field_of(&range))
    {
        let CallSiteInfo { dst, recv, .. } = *callsite;
        state.load(ir, recv, GP::Rdi);
        ir.inline(move |r#gen, _, _, _| r#gen.gen_bit_field_imm(shift, mask));
        state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
        set_range(state, dst, IntRange::of_const(mask as i64));
        return true;
    }
    // `self[nth, len]` / other `self[range]` keep the generic path.
    if nth_class != Some(CachedClass::INTEGER) {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;
    let Some(nth) = state.is_fixnum_literal(args) else {
        // A variable index: guard it fixnum and shift by register — the
        // same tagged-form trick as the immediate path, clamped and
        // negative-checked at run time (`gen_bit_index_var`).
        state.load(ir, recv, GP::Rdi);
        state.load_fixnum(ir, args, GP::Rcx);
        ir.inline(move |r#gen, _, _, _| r#gen.gen_bit_index_var());
        state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
        set_range(state, dst, IntRange::bits(1));
        return true;
    };
    let nth = nth.get();

    // A negative bit position always reads 0.
    if nth < 0 {
        state.def_C(dst, Immediate::check_fixnum(0).unwrap());
        return true;
    }

    // Both operands concrete: fold.
    if let Some(base) = state.is_fixnum_literal(recv) {
        let bit = (base.get() >> nth.min(63)) & 1;
        state.def_C(dst, Immediate::check_fixnum(bit).unwrap());
        return true;
    }

    let nth = nth.min(63) as u8;
    state.load(ir, recv, GP::Rdi);
    ir.inline(move |r#gen, _, _, _| r#gen.gen_bit_index_imm(nth));
    state.def_reg2acc_fixnum(ir, GP::Rdi, dst);
    set_range(state, dst, IntRange::bits(1));
    true
}

///
/// The `(shift, mask)` of `self[lo..hi]` / `self[lo...hi]` as
/// `(self >> shift) & mask`, for a literal range of fixnum ends with
/// `0 <= lo <= hi` (non-empty) and a field narrow enough that the tagged
/// mask fits an `i32` immediate. An empty, negative, endless or wider range
/// keeps the generic path, whose answers for those are irregular
/// (`0xff[4..1]` is `0xff >> 4`).
///
fn bit_field_of(range: &RangeInner) -> Option<(u8, u32)> {
    let lo = range.start().try_fixnum()?;
    let mut hi = range.end().try_fixnum()?;
    if range.exclude_end() {
        hi -= 1;
    }
    if lo < 0 || hi < lo || lo > 62 {
        return None;
    }
    let width = hi - lo + 1;
    if width > 30 {
        return None;
    }
    Some((lo as u8, (1u32 << width) - 1))
}

///
/// Inline generator for `Integer#even?` / `#odd?` / `#zero?`: the
/// receiver is a guard-proven fixnum, so each is a few branchless
/// instructions on the tagged word (see the arch `gen_fixnum_parity` /
/// `gen_fixnum_zero_p`). The result slot is typed `BOOL`.
fn integer_pred(
    kind: IntegerPred,
) -> impl Fn(
    &mut AbstractState,
    &mut AsmIr,
    &JitContext,
    &Store,
    CallSiteId,
    Option<CachedClass>,
    Option<CachedClass>,
) -> bool {
    move |state, ir, ctx, store, callid, _, _| {
        let callsite = &store[callid];
        if !callsite.is_simple() || callsite.pos_num != 0 {
            return false;
        }
        let CallSiteInfo { dst, recv, .. } = *callsite;
        // The result feeds the next conditional branch only (`if a.even?`):
        // test the tagged word and leave the answer in the condition flags —
        // no boolean Value, no truthiness retest. The receiver is a
        // guard-proven fixnum; bit 1 of `2n+1` is the parity, and the tagged
        // zero is exactly 1.
        if let Some(dst) = ctx.wants_cond_flags(dst) {
            // Nothing may come between the flags and their branch, and the
            // branch is a block boundary: settle the GP residents first.
            state.flush_gp(ir);
            state.load(ir, recv, GP::Rdi);
            let flags = match kind {
                // even? is true when bit 1 is clear.
                IntegerPred::Even => {
                    ir.test_bit_flags(GP::Rdi, 1);
                    CondFlags::Int(CmpKind::Eq)
                }
                IntegerPred::Odd => {
                    ir.test_bit_flags(GP::Rdi, 1);
                    CondFlags::Int(CmpKind::Ne)
                }
                IntegerPred::Zero => {
                    ir.cmp_imm_flags(GP::Rdi, 1);
                    CondFlags::Int(CmpKind::Eq)
                }
            };
            // The temp is the branch's sole use; park a nil so any later
            // write-back of the dead slot is still a Value.
            state.def_C(dst, Immediate::nil());
            ctx.set_cond_flags(dst, flags);
            return true;
        }
        if let Some(dst) = dst {
            state.load(ir, recv, GP::Rdi);
            ir.inline(move |r#gen, _, _, _| match kind {
                IntegerPred::Even => r#gen.gen_fixnum_parity(false),
                IntegerPred::Odd => r#gen.gen_fixnum_parity(true),
                IntegerPred::Zero => r#gen.gen_fixnum_zero_p(),
            });
            state.def_reg2acc_class(ir, GP::Rdi, dst, BOOL_CLASS);
        }
        true
    }
}

#[derive(Clone, Copy)]
enum IntegerPred {
    Even,
    Odd,
    Zero,
}

///
/// ### Integer#[]
///
/// self[nth] -> Integer
/// self[nth, len] -> Integer
/// self[range] -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/=5b=5d.html]
#[monoruby_builtin]
fn index(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    if let Some(len_val) = lfp.try_arg(1) {
        // self[nth, len] form
        let nth = lfp.arg(0).coerce_to_int_i64(vm, globals)?;
        let len = len_val.coerce_to_int_i64(vm, globals)?;
        if len < 0 {
            // Negative length: ignore length, extract all bits from nth onward
            // Equivalent to n >> nth (or n << |nth| for negative nth)
            return match self_val.unpack() {
                RV::Fixnum(base) => {
                    if nth >= 0 {
                        if nth >= 64 {
                            Ok(Value::integer(if base < 0 { -1 } else { 0 }))
                        } else {
                            Ok(Value::integer(base >> nth))
                        }
                    } else {
                        Ok(Value::bigint(BigInt::from(base) << (-nth) as usize))
                    }
                }
                RV::BigInt(base) => {
                    if nth >= 0 {
                        Ok(Value::bigint(base >> nth as usize))
                    } else {
                        Ok(Value::bigint(base << (-nth) as usize))
                    }
                }
                _ => unreachable!(),
            };
        }
        match self_val.unpack() {
            RV::Fixnum(base) => {
                if nth < 0 {
                    // Negative nth: shift left by |nth|, then mask
                    let shifted = BigInt::from(base) << (-nth) as usize;
                    let mask = if len >= 64 {
                        (BigInt::from(1) << len as usize) - 1
                    } else {
                        BigInt::from((1i64 << len) - 1)
                    };
                    return Ok(Value::bigint(shifted & mask));
                }
                let shifted = if nth >= 64 {
                    if base < 0 { -1i64 } else { 0i64 }
                } else {
                    base >> nth
                };
                let mask = if len >= 64 { -1i64 } else { (1i64 << len) - 1 };
                Ok(Value::integer(shifted & mask))
            }
            RV::BigInt(base) => {
                let shifted = if nth >= 0 {
                    base >> nth as usize
                } else {
                    base << (-nth) as usize
                };
                // Limit mask size to avoid OOM on huge len values.
                // If len exceeds the bit length of shifted, masking is a no-op for non-negative values.
                let bits = shifted.bits() as i64;
                if len > bits + 1 {
                    // For non-negative shifted, all bits fit within len, so no masking needed.
                    // For negative shifted, extracting len bits gives the two's complement representation.
                    if shifted >= BigInt::ZERO {
                        Ok(Value::bigint(shifted))
                    } else {
                        let mask = (BigInt::from(1) << len as usize) - 1;
                        Ok(Value::bigint(shifted & mask))
                    }
                } else {
                    let mask = (BigInt::from(1) << len as usize) - 1;
                    Ok(Value::bigint(shifted & mask))
                }
            }
            _ => unreachable!(),
        }
    } else {
        let arg0 = lfp.arg(0);
        // Try to_int coercion for non-integer, non-bigint arguments
        let index = match arg0.unpack() {
            RV::Fixnum(_) | RV::BigInt(_) => arg0,
            _ => {
                if arg0.is_range().is_some() {
                    arg0
                } else {
                    // Coerce to Integer via to_int; allow BigInt results
                    arg0.coerce_to_int(vm, globals)?
                }
            }
        };
        op::integer_index1(vm, globals, self_val, index)
    }
}

///
/// ### Integer#even?
///
/// - even? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/even=3f.html]
#[monoruby_builtin]
fn even_(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let b = match lfp.self_val().unpack() {
        RV::Fixnum(i) => i % 2 == 0,
        RV::BigInt(b) => (b % 2u32).is_zero(),
        _ => unreachable!(),
    };
    Ok(Value::bool(b))
}

///
/// ### Integer#odd?
///
/// - odd? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/odd=3f.html]
#[monoruby_builtin]
fn odd_(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let b = match lfp.self_val().unpack() {
        RV::Fixnum(i) => i % 2 != 0,
        RV::BigInt(b) => !(b % 2u32).is_zero(),
        _ => unreachable!(),
    };
    Ok(Value::bool(b))
}

///
/// ### Numeric#nonzero?
///
/// - nonzero? -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Numeric/i/nonzero=3f.html]
#[monoruby_builtin]
fn nonzero_(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    if match lfp.self_val().unpack() {
        RV::Fixnum(i) => i == 0,
        RV::BigInt(b) => b.is_zero(),
        _ => unreachable!(),
    } {
        Ok(Value::nil())
    } else {
        Ok(lfp.self_val())
    }
}

///
/// ### Numeric#zero?
///
/// - zero? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Numeric/i/zero=3f.html]
#[monoruby_builtin]
fn zero_(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let b = match lfp.self_val().unpack() {
        RV::Fixnum(i) => i == 0,
        RV::BigInt(b) => b.is_zero(),
        _ => unreachable!(),
    };
    Ok(Value::bool(b))
}

///
/// ### Integer#pow
///
/// - pow(other) -> Numeric
/// - pow(other, mod) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/pow.html]
#[monoruby_builtin]
fn pow(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let exp = lfp.arg(0);
    if let Some(mod_val) = lfp.try_arg(1) {
        // 3-argument form: pow(exp, mod)
        if !exp.is_integer() {
            return Err(MonorubyErr::typeerr(
                "Integer#pow() 2nd argument not allowed unless a 1st argument is integer",
            ));
        }
        // CRuby's `rb_int_powm`, in its order: the exponent's sign, then
        // the modulus' type, then a zero modulus. Neither the exponent
        // nor the modulus has to fit a machine word (#1930).
        let to_big = |v: Value| match v.unpack() {
            RV::Fixnum(i) => BigInt::from(i),
            RV::BigInt(b) => b.clone(),
            _ => unreachable!(),
        };
        let exp = to_big(exp);
        if num::Signed::is_negative(&exp) {
            return Err(MonorubyErr::rangeerr(
                "Integer#pow() 1st argument cannot be negative when 2nd argument specified",
            ));
        }
        if !mod_val.is_integer() {
            return Err(MonorubyErr::typeerr(
                "Integer#pow() 2nd argument not allowed unless all arguments are integers",
            ));
        }
        let modulus = to_big(mod_val);
        if modulus.is_zero() {
            return Err(MonorubyErr::divide_by_zero());
        }
        // `modpow` rounds like `Integer#%`: the result takes the sign of
        // the modulus.
        Ok(Value::bigint(to_big(lfp.self_val()).modpow(&exp, &modulus)))
    } else {
        // 2-argument form: pow(exp) — delegate to ** operator
        let lhs = lfp.self_val();
        vm.invoke_method_inner(globals, IdentId::_POW, lhs, &[exp], None, None)
    }
}

// ---- Integer#floor, ceil, truncate, round ----

/// Convert self to BigInt.
fn self_to_bigint(lfp: Lfp) -> BigInt {
    match lfp.self_val().unpack() {
        RV::Fixnum(i) => BigInt::from(i),
        RV::BigInt(b) => b.clone(),
        _ => unreachable!(),
    }
}

/// Compute 10^n as BigInt.
fn pow10(n: u32) -> BigInt {
    BigInt::from(10u64).pow(n)
}

/// A Fixnum receiver and `10^neg` as `i128`s, for the digit counts whose
/// power of ten fits an `i64` (1..=18). A Fixnum's magnitude is below
/// 2^62, so every quotient and product below stays inside `i128` and the
/// BigInt arithmetic (a few hundred Ir and several allocations per call)
/// is only needed for a Bignum receiver or a larger digit count.
fn fixnum_and_pow10(lfp: Lfp, neg: u32) -> Option<(i128, i128)> {
    let x = lfp.self_val().try_fixnum()?;
    (neg <= 18).then(|| (x as i128, 10i128.pow(neg)))
}

///
/// ### Integer#floor
///
/// - floor(ndigits = 0) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/floor.html]
#[monoruby_builtin]
fn int_floor(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ndigits = if let Some(d) = lfp.try_arg(0) {
        d.num2long(vm, globals)?
    } else {
        return Ok(lfp.self_val());
    };
    if ndigits >= 0 {
        return Ok(lfp.self_val());
    }
    let neg = (-ndigits) as u32;
    if let Some((x, d)) = fixnum_and_pow10(lfp, neg) {
        return Ok(Value::from_i128(x.div_euclid(d) * d));
    }
    let d = pow10(neg);
    let val = self_to_bigint(lfp);
    // Ruby integer division floors toward negative infinity.
    let quot = num::integer::div_floor(val, d.clone());
    Ok(Value::bigint(quot * d))
}

///
/// ### Integer#ceil
///
/// - ceil(ndigits = 0) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/ceil.html]
#[monoruby_builtin]
fn int_ceil(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ndigits = if let Some(d) = lfp.try_arg(0) {
        d.num2long(vm, globals)?
    } else {
        return Ok(lfp.self_val());
    };
    if ndigits >= 0 {
        return Ok(lfp.self_val());
    }
    let neg = (-ndigits) as u32;
    if let Some((x, d)) = fixnum_and_pow10(lfp, neg) {
        return Ok(Value::from_i128(-((-x).div_euclid(d)) * d));
    }
    let d = pow10(neg);
    let val = self_to_bigint(lfp);
    let quot = num::integer::div_ceil(val, d.clone());
    Ok(Value::bigint(quot * d))
}

///
/// ### Integer#truncate
///
/// - truncate(ndigits = 0) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/truncate.html]
#[monoruby_builtin]
fn int_truncate(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let ndigits = if let Some(d) = lfp.try_arg(0) {
        d.num2long(vm, globals)?
    } else {
        return Ok(lfp.self_val());
    };
    if ndigits >= 0 {
        return Ok(lfp.self_val());
    }
    let neg = (-ndigits) as u32;
    if let Some((x, d)) = fixnum_and_pow10(lfp, neg) {
        return Ok(Value::from_i128(x / d * d));
    }
    let d = pow10(neg);
    let val = self_to_bigint(lfp);
    // Truncate toward zero.
    let (quot, _) = num::integer::div_rem(val, d.clone());
    Ok(Value::bigint(quot * d))
}

///
/// ### Integer#round
///
/// - round(ndigits = 0, half: :up) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/round.html]
#[monoruby_builtin]
fn int_round(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby's `int_round`: without a digit count the receiver is the
    // answer and the keywords are not even looked at, so
    // `12.round(half: :even, ndigits: 1)` is 12 (#1956). With one, the
    // only keyword is `half:`.
    let Some(ndigits) = lfp.try_arg(0) else {
        return Ok(lfp.self_val());
    };
    let ndigits = ndigits.num2long(vm, globals)?;
    if ndigits > (i32::MAX as i64) || ndigits < (i32::MIN as i64) {
        return Err(MonorubyErr::rangeerr(format!(
            "integer {ndigits} too {} to convert to 'int'",
            if ndigits < 0 { "small" } else { "big" },
        )));
    }
    let mut half = None;
    if let Some(opts) = lfp.try_arg(1).and_then(|v| v.try_hash_ty()) {
        let mut unknown = vec![];
        let mut mode = None;
        for (k, v) in opts.iter() {
            if k.try_symbol() == Some(IdentId::get_id("half")) {
                mode = Some(v);
            } else {
                unknown.push(k.inspect(&globals.store));
            }
        }
        if !unknown.is_empty() {
            return Err(MonorubyErr::argumenterr(format!(
                "unknown keyword{}: {}",
                if unknown.len() == 1 { "" } else { "s" },
                unknown.join(", ")
            )));
        }
        if let Some(mode) = mode {
            half = super::float::parse_half_mode(vm, globals, mode)?;
        }
    }
    if ndigits >= 0 {
        return Ok(lfp.self_val());
    }
    let neg = (-ndigits) as u32;
    if let Some((x, d)) = fixnum_and_pow10(lfp, neg) {
        use crate::value::RoundHalf;
        let (quot, rem) = (x.abs() / d, x.abs() % d);
        let half_d = d / 2;
        let up = rem > half_d
            || (rem == half_d
                && match half {
                    Some(RoundHalf::Down) => false,
                    Some(RoundHalf::Even) => quot % 2 != 0,
                    _ => true,
                });
        let r = (quot + up as i128) * d;
        return Ok(Value::from_i128(if x < 0 { -r } else { r }));
    }
    let d = pow10(neg);
    let val = self_to_bigint(lfp);
    let is_neg = val < BigInt::ZERO;
    let abs_val = if is_neg { -&val } else { val };
    let (quot, rem) = num::integer::div_rem(abs_val, d.clone());
    let half_d = &d / 2;
    let rounded_quot = if rem > half_d {
        &quot + 1
    } else if rem < half_d {
        quot.clone()
    } else {
        // Exactly halfway
        use crate::value::RoundHalf;
        match half {
            Some(RoundHalf::Down) => quot.clone(),
            Some(RoundHalf::Even) => {
                if &quot % 2 == BigInt::ZERO {
                    quot.clone()
                } else {
                    &quot + 1
                }
            }
            _ => {
                // :up (default) — round away from zero
                &quot + 1
            }
        }
    };
    let result = rounded_quot * d;
    Ok(Value::bigint(if is_neg { -result } else { result }))
}

///
/// ### Integer#size
///
/// - size -> Integer
///
/// Returns the number of bytes in the machine representation of the integer.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/size.html]
#[monoruby_builtin]
fn size(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    match lfp.self_val().unpack() {
        RV::Fixnum(_) => Ok(Value::integer(std::mem::size_of::<i64>() as i64)),
        RV::BigInt(b) => {
            // CRuby returns the number of bytes for the unsigned magnitude
            let bits = b.bits();
            let bytes = ((bits + 7) / 8) as i64;
            // Minimum 1 byte for zero
            Ok(Value::integer(bytes.max(1)))
        }
        _ => unreachable!(),
    }
}

///
/// ### Integer#bit_length
///
/// - bit_length -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/bit_length.html]
#[monoruby_builtin]
fn bit_length(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    match lfp.self_val().unpack() {
        RV::Fixnum(i) => {
            let n = if i < 0 { !(i as u64) } else { i as u64 };
            Ok(Value::integer(64 - n.leading_zeros() as i64))
        }
        RV::BigInt(b) => {
            use num::traits::sign::Signed;
            let bits = if b.is_negative() {
                // For negative numbers, bit_length = bits(~n) = bits(-n - 1)
                let complement: BigInt = -(b) - 1;
                complement.bits()
            } else {
                b.bits()
            };
            Ok(Value::integer(bits as i64))
        }
        _ => unreachable!(),
    }
}

///
/// ### Integer#to_s
///
/// - to_s(base = 10) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/to_s.html]
#[monoruby_builtin]
fn to_s(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let base = if let Some(b) = lfp.try_arg(0) {
        let b = b.num2long(vm, globals)?;
        if !(2..=36).contains(&b) {
            return Err(MonorubyErr::argumenterr(format!("invalid radix {}", b)));
        }
        b as u32
    } else {
        10
    };
    use crate::value::rvalue::{Encoding, RStringInner};
    if base == 10
        && let RV::Fixnum(i) = lfp.self_val().unpack()
    {
        // The common case, rendered on the stack: `format!` would
        // allocate a String only to copy it into the new object.
        let mut buf = [0u8; 20];
        let digits = fixnum_decimal(i, &mut buf);
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            digits,
            Encoding::UsAscii,
        )));
    }
    let s = match lfp.self_val().unpack() {
        RV::Fixnum(i) => {
            if base == 10 {
                format!("{}", i)
            } else {
                let negative = i < 0;
                let abs = if negative {
                    (i as i128).unsigned_abs()
                } else {
                    i as u128
                };
                let s = format_integer_base(abs, base);
                if negative { format!("-{}", s) } else { s }
            }
        }
        RV::BigInt(b) => {
            if base == 10 {
                format!("{}", b)
            } else {
                use num::traits::sign::Signed;
                let negative = b.is_negative();
                let abs = if negative { -b } else { b.clone() };
                let s = format_bigint_base(&abs, base);
                if negative { format!("-{}", s) } else { s }
            }
        }
        _ => unreachable!(),
    };
    Ok(Value::string_from_inner(RStringInner::from_encoding(
        s.as_bytes(),
        Encoding::UsAscii,
    )))
}

/// `i` in decimal, written right-aligned into `buf`; returns the digits.
/// A Fixnum is an i63, so 19 digits and a sign always fit.
fn fixnum_decimal(i: i64, buf: &mut [u8; 20]) -> &[u8] {
    let mut n = i.unsigned_abs();
    let mut at = buf.len();
    loop {
        at -= 1;
        buf[at] = b'0' + (n % 10) as u8;
        n /= 10;
        if n == 0 {
            break;
        }
    }
    if i < 0 {
        at -= 1;
        buf[at] = b'-';
    }
    &buf[at..]
}

fn format_integer_base(mut n: u128, base: u32) -> String {
    if n == 0 {
        return "0".to_string();
    }
    const DIGITS: &[u8] = b"0123456789abcdefghijklmnopqrstuvwxyz";
    let base = base as u128;
    let mut buf = Vec::new();
    while n > 0 {
        buf.push(DIGITS[(n % base) as usize]);
        n /= base;
    }
    buf.reverse();
    String::from_utf8(buf).unwrap()
}

fn format_bigint_base(n: &BigInt, base: u32) -> String {
    use num::Zero;
    if n.is_zero() {
        return "0".to_string();
    }
    const DIGITS: &[u8] = b"0123456789abcdefghijklmnopqrstuvwxyz";
    let base_big = BigInt::from(base);
    let mut buf = Vec::new();
    let mut val = n.clone();
    while !val.is_zero() {
        let rem = &val % &base_big;
        buf.push(DIGITS[rem.to_usize().unwrap()]);
        val /= &base_big;
    }
    buf.reverse();
    String::from_utf8(buf).unwrap()
}

#[cfg(test)]
mod tests {
    #[test]
    fn integer_round_inline() {
        // An argument-less `round` is the receiver, compiled in line; any
        // other call site takes the native path.
        run_test(
            r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            [5.round, -7.round, (10**20).round, (2**62).round, 12.round(-1),
             15.round(-1, half: :even), 12.round(half: :even, ndigits: 1),
             e { 12.round(1, foo: 2) }, 1.method(:round).arity]
            "##,
        );
    }

    #[test]
    fn integer_floor_ceil_truncate_ruby() {
        // The receiver itself with no digit count; a count goes to the
        // native `__floor` & co.
        run_test(
            r##"
            def e = (yield rescue "#{$!.class}: #{$!.message} #{$!.backtrace_locations.first.label}")
            xs = [0, 1234, -1234, 2**62 - 1, -(2**62), 2**70, -(2**70)]
            r = xs.map { |x| [x.floor, x.ceil, x.truncate, x.floor(-2), x.ceil(-2), x.truncate(-2), x.floor(2)] }
            r << [e { 5.floor(nil) }, e { 5.ceil("x") }, e { 5.truncate(1, 2) }, 5.floor(1.5), 5.method(:ceil).arity]
            r
            "##,
        );
    }

    #[test]
    fn integer_abs_ruby() {
        // `abs` / `magnitude` are Ruby (builtins/integer.rb).
        run_test(
            r#"
            [5.abs, (-5).abs, 0.abs, (-2**62).abs, (-2**62 + 1).abs, (2**62 - 1).abs,
             (-2**64).abs, (2**64).abs, (-3).magnitude, 3.method(:magnitude).owner,
             3.method(:abs).arity]
            "#,
        );
    }

    #[test]
    fn integer_round_negative_digits_fixnum() {
        // The i128 fast path of round / floor / ceil / truncate for a
        // Fixnum and 1..=18 digits, against the BigInt path beyond it.
        run_test(
            r#"
            xs = [12345, -12345, 15, 25, -15, -25, 35, -35, 4611686018427387903,
                  -4611686018427387904, 0, 5, -5, 10**17 * 5, -(10**17 * 5), 10**18 - 1]
            xs.flat_map do |x|
              [-1, -2, -17, -18, -19, -20].map do |d|
                [x.round(d), x.round(d, half: :even), x.round(d, half: :down),
                 x.round(d, half: :up), x.floor(d), x.ceil(d), x.truncate(d)]
              end
            end
            "#,
        );
    }
    use crate::tests::*;

    #[test]
    fn chr_tags_the_encoding_it_was_asked_for() {
        // `Integer#chr(enc)` used to build a BINARY string and hang the
        // encoding on it as a display label, so the byte it answered
        // could not be decoded as what it claimed to be: every one of
        // these was an `UndefinedConversionError` "from ASCII-8BIT"
        // (#1471).
        run_test_once(
            r#"
              %w[Windows-1252 IBM437 ISO-8859-1 ISO-8859-5 macRoman].map do |n|
                s = 0x8e.chr(n)
                [n, s.encoding.name, s.bytes, (s.encode("UTF-8").ord rescue $!.class.name)]
              end
            "#,
        );
    }

    #[test]
    fn chr_encodes_a_code_point_as_rb_enc_uint_chr_does() {
        // The Unicode encodings encode a scalar (UTF-16 / UTF-32 units,
        // CESU-8's surrogate pair, UTF8-MAC's UTF-8 bytes); every other
        // encoding spells the code point's own bytes and accepts them
        // only when its walker reads them back as one character, so
        // the refusal is "invalid codepoint" — "out of char range" is
        // for a value wider than anything the encoding encodes, and
        // for a value past a byte when no encoding was named.
        run_test_once(
            r##"
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s, v.valid_encoding?] : v; rescue => err; [err.class, err.message]; end }
            r = []
            [["EUC-JP", [0x41, 0xA4A2, 0x8EB1, 0x8FA2AF, 0x80, 0xA4, 0x8E, 0x3042, 0xFF, 0x1000000, 0xFFFFFFFF]],
             ["Shift_JIS", [0x82A0, 0xB1, 0x80, 0xA0, 0x3042, 0x10000]], ["Windows-31J", [0x8740, 0x87]], ["MacJapanese", [0x82A0]],
             ["EUC-KR", [0xC7D1, 0xC7, 0x3042, 0x10000]], ["CP949", [0x8C63]], ["Big5", [0xA4A4, 0xA4]], ["Big5-HKSCS", [0xA4A4]], ["GBK", [0x8140, 0x3042]],
             ["GB18030", [0x81308130, 0xB0A1, 0x81, 0x8130, 0x3042, 0xFFFFFFFF]], ["EUC-TW", [0x8EA2A1A1, 0xC4A1, 0x8E, 0xFFFFFFFF]],
             ["stateless-ISO-2022-JP", [0x92A4A2, 0xA4A2]], ["Emacs-Mule", [0x41, 0x92A4A2, 0x9CF0A1A1, 0x92]],
             ["UTF-8", [0x41, 0xE9, 0x3042, 0x1F600, 0xD800, 0xDFFF, 0x10FFFF, 0x110000, 0xFFFFFFFE, 0xFFFFFFFF]],
             ["UTF8-MAC", [0x3042, 0xC3A9, 0xD800]], ["CESU-8", [0xC6, 0x3042, 0x1F600, 0xD800, 0x110000]],
             ["UTF-16LE", [0x41, 0x3042, 0x10000, 0xD800, 0x110000, 0xFFFFFFFF]], ["UTF-16BE", [0x41, 0x3042, 0x10000]],
             ["UTF-32BE", [0x41, 0x3042, 0xD800, 0x110000, 0x80000000, 0xFFFFFFFF]], ["UTF-32LE", [0x3042]],
             ["UTF-16", [0x41, 0xFF, 0x100]], ["ISO-2022-JP", [0x41, 0x80, 0x100, 0x3042]], ["UTF-7", [0x41, 0x100]],
             ["US-ASCII", [0x41, 0x80, 0x100]], ["BINARY", [0x80, 0x100]], ["ISO-8859-1", [0xE9, 0x100]], ["Windows-1252", [0x80, 0x100]], ["KOI8-R", [0xC1, 0x100]]].each do |enc, codes|
              codes.each { |c| r << [enc, c, x.() { c.chr(enc) }] }
            end
            r << x.() { 0x3042.chr(Encoding::EUC_JP) } << x.() { 65.chr(Encoding::EUC_JP) } << x.() { 65.chr("NOPE") } << x.() { 65.chr("UTF-8\0") } << x.() { 65.chr(1) }
            r << x.() { 65.chr } << x.() { 0x80.chr } << x.() { 0xFF.chr } << x.() { 0x100.chr } << x.() { -1.chr } << x.() { (2**64).chr } << x.() { (2**32).chr } << x.() { (2**32).chr("UTF-8") }
            r << x.() { Encoding.default_internal = "EUC-JP"; v = 0xA4A2.chr; Encoding.default_internal = nil; v } << x.() { Encoding.default_internal = "EUC-JP"; v = (0x3042.chr rescue [$!.class, $!.message]); Encoding.default_internal = nil; v }
            r << x.() { Encoding.default_internal = "UTF-8"; v = 0x3042.chr; Encoding.default_internal = nil; v } << x.() { Encoding.default_internal = "UTF-8"; v = 0x80.chr; Encoding.default_internal = nil; v }
            r
            "##,
        );
    }

    /// Regression test for `integer_tof`: when the to_f result aliases the
    /// receiver slot (very common — e.g. `496.to_f` or chained
    /// `v.x.to_f` where the bytecodegen reuses the slot), the inline
    /// allocator used to discard the receiver's binding before reading it
    /// and produced NaN.
    ///
    /// Discovered while running the `khasinski/doom` Ruby port under
    /// monoruby — the renderer's `draw_seg_range` does many
    /// `seg_v1.x.to_f` / `seg_v1.y.to_f` calls and the chained form
    /// returned NaN, corrupting all downstream wall-texture mapping.
    #[test]
    fn integer_tof_jit_inline_aliased_dst() {
        run_test(
            r##"
        class V
          attr_reader :x
          def initialize(x); @x = x; end
        end
        v = V.new(496)
        # Chained: `v.x.to_f`. bytecodegen tends to reuse the slot
        # receiving `v.x`'s return as the dst of `to_f`, so dst aliases recv.
        def chained(v); v.x.to_f; end
        # Literal Integer: same shape -- the LOAD_CONST result and the to_f
        # destination land in the same slot.
        def literal; 496.to_f; end
        # Warm the JIT, then check.
        3000.times { chained(v); literal }
        [chained(v), literal]
        "##,
        );
    }

    #[test]
    fn inspect_is_alias_of_to_s() {
        // ruby/spec core/integer/inspect_spec.rb: inspect is an alias of to_s
        // (same method entry / FuncId).
        run_test("Integer.instance_method(:inspect) == Integer.instance_method(:to_s)");
    }

    #[test]
    fn times() {
        run_tests(&[
            r##"
        a = 0
        5.times do |z|
          b = 0
          7.times do |y|
            10.times do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        a
        "##,
            r##"
        a = 0
        x = 0.step(10, 2) do |z|
          b = 0
          3.step(12, 3) do |y|
            5.step(25, 5) do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        [a, x]
        "##,
            // `Numeric#step` without a block returns an
            // ArithmeticSequence when step is numeric (mirroring
            // CRuby and `Range#step`). Non-numeric step keeps the
            // plain-Enumerator contract — ArgumentError is raised
            // lazily on iteration / `.size`. Direction mismatch
            // returns size 0 (CRuby compatibility).
            "1.step(10).class.name",
            "1.step(10, 2).class.name",
            "1.step(10).is_a?(Enumerator::ArithmeticSequence)",
            "1.0.step(10.0, 0.5).class.name",
            "a = 1.step(10, 2); [a.begin, a.end, a.step]",
            "1.step(10, 2).to_a",
            "1.step(0, 1).size",
            "1.step(0, 1).to_a",
            r##"1.step(10, "foo").class.name"##,
            r##"
        a = 0
        x = 0.upto(10) do |z|
          b = 0
          13.step(12) do |y|
            15.step(25) do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        [a, x]
        "##,
            r##"
        res = 0
        10.upto(8) do |z|
          res += z
        end
        res
        "##,
            r##"
        a = 0
        x = 10.downto(0) do |z|
          b = 0
          13.step(12) do |y|
            15.step(25) do |x|
              a += x
              b += x + y
            end
            a += y
          end
          a += z
          a -= b
        end
        [a, x]
        "##,
            r##"
        res = 0
        8.downto(10) do |z|
          res += z
        end
        res
        "##,
        ]);
    }

    #[test]
    fn succ() {
        run_test("253.succ.succ.succ");
        run_test_with_prelude("$a.succ.succ.succ", "$a = 100");
    }

    #[test]
    fn to_f() {
        run_tests(&[
            "253.to_f",
            "-25253.to_f",
            "0.to_f",
            "253.to_i",
            "-25253.to_i",
            "8364942539529902342420345356709767546464574458647864843346254643534645647575786.to_i",
            "253.nonzero?",
            "0.nonzero?",
            "253.zero?",
            "0.zero?",
            "999999999999999999999999999999999[-100]",
            "999999999999999999999999999999999[0]",
            "999999999999999999999999999999999[47]",
            "999999999999999999999999999999999[48]",
            "999999999999999999999999999999999[82]",
            "999999999999999999999999999999999[85]",
            "999999999999999999999999999999999[86]",
            "999999999999999999999999999999999[999999999999999999999999999999999]",
            "27[-2]",
            "27[0]",
            "27[2]",
            "27[200]",
            "27[2000000000000000000000000000000000000000000]",
            // Integer#[Range]
            "0b11110000[4..6]",
            "0b11110000[4...7]",
            "0b11110000[-4..6]",
            "0b11110000[-4..-6]",
            "0b11110000[4..-6]",
            "0b11110000[6..4]",
            "0b11110000[7...4]",
            "0b11110000[6..-4]",
            "0b11110000[-6..-4]",
            "0b11110000[-6..4]",
            "0xFF[0..3]",
            "0xFF[4..7]",
            "255[0..7]",
            "0b11110000[0..3]",
            "123[0..0]",
            "123[0...0]",
            "999999999999999999999999999999999[0..31]",
            "999999999999999999999999999999999[-10..31]",
            "999999999999999999999999999999999[-10..-31]",
            "999999999999999999999999999999999[0..-31]",
            "999999999999999999999999999999999[32..63]",
            "999999999999999999999999999999999[63..32]",
            "999999999999999999999999999999999[63..-32]",
            "999999999999999999999999999999999[-63..-32]",
            "999999999999999999999999999999999[-63..32]",
            "999999999999999999999999999999999[64..95]",
            // Negative self (Fixnum)
            "-1[0..7]",
            "-1[0..63]",
            "-1[0...64]",
            "-1[4..7]",
            "-1[-4..7]",
            "-1[-4..-6]",
            "-1[4..-6]",
            "-256[0..7]",
            "-256[8..15]",
            "-256[-4..11]",
            "-127[0..7]",
            "-127[4..11]",
            "-127[0..0]",
            "-127[0...0]",
            "-2[0..63]",
            "-2[63..32]",
            // Negative self (BigInt)
            "-999999999999999999999999999999999[0..31]",
            "-999999999999999999999999999999999[32..63]",
            "-999999999999999999999999999999999[64..95]",
            "-999999999999999999999999999999999[-10..31]",
            "-999999999999999999999999999999999[-10..-31]",
            "-999999999999999999999999999999999[63..32]",
            "-999999999999999999999999999999999[-63..32]",
            "100.even?",
            "-100.even?",
            "10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.even?",
            "-10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.even?",
            "100.odd?",
            "-100.odd?",
            "10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.odd?",
            "-10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.odd?",
        ]);
    }

    #[test]
    fn to_f_2() {
        run_tests(&[
            "100.send(:==, 100)",
            "100.send(:!=, 100)",
            "100.send(:>=, 100)",
            "100.send(:<=, 100)",
            "100.==(100)",
            "100.==(50)",
            "100.==(100.0)",
            r#"100.==("100")"#,
            "100.!=(100)",
            "100.!=(50)",
            "100.!=(100.0)",
            r#"100.!=("100")"#,
        ]);
    }

    #[test]
    fn digits() {
        run_tests(&[
            "100.digits",
            "100.digits(10)",
            "100.digits(16)",
            "100.digits(16.5)",
            "class C; def to_int; 10; end; end; 100.digits(C.new)",
        ]);
        run_test_error("(-100).digits(16)");
        run_test_error("-100.digits(16)");
        run_test_error("100.digits(-16)");
        run_test_error("100.digits(0)");
        run_test_error("100.digits(1)");
    }

    #[test]
    fn integer_abs() {
        run_tests(&[
            "42.abs",
            "(-42).abs",
            "0.abs",
            "42.magnitude",
            "(-42).magnitude",
            "42.negative?",
            "(-42).negative?",
            "0.negative?",
            "42.positive?",
            "(-42).positive?",
            "0.positive?",
            "42.integer?",
            "0.integer?",
            "42.ord",
            "0.ord",
            "42.ceil",
            "42.ceil(0)",
            "42.ceil(-1)",
            "45.ceil(-1)",
            "(-42).ceil(-1)",
            "123.ceil(-2)",
            "42.round",
            "42.round(0)",
            "42.round(-1)",
            "45.round(-1)",
            "(-42).round(-1)",
            "15.round(-1)",
            "25.round(-1)",
            "35.round(-1)",
            "42.truncate",
            "42.truncate(0)",
            "42.truncate(-1)",
            "(-42).truncate(-1)",
            "123.truncate(-2)",
            "42.next",
            "(-1).next",
            "42.pred",
            "0.pred",
            "5.remainder(3)",
            "(-5).remainder(3)",
            "5.remainder(-3)",
            "(-5).remainder(-3)",
            "1.fdiv(2)",
            "(-1).fdiv(2)",
            "1.fdiv(2.0)",
            "12.gcd(8)",
            "12.gcd(-8)",
            "(-12).gcd(8)",
            "0.gcd(5)",
            "5.gcd(0)",
            "12.lcm(8)",
            "12.lcm(-8)",
            "0.lcm(5)",
            "12.gcdlcm(8)",
            "2.pow(10)",
            "2.pow(10, 1000)",
            "2.pow(0)",
            "0b1010.allbits?(0b1010)",
            "0b1010.allbits?(0b1000)",
            "0b1010.allbits?(0b1011)",
            "0b1010.anybits?(0b0001)",
            "0b1010.anybits?(0b1001)",
            "0b1010.nobits?(0b0101)",
            "0b1010.nobits?(0b0001)",
            "0.bit_length",
            "1.bit_length",
            "255.bit_length",
            "256.bit_length",
            "(-1).bit_length",
            "(-256).bit_length",
            "(-257).bit_length",
            "(2**100).bit_length",
            "(-(2**100)).bit_length",
            "1.coerce(2)",
            "1.coerce(2.5)",
            "42.numerator",
            "42.denominator",
            "0.numerator",
            "0.denominator",
            "Integer.sqrt(0)",
        ]);
    }

    #[test]
    fn integer_abs_2() {
        run_tests(&[
            "Integer.sqrt(1)",
            "Integer.sqrt(4)",
            "Integer.sqrt(9)",
            "Integer.sqrt(10)",
            "Integer.sqrt(100)",
            "Integer.try_convert(1)",
            "Integer.try_convert(nil)",
            r#"Integer.try_convert("1")"#,
            "42.positive?",
            "(-42).positive?",
            "0.positive?",
            "42.negative?",
            "(-42).negative?",
            "0.negative?",
        ]);
    }

    #[test]
    fn bop_redefinition() {
        // Redefining Integer#+ must not crash, and once the redefinition
        // is removed `1 + 2` has no `+` to fall back on — Numeric defines
        // no arithmetic operators (issue #716) — so it raises
        // NoMethodError, matching CRuby (`[3, -1, :nme]`). `run_test_once`
        // (single run) because the script permanently removes Integer#+.
        run_test_once(
            r##"
            res = []
            res << (1 + 2)
            class Integer
              def +(other)
                self - other
              end
            end
            res << (1 + 2)
            class Integer
              remove_method :+
            end
            begin
              res << (1 + 2)
            rescue NoMethodError
              res << :nme
            end
            res
            "##,
        );
    }

    #[test]
    fn integer_to_r() {
        run_tests(&["3.respond_to?(:to_r)", "3.respond_to?(:rationalize)"]);
    }

    #[test]
    fn bitwise_type_error() {
        // Non-integer arguments raise TypeError
        run_test_error("5 | 'a'");
        run_test_error("5 & 'a'");
        run_test_error("5 ^ 'a'");
        run_test_error("5 | 1.5");
        run_test_error("5 & nil");
    }

    #[test]
    fn to_s_with_base() {
        run_tests(&[
            "255.to_s(16)",
            "(-255).to_s(16)",
            "10.to_s(2)",
            "0.to_s(16)",
            "123.to_s",
            "255.to_s(36)",
            "65.chr",
            "97.chr",
            "42[0, 3]",
            "0b11010[1, 3]",
            "255[4, 4]",
            "(2**64).eql?(2**64)",
            "1.eql?(1)",
            "1.eql?(1.0)",
            "(2**64).eql?(2**64 + 1)",
        ]);
    }

    #[test]
    fn pow_bignum_exponent() {
        run_tests(&["1 ** (2**100)", "(-1) ** (2**100)", "(-1) ** (2**100 + 1)"]);
        run_test_error("2 ** (2**100)");
    }

    #[test]
    fn shift_to_int() {
        run_test_with_prelude(
            "[8 << Foo.new, 8 >> Foo.new]",
            r#"
            class Foo; def to_int; 2; end; end
        "#,
        );
    }

    #[test]
    fn bitwise_float_typeerror() {
        run_test_error("1 & 3.0");
        run_test_error("1 | 3.0");
        run_test_error("1 ^ 3.0");
    }

    #[test]
    fn fdiv_fixnum() {
        run_tests(&["100.fdiv(3)", "10.fdiv(2)"]);
    }

    #[test]
    fn divmod_nan() {
        run_test_error("1.divmod(Float::NAN)");
    }

    #[test]
    fn div_coerce() {
        run_tests(&["10 / 3.0", "10 / 2.5"]);
    }

    #[test]
    fn modulo_float_zero() {
        run_test_error("10 % 0.0");
    }

    #[test]
    fn eq_reverse_dispatch() {
        run_test_with_prelude(
            "[42 == Foo.new, 42 === Foo.new, (2**64) == Foo.new, 42 == 99]",
            r#"
            class Foo; def ==(other); other == 42; end; end
            "#,
        );
    }

    #[test]
    fn integer_dup() {
        run_tests(&["42.dup", "42.dup.equal?(42)", "a = 2**100; a.dup.equal?(a)"]);
    }

    #[test]
    fn integer_round_errors() {
        run_test_error("42.round(Float::INFINITY)");
        run_test_error("42.round(Float::NAN)");
        run_test_error("42.round('string')");
    }

    #[test]
    fn integer_floor_errors() {
        run_test_error("42.floor(Float::INFINITY)");
        run_test_error("42.floor(Float::NAN)");
        run_test_error("42.floor('string')");
    }

    #[test]
    fn integer_ceil_errors() {
        run_test_error("42.ceil(Float::INFINITY)");
        run_test_error("42.ceil(Float::NAN)");
        run_test_error("42.ceil('string')");
    }

    #[test]
    fn integer_truncate_errors() {
        run_test_error("42.truncate(Float::INFINITY)");
        run_test_error("42.truncate(Float::NAN)");
        run_test_error("42.truncate('string')");
    }

    #[test]
    fn integer_round_float_ndigits() {
        run_tests(&["42.round(1.5)", "42.round(-1.5)"]);
    }

    #[test]
    fn integer_coerce_extended() {
        run_test_error(r#"1.coerce("")"#);
        run_test_with_prelude(
            "1.coerce(Foo.new)",
            r#"
            class Foo; def to_f; 99.5; end; end
        "#,
        );
    }

    #[test]
    fn integer_chr_utf8() {
        run_tests(&[
            r#"256.chr("UTF-8")"#,
            r#"900.chr("UTF-8").bytes"#,
            r#"128.chr("UTF-8").bytes"#,
            r#"0x0100.chr(Encoding::UTF_8).bytes.to_a"#,
            r#"0x3000.chr(Encoding::UTF_8).bytes.to_a"#,
            r#"0x0080.chr(Encoding::UTF_8).bytes.to_a"#,
            r#"0x00FF.chr(Encoding::UTF_8).bytes.to_a"#,
            r#"0x0100.chr(Encoding::UTF_8).encoding.to_s"#,
        ]);
        run_test_error(r#"(-1).chr"#);
        // Surrogates should raise RangeError
        run_test_error(r#"0xD800.chr("UTF-8")"#);
        run_test_error(r#"0xDFFF.chr("UTF-8")"#);
        run_test_error(r#"2206368128.chr(Encoding::UTF_8)"#);
    }

    #[test]
    fn integer_index_negative() {
        run_tests(&["0b11010[-2, 3]", "0b11010[1, 3]"]);
    }

    /// `Integer#[nth]` with a *variable* `nth` is JIT-inlined by
    /// `integer_index`'s register-shift path (`gen_bit_index_var`):
    /// positive, negative and past-the-fixnum positions, a negative
    /// receiver (sign replication), a Bignum receiver (stays on the
    /// generic path via the receiver guard) and a Bignum index (fixnum
    /// guard deopts to the exact C implementation).
    #[test]
    fn integer_index_variable() {
        run_test(
            r#"
        res = []
        n = 0b1011010
        m = -6
        big = 1 << 70
        40.times do |i|
          idx = i - 3
          res << n[idx] << m[idx] << big[idx]
        end
        res << n[10_000_000_000] << m[10_000_000_000] << n[1 << 70]
        res
        "#,
        );
    }

    /// Predicate branch fusion: `if a.even?` / `unless` / a `while`
    /// condition compile to a single test-and-branch with no boolean
    /// materialized (the optimizable CondBr the new bytecodegen arm
    /// marks, taken by the predicate generators). Pins both branch
    /// polarities, loop conditions, the fallback for a call with no
    /// predicate generator, and the value context staying intact.
    #[test]
    fn integer_pred_branch_fusion() {
        run_test(
            r#"
        acc = 0
        40.times do |i|
          acc += 1 if i.even?
          acc += 2 if i.odd?
          acc += 4 if (i - 20).zero?
          acc += 8 unless i.even?
          j = i % 5
          while j.odd?
            j -= 1
            acc += 16
          end
        end
        acc2 = 0
        40.times { |i| acc2 += 1 if [i].include?(i) }
        flags = 0
        40.times { |i| f = i.even?; flags += 1 if f }
        sn = 0
        maybe = [nil, { a: 1 }]
        40.times { |i| h = maybe[i % 2]; sn += 1 if h&.key?(:a) }
        [acc, acc2, flags, sn]
        "#,
        );
    }

    /// A predicate condition dispatched over several receiver classes
    /// branches at the end of every arm: the Integer arm on the condition
    /// flags its bit test left, a user-defined `even?` on the truthiness of
    /// whatever it returned. Before, the arm that took the fused branch was
    /// the only one that branched, and every other arm's result was never
    /// tested (`Foo.new(false).even?` took the `then` side).
    #[test]
    fn predicate_branch_per_dispatch_arm() {
        run_test(
            r#"
        class PredFoo
          def initialize(v) = @v = v
          def even? = @v
          def zero? = @v
          def nil? = @v
        end
        def pe(x) = (if x.even? then 1 else 2 end)
        def pz(x) = (unless x.zero? then 1 else 2 end)
        def pn(x) = (x.nil? ? 1 : 2)
        vals = [2, 3, PredFoo.new(false), 0, PredFoo.new(true), PredFoo.new(nil), PredFoo.new(0), nil]
        res = []
        200.times do |i|
          v = vals[i % vals.size]
          res << [(pe(v) rescue :e), (pz(v) rescue :e), pn(v)]
        end
        res
        "#,
        );
    }

    /// `if x.nil?` answers in the condition flags (`cmp` against nil's
    /// encoding) when the receiver's nil-ness is not known statically,
    /// alone and inside `&&` / `||` chains and loop conditions.
    #[test]
    fn nil_p_branch_flags() {
        run_test(
            r#"
        vals = [nil, 1, "a", nil, :s, 2.5, [], false]
        acc = []
        40.times do |i|
          v = vals[i % vals.size]
          w = vals[(i + 3) % vals.size]
          acc << (v.nil? ? 1 : 2)
          acc << (unless v.nil? then 3 else 4 end)
          acc << (v.nil? && w.nil? ? 5 : 6)
          acc << (v.nil? || !w.nil? ? 7 : 8)
          n = 0
          n += 1 until (i + n) % 3 == 0 || v.nil?
          acc << n
        end
        acc
        "#,
        );
    }

    /// `Integer#even?` / `#odd?` / `#zero?` are JIT-inlined to a few
    /// branchless instructions on the tagged word; the sums pin the
    /// answers across the JIT threshold, including negative receivers.
    #[test]
    fn integer_pred_inline() {
        run_test(
            r#"
        res = 0
        40.times do |i|
          j = i - 20
          res += 1 if j.even?
          res += 2 if j.odd?
          res += 4 if j.zero?
          res += 8 if (j * 2).even?
        end
        [res, 0.zero?, 1.zero?, (-3).odd?, (-4).even?]
        "#,
        );
    }

    /// `Integer#[nth]` with a literal `nth` is JIT-inlined by `integer_index`
    /// down to `gen_bit_index_imm`'s shift/and/or triple. Covers the emitted
    /// form, the two folds (negative `nth`, and a literal receiver as well),
    /// the `nth >= 63` clamp, and every shape that has to stay on the generic
    /// `index` builtin — a non-literal `nth`, the `self[nth, len]` form and a
    /// splat call site. A Bignum receiver fails the call site's
    /// `INTEGER_CLASS` guard (which the inline path relies on to prove
    /// Fixnum) and must leave JIT'd code.
    #[test]
    fn integer_index_jit_inline() {
        run_test(
            r##"
        def bits(n) = [n[0], n[1], n[5], n[62], n[63], n[64], n[100], n[-1], n[-70]]
        # Both operands literal: folded away at compile time.
        def folded = [0b1011010[0], 0b1011010[1], 0b1011010[3], (-1)[70], (-8)[2], 5[-1]]
        # `nth` is not a literal -> the generic `Integer#[]`.
        def var(n, i) = n[i]
        # `self[nth, len]` is a different form -> generic too.
        def two(n) = n[1, 3]
        # A splat call site is not `simple`.
        def splat(n, a) = n[*a]
        50.times { bits(0); folded; var(0, 1); two(0); splat(0, [1]) }
        res = []
        [0, 1, -1, 255, -256, 4611686018427387903, -4611686018427387904,
         2 ** 100, -(2 ** 100)].each do |n|
          res << bits(n) << var(n, 3) << two(n) << splat(n, [4])
        end
        res << folded
        res
        "##,
        );
    }

    /// `n[lo..hi]` with a literal fixnum range is a shift and a mask in
    /// JIT code; any other range shape keeps calling `Integer#[]`.
    #[test]
    fn integer_index_range_literal_jit_inline() {
        run_test(
            r##"
        def bits(n) = [n[4..6], n[0..2], n[0...3], n[1..1], n[62..62], n[2..31], n[3...3], n[5..2]]
        # Not inlined: open-ended, negative, too wide, too high.
        def other(n) = [n[3..], n[-2..1], n[0..40], n[63..64], n[1..-1]]
        50.times { bits(0); other(0) }
        res = []
        [0, 1, 0x7f, 0xff, -1, -0x55, 12345, 4611686018427387903,
         -4611686018427387904, 2 ** 100, -(2 ** 100)].each do |n|
          res << bits(n) << other(n)
        end
        res
        "##,
        );
    }

    #[test]
    fn integer_index_endless_range() {
        run_tests(&[
            "0b11010[1..]",
            "255[4..]",
            "255[70..]",
            "255[-2..]",
            "123456789123456789123456789123456789123456789[70..]",
            "123456789123456789123456789123456789123456789[-3..]",
        ]);
        run_test_error("255[Float::NAN..]");
        run_test_error("255[Float::INFINITY..]");
        run_test_error("255[Float::-INFINITY..]");
        run_test_error("255[..4]");
        run_test_error("255[..70]");
        run_test("255[..-2]");
        run_test_error("123456789123456789123456789123456789123456789[..70]");
        run_test("123456789123456789123456789123456789123456789[..-3]");
    }

    #[test]
    fn integer_round_half() {
        run_tests(&[
            "25.round(-1, half: :up)",
            "25.round(-1, half: :down)",
            "25.round(-1, half: :even)",
            "15.round(-1, half: :even)",
        ]);
    }

    #[test]
    fn integer_allbits_typeerror() {
        run_test_error(r#"42.allbits?("foo")"#);
        run_test_error(r#"42.anybits?("foo")"#);
        run_test_error(r#"42.nobits?("foo")"#);
    }

    #[test]
    fn integer() {
        run_tests(&["(-(2**64)).abs", "(2**64).abs", "(-42).abs", "-(2**62)"]);
    }

    #[test]
    fn integer_div() {
        run_tests(&[
            "7.div(3)",
            "(-7).div(3)",
            "7.div(-3)",
            "7.div(3.0)",
            "5.div(Rational(3))",
        ]);
        run_test_error("7.div(0)");
        run_test_error("7.div(0.0)");
    }

    #[test]
    fn integer_ceildiv() {
        run_tests(&["7.ceildiv(3)", "(-7).ceildiv(3)", "7.ceildiv(-3)"]);
        run_test_error("7.ceildiv(0)");
    }

    #[test]
    fn pow_zero_neg() {
        run_test_error("0 ** -1");
        run_test_error("0 ** -2");
    }

    #[test]
    fn pow_negative_base_float_exp() {
        run_tests(&[
            // (-1) ** 0.5 should return Complex in CRuby
            "((-1) ** 0.5).class",
            // `p ~x` / `foo ~x` — `~` is only ever a unary operator, so it
            // must begin an argument in a parenless method call (matches
            // CRuby's `p ~5 == -6`).
            "p ~5",
            "p ~5 + 3",
            "a = 10; p ~a",
            "a = 10; b = 20; p ~a + b",
            r#"
            def foo(x); x; end
            foo ~5
            "#,
            // `x ** -expr` where expr is a method call / identifier must parse
            // as `x ** (-expr)` (right-associative and tighter than outer `-`).
            r#"
            def three; 3; end
            2 ** -three
            "#,
            // Double negation: `2 ** --3`.
            "2 ** --3",
            // `-x ** y` keeps the `-` outside (unary minus binds looser than **).
            "-3 ** 4",
            // Right-associative: `2 ** -3 ** 2` == `2 ** -(3 ** 2)`.
            "2 ** -3 ** 2",
            // Negation of a BigInt expression as RHS.
            r#"
            big = 10 ** 20
            (Rational(1) ** -big).to_s
            "#,
            "(2**64).size",
            "(2**63).size",
        ]);
    }

    #[test]
    fn integer_cmp_coerce() {
        run_test_with_prelude(
            "[1 <=> Foo.new, 100 <=> Foo.new]",
            r#"
            class Foo
              def coerce(other)
                [other.to_f, 42.0]
              end
            end
        "#,
        );
    }

    #[test]
    fn downto_upto_bad_arg() {
        run_test_error(r#"1.upto("foo") {}"#);
        run_test_error(r#"1.downto("foo") {}"#);
    }

    #[test]
    fn fdiv_large_bigint() {
        run_tests(&["(10**200).fdiv(10**199)", "(10**200).fdiv(3 * 10**199)"]);
    }

    #[test]
    fn integer_sqrt_newton() {
        run_tests(&["Integer.sqrt(0)", "Integer.sqrt(1)", "Integer.sqrt(100)"]);
        run_test_error("Integer.sqrt(-1)");
        run_test_error(r#"Integer.sqrt("foo")"#);
    }

    #[test]
    fn round_negative_precision() {
        run_tests(&[
            "249.round(-2)",
            "(-249).round(-2)",
            "150.round(-2)",
            "(-130).floor(-1)",
            "(-131).floor(-1)",
            "Integer.include?(Comparable)",
            "Integer.include?(Enumerable)",
        ]);
    }

    #[test]
    fn rational_pow_zero_base() {
        run_test_error("Rational(0, 1) ** -1");
        run_test_error("Rational(0, 1) ** Rational(-1, 1)");
    }

    #[test]
    fn integer_coerce_reject_types() {
        run_test_error("1.coerce(nil)");
        run_test_error("1.coerce(true)");
        run_test_error("1.coerce(false)");
        run_test_error("1.coerce(:sym)");
    }

    #[test]
    fn integer_2() {
        run_tests(&[
            "res = []; 1.upto(3.5) {|i| res << i}; res",
            "res = []; 5.downto(2.5) {|i| res << i}; res",
            "42.to_s.encoding.to_s",
            "255.to_s(16).encoding.to_s",
        ]);
    }

    #[test]
    fn integer_chr_ascii() {
        run_tests(&[
            "65.chr",
            r#"65.chr("US-ASCII")"#,
            "65.chr.encoding.to_s",
            "200.chr.encoding.to_s",
            r#"0.chr(Encoding::BINARY).encoding.to_s"#,
            r#"255.chr(Encoding::BINARY).bytes.to_a"#,
        ]);
        run_test_error(r#"128.chr("US-ASCII")"#);
        run_test_error(r#"256.chr(Encoding::BINARY)"#);
        run_test_error(r#"256.chr"#);
        run_test_error("(-1).chr(Encoding::US_ASCII)");
    }

    #[test]
    fn integer_chr_encoding_arg() {
        // String encoding argument
        run_tests(&[
            r#"0x0045.chr("utf-8").bytes.to_a"#,
            r#"0x0045.chr("UTF-8").bytes.to_a"#,
            r#"0x0045.chr("Utf-8").bytes.to_a"#,
            r#"0x0045.chr("utf-8").encoding.to_s"#,
            // Shift_JIS mock encoding
            r#"0x0000.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
            r#"0x007F.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
            r#"0x00A1.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
            r#"0x00DF.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
            r#"0x8140.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
            r#"0xFC4B.chr(Encoding::SHIFT_JIS).bytes.to_a"#,
            // Encoding name comparison skipped — monoruby uses "SHIFT-JIS" vs CRuby "Shift_JIS"
        ]);
        // Invalid codepoints
        run_test_error(r#"0x80.chr("US-ASCII")"#);
        run_test_error(r#"0x0100.chr("BINARY")"#);
        run_test_error(r#"0x80.chr("SHIFT_JIS")"#);
        run_test_error(r#"0xE0.chr("SHIFT_JIS")"#);
        // Bignum always out of range
        run_test_error("(2**100).chr");
    }

    #[test]
    fn integer_chr_default_internal() {
        // default_internal = nil: >255 should raise
        run_test("Encoding.default_internal");
        run_test_error("256.chr");
        // default_internal = UTF-8: >255 uses UTF-8
        run_tests(&[
            r#"
            Encoding.default_internal = Encoding::UTF_8
            res = 0x3000.chr.bytes.to_a
            Encoding.default_internal = nil
            res
        "#,
            r#"
            Encoding.default_internal = Encoding::UTF_8
            res = 0x3000.chr.encoding.to_s
            Encoding.default_internal = nil
            res
        "#,
            // 0-127 always US-ASCII regardless of default_internal
            r#"
            Encoding.default_internal = Encoding::UTF_8
            res = 65.chr.encoding.to_s
            Encoding.default_internal = nil
            res
        "#,
        ]);
    }

    #[test]
    fn pow_modular_sign() {
        run_tests(&[
            "(-2).pow(3, 12)",
            "2.pow(3, 12)",
            "2.pow(3, -12)",
            "(-2).pow(3, -12)",
            "(-7).pow(3, 19)",
            "Integer.try_convert(1)",
            "Integer.try_convert(1.0)",
            "Integer.try_convert(nil)",
            // ndigits >= 0 returns self
            "15.floor",
            "15.ceil",
            "15.truncate",
            "15.round",
            "15.floor(2)",
            "15.ceil(2)",
            // negative ndigits
            "15.floor(-1)",
            "(-15).floor(-1)",
            "15.ceil(-1)",
            "(-15).ceil(-1)",
            "15.truncate(-1)",
            "(-15).truncate(-1)",
            "15.round(-1)",
            "(-15).round(-1)",
            // round with half: keyword
            "25.round(-1, half: :up)",
            "25.round(-1, half: :down)",
            "25.round(-1, half: :even)",
            "35.round(-1, half: :even)",
            "(-25).round(-1, half: :up)",
            "(-25).round(-1, half: :down)",
            "(-25).round(-1, half: :even)",
            // larger ndigits
            "1234567.floor(-3)",
            "1234567.ceil(-3)",
            "1234567.truncate(-3)",
            "1234567.round(-3)",
            // bignum
            "(10**20 + 555).round(-1)",
            "(10**20 + 555).floor(-1)",
        ]);
    }

    #[test]
    fn try_convert_error_message() {
        run_test_error(r#"class C; def to_int; "str"; end; end; Integer.try_convert(C.new)"#);
    }

    #[test]
    fn upto_downto_pure_ruby_semantics() {
        // The pure-Ruby implementation must keep every edge CRuby has:
        // Float limits, empty spans, self return, comparison failures
        // (message included), enumerator size behaviour, the
        // Fixnum->Bignum crossing, and allocation-free block calls.
        run_test_once(
            r#"
            r = []
            r << 1.upto(3).to_a
            r << 5.downto(3).to_a
            r << 1.upto(2.5).to_a
            r << 5.downto(2.5).to_a
            r << 3.upto(1).to_a
            r << 1.downto(3).to_a
            r << (1.upto(3) { }).equal?(1)
            r << (5.downto(3) { }).equal?(5)
            r << (begin; 1.upto("x") { }; rescue ArgumentError => e; e.message; end)
            r << (begin; 1.downto("x") { }; rescue ArgumentError => e; e.message; end)
            r << 1.upto(5).size
            r << 5.downto(1).size
            r << 1.upto(3).inspect.include?("upto")
            big = 2**62
            r << (big - 1).upto(big + 1).to_a.size
            r << (big + 1).downto(big - 1).to_a.size
            r << 1.upto(3).each_slice(2).to_a
            r
            "#,
        );
        // A short span with a block allocates nothing (the old wrapper
        // materialized one Proc per call through its `&block`).
        run_test_no_result_check(
            r#"
            3.upto(9) { }   # warm caches
            before = GC.stat[:total_allocated_objects]
            1000.times { 3.upto(9) { } }
            allocs = GC.stat[:total_allocated_objects] - before
            raise "upto allocates: #{allocs}" if allocs > 50
            :ok
            "#,
        );
    }

    #[test]
    fn upto_with_float() {
        run_tests(&[
            "res = []; 9.upto(13) {|i| res << i}; res",
            "res = []; (-5).upto(-1.3) {|i| res << i}; res",
            "res = []; 1.upto(3.9) {|i| res << i}; res",
            "res = []; 1.upto(3.0) {|i| res << i}; res",
            "(-5).upto(-1.3).to_a",
        ]);
    }

    #[test]
    fn upto_downto_non_numeric_size() {
        run_test_error(r#"1.upto("a").size"#);
        run_test_error(r#"1.downto("a").size"#);
    }

    #[test]
    fn round_range_error() {
        run_test_error("42.round(1 << 31)");
        run_test_error("42.round(-(1 << 31) - 1)");
    }

    #[test]
    fn integer_3() {
        run_tests(&[
            "8 >> 1",
            "-8 >> 1",
            "256 >> 4",
            "1 >> 100",
            // BigInt
            "(10**20) >> 10",
            "(10**20) >> 0",
            // negative constant rhs (>> -k == << k)
            "a = 1; a >> -3",
            "a = 5; a >> -10",
            "a = -1; a >> -3",
            // large negative rhs (overflow → deopt to BigInt)
            "a = 0; a >> -100",
            "a = 1; a >> -100",
            // large positive rhs
            "a = 100; a >> 64",
            "a = 100; a >> 100",
            "a = -1; a >> 64",
            "a = -1; a >> 100",
            // zero lhs
            "a = 0; a >> 10",
            "a = 0; a >> -10",
            "1 << 10",
            "-1 << 10",
            // BigInt shift
            "(10**20) << 10",
            // negative constant rhs (<< -k == >> k)
            "a = 256; a << -4",
            "a = -256; a << -4",
            "a = 1; a << -100",
            "a = -1; a << -100",
            // large positive rhs (overflow → deopt to BigInt)
            "a = 0; a << 100",
            "a = 1; a << 100",
            // large negative rhs
            "a = 100; a << -64",
            "a = 100; a << -100",
            "a = -1; a << -64",
            "a = -1; a << -100",
            // zero lhs
            "a = 0; a << 10",
            "a = 0; a << -10",
        ]);
    }

    #[test]
    fn integer_shift_constant_folding() {
        // Both operands are literals: should be constant-folded at JIT time.
        // Wrap in a method (via prelude) so the call is JIT'd; defining the
        // method inside `run_test` would deopt the JIT every iteration.
        let prelude = "
            def shr_a; 8 >> 1; end
            def shr_b; 8 >> 0; end
            def shr_c; -8 >> 2; end
            def shr_d; 1 >> 64; end
            def shr_e; -1 >> 64; end
            def shr_f; 1 >> 100; end
            def shr_g; -1 >> 100; end
            def shr_h; 1 >> -3; end
            def shr_i; 0 >> -100; end
            def shl_a; 1 << 10; end
            def shl_b; -1 << 10; end
            def shl_c; 0 << 100; end
            def shl_d; 256 << -4; end
            def shl_e; -256 << -4; end
            def shl_f; 1 << -100; end
            def shl_g; -1 << -100; end
            def shl_h; 1 << 62; end
            def shl_i; 1 << 100; end
            # Regression (#687): the fold guard used `checked_shl`, which only
            # catches a shift amount >= 64, so a value overflow wrapped into a
            # bogus fixnum instead of promoting to Bignum.
            def shl_ov_a; 3 << 62; end
            def shl_ov_b; 4 << 62; end
            def shl_ov_c; 5 << 62; end
            def shl_ov_d; 7 << 62; end
            def shl_ov_e; -5 << 62; end
            def shl_ov_f; -256 << 62; end
            def shl_ov_g; 16 << 60; end
            def shl_ov_h; 8 << 61; end
            def shl_ov_i; 123456789 << 40; end
        ";
        run_test_with_prelude(
            "[shr_a, shr_b, shr_c, shr_d, shr_e, shr_f, shr_g, shr_h, shr_i,
              shl_a, shl_b, shl_c, shl_d, shl_e, shl_f, shl_g, shl_h, shl_i,
              shl_ov_a, shl_ov_b, shl_ov_c, shl_ov_d, shl_ov_e, shl_ov_f,
              shl_ov_g, shl_ov_h, shl_ov_i]",
            prelude,
        );
    }

    #[test]
    fn inline_bignum_arithmetic_matrix() {
        // Bignums up to 128 bits are held inline (`rvalue::BignumInner`) and
        // the operators compute on the `i128`; the matrix crosses the
        // boundaries — fixnum / 64-bit / 127-bit / beyond — so each operator
        // is seen on both sides of every representation change. `0 | x`
        // forces the runtime helpers rather than constant folding.
        run_test(
            r#"
            vs = [0, 1, -1, 7, 2**62 - 1, -(2**62), 2**62, -(2**62) - 1,
                  2**63 - 1, 2**63, 2**64 - 1, 2**64, 0xcbf29ce484222325,
                  2**126, 2**127 - 1, -(2**127), 2**127, 2**128 - 1, 2**128,
                  3**90, -(3**90)].map { |v| 0 | v }
            r = []
            vs.each do |a|
              vs.each do |b|
                r << (a + b) << (a - b) << (a * b) << (a & b) << (a | b) << (a ^ b)
                r << (a <=> b) << (a == b) << (a < b)
                unless b == 0
                  r << (a / b) << (a % b) << a.divmod(b)
                end
              end
              r << -a << ~a << (a << 3) << (a >> 3) << (a << 70) << (a >> 70)
              r << (a << 128) << (a >> 128) << (a << -5) << (a >> -5)
              r << a.to_s << a.to_s(16) << a.hash.class << (a.hash == (0 | a).hash)
            end
            r
            "#,
        );
    }

    #[test]
    fn inline_bignum_as_hash_key_and_after_to_s() {
        // A Bignum a consumer asked to see as a `BigInt` (`to_s`, `hash`)
        // is converted in place; it must keep comparing and computing like
        // one that was not, and equal values must hash alike as Hash keys.
        run_test(
            r#"
            a = 0 | (2**64 - 1)
            b = 0 | (2**64 - 1)
            s = a.to_s
            h = { a => 1 }
            r = [s, h[b], a == b, a.eql?(b), a.equal?(b), a + 1 == b + 1, (a ^ b)]
            r << (a * a).to_s << ((a * a) == (b * b)) << h.key?(2**64 - 1)
            x = 88172645463325252
            200.times { x ^= (x << 13) & 0xffff_ffff_ffff_ffff; x ^= x >> 7; x ^= (x << 17) & 0xffff_ffff_ffff_ffff }
            r << x << x.to_s(2).size << Marshal.load(Marshal.dump(x)) << [x].pack("Q>").unpack1("Q>")
            r
            "#,
        );
    }

    #[test]
    fn integer_shl_overflow_promotes_to_bignum() {
        // Regression (#687): `safe_int_shl` used `checked_shl` + a sign-preserve
        // guard, which let a value overflow (shift amount < 64) wrap into i64
        // instead of promoting to Bignum. The amounts are non-literal here so
        // the runtime helper is exercised rather than constant folding.
        run_test(
            "
            r = []
            [0, 1, 2, 3, 4, 5, 7, 16, 100, 123456789,
             -1, -4, -5, -256, 4611686018427387903, -4611686018427387904].each do |v|
              [40, 60, 61, 62, 63, 64, 100].each do |s|
                r << (v << s)
              end
            end
            r",
        );
    }

    #[test]
    fn integer_bitop_constant_folding() {
        // Both operands are literals: should be constant-folded at JIT time.
        let prelude = "
            def or_a; 0xFF | 0x0F; end
            def and_a; 0xFF & 0x0F; end
            def xor_a; 0xFF ^ 0x0F; end
            def or_b; -1 | 0x0F; end
            def and_b; -1 & 0x0F; end
            def xor_b; -1 ^ 0x0F; end
            def or_c; 42 | 0; end
            def and_c; 42 & 0; end
            def xor_c; 42 ^ 0; end
            def and_d; 42 & -1; end
            def xor_d; 42 ^ -1; end
            def or_big; 0x12345678 | 0xDEAD_BEEF_CAFE; end
            def and_big; 0x12345678 & 0xDEAD_BEEF_CAFE; end
            def xor_big; 0x12345678 ^ 0xDEAD_BEEF_CAFE; end
        ";
        run_test_with_prelude(
            "[or_a, and_a, xor_a, or_b, and_b, xor_b, or_c, and_c, xor_c, and_d, xor_d,
              or_big, and_big, xor_big]",
            prelude,
        );
    }

    #[test]
    fn integer_4() {
        run_tests(&[
            // immediate rhs (small, tagged form fits in i32)
            "a = 0xFF; a | 0x0F",
            "a = 0xFF; a & 0x0F",
            "a = 0xFF; a ^ 0x0F",
            // immediate lhs (commutative)
            "a = 0x0F; 0xFF | a",
            "a = 0x0F; 0xFF & a",
            "a = 0x0F; 0xFF ^ a",
            // both register
            "a = 0xFF; b = 0x0F; a | b",
            "a = 0xFF; b = 0x0F; a & b",
            "a = 0xFF; b = 0x0F; a ^ b",
            // large fixnum literal (tagged form does NOT fit in i32 → register-loaded path)
            "a = 0x12345678; a | 0xDEADBEEF_CAFE",
            "a = 0x12345678; a & 0xDEADBEEF_CAFE",
            "a = 0x12345678; a ^ 0xDEADBEEF_CAFE",
            // commutative form with large literal
            "a = 0x12345678; 0xDEADBEEF_CAFE | a",
            "a = 0x12345678; 0xDEADBEEF_CAFE & a",
            "a = 0x12345678; 0xDEADBEEF_CAFE ^ a",
            // negative values (sign bit interaction with tag)
            "a = -1; a | 0x0F",
            "a = -1; a & 0x0F",
            "a = -1; a ^ 0x0F",
            "a = -1; b = 5; a | b",
            "a = -1; b = 5; a & b",
            "a = -1; b = 5; a ^ b",
            // negative large literal
            "a = -1; a & 0xDEADBEEF_CAFE",
            "a = -1; a ^ 0xDEADBEEF_CAFE",
            // identity / zero
            "a = 42; a | 0",
            "a = 42; a & 0",
            "a = 42; a ^ 0",
            "a = 42; a & -1",
            "a = 42; a ^ -1",
            // self
            "a = 42; a | a",
            "a = 42; a & a",
            "a = 42; a ^ a",
            // BigInt fallback (uses generic method dispatch)
            "a = 10**20; a | 0xFF",
            "a = 10**20; a & 0xFF",
            "a = 10**20; a ^ 0xFF",
            // small fixnum^fixnum that fits in i63
            "a = 2; a ** 10",
            "a = 3; a ** 5",
            "a = 0; a ** 0",
            // 0**0 == 1
            "a = 1; a ** 100",
            "a = -2; a ** 5",
            "a = -2; a ** 4",
            // Result overflows fixnum → BigInt (handled by pow_ii runtime call)
            "a = 2; a ** 62",
            "a = 2; a ** 100",
            "a = 10; a ** 20",
            // Negative exponent → Rational
            "a = 2; a ** -3",
            "a = -2; a ** -3",
            // 1**n / (-1)**n / 0**n special cases
            "a = 1; a ** -100",
            "a = -1; a ** 5",
            "a = -1; a ** -5",
            // Float rhs (non-Integer rhs falls back to method dispatch)
            "a = 2; a ** 3.0",
            "a = 2; a ** -2.0",
        ]);
    }

    #[test]
    fn integer_pow_constant_folding() {
        // Both operands are fixnum literals: should fold at JIT time
        // when result fits in fixnum.
        let prelude = "
            def pow_a; 2 ** 10; end
            def pow_b; 3 ** 5; end
            def pow_c; 10 ** 5; end
            def pow_d; 1 ** 100; end
            def pow_e; (-2) ** 4; end
            def pow_f; (-2) ** 5; end
            def pow_g; 0 ** 0; end
            def pow_h; 0 ** 5; end
            # Overflow / non-fixnum result: folder bails out, runtime path taken.
            def pow_overflow; 2 ** 62; end
            def pow_overflow2; 2 ** 100; end
            # Negative exponent: folder bails (rhs as u32 fails)
            def pow_neg; 2 ** -3; end
        ";
        run_test_with_prelude(
            "[pow_a, pow_b, pow_c, pow_d, pow_e, pow_f, pow_g, pow_h,
              pow_overflow, pow_overflow2, pow_neg]",
            prelude,
        );
    }

    #[test]
    fn integer_rem_jit_edge_cases() {
        run_tests(&[
            "a = 17; a % 5",
            "a = 17; a % -5",
            "a = -17; a % 5",
            "a = -17; a % -5",
            "a = 1000; a % 7",
            "a = 0; a % 5",
            // Float rhs (non-Integer rhs falls back to method dispatch)
            "a = 17; a % 5.0",
            // BigInt rhs (non-Integer slot type → method dispatch)
            "a = 17; a % (10**20)",
        ]);
        // Division by zero raises ZeroDivisionError
        run_test_error("a = 17; a % 0");
    }

    #[test]
    fn integer_rem_pow2_optimization() {
        run_tests(&[
            // Power-of-two RI: rhs is a positive power of 2 literal,
            // mask fits in i32.
            "a = 100; a % 1",
            "a = 100; a % 2",
            "a = 100; a % 4",
            "a = 100; a % 8",
            "a = 100; a % 16",
            "a = 100; a % 1024",
            // negative lhs (two's-complement bitwise AND matches Ruby's floor-mod)
            "a = -1; a % 8",
            "a = -7; a % 8",
            "a = -8; a % 8",
            "a = -100; a % 16",
            "a = -100; a % 1024",
            // zero lhs
            "a = 0; a % 8",
            // lhs is multiple of rhs
            "a = 1024; a % 8",
            "a = -1024; a % 8",
            // rhs near i32 boundary for the mask (mask = rhs*2 - 1)
            "a = 12345678; a % (1 << 30)",
            // mask = 2^31 - 1, fits in i32
            "a = -12345678; a % (1 << 30)",
            // rhs needs register-loaded mask (mask exceeds i32)
            "a = 12345678; a % (1 << 31)",
            "a = 12345678; a % (1 << 40)",
            "a = -12345678; a % (1 << 31)",
            "a = -12345678; a % (1 << 40)",
            // Non-power-of-two divisor: falls through to generic path
            "a = 100; a % 6",
            "a = 100; a % 10",
            // Negative power-of-two: optimization not applied (rhs > 0 check)
            "a = 100; a % -8",
        ]);
    }

    #[test]
    fn integer_rem_constant_folding() {
        let prelude = "
            def rem_a; 17 % 5; end
            def rem_b; -17 % 5; end
            def rem_c; 17 % -5; end
            def rem_d; -17 % -5; end
            def rem_e; 100 % 8; end
            def rem_f; 0 % 5; end
        ";
        run_test_with_prelude("[rem_a, rem_b, rem_c, rem_d, rem_e, rem_f]", prelude);
    }

    #[test]
    fn float_pow_rem_jit() {
        run_tests(&[
            // Float#** and Float#% go through CFunc_FF_F path (already inline).
            "a = 2.5; a ** 3",
            "a = 2.5; a ** 3.0",
            "a = 2.0; a ** -2",
            "a = 17.5; a % 5.0",
            "a = -17.5; a % 5.0",
            "a = 17.5; a % -5.0",
            // Integer % Float: rhs_class = FLOAT_CLASS path.
            // The inline JIT converts lhs to f64 and calls rem_ff.
            "a = 17; b = 5.0; a % b",
            "a = -17; b = 5.0; a % b",
            "a = 17; b = -5.0; a % b",
            "a = -17; b = -5.0; a % b",
            "a = 0; b = 5.0; a % b",
            "a = 17; b = 2.5; a % b",
            "a = 17; b = 1.5; a % b",
            // rhs is a float literal (still through Float-rhs path because the
            // class cache records rhs_class = FLOAT_CLASS)
            "a = 17; a % 5.0",
            "a = -17; a % 5.0",
        ]);
    }

    #[test]
    fn integer_rem_float_constant_folding() {
        // Both operands literal: should fold at JIT time.
        let prelude = "
            def fa; 17 % 5.0; end
            def fb; -17 % 5.0; end
            def fc; 17 % -5.0; end
            def fd; -17 % -5.0; end
            def fe; 0 % 5.0; end
            def ff; 17 % 2.5; end
            def fg; 17 % 1.5; end
        ";
        run_test_with_prelude("[fa, fb, fc, fd, fe, ff, fg]", prelude);
    }

    #[test]
    fn integer_pow_float_rhs() {
        // Integer ** Float: rhs_class = FLOAT_CLASS path.
        // The result is a regular Float for non-negative base or
        // integer-valued float exponent. (Negative base with non-integer
        // exponent produces Complex via pow_ff, but the existing helper
        // has a known precision drift in its trig-based formula, so we
        // don't test that case here.)
        run_tests(&[
            "a = 2; b = 3.0; a ** b",
            "a = 2; b = 0.5; a ** b",
            "a = 2; b = -3.0; a ** b",
            "a = 0; b = 3.0; a ** b",
            "a = 1; b = 100.0; a ** b",
            // Negative base with integer-valued float: regular Float result
            "a = -2; b = 3.0; a ** b",
            "a = -2; b = 4.0; a ** b",
        ]);
    }

    #[test]
    fn integer_pow_float_constant_folding() {
        // Both operands literal Float-rhs case: folds when result is plain Float.
        let prelude = "
            def fa; 2 ** 3.0; end
            def fb; 2 ** 0.5; end
            def fc; 2 ** -3.0; end
            def fd; 0 ** 3.0; end
            def fe; 1 ** 100.0; end
            def ff; -(2 ** 3.0); end
            def fg; (-2) ** 4.0; end
        ";
        run_test_with_prelude("[fa, fb, fc, fd, fe, ff, fg]", prelude);
    }

    #[test]
    fn integer_5() {
        run_tests(&[
            "255.to_s(16)",
            "255.to_s(2)",
            "255.to_s(8)",
            "-255.to_s(16)",
            // BigInt
            "(10**20).to_s",
            "(10**20).to_s(16)",
            "(10**20).to_s(2)",
            "0.bit_length",
            "1.bit_length",
            "255.bit_length",
            "-1.bit_length",
            "-128.bit_length",
            // BigInt
            "(10**20).bit_length",
            "(-(10**20)).bit_length",
            "2.pow(10, 1000)",
            "2.pow(100, 97)",
            // BigInt
            "(10**20).pow(2, 97)",
            "1.size",
            "(-1).size",
            "(10**20).size",
            "(10**20).abs",
            "(-(10**20)).abs",
            "(10**20).zero?",
            "(10**20).nonzero?",
            "0.zero?",
            "0.nonzero?",
            "1.eql?(1)",
            "1.eql?(1.0)",
            "1.eql?(2)",
            "(10**20).eql?(10**20)",
            "(10**20).eql?(1)",
        ]);
    }

    #[test]
    fn partial_compile_arg_type_guard() {
        run_test_with_prelude(
            "my_div_loop(100, 16.5)",
            r#"
            def my_div_loop(num, base)
              base = base.to_i
              n = num
              while n > 0
                n /= base
              end
              n
            end
            "#,
        );
    }
}
