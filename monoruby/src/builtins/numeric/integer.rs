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
    globals.define_builtin(INTEGER_CLASS, builtin_sig("chr", CHR_SIG));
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
        builtin("__for_counted_q", for_counted_q, 0)
            .private()
            .inline(inline_gen2!(integer_for_counted_q)),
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
        builtin_sig("%", INT_REM_SIG)
            .aliases(&["modulo"])
            .inline(inline_gen2!(integer_rem)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("**", INT_POW_SIG).inline(inline_gen2!(integer_pow)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("__fdiv_coerce", INT_FDIV_COERCE_SIG).private(),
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
        builtin_sig(">>", SHR_SIG).inline(inline_gen2!(integer_shr)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("<<", SHL_SIG).inline(inline_gen2!(integer_shl)),
    );
    // `===` is a true alias of `==` (ruby/spec core/integer/case_compare_spec.rb).
    // The alias shares the FuncId, so a `===` site fires the Eq generator —
    // identical semantics for Integer.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("==", EQ_SIG).inline_binary(integer_cmp_gen(CmpKind::Eq)),
    );
    // `Integer#===` is a method of its own over the same function, as in
    // CRuby (`rb_define_method(rb_cInteger, "===", rb_int_equal, 1)`): a
    // backtrace frame is labelled with the function's own name.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("===", EQ_SIG).inline_binary(integer_cmp_gen(CmpKind::Eq)),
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
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("<=>", CMP_SIG).inline_binary(numeric_cmp3_gen(FOpClass::Integer)),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("[]", INDEX_SIG).inline(inline_gen2!(integer_index)),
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
    globals.define_builtin(INTEGER_CLASS, builtin_sig("to_s", TO_S_SIG));
    globals.define_builtin_alias(INTEGER_CLASS, "inspect", "to_s");
    globals.define_builtin(INTEGER_CLASS, builtin_sig("eql?", EQL__SIG));
    // `abs` / `magnitude` are Ruby (builtins/integer.rb).
    globals.define_builtin(INTEGER_CLASS, builtin_sig("pow", POW_SIG));
    // `floor` / `ceil` / `truncate` are Ruby (builtins/integer.rb): with
    // no digit count they are the receiver, and a count comes here.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("__floor", INT_FLOOR_SIG)
            .private()
            .serves("floor"),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("__ceil", INT_CEIL_SIG).private().serves("ceil"),
    );
    // `digits` is Ruby (builtins/integer.rb), which checks the receiver
    // and the radix in CRuby's order and comes here for the digits.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("__digits", INT_DIGITS_SIG).private(),
    );
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("__truncate", INT_TRUNCATE_SIG)
            .private()
            .serves("truncate"),
    );
    // Any keyword is taken (`kw_rest`): `int_round` returns the receiver
    // before it looks at them when no digit count is given. Not Ruby like
    // `floor`: a `**kw` would build a Hash per call and keep the body
    // framed, so the argument-less call is inlined here instead.
    globals.define_builtin(
        INTEGER_CLASS,
        builtin_sig("round", INT_ROUND_SIG).inline(inline_gen2!(integer_round)),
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
fn chr(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    use crate::value::rvalue::{CodepointErr, Encoding, RStringInner};
    let self_ = lfp.self_val();
    // `rb_num_to_uint`: a Bignum never names a character, nor does a
    // negative or a value past `u32`.
    let Some(i) = self_.try_fixnum() else {
        return Err(MonorubyErr::rangeerr("bignum out of char range"));
    };
    let code =
        u32::try_from(i).map_err(|_| MonorubyErr::char_out_of_range(&globals.store, self_))?;
    let enc = if let Some(enc_val) = arg0 {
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

/// The operators of Integer the counted loop of a `for` counts with.
const FOR_COUNTED_OPS: [IdentId; 3] = [IdentId::_ADD, IdentId::_GT, IdentId::_GE];

///
/// ### Integer#__for_counted_q
///
/// - __for_counted_q -> bool
///
/// Whether the counted loop `BytecodeGen::gen_counted_for` compiles
/// `for v in a..self` to stands for `(a..self).each` (#2796, #2810):
/// asked of the end of the Range, once, where the loop is entered. With
/// an Integer end it does while `Range#each` is the builtin one, and so
/// are `Integer#+`, `#>` and `#>=`, which the loop counts with and
/// CRuby's `Range#each` does not call. A Float answers the same unless
/// it is a NaN (`Float#__for_counted_q`, builtins/float.rb), and every
/// other object says no (`BasicObject#__for_counted_q`): the Range
/// itself then says what such an end means.
///
#[monoruby_builtin]
pub(super) fn for_counted_q(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let store = &globals.store;
    let b = store.range_each_is_builtin(RANGE_CLASS, Globals::class_version())
        && FOR_COUNTED_OPS
            .iter()
            .all(|op| !store.basic_op_replaced(INTEGER_CLASS, *op));
    Ok(Value::bool(b))
}

/// `__for_counted_q` in compiled code: the answer itself. The
/// resolutions it stands on (`each` of a Range, the operators of
/// Integer) are recorded as the unit's assumptions, so a later
/// definition that changes one fails the unit's class-version guard for
/// good (`doc/jit_invalidation.md`).
pub(super) fn integer_for_counted_q(
    state: &mut AbstractState,
    _: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 0 {
        return false;
    }
    // A replaced operator is asked about where the loop is entered.
    if FOR_COUNTED_OPS
        .iter()
        .any(|op| store.basic_op_replaced(INTEGER_CLASS, *op))
    {
        return false;
    }
    let resolve = |class: ClassId, name: IdentId| {
        let found = store
            .lookup_method(class, name, RefinementSetId::EMPTY, ctx.class_version())
            .and_then(|e| e.func_id());
        ctx.assume_funcall_resolution(CachedClass::from_class(class), name, found);
        found
    };
    for op in FOR_COUNTED_OPS {
        resolve(INTEGER_CLASS, op);
    }
    let each = resolve(RANGE_CLASS, IdentId::EACH);
    state.def_C(
        callsite.dst,
        Immediate::bool(store.is_builtin_range_each(each)),
    );
    true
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
fn eql_(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs: Value,
) -> Result<Value> {
    let lhs = lfp.self_val();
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
fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs: Value,
) -> Result<Value> {
    let lhs = lfp.self_val();
    let b = match super::super::op::num_eq(lhs, rhs) {
        Some(b) => b,
        None => {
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
fn cmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs: Value,
) -> Result<Value> {
    let lhs = lfp.self_val();
    if let (Some(l), Some(r)) = (lhs.try_fixnum(), rhs.try_fixnum()) {
        return Ok(Value::from_ord(l.cmp(&r)));
    }
    let ord = match super::super::op::num_cmp(lhs, rhs) {
        Some(Some(ord)) => ord,
        // A NaN.
        Some(None) => return Ok(Value::nil()),
        None => {
            // `rb_num_coerce_cmp`: `rhs.coerce(lhs)`, asked as
            // `rb_check_funcall` asks (a redefined `respond_to?` is
            // consulted); exceptions propagate.
            return crate::value::coerce::num_coerce_cmp(vm, globals, IdentId::_CMP, lhs, rhs);
        }
    };
    Ok(Value::from_ord(ord))
}

///
/// JIT-inline `Integer#<=>` / `Float#<=>` (*lhs_class* says which) for an
/// Integer or a Float argument: a fixnum pair is one integer compare and
/// two conditional moves, any pair with a Float in it one xmm compare and
/// three (`AsmInst::FloatCmp3`, which answers `nil` for a NaN). Constant
/// pairs fold. The answer is a value, never the condition flags: `<=>`
/// feeding a branch is truthy for every outcome but the NaN one.
///
/// At a call site the argument's class is known only when the abstract
/// state has proven it (a literal, an earlier guard) — a method call
/// records no argument class in the VM. For an argument of unproven class
/// the site is compiled as a two-arm dispatch around this generator
/// (`JitContext::cmp3_dispatch`), which hands it the class it speculates.
///
pub(in crate::builtins) fn numeric_cmp3_gen(lhs_class: FOpClass) -> Box<InlineGenBinary> {
    Box::new(
        move |state, ir, _ctx, store, callid, _recv_class, rhs_class| {
            let callsite = &store[callid];
            if !callsite.is_simple() || callsite.pos_num != 1 {
                return BinaryInlineOutcome::Declined;
            }
            let CallSiteInfo {
                dst, recv, args, ..
            } = *callsite;
            let rhs_class = match rhs_class {
                Some(CachedClass::INTEGER) => FOpClass::Integer,
                Some(CachedClass::FLOAT) => FOpClass::Float,
                _ => return BinaryInlineOutcome::Declined,
            };
            // A constant operand that is neither a fixnum nor a Float (a
            // Bignum literal, whose class is Integer all the same) has no
            // register form to compare.
            if state.is_C_non_f64(recv) || state.is_C_non_f64(args) {
                return BinaryInlineOutcome::Declined;
            }
            if lhs_class == FOpClass::Integer && rhs_class == FOpClass::Integer {
                state.gen_cmp3_integer(ir, dst, recv, args);
            } else {
                let info = FBinOpInfo {
                    lhs: recv,
                    rhs: args,
                    lhs_class,
                    rhs_class,
                };
                if !state.float_cmp_literals_exact(info) {
                    return BinaryInlineOutcome::Declined;
                }
                state.gen_cmp3_float(ir, dst, info);
            }
            BinaryInlineOutcome::Done
        },
    )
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
fn shr(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    super::op::shr_values_raw(vm, globals, lfp.self_val(), arg0, false)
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
            ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.gen_shr_imm(rhs.min(64) as u8));
        } else {
            // n >> -k: equivalent to n << k
            let k = (-rhs) as u64;
            if k < 64 {
                let deopt = ir.new_deopt(state);
                ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
                    {
                        let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                        r#gen.gen_shl_rhs_imm(k as u8, &d)
                    }
                });
            } else {
                // shift too large for inline: only 0 stays 0, else deopt.
                let deopt = ir.new_deopt(state);
                ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
                    let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                    shl_overflow_zero(r#gen, &d)
                });
            }
        }
    } else {
        // Variable shift amount.
        state.load_fixnum(ir, args, GP::Rcx);
        let deopt = ir.new_deopt(state);
        ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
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
fn shl(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    super::op::shl_values_raw(vm, globals, lfp.self_val(), arg0, false)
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
            ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                r#gen.gen_shl_rhs_imm(rhs as u8, &d)
            });
        } else if rhs < 0 {
            // n << -k: equivalent to n >> k
            let k = (-rhs) as u64;
            ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.gen_shr_imm(k.min(64) as u8));
        } else {
            // rhs >= 64: non-zero lhs overflows (deopt); 0 stays 0.
            let deopt = ir.new_deopt(state);
            ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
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
            ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Static("shift overflow"));
                r#gen.gen_shl_lhs_imm(lhs.get(), &d)
            });
        } else {
            ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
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
fn int_rem(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    super::op::rem_values_raw(vm, globals, lfp.self_val(), arg0, false)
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
    arg0: Value,
) -> Result<Value> {
    let res = crate::coerce::num_coerce_bin(
        vm,
        globals,
        IdentId::get_id("fdiv"),
        lfp.self_val(),
        arg0,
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
            if state.rem_pow2_gp(ir, dst, recv, rhs_val) {
                return true;
            }
            state.load_fixnum(ir, recv, GP::Rdi);
            let mask = rhs_val * 2 - 1;
            // lhs % 2^k == lhs & mask, applied to the tagged fixnum.
            ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.emit_int_rem_pow2_mask(mask));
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
    ir.inline_keeping_ivar_base(move |r#gen, _, labels, _| {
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
fn int_pow(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    super::op::pow_values_raw(vm, globals, lfp.self_val(), arg0, false)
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

    let (lhs_fpr, rhs_fpr) = state.load_fpr_fixnum_and_float(ir, recv, args);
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
        ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.gen_bit_field_imm(shift, mask));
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
        ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.gen_bit_index_var());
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
    ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.gen_bit_index_imm(nth));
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
            ir.inline_keeping_ivar_base(move |r#gen, _, _, _| match kind {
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
fn index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if let Some(len_val) = arg1 {
        // self[nth, len] form
        let nth = arg0.coerce_to_int_i64(vm, globals)?;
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
fn pow(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let exp = arg0;
    if let Some(mod_val) = arg1 {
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
fn self_to_bigint(self_val: Value) -> BigInt {
    match self_val.unpack() {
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
fn fixnum_and_pow10(self_val: Value, neg: u32) -> Option<(i128, i128)> {
    let x = self_val.try_fixnum()?;
    (neg <= 18).then(|| (x as i128, 10i128.pow(neg)))
}

///
/// ### Integer#floor
///
/// - floor(ndigits = 0) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Integer/i/floor.html]
#[monoruby_builtin]
fn int_floor(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    ndigits: i64,
) -> Result<Value> {
    if ndigits >= 0 {
        return Ok(lfp.self_val());
    }
    let neg = (-ndigits) as u32;
    if let Some((x, d)) = fixnum_and_pow10(lfp.self_val(), neg) {
        return Ok(Value::from_i128(x.div_euclid(d) * d));
    }
    let d = pow10(neg);
    let val = self_to_bigint(lfp.self_val());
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
fn int_ceil(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    ndigits: i64,
) -> Result<Value> {
    if ndigits >= 0 {
        return Ok(lfp.self_val());
    }
    let neg = (-ndigits) as u32;
    if let Some((x, d)) = fixnum_and_pow10(lfp.self_val(), neg) {
        return Ok(Value::from_i128(-((-x).div_euclid(d)) * d));
    }
    let d = pow10(neg);
    let val = self_to_bigint(lfp.self_val());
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
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    ndigits: i64,
) -> Result<Value> {
    if ndigits >= 0 {
        return Ok(lfp.self_val());
    }
    let neg = (-ndigits) as u32;
    if let Some((x, d)) = fixnum_and_pow10(lfp.self_val(), neg) {
        return Ok(Value::from_i128(x / d * d));
    }
    let d = pow10(neg);
    let val = self_to_bigint(lfp.self_val());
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
fn int_round(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    // CRuby's `int_round`: without a digit count the receiver is the
    // answer and the keywords are not even looked at, so
    // `12.round(half: :even, ndigits: 1)` is 12 (#1956). With one, the
    // only keyword is `half:`.
    let Some(ndigits) = arg0 else {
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
    if let Some(opts) = kw_rest.and_then(|v| v.try_hash_ty()) {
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
    if let Some((x, d)) = fixnum_and_pow10(lfp.self_val(), neg) {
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
    let val = self_to_bigint(lfp.self_val());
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
fn to_s(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let base = if let Some(b) = arg0 {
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
                let s = format_integer_base(i.unsigned_abs(), base);
                if i < 0 { format!("-{}", s) } else { s }
            }
        }
        // num-bigint converts a power-of-two base by slicing bits and any
        // other base by dividing by the largest power of it that fits a
        // digit, both far from the digit-at-a-time division this used to
        // do (quadratic: a 256-bit `to_s(2)` took ~15 µs against CRuby's
        // 0.7). Its digits are lowercase and the sign leads, as in Ruby.
        RV::BigInt(b) => b.to_str_radix(base),
        _ => unreachable!(),
    };
    Ok(Value::string_from_inner(RStringInner::from_encoding(
        s.as_bytes(),
        Encoding::UsAscii,
    )))
}

/// `Integer#digits(base)` past its checks: the digits of the positive
/// receiver in the Integer radix *base* (≥ 2), least significant first.
/// A Bignum in a radix up to 256 is split by `to_radix_le` in one pass
/// (dividing by the largest power of the radix that fits a word); the
/// digit-at-a-time division this replaced was quadratic in the length
/// (a 256-bit `digits(256)` took 6.5 µs against CRuby's 4).
#[monoruby_builtin]
fn int_digits(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    base: Value,
) -> Result<Value> {
    use num::{Integer, ToPrimitive, Zero};
    let digits: Vec<Value> = match (lfp.self_val().unpack(), base.try_fixnum()) {
        (RV::Fixnum(n), Some(base)) => {
            let (mut n, base) = (n as u64, base as u64);
            let mut v = vec![];
            while n > 0 {
                v.push(Value::integer((n % base) as i64));
                n /= base;
            }
            v
        }
        (RV::BigInt(n), Some(base)) if base <= 256 => n
            .magnitude()
            .to_radix_le(base as u32)
            .into_iter()
            .map(|d| Value::integer(d as i64))
            .collect(),
        _ => {
            // Both are Integers (`builtins/integer.rb` checked them).
            let big = |v: Value| match v.unpack() {
                RV::BigInt(b) => b.clone(),
                _ => BigInt::from(v.try_fixnum().unwrap()),
            };
            let mut n = big(lfp.self_val());
            let base = big(base);
            let mut v = vec![];
            while !n.is_zero() {
                let (q, r) = n.div_rem(&base);
                v.push(match r.to_i64() {
                    Some(i) => Value::integer(i),
                    None => Value::bigint(r),
                });
                n = q;
            }
            v
        }
    };
    Ok(Value::array_from_vec(digits))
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

fn format_integer_base(mut n: u64, base: u32) -> String {
    if n == 0 {
        return "0".to_string();
    }
    const DIGITS: &[u8] = b"0123456789abcdefghijklmnopqrstuvwxyz";
    let base = base as u64;
    let mut buf = Vec::new();
    while n > 0 {
        buf.push(DIGITS[(n % base) as usize]);
        n /= base;
    }
    buf.reverse();
    String::from_utf8(buf).unwrap()
}

#[cfg(test)]
mod tests;
