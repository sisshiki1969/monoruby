use num::{BigInt, Zero};
use smallvec::SmallVec;

use super::*;
use crate::codegen::jitgen::deopt_log::DeoptCause;
use crate::value::rvalue::{CodepointErr, MbcPiece, char_width_at, mbc_walker, walk_mbc};
#[cfg(target_arch = "x86_64")]
use jitgen::JitContext;
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};

mod byte_case;

//
// String class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("String", STRING_CLASS, ObjTy::STRING);
    // No class-level `new` here: `String.new` resolves to the generic
    // `Class#new` (builtins/class.rb) — allocate via `string_alloc_func`,
    // then dispatch `#initialize`. Routing through the one true dispatch
    // path keeps subclass-overridden `initialize` (positional *and*
    // keyword arguments) working, e.g. Arel::Nodes::SqlLiteral's
    // `initialize(string, retryable: false)`.
    globals.store[STRING_CLASS].set_alloc_func(string_alloc_func);
    globals.define_builtin_class_func(STRING_CLASS, "try_convert", string_try_convert, 1);
    globals.define_builtin_func(STRING_CLASS, "+", add, 1);
    globals.define_builtin_func(STRING_CLASS, "+@", uplus, 0);
    globals.define_builtin_func(STRING_CLASS, "*", mul, 1);
    globals.define_builtin_func(STRING_CLASS, "hash", hash, 0);
    globals.define_builtin_inline_funcs(
        STRING_CLASS,
        "==",
        &["eql?"],
        eq,
        inline_gen2!(string_eq_gen),
        1,
    );
    // A method of its own over the same function, as in CRuby
    // (`rb_define_method(rb_cString, "===", rb_str_equal, 1)`).
    globals.define_builtin_inline_funcs(
        STRING_CLASS,
        "===",
        &[],
        eq,
        inline_gen2!(string_eq_gen),
        1,
    );
    globals.define_builtin_func(STRING_CLASS, "<=>", cmp, 1);
    globals.define_builtin_func(STRING_CLASS, "casecmp", casecmp, 1);
    globals.define_builtin_func(STRING_CLASS, "casecmp?", casecmp_p, 1);
    globals.define_builtin_func(STRING_CLASS, ">=", ge, 1);
    globals.define_builtin_func(STRING_CLASS, ">", gt, 1);
    globals.define_builtin_func(STRING_CLASS, "<=", le, 1);
    globals.define_builtin_func(STRING_CLASS, "<", lt, 1);
    globals.define_builtin_inline_func(STRING_CLASS, "<<", shl, inline_gen2!(string_shl_gen), 1);
    // Hidden primitive behind the Ruby-level `String#concat`/`#append`: it
    // must not dispatch through `<<`, which a subclass may alias *to*
    // `concat` (ActiveSupport::SafeBuffer) — that would recurse forever.
    globals.define_builtin_func(STRING_CLASS, "__shl", shl, 1);
    // The byte scan behind `CGI.escapeHTML` (stdlib/cgi/escape.rb): the C
    // extension's job, which was a `gsub(regex, hash)` here.
    globals.define_builtin_func(STRING_CLASS, "__escape_html", escape_html, 0);
    // The same scan behind `ERB::Escape.html_escape` (stdlib/erb/escape.rb),
    // which hands back the receiver itself when nothing needs escaping.
    globals.define_builtin_func(STRING_CLASS, "__erb_escape_html", erb_escape_html, 0);
    globals.define_builtin_func(STRING_CLASS, "%", rem, 1);
    globals.define_builtin_func(STRING_CLASS, "=~", match_, 1);
    globals.define_builtin_funcs_with(STRING_CLASS, "[]", &["slice"], index, 1, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "[]=", index_assign, 2, 3, false);
    globals.define_builtin_func_variadic(STRING_CLASS, "start_with?", start_with, 0);
    globals.define_builtin_func_variadic(STRING_CLASS, "end_with?", end_with, 0);
    globals.define_builtin_func(STRING_CLASS, "include?", include_, 1);
    globals.define_builtin_func(STRING_CLASS, "delete_prefix!", delete_prefix_, 1);
    globals.define_builtin_func(STRING_CLASS, "delete_prefix", delete_prefix, 1);
    globals.define_builtin_func_with(STRING_CLASS, "split", split, 0, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "slice!", slice_, 1, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "chomp", chomp, 0, 1, false);
    globals.define_builtin_func_with(STRING_CLASS, "chomp!", chomp_, 0, 1, false);
    globals.define_builtin_func_rest(STRING_CLASS, "strip", strip);
    globals.define_builtin_func(STRING_CLASS, "chop", chop, 0);
    globals.define_builtin_func(STRING_CLASS, "chop!", chop_, 0);
    globals.define_builtin_func_rest(STRING_CLASS, "strip!", strip_);
    globals.define_builtin_func_rest(STRING_CLASS, "rstrip", rstrip);
    globals.define_builtin_func_rest(STRING_CLASS, "rstrip!", rstrip_);
    globals.define_builtin_func_rest(STRING_CLASS, "lstrip", lstrip);
    globals.define_builtin_func_rest(STRING_CLASS, "lstrip!", lstrip_);
    // `rb_check_arity(argc, rb_block_given_p() ? 1 : 2, 2)` in CRuby.
    for (name, func) in [("sub", sub as BuiltinFn), ("sub!", sub_)] {
        let fid = globals.define_builtin_func_with(STRING_CLASS, name, func, 1, 2, false);
        globals.store[fid].set_block_arity(1..=2, 2..=2).unwrap();
    }
    globals.define_builtin_func_with(STRING_CLASS, "gsub", gsub, 1, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "gsub!", gsub_, 1, 2, false);
    globals.define_builtin_func(STRING_CLASS, "scan", scan, 1);
    globals.define_builtin_func_with(STRING_CLASS, "match", string_match, 1, 2, false);
    globals.define_builtin_func(STRING_CLASS, "partition", partition, 1);
    globals.define_builtin_func(STRING_CLASS, "rpartition", rpartition, 1);
    globals.define_builtin_func_with(STRING_CLASS, "match?", string_match_, 1, 2, false);
    globals.define_builtin_func(STRING_CLASS, "__strscan_match", string_strscan_match, 3);
    globals.define_builtin_func_with(STRING_CLASS, "index", string_index, 1, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "rindex", string_rindex, 1, 2, false);
    globals.define_builtin_inline_funcs(
        STRING_CLASS,
        "length",
        &["size"],
        length,
        inline_gen2!(string_length_gen),
        0,
    );
    globals.define_builtin_inline_funcs(
        STRING_CLASS,
        "bytesize",
        &[],
        bytesize,
        inline_gen2!(string_bytesize),
        0,
    );
    globals.define_builtin_func(STRING_CLASS, "ord", ord, 0);
    globals.define_builtin_func(STRING_CLASS, "chr", chr, 0);
    globals.define_builtin_func_rest(STRING_CLASS, "append_as_bytes", append_as_bytes);
    globals.define_builtin_func_with(STRING_CLASS, "ljust", ljust, 1, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "rjust", rjust, 1, 2, false);
    globals.define_builtin_func_with_kw(
        STRING_CLASS,
        "lines",
        lines,
        0,
        1,
        false,
        &["chomp"],
        false,
    );
    globals.define_builtin_func(STRING_CLASS, "bytes", bytes, 0);
    globals.define_builtin_inline_func(
        STRING_CLASS,
        "getbyte",
        getbyte,
        inline_gen2!(string_getbyte),
        1,
    );
    globals.define_builtin_func_with(STRING_CLASS, "byteslice", byteslice, 1, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "bytesplice", bytesplice, 2, 5, false);
    globals.define_builtin_inline_func(
        STRING_CLASS,
        "setbyte",
        setbyte,
        inline_gen2!(string_setbyte),
        2,
    );
    globals.define_builtin_func_with_kw(
        STRING_CLASS,
        "each_line",
        each_line,
        0,
        1,
        false,
        &["chomp"],
        false,
    );
    globals.define_builtin_inline_func(
        STRING_CLASS,
        "empty?",
        empty,
        inline_gen2!(string_empty_gen),
        0,
    );
    globals.define_builtin_func_with(STRING_CLASS, "to_i", to_i, 0, 1, false);
    globals.define_builtin_func(STRING_CLASS, "to_f", to_f, 0);
    globals.define_builtin_func(STRING_CLASS, "hex", hex, 0);
    globals.define_builtin_func(STRING_CLASS, "oct", oct, 0);
    globals.define_builtin_inline_funcs(
        STRING_CLASS,
        "to_sym",
        &["intern"],
        to_sym,
        inline_gen2!(string_to_sym_gen),
        0,
    );
    globals.define_builtin_func(STRING_CLASS, "-@", string_uminus, 0);
    globals.define_builtin_alias(STRING_CLASS, "dedup", "-@");
    globals.define_builtin_func_rest(STRING_CLASS, "upcase", upcase);
    globals.define_builtin_func_rest(STRING_CLASS, "upcase!", upcase_);
    globals.define_builtin_func_rest(STRING_CLASS, "downcase", downcase);
    globals.define_builtin_func_rest(STRING_CLASS, "downcase!", downcase_);
    globals.define_builtin_func_rest(STRING_CLASS, "capitalize", capitalize);
    globals.define_builtin_func_rest(STRING_CLASS, "capitalize!", capitalize_);
    globals.define_builtin_func_rest(STRING_CLASS, "swapcase", swapcase);
    globals.define_builtin_func_rest(STRING_CLASS, "swapcase!", swapcase_);
    globals.define_builtin_func_with(STRING_CLASS, "delete", delete, 0, 0, true);
    globals.define_builtin_func_with(STRING_CLASS, "delete!", delete_, 0, 0, true);
    globals.define_builtin_func_rest(STRING_CLASS, "squeeze", squeeze);
    globals.define_builtin_func_rest(STRING_CLASS, "squeeze!", squeeze_);
    globals.define_builtin_func(STRING_CLASS, "tr", tr, 2);
    globals.define_builtin_func(STRING_CLASS, "tr!", tr_, 2);
    globals.define_builtin_func(STRING_CLASS, "tr_s", tr_s, 2);
    globals.define_builtin_func(STRING_CLASS, "tr_s!", tr_s_, 2);
    globals.define_builtin_func_rest(STRING_CLASS, "count", count);
    globals.define_builtin_func_with(STRING_CLASS, "sum", sum, 0, 1, false);
    globals.define_builtin_func(STRING_CLASS, "replace", replace, 1);
    globals.define_builtin_func(STRING_CLASS, "reverse", reverse, 0);
    globals.define_builtin_func(STRING_CLASS, "reverse!", reverse_, 0);
    globals.define_private_builtin_func_with_kw(
        STRING_CLASS,
        "initialize",
        initialize,
        0,
        1,
        false,
        &["encoding", "capacity"],
        false,
    );
    globals.define_builtin_func(STRING_CLASS, "chars", chars, 0);
    globals.define_builtin_func(STRING_CLASS, "each_char", each_char, 0);
    globals.define_builtin_func(STRING_CLASS, "codepoints", codepoints, 0);
    globals.define_builtin_func(STRING_CLASS, "each_codepoint", each_codepoint, 0);
    globals.define_builtin_func(STRING_CLASS, "grapheme_clusters", grapheme_clusters, 0);
    globals.define_builtin_func(
        STRING_CLASS,
        "each_grapheme_cluster",
        each_grapheme_cluster,
        0,
    );
    globals.define_builtin_func_with(STRING_CLASS, "center", center, 1, 2, false);
    globals.define_builtin_funcs(STRING_CLASS, "next", &["succ"], next, 0);
    globals.define_builtin_funcs(STRING_CLASS, "next!", &["succ!"], next_mut, 0);
    globals.define_builtin_func(STRING_CLASS, "encoding", super::encoding::str_encoding, 0);
    globals.define_builtin_func(STRING_CLASS, "b", super::encoding::b, 0);
    globals.define_builtin_func_with_kw(
        STRING_CLASS,
        "encode",
        super::encoding::encode,
        0,
        2,
        false,
        &[],
        true,
    );
    globals.define_builtin_func_with_kw(
        STRING_CLASS,
        "encode!",
        super::encoding::encode_,
        0,
        2,
        false,
        &[],
        true,
    );
    globals.define_builtin_func_with_kw(
        STRING_CLASS,
        "unpack1",
        unpack1,
        1,
        1,
        false,
        &["offset"],
        false,
    );
    globals.define_builtin_func_with_kw(
        STRING_CLASS,
        "unpack",
        unpack,
        1,
        1,
        false,
        &["offset"],
        false,
    );
    globals.define_builtin_func_with(STRING_CLASS, "byteindex", byteindex, 1, 2, false);
    globals.define_builtin_func_with(STRING_CLASS, "byterindex", byterindex, 1, 2, false);
    globals.define_builtin_func(STRING_CLASS, "to_c", to_c, 0);
    globals.define_builtin_func(STRING_CLASS, "to_r", to_r, 0);
    globals.define_builtin_func(STRING_CLASS, "dump", dump, 0);
    globals.define_builtin_func(STRING_CLASS, "undump", undump, 0);
    globals.define_builtin_func_with(STRING_CLASS, "scrub", scrub, 0, 1, false);
    globals.define_builtin_func_with(STRING_CLASS, "scrub!", scrub_, 0, 1, false);
    globals.define_builtin_func(
        STRING_CLASS,
        "force_encoding",
        super::encoding::force_encoding,
        1,
    );
    globals.define_builtin_func(
        STRING_CLASS,
        "valid_encoding?",
        super::encoding::valid_encoding,
        0,
    );
    globals.define_builtin_func(STRING_CLASS, "ascii_only?", super::encoding::ascii_only, 0);
    globals.define_builtin_func_with(
        STRING_CLASS,
        "unicode_normalize",
        unicode_normalize,
        0,
        1,
        false,
    );
    globals.define_builtin_func_with(
        STRING_CLASS,
        "unicode_normalize!",
        unicode_normalize_,
        0,
        1,
        false,
    );
    globals.define_builtin_func_with(
        STRING_CLASS,
        "unicode_normalized?",
        unicode_normalized_p,
        0,
        1,
        false,
    );

    super::encoding::init_encoding(globals);
}

/// Allocator for `String` and its subclasses. Installed on `STRING_CLASS`'s
/// `ClassInfo.alloc_func`; invoked by `Class#new` and `Class#allocate`.
/// Produces an empty ASCII-8BIT string (CRuby: `String.allocate.encoding`
/// is binary, and bare `String.new` inherits that default because
/// `#initialize` without a source argument leaves self untouched).
pub(crate) extern "C" fn string_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::string_from_inner_with_class(
        RStringInner::from_encoding(b"", Encoding::Ascii8),
        class_id,
    )
}

///
/// ### String.try_convert
///
/// - try_convert(obj) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/s/try_convert.html]
#[monoruby_builtin]
fn string_try_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg = lfp.arg(0);
    if arg.is_rstring().is_some() {
        return Ok(arg);
    }
    // `rb_check_string_type` is `rb_check_convert_type` over
    // `rb_check_funcall`: an object that does not answer to `#to_str`,
    // and a `#to_str` that answers nil, are both just `nil`. Only a
    // non-nil answer that is not a String is the TypeError naming both
    // classes, and an exception raised inside `#to_str` propagates.
    let Some(result) = crate::value::coerce::check_funcall(vm, globals, arg, IdentId::TO_STR)?
    else {
        return Ok(Value::nil());
    };
    if result.is_nil() || result.is_rstring().is_some() {
        return Ok(result);
    }
    Err(MonorubyErr::cant_convert_error(
        &globals.store,
        arg,
        result,
        "String",
        IdentId::TO_STR,
    ))
}

///
/// ### String#+
///
/// - self + other -> String
///
/// ### String#+@
///
/// - +self -> String
///
/// Frozen receiver: a mutable dup. Chilled receiver (a literal from a
/// pragma-less file): a dup with the chill cleared, so the recommended
/// `+"literal"` migration idiom mutates without warning, like CRuby.
/// Otherwise: self.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=2b=40.html]
#[monoruby_builtin]
fn uplus(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let s = lfp.self_val();
    if s.is_frozen() || s.is_chilled() {
        // `dup` clears both the frozen and chilled flags.
        Ok(s.dup())
    } else {
        Ok(s)
    }
}

///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=2b.html]
#[monoruby_builtin]
fn add(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby `String#+` always returns a plain String, even for a String
    // subclass receiver — so build a fresh String rather than `dup`ing
    // (which would carry over the receiver's class). Coerce first:
    // `#to_str` re-enters Ruby, and the fresh copy would live only in a
    // Rust local across it.
    let other = lfp.arg(0).coerce_to_rstring(vm, globals)?;
    let mut self_ = Value::string_from_inner(lfp.self_val().as_rstring_inner().clone());
    self_
        .as_rstring_inner_mut()
        .extend(&other, &globals.store)?;
    Ok(self_)
}

///
/// ### String#*
///
/// - self * times -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=2a.html]
#[monoruby_builtin]
fn mul(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let count = match lfp.arg(0).num2long(vm, globals)? {
        i if i < 0 => return Err(MonorubyErr::negative_argument()),
        i => i as usize,
    };

    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let byte_len = inner.as_bytes().len();
    // `rb_str_times`: a product past `LONG_MAX` is an ArgumentError, and
    // a length the allocator refuses a NoMemoryError (`"abc" * 2**40`),
    // which `repeat` would abort the process on.
    let Some(total) = byte_len
        .checked_mul(count)
        .filter(|total| *total <= isize::MAX as usize)
    else {
        return Err(MonorubyErr::argumenterr("argument too big"));
    };
    if !string_capa_available(total) {
        // With no room left for the terminator the request never
        // reaches the allocator in CRuby.
        let msg = if total == isize::MAX as usize {
            "too large allocation size"
        } else {
            "failed to allocate memory"
        };
        return Err(no_memory_error_with(vm, globals, msg));
    }
    let res = Value::string_from_inner(inner.repeat(count));
    Ok(res)
}

///
/// ### String#hash
///
/// - hash -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/hash.html]
#[monoruby_builtin]
fn hash(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The number a Hash files a String key under (`Value::hash_value`).
    let _ = (vm, globals);
    Ok(Value::integer(
        lfp.self_val().as_rstring_inner().hash_value(),
    ))
}

/// JIT inliner for `String#==` (and its aliases `===` / `eql?`): when the
/// rhs class is known at JIT-compile time, the reverse-dispatch question
/// the builtin would ask at runtime — "does the rhs respond to `to_str`?" —
/// can be answered at compile time as well; the class-version guard the
/// inline dispatch already emits re-validates the answer after any method
/// (re)definition. A non-String rhs without `to_str` folds the whole
/// comparison to constant `false` (e.g. the ubiquitous `str == nil`).
fn string_eq_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
) -> bool {
    string_eq_baked_gen(state, ir, ctx, store, callid, recv_class, arg_class, false)
        || string_cmp_const_gen(state, ir, ctx, store, callid, arg_class, false)
}

/// JIT inliner for `!=` on a String while `String#==` is the builtin
/// (`String` has no `!=` of its own; `BasicObject#!=`'s generator,
/// `object::object_ne`, hands the case over): same compile-time analysis
/// as `string_eq_gen`, folding to constant `true`.
pub(super) fn string_ne_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
) -> bool {
    string_eq_baked_gen(state, ir, ctx, store, callid, recv_class, arg_class, true)
        || string_cmp_const_gen(state, ir, ctx, store, callid, arg_class, true)
}

/// `String#==` with both operands plain Strings, as a frame-free leaf —
/// the exact predicate (`RStringInner::eq`: bytes and encoding
/// compatibility), no `Lfp`, no dispatch, nothing it can raise. The
/// `vm`/`globals` slots exist only to ride `emit_call_2args`'s
/// convention.
extern "C" fn string_eq_leaf(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Value {
    Value::bool(*lhs.as_rstring_inner() == *rhs.as_rstring_inner())
}

/// The negation of [`string_eq_leaf`], for the `!=` basic op.
extern "C" fn string_ne_leaf(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Value {
    Value::bool(*lhs.as_rstring_inner() != *rhs.as_rstring_inner())
}

/// The compile-time-key fast paths of `String#==` / `#!=` (and their
/// `===` / `eql?` aliases): when either operand is a `LinkMode::C`
/// plain String — a frozen literal (a `when "lit"` clause, a
/// `frozen_string_literal` file, `".."​.freeze`) or a folded constant —
/// the full builtin frame is unnecessary:
///
/// - both operands constant: the answer is a compile-time constant;
/// - one side constant, the other a (guarded) plain String: a
///   frame-free leaf call ([`string_eq_leaf`]) replaces the builtin
///   dispatch — no `Lfp` marshalling, no `to_str` probing (both sides
///   are proven Strings, where `==`, `===` and `eql?` coincide).
///
/// Everything else declines to the existing paths (the class-mismatch
/// constant fold below, or the ordinary builtin call).
fn string_eq_baked_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
    ne: bool,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    let plain = |v: Value| v.is_plain_rstring_inner().is_some();
    let recv_c = state.concrete_value(recv).filter(|v| plain(*v));
    let arg_c = state.concrete_value(args).filter(|v| plain(*v));
    let leaf = if ne {
        string_ne_leaf as *const () as u64
    } else {
        string_eq_leaf as *const () as u64
    };
    match (recv_c, arg_c) {
        (Some(l), Some(r)) => {
            let eq = *l.as_rstring_inner() == *r.as_rstring_inner();
            state.def_C(dst, Immediate::bool(eq ^ ne));
            true
        }
        (None, Some(_)) => {
            // The argument is the constant; the receiver reached this
            // resolution through its own class guard (or a same-target
            // membership guard whose every member resolves here — all
            // String-representation classes either way). A multi-class
            // dispatch arm without the set at hand stays on the builtin.
            if recv_class.is_none() && ctx.same_target_classes().is_none() {
                return false;
            }
            state.load(ir, recv, GP::Rdx);
            state.load(ir, args, GP::Rcx);
            let using_fpr = state.get_using_fpr(ir);
            ir.fpr_save(using_fpr);
            ir.inline(move |r#gen, _, _, _| r#gen.emit_call_2args(leaf));
            ir.fpr_restore(using_fpr);
            state.def_reg2acc_class(ir, GP::Rax, dst, BOOL_CLASS);
            true
        }
        (Some(_), None) => {
            // The receiver is the constant (`"lit" === x`): the argument
            // must be a *guarded* plain String for the leaf's contract —
            // the binop cache's class is speculative, so guard it; any
            // other observed class keeps the paths below (the
            // class-mismatch fold, or the builtin and its `to_str`
            // probing).
            if arg_class != Some(CachedClass::STRING) {
                return false;
            }
            let deopt = ir.new_deopt(state);
            state.load(ir, recv, GP::Rdx);
            state.load(ir, args, GP::Rcx);
            state.guard_class(ir, args, GP::Rcx, CachedClass::STRING, deopt);
            let using_fpr = state.get_using_fpr(ir);
            ir.fpr_save(using_fpr);
            ir.inline(move |r#gen, _, _, _| r#gen.emit_call_2args(leaf));
            ir.fpr_restore(using_fpr);
            state.def_reg2acc_class(ir, GP::Rax, dst, BOOL_CLASS);
            true
        }
        (None, None) => false,
    }
}

fn string_cmp_const_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    arg_class: Option<CachedClass>,
    result: bool,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        args, pos_num, dst, ..
    } = *callsite;
    if pos_num != 1 {
        return false;
    }

    let Some(rhs_class) = arg_class else {
        return false;
    };
    if rhs_class == CachedClass::STRING || !store.no_to_str(rhs_class.id(), ctx.class_version()) {
        return false;
    }
    // The rhs class may be speculative (observed by the binop inline cache
    // rather than proven by the abstract state), so emit a class guard;
    // `guard_class` is a no-op when the state already knows the class.
    let deopt = ir.new_deopt(state);
    state.load(ir, args, GP::Rdi);
    state.guard_class(ir, args, GP::Rdi, rhs_class, deopt);
    // Register the result as a compile-time constant (valid under the
    // guards above; any later (re)definition is caught by the class-
    // version guard the inline dispatch emits). Value uses read it from
    // the abstract state, and branch uses are resolved statically: a
    // `CondBr` reads the state-known truthiness of the callsite dst
    // (`emit_cond_branch`) before emitting any branch.
    state.def_C(dst, Immediate::bool(result));
    true
}

///
/// ### String#==
///
/// - self == other -> bool
/// - self === other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=3d=3d.html]
#[monoruby_builtin]
fn eq(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(string_eq_bool(vm, globals, lfp)?))
}

/// The full `String#==` predicate shared by `==`/`===`/`eql?`.
fn string_eq_bool(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<bool> {
    let self_ = lfp.self_val();
    let lhs = self_.as_rstring_inner();
    let rhs = lfp.arg(0);
    if let Some(rhs_inner) = rhs.is_rstring_inner() {
        // CRuby `==` is content-equal AND encoding-compatible — two
        // strings with identical bytes but encodings that cannot be
        // negotiated (UTF-8 and UTF-32LE, say) compare *unequal* — and
        // both halves are `RStringInner`'s `PartialEq`, so that a Hash
        // keyed by a String agrees with this (#1569).
        return Ok(*lhs == *rhs_inner);
    }
    // CRuby's `String#==` short-circuits on `to_str`: if the rhs
    // *responds to* `to_str`, dispatch to `rhs == self` and let the
    // user-defined `==` decide. (Note: `to_str` is *not* actually
    // called.) This lets a mock that defines both `to_str` and a
    // custom `==` exercise the fallback branch.
    if !globals
        .store
        .no_to_str(rhs.class(), Globals::class_version())
    {
        let result = vm.eq_values_funcall(globals, rhs, lfp.self_val())?;
        return Ok(result.as_bool());
    }
    Ok(false)
}

fn string_cmp(
    lfp: Lfp,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Option<std::cmp::Ordering>> {
    let self_ = lfp.self_val();
    let lhs = self_.as_rstring_inner();
    let other = lfp.arg(0);
    if let Some(rhs) = other.is_rstring() {
        return Ok(Some(string_byte_then_encoding_cmp(lhs, &rhs)));
    }
    // `rb_str_cmp_m`: `rb_check_string_type` first (so a `to_str` that
    // answers a non-String is the conversion mismatch), and only what
    // does not convert is asked for its own `<=>`, through
    // `rb_check_funcall` (`rb_invcmp`).
    if let Some(rhs) = other.check_string_type(vm, globals)? {
        return Ok(Some(string_byte_then_encoding_cmp(
            self_.as_rstring_inner(),
            rhs.as_rstring_inner(),
        )));
    }
    if let Some(result) =
        crate::coerce::check_funcall_args(vm, globals, other, IdentId::_CMP, &[self_])?
        && let Some(ord) = Value::ord_from(result)
    {
        return Ok(Some(ord.reverse()));
    }
    Ok(None)
}

/// `String#<=>` core comparison. Like the byte-level cmp on
/// `RStringInner`, but adds a tie-breaker on encoding ordinal so that
/// `"\xff".force_encoding("UTF-8") <=> "\xff".force_encoding("ISO-8859-1")`
/// is `-1` (CRuby orders by `rb_enc_index`). For 7-bit ASCII content
/// across distinct encodings the result stays 0 — encoding only
/// breaks the tie when the strings carry non-ASCII bytes.
pub(crate) fn string_byte_then_encoding_cmp(
    lhs: &RStringInner,
    rhs: &RStringInner,
) -> std::cmp::Ordering {
    let ord = lhs.cmp(rhs);
    if ord != std::cmp::Ordering::Equal {
        return ord;
    }
    if lhs.encoding() == rhs.encoding() {
        return std::cmp::Ordering::Equal;
    }
    let lhs_seven = matches!(lhs.code_range(), CodeRange::SevenBit);
    let rhs_seven = matches!(rhs.code_range(), CodeRange::SevenBit);
    if lhs_seven && rhs_seven {
        return std::cmp::Ordering::Equal;
    }
    encoding_ordinal(lhs.encoding()).cmp(&encoding_ordinal(rhs.encoding()))
}

/// Stable ordinal that matches CRuby's `rb_enc_index` ordering for
/// the small set of encodings monoruby tracks. Used by
/// `string_byte_then_encoding_cmp` to break byte-equal ties — only
/// observable when the receivers carry non-ASCII bytes (otherwise
/// the byte-level cmp + 7-bit short-circuit already returns 0).
fn encoding_ordinal(enc: Encoding) -> i32 {
    match enc {
        Encoding::Ascii8 => 0,
        Encoding::UsAscii => 1,
        Encoding::Utf8(_) => 2,
        Encoding::Utf16Be => 3,
        Encoding::Utf16Le => 4,
        Encoding::Utf32Be => 5,
        Encoding::Utf32Le => 6,
        Encoding::EucJp(_) => 7,
        Encoding::Sjis(_) => 8,
        Encoding::Iso8859(n) => 100 + n as i32,
        Encoding::Iso2022Jp => 200,
        Encoding::Other(_) => 300,
        Encoding::NamedByte(i) => 400 + i as i32,
    }
}

fn string_cmp2(lfp: Lfp, vm: &mut Executor, globals: &mut Globals) -> Result<std::cmp::Ordering> {
    match string_cmp(lfp, vm, globals)? {
        Some(ord) => Ok(ord),
        None => Err(crate::executor::op::cmperr(
            &globals.store,
            lfp.self_val(),
            lfp.arg(0),
        )),
    }
}

///
/// ### String#<=>
///
/// - self <=> other -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn cmp(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(string_cmp(lfp, vm, globals)?
        .map(Value::from_ord)
        .unwrap_or_default())
}

///
/// ### String#casecmp
///
/// - casecmp(other) -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/casecmp.html]
#[monoruby_builtin]
fn casecmp(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    // CRuby returns nil if the receiver isn't string-like; otherwise
    // returns nil for any pair whose encodings can't be negotiated.
    let Some(rhs) = rhs.check_string_type(vm, globals)? else {
        return Ok(Value::nil());
    };
    let rhs_inner_ref = rhs.as_rstring_inner();
    let lhs_inner = lhs.as_rstring_inner();
    if lhs_inner.compatible_encoding(rhs_inner_ref).is_none() {
        return Ok(Value::nil());
    }
    let ord = lhs_inner
        .iter()
        .map(|b| b.to_ascii_lowercase())
        .cmp(rhs_inner_ref.iter().map(|b| b.to_ascii_lowercase()));
    Ok(Value::from_ord(ord))
}

///
/// ### String#casecmp?
///
/// - casecmp?(other) -> true | false | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/casecmp=3f.html]
#[monoruby_builtin]
fn casecmp_p(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    let Some(rhs) = rhs.check_string_type(vm, globals)? else {
        return Ok(Value::nil());
    };
    let (rhs_bytes, rhs_enc) = {
        let inner = rhs.as_rstring_inner();
        (inner.as_bytes().to_vec(), inner.encoding())
    };
    let lhs_inner = lhs.as_rstring_inner();
    let lhs_enc = lhs_inner.encoding();
    // A pair no encoding can hold is nil, by `rb_enc_compatible`'s
    // rule — so a UTF-16 or dummy receiver against a UTF-8 argument.
    if lhs_inner
        .compatible_encoding(&RStringInner::from_encoding(&rhs_bytes, rhs_enc))
        .is_none()
    {
        return Ok(Value::nil());
    }
    // Folding is case mapping wherever a character can span more than
    // one byte, so a receiver broken in its own encoding is refused
    // with `rb_str_casemap`'s wording — including EUC-JP and Shift_JIS,
    // which take the byte comparison below but are not exempt from the
    // check the way a `single_byte_optimizable` receiver is.
    casemap_mustnot_broken(&globals.store, &lhs_inner)?;
    // Unicode folding needs both sides decodable. A US-ASCII string
    // that is broken is not — and CRuby does not ask it to be: it is
    // `single_byte_optimizable`, so the byte comparison below is what
    // runs, exactly as for BINARY.
    let foldable = |enc: crate::value::Encoding, broken: bool| {
        enc.is_utf8_compatible() && (matches!(enc, crate::value::Encoding::Utf8(_)) || !broken)
    };
    // CESU-8 folds as Unicode too, over the scalars its bytes spell
    // (#1975). The other side of a compatible pair is CESU-8 as well,
    // or ASCII.
    let cesu = crate::value::Encoding::NamedByte(crate::value::CESU_8);
    if lhs_enc == cesu || rhs_enc == cesu {
        let text = |bytes: &[u8], enc| {
            if enc == cesu {
                crate::value::cesu8_to_utf8(bytes)
            } else {
                std::str::from_utf8(bytes).ok().map(str::to_string)
            }
        };
        if let (Some(l), Some(r)) = (
            text(lhs_inner.as_bytes(), lhs_enc),
            text(&rhs_bytes, rhs_enc),
        ) {
            return Ok(Value::bool(
                apply_case(&l, CaseOp::Downcase, CaseMode::Fold)
                    == apply_case(&r, CaseOp::Downcase, CaseMode::Fold),
            ));
        }
    }
    if foldable(lhs_enc, !lhs_inner.is_valid_encoding())
        && foldable(rhs_enc, std::str::from_utf8(&rhs_bytes).is_err())
    {
        // Case folding is case mapping, so a broken receiver gets
        // `rb_str_casemap`'s wording rather than the encoding check's.
        casemap_mustnot_broken(&globals.store, &lhs_inner)?;
        // UTF-8 compatible: do Unicode case folding.
        let lhs_str = lhs_inner.check_utf8()?;
        let rhs_str = std::str::from_utf8(&rhs_bytes)
            .map_err(|_| MonorubyErr::argumenterr("invalid byte sequence in UTF-8".to_string()))?;
        // Full case folding, not lowercasing: `ß` and `ss` are the
        // same string to `#casecmp?`, and only folding says so.
        let lhs_folded = apply_case(lhs_str, CaseOp::Downcase, CaseMode::Fold);
        let rhs_folded = apply_case(rhs_str, CaseOp::Downcase, CaseMode::Fold);
        Ok(Value::bool(lhs_folded == rhs_folded))
    } else {
        // Binary: ASCII-only case-insensitive byte comparison.
        let eq = lhs_inner.len() == rhs_bytes.len()
            && lhs_inner
                .iter()
                .zip(rhs_bytes.iter())
                .all(|(a, b)| a.to_ascii_lowercase() == b.to_ascii_lowercase());
        Ok(Value::bool(eq))
    }
}

///
/// ### Comparable#<=
///
/// - self <= other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3c=3d.html]
#[monoruby_builtin]
fn le(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ord = string_cmp2(lfp, vm, globals)?;
    Ok(Value::bool(ord != std::cmp::Ordering::Greater))
}

///
/// ### Comparable#<=
///
/// - self < other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3c.html]
#[monoruby_builtin]
fn lt(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ord = string_cmp2(lfp, vm, globals)?;
    Ok(Value::bool(ord == std::cmp::Ordering::Less))
}

///
/// ### Comparable#<=
///
/// - self >= other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3e=3d.html]
#[monoruby_builtin]
fn ge(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ord = string_cmp2(lfp, vm, globals)?;
    Ok(Value::bool(ord != std::cmp::Ordering::Less))
}

///
/// ### Comparable#<=
///
/// - self > other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3e.html]
#[monoruby_builtin]
fn gt(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ord = string_cmp2(lfp, vm, globals)?;
    Ok(Value::bool(ord == std::cmp::Ordering::Greater))
}

///
/// ### Strring#<<
///
/// - self << other -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=3c=3c.html]
#[monoruby_builtin]
fn shl(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    shl_inner(vm, globals, lfp.self_val(), lfp.arg(0))
}

pub(crate) fn shl_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    mut recv: Value,
    other_v: Value,
) -> Result<Value> {
    let mut self_ = recv.as_string_mut(vm, globals)?;
    if let Some(other) = other_v.is_rstring() {
        if recv.id() == other_v.id() {
            // `s << s`: the argument aliases the receiver, so `extend`
            // would read the source bytes through a pointer its own
            // reallocation just freed. Snapshot the inner first (an
            // O(len) byte copy for an owned buffer, O(1) for a sharer)
            // and append the snapshot.
            let snapshot = (*other).clone();
            self_.extend(&snapshot, &globals.store)?;
        } else {
            self_.extend(&other, &globals.store)?;
        }
    } else if other_v.try_fixnum().is_none() && other_v.is_integer() {
        // `String#<<` / `#concat` treat any Integer as a codepoint; a
        // Bignum can never be a valid codepoint, so it is always out
        // of char range (CRuby: `RangeError "bignum out of char
        // range"`).
        return Err(MonorubyErr::rangeerr("bignum out of char range"));
    } else if let Some(i) = other_v.try_fixnum() {
        let ch = match u32::try_from(i) {
            Ok(ch) => ch,
            Err(_) => return Err(MonorubyErr::char_out_of_range(&globals.store, other_v)),
        };
        let enc = self_.encoding();
        if enc == Encoding::UsAscii || enc == Encoding::Ascii8 {
            // CRuby (`rb_str_concat`) special-cases the two ASCII
            // encodings: a codepoint is a byte, and past 0xFF there is
            // no byte to append at all. US-ASCII is additionally
            // *extended to ASCII-8BIT* for a byte it cannot name.
            if ch > 0xFF {
                return Err(MonorubyErr::char_out_of_range(&globals.store, other_v));
            }
            // …when it was 7-bit: a US-ASCII string already broken
            // stays US-ASCII, and broken, with the byte appended.
            if ch > 0x7F && enc == Encoding::UsAscii {
                if self_.is_ascii_only() {
                    self_.set_encoding(Encoding::Ascii8);
                } else {
                    let len = self_.len();
                    let byte = RStringInner::from_encoding(&[ch as u8], Encoding::UsAscii);
                    self_.bytesplice_with(len, 0, &byte, &globals.store)?;
                    return Ok(recv);
                }
            }
            self_.extend_from_slice_checked(&[ch as u8])?;
        } else {
            // Every other encoding appends the character the codepoint
            // names in it — as it stands: CRuby does not decompose
            // here, so `UTF8-MAC` takes the UTF-8 bytes too.
            let bytes = codepoint_bytes(enc, ch).map_err(|e| match e {
                CodepointErr::Invalid => {
                    MonorubyErr::rangeerr(format!("invalid codepoint 0x{ch:X} in {}", enc.name()))
                }
                CodepointErr::OutOfRange => MonorubyErr::char_out_of_range(&globals.store, other_v),
            })?;
            self_.push_char_bytes(&bytes);
        }
    } else {
        // Try to_str coercion. `#to_str` runs Ruby code: the JIT inliner
        // calls in frameless (receiver only in a register/caller slot), so
        // keep the receiver rooted across the call.
        vm.temp_push(recv);
        let coerced = other_v.coerce_to_rstring(vm, globals);
        vm.temp_pop();
        let coerced = coerced?;
        self_.extend(&coerced, &globals.store)?;
    }
    Ok(self_.into())
}

/// The byte sequence a codepoint has in `enc` — CRuby's
/// `rb_enc_codelen` + `rb_enc_mbcput`, which is what makes
/// `"".encode(Encoding::EUC_JP) << 0x81` a `RangeError` rather than a
/// stray lead byte. See [`enc_mbcput`] for the rules.
fn codepoint_bytes(enc: Encoding, cp: u32) -> std::result::Result<Vec<u8>, CodepointErr> {
    crate::value::enc_mbcput(enc, cp)
}

/// `String#<<` for the JIT inliner: the builtin's full semantics behind a
/// bare `f(vm, globals, recv, arg)` call, so a hot `buff << byte` /
/// `buff << str` skips the Ruby method frame entirely.
extern "C" fn string_shl(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    arg: Value,
) -> Option<Value> {
    match shl_inner(vm, globals, recv, arg) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

/// Inline `String#<<`: a Fixnum byte or a same-encoding String argument
/// appended by `emit_string_shl`'s inline stores (the argument-class proof,
/// when the abstract state has one, trims the unused path); every other
/// shape falls back — inside the emitted code, with no deopt — to a direct
/// `string_shl` call carrying the builtin's full semantics (encoding
/// negotiation, Integer codepoint encoding, `#to_str` coercion,
/// frozen/chilled and range errors, buffer growth). A shared (copy-on-write)
/// receiver is detached in place via `runtime::str_detach` and the String
/// append retried, so `dup`ed receivers stay on the fast path. No
/// receiver-class restriction is needed: a String subclass resolves to the
/// same builtin, and error cases surface through the ordinary HandleError
/// path.
fn string_shl_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
) -> bool {
    let Some(recv_class) = recv_class else {
        // The call site could not prove the receiver's class (a multi-class
        // dispatch arm / the class-set guard); this generator needs it.
        return false;
    };
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    let hint = match arg_class {
        Some(CachedClass::INTEGER) => crate::codegen::StringShlHint::Fixnum,
        Some(CachedClass::STRING) => crate::codegen::StringShlHint::Str,
        _ => crate::codegen::StringShlHint::Both,
    };
    state.load(ir, callsite.recv, GP::Rdi);
    state.load(ir, callsite.args, GP::Rsi);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| {
        r#gen.emit_string_shl(
            string_shl as *const () as u64,
            crate::codegen::runtime::str_detach as *const () as u64,
            hint,
        )
    });
    ir.fpr_restore(using_fpr);
    let error = ir.new_error(state);
    ir.handle_error(error);
    // both the inline store and the helper answer the receiver itself
    state.def_reg2acc_class(ir, GP::Rax, callsite.dst, recv_class.id());
    true
}

///
/// ### String#%
///
/// - self % args -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=25.html]
#[monoruby_builtin]
fn rem(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let arg = lfp.arg(0);
    let self_ = lfp.self_val();
    vm.with_temp_scope(|vm| {
        let arguments = if arg.try_hash_ty().is_some() {
            // A single Hash argument is the named-reference source; we
            // pass it through `format_by_args` (which understands both
            // `%{name}` and `%<name>spec`) by wrapping it in a single-
            // element argument list. Older `format_by_hash` only supported
            // `%{name}`, so this also unifies the two code paths.
            vec![arg]
        } else if let Some(ary) = arg.try_array_ty() {
            ary.to_vec()
        } else if let Some(ary) = arg.check_array_type(vm, globals)? {
            // `rb_check_array_type`: an operand that converts by `to_ary`
            // is the argument list (`"%f" % obj` ↔ `"%f" % obj.to_ary`);
            // one that does not, or answers nil, is a single argument.
            ary.to_vec()
        } else {
            vec![arg]
        };
        // The arguments are copied out of an Array that `to_ary` made,
        // referenced from nowhere else, or that the formatter's `to_s` /
        // `inspect` / `to_int` may empty: they stay on the temp stack, or a
        // collection there frees the ones not formatted yet.
        for &a in &arguments {
            vm.temp_push(a);
        }
        // The formatter runs in `&str` space; `FormatCtx` carries the
        // negotiated result encoding and, when raw bytes must survive the
        // round trip, puts the whole run into the byte↔U+00XX surrogate
        // view that `FormatCtx::finish` decodes again.
        let fmt_inner = self_.as_rstring_inner();
        let ctx = crate::executor::format::negotiate_format(&globals.store, fmt_inner, &arguments)?;
        let fmt_view = ctx.view_owned(fmt_inner)?;
        let format_str = vm.format_by_args(globals, &fmt_view, &arguments, ctx)?;
        Ok(ctx.finish(&format_str))
    })
}

///
/// ### String#=~
///
/// - self =~ other -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=3d=7e.html]
#[monoruby_builtin]
fn match_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let other = lfp.arg(0);
    // CRuby `String#=~` raises `TypeError` when the rhs is a String —
    // matching a string against a string is meaningless (and would
    // otherwise recurse via the `=~` dispatch below).
    if other.is_rstring().is_some() {
        return Err(MonorubyErr::typeerr("type mismatch: String given"));
    }
    // Fast path: rhs is a Regexp — run the match and return the
    // **character** index of the match start (CRuby returns a char
    // offset, not a byte offset, so multibyte subjects match CRuby).
    if other.is_regex().is_some() {
        let s = self_val.as_rstring_inner();
        mustnot_broken(&s)?;
        // Native byte match for non-UTF-8 subjects with an Onigmo codec
        // (see `String#match`); the result is the character index of the
        // match start.
        if s.code_range() != CodeRange::SevenBit
            && let Some(native_enc) = RegexpInner::onigmo_encoding_for(s.encoding())
        {
            let regex = other.coerce_to_regexp_or_string(vm, globals)?;
            super::regexp::check_match_encoding(&globals.store, &regex, &s)?;
            let res = match regex.captures_bytes_from_pos(
                s.as_bytes(),
                self_val,
                native_enc,
                0,
                vm,
                MatchOrigin::Regexp(regex.as_val()),
            )? {
                Some(captures) => {
                    let start = captures.pos(0).map_or(0, |(b, _)| b);
                    Value::integer(super::regexp::char_index_of_byte(s, start) as i64)
                }
                None => Value::nil(),
            };
            return Ok(res);
        }
        let regex = &other.coerce_to_regexp_or_string(vm, globals)?;
        // Ahead of the view split below, not inside its native branch: a
        // subject whose encoding is UTF-8's bytes under another name
        // (`UTF8-MAC`) reads through the `&str` path, and CRuby refuses a
        // UTF-8 regexp against it all the same (#1562).
        super::regexp::check_match_encoding(&globals.store, regex, &s)?;
        let given = s.regex_view()?;
        let given: &str = &given;
        // Enable zero-copy $~ haystack snapshots (CoW), which also
        // propagate the subject's encoding to $&/$`/$'/$1..$N.
        vm.set_match_haystack(self_val);
        let res = match regex.find_one(vm, given, MatchOrigin::Regexp(other))? {
            Some(r) => {
                let char_idx = given
                    .get(..r.start)
                    .map(|p| p.chars().count())
                    .unwrap_or(r.start);
                Value::integer(char_idx as i64)
            }
            None => Value::nil(),
        };
        return Ok(res);
    }
    // CRuby: when rhs is neither Regexp nor String, dispatch to
    // `rhs =~ self` so a user-defined `=~` (e.g. on a Mock) is
    // honoured — `to_str` is not tried for `=~` at all. It is an
    // ordinary call (`rb_funcall(y, idEqTilde, 1, x)`): an operand
    // without `=~` is a NoMethodError, or its `method_missing`'s say.
    vm.invoke_method_inner(globals, IdentId::_MATCH, other, &[self_val], None, None)
}

///
/// Convert `i` to the position of the char in the string with `len` chars.
///
/// Return None if `i` is out of range.
///
fn conv_index(i: i64, len: usize) -> Option<usize> {
    if i >= 0 {
        if i <= len as i64 {
            Some(i as usize)
        } else {
            None
        }
    } else {
        match len as i64 + i {
            n if n < 0 => None,
            n => Some(n as usize),
        }
    }
}

fn get_range(s: &str, index: usize, len: usize) -> std::ops::Range<usize> {
    let mut iter = s.char_indices().skip(index).peekable();
    let start = iter.peek().map(|(i, _)| *i).unwrap_or(s.len());
    let end = iter.nth(len).map(|(i, _)| i).unwrap_or(s.len());
    start..end
}

///
/// ### String#[]
///
/// - self[nth] -> String | nil
/// - self[nth, len] -> String | nil
/// [NOT SUPPORTED] - self[substr] -> String | nil
/// - self[regexp, nth = 0] -> String
/// [NOT SUPPORTED] - self[regexp, nth = 0] -> String
/// - self[range] -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=5b=5d.html]
#[monoruby_builtin]
fn index(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let lhs = self_.as_rstring_inner();
    let enc = lhs.encoding();
    if let Some(i) = lfp.arg(0).try_fixnum() {
        // The length is converted before the receiver is read
        // (`rb_str_aref_m`: both `NUM2LONG`s, then `rb_str_substr`): its
        // `to_int` may change the receiver.
        let len = match lfp.try_arg(1) {
            Some(arg1) => Some(arg1.num2long(vm, globals)?),
            None => None,
        };
        let index = match lhs.conv_char_index(i) {
            Some(i) => i,
            None => return Ok(Value::nil()),
        };
        if let Some(len) = len {
            let len = match len {
                0 => return Ok(string_substring(self_, 0, 0)),
                i if i < 0 => return Ok(Value::nil()),
                i => i as usize,
            };
            let r = lhs.get_range(index, len);
            // Zero-copy shared substring (CoW) for long enough slices.
            Ok(string_substring(self_, r.start, r.end))
        } else {
            let r = lhs.get_range(index, 1);
            if !r.is_empty() {
                Ok(string_substring(self_, r.start, r.end))
            } else {
                Ok(Value::nil())
            }
        }
    } else if let Some(info) = lfp.arg(0).is_range() {
        // CRuby rejects `str[range, length]` — the length form only
        // pairs with an integer / Regexp first argument.
        if lfp.try_arg(1).is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                globals,
                lfp.arg(0),
                INTEGER_CLASS,
            ));
        }
        // Resolve the Range following CRuby's `rb_range_beg_len`: normalize a
        // negative begin/end against the length *first*, then fold
        // `exclude_end` into an exclusive upper bound. Doing the exclusive
        // adjustment before negative-index resolution is what previously made
        // `"abc"[0...0]` wrap the end to -1 and return the whole string.
        // `char_length` is O(1) for ASCII-only strings (cached SevenBit).
        let char_length = lhs.char_length() as i64;
        let mut beg = if info.start().is_nil() {
            0
        } else {
            info.start().num2long(vm, globals)?
        };
        if beg < 0 {
            beg += char_length;
        }
        // A begin past the end is out of range (nil); begin == length yields "".
        if beg < 0 || beg > char_length {
            return Ok(Value::nil());
        }
        let end_excl = if info.end().is_nil() {
            char_length
        } else {
            let mut end = info.end().num2long(vm, globals)?;
            if end < 0 {
                end += char_length;
            }
            if !info.exclude_end() {
                end += 1;
            }
            end
        };
        let len = (end_excl - beg).max(0) as usize;
        let r = lhs.get_range(beg as usize, len);
        // Zero-copy shared substring (CoW) for long enough slices.
        Ok(string_substring(self_, r.start, r.end))
    } else if let Some(re) = lfp.arg(0).is_regex() {
        // Second arg may be an Integer (group number) or a String/Symbol
        // (named capture group).
        if let Some(arg1) = lfp.try_arg(1) {
            if let Some(name) = arg1.is_rstring_inner() {
                let name = name.as_bytes().to_vec();
                return string_match_named(vm, globals, self_, lhs, &re, &name);
            }
            if let Some(sym) = arg1.try_symbol() {
                let name = sym.with_ident_name(|name, _| name.as_bytes().to_vec());
                return string_match_named(vm, globals, self_, lhs, &re, &name);
            }
            let nth = arg1.num2long(vm, globals)?;
            string_match_index(vm, globals, self_, lhs, &re, nth)
        } else {
            string_match_index(vm, globals, self_, lhs, &re, 0)
        }
    } else if let Some(needle) = lfp.arg(0).is_rstring_inner() {
        // `str[other_str, len]` is intentionally unsupported by CRuby.
        if lfp.try_arg(1).is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                globals,
                lfp.arg(0),
                INTEGER_CLASS,
            ));
        }
        check_pattern_encoding_compat(&self_.as_rstring_inner(), lfp.arg(0), globals)?;
        // String argument: return a copy of the matched substring
        // tagged with the *argument's* encoding, matching CRuby
        // (`"abc".force_encoding("US-ASCII")["bc".force_encoding("BINARY")]`
        // returns a BINARY string). Byte search suffices — the views
        // keep 8-bit needles byte-aligned with 8-bit haystacks.
        // The search aligns to the receiver's characters: a Shift_JIS
        // trail byte is not the ASCII character it looks like (#1458).
        if char_aligned_search_fwd(&lhs, &needle, 0).is_some() {
            Ok(Value::string_from_inner(RStringInner::from_encoding(
                needle.as_bytes(),
                needle.encoding(),
            )))
        } else {
            Ok(Value::nil())
        }
    } else {
        // Try to_int coercion first, then to_str
        let arg0 = lfp.arg(0);
        // No `#to_str` fallback: CRuby's `rb_str_aref` only takes an
        // Integer, a Range, a Regexp or a String that already *is* one,
        // and anything else is read by `NUM2LONG` (pinned by ruby/spec's
        // "doesn't call to_str on its argument") — `to_int` through
        // `rb_check_funcall`, a mismatch TypeError for one that answers
        // a non-Integer, a RangeError for a Bignum, and a message of
        // its own for nil.
        let i = arg0.num2long(vm, globals)?;
        let len = match lfp.try_arg(1) {
            Some(arg1) => Some(arg1.num2long(vm, globals)?),
            None => None,
        };
        let index = match lhs.conv_char_index(i) {
            Some(i) => i,
            None => return Ok(Value::nil()),
        };
        if let Some(len) = len {
            let len = match len {
                0 => return Ok(string_substring(self_, 0, 0)),
                i if i < 0 => return Ok(Value::nil()),
                i => i as usize,
            };
            let r = lhs.get_range(index, len);
            Ok(Value::string_from_inner(RStringInner::from_encoding(
                &lhs[r], enc,
            )))
        } else {
            let r = lhs.get_range(index, 1);
            if !r.is_empty() {
                Ok(Value::string_from_inner(RStringInner::from_encoding(
                    &lhs[r], enc,
                )))
            } else {
                Ok(Value::nil())
            }
        }
    }
}

/// Build a match/capture result string: a direct byte copy tagged
/// `enc`, or — when the haystack ran through `regex_view`'s
/// surrogate space (`mapped`) — the decoded bytes.
/// The subject a slicing / searching operation walks for the receiver
/// `inner` (the String `self_val`) with the Regexp `re`: its raw bytes
/// under Onigmo's codec when it is a byte-oriented string with 8-bit
/// content and has one (#1377), else its `regex_view`, borrowed into
/// `view`.
fn slice_subject<'a>(
    globals: &Globals,
    inner: &'a RStringInner,
    re: &RegexpInner,
    regexp_pattern: bool,
    view: &'a mut Option<std::borrow::Cow<'a, str>>,
) -> Result<Subject<'a>> {
    // A Regexp pattern walks characters, so CRuby refuses a receiver
    // that is broken under its own encoding — including the native-bytes
    // path below, which Onigmo would otherwise walk happily.
    if regexp_pattern {
        mustnot_broken(inner)?;
    }
    if let Some(subject) = re.native_subject(inner, &globals.store, regexp_pattern)? {
        return Ok(subject);
    }
    let text: &'a str = view.insert(inner.regex_view()?);
    Ok(Subject::of(text, inner))
}

/// Shared body of `String#partition` / `String#rpartition`.
///
/// Only the Regexp separator runs here. CRuby's `rb_str_partition` is C,
/// so the `$~` its search sets lands on the *caller's* frame; a Ruby
/// `partition` calling `match` would set its own frame's instead, which
/// is why this arm is native. Everything else (a String, or an object
/// with `to_str`) is `builtins/string.rb`'s `__partition_str` /
/// `__rpartition_str`, which touch no backref — as CRuby's String arm
/// does not either.
fn partition_main(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    from_end: bool,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let sep = lfp.arg(0);
    let Some(re) = sep.is_regex() else {
        // CRuby's `get_pat_quoted` names the *Regexp* it wanted, where a
        // bare `StringValue` would say "no implicit conversion".
        // Any String, whatever its encoding says about its bytes — a
        // Shift_JIS or broken separator is still a String separator.
        let sep = sep.coerce_to_pattern_string(vm, globals)?;
        let name = if from_end {
            IdentId::get_id("__rpartition_str")
        } else {
            IdentId::get_id("__partition_str")
        };
        return vm.invoke_method_inner(globals, name, self_val, &[sep], None, None);
    };
    let inner = self_val.as_rstring_inner();
    super::regexp::check_match_encoding(&globals.store, &re, &inner)?;
    // Enable zero-copy `$~` haystack snapshots (CoW).
    vm.set_match_haystack(self_val);
    let mut view = None;
    let subject = slice_subject(globals, inner, &re, true, &mut view)?;
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    // `rpartition` wants the match with the greatest begin, which the
    // forward walk finds by restarting one character past each hit.
    let mut found: Option<Spans> = None;
    let mut pos = 0;
    loop {
        if !re.find_spans(&subject, pos, &mut region)? {
            break;
        }
        let spans = spans_of(&region);
        let (start, _) = spans[0].unwrap();
        found = Some(spans);
        if !from_end {
            break;
        }
        pos = subject.next_char_boundary(start);
        if pos > subject.len() {
            break;
        }
    }
    let Some(spans) = found else {
        vm.clear_capture_special_variables();
        let whole = subject.chunk(None, 0..subject.len());
        let empty = || Value::string_from_inner(RStringInner::from_encoding(b"", inner.encoding()));
        return Ok(Value::array_from_vec(if from_end {
            vec![empty(), empty(), whole]
        } else {
            vec![whole, empty(), empty()]
        }));
    };
    save_spans(vm, &subject, &spans, self_val, MatchOrigin::Regexp(sep));
    let (start, end) = spans[0].unwrap();
    Ok(Value::array_from_vec(vec![
        subject.chunk(None, 0..start),
        subject.chunk(None, start..end),
        subject.chunk(None, end..subject.len()),
    ]))
}

///
/// ### String#partition
///
/// - partition(sep) -> [String, String, String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/partition.html]
#[monoruby_builtin]
fn partition(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    partition_main(vm, globals, lfp, false)
}

///
/// ### String#rpartition
///
/// - rpartition(sep) -> [String, String, String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/rpartition.html]
#[monoruby_builtin]
fn rpartition(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    partition_main(vm, globals, lfp, true)
}

fn string_match_index(
    vm: &mut Executor,
    globals: &Globals,
    self_val: Value,
    s: &RStringInner,
    re: &Regexp,
    nth: i64,
) -> Result<Value> {
    let mut view = None;
    let subject = slice_subject(globals, s, re, true, &mut view)?;
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    if !re.find_spans(&subject, 0, &mut region)? {
        vm.clear_capture_special_variables();
        return Ok(Value::nil());
    }
    let spans = spans_of(&region);
    save_spans(
        vm,
        &subject,
        &spans,
        self_val,
        MatchOrigin::Regexp(re.as_val()),
    );
    let len = spans.len() as i64;
    let nth = if nth >= 0 {
        nth as usize
    } else {
        match len + nth {
            i if i > 0 => i as usize,
            _ => return Ok(Value::nil()),
        }
    };
    match spans.get(nth).copied().flatten() {
        Some((start, end)) => Ok(subject.chunk(None, start..end)),
        None => Ok(Value::nil()),
    }
}

fn string_match_named(
    vm: &mut Executor,
    globals: &Globals,
    self_val: Value,
    s: &RStringInner,
    re: &Regexp,
    name: &[u8],
) -> Result<Value> {
    let members = re.get_group_members(name);
    if members.is_empty() {
        return Err(MonorubyErr::indexerr(format!(
            "undefined group name reference: {}",
            String::from_utf8_lossy(name)
        )));
    }
    let mut view = None;
    let subject = slice_subject(globals, s, re, true, &mut view)?;
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    if !re.find_spans(&subject, 0, &mut region)? {
        vm.clear_capture_special_variables();
        return Ok(Value::nil());
    }
    let spans = spans_of(&region);
    save_spans(
        vm,
        &subject,
        &spans,
        self_val,
        MatchOrigin::Regexp(re.as_val()),
    );
    // Pick the rightmost matched group sharing the name (matches CRuby).
    for &idx in members.iter().rev() {
        if let Some((start, end)) = spans.get(idx as usize).copied().flatten() {
            return Ok(subject.chunk(None, start..end));
        }
    }
    Ok(Value::nil())
}

/// Resolve a Range index for `String#[]=` against `char_len` in CRuby's
/// `rb_range_beg_len` order: a negative bound folds against the length
/// *first*, and only then does `exclude_end` trim one off the end.
/// Doing the exclusive adjustment first is what made `s[0...0] = ""`
/// wrap its end to the last character and wipe the receiver. Returns
/// `(begin, count)`, or `None` when the begin is out of range.
fn assign_range_beg_count(
    start_raw: Option<i64>,
    end_raw: Option<i64>,
    exclude_end: bool,
    char_len: usize,
) -> Option<(usize, usize)> {
    let len = char_len as i64;
    let mut beg = start_raw.unwrap_or(0);
    if beg < 0 {
        beg += len;
        if beg < 0 {
            return None;
        }
    }
    if beg > len {
        return None;
    }
    // An endless range runs to the very end, with no inclusive bump.
    let mut end = match end_raw {
        Some(e) => {
            let e = if e < 0 { e + len } else { e };
            if exclude_end { e } else { e + 1 }
        }
        None => len,
    };
    if end < beg {
        end = beg;
    }
    if end > len {
        end = len;
    }
    Some((beg as usize, (end - beg) as usize))
}

/// The two bounds of a Range as `Option<i64>`, with `nil` (a beginless or
/// endless bound) mapping to `None` and everything else going through
/// `to_int`. Paired with `assign_range_beg_count`.
fn range_bounds(
    vm: &mut Executor,
    globals: &mut Globals,
    info: &RangeInner,
) -> Result<(Option<i64>, Option<i64>)> {
    let start = match info.start().is_nil() {
        true => None,
        false => Some(info.start().num2long(vm, globals)?),
    };
    let end = match info.end().is_nil() {
        true => None,
        false => Some(info.end().num2long(vm, globals)?),
    };
    Ok((start, end))
}

/// CRuby's `RangeError` wording for an out-of-range `String#[]=` index.
fn assign_range_error(
    start_raw: Option<i64>,
    end_raw: Option<i64>,
    exclude_end: bool,
) -> MonorubyErr {
    let beg = start_raw.map(|v| v.to_string()).unwrap_or_default();
    let fin = end_raw.map(|v| v.to_string()).unwrap_or_default();
    let dots = if exclude_end { "..." } else { ".." };
    MonorubyErr::rangeerr(format!("{beg}{dots}{fin} out of range"))
}

///
/// ### String#[]=
///
/// - self[nth] = val
/// - self[nth, len] = val
/// - self[substr] = val
/// - self[regexp, nth] = val
/// - self[regexp] = val
/// - self[range] = val
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=5b=5d=3d.html]
#[monoruby_builtin]
fn index_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    // The replacement String's encoding must be compatible with the
    // receiver before any of the index-resolution work runs. CRuby
    // raises `Encoding::CompatibilityError` here, ahead of the
    // index/range/regex match-or-error.
    let replacement_val = if lfp.try_arg(2).is_some() {
        lfp.arg(2)
    } else {
        lfp.arg(1)
    };
    check_replacement_encoding_compat(globals, lfp.self_val(), replacement_val)?;
    let arg0_val = lfp.arg(0);
    let arg1_opt = lfp.try_arg(2).map(|_| lfp.arg(1));
    let arg_val = if arg1_opt.is_some() {
        lfp.arg(2)
    } else {
        lfp.arg(1)
    };

    if let Some(re) = arg0_val.is_regex() {
        // s[/regex/] = val  /  s[/regex/, nth] = val.
        // CRuby checks the match (and the optional capture index) *before*
        // calling `to_str` on the replacement; spec exercises this with a
        // mock that should not receive `to_str` when the match fails.
        let (start, end) = locate_regex_match(vm, &re, &lfp.self_val(), arg1_opt, globals)?;
        let subst = replacement_string(vm, globals, arg_val)?;
        replace_byte_range(
            globals,
            lfp.self_val(),
            start,
            end,
            subst.as_rstring_inner(),
        )?;
        return Ok(arg_val);
    }

    if let Some(needle) = arg0_val.is_rstring_inner() {
        // s["needle"] = val. With a length the first argument is an
        // index (`NUM2LONG`), which a String is not.
        if arg1_opt.is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                globals,
                arg0_val,
                INTEGER_CLASS,
            ));
        }
        // `rb_str_index`: the two encodings are negotiated, then a byte
        // search aligned to the receiver's characters — whatever the
        // receiver's encoding, and whether or not either side is UTF-8
        // (a receiver with 8-bit content in any other encoding used to
        // raise "invalid byte sequence in UTF-8", #1959). The match is
        // looked for before the replacement is converted, as
        // `rb_str_aset` does.
        let self_ = lfp.self_val();
        check_pattern_encoding_compat(self_.as_rstring_inner(), arg0_val, globals)?;
        let needle_len = needle.len();
        let Some(pos) = char_aligned_search_fwd(self_.as_rstring_inner(), needle, 0) else {
            return Err(MonorubyErr::indexerr("string not matched"));
        };
        let subst = replacement_string(vm, globals, arg_val)?;
        // The conversion may have run a `to_str` that shrank the
        // receiver under the match (`rb_str_update_1`'s own check).
        let len = lfp.self_val().as_rstring_inner().len();
        if pos > len {
            return Err(MonorubyErr::indexerr(format!("index {pos} out of string")));
        }
        replace_byte_range(
            globals,
            lfp.self_val(),
            pos,
            (pos + needle_len).min(len),
            subst.as_rstring_inner(),
        )?;
        return Ok(arg_val);
    }

    // Where the replacement goes is settled before the replacement is
    // converted, in CRuby's order: `rb_str_aset` converts the index with
    // `NUM2LONG`, and `rb_str_update` checks the length before its
    // `StringValue`. Those conversions run `to_int`, and no Ruby may run
    // once the replacement is in hand: a String that `to_str` answered is
    // referenced from nowhere else, so a collection would free the bytes
    // about to be spliced in.
    enum Target {
        /// `s[idx] = val` / `s[idx, len] = val`, the length checked.
        Index(i64, Option<usize>),
        /// `s[range] = val`: the converted bounds and `exclude_end`.
        Range(Option<i64>, Option<i64>, bool),
    }
    let target = if let Some(info) = arg0_val.is_range() {
        let start_raw = match info.start().is_nil() {
            true => None,
            false => Some(info.start().num2long(vm, globals)?),
        };
        let end_raw = match info.end().is_nil() {
            true => None,
            false => Some(info.end().num2long(vm, globals)?),
        };
        Target::Range(start_raw, end_raw, info.exclude_end())
    } else {
        let idx = match arg0_val.try_fixnum() {
            Some(idx) => idx,
            None => arg0_val.num2long(vm, globals)?,
        };
        let len = match arg1_opt {
            Some(a1) => match a1.num2long(vm, globals)? {
                len if len < 0 => {
                    return Err(MonorubyErr::indexerr(format!("negative length {len}")));
                }
                len => Some(len as usize),
            },
            None => None,
        };
        Target::Index(idx, len)
    };

    let subst_val = replacement_string(vm, globals, arg_val)?;
    let subst_inner = subst_val.as_rstring_inner();
    let self_ = lfp.self_val();
    // The `&str` path below rebuilds the receiver as a Rust String and
    // splices a `&str` into it, so it can only serve a receiver and a
    // replacement that are both really UTF-8. Anything else takes the
    // byte route, where `get_range` walks the declared encoding and
    // `bytesplice_with` settles the result's encoding and code range.
    //
    // The two sides are judged differently. The receiver keeps its
    // encoding, and the `&str` path would rebuild it as UTF-8, so an
    // ASCII-only EUC-JP receiver has to stay on the byte route as much as
    // a multibyte one: its declared encoding decides. The replacement
    // only has to survive the trip through a `&str`, which ASCII-only
    // bytes do whatever their encoding, and which broken UTF-8 does not:
    // encoding alone cannot say, since ASCII-8BIT is `valid_encoding?`
    // whatever its bytes while UTF-8 may be broken. A UTF-8 receiver
    // holding broken bytes is no more rebuildable as a Rust String than a
    // EUC-JP one, so its code range is asked as well.
    let recv_inner = self_.as_rstring_inner();
    let recv_is_utf8 = recv_inner.encoding().is_utf8_compatible() && recv_inner.is_valid_encoding();
    let subst_is_utf8 = subst_inner.is_ascii_only()
        || (subst_inner.encoding().is_utf8_compatible() && subst_inner.is_valid_encoding());
    if !recv_is_utf8 || !subst_is_utf8 {
        let inner = self_.as_rstring_inner();
        let char_len = inner.char_length();
        let (start, len) = match target {
            Target::Index(idx, len) => {
                let start = if idx == char_len as i64 {
                    char_len
                } else {
                    match conv_index(idx, char_len) {
                        Some(i) => i,
                        None => return Err(index_out_of_string(idx)),
                    }
                };
                let len = match len {
                    Some(len) => len,
                    None if start == char_len => 0,
                    None => 1,
                };
                (start, len)
            }
            Target::Range(start_raw, end_raw, exclude_end) => {
                match assign_range_beg_count(start_raw, end_raw, exclude_end, char_len) {
                    Some(v) => v,
                    None => return Err(assign_range_error(start_raw, end_raw, exclude_end)),
                }
            }
        };
        let r = inner.get_range(start, len);
        replace_byte_range(globals, self_, r.start, r.end, subst_inner)?;
        return Ok(arg_val);
    }
    let subst = subst_inner.to_str()?;
    // The result's encoding is the one `rb_enc_check` negotiated — the
    // receiver's own for a 7-bit replacement — not UTF-8 because the
    // splice ran on a UTF-8 view.
    let result_enc = recv_inner
        .compatible_encoding(subst_inner)
        .unwrap_or_else(|| recv_inner.encoding());
    let mut lhs = self_.expect_string(globals)?;
    let len = lhs.chars().count();
    match target {
        Target::Index(idx, len_arg) => {
            index_assign_by_int(&mut lhs, idx, len_arg, &subst, len)?;
        }
        Target::Range(start_raw, end_raw, exclude_end) => {
            let char_len = len;
            // CRuby: a positive Range begin past `length` raises, but
            // begin == length is allowed (appends).
            let (start_char, count) =
                match assign_range_beg_count(start_raw, end_raw, exclude_end, char_len) {
                    Some(v) => v,
                    None => return Err(assign_range_error(start_raw, end_raw, exclude_end)),
                };
            let byte_start = lhs
                .char_indices()
                .nth(start_char)
                .map(|(i, _)| i)
                .unwrap_or(lhs.len());
            let byte_end = if count == 0 {
                byte_start
            } else {
                lhs.char_indices()
                    .nth(start_char + count)
                    .map(|(i, _)| i)
                    .unwrap_or(lhs.len())
            };
            lhs.replace_range(byte_start..byte_end, &subst);
        }
    }
    *lfp.self_val().as_rstring_inner_mut() =
        RStringInner::from_encoding_scanned(lhs.as_bytes(), result_enc);
    Ok(arg_val)
}

/// CRuby's `rb_str_update_1` IndexError for an Integer index outside
/// the receiver.
fn index_out_of_string(idx: i64) -> MonorubyErr {
    MonorubyErr::indexerr(format!("index {idx} out of string"))
}

/// Integer-index assignment (`s[idx] = val` / `s[idx, len] = val`), the
/// length already converted and checked not to be negative.
/// Allows the special case `""[0] = "..."` and `s[length] = "..."`
/// (append) per CRuby.
fn index_assign_by_int(
    lhs: &mut String,
    idx: i64,
    len_arg: Option<usize>,
    subst: &str,
    char_len: usize,
) -> Result<()> {
    let start = if idx == char_len as i64 {
        // Append at end.
        char_len
    } else {
        match conv_index(idx, char_len) {
            Some(i) => i,
            None => return Err(index_out_of_string(idx)),
        }
    };
    let byte_start = lhs
        .char_indices()
        .nth(start)
        .map(|(i, _)| i)
        .unwrap_or(lhs.len());
    let len = match len_arg {
        Some(len) => len,
        // Single-arg form with index == length: append (length 0).
        None if start == char_len => 0,
        None => 1,
    };
    let byte_end = lhs
        .char_indices()
        .nth(start + len)
        .map(|(i, _)| i)
        .unwrap_or(lhs.len());
    lhs.replace_range(byte_start..byte_end, subst);
    Ok(())
}

/// Locate the byte range to replace for `s[/regex/] = val` /
/// `s[/regex/, nth] = val`. Resolves the optional `nth` capture
/// argument (Integer or `to_int`-coercible; can be negative). Raises
/// `IndexError` if the regex doesn't match or the requested capture
/// isn't available, *before* the replacement string is applied.
fn locate_regex_match(
    vm: &mut Executor,
    re: &Regexp,
    self_val: &Value,
    nth_arg: Option<Value>,
    globals: &mut Globals,
) -> Result<(usize, usize)> {
    let inner = self_val.as_rstring_inner();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(*self_val);
    // A byte-oriented receiver with 8-bit content is walked on its raw
    // bytes (#1377); anything else must be valid UTF-8, as before.
    let text;
    let subject = match re.native_subject(inner, &globals.store, true)? {
        Some(subject) => subject,
        None => {
            text = inner.check_utf8()?;
            Subject::text(text, inner.encoding(), false)
        }
    };
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    if !re.find_spans(&subject, 0, &mut region)? {
        vm.clear_capture_special_variables();
        return Err(MonorubyErr::indexerr("regexp not matched"));
    }
    let spans = spans_of(&region);
    save_spans(
        vm,
        &subject,
        &spans,
        *self_val,
        MatchOrigin::Regexp(re.as_val()),
    );
    let total = spans.len();
    let n = match nth_arg {
        Some(nth) => nth.num2long(vm, globals)?,
        None => 0,
    };
    let out_of_regexp = || MonorubyErr::indexerr(format!("index {n} out of regexp"));
    let idx = if n < 0 {
        // Negative indexing counts from the end of the capture
        // groups (group 0 being the full match is *not* a valid
        // target this way — CRuby raises `IndexError` for
        // `s[/a(b)/, -2]` because -2 would resolve to group 0).
        let resolved = total as i64 + n;
        if resolved < 1 {
            return Err(out_of_regexp());
        }
        resolved as usize
    } else {
        n as usize
    };
    if idx >= total {
        return Err(out_of_regexp());
    }
    match spans[idx] {
        Some(span) => Ok(span),
        None => Err(MonorubyErr::indexerr("regexp group not matched")),
    }
}

fn replace_byte_range(
    globals: &Globals,
    mut self_val: Value,
    start: usize,
    end: usize,
    subst: &RStringInner,
) -> Result<()> {
    let inner = self_val.as_rstring_inner_mut();
    inner.bytesplice_with(start, end - start, subst, &globals.store)
}

/// The replacement of `s[...] = val`, as a Ruby string, so that its bytes
/// survive: a Rust `String` cannot hold a byte >= 0x80 outside UTF-8, and
/// `coerce_to_string` renders such a byte as the four characters of the
/// text `\xFF`, which would then be spliced in literally.
fn replacement_string(vm: &mut Executor, globals: &mut Globals, val: Value) -> Result<Value> {
    // `is_str` demands valid UTF-8, which is exactly what a binary
    // replacement is not; `is_rstring_inner` accepts any Ruby string.
    if val.is_rstring_inner().is_some() {
        return Ok(val);
    }
    // Run `to_str` here rather than leaving it to `coerce_to_string`, so
    // that a binary string handed back by it keeps its bytes too — and
    // exactly once: falling through to `coerce_to_string` on a
    // non-String answer called it a second time.
    match crate::value::coerce::check_funcall(vm, globals, val, IdentId::TO_STR)? {
        Some(converted) if converted.is_rstring_inner().is_some() => Ok(converted),
        Some(converted) => Err(MonorubyErr::cant_convert_error(
            &globals.store,
            val,
            converted,
            "String",
            IdentId::TO_STR,
        )),
        None => Err(MonorubyErr::no_implicit_conversion(
            globals,
            val,
            STRING_CLASS,
        )),
    }
}

///
/// Get the successor of `self_`.
///
/// https://hackmd.io/@zuby/BklVXzZ6w
///
pub fn str_next(self_: &str) -> String {
    use unicode_general_category::{GeneralCategory, get_general_category};
    #[derive(Clone, Copy)]
    struct Char(char);

    impl Char {
        fn from(ch: char) -> Self {
            Char(ch)
        }

        fn category(&self) -> Category {
            use GeneralCategory::*;
            match get_general_category(self.0) {
                DecimalNumber => Category::Digit,
                EnclosingMark | SpacingMark | NonspacingMark | LetterNumber | OtherLetter
                | ModifierLetter | LowercaseLetter | UppercaseLetter | TitlecaseLetter => {
                    Category::Alpha
                }
                _ => Category::Other,
            }
        }

        fn is_alnum(&self) -> bool {
            self.category() != Category::Other
        }

        fn is_digit(&self) -> bool {
            self.category() == Category::Digit
        }

        fn is_alpha(&self) -> bool {
            self.category() == Category::Alpha
        }

        fn succ(&self) -> Self {
            Self(std::char::from_u32(self.0 as u32 + 1).expect("Error occured in succ_char()"))
        }

        fn pred(&self) -> Self {
            Self(std::char::from_u32(self.0 as u32 - 1).expect("Error occured in succ_char()"))
        }

        fn succ_char(&self) -> (Self, bool) {
            let cat = self.category();
            let mut next = self.succ();
            if cat == next.category() {
                return (next, false);
            } else {
                next = next.succ();
                if cat == next.category() {
                    return (next, false);
                }
            }
            next = *self;
            while next.category() == cat {
                next = next.pred();
            }
            (next.succ(), true)
        }
    }

    #[derive(PartialEq, Eq)]
    enum Category {
        Alpha,
        Digit,
        Other,
    }

    #[derive(PartialEq)]
    enum Type {
        Alpha,
        Digit,
        NotDetermined,
    }

    if self_.is_empty() {
        return "".to_string();
    }
    let chars = self_.chars().map(Char::from);
    let mut buf = vec![];
    let mut carry_flag = true;
    let mut finish_flag = false;
    let mut last_alnum = 0;
    if self_.chars().map(Char::from).all(|c| !c.is_alnum()) {
        // non-alnum mode
        for c in chars.rev() {
            if carry_flag {
                buf.push(c.succ());
                carry_flag = false;
            } else {
                buf.push(c);
            }
        }
        return buf.iter().rev().map(|c| c.0).collect::<String>();
    }
    let mut pad_flag = false;
    let mut state = Type::NotDetermined;
    for c in chars.rev() {
        if finish_flag || !carry_flag {
            buf.push(c);
            continue;
        }
        if !c.is_alnum() {
            pad_flag = true;
            buf.push(c);
            continue;
        }
        if pad_flag {
            if c.is_digit() && state == Type::Alpha || c.is_alpha() && state == Type::Digit {
                finish_flag = true;
                buf.push(c);
                continue;
            }
            pad_flag = false;
        } else {
            if c.is_alpha() {
                state = Type::Alpha
            } else if c.is_digit() {
                state = Type::Digit
            };
        }
        let (next, is_carry) = c.succ_char();
        if is_carry {
            last_alnum = buf.len();
        } else {
            carry_flag = false;
        }
        buf.push(next);
    }
    if carry_flag {
        let c = buf[last_alnum];
        if c.is_digit() {
            buf.insert(last_alnum + 1, c.succ_char().0);
        } else {
            buf.insert(last_alnum + 1, c);
        }
    }
    buf.iter().rev().map(|c| c.0).collect::<String>()
}

/// CRuby's `enum neighbor_char`: the outcome of stepping one character
/// to its successor within its own encoding.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Neighbor {
    /// The character has a successor of the same byte length.
    Found,
    /// The step wrapped around, so the carry goes to the character on
    /// the left (`z` → `a`, carry).
    Wrapped,
    /// These bytes are not a character in this encoding at all.
    NotChar,
}

/// `rb_enc_precise_mbclen` for the encodings `String#succ` walks
/// itself: the three with a `mbc_walker`, UTF-8, and the single-byte
/// encodings where every byte is its own character.
fn succ_precise_len(bytes: &[u8], pos: usize, enc: crate::value::Encoding) -> PreciseLen {
    crate::value::precise_mbclen(enc, bytes, pos)
}

/// The smallest byte sequence of exactly `len` bytes that is a
/// character in `enc` — what a character of that width wraps to, so
/// `"\u07FF".succ` is a carry in front of `"\u0080"` (the smallest
/// two-byte character) rather than in front of two NUL bytes.
///
/// Searched lead-first with backtracking: a two-byte lead cannot start
/// a three-byte character, and only trying to complete it says so.
fn min_char_bytes(enc: crate::value::Encoding, len: usize) -> Option<Vec<u8>> {
    if enc.unit_width() > 1 {
        // The smallest character of this width: U+0000, or U+10000 for
        // a UTF-16 surrogate pair.
        let cp = if len > enc.unit_width() { 0x10000 } else { 0 };
        return crate::value::rvalue::unicode_unit_encode(cp, enc);
    }
    fn fill(buf: &mut [u8], i: usize, enc: crate::value::Encoding) -> bool {
        if i == buf.len() {
            return matches!(succ_precise_len(buf, 0, enc), PreciseLen::Char(n) if n == buf.len());
        }
        if !matches!(succ_precise_len(&buf[..i], 0, enc), PreciseLen::NeedMore) {
            return false;
        }
        for b in 0..=u8::MAX {
            buf[i] = b;
            if fill(buf, i + 1, enc) {
                return true;
            }
        }
        false
    }
    let mut buf = vec![0u8; len];
    for b0 in 0..=u8::MAX {
        buf[0] = b0;
        if len == 1 {
            if matches!(succ_precise_len(&buf, 0, enc), PreciseLen::Char(1)) {
                return Some(buf);
            }
            continue;
        }
        if fill(&mut buf, 1, enc) {
            return Some(buf);
        }
    }
    None
}

/// CRuby's `enc_succ_char`: the next byte sequence of the same length
/// that is a character in `enc`, incrementing with `0xFF → 0x00` carry
/// and skipping every sequence in between that is not one (the next
/// Shift_JIS character after `0x7F` is `0xA1`, not `0x80`).
/// `enc_succ_char` / `enc_pred_char` for a wide-character encoding —
/// CRuby's "wchar, trivial case": step the code point, and the result
/// is the same character width or the step wrapped. A code point the
/// encoding cannot spell (a surrogate, past U+10FFFF in UTF-16) is no
/// character.
fn wide_step_char(p: &mut [u8], enc: crate::value::Encoding, delta: i64) -> Neighbor {
    let Some(cp) = crate::value::rvalue::unicode_unit_codepoint(p, enc) else {
        return Neighbor::NotChar;
    };
    let next = cp as i64 + delta;
    if next < 0 || next > u32::MAX as i64 {
        return Neighbor::NotChar;
    }
    let Some(bytes) = crate::value::rvalue::unicode_unit_encode(next as u32, enc) else {
        return Neighbor::NotChar;
    };
    if bytes.len() != p.len() {
        // Wrapped out of this width. CRuby's wchar case leaves the
        // character as it is; `str_succ` then carries the character
        // itself (see `enc_str_succ`).
        return Neighbor::Wrapped;
    }
    p.copy_from_slice(&bytes);
    match crate::value::rvalue::unicode_unit_precise_len(p, 0, enc) {
        PreciseLen::Char(n) if n == p.len() => Neighbor::Found,
        _ => Neighbor::NotChar,
    }
}

fn enc_succ_char(p: &mut [u8], enc: crate::value::Encoding) -> Neighbor {
    if enc.unit_width() > 1 {
        return wide_step_char(p, enc, 1);
    }
    let len = p.len();
    loop {
        let mut i = len as isize - 1;
        while i >= 0 && p[i as usize] == 0xff {
            p[i as usize] = 0;
            i -= 1;
        }
        if i < 0 {
            // Wrapped: the character becomes the smallest one of its own
            // byte length, so `"\u07FF".succ` is `"\x01\u0080"` — a
            // carry in front of the smallest two-byte character — and
            // not a pair of NUL bytes.
            if let Some(min) = min_char_bytes(enc, len) {
                p.copy_from_slice(&min);
            }
            return Neighbor::Wrapped;
        }
        p[i as usize] += 1;
        match succ_precise_len(p, 0, enc) {
            PreciseLen::Char(n) if n == len => return Neighbor::Found,
            PreciseLen::Char(n) => {
                // A shorter character than we started with: fill the
                // tail so the next round carries into it.
                for b in &mut p[n..] {
                    *b = 0xff;
                }
            }
            PreciseLen::Invalid if (i as usize) < len - 1 => {
                // Skip the whole dead row rather than one byte of it.
                let mut len2 = len - 1;
                while len2 > 0 {
                    if !matches!(succ_precise_len(&p[..len2], 0, enc), PreciseLen::Invalid) {
                        break;
                    }
                    len2 -= 1;
                }
                for b in &mut p[len2 + 1..] {
                    *b = 0xff;
                }
            }
            _ => {}
        }
    }
}

/// CRuby's `enc_pred_char`: [`enc_succ_char`] downwards.
fn enc_pred_char(p: &mut [u8], enc: crate::value::Encoding) -> Neighbor {
    if enc.unit_width() > 1 {
        return wide_step_char(p, enc, -1);
    }
    let len = p.len();
    loop {
        let mut i = len as isize - 1;
        while i >= 0 && p[i as usize] == 0 {
            p[i as usize] = 0xff;
            i -= 1;
        }
        if i < 0 {
            return Neighbor::Wrapped;
        }
        p[i as usize] -= 1;
        match succ_precise_len(p, 0, enc) {
            PreciseLen::Char(n) if n == len => return Neighbor::Found,
            PreciseLen::Char(n) => {
                for b in &mut p[n..] {
                    *b = 0;
                }
            }
            PreciseLen::Invalid if (i as usize) < len - 1 => {
                let mut len2 = len - 1;
                while len2 > 0 {
                    if !matches!(succ_precise_len(&p[..len2], 0, enc), PreciseLen::Invalid) {
                        break;
                    }
                    len2 -= 1;
                }
                for b in &mut p[len2 + 1..] {
                    *b = 0;
                }
            }
            _ => {}
        }
    }
}

/// Which high-half bytes Onigmo's ctype table marks ALPHA, one bit
/// per byte from `0x80` up, for every single-byte encoding that marks
/// any.
///
/// Onigmo carries a hand-written table per encoding, and it is not the
/// Unicode general category of the character the byte stands for: a
/// modifier letter is not ALPHA (Windows-1252's `0x88` is U+02C6, a
/// letter to Unicode and not to Onigmo), and a letter outside the
/// table's own script run is not either (Windows-1256's `0x8A` is an
/// Arabic letter, but the table's Arabic run is `0xC1..=0xDA`). Since
/// `#succ` steps *within* the class, deriving it from the category
/// stopped in the wrong place on 19 bytes across nine encodings
/// (#1488).
///
/// Read off CRuby byte by byte through `[[:alpha:]]`, which is the
/// same table. No single-byte encoding marks a high byte DIGIT — Thai
/// and Arabic-Indic digits included — so the mask is the whole answer.
/// An encoding that is not here marks none of them (the DOS code
/// pages, the Mac script encodings and Windows-1258).
const ONIGMO_HIGH_ALPHA: &[(&str, u128)] = &[
    ("ISO-8859-1", 0xff7fffffff7fffff0420040000000000),
    ("ISO-8859-2", 0x7f7fffffff7fffffde6ade6a00000000),
    ("ISO-8859-3", 0x7f7efff7ff7efff79e629e4200000000),
    ("ISO-8859-4", 0x7f7fffffff7ffffffe6a5e6e00000000),
    ("ISO-8859-5", 0xdffeffffffffffffffffdffe00000000),
    ("ISO-8859-6", 0x0007ffff07fffffe0000000000000000),
    ("ISO-8859-7", 0x7ffffffffffbffffd740000000000000),
    ("ISO-8859-8", 0x07ffffff000000000020000000000000),
    ("ISO-8859-9", 0xff7fffffff7fffff0420040000000000),
    ("ISO-8859-10", 0xffffffffffffffffdf7edf7e00000000),
    ("ISO-8859-11", 0x0fffffff87fffffffffffffe00000000),
    ("ISO-8859-13", 0x7f7fffffff7fffff8520850000000000),
    ("ISO-8859-14", 0xffffffffffffffffffbf9d7600000000),
    ("ISO-8859-15", 0xff7fffffff7fffff7530054000000000),
    ("ISO-8859-16", 0xfffffffffffffffff71cd54e00000000),
    ("Windows-1250", 0x7f7fffffff7fffffd6288428f400f400),
    ("Windows-1251", 0xfffffffffffffffff53c852ef401f40b),
    ("Windows-1252", 0xff7fffffff7fffff04200400d4005400),
    ("Windows-1253", 0x7ffffffffffbffffd760000400000000),
    ("Windows-1254", 0xff7fffffff7fffff0420040094001400),
    ("Windows-1255", 0x07ffffff000000000020000000000000),
    ("Windows-1256", 0x0007ffff07fffffe0000000000000000),
    ("Windows-1257", 0x7f7fffffff7fffff8520850000000000),
    ("KOI8-R", 0xffffffffffffffff0008000800000000),
    ("KOI8-U", 0xffffffffffffffff20d820d800000000),
    ("TIS-620", 0x0fffffff87fffffffffffffe00000000),
];

/// The bits of [`ONIGMO_HIGH_ALPHA`] for `enc`, or zero.
fn onigmo_high_alpha(enc: crate::value::Encoding) -> u128 {
    let name = enc.name();
    ONIGMO_HIGH_ALPHA
        .iter()
        .find(|(n, _)| *n == name)
        .map_or(0, |(_, m)| *m)
}

/// The alphanumeric class of one character — `Some(true)` for a digit,
/// `Some(false)` for a letter, `None` for neither — as Onigmo's ctype
/// tables have it for the receiver's encoding.
///
/// ASCII is ASCII everywhere. Above that the encodings disagree, and
/// `#succ` shows the disagreement: a UTF-8 receiver uses the Unicode
/// properties (`"Zあ".succ` steps `あ`, since it is a letter there),
/// EUC-JP and Shift_JIS count no multi-byte character as one
/// (`"Z\xA4\xA2".succ` wraps the `Z` instead), Emacs-Mule counts all
/// of them, and the single-byte encodings split per
/// [`high_half_has_letters`].
fn succ_alnum_class(p: &[u8], enc: crate::value::Encoding) -> Option<bool> {
    use crate::value::Encoding as E;
    if enc.unit_width() > 1 {
        // A wide character is classified by its code point, as a UTF-8
        // one is.
        return crate::value::rvalue::unicode_unit_codepoint(p, enc)
            .and_then(char::from_u32)
            .and_then(unicode_alnum_class);
    }
    if p.len() != 1 {
        if matches!(enc, E::Utf8(_)) {
            let c = std::str::from_utf8(p).ok()?.chars().next()?;
            return unicode_alnum_class(c);
        }
        // Emacs-Mule is the one self-walked encoding whose multi-byte
        // characters Onigmo counts as letters.
        return (enc.name() == "Emacs-Mule").then_some(false);
    }
    match p[0] {
        b'0'..=b'9' => return Some(true),
        b'a'..=b'z' | b'A'..=b'Z' => return Some(false),
        b if b < 0x80 => return None,
        _ => {}
    }
    if matches!(enc, E::Utf8(_)) {
        // A lone byte above 0x7F is not a character in UTF-8.
        return None;
    }
    // Onigmo's own table, not the Unicode category of the character the
    // byte stands for (#1488).
    let alpha = onigmo_high_alpha(enc) >> (p[0] - 0x80) & 1 == 1;
    return alpha.then_some(false);
}

/// [`succ_alnum_class`] for a character monoruby can name as a Unicode
/// scalar — the same category split `str_next` walks UTF-8 with.
fn unicode_alnum_class(c: char) -> Option<bool> {
    use unicode_general_category::{GeneralCategory::*, get_general_category};
    // Onigmo's Unicode ALPHA, as `#succ` shows it: letters, letter
    // numbers and the spacing combining marks (`"w\u0903".succ` steps
    // the mark), but not the non-spacing or enclosing ones
    // (`"w\u0359".succ` steps the `w`).
    match get_general_category(c) {
        DecimalNumber => Some(true),
        SpacingMark | LetterNumber | OtherLetter | ModifierLetter | LowercaseLetter
        | UppercaseLetter | TitlecaseLetter => Some(false),
        _ => None,
    }
}

/// CRuby's `enc_succ_alnum_char`: step a digit or a letter to the next
/// one *of the same class*, wrapping to the bottom of the class (and
/// reporting the carry) when it runs off the top. `carry` is filled
/// with what the caller must insert on a wrap: the class's first
/// character, `1` rather than `0` for digits (`"9".succ` is `"10"`).
fn enc_succ_alnum_char(p: &mut [u8], enc: crate::value::Encoding, carry: &mut Vec<u8>) -> Neighbor {
    let Some(is_digit) = succ_alnum_class(p, enc) else {
        return Neighbor::NotChar;
    };
    let save = p.to_vec();
    // CRuby allows one gap (U+03A2, the hole in the Greek capitals).
    for _ in 0..=1 {
        match enc_succ_char(p, enc) {
            Neighbor::Found if succ_alnum_class(p, enc) == Some(is_digit) => {
                return Neighbor::Found;
            }
            // Stepping off the top wraps within the byte width rather
            // than out of the class: the successor of the last two-byte
            // Emacs-Mule character is the first one, not a carry.
            Neighbor::Wrapped => {
                if succ_alnum_class(p, enc) == Some(is_digit) {
                    return Neighbor::Found;
                }
                break;
            }
            _ => {}
        }
    }
    p.copy_from_slice(&save);
    // Walk down to the bottom of the class: that is what the wrapped
    // character becomes, and what the carry is built from.
    let mut range = 1;
    loop {
        let save = p.to_vec();
        if enc_pred_char(p, enc) == Neighbor::Found && succ_alnum_class(p, enc) == Some(is_digit) {
            range += 1;
            continue;
        }
        p.copy_from_slice(&save);
        break;
    }
    if range == 1 {
        return Neighbor::NotChar;
    }
    carry.clear();
    carry.extend_from_slice(p);
    if is_digit {
        // The carried digit is `1`, not `0`.
        enc_succ_char(carry, enc);
    }
    Neighbor::Wrapped
}

/// CRuby's `str_succ`, over the receiver's own encoding.
///
/// The rule is: step the rightmost alphanumeric character within its
/// class, carrying left through the alphanumerics; with no alphanumeric
/// anywhere, step the rightmost *character*, carrying left the same
/// way. "Carrying" is where the encoding enters — a wrapped character
/// prepends the class's first one — and so is "character": a byte that
/// starts none is skipped rather than incremented, which is why
/// `"A\xFFB".succ` is `"A\xFFC"` and why the successor of EUC-JP's
/// `0x7F` carries rather than stepping into `0x80`.
///
/// Returns the new bytes. `iter_char_bytes`-style pieces are used for
/// the walk, so an ill-formed byte is its own piece and is passed over.
fn enc_str_succ(bytes: &[u8], enc: crate::value::Encoding) -> Vec<u8> {
    if bytes.is_empty() {
        return Vec::new();
    }
    // (offset, length, is_character) for each piece, left to right.
    let mut pieces: Vec<(usize, usize, bool)> = Vec::new();
    let mut pos = 0;
    while pos < bytes.len() {
        match succ_precise_len(bytes, pos, enc) {
            PreciseLen::Char(n) if n > 0 && pos + n <= bytes.len() => {
                pieces.push((pos, n, true));
                pos += n;
            }
            _ => {
                // What starts no character is passed over a code unit
                // at a time, so the walk stays unit-aligned in UTF-16 /
                // UTF-32 (as `rb_enc_prev_char` keeps it): a lone
                // surrogate is one two-byte piece, not two one-byte ones
                // that would put the next character off by a byte.
                let n = enc.unit_width().min(bytes.len() - pos);
                pieces.push((pos, n, false));
                pos += n;
            }
        }
    }
    let mut out = bytes.to_vec();
    let mut carry: Vec<u8> = vec![0x01];
    let mut carry_pos = 0;
    let mut carry_len = 1;
    let mut found_alnum = false;
    let mut last_alnum: Option<(usize, usize)> = None;
    let mut neighbor = Neighbor::Found;

    for &(off, len, is_char) in pieces.iter().rev() {
        // A digit run that ran off the top stops at the first letter to
        // its left, and the other way round: `"Az".succ` is `"Ba"`, not
        // `"Aaa"`.
        if neighbor == Neighbor::NotChar
            && let Some((la_off, la_len)) = last_alnum
        {
            // CRuby tests this one with the plain ASCII byte macros, not
            // with the encoding's ctype: a high-half letter is *not* a
            // letter here, which is why the digit's carry in
            // `"\xDF\xA19"` (ISO-8859-1) reaches the `\xDF` and steps
            // it instead of being inserted as a `1`.
            let ascii_class = |b: &[u8]| match b {
                [c] if c.is_ascii_digit() => Some(true),
                [c] if c.is_ascii_alphabetic() => Some(false),
                _ => None,
            };
            let left = ascii_class(&out[la_off..la_off + la_len]);
            let here = ascii_class(&out[off..off + len]);
            if let (Some(l), Some(h)) = (left, here)
                && l != h
            {
                carry_pos = la_off;
                carry_len = la_len;
                break;
            }
        }
        if !is_char {
            continue;
        }
        let mut buf = out[off..off + len].to_vec();
        neighbor = enc_succ_alnum_char(&mut buf, enc, &mut carry);
        match neighbor {
            Neighbor::NotChar => continue,
            Neighbor::Found => {
                out[off..off + len].copy_from_slice(&buf);
                return out;
            }
            Neighbor::Wrapped => {
                out[off..off + len].copy_from_slice(&buf);
                last_alnum = Some((off, len));
            }
        }
        found_alnum = true;
        carry_pos = off;
        carry_len = carry.len();
    }

    if !found_alnum {
        carry_pos = 0;
        for &(off, len, is_char) in pieces.iter().rev() {
            if !is_char {
                continue;
            }
            let mut buf = out[off..off + len].to_vec();
            match enc_succ_char(&mut buf, enc) {
                Neighbor::Found => {
                    out[off..off + len].copy_from_slice(&buf);
                    return out;
                }
                Neighbor::Wrapped => out[off..off + len].copy_from_slice(&buf),
                Neighbor::NotChar => {}
            }
            carry_pos = off;
            // In an encoding with no `\x01`, the carry is the leftmost
            // character walked, as it now stands: `"\uFFFF".succ` in
            // UTF-16 is `"\uFFFF\uFFFF"`.
            if !enc.is_ascii_compatible() {
                carry = out[off..off + len].to_vec();
                carry_len = len;
            }
        }
        if enc.is_ascii_compatible() {
            carry = vec![0x01];
            carry_len = 1;
        }
    }

    let mut res = Vec::with_capacity(out.len() + carry_len);
    res.extend_from_slice(&out[..carry_pos]);
    res.extend_from_slice(&carry[..carry_len.min(carry.len())]);
    res.extend_from_slice(&out[carry_pos..]);
    res
}

///
/// ### String#start_with?
///
/// - start_with?(*strs) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/start_with=3f.html]
#[monoruby_builtin]
fn start_with(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let args = lfp.variadic_args();
    string_start_with(vm, globals, self_.as_rstring_inner(), self_, &args)
}

/// `String#start_with?` over `self_inner` (a String's, or a Symbol's name
/// for `Symbol#start_with?`), with the prefixes `args`.
pub(crate) fn string_start_with(
    vm: &mut Executor,
    globals: &mut Globals,
    self_inner: &RStringInner,
    owner: Value,
    args: &[Value],
) -> Result<Value> {
    for v in args.iter() {
        let self_enc = self_inner.encoding();
        if let Some(re) = v.is_regex() {
            // A Regexp prefix walks characters, so a receiver that is
            // broken under its own encoding is refused first — with its
            // own encoding named, not the UTF-8 the view would report.
            mustnot_broken(self_inner)?;
            // A byte-oriented receiver with 8-bit content is walked on
            // its raw bytes (#1377); anything else must be valid UTF-8.
            let text;
            let subject = match re.native_subject(self_inner, &globals.store, true)? {
                Some(subject) => subject,
                None => {
                    text = self_inner.check_utf8()?;
                    Subject::text(text, self_enc, false)
                }
            };
            let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
            if re.find_spans(&subject, 0, &mut region)? {
                let spans = spans_of(&region);
                // `rb_reg_start_with_p` matches at the start only, so a
                // match further on is no match and leaves `$~` nil.
                if spans[0].unwrap().0 == 0 {
                    // A Symbol receiver has no String for `$~` to be a
                    // match over until one matches.
                    let owner = match owner.is_rstring_inner() {
                        Some(_) => owner,
                        None => Value::string_from_inner(self_inner.clone()),
                    };
                    save_spans(vm, &subject, &spans, owner, MatchOrigin::Regexp(*v));
                    return Ok(Value::bool(true));
                }
            }
            vm.clear_capture_special_variables();
            continue;
        }
        let arg_inner = coerce_to_rstring_inner(v, vm, globals)?;
        // Read after the conversion, whose `to_str` may have changed the
        // receiver (`rb_str_start_with`'s `StringValue` comes first).
        let self_enc = self_inner.encoding();
        let self_bytes = self_inner.as_bytes();
        check_encoding_compat(self_enc, self_bytes, &arg_inner, globals)?;
        let arg_bytes = arg_inner.as_bytes();
        if self_bytes.starts_with(arg_bytes) {
            if !enc_prefix_boundary(self_enc, self_bytes, arg_bytes.len()) {
                continue;
            }
            return Ok(Value::bool(true));
        }
    }
    Ok(Value::bool(false))
}

///
/// ### String#end_with?
///
/// - end_with?(*strs) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/end_with=3f.html]
#[monoruby_builtin]
fn end_with(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let args = lfp.variadic_args();
    string_end_with(vm, globals, self_.as_rstring_inner(), &args)
}

/// `String#end_with?` over `self_inner`, with the suffixes `args`.
pub(crate) fn string_end_with(
    vm: &mut Executor,
    globals: &mut Globals,
    self_inner: &RStringInner,
    args: &[Value],
) -> Result<Value> {
    for v in args.iter() {
        if v.is_regex().is_some() {
            return Err(MonorubyErr::typeerr(
                "no implicit conversion of Regexp into String",
            ));
        }
        let arg_inner = coerce_to_rstring_inner(v, vm, globals)?;
        // Read after the conversion, as `start_with?` does.
        let self_enc = self_inner.encoding();
        let self_bytes = self_inner.as_bytes();
        check_encoding_compat(self_enc, self_bytes, &arg_inner, globals)?;
        let arg_bytes = arg_inner.as_bytes();
        if self_bytes.ends_with(arg_bytes) {
            let boundary = self_bytes.len() - arg_bytes.len();
            if !enc_char_boundary(self_enc, self_bytes, boundary) {
                continue;
            }
            return Ok(Value::bool(true));
        }
    }
    Ok(Value::bool(false))
}

/// Coerce a Value to RStringInner for start_with?/end_with?.
fn coerce_to_rstring_inner(
    v: &Value,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<RStringInner> {
    if let Some(inner) = v.is_rstring_inner() {
        Ok(inner.clone())
    } else {
        let s = v.coerce_to_str(vm, globals)?;
        Ok(RStringInner::from_str(&s))
    }
}

/// Check encoding compatibility between self and argument.
/// Raises Encoding::CompatibilityError if incompatible.
fn check_encoding_compat(
    self_enc: Encoding,
    self_bytes: &[u8],
    arg_inner: &RStringInner,
    globals: &Globals,
) -> Result<()> {
    let arg_enc = arg_inner.encoding();
    let arg_bytes = arg_inner.as_bytes();
    // `rb_enc_check`: an empty side takes the other's encoding; then
    // `Encoding::compatible`'s rule, where a 7-bit side only helps when
    // both encodings are ASCII-compatible — a UTF-16 receiver does not
    // take a US-ASCII `"a"`, however plain.
    if self_enc == arg_enc || self_bytes.is_empty() || arg_bytes.is_empty() {
        return Ok(());
    }
    let cr = |enc: Encoding, bytes: &[u8]| {
        if enc.is_ascii_compatible() && bytes.is_ascii() {
            CodeRange::SevenBit
        } else {
            CodeRange::Valid
        }
    };
    if Encoding::compatible(self_enc, cr(self_enc, self_bytes), arg_enc, cr(arg_enc, arg_bytes))
        .is_none()
    {
        return Err(MonorubyErr::incompatible_encoding(
            &globals.store,
            self_enc,
            arg_enc,
        ));
    }
    Ok(())
}

/// Variant of `check_encoding_compat` that takes the inner of `self`
/// directly. Mirrors `RStringInner::compatible_encoding` so empty and
/// 7-bit strings are treated as compatible everywhere.
fn check_string_encoding_compat(
    self_inner: &RStringInner,
    arg_inner: &RStringInner,
    globals: &Globals,
) -> Result<()> {
    if self_inner.compatible_encoding(arg_inner).is_some() {
        return Ok(());
    }
    Err(MonorubyErr::incompatible_encoding(
        &globals.store,
        self_inner.encoding(),
        arg_inner.encoding(),
    ))
}

/// Check that `pattern` (a String, Regexp, or anything else passed
/// through unchanged) is encoding-compatible with `self`. For
/// non-string non-regexp args, defers all checking to whatever later
/// call would convert them.
fn check_pattern_encoding_compat(
    self_inner: &RStringInner,
    pattern: Value,
    globals: &Globals,
) -> Result<()> {
    if let Some(arg_inner) = pattern.is_rstring_inner() {
        return check_string_encoding_compat(self_inner, &arg_inner, globals);
    }
    // A Regexp pattern negotiates by its *declared* encoding, which is
    // a different rule from two Strings meeting (a pinned regexp only
    // matches a subject in its own encoding).
    if let Some(re) = pattern.is_regex() {
        return super::regexp::check_match_encoding(&globals.store, &re, self_inner);
    }
    Ok(())
}

///
/// ### String#include?
///
/// - include?(substr) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/include=3f.html]
#[monoruby_builtin]
fn include_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let arg = lfp.arg(0);
    if let Some(arg_inner) = arg.is_rstring_inner() {
        let self_inner = self_.as_rstring_inner();
        check_string_encoding_compat(self_inner, &arg_inner, globals)?;
        // The needle's own bytes, aligned to the receiver's characters
        // — a Shift_JIS trail byte is not the ASCII letter it looks
        // like (#1458). This is a literal search, not a regex one, so
        // a broken receiver is searched rather than refused, as CRuby
        // searches it.
        return Ok(Value::bool(
            char_aligned_search_fwd(self_inner, &arg_inner, 0).is_some(),
        ));
    }
    // A non-String that converts. The conversion runs first: its
    // `to_str` may change the receiver, and a view taken before it
    // would read the buffer the change freed. `regex_view` borrows
    // unless the receiver needs byte mapping, and the search only
    // reads, so the needle stays a `Cow` — copying it cost a malloc +
    // memcpy + free on every call (three per request in ruby-bench's
    // `grape`).
    let needle = arg.coerce_to_str(vm, globals)?;
    let found = self_.as_rstring_inner().regex_view()?.contains(&*needle);
    Ok(Value::bool(found))
}

///
/// The byte length `prefix` deletes from `self_inner`, or `None` when it
/// is not a prefix at all.
///
/// Byte-oriented like CRuby's `deleted_prefix_length`: the encodings are
/// negotiated first, and a byte prefix that would cut a character in
/// half deletes nothing (`"\u3042".delete_prefix("\xE3")`).
fn deleted_prefix_length(
    vm: &mut Executor,
    globals: &mut Globals,
    self_inner: &RStringInner,
    arg: Value,
) -> Result<Option<usize>> {
    let arg_inner = coerce_to_rstring_inner(&arg, vm, globals)?;
    let self_enc = self_inner.encoding();
    let self_bytes = self_inner.as_bytes();
    check_encoding_compat(self_enc, self_bytes, &arg_inner, globals)?;
    let arg_bytes = arg_inner.as_bytes();
    if !self_bytes.starts_with(arg_bytes)
        || !enc_prefix_boundary(self_enc, self_bytes, arg_bytes.len())
    {
        return Ok(None);
    }
    Ok(Some(arg_bytes.len()))
}

///
/// ### String#delete_prefix!
///
/// - delete_prefix!(prefix) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/delete_prefix=21.html]
#[monoruby_builtin]
fn delete_prefix_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let Some(len) = deleted_prefix_length(vm, globals, inner, lfp.arg(0))? else {
        return Ok(Value::nil());
    };
    // Deleting nothing is "no change", not a successful deletion.
    if len == 0 {
        return Ok(Value::nil());
    }
    let rest = RStringInner::from_encoding(&inner.as_bytes()[len..], inner.encoding());
    lfp.self_val().replace_with_inner(rest);
    Ok(lfp.self_val())
}

///
/// ### String#delete_prefix!
///
/// - delete_prefix(prefix) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/delete_prefix.html]
#[monoruby_builtin]
fn delete_prefix(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let len = deleted_prefix_length(vm, globals, inner, lfp.arg(0))?.unwrap_or(0);
    Ok(Value::string_from_inner(RStringInner::from_encoding(
        &inner.as_bytes()[len..],
        inner.encoding(),
    )))
}

/// Check if a byte position in a UTF-8 byte slice is at a character boundary.
fn is_utf8_char_boundary(bytes: &[u8], pos: usize) -> bool {
    if pos >= bytes.len() {
        return pos == bytes.len();
    }
    // A byte is NOT at a character boundary if it's a continuation byte (10xxxxxx)
    (bytes[pos] & 0xC0) != 0x80
}

/// Whether a character in `enc` can have bytes *inside* it, so that a
/// plain byte search may land somewhere that is not a character head.
/// Every other encoding gives each byte a character of its own, which
/// is why a byte search over it is already the aligned one.
fn enc_has_interior(enc: crate::value::Encoding) -> bool {
    use crate::value::Encoding as E;
    matches!(
        enc,
        E::Utf8(_) | E::Utf16Le | E::Utf16Be | E::Utf32Le | E::Utf32Be
    ) || crate::value::mbc_walker(enc).is_some()
}

/// The boundary test a *prefix* match uses, where
/// [`enc_char_boundary`] is the one a suffix match uses.
///
/// CRuby rounds the two ends in opposite directions —
/// `rb_enc_right_char_head` for a prefix, `rb_enc_left_char_head` for a
/// suffix — and on a broken receiver they disagree. Rounding forward
/// only asks that some character *end* exactly at `pos`, so a byte that
/// begins nothing does not block the match:
/// `"W\x00\x80A".start_with?("W\x00")` is true, while the mirrored
/// `"WA\x80\x00".end_with?("\x80\x00")` is false (#1487).
fn enc_prefix_boundary(enc: crate::value::Encoding, bytes: &[u8], pos: usize) -> bool {
    use crate::value::Encoding as E;
    if pos == 0 || pos >= bytes.len() {
        return true;
    }
    match enc {
        // Fixed-width: the arithmetic answers without a walk.
        E::Utf16Le | E::Utf16Be => pos % 2 == 0,
        E::Utf32Le | E::Utf32Be => pos % 4 == 0,
        _ if trail_class(enc).is_some() => {
            // `rb_enc_right_char_head`: scan back to a head, then take
            // one character forward. A run of trail bytes longer than
            // one character therefore does *not* round up to `pos` —
            // which is where this parts company with a forward walk.
            let head = enc_left_char_head(enc, bytes, pos);
            head == pos || head + crate::value::rvalue::char_width_at(enc, bytes, head) == pos
        }
        _ if crate::value::mbc_walker(enc).is_some() => {
            let mut off = 0;
            while off < pos {
                off += crate::value::rvalue::char_width_at(enc, bytes, off);
            }
            off == pos
        }
        _ => true,
    }
}

/// The bytes that can only continue a character in `enc`, which
/// `rb_enc_left_char_head` scans back over. `None` for the encodings
/// whose trail bytes overlap their lead bytes so far that the scan is
/// not a byte class at all — Shift_JIS, whose `left_adjust_char_head`
/// is its own function, and where a forward walk already agrees with
/// CRuby on every case measured.
fn trail_class(enc: crate::value::Encoding) -> Option<std::ops::RangeInclusive<u8>> {
    use crate::value::Encoding as E;
    match enc {
        E::Utf8(_) => Some(0x80..=0xBF),
        E::EucJp(_) => Some(0xA1..=0xFE),
        E::NamedByte(_) => Some(0x9E..=0xFF),
        _ => None,
    }
}

/// `rb_enc_left_char_head`: the nearest offset at or before `pos` whose
/// byte is not a pure continuation byte.
fn enc_left_char_head(enc: crate::value::Encoding, bytes: &[u8], pos: usize) -> usize {
    let Some(trail) = trail_class(enc) else {
        return pos;
    };
    let mut p = pos;
    while p > 0 && bytes.get(p).is_some_and(|b| trail.contains(b)) {
        p -= 1;
    }
    p
}

/// Whether a character can *start* at `pos` — the half of CRuby's
/// boundary test that `enc_char_boundary`'s forward walk does not
/// answer. A byte that begins nothing is still cut as a one-byte
/// character by `iter_char_bytes`, so `#chars` gives it a head where
/// CRuby's `rb_enc_left_char_head` does not (#1487).
///
/// Each encoding's `left_adjust_char_head` draws the line differently,
/// so this is what measurement against CRuby 4.0.6 says rather than one
/// rule three times — sweeping every `[0x38, b1, b2]` and every
/// `[b0, b1, 0x41]`:
///
/// - **Shift_JIS** wants a complete character, or a well-formed prefix
///   of one: `0x80` / `0xA0` / `0xFD..=0xFF` never start one, and a
///   lead followed by a byte outside `0x40..=0xFC` (minus `0x7F`) does
///   not either.
/// - **EUC-JP** asks the same of `0x8E` / `0x8F`, whose two- and
///   three-byte forms must be well formed, and refuses `0x80..=0xA0` /
///   `0xFF` outright — but exempts `0xA1..=0xFE`. Those bytes are both
///   lead and trail, and `eucjp_islead` treats them as trail: the
///   backward scan resolves them from what precedes, which is exactly
///   what the forward walk already does, so `"8\xA1A"` *does* end with
///   `"\xA1A"` even though the pair is not a character.
/// - **Emacs-Mule** is a plain byte class: `0x9E..=0xFF` start nothing,
///   and every lead below that heads a character whatever follows it.
fn enc_char_can_start(enc: crate::value::Encoding, bytes: &[u8], pos: usize) -> bool {
    use crate::value::Encoding as E;
    let Some(&byte) = bytes.get(pos) else {
        return true;
    };
    match enc {
        E::EucJp(_) if (0xA1..=0xFE).contains(&byte) => true,
        E::NamedByte(_) => !(0x9E..=0xFF).contains(&byte),
        _ => crate::value::mbc_walker(enc)
            .is_none_or(|(_, precise)| !matches!(precise(bytes, pos), PreciseLen::Invalid)),
    }
}

/// True iff byte offset `pos` is the head of a character in `enc`.
/// Used so `start_with?` / `end_with?` only accept a prefix/suffix
/// that aligns to a character (CRuby: a match must start at a char
/// head). UTF-16 is surrogate-aware — a low surrogate (the 2nd half
/// of an astral character) is not a head. Encodings other than
/// UTF-8/16/32 keep the previous "no boundary constraint" behaviour.
fn enc_char_boundary(enc: crate::value::Encoding, bytes: &[u8], pos: usize) -> bool {
    use crate::value::Encoding as E;
    if pos == 0 || pos >= bytes.len() {
        return true;
    }
    match enc {
        E::Utf8(_) => is_utf8_char_boundary(bytes, pos),
        E::Utf16Le | E::Utf16Be => {
            if pos % 2 != 0 || pos + 1 >= bytes.len() {
                return pos % 2 == 0;
            }
            let u = if matches!(enc, E::Utf16Be) {
                u16::from_be_bytes([bytes[pos], bytes[pos + 1]])
            } else {
                u16::from_le_bytes([bytes[pos], bytes[pos + 1]])
            };
            !(0xDC00..=0xDFFF).contains(&u)
        }
        E::Utf32Le | E::Utf32Be => pos % 4 == 0,
        // The encodings monoruby walks itself: Shift_JIS is the one
        // whose trail bytes overlap ASCII (0x40..=0x7E), so `"\x81A"`
        // is one character whose second byte *is* the letter `A`, and a
        // search for `"A"` must not stop on it (#1458).
        //
        // Two conditions, not one. The walk has to reach `pos` — that is
        // the "not inside a character" half — and a character has to be
        // able to *start* there. A byte that starts none (EUC-JP's
        // `0x80..=0xA0` / `0xFF`, Shift_JIS's `0x80` / `0xA0` /
        // `0xFD..=0xFF`) is cut as a one-byte character by
        // `iter_char_bytes`, so `#chars` gives it a head, but CRuby's
        // boundary test does not: `"8\x8BW"` (EUC-JP) does not end with
        // `"\x8BW"` (#1487). A *truncated* lead still counts — it is a
        // well-formed prefix, and only ran out of input.
        _ if crate::value::mbc_walker(enc).is_some() => {
            if !enc_char_can_start(enc, bytes, pos) {
                return false;
            }
            let mut off = 0;
            while off < pos {
                off += crate::value::rvalue::char_width_at(enc, bytes, off);
            }
            off == pos
        }
        _ => true,
    }
}

/// CRuby refuses a String needle that is broken in its own encoding
/// before it searches at all — `is_broken_string(sub)` returns -1 from
/// `rb_str_index`, `rb_str_rindex`, `rb_str_byteindex` and
/// `rb_str_byterindex`, and the same test heads `chompped_length` and
/// `deleted_suffix_length`. So a Shift_JIS `"\x81A"` contains neither
/// `"\x81"` nor `"A\x81"`, however well their bytes line up.
///
/// `start_with?` / `end_with?` / `delete_prefix` deliberately do *not*
/// share this: they compare the bytes and only ask whether the match
/// lands on a character boundary, so a broken needle can still be a
/// prefix of an equally broken receiver.
fn needle_can_match(needle: &RStringInner) -> bool {
    needle.is_valid_encoding()
}

/// A byte search that only accepts a match *starting* at a character
/// head, which is what CRuby's `rb_str_index` does: a hit that landed
/// inside a character is stepped past with `rb_enc_right_char_head`
/// and the search resumes. In Shift_JIS the second byte of `"\x81A"`
/// is the letter `A`, and it is not found (#1458).
///
/// The end needs no check of its own. A needle that is whole
/// characters and starts on one cannot stop inside the next, and one
/// that is not whole characters never gets here.
fn char_aligned_search_fwd(
    inner: &RStringInner,
    needle: &RStringInner,
    from: usize,
) -> Option<usize> {
    if !needle_can_match(needle) {
        return None;
    }
    let hay = inner.as_bytes();
    let n = needle.as_bytes();
    let enc = inner.encoding();
    if crate::value::mbc_walker(enc).is_none() {
        // `enc_char_boundary` answers in O(1) here.
        let mut at = from;
        loop {
            let hit = byte_search_fwd(hay, n, at)?;
            if enc_char_boundary(enc, hay, hit) {
                return Some(hit);
            }
            at = hit + 1;
        }
    }
    // A walked encoding has to be walked to know where its characters
    // start, so the head cursor advances alongside the search instead
    // of restarting at every candidate.
    let mut head = 0usize;
    let mut at = from;
    loop {
        let hit = byte_search_fwd(hay, n, at)?;
        while head < hit {
            head += crate::value::rvalue::char_width_at(enc, hay, head);
        }
        if head == hit {
            return Some(hit);
        }
        at = hit + 1;
    }
}

/// [`char_aligned_search_fwd`] from the right: the last aligned match
/// starting at or before `upto` (CRuby's `str_rindex`, which walks the
/// candidates back through `rb_enc_left_char_head`).
fn char_aligned_search_bwd(
    inner: &RStringInner,
    needle: &RStringInner,
    upto: usize,
) -> Option<usize> {
    if !needle_can_match(needle) {
        return None;
    }
    let hay = inner.as_bytes();
    let n = needle.as_bytes();
    let enc = inner.encoding();
    let mut at = upto;
    loop {
        let hit = byte_search_rev(hay, n, at)?;
        if enc_char_boundary(enc, hay, hit) {
            return Some(hit);
        }
        at = hit.checked_sub(1)?;
    }
}

/// Awk-mode `split` of a UTF-16 / UTF-32 string: the fields between
/// runs of ASCII whitespace characters (each a code unit here), with
/// `limit`'s meaning as everywhere — a positive one caps the field
/// count and leaves the rest (trailing whitespace included) as the
/// last field, a negative one keeps a trailing empty field after
/// trailing whitespace, zero drops it.
fn split_awk_wide(inner: &RStringInner, lim: i64) -> Vec<Value> {
    let enc = inner.encoding();
    let bytes = inner.as_bytes();
    let w = enc.unit_width();
    let is_space = |pos: usize| {
        matches!(
            crate::value::rvalue::unicode_unit_at(bytes, pos, enc),
            Some(0x20 | 0x09..=0x0D)
        )
    };
    let field = |from: usize, to: usize| {
        Value::string_from_inner(RStringInner::from_encoding(&bytes[from..to], enc))
    };
    let mut out = Vec::new();
    let mut pos = 0;
    let mut ended_in_space = false;
    while pos + w <= bytes.len() {
        if is_space(pos) {
            ended_in_space = true;
            pos += w;
            continue;
        }
        if lim > 0 && out.len() as i64 == lim - 1 {
            out.push(field(pos, bytes.len()));
            return out;
        }
        let start = pos;
        while pos + w <= bytes.len() && !is_space(pos) {
            pos += w;
        }
        out.push(field(start, pos));
        ended_in_space = false;
    }
    if lim < 0 && ended_in_space {
        out.push(field(bytes.len(), bytes.len()));
    }
    out
}

///
/// ### String#split
///
/// - split(sep = $;, limit = 0) -> [String]
/// - split(sep = $;, limit = 0) {|s| ... } -> self
///
/// TODO: support nil and ' ' for sep.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/split.html]
#[monoruby_builtin]
fn split(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    // Non-UTF-8 receiver + empty String separator: split into
    // characters via the encoding-aware iterator (the generic path
    // below needs a `&str`, which would error for EUC-JP/Shift_JIS).
    if let Some(recv) = self_.is_rstring_inner()
        && !recv.encoding().is_utf8_compatible()
        && let Some(a0) = lfp.try_arg(0)
        && let Some(sep_inner) = a0.is_rstring_inner()
        && sep_inner.as_bytes().is_empty()
    {
        mustnot_broken(&recv)?;
        let lim = if let Some(a1) = lfp.try_arg(1) {
            a1.num2long(vm, globals)?
        } else {
            0
        };
        let enc = recv.encoding();
        let chars: Vec<RStringInner> = recv
            .iter_char_bytes()
            .map(|s| RStringInner::from_encoding(s, enc))
            .collect();
        let n = chars.len();
        let mut v: Vec<Value> = if lim > 0 && (lim as usize) < n {
            // `limit` fields: first `limit-1` chars, last field is
            // the unsplit remainder.
            let take = (lim as usize) - 1;
            let mut bytes = Vec::new();
            for c in &chars[take..] {
                bytes.extend_from_slice(c.as_bytes());
            }
            let mut out: Vec<Value> = chars[..take]
                .iter()
                .map(|c| Value::string_from_inner(c.clone()))
                .collect();
            out.push(Value::string_from_inner(RStringInner::from_encoding(
                &bytes, enc,
            )));
            out
        } else {
            chars.into_iter().map(Value::string_from_inner).collect()
        };
        // Trailing empty field: only when limit is negative (CRuby
        // keeps it; default/positive limit drops trailing empties,
        // and an all-character split has none anyway).
        if lim < 0 {
            v.push(Value::string_from_inner(RStringInner::from_encoding(
                b"", enc,
            )));
        }
        return match lfp.block() {
            Some(bh) => {
                split_yield(vm, globals, bh, v, false, self_, None)?;
                Ok(lfp.self_val())
            }
            None => Ok(Value::array_from_vec(v)),
        };
    }
    // `limit` parsing. CRuby's `NUM2INT` raises RangeError when the
    // value does not fit in a C `int`.
    let limit_given = lfp.try_arg(1).is_some();
    let lim: i64 = if let Some(arg1) = lfp.try_arg(1) {
        let n = arg1.num2long(vm, globals)?;
        if n > i32::MAX as i64 || n < i32::MIN as i64 {
            return Err(MonorubyErr::rangeerr(format!(
                "integer {n} too big to convert to `int'"
            )));
        }
        n
    } else {
        0
    };

    // Resolve the separator (CRuby `rb_str_split_m` dispatch). When it
    // is not given or `nil`, fall back to `$;`; if that is `nil` too,
    // use AWK whitespace splitting.
    enum SepKind {
        Awk,
        Chars,
        Str(String),
        /// A Regexp, and whether it is the caller's own (its matches
        /// are `$~`) rather than one built to walk a wide String
        /// separator, which CRuby searches for without touching `$~`.
        Re(crate::value::Regexp, bool),
    }
    let resolve = |vm: &mut Executor, globals: &mut Globals, v: Value| -> Result<SepKind> {
        if let Some(sep) = v.is_rstring_inner() {
            // `rb_str_split_m` refuses a broken receiver before it
            // looks at the separator at all.
            mustnot_broken(&self_.as_rstring_inner())?;
            // `rb_str_split_m` walks the separator's own characters
            // before it negotiates the two encodings, so a separator
            // broken in its own encoding is refused first — the same
            // order `#sub` / `#gsub` take through `get_pat_quoted`
            // (#1522).
            if !sep.is_valid_encoding() {
                return Err(MonorubyErr::argumenterr(format!(
                    "invalid byte sequence in {}",
                    sep.encoding().name()
                )));
            }
            // A single ASCII space is awk mode, decided before the two
            // encodings are negotiated: a UTF-16 receiver takes
            // `split(" ")` where it would refuse `split("x")`.
            if sep.as_bytes() == b" " && sep.encoding().is_ascii_compatible() {
                return Ok(SepKind::Awk);
            }
            check_string_encoding_compat(&self_.as_rstring_inner(), &sep, globals)?;
        }
        if let Some(re) = v.is_regex() {
            // `rb_reg_prepare_enc` first: a broken receiver, then a
            // receiver the regexp cannot match, are refused before any
            // view of the receiver is taken.
            super::regexp::check_match_encoding(&globals.store, &re, &self_.as_rstring_inner())?;
            // A `Regexp` whose source is empty splits into characters;
            // a single-space source is treated as a literal " " string
            // split (NOT AWK — only a literal String " " is AWK).
            let src = re.as_str();
            Ok(if src.is_empty() {
                SepKind::Chars
            } else if src == " " {
                SepKind::Str(" ".to_string())
            } else {
                SepKind::Re(re, true)
            })
        } else if let Some(inner) = v.is_rstring_inner() {
            // (Not the BOM-carrying dummies `is_wide` also answers for:
            // they have no codec, and are searched as bytes below.)
            if inner.encoding().unit_width() > 1 {
                // A UTF-16 / UTF-32 separator has no text view; it is
                // searched for as the regexp of its escaped self, in
                // its own encoding, which the receiver (already checked
                // compatible) is walked under natively.
                if inner.as_bytes().is_empty() {
                    return Ok(SepKind::Chars);
                }
                let enc = inner.encoding();
                // One space, as a character of the encoding, is awk mode.
                if inner.as_bytes().len() == enc.unit_width()
                    && crate::value::enc_codepoint(enc, inner.as_bytes()) == Some(0x20)
                {
                    return Ok(SepKind::Awk);
                }
                let escaped = RegexpInner::escape_in(inner.as_bytes(), enc);
                let re = RegexpInner::with_option_kcode_source(
                    String::from_utf8_lossy(&escaped).into_owned(),
                    0,
                    RegexpInner::onigmo_encoding_for(enc).expect("wide codec"),
                    None,
                    Some(enc),
                    Some(escaped),
                )?;
                return Ok(SepKind::Re(
                    crate::value::Regexp::new_unchecked(Value::regexp(re)),
                    false,
                ));
            }
            let s = inner.regex_view()?;
            Ok(if s.is_empty() {
                SepKind::Chars
            } else if &*s == " " {
                SepKind::Awk
            } else {
                SepKind::Str(s.into_owned())
            })
        } else {
            let c = v.coerce_to_pattern_str(vm, globals)?;
            let s: &str = &c;
            Ok(if s.is_empty() {
                SepKind::Chars
            } else if s == " " {
                SepKind::Awk
            } else {
                SepKind::Str(s.to_string())
            })
        }
    };
    // The String the separator is, when it is one (not one its `to_str`
    // answered): CRuby checks it after each yield too.
    let sep_val = match lfp.try_arg(0) {
        Some(v) if !v.is_nil() => Some(v),
        _ => Some(globals.fs()).filter(|fs| !fs.is_nil()),
    };
    let sep = match lfp.try_arg(0) {
        Some(v) if !v.is_nil() => resolve(vm, globals, v)?,
        _ => match Some(globals.fs()) {
            Some(fs) if !fs.is_nil() => {
                // CRuby emits this as a `:deprecated`-category warning:
                // silent unless `Warning[:deprecated]` is enabled (mspec
                // turns it on, so `split_spec`'s `should complain` still
                // catches it; a fresh command-line subprocess like
                // `-naF:` leaves it off, so autosplit stays quiet). Not
                // gated on `$VERBOSE`.
                vm.warn_deprecated(globals, "warning: $; is set to non-nil value")?;
                resolve(vm, globals, fs)?
            }
            _ => SepKind::Awk,
        },
    };

    mustnot_broken(&self_.as_rstring_inner())?;
    // A UTF-16 / UTF-32 receiver has no `&str` view to walk; its awk
    // split goes by code unit.
    if matches!(sep, SepKind::Awk) && self_.as_rstring_inner().encoding().unit_width() > 1 {
        let fields = split_awk_wide(&self_.as_rstring_inner(), lim);
        return match lfp.block() {
            Some(bh) => {
                split_yield(vm, globals, bh, fields, false, self_, None)?;
                Ok(lfp.self_val())
            }
            None => Ok(Value::array_from_vec(fields)),
        };
    }
    let sep_string = sep_val.filter(|v| {
        v.is_rstring().is_some() && matches!(sep, SepKind::Str(_) | SepKind::Re(_, false))
    });
    let split_mapped = self_.as_rstring_inner().needs_byte_mapping();
    let split_enc = self_.as_rstring_inner().encoding();

    // `limit == 1`: the whole string is returned as the single field
    // (an empty receiver yields no fields).
    if limit_given && lim == 1 {
        let raw = self_.as_rstring_inner();
        let v: Vec<Value> = if raw.as_bytes().is_empty() {
            vec![]
        } else {
            vec![Value::string_from_inner(RStringInner::from_encoding(
                raw.as_bytes(),
                split_enc,
            ))]
        };
        return match lfp.block() {
            Some(bh) => {
                let ary = Value::array_from_vec(v);
                vm.temp_push(ary);
                vm.invoke_block_iter1(globals, bh, ary.as_array().iter().cloned())?;
                vm.temp_pop();
                Ok(lfp.self_val())
            }
            None => Ok(Value::array_from_vec(v)),
        };
    }

    // Element constructor that copies the receiver's encoding tag onto
    // each split fragment (so an EUC-JP / SJIS receiver gets fragments
    // tagged with its own encoding rather than UTF-8), decoding the
    // surrogate-space slice back to raw bytes when the receiver is a
    // byte-oriented 8-bit string.
    let mk = |s: &str| {
        if split_mapped {
            Value::string_from_inner(RStringInner::from_mapped_utf8(s, split_enc))
        } else {
            Value::string_from_str_with_encoding_of(s, self_)
        }
    };
    // A Regexp separator walks the receiver's raw bytes when it has
    // 8-bit content in an encoding Onigmo has a codec for (#1377); then
    // `hay` is those bytes and the fields are cut from them. Every
    // other walk is over the view.
    let native_re = match &sep {
        SepKind::Re(re, _) => re.native_subject(self_.as_rstring_inner(), &globals.store, true)?,
        _ => None,
    };
    // The view is only taken when the walk is over it: a UTF-16
    // receiver has none, and is walked natively above.
    let view = match &native_re {
        Some(_) => std::borrow::Cow::Borrowed(""),
        None => self_.as_rstring_inner().regex_view()?,
    };
    let string: &str = &view;
    let hay: &[u8] = match &native_re {
        Some(subject) => subject.as_bytes(),
        None => string.as_bytes(),
    };
    // A receiver monoruby walks itself reaches the view as its
    // surrogate image — one view character per receiver byte — so the
    // view offsets at which one of its characters starts can be
    // tabulated from the raw bytes. A literal separator that lands
    // anywhere else is not a separator: in Shift_JIS the second byte
    // of `"\x81A"` only looks like the letter `A` (#1458).
    let str_heads: Option<Vec<usize>> =
        (split_mapped && crate::value::mbc_walker(split_enc).is_some()).then(|| {
            let raw = self_.as_rstring_inner();
            let bytes = raw.as_bytes();
            let mut heads = Vec::new();
            let mut view = 0usize;
            let mut off = 0usize;
            while off < bytes.len() {
                heads.push(view);
                let width = crate::value::rvalue::char_width_at(split_enc, bytes, off);
                view += bytes[off..off + width]
                    .iter()
                    .map(|b| if *b < 0x80 { 1 } else { 2 })
                    .sum::<usize>();
                off += width;
            }
            heads.push(view);
            heads
        });
    let mk_bytes = |b: &[u8]| -> Value {
        if native_re.is_some() {
            Value::string_from_inner(RStringInner::from_encoding_scanned(b, split_enc))
        } else {
            mk(&String::from_utf8_lossy(b))
        }
    };

    // `empty_count` < 0 keeps every (incl. trailing) empty field;
    // `empty_count` >= 0 defers empty fields, flushing them only when a
    // non-empty field follows — so trailing empties are dropped. This
    // mirrors CRuby's `split_string`.
    let mut out: Vec<Value> = Vec::new();
    let mut ec: i64 = if lim == 0 { 0 } else { -1 };
    let push = |out: &mut Vec<Value>, ec: &mut i64, slice: &[u8]| {
        if *ec >= 0 && slice.is_empty() {
            *ec += 1;
            return;
        }
        if *ec > 0 {
            for _ in 0..*ec {
                out.push(mk_bytes(b""));
            }
            *ec = 0;
        }
        out.push(mk_bytes(slice));
    };

    // Field counter (`i` in CRuby). Pre-set to 1 when a limit argument
    // was passed; only consulted for a positive limit.
    let mut i: i64 = if limit_given { 1 } else { 0 };
    let len = hay.len();
    let mut beg = 0usize;

    fn is_awk_space(c: char) -> bool {
        matches!(c, ' ' | '\t' | '\n' | '\x0B' | '\x0C' | '\r')
    }

    match sep {
        SepKind::Awk => {
            let mut skip = true;
            let mut end = 0usize;
            for (idx, c) in string.char_indices() {
                let next = idx + c.len_utf8();
                if skip {
                    if is_awk_space(c) {
                        beg = next;
                    } else {
                        end = next;
                        skip = false;
                        if lim > 0 && lim <= i {
                            break;
                        }
                    }
                } else if is_awk_space(c) {
                    let s = &string[beg..end];
                    push(&mut out, &mut ec, s.as_bytes());
                    skip = true;
                    beg = next;
                    if lim > 0 {
                        i += 1;
                    }
                } else {
                    end = next;
                }
            }
        }
        SepKind::Chars => {
            // A byte-mapped receiver's view holds one surrogate char per
            // raw byte, so its fields are cut per character of the raw
            // encoding — a two-byte Shift_JIS character is one field,
            // not two (#1377).
            let raw = self_.as_rstring_inner().as_bytes();
            let mut raw_pos = 0usize;
            let mut ci = string.char_indices();
            loop {
                match ci.next() {
                    None => {
                        beg = len;
                        break;
                    }
                    Some((idx, c)) => {
                        let mut next = idx + c.len_utf8();
                        if split_mapped {
                            let width = char_width_at(split_enc, raw, raw_pos);
                            for _ in 1..width {
                                if let Some((idx2, c2)) = ci.next() {
                                    next = idx2 + c2.len_utf8();
                                }
                            }
                            raw_pos += width;
                        }
                        let s = &string[idx..next];
                        push(&mut out, &mut ec, s.as_bytes());
                        beg = next;
                        if lim > 0 {
                            i += 1;
                            if lim <= i {
                                break;
                            }
                        }
                    }
                }
            }
        }
        SepKind::Str(seps) => {
            let mut substr_start = 0usize;
            let mut from = 0usize;
            loop {
                if from > len {
                    break;
                }
                match string[from..].find(seps.as_str()) {
                    None => break,
                    Some(rel) => {
                        let pos = from + rel;
                        if let Some(heads) = &str_heads
                            && let Err(next) = heads.binary_search(&pos)
                        {
                            // CRuby steps to the head after the hit
                            // (`rb_enc_right_char_head`) and carries on
                            // from there without emitting a field. The
                            // field start is left where it was, so a
                            // later separator still cuts from there;
                            // it is the *trailing* field that starts at
                            // the walk cursor, which is why the skipped
                            // text is lost when no separator follows.
                            match heads.get(next) {
                                Some(&head) => {
                                    from = head;
                                    continue;
                                }
                                None => break,
                            }
                        }
                        let s = &string[substr_start..pos];
                        push(&mut out, &mut ec, s.as_bytes());
                        from = pos + seps.len();
                        substr_start = from;
                        if lim > 0 {
                            i += 1;
                            if lim <= i {
                                break;
                            }
                        }
                    }
                }
            }
            // The walk cursor, not the field start: they only differ
            // once a hit has been skipped for landing inside a
            // character, and CRuby's trailing field starts here.
            beg = from.min(len);
        }
        SepKind::Re(re, backref) => {
            let view_subject;
            let subject = match &native_re {
                Some(subject) => subject,
                None => {
                    view_subject = Subject::text(string, split_enc, split_mapped);
                    &view_subject
                }
            };
            let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
            let mut start = 0usize;
            let mut last_null = false;
            loop {
                if start > len {
                    break;
                }
                if !re.find_spans(subject, start, &mut region)? {
                    if backref {
                        vm.clear_capture_special_variables();
                    }
                    break;
                }
                let spans = spans_of(&region);
                if backref {
                    save_spans(vm, subject, &spans, self_, MatchOrigin::Regexp(re.as_val()));
                }
                let (b0, e0) = spans[0].unwrap();
                if start == b0 && b0 == e0 {
                    if last_null {
                        let next = subject.next_char_boundary(beg);
                        push(&mut out, &mut ec, &hay[beg..next]);
                        beg = start;
                        last_null = false;
                    } else {
                        if start >= len {
                            start += 1;
                        } else {
                            start = subject.next_char_boundary(start);
                        }
                        last_null = true;
                        continue;
                    }
                } else {
                    push(&mut out, &mut ec, &hay[beg..b0]);
                    beg = e0;
                    start = e0;
                    last_null = false;
                }
                for span in spans.iter().skip(1) {
                    if let Some((bi, ei)) = *span {
                        push(&mut out, &mut ec, &hay[bi..ei]);
                    }
                }
                if lim > 0 {
                    i += 1;
                    if lim <= i {
                        break;
                    }
                }
            }
        }
    }

    // Trailing field: pushed unless the string is empty, or the limit
    // is the default (0) and nothing is left (`beg == len`).
    let trailing = len > 0 && (lim > 0 || len > beg || lim < 0);
    if trailing {
        push(&mut out, &mut ec, &hay[beg..len]);
    }

    match lfp.block() {
        Some(bh) => {
            let sep = sep_string.map(|sep| (sep, trailing));
            split_yield(vm, globals, bh, out, lim == 0, self_, sep)?;
            Ok(lfp.self_val())
        }
        None => Ok(Value::array_from_vec(out)),
    }
}

/// `split`'s block form. CRuby yields the fields as it cuts them, one
/// `SPLIT_STR` at a time, and after each runs `str_mod_check` against
/// snapshots taken before the first (ruby/ruby#20626): any change to
/// the receiver is `RuntimeError: string modified`, and so is one to a
/// String separator — checked in the String-separator walk only, and
/// not after the trailing field (`sep: Some((sep, trailing))`), as CRuby
/// checks it. With the default limit (`deferred_empties`) an empty field
/// is held back and yielded only in front of the next non-empty one, in
/// the same `SPLIT_STR`, so no check follows it. The fields here are cut
/// before the first yield, from the receiver as it was, so nothing the
/// block does can reach a buffer the walk still reads.
fn split_yield(
    vm: &mut Executor,
    globals: &mut Globals,
    bh: BlockHandler,
    fields: Vec<Value>,
    deferred_empties: bool,
    recv: Value,
    sep: Option<(Value, bool)>,
) -> Result<()> {
    let ary = Value::array_from_vec(fields);
    vm.with_temp_scope(|vm| {
        vm.temp_push(ary);
        let recv_snap = take_str_snapshot(vm, recv);
        let sep_snap = sep.map(|(sep, trailing)| (sep, take_str_snapshot(vm, sep), trailing));
        let data = vm.get_block_data(globals, bh)?;
        let count = ary.as_array().len();
        // The Array is this call's own, never handed to Ruby, so its
        // elements stay put while the block runs.
        for i in 0..count {
            let field = ary.as_array()[i];
            // Read before the yield: the block may change the field.
            let held_back = deferred_empties && field.as_rstring_inner().is_empty();
            vm.invoke_block(globals, &data, &[field])?;
            if held_back {
                continue;
            }
            recv_snap.check(recv)?;
            if let Some((sep, snap, trailing)) = &sep_snap
                && !(*trailing && i + 1 == count)
            {
                snap.check(*sep)?;
            }
        }
        Ok(())
    })
}

///
/// ### String#slice!
///
/// - slice!(nth) -> String
/// - slice!(pos, len) -> String
/// - [NOT SUPPRTED] slice!(substr) -> String
/// - slice!(regexp, nth = 0) -> String
/// - slice!(first..last) -> String
/// - slice!(first...last) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/slice=21.html]
#[monoruby_builtin]
fn slice_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    fn slice_sub(lfp: Lfp, mut lhs: String, r: std::ops::Range<usize>) -> Value {
        // Both halves keep the receiver's encoding (US-ASCII, UTF8-MAC),
        // whatever view the cut was made on.
        let enc = lfp.self_val().as_rstring_inner().encoding();
        let res = Value::string_from_inner(RStringInner::from_encoding_scanned(
            lhs[r.clone()].as_bytes(),
            enc,
        ));
        lhs.replace_range(r, "");
        *lfp.self_val().as_rstring_inner_mut() =
            RStringInner::from_encoding_scanned(lhs.as_bytes(), enc);
        res
    }
    let self_ = lfp.self_val();
    // An index or length that is not an Integer yet is converted before
    // the receiver is read, as `rb_str_slice_bang` does (`NUM2LONG` on
    // both, then the cut): its `to_int` may change the receiver. A
    // Regexp, a Range or a lone String keep their own routes below.
    let mut arg0 = lfp.arg(0);
    let mut arg1 = lfp.try_arg(1);
    if arg0.is_regex().is_none() {
        let index_form =
            arg1.is_some() || (arg0.is_range().is_none() && arg0.is_rstring().is_none());
        if index_form && arg0.try_fixnum().is_none() {
            arg0 = Value::integer(arg0.num2long(vm, globals)?);
        }
        if let Some(a1) = arg1
            && a1.try_fixnum().is_none()
        {
            arg1 = Some(Value::integer(a1.num2long(vm, globals)?));
        }
    }
    // Non-UTF-8 receiver: resolve the character index/range with the
    // encoding-aware `get_range`, return the removed substring (tagged
    // with the receiver's encoding) and splice it out byte-wise. Only
    // the Integer / Integer+len / Range forms (Regexp / String-needle
    // on non-UTF-8 remain documented follow-ups).
    // A receiver whose bytes are broken for its own encoding takes the
    // byte route too: `get_range` walks the declared encoding and
    // counts each invalid byte as one character, where rebuilding a
    // Rust `String` would just raise (CRuby's "treats invalid bytes as
    // single bytes").
    let byte_route = {
        let inner = self_.as_rstring_inner();
        !inner.encoding().is_utf8_compatible() || !inner.is_valid_encoding()
    };
    if byte_route && (arg0.try_fixnum().is_some() || arg0.is_range().is_some()) {
        let enc = self_.as_rstring_inner().encoding();
        let char_len = self_.as_rstring_inner().char_length();
        let (start, count): (usize, usize) = if let Some(i) = arg0.try_fixnum() {
            let idx = match conv_index(i, char_len) {
                Some(i) => i,
                None => return Ok(Value::nil()),
            };
            if let Some(a1) = arg1 {
                match a1.num2long(vm, globals)? {
                    l if l < 0 => return Ok(Value::nil()),
                    l => (idx, l as usize),
                }
            } else if idx < char_len {
                (idx, 1)
            } else {
                return Ok(Value::nil());
            }
        } else {
            let info = arg0.is_range().unwrap();
            let (start_raw, end_raw) = range_bounds(vm, globals, info)?;
            // `rb_range_beg_len` order again: fold the negative bounds
            // against the length first, then trim for `exclude_end`.
            match assign_range_beg_count(start_raw, end_raw, info.exclude_end(), char_len) {
                Some(v) => v,
                None => return Ok(Value::nil()),
            }
        };
        let r = self_.as_rstring_inner().get_range(start, count);
        if r.is_empty() && arg1.is_none() && arg0.try_fixnum().is_some() {
            return Ok(Value::nil());
        }
        let removed = RStringInner::from_encoding(&self_.as_rstring_inner()[r.clone()], enc);
        let empty = RStringInner::from_str_scanned("");
        replace_byte_range(globals, self_, r.start, r.end, &empty)?;
        return Ok(Value::string_from_inner(removed));
    }
    // A Regexp, over any receiver: walked as `String#[]` walks it — the
    // raw bytes under their Onigmo codec (#1377), or the UTF-8 view —
    // and the match cut out byte-wise. `$~` is over the receiver in its
    // own encoding either way (a `UTF8-MAC` one used to leave UTF-8
    // strings there).
    if let Some(re) = arg0.is_regex() {
        // The capture: a number, or a group name (String / Symbol) —
        // checked against the pattern before anything is matched.
        let (nth, members) = match arg1 {
            None => (0, None),
            Some(arg1) => {
                let name = if let Some(name) = arg1.is_rstring_inner() {
                    Some(name.as_bytes().to_vec())
                } else {
                    arg1.try_symbol()
                        .map(|sym| sym.with_ident_name(|name, _| name.as_bytes().to_vec()))
                };
                match name {
                    Some(name) => {
                        let members = re.get_group_members(&name);
                        if members.is_empty() {
                            return Err(MonorubyErr::indexerr(format!(
                                "undefined group name reference: {}",
                                String::from_utf8_lossy(&name)
                            )));
                        }
                        (0, Some(members))
                    }
                    None => (arg1.num2long(vm, globals)?, None),
                }
            }
        };
        vm.set_match_haystack(self_);
        let mut view = None;
        let subject = slice_subject(globals, self_.as_rstring_inner(), &re, true, &mut view)?;
        let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
        if !re.find_spans(&subject, 0, &mut region)? {
            vm.clear_capture_special_variables();
            return Ok(Value::nil());
        }
        let spans = spans_of(&region);
        save_spans(vm, &subject, &spans, self_, MatchOrigin::Regexp(arg0));
        let len = spans.len() as i64;
        let span = match &members {
            // The rightmost matched group sharing the name.
            Some(members) => members
                .iter()
                .rev()
                .find_map(|&idx| spans.get(idx as usize).copied().flatten()),
            None => {
                let nth = if nth >= 0 {
                    nth as usize
                } else {
                    match len + nth {
                        i if i > 0 => i as usize,
                        _ => return Ok(Value::nil()),
                    }
                };
                spans.get(nth).copied().flatten()
            }
        };
        // A group that exists and took no part in the match removes
        // nothing and answers "" (`rb_str_slice_bang` cuts `BEG(nth)`
        // for a length of zero), where `String#[]` answers nil.
        let Some((start, end)) = span else {
            if members.is_none() && nth.unsigned_abs() as usize >= spans.len() {
                return Ok(Value::nil());
            }
            return Ok(subject.chunk(None, 0..0));
        };
        // The removed text, and where it sat in the receiver's own
        // bytes: the walked bytes are those, except for a surrogate
        // image, whose characters stand for one byte each.
        let removed = subject.chunk(None, start..end);
        let (start, end) = if subject.mapped() {
            let at = |pos: usize| subject.char_index(pos);
            (at(start), at(end))
        } else {
            (start, end)
        };
        let empty = RStringInner::from_str_scanned("");
        replace_byte_range(globals, self_, start, end, &empty)?;
        return Ok(removed);
    }
    // A String: `rb_str_index` — the encodings are negotiated, then a
    // byte search aligned to the receiver's characters, whatever the
    // receiver's encoding (#1959) — and the result is a copy of the
    // *argument*, its encoding included.
    if arg1.is_none()
        && let Some(needle) = arg0.is_rstring_inner()
    {
        check_pattern_encoding_compat(self_.as_rstring_inner(), arg0, globals)?;
        let Some(pos) = char_aligned_search_fwd(self_.as_rstring_inner(), needle, 0) else {
            return Ok(Value::nil());
        };
        let removed = needle.clone();
        let empty = RStringInner::from_str_scanned("");
        replace_byte_range(globals, self_, pos, pos + removed.len(), &empty)?;
        return Ok(Value::string_from_inner(removed));
    }
    let lhs = self_.expect_string(globals)?;
    if let Some(i) = arg0.try_fixnum() {
        let index = match conv_index(i, lhs.chars().count()) {
            Some(i) => i,
            None => return Ok(Value::nil()),
        };
        if let Some(arg1) = arg1 {
            let len = match arg1.num2long(vm, globals)? {
                i if i < 0 => return Ok(Value::nil()),
                i => i as usize,
            };
            let r = get_range(&lhs, index, len);
            Ok(slice_sub(lfp, lhs, r))
        } else {
            let r = get_range(&lhs, index, 1);
            if !r.is_empty() {
                Ok(slice_sub(lfp, lhs, r))
            } else {
                Ok(Value::nil())
            }
        }
    } else if let Some(info) = arg0.is_range() {
        let char_len = lhs.chars().count();
        let (start_raw, end_raw) = range_bounds(vm, globals, info)?;
        let (start, len) =
            match assign_range_beg_count(start_raw, end_raw, info.exclude_end(), char_len) {
                Some(v) => v,
                None => return Ok(Value::nil()),
            };
        let r = get_range(&lhs, start, len);
        Ok(slice_sub(lfp, lhs, r))
    } else {
        // Anything else is an index (`NUM2LONG`) — a String with a
        // second argument included, which is a TypeError.
        let i = arg0.num2long(vm, globals)?;
        let index = match conv_index(i, lhs.chars().count()) {
            Some(i) => i,
            None => return Ok(Value::nil()),
        };
        if let Some(arg1) = arg1 {
            let len = match arg1.num2long(vm, globals)? {
                i if i < 0 => return Ok(Value::nil()),
                i => i as usize,
            };
            let r = get_range(&lhs, index, len);
            Ok(slice_sub(lfp, lhs, r))
        } else {
            let r = get_range(&lhs, index, 1);
            if !r.is_empty() {
                Ok(slice_sub(lfp, lhs, r))
            } else {
                Ok(Value::nil())
            }
        }
    }
}

/// Compute the new byte-end after `chomp(rs)`. Operates on raw
/// bytes so that strings with invalid encoding (e.g.
/// `"\xa0\xa1\n"` — invalid UTF-8 but with a literal trailing
/// `\n`) still get their separator stripped, matching CRuby.
/// The byte sequence an ASCII character occupies in `enc`. Only the
/// fixed-width UTF-16/32 forms pad it out; every other encoding
/// monoruby knows keeps ASCII where ASCII is.
fn ascii_char_bytes(enc: Encoding, ch: u8) -> Vec<u8> {
    match enc {
        Encoding::Utf16Be => vec![0, ch],
        Encoding::Utf16Le => vec![ch, 0],
        Encoding::Utf32Be => vec![0, 0, 0, ch],
        Encoding::Utf32Le => vec![ch, 0, 0, 0],
        _ => vec![ch],
    }
}

fn chomp_byte_end(bytes: &[u8], rs: &[u8], enc: Encoding) -> usize {
    // The line terminators, spelled in the receiver's encoding: the
    // separator reaching here is the ASCII default (`$/`), and CRuby
    // matches it as a *character* — `"abc\r\n".encode("utf-32be")`
    // chomps to `"abc"`, not to a stray `\0\0\0`.
    let nl = ascii_char_bytes(enc, b'\n');
    let cr = ascii_char_bytes(enc, b'\r');
    let ends_with =
        |end: usize, pat: &[u8]| end >= pat.len() && &bytes[end - pat.len()..end] == pat;
    if rs.is_empty() {
        // Paragraph mode: iteratively strip trailing `\r\n` / `\n`.
        let mut end = bytes.len();
        loop {
            let prev = end;
            while ends_with(end, &nl) && ends_with(end - nl.len(), &cr) {
                end -= cr.len() + nl.len();
            }
            if ends_with(end, &nl) {
                end -= nl.len();
            }
            if end == prev {
                break;
            }
        }
        end
    } else if rs == b"\n" {
        // Default: remove ONE trailing `\r\n` / `\n` / `\r`.
        let end = bytes.len();
        if ends_with(end, &nl) && ends_with(end - nl.len(), &cr) {
            end - nl.len() - cr.len()
        } else if ends_with(end, &nl) {
            end - nl.len()
        } else if ends_with(end, &cr) {
            end - cr.len()
        } else {
            end
        }
    } else {
        // Explicit separator: remove exactly one trailing occurrence
        // (`"abcabc".chomp("abc")` is `"abc"`, not `""`), and only when
        // it starts on a character boundary — a Shift_JIS trail byte is
        // not the ASCII character it looks like (#1458).
        let end = bytes.len();
        if end >= rs.len()
            && &bytes[end - rs.len()..end] == rs
            && enc_char_boundary(enc, bytes, end - rs.len())
        {
            end - rs.len()
        } else {
            end
        }
    }
}

///
/// ### String#chop
///
/// - chop -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/chop.html]
#[monoruby_builtin]
fn chop(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let n = chopped_length(&self_val.as_rstring_inner());
    Ok(string_substring(self_val, 0, n))
}

///
/// ### String#chop!
///
/// - chop! -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/chop=21.html]
#[monoruby_builtin]
fn chop_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_val = lfp.self_val();
    let inner = self_val.as_rstring_inner();
    if inner.is_empty() {
        return Ok(Value::nil());
    }
    let n = chopped_length(&inner);
    let trimmed = RStringInner::from_substring(inner, 0, n);
    lfp.self_val().replace_with_inner(trimmed);
    Ok(lfp.self_val())
}

/// CRuby's `chopped_length`: the receiver minus its last character —
/// found by `rb_enc_prev_char`, so a run of bytes that starts no
/// character goes with the lead it hangs off (`"ab\xE3\x81".chop` is
/// `"ab"`) — and minus a `\r` before a chopped `\n`.
fn chopped_length(inner: &RStringInner) -> usize {
    let bytes = inner.as_bytes();
    let enc = inner.encoding();
    if bytes.is_empty() {
        return 0;
    }
    let head = prev_char_head(bytes, bytes.len(), enc);
    if head > 0 && char_at_is(bytes, head, enc, b'\n') {
        let before = prev_char_head(bytes, head, enc);
        if char_at_is(bytes, before, enc, b'\r') {
            return before;
        }
    }
    head
}

/// `rb_enc_prev_char`: the head of the character before `pos` (which
/// must be past the start), by each encoding's `left_adjust_char_head`.
fn prev_char_head(bytes: &[u8], pos: usize, enc: Encoding) -> usize {
    let w = enc.unit_width();
    if w > 1 {
        // Aligned to the unit; a low surrogate joins the high one
        // before it.
        let rem = pos % w;
        if rem != 0 {
            return pos - rem;
        }
        let head = pos - w;
        if w == 2
            && head >= 2
            && let (Some(lo), Some(hi)) = (
                crate::value::rvalue::unicode_unit_at(bytes, head, enc),
                crate::value::rvalue::unicode_unit_at(bytes, head - 2, enc),
            )
            && (0xDC00..0xE000).contains(&lo)
            && (0xD800..0xDC00).contains(&hi)
        {
            return head - 2;
        }
        return head;
    }
    let s = pos - 1;
    if matches!(enc, Encoding::Utf8(_)) {
        // Back over continuation bytes to a lead.
        let mut p = s;
        while p > 0 && bytes[p] & 0xC0 == 0x80 {
            p -= 1;
        }
        return p;
    }
    if matches!(enc, Encoding::Sjis(_) | Encoding::EucJp(_)) {
        // Onigmo's `left_adjust_char_head` for the two: back over the
        // trail run to the byte after the last lead (Shift_JIS), or to
        // the lead itself (EUC-JP), then `len = enclen(p)` — the precise
        // length, which is *negative* for an incomplete or invalid
        // sequence — and `p + len > s ? p : (p += len, p + ((s - p) & ~1))`.
        // That signed step is what makes `"ab\x80".chop` (Shift_JIS)
        // drop two bytes: `0x80` is no character, so the run is paired
        // off from one byte earlier.
        let mut p = s;
        if matches!(enc, Encoding::Sjis(_)) {
            let first = |b: u8| matches!(b, 0x81..=0x9F | 0xE0..=0xFC);
            let trail = |b: u8| matches!(b, 0x40..=0x7E | 0x80..=0xFC);
            if trail(bytes[p]) {
                while p > 0 {
                    p -= 1;
                    if !first(bytes[p]) {
                        p += 1;
                        break;
                    }
                }
            }
        } else {
            p = enc_left_char_head(enc, bytes, s);
        }
        let len = mbclen_signed(bytes, p, enc);
        let (p, s) = (p as isize, s as isize);
        if p + len > s {
            return p as usize;
        }
        let p2 = p + len;
        return (p2 + ((s - p2) & !1)) as usize;
    }
    if crate::value::mbc_walker(enc).is_some() {
        // The CJK pages: the start of the last character the walk finds.
        let mut head = 0;
        let mut off = 0;
        while off < pos {
            head = off;
            off += crate::value::rvalue::char_width_at(enc, bytes, off);
        }
        return head;
    }
    s
}

/// `rb_enc_mbclen`'s precise answer as Onigmo spells it: the width of
/// a character, `-1` where none starts, `-1 - n` for a sequence that
/// wants `n` more bytes.
fn mbclen_signed(bytes: &[u8], p: usize, enc: Encoding) -> isize {
    let b = bytes[p];
    let avail = bytes.len() - p;
    let (required, single_invalid) = match enc {
        Encoding::Sjis(_) => (
            if matches!(b, 0x81..=0x9F | 0xE0..=0xFC) { 2 } else { 1 },
            matches!(b, 0x80 | 0xA0 | 0xFD..=0xFF),
        ),
        _ => (
            match b {
                0x8F => 3,
                0x8E | 0xA1..=0xFE => 2,
                _ => 1,
            },
            matches!(b, 0x80..=0x8D | 0x90..=0xA0 | 0xFF),
        ),
    };
    if required == 1 {
        return if single_invalid { -1 } else { 1 };
    }
    if avail < required {
        return -1 - (required - avail) as isize;
    }
    let trail_ok = match enc {
        Encoding::Sjis(_) => matches!(bytes[p + 1], 0x40..=0x7E | 0x80..=0xFC),
        _ => bytes[p + 1..p + required].iter().all(|t| (0xA1..=0xFE).contains(t)),
    };
    if trail_ok { required as isize } else { -1 }
}

/// Whether the character at `head` is the ASCII character `ch`.
fn char_at_is(bytes: &[u8], head: usize, enc: Encoding, ch: u8) -> bool {
    if enc.unit_width() > 1 {
        crate::value::rvalue::unicode_unit_at(bytes, head, enc) == Some(ch as u32)
    } else {
        bytes.get(head) == Some(&ch)
    }
}

///
/// ### String#chomp
///
/// - chomp(rs = $/) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/chomp.html]
#[monoruby_builtin]
fn chomp(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let arg0 = lfp.try_arg(0);
    let rs_owned;
    let rs_bytes: &[u8] = if let Some(arg0) = &arg0 {
        if arg0.is_nil() {
            // `chomp(nil)` returns a copy of `self` per CRuby — never
            // the same instance, even when there's nothing to strip.
            return Ok(lfp.self_val().dup());
        }
        rs_owned = arg0.coerce_to_rstring(vm, globals)?;
        rs_owned.as_bytes()
    } else {
        // No argument: the separator defaults to `$/` (itself "\n"
        // unless reassigned). `$/ = nil` means "never chomp".
        {
            let v = globals.rs();
            if v.is_nil() {
                return Ok(lfp.self_val().dup());
            }
            rs_owned = v.coerce_to_rstring(vm, globals)?;
            rs_owned.as_bytes()
        }
    };

    let self_ = lfp.self_val();
    // Operate on bytes so that strings whose declared encoding
    // doesn't actually parse (e.g. `"\xa0\xa1\n".chomp`) can still
    // have their trailing newline stripped.
    let inner = self_.as_rstring_inner();
    if !chomp_separator_chomps(globals, &inner, &rs_owned)? {
        return Ok(self_.dup());
    }
    let new_end = chomp_byte_end(inner.as_bytes(), rs_bytes, inner.encoding());
    // Zero-copy shared substring (CoW) for long enough results.
    Ok(string_substring(self_, 0, new_end))
}

/// The separator tests `chompped_length` runs before it compares any
/// bytes: past its `"\n"` shortcut (which looks at neither encoding)
/// the two have to meet, and a separator broken in its own encoding
/// chomps nothing at all — `"\x81A".chomp("A")` in Shift_JIS keeps its
/// trail byte, and so does `"A\xA1".chomp("\xA1")` in US-ASCII (#1458).
fn chomp_separator_chomps(
    globals: &mut Globals,
    inner: &RStringInner,
    rs: &RStringInner,
) -> Result<bool> {
    if rs.as_bytes() == b"\n" || rs.as_bytes().len() > inner.as_bytes().len() {
        return Ok(true);
    }
    check_string_encoding_compat(inner, rs, globals)?;
    Ok(rs.is_valid_encoding())
}

///
/// ### String#chomp!
///
/// - chomp!(rs = $/) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/chomp.html]
#[monoruby_builtin]
fn chomp_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let arg0 = lfp.try_arg(0);
    let rs_owned;
    let rs_bytes: &[u8] = if let Some(arg0) = &arg0 {
        if arg0.is_nil() {
            return Ok(Value::nil());
        }
        rs_owned = arg0.coerce_to_rstring(vm, globals)?;
        rs_owned.as_bytes()
    } else {
        // No argument: the separator defaults to `$/` (itself "\n"
        // unless reassigned). `$/ = nil` means "never chomp".
        {
            let v = globals.rs();
            if v.is_nil() {
                return Ok(Value::nil());
            }
            rs_owned = v.coerce_to_rstring(vm, globals)?;
            rs_owned.as_bytes()
        }
    };

    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    if !chomp_separator_chomps(globals, &inner, &rs_owned)? {
        return Ok(Value::nil());
    }
    let self_len = inner.as_bytes().len();
    let new_end = chomp_byte_end(inner.as_bytes(), rs_bytes, inner.encoding());
    if new_end == self_len {
        Ok(Value::nil())
    } else {
        let trimmed = RStringInner::from_substring(inner, 0, new_end);
        lfp.self_val().replace_with_inner(trimmed);
        Ok(lfp.self_val())
    }
}

/// The `strip` whitespace set — all ASCII, so trimming works on raw
/// bytes and is exact for every encoding (byte-oriented 8-bit
/// strings included; CRuby strips these without validating UTF-8).
const STRIP_BYTES: &[u8] = b" \n\t\x0d\x0c\x0b\x00";

/// Byte offset one past the last non-strip byte.
fn strip_end(bytes: &[u8], enc: Encoding) -> usize {
    let w = enc.unit_width();
    if w > 1 {
        // Whole code units from the end; an odd tail is no unit and
        // stays.
        let mut end = bytes.len();
        while end >= w && strip_unit(bytes, end - w, enc) {
            end -= w;
        }
        return end;
    }
    let mut end = bytes.len();
    while end > 0 && STRIP_BYTES.contains(&bytes[end - 1]) {
        end -= 1;
    }
    end
}

/// Byte offset of the first non-strip byte at or before `end`.
fn strip_start(bytes: &[u8], end: usize, enc: Encoding) -> usize {
    let w = enc.unit_width();
    let mut start = 0;
    if w > 1 {
        while start + w <= end && strip_unit(bytes, start, enc) {
            start += w;
        }
        return start;
    }
    while start < end && STRIP_BYTES.contains(&bytes[start]) {
        start += 1;
    }
    start
}

/// Whether the UTF-16 / UTF-32 code unit at `pos` is one `strip`
/// removes: the same NUL-or-whitespace set, as a character.
fn strip_unit(bytes: &[u8], pos: usize, enc: Encoding) -> bool {
    match crate::value::rvalue::unicode_unit_at(bytes, pos, enc) {
        Some(u) if u < 0x80 => STRIP_BYTES.contains(&(u as u8)),
        _ => false,
    }
}

/// CRuby `lstrip_offset` decodes the leading whitespace run plus the
/// first non-space character: an invalid character there raises
/// `ArgumentError` (`"\xDFabc".lstrip!`). Valid receivers and
/// byte-oriented encodings pass through.
fn lstrip_invalid_check(inner: &RStringInner, start: usize) -> Result<()> {
    if inner.is_valid_encoding() {
        return Ok(());
    }
    let enc = inner.encoding();
    if enc.is_wide() {
        // The first character after the whitespace is decoded too.
        return match crate::value::rvalue::unicode_unit_precise_len(inner.as_bytes(), start, enc) {
            crate::value::PreciseLen::Char(_) => Ok(()),
            _ if start >= inner.len() => Ok(()),
            _ => Err(MonorubyErr::argumenterr(format!(
                "invalid byte sequence in {}",
                enc.name()
            ))),
        };
    }
    if !enc.is_utf8_compatible() {
        return Ok(());
    }
    let bytes = &inner.as_bytes()[start..];
    match std::str::from_utf8(bytes) {
        Err(e) if e.valid_up_to() == 0 && !bytes.is_empty() => Err(MonorubyErr::argumenterr(
            format!("invalid byte sequence in {}", inner.encoding().name()),
        )),
        _ => Ok(()),
    }
}

/// CRuby `rstrip_offset` refuses to walk a broken receiver at all:
/// any invalid byte sequence raises `Encoding::CompatibilityError`
/// regardless of where it sits.
fn rstrip_broken_check(store: &Store, inner: &RStringInner) -> Result<()> {
    if inner.is_valid_encoding() {
        return Ok(());
    }
    Err(MonorubyErr::encoding_compatibility_error_with_store(
        store,
        format!("invalid byte sequence in {}", inner.encoding().name()),
    ))
}

/// Ruby 4.0's character-selector arguments for the strip family.
///
/// Each argument is a `tr`-style set — `^` negates, `a-z` is a range,
/// `\\` escapes — and a character is trimmed only when *every* set
/// contains it, the same intersection `String#count` and `#delete`
/// apply. Returns the `(start, end)` byte offsets of the kept span;
/// `left` / `right` say which ends to trim, so `#lstrip` and `#rstrip`
/// share the walk.
///
/// With no arguments this is not called at all: the no-selector form
/// strips CRuby's whitespace-plus-NUL byte set, which is what
/// [`strip_start`] / [`strip_end`] do.
fn strip_selector_offsets(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    args: Array,
    left: bool,
    right: bool,
) -> Result<(usize, usize)> {
    if args.iter().all(|a| a.is_rstring().is_some()) {
        return strip_selector_offsets_str(vm, globals, &self_val.as_rstring_inner(), args, left, right);
    }
    // A selector that is not a String is converted (`StringValue`)
    // before the receiver is read: its `to_str` may change the
    // receiver, and the walk below cuts slices out of the receiver's
    // buffer that must not outlive it. The converted Strings are rooted
    // on the temp stack, and so is the Array that carries them on.
    vm.with_temp_scope(|vm| {
        let mut strs = Vec::with_capacity(args.len());
        for a in args.iter() {
            let s = a.coerce_to_rstring(vm, globals)?.as_val();
            vm.temp_push(s);
            strs.push(s);
        }
        let converted = Value::array_from_vec(strs);
        vm.temp_push(converted);
        strip_selector_offsets_str(
            vm,
            globals,
            &self_val.as_rstring_inner(),
            converted.as_array(),
            left,
            right,
        )
    })
}

/// [`strip_selector_offsets`] once every selector is a String: nothing
/// here runs Ruby, so the slices of `inner` it takes stay valid.
fn strip_selector_offsets_str(
    vm: &mut Executor,
    globals: &mut Globals,
    inner: &RStringInner,
    args: Array,
    left: bool,
    right: bool,
) -> Result<(usize, usize)> {
    check_selector_encodings(globals, inner, args)?;
    // The units to trim, as (offset, bytes). They have to be the same
    // units the membership test below works in, or the two walks slide
    // out of step: `regex_view` maps a byte-oriented receiver one byte
    // to one char, while a UTF-8 one keeps whole characters. That is
    // the same per-byte-vs-per-character split `String#count` and
    // `#delete` have on an EUC-JP / Shift_JIS receiver (#1475).
    // Which walk applies is decided by whether the sets can be
    // compared per character at all: when they can, so must the
    // receiver be, or a Shift_JIS `"を"` is two bytes that separately
    // fail to match the character the set holds.
    let cp_sets = nonutf8_charsets(globals, inner, args)?;
    let by_byte = cp_sets.is_none() && inner.needs_byte_mapping();
    let mut pieces: Vec<(usize, &[u8])> = Vec::new();
    let mut pos = 0;
    if by_byte {
        for (i, b) in inner.as_bytes().iter().enumerate() {
            pieces.push((i, std::slice::from_ref(b)));
        }
    } else {
        for cb in inner.iter_char_bytes() {
            pieces.push((pos, cb));
            pos += cb.len();
        }
    }
    // Membership per character, in the same two flavours `String#count`
    // uses: ASCII-only sets walked over a non-UTF-8 receiver's own
    // characters, or the `regex_view` both sides are mapped into.
    let member: Vec<bool> = if let Some(sets) = cp_sets {
        let enc = inner.encoding();
        pieces
            .iter()
            .map(|(_, cb)| cp_sets_contain(&sets, enc, cb))
            .collect()
    } else {
        let strs: Vec<String> = args
            .iter()
            .map(|arg| tr_set_view(vm, globals, *arg))
            .collect::<Result<Vec<_>>>()?;
        let sets: Vec<Charset> = strs
            .iter()
            .map(|s| Charset::parse(s))
            .collect::<Result<_>>()?;
        // A valid receiver goes through `regex_view`, whose characters
        // line up one-for-one with `iter_char_bytes` and are in the
        // same space the sets were mapped into. A broken one cannot be
        // viewed at all: only its ASCII bytes can match, and the walk
        // stops at the first byte that is not a character anyway —
        // where the checks below raise, as they do without selectors.
        let view = if inner.is_valid_encoding() {
            Some(inner.regex_view()?)
        } else {
            None
        };
        match &view {
            Some(v) => v
                .chars()
                .map(|c| sets.iter().all(|s| s.contains_char(c)))
                .collect(),
            None => pieces
                .iter()
                .map(|(_, cb)| {
                    cb.len() == 1
                        && cb[0] < 0x80
                        && sets.iter().all(|s| s.contains_char(cb[0] as char))
                })
                .collect(),
        }
    };
    let mut start = 0;
    let mut end = inner.len();
    if left {
        for (i, (off, cb)) in pieces.iter().enumerate() {
            if !member.get(i).copied().unwrap_or(false) {
                break;
            }
            start = off + cb.len();
        }
        // CRuby's `lstrip_offset` decodes the first character it keeps,
        // so an invalid one there is an ArgumentError — with or without
        // selectors.
        lstrip_invalid_check(inner, start)?;
    }
    if right {
        // `rstrip_offset` refuses to walk a broken receiver at all.
        rstrip_broken_check(&globals.store, inner)?;
        for (i, (off, _)) in pieces.iter().enumerate().rev() {
            if *off < start || !member.get(i).copied().unwrap_or(false) {
                break;
            }
            end = *off;
        }
    }
    Ok((start, end))
}

/// CRuby's `rb_enc_check` between the receiver and each `tr`-style
/// selector argument, which happens before any set is parsed: a
/// selector whose encoding does not combine with the receiver's is an
/// `Encoding::CompatibilityError`, even when the receiver is UTF-8
/// (`"\u3042".count("\u3042".encode("EUC-JP"))`).
/// [`check_selector_encodings`] for `#tr` / `#tr_s`, whose two sets
/// arrive as fixed arguments rather than a rest array. CRuby checks
/// both against the receiver, so `"\u3042".tr("a", euc_jp_set)` raises
/// just as `"\u3042".tr(euc_jp_set, "x")` does.
fn check_tr_arg_encodings(
    globals: &Globals,
    recv: &RStringInner,
    from: Value,
    to: Value,
) -> Result<()> {
    for a in [from, to] {
        let Some(set) = a.is_rstring_inner() else {
            continue;
        };
        if recv.compatible_encoding(&set).is_none() {
            return Err(MonorubyErr::incompatible_encoding(
                &globals.store,
                recv.encoding(),
                set.encoding(),
            ));
        }
    }
    Ok(())
}

fn check_selector_encodings(globals: &Globals, recv: &RStringInner, args: Array) -> Result<()> {
    for a in args.iter() {
        let Some(set) = a.is_rstring_inner() else {
            continue;
        };
        if recv.compatible_encoding(&set).is_none() {
            return Err(MonorubyErr::incompatible_encoding(
                &globals.store,
                recv.encoding(),
                set.encoding(),
            ));
        }
    }
    Ok(())
}

///
/// ### String#strip
///
/// - strip -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/strip.html]
#[monoruby_builtin]
fn strip(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    let self_val = lfp.self_val();
    let args = lfp.arg(0).as_array();
    let (new_start, new_end) = if args.len() == 0 {
        let inner = self_val.as_rstring_inner();
        let bytes = inner.as_bytes();
        lstrip_invalid_check(&inner, strip_start(bytes, bytes.len(), inner.encoding()))?;
        rstrip_broken_check(&globals.store, &inner)?;
        let end = strip_end(bytes, inner.encoding());
        (strip_start(bytes, end, inner.encoding()), end)
    } else {
        strip_selector_offsets(vm, globals, self_val, args, true, true)?
    };
    // Zero-copy shared substring (CoW) for long enough results.
    Ok(string_substring(self_val, new_start, new_end))
}

///
/// ### String#strip!
///
/// - strip! -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/strip=21.html]
#[monoruby_builtin]
fn strip_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_val = lfp.self_val();
    let args = lfp.arg(0).as_array();
    let (new_start, new_end) = if args.len() == 0 {
        let inner = self_val.as_rstring_inner();
        let bytes = inner.as_bytes();
        lstrip_invalid_check(&inner, strip_start(bytes, bytes.len(), inner.encoding()))?;
        rstrip_broken_check(&globals.store, &inner)?;
        let end = strip_end(bytes, inner.encoding());
        (strip_start(bytes, end, inner.encoding()), end)
    } else {
        strip_selector_offsets(vm, globals, self_val, args, true, true)?
    };
    let inner = self_val.as_rstring_inner();
    let len = inner.len();
    if new_end - new_start == len {
        return Ok(Value::nil());
    }
    let trimmed = RStringInner::from_substring(inner, new_start, new_end);
    lfp.self_val().replace_with_inner(trimmed);
    Ok(lfp.self_val())
}

///
/// ### String#rstrip
///
/// - rstrip -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/rstrip.html]
#[monoruby_builtin]
fn rstrip(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    let self_val = lfp.self_val();
    let args = lfp.arg(0).as_array();
    let (start, new_end) = if args.len() == 0 {
        let inner = self_val.as_rstring_inner();
        rstrip_broken_check(&globals.store, &inner)?;
        (0, strip_end(inner.as_bytes(), inner.encoding()))
    } else {
        strip_selector_offsets(vm, globals, self_val, args, false, true)?
    };
    // Zero-copy shared substring (CoW) for long enough results.
    Ok(string_substring(self_val, start, new_end))
}

///
/// ### String#rstrip!
///
/// - rstrip! -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/rstrip=21.html]
#[monoruby_builtin]
fn rstrip_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_val = lfp.self_val();
    let args = lfp.arg(0).as_array();
    let (start, new_end) = if args.len() == 0 {
        let inner = self_val.as_rstring_inner();
        rstrip_broken_check(&globals.store, &inner)?;
        (0, strip_end(inner.as_bytes(), inner.encoding()))
    } else {
        strip_selector_offsets(vm, globals, self_val, args, false, true)?
    };
    let inner = self_val.as_rstring_inner();
    if new_end - start == inner.len() {
        return Ok(Value::nil());
    }
    let trimmed = RStringInner::from_substring(inner, start, new_end);
    lfp.self_val().replace_with_inner(trimmed);
    Ok(lfp.self_val())
}

///
/// ### String#lstrip
///
/// - lstrip -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/lstrip.html]
#[monoruby_builtin]
fn lstrip(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let args = lfp.arg(0).as_array();
    let (new_start, end) = if args.len() == 0 {
        let inner = self_val.as_rstring_inner();
        let bytes = inner.as_bytes();
        let start = strip_start(bytes, bytes.len(), inner.encoding());
        lstrip_invalid_check(&inner, start)?;
        (start, bytes.len())
    } else {
        strip_selector_offsets(vm, globals, self_val, args, true, false)?
    };
    // Zero-copy shared substring (CoW) for long enough results.
    Ok(string_substring(self_val, new_start, end))
}

///
/// ### String#lstrip!
///
/// - lstrip! -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/lstrip=21.html]
#[monoruby_builtin]
fn lstrip_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_val = lfp.self_val();
    let args = lfp.arg(0).as_array();
    let (new_start, end) = if args.len() == 0 {
        let inner = self_val.as_rstring_inner();
        let start = strip_start(inner.as_bytes(), inner.len(), inner.encoding());
        lstrip_invalid_check(&inner, start)?;
        (start, inner.len())
    } else {
        strip_selector_offsets(vm, globals, self_val, args, true, false)?
    };
    let inner = self_val.as_rstring_inner();
    if end - new_start == inner.len() {
        return Ok(Value::nil());
    }
    let result = RStringInner::from_substring(inner, new_start, end);
    lfp.self_val().replace_with_inner(result);
    Ok(lfp.self_val())
}

///
/// ### String#sub
///
/// - sub(pattern, replace) -> String
/// - sub(pattern) {|matched| .... } -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/sub.html]
#[monoruby_builtin]
fn sub(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    require_sub_block_or_replacement(&lfp, "sub")?;
    let self_ = lfp.self_val();
    // CRuby's `rb_str_sub` copies the receiver first and runs `sub!` on
    // the copy, so a `to_str` (or `to_hash`) of the arguments that
    // changes the receiver leaves the copy — and the answer — as the
    // receiver was. Only a call that converts an argument can tell, so
    // only that one pays for the copy.
    let converts = (lfp.arg(0).is_regex().is_none() && lfp.arg(0).is_rstring().is_none())
        || lfp
            .try_arg(1)
            .is_some_and(|a| a.is_rstring().is_none() && a.try_hash_ty().is_none());
    if converts {
        return vm.with_temp_scope(|vm| {
            let copy = Value::string_from_inner(self_.as_rstring_inner().clone());
            vm.temp_push(copy);
            let (res, _) = sub_main(vm, globals, copy, lfp, false)?;
            Ok(Value::string_from_inner(res))
        });
    }
    let (res, _) = sub_main(vm, globals, self_, lfp, false)?;
    Ok(Value::string_from_inner(res))
}

///
/// ### String#sub
///
/// - sub!(pattern, replace) -> self | nil
/// - sub!(pattern) {|matched| .... } -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/sub=21.html]
#[monoruby_builtin]
fn sub_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    require_sub_block_or_replacement(&lfp, "sub!")?;
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_ = lfp.self_val();
    let (res, changed) = sub_main(vm, globals, self_, lfp, true)?;
    self_.replace_with_inner(res);
    let res = if changed { self_ } else { Value::nil() };
    Ok(res)
}

/// `String#sub` / `#sub!` requires either a block or a replacement
/// argument. CRuby raises `ArgumentError: wrong number of arguments
/// (given 1, expected 2)` when neither is supplied.
fn require_sub_block_or_replacement(lfp: &Lfp, _name: &str) -> Result<()> {
    if lfp.try_arg(1).is_none() && lfp.block().is_none() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 1, expected 2)",
        ));
    }
    Ok(())
}

/// The one ASCII byte a `count` / `delete` / `squeeze` character-set
/// argument list denotes, when it is a single String of exactly one
/// 7-bit byte (any such byte is literal in `tr` syntax: `^`, `-` and
/// `\\` only carry meaning inside longer specs) and the receiver is
/// ASCII-only or valid UTF-8 — where an ASCII byte never occurs inside
/// a multibyte character, so a byte scan is exact. `None` sends every
/// other shape through `Charset::parse`.
fn single_ascii_byte_set(args: Array, recv: &RStringInner) -> Option<u8> {
    if args.len() != 1 {
        return None;
    }
    let set = args[0].is_rstring_inner()?;
    let bytes = set.as_bytes();
    if bytes.len() != 1 || !bytes[0].is_ascii() {
        return None;
    }
    if recv.is_ascii_only() || (recv.encoding().is_utf8_compatible() && recv.is_valid_encoding()) {
        Some(bytes[0])
    } else {
        None
    }
}

/// `sub` / `gsub` with a String pattern and a String replacement that
/// holds no backslash: a literal search over the receiver's bytes and
/// a splice, instead of compiling the escaped pattern into a Regexp
/// and running onigmo (`RegexpInner::with_coerced_regexp`). `$~` is set
/// from the (last) match span, or cleared on a miss, as the regex path
/// does; `$~.regexp` (the escaped pattern, which `gsub` attached
/// eagerly) is built only when asked for (`MatchDataInner::regexp`).
///
/// This is not merely a fast path: CRuby's `get_pat_quoted` keeps a
/// String pattern a String, so `sub` / `gsub` search literally rather
/// than through onigmo, and a broken receiver is searched instead of
/// being refused. A pattern broken in its own encoding never reaches
/// here — `check_string_pattern_valid` raised `RegexpError` for it.
/// The match has to start on a character head, which is what
/// `char_aligned_search_fwd` enforces: in Shift_JIS the second byte of
/// `"\x81A"` *is* the letter `A` (#1458).
///
/// A backslash in the replacement (`\0`, `\&`, `` \` ``, `\'` expand)
/// or a non-String replacement returns `None` and takes the regex
/// path, as does a pattern or replacement whose encoding will not
/// merge into the receiver's (the result carries the receiver's).
fn string_pattern_replace(
    vm: &mut Executor,
    self_val: Value,
    pattern: Value,
    replacement: Value,
    all: bool,
) -> Option<(RStringInner, bool)> {
    let recv = self_val.is_rstring_inner()?;
    let pat = pattern.is_rstring_inner()?;
    let rep = replacement.is_rstring_inner()?;
    let enc = recv.encoding();
    // A 7-bit piece merges into an ASCII-compatible receiver and keeps
    // its encoding; a UTF-16 / UTF-32 receiver takes only its own.
    let mergeable =
        |s: &RStringInner| s.encoding() == enc || (enc.is_ascii_compatible() && s.is_ascii_only());
    if !pat.is_valid_encoding() || !mergeable(&pat) || !mergeable(&rep) {
        return None;
    }
    let needle = pat.as_bytes();
    let rep_bytes = rep.as_bytes();
    if memchr::memchr(b'\\', rep_bytes).is_some() {
        return None;
    }
    // Where no character has an interior — an ASCII-only or valid-UTF-8
    // receiver included, since a UTF-8 lead byte never equals a
    // continuation byte — a byte search is the aligned search, and the
    // shared `Finder` walk is kept.
    let aligned_by_construction = recv.is_ascii_only()
        || !enc_has_interior(enc)
        || (enc.is_utf8_compatible() && recv.is_valid_encoding());
    if needle.is_empty() && aligned_by_construction {
        // The regex path already places an empty match at every
        // character of these; only a walked encoding needs the walk
        // below to place it, since its surrogate image is byte-wise.
        return None;
    }
    let hay = recv.as_bytes();
    let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(hay.len());
    let mut last = 0usize;
    let mut last_hit = None;
    if aligned_by_construction {
        if all {
            for hit in memchr::memmem::find_iter(hay, needle) {
                out.extend_from_slice(&hay[last..hit]);
                out.extend_from_slice(rep_bytes);
                last = hit + needle.len();
                last_hit = Some(hit);
            }
        } else if let Some(hit) = memchr::memmem::find(hay, needle) {
            out.extend_from_slice(&hay[..hit]);
            out.extend_from_slice(rep_bytes);
            last = hit + needle.len();
            last_hit = Some(hit);
        }
    } else {
        let mut from = 0usize;
        while let Some(hit) = char_aligned_search_fwd(&recv, &pat, from) {
            out.extend_from_slice(&hay[last..hit]);
            out.extend_from_slice(rep_bytes);
            last = hit + needle.len();
            last_hit = Some(hit);
            if !all {
                break;
            }
            if !needle.is_empty() {
                from = last;
            } else if hit >= hay.len() {
                // An empty pattern matches at every character head and
                // once at the end; the walk steps a character on.
                break;
            } else {
                from = hit + crate::value::rvalue::char_width_at(enc, hay, hit);
            }
        }
    }
    out.extend_from_slice(&hay[last..]);
    let res = RStringInner::from_encoding_scanned(&out, enc);
    match last_hit {
        Some(hit) => {
            vm.save_capture_span(self_val, hit, hit + needle.len());
            Some((res, true))
        }
        None => {
            vm.clear_capture_special_variables();
            Some((res, false))
        }
    }
}

fn sub_main(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    lfp: Lfp,
    bang: bool,
) -> Result<(RStringInner, bool)> {
    // The temp stack roots a pattern [`quoted_pattern`] converts.
    vm.with_temp_scope(|vm| sub_main_inner(vm, globals, self_val, lfp, bang))
}

/// `get_pat_quoted`'s conversion: a pattern that is neither a Regexp nor
/// a String becomes the String its `to_str` answers, pushed on the temp
/// stack (the caller's temp scope pops it). It has to run before a view
/// of the receiver is taken: the `to_str` may change the receiver, and
/// the view would then read a buffer the change freed.
fn quoted_pattern(vm: &mut Executor, globals: &mut Globals, pattern: Value) -> Result<Value> {
    if pattern.is_regex().is_some() || pattern.is_rstring().is_some() {
        return Ok(pattern);
    }
    let pattern = pattern.coerce_to_pattern_string(vm, globals)?;
    vm.temp_push(pattern);
    Ok(pattern)
}

fn sub_main_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    lfp: Lfp,
    bang: bool,
) -> Result<(RStringInner, bool)> {
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_val);
    // CRuby's `get_pat_quoted` refuses a pattern that is broken in
    // its own encoding *before* it is compared with the subject's, so
    // `"\u3042".sub("\x81".force_encoding("Shift_JIS"), "z")` is a
    // `RegexpError`, not an `Encoding::CompatibilityError` about the
    // two encodings. `gsub_main` and `scan` already run in that order.
    check_string_pattern_valid(lfp.arg(0))?;
    check_pattern_encoding_compat(&self_val.as_rstring_inner(), lfp.arg(0), globals)?;
    if let Some(arg1) = lfp.try_arg(1) {
        if arg1.try_hash_ty().is_some() {
            let pattern = quoted_pattern(vm, globals, lfp.arg(0))?;
            let (subject, view) = pattern_subject(globals, self_val, pattern)?;
            let res = RegexpInner::replace_one_hash(
                vm, globals, pattern, &subject, self_val, arg1, bang,
            );
            decode_replaced(res, &subject, view)
        } else {
            let (mapped, _) = pattern_mode(globals, self_val, lfp.arg(0))?;
            if mapped {
                // The surrogate-space replace cannot settle the encoding
                // piece by piece; the receiver has 8-bit content, so a
                // replacement it cannot merge with is refused up front.
                //
                // The `&str` path below settles it per piece instead,
                // which is what CRuby does — `"a\xffb".b.gsub(/\xff/n,
                // "é")` keeps only the replacement's non-ASCII and
                // comes back UTF-8. It does not yet tell two members of
                // the UTF-8 family apart, so a UTF-8 replacement into a
                // `UTF8-MAC` receiver merges where CRuby refuses
                // (#1562, left over).
                check_replacement_encoding_compat(globals, self_val, arg1)?;
            }
            if let Some(res) = string_pattern_replace(vm, self_val, lfp.arg(0), arg1, false) {
                return Ok(res);
            }
            let replace = replacement_view(vm, globals, arg1, mapped)?;
            // The replacement's `to_str`, then the pattern's, as
            // `rb_str_sub_bang` converts them.
            let pattern = quoted_pattern(vm, globals, lfp.arg(0))?;
            // Borrow after the coercions above (a user `to_str` could
            // mutate the receiver); the replacement loop runs no Ruby,
            // so the borrow stays valid for its duration.
            let (subject, view) = pattern_subject(globals, self_val, pattern)?;
            let res = RegexpInner::replace_one(vm, globals, pattern, &subject, self_val, &replace);
            decode_replaced(res, &subject, view)
        }
    } else {
        match lfp.block() {
            None => Err(MonorubyErr::runtimeerr("Currently, not supported.")),
            Some(bh) => {
                let pattern = quoted_pattern(vm, globals, lfp.arg(0))?;
                let (subject, view) = pattern_subject(globals, self_val, pattern)?;
                let res = RegexpInner::replace_one_block(
                    vm,
                    globals,
                    pattern,
                    &subject,
                    self_val,
                    bh,
                    bang,
                );
                decode_replaced(res, &subject, view)
            }
        }
    }
}

/// CRuby's `mustnot_broken`: character work on a receiver that is
/// broken *under its own encoding* is refused before the method runs.
///
/// monoruby's equivalent used to be `regex_view`'s UTF-8 check, which
/// only ever fired for UTF-8 (and US-ASCII, whose bytes it reads as
/// UTF-8) — an EUC-JP / Shift_JIS / Emacs-Mule receiver walked on
/// happily and answered for bytes that are not characters in it.
fn mustnot_broken(inner: &RStringInner) -> Result<()> {
    if inner.is_valid_encoding() {
        return Ok(());
    }
    Err(MonorubyErr::argumenterr(format!(
        "invalid byte sequence in {}",
        inner.encoding().name()
    )))
}

/// True for the encodings a character can span more than one byte in —
/// the ones monoruby walks itself, plus UTF-8. CRuby's
/// `single_byte_optimizable` receivers (US-ASCII, BINARY, ISO-8859-N)
/// take a byte path in `#tr`, `#squeeze` and the case-mapping family,
/// which never looks at a character, so a broken one is not refused
/// there.
fn multibyte_encoding(enc: crate::value::Encoding) -> bool {
    matches!(enc, crate::value::Encoding::Utf8(_))
        || enc.is_wide()
        || crate::value::mbc_walker(enc).is_some()
}

/// [`mustnot_broken`] for the methods CRuby only refuses when the
/// receiver's encoding actually has multi-byte characters.
fn mustnot_broken_multibyte(inner: &RStringInner) -> Result<()> {
    if !multibyte_encoding(inner.encoding()) {
        return Ok(());
    }
    mustnot_broken(inner)
}

/// The case-mapping family words the same refusal differently — the
/// message comes from `rb_str_casemap`, not from the encoding check.
fn casemap_mustnot_broken(store: &Store, inner: &RStringInner) -> Result<()> {
    // `str_true_enc`: a dummy encoding has no characters to map.
    check_dummy_enc(store, inner)?;
    if !multibyte_encoding(inner.encoding()) || inner.is_valid_encoding() {
        return Ok(());
    }
    Err(MonorubyErr::argumenterr("input string invalid"))
}

/// `rb_str_check_dummy_enc`: a character operation on a string of a
/// dummy encoding (UTF-7, ISO-2022-JP, the BOM-carrying UTF-16 /
/// UTF-32) — the encoding has no characters to operate on.
fn check_dummy_enc(store: &Store, inner: &RStringInner) -> Result<()> {
    let enc = inner.encoding();
    if crate::value::transcode::is_cruby_dummy_name(enc.name()) {
        return Err(MonorubyErr::encoding_compatibility_error_with_store(
            store,
            format!("incompatible encoding with this operation: {}", enc.name()),
        ));
    }
    Ok(())
}

/// `rb_must_asciicompat`: the parsers that read ASCII digits refuse a
/// receiver whose encoding is not ASCII-compatible.
fn must_ascii_compatible(store: &Store, inner: &RStringInner) -> Result<()> {
    let enc = inner.encoding();
    if enc.is_ascii_compatible() {
        return Ok(());
    }
    Err(MonorubyErr::encoding_compatibility_error_with_store(
        store,
        format!("ASCII incompatible encoding: {}", enc.name()),
    ))
}

/// How a pattern operation walks the receiver `self_val` with the pattern
/// `pattern`: `(mapped, native)` — `mapped` when the receiver has 8-bit
/// content in a byte-oriented encoding Onigmo has no codec for (or the
/// pattern is not a Regexp), so the walk runs in `regex_view`'s
/// surrogate space; `native` when it has a codec and the pattern is a
/// Regexp, so the walk runs on the raw bytes (#1377).
fn pattern_mode(
    globals: &Globals,
    self_val: Value,
    pattern: Value,
) -> Result<(bool, Option<onigmo_regex::OnigmoEncoding>)> {
    let inner = self_val.as_rstring_inner();
    // `rb_reg_prepare_enc` runs for every Regexp pattern, whatever view
    // the subject is then walked through: a UTF-16 receiver meets an
    // ASCII regexp as an encoding clash, not as bytes that are no
    // UTF-8.
    if let Some(re) = pattern.is_regex() {
        super::regexp::check_match_encoding(&globals.store, &re, &inner)?;
    }
    if pattern.is_regex().is_some()
        && let Some(native) = RegexpInner::native_codec_for(&inner)
    {
        return Ok((false, Some(native)));
    }
    if !inner.needs_byte_mapping() {
        return Ok((false, None));
    }
    Ok((true, None))
}

/// The `Subject` a pattern operation walks (see [`pattern_mode`]), and
/// the surrogate view it borrows when it is mapped. The receiver's
/// buffer must not be reallocated while the subject is in use.
fn pattern_subject(
    globals: &Globals,
    self_val: Value,
    pattern: Value,
) -> Result<(Subject<'static>, Option<std::borrow::Cow<'static, str>>)> {
    // SAFETY: the RStringInner lives on the GC heap for as long as the
    // receiver is reachable, which it is throughout the pattern
    // operation (its frame holds it); the `'static` only frees the
    // borrow from the `Value` handle. The caller must not let the
    // receiver's buffer be reallocated while the subject is in use.
    let inner: &'static RStringInner = unsafe {
        std::mem::transmute::<&RStringInner, &'static RStringInner>(self_val.as_rstring_inner())
    };
    // A Regexp pattern walks characters, so a broken receiver is refused
    // — on the native-bytes path too, which Onigmo would otherwise walk
    // happily. A String pattern is a literal search CRuby serves on
    // broken bytes as well.
    if pattern.is_regex().is_some() {
        mustnot_broken(inner)?;
    }
    match pattern_mode(globals, self_val, pattern)? {
        (_, Some(native)) => Ok((Subject::bytes(inner, native), None)),
        (_, None) => {
            let view = inner.regex_view()?;
            // SAFETY of the lifetime: the view lives in the returned
            // tuple, which outlives the subject that borrows it; the
            // caller drops both together (`decode_replaced`).
            let text: &'static str = unsafe { std::mem::transmute::<&str, &'static str>(&view) };
            Ok((Subject::of(text, inner), Some(view)))
        }
    }
}

/// The result of a replace over `subject`, decoded back to the
/// receiver's bytes when the walk ran in surrogate space (a valid-UTF-8
/// image whose U+00XX scalars stand for the receiver's raw bytes). Any
/// other walk built its result in the receiver's own encoding, or in
/// the one a replacement settled (`EncBuf`), and is taken as it is.
fn decode_replaced(
    res: Result<(RStringInner, bool)>,
    subject: &Subject,
    view: Option<std::borrow::Cow<'_, str>>,
) -> Result<(RStringInner, bool)> {
    let (mut res, changed) = res?;
    if subject.mapped() {
        if let Ok(s) = std::str::from_utf8(res.as_bytes()) {
            res = RStringInner::from_mapped_utf8(s, subject.encoding());
        }
    }
    drop(view);
    Ok((res, changed))
}

/// Resolve the explicit replacement argument of `sub`/`gsub` (a String,
/// or anything with a `#to_str`) to the template the splice machinery
/// consumes: the String as it is — its bytes under its own encoding, so
/// a BINARY template with 8-bit content is spliced as those bytes and
/// the result takes its encoding over a 7-bit receiver (#1378). In
/// surrogate (`mapped`) mode the raw bytes are forward-mapped instead,
/// so they splice as U+00XX characters and survive the final decode.
fn replacement_view(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
    mapped: bool,
) -> Result<RStringInner> {
    let template = |inner: &RStringInner| {
        if mapped {
            RStringInner::from_string_scanned(crate::value::rvalue::map_bytes_to_utf8(
                inner.as_bytes(),
            ))
        } else {
            inner.clone()
        }
    };
    if let Some(inner) = arg.is_rstring_inner() {
        return Ok(template(inner));
    }
    if let Some(result) = crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_STR)? {
        if let Some(inner) = result.is_rstring_inner() {
            return Ok(template(inner));
        }
    }
    // Not a String and no usable `#to_str`: the coercion's own error.
    Ok(RStringInner::from_string_scanned(
        arg.coerce_to_str(vm, globals)?,
    ))
}

/// Raise `Encoding::CompatibilityError` if `self_val` (the receiver
/// of `String#[]=`, or of `gsub`/`sub` when it has 8-bit content in a
/// byte-oriented encoding) and `replacement` (the explicit replacement
/// String) have incompatible encodings. A receiver `splice_all` can
/// settle piece by piece does not go through this: CRuby lets a 7-bit
/// receiver take a BINARY replacement, and a miss never raises.
fn check_replacement_encoding_compat(
    globals: &Globals,
    self_val: Value,
    replacement: Value,
) -> Result<()> {
    let lhs = match self_val.is_rstring_inner() {
        Some(s) => s,
        None => return Ok(()),
    };
    let rhs = match replacement.is_rstring_inner() {
        Some(s) => s,
        None => return Ok(()),
    };
    if lhs.compatible_encoding(rhs).is_some() {
        return Ok(());
    }
    Err(MonorubyErr::incompatible_encoding(
        &globals.store,
        lhs.encoding(),
        rhs.encoding(),
    ))
}

///
/// ### String#gsub
///
/// - gsub(pattern, replace) -> String
/// - gsub(pattern) {|matched| .... } -> String
/// - gsub(pattern) -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/gsub.html]
#[monoruby_builtin]
fn gsub(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    if lfp.try_arg(1).is_none() && lfp.block().is_none() {
        // `gsub(pattern)` with no block returns an Enumerator that
        // yields each match — CRuby's Enumerator-or-block dispatch.
        return vm.generate_enumerator(
            IdentId::get_id("gsub"),
            lfp.self_val(),
            vec![lfp.arg(0)],
            pc,
        );
    }
    let self_ = lfp.self_val();
    if native_gsub_block_miss(vm, globals, self_, lfp)? {
        let s = self_.as_rstring_inner();
        return Ok(Value::string_from_inner(
            RStringInner::from_encoding_scanned(s.as_bytes(), s.encoding()),
        ));
    }
    let (res, _) = gsub_main(vm, globals, self_, lfp)?;
    Ok(Value::string_from_inner(res))
}

/// The block form of `gsub` / `gsub!` on a subject in a non-UTF-8
/// encoding Onigmo has a native codec for (BINARY with 8-bit content,
/// EUC-JP, ...) whose pattern does not match at all — the common shape
/// of a normalizing `gsub!(/escapes/) { … }` over parsed tokens: decided
/// on the raw bytes, so a miss costs no surrogate view of the subject
/// (which the replace machinery builds, matches, and decodes back).
/// `true` means "no match, the result is the subject unchanged"; `$~` is
/// cleared as the replace machinery would.
fn native_gsub_block_miss(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    lfp: Lfp,
) -> Result<bool> {
    if lfp.try_arg(1).is_some() || lfp.block().is_none() {
        return Ok(false);
    }
    let Some(re) = lfp.arg(0).is_regex() else {
        return Ok(false);
    };
    let s = self_val.as_rstring_inner();
    if !s.needs_byte_mapping() {
        return Ok(false);
    }
    let Some(enc) = RegexpInner::onigmo_encoding_for(s.encoding()) else {
        return Ok(false);
    };
    super::regexp::check_match_encoding(&globals.store, &re, &s)?;
    if re.match_pred_bytes(s.as_bytes(), enc, 0)? {
        return Ok(false);
    }
    vm.clear_capture_special_variables();
    Ok(true)
}

///
/// ### String#gsub!
///
/// - gsub!(pattern, replace) -> self | nil
/// - gsub!(pattern) {|matched| .... } -> self | nil
/// - gsub!(pattern) -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/gsub=21.html]
#[monoruby_builtin]
fn gsub_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    if lfp.try_arg(1).is_none() && lfp.block().is_none() {
        return vm.generate_enumerator(
            IdentId::get_id("gsub!"),
            lfp.self_val(),
            vec![lfp.arg(0)],
            pc,
        );
    }
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_ = lfp.self_val();
    if native_gsub_block_miss(vm, globals, self_, lfp)? {
        return Ok(Value::nil());
    }
    let (res, changed) = gsub_main(vm, globals, self_, lfp)?;
    self_.replace_with_inner(res);
    let res = if changed { self_ } else { Value::nil() };
    Ok(res)
}

/// The characters of `bytes` under `enc`, as `(start, len, valid)`.
/// A run of bytes that starts no character is reported as invalid, one
/// ill-formed piece at a time, the way `#inspect` cuts them.
pub(crate) fn pattern_pieces(enc: crate::value::Encoding, bytes: &[u8]) -> Vec<(usize, usize, bool)> {
    let mut pieces = vec![];
    if let Some((max_len, precise)) = crate::value::mbc_walker(enc) {
        let base = bytes.as_ptr() as usize;
        let _ = crate::value::rvalue::walk_mbc_with(
            bytes,
            max_len,
            precise,
            crate::value::rvalue::IllFormed::Byte,
            |piece| {
            let (b, valid) = match piece {
                crate::value::rvalue::MbcPiece::Char(b) => (b, true),
                crate::value::rvalue::MbcPiece::Bad(b) => (b, false),
            };
                pieces.push((b.as_ptr() as usize - base, b.len(), valid));
                Ok(())
            },
        );
        return pieces;
    }
    if enc.is_utf8_compatible() && enc != crate::value::Encoding::UsAscii {
        let mut pos = 0;
        while pos < bytes.len() {
            let (good, bad) = match std::str::from_utf8(&bytes[pos..]) {
                Ok(s) => (s, 0),
                Err(e) => (
                    // SAFETY: `valid_up_to` is exactly how far the
                    // slice does decode.
                    unsafe { std::str::from_utf8_unchecked(&bytes[pos..pos + e.valid_up_to()]) },
                    e.error_len().unwrap_or(bytes.len() - pos - e.valid_up_to()),
                ),
            };
            for c in good.chars() {
                pieces.push((pos, c.len_utf8(), true));
                pos += c.len_utf8();
            }
            if bad > 0 {
                pieces.push((pos, bad, false));
                pos += bad;
            }
        }
        return pieces;
    }
    // Every other encoding gives each byte a character, US-ASCII
    // included — where a byte outside ASCII is the broken one, and is
    // escaped singly rather than as the UTF-8 character it may spell.
    for (i, b) in bytes.iter().enumerate() {
        pieces.push((i, 1, *b < 0x80));
    }
    pieces
}

/// CRuby renders the offending pattern as `rb_reg_expr_str` renders a
/// Regexp source, which is not `String#inspect`: a bare `/` takes a
/// backslash, a backslash makes whatever follows literal, printable
/// ASCII (`\t`..`\r` included) stands for itself, and everything else
/// is escaped by value — `\uXXXX` in a Unicode encoding and `\x{...}`
/// of the raw bytes elsewhere, with `\xHH` per byte for the bytes that
/// start no character at all.
pub(super) fn regexp_source_desc(pat: &RStringInner) -> String {
    // `None`: nothing is shown verbatim, which is what an error message
    // wants — it is built as a Rust `String` and has no encoding to
    // carry the pattern's raw bytes in.
    String::from_utf8_lossy(&regexp_source_desc_bytes(
        pat.as_bytes(),
        pat.encoding(),
        None,
    ))
    .into_owned()
}

/// [`regexp_source_desc`] as the bytes CRuby would write, and with
/// `rb_reg_desc`'s own rule about what to escape: a character the
/// *result* encoding can show is copied raw, which for a pattern in
/// that encoding means its own bytes come back out (#1516). `resenc`
/// is `None` where there is no result encoding to compare against and
/// everything non-ASCII is escaped.
pub(crate) fn regexp_source_desc_bytes(
    bytes: &[u8],
    enc: crate::value::Encoding,
    resenc: Option<crate::value::Encoding>,
) -> Vec<u8> {
    use crate::value::Encoding as E;
    // The four encodings with a code unit wider than a byte — not the
    // BOM-carrying dummies `is_wide` also answers for, whose bytes
    // CRuby escapes one by one (`/\xFE\xFF\x00b/`).
    if enc.unit_width() > 1 {
        return wide_regexp_source_desc_bytes(bytes, enc, resenc);
    }
    let unicode = matches!(
        enc,
        E::Utf8(_) | E::Utf16Le | E::Utf16Be | E::Utf32Le | E::Utf32Be
    );
    // CRuby shows a character as itself when the result encoding is the
    // pattern's own; otherwise it escapes it by value. And it decides
    // that for the whole source at once: it is copied raw only when
    // nothing in it needs escaping — every character valid, every ASCII
    // one printable and no bare `/` — and once something does, every
    // non-ASCII character is escaped too (`/\u3042\//`, #2248).
    let all_pieces = pattern_pieces(enc, bytes);
    if resenc == Some(enc)
        && enc.is_ascii_compatible()
        && all_pieces.iter().all(|&(start, len, valid)| {
            let b = bytes[start];
            valid && (len > 1 || b >= 0x80 || (0x20..=0x7e).contains(&b) && b != b'/')
        })
    {
        return bytes.to_vec();
    }
    let printable = |b: u8| (0x09..=0x0d).contains(&b) || (0x20..=0x7e).contains(&b);
    let mut out: Vec<u8> = Vec::new();
    let mut pieces = all_pieces.into_iter();
    while let Some((start, len, valid)) = pieces.next() {
        if !valid {
            for b in &bytes[start..start + len] {
                out.extend_from_slice(format!("\\x{b:02X}").as_bytes());
            }
            continue;
        }
        if len == 1 && bytes[start] < 0x80 {
            match bytes[start] {
                b'\\' => {
                    // A backslash makes whatever follows literal, so
                    // CRuby copies the next character's raw bytes.
                    out.push(b'\\');
                    if let Some((s2, l2, _)) = pieces.next() {
                        out.extend_from_slice(&bytes[s2..s2 + l2]);
                    }
                }
                b'/' => out.extend_from_slice(b"\\/"),
                b if printable(b) => out.push(b),
                b => out.extend_from_slice(format!("\\x{b:02X}").as_bytes()),
            }
            continue;
        }
        // The value CRuby escapes is the codepoint in a Unicode
        // encoding and the raw bytes packed big-endian in any other.
        let value: u32 = if unicode {
            std::str::from_utf8(&bytes[start..start + len])
                .ok()
                .and_then(|s| s.chars().next())
                .map_or(0xfffd, u32::from)
        } else {
            bytes[start..start + len]
                .iter()
                .fold(0u32, |acc, b| (acc << 8) | u32::from(*b))
        };
        out.extend_from_slice(
            match (unicode, value) {
                (true, v) if v < 0x10000 => format!("\\u{v:04X}"),
                (true, v) => format!("\\u{{{v:X}}}"),
                (false, v) if v < 0x100 => format!("\\x{v:02X}"),
                (false, v) => format!("\\x{{{v:X}}}"),
            }
            .as_bytes(),
        );
    }
    out
}

/// Append the source as `Regexp#to_s` writes it to `out`: `rb_reg_expr_str` with no
/// result encoding. A character is copied as its own bytes, so the
/// answer stays in the pattern's encoding, but a bare `/` takes a
/// backslash, a control character that is not whitespace is `\xHH`,
/// and so is each byte that starts no character (#2255).
pub(crate) fn regexp_to_s_source_bytes(
    out: &mut Vec<u8>,
    bytes: &[u8],
    enc: crate::value::Encoding,
) {
    let printable = |b: u8| (0x09..=0x0d).contains(&b) || (0x20..=0x7e).contains(&b);
    // Every byte is a character of BINARY, the high ones included.
    let binary = enc == crate::value::Encoding::Ascii8;
    // One pass: is there an ASCII byte to escape, and a non-ASCII one?
    let (mut escape, mut high) = (false, false);
    for &b in bytes {
        if b >= 0x80 {
            high = true;
        } else if b == b'/' || !printable(b) {
            escape = true;
            break;
        }
    }
    // With nothing to escape among the ASCII bytes, what remains to look
    // at is whether every multibyte character is whole.
    if !escape
        && (!high || binary || pattern_pieces(enc, bytes).iter().all(|&(_, _, valid)| valid))
    {
        out.extend_from_slice(bytes);
        return;
    }
    let mut pieces = pattern_pieces(enc, bytes).into_iter();
    while let Some((start, len, valid)) = pieces.next() {
        if !valid && !(binary && len == 1) {
            for b in &bytes[start..start + len] {
                out.extend_from_slice(format!("\\x{b:02X}").as_bytes());
            }
            continue;
        }
        if len == 1 && bytes[start] < 0x80 {
            match bytes[start] {
                b'\\' => {
                    out.push(b'\\');
                    if let Some((s2, l2, _)) = pieces.next() {
                        out.extend_from_slice(&bytes[s2..s2 + l2]);
                    }
                }
                b'/' => out.extend_from_slice(b"\\/"),
                b if printable(b) => out.push(b),
                b => out.extend_from_slice(format!("\\x{b:02X}").as_bytes()),
            }
            continue;
        }
        out.extend_from_slice(&bytes[start..start + len]);
    }
}

/// [`regexp_source_desc_bytes`] for a UTF-16 / UTF-32 pattern, as
/// `rb_reg_expr_str` walks it: an ASCII character is copied as its own
/// bytes — NUL units included, which is what CRuby writes — a `/` takes
/// a backslash, a backslash makes the next character literal, a control
/// character is `\xHH` of its value, and a non-ASCII character the
/// result encoding cannot show is `\uXXXX`. A unit that starts no
/// character is `\xHH` per byte.
fn wide_regexp_source_desc_bytes(
    bytes: &[u8],
    enc: crate::value::Encoding,
    resenc: Option<crate::value::Encoding>,
) -> Vec<u8> {
    let showable = resenc == Some(enc);
    let mut out: Vec<u8> = Vec::new();
    let mut pos = 0;
    let char_len = |pos: usize| match crate::value::precise_mbclen(enc, bytes, pos) {
        PreciseLen::Char(n) => Some(n),
        _ => None,
    };
    while pos < bytes.len() {
        let Some(n) = char_len(pos) else {
            let w = enc.unit_width().min(bytes.len() - pos);
            for b in &bytes[pos..pos + w] {
                out.extend_from_slice(format!("\\x{b:02X}").as_bytes());
            }
            pos += w;
            continue;
        };
        let ch = &bytes[pos..pos + n];
        pos += n;
        let cp = crate::value::enc_codepoint(enc, ch).unwrap_or(0xFFFD);
        if cp < 0x80 {
            match cp as u8 {
                b'\\' => {
                    out.extend_from_slice(ch);
                    if pos < bytes.len() {
                        let m = char_len(pos).unwrap_or(enc.unit_width().min(bytes.len() - pos));
                        out.extend_from_slice(&bytes[pos..pos + m]);
                        pos += m;
                    }
                }
                b'/' => {
                    out.push(b'\\');
                    out.extend_from_slice(ch);
                }
                b if (0x20..=0x7e).contains(&b) || (0x09..=0x0d).contains(&b) => {
                    out.extend_from_slice(ch)
                }
                b => out.extend_from_slice(format!("\\x{b:02X}").as_bytes()),
            }
        } else if showable {
            out.extend_from_slice(ch);
        } else if cp < 0x10000 {
            out.extend_from_slice(format!("\\u{cp:04X}").as_bytes());
        } else {
            out.extend_from_slice(format!("\\u{{{cp:X}}}").as_bytes());
        }
    }
    out
}

/// CRuby turns a String pattern into a Regexp (`get_pat`, and
/// `get_pat_quoted` with its `check` flag set), so a pattern that is
/// broken in its own encoding is refused there rather than searched
/// for: `s.sub("\x81".force_encoding("Shift_JIS"), "z")` raises
/// `RegexpError: invalid multibyte character: /\x81/`.
fn check_string_pattern_valid(pattern: Value) -> Result<()> {
    let Some(pat) = pattern.is_rstring_inner() else {
        return Ok(());
    };
    if pat.is_valid_encoding() {
        return Ok(());
    }
    Err(MonorubyErr::regexerr(format!(
        "invalid multibyte character: /{}/",
        regexp_source_desc(&pat)
    )))
}

fn gsub_main(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    lfp: Lfp,
) -> Result<(RStringInner, bool)> {
    // The temp stack roots a pattern [`quoted_pattern`] converts.
    vm.with_temp_scope(|vm| gsub_main_inner(vm, globals, self_val, lfp))
}

fn gsub_main_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    lfp: Lfp,
) -> Result<(RStringInner, bool)> {
    check_string_pattern_valid(lfp.arg(0))?;
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_val);
    check_pattern_encoding_compat(&self_val.as_rstring_inner(), lfp.arg(0), globals)?;
    let self_enc = self_val.as_rstring_inner().encoding();
    let self_mapped = self_val.as_rstring_inner().needs_byte_mapping();
    if let Some(arg1) = lfp.try_arg(1) {
        if arg1.try_hash_ty().is_some() {
            // Hash form: a miss runs the hash's `default` (a default
            // proc, or a redefinition), which may mutate the receiver,
            // so pass the live receiver and let `replace_all_hash`
            // decide whether it can match in place or needs a frozen
            // snapshot.
            let res = RegexpInner::replace_all_hash(vm, globals, lfp.arg(0), self_val, arg1);
            decode_replaced_all(res, self_mapped, self_enc, globals, self_val, lfp.arg(0))
        } else {
            let (mapped, _) = pattern_mode(globals, self_val, lfp.arg(0))?;
            if mapped {
                // As in `sub_main`: the surrogate-space replace cannot
                // settle the encoding piece by piece.
                check_replacement_encoding_compat(globals, self_val, arg1)?;
            }
            if let Some(res) = string_pattern_replace(vm, self_val, lfp.arg(0), arg1, true) {
                return Ok(res);
            }
            let replace = replacement_view(vm, globals, arg1, mapped)?;
            // The replacement's `to_str`, then the pattern's, as
            // `str_gsub` converts them.
            let pattern = quoted_pattern(vm, globals, lfp.arg(0))?;
            // Borrow after the coercions (a `to_str` could mutate the
            // receiver); the string-replacement loop runs no Ruby, so
            // the borrow stays valid for its duration.
            let (subject, view) = pattern_subject(globals, self_val, pattern)?;
            let res = RegexpInner::replace_all(vm, globals, pattern, &subject, self_val, &replace);
            decode_replaced(res, &subject, view)
        }
    } else {
        match lfp.block() {
            None => Err(MonorubyErr::runtimeerr("Currently, not supported.")),
            Some(bh) => {
                let res = RegexpInner::replace_all_block(vm, globals, lfp.arg(0), self_val, bh);
                decode_replaced_all(res, self_mapped, self_enc, globals, self_val, lfp.arg(0))
            }
        }
    }
}

/// [`decode_replaced`] for the walks that snapshot the receiver
/// themselves (`replace_all_block`, `replace_all_hash`): they ran in
/// surrogate space exactly when [`pattern_mode`] says so.
fn decode_replaced_all(
    res: Result<(RStringInner, bool)>,
    self_mapped: bool,
    self_enc: Encoding,
    globals: &Globals,
    self_val: Value,
    pattern: Value,
) -> Result<(RStringInner, bool)> {
    let (mut res, changed) = res?;
    if let (true, _) = pattern_mode(globals, self_val, pattern)?
        && self_mapped
        && let Ok(s) = std::str::from_utf8(res.as_bytes())
    {
        res = RStringInner::from_mapped_utf8(s, self_enc);
    }
    Ok((res, changed))
}

/// Every character-aligned occurrence of `needle` in `inner`, as
/// `(start, end)` byte spans, or `None` when this receiver / needle
/// pair is not one this literal walk serves (the regex path takes it).
///
/// Only the encodings monoruby walks itself need it — elsewhere every
/// byte is a character, so a byte search cannot land inside one — and
/// only a valid receiver and needle, since CRuby turns a String pattern
/// into a Regexp and refuses broken bytes there.
fn char_aligned_scan(inner: &RStringInner, needle: &RStringInner) -> Option<Vec<(usize, usize)>> {
    let enc = inner.encoding();
    // UTF-16 / UTF-32 are here for another reason than alignment: the
    // regexp path quotes a String pattern through `regex_view`, which
    // has no view of them (#1978).
    let wide = matches!(
        enc,
        Encoding::Utf16Le | Encoding::Utf16Be | Encoding::Utf32Le | Encoding::Utf32Be
    );
    if !(crate::value::mbc_walker(enc).is_some() || wide)
        || !inner.is_valid_encoding()
        || !needle.is_valid_encoding()
        || !(needle.encoding() == enc || (enc.is_ascii_compatible() && needle.is_ascii_only()))
    {
        return None;
    }
    let hay = inner.as_bytes();
    let n = needle.as_bytes();
    let mut hits = vec![];
    let mut from = 0;
    while let Some(hit) = char_aligned_search_fwd(inner, needle, from) {
        hits.push((hit, hit + n.len()));
        if !n.is_empty() {
            from = hit + n.len();
            continue;
        }
        // An empty pattern matches at every character head and at the
        // end, so the walk steps one *character* on, not one byte.
        if hit >= hay.len() {
            break;
        }
        from = hit + crate::value::rvalue::char_width_at(enc, hay, hit);
    }
    Some(hits)
}

///
/// ### String#scan
///
/// - scan(pattern) -> [String] | [[String]]
/// - scan(pattern) {|s| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/scan.html]
#[monoruby_builtin]
fn scan(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The Ruby that runs here (a `&obj` block's `to_proc`, a pattern's
    // `to_str`) all runs before the receiver's snapshot is taken: the
    // snapshot of a short receiver is a fresh copy rooted only by the
    // haystack slot, which a match in that Ruby code takes over, and a
    // collection there would free it. The order is CRuby's: `&obj` is
    // converted at the call site (`vm_to_proc`), then `rb_str_scan` takes
    // the receiver's length, then converts the pattern (`get_pat_quoted`).
    vm.with_temp_scope(|vm| {
        let data = match lfp.block() {
            Some(bh) => Some(vm.get_block_data(globals, bh)?),
            None => None,
        };
        let mut pattern = lfp.arg(0);
        if pattern.is_regex().is_none() && pattern.is_rstring().is_none() {
            // `get_pat_quoted`: anything else is turned into a String by
            // its `to_str`, and is a String pattern from there on. The
            // receiver is read as that `to_str` left it, as CRuby reads it.
            pattern = pattern.coerce_to_pattern_string(vm, globals)?;
            vm.temp_push(pattern);
        }
        scan_pattern(vm, globals, lfp, pattern, data.as_ref())
    })
}

/// [`scan`] once its block is resolved (`data`) and its pattern is a
/// Regexp or a String (`arg0`, rooted).
fn scan_pattern(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    arg0: Value,
    data: Option<&ProcData>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // Take a stable frozen snapshot of the receiver up front, so every
    // match can be a zero-copy shared (CoW) view even if a block mutates
    // the receiver mid-scan. `$~` snapshots share the same buffer.
    // `get_pat` quotes the pattern into a Regexp first, so a pattern
    // broken in its own encoding is refused before the receiver is:
    // a broken pattern over a broken receiver raises `RegexpError`,
    // not the receiver's `ArgumentError`.
    check_string_pattern_valid(arg0)?;
    mustnot_broken(&self_.as_rstring_inner())?;
    // The encoding check comes before the view: a UTF-16 receiver
    // meets an ASCII regexp as an encoding clash, not as bytes that
    // are no UTF-8.
    check_pattern_encoding_compat(&self_.as_rstring_inner(), arg0, globals)?;
    // No Ruby runs from here until the first yield (`scan` has converted
    // the block and the pattern), by which time the snapshot is on the
    // temp stack.
    let subject_val = string_snapshot(self_);
    vm.set_match_haystack(subject_val);
    // What a block must leave the receiver as (`str_mod_check`), taken
    // once the pattern is converted, as ruby/ruby#20626 takes it.
    let snap = StrSnapshot::new(self_, subject_val);
    // A String pattern over a receiver monoruby walks itself is a
    // literal search that has to align to characters — in Shift_JIS the
    // trail byte of `"\x81A"` is not the letter `A` (#1458). The regex
    // path would walk the surrogate image byte by byte and find it.
    if let Some(needle) = arg0.is_rstring_inner()
        && let Some(hits) = char_aligned_scan(&self_.as_rstring_inner(), &needle)
    {
        let enc = self_.as_rstring_inner().encoding();
        // A match is a copy of its bytes, cut from the snapshot (the
        // receiver's bytes as they were). With a block each one is made
        // right before its yield: made earlier, it would wait in a Rust
        // local, and a collection in the block would free it.
        let cut = |(start, end): (usize, usize)| {
            Value::string_from_inner(RStringInner::from_encoding(
                &subject_val.as_rstring_inner().as_bytes()[start..end],
                enc,
            ))
        };
        match data {
            None => {
                if let Some(&(start, end)) = hits.last() {
                    vm.save_capture_span(subject_val, start, end);
                } else {
                    vm.clear_capture_special_variables();
                }
                return Ok(Value::array_from_iter(hits.iter().map(|&hit| cut(hit))));
            }
            Some(data) => {
                // The snapshot is rooted for the whole walk: the block
                // may GC, and every yielded chunk was cut from it.
                vm.temp_push(subject_val);
                let res = (|| -> Result<()> {
                    for &(start, end) in &hits {
                        vm.save_capture_span(subject_val, start, end);
                        vm.invoke_block(globals, data, &[cut((start, end))])?;
                        // `str_mod_check`, as the regex walk runs it
                        // (`scan_block_loop`).
                        snap.check(self_)?;
                    }
                    Ok(())
                })();
                vm.temp_pop();
                res?;
                // The block may have clobbered `$~`, and CRuby searches
                // for the last hit once more (`rb_pat_search`): `$~` is
                // that match, in an object of its own.
                match hits.last() {
                    Some(&(start, end)) => vm.save_capture_span(subject_val, start, end),
                    None => vm.clear_capture_special_variables(),
                }
                return Ok(lfp.self_val());
            }
        }
    }
    let owned_re;
    let re: &RegexpInner = if let Some(inner) = arg0.is_rstring_inner() {
        owned_re = RegexpInner::from_escaped(&inner.regex_view()?)?;
        &owned_re
    } else {
        arg0.as_regexp_inner()
    };
    match data {
        None => {
            // SAFETY of the borrow: `subject_val` is frozen, so its buffer
            // is never reallocated; `string_substring(subject_val, …)`
            // only reads.
            let (subject, _view) = pattern_subject(globals, subject_val, arg0)?;
            let vec = re.scan(vm, subject_val, &subject, MatchOrigin::of(arg0))?;
            Ok(Value::array_from_vec(vec))
        }
        Some(data) => {
            scan_with_block(vm, globals, re, self_, snap, subject_val, data, arg0)?;
            Ok(lfp.self_val())
        }
    }
}

fn scan_with_block(
    vm: &mut Executor,
    globals: &mut Globals,
    re: &RegexpInner,
    recv: Value,
    snap: StrSnapshot,
    subject: Value,
    data: &ProcData,
    pattern: Value,
) -> Result<()> {
    let regexp_pattern = pattern.is_regex().is_some();
    vm.clear_capture_special_variables();
    // Root the snapshot across block invocations (which may GC) so the
    // borrowed `given` and the shared match views stay alive even if the
    // block drops every reference to the receiver.
    let temp_len = vm.temp_len();
    vm.temp_push(subject);
    // What every saved `$~` names: the Regexp (`$~.names`, `$~[:name]`
    // in the block), which the caller's frame roots, or a substring
    // search for a String pattern.
    let origin = MatchOrigin::of(pattern);
    let res = scan_block_loop(
        vm,
        globals,
        re,
        recv,
        snap,
        subject,
        data,
        regexp_pattern,
        origin,
    );
    vm.temp_clear(temp_len);
    res
}

fn scan_block_loop(
    vm: &mut Executor,
    globals: &mut Globals,
    re: &RegexpInner,
    recv: Value,
    snap: StrSnapshot,
    subject_val: Value,
    data: &ProcData,
    regexp_pattern: bool,
    origin: MatchOrigin,
) -> Result<()> {
    // `subject_val` is frozen (stable buffer) and temp-rooted by the
    // caller, so this borrow stays valid across `invoke_block`. Matching
    // runs on the snapshot; the *live* receiver `recv` is checked against
    // `snap` after each block call, to raise "string modified" like
    // CRuby (`str_mod_check`).
    let inner = subject_val.as_rstring_inner();
    let view;
    let subject = match re.native_subject(inner, &globals.store, regexp_pattern)? {
        Some(subject) => subject,
        None => {
            view = inner.regex_view()?;
            Subject::of(&view, inner)
        }
    };
    // Manual walk (as in the no-block `RegexpInner::scan` and
    // `replace_repeat`) so zero-width matches the CRuby scan yields —
    // between two non-empty matches, and at end-of-string after a
    // non-empty one — are not dropped by `captures_iter`.
    // Each match is stored into `$~` before the block runs, so the block
    // sees the current match's `$~`. The last match is saved again after
    // the loop: the block body may clobber it, but CRuby leaves `$~` set
    // to the scan's final match (nil if there was none).
    let mut last: Option<Spans> = None;
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    let mut pos = 0usize;
    while pos <= subject.len() {
        if !re.find_spans(&subject, pos, &mut region)? {
            break;
        }
        let spans = spans_of(&region);
        let (start, end) = spans[0].unwrap();
        save_spans(vm, &subject, &spans, subject_val, origin);
        match spans.len() {
            0 => unreachable!(),
            1 => {
                let val = subject.chunk(Some(subject_val), start..end);
                vm.invoke_block(globals, data, &[val])?;
            }
            len => {
                let mut vec = vec![];
                for &span in &spans[1..len] {
                    match span {
                        Some((s, e)) => vec.push(subject.chunk(Some(subject_val), s..e)),
                        None => vec.push(Value::nil()),
                    }
                }
                // CRuby yields the groups as *one* Array argument
                // (`rb_yield(result)`), so `{ |a| }` binds the whole
                // array and `{ |a, b| }` auto-splats it as usual.
                let val = Value::array_from_vec(vec);
                vm.invoke_block(globals, data, &[val])?;
            }
        }
        snap.check(recv)?;
        last = Some(spans);
        pos = if end > start {
            end
        } else if start >= subject.len() {
            subject.len() + 1
        } else {
            subject.next_char_boundary(start)
        };
    }
    match last {
        Some(spans) => save_spans(vm, &subject, &spans, subject_val, origin),
        None => vm.clear_capture_special_variables(),
    }
    Ok(())
}

///
/// ### String#match
///
/// - match(regexp, pos = 0) -> MatchData | nil
/// - match(regexp, pos = 0) {|m| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/match.html]
#[monoruby_builtin]
fn string_match(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // CRuby's `rb_str_match_m` does not match here: it calls
    // `pattern.match(self, pos)`, so a Regexp subclass that overrides
    // `#match` sees the call. Only a Regexp argument can carry such an
    // override — a String one is converted to a plain Regexp first.
    let pat = lfp.arg(0);
    if pat.is_regex().is_some() {
        let match_id = IdentId::get_id("match");
        let builtin = globals
            .store
            .check_method_for_class(REGEXP_CLASS, match_id)
            .and_then(|e| e.func_id());
        if let Some(fid) = globals.check_method(pat, match_id)
            && Some(fid) != builtin
        {
            let args = match lfp.try_arg(1) {
                Some(pos) => vec![lfp.self_val(), pos],
                None => vec![lfp.self_val()],
            };
            return vm.invoke_method_inner(globals, match_id, pat, &args, lfp.block(), None);
        }
    }
    // CRuby's `get_pat` compiles the String pattern into a Regexp
    // before anything else runs, so a pattern that is broken in its
    // own encoding is a `RegexpError` here too — and is refused ahead
    // of the `pos` argument's coercion.
    check_string_pattern_valid(lfp.arg(0))?;
    // Coerce both arguments before borrowing the subject: either
    // coercion may run Ruby code that mutates the receiver.
    let raw_pos = if let Some(arg1) = lfp.try_arg(1) {
        Some(arg1.num2long(vm, globals)?)
    } else {
        None
    };
    let re = lfp.arg(0).coerce_to_regexp_or_string(vm, globals)?;
    let self_ = lfp.self_val();
    let s = self_.as_rstring_inner();
    // `#match` / `#match?` compile a Regexp even from a String pattern,
    // so a broken receiver is refused whatever the argument is.
    mustnot_broken(&s)?;
    // Ahead of the view split below, not inside its native branch: a
    // subject whose encoding is UTF-8's bytes under another name
    // (`UTF8-MAC`) reads through the `&str` path, and CRuby refuses a
    // UTF-8 regexp against it all the same (#1562).
    super::regexp::check_match_encoding(&globals.store, &re, &s)?;
    // A subject in a non-UTF-8 encoding Onigmo has a native codec for
    // (BINARY with 8-bit content, EUC-JP, Shift_JIS, ...) is matched on
    // its raw bytes, so the MatchData's strings and byte offsets are the
    // subject's own — the same path `Regexp#match` takes.
    if s.code_range() != CodeRange::SevenBit
        && let Some(native_enc) = RegexpInner::onigmo_encoding_for(s.encoding())
    {
        let byte_pos = match raw_pos {
            None | Some(0) => 0,
            Some(mut pos) => {
                if pos < 0 {
                    pos += s.char_length() as i64;
                    if pos < 0 {
                        return Ok(Value::nil());
                    }
                }
                // Past-the-end positions clamp to the end (see below).
                super::regexp::byte_offset_of_char(s, pos as usize)
            }
        };
        let bytes = s.as_bytes();
        let origin = MatchOrigin::Regexp(re.as_val());
        let md = match re.captures_bytes_from_pos(bytes, self_, native_enc, byte_pos, vm, origin)? {
            Some(captures) => Value::new_matchdata_bytes(&captures, self_, re),
            None => return Ok(Value::nil()),
        };
        vm.set_backref(md);
        return match lfp.block() {
            Some(bh) => vm.invoke_block_once(globals, bh, &[md]),
            None => Ok(md),
        };
    }
    let given = s.regex_view()?;
    let byte_pos = match raw_pos {
        None | Some(0) => 0,
        Some(mut pos) => {
            if pos < 0 {
                // Negative positions count characters from the end;
                // CRuby returns nil when still negative afterwards.
                let char_len = if s.is_ascii_only() {
                    given.len() as i64
                } else {
                    given.chars().count() as i64
                };
                pos += char_len;
                if pos < 0 {
                    return Ok(Value::nil());
                }
            }
            // CRuby's `reg_match_pos` maps the char position with
            // `rb_str_offset`, which clamps past-the-end positions to
            // the string's end — a zero-width pattern still matches
            // there (`"ab".match(/x?/, 5)` => `""`). ASCII-only content
            // (known O(1) from the cached code range) needs no walk.
            if s.is_ascii_only() {
                (pos as usize).min(given.len())
            } else {
                given
                    .char_indices()
                    .nth(pos as usize)
                    .map_or(given.len(), |(p, _)| p)
            }
        }
    };

    // Enable zero-copy MatchData/$~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    RegexpInner::match_one(vm, globals, re, &given, lfp.block(), byte_pos)
}

///
/// ### String#__strscan_match (monoruby internal)
///
/// - __strscan_match(pattern, byte_pos, anchored) -> Integer | Array | nil | false
///
/// Allocation-lean scanning primitive backing the pure-Ruby
/// `StringScanner` (`stdlib/strscan.rb`): match `pattern` against the
/// byte suffix of self starting at `byte_pos` and hand back only the
/// match registers. No MatchData is built and `$~` is NOT set — like
/// CRuby's C strscan, which keeps its registers inside the scanner and
/// leaves the special variables alone.
///
/// The engine sees only the suffix, so `\A` and `^` anchor at the scan
/// position (CRuby strscan's default `fixed_anchor: false` semantics).
/// A String pattern is literal bytes, as in CRuby's C strscan:
/// `anchored` selects a prefix test versus a forward byte search. A
/// Regexp pattern goes to `onig_match` at the scan position when
/// `anchored` — no `\A(?:…)` wrapper regex is ever built — and to a
/// forward `onig_search` otherwise; the registers land in one
/// thread-local Onigmo region reused across calls, so a group-less hit
/// costs no allocation at all. Returns
/// - nil — no match;
/// - an Integer — the byte end of a whole-match starting at offset 0
///   with no capture groups (the common lexer case — the value is a
///   packed Fixnum, so a hit allocates nothing);
/// - an Array `[b0, e0, b1, e1, …]` of byte offsets relative to
///   `byte_pos` (nil pairs for unmatched groups) otherwise;
/// - false — the subject cannot be matched in place (a byte-oriented
///   string with 8-bit content, EUC-JP / Shift_JIS text, broken UTF-8:
///   anything whose engine view is not the byte buffer itself): the
///   Ruby side falls back to `String#match` on a copy of the rest.
///
/// Out-of-range or non-char-boundary positions return nil.
#[monoruby_builtin]
fn string_strscan_match(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    thread_local! {
        static STRSCAN_REGION: std::cell::RefCell<onigmo_regex::Region> =
            std::cell::RefCell::new(onigmo_regex::Region::new());
    }
    // No `to_int`: this is strscan.rb's primitive, called with its own
    // `@pos`, and it must stay a leaf (`LeafCall`).
    let byte_pos = match lfp.arg(1).try_fixnum() {
        Some(pos) if pos >= 0 => pos as usize,
        Some(_) => return Ok(Value::nil()),
        None => {
            return Err(MonorubyErr::no_implicit_conversion(
                &globals.store,
                lfp.arg(1),
                INTEGER_CLASS,
            ));
        }
    };
    let anchored = lfp.arg(2).as_bool();
    let pattern = lfp.arg(0);
    let self_ = lfp.self_val();
    let s = self_.as_rstring_inner();
    if let Some(pat) = pattern.is_rstring_inner() {
        // Literal bytes: a prefix test, or a forward byte search.
        let Some(sub) = s.as_bytes().get(byte_pos..) else {
            return Ok(Value::nil());
        };
        let pat = pat.as_bytes();
        let found = if anchored {
            sub.starts_with(pat).then_some(0)
        } else if pat.is_empty() {
            Some(0)
        } else {
            sub.windows(pat.len()).position(|w| w == pat)
        };
        return Ok(match found {
            None => Value::nil(),
            Some(0) => Value::integer(pat.len() as i64),
            Some(b) => Value::array_from_vec(vec![
                Value::integer(b as i64),
                Value::integer((b + pat.len()) as i64),
            ]),
        });
    }
    let Some(re) = pattern.is_regex() else {
        // CRuby's strscan tries `to_str` on anything else and reports it
        // as a String conversion failure.
        return Err(MonorubyErr::no_implicit_conversion(
            &globals.store,
            pattern,
            STRING_CLASS,
        ));
    };
    // In place when the engine view *is* the byte buffer: ASCII-only
    // content under any encoding, or valid UTF-8. A subject in another
    // encoding Onigmo has a native codec for (BINARY with 8-bit content,
    // EUC-JP, Shift_JIS, ...) is matched in place on its raw bytes too.
    // Anything else takes the Ruby-side `String#match` fallback, which
    // knows how to view those.
    let ascii = s.is_ascii_only();
    let utf8_view = ascii || (s.encoding() == Encoding::UTF8 && s.is_valid_encoding());
    let native_enc = if utf8_view {
        None
    } else if let Some(enc) = RegexpInner::onigmo_encoding_for(s.encoding()) {
        super::regexp::check_match_encoding(&globals.store, &re, &s)?;
        Some(enc)
    } else {
        return Ok(Value::bool(false));
    };
    let bytes = s.as_bytes();
    if byte_pos > bytes.len() {
        return Ok(Value::nil());
    }
    // A position inside a UTF-8 character (`pos=` is a byte offset) has
    // no `&str` view: match the raw suffix under the UTF-8 codec, which
    // is what CRuby's `onig_match` from that pointer does (`/./` takes
    // the lone continuation byte).
    let native_enc = if utf8_view && !ascii && !s.check_utf8()?.is_char_boundary(byte_pos) {
        super::regexp::check_match_encoding(&globals.store, &re, &s)?;
        Some(onigmo_regex::OnigmoEncoding::UTF8)
    } else {
        native_enc
    };
    let sub = &bytes[byte_pos..];
    STRSCAN_REGION.with(|region| {
        let mut region = region.borrow_mut();
        let hit = match native_enc {
            // SAFETY: `utf8_view` proved the buffer valid UTF-8 (or
            // ASCII-only) and `byte_pos` a char boundary.
            None => re.strscan_match(
                unsafe { std::str::from_utf8_unchecked(sub) },
                anchored,
                ascii,
                &mut region,
            )?,
            Some(enc) => re.strscan_match_bytes(sub, anchored, enc, &mut region)?,
        };
        if !hit {
            return Ok(Value::nil());
        }
        let n = region.len();
        if n == 1 {
            // Group-less pattern: a single Fixnum carries the whole
            // register set when the match starts at the scan position
            // (always true for the anchored scan family).
            if let Some((0, e)) = region.pos(0) {
                return Ok(Value::integer(e as i64));
            }
        }
        let mut spans = Vec::with_capacity(n * 2);
        for i in 0..n {
            match region.pos(i) {
                Some((b, e)) => {
                    spans.push(Value::integer(b as i64));
                    spans.push(Value::integer(e as i64));
                }
                None => {
                    spans.push(Value::nil());
                    spans.push(Value::nil());
                }
            }
        }
        Ok(Value::array_from_vec(spans))
    })
}

///
/// ### String#match?
///
/// - match?(regexp, pos = 0) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/match=3f.html]
#[monoruby_builtin]
fn string_match_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // CRuby's `get_pat` compiles the String pattern into a Regexp
    // before anything else runs, so a pattern that is broken in its
    // own encoding is a `RegexpError` here too — and is refused ahead
    // of the `pos` argument's coercion.
    check_string_pattern_valid(lfp.arg(0))?;
    let raw_pos = if let Some(arg1) = lfp.try_arg(1) {
        Some(arg1.num2long(vm, globals)?)
    } else {
        None
    };
    let re = lfp.arg(0).coerce_to_regexp_or_string(vm, globals)?;
    let self_ = lfp.self_val();
    let s = self_.as_rstring_inner();
    // `#match?` compiles a Regexp even from a String pattern, so a
    // broken receiver is refused whatever the argument is.
    mustnot_broken(&s)?;
    // Ahead of the view split below, not inside its native branch: a
    // subject whose encoding is UTF-8's bytes under another name
    // (`UTF8-MAC`) reads through the `&str` path, and CRuby refuses a
    // UTF-8 regexp against it all the same (#1562).
    super::regexp::check_match_encoding(&globals.store, &re, &s)?;
    // Native byte match for non-UTF-8 subjects with an Onigmo codec (see
    // `String#match`).
    if s.code_range() != CodeRange::SevenBit
        && let Some(native_enc) = RegexpInner::onigmo_encoding_for(s.encoding())
    {
        let byte_pos = match raw_pos {
            None | Some(0) => 0,
            Some(pos) => match conv_index(pos, s.char_length()) {
                Some(cp) => super::regexp::byte_offset_of_char(s, cp),
                None => return Ok(Value::bool(false)),
            },
        };
        let res = re.match_pred_bytes(s.as_bytes(), native_enc, byte_pos)?;
        return Ok(Value::bool(res));
    }
    let given = s.regex_view()?;
    let char_pos = match raw_pos {
        None | Some(0) => 0,
        Some(pos) => {
            // Unlike `String#match`, `match?` rejects out-of-range
            // positions instead of clamping (CRuby `rb_reg_match_p`),
            // and answers false — not nil — for them.
            let char_len = if s.is_ascii_only() {
                given.len()
            } else {
                given.chars().count()
            };
            match conv_index(pos, char_len) {
                Some(p) => p,
                None => return Ok(Value::bool(false)),
            }
        }
    };

    let res = RegexpInner::match_pred(&re, &given, char_pos)?;
    Ok(Value::bool(res))
}

/// The pattern of `String#index` / `#rindex` (`rb_str_index_m`): a
/// Regexp, or else a String by `StringValue` — so what has no `to_str`
/// is "no implicit conversion into String" here, where the methods
/// that take the String as a regexp source ask for a Regexp.
fn index_pattern(vm: &mut Executor, globals: &mut Globals, pattern: Value) -> Result<Value> {
    if pattern.is_regex().is_some() || pattern.is_rstring_inner().is_some() {
        return Ok(pattern);
    }
    // `rb_convert_type_with_id`: `to_str` by the full `rb_check_funcall`
    // protocol, so a `method_missing`-backed one converts.
    match crate::coerce::check_funcall(vm, globals, pattern, IdentId::TO_STR)? {
        Some(s) if s.is_rstring_inner().is_some() => Ok(s),
        Some(other) => Err(MonorubyErr::cant_convert_error(
            &globals.store,
            pattern,
            other,
            "String",
            IdentId::TO_STR,
        )),
        None => Err(MonorubyErr::no_implicit_conversion(
            globals,
            pattern,
            STRING_CLASS,
        )),
    }
}

///
/// ### String#index
///
/// - index(pattern, pos = 0) -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/index.html]
#[monoruby_builtin]
fn string_index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg0 = index_pattern(vm, globals, lfp.arg(0))?;
    let char_pos = if let Some(arg1) = lfp.try_arg(1) {
        arg1.num2long(vm, globals)?
    } else {
        0
    };
    let self_ = lfp.self_val();
    let given = self_.is_rstring().unwrap();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    if let Some(arg_inner) = arg0.is_rstring_inner() {
        check_string_encoding_compat(&given, &arg_inner, globals)?;
        // String needle: substring search at character boundaries.
        // Never enters the regex engine, so `$~` is untouched (CRuby
        // only sets the backref for Regexp patterns — issue #721) and
        // broken-UTF-8 receivers work (CRuby allows them here).
        let from = if char_pos == 0 {
            0
        } else {
            match given.conv_char_index(char_pos) {
                Some(p) => p,
                None => return Ok(Value::nil()),
            }
        };
        return Ok(
            match substring_char_index(&given, &arg_inner, from, false) {
                Some(cp) => Value::integer(cp as i64),
                None => Value::nil(),
            },
        );
    }
    check_pattern_encoding_compat(&self_.as_rstring_inner(), arg0, globals)?;
    let re = arg0.coerce_to_regexp_or_string(vm, globals)?;

    let char_pos = match given.conv_char_index(char_pos) {
        Some(pos) => pos,
        None => {
            // CRuby's `String#index` with a Regexp always updates `$~`,
            // clearing it to nil when there is no match.
            vm.clear_capture_special_variables();
            return Ok(Value::nil());
        }
    };

    let inner = self_.as_rstring_inner();
    let mut view = None;
    let subject = slice_subject(globals, inner, &re, arg0.is_regex().is_some(), &mut view)?;
    let byte_pos = subject.byte_offset(char_pos);
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    if !re.find_spans(&subject, byte_pos, &mut region)? {
        vm.clear_capture_special_variables();
        return Ok(Value::nil());
    }
    let spans = spans_of(&region);
    save_spans(
        vm,
        &subject,
        &spans,
        self_,
        MatchOrigin::Regexp(re.as_val()),
    );
    let start = spans[0].unwrap().0;
    // In surrogate space one view char is one receiver char, so counting
    // view chars gives the character index there too.
    Ok(Value::integer(subject.char_index(start) as i64))
}

///
/// ### String#byteindex
///
/// - byteindex(pattern, offset = 0) -> Integer | nil
///
/// Returns the byte-based index of the first occurrence of +pattern+ in the string.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/byteindex.html]
#[monoruby_builtin]
fn byteindex(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `rb_str_byteindex_m` reads the receiver's length, converts the
    // offset and checks it against that length, and only then searches
    // the receiver as it is now: the offset's `to_int` may have changed
    // it (#2442).
    let slen = lfp.self_val().as_rstring_inner().len();
    let offset = match lfp.try_arg(1) {
        Some(arg1) => Some(arg1.num2long(vm, globals)?),
        None => None,
    };
    let self_ = lfp.self_val();
    let given = self_.is_rstring().unwrap();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    check_pattern_encoding_compat(&given, lfp.arg(0), globals)?;
    let haystack = given.as_bytes();
    let byte_offset = if let Some(offset) = offset {
        if offset < 0 {
            let pos = slen as i64 + offset;
            if pos < 0 {
                // CRuby clears `$~` when a Regexp pattern is handed an
                // offset that wraps past the start of the string, before
                // it ever reaches the engine (`rb_str_byteindex_m`); a
                // String needle leaves the backref alone (issue #721).
                return Ok(clear_backref_for_regexp(vm, lfp.arg(0)));
            }
            pos as usize
        } else {
            offset as usize
        }
    } else {
        0
    };
    if byte_offset > slen || byte_offset > haystack.len() {
        // Same for an offset past the end of the string.
        return Ok(clear_backref_for_regexp(vm, lfp.arg(0)));
    }

    // String needle: plain byte search (CRuby's `rb_memsearch`).
    // Never enters the regex engine, so `$~` is untouched (CRuby only
    // sets the backref for Regexp patterns — issue #721) and broken
    // receivers work; the boundary check is encoding-aware.
    if let Some(needle) = lfp.arg(0).is_rstring_inner() {
        if !is_enc_char_boundary(&given, byte_offset) {
            return Err(MonorubyErr::indexerr(format!(
                "offset {byte_offset} does not land on character boundary"
            )));
        }
        return Ok(
            match char_aligned_search_fwd(&given, &needle, byte_offset) {
                Some(p) => Value::integer(p as i64),
                None => Value::nil(),
            },
        );
    }

    let re = coerce_pattern_for_byte_search(vm, globals, lfp.arg(0))?;
    let origin = MatchOrigin::Regexp(re.as_val());
    // A receiver Onigmo walks natively (a CJK code page, UTF-16 / UTF-32)
    // is searched on its own bytes; the offset has to be a character
    // boundary in its encoding (`str_check_byte_pos`).
    if let Some(native_enc) = RegexpInner::native_codec_for(&given) {
        if !is_byte_pos_boundary(&given, byte_offset) {
            return Err(MonorubyErr::indexerr(format!(
                "offset {byte_offset} does not land on character boundary"
            )));
        }
        return Ok(
            match re.captures_bytes_from_pos(
                haystack,
                self_,
                native_enc,
                byte_offset,
                vm,
                origin,
            )? {
                Some(captures) => Value::integer(captures.pos(0).map_or(0, |(b, _)| b) as i64),
                None => Value::nil(),
            },
        );
    }
    let s = std::str::from_utf8(haystack).map_err(|e| MonorubyErr::runtimeerr(e.to_string()))?;

    // Ensure byte_offset falls on a valid UTF-8 character boundary.
    if !s.is_char_boundary(byte_offset) {
        return Err(MonorubyErr::indexerr(format!(
            "offset {byte_offset} does not land on character boundary"
        )));
    }

    match re.captures_from_pos(s, byte_offset, vm, origin)? {
        None => Ok(Value::nil()),
        Some(captures) => {
            let start = captures.get(0).unwrap().start();
            Ok(Value::integer(start as i64))
        }
    }
}

/// ### String#byterindex
///
/// - byterindex(pattern, offset = self.bytesize) -> Integer | nil
///
/// Returns the byte index of the *last* occurrence of `pattern` such
/// that the match starts at or before `offset` (default: end of
/// string). Like `String#rindex` but indexed by bytes rather than
/// characters. `pattern` is a `Regexp` or a `String`/object
/// convertible via `to_str`; passing `nil`, `true`, `false`, a
/// Symbol, or an Integer raises `TypeError`. A negative `offset`
/// counts back from `bytesize`. An offset that lands inside a
/// multibyte character raises `IndexError`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/byterindex.html]
#[monoruby_builtin]
fn byterindex(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The length, then the offset, as `byteindex` (`rb_str_byterindex_m`).
    let slen = lfp.self_val().as_rstring_inner().len();
    let offset = match lfp.try_arg(1) {
        Some(arg1) => Some(arg1.num2long(vm, globals)?),
        None => None,
    };
    let self_ = lfp.self_val();
    let given = self_.is_rstring().unwrap();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    check_pattern_encoding_compat(&given, lfp.arg(0), globals)?;
    let haystack = given.as_bytes();
    let bytesize = haystack.len();

    let mut byte_offset = if let Some(offset) = offset {
        if offset < 0 {
            let pos = slen as i64 + offset;
            if pos < 0 {
                // CRuby clears `$~` when a Regexp pattern is handed an
                // offset that wraps past the start of the string, before
                // it ever reaches the engine (`rb_str_byteindex_m`); a
                // String needle leaves the backref alone (issue #721).
                return Ok(clear_backref_for_regexp(vm, lfp.arg(0)));
            }
            pos as usize
        } else if offset as usize > slen {
            // CRuby clamps a too-large rindex offset to bytesize so
            // empty-pattern probes (`"a".byterindex("", 10) == 1`)
            // still match against the full string.
            slen
        } else {
            offset as usize
        }
    } else {
        slen
    };
    if byte_offset > bytesize {
        // The receiver shrank under the offset's `to_int`: a Regexp
        // search from past the end fails (`rb_reg_search`), a String one
        // starts from the end (`rb_str_byterindex`).
        if lfp.arg(0).is_regex().is_some() {
            return Ok(clear_backref_for_regexp(vm, lfp.arg(0)));
        }
        byte_offset = bytesize;
    }

    // String needle: plain reverse byte search — `$~` untouched
    // (issue #721), broken receivers allowed, encoding-aware
    // boundary check.
    if let Some(needle) = lfp.arg(0).is_rstring_inner() {
        if !is_enc_char_boundary(&given, byte_offset) {
            return Err(MonorubyErr::indexerr(format!(
                "offset {byte_offset} does not land on character boundary"
            )));
        }
        // CRuby clamps the start down to `bytesize - needle.bytesize`
        // (`rb_str_byterindex`) *after* the caller's offset has passed
        // the boundary check above, so the clamped start may itself sit
        // inside a character — and a match there is taken as it stands.
        // That is how `"\x81A".byterindex("A")` answers 1, the offset
        // of a trail byte; every other candidate has to start on a
        // character head (#1458).
        let start = byte_offset.min(bytesize.saturating_sub(needle.len()));
        if needle_can_match(&needle) && haystack[start..].starts_with(needle.as_bytes()) {
            return Ok(Value::integer(start as i64));
        }
        return Ok(match char_aligned_search_bwd(&given, &needle, start) {
            Some(p) => Value::integer(p as i64),
            None => Value::nil(),
        });
    }

    let re = coerce_pattern_for_byte_search(vm, globals, lfp.arg(0))?;
    let origin = MatchOrigin::Regexp(re.as_val());
    // A receiver Onigmo walks natively: the same forward scan as below,
    // over the receiver's own bytes and character heads.
    if let Some(native_enc) = RegexpInner::native_codec_for(&given) {
        if !is_byte_pos_boundary(&given, byte_offset) {
            return Err(MonorubyErr::indexerr(format!(
                "offset {byte_offset} does not land on character boundary"
            )));
        }
        let enc = given.encoding();
        let mut best: Option<usize> = None;
        let mut pos = 0usize;
        while pos <= bytesize {
            let start =
                match re.captures_bytes_from_pos(haystack, self_, native_enc, pos, vm, origin)? {
                    None => break,
                    Some(c) => c.pos(0).map_or(0, |(b, _)| b),
                };
            if start > byte_offset {
                break;
            }
            best = Some(start);
            let next = match crate::value::precise_mbclen(enc, haystack, start) {
                PreciseLen::Char(n) => start + n,
                _ => start + enc.unit_width().max(1),
            };
            pos = if next <= pos { pos + 1 } else { next };
        }
        return Ok(match best {
            Some(p) => {
                // The last probe ran past `p`; re-run there so `$~` is
                // the match reported.
                re.captures_bytes_from_pos(haystack, self_, native_enc, p, vm, origin)?;
                Value::integer(p as i64)
            }
            None => {
                vm.clear_capture_special_variables();
                Value::nil()
            }
        });
    }
    let s = std::str::from_utf8(haystack).map_err(|e| MonorubyErr::runtimeerr(e.to_string()))?;

    if !s.is_char_boundary(byte_offset) {
        return Err(MonorubyErr::indexerr(format!(
            "offset {byte_offset} does not land on character boundary"
        )));
    }

    // Forward scan, keeping the last match whose byte-start is at or
    // before `byte_offset`. Each probe is its own search, so `\G` — which
    // Onigmo binds to the search start — is pinned to `byte_offset`
    // instead: CRuby anchors it at the offset the caller passed, not at
    // the probe, and the match may still run past it (`/YOU.+\G.+/`).
    let mut best: Option<usize> = None;
    let mut pos = 0usize;
    while pos <= s.len() {
        let captures = match re.captures_from_pos_gpos(s, byte_offset, pos, vm, origin)? {
            None => break,
            Some(c) => c,
        };
        let m = captures.get(0).unwrap();
        let match_start = m.start();
        let match_end = m.end();
        if match_start > byte_offset {
            break;
        }
        best = Some(match_start);
        // Advance one Unicode scalar past the match start. We need
        // to consider overlapping matches (`/aba/` in `"ababa"`
        // matches at byte 0 *and* byte 2), so we cannot simply jump
        // to `match_end`. Empty matches use the same bump to avoid
        // an infinite loop.
        let _ = match_end;
        let next = next_char_boundary(s, match_start);
        if next <= pos {
            pos += 1;
        } else {
            pos = next;
        }
    }

    rindex_set_backref(vm, &re, s, byte_offset, best)?;
    Ok(match best {
        Some(p) => Value::integer(p as i64),
        None => Value::nil(),
    })
}

/// `nil`, having cleared `$~` if `pattern` is a Regexp: what
/// `index` / `rindex` / `byteindex` / `byterindex` answer when the
/// offset argument is out of range. CRuby drops the backref there
/// (`rb_backref_set(Qnil)` guarded by `RB_TYPE_P(sub, T_REGEXP)`), so a
/// stale match from an earlier statement does not survive as `$~`; a
/// String needle — or anything else that merely converts to one —
/// leaves it untouched (issue #721).
fn clear_backref_for_regexp(vm: &mut Executor, pattern: Value) -> Value {
    if pattern.is_regex().is_some() {
        vm.clear_capture_special_variables();
    }
    Value::nil()
}

/// Whether `pos` lands on a character boundary of `inner` in its
/// declared encoding (broken bytes count as single characters, like
/// CRuby's byte-position checks). `0` and `inner.len()` are always
/// boundaries.
fn is_enc_char_boundary(inner: &RStringInner, pos: usize) -> bool {
    if pos == 0 || pos == inner.len() {
        return true;
    }
    let mut off = 0usize;
    for ch in inner.iter_char_bytes() {
        if off >= pos {
            return off == pos;
        }
        off += ch.len();
    }
    off == pos
}

/// First byte index `>= from` where `needle` occurs in `haystack`
/// (plain byte search — CRuby's `rb_memsearch`; no boundary
/// constraint). Empty needles match at `from`.
fn byte_search_fwd(haystack: &[u8], needle: &[u8], from: usize) -> Option<usize> {
    if needle.is_empty() {
        return (from <= haystack.len()).then_some(from);
    }
    memchr::memmem::find(haystack.get(from..)?, needle).map(|p| p + from)
}

/// Last byte index `<= upto` where `needle` occurs in `haystack`.
/// Empty needles match at `upto` (clamped to the length).
fn byte_search_rev(haystack: &[u8], needle: &[u8], upto: usize) -> Option<usize> {
    if needle.is_empty() {
        return Some(upto.min(haystack.len()));
    }
    let end = upto.checked_add(needle.len())?.min(haystack.len());
    memchr::memmem::rfind(haystack.get(..end)?, needle)
}

/// Coerce a value to a `Regexp` for `byteindex`/`byterindex`. Accepts
/// `Regexp` and `String` directly; falls back to `#to_str`. Anything
/// else (`nil`, `true`, `false`, `Symbol`, `Integer`, …) raises
/// `TypeError` with CRuby's "no implicit conversion of <Class> into
/// String" wording.
fn coerce_pattern_for_byte_search(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<Regexp> {
    if let Some(re) = v.is_regex() {
        return Ok(re);
    }
    if v.is_rstring().is_some() {
        return Ok(Regexp::new_unchecked(Value::regexp(
            super::regexp_inner_from_string(vm, globals, v, 0, None)?,
        )));
    }
    // The full `rb_check_funcall` probe, so a `method_missing`-backed
    // `to_str` converts here as it does for `#rindex` / `#match`.
    if let Some(result) = crate::value::coerce::check_funcall(vm, globals, v, IdentId::TO_STR)?
        && result.is_rstring().is_some()
    {
        return Ok(Regexp::new_unchecked(Value::regexp(
            super::regexp_inner_from_string(vm, globals, result, 0, None)?,
        )));
    }
    Err(MonorubyErr::no_implicit_conversion(
        &globals.store,
        v,
        STRING_CLASS,
    ))
}

fn next_char_boundary(s: &str, p: usize) -> usize {
    let mut next = p + 1;
    while next < s.len() && !s.is_char_boundary(next) {
        next += 1;
    }
    next
}

///
/// ### String#rindex
///
/// - rindex(pattern, pos = self.size) -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/rindex.html]
#[monoruby_builtin]
fn string_rindex(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg0 = index_pattern(vm, globals, lfp.arg(0))?;
    let self_ = lfp.self_val();
    let given = self_.is_rstring().unwrap();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    if let Some(arg_inner) = arg0.is_rstring_inner() {
        check_string_encoding_compat(&given, &arg_inner, globals)?;
    }

    // String-pattern fast path. The previous implementation always
    // built a Regexp from a literal-String argument and then ran
    // `captures_from_pos` once per forward char boundary, so a
    // haystack with K occurrences cost K regex matches even though
    // we only ever return the rightmost. Walk the haystack with
    // `rmatch_indices` instead — one reverse two-way scan, no
    // regex engine in the loop.
    if arg0.is_rstring_inner().is_some() {
        return string_rindex_string(vm, globals, &given, arg0, lfp.try_arg(1));
    }

    check_pattern_encoding_compat(&given, arg0, globals)?;
    let re = arg0.coerce_to_regexp_or_string(vm, globals)?;

    let inner = self_.as_rstring_inner();
    let mut view = None;
    let subject = slice_subject(globals, inner, &re, arg0.is_regex().is_some(), &mut view)?;
    let bounds = subject.char_boundaries();
    let char_len = bounds.len();
    let len = subject.len();

    let max_char_pos = if let Some(arg1) = lfp.try_arg(1) {
        let pos = arg1.num2long(vm, globals)?;
        match given.conv_char_index2(pos) {
            Some(pos) => pos,
            // As in `byteindex`: the offset wrapped past the start, and
            // a Regexp pattern clears `$~` on the way out.
            None => return Ok(clear_backref_for_regexp(vm, arg0)),
        }
    } else {
        char_len
    };

    // `\G` anchors at the offset the caller passed — the *search* start of
    // this reverse search — not at the probe each candidate start makes,
    // and the match may end past it. Pin it there for every probe
    // (`find_spans_gpos`); with no `\G` in the pattern nothing changes.
    let gpos = bounds.get(max_char_pos).copied().unwrap_or(len);
    // The start of the leftmost match at or after `pos`, without
    // touching `$~`.
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    let mut search = |pos: usize| -> Result<Option<usize>> {
        Ok(if re.find_spans_gpos(&subject, gpos, pos, &mut region)? {
            Some(region.pos(0).unwrap().0)
        } else {
            None
        })
    };
    // The answer, with `$~` set to the match at it (CRuby behaviour) or
    // cleared for nil.
    let finish = |vm: &mut Executor, last_char_pos: Option<usize>| -> Result<Value> {
        let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
        match last_char_pos {
            Some(cp) => {
                let bp = bounds.get(cp).copied().unwrap_or(len);
                if re.find_spans_gpos(&subject, gpos, bp, &mut region)? {
                    let spans = spans_of(&region);
                    save_spans(
                        vm,
                        &subject,
                        &spans,
                        self_,
                        MatchOrigin::Regexp(re.as_val()),
                    );
                } else {
                    vm.clear_capture_special_variables();
                }
                Ok(Value::integer(cp as i64))
            }
            None => {
                vm.clear_capture_special_variables();
                Ok(Value::nil())
            }
        }
    };

    let mut last_byte_pos = match search(0)? {
        None => {
            vm.clear_capture_special_variables();
            return Ok(Value::nil());
        }
        Some(start) => start,
    };

    let mut last_char_pos = if last_byte_pos == 0 { Some(0) } else { None };
    for (char_pos, &byte_pos) in bounds.iter().enumerate() {
        if last_byte_pos == byte_pos {
            if char_pos > max_char_pos {
                return finish(vm, last_char_pos);
            }
            last_char_pos = Some(char_pos);
        }
        if last_byte_pos >= byte_pos {
            continue;
        }
        match search(byte_pos)? {
            None => {
                return finish(vm, last_char_pos);
            }
            Some(start) => {
                last_byte_pos = start;
                if last_byte_pos == byte_pos {
                    if char_pos > max_char_pos {
                        return finish(vm, last_char_pos);
                    }
                    last_char_pos = Some(char_pos);
                }
            }
        }
    }
    // A match at the end of the string (a zero-width match past the
    // last character).
    if char_len <= max_char_pos {
        if last_byte_pos == len {
            last_char_pos = Some(char_len);
        } else if last_byte_pos < len && search(len)? == Some(len) {
            last_char_pos = Some(char_len);
        }
    }
    finish(vm, last_char_pos)
}

/// `String#rindex` with a String argument. Splits off from
/// `string_rindex` so the regex-path is left untouched.
///
/// The search is bounded by `pos_arg` (a char index — the maximum
/// position the match's *start* may occupy). `rmatch_indices` returns
/// matches right-to-left and is bytewise correct because it works on
/// `&str`: candidate positions inside a multibyte char's interior are
/// skipped by `str::Searcher`'s boundary check.
/// Final `$~` fix-up for the `byterindex`-style forward scan: the loop
/// probes *past* the match it ends up returning, leaving `$~` as the
/// last (failed or too-far) probe. Re-run one probe at the returned
/// match's byte position so `$~` reflects the result (CRuby
/// behaviour); a `None` result clears `$~`. The re-probe carries the
/// same `\G` position (`gpos`) as the scan, or it would find a
/// different match than the one being reported.
fn rindex_set_backref(
    vm: &mut Executor,
    re: &Regexp,
    s: &str,
    gpos: usize,
    byte_pos: Option<usize>,
) -> Result<()> {
    match byte_pos {
        Some(p) => {
            re.captures_from_pos_gpos(s, gpos, p, vm, MatchOrigin::Regexp(re.as_val()))?;
        }
        None => vm.clear_capture_special_variables(),
    }
    Ok(())
}

/// Character index of `needle`'s bytes within the receiver,
/// constrained to character boundaries in the receiver's declared
/// encoding (so an ASCII needle never matches a Shift_JIS trail byte;
/// broken bytes count as single characters, like CRuby). Works for any
/// encoding, including broken UTF-8 — it never enters the regex engine,
/// so `$~` is untouched. `rev=false` ⇒ first match at or after
/// `anchor`; `rev=true` ⇒ last match at or before `anchor`. The caller
/// has already passed `check_string_encoding_compat`, so `needle` is
/// ASCII or same-encoding bytes.
fn substring_char_index(
    inner: &RStringInner,
    needle: &RStringInner,
    anchor: usize,
    rev: bool,
) -> Option<usize> {
    if !needle_can_match(needle) {
        return None;
    }
    let bytes = inner.as_bytes();
    let needle = needle.as_bytes();
    if needle.is_empty() {
        let char_len = inner.char_length();
        return if rev {
            Some(anchor.min(char_len))
        } else if anchor <= char_len {
            Some(anchor)
        } else {
            None
        };
    }
    // The search itself is `memmem` over the raw bytes; character
    // boundaries only enter twice — turning the anchor into a byte
    // offset, and the hit back into a character index. On an ASCII-only
    // receiver both are the identity, so this is one `find` / `rfind`.
    // (Tabulating every boundary of the receiver into a `Vec` and
    // probing each with `starts_with`, as this used to, was an O(n)
    // allocation and comparison on every call — 12x slower than CRuby
    // on a 200-byte receiver.)
    if inner.is_ascii_only() {
        return if rev {
            // A match may start at `anchor` at the latest.
            let end = anchor.saturating_add(needle.len()).min(bytes.len());
            memchr::memmem::rfind(&bytes[..end], needle)
        } else {
            memchr::memmem::find(bytes.get(anchor..)?, needle).map(|p| p + anchor)
        };
    }
    if rev {
        return substring_char_index_rev_multibyte(inner, needle, anchor);
    }
    let enc = inner.encoding();
    if inner.encoding().is_utf8_compatible() && inner.is_valid_encoding() {
        // Valid UTF-8: a character starts at every non-continuation
        // byte, so the anchor and the hit convert by counting those —
        // a branch-free scan the compiler vectorizes — and a hit on a
        // continuation byte (only possible for a needle that is not
        // itself valid UTF-8) is skipped.
        let is_lead = |b: &u8| (*b & 0xC0) != 0x80;
        let mut off = 0usize;
        if anchor > 0 {
            let mut seen = 0usize;
            loop {
                if off >= bytes.len() {
                    return None;
                }
                if is_lead(&bytes[off]) {
                    if seen == anchor {
                        break;
                    }
                    seen += 1;
                }
                off += 1;
            }
        }
        let finder = memchr::memmem::Finder::new(needle);
        let mut search_from = off;
        loop {
            let hit = search_from + finder.find(&bytes[search_from..])?;
            if is_lead(&bytes[hit]) {
                return Some(bytes[..hit].iter().filter(|b| is_lead(b)).count());
            }
            search_from = hit + 1;
        }
    }
    // Other multibyte encodings (`iter_char_bytes` knows their
    // boundaries): walk the boundaries lazily, only as far as each hit.
    // A hit that lands inside a character is not a match; resume one
    // byte later.
    let mut chars = inner.iter_char_bytes();
    let mut cp = 0usize;
    let mut off = 0usize;
    while cp < anchor {
        let ch = chars.next()?;
        off += ch.len();
        cp += 1;
    }
    let _ = enc;
    let finder = memchr::memmem::Finder::new(needle);
    let mut search_from = off;
    loop {
        let hit = search_from + finder.find(&bytes[search_from..])?;
        while off < hit {
            let ch = chars.next()?;
            off += ch.len();
            cp += 1;
        }
        if off == hit {
            return Some(cp);
        }
        search_from = hit + 1;
    }
}

/// `substring_char_index` with `rev` on a multibyte receiver: the
/// rightmost boundary-aligned hit starting at character `anchor` or
/// earlier. Boundaries are tabulated only up to the anchor, and each
/// `rfind` candidate is checked against them by binary search.
fn substring_char_index_rev_multibyte(
    inner: &RStringInner,
    needle: &[u8],
    anchor: usize,
) -> Option<usize> {
    let bytes = inner.as_bytes();
    let mut bounds: Vec<usize> = Vec::new();
    let mut off = 0usize;
    for ch in inner.iter_char_bytes() {
        if bounds.len() > anchor {
            break;
        }
        bounds.push(off);
        off += ch.len();
    }
    let mut end = match bounds.get(anchor) {
        Some(&b) => b.saturating_add(needle.len()).min(bytes.len()),
        None => bytes.len(),
    };
    loop {
        let hit = memchr::memmem::rfind(&bytes[..end], needle)?;
        if let Ok(cp) = bounds.binary_search(&hit) {
            return Some(cp);
        }
        // Not a boundary (so `hit >= 1`: byte 0 always is one): the next
        // candidate must start before `hit`.
        end = hit + needle.len() - 1;
    }
}

fn string_rindex_string(
    vm: &mut Executor,
    globals: &mut Globals,
    given: &RString,
    needle_val: Value,
    pos_arg: Option<Value>,
) -> Result<Value> {
    let char_len = given.char_length();

    // Resolve `pos`. CRuby clamps a positive overflow down to char_len
    // (so `"abc".rindex("a", 100)` works) and returns nil when the
    // negative offset wraps past the start of the string.
    let max_char_pos = match pos_arg {
        Some(p) => {
            let n = p.num2long(vm, globals)?;
            match given.conv_char_index2(n) {
                Some(pos) => pos.min(char_len),
                None => return Ok(Value::nil()),
            }
        }
        None => char_len,
    };

    let needle_inner = needle_val.is_rstring_inner().unwrap();
    // `rb_str_rindex` refuses a broken needle before it searches, so it
    // never reaches the regex path below — which would refuse the
    // *receiver* instead, with an ArgumentError CRuby does not raise.
    if !needle_can_match(&needle_inner) {
        return Ok(Value::nil());
    }
    let needle_bytes = needle_inner.as_bytes();

    // Empty needle: `rindex("", k)` == k, capped at char_len.
    if needle_bytes.is_empty() {
        return Ok(Value::integer(max_char_pos as i64));
    }

    // Non-UTF-8 or broken-UTF-8 receiver: encoding-aware reverse
    // byte search at character boundaries (`rmatch_indices` below
    // needs a valid `&str`; CRuby allows String needles on broken
    // receivers).
    if !given.encoding().is_utf8_compatible() || !given.is_valid_encoding() {
        return Ok(
            match substring_char_index(given, &needle_inner, max_char_pos, true) {
                Some(cp) => Value::integer(cp as i64),
                None => Value::nil(),
            },
        );
    }

    // The regex path requires valid UTF-8; preserve that contract for
    // the fast path so behaviour is identical (broken UTF-8 keeps
    // raising ArgumentError rather than silently scanning bytes).
    let haystack_str = given.check_utf8()?;
    let needle_str = needle_inner.check_utf8()?;

    // Translate the char-level cap into a byte cap on the match start.
    // ASCII-only haystacks skip the chars() walk; for those byte == char.
    let max_byte_start = if max_char_pos >= char_len {
        haystack_str.len()
    } else if given.is_ascii_only() {
        max_char_pos
    } else {
        haystack_str
            .char_indices()
            .nth(max_char_pos)
            .map(|(i, _)| i)
            .unwrap_or(haystack_str.len())
    };

    // Reverse two-way scan for the rightmost match that *starts* at or
    // before `max_byte_start`; the match itself may run past it
    // (`"blablabla".rindex("blab", 2)` is 0). Capping the haystack at
    // `max_byte_start + needle.len()` makes `rfind`'s rightmost
    // contained match exactly that one. `rmatch_indices`, which this
    // replaces, walks *non-overlapping* matches from the right, so it
    // stepped over the earlier of two overlapping ones and answered nil.
    // UTF-8 is self-synchronizing, so a valid needle can only match on a
    // character boundary — the byte cap needs no boundary alignment.
    let bytes = haystack_str.as_bytes();
    let needle_b = needle_str.as_bytes();
    let end = max_byte_start
        .saturating_add(needle_b.len())
        .min(bytes.len());
    let byte_pos = memchr::memmem::rfind(&bytes[..end], needle_b);

    let Some(p) = byte_pos else {
        return Ok(Value::nil());
    };

    let char_pos = if given.is_ascii_only() {
        p
    } else {
        given.byte_to_char_index(p)?
    };
    Ok(Value::integer(char_pos as i64))
}

///
/// ### String#length
///
/// - length -> Integer
/// - size -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/length.html]
#[monoruby_builtin]
fn length(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Use the encoding-aware char counter; it always succeeds (broken
    // UTF-8 falls back to byte count, matching CRuby).
    let length = lfp.self_val().as_rstring_inner().char_length();
    Ok(Value::integer(length as i64))
}

///
/// ### String#bytesize
///
/// - bytesize -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/bytesize.html]
#[monoruby_builtin]
fn bytesize(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let length = lfp.self_val().as_rstring_inner().len();
    Ok(Value::integer(length as i64))
}

/// `String#length`/`#size` for a `LinkMode::C` receiver (a frozen
/// literal or a folded constant): the encoding-aware char count is a
/// compile-time constant. A non-constant receiver keeps the builtin
/// call (char counting is not a field read).
fn string_length_gen(
    state: &mut AbstractState,
    _ir: &mut AsmIr,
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
    let Some(v) = state.concrete_value(callsite.recv) else {
        return false;
    };
    let Some(inner) = v.is_plain_rstring_inner() else {
        return false;
    };
    let n = inner.char_length() as i64;
    let Some(imm) = Immediate::check_fixnum(n) else {
        return false;
    };
    state.def_C(callsite.dst, imm);
    true
}

/// `String#empty?` for a `LinkMode::C` receiver: a compile-time bool.
fn string_empty_gen(
    state: &mut AbstractState,
    _ir: &mut AsmIr,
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
    let Some(v) = state.concrete_value(callsite.recv) else {
        return false;
    };
    let Some(inner) = v.is_plain_rstring_inner() else {
        return false;
    };
    state.def_C(callsite.dst, Immediate::bool(inner.is_empty()));
    true
}

/// `String#to_sym`/`#intern` for a `LinkMode::C` receiver: Symbols are
/// interned and identity-stable, so the conversion is a compile-time
/// constant. Content that cannot name a symbol (invalid in its own
/// encoding) declines to the builtin, which raises.
fn string_to_sym_gen(
    state: &mut AbstractState,
    _ir: &mut AsmIr,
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
    let Some(v) = state.concrete_value(callsite.recv) else {
        return false;
    };
    let Some(inner) = v.is_plain_rstring_inner() else {
        return false;
    };
    let Ok(id) = intern_string(store, inner) else {
        return false;
    };
    state.def_C(callsite.dst, Immediate::symbol(id));
    true
}

fn string_bytesize(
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
    let dst = callsite.dst;
    // A constant receiver's byte length is a compile-time constant.
    if let Some(v) = state.concrete_value(callsite.recv)
        && let Some(inner) = v.is_plain_rstring_inner()
        && let Some(imm) = Immediate::check_fixnum(inner.len() as i64)
    {
        state.def_C(dst, imm);
        return true;
    }
    state.load(ir, callsite.recv, GP::Rdi);
    // Pure-LIR container length (no arch-specific closure): inline-or-heap byte
    // length of the string receiver in Rdi, fixnum-tagged into Rax.
    ir.string_len_fixnum(GP::Rax, GP::Rdi);
    state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    if let Some(dst) = dst {
        state.set_int_range(dst, crate::codegen::jitgen::IntRange::NONNEG);
    }
    true
}

///
/// ### String#ord
///
/// - ord -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/ord.html]
#[monoruby_builtin]
fn ord(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(
        lfp.self_val().as_rstring_inner().first_code()? as _,
    ))
}

///
/// ### String#chr
///
/// - chr -> String
///
/// Returns a one-character string with the first character of `self`,
/// preserving `self`'s encoding. Returns an empty copy if `self` is empty.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/chr.html]
#[monoruby_builtin]
fn chr(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let enc = inner.encoding();
    let first = inner.iter_char_bytes().next().unwrap_or(&[]);
    Ok(Value::string_from_inner(RStringInner::from_encoding(
        first, enc,
    )))
}

///
/// ### String#append_as_bytes
///
/// - append_as_bytes(*objects) -> self
///
/// Appends each argument to `self`. Strings are appended verbatim (their
/// bytes are copied without any encoding conversion). Integers are
/// truncated to a single byte (the least significant byte, with negative
/// values wrapping). Unlike `<<`, the receiver's encoding is never
/// altered, even if the resulting bytes form an invalid sequence.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/append_as_bytes.html]
#[monoruby_builtin]
fn append_as_bytes(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    self_.ensure_not_frozen(&globals.store)?;
    let args = lfp.arg(0).as_array();
    for arg in args.iter().copied() {
        match arg.unpack() {
            RV::String(s) => {
                self_
                    .as_rstring_inner_mut()
                    .extend_from_slice_no_validate(s.as_bytes());
            }
            RV::Fixnum(i) => {
                let byte = (i & 0xff) as u8;
                self_
                    .as_rstring_inner_mut()
                    .extend_from_slice_no_validate(&[byte]);
            }
            RV::BigInt(big) => {
                let lo = big.iter_u64_digits().next().unwrap_or(0);
                let byte = if big.sign() == num::bigint::Sign::Minus {
                    (lo.wrapping_neg() & 0xff) as u8
                } else {
                    (lo & 0xff) as u8
                };
                self_
                    .as_rstring_inner_mut()
                    .extend_from_slice_no_validate(&[byte]);
            }
            _ => {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong argument type {} (expected String or Integer)",
                    arg.real_class(&globals.store).id().get_name(&globals.store)
                )));
            }
        }
    }
    Ok(self_)
}

/// Padding direction shared by `ljust` / `rjust` / `center`.
#[derive(Copy, Clone, PartialEq, Eq)]
enum PadSide {
    Left,
    Right,
    Center,
}

/// Compute the byte length of `n_chars` characters worth of `pad`,
/// repeated by char count. ASCII pads short-circuit; multibyte
/// iterates `iter_char_bytes` only across the final partial cycle.
fn pad_byte_size(pad: &RStringInner, n_chars: usize) -> usize {
    if n_chars == 0 {
        return 0;
    }
    let pad_chars = pad.char_length();
    let pad_bytes = pad.as_bytes().len();
    // ASCII / fixed-width 1-byte/char encodings: char_count == byte_count.
    if pad_chars == pad_bytes {
        return n_chars;
    }
    let repeats = n_chars / pad_chars;
    let remainder = n_chars % pad_chars;
    let remainder_bytes: usize = pad.iter_char_bytes().take(remainder).map(|s| s.len()).sum();
    repeats * pad_bytes + remainder_bytes
}

/// Append `n_chars` characters of `pad` to `out`, repeating as needed.
/// Single-byte ASCII pads use `resize` (`memset`); multibyte pads walk
/// `iter_char_bytes` only for the final partial cycle.
fn write_pad(out: &mut SmallVec<[u8; STRING_INLINE_CAP]>, pad: &RStringInner, n_chars: usize) {
    if n_chars == 0 {
        return;
    }
    let pad_bytes = pad.as_bytes();
    let pad_chars = pad.char_length();
    // Single-byte ASCII pad — the dominant `" "` case. `resize` lowers
    // to a `memset` and stays inline for small SmallVecs.
    if pad_bytes.len() == 1 {
        let new_len = out.len() + n_chars;
        out.resize(new_len, pad_bytes[0]);
        return;
    }
    // ASCII / fixed-width pad with ≥2 bytes: char==byte, repeat with
    // memcpy for full cycles, slice for the remainder.
    if pad_chars == pad_bytes.len() {
        let repeats = n_chars / pad_chars;
        let remainder = n_chars % pad_chars;
        for _ in 0..repeats {
            out.extend_from_slice(pad_bytes);
        }
        if remainder > 0 {
            out.extend_from_slice(&pad_bytes[..remainder]);
        }
        return;
    }
    // Multibyte path: each full cycle is `pad_bytes.len()` bytes (memcpy),
    // the partial remainder walks `iter_char_bytes`.
    let repeats = n_chars / pad_chars;
    let remainder = n_chars % pad_chars;
    for _ in 0..repeats {
        out.extend_from_slice(pad_bytes);
    }
    if remainder > 0 {
        for slice in pad.iter_char_bytes().take(remainder) {
            out.extend_from_slice(slice);
        }
    }
}

/// Native padding for `ljust` / `rjust` / `center`. Builds the output
/// into a single buffer (one allocation), with a `memset`/`memcpy` fast
/// path for ASCII pads. Encoding compatibility between `self_inner`
/// and `pad_inner` is the caller's responsibility (typically via
/// `check_string_encoding_compat`). `None` when the allocator refuses
/// the padded length (a NoMemoryError for the caller to raise).
fn pad_string_inner(
    self_inner: &RStringInner,
    width: i64,
    pad_inner: &RStringInner,
    side: PadSide,
    out_enc: crate::value::Encoding,
    default_pad: bool,
) -> Option<RStringInner> {
    let self_chars = self_inner.char_length();
    let self_bytes = self_inner.as_bytes();
    // No padding needed: CRuby returns a *fresh* String (not self),
    // so clone — preserves the cached code range.
    if width <= 0 || (width as usize) <= self_chars {
        return Some(self_inner.clone());
    }
    let needed = (width as usize) - self_chars;
    let (head, tail) = match side {
        PadSide::Left => (0, needed),
        PadSide::Right => (needed, 0),
        PadSide::Center => {
            // CRuby gives the extra character to the tail when `needed`
            // is odd (`"x".center(10, "ab") == "ababxababa"`).
            let h = needed / 2;
            (h, needed - h)
        }
    };
    let head_bytes = pad_byte_size(pad_inner, head);
    let tail_bytes = pad_byte_size(pad_inner, tail);
    let total = head_bytes
        .checked_add(self_bytes.len())
        .and_then(|n| n.checked_add(tail_bytes))
        .filter(|total| string_capa_available(*total))?;
    let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(total);
    write_pad(&mut out, pad_inner, head);
    out.extend_from_slice(self_bytes);
    write_pad(&mut out, pad_inner, tail);
    debug_assert_eq!(out.len(), total);

    // Output ASCII-ness is closed under concatenation: SevenBit + SevenBit
    // stays SevenBit, so we can tag the result without re-scanning.
    if self_inner.is_ascii_only() && pad_inner.is_ascii_only() {
        return Some(RStringInner::from_ascii_bytes(out, out_enc));
    }
    // `rb_str_justify` records the receiver's code range, AND-ed with
    // the pad's when one was given — and the default `" "` is a bare
    // byte, not a String, so a UTF-16 receiver padded with it a byte at
    // a time still says it is valid. A broken result is classified on
    // first use instead.
    let cr = if default_pad {
        self_inner.code_range()
    } else {
        match (self_inner.code_range(), pad_inner.code_range()) {
            (CodeRange::SevenBit, CodeRange::SevenBit) => CodeRange::SevenBit,
            (CodeRange::SevenBit | CodeRange::Valid, CodeRange::SevenBit | CodeRange::Valid) => {
                CodeRange::Valid
            }
            _ => CodeRange::Unknown,
        }
    };
    if cr == CodeRange::Broken || cr == CodeRange::Unknown || out_enc != self_inner.encoding() {
        return Some(RStringInner::from_encoding(&out, out_enc));
    }
    Some(RStringInner::from_buf_cr(out, out_enc, cr))
}

/// Common entry point shared by `ljust` / `rjust` / `center`. Handles
/// argument coercion, encoding compatibility check, and the empty-pad
/// `ArgumentError`, then delegates to `pad_string_inner`.
fn pad_builtin(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, side: PadSide) -> Result<Value> {
    let self_val = lfp.self_val();
    let self_inner = self_val.as_rstring_inner();
    let width = lfp.arg(0).num2long(vm, globals)?;
    if let Some(arg) = lfp.try_arg(1) {
        // The encoding-compat check must precede the `to_str`
        // coercion: `coerce_to_rstring` may invoke arbitrary Ruby on
        // a non-String pad, after which `arg`'s identity is stale.
        if let Some(arg_inner) = arg.is_rstring_inner() {
            check_string_encoding_compat(self_inner, arg_inner, globals)?;
        }
        let pad = arg.coerce_to_rstring(vm, globals)?;
        if pad.as_bytes().is_empty() {
            return Err(MonorubyErr::zero_width_padding());
        }
        // Padding actually added makes the result the *negotiated*
        // encoding of receiver and pad ("abc" in IBM437 padded with
        // "あ" comes back UTF-8); the unpadded copy keeps self's.
        let out_enc = self_inner
            .compatible_encoding(&pad)
            .unwrap_or_else(|| self_inner.encoding());
        match pad_string_inner(self_inner, width, &pad, side, out_enc, false) {
            Some(result) => Ok(Value::string_from_inner(result)),
            None => Err(no_memory_error(vm, globals)),
        }
    } else {
        // Default padding is a single US-ASCII space. Synthesise it
        // inline rather than allocating a per-call placeholder — the
        // 1-byte SmallVec stays inline.
        let pad = RStringInner::from_ascii_bytes(
            smallvec::smallvec![b' '],
            crate::value::Encoding::UsAscii,
        );
        let enc = self_inner.encoding();
        match pad_string_inner(self_inner, width, &pad, side, enc, true) {
            Some(result) => Ok(Value::string_from_inner(result)),
            None => Err(no_memory_error(vm, globals)),
        }
    }
}

///
/// ### String#ljust
///
/// - ljust(width, padding = ' ') -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/ljust.html]
#[monoruby_builtin]
fn ljust(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    pad_builtin(vm, globals, lfp, PadSide::Left)
}

///
/// ### String#rjust
///
/// - rjust(width, padding = ' ') -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/rjust.html]
#[monoruby_builtin]
fn rjust(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    pad_builtin(vm, globals, lfp, PadSide::Right)
}

///
/// ### String#lines
///
/// - lines(rs = $/, chomp: false) -> [String]
/// - lines(rs = $/, chomp: false) {|line| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/lines.html]
#[monoruby_builtin]
fn lines(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let receiver = lfp.self_val();
    let chomp = lfp.try_arg(1).map(|v| v.as_bool()).unwrap_or(false);
    // Zero-copy shared (CoW) line views, built eagerly before any block.
    if let Some(bh) = lfp.block() {
        vm.with_temp_scope(|vm| {
            let (lines, sep) = build_lines(vm, globals, receiver, lfp.try_arg(0), chomp)?;
            yield_lines(vm, globals, bh, lines, sep)
        })?;
        Ok(receiver)
    } else {
        let (lines, _) =
            vm.with_temp_scope(|vm| build_lines(vm, globals, receiver, lfp.try_arg(0), chomp))?;
        Ok(Value::array_from_vec(lines))
    }
}

///
/// ### String#bytes
///
/// - bytes -> [Integer]
/// - bytes {|byte| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/bytes.html]
#[monoruby_builtin]
fn bytes(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let receiver = lfp.self_val();
    if let Some(bh) = lfp.block() {
        yield_live_bytes(vm, globals, receiver, bh)?;
        Ok(receiver)
    } else {
        Ok(Value::array_from_iter(
            receiver
                .as_rstring_inner()
                .iter()
                .map(|b| Value::integer(*b as i64)),
        ))
    }
}

/// The block may change the receiver, so each byte is read from it as
/// it is now, by index — CRuby's `rb_str_enumerate_bytes` walk, which
/// sees what the block wrote and stops at the current end. An iterator
/// over the bytes would keep reading a buffer the block may have freed.
fn yield_live_bytes(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    bh: BlockHandler,
) -> Result<()> {
    let data = vm.get_block_data(globals, bh)?;
    let mut i = 0;
    while let Some(b) = receiver.as_rstring_inner().as_bytes().get(i).copied() {
        vm.invoke_block(globals, &data, &[Value::integer(b as i64)])?;
        i += 1;
    }
    Ok(())
}

///
/// ### String#getbyte
///
/// - getbyte(index) -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/getbyte.html]
#[monoruby_builtin]
fn getbyte(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let receiver = lfp.self_val();
    // The index first: its `to_int` may change the receiver, whose
    // length is read after it (`rb_str_getbyte`).
    let mut idx = lfp.arg(0).num2long(vm, globals)?;
    let s = receiver.as_rstring_inner();
    let len = s.len() as i64;
    if idx < 0 {
        idx += len;
    }
    if idx < 0 || idx >= len {
        Ok(Value::nil())
    } else {
        Ok(Value::integer(s[idx as usize] as i64))
    }
}

///
/// ### String#setbyte
///
/// - setbyte(index, value) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/setbyte.html]
#[monoruby_builtin]
fn setbyte(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_ = lfp.self_val();
    // Both arguments are converted before the length is read — the
    // index, then the value, as `rb_str_setbyte` converts them — and
    // each only once: a `to_int` may change the receiver.
    let pos = lfp.arg(0).num2long(vm, globals)?;
    let byte_val = lfp.arg(1).coerce_to_int_i64(vm, globals)?;
    let len = self_.as_rstring_inner().len() as i64;
    let idx = if pos < 0 { pos + len } else { pos };
    if idx < 0 || idx >= len {
        return Err(MonorubyErr::indexerr(format!("index {pos} out of string")));
    }
    self_
        .as_rstring_inner_mut()
        .set_byte(idx as usize, byte_val as u8);
    Ok(lfp.arg(1))
}

/// JIT inliner for `String#getbyte`: guards the index to a fixnum (deopt
/// otherwise — the interpreter handles `to_int` coercion / TypeError) and
/// emits the load + bounds check inline. Out-of-range yields nil inline, so
/// `while b = s.getbyte(i)` loops don't deopt at termination.
fn string_getbyte(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;
    state.load(ir, recv, GP::Rdi);
    state.load_fixnum(ir, args, GP::Rsi);
    if dst.is_some() {
        ir.inline(move |r#gen, _, _, _| r#gen.emit_string_getbyte());
        // result is a fixnum or nil
        state.def_reg2acc(ir, GP::Rax, dst);
    }
    true
}

/// JIT inliner for `String#setbyte`: guards both arguments to fixnums and
/// emits the byte store inline. Frozen/chilled receivers and out-of-range
/// indices deopt — the interpreter raises (or warns and unchills) there.
fn string_setbyte(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 2 {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;
    state.load(ir, recv, GP::Rdi);
    state.load_fixnum(ir, args, GP::Rsi);
    state.load_fixnum(ir, args + 1usize, GP::Rdx);
    let deopt = ir.new_deopt(state);
    ir.inline(move |r#gen, _, labels, _| {
        let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
        r#gen.emit_string_setbyte(&d)
    });
    if dst.is_some() {
        // setbyte returns its value argument (a fixnum after the guard above)
        state.load(ir, args + 1usize, GP::Rax);
        state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    }
    true
}

///
/// ### String#byteslice
///
/// - byteslice(nth) -> String | nil
/// - byteslice(nth, len) -> String | nil
/// - byteslice(range) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/byteslice.html]
#[monoruby_builtin]
fn byteslice(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    // Every index is converted before the receiver is read: a `to_int`
    // may change it, and a length read before that would cut past the
    // end of what is left.
    let arg0 = lfp.arg(0);
    let range = arg0.is_range();
    let (start_arg, end_arg, len_arg) = if let Some(range) = range {
        // `byteslice(range, length)` is rejected — range form takes
        // exactly one argument.
        if lfp.try_arg(1).is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                globals,
                lfp.arg(0),
                INTEGER_CLASS,
            ));
        }
        let start = if range.start().is_nil() {
            0
        } else {
            range.start().num2long(vm, globals)?
        };
        let end = if range.end().is_nil() {
            None
        } else {
            Some(range.end().num2long(vm, globals)?)
        };
        (start, end, None)
    } else {
        let i = lfp.arg(0).num2long(vm, globals)?;
        let len = match lfp.try_arg(1) {
            Some(arg1) => Some(arg1.num2long(vm, globals)?),
            None => None,
        };
        (i, None, len)
    };
    let s = self_.as_rstring_inner();
    let byte_len = s.len();
    let enc = s.encoding();

    let conv_byte_index = |i: i64| -> Option<usize> {
        if i >= 0 {
            if (i as usize) < byte_len {
                Some(i as usize)
            } else {
                None
            }
        } else {
            let idx = byte_len as i64 + i;
            if idx < 0 { None } else { Some(idx as usize) }
        }
    };

    if let Some(range) = range {
        let start = start_arg;
        // For endless ranges, treat the end as `byte_len` so the slice
        // extends to the end of the string. Apply the inclusive/
        // exclusive bookkeeping uniformly below.
        let endless = end_arg.is_none();
        let end = end_arg.unwrap_or(byte_len as i64);
        let start = match {
            if start >= 0 {
                if (start as usize) <= byte_len {
                    Some(start as usize)
                } else {
                    None
                }
            } else {
                let idx = byte_len as i64 + start;
                if idx < 0 { None } else { Some(idx as usize) }
            }
        } {
            Some(s) => s,
            None => return Ok(Value::nil()),
        };
        let end = if endless {
            byte_len
        } else if end >= 0 {
            let e = if range.exclude_end() {
                end as usize
            } else {
                (end as usize).saturating_add(1)
            };
            e.min(byte_len)
        } else {
            // Only an out-of-range *begin* is nil; an end that resolves
            // below zero just makes the slice empty
            // (`"hello".byteslice(2..-99)` is `""`, not nil).
            let idx = byte_len as i64 + end;
            let e = if range.exclude_end() { idx } else { idx + 1 };
            if e <= 0 {
                0
            } else {
                (e as usize).min(byte_len)
            }
        };
        if start > end {
            return Ok(Value::string_from_inner(RStringInner::from_encoding(
                &[],
                enc,
            )));
        }
        // Zero-copy shared substring when long enough (CoW).
        Ok(string_substring(self_, start, end))
    } else {
        let i = start_arg;
        if let Some(len) = len_arg {
            // byteslice(nth, len)
            if len < 0 {
                return Ok(Value::nil());
            }
            let start = match {
                if i >= 0 {
                    if (i as usize) <= byte_len {
                        Some(i as usize)
                    } else {
                        None
                    }
                } else {
                    let idx = byte_len as i64 + i;
                    if idx < 0 { None } else { Some(idx as usize) }
                }
            } {
                Some(s) => s,
                None => return Ok(Value::nil()),
            };
            let end = (start + len as usize).min(byte_len);
            // Zero-copy shared substring when long enough (CoW).
            Ok(string_substring(self_, start, end))
        } else {
            // byteslice(nth)
            match conv_byte_index(i) {
                Some(idx) => Ok(Value::string_from_inner(RStringInner::from_substring(
                    s,
                    idx,
                    idx + 1,
                ))),
                None => Ok(Value::nil()),
            }
        }
    }
}

///
/// ### String#bytesplice
///
/// - bytesplice(index, length, str) -> self
/// - bytesplice(index, length, str, str_index, str_length) -> self
/// - bytesplice(range, str) -> self
/// - bytesplice(range, str, str_range) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/bytesplice.html]
#[monoruby_builtin]
fn bytesplice(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let arg_count = if lfp.try_arg(4).is_some() {
        5
    } else if lfp.try_arg(3).is_some() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 4, expected 2, 3, or 5)",
        ));
    } else if lfp.try_arg(2).is_some() {
        3
    } else if lfp.try_arg(1).is_some() {
        2
    } else {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 1, expected 2, 3, or 5)",
        ));
    };

    let mut self_ = lfp.self_val();
    let byte_len = self_.as_rstring_inner().len();

    // `rb_str_bytesplice`: two arguments are `(range, str)`, five are
    // `(index, length, str, str_index, str_length)`, and three are
    // `(index, length, str)` only when the first is an Integer — anything
    // else there is read as the Range of `(range, str, str_range)`.
    let range_form = arg_count == 2 || (arg_count == 3 && !lfp.arg(0).is_integer());
    let not_a_range = |globals: &Globals, v: Value| {
        MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Range)",
            v.builtin_class_name(&globals.store)
        ))
    };
    let (start, splice_len) = if range_form {
        let arg0 = lfp.arg(0);
        let range = arg0.is_range().ok_or_else(|| not_a_range(globals, arg0))?;
        let rstart = range.start().num2long(vm, globals)?;
        let rend = range.end().num2long(vm, globals)?;
        // The Range form reports an out-of-range left boundary the way
        // `rb_range_beg_len` does under `bytesplice` — a RangeError
        // naming the range — where the (index, length) form raises the
        // IndexError `conv_byte_index_for_splice` builds.
        let start = conv_byte_index_for_splice(rstart, byte_len).map_err(|_| {
            MonorubyErr::rangeerr(format!(
                "{} out of range",
                lfp.arg(0).inspect(&globals.store)
            ))
        })?;
        let end = if rend >= 0 {
            let e = if range.exclude_end() {
                rend as usize
            } else {
                (rend as usize).saturating_add(1)
            };
            e.min(byte_len)
        } else {
            let idx = byte_len as i64 + rend;
            if idx < 0 {
                // Negative end that resolves below 0 means length=0 (insert, no replace)
                0
            } else {
                let e = if range.exclude_end() {
                    idx as usize
                } else {
                    (idx as usize).saturating_add(1)
                };
                e.min(byte_len)
            }
        };
        let len = if end > start { end - start } else { 0 };
        (start, len)
    } else {
        // index, length form
        let idx = lfp.arg(0).num2long(vm, globals)?;
        let len = lfp.arg(1).num2long(vm, globals)?;
        if len < 0 {
            return Err(MonorubyErr::indexerr(format!("negative length {}", len)));
        }
        let start = conv_byte_index_for_splice(idx, byte_len)?;
        let splice_len = (len as usize).min(byte_len - start);
        (start, splice_len)
    };

    // Determine the replacement string and optional sub-range
    let (str_arg_idx, has_src_range) = if range_form {
        // range form: bytesplice(range, str) or bytesplice(range, str, str_range)
        (1, arg_count == 3)
    } else {
        // index form: bytesplice(idx, len, str) or bytesplice(idx, len, str, str_idx, str_len)
        (2, arg_count == 5)
    };

    // `StringValue`: `#to_str` counts, and anything else is a TypeError.
    let str_val = lfp
        .arg(str_arg_idx)
        .coerce_to_rstring(vm, globals)?
        .as_val();
    let str_inner = str_val.as_rstring_inner();
    let str_bytes = str_inner.as_bytes();
    let str_byte_len = str_bytes.len();

    // The byte span of `replacement` inside `str_bytes`, kept alongside
    // the slice: an empty span still has a position, and CRuby checks
    // *that* position against the source's character boundaries
    // (`"abc".bytesplice(0, 3, "\u3042\u3044", 1, 0)` is an IndexError,
    // not a no-op).
    let mut src_span = (0usize, 0usize);
    let replacement = if has_src_range {
        if range_form {
            // bytesplice(range, str, str_range)
            let src_range = lfp.arg(str_arg_idx + 1);
            let src_range = src_range
                .is_range()
                .ok_or_else(|| not_a_range(globals, src_range))?;
            let src_start = src_range.start().num2long(vm, globals)?;
            let src_end = src_range.end().num2long(vm, globals)?;
            // Same as the receiver's range above: an out-of-range left
            // boundary is a RangeError naming the range.
            let src_start_i = src_start;
            let src_start =
                conv_byte_index_for_splice(src_start_i, str_byte_len).map_err(|_| {
                    MonorubyErr::rangeerr(format!(
                        "{} out of range",
                        lfp.arg(str_arg_idx + 1).inspect(&globals.store)
                    ))
                })?;
            let src_end_val = if src_end >= 0 {
                let e = if src_range.exclude_end() {
                    src_end as usize
                } else {
                    (src_end as usize).saturating_add(1)
                };
                e.min(str_byte_len)
            } else {
                let idx = str_byte_len as i64 + src_end;
                if idx < 0 {
                    0
                } else {
                    let e = if src_range.exclude_end() {
                        idx as usize
                    } else {
                        (idx as usize).saturating_add(1)
                    };
                    e.min(str_byte_len)
                }
            };
            let src_end_val = src_end_val.max(src_start);
            src_span = (src_start, src_end_val);
            &str_bytes[src_start..src_end_val]
        } else {
            // bytesplice(idx, len, str, str_idx, str_len)
            let src_idx = lfp.arg(str_arg_idx + 1).num2long(vm, globals)?;
            let src_len = lfp.arg(str_arg_idx + 2).num2long(vm, globals)?;
            if src_len < 0 {
                return Err(MonorubyErr::indexerr(format!(
                    "negative length {}",
                    src_len
                )));
            }
            let src_start = conv_byte_index_for_splice(src_idx, str_byte_len)?;
            let src_splice_len = (src_len as usize).min(str_byte_len - src_start);
            src_span = (src_start, src_start + src_splice_len);
            &str_bytes[src_start..src_start + src_splice_len]
        }
    } else {
        str_bytes
    };

    // `str_check_byte_pos`: both ends of the receiver's span, and of
    // the source's when one was given, have to be character boundaries
    // in their own encoding — whatever that encoding is, not only
    // UTF-8 (`"あ".encode("EUC-JP").bytesplice(1, 1, "Z")` is the same
    // IndexError as in UTF-8).
    let boundary_err = |pos: usize| {
        MonorubyErr::indexerr(format!("offset {pos} does not land on character boundary"))
    };
    let self_enc = self_.as_rstring_inner().encoding();
    let str_enc = str_inner.encoding();
    {
        let inner = self_.as_rstring_inner();
        for pos in [start, start + splice_len] {
            if !is_byte_pos_boundary(&inner, pos) {
                return Err(boundary_err(pos));
            }
        }
    }
    if has_src_range {
        for pos in [src_span.0, src_span.1] {
            if !is_byte_pos_boundary(&str_inner, pos) {
                return Err(boundary_err(pos));
            }
        }
    }

    // Encoding-compatibility is delegated to `bytesplice_with`,
    // which raises `Encoding::CompatibilityError` (matching CRuby)
    // when the receiver and replacement disagree. The bytes were
    // already extracted as a sub-slice, so we wrap them with the
    // source string's encoding to preserve its semantics — the
    // splice can promote the receiver's encoding (e.g. US-ASCII
    // target + UTF-8 replacement → UTF-8 result, mirroring
    // `String#+`).
    //
    // *Empty* replacements are special: `s.clear` (and
    // `s.bytesplice(0, n, "")`) must not promote the receiver's
    // encoding to the replacement's, since no source bytes are
    // actually introduced. Tag the empty slice with the
    // receiver's own encoding so `compatible_encoding`'s
    // empty-other rule trivially returns `self_enc`.
    let repl_enc = if replacement.is_empty() {
        self_enc
    } else {
        str_enc
    };
    let repl_inner = RStringInner::from_encoding_scanned(replacement, repl_enc);
    self_
        .as_rstring_inner_mut()
        .bytesplice_with(start, splice_len, &repl_inner, &globals.store)?;

    Ok(self_)
}

/// Convert a signed byte index to unsigned, raising IndexError if out of bounds.
/// For splice operations, index == byte_len is valid (for appending).
fn conv_byte_index_for_splice(idx: i64, byte_len: usize) -> Result<usize> {
    if idx >= 0 {
        if (idx as usize) <= byte_len {
            Ok(idx as usize)
        } else {
            Err(MonorubyErr::indexerr(format!(
                "index {} out of string",
                idx
            )))
        }
    } else {
        let actual = byte_len as i64 + idx;
        if actual < 0 {
            Err(MonorubyErr::indexerr(format!(
                "index {} out of string",
                idx
            )))
        } else {
            Ok(actual as usize)
        }
    }
}

/// Check if the given byte offset is on a UTF-8 character boundary.
/// Returns true for offset == bytes.len() (end of string).
/// CRuby's `str_check_byte_pos`: whether byte `pos` is where a
/// character of `inner`'s encoding starts, or the end of the string —
/// the offsets `rb_enc_left_char_head` hands back unchanged. UTF-8
/// asks whether the byte is a continuation byte; UTF-16 / UTF-32 ask
/// for unit alignment (and, in UTF-16, that the unit is not the second
/// half of a surrogate pair); the multibyte CJK sets walk from the
/// start; every single-byte encoding is all boundaries.
fn is_byte_pos_boundary(inner: &RStringInner, pos: usize) -> bool {
    let bytes = inner.as_bytes();
    if pos == 0 || pos >= bytes.len() {
        return true;
    }
    let enc = inner.encoding();
    if matches!(enc, Encoding::Utf8(_)) {
        return !matches!(bytes[pos], 0x80..=0xBF);
    }
    match enc.unit_width() {
        2 => {
            pos % 2 == 0
                && !crate::value::rvalue::unicode_unit_at(bytes, pos, enc)
                    .is_some_and(|u| (0xDC00..0xE000).contains(&u))
        }
        4 => pos % 4 == 0,
        _ if mbc_walker(enc).is_some() => is_enc_char_boundary(inner, pos),
        _ => true,
    }
}

///
/// ### String#each_line
///
/// - each_line(rs = $/, chomp: false) {|line| ... } -> self
/// - each_line(rs = $/, chomp: false) -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/each_line.html]
#[monoruby_builtin]
fn each_line(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let receiver = lfp.self_val();
    if let Some(bh) = lfp.block() {
        let chomp = lfp.try_arg(1).map(|v| v.as_bool()).unwrap_or(false);
        // Zero-copy shared (CoW) line views, built eagerly before the
        // block runs so each view references the frozen root buffer.
        vm.with_temp_scope(|vm| {
            let (lines, sep) = build_lines(vm, globals, receiver, lfp.try_arg(0), chomp)?;
            yield_lines(vm, globals, bh, lines, sep)
        })?;
        Ok(receiver)
    } else {
        let mut args = vec![];
        if let Some(rs) = lfp.try_arg(0) {
            args.push(rs);
        }
        // Forward the `chomp:` keyword so the enumerator path matches the
        // block form; the bare positional `args` channel can't carry it
        // (issue #742).
        let kw_args = if let Some(chomp) = lfp.try_arg(1) {
            let mut map = HashmapInner::default();
            map.insert(Value::symbol(IdentId::get_id("chomp")), chomp, vm, globals)?;
            Some(Value::hash_from_inner(map).as_hash())
        } else {
            None
        };
        vm.generate_enumerator_with_kw(IdentId::get_id("each_line"), receiver, args, kw_args, pc)
    }
}

/// Implementation shared by `String#lines` / `#each_line`.
/// Splits `s` per CRuby's record-separator rules:
/// * separator missing or `$/` → uses `"\n"`,
/// * separator `nil`           → returns the whole string,
/// * separator `""`            → splits on runs of two or more `\n`s
///   (paragraph mode); each yielded paragraph keeps a trailing `\n\n`,
/// * any other separator       → splits keeping the separator.
/// When `chomp` is `true`, the trailing separator (or `\r\n` /
/// `\n` / `\r` when separator is the default newline) is removed
/// from each yielded part.
/// Compute the byte ranges (into the receiver's UTF-8 content) of the
/// lines produced by `String#lines` / `#each_line`, per CRuby's
/// record-separator rules:
/// * separator missing or `$/` → uses `"\n"`,
/// * separator `nil`           → the whole string as one line,
/// * separator `""`            → paragraph mode (runs of 2+ `\n`),
/// * any other separator       → splits keeping the separator.
/// With `chomp: true` the trailing separator (or `\r\n` / `\n` / `\r`
/// under the default newline) is trimmed from each range's end.
///
/// The separator's `to_str` coercion may run Ruby code, so it is
/// resolved *before* the receiver's bytes are borrowed — a mid-borrow
/// The `lines` / `each_line` separator as a String *Value*, so its
/// bytes and encoding reach the search intact. `String#split` coerces
/// the same way: a String is taken as it is, whatever its encoding
/// says about its bytes, and anything else is offered `#to_str`.
fn coerce_separator(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<Value> {
    if arg.is_rstring_inner().is_some() {
        return Ok(arg);
    }
    match crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_STR)? {
        Some(v) if v.is_rstring_inner().is_some() => Ok(v),
        _ => Err(MonorubyErr::no_implicit_conversion(
            globals,
            arg,
            STRING_CLASS,
        )),
    }
}

/// mutation would invalidate the slice the ranges index into.
///
/// Also answers the separator a block must leave as it was (CRuby
/// snapshots it, ruby/ruby#20626): the explicit one, as converted,
/// unless it makes the receiver one line or splits it into paragraphs.
fn line_ranges(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    rs_arg: Option<Value>,
    chomp: bool,
) -> Result<(Vec<std::ops::Range<usize>>, Option<Value>)> {
    enum Sep {
        Whole,
        Default,
        Paragraph,
        /// The coerced separator *String*, kept as a Value so its bytes
        /// and encoding survive: a Shift_JIS separator read through a
        /// Rust `String` arrives as replacement characters and then
        /// matches nothing (#1502).
        Str(Value),
    }
    let mut checked = None;
    let sep = match rs_arg {
        // No explicit separator: the default is `$/`. Its "\n" default
        // (and the unset state) keeps the default-newline behaviour
        // (recognising "\r\n"/"\r" line ends under `chomp:`); `nil`
        // slurps the whole string; any other value acts like an
        // explicit separator argument.
        None => match Some(globals.rs()) {
            None => Sep::Default,
            Some(v) if v.is_nil() => Sep::Whole,
            Some(v) => {
                let sep = coerce_separator(vm, globals, v)?;
                let bytes = sep.as_rstring_inner().as_bytes();
                if bytes == b"\n" {
                    Sep::Default
                } else if bytes.is_empty() {
                    Sep::Paragraph
                } else {
                    Sep::Str(sep)
                }
            }
        },
        Some(arg) if arg.is_nil() => Sep::Whole,
        Some(arg) => {
            // CRuby rejects `false`/`true`/Symbol explicitly here, even
            // though `coerce_to_str` would also raise. We mirror that so
            // the spec error class matches (TypeError, not NoMethodError).
            match arg.unpack() {
                RV::Bool(_) | RV::Symbol(_) => {
                    return Err(MonorubyErr::no_implicit_conversion(
                        globals,
                        arg,
                        STRING_CLASS,
                    ));
                }
                _ => {}
            }
            let sep = coerce_separator(vm, globals, arg)?;
            let bytes = sep.as_rstring_inner().as_bytes();
            if !bytes.is_empty() {
                checked = Some(sep);
            }
            if bytes == b"\n" {
                // An explicit `"\n"` is the default separator, not just
                // a one-byte one: `rb_str_enumerate_lines` takes the
                // same branch either way, so `chomp` also removes the
                // `\r` in front of it.
                Sep::Default
            } else if bytes.is_empty() {
                Sep::Paragraph
            } else {
                Sep::Str(sep)
            }
        }
    };
    let inner = receiver.as_rstring_inner();
    // An explicit separator is searched for in the receiver's own
    // bytes, so it keeps its own (#1502). The surrogate view below
    // exists for the `&str`-based machinery; a byte search with a
    // character-head check needs neither it nor the conversion back.
    if let Sep::Str(sep) = &sep {
        let sep_inner = sep.as_rstring_inner();
        // `rb_str_enumerate_lines` runs the separator through
        // `rb_enc_check` first, so an encoding it cannot be read
        // against is an error rather than a separator that never
        // matches — as it already is for `#split`.
        if !inner.is_ascii_only()
            && !sep_inner.is_ascii_only()
            && inner.encoding() != sep_inner.encoding()
        {
            return Err(MonorubyErr::incompatible_encoding(
                &globals.store,
                inner.encoding(),
                sep_inner.encoding(),
            ));
        }
        return Ok((
            split_with_separator_ranges_aligned(&inner, &sep_inner, chomp),
            checked,
        ));
    }
    let mapped = inner.needs_byte_mapping();
    // Splitting a line off is a *byte* operation: CRuby's
    // `rb_str_enumerate_lines` scans for the separator's bytes, and a
    // separator in a self-synchronizing encoding can never match inside
    // another character. Walking the raw bytes rather than a decoded
    // view is what lets a receiver that is broken in its own encoding
    // still yield its lines (`"A\xFF\nB".lines`), which CRuby does and
    // a `regex_view()` cannot. The byte-mapped encodings keep the view,
    // since their separator has to be read in the same surrogate space
    // the ranges are converted back from.
    let view;
    let bytes: &[u8] = if mapped {
        view = inner.regex_view()?;
        view.as_bytes()
    } else {
        inner.as_bytes()
    };
    let ranges = match sep {
        // A `nil` separator makes the whole receiver one line, and
        // `rb_str_enumerate_lines` pushes it without looking at its
        // length — so an empty receiver yields one empty line, where
        // every other separator yields none.
        Sep::Whole => vec![0..bytes.len()],
        Sep::Default => split_with_default_newline_ranges(bytes, chomp),
        Sep::Paragraph => split_paragraph_ranges(bytes, chomp),
        // Handled above, before the view: an explicit separator never
        // reaches the surrogate space.
        Sep::Str(_) => unreachable!(),
    };
    if !mapped {
        return Ok((ranges, checked));
    }
    // Surrogate space: convert view-byte ranges back to receiver-byte
    // ranges (one view *char* is one receiver byte).
    let chars = |range: std::ops::Range<usize>| {
        bytes[range].iter().filter(|b| **b & 0xc0 != 0x80).count()
    };
    let mut out = Vec::with_capacity(ranges.len());
    let mut view_pos = 0usize;
    let mut byte_pos = 0usize;
    for r in ranges {
        byte_pos += chars(view_pos..r.start);
        let start = byte_pos;
        byte_pos += chars(r.start..r.end);
        view_pos = r.end;
        out.push(start..byte_pos);
    }
    Ok((out, checked))
}

/// Build the line Values for `String#lines` / `#each_line` as zero-copy
/// shared (CoW) substrings of the receiver. They are materialised
/// eagerly — before any block runs — so every view references the same
/// frozen root buffer even if a block later mutates the receiver.
fn build_lines(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    rs_arg: Option<Value>,
    chomp: bool,
) -> Result<(Vec<Value>, Option<LinesSep>)> {
    // A separator that is not a String (or nil) yet is converted with
    // the receiver already frozen (`rb_str_new_frozen` first).
    let receiver = match rs_arg {
        Some(rs) if !rs.is_nil() && !all_strings([rs]) => receiver_copy(vm, receiver),
        _ => receiver,
    };
    // Dummy encodings (CRuby): the wide ones (UTF-16 / UTF-32 without
    // endianness) have no visible line structure — the whole string is
    // one line; the byte-oriented ones (UTF-7, …) fail converting the
    // separator into the string's encoding.
    let enc = receiver.as_rstring_inner().encoding();
    if let crate::value::Encoding::Other(_) = enc {
        match enc.name() {
            "UTF-16" | "UTF-32" => {
                let len = receiver.as_rstring_inner().len();
                return Ok((vec![string_substring(receiver, 0, len)], None));
            }
            name => {
                return Err(MonorubyErr::converter_not_found_error(
                    &globals.store,
                    format!("code converter not found (UTF-8 to {})", name),
                ));
            }
        }
    }
    let (ranges, sep) = line_ranges(vm, globals, receiver, rs_arg, chomp)?;
    // CRuby checks the separator after each line its search found, and
    // the receiver ends in one exactly when there is no rest after them.
    let sep = sep.map(|sep| LinesSep {
        sep,
        last_checked: receiver
            .as_rstring_inner()
            .as_bytes()
            .ends_with(sep.as_rstring_inner().as_bytes()),
    });
    let lines = ranges
        .into_iter()
        .map(|r| string_substring(receiver, r.start, r.end))
        .collect();
    Ok((lines, sep))
}

/// The separator `each_line`'s block must leave as it was, and whether
/// the last line came from a hit of it (rather than being the rest of
/// the receiver after the last hit, which CRuby yields unchecked).
#[derive(Clone, Copy)]
struct LinesSep {
    sep: Value,
    last_checked: bool,
}

/// Yield `lines` (built by [`build_lines`]) to `bh`, checking the
/// separator against a snapshot after each line that came from a hit of
/// it (`str_mod_check(rs, &rs_snap)` in `rb_str_enumerate_lines`, with
/// ruby/ruby#20626): a block that changed it is `RuntimeError: string
/// modified`. Runs inside the caller's temp scope.
fn yield_lines(
    vm: &mut Executor,
    globals: &mut Globals,
    bh: BlockHandler,
    lines: Vec<Value>,
    sep: Option<LinesSep>,
) -> Result<()> {
    let Some(LinesSep { sep, last_checked }) = sep else {
        return vm.invoke_block_iter1_rooted(globals, bh, lines);
    };
    vm.temp_push(sep);
    let base = vm.temp_len();
    for &line in &lines {
        vm.temp_push(line);
    }
    let snap = take_str_snapshot(vm, sep);
    let data = vm.get_block_data(globals, bh)?;
    let count = lines.len();
    for i in 0..count {
        let line = vm.temp_at(base + i);
        vm.invoke_block(globals, &data, &[line])?;
        if i + 1 < count || last_checked {
            snap.check(sep)?;
        }
    }
    Ok(())
}

/// Default-newline splitter (CRuby treats the unspecified separator as
/// "\n" but also allows the line to end with `\r\n` or a bare `\r`,
/// which matters only for `chomp: true`). Returns byte ranges into `b`.
fn split_with_default_newline_ranges(b: &[u8], chomp: bool) -> Vec<std::ops::Range<usize>> {
    let mut out = Vec::new();
    let mut start = 0usize;
    for piece in b.split_inclusive(|c| *c == b'\n') {
        let mut end = start + piece.len();
        if chomp {
            // `chomp` removes the separator, and the `\r` before it —
            // never a bare `\r` that ends the receiver, which is not a
            // line terminator: `"a\r".lines(chomp: true)` is `["a\r"]`.
            if piece.ends_with(b"\r\n") {
                end -= 2;
            } else if piece.ends_with(b"\n") {
                end -= 1;
            }
        }
        out.push(start..end);
        start += piece.len();
    }
    out
}

/// The explicit-separator line splitter. A hit has to land on a
/// character head, which is what every other search on the same
/// receiver already does ([`char_aligned_search_fwd`]). In Shift_JIS a
/// trail byte can be an ASCII letter, so `"X\x82bY".lines("b")` would
/// otherwise cut `<\x82 b>` in half (#1502).
///
/// This is a **deliberate divergence from CRuby**, which notices the
/// same misalignment and then advances its *line start* past it
/// (`subptr = adjusted` in `rb_str_enumerate_lines`), discarding the
/// text before the hit — `"X\x82bY"` comes back as `["Y"]` there, and
/// the third example in #1502 comes back empty. Losing content is not
/// something to copy, so an unaligned hit is stepped over and the line
/// runs on, which is also what `#split` / `#index` / `#include?` say
/// about the same pair.
///
/// The head cursor is carried across the whole walk rather than
/// restarted per hit, so a long receiver stays linear.
fn split_with_separator_ranges_aligned(
    inner: &RStringInner,
    sep: &RStringInner,
    chomp: bool,
) -> Vec<std::ops::Range<usize>> {
    let b = inner.as_bytes();
    let n = sep.as_bytes();
    let enc = inner.encoding();
    if b.is_empty() {
        return vec![];
    }
    // A separator that is broken in its own encoding matches nothing —
    // the gate `#index` and `#include?` apply, and `#split` and
    // `#scan` raise over — so the receiver is one line. CRuby's
    // `#lines` alone splits on it, cutting characters in half at every
    // hit, which is the same content-losing shape as above (#1502).
    if !needle_can_match(sep) {
        return vec![0..b.len()];
    }
    let walked = crate::value::mbc_walker(enc).is_some();
    let mut out = Vec::new();
    let mut head = 0usize;
    let mut start = 0usize;
    let mut at = 0usize;
    while start < b.len() {
        let hit = loop {
            let Some(h) = byte_search_fwd(b, n, at) else {
                break None;
            };
            let aligned = if walked {
                while head < h {
                    head += crate::value::rvalue::char_width_at(enc, b, head);
                }
                head == h
            } else {
                enc_char_boundary(enc, b, h)
            };
            if aligned {
                break Some(h);
            }
            at = h + 1;
        };
        let end = match hit {
            Some(h) => h + n.len(),
            None => b.len(),
        };
        let keep = if chomp && b[start..end].ends_with(n) {
            end - n.len()
        } else {
            end
        };
        out.push(start..keep);
        start = end;
        at = end;
    }
    out
}

fn split_paragraph_ranges(bytes: &[u8], chomp: bool) -> Vec<std::ops::Range<usize>> {
    // Paragraph mode (empty record separator): split on a run of two or
    // more `\n`. Each paragraph keeps exactly the first two newlines of
    // the run that terminates it (`\n\n`); the remaining newlines in
    // that run are skipped, not emitted. A leading run of `\n` therefore
    // forms its own (empty-content) `"\n\n"` paragraph, and a single
    // leading `\n` stays attached to the following paragraph — matching
    // CRuby (the previous implementation wrongly stripped *all* leading
    // newlines). The final paragraph (ending at end-of-string, never on
    // a 2+ run) is emitted verbatim and is *not* chomped, so a lone
    // trailing `\n` survives even under `chomp: true`.
    //
    // A newline here is a *unit* — `\r\n` or `\n` — as in CRuby, so
    // `"a\r\n\r\n\nb"` terminates after the two `\r\n` and the stray
    // `\n` is skipped with the rest of the run.
    let pend = bytes.len();
    let nl_len = |p: usize| -> Option<usize> {
        if p >= pend {
            None
        } else if bytes[p] == b'\n' {
            Some(1)
        } else if bytes[p] == b'\r' && p + 1 < pend && bytes[p + 1] == b'\n' {
            Some(2)
        } else {
            None
        }
    };
    let mut out = Vec::new();
    let mut i = 0usize;
    while i < pend {
        let para_start = i;
        // Scan forward to the paragraph terminator: the first run of
        // two or more consecutive newline units. A lone one is content.
        let mut p = i;
        let term = loop {
            if p >= pend {
                break None;
            }
            if let Some(len) = nl_len(p) {
                // Walk the whole run, remembering where the second unit
                // ends — that is what the paragraph keeps.
                let mut run_end = p + len;
                let mut second_end = run_end;
                let mut count = 1;
                while let Some(l) = nl_len(run_end) {
                    count += 1;
                    run_end += l;
                    if count == 2 {
                        second_end = run_end;
                    }
                }
                if count >= 2 {
                    break Some((p, second_end, run_end));
                }
                // Single newline: part of the paragraph's content.
                p = run_end;
            } else {
                p += 1;
            }
        };
        match term {
            Some((nl, second_end, run_end)) => {
                // Keep two terminating newlines (none when chomping);
                // skip the rest of the run.
                let end = if chomp { nl } else { second_end };
                out.push(para_start..end);
                i = run_end;
            }
            None => {
                // Final paragraph: up to end-of-string, never chomped.
                out.push(para_start..pend);
                i = pend;
            }
        }
    }
    out
}

///
/// ### String#empty?
///
/// - empty? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/empty=3f.html]
#[monoruby_builtin]
fn empty(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_rstring_inner().is_empty()))
}

///
/// ### String#to_f
///
/// - to_f -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/to_f.html]
#[monoruby_builtin]
fn to_f(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let enc = inner.encoding();
    if !enc.is_ascii_compatible() {
        return Err(MonorubyErr::encoding_compatibility_error_with_store(
            &globals.store,
            format!("ASCII incompatible encoding: {}", enc.name()),
        ));
    }
    // The grammar is pure ASCII and every non-printable byte
    // terminates the number, so parse the ASCII prefix of the raw
    // bytes: a BINARY string holding `"\3771.2"` is 0.0, not an
    // invalid-byte-sequence error.
    let bytes = inner.as_bytes();
    let end = bytes
        .iter()
        .position(|b| !b.is_ascii())
        .unwrap_or(bytes.len());
    // SAFETY: every byte in `bytes[..end]` is ASCII.
    let s = unsafe { std::str::from_utf8_unchecked(&bytes[..end]) };
    let f = parse_f64(s).0;
    Ok(Value::float(f))
}

///
/// ### String#to_c
///
/// - to_c -> Complex
///
/// Returns a complex number parsed from the string.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/to_c.html]
#[monoruby_builtin]
fn to_c(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    // The grammar is pure ASCII and anything else is trailing garbage,
    // so walk the raw bytes rather than demanding valid UTF-8.
    let inner = self_.as_rstring_inner();
    let enc = inner.encoding();
    if !enc.is_ascii_compatible() {
        return Err(MonorubyErr::encoding_compatibility_error_with_store(
            &globals.store,
            format!("ASCII incompatible encoding: {}", enc.name()),
        ));
    }
    let (re, im) = match parse_to_c(inner.as_bytes()) {
        ToCParse::Cartesian(re, im) => (re.to_value(), im.to_value()),
        ToCParse::Polar(m, a) => (Value::float(m * a.cos()), Value::float(m * a.sin())),
        ToCParse::DivideByZero => return Err(MonorubyErr::divide_by_zero()),
    };
    Ok(Value::complex(
        Real::try_from(&globals.store, re)?,
        Real::try_from(&globals.store, im)?,
    ))
}

/// One numeric literal in `String#to_c`'s grammar. A literal with a
/// `/` is always a Rational (CRuby keeps `"4/2"` as `(2/1)`), one with
/// a fraction or exponent is a Float, everything else an Integer.
#[derive(Clone, Debug)]
enum ToCNum {
    Int(BigInt),
    Rat(num::BigRational),
    Float(f64),
}

impl ToCNum {
    fn zero() -> Self {
        ToCNum::Int(BigInt::zero())
    }

    fn unit(negative: bool) -> Self {
        ToCNum::Int(BigInt::from(if negative { -1 } else { 1 }))
    }

    fn to_f64(&self) -> f64 {
        use num::ToPrimitive;
        match self {
            ToCNum::Int(b) => b.to_f64().unwrap_or(f64::NAN),
            ToCNum::Rat(r) => r.to_f64().unwrap_or(f64::NAN),
            ToCNum::Float(f) => *f,
        }
    }

    fn to_value(&self) -> Value {
        use num::ToPrimitive;
        match self {
            ToCNum::Int(b) => match b.to_i64() {
                Some(i) => Value::integer(i),
                None => Value::bigint(b.clone()),
            },
            ToCNum::Rat(r) => Value::rational(r.numer().clone(), r.denom().clone()),
            ToCNum::Float(f) => Value::float(*f),
        }
    }
}

/// What `String#to_c`'s grammar found: either the two cartesian parts
/// or a polar `m@a` pair.
enum ToCParse {
    Cartesian(ToCNum, ToCNum),
    Polar(f64, f64),
    /// `"3/0"` — CRuby raises `ZeroDivisionError` rather than
    /// answering `(0+0i)`.
    DivideByZero,
}

/// A digit run, with `_` allowed strictly *between* two digits (`"7_9"`
/// is 79, `"7__9"` stops after the 7).
fn scan_to_c_digits(b: &[u8], mut i: usize) -> (String, usize) {
    let mut out = String::new();
    while i < b.len() {
        if b[i].is_ascii_digit() {
            out.push(b[i] as char);
            i += 1;
        } else if b[i] == b'_'
            && !out.is_empty()
            && b.get(i + 1).is_some_and(|c| c.is_ascii_digit())
        {
            i += 1;
        } else {
            break;
        }
    }
    (out, i)
}

/// Scan one numeric literal at `i`:
/// `[+-]? digits ('.' digits)? ([eE] [+-]? digits)? ('/' digits)?`.
/// Returns the value and the offset just past it, or `None` when there
/// is no numeric there at all (the sign, if any, is not consumed).
fn scan_to_c_number(b: &[u8], i: usize) -> Option<(ToCNum, usize)> {
    let mut j = i;
    let negative = match b.get(j) {
        Some(b'+') => {
            j += 1;
            false
        }
        Some(b'-') => {
            j += 1;
            true
        }
        _ => false,
    };
    let (int_digits, nj) = scan_to_c_digits(b, j);
    j = nj;
    let mut text = int_digits.clone();
    let mut is_float = false;
    if b.get(j) == Some(&b'.') {
        let (frac, nj) = scan_to_c_digits(b, j + 1);
        if !frac.is_empty() {
            is_float = true;
            // The integer part may be missing entirely (`".5"`).
            if text.is_empty() {
                text.push('0');
            }
            text.push('.');
            text.push_str(&frac);
            j = nj;
        }
    }
    if int_digits.is_empty() && !is_float {
        return None;
    }
    if matches!(b.get(j), Some(b'e') | Some(b'E')) {
        let mut k = j + 1;
        let mut exp = String::new();
        if matches!(b.get(k), Some(b'+') | Some(b'-')) {
            exp.push(b[k] as char);
            k += 1;
        }
        let (digits, nk) = scan_to_c_digits(b, k);
        if !digits.is_empty() {
            is_float = true;
            text.push('e');
            text.push_str(&exp);
            text.push_str(&digits);
            j = nk;
        }
    }
    let mut value = if is_float {
        ToCNum::Float(text.parse::<f64>().unwrap_or(0.0))
    } else {
        ToCNum::Int(text.parse::<BigInt>().unwrap_or_else(|_| BigInt::zero()))
    };
    // A `/` makes it a Rational — but only with an unsigned digit run
    // after it (`"2/-3"` is just 2, `"1/"` just 1).
    if b.get(j) == Some(&b'/') {
        let (den, nj) = scan_to_c_digits(b, j + 1);
        if !den.is_empty() {
            let den = den.parse::<BigInt>().unwrap_or_else(|_| BigInt::zero());
            if den.is_zero() {
                // Signalled to the caller through a NaN sentinel it
                // cannot otherwise produce; `parse_to_c` turns it into
                // the ZeroDivisionError.
                return Some((ToCNum::Float(f64::NAN), usize::MAX));
            }
            let numer = match &value {
                ToCNum::Int(b) => num::BigRational::new(b.clone(), BigInt::from(1)),
                ToCNum::Float(f) => num::BigRational::from_float(*f)
                    .unwrap_or_else(|| num::BigRational::new(BigInt::zero(), BigInt::from(1))),
                ToCNum::Rat(r) => r.clone(),
            };
            value = ToCNum::Rat(numer / num::BigRational::new(den, BigInt::from(1)));
            j = nj;
        }
    }
    if negative {
        value = match value {
            ToCNum::Int(b) => ToCNum::Int(-b),
            ToCNum::Rat(r) => ToCNum::Rat(-r),
            ToCNum::Float(f) => ToCNum::Float(-f),
        };
    }
    Some((value, j))
}

fn is_imaginary_unit(c: Option<&u8>) -> bool {
    matches!(c, Some(b'i') | Some(b'I') | Some(b'j') | Some(b'J'))
}

/// CRuby's `String#to_c` grammar: leading space, then a real, an
/// imaginary, `real [+-] imaginary`, or the polar `real@real`, with
/// everything after the match ignored.
fn parse_to_c(b: &[u8]) -> ToCParse {
    let mut i = 0usize;
    while i < b.len() && (b[i].is_ascii_whitespace() || b[i] == 0x0b) {
        i += 1;
    }
    let (n1, i) = match scan_to_c_number(b, i) {
        Some((_, usize::MAX)) => return ToCParse::DivideByZero,
        Some(v) => v,
        None => {
            // No numeric: a bare imaginary unit is 1i ("Infinity" is
            // `(0+1i)` — the `I` is the unit, the rest is garbage).
            let mut j = i;
            let negative = match b.get(j) {
                Some(b'-') => {
                    j += 1;
                    true
                }
                Some(b'+') => {
                    j += 1;
                    false
                }
                _ => false,
            };
            return if is_imaginary_unit(b.get(j)) {
                ToCParse::Cartesian(ToCNum::zero(), ToCNum::unit(negative))
            } else {
                ToCParse::Cartesian(ToCNum::zero(), ToCNum::zero())
            };
        }
    };
    if is_imaginary_unit(b.get(i)) {
        return ToCParse::Cartesian(ToCNum::zero(), n1);
    }
    if b.get(i) == Some(&b'@') {
        return match scan_to_c_number(b, i + 1) {
            Some((_, usize::MAX)) => ToCParse::DivideByZero,
            Some((n2, _)) => ToCParse::Polar(n1.to_f64(), n2.to_f64()),
            None => ToCParse::Cartesian(n1, ToCNum::zero()),
        };
    }
    if matches!(b.get(i), Some(b'+') | Some(b'-')) {
        match scan_to_c_number(b, i) {
            Some((_, usize::MAX)) => return ToCParse::DivideByZero,
            Some((n2, j)) if is_imaginary_unit(b.get(j)) => {
                return ToCParse::Cartesian(n1, n2);
            }
            None if is_imaginary_unit(b.get(i + 1)) => {
                return ToCParse::Cartesian(n1, ToCNum::unit(b[i] == b'-'));
            }
            _ => {}
        }
    }
    ToCParse::Cartesian(n1, ToCNum::zero())
}

///
/// ### String#to_r
///
/// - to_r -> Rational
///
/// Returns a rational number parsed from the string.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/to_r.html]
#[monoruby_builtin]
fn to_r(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    use num::Zero;
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    must_ascii_compatible(&globals.store, &inner)?;
    // Only the ASCII prefix is read, so a byte that is no character
    // just ends the number (`"12\xFF3".to_r` is 12/1).
    let lossy = String::from_utf8_lossy(inner.as_bytes());
    let s: &str = &lossy;
    // The shared rational-literal parser in permissive mode: the
    // longest valid prefix wins, garbage-only strings yield 0.
    match crate::builtins::kernel::parse_rational_str(s, false) {
        Some((num, den)) => {
            if den.is_zero() {
                return Err(MonorubyErr::divide_by_zero());
            }
            Ok(Value::rational_from_inner(RationalInner::new(num, den)))
        }
        None => Ok(Value::rational_from_inner(RationalInner::new(0, 1))),
    }
}

///
/// ### String#to_i
///
/// - to_i(base = 10) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/to_i.html]
#[monoruby_builtin]
fn to_i(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    must_ascii_compatible(&globals.store, &inner)?;
    // Only the ASCII prefix is read, so a byte that is no character
    // just ends the number (`"12\xFF3".to_i` is 12).
    let lossy = String::from_utf8_lossy(inner.as_bytes());
    let s: &str = &lossy;
    let radix = if let Some(arg0) = lfp.try_arg(0) {
        match arg0.num2long(vm, globals)? {
            0 => 0,
            n if !(2..=36).contains(&n) => {
                return Err(MonorubyErr::argumenterr(format!("invalid radix {n}")));
            }
            n => n as u32,
        }
    } else {
        10
    };
    let (s, sign) = strip_sign(s.trim_start());
    // A leading sign is permitted exactly once and must come before any
    // base prefix. `++2`, `+-2`, `0b-1`, etc. are invalid and CRuby
    // returns 0 for them.
    if matches!(s.chars().next(), Some('+') | Some('-')) {
        return Ok(Value::integer(0));
    }
    let (s, radix) = strip_int_prefix(s, radix);
    if matches!(s.chars().next(), Some('+') | Some('-')) {
        return Ok(Value::integer(0));
    }
    Ok(parse_int_value(s, radix, sign))
}

/// Strip a leading `+` or `-` sign. Returns the remaining string and
/// `true` if it was a `-`.
fn strip_sign(s: &str) -> (&str, bool) {
    if let Some(rest) = s.strip_prefix('-') {
        (rest, true)
    } else if let Some(rest) = s.strip_prefix('+') {
        (rest, false)
    } else {
        (s, false)
    }
}

/// Apply CRuby's prefix-stripping rules used by `String#to_i`:
/// - radix 0 auto-detects via the prefix and falls back to 10.
/// - any other radix only strips a prefix that matches its own base
///   (so `"0xFA".to_i(16)` strips, `"0xFA".to_i(2)` does not).
/// - a bare leading `0` (no recognised prefix letter) with radix 0
///   selects octal (base 8); the `0` itself is left to be parsed.
fn strip_int_prefix(s: &str, radix: u32) -> (&str, u32) {
    let try_strip = |prefix_lo: &str, prefix_up: &str, base: u32| -> Option<&str> {
        if radix == 0 || radix == base {
            s.strip_prefix(prefix_lo)
                .or_else(|| s.strip_prefix(prefix_up))
        } else {
            None
        }
    };
    if let Some(rest) = try_strip("0x", "0X", 16) {
        (rest, 16)
    } else if let Some(rest) = try_strip("0b", "0B", 2) {
        (rest, 2)
    } else if let Some(rest) = try_strip("0d", "0D", 10) {
        (rest, 10)
    } else if let Some(rest) = try_strip("0o", "0O", 8) {
        (rest, 8)
    } else if radix == 0 {
        if s.starts_with('0') && s.as_bytes().get(1).is_some_and(|c| c.is_ascii_digit()) {
            (s, 8)
        } else {
            (s, 10)
        }
    } else {
        (s, radix)
    }
}

///
/// ### String#hex
///
/// - hex -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/hex.html]
#[monoruby_builtin]
fn hex(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    must_ascii_compatible(&globals.store, &self_.as_rstring_inner())?;
    // Only leading ASCII participates; a lossy view keeps non-UTF-8
    // receivers from panicking (the replacement char stops the parse
    // exactly where CRuby's first non-digit byte would).
    let lossy = String::from_utf8_lossy(self_.as_rstring_inner().as_bytes());
    let s = lossy.trim_start();
    // Handle optional sign before 0x/0X prefix
    let (s, negative) = if let Some(rest) = s.strip_prefix('-') {
        (rest, true)
    } else if let Some(rest) = s.strip_prefix('+') {
        (rest, false)
    } else {
        (s, false)
    };
    let s = s
        .strip_prefix("0x")
        .or_else(|| s.strip_prefix("0X"))
        .unwrap_or(s);
    // A (second) sign in the digit portion is invalid: CRuby stops at
    // the first non-digit, so e.g. `"0x-1".hex` and `"+-5".hex` are 0.
    if s.starts_with(['+', '-']) {
        return Ok(Value::integer(0));
    }
    Ok(parse_int_value(s, 16, negative))
}

///
/// ### String#oct
///
/// - oct -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/oct.html]
#[monoruby_builtin]
fn oct(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    must_ascii_compatible(&globals.store, &self_.as_rstring_inner())?;
    // See `hex`: lossy view so non-UTF-8 receivers parse their ASCII
    // prefix instead of panicking.
    let lossy = String::from_utf8_lossy(self_.as_rstring_inner().as_bytes());
    let s = lossy.trim_start();
    // Handle optional sign before prefix
    let (s, negative) = if let Some(rest) = s.strip_prefix('-') {
        (rest, true)
    } else if let Some(rest) = s.strip_prefix('+') {
        (rest, false)
    } else {
        (s, false)
    };
    let (s, radix) = if let Some(rest) = s.strip_prefix("0x").or_else(|| s.strip_prefix("0X")) {
        (rest, 16)
    } else if let Some(rest) = s.strip_prefix("0b").or_else(|| s.strip_prefix("0B")) {
        (rest, 2)
    } else if let Some(rest) = s.strip_prefix("0d").or_else(|| s.strip_prefix("0D")) {
        (rest, 10)
    } else if let Some(rest) = s.strip_prefix("0o").or_else(|| s.strip_prefix("0O")) {
        (rest, 8)
    } else {
        (s, 8)
    };
    // A (second) sign in the digit portion is invalid: CRuby stops at
    // the first non-digit, so e.g. `"+-5".oct` is 0.
    if s.starts_with(['+', '-']) {
        return Ok(Value::integer(0));
    }
    Ok(parse_int_value(s, radix, negative))
}

/// Parse a non-negative integer string with the given radix, then optionally negate.
fn parse_int_value(s: &str, radix: u32, negative: bool) -> Value {
    if let Some((i, _)) = parse_i64(s, radix) {
        if negative {
            if let Some(i) = (i as i64).checked_neg() {
                Value::integer(i)
            } else {
                Value::bigint(-BigInt::from(i))
            }
        } else {
            Value::integer(i)
        }
    } else {
        let v = parse_bigint(s, radix);
        if negative {
            Value::bigint(-v)
        } else {
            Value::bigint(v)
        }
    }
}

fn parse_i64(s: &str, radix: u32) -> Option<(i64, bool)> {
    let mut i = 0i64;
    let mut sign = None;
    let mut allow_underscore = false;
    let iter = s.chars().skip_while(|c| c.is_ascii_whitespace());
    for c in iter {
        if allow_underscore && c == '_' {
            allow_underscore = false;
            continue;
        }

        if sign.is_none() {
            match c {
                '-' => {
                    sign = Some(-1);
                    allow_underscore = false;
                    continue;
                }
                '+' => {
                    sign = Some(1);
                    allow_underscore = false;
                    continue;
                }
                _ => {
                    sign = Some(1);
                }
            };
        }
        allow_underscore = true;
        let d = match c.to_digit(radix) {
            Some(d) => d,
            None => break,
        };
        i = i.checked_mul(radix as i64)?.checked_add(d as i64)?;
    }
    Some((i, sign.unwrap_or(1) == -1))
}

fn parse_bigint(s: &str, radix: u32) -> BigInt {
    let mut i = BigInt::zero();
    let mut sign = None;
    let mut allow_underscore = false;
    let iter = s.chars().skip_while(|c| c.is_ascii_whitespace());
    for c in iter {
        if allow_underscore && c == '_' {
            allow_underscore = false;
            continue;
        }

        if sign.is_none() {
            match c {
                '-' => {
                    sign = Some(-1);
                    allow_underscore = false;
                    continue;
                }
                '+' => {
                    sign = Some(1);
                    allow_underscore = false;
                    continue;
                }
                _ => {
                    sign = Some(1);
                }
            };
        }
        allow_underscore = true;
        let d = match c.to_digit(radix) {
            Some(d) => d,
            None => break,
        };
        i = i * radix + d;
    }

    if sign == Some(-1) { -i } else { i }
}

/// True when this String carries any instance variable — CRuby's
/// `FL_EXIVAR`, which keeps a string out of the frozen-string pool.
/// `ivar_names` on `String` is empty unless some String somewhere was
/// given one, so the common case costs nothing.
fn string_has_ivar(globals: &Globals, v: Value) -> bool {
    let names: Vec<IdentId> = globals.store[STRING_CLASS]
        .ivar_names()
        .map(|(name, _)| *name)
        .collect();
    names
        .into_iter()
        .any(|name| globals.store.get_ivar(v, name).is_some())
}

///
/// ### String#-@
///
/// - -self -> String
///
/// ### String#dedup
///
/// - dedup -> String
///
/// `rb_str_uminus`: the receiver is deduplicated through the
/// frozen-string pool, so two equal Strings answer the *same* frozen
/// object. A frozen receiver that nothing equal precedes becomes the
/// pooled object itself; an unfrozen one is copied into the pool. A
/// subclass instance, or one carrying instance variables, is not poolable
/// (CRuby's `rb_fstring` wants a bare String) and just gets a frozen copy
/// — or itself, when it is frozen already.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=2d=40.html]
#[monoruby_builtin]
fn string_uminus(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if self_.class() != STRING_CLASS || string_has_ivar(globals, self_) {
        if self_.is_frozen() {
            return Ok(self_);
        }
        // A fresh String, not a `dup`: CRuby's `str_new_frozen` carries
        // the bytes and the class over but leaves the instance
        // variables behind.
        let mut copy = Value::string_from_inner(self_.as_rstring_inner().clone());
        if self_.class() != STRING_CLASS {
            copy.change_class_fresh(self_.class());
        }
        copy.set_frozen();
        return Ok(copy);
    }
    let inner = self_.as_rstring_inner();
    let (bytes, enc) = (inner.as_bytes(), inner.encoding());
    if self_.is_frozen() {
        return Ok(globals.store.intern_frozen_string(self_, bytes, enc));
    }
    Ok(globals.store.intern_frozen_str(bytes, enc))
}

///
/// ### String#intern
///
/// - intern -> Symbol
/// - to_sym -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/intern.html]
#[monoruby_builtin]
fn to_sym(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    Ok(Value::symbol(intern_string(
        &globals.store,
        self_val.as_rstring_inner(),
    )?))
}

/// The Symbol a String's content names (CRuby's `rb_str_intern`):
/// `String#to_sym`, and a JSON object key under `symbolize_names:`.
pub(crate) fn intern_string(store: &Store, inner: &RStringInner) -> Result<IdentId> {
    intern_string_as(store, inner, false)
}

/// The Symbol a String given as a *name* stands for (`rb_check_id`,
/// `rb_to_id`: `send`, `instance_variable_get`, `define_method`, …).
/// As [`intern_string`], except that a US-ASCII string with 8-bit bytes
/// is refused here too.
pub(crate) fn intern_name_string(store: &Store, inner: &RStringInner) -> Result<IdentId> {
    intern_string_as(store, inner, true)
}

/// `sym_check_asciionly`'s refusal: bytes that are not valid in their
/// own encoding cannot name a symbol — where CRuby looks, which is only
/// in an ASCII-compatible encoding. `rb_str_intern` (`name == false`)
/// does not look at a string that is already US-ASCII either
/// (`enc != ascii && …`), so `"a\xE9b".force_encoding("US-ASCII").to_sym`
/// is a US-ASCII Symbol of those bytes, as a UTF-16 string of an odd
/// length is a UTF-16 one (#1977); a *name* (`rb_check_id`) is refused.
pub(crate) fn check_symbol_bytes(store: &Store, inner: &RStringInner, name: bool) -> Result<()> {
    let src = inner.encoding();
    if src.is_ascii_compatible()
        && (name || src != crate::value::Encoding::UsAscii)
        && !inner.is_valid_encoding()
    {
        return Err(MonorubyErr::encoding_error_with_store(
            store,
            format!(
                "invalid symbol in encoding {} :\"{}\"",
                src.name(),
                inner.inspect()
            ),
        ));
    }
    Ok(())
}

/// The Symbol [`intern_name_string`] would answer, when it exists
/// already: `rb_check_id`, which makes no Symbol for a name that is
/// about to be refused. The bytes are taken as valid
/// ([`check_symbol_bytes`]).
pub(crate) fn existing_name_id(inner: &RStringInner) -> Option<IdentId> {
    use crate::value::Encoding as E;
    let src = inner.encoding();
    let bytes = inner.as_bytes();
    let ascii = bytes.is_ascii();
    if src == E::UsAscii && !ascii {
        IdentId::try_get_id_from_bytes(bytes, E::UsAscii)
    } else if ascii && src.is_ascii_compatible() {
        // SAFETY: ASCII bytes are valid UTF-8.
        IdentId::try_get_id(unsafe { std::str::from_utf8_unchecked(bytes) })
    } else if src == E::UTF8 {
        match std::str::from_utf8(bytes) {
            Ok(s) => IdentId::try_get_id(s),
            Err(_) => IdentId::try_get_id_from_bytes(bytes, E::Ascii8),
        }
    } else {
        IdentId::try_get_id_from_bytes(bytes, src)
    }
}

fn intern_string_as(store: &Store, inner: &RStringInner, name: bool) -> Result<IdentId> {
    use crate::value::Encoding as E;
    let src = inner.encoding();
    check_symbol_bytes(store, inner, name)?;
    // CRuby symbol-encoding rule: ASCII-only content in an
    // ASCII-compatible encoding collapses to US-ASCII (so e.g.
    // `"a".force_encoding("KOI8-R").to_sym == :a`); otherwise the
    // source encoding is significant and discriminates identity.
    let canon = if inner.as_bytes().is_ascii() && src.is_ascii_compatible() {
        E::UsAscii
    } else {
        src
    };
    // US-ASCII / UTF-8 names dedup by string/bytes and have their
    // encoding re-derived by `Symbol#to_s` (US-ASCII vs UTF-8); other
    // encodings are byte-interned keyed by `(bytes, encoding)` so the
    // symbol carries (and round-trips) its distinct identity.
    // `Encoding::UTF8`, not `Utf8(_)`: a `UTF8-MAC` name is an
    // encoding of its own to CRuby, and interning it as a plain string
    // would hand it back as UTF-8 (#1562).
    let id = if src == E::UsAscii && !inner.as_bytes().is_ascii() {
        // Not a name `get_id` may dedup with the UTF-8 one of the same
        // bytes: `"\xC3\xA9".force_encoding("US-ASCII").to_sym` is not
        // `:é`.
        IdentId::get_id_from_bytes(inner.as_bytes().to_vec(), E::UsAscii)
    } else if matches!(canon, E::UsAscii | E::UTF8) {
        match std::str::from_utf8(inner.as_bytes()) {
            Ok(s) => IdentId::get_id(s),
            Err(_) => IdentId::get_id_from_bytes(inner.as_bytes().to_vec(), E::Ascii8),
        }
    } else {
        IdentId::get_id_from_bytes(inner.as_bytes().to_vec(), canon)
    };
    Ok(id)
}

/// Case mapping of a string that is ASCII only, by any map that leaves
/// ASCII to ASCII (every one but a `:turkic` one).
///
/// `Full` / `Ascii` / `Fold` all collapse to the trivial bitwise
/// `b ^ 0x20` for letters here — `Fold`'s only expansions start from
/// non-ASCII characters. The output is provably ASCII, so the result is
/// tagged `SevenBit` directly via `from_ascii_bytes`, skipping the O(N)
/// classification scan `from_encoding_scanned` would do.
///
/// The transform loop intentionally has no loop-carried `changed`
/// flag — that branchless byte-→byte map is the part the auto-
/// vectoriser can turn into wide SIMD, so the bang variants compute
/// changed-vs-unchanged with a single `memcmp` afterward instead.
fn ascii_only_case(inner: &RStringInner, op: CaseOp) -> RStringInner {
    let bytes = inner.as_bytes();
    let out: SmallVec<[u8; STRING_INLINE_CAP]> = match op {
        CaseOp::Upcase => bytes.iter().map(|b| b.to_ascii_uppercase()).collect(),
        CaseOp::Downcase => bytes.iter().map(|b| b.to_ascii_lowercase()).collect(),
        CaseOp::Swapcase => bytes
            .iter()
            .map(|&b| if b.is_ascii_alphabetic() { b ^ 0x20 } else { b })
            .collect(),
        CaseOp::Capitalize => {
            // Run the downcase vector pass over every byte (so the
            // body of the loop has no branch the auto-vectoriser has
            // to disentangle), then patch the leading byte to its
            // uppercase form. A hand-rolled "first vs rest" loop
            // doesn't vectorise — that path costs ~4× more in this
            // benchmark.
            let mut v: SmallVec<[u8; STRING_INLINE_CAP]> =
                bytes.iter().map(|b| b.to_ascii_lowercase()).collect();
            if let Some(first) = v.first_mut() {
                *first = first.to_ascii_uppercase();
            }
            v
        }
    };
    RStringInner::from_ascii_bytes(out, inner.encoding())
}

/// Case mapping under a non-Unicode encoding: the encoding's own
/// `case_map` in CRuby.
///
/// All of them map the ASCII letters; the ISO-8859 family and its
/// Windows cousins map their own letters too, from the tables in
/// [`byte_case`]; nothing else is touched. A multibyte character is
/// copied as it is — the walk is the encoding's, so a Shift_JIS trail
/// byte in `0x40..=0x7E` is never taken for the ASCII letter it looks
/// like — and so is a byte that spells no character.
///
/// `:turkic` is honoured by the four encodings that have a dotless `ı`
/// and a dotted `İ` (and ignored by the rest: there is nothing to map
/// `I` to); `:ascii` switches the encoding's own letters off.
fn byte_case(inner: &RStringInner, op: CaseOp, mode: CaseMode) -> RStringInner {
    use crate::value::Encoding as E;
    let enc = inner.encoding();
    let map = match enc {
        E::Iso8859(_) | E::NamedByte(_) if mode != CaseMode::Ascii => {
            byte_case::byte_case_map(enc.name())
        }
        _ => None,
    };
    let turkic = match (mode, map) {
        (CaseMode::Turkic, Some(map)) => map.turkic,
        _ => None,
    };
    if turkic.is_none() && inner.is_ascii_only() {
        return ascii_only_case(inner, op);
    }
    let up = |b: u8| -> u8 {
        match (b, map, turkic) {
            (b'i', _, Some((_, dotted))) => dotted,
            (0x80.., Some(map), _) => map.up[(b - 0x80) as usize],
            _ => b.to_ascii_uppercase(),
        }
    };
    let down = |b: u8| -> u8 {
        match (b, map, turkic) {
            (b'I', _, Some((dotless, _))) => dotless,
            (0x80.., Some(map), _) => {
                if mode == CaseMode::Fold
                    && let Some(&(_, folded)) = map.fold.iter().find(|(from, _)| *from == b)
                {
                    return folded;
                }
                map.down[(b - 0x80) as usize]
            }
            _ => b.to_ascii_lowercase(),
        }
    };
    let sharp_s = map.is_some_and(|map| map.sharp_s);
    let mut out: SmallVec<[u8; STRING_INLINE_CAP]> =
        SmallVec::with_capacity(inner.as_bytes().len());
    let mut first = true;
    for ch in inner.iter_char_bytes() {
        let was_first = std::mem::replace(&mut first, false);
        let &[b] = ch else {
            out.extend_from_slice(ch);
            continue;
        };
        // `ß` has no capital of its own: it is spelled out.
        if sharp_s && b == 0xDF {
            let spelled: &[u8] = match op {
                CaseOp::Upcase | CaseOp::Swapcase => b"SS",
                CaseOp::Capitalize if was_first => b"Ss",
                CaseOp::Downcase if mode == CaseMode::Fold => b"ss",
                CaseOp::Downcase | CaseOp::Capitalize => &[b],
            };
            out.extend_from_slice(spelled);
            continue;
        }
        out.push(match op {
            CaseOp::Upcase => up(b),
            CaseOp::Downcase => down(b),
            // A letter with a capital goes up; any other goes down.
            CaseOp::Swapcase => match up(b) {
                u if u != b => u,
                _ => down(b),
            },
            CaseOp::Capitalize if was_first => up(b),
            CaseOp::Capitalize => down(b),
        });
    }
    RStringInner::from_encoding_scanned(&out, enc)
}

///
/// ### String#reverse
///
/// - reverse -> String
///
/// Returns a new string with the codepoints of `self` in reverse order.
/// Preserves the receiver's declared encoding. Broken UTF-8 byte
/// sequences walk one byte at a time (matching CRuby).
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/reverse.html]
#[monoruby_builtin]
fn reverse(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let inner = lfp.self_val().as_rstring_inner().reverse();
    Ok(Value::string_from_inner(inner))
}

///
/// ### String#__escape_html
///
/// - __escape_html -> String
///
/// `CGI.escapeHTML` for an ASCII-compatible encoding: a byte scan that
/// rewrites the five characters `& < > " '` and copies everything else,
/// which is exactly what CRuby's C extension (`optimized_escape_html`)
/// does. The result is a new, unfrozen String in the receiver's encoding
/// even when nothing needed escaping (CRuby returns a copy there too);
/// multibyte and invalid sequences pass through untouched, since in every
/// ASCII-compatible encoding those five bytes never occur inside a
/// multibyte character. Only ASCII is inserted, so the receiver's code
/// range still describes the result. `stdlib/cgi/escape.rb` routes the
/// non-ASCII-compatible encodings (UTF-16/32) elsewhere before calling this.
///
#[monoruby_builtin]
fn escape_html(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    Ok(escape_html_inner(self_val, "__escape_html")?
        .unwrap_or_else(|| Value::string_from_inner(self_val.as_rstring_inner().clone())))
}

///
/// ### String#__erb_escape_html
///
/// - __erb_escape_html -> String
///
/// `ERB::Escape.html_escape` for an ASCII-compatible encoding: the scan of
/// `String#__escape_html`, except that a receiver with nothing to escape
/// is returned itself (frozen or not, subclass or not), as erb's C
/// extension (`erb/escape.so`, `optimized_escape_html`) returns its
/// argument there. An escaped result is a plain String.
///
#[monoruby_builtin]
fn erb_escape_html(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    Ok(escape_html_inner(self_val, "__erb_escape_html")?.unwrap_or(self_val))
}

/// The byte scan shared by `__escape_html` and `__erb_escape_html`:
/// `None` when `self_val` holds none of the five characters.
fn escape_html_inner(self_val: Value, name: &str) -> Result<Option<Value>> {
    let inner = self_val.as_rstring_inner();
    let enc = inner.encoding();
    if !enc.is_ascii_compatible() {
        return Err(MonorubyErr::argumenterr(format!(
            "{name}: encoding must be ASCII-compatible"
        )));
    }
    let bytes = inner.as_bytes();
    let extra: usize = bytes
        .iter()
        .map(|b| match b {
            b'&' | b'\'' => 4,
            b'<' | b'>' => 3,
            b'"' => 5,
            _ => 0,
        })
        .sum();
    if extra == 0 {
        return Ok(None);
    }
    let mut out = Vec::with_capacity(bytes.len() + extra);
    for &b in bytes {
        match b {
            b'&' => out.extend_from_slice(b"&amp;"),
            b'<' => out.extend_from_slice(b"&lt;"),
            b'>' => out.extend_from_slice(b"&gt;"),
            b'"' => out.extend_from_slice(b"&quot;"),
            b'\'' => out.extend_from_slice(b"&#39;"),
            _ => out.push(b),
        }
    }
    Ok(Some(Value::string_from_inner(RStringInner::from_vec_cr(
        out,
        enc,
        inner.code_range(),
    ))))
}

///
/// ### String#reverse!
///
/// - reverse! -> self
///
/// In-place codepoint reversal. Raises FrozenError on a frozen
/// receiver; returns `self` either way (no nil-on-noop semantics —
/// reverse is the same operation regardless of content).
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/reverse=21.html]
#[monoruby_builtin]
fn reverse_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_val = lfp.self_val();
    let reversed = self_val.as_rstring_inner().reverse();
    self_val.replace_with_inner(reversed);
    Ok(self_val)
}

/// The receiver of a case method, mapped: `rb_str_casemap` and the
/// single-byte shortcuts in front of it.
///
/// The map is the encoding's. The Unicode encodings share one
/// ([`apply_case`], on the text — UTF-16 / UTF-32 are decoded for it
/// and encoded back); every other encoding has a byte map
/// ([`byte_case`]).
fn case_map(
    globals: &Globals,
    self_val: Value,
    op: CaseOp,
    mode: CaseMode,
) -> Result<RStringInner> {
    use crate::value::Encoding as E;
    let inner = self_val.as_rstring_inner();
    let enc = inner.encoding();
    Ok(match enc {
        E::Utf8(_) => {
            // `:turkic` is the one map that takes ASCII out of ASCII.
            if mode != CaseMode::Turkic && inner.is_ascii_only() {
                return Ok(ascii_only_case(inner, op));
            }
            let s = self_val.expect_str(globals)?;
            // `apply_case` walks `chars()` and pushes whole scalars, so
            // the output is well-formed UTF-8 by construction; scanning
            // it here lands the code range up front.
            RStringInner::from_encoding_scanned(apply_case(s, op, mode).as_bytes(), enc)
        }
        E::Utf16Le | E::Utf16Be | E::Utf32Le | E::Utf32Be => {
            let (decoded, _) = crate::value::transcode::decode_utf16_32(inner.as_bytes(), enc);
            let mapped = apply_case(&decoded, op, mode);
            let bytes = crate::value::transcode::encode_utf16_32(&mapped, enc);
            RStringInner::from_encoding_scanned(&bytes, enc)
        }
        // CESU-8 is a Unicode encoding (`ONIGENC_FLAG_UNICODE` in CRuby's
        // `enc/cesu_8.c`): the same map over the scalars, a surrogate
        // pair read as the astral scalar it spells and written back as
        // one (#1975). ASCII-only text, and anything that is not
        // well-formed CESU-8, stays on the byte map.
        E::NamedByte(crate::value::CESU_8)
            if mode == CaseMode::Turkic || !inner.is_ascii_only() =>
        {
            match crate::value::cesu8_to_utf8(inner.as_bytes()) {
                Some(text) => {
                    let mapped = apply_case(&text, op, mode);
                    RStringInner::from_encoding_scanned(&crate::value::utf8_to_cesu8(&mapped), enc)
                }
                None => byte_case(inner, op, mode),
            }
        }
        _ => byte_case(inner, op, mode),
    })
}

/// `String#upcase` and its three siblings: a new string.
fn case_method(globals: &Globals, lfp: Lfp, op: CaseOp) -> Result<Value> {
    let mode = parse_case_options(lfp.arg(0).as_array(), op)?;
    let self_val = lfp.self_val();
    casemap_mustnot_broken(&globals.store, self_val.as_rstring_inner())?;
    Ok(Value::string_from_inner(case_map(
        globals, self_val, op, mode,
    )?))
}

/// `String#upcase!` and its three siblings: `self`, or nil when the
/// mapping changed nothing. The checks run in `rb_str_upcase_bang`'s
/// order — the options, then the receiver's frozenness, then its
/// contents.
fn case_method_bang(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    op: CaseOp,
) -> Result<Value> {
    let mode = parse_case_options(lfp.arg(0).as_array(), op)?;
    let mut self_val = lfp.self_val();
    self_val.ensure_string_mutable(vm, globals)?;
    casemap_mustnot_broken(&globals.store, self_val.as_rstring_inner())?;
    let mapped = case_map(globals, self_val, op, mode)?;
    if mapped.as_bytes() == self_val.as_rstring_inner().as_bytes() {
        return Ok(Value::nil());
    }
    self_val.replace_with_inner(mapped);
    Ok(self_val)
}

///
/// ### String#upcase
///
/// - upcase(*options) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/upcase.html]
#[monoruby_builtin]
fn upcase(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    case_method(globals, lfp, CaseOp::Upcase)
}

///
/// ### String#upcase!
///
/// - upcase!(*options) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/upcase=21.html]
#[monoruby_builtin]
fn upcase_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    case_method_bang(vm, globals, lfp, CaseOp::Upcase)
}

///
/// ### String#downcase
///
/// - downcase(*options) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/downcase.html]
#[monoruby_builtin]
fn downcase(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    case_method(globals, lfp, CaseOp::Downcase)
}

///
/// ### String#downcase!
///
/// - downcase!(*options) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/downcase=21.html]
#[monoruby_builtin]
fn downcase_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    case_method_bang(vm, globals, lfp, CaseOp::Downcase)
}

///
/// ### String#capitalize
///
/// - capitalize(*options) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/capitalize.html]
#[monoruby_builtin]
fn capitalize(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    case_method(globals, lfp, CaseOp::Capitalize)
}

///
/// ### String#capitalize!
///
/// - capitalize!(*options) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/capitalize=21.html]
#[monoruby_builtin]
fn capitalize_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    case_method_bang(vm, globals, lfp, CaseOp::Capitalize)
}

///
/// ### String#swapcase
///
/// - swapcase(*options) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/swapcase.html]
#[monoruby_builtin]
fn swapcase(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    case_method(globals, lfp, CaseOp::Swapcase)
}

///
/// ### String#swapcase!
///
/// - swapcase!(*options) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/swapcase=21.html]
#[monoruby_builtin]
fn swapcase_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    case_method_bang(vm, globals, lfp, CaseOp::Swapcase)
}

/// Operation type for the `apply_case` helper.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CaseOp {
    Upcase,
    Downcase,
    Capitalize,
    Swapcase,
}

/// Case-mapping mode parsed from the `*options` rest-args of
/// `String#upcase`/`#downcase`/`#capitalize`/`#swapcase`.
///
/// `:lithuanian` has no variant: CRuby records the flag and no case map
/// reads it ("currently works the same as full Unicode case mapping"),
/// so it is `Full`, and with `:turkic` next to it, `Turkic`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CaseMode {
    Full,
    Ascii,
    Turkic,
    /// Downcase only — Unicode case folding (e.g. `ß` → `ss`).
    Fold,
}

/// `check_case_options`, with its three messages and its order.
///
/// The options are compared as the Symbols they must be, so anything
/// else is as `invalid` as an unknown name. Two options are a pair only
/// as `:turkic` and `:lithuanian`, in either order; `:ascii` and `:fold`
/// stand alone, and three are too many whatever they are.
fn parse_case_options(args: Array, op: CaseOp) -> Result<CaseMode> {
    let is = |v: Value, name: &str| v.try_symbol() == Some(IdentId::get_id(name));
    let second = |locale: &str, mode: CaseMode| match args.get(1) {
        None => Ok(mode),
        Some(v) if is(*v, locale) => Ok(CaseMode::Turkic),
        Some(_) => Err(MonorubyErr::argumenterr("invalid second option")),
    };
    let Some(&first) = args.first() else {
        return Ok(CaseMode::Full);
    };
    if args.len() > 2 {
        return Err(MonorubyErr::argumenterr("too many options"));
    }
    if is(first, "turkic") {
        second("lithuanian", CaseMode::Turkic)
    } else if is(first, "lithuanian") {
        second("turkic", CaseMode::Full)
    } else if args.len() > 1 {
        Err(MonorubyErr::argumenterr("too many options"))
    } else if is(first, "ascii") {
        Ok(CaseMode::Ascii)
    } else if is(first, "fold") {
        if op == CaseOp::Downcase {
            Ok(CaseMode::Fold)
        } else {
            Err(MonorubyErr::argumenterr(
                "option :fold only allowed for downcasing",
            ))
        }
    } else {
        Err(MonorubyErr::argumenterr("invalid option"))
    }
}

/// The codepoints that have a case mapping in the Unicode data of the
/// Rust toolchain (`char::to_uppercase` / `to_lowercase`) and none in
/// that of the CRuby monoruby conforms to (4.0.9: Unicode 17.0.0,
/// `Encoding::UNICODE_VERSION`). They map to themselves here, as they
/// do there — `"\u{277}".upcase` is not U+A7DD (#1979).
///
/// The list moves with the toolchain and with the pin: the test
/// `case_mapping::unicode_case_pairs_match` compares a checksum over
/// every codepoint's mappings with CRuby, and says how to find the
/// codepoints to put here when it fails.
#[rustfmt::skip]
const NEWER_CASE_PAIRS: &[char] = &[
    '\u{277}', '\u{27C}', '\u{A7DD}', '\u{A7E2}', '\u{AB4B}', '\u{AB4C}', '\u{AB6C}', '\u{AB6D}',
    '\u{1DF40}', '\u{1DF41}', '\u{1DF48}', '\u{1DF49}', '\u{1DF4A}', '\u{1DF4B}', '\u{1DF4D}', '\u{1DF4E}',
    '\u{1DF51}', '\u{1DF52}', '\u{1DF68}', '\u{1DF69}', '\u{1DF6A}', '\u{1DF6B}', '\u{1DF6C}', '\u{1DF6D}',
    '\u{1DF6E}', '\u{1DF6F}', '\u{1DF72}', '\u{1DF73}', '\u{1DF74}', '\u{1DF75}', '\u{1DF76}', '\u{1DF77}',
    '\u{1DF78}', '\u{1DF79}', '\u{1DF7A}', '\u{1DF7B}', '\u{1DF7C}', '\u{1DF7D}', '\u{1DF7E}', '\u{1DF7F}',
    '\u{1DF95}',
];

/// Whether `c` has the case mappings Rust's tables give it.
#[inline]
fn has_case_pair(c: char) -> bool {
    // The first two entries sit alone in the IPA block, far below the
    // rest: everything under them and everything between them and the
    // third (Greek, Cyrillic, CJK ...) is decided by two compares.
    const P: &[char] = NEWER_CASE_PAIRS;
    c < P[0] || (c > P[1] && c < P[2]) || P.binary_search(&c).is_err()
}

fn unicode_upper(c: char) -> SmallCaseBuf {
    if has_case_pair(c) {
        SmallCaseBuf::from_iter(c.to_uppercase())
    } else {
        SmallCaseBuf::one(c)
    }
}

fn unicode_lower(c: char) -> SmallCaseBuf {
    if has_case_pair(c) {
        SmallCaseBuf::from_iter(c.to_lowercase())
    } else {
        SmallCaseBuf::one(c)
    }
}

/// Per-character upcase under the requested `mode`. Returns an empty
/// iterator-equivalent (the input char unchanged) for Ascii mode on
/// non-ASCII bytes.
fn upcase_char(c: char, mode: CaseMode) -> SmallCaseBuf {
    match mode {
        CaseMode::Ascii => {
            if c.is_ascii() {
                SmallCaseBuf::one(c.to_ascii_uppercase())
            } else {
                SmallCaseBuf::one(c)
            }
        }
        CaseMode::Turkic => match c {
            // Turkish uses dotless ı / dotted İ. Upcase of `i` is
            // dotted `İ`; `ı` upcases to `I` (the regular ASCII
            // uppercase), which already happens by default.
            'i' => SmallCaseBuf::one('\u{0130}'),
            _ => unicode_upper(c),
        },
        CaseMode::Full | CaseMode::Fold => unicode_upper(c),
    }
}

fn downcase_char(c: char, mode: CaseMode) -> SmallCaseBuf {
    match mode {
        CaseMode::Ascii => {
            if c.is_ascii() {
                SmallCaseBuf::one(c.to_ascii_lowercase())
            } else {
                SmallCaseBuf::one(c)
            }
        }
        CaseMode::Turkic => match c {
            // Turkish: `I` (no dot) downcases to dotless `ı`; `İ`
            // downcases to plain `i`.
            'I' => SmallCaseBuf::one('\u{0131}'),
            '\u{0130}' => SmallCaseBuf::one('i'),
            _ => unicode_lower(c),
        },
        CaseMode::Fold => match FULL_FOLD.binary_search_by_key(&c, |(from, _)| *from) {
            Ok(i) => SmallCaseBuf::from_iter(FULL_FOLD[i].1.iter().copied()),
            Err(_) => unicode_lower(c),
        },
        CaseMode::Full => unicode_lower(c),
    }
}

fn apply_case(s: &str, op: CaseOp, mode: CaseMode) -> String {
    let mut result = String::with_capacity(s.len());
    match op {
        CaseOp::Upcase => {
            for c in s.chars() {
                for nc in upcase_char(c, mode).iter() {
                    result.push(nc);
                }
            }
        }
        CaseOp::Downcase => {
            for c in s.chars() {
                for nc in downcase_char(c, mode).iter() {
                    result.push(nc);
                }
            }
        }
        CaseOp::Capitalize => {
            let mut chars = s.chars();
            if let Some(first) = chars.next() {
                // The leading character takes its *titlecase* mapping
                // (`ǆ` → `ǅ`, `ß` → `Ss`), which is its uppercase one
                // for all but the characters of `TITLECASE`.
                match titlecase_special(first, mode) {
                    Some(title) => result.extend(title),
                    None => result.extend(upcase_char(first, mode).iter()),
                }
                for c in chars {
                    for nc in downcase_char(c, mode).iter() {
                        result.push(nc);
                    }
                }
            }
        }
        CaseOp::Swapcase => {
            for c in s.chars() {
                // A titlecase letter swaps to its halves' swapped cases
                // (`ǅ` → `dŽ`); a character with an uppercase goes up;
                // any other goes down.
                if mode != CaseMode::Ascii
                    && c >= '\u{01C5}'
                    && let Ok(i) = SWAPCASE.binary_search_by_key(&c, |(from, _)| *from)
                {
                    result.extend(SWAPCASE[i].1);
                    continue;
                }
                let up = upcase_char(c, mode);
                if up.iter().ne(std::iter::once(c)) {
                    result.extend(up.iter());
                } else {
                    result.extend(downcase_char(c, mode).iter());
                }
            }
        }
    }
    result
}

/// The titlecase mapping of `c`, where it is not its uppercase one.
fn titlecase_special(c: char, mode: CaseMode) -> Option<&'static [char]> {
    if mode == CaseMode::Ascii || c < '\u{00DF}' {
        return None;
    }
    let i = TITLECASE.binary_search_by_key(&c, |(from, _)| *from).ok()?;
    Some(TITLECASE[i].1)
}

/// The characters whose *titlecase* mapping is not their uppercase one
/// — what `String#capitalize` gives its first character.
///
/// Four kinds: the digraphs with a titlecase form of their own (`ǆ` →
/// `ǅ`); the characters whose uppercase is spelled out, which are
/// titlecased as a capital and small letters (`ß` → `Ss`, `ﬁ` → `Fi`);
/// the Greek letters with an iota subscript (`ᾀ` → `ᾈ`); and Georgian,
/// where Mkhedruli is its own titlecase and Mtavruli titlecases back to
/// it. A character that already is titlecase (`ǅ`) is listed as itself.
///
/// Read off the pinned CRuby over the whole codepoint space; sorted by
/// codepoint, for the binary search above. `titlecase_tables_match`
/// runs every entry against the oracle.
#[rustfmt::skip]
const TITLECASE: &[(char, &[char])] = &[
    ('\u{00DF}', &['\u{0053}', '\u{0073}']),
    ('\u{01C4}', &['\u{01C5}']),
    ('\u{01C5}', &['\u{01C5}']),
    ('\u{01C6}', &['\u{01C5}']),
    ('\u{01C7}', &['\u{01C8}']),
    ('\u{01C8}', &['\u{01C8}']),
    ('\u{01C9}', &['\u{01C8}']),
    ('\u{01CA}', &['\u{01CB}']),
    ('\u{01CB}', &['\u{01CB}']),
    ('\u{01CC}', &['\u{01CB}']),
    ('\u{01F1}', &['\u{01F2}']),
    ('\u{01F2}', &['\u{01F2}']),
    ('\u{01F3}', &['\u{01F2}']),
    ('\u{0587}', &['\u{0535}', '\u{0582}']),
    ('\u{10D0}', &['\u{10D0}']),
    ('\u{10D1}', &['\u{10D1}']),
    ('\u{10D2}', &['\u{10D2}']),
    ('\u{10D3}', &['\u{10D3}']),
    ('\u{10D4}', &['\u{10D4}']),
    ('\u{10D5}', &['\u{10D5}']),
    ('\u{10D6}', &['\u{10D6}']),
    ('\u{10D7}', &['\u{10D7}']),
    ('\u{10D8}', &['\u{10D8}']),
    ('\u{10D9}', &['\u{10D9}']),
    ('\u{10DA}', &['\u{10DA}']),
    ('\u{10DB}', &['\u{10DB}']),
    ('\u{10DC}', &['\u{10DC}']),
    ('\u{10DD}', &['\u{10DD}']),
    ('\u{10DE}', &['\u{10DE}']),
    ('\u{10DF}', &['\u{10DF}']),
    ('\u{10E0}', &['\u{10E0}']),
    ('\u{10E1}', &['\u{10E1}']),
    ('\u{10E2}', &['\u{10E2}']),
    ('\u{10E3}', &['\u{10E3}']),
    ('\u{10E4}', &['\u{10E4}']),
    ('\u{10E5}', &['\u{10E5}']),
    ('\u{10E6}', &['\u{10E6}']),
    ('\u{10E7}', &['\u{10E7}']),
    ('\u{10E8}', &['\u{10E8}']),
    ('\u{10E9}', &['\u{10E9}']),
    ('\u{10EA}', &['\u{10EA}']),
    ('\u{10EB}', &['\u{10EB}']),
    ('\u{10EC}', &['\u{10EC}']),
    ('\u{10ED}', &['\u{10ED}']),
    ('\u{10EE}', &['\u{10EE}']),
    ('\u{10EF}', &['\u{10EF}']),
    ('\u{10F0}', &['\u{10F0}']),
    ('\u{10F1}', &['\u{10F1}']),
    ('\u{10F2}', &['\u{10F2}']),
    ('\u{10F3}', &['\u{10F3}']),
    ('\u{10F4}', &['\u{10F4}']),
    ('\u{10F5}', &['\u{10F5}']),
    ('\u{10F6}', &['\u{10F6}']),
    ('\u{10F7}', &['\u{10F7}']),
    ('\u{10F8}', &['\u{10F8}']),
    ('\u{10F9}', &['\u{10F9}']),
    ('\u{10FA}', &['\u{10FA}']),
    ('\u{10FD}', &['\u{10FD}']),
    ('\u{10FE}', &['\u{10FE}']),
    ('\u{10FF}', &['\u{10FF}']),
    ('\u{1C90}', &['\u{10D0}']),
    ('\u{1C91}', &['\u{10D1}']),
    ('\u{1C92}', &['\u{10D2}']),
    ('\u{1C93}', &['\u{10D3}']),
    ('\u{1C94}', &['\u{10D4}']),
    ('\u{1C95}', &['\u{10D5}']),
    ('\u{1C96}', &['\u{10D6}']),
    ('\u{1C97}', &['\u{10D7}']),
    ('\u{1C98}', &['\u{10D8}']),
    ('\u{1C99}', &['\u{10D9}']),
    ('\u{1C9A}', &['\u{10DA}']),
    ('\u{1C9B}', &['\u{10DB}']),
    ('\u{1C9C}', &['\u{10DC}']),
    ('\u{1C9D}', &['\u{10DD}']),
    ('\u{1C9E}', &['\u{10DE}']),
    ('\u{1C9F}', &['\u{10DF}']),
    ('\u{1CA0}', &['\u{10E0}']),
    ('\u{1CA1}', &['\u{10E1}']),
    ('\u{1CA2}', &['\u{10E2}']),
    ('\u{1CA3}', &['\u{10E3}']),
    ('\u{1CA4}', &['\u{10E4}']),
    ('\u{1CA5}', &['\u{10E5}']),
    ('\u{1CA6}', &['\u{10E6}']),
    ('\u{1CA7}', &['\u{10E7}']),
    ('\u{1CA8}', &['\u{10E8}']),
    ('\u{1CA9}', &['\u{10E9}']),
    ('\u{1CAA}', &['\u{10EA}']),
    ('\u{1CAB}', &['\u{10EB}']),
    ('\u{1CAC}', &['\u{10EC}']),
    ('\u{1CAD}', &['\u{10ED}']),
    ('\u{1CAE}', &['\u{10EE}']),
    ('\u{1CAF}', &['\u{10EF}']),
    ('\u{1CB0}', &['\u{10F0}']),
    ('\u{1CB1}', &['\u{10F1}']),
    ('\u{1CB2}', &['\u{10F2}']),
    ('\u{1CB3}', &['\u{10F3}']),
    ('\u{1CB4}', &['\u{10F4}']),
    ('\u{1CB5}', &['\u{10F5}']),
    ('\u{1CB6}', &['\u{10F6}']),
    ('\u{1CB7}', &['\u{10F7}']),
    ('\u{1CB8}', &['\u{10F8}']),
    ('\u{1CB9}', &['\u{10F9}']),
    ('\u{1CBA}', &['\u{10FA}']),
    ('\u{1CBD}', &['\u{10FD}']),
    ('\u{1CBE}', &['\u{10FE}']),
    ('\u{1CBF}', &['\u{10FF}']),
    ('\u{1F80}', &['\u{1F88}']),
    ('\u{1F81}', &['\u{1F89}']),
    ('\u{1F82}', &['\u{1F8A}']),
    ('\u{1F83}', &['\u{1F8B}']),
    ('\u{1F84}', &['\u{1F8C}']),
    ('\u{1F85}', &['\u{1F8D}']),
    ('\u{1F86}', &['\u{1F8E}']),
    ('\u{1F87}', &['\u{1F8F}']),
    ('\u{1F88}', &['\u{1F88}']),
    ('\u{1F89}', &['\u{1F89}']),
    ('\u{1F8A}', &['\u{1F8A}']),
    ('\u{1F8B}', &['\u{1F8B}']),
    ('\u{1F8C}', &['\u{1F8C}']),
    ('\u{1F8D}', &['\u{1F8D}']),
    ('\u{1F8E}', &['\u{1F8E}']),
    ('\u{1F8F}', &['\u{1F8F}']),
    ('\u{1F90}', &['\u{1F98}']),
    ('\u{1F91}', &['\u{1F99}']),
    ('\u{1F92}', &['\u{1F9A}']),
    ('\u{1F93}', &['\u{1F9B}']),
    ('\u{1F94}', &['\u{1F9C}']),
    ('\u{1F95}', &['\u{1F9D}']),
    ('\u{1F96}', &['\u{1F9E}']),
    ('\u{1F97}', &['\u{1F9F}']),
    ('\u{1F98}', &['\u{1F98}']),
    ('\u{1F99}', &['\u{1F99}']),
    ('\u{1F9A}', &['\u{1F9A}']),
    ('\u{1F9B}', &['\u{1F9B}']),
    ('\u{1F9C}', &['\u{1F9C}']),
    ('\u{1F9D}', &['\u{1F9D}']),
    ('\u{1F9E}', &['\u{1F9E}']),
    ('\u{1F9F}', &['\u{1F9F}']),
    ('\u{1FA0}', &['\u{1FA8}']),
    ('\u{1FA1}', &['\u{1FA9}']),
    ('\u{1FA2}', &['\u{1FAA}']),
    ('\u{1FA3}', &['\u{1FAB}']),
    ('\u{1FA4}', &['\u{1FAC}']),
    ('\u{1FA5}', &['\u{1FAD}']),
    ('\u{1FA6}', &['\u{1FAE}']),
    ('\u{1FA7}', &['\u{1FAF}']),
    ('\u{1FA8}', &['\u{1FA8}']),
    ('\u{1FA9}', &['\u{1FA9}']),
    ('\u{1FAA}', &['\u{1FAA}']),
    ('\u{1FAB}', &['\u{1FAB}']),
    ('\u{1FAC}', &['\u{1FAC}']),
    ('\u{1FAD}', &['\u{1FAD}']),
    ('\u{1FAE}', &['\u{1FAE}']),
    ('\u{1FAF}', &['\u{1FAF}']),
    ('\u{1FB2}', &['\u{1FBA}', '\u{0345}']),
    ('\u{1FB3}', &['\u{1FBC}']),
    ('\u{1FB4}', &['\u{0386}', '\u{0345}']),
    ('\u{1FB7}', &['\u{0391}', '\u{0342}', '\u{0345}']),
    ('\u{1FBC}', &['\u{1FBC}']),
    ('\u{1FC2}', &['\u{1FCA}', '\u{0345}']),
    ('\u{1FC3}', &['\u{1FCC}']),
    ('\u{1FC4}', &['\u{0389}', '\u{0345}']),
    ('\u{1FC7}', &['\u{0397}', '\u{0342}', '\u{0345}']),
    ('\u{1FCC}', &['\u{1FCC}']),
    ('\u{1FF2}', &['\u{1FFA}', '\u{0345}']),
    ('\u{1FF3}', &['\u{1FFC}']),
    ('\u{1FF4}', &['\u{038F}', '\u{0345}']),
    ('\u{1FF7}', &['\u{03A9}', '\u{0342}', '\u{0345}']),
    ('\u{1FFC}', &['\u{1FFC}']),
    ('\u{FB00}', &['\u{0046}', '\u{0066}']),
    ('\u{FB01}', &['\u{0046}', '\u{0069}']),
    ('\u{FB02}', &['\u{0046}', '\u{006C}']),
    ('\u{FB03}', &['\u{0046}', '\u{0066}', '\u{0069}']),
    ('\u{FB04}', &['\u{0046}', '\u{0066}', '\u{006C}']),
    ('\u{FB05}', &['\u{0053}', '\u{0074}']),
    ('\u{FB06}', &['\u{0053}', '\u{0074}']),
    ('\u{FB13}', &['\u{0544}', '\u{0576}']),
    ('\u{FB14}', &['\u{0544}', '\u{0565}']),
    ('\u{FB15}', &['\u{0544}', '\u{056B}']),
    ('\u{FB16}', &['\u{054E}', '\u{0576}']),
    ('\u{FB17}', &['\u{0544}', '\u{056D}']),
];

/// What `String#swapcase` makes of the titlecase letters: the lowercase
/// of the first half and the uppercase of the second. Everything else
/// swaps to its uppercase if it has one and to its lowercase if not.
#[rustfmt::skip]
const SWAPCASE: &[(char, &[char])] = &[
    ('\u{01C5}', &['\u{0064}', '\u{017D}']),
    ('\u{01C8}', &['\u{006C}', '\u{004A}']),
    ('\u{01CB}', &['\u{006E}', '\u{004A}']),
    ('\u{01F2}', &['\u{0064}', '\u{005A}']),
    ('\u{1F88}', &['\u{1F00}', '\u{0399}']),
    ('\u{1F89}', &['\u{1F01}', '\u{0399}']),
    ('\u{1F8A}', &['\u{1F02}', '\u{0399}']),
    ('\u{1F8B}', &['\u{1F03}', '\u{0399}']),
    ('\u{1F8C}', &['\u{1F04}', '\u{0399}']),
    ('\u{1F8D}', &['\u{1F05}', '\u{0399}']),
    ('\u{1F8E}', &['\u{1F06}', '\u{0399}']),
    ('\u{1F8F}', &['\u{1F07}', '\u{0399}']),
    ('\u{1F98}', &['\u{1F20}', '\u{0399}']),
    ('\u{1F99}', &['\u{1F21}', '\u{0399}']),
    ('\u{1F9A}', &['\u{1F22}', '\u{0399}']),
    ('\u{1F9B}', &['\u{1F23}', '\u{0399}']),
    ('\u{1F9C}', &['\u{1F24}', '\u{0399}']),
    ('\u{1F9D}', &['\u{1F25}', '\u{0399}']),
    ('\u{1F9E}', &['\u{1F26}', '\u{0399}']),
    ('\u{1F9F}', &['\u{1F27}', '\u{0399}']),
    ('\u{1FA8}', &['\u{1F60}', '\u{0399}']),
    ('\u{1FA9}', &['\u{1F61}', '\u{0399}']),
    ('\u{1FAA}', &['\u{1F62}', '\u{0399}']),
    ('\u{1FAB}', &['\u{1F63}', '\u{0399}']),
    ('\u{1FAC}', &['\u{1F64}', '\u{0399}']),
    ('\u{1FAD}', &['\u{1F65}', '\u{0399}']),
    ('\u{1FAE}', &['\u{1F66}', '\u{0399}']),
    ('\u{1FAF}', &['\u{1F67}', '\u{0399}']),
    ('\u{1FBC}', &['\u{03B1}', '\u{0399}']),
    ('\u{1FCC}', &['\u{03B7}', '\u{0399}']),
    ('\u{1FFC}', &['\u{03C9}', '\u{0399}']),
];

/// Tiny inline buffer for a per-character case mapping. Most
/// transforms produce 1 char, a few (`ß` → `ss`, German full upcase
/// of certain ligatures) produce 2 or 3. Avoids heap allocation in
/// the hot loop.
/// The characters whose Unicode *full case folding* is not their
/// simple lowercase — the only place `String#downcase(:fold)` and
/// `String#casecmp?` need more than `char::to_lowercase`.
///
/// Folding is a comparison key, not a rendering: it maps `ß` and `ﬅ` to
/// the letters they stand for, both sigmas to the same one, and the
/// precomposed Greek accents to their decompositions, so that two
/// strings that differ only in case fold to the same text. These 297
/// entries are every codepoint where that differs from lowercasing;
/// everything else folds by lowercasing, and `full_fold_is_complete`
/// pins the pair against CRuby over the whole codepoint space.
///
/// Sorted by codepoint, for the binary search above.
#[rustfmt::skip]
const FULL_FOLD: &[(char, &[char])] = &[
    ('\u{00B5}', &['\u{03BC}']),
    ('\u{00DF}', &['\u{0073}', '\u{0073}']),
    ('\u{0149}', &['\u{02BC}', '\u{006E}']),
    ('\u{017F}', &['\u{0073}']),
    ('\u{01F0}', &['\u{006A}', '\u{030C}']),
    ('\u{0345}', &['\u{03B9}']),
    ('\u{0390}', &['\u{03B9}', '\u{0308}', '\u{0301}']),
    ('\u{03B0}', &['\u{03C5}', '\u{0308}', '\u{0301}']),
    ('\u{03C2}', &['\u{03C3}']),
    ('\u{03D0}', &['\u{03B2}']),
    ('\u{03D1}', &['\u{03B8}']),
    ('\u{03D5}', &['\u{03C6}']),
    ('\u{03D6}', &['\u{03C0}']),
    ('\u{03F0}', &['\u{03BA}']),
    ('\u{03F1}', &['\u{03C1}']),
    ('\u{03F5}', &['\u{03B5}']),
    ('\u{0587}', &['\u{0565}', '\u{0582}']),
    ('\u{13A0}', &['\u{13A0}']),
    ('\u{13A1}', &['\u{13A1}']),
    ('\u{13A2}', &['\u{13A2}']),
    ('\u{13A3}', &['\u{13A3}']),
    ('\u{13A4}', &['\u{13A4}']),
    ('\u{13A5}', &['\u{13A5}']),
    ('\u{13A6}', &['\u{13A6}']),
    ('\u{13A7}', &['\u{13A7}']),
    ('\u{13A8}', &['\u{13A8}']),
    ('\u{13A9}', &['\u{13A9}']),
    ('\u{13AA}', &['\u{13AA}']),
    ('\u{13AB}', &['\u{13AB}']),
    ('\u{13AC}', &['\u{13AC}']),
    ('\u{13AD}', &['\u{13AD}']),
    ('\u{13AE}', &['\u{13AE}']),
    ('\u{13AF}', &['\u{13AF}']),
    ('\u{13B0}', &['\u{13B0}']),
    ('\u{13B1}', &['\u{13B1}']),
    ('\u{13B2}', &['\u{13B2}']),
    ('\u{13B3}', &['\u{13B3}']),
    ('\u{13B4}', &['\u{13B4}']),
    ('\u{13B5}', &['\u{13B5}']),
    ('\u{13B6}', &['\u{13B6}']),
    ('\u{13B7}', &['\u{13B7}']),
    ('\u{13B8}', &['\u{13B8}']),
    ('\u{13B9}', &['\u{13B9}']),
    ('\u{13BA}', &['\u{13BA}']),
    ('\u{13BB}', &['\u{13BB}']),
    ('\u{13BC}', &['\u{13BC}']),
    ('\u{13BD}', &['\u{13BD}']),
    ('\u{13BE}', &['\u{13BE}']),
    ('\u{13BF}', &['\u{13BF}']),
    ('\u{13C0}', &['\u{13C0}']),
    ('\u{13C1}', &['\u{13C1}']),
    ('\u{13C2}', &['\u{13C2}']),
    ('\u{13C3}', &['\u{13C3}']),
    ('\u{13C4}', &['\u{13C4}']),
    ('\u{13C5}', &['\u{13C5}']),
    ('\u{13C6}', &['\u{13C6}']),
    ('\u{13C7}', &['\u{13C7}']),
    ('\u{13C8}', &['\u{13C8}']),
    ('\u{13C9}', &['\u{13C9}']),
    ('\u{13CA}', &['\u{13CA}']),
    ('\u{13CB}', &['\u{13CB}']),
    ('\u{13CC}', &['\u{13CC}']),
    ('\u{13CD}', &['\u{13CD}']),
    ('\u{13CE}', &['\u{13CE}']),
    ('\u{13CF}', &['\u{13CF}']),
    ('\u{13D0}', &['\u{13D0}']),
    ('\u{13D1}', &['\u{13D1}']),
    ('\u{13D2}', &['\u{13D2}']),
    ('\u{13D3}', &['\u{13D3}']),
    ('\u{13D4}', &['\u{13D4}']),
    ('\u{13D5}', &['\u{13D5}']),
    ('\u{13D6}', &['\u{13D6}']),
    ('\u{13D7}', &['\u{13D7}']),
    ('\u{13D8}', &['\u{13D8}']),
    ('\u{13D9}', &['\u{13D9}']),
    ('\u{13DA}', &['\u{13DA}']),
    ('\u{13DB}', &['\u{13DB}']),
    ('\u{13DC}', &['\u{13DC}']),
    ('\u{13DD}', &['\u{13DD}']),
    ('\u{13DE}', &['\u{13DE}']),
    ('\u{13DF}', &['\u{13DF}']),
    ('\u{13E0}', &['\u{13E0}']),
    ('\u{13E1}', &['\u{13E1}']),
    ('\u{13E2}', &['\u{13E2}']),
    ('\u{13E3}', &['\u{13E3}']),
    ('\u{13E4}', &['\u{13E4}']),
    ('\u{13E5}', &['\u{13E5}']),
    ('\u{13E6}', &['\u{13E6}']),
    ('\u{13E7}', &['\u{13E7}']),
    ('\u{13E8}', &['\u{13E8}']),
    ('\u{13E9}', &['\u{13E9}']),
    ('\u{13EA}', &['\u{13EA}']),
    ('\u{13EB}', &['\u{13EB}']),
    ('\u{13EC}', &['\u{13EC}']),
    ('\u{13ED}', &['\u{13ED}']),
    ('\u{13EE}', &['\u{13EE}']),
    ('\u{13EF}', &['\u{13EF}']),
    ('\u{13F0}', &['\u{13F0}']),
    ('\u{13F1}', &['\u{13F1}']),
    ('\u{13F2}', &['\u{13F2}']),
    ('\u{13F3}', &['\u{13F3}']),
    ('\u{13F4}', &['\u{13F4}']),
    ('\u{13F5}', &['\u{13F5}']),
    ('\u{13F8}', &['\u{13F0}']),
    ('\u{13F9}', &['\u{13F1}']),
    ('\u{13FA}', &['\u{13F2}']),
    ('\u{13FB}', &['\u{13F3}']),
    ('\u{13FC}', &['\u{13F4}']),
    ('\u{13FD}', &['\u{13F5}']),
    ('\u{1C80}', &['\u{0432}']),
    ('\u{1C81}', &['\u{0434}']),
    ('\u{1C82}', &['\u{043E}']),
    ('\u{1C83}', &['\u{0441}']),
    ('\u{1C84}', &['\u{0442}']),
    ('\u{1C85}', &['\u{0442}']),
    ('\u{1C86}', &['\u{044A}']),
    ('\u{1C87}', &['\u{0463}']),
    ('\u{1C88}', &['\u{A64B}']),
    ('\u{1E96}', &['\u{0068}', '\u{0331}']),
    ('\u{1E97}', &['\u{0074}', '\u{0308}']),
    ('\u{1E98}', &['\u{0077}', '\u{030A}']),
    ('\u{1E99}', &['\u{0079}', '\u{030A}']),
    ('\u{1E9A}', &['\u{0061}', '\u{02BE}']),
    ('\u{1E9B}', &['\u{1E61}']),
    ('\u{1E9E}', &['\u{0073}', '\u{0073}']),
    ('\u{1F50}', &['\u{03C5}', '\u{0313}']),
    ('\u{1F52}', &['\u{03C5}', '\u{0313}', '\u{0300}']),
    ('\u{1F54}', &['\u{03C5}', '\u{0313}', '\u{0301}']),
    ('\u{1F56}', &['\u{03C5}', '\u{0313}', '\u{0342}']),
    ('\u{1F80}', &['\u{1F00}', '\u{03B9}']),
    ('\u{1F81}', &['\u{1F01}', '\u{03B9}']),
    ('\u{1F82}', &['\u{1F02}', '\u{03B9}']),
    ('\u{1F83}', &['\u{1F03}', '\u{03B9}']),
    ('\u{1F84}', &['\u{1F04}', '\u{03B9}']),
    ('\u{1F85}', &['\u{1F05}', '\u{03B9}']),
    ('\u{1F86}', &['\u{1F06}', '\u{03B9}']),
    ('\u{1F87}', &['\u{1F07}', '\u{03B9}']),
    ('\u{1F88}', &['\u{1F00}', '\u{03B9}']),
    ('\u{1F89}', &['\u{1F01}', '\u{03B9}']),
    ('\u{1F8A}', &['\u{1F02}', '\u{03B9}']),
    ('\u{1F8B}', &['\u{1F03}', '\u{03B9}']),
    ('\u{1F8C}', &['\u{1F04}', '\u{03B9}']),
    ('\u{1F8D}', &['\u{1F05}', '\u{03B9}']),
    ('\u{1F8E}', &['\u{1F06}', '\u{03B9}']),
    ('\u{1F8F}', &['\u{1F07}', '\u{03B9}']),
    ('\u{1F90}', &['\u{1F20}', '\u{03B9}']),
    ('\u{1F91}', &['\u{1F21}', '\u{03B9}']),
    ('\u{1F92}', &['\u{1F22}', '\u{03B9}']),
    ('\u{1F93}', &['\u{1F23}', '\u{03B9}']),
    ('\u{1F94}', &['\u{1F24}', '\u{03B9}']),
    ('\u{1F95}', &['\u{1F25}', '\u{03B9}']),
    ('\u{1F96}', &['\u{1F26}', '\u{03B9}']),
    ('\u{1F97}', &['\u{1F27}', '\u{03B9}']),
    ('\u{1F98}', &['\u{1F20}', '\u{03B9}']),
    ('\u{1F99}', &['\u{1F21}', '\u{03B9}']),
    ('\u{1F9A}', &['\u{1F22}', '\u{03B9}']),
    ('\u{1F9B}', &['\u{1F23}', '\u{03B9}']),
    ('\u{1F9C}', &['\u{1F24}', '\u{03B9}']),
    ('\u{1F9D}', &['\u{1F25}', '\u{03B9}']),
    ('\u{1F9E}', &['\u{1F26}', '\u{03B9}']),
    ('\u{1F9F}', &['\u{1F27}', '\u{03B9}']),
    ('\u{1FA0}', &['\u{1F60}', '\u{03B9}']),
    ('\u{1FA1}', &['\u{1F61}', '\u{03B9}']),
    ('\u{1FA2}', &['\u{1F62}', '\u{03B9}']),
    ('\u{1FA3}', &['\u{1F63}', '\u{03B9}']),
    ('\u{1FA4}', &['\u{1F64}', '\u{03B9}']),
    ('\u{1FA5}', &['\u{1F65}', '\u{03B9}']),
    ('\u{1FA6}', &['\u{1F66}', '\u{03B9}']),
    ('\u{1FA7}', &['\u{1F67}', '\u{03B9}']),
    ('\u{1FA8}', &['\u{1F60}', '\u{03B9}']),
    ('\u{1FA9}', &['\u{1F61}', '\u{03B9}']),
    ('\u{1FAA}', &['\u{1F62}', '\u{03B9}']),
    ('\u{1FAB}', &['\u{1F63}', '\u{03B9}']),
    ('\u{1FAC}', &['\u{1F64}', '\u{03B9}']),
    ('\u{1FAD}', &['\u{1F65}', '\u{03B9}']),
    ('\u{1FAE}', &['\u{1F66}', '\u{03B9}']),
    ('\u{1FAF}', &['\u{1F67}', '\u{03B9}']),
    ('\u{1FB2}', &['\u{1F70}', '\u{03B9}']),
    ('\u{1FB3}', &['\u{03B1}', '\u{03B9}']),
    ('\u{1FB4}', &['\u{03AC}', '\u{03B9}']),
    ('\u{1FB6}', &['\u{03B1}', '\u{0342}']),
    ('\u{1FB7}', &['\u{03B1}', '\u{0342}', '\u{03B9}']),
    ('\u{1FBC}', &['\u{03B1}', '\u{03B9}']),
    ('\u{1FBE}', &['\u{03B9}']),
    ('\u{1FC2}', &['\u{1F74}', '\u{03B9}']),
    ('\u{1FC3}', &['\u{03B7}', '\u{03B9}']),
    ('\u{1FC4}', &['\u{03AE}', '\u{03B9}']),
    ('\u{1FC6}', &['\u{03B7}', '\u{0342}']),
    ('\u{1FC7}', &['\u{03B7}', '\u{0342}', '\u{03B9}']),
    ('\u{1FCC}', &['\u{03B7}', '\u{03B9}']),
    ('\u{1FD2}', &['\u{03B9}', '\u{0308}', '\u{0300}']),
    ('\u{1FD3}', &['\u{03B9}', '\u{0308}', '\u{0301}']),
    ('\u{1FD6}', &['\u{03B9}', '\u{0342}']),
    ('\u{1FD7}', &['\u{03B9}', '\u{0308}', '\u{0342}']),
    ('\u{1FE2}', &['\u{03C5}', '\u{0308}', '\u{0300}']),
    ('\u{1FE3}', &['\u{03C5}', '\u{0308}', '\u{0301}']),
    ('\u{1FE4}', &['\u{03C1}', '\u{0313}']),
    ('\u{1FE6}', &['\u{03C5}', '\u{0342}']),
    ('\u{1FE7}', &['\u{03C5}', '\u{0308}', '\u{0342}']),
    ('\u{1FF2}', &['\u{1F7C}', '\u{03B9}']),
    ('\u{1FF3}', &['\u{03C9}', '\u{03B9}']),
    ('\u{1FF4}', &['\u{03CE}', '\u{03B9}']),
    ('\u{1FF6}', &['\u{03C9}', '\u{0342}']),
    ('\u{1FF7}', &['\u{03C9}', '\u{0342}', '\u{03B9}']),
    ('\u{1FFC}', &['\u{03C9}', '\u{03B9}']),
    ('\u{AB70}', &['\u{13A0}']),
    ('\u{AB71}', &['\u{13A1}']),
    ('\u{AB72}', &['\u{13A2}']),
    ('\u{AB73}', &['\u{13A3}']),
    ('\u{AB74}', &['\u{13A4}']),
    ('\u{AB75}', &['\u{13A5}']),
    ('\u{AB76}', &['\u{13A6}']),
    ('\u{AB77}', &['\u{13A7}']),
    ('\u{AB78}', &['\u{13A8}']),
    ('\u{AB79}', &['\u{13A9}']),
    ('\u{AB7A}', &['\u{13AA}']),
    ('\u{AB7B}', &['\u{13AB}']),
    ('\u{AB7C}', &['\u{13AC}']),
    ('\u{AB7D}', &['\u{13AD}']),
    ('\u{AB7E}', &['\u{13AE}']),
    ('\u{AB7F}', &['\u{13AF}']),
    ('\u{AB80}', &['\u{13B0}']),
    ('\u{AB81}', &['\u{13B1}']),
    ('\u{AB82}', &['\u{13B2}']),
    ('\u{AB83}', &['\u{13B3}']),
    ('\u{AB84}', &['\u{13B4}']),
    ('\u{AB85}', &['\u{13B5}']),
    ('\u{AB86}', &['\u{13B6}']),
    ('\u{AB87}', &['\u{13B7}']),
    ('\u{AB88}', &['\u{13B8}']),
    ('\u{AB89}', &['\u{13B9}']),
    ('\u{AB8A}', &['\u{13BA}']),
    ('\u{AB8B}', &['\u{13BB}']),
    ('\u{AB8C}', &['\u{13BC}']),
    ('\u{AB8D}', &['\u{13BD}']),
    ('\u{AB8E}', &['\u{13BE}']),
    ('\u{AB8F}', &['\u{13BF}']),
    ('\u{AB90}', &['\u{13C0}']),
    ('\u{AB91}', &['\u{13C1}']),
    ('\u{AB92}', &['\u{13C2}']),
    ('\u{AB93}', &['\u{13C3}']),
    ('\u{AB94}', &['\u{13C4}']),
    ('\u{AB95}', &['\u{13C5}']),
    ('\u{AB96}', &['\u{13C6}']),
    ('\u{AB97}', &['\u{13C7}']),
    ('\u{AB98}', &['\u{13C8}']),
    ('\u{AB99}', &['\u{13C9}']),
    ('\u{AB9A}', &['\u{13CA}']),
    ('\u{AB9B}', &['\u{13CB}']),
    ('\u{AB9C}', &['\u{13CC}']),
    ('\u{AB9D}', &['\u{13CD}']),
    ('\u{AB9E}', &['\u{13CE}']),
    ('\u{AB9F}', &['\u{13CF}']),
    ('\u{ABA0}', &['\u{13D0}']),
    ('\u{ABA1}', &['\u{13D1}']),
    ('\u{ABA2}', &['\u{13D2}']),
    ('\u{ABA3}', &['\u{13D3}']),
    ('\u{ABA4}', &['\u{13D4}']),
    ('\u{ABA5}', &['\u{13D5}']),
    ('\u{ABA6}', &['\u{13D6}']),
    ('\u{ABA7}', &['\u{13D7}']),
    ('\u{ABA8}', &['\u{13D8}']),
    ('\u{ABA9}', &['\u{13D9}']),
    ('\u{ABAA}', &['\u{13DA}']),
    ('\u{ABAB}', &['\u{13DB}']),
    ('\u{ABAC}', &['\u{13DC}']),
    ('\u{ABAD}', &['\u{13DD}']),
    ('\u{ABAE}', &['\u{13DE}']),
    ('\u{ABAF}', &['\u{13DF}']),
    ('\u{ABB0}', &['\u{13E0}']),
    ('\u{ABB1}', &['\u{13E1}']),
    ('\u{ABB2}', &['\u{13E2}']),
    ('\u{ABB3}', &['\u{13E3}']),
    ('\u{ABB4}', &['\u{13E4}']),
    ('\u{ABB5}', &['\u{13E5}']),
    ('\u{ABB6}', &['\u{13E6}']),
    ('\u{ABB7}', &['\u{13E7}']),
    ('\u{ABB8}', &['\u{13E8}']),
    ('\u{ABB9}', &['\u{13E9}']),
    ('\u{ABBA}', &['\u{13EA}']),
    ('\u{ABBB}', &['\u{13EB}']),
    ('\u{ABBC}', &['\u{13EC}']),
    ('\u{ABBD}', &['\u{13ED}']),
    ('\u{ABBE}', &['\u{13EE}']),
    ('\u{ABBF}', &['\u{13EF}']),
    ('\u{FB00}', &['\u{0066}', '\u{0066}']),
    ('\u{FB01}', &['\u{0066}', '\u{0069}']),
    ('\u{FB02}', &['\u{0066}', '\u{006C}']),
    ('\u{FB03}', &['\u{0066}', '\u{0066}', '\u{0069}']),
    ('\u{FB04}', &['\u{0066}', '\u{0066}', '\u{006C}']),
    ('\u{FB05}', &['\u{0073}', '\u{0074}']),
    ('\u{FB06}', &['\u{0073}', '\u{0074}']),
    ('\u{FB13}', &['\u{0574}', '\u{0576}']),
    ('\u{FB14}', &['\u{0574}', '\u{0565}']),
    ('\u{FB15}', &['\u{0574}', '\u{056B}']),
    ('\u{FB16}', &['\u{057E}', '\u{0576}']),
    ('\u{FB17}', &['\u{0574}', '\u{056D}']),
];

#[derive(Debug, Clone, Copy)]
struct SmallCaseBuf {
    chars: [char; 3],
    len: u8,
}

impl SmallCaseBuf {
    fn one(c: char) -> Self {
        Self {
            chars: [c, '\0', '\0'],
            len: 1,
        }
    }

    fn from_iter<I: Iterator<Item = char>>(mut it: I) -> Self {
        let mut chars = ['\0'; 3];
        let mut len = 0u8;
        for slot in chars.iter_mut() {
            match it.next() {
                Some(c) => {
                    *slot = c;
                    len += 1;
                }
                None => break,
            }
        }
        Self { chars, len }
    }
    fn iter(&self) -> impl Iterator<Item = char> + '_ {
        self.chars[..self.len as usize].iter().copied()
    }
}

///
/// Whether every argument of a non-bang `tr` / `tr_s` / `delete` /
/// `squeeze` / `lines` is a String already. When one is not, CRuby
/// copies the receiver before it converts the arguments (`str_duplicate`,
/// `rb_str_new_frozen`), so a `to_str` that changes the receiver does not
/// change the answer (#2442): see [`receiver_copy`].
///
#[inline(always)]
fn all_strings(args: impl IntoIterator<Item = Value>) -> bool {
    args.into_iter().all(|arg| arg.is_rstring().is_some())
}

///
/// A copy of the receiver for a walk whose arguments still convert,
/// rooted on the temp stack: call it inside [`Executor::with_temp_scope`].
///
fn receiver_copy(vm: &mut Executor, self_: Value) -> Value {
    let copy = Value::string_from_inner(self_.as_rstring_inner().clone());
    vm.temp_push(copy);
    copy
}

///
/// Run `f` over a rooted copy of the receiver ([`receiver_copy`]): the
/// out-of-line path of a method one of whose arguments converts.
///
#[cold]
#[inline(never)]
fn converting_on_a_copy(
    vm: &mut Executor,
    lfp: Lfp,
    f: impl FnOnce(&mut Executor, Value) -> Result<Value>,
) -> Result<Value> {
    vm.with_temp_scope(|vm| {
        let self_ = receiver_copy(vm, lfp.self_val());
        f(vm, self_)
    })
}

///
/// ### String#delete
///
/// - delete(*strs) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/delete.html]
#[monoruby_builtin]
fn delete(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let args = lfp.arg(0).as_array();
    if !all_strings(args.iter().copied()) {
        return converting_on_a_copy(vm, lfp, |vm, self_| {
            let result = delete_compute(vm, globals, self_, args)?;
            Ok(Value::string_from_inner(result))
        });
    }
    let result = delete_compute(vm, globals, lfp.self_val(), args)?;
    Ok(Value::string_from_inner(result))
}

///
/// ### String#delete!
///
/// - delete!(*strs) -> self | nil
///
/// In-place form of `delete`. Returns `nil` when no characters were
/// removed (matching CRuby), otherwise the receiver.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/delete=21.html]
#[monoruby_builtin]
fn delete_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let result = delete_compute(vm, globals, lfp.self_val(), lfp.arg(0).as_array())?;
    let mut self_ = lfp.self_val();
    if result.as_bytes().len() == self_.as_rstring_inner().as_bytes().len() {
        return Ok(Value::nil());
    }
    self_.replace_with_inner(result);
    Ok(self_)
}

/// Shared body of `String#delete` / `String#delete!`. Has a byte-level
/// fast path for ASCII receivers and falls back to `chars()` for
/// multibyte content.
fn delete_compute(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    args: Array,
) -> Result<RStringInner> {
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 0, expected 1+)",
        ));
    }
    let inner = self_val.as_rstring_inner();
    check_selector_encodings(globals, &inner, args)?;
    mustnot_broken(&inner)?;
    if let Some(b) = single_ascii_byte_set(args, &inner) {
        let bytes = inner.as_bytes();
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(bytes.len());
        let mut last = 0;
        for p in memchr::memchr_iter(b, bytes) {
            out.extend_from_slice(&bytes[last..p]);
            last = p + 1;
        }
        out.extend_from_slice(&bytes[last..]);
        return Ok(RStringInner::from_encoding_scanned(&out, inner.encoding()));
    }
    // Non-UTF-8 receiver: delete by character via the encoding-aware
    // iterator.
    if let Some(sets2) = nonutf8_charsets(globals, &inner, args)? {
        let enc = inner.encoding();
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> =
            SmallVec::with_capacity(inner.as_bytes().len());
        for ch in inner.iter_char_bytes() {
            if !cp_sets_contain(&sets2, enc, ch) {
                out.extend_from_slice(ch);
            }
        }
        return Ok(RStringInner::from_encoding_scanned(&out, inner.encoding()));
    }

    // The `char`-space sets are parsed only once the character walk
    // below has declined this receiver: parsing them means reading the
    // sets through the surrogate view, where a Shift_JIS `"ぁ-ん"` is a
    // descending byte range and raises.
    let strs: Vec<String> = args
        .iter()
        .map(|arg| tr_set_view(vm, globals, *arg))
        .collect::<Result<Vec<_>>>()?;
    let sets: Vec<Charset> = strs
        .iter()
        .map(|s| Charset::parse(s))
        .collect::<Result<_>>()?;

    if inner.is_ascii_only() {
        let bytes = inner.as_bytes();
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(bytes.len());
        for &b in bytes {
            if !sets.iter().all(|s| s.contains_ascii_byte(b)) {
                out.push(b);
            }
        }
        return Ok(RStringInner::from_ascii_bytes(out, inner.encoding()));
    }

    let mapped = inner.needs_byte_mapping();
    let s = inner.regex_view()?;
    let mut out = String::with_capacity(s.len());
    for ch in s.chars() {
        if !sets.iter().all(|set| set.contains_char(ch)) {
            out.push(ch);
        }
    }
    if mapped {
        return Ok(RStringInner::from_mapped_utf8(&out, inner.encoding()));
    }
    Ok(RStringInner::from_encoding_scanned(
        out.as_bytes(),
        inner.encoding(),
    ))
}

/// Coerce a `tr`/`tr_s`/`delete`/`squeeze`/`count` set argument to
/// the `&str` form the char-walking machinery consumes: a
/// byte-oriented 8-bit String maps through the same byte↔U+00XX
/// surrogate space as the receiver's `regex_view`, everything else
/// through `to_str` + UTF-8 validation as before.
fn tr_set_view(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<String> {
    if let Some(inner) = arg.is_rstring_inner() {
        if inner.needs_byte_mapping() {
            return Ok(crate::value::rvalue::map_bytes_to_utf8(inner.as_bytes()));
        }
        // CRuby's `tr_trans` walks the set with the encoding's own
        // decoder and reports a broken set as an ArgumentError, not the
        // generic "invalid byte sequence: ..." a `to_str` would give.
        if !inner.is_valid_encoding() {
            return Err(MonorubyErr::argumenterr(format!(
                "invalid byte sequence in {}",
                inner.encoding().name()
            )));
        }
    }
    arg.coerce_to_string(vm, globals)
}

/// Decode a transform result built in surrogate space back into the
/// receiver's bytes/encoding, or keep the direct-path tagging.
fn transform_result(res: &str, self_val: Value, mapped: bool) -> Value {
    if mapped {
        let enc = self_val.as_rstring_inner().encoding();
        Value::string_from_inner(RStringInner::from_mapped_utf8(res, enc))
    } else {
        Value::string_from_str_with_encoding_of(res, self_val)
    }
}

///
/// ### String#tr
///
/// - tr(pattern, replace) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/tr.html]
#[monoruby_builtin]
fn tr(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    if all_strings([lfp.arg(0), lfp.arg(1)]) {
        return tr_body(vm, globals, lfp, lfp.self_val());
    }
    converting_on_a_copy(vm, lfp, |vm, self_| tr_body(vm, globals, lfp, self_))
}

#[inline]
fn tr_body(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, self_: Value) -> Result<Value> {
    let inner = self_.as_rstring_inner();
    check_tr_arg_encodings(globals, &inner, lfp.arg(0), lfp.arg(1))?;
    // `#tr` walks characters only where the encoding has them.
    mustnot_broken_multibyte(inner)?;
    // The character walk goes first: the paths below read the sets
    // through the surrogate view, where a Shift_JIS `"ひ-ん"` is a
    // descending byte range and raises before anything has matched.
    if let Some((enc, f, t)) = tr_sets_cp(globals, &inner, lfp.arg(0), lfp.arg(1))? {
        let (b, _) = tr_translate_cp(&inner, enc, &f, &t, false)?;
        return Ok(Value::string_from_inner(
            RStringInner::from_encoding_scanned(&b, enc),
        ));
    }
    let from = tr_set_view(vm, globals, lfp.arg(0))?;
    let to = tr_set_view(vm, globals, lfp.arg(1))?;
    if let Some((bytes, _)) = ascii_tr_translate(inner, &from, &to, false)? {
        return Ok(Value::string_from_inner(RStringInner::from_ascii_bytes(
            bytes,
            inner.encoding(),
        )));
    }
    let mapped = inner.needs_byte_mapping();
    let rec = inner.regex_view()?;
    let (res, _) = tr_translate(&rec, &from, &to, false)?;
    Ok(transform_result(&res, self_, mapped))
}

///
/// ### String#tr!
///
/// - tr!(pattern, replace) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/tr=21.html]
#[monoruby_builtin]
fn tr_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    check_tr_arg_encodings(
        globals,
        &lfp.self_val().as_rstring_inner(),
        lfp.arg(0),
        lfp.arg(1),
    )?;
    mustnot_broken_multibyte(&lfp.self_val().as_rstring_inner())?;
    let mut self_ = lfp.self_val();
    // The character walk goes first: the paths below read the sets
    // through the surrogate view, where a Shift_JIS `"ひ-ん"` is a
    // descending byte range and raises before anything has matched.
    if let Some((enc, f, t)) =
        tr_sets_cp(globals, &self_.as_rstring_inner(), lfp.arg(0), lfp.arg(1))?
    {
        let (b, changed) = tr_translate_cp(&self_.as_rstring_inner(), enc, &f, &t, false)?;
        if !changed {
            return Ok(Value::nil());
        }
        self_.replace_with_inner(RStringInner::from_encoding_scanned(&b, enc));
        return Ok(self_);
    }
    let from = tr_set_view(vm, globals, lfp.arg(0))?;
    let to = tr_set_view(vm, globals, lfp.arg(1))?;
    let fast = ascii_tr_translate(self_.as_rstring_inner(), &from, &to, false)?;
    if let Some((bytes, changed)) = fast {
        if !changed {
            return Ok(Value::nil());
        }
        let enc = self_.as_rstring_inner().encoding();
        self_.replace_with_inner(RStringInner::from_ascii_bytes(bytes, enc));
        return Ok(self_);
    }
    let inner = self_.as_rstring_inner();
    let mapped = inner.needs_byte_mapping();
    let enc = inner.encoding();
    let rec = inner.regex_view()?.into_owned();
    let (res, changed) = tr_translate(&rec, &from, &to, false)?;
    if !changed {
        return Ok(Value::nil());
    }
    if mapped {
        self_.replace_with_inner(RStringInner::from_mapped_utf8(&res, enc));
    } else {
        self_.replace_str(&res);
    }
    Ok(self_)
}

///
/// ### String#tr_s
///
/// - tr_s(pattern, replace) -> String
///
/// Like `tr`, but additionally squeezes runs of identical characters
/// in the *replacement region* down to one. Characters not touched by
/// the translation are kept verbatim.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/tr_s.html]
#[monoruby_builtin]
fn tr_s(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    if all_strings([lfp.arg(0), lfp.arg(1)]) {
        return tr_s_body(vm, globals, lfp, lfp.self_val());
    }
    converting_on_a_copy(vm, lfp, |vm, self_| tr_s_body(vm, globals, lfp, self_))
}

#[inline]
fn tr_s_body(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, self_: Value) -> Result<Value> {
    let inner = self_.as_rstring_inner();
    check_tr_arg_encodings(globals, &inner, lfp.arg(0), lfp.arg(1))?;
    // `#tr_s` squeezes, which CRuby refuses on any broken receiver.
    mustnot_broken(inner)?;
    // The character walk goes first: the paths below read the sets
    // through the surrogate view, where a Shift_JIS `"ひ-ん"` is a
    // descending byte range and raises before anything has matched.
    if let Some((enc, f, t)) = tr_sets_cp(globals, &inner, lfp.arg(0), lfp.arg(1))? {
        let (b, _) = tr_translate_cp(&inner, enc, &f, &t, true)?;
        return Ok(Value::string_from_inner(
            RStringInner::from_encoding_scanned(&b, enc),
        ));
    }
    let from = tr_set_view(vm, globals, lfp.arg(0))?;
    let to = tr_set_view(vm, globals, lfp.arg(1))?;
    if let Some((bytes, _)) = ascii_tr_translate(inner, &from, &to, true)? {
        return Ok(Value::string_from_inner(RStringInner::from_ascii_bytes(
            bytes,
            inner.encoding(),
        )));
    }
    let mapped = inner.needs_byte_mapping();
    let rec = inner.regex_view()?;
    let (res, _) = tr_translate(&rec, &from, &to, true)?;
    Ok(transform_result(&res, self_, mapped))
}

///
/// ### String#tr_s!
///
/// - tr_s!(pattern, replace) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/tr_s=21.html]
#[monoruby_builtin]
fn tr_s_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    check_tr_arg_encodings(
        globals,
        &lfp.self_val().as_rstring_inner(),
        lfp.arg(0),
        lfp.arg(1),
    )?;
    mustnot_broken(&lfp.self_val().as_rstring_inner())?;
    let mut self_ = lfp.self_val();
    // The character walk goes first: the paths below read the sets
    // through the surrogate view, where a Shift_JIS `"ひ-ん"` is a
    // descending byte range and raises before anything has matched.
    if let Some((enc, f, t)) =
        tr_sets_cp(globals, &self_.as_rstring_inner(), lfp.arg(0), lfp.arg(1))?
    {
        let (b, changed) = tr_translate_cp(&self_.as_rstring_inner(), enc, &f, &t, true)?;
        if !changed {
            return Ok(Value::nil());
        }
        self_.replace_with_inner(RStringInner::from_encoding_scanned(&b, enc));
        return Ok(self_);
    }
    let from = tr_set_view(vm, globals, lfp.arg(0))?;
    let to = tr_set_view(vm, globals, lfp.arg(1))?;
    let fast = ascii_tr_translate(self_.as_rstring_inner(), &from, &to, true)?;
    if let Some((bytes, changed)) = fast {
        if !changed {
            return Ok(Value::nil());
        }
        let enc = self_.as_rstring_inner().encoding();
        self_.replace_with_inner(RStringInner::from_ascii_bytes(bytes, enc));
        return Ok(self_);
    }
    let inner = self_.as_rstring_inner();
    let mapped = inner.needs_byte_mapping();
    let enc = inner.encoding();
    let rec = inner.regex_view()?.into_owned();
    let (res, changed) = tr_translate(&rec, &from, &to, true)?;
    if !changed {
        return Ok(Value::nil());
    }
    if mapped {
        self_.replace_with_inner(RStringInner::from_mapped_utf8(&res, enc));
    } else {
        self_.replace_str(&res);
    }
    Ok(self_)
}

/// Byte-level `tr` / `tr_s` for ASCII receivers. Returns
/// `Some((output_bytes, changed))` when the fast path applies (self
/// is ASCII-only AND both `from` / `to` parse to ASCII-only char
/// lists), or `None` to fall back to the existing `chars()` walk.
///
/// The Rust `to_chars`-then-table construction keeps CRuby's
/// "later-`from`-duplicate wins" semantics (`"aa".tr("aa","AB") → "BB"`)
/// because each write to `table[b]` overwrites the previous.
///
/// `changed` is set both when a byte's translated value differs from
/// itself AND when `tr_s`-mode squeeze drops a byte. CRuby's
/// `tr_s!("a","a")` returns self for `"aabb"` even though no byte
/// was *replaced*, only squeezed — covered by the second source of
/// changed.
fn ascii_tr_translate(
    self_inner: &RStringInner,
    from: &str,
    to: &str,
    squeeze: bool,
) -> Result<Option<(SmallVec<[u8; STRING_INLINE_CAP]>, bool)>> {
    if !self_inner.is_ascii_only() {
        return Ok(None);
    }
    let (from_chars, from_negated) = expand_tr_spec(from)?;
    if !from_chars.iter().all(|c| c.is_ascii()) {
        return Ok(None);
    }
    let self_bytes = self_inner.as_bytes();

    // Empty `to` ⇒ pure deletion (negation flips which bytes drop).
    if to.is_empty() {
        let mut bitmap = [0u64; 2];
        for c in &from_chars {
            let b = *c as u8;
            bitmap[(b >> 6) as usize] |= 1u64 << (b & 63);
        }
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(self_bytes.len());
        let mut changed = false;
        for &b in self_bytes {
            let in_set = bitmap[(b >> 6) as usize] & (1u64 << (b & 63)) != 0;
            let drop = in_set ^ from_negated;
            if drop {
                changed = true;
            } else {
                out.push(b);
            }
        }
        return Ok(Some((out, changed)));
    }

    let to_chars = expand_tr_repl(to)?;
    if !to_chars.iter().all(|c| c.is_ascii()) {
        return Ok(None);
    }
    // `to_chars` is non-empty: `to` is non-empty and `expand_tr_spec`
    // emits at least one char for any non-empty input.
    let last_to = *to_chars.last().unwrap() as u8;

    if from_negated {
        let mut from_bitmap = [0u64; 2];
        for c in &from_chars {
            let b = *c as u8;
            from_bitmap[(b >> 6) as usize] |= 1u64 << (b & 63);
        }
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(self_bytes.len());
        let mut changed = false;
        let mut last_out: Option<u8> = None;
        for &b in self_bytes {
            let in_from = from_bitmap[(b >> 6) as usize] & (1u64 << (b & 63)) != 0;
            if !in_from {
                // Translated: byte b is *not* in `from`, replace with
                // `last_to`. `changed` is set on every match, matching
                // CRuby's "matched the negated set = modified" rule
                // (`"a-b".tr!("^a-z", "-") → self`).
                changed = true;
                let r = last_to;
                if squeeze && Some(r) == last_out {
                    // squeeze drops this byte; still translated above.
                } else {
                    out.push(r);
                }
                last_out = Some(r);
            } else {
                out.push(b);
                last_out = None;
            }
        }
        return Ok(Some((out, changed)));
    }

    let mut table = [0u8; 128];
    let mut in_from = [false; 128];
    for (i, c) in from_chars.iter().enumerate() {
        let b = *c as u8;
        let r = to_chars.get(i).copied().unwrap_or(last_to as char) as u8;
        table[b as usize] = r;
        in_from[b as usize] = true;
    }

    let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(self_bytes.len());
    let mut changed = false;
    let mut last_out: Option<u8> = None;
    for &b in self_bytes {
        if in_from[b as usize] {
            // `changed` is set on every matched byte, even when the
            // mapping is a no-op (`tr!("a","a")`) — CRuby's tr! flags
            // the receiver as modified on any from-match.
            changed = true;
            let r = table[b as usize];
            if squeeze && Some(r) == last_out {
                // squeeze drops this byte.
            } else {
                out.push(r);
            }
            last_out = Some(r);
        } else {
            out.push(b);
            last_out = None;
        }
    }
    Ok(Some((out, changed)))
}

/// Expand a `tr`-style spec into a flat sequence of characters.
/// Handles `a-z` ranges and a leading `^` for negation. The leading
/// `^` is *not* part of the returned chars; instead `negated` is set.
/// `\\` escapes the next char (so `\-` is a literal `-`).
fn expand_tr_spec(spec: &str) -> Result<(Vec<char>, bool)> {
    expand_tr_spec_with(spec, true)
}

/// [`expand_tr_spec`] for a replacement set, where a leading `^` is a
/// character rather than a negation — only a *source* set negates.
fn expand_tr_repl(spec: &str) -> Result<Vec<char>> {
    Ok(expand_tr_spec_with(spec, false)?.0)
}

fn expand_tr_spec_with(spec: &str, source: bool) -> Result<(Vec<char>, bool)> {
    let mut chars: Vec<char> = Vec::with_capacity(spec.len());
    let mut iter = spec.chars().peekable();
    let negated = if source && iter.peek() == Some(&'^') && spec.chars().count() > 1 {
        iter.next();
        true
    } else {
        false
    };
    while let Some(c) = iter.next() {
        let ch = if c == '\\' {
            iter.next().unwrap_or('\\')
        } else {
            c
        };
        // Detect `<ch>-<end>` range. CRuby treats a trailing `-` as
        // a literal (no end char follows), but a `-` between two
        // characters is always a range marker — even when the end is
        // itself `-` (so `---` parses as range `-..-`, i.e. just `-`).
        if iter.peek() == Some(&'-') {
            let mut probe = iter.clone();
            probe.next();
            if probe.peek().is_some() {
                iter.next(); // consume '-'
                let end_raw = iter.next().unwrap();
                let end_ch = if end_raw == '\\' {
                    iter.next().unwrap_or('\\')
                } else {
                    end_raw
                };
                if (ch as u32) > (end_ch as u32) {
                    return Err(invalid_tr_range(ch as u32, end_ch as u32));
                }
                for code in (ch as u32)..=(end_ch as u32) {
                    if let Some(c) = char::from_u32(code) {
                        chars.push(c);
                    }
                }
                continue;
            }
        }
        chars.push(ch);
    }
    Ok((chars, negated))
}

/// Build the `from`-character → replacement-character mapping for tr.
/// Returns either:
/// - `Ok(Some(map))` – per-char replacement (negation produces the
///   wildcard map handled by callers as "everything not in `from`").
/// - `Ok(None)` if `to` is empty, signalling pure deletion.
fn tr_build_map(from: &str, to: &str) -> Result<TrMap> {
    let (from_chars, negated) = expand_tr_spec(from)?;
    if to.is_empty() {
        return Ok(TrMap::Delete {
            chars: from_chars,
            negated,
        });
    }
    let to_chars = expand_tr_repl(to)?;
    let last_to = *to_chars.last().unwrap();
    if negated {
        return Ok(TrMap::Negated {
            from_set: from_chars,
            replacement: last_to,
        });
    }
    let mut map: indexmap::IndexMap<char, char> = indexmap::IndexMap::new();
    for (i, c) in from_chars.iter().enumerate() {
        let r = to_chars.get(i).copied().unwrap_or(last_to);
        map.insert(*c, r);
    }
    Ok(TrMap::Map(map))
}

enum TrMap {
    Map(indexmap::IndexMap<char, char>),
    Delete {
        chars: Vec<char>,
        negated: bool,
    },
    Negated {
        from_set: Vec<char>,
        replacement: char,
    },
}

/// The encoding a `tr` / `tr_s` result carries, and its two sets as
/// codepoints in it.
///
/// The encoding is the one CRuby's `tr_trans` negotiates with
/// `rb_enc_check`: the receiver's, unless a set carries characters the
/// receiver's encoding has none of — `"abc".tr("a", euc_jp_あ)` comes
/// back as EUC-JP, holding that set's own bytes (#1477).
///
/// `Ok(None)` leaves a receiver and sets that all agree on a UTF-8
/// compatible encoding — where the surrogate view *is* the string —
/// or a non-String set on the `char` path; `Err` is a set that cannot
/// meet the receiver at all (`Encoding::CompatibilityError`).
fn tr_sets_cp(
    globals: &Globals,
    recv: &RStringInner,
    a: Value,
    b: Value,
) -> Result<Option<(crate::value::Encoding, Vec<u32>, Vec<u32>)>> {
    let mut enc = recv.encoding();
    // A broken US-ASCII receiver has no UTF-8 view; CRuby's
    // `single_byte_optimizable` walks its bytes instead, which is what
    // the codepoint path below does. (See `nonutf8_charsets`.)
    let single_byte_broken =
        !matches!(enc, crate::value::Encoding::Utf8(_)) && !recv.is_valid_encoding();
    // An ASCII-only receiver and ASCII-only sets: the byte paths are
    // already per character, and cheaper.
    if !single_byte_broken
        && recv.is_ascii_only()
        && [a, b].iter().all(|v| {
            v.is_rstring_inner()
                .is_some_and(|s| s.as_bytes().is_ascii())
        })
    {
        return Ok(None);
    }
    for v in [a, b] {
        let Some(s) = v.is_rstring_inner() else {
            return Ok(None);
        };
        if !s.as_bytes().is_ascii() {
            let Some(merged) = recv.compatible_encoding(&s) else {
                return Err(MonorubyErr::incompatible_encoding(
                    &globals.store,
                    recv.encoding(),
                    s.encoding(),
                ));
            };
            if merged != enc && enc != recv.encoding() {
                // Two sets, each pulling the result towards its own
                // encoding: not a case CRuby reaches without one of
                // them being incompatible, so leave it alone.
                return Ok(None);
            }
            enc = merged;
        }
    }
    if enc.is_utf8_compatible() && enc == recv.encoding() && !single_byte_broken {
        return Ok(None);
    }
    let mut sets = Vec::with_capacity(2);
    for v in [a, b] {
        let s = v.is_rstring_inner().unwrap();
        sets.push(set_codepoints(enc, &s)?);
    }
    let to = sets.pop().unwrap();
    let from = sets.pop().unwrap();
    Ok(Some((enc, from, to)))
}

/// `tr` / `tr_s` over a receiver whose characters are its own bytes:
/// the walk is per character, and the sets are compared on the
/// codepoints of [`mbc_codepoint`], so a Shift_JIS `"あ"` is one
/// member rather than two bytes that separately match (#1475).
fn tr_translate_cp(
    inner: &RStringInner,
    enc: crate::value::Encoding,
    from: &[u32],
    to: &[u32],
    squeeze: bool,
) -> Result<(SmallVec<[u8; STRING_INLINE_CAP]>, bool)> {
    let from_set = CpCharset::parse(from)?;
    let to_set = if to.is_empty() {
        None
    } else {
        Some(CpCharset::parse_literal(to)?)
    };
    // The pairing CRuby builds: each `from` character takes the `to`
    // character written at the same position, the last one repeating
    // for however many are left over.
    let last_to = to_set.as_ref().map(|t| *t.members().last().unwrap());
    let map: Option<indexmap::IndexMap<u32, u32>> = match (&to_set, from_set.negated) {
        (Some(t), false) => {
            let tos = t.members();
            let last = *tos.last().unwrap();
            let mut m = indexmap::IndexMap::new();
            for (i, f) in from_set.members().iter().enumerate() {
                m.insert(*f, tos.get(i).copied().unwrap_or(last));
            }
            Some(m)
        }
        _ => None,
    };
    // CRuby's squeeze path keeps a 256-entry table and consults a hash
    // of the wider characters only when the set put something in it.
    // With a negated set that is all ASCII, that hash is absent, so a
    // character past the table is kept rather than translated —
    // `"\u3042a".tr("^a", "z")` replaces the あ and `#tr_s` does not.
    let table_only = squeeze
        && !to.is_empty()
        && from_set.negated
        && from_set.ranges.iter().all(|&(_, hi)| hi < 0x100);
    enum Out {
        Keep,
        Drop,
        Repl(u32),
    }
    let mut out: SmallVec<[u8; STRING_INLINE_CAP]> =
        SmallVec::with_capacity(inner.as_bytes().len());
    let mut changed = false;
    let mut last_translated: Option<u32> = None;
    for ch in inner.iter_char_bytes() {
        let cp = mbc_codepoint(enc, ch);
        if table_only && cp >= 0x100 {
            out.extend_from_slice(ch);
            last_translated = None;
            continue;
        }
        let outcome = match (&map, last_to) {
            // No replacement set at all: the matched characters go.
            (_, None) => {
                if from_set.contains(cp) {
                    Out::Drop
                } else {
                    Out::Keep
                }
            }
            // A negated set replaces everything *outside* itself.
            (None, Some(r)) => {
                if from_set.contains_raw(cp) {
                    Out::Keep
                } else {
                    Out::Repl(r)
                }
            }
            (Some(m), Some(_)) => match m.get(&cp) {
                Some(r) => Out::Repl(*r),
                None => Out::Keep,
            },
        };
        match outcome {
            Out::Drop => {
                changed = true;
                last_translated = None;
            }
            Out::Repl(r) => {
                changed = true;
                if !(squeeze && Some(r) == last_translated) {
                    out.extend_from_slice(&cp_to_bytes(enc, r));
                }
                last_translated = Some(r);
            }
            Out::Keep => {
                out.extend_from_slice(ch);
                last_translated = None;
            }
        }
    }
    Ok((out, changed))
}

/// Run a `tr` translation. Returns `(result, changed)` so callers can
/// distinguish "no-op → return nil" for the bang variants.
/// `squeeze` collapses consecutive identical *output* characters that
/// were produced by the translation (for `tr_s`).
fn tr_translate(s: &str, from: &str, to: &str, squeeze: bool) -> Result<(String, bool)> {
    let map = tr_build_map(from, to)?;
    // CRuby's squeeze path keeps a 256-entry table and consults a hash
    // of the wider characters only when the set put something in it.
    // With a negated set that is all ASCII that hash is absent, so a
    // character past the table is kept rather than translated —
    // `"\u3042a".tr("^a", "z")` replaces the あ and `#tr_s` does not.
    let table_only = squeeze
        && match &map {
            TrMap::Negated { from_set, .. } => from_set.iter().all(|c| (*c as u32) < 0x100),
            _ => false,
        };
    let mut out = String::with_capacity(s.len());
    let mut changed = false;
    let mut last_translated: Option<char> = None;
    for ch in s.chars() {
        if table_only && (ch as u32) >= 0x100 {
            out.push(ch);
            last_translated = None;
            continue;
        }
        let (replacement, was_translated) = match &map {
            TrMap::Map(m) => match m.get(&ch) {
                Some(r) => (Some(*r), true),
                None => (Some(ch), false),
            },
            TrMap::Delete { chars, negated } => {
                let in_set = chars.contains(&ch);
                let drop = if *negated { !in_set } else { in_set };
                if drop {
                    changed = true;
                    (None, true)
                } else {
                    (Some(ch), false)
                }
            }
            TrMap::Negated {
                from_set,
                replacement,
            } => {
                if from_set.contains(&ch) {
                    (Some(ch), false)
                } else {
                    (Some(*replacement), true)
                }
            }
        };
        match replacement {
            None => {
                last_translated = None;
            }
            Some(r) => {
                // CRuby's `tr!`/`tr_s!` flag the receiver as modified
                // whenever any char *matched* the `from` set, even when
                // the mapping is a no-op like `tr!("a","a")`. Match
                // that — the per-byte fast path uses the same rule.
                if was_translated {
                    changed = true;
                }
                if squeeze && was_translated && Some(r) == last_translated {
                    // skip duplicate
                } else {
                    out.push(r);
                }
                last_translated = if was_translated { Some(r) } else { None };
            }
        }
    }
    Ok((out, changed))
}

///
/// ### String#count
///
/// - count(*chars) -> Integer
///
/// Each argument is interpreted as a `tr`-style character set (with
/// `^` negation and `a-z` range support). The count is the number of
/// characters in `self` that match *every* set (intersection).
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/count.html]
#[monoruby_builtin]
fn count(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let args = lfp.arg(0).as_array();
    if args.len() == 0 {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 0, expected 1+)",
        ));
    }
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    check_selector_encodings(globals, inner, args)?;
    mustnot_broken(inner)?;
    if let Some(b) = single_ascii_byte_set(args, inner) {
        let n = memchr::memchr_iter(b, inner.as_bytes()).count();
        return Ok(Value::integer(n as i64));
    }
    // Non-UTF-8 receiver: walk the encoding-aware char iterator.
    if let Some(sets) = nonutf8_charsets(globals, &inner, args)? {
        let enc = inner.encoding();
        let mut c = 0i64;
        for ch in inner.iter_char_bytes() {
            if cp_sets_contain(&sets, enc, ch) {
                c += 1;
            }
        }
        return Ok(Value::integer(c));
    }

    // The `char`-space sets are parsed only once the character walk
    // below has declined this receiver: parsing them means reading the
    // sets through the surrogate view, where a Shift_JIS `"ぁ-ん"` is a
    // descending byte range and raises.
    let strs: Vec<String> = args
        .iter()
        .map(|arg| tr_set_view(vm, globals, *arg))
        .collect::<Result<Vec<_>>>()?;
    let sets: Vec<Charset> = strs
        .iter()
        .map(|s| Charset::parse(s))
        .collect::<Result<_>>()?;

    // ASCII haystack fast path: bitmap test per byte, branchless
    // `all(...)` over the intersection of sets.
    if inner.is_ascii_only() {
        let bytes = inner.as_bytes();
        let mut c = 0i64;
        for &b in bytes {
            if sets.iter().all(|s| s.contains_ascii_byte(b)) {
                c += 1;
            }
        }
        return Ok(Value::integer(c));
    }

    let target = inner.regex_view()?;
    let mut c = 0i64;
    for ch in target.chars() {
        if sets.iter().all(|s| s.contains_char(ch)) {
            c += 1;
        }
    }
    Ok(Value::integer(c))
}

///
/// ### String#squeeze
///
/// - squeeze(*chars) -> String
///
/// Returns a copy of `self` with runs of identical characters reduced
/// to one. With one or more arguments, only characters matching every
/// `tr`-style set (intersection) are squeezed; other characters are
/// left untouched.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/squeeze.html]
#[monoruby_builtin]
fn squeeze(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    if !all_strings(lfp.arg(0).as_array().iter().copied()) {
        return converting_on_a_copy(vm, lfp, |vm, self_| {
            let inner = squeeze_compute(vm, globals, self_, lfp.arg(0))?;
            Ok(Value::string_from_inner(inner))
        });
    }
    let inner = squeeze_compute(vm, globals, lfp.self_val(), lfp.arg(0))?;
    Ok(Value::string_from_inner(inner))
}

///
/// ### String#squeeze!
///
/// - squeeze!(*chars) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/squeeze=21.html]
#[monoruby_builtin]
fn squeeze_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let result = squeeze_compute(vm, globals, lfp.self_val(), lfp.arg(0))?;
    let mut self_ = lfp.self_val();
    if result.as_bytes() == self_.as_rstring_inner().as_bytes() {
        return Ok(Value::nil());
    }
    self_.replace_with_inner(result);
    Ok(self_)
}

/// Apply the squeeze. Empty argument list squeezes every character.
/// Has a byte-level fast path for ASCII receivers, falls back to a
/// `chars()` walk otherwise.
fn squeeze_compute(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    rest_arg: Value,
) -> Result<RStringInner> {
    let args = rest_arg.as_array();
    let inner = self_val.as_rstring_inner();
    check_selector_encodings(globals, &inner, args)?;
    mustnot_broken_multibyte(&inner)?;
    if let Some(b) = single_ascii_byte_set(args, &inner) {
        let bytes = inner.as_bytes();
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(bytes.len());
        let mut prev_hit = false;
        for &c in bytes {
            if c == b {
                if prev_hit {
                    continue;
                }
                prev_hit = true;
            } else {
                prev_hit = false;
            }
            out.push(c);
        }
        return Ok(RStringInner::from_encoding_scanned(&out, inner.encoding()));
    }
    // Non-UTF-8 receiver: collapse runs of identical *characters*
    // via the encoding-aware iterator.
    if let Some(sets2) = nonutf8_charsets(globals, &inner, args)? {
        let enc = inner.encoding();
        let squeeze_all2 = sets2.is_empty();
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> =
            SmallVec::with_capacity(inner.as_bytes().len());
        let mut prev: Option<SmallVec<[u8; 4]>> = None;
        for ch in inner.iter_char_bytes() {
            let in_set = squeeze_all2 || cp_sets_contain(&sets2, enc, ch);
            if in_set && prev.as_deref() == Some(ch) {
                continue;
            }
            out.extend_from_slice(ch);
            prev = Some(SmallVec::from_slice(ch));
        }
        return Ok(RStringInner::from_encoding_scanned(&out, inner.encoding()));
    }

    // The `char`-space sets are parsed only once the character walk
    // above has declined this receiver: parsing them means reading the
    // sets through the surrogate view, where a Shift_JIS `"ぁ-ん"` is a
    // descending byte range and raises.
    let strs: Vec<String> = args
        .iter()
        .map(|a| tr_set_view(vm, globals, *a))
        .collect::<Result<Vec<_>>>()?;
    let sets: Vec<Charset> = strs
        .iter()
        .map(|s| Charset::parse(s))
        .collect::<Result<_>>()?;
    let squeeze_all = sets.is_empty();

    // ASCII fast path: branchless byte-test against the intersection,
    // no allocation when nothing collapses (we still allocate when
    // building the output, but the inner loop is one bitmap test).
    if inner.is_ascii_only() {
        let bytes = inner.as_bytes();
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(bytes.len());
        let mut prev: Option<u8> = None;
        for &b in bytes {
            let in_squeeze_set = squeeze_all || sets.iter().all(|s| s.contains_ascii_byte(b));
            if in_squeeze_set && Some(b) == prev {
                continue;
            }
            out.push(b);
            prev = Some(b);
        }
        return Ok(RStringInner::from_ascii_bytes(out, inner.encoding()));
    }

    let mapped = inner.needs_byte_mapping();
    let s = inner.regex_view()?;
    let mut out = String::with_capacity(s.len());
    let mut prev: Option<char> = None;
    for ch in s.chars() {
        let in_squeeze_set = squeeze_all || sets.iter().all(|set| set.contains_char(ch));
        if in_squeeze_set && Some(ch) == prev {
            continue;
        }
        out.push(ch);
        prev = Some(ch);
    }
    let enc = inner.encoding();
    if mapped {
        return Ok(RStringInner::from_mapped_utf8(&out, enc));
    }
    Ok(RStringInner::from_encoding_scanned(out.as_bytes(), enc))
}

/// Pre-parsed `tr`-style character set used by `String#count` /
/// `#delete` / `#squeeze` (and the membership half of `#tr` / `#tr_s`).
///
/// Two parallel representations live in one struct so callers can pick
/// the right one for their haystack shape:
///
/// - `ascii_bitmap` is a 128-bit map over the ASCII range. ASCII
///   haystacks test membership in a single bitwise op — the dominant
///   case in the bench suite and the reason this PR exists.
/// - `non_ascii` holds the spec's non-ASCII chars in a `BTreeSet` so
///   char-level paths still work for receivers like `"あい".count(...)`.
///
/// Empty specs match nothing (`"".count("") == 0`); `negated` is the
/// leading `^` flag from `expand_tr_spec`.
/// For a non-UTF-8 receiver, classify the `tr`-style set arguments:
/// - `Ok(Some(sets))`  — every set is ASCII-only; safe to use.
/// The codepoint CRuby gives a character (`rb_enc_mbc_to_codepoint`):
/// the Unicode scalar in a Unicode encoding, the character's own bytes
/// packed big-endian in any other. A `tr`-style range compares on this
/// value, and in Shift_JIS that is nothing like the Unicode order —
/// `"\x81\x50-\x81\x60"` is the seventeen characters between those two
/// byte pairs, whose scalars wander from U+FFE3 down to U+2010 and
/// back up again (#1475).
fn mbc_codepoint(enc: crate::value::Encoding, bytes: &[u8]) -> u32 {
    // What is no character of `enc` (a stray byte, a lone surrogate)
    // keeps its packed bytes, which no set of a valid string can name.
    crate::value::enc_codepoint(enc, bytes)
        .unwrap_or_else(|| bytes.iter().fold(0u32, |acc, b| (acc << 8) | u32::from(*b)))
}

/// The bytes of the character numbered `cp`: the inverse of
/// [`mbc_codepoint`] — a scalar's encoded form in a Unicode encoding
/// (UTF-16 / UTF-32 code units and CESU-8's surrogate pairs included,
/// #1986), and for any other encoding the packed value with its leading
/// zero bytes dropped.
fn cp_to_bytes(enc: crate::value::Encoding, cp: u32) -> SmallVec<[u8; 4]> {
    use crate::value::Encoding as E;
    let mut out: SmallVec<[u8; 4]> = SmallVec::new();
    if (matches!(enc, E::Utf8(_))
        || enc.unit_width() > 1
        || enc == E::NamedByte(crate::value::CESU_8))
        && let Ok(bytes) = crate::value::enc_mbcput(enc, cp)
    {
        out.extend_from_slice(&bytes);
        return out;
    }
    if cp <= 0xff {
        out.push(cp as u8);
        return out;
    }
    let mut started = false;
    for shift in [24u32, 16, 8, 0] {
        let b = ((cp >> shift) & 0xff) as u8;
        started |= b != 0;
        if started {
            out.push(b);
        }
    }
    out
}

/// CRuby quotes the offending endpoints only when both are ASCII;
/// anything wider gets the bare message (`trnext`).
fn invalid_tr_range(lo: u32, hi: u32) -> MonorubyErr {
    if lo < 0x80 && hi < 0x80 {
        MonorubyErr::argumenterr(format!(
            "invalid range \"{}-{}\" in string transliteration",
            char::from(lo as u8),
            char::from(hi as u8)
        ))
    } else {
        MonorubyErr::argumenterr("invalid range in string transliteration")
    }
}

/// [`expand_tr_spec`] over codepoints, as ranges: `\` escapes the next
/// character, a leading `^` negates a set of more than one, `a-b` is a
/// range (a trailing `-` is a literal), and a descending range is
/// refused.
fn expand_cp_spec(cps: &[u32], source: bool) -> Result<(Vec<(u32, u32)>, bool)> {
    let mut ranges: Vec<(u32, u32)> = vec![];
    let mut i = 0usize;
    // Only a *source* set negates: `"x".tr("x", "^y")` replaces `x`
    // with `^`, because `tr_trans` tests the leading caret of `src`
    // alone and walks `repl` straight through `trnext`.
    let negated = source && cps.first() == Some(&0x5e) && cps.len() > 1;
    if negated {
        i = 1;
    }
    while i < cps.len() {
        let mut ch = cps[i];
        i += 1;
        if ch == 0x5c && i < cps.len() {
            ch = cps[i];
            i += 1;
        }
        if i + 1 < cps.len() && cps[i] == 0x2d {
            i += 1;
            let mut end = cps[i];
            i += 1;
            if end == 0x5c && i < cps.len() {
                end = cps[i];
                i += 1;
            }
            if ch > end {
                return Err(invalid_tr_range(ch, end));
            }
            ranges.push((ch, end));
            continue;
        }
        ranges.push((ch, ch));
    }
    Ok((ranges, negated))
}

/// A `tr`-style set parsed in the receiver's own encoding, over the
/// codepoints of [`mbc_codepoint`] rather than `char`s: an EUC-JP or
/// Shift_JIS character has no `char` of its own here.
struct CpCharset {
    ranges: Vec<(u32, u32)>,
    negated: bool,
    empty: bool,
}

impl CpCharset {
    fn parse(cps: &[u32]) -> Result<Self> {
        Self::parse_with(cps, true)
    }

    /// A replacement set, where a leading `^` is a character.
    fn parse_literal(cps: &[u32]) -> Result<Self> {
        Self::parse_with(cps, false)
    }

    fn parse_with(cps: &[u32], source: bool) -> Result<Self> {
        if cps.is_empty() {
            return Ok(Self {
                ranges: vec![],
                negated: false,
                empty: true,
            });
        }
        let (ranges, negated) = expand_cp_spec(cps, source)?;
        Ok(Self {
            ranges,
            negated,
            empty: false,
        })
    }

    /// Membership ignoring the leading `^`.
    fn contains_raw(&self, cp: u32) -> bool {
        !self.empty && self.ranges.iter().any(|&(lo, hi)| lo <= cp && cp <= hi)
    }

    fn contains(&self, cp: u32) -> bool {
        if self.empty {
            return false;
        }
        self.contains_raw(cp) ^ self.negated
    }

    /// The set's characters in the order they were written, which is
    /// what `#tr` pairs against its replacement set. Only meaningful
    /// for a set that is not negated.
    fn members(&self) -> Vec<u32> {
        let mut out = vec![];
        for &(lo, hi) in &self.ranges {
            out.extend(lo..=hi);
        }
        out
    }
}

/// The set's characters as codepoints. A set that is not whole
/// characters in its own encoding is refused before any matching, the
/// way CRuby's `tr_setup_table` refuses it — `"\xA4"` is no set in
/// EUC-JP, though it is one in Shift_JIS, where that byte is a
/// halfwidth katakana of its own.
fn set_codepoints(recv_enc: crate::value::Encoding, set: &RStringInner) -> Result<Vec<u32>> {
    if !set.is_valid_encoding() {
        return Err(MonorubyErr::argumenterr(format!(
            "invalid byte sequence in {}",
            set.encoding().name()
        )));
    }
    Ok(set
        .iter_char_bytes()
        .map(|cb| mbc_codepoint(recv_enc, cb))
        .collect())
}

/// - `Err(..)`         — a set has non-ASCII bytes in a *different*
///   encoding than the receiver → `Encoding::CompatibilityError`
///   (CRuby behaviour, e.g. `euc.count("あ")`).
/// - `Ok(None)`        — UTF-8 receiver (its view is the string
///   itself, so the existing `char` path is already per character),
///   or a set that is not a String.
fn nonutf8_charsets(
    globals: &Globals,
    recv: &RStringInner,
    args: Array,
) -> Result<Option<Vec<CpCharset>>> {
    // A US-ASCII receiver that is broken has no UTF-8 view to walk, and
    // CRuby does not ask for one: it is `single_byte_optimizable`, so
    // each byte is its own character and the codepoint path below is
    // that byte walk.
    if matches!(recv.encoding(), crate::value::Encoding::Utf8(_))
        || (recv.encoding().is_utf8_compatible() && recv.is_valid_encoding())
    {
        return Ok(None);
    }
    // An ASCII-only receiver has no character wider than the byte the
    // view would give it, so the byte paths below are already the
    // per-character ones — as long as the sets hold no wider character
    // either.
    if recv.is_ascii_only()
        && args.iter().all(|a| {
            a.is_rstring_inner()
                .is_some_and(|s| s.as_bytes().is_ascii())
        })
    {
        return Ok(None);
    }
    let mut sets = Vec::with_capacity(args.len());
    for a in args.iter() {
        let Some(s) = a.is_rstring_inner() else {
            return Ok(None);
        };
        if !s.as_bytes().is_ascii() && s.encoding() != recv.encoding() {
            return Err(MonorubyErr::incompatible_encoding(
                &globals.store,
                recv.encoding(),
                s.encoding(),
            ));
        }
        sets.push(CpCharset::parse(&set_codepoints(recv.encoding(), &s)?)?);
    }
    Ok(Some(sets))
}

/// Membership of one character, given as its raw bytes under the
/// receiver's encoding, in the intersection of `sets`.
fn cp_sets_contain(sets: &[CpCharset], enc: crate::value::Encoding, ch: &[u8]) -> bool {
    let cp = mbc_codepoint(enc, ch);
    sets.iter().all(|s| s.contains(cp))
}

struct Charset {
    ascii_bitmap: [u64; 2],
    non_ascii: std::collections::BTreeSet<char>,
    negated: bool,
    empty: bool,
}

impl Charset {
    fn parse(spec: &str) -> Result<Self> {
        if spec.is_empty() {
            return Ok(Self {
                ascii_bitmap: [0; 2],
                non_ascii: std::collections::BTreeSet::new(),
                negated: false,
                empty: true,
            });
        }
        let (chars, negated) = expand_tr_spec(spec)?;
        let mut ascii_bitmap = [0u64; 2];
        let mut non_ascii = std::collections::BTreeSet::new();
        for c in chars {
            if c.is_ascii() {
                let b = c as u8;
                ascii_bitmap[(b >> 6) as usize] |= 1u64 << (b & 63);
            } else {
                non_ascii.insert(c);
            }
        }
        Ok(Self {
            ascii_bitmap,
            non_ascii,
            negated,
            empty: false,
        })
    }

    fn contains_char(&self, ch: char) -> bool {
        if self.empty {
            return false;
        }
        let in_set = if ch.is_ascii() {
            let b = ch as u8;
            self.ascii_bitmap[(b >> 6) as usize] & (1u64 << (b & 63)) != 0
        } else {
            self.non_ascii.contains(&ch)
        };
        in_set ^ self.negated
    }

    /// Byte-level membership for ASCII haystacks. Caller must ensure
    /// `b < 0x80`. Negated sets work correctly: `^a-z` against an
    /// ASCII haystack still byte-tests on the 128-bit bitmap because
    /// every ASCII byte's "not in {a..z}" answer is well-defined.
    #[inline]
    fn contains_ascii_byte(&self, b: u8) -> bool {
        debug_assert!(b < 0x80);
        if self.empty {
            return false;
        }
        let in_set = self.ascii_bitmap[(b >> 6) as usize] & (1u64 << (b & 63)) != 0;
        in_set ^ self.negated
    }
}

///
/// ### String#sum
///
/// - sum(bits = 16) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/sum.html]
#[monoruby_builtin]
fn sum(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let bits = if let Some(arg0) = lfp.try_arg(0) {
        arg0.num2long(vm, globals)?
    } else {
        16
    };
    let self_val = lfp.self_val();
    let bytes = self_val.as_rstring_inner();
    let mut sum = 0;
    for b in bytes.as_bytes() {
        sum += *b as u64;
    }
    // `n <= 0` means "no mask at all" (CRuby returns the plain sum);
    // a width at or past the accumulator's is likewise a no-op.
    let masked = if bits <= 0 || bits >= 64 {
        sum
    } else {
        sum & ((1u64 << bits) - 1)
    };
    Ok(Value::integer(masked as i64))
}

///
/// String#replace
///
/// - replace(other) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/replace.html]
#[monoruby_builtin]
fn replace(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    // Preserve the source string's bytes *and* its encoding (CRuby's
    // `String#replace` copies both). `coerce_to_string` returned a
    // bare Rust String which loses encoding information; instead we
    // route through `coerce_to_rstring` and clone the inner.
    let other = lfp.arg(0).coerce_to_rstring(vm, globals)?;
    let new_inner = (*other).clone();
    *lfp.self_val().as_rstring_inner_mut() = new_inner;
    Ok(lfp.self_val())
}

/// String#initialize
///
/// - initialize -> self
/// - initialize(other) -> self
///
/// Private; called by `Class#new` and `BasicObject#send(:initialize, ...)`.
/// With no argument, returns self unchanged (the allocator already produced
/// an empty ASCII-8BIT string, so bare `String.new` keeps CRuby's binary
/// default). With a source string, replaces self's bytes *and* encoding
/// with the source's. `encoding:` then forces the encoding — exactly
/// `force_encoding` on the fresh copy, overriding the source's (CRuby
/// semantics). `capacity:` (kw slot `try_arg(2)`) is a pure allocation
/// hint with no observable semantics; it is accepted and ignored.
#[monoruby_builtin]
fn initialize(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `nil` for `encoding:` or `capacity:` counts as absent — for a String
    // subclass, which is `rb_str_init`'s rule. `String.new` itself is a
    // faster path of CRuby's own (`rb_str_s_new`) that converts whatever
    // it is given: `String.new(capacity: nil)` and `String.new(encoding:
    // nil)` are TypeErrors there. Every construction comes through this
    // one method here, so the strict rule is for a receiver that is
    // exactly a String and was sent here by `String.new`. Looked at only
    // when one of the two is nil.
    let mut strict = None;
    let mut given = |v: Option<Value>| match v {
        Some(v)
            if !v.is_nil()
                || *strict
                    .get_or_insert_with(|| runs_for_string_new(vm, globals, lfp.self_val())) =>
        {
            Some(v)
        }
        _ => None,
    };
    let enc_arg = given(lfp.try_arg(1));
    let cap_arg = given(lfp.try_arg(2));
    if let Some(other) = lfp.try_arg(0) {
        lfp.self_val().ensure_string_mutable(vm, globals)?;
        // Go through `coerce_to_rstring` and clone the inner so the
        // source string's encoding is preserved.
        let inner = (*other.coerce_to_rstring(vm, globals)?).clone();
        lfp.self_val().replace_with_inner(inner);
    } else if enc_arg.is_some() {
        lfp.self_val().ensure_string_mutable(vm, globals)?;
    }
    if let Some(enc_v) = enc_arg {
        let enc = super::encoding::value_to_encoding(vm, globals, enc_v)?;
        lfp.self_val().as_rstring_inner_mut().set_encoding(enc);
    }
    // `capacity:` — pre-size the buffer. Nothing about it is observable
    // from Ruby (no `capacity` reader), but the allocation it avoids is
    // the whole point at a site that appends in a loop, and the argument
    // *checking* is observable.
    if let Some(cap_v) = cap_arg {
        // Raises TypeError for a non-Integer (`#to_int` is honoured) and
        // RangeError for a Bignum, both as CRuby does.
        let cap = cap_v.num2long(vm, globals)?;
        // A frozen receiver raises even when the capacity is 0 or
        // negative — CRuby checks before it looks at the value.
        lfp.self_val().ensure_string_mutable(vm, globals)?;
        if cap > 0
            && !lfp
                .self_val()
                .as_rstring_inner_mut()
                .try_reserve_capacity(cap as usize)
        {
            return Err(no_memory_error(vm, globals));
        }
    }
    Ok(lfp.self_val())
}

/// Whether the `String#initialize` that is running is the one of a
/// `String.new` — CRuby's `rb_str_s_new`, which takes the class method's
/// arguments itself when the class is exactly String: the receiver is a
/// plain String and the frame that called is that of `String.new`
/// (builtins/string.rb).
fn runs_for_string_new(vm: &Executor, globals: &Globals, self_val: Value) -> bool {
    if self_val.real_class(&globals.store).id() != STRING_CLASS {
        return false;
    }
    let Some(caller) = vm.cfp().prev() else {
        return false;
    };
    let string: Value = globals.store[STRING_CLASS].get_module().into();
    globals
        .store
        .check_method_for_class(string.class(), IdentId::NEW)
        .and_then(|entry| entry.func_id())
        == Some(caller.lfp().func_id())
}

/// `NoMemoryError`, for a `capacity:` the allocator will not satisfy.
/// Built through the class object because the error kind is not one of
/// `MonorubyErrKind`'s own variants.
pub(crate) fn no_memory_error(vm: &mut Executor, globals: &mut Globals) -> MonorubyErr {
    no_memory_error_with(vm, globals, "failed to allocate memory")
}

/// A String longer than this many bytes is asked of the allocator before
/// it is built, so that a refusal is a NoMemoryError and not an abort; a
/// shorter one is not worth the extra allocation.
const STR_CAPA_PROBE: usize = 1 << 27;

/// Whether the allocator would hand out a String of `bytes` bytes now.
fn string_capa_available(bytes: usize) -> bool {
    if bytes <= STR_CAPA_PROBE {
        return true;
    }
    if !crate::alloc::may_allocate(bytes) {
        return false;
    }
    Vec::<u8>::new().try_reserve_exact(bytes).is_ok()
}

/// [`no_memory_error`] with the message CRuby gives the failure at hand.
pub(crate) fn no_memory_error_with(
    vm: &mut Executor,
    globals: &mut Globals,
    msg: &'static str,
) -> MonorubyErr {
    let Some(klass) = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("NoMemoryError"))
    else {
        return MonorubyErr::runtimeerr(msg);
    };
    match vm.invoke_method_inner(
        globals,
        IdentId::NEW,
        klass,
        &[Value::string_from_str(msg)],
        None,
        None,
    ) {
        Ok(ex) => MonorubyErr::new_from_exception(&ex.is_exception().unwrap().clone()),
        Err(e) => e,
    }
}

///
/// ### String#chars
///
/// - chars -> [String]
/// - chars {|cstr| block } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/chars.html]
#[monoruby_builtin]
fn chars(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    // Each character becomes an owned RStringInner tagged with the
    // source encoding. Classify each char's code range up front
    // (`from_encoding_scanned`): the slice is one character (1-4
    // bytes), so the scan is O(1), and it spares a lazy
    // re-classification on the first `valid_encoding?` / encoding-compat
    // query (e.g. when the chars are concatenated back together).
    fn chars_of(inner: &RStringInner) -> impl Iterator<Item = Value> + '_ {
        let enc = inner.encoding();
        inner
            .iter_char_bytes()
            .map(move |s| Value::string_from_inner(RStringInner::from_encoding_scanned(s, enc)))
    }
    if let Some(bh) = lfp.block() {
        // The characters are cut lazily, one per yield, from a frozen
        // snapshot (see `each_char`), not from the receiver the block
        // may change.
        vm.with_temp_scope(|vm| {
            let snap = string_snapshot(self_);
            vm.temp_push(snap);
            vm.invoke_block_map1(globals, bh, chars_of(&snap.as_rstring_inner()), None)
        })?;
        Ok(lfp.self_val())
    } else {
        Ok(Value::array_from_iter(chars_of(&self_.as_rstring_inner())))
    }
}

/// Materialise `self` as a vector of one-grapheme-cluster Strings,
/// preserving the receiver's encoding. Non-UTF-8 unicode encodings
/// (UTF-16/UTF-32 LE/BE) are first converted to UTF-8 for the
/// segmentation pass and the resulting clusters are converted back.
/// Falls back to byte-by-byte slicing for ASCII-incompatible legacy
/// encodings, matching what `iter_char_bytes` already returns.
fn collect_grapheme_clusters(inner: &RStringInner) -> Vec<RStringInner> {
    use unicode_segmentation::UnicodeSegmentation;
    let enc = inner.encoding();
    let segment = |s: &str, out: &mut Vec<RStringInner>| {
        out.extend(
            s.graphemes(true)
                .map(|g| RStringInner::from_encoding(g.as_bytes(), enc)),
        );
    };
    if enc.is_utf8_compatible() {
        // Segment the valid runs and let every byte that is part of
        // none stand as its own cluster: CRuby hands a broken byte back
        // rather than dropping it or raising.
        let mut out = vec![];
        let mut rest = inner.as_bytes();
        loop {
            match std::str::from_utf8(rest) {
                Ok(s) => {
                    segment(s, &mut out);
                    return out;
                }
                Err(e) => {
                    let good = e.valid_up_to();
                    // SAFETY: `valid_up_to` is the length of the prefix
                    // `from_utf8` accepted.
                    segment(
                        unsafe { std::str::from_utf8_unchecked(&rest[..good]) },
                        &mut out,
                    );
                    // `error_len` is `None` for a sequence that merely
                    // ran out of bytes. CRuby stops there rather than
                    // handing back a prefix of a character, so the
                    // trailing bytes are yielded by nobody.
                    let Some(bad) = e.error_len() else {
                        return out;
                    };
                    for b in &rest[good..good + bad] {
                        out.push(RStringInner::from_encoding(std::slice::from_ref(b), enc));
                    }
                    rest = &rest[good + bad..];
                }
            }
        }
    } else if matches!(
        enc,
        Encoding::Utf16Le | Encoding::Utf16Be | Encoding::Utf32Le | Encoding::Utf32Be
    ) {
        // Segment in UTF-8 and hand back the original code units: a
        // cluster is a run of characters, and which bytes spell them is
        // the encoding's business. A unit that is not a character (a
        // lone surrogate, a non-scalar) stands in as U+FFFD for the
        // segmentation, which makes it its own cluster.
        // A code unit that ran out of bytes is nobody's cluster, the
        // same way a truncated UTF-8 sequence is: only the *last*
        // slice can be short, so dropping it is the whole rule.
        let unit_width = if matches!(enc, Encoding::Utf16Le | Encoding::Utf16Be) {
            2
        } else {
            4
        };
        let mut units: Vec<(char, &[u8])> = inner
            .iter_char_bytes()
            .map(|b| (utf16_32_scalar(b, enc), b))
            .collect();
        if units.last().is_some_and(|(_, b)| b.len() < unit_width) {
            units.pop();
        }
        // …and a high surrogate left at the end with no low half after
        // it is the same thing one level up — half a character, so it
        // goes too. The iterator only yields one on its own when the
        // pair was cut short.
        if matches!(enc, Encoding::Utf16Le | Encoding::Utf16Be)
            && units.last().is_some_and(|(_, b)| {
                b.len() == 2 && (0xD800..0xDC00).contains(&utf16_unit(b, enc))
            })
        {
            units.pop();
        }
        let text: String = units.iter().map(|(c, _)| *c).collect();
        let mut out = Vec::with_capacity(units.len());
        let mut i = 0;
        for g in text.graphemes(true) {
            let n = g.chars().count();
            let mut buf: Vec<u8> = vec![];
            for (_, b) in &units[i..i + n] {
                buf.extend_from_slice(b);
            }
            out.push(RStringInner::from_encoding(&buf, enc));
            i += n;
        }
        out
    } else {
        // Encodings we don't decode (dummy, EUC-JP, …): delegate to the
        // existing per-character byte-slice iterator.
        inner
            .iter_char_bytes()
            .map(|s| RStringInner::from_encoding(s, enc))
            .collect()
    }
}

/// One UTF-16 code unit, read from its two bytes in `enc`'s order.
fn utf16_unit(bytes: &[u8], enc: Encoding) -> u32 {
    let (hi, lo) = if enc == Encoding::Utf16Be {
        (bytes[0], bytes[1])
    } else {
        (bytes[1], bytes[0])
    };
    ((hi as u32) << 8) | lo as u32
}

/// The character one UTF-16/UTF-32 code unit (as `iter_char_bytes`
/// groups them) stands for, or U+FFFD when it stands for none.
fn utf16_32_scalar(bytes: &[u8], enc: Encoding) -> char {
    let cp = match enc {
        Encoding::Utf16Le | Encoding::Utf16Be => {
            let be = enc == Encoding::Utf16Be;
            let unit = |i: usize| {
                let (hi, lo) = if be {
                    (bytes[i], bytes[i + 1])
                } else {
                    (bytes[i + 1], bytes[i])
                };
                ((hi as u32) << 8) | lo as u32
            };
            match bytes.len() {
                // A surrogate pair, which the iterator yields whole.
                4 => 0x10000 + ((unit(0) - 0xD800) << 10) + (unit(2) - 0xDC00),
                2 => unit(0),
                _ => 0xFFFD,
            }
        }
        Encoding::Utf32Le if bytes.len() == 4 => {
            u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]])
        }
        Encoding::Utf32Be if bytes.len() == 4 => {
            u32::from_be_bytes([bytes[0], bytes[1], bytes[2], bytes[3]])
        }
        _ => 0xFFFD,
    };
    char::from_u32(cp).unwrap_or('\u{FFFD}')
}

///
/// ### String#grapheme_clusters
///
/// - grapheme_clusters -> [String]
/// - grapheme_clusters {|grapheme| block } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/grapheme_clusters.html]
#[monoruby_builtin]
fn grapheme_clusters(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let clusters = collect_grapheme_clusters(self_.as_rstring_inner())
        .into_iter()
        .map(Value::string_from_inner);
    if let Some(bh) = lfp.block() {
        vm.invoke_block_map1(globals, bh, clusters, None)?;
        Ok(self_)
    } else {
        Ok(Value::array_from_iter(clusters))
    }
}

///
/// ### String#each_grapheme_cluster
///
/// - each_grapheme_cluster {|grapheme| block } -> self
/// - each_grapheme_cluster -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/each_grapheme_cluster.html]
#[monoruby_builtin]
fn each_grapheme_cluster(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if let Some(bh) = lfp.block() {
        let clusters = collect_grapheme_clusters(self_.as_rstring_inner())
            .into_iter()
            .map(Value::string_from_inner);
        vm.invoke_block_iter1(globals, bh, clusters)?;
        Ok(self_)
    } else {
        let size = Value::integer(collect_grapheme_clusters(self_.as_rstring_inner()).len() as i64);
        vm.generate_enumerator_with_size(
            IdentId::get_id("each_grapheme_cluster"),
            self_,
            vec![],
            pc,
            Some(size),
        )
    }
}

///
/// ### String#each_char
///
/// - each_char {|cstr| block } -> self
/// - each_char -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/each_char.html]
#[monoruby_builtin]
fn each_char(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    if let Some(bh) = lfp.block() {
        // CRuby's `rb_str_enumerate_chars` walks `rb_str_new_frozen(str)`:
        // the characters are the receiver's as it was on entry, whatever
        // the block does to it. The walk borrows that snapshot's buffer,
        // which is frozen (never reallocated) and rooted here; walking
        // the receiver itself read a buffer the block could free.
        vm.with_temp_scope(|vm| {
            let snap = string_snapshot(self_);
            vm.temp_push(snap);
            let inner = snap.as_rstring_inner();
            let enc = inner.encoding();
            // Classify each one-character slice up front (cheap, O(1) per
            // char) so a later cr query doesn't re-scan — see `chars`.
            let chars = inner
                .iter_char_bytes()
                .map(|s| Value::string_from_inner(RStringInner::from_encoding_scanned(s, enc)));
            vm.invoke_block_iter1(globals, bh, chars)
        })?;
        Ok(lfp.self_val())
    } else {
        let size = Value::integer(self_.as_rstring_inner().char_length() as i64);
        vm.generate_enumerator_with_size(
            IdentId::get_id("each_char"),
            lfp.self_val(),
            vec![],
            pc,
            Some(size),
        )
    }
}

/// The code point of each character of `inner`, in order (as
/// `String#ord` reads them: a Unicode scalar for the Unicode encodings,
/// the character's big-endian byte image for the other multibyte ones,
/// the byte for a single-byte encoding).
/// `each_codepoint`'s block form (`rb_str_enumerate_codepoints`): a
/// receiver that is its bytes (`single_byte_optimizable`) is walked as
/// `each_byte` walks it, reading the receiver as the block leaves it;
/// any other is walked over the codepoints it had on entry (CRuby walks
/// a frozen copy).
fn yield_codepoints(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    bh: BlockHandler,
) -> Result<()> {
    let single_byte = {
        let inner = recv.as_rstring_inner();
        inner.is_ascii_only() || !multibyte_encoding(inner.encoding())
    };
    if single_byte {
        return yield_live_bytes(vm, globals, recv, bh);
    }
    let codes = codepoint_values(&recv.as_rstring_inner())?;
    vm.invoke_block_iter1(globals, bh, codes.into_iter())
}

fn codepoint_values(inner: &RStringInner) -> Result<Vec<Value>> {
    let enc = inner.encoding();
    let bytes = inner.as_bytes();
    // `single_byte_optimizable`: a 7-bit receiver, or one whose
    // encoding has no character wider than a byte, is its bytes —
    // broken or not (`"a\x80"` tagged US-ASCII enumerates 97 and 128).
    if inner.is_ascii_only() || !multibyte_encoding(enc) {
        return Ok(bytes.iter().map(|b| Value::integer(*b as i64)).collect());
    }
    if enc.is_utf8_compatible() {
        return Ok(inner
            .check_utf8()?
            .chars()
            .map(|c| Value::integer(c as u32 as i64))
            .collect());
    }
    // `rb_enc_codepoint_len` refuses a sequence that is no character.
    let mut codes = Vec::new();
    let mut pos = 0;
    while pos < bytes.len() {
        match inner.codepoint_at(pos) {
            Some(cp) => {
                codes.push(Value::integer(cp as i64));
                pos += match crate::value::precise_mbclen(enc, bytes, pos) {
                    PreciseLen::Char(n) => n,
                    _ => unreachable!(),
                };
            }
            None => return Err(mustnot_broken(inner).unwrap_err()),
        }
    }
    Ok(codes)
}

///
/// ### String#codepoints
///
/// - codepoints -> [Integer]
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/codepoints.html]
#[monoruby_builtin]
fn codepoints(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    if let Some(bh) = lfp.block() {
        yield_codepoints(vm, globals, self_, bh)?;
        Ok(lfp.self_val())
    } else {
        Ok(Value::array_from_vec(codepoint_values(
            &self_.as_rstring_inner(),
        )?))
    }
}

///
/// ### String#each_codepoint
///
/// - each_codepoint {|codepoint| ... } -> self
/// - each_codepoint -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/each_codepoint.html]
#[monoruby_builtin]
fn each_codepoint(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if let Some(bh) = lfp.block() {
        yield_codepoints(vm, globals, self_, bh)?;
        Ok(lfp.self_val())
    } else {
        // `char_length` falls back to the byte count for broken bytes,
        // which is the count `each_codepoint` would yield for them.
        let size = Value::integer(self_.as_rstring_inner().char_length() as i64);
        vm.generate_enumerator_with_size(
            IdentId::get_id("each_codepoint"),
            lfp.self_val(),
            vec![],
            pc,
            Some(size),
        )
    }
}

///
/// ### String#center
///
/// - center(width, padding = ' ') -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/center.html]
#[monoruby_builtin]
fn center(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    pad_builtin(vm, globals, lfp, PadSide::Center)
}

///
/// ### String#next
///
/// - succ -> String
/// - next -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/next.html]
#[monoruby_builtin]
fn next(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    if succ_walks_its_own_encoding(&inner) {
        let out = enc_str_succ(inner.as_bytes(), inner.encoding());
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            &out,
            inner.encoding(),
        )));
    }
    let mapped = inner.needs_byte_mapping();
    let recv = inner.regex_view()?;
    Ok(transform_result(&str_next(&recv), self_, mapped))
}

/// Whether `#succ` walks this receiver in its own encoding rather than
/// through the Unicode-aware `str_next`.
///
/// Everything but a valid UTF-8 receiver does. `str_next` increments a
/// Unicode scalar and emits its UTF-8, which is right only where the
/// receiver *is* Unicode: for an EUC-JP one it wrote bytes that are not
/// characters in it, for a BINARY one it stepped `\xFF` as if it were
/// `ÿ`, and for a broken one there is no view to walk at all — CRuby
/// answers there (`"A\xFFB".succ` is `"A\xFFC"`) where `str_next`
/// raised. US-ASCII goes this way too, so `"\x7F"` carries instead of
/// stepping into a byte the encoding has no character for.
fn succ_walks_its_own_encoding(_inner: &RStringInner) -> bool {
    true
}

///
/// ### String#next!
///
/// - next! -> self
/// - succ! -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/next=21.html]
#[monoruby_builtin]
fn next_mut(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let enc = inner.encoding();
    if succ_walks_its_own_encoding(&inner) {
        let out = enc_str_succ(inner.as_bytes(), enc);
        self_.replace_with_inner(RStringInner::from_encoding(&out, enc));
        return Ok(self_);
    }
    let mapped = inner.needs_byte_mapping();
    let recv = inner.regex_view()?;
    let new_str = str_next(&recv);
    if mapped {
        self_.replace_with_inner(RStringInner::from_mapped_utf8(&new_str, enc));
    } else {
        self_.replace_string(new_str);
    }
    Ok(self_)
}

///
/// ### String#unpack
///
/// - unpack(template) -> Array
/// - unpack(template, offset: integer) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/unpack.html]
#[monoruby_builtin]
fn unpack(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let offset = unpack_offset(vm, globals, lfp, self_.as_rstring_inner().len())?;
    let template = lfp.arg(0).coerce_to_rstring(vm, globals)?;
    let template = template.to_str()?;
    // The whole string goes in, with `offset` as the starting position:
    // `@n` seeks to an absolute byte position (before the offset too)
    // and `X` backs up into the bytes ahead of it, as in CRuby.
    // Only `'p'` / `'P'` read the pointed-to objects `pack` hung on the
    // string; every other template skips the ivar table walk.
    let associated = if template.bytes().any(|b| b == b'p' || b == b'P') {
        globals.store.get_ivar(self_, rvalue::associated_ivar())
    } else {
        None
    };
    rvalue::unpack(
        self_.as_rstring_inner().as_bytes(),
        &template,
        false,
        offset,
        associated,
    )
}

///
/// ### String#unpack1
///
/// - unpack1(format) -> object
/// - unpack1(format, offset: integer) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/unpack1.html]
#[monoruby_builtin]
fn unpack1(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let offset = unpack_offset(vm, globals, lfp, self_.as_rstring_inner().len())?;
    let template = lfp.arg(0).coerce_to_rstring(vm, globals)?;
    let template = template.to_str()?;
    // Only `'p'` / `'P'` read the pointed-to objects `pack` hung on the
    // string; every other template skips the ivar table walk.
    let associated = if template.bytes().any(|b| b == b'p' || b == b'P') {
        globals.store.get_ivar(self_, rvalue::associated_ivar())
    } else {
        None
    };
    rvalue::unpack(
        self_.as_rstring_inner().as_bytes(),
        &template,
        true,
        offset,
        associated,
    )
}

fn unpack_offset(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, len: usize) -> Result<usize> {
    match lfp.try_arg(1) {
        Some(v) => {
            let offset = v.num2long(vm, globals)?;
            if offset < 0 {
                Err(MonorubyErr::argumenterr("offset can't be negative"))
            } else if offset as usize > len {
                Err(MonorubyErr::argumenterr("offset outside of string"))
            } else {
                Ok(offset as usize)
            }
        }
        None => Ok(0),
    }
}

///
/// ### String#dump
///
/// - dump -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/dump.html]
#[monoruby_builtin]
fn dump(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    // A non-ASCII-compatible encoding cannot be recovered from the
    // escaped bytes alone, so CRuby appends the call that restores it
    // and the dumped form carries UTF-8 instead of the receiver's.
    let dumped = if inner.encoding().is_ascii_compatible() {
        format!(r#""{}""#, inner.dump())
    } else {
        format!(
            r#""{}".dup.force_encoding("{}")"#,
            inner.dump(),
            inner.encoding().name()
        )
    };
    // CRuby keeps the receiver's encoding on the (all-ASCII) dumped
    // form for ASCII-compatible encodings; the form that carries the
    // `force_encoding` call is BINARY (`rb_str_dump` gives it
    // `rb_ascii8bit_encoding`), not UTF-8.
    let enc = if inner.encoding().is_ascii_compatible() {
        inner.encoding()
    } else {
        Encoding::Ascii8
    };
    Ok(Value::string_from_inner(
        RStringInner::from_encoding_scanned(dumped.as_bytes(), enc),
    ))
}

///
/// ### String#undump
///
/// - undump -> String
///
/// Reverses `String#dump`. The receiver must be a literal-quoted dump
/// string (`"..."`), with `dump`'s standard escapes (`\n`, `\t`,
/// `\xNN`, `\u{...}`, `\#@`, etc.). Anything else raises a
/// `RuntimeError`, matching CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/undump.html]
#[monoruby_builtin]
fn undump(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let s = self_.expect_str(globals)?;
    let self_enc = self_.as_rstring_inner().encoding();
    if !self_enc.is_ascii_compatible() {
        return Err(MonorubyErr::encoding_compatibility_error_with_store(
            &globals.store,
            format!("ASCII incompatible encoding: {}", self_enc.name()),
        ));
    }
    let (bytes, enc) = parse_undump(s)?;
    // The dumped form is always ASCII-compatible and we tag the result
    // as UTF-8 unless it carried a `force_encoding` suffix.
    // `from_encoding_scanned` classifies the bytes once at construction
    // so subsequent cr queries are O(1); skipping the eager scan would
    // force every later operation to re-walk the buffer through
    // `Encoding::classify`.
    Ok(Value::string_from_inner(
        RStringInner::from_encoding_scanned(&bytes, enc.unwrap_or(self_enc)),
    ))
}

///
/// ### String#scrub
///
/// - scrub -> String
/// - scrub(repl) -> String
/// - scrub {|bad| ... } -> String
///
/// Returns a copy of `self` with each invalid byte sequence replaced
/// by `repl` (default `"\u{FFFD}"` for Unicode-aware encodings, `"?"`
/// for ASCII-only encodings). If a block is given, it is yielded
/// the offending bytes (as a String tagged with `self`'s encoding)
/// and the block's return value is used as the replacement.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/scrub.html]
#[monoruby_builtin]
fn scrub(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    scrub_one_way_only(lfp)?;
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    // CRuby looks at the replacement only when it is about to use
    // one, so a receiver with nothing to scrub takes an argument it
    // would otherwise refuse — not merely one whose encoding does not
    // fit (#1599), but one that is not a String at all. `scrub!`
    // already returns here for the same reason.
    if inner.is_valid_encoding() {
        return Ok(Value::string_from_inner(inner.clone()));
    }
    let scrubbed = if let Some(bh) = lfp.block() {
        scrub_inner_with_block(vm, globals, self_, bh)?
    } else {
        let repl = scrub_replacement(vm, globals, lfp, inner.encoding())?;
        inner.scrub(&repl)?
    };
    Ok(Value::string_from_inner(scrubbed))
}

///
/// ### String#scrub!
///
/// - scrub! -> self
/// - scrub!(repl) -> self
/// - scrub! {|bad| ... } -> self
///
/// In-place variant of `String#scrub`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/scrub=21.html]
#[monoruby_builtin]
fn scrub_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    scrub_one_way_only(lfp)?;
    let mut self_ = lfp.self_val();
    if self_.as_rstring_inner().is_valid_encoding() {
        // Already valid: `scrub!` makes no change and (matching CRuby)
        // does not raise even on a frozen receiver.
        return Ok(self_);
    }
    let scrubbed = if let Some(bh) = lfp.block() {
        scrub_inner_with_block(vm, globals, self_, bh)?
    } else {
        let inner = self_.as_rstring_inner();
        let repl = scrub_replacement(vm, globals, lfp, inner.encoding())?;
        inner.scrub(&repl)?
    };
    // The receiver is being modified, so it must not be frozen. CRuby
    // checks this only when an actual replacement occurs (it raises
    // FrozenError after running the block, not before).
    self_.ensure_not_frozen(&globals.store)?;
    *self_.as_rstring_inner_mut() = scrubbed;
    Ok(self_)
}

/// A replacement and a block name the same thing two ways, and CRuby
/// refuses the call rather than pick one — before it looks at the
/// receiver, so a valid one raises just the same, and before it looks
/// at the argument, so `123` is refused for being given rather than
/// for not being a String. `nil` counts as no replacement (#1604).
fn scrub_one_way_only(lfp: Lfp) -> Result<()> {
    if lfp.block().is_some() && lfp.try_arg(0).is_some_and(|arg| !arg.is_nil()) {
        return Err(MonorubyErr::argumenterr("both of block and replacement given"));
    }
    Ok(())
}

fn scrub_replacement(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    self_enc: Encoding,
) -> Result<RStringInner> {
    if let Some(arg) = lfp.try_arg(0) {
        if arg.is_nil() {
            return Ok(default_scrub_replacement(self_enc));
        }
        // Any String will do — a replacement written in the
        // receiver's own encoding is exactly what CRuby accepts, and
        // asking for UTF-8 here refused it (#1599) — and anything that
        // converts to one by `to_str` (`str_compat_and_valid`'s
        // `StringValue`, #2442).
        let r_inner = arg.coerce_to_rstring(vm, globals)?;
        let r_enc = r_inner.encoding();
        if !r_inner.is_valid_encoding() {
            return Err(MonorubyErr::argumenterr(
                "replacement must be a valid byte sequence",
            ));
        }
        // An all-ASCII replacement is compatible with any
        // ASCII-compatible target encoding (CRuby allows
        // `s.scrub("?")` regardless of `s`'s encoding).
        let repl_ascii_only = r_inner.as_bytes().is_ascii();
        // `rb_enc_check`'s rule, and only that: the same encoding, or
        // a replacement with nothing above 0x7F. A US-ASCII receiver
        // does *not* take a non-ASCII UTF-8 replacement, though both
        // spell ASCII the same way (#1599).
        let compatible =
            r_enc == self_enc || (repl_ascii_only && self_enc.is_ascii_compatible());
        if !compatible {
            // `Encoding::CompatibilityError`, which is what
            // `rb_enc_check` raises — not an ArgumentError (#1599).
            return Err(MonorubyErr::incompatible_encoding(
                &globals.store,
                self_enc,
                r_enc,
            ));
        }
        Ok(RStringInner::from_encoding(r_inner.as_bytes(), self_enc))
    } else {
        Ok(default_scrub_replacement(self_enc))
    }
}

fn default_scrub_replacement(enc: Encoding) -> RStringInner {
    match enc {
        Encoding::UTF8 => RStringInner::from_encoding("\u{FFFD}".as_bytes(), Encoding::UTF8),
        Encoding::Utf16Le | Encoding::Utf16Be | Encoding::Utf32Le | Encoding::Utf32Be => {
            RStringInner::from_encoding(&crate::value::transcode::encode_utf16_32("\u{FFFD}", enc), enc)
        }
        _ => RStringInner::from_encoding(b"?", enc),
    }
}

/// What a `scrub` block answered, checked the way `rb_enc_check`
/// checks it against the receiver: a String in the receiver's encoding,
/// or an all-ASCII one where the receiver's encoding is ASCII-compatible.
fn scrub_block_result(globals: &Globals, result: Value, enc: Encoding) -> Result<Vec<u8>> {
    let inner = result
        .is_rstring_inner()
        .ok_or_else(|| MonorubyErr::typeerr("scrub block must return a String"))?;
    if inner.encoding() != enc && !(enc.is_ascii_compatible() && inner.as_bytes().is_ascii()) {
        return Err(MonorubyErr::incompatible_encoding(
            &globals.store,
            enc,
            inner.encoding(),
        ));
    }
    Ok(inner.as_bytes().to_vec())
}

/// Block-form scrub. For each "maximal subpart" of an ill-formed
/// sequence, yield the offending bytes (as a String in self's
/// encoding) to the block and use the block's return value as the
/// replacement. The block's return value must be a String; CRuby
/// raises `Encoding::CompatibilityError` if the result's encoding
/// can't merge with `self`'s.
///
/// The block may change `recv` — even free the buffer it had — so the
/// walk runs over a copy of the bytes taken before the first yield,
/// and after each yield the receiver is checked as CRuby's
/// `enc_str_scrub` checks it (`str_mod_check`, with the snapshot of
/// ruby/ruby#20626): any change to it is `RuntimeError: string
/// modified`, raised before the block's answer is looked at.
fn scrub_inner_with_block(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    bh: BlockHandler,
) -> Result<RStringInner> {
    vm.with_temp_scope(|vm| scrub_walk_with_block(vm, globals, recv, bh))
}

fn scrub_walk_with_block(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    bh: BlockHandler,
) -> Result<RStringInner> {
    let (bytes, enc) = {
        let inner = recv.as_rstring_inner();
        if inner.is_valid_encoding() {
            // Same cr-preservation rationale as `scrub_inner` above.
            return Ok(inner.clone());
        }
        (inner.as_bytes().to_vec(), inner.encoding())
    };
    let bytes = &bytes[..];
    let snap = take_str_snapshot(vm, recv);
    let mut out: Vec<u8> = Vec::with_capacity(bytes.len());
    let data = vm.get_block_data(globals, bh)?;
    let replace = |vm: &mut Executor, globals: &mut Globals, bad: &[u8], out: &mut Vec<u8>| {
        let bad_arg = Value::string_from_inner(RStringInner::from_encoding(bad, enc));
        let result = vm.invoke_block(globals, &data, &[bad_arg])?;
        snap.check(recv)?;
        out.extend_from_slice(&scrub_block_result(globals, result, enc)?);
        Ok::<(), MonorubyErr>(())
    };
    match enc {
        Encoding::Utf8(_) => {
            let mut i = 0;
            while i < bytes.len() {
                match std::str::from_utf8(&bytes[i..]) {
                    Ok(rest) => {
                        out.extend_from_slice(rest.as_bytes());
                        break;
                    }
                    Err(e) => {
                        let valid_up_to = e.valid_up_to();
                        if valid_up_to > 0 {
                            out.extend_from_slice(&bytes[i..i + valid_up_to]);
                            i += valid_up_to;
                        }
                        let bad_len = e.error_len().unwrap_or(bytes.len() - i);
                        replace(vm, globals, &bytes[i..i + bad_len], &mut out)?;
                        i += bad_len;
                    }
                }
            }
        }
        Encoding::UsAscii => {
            for (idx, &b) in bytes.iter().enumerate() {
                if b < 0x80 {
                    out.push(b);
                } else {
                    replace(vm, globals, &bytes[idx..idx + 1], &mut out)?;
                }
            }
        }
        // UTF-16 / UTF-32: unit by unit, as the argument form replaces.
        _ if enc.unit_width() > 1 => {
            let w = enc.unit_width();
            let mut i = 0;
            while i < bytes.len() {
                match crate::value::rvalue::unicode_unit_precise_len(bytes, i, enc) {
                    crate::value::PreciseLen::Char(n) => {
                        out.extend_from_slice(&bytes[i..i + n]);
                        i += n;
                    }
                    _ => {
                        let n = w.min(bytes.len() - i);
                        replace(vm, globals, &bytes[i..i + n], &mut out)?;
                        i += n;
                    }
                }
            }
        }
        // EUC-JP / Shift_JIS / Emacs-Mule: the block sees the same
        // ill-formed subparts the argument form replaces — a *run*,
        // not one byte each, so a truncated EUC-JP tail is yielded
        // once with both its bytes.
        _ if mbc_walker(enc).is_some() => {
            let (max_len, precise) = mbc_walker(enc).unwrap();
            walk_mbc(bytes, max_len, precise, |piece| {
                match piece {
                    MbcPiece::Char(c) => out.extend_from_slice(c),
                    MbcPiece::Bad(bad) => replace(vm, globals, bad, &mut out)?,
                }
                Ok(())
            })?;
        }
        _ => out.extend_from_slice(bytes),
    }
    // Same eagerness rationale as `scrub_inner` — block-driven
    // replacements produce a final buffer that's expected to satisfy
    // `enc`, so we cache the cr now.
    Ok(RStringInner::from_encoding_scanned(&out, enc))
}

/// Parser for the dump-quoted format. Errors are returned as
/// `RuntimeError` with messages that match CRuby's variants, so the
/// spec's `raise_error(RuntimeError, /.../)` matches the right kind.
fn parse_undump(s: &str) -> Result<(Vec<u8>, Option<Encoding>)> {
    let bytes = s.as_bytes();
    let invalid = || MonorubyErr::runtimeerr("invalid dumped string");
    let bad_form = || {
        MonorubyErr::runtimeerr(
            r#"invalid dumped string; not wrapped with '"' nor '"...".force_encoding("...")' form"#,
        )
    };
    let unterminated = || MonorubyErr::runtimeerr("unterminated dumped string");
    let bad_hex = || MonorubyErr::runtimeerr("invalid hex escape");
    let bad_unicode = || MonorubyErr::runtimeerr("invalid Unicode escape");
    let null_byte = || MonorubyErr::runtimeerr("string contains null byte");
    let non_ascii = || MonorubyErr::runtimeerr("non-ASCII character detected");
    if bytes.is_empty() || bytes[0] != b'"' {
        return Err(bad_form());
    }
    // Find the quote that closes the literal, honouring escapes, and
    // read whatever follows as `dump`'s encoding-restoring suffix.
    let mut i = 1usize;
    let close = loop {
        match bytes.get(i) {
            None => return Err(unterminated()),
            Some(b'\\') => i += 2,
            Some(b'"') => break i,
            Some(_) => i += 1,
        }
    };
    let enc =
        match &s[close + 1..] {
            "" => None,
            rest => {
                let rest = rest.strip_prefix(".dup").unwrap_or(rest);
                let name = rest
                    .strip_prefix(r#".force_encoding(""#)
                    .and_then(|r| r.strip_suffix(r#"")"#))
                    .ok_or_else(bad_form)?;
                if name.contains('"') {
                    return Err(bad_form());
                }
                Some(Encoding::try_from_str(name).map_err(|_| {
                    MonorubyErr::runtimeerr("dumped string has unknown encoding name")
                })?)
            }
        };
    let inner = &bytes[1..close];
    let mut out: Vec<u8> = Vec::with_capacity(inner.len());
    let mut i = 0usize;
    while i < inner.len() {
        let b = inner[i];
        if b == 0 {
            return Err(null_byte());
        }
        if b >= 0x80 {
            return Err(non_ascii());
        }
        if b == b'"' {
            // Unescaped `"` inside the body terminates a literal —
            // anything after it is invalid.
            return Err(invalid());
        }
        if b != b'\\' {
            out.push(b);
            i += 1;
            continue;
        }
        // Past here `b == '\\'`. We need at least one more char.
        i += 1;
        if i >= inner.len() {
            return Err(invalid());
        }
        let esc = inner[i];
        i += 1;
        match esc {
            b'a' => out.push(0x07),
            b'b' => out.push(0x08),
            b't' => out.push(b'\t'),
            b'n' => out.push(b'\n'),
            b'v' => out.push(0x0b),
            b'f' => out.push(0x0c),
            b'r' => out.push(b'\r'),
            b'e' => out.push(0x1b),
            b's' => out.push(b' '),
            b'"' => out.push(b'"'),
            b'\\' => out.push(b'\\'),
            b'#' => out.push(b'#'),
            b'x' => {
                // Exactly two hex digits in dump output. Push the raw
                // byte (this can produce non-UTF-8 bytes intentionally,
                // matching CRuby's `"\xNN".dump.undump` round-trip).
                if i + 2 > inner.len() {
                    return Err(bad_hex());
                }
                let hi = hex_digit(inner[i]).ok_or_else(bad_hex)?;
                let lo = hex_digit(inner[i + 1]).ok_or_else(bad_hex)?;
                out.push((hi * 16 + lo) as u8);
                i += 2;
            }
            b'u' => {
                if i < inner.len() && inner[i] == b'{' {
                    // `\u{XXXX}` form, possibly multiple codepoints.
                    i += 1;
                    let end = inner[i..]
                        .iter()
                        .position(|&c| c == b'}')
                        .map(|p| i + p)
                        .ok_or_else(bad_unicode)?;
                    for part in inner[i..end].split(|&c| c == b' ') {
                        if part.is_empty() {
                            continue;
                        }
                        let cp = parse_hex_str(part).ok_or_else(bad_unicode)?;
                        let ch = char::from_u32(cp).ok_or_else(bad_unicode)?;
                        let mut buf = [0u8; 4];
                        out.extend_from_slice(ch.encode_utf8(&mut buf).as_bytes());
                    }
                    i = end + 1;
                } else {
                    // `\uXXXX` (exactly four hex digits).
                    if i + 4 > inner.len() {
                        return Err(bad_unicode());
                    }
                    let cp = parse_hex_str(&inner[i..i + 4]).ok_or_else(bad_unicode)?;
                    let ch = char::from_u32(cp).ok_or_else(bad_unicode)?;
                    let mut buf = [0u8; 4];
                    out.extend_from_slice(ch.encode_utf8(&mut buf).as_bytes());
                    i += 4;
                }
            }
            _ => return Err(invalid()),
        }
    }
    Ok((out, enc))
}

fn hex_digit(b: u8) -> Option<u32> {
    match b {
        b'0'..=b'9' => Some((b - b'0') as u32),
        b'a'..=b'f' => Some((b - b'a' + 10) as u32),
        b'A'..=b'F' => Some((b - b'A' + 10) as u32),
        _ => None,
    }
}

fn parse_hex_str(bytes: &[u8]) -> Option<u32> {
    if bytes.is_empty() {
        return None;
    }
    let mut acc: u32 = 0;
    for &b in bytes {
        let d = hex_digit(b)?;
        acc = acc.checked_mul(16)?.checked_add(d)?;
    }
    Some(acc)
}

/// The form of a normalization: one of the four Symbols, and nothing
/// else — `unicode_normalize.rb` compares with `when :nfc`, so a String
/// naming a form is as invalid as `nil` is, and the message interpolates
/// whatever was given.
fn normalize_form(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<&'static str> {
    let Some(form) = lfp.try_arg(0) else {
        return Ok("nfc");
    };
    if let Some(sym) = form.try_symbol() {
        match sym.get_name().as_str() {
            "nfc" => return Ok("nfc"),
            "nfd" => return Ok("nfd"),
            "nfkc" => return Ok("nfkc"),
            "nfkd" => return Ok("nfkd"),
            _ => {}
        }
    }
    let shown = vm.obj_as_string(globals, form)?;
    Err(MonorubyErr::argumenterr(format!(
        "Invalid normalization form {}.",
        String::from_utf8_lossy(shown.as_rstring_inner().as_bytes())
    )))
}

/// The encodings Unicode normalization applies to (CRuby's
/// `rb_str_unicode_normalize` accepts UTF-8, US-ASCII and the UTF-16 /
/// UTF-32 forms). Anything else is refused whatever the content — an
/// ASCII-only EUC-JP string too.
/// The receiver's characters as UTF-8 text for the normalizer: read
/// as they are for a UTF-8 / US-ASCII receiver, transcoded for a
/// UTF-16 / UTF-32 one (so an ill-formed unit is the transcoder's
/// `InvalidByteSequenceError`, as in CRuby's `unicode_normalize.rb`).
fn normalizable_text(globals: &Globals, inner: &RStringInner) -> Result<String> {
    let enc = inner.encoding();
    if enc != Encoding::UTF8 {
        let utf8 = crate::value::transcode_bytes_with_opts(
            inner.as_bytes(),
            enc,
            Encoding::UTF8,
            &crate::value::transcode::TranscodeOpts::default(),
            &globals.store,
        )?;
        return Ok(String::from_utf8(utf8).unwrap_or_default());
    }
    Ok(inner.check_utf8()?.to_string())
}

fn normalize_text(s: &str, form: &str) -> String {
    use unicode_normalization::UnicodeNormalization;
    match form {
        "nfc" => s.nfc().collect(),
        "nfd" => s.nfd().collect(),
        "nfkc" => s.nfkc().collect(),
        "nfkd" => s.nfkd().collect(),
        _ => unreachable!(),
    }
}

/// The normalized text back in the receiver's encoding.
fn normalized_bytes(globals: &Globals, s: &str, enc: Encoding) -> Vec<u8> {
    if enc == Encoding::UTF8 {
        return s.as_bytes().to_vec();
    }
    // Well-formed Unicode text goes back into any Unicode encoding.
    crate::value::transcode_bytes_with_opts(
        s.as_bytes(),
        Encoding::UTF8,
        enc,
        &crate::value::transcode::TranscodeOpts::default(),
        &globals.store,
    )
    .unwrap_or_else(|_| s.as_bytes().to_vec())
}

fn ensure_unicode_normalizable(globals: &Globals, enc: Encoding) -> Result<()> {
    // `Encoding::UTF8`, not `Utf8(_)`: the family's other members
    // are encodings of their own to CRuby, and it refuses them here
    // like any other (#1562).
    // `unicode_normalize.rb`'s UNICODE_ENCODINGS, GB18030 included.
    if matches!(
        enc,
        Encoding::UTF8
            | Encoding::UsAscii
            | Encoding::Utf16Le
            | Encoding::Utf16Be
            | Encoding::Utf32Le
            | Encoding::Utf32Be
    ) || enc.name() == "GB18030"
    {
        return Ok(());
    }
    Err(MonorubyErr::encoding_compatibility_error_with_store(
        &globals.store,
        format!("Unicode Normalization not appropriate for {}", enc.name()),
    ))
}

/// ### String#unicode_normalize
/// - unicode_normalize(form = :nfc) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/unicode_normalize.html]
#[monoruby_builtin]
fn unicode_normalize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let enc = lfp.self_val().as_rstring_inner().encoding();
    ensure_unicode_normalizable(globals, enc)?;
    // `unicode_normalize.rb` hands a US-ASCII string back as it is,
    // broken bytes and all, without a look at the form.
    if enc == Encoding::UsAscii {
        return Ok(Value::string_from_inner(
            lfp.self_val().as_rstring_inner().clone(),
        ));
    }
    let s = normalizable_text(globals, &lfp.self_val().as_rstring_inner())?;
    let form = normalize_form(vm, globals, lfp)?;
    let result = normalize_text(&s, form);
    Ok(Value::string_from_inner(
        RStringInner::from_encoding_scanned(&normalized_bytes(globals, &result, enc), enc),
    ))
}

/// ### String#unicode_normalized?
/// - unicode_normalized?(form = :nfc) -> bool
///
/// Returns whether `self` is already in the requested Unicode
/// normalization form. ASCII-only strings (which are unaffected by NFC/
/// NFD/NFKC/NFKD) short-circuit to `true`. Strings whose encoding is
/// not Unicode and which contain non-ASCII bytes raise
/// `Encoding::CompatibilityError`, matching CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/unicode_normalized=3f.html]
#[monoruby_builtin]
fn unicode_normalized_p(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let enc = inner.encoding();
    ensure_unicode_normalizable(globals, enc)?;
    // All-ASCII text is normalized in every form — but only bytes of an
    // ASCII-compatible encoding say that: UTF-16 `"e\u0301"` is four
    // bytes under 0x80.
    if enc == Encoding::UsAscii {
        return Ok(Value::bool(true));
    }
    if enc.is_ascii_compatible() && inner.as_bytes().is_ascii() {
        // Verify the form is valid even when we shortcut.
        let _ = normalize_form(vm, globals, lfp)?;
        return Ok(Value::bool(true));
    }
    let s = normalizable_text(globals, &inner)?;
    let form = normalize_form(vm, globals, lfp)?;
    Ok(Value::bool(normalize_text(&s, form) == s))
}

/// ### String#unicode_normalize!
/// - unicode_normalize!(form = :nfc) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/unicode_normalize=21.html]
#[monoruby_builtin]
fn unicode_normalize_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let enc = lfp.self_val().as_rstring_inner().encoding();
    ensure_unicode_normalizable(globals, enc)?;
    if enc == Encoding::UsAscii {
        return Ok(lfp.self_val());
    }
    let s = normalizable_text(globals, &lfp.self_val().as_rstring_inner())?;
    let form = normalize_form(vm, globals, lfp)?;
    let result = normalize_text(&s, form);
    let old_len = lfp.self_val().as_rstring_inner().len();
    // The output is well-formed by construction, so a pre-classified
    // buffer lets the splice land in the Valid / SevenBit fast path
    // without re-classifying afterwards.
    let repl = RStringInner::from_encoding_scanned(&normalized_bytes(globals, &result, enc), enc);
    lfp.self_val()
        .as_rstring_inner_mut()
        .bytesplice_with(0, old_len, &repl, &globals.store)?;
    Ok(lfp.self_val())
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// Compile-time String folds riding `LinkMode::C` literals: `case`
    /// `when` string clauses (now emitted frozen, like Hash-literal
    /// keys) and `==`/`!=` against frozen literals / constants go
    /// through the frame-free leaf or fold outright; `length`/`size`,
    /// `bytesize`, `empty?` and `to_sym` on constant receivers fold to
    /// constants. Pins the encoding edge (same bytes, incompatible
    /// encoding → unequal) and a String-subclass receiver.
    #[test]
    fn string_literal_folds() {
        run_test_with_prelude(
            r#"
        acc = []
        strs = ["GET", "POST", "PUT", "zzz"]
        40.times do |i|
          m = strs[i % 4]
          acc << case m
                 when "GET" then 1
                 when "POST" then 2
                 when "PUT" then 3
                 else 0
                 end
          acc << (m == "GET".freeze) << ("POST".freeze == m) << (m != KEYC)
        end
        b = "xy".dup.force_encoding("ASCII-8BIT")
        u = "αβ".dup.force_encoding("ASCII-8BIT")
        40.times do
          acc << ("xy".freeze == b) << ("αβ".freeze == u)
          acc << (MS == MS2) << (MS == "GET".freeze)
        end
        acc << "hello".freeze.size << "αβγ".freeze.length << "αβγ".freeze.bytesize
        acc << "".freeze.empty? << "x".freeze.empty?
        acc << "foo_bar".freeze.to_sym << "a".freeze.intern
        acc << ("a".freeze == "a".freeze) << ("a".freeze == "b".freeze) << ("a".freeze != "b".freeze)
        acc
        "#,
            r#"
        KEYC = "PUT"
        class MyS < String; end
        MS = MyS.new("GET")
        MS2 = MyS.new("GET")
        "#,
        );
    }

    #[test]
    fn utf16_32_inspect_writes_a_unit_that_is_no_character_as_its_bytes() {
        // `rb_str_inspect`: where no character starts, `mbminlen` bytes
        // (or what is left) go out as `\xHH`; a UTF-32 unit is a
        // character when it is negative as a signed value, or a scalar
        // value that is not a surrogate. `dump` carries BINARY where it
        // appends the `force_encoding` call.
        run_test_once(
            r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            u = [e("a\x00b", "UTF-16LE"), e("\x00\xD8a\x00", "UTF-16LE"), e("\x00\xD8", "UTF-16LE"),
                 e("\x00\xDC", "UTF-16LE"), e("\xDC\x00\xD8\x00", "UTF-16BE"), e("\xD8\x00\xDC\x00", "UTF-16BE"),
                 e("a", "UTF-16LE"), e("#\x00\x00\xD8$\x00", "UTF-16LE"), e("\x00#\x00{", "UTF-16BE"),
                 e("\x00\x11\x00\x00a", "UTF-32BE"), e("\xFF\xFF\xFF\xFF", "UTF-32LE"), e("\x80\x00\x00\x61", "UTF-32BE"),
                 e("\x7F\x00\x00\x61", "UTF-32BE"), e("\x00\x00\xD8\x00", "UTF-32BE"), e("\x00\x10\xFF\xFF", "UTF-32BE"),
                 e("\x00\x00\x00a\x00\x00", "UTF-32BE"), "ab日\n".encode("UTF-16LE"), "a日".encode("UTF-32BE"),
                 e("abc", "UTF-7"), "日本abc".encode("ISO-2022-JP")]
            u.map { |s| [s.inspect, s.valid_encoding?, s.length, s.dump, s.dump.encoding.to_s, (s.dump.undump == s), (s.codepoints rescue $!.class)] }
            "##,
        );
    }

    #[test]
    fn utf16_32_strings_are_walked_by_code_unit() {
        // strip by unit (NUL and the ASCII whitespace), awk split on
        // ASCII whitespace units, succ stepping the code point, a
        // one-byte default pad that leaves the receiver's code range,
        // `*` re-classifying a broken receiver's repetition, scrub
        // writing U+FFFD in the receiver's units.
        run_test_once(
            r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            r = ->(&b) { begin; v = b.call; v.is_a?(Array) ? v.map { |x| [x.bytes, x.valid_encoding?] } : [v.bytes, v.valid_encoding?]; rescue => x; [x.class, x.message]; end }
            odd = e("a\x00b", "UTF-16LE"); lone = e("\x00\xD8a\x00", "UTF-16LE")
            [r.() { " a \t\0".encode("UTF-16LE").strip }, r.() { e("\x20\x00a\x00\x00\x00", "UTF-16LE").rstrip },
             r.() { "\0a\0".encode("UTF-16LE").lstrip }, r.() { " a ".encode("UTF-32BE").strip }, r.() { "\0 a \0".encode("UTF-32LE").rstrip },
             r.() { odd.lstrip }, r.() { odd.rstrip }, r.() { odd.strip }, r.() { e("\x00\xD8", "UTF-16LE").lstrip },
             r.() { "a b\tc".encode("UTF-16LE").split }, r.() { "a b c".encode("UTF-16LE").split(" ", 2) },
             r.() { " a b ".encode("UTF-16LE").split(" ", -1) }, r.() { "  ".encode("UTF-16LE").split(" ", -1) },
             r.() { "a b".encode("UTF-32BE").split }, r.() { " a b c ".encode("UTF-16BE").split(" ", 2) },
             r.() { odd.split }, r.() { odd.split("b") }, r.() { "a\u00a0b\u3000c\u0000d".encode("UTF-16LE").split },
             ["ab日", "az", "zz", "a9", "\u00FF", "Zz9", "\uFFFF", "\u{10FFFF}", "1\u0663"].map { |s| [s.encode("UTF-16LE").succ.bytes, s.encode("UTF-32BE").succ.bytes] },
             r.() { odd.succ }, r.() { lone.succ }, r.() { e("\x00\xDCa\x00", "UTF-16LE").succ },
             r.() { "ab日".encode("UTF-16BE").ljust(6) }, r.() { "a日".encode("UTF-32BE").rjust(4) }, r.() { odd.ljust(4) }, r.() { odd.ljust(5) },
             r.() { "ab日".encode("UTF-16BE").ljust(6, " ") }, r.() { "ab".ljust(6, "あ") }, r.() { "a\xFF".ljust(4) }, r.() { "aあ".center(5, "xy") },
             r.() { odd * 2 }, r.() { odd * 3 }, r.() { "a\xFF" * 2 },
             r.() { odd.scrub }, r.() { lone.scrub }, r.() { e("\x00\x11\x00\x00", "UTF-32BE").scrub }, r.() { odd.scrub("?") },
             r.() { odd.scrub { |b| "?" } }, r.() { odd.scrub { |b| "?".encode("UTF-16LE") } }, r.() { odd.scrub { |b| b.bytesize.to_s.encode("UTF-16LE") } },
             r.() { odd.codepoints }, r.() { lone.each_codepoint.to_a }, r.() { odd.squeeze }]
            "##,
        );
    }

    #[test]
    fn a_wide_or_dummy_receiver_meets_cruby_s_gates() {
        // `rb_enc_check` between a UTF-16 / dummy receiver and a UTF-8
        // argument, `rb_str_check_dummy_enc` on the case and strip
        // operations, `rb_must_asciicompat` on the numeric parsers,
        // `mustnot_wchar` on crypt, and the converter looked for
        // before the input is read.
        run_test_once(
            r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => err; [err.class, err.message]; end }
            u16 = "ab日".encode("UTF-16LE"); odd = e("a\x00b", "UTF-16LE"); u7 = e("abc", "UTF-7"); iso = "日本abc".encode("ISO-2022-JP")
            [u16, odd, u7, iso].map { |s|
              [x.() { s.start_with?("a") }, x.() { s.end_with?("b") }, x.() { s.delete_prefix("a") }, x.() { s.delete_suffix("b") },
               x.() { s.start_with?(s[0, 1]) }, x.() { s.casecmp?("A") }, x.() { s.casecmp("A") }, x.() { s.casecmp(s) },
               x.() { s.upcase }, x.() { s.downcase(:ascii) }, x.() { s.swapcase }, x.() { s.dup.capitalize! },
               x.() { s.strip }, x.() { s.rstrip }, x.() { s.lstrip.bytes }, x.() { s.dup.strip! },
               x.() { s.to_i }, x.() { s.hex }, x.() { s.oct }, x.() { s.to_r }, x.() { s.to_f }, x.() { Integer(s) }, x.() { Float(s) },
               x.() { s.crypt("ab") }, x.() { "ab".crypt(s) },
               x.() { s.unicode_normalize.bytes }, x.() { s.unicode_normalized? },
               x.() { s.encode("UTF-7") }, x.() { s.encode("BINARY").bytes }, x.() { s.encode(s.encoding).bytes }, x.() { s.encode.bytes }]
            } + [x.() { "12\xFF3".to_i }, x.() { "12\xFF3".to_r }, x.() { "a\xFF".encode("UTF-7") }, x.() { "a\0b".crypt("ab") },
                 x.() { "e\u0301".encode("UTF-16LE").unicode_normalize(:nfc).bytes }, x.() { "\u00e9".encode("UTF-32BE").unicode_normalize(:nfd).bytes },
                 x.() { "e\u0301".encode("UTF-16LE").unicode_normalized? }, x.() { s = "e\u0301".encode("UTF-16LE"); s.unicode_normalize!(:nfc); s.bytes }]
            "##,
        );
    }

    #[test]
    fn a_code_point_is_the_character_s_byte_image_outside_unicode() {
        // `rb_enc_mbc_to_codepoint`: the Unicode encodings decode a
        // scalar, every other multibyte encoding reads the character's
        // bytes big-endian (`あ` in EUC-JP is 0xA4A2, a four-byte
        // GB18030 character is past 2**31), a single-byte one is its
        // byte, and a sequence that is no character raises. `ord` used
        // to answer the lead byte of every non-Unicode character.
        run_test_once(
            r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            x = ->(&b) { begin; b.call; rescue => err; [err.class, err.message]; end }
            ss = [e("\xA4\xA2\x8E\xB1\x8F\xA2\xAFab", "EUC-JP"), e("\x82\xA0\xB1a", "Shift_JIS"), e("\x87\x40", "Windows-31J"),
                  e("\xC7\xD1\xB1\xB9a", "EUC-KR"), e("\x8C\x63", "CP949"), e("\xA4\xA4", "Big5"), e("\x81\x40", "GBK"),
                  e("\x81\x30\x81\x30\xB0\xA1", "GB18030"), e("\x8E\xA2\xA1\xA1\xC4\xA1", "EUC-TW"),
                  e("\x92\xA4\xA2", "stateless-ISO-2022-JP"), e("\x92\xA4\xA2\x9C\xF0\xA1\xA1", "Emacs-Mule"),
                  e("\xED\xA0\xBD\xED\xB8\x80\xE3\x81\x82a", "CESU-8"), e("\xE3\x81\x82", "UTF8-MAC"),
                  "あ\u{1F600}".encode("UTF-16BE"), "あ".encode("UTF-32LE"),
                  e("\x30\x42", "UTF-16"), e("\e$B$\"", "ISO-2022-JP"), e("+MEI-", "UTF-7"), e("a\x80", "US-ASCII"), e("\xE9", "ISO-8859-1"), "\xFF".b,
                  e("\xA4", "EUC-JP"), e("\xFF\xFF\xFF\xFF", "EUC-TW"), e("\x81\x30", "GB18030"), e("\xFF", "UTF-8"), e("\x00\xD8", "UTF-16LE"), e("\x80", "US-ASCII")]
            ss.map { |s| [x.() { s.ord }, x.() { s.codepoints }, x.() { a = []; s.each_codepoint { |c| a << c }; a }, x.() { s.codepoints.pack("U*").bytes }] } +
              [x.() { "".ord }, x.() { e("", "EUC-JP").ord }, x.() { "a\xFF".ord }, x.() { e("a\xFF", "EUC-JP").codepoints }]
            "##,
        );
    }

    #[test]
    fn an_integer_appends_as_the_character_it_names_in_the_receiver_s_encoding() {
        // `rb_str_concat` with an Integer: the code point's own bytes,
        // checked by the encoding's walker (`0x3042` is two ASCII
        // characters in EUC-JP, so it is an invalid code point there),
        // "out of char range" only past the widest sequence the
        // encoding has, and the code range kept as CRuby keeps it.
        run_test_once(
            r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s, v.valid_encoding?, v.ascii_only?] : v; rescue => err; [err.class, err.message]; end }
            r = []
            [["EUC-JP", [0x41, 0xA4A2, 0x8EB1, 0x8FA2AF, 0x80, 0xA4, 0x3042, 0xFF, 0x1000000, 0xFFFFFFFF]],
             ["Shift_JIS", [0x82A0, 0xB1, 0x80, 0x3042, 0x10000]], ["EUC-KR", [0xC7D1, 0xFF, 0x3042, 0x10000]],
             ["GB18030", [0x81308130, 0xB0A1, 0xFF, 0xFFFFFFFF]], ["EUC-TW", [0x8EA2A1A1, 0xC4A1, 0xFFFFFFFF]],
             ["UTF-8", [0x3042, 0xD800, 0x110000, 0xFFFFFFFE, 0xFFFFFFFF]], ["UTF8-MAC", [0x3042]], ["CESU-8", [0x3042, 0x1F600, 0xD800]],
             ["UTF-16LE", [0x3042, 0x10000, 0xD800, 0x110000, 0xFFFFFFFF]], ["UTF-32BE", [0x3042, 0xD800, 0x110000, 0x80000000]],
             ["ISO-2022-JP", [0x41, 0x80, 0x100]], ["UTF-7", [0x41, 0x100]], ["ISO-8859-1", [0xE9, 0x100]], ["KOI8-R", [0xC1, 0x100]],
             ["US-ASCII", [0x41, 0x80, 0x100]], ["BINARY", [0x80, 0x100]]].each do |enc, codes|
              codes.each { |c| r << [enc, c, x.() { s = e("ab", enc); s << c }, x.() { s = e("ab", enc); s.concat(c) }] }
            end
            r << x.() { s = e("\xA4", "EUC-JP"); s << 0xA4A2 } << x.() { s = e("\xA4", "EUC-JP"); s << 0xA2 } << x.() { s = "\xFF".dup; s << 0x3042 }
            r << x.() { s = e("a\x80", "US-ASCII"); s << 0x41 } << x.() { "" << -1 } << x.() { "" << (2**64) } << x.() { "a".freeze << 0x41 }
            r
            "##,
        );
    }

    #[test]
    fn bytesplice_refuses_an_offset_inside_a_character_of_any_encoding() {
        // `str_check_byte_pos` on both ends of the receiver's span and
        // of the source's, in whatever encoding each has: the check
        // used to run for UTF-8 only.
        run_test_once(
            r##"
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => err; [err.class, err.message]; end }
            euc = "あいう".encode("EUC-JP"); sj = "あいう".encode("Shift_JIS"); u16 = "あい\u{1F600}".encode("UTF-16LE"); gb = "丂".encode("GB18030")
            [x.() { s = euc.dup; s.bytesplice(1, 1, "Z") }, x.() { s = euc.dup; s.bytesplice(1, 0, "Z") }, x.() { s = euc.dup; s.bytesplice(0, 1, "Z") },
             x.() { s = euc.dup; s.bytesplice(0, 2, "Z") }, x.() { s = euc.dup; s.bytesplice(1..2, "Z") }, x.() { s = euc.dup; s.bytesplice(2...4, "Z") },
             x.() { s = euc.dup; s.bytesplice(0, 2, euc, 1, 2) }, x.() { s = euc.dup; s.bytesplice(0, 2, euc, 2, 2) }, x.() { s = euc.dup; s.bytesplice(0..1, euc, 1..2) },
             x.() { s = euc.dup; s.bytesplice(0, 2, euc, 1, 0) }, x.() { s = euc.dup; s.bytesplice(-1, 1, "Z") }, x.() { s = euc.dup; s.bytesplice(6, 0, "Z") },
             x.() { s = "\xA4\xA2\xA4".force_encoding("EUC-JP"); s.bytesplice(1, 1, "Z") }, x.() { s = "\xA4\xA2\xA4".force_encoding("EUC-JP"); s.bytesplice(2, 1, "Z") },
             x.() { s = sj.dup; s.bytesplice(1, 1, "Z") }, x.() { s = sj.dup; s.bytesplice(2, 2, "Z") },
             x.() { s = u16.dup; s.bytesplice(1, 2, "Z".encode("UTF-16LE")) }, x.() { s = u16.dup; s.bytesplice(0, 2, "Z".encode("UTF-16LE")) },
             x.() { s = u16.dup; s.bytesplice(6, 0, "Z".encode("UTF-16LE")) }, x.() { s = u16.dup; s.bytesplice(4, 4, "Z".encode("UTF-16LE")) },
             x.() { s = gb.dup; s.bytesplice(2, 0, "Z") }, x.() { s = gb.dup; s.bytesplice(4, 0, "Z") },
             x.() { s = "a\x80b".force_encoding("US-ASCII"); s.bytesplice(1, 1, "Z") }, x.() { s = "\xFF\xFE".b; s.bytesplice(1, 1, "Z") }]
            "##,
        );
    }

    #[test]
    fn unpack_u_reads_the_original_six_byte_utf8_and_says_what_is_wrong() {
        // `utf8_to_uv`: five- and six-byte forms up to 0x7FFFFFFF and
        // surrogates decode, a lead byte short of its bytes says how
        // many it expected, an overlong form is redundant, and `pack`
        // stops at the six-byte form's ceiling.
        run_test_once(
            r##"
            x = ->(&b) { begin; b.call; rescue => err; [err.class, err.message]; end }
            ["\xE3\x81", "\xE3", "\xE3\x81\x82", "\xC0\x80", "\xE0\x80\x80", "\xF8\x88\x80\x80\x80", "\xFC\x84\x80\x80\x80\x80", "\xFE", "\xFF", "\x80",
             "\xED\xA0\x80", "\xF4\x90\x80\x80", "\xD6\xD0", "\xC3\x28", "a\xE3\x81\x82\xE3\x81", "\xFD\xBF\xBF\xBF\xBF\xBF", ""].map { |b|
              [x.() { b.b.unpack("U*") }, x.() { b.b.unpack("U") }, x.() { b.b.unpack("U2") }, x.() { b.b.unpack("UU") }]
            } + [x.() { "\xA4\xA2".force_encoding("EUC-JP").unpack("U*") }, x.() { "a".encode("UTF-16LE").unpack("U*") }, x.() { "\xE9".force_encoding("ISO-8859-1").unpack("U*") },
                 x.() { [0x3042, 0xD800, 0x110000, 0x7FFFFFFF].pack("U*").bytes }, x.() { [0x80000000].pack("U") }, x.() { [-1].pack("U") }]
            "##,
        );
    }

    #[test]
    fn chop_drops_the_last_character_as_rb_enc_prev_char_finds_it() {
        // A run of bytes that starts no character goes with the lead it
        // hangs off (UTF-8), Shift_JIS / EUC-JP take Onigmo's signed
        // `left_adjust_char_head` step, a UTF-16 surrogate pair is one
        // character, and `\r\n` is one too.
        run_test_once(
            r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            u = ["ab\xE3\x81", "ab\x81\x81", "a\xE3", "\xE3\x81", "ab\xFF", "ab\r\n", "a\xE3\x81\r\n", "a\xE3\x81\n", "\x81",
                 "a\xF0\x9F\x8D", "a\u3042\x81", "a\u3042", "", "\n", "\r\n", "a\r"]
            r = u.map { |s| [s.chop.bytes, s.dup.chop!&.bytes] }
            r += ["ab\x80c", "ab\x80"].map { |s| [e(s, "US-ASCII").chop.bytes, e(s, "BINARY").chop.bytes] }
            r += ["a\xA4", "a\xA4\xA2\xA4", "\x8E", "a\x8F\xA2", "a\x8E\xB1", "a\xA4\xA2\r\n"].map { |s| e(s, "EUC-JP").chop.bytes }
            r += ["a\x82", "a\x82b\x80", "ab\x80", "\x82b\x80", "a\x80\x80", "a\x82\xA0", "a\xB1"].map { |s| e(s, "Shift_JIS").chop.bytes }
            r += ["a\u{1F363}", "ab\r\n", "a", "\u3042"].map { |s| [s.encode("UTF-16LE").chop.bytes, s.encode("UTF-32BE").chop.bytes] }
            r += [e("a\x00b", "UTF-16LE").chop.bytes, "中文abc𝄞".encode("GB18030").chop.bytes, "한국어".encode("EUC-KR").chop.bytes]
            r << (begin; "a".freeze.chop!; rescue => x; x.class; end)
            r
            "##,
        );
    }

    #[test]
    fn a_splice_keeps_the_receiver_s_encoding() {
        // `[]=`, `insert`, `slice!` and `<<` an Integer leave a US-ASCII
        // or UTF8-MAC receiver in its own encoding, the way
        // `rb_enc_check` negotiates it; a US-ASCII receiver is extended
        // to BINARY by a high byte only while it is 7-bit.
        run_test_once(
            r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            r = ->(&b) { begin; v = b.call; [v.bytes, v.encoding.to_s, v.valid_encoding?]; rescue => x; [x.class, x.message]; end }
            m = "e\u0301".encode("UTF8-MAC")
            [r.() { s = e("abc", "US-ASCII"); s[1, 0] = "x"; s }, r.() { s = m.dup; s[1, 0] = "x"; s },
             r.() { s = e("abc", "US-ASCII"); s[0] = "z"; s }, r.() { s = e("abc", "US-ASCII"); s[0..1] = "zz"; s },
             r.() { e("abc", "US-ASCII").insert(1, "x") }, r.() { s = e("abc", "US-ASCII"); s.slice!(0) }, r.() { s = e("abc", "US-ASCII"); s.slice!(0); s },
             r.() { s = m.dup; s.slice!(0) }, r.() { s = m.dup; s.slice!(0); s }, r.() { s = e("abc", "US-ASCII"); s[1, 1] = "\u3042"; s },
             r.() { e("abc", "US-ASCII") << 0xff }, r.() { e("ab\x80c", "US-ASCII") << 0xff }, r.() { e("ab\x80c", "US-ASCII") << 0x41 },
             r.() { e("abc", "US-ASCII") << 0x80 }, r.() { e("abc", "US-ASCII") << 0x100 }, r.() { "a\xFF" << 0x41 }, r.() { "a\xFF" << 0x3042 },
             r.() { e("abc", "US-ASCII").dump }, r.() { m.dump }, r.() { "e\u0301\u{1F363}".encode("CESU-8").dump }, r.() { "e\u0301".dump },
             e("ab\x80c", "US-ASCII").codepoints, e("ab\x80c", "BINARY").codepoints, (e("ab\xFFc", "UTF-8").codepoints rescue $!.class),
             r.() { e("ab\x80c", "US-ASCII").unicode_normalize }, e("ab\x80c", "US-ASCII").unicode_normalized?, r.() { e("ab\x80c", "US-ASCII").dup.unicode_normalize! },
             r.() { e("ab\x80c", "BINARY").unicode_normalize }, r.() { "中文abc𝄞".encode("GB18030").unicode_normalize }, "中文abc𝄞".encode("GB18030").unicode_normalized?,
             r.() { "e\u0301".encode("GB18030").unicode_normalize(:nfc) }, r.() { e("\x81", "GB18030").unicode_normalize }]
            "##,
        );
    }

    #[test]
    fn succ_steps_within_onigmos_alpha_table() {
        // Onigmo carries a hand-written ALPHA table per encoding, and
        // it is not the Unicode category of the character the byte
        // stands for: a modifier letter is not ALPHA, and a letter
        // outside the table's own script run is not either. `#succ`
        // steps *within* the class, so deriving it from the category
        // stopped in the wrong place — these are the nineteen bytes,
        // across nine encodings, where it did (#1488).
        run_test_once(
            r#"
              rows = [
                ["Windows-1250", 0x9f], ["Windows-1250", 0xa1],
                ["Windows-1252", 0x88], ["Windows-1254", 0x88],
                ["Windows-1253", 0xb6],
                ["Windows-1255", 0xfa],
                ["Windows-1256", 0xda], ["Windows-1256", 0xf2],
                ["Windows-1258", 0xd6], ["Windows-1258", 0xf6], ["Windows-1258", 0xfd],
                ["KOI8-U", 0xae], ["KOI8-U", 0xbe],
                ["ISO-8859-2", 0xb6], ["ISO-8859-2", 0xb7],
                ["ISO-8859-4", 0xb6], ["ISO-8859-4", 0xb7],
                ["ISO-8859-11", 0xee], ["ISO-8859-11", 0xfb],
              ]
              rows.map { |e, b| [e, b, [b].pack("C").dup.force_encoding(e).succ.bytes] }
            "#,
        );
        // And the whole table, one digest per encoding: every high
        // byte's answer, so a cell that moves anywhere shows up.
        run_test_once(
            r#"
              digest = lambda do |a|
                a.each_with_index.reduce(0) { |acc, (v, i)| (acc * 131 + (v + 2) * (i + 1)) % 1_000_000_007 }
              end
              %w[ISO-8859-1 ISO-8859-2 ISO-8859-3 ISO-8859-4 ISO-8859-5 ISO-8859-6 ISO-8859-7
                 ISO-8859-8 ISO-8859-9 ISO-8859-10 ISO-8859-11 ISO-8859-13 ISO-8859-14
                 ISO-8859-15 ISO-8859-16 Windows-1250 Windows-1251 Windows-1252 Windows-1253
                 Windows-1254 Windows-1255 Windows-1256 Windows-1257 Windows-1258 KOI8-R
                 KOI8-U TIS-620 IBM437 IBM866 macRoman macCyrillic macThai].map do |e|
                flat = (0x80..0xff).flat_map { |b| [b].pack("C").dup.force_encoding(e).succ.bytes }
                [e, flat.size, digest.call(flat)]
              end
            "#,
        );
    }

    #[test]
    fn delete_prefix_is_byte_oriented() {
        run_tests(&[
            // A byte prefix that would cut a character in half deletes
            // nothing, and the result keeps the receiver's encoding.
            r#""\u3042b".delete_prefix("\xE3".dup.force_encoding("UTF-8")).bytes"#,
            r#"begin
                 "\u3042b".delete_prefix("\xE3".dup.force_encoding("BINARY"))
               rescue => e
                 e.class.to_s
               end"#,
            r#""\u3042b".delete_prefix("\u3042")"#,
            r#""\u3042b".delete_prefix("\u3042").encoding.to_s"#,
            r#""hello".delete_prefix("he")"#,
            r#""hello".delete_prefix("xx")"#,
            r#"s = "hello".dup; [s.delete_prefix!("he"), s]"#,
            r#"s = "hello".dup; [s.delete_prefix!("xx"), s]"#,
            r#"s = "\u3042b".dup; [s.delete_prefix!("\xE3".dup.force_encoding("UTF-8")), s]"#,
            // `to_str` is honoured for the argument.
            r#"o = Object.new; def o.to_str = "he"; "hello".delete_prefix(o)"#,
        ]);
    }

    #[test]
    fn chomp_removes_one_separator_in_the_receivers_encoding() {
        run_tests(&[
            // An explicit separator is removed once, not repeatedly.
            r#""abcabc".chomp("abc")"#,
            r#""abcabcabc".chomp("abc")"#,
            r#""abc".chomp("def")"#,
            r#"s = "abcabc".dup; [s.chomp!("abc"), s]"#,
            // The default separator matches as a *character*, so a
            // fixed-width encoding chomps its whole terminator.
            r#""abc\r\n".encode("utf-32be").chomp.bytes"#,
            r#""abc\r\n".encode("utf-16le").chomp.bytes"#,
            r#""abc\n".encode("utf-32be").chomp.bytes"#,
            r#""abc\r\n\r\n".encode("utf-32be").chomp("").bytes"#,
            r#""abc\r\n".chomp"#,
            r#""abc\n\n\n".chomp("")"#,
        ]);
    }

    #[test]
    fn to_f_parses_like_cruby() {
        run_tests(&[
            r#"["\v1.2".to_f, "\f1.2".to_f, "\r1.2".to_f, "\t1.2".to_f, "  1.2".to_f]"#,
            // Every non-printable byte terminates the number, even one
            // that is not valid UTF-8.
            r#"["\0001.2".to_f, "\1771.2".to_f, "\2001.2".b.to_f, "\3771.2".b.to_f]"#,
            r#"["1.e-2".to_f, "1.".to_f, "1.e+0".to_f, "-1.".to_f, ".5".to_f, "1.foo".to_f]"#,
            r#"[Float("1.e-2"), Float("1."), Float(".5")]"#,
            r#"begin; Float("1.5e"); rescue => e; e.class.to_s; end"#,
            r#"begin; "1.2".encode("UTF-16").to_f; rescue => e; [e.class.to_s, e.message]; end"#,
        ]);
    }

    #[test]
    fn force_encoding_accepts_special_names() {
        run_test_once(
            r#"
            begin
              Encoding.default_internal = "US-ASCII"
              a = "abc".dup.force_encoding("internal").encoding.to_s
              Encoding.default_internal = nil
              b = "abc".dup.force_encoding("internal").encoding.to_s
              c = "abc".dup.force_encoding("INTERNAL").encoding.to_s
              d = "abc".dup.force_encoding("locale").encoding == Encoding.find("locale")
              e = "abc".dup.force_encoding("external").encoding == Encoding.default_external
              [a, b, c, d, e]
            ensure
              Encoding.default_internal = nil
            end
            "#,
        );
    }

    #[test]
    fn rindex_finds_overlapping_matches() {
        // The rightmost match *starting* at or before the limit, even
        // when it overlaps a later one.
        run_tests(&[
            r#""blablabla".rindex("blab", 2)"#,
            r#""blablabla".rindex("blab")"#,
            r#""aaaa".rindex("aa", 1)"#,
            r#""aaaa".rindex("aa")"#,
            r#""abab".rindex("abab", 0)"#,
            r#""hello".rindex("l", -1)"#,
            r#""hello".rindex("z")"#,
        ]);
    }

    #[test]
    fn char_enumerators_report_their_size() {
        run_tests(&[
            r#""hello".each_char.size"#,
            r#""\u3042\u3044".each_char.size"#,
            r#""hello".each_codepoint.size"#,
            r#""\u3042\u3044".each_codepoint.size"#,
            r#""hello".each_grapheme_cluster.size"#,
            r#""".each_char.size"#,
        ]);
    }

    #[test]
    fn string_new_capacity() {
        // `capacity:` is an allocation hint with no Ruby-visible state,
        // so what a test can pin down is the argument checking and that
        // a pre-sized buffer still behaves like any other String.
        run_test(
            r#"
            r = []
            r << String.new(capacity: 0)
            r << String.new(capacity: -1)            # negative: ignored, no error
            r << String.new(capacity: 3.7)           # Float truncates
            r << String.new("ab", capacity: 100)     # contents win over the hint
            r << String.new("ab", capacity: 1)       # hint below the length
            o = Object.new
            def o.to_int = 64
            r << String.new(capacity: o)             # implicit #to_int
            s = String.new(capacity: 1024)
            100.times { s << "xy" }
            r << s.size
            r << String.new(capacity: 4096, encoding: "ASCII-8BIT").encoding.to_s
            r
            "#,
        );
    }

    #[test]
    fn string_new_capacity_errors() {
        run_test(
            r#"
            r = []
            begin; String.new(capacity: "x"); rescue TypeError => e; r << e.class; end
            begin; String.new(capacity: Object.new); rescue TypeError => e; r << e.class; end
            begin; String.new(capacity: 2 ** 70); rescue RangeError => e; r << e.message; end
            begin; String.new(capacity: 2 ** 62); rescue NoMemoryError => e; r << e.message; end
            # A frozen receiver raises even for a capacity that asks for
            # nothing \u2014 the check precedes the value.
            begin; "abc".freeze.send(:initialize, capacity: 0); rescue FrozenError => e; r << e.class; end
            begin; "abc".freeze.send(:initialize, capacity: -1); rescue FrozenError => e; r << e.class; end
            r
            "#,
        );
    }

    #[test]
    fn string_new_capacity_nil_is_absent() {
        // `nil` counts as absent for a String subclass and for a direct
        // `send(:initialize, capacity: nil)` (`rb_str_init`'s rule), while
        // `String.new` itself converts whatever it is given
        // (`rb_str_s_new`): nil is a TypeError there, for `encoding:` too
        // (#2240).
        run_test(
            r#"
            x = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
            k = Class.new(String)
            [x.() { String.new(capacity: nil) }, x.() { String.new("a", capacity: nil) },
             x.() { String.new(encoding: nil) }, x.() { String.new(encoding: nil, capacity: nil) },
             x.() { String.allocate.send(:initialize, capacity: nil) },
             x.() { k.new(capacity: nil).class.superclass.to_s }, x.() { k.new(encoding: nil) },
             x.() { k.new("a", encoding: nil, capacity: nil) },
             x.() { "abc".freeze.send(:initialize, capacity: nil) },
             x.() { "abc".send(:initialize, encoding: nil).encoding.to_s },
             x.() { String.new(capacity: 1.5) }, x.() { String.new(capacity: -1) }]
            "#,
        );
    }

    #[test]
    fn index_family_string_pattern_preserves_backref() {
        // String patterns must never touch `$~` (CRuby only sets the
        // backref for Regexp patterns) — issue #721.
        run_tests(&[
            r##"u = "one two"; "seed" =~ /se(ed)/; u.index("two"); [$~[0], $~[1]]"##,
            r##"u = "one two"; "seed" =~ /se(ed)/; u.index("zzz"); $~[0]"##,
            r##"u = "one two"; "seed" =~ /se(ed)/; u.byteindex("two"); $~[0]"##,
            r##"u = "one two"; "seed" =~ /se(ed)/; u.byteindex("zzz"); $~[0]"##,
            r##"u = "one two"; "seed" =~ /se(ed)/; u.byterindex("two"); $~[0]"##,
            r##"u = "one two"; "seed" =~ /se(ed)/; u.byterindex("zzz"); $~[0]"##,
        ]);
        // ... and the byte searches themselves must match CRuby,
        // including overlap, offsets, boundaries, and broken UTF-8.
        run_tests(&[
            r##""ababa".byteindex("aba", 1)"##,
            r##""ababa".byterindex("aba")"##,
            r##""ababa".byterindex("aba", 1)"##,
            r##""abc".byterindex("", 2)"##,
            r##"u = "あいうあいう"; [u.index("い"), u.index("い", 2), u.rindex("い"), u.byteindex("い"), u.byteindex("い", 6), u.byterindex("い"), u.byterindex("い", 6)]"##,
            r##"s = ("ab\xFFcd").dup.force_encoding("UTF-8"); [s.index("c"), s.rindex("c"), s.byteindex("c", 3), s.byterindex("c")]"##,
            r##"begin; "あいう".byteindex("い", 1); rescue IndexError; :boundary; end"##,
            r##"begin; "あいう".byterindex("あ", 1); rescue IndexError; :boundary; end"##,
            r##"sj = "soft".encode("Shift_JIS"); sj.index("f".dup.force_encoding("Shift_JIS"))"##,
        ]);
    }

    #[test]
    fn index_family_out_of_range_offset_clears_backref() {
        // An offset that cannot be honoured (it wraps past the start, or
        // for the forward methods runs past the end) answers nil before
        // the pattern is ever matched. CRuby drops `$~` on the way out
        // when the pattern is a Regexp, and leaves it alone for a String
        // needle, which never touches the backref at all (issue #721).
        run_tests(&[
            r##""seed" =~ /see(d)/; ["abc".index(/b/, -9), $~.nil?]"##,
            r##""seed" =~ /see(d)/; ["abc".rindex(/b/, -9), $~.nil?]"##,
            r##""seed" =~ /see(d)/; ["abc".byteindex(/b/, -9), $~.nil?]"##,
            r##""seed" =~ /see(d)/; ["abc".byterindex(/b/, -9), $~.nil?]"##,
            r##""seed" =~ /see(d)/; ["abc".index(/b/, 99), $~.nil?]"##,
            r##""seed" =~ /see(d)/; ["abc".byteindex(/b/, 99), $~.nil?]"##,
            // A too-large offset is clamped by the reverse methods, so
            // they match and `$~` is the match.
            r##""seed" =~ /see(d)/; ["abc".rindex(/b/, 99), $~[0]]"##,
            r##""seed" =~ /see(d)/; ["abc".byterindex(/b/, 99), $~[0]]"##,
            // A String needle leaves `$~` as it was.
            r##""seed" =~ /see(d)/; ["abc".rindex("b", -9), $~[0]]"##,
            r##""seed" =~ /see(d)/; ["abc".byteindex("b", -9), $~[0]]"##,
            r##""seed" =~ /see(d)/; ["abc".byterindex("b", -9), $~[0]]"##,
            // An empty receiver has no position -1 to count back to.
            r##"["".rindex(/\G/, -1), "".rindex("", -1), "".byterindex(/\G/, -1)]"##,
            r##"["".rindex(/\G/), "".rindex(""), "".rindex(/\G/, 0)]"##,
            r##"["a".rindex(/\G/, -1), "a".rindex("", -1), "a".rindex("a", -1)]"##,
        ]);
    }

    #[test]
    fn rindex_and_byterindex_honour_begin_position_anchor() {
        // `\G` in a reverse search anchors at the offset the caller
        // passed — the search start — not at the start of the match, so
        // the match may begin before it and end after it. The forward
        // scan probes from every candidate start, and each probe is its
        // own search, so `\G` is pinned across them (issue #1420).
        run_tests(&[
            r##""helloYOU.".rindex(/YOU\G/, 8)"##,
            r##""helloYOU.".byterindex(/YOU\G/, 8)"##,
            r##""abcabc".rindex(/\Gabc/, 3)"##,
            r##""abcabc".byterindex(/\Gabc/, 3)"##,
            r##""abcabc".rindex(/\Gabc/)"##,
            r##""abcabc".byterindex(/\Gabc/)"##,
            r##""abcabc".rindex(/\Gabc/, 0)"##,
            r##""abcabc".rindex(/\Gabc/, 1)"##,
            r##""helloYOUall.".rindex(/YOU.+\G.+/, 9)"##,
            r##""helloYOUall.".byterindex(/YOU.+\G.+/, 9)"##,
            // `$~` is the match that was returned, not the last probe.
            r##"[("abcabc".rindex(/\Gabc/, 3)), $~[0], $~.begin(0)]"##,
            r##"[("abcabc".byterindex(/\Gabc/, 3)), $~[0], $~.begin(0)]"##,
            r##"["helloYOUall.".rindex(/YOU.+\G.+/, 9), $~[0], $~.end(0)]"##,
            r##"["abcabc".rindex(/\Gabc/), $~.nil?]"##,
            // Multibyte: the offset is a character index for `rindex`
            // and a byte index for `byterindex`.
            r##""あいうあいう".rindex(/\Gあ/, 3)"##,
            r##""あいうあいう".byterindex(/\Gあ/, 9)"##,
            r##""あいうあいう".rindex(/\Gあ/, 2)"##,
            // A pattern whose `\G` is unreachable never matches.
            r##""abcabc".rindex(/\Gb/, 3)"##,
            r##""abcabc".rindex(/b\G/, 3)"##,
        ]);
    }

    #[test]
    fn rindex_and_byterindex_set_backref() {
        // The forward-scan rindex implementations probe past the
        // returned match; `$~` must still end up as the match at the
        // returned position (and nil when there is no match).
        run_tests(&[
            r##"u = "one two three two one"; [u.rindex(/two/), $~[0], $~.begin(0)]"##,
            r##"u = "one two three two one"; [u.rindex(/two/, 10), $~[0], $~.begin(0)]"##,
            r##"u = "one two three two one"; [u.rindex(/zzz/), $~.nil?]"##,
            r##"u = "one two three two one"; [u.byterindex(/two/), $~[0], $~.begin(0)]"##,
            r##"u = "one two three two one"; [u.byterindex(/zzz/), $~.nil?]"##,
            r##"u = "abcabc"; [u.rindex(/b/), $~[0], $~.pre_match]"##,
        ]);
    }

    #[test]
    fn string_match_attaches_regexp_to_backref() {
        // `$~` saved by `String#match` must carry the Regexp so
        // named-capture lookup works (used to raise IndexError).
        run_tests(&[
            r##""alpha beta".match(/(?<a>\w+) (?<b>\w+)/); [$~[:a], $~[:b]]"##,
            r##""alpha beta".match(/(?<a>\w+) (?<b>\w+)/); $~.named_captures"##,
            r##""alpha beta".match(/(?<a>\w+)/); $~.regexp.source"##,
            r##""x42y".match(/(?<n>\d+)/) { |m| m[:n] } + $~[:n]"##,
        ]);
    }

    #[test]
    fn string_new_group() {
        run_tests(&[
            r##"String.new"##,
            r##"String.new("Ruby")"##,
            r##"
        module M; end
        class S < String
          def initialize(*); super; self.extend(M); end
        end
        o = S.new("hi")
        [o.class.name, o.is_a?(S), o.is_a?(String), o.is_a?(M), o == "hi"]
        "##,
            // Subclass `new` with no argument (the None inner-build arm).
            r##"
        class S2 < String; end
        s = S2.new
        [s.class.name, s.is_a?(S2), s, s.encoding.name]
        "##,
            r##"String.try_convert("str")"##,
            r##"String.try_convert(/re/)"##,
            r##""文字列".empty?"##,
            r##""".empty?"##,
            r##"a = "We will"; a + " " + "rock you." "##,
        ]);
    }

    #[test]
    fn string_mul() {
        run_tests(&[r##""abcde" * 5"##, r##""機動戦士" * 3"##]);
        run_test_error(r##""機動戦士" * -1"##);
    }

    #[test]
    fn string_shl() {
        run_test(
            r##"
            a = "Ruby"
            a << " on Rails"
            a << 100
            a
        "##,
        );
        /*run_test(
            r##"
            a = "Ruby"
            a << 1024
            a
        "##,
        );*/
    }

    #[test]
    fn string_shl_encoding() {
        run_tests(&[
            // UTF-8 << ASCII-8BIT (ASCII chars only) => keeps UTF-8
            r##"
            s = "hello".encode("UTF-8")
            s << "world".force_encoding("ASCII-8BIT")
            [s, s.encoding == Encoding::UTF_8]
        "##,
            // UTF-8 << ASCII-8BIT (non-ASCII) => downgrades to ASCII-8BIT
            r##"
            s = "hello".encode("UTF-8")
            s << "\x80".force_encoding("ASCII-8BIT")
            s.encoding == Encoding::ASCII_8BIT
        "##,
            // ASCII-8BIT (ASCII only) << UTF-8 (non-ASCII) => upgrades to UTF-8
            r##"
            s = "hello".force_encoding("ASCII-8BIT")
            s << "こんにちは"
            [s, s.encoding == Encoding::UTF_8]
        "##,
        ]);
        // UTF-8 (non-ASCII) << ASCII-8BIT (non-ASCII) => Encoding::CompatibilityError
        run_test_error(
            r##"
            s = "こんにちは"
            s << "\x80".force_encoding("ASCII-8BIT")
        "##,
        );
        run_tests(&[
            // ASCII-8BIT << UTF-8 (ASCII only) => keeps ASCII-8BIT
            r##"
            s = "hello".force_encoding("ASCII-8BIT")
            s << "world".encode("UTF-8")
            [s, s.encoding == Encoding::ASCII_8BIT]
        "##,
            // empty UTF-8 << ASCII-8BIT (ASCII only) => keeps UTF-8
            r##"
            s = "".encode("UTF-8")
            s << "hello".force_encoding("ASCII-8BIT")
            [s, s.encoding == Encoding::UTF_8]
        "##,
            // empty UTF-8 << ASCII-8BIT (non-ASCII) => downgrades to ASCII-8BIT
            r##"
            s = "".encode("UTF-8")
            s << "\x80".force_encoding("ASCII-8BIT")
            s.encoding == Encoding::ASCII_8BIT
        "##,
            // empty ASCII-8BIT << UTF-8 (ASCII only) => keeps ASCII-8BIT
            r##"
            s = "".force_encoding("ASCII-8BIT")
            s << "hello".encode("UTF-8")
            [s, s.encoding == Encoding::ASCII_8BIT]
        "##,
            // empty ASCII-8BIT << UTF-8 (non-ASCII) => upgrades to UTF-8
            r##"
            s = "".force_encoding("ASCII-8BIT")
            s << "こんにちは"
            [s, s.encoding == Encoding::UTF_8]
        "##,
            // Integer argument: UTF-8 string << Unicode codepoint
            r##"
            s = "hello"
            s << 0x3042
            [s, s.encoding == Encoding::UTF_8]
        "##,
            // Integer argument: ASCII-8BIT << 0x80
            r##"
            s = "hello".force_encoding("ASCII-8BIT")
            s << 0x80
            [s.bytes.to_a, s.encoding == Encoding::ASCII_8BIT]
        "##,
            // Integer argument: ASCII char
            r##"
            s = "hello"
            s << 33
            [s, s.encoding == Encoding::UTF_8]
        "##,
        ]);
        // Integer codepoint out of range ⇒ RangeError. Both the
        // negative fixnum and the (always-out-of-range) Bignum forms,
        // for `<<` and the `concat`/`append` aliases that delegate to it.
        run_test_error(r##""a" << -1"##);
        run_test_error(r##""".concat(-200)"##);
        run_test_error(r##""".concat(-(2 ** 64))"##);
        run_test_error(r##""" << (2 ** 70)"##);
        run_test_error(r##""".append(2 ** 80)"##);
    }

    #[test]
    fn string_eq() {
        run_tests(&[
            r##""abcde" == "abcde""##,
            r##""機動戦士GUNDOM" == "機動戦士GUNDOM""##,
            r##""機動戦士GUNDOM" == "機動戦士GUNDAM""##,
            r##""機動戦士GUNDOM" == :abs"##,
            // PR #361: `String#eql?` is now a value-based comparison (alias of
            // `String#==`), not the identity-based fallback from Object.
            r##""abcde".eql?("abcde")"##,
            r##""abcde".eql?("xxxxx")"##,
            // eql? does not coerce; non-String returns false.
            r##""abc".eql?(:abc)"##,
            r##""abc".eql?(nil)"##,
            // Two distinct String objects with the same content.
            r##"a = "x".dup; b = "x".dup; [a.equal?(b), a.eql?(b)]"##,
            // Hash#eql? uses #eql? on values; string values must compare by content.
            r##"{1.0 => "x"}.eql?({1.0 => "x"})"##,
        ]);
    }

    #[test]
    fn string_eq_nil_fold_and_redefinition() {
        // Exercises the JIT constant-fold of `String == nil` / `!= nil`
        // (string_eq_gen / string_ne_gen) and the version-stamped
        // `no_to_str` memo: after `NilClass#to_str` is defined, the
        // reverse-dispatch path must take over.
        run_test_once(
            r##"
        res = []
        s = "abc"
        30.times { res << (s == nil) << (s != nil) << (s == :sym) }
        class NilClass
          def to_str; "abc"; end
          def ==(other); other == "abc"; end
        end
        res << (s == nil)
        res
        "##,
        );
    }

    #[test]
    fn string_eq_nil_fused_branch_fold() {
        // `if a == nil` compiles to a fused compare + CondBr; the inline gen's
        // constant fold must statically resolve that branch (and dead-
        // eliminate the then-block) instead of leaving the CondBr to read
        // a result no code produced. Mirrors the addressable URI#validate
        // shape that originally miscompiled.
        run_test_once(
            r##"
        class VTest
          def initialize; @host = "example.com"; @port = "8080"; end
          def host; @host; end
          def port; @port; end
          def validate
            if self.host == nil
              if self.port != nil
                raise "hostname not supplied"
              end
            end
            :ok
          end
        end
        v = VTest.new
        r = []
        100.times { r << v.validate }
        r.uniq
        "##,
        );
    }

    #[test]
    fn string_neq_to_str_reverse_dispatch() {
        // CRuby has no String#!=: `str != x` is !(str == x) including the
        // to_str reverse dispatch. A rhs defining both to_str and a custom
        // == must flow through that dispatch (and its negation), on the VM
        // tier, the JIT tier, and explicit send.
        run_test_once(
            r##"
        class StrMock
          def to_str; "abc"; end
          def ==(o); o == "abc"; end
        end
        m = StrMock.new
        res = ["abc" != m, "xyz" != m, "abc" == m, "xyz" == m, "abc".send(:!=, m)]
        30.times { res << ("abc" != m) << ("xyz" != m) }
        res
        "##,
        );
    }

    #[test]
    fn string_cmp() {
        run_binop_tests2(
            &[
                "'a'", "'aa'", "'aaa'", "'x'", "'xx'", "'xxx'", "'山田'", "'山川'",
            ],
            &["<=", "<", ">", ">=", "<=>", "==", "!="],
            &[
                "'a'", "'aa'", "'aaa'", "'x'", "'xx'", "'xxx'", "'山田'", "'山川'",
            ],
        );
    }

    #[test]
    fn string_ord() {
        run_tests(&["'ruby'.ord", "'ルビー'.ord"]);
        run_test_error("''.ord");
        run_test(
            r#"
            a = ""
            a << 1
            a << "Ruby"
            a.ord
        "#,
        );
    }

    #[test]
    fn string_index() {
        run_tests(&[
            r##"'bar'[2]"##,
            r##"'bar'[2] == ?r"##,
            r##"'bar'[-1]"##,
            r##"'bar'[3]"##,
            r##"'bar'[-4]"##,
        ]);
        run_test_with_prelude(
            r##"[str0[2,1], str0[2,0], str0[2,100], str0[-1,1], str0[-1,2], str0[3,1], str0[4,1], str0[-4,1]]"##,
            r#"str0 = "bar""#,
        );
        run_tests(&[
            r##""foobar"[/bar/]"##,
            r##""def getcnt(line)"[ /def\s+(\w+)/, 1 ]"##,
            r##"['abcd'[2..1], 'abcd'[2..2], 'abcd'[2..3], 'abcd'[2..4], 'abcd'[2..-1], 'abcd'[3..-1]]"##,
            r##"['abcd'[1..2], 'abcd'[2..2], 'abcd'[3..2], 'abcd'[4..2], 'abcd'[5..2], 'abcd'[-3..2], 'abcd'[-4..2], 'abcd'[-5..2]]"##,
            // Range with start in-bounds but end out-of-bounds returns ""
            r##""symbol"[-2..-10]"##,
            r##""symbol"[2..-10]"##,
            // Range with start out-of-bounds returns nil
            r##""symbol"[10..12]"##,
            r##""symbol"[-10..-12]"##,
        ]);
    }

    #[test]
    fn slice_strip_cow_and_fast_path() {
        // `[]`/slice and the strip family now return zero-copy shared
        // (CoW) substrings; ASCII slicing takes the O(1) byte-offset
        // path. Verify CRuby-identical results, mutation isolation
        // between a shared view and its parent, and the multibyte
        // (non-SevenBit) walk path that must NOT use the fast path.
        run_tests(&[
            // long ASCII slices (shared) — value, length, encoding
            r##"s = "hello world " * 50; [s[100, 200], s[100..299], s[-100..], s[0,3000].length]"##,
            // mutation isolation: parent change must not touch the slice
            r##"s = ("abc" * 200).dup; sub = s[10, 100]; s.setbyte(20, 33); [sub, s.getbyte(20)]"##,
            // strip family on long strings (shared)
            r##"("   " + "x"*300 + "   ").strip"##,
            r##"("  " + "a"*100).lstrip"##,
            r##"("a"*100 + "  ").rstrip"##,
            r##"("line " * 60 + "\n").chomp"##,
            // mutating a shared strip result leaves the source intact
            r##"s = ("   " + "y"*300 + "   ").dup; t = s.strip; t << "Z"; [s.length, t.length]"##,
            // multibyte slice (cr Valid → walk path, NOT byte offsets)
            r##"m = "あいうえお" * 20; [m[10, 5], m[0, 3], m.slice(95..)]"##,
            // empty / boundary
            r##"s = "x" * 100; [s[0,0], s[100,5], s[50..49], s[200]]"##,
        ]);
    }

    #[test]
    fn slice() {
        run_tests(&[
            r##"s = "this is a string"; [s.slice!(2), s]"##,
            r##"s = "this is a string"; [s.slice!(-2), s]"##,
            r##"s = "this is a string"; [s.slice!(-20), s]"##,
            r##"s = "this is a string"; [s.slice!(20), s]"##,
            r##"s = "this is a string"; [s.slice!(3..6), s]"##,
            r##"s = "this is a string"; [s.slice!(3...6), s]"##,
            r##"s = "this is a string"; [s.slice!(-3...6), s]"##,
            r##"s = "this is a string"; [s.slice!(-12...1), s]"##,
            r##"s = "this is a string"; [s.slice!(-12...6), s]"##,
            r##"s = "this is a string"; [s.slice!(-12...50), s]"##,
            r##"s = "this is a string"; [s.slice!(30...50), s]"##,
            r##"s = "this is a string"; [s.slice!(/s.*t/), s]"##,
            r##"s = "this is a string"; [s.slice!(/s/), s]"##,
            r##"s = "this is a string"; [s.slice!(/s/, 2), s]"##,
            r##"s = "this is a string"; [s.slice!(/s/, 5), s]"##,
            r##"s = "this is a string"; [s.slice!(/s/, -1), s]"##,
            r##"s = "this is a string"; [s.slice!(/s/, -10), s]"##,
        ]);
    }

    #[test]
    fn string_format() {
        run_tests2(&[
            r###""-%d-" % 12"###,
            r###""-%4d-" % 12"###,
            r###""-%04d-" % 12"###,
            r###""-%x-" % 12"###,
            r###""-%4x-" % 12"###,
            r###""-%04x-" % 12"###,
            r###""-%X-" % 12"###,
            r###""-%4X-" % 12"###,
            r###""-%04X-" % 12"###,
            r###""-%b-" % 9"###,
            r###""-%6b-" % 9"###,
            r###""-%06b-" % 9"###,
            r###""%40i" % "1257765464656546546546546546546546546""###,
            r###""%40b" % "1257765464656546546546546546546546546""###,
            r###""%08.5f" % 12.575824562"###,
            r###""%08.3f" % 12.57"###,
            r###""%08.f" % 12.57"###,
            r###""%.2f" % 1.345"###,
            r###""%3.4f" % 1.34578"###,
            r###""%3f" % 1.34578785885"###,
            r###""%15.1e" % 12785.34578e-127"###,
            r###""%15.1E" % 12785.34578e-127"###,
            r###""%c %c %c" % [46, 52.0, "r"]"###,
        ]);
    }

    #[test]
    fn string_format_positional() {
        // `N$` positional argument references, including a flag before
        // the reference (`%-2$d`) and `*N$` width-from-argument.
        run_tests2(&[
            r###"sprintf("%1$s %2$s", "a", "b")"###,
            r###"sprintf("%2$s %1$s", "a", "b")"###,
            r###"sprintf("%-2$d", 1, 2, 3)"###,
            r###"sprintf("%1$*2$d", 112, 10)"###,
            r###"sprintf("%1$*2$d", 112, -10)"###,
            r###"sprintf("%1$*2$b", 10, 10)"###,
            r###"sprintf("%1$*2$s", "abc", 10)"###,
        ]);
        // Error / edge branches of the positional parser.
        run_test_error(r###"sprintf("%1$s %2$s", "a")"###);
        run_test_error(r###"sprintf("%0$d", 1)"###);
        run_test2(r###"sprintf("%1$s %1$s", "x")"###);
        // Mixing numbered and unnumbered references is an
        // ArgumentError (matches CRuby's exact messages).
        run_test_error(r###"sprintf("%1$s %s", "a", "b")"###);
        run_test_error(r###"sprintf("%s %1$s", "a", "b")"###);
        run_test_error(r###"sprintf("%*1$d", 5, 42)"###);
        run_tests2(&[
            r###"sprintf("%2$*1$d", 5, 42)"###,
            r###"sprintf("%s %s", "a", "b")"###,
        ]);
    }

    #[test]
    fn string_format_flags_group() {
        run_tests2(&[
            // `#` flag forces a decimal point for e/E/g/G/a/A and keeps
            // g/G trailing zeros; `%#f` keeps CRuby's Integer quirk.
            r###""%#.0e" % 100"###,
            r###""%#.0g" % 100"###,
            r###""%#g" % 123.4"###,
            r###""%#.0f" % 1"###,
            r###""%#.0f" % 1.0"###,
            r###""%#.0f" % 5"###,
            r###""%#a" % 16.0"###,
            // `+`/space on negative b/o/x → sign-magnitude, not two's-complement.
            r###""%+b" % -10"###,
            r###""% o" % -10"###,
            r###""%+x" % -255"###,
            r###""%b" % -10"###,
            r###""%o" % -10"###,
            r###""%x" % -10"###,
            r###""%+8b" % -10"###,
            // %g and %G: shortest representation
            r###""%g" % 100.0"###,
            r###""%g" % 0.0001"###,
            r###""%g" % 123456.789"###,
            r###""%g" % 1.0e-5"###,
            r###""%G" % 100.0"###,
            r###""%G" % 1.0e-5"###,
            r###""%g" % 0.0"###,
            r###""%g" % 1.0"###,
            r###""%20.10g" % 1.23456789"###,
            // %B: binary uppercase
            r###""%B" % 10"###,
            r###""%#B" % 10"###,
            r###""%B" % 0"###,
            // %u: unsigned decimal
            r###""%u" % 42"###,
            r###""%u" % 0"###,
            r###""%10u" % 42"###,
            // %p: inspect
            r###""%p" % "hello""###,
            r###""%p" % 42"###,
            r###""%p" % nil"###,
            r###""%20p" % "hello""###,
            // %o: octal
            r###""%o" % 255"###,
            r###""%o" % 8"###,
            r###""%o" % 0"###,
            r###""%#o" % 255"###,
            r###""%#o" % 0"###,
            // # flag (alternate form)
            r###""%#x" % 255"###,
            r###""%#X" % 255"###,
            r###""%#o" % 255"###,
            r###""%#b" % 10"###,
            r###""%#B" % 10"###,
            // # flag on zero should not add prefix
            r###""%#x" % 0"###,
            r###""%#b" % 0"###,
            // space flag
            r###""% d" % 42"###,
            r###""% d" % -42"###,
            // plus flag
            r###""%+d" % 42"###,
            r###""%+d" % -42"###,
            r###""%+d" % 0"###,
            // left-align
            r###""%-10d" % 42"###,
            r###""%-10s" % "hi""###,
            // * dynamic width
            r###""%*d" % [10, 42]"###,
            r###""%*d" % [-10, 42]"###,
            // Negative numbers with %b, %o, %x (two's complement)
            r###""%b" % -1"###,
            r###""%o" % -1"###,
            r###""%x" % -1"###,
            r###""%b" % -10"###,
            r###""%o" % -10"###,
            r###""%x" % -10"###,
            r###""%X" % -10"###,
            // Scientific notation %e/%E
            r###""%e" % 1234.5"###,
            r###""%E" % 1234.5"###,
            r###""%.2e" % 1234.5"###,
            r###""%e" % 0.0"###,
            r###""%e" % -1234.5"###,
            r###""%+e" % 1234.5"###,
            r###""% e" % 1234.5"###,
            r###""%015.3e" % 1234.5"###,
            r###""%{name} is %{age}" % {name: "Alice", age: 30}"###,
            r###""%{x}" % {x: "hello"}"###,
            r###""%{a}-%{b}" % {a: 1, b: 2}"###,
        ]);
    }

    #[test]
    fn string_format_overflow() {
        run_test_error(r##""%.25555555555555555555555555555555555555s" % "hello""##);
        run_test_error(r##""%25555555555555555555555555555555555555s" % "hello""##);
    }

    #[test]
    fn string_encode_xml() {
        run_test_no_result_check(r###""hello".encode(xml: :attr)"###);
        run_test_no_result_check(r###""a&b<c>d".encode(xml: :attr)"###);
        run_test_no_result_check(r###""a&b<c>d".encode(xml: :text)"###);
        run_test_no_result_check(r###""plain".encode(xml: :text)"###);
    }

    /// Run `code` once and compare its value's `inspect` with `expected`,
    /// which CRuby 4.0.9 with ruby/ruby#20626 (the snapshot answer to Ruby
    /// Bug #22740) printed: the released 4.0.9 misses a change to the
    /// receiver that keeps its length, so it is no oracle here.
    fn run_test_following_20626(code: &str, expected: &str) {
        let v = run_test_no_result_check(&format!("(begin\n{code}\nend).inspect"));
        assert_eq!(expected, v.as_str());
    }

    /// A block (or a Hash default proc) that changes the receiver during
    /// `scan` / `gsub` is `RuntimeError: "string modified"` — a new
    /// length, and since ruby/ruby#20626 a same-length edit or one that
    /// moves the buffer too; mutating a different String, or nothing,
    /// is not. Expectations from CRuby 4.0.9 with that change applied.
    #[test]
    fn scan_gsub_string_modified() {
        run_test_following_20626(
            r##"
[
(begin; s="a b c".dup; s.scan(/\w/){ s << "x" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.gsub(/\w/){ s << "x"; "Q" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.gsub!(/\w/){ s << "x"; "Q" }; :ok; rescue => e; e.class; end),
(begin; s=("a "*30).dup; h=Hash.new{|_,_k| s<<"zz"; "Q"}; s.gsub(/\w/,h); :ok; rescue => e; e.class; end),
(begin; s=("a "*40).dup; s.gsub(/a/){ s << ("X"*200); "Q" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.scan(/\w/){ s[0]="Z" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.scan(/\w/){ s.upcase! }; :ok; rescue => e; e.class; end),
(begin; s=("a"*100).dup; s.gsub(/a/){ s.replace("b"*100); "Q" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; t=s.dup; s.scan(/\w/){ t << "x" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.scan(/\w/){ |m| m }; :ok; rescue => e; e.class; end),
(begin; s=("a"*20).dup; s.gsub(/a/){ s << "x"; s.chop!; "Q" }; :ok; rescue => e; e.class; end)
]
            "##,
            r#"[RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, :ok, :ok, :ok]"#,
        );
    }

    #[test]
    fn gsub_many_matches_linear() {
        // Regression for the O(N²) apply loop: many matches on a long
        // string must produce CRuby-identical output. Covers the
        // string-replacement, block, and hash forms (all three now go
        // through the single-forward-pass `RStringInner::splice_all`),
        // plus growing/shrinking/equal replacement widths and
        // interleaved unchanged spans.
        run_tests(&[
            r##"("a" * 500).gsub(/a/, "bb")"##,
            r##"("ab" * 400).gsub(/a/, "")"##,
            r##"("xay" * 300).gsub(/a/, "ZZZ")"##,
            r##"("a" * 500).gsub(/a/) { "bb" }"##,
            r##"("cat dog " * 200).gsub(/cat|dog/, "cat" => "C", "dog" => "D")"##,
            r##"s = "a" * 500; s.gsub!(/a/, "bb"); s"##,
            r##"("a,b,,c," * 100).gsub(/,/, "|")"##,
            r##"("é" * 200).gsub(/é/, "e")"##,
        ]);
    }

    #[test]
    fn gsub() {
        run_tests(&[
            // A match inside the block (its own `gsub`) replaces `$~` for the
            // rest of the block, as in CRuby (the block shares the method's
            // frame, hence its `$~`), and the walk's own last match is what
            // is left behind once it is over.
            r##"
        res = ("ab1 cd2 ef3 " * 3000).gsub(/([a-z]+)(\d)/) {
          outer = [$1, $2]
          inner = $2.gsub(/\d/) { "<#{$&}>" }
          (outer + [$1, $2, inner]).join("-")
        }
        [res.size, res[0, 40], $~[0], $1, $2, $~.pre_match.size]
        "##,
            r##"
        res = "abcdefgdef".gsub(/def/, "!!")
        [res, $&, $']
        "##,
            r##"
        res = "2.5".gsub(".", ",")
        [res, $&, $']
        "##,
            r##"
        res = "abcdefgdddefjklefl".gsub(/d*ef/) {
            |matched| "+" + matched + "+"
        }
        [res, $&, $']
        "##,
        ]);
        run_test_error(
            r##"
        "abcdefgdef".gsub(/def/, 3)
        "##,
        );
        run_test_error(
            r##"
        "abcdefgdef".gsub(/def/, "!!", 1)
        "##,
        );
        run_test_error(
            r##"
        "abcdefgdddefjklefl".gsub(/d*ef/, 10) {
            |matched| "+" + matched + "+"
        }
        "##,
        );
        run_tests(&[
            r##"
        s = "abcdefghdefr"
        res = s.gsub!(/def/, "!!")
        [res, s, $&, $']
        "##,
            r##"
        s = "2.5.3..75841."
        res = s.gsub!(".", ",")
        [res, s, $&, $']
        "##,
            r##"
        s = "abcdefghdefr"
        res = s.gsub!(/def1/, "!!")
        [res, s, $&, $']
        "##,
            // backreference expansion in gsub
            r##"
        "abc-def-ghi".gsub(/(\w+)-(\w+)/, '\2-\1')
        "##,
            r##"
        "hello world".gsub(/(\w+)/, '[\1]')
        "##,
            // escaped backslash in gsub replacement
            r##"
        "abc".gsub(/b/, '\\\\')
        "##,
        ]);
    }

    #[test]
    fn sub_group() {
        run_tests(&[
            r##""abcdefgdef".sub(/def/, "!!")"##,
            r##""2.5".sub(".", ",")"##,
            r##"
        "abcdefgdddefjklefl".sub(/d*ef/) {
            |matched| "+" + matched + "+"
        }
        "##,
            r##"
        s = "abcdefghdefr"
        s.sub!(/def/, "!!")
        "##,
            r##"
        s = "2.5.3..75841."
        s.sub!(".", ",")
        "##,
            r##"
        s = "abcdefghdefr"
        s.sub!(/def1/, "!!")
        "##,
            // backreference expansion in sub
            r##"
        "abc-def".sub(/(\w+)-(\w+)/, '\2-\1')
        "##,
            // escaped backslash in sub replacement
            r##"
        "abc".sub(/b/, '\\\\')
        "##,
            // \& and \0 → full match.
            r#""hello!".sub("he", '<\&>')"#,
            r#""hello!".sub("he", '<\0>')"#,
            // \` → pre-match, \' → post-match.
            r#""hello!".sub("l", '<\`>')"#,
            r#""hello!".sub("l", "<\\'>")"#,
            // \+ → highest-numbered participating capture.
            r#""hello!".sub(/(.)(.)/, '\+')"#,
            // \+ with no capture group expands to empty.
            r#""hello!".sub(/./, '\+')"#,
            // Trailing \ kept verbatim.
            r#""hello".sub(/./, 'hah\\')"#,
            // \k<name> for named captures.
            r#""hello".gsub(/(?<v>[aeiou])/, '<\k<v>>')"#,
            r#""hello".gsub(/(?<c>.)/, '\k<c>\k<c>')"#,
            // Hash#default fires for missing keys.
            r#"
        h = Hash.new { |_, k| "<#{k}>" }
        "abc".gsub(/./, h)
        "#,
            // Plain default value also works.
            r#"
        h = Hash.new("?")
        "abc".gsub(/./, h)
        "#,
            // Non-String value coerced via to_s.
            r#"
        "abc".gsub(/./, "a" => 1, "b" => 2, "c" => 3)
        "#,
            // The single-shot `String#sub` Hash path goes through
            // `RegexpInner::replace_one_hash`, which is independent
            // from the gsub variant — these cases exercise it.
            // Plain hit: only the *first* match is rewritten, the rest
            // of the string is preserved verbatim.
            r#""hello".sub(/l/, "l" => "L")"#,
            r#""hello".sub("l", "l" => "<L>")"#,
            // Missing key with no default → match is replaced with "".
            r#""hello".sub(/l/, "x" => "L")"#,
            // Hash#default value used for missing keys.
            r#"
            h = Hash.new("<missing>")
            "hello".sub(/l/, h)
            "#,
            // Hash#default_proc fires for missing keys (gets called
            // only once, since `sub` only replaces the first match).
            r#"
            calls = 0
            h = Hash.new do |_, k|
              calls += 1
              "<#{k}>"
            end
            result = "hello".sub(/l/, h)
            [result, calls]
            "#,
            // Non-String value is coerced via Object#to_s before
            // being inserted.
            r#""hello".sub(/l/, "l" => 7)"#,
            // The `!` variant follows the same path and reports
            // whether the receiver actually changed.
            r#"
            s = "hello"
            r = s.sub!(/l/, "l" => "L")
            [r, s]
            "#,
            // No match: receiver unchanged, `sub!` returns nil.
            r#"
            s = "hello"
            r = s.sub!(/z/, "z" => "Z")
            [r, s]
            "#,
            // Empty match between non-empty matches must be observed
            // (CRuby gsub of `[a-z\d]*` against "¿por qué?" yields the
            // 10-char `"*¿** **é*?*"`).
            r#""¿por qué?".gsub(/([a-z\d]*)/, "*")"#,
        ]);
    }

    #[test]
    fn count_delete_squeeze_ascii_only_in_a_walked_encoding() {
        // An ASCII-only receiver in an encoding monoruby walks itself, with
        // ASCII sets: every byte is its own character, so the byte paths
        // are the per-character ones and no codepoint sets are built.
        run_test(
            r##"
        s = "abcabc".force_encoding("Windows-31J")
        [s.count("a"), s.count("a-c", "^b"), s.delete("a"), s.delete("a", "b"),
         s.squeeze("b"), s.squeeze, s.delete("a").encoding.to_s]
        "##,
        );
    }

    #[test]
    fn delete() {
        run_tests(&[
            r##""abcdefg".delete("b")"##,
            r##""abcdefg".delete("b", "c")"##,
            r##""abcdefg".delete("b", "c", "d")"##,
            r##""abcdefg".delete("b", "c", "d", "e")"##,
            r##""abcdefg".delete("b", "c", "d", "e", "f")"##,
            r##""abcdefg".delete("b", "c", "d", "e", "f", "g")"##,
            r##""abcdefg".delete("bcd")"##,
            r##""abcdefg".delete("bcd", "efg")"##,
            r##""123456789".delete("2378")"##,
            r##""123456789".delete("2-8", "^4-6")"##,
            r##""12345-6789".delete("-8")"##,
            r##""12345-6789".delete("8-")"##,
            r##""12345-6789".delete("--")"##,
            r##""12345-6789".delete("---")"##,
            r##""345678-\\".delete("3\-6")"##,
            r##""345678-\\".delete("3\\\-6")"##,
            r##""345678-\\".delete("3\\-6")"##,
            r##""345678-\\".delete("3\\")"##,
        ]);
        run_test_error(r##""abcd".delete"##);
        run_test_error(r##""abcd".delete("d-a")"##);
    }

    #[test]
    fn strip_character_selectors() {
        // Ruby 4.0 gave the strip family the same `tr`-style selector
        // arguments `#count` / `#delete` / `#squeeze` / `#tr` take:
        // several arguments intersect, `^` negates, `a-z` is a range,
        // `\\` escapes, and the bang forms answer nil when nothing was
        // removed.
        run_test_once(
            r##"(f=->(m, s, *a){ begin; v = s.dup.send(m, *a); v.nil? ? nil : [v, v.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call(:strip, "  hello  ", "lo "),
              f.call(:strip, "xxhelloxx", "x"),
              f.call(:strip, "hello", "a-y"),
              f.call(:lstrip, "hello", "a-y"),
              f.call(:rstrip, "hello", "^l"),
              f.call(:strip, "hello", "le", "el"),
              f.call(:strip, "hello", "h", "e"),
              f.call(:strip, "hhello", "h"),
              f.call(:strip, "aabbcc", "^b"),
              f.call(:strip, "  hello  ", ""),
              f.call(:strip, "hello", "\\\\"),
              f.call(:strip, "a-b-c", "\\-"),
              f.call(:strip, "^hello^", "^"),
              f.call(:strip, "\u3042\u3044\u3046hello\u3042\u3044\u3046", "\u3042-\u3046"),
              f.call(:strip, "", "x"),
              f.call(:strip, "xxx", "x"),
              f.call(:lstrip, "xxx", "x"),
              f.call(:rstrip, "xxx", "x"),
              f.call(:strip!, "xxhixx", "x"),
              f.call(:strip!, "hi", "x"),
              f.call(:lstrip!, "hi", "x"),
              f.call(:rstrip!, "hi", "x"),
              f.call(:strip, "  hi  ".encode("US-ASCII"), " "),
              f.call(:strip, "\xff\xfe\xff".b, "\xff".b),
              f.call(:strip, "hello", 1),
              f.call(:strip, "hello", nil),
              f.call(:strip, "\u3042", "a".encode("EUC-JP")),
              f.call(:strip, "\u3042", "\u3042".encode("EUC-JP")),
              f.call(:lstrip, "\xDFabc", "a"),
              f.call(:rstrip, "abc\xDF", "c"),
              f.call(:strip, "\xDFabc", "a"),
              f.call(:strip, "abc\xDF", "c"),
            ])"##,
        );
    }

    #[test]
    fn broken_receiver_is_refused_in_its_own_encoding() {
        // CRuby refuses character work on a receiver that is broken
        // *under its own encoding*. monoruby's guard was `regex_view`'s
        // UTF-8 check, so an EUC-JP / Shift_JIS / Emacs-Mule receiver
        // walked on and answered for bytes that are not characters in
        // it. The message names the receiver's encoding, and the
        // case-mapping family words it differently (`rb_str_casemap`).
        run_test_once(
            r##"(f=->(enc, &b){ s = [0x41, 0x80, 0x42].pack("C*").force_encoding(enc); begin; v = b.call(s); v.is_a?(String) ? v.bytes : v; rescue => e; [e.class.to_s, e.message]; end }; ["UTF-8", "EUC-JP", "Shift_JIS", "Emacs-Mule"].map { |enc| [
              enc,
              f.call(enc) { |s| s.count("A-Z") },
              f.call(enc) { |s| s.delete("A") },
              f.call(enc) { |s| s.dup.delete!("A") },
              f.call(enc) { |s| s.squeeze },
              f.call(enc) { |s| s.squeeze("A") },
              f.call(enc) { |s| s.dup.squeeze! },
              f.call(enc) { |s| s.tr("A", "z") },
              f.call(enc) { |s| s.dup.tr!("A", "z") },
              f.call(enc) { |s| s.tr_s("A", "z") },
              f.call(enc) { |s| s.dup.tr_s!("A", "z") },
              f.call(enc) { |s| s.split },
              f.call(enc) { |s| s.split("") },
              f.call(enc) { |s| s.split(" ") },
              f.call(enc) { |s| s.split(/A/) },
              f.call(enc) { |s| s =~ /A/ },
              f.call(enc) { |s| s.match(/A/) ? 1 : 0 },
              f.call(enc) { |s| s.match?(/A/) },
              f.call(enc) { |s| s.scan(/A/) },
              f.call(enc) { |s| s.sub(/A/, "z") },
              f.call(enc) { |s| s.gsub(/A/, "z") },
              f.call(enc) { |s| s.index(/B/) },
              f.call(enc) { |s| s[/A/] },
              f.call(enc) { |s| s.partition(/A/) },
              f.call(enc) { |s| s.start_with?(/A/) },
              f.call(enc) { |s| s.upcase },
              f.call(enc) { |s| s.downcase },
              f.call(enc) { |s| s.swapcase },
              f.call(enc) { |s| s.capitalize },
              f.call(enc) { |s| s.dup.upcase! },
              f.call(enc) { |s| s.dup.capitalize! },
              f.call(enc) { |s| s.casecmp?("a\x80b") },
            ] })"##,
        );
    }

    #[test]
    fn strip_selector_object_and_frozen() {
        // A `#to_str` argument is accepted, a frozen receiver raises
        // even when nothing would be removed, and a subclass answers a
        // plain String — the same contract the no-selector form has.
        run_test_once(
            r##"(o=Object.new; def o.to_str; "h"; end; c=Class.new(String); f=->(&b){ begin; v=b.call; v.is_a?(String) ? [v, v.encoding.name] : v; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call { "hhellohh".strip(o) },
              f.call { "hello".freeze.strip!("x") },
              f.call { "hello".freeze.strip! },
              f.call { c.new("  hi  ").strip(" ").class == String },
              f.call { c.new("  hi  ").strip.class == String },
              f.call { "  hi  ".strip(" ", " ") },
            ])"##,
        );
    }

    #[test]
    fn selector_argument_encoding_compatibility() {
        // CRuby's `rb_enc_check` runs between the receiver and every
        // `tr`-style selector before any set is parsed, so a set whose
        // encoding does not combine with the receiver's raises — in the
        // whole family, `#tr`'s replacement set included. A 7-bit
        // receiver combines with anything, so it still answers.
        run_test_once(
            r##"(e="\u3042".encode("EUC-JP"); f=->(&b){ begin; v=b.call; v.is_a?(String) ? [v.bytes, v.encoding.name] : v; rescue => x; [x.class.to_s, x.message]; end }; [
              f.call { "\u3042".count(e) }, f.call { "\u3042".count("a", e) },
              f.call { "\u3042".delete(e) }, f.call { "\u3042".delete!(e) },
              f.call { "\u3042".squeeze(e) }, f.call { "\u3042".squeeze!(e) },
              f.call { "\u3042".tr(e, "x") }, f.call { "\u3042".tr("a", e) },
              f.call { "\u3042".tr_s(e, "x") }, f.call { "\u3042".tr_s("a", e) },
              f.call { "\u3042".strip(e) }, f.call { "\u3042".lstrip(e) },
              f.call { "abc".count(e) }, f.call { "abc".delete(e) },
              f.call { "abc".count("a".encode("EUC-JP")) },
            ])"##,
        );
    }

    #[test]
    fn broken_receiver_still_answers_where_cruby_does() {
        // The methods CRuby serves on broken bytes keep answering: the
        // guard is about character work, and `#length` / `#reverse` /
        // `#index` with a String / `#center` / `#dump` / `#chars` /
        // `#each_char` / `#scrub` / `#valid_encoding?` / `#ord` /
        // `#sum` / `#casecmp` walk bytes or already handle the broken
        // case.
        run_test_once(
            r##"(f=->(enc, &b){ s = [0x41, 0x80, 0x42].pack("C*").force_encoding(enc); begin; v = b.call(s); v.is_a?(String) ? v.bytes : v; rescue => e; [e.class.to_s, e.message]; end }; ["UTF-8", "EUC-JP", "Shift_JIS", "Emacs-Mule", "ASCII-8BIT"].map { |enc| [
              enc,
              f.call(enc) { |s| s.length },
              f.call(enc) { |s| s.reverse },
              f.call(enc) { |s| s.index("B") },
              f.call(enc) { |s| s.center(6) },
              f.call(enc) { |s| s.dump },
              f.call(enc) { |s| s.chars.map(&:bytes) },
              f.call(enc) { |s| s.each_char.to_a.map(&:bytes) },
              f.call(enc) { |s| s.scrub.bytes },
              f.call(enc) { |s| s.valid_encoding? },
              f.call(enc) { |s| s.ord },
              f.call(enc) { |s| s.sum },
              f.call(enc) { |s| s.casecmp("a\x80b") },
              f.call(enc) { |s| s.end_with?("B") },
              f.call(enc) { |s| s.partition("A").map(&:bytes) },
              f.call(enc) { |s| s.chomp("B").bytes },
              f.call(enc) { |s| s.ljust(5).bytes },
            ] })"##,
        );
    }

    #[test]
    fn char_head_rejects_a_byte_that_starts_nothing() {
        // A byte that begins no character is still cut as a one-byte
        // character by `iter_char_bytes`, so `#chars` gives it a head —
        // but CRuby's boundary test does not, and each encoding draws
        // the line differently (#1487).
        run_test_once(
            r##"(f=->(a, enc, n){ s = a.pack("C*").dup.force_encoding(enc);
                 t = n.pack("C*").dup.force_encoding(enc);
                 [s.end_with?(t), s.start_with?(t), s.delete_suffix(t).bytes, s.delete_prefix(t).bytes] }; [
              f.call([0x38, 0xAF, 0xAA, 0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x38, 0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x38, 0xA1, 0xA1, 0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x38, 0xA1, 0x41], "EUC-JP", [0xA1, 0x41]),
              f.call([0x38, 0x8E, 0x41], "EUC-JP", [0x8E, 0x41]),
              f.call([0x38, 0x8E, 0xA1], "EUC-JP", [0x8E, 0xA1]),
              f.call([0x38, 0x8F, 0xA1, 0x41], "EUC-JP", [0xA1, 0x41]),
              f.call([0x38, 0x80, 0x41], "Shift_JIS", [0x80, 0x41]),
              f.call([0x38, 0x81, 0x41], "Shift_JIS", [0x81, 0x41]),
              f.call([0x38, 0x81, 0x20], "Shift_JIS", [0x81, 0x20]),
              f.call([0x38, 0x9E, 0x41], "Emacs-Mule", [0x9E, 0x41]),
              f.call([0x38, 0x91, 0x41], "Emacs-Mule", [0x91, 0x41]),
            ])"##,
        );
    }

    #[test]
    fn prefix_and_suffix_round_the_boundary_opposite_ways() {
        // CRuby rounds a prefix forward (`rb_enc_right_char_head`) and a
        // suffix backward (`rb_enc_left_char_head`), so on a broken
        // receiver the two disagree: a byte that begins nothing does not
        // block a prefix match, but does block a suffix one — and a run
        // of continuation bytes longer than one character blocks both,
        // which a forward walk would not catch (#1487).
        run_test_once(
            r##"(f=->(a, enc, k){ s = a.pack("C*").dup.force_encoding(enc);
                 t = a[0, k].pack("C*").dup.force_encoding(enc);
                 u = a[k..].pack("C*").dup.force_encoding(enc);
                 [s.start_with?(t), s.end_with?(u), s.delete_prefix(t).bytes] }; [
              f.call([0x57, 0x39, 0x6B, 0xA3], "UTF-8", 3),
              f.call([0x57, 0x00, 0x80, 0x41], "UTF-8", 2),
              f.call([0x57, 0x80, 0x80, 0x41], "UTF-8", 2),
              f.call([0x57, 0xE3, 0x81, 0x82], "UTF-8", 2),
              f.call([0x57, 0x39, 0x80, 0x80, 0x41], "UTF-8", 3),
              f.call([0x38, 0x38, 0x80, 0x41], "EUC-JP", 2),
              f.call([0x38, 0x38, 0xA1, 0x41], "EUC-JP", 2),
              f.call([0x38, 0x38, 0x9E, 0x41], "Emacs-Mule", 2),
              f.call([0x38, 0x9E, 0x9E, 0x41], "Emacs-Mule", 2),
              f.call([0x38, 0x38, 0x80, 0x41], "Shift_JIS", 2),
              f.call([0x38, 0x81, 0x41, 0x42], "Shift_JIS", 2),
            ])"##,
        );
    }

    #[test]
    fn valid_receivers_keep_their_boundaries() {
        // The boundary rules only ever bite on a broken receiver: a
        // well-formed one answers as it always did, and a match inside a
        // multibyte character is still refused.
        run_test_once(
            r##"(f=->(s, t){ [s.start_with?(t), s.end_with?(t), s.include?(t), s.index(t),
                             s.delete_prefix(t).bytes, s.delete_suffix(t).bytes] };
               g=->(s, e){ s.encode(e) }; [
              f.call("abc", "ab"), f.call("abc", "bc"), f.call("abc", "b"),
              f.call("あいう", "あ"), f.call("あいう", "う"), f.call("あいう", "い"),
              f.call(g.call("あいう", "EUC-JP"), g.call("あ", "EUC-JP")),
              f.call(g.call("あいう", "EUC-JP"), g.call("う", "EUC-JP")),
              f.call(g.call("アイウ", "Shift_JIS"), g.call("ア", "Shift_JIS")),
              f.call(g.call("アイウ", "Shift_JIS"), g.call("ウ", "Shift_JIS")),
              f.call("あ".b, "\xE3".b),
            ])"##,
        );
    }

    #[test]
    fn broken_receiver_yields_its_lines() {
        // Splitting a line off is a byte operation in CRuby, so a
        // receiver broken in its own encoding still yields its lines —
        // including UTF-8 and US-ASCII, which used to go through a
        // `regex_view()` that cannot decode them (#1455).
        run_test_once(
            r##"(f=->(enc, &b){ s = "A\xFF\nB\r\nC\n\nD".dup.force_encoding(enc); begin; v = b.call(s); v.is_a?(Array) ? v.map(&:bytes) : v; rescue => e; [e.class.to_s, e.message]; end }; ["UTF-8", "US-ASCII", "EUC-JP", "Shift_JIS", "ASCII-8BIT", "ISO-8859-1"].map { |enc| [
              enc,
              f.call(enc) { |s| s.lines },
              f.call(enc) { |s| s.lines(chomp: true) },
              f.call(enc) { |s| s.lines("B") },
              f.call(enc) { |s| s.lines("") },
              f.call(enc) { |s| s.lines(nil) },
              f.call(enc) { |s| s.each_line.to_a },
              f.call(enc) { |s| a = []; s.each_line { |l| a << l }; a },
              f.call(enc) { |s| s.each_line("\r\n").to_a },
            ] })"##,
        );
    }

    #[test]
    fn broken_us_ascii_takes_the_byte_path() {
        // CRuby's `single_byte_optimizable` exemption: a US-ASCII
        // receiver has no character wider than a byte, so `#tr`,
        // `#squeeze`, `#casecmp?` and the case-mapping family answer on
        // its bytes instead of refusing a broken one (#1455). BINARY
        // and ISO-8859-1 are the same shape and were already right;
        // UTF-8 is the one that still refuses.
        run_test_once(
            r##"(f=->(enc, &b){ s = "A\xFFB".dup.force_encoding(enc); begin; v = b.call(s); v.is_a?(String) ? v.bytes : v; rescue => e; [e.class.to_s, e.message]; end }; ["US-ASCII", "ASCII-8BIT", "ISO-8859-1", "UTF-8"].map { |enc| [
              enc,
              f.call(enc) { |s| s.upcase },
              f.call(enc) { |s| s.downcase },
              f.call(enc) { |s| s.swapcase },
              f.call(enc) { |s| s.capitalize },
              f.call(enc) { |s| s.casecmp?("a\xFFb".dup.force_encoding(enc)) },
              f.call(enc) { |s| s.casecmp("a\xFFb".dup.force_encoding(enc)) },
              f.call(enc) { |s| s.squeeze },
              f.call(enc) { |s| s.squeeze("A") },
              f.call(enc) { |s| s.tr("A", "z") },
              f.call(enc) { |s| s.tr_s("A", "z") },
              f.call(enc) { |s| s.count("A") },
              f.call(enc) { |s| s.delete("A") },
            ] })"##,
        );
    }

    #[test]
    fn casecmp_p_refuses_a_broken_multibyte_receiver() {
        // Folding is case mapping wherever a character can span more
        // than one byte, so EUC-JP and Shift_JIS get `rb_str_casemap`'s
        // wording — they take the byte comparison, but are not exempt
        // from the check the way a single-byte receiver is (#1455).
        run_test_once(
            r##"(f=->(enc, bytes){ s = bytes.pack("C*").force_encoding(enc); begin; s.casecmp?(s); rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("EUC-JP", [0x41, 0xFF, 0x42]),
              f.call("EUC-JP", [0x61, 0xE3, 0x81, 0x82, 0x62]),
              f.call("Shift_JIS", [0x41, 0xFF, 0x42]),
              f.call("Emacs-Mule", [0x41, 0xFF, 0x42]),
              f.call("EUC-JP", [0x41, 0xA1, 0xA1, 0x42]),
              f.call("Shift_JIS", [0x41, 0x82, 0xA0, 0x42]),
            ])"##,
        );
    }

    #[test]
    fn strip() {
        run_tests(&[
            r##""  abc  \r\n".strip"##,
            r##""abc\n".strip"##,
            r##""  abc".strip"##,
            r##""abc".strip"##,
            r##""  \0  abc  \0".strip"##,
            r##""  abc\n".lstrip"##,
            r##""\t abc\n".lstrip"##,
            r##""abc\n".lstrip"##,
            r##"
        str = "abc\n"
        str.strip
        str
        "##,
            r##"
        str = "  abc\r\n"
        [str.strip!, str]
        "##,
            r##"
        str = "abc"
        [str.strip!, str]
        "##,
            r##"
        str = "  \0  abc  \0"
        [str.strip!, str]
        "##,
            r##"
        str = "abc\n"
        str.lstrip
        str
        "##,
            r##"
        str = "  abc\r\n"
        [str.lstrip!, str]
        "##,
            r##"
        str = "abc"
        [str.lstrip!, str]
        "##,
            r##"
        str = "  \0  abc  \0"
        [str.lstrip!, str]
        "##,
            r##""  abc\n".rstrip"##,
            r##""  abc \t\r\n\0".rstrip"##,
            r##""  abc".rstrip"##,
            r##""  abc\0 ".rstrip"##,
            r##"
        str = "abc\n"
        str.rstrip
        str
        "##,
            r##"
        str = "  abc\r\n"
        [str.rstrip!, str]
        "##,
            r##"
        str = "abc"
        [str.rstrip!, str]
        "##,
            r##"
        str = "  \0  abc  \0"
        [str.rstrip!, str]
        "##,
        ]);
    }

    #[test]
    fn scan_index_group() {
        run_tests(&[
            r##"
        res = "foobar".scan(/../)
        [res, $&, $']
        "##,
            r##"
        res = "foobar".scan("o")
        [res, $&, $']
        "##,
            r##"
        res = "foobarbazfoobarbaz".scan(/ba./)
        [res, $&, $']
        "##,
            r##"
        a = []
        res = "foobarbazfoobarbaz".scan(/ba./) {|s| a << s.upcase }
        [res, a, $&, $']
        "##,
            r##"
        a = []
        "hello world hello".scan(/hel+o/) {|s| a << $& }
        a
        "##,
            r##"
        a = []
        "abc def ghi".scan(/\w+/) {|m| a << [$&, m] }
        a
        "##,
            r##"
        "nothing".scan(/xyz/) {|s| }
        $&
        "##,
            r##"
        "abc-def-ghi".scan(/(.)-(.)/)
        "##,
            r##"
        "test".scan(/(z)?e/)
        "##,
            // Zero-width matches CRuby yields but `captures_iter` dropped:
            // the empty match at end-of-string after a non-empty one
            // (`(?~foo)`), and the empties between/around non-empty runs.
            r##"[Regexp.new("(?~foo)"), /[^,]*/, /x?/, /\w*/].map { |re| "foo".scan(re) }"##,
            r##""a,b,,c".scan(/[^,]*/)"##,
            r##"r = []; "foo".scan(Regexp.new("(?~foo)")) { |m| r << m }; [r, $&]"##,
            // $~ after a block scan is the last scan match (nil if none),
            // even when the block clobbers it.
            r##""hello".scan(/./) { "ok".match(/./) }; [$~[0], $~.string]"##,
            r##""hello.".scan("l") { }; [$~.begin(0), $~[0]]"##,
            // Empty matches on a multibyte string advance by one scalar, not
            // one byte (the char-boundary loop in both scan forms).
            r##""あいう".scan(//)"##,
            r##"r = []; "あいう".scan(//) { |m| r << m }; r"##,
            // Block form with multiple capture groups (the `len =>` arm).
            r##"r = []; "aXbXc".scan(/(.)(X)/) { |a, b| r << [a, b] }; r"##,
            r##"r = []; "あXいXう".scan(/(.)(X)/) { |a, b| r << [a, b] }; r"##,
            r##"
        "abcdefgdddefjklefl".match(/d*ef/) {
            |matched| matched.to_s
        }
        "##,
            r##"'hoge hige hege bar'.match('h.ge', 0)[0]"##,
            r##"'hoge hige hege bar'.match('h.ge', 1)[0]"##,
            r##"'hoge 髭男 hege bar'.match('髭.', 5)[0]"##,
            r##"'髭女 髭男 髭面 髭剃'.match('髭.', 5)[0]"##,
            r##""Ruby".match?(/R.../)"##,
            r##""Ruby".match?(/R.../, 1)"##,
            r##""Ruby".match?(/P.../)"##,
            // match with negative position returns nil
            r##""hello".match(/ell/, -10)"##,
            r##""本日は快晴なり".length"##,
            r##""本日はsunnyなり".length"##,
            r##""本日は快晴なり".bytesize"##,
            r##""本日はsunnyなり".bytesize"##,
            r##""超時空要塞".index(/時/)"##,
            r##""超時空要塞".index(/海/)"##,
            r##""超時空要塞".index(/時/, 3)"##,
            r##""超時空要塞".index(/時/, 30)"##,
            r##""超時空要塞".index(/時/, -30)"##,
            r##""超時空要塞".index(/時/, -3)"##,
            r##""超時空要塞".index(/時/, -4)"##,
            r##""超時空要塞".index(/時/, -4.0)"##,
            r##""astrochemistry".rindex("str")"##,
            r##""character".rindex(?c)"##,
            r##""regexprindex".rindex(/e.*x/, 2)"##,
            r##""foobarfoobar".rindex("bar", 6)"##,
            r##""foobarfoobar".rindex("bar", -6)"##,
            r##""windows".rindex("w", 100)"##,
            r##""windows".rindex("w", -100)"##,
            r##""windows".rindex("w", -1)"##,
            r##""windows".rindex("w", -3)"##,
            r##""windows".rindex("w", -8)"##,
            r##""".rindex("")"##,
            r##""".rindex(".")"##,
            r##""超時空要塞超時空要塞超時空要塞".index(/時/, 11)"##,
            r##""超時空要塞超時空要塞超時空要塞".index(/時/, 1)"##,
            r##""超時空要塞超時空要塞超時空要塞".index(/時/, 0)"##,
        ]);
    }

    #[test]
    fn ljust() {
        run_tests(&[
            r##""戦闘妖精".ljust 11"##,
            r##""戦闘妖精".ljust 11,"$""##,
            r##""戦闘妖精".ljust 11,"123""##,
        ]);
        run_test_error(r##""戦闘妖精".ljust"##);
        run_test_error(r##""戦闘妖精".ljust 8, """##);
    }

    #[test]
    fn rjust() {
        run_tests(&[
            r##""戦闘妖精".rjust 11"##,
            r##""戦闘妖精".rjust 11,"$""##,
            r##""戦闘妖精".rjust 11,"123""##,
        ]);
        run_test_error(r##""戦闘妖精".rjust"##);
        run_test_error(r##""戦闘妖精".rjust 8, """##);
    }

    #[test]
    fn with() {
        run_tests(&[
            r##""string".start_with?("str")"##,
            r##""string".start_with?("ing")"##,
            r##""string".start_with?("jng", "hng", "ing")"##,
            // Regexp argument
            r##""string".start_with?(/str/)"##,
            r##""string".start_with?(/ing/)"##,
            r##""hello".delete_prefix("hel")"##,
            r##""hello".delete_prefix("her")"##,
            r##"s = "hello"; [s.delete_prefix!("hel"), s]"##,
            r##"s = "hello"; [s.delete_prefix!("her"), s]"##,
            r##""string".end_with?("str")"##,
            r##""string".end_with?("ing")"##,
            r##""string".end_with?("jng", "hng", "ing")"##,
            // Explicit UTF-8 string with force_encoding: boundary check works
            r#""\xC3\xA9".force_encoding("UTF-8").end_with?("\xA9".force_encoding("UTF-8"))"#,
            r#""\xC3\xA9".force_encoding("UTF-8").start_with?("\xC3".force_encoding("UTF-8"))"#,
            // start_with? with Regexp sets/clears $~
            r#""test-123".start_with?(/test/); $~[0]"#,
            r#""test-123".start_with?(/xxx/); $~"#,
            // Binary string start_with?/end_with?
            r#""\xC3".b.start_with?("\xC3".b)"#,
            r#""\xC3".b.end_with?("\xC3".b)"#,
            r##""string".include?("str")"##,
            r##""string".include?("ing")"##,
            r##""string".include?("ingi")"##,
            // start_with? UTF-8 character boundary check
            r#""\xC3\xA9".start_with?("\xC3")"#,
            // end_with? UTF-8 character boundary check
            r#""\xC3\xA9".end_with?("\xA9")"#,
            r#""\xe3\x81\x82".end_with?("\x82")"#,
        ]);

        run_test_error(r##""string".start_with?("jng", 3, "ing")"##);
        run_test_error(r##""string".end_with?("jng", 3, "ing")"##);
        // end_with? with Regexp raises TypeError
        run_test_error(r#""hello".end_with?(/lo/)"#);
    }

    #[test]
    fn lines_keeps_its_separators_bytes() {
        // The separator used to be read through a Rust `String`, so a
        // Shift_JIS one arrived as replacement characters and matched
        // nothing. It is searched for in the receiver's own bytes now,
        // and an encoding it cannot be read against is the same
        // `Encoding::CompatibilityError` `#split` already raises
        // (#1502).
        run_test_once(
            r#"
              def sj(s) = s.dup.force_encoding("Shift_JIS")
              r = sj("X\x82bY")
              u = "aあb"
              [
                r.lines(sj("\x82b")).map(&:bytes),
                r.lines(sj("\x82b"), chomp: true).map(&:bytes),
                sj("a\x82\xa0b").lines(sj("\x82\xa0")).map(&:bytes),
                (r.lines("あ") rescue $!.class.name),
                (r.lines("\xff".dup.force_encoding("ASCII-8BIT")) rescue $!.class.name),
                (u.lines(sj("\x82\xa0")) rescue $!.class.name),
                u.lines("b".dup.force_encoding("ASCII-8BIT")).map(&:bytes),
              ]
            "#,
        );
    }

    #[test]
    fn lines_chomps_the_default_separator_either_way() {
        // `rb_str_enumerate_lines` takes the same branch for an
        // explicit `"\n"` as for the default one, so `chomp` removes
        // the `\r` in front of it — and a bare `\r` that ends the
        // receiver is not a line terminator, so it stays. A `nil`
        // separator makes the whole receiver one line, which
        // `rb_ary_push`es even when it is empty (#1502).
        run_test_once(
            r#"
              [
                ["".lines, "".lines(nil), "".lines(""), "".lines("x"), "".each_line(nil).to_a],
                ["a".lines(nil), "a\n".lines(nil), "a".lines(nil, chomp: true)],
                ["a\r".lines("\n", chomp: true), "a\r\n".lines("\n", chomp: true),
                 "a\r\nb".lines("\n", chomp: true), "a\rb\r".lines("\n", chomp: true)],
                ["a\r\n".lines(chomp: true), "a\r".lines(chomp: true)],
                ["ab".lines("b", chomp: true), "a\rb".lines("b", chomp: true)],
              ]
            "#,
        );
    }

    #[test]
    fn lines_does_not_cut_a_character_in_half() {
        // In Shift_JIS a trail byte can be an ASCII letter, so a
        // one-character separator can match in the middle of a
        // character. CRuby notices and then advances its *line start*
        // past the hit, throwing the text before it away — `"X\x82bY"`
        // comes back as `["Y"]` there, and the third case comes back
        // empty. monoruby steps over the hit and the line runs on, so
        // nothing is lost; this is a **deliberate divergence** (#1502),
        // which is why it is not compared against the oracle.
        //
        // `#index` / `#include?` / `#scan` agree that the separator is
        // not there; `#split` and `#scan` raise on a broken one, where
        // `#lines` answers one line.
        run_test_no_result_check(
            r##"
              def sj(s) = s.dup.force_encoding("Shift_JIS")
              got = [
                sj("X\x82bY").lines("b").map(&:bytes),
                sj("\x82b\x82bX").lines("b").map(&:bytes),
                sj("a\xE3\x81\x82b").lines("b").map(&:bytes),
                sj("a\x82bc").lines("bc").map(&:bytes),
                sj("\x82\xa0\x82\xa1").lines(sj("\x82")).map(&:bytes),
                sj("").lines(sj("\x82")).map(&:bytes),
              ]
              want = [
                [[88, 130, 98, 89]],
                [[130, 98, 130, 98, 88]],
                [[97, 227, 129, 130, 98]],
                [[97, 130, 98, 99]],
                [[130, 160, 130, 161]],
                [],
              ]
              raise "#{got.inspect} != #{want.inspect}" unless got == want
              # The rest of the family on the same receiver and needle.
              r = sj("X\x82bY")
              raise unless r.index("b").nil?
              raise unless r.include?("b") == false
              raise unless r.scan("b") == []
            "##,
        );
    }

    #[test]
    fn lines_paragraph_mode() {
        // Paragraph mode (empty separator). Differential against CRuby:
        // leading newline runs form their own `"\n\n"` paragraph, a lone
        // leading newline stays attached, runs of 3+ keep only two, and
        // the final (end-of-string) paragraph is never chomped.
        run_tests(&[
            r##""\n\nlead\n\nbody".lines("")"##,
            r##""\n\n\nfoo".lines("")"##,
            r##""\nx\n\ny".lines("")"##,
            r##""\n\n".lines("")"##,
            r##""body\n\nmore".lines("")"##,
            r##""\nfoo".lines("")"##,
            r##""foo\n\n\n\nbar".lines("")"##,
            r##""".lines("")"##,
            r##""\n".lines("")"##,
            r##""\n\n\n".lines("")"##,
            r##""a\n\n\n\nb\n\nc".lines("")"##,
            r##""\n\nabc".lines("")"##,
            r##""x\ny\n\nz".lines("")"##,
            r##""\n\n\n\nq".lines("")"##,
            // chomp: trailing `\n\n` terminator removed, but a lone
            // trailing `\n` on the final paragraph survives.
            r##""\n\nlead\n\nbody".lines("", chomp: true)"##,
            r##""\nx\n\ny".lines("", chomp: true)"##,
            r##""\n\n\n".lines("", chomp: true)"##,
            r##""abc\n".lines("", chomp: true)"##,
            r##""abc\n\n".lines("", chomp: true)"##,
            r##""\n\n\n\nq".lines("", chomp: true)"##,
            // each_line parity (block form goes through the same path).
            r##"r = []; "\n\nlead\n\nbody".each_line("") { |p| r << p }; r"##,
            r##"r = []; "abc\n".each_line("", chomp: true) { |p| r << p }; r"##,
        ]);
    }

    #[test]
    fn lines_scan_chars_cow() {
        // lines / each_line return zero-copy shared (CoW) line views;
        // scan returns shared match views; chars classify their code
        // range up front. Verify CRuby-identical results, snapshot
        // semantics (a block mutating the receiver mid-iteration does not
        // disturb the already-built views), and CoW mutation isolation.
        run_tests(&[
            // lines: separators, chomp, paragraph mode, multibyte
            r##"(("x"*40 + "\n") * 20).lines.length"##,
            r##""a\nb\nc\n".lines(chomp: true)"##,
            r##""a\r\nb\r\n".lines(chomp: true)"##,
            r##""foo|bar|baz|".lines("|", chomp: true)"##,
            r##""p1\n\np2\n\n\np3".lines("")"##,
            r##""あ\nい\nう\n".lines.map(&:bytes)"##,
            // each_line block + receiver mutation mid-iteration (snapshot)
            r##"t = "p\nq\nr\n".dup; g = []; t.each_line { |l| g << l; t << "X" }; g"##,
            // lines CoW isolation: mutate a long line, source intact
            r##"s = (("z"*50 + "\n") * 4).dup; ls = s.lines; ls[0].setbyte(0, 89); [s.getbyte(0), ls[0].getbyte(0)]"##,
            // scan: groups, named captures, block, multibyte, $~
            r##""foo bar baz".scan(/\w+/)"##,
            r##""a1b2c3".scan(/([a-z])(\d)/)"##,
            r##""no match".scan(/xyz/)"##,
            r##"r=[]; "foo bar".scan(/\w+/){|m| r<<m.upcase}; r"##,
            r##""x1y2".scan(/\d/); $~[0]"##,
            r##""café résumé".scan(/\w+/).map(&:bytes)"##,
            // scan CoW isolation on a long match
            r##"src = ("TOK_" + "q"*40 + " ") * 4; t = src.scan(/\S+/); t[0].setbyte(0, 88); [src.getbyte(0), t[0].getbyte(0)]"##,
            // chars: code-range-dependent queries
            r##""café".chars.map(&:bytes)"##,
            r##"["a".chars[0].valid_encoding?, "あ".chars[0].valid_encoding?]"##,
            r##""aé".chars.map(&:ascii_only?)"##,
            r##"("a\xFFb").dup.force_encoding("UTF-8").chars.map(&:valid_encoding?)"##,
            r##"c=[]; "xyz".each_char { |ch| c << ch.upcase }; c"##,
        ]);
    }

    #[test]
    fn lines_bytes_getbyte_group() {
        run_tests(&[
            r##""aa\nbb\ncc\n".lines"##,
            r##""hello\nworld\n".lines"##,
            r##""aa\nbb\ncc\n".bytes"##,
            r##""ABC".getbyte(0)"##,
            r##""ABC".getbyte(2)"##,
            r##""ABC".getbyte(-1)"##,
            r##""ABC".getbyte(3)"##,
            r##""ABC".getbyte(-4)"##,
        ]);
    }

    #[test]
    fn setbyte() {
        run_tests(&[
            r##"s = "ABC"; s.setbyte(0, 90); s"##,
            r##"s = "ABC"; s.setbyte(-1, 90); s"##,
            r##"s = "ABC"; s.setbyte(0, 255); s.getbyte(0)"##,
            r##"s = "ABC"; s.setbyte(0, -1); s.getbyte(0)"##,
            r##"s = "ABC"; s.setbyte(0, 256); s.getbyte(0)"##,
            r##"s = "ABC"; s.setbyte(0, -129); s.getbyte(0)"##,
        ]);
        run_test_error(r##""ABC".setbyte(3, 0)"##);
        run_test_error(r##""ABC".setbyte(-4, 0)"##);
    }

    #[test]
    fn byteslice() {
        run_tests(&[
            r##""hello".byteslice(1)"##,
            r##""hello".byteslice(-1)"##,
            r##""hello".byteslice(5)"##,
            r##""hello".byteslice(-6)"##,
            r##""hello".byteslice(1, 2)"##,
            r##""hello".byteslice(1, 0)"##,
            r##""hello".byteslice(1, -1)"##,
            r##""hello".byteslice(1..3)"##,
            r##""hello".byteslice(1...3)"##,
            r##""hello".byteslice(-3..-1)"##,
            r##""hello".byteslice(0, 5)"##,
            r##""hello".byteslice(0, 100)"##,
            r##"
    text = "Hello\nこんにちは\nWorld\n世界\n"
    res = []
    text.each_line do |line|
        res << line
    end
    res
    "##,
            r##"
    text = "Hello\nこんにちは\nWorld\n世界\n"
    res = []
    text.each_line("o") do |line|
        res << line
    end
    res
    "##,
        ]);
    }

    #[test]
    fn split() {
        //run_test(r##""   a \t  b \n  c".split(nil)"##);
        run_tests(&[
            r##""   a \t  b \n  c".split(/\s+/)"##,
            r##""   a \t  b \n  c  ".split(' ')"##,
            r##""   a \t  b \n  c  ".split(' ', -1)"##,
            r##""   a \t  b \n  c ".split(' ', -1)"##,
            r##""   a \t  b \n  c".split(' ', -1)"##,
            r##""   a \t  b \n  c  ".split(' ', 0)"##,
            r##""   a \t  b \n  c  ".split(' ', 2)"##,
            r##""   a \t  b \n  c".split"##,
            r##""hello world".split"##,
            r##""  hello  world  ".split"##,
            r##""\t\n hello \t world \n".split"##,
            r##""".split"##,
            r##""   ".split"##,
            r##"'1-10,20'.split(/([-,])/)"##,
            r##"'hi there'.split(/\s*/).join(':')"##,
            r##"'hi there'.split(//).join(':')"##,
            r##""a,b,c,,,".split(/,/, 0)"##,
            r##""a,b,c,,,".split(/,/)"##,
            r##""a,b,c,d,e".split(/,/, 1)"##,
            r##""a,b,c,d,e".split(/,/, 2)"##,
            r##""a,b,c,d,e".split(/,/, 3)"##,
            r##""a,b,c,d,e".split(/,/, 4)"##,
            r##""a,b,c,d,e".split(/,/, 5)"##,
            r##""a,b,c,d,e".split(/,/, 6)"##,
            r##""a,b,c,d,e".split(/,/, 7)"##,
            r##""a,b,c,d,e".split(/,/, -1)"##,
            r##""foo\n".chomp"##,
            r##""foo\n".chomp("\n")"##,
            r##""foo\r\n".chomp("\r\n")"##,
            r##""string\n".chomp(nil)"##,
            r##""foo\r\n\n".chomp("")"##,
            r##""foo\n\r\n".chomp("")"##,
            r##""foo\n\r\r".chomp("")"##,
            // Default separator removes exactly one \n, \r\n, or \r
            r##""hello\n\n".chomp"##,
            r##""hello\r\n\r\n".chomp"##,
            r##""hello\r\r".chomp"##,
            r##""hello\n\r\n".chomp"##,
            r##""hello".chomp"##,
            r##"
        s = "foo\n"
        [s.chomp!, s]
        "##,
            r##"
        s = "foo\n"
        [s.chomp!("\n"), s]
        "##,
            r##"
        s = "foo\r\n"
        [s.chomp!("\r\n"), s]
        "##,
            r##"
        s = "string\n"
        [s.chomp!(nil), s]
        "##,
            r##"
        s = "foo\r\n\n"
        [s.chomp!(""), s]
        "##,
            r##"
        s = "foo\n\r\n"
        [s.chomp!(""), s]
        "##,
            r##"
        s = "foo\n\r\r"
        [s.chomp!(""), s]
        "##,
            // Zero-width regexp matches split between characters.
            r##""hello".split(//, 2)"##,
            r##""hello".split(//, -1)"##,
            r##""hello".split(//, 6)"##,
            r##""hello".split(//, 7)"##,
            // Captures (including empty ones) are kept in the result.
            r##""hi!".split(/()/)"##,
            r##""hi!".split(/()/, -1)"##,
            r##""hello".split(/(el)/)"##,
            r##""hello".split(/((el))()/)"##,
            r##""AabB".split(/([a-z])+/)"##,
            // Limit counts split substrings, not captures.
            r##""aBaBa".split(/(B)()()/, 2)"##,
            // Empty receiver: always [] (even with negative limit).
            r##""".split(%r!/+!, -1)"##,
            r##""".split(/x/, -1)"##,
            r##""".split"##,
            // AWK-mode collapses runs of whitespace; positive limit
            // keeps the unsplit remainder verbatim.
            r##"" now's  the time  ".split(' ')"##,
            r##"" now's  the time  ".split(' ', -1)"##,
            r##"" now's  the time  ".split(' ', 3)"##,
            r##""\t\n a\t\tb \n\r\r\nc\v\vd\v ".split(' ')"##,
            r##""a\x00a b".split(' ')"##,
            // A Regexp `/ /` is a literal-" " split (NOT AWK).
            r##"" now's  the time".split(/ /)"##,
            // `limit == 1` returns the whole string as one field.
            r##""a,b,c".split(",", 1)"##,
            r##""".split(",", 1)"##,
            // Default field separator falls back to `$;`.
            r##"
        begin
          $; = ","
          "x,y,z,,,".split(nil)
        ensure
          $; = nil
        end
        "##,
            r##"
        begin
          $; = ","
          "x,y,z,,,".split(nil, -1)
        ensure
          $; = nil
        end
        "##,
            // Limit larger than a C int raises RangeError.
            r##"begin; "a,b".split(" ", 2147483649); rescue RangeError; :range_error; end"##,
        ]);
    }

    #[test]
    fn to_i() {
        run_tests(&[
            r"'42581'.to_i",
            r"'-42581'.to_i",
            r"'_-42581'.to_i",
            r"'-_42581'.to_i",
            r"'-42_581'.to_i",
            r"'-42_58__1'.to_i",
            r"'4a5f1'.to_i(16)",
            r"'4258159248352010254587519982001542568633842205196875555'.to_i",
            r"'42581592483edrcs0254587519982001ipgomrn568633842205196875555'.to_i(36)",
            r"'42581592483edr_cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
            r"'42581592483edr__cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
            r"'-42581592483edr_cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
            r"'_-42581592483edr_cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
        ]);
        run_test_error(r"'42581'.to_i(-10)");
        run_test_error(r"'42581'.to_i(100)");
    }

    #[test]
    fn hex_oct_tof_case_group() {
        run_tests(&[
            r#""0x0a".hex"#,
            r#""ff".hex"#,
            r#""0xFF".hex"#,
            r#""-0x7f".hex"#,
            r#""+0x7f".hex"#,
            r#""  -0xFF".hex"#,
            r#""0".hex"#,
            r#""".hex"#,
            r#""xyz".hex"#,
            r#""10".hex"#,
            r#""CE".hex"#,
            r#""0xdeadbeef".hex"#,
            r#""77".oct"#,
            r#""0o77".oct"#,
            r#""077".oct"#,
            r#""-077".oct"#,
            r#""0x1f".oct"#,
            r#""-0x1f".oct"#,
            r#""0b1010".oct"#,
            r#""-0b1010".oct"#,
            r#""0d99".oct"#,
            r#""-0d99".oct"#,
            r#""0".oct"#,
            r#""".oct"#,
            r#""xyz".oct"#,
            // A (second) sign in the digit portion is invalid → 0.
            r#""0x-1".hex"#,
            r#""0x-10".hex"#,
            r#""+-5".hex"#,
            r#""-+5".hex"#,
            r#""+-5".oct"#,
            r#""0x-7".oct"#,
            r"'4285'.to_f",
            r"'-4285'.to_f",
            r"'428.55'.to_f",
            r"'-428.55'.to_f",
            r"'-428.55e12'.to_f",
            r"'-428.55e-12'.to_f",
            r"'RubyAndRust'.to_sym",
            r"'Jane12345'.intern",
            r"'AkrFj妖精u35]['.upcase",
            r"'AkrFj妖精u35]['.downcase",
            r"s = 'AkrFj妖精u35]['; [s.upcase!, s]",
            r"s = 'RUBY'; [s.upcase!, s]",
            r"s = 'AkrFj妖精u35]['; [s.downcase!, s]",
            r"s = 'rust'; [s.downcase!, s]",
            r"'hello'.capitalize",
            r"'HELLO'.capitalize",
            r"'hELLO'.capitalize",
            r"s = 'hello'; [s.capitalize!, s]",
            r"s = 'Hello'; [s.capitalize!, s]",
            r"'Hello'.swapcase",
            r"'hELLO'.swapcase",
            r"s = 'Hello'; [s.swapcase!, s]",
            r"s = 'hello'; [s.swapcase!, s]",
            r#""abc".casecmp("ABC")"#,
            r#""abc".casecmp("abd")"#,
            r#""abc".casecmp?("ABC")"#,
            r#""abc".casecmp?("abd")"#,
            r#""abc".casecmp(42)"#,
            r#""abc".casecmp?(42)"#,
        ]);
    }

    #[test]
    fn case_methods_option_group() {
        run_tests(&[
            // `:ascii` skips non-ASCII characters.
            r#""aßet".upcase(:ascii)"#,
            r#""ABCß".downcase(:ascii)"#,
            r#""aßet".capitalize(:ascii)"#,
            r#""aßET".swapcase(:ascii)"#,
            r#""i".upcase(:turkic)"#,
            r#""I".downcase(:turkic)"#,
            r#""İ".downcase(:turkic)"#,
            r#""aiS".swapcase(:turkic)"#,
            // `ß` folds to `ss` for downcase only.
            r#""ß".downcase(:fold)"#,
            r#""Straße".downcase(:fold)"#,
            // Lithuanian falls through to default mapping; combined with
            // turkic the turkic semantics apply.
            r#""i".upcase(:lithuanian)"#,
            r#""i".upcase(:lithuanian, :turkic)"#,
        ]);
    }

    #[test]
    fn case_methods_rejects_invalid_options() {
        run_test_error(r#""abc".upcase(:fold)"#);
        run_test_error(r#""abc".upcase(:weird)"#);
        run_test_error(r#""abc".downcase(:weird)"#);
        run_test_error(r#""i".upcase(:turkic, :ascii)"#);
        run_test_error(r#""i".upcase(:lithuanian, :ascii)"#);
        run_test_error(r#""abc".capitalize(:fold)"#);
        run_test_error(r#""abc".swapcase(:fold)"#);
    }

    /// The two tables behind `capitalize` and `swapcase` (#1955), rebuilt
    /// from the methods themselves and compared with CRuby's: every
    /// character whose titlecase is not its uppercase, and every one
    /// that swaps to something else than its upper- or its lowercase.
    /// All of them live in the BMP (the whole codepoint space was swept
    /// when the tables were generated).
    #[test]
    fn titlecase_tables_match() {
        assert!(super::TITLECASE.windows(2).all(|w| w[0].0 < w[1].0));
        assert!(super::SWAPCASE.windows(2).all(|w| w[0].0 < w[1].0));
        // A collection per safepoint makes the full scan an hour's work.
        let last = if cfg!(feature = "gc-stress") {
            "0x24F"
        } else {
            "0xFFFF"
        };
        run_test_once(&format!(
            r#"
            title = []; swap = []
            (0x80..{last}).each do |cp|
              next if cp >= 0xD800 && cp <= 0xDFFF
              s = [cp].pack("U")
              up = s.upcase
              cap = s.capitalize
              title << [cp, cap.unpack("U*")] if cap != up
              sw = s.swapcase
              swap << [cp, sw.unpack("U*")] if sw != (up != s ? up : s.downcase)
            end
            [title.size, swap.size, title, swap]
            "#
        ));
    }

    #[test]
    fn capitalize_sum_chars_count_group() {
        run_tests(&[
            // `ß` upcases to `SS`; capitalize keeps the first uppercase
            // and lowercases the rest of that multi-char expansion.
            r#""ß".capitalize"#,
            r#""ßeT".capitalize"#,
            r#"File.read("../LICENSE-MIT").sum"#,
            r#"File.read("../LICENSE-MIT").sum(11)"#,
            r#"
        str = "foo"
        [str.replace("bar"), str]
        "#,
            r#"
        "hello世界".chars
        "#,
            r#"
        x = []
        ["hello world".chars do |c| x << c.upcase end, x]
        "#,
            r#"
        x = []; res = "hello世界".each_char {|c| x << c.upcase }; [res, x]
        "#,
            r#"
        x = []; "hello世界".each_char.each_with_index {|c, i| x << c + i.to_s }; x
        "#,
            r#"'abcdefg'.count('c') "#,
            r#"'123456789'.count('2378') "#,
            r#"'123456789'.count('2378', '2378') "#,
        ]);
    }

    #[test]
    fn charset_ops_center_group() {
        run_tests(&[
            // Negation and a-z ranges, ASCII fast path.
            r#""hello, world".count("^a-z")"#,
            r#""hello, world".delete("^a-z")"#,
            r#""hello, world".tr("^a-z", "X")"#,
            // tr_s squeezes the *replacement region* — non-translated
            // chars in the middle break the run.
            r#""hello, world".tr_s("^a-z", "X")"#,
            // Multiple sets are intersected.
            r#""aeIou abcde".delete("a-y", "^x-z")"#,
            // Non-ASCII receivers fall back to the char-level slow path.
            r#""あいうあいう".count("あ")"#,
            r#""あいうあいう".delete("う")"#,
            r#""あいう".tr("あい", "AB")"#,
            r#""あいううあい".squeeze"#,
            // Non-ASCII chars in from-spec also force fallback.
            r#""hello".count("héllo")"#,
            // Pre-fix: `tr!("a","a")` returned nil because no byte's value
            // changed. CRuby reports modified whenever the from-set matched
            // any char — the new fast/slow paths follow that.
            r#"
              s = "aabb".dup
              [s.tr!("a", "a"), s]
            "#,
            r#"
              s = "a-b".dup
              [s.tr!("^a-z", "-"), s]
            "#,
            // tr_s: matched + squeezed run, no byte actually replaced.
            r#"
              s = "aabb".dup
              [s.tr_s!("a", "a"), s]
            "#,
            // No match still returns nil.
            r#"
              s = "aabb".dup
              [s.tr!("x", "y"), s]
            "#,
            r#"
              s = "abc".dup
              [s.tr!("^a-z", "X"), s]
            "#,
            // tr_s squeezes only the replacement region.
            r#""hello".tr_s("el", "ip")"#, // "hipo"
            r#""aXbXa".tr_s("a", "b")"#,   // "bXbXb" — X resets run
            r#""abcd".tr("abc", "AB")"#,   // "ABBd" — last_to fallback
            // Deletion via empty `to`.
            r#""aaabbb".tr_s("a", "")"#,
            // squeeze! returns nil when no run was collapsed.
            r#"
              s = "abcd".dup
              [s.squeeze!, s]
            "#,
            r#"
              s = "aabb".dup
              [s.squeeze!, s]
            "#,
            r#"
              s = "aabb".dup
              [s.squeeze!("a"), s]
            "#,
            // Fast path tags the result as the receiver's encoding.
            r#""hello".b.tr("e", "E").encoding.to_s"#,
            r#""hello".encode("US-ASCII").delete("aeiou").encoding.to_s"#,
            r#""hello".encode("US-ASCII").squeeze.encoding.to_s"#,
            r#""foo".center(10)"#,
            r#""foo".center(9)"#,
            r#""foo".center(8)"#,
            r#""foo".center(7)"#,
            r#""foo".center(3)"#,
            r#""foo".center(2)"#,
            r#""foo".center(1)"#,
            r#""foo".center(10, "*")"#,
        ]);
    }

    #[test]
    fn index_assign() {
        run_tests(&[
            r#"buf = "string"; buf[0]="!!"; buf"#,
            r#"buf = "string"; buf[1]="!!"; buf"#,
            r#"buf = "string"; buf[5]="!!"; buf"#,
        ]);
        run_test_error(r#"buf = "string"; buf[10]="!!"; buf"#);
        run_test(r#"buf = "string"; buf[-1]="!!"; buf"#);
        run_test_error(r#"buf = "string"; buf[-10]="!!"; buf"#);
        run_tests(&[
            r#"buf = "string"; buf[1,3]="!!"; buf"#,
            r#"buf = "string"; buf[-1,3]="!!"; buf"#,
            r#"buf = "string"; buf[-1,10]="!!"; buf"#,
        ]);
        run_test_error(r#"buf = "string"; buf[-100,100]="!!"; buf"#);
        run_tests(&[
            r#"buf = "string"; buf[3,10]="!!"; buf"#,
            r#"buf = "string"; buf[3,0]="!!"; buf"#,
        ]);
        run_test_error(r#"buf = "string"; buf[3,-1]="!!"; buf"#);
        run_tests(&[
            // Range indexing
            r#"buf = "string"; buf[1..3]="!!"; buf"#,
            r#"buf = "string"; buf[1...3]="!!"; buf"#,
            r#"buf = "string"; buf[3..-1]=""; buf"#,
            r#"buf = "string"; buf[-3..-1]="!!"; buf"#,
            r#"buf = "hello world"; rindex = buf.rindex("\n"); s = rindex ? buf[rindex+1..-1] : buf; buf[rindex ? rindex+1..-1 : 0..-1] = ""; buf"#,
        ]);
    }

    #[test]
    fn index_assign_binary_replacement() {
        // A replacement holding bytes >= 0x80 has to be spliced as bytes.
        // Routed through a Rust String it arrived as the *text* "\xFF",
        // four characters, and was spliced in literally.
        run_tests(&[
            r#"s = "\x00".b * 8; s[2, 4] = [255, 128, 64, 255].pack("C*"); s.bytes"#,
            r#"s = "\x00".b * 8; s[0] = 255.chr; s.bytes"#,
            r#"s = "\x00".b * 8; s[1..3] = [200, 201].pack("C*"); s.bytes"#,
            r#"s = "\x00".b * 8; s[2, 4] = [1, 2].pack("C*"); s.bytes"#,
            // A UTF-8 receiver demotes to ASCII-8BIT, as CRuby's does.
            r#"s = "abcdef"; s[2, 2] = [255, 128].pack("C*"); [s.bytes, s.encoding.to_s]"#,
            r#"s = "abcdef"; s["cd"] = [255, 128].pack("C*"); s.bytes"#,
            r#"s = "abcdef"; s[/cd/] = [255, 128].pack("C*"); s.bytes"#,
        ]);
    }

    #[test]
    fn index_assign_encoding_and_code_range() {
        // The result's encoding and code range are as much part of the
        // splice as its bytes: `valid_encoding?` and `ascii_only?` read
        // the code range, `length` counts characters under the encoding,
        // and the receiver's encoding has to survive a splice that does
        // not force it to change.
        run_tests(&[
            r#"s = "abcdef"; s[2, 2] = [255, 128].pack("C*"); [s.encoding.to_s, s.valid_encoding?, s.ascii_only?, s.length, s.bytes]"#,
            r#"s = "abcdef"; s[2, 2] = "AB".b; [s.encoding.to_s, s.ascii_only?, s.length, s.bytes]"#,
            r#"s = "\x00".b * 6; s[2, 2] = "\u3042"; [s.encoding.to_s, s.valid_encoding?, s.length, s.bytes]"#,
            r#"s = "\x00".b * 6; s[2, 2] = "xy"; [s.encoding.to_s, s.ascii_only?, s.length, s.bytes]"#,
            r#"s = "abcdef"; s[2, 2] = "\u3042".encode("EUC-JP"); [s.encoding.to_s, s.length, s.bytes]"#,
            r#"s = "abc".encode("EUC-JP"); s[1] = "z"; [s.encoding.to_s, s.ascii_only?, s.bytes]"#,
            r#"s = "abc"; s[3] = [255, 128].pack("C*"); [s.encoding.to_s, s.ascii_only?, s.bytes]"#,
            r#"s = "abcdef"; s[2, 2] = ""; [s.encoding.to_s, s.ascii_only?, s.length, s.bytes]"#,
            r#"begin; s = "\u3042\u3044".dup; s[1] = [255].pack("C*"); rescue => e; e.class.to_s; end"#,
        ]);
    }

    #[test]
    fn index_assign_to_str_replacement() {
        // The replacement is taken through `to_str`, and a binary string
        // handed back by it keeps its bytes just as a direct one does.
        run_tests(&[
            r#"class RA; def to_str; [255, 128].pack("C*"); end; end; s = "\x00".b * 6; s[2, 2] = RA.new; s.bytes"#,
            r#"class RB; def to_str; "XY"; end; end; s = "abcdef"; s[2, 2] = RB.new; [s, s.encoding.to_s]"#,
            r#"class RC; def to_str; [255, 128].pack("C*"); end; end; s = "abcdef"; s[2, 2] = RC.new; [s.encoding.to_s, s.bytes]"#,
            // Nothing to convert with still raises, as it did before.
            r#"begin; s = "abcdef"; s[2, 2] = 42; rescue => e; e.class.to_s; end"#,
        ]);
    }

    #[test]
    fn slice_bang_on_binary_receiver() {
        // `slice!` shares index_assign's byte-splice path.
        run_tests(&[
            r#"s = [0, 255, 128, 3].pack("C*"); r = s.slice!(1, 2); [r.bytes, r.encoding.to_s, s.bytes]"#,
            r#"s = [0, 255, 128, 3].pack("C*"); r = s.slice!(1); [r.bytes, s.bytes]"#,
            r#"s = [0, 255, 128, 3].pack("C*"); r = s.slice!(1..2); [r.bytes, s.bytes]"#,
        ]);
    }

    #[test]
    fn splice_keeps_a_broken_encoding() {
        // A splice that leaves the string invalid keeps the encoding
        // `compatible_encoding` negotiated: CRuby reports
        // `valid_encoding?` false rather than re-tagging it ASCII-8BIT,
        // which would also claim the result valid.
        run_tests(&[
            r#"s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s.bytesplice(1, 1, "z"); [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
            r#"s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s.bytesplice(1, 1, ""); [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
            // The same receiver through `[]=`, which splices the same way.
            r#"s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s[1] = "z"; [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
            // Negotiation still decides the encoding where it applies.
            r#"s = "abcdef".b; s.bytesplice(2, 2, "\u3042"); [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
            r#"s = "abcdef".dup; s.bytesplice(2, 2, [255, 128].pack("C*")); [s.encoding.to_s, s.bytes]"#,
            // And an incompatible pair still raises rather than demoting.
            r#"begin; s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s.bytesplice(1, 1, [255, 128].pack("C*")); rescue => e; e.class.to_s; end"#,
            // `bytesplice` keeps rejecting a non-boundary offset.
            r#"begin; s = "\u3042\u3044".dup; s.bytesplice(1, 1, "z"); rescue => e; e.class.to_s; end"#,
        ]);
    }

    #[test]
    fn index_assign_special_int_cases() {
        // CRuby permits `""[0] = "..."` (zero index on an empty
        // string) and `s[length] = "..."` (append at end).
        run_tests(&[r#"s = ""; s[0] = "bam"; s"#, r#"s = "abc"; s[3] = "d"; s"#]);
    }

    #[test]
    fn index_assign_string_index() {
        run_tests(&[
            r#"s = "abcde"; s["cd"] = "ghi"; s"#,
            r#"s = "abcde"; s["bcd"] = "f"; s"#,
            r#"s = "abcde"; s["cd"] = ""; s"#,
            // Multibyte source / replacement.
            r#"s = "ありgaとう"; s["ga"] = "が"; s"#,
            r#"s = "ありがとう"; s["が"] = "ga"; s"#,
            r#"s = "ありがとう"; s["が"] = "か"; s"#,
        ]);
        // Missing substring → IndexError.
        run_test_error(r#"s = "abcde"; s["g"] = "h""#);
    }

    #[test]
    fn index_assign_regexp() {
        run_tests(&[
            r#"s = "abc"; s[/b/] = "X"; s"#,
            r#"s = "abc"; s[/ab/] = "Z"; s"#,
            // Multibyte.
            r#"s = "ありgaとう"; s[/ga/] = "が"; s"#,
        ]);
        // No match → IndexError.
        run_test_error(r#"s = "hello"; s[/y/] = "bam""#);
        run_tests(&[
            // Capture-index form.
            r#"s = "aaa bbb ccc"; s[/a (bbb) c/, 1] = "ddd"; s"#,
            r#"s = "abcd"; s[/(a)(b)(c)(d)/, -2] = "e"; s"#,
        ]);
        // Out-of-range capture → IndexError, both positive and
        // negative-resolving-to-zero.
        run_test_error(r#"s = "aaa bbb ccc"; s[/a (bbb) c/,  2] = "ddd""#);
        run_test_error(r#"s = "aaa bbb ccc"; s[/a (bbb) c/, -2] = "ddd""#);
        // Optional capture that didn't participate → IndexError
        // before the replacement is applied.
        run_test(
            r#"
            s1 = "a b c"
            s2 = s1.dup
            ok = false
            begin
              s2[/a (b) (Z)?/, 2] = "d"
            rescue IndexError
              ok = true
            end
            [ok, s2]
            "#,
        );
    }

    #[test]
    fn sub_without_block_or_replacement_raises() {
        run_test_error(r#""abc".sub(/a/)"#);
        run_test_error(r#""abc".sub!(/a/)"#);
    }

    #[test]
    fn gsub_hash_reads_the_map_like_rb_hash_aref() {
        // `gsub(regex, Hash)` looks the matched text up the way CRuby's
        // `str_gsub` does — `rb_hash_aref`, then `rb_obj_as_string`:
        // the map is read directly (a redefined `Hash#[]`, on the class,
        // a subclass or a singleton, is never consulted), a miss runs
        // the hash's `default` (the stored value or the default proc
        // while `default` is the builtin, the redefinition otherwise),
        // and a non-String value goes through `to_s`. The plain shape
        // (builtin `default`, no default proc, String / nil values) is
        // matched in place with one `$~` for the last match; the rest
        // takes the generic path against a snapshot. Both must agree
        // with CRuby on every case here.
        run_tests(&[
            r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[ab]/, h)"##,
            r##"h = { "a" => "1", "b" => "2" }; s = +"abcab"; [s.gsub!(/[ab]/, h), s]"##,
            r##"h = { "a" => "1", "b" => "2" }; s = +"xyz"; [s.gsub!(/[ab]/, h), s, $~]"##,
            // `$~` after the scan: the last match, with its groups and
            // its Regexp.
            r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/(a)(b)?/, h); [$~.to_a, $&, $`, $', $1, $2, $~.pre_match, $~.regexp.source, Regexp.last_match(1)]"##,
            r##"h = { "a" => "1" }; "abcab" =~ /c/; "zzz".gsub(/[ab]/, h); $~"##,
            r##""a1b2".gsub(/([a-z])(\d)/, "a1" => "A", "b2" => "B"); [$1, $2, $~.begin(0), $~.end(0)]"##,
            // Misses: nil, a String default, a non-String default (to_s).
            r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[abc]/, h)"##,
            r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[abc]/, Hash.new("D").merge(h))"##,
            r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[abc]/, Hash.new(7).merge(h))"##,
            // Non-String values and a nil value.
            r##""abcab".gsub(/[ab]/, "a" => 1, "b" => :sym)"##,
            r##""abcab".gsub(/[ab]/, "a" => nil, "b" => "B")"##,
            // The default proc, including one that reads `$~` (the
            // generic path saves it per match) and one that mutates the
            // receiver (`RuntimeError: string modified`).
            r##""abcab".gsub(/[abc]/, Hash.new { |h, k| k.upcase * 2 })"##,
            r##""abc".gsub(/[ab]/, Hash.new { |h, k| $~ ? $~[0] * 2 : "nil" })"##,
            r##"s = +"abcab"; begin; s.gsub!(/[abc]/, Hash.new { |h, k| s << "!"; "X" }); rescue => e; e.class; end"##,
            // A redefined `[]` is ignored (subclass, singleton, `Hash`
            // itself); a redefined `default` is honoured on a miss.
            r##"class SubH < Hash; def [](k); "S#{k}"; end; end; "abcab".gsub(/[ab]/, SubH.new)"##,
            r##"class SubH2 < Hash; def [](k); "S#{k}"; end; end; h = SubH2.new; h["a"] = "1"; "abcab".gsub(/[ab]/, h)"##,
            r##"h = { "a" => "1", "b" => "2" }; def h.[](k); "G#{k}"; end; "abcab".gsub(/[ab]/, h)"##,
            r##"
            h = { "a" => "1", "b" => "2" }
            Hash.class_eval { alias_method :__orig_idx, :[]; def [](k); "R#{k}"; end }
            r = "abcab".gsub(/[abc]/, h)
            Hash.class_eval { alias_method :[], :__orig_idx }
            [r, "abcab".gsub(/[abc]/, h)]
            "##,
            r##"
            h = { "a" => "1", "b" => "2" }
            Hash.class_eval { alias_method :__orig_def, :default; def default(k = nil); "D#{k}"; end }
            r = "abcab".gsub(/[abc]/, h)
            Hash.class_eval { alias_method :default, :__orig_def }
            [r, "abcab".gsub(/[abc]/, h)]
            "##,
            r##"class SubD < Hash; def default(k); "D#{k}"; end; end; h = SubD.new; h["a"] = "1"; "abcab".gsub(/[abc]/, h)"##,
            r##"h = { "a" => "1" }; def h.default(k); "D#{k}"; end; "abcab".gsub(/[abc]/, h)"##,
            // Zero-width matches, multibyte subjects, identity keys,
            // long (buffer-sharing) keys.
            r##""abc".gsub(//, "" => "-")"##,
            r##""aab".gsub(/a*/, "aa" => "X", "" => "-")"##,
            r##""ぱabぱ".gsub(/[ぱa]/, "ぱ" => "P", "a" => "A")"##,
            r##""ぱb".gsub(/x*/, "" => "-").bytes"##,
            r##"h = { "a" => "1" }.compare_by_identity; "abc".gsub(/a/, h)"##,
            r##"k = "x" * 40; (k + "y" + k).gsub(/x+/, k => "K")"##,
            r##""\xff\xfeab".b.gsub(/a/n, "a" => "Z").bytes"##,
            r##"s = "abc".freeze; begin; s.gsub!(/a/, "a" => "b"); rescue => e; e.class; end"##,
        ]);
    }

    #[test]
    fn gsub_hash_single_byte_class_scan() {
        // A pattern that is one ASCII character from a fixed set (an
        // alternation of single characters, a bracket class, `\d` and
        // friends, case-folded under `i`) over an ASCII-only subject is
        // scanned with a byte table, never entering the regex engine;
        // `$~` still describes the last match. Patterns the recognizer
        // must decline (quantifiers, groups, `.`, anchors, POSIX
        // classes, `x` mode) and subjects it must decline (non-ASCII,
        // where a negated class matches whole characters) take the
        // engine, with the same answers.
        run_tests(&[
            r##"s = '{"a":"<b>&c</b>"}'; [s.gsub(/>|<|&/, ">" => "G", "<" => "L", "&" => "A"), $~.to_a, $~.begin(0), $~.regexp.source]"##,
            r##""aAbBcC".gsub(/[ab]/i, "a" => "1", "A" => "2", "b" => "3", "B" => "4")"##,
            r##""aAbB".gsub(/a|B/i, "a" => "1", "A" => "2", "b" => "3", "B" => "4")"##,
            r##""a1b22c".gsub(/\d/, "1" => "one", "2" => "two")"##,
            r##""a1b2".gsub(/\D/, "a" => "A")"##,
            r##""a b\tc\nd".gsub(/\s/, " " => "_", "\t" => "T", "\n" => "N")"##,
            r##""a-b*c d/e".gsub(/[^*\-.0-9A-Z_a-z]/, " " => "%20", "/" => "%2F")"##,
            r##""a bücあ".gsub(/[^*\-.0-9A-Z_a-z]/, " " => "%20", "ü" => "U", "あ" => "A")"##,
            r##""aüb".gsub(/[^a-z]/, {})"##,
            r##""a.b-c]d[e\\f".gsub(/[\.\-\]\[\\]/, "." => "1", "-" => "2", "]" => "3", "[" => "4", "\\" => "5")"##,
            r##""a-z_".gsub(/[a-]/, "a" => "A", "-" => "D")"##,
            r##""A\x02b".gsub(/\x41|\x2/, "A" => "x", "\x02" => "y")"##,
            r##""a b".gsub(/a | b/x, "a" => "1", "b" => "2")"##,
            r##""aab".gsub(/a+/, "aa" => "X", "a" => "Y")"##,
            r##""ab".gsub(/(a)/, "a" => "X"); [$1, $~.to_a]"##,
            r##""a\nb".gsub(/./, "a" => "1", "b" => "2")"##,
            r##""a1".gsub(/[[:alpha:]]/, "a" => "X")"##,
            r##""aa".gsub(/^a/, "a" => "X")"##,
            r##""".gsub(/a/, "a" => "X")"##,
            r##""xyz".gsub(/[ab]/, "a" => "X"); $~"##,
            r##""a-b-c".gsub(/-/, "-" => "+"); [$~.begin(0), $~.end(0), $`, $', $&]"##,
            r##"s = "a-b".freeze; begin; s.gsub!(/-/, "-" => "+"); rescue => e; e.class; end"##,
            r##"("<" * 20 + ">" * 20).gsub(/<|>/, "<" => "L", ">" => "G")"##,
            r##""aé".gsub(/[aé]/, "a" => "1", "é" => "2")"##,
            r##""a".gsub(/a/, "a" => "é").encoding.to_s"##,
            // A BINARY replacement with non-ASCII content: the result
            // takes its encoding (`splice_all`).
            r##"r = "a-b".gsub(/-/, "-" => "\xff".b); [r.bytes, r.encoding.to_s]"##,
            r##"r = "a-b".gsub(/-/, "-" => "\xff".b, "b" => "c"); [r.bytes, r.encoding.to_s]"##,
            r##"begin; "a-bé".gsub(/-/, "-" => "\xff".b); rescue => e; e.class; end"##,
        ]);
    }

    #[test]
    fn gsub_without_block_succ_group() {
        run_tests(&[
            r#"e = "abca".gsub(/a/); e.is_a?(Enumerator)"#,
            r#""abca".gsub(/a/).to_a"#,
            r#""abca".gsub!(/a/).to_a"#,
            r#####"
        [
            "aa".succ,
            "88".succ.succ,
            "99".succ,
            "９９".succ,
            "z９9".succ,
            "zz".succ,
            "ZZ".succ,
            "ＺＺ".succ,
            "ｚｚ".succ,
            "Ｚｚ".succ,
            "Ｚ＃ｚ".succ,
            "a9".succ,
            "-9".succ,
            "9".succ,
            "09".succ,
            "1.9.9".succ,
            "v9.9.9".succ,
            ".".succ,
            "".succ,
            "AZ".succ,
            "1##9".succ,
            "1&&Z".succ,
            "z&&Z".succ,
            "Ρ".succ,
            "を".succ,
            "9Zz9".succ,
            "###".succ
        ]"#####,
            r#"12.times.reduce("ン"){|c|c.succ}"#,
        ]);
    }

    #[test]
    fn pack_unpack() {
        run_tests(&[
            r#"
        [
            "\x00\x01\x02\x03\x04\x05\x06\x07\x08".unpack('csl'),
            "\x00\x01\x02\x03\x04\x05\x06".unpack1('q'),
            "\x00\x01\x02\x03\x04\x05\x06".unpack1('Q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07".unpack1('q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07".unpack1('Q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07\x08".unpack1('q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07\x08".unpack1('Q'),
            "\x00\x01\x02".unpack1('l'),
            "\x00\x01\x02".unpack1('L'),
            "\x00\x01\x02\x03".unpack1('l'),
            "\x00\x01\x02\x03".unpack1('L'),
            "\x00\x01\x02\x03\x04".unpack1('l'),
            "\x00\x01\x02\x03\x04".unpack1('L'),
            "\x00".unpack1('s'),
            "\x00".unpack1('S'),
            "\x00\x01".unpack1('s'),
            "\x00\x01".unpack1('S'),
            "\x00\x01\x02".unpack1('s'),
            "\x00\x01\x02".unpack1('S'),
            "\x00".unpack1('c'),
            "\x00".unpack1('C'),
            "\x00\x01".unpack1('c'),
            "\x00\x01".unpack1('C'),
            "\x01\xFE".unpack1("c*"),
            "Ruby".unpack("c*"),
            "Ruby".unpack1("c*"),
            "戦闘妖精雪風".unpack("c*"),
            "戦闘妖精雪風".unpack1("c*"),
            "\x01\xFE".unpack1("C*"),
            "Ruby".unpack("C*"),
            "Ruby".unpack1("C*")
        ]"#,
            r#"
        [
            "\x01\xFE".unpack("c*"),
            [1, -2].pack("c*"),
            [1, 254].pack("c*"),
            "\x01\xFE".unpack("C*"),
            [1, -2].pack("C*"),
            [1, 254].pack("C*"),
            "\x01\x02\xFE\xFD".unpack("s*"),
            [513, 65022].pack("s*"),
            [513, -514].pack("s*"),
            "\x01\x02\xFE\xFD".unpack("s*"),
            [258, 65277].pack("s*"),
            [258, -259].pack("s*"),
            [0,1,-1,32767,-32768,65535].pack("n*"),
            "\x00\x00\x00\x01\xFF\xFF\x7F\xFF\x80\x00\xFF\xFF".unpack("n*"),
            [0,1,-1].pack("N*"),
            "\x00\x00\x00\x00\x00\x00\x00\x01\xFF\xFF\xFF\xFF".unpack("N*"),
            [97, 98].pack("CxC"),
            [97, 98].pack("Cx3C"),
            [97, 98].pack("Cx*C"),
            "abc".unpack("CxC"),
            [97, 98, 99].pack("CCXC"),
            "abcdef".unpack("x*XC"),
            "\x01\xFE".unpack("h*"),
            "\x01\xFE".unpack("h3"),
            "\x01\xFE".unpack("H*"),
            "\x01\xFE".unpack("H3"),
            [0,1,65535].pack("v*"),
            "\x01\x00\xFF\x7F\x00\x80".unpack("v*"),
            [0,1,4294967295].pack("V*"),
            "\x01\x00\x00\x00\xFF\xFF\xFF\x7F\x00\x00\x00\x80".unpack("V*"),
            [0x1234].pack("v"),
            [0x12345678].pack("V")
        ]"#,
        ]);

        run_test_error(r#""abc".unpack("Cx3C")"#);
    }

    #[test]
    fn unpack1g_dump_group() {
        run_tests(&[
            r#"'a'.b.encoding.inspect"#,
            r#""abc\r\n\f\x70'\b10\\\"魁\u1234".dump"#,
            r#""abc\r\n\f\x80'\b10\\\"魁\u1234".b"#,
        ]);
    }

    #[test]
    fn unpack1_offset() {
        run_tests(&[
            r#""\x01\x02\x03\x04\x05\x06\x07\x08".unpack1("L", offset: 4)"#,
            r#""\x01\x02\x03\x04\x05\x06\x07\x08".unpack1("L", offset: 0)"#,
            r#""\x01\x02\x03\x04\x05\x06\x07\x08".unpack("CC", offset: 2)"#,
            r#""\x01\x02\x03\x04".unpack1("L")"#,
            r#""\x01\x02".unpack("CC")"#,
        ]);
        run_test_error(r#""\x01\x02\x03".unpack1("C", offset: 10)"#);
        run_test_error(r#""\x01\x02\x03".unpack("C", offset: -1)"#);
        // CRuby distinguishes the negative-offset message from the
        // out-of-range one.
        run_tests(&[
            r#"begin; "a".unpack("C", offset: -1); rescue ArgumentError => e; e.message; end"#,
            r#"begin; "a".unpack("C", offset: 5); rescue ArgumentError => e; e.message; end"#,
        ]);
    }

    #[test]
    fn pack_unpack_float() {
        run_tests(&[
            r#"[1.5].pack("E")"#,
            r#"[1.5].pack("E").unpack1("E")"#,
            r#"[1.5, -2.25, 0.0].pack("E*").unpack("E*")"#,
            r#"[1.5].pack("e")"#,
            r#"[1.5].pack("e").unpack1("e")"#,
            r#"[1.5, -2.25].pack("e*").unpack("e*")"#,
            r#"[1.5].pack("G")"#,
            r#"[1.5].pack("G").unpack1("G")"#,
            r#"[1.5].pack("g")"#,
            r#"[1.5].pack("g").unpack1("g")"#,
            r#"[3.14].pack("d").unpack1("d")"#,
            r#"[3.14].pack("D").unpack1("D")"#,
            r#"[3.14].pack("f").unpack1("f")"#,
            r#"[3.14].pack("F").unpack1("F")"#,
        ]);
    }

    #[test]
    fn string_bytesplice() {
        run_tests(&[
            // bytesplice(index, length, str)
            r#"s = "hello world"; s.bytesplice(5, 1, "---"); s"#,
            r#"s = "hello"; s.bytesplice(0, 1, "H"); s"#,
            r#"s = "hello"; s.bytesplice(5, 0, " world"); s"#,
            r#"s = "hello world"; s.bytesplice(-5, 5, "WORLD"); s"#,
            // bytesplice(index, length, str, str_index, str_length)
            r#"s = "hello world"; s.bytesplice(0, 5, "HELLO WORLD", 0, 5); s"#,
            r#"s = "hello world"; s.bytesplice(6, 5, "BEAUTIFUL WORLD", 10, 5); s"#,
            // bytesplice(range, str)
            r#"s = "hello world"; s.bytesplice(0..4, "HELLO"); s"#,
            r#"s = "hello world"; s.bytesplice(0...5, "HELLO"); s"#,
            // bytesplice(range, str, str_range)
            r#"s = "hello world"; s.bytesplice(0..4, "HELLO WORLD", 0..4); s"#,
            // return value is self
            r#"s = "hello"; r = s.bytesplice(0, 1, "H"); r.equal?(s)"#,
            // negative index
            r#"s = "hello"; s.bytesplice(-5, 5, "HELLO"); s"#,
            // insert at end
            r#"s = "hello"; s.bytesplice(5, 0, "!"); s"#,
            // UTF-8 splice at character boundary
            r#"s = "あいう"; s.bytesplice(0, 3, "X"); s"#,
            r#"s = "あいう"; s.bytesplice(3, 3, "X"); s"#,
            r#"s = "あいう"; s.bytesplice(6, 3, "え"); s"#,
            // UTF-8 splice at boundary, replace with ASCII
            r#"s = "あいう"; s.bytesplice(3, 3, "B"); s"#,
        ]);
        // UTF-8 + ASCII-8BIT (ascii-only) at char boundary
        run_test(
            r##"
            s = "あいう"
            s.bytesplice(0, 3, "AB".force_encoding("ASCII-8BIT"))
            [s, s.encoding == Encoding::UTF_8]
        "##,
        );
        // ASCII-8BIT string: no boundary check, splice freely
        run_test(
            r##"
            s = "\xe3\x81\x82\xe3\x81\x84".force_encoding("ASCII-8BIT")
            s.bytesplice(1, 2, "AB")
            s.bytes.to_a
        "##,
        );
        // src string UTF-8, valid boundary in src range
        run_test(r#"s = "hello"; s.bytesplice(0, 5, "あいう", 0, 3); s"#);
        // bytesplice(range, str, str_range) with valid boundaries
        run_test(r#"s = "hello"; s.bytesplice(0..4, "あいう", 0..2); s"#);
    }

    #[test]
    fn string_bytesplice_boundary_error() {
        // UTF-8: start offset not on character boundary
        run_test_error(r#"s = "あいう"; s.bytesplice(1, 2, "X")"#);
        // UTF-8: end offset not on character boundary
        run_test_error(r#"s = "あいう"; s.bytesplice(0, 2, "X")"#);
        // UTF-8 range form: start not on boundary
        run_test_error(r#"s = "あいう"; s.bytesplice(1..2, "X")"#);
        // UTF-8 range form: end not on boundary
        run_test_error(r#"s = "あいう"; s.bytesplice(0..1, "X")"#);
        // src string UTF-8: non-boundary in src range (index, length form)
        run_test_error(r#"s = "hello"; s.bytesplice(0, 5, "あいう", 1, 2)"#);
        // src string UTF-8: non-boundary in src range (range form)
        run_test_error(r#"s = "hello"; s.bytesplice(0..4, "あいう", 1..2)"#);
        // wrong number of arguments (1 arg)
        run_test_error(r#""hello".bytesplice("x")"#);
        // wrong number of arguments (4 args)
        run_test_error(r#""hello".bytesplice(0, 1, "x", 0)"#);
        // Range with negative end (exclude_end=false)
        run_test(r#"s = "hello world"; s.bytesplice(0..-6, "HELLO"); s"#);
        run_test(r#"s = "hello world"; s.bytesplice(0..-1, "BYE"); s"#);
        // Range with negative end (exclude_end=true)
        run_test(r#"s = "hello world"; s.bytesplice(0...-6, "HELLO"); s"#);
        run_test(r#"s = "hello world"; s.bytesplice(0...-1, "HELLO"); s"#);
        // Negative end resolves to < start => len=0 (insert)
        run_test(r#"s = "hello"; s.bytesplice(0..-7, "X"); s"#);
        run_test(r#"s = "hello"; s.bytesplice(0...-7, "X"); s"#);
        run_test(r#"s = "hello"; s.bytesplice(0..-100, "X"); s"#);
        // Negative start out of range => RangeError
        run_test_error(r#"s = "hello"; s.bytesplice(-100..-1, "X")"#);
        // bytesplice(range, str, str_range) with negative end in str_range
        run_test(r#"s = "hello world"; s.bytesplice(0..4, "HELLO WORLD", 0..-7); s"#);
        run_test(r#"s = "hello world"; s.bytesplice(0..4, "HELLO WORLD", 0...-7); s"#);
        // str_range with very negative end => len=0
        run_test(r#"s = "hello world"; s.bytesplice(0..4, "ABCDE", 0..-100); s"#);
        // str_range with negative start out of range => RangeError
        run_test_error(r#"s = "hello"; s.bytesplice(0..4, "AB", -100..-1)"#);
    }

    #[test]
    fn string_casecmp() {
        run_tests(&[
            // string_casecmp_invalid_utf8
            r#""\xc3".casecmp("\xe3")"#,
            r#""\xc3".casecmp("\xc3")"#,
            r#""a".casecmp("A")"#,
            r#""abc".casecmp("ABC")"#,
            // string_casecmp_p_encoding
            // Binary vs binary: ASCII-only case-insensitive comparison
            r#""\x41".b.casecmp?("\x61".b)"#,
            // Binary vs binary: non-ASCII bytes are compared as-is
            r#""\xC3".b.casecmp?("\xE3".b)"#,
            // Binary vs UTF-8: incompatible encodings return nil
            r#""\xC3".b.casecmp?("abc")"#,
            // UTF-8 vs UTF-8: Unicode case folding
            r#""ä".casecmp?("Ä")"#,
        ]);
    }

    /// `#casecmp?` compares *folded* text, and `#downcase(:fold)` is
    /// what folds it (#1425). Folding is not lowercasing: `ß` and `ss`
    /// are the same string, both sigmas fold to one, and the micro sign
    /// folds to mu — 297 characters where `char::to_lowercase` is not
    /// the answer.
    #[test]
    fn string_case_folding() {
        let mut v: Vec<String> = vec![];
        // A character from each shape the table has: an expansion, a
        // one-for-one remap, a decomposition, and the sigmas.
        for cp in [
            0xDF, 0xB5, 0x149, 0x17F, 0x1F0, 0x345, 0x390, 0x3B0, 0x3C2, 0x3C3, 0x1E9E, 0x1C4,
            0x1C5, 0x1C6, 0xFB00, 0xFB05, 0xFB06, 0xFB17, 0x130, 0x131, 0x4D0,
        ] {
            v.push(format!(
                r#"[0x{cp:X}].pack("U").downcase(:fold).codepoints"#
            ));
            v.push(format!(r#"[0x{cp:X}].pack("U").downcase.codepoints"#));
            v.push(format!(r#"[0x{cp:X}].pack("U").upcase.codepoints"#));
        }
        for (a, b) in [
            (r"ss", r"ß"),
            (r"SS", r"ß"),
            (r"ẞ", r"ß"),
            (r"µ", r"μ"),
            (r"ς", r"σ"),
            (r"ﬀ", r"ff"),
            (r"straße", r"STRASSE"),
            (r"abc", r"ABC"),
            (r"abc", r"abd"),
        ] {
            v.push(format!(r#""{a}".casecmp?("{b}")"#));
            v.push(format!(r#""{b}".casecmp?("{a}")"#));
            v.push(format!(r#""{a}".casecmp("{b}")"#));
        }
        let refs: Vec<&str> = v.iter().map(|s| s.as_str()).collect();
        run_tests(&refs);
    }

    /// A grapheme cluster is a run of *characters* (#1425): the bytes
    /// that spell them are the encoding's business, and a byte that
    /// spells none stands alone.
    #[test]
    fn string_grapheme_clusters_broken_and_wide() {
        run_tests(&[
            // A byte that is not a character is its own cluster…
            r#"[0xA4].pack("C").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
            r#"[0x61, 0xFF, 0x62].pack("C*").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
            // …but a sequence that merely ran out of bytes is nobody's:
            // the walk stops there, as CRuby's does.
            r#"[0x61, 0xC3].pack("C*").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
            r#"[0x07, 0xE4, 0xBB].pack("C*").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
            r#"[0x5D, 0x9E, 0x09, 0x46, 0xC3, 0xCC].pack("C*").force_encoding("UTF-8")
                 .each_grapheme_cluster.to_a.map(&:bytes)"#,
            // The wide encodings cluster like UTF-8 and hand back their
            // own code units: the flag is one cluster of six characters.
            r#"%w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE].map { |e|
                 [0x61, 0x62, 0x1F3F3, 0xFE0F, 0x200D, 0x1F308, 0x1F43E].pack("U*").encode(e)
                   .grapheme_clusters.map(&:bytesize)
               }"#,
            r#"s = [0x61, 0x62, 0x1F3F3, 0xFE0F, 0x200D, 0x1F308, 0x1F43E].pack("U*")
               s.encode("UTF-16LE").grapheme_clusters.map { |c| c.encode("UTF-8") } ==
                 s.grapheme_clusters"#,
            // A code unit cut short at the end is nobody's cluster, and
            // neither is a high surrogate whose low half went with it —
            // the same "it merely ran out of bytes" rule the UTF-8 walk
            // follows, one and two levels up.
            r#"%w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE].map { |e|
                 b = [0x61, 0x1F3F3].pack("U*").encode(e).bytes
                 (1..3).map { |cut| b[0, b.size - cut].pack("C*").force_encoding(e)
                                     .grapheme_clusters.map(&:bytesize) }
               }"#,
            r#"[0x61, 0x00, 0x62].pack("C*").force_encoding("UTF-16LE")
                 .grapheme_clusters.map(&:bytes)"#,
            r#"[0x61, 0, 0, 0, 0x62].pack("C*").force_encoding("UTF-32LE")
                 .grapheme_clusters.map(&:bytes)"#,
            // …and a pure-ASCII Emacs-Mule string, whose length is its
            // byte count and needs no walk at all.
            r#"s = "a\tb\n".dup.force_encoding("Emacs-Mule")
               [s.length, s.valid_encoding?, s.chars, s.scrub("?").bytes]"#,
            r#"e = "".dup.force_encoding("Emacs-Mule"); [e.length, e.valid_encoding?]"#,
            // A *lone* surrogate is deliberately not pinned here: CRuby
            // re-syncs its UTF-16 walk a byte at a time there, so it
            // answers `[[0], [216, 97]]` for `00 D8 61 00` and drops
            // the last byte. Nothing depends on that, and no spec
            // covers it.
        ]);
    }

    #[test]
    fn string_casecmp_p_invalid_utf8() {
        // `"\xc3"` is a UTF-8 tagged string with an invalid byte sequence
        // (matching CRuby's source-encoding semantics), so casecmp? raises
        // ArgumentError just as CRuby does.
        run_test_error(r#""\xc3".casecmp?("\xc3")"#);
        run_test_error(r#""\xc3".casecmp?("\xe3")"#);
        run_test(r#""a".casecmp?("A")"#);
        run_test(r#""abc".casecmp?("ABC")"#);
    }

    #[test]
    fn string_xnn_literal_is_utf8() {
        run_tests(&[
            // Source-file `\xNN` escapes inherit the source (UTF-8) encoding
            // regardless of whether the resulting bytes form valid UTF-8,
            // matching CRuby.
            r#""\xC3\xA9".encoding.name"#,
            r#""\xC3\xA9".valid_encoding?"#,
            r#""\xA9".encoding.name"#,
            r#""\xA9".valid_encoding?"#,
            r#""\xe3\x81\x82".encoding.name"#,
            r#""\xe3\x81\x82".valid_encoding?"#,
        ]);
    }

    #[test]
    fn string_multibyte_char_boundary_check() {
        run_tests(&[
            // é (UTF-8 0xC3 0xA9) is a single character; start_with?/end_with?
            // on a mid-character byte must return false even though the byte
            // literally matches.
            r#""\xC3\xA9".start_with?("\xC3")"#,
            r#""\xC3\xA9".end_with?("\xA9")"#,
            // 3-byte sequence for あ (UTF-8 0xE3 0x81 0x82)
            r#""\xe3\x81\x82".end_with?("\x82")"#,
            r#""\xe3\x81\x82".start_with?("\xe3")"#,
            // Full-character match still succeeds.
            r#""\xC3\xA9".start_with?("\xC3\xA9")"#,
            r#""\xC3\xA9".end_with?("\xC3\xA9")"#,
        ]);
    }

    #[test]
    fn string_index_at_end() {
        run_tests(&[
            r#""blablabla".index("", 9)"#,
            r#""blablabla".index("", 10)"#,
            r#""abc".index("", 3)"#,
            r#""abc".index("", 0)"#,
        ]);
    }

    #[test]
    fn string_rindex_zero_width() {
        run_tests(&[
            r#""blablabla".rindex(/.{0}/)"#,
            r#""blablabla".rindex(/.*/)"#,
            r#""hello".rindex(/.{0}/)"#,
        ]);
    }

    #[test]
    fn string_rindex_string() {
        run_tests(&[
            // string_rindex_string_basic
            r#""hello".rindex("l")"#,
            r#""hello".rindex("ll")"#,
            r#""hello".rindex("z")"#,
            r#""ababab".rindex("ab")"#,
            r#""hello".rindex("hello")"#,
            // Long haystack with many occurrences: the previous
            // implementation paid a regex match per char boundary.
            r#"("foo bar baz " * 50).rindex("bar")"#,
            // string_rindex_string_with_pos
            // pos clamps the maximum match-start position.
            r#""hello".rindex("l", 2)"#,
            r#""hello".rindex("l", 1)"#,
            r#""hello".rindex("l", 100)"#,    // positive clamp
            r#""hello".rindex("hello", -1)"#, // negative-but-in-range
            r#""hello".rindex("a", -100)"#,   // negative overflow → nil
            r#""ababab".rindex("ab", 3)"#,
            // string_rindex_string_empty_needle
            // Empty needle returns `pos` (capped at char_len).
            r#""hello".rindex("")"#,
            r#""hello".rindex("", 3)"#,
            r#""hello".rindex("", 100)"#,
            r#""".rindex("")"#,
            // string_rindex_string_utf8
            // Char-level positions on multibyte strings.
            r#""あいうあいう".rindex("いう")"#,
            r#""あいうあいう".rindex("いう", 2)"#,
            r#""あいうあいう".rindex("い")"#,
            // Match at the start.
            r#""あいう".rindex("あ")"#,
        ]);
    }

    #[test]
    fn string_rindex_string_invalid_utf8() {
        // CRuby allows String needles on broken-UTF-8 receivers (only
        // the Regexp path raises): the search runs on encoding-aware
        // character boundaries, counting each broken byte as one char.
        run_tests(&[
            r#""\xC3".dup.force_encoding("UTF-8").rindex("a")"#,
            r#""ab\xC3cd".dup.force_encoding("UTF-8").rindex("c")"#,
        ]);
    }

    #[test]
    fn string_split_invalid_utf8() {
        run_test_error(r#""\xDF".force_encoding("UTF-8").split"#);
        run_test_error(r#""\xDF".force_encoding("UTF-8").split(":")"#);
    }

    #[test]
    fn implicit_to_str_include() {
        run_test(
            r#"
            class MyStr
              def to_str
                "world"
              end
            end
            "hello world".include?(MyStr.new)
            "#,
        );
    }

    #[test]
    fn implicit_to_str_start_with() {
        run_test(
            r#"
            class MyStr
              def to_str
                "hel"
              end
            end
            "hello".start_with?(MyStr.new)
            "#,
        );
    }

    #[test]
    fn implicit_to_str_end_with() {
        run_test(
            r#"
            class MyStr
              def to_str
                "llo"
              end
            end
            "hello".end_with?(MyStr.new)
            "#,
        );
    }

    #[test]
    fn to_int_conversion() {
        run_test(
            r#"
            class MyInt
              def to_int
                3
              end
            end
            "abc" * MyInt.new
            "#,
        );
        run_test(
            r#"
            class MyInt
              def to_int
                10
              end
            end
            "hello".ljust(MyInt.new, ".")
            "#,
        );
        run_test(
            r#"
            class MyInt
              def to_int
                10
              end
            end
            "hello".center(MyInt.new, ".")
            "#,
        );
        run_test(
            r#"
            class MyInt
              def to_int
                1
              end
            end
            "hello".getbyte(MyInt.new)
            "#,
        );
    }

    #[test]
    fn succ_bang_pack_group() {
        run_tests(&[
            r#"s = "a"; s.succ!; s"#,
            r#"s = "az"; s.succ!; s"#,
            r#"s = "zz"; s.succ!; s"#,
            r#"s = "9"; s.succ!; s"#,
            r#""hello".insert(0, "X")"#,
            r#""hello".insert(2, "X")"#,
            // pack 'a' — null padded
            r#"["abc"].pack("a")"#,
            r#"["abc"].pack("a3")"#,
            r#"["abc"].pack("a5")"#,
            r#"["abc"].pack("a*")"#,
            r#"["a", "b"].pack("a3a3")"#,
            // unpack 'a' — raw bytes
            r#""abc\0\0".unpack("a3")"#,
            r#""abc\0\0".unpack("a*")"#,
            r#""abc\0\0".unpack("a5")"#,
            r#""abc".unpack("a")"#,
            r#""abcdef".unpack("a3a3")"#,
            // pack 'A' — space padded
            r#"["abc"].pack("A")"#,
            r#"["abc"].pack("A3")"#,
            r#"["abc"].pack("A5")"#,
            r#"["abc"].pack("A*")"#,
            // unpack 'A' — strips trailing spaces and nulls
            r#""abc  ".unpack("A5")"#,
            r#""abc\0\0".unpack("A5")"#,
            r#""abc  ".unpack("A*")"#,
            r#""abc".unpack("A")"#,
            // pack 'Z' — null-terminated
            r#"["abc"].pack("Z")"#,
            r#"["abc"].pack("Z5")"#,
            r#"["abc"].pack("Z*")"#,
            // unpack 'Z' — stops at null
            r#""abc\0def".unpack("Z*")"#,
            r#""abc\0def".unpack("Z3")"#,
            r#""abc\0def".unpack("Z5")"#,
            // Base64
            r#"["hello"].pack("m")"#,
            r#"["hello"].pack("m0")"#,
            r#"["hello"].pack("m").unpack("m")"#,
            r#"[""].pack("m")"#,
            r#"["a"].pack("m")"#,
            r#"["ab"].pack("m")"#,
            r#"["abc"].pack("m")"#,
            // MIME quoted-printable
            r#"["hello"].pack("M")"#,
            r#"["hello=world"].pack("M")"#,
            r#"["hello"].pack("M").unpack("M")"#,
            // UU encoding
            r#"["hello"].pack("u")"#,
            r#"["hello"].pack("u").unpack("u")"#,
            r#"["abc"].pack("u")"#,
            // BER compressed integer
            r#"[0].pack("w")"#,
            r#"[127].pack("w")"#,
            r#"[128].pack("w")"#,
            r#"[16384].pack("w")"#,
            r#"[0, 127, 128, 16384].pack("w*")"#,
            r#"[0, 127, 128, 16384].pack("w*").unpack("w*")"#,
            r#""\x00\x7f\x81\x00\x81\x80\x00".unpack("w*")"#,
        ]);
    }

    #[test]
    fn pack_unpack_at_pos() {
        // @ template (AtPos) in pack and unpack
        run_test_no_result_check(
            r#"
            packed = [65].pack("C@3")
            raise "expected 3 bytes" unless packed.bytesize == 3
            raise "expected 65 at pos 0" unless packed.bytes[0] == 65
            "#,
        );
    }

    #[test]
    fn pack_template_huge_count_raises_rangeerror() {
        // security/cve_2018_8778: an overflow-scale count in a pack/unpack
        // template raises RangeError "pack length too big" (CRuby caps the
        // count at a C long). Previously the unchecked digit accumulation
        // overflowed usize and aborted the process via a non-unwinding
        // panic. In-range templates keep working.
        run_test(
            r#"
            r = []
            [["@99999999999999999999999999", :unpack],
             ["a99999999999999999999999999", :unpack],
             ["@18446744073709551615",       :unpack]].each do |tmpl, _|
              begin
                "a".unpack(tmpl)
                r << :no_raise
              rescue RangeError => e
                r << e.message
              end
            end
            begin
              [1].pack("C99999999999999999999999999")
              r << :no_raise
            rescue RangeError => e
              r << e.message
            end
            r << "ab".unpack("@1a1")
            r
            "#,
        );
    }

    #[test]
    fn pack_template_comments() {
        // # starts a comment until end of line
        run_test(r#"[65, 66].pack("C # first byte\nC")"#);
    }

    #[test]
    fn pack_template_whitespace() {
        // Whitespace in templates is ignored
        run_test(r#"[65, 66].pack("C C")"#);
    }

    #[test]
    fn pack_pointer_error() {
        // p/P should raise an error
        run_test_error(r#"[1].pack("p")"#);
        run_test_error(r#"[1].pack("P")"#);
    }

    #[test]
    fn pack_unpack_j_big_m_group() {
        run_tests(&[
            // j/J templates (intptr_t / uintptr_t, same as q/Q on x86-64)
            r#"[42].pack("j").unpack1("j")"#,
            r#"[42].pack("J").unpack1("J")"#,
            r#"[-1].pack("j").unpack1("j")"#,
            // M unpack: =\n is a soft line break (removed)
            r#""hello=\nworld".unpack("M")"#,
            // =\r\n is also a soft line break
            r#""hello=\r\nworld".unpack("M")"#,
            // =\r alone is NOT a soft line break (kept as-is)
            r#""hello=\rworld".unpack("M")"#,
            // =XX hex decoding
            r#""=41=42=43".unpack("M")"#,
            // Mixed content
            r#""line1=\r\nline2=\nline3".unpack("M")"#,
        ]);
    }

    #[test]
    fn to_str_coercion() {
        // String.new calls to_str
        run_test(
            r#"
            class Foo; def to_str; "hello"; end; end
            String.new(Foo.new)
            "#,
        );
        // String#replace calls to_str
        run_test(
            r#"
            class Foo; def to_str; "world"; end; end
            s = "hello"
            s.replace(Foo.new)
            s
            "#,
        );
        // Array#join calls to_str on separator
        run_test(
            r#"
            class Foo; def to_str; "-"; end; end
            [1, 2, 3].join(Foo.new)
            "#,
        );
        // String#chomp calls to_str on separator
        run_test(
            r#"
            class Foo; def to_str; "lo"; end; end
            "hello".chomp(Foo.new)
            "#,
        );
        // String#ljust calls to_str on padding
        run_test(
            r#"
            class Foo; def to_str; "*"; end; end
            "hi".ljust(10, Foo.new)
            "#,
        );
        // String#center calls to_str on padding
        run_test(
            r#"
            class Foo; def to_str; "-"; end; end
            "hi".center(10, Foo.new)
            "#,
        );
    }

    #[test]
    fn to_int_coercion() {
        // Float#ceil calls to_int on ndigits
        run_test(
            r#"
            class Foo; def to_int; 2; end; end
            3.14159.ceil(Foo.new)
            "#,
        );
        // Float#round calls to_int on ndigits
        run_test(
            r#"
            class Foo; def to_int; 1; end; end
            3.14159.round(Foo.new)
            "#,
        );
        // Float#truncate calls to_int on ndigits
        run_test(
            r#"
            class Foo; def to_int; 2; end; end
            3.14159.truncate(Foo.new)
            "#,
        );
    }

    #[test]
    fn string_implicit_conversions() {
        // String#<=> with to_str
        run_test_with_prelude(
            r#""hello" <=> o"#,
            r#"class C; def to_str; "hello"; end; end; o = C.new"#,
        );
        run_test_with_prelude(
            r#""abc" <=> o"#,
            r#"class C; def to_str; "def"; end; end; o = C.new"#,
        );
    }

    #[test]
    fn string_shl_to_str_coercion() {
        // String#<< should call to_str on non-String arguments
        run_test_with_prelude(
            r#"s = "hello"; s << o; s"#,
            r#"class C; def to_str; " world"; end; end; o = C.new"#,
        );
    }

    #[test]
    fn string_split_to_str_coercion() {
        // String#split should call to_str on separator argument
        run_test_with_prelude(
            r#""a,b,c".split(o)"#,
            r#"class C; def to_str; ","; end; end; o = C.new"#,
        );
    }

    #[test]
    fn string_split_empty_sep_with_limit() {
        // sep "" + negative limit: yields every character and a
        // trailing empty element (CRuby parity), with and without a
        // block.
        run_tests(&[
            r##""abcde".split("", -1)"##,
            r##""abcde".split("", -3)"##,
            // Block form returns self; capture yielded chars in an
            // array so the test result reflects what the block saw.
            r##"a = []; "abcde".split("", -1) {|c| a << c }; a"##,
            r##"a = []; "abc".split("", -2) {|c| a << c }; [a, "abc".split("", -2) {}]"##,
            // sep "" + limit ≤ string length: take (limit-1) chars,
            // last element is the remainder.
            r##""abcde".split("", 3)"##,
            r##""abcde".split("", 1)"##,
            r##""abcde".split("", 5)"##,
            r##"a = []; "abcde".split("", 3) {|c| a << c }; a"##,
            r##"a = []; "hello".split("", 2) {|c| a << c }; [a, "hello".split("", 2) {}]"##,
        ]);
    }

    #[test]
    fn string_split_with_block() {
        // Non-empty plain-String separator with block: block runs
        // once per piece and the call returns self (CRuby ≥ 1.9).
        run_tests(&[
            r##"a = []; "a,b,c,,,".split(",") {|p| a << p }; a"##,
            r##"a = []; "a,b,c,,,".split(",", -1) {|p| a << p }; a"##,
            r##"a = []; "a,b,c".split(",") {|p| a << p }; "a,b,c".split(",") {}"##,
            // Whitespace splitter with block (sep = " ")
            r##"a = []; "  hello  world  ".split(" ") {|p| a << p }; a"##,
        ]);
    }

    #[test]
    fn string_split_to_str_with_block() {
        // sep that is neither String nor Regexp but defines #to_str
        // must be coerced before splitting; the block then runs on
        // the resulting pieces.
        run_test_with_prelude(
            r##"a = []; "a,b,c".split(o) {|p| a << p }; a"##,
            r##"class C; def to_str; ","; end; end; o = C.new"##,
        );
        run_test_with_prelude(
            r##"a = []; "a,b,c,,".split(o, -1) {|p| a << p }; a"##,
            r##"class C; def to_str; ","; end; end; o = C.new"##,
        );
        // The call should return self (the receiver), not the array,
        // when a block is given.
        run_test_with_prelude(
            r##""a,b,c".split(o) {|_| }"##,
            r##"class C; def to_str; ","; end; end; o = C.new"##,
        );
    }

    #[test]
    fn string_sub_gsub_to_str_coercion() {
        // String#sub and String#gsub should call to_str on pattern argument
        run_test_with_prelude(
            r#""abcde".sub(o, "XX")"#,
            r#"class C; def to_str; "bc"; end; end; o = C.new"#,
        );
        run_test_with_prelude(
            r#""abcbc".gsub(o, "XX")"#,
            r#"class C; def to_str; "bc"; end; end; o = C.new"#,
        );
    }

    #[test]
    fn string_index_with_string() {
        run_tests(&[
            // String#[] with a String argument should return substring or nil
            r#""abcde"["bc"]"#,
            r#""abcde"["xy"]"#,
        ]);
    }

    #[test]
    fn string_index_to_int_coercion() {
        // String#[] should call to_int on non-integer arguments
        run_test_with_prelude(
            r#""abcde"[o]"#,
            r#"class C; def to_int; 2; end; end; o = C.new"#,
        );
    }

    #[test]
    fn string_scan_to_str_coercion() {
        // String#scan should call to_str on pattern argument
        run_test_with_prelude(
            r#""abcabc".scan(o)"#,
            r#"class C; def to_str; "bc"; end; end; o = C.new"#,
        );
    }

    #[test]
    fn string_each_line_to_str_coercion() {
        // String#each_line should call to_str on separator argument
        run_test_with_prelude(
            r#"r = []; "a,b,c".each_line(o) { |l| r << l }; r"#,
            r#"class C; def to_str; ","; end; end; o = C.new"#,
        );
    }

    #[test]
    fn string_byteindex() {
        run_test(r#""hello".byteindex("ll")"#);
        run_test(r#""hello".byteindex("ll", 3)"#);
        run_test(r#""hello".byteindex("o")"#);
        run_test(r#""hello".byteindex("h")"#);
        run_test(r#""hello".byteindex("x")"#);
        run_test(r#""hello".byteindex("lo", -3)"#);
        // Multibyte: offset on char boundary should work
        run_test(r#""わたし".byteindex("た")"#);
        // Multibyte: offset inside a multibyte char should raise IndexError
        run_test_error(r#""わたし".byteindex(/た/, 1)"#);
        // Type errors must use CRuby's "no implicit conversion" wording.
        run_test_error(r#""abc".byteindex(nil)"#);
        run_test_error(r#""abc".byteindex(true)"#);
        run_test_error(r#""abc".byteindex(:a)"#);
        run_test_error(r#""abc".byteindex(97)"#);
    }

    #[test]
    fn string_byterindex() {
        run_tests(&[
            // string_byterindex_basics
            // String pattern, default offset (= bytesize): last occurrence.
            r#""blablabla".byterindex("a")"#,
            r#""blablabla".byterindex("la")"#,
            r#""blablabla".byterindex("bla")"#,
            r#""blablabla".byterindex("abla")"#,
            r#""blablabla".byterindex("blablabla")"#,
            // No match.
            r#""blablabla".byterindex("z")"#,
            r#""blablabla".byterindex("blablablabla")"#,
            // Empty pattern returns the offset (or bytesize if not given).
            r#""blablabla".byterindex("")"#,
            r#""blablabla".byterindex("", 0)"#,
            r#""blablabla".byterindex("", 5)"#,
            r#""blablabla".byterindex("", 10)"#, // clamped
            // string_byterindex_with_offset
            r#""blablabla".byterindex("blab", 0)"#,
            r#""blablabla".byterindex("blab", 3)"#,
            r#""blablabla".byterindex("blab", 6)"#,
            // Negative offset: counts from end.
            r#""blablabla".byterindex("bla", -1)"#,
            r#""blablabla".byterindex("bla", -100)"#, // out of range -> nil
            // string_byterindex_regex
            r#""blablabla".byterindex(/bla/)"#,
            r#""blablabla".byterindex(/.{1}/)"#,
            r#""blablabla".byterindex(/.l./)"#,
            r#""blablabla".byterindex(/bla|a/)"#,
            // Anchors.
            r#""blablabla".byterindex(/\A/)"#,
            r#""blablabla".byterindex(/\z/)"#,
            r#""blablabla\n".byterindex(/\Z/)"#,
            // string_byterindex_multibyte
            r#""ありがりがとう".byterindex("が")"#,    // 12
            r#""ありがりがとう".byterindex(/が/)"#,    // 12
            r#""ありがりがとう".byterindex("が", 9)"#, // 6
        ]);
    }

    #[test]
    fn string_byterindex_type_errors() {
        run_test_error(r#""abc".byterindex(nil)"#);
        run_test_error(r#""abc".byterindex(true)"#);
        run_test_error(r#""abc".byterindex(false)"#);
        run_test_error(r#""abc".byterindex(:a)"#);
        run_test_error(r#""abc".byterindex(97)"#);
        run_test_error(r#""abc".byterindex("a", nil)"#);
    }

    #[test]
    fn string_byterindex_offset_in_multibyte_raises() {
        run_test_error(r#""わ".byterindex("", 1)"#);
        run_test_error(r#""わ".byterindex("", 2)"#);
        run_test_error(r#""わ".byterindex("", -1)"#);
        run_test_error(r#""わ".byterindex("", -2)"#);
    }

    #[test]
    fn string_to_c_r() {
        run_tests(&[
            // string_to_c
            r#""1+2i".to_c.inspect"#,
            r#""3".to_c.inspect"#,
            r#""i".to_c.inspect"#,
            r#""".to_c.inspect"#,
            r#""-3+4i".to_c.inspect"#,
            // string_to_r
            r#""1/3".to_r.inspect"#,
            r#""0.5".to_r.inspect"#,
            r#""1".to_r.inspect"#,
            r#""".to_r.inspect"#,
        ]);
    }

    #[test]
    fn slice_bang_with_string() {
        run_tests(&[
            r#"s = "hello world"; s.slice!("world"); s"#,
            r#"s = "hello"; s.slice!("xyz")"#,
            r#"s = "abcabc"; s.slice!("bc"); s"#,
        ]);
    }

    #[test]
    fn slice_bang_with_to_int() {
        run_test(
            r#"
            class MyIdx; def to_int; 1; end; end
            s = "hello"
            s.slice!(MyIdx.new)
            "#,
        );
    }

    #[test]
    fn string_mul_overflow() {
        run_test_no_result_check(
            r#"
            begin
              "abc" * (2**62)
            rescue ArgumentError => e
              raise "wrong error" unless e.message.include?("too big")
            end
            "#,
        );
        run_test(r#""" * 1000000"#);
        run_test(r#""ab" * 3"#);
    }

    #[test]
    fn unicode_normalize() {
        run_tests(&[
            r##""café".unicode_normalize(:nfc).bytes.to_a"##,
            r##""café".unicode_normalize(:nfd).bytes.to_a"##,
            r##""café".unicode_normalize(:nfkc).bytes.to_a"##,
            r##""café".unicode_normalize(:nfkd).bytes.to_a"##,
            r##""café".unicode_normalize.bytes.to_a"##,
            r##""ABC".unicode_normalize"##,
        ]);
        run_test(
            r#"
            s = "café".dup
            s.unicode_normalize!(:nfd)
            s.bytes.to_a
            "#,
        );
        run_test_error(r#""café".unicode_normalize(:bad)"#);
    }

    #[test]
    fn string_hash() {
        // Hash values differ between monoruby and CRuby, so assert the
        // Object#hash contract (equal content -> equal hash) instead.
        run_tests(&[
            r#""hello".hash == "hello".hash"#,
            r#""b".hash == "b".hash"#,
            r#"s1 = "hello"; s2 = "hel" + "lo"; s1.hash == s2.hash"#,
            r#""".hash == "".hash"#,
            r#""café".hash == "café".hash"#,
            r#""a".hash == "b".hash"#,
            r#""hello".hash.is_a?(Integer)"#,
        ]);
    }

    #[test]
    fn string_inspect() {
        run_tests(&[
            // ASCII
            r##""hello".inspect"##,
            r##""line1\nline2".inspect"##,
            r##""tab\there".inspect"##,
            r##""quote\"here".inspect"##,
            r##""back\\slash".inspect"##,
            // UTF-8 printable chars displayed inline
            r##""café".inspect"##,
            r##""André".inspect"##,
            r##""日本語".inspect"##,
            r##""emoji: 🎉".inspect"##,
            // Control characters use \uNNNN in UTF-8
            r##""\x00".inspect"##,
            r##""\x01".inspect"##,
            r##""\x1f".inspect"##,
            // Named escapes
            r##""\a\b\t\n\v\f\r\e".inspect"##,
            // Empty string
            r##""".inspect"##,
        ]);
    }

    #[test]
    fn string_chr() {
        run_tests(&[
            r##""hello".chr"##,
            r##""".chr"##,
            r##""日本語".chr"##,
            r##""\u{77082}abc".chr"##,
        ]);
    }

    #[test]
    fn string_append_as_bytes() {
        run_test(
            r##"
            s = "hello".b
            s.append_as_bytes("\xE2\x82", 12, 43, "\xAC")
            [s.bytes, s.encoding.to_s]
            "##,
        );
        run_test(
            r##"
            s = +""
            s.append_as_bytes(0x131, 0x232, 0x333)
            s.bytes
            "##,
        );
        run_test(
            r##"
            s = "".b
            s.append_as_bytes(-1)
            s.bytes
            "##,
        );
        run_test_error(
            r##"
            s = "x".freeze
            s.append_as_bytes("y")
            "##,
        );
        run_test_error(r##""hello".append_as_bytes(:sym)"##);
    }

    #[test]
    fn string_unicode_normalized_p() {
        run_tests(&[
            r##""abc".unicode_normalized?"##,
            r##""".unicode_normalized?"##,
            r##""ẛ̣".unicode_normalized?(:nfc)"##,
            r##""ẛ̣".unicode_normalized?(:nfd)"##,
            r##""ẛ̣".unicode_normalized?(:nfc)"##,
        ]);
        run_test_error(r##""abc".unicode_normalized?(:wat)"##);
    }

    #[test]
    fn string_grapheme_clusters() {
        run_tests(&[
            r##""hello".grapheme_clusters"##,
            r##""".grapheme_clusters"##,
            // Combining mark + base character form one cluster
            r##""ábc".grapheme_clusters"##,
            // Each ASCII char is its own cluster
            r##""hello".each_grapheme_cluster.to_a"##,
            // Each-with-block returns self
            r##"a = []; "abc".each_grapheme_cluster {|g| a << g }; a"##,
        ]);
    }

    #[test]
    fn string_to_i_prefix() {
        run_tests(&[
            // 0d / 0D (decimal prefix) is recognised by `to_i(0)` and
            // by default base too.
            r##""+0d56".to_i"##,
            r##""0d11".to_i(0)"##,
            r##""0D19A".to_i(0)"##,
            // 0o / 0b / 0x with auto-detect
            r##""0o17".to_i(0)"##,
            r##""0b11".to_i(0)"##,
            r##""0xFA".to_i(0)"##,
            r##""0o178".to_i(0)"##,
            // Bare leading 0 with auto-detect ⇒ octal
            r##""01778".to_i(0)"##,
            // No leading prefix ⇒ decimal
            r##""1234567890ABC".to_i(0)"##,
            // Explicit base only strips the matching prefix
            r##""0b11".to_i(2)"##,
            r##""0b11".to_i(8)"##,
            r##""0b11".to_i(16)"##,
            // Sign handling: invalid combinations return 0
            r##""++2".to_i"##,
            r##""+-2".to_i"##,
            r##""--2".to_i"##,
            r##""0b-1".to_i(2)"##,
            // Octal literal in source
            r##"0777"##,
            r##"0_777"##,
        ]);
    }

    #[test]
    fn string_uminus_uplus_dedup() {
        run_tests(&[
            // Frozen string passed through `-@` returns the same instance
            r##"a = "foo".freeze; b = a.-@; a.equal?(b)"##,
            // Unfrozen string yields a frozen copy
            r##"a = +"foo"; b = a.-@; b.frozen?"##,
            // `+@` on a frozen string returns an unfrozen copy
            r##"a = "x".freeze; b = a.+@; b.frozen?"##,
            // dedup is an alias of -@
            r##""abc".dedup.frozen?"##,
        ]);
    }

    #[test]
    fn string_slice_range_endless_beginless() {
        run_tests(&[
            r##""hello there"[(2..)]"##,
            r##""hello there"[(2...)]"##,
            r##""hello there"[(-4..)]"##,
            r##""hello there"[(..5)]"##,
            r##""hello there"[(...5)]"##,
            r##""hello there"[(...-4)]"##,
            r##""hello there"[(...nil)]"##,
        ]);
        run_test_error(r##""hello"[1..2, 1]"##);
        run_test_error(r##""hello"["", 0]"##);
    }

    #[test]
    fn string_byteslice_range_endless_beginless() {
        run_tests(&[
            r##""hello there".byteslice(2..)"##,
            r##""hello there".byteslice(..5)"##,
            r##""hello there".byteslice(...nil)"##,
        ]);
        run_test_error(r##""hello".byteslice(1..2, 1)"##);
    }

    #[test]
    fn string_lines_each_line() {
        run_tests(&[
            // Default newline separator
            r##""one\ntwo\r\nthree".lines"##,
            // Custom separator
            r##""one\ntwo\r\nthree".lines("\n")"##,
            r##""hello\nworld".lines("l")"##,
            // chomp keyword
            r##""hello \nworld\n".lines(chomp: true)"##,
            r##""hello \r\nworld\r\n".lines(chomp: true)"##,
            r##""hello world".lines(" ", chomp: true)"##,
            // nil sep ⇒ whole string
            r##""one\ntwo".lines(nil)"##,
            // Paragraph mode
            r##""hello\nworld\n\n\nand\nuniverse\n\n\n\n\n".lines("")"##,
            // Block form returns self for each_line
            r##"a = []; "a\nb".each_line {|s| a << s }; a"##,
            // Enumerator (no-block) path must preserve the `chomp:` keyword
            // (issue #742): it was previously dropped, leaving trailing
            // separators on each yielded line.
            r##""foo\nbar\nbaz\n".each_line(chomp: true).to_a"##,
            r##""foo\nbar\nbaz\n".each_line.to_a"##,
            r##""a-b-c-".each_line("-", chomp: true).to_a"##,
            r##""a-b-c-".each_line("-").to_a"##,
            r##"e = "foo\nbar\n".each_line(chomp: true); [e.next, e.next]"##,
            r##""hello \r\nworld\r\n".each_line(chomp: true).to_a"##,
        ]);
        run_test_error(r##""hello".lines(:sym)"##);
        run_test_error(r##""hello".lines(false)"##);
    }

    #[test]
    fn string_each_line_to_a_gc() {
        // Regression for a GC use-after-free: `each_line`/`lines` build all
        // line views eagerly into a `Vec<Value>`, then drive the block from
        // it. The not-yet-yielded views must stay rooted — otherwise an
        // allocation inside the block (here, `l[dedent..-1]` and the `map`
        // result) can trigger a GC that sweeps a pending line, leaving a
        // dangling pointer once it is finally collected into the result
        // array. Reliably aborts under `--features gc-stress` without the
        // fix (a remembered old array ends up holding a dead element).
        run_test(
            r##"
            def fmt(ruby)
              lines = ruby.each_line.to_a
              dedent = 2
              lines.map { |l| l[dedent..-1] }.join
            end
            r = ""
            200.times { |i| r = fmt("      a#{i}\n      b\n") }
            r
            "##,
        );
    }

    #[test]
    fn string_shared_root_old_to_young_gc() {
        // Regression for a generational-GC use-after-free in the CoW
        // shared-string root edge. When an already-old String is first
        // turned into a sharer (`scan`/`lines`/`[]` taking a long view via
        // `ensure_shared_root`), it gains an edge to a freshly allocated
        // (young) hidden root. That store must be write-barriered, and
        // `young_child_exists` must report the root — otherwise a minor GC
        // reclaims the root while the old sharer still views its buffer, and
        // a later mark walks the freed root ("Dead object"). Aging the
        // parents first, then sharing, then churning young allocations is
        // what exposes it under `--features gc-stress`/`gc-verify`.
        run_test(
            r##"
            parents = []
            300.times { |i| parents << ("hello world " * 12 + i.to_s) }
            8.times { GC.start }
            parents.each { |s| s.scan(/\w+/) }
            junk = []
            400.times { |i| junk << ("z" * 70 + i.to_s) }
            GC.start
            parents.map { |s| s.length }.sum
            "##,
        );
    }

    #[test]
    fn string_chomp_record_separator() {
        // No-argument chomp/chomp! use `$/` (default "\n") as the separator.
        run_test(r#""abc\n".chomp"#);
        run_test(r#"$/ = "cdef"; r = "abcdef".chomp; $/ = "\n"; r"#);
        run_test(r#"$/ = "cde"; s = +"abcde"; r = s.chomp!; $/ = "\n"; [r, s]"#);
        run_test(r#"$/ = "xyz"; r = "abcde".chomp!; $/ = "\n"; r"#);
    }

    #[test]
    fn string_match_operator() {
        // `=~` returns the character (not byte) index of the match start.
        run_test(r#"("こにちわ" =~ /に/)"#);
        run_test(r#"("hello" =~ /l/)"#);
        run_test(r#"("hello" =~ /z/)"#);
        // A String rhs raises TypeError.
        run_test(r#"("a" =~ "b" rescue $!.class)"#);
    }

    #[test]
    fn string_plus_returns_string() {
        run_test(
            r#"class StrPlusSub < String; end; (StrPlusSub.new("a") + "b").instance_of?(String)"#,
        );
        run_test(r#"("foo" + "bar")"#);
    }

    #[test]
    fn string_index_regexp_clears_backref() {
        // index with a Regexp updates `$~`: a match sets it, a miss clears it.
        run_test(r#""a".index(/a/); $~.nil?"#);
        run_test(r#"s = "blablabla"; s.index(/bla/, s.length + 1); $~.nil?"#);
        run_test(r#""hello".index(/z/); $~.nil?"#);
    }

    #[test]
    fn string_lines_each_line_record_separator() {
        // No-argument lines/each_line default to `$/`.
        run_test(r#"$/ = "l"; r = "hello".lines; $/ = "\n"; r"#);
        run_test(r#"$/ = "l"; a = []; "hello".each_line { |x| a << x }; $/ = "\n"; a"#);
        run_test(r#"$/ = nil; r = "one\ntwo".lines; $/ = "\n"; r"#);
    }

    #[test]
    fn string_tr_family() {
        run_tests(&[
            // Basic replacement, range notation, padding with last char of `to`
            r##""hello".tr('aeiou', '*')"##,
            r##""hello".tr('a-y', 'b-z')"##,
            r##""hello".tr('a-z', 'A-H.')"##,
            // ^ negation
            r##""hello".tr('^aeiou', '*')"##,
            r##""hello ^-^".tr('^---l-o', 'x')"##,
            // tr_s squeezes consecutive translated chars
            r##""hello".tr_s('l', 'r')"##,
            // tr! returns nil when nothing changed
            r##"s = +"hello"; s.tr!('z', 'q')"##,
            r##"s = +"hello"; s.tr!('l', 'L'); s"##,
            r##"s = +"aabbcc"; s.tr_s!('a-c', 'x'); s"##,
        ]);
        run_test_error(r##""hello".tr('z-a', 'q')"##);
    }

    #[test]
    fn string_count_with_sets() {
        run_tests(&[
            r##""hello\nworld\x00\x00".count("lo")"##,
            r##""hello\nworld\x00\x00".count("l", "lo")"##,
            r##""^hello\nworld\x00\x00".count("^leh")"##,
            r##""hel-[()]-lo012^".count("e-h")"##,
            r##""hel-[()]-lo012^".count("^e-h")"##,
            r##""abcdefgh".count("a-ce-fh")"##,
        ]);
        run_test_error(r##""hello".count"##);
        run_test_error(r##""hello".count("h-e")"##);
    }

    #[test]
    fn string_squeeze_with_sets() {
        run_tests(&[
            r##""yellow moon".squeeze"##,
            r##""  now   is  the".squeeze(" ")"##,
            r##""putters shoot balls".squeeze("m-z")"##,
            r##""aabbcc".squeeze("^b")"##,
            // squeeze! returns nil when no change
            r##"s = +"abc"; s.squeeze!"##,
            r##"s = +"aabbcc"; s.squeeze!; s"##,
        ]);
    }

    #[test]
    fn string_undump_roundtrip() {
        run_tests(&[
            r##""foo".dump.undump"##,
            r##""\nbar\t".dump.undump"##,
            r##""日本語".dump.undump"##,
            // undump understands all dump escapes
            r##"'"\\a\\b\\t\\n\\v\\f\\r\\e"'.undump"##,
            r##"'"\\""'.undump"##,
            r##"'"\\\\"'.undump"##,
            r##"'"\\#@a"'.undump"##,
        ]);
        // Unbalanced quotes are rejected
        run_test_error(r##""foo".undump"##);
        run_test_error(r##""\\".undump"##);
    }

    #[test]
    fn string_unpack_directive_message() {
        // Unknown directive in unpack reports "unknown unpack directive ..."
        // (not the pack form). Verified by raising and capturing the message.
        run_tests(&[
            r##"begin; "abcdefgh".unpack("a K"); rescue ArgumentError => e; e.message; end"##,
            r##"begin; "abcdefgh".unpack("a 0"); rescue ArgumentError => e; e.message; end"##,
            // pack still says "unknown pack directive"
            r##"begin; [1].pack("K"); rescue ArgumentError => e; e.message; end"##,
        ]);
    }

    #[test]
    fn string_unpack_pads_with_nil() {
        // Past the end of the source, unpack pads with nil for each
        // element still requested (CRuby behavior).
        run_tests(&[
            r##""".unpack("C3")"##,
            r##""".unpack("S3")"##,
            r##""".unpack("L3")"##,
            r##""".unpack("Q3")"##,
            r##""".unpack("D3")"##,
            r##""".unpack("F3")"##,
            r##""\x01".unpack("C3")"##,
            r##""\x01\x02\x03".unpack("L2")"##,
        ]);
    }

    #[test]
    fn string_unpack_q_msb() {
        // Q / J unpack must preserve the full u64 range — values with
        // the high bit set must come back positive, not as a negative
        // i64 reinterpretation.
        run_tests(&[
            r##""\xFE\xDC\xBA\x98\x76\x54\x32\x10".unpack("Q<")"##,
            r##""\xFE\xDC\xBA\x98\x76\x54\x32\x10".unpack("Q>")"##,
            r##""\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF".unpack("Q")"##,
            r##""\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF".unpack("J")"##,
            // q (signed) still wraps to the negative value
            r##""\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF".unpack("q")"##,
        ]);
    }

    #[test]
    fn string_modulo_c_format() {
        // %c accepts integers, strings (first char), and any object
        // whose to_int / to_str returns the right type.
        run_tests(&[
            r##""%c" % 97"##,
            r##""%c" % "a""##,
            r##""%c" % "abc""##,
            r##""%c" % """##,
            r##"begin; "%c" % nil; rescue TypeError => e; e.message; end"##,
            r##"begin; "%c" % [[]]; rescue TypeError => e; e.message; end"##,
        ]);
    }

    #[test]
    fn string_modulo_c_coerces_to_int() {
        // %c with an arbitrary object: to_int is tried first. If it
        // returns an Integer, that codepoint is used.
        run_test_with_prelude(
            r##""%c" % MyInt.new"##,
            r##"
                class MyInt
                  def to_int; 90; end
                end
            "##,
        );
        // to_int may also return a value pointing at a non-ASCII
        // codepoint — the result is the corresponding character.
        run_test_with_prelude(
            r##""%c" % HiroChar.new"##,
            r##"
                class HiroChar
                  def to_int; 0x3042; end
                end
            "##,
        );
    }

    #[test]
    fn string_modulo_c_coerces_to_str() {
        // %c with an arbitrary object that responds only to to_str:
        // the returned String's first char becomes the output.
        run_test_with_prelude(
            r##""%c" % MyStr.new"##,
            r##"
                class MyStr
                  def to_str; "abc"; end
                end
            "##,
        );
        run_test_with_prelude(
            r##""%c" % EmptyStr.new"##,
            r##"
                class EmptyStr
                  def to_str; ""; end
                end
            "##,
        );
        // A class without to_int / to_str / Integer-like behavior
        // raises TypeError mentioning Integer (the first conversion
        // tried).
        run_test_with_prelude(
            r##"begin; "%c" % Plain.new; rescue TypeError => e; e.message =~ /Integer/ ? "ok" : e.message; end"##,
            r##"
                class Plain; end
            "##,
        );
    }

    #[test]
    fn string_modulo_int_precision() {
        // d / i / u / b / B / o / x / X all honor precision; precision 0
        // applied to value 0 yields the empty string.
        run_tests(&[
            r##""%.0d" % 0"##,
            r##""%.0i" % 0"##,
            r##""%.0u" % 0"##,
            r##""%.5d" % 12"##,
            r##""%.5d" % -12"##,
            r##""%.5d" % 0"##,
            r##""%.6b" % 10"##,
            r##""%.6B" % 10"##,
            r##""%.5o" % 87"##,
            r##""%.5x" % 196"##,
            r##""%.5X" % 196"##,
        ]);
    }

    #[test]
    fn string_modulo_inf_nan() {
        // %f / %e / %E / %g / %G surface "Inf" / "NaN" instead of Rust's
        // lowercase "inf".
        run_tests(&[
            r##""%f" % Float::INFINITY"##,
            r##""%f" % (-Float::INFINITY)"##,
            r##""%f" % Float::NAN"##,
            r##""%e" % Float::INFINITY"##,
            r##""%E" % Float::INFINITY"##,
            r##""%g" % Float::INFINITY"##,
            r##""%G" % (-Float::INFINITY)"##,
        ]);
    }

    #[test]
    fn string_scrub_default() {
        // scrub with no argument replaces invalid UTF-8 with U+FFFD.
        run_tests(&[
            r##""foo".scrub"##,
            r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc" + x81).scrub"##,
            // An incomplete multi-byte sequence at the end is one
            // "subpart" — one replacement, not one per byte.
            r##"[0xE3, 0x80].pack("CC").force_encoding("utf-8").scrub"##,
            // Already-valid string is returned as a copy with the same
            // bytes and encoding.
            r##""abcあ".scrub"##,
        ]);
    }

    #[test]
    fn string_scrub_custom_replacement() {
        run_tests(&[
            r##""foo".scrub("*")"##,
            r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc" + x81).scrub("*")"##,
            r##"[0xE3, 0x80].pack("CC").force_encoding("utf-8").scrub("*")"##,
        ]);
    }

    #[test]
    fn string_scrub_bang() {
        // scrub! mutates self.
        run_tests(&[
            r##"s = +"foo"; s.scrub!; s"##,
            r##"x81 = [0x81].pack("C").force_encoding("utf-8"); s = +("abc" + x81); s.scrub!("*"); s"##,
        ]);
    }

    #[test]
    fn string_initialize_replaces() {
        // initialize is a private method and replaces self when
        // called via send.
        run_tests(&[
            r##"s = +"hello"; s.send(:initialize, "world"); s"##,
            r##"s = +"hello"; s.send(:initialize); s"##,
            r##"String.private_instance_methods.include?(:initialize)"##,
        ]);
    }

    #[test]
    fn string_index_named_capture() {
        // String#[regex, name] returns the named-capture match.
        run_tests(&[
            r##""hello"[/(?<x>l+)/, "x"]"##,
            r##""hello"[/(?<x>l+)/, :x]"##,
            r##""hello"[/(?<x>z+)/, "x"]"##,
            // Numeric group still works.
            r##""hello"[/(l+)/, 1]"##,
            r##""hello"[/(l+)/, 0]"##,
            // Unknown name raises IndexError.
            r##"begin; "hello"[/(?<x>l+)/, "y"]; rescue IndexError => e; e.message; end"##,
        ]);
    }

    #[test]
    fn string_undump_x_byte() {
        // \xNN in a dumped string must yield the raw byte, not a
        // UTF-8 widening of the codepoint.
        run_tests(&[
            r##""\"\\x80\"".undump.bytes"##,
            r##""\"\\xFF\"".undump.bytes"##,
            r##""\"\\x00\"".undump.bytes"##,
        ]);
    }

    #[test]
    fn string_undump_error_messages() {
        // Each malformed undump input maps to a specific message
        // CRuby's specs match against.
        run_tests(&[
            r##"begin; '"foo'.undump; rescue RuntimeError => e; e.message; end"##,
            r##"begin; '"\x"'.undump; rescue RuntimeError => e; e.message; end"##,
            r##"begin; '"\u"'.undump; rescue RuntimeError => e; e.message; end"##,
            r##"begin; "\"foo\0\"".undump; rescue RuntimeError => e; e.message; end"##,
            r##"begin; "\"あ\"".undump; rescue RuntimeError => e; e.message; end"##,
        ]);
    }

    #[test]
    fn string_split_empty_separator_limit() {
        // With an empty separator, lim > char_length appends a
        // trailing empty field.
        run_tests(&[
            r##""hi!".split("")"##,
            r##""hi!".split("", -1)"##,
            r##""hi!".split("", 0)"##,
            r##""hi!".split("", 1)"##,
            r##""hi!".split("", 2)"##,
            r##""hi!".split("", 3)"##,
            r##""hi!".split("", 4)"##,
            r##""hi!".split("", 5)"##,
        ]);
    }

    #[test]
    fn string_modulo_named_reference() {
        // %<name>type — named arg with a type spec. The token may
        // appear at any position within the spec.
        run_tests(&[
            r##""%<foo>d" % {foo: 123}"##,
            r##""%+20.10<foo>f" % {foo: 10.952}"##,
            r##""%+15<foo>.5f" % {foo: 10.952}"##,
            r##""%+<foo>15.5f" % {foo: 10.952}"##,
            r##""%<foo>+15.5f" % {foo: 10.952}"##,
        ]);
        // %{name} — named arg, to_s only. Width / precision still work.
        run_tests(&[
            r##""%{foo}" % {foo: 123}"##,
            r##""%{foo}d" % {foo: 123}"##,
            r##""%-20.5{foo}" % {foo: "123456789"}"##,
        ]);
        // Missing key raises KeyError.
        run_tests(&[
            r##"begin; "%{foo}" % {bar: 1}; rescue KeyError => e; e.message; end"##,
            r##"begin; "%<foo>d" % {bar: 1}; rescue KeyError => e; e.message; end"##,
        ]);
    }

    #[test]
    fn string_scrub_block_form() {
        run_tests(&[
            // Block sees the offending bytes and its return value
            // becomes the replacement.
            r##"[0xE3, 0x80].pack("CC").force_encoding("utf-8").scrub { |b| "<#{b.unpack("H*")[0]}>" }"##,
            // Multi-byte invalid sequence at the end → one block call.
            r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc" + x81).scrub { |b| "*" }"##,
            // Block-form scrub! mutates self.
            r##"xE3x80 = [0xE3, 0x80].pack("CC").force_encoding("utf-8"); s = +xE3x80; s.scrub! { |b| "<#{b.unpack("H*")[0]}>" }; s"##,
            // Valid string returns a copy unchanged (block not invoked).
            r##""abcあ".scrub { |b| "X" }"##,
            // Non-UTF-8 encodings: the block must be invoked for each
            // invalid byte (Shift_JIS / EUC-JP), not silently passed
            // through.
            r##""a\x80b".dup.force_encoding("Shift_JIS").scrub { |bad| "<#{bad.unpack("H*")[0]}>" }"##,
            r##""\xA1\xA1\xFF".dup.force_encoding("EUC-JP").scrub { |bad| "?" }.bytes"##,
            r##"s = "abc\x80def".dup.force_encoding("Shift_JIS"); s.scrub! { |b| "" }; s"##,
        ]);
    }

    #[test]
    fn string_encoding_compat_errors() {
        // Methods that compare strings should raise
        // Encoding::CompatibilityError when the encodings can't merge.
        run_tests(&[
            // include?
            r##"begin; a = "abc"; b = "abc".dup.force_encoding("UTF-16LE"); a.include?(b); rescue Encoding::CompatibilityError => e; "raised"; end"##,
            // index
            r##"begin; a = "abc"; b = "abc".dup.force_encoding("UTF-16LE"); a.index(b); rescue Encoding::CompatibilityError => e; "raised"; end"##,
            // rindex
            r##"begin; a = "abc"; b = "abc".dup.force_encoding("UTF-16LE"); a.rindex(b); rescue Encoding::CompatibilityError => e; "raised"; end"##,
            // center pad string
            r##"begin; a = "abc"; pad = "x".dup.force_encoding("UTF-16LE"); a.center(10, pad); rescue Encoding::CompatibilityError => e; "raised"; end"##,
        ]);
    }

    #[test]
    fn encoding_canonical_name() {
        // Shift_JIS keeps its underscore; most others use hyphens.
        run_tests(&[
            r#"Encoding::SHIFT_JIS.name"#,
            r#"Encoding::SHIFT_JIS.to_s"#,
            r#"Encoding::EUC_JP.name"#,
            r#"Encoding::US_ASCII.name"#,
            r#"Encoding::UTF_8.name"#,
            r#"Encoding::ISO_8859_1.name"#,
            r#"Encoding::ISO_2022_JP.name"#,
            r#"Encoding::Windows_1252.name"#,
            r#"Encoding::Big5.name"#,
        ]);
    }

    #[test]
    fn encoding_canonical_alias_identity() {
        // Constants whose canonical name differs from the Ruby
        // identifier (e.g. `Shift_JIS` vs `SHIFT_JIS`) must resolve
        // to the same Value, so `==` / `equal?` against an encoding
        // pulled out of a String agrees with the user-facing constant.
        run_tests(&[
            r#"Encoding::SHIFT_JIS.equal?(Encoding::Shift_JIS)"#,
            // `0x8140.chr(Encoding::SHIFT_JIS).encoding` and
            // `Encoding::SHIFT_JIS` are the same object.
            r#"0x8140.chr(Encoding::SHIFT_JIS).encoding.equal?(Encoding::SHIFT_JIS)"#,
            r#"0x8140.chr(Encoding::Shift_JIS).encoding == Encoding::SHIFT_JIS"#,
        ]);
    }

    #[test]
    fn string_sub_gsub_pattern_coercion() {
        // The pattern argument to `sub` / `gsub` (and the block / hash
        // variants) accepts a Regexp, a String (treated as a literal
        // pattern), or any object whose `to_str` returns a String.
        // All four forms exercise the shared `with_coerced_regexp`
        // helper.
        run_test_with_prelude(
            r##"[
                # Replacement-string form.
                "hello".sub("l", "L"),
                "hello".sub(P.new, "L"),
                "hello".sub(/l/, "L"),
                "hello".gsub("l", "L"),
                "hello".gsub(P.new, "L"),
                "hello".gsub(/l/, "L"),
                # Block form.
                "hello".sub("l") { |m| m.upcase },
                "hello".sub(P.new) { |m| m.upcase },
                "hello".sub(/l/) { |m| m.upcase },
                "hello".gsub("l") { |m| m.upcase },
                "hello".gsub(P.new) { |m| m.upcase },
                "hello".gsub(/l/) { |m| m.upcase },
                # Hash form.
                "hello".sub("l", "l" => "L"),
                "hello".sub(P.new, "l" => "L"),
                "hello".sub(/l/, "l" => "L"),
                "hello".gsub("l", "l" => "L"),
                "hello".gsub(P.new, "l" => "L"),
                "hello".gsub(/l/, "l" => "L"),
            ]"##,
            r##"
                class P
                  def to_str; "l"; end
                end
            "##,
        );
    }

    #[test]
    fn string_modulo_format_errors() {
        // Each error path inside `format_by_args` (`coerce.rs`)
        // raises an exception. Use `rescue => e; e.message` to compare
        // monoruby's wording against CRuby's.
        run_tests(&[
            // Incomplete spec — `%` at end of format.
            r##"begin; "%" % []; rescue => e; e.message; end"##,
            // Trailing escape — `%{name without closing brace.
            r##"begin; "%{foo" % {foo: 1}; rescue => e; e.message; end"##,
            // Trailing escape — `%<name>` without closing `>`.
            r##"begin; "%<foo" % {foo: 1}; rescue => e; e.message; end"##,
            // Too few arguments for a positional spec.
            r##"begin; "%d" % []; rescue => e; e.message; end"##,
            // Unknown directive char.
            r##"begin; "%Q" % 1; rescue => e; e.message; end"##,
        ]);
    }

    #[test]
    fn string_modulo_c_coerce_failures() {
        // `coerce_to_char` inside coerce.rs. Each of these exercises
        // one error arm. We only assert that *some* exception was
        // raised (the exception class differs between monoruby and
        // CRuby for some of these — e.g. CRuby's ArgumentError vs our
        // RangeError for `%c % -1`).
        // (1) Integer out of valid char range.
        run_tests(&[
            r##"begin; "%c" % 0x110000; rescue => e; "raised"; end"##,
            r##"begin; "%c" % -1; rescue => e; "raised"; end"##,
        ]);
        // (2) Float out of valid char range.
        run_tests(&[
            r##"begin; "%c" % 1.0e30; rescue => e; "raised"; end"##,
            r##"begin; "%c" % (-1.5); rescue => e; "raised"; end"##,
        ]);
        // (3) `to_int` returns a non-Integer.
        run_test_with_prelude(
            r##"begin; "%c" % BadInt.new; rescue TypeError => e; "raised"; end"##,
            r##"
                class BadInt
                  def to_int; "not an integer"; end
                end
            "##,
        );
        // (4) nil → TypeError "no implicit conversion from nil to integer".
        run_tests(&[r##"begin; "%c" % nil; rescue TypeError => e; e.message; end"##]);
        // (5) Object with neither to_int nor to_str → TypeError
        // mentioning Integer.
        run_tests(&[
            r##"begin; "%c" % Object.new; rescue TypeError => e; e.message =~ /Integer/ ? "ok" : e.message; end"##,
        ]);
    }

    #[test]
    fn string_sub_gsub_pattern_invalid_type() {
        // Anything that isn't a Regexp / String / responds_to(:to_str)
        // raises TypeError. CRuby's wording is
        // "no implicit conversion of X into String" — match the kind
        // (regexp-vs-string) at least.
        run_tests(&[
            r##"begin; "abc".sub(123, "x"); rescue TypeError => e; "raised"; end"##,
            r##"begin; "abc".gsub(123, "x"); rescue TypeError => e; "raised"; end"##,
            r##"begin; "abc".sub(:l, "x"); rescue TypeError => e; "raised"; end"##,
            r##"begin; "abc".gsub(nil, "x"); rescue TypeError => e; "raised"; end"##,
        ]);
    }

    #[test]
    fn string_pattern_broken_in_its_own_encoding() {
        // CRuby's `get_pat_quoted` validates a String pattern in the
        // encoding it is tagged with *before* comparing it with the
        // subject's, so a Shift_JIS string that is not valid Shift_JIS
        // is a broken pattern, not an encoding mismatch — even when
        // the subject is UTF-8 and would otherwise be incompatible.
        run_tests(&[
            r##"(("あ".sub("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
            r##"(("あ".gsub("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
            r##"(("あ".dup.sub!("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
            r##"(("あ".dup.gsub!("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
            r##"(("abc".sub("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
            r##"(("あ".scan("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
            // `#match` / `#match?` go through `get_pat`, which compiles
            // the String into a Regexp and refuses the broken source
            // there.
            r##"(("あ".match("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
            r##"(("あ".match?("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
            r##"(("abc".match("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
            // The byte-search methods take `get_pat_quoted` *without*
            // the check flag, so a broken pattern is searched for as a
            // plain string: the encodings are compared as usual, and a
            // 7-bit subject simply reports no match.
            r##"(("あ".index("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
            r##""abc".index("\x81".dup.force_encoding("Shift_JIS")).inspect"##,
            r##""abc".rindex("\x81".dup.force_encoding("Shift_JIS")).inspect"##,
            r##""abc".start_with?("\x81".dup.force_encoding("Shift_JIS")).inspect"##,
        ]);
    }

    #[test]
    fn sprintf_string_coerce_kernel_integer() {
        // sprintf integer specifiers (%b/%d/%i/%o/%u/%x/%X) on a
        // String operand parse the string the same way `Kernel#Integer`
        // does — including the `0x` / `0b` / `0o` prefixes, leading
        // zero octal, and underscore separators.
        run_tests(&[
            r##""%d" % "0x42""##,
            r##""%d" % "0b1101""##,
            r##""%o" % "0o777""##,
            r##""%x" % "0xff""##,
            r##""%b" % "0b101""##,
            r##""%d" % "1_000_000""##,
            r##""%d" % "  42  ""##,
        ]);
    }

    #[test]
    fn sprintf_string_coerce_kernel_float() {
        // sprintf float specifiers (%e/%E/%f/%g/%G) on a String
        // operand mirror `Kernel#Float`: hex floats and underscore
        // separators are accepted.
        run_tests(&[
            r##""%f" % "0xA""##,
            r##""%f" % "0xA.B""##,
            r##""%e" % "0xA.Bp3""##,
            r##""%f" % "10_1_0.5_5_5""##,
            r##""%e" % "1.5e1_0""##,
        ]);
    }

    #[test]
    fn sprintf_s_requires_to_s() {
        // `%s` always dispatches to `Object#to_s`. A receiver without
        // `to_s` (BasicObject) raises NoMethodError instead of
        // falling through to a C-level fallback.
        run_test_with_prelude(
            r##"begin; "%s" % obj; rescue NoMethodError => e; "raised"; end"##,
            r##"
                obj = BasicObject.new
                def obj.to_str; "abc"; end
            "##,
        );
    }

    #[test]
    fn sprintf_p_calls_ruby_inspect() {
        // `%p` must dispatch to the user-defined `Object#inspect`
        // method, not to monoruby's internal C-level inspect.
        run_test_with_prelude(
            r##""%p" % M.new"##,
            r##"
                class M
                  def inspect; "<custom>"; end
                end
            "##,
        );
    }

    #[test]
    fn sprintf_negative_radix_and_flags() {
        run_tests(&[
            // Negative two's-complement (`..`) with precision / width /
            // `0` flag (pads with the radix-1 fill digit).
            r##""%b" % -10"##,
            r##""%.8b" % -10"##,
            r##""%.10b" % -10"##,
            r##""%010b" % -10"##,
            r##""%-10b" % -10"##,
            r##""%#010b" % -10"##,
            r##""%.5o" % -10"##,
            r##""%08o" % -10"##,
            r##""%#o" % -10"##,
            r##""%.5x" % -10"##,
            r##""%08x" % -10"##,
            r##""%#010x" % -255"##,
            r##""%X" % -255"##,
            r##""% b" % -10"##,
            r##""%+x" % -10"##,
            // Negative BigInt two's-complement.
            r##""%b" % -(2**64 + 5)"##,
            r##""%o" % -(2**64 + 5)"##,
            r##""%x" % -(2**100)"##,
            r##""%X" % -(2**100)"##,
            r##""%.70b" % -(2**64 + 5)"##,
            r##""% x" % -(2**64 + 5)"##,
            // `%a` zero padding goes after the `0x` prefix.
            r##""%020a" % 195.625"##,
            r##""%020.3a" % 195.625"##,
            r##""%-20a" % 195.625"##,
            r##""%a" % -2.5"##,
            // `%s` / `%p` precision counts characters, not bytes.
            r##""%.2s" % "été""##,
            r##""%.5s" % "héllo wörld""##,
            r##""%.3p" % "abcdef""##,
            r##""[%.1p]" % [[1]]"##,
            // Non-finite floats are space-padded even with `0`.
            r##""%010E" % (-1e1020)"##,
            r##""%010E" % 1e1020"##,
            r##""%010f" % (1.0/0)"##,
            r##""%+010g" % (-1.0/0)"##,
            r##""%010E" % (0.0/0)"##,
            // `$DEBUG` true => ArgumentError for unused arguments.
            r##"
            begin
              $DEBUG = true
              "%s" % [1, 2, 3]
            rescue ArgumentError
              :arg_error
            ensure
              $DEBUG = false
            end
            "##,
            r##"
            begin
              $DEBUG = true
              "" % [1, 2, 3]
            rescue ArgumentError
              :arg_error
            ensure
              $DEBUG = false
            end
            "##,
        ]);
    }

    #[test]
    fn cjk_double_byte_sets_have_a_character_walk() {
        // Nothing could tell a character from a stray byte in
        // GB18030 / Big5 / EUC-KR and their neighbours, so
        // `valid_encoding?` was `true` for any bytes at all — and
        // `#scrub`, `#length`, `#[]` and `#inspect` all read from the
        // same notion of a character (#1473).
        run_test_once(
            r#"
              encs = %w[EUC-KR CP949 Big5 GBK GB18030 GB2312 EUC-TW]
              encs.map do |e|
                singles = (0x00..0xff).count { |b| [b].pack("C").dup.force_encoding(e).valid_encoding? }
                pairs = 0
                (0x00..0xff).each do |a|
                  (0x00..0xff).each { |b| pairs += 1 if [a, b].pack("C*").dup.force_encoding(e).valid_encoding? }
                end
                [e, singles, pairs]
              end
            "#,
        );
        // The shapes each one accepts, and what every reader makes of
        // them: a complete cell, a lead with the wrong trail, a lone
        // lead, and GB18030's four-byte form.
        run_test_once(
            r#"
              rows = [
                ["EUC-KR",  [0xb0, 0xa1, 0x41, 0xb0, 0xa2]], ["EUC-KR",  [0xb0, 0x41]],
                ["CP949",   [0x81, 0x41, 0x42, 0x81, 0x61]], ["CP949",   [0x80, 0x41]],
                ["Big5",    [0xa4, 0x40, 0x41, 0xa4, 0x41]], ["Big5",    [0xa4, 0x20]],
                ["GBK",     [0x81, 0x40, 0x41, 0x81, 0x80]], ["GBK",     [0x41, 0xff, 0x42]],
                ["GB18030", [0x81, 0x30, 0x81, 0x30, 0x41]], ["GB18030", [0x41, 0x80, 0x42]],
                ["GB18030", [0x81, 0x30]],                   ["GB18030", [0x81, 0x30, 0x81, 0x41]],
                ["EUC-TW",  [0x8e, 0xa1, 0xa1, 0xa1, 0x41]], ["EUC-TW",  [0x8e, 0xa1, 0xa1, 0x41]],
                ["GB2312",  [0xb0, 0xa1, 0x41]],             ["GB2312",  [0xb0, 0x41]],
              ]
              rows.map do |e, bs|
                s = bs.pack("C*").dup.force_encoding(e)
                [e, bs, s.length, s.valid_encoding?, s.inspect, s.dump,
                 s.chars.map(&:bytes), s.scrub("?").bytes, s.reverse.bytes,
                 s[0].bytes, s[1..].bytes]
              end
            "#,
        );
    }

    #[test]
    fn cjk_conversion_follows_the_character_walk() {
        // WHATWG's tables are wider than CRuby's: `windows-949` reads
        // EUC-KR's `B0 41`, `gbk` reads GB2312's, `gb18030` reads a
        // lone `0x80`. A conversion reads from the same walk as
        // `#valid_encoding?` now, so those are invalid sequences — and
        // a *well-formed* cell the codec cannot read is an undefined
        // conversion instead, which `invalid: :replace` does not cover
        // (#1473).
        run_test_once(
            r#"
              rows = [
                ["EUC-KR", [0xb0, 0x41]], ["EUC-KR", [0x41, 0x80, 0x42]], ["EUC-KR", [0xb0, 0xa1]],
                ["GB2312", [0xb0, 0x41]], ["GB18030", [0x41, 0x80, 0x42]], ["GB18030", [0x81, 0x40]],
                ["Big5", [0xa4, 0x20]], ["Big5", [0xa4, 0x40]],
                ["CP949", [0x81, 0x20]], ["CP949", [0x80]], ["CP949", [0xac, 0xf8]],
                ["EUC-KR", [0xac, 0xf8]],
                # EUC-JP and Shift_JIS read from the same walk, which
                # is where `encoding_rs` reading `0x80` as `U+0080`
                # stops (#1500).
                ["Shift_JIS", [0x41, 0x80, 0x42]], ["Windows-31J", [0x41, 0x80, 0x42]],
                ["EUC-JP", [0x41, 0x80, 0x42]], ["EUC-JP", [0xa4, 0xa2]],
                ["EUC-JP", [0x2f, 0xa2, 0xd6]], ["Shift_JIS", [0x49, 0xeb, 0xbc, 0x70]],
              ]
              rows.map do |e, bs|
                s = bs.pack("C*").dup.force_encoding(e)
                [e, bs, s.valid_encoding?,
                 (s.encode("UTF-8").bytes rescue $!.class.name.sub("Encoding::", "")),
                 (s.encode("UTF-8", invalid: :replace).bytes rescue $!.class.name.sub("Encoding::", "")),
                 (s.encode("UTF-8", invalid: :replace, undef: :replace, replace: "?").bytes rescue $!.class.name.sub("Encoding::", ""))]
              end
            "#,
        );
        // Every cell of the three that are now exact, counted: the
        // structure decides which byte pairs are cells, and the codec
        // decides which of those have a character.
        run_test_once(
            r#"
              %w[EUC-KR CP949 GB18030].map do |e|
                cells = 0
                unconvertible = 0
                (0x81..0xfe).each do |h|
                  (0x00..0xff).each do |l|
                    s = [h, l].pack("C*").dup.force_encoding(e)
                    next unless s.valid_encoding? && s.length == 1
                    cells += 1
                    begin
                      s.encode("UTF-8")
                    rescue
                      unconvertible += 1
                    end
                  end
                end
                [e, cells, unconvertible]
              end
            "#,
        );
    }

    #[test]
    fn inspect_escape_picks_by_character_not_by_byte() {
        // CRuby's `rb_str_inspect` picks its escape by whether the
        // bytes form a character: an ill-formed byte is written on its
        // own (`\xNN`, one per byte, and a printable byte after the run
        // stays outside it), while a valid multi-byte character with no
        // rendering is written whole in one `\x{...}`. A one-byte
        // character (Shift_JIS halfwidth katakana) has nothing to group,
        // so it is `\xNN` too. `#dump` is byte-oriented either way.
        run_test_once(
            r#"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); [s.inspect, s.dump] }; [
              f.call("EUC-JP", 0x41, 0x80, 0x42),
              f.call("EUC-JP", 0x41, 0x8F, 0xA1, 0x42),
              f.call("EUC-JP", 0x41, 0xA4, 0xA2, 0x42),
              f.call("EUC-JP", 0x8F, 0xA1, 0xA1),
              f.call("EUC-JP", 0x8E, 0xA1),
              f.call("EUC-JP", 0x8E),
              f.call("EUC-JP", 0x41, 0xFF, 0xFF, 0x42),
              f.call("Shift_JIS", 0x41, 0x81, 0x00),
              f.call("Shift_JIS", 0x41, 0x82, 0xA0, 0x42),
              f.call("Shift_JIS", 0x41, 0xA1, 0x42),
              f.call("Shift_JIS", 0x0A, 0xA1, 0xDF, 0xE0, 0x40),
              f.call("Emacs-Mule", 0x41, 0x81, 0xA0, 0x42),
              f.call("Emacs-Mule", 0x41, 0x80, 0x42),
              f.call("Emacs-Mule", 0x41, 0x0A, 0x1B, 0x80, 0x92, 0xA0, 0xB0),
            ])"#,
        );
    }

    #[test]
    fn inspect_named_escapes_and_hash_lookahead() {
        // The ASCII-incompatible byte encodings escape every byte, even
        // printable ASCII — but a control character that has a named
        // escape keeps it (`\e`, not `\x1B`). And the `#` before `$`,
        // `@` or `{` is escaped in *every* ASCII-compatible encoding,
        // not only UTF-8, so the inspected form never reads back as an
        // interpolation.
        run_test_once(
            r##"(g=->(enc){ s = [0x23,0x24,0x61,0x23,0x40,0x23,0x7B].pack("C*").force_encoding(enc); [s.inspect, s.dump] }; [
              (0..0x20).to_a.pack("C*").force_encoding("ISO-2022-JP").inspect,
              [0x41,0x0A,0x09,0x1B,0x22,0x5C,0x7F,0x80].pack("C*").force_encoding("ISO-2022-JP").inspect,
              [0x41,0x0A,0x1B,0x2B,0x80].pack("C*").force_encoding("UTF-7").inspect,
              g.call("UTF-8"), g.call("US-ASCII"), g.call("ASCII-8BIT"),
              g.call("ISO-8859-1"), g.call("EUC-JP"), g.call("Shift_JIS"),
              g.call("Emacs-Mule"), g.call("ISO-2022-JP"),
              "#$x".inspect, [0x5C,0x23,0x24].pack("C*").force_encoding("ASCII-8BIT").inspect,
            ])"##,
        );
    }

    #[test]
    fn inspect_and_case_map_by_encoding() {
        run_tests(&[
            // UTF-16/UTF-32: decode, ASCII escaped normally, non-ASCII
            // as \uXXXX / \u{XXXXX}.
            r#""\a".encode("UTF-16LE").inspect"#,
            r#""hello привет".encode("utf-16le").inspect"#,
            r#""\u{1F600}".encode("UTF-16LE").inspect"#,
            r#""\u{1F600}".encode("UTF-32BE").inspect"#,
            // ASCII-compatible non-Unicode multibyte: \x{..} per char.
            r#""\u{3042}".encode("EUC-JP").inspect"#,
            r#""aあb".encode("Shift_JIS").inspect"#,
            r#""あい".encode("EUC-JP").inspect"#,
            // US-ASCII / ASCII-8BIT / ISO-8859: per-byte, >=0x80 -> \xHH.
            r#""\xC2\xA9".dup.force_encoding("US-ASCII").inspect"#,
            r#""A\x80B".dup.force_encoding("US-ASCII").inspect"#,
            r#""\xA9".dup.force_encoding("ISO-8859-1").inspect"#,
            r#""\t\xA9z".dup.force_encoding("ASCII-8BIT").inspect"#,
            // Containers carry the element rule through.
            r#"["aあb".encode("EUC-JP")].inspect"#,
            r#"({ k: "x".encode("UTF-16BE") }).inspect"#,
            // In-place / pure case mapping on UTF-16 preserves the
            // encoding and matches the UTF-8 result.
            r#"a = "äÖü HeLLo".encode("utf-16le"); a.upcase!; a.encode("UTF-8")"#,
            r#"a = "äÖü HeLLo".encode("utf-16be"); a.downcase!; a.encode("UTF-8")"#,
            r#"a = "äÖü HeLLo".encode("utf-32le"); a.swapcase!; a.encode("UTF-8")"#,
            r#""äÖü heLLo".encode("utf-16le").capitalize.encode("UTF-8")"#,
            r#""abc".encode("utf-16le").upcase.encoding.name"#,
        ]);
    }

    #[test]
    fn string_clear_in_place() {
        run_tests(&[
            r##"s = +"hello"; s.clear; s"##,
            r##"s = +"hello"; s.clear.equal?(s)"##,
            // clear preserves the encoding tag (this depends on
            // `bytesplice` not changing the encoding).
            r##"s = +"abc".dup.force_encoding("Shift_JIS"); s.clear; s.encoding.name"##,
        ]);
    }

    #[test]
    fn string_upto_argument_handling() {
        // upto with a non-String argument that responds to `to_str`.
        run_test_with_prelude(
            r##""abc".upto(other).to_a"##,
            r##"
                other = Object.new
                def other.to_str; "abe"; end
            "##,
        );
        // upto with an Integer / Symbol raises TypeError.
        run_tests(&[
            r##"begin; "abc".upto(123) {}; rescue TypeError => e; "raised"; end"##,
            r##"begin; "a".upto(:c).to_a; rescue TypeError => e; "raised"; end"##,
        ]);
        // upto specials: digit-only / single-character ranges.
        run_tests(&[
            r##""8".upto("11").to_a"##,
            r##""9".upto("A").to_a"##,
            r##""z".upto("~").to_a"##,
        ]);
    }

    #[test]
    fn string_replace_preserves_encoding() {
        run_tests(&[
            // `replace` copies bytes *and* encoding from the source.
            r##"s = +"abc"; t = "xyz".dup.force_encoding("Shift_JIS"); s.replace(t); s.encoding.name"##,
            r##"s = +"abc"; t = "xyz".dup.force_encoding("Shift_JIS"); s.replace(t); s"##,
        ]);
    }

    #[test]
    fn string_new_no_arg_is_binary() {
        run_tests(&[
            // `String.new` (no arg) returns a BINARY-encoded empty
            // string per CRuby.
            r##"String.new.encoding.name"##,
            // With an argument, the source encoding is preserved.
            r##"String.new("abc").encoding.name"##,
            // `String.allocate` is also binary (String.new inherits the
            // allocator's default because no-arg #initialize is a no-op).
            r##"String.allocate.encoding.name"##,
            // `encoding:` forces the encoding of the fresh copy.
            r##"String.new("abc", encoding: "EUC-JP").encoding.name"##,
            r##"String.new(encoding: "UTF-8").encoding.name"##,
            // `capacity:` is accepted (pure allocation hint).
            r##"String.new("abc", capacity: 100)"##,
        ]);
    }

    #[test]
    fn string_subclass_initialize_with_keywords() {
        // `String.new` routes through the generic `Class#new`, so a
        // subclass-overridden `initialize` — including keyword
        // parameters — must be dispatched (the Arel::Nodes::SqlLiteral
        // shape: `initialize(string, retryable: false)`).
        run_test_once(
            r##"
        class KwStr < String
          attr_reader :opt
          def initialize(s, opt: :none)
            super(s)
            @opt = opt
          end
        end
        s = KwStr.new("abc", opt: 42)
        [s, s.class.name, s.opt, s.encoding.name]
        "##,
        );
    }

    #[test]
    fn string_to_f_underscores() {
        // `String#to_f` accepts underscores between two digits;
        // leading / trailing / consecutive underscores stop the run
        // (and any preceding digits are still returned).
        run_tests(&[
            r##""1_234_567.890_1".to_f"##,
            r##""-5_5e-5_0".to_f"##,
            r##""_9".to_f"##,
            r##""1__0".to_f"##,
            r##""1_".to_f"##,
            r##""1.".to_f"##,
            r##"" 1.2 ".to_f"##,
        ]);
    }

    #[test]
    fn string_dump_and_inspect_codepoint_forms() {
        // `dump`: `#` followed by `$` / `@` / `{` is escaped to `\#`,
        // BMP non-ASCII uses `\uNNNN`, supplementary uses `\u{N}`.
        run_tests(&[
            r##""\u{0080}".dump"##,
            r##""\u{10000}".dump"##,
            r##"("#" + "$").dump"##,
            r##"("#" + "@").dump"##,
            r##"("#" + "{").dump"##,
        ]);
        // `inspect`: same codepoint-form rules (BMP `\uNNNN`, beyond
        // BMP `\u{N}`).
        run_tests(&[r##""\u{0080}".inspect"##, r##""\u{0001}".inspect"##]);
    }

    #[test]
    fn string_encode_xml_option_validation() {
        // `:xml` option accepts only `:text` / `:attr`; anything else
        // raises ArgumentError before any conversion happens.
        run_tests(&[
            r##""abc".encode("UTF-8", xml: :text)"##,
            r##""abc".encode("UTF-8", xml: :attr)"##,
            r##"begin; "abc".encode("UTF-8", xml: :other); rescue ArgumentError => e; "raised"; end"##,
            r##"begin; (+"abc").encode!("UTF-8", xml: :other); rescue ArgumentError => e; "raised"; end"##,
        ]);
    }

    #[test]
    fn string_interpolation_preserves_invalid_utf8_bytes() {
        // String interpolation `#{...}` must copy operand bytes
        // verbatim rather than route them through
        // `String::from_utf8_lossy`, which would silently rewrite
        // invalid UTF-8 sequences as U+FFFD.
        run_tests(&[
            // Single broken byte appended.
            r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc#{x81}").bytes"##,
            // Broken byte sandwiched between valid prefixes.
            r##"x80 = [0x80].pack("C").force_encoding("utf-8"); ("a#{x80}b").bytes"##,
            // Empty operand still works.
            r##"empty = "".dup.force_encoding("ASCII-8BIT"); ("abc#{empty}").bytes"##,
            // Valid multibyte UTF-8 operand.
            r##"jp = "あ"; ("hi#{jp}").bytes"##,
            // The result keeps the operand encoding when only one
            // string operand is non-empty.
            r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("#{x81}").encoding.name"##,
        ]);
    }

    #[test]
    fn string_interpolation_formats_integers_in_place() {
        // A Fixnum operand is written into the result buffer directly
        // (no intermediate `to_s` String); the text must be exactly
        // `Integer#to_s`, and the result's encoding / code range must
        // negotiate as a 7-bit piece would.
        run_tests(&[
            r##"i = 0; ["#{i}", "#{-1}", "#{42}", "#{-9007199254740993}"]"##,
            r##"a = 2**62 - 1; b = -(2**62); c = 2**62; d = -(2**62) - 1; ["#{a}", "#{b}", "#{c}", "#{d}", "#{2**80}", "#{-(2**80)}"]"##,
            r##"s = "n#{1}#{22}#{333}"; [s, s.encoding.name, s.ascii_only?, s.valid_encoding?, s.frozen?]"##,
            r##"s = "あ#{1}い#{-2}う"; [s, s.encoding.name, s.ascii_only?, s.valid_encoding?, s.length]"##,
            r##"s = "v#{1.5}#{nil}#{true}#{:sym}#{2}"; [s, s.encoding.name]"##,
            // Results longer than the inline buffer.
            r##"s = "#{"x" * 30}#{123456789}#{"y" * 30}"; [s.bytesize, s.ascii_only?, s.valid_encoding?, s[28, 14]]"##,
            r##"x = "\xff".b; s = "#{x}#{7}"; [s.bytes, s.encoding.name, s.ascii_only?]"##,
            r##"e = "abc".encode("UTF-16LE"); s = "#{e}"; [s.encoding.name, s.bytesize]"##,
        ]);
        // A refined `Integer#to_s` still wins over the in-place path.
        run_test(
            r##"
            module IntTos
              refine Integer do
                def to_s; "<int>"; end
              end
            end
            using IntTos
            i = 5
            ["#{i}", "#{-1}#{i}", "#{2**70}"]
            "##,
        );
    }

    #[test]
    fn string_interpolation_never_calls_to_s_on_a_string() {
        // CRuby's `objtostring` returns a `T_STRING` operand as it is,
        // so neither a refined `String#to_s` nor a subclass override is
        // called for the literal pieces or for a String value, while a
        // refined `Integer#to_s` still is.
        run_test(
            r##"
            module StrTos
              refine String do
                def to_s; "R"; end
              end
              refine Integer do
                def to_s; "I"; end
              end
            end
            using StrTos
            class SubStr < String
              def to_s; "SUB"; end
            end
            s = "abc"
            ["#{s}", "<#{s}>", "#{1}#{s}", "#{SubStr.new("q")}", "#{:sym}#{nil}"]
            "##,
        );
    }

    #[test]
    fn string_interpolation_falls_back_when_to_s_returns_non_string() {
        // Exercises `concatenate_string_inner`'s else branch:
        // `tos_dispatch` returns the user-defined `to_s` result
        // verbatim, so a `to_s` override that returns a non-String
        // forces the bogus result to be discarded and replaced by
        // the default `Object#to_s` form (`#<ClassName:0xADDR>`),
        // matching CRuby's `rb_obj_as_string` semantics.
        //
        // Address bytes are non-deterministic, so each case asserts
        // structural shape via a regex match rather than the raw
        // concatenation.
        run_test(
            r##"
            class MTosInt; def to_s; 42; end; end
            class MTosNil; def to_s; nil; end; end
            class MTosAry; def to_s; [1, 2]; end; end
            class MTosNum; def to_s; 7; end; end
            class MTosOk;  def to_s; "ok"; end; end
            r1 = ("abc#{MTosInt.new}" =~ /\A abc\#<MTosInt:0x[0-9a-f]+> \z/x) ? "ok" : "fail"
            r2 = ("abc#{MTosNil.new}" =~ /\A abc\#<MTosNil:0x[0-9a-f]+> \z/x) ? "ok" : "fail"
            r3 = ("abc#{MTosAry.new}" =~ /\A abc\#<MTosAry:0x[0-9a-f]+> \z/x) ? "ok" : "fail"
            # Array instance with a singleton `to_s` falls back to its
            # real class (Array), not the singleton class.
            a = [1, 2]; def a.to_s; 99; end
            r4 = ("x#{a}y" =~ /\A x\#<Array:0x[0-9a-f]+>y \z/x) ? "ok" : "fail"
            # Sandwiched between String operands so the loop hits both
            # the String branch and the fallback branch in one call;
            # the fix must not desync the running encoding either.
            s = "lhs " + "rhs#{MTosNum.new}!"
            r5 = (s =~ /\A lhs\ rhs\#<MTosNum:0x[0-9a-f]+>! \z/x) ? "ok" : "fail"
            # Sanity: a `to_s` that *does* return a String still takes
            # the non-fallback (is_rstring_inner) path.
            r6 = "abc#{MTosOk.new}"
            [r1, r2, r3, r4, r5, r6]
            "##,
        );
    }

    // The 'R' / 'r' / '^' directives below are Ruby 4.1+ additions.
    // Our reference Ruby (4.0.1) doesn't know them, so we exercise
    // monoruby in isolation via `run_test_no_result_check` and use
    // `raise` for failure detection — `run_test` would not be useful
    // because every comparison would short-circuit on CRuby.

    #[test]
    fn string_unpack_uleb128_directive() {
        // 'R' decodes ULEB128 unsigned integers. Bit 7 of each byte
        // signals continuation; the payload is 7 bits per byte.
        run_test_no_result_check(
            r##"
            cases = [
                ["\x00",                                          [0]],
                ["\x01",                                          [1]],
                ["\x7f",                                          [127]],
                ["\x80\x01",                                      [128]],
                ["\xff\x7f",                                      [0x3fff]],
                ["\x80\x80\x01",                                  [0x4000]],
                ["\xff\xff\xff\xff\x0f",                          [0xffffffff]],
                ["\x80\x80\x80\x80\x10",                          [0x100000000]],
                # 64-bit max takes 10 bytes.
                ["\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01",      [0xffff_ffff_ffff_ffff]],
                # '*' decodes until the source is exhausted.
                ["\x01\x02",     [1, 2],   "R*"],
                ["\x7f\x80\x01", [127, 128], "R*"],
                # Incomplete tail under a fixed count → nil; under
                # '*' the partial run is silently dropped.
                ["\xFF",         [nil]],
                ["\xFF",         [],       "R*"],
            ]
            cases.each do |bytes, expected, directive|
                directive ||= "R"
                got = bytes.unpack(directive)
                raise "unpack(#{directive.inspect}) on #{bytes.bytes.inspect} " \
                      "→ #{got.inspect}, expected #{expected.inspect}" unless got == expected
            end

            # Round-trip via `pack('R')` for a representative range,
            # including the i32 / u32 / u64 boundaries.
            [0, 1, 127, 128, 16384, 65535, 4294967295,
             18446744073709551615].each do |i|
                got = [i].pack("R").unpack("R")[0]
                raise "pack/unpack roundtrip failed for #{i}: got #{got.inspect}" unless got == i
            end

            # `pack('R*')` accepts a stream of values.
            packed = [0, 127, 128, 16384].pack("R*")
            got = packed.unpack("R*")
            raise "pack(R*)/unpack(R*) failed: #{got.inspect}" unless got == [0, 127, 128, 16384]
            "##,
        );
    }

    #[test]
    fn string_modulo_to_ary_coercion() {
        // `String#%` calls `to_ary` on a non-Array, non-Hash argument
        // before falling back to "wrap in a singleton array". This
        // matches CRuby and lets a mock that defines `to_ary` drive
        // the splatted-arguments code path.
        run_test(
            r##"
            class MAry1; def to_ary; [3.14]; end; end
            class MAry2; def to_ary; [1, 2]; end; end
            class MAryBad; def to_ary; 5; end; end
            r1 = "%f" % MAry1.new
            r2 = "%d-%d" % MAry2.new
            r3 = begin
                   "%d" % MAryBad.new
                 rescue TypeError
                   "raised"
                 end
            [r1, r2, r3]
            "##,
        );
    }

    #[test]
    fn string_unpack_sleb128_directive() {
        // 'r' decodes SLEB128 signed integers. Same continuation
        // layout as ULEB128, but bit 6 of the final byte is sign-
        // extended.
        run_test_no_result_check(
            r##"
            cases = [
                ["\x00",         [0]],
                ["\x01",         [1]],
                ["\x7f",         [-1]],
                ["\x7e",         [-2]],
                ["\xff\x00",     [127]],
                ["\x80\x01",     [128]],
                ["\x81\x7f",     [-127]],
                ["\x80\x7f",     [-128]],
                ["\x00\x01\x7f", [0, 1, -1], "r*"],
                ["\xFF",         [nil]],
                ["\xFF",         [],         "r*"],
            ]
            cases.each do |bytes, expected, directive|
                directive ||= "r"
                got = bytes.unpack(directive)
                raise "unpack(#{directive.inspect}) on #{bytes.bytes.inspect} " \
                      "→ #{got.inspect}, expected #{expected.inspect}" unless got == expected
            end

            # Round-trip through `pack('r')` for both signs and the
            # transition points where a continuation byte is required.
            [-1, 0, 1, -127, 127, 128, -128, 16384, -16385,
             0x7fff_ffff, -0x8000_0000,
             0x7fff_ffff_ffff_ffff, -0x8000_0000_0000_0000].each do |i|
                got = [i].pack("r").unpack("r")[0]
                raise "pack/unpack roundtrip failed for #{i}: got #{got.inspect}" unless got == i
            end

            # `pack('r*')` for multiple values.
            packed = [-1, 0, 1, 128, -128].pack("r*")
            got = packed.unpack("r*")
            raise "pack(r*)/unpack(r*) failed: #{got.inspect}" unless got == [-1, 0, 1, 128, -128]
            "##,
        );
    }

    #[test]
    fn string_cmp_inverse_dispatch() {
        // When the rhs lacks `to_str`, `String#<=>` falls back to
        // `rhs.<=>(self)` and inverts the result. Returns nil if the
        // rhs lacks `<=>` too, or its `<=>` returns nil.
        run_test(
            r##"
            class MCmpNeg; def <=>(other); -1; end; end
            class MCmpZero; def <=>(other); 0; end; end
            class MCmpNil; def <=>(other); nil; end; end
            class MCmpStr; def to_str; "zzz"; end; end
            r1 = "abc" <=> MCmpNeg.new            # rhs.<=> -> -1, inverted -> 1
            r2 = "abc" <=> MCmpZero.new           # 0 inverts to 0
            r3 = ("abc" <=> MCmpNil.new).inspect  # nil
            r4 = ("abc" <=> Object.new).inspect   # neither to_str nor <=>
            r5 = "abc" <=> MCmpStr.new            # to_str path: "abc" < "zzz"
            [r1, r2, r3, r4, r5]
            "##,
        );
    }

    #[test]
    fn string_unpack_offset_directive() {
        // '^' returns the current byte offset since the start of the
        // unpack walk. The offset reflects all preceding directives,
        // including `X` (back), and is added to the optional
        // `offset:` keyword.
        run_test_no_result_check(
            r##"
            cases = [
                # Empty input — offset is the base offset (0).
                [""                 , "^"     , [0]                 ],
                # `^` doesn't consume; after `CC` we're at byte 1
                # (only one byte was actually available).
                ["a"                , "CC^"   , [97, nil, 1]        ],
                # `offset:` keyword bumps the reported offset.
                ["abc"              , ["^", { offset: 1 }], [1]     ],
                # `X` walks back; the offset reflects that.
                ["\x01\x02\x03\x04", "C3X2^" , [1, 2, 3, 1]         ],
                # `x` skips forward.
                ["\x01\x02\x03\x04", "Cx2^"  , [1, 3]               ],
                # Fixed-width string directives consume their full
                # width.
                ["foo"              , "A4^"   , ["foo", 3]          ],
                ["foo"              , "a4^"   , ["foo", 3]          ],
                ["foo"              , "Z5^"   , ["foo", 3]          ],
                # `*` consumes everything remaining.
                ["foo   "           , "A*^"   , ["foo", 6]          ],
                ["foo\0"            , "Z*^"   , ["foo", 4]          ],
            ]
            cases.each do |input, directive, expected|
                got = if directive.is_a?(Array)
                          input.unpack(directive[0], **directive[1])
                      else
                          input.unpack(directive)
                      end
                raise "unpack(#{directive.inspect}) on #{input.inspect} " \
                      "→ #{got.inspect}, expected #{expected.inspect}" unless got == expected
            end

            # `^` is unpack-only; pack treats it as a no-op (the
            # accompanying values are still consumed for any
            # surrounding directives, but `^` itself emits nothing).
            raise "pack('^') should be empty" unless [].pack("^") == ""
            raise "pack('C^C') should ignore '^'" unless [1, 2].pack("C^C") == "\x01\x02".b
            "##,
        );
    }

    #[test]
    fn string_eq_to_str_dispatch() {
        // `String#==` returns false for any non-String rhs that does
        // not respond to `to_str`. If the rhs *responds to* `to_str`,
        // `String#==` dispatches to `rhs == self` (without actually
        // calling to_str).
        run_test(
            r##"
            class MEqStrTrue; def to_str; "x"; end; def ==(o); true; end; end
            class MEqStrOnly; def to_str; "hello"; end; end
            r1 = "hello" == 5
            r2 = "hello" == :hello
            r3 = "hello" == Object.new
            r4 = "hello" == MEqStrTrue.new   # rhs#== returns true
            r5 = "hello" == MEqStrOnly.new   # rhs falls back to Object#== -> false
            [r1, r2, r3, r4, r5]
            "##,
        );
    }

    // ----- S2: encoding propagation through string-producing ops -----

    #[test]
    fn case_fast_path_basic() {
        // ASCII-only inputs cover the byte-level fast path; the slow
        // path is exercised via the UTF-8 / Turkic tests below.
        run_test(r#""Hello, World!".upcase"#);
        run_test(r#""Hello, World!".downcase"#);
        run_test(r#""Hello, World!".swapcase"#);
        run_test(r#""hello world".capitalize"#);
        run_test(r#""".upcase"#);
        run_test(r#""".downcase"#);
        run_test(r#""".capitalize"#);
        run_test(r#""".swapcase"#);
        // Mixed letters / digits / punctuation — non-letters pass through.
        run_test(r#""a1b2 c3!".upcase"#);
        run_test(r#""A1B2 C3!".downcase"#);
    }

    #[test]
    fn case_fast_path_turkic_falls_back() {
        // Turkic mode on ASCII can still produce non-ASCII output
        // (`i` → `İ`, `I` → `ı`), so the fast path must punt.
        run_test(r#""istanbul".upcase(:turkic)"#);
        run_test(r#""ISTANBUL".downcase(:turkic)"#);
    }

    #[test]
    fn case_fast_path_utf8_slow_path() {
        // Non-ASCII receivers always hit the slow path.
        run_test(r#""Café".upcase"#);
        run_test(r#""CAFÉ".downcase"#);
        run_test(r#""ß".downcase(:fold)"#);
    }

    #[test]
    fn case_bang_fast_path_changed_vs_nil() {
        // CRuby contract: bang variants return self on change, nil on no-op.
        run_test(
            r#"
              s = "hello".dup
              [s.upcase!, s, s.upcase!]
            "#,
        );
        run_test(
            r#"
              s = "HELLO".dup
              [s.downcase!, s, s.downcase!]
            "#,
        );
        run_test(
            r#"
              s = "Hello".dup
              [s.swapcase!, s]
            "#,
        );
        run_test(
            r#"
              s = "hello".dup
              [s.capitalize!, s, s.capitalize!]
            "#,
        );
        // Pure non-letters: no change → nil from the bang variant.
        run_test(
            r#"
              s = "1234!".dup
              [s.upcase!, s]
            "#,
        );
    }

    #[test]
    fn case_methods_preserve_encoding() {
        run_test(r#""hello".encode("US-ASCII").upcase.encoding.to_s"#);
        run_test(r#""HELLO".encode("US-ASCII").downcase.encoding.to_s"#);
        run_test(r#""hello".encode("US-ASCII").capitalize.encoding.to_s"#);
        run_test(r#""Hello".encode("US-ASCII").swapcase.encoding.to_s"#);
        // ASCII-8BIT receivers stay binary after case mapping.
        run_test(r#""abc".dup.force_encoding("ASCII-8BIT").upcase.encoding.to_s"#);
        // Bang variants too.
        run_test(
            r#"
              s = "hello".encode("US-ASCII")
              s.upcase!
              s.encoding.to_s
            "#,
        );
        run_test(
            r#"
              s = "Hello".encode("US-ASCII")
              s.swapcase!
              s.encoding.to_s
            "#,
        );
    }

    #[test]
    fn padding_methods_preserve_encoding() {
        run_test(r#""abc".encode("US-ASCII").ljust(5).encoding.to_s"#);
        run_test(r#""abc".encode("US-ASCII").rjust(5).encoding.to_s"#);
        run_test(r#""abc".encode("US-ASCII").center(5).encoding.to_s"#);
        // Width <= length: still preserves encoding.
        run_test(r#""abc".encode("US-ASCII").ljust(2).encoding.to_s"#);
        run_test(r#""abc".encode("US-ASCII").rjust(2).encoding.to_s"#);
    }

    #[test]
    fn pad_multibyte_pad_string() {
        // `ljust(N, "ab")` for the long-pad path — the partial cycle
        // at the end exercises the byte == char branch in `write_pad`.
        run_test(r#""x".ljust(10, "ab")"#);
        run_test(r#""x".rjust(10, "ab")"#);
        run_test(r#""x".center(10, "ab")"#);
        // Pad with multibyte chars: iter_char_bytes branch.
        run_test(r#""abc".ljust(5, "あ")"#);
        run_test(r#""abc".rjust(5, "あ")"#);
        run_test(r#""abc".center(5, "あ")"#);
        // Self multibyte + ASCII pad.
        run_test(r#""あ".ljust(5, "abc")"#);
        run_test(r#""あ".rjust(5, "abc")"#);
        run_test(r#""あい".center(7)"#);
        // Center asymmetric — extra char goes to the tail.
        run_test(r#""x".center(10, "ab")"#);
    }

    #[test]
    fn pad_no_op_returns_fresh_string() {
        // CRuby returns a NEW object when width ≤ length.
        run_test(
            r#"
              s = "abc"
              [s.ljust(2).equal?(s), s.rjust(2).equal?(s), s.center(2).equal?(s)]
            "#,
        );
        run_test(r#""abc".ljust(3)"#);
        run_test(r#""abc".rjust(3)"#);
        run_test(r#""abc".center(3)"#);
        run_test(r#""abc".ljust(-5)"#);
    }

    #[test]
    fn pad_encoding_compat_errors() {
        // Previously ljust/rjust silently accepted incompatible
        // encodings on the pad — the check now matches CRuby.
        run_test_error(
            r#"
              s = "abc".dup.force_encoding("EUC-JP")
              p = "x".dup.force_encoding("ISO-2022-JP")
              s.ljust(10, p)
            "#,
        );
        run_test_error(
            r#"
              s = "abc".dup.force_encoding("EUC-JP")
              p = "x".dup.force_encoding("ISO-2022-JP")
              s.rjust(10, p)
            "#,
        );
        run_test_error(
            r#"
              s = "abc".dup.force_encoding("EUC-JP")
              p = "x".dup.force_encoding("ISO-2022-JP")
              s.center(10, p)
            "#,
        );
    }

    #[test]
    fn pad_zero_width_pad_raises() {
        run_test_error(r#""abc".ljust(5, "")"#);
        run_test_error(r#""abc".rjust(5, "")"#);
        run_test_error(r#""abc".center(5, "")"#);
    }

    #[test]
    fn succ_walks_the_receivers_own_encoding() {
        // `#succ` used to increment a Unicode scalar and write its
        // UTF-8, whatever the receiver was labelled: an EUC-JP string
        // came back holding bytes that are not characters in EUC-JP.
        // CRuby carries in the receiver's own encoding — the successor
        // of Shift_JIS `0x7F` is `0xA1`, because `0x80..0xA0` lead
        // nothing there, and EUC-JP's carries instead.
        run_test_once(
            r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("EUC-JP", 0x00, 0x7F), f.call("Shift_JIS", 0x00, 0x7F),
              f.call("Emacs-Mule", 0x00, 0x7F), f.call("EUC-JP", 0x00, 0x80),
              f.call("Shift_JIS", 0x00, 0xDF), f.call("Shift_JIS", 0x00, 0xA0),
              f.call("EUC-JP", 0xA4, 0xA2), f.call("Shift_JIS", 0x82, 0xA0),
              f.call("EUC-JP", 0x8E, 0xA1), f.call("EUC-JP", 0x8F, 0xA1, 0xA1),
              f.call("EUC-JP", 0x5A), f.call("EUC-JP", 0x39),
              f.call("EUC-JP", 0x5A, 0xA4, 0xA2), f.call("Shift_JIS", 0x5A, 0x82, 0xA0),
              f.call("Emacs-Mule", 0x81, 0xA0, 0x5A), f.call("Emacs-Mule", 0x5A, 0x81, 0xFF),
              f.call("Shift_JIS", 0xB1), f.call("Shift_JIS", 0xDF),
              f.call("EUC-JP"), f.call("EUC-JP", 0x2D),
            ])"##,
        );
    }

    #[test]
    fn succ_on_broken_and_byte_receivers() {
        // The same walk answers where the UTF-8 one raised — a broken
        // receiver has no UTF-8 view, and CRuby steps its characters
        // anyway — and stops a BINARY or US-ASCII receiver from
        // stepping bytes its encoding has no character for.
        run_test_once(
            r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("UTF-8", 0x41, 0xFF, 0x42), f.call("UTF-8", 0x41, 0xFF),
              f.call("UTF-8", 0xFF), f.call("UTF-8", 0x7F),
              f.call("ASCII-8BIT", 0xFF), f.call("ASCII-8BIT", 0x41, 0xFF),
              f.call("ASCII-8BIT", 0x7A), f.call("US-ASCII", 0x7F),
              f.call("US-ASCII", 0x41, 0x80), f.call("US-ASCII", 0x7A),
              f.call("ISO-8859-1", 0xFF), f.call("ISO-8859-1", 0x41, 0xFF),
              f.call("IBM437", 0x9A), f.call("KOI8-R", 0xFF),
              f.call("TIS-620", 0xDA), f.call("TIS-620", 0xF9),
              f.call("UTF-8", 0xDF, 0xBF), f.call("UTF-8", 0xEF, 0xBF, 0xBF),
              f.call("UTF-8", 0xF4, 0x8F, 0xBF, 0xBF),
              f.call("UTF-8", 0x77, 0xCD, 0x99), f.call("UTF-8", 0x77, 0xE0, 0xA4, 0x83),
            ])"##,
        );
    }

    #[test]
    fn succ_walks_down_to_the_bottom_of_a_class() {
        // The carry is built from the smallest character of the class
        // the stepped one belongs to, which CRuby finds by walking
        // *down* (`enc_pred_char`). The walk crosses whatever byte
        // boundaries lie in the way — below NKO DIGIT ZERO the two-byte
        // UTF-8 tail has to borrow from the lead — and gives up when
        // the class holds one character only, leaving `#succ` to step
        // the character rather than the class.
        run_test_once(
            r##"(g=->(str){ begin; [str.succ.codepoints, str.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              g.call("߉"), g.call("߀"), g.call("٩"), g.call("٠"),
              g.call("၉"), g.call("၀"), g.call("９"), g.call("０"),
              g.call("ª"), g.call("µ"), g.call("ת"), g.call("ʰ"),
            ])"##,
        );
    }

    #[test]
    fn succ_wraps_within_the_byte_width_it_started_in() {
        // Stepping off the top of a width wraps to the bottom of the
        // same one rather than carrying: the successor of the last
        // two-byte Emacs-Mule character is the first, and with no
        // alphanumeric anywhere the rightmost *character* steps.
        run_test_once(
            r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("Emacs-Mule", 0x8F, 0xFF), f.call("Emacs-Mule", 0x81, 0xA0),
              f.call("Emacs-Mule", 0x8F, 0xFE), f.call("Emacs-Mule", 0x5A, 0x8F, 0xFF),
              f.call("EUC-JP", 0xA1, 0xA1), f.call("Shift_JIS", 0x81, 0x40),
              f.call("Shift_JIS", 0xFC, 0xFC), f.call("EUC-JP", 0xFE, 0xFE),
              f.call("EUC-JP", 0x8F, 0xFE, 0xFE), f.call("Emacs-Mule", 0x80),
              f.call("UTF-8", 0xF4, 0x8F, 0xBF, 0xBF), f.call("UTF-8", 0xC2, 0x80),
            ])"##,
        );
    }

    #[test]
    fn succ_asks_each_single_byte_encoding_its_own_table() {
        // Which high-half byte is a character at all, and which of them
        // Onigmo calls a letter, is per encoding: the ISO-8859 family
        // keeps C1 controls where the Windows pages put characters, an
        // undefined byte is no character, and Onigmo marks neither the
        // Hebrew of Windows-1255 nor the Arabic of Windows-1256 alpha,
        // so those step instead of wrapping.
        run_test_once(
            r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("ISO-8859-1", 0x9A), f.call("ISO-8859-2", 0xE1), f.call("ISO-8859-2", 0x9A),
              f.call("ISO-8859-3", 0xA5), f.call("ISO-8859-3", 0xE1), f.call("ISO-8859-15", 0xFF),
              f.call("Windows-1255", 0xE0), f.call("Windows-1256", 0xC1),
              f.call("Windows-1252", 0xFF), f.call("Windows-1250", 0xFF),
              f.call("KOI8-U", 0xFF), f.call("TIS-620", 0xFB),
              f.call("Windows-1258", 0xCC), f.call("Windows-1258", 0xEC),
              f.call("Windows-1258", 0xCB), f.call("Windows-1257", 0xFF),
              f.call("ISO-8859-3", 0xAE), f.call("ISO-8859-7", 0xD2),
            ])"##,
        );
    }

    #[test]
    fn succ_preserves_encoding() {
        run_test(r#""a".encode("US-ASCII").succ.encoding.to_s"#);
        run_test(r#""z".encode("US-ASCII").next.encoding.to_s"#);
    }

    // ----- S3: encoding-aware == / casecmp -----

    #[test]
    fn equality_considers_encoding_compatibility() {
        // Same content + ASCII-compat encodings → equal.
        run_test(
            r#""hello".dup.force_encoding("UTF-8") == "hello".dup.force_encoding("ISO-8859-1")"#,
        );
        // Both empty even with non-ASCII-compat → equal (compat returns the left).
        run_test(r#""".dup.force_encoding("UTF-16BE") == "".dup.force_encoding("UTF-8")"#);
    }

    #[test]
    fn casecmp_returns_nil_on_incompatible_encoding() {
        // ASCII-only content with mismatched non-ASCII-compat side
        // → nil (encoding compat check).
        run_test(
            r#"
              a = "abc".dup.force_encoding("UTF-8")
              b = "abc".dup.force_encoding("UTF-16BE")
              a.casecmp(b)
            "#,
        );
    }

    #[test]
    fn equality_fast_path_checks_encoding() {
        // The runtime `eq_values_bool` fast path used to skip the
        // encoding compat check, so non-ASCII bytes with different
        // encodings compared `true` even though they represent
        // different code points. CRuby returns `false`.
        run_test(
            r#""\xff".dup.force_encoding("UTF-8") == "\xff".dup.force_encoding("ISO-8859-1")"#,
        );
        // The receiver's `==` and the bypass-able `send(:==, ...)`
        // path agree.
        run_test(
            r#"
              a = "\xff".dup.force_encoding("UTF-8")
              b = "\xff".dup.force_encoding("ISO-8859-1")
              [a == b, a.eql?(b), a.send(:==, b)]
            "#,
        );
    }

    // ----- S2 expansion: gsub / sub / scan / split / delete / tr / squeeze -----

    #[test]
    fn gsub_preserves_encoding() {
        // gsub with String pattern + String replacement.
        run_test(r#""abc".dup.force_encoding("US-ASCII").gsub("b", "x").encoding.to_s"#);
        // gsub with Regexp + String.
        run_test(r#""abc".dup.force_encoding("US-ASCII").gsub(/b/, "x").encoding.to_s"#);
        // gsub with Regexp + block.
        run_test(r#""abc".dup.force_encoding("US-ASCII").gsub(/b/) { |m| "X" }.encoding.to_s"#);
        // sub variants too.
        run_test(r#""abc".dup.force_encoding("US-ASCII").sub("a", "z").encoding.to_s"#);
        run_test(r#""abc".dup.force_encoding("US-ASCII").sub(/a/) { "Z" }.encoding.to_s"#);
    }

    #[test]
    fn scan_preserves_encoding() {
        // Single-capture: each match string carries the receiver's encoding.
        run_test(
            r#"
              s = "abcabc".dup.force_encoding("US-ASCII")
              s.scan(/[ab]/).map(&:encoding).map(&:to_s).uniq
            "#,
        );
        // Multi-capture: nested array elements likewise.
        run_test(
            r#"
              s = "ab12cd34".dup.force_encoding("US-ASCII")
              s.scan(/(\w)(\d)/).flatten.map(&:encoding).map(&:to_s).uniq
            "#,
        );
    }

    #[test]
    fn split_preserves_encoding() {
        run_test(
            r#""a,b,c".dup.force_encoding("US-ASCII").split(",").map(&:encoding).map(&:to_s).uniq"#,
        );
        run_test(
            r#""abc".dup.force_encoding("US-ASCII").split("").map(&:encoding).map(&:to_s).uniq"#,
        );
        // Regexp split too.
        run_test(
            r#""a1b2c".dup.force_encoding("US-ASCII").split(/\d/).map(&:encoding).map(&:to_s).uniq"#,
        );
    }

    #[test]
    fn delete_squeeze_tr_preserve_encoding() {
        run_test(r#""abcabc".dup.force_encoding("US-ASCII").delete("b").encoding.to_s"#);
        run_test(r#""aabbcc".dup.force_encoding("US-ASCII").squeeze.encoding.to_s"#);
        run_test(r#""abc".dup.force_encoding("US-ASCII").tr("ab", "xy").encoding.to_s"#);
        run_test(r#""abcc".dup.force_encoding("US-ASCII").tr_s("c", "X").encoding.to_s"#);
    }

    // ----- S2 broader rollout -----

    #[test]
    fn partition_preserves_encoding() {
        // Found-separator path: returns String pieces (already
        // encoding-correct via slicing) — sanity-check.
        run_test(
            r#"
              s = "ab,cd".dup.force_encoding("US-ASCII")
              s.partition(",").map(&:encoding).map(&:to_s)
            "#,
        );
        // Not-found path used to return UTF-8 empty strings.
        run_test(
            r#"
              s = "abc".dup.force_encoding("US-ASCII")
              s.partition("X").map(&:encoding).map(&:to_s)
            "#,
        );
        run_test(
            r#"
              s = "abc".dup.force_encoding("US-ASCII")
              s.rpartition("X").map(&:encoding).map(&:to_s)
            "#,
        );
    }

    #[test]
    fn chilled_string_warns_on_singleton_and_ivar() {
        // CRuby runs the chilled check in `singleton_class_of` and
        // `rb_ivar_set` too, and adjacent string literals are folded
        // into one *literal* — so all of these warn. Execute-only: the
        // message text/stream differs from CRuby's.
        run_test_no_result_check(
            r#"
            Warning[:deprecated] = true
            cap = Object.new
            def cap.write(*a) (@b ||= +""); @b << a.join; end
            def cap.b; @b || ""; end
            def cap.clear; @b = +""; end
            old = $stderr
            $stderr = cap
            begin
              got = []
              [-> { "chilled".singleton_class },
               -> { "chilled".instance_variable_set(:@ivar, 42) },
               -> { s = "still" "+chilled"; s << "-mutated"; s },
               -> { s = "chilled"; def s.foo; end },
               -> { "chilled".extend(Module.new) },
               -> { :chilled.to_s.singleton_class },
               -> { :chilled.to_s.instance_variable_set(:@ivar, 42) }].each do |l|
                cap.clear
                l.call
                got << cap.b
              end
            ensure
              $stderr = old
            end
            got[0..4].each_with_index do |msg, i|
              raise "literal #{i}: #{msg.inspect}" unless msg.include?("literal string will be frozen")
            end
            got[5..6].each_with_index do |msg, i|
              raise "symbol #{i}: #{msg.inspect}" unless msg.include?("string returned by :chilled.to_s")
            end
            # The folded literal really is one string, not a concat.
            raise "not folded" unless ("still" "+chilled") == "still+chilled"
            :ok
            "#,
        );
    }

    #[test]
    fn conversion_protocol_follows_check_funcall() {
        run_tests(&[
            // `to_str` reached through respond_to? + method_missing.
            r#"o = Object.new
               def o.respond_to?(a, *) true end
               def o.method_missing(*a) "o" end
               ["hello".rindex(o), "hello".byterindex(o), "hello".match(o)[0]]"#,
            // ... and a plain `to_str`.
            r#"o = Object.new; def o.to_str() "lo" end
               ["hello".rindex(o), "hello".byterindex(o), "hello".match(o)[0]]"#,
            // `String.try_convert` is `rb_check_convert_type`: no
            // `to_str` and a nil answer are both nil, only a non-nil
            // non-String is the TypeError.
            r#"o = Object.new; def o.to_str; nil; end
               [String.try_convert(o), String.try_convert(Object.new), String.try_convert("x")]"#,
            r#"o = Object.new; def o.to_str; 1; end
               begin; String.try_convert(o); rescue => e; [e.class.to_s, e.message]; end"#,
            // `String#[]` takes no `to_str`: `NUM2LONG`'s TypeError.
            r#"o = Object.new; def o.to_str; "ell"; end
               begin; "hello"[o]; rescue => e; [e.class.to_s, e.message]; end"#,
            r#"o = Object.new; def o.to_int; 1; end; "hello"[o]"#,
            // `insert` converts the replacement before range-checking.
            r#"[Object.new, []].map do |other|
                 begin; "abcd".insert(-6, other); rescue => e; [e.class.to_s, e.message]; end
               end"#,
            // `[]=` calls `to_str` exactly once.
            r#"n = 0
               rep = Object.new
               rep.define_singleton_method(:to_str) { n += 1; 42 }
               err = begin; s = "hello".dup; s[0, 2] = rep; nil; rescue => e; [e.class.to_s, e.message]; end
               [err, n]"#,
            // A Regexp subclass overriding #match sees String#match.
            r#"rec = []
               klass = Class.new(Regexp) do
                 define_method(:match) { |*args| rec << [:match, *args]; super(*args) }
               end
               ["hello".match(klass.new("."))[0], rec]"#,
        ]);
    }

    #[test]
    fn to_c_parses_cruby_grammar() {
        run_tests(&[
            // Integer / Float / Rational parts keep their class.
            r#"["3", "-3", "2.3", "-2.3", "2e3+4i", "2E3+2E4i"].map { |s| c = s.to_c; [c.to_s, c.real.class.to_s, c.imaginary.class.to_s] }"#,
            r#"["2/3", "-2/3", "4+2/3i", "7-2/3i", "1/3", "4/2", "1.0/3", "1.5/2", "1e2/3", "1_0/2_0", "2/3i", "-2/3i"].map { |s| c = s.to_c; [c.to_s, c.real.class.to_s, c.imaginary.class.to_s] }"#,
            // Every imaginary unit letter, and the bare unit.
            r#"["79+4i", "79+4I", "79+4j", "79+4J", "79-i", "79+i", "i", "-i", "+i", "I"].map { |s| s.to_c.to_s }"#,
            // A leading letter that happens to be a unit is the unit.
            r#"["Infinity", "-Infinity", "Insecure", "-Insecure", "NaN", "ruby", ""].map { |s| s.to_c.to_s }"#,
            // Polar form.
            r#"["79@4", "-79@4", "79@-4"].map { |s| s.to_c.to_s }"#,
            // Underscores, surrounding space and trailing garbage.
            r#"["7_9+4_0i", "  79+4i", "79+4i  ", "79+4iruby", "7__9+4__0i", "1+2i+3i", "1i2"].map { |s| s.to_c.to_s }"#,
            // Incomplete tails fall back to what was read.
            r#"["1e", "1/", "1@", "3+", "3-", "2/-3", ".5", "-.5", ".5i", "5.", "+3"].map { |s| s.to_c.to_s }"#,
            // A zero denominator raises.
            r#"begin; "3/0".to_c; rescue => e; e.class.to_s; end"#,
        ]);
    }

    #[test]
    fn index_assign_range_resolves_like_cruby() {
        run_tests(&[
            // A zero-width range inserts; the exclusive bound must be
            // folded *after* the negative bound, not before.
            r#"s = "hello".dup; s[0...0] = ""; s"#,
            r#"s = "hello".dup; s[0...0] = "X"; s"#,
            r#"s = "hello".dup; s[2...2] = "Y"; s"#,
            r#"s = "hello".dup; s[-1...-1] = "Z"; s"#,
            r#"s = "hello".dup; s[0..0] = ""; s"#,
            r#"s = "hello".dup; s[0...-1] = "X"; s"#,
            r#"s = "hello".dup; s[2..-99] = "X"; s"#,
            r#"s = "hello".dup; s[3..1] = "X"; s"#,
            // Beginless / endless ranges.
            r#"s = "hello".dup; s[..2] = "X"; s"#,
            r#"s = "hello".dup; s[2..] = "X"; s"#,
            r#"s = "hello".dup; s[..-4] = "X"; s"#,
            // An out-of-range begin raises, spelled with the range's
            // own dots.
            r#"begin; s = "hello".dup; s[6...7] = "X"; rescue => e; [e.class.to_s, e.message]; end"#,
            r#"begin; s = "hello".dup; s[-6..1] = "X"; rescue => e; e.message; end"#,
            // Non-UTF-8 receivers take the byte route through the same
            // resolution.
            r#"s = "abc".dup.force_encoding("euc-jp"); s[0...0] = "X"; [s.bytes, s.encoding.to_s]"#,
        ]);
    }

    #[test]
    fn dump_and_undump_round_trip_the_encoding() {
        run_tests(&[
            r#""abc".encode("utf-16be").dump"#,
            r#""abc".encode("utf-16le").dump"#,
            r#"s = "abc".encode("utf-16be").dump.undump; [s.bytes, s.encoding.to_s]"#,
            r#"s = "¤¢".dup.force_encoding("euc-jp"); [s.dump, s.dump.undump.bytes]"#,
            r#"["abc".dump, "ÿ".b.dump, "aあ".dump]"#,
            r#"'"\x00a".force_encoding("UTF-16BE")'.undump.bytes"#,
            r#"begin; '"a".dup.force_encoding("nonexistent")'.undump; rescue => e; e.message; end"#,
            r#"begin; '"a".dup'.undump; rescue => e; e.message; end"#,
            r#"begin; '"abc'.undump; rescue => e; e.message; end"#,
            r#"begin; 'abc"'.undump; rescue => e; e.message; end"#,
            r#"'"\x2E force_encoding(\""'.undump.bytes"#,
        ]);
    }

    #[test]
    fn prepend_snapshots_its_arguments() {
        run_tests(&[
            r#"s = "hello".dup; s.prepend(s, s); s"#,
            r#"s = "b".dup; [s.prepend("a"), s]"#,
            r#"s = "c".dup; [s.prepend("a", "b"), s]"#,
            r#"s = "a".dup; [s.prepend, s]"#,
        ]);
    }

    #[test]
    fn sum_without_a_mask_and_scan_group_yield() {
        run_tests(&[
            // `n <= 0` (and a width at or past the accumulator's) means
            // no mask at all.
            r#"["hello".sum, "hello".sum(0), "hello".sum(-1), "hello".sum(4),
                "hello".sum(8), "hello".sum(64), "hello".sum(100)]"#,
            // `scan` yields the groups as one Array argument.
            r#"r = []; "hello world".scan(/(o)(r)?/) { |a| r << a }; r"#,
            r#"r = []; "hello world".scan(/(o)(r)?/) { |a, b| r << [a, b] }; r"#,
            r#"r = []; "hello".scan(/(l)/) { |a| r << a }; r"#,
            r#"r = []; "hello".scan(/l/) { |a| r << a }; r"#,
            r#"r = []; "hello".scan(/(h)(e)(l)/) { |*a| r << a }; r"#,
            r#""hello world".scan(/(o)(r)?/)"#,
        ]);
    }

    #[test]
    fn pad_result_takes_the_negotiated_encoding() {
        run_tests(&[
            // Padding actually added negotiates with the pad's encoding …
            r#"s = "abc".dup.force_encoding("US-ASCII")
               [s.ljust(5, "\u3042").encoding.to_s,
                s.rjust(5, "\u3042").encoding.to_s,
                s.center(7, "\u3042").encoding.to_s]"#,
            // … while an unpadded copy and the default space keep self's.
            r#"s = "abc".dup.force_encoding("US-ASCII")
               [s.ljust(2, "\u3042").encoding.to_s, s.ljust(5).encoding.to_s]"#,
            r#""abc".dup.force_encoding("US-ASCII").ljust(5, "\u3042")"#,
            r#""\u3042\u3042".ljust(5, "x").encoding.to_s"#,
        ]);
    }

    #[test]
    fn index_rindex_reject_an_incompatible_regexp() {
        run_tests(&[
            // A regexp pinned to a native codec compiles, and refuses a
            // subject in another encoding.
            r#"r = Regexp.new("\u308C".encode("euc-jp"))
               [r.source.bytes, r.encoding.to_s, r.fixed_encoding?]"#,
            r#"r = Regexp.new("\u308C".encode("euc-jp"))
               "\u3042\u308C".encode("euc-jp").index(r)"#,
            r#"r = Regexp.new("\u308C".encode("euc-jp"))
               begin; "\u3042\u308C".index(r); rescue => e; [e.class.to_s, e.message]; end"#,
            r#"r = Regexp.new("\u308C".encode("euc-jp"))
               begin; "\u3042\u308C".rindex(r); rescue => e; e.class.to_s; end"#,
            r#"r = Regexp.new("\u308C".encode("euc-jp"))
               begin; "\u3042\u308C".byteindex(r); rescue => e; e.class.to_s; end"#,
        ]);
    }

    #[test]
    fn paragraph_mode_counts_crlf_as_one_newline() {
        run_tests(&[
            r#""hello\nworld\r\n\r\n\nand\nuniverse\n\r\n\n\n\n".lines("")"#,
            r#""hello\r\nworld\n\n\nand\nuniverse\n\n\n\r\n\r\ndog".lines("")"#,
            r#""hello\nworld\n\n\nand\nuniverse\n\n\n\n\n".lines("")"#,
            r#""hello\nworld\n\n\nand\nuniverse\n\n\n\n\ndog".lines("")"#,
            r#""a\r\n\r\nb".lines("", chomp: true)"#,
        ]);
    }

    #[test]
    fn byteslice_range_end_below_zero_is_empty_not_nil() {
        run_tests(&[
            r#"["".byteslice(0..-1), "".byteslice(0...-1), "".byteslice(0..-5)]"#,
            r#"["hello".byteslice(0..-99), "hello".byteslice(2..-99), "hello".byteslice(-1..-99)]"#,
            // An out-of-range *begin* is still nil.
            r#"["hello".byteslice(-99..1), "hello".byteslice(6..-1)]"#,
            r#"["hello".byteslice(5..-1), "hello".byteslice(1..3)]"#,
        ]);
    }

    #[test]
    fn string_subclass_conversions_return_plain_strings() {
        run_tests(&[
            r#"class MyStr1 < String; end
               s = MyStr1.new("hello")
               [s.to_s.class.to_s, s.to_str.class.to_s, s.to_s == "hello",
                s.partition("l").map { |x| x.class.to_s },
                s.partition("x").map { |x| x.class.to_s },
                s.rpartition("x").map { |x| x.class.to_s },
                s.partition(/l./).map { |x| x.class.to_s }]"#,
            // A plain String is still its own `to_s`.
            r#"s = "hello"; s.to_s.equal?(s)"#,
        ]);
    }

    #[test]
    fn ord_and_chop_decode_fixed_width_encodings() {
        run_tests(&[
            // `ord` / `codepoints` decode a character, they do not
            // report its leading byte.
            r#""\n".encode("utf-32be").ord"#,
            r#""\n".encode("utf-16le").ord"#,
            r#""\u3042".encode("utf-16be").ord"#,
            r#""\u{1F600}".encode("utf-16le").ord"#,
            r#"s = "\u{1F600}a".encode("utf-16le"); [s.length, s.chars.map(&:bytes), s.reverse.bytes]"#,
            r#""\xD8".b.dup.force_encoding("utf-16le").length"#,
            r#""\u{1F600}".encode("utf-32be").codepoints"#,
            r#""ab".encode("utf-16be").codepoints"#,
            // ... so `chop` strips a whole CR LF in those encodings.
            r#""abc\r\n".encode("utf-32be").chop.bytes"#,
            r#""abc\r\n".encode("utf-16le").chop.bytes"#,
            r#"s = "abc\r\n".encode("utf-32be").dup; s.chop!; s.bytes"#,
            r#""abc\r\n".chop"#,
            // A frozen receiver raises even with nothing to chop.
            r#"begin; "".freeze.chop!; rescue => e; e.class.to_s; end"#,
            // An empty prefix / suffix is "no change" …
            r#"s = "hello".dup; [s.delete_prefix!(""), s.delete_suffix!(""), s]"#,
            // … but a frozen receiver still raises, match or not.
            r#"["", "xyz", "llo"].map do |suf|
                 begin; "hello".freeze.delete_suffix!(suf); rescue => e; e.class.to_s; end
               end"#,
            r#"["", "xyz", "hel"].map do |pre|
                 begin; "hello".freeze.delete_prefix!(pre); rescue => e; e.class.to_s; end
               end"#,
        ]);
    }

    #[test]
    fn unpack_seek_directives_and_strict_base64() {
        run_tests(&[
            // '@' seeks absolutely: bare is 0, '*' does not move.
            r#""\x01\x02\x03\x04".unpack("C2@C")"#,
            r#""\x01\x02\x03\x04".unpack("C2@*C")"#,
            r#""\x01\x02\x03\x04".unpack("C2@4C")"#,
            r#""\x01\x02\x03\x04".unpack("C3@2C")"#,
            // 'X*' rewinds by the *unread* bytes, and may not pass the
            // start of the string.
            r#""abcd".unpack("C3X*C")"#,
            r#"begin; "abcd".unpack("CX*C"); rescue => e; e.class.to_s; end"#,
            r#""\x01\x02\x03\x04".unpack("C3XC")"#,
            r#""\x01\x02\x03\x04".unpack("C3X0C")"#,
            // 'm0' is strict base64; 'm' skips what it cannot read.
            r#""dGVzdA==".unpack("m0")"#,
            r#""dGV%zdA==".unpack("m")"#,
            r#"begin; "dGV%zdA==".unpack("m0"); rescue => e; [e.class.to_s, e.message]; end"#,
            r#"begin; "dGVzdA".unpack("m0"); rescue => e; e.class.to_s; end"#,
            r#"begin; "dGVzdA==\n".unpack("m0"); rescue => e; e.class.to_s; end"#,
            r#""".unpack("m0")"#,
            // Lenient 'm' (pack.c): a stray byte is skipped, a short final
            // group still yields its bytes, and '=' ends the stream.
            r#""%3D".unpack("m")"#,
            r#""eyJrZXkiOnsibiI6InR0dCJ9fQ".unpack("m")"#,
            r#""XU2VuZCByZWluZm9yY2VtZW50cw===".unpack("m")"#,
            r#""YQ=Zm9v".unpack("m")"#,
            r#""Y".unpack("m")"#,
            r#""YW\nJj".unpack("m")"#,
            // 'w' decodes a BER integer of any width.
            r#""\x84\x80\x80\x80\x80\x80\x80\x80\x80\x00".unpack("w")"#,
            r#""\x00\xce\x0f\x84\x80\x80\x80\x80\x80\x80\x80\x80\x00\x01\x00".unpack("w*")"#,
        ]);
    }

    #[test]
    fn unpack_h_b_returns_us_ascii() {
        // CRuby tags `H`/`h`/`B`/`b` unpack results as US-ASCII,
        // regardless of the receiver's encoding. monoruby used to
        // return UTF-8.
        run_test(r#""\x01".unpack("H")[0].encoding.to_s"#);
        run_test(r#""\x01".unpack("h")[0].encoding.to_s"#);
        run_test(r#""\x01".unpack("B")[0].encoding.to_s"#);
        run_test(r#""\x01".unpack("b")[0].encoding.to_s"#);
        // Non-UTF-8 receiver still produces US-ASCII output.
        run_test(
            r#"
              s = "abc".dup.force_encoding("ASCII-8BIT")
              s.unpack("H4").first.encoding.to_s
            "#,
        );
    }

    #[test]
    fn slice_regexp_preserves_encoding() {
        // `String#[]` / `slice` with a Regexp arg preserves the
        // receiver's encoding on the matched substring.
        run_test(
            r#"
              s = "hello".dup.force_encoding("US-ASCII")
              s[/ell/].encoding.to_s
            "#,
        );
        run_test(
            r#"
              s = "hello".dup.force_encoding("US-ASCII")
              s[/(ll)/, 1].encoding.to_s
            "#,
        );
        run_test(
            r#"
              s = "abc".dup.force_encoding("US-ASCII")
              s[/(?<x>b)/, "x"].encoding.to_s
            "#,
        );
        // String-substring form: the result inherits the
        // *argument's* encoding (matching CRuby —
        // `s[bin_string]` is BINARY even when `s` is US-ASCII).
        run_test(
            r#"
              s = "abcdef".dup.force_encoding("US-ASCII")
              arg = "bcd".dup.force_encoding("BINARY")
              s[arg].encoding.to_s
            "#,
        );
    }

    // ----- S3 broader rollout -----

    #[test]
    fn modulo_preserves_format_encoding() {
        // The format string's encoding wins when args are compat.
        run_test(r#"("abc %s".dup.force_encoding("US-ASCII") % "x").encoding.to_s"#);
        // Negotiation between BINARY/UTF-8: passing a non-ASCII
        // chr (0xC3 single byte = invalid UTF-8) keeps BINARY.
        run_test(r#"("hello %s" % 195.chr).encoding.to_s"#);
    }

    #[test]
    fn modulo_raises_on_incompatible_encodings() {
        // UTF-8 format + UTF-16LE arg → CompatibilityError.
        run_test_error(r#""hello %s".encode("utf-8") % "world".encode("UTF-16LE")"#);
    }

    #[test]
    fn cmp_breaks_ties_by_encoding() {
        // Same bytes, different non-ASCII encodings → encoding
        // ordinal breaks the tie. UTF-8 < ISO-8859-1.
        run_test(
            r#"
              a = [0xFF].pack("C").force_encoding("UTF-8")
              b = [0xFF].pack("C").force_encoding("ISO-8859-1")
              [a <=> b, b <=> a]
            "#,
        );
        // 7-bit ASCII content tied across encodings stays 0.
        run_test(
            r#"
              a = "abc".dup.force_encoding("UTF-8")
              b = "abc".dup.force_encoding("US-ASCII")
              a <=> b
            "#,
        );
        // Empty strings in incompatible encodings are 0
        // (compatible_encoding returns the left side).
        run_test(
            r#"
              ("" <=> "".dup.force_encoding("ISO-2022-JP"))
            "#,
        );
    }

    #[test]
    fn upto_terminates_on_an_empty_receiver() {
        // `"".succ` is `""`, so a walk that stops when the current
        // value passes `max` never stops at all — `"".upto("")` ran
        // until the process died. CRuby walks until the current value
        // equals `max.succ` and stops as soon as the successor outgrows
        // `max` or comes back empty, which makes `"".upto("")` empty and
        // `"".upto("a")` exactly one yield.
        run_test_once(
            r##"(f=->(a, b, ex){ begin; a.upto(b, ex).to_a; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("", "", false), f.call("", "", true),
              f.call("", "a", false), f.call("", "a", true),
              f.call("a", "", false), f.call("a", "", true),
              f.call("a", "a", false), f.call("a", "a", true),
              f.call("a", "e", false), f.call("a", "e", true),
              f.call("y", "z", false), f.call("zz", "aaa", false),
              f.call("a9", "b1", false), f.call("8", "11", false),
              f.call("9", "A", false), f.call("Y", "b", false),
              f.call("08", "11", false), f.call("ab", "a", false),
              f.call("1.2", "1.4", false),
            ])"##,
        );
    }

    #[test]
    fn upto_raises_on_incompatible_encodings() {
        run_test_error(
            r#"
              char1 = "a".dup.force_encoding("EUC-JP")
              char2 = "b".dup.force_encoding("ISO-2022-JP")
              char1.upto(char2) {}
            "#,
        );
    }

    #[test]
    fn reverse_basic() {
        run_test(r#""".reverse"#);
        run_test(r#""a".reverse"#);
        run_test(r#""abc".reverse"#);
        run_test(r#""abcdefghij" * 5"#);
        run_test(r#"("Hello, World!" * 8).reverse"#);
    }

    #[test]
    fn reverse_utf8() {
        run_test(r#""あいう".reverse"#);
        run_test(r#""日本語".reverse"#);
        // Combining-mark form: codepoint reverse swaps the base
        // letter and the combining acute (NOT a grapheme reverse).
        run_test(r#""é".reverse"#);
        run_test(r#""abcあいう".reverse"#);
    }

    #[test]
    fn reverse_preserves_encoding() {
        run_test(r#""abc".reverse.encoding.to_s"#);
        run_test(r#""abc".b.reverse.encoding.to_s"#);
        run_test(r#""abc".encode("US-ASCII").reverse.encoding.to_s"#);
        run_test(r#""abcあ".reverse.encoding.to_s"#);
    }

    #[test]
    fn reverse_broken_utf8_walks_per_byte() {
        // Truncated leading byte stays as its own char.
        run_test(r#""\xC3".dup.force_encoding("UTF-8").reverse.bytes"#);
        // Mixed valid + invalid: per-codepoint reverse keeps the
        // invalid byte in place between the two ASCII chars.
        run_test(r#""a\xC3z".dup.force_encoding("UTF-8").reverse.bytes"#);
        run_test(r#""a\xC3z".dup.force_encoding("UTF-8").reverse.valid_encoding?"#);
    }

    #[test]
    fn reverse_bang_in_place_and_frozen() {
        run_test(
            r#"
              s = "abcあ".dup
              t = s.reverse!
              [s, t, s.equal?(t)]
            "#,
        );
        run_test_error(r#""abc".dup.freeze.reverse!"#);
    }

    #[test]
    fn eucjp_sjis_char_width() {
        // Stateless multibyte (EUC-JP / Shift_JIS) character boundaries
        // must match CRuby (P0 of the per-encoding iteration layer).
        run_tests(&[
            r#""あい".encode("EUC-JP").length"#,
            r#""あい".encode("EUC-JP").each_char.map(&:bytesize)"#,
            r#""ｱｲ".encode("EUC-JP").length"#, // 0x8E kana
            r#""abc".force_encoding("EUC-JP").length"#,
            r#""あAい".encode("Shift_JIS").length"#,
            r#""あAい".encode("Shift_JIS").each_char.map(&:bytesize)"#,
            r#""ﾊﾝｶｸ".encode("Shift_JIS").length"#, // half-width kana
            r#""日本語".encode("EUC-JP").reverse.encode("UTF-8")"#,
            r#""日本語".encode("Shift_JIS").chars.map { |c| c.encode("UTF-8") }"#,
            // EUC-JP 0x8F lead = JIS X 0212 (3-byte char).
            r#"("\x8F\xA2\xAF".dup.force_encoding("EUC-JP")).length"#,
            r#"("\x8F\xA2\xAF" + "A").dup.force_encoding("EUC-JP").each_char.map(&:bytesize)"#,
            r#""".encode("EUC-JP").length"#,
        ]);
    }

    #[test]
    fn eucjp_sjis_broken_input_walks() {
        // The lead byte alone does not settle the width: a lead whose
        // continuation is not a continuation leads nothing and stands
        // on its own, so `#length` / `#chars` / `#reverse` must stop
        // there instead of swallowing the next byte. And `#scrub`
        // replaces an ill-formed *run*, not one subpart per byte, so a
        // truncated EUC-JP tail is one replacement (`8F A1` -> "?").
        // Emacs-Mule rides along: it is a `NamedByte` encoding, but not
        // a byte-wide one, so `String#[]` has to walk it too.
        run_test_once(
            r#"
            res = []
            res << [0x8E, 0x20].pack("C*").force_encoding("EUC-JP").length
            res << [0x8E, 0x20].pack("C*").force_encoding("EUC-JP").chars.map(&:bytes)
            # 0x8E takes the whole A1..FE, not just the kana block.
            res << [0x8E, 0xFC].pack("C*").force_encoding("EUC-JP").valid_encoding?
            res << [0x8E, 0xFC].pack("C*").force_encoding("EUC-JP").length
            res << [0x8F, 0xA1].pack("C*").force_encoding("EUC-JP").scrub("?").bytes
            res << [0x8F, 0xA1, 0x41].pack("C*").force_encoding("EUC-JP").scrub("?").bytes
            res << [0xA1, 0x20, 0xA1, 0xA1].pack("C*").force_encoding("EUC-JP").scrub("?").bytes
            # the block form sees the same subparts the argument form replaces
            res << [].tap { |a|
              [0x8F, 0xA1, 0x41].pack("C*").force_encoding("EUC-JP").scrub { |b| a << b.bytes; "?" }
            }
            # a same-encoding `invalid: :replace` is #scrub, not a round trip
            res << [0xFC, 0xA1, 0xA1].pack("C*").force_encoding("EUC-JP")
                     .encode("EUC-JP", invalid: :replace, replace: "?").bytes
            res << [0x81, 0x00].pack("C*").force_encoding("Shift_JIS").length
            res << [0x81, 0x00].pack("C*").force_encoding("Shift_JIS").chars.map(&:bytes)
            res << [0x00, 0x80].pack("C*").force_encoding("Shift_JIS")
                     .encode("Shift_JIS", invalid: :replace, replace: "?").bytes
            res << [0x81, 0x00, 0x41].pack("C*").force_encoding("Shift_JIS").reverse.bytes
            res << [0x00, 0x8E, 0xA1, 0xA1].pack("C*").force_encoding("Emacs-Mule")[1].bytes
            res << [0x00, 0x8E, 0xA1, 0xA1].pack("C*").force_encoding("Emacs-Mule")[1, 2].bytes
            res
            "#,
        );
    }

    #[test]
    fn eucjp_sjis_char_indexing() {
        // `String#[]` / `#slice` must index EUC-JP / Shift_JIS by
        // *character*, not byte (P1: get_range walks the encoding
        // iterator for variable-width encodings).
        run_tests(&[
            r#""あいうえお".encode("EUC-JP")[1].encode("UTF-8")"#,
            r#""あいうえお".encode("EUC-JP")[1, 2].encode("UTF-8")"#,
            r#""あいうえお".encode("EUC-JP")[1..3].encode("UTF-8")"#,
            r#""あいうえお".encode("EUC-JP")[-2].encode("UTF-8")"#,
            r#""あいうえお".encode("EUC-JP").slice(2, 2).encode("UTF-8")"#,
            r#""漢A字".encode("Shift_JIS")[0].encode("UTF-8")"#,
            r#""漢A字".encode("Shift_JIS")[1].encode("UTF-8")"#,
            r#""漢A字".encode("Shift_JIS")[2].encode("UTF-8")"#,
            r#""漢A字".encode("Shift_JIS")[1..].encode("UTF-8")"#,
            r#""漢A字".encode("Shift_JIS")[5]"#,
            r#""日本語".encode("EUC-JP")[0, 2].encode("UTF-8")"#,
            r#""日本語".encode("Shift_JIS")[1, 2].encode("UTF-8")"#,
        ]);
    }

    #[test]
    fn eucjp_sjis_validity_and_scrub() {
        // P2: per-encoding validity + scrub for EUC-JP / Shift_JIS.
        run_tests(&[
            r#""あい".encode("EUC-JP").valid_encoding?"#,
            r#""漢字".encode("Shift_JIS").valid_encoding?"#,
            r#""abc".force_encoding("EUC-JP").valid_encoding?"#,
            r#""\xFF\xFEok".dup.force_encoding("EUC-JP").valid_encoding?"#,
            r#""a\x80b".dup.force_encoding("Shift_JIS").valid_encoding?"#,
            r#""\x8F\xA2\xAF".dup.force_encoding("EUC-JP").valid_encoding?"#, // JIS X 0212
            r#""a\x80b".dup.force_encoding("Shift_JIS").scrub("?")"#,
            // valid JIS X 0208 left unchanged (compare by bytes to
            // avoid String#inspect's non-UTF-8 rendering).
            r#""a\xA1\xA1b".dup.force_encoding("EUC-JP").scrub("?").bytes"#,
            // each lone invalid byte is its own replacement.
            r#"("\x82\xA0\xFF\xFE".dup.force_encoding("Shift_JIS")).scrub("?").encode("UTF-8")"#,
            // valid content is returned unchanged (scrub is a no-op).
            r#""漢字".encode("EUC-JP").scrub.encode("UTF-8")"#,
        ]);
    }

    #[test]
    fn eucjp_sjis_case_mapping() {
        // P3: ASCII-only case mapping for EUC-JP / Shift_JIS;
        // multibyte characters (incl. Shift_JIS trail bytes that
        // fall in the ASCII range) are copied verbatim.
        run_tests(&[
            r#""AaＡあBc".encode("EUC-JP").upcase.encode("UTF-8")"#,
            r#""AaＡあBc".encode("EUC-JP").downcase.encode("UTF-8")"#,
            r#""AaＡあBc".encode("EUC-JP").swapcase.encode("UTF-8")"#,
            r#""aAＡあBc".encode("EUC-JP").capitalize.encode("UTF-8")"#,
            r#""ＸyＺz漢K".encode("Shift_JIS").upcase.encode("UTF-8")"#,
            r#""ＸyＺz漢K".encode("Shift_JIS").downcase.encode("UTF-8")"#,
            r#""ＸyＺz漢K".encode("Shift_JIS").swapcase.encode("UTF-8")"#,
            r#""ＸyＺz漢K".encode("Shift_JIS").capitalize.encode("UTF-8")"#,
            r#"(x = "ABc".encode("EUC-JP"); x.upcase!; x.encode("UTF-8"))"#,
            r#""ABC".encode("EUC-JP").upcase!"#, // no change -> nil
            r#""漢字abc".encode("Shift_JIS").upcase.encode("UTF-8")"#,
        ]);
    }

    #[test]
    fn eucjp_sjis_split_empty_sep() {
        // P3 (step 2): `split("")` splits an EUC-JP / Shift_JIS
        // receiver into characters (was ArgumentError).
        run_tests(&[
            r#""aあbいc".encode("EUC-JP").split("").map { |x| x.encode("UTF-8") }"#,
            r#""aあbいc".encode("EUC-JP").split("", 3).map { |x| x.encode("UTF-8") }"#,
            r#""aあbいc".encode("EUC-JP").split("", -1).map { |x| x.encode("UTF-8") }"#,
            r#""".encode("EUC-JP").split("")"#,
            r#""漢A字".encode("Shift_JIS").split("").map { |x| x.encode("UTF-8") }"#,
            r#"(r = []; "aあb".encode("EUC-JP").split("") { |c| r << c.encode("UTF-8") }; r)"#,
            r#""aあbいc".encode("EUC-JP").split("", 1).map { |x| x.encode("UTF-8") }"#,
        ]);
    }

    #[test]
    fn eucjp_sjis_count_delete() {
        // P3 (step 3): `count` / `delete` over a non-UTF-8 receiver
        // with ASCII-only sets (multibyte chars participate only via
        // a negated set); a non-ASCII set in a different encoding is
        // an Encoding::CompatibilityError.
        run_tests(&[
            r#""aあbいcaa".encode("EUC-JP").count("a")"#,
            r#""aあbいcaa".encode("EUC-JP").count("^a")"#,
            r#""aあbいcaa".encode("EUC-JP").delete("a").encode("UTF-8")"#,
            r#""aあbいcaa".encode("EUC-JP").delete("^a").encode("UTF-8")"#,
            r#"begin; "aあ".encode("EUC-JP").count("あ"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            r#"begin; "aあ".encode("EUC-JP").delete("あ"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            r#""AxＡあ".encode("Shift_JIS").count("A-Z")"#,
            r#""AxＡあ".encode("Shift_JIS").delete("a-z").encode("UTF-8")"#,
            r#""漢字".encode("EUC-JP").count("a")"#,
            r#""abcabc".encode("EUC-JP").delete("b").encode("UTF-8")"#,
            r#"(s = "abcあ".encode("EUC-JP"); s.delete!("b"); s.encode("UTF-8"))"#,
            r#""ac".encode("EUC-JP").delete!("z")"#, // no change -> nil
        ]);
    }

    #[test]
    fn eucjp_sjis_tr_squeeze() {
        // P3 (step 4): `tr`/`tr_s`/`squeeze` over a non-UTF-8 receiver
        // with ASCII-only specs (multibyte kept verbatim unless a
        // negated `from` replaces/deletes it).
        run_tests(&[
            r#""aあbいcaabあ".encode("EUC-JP").squeeze.encode("UTF-8")"#,
            r#""aあbいcaabあ".encode("EUC-JP").squeeze("a").encode("UTF-8")"#,
            r#""aあbいcaabあ".encode("EUC-JP").tr("abc", "xyz").encode("UTF-8")"#,
            r#""aあbいcaabあ".encode("EUC-JP").tr("a-c", "A-C").encode("UTF-8")"#,
            r#""aあbいcaabあ".encode("EUC-JP").tr("^a", "_").encode("UTF-8")"#,
            r#""aあbいcaabあ".encode("EUC-JP").tr("a", "").encode("UTF-8")"#,
            r#""aあbいcaabあ".encode("EUC-JP").tr_s("a", "X").encode("UTF-8")"#,
            r#"begin; "aあ".encode("EUC-JP").tr("あ", "x"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            r#""AABBＸＸ".encode("Shift_JIS").squeeze.encode("UTF-8")"#,
            r#""abcabc".encode("Shift_JIS").tr("ac", "AC").encode("UTF-8")"#,
            r#"(x = "aabc".encode("EUC-JP"); x.squeeze!; x.encode("UTF-8"))"#,
            r#""abc".encode("EUC-JP").squeeze!"#, // no change -> nil
            r#"(y = "abcabc".encode("EUC-JP"); y.tr!("b", "B"); y.encode("UTF-8"))"#,
            r#""abc".encode("EUC-JP").tr!("z", "Z")"#, // no change -> nil
            // negated `from` with empty `to` deletes (incl. multibyte).
            r#""aあbいcaab".encode("EUC-JP").tr("^a", "").encode("UTF-8")"#,
            // tr_s! non-UTF-8: changed, then no-change -> nil.
            r#"(z = "aabいc".encode("EUC-JP"); z.tr_s!("a", "X"); z.encode("UTF-8"))"#,
            r#""abc".encode("EUC-JP").tr_s!("z", "Z")"#,
            // squeeze with a non-ASCII set in a different encoding.
            r#"begin; "aあ".encode("EUC-JP").squeeze("あ"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            // Map replacement that is a no-op but still "matched".
            r#""aaあ".encode("EUC-JP").tr("a", "a").encode("UTF-8")"#,
            // tr! non-UTF-8 on Shift_JIS (changed).
            r#"(q = "aabc".encode("Shift_JIS"); q.tr!("a", "A"); q.encode("UTF-8"))"#,
        ]);
    }

    #[test]
    fn eucjp_sjis_index_rindex() {
        // P3 (step 5): `index`/`rindex` with a String needle over a
        // non-UTF-8 receiver — character index, matches constrained to
        // character boundaries; incompatible needle encoding raises.
        run_tests(&[
            r#""aあbいcあb".encode("EUC-JP").index("b")"#,
            r#""aあbいcあb".encode("EUC-JP").index("b", 4)"#,
            r#""aあbいcあb".encode("EUC-JP").index("z")"#,
            r#""aあbいcあb".encode("EUC-JP").rindex("b")"#,
            r#""aあbいcあb".encode("EUC-JP").rindex("b", 3)"#,
            r#""aあbいcあb".encode("EUC-JP").index("")"#,
            r#""aあbいcあb".encode("EUC-JP").index("", 99)"#,
            r#""aあbいcあb".encode("EUC-JP").rindex("")"#,
            r#"begin; "aあ".encode("EUC-JP").index("い"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            r#"begin; "aあ".encode("EUC-JP").rindex("い"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            // Shift_JIS: 'z' (0x7A) must not match a trail byte.
            r#""X漢Yz漢Y".encode("Shift_JIS").index("Y")"#,
            r#""X漢Yz漢Y".encode("Shift_JIS").rindex("Y")"#,
            r#""X漢Yz漢Y".encode("Shift_JIS").index("z")"#,
            r#""abcabc".encode("EUC-JP").index("bc", 2)"#,
        ]);
    }

    #[test]
    fn eucjp_sjis_insert_aset_slice_bang() {
        // P3 (step 6): `insert` / `[]=` / `slice!` over a non-UTF-8
        // receiver (Integer / Integer+len / Range forms), character
        // indexed; `partition`/`rpartition` now work transitively.
        run_tests(&[
            r#""aあbいc".encode("EUC-JP").insert(2, "X").encode("UTF-8")"#,
            r#""aあbいc".encode("EUC-JP").insert(-1, "Z").encode("UTF-8")"#,
            r#"(t = "aあbいc".encode("EUC-JP"); t[1] = "Z"; t.encode("UTF-8"))"#,
            r#"(u = "aあbいc".encode("EUC-JP"); u[1, 2] = "QQ"; u.encode("UTF-8"))"#,
            r#"(v = "aあbいc".encode("EUC-JP"); v[1..3] = "-"; v.encode("UTF-8"))"#,
            r#"(z = "漢A字".encode("Shift_JIS"); z[1] = "b"; z.encode("UTF-8"))"#,
            r#"(w = "aあbいc".encode("EUC-JP"); r = w.slice!(1); [r.encode("UTF-8"), w.encode("UTF-8")])"#,
            r#"(x = "aあbいc".encode("EUC-JP"); r = x.slice!(1, 2); [r.encode("UTF-8"), x.encode("UTF-8")])"#,
            r#"(y = "aあbいc".encode("EUC-JP"); r = y.slice!(1..2); [r.encode("UTF-8"), y.encode("UTF-8")])"#,
            r#""aあbいc".encode("EUC-JP").partition("b").map { |x| x.encode("UTF-8") }"#,
            r#""aあbいcb".encode("EUC-JP").rpartition("b").map { |x| x.encode("UTF-8") }"#,
            r#"begin; "aあbいc".encode("EUC-JP").rpartition("い"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            r#"begin; ("ab".encode("EUC-JP"))[5] = "x"; :no; rescue IndexError; :ie; end"#,
        ]);
    }

    #[test]
    fn start_end_with_char_boundary_by_encoding() {
        run_tests(&[
            // UTF-8: a suffix/prefix that splits a multibyte char does
            // not match (must align to a character head).
            r#""\xC3\xA9".end_with?("\xA9")"#,
            r#""\xe3\x81\x82".end_with?("\x82")"#,
            r#""café".end_with?("é")"#,
            r#""café".start_with?("c")"#,
            // UTF-16BE: a surrogate pair is ONE 4-byte character, so a
            // 2-byte suffix landing inside it must not match; an
            // aligned suffix does.
            r#"s = "\xd8\x00\xdc\x00".dup.force_encoding("UTF-16BE")
               s.end_with?("\xdc\x00".dup.force_encoding("UTF-16BE"))"#,
            r#"s = "\xd8\x00\xdc\x00".dup.force_encoding("UTF-16BE")
               s.end_with?("\x00\xdc\x00".dup.force_encoding("UTF-16BE"))"#,
            r#""abcd".encode("UTF-16BE").end_with?("cd".encode("UTF-16BE"))"#,
            r#""abcd".encode("UTF-16LE").start_with?("ab".encode("UTF-16LE"))"#,
            r#""abcd".encode("UTF-32BE").end_with?("d".encode("UTF-32BE"))"#,
        ]);
    }

    #[test]
    fn byte_encoding_sub_gsub() {
        run_tests(&[
            // sub/gsub on 8-bit byte-oriented receivers: results keep
            // the receiver's bytes (surrogate-space round-trip) and
            // encoding.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.gsub("h", "H"); [r.bytes, r.encoding.to_s]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.sub(/l+/, "L"); [r.bytes, r.encoding.to_s]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.gsub(/h/) { |m| m.upcase }; [r.bytes, r.encoding.to_s]"#,
            // Block sees the matched chunk in the receiver's encoding.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); encs = []; l.gsub(/h/) { |m| encs << [m.bytes, m.encoding.to_s]; m }; l.gsub(/l+/) { |m| encs << [m.bytes, m.encoding.to_s]; m }; s = "h\xE9".dup.force_encoding("ISO-8859-1"); l.gsub(s) { |m| encs << [m.bytes, m.encoding.to_s]; m }; encs"#,
            // Hash replacement form.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.gsub("l", "l" => "L"); [r.bytes, r.encoding.to_s]"#,
            // 8-bit pattern and replacement in the receiver's own
            // encoding splice byte-faithfully.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); c = "\xC9".dup.force_encoding("ISO-8859-1"); r = l.gsub(e, c); [r.bytes, r.encoding.to_s]"#,
            // Incompatible String pattern → CompatibilityError.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); begin; "héllo".gsub(l, "x"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
            // BINARY receivers.
            r#"b = "\xff\xfeAB".b; r = b.gsub("A", "a"); [r.bytes, r.encoding.to_s]"#,
            r#"b = "\xff\xfeAB".b; r = b.sub(/A/, "a"); [r.bytes, r.encoding.to_s]"#,
            // In-place variants.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.gsub!("l", "L"); [l.bytes, l.encoding.to_s]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.sub!("z", "Z"), l.bytes]"#,
        ]);
    }

    #[test]
    fn byte_encoding_match_ops() {
        run_tests(&[
            // Matching/searching on 8-bit receivers: char offsets are
            // byte offsets for single-byte encodings.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.index("l"), l.index(/l/), l =~ /l/, l.match?(/l/), l.include?("l")]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.match(/l+/)[0]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.scan(/l/).map { |x| [x.bytes, x.encoding.to_s] }"#,
            // Scan whose match includes the 8-bit byte decodes back.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.scan(/h./).map { |x| [x.bytes, x.encoding.to_s] }"#,
            // String#[] with an 8-bit needle in the same encoding.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); n = "\xE9l".dup.force_encoding("ISO-8859-1"); r = l[n]; [r.bytes, r.encoding.to_s]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l[/[el]+o/]; [r.bytes, r.encoding.to_s]"#,
            // split: string separator, regex separator, and limit.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.split("l").map { |x| [x.bytes, x.encoding.to_s] }"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.split(/l/).map { |x| [x.bytes, x.encoding.to_s] }"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.split("l", 2).map { |x| x.bytes }"#,
            // lines on an 8-bit receiver.
            r#"l = "a\xE9\nb\xC9\n".dup.force_encoding("ISO-8859-1"); l.lines.map { |x| [x.bytes, x.encoding.to_s] }"#,
            r#"l = "a\xE9\nb\xC9\n".dup.force_encoding("ISO-8859-1"); l.lines(chomp: true).map { |x| x.bytes }"#,
        ]);
    }

    #[test]
    fn byte_encoding_case_and_sets() {
        run_tests(&[
            // ISO-8859-1 case mapping covers the Latin-1 letter range.
            r#"l = "h\xE9llo \xC9\xF7\xFF".dup.force_encoding("ISO-8859-1"); [l.upcase.bytes, l.downcase.bytes, l.capitalize.bytes, l.swapcase.bytes]"#,
            // BINARY maps ASCII letters only.
            r#"b = "a\xE9Z".b; [b.upcase.bytes, b.downcase.bytes, b.swapcase.bytes]"#,
            // In-place variant returns nil when unchanged.
            r#"l = "\xE9".dup.force_encoding("ISO-8859-1"); [l.downcase!, l.upcase!, l.bytes]"#,
            // tr / tr_s / delete / squeeze / count with 8-bit sets.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); r = l.tr(e, "e"); [r.bytes, r.encoding.to_s]"#,
            r#"l = "h\xE9\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); r = l.tr_s(e, "e"); [r.bytes, r.encoding.to_s]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); [l.delete(e).bytes, l.count(e), l.squeeze.bytes]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l2 = l.dup; l2.tr!("\xE9".dup.force_encoding("ISO-8859-1"), "e"); l2.bytes"#,
            // strip family on an 8-bit receiver keeps bytes/encoding.
            r#"l = "  h\xE9llo \t".dup.force_encoding("ISO-8859-1"); [l.strip.bytes, l.lstrip.bytes, l.rstrip.bytes, l.strip.encoding.to_s]"#,
            r#"l = "  h\xE9llo ".dup.force_encoding("ISO-8859-1"); l.strip!; l.bytes"#,
        ]);
    }

    #[test]
    fn broken_utf8_strip_errors() {
        run_tests(&[
            // CRuby: lstrip decodes the first non-space codepoint →
            // ArgumentError when it is invalid; rstrip refuses any
            // broken receiver with Encoding::CompatibilityError.
            r#"s = "\xDFabc".dup.force_encoding("UTF-8"); begin; s.lstrip!; :no; rescue ArgumentError => e; e.message; end"#,
            r#"s = "   \xDFabc".dup.force_encoding("UTF-8"); begin; s.lstrip; :no; rescue ArgumentError => e; e.message; end"#,
            r#"s = "abc\xDF".dup.force_encoding("UTF-8"); begin; s.rstrip!; :no; rescue Encoding::CompatibilityError => e; e.message; end"#,
            r#"s = "abc\xDF   ".dup.force_encoding("UTF-8"); begin; s.rstrip; :no; rescue Encoding::CompatibilityError => e; e.message; end"#,
            r#"s = "abc\xDF".dup.force_encoding("UTF-8"); begin; s.strip; :no; rescue Encoding::CompatibilityError => e; e.message; end"#,
            // A valid-first-char broken string lstrips fine.
            r#"s = " abc\xDF".dup.force_encoding("UTF-8"); s.lstrip.bytes"#,
        ]);
    }

    #[test]
    fn byte_encoding_succ_format_misc() {
        run_tests(&[
            // Byte-carry succ for non-alphanumeric byte strings.
            r#"["\xFF".b.succ.bytes, "\xFF\xFF".b.succ.bytes, "\xFE".b.succ.bytes]"#,
            r#"s = "\xFF".b; s.succ!; s.bytes"#,
            // Alnum ripple still wins when present.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.succ.bytes, l.succ.encoding.to_s]"#,
            // %s formatting keeps 8-bit argument bytes and negotiates
            // the result encoding.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = "%s" % l; [r.bytes, r.encoding.to_s]"#,
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = "x %s y" % [l]; [r.bytes, r.encoding.to_s]"#,
            r#"b = "\xff".b; r = "%s" % b; [r.bytes, r.encoding.to_s]"#,
            // 8-bit format string.
            r#"f = "\xE9=%d".dup.force_encoding("ISO-8859-1"); r = f % 3; [r.bytes, r.encoding.to_s]"#,
            // hex / oct parse the ASCII prefix of non-UTF-8 receivers.
            r#"["ff\xE9".b.hex, "17\xE9".b.oct, "0x2a".b.hex]"#,
            // dump keeps the receiver's encoding on ASCII-compatible
            // receivers.
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.dump, l.dump.encoding.to_s]"#,
            r#"b = "\xff".b; [b.dump, b.dump.encoding.to_s]"#,
        ]);
    }

    #[test]
    fn cgi_escape_html_byte_scan() {
        // `CGI.escapeHTML` is `String#__escape_html` for ASCII-compatible
        // encodings; every case is checked against CRuby's C extension.
        run_tests(&[
            r#"require "cgi"; CGI.escapeHTML(%q{<a href="x">Tom & Jerry's</a>})"#,
            // A copy even when nothing needs escaping: new object, unfrozen,
            // same encoding; a frozen input gives an unfrozen result.
            r#"require "cgi"; s = "abc"; e = CGI.escapeHTML(s); [e, e.equal?(s), e.frozen?, e.encoding.to_s]"#,
            r#"require "cgi"; f = "a<b".freeze; e = CGI.escapeHTML(f); [e, e.frozen?, f]"#,
            r#"require "cgi"; e = CGI.escapeHTML(""); [e, e.frozen?, e.encoding.to_s]"#,
            // Bytes outside the five pass through in every ASCII-compatible
            // encoding: binary, UTF-8 multibyte, invalid UTF-8, Shift_JIS.
            r#"require "cgi"; e = CGI.escapeHTML("<a>\xFF".b); [e.bytes, e.encoding.to_s]"#,
            r#"require "cgi"; e = CGI.escapeHTML("<\u00e9>"); [e, e.encoding.to_s, e.valid_encoding?]"#,
            r#"require "cgi"; e = CGI.escapeHTML("<\xff>".dup.force_encoding("UTF-8")); [e.bytes, e.valid_encoding?]"#,
            r#"require "cgi"; e = CGI.escapeHTML("<\x82\xa0>".dup.force_encoding("Shift_JIS")); [e.bytes, e.encoding.to_s]"#,
            r#"require "cgi"; CGI.escapeHTML("<a>".encode("US-ASCII")).encoding.to_s"#,
            // The aliases and the type check.
            r#"require "cgi"; [CGI.escape_html("<"), CGI.h("&")]"#,
            r#"require "cgi"; [(CGI.escapeHTML(:sym) rescue $!.class), (CGI.escapeHTML(nil) rescue $!.class)]"#,
        ]);
    }

    #[test]
    fn conversions_check_the_receivers_encoding() {
        // `to_c` and `to_f`/`to_i` share CRuby's ASCII-incompatible guard;
        // `to_sym` refuses bytes that are broken in their own encoding.
        run_tests(&[
            r#"("abc".encode("UTF-16LE").to_c rescue [$!.class, $!.message])"#,
            r#"("\xE3\x81".dup.force_encoding("UTF-8").to_sym rescue [$!.class, $!.message])"#,
            r#"("\xE3\x81".b.to_sym.encoding.to_s rescue [$!.class, $!.message])"#,
            r#"["a".to_c.to_s, "1+2i".to_c.to_s, "abc".to_sym]"#,
        ]);
    }

    #[test]
    fn unicode_normalize_rejects_other_encodings() {
        // Only the Unicode encodings (plus US-ASCII) normalize; the result
        // keeps the receiver's encoding.
        run_tests(&[
            r#"("abc".encode("ISO-8859-1").unicode_normalize rescue [$!.class, $!.message])"#,
            r#"("abc".encode("ISO-8859-1").unicode_normalized? rescue [$!.class, $!.message])"#,
            r#"("abc".b.dup.unicode_normalize! rescue [$!.class, $!.message])"#,
            r#"s = "h\u00e9llo"; [s.unicode_normalize(:nfd).bytes, s.unicode_normalize(:nfd).encoding.to_s]"#,
            r#"["abc".encode("US-ASCII").unicode_normalize.encoding.to_s, "abc".unicode_normalized?]"#,
        ]);
    }

    #[test]
    fn undump_keeps_the_receivers_encoding() {
        // Without a `.force_encoding(...)` suffix the dumped text carries no
        // encoding of its own, so `undump` keeps the receiver's.
        run_tests(&[
            r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); u = l.dump.undump; [u.bytes, u.encoding.to_s, u == l]"#,
            r#"b = "\xff".b; u = b.dump.undump; [u.bytes, u.encoding.to_s]"#,
            r#"u = "\u00e9".dump.undump; [u, u.encoding.to_s]"#,
        ]);
    }

    #[test]
    fn slice_bang_walks_bytes_when_the_receiver_is_broken() {
        // A receiver that is invalid for its own encoding has no characters
        // to count, so CRuby falls back to single bytes instead of raising.
        run_tests(&[
            r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(1).bytes, s.bytes]"#,
            r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(1..2).bytes, s.bytes]"#,
            r#"s = "a\xffb".b; [s.slice!(1).bytes, s.bytes]"#,
        ]);
    }

    #[test]
    fn uminus_deduplicates_through_the_frozen_pool() {
        // `-str` interns a plain String; a subclass, or one carrying
        // instance variables, gets a fresh frozen copy instead (and the
        // copy leaves the ivars behind, as `str_new_frozen` does).
        run_tests(&[
            r#"x = -"hello".dup; y = -"hello".dup; [x.frozen?, x.equal?(y), x]"#,
            r#"f = "w".freeze; (-f).equal?(f)"#,
            r#"["hi".dedup.frozen?, "hi".dedup == "hi"]"#,
            r#"iv = "z".dup; iv.instance_variable_set(:@a, 1); c = -iv; [c.frozen?, c.instance_variables, c.equal?(iv), c]"#,
            r#"class MyStrU < String; end; m = MyStrU.new("q"); n = -m; [n.class.to_s, n.frozen?, n.equal?(m), n]"#,
            r#"class MyStrV < String; end; m = MyStrV.new("q").freeze; (-m).equal?(m)"#,
            r#"e = -"".dup; [e.frozen?, e.encoding.to_s]"#,
            r#"b = -"\xff".b; [b.frozen?, b.encoding.to_s, b.bytes]"#,
            // A frozen, bare receiver not pooled yet is pooled itself, not
            // copied (`rb_fstring` registers it), and equal strings then
            // resolve to it. Each run needs a name never pooled before; an
            // `object_id` is not one, since a dead object's id is reused
            // (at once, under gc-stress).
            r#"k = "pool-self-#{$uminus_seq = ($uminus_seq || 0) + 1}"; a = k.dup.freeze; [(-a).equal?(a), (-a.dup).equal?(a), (-k.dup).equal?(a)]"#,
            r#"k = "mut-#{$uminus_seq = ($uminus_seq || 0) + 1}"; f = k.dup; g = -f; f << "!"; [g == k, f == k + "!", g.frozen?, f.frozen?, (-k.dup).equal?(g)]"#,
            r#"k = "enc-#{$uminus_seq = ($uminus_seq || 0) + 1}"; x = k.dup.force_encoding("ASCII-8BIT").freeze; y = k.dup.freeze; [(-x).equal?(x), (-y).equal?(y), (-x).equal?(-y)]"#,
        ]);
    }

    #[test]
    fn slice_bang_range_folds_negative_bounds_first() {
        // `rb_range_beg_len` order: a negative bound folds against the
        // length before `exclude_end` trims one off. Doing it the other
        // way made `s.slice!(0...0)` wrap its end to the last character.
        run_tests(&[
            r#"a = "hello".dup; r = []; r << a.slice!(1..3) << a << a.slice!(0..0) << a << a.slice!(0...0) << a"#,
            r#"["hello".dup.slice!(-3..-9), "hello".dup.slice!(2...0), "hello".dup.slice!(5..5)]"#,
            r#"["hello".dup.slice!(6..6), "hello".dup.slice!(-9..-8)]"#,
            r#"[("hello".dup.slice!(1..)), ("hello".dup.slice!(..2)), ("hello".dup.slice!(..-2))]"#,
            r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(0...0).bytes, s.bytes]"#,
            r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(-3..-9).bytes, s.bytes]"#,
        ]);
    }

    #[test]
    fn ord_validates_only_the_first_character() {
        // `rb_enc_codepoint_len` decodes the first character alone: a
        // later broken byte is somebody else's problem, and bytes that
        // are fine as UTF-8 are still broken when tagged US-ASCII.
        run_tests(&[
            r#"("\u00a9".dup.force_encoding("US-ASCII").ord rescue [$!.class, $!.message])"#,
            r#""a\xff".dup.force_encoding("UTF-8").ord"#,
            r#"("\xff a".dup.force_encoding("UTF-8").ord rescue [$!.class, $!.message])"#,
            r#"("\xE3\x81".dup.force_encoding("UTF-8").ord rescue [$!.class, $!.message])"#,
            r#"["\u3042".ord, "a".ord, "\xff".b.ord, "A".encode("US-ASCII").ord]"#,
            r#"("".ord rescue [$!.class, $!.message])"#,
            r#"["\n".encode("UTF-16LE").ord, "\n".encode("UTF-32BE").ord]"#,
        ]);
    }

    #[test]
    fn unpack_cstring_star_consumes_its_terminator() {
        // 'Z*' stops at the first NUL and eats it, so the next 'Z*'
        // resumes after the terminator instead of at the buffer end.
        run_tests(&[
            r#""a\x00\x00 b \x00c".unpack('Z*Z*Z*Z*')"#,
            r#""a\x00 \x00b c".unpack('Z*Z*')"#,
            r#"["abc".unpack('Z*'), "abc\x00".unpack('Z*Z*'), "abc".unpack('Z')]"#,
            r#"["hello\x00world".unpack('Z*a*'), "a\x00 \x00b c".unpack('Z2Z2')]"#,
        ]);
    }

    #[test]
    fn unpack_pointer_directives_resolve_associated_strings() {
        // `pack('p'/'P')` writes the address of the packed String's own
        // bytes and records the String on the result; `unpack` resolves
        // the address against that record instead of dereferencing it —
        // so a string that was never packed (or one whose pointer bytes
        // were tampered with) raises, where reading the address would
        // have handed back arbitrary memory or crashed.
        run_test(
            r##"
            s = "hello"
            packed = [s].pack("P")
            r = []
            r << packed.unpack("P5")
            r << packed.unpack("P5")[0].equal?(s)
            r << packed.dup.unpack("P5")
            r << packed.unpack("P1")
            r << packed.unpack("P1")[0].encoding.to_s
            r << packed.unpack("P10")[0].equal?(s)
            r << packed.unpack("P0")
            # The record lives in an internal slot, so it stays hidden.
            r << packed.instance_variables
            q = [s].pack("p")
            r << q.unpack("p")[0].equal?(s)
            r << [nil].pack("p").unpack("p")
            r << [nil].pack("P").unpack("P5")
            r << [s, "x"].pack("pp").unpack("p2")
            # `to_sym.to_s` drops the record; `dup` keeps it.
            r << (begin; packed.to_sym.to_s.unpack("P5"); rescue => e; [e.class, e.message]; end)
            r << (begin; "aaaaaaaa".unpack("P3"); rescue => e; [e.class, e.message]; end)
            m = packed.dup
            m.setbyte(0, m.getbyte(0) ^ 0xff)
            r << (begin; m.unpack("P5"); rescue => e; [e.class, e.message]; end)
            buf = +""
            [s].pack("P", buffer: buf)
            r << buf.unpack("P5")
            r
            "##,
        );
    }

    #[test]
    fn tr_set_rejects_a_broken_argument() {
        // CRuby's `tr_trans` walks the set with the encoding's decoder
        // and reports a broken set as an ArgumentError, where a bare
        // `to_str` would raise the generic "invalid byte sequence: ...".
        run_tests(&[
            r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".delete(r) rescue [$!.class, $!.message])"#,
            r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".tr(r, "x") rescue [$!.class, $!.message])"#,
            r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".count(r) rescue [$!.class, $!.message])"#,
            r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".squeeze(r) rescue [$!.class, $!.message])"#,
            // A BINARY set is never broken, and the ordinary sets still work.
            r#"["hello".delete("\xff".b), "hello".delete("l"), "hello".tr("el", "ip"), "hello".count("lo")]"#,
        ]);
    }

    /// `sub!` runs `str_mod_check` after the yield and raises on any
    /// change to the receiver (ruby/ruby#20626); `sub` works from a copy
    /// taken before it and never raises. Expectations from CRuby 4.0.9
    /// with that change applied.
    #[test]
    fn sub_with_a_block_that_mutates_the_receiver() {
        run_test_following_20626(
            r##"
[
(s = "hello".dup; (s.sub!(/l/) { s << "x"; "y" } rescue [$!.class, $!.message])),
(s = "hello".dup; [s.sub(/l/) { s << "x"; "y" }, s]),
(s = "hello".dup; [s.sub(//) { s[0] = "x"; "" }, s]),
(s = "hello".dup; [(s.sub!(//) { s[0] = "x"; "" } rescue [$!.class, $!.message]), s]),
(s = "hello".dup; (s.gsub(/l/) { s << "x"; "y" } rescue [$!.class, $!.message])),
(["hello".sub(/l/) { |m| m.upcase }, "hello".dup.sub!(/l+/) { "_" }, "hello".sub(/z/) { "!" }])
]
            "##,
            r#"[[RuntimeError, "string modified"], ["heylo", "hellox"], ["hello", "xello"], [[RuntimeError, "string modified"], "xello"], [RuntimeError, "string modified"], ["heLlo", "he_o", "hello"]]"#,
        );
    }

    #[test]
    fn bytesplice_checks_the_sources_boundaries_even_when_empty() {
        // An empty source span still has a position, and CRuby checks
        // *that* against the source's character boundaries.
        run_tests(&[
            r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 1, 0) rescue [$!.class, $!.message])"#,
            r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 0, 1) rescue [$!.class, $!.message])"#,
            r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 0, 2) rescue [$!.class, $!.message])"#,
            r#"("\u3053\u3093\u306B".dup.bytesplice(3..5, "\u3053\u3093\u306B", 1...1) rescue [$!.class, $!.message])"#,
            r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", -16, 0) rescue [$!.class, $!.message])"#,
            // A boundary-aligned empty span, and the ASCII forms, still splice.
            r#"["\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 0, 0).bytes, "abcde".dup.bytesplice(1, 2, "xyz", 1, 0)]"#,
            r#"["abcde".dup.bytesplice(1, 2, "xyz", 1, 2), "abcde".dup.bytesplice(1..2, "xyz", 1..1)]"#,
        ]);
    }

    #[test]
    fn gsub_restores_its_own_backref_after_the_block() {
        // `str_gsub` sets `$~` to *its* last match once the walk is
        // over, so a block that matched something of its own does not
        // leave that behind as the caller's backref. `sub` does not do
        // this — CRuby leaves the block's match in place there.
        run_tests(&[
            r#"old = nil; "hello".gsub(/l/) { old = $~; "ok".match(/./); "x" }; [$~[0], $~.string, old[0]]"#,
            r#""hello".sub(/e/) { "ok".match(/./); "x" }; [$~[0], $~.string]"#,
            r#""hello".gsub(/z/) { "x" }; $~"#,
            r#""hello".gsub(/l/) { "x" }; [$~[0], $~.begin(0)]"#,
            r#""hello".gsub(/(l)(o)/) { "x" }; [$~[0], $~[1], $~[2]]"#,
        ]);
    }

    #[test]
    fn utf16_and_utf32_validity_follows_the_surrogate_rules() {
        // A lone surrogate half is broken in UTF-16, and a UTF-32 unit
        // must be a scalar value; `scrub` replaces each ill-formed
        // coding unit.
        run_tests(&[
            r#"u = ("abc".encode("UTF-16LE").bytes + [0x00, 0xD8]).pack("c*").dup.force_encoding("UTF-16LE"); [u.valid_encoding?, u.scrub("*".encode("UTF-16LE")).bytes]"#,
            r#"l = [0x00, 0xDC].pack("c*").dup.force_encoding("UTF-16LE"); [l.valid_encoding?, l.scrub("*".encode("UTF-16LE")).bytes]"#,
            r#"["ab".encode("UTF-16LE").valid_encoding?, "\u{1F600}".encode("UTF-16LE").valid_encoding?, "\u{1F600}".encode("UTF-16BE").valid_encoding?]"#,
            r#"b = [0x00, 0x00, 0x11, 0x00].pack("c*").dup.force_encoding("UTF-32LE"); [b.valid_encoding?, b.scrub("*".encode("UTF-32LE")).bytes]"#,
            r#"["\u{1F600}".encode("UTF-32LE").valid_encoding?, "\u{1F600}".encode("UTF-32BE").valid_encoding?]"#,
            // An odd tail is still broken, and scrubbing it costs one
            // replacement.
            r#"o = [0x61, 0x00, 0x62].pack("c*").dup.force_encoding("UTF-16LE"); [o.valid_encoding?, o.scrub("*".encode("UTF-16LE")).bytes]"#,
            // The round trips still work.
            r#"["\u{1F600}".encode("UTF-16LE").encode("UTF-8"), "abc".encode("UTF-16LE").length]"#,
        ]);
    }

    #[test]
    fn partition_with_a_regexp_sets_the_callers_backref() {
        // `rb_str_partition` is C, so the `$~` its search sets lands on
        // the caller's frame; the Regexp arm is native for that reason.
        // The String arm touches no backref, in CRuby or here.
        run_tests(&[
            r#"a = "hello!".partition(/l./); [a, $~[0], $~.string]"#,
            r#"b = "hello!".rpartition(/l./); [b, $~[0], $~.begin(0)]"#,
            r#""hello".partition(/(l)(l)/); [$~[0], $~[1], $~[2]]"#,
            r#"["hello".partition(/z/), "hello".rpartition(/z/), ("hello".partition(/z/); $~)]"#,
            r#"["hello!".partition("l"), "hello!".rpartition("l"), "hello".partition(//), "hello".rpartition(//)]"#,
            r#"["aaa".rpartition(/a*/), "".partition(/x/), "hello".rpartition(/l/)]"#,
            // `to_str` is honoured; anything else is CRuby's
            // `get_pat_quoted` TypeError, naming the Regexp it wanted.
            r#"class SepP; def to_str; "l"; end; end; ["hello".partition(SepP.new), "hello".rpartition(SepP.new)]"#,
            r#"[("hello".partition(1) rescue [$!.class, $!.message]), ("hello".rpartition(:s) rescue [$!.class, $!.message]), ("hello".partition(nil) rescue [$!.class, $!.message])]"#,
            // Encodings survive both arms.
            r#""abc".partition(/b/).map { |s| s.encoding.to_s }"#,
            r#""a\u3042b\u3044cb".encode("EUC-JP").rpartition("b").map { |x| x.encode("UTF-8") }"#,
            r#""\u3042\u3044\u3046".partition(/\u3044/)"#,
            r#""hello".partition(/l/).map { |s| s.class.to_s }"#,
        ]);
    }

    #[test]
    fn a_shift_jis_trail_byte_is_not_the_letter_it_looks_like() {
        // `"\x81A"` is one valid Shift_JIS character whose second byte
        // *is* the ASCII `A`, and `"\x82`"` one whose second byte is a
        // backquote. Every literal search has to step past them (#1458).
        run_test_once(
            r##"
            s = [0x81, 0x41, 0x82, 0x60].pack("C*").force_encoding("Shift_JIS")
            n = "A".dup.force_encoding("Shift_JIS")
            [s.valid_encoding?, s.length,
             s.include?(n), s.index(n), s.rindex(n),
             s.byteindex(n), s.byterindex(n),
             s.start_with?(n), s.end_with?("`".dup.force_encoding("Shift_JIS")),
             s.sub(n, "z").bytes, s.gsub(n, "z").bytes,
             s.scan(n), s.split(n).map(&:bytes),
             s.partition(n).map(&:bytes), s.rpartition(n).map(&:bytes),
             s[n], s.count(n), s.delete(n).bytes, s.tr(n, "z").bytes,
             s.chomp(n).bytes, s.delete_prefix(n).bytes, s.delete_suffix(n).bytes]
            "##,
        );
    }

    #[test]
    fn a_literal_search_resumes_at_the_next_shift_jis_character() {
        // A trail byte that looks like the needle must not stop the
        // walk: the same needle a character later is still found.
        run_test_once(
            r##"
            s = [0x81, 0x41, 0x41, 0x81, 0x41].pack("C*").force_encoding("Shift_JIS")
            n = "A".dup.force_encoding("Shift_JIS")
            [s.index(n), s.rindex(n), s.byteindex(n), s.byterindex(n),
             s.include?(n), s.gsub(n, "z").bytes, s.sub(n, "z").bytes,
             s.scan(n).size, s.split(n).map(&:bytes),
             s.partition(n).map(&:bytes), s.rpartition(n).map(&:bytes)]
            "##,
        );
    }

    #[test]
    fn byterindex_takes_its_clamped_start_unaligned() {
        // `rb_str_byterindex` clamps the start to `bytesize - needle
        // .bytesize` after the caller's offset has been checked, so
        // that start may sit inside a character and a match there is
        // taken as it stands — while every other candidate must start
        // on a character head.
        run_test_once(
            r##"
            def b(a) = a.pack("C*").dup.force_encoding("Shift_JIS")
            n = b([0x41])
            [b([0x81, 0x41]), b([0x41, 0x81, 0x41]), b([0x81, 0x41, 0x81, 0x41]),
             b([0x81, 0x41, 0x42, 0x81, 0x41]), b([0x81, 0x41, 0x41]),
             b([0x41, 0x81, 0x41, 0x42])].map do |s|
              [s.byterindex(n), (0..s.bytesize).map { |i| (s.byterindex(n, i) rescue :err) }]
            end
            "##,
        );
    }

    #[test]
    fn a_broken_needle_never_matches() {
        // CRuby's `is_broken_string(sub)` check: the search gives up
        // before it starts, however well the bytes line up. The
        // prefix/suffix predicates deliberately do not share it.
        run_test_once(
            r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            [[[0x81, 0x41], "Shift_JIS", [0x81], "Shift_JIS"],
             [[0xA1, 0xA1, 0x41], "EUC-JP", [0xA1], "EUC-JP"],
             [[0xE3, 0x81, 0x82], "UTF-8", [0x81, 0x82], "UTF-8"],
             [[0x41, 0xA1], "US-ASCII", [0xA1], "US-ASCII"],
             [[0x80, 0x41], "UTF-8", [0x80], "UTF-8"]].map do |sb, se, nb, ne|
              s = b(sb, se); n = b(nb, ne)
              [n.valid_encoding?, s.index(n), s.rindex(n), s.byteindex(n),
               s.byterindex(n), s.include?(n), s[n],
               s.start_with?(n), s.end_with?(n),
               s.partition(n).map(&:bytes), s.rpartition(n).map(&:bytes),
               s.chomp(n).bytes, s.delete_prefix(n).bytes, s.delete_suffix(n).bytes,
               (s.delete_suffix!(n) ? :changed : nil)]
            end
            "##,
        );
    }

    #[test]
    fn a_broken_string_pattern_is_refused_as_a_regexp() {
        // `sub` / `gsub` / `scan` quote the pattern into a Regexp, so a
        // pattern broken in its own encoding raises there — and the
        // source is rendered as a Regexp source, not by `#inspect`.
        run_test_once(
            r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            [[[0xE3, 0x81, 0x8C, 0xEA], "UTF-8"],
             [[0x7F, 0xE3], "UTF-8"],
             [[0x41, 0x81], "Shift_JIS"],
             [[0x82, 0xA0, 0x81], "Shift_JIS"],
             [[0xA1, 0xA1, 0xA1], "EUC-JP"],
             [[0xF0, 0x9F, 0x98, 0x80, 0xEA], "UTF-8"],
             [[0x00, 0x01, 0x81], "Shift_JIS"],
             [[0x2F, 0x81], "Shift_JIS"],
             [[0x0E, 0x1F, 0x81], "Shift_JIS"],
             [[0xE3, 0x81, 0x9E], "US-ASCII"]].map do |a, e|
              pat = b(a, e)
              [(("x".sub(pat, "z") rescue [$!.class.to_s, $!.message])),
               (("x".scan(pat) rescue [$!.class.to_s, $!.message]))]
            end
            "##,
        );
    }

    #[test]
    fn a_broken_separator_stops_split_before_it_walks() {
        run_test_once(
            r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            [[[0x81, 0x41], "Shift_JIS", [0x81], "Shift_JIS"],
             [[0x41, 0xA1], "US-ASCII", [0xA1], "US-ASCII"],
             [[0xE3, 0x81, 0x82], "UTF-8", [0x81], "UTF-8"]].map do |sb, se, nb, ne|
              (b(sb, se).split(b(nb, ne)) rescue [$!.class.to_s, $!.message])
            end
            "##,
        );
    }

    #[test]
    fn split_drops_what_a_misaligned_separator_walked_past() {
        // CRuby's `rb_str_split_m` steps to the character head after a
        // hit that landed inside a character and carries on from there
        // without emitting a field; the trailing field starts at that
        // cursor, so the text before it survives only when a later
        // separator cuts it out. Recorded here because it is
        // surprising, not because it is nice (#1458).
        run_test_once(
            r##"
            def b(a) = a.pack("C*").dup.force_encoding("Shift_JIS")
            n = b([0x41])
            [b([0x81, 0x41]), b([0x41, 0x81, 0x41]), b([0x81, 0x41, 0x81, 0x42]),
             b([0x58, 0x81, 0x41, 0x59]), b([0x58, 0x81, 0x41, 0x59, 0x41, 0x5A]),
             b([0x41, 0x58, 0x81, 0x41]), b([0x81, 0x41, 0x42])].map do |s|
              [s.split(n).map(&:bytes), s.split(n, -1).map(&:bytes)]
            end
            "##,
        );
    }

    #[test]
    fn an_empty_pattern_steps_a_character_at_a_time() {
        // `gsub("")` / `scan("")` place a match at every character head
        // and once at the end — a walked encoding has two of them in
        // `"\x81A"`, not three.
        run_test_once(
            r##"
            s = [0x81, 0x41, 0x82, 0x60].pack("C*").force_encoding("Shift_JIS")
            e = "".dup.force_encoding("Shift_JIS")
            [s.gsub(e, "z").bytes, s.sub(e, "z").bytes, s.scan(e).size,
             s.split(e).map(&:bytes)]
            "##,
        );
    }

    #[test]
    fn chomp_and_delete_suffix_want_a_whole_character() {
        run_test_once(
            r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            s = b([0x81, 0x41], "Shift_JIS")
            n = b([0x41], "Shift_JIS")
            t = b([0x81, 0x41, 0x42], "Shift_JIS")
            [s.chomp(n).bytes, s.delete_suffix(n).bytes, s.end_with?(n),
             t.chomp(b([0x42], "Shift_JIS")).bytes,
             t.delete_suffix(b([0x42], "Shift_JIS")).bytes,
             (s.chomp("あ".encode("EUC-JP")) rescue [$!.class.to_s, $!.message]),
             (s.dup.chomp!(n) ? :changed : nil)]
            "##,
        );
    }

    #[test]
    fn a_literal_search_reads_a_broken_receiver_rather_than_refusing_it() {
        // `sub` / `gsub` with a String pattern search literally
        // (`get_pat_quoted` keeps the pattern a String), so a receiver
        // the regex engine would refuse is searched all the same.
        run_test_once(
            r##"
            s = [0x80, 0x41].pack("C*").force_encoding("UTF-8")
            n = "A".dup.force_encoding("UTF-8")
            [s.valid_encoding?, s.include?(n), s.index(n), s.byteindex(n),
             s.sub(n, "z").bytes, s.gsub(n, "z").bytes,
             s.partition(n).map(&:bytes), s.chomp(n).bytes,
             s.delete_suffix(n).bytes]
            "##,
        );
    }

    #[test]
    fn a_tr_style_set_matches_whole_characters() {
        // The selector family used to meet the receiver in the
        // surrogate view, where an EUC-JP or Shift_JIS character is as
        // many members as it has bytes: `"あいう".count("あ")` was 5,
        // one for each byte of `あいう` that also occurs in `あ` — and
        // `delete` cut the characters in half (#1475).
        run_test_once(
            r##"
            %w[EUC-JP Shift_JIS].map do |enc|
              s = "あいうabcう".encode(enc)
              a = "あ".encode(enc)
              [s.count(a), s.count("あい".encode(enc)), s.count(a, "い".encode(enc)),
               s.delete(a).bytes, s.squeeze(a).bytes,
               s.tr(a, "ん".encode(enc)).bytes, s.tr_s(a, "ん".encode(enc)).bytes,
               s.strip(a).bytes, s.lstrip(a).bytes, s.rstrip(a).bytes,
               "ああいい".encode(enc).squeeze.bytes]
            end
            "##,
        );
    }

    #[test]
    fn a_tr_range_compares_the_bytes_not_the_scalars() {
        // A character's number is its own bytes packed, which is what
        // CRuby compares a range on. In Shift_JIS that ordering is
        // nothing like Unicode's: `"\x81\x50-\x81\x60"` holds `\x81\x5C`
        // (U+2014) and not `\x81\x43` (U+FF0C), though the scalars say
        // the opposite.
        run_test_once(
            r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            sel = b([0x81, 0x50, 0x2D, 0x81, 0x60], "Shift_JIS")
            recv = b([0x81, 0x5C, 0x81, 0x43, 0x81, 0x56, 0x41], "Shift_JIS")
            e = "あいうabcう".encode("EUC-JP")
            [recv.count(sel), recv.delete(sel).bytes,
             e.count("ぁ-ん".encode("EUC-JP")), e.delete("ぁ-ん".encode("EUC-JP")).bytes,
             e.tr("ぁ-ん".encode("EUC-JP"), "ん".encode("EUC-JP")).bytes,
             "あいう".encode("Shift_JIS").count("ぁ-ん".encode("Shift_JIS"))]
            "##,
        );
    }

    #[test]
    fn a_tr_style_set_reads_its_caret_escape_and_dash_per_character() {
        run_test_once(
            r##"
            %w[EUC-JP Shift_JIS].map do |enc|
              s = "あいうabcう".encode(enc)
              n = "ん".encode(enc)
              [s.count("^あ".encode(enc)), s.delete("^あ".encode(enc)).bytes,
               s.tr("^あ".encode(enc), n).bytes, s.tr_s("^あ".encode(enc), n).bytes,
               s.count("\\あ".encode(enc)), s.count("あ-".encode(enc)),
               s.count("".dup.force_encoding(enc)), s.count("^".dup.force_encoding(enc)),
               s.tr("^abc".encode(enc), n).bytes, s.tr_s("^abc".encode(enc), n).bytes]
            end
            "##,
        );
    }

    #[test]
    fn only_a_source_set_reads_its_leading_caret_as_a_negation() {
        // `"x".tr("x", "^y")` replaces `x` with `^`: `tr_trans` tests
        // the caret of `src` alone and walks `repl` straight through.
        run_test_once(
            r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            ["EUC-JP", "Shift_JIS", "UTF-8", "ASCII-8BIT"].map do |enc|
              s = b([0x32, 0x5C, 0x2D], enc)
              [s.tr(b([0x32], enc), b([0x5E, 0x32], enc)).bytes,
               s.tr_s(b([0x32], enc), b([0x5E, 0x32], enc)).bytes,
               "abc".dup.force_encoding(enc).tr("a-c".dup.force_encoding(enc),
                                                "^z".dup.force_encoding(enc)).bytes]
            end
            "##,
        );
    }

    #[test]
    fn tr_s_leaves_a_wide_character_alone_for_an_ascii_negated_set() {
        // CRuby's squeeze path keeps a 256-entry table and consults a
        // hash of the wider characters only when the set put something
        // in it; a negated ASCII-only set leaves that hash absent, so
        // `#tr` replaces a wide character and `#tr_s` does not.
        run_test_once(
            r##"
            enc = "EUC-JP"
            [["あいうabcう", "^abc", "ん"], ["あいうabcう", "^a", "ん"],
             ["abcdef", "^ac", "z"], ["あいう", "^あ", "ん"],
             ["aあbあc", "^ab", "ん"], ["あいうabcう", "^あ", "z"],
             ["aabbcc", "^b", "z"]].map do |str, from, to|
              s = str.encode(enc); f = from.encode(enc); t = to.encode(enc)
              [s.tr(f, t).bytes, s.tr_s(f, t).bytes,
               str.tr(from, to).bytes, str.tr_s(from, to).bytes]
            end
            "##,
        );
    }

    #[test]
    fn tr_takes_its_result_encoding_from_the_replacement_set() {
        // `tr_trans` negotiates the two with `rb_enc_check` and writes
        // the replacement in *that* encoding, so an ASCII receiver
        // comes back tagged with the set's (#1477).
        run_test_once(
            r##"
            %w[EUC-JP Shift_JIS].map do |enc|
              a = "あ".encode(enc)
              [["abc".tr("a", a).bytes, "abc".tr("a", a).encoding.name],
               ["abc".tr_s("a", a).bytes, "abc".tr_s("a", a).encoding.name],
               ["abc".tr("ab", "あい".encode(enc)).bytes,
                "abc".tr("ab", "あい".encode(enc)).encoding.name],
               ["あいう".encode(enc).tr(a, "z").bytes,
                "あいう".encode(enc).tr(a, "z").encoding.name]]
            end
            "##,
        );
    }

    #[test]
    fn a_tr_style_set_is_refused_when_it_is_not_characters() {
        // A set broken in its own encoding never matches — and `"\xA4"`
        // is broken in EUC-JP but a halfwidth katakana of its own in
        // Shift_JIS, so the two answer differently. A descending range
        // quotes its endpoints only when both are ASCII.
        run_test_once(
            r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            def att = (yield rescue [$!.class.to_s, $!.message])
            %w[EUC-JP Shift_JIS].map do |enc|
              s = "あいう".encode(enc)
              [att { s.count(b([0xA4], enc)) },
               att { s.delete(b([0xA4], enc)) }.then { |x| x.is_a?(String) ? x.bytes : x },
               att { s.count("ん-ぁ".encode(enc)) },
               att { s.count("z-a".dup.force_encoding(enc)) },
               att { s.count("あ-a".encode(enc)) },
               att { s.tr("ん-ぁ".encode(enc), "z".dup.force_encoding(enc)) }]
            end + [att { "あ".count("い-あ") }, att { "abc".tr("z-a", "x") }]
            "##,
        );
    }

    #[test]
    fn escape_html_rejects_a_non_ascii_compatible_encoding() {
        // `cgi/escape.rb` keeps UTF-16/32 on the table path; the byte scan
        // itself refuses them, since its five bytes would land inside
        // code units there.
        run_test_error(r#""a<b".encode("UTF-16LE").__escape_html"#);
        run_test_error(r#""a<b".encode("UTF-16LE").__erb_escape_html"#);
    }

    #[test]
    fn sub_and_gsub_refuse_a_replacement_from_the_other_utf8_variant() {
        // The splice negotiates the result encoding piece by piece, but
        // it was handed UTF-8 as the receiver's encoding for any text
        // subject — so a `UTF8-MAC` receiver looked like a UTF-8 one
        // and a UTF-8 replacement merged into it, which CRuby refuses.
        // Every other method in the family already agreed (#1572).
        //
        // The two name the pair in opposite orders: `sub` checks the
        // receiver against the one replacement, `gsub` the encoding its
        // result has reached against the piece that would not fit.
        run_test_once(
            r##"
            u = "é"
            m = -> { "abcé".dup.force_encoding("UTF8-MAC") }
            n = -> { "abc".dup.force_encoding("UTF8-MAC") }
            t = ->(&b) { begin; s = b.call; [s.bytes, s.encoding.to_s]
                         rescue => e; [e.class.to_s, e.message]; end }
            [t.() { m.().sub("a", u) },      t.() { m.().gsub("a", u) },
             t.() { m.().sub("a") { u } },   t.() { m.().gsub("a") { u } },
             t.() { m.().sub("a", "a" => u) }, t.() { m.().gsub("a", "a" => u) },
             t.() { m.().sub(/a/, u) },      t.() { m.().gsub(/a/, u) },
             # ...while the cases that must keep working do.
             t.() { n.().sub("a", u) },      t.() { n.().gsub("a", u) },
             t.() { m.().sub("z", u) },      t.() { m.().gsub("z", u) },
             t.() { m.().sub("a", "z") },    t.() { m.().sub(u, "z") }]
            "##,
        );
    }

    #[test]
    fn a_replacement_still_decides_the_result_encoding_where_it_can() {
        // The negotiation is per piece, not a check against the
        // receiver: a replacement whose encoding the *remaining*
        // receiver text has no quarrel with settles the result, and
        // hoisting the check up front broke exactly these (#1572).
        run_test_once(
            r##"
            u = "é"; bin = "\xff".b
            t = ->(&b) { begin; s = b.call; [s.bytes, s.encoding.to_s]
                         rescue => e; [e.class.to_s, e.message]; end }
            [# the receiver's only non-ASCII run is the one replaced
             t.() { ("a" + u + "b").dup.sub(u, bin) },
             t.() { "a\xffb".b.gsub(/\xff/n, u) },
             # ...and where it is not, the pair is named receiver-first
             # for `sub` and result-first for `gsub`
             t.() { ("a" + u + "b").dup.sub("a", bin) },
             t.() { ("a" + u + "b").dup.gsub("a", bin) },
             t.() { (u + "ab").dup.sub("a", bin) },
             t.() { ("ab" + u).dup.sub("a", bin) },
             t.() { ("ab" + u).dup.gsub("a", bin) },
             # a 7-bit receiver takes the replacement's encoding
             t.() { "abc".dup.sub("a", bin) },
             t.() { "abc".dup.sub("a", "あ".encode("EUC-JP")) }]
            "##,
        );
    }

    #[test]
    fn a_strings_encoding_is_part_of_its_identity_as_a_key() {
        // `#eql?` and `#==` already told these apart; nothing keyed on
        // them did, because the container compares and hashes the
        // bytes through `RStringInner` and that read bytes alone. So
        // `h.size` came back 1 for two keys Ruby calls different, and
        // every container built on the same pair agreed with it
        // (#1569).
        run_test_once(
            r##"
            require "set"
            a = "あ"
            b = a.dup.force_encoding("ASCII-8BIT")
            c = a.encode("EUC-JP")
            d = c.dup.force_encoding("Shift_JIS")
            h = {}; h[a] = 1; h[b] = 2
            [[a.hash == b.hash, a.eql?(b), a == b],
             [h.size, h[a], h[b]],
             [a, b].uniq.size, Set[a, b].size,
             [a, b].group_by { |x| x }.size, [a, b].tally.size,
             { a => 1 }.key?(b), [a, b].to_h { |x| [x, 1] }.size,
             [c.hash == d.hash, { c => 1 }.key?(d), [c, d].uniq.size],
             # 7-bit content stays one key whatever encoding carries it,
             # and so does the empty string.
             ["abc".hash == "abc".b.hash,
              "abc".hash == "abc".dup.force_encoding("EUC-JP").hash,
              { "abc" => 1 }["abc".b],
              ["abc", "abc".b, "abc".dup.force_encoding("EUC-JP")].uniq.size,
              ["".dup, "".b, "".encode("UTF-16BE")].uniq.size],
             # ...and a `UTF8-MAC` string is its own key, as #1568 made
             # it its own encoding.
             [a.hash == a.dup.force_encoding("UTF8-MAC").hash,
              [a, a.dup.force_encoding("UTF8-MAC")].uniq.size]]
            "##,
        );
    }

    /// `String#%` keeps an operand's `to_ary` answer rooted while the
    /// formatter runs the arguments' `to_s`: its elements were held only
    /// in a Rust Vec, and a collection in an earlier `to_s` freed the
    /// later ones.
    #[test]
    fn format_operator_survives_gc_in_to_s() {
        run_test_once(
            r##"
            class T
              def to_s = (GC.start; "t" * 5)
            end
            class O
              def to_ary = ["a#{1}" * 10, T.new, "c#{3}" * 10, T.new, "e#{5}" * 10]
            end
            r = nil
            5.times { r = "%s|%s|%s|%s|%s" % O.new }
            r
            "##,
        );
    }

    /// `String#%` keeps the arguments it copied out of an Array operand
    /// (or a `to_ary` answer) on the temp stack: an argument's `to_s` that
    /// empties the Array left the later ones referenced only from a Rust
    /// Vec, and a collection there freed them. CRuby crashes on this code
    /// (`rb_str_format_m` reads the arguments from the Array's own
    /// buffer), so it checks the result itself.
    #[test]
    fn format_operator_survives_gc_when_to_s_empties_operand() {
        run_test_no_result_check(
            r##"
            class T
              def initialize(a) = @a = a
              def to_s = (@a.clear; GC.start; $junk = Array.new(200) { [_1] }; "t")
            end
            class O
              def initialize(a) = @a = a
              def to_ary = @a
            end
            want = "t #{"x" * 20} #{"y" * 20}"
            5.times do
              a = []
              a << T.new(a) << "x" * 20 << "y" * 20
              got = "%s %s %s" % a
              raise "got #{got.inspect}, want #{want.inspect}" unless got == want
              a = []
              a << T.new(a) << "x" * 20 << "y" * 20
              got = "%s %s %s" % O.new(a)
              raise "got #{got.inspect}, want #{want.inspect}" unless got == want
            end
            "##,
        );
    }

    /// `String#scan` with a String pattern over a receiver walked by
    /// character (Shift_JIS, EUC-JP) makes each match right before its
    /// yield. All of them were made up front and held in a Rust Vec, and a
    /// collection in the block freed the ones not yielded yet.
    #[test]
    fn scan_char_aligned_survives_gc_in_block() {
        run_test_once(
            r##"
            r = []
            [("ab" * 30).encode("Shift_JIS"), ("ab" * 30).encode("EUC-JP")].each do |s|
              5.times do
                m = []
                s.scan("b") { |x| GC.start; m << x.bytes }
                r << [m.size, m.uniq]
              end
              r << [s.scan("b").size, s.scan("b").map { _1.encoding.name }.uniq, $~[0]]
            end
            r.uniq
            "##,
        );
    }

    /// `String#scan` converts a pattern that answers `to_str` before it
    /// takes the receiver's snapshot. The snapshot of a short receiver is
    /// a fresh copy rooted only by the haystack slot, so a `to_str` that
    /// matched something (taking the slot over) and collected freed it,
    /// and the scan then read the freed String.
    #[test]
    fn scan_survives_gc_in_pattern_to_str() {
        run_test_once(
            r##"
            class P
              def to_str = ("x" =~ /x/; GC.start; "b")
            end
            class Q
              def to_str = ("qqqqqqqq".scan(/q/); GC.start; $junk = Array.new(3000) { |i| "junk#{i}" }; "b")
            end
            r = []
            [P, Q].each do |c|
              5.times { r << (+"abab").scan(c.new) }
              5.times { a = []; (+"abab").scan(c.new) { a << _1 }; r << a }
            end
            r.uniq
            "##,
        );
    }

    /// `String#scan` turns a pattern that answers `to_str` into a String
    /// pattern first, as `get_pat_quoted` does: the receiver is read as
    /// that `to_str` left it and snapshotted after it (ruby/ruby#20626),
    /// so only a block's change is "string modified", and the answer is
    /// searched as a String pattern is (aligned to the receiver's
    /// characters, a broken one refused, encodings checked).
    /// Expectations from CRuby 4.0.9 with ruby/ruby#20626 applied.
    #[test]
    fn scan_converts_the_pattern_first() {
        run_test_following_20626(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            class TS
              def initialize(s, &b) = (@s = s; @b = b)
              def to_str = (@b&.call; @s)
            end
            sj = "\x81Aa\x81A".dup.force_encoding("Shift_JIS")
            r = []
            s = +"abab"
            r << t { [s.scan(TS.new("b") { s << "bbb" }), s] }
            s = +"abab"
            r << t { a = []; s.scan(TS.new("b") { s << "bbb" }) { a << _1 }; [a, s] }
            s = +"abab"
            r << t { a = []; s.scan(TS.new("b") { s.replace("bbbb") }) { a << _1 }; [a, s] }
            s = +"abab"
            r << t { [s.scan(TS.new("b") { s.clear }), s] }
            r << t { x = sj.scan(TS.new("A")); [x, $~] }
            r << t { sj.scan(TS.new("\xff".b)) }
            r << t { "abc".scan(TS.new("\xff".dup.force_encoding("UTF-8"))) }
            r << t { "a\xffb\xffa".b.scan(TS.new("\xff".b)) }
            r << t { "abc".scan(TS.new("a".encode("UTF-16LE"))) }
            r << t { "a\xffb".dup.force_encoding("UTF-8").scan(1) }
            r
            
            "##,
            r#"[[:ok, [["b", "b", "b", "b", "b"], "ababbbb"]], [:ok, [["b", "b", "b", "b", "b"], "ababbbb"]], [:ok, [["b", "b", "b", "b"], "bbbb"]], [:ok, [[], ""]], [:ok, [[], nil]], [Encoding::CompatibilityError, "incompatible character encodings: Shift_JIS and BINARY (ASCII-8BIT)"], [RegexpError, "invalid multibyte character: /\\xFF/"], [:ok, ["\xFF", "\xFF"]], [Encoding::CompatibilityError, "incompatible character encodings: UTF-8 and UTF-16LE"], [TypeError, "wrong argument type Integer (expected Regexp)"]]"#,
        );
    }

    /// `String#scan` converts a `&obj` block before it takes the
    /// receiver's snapshot, and keeps the Proc that `to_proc` answers on
    /// the temp stack. `to_proc` used to run after the snapshot was taken:
    /// one that matched something (taking the haystack slot, the only root
    /// of a short receiver's snapshot) and collected freed the snapshot.
    /// Converted first, the Proc is referenced from nowhere else while the
    /// pattern's `to_str` runs, and a collection there would free it.
    #[test]
    fn scan_survives_gc_in_block_to_proc() {
        run_test_once(
            r##"
            class TP
              def to_proc = ("x" =~ /x/; GC.start; proc { |m| $r << m })
            end
            class TQ
              def initialize(t) = @t = t
              def to_proc
                tag = @t * 3
                proc { |m| $r << [m, tag] }
              end
            end
            class P
              def to_str = ("x" =~ /x/; GC.start; $junk = Array.new(3000) { |i| "junk#{i}" }; "b")
            end
            $r = []
            5.times { (+"abab").scan(/b/, &TP.new) }
            5.times { (+"abab").scan("b", &TP.new) }
            5.times { ("ab" * 2).encode("Shift_JIS").scan("b", &TP.new) }
            5.times { |i| (+"abab").scan(P.new, &TQ.new("q#{i}")) }
            5.times { |i| ("ab" * 2).encode("EUC-JP").scan(P.new, &TQ.new("e#{i}")) }
            [$r.size, $r.map { |m| m.is_a?(Array) ? [m[0].bytes, m[1]] : m.bytes }.uniq]
            "##,
        );
    }

    /// `String#scan` converts a `&obj` block first, as CRuby converts it at
    /// the call site: before the receiver's length is taken (a `to_proc`
    /// that changes the receiver is no "string modified"), before the
    /// pattern's `to_str`, and before the receiver is checked.
    #[test]
    fn scan_converts_the_block_first() {
        run_test_once(
            r##"
            def t; $log = []; [yield, $log]; rescue Exception => e; [e.class, $log]; end
            s = +"abab"
            grow = Object.new
            grow.define_singleton_method(:to_proc) { $log << :to_proc; s << "XX"; proc { |m| $log << m } }
            pat = Object.new
            pat.define_singleton_method(:to_str) { $log << :to_str; "b" }
            bad = Object.new
            bad.define_singleton_method(:to_proc) { $log << :to_proc; raise "no proc" }
            r = []
            r << t { s.scan(/b/, &grow).equal?(s) }
            s = +"abab"
            r << t { s.scan("b", &grow).equal?(s) }
            s = (+"abab").encode("EUC-JP")
            r << t { s.scan("b", &grow).equal?(s) }
            s = +"abab"
            r << t { s.scan(pat, &grow).equal?(s) }
            r << t { "abab".scan(pat, &bad) }
            r << t { "abab".scan(pat, &Object.new) }
            r << t { "a\xffb".dup.force_encoding("UTF-8").scan(/b/, &bad) }
            r
            "##,
        );
    }

    /// `String#scan`'s walk by character (a String pattern over Shift_JIS,
    /// EUC-JP, UTF-16 or UTF-32) raises "string modified" once a block has
    /// changed the receiver, as the regex walk does — a same-length edit
    /// included (ruby/ruby#20626). Expectations from CRuby 4.0.9 with
    /// that change applied.
    #[test]
    fn scan_char_aligned_raises_string_modified() {
        run_test_following_20626(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            class TS
              def initialize(s, &b) = (@s = s; @b = b)
              def to_str = (@b&.call; @s)
            end
            r = []
            ["Shift_JIS", "EUC-JP", "UTF-16LE", "UTF-32BE"].each do |enc|
              b = "b".encode(enc)
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(b) { a << _1; s << "x".encode(enc) }; s.size } + [a.size]
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(b) { a << _1; s.chop! }; s.size } + [a.size]
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(TS.new(b) { s << "bb".encode(enc) }) { a << _1 }; s.size } + [a.size]
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(b) { a << _1; s[0] = "c".encode(enc) }; s.size } + [a.size]
            end
            r
            
            "##,
            r#"[[RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1]]"#,
        );
    }

    /// `String#scrub` with a block walked the receiver's own buffer across
    /// the yields, so a block that replaced the receiver left the walk
    /// reading freed memory (#2439). It walks a copy now, and checks the
    /// receiver after each yield as `enc_str_scrub` does with the
    /// snapshot of ruby/ruby#20626: any change — a new length, a
    /// same-length edit, a new encoding — is "string modified".
    /// Expectations from CRuby 4.0.9 with that change applied.
    #[test]
    fn scrub_block_survives_a_changed_receiver() {
        run_test_following_20626(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            ["UTF-8", "US-ASCII", "EUC-JP", "Shift_JIS"].each do |enc|
              bad = "a\xFFb".b.force_encoding(enc)
              s = bad * 100
              r << t { s.scrub { s.replace("x"); junk.(); "?" } }
              s = bad * 2
              r << t { s.scrub { s << "x"; "?" } }
              s = bad * 100
              r << t { x = s.scrub { s[0] = "z"; "?" }; [x.size, x[0, 3], s[0, 2].b] }
              s = bad * 2
              r << t { x = s.scrub! { s.replace("x"); junk.(); "?" }; [x, s] }
              s = bad * 2
              r << t { x = s.scrub! { s[0] = "z"; "?" }; [x, s] }
              s = bad * 2
              r << t { s.scrub { s.replace("y"); 1 } }
            end
            s = ("a\x00\x00\xD8b\x00".b.force_encoding("UTF-16LE")) * 50
            r << t { s.scrub { s << "x".encode("UTF-16LE"); "?".encode("UTF-16LE") } }
            s = ("a\x00\x00\xD8b\x00".b.force_encoding("UTF-16LE")) * 50
            r << t { s.scrub { s.replace("y".encode("UTF-16LE")); "?".encode("UTF-16LE") } }
            s = ("a\x00\x00\xD8b\x00".b.force_encoding("UTF-16LE")) * 50
            r << t { s.scrub { "?".encode("UTF-16LE") }.encode("UTF-8")[0, 6] }
            s = ("a\xFFb" * 2).force_encoding("UTF-8")
            r << t { x = s.scrub { s.force_encoding("BINARY"); "?" }; [x, s.encoding.name] }
            r
            
            "##,
            r#"[[RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, "a?ba?b"], [RuntimeError, "string modified"]]"#,
        );
    }

    /// `String#chars` / `#each_char` with a block cut each character
    /// from the receiver lazily, and `#bytes` read it through an
    /// iterator, so a block that replaced the receiver read freed memory
    /// (#2439). `chars` / `each_char` walk a frozen snapshot, as CRuby's
    /// `rb_str_enumerate_chars` walks `rb_str_new_frozen(str)`; `bytes`
    /// reads the receiver as it is now, by index, as CRuby does.
    #[test]
    fn char_and_byte_walks_survive_a_changed_receiver() {
        run_test_once(
            r##"
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            s = "abc" * 100; a = []
            s.each_char { a << _1; s.replace("x"); junk.() }
            r << [a.size, a.uniq]
            s = +"abc"; a = []
            s.each_char { a << _1; s.replace("xyz" * 100) }
            r << a
            s = "aあb" * 100; a = []
            r << s.chars { a << _1; s.replace("x"); junk.() }.size
            r << [a.size, a.uniq]
            s = "abc" * 100; a = []
            s.bytes { a << _1; s.replace("x"); junk.() }
            r << a
            s = +"abc"; a = []
            s.bytes { a << _1; s.replace("xyz" * 3) }
            r << a
            s = +"abc"; a = []
            s.bytes { a << _1; s.clear }
            r << a
            r
            "##,
        );
    }

    /// A `to_str` / `to_int` that changes the receiver runs before the
    /// receiver is read (#2439): `include?` took a view of the receiver
    /// first and searched it after the conversion had freed it;
    /// `getbyte` / `byteslice` / `setbyte` cut at a length read before
    /// the conversion and panicked past the new end; the selectors of
    /// `strip` and its family were converted while slices of the
    /// receiver were held; and a `sub` / `gsub` pattern was converted
    /// after the receiver had been borrowed for the match. `sub` works
    /// on a copy made first, as CRuby's `rb_str_sub` does.
    #[test]
    fn conversions_run_before_the_receiver_is_read() {
        run_test_once(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            def conv(m, v, &b) = Object.new.tap { |o| o.define_singleton_method(m) { b.(); v } }
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            s = "a" * 100
            r << t { s.include?(conv(:to_str, "b") { s.replace("ab" * 200); junk.() }) }
            s = "a" * 100
            r << t { s.include?(conv(:to_str, "a") { s.replace("q"); junk.() }) }
            s = "a" * 100
            r << t { s.getbyte(conv(:to_int, 50) { s.replace("q") }) }
            s = "a" * 100
            r << t { s.getbyte(conv(:to_int, 150) { s.replace("ab" * 200) }) }
            s = "a" * 100
            r << t { s.byteslice(conv(:to_int, 50) { s.replace("q") }) }
            s = "a" * 100
            r << t { s.byteslice(conv(:to_int, 50) { s.replace("q") }, 3) }
            s = "a" * 100
            r << t { s.byteslice(2, conv(:to_int, 50) { s.replace("qqq") }) }
            s = "a" * 100
            r << t { s.byteslice(1..conv(:to_int, 50) { s.replace("qqq") }) }
            s = "a" * 100
            r << t { s.setbyte(conv(:to_int, 50) { s.replace("q") }, 65) }
            s = "a" * 100
            r << t { s.setbyte(0, conv(:to_int, 66) { s.replace("q") }); s }
            s = "a" * 100
            r << t { s.sub(conv(:to_str, "a") { s.replace("q" * 200); junk.() }) { "x" }.size }
            s = "a" * 100
            r << t { s.sub(conv(:to_str, "a") { s.replace("q" * 200) }, "x").size }
            s = "a" * 100
            r << t { s.sub("a", conv(:to_str, "x") { s.replace("q" * 200) }).size }
            s = "a" * 100
            r << t { s.sub(conv(:to_str, "a") { s.replace("q" * 200) }, "a" => "x").size }
            s = "a" * 100
            r << t { s.sub!(conv(:to_str, "a") { s.replace("ab" * 200); junk.() }) { "x" }; s.size }
            s = "a" * 100
            r << t { s.gsub(conv(:to_str, "a") { s.replace("ab" * 200); junk.() }) { "x" }.size }
            s = "a" * 100
            r << t { s.gsub(conv(:to_str, "a") { s.replace("ab" * 200); junk.() }, "x").size }
            s = "a" * 100
            r << t { s.gsub!(conv(:to_str, "a") { s.replace("ab" * 200) }, "x"); s.size }
            r
            "##,
        );
    }

    /// The selectors of `strip` and its family are converted before the
    /// receiver is sliced: a `to_str` that replaced the receiver left
    /// the walk holding slices of the freed buffer (#2439). Not compared
    /// with CRuby, whose 4.0.9 reads the freed buffer here too (the
    /// answer carries a NUL and the old bytes); the selector is applied
    /// to the receiver as its `to_str` left it.
    #[test]
    fn strip_selectors_are_converted_first() {
        let v = run_test_no_result_check(
            r##"
            def conv(m, v, &b) = Object.new.tap { |o| o.define_singleton_method(m) { b.(); v } }
            r = []
            %i[strip lstrip rstrip strip! lstrip! rstrip!].each do |m|
              s = "xx" + "a" * 100 + "xx"
              r << [s.public_send(m, conv(:to_str, "x") { s.replace("xqx"); 30.times { "Z" * 300 } }), s]
            end
            r.inspect
            "##,
        );
        assert_eq!(
            r#"[["q", "xqx"], ["qx", "xqx"], ["xq", "xqx"], ["q", "q"], ["qx", "qx"], ["xq", "xq"]]"#,
            v.as_str()
        );
    }

    /// `sub` / `sub!` with a Hash spliced into a view of the receiver
    /// taken before the lookup, which can run Ruby (a default proc, the
    /// value's `to_s`) that frees it (#2439). `sub!` also checks the
    /// receiver once the answer has been turned into a String, as
    /// `rb_str_sub_bang` does (`rb_obj_as_string`, then `str_mod_check`),
    /// against the snapshot of ruby/ruby#20626. Expectations from CRuby
    /// 4.0.9 with that change applied.
    #[test]
    fn sub_checks_the_receiver_after_ruby_ran() {
        run_test_following_20626(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            def to_s_that(&b) = Object.new.tap { |o| o.define_singleton_method(:to_s) { b.(); "o" } }
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            s = "a" * 100
            r << t { s.sub(/a/, Hash.new { s.replace("q"); junk.(); "x" }).size }
            s = "a" * 100
            r << t { s.sub!(/a/, Hash.new { s.replace("q"); junk.(); "x" }); s.size }
            s = "a" * 100
            r << t { s.sub!(/a/, Hash.new { s[1] = "b"; "x" }); s[0, 4] }
            s = +"aaaa"
            r << t { s.sub!(/a/, Hash.new { s[1] = "b"; "x" }); s }
            s = "a" * 100
            r << t { s.sub!(/a/, "a" => to_s_that { s.replace("q") }); s.size }
            s = "a" * 100
            r << t { s.sub!(/a/) { to_s_that { s.replace("q") } }; s.size }
            s = "a" * 100
            r << t { s.sub(/a/) { to_s_that { s.replace("q") } }.size }
            s = "a" * 100
            r << t { s.gsub!(/a/) { to_s_that { s.replace("q") } }; s.size }
            r
            
            "##,
            r#"[[:ok, 100], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, 100], [RuntimeError, "string modified"]]"#,
        );
    }

    /// `split` with a block raises "string modified" once the block has
    /// changed the receiver's length, or a String separator's, as
    /// CRuby's `SPLIT_STR` checks after each yield (#2439).
    #[test]
    fn split_block_raises_string_modified() {
        run_test_once(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            r = []
            [[",", "a,b,c"], [/,/, "a,b,c"], [" ", "a b c"], [nil, "a b c"], ["", "abc"], [",", "a,b,c", -1], [",", "a,b,c", 2], [",", "a,b,c", 1]].each do |sep, str, *lim|
              s = str.dup; a = []
              r << t { s.split(sep, *lim) { a << _1; s << "x" }; a }
              s = str.dup; a = []
              r << t { s.split(sep, *lim) { a << _1; s.chop! }; a }
            end
            s = "aあb".encode("EUC-JP"); a = []
            r << t { s.split("") { a << _1; s << "x" }; a.size }
            s = "a b c".encode("UTF-16LE"); a = []
            r << t { s.split { a << _1; s << "x".encode("UTF-16LE") }; a.size }
            sep = +","; a = []
            r << t { ("a,b,c" * 30).split(sep) { a << _1; sep << "x" }; a.size }
            sep = +","; a = []
            r << t { ("a,b,c" * 30).split(/,/) { a << _1; sep << "x" }; a.size }
            $; = +","; a = []
            r << t { (+"a,b").split { a << _1; $;.replace(";;") }; a }
            $; = nil
            s = "a," * 500; a = []
            r << t { s.split(",") { a << _1; s.replace("x,y") }; a.size }
            r
            "##,
        );
    }

    /// `String#encode`'s `fallback:` raises "string modified" once it
    /// has changed the receiver's length, as CRuby's `transcode_loop`
    /// checks it (#2439).
    #[test]
    fn encode_fallback_raises_string_modified() {
        run_test_once(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            r = []
            s = "aあb" * 50
            r << t { s.encode("US-ASCII", fallback: proc { s.replace("q"); "?" }) }
            s = "aあb" * 50
            r << t { s.encode("US-ASCII", fallback: Hash.new { s << "q"; "?" }) }
            s = "aあb" * 50
            r << t { s.encode("US-ASCII", fallback: proc { s << "z"; nil }) }
            s = "aあb" * 50
            r << t { s.encode!("US-ASCII", fallback: proc { s << "z"; "?" }) }
            s = "aあb" * 50
            r << t { x = s.encode("US-ASCII", fallback: proc { s[0] = "z"; "?" }); [x.size, s[0]] }
            r
            "##,
        );
    }

    /// `String#[]=` converts the index and the length before the
    /// replacement, as CRuby does. A String that the replacement's
    /// `to_str` answered was held only in a Rust local while the index's
    /// `to_int` ran, and a collection there spliced freed bytes into the
    /// receiver.
    #[test]
    fn index_assign_survives_gc_in_to_int() {
        run_test_once(
            r##"
            class V
              def to_str = "replacement-#{1}" * 4
            end
            class I
              def to_int = (GC.start; 1)
            end
            r = []
            5.times do
              s = +"hello world"
              s[I.new] = V.new
              r << s
              s = +"hello world"
              s[1, I.new] = V.new
              r << s
              s = "hello world".encode("EUC-JP")
              s[I.new] = V.new
              r << s
              s = "hello world".encode("EUC-JP")
              s[I.new, I.new] = V.new
              r << s
            end
            r.map { |s| [s, s.encoding.name] }.uniq
            "##,
        );
    }

    /// `String#[]=` converts in CRuby's order: the index and the length
    /// (`to_int`, a negative length raising at once), then the replacement
    /// (`to_str`). So a `to_int` that changes the replacement or the
    /// receiver is seen (the replacement's bytes used to be read through
    /// a borrow taken before it, and were garbage once it had grown), and
    /// a bad index raises before a bad replacement. No case logs both an
    /// index and a length `to_int`: CRuby converts the two as arguments of
    /// one C call (`rb_str_aset_m`), so their order is the C compiler's.
    #[test]
    fn index_assign_converts_the_position_first() {
        run_test_once(
            r##"
            $log = []
            class LI
              include Comparable
              attr_reader :i
              def initialize(i) = @i = i
              def to_int = ($log << [:to_int, @i]; @i)
              def <=>(o) = @i <=> o.i
            end
            class LV
              def initialize(s) = @s = s
              def to_str = ($log << [:to_str, @s]; @s)
            end
            t = ->(&b) do
              $log = []
              [(b.call rescue [$!.class, $!.message]), $log]
            end
            [
              t.() { s = +"hello"; s[LI.new(1)] = LV.new("X"); s },
              t.() { s = +"hello"; s[1, LI.new(2)] = LV.new("X"); s },
              t.() { s = +"hello"; s[LI.new(1)..LI.new(2)] = LV.new("X"); s },
              t.() { s = "abcd".encode("EUC-JP"); s[LI.new(1), 2] = LV.new("X"); s },
              t.() { s = +"hello"; s[1, LI.new(-1)] = LV.new("X"); s },
              t.() { s = +"hello"; s[10, -1] = "X"; s },
              t.() { s = +"hello"; s[Object.new] = 42; s },
              t.() { s = "\xff\xfe".b; s[Object.new] = "x"; s },
              t.() { r = +"abc"; i = Object.new; i.define_singleton_method(:to_int) { r << "x" * 100; 1 }; s = +"hello"; s[i] = r; s },
              t.() { s = +"hello"; i = Object.new; i.define_singleton_method(:to_int) { s << "!!"; 1 }; s[i] = "X"; s },
            ]
            "##,
        );
    }

    /// The String elements of an all-literal Array are what the literal
    /// standing alone is: chilled without a pragma (`+s` copies, a
    /// mutation warns), the one fstring under `frozen_string_literal:
    /// true` (#2440).
    #[test]
    fn array_literal_strings_are_chilled() {
        run_test_once(
            r##"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, category: nil| msgs << [m.sub(/\A.*?:(\d+):/, '\1:'), category] }
            Warning[:deprecated] = true
            r = []
            a = ["abc", "def", 1, :x]
            r << a[0, 2].map { |s| (+s).equal?(s) }
            b = %w[w1 w2]
            r << (+b[0]).equal?(b[0])
            r << a.map(&:frozen?)
            r << 2.times.map { ["lit"][0] }.then { |x, y| x.equal?(y) }
            a[0] << "x"
            a[0] << "y"
            r << a[0]
            r << ["abc", "def"][0]
            r << msgs
            Warning.singleton_class.alias_method(:warn, :__orig_warn)
            Warning[:deprecated] = false
            r
            "##,
        );
        run_test_once(
            r##"
            eval(<<~RUBY)
              # frozen_string_literal: true
              a = ["abc", "def", 1]
              [a.map(&:frozen?), ["abc"][0].equal?("abc"), 2.times.map { ["q"][0] }.uniq.size, (+a[0]).equal?(a[0])]
            RUBY
            "##,
        );
    }

    /// Any change a block makes to the receiver (or to a String
    /// separator) of `gsub`, `sub!`, `scan`, `split`, `each_line` and
    /// `scrub` is `RuntimeError: string modified` — a same-length edit and
    /// a new encoding included — as with the snapshot of ruby/ruby#20626
    /// (Ruby Bug #22740, #2443).
    #[test]
    fn a_block_that_changes_the_receiver_is_detected() {
        run_test_following_20626(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            r = []
            # The reproduction of #2443.
            r << t { s = +"aaaa"; s.gsub(/a/) { s[1] = "b"; "x" } }
            r << t { s = "a" * 1000; s.gsub(/a/) { s[1] = "b"; "x" }.size }
            r << t { s = "a" * 1000; s.sub!(/a/) { s[1] = "b"; "x" }; s[0, 4] }
            r << t { s = +"aaaa"; a = []; s.scan(/a/) { a << _1; s[1] = "b" }; a }
            r << t { s = "a" * 1000; a = []; s.scan(/a/) { a << _1; s[1] = "b" }; a.size }
            r << t { s = +"a,b,c"; a = []; s.split(",") { a << _1; s.replace("x,y,z") }; a }
            r << t { sep = +",,"; a = []; "a,,b,,c".split(sep) { a << _1; sep.replace(";;") }; a }
            # Same bytes written back: a short receiver compares equal, a long one
            # has moved to a buffer of its own (CRuby: the pointer moved).
            [4, 1000].each do |n|
              r << t { s = "a" * n; s.gsub(/a/) { s[-1] = "a"; "x" }.size }
              r << t { s = "a" * n; s.scan(/a/) { s[-1] = "a" }.size }
              r << t { s = "a" * n; s.gsub!(/a/) { s[-1] = "b"; "x" } }
              r << t { s = "a" * n; s.gsub("a") { s[-1] = "b"; "x" } }
              r << t { s = "a" * n; s.gsub(/a/, Hash.new { s[-1] = "b"; "x" }) }
              r << t { s = "a" * n; s.gsub("a", Hash.new { s[-1] = "b"; "x" }) }
              r << t { s = "a" * n; s.gsub(/a/) { s.force_encoding(Encoding::BINARY); "x" } }
              r << t { s = "a" * n; s.scan(/a/) { s.force_encoding(Encoding::BINARY) } }
              [["a ", nil], ["a,", ","], ["a,", /,/], ["a", ""]].each do |unit, sep|
                r << t { s = unit * n; s.split(sep) { s[-1] = "b" } }
                r << t { s = unit * n; s.split(sep) { s.force_encoding(Encoding::BINARY) } }
              end
            end
            # `sub` works on a copy; `sub!` checks, with a block, a Hash, a String pattern.
            r << t { s = +"aaaa"; [s.sub(/a/) { s[1] = "b"; "x" }, s] }
            r << t { s = +"aaaa"; s.sub!(/a/) { s[1] = "a"; "x" }; s }
            r << t { s = +"aaaa"; s.sub!("a") { s[1] = "b"; "x" }; s }
            r << t { s = +"aaaa"; s.sub!(/a/, Hash.new { s[1] = "b"; "x" }); s }
            # A chilled literal is snapshotted, a frozen String needs none.
            r << t { s = "abc"; s.gsub(/b/) { s[0] = "q"; "B" } }
            r << t { s = "x".freeze; s.gsub(/x/) { "y" } }
            r << t { s = +"abc"; s.gsub(/b/) { s.replace("qbc"); "B" } }
            # The split separator: checked after each field its search found, not
            # after the trailing one; the receiver after every field.
            r << t { sep = +","; a = []; "a,b,c".split(sep) { a << _1; sep[0] = ";" if _1 == "c" }; a }
            r << t { sep = +","; a = []; "a,b,c".split(sep) { a << _1; sep[0] = ";" if _1 == "b" }; a }
            r << t { sep = +","; a = []; "a,b,c,,".split(sep, -1) { a << _1; sep[0] = ";" if _1 == "" }; a }
            r << t { sep = +","; a = []; "a,b,c".split(sep, 2) { a << _1; sep[0] = ";" }; a }
            r << t { sep = +","; "a,b,c".split(sep) { sep.force_encoding(Encoding::BINARY) } }
            r << t { s = +"abc"; a = []; s.split(/b/) { a << _1; s[0] = "q" if _1 == "c" }; a }
            r << t { s = +"a,b,c"; o = Object.new; o.define_singleton_method(:to_str) { s[0] = "z"; "," }; a = []; s.split(o) { a << _1 }; [a, s] }
            # `each_line`'s separator, likewise; the receiver is never checked.
            r << t { sep = +","; a = []; "a,b,c".each_line(sep) { a << _1; sep[0] = ";" }; a }
            r << t { sep = +","; a = []; "a,b,c".each_line(sep) { a << _1; sep[0] = ";" if _1 == "c" }; a }
            r << t { sep = +","; a = []; "a,b,c,".each_line(sep, chomp: true) { a << _1; sep[0] = ";" if _1 == "c" }; a }
            r << t { sep = +","; a = []; "a,b,c".each_line(sep) { a << _1; sep.force_encoding(Encoding::BINARY) }; a }
            r << t { sep = +"\n"; a = []; "a\nb\r\n".each_line(sep, chomp: true) { a << _1; sep[0] = ";" if _1 == "b" }; a }
            r << t { sep = +""; a = []; "a\n\nb\n\nc".each_line(sep) { a << _1; sep << ";" }; a }
            r << t { o = Object.new; sep = +","; o.define_singleton_method(:to_str) { sep }; a = []; "a,b,c".each_line(o) { a << _1; sep[0] = ";" }; a }
            r << t { s = +"a\nb\nc"; a = []; s.each_line { a << _1; s[0] = "z" }; [a, s] }
            # `scrub`.
            r << t { s = "\xFFabc\xE3\x80".dup.force_encoding("UTF-8"); s.scrub { s.setbyte(1, 0x78); "?" } }
            r << t { s = "\xFFabc\xE3\x80".dup.force_encoding("UTF-8"); s.scrub { s.setbyte(1, 0x61); "?" } }
            r << t { s = "\xFFabc\xE3\x80".dup.force_encoding("UTF-8"); s.scrub { s.force_encoding("BINARY"); "?" } }
            r << t { s = "\x00\xD8\x42\x30".dup.force_encoding(Encoding::UTF_16LE); s.scrub { s.setbyte(2, 0x43); "?\x00".dup.force_encoding("UTF-16LE") } }
            r << t { s = "\xFF" + "a" * 100 + "\xFF"; s.scrub! { s.setbyte(1, 0x62); "?" }; s.size }
            r
            "##,
            r#"[[RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, 4], [:ok, 4], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, ["xaaa", "abaa"]], [:ok, "xaaa"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, "y"], [RuntimeError, "string modified"], [:ok, ["a", "b", "c"]], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, [["z", "b", "c"], "z,b,c"]], [RuntimeError, "string modified"], [:ok, ["a,", "b,", "c"]], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, ["a\n\n", "b\n\n", "c"]], [RuntimeError, "string modified"], [:ok, [["a\n", "b\n", "c"], "z\nb\nc"]], [RuntimeError, "string modified"], [:ok, "?abc?"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"]]"#,
        );
    }

    /// `each_codepoint` walks a receiver that is its bytes (7-bit, or in a
    /// single-byte encoding) as `each_byte` does, reading what the block
    /// left (`rb_str_enumerate_bytes`); any other over its codepoints on
    /// entry (#2443).
    #[test]
    fn each_codepoint_of_single_byte_receivers_reads_them_live() {
        run_test_once(
            r##"
            r = []
            s = +"abc"; a = []; s.each_codepoint { a << _1; s.replace("xyz" * 2) }; r << a
            s = +"abc"; a = []; s.each_codepoint { a << _1; s.replace("xy") }; r << a
            s = +"aéc"; a = []; s.each_codepoint { a << _1; s.replace("xyz" * 2) }; r << a
            s = "abc".b; a = []; s.each_codepoint { a << _1; s.replace("\xff\xfe".b) }; r << a
            s = "ab\xff".dup.force_encoding("ISO-8859-1"); a = []; s.each_codepoint { a << _1; s << "!" if a.size < 4 }; r << a
            r
            "##,
        );
    }

    /// `@ivar =` on a chilled String warns as `instance_variable_set` does
    /// (`rb_ivar_set` runs the chilled check), from the interpreter, from
    /// JIT-compiled code (the frozen guard deoptimizes on a chilled
    /// receiver too) and through `attr_writer` (#2445).
    #[test]
    fn ivar_assignment_on_a_chilled_string_warns() {
        run_test_once(
            r##"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, category: nil| msgs << [m.sub(/\A.*?:(\d+):/, '\1:'), category] }
            Warning[:deprecated] = true
            z = "x"
            z.instance_eval { @a = 1 }
            y = :sym.to_s
            y.instance_eval { @b = 2 }
            class String
              def __set_c(v) = @c = v
              attr_writer :__d
            end
            ivars = []
            30.times do |i|
              s = "lit"
              s.__set_c(i)
              s.__d = i
              s.__set_c(i)
              ivars << s.instance_variables
            end
            f = "frozen".freeze
            e = (f.instance_eval { @a = 1 } rescue $!.class)
            Warning.singleton_class.alias_method(:warn, :__orig_warn)
            Warning[:deprecated] = false
            [msgs.tally, z.instance_variables, y.instance_variables, ivars.uniq, e]
            "##,
        );
    }

    /// The chilled-mutation warnings name where the mutation happened and
    /// go through `Warning.warn` with the `:deprecated` category (#2441).
    #[test]
    fn chilled_warnings_carry_the_location() {
        run_test_once(
            r##"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, category: nil| msgs << [m.sub(/\A.*?:(\d+):/, '\1:'), category] }
            Warning[:deprecated] = true
            x = "lit"
            x << "y"
            y = :sym.to_s
            y << "z"
            def m(s) = s.concat("q")
            m("abc")
            z = "w"
            def z.foo; end
            w = "v"
            w.singleton_class
            Warning.singleton_class.alias_method(:warn, :__orig_warn)
            Warning[:deprecated] = false
            msgs
            "##,
        );
    }

    /// Methods that CRuby runs on a copy of the receiver taken before
    /// the arguments' `to_str` / `to_int` (`tr`, `tr_s`, `delete`,
    /// `squeeze`, `lines`, `each_line`), and those that convert first and
    /// then read the receiver as it is (`[]`, `slice!`, `byteindex`,
    /// `byterindex`, `start_with?`, `end_with?`, `crypt`, `scrub` with a
    /// `to_str` replacement), when the conversion changes the receiver
    /// (#2442).
    #[test]
    fn conversion_before_or_after_reading_the_receiver() {
        run_test_once(
            r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            def conv(m, v, &b) = Object.new.tap { |o| o.define_singleton_method(m) { b.(); v } }
            r = []
            s = "abc" * 100; r << t { s.tr(conv(:to_str, "a") { s.replace("q") }, "x").size }
            s = "abc" * 100; r << t { s.tr("a", conv(:to_str, "x") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.tr_s(conv(:to_str, "a") { s.replace("q") }, "x").size }
            s = "abc" * 100; r << t { s.delete(conv(:to_str, "b") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.squeeze(conv(:to_str, "b") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.lines(conv(:to_str, "b") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.each_line(conv(:to_str, "b") { s.replace("q") }).to_a.size }
            s = "abc" * 100; r << t { a = []; s.each_line(conv(:to_str, "b") { s.replace("q") }) { a << _1 }; a.size }
            s = "abc" * 100; r << t { [s.slice!(2, conv(:to_int, 5) { s.replace("q") }), s.size] }
            s = "abc" * 100; r << t { [s.slice!(conv(:to_int, 5) { s.replace("qwertyu") }), s] }
            s = "abc" * 100; r << t { [s.slice!(conv(:to_int, 1) { s.replace("qwertyu") }, 2), s] }
            s = "abcé" * 100; r << t { [s.slice!(conv(:to_int, 1) { s.replace("qwértyu") }, 2), s] }
            s = "abc" * 100; r << t { s.slice!(0..1, 1) }
            s = "abc" * 100; r << t { s[2, conv(:to_int, 5) { s.replace("q") }] }
            s = "abc" * 100; r << t { s[conv(:to_int, 1) { s.replace("qwertyu") }, 2] }
            s = "abc" * 100; r << t { s[conv(:to_int, 5) { s.replace("q") }] = "z"; s }
            s = +"q"; r << t { s[-5] = "z" }
            s = +"ab"; r << t { s[/a/, 3] = "z" }
            s = +"ab"; r << t { s[/a(b)/, -3] = "z" }
            [-2, 0, 1, 5, 299, -299].each do |off|
              s = "abc" * 100; r << t { s.byteindex("b", conv(:to_int, off) { s.replace("qb") }) }
              s = "abc" * 100; r << t { s.byteindex(/b/, conv(:to_int, off) { s.replace("qb") }) }
              s = "abc" * 100; r << t { s.byterindex("b", conv(:to_int, off) { s.replace("qb") }) }
              s = "abc" * 100; r << t { s.byterindex(/b/, conv(:to_int, off) { s.replace("qb") }) }
              s = +"qb"; r << t { s.byterindex("b", conv(:to_int, off) { s.replace("abc" * 100) }) }
              s = +"qb"; r << t { s.byteindex("b", conv(:to_int, off) { s.replace("abc" * 100) }) }
            end
            s = "abc" * 100; r << t { s.start_with?(conv(:to_str, "q") { s.replace("qwe") }) }
            s = "abc" * 100; r << t { s.end_with?(conv(:to_str, "e") { s.replace("qwe") }) }
            s = "abc" * 100; r << t { s.crypt(conv(:to_str, "ab") { s.replace("qwe") }) }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub(conv(:to_str, "?") { }) }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub(conv(:to_str, "?") { s.replace("zz") }) }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub!(conv(:to_str, "?") { }); s }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub(Object.new) }
            r
            "##,
        );
    }

    /// The copy `tr` / `delete` / `lines` walk is made before the
    /// arguments' `to_str` runs, and is held only by the builtin: a
    /// collection in the conversion must not free it.
    #[test]
    fn receiver_copy_survives_gc_in_to_str() {
        run_test_once(
            r##"
            def conv(v) = Object.new.tap { |o| o.define_singleton_method(:to_str) { GC.start; v } }
            r = []
            3.times do
              s = "abc" * 50
              r << s.tr(conv("a"), conv("x")).size
              r << s.tr_s(conv("a"), "x").size
              r << s.delete(conv("b")).size
              r << s.squeeze(conv("c")).size
              r << s.lines(conv("b")).size
              r << s.each_line(conv("b")).to_a.last
            end
            r
            "##,
        );
    }
}
