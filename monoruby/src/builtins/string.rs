use num::{BigInt, Zero};
use smallvec::SmallVec;

use super::*;
use crate::codegen::jitgen::deopt_log::DeoptCause;
use crate::value::rvalue::{
    CodepointErr, MbcPiece, char_width_at, is_utf8_char_head, mbc_walker, utf8_char_count,
    utf8_nth_char_offset, walk_mbc,
};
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
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("try_convert", STRING_TRY_CONVERT_SIG).class_method(),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("+", ADD_SIG));
    globals.define_builtin_func(STRING_CLASS, "+@", uplus, 0);
    globals.define_builtin(STRING_CLASS, builtin_sig("*", MUL_SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin("hash", hash, 0).inline(inline_gen2!(string_hash_gen)),
    );
    globals.define_builtin_func(STRING_CLASS, "inspect", inspect, 0);
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("==", EQ_SIG)
            .aliases(&["eql?"])
            .inline(inline_gen2!(string_eq_gen)),
    );
    // A method of its own over the same function, as in CRuby
    // (`rb_define_method(rb_cString, "===", rb_str_equal, 1)`).
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("===", EQ_SIG).inline(inline_gen2!(string_eq_gen)),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("<=>", CMP_SIG).inline(inline_gen2!(string_cmp3_gen)),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("casecmp", CASECMP_SIG).inline(inline_gen2!(string_casecmp_gen)),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("casecmp?", CASECMP_P_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig(">=", GE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig(">", GT_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("<=", LE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("<", LT_SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("<<", SHL_SIG).inline(inline_gen2!(string_shl_gen)),
    );
    // Hidden primitive behind the Ruby-level `String#concat`/`#append`: it
    // must not dispatch through `<<`, which a subclass may alias *to*
    // `concat` (ActiveSupport::SafeBuffer) — that would recurse forever.
    globals.define_builtin(STRING_CLASS, builtin_sig("__shl", SHL_SIG));
    // The byte scan behind `CGI.escapeHTML` (stdlib/cgi/escape.rb): the C
    // extension's job, which was a `gsub(regex, hash)` here.
    globals.define_builtin_func(STRING_CLASS, "__escape_html", escape_html, 0);
    // The same scan behind `ERB::Escape.html_escape` (stdlib/erb/escape.rb),
    // which hands back the receiver itself when nothing needs escaping.
    globals.define_builtin_func(STRING_CLASS, "__erb_escape_html", erb_escape_html, 0);
    globals.define_builtin(STRING_CLASS, builtin_sig("%", REM_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("=~", MATCH__SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("[]", INDEX_SIG).aliases(&["slice"]),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("[]=", INDEX_ASSIGN_SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("start_with?", START_WITH_SIG).inline(inline_gen2!(string_start_with_gen)),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("end_with?", END_WITH_SIG).inline(inline_gen2!(string_end_with_gen)),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("include?", INCLUDE__SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("delete_prefix!", DELETE_PREFIX__SIG),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("delete_prefix", DELETE_PREFIX_SIG),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("split", SPLIT_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("slice!", SLICE__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("chomp", CHOMP_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("chomp!", CHOMP__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("strip", STRIP_SIG));
    globals.define_builtin_func(STRING_CLASS, "chop", chop, 0);
    globals.define_builtin_func(STRING_CLASS, "chop!", chop_, 0);
    globals.define_builtin(STRING_CLASS, builtin_sig("strip!", STRIP__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("rstrip", RSTRIP_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("rstrip!", RSTRIP__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("lstrip", LSTRIP_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("lstrip!", LSTRIP__SIG));
    // `rb_check_arity(argc, rb_block_given_p() ? 1 : 2, 2)` in CRuby.
    for (name, func) in [("sub", sub as BuiltinFn), ("sub!", sub_)] {
        let fid = globals.define_builtin(STRING_CLASS, builtin(name, func, 1).max(2));
        globals.store[fid].set_block_arity(1..=2, 2..=2).unwrap();
    }
    globals.define_builtin(STRING_CLASS, builtin_sig("gsub", GSUB_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("gsub!", GSUB__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("scan", SCAN_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("match", STRING_MATCH_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("partition", PARTITION_SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("delete_suffix", DELETE_SUFFIX_SIG),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("delete_suffix!", DELETE_SUFFIX__SIG),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("prepend", PREPEND_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("concat", CONCAT_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("rpartition", RPARTITION_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("match?", STRING_MATCH__SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("__strscan_match", STRING_STRSCAN_MATCH_SIG),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("index", STRING_INDEX_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("rindex", STRING_RINDEX_SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin("length", length, 0)
            .aliases(&["size"])
            .inline(inline_gen2!(string_length_gen)),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin("bytesize", bytesize, 0).inline(inline_gen2!(string_bytesize)),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin("ord", ord, 0).inline(inline_gen2!(string_ord_gen)),
    );
    globals.define_builtin_func(STRING_CLASS, "chr", chr, 0);
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("append_as_bytes", APPEND_AS_BYTES_SIG),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("ljust", LJUST_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("rjust", RJUST_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("lines", LINES_SIG));
    globals.define_builtin_func(STRING_CLASS, "bytes", bytes, 0);
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("getbyte", GETBYTE_SIG).inline(inline_gen2!(string_getbyte)),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("byteslice", BYTESLICE_SIG));
    globals.define_builtin(STRING_CLASS, builtin("bytesplice", bytesplice, 2).max(5));
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("setbyte", SETBYTE_SIG).inline(inline_gen2!(string_setbyte)),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("each_line", EACH_LINE_SIG));
    globals.define_builtin(
        STRING_CLASS,
        builtin("empty?", empty, 0).inline(inline_gen2!(string_empty_gen)),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("to_i", TO_I_SIG));
    globals.define_builtin_func(STRING_CLASS, "to_f", to_f, 0);
    globals.define_builtin_func(STRING_CLASS, "hex", hex, 0);
    globals.define_builtin_func(STRING_CLASS, "oct", oct, 0);
    globals.define_builtin(
        STRING_CLASS,
        builtin("to_sym", to_sym, 0)
            .aliases(&["intern"])
            .inline(inline_gen2!(string_to_sym_gen)),
    );
    globals.define_builtin_func(STRING_CLASS, "-@", string_uminus, 0);
    globals.define_builtin_alias(STRING_CLASS, "dedup", "-@");
    globals.define_builtin(STRING_CLASS, builtin_sig("upcase", UPCASE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("upcase!", UPCASE__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("downcase", DOWNCASE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("downcase!", DOWNCASE__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("capitalize", CAPITALIZE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("capitalize!", CAPITALIZE__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("swapcase", SWAPCASE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("swapcase!", SWAPCASE__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("delete", DELETE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("delete!", DELETE__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("squeeze", SQUEEZE_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("squeeze!", SQUEEZE__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("tr", TR_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("tr!", TR__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("tr_s", TR_S_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("tr_s!", TR_S__SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("count", COUNT_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("sum", SUM_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("replace", REPLACE_SIG));
    // A method of its own, as in CRuby (`rb_str_replace`), and private
    // as every `initialize_copy` is: what fills the copy `dup` / `clone`
    // hand to a subclass's hooks (`kernel::blank_before_copy_hooks`).
    let init_copy_fid = globals.define_builtin(
        STRING_CLASS,
        builtin_sig("initialize_copy", REPLACE_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    globals.define_builtin_func(STRING_CLASS, "reverse", reverse, 0);
    globals.define_builtin_func(STRING_CLASS, "reverse!", reverse_, 0);
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("initialize", INITIALIZE_SIG).private(),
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
    globals.define_builtin(STRING_CLASS, builtin_sig("center", CENTER_SIG));
    globals.define_builtin(STRING_CLASS, builtin("next", next, 0).aliases(&["succ"]));
    globals.define_builtin(
        STRING_CLASS,
        builtin("next!", next_mut, 0).aliases(&["succ!"]),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin("encoding", super::encoding::str_encoding, 0)
            .inline(inline_gen2!(string_encoding_gen)),
    );
    globals.define_builtin_func(STRING_CLASS, "b", super::encoding::b, 0);
    globals.define_builtin(
        STRING_CLASS,
        builtin("encode", super::encoding::encode, 0)
            .max(2)
            .kw_rest(),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin("encode!", super::encoding::encode_, 0)
            .max(2)
            .kw_rest(),
    );
    globals.define_builtin(STRING_CLASS, builtin_sig("unpack1", UNPACK1_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("unpack", UNPACK_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("byteindex", BYTEINDEX_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("byterindex", BYTERINDEX_SIG));
    globals.define_builtin_func(STRING_CLASS, "to_c", to_c, 0);
    globals.define_builtin_func(STRING_CLASS, "to_r", to_r, 0);
    globals.define_builtin_func(STRING_CLASS, "dump", dump, 0);
    globals.define_builtin_func(STRING_CLASS, "undump", undump, 0);
    globals.define_builtin(STRING_CLASS, builtin_sig("scrub", SCRUB_SIG));
    globals.define_builtin(STRING_CLASS, builtin_sig("scrub!", SCRUB__SIG));
    globals.define_builtin_func(
        STRING_CLASS,
        "force_encoding",
        super::encoding::force_encoding,
        1,
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin("valid_encoding?", super::encoding::valid_encoding, 0)
            .inline(inline_gen2!(string_valid_encoding_gen)),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin("ascii_only?", super::encoding::ascii_only, 0)
            .inline(inline_gen2!(string_ascii_only_gen)),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("unicode_normalize", UNICODE_NORMALIZE_SIG),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("unicode_normalize!", UNICODE_NORMALIZE__SIG),
    );
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("unicode_normalized?", UNICODE_NORMALIZED_P_SIG),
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
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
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
fn add(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // CRuby `String#+` always returns a plain String, even for a String
    // subclass receiver — so build a fresh String rather than `dup`ing
    // (which would carry over the receiver's class). Coerce first:
    // `#to_str` re-enters Ruby, and the fresh copy would live only in a
    // Rust local across it.
    let other = arg0.coerce_to_rstring(vm, globals)?;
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
fn mul(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let count = match arg0.num2long(vm, globals)? {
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
    let _ = (vm, globals);
    Ok(string_hash(lfp.self_val()))
}

/// The number a Hash files a String key under (`Value::hash_value`),
/// which is a Fixnum.
fn string_hash(self_: Value) -> Value {
    Value::integer(self_.as_rstring_inner().hash_value())
}

///
/// ### String#inspect
///
/// - inspect -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/inspect.html]
#[monoruby_builtin]
fn inspect(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(crate::builtins::encoding::str_inspect(
        globals,
        lfp.self_val().as_rstring_inner(),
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

///
/// JIT `String#<=>` for a receiver that is exactly a `String`: a helper
/// (`JitContext::string_cmp3`) instead of the call. For two Strings the
/// helper compares the bytes itself, with no frame for the callee; an
/// argument of any other kind has it call `String#<=>` as the site would
/// have.
///
fn string_cmp3_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if recv_class != Some(CachedClass::STRING) || !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    let CallSiteInfo {
        dst, recv, args, ..
    } = *callsite;
    ctx.string_cmp3(state, ir, dst, recv, args, callsite.is_func_call());
    true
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
fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(Value::bool(string_eq_bool(
        vm,
        globals,
        lfp.self_val(),
        arg0,
    )?))
}

/// The full `String#==` predicate shared by `==`/`===`/`eql?`.
fn string_eq_bool(
    vm: &mut Executor,
    globals: &mut Globals,
    self_: Value,
    rhs: Value,
) -> Result<bool> {
    let lhs = self_.as_rstring_inner();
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
        let result = vm.eq_values_funcall(globals, rhs, self_)?;
        return Ok(result.as_bool());
    }
    Ok(false)
}

fn string_cmp(
    self_: Value,
    other: Value,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Option<std::cmp::Ordering>> {
    let lhs = self_.as_rstring_inner();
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

fn string_cmp2(
    self_val: Value,
    arg0: Value,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<std::cmp::Ordering> {
    match string_cmp(self_val, arg0, vm, globals)? {
        Some(ord) => Ok(ord),
        None => Err(crate::executor::op::cmperr(&globals.store, self_val, arg0)),
    }
}

///
/// ### String#<=>
///
/// - self <=> other -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn cmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(string_cmp(lfp.self_val(), arg0, vm, globals)?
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
fn casecmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs: Value,
) -> Result<Value> {
    let lhs = lfp.self_val();
    // CRuby returns nil if the receiver isn't string-like; otherwise
    // returns nil for any pair whose encodings can't be negotiated.
    let Some(rhs) = rhs.check_string_type(vm, globals)? else {
        return Ok(Value::nil());
    };
    Ok(string_casecmp(
        lhs.as_rstring_inner(),
        rhs.as_rstring_inner(),
    ))
}

/// `casecmp` of two Strings: nil when their encodings cannot be
/// negotiated, else the order of the bytes with ASCII letters folded.
fn string_casecmp(lhs: &RStringInner, rhs: &RStringInner) -> Value {
    if lhs.compatible_encoding(rhs).is_none() {
        return Value::nil();
    }
    let ord = lhs
        .iter()
        .map(|b| b.to_ascii_lowercase())
        .cmp(rhs.iter().map(|b| b.to_ascii_lowercase()));
    Value::from_ord(ord)
}

///
/// ### String#casecmp?
///
/// - casecmp?(other) -> true | false | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/casecmp=3f.html]
#[monoruby_builtin]
fn casecmp_p(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs: Value,
) -> Result<Value> {
    let lhs = lfp.self_val();
    // Two ASCII-only sides in UTF-8, US-ASCII or BINARY: always a
    // compatible pair, and folding is ASCII lowercasing.
    if let Some(r) = rhs.is_rstring_inner() {
        let l = lhs.as_rstring_inner();
        let plain = |e: crate::value::Encoding| {
            matches!(
                e,
                crate::value::Encoding::Utf8(_)
                    | crate::value::Encoding::UsAscii
                    | crate::value::Encoding::Ascii8
            )
        };
        if plain(l.encoding()) && plain(r.encoding()) && l.is_ascii_only() && r.is_ascii_only() {
            return Ok(Value::bool(l.as_bytes().eq_ignore_ascii_case(r.as_bytes())));
        }
    }
    let Some(rhs) = rhs.check_string_type(vm, globals)? else {
        return Ok(Value::nil());
    };
    let lhs_inner = lhs.as_rstring_inner();
    let rhs_inner = rhs.as_rstring_inner();
    // A pair no encoding can hold is nil, by `rb_enc_compatible`'s
    // rule — so a UTF-16 or dummy receiver against a UTF-8 argument.
    if lhs_inner.compatible_encoding(rhs_inner).is_none() {
        return Ok(Value::nil());
    }
    // `str_casecmp_p`: each side is folded on its own, in its own
    // encoding (`rb_str_downcase` with `:fold`), and the two results
    // are compared as `eql?` compares them. So the map is the
    // encoding's — Unicode folding where the encoding is a Unicode
    // one, the byte map of ISO-8859-1 and its like elsewhere — and an
    // ASCII-only side meets the other whatever its own encoding is
    // (`"ß".casecmp?("ss".b)`, #2788). Folding is case mapping, so a
    // side broken in an encoding with multi-byte characters is refused
    // with `rb_str_casemap`'s wording, the receiver first.
    casemap_mustnot_broken(&globals.store, lhs_inner)?;
    let lhs_folded = case_map(globals, lhs, CaseOp::Downcase, CaseMode::Fold)?;
    casemap_mustnot_broken(&globals.store, rhs_inner)?;
    let rhs_folded = case_map(globals, rhs, CaseOp::Downcase, CaseMode::Fold)?;
    Ok(Value::bool(lhs_folded == rhs_folded))
}

///
/// ### Comparable#<=
///
/// - self <= other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3c=3d.html]
#[monoruby_builtin]
fn le(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = string_cmp2(lfp.self_val(), arg0, vm, globals)?;
    Ok(Value::bool(ord != std::cmp::Ordering::Greater))
}

///
/// ### Comparable#<=
///
/// - self < other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3c.html]
#[monoruby_builtin]
fn lt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = string_cmp2(lfp.self_val(), arg0, vm, globals)?;
    Ok(Value::bool(ord == std::cmp::Ordering::Less))
}

///
/// ### Comparable#<=
///
/// - self >= other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3e=3d.html]
#[monoruby_builtin]
fn ge(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = string_cmp2(lfp.self_val(), arg0, vm, globals)?;
    Ok(Value::bool(ord != std::cmp::Ordering::Less))
}

///
/// ### Comparable#<=
///
/// - self > other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Comparable/i/=3e.html]
#[monoruby_builtin]
fn gt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = string_cmp2(lfp.self_val(), arg0, vm, globals)?;
    Ok(Value::bool(ord == std::cmp::Ordering::Greater))
}

///
/// ### Strring#<<
///
/// - self << other -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=3c=3c.html]
#[monoruby_builtin]
fn shl(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    shl_inner(vm, globals, lfp.self_val(), arg0)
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
/// receiver is detached in place via `runtime::str_detach_for_append` and the
/// String append retried, so `dup`ed receivers stay on the fast path. No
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
            crate::codegen::runtime::str_detach_for_append as *const () as u64,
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
fn rem(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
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
        vm.sprintf(globals, self_.as_rstring_inner(), &arguments)
    })
}

///
/// ### String#=~
///
/// - self =~ other -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/=3d=7e.html]
#[monoruby_builtin]
fn match_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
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

/// How many characters `String#[]` takes for its optional length: one
/// without it, none for a length it answers nil or "" for.
fn substr_char_len(len: Option<i64>) -> usize {
    match len {
        None => 1,
        Some(l) if l <= 0 => 0,
        Some(l) => l as usize,
    }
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
fn index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let lhs = self_.as_rstring_inner();
    let enc = lhs.encoding();
    if let Some(i) = arg0.try_fixnum() {
        // The length is converted before the receiver is read
        // (`rb_str_aref_m`: both `NUM2LONG`s, then `rb_str_substr`): its
        // `to_int` may change the receiver.
        let len = match arg1_ {
            Some(arg1) => Some(arg1.num2long(vm, globals)?),
            None => None,
        };
        let Some(r) = lhs.char_substr_range(i, substr_char_len(len)) else {
            return Ok(Value::nil());
        };
        if let Some(len) = len {
            match len {
                0 => return Ok(string_substring(self_, 0, 0)),
                i if i < 0 => return Ok(Value::nil()),
                _ => {}
            };
            // Zero-copy shared substring (CoW) for long enough slices.
            Ok(string_substring(self_, r.start, r.end))
        } else {
            if !r.is_empty() {
                Ok(string_substring(self_, r.start, r.end))
            } else {
                Ok(Value::nil())
            }
        }
    } else if let Some(info) = arg0.is_range() {
        // CRuby rejects `str[range, length]` — the length form only
        // pairs with an integer / Regexp first argument.
        if arg1_.is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                globals,
                arg0,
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
    } else if let Some(re) = arg0.is_regex() {
        // Second arg may be an Integer (group number) or a String/Symbol
        // (named capture group).
        if let Some(arg1) = arg1_ {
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
    } else if let Some(needle) = arg0.is_rstring_inner() {
        // `str[other_str, len]` is intentionally unsupported by CRuby.
        if arg1_.is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                globals,
                arg0,
                INTEGER_CLASS,
            ));
        }
        check_pattern_encoding_compat(&self_.as_rstring_inner(), arg0, globals)?;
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
        // No `#to_str` fallback: CRuby's `rb_str_aref` only takes an
        // Integer, a Range, a Regexp or a String that already *is* one,
        // and anything else is read by `NUM2LONG` (pinned by ruby/spec's
        // "doesn't call to_str on its argument") — `to_int` through
        // `rb_check_funcall`, a mismatch TypeError for one that answers
        // a non-Integer, a RangeError for a Bignum, and a message of
        // its own for nil.
        let i = arg0.num2long(vm, globals)?;
        let len = match arg1_ {
            Some(arg1) => Some(arg1.num2long(vm, globals)?),
            None => None,
        };
        let Some(r) = lhs.char_substr_range(i, substr_char_len(len)) else {
            return Ok(Value::nil());
        };
        if let Some(len) = len {
            match len {
                0 => return Ok(string_substring(self_, 0, 0)),
                i if i < 0 => return Ok(Value::nil()),
                _ => {}
            };
            Ok(Value::string_from_inner(RStringInner::from_encoding(
                &lhs[r], enc,
            )))
        } else {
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
/// A Regexp separator is matched here: CRuby's `rb_str_partition` is C,
/// so the `$~` its search sets lands on the *caller's* frame. Everything
/// else (a String, or an object with `to_str`) is
/// [`partition_by_string`], which touches no backref — as CRuby's
/// String arm does not either.
fn partition_main(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    sep: Value,
    from_end: bool,
) -> Result<Value> {
    let Some(re) = sep.is_regex() else {
        // CRuby's `get_pat_quoted` names the *Regexp* it wanted, where a
        // bare `StringValue` would say "no implicit conversion".
        // Any String, whatever its encoding says about its bytes — a
        // Shift_JIS or broken separator is still a String separator.
        let sep = sep.coerce_to_pattern_string(vm, globals)?;
        return partition_by_string(globals, self_val, sep, from_end);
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

/// `partition` / `rpartition` by a String separator (`rb_str_index` /
/// `rb_str_rindex`, then three `rb_str_subseq`): a byte search that only
/// accepts a hit on one of the receiver's character boundaries. Nothing
/// here runs Ruby, and `$~` is left alone.
fn partition_by_string(
    globals: &Globals,
    self_val: Value,
    sep: Value,
    from_end: bool,
) -> Result<Value> {
    let inner = self_val.as_rstring_inner();
    let sep_inner = sep.as_rstring_inner();
    check_string_encoding_compat(inner, sep_inner, globals)?;
    let len = inner.len();
    let hit = if from_end {
        char_aligned_search_bwd(inner, sep_inner, len)
    } else {
        char_aligned_search_fwd(inner, sep_inner, 0)
    };
    let part = |from: usize, to: usize| string_substring(self_val, from, to);
    Ok(Value::array_from_vec(match hit {
        Some(at) => vec![part(0, at), sep, part(at + sep_inner.len(), len)],
        None if from_end => vec![part(0, 0), part(0, 0), part(0, len)],
        None => vec![part(0, len), part(0, 0), part(0, 0)],
    }))
}

///
/// ### String#partition
///
/// - partition(sep) -> [String, String, String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/partition.html]
#[monoruby_builtin]
fn partition(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    partition_main(vm, globals, lfp.self_val(), arg0, false)
}

///
/// ### String#rpartition
///
/// - rpartition(sep) -> [String, String, String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/rpartition.html]
#[monoruby_builtin]
fn rpartition(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    partition_main(vm, globals, lfp.self_val(), arg0, true)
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
    arg0_val: Value,
    arg1: Value,
    arg2: Option<Value>,
) -> Result<Value> {
    // A frozen receiver is refused where `rb_str_update` refuses it
    // (`str_modify_keep_cr`): once the index, the replacement and their
    // encodings have been accepted, so that `"abc".freeze[9] = "x"` is the
    // IndexError and `"abc".freeze[0] = 1` the TypeError. The check sits
    // at each store below (`replace_byte_range`, and the write-back of the
    // `&str` path). The chilled-String warning stays here: it may run
    // Ruby (`Warning.warn`), which nothing past the conversion of the
    // replacement may do.
    lfp.self_val().warn_chilled_mutation(vm, globals)?;
    // The replacement String's encoding must be compatible with the
    // receiver before any of the index-resolution work runs. CRuby
    // raises `Encoding::CompatibilityError` here, ahead of the
    // index/range/regex match-or-error.
    let replacement_val = if arg2.is_some() { arg2.unwrap() } else { arg1 };
    check_replacement_encoding_compat(globals, lfp.self_val(), replacement_val)?;
    let arg1_opt = arg2.map(|_| arg1);
    let arg_val = if arg1_opt.is_some() {
        arg2.unwrap()
    } else {
        arg1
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
    // `get_range` walks the receiver's declared encoding (O(1) on a
    // single-byte-optimizable one) and `bytesplice_with` settles the
    // result's encoding and code range from the two operands, so the
    // receiver is spliced in place whatever it holds. (A valid UTF-8
    // receiver used to be rebuilt through a Rust `String`: two copies
    // and three scans of the whole receiver for one `s[i] = c`, #2658.)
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
    Ok(arg_val)
}

/// CRuby's `rb_str_update_1` IndexError for an Integer index outside
/// the receiver.
fn index_out_of_string(idx: i64) -> MonorubyErr {
    MonorubyErr::indexerr(format!("index {idx} out of string"))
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
    // The capture may be named (a String or a Symbol), as in `String#[]`
    // and `slice!`; `rb_str_subpat_set` resolves the name against the
    // match it just made (`rb_reg_backref_number`), so an unknown name
    // is reported only when the pattern matched.
    let name = nth_arg.and_then(|nth| match nth.is_rstring_inner() {
        Some(name) => Some(name.as_bytes().to_vec()),
        None => nth
            .try_symbol()
            .map(|sym| sym.with_ident_name(|name, _| name.as_bytes().to_vec())),
    });
    if let Some(name) = name {
        let members = re.get_group_members(&name);
        if members.is_empty() {
            return Err(MonorubyErr::indexerr(format!(
                "undefined group name reference: {}",
                String::from_utf8_lossy(&name)
            )));
        }
        // The rightmost matched group sharing the name; when none took
        // part in the match, the last of them is the one reported.
        return members
            .iter()
            .rev()
            .find_map(|&idx| spans.get(idx as usize).copied().flatten())
            .ok_or_else(|| group_not_matched(*members.last().unwrap() as usize));
    }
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
        None => Err(group_not_matched(idx)),
    }
}

/// `rb_str_subpat_set`'s IndexError for a group that exists and took no
/// part in the match.
fn group_not_matched(group: usize) -> MonorubyErr {
    MonorubyErr::indexerr(format!("regexp group {group} not matched"))
}

/// Splice *subst* over `start..end` of *self_val*, which must not be
/// frozen: the check is here, at the store, for the callers that settle
/// where the store goes first (`String#[]=`).
fn replace_byte_range(
    globals: &Globals,
    mut self_val: Value,
    start: usize,
    end: usize,
    subst: &RStringInner,
) -> Result<()> {
    self_val.ensure_not_frozen(&globals.store)?;
    // `s[i] = s`, `s.prepend(s)`: the splice may reallocate the buffer
    // the replacement would be read from, so it reads a copy.
    let snapshot;
    let subst = if std::ptr::eq(subst, self_val.as_rstring_inner()) {
        snapshot = subst.clone();
        &snapshot
    } else {
        subst
    };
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
fn start_with(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] prefixes: &[Value],
) -> Result<Value> {
    let self_ = lfp.self_val();
    string_start_with(vm, globals, self_.as_rstring_inner(), self_, prefixes)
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
            // `rb_reg_start_with_p` matches at the start only (an
            // anchored match), so a match further on is no match and
            // leaves `$~` nil.
            if re.find_spans_at(&subject, 0, &mut region)? {
                let spans = spans_of(&region);
                // A Symbol receiver has no String for `$~` to be a match
                // over until one matches.
                let owner = match owner.is_rstring_inner() {
                    Some(_) => owner,
                    None => Value::string_from_inner(self_inner.clone()),
                };
                save_spans(vm, &subject, &spans, owner, MatchOrigin::Regexp(*v));
                return Ok(Value::bool(true));
            }
            vm.clear_capture_special_variables();
            continue;
        }
        let converted;
        let arg_inner = match v.is_rstring_inner() {
            Some(inner) => inner,
            None => {
                converted = coerce_to_rstring_inner(v, vm, globals)?;
                &converted
            }
        };
        // Read after the conversion, whose `to_str` may have changed the
        // receiver (`rb_str_start_with`'s `StringValue` comes first).
        if starts_with_string(self_inner, arg_inner, globals)? {
            return Ok(Value::bool(true));
        }
    }
    Ok(Value::bool(false))
}

/// Whether `self_inner` starts with the String `prefix`: its bytes, ending
/// on one of the receiver's character boundaries. An error only for two
/// encodings that cannot be compared (`rb_enc_check`).
fn starts_with_string(
    self_inner: &RStringInner,
    prefix: &RStringInner,
    globals: &Globals,
) -> Result<bool> {
    let self_enc = self_inner.encoding();
    let self_bytes = self_inner.as_bytes();
    if self_enc != prefix.encoding() {
        check_encoding_compat(self_enc, self_bytes, prefix, globals)?;
    }
    let prefix = prefix.as_bytes();
    Ok(self_bytes.starts_with(prefix)
        && (self_inner.is_known_single_byte()
            || enc_prefix_boundary(self_enc, self_bytes, prefix.len())))
}

///
/// ### String#end_with?
///
/// - end_with?(*strs) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/end_with=3f.html]
#[monoruby_builtin]
fn end_with(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] suffixes: &[Value],
) -> Result<Value> {
    let self_ = lfp.self_val();
    string_end_with(vm, globals, self_.as_rstring_inner(), suffixes)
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
        let converted;
        let arg_inner = match v.is_rstring_inner() {
            Some(inner) => inner,
            None => {
                converted = coerce_to_rstring_inner(v, vm, globals)?;
                &converted
            }
        };
        // Read after the conversion, as `start_with?` does.
        if ends_with_string(self_inner, arg_inner, globals)? {
            return Ok(Value::bool(true));
        }
    }
    Ok(Value::bool(false))
}

/// Whether `self_inner` ends with the String `suffix`, as
/// [`starts_with_string`] answers for a prefix.
fn ends_with_string(
    self_inner: &RStringInner,
    suffix: &RStringInner,
    globals: &Globals,
) -> Result<bool> {
    let self_enc = self_inner.encoding();
    let self_bytes = self_inner.as_bytes();
    if self_enc != suffix.encoding() {
        check_encoding_compat(self_enc, self_bytes, suffix, globals)?;
    }
    let suffix = suffix.as_bytes();
    Ok(self_bytes.ends_with(suffix)
        && (self_inner.is_known_single_byte()
            || enc_char_boundary(self_enc, self_bytes, self_bytes.len() - suffix.len())))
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
fn include_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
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

/// The byte length `suffix` deletes from `self_val`, zero when it
/// deletes nothing.
///
/// `deleted_suffix_length`: a suffix that is broken in its own encoding
/// deletes nothing, before the encodings are compared; one that would
/// cut a character in half deletes nothing either.
fn deleted_suffix_length(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    suffix: Value,
) -> Result<usize> {
    let suffix = replacement_string(vm, globals, suffix)?;
    // Read after the conversion, whose `to_str` may have changed the
    // receiver.
    let inner = self_val.as_rstring_inner();
    let suffix_inner = suffix.as_rstring_inner();
    if !suffix_inner.is_valid_encoding() {
        return Ok(0);
    }
    let self_enc = inner.encoding();
    let self_bytes = inner.as_bytes();
    check_encoding_compat(self_enc, self_bytes, suffix_inner, globals)?;
    let suffix_bytes = suffix_inner.as_bytes();
    if self_bytes.ends_with(suffix_bytes)
        && (inner.is_known_single_byte()
            || enc_char_boundary(self_enc, self_bytes, self_bytes.len() - suffix_bytes.len()))
    {
        return Ok(suffix_bytes.len());
    }
    Ok(0)
}

///
/// ### String#delete_suffix
///
/// - delete_suffix(suffix) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/delete_suffix.html]
#[monoruby_builtin]
fn delete_suffix(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let cut = deleted_suffix_length(vm, globals, self_, arg0)?;
    let len = self_.as_rstring_inner().len();
    Ok(string_substring(self_, 0, len - cut))
}

///
/// ### String#delete_suffix!
///
/// - delete_suffix!(suffix) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/delete_suffix=21.html]
#[monoruby_builtin]
fn delete_suffix_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // A frozen receiver raises whether or not the suffix matches.
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_ = lfp.self_val();
    let cut = deleted_suffix_length(vm, globals, self_, arg0)?;
    // Deleting nothing is "no change", not a successful deletion.
    if cut == 0 {
        return Ok(Value::nil());
    }
    let inner = self_.as_rstring_inner();
    let rest = RStringInner::from_substring(inner, 0, inner.len() - cut);
    self_.replace_with_inner(rest);
    Ok(self_)
}

///
/// ### String#prepend
///
/// - prepend(*others) -> self
///
/// `rb_str_prepend_multi`: one argument is spliced in at the front
/// (`rb_str_update(str, 0, 0, arg)`); several are gathered into one head
/// first, since splicing them one at a time would re-read an argument
/// that *is* the receiver after it has grown (`s.prepend(s, s)`).
#[monoruby_builtin]
fn prepend(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    // `str_modifiable` comes first, whatever the arguments are.
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_ = lfp.self_val();
    match args.len() {
        0 => {}
        1 => {
            let head = replacement_string(vm, globals, args[0])?;
            check_replacement_encoding_compat(globals, self_, head)?;
            replace_byte_range(globals, self_, 0, 0, head.as_rstring_inner())?;
        }
        _ => vm.with_temp_scope(|vm| {
            let head = Value::string_from_inner(RStringInner::from_encoding(b"", Encoding::UTF8));
            vm.temp_push(head);
            for &arg in args {
                let part = replacement_string(vm, globals, arg)?;
                shl_inner(vm, globals, head, part)?;
            }
            check_replacement_encoding_compat(globals, self_, head)?;
            replace_byte_range(globals, self_, 0, 0, head.as_rstring_inner())
        })?,
    }
    Ok(self_)
}

///
/// ### String#concat
///
/// - concat(*others) -> self
///
/// `rb_str_concat_multi`: one argument is `<<`; several are gathered
/// into a buffer first and appended in one go, so an argument that *is*
/// the receiver contributes the value it had on entry (`s.concat(s, s)`
/// triples it). The buffer carries the receiver's encoding, so that a
/// codepoint argument is read as it would have been against the
/// receiver.
#[monoruby_builtin]
fn concat(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    let self_ = lfp.self_val();
    if args.len() == 1 {
        return shl_inner(vm, globals, self_, args[0]);
    }
    // `str_modifiable` comes first, whatever the arguments are.
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    if args.is_empty() {
        return Ok(self_);
    }
    vm.with_temp_scope(|vm| {
        let buf = Value::string_from_inner(RStringInner::from_encoding(
            b"",
            self_.as_rstring_inner().encoding(),
        ));
        vm.temp_push(buf);
        for &arg in args {
            shl_inner(vm, globals, buf, arg)?;
        }
        shl_inner(vm, globals, self_, buf)
    })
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
    arg0: Value,
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let Some(len) = deleted_prefix_length(vm, globals, inner, arg0)? else {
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
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    let len = deleted_prefix_length(vm, globals, inner, arg0)?.unwrap_or(0);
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
        _ if let Some(trail) = trail_class(enc) => {
            // A byte that cannot continue a character is its own head:
            // the scan below would not move.
            if !trail.contains(&bytes[pos]) {
                return true;
            }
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
    char_aligned_search_from(inner, needle, from, 0)
}

/// [`char_aligned_search_fwd`] for a walk that looks for one match
/// after another: `head` is a character head at or before `from` that
/// the caller knows — the end of its previous match, or the character
/// after it — so a walked encoding is walked from there and not from
/// the start of the receiver again, which made a `gsub` over it
/// quadratic. The heads are the ones a walk from 0 finds, also in a
/// broken receiver: `head` is on that walk, being where a match of
/// whole characters that started on it ended.
fn char_aligned_search_from(
    inner: &RStringInner,
    needle: &RStringInner,
    from: usize,
    head: usize,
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
    let mut head = head;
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
fn split(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    // Non-UTF-8 receiver + empty String separator: split into
    // characters via the encoding-aware iterator (the generic path
    // below needs a `&str`, which would error for EUC-JP/Shift_JIS).
    if let Some(recv) = self_.is_rstring_inner()
        && !recv.encoding().is_utf8_compatible()
        && let Some(a0) = arg0
        && let Some(sep_inner) = a0.is_rstring_inner()
        && sep_inner.as_bytes().is_empty()
    {
        mustnot_broken(&recv)?;
        let lim = if let Some(a1) = arg1_ {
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
    let limit_given = arg1_.is_some();
    let lim: i64 = if let Some(arg1) = arg1_ {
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
    let sep_val = match arg0 {
        Some(v) if !v.is_nil() => Some(v),
        _ => Some(globals.fs()).filter(|fs| !fs.is_nil()),
    };
    let sep = match arg0 {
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
    // An empty receiver is compatible with a separator in any encoding
    // (`rb_enc_check`) and has nothing to split. The regexp a wide String
    // separator is searched as would refuse the pair (#2831).
    if matches!(sep, SepKind::Re(_, false)) && self_.as_rstring_inner().as_bytes().is_empty() {
        return Ok(match lfp.block() {
            Some(_) => self_,
            None => Value::array_empty(),
        });
    }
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

    // An ASCII separator in an ASCII-compatible receiver whose every
    // byte position is a character head for an ASCII byte (one byte per
    // character, or UTF-8): its hits are found in the raw bytes and the
    // fields are cut from the receiver itself, as views or short copies.
    // The general walk below goes through the receiver's text view, a
    // surrogate copy of the whole receiver when it is BINARY with 8-bit
    // content, and copies each field out and back again (#2579).
    if let SepKind::Str(seps) = &sep
        && seps.is_ascii()
        && split_enc.is_ascii_compatible()
        && crate::value::mbc_walker(split_enc).is_none()
    {
        let fields =
            split_ascii_str_ranges(&self_.as_rstring_inner(), seps.as_bytes(), lim, limit_given);
        let trailing = fields.trailing;
        let out: Vec<Value> = fields
            .ranges
            .into_iter()
            .map(|r| string_substring(self_, r.start, r.end))
            .collect();
        return match lfp.block() {
            Some(bh) => {
                let sep = sep_string.map(|sep| (sep, trailing));
                split_yield(vm, globals, bh, out, lim == 0, self_, sep)?;
                Ok(lfp.self_val())
            }
            None => Ok(Value::array_from_vec(out)),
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

/// The fields [`split`] cuts with a non-empty ASCII String separator,
/// as byte ranges of the receiver, and whether the last one is the
/// trailing field (the rest after the last hit, after which CRuby does
/// not check the separator). The same walk as `split`'s general String
/// case — `split_string` in CRuby — over raw bytes, for a receiver in
/// which no hit of an ASCII separator can land inside a character.
struct SplitFields {
    ranges: Vec<std::ops::Range<usize>>,
    trailing: bool,
}

fn split_ascii_str_ranges(
    inner: &RStringInner,
    sep: &[u8],
    lim: i64,
    limit_given: bool,
) -> SplitFields {
    let hay = inner.as_bytes();
    let len = hay.len();
    let finder = memchr::memmem::Finder::new(sep);
    let mut ranges = Vec::new();
    // `ec` >= 0 holds empty fields back until a non-empty one follows,
    // so trailing empties are dropped (the default limit); < 0 keeps
    // every field.
    let mut ec: i64 = if lim == 0 { 0 } else { -1 };
    let mut push = |ranges: &mut Vec<std::ops::Range<usize>>, r: std::ops::Range<usize>| {
        if ec >= 0 && r.is_empty() {
            ec += 1;
            return;
        }
        for _ in 0..ec.max(0) {
            ranges.push(r.start..r.start);
        }
        ec = ec.min(0);
        ranges.push(r);
    };
    let mut i: i64 = if limit_given { 1 } else { 0 };
    let mut from = 0usize;
    while let Some(rel) = finder.find(&hay[from..]) {
        let pos = from + rel;
        push(&mut ranges, from..pos);
        from = pos + sep.len();
        if lim > 0 {
            i += 1;
            if lim <= i {
                break;
            }
        }
    }
    let trailing = len > 0 && (lim > 0 || len > from || lim < 0);
    if trailing {
        push(&mut ranges, from..len);
    }
    SplitFields { ranges, trailing }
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
fn slice_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    mut arg0: Value,
    mut arg1: Option<Value>,
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    fn slice_sub(mut self_val: Value, mut lhs: String, r: std::ops::Range<usize>) -> Value {
        // Both halves keep the receiver's encoding (US-ASCII, UTF8-MAC),
        // whatever view the cut was made on.
        let enc = self_val.as_rstring_inner().encoding();
        let res = Value::string_from_inner(RStringInner::from_encoding_scanned(
            lhs[r.clone()].as_bytes(),
            enc,
        ));
        lhs.replace_range(r, "");
        *self_val.as_rstring_inner_mut() = RStringInner::from_encoding_scanned(lhs.as_bytes(), enc);
        res
    }
    let self_ = lfp.self_val();
    // An index or length that is not an Integer yet is converted before
    // the receiver is read, as `rb_str_slice_bang` does (`NUM2LONG` on
    // both, then the cut): its `to_int` may change the receiver. A
    // Regexp, a Range or a lone String keep their own routes below.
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
            Ok(slice_sub(lfp.self_val(), lhs, r))
        } else {
            let r = get_range(&lhs, index, 1);
            if !r.is_empty() {
                Ok(slice_sub(lfp.self_val(), lhs, r))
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
        Ok(slice_sub(lfp.self_val(), lhs, r))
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
            Ok(slice_sub(lfp.self_val(), lhs, r))
        } else {
            let r = get_range(&lhs, index, 1);
            if !r.is_empty() {
                Ok(slice_sub(lfp.self_val(), lhs, r))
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
fn ascii_char_bytes(enc: Encoding, ch: u8) -> SmallVec<[u8; 4]> {
    match enc {
        Encoding::Utf16Be => SmallVec::from_buf_and_len([0, ch, 0, 0], 2),
        Encoding::Utf16Le => SmallVec::from_buf_and_len([ch, 0, 0, 0], 2),
        Encoding::Utf32Be => SmallVec::from_buf([0, 0, 0, ch]),
        Encoding::Utf32Le => SmallVec::from_buf([ch, 0, 0, 0]),
        _ => SmallVec::from_buf_and_len([ch, 0, 0, 0], 1),
    }
}

fn chomp_byte_end(bytes: &[u8], rs: &[u8], enc: Encoding) -> usize {
    // The line terminators, spelled in the receiver's encoding: the
    // separator reaching here is the ASCII default (`$/`), and CRuby
    // matches it as a *character* — `"abc\r\n".encode("utf-32be")`
    // chomps to `"abc"`, not to a stray `\0\0\0`.
    let nl = ascii_char_bytes(enc, b'\n');
    let cr = ascii_char_bytes(enc, b'\r');
    // Where the last character before `end` starts, when it is `pat`
    // (one of the two terminators, so one code unit). In UTF-16 /
    // UTF-32 that is the last whole code unit: bytes left over behind
    // it belong to it (`rb_enc_left_char_head`), so they go with a
    // terminator and hide nothing in front of them.
    let unit = enc.unit_width();
    let last_is = |end: usize, pat: &[u8]| -> Option<usize> {
        let head = end.checked_sub(unit)? / unit * unit;
        (bytes[head..head + unit] == *pat).then_some(head)
    };
    if rs.is_empty() {
        // Paragraph mode: every trailing `\n`, each with the `\r` in
        // front of it.
        let mut end = bytes.len();
        while let Some(head) = last_is(end, &nl) {
            end = last_is(head, &cr).unwrap_or(head);
        }
        end
    } else if rs == b"\n" {
        // Default: remove ONE trailing `\r\n` / `\n` / `\r`.
        let end = bytes.len();
        let end = last_is(end, &nl).unwrap_or(end);
        last_is(end, &cr).unwrap_or(end)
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
fn chomp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let rs_owned;
    let rs_bytes: &[u8] = if let Some(arg0) = &arg0 {
        if arg0.is_nil() {
            // `chomp(nil)` returns a copy of `self` per CRuby — never
            // the same instance, even when there's nothing to strip —
            // and a String whatever the receiver's class is
            // (`str_duplicate(rb_cString, str)`, #2789).
            return Ok(string_whole(lfp.self_val()));
        }
        rs_owned = arg0.coerce_to_rstring(vm, globals)?;
        rs_owned.as_bytes()
    } else {
        // No argument: the separator defaults to `$/` (itself "\n"
        // unless reassigned). `$/ = nil` means "never chomp".
        {
            let v = globals.rs();
            if v.is_nil() {
                return Ok(string_whole(lfp.self_val()));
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
    let Some(rs_bytes) = chomp_separator(globals, &inner, &rs_owned, rs_bytes)? else {
        return Ok(string_whole(self_));
    };
    let new_end = chomp_byte_end(inner.as_bytes(), rs_bytes, inner.encoding());
    // Zero-copy shared substring (CoW) for long enough results.
    Ok(string_substring(self_, 0, new_end))
}

/// All of the receiver as a new String — what `#chomp` answers when
/// it removes nothing (`rb_str_subseq(str, 0, len)`) and `#tr` when it
/// translates nothing: a String for an instance of a subclass too,
/// with the receiver's bytes and encoding.
fn string_whole(self_: Value) -> Value {
    let len = self_.as_rstring_inner().len();
    string_substring(self_, 0, len)
}

/// The separator tests `chompped_length` runs before it compares any
/// bytes, answering the separator [`chomp_byte_end`] is to look for —
/// `None` when nothing is chomped at all.
///
/// A separator that is the one character `"\n"` *in its own encoding*
/// asks for the default chomp (`\n`, `\r\n` or `\r`, as characters
/// of the receiver) and is not checked against the receiver's
/// encoding: `"abc\r\n".chomp("\n".encode("UTF-16LE"))` is `"abc"`
/// (#2789). Past that shortcut the two have to meet, and a separator
/// broken in its own encoding chomps nothing — `"\x81A".chomp("A")` in
/// Shift_JIS keeps its trail byte, and so does
/// `"A\xA1".chomp("\xA1")` in US-ASCII (#1458).
fn chomp_separator<'a>(
    globals: &mut Globals,
    inner: &RStringInner,
    rs: &RStringInner,
    rs_bytes: &'a [u8],
) -> Result<Option<&'a [u8]>> {
    // A separator longer than the receiver is asked nothing.
    if rs_bytes.len() > inner.as_bytes().len() {
        return Ok(Some(rs_bytes));
    }
    let rs_enc = rs.encoding();
    let width = rs_enc.unit_width();
    let newline = if width == 1 {
        rs_bytes == b"\n"
    } else {
        rs_bytes.len() == width
            && crate::value::rvalue::unicode_unit_at(rs_bytes, 0, rs_enc) == Some(u32::from(b'\n'))
    };
    if newline {
        return Ok(Some(b"\n"));
    }
    check_string_encoding_compat(inner, rs, globals)?;
    Ok(rs.is_valid_encoding().then_some(rs_bytes))
}

///
/// ### String#chomp!
///
/// - chomp!(rs = $/) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/chomp.html]
#[monoruby_builtin]
fn chomp_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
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
    let Some(rs_bytes) = chomp_separator(globals, &inner, &rs_owned, rs_bytes)? else {
        return Ok(Value::nil());
    };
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
    args: &[Value],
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
    // on the temp stack.
    vm.with_temp_scope(|vm| {
        let mut strs = Vec::with_capacity(args.len());
        for a in args.iter() {
            let s = a.coerce_to_rstring(vm, globals)?.as_val();
            vm.temp_push(s);
            strs.push(s);
        }
        let inner = self_val.as_rstring_inner();
        strip_selector_offsets_str(vm, globals, inner, &strs, left, right)
    })
}

/// [`strip_selector_offsets`] once every selector is a String: nothing
/// here runs Ruby, so the slices of `inner` it takes stay valid.
fn strip_selector_offsets_str(
    vm: &mut Executor,
    globals: &mut Globals,
    inner: &RStringInner,
    args: &[Value],
    left: bool,
    right: bool,
) -> Result<(usize, usize)> {
    if inner.as_bytes().is_empty() {
        empty_receiver_sets(vm, globals, inner.encoding(), args)?;
        return Ok((0, 0));
    }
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

///
/// The sets of `squeeze` / `count` / `strip` when the receiver is empty. There is
/// nothing to walk, but `rb_str_squeeze_bang` and `rb_str_count` still
/// convert, check and parse each set, and `rb_enc_check` against an
/// empty String answers the *set's* encoding (the receiver's when the
/// set is empty, or is 7-bit and the receiver ASCII-compatible): no set
/// is incompatible, each is read in its own encoding, and a bad one is
/// still an error — `"".squeeze("あ".encode("EUC-JP"))` is "", and
/// `"".count("z-a".encode("UTF-16LE"))` is the invalid range (#2803).
///
fn empty_receiver_sets(
    vm: &mut Executor,
    globals: &mut Globals,
    recv_enc: crate::value::Encoding,
    args: &[Value],
) -> Result<()> {
    for arg in args.iter() {
        let set_val = arg.coerce_to_rstring(vm, globals)?.as_val();
        let set = set_val.as_rstring_inner();
        let enc = if set.as_bytes().is_empty()
            || (recv_enc.is_ascii_compatible() && set.is_ascii_only())
        {
            recv_enc
        } else {
            set.encoding()
        };
        if matches!(enc, crate::value::Encoding::Utf8(_)) || enc.is_utf8_compatible() {
            Charset::parse(&tr_set_view(vm, globals, set_val)?)?;
        } else {
            CpCharset::parse(&set_codepoints(enc, set)?)?;
        }
    }
    Ok(())
}

fn check_selector_encodings(globals: &Globals, recv: &RStringInner, args: &[Value]) -> Result<()> {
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
fn strip(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    let self_val = lfp.self_val();
    let (new_start, new_end) = if args.is_empty() {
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
fn strip_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_val = lfp.self_val();
    let (new_start, new_end) = if args.is_empty() {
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
fn rstrip(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    let self_val = lfp.self_val();
    let (start, new_end) = if args.is_empty() {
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
fn rstrip_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    check_dummy_enc(&globals.store, &lfp.self_val().as_rstring_inner())?;
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_val = lfp.self_val();
    let (start, new_end) = if args.is_empty() {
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
fn lstrip(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    let self_val = lfp.self_val();
    let (new_start, end) = if args.is_empty() {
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
fn lstrip_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let self_val = lfp.self_val();
    let (new_start, end) = if args.is_empty() {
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
    require_sub_block_or_replacement(lfp.try_arg(1), lfp.block(), "sub")?;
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
            let (res, _) = sub_main(
                vm,
                globals,
                copy,
                lfp.arg(0),
                lfp.try_arg(1),
                lfp.block(),
                false,
            )?;
            Ok(Value::string_from_inner(res))
        });
    }
    let (res, _) = sub_main(
        vm,
        globals,
        self_,
        lfp.arg(0),
        lfp.try_arg(1),
        lfp.block(),
        false,
    )?;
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
    require_sub_block_or_replacement(lfp.try_arg(1), lfp.block(), "sub!")?;
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_ = lfp.self_val();
    let (res, changed) = sub_main(
        vm,
        globals,
        self_,
        lfp.arg(0),
        lfp.try_arg(1),
        lfp.block(),
        true,
    )?;
    // The Ruby that ran meanwhile — a `to_str`, the block, the Hash's
    // default — may have frozen the receiver (`str_modifiable` after
    // the pattern is converted, `rb_check_frozen` after the block).
    self_.ensure_not_frozen(&globals.store)?;
    self_.replace_with_inner(res);
    let res = if changed { self_ } else { Value::nil() };
    Ok(res)
}

/// `String#sub` / `#sub!` requires either a block or a replacement
/// argument. CRuby raises `ArgumentError: wrong number of arguments
/// (given 1, expected 2)` when neither is supplied.
fn require_sub_block_or_replacement(
    arg1: Option<Value>,
    bh: Option<BlockHandler>,
    _name: &str,
) -> Result<()> {
    if arg1.is_none() && bh.is_none() {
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
fn single_ascii_byte_set(args: &[Value], recv: &RStringInner) -> Option<u8> {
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
    let rep = replacement.is_rstring_inner()?;
    if memchr::memchr(b'\\', rep.as_bytes()).is_some() {
        return None;
    }
    string_pattern_splice(vm, self_val, pattern, rep, all)
}

/// `sub` / `gsub` with a String pattern and a Hash that runs no Ruby
/// between two matches — CRuby's `FAST_MAP`: the hash's `default` is
/// still the builtin and it has no default proc. Every match of a
/// String pattern is the pattern's own bytes, so every lookup is the
/// same one; when what it yields is a String or nil (a miss answers the
/// stored default), the walk is [`string_pattern_splice`]'s with that
/// String put in as it is, backslashes included. `None`: the value
/// would need its `to_s`, or one of [`string_pattern_splice`]'s own
/// reasons; nothing observable has happened by then.
fn string_pattern_replace_plain_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    pattern: Value,
    hash_val: Value,
    all: bool,
) -> Result<Option<(RStringInner, bool)>> {
    let hash = Hashmap::new(hash_val);
    if hash.defalut_proc().is_some()
        || !super::hash::hash_default_is_builtin(&globals.store, hash_val.class())
    {
        return Ok(None);
    }
    // The key CRuby cuts from the receiver: the match's bytes in the
    // receiver's encoding. A String key probes without running Ruby.
    let key = Value::string_from_inner(RStringInner::from_encoding(
        pattern.as_rstring_inner().as_bytes(),
        self_val.as_rstring_inner().encoding(),
    ));
    let value = match hash.get(key, vm, globals)? {
        Some(value) => value,
        None => hash.defalut_value().unwrap_or_default(),
    };
    let empty;
    let rep = if value.is_nil() {
        empty = RStringInner::from_str_scanned("");
        &empty
    } else if let Some(rep) = value.is_rstring_inner() {
        rep
    } else {
        return Ok(None);
    };
    Ok(string_pattern_splice(vm, self_val, pattern, rep, all))
}

/// The walk of [`string_pattern_replace`]: every match of `pattern`
/// (the first only unless `all`) replaced by `rep`'s bytes as they are.
fn string_pattern_splice(
    vm: &mut Executor,
    self_val: Value,
    pattern: Value,
    rep: &RStringInner,
    all: bool,
) -> Option<(RStringInner, bool)> {
    let recv = self_val.is_rstring_inner()?;
    let pat = pattern.is_rstring_inner()?;
    let enc = recv.encoding();
    // A 7-bit piece merges into an ASCII-compatible receiver and keeps
    // its encoding; a UTF-16 / UTF-32 receiver takes only its own.
    let mergeable =
        |s: &RStringInner| s.encoding() == enc || (enc.is_ascii_compatible() && s.is_ascii_only());
    // An empty pattern goes with any receiver (`rb_enc_check`).
    if !pat.is_valid_encoding() || !(pat.is_empty() || mergeable(&pat)) || !mergeable(&rep) {
        return None;
    }
    let needle = pat.as_bytes();
    let rep_bytes = rep.as_bytes();
    let hay = recv.as_bytes();
    let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(hay.len());
    let mut last = 0usize;
    let mut last_hit = None;
    if needle.is_empty() {
        // `rb_str_index` finds the empty pattern wherever the search
        // starts, and `str_gsub` starts the next one a step further on
        // ([`enc_fast_mbclen`]), which in a broken receiver is not
        // always a character head (#2736).
        let mut hit = 0usize;
        loop {
            out.extend_from_slice(&hay[last..hit]);
            out.extend_from_slice(rep_bytes);
            last = hit;
            last_hit = Some(hit);
            if !all || hit >= hay.len() {
                break;
            }
            hit += enc_fast_mbclen(enc, hay, hit);
        }
    } else if aligned_by_construction(&recv) {
        // A byte search is the aligned search, and the shared `Finder`
        // walk is kept.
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
        while let Some(hit) = char_aligned_search_from(&recv, &pat, from, from) {
            out.extend_from_slice(&hay[last..hit]);
            out.extend_from_slice(rep_bytes);
            last = hit + needle.len();
            last_hit = Some(hit);
            if !all {
                break;
            }
            from = last;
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

/// CRuby's `rb_enc_fast_mbclen` (Onigmo's `onigenc_mbclen`), the step
/// `str_gsub` takes over the receiver after an empty match: a whole
/// character, one byte where no character starts, and all that is left
/// of a sequence the end of the String cut short. So the bytes of
/// `"\xE3\x81"` are stepped one by one when another character follows
/// them and together when nothing does (#2736). `pos` is inside `bytes`.
fn enc_fast_mbclen(enc: Encoding, bytes: &[u8], pos: usize) -> usize {
    let rest = bytes.len() - pos;
    match crate::value::precise_mbclen(enc, bytes, pos) {
        PreciseLen::Char(n) => n.min(rest),
        PreciseLen::NeedMore => rest,
        PreciseLen::Invalid => 1,
    }
}

/// What `sub` / `gsub` put in place of a match of a String pattern when
/// they were given no replacement String.
#[derive(Clone, Copy)]
enum MatchAnswer {
    /// What the block answers. It is handed the pattern object itself
    /// (`match0 = pat` in CRuby's `str_gsub` and `rb_str_sub_bang`), not
    /// a String cut from the receiver (#2731).
    Block(BlockHandler),
    /// `hash[matched]`, the key cut from the receiver.
    Hash(Value),
}

impl MatchAnswer {
    /// The String that replaces a match: `rb_obj_as_string` of what the
    /// block (`data`, when the caller has resolved it) or the lookup of
    /// `key()` answered. The `to_s` is Ruby as the block is, so the
    /// caller checks the receiver (`str_mod_check`) after this, as
    /// CRuby does.
    fn get(
        self,
        vm: &mut Executor,
        globals: &mut Globals,
        data: Option<&ProcData>,
        pattern: Value,
        key: impl FnOnce() -> Value,
    ) -> Result<Value> {
        let answer = match (self, data) {
            (MatchAnswer::Block(_), Some(data)) => vm.invoke_block(globals, data, &[pattern])?,
            (MatchAnswer::Block(bh), None) => vm.invoke_block_once(globals, bh, &[pattern])?,
            (MatchAnswer::Hash(hash), _) => hash_replacement_value(vm, globals, hash, key())?,
        };
        vm.obj_as_string(globals, answer)
    }
}

/// Whether a byte search over `recv` cannot land inside a character:
/// no character has an interior — an ASCII-only or valid-UTF-8 receiver
/// included, since a UTF-8 lead byte never equals a continuation byte.
fn aligned_by_construction(recv: &RStringInner) -> bool {
    let enc = recv.encoding();
    recv.is_ascii_only()
        || !enc_has_interior(enc)
        || (enc.is_utf8_compatible() && recv.is_valid_encoding())
}

/// One search of CRuby's `rb_pat_search0` for a String pattern
/// (`rb_str_index`): the first match of `needle` in `hay` at or after
/// `from` that starts on a character head — in Shift_JIS the second
/// byte of `"\x83A"` is no `A`. The empty pattern is found where the
/// search starts. `finder` is the prebuilt byte search for a receiver
/// that is [`aligned_by_construction`].
fn string_pattern_search(
    hay: &RStringInner,
    needle: &RStringInner,
    finder: Option<&memchr::memmem::Finder>,
    from: usize,
) -> Option<usize> {
    if needle.is_empty() {
        return (from <= hay.len()).then_some(from);
    }
    match finder {
        Some(finder) => finder.find(hay.as_bytes().get(from..)?).map(|at| from + at),
        None => char_aligned_search_from(hay, needle, from, from),
    }
}

/// The copy of the receiver a `sub` / `gsub` that matched nothing
/// answers with.
fn unmatched_copy(recv: &RStringInner) -> RStringInner {
    let (bytes, enc) = (recv.as_bytes(), recv.encoding());
    let cr = if recv.is_ascii_only() {
        crate::value::CodeRange::SevenBit
    } else {
        enc.classify(bytes)
    };
    RStringInner::from_buf_cr(StringBuf::from_slice(bytes), enc, cr)
}

/// `gsub` with a String pattern and a block or a Hash: the search
/// CRuby makes (`rb_pat_search0` keeps a String pattern a String and
/// looks for it with `rb_str_index`), not the escaped pattern compiled
/// into a Regexp and run through the regex engine. A match starts on a
/// character head, so the `A` inside Shift_JIS `"\x83A"` is not one,
/// and a receiver that is broken in its encoding is searched rather
/// than refused (#2729).
///
/// As `RegexpInner::replace_all_block`: the first match is looked for
/// in the live receiver, so a miss costs one copy; the walk then runs
/// over a frozen snapshot, the receiver is checked against it after
/// every answer (`str_mod_check`), `$~` is each match in turn (one
/// MatchData for the whole walk while the block takes none, see
/// `WalkBackref`), and the result is built piece by piece, its encoding
/// settling as the answers come (`EncBuf`).
///
/// CRuby keeps no copy of the pattern: every search reads the String as
/// it is then, and the block is handed that very String, so a block
/// that changes its argument changes what the rest of the walk looks
/// for (#2731). The copy the searches here are built on is therefore
/// compared with the pattern after each answer and taken again when
/// they differ, with the checks `rb_str_index` makes on every search:
/// an encoding that no longer goes with the receiver's is
/// `Encoding::CompatibilityError`, and a pattern that became broken
/// matches nothing.
fn string_pattern_replace_all_by(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    pattern: Value,
    by: MatchAnswer,
) -> Result<(RStringInner, bool)> {
    // The first match is looked for in the live receiver, with nothing
    // built yet: no Ruby has run.
    let (enc, aligned, first) = {
        let recv = self_val.as_rstring_inner();
        let pat = pattern.as_rstring_inner();
        check_string_encoding_compat(&recv, &pat, globals)?;
        let first = string_pattern_search(&recv, &pat, None, 0);
        (recv.encoding(), aligned_by_construction(&recv), first)
    };
    vm.clear_capture_special_variables();
    let Some(first) = first else {
        return Ok((unmatched_copy(&self_val.as_rstring_inner()), false));
    };
    vm.with_temp_scope(|vm| {
        // Frozen and temp-rooted, so its bytes stay where they are
        // while Ruby runs.
        let snapshot = string_snapshot(self_val);
        vm.temp_push(snapshot);
        let hay = snapshot.as_rstring_inner();
        let (bytes, seven_bit) = (hay.as_bytes(), hay.is_ascii_only());
        let snap = StrSnapshot::new(self_val, snapshot);
        let data = match by {
            MatchAnswer::Block(bh) => Some(vm.get_block_data(globals, bh)?),
            MatchAnswer::Hash(_) => None,
        };
        let mut buf = EncBuf::with_capacity(enc, bytes.len());
        let backref = WalkBackref::new(vm);
        // How much of the receiver the result holds, and where the next
        // search starts: after the match, or a step further on after an
        // empty one. Nothing matches before `first`.
        let (mut copied, mut offset) = (0usize, first);
        'pattern: loop {
            // The pattern as it is now.
            let needle = {
                let pat = pattern.as_rstring_inner();
                check_string_encoding_compat(hay, &pat, globals)?;
                if !pat.is_valid_encoding() {
                    break;
                }
                RStringInner::from_encoding(pat.as_bytes(), pat.encoding())
            };
            let n = needle.len();
            let finder =
                (aligned && n != 0).then(|| memchr::memmem::Finder::new(needle.as_bytes()));
            while let Some(start) = string_pattern_search(hay, &needle, finder.as_ref(), offset) {
                let end = start + n;
                backref.save_span(vm, snapshot, start, end);
                let answer = by.get(vm, globals, data.as_ref(), pattern, || {
                    string_substring(snapshot, start, end)
                })?;
                snap.check(self_val)?;
                // The answer is a String: nothing below runs Ruby or
                // allocates on the GC heap, so the borrow of it holds.
                buf.append_stretch(&globals.store, &bytes[copied..start], enc, seven_bit)?;
                buf.append_inner(&globals.store, answer.as_rstring_inner())?;
                (copied, offset) = (end, end);
                if n == 0 {
                    // The next search starts a step further on, and the
                    // bytes stepped over join the result at once, so
                    // that one they cannot follow is refused before the
                    // next answer is asked for.
                    if start >= bytes.len() {
                        break 'pattern;
                    }
                    offset += enc_fast_mbclen(enc, bytes, start);
                    buf.append_stretch(&globals.store, &bytes[copied..offset], enc, seven_bit)?;
                    copied = offset;
                }
                let pat = pattern.as_rstring_inner();
                if pat.as_bytes() != needle.as_bytes() || pat.encoding() != needle.encoding() {
                    continue 'pattern;
                }
            }
            break;
        }
        backref.finish(vm);
        buf.append_stretch(&globals.store, &bytes[copied..], enc, seven_bit)?;
        Ok((buf.finish(), true))
    })
}

/// `sub` with a String pattern and a block or a Hash: one search of
/// [`string_pattern_search`] and a splice, as
/// [`string_pattern_replace_all_by`] is the walk. The block is handed
/// the pattern object, and the match ends where the pattern's length
/// put it before the block ran, whatever the block does to the pattern.
///
/// As `RegexpInner::replace_one_block`: the splice runs over bytes
/// copied out before any Ruby ran, and `bang` selects `sub!`'s contract
/// — the receiver is checked against a snapshot once the answer is a
/// String (`str_mod_check`), where `sub` answers for the copy whatever
/// the receiver became.
fn string_pattern_replace_one_by(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    pattern: Value,
    by: MatchAnswer,
    bang: bool,
) -> Result<(RStringInner, bool)> {
    let recv = self_val.as_rstring_inner();
    let pat = pattern.as_rstring_inner();
    check_string_encoding_compat(&recv, &pat, globals)?;
    let Some(start) = string_pattern_search(&recv, &pat, None, 0) else {
        vm.clear_capture_special_variables();
        return Ok((unmatched_copy(&recv), false));
    };
    let end = start + pat.len();
    let (enc, seven_bit) = (recv.encoding(), recv.is_ascii_only());
    let before = recv.as_bytes().to_vec();
    vm.save_capture_span(self_val, start, end);
    let answer = vm.with_temp_scope(|vm| {
        let snap = bang.then(|| take_str_snapshot(vm, self_val));
        let answer = by.get(vm, globals, None, pattern, || {
            Value::string_from_inner(RStringInner::from_encoding(&before[start..end], enc))
        })?;
        if let Some(snap) = snap {
            snap.check(self_val)?;
        }
        Ok::<_, MonorubyErr>(answer)
    })?;
    let res = RStringInner::sub_splice(
        &globals.store,
        &before,
        enc,
        seven_bit,
        start..end,
        answer.as_rstring_inner(),
    )?;
    Ok((res, true))
}

fn sub_main(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    arg1: Option<Value>,
    bh: Option<BlockHandler>,
    bang: bool,
) -> Result<(RStringInner, bool)> {
    // The temp stack roots a pattern [`quoted_pattern`] converts.
    vm.with_temp_scope(|vm| sub_main_inner(vm, globals, self_val, arg0, arg1, bh, bang))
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
    check_string_pattern_valid(pattern)?;
    Ok(pattern)
}

/// The Hash the replacement argument of `sub` / `gsub` is, or converts
/// to by `to_hash`: CRuby's `rb_check_hash_type`, which is asked before
/// the argument's `to_str` and before the pattern is looked at. A Hash
/// it converted to is pushed on the temp stack (the caller's temp scope
/// pops it).
fn replacement_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    arg1: Option<Value>,
) -> Result<Option<Value>> {
    let Some(arg1) = arg1 else {
        return Ok(None);
    };
    if arg1.is_rstring().is_some() {
        return Ok(None);
    }
    if arg1.try_hash_ty().is_some() {
        return Ok(Some(arg1));
    }
    let Some(hash) = arg1.check_hash_type(vm, globals)? else {
        return Ok(None);
    };
    let hash = hash.as_val();
    vm.temp_push(hash);
    Ok(Some(hash))
}

fn sub_main_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    arg1_opt: Option<Value>,
    block: Option<BlockHandler>,
    bang: bool,
) -> Result<(RStringInner, bool)> {
    let hash = replacement_hash(vm, globals, arg1_opt)?;
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_val);
    // CRuby's `get_pat_quoted` refuses a pattern that is broken in
    // its own encoding *before* it is compared with the subject's, so
    // `"\u3042".sub("\x81".force_encoding("Shift_JIS"), "z")` is a
    // `RegexpError`, not an `Encoding::CompatibilityError` about the
    // two encodings. `gsub_main` and `scan` already run in that order.
    check_string_pattern_valid(arg0)?;
    check_pattern_encoding_compat(&self_val.as_rstring_inner(), arg0, globals)?;
    if let Some(arg1) = arg1_opt {
        if let Some(hash) = hash {
            let pattern = quoted_pattern(vm, globals, arg0)?;
            if pattern.is_rstring().is_some() {
                check_string_encoding_compat(
                    self_val.as_rstring_inner(),
                    pattern.as_rstring_inner(),
                    globals,
                )?;
                if let Some(res) =
                    string_pattern_replace_plain_hash(vm, globals, self_val, pattern, hash, false)?
                {
                    return Ok(res);
                }
                let by = MatchAnswer::Hash(hash);
                return string_pattern_replace_one_by(vm, globals, self_val, pattern, by, bang);
            }
            let (subject, view) = pattern_subject(globals, self_val, pattern)?;
            let res = RegexpInner::replace_one_hash(
                vm, globals, pattern, &subject, self_val, hash, bang,
            );
            decode_replaced(res, &subject, view)
        } else {
            let (mapped, _) = pattern_mode(globals, self_val, arg0)?;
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
            if let Some(res) = string_pattern_replace(vm, self_val, arg0, arg1, false) {
                return Ok(res);
            }
            let replace = replacement_view(vm, globals, arg1, mapped)?;
            // The replacement's `to_str`, then the pattern's, as
            // `rb_str_sub_bang` converts them.
            let pattern = quoted_pattern(vm, globals, arg0)?;
            // Borrow after the coercions above (a user `to_str` could
            // mutate the receiver); the replacement loop runs no Ruby,
            // so the borrow stays valid for its duration.
            let (subject, view) = pattern_subject(globals, self_val, pattern)?;
            let res = RegexpInner::replace_one(vm, globals, pattern, &subject, self_val, &replace);
            decode_replaced(res, &subject, view)
        }
    } else {
        match block {
            None => Err(MonorubyErr::runtimeerr("Currently, not supported.")),
            Some(bh) => {
                let pattern = quoted_pattern(vm, globals, arg0)?;
                if pattern.is_rstring().is_some() {
                    let by = MatchAnswer::Block(bh);
                    return string_pattern_replace_one_by(vm, globals, self_val, pattern, by, bang);
                }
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
    Err(broken_receiver(inner))
}

/// The refusal of [`mustnot_broken`].
#[cold]
fn broken_receiver(inner: &RStringInner) -> MonorubyErr {
    MonorubyErr::argumenterr(format!(
        "invalid byte sequence in {}",
        inner.encoding().name()
    ))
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
    if enc.is_cruby_dummy() {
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
) -> Result<(bool, Option<naraku_regex::OnigmoEncoding>)> {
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
fn gsub(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    if arg1.is_none() && lfp.block().is_none() {
        // `gsub(pattern)` with no block returns an Enumerator that
        // yields each match — CRuby's Enumerator-or-block dispatch.
        return vm.generate_enumerator(IdentId::get_id("gsub"), lfp.self_val(), vec![arg0], pc);
    }
    let self_ = lfp.self_val();
    if native_gsub_block_miss(vm, globals, self_, arg0, arg1, lfp.block())? {
        let s = self_.as_rstring_inner();
        return Ok(Value::string_from_inner(
            RStringInner::from_encoding_scanned(s.as_bytes(), s.encoding()),
        ));
    }
    let (res, _) = gsub_main(vm, globals, self_, arg0, arg1, lfp.block())?;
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
    arg0: Value,
    arg1: Option<Value>,
    bh: Option<BlockHandler>,
) -> Result<bool> {
    if arg1.is_some() || bh.is_none() {
        return Ok(false);
    }
    let Some(re) = arg0.is_regex() else {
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
fn gsub_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    if arg1.is_none() && lfp.block().is_none() {
        return vm.generate_enumerator(IdentId::get_id("gsub!"), lfp.self_val(), vec![arg0], pc);
    }
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let mut self_ = lfp.self_val();
    if native_gsub_block_miss(vm, globals, self_, arg0, arg1, lfp.block())? {
        return Ok(Value::nil());
    }
    let (res, changed) = gsub_main(vm, globals, self_, arg0, arg1, lfp.block())?;
    if !changed {
        return Ok(Value::nil());
    }
    // The Ruby that ran meanwhile may have frozen the receiver.
    self_.ensure_not_frozen(&globals.store)?;
    self_.replace_with_inner(res);
    Ok(self_)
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
    arg0: Value,
    arg1: Option<Value>,
    bh: Option<BlockHandler>,
) -> Result<(RStringInner, bool)> {
    // The temp stack roots a pattern [`quoted_pattern`] converts.
    vm.with_temp_scope(|vm| gsub_main_inner(vm, globals, self_val, arg0, arg1, bh))
}

fn gsub_main_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    arg1_opt: Option<Value>,
    block: Option<BlockHandler>,
) -> Result<(RStringInner, bool)> {
    let hash = replacement_hash(vm, globals, arg1_opt)?;
    check_string_pattern_valid(arg0)?;
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_val);
    check_pattern_encoding_compat(&self_val.as_rstring_inner(), arg0, globals)?;
    let self_enc = self_val.as_rstring_inner().encoding();
    let self_mapped = self_val.as_rstring_inner().needs_byte_mapping();
    if let Some(arg1) = arg1_opt {
        if let Some(hash) = hash {
            let pattern = quoted_pattern(vm, globals, arg0)?;
            if pattern.is_rstring().is_some() {
                check_string_encoding_compat(
                    self_val.as_rstring_inner(),
                    pattern.as_rstring_inner(),
                    globals,
                )?;
                if let Some(res) =
                    string_pattern_replace_plain_hash(vm, globals, self_val, pattern, hash, true)?
                {
                    return Ok(res);
                }
                let by = MatchAnswer::Hash(hash);
                return string_pattern_replace_all_by(vm, globals, self_val, pattern, by);
            }
            // Hash form: a miss runs the hash's `default` (a default
            // proc, or a redefinition), which may mutate the receiver,
            // so pass the live receiver and let `replace_all_hash`
            // decide whether it can match in place or needs a frozen
            // snapshot.
            let res = RegexpInner::replace_all_hash(vm, globals, arg0, self_val, hash);
            decode_replaced_all(res, self_mapped, self_enc, globals, self_val, arg0)
        } else {
            let (mapped, _) = pattern_mode(globals, self_val, arg0)?;
            if mapped {
                // As in `sub_main`: the surrogate-space replace cannot
                // settle the encoding piece by piece.
                check_replacement_encoding_compat(globals, self_val, arg1)?;
            }
            if let Some(res) = string_pattern_replace(vm, self_val, arg0, arg1, true) {
                return Ok(res);
            }
            let replace = replacement_view(vm, globals, arg1, mapped)?;
            // The replacement's `to_str`, then the pattern's, as
            // `str_gsub` converts them.
            let pattern = quoted_pattern(vm, globals, arg0)?;
            // Borrow after the coercions (a `to_str` could mutate the
            // receiver); the string-replacement loop runs no Ruby, so
            // the borrow stays valid for its duration.
            let (subject, view) = pattern_subject(globals, self_val, pattern)?;
            let res = RegexpInner::replace_all(vm, globals, pattern, &subject, self_val, &replace);
            decode_replaced(res, &subject, view)
        }
    } else {
        match block {
            None => Err(MonorubyErr::runtimeerr("Currently, not supported.")),
            Some(bh) => {
                let pattern = quoted_pattern(vm, globals, arg0)?;
                if pattern.is_rstring().is_some() {
                    let by = MatchAnswer::Block(bh);
                    return string_pattern_replace_all_by(vm, globals, self_val, pattern, by);
                }
                let res = RegexpInner::replace_all_block(vm, globals, arg0, self_val, bh);
                decode_replaced_all(res, self_mapped, self_enc, globals, self_val, arg0)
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
/// The encodings monoruby walks itself need it — elsewhere a byte
/// search cannot land inside a character — and UTF-8, US-ASCII and
/// BINARY take it because it is the cheap way. Only a valid receiver
/// and needle, since CRuby turns a String pattern into a Regexp and
/// refuses broken bytes there.
fn char_aligned_scan(
    inner: &RStringInner,
    needle: &RStringInner,
) -> Option<SmallVec<[(usize, usize); 4]>> {
    let enc = inner.encoding();
    // UTF-16 / UTF-32 are here for another reason than alignment: the
    // regexp path quotes a String pattern through `regex_view`, which
    // has no view of them (#1978).
    let wide = matches!(
        enc,
        Encoding::Utf16Le | Encoding::Utf16Be | Encoding::Utf32Le | Encoding::Utf32Be
    );
    // UTF-8, US-ASCII and BINARY need no alignment, and are here for
    // the cost: the regexp path quotes the pattern and looks up its
    // Regexp on every call.
    let plain = matches!(
        enc,
        Encoding::Utf8(_) | Encoding::UsAscii | Encoding::Ascii8
    );
    if !(crate::value::mbc_walker(enc).is_some() || wide || plain)
        || !inner.is_valid_encoding()
        || !needle.is_valid_encoding()
        // An empty pattern is compatible with any receiver
        // (`rb_enc_compatible`), whatever its own encoding: it matches
        // in front of every character of a UTF-16 receiver, not at
        // every byte as the regexp built from it would (#2791).
        || !(needle.encoding() == enc
            || needle.as_bytes().is_empty()
            || (enc.is_ascii_compatible() && needle.is_ascii_only()))
    {
        return None;
    }
    let hay = inner.as_bytes();
    let n = needle.as_bytes();
    let mut hits = SmallVec::new();
    let mut from = 0;
    while let Some(hit) = char_aligned_search_from(inner, needle, from, from) {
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
fn scan(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    mut pattern: Value,
) -> Result<Value> {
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
        if pattern.is_regex().is_none() && pattern.is_rstring().is_none() {
            // `get_pat_quoted`: anything else is turned into a String by
            // its `to_str`, and is a String pattern from there on. The
            // receiver is read as that `to_str` left it, as CRuby reads it.
            pattern = pattern.coerce_to_pattern_string(vm, globals)?;
            vm.temp_push(pattern);
        }
        scan_pattern(vm, globals, lfp.self_val(), pattern, data.as_ref())
    })
}

/// [`scan`] once its block is resolved (`data`) and its pattern is a
/// Regexp or a String (`arg0`, rooted).
fn scan_pattern(
    vm: &mut Executor,
    globals: &mut Globals,
    self_: Value,
    arg0: Value,
    data: Option<&ProcData>,
) -> Result<Value> {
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
                return Ok(self_);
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
            Ok(self_)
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
    pat: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    // CRuby's `rb_str_match_m` does not match here: it calls
    // `pattern.match(self, pos)`, so a Regexp subclass that overrides
    // `#match` sees the call. Only a Regexp argument can carry such an
    // override — a String one is converted to a plain Regexp first.
    if pat.is_regex().is_some() {
        let match_id = IdentId::get_id("match");
        let builtin = globals
            .store
            .check_method_for_class(REGEXP_CLASS, match_id)
            .and_then(|e| e.func_id());
        if let Some(fid) = globals.check_method(pat, match_id)
            && Some(fid) != builtin
        {
            let args = match arg1_ {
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
    check_string_pattern_valid(pat)?;
    // Coerce both arguments before borrowing the subject: either
    // coercion may run Ruby code that mutates the receiver.
    let raw_pos = if let Some(arg1) = arg1_ {
        Some(arg1.num2long(vm, globals)?)
    } else {
        None
    };
    let re = pat.coerce_to_regexp_or_string(vm, globals)?;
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
    pattern: Value,
    arg1: Value,
    arg2: Value,
) -> Result<Value> {
    thread_local! {
        static STRSCAN_REGION: std::cell::RefCell<naraku_regex::Region> =
            std::cell::RefCell::new(naraku_regex::Region::new());
    }
    // No `to_int`: this is strscan.rb's primitive, called with its own
    // `@pos`, and it must stay a leaf (`LeafCall`).
    let byte_pos = match arg1.try_fixnum() {
        Some(pos) if pos >= 0 => pos as usize,
        Some(_) => return Ok(Value::nil()),
        None => {
            return Err(MonorubyErr::no_implicit_conversion(
                &globals.store,
                arg1,
                INTEGER_CLASS,
            ));
        }
    };
    let anchored = arg2.as_bool();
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
        Some(naraku_regex::OnigmoEncoding::UTF8)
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
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    // CRuby's `get_pat` compiles the String pattern into a Regexp
    // before anything else runs, so a pattern that is broken in its
    // own encoding is a `RegexpError` here too — and is refused ahead
    // of the `pos` argument's coercion.
    check_string_pattern_valid(arg0)?;
    let raw_pos = if let Some(arg1) = arg1_ {
        Some(arg1.num2long(vm, globals)?)
    } else {
        None
    };
    let re = arg0.coerce_to_regexp_or_string(vm, globals)?;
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
    arg0_: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // `rb_str_index_m`: the offset is converted and range-checked first;
    // one out of range answers nil (clearing `$~` for a Regexp) before
    // the pattern is converted (`to_str`) or its encoding checked
    // against the receiver's (#2527).
    let char_pos = if let Some(arg1) = arg1_ {
        let slen = self_.as_rstring_inner().char_length() as i64;
        let pos = arg1.num2long(vm, globals)?;
        if if pos < 0 { pos + slen < 0 } else { pos > slen } {
            return Ok(clear_backref_for_regexp(vm, arg0_));
        }
        pos
    } else {
        0
    };
    let arg0 = index_pattern(vm, globals, arg0_)?;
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
fn byteindex(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    // `rb_str_byteindex_m` reads the receiver's length, converts the
    // offset and checks it against that length, and only then searches
    // the receiver as it is now: the offset's `to_int` may have changed
    // it (#2442).
    let slen = lfp.self_val().as_rstring_inner().len();
    let offset = match arg1_ {
        Some(arg1) => Some(arg1.num2long(vm, globals)?),
        None => None,
    };
    let self_ = lfp.self_val();
    let given = self_.is_rstring().unwrap();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
    let haystack = given.as_bytes();
    let byte_offset = if let Some(offset) = offset {
        if offset < 0 {
            let pos = slen as i64 + offset;
            if pos < 0 {
                // CRuby clears `$~` when a Regexp pattern is handed an
                // offset that wraps past the start of the string, before
                // it ever reaches the engine (`rb_str_byteindex_m`); a
                // String needle leaves the backref alone (issue #721).
                return Ok(clear_backref_for_regexp(vm, arg0));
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
        return Ok(clear_backref_for_regexp(vm, arg0));
    }
    // Only an offset in range reaches the encoding check (#2527).
    check_pattern_encoding_compat(&given, arg0, globals)?;

    // String needle: plain byte search (CRuby's `rb_memsearch`).
    // Never enters the regex engine, so `$~` is untouched (CRuby only
    // sets the backref for Regexp patterns — issue #721) and broken
    // receivers work; the boundary check is encoding-aware.
    if let Some(needle) = arg0.is_rstring_inner() {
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

    let re = coerce_pattern_for_byte_search(vm, globals, arg0)?;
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
fn byterindex(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    // The length, then the offset, as `byteindex` (`rb_str_byterindex_m`).
    let slen = lfp.self_val().as_rstring_inner().len();
    let offset = match arg1_ {
        Some(arg1) => Some(arg1.num2long(vm, globals)?),
        None => None,
    };
    let self_ = lfp.self_val();
    let given = self_.is_rstring().unwrap();
    // Enable zero-copy $~ haystack snapshots (CoW).
    vm.set_match_haystack(self_);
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
                return Ok(clear_backref_for_regexp(vm, arg0));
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
    // Only an offset in range reaches the encoding check (#2527).
    check_pattern_encoding_compat(&given, arg0, globals)?;
    if byte_offset > bytesize {
        // The receiver shrank under the offset's `to_int`: a Regexp
        // search from past the end fails (`rb_reg_search`), a String one
        // starts from the end (`rb_str_byterindex`).
        if arg0.is_regex().is_some() {
            return Ok(clear_backref_for_regexp(vm, arg0));
        }
        byte_offset = bytesize;
    }

    // String needle: plain reverse byte search — `$~` untouched
    // (issue #721), broken receivers allowed, encoding-aware
    // boundary check.
    if let Some(needle) = arg0.is_rstring_inner() {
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

    let re = coerce_pattern_for_byte_search(vm, globals, arg0)?;
    let origin = MatchOrigin::Regexp(re.as_val());
    // A receiver the engine walks natively: the same backward search as
    // below, over the receiver's own bytes and character heads.
    if let Some(native_enc) = RegexpInner::native_codec_for(&given) {
        if !is_byte_pos_boundary(&given, byte_offset) {
            return Err(MonorubyErr::indexerr(format!(
                "offset {byte_offset} does not land on character boundary"
            )));
        }
        // One backward search from the offset; it sets or clears `$~`.
        return Ok(
            match re.rcaptures_bytes_from_pos(
                haystack,
                self_,
                native_enc,
                byte_offset,
                vm,
                origin,
            )? {
                Some(c) => Value::integer(c.pos(0).map_or(0, |(b, _)| b) as i64),
                None => Value::nil(),
            },
        );
    }
    let s = std::str::from_utf8(haystack).map_err(|e| MonorubyErr::runtimeerr(e.to_string()))?;

    if !s.is_char_boundary(byte_offset) {
        return Err(MonorubyErr::indexerr(format!(
            "offset {byte_offset} does not land on character boundary"
        )));
    }

    // One backward search: the start positions from `byte_offset` down
    // to 0 are tried in turn, `\G` is at `byte_offset` (where CRuby
    // anchors it) and the match may run past it (`/YOU.+\G.+/`). It sets
    // or clears `$~`.
    Ok(match re.rcaptures_from_pos(s, byte_offset, vm, origin)? {
        Some(c) => Value::integer(c.get(0).unwrap().start() as i64),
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
    // Only an encoding monoruby walks itself has to be walked from the
    // start; every other one answers from the bytes around `pos`
    // (CRuby's `rb_enc_left_char_head`), which keeps a `byteindex`
    // loop over a long String linear (#2580).
    let enc = inner.encoding();
    if crate::value::mbc_walker(enc).is_none() && !matches!(enc, crate::value::Encoding::Other(_)) {
        return enc_char_boundary(enc, inner.as_bytes(), pos);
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
    arg0_: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // `rb_str_rindex_m`: the offset is converted first, and one that
    // wraps past the start answers nil (clearing `$~` for a Regexp)
    // before the pattern is converted or its encoding checked (#2527).
    let pos_arg = if let Some(arg1) = arg1_ {
        let slen = self_.as_rstring_inner().char_length() as i64;
        let pos = arg1.num2long(vm, globals)?;
        if pos < 0 && pos + slen < 0 {
            return Ok(clear_backref_for_regexp(vm, arg0_));
        }
        Some(pos)
    } else {
        None
    };
    let arg0 = index_pattern(vm, globals, arg0_)?;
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
        return string_rindex_string(&given, arg0, pos_arg);
    }

    check_pattern_encoding_compat(&given, arg0, globals)?;
    let re = arg0.coerce_to_regexp_or_string(vm, globals)?;

    let inner = self_.as_rstring_inner();
    let mut view = None;
    let subject = slice_subject(globals, inner, &re, arg0.is_regex().is_some(), &mut view)?;
    let bounds = subject.char_boundaries();
    let char_len = bounds.len();
    let len = subject.len();

    let max_char_pos = if let Some(pos) = pos_arg {
        match given.conv_char_index2(pos) {
            Some(pos) => pos,
            // As in `byteindex`: the offset wrapped past the start, and
            // a Regexp pattern clears `$~` on the way out.
            None => return Ok(clear_backref_for_regexp(vm, arg0)),
        }
    } else {
        char_len
    };

    // One backward search: the start positions from the offset down to 0
    // are tried in turn, `\G` is at the offset (the *search* start of
    // this reverse search, as in CRuby) and the match may end past it.
    let start = bounds.get(max_char_pos).copied().unwrap_or(len);
    let mut region = crate::value::rvalue::regexp::ScratchRegion::take();
    if !re.find_spans_backward(&subject, start, &mut region)? {
        vm.clear_capture_special_variables();
        return Ok(Value::nil());
    }
    let spans = spans_of(&region);
    let byte_pos = spans[0].unwrap().0;
    save_spans(
        vm,
        &subject,
        &spans,
        self_,
        MatchOrigin::Regexp(re.as_val()),
    );
    // The match starts on a character head (`\K` moves it only to
    // another one), or at the end.
    let char_pos = bounds.partition_point(|&b| b < byte_pos);
    Ok(Value::integer(char_pos as i64))
}

/// `String#rindex` with a String argument. Splits off from
/// `string_rindex` so the regex-path is left untouched.
///
/// The search is bounded by `pos_arg` (a char index — the maximum
/// position the match's *start* may occupy). `rmatch_indices` returns
/// matches right-to-left and is bytewise correct because it works on
/// `&str`: candidate positions inside a multibyte char's interior are
/// skipped by `str::Searcher`'s boundary check.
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
    // on a 200-byte receiver.) A receiver in a single-byte encoding
    // (BINARY, e.g. `File.binread`) is the same, whatever its bytes
    // (#2523: it walked every character up to the anchor and back, 6000x
    // slower than CRuby on a 200 KB header).
    if inner.is_byte_indexed() || inner.is_ascii_only() {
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
        // An anchor at the very end has no character to start at.
        let off = match utf8_nth_char_offset(bytes, anchor)? {
            off if off == bytes.len() && anchor > 0 => return None,
            off => off,
        };
        let finder = memchr::memmem::Finder::new(needle);
        let mut search_from = off;
        loop {
            let hit = search_from + finder.find(&bytes[search_from..])?;
            if is_utf8_char_head(bytes[hit]) {
                return Some(utf8_char_count(&bytes[..hit]));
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
    if inner.encoding().is_utf8_compatible() && inner.is_valid_encoding() {
        // Valid UTF-8: the anchor converts by counting character heads,
        // a hit is aligned when it lands on a head, and its character
        // index is the heads before it — no table of boundaries (#2523).
        let mut end = match utf8_nth_char_offset(bytes, anchor) {
            Some(b) => b.saturating_add(needle.len()).min(bytes.len()),
            None => bytes.len(),
        };
        loop {
            let hit = memchr::memmem::rfind(&bytes[..end], needle)?;
            if is_utf8_char_head(bytes[hit]) {
                return Some(utf8_char_count(&bytes[..hit]));
            }
            end = hit + needle.len() - 1;
        }
    }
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

fn string_rindex_string(given: &RString, needle_val: Value, pos_arg: Option<i64>) -> Result<Value> {
    let char_len = given.char_length();

    // Resolve `pos`. CRuby clamps a positive overflow down to char_len
    // (so `"abc".rindex("a", 100)` works) and returns nil when the
    // negative offset wraps past the start of the string.
    let max_char_pos = match pos_arg {
        Some(n) => match given.conv_char_index2(n) {
            Some(pos) => pos.min(char_len),
            None => return Ok(Value::nil()),
        },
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

    // The receiver is valid in a UTF-8-compatible encoding (checked
    // above), so its bytes need no second validation pass. The needle
    // is searched for as bytes: one in another encoding passed
    // `rb_enc_check` because the receiver is ASCII only or empty, and
    // its non-ASCII bytes are then simply not found (#2830).
    let bytes = given.as_bytes();

    // Translate the char-level cap into a byte cap on the match start.
    // ASCII-only haystacks skip the count; for those byte == char.
    // Otherwise count character heads (#2523: decoding every character
    // up to the cap was ~20x slower than CRuby on a long receiver).
    let max_byte_start = if max_char_pos >= char_len {
        bytes.len()
    } else if given.is_ascii_only() {
        max_char_pos
    } else {
        utf8_nth_char_offset(bytes, max_char_pos).unwrap_or(bytes.len())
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
    let needle_b = needle_bytes;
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
        utf8_char_count(&bytes[..p])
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

/// What compiled code may assume about the answer of a String leaf call.
#[derive(Clone, Copy)]
enum LeafAnswer {
    Fixnum,
    Bool,
    Any,
}

///
/// A String builtin with at most one argument, compiled as a direct call
/// of `f(vm, globals, recv, arg)` with no frame for the method: the
/// native wrapper, the frame and the argument marshalling of a builtin
/// call cost more than these methods do on a short receiver.
///
/// `f` must neither run Ruby code nor raise (see
/// [`super::hash::inline_helper_call`]: the code after the call keeps
/// what was compiled before it, and an error raised here would have no
/// frame of the method in its backtrace). So with `declines`, `f` answers
/// 0 for a receiver or an argument it cannot answer that way (an empty
/// receiver of `ord`, a prefix that is not a String), and the compiled
/// code deopts: the interpreter makes the call in a frame of its own.
/// A site that keeps declining is stamped
/// (`RecompileReason::ImpureHelper`) and is the ordinary call from its
/// recompile on.
///
#[allow(clippy::too_many_arguments)]
fn string_leaf_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    pos_num: usize,
    f: u64,
    declines: bool,
    answer: LeafAnswer,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple()
        || callsite.pos_num != pos_num
        || (declines && state.pc().impure_helper())
    {
        return false;
    }
    debug_assert!(pos_num <= 1);
    if pos_num == 1 {
        state.load(ir, callsite.args, GP::Rcx);
    }
    state.load(ir, callsite.recv, GP::Rdx);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| r#gen.emit_call_2args(f));
    ir.fpr_restore(using_fpr);
    if declines {
        ctx.pure_helper_exit(state, ir);
    }
    match answer {
        LeafAnswer::Fixnum => state.def_reg2acc_fixnum(ir, GP::Rax, callsite.dst),
        LeafAnswer::Bool => state.def_reg2acc_class(ir, GP::Rax, callsite.dst, BOOL_CLASS),
        LeafAnswer::Any => state.def_rax2acc(ir, callsite.dst),
    }
    true
}

/// `String#ord`; declines when there is no first character to answer
/// (an empty or a broken receiver), which is an ArgumentError.
extern "C" fn string_ord_leaf(
    _: &mut Executor,
    _: &mut Globals,
    recv: Value,
    _: Value,
) -> Option<Value> {
    let code = recv.as_rstring_inner().first_code().ok()?;
    Some(Value::integer(code as _))
}

fn string_ord_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_ord_leaf as *const () as u64;
    string_leaf_gen(
        state,
        ir,
        ctx,
        store,
        callid,
        0,
        f,
        true,
        LeafAnswer::Fixnum,
    )
}

/// `String#hash`.
extern "C" fn string_hash_leaf(_: &mut Executor, _: &mut Globals, recv: Value, _: Value) -> Value {
    string_hash(recv)
}

fn string_hash_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_hash_leaf as *const () as u64;
    string_leaf_gen(
        state,
        ir,
        ctx,
        store,
        callid,
        0,
        f,
        false,
        LeafAnswer::Fixnum,
    )
}

/// `String#ascii_only?`.
extern "C" fn string_ascii_only_leaf(
    _: &mut Executor,
    _: &mut Globals,
    recv: Value,
    _: Value,
) -> Value {
    Value::bool(super::encoding::str_ascii_only(recv.as_rstring_inner()))
}

fn string_ascii_only_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_ascii_only_leaf as *const () as u64;
    string_leaf_gen(state, ir, ctx, store, callid, 0, f, false, LeafAnswer::Bool)
}

/// `String#valid_encoding?`.
extern "C" fn string_valid_encoding_leaf(
    _: &mut Executor,
    _: &mut Globals,
    recv: Value,
    _: Value,
) -> Value {
    Value::bool(recv.as_rstring_inner().valid())
}

fn string_valid_encoding_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_valid_encoding_leaf as *const () as u64;
    string_leaf_gen(state, ir, ctx, store, callid, 0, f, false, LeafAnswer::Bool)
}

/// `String#encoding`; declines until the builtin has looked the
/// encoding's object up once (a constant lookup).
extern "C" fn string_encoding_leaf(
    _: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    _: Value,
) -> Option<Value> {
    globals.cached_encoding_object(recv.as_rstring_inner().encoding())
}

fn string_encoding_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_encoding_leaf as *const () as u64;
    string_leaf_gen(state, ir, ctx, store, callid, 0, f, true, LeafAnswer::Any)
}

/// `String#casecmp` with a String; declines for any other argument (a
/// `to_str` to call, or nil to answer after asking for one).
extern "C" fn string_casecmp_leaf(
    _: &mut Executor,
    _: &mut Globals,
    recv: Value,
    arg: Value,
) -> Option<Value> {
    Some(string_casecmp(
        recv.as_rstring_inner(),
        arg.is_rstring_inner()?,
    ))
}

fn string_casecmp_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_casecmp_leaf as *const () as u64;
    string_leaf_gen(state, ir, ctx, store, callid, 1, f, true, LeafAnswer::Any)
}

/// `String#start_with?` with one String; declines for any other
/// argument (a Regexp sets `$~`, another object has a `to_str` to call)
/// and for two encodings that cannot be compared, which is an error.
extern "C" fn string_start_with_leaf(
    _: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    arg: Value,
) -> Option<Value> {
    let found = starts_with_string(recv.as_rstring_inner(), arg.is_rstring_inner()?, globals);
    Some(Value::bool(found.ok()?))
}

fn string_start_with_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_start_with_leaf as *const () as u64;
    string_leaf_gen(state, ir, ctx, store, callid, 1, f, true, LeafAnswer::Bool)
}

/// `String#end_with?` with one String, as [`string_start_with_leaf`].
extern "C" fn string_end_with_leaf(
    _: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    arg: Value,
) -> Option<Value> {
    let found = ends_with_string(recv.as_rstring_inner(), arg.is_rstring_inner()?, globals);
    Some(Value::bool(found.ok()?))
}

fn string_end_with_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let f = string_end_with_leaf as *const () as u64;
    string_leaf_gen(state, ir, ctx, store, callid, 1, f, true, LeafAnswer::Bool)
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
    #[variadic] args: &[Value],
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    self_.ensure_not_frozen(&globals.store)?;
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
    let self_bytes = self_inner.as_bytes();
    // An ASCII-only receiver padded with one ASCII byte (the default
    // `" "`, a `"0"`): a character is a byte on both sides, so the
    // result is `width` bytes of padding with the receiver copied in.
    // Not in an encoding that is not ASCII-compatible, where the one
    // ASCII-only receiver is the empty one and the pad byte is no
    // character (#2802).
    if let [pad] = *pad_inner.as_bytes()
        && pad.is_ascii()
        && self_inner.is_ascii_only()
        && out_enc.is_ascii_compatible()
    {
        if width <= 0 || (width as usize) <= self_bytes.len() {
            return Some(self_inner.clone());
        }
        let total = width as usize;
        if !string_capa_available(total) {
            return None;
        }
        let needed = total - self_bytes.len();
        let head = match side {
            PadSide::Left => 0,
            PadSide::Right => needed,
            PadSide::Center => needed / 2,
        };
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::from_elem(pad, total);
        out[head..head + self_bytes.len()].copy_from_slice(self_bytes);
        return Some(RStringInner::from_ascii_bytes(out, out_enc));
    }
    let self_chars = self_inner.char_length();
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
    // stays SevenBit, so we can tag the result without re-scanning. Not
    // in an encoding that is not ASCII-compatible, where the one
    // `SevenBit` receiver is the empty one and the padded result is
    // bytes of the default `" "` rather than ASCII text: that takes the
    // path below (#2802).
    if self_inner.is_ascii_only() && pad_inner.is_ascii_only() && out_enc.is_ascii_compatible() {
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
fn pad_builtin(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    arg1: Option<Value>,
    side: PadSide,
) -> Result<Value> {
    let self_inner = self_val.as_rstring_inner();
    let width = arg0.num2long(vm, globals)?;
    if let Some(arg) = arg1 {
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
fn ljust(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    pad_builtin(vm, globals, lfp.self_val(), arg0, arg1, PadSide::Left)
}

///
/// ### String#rjust
///
/// - rjust(width, padding = ' ') -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/rjust.html]
#[monoruby_builtin]
fn rjust(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    pad_builtin(vm, globals, lfp.self_val(), arg0, arg1, PadSide::Right)
}

///
/// ### String#lines
///
/// - lines(rs = $/, chomp: false) -> [String]
/// - lines(rs = $/, chomp: false) {|line| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/lines.html]
#[monoruby_builtin]
fn lines(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    #[kw(chomp)] chomp_: Option<Value>,
) -> Result<Value> {
    let receiver = lfp.self_val();
    let chomp = chomp_.map(|v| v.as_bool()).unwrap_or(false);
    if let Some(bh) = lfp.block() {
        vm.with_temp_scope(|vm| each_line_yield(vm, globals, bh, receiver, arg0, chomp))?;
        Ok(receiver)
    } else {
        let lines = vm.with_temp_scope(|vm| build_lines(vm, globals, receiver, arg0, chomp))?;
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
fn getbyte(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let receiver = lfp.self_val();
    // The index first: its `to_int` may change the receiver, whose
    // length is read after it (`rb_str_getbyte`).
    let mut idx = arg0.num2long(vm, globals)?;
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
fn setbyte(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    // The frozen check comes after the arguments and the index are
    // accepted, as in `rb_str_setbyte` (`str_independent` is its last
    // step before the store).
    lfp.self_val().warn_chilled_mutation(vm, globals)?;
    let mut self_ = lfp.self_val();
    // Both arguments are converted before the length is read — the
    // index, then the value, as `rb_str_setbyte` converts them — and
    // each only once: a `to_int` may change the receiver.
    let pos = arg0.num2long(vm, globals)?;
    let byte_val = arg1.coerce_to_int_i64(vm, globals)?;
    let len = self_.as_rstring_inner().len() as i64;
    let idx = if pos < 0 { pos + len } else { pos };
    if idx < 0 || idx >= len {
        return Err(MonorubyErr::indexerr(format!("index {pos} out of string")));
    }
    self_.ensure_not_frozen(&globals.store)?;
    self_
        .as_rstring_inner_mut()
        .set_byte(idx as usize, byte_val as u8);
    Ok(arg1)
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
fn byteslice(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // Every index is converted before the receiver is read: a `to_int`
    // may change it, and a length read before that would cut past the
    // end of what is left.
    let range = arg0.is_range();
    let (start_arg, end_arg, len_arg) = if let Some(range) = range {
        // `byteslice(range, length)` is rejected — range form takes
        // exactly one argument.
        if arg1_.is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                globals,
                arg0,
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
        let i = arg0.num2long(vm, globals)?;
        let len = match arg1_ {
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
    // The frozen check comes where `rb_str_bytesplice` has its
    // `str_modify_keep_cr`: after both spans are checked, ahead of the
    // encoding negotiation.
    lfp.self_val().warn_chilled_mutation(vm, globals)?;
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
    self_.ensure_not_frozen(&globals.store)?;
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
fn each_line(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Option<Value>,
    #[kw(chomp)] chomp_: Option<Value>,
) -> Result<Value> {
    let receiver = lfp.self_val();
    if let Some(bh) = lfp.block() {
        let chomp = chomp_.map(|v| v.as_bool()).unwrap_or(false);
        vm.with_temp_scope(|vm| each_line_yield(vm, globals, bh, receiver, arg0, chomp))?;
        Ok(receiver)
    } else {
        let mut args = vec![];
        if let Some(rs) = arg0 {
            args.push(rs);
        }
        // Forward the `chomp:` keyword so the enumerator path matches the
        // block form; the bare positional `args` channel can't carry it
        // (issue #742).
        let kw_args = if let Some(chomp) = chomp_ {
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
    // The separator when it is not the default one: an argument, or a
    // `$/` that has been assigned. Only that one is checked against the
    // receiver.
    let mut given = None;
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
                } else {
                    given = Some(sep);
                    if bytes.is_empty() {
                        Sep::Paragraph
                    } else {
                        Sep::Str(sep)
                    }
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
            given = Some(sep);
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
    // `rb_str_enumerate_lines` runs a separator that is not the default
    // one through `rb_enc_check` before anything else: one the receiver
    // is not compatible with is an error rather than a separator that
    // never matches — whatever the two hold, when either encoding is
    // not ASCII-compatible (`"a\nb".lines("a".encode("UTF-16LE"))`), and
    // an empty or `"\n"` one included (#2828).
    if let Some(given) = given {
        let given = given.as_rstring_inner();
        if inner.compatible_encoding(&given).is_none() {
            return Err(MonorubyErr::incompatible_encoding(
                &globals.store,
                inner.encoding(),
                given.encoding(),
            ));
        }
    }
    if !inner.encoding().is_ascii_compatible() {
        let given = given.as_ref().map(|sep| sep.as_rstring_inner());
        let ranges = match sep {
            Sep::Whole => vec![0..inner.len()],
            Sep::Default | Sep::Str(_) => {
                line_ranges_not_ascii(&globals.store, &inner, given.as_deref(), chomp)?
            }
            Sep::Paragraph => paragraph_ranges_not_ascii(&inner, chomp),
        };
        return Ok((ranges, checked));
    }
    // An explicit separator is searched for in the receiver's own
    // bytes, so it keeps its own (#1502): a byte search with a
    // character-head check.
    if let Sep::Str(sep) = &sep {
        let sep_inner = sep.as_rstring_inner();
        return Ok((
            split_with_separator_ranges_aligned(&inner, &sep_inner, chomp),
            checked,
        ));
    }
    // An ASCII-compatible encoding never has `\n` or `\r` inside a
    // character (no trail byte is below 0x40), so its default and
    // paragraph separators are found in the raw bytes whatever the
    // receiver holds (#2579). Splitting a line off is a *byte*
    // operation: CRuby's `rb_str_enumerate_lines` scans for the
    // separator's bytes, which is what lets a receiver that is broken
    // in its own encoding still yield its lines (`"A\xFF\nB".lines`).
    let bytes = inner.as_bytes();
    let ranges = match sep {
        // A `nil` separator makes the whole receiver one line, and
        // `rb_str_enumerate_lines` pushes it without looking at its
        // length — so an empty receiver yields one empty line, where
        // every other separator yields none.
        Sep::Whole => vec![0..bytes.len()],
        Sep::Default => split_with_default_newline_ranges(bytes, chomp),
        Sep::Paragraph => split_paragraph_ranges(bytes, chomp),
        // Handled above.
        Sep::Str(_) => unreachable!(),
    };
    Ok((ranges, checked))
}

/// The code unit that is the character `c` (`\n` or `\r`) in an
/// encoding that is not ASCII-compatible: two or four bytes in the
/// UTF-16 / UTF-32 encodings with a byte order, and the one byte in the
/// dummy ones — UTF-7, the ISO-2022-JP family, and the UTF-16 / UTF-32
/// that go by their BOM, which CRuby walks as bytes.
fn unit_of(enc: crate::value::Encoding, c: u8) -> SmallVec<[u8; 4]> {
    use crate::value::Encoding as E;
    let mut unit: SmallVec<[u8; 4]> = smallvec::smallvec![0; enc.unit_width()];
    match enc {
        E::Utf16Be | E::Utf32Be => *unit.last_mut().unwrap() = c,
        _ => unit[0] = c,
    }
    unit
}

/// `chomp_newline` of `rb_str_enumerate_lines` on `b[start..end]`: the
/// newline that ends it goes, and the `\r` before that one. A bare `\r`
/// at the end stays, as does anything after a cut that is not on a
/// unit of the encoding.
fn chomp_newline_end(enc: crate::value::Encoding, b: &[u8], start: usize, end: usize) -> usize {
    let w = enc.unit_width();
    if (end - start) % w != 0 || end - start < w || b[end - w..end] != unit_of(enc, b'\n')[..] {
        return end;
    }
    let end = end - w;
    if end - start >= w && b[end - w..end] == unit_of(enc, b'\r')[..] {
        end - w
    } else {
        end
    }
}

/// The lines of a receiver whose encoding is not ASCII-compatible,
/// split on the default separator (`given` is `None`) or on one in the
/// receiver's own encoding — the only kind `rb_enc_check` lets through
/// for a receiver that is not empty.
///
/// The default `"\n"` is transcoded into the receiver's encoding, as a
/// BINARY String, which is where UTF-7 and ISO-2022-JP-2 have no
/// converter to offer and the BOM-carrying UTF-16 gets the four bytes
/// `FE FF 00 0A` to look for. `chomp:` then drops that separator from a
/// UTF-16LE line (CRuby decided the separator is no newline before it
/// transcoded it: one byte is not one character of UTF-16), and the
/// newline at the end of a line of a dummy encoding, with the `\r`
/// before it. A separator given in the receiver's encoding is a
/// newline when it is that one character.
fn line_ranges_not_ascii(
    store: &Store,
    inner: &RStringInner,
    given: Option<&RStringInner>,
    chomp: bool,
) -> Result<Vec<std::ops::Range<usize>>> {
    let enc = inner.encoding();
    let b = inner.as_bytes();
    let newline = unit_of(enc, b'\n');
    let (sep, is_newline) = match given {
        Some(sep) => (
            RStringInner::from_encoding(sep.as_bytes(), enc),
            sep.as_bytes() == &newline[..],
        ),
        None if enc.unit_width() > 1 => (RStringInner::from_encoding(&newline, enc), false),
        None => {
            let rs = crate::value::transcode_bytes_with_opts(
                b"\n",
                crate::value::Encoding::Ascii8,
                enc,
                &crate::value::transcode::TranscodeOpts::default(),
                store,
            )?;
            (RStringInner::from_encoding(&rs, enc), true)
        }
    };
    if !is_newline {
        return Ok(split_with_separator_ranges_aligned(inner, &sep, chomp));
    }
    let mut ranges = split_with_separator_ranges_aligned(inner, &sep, false);
    if chomp {
        for r in ranges.iter_mut() {
            r.end = chomp_newline_end(enc, b, r.start, r.end);
        }
    }
    Ok(ranges)
}

/// Paragraph mode (`lines("")`) on a receiver whose encoding is not
/// ASCII-compatible: the newlines are code units, so the paragraphs are
/// found in a picture of the receiver with one byte per unit — `\n`,
/// `\r` or anything else — and their ranges scaled back. A newline is
/// never half of a surrogate pair, so the units of UTF-16 are as good
/// as its characters here.
fn paragraph_ranges_not_ascii(inner: &RStringInner, chomp: bool) -> Vec<std::ops::Range<usize>> {
    let enc = inner.encoding();
    let b = inner.as_bytes();
    let w = enc.unit_width();
    if w == 1 {
        return split_paragraph_ranges(b, chomp);
    }
    let (newline, cr) = (unit_of(enc, b'\n'), unit_of(enc, b'\r'));
    let picture: Vec<u8> = b
        .chunks(w)
        .map(|unit| {
            if unit == &newline[..] {
                b'\n'
            } else if unit == &cr[..] {
                b'\r'
            } else {
                b'x'
            }
        })
        .collect();
    split_paragraph_ranges(&picture, chomp)
        .into_iter()
        .map(|r| (r.start * w).min(b.len())..(r.end * w).min(b.len()))
        .collect()
}

/// Build the line Values for `String#lines` (without a block) as
/// zero-copy shared (CoW) substrings of the receiver.
fn build_lines(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    rs_arg: Option<Value>,
    chomp: bool,
) -> Result<Vec<Value>> {
    let (receiver, ranges, _) = line_spans(vm, globals, receiver, rs_arg, chomp)?;
    Ok(ranges
        .into_iter()
        .map(|r| string_substring(receiver, r.start, r.end))
        .collect())
}

/// `String#each_line` / `#lines` with a block: yield each line to `bh`.
///
/// A receiver whose buffer can be shared is frozen into a snapshot
/// first (CRuby's `rb_str_new_frozen` in `rb_str_enumerate_lines`), and
/// each line is cut from it just before its yield, reading the bytes
/// the ranges were found in whatever the block does to the receiver.
/// Cutting every line up front instead kept all the lines of a large
/// receiver alive at once, so none of their cells could be reused while
/// the block ran (#2579). A small inline receiver has no buffer to
/// share and only a few short lines; those are copied out up front, as
/// a snapshot would be one more copy.
fn each_line_yield(
    vm: &mut Executor,
    globals: &mut Globals,
    bh: BlockHandler,
    receiver: Value,
    rs_arg: Option<Value>,
    chomp: bool,
) -> Result<()> {
    let (receiver, ranges, sep) = line_spans(vm, globals, receiver, rs_arg, chomp)?;
    let shareable = receiver.is_frozen() || {
        let inner = receiver.as_rstring_inner();
        inner.is_shared() || inner.owned_spilled()
    };
    let lines = if shareable {
        let source = string_snapshot(receiver);
        vm.temp_push(source);
        Lines::Lazy(source, ranges)
    } else {
        let lines: Vec<Value> = ranges
            .into_iter()
            .map(|r| string_substring(receiver, r.start, r.end))
            .collect();
        for &line in &lines {
            vm.temp_push(line);
        }
        Lines::Eager(lines)
    };
    yield_lines(vm, globals, bh, lines, sep)
}

/// The lines [`yield_lines`] hands out: cut from a frozen snapshot one
/// at a time, or already cut (and rooted by the caller).
enum Lines {
    Lazy(Value, Vec<std::ops::Range<usize>>),
    Eager(Vec<Value>),
}

impl Lines {
    fn len(&self) -> usize {
        match self {
            Lines::Lazy(_, ranges) => ranges.len(),
            Lines::Eager(lines) => lines.len(),
        }
    }

    fn get(&self, i: usize) -> Value {
        match self {
            Lines::Lazy(source, ranges) => {
                string_substring(*source, ranges[i].start, ranges[i].end)
            }
            Lines::Eager(lines) => lines[i],
        }
    }
}

/// Where the lines of `String#lines` / `#each_line` are: the String to
/// cut them from (the receiver, or the copy of it a separator's
/// `to_str` sees), their byte ranges in it, and the separator a block
/// must leave as it was.
fn line_spans(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    rs_arg: Option<Value>,
    chomp: bool,
) -> Result<(Value, Vec<std::ops::Range<usize>>, Option<LinesSep>)> {
    // `rb_str_enumerate_lines` looks at the separator only so far as to
    // see whether it is nil, which makes the receiver one line whatever
    // it holds, and then leaves an empty receiver: nothing is converted,
    // checked against the receiver or — the default separator, for a
    // receiver in a wide or dummy encoding — transcoded into the
    // receiver's encoding. `"".lines(1)` is [], and so is `lines` on an
    // empty UTF-7 String, which has no converter to ask (#2814).
    let slurps = match rs_arg {
        None => globals.rs().is_nil(),
        Some(arg) => arg.is_nil(),
    };
    if !slurps && receiver.as_rstring_inner().as_bytes().is_empty() {
        return Ok((receiver, vec![], None));
    }
    // A separator that is not a String (or nil) yet is converted with
    // the receiver already frozen (`rb_str_new_frozen` first).
    let receiver = match rs_arg {
        Some(rs) if !rs.is_nil() && !all_strings([rs]) => receiver_copy(vm, receiver),
        _ => receiver,
    };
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
    Ok((receiver, ranges, sep))
}

/// The separator `each_line`'s block must leave as it was, and whether
/// the last line came from a hit of it (rather than being the rest of
/// the receiver after the last hit, which CRuby yields unchecked).
#[derive(Clone, Copy)]
struct LinesSep {
    sep: Value,
    last_checked: bool,
}

/// Yield `lines` to `bh`, checking the separator against a snapshot
/// after each line that came from a hit of it (`str_mod_check(rs,
/// &rs_snap)` in `rb_str_enumerate_lines`, with ruby/ruby#20626): a
/// block that changed it is `RuntimeError: string modified`. Runs inside
/// the caller's temp scope, which roots what `lines` holds.
fn yield_lines(
    vm: &mut Executor,
    globals: &mut Globals,
    bh: BlockHandler,
    lines: Lines,
    sep: Option<LinesSep>,
) -> Result<()> {
    let snap = match sep {
        Some(LinesSep { sep, last_checked }) => {
            vm.temp_push(sep);
            Some((sep, take_str_snapshot(vm, sep), last_checked))
        }
        None => None,
    };
    let data = vm.get_block_data(globals, bh)?;
    let count = lines.len();
    for i in 0..count {
        let line = lines.get(i);
        vm.invoke_block(globals, &data, &[line])?;
        if let Some((sep, snap, last_checked)) = &snap
            && (i + 1 < count || *last_checked)
        {
            snap.check(*sep)?;
        }
    }
    Ok(())
}

/// Default-newline splitter (CRuby treats the unspecified separator as
/// "\n" but also allows the line to end with `\r\n` or a bare `\r`,
/// which matters only for `chomp: true`). Returns byte ranges into `b`.
fn split_with_default_newline_ranges(b: &[u8], chomp: bool) -> Vec<std::ops::Range<usize>> {
    // `memchr` pays a setup per call that a short rest does not repay.
    let next_newline = |from: usize| {
        let rest = &b[from..];
        if rest.len() < 16 {
            rest.iter().position(|&c| c == b'\n')
        } else {
            memchr::memchr(b'\n', rest)
        }
        .map(|p| p + from)
    };
    let mut out = Vec::new();
    let mut start = 0usize;
    while let Some(nl) = next_newline(start) {
        let mut end = nl + 1;
        if chomp {
            // `chomp` removes the separator, and the `\r` before it —
            // never a bare `\r` that ends the receiver, which is not a
            // line terminator: `"a\r".lines(chomp: true)` is `["a\r"]`.
            end = if nl > start && b[nl - 1] == b'\r' {
                nl - 1
            } else {
                nl
            };
        }
        out.push(start..end);
        start = nl + 1;
    }
    if start < b.len() {
        out.push(start..b.len());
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
fn to_i(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    str_to_i(vm, globals, lfp.self_val(), arg0_)
}

/// `String#to_i(base)` on the String *self_* (`rb_str_to_inum` with
/// `badcheck` 0 too).
pub(crate) fn str_to_i(
    vm: &mut Executor,
    globals: &mut Globals,
    self_: Value,
    arg0_: Option<Value>,
) -> Result<Value> {
    let inner = self_.as_rstring_inner();
    must_ascii_compatible(&globals.store, &inner)?;
    if arg0_.is_none()
        && let Some(i) = decimal_prefix(inner.as_bytes())
    {
        return Ok(Value::integer(i));
    }
    // Only the ASCII prefix is read, so a byte that is no character
    // just ends the number (`"12\xFF3".to_i` is 12).
    let lossy = String::from_utf8_lossy(inner.as_bytes());
    let s: &str = &lossy;
    let radix = if let Some(arg0) = arg0_ {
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
    let (s, sign) = strip_sign(skip_c_space(s));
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

/// CRuby's `ISSPACE`: space and `\t` … `\r`. These are the blanks a
/// number in a String may be preceded by (and, for the strict
/// conversions of `Kernel`, followed by) — not Unicode's `White_Space`,
/// which is what `str::trim` strips: `"\u00A012".to_i` is 0 (#2787).
pub(crate) fn is_c_space(c: char) -> bool {
    matches!(c, ' ' | '\t'..='\r')
}

/// *s* without its leading [`is_c_space`] characters.
pub(crate) fn skip_c_space(s: &str) -> &str {
    s.trim_start_matches(is_c_space)
}

/// *s* without its leading and trailing [`is_c_space`] characters.
pub(crate) fn trim_c_space(s: &str) -> &str {
    s.trim_matches(is_c_space)
}

/// `String#to_i` with no radix, for the everyday shape: optional ASCII
/// blanks, an optional sign, then at most 18 decimal digits (no
/// overflow to check) ended by the end of the string or by an ASCII
/// byte that is no part of a number. `None` hands everything else to
/// the general parser: an underscore, a `0d` prefix, a longer number,
/// and a non-ASCII byte in front of or right after the digits. The
/// blanks are [`is_c_space`]'s.
fn decimal_prefix(bytes: &[u8]) -> Option<i64> {
    let mut i = 0;
    while let Some(&b) = bytes.get(i)
        && (b == b' ' || (b'\t'..=b'\r').contains(&b))
    {
        i += 1;
    }
    let negative = match bytes.get(i) {
        Some(b'-') => {
            i += 1;
            true
        }
        Some(b'+') => {
            i += 1;
            false
        }
        _ => false,
    };
    let start = i;
    let mut n = 0i64;
    while let Some(&b) = bytes.get(i) {
        if !b.is_ascii_digit() {
            if b == b'_' || !b.is_ascii() || (i == start + 1 && n == 0 && (b | 0x20) == b'd') {
                return None;
            }
            break;
        }
        if i - start >= 18 {
            return None;
        }
        n = n * 10 + (b - b'0') as i64;
        i += 1;
    }
    Some(if negative { -n } else { n })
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
    let s = skip_c_space(&lossy);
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
    let s = skip_c_space(&lossy);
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
    // No blank is skipped here: *s* is what follows the sign and the
    // base prefix, where only a digit continues the number —
    // `"- 12".to_i` is 0 (#2787).
    for c in s.chars() {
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
    // No blank is skipped here: *s* is what follows the sign and the
    // base prefix, where only a digit continues the number —
    // `"- 12".to_i` is 0 (#2787).
    for c in s.chars() {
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
fn case_method(globals: &Globals, self_val: Value, arg0: &[Value], op: CaseOp) -> Result<Value> {
    let mode = parse_case_options(arg0, op)?;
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
    mut self_val: Value,
    arg0: &[Value],
    op: CaseOp,
) -> Result<Value> {
    let mode = parse_case_options(arg0, op)?;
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
fn upcase(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method(globals, lfp.self_val(), rest, CaseOp::Upcase)
}

///
/// ### String#upcase!
///
/// - upcase!(*options) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/upcase=21.html]
#[monoruby_builtin]
fn upcase_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method_bang(vm, globals, lfp.self_val(), rest, CaseOp::Upcase)
}

///
/// ### String#downcase
///
/// - downcase(*options) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/downcase.html]
#[monoruby_builtin]
fn downcase(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method(globals, lfp.self_val(), rest, CaseOp::Downcase)
}

///
/// ### String#downcase!
///
/// - downcase!(*options) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/downcase=21.html]
#[monoruby_builtin]
fn downcase_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method_bang(vm, globals, lfp.self_val(), rest, CaseOp::Downcase)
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
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method(globals, lfp.self_val(), rest, CaseOp::Capitalize)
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
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method_bang(vm, globals, lfp.self_val(), rest, CaseOp::Capitalize)
}

///
/// ### String#swapcase
///
/// - swapcase(*options) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/swapcase.html]
#[monoruby_builtin]
fn swapcase(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method(globals, lfp.self_val(), rest, CaseOp::Swapcase)
}

///
/// ### String#swapcase!
///
/// - swapcase!(*options) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/swapcase=21.html]
#[monoruby_builtin]
fn swapcase_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    case_method_bang(vm, globals, lfp.self_val(), rest, CaseOp::Swapcase)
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
fn parse_case_options(args: &[Value], op: CaseOp) -> Result<CaseMode> {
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
    self_val: Value,
    f: impl FnOnce(&mut Executor, Value) -> Result<Value>,
) -> Result<Value> {
    vm.with_temp_scope(|vm| {
        let self_ = receiver_copy(vm, self_val);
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
fn delete(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    if !all_strings(args.iter().copied()) {
        return converting_on_a_copy(vm, lfp.self_val(), |vm, self_| {
            let result = delete_compute(vm, globals, self_, args, false)?;
            Ok(Value::string_from_inner(result))
        });
    }
    let result = delete_compute(vm, globals, lfp.self_val(), args, false)?;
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
fn delete_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    // The frozen check is inside, where `rb_str_delete_bang` has it:
    // after the sets are read (#2662).
    let result = delete_compute(vm, globals, lfp.self_val(), rest, true)?;
    let mut self_ = lfp.self_val();
    if result.as_bytes().len() == self_.as_rstring_inner().as_bytes().len() {
        return Ok(Value::nil());
    }
    self_.replace_with_inner(result);
    Ok(self_)
}

///
/// Where `delete!` / `squeeze!` turn from their arguments to the
/// receiver: CRuby's `str_modify_keep_cr`, which comes after every set is
/// converted, checked against the receiver's encoding and parsed, and
/// before the walk that refuses a broken receiver. So a frozen receiver
/// reports a bad argument first, and its FrozenError before its own
/// invalid bytes (#2662). `bang` is false for the non-bang forms, which
/// build a new String. (`tr!` / `tr_s!` keep the same order in
/// [`tr_bang`].)
///
#[inline(always)]
fn sets_read(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_val: Value,
    bang: bool,
) -> Result<()> {
    if bang {
        self_val.ensure_string_mutable(vm, globals)?;
    }
    Ok(())
}

/// Shared body of `String#delete` / `String#delete!` (`bang`: see
/// [`sets_read`]). Has a byte-level fast path for ASCII receivers and
/// falls back to `chars()` for multibyte content.
fn delete_compute(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    args: &[Value],
    bang: bool,
) -> Result<RStringInner> {
    let inner = self_val.as_rstring_inner();
    // `rb_str_delete_bang` leaves an empty receiver before it counts,
    // converts or parses its arguments, and before it asks whether the
    // receiver is frozen: `"".freeze.delete!` is nil.
    if inner.as_bytes().is_empty() {
        return Ok(RStringInner::from_encoding_scanned(&[], inner.encoding()));
    }
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 0, expected 1+)",
        ));
    }
    check_selector_encodings(globals, &inner, args)?;
    if let Some(b) = single_ascii_byte_set(args, &inner) {
        // An ASCII-only or valid UTF-8 receiver: never a broken one.
        sets_read(vm, globals, self_val, bang)?;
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
        sets_read(vm, globals, self_val, bang)?;
        mustnot_broken(&inner)?;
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
    // descending byte range and raises. Each set is converted and parsed
    // before the next one is looked at, as in `rb_str_delete_bang`'s
    // loop: `delete("z-a", 1)` is the invalid range, not the TypeError.
    let sets: Vec<Charset> = args
        .iter()
        .map(|arg| Charset::parse(&tr_set_view(vm, globals, *arg)?))
        .collect::<Result<_>>()?;
    sets_read(vm, globals, self_val, bang)?;
    mustnot_broken(&inner)?;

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
fn tr(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    if all_strings([arg0, arg1]) {
        return tr_body(vm, globals, arg0, arg1, lfp.self_val(), false, None);
    }
    converting_on_a_copy(vm, lfp.self_val(), |vm, self_| {
        let converted = tr_convert_sets(vm, globals, arg0, arg1)?;
        tr_body(vm, globals, arg0, arg1, self_, false, Some(converted))
    })
}

///
/// The body of `String#tr` (`squeeze` false) and `String#tr_s`, in the
/// order of [`tr_bang`] without its frozen check: CRuby runs `tr_trans`
/// on a copy of the receiver. `converted` is [`tr_convert_sets`]'s
/// answer when a set was not a String.
///
#[inline(always)]
fn tr_body(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Value,
    self_: Value,
    squeeze: bool,
    converted: Option<(String, String)>,
) -> Result<Value> {
    let inner = self_.as_rstring_inner();
    // An empty receiver is asked nothing more, and neither are the
    // sets: `"".tr("z-a", "b")` is "".
    if inner.as_bytes().is_empty() {
        return Ok(Value::string_from_inner(
            RStringInner::from_encoding_scanned(&[], inner.encoding()),
        ));
    }
    check_tr_arg_encodings(globals, &inner, arg0, arg1)?;
    // The walk is what meets a broken receiver's invalid bytes, after
    // the sets are parsed: a bad set is reported first.
    let broken = tr_refuses_receiver(inner, squeeze || tr_deletes(arg1, &converted));
    // The character walk goes first: the paths below read the sets
    // through the surrogate view, where a Shift_JIS `"ひ-ん"` is a
    // descending byte range and raises before anything has matched.
    if let Some((enc, src_enc, f, t)) = tr_sets_cp(globals, &inner, arg0, arg1)? {
        if broken {
            tr_parse_cp_sets(&f, &t)?;
            return Err(broken_receiver(inner));
        }
        let (b, changed) = tr_translate_cp(&inner, enc, &f, &t, squeeze)?;
        // `tr_trans` runs on a copy of the receiver and gives it the
        // negotiated encoding only once it has translated a character:
        // with nothing in the set the copy is the receiver's bytes in
        // the receiver's encoding — `"abc".b.tr("あ", "a")` is BINARY
        // (#2790). One case is left as it was, with CRuby: `#tr_s`
        // whose replacement alone moved the encoding. There `tr_trans`
        // compares each kept character with the bytes *after* it
        // (its `s` is already advanced), takes that for a change, and
        // the result has the negotiated encoding all the same.
        if !changed && !(squeeze && src_enc != enc) {
            return Ok(string_whole(self_));
        }
        return Ok(Value::string_from_inner(
            RStringInner::from_encoding_scanned(&b, enc),
        ));
    }
    if !broken
        && converted.is_none()
        && let Some((bytes, _)) = ascii_tr_translate_bytes(inner, arg0, arg1, squeeze)?
    {
        return Ok(Value::string_from_inner(RStringInner::from_ascii_bytes(
            bytes,
            inner.encoding(),
        )));
    }
    let (from, to) = match converted {
        Some(sets) => sets,
        None => {
            let from = tr_set_view(vm, globals, arg0)?;
            (from, tr_set_view(vm, globals, arg1)?)
        }
    };
    if broken {
        tr_build_map(&from, &to)?;
        return Err(broken_receiver(inner));
    }
    if let Some((bytes, _)) = ascii_tr_translate(inner, &from, &to, squeeze)? {
        return Ok(Value::string_from_inner(RStringInner::from_ascii_bytes(
            bytes,
            inner.encoding(),
        )));
    }
    let mapped = inner.needs_byte_mapping();
    let rec = inner.regex_view()?;
    let (res, _) = tr_translate(&rec, &from, &to, squeeze)?;
    Ok(transform_result(&res, self_, mapped))
}

///
/// The two sets of `tr` / `tr_s` / `tr!` / `tr_s!` when one of them is
/// not a String. `tr_trans` converts both (`StringValue`) before it
/// looks at anything else: such a set is a TypeError even for an empty
/// receiver, and before the other set is checked against the receiver's
/// encoding. A converted set takes the `char` path.
///
#[cold]
fn tr_convert_sets(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Value,
) -> Result<(String, String)> {
    let from = tr_set_view(vm, globals, arg0)?;
    Ok((from, tr_set_view(vm, globals, arg1)?))
}

///
/// ### String#tr!
///
/// - tr!(pattern, replace) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/tr=21.html]
#[monoruby_builtin]
fn tr_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    tr_bang(vm, globals, lfp.self_val(), arg0, arg1, false)
}

///
/// Whether the replacement of a `tr` is empty. `tr_trans` hands such a
/// call to `rb_str_delete_bang`, whose walk decodes every character
/// outside ASCII and so refuses any broken receiver, as a squeeze does
/// (#2805): `"a\xE9".force_encoding("US-ASCII").tr("b", "")` raises.
///
#[inline(always)]
fn tr_deletes(arg1: Value, converted: &Option<(String, String)>) -> bool {
    match converted {
        Some((_, to)) => to.is_empty(),
        None => arg1.as_rstring_inner().as_bytes().is_empty(),
    }
}

///
/// Whether `tr` / `tr_s` refuse this receiver as broken in its own
/// encoding ([`mustnot_broken`]): `#tr_s` squeezes, which CRuby refuses
/// on any broken receiver, and so does a `#tr` that deletes
/// ([`tr_deletes`]); any other `#tr` walks characters only where the
/// encoding has them ([`mustnot_broken_multibyte`]).
///
#[inline(always)]
fn tr_refuses_receiver(inner: &RStringInner, squeeze: bool) -> bool {
    !inner.is_valid_encoding() && (squeeze || multibyte_encoding(inner.encoding()))
}

///
/// `tr!` / `tr_s!` on a receiver that is broken in its own encoding.
/// CRuby meets the invalid bytes only in its walk, which comes after the
/// sets are parsed and after `str_modify_keep_cr`: a bad set (`parsed`)
/// is reported first, then a frozen receiver, then the invalid bytes.
///
#[cold]
fn tr_bang_broken_receiver(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_: Value,
    parsed: Result<()>,
) -> MonorubyErr {
    match parsed.and_then(|_| self_.ensure_string_mutable(vm, globals)) {
        Ok(()) => broken_receiver(self_.as_rstring_inner()),
        Err(err) => err,
    }
}

///
/// The body of `String#tr!` (`squeeze` false) and `String#tr_s!`.
///
/// The order is `tr_trans`'s: both sets are converted; an empty receiver
/// is nil; the sets are checked against the receiver's encoding and
/// parsed; only then is the receiver asked whether it may be modified
/// (#2662), and walked.
///
#[inline(always)]
fn tr_bang(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_: Value,
    arg0: Value,
    arg1: Value,
    squeeze: bool,
) -> Result<Value> {
    let converted = if arg0.is_rstring().is_some() && arg1.is_rstring().is_some() {
        None
    } else {
        Some(tr_convert_sets(vm, globals, arg0, arg1)?)
    };
    // An empty receiver is asked nothing more, and neither are the
    // sets: `"".freeze.tr!("z-a", "b")` is nil.
    if self_.as_rstring_inner().as_bytes().is_empty() {
        return Ok(Value::nil());
    }
    check_tr_arg_encodings(globals, &self_.as_rstring_inner(), arg0, arg1)?;
    let broken = tr_refuses_receiver(
        self_.as_rstring_inner(),
        squeeze || tr_deletes(arg1, &converted),
    );
    // The character walk goes first: the paths below read the sets
    // through the surrogate view, where a Shift_JIS `"ひ-ん"` is a
    // descending byte range and raises before anything has matched.
    if let Some((enc, _, f, t)) = tr_sets_cp(globals, &self_.as_rstring_inner(), arg0, arg1)? {
        if broken {
            let parsed = tr_parse_cp_sets(&f, &t).map(|_| ());
            return Err(tr_bang_broken_receiver(vm, globals, self_, parsed));
        }
        let (b, changed) = tr_translate_cp(&self_.as_rstring_inner(), enc, &f, &t, squeeze)?;
        self_.ensure_string_mutable(vm, globals)?;
        if !changed {
            return Ok(Value::nil());
        }
        self_.replace_with_inner(RStringInner::from_encoding_scanned(&b, enc));
        return Ok(self_);
    }
    if !broken
        && converted.is_none()
        && let Some(done) =
            ascii_tr_translate_bytes(self_.as_rstring_inner(), arg0, arg1, squeeze)?
    {
        return tr_bang_ascii(vm, globals, self_, done);
    }
    let (from, to) = match converted {
        Some(sets) => sets,
        None => {
            let from = tr_set_view(vm, globals, arg0)?;
            (from, tr_set_view(vm, globals, arg1)?)
        }
    };
    if broken {
        let parsed = tr_build_map(&from, &to).map(|_| ());
        return Err(tr_bang_broken_receiver(vm, globals, self_, parsed));
    }
    if let Some(done) = ascii_tr_translate(self_.as_rstring_inner(), &from, &to, squeeze)? {
        return tr_bang_ascii(vm, globals, self_, done);
    }
    let inner = self_.as_rstring_inner();
    let mapped = inner.needs_byte_mapping();
    let enc = inner.encoding();
    let rec = inner.regex_view()?.into_owned();
    let (res, changed) = tr_translate(&rec, &from, &to, squeeze)?;
    self_.ensure_string_mutable(vm, globals)?;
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

/// The end of [`tr_bang`] on an ASCII-only receiver, given what
/// [`ascii_tr_translate`] made of it: the frozen check comes after the
/// sets are parsed, and an untouched receiver is nil.
fn tr_bang_ascii(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_: Value,
    (bytes, changed): (SmallVec<[u8; STRING_INLINE_CAP]>, bool),
) -> Result<Value> {
    self_.ensure_string_mutable(vm, globals)?;
    if !changed {
        return Ok(Value::nil());
    }
    let enc = self_.as_rstring_inner().encoding();
    self_.replace_with_inner(RStringInner::from_ascii_bytes(bytes, enc));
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
fn tr_s(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    if all_strings([arg0, arg1]) {
        return tr_body(vm, globals, arg0, arg1, lfp.self_val(), true, None);
    }
    converting_on_a_copy(vm, lfp.self_val(), |vm, self_| {
        let converted = tr_convert_sets(vm, globals, arg0, arg1)?;
        tr_body(vm, globals, arg0, arg1, self_, true, Some(converted))
    })
}

///
/// ### String#tr_s!
///
/// - tr_s!(pattern, replace) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/tr_s=21.html]
#[monoruby_builtin]
fn tr_s_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    tr_bang(vm, globals, lfp.self_val(), arg0, arg1, true)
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
    ascii_tr_translate_chars(self_inner, from.chars(), to.chars(), squeeze)
}

/// [`ascii_tr_translate`] with both sets ASCII-only Strings, read where
/// they are: no copy of a set, and none of its members on the heap
/// while there are few. `None` unless the receiver is ASCII-only too.
fn ascii_tr_translate_bytes(
    self_inner: &RStringInner,
    from: Value,
    to: Value,
    squeeze: bool,
) -> Result<Option<(SmallVec<[u8; STRING_INLINE_CAP]>, bool)>> {
    if let Some(from) = from.is_rstring_inner()
        && let Some(to) = to.is_rstring_inner()
        && self_inner.is_ascii_only()
        && from.as_bytes().is_ascii()
        && to.as_bytes().is_ascii()
    {
        return ascii_tr_translate_chars(
            self_inner,
            ascii_set_chars(from.as_bytes()),
            ascii_set_chars(to.as_bytes()),
            squeeze,
        );
    }
    Ok(None)
}

fn ascii_tr_translate_chars<I: Iterator<Item = char> + Clone>(
    self_inner: &RStringInner,
    from: I,
    to: I,
    squeeze: bool,
) -> Result<Option<(SmallVec<[u8; STRING_INLINE_CAP]>, bool)>> {
    if !self_inner.is_ascii_only() {
        return Ok(None);
    }
    let mut from_chars: SmallVec<[char; 32]> = SmallVec::new();
    let from_negated = expand_tr_chars(from, true, |c| from_chars.push(c))?;
    if !from_chars.iter().all(|c| c.is_ascii()) {
        return Ok(None);
    }
    let self_bytes = self_inner.as_bytes();

    // Empty `to` ⇒ pure deletion (negation flips which bytes drop).
    if to.clone().next().is_none() {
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

    let mut to_chars: SmallVec<[char; 32]> = SmallVec::new();
    expand_tr_chars(to, false, |c| to_chars.push(c))?;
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
    let negated = expand_tr_chars(spec.chars(), source, |c| chars.push(c))?;
    Ok((chars, negated))
}

/// [`expand_tr_spec_with`] over any walk of the set's characters, each
/// member handed to `push`; the answer is whether the set is negated.
fn expand_tr_chars(
    spec: impl Iterator<Item = char> + Clone,
    source: bool,
    mut push: impl FnMut(char),
) -> Result<bool> {
    let several = spec.clone().nth(1).is_some();
    let mut iter = spec.peekable();
    let negated = if source && iter.peek() == Some(&'^') && several {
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
                        push(c);
                    }
                }
                continue;
            }
        }
        push(ch);
    }
    Ok(negated)
}

/// The characters of an ASCII-only set, for [`expand_tr_chars`].
fn ascii_set_chars(set: &[u8]) -> impl Iterator<Item = char> + Clone + '_ {
    set.iter().map(|&b| b as char)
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
) -> Result<
    Option<(
        crate::value::Encoding,
        crate::value::Encoding,
        Vec<u32>,
        Vec<u32>,
    )>,
> {
    let mut enc = recv.encoding();
    let mut src_enc = enc;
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
    for (i, v) in [a, b].into_iter().enumerate() {
        let Some(s) = v.is_rstring_inner() else {
            return Ok(None);
        };
        if i == 1 {
            src_enc = enc;
        }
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
    Ok(Some((enc, src_enc, from, to)))
}

/// The two sets of [`tr_translate_cp`], parsed: every error a set can
/// raise there comes from here. No replacement set at all is `None`.
fn tr_parse_cp_sets(from: &[u32], to: &[u32]) -> Result<(CpCharset, Option<CpCharset>)> {
    let from_set = CpCharset::parse(from)?;
    let to_set = if to.is_empty() {
        None
    } else {
        Some(CpCharset::parse_literal(to)?)
    };
    Ok((from_set, to_set))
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
    let (from_set, to_set) = tr_parse_cp_sets(from, to)?;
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
fn count(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 0, expected 1+)",
        ));
    }
    let self_ = lfp.self_val();
    let inner = self_.as_rstring_inner();
    if inner.as_bytes().is_empty() {
        empty_receiver_sets(vm, globals, inner.encoding(), args)?;
        return Ok(Value::integer(0));
    }
    check_selector_encodings(globals, inner, args)?;
    if let Some(b) = single_ascii_byte_set(args, inner) {
        // An ASCII-only or valid UTF-8 receiver: never a broken one.
        let n = memchr::memchr_iter(b, inner.as_bytes()).count();
        return Ok(Value::integer(n as i64));
    }
    // Non-UTF-8 receiver: walk the encoding-aware char iterator. The
    // walk is what meets a broken receiver's invalid bytes, after the
    // sets are read: a bad set is reported first (`rb_str_count`).
    if let Some(sets) = nonutf8_charsets(globals, &inner, args)? {
        mustnot_broken(inner)?;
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
    // descending byte range and raises. Each set is converted and parsed
    // before the next one is looked at: `count("z-a", 1)` is the invalid
    // range, not the TypeError.
    let sets: Vec<Charset> = args
        .iter()
        .map(|arg| Charset::parse(&tr_set_view(vm, globals, *arg)?))
        .collect::<Result<_>>()?;
    mustnot_broken(inner)?;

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
fn squeeze(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    if !all_strings(rest.iter().copied()) {
        return converting_on_a_copy(vm, lfp.self_val(), |vm, self_| {
            let inner = squeeze_compute(vm, globals, self_, rest, false)?;
            Ok(Value::string_from_inner(inner))
        });
    }
    let inner = squeeze_compute(vm, globals, lfp.self_val(), rest, false)?;
    Ok(Value::string_from_inner(inner))
}

///
/// ### String#squeeze!
///
/// - squeeze!(*chars) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/squeeze=21.html]
#[monoruby_builtin]
fn squeeze_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] rest: &[Value],
) -> Result<Value> {
    // The frozen check is inside, where `rb_str_squeeze_bang` has it:
    // after the sets are read (#2662).
    let result = squeeze_compute(vm, globals, lfp.self_val(), rest, true)?;
    let mut self_ = lfp.self_val();
    if result.as_bytes() == self_.as_rstring_inner().as_bytes() {
        return Ok(Value::nil());
    }
    self_.replace_with_inner(result);
    Ok(self_)
}

/// Apply the squeeze. Empty argument list squeezes every character.
/// Has a byte-level fast path for ASCII receivers, falls back to a
/// `chars()` walk otherwise. `bang`: see [`sets_read`].
fn squeeze_compute(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    args: &[Value],
    bang: bool,
) -> Result<RStringInner> {
    let inner = self_val.as_rstring_inner();
    if inner.as_bytes().is_empty() && !args.is_empty() {
        let enc = inner.encoding();
        empty_receiver_sets(vm, globals, enc, args)?;
        sets_read(vm, globals, self_val, bang)?;
        return Ok(RStringInner::from_encoding_scanned(&[], enc));
    }
    check_selector_encodings(globals, &inner, args)?;
    if let Some(b) = single_ascii_byte_set(args, &inner) {
        // An ASCII-only or valid UTF-8 receiver: never a broken one.
        sets_read(vm, globals, self_val, bang)?;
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
        sets_read(vm, globals, self_val, bang)?;
        mustnot_broken_multibyte(&inner)?;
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
    // descending byte range and raises. Each set is converted and parsed
    // before the next one is looked at, as in `rb_str_squeeze_bang`'s
    // loop: `squeeze("z-a", 1)` is the invalid range, not the TypeError.
    let sets: Vec<Charset> = args
        .iter()
        .map(|a| Charset::parse(&tr_set_view(vm, globals, *a)?))
        .collect::<Result<_>>()?;
    sets_read(vm, globals, self_val, bang)?;
    mustnot_broken_multibyte(&inner)?;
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
///   encoding than the receiver, which has some of its own →
///   `Encoding::CompatibilityError` (CRuby behaviour, e.g.
///   `euc.count("あ")` for an `euc` that is not 7-bit).
/// - `Ok(None)`        — UTF-8 receiver (its view is the string
///   itself, so the existing `char` path is already per character),
///   or a set that is not a String.
fn nonutf8_charsets(
    globals: &Globals,
    recv: &RStringInner,
    args: &[Value],
) -> Result<Option<Vec<CpCharset>>> {
    // A US-ASCII receiver that is broken has no UTF-8 view to walk, and
    // CRuby does not ask for one: it is `single_byte_optimizable`, so
    // each byte is its own character and the codepoint path below is
    // that byte walk.
    // A set with characters of its own in another encoding than the
    // receiver's got here because the receiver is 7-bit, and is read in
    // that encoding of its own below, whatever the receiver's is: the
    // view the `char` path would take of it is another String, in which
    // the `a` that is the second byte of a Shift_JIS character is a
    // member, and a range between two of its characters can run
    // backwards (#2834).
    let foreign_set = |a: &Value| {
        a.is_rstring_inner()
            .is_some_and(|s| !s.as_bytes().is_ascii() && s.encoding() != recv.encoding())
    };
    if (matches!(recv.encoding(), crate::value::Encoding::Utf8(_))
        || (recv.encoding().is_utf8_compatible() && recv.is_valid_encoding()))
        && !(args.iter().any(foreign_set) && recv.is_ascii_only())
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
        // The encoding the set is read in is the one `rb_enc_check`
        // answers for the pair. A set with characters of its own in
        // another encoding has that one only against a receiver that is
        // 7-bit, whose bytes are the same characters in either: none of
        // the set's wide members can be in it, but its ASCII ones, a
        // range that runs up from one and a `^` in front still say what
        // matches — `"aab".encode("EUC-JP").count("^あ")` is 3 (#2834).
        let set_enc = if !s.as_bytes().is_ascii() && s.encoding() != recv.encoding() {
            if !recv.is_ascii_only() {
                return Err(MonorubyErr::incompatible_encoding(
                    &globals.store,
                    recv.encoding(),
                    s.encoding(),
                ));
            }
            s.encoding()
        } else {
            recv.encoding()
        };
        sets.push(CpCharset::parse(&set_codepoints(set_enc, &s)?)?);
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
fn sum(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let bits = if let Some(arg0) = arg0_ {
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
fn replace(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    // `rb_str_replace`: replacing a String with itself is done already.
    if arg0.id() == lfp.self_val().id() {
        return Ok(lfp.self_val());
    }
    // Preserve the source string's bytes *and* its encoding (CRuby's
    // `String#replace` copies both). `coerce_to_string` returned a
    // bare Rust String which loses encoding information; instead we
    // route through `coerce_to_rstring` and clone the inner.
    let other = arg0.coerce_to_rstring(vm, globals)?;
    let new_inner = crate::value::rvalue::string_copy_inner(other.as_val());
    lfp.self_val().replace_with_inner(new_inner);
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
fn initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    #[kw(encoding)] encoding_: Option<Value>,
    #[kw] capacity: Option<Value>,
) -> Result<Value> {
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
    let enc_arg = given(encoding_);
    let cap_arg = given(capacity);
    if let Some(other) = arg0 {
        lfp.self_val().ensure_string_mutable(vm, globals)?;
        // Go through `coerce_to_rstring` and clone the inner so the
        // source string's encoding is preserved.
        let other = other.coerce_to_rstring(vm, globals)?;
        let inner = crate::value::rvalue::string_copy_inner(other.as_val());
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
fn center(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    pad_builtin(vm, globals, lfp.self_val(), arg0, arg1, PadSide::Center)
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
    // The everyday case: ASCII-only text ending in a letter or digit
    // that does not carry. Only that last byte changes.
    if inner.is_known_single_byte()
        && let Some(&last) = inner.as_bytes().last()
        && last.is_ascii_alphanumeric()
        && !matches!(last, b'9' | b'z' | b'Z')
    {
        let mut out = RStringInner::from_substring(inner, 0, inner.len());
        out.set_byte(inner.len() - 1, last + 1);
        return Ok(Value::string_from_inner(out));
    }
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
fn unpack(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    #[kw(offset)] offset_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let offset = unpack_offset(vm, globals, offset_, self_.as_rstring_inner().len())?;
    let template = arg0.coerce_to_rstring(vm, globals)?;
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
fn unpack1(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    #[kw(offset)] offset_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let offset = unpack_offset(vm, globals, offset_, self_.as_rstring_inner().len())?;
    let template = arg0.coerce_to_rstring(vm, globals)?;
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

fn unpack_offset(
    vm: &mut Executor,
    globals: &mut Globals,
    arg1: Option<Value>,
    len: usize,
) -> Result<usize> {
    match arg1 {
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
fn scrub(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    scrub_one_way_only(arg0, lfp.block())?;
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
        let repl = scrub_replacement(vm, globals, arg0, inner.encoding())?;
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
fn scrub_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    scrub_one_way_only(arg0, lfp.block())?;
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
        let repl = scrub_replacement(vm, globals, arg0, inner.encoding())?;
        inner.scrub(&repl)?
    };
    // The receiver is being modified, so it must not be frozen. CRuby
    // checks this only when an actual replacement occurs (it raises
    // FrozenError after running the block, not before).
    self_.ensure_not_frozen(&globals.store)?;
    self_.replace_with_inner(scrubbed);
    Ok(self_)
}

/// A replacement and a block name the same thing two ways, and CRuby
/// refuses the call rather than pick one — before it looks at the
/// receiver, so a valid one raises just the same, and before it looks
/// at the argument, so `123` is refused for being given rather than
/// for not being a String. `nil` counts as no replacement (#1604).
fn scrub_one_way_only(arg0: Option<Value>, bh: Option<BlockHandler>) -> Result<()> {
    if bh.is_some() && arg0.is_some_and(|arg| !arg.is_nil()) {
        return Err(MonorubyErr::argumenterr(
            "both of block and replacement given",
        ));
    }
    Ok(())
}

fn scrub_replacement(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Option<Value>,
    self_enc: Encoding,
) -> Result<RStringInner> {
    if let Some(arg) = arg0 {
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
fn normalize_form(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Option<Value>,
) -> Result<&'static str> {
    let Some(form) = arg0 else {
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
    arg0: Option<Value>,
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
    let form = normalize_form(vm, globals, arg0)?;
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
    arg0: Option<Value>,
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
        let _ = normalize_form(vm, globals, arg0)?;
        return Ok(Value::bool(true));
    }
    let s = normalizable_text(globals, &inner)?;
    let form = normalize_form(vm, globals, arg0)?;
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
    arg0: Option<Value>,
) -> Result<Value> {
    let enc = lfp.self_val().as_rstring_inner().encoding();
    ensure_unicode_normalizable(globals, enc)?;
    if enc == Encoding::UsAscii {
        return Ok(lfp.self_val());
    }
    let s = normalizable_text(globals, &lfp.self_val().as_rstring_inner())?;
    let form = normalize_form(vm, globals, arg0)?;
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
mod tests;
