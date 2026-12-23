use super::*;
#[cfg(target_arch = "x86_64")]
use jitgen::JitContext;
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};
use rubymap::RubyEql;
use smallvec::{SmallVec, smallvec};
use std::cmp::Ordering;

//
// Array class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Array", ARRAY_CLASS, ObjTy::ARRAY);
    // NOTE: no native `Array.new` — it inherits the Ruby `Class#new`
    // trampoline (startup.rb: `__builtin_allocate__` + forwarded
    // `__builtin_initialize__`), which reaches `Array#initialize` through
    // the specialized inline path. The old native override invoked
    // `initialize` through the generic `invoke_method_inner`, paying a
    // global method-cache lookup per construction.
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("[]", ARRAY_CLASS_BRACKET_SIG).class_method(),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("try_convert", ARRAY_TRY_CONVERT_SIG).class_method(),
    );
    globals.store[ARRAY_CLASS].set_alloc_func(array_alloc_func);
    // NOTE: no native `Array#initialize` either — the definition lives in
    // builtins/array.rb (JIT-specialized argument binding). Nothing in the
    // startup sequence constructs an Array with arguments before array.rb
    // loads (verified empirically: an instrumented native fallback was
    // never reached across startup, rubygems loading, and the full test
    // suite), and a future pre-load `Array.new(n)` fails loudly through
    // `Object#initialize`'s arity check rather than silently diverging.
    // Native legs of the Ruby `initialize` (private, `__`-prefixed).
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__init_fill", INIT_FILL_SIG).private(),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__init_from", INIT_FROM_SIG).private(),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__size_to_int", SIZE_TO_INT_SIG).private(),
    );
    // `flat_map` in builtins/array.rb: the block's Array, appended in one
    // native call (`Array#concat` takes a rest argument and converts each).
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__concat_to", CONCAT_TO_SIG).private(),
    );
    let size_fid = globals.define_builtin(
        ARRAY_CLASS,
        builtin("size", size, 0)
            .aliases(&["length"])
            .inline(inline_gen2!(array_size)),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("clone", CLONE_SIG).inline(inline_gen2!(array_clone)),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin("dup", dup, 0).inline(inline_gen2!(array_dup_inline)),
    );
    // `count` is Ruby (builtins/array.rb); `count(item)` comes here.
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__count_eq", COUNT_SIG)
            .private()
            .serves("count"),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin("empty?", empty, 0).inline(inline_gen2!(array_empty)),
    );
    let fid = globals.define_builtin_func(ARRAY_CLASS, "inspect", inspect, 0);
    globals.store.set_walker(Walker::ArrayInspect, fid);
    globals.define_builtin_alias(ARRAY_CLASS, "to_s", "inspect");
    globals.define_builtin_func(ARRAY_CLASS, "to_h", to_h, 0);
    let array_hash = globals.define_builtin_func(ARRAY_CLASS, "hash", hash, 0);
    globals.store.set_array_hash_fid(array_hash);
    globals.define_builtin(ARRAY_CLASS, builtin_sig("+", ADD_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("-", SUB_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("*", MUL_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("&", AND_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("|", OR_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("shift", SHIFT_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("unshift", UNSHIFT_SIG));
    globals.define_builtin_alias(ARRAY_CLASS, "prepend", "unshift");
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("concat", CONCAT_SIG).inline(inline_gen2!(array_concat)),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("<<", SHL_SIG).inline(inline_gen2!(array_shl)),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("push", PUSH_SIG).inline(inline_gen2!(array_push)),
    );
    globals.define_builtin_alias(ARRAY_CLASS, "append", "push");
    globals.define_builtin(ARRAY_CLASS, builtin_sig("pop", POP_SIG));
    let fid = globals.define_builtin(ARRAY_CLASS, builtin_sig("==", EQ_SIG));
    globals.store.set_walker(Walker::ArrayEq, fid);
    globals.define_builtin(ARRAY_CLASS, builtin_sig("eql?", EQL_SIG));
    let fid = globals.define_builtin(ARRAY_CLASS, builtin_sig("<=>", CMP_SIG));
    globals.store.set_walker(Walker::ArrayCmp, fid);
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("[]", INDEX_SIG)
            .aliases(&["slice"])
            .inline(inline_gen2!(array_index)),
    );
    let aset_fid = globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("[]=", INDEX_ASSIGN_SIG).inline(inline_gen2!(array_index_assign)),
    );
    // What the methods of builtins/array.rb read and write the receiver
    // with, so that an Array subclass (or a program) redefining `size`,
    // `[]` or `[]=` does not change what `each`, `map`, ... walk: CRuby
    // reads `RARRAY_LEN` / `RARRAY_AREF` there and calls no method.
    // `__size` and `__aset` are `size` and `[]=` themselves under a
    // private name (the same function, so the same inline code);
    // `__aref` is `rb_ary_entry`, which takes an Integer and nothing
    // else.
    for (name, fid) in [("__size", size_fid), ("__aset", aset_fid)] {
        globals.add_method(ARRAY_CLASS, IdentId::get_id(name), fid, Visibility::Private);
    }
    // `size` once more, for the callers that are not the Array itself:
    // the count of values a block of Enumerable's was called with
    // (builtins/array.rb, `__values_pack`).
    globals.add_method(
        ARRAY_CLASS,
        IdentId::get_id("__values_size"),
        size_fid,
        Visibility::Public,
    );
    let aref_fid = globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__aref", AREF_SIG).inline(inline_gen2!(array_aref)),
    );
    globals.add_method(
        ARRAY_CLASS,
        IdentId::get_id("__aref"),
        aref_fid,
        Visibility::Private,
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin("__each_basic?", each_basic, 0).private(),
    );
    globals.define_builtin_func(ARRAY_CLASS, "clear", clear, 0);
    // `rb_scan_args(argc, argv, block ? "02" : "12", …)` in CRuby.
    let fill_fid = globals.define_builtin(ARRAY_CLASS, builtin_sig("fill", FILL_SIG));
    globals.store[fill_fid]
        .set_block_arity(0..=2, 1..=3)
        .unwrap();
    globals.define_builtin(ARRAY_CLASS, builtin_sig("drop", DROP_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("zip", ZIP_SIG));
    // `inject` / `reduce` are Ruby (builtins/array.rb); the `inject(sym)` /
    // `inject(init, sym)` forms come here.
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__inject", INJECT_SIG)
            .private()
            .serves("inject"),
    );
    globals.define_builtin(ARRAY_CLASS, builtin_sig("join", JOIN_SIG));
    // `first` / `last` are Ruby (builtins/array.rb), as in CRuby's
    // array.rb: the no-argument form is `__aref(0)` / `__aref(-1)` there,
    // which the JIT inlines, and `first(n)` / `last(n)` come here.
    globals.define_builtin(ARRAY_CLASS, builtin_sig("__first", FIRST_SIG).private());
    globals.define_builtin(ARRAY_CLASS, builtin_sig("__last", LAST_SIG).private());
    // `select!` / `filter!` / `keep_if` / `reject!` / `delete_if` are Ruby
    // (builtins/array.rb); these are the two things they leave to Rust.
    globals.define_builtin(
        ARRAY_CLASS,
        builtin("__modify_check", modify_check, 0).private(),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__close_gap", CLOSE_GAP_SIG).private(),
    );
    globals.define_builtin(ARRAY_CLASS, builtin_sig("take", TAKE_SIG));
    // `sum` is Ruby (builtins/array.rb), which runs the block form; the
    // block-less one comes here.
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__sum", SUM_SIG).private().serves("sum"),
    );
    globals.define_builtin(ARRAY_CLASS, builtin_sig("min", MIN_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("max", MAX_SIG));
    globals.define_builtin_func(ARRAY_CLASS, "minmax", minmax, 0);
    globals.define_builtin_func(ARRAY_CLASS, "sort", sort, 0);
    globals.define_builtin_func(ARRAY_CLASS, "sort!", sort_, 0);
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__sort_by_keys", SORT_BY_KEYS_SIG).private(),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__sort_by_keys!", SORT_BY_KEYS__SIG).private(),
    );
    // `all?` / `any?` / `find` / `detect` are Ruby (builtins/array.rb);
    // the block-less, pattern-less `any?` / `all?` come here.
    globals.define_builtin(
        ARRAY_CLASS,
        builtin("__any_truthy?", any_truthy, 0).private(),
    );
    globals.define_builtin(
        ARRAY_CLASS,
        builtin("__all_truthy?", all_truthy, 0).private(),
    );
    globals.define_builtin(ARRAY_CLASS, builtin_sig("grep", GREP_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("include?", INCLUDE__SIG));
    globals.define_builtin_func(ARRAY_CLASS, "reverse", reverse, 0);
    globals.define_builtin_func(ARRAY_CLASS, "reverse!", reverse_, 0);
    globals.define_builtin_func(ARRAY_CLASS, "transpose", transpose, 0);
    globals.define_builtin(ARRAY_CLASS, builtin_sig("rotate!", ROTATE__SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("rotate", ROTATE_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("product", PRODUCT_SIG));

    globals.define_builtin(ARRAY_CLASS, builtin_sig("union", UNION_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("difference", DIFFERENCE_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("intersection", INTERSECTION_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("intersect?", INTERSECT__SIG));
    globals.define_builtin_func(ARRAY_CLASS, "uniq", uniq, 0);
    globals.define_builtin_func(ARRAY_CLASS, "uniq!", uniq_, 0);
    globals.define_builtin(ARRAY_CLASS, builtin_sig("slice!", SLICE__SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("pack", PACK_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("flatten", FLATTEN_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("flatten!", FLATTEN__SIG));
    globals.define_builtin_func(ARRAY_CLASS, "compact", compact, 0);
    globals.define_builtin_func(ARRAY_CLASS, "compact!", compact_, 0);
    globals.define_builtin(ARRAY_CLASS, builtin_sig("sample", SAMPLE_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("shuffle", SHUFFLE_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("shuffle!", SHUFFLE__SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("delete", DELETE_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("delete_at", DELETE_AT_SIG));
    // `find_index` / `index` are Ruby (builtins/array.rb); `index(item)`
    // comes here.
    globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("__index_eq", INDEX_EQ_SIG)
            .private()
            .serves("find_index"),
    );
    globals.define_builtin(ARRAY_CLASS, builtin_sig("insert", INSERT_SIG));
    globals.define_builtin(ARRAY_CLASS, builtin_sig("replace", REPLACE_SIG));
    // A method of its own, as in CRuby, and private as every
    // `initialize_copy` is (an alias would carry `replace`'s visibility).
    let init_copy_fid = globals.define_builtin(
        ARRAY_CLASS,
        builtin_sig("initialize_copy", REPLACE_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    init_recv_escape(globals);
}

///
/// The receiver escape summaries (`RecvEscape`) of the builtins above,
/// for the JIT's elision of Array literals used as a receiver
/// (`doc/escape_analysis.md`). A method listed here must never mutate,
/// store or return its receiver — nor return an Enumerator over it when
/// called without a block — in any of its argument forms.
///
fn init_recv_escape(globals: &mut Globals) {
    use crate::executor::inline::{ElementsOp, RecvEscape};
    let table: &[(&str, RecvEscape)] = &[
        ("min", RecvEscape::elements(ElementsOp::Min)),
        ("max", RecvEscape::elements(ElementsOp::Max)),
        ("size", RecvEscape::elements(ElementsOp::Size)),
        ("empty?", RecvEscape::elements(ElementsOp::Empty)),
        ("[]", RecvEscape::transparent()),
        ("include?", RecvEscape::transparent()),
        ("minmax", RecvEscape::transparent()),
        ("join", RecvEscape::transparent()),
        ("pack", RecvEscape::transparent()),
        ("hash", RecvEscape::transparent()),
        ("sort", RecvEscape::transparent()),
        ("take", RecvEscape::transparent()),
        ("drop", RecvEscape::transparent()),
        ("reverse", RecvEscape::transparent()),
        ("uniq", RecvEscape::transparent()),
        ("compact", RecvEscape::transparent()),
        ("+", RecvEscape::transparent()),
        ("-", RecvEscape::transparent()),
        ("&", RecvEscape::transparent()),
        ("|", RecvEscape::transparent()),
        ("inspect", RecvEscape::transparent()),
    ];
    for (name, info) in table {
        let fid = globals
            .store
            .check_method_for_class(ARRAY_CLASS, IdentId::get_id(name))
            .and_then(|e| e.func_id())
            .unwrap();
        globals.store.set_recv_escape(fid, *info);
    }
}

///
/// The receiver escape summaries of the `Array` methods builtins/array.rb
/// defines (see [`init_recv_escape`]), set once startup.rb has loaded it,
/// so they land on the resolved Ruby methods. `first(n)` / `last(n)` hand
/// the receiver to `__first` / `__last`, and `count(item)` to `__count_eq`,
/// which only read it.
///
pub(crate) fn init_recv_escape_ruby(globals: &mut Globals) {
    use crate::executor::inline::{ElementsOp, RecvEscape};
    let table: &[(&str, RecvEscape)] = &[
        ("first", RecvEscape::elements(ElementsOp::First)),
        ("last", RecvEscape::elements(ElementsOp::Last)),
        (
            "__values_pack",
            RecvEscape::elements(ElementsOp::ValuesPack),
        ),
        ("__values_first", RecvEscape::elements(ElementsOp::First)),
        ("__values_last", RecvEscape::elements(ElementsOp::Last)),
        (
            "__values_many",
            RecvEscape::elements(ElementsOp::ValuesMany),
        ),
        ("count", RecvEscape::transparent()),
        ("sum", RecvEscape::transparent()),
        ("any?", RecvEscape::transparent()),
        ("all?", RecvEscape::transparent()),
    ];
    for (name, info) in table {
        let fid = globals
            .store
            .check_method_for_class(ARRAY_CLASS, IdentId::get_id(name))
            .and_then(|e| e.func_id())
            .unwrap_or_else(|| panic!("Array#{name} is not defined"));
        globals.store.set_recv_escape(fid, *info);
    }
}

/// Allocator for `Array` and its subclasses.
pub(crate) extern "C" fn array_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::array_empty_with_class(class_id)
}

///
/// ### Array.[]
///
/// Array[*args] -> Array
///
#[monoruby_builtin]
fn array_class_bracket(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let class = lfp.self_val().as_class_id();
    let ary = ArrayInner::from(args.to_vec().into());
    Ok(Value::array_with_class(ary, class))
}

///
/// ### Array.try_convert
///
/// - try_convert(obj) -> Array | nil
///
#[monoruby_builtin]
fn array_try_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    if obj.is_array_ty() {
        return Ok(obj);
    }
    if obj.is_nil() {
        return Ok(Value::nil());
    }
    if let Some(result) = crate::coerce::check_funcall(vm, globals, obj, IdentId::TO_ARY)? {
        if result.is_array_ty() {
            return Ok(result);
        }
        if result.is_nil() {
            return Ok(Value::nil());
        }
        return Err(MonorubyErr::cant_convert_error_ary(globals, obj, result));
    }
    Ok(Value::nil())
}

///
/// ### Array#__init_fill (private)
///
/// Native leg of the Ruby `Array#initialize` (builtins/array.rb): resets
/// the receiver to `n` copies of `val`. `n` is already an Integer (the
/// Ruby side coerces before calling); negative and oversized sizes raise
/// here so the checks live in one place.
#[monoruby_builtin]
fn init_fill(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    val: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val().as_array_mut(&globals.store)?;
    // A Bignum size must reach the size checks, not raise TypeError:
    // CRuby gives fixnum_max+1 (fits in `long`) ArgumentError "array size
    // too big" and only raises RangeError past the `long` range.
    let size = arg0.num2long(vm, globals)?;
    if size < 0 {
        return Err(MonorubyErr::negative_array_size());
    }
    let size = size as usize;
    // `rb_ary_initialize`: a size past `ARY_MAX_SIZE` is an ArgumentError,
    // and one the allocator refuses a NoMemoryError (`Array.new(2**34)`),
    // which the fill below would abort the process on. Only a size that
    // could plausibly fail is tried first.
    if size > ARY_MAX_SIZE {
        return Err(MonorubyErr::argumenterr("array size too big"));
    }
    if size > ARY_CAPA_PROBE && !crate::builtins::kernel::array_capa_available(size) {
        return Err(crate::builtins::string::no_memory_error(vm, globals));
    }
    *self_val = ArrayInner::from(smallvec![val; size]);
    Ok(self_val.into())
}

///
/// ### Array#__init_from (private)
///
/// Native leg of the Ruby `Array#initialize`: the single-argument
/// contents path. An Array (or an object whose `#to_ary` yields one)
/// replaces the receiver's contents and returns self; a missing or
/// nil-returning `#to_ary` returns nil so the caller falls through to
/// the size path; any other `#to_ary` result raises TypeError.
#[monoruby_builtin]
fn init_from(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let from_array: ArrayInner = if arg.is_array_ty() {
        (*arg.as_array()).clone()
    } else if let Some(result) = crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_ARY)? {
        if result.is_array_ty() {
            (*result.as_array()).clone()
        } else if result.is_nil() {
            return Ok(Value::nil());
        } else {
            return Err(MonorubyErr::cant_convert_error_ary(globals, arg, result));
        }
    } else {
        return Ok(Value::nil());
    };
    let mut self_val = lfp.self_val().as_array_mut(&globals.store)?;
    *self_val = from_array;
    Ok(self_val.into())
}

///
/// ### Array#__size_to_int (private)
///
/// Native leg of the Ruby `Array#initialize`: implicit `#to_int`
/// coercion of a non-Integer size argument, with CRuby's error messages
/// ("no implicit conversion of X into Integer").
#[monoruby_builtin]
fn size_to_int(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr, n: i64) -> Result<Value> {
    Ok(Value::integer(n))
}

///
/// ### Array#length
///
/// - length -> Integer
/// - size -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/length.html]
#[monoruby_builtin]
fn size(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let len = lfp.self_val().as_array().len();
    Ok(Value::integer(len as i64))
}

fn array_size(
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
    state.load(ir, callsite.recv, GP::Rdi);
    // Pure-LIR container length (no arch-specific closure): inline-or-heap length
    // of the array receiver in Rdi, fixnum-tagged into Rax.
    ir.array_len_fixnum(GP::Rax, GP::Rdi);
    state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    if let Some(dst) = dst {
        // An array of 8-byte `Value`s never reaches 2^60 elements
        // (`doc/jit_int_range.md`).
        state.set_int_range(dst, jitgen::IntRange::bits(60));
    }
    true
}

fn array_empty(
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
    state.load(ir, callsite.recv, GP::Rdi);
    ir.array_len_fixnum(GP::Rsi, GP::Rdi);
    ir.fixnum_zero_to_bool(GP::Rsi);
    state.def_rax2acc(ir, dst);
    true
}

///
/// ### Array#clone
///
/// - clone(freeze: nil) -> Array
///
/// `Kernel#clone` with a fast path for the plain call: no `freeze:`, a
/// receiver without a singleton class, and the copy hooks the builtin
/// ones. Everything else is `kernel::clone_generic`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn clone(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[kw(freeze)] freeze: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let class_id = self_val.class();
    if freeze.is_none()
        && !has_singleton_class(&globals.store, class_id)
        && globals
            .store
            .uses_default_copy_hooks(class_id, Globals::class_version())
    {
        return Ok(array_clone_extern(self_val, globals));
    }
    kernel::clone_generic(vm, globals, self_val, freeze)
}

/// Is *class_id* a singleton class? `array_clone_extern` copies the
/// class field as it is, which is wrong for one: the copy must get a
/// singleton class of its own (`Store::clone_singleton_class`), or a
/// method defined on the copy would appear on the original.
fn has_singleton_class(store: &Store, class_id: ClassId) -> bool {
    store[class_id].get_module().is_singleton().is_some()
}

fn array_clone(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    class_id: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let Some(class_id) = class_id else {
        // The call site could not prove the receiver's class (a multi-class
        // dispatch arm / the class-set guard); this generator needs it.
        return false;
    };
    let callsite = &store[callid];
    // The cases `array_clone_extern` does not serve, as in `clone`: a
    // `freeze:` (which makes the call not simple), a receiver with a
    // singleton class, a copy hook of the program's.
    if !callsite.is_simple()
        || has_singleton_class(store, class_id.id())
        || !ctx.assume_default_copy_hooks(class_id.id())
    {
        return false;
    }
    let dst = callsite.dst;
    state.load(ir, callsite.recv, GP::Rdi);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline_keeping_ivar_base(move |r#gen, _, _, _| {
        // `emit_array_dup` is the `f(recv, globals)` call sequence.
        r#gen.emit_array_dup(array_clone_extern as *const () as u64)
    });
    ir.fpr_restore(using_fpr);
    state.def_reg2acc_class(ir, GP::Rax, dst, class_id.id());
    true
}

/// `clone` of an Array whose class is not a singleton class and has the
/// builtin copy hooks: the same class, the frozen state, the instance
/// variables and the finalizers.
extern "C" fn array_clone_extern(val: Value, globals: &mut Globals) -> Value {
    let cloned = if has_ivars(val) {
        val.clone_value()
    } else {
        let mut cloned = Value::array_with_class(val.as_array_inner().clone(), val.class());
        if val.is_frozen() {
            cloned.set_frozen();
        }
        cloned
    };
    globals.finalizers.copy(val, cloned);
    cloned
}

/// Does the Array *val* have instance variables? The fast copies build a
/// new Array from the elements alone.
fn has_ivars(val: Value) -> bool {
    val.rvalue().has_var_table()
}

///
/// ### Array#dup
///
/// - dup -> Array
///
/// `Kernel#dup` with a fast path for a class whose copy hooks are the
/// builtin ones. Any other is `kernel::dup_generic`'s.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn dup(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let real_class_id = real_class_id(self_val, &globals.store);
    if !globals
        .store
        .uses_default_copy_hooks(real_class_id, Globals::class_version())
    {
        return kernel::dup_generic(vm, globals, self_val);
    }
    Ok(array_dup(self_val, real_class_id, globals))
}

/// The real class of an Array, without the walk for the usual one.
#[inline(always)]
fn real_class_id(val: Value, store: &Store) -> ClassId {
    match val.rvalue().class() {
        ARRAY_CLASS => ARRAY_CLASS,
        _ => val.real_class(store).id(),
    }
}

fn array_dup_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    class_id: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let Some(class_id) = class_id else {
        // The call site could not prove the receiver's class (a multi-class
        // dispatch arm / the class-set guard); this generator needs it.
        return false;
    };
    let callsite = &store[callid];
    // The copy is of the receiver's *real* class: its singleton class, or
    // the class standing in for one after an `extend`, is not carried
    // over, and the hooks that would run on the copy are that class's.
    let real = store[class_id.id()].get_module().get_real_class().id();
    if !callsite.is_simple() || !ctx.assume_default_copy_hooks(real) {
        return false;
    }
    let dst = callsite.dst;
    state.load(ir, callsite.recv, GP::Rdi);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline_keeping_ivar_base(move |r#gen, _, _, _| {
        r#gen.emit_array_dup(array_dup_extern as *const () as u64)
    });
    ir.fpr_restore(using_fpr);
    state.def_reg2acc_class(ir, GP::Rax, dst, real);
    true
}

extern "C" fn array_dup_extern(val: Value, globals: &mut Globals) -> Value {
    let real_class_id = real_class_id(val, &globals.store);
    array_dup(val, real_class_id, globals)
}

/// `dup` of an Array of real class *real_class_id*, whose copy hooks are
/// the builtin ones: that class, the instance variables and the
/// finalizers, but not the frozen state.
#[inline(always)]
fn array_dup(val: Value, real_class_id: ClassId, globals: &mut Globals) -> Value {
    let copy = if has_ivars(val) {
        let mut copy = val.dup();
        if copy.class() != real_class_id {
            copy.change_class_fresh(real_class_id);
            globals.store.relayout_ivars(copy, val.class());
        }
        copy
    } else {
        Value::array_with_class(val.as_array_inner().clone(), real_class_id)
    };
    globals.finalizers.copy(val, copy);
    copy
}

///
/// ### Array#count(item)
///
/// - count(item) -> Integer
///
/// `__count_eq`: `Array#count` (builtins/array.rb) hands the one-argument
/// form here; the other forms stay in Ruby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/count.html]
#[monoruby_builtin]
fn count(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    item: Value,
) -> Result<Value> {
    if lfp.block().is_some() {
        vm.ruby_warn_caller(globals, "warning: given block not used")?;
    }
    let mut count = 0;
    let ary = lfp.self_val();
    // `rb_equal(element, argument)`, like `include?` — element as the
    // receiver, and an element that *is* the argument counted whatever
    // its `==` says.
    let mut search = executor::op::EqSearch::new(globals, item);
    let mut i = 0;
    while i < ary.as_array().len() {
        let elem = ary.as_array()[i];
        if vm.rb_equal_search(globals, &mut search, elem)? {
            count += 1;
        }
        i += 1;
    }
    Ok(Value::integer(count))
}

///
/// ### Array#empty?
///
/// - empty? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/empty=3f.html]
#[monoruby_builtin]
fn empty(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let b = lfp.self_val().as_array().is_empty();
    Ok(Value::bool(b))
}

///
/// ### Array#inspect
///
/// - inspect -> String
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/inspect.html]
#[monoruby_builtin]
fn inspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    inspect_array_inline(vm, globals, lfp.self_val()).map_err(|err| *err)
}

/// [`inspect_array_inline`] for an Array nested in another (or in a
/// Hash), out of line: a level of nesting is one frame of this function.
pub(crate) fn inspect_array(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
) -> Deep<Value> {
    inspect_array_inline(vm, globals, self_val)
}

/// `rb_ary_inspect`.
///
/// For the receiver of `Array#inspect` and, through
/// `encoding::rb_inspect_deep` and [`inspect_array`], for every Array
/// nested in it whose `inspect` is this one ([`Walker`]). The Array is
/// the caller's to keep alive.
#[inline(always)]
fn inspect_array_inline(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
) -> Deep<Value> {
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_deep};
    if self_val.as_array().len() == 0 {
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            b"[]",
            Encoding::UsAscii,
        )));
    }
    if !crate::value::enter_inspect(self_val.id()) {
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            b"[...]",
            Encoding::UsAscii,
        )));
    }
    // CRuby's `inspect_ary`: each element through `rb_inspect`, the
    // result taking the first element's encoding and then that of any
    // non-ASCII one (#1841).
    let resenc = inspect_resenc(globals);
    let mut buf = InspectBuf::new("[");
    let mut i = 0;
    let mut res = Ok(());
    // The array may change under a user-defined `#inspect`.
    while let Some(elem) = self_val.as_array().get(i).copied() {
        res = match rb_inspect_deep(vm, globals, elem, resenc) {
            Ok(s) => buf.append_piece(&globals.store, s, i == 0, ", "),
            Err(err) => Err(err),
        };
        if res.is_err() {
            break;
        }
        i += 1;
    }
    crate::value::leave_inspect(self_val.id());
    res?;
    buf.cat("]");
    Ok(buf.into_value())
}

///
/// ### Array#to_h
///
/// - to_h -> Hash
/// - to_h {|elem| .. } -> Hash
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/to_h.html]
#[monoruby_builtin]
fn to_h(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    fn inner(
        vm: &mut Executor,
        globals: &mut Globals,
        self_val: Value,
        bh: Option<BlockHandler>,
        hash_idx: usize,
    ) -> Result<()> {
        let block = match bh {
            Some(bh) => Some(vm.get_block_data(globals, bh)?),
            None => None,
        };
        // CRuby calls the block through `rb_yield_force_blockarg`: a
        // lambda has the element bound to its parameters the way a
        // block's are (`[[1, 2]].to_h(&->(k, v) { [v, k] })`).
        let lambda = bh.and_then(|bh| super::kernel::lambda_block_func(globals, bh));
        let mut i = 0;
        while i < self_val.as_array().len() {
            let orig_elem = self_val.as_array()[i];
            let elem = match (&block, lambda) {
                (Some(p), Some(func_id)) => {
                    let args = super::kernel::blockarg_args(globals, func_id, orig_elem);
                    vm.invoke_block(globals, p, &args)?
                }
                (Some(p), None) => vm.invoke_block(globals, p, &[orig_elem])?,
                (None, _) => orig_elem,
            };
            // `rb_check_array_type`
            let elem = if let Some(a) = elem.check_array_type(vm, globals)? {
                a
            } else {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong element type {} at {i} (expected array)",
                    elem.get_real_class_name(&globals.store)
                )));
            };
            if elem.len() != 2 {
                return Err(MonorubyErr::argumenterr(format!(
                    "wrong array length at {i} (expected 2, was {})",
                    elem.len()
                )));
            }
            // The pair is the block's answer or what an element's
            // `#to_ary` made, held only here while the key's `#hash` /
            // `#eql?` run: root the key and the value, or a collection
            // there frees the value about to be stored.
            let (k, v) = (elem[0], elem[1]);
            vm.temp_push(k);
            vm.temp_push(v);
            let res = vm.temp_at(hash_idx).as_hash().aset(k, v, vm, globals);
            vm.temp_clear(hash_idx + 1);
            res?;
            i += 1;
        }
        Ok(())
    }

    vm.with_temp_scope(|vm| {
        vm.temp_push(Value::hash(RubyMap::default()));
        let hash_idx = vm.temp_len() - 1;
        inner(vm, globals, lfp.self_val(), lfp.block(), hash_idx)?;
        Ok(vm.temp_at(hash_idx))
    })
}

///
/// ### Array#hash
///
/// - hash -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/hash.html]
#[monoruby_builtin]
fn hash(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The number a Hash files an Array key under
    // (`Value::array_hash_value`).
    Ok(Value::integer(
        lfp.self_val().array_hash_value(vm, globals, false)?,
    ))
}

///
/// ### Array#+
///
/// - self + other -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=2b.html]
#[monoruby_builtin]
fn add(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    let rhs = arg0.coerce_to_array(vm, globals)?;
    let mut v = lhs.to_vec();
    v.extend_from_slice(&rhs);
    Ok(Value::array_from_vec(v))
}

///
/// ### Array#-
///
/// - self - other -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=2d.html]
#[monoruby_builtin]
fn sub(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    vm.with_temp_scope(|vm| {
        let rhs = arg0.coerce_to_array(vm, globals)?;
        vm.temp_push(rhs.into());
        let mut res = Array::new_empty();
        vm.temp_push(res.into());
        // CRuby (`rb_ary_diff`): when either side is small, a linear
        // `eql?` scan of `other` — no `#hash` is sent. Otherwise hash
        // `other` once and look each element up.
        if lhs.len() <= SMALL_ARRAY_LEN || rhs.len() <= SMALL_ARRAY_LEN {
            let mut i = 0;
            while i < lhs.len() {
                let elt = lhs[i];
                i += 1;
                if !ary_includes_by_eql(rhs, elt, vm, globals)? {
                    res.push(elt);
                }
            }
        } else {
            let rhs_set = ary_make_set(rhs, vm, globals)?;
            let mut i = 0;
            while i < lhs.len() {
                let elt = lhs[i];
                i += 1;
                if !rhs_set.contains(&elt, vm, globals)? {
                    res.push(elt);
                }
            }
        }
        Ok(res.into())
    })
}

/// CRuby's `SMALL_ARRAY_LEN`: up to this many elements the set
/// operations (`&`, `|`, `-` and their multi-argument forms) compare by
/// a linear `eql?` scan and never send `#hash`.
const SMALL_ARRAY_LEN: usize = 16;

/// `rb_ary_includes_by_eql`: whether `item.eql?(e)` (identity first) for
/// some element `e` of `ary`. The length is re-read on every step, as
/// `eql?` may mutate `ary`.
fn ary_includes_by_eql(
    ary: Array,
    item: Value,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<bool> {
    let mut i = 0;
    while i < ary.len() {
        let e = ary[i];
        i += 1;
        if item.eql(&e, vm, globals)? {
            return Ok(true);
        }
    }
    Ok(false)
}

/// `rb_ary_union`: append each element of `ary` to `union` unless an
/// `eql?` one is already there.
fn ary_union_linear(
    mut union: Array,
    ary: Array,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<()> {
    let mut i = 0;
    while i < ary.len() {
        let elt = ary[i];
        i += 1;
        if !ary_includes_by_eql(union, elt, vm, globals)? {
            union.push(elt);
        }
    }
    Ok(())
}

/// Hash every element of `ary` into a fresh set (`ary_make_hash`).
fn ary_make_set(ary: Array, vm: &mut Executor, globals: &mut Globals) -> Result<RubySet<Value>> {
    let mut set = RubySet::default();
    let mut i = 0;
    while i < ary.len() {
        let e = ary[i];
        i += 1;
        set.insert(e, vm, globals)?;
    }
    Ok(set)
}

/// The leading elements of `ary` whose keys ask nothing
/// ([`crate::value::rvalue::is_observed_key`] is false: immediates, plain
/// Strings, Bignums, non-zero Floats, objects that are keys by identity).
/// No Ruby runs while they are hashed, so `ary` cannot change under the
/// walk and nothing can be collected: the ones to keep are gathered in
/// Rust memory, and neither they nor `seen`'s keys need rooting.
///
/// Answers where it stopped — the position of the first element whose key
/// has to be asked, or the end.
fn ary_add_new_unasked(
    vm: &mut Executor,
    globals: &mut Globals,
    seen: &mut RubySet<Value>,
    ary: Array,
    kept: &mut Vec<Value>,
) -> Result<usize> {
    let mut i = 0;
    while i < ary.len() {
        let elem = ary[i];
        if crate::value::rvalue::is_observed_key(elem, globals) {
            break;
        }
        if seen.insert(elem, vm, globals)? {
            kept.push(elem);
        }
        i += 1;
    }
    Ok(i)
}

/// `ary_add_hash` / `ary_add_hash_by` from the position `start` on:
/// append to `res` each element of `ary` whose key no earlier element
/// had. The key is the element, or what the block answers for it; keys
/// are compared as Hash keys.
///
/// A key's `#hash` / `eql?` and the block may resize `ary`, so its length
/// and the element are read afresh each round: an element that was popped
/// in the meantime is not looked at (#2213).
///
/// The caller holds a temp scope and has rooted `res` and `ary`. `seen`
/// is not marked, so each key it keeps is rooted here: the element of a
/// pair it accepted is in `res` by then, and a block's answer is pushed.
fn ary_add_new_asked(
    vm: &mut Executor,
    globals: &mut Globals,
    seen: &mut RubySet<Value>,
    mut res: Array,
    ary: Value,
    block: Option<&ProcData>,
    start: usize,
) -> Result<()> {
    // Two slots, kept for the walk: the element being asked, and its key
    // for the duration of the probe (as `HashRef::walk_from` keeps its).
    let elem_slot = vm.temp_len();
    vm.temp_push(Value::nil());
    vm.temp_push(Value::nil());
    let mut i = start;
    while let Some(elem) = ary.as_array().get(i).copied() {
        i += 1;
        if !elem.is_packed_value() {
            vm.temp_set(elem_slot, elem);
        }
        let key = match block {
            Some(data) => vm.invoke_block(globals, data, &[elem])?,
            None => elem,
        };
        // The key for the duration of the probe, whatever it answers.
        if !key.is_packed_value() {
            vm.temp_set(elem_slot + 1, key);
        }
        if seen.insert(key, vm, globals)? {
            res.push(elem);
            if block.is_some() && !key.is_packed_value() {
                // Kept by `seen`, and asked `eql?` by later rounds.
                vm.temp_push(key);
            }
        }
    }
    Ok(())
}

/// `ary_add_hash` over the whole of `ary`, appending to `res`
/// ([`ary_add_new_unasked`] while it can, then [`ary_add_new_asked`]).
fn ary_add_new(
    vm: &mut Executor,
    globals: &mut Globals,
    seen: &mut RubySet<Value>,
    mut res: Array,
    ary: Array,
) -> Result<()> {
    let mut kept = Vec::with_capacity(ary.len());
    let start = ary_add_new_unasked(vm, globals, seen, ary, &mut kept)?;
    res.extend(kept);
    ary_add_new_asked(vm, globals, seen, res, ary.into(), None, start)
}

/// `ary_make_hash` + `rb_hash_values`: the elements of `ary` without
/// those whose key an earlier one had, as a fresh Array. The caller holds
/// a temp scope (the result is rooted in it).
fn ary_uniq_values(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: Value,
    block: Option<BlockHandler>,
) -> Result<Array> {
    let mut seen = RubySet::default();
    // Room for the elements the no-call pass keeps; with a block there is
    // no such pass, since the block is Ruby.
    let mut kept = match block {
        Some(_) => vec![],
        None => Vec::with_capacity(ary.as_array().len()),
    };
    let start = match block {
        Some(_) => 0,
        None => ary_add_new_unasked(vm, globals, &mut seen, ary.as_array(), &mut kept)?,
    };
    let res = Array::new_from_vec(kept);
    vm.temp_push(res.into());
    if start < ary.as_array().len() {
        let data = match block {
            Some(bh) => Some(vm.get_block_data(globals, bh)?),
            None => None,
        };
        ary_add_new_asked(vm, globals, &mut seen, res, ary, data.as_ref(), start)?;
    }
    Ok(res)
}

/// `rb_ary_and`: the elements of `lhs` that are also in `rhs`, without
/// duplicates, in `lhs` order. The caller roots both arrays.
fn ary_and(lhs: Array, rhs: Array, vm: &mut Executor, globals: &mut Globals) -> Result<Array> {
    let mut res = Array::new_empty();
    if lhs.len() == 0 || rhs.len() == 0 {
        return Ok(res);
    }
    vm.with_temp_scope(|vm| {
        vm.temp_push(res.into());
        if lhs.len() <= SMALL_ARRAY_LEN && rhs.len() <= SMALL_ARRAY_LEN {
            let mut i = 0;
            while i < lhs.len() {
                let v = lhs[i];
                i += 1;
                if !ary_includes_by_eql(rhs, v, vm, globals)? {
                    continue;
                }
                if ary_includes_by_eql(res, v, vm, globals)? {
                    continue;
                }
                res.push(v);
            }
        } else {
            let mut rhs_set = ary_make_set(rhs, vm, globals)?;
            let mut i = 0;
            while i < lhs.len() {
                let v = lhs[i];
                i += 1;
                if rhs_set.swap_remove(&v, vm, globals)? {
                    res.push(v);
                }
            }
        }
        Ok(res)
    })
}

///
/// ### Array#*
///
/// - self * times -> Array
/// - self * sep -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=2a.html]
#[monoruby_builtin]
fn mul(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    if let Some(v) = arg.try_fixnum() {
        if v < 0 {
            return Err(MonorubyErr::negative_argument());
        }
        let rhs = v as usize;
        // `rb_ary_times`: a product past the Array size limit is an
        // ArgumentError, and one the allocator refuses a NoMemoryError
        // (`[1] * 2**40`) — `repeat` would abort the process on it.
        let Some(len) = lhs
            .len()
            .checked_mul(rhs)
            .filter(|len| *len <= ARY_MAX_SIZE)
        else {
            return Err(MonorubyErr::argumenterr("argument too big"));
        };
        if !crate::builtins::kernel::array_capa_available(len) {
            return Err(crate::builtins::string::no_memory_error(vm, globals));
        }
        let vec = lhs.repeat(rhs);
        Ok(Value::array_from_vec(vec))
    } else if let Some(inner) = arg.is_rstring_inner() {
        let sep_bytes = inner.as_bytes().to_vec();
        let sep_enc = inner.encoding();
        let sep_cr = inner.code_range();
        let mut visited: HashSet<u64> = HashSet::default();
        visited.insert(lhs.id());
        let mut out: Vec<u8> = Vec::new();
        let mut state: Option<(Encoding, CodeRange)> = None;
        array_join(
            vm,
            globals,
            lhs,
            &sep_bytes,
            sep_enc,
            sep_cr,
            &mut visited,
            &mut out,
            &mut state,
        )?;
        let enc = state.map(|(e, _)| e).unwrap_or(Encoding::UsAscii);
        Ok(Value::string_from_inner(RStringInner::from_encoding_scanned(
            &out, enc,
        )))
    } else if let Ok(s) = arg.coerce_to_str(vm, globals) {
        // Try to_str coercion for join
        let sep_inner = RStringInner::from_str_scanned(s.as_str());
        let sep_bytes = sep_inner.as_bytes().to_vec();
        let sep_enc = sep_inner.encoding();
        let sep_cr = sep_inner.code_range();
        let mut visited: HashSet<u64> = HashSet::default();
        visited.insert(lhs.id());
        let mut out: Vec<u8> = Vec::new();
        let mut state: Option<(Encoding, CodeRange)> = None;
        array_join(
            vm,
            globals,
            lhs,
            &sep_bytes,
            sep_enc,
            sep_cr,
            &mut visited,
            &mut out,
            &mut state,
        )?;
        let enc = state.map(|(e, _)| e).unwrap_or(Encoding::UsAscii);
        Ok(Value::string_from_inner(RStringInner::from_encoding_scanned(
            &out, enc,
        )))
    } else {
        // Try to_int coercion for repeat
        let v = arg.num2long(vm, globals)?;
        if v < 0 {
            return Err(MonorubyErr::negative_argument());
        }
        let rhs = v as usize;
        // `rb_ary_times`: a product past the Array size limit is an
        // ArgumentError, and one the allocator refuses a NoMemoryError
        // (`[1] * 2**40`) — `repeat` would abort the process on it.
        let Some(len) = lhs
            .len()
            .checked_mul(rhs)
            .filter(|len| *len <= ARY_MAX_SIZE)
        else {
            return Err(MonorubyErr::argumenterr("argument too big"));
        };
        if !crate::builtins::kernel::array_capa_available(len) {
            return Err(crate::builtins::string::no_memory_error(vm, globals));
        }
        let vec = lhs.repeat(rhs);
        Ok(Value::array_from_vec(vec))
    }
}

///
/// ### Array#&
///
/// - self & other -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=26.html]
#[monoruby_builtin]
fn and(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    vm.with_temp_scope(|vm| {
        let rhs = arg0.coerce_to_array(vm, globals)?;
        vm.temp_push(rhs.into());
        Ok(ary_and(lhs, rhs, vm, globals)?.into())
    })
}

///
/// ### Array#|
///
/// - self | other -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=7c.html]
#[monoruby_builtin]
fn or(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    vm.with_temp_scope(|vm| {
        let rhs = arg0.coerce_to_array(vm, globals)?;
        vm.temp_push(rhs.into());
        ary_union_multi(lhs, &[rhs], vm, globals)
    })
}

/// `rb_ary_union_multi`: a linear `eql?` merge while the combined size
/// is small, otherwise a hash-based `uniq` of the concatenation. The
/// caller roots `others`.
fn ary_union_multi(
    lhs: Array,
    others: &[Array],
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Value> {
    let sum = lhs.len() + others.iter().map(|a| a.len()).sum::<usize>();
    let res = Array::new_empty();
    vm.with_temp_scope(|vm| {
        vm.temp_push(res.into());
        if sum <= SMALL_ARRAY_LEN {
            ary_union_linear(res, lhs, vm, globals)?;
            for other in others {
                ary_union_linear(res, *other, vm, globals)?;
            }
        } else {
            let mut seen = RubySet::default();
            ary_add_new(vm, globals, &mut seen, res, lhs)?;
            for other in others {
                ary_add_new(vm, globals, &mut seen, res, *other)?;
            }
        }
        Ok(res.into())
    })
}

///
/// ### Array#shift
/// - shift -> object | nil
/// - shift(n) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/shift.html]
#[monoruby_builtin]
fn shift(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    if arg0.is_none() {
        if ary.len() == 0 {
            return Ok(Value::nil());
        }
        let res = ary[0];
        ary.drain(0..1);
        Ok(res)
    } else {
        let i = arg0.unwrap().num2long(vm, globals)?;
        if i < 0 {
            return Err(MonorubyErr::negative_array_size());
        }
        let num = std::cmp::min(i as usize, ary.len());
        let iter = ary.drain(0..num);
        Ok(Value::array_from_iter(iter))
    }
}

///
/// ### Array#unshift
///
/// - unshift(*obj) -> self
/// - prepend(*obj) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/prepend.html]
#[monoruby_builtin]
fn unshift(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    ary.insert_many(0, rest.iter().cloned());
    Ok(ary.into())
}

///
/// ### Array#concat
///
/// - concat(other) -> self
/// - concat(*other_arrays) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/concat.html]
#[monoruby_builtin]
fn concat(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let mut self_ary = lfp.self_val().as_array_mut(&globals.store)?;
    // The common `a.concat(b)` with an Array: nothing to convert, so no
    // Ruby runs and no accumulator is needed.
    if let [arg] = &rest[..]
        && arg.is_array_ty()
    {
        return Ok(ary_concat1(self_ary, *arg));
    }
    let mut ary: Array = Array::new_empty();
    let args: Vec<Value> = rest.iter().cloned().collect();
    vm.with_temp_scope(|vm| {
        // `coerce_to_array` dispatches `#to_ary` — arbitrary Ruby, which
        // may collect. The accumulator is reachable only from this Rust
        // local, so it has to be rooted for the duration or the sweep
        // takes it and `extend_from_slice` reads a dead RValue.
        vm.temp_push(ary.into());
        for a in args {
            let converted = a.coerce_to_array(vm, globals)?;
            ary.extend_from_slice(&converted);
        }
        Ok::<(), MonorubyErr>(())
    })?;
    self_ary.extend_from_slice(&ary);
    Ok(self_ary.into())
}

/// `self.concat(arg)` for an unfrozen Array `self` and an Array `arg`
/// (a subclass instance too: `to_ary` is not called on an Array). Called
/// directly from JIT code (`array_concat`), and by `concat` itself.
extern "C" fn ary_concat1(mut ary: Array, arg: Value) -> Value {
    if ary.id() == arg.id() {
        // The slice would borrow the buffer being grown.
        let elems = ary.to_vec();
        ary.extend_from_slice(&elems);
    } else {
        ary.extend_from_slice(&arg.as_array());
    }
    ary.into()
}

/// `Array#concat` with one argument the JIT has proven to be an `Array`:
/// a direct call of `ary_concat1`, without packing the argument into the
/// rest Array (`concat(*others)`) first.
fn array_concat(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
) -> bool {
    let Some(recv_class) = recv_class else {
        return false;
    };
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    if arg_class.map(|c| c.id()) != Some(ARRAY_CLASS) {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = store[callid];
    state.load(ir, recv, GP::Rdi);
    let deopt = ir.new_deopt(state);
    ir.guard_frozen(deopt);
    state.load(ir, args, GP::Rsi);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.emit_array_concat1(ary_concat1 as *const () as u64));
    ir.fpr_restore(using_fpr);
    state.def_reg2acc_class(ir, GP::Rax, dst, recv_class.id());
    true
}

/// `Array#__concat_to(dst, src)` (private): the elements of the Array
/// *src* appended to the Array *dst*, which is returned. `flat_map` in
/// builtins/array.rb passes Arrays it made or checked, so nothing is
/// converted and no Ruby runs; anything else is a TypeError rather than
/// a panic, since `send` reaches a private method too.
#[monoruby_builtin]
fn concat_to(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let (dst, src) = (arg0, arg1);
    match (dst.try_rvalue(), src.try_rvalue()) {
        (Some(d), Some(s)) if d.ty() == ObjTy::ARRAY && s.ty() == ObjTy::ARRAY => {
            if d.is_frozen() {
                return Err(MonorubyErr::cant_modify_frozen(&globals.store, dst));
            }
        }
        _ => return Err(MonorubyErr::typeerr("__concat_to: Array expected")),
    }
    let mut dst = dst.as_array();
    if dst.id() == src.id() {
        // The slice would borrow the buffer being grown.
        let elems = dst.to_vec();
        dst.extend_from_slice(&elems);
    } else {
        dst.extend_from_slice(&src.as_array());
    }
    Ok(dst.into())
}

///
/// ### Array#<<
///
/// - self << obj -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=3c=3c.html]
#[monoruby_builtin]
fn shl(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    ary.push(arg0);
    Ok(ary.into())
}

extern "C" fn ary_shl(mut ary: Array, arg: Value) -> Value {
    ary.push(arg);
    ary.into()
}

fn array_shl(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let Some(recv_class) = recv_class else {
        // The call site could not prove the receiver's class (a multi-class
        // dispatch arm / the class-set guard); this generator needs it.
        return false;
    };
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;
    state.load(ir, recv, GP::Rdi);
    // `emit_array_shl`'s inline store bypasses `Array::push`, which never
    // checked frozen-ness itself — a frozen receiver has to leave JIT code
    // so the interpreter can raise `FrozenError`.
    let deopt = ir.new_deopt(state);
    ir.guard_frozen(deopt);
    // A provably-immediate appended value needs no GC write barrier.
    let wb = !state.is_guarded_immediate(args);
    state.load(ir, args, GP::Rsi);
    // Nothing past the append reads the operands' homes: no exit resumes
    // here and `ary_shl` reaches no safepoint.
    state.drop_consumed_gp(&[recv, args], dst);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.emit_array_shl(ary_shl as *const () as u64, wb));
    ir.fpr_restore(using_fpr);
    state.def_reg2acc_class(ir, GP::Rax, dst, recv_class.id());
    true
}

/// `Array#push` / `#append` with exactly one argument is `<<`: the same
/// inline append, without packing the argument into the rest Array
/// (`push(*obj)`) first.
fn array_push(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
) -> bool {
    if store[callid].pos_num != 1 {
        return false;
    }
    array_shl(state, ir, ctx, store, callid, recv_class, arg_class)
}

///
/// ### Array#append
///
/// - push(*obj) -> self
/// - append(*obj) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/append.html]
#[monoruby_builtin]
fn push(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    ary.extend(rest.iter().cloned());
    Ok(ary.into())
}

///
/// ### Array#pop
///
/// - pop -> object | nil
/// - pop(n) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/pop.html]
#[monoruby_builtin]
fn pop(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    if let Some(n) = arg0 {
        let n = n.num2long(vm, globals)?;
        if n < 0 {
            return Err(MonorubyErr::argumenterr("negative array size"));
        }
        let n = n as usize;
        let len = ary.len();
        let start = if n >= len { 0 } else { len - n };
        let result = Value::array_from_slice(&ary[start..]);
        ary.truncate(start);
        Ok(result)
    } else {
        let res = ary.pop().unwrap_or_default();
        Ok(res)
    }
}

///
/// ### Array#eql?
///
/// - self.eql?(other) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/eql=3f.html]
#[monoruby_builtin]
fn eql(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // Identity first, as in `==` below.
    if self_val.id() == arg.id() {
        return Ok(Value::bool(true));
    }
    let lhs = self_val.as_array();
    let rhs = if let Some(rhs) = arg.try_array_ty() {
        rhs
    } else {
        return Ok(Value::bool(false));
    };
    if lhs.len() != rhs.len() {
        return Ok(Value::bool(false));
    }
    crate::value::exec_recursive_paired(
        self_val.id(),
        arg.id(),
        || {
            Ok(Value::bool(self_val.array_elements_eql(
                rhs.into(),
                vm,
                globals,
            )?))
        },
        Value::bool(true),
    )
}

///
/// ### Array#==
///
/// - self == other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=3d=3d.html]
#[monoruby_builtin]
fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // An Array equals itself without any element being looked at, which is
    // where `rb_ary_equal` starts too.
    if self_val.id() == arg.id() {
        return Ok(Value::bool(true));
    }
    if arg.try_array_ty().is_none() {
        // If the other object responds to #to_ary, delegate to other == self.
        // Nearly none does, and for a class that leaves `respond_to?` and
        // its relatives alone that is known without asking
        // (`rb_respond_to`'s own shortcut).
        if globals
            .store
            .no_conversion(arg.class(), IdentId::TO_ARY, Globals::class_version())
        {
            return Ok(Value::bool(false));
        }
        let respond = vm.invoke_method_inner(
            globals,
            IdentId::RESPOND_TO_,
            arg,
            &[Value::symbol(IdentId::TO_ARY)],
            None,
            None,
        );
        if respond.is_ok_and(|v| v.as_bool()) {
            return vm
                .eq_values_funcall(globals, arg, self_val)
                .map(|v| Value::bool(v.as_bool()));
        }
        return Ok(Value::bool(false));
    }
    Ok(Value::bool(
        eq_arrays_inline(vm, globals, self_val, arg).map_err(|err| *err)?,
    ))
}

/// [`eq_arrays_inline`] for an Array nested in another, out of line: a
/// level of nesting is one frame of this function.
pub(crate) fn eq_arrays(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Deep<bool> {
    eq_arrays_inline(vm, globals, lhs, rhs)
}

/// `lhs == rhs` for two Arrays: `rb_ary_equal` past its type checks.
///
/// For the receiver of `Array#==` and, through [`Executor::eq_element`]
/// and [`eq_arrays`], for every Array nested in it whose `==` is this
/// one ([`Walker`]). It is kept small for that (no `MonorubyErr` in
/// it). The two Arrays are the caller's to keep alive.
#[inline(always)]
fn eq_arrays_inline(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Deep<bool> {
    // An Array equals itself without any element being looked at, which is
    // where `rb_ary_equal` starts too.
    if lhs.id() == rhs.id() {
        return Ok(true);
    }
    let (l, r) = (lhs.as_array(), rhs.as_array());
    let mut len = l.len();
    if len != r.len() {
        return Ok(false);
    }
    let pair = (lhs.id(), rhs.id());
    if !crate::value::enter_paired(pair) {
        return Ok(true);
    }
    // `recursive_equal`: an element's `==` is Ruby and may resize either
    // Array, so the lengths are read again after each call; Arrays that
    // no longer match in length differ.
    let mut res = Ok(true);
    let mut i = 0;
    while i < len {
        let (a, b) = (l[i], r[i]);
        // CRuby first checks #equal? (identity), which makes
        // [NaN] == [NaN] true since NaN.equal?(NaN) is true.
        if a.id() != b.id() {
            // `rb_equal`: the element's own `==`, never `!=`.
            match vm.eq_element(globals, a, b) {
                Ok(true) => {}
                other => {
                    res = other;
                    break;
                }
            }
            len = l.len();
            if len != r.len() {
                res = Ok(false);
                break;
            }
        }
        i += 1;
    }
    crate::value::leave_paired(pair);
    res
}

///
/// ### Array#<=>
///
/// - self <=> other -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/3.2/method/Array/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn cmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // `rb_check_array_type`: a `to_ary` that answers something other than
    // an Array or nil is a TypeError.
    let Some(rhs) = arg0.check_array_type(vm, globals)? else {
        return Ok(Value::nil());
    };
    if self_val.id() == rhs.id() {
        return Ok(Value::integer(Ordering::Equal as i64));
    }
    // `rhs` may be a fresh Array `#to_ary` made, held only here across
    // every element's `<=>`: root it, or a collection there frees it.
    let rhs: Value = rhs.into();
    let held = vm.temp_len();
    vm.temp_push(rhs);
    let res = cmp_arrays_inline(vm, globals, self_val, rhs);
    vm.temp_clear(held);
    res.map_err(|err| *err)
}

/// [`cmp_arrays_inline`] for an Array nested in another, out of line: a
/// level of nesting is one frame of this function.
fn cmp_arrays(vm: &mut Executor, globals: &mut Globals, lhs: Value, rhs: Value) -> Deep<Value> {
    cmp_arrays_inline(vm, globals, lhs, rhs)
}

/// `lhs <=> rhs` for two Arrays: `rb_ary_cmp` past its type check.
///
/// As [`eq_arrays_inline`]: for the receiver of `Array#<=>` and, through
/// [`cmp_element`] and [`cmp_arrays`], for the Arrays nested in the two.
/// The two Arrays are the caller's to keep alive.
#[inline(always)]
fn cmp_arrays_inline(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Deep<Value> {
    if lhs.id() == rhs.id() {
        return Ok(Value::integer(Ordering::Equal as i64));
    }
    // `recursive_cmp`: the first pair whose `<=>` is not exactly the
    // Fixnum `0` decides, with its *raw* answer (`nil`, `±1`, or even a
    // String). The pairs are those below the shorter length *as it was
    // on entry*; an element's `<=>` may resize either Array, so each
    // element is read afresh, and one that is gone by then is `nil`
    // (`rb_ary_elt`).
    let mut res = Ok(None);
    let pair = (lhs.id(), rhs.id());
    if crate::value::enter_paired(pair) {
        let len = lhs.as_array().len().min(rhs.as_array().len());
        for i in 0..len {
            let l = lhs.as_array().get(i).copied().unwrap_or_default();
            let r = rhs.as_array().get(i).copied().unwrap_or_default();
            match cmp_element(vm, globals, l, r) {
                Ok(v) if v.try_fixnum() == Some(0) => {}
                Ok(v) => {
                    res = Ok(Some(v));
                    break;
                }
                Err(err) => {
                    res = Err(err);
                    break;
                }
            }
        }
        crate::value::leave_paired(pair);
    }
    // No pair decided, or this very pair is already being compared
    // further up: the lengths as they are now do.
    Ok(res?.unwrap_or_else(|| {
        Value::integer(lhs.as_array().len().cmp(&rhs.as_array().len()) as i64)
    }))
}

/// `l <=> r` for a pair of elements: by [`cmp_arrays`] itself for two
/// Arrays whose `<=>` is the builtin ([`Walker`]), by a call otherwise.
#[inline(always)]
fn cmp_element(vm: &mut Executor, globals: &mut Globals, l: Value, r: Value) -> Deep<Value> {
    if let Some(lv) = l.try_rvalue()
        && lv.ty() == ObjTy::ARRAY
        && r.try_rvalue().is_some_and(|rv| rv.ty() == ObjTy::ARRAY)
        && globals
            .store
            .is_walker(lv.class(), IdentId::_CMP, Walker::ArrayCmp)
    {
        crate::machine_stack::check_deep()?;
        // A nested Array is reachable only through the one that holds
        // it, which an element's `<=>` may change: the two are held
        // while they are compared.
        let held = vm.temp_len();
        vm.temp_push(l);
        vm.temp_push(r);
        let mut res = cmp_arrays(vm, globals, l, r);
        vm.temp_clear(held);
        if let Err(err) = &mut res {
            globals.store.trace_walker_frame(err, Walker::ArrayCmp, l);
        }
        return res;
    }
    cmp_by_call(vm, globals, l, r)
}

/// The call of [`cmp_element`], out of line: its `MonorubyErr` is in a
/// frame that is gone before the walk goes on.
#[inline(never)]
fn cmp_by_call(vm: &mut Executor, globals: &mut Globals, l: Value, r: Value) -> Deep<Value> {
    Ok(vm.invoke_method_inner(globals, IdentId::_CMP, l, &[r], None, None)?)
}

///
/// ### Array#[]
///
/// - self[nth] -> object | nil
/// - self[range] -> Array | nil
/// - self[start, length] -> Array | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=5b=5d.html]
#[monoruby_builtin]
fn index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    idx: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    if let Some(arg1) = arg1_ {
        subseq(vm, globals, ary, idx, arg1)
    } else {
        // Non-fixnum, non-range index: delegate. The
        // `Enumerator::ArithmeticSequence` case is handed off to
        // `aseq.__slice_array(self)` — slicing logic lives in
        // `builtins/arithmetic_sequence.rs`.
        // We dispatch via ObjTy so singleton-classed AS values
        // (e.g. those returned by `Range#%`, which patches `inspect`)
        // also hit the fast path. Anything else falls through to the
        // existing `to_int` coercion path.
        if idx.try_fixnum().is_none() && idx.is_range().is_none() {
            if idx.ty() == Some(ObjTy::ARITHMETIC_SEQUENCE) {
                return vm.invoke_method_inner(
                    globals,
                    IdentId::get_id("__slice_array"),
                    idx,
                    &[lfp.self_val()],
                    None,
                    None,
                );
            }
            let i = idx.num2long(vm, globals)?;
            return ary.get_elem1(vm, globals, Value::integer(i));
        }
        ary.get_elem1(vm, globals, idx)
    }
}

/// `ary[start, len]`, both converted with `to_int` when they are not
/// Fixnums.
fn subseq(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: Array,
    start: Value,
    len: Value,
) -> Result<Value> {
    let start = if start.try_fixnum().is_none() {
        Value::integer(start.num2long(vm, globals)?)
    } else {
        start
    };
    let len = if len.try_fixnum().is_none() {
        Value::integer(len.num2long(vm, globals)?)
    } else {
        len
    };
    ary.get_elem2(vm, globals, start, len)
}

///
/// ### Array#__aref (internal)
///
/// - __aref(nth) -> object | nil
/// - __aref(start, length) -> Array | nil
///
/// The element read of the methods in builtins/array.rb: `rb_ary_entry`
/// for one argument, which is converted as `NUM2LONG` converts it (a
/// Range is a TypeError here, as it is for `Array#at`), and `rb_ary_subseq`
/// for two. Private, and not `[]`: a subclass's `[]` is not consulted.
///
#[monoruby_builtin]
fn aref(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    if let Some(len) = arg1 {
        return subseq(vm, globals, lfp.self_val().as_array(), arg0, len);
    }
    let idx = Value::integer(arg0.num2long(vm, globals)?);
    lfp.self_val().as_array().get_elem1(vm, globals, idx)
}

///
/// `__aref(i)` in line. A site in builtins/array.rb has no cache of the
/// index's class as a `[]` site has, so an index the state has not proven
/// is guarded here: anything but a Fixnum leaves for the interpreter,
/// which converts it or raises.
///
fn array_aref(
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
        recv, args, dst, ..
    } = *callsite;
    let Some(dst) = dst else {
        // Nothing to read, but an index that is not an Integer still has
        // to be converted (and may raise).
        return state.class(args) == Some(INTEGER_CLASS);
    };
    state.array_integer_index(ir, store, dst, recv, args);
    true
}

fn array_index(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    idx_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 || idx_class != Some(CachedClass::INTEGER) {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    let dst = if let Some(dst) = dst {
        dst
    } else {
        return true;
    };
    state.array_integer_index(ir, store, dst, recv, args);
    true
}

///
/// ### Array#[]=
///
/// - self[nth] = val
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/=5b=5d=3d.html]
#[monoruby_builtin]
fn index_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // CRuby compiles every two-argument call written under the name `[]=`
    // (`a[i] = v`, and `a.[]=(i, v)` too) to `opt_aset`, which stores into
    // an Array proper with a Fixnum index through `rb_ary_store` and never
    // calls this method. The one observable difference is a frozen
    // receiver, where the index is reported first. `a[i] = v` is the
    // index-assign instruction here; the call syntax arrives as a call.
    if self_val.is_frozen()
        && arg2.is_none()
        && self_val.class() == ARRAY_CLASS
        && let Some(idx) = arg0.try_fixnum()
        && let Some((false, callid)) = crate::codegen::runtime::entered_by(globals, vm.cfp())
        && globals.store[callid].name == Some(IdentId::_INDEX_ASSIGN)
    {
        return Array::store(&globals.store, self_val, idx, arg1);
    }
    let mut ary = self_val.as_array_mut(&globals.store)?;
    if arg2.is_none() {
        let i = arg0;
        let val = arg1;
        if let Some(idx) = i.try_fixnum() {
            ary.set_index(idx, val)
        } else if let Some(range) = i.is_range() {
            // Resolve the start. A negative start that is still out of bounds
            // after wrapping raises RangeError (unlike a bare negative Integer
            // index, which raises IndexError).
            let start = if range.start().is_nil() {
                0
            } else {
                let s = range.start().num2long(vm, globals)?;
                let s = if s < 0 { s + ary.len() as i64 } else { s };
                if s < 0 {
                    return Err(MonorubyErr::rangeerr(format!(
                        "{} out of range",
                        i.to_s(&globals.store)
                    )));
                }
                s as usize
            };
            // Resolve the length. Unlike the start, a negative end that is out
            // of bounds is not an error: it simply yields a zero-length
            // (insertion) replacement at `start`.
            let len = if range.end().is_nil() {
                // endless range: length is from start to end of array
                ary.len().checked_sub(start)
            } else {
                let e = range.end().num2long(vm, globals)?;
                let e = if e < 0 { e + ary.len() as i64 } else { e };
                let e = if range.exclude_end() { e } else { e + 1 };
                usize::try_from(e - start as i64).ok()
            };
            if let Some(len) = len {
                ary.set_index2(start, len, val)
            } else {
                // end < start: treat as zero-length replacement at start
                ary.set_index2(start, 0, val)
            }
        } else {
            let idx = i.num2long(vm, globals)?;
            ary.set_index(idx, val)
        }
    } else {
        let start = arg0.num2long(vm, globals)?;
        let l = arg1.num2long(vm, globals)?;
        if l < 0 {
            return Err(MonorubyErr::indexerr(format!("negative length ({})", l)));
        }
        let mut i = start;
        if i < 0 {
            i += ary.len() as i64;
            if i < 0 {
                return Err(MonorubyErr::index_too_small(start, -(ary.len() as i64)));
            }
        }
        let val = arg2.unwrap();
        // Try #to_ary conversion for multi-element assignment.
        let val = if val.try_array_ty().is_some() {
            val
        } else if let Some(a) = val.check_array_type(vm, globals)? {
            a.peel()
        } else {
            val
        };
        ary.set_index2(i as usize, l as usize, val)
    }
}

fn array_index_assign(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    idx_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    match callsite.pos_num {
        2 => {
            let CallSiteInfo {
                recv, args, dst, ..
            } = *callsite;
            // An `IndexAssign` site hands over the index class its cache
            // observed and has no result register. A method call
            // (`__aset(i, v)` in builtins/array.rb) hands over neither:
            // the index has to be one the state has proven, and a call
            // whose value is used takes the ordinary path.
            if dst.is_some()
                || (idx_class != Some(CachedClass::INTEGER)
                    && state.class(args) != Some(INTEGER_CLASS))
            {
                return false;
            }
            // `Array#[]=` called as a method (`send(:[]=, i, v)`, `__aset`)
            // raises FrozenError ahead of any IndexError, where the
            // instruction checks the index first (`Array::store`, which
            // the lowering's slow path follows). A frozen receiver of a
            // call is left to the interpreter, which calls the method.
            let is_call = state.pc().op() != Some(crate::bytecode::Opcode::IndexAssign);
            state.array_integer_index_assign(ir, store, args + 1usize, recv, args, is_call);
            true
        }
        3 => array_slice_assign(state, ir, ctx, store, callid),
        _ => false,
    }
}

///
/// JIT-inline the *slice* form `ary[start, len] = other`.
///
/// The generic `index_assign` path costs two `coerce_to_int_i64`s, a
/// `#to_ary` probe and `ArrayInner::set_index2`'s full resize/`copy_within`
/// dance. But the overwhelmingly common shape — the one emulator inner loops
/// write, e.g. `@bg_pixels[@scroll_xfine, 8] = @bg_pattern_lut[…]` — replaces
/// a run with an equally long one *inside* the array, which is a plain copy:
/// nothing moves, nothing resizes, no element is dropped or added.
///
/// So the inline path takes `len` from a compile-time literal and checks the
/// rest at run time (`other` is an `Array`, `other.len() == len`,
/// `0 <= start` and `start + len <= self.len()`), copying `len` values when
/// they all hold. Anything else — a growing/shrinking splice, a negative
/// index — falls into `set_array_slice_pure`, which performs the builtin's
/// splice for an Array right-hand side. It runs no Ruby: for a right-hand
/// side that is not an Array (`#to_ary`), or where the builtin raises, it
/// declines, the JIT code deopts and the interpreter makes the call in a
/// frame; a site that keeps declining is stamped and takes the ordinary
/// call from its recompile on (#2156).
///
fn array_slice_assign(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
) -> bool {
    /// Beyond this the unrolled copy stops paying for the call it replaces.
    const MAX_INLINE_SLICE: i64 = 8;
    let callsite = &store[callid];
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    assert!(dst.is_none());
    if state.pc().impure_helper() {
        return false;
    }
    let start = args;
    let count = args + 1usize;
    let src = args + 2usize;
    // `idx_class` is only fed for 1-positional-argument sites, so gate on the
    // abstract state directly. The weak predicate is deliberate: the common
    // `ary[ivar, 8] = …` reads its start straight out of an instance variable,
    // which the state has not narrowed to Fixnum, and `load_fixnum`'s own
    // guard covers it. Only a slot *proven* to hold something else (a Float,
    // a Range) is refused, since that guard would deopt every time.
    if !state.may_be_fixnum(start) {
        return false;
    }
    // `len` must be a literal: it is what the copy is unrolled by.
    let Some(len) = state.is_fixnum_literal(count) else {
        return false;
    };
    let len = len.get();
    if !(0..=MAX_INLINE_SLICE).contains(&len) {
        return false;
    }
    let len = len as usize;

    state.load(ir, recv, GP::Rdi);
    let deopt = ir.new_deopt(state);
    ir.guard_frozen(deopt);
    state.load_fixnum(ir, start, GP::Rsi);
    state.load(ir, src, GP::Rdx);
    let using_fpr = state.get_using_fpr(ir);
    let helper = set_array_slice_pure as *const () as u64;
    ir.fpr_save(using_fpr);
    ir.inline_keeping_ivar_base(move |r#gen, _, _, _| r#gen.emit_array_slice_assign(helper, len));
    ir.fpr_restore(using_fpr);
    ctx.pure_helper_exit(state, ir);
    true
}

///
/// The out-of-line half of `array_slice_assign`: `ary[start, len] = val`
/// when the right-hand side is an Array, so that no `#to_ary` is called —
/// a helper called from JIT code has no frame and must not run Ruby
/// (#2156). The receiver's class and unfrozen-ness are already guarded by
/// the JIT, and `len` comes from the literal `array_slice_assign` bounded
/// to `0..=MAX_INLINE_SLICE`. It answers 0 — with no error set and the
/// receiver untouched — for any other right-hand side, and where the
/// builtin would raise (an index out of range, detected before anything
/// is stored): the JIT code deopts and the interpreter performs the
/// assignment in a frame.
///
extern "C" fn set_array_slice_pure(
    base: Value,
    mut start: i64,
    len: usize,
    val: Value,
    _: &mut Executor,
    _: &mut Globals,
) -> Option<Value> {
    val.try_array_ty()?;
    let mut ary = base.as_array();
    if start < 0 {
        start += ary.len() as i64;
        if start < 0 {
            return None;
        }
    }
    ary.set_index2(start as usize, len, val).ok()
}

///
/// ### Array#clear
///
/// - clear -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/clear.html]
#[monoruby_builtin]
fn clear(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.expect_no_block()?;
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    ary.clear();
    Ok(ary.into())
}

///
/// ### Array#replace
///
/// - replace(other) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/replace.html]
#[monoruby_builtin]
fn replace(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut self_ary = lfp.self_val().as_array_mut(&globals.store)?;
    let other = arg0.coerce_to_array(vm, globals)?;
    // Copy elements first to handle the case where self and other are the same array.
    let elems: Vec<Value> = other.iter().cloned().collect();
    self_ary.clear();
    self_ary.extend_from_slice(&elems);
    Ok(self_ary.into())
}

///
/// ### Array#fill
///
/// - fill(val) -> self
/// - fill(val, start, length = nil) -> self
/// - fill(val, range) -> self
/// - fill {|index| ... } -> self
/// - fill(start, length = nil) {|index| ... } -> self
/// - fill(range) {|index| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/fill.html]
#[monoruby_builtin]
fn fill(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
    arg1_: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;

    if let Some(bh) = lfp.block() {
        // Block form: fill {}, fill(start) {}, fill(start, length) {}, fill(range) {}
        // The value comes from the block, so at most two positional args
        // (start, length) are allowed — a third is an ArgumentError.
        if arg2.is_some() {
            return Err(MonorubyErr::wrong_number_of_arg_range(3, 0..=2));
        }
        let data = vm.get_block_data(globals, bh)?;
        let (start, end_idx) = if let Some(arg0) = arg0_ {
            if let Some(range) = arg0.is_range() {
                // fill(range) {|index| ... } -> self
                fill_range_indices(vm, globals, &ary, range)?
            } else {
                // fill(start, length = nil) {|index| ... } -> self
                let start = arg0.num2long(vm, globals)?;
                let start = if start < 0 {
                    let s = ary.len() as i64 + start;
                    if s < 0 { 0i64 } else { s }
                } else {
                    start
                } as usize;
                if let Some(len_val) = arg1_ {
                    if len_val.is_nil() {
                        // nil length means fill to end
                        (start, ary.len())
                    } else {
                        let len = len_val.num2long(vm, globals)?;
                        if len <= 0 {
                            return Ok(ary.into());
                        }
                        let end_idx = start
                            .checked_add(len as usize)
                            .ok_or_else(|| MonorubyErr::argumenterr("argument too big"))?;
                        (start, end_idx)
                    }
                } else {
                    // fill {|index| ... } -> self
                    (start, ary.len())
                }
            }
        } else {
            (0, ary.len())
        };
        if end_idx > ary.len() {
            fill_resize(&mut ary, end_idx)?;
        }
        for i in start..end_idx {
            let val = vm.invoke_block(globals, &data, &[Value::integer(i as i64)])?;
            ary[i] = val;
        }
    } else {
        // Non-block form: fill(val), fill(val, start), fill(val, start, length), fill(val, range)
        let val = if let Some(v) = arg0_ {
            v
        } else {
            return Err(MonorubyErr::wrong_number_of_arg_range(0, 1..=3));
        };
        if let Some(arg1) = arg1_ {
            // The range form is `fill(val, range)` only — with a third
            // (length) argument, `arg1` is a start index, so a Range there
            // is a TypeError (Range has no `#to_int`), matching CRuby.
            if let Some(range) = arg1.is_range().filter(|_| arg2.is_none()) {
                // fill(val, range) -> self
                let (start, end_idx) = fill_range_indices(vm, globals, &ary, range)?;
                if end_idx > ary.len() {
                    fill_resize(&mut ary, end_idx)?;
                }
                for i in start..end_idx {
                    ary[i] = val;
                }
            } else {
                // fill(val, start, length = nil) -> self.
                // A `nil` start means 0 (CRuby coerces nil to 0 here,
                // rather than raising as `Integer(nil)` would).
                let start = if arg1.is_nil() {
                    0i64
                } else {
                    arg1.num2long(vm, globals)?
                };
                let start = if start < 0 {
                    let s = ary.len() as i64 + start;
                    if s < 0 { 0i64 } else { s }
                } else {
                    start
                } as usize;
                // Only an *explicit* length extends the array; the
                // start-only and `nil`-length forms fill existing elements
                // from `start` to the end and never grow it (so a `start`
                // past the end is a no-op). `start..len` is an empty range
                // when `start >= len`, so no bounds check is needed.
                if let Some(len_val) = arg2
                    && !len_val.is_nil()
                {
                    let len = len_val.num2long(vm, globals)?;
                    if len <= 0 {
                        return Ok(ary.into());
                    }
                    let end_idx = start
                        .checked_add(len as usize)
                        .ok_or_else(|| MonorubyErr::argumenterr("argument too big"))?;
                    if end_idx > ary.len() {
                        fill_resize(&mut ary, end_idx)?;
                    }
                    for i in start..end_idx {
                        ary[i] = val;
                    }
                } else {
                    let len = ary.len();
                    for i in start..len {
                        ary[i] = val;
                    }
                }
            }
        } else {
            // fill(val) -> self
            ary.fill(val);
        }
    }
    Ok(ary.into())
}

/// Grow the array for `fill`. As in `rb_ary_fill`, an end past
/// `ARY_MAX_SIZE` is an ArgumentError and a length the allocator refuses
/// a NoMemoryError (`[1].fill(0, 0, 2**40)`).
fn fill_resize(ary: &mut Array, new_len: usize) -> Result<()> {
    if new_len > ARY_MAX_SIZE {
        return Err(MonorubyErr::argumenterr("argument too big"));
    }
    if new_len > ARY_CAPA_PROBE && !crate::builtins::kernel::array_capa_available(new_len) {
        return Err(MonorubyErr::nomemoryerr());
    }
    ary.resize(new_len, Value::nil());
    Ok(())
}

/// Helper to compute (start, end) indices from a Range for Array#fill.
fn fill_range_indices(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: &Array,
    range: &RangeInner,
) -> Result<(usize, usize)> {
    let len = ary.len() as i64;
    // nil begin means 0 (beginless range)
    let mut start = if range.start().is_nil() {
        0i64
    } else {
        range.start().num2long(vm, globals)?
    };
    if start < 0 {
        start += len;
        if start < 0 {
            return Err(MonorubyErr::rangeerr(format!(
                "{}..{} out of range",
                range.start().num2long(vm, globals)?,
                if range.end().is_nil() {
                    String::new()
                } else {
                    range.end().num2long(vm, globals)?.to_string()
                }
            )));
        }
    }
    // nil end means array length (endless range)
    let end_idx = if range.end().is_nil() {
        len
    } else {
        let mut end_val = range.end().num2long(vm, globals)?;
        if end_val < 0 {
            end_val += len;
        }
        if range.exclude_end() {
            end_val
        } else {
            end_val + 1
        }
    };
    if end_idx < start {
        return Ok((start as usize, start as usize));
    }
    Ok((start as usize, end_idx as usize))
}

///
/// ### Array#drop
///
/// - drop(n) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/drop.html]
#[monoruby_builtin]
fn drop(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    let num = arg0.num2long(vm, globals)?;
    if num < 0 {
        return Err(MonorubyErr::argumenterr("attempt to drop negative size"));
    }
    let num = num as usize;
    if num >= ary.len() {
        return Ok(Value::array_empty());
    };
    let ary = &ary[num..];
    Ok(Value::array_from_slice(&ary))
}

///
/// ### Array#zip
///
/// - zip(*lists) -> [[object]]
/// - zip(*lists) {|v1, v2, ...| ...} -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/zip.html]
#[monoruby_builtin]
fn zip(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let self_ary = lfp.self_val().as_array();
    let self_len = self_ary.len();
    let each_id = IdentId::EACH;
    let zip_pull_id = IdentId::get_id("__zip_pull");

    vm.with_temp_scope(|vm| {
        // Phase 1: stash each converted argument as a GC-rooted Array on the
        // temp_stack at offsets [base..base + n_args].
        let base = vm.temp_len();
        for a in rest.iter() {
            if let Ok(ary) = a.coerce_to_array(vm, globals) {
                vm.temp_push(ary.into());
            } else if globals.check_method(*a, each_id).is_some() {
                // Collect with `each` + break (`Array#__zip_pull`,
                // CRuby's rb_ary_zip / take_items protocol) rather than
                // `to_enum` + `next`: no fiber in the path, and every
                // exception the argument's `each` raises — StopIteration
                // included — reaches the caller. An Enumerator-based
                // pull cannot make that distinction, because a
                // user-raised StopIteration and the enumerator's own
                // end-of-iteration signal arrive as the same exception
                // from `#next` (issue #1080).
                let pulled = vm.invoke_method_inner(
                    globals,
                    zip_pull_id,
                    lfp.self_val(),
                    &[*a, Value::integer(self_len as i64)],
                    None,
                    None,
                )?;
                vm.temp_push(pulled);
            } else {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong argument type {} (must respond to :each)",
                    a.get_real_class_name(&globals.store),
                )));
            }
        }
        let n_args = vm.temp_len() - base;

        // Phase 2: build rows. Each `row` is consumed (passed to invoke_block
        // or pushed into result_ary) before the next Ruby callback, so it does
        // not need its own temp protection.
        if let Some(bh) = lfp.block() {
            // CRuby yields the row's elements as that many values when
            // `rb_block_arity() > 1`, and the row as one Array otherwise.
            // A block spreads the Array over its parameters anyway, so
            // only a lambda can tell: `->(x, y) { }` takes a row of two.
            let in_values =
                super::hash::lambda_block_arity(vm, globals, bh)?.is_some_and(|ar| ar > 1);
            let data = vm.get_block_data(globals, bh)?;
            for (i, val) in self_ary.iter().enumerate() {
                let mut row = Array::new_empty();
                row.push(*val);
                for j in 0..n_args {
                    let arg = vm.temp_at(base + j).as_array();
                    row.push(if i < arg.len() { arg[i] } else { Value::nil() });
                }
                if in_values {
                    // `row` is reachable only from here while the block
                    // runs: keep it on the temp stack.
                    vm.temp_push(row.as_val());
                    let res = vm.invoke_block(globals, &data, &row);
                    vm.temp_pop();
                    res?;
                } else {
                    vm.invoke_block(globals, &data, &[row.as_val()])?;
                }
            }
            Ok(Value::nil())
        } else {
            let mut result_ary = Array::new_empty();
            for (i, val) in self_ary.iter().enumerate() {
                let mut row = Array::new_empty();
                row.push(*val);
                for j in 0..n_args {
                    let arg = vm.temp_at(base + j).as_array();
                    row.push(if i < arg.len() { arg[i] } else { Value::nil() });
                }
                result_ary.push(row.as_val());
            }
            Ok(result_ary.as_val())
        }
    })
}

///
/// ### Array#inject
///
/// - inject(init = self.first) {|result, item| ... } -> object
/// - inject(sym) -> object
/// - inject(init, sym) -> object
/// - reduce(init = self.first) {|result, item| ... } -> object
/// - reduce(sym) -> object
/// - reduce(init, sym) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerable/i/inject.html]
#[monoruby_builtin]
fn inject(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
    arg1_: Option<Value>,
) -> Result<Value> {
    if let Some(res) = enumerable_unless_basic_each(
        vm,
        globals,
        lfp.self_val(),
        &[arg0_, arg1_],
        lfp.block(),
        "inject",
    )? {
        return Ok(res);
    }
    // A block is used only for the 0/1-argument forms. With two
    // arguments (init, sym) the block is ignored (CRuby warns).
    if let Some(bh) = lfp.block()
        && arg1_.is_none()
    {
        // Fold with the block, re-reading the receiver by index each step so
        // that growing the array inside the block is tolerated: CRuby visits
        // the appended elements too (and a shrink simply stops early). A
        // snapshot iterator would miss them.
        let self_val = lfp.self_val();
        let data = vm.get_block_data(globals, bh)?;
        let (mut res, mut i) = if arg0_.is_none() {
            let ary = self_val.as_array();
            if ary.len() == 0 {
                return Ok(Value::nil());
            }
            (ary[0], 1usize)
        } else {
            (arg0_.unwrap(), 0usize)
        };
        loop {
            let elem = {
                let ary = self_val.as_array();
                if i >= ary.len() {
                    break;
                }
                ary[i]
            };
            i += 1;
            res = vm.invoke_block(globals, &data, &[res, elem])?;
        }
        return Ok(res);
    }
    if lfp.block().is_some() && arg1_.is_some() {
        // CRuby emits this with an implicit `uplevel: 1`, so the message is
        // prefixed with the location of the `inject` call site.
        vm.ruby_warn_caller(globals, "warning: given block not used")?;
    }
    let self_ = lfp.self_val().as_array();
    // The `inject(sym)` form may consume the first element as the
    // initial accumulator; track where the remaining elements start.
    // A non-Symbol/String method name is coerced via `#to_str`.
    // The name is looked up as `rb_check_id` does: a String no Symbol
    // exists for stays a String, and each step is a `send` of it (which
    // makes the Symbol only for a receiver with a `method_missing` of
    // its own).
    let (name, mut res, mut start) = if let Some(arg0) = arg0_ {
        if let Some(arg1) = arg1_ {
            (
                super::kernel::checked_name(vm, globals, arg1)?,
                arg0,
                0usize,
            )
        } else {
            let name = super::kernel::checked_name(vm, globals, arg0)?;
            if self_.len() == 0 {
                return Ok(Value::nil());
            }
            (name, self_[0], 1usize)
        }
    } else {
        // No block and no operation: CRuby's
        // `rb_check_arity(argc, block ? 0 : 1, 2)`.
        return Err(MonorubyErr::wrong_number_of_arg_range(0, 1..=2));
    };
    let sym = match name {
        super::kernel::CheckedName::Id(id) => id,
        super::kernel::CheckedName::Unknown(name) => {
            let Some(v) = self_.get(start).copied() else {
                return Ok(res);
            };
            let id = super::kernel::send_unknown_name(globals, res, name, &[v], true)?;
            res = vm.invoke_method_inner(globals, id, res, &[v], None, None)?;
            start += 1;
            id
        }
    };
    // Fast path for `inject(:+)` on a Fixnum accumulator: skip method
    // dispatch entirely while elements stay in i64 range.
    if sym == IdentId::_ADD
        && let Some(acc_i) = res.try_fixnum()
    {
        let mut acc = acc_i;
        let len = self_.len();
        let mut i = start;
        while i < len {
            let v = self_[i];
            let Some(x) = v.try_fixnum() else { break };
            let Some(new) = acc.checked_add(x) else { break };
            acc = new;
            i += 1;
        }
        if i == len {
            return Ok(Value::integer(acc));
        }
        // Resume generic dispatch with the partial sum we have so far.
        res = Value::integer(acc);
        start = i;
    }
    for v in self_[start..].iter() {
        // `rb_funcallv_public`: a public method, found under the
        // refinements of the Ruby code that called `inject`.
        res = vm.invoke_method_public(globals, sym, res, &[*v], None, None)?;
    }
    Ok(res)
}

///
/// ### Array#join
///
/// - join(sep = $,) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/join.html]
#[monoruby_builtin]
fn join(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let ary = lfp.self_val().as_array();

    // CRuby warns about a non-nil `$,` whenever join would fall back
    // to it (no separator argument or an explicit nil). The warning
    // fires even for an empty array.
    let would_use_global_sep = match &arg0 {
        None => true,
        Some(v) => v.is_nil(),
    };
    if would_use_global_sep && !globals.ofs().is_nil() {
        // `:deprecated`-category (silent unless `Warning[:deprecated]`),
        // matching CRuby — see the `$;` warning in `String#split`.
        vm.warn_deprecated(globals, "warning: $, is set to non-nil value")?;
    }

    // Empty array shortcut: CRuby returns `""` tagged US-ASCII
    // without ever inspecting the separator (in particular, no
    // `#to_str` is sent to it). Doing this before separator
    // coercion is what lets the spec's `does not call #to_str on
    // the separator if the array is empty` test pass.
    if ary.is_empty() {
        let _ = arg0; // separator intentionally unused
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            b"",
            Encoding::UsAscii,
        )));
    }

    // Resolve the separator as a `(bytes, encoding, code_range)`
    // triple. Carrying the code range lets the join propagate
    // CRuby's "left-encoding wins on 7-bit content" rule even
    // when the separator is the first non-empty thing emitted.
    let (sep_bytes, sep_enc, sep_cr): (Vec<u8>, Encoding, CodeRange) =
        if let Some(sep) = &arg0 {
            if sep.is_nil() {
                match get_output_field_separator(globals) {
                    Some(s) => {
                        let inner = RStringInner::from_str_scanned(&s);
                        let bytes = inner.as_bytes().to_vec();
                        let enc = inner.encoding();
                        let cr = inner.code_range();
                        (bytes, enc, cr)
                    }
                    None => (Vec::new(), Encoding::UsAscii, CodeRange::SevenBit),
                }
            } else if let Some(inner) = sep.is_rstring_inner() {
                (
                    inner.as_bytes().to_vec(),
                    inner.encoding(),
                    inner.code_range(),
                )
            } else {
                let s = sep.coerce_to_string(vm, globals)?;
                let inner = RStringInner::from_str_scanned(s.as_str());
                let bytes = inner.as_bytes().to_vec();
                let enc = inner.encoding();
                let cr = inner.code_range();
                (bytes, enc, cr)
            }
        } else {
            match get_output_field_separator(globals) {
                Some(s) => {
                    let inner = RStringInner::from_str_scanned(s.as_str());
                    let bytes = inner.as_bytes().to_vec();
                    let enc = inner.encoding();
                    let cr = inner.code_range();
                    (bytes, enc, cr)
                }
                None => (Vec::new(), Encoding::UsAscii, CodeRange::SevenBit),
            }
        };

    let mut visited: HashSet<u64> = HashSet::default();
    visited.insert(ary.id());
    // Size the buffer from the elements that are already Strings (the
    // common case is all of them) plus the separators, so the join
    // allocates once instead of growing by doubling.
    let estimate = ary
        .iter()
        .map(|v| v.is_rstring_inner().map_or(8, |s| s.len()))
        .sum::<usize>()
        + sep_bytes.len() * ary.len().saturating_sub(1);
    let mut result: Vec<u8> = Vec::with_capacity(estimate);
    // `None` means "nothing appended yet"; the first emitted
    // fragment seeds the running encoding (CRuby's left-wins
    // rule on 7-bit content).
    let mut state: Option<(Encoding, CodeRange)> = None;
    array_join(
        vm,
        globals,
        ary,
        &sep_bytes,
        sep_enc,
        sep_cr,
        &mut visited,
        &mut result,
        &mut state,
    )?;
    // The running state carries the result's code range (the fold in
    // `merge_join_state`), so the buffer is adopted as-is: no copy and
    // no re-scan of the bytes just written.
    let (final_enc, final_cr) = state.unwrap_or((Encoding::UsAscii, CodeRange::SevenBit));
    let inner = RStringInner::from_vec_cr(result, final_enc, final_cr);
    Ok(Value::string_from_inner(inner))
}

/// Get the value of $, (output field separator) as a String.
fn get_output_field_separator(globals: &mut Globals) -> Option<String> {
    let v = globals.ofs();
    if v.is_nil() {
        None
    } else {
        Some(v.to_s(&globals.store))
    }
}

/// Combine the running `(enc, cr)` state with a newly-appended
/// fragment, using the same `Encoding::compatible` rule as
/// `String#+` / `String#==`. Returns the new running state, or
/// `None` when the two are incompatible (caller raises
/// `Encoding::CompatibilityError`).
///
/// `cur` of `None` means "nothing appended yet" — the first
/// fragment's encoding becomes the seed verbatim. CRuby's
/// `Array#join` "left-wins on 7-bit content" rule depends on
/// this: seeding the running state with US-ASCII would otherwise
/// make a UTF-8 7-bit literal collapse into US-ASCII.
fn merge_join_state(
    cur: Option<(Encoding, CodeRange)>,
    cur_len: usize,
    other_enc: Encoding,
    other_cr: CodeRange,
    other_len: usize,
) -> Option<(Encoding, CodeRange)> {
    let (cur_enc, cur_cr) = match cur {
        Some(state) => state,
        None => return Some((other_enc, other_cr)),
    };
    // `enc_compatible_latter`'s two empty-string rules come before
    // any question of ASCII compatibility: an empty piece changes
    // nothing (`[utf16].join("")`), and an empty accumulator takes the
    // piece's encoding unless it is ASCII-compatible and the piece is
    // 7-bit (`["".encode("EUC-JP"), "あ"].join` is UTF-8).
    if other_len == 0 {
        return Some((cur_enc, cur_cr));
    }
    if cur_len == 0 {
        return Some(
            if cur_enc.is_ascii_compatible() && matches!(other_cr, CodeRange::SevenBit) {
                (cur_enc, other_cr)
            } else {
                (other_enc, other_cr)
            },
        );
    }
    let combined_enc = Encoding::compatible(cur_enc, cur_cr, other_enc, other_cr)?;
    // The result's code range is the fold `concatenate_string_inner`
    // uses: two well-formed sides stay well-formed, and anything
    // involving a broken or unclassified side is left for a later scan
    // — a broken piece can complete an earlier broken one (`"\xE3"` +
    // `"\x81\x82"` joins to a valid `"あ"`), so `Broken` must not be
    // recorded as final. `Encoding::compatible` only asks whether a side
    // is 7-bit, so the negotiation sees no difference.
    let combined_cr = match (cur_cr, other_cr) {
        (CodeRange::SevenBit, CodeRange::SevenBit) => CodeRange::SevenBit,
        (
            CodeRange::SevenBit | CodeRange::Valid,
            CodeRange::SevenBit | CodeRange::Valid,
        ) => CodeRange::Valid,
        _ => CodeRange::Unknown,
    };
    Some((combined_enc, combined_cr))
}

/// Append `s`'s bytes to `out`, widening `(enc, cr)` to be compatible
/// with `s`. Returns Err when the two encodings can't co-exist
/// (CRuby raises `Encoding::CompatibilityError`).
fn append_string(
    out: &mut Vec<u8>,
    state: &mut Option<(Encoding, CodeRange)>,
    s: &RStringInner,
    store: &crate::globals::Store,
) -> Result<()> {
    let new_state = match merge_join_state(
        *state,
        out.len(),
        s.encoding(),
        s.code_range(),
        s.as_bytes().len(),
    ) {
        Some(st) => st,
        None => {
            let cur_enc = state.map(|(e, _)| e).unwrap_or(Encoding::UsAscii);
            return Err(MonorubyErr::incompatible_encoding(
                store,
                cur_enc,
                s.encoding(),
            ));
        }
    };
    out.extend_from_slice(s.as_bytes());
    *state = Some(new_state);
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn array_join(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: Array,
    sep: &[u8],
    sep_enc: Encoding,
    sep_cr: CodeRange,
    visited: &mut HashSet<u64>,
    out: &mut Vec<u8>,
    state: &mut Option<(Encoding, CodeRange)>,
) -> Result<()> {
    // One level of this recursion per nesting level of the Array.
    crate::machine_stack::check()?;
    // By index, re-reading `ary` at every step as CRuby's `ary_join_1`
    // does: the conversions below run Ruby, which may resize it.
    let mut i = 0;
    while let Some(&v) = ary.get(i) {
        if i > 0 {
            // Inline-append the separator: no temporary string,
            // just merge `(sep_enc, sep_cr)` into the running
            // state and copy bytes.
            let new_state = merge_join_state(*state, out.len(), sep_enc, sep_cr, sep.len()).ok_or_else(|| {
                let cur_enc = state.map(|(e, _)| e).unwrap_or(Encoding::UsAscii);
                MonorubyErr::incompatible_encoding(&globals.store, cur_enc, sep_enc)
            })?;
            out.extend_from_slice(sep);
            *state = Some(new_state);
        }
        i += 1;
        // If element is already a string, use its raw bytes + encoding
        if let Some(inner) = v.is_rstring_inner() {
            append_string(out, state, inner, &globals.store)?;
            continue;
        }
        // If element is an array, recursively join. Conversion order:
        // to_str -> to_ary -> to_s, the first two by
        // `rb_check_string_type` / `rb_check_array_type` (an answer of
        // the wrong class other than nil is a TypeError).
        let inner_ary = if let Some(inner_ary) = v.try_array_ty() {
            Some(inner_ary)
        } else if let Some(ret) = v.check_string_type(vm, globals)? {
            append_string(out, state, ret.as_rstring_inner(), &globals.store)?;
            continue;
        } else {
            v.check_array_type(vm, globals)?
        };
        if let Some(inner_ary) = inner_ary {
            if !visited.insert(inner_ary.id()) {
                return Err(MonorubyErr::argumenterr("recursive array join"));
            }
            // The nested Array may be a fresh one an element's `#to_ary`
            // made, or one the conversions of its elements remove from
            // `ary`; either way nothing else holds it while those run, so
            // root it, or a collection frees it mid-walk.
            vm.with_temp_scope(|vm| {
                vm.temp_push(inner_ary.into());
                array_join(
                    vm, globals, inner_ary, sep, sep_enc, sep_cr, visited, out, state,
                )
            })?;
            visited.remove(&inner_ary.id());
            continue;
        }
        // Neither a String nor an Array: `rb_obj_as_string`, which calls
        // `to_s` as `rb_funcall` does. A `method_missing` that answers it
        // counts, an answer that is not a String is replaced by the
        // default `#<Class:0x…>` rendering, and with no `to_s` at all (a
        // class that `undef`ed it) the NoMethodError is the call's own.
        let s = vm.obj_as_string(globals, v)?;
        append_string(out, state, s.as_rstring_inner(), &globals.store)?;
    }
    Ok(())
}

///
/// ### Array#first(n)
///
/// - first(n) -> Array
///
/// `__first`: `Array#first` (builtins/array.rb) hands the one-argument
/// form here.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/first.html]
#[monoruby_builtin]
fn first(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr, n: i64) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    if n < 0 {
        return Err(MonorubyErr::argumenterr("negative array size"));
    }
    let n = (n as usize).min(ary.len());
    Ok(Value::array_from_slice(&ary[0..n]))
}

///
/// ### Array#last(n)
///
/// - last(n) -> Array
///
/// `__last`: `Array#last` (builtins/array.rb) hands the one-argument form
/// here.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/last.html]
#[monoruby_builtin]
fn last(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr, n: i64) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    if n < 0 {
        return Err(MonorubyErr::argumenterr("negative array size"));
    }
    let n = ary.len() - (n as usize).min(ary.len());
    Ok(Value::array_from_slice(&ary[n..]))
}

///
/// ### Array#take
///
/// - take(n) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/take.html]
#[monoruby_builtin]
fn take(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    let n = arg0.num2long(vm, globals)?;
    if n < 0 {
        return Err(MonorubyErr::argumenterr("attempt to take negative size"));
    }
    let n = n as usize;
    if n > ary.len() {
        Ok(ary.as_val().dup())
    } else {
        Ok(Value::array_from_slice(&ary[0..n]))
    }
}

///
/// `Array#__modify_check` (internal): `rb_ary_modify_check`, the
/// FrozenError of a frozen receiver. The Ruby methods test `frozen?`
/// themselves and come here only to raise.
///
#[monoruby_builtin]
fn modify_check(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    Ok(Value::nil())
}

///
/// `Array#__close_gap(kept, seen)` (internal): CRuby's
/// `select_bang_ensure`, what `select!` / `keep_if` / `reject!` /
/// `delete_if` (builtins/array.rb) run when they are left, by whatever
/// way. Of the first `seen` elements, the `kept` ones that stay have been
/// moved to the front already; this drops the rest of them and moves the
/// elements not looked at yet (after a `break` or an exception) down.
/// Nothing happens when the block shrank the receiver below `kept`.
///
#[monoruby_builtin]
fn close_gap(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    kept: i64,
    seen: i64,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let len = self_val.as_array().len() as i64;
    if 0 <= kept && kept < len && kept < seen {
        let mut ary = self_val.as_array_mut(&globals.store)?;
        if seen < len {
            ary.drain(kept as usize..seen as usize);
        } else {
            ary.truncate(kept as usize);
        }
    }
    Ok(Value::nil())
}

///
/// `Array#__sum(init)` (internal): `Array#sum` without a block
/// (builtins/array.rb runs the block form, with the same steps).
///
/// CRuby's `rb_ary_sum`, in three phases. While the initial value and
/// the elements are Integers or Rationals, the sum is exact. From the
/// first Float on it is the Kahan-Babuska compensated summation over
/// doubles, into which Integers and Rationals are converted; the
/// compensation is added once, at the end. An element that is no number
/// ends that too (dropping the compensation, as CRuby does), and the
/// rest is `+` on whatever the elements are, which is also where an
/// initial value that is no number starts.
///
#[monoruby_builtin]
fn sum(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let init = arg0.unwrap_or(Value::i32(0));
    if self_val.as_array().is_empty() {
        return Ok(init);
    }
    // The usual case: Fixnums throughout, and a total that stays one.
    if let Some(init_i) = init.try_fixnum() {
        let mut acc: i64 = init_i;
        let mut fast_ok = true;
        for v in self_val.as_array().iter() {
            let Some(x) = v.try_fixnum() else {
                fast_ok = false;
                break;
            };
            let Some(new) = acc.checked_add(x) else {
                fast_ok = false;
                break;
            };
            acc = new;
        }
        if fast_ok {
            return Ok(Value::integer(acc));
        }
    }
    let is_integer = |v: Value| matches!(v.unpack(), RV::Fixnum(_) | RV::BigInt(_));
    let is_rational = |v: Value| v.class() == RATIONAL_CLASS;
    // `rb_funcall(v, '+', 1, e)`: a function call, which checks no
    // visibility, so a private or protected `+` of the elements is called
    // (#2726). `inject(:+)` is `rb_funcallv_public` and refuses them.
    let add = |vm: &mut Executor, globals: &mut Globals, lhs: Value, rhs: Value| {
        executor::op::add_values(vm, globals, lhs, rhs, true).ok_or_else(|| vm.take_error())
    };
    let init_is_float = init.try_float().is_some();
    // The running total is often a fresh object that only `sum` holds (a
    // Bignum, a Rational, a String or Array from `sum("")` / `sum([])`)
    // while `+` runs Ruby: it is kept on the temp stack, replaced
    // whenever it changes, or a collection there frees it.
    vm.with_temp_scope(|vm| {
        let root = vm.temp_len();
        vm.temp_push(init);
        let keep = |vm: &mut Executor, v: Value| {
            vm.temp_clear(root);
            vm.temp_push(v);
        };
        let mut i = 0;
        let mut v = init;
        if init_is_float || is_integer(init) || is_rational(init) {
            // The exact phase. The Integers go to `v` (on top of an
            // Integer or Rational initial value) and the Rationals to
            // `r`, as CRuby keeps them apart.
            if init_is_float {
                v = Value::i32(0);
            }
            let mut ints = Value::i32(0);
            let mut r: Option<Value> = None;
            let mut stopped = None;
            while i < self_val.as_array().len() {
                let e = self_val.as_array()[i];
                if is_integer(e) {
                    ints = add(vm, globals, ints, e)?;
                } else if is_rational(e) {
                    r = Some(match r {
                        Some(r) => add(vm, globals, r, e)?,
                        None => e,
                    });
                } else {
                    stopped = Some(e);
                    break;
                }
                // `ints` and `r` are both live across the next `+`.
                vm.temp_clear(root);
                vm.temp_push(v);
                vm.temp_push(ints);
                if let Some(r) = r {
                    vm.temp_push(r);
                }
                i += 1;
            }
            if ints.try_fixnum() != Some(0) {
                v = add(vm, globals, ints, v)?;
                keep(vm, v);
            }
            if let Some(r) = r {
                v = add(vm, globals, r, v)?;
                keep(vm, v);
            }
            let Some(e) = stopped else {
                return if init_is_float {
                    add(vm, globals, init, v)
                } else {
                    Ok(v)
                };
            };
            if init_is_float || e.try_float().is_some() {
                // The compensated phase. A Float initial value is its
                // first term, ahead of the element that ended the exact
                // phase.
                let mut f = super::thread::num2dbl(vm, globals, v)?;
                let mut c = 0.0f64;
                let mut pending = if init_is_float { Some(init) } else { None };
                let mut not_a_number = false;
                loop {
                    let e = match pending.take() {
                        Some(e) => e,
                        None => {
                            if i >= self_val.as_array().len() {
                                break;
                            }
                            let e = self_val.as_array()[i];
                            i += 1;
                            e
                        }
                    };
                    let x = if let Some(x) = e.try_float() {
                        x
                    } else if is_integer(e) || is_rational(e) {
                        super::thread::num2dbl(vm, globals, e)?
                    } else {
                        // Not a number: it is added again below, with `+`.
                        i -= 1;
                        not_a_number = true;
                        break;
                    };
                    if f.is_nan() {
                        continue;
                    }
                    if x.is_nan() {
                        f = x;
                        continue;
                    }
                    if x.is_infinite() {
                        f = if f.is_infinite() && x.is_sign_negative() != f.is_sign_negative() {
                            f64::NAN
                        } else {
                            x
                        };
                        continue;
                    }
                    if f.is_infinite() {
                        continue;
                    }
                    let t = f + x;
                    c += if f.abs() >= x.abs() {
                        (f - t) + x
                    } else {
                        (x - t) + f
                    };
                    f = t;
                }
                if !not_a_number {
                    return Ok(Value::float(f + c));
                }
                v = Value::float(f);
                keep(vm, v);
            }
        }
        while i < self_val.as_array().len() {
            let e = self_val.as_array()[i];
            v = add(vm, globals, v, e)?;
            keep(vm, v);
            i += 1;
        }
        Ok(v)
    })
}

///
/// The `n` of `min(n)` / `max(n)`: `#to_int` conversion and validation,
/// matching CRuby's messages (and `Range#__minmax_n` in builtins/range.rb,
/// the Ruby-side twin of this).
///
fn minmax_n(vm: &mut Executor, globals: &mut Globals, n: Value) -> Result<usize> {
    let n = n.num2long(vm, globals)?;
    if n < 0 {
        // CRuby words this one per class: `Array#min` says "negative size
        // (-1)", `Range#min` "negative array size (or size too big)".
        return Err(MonorubyErr::argumenterr(format!("negative size ({n})")));
    }
    // `rb_nmin_run` keeps a buffer of four times the count, and refuses
    // one it cannot make before it looks at any element (#1956; the
    // Ruby-side twin is `Kernel#__nmin_n`).
    if n > i64::MAX / 4 {
        return Err(MonorubyErr::argumenterr("too big size"));
    }
    if n > i64::MAX / 8 / 4 {
        return Err(MonorubyErr::argumenterr("array size too big"));
    }
    Ok(n as usize)
}

///
/// The `min(n)` / `max(n)` forms: the `n` smallest (ascending) or largest
/// (descending) elements, by CRuby's `rb_nmin_run` (enum.c), so the
/// comparator is called with the same pairs in the same order (#2014).
///
/// The elements are gathered into a buffer of `4 * n`; whenever it fills
/// it is cut down to the `n` best by a quickselect (`nmin_filter`), and
/// the worst of those becomes a limit that later elements are compared
/// against before they are let in. At the end the buffer is filtered once
/// more, sorted (in `ruby_qsort`'s order, `merge_sort`), and reversed for
/// `max`.
///
fn min_max_n(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    blk: Option<BlockHandler>,
    n: Value,
    rev: bool,
) -> Result<Value> {
    let n = minmax_n(vm, globals, n)?;
    if n == 0 {
        return Ok(Value::array_empty());
    }
    let block = match blk {
        Some(bh) => Some(vm.get_block_data(globals, bh)?),
        None => None,
    };
    let recv = self_val.as_array();
    // The buffer can hold the only reference to an element once the
    // comparator has taken it out of the receiver, so it is an Array on
    // the temp stack.
    let mut buf = Array::new_empty();
    vm.with_temp_scope(|vm| {
        vm.temp_push(buf.into());
        let mut cmp = |vm: &mut Executor, globals: &mut Globals, a: Value, b: Value| match &block {
            Some(data) => {
                let res = vm.invoke_block(globals, data, &[a, b])?;
                vm.cmpint(globals, res, a, b)
            }
            None => vm.compare_values(globals, a, b),
        };
        let bufmax = n.saturating_mul(4);
        let mut limit: Option<Value> = None;
        let mut i = 0;
        // The length is read again on every round: the comparator is Ruby
        // code and may change the receiver.
        while i < recv.len() {
            let v = recv[i];
            i += 1;
            if let Some(limit) = limit {
                let mut c = cmp(vm, globals, v, limit)?;
                if rev {
                    c = c.reverse();
                }
                if c != std::cmp::Ordering::Less {
                    continue;
                }
            }
            buf.push(v);
            if buf.len() == bufmax {
                limit = nmin_filter(vm, globals, &mut buf, n, rev, &mut cmp)?;
            }
        }
        nmin_filter(vm, globals, &mut buf, n, rev, &mut cmp)?;
        executor::op::sort_by(&mut buf, |a, b| cmp(vm, globals, a, b))?;
        let mut res: Vec<Value> = buf.to_vec();
        if rev {
            res.reverse();
        }
        Ok(Value::array_from_vec(res))
    })
}

///
/// CRuby's `nmin_filter`: when `buf` holds more than `n` elements,
/// partition it (a quickselect, with the elements equal to each pivot
/// gathered at its side) until the `n` best are in front, cut it to them
/// and answer the last pivot, the limit later elements must beat.
///
fn nmin_filter(
    vm: &mut Executor,
    globals: &mut Globals,
    buf: &mut Array,
    n: usize,
    rev: bool,
    cmp: &mut impl FnMut(&mut Executor, &mut Globals, Value, Value) -> Result<std::cmp::Ordering>,
) -> Result<Option<Value>> {
    if buf.len() <= n {
        return Ok(None);
    }
    let n = n as isize;
    let mut left: isize = 0;
    let mut right: isize = buf.len() as isize - 1;
    let store_index = loop {
        let pivot_index = left + (right - left) / 2;
        let mut num_pivots: isize = 1;
        buf.swap(pivot_index as usize, right as usize);
        let pivot_index = right;
        let mut store_index = left;
        let mut i = left;
        while i <= right - num_pivots {
            let mut c = cmp(vm, globals, buf[i as usize], buf[pivot_index as usize])?;
            if rev {
                c = c.reverse();
            }
            if c == std::cmp::Ordering::Equal {
                buf.swap(i as usize, (right - num_pivots) as usize);
                num_pivots += 1;
                continue;
            }
            if c == std::cmp::Ordering::Less {
                buf.swap(i as usize, store_index as usize);
                store_index += 1;
            }
            i += 1;
        }
        let mut j = store_index;
        let mut i = right;
        while right - num_pivots < i {
            if j <= i {
                buf.swap(j as usize, i as usize);
                j += 1;
            }
            i -= 1;
        }
        if store_index <= n && n <= store_index + num_pivots {
            break store_index;
        }
        if n < store_index {
            right = store_index - 1;
        } else {
            left = store_index + num_pivots;
        }
    };
    let limit = buf[store_index as usize];
    buf.truncate(n as usize);
    Ok(Some(limit))
}

///
/// The `min` / `max` / `minmax` scan over a homogeneous receiver: one pass
/// in Rust, no `compare_values` dispatch per element. `None` when the
/// elements are not of one class with a known `<=>`.
///
/// Ties keep the earliest element, which is what the general path does
/// (it replaces only on a *strict* improvement) and what CRuby does.
///
fn min_max_homogeneous(globals: &Globals, ary: &[Value]) -> Option<(Value, Value)> {
    use executor::op::{HomogeneousOrd, cmp_redefined, homogeneous_ord};
    // Numbers are the shape `min`/`max` actually meet, and for those the
    // key *is* the ordering — so instead of classifying the receiver in one
    // pass and scanning it in another, extract and compare in a single
    // fused pass that gives up at the first element of another class. The
    // first element says which key to try, so nothing is wasted on an
    // array that has neither shape.
    if ary[0].is_fixnum() && !cmp_redefined(globals, INTEGER_CLASS) {
        if let Some(res) = min_max_by_key(ary, |v| v.try_fixnum()) {
            return Some(res);
        }
    }
    // A `NaN` key is left out, which drops the whole array to the general
    // path — CRuby raises on the comparison rather than ordering around it.
    if ary[0].try_float().is_some() && !cmp_redefined(globals, FLOAT_CLASS) {
        if let Some(res) = min_max_by_key(ary, |v| v.try_float().filter(|f| !f.is_nan())) {
            return Some(res);
        }
    }
    // Strings order by a comparison, not by an extractable key, so they
    // keep the classify-then-scan shape.
    match homogeneous_ord(globals, ary)? {
        HomogeneousOrd::String => {
            let (mut min, mut max) = (ary[0], ary[0]);
            // SAFETY of the unwraps: `homogeneous_ord` proved every element
            // is a String.
            let cmp = |a: Value, b: Value| {
                crate::builtins::string::string_byte_then_encoding_cmp(
                    a.is_rstring_inner().unwrap(),
                    b.is_rstring_inner().unwrap(),
                )
            };
            for &v in &ary[1..] {
                if cmp(v, min) == std::cmp::Ordering::Less {
                    min = v;
                } else if cmp(v, max) == std::cmp::Ordering::Greater {
                    max = v;
                }
            }
            Some((min, max))
        }
        // Both key shapes were tried above; reaching here means the
        // redefinition check turned one down.
        HomogeneousOrd::Fixnum | HomogeneousOrd::Float => None,
    }
}

///
/// One pass over a non-empty `ary`, keeping the elements with the smallest
/// and largest key — and, on a tie, the earlier one. `None` as soon as an
/// element has no key, with nothing else read.
///
fn min_max_by_key<K: PartialOrd>(
    ary: &[Value],
    key: impl Fn(Value) -> Option<K>,
) -> Option<(Value, Value)> {
    let (mut min, mut max) = (ary[0], ary[0]);
    let mut min_k = key(min)?;
    let mut max_k = key(max)?;
    for &v in &ary[1..] {
        let k = key(v)?;
        if k < min_k {
            min_k = k;
            min = v;
        } else if k > max_k {
            max_k = k;
            max = v;
        }
    }
    Some((min, max))
}

///
/// ### Array#min
///
/// - min -> object | nil
/// - min {|a, b| ... } -> object | nil
/// - min(n) -> Array
/// - min(n) {|a, b| ... } -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/min.html]
#[monoruby_builtin]
pub(crate) fn min(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    // An explicit `nil` for `n` means "no n" — `[3,1,2].min(nil)` is 1,
    // not a TypeError.
    if let Some(n) = arg0
        && !n.is_nil()
    {
        return min_max_n(vm, globals, lfp.self_val(), lfp.block(), n, false);
    }
    let ary = lfp.self_val().as_array();
    if ary.len() == 0 {
        return Ok(Value::nil());
    }
    if let Some(bh) = lfp.block() {
        let data = vm.get_block_data(globals, bh)?;
        min_max_block(vm, globals, ary, &data, std::cmp::Ordering::Less)
    } else {
        if let Some((min, _)) = min_max_homogeneous(globals, &ary) {
            return Ok(min);
        }
        let newarray = newarray_send(vm, globals);
        min_max_generic(vm, globals, ary, true, newarray)
    }
}

///
/// CRuby's `ary_min_generic` / `ary_max_generic`: the running extreme is
/// the receiver of `<=>` and the element its argument (`vmin <=> v`), so
/// `[1, nil].max` is "comparison of Integer with nil failed" and a
/// user-defined `<=>` sees the operands in array order (#2007). With a
/// block it is the other way round — the element comes first — which is
/// what `min` / `max` above do.
///
///
/// Written on the Array literal itself — `[x, y].min` — CRuby does not
/// call the method at all (`opt_newarray_send`) and compares the other way
/// round, `v <=> vmin`: `newarray` says which form the call site is.
///
fn min_max_generic(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: Array,
    is_min: bool,
    newarray: bool,
) -> Result<Value> {
    let replace_on = if is_min == newarray {
        std::cmp::Ordering::Less
    } else {
        std::cmp::Ordering::Greater
    };
    // The length is read again on every round: `<=>` is Ruby code and may
    // shrink the receiver. For the same reason the running extreme and the
    // element compared with it are kept in temp slots, not only in Rust
    // locals: either may have left the receiver (#2172).
    vm.with_temp_scope(|vm| {
        let best_slot = vm.temp_len();
        vm.temp_push(ary[0]);
        vm.temp_push(Value::nil());
        let mut i = 1;
        while i < ary.len() {
            let v = ary[i];
            vm.temp_set(best_slot + 1, v);
            let best = vm.temp_at(best_slot);
            let ord = if newarray {
                vm.compare_values(globals, v, best)?
            } else {
                vm.compare_values(globals, best, v)?
            };
            if ord == replace_on {
                vm.temp_set(best_slot, v);
            }
            i += 1;
        }
        Ok(vm.temp_at(best_slot))
    })
}

///
/// `min` / `max` with a block (`ary_min` / `ary_max`, `rb_block_given_p`):
/// the element is the block's first argument and the running extreme the
/// second, and the extreme is replaced when the answer orders the element
/// `replace_on` it. The length is read every round and the two values are
/// kept in temp slots, since the block may shrink the receiver (#2172).
///
fn min_max_block(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: Array,
    data: &ProcData,
    replace_on: std::cmp::Ordering,
) -> Result<Value> {
    vm.with_temp_scope(|vm| {
        let best_slot = vm.temp_len();
        vm.temp_push(ary[0]);
        vm.temp_push(Value::nil());
        let mut i = 1;
        while i < ary.len() {
            let v = ary[i];
            vm.temp_set(best_slot + 1, v);
            let best = vm.temp_at(best_slot);
            let block_res = vm.invoke_block(globals, data, &[v, best])?;
            if vm.cmpint(globals, block_res, v, best)? == replace_on {
                vm.temp_set(best_slot, v);
            }
            i += 1;
        }
        Ok(vm.temp_at(best_slot))
    })
}

///
/// Whether the running builtin was entered from a call site of the
/// `[e1, .., en].min` shape (`CallSiteInfo::newarray_recv`). Asked only on
/// the general path of `min` / `max`, once per call.
///
fn newarray_send(vm: &Executor, globals: &Globals) -> bool {
    let cfp = vm.cfp();
    let Some(caller) = cfp.prev() else {
        return false;
    };
    let caller_lfp = caller.lfp();
    if caller_lfp.meta().is_native() {
        return false;
    }
    let store = &globals.store;
    store[caller_lfp.func_id()]
        .is_iseq()
        .and_then(|iseq| super::kernel::call_site_id(store, iseq, cfp))
        .is_some_and(|id| store[id].newarray_recv)
}

///
/// ### Array#max
///
/// - max -> object | nil
/// - max {|a, b| ... } -> object | nil
/// - max(n) -> Array
/// - max(n) {|a, b| ... } -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/max.html]
#[monoruby_builtin]
pub(crate) fn max(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    if let Some(n) = arg0
        && !n.is_nil()
    {
        return min_max_n(vm, globals, lfp.self_val(), lfp.block(), n, true);
    }
    let ary = lfp.self_val().as_array();
    if ary.len() == 0 {
        return Ok(Value::nil());
    }
    if let Some(bh) = lfp.block() {
        let data = vm.get_block_data(globals, bh)?;
        min_max_block(vm, globals, ary, &data, std::cmp::Ordering::Greater)
    } else {
        if let Some((_, max)) = min_max_homogeneous(globals, &ary) {
            return Ok(max);
        }
        let newarray = newarray_send(vm, globals);
        min_max_generic(vm, globals, ary, false, newarray)
    }
}

///
/// ### Array#minmax
///
/// - minmax -> [object, object]
/// - minmax {|a, b| ... } -> [object, object]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/minmax.html]
#[monoruby_builtin]
fn minmax(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    if ary.len() == 0 {
        return Ok(Value::array2(Value::nil(), Value::nil()));
    }
    let Some(bh) = lfp.block() else {
        if let Some((min, max)) = min_max_homogeneous(globals, &ary) {
            return Ok(Value::array2(min, max));
        }
        // CRuby's `rb_ary_minmax` is `[ary.min, ary.max]`: two scans,
        // each with the running extreme as the receiver of `<=>` — the
        // maximum first, the order the reference build evaluates the two
        // arguments in.
        let max = min_max_generic(vm, globals, ary, false, false)?;
        let min = min_max_generic(vm, globals, ary, true, false)?;
        return Ok(Value::array2(min, max));
    };
    // With a block CRuby hands over to `Enumerable#minmax` (`minmax_ii`):
    // the elements are taken two at a time, the pair is ordered with one
    // call of the block, and then the smaller is compared with the
    // minimum and the larger with the maximum — three calls for two
    // elements, where comparing each element with both takes four.
    let data = vm.get_block_data(globals, bh)?;
    let cmp = |vm: &mut Executor, globals: &mut Globals, a: Value, b: Value| {
        let res = vm.invoke_block(globals, &data, &[a, b])?;
        vm.cmpint(globals, res, a, b)
    };
    // The running extremes and the pair being placed live in temp slots
    // (#2172): the block may drop them from the receiver, and nothing
    // else would hold them across the next block call.
    vm.with_temp_scope(|vm| {
        let (min_slot, max_slot, lo_slot, hi_slot) = {
            let base = vm.temp_len();
            for _ in 0..4 {
                vm.temp_push(Value::nil());
            }
            (base, base + 1, base + 2, base + 3)
        };
        let mut first = true;
        let mut i = 0;
        while i < ary.len() {
            let (mut lo, mut hi) = (ary[i], ary[i]);
            if i + 1 < ary.len() {
                let (j, k) = (ary[i], ary[i + 1]);
                vm.temp_set(lo_slot, j);
                vm.temp_set(hi_slot, k);
                (lo, hi) = match cmp(vm, globals, j, k)? {
                    std::cmp::Ordering::Equal => (j, j),
                    std::cmp::Ordering::Less => (j, k),
                    std::cmp::Ordering::Greater => (k, j),
                };
            }
            i += 2;
            if first {
                first = false;
                vm.temp_set(min_slot, lo);
                vm.temp_set(max_slot, hi);
                continue;
            }
            vm.temp_set(lo_slot, lo);
            vm.temp_set(hi_slot, hi);
            let min = vm.temp_at(min_slot);
            if cmp(vm, globals, lo, min)? == std::cmp::Ordering::Less {
                vm.temp_set(min_slot, lo);
            }
            let max = vm.temp_at(max_slot);
            if cmp(vm, globals, hi, max)? == std::cmp::Ordering::Greater {
                vm.temp_set(max_slot, hi);
            }
        }
        Ok(Value::array2(vm.temp_at(min_slot), vm.temp_at(max_slot)))
    })
}

pub(super) fn sort_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    block: Option<BlockHandler>,
    mut ary: Array,
) -> Result<Value> {
    if let Some(bh) = block {
        let data = vm.get_block_data(globals, bh)?;
        let f = |lhs: Value, rhs: Value| -> Result<std::cmp::Ordering> {
            let block_res = vm.invoke_block(globals, &data, &[lhs, rhs])?;
            vm.cmpint(globals, block_res, lhs, rhs)
        };
        executor::op::sort_by(&mut ary, f)?;
    } else {
        vm.sort(globals, &mut ary)?;
    }
    Ok(ary.into())
}

///
/// ### Array#sort!
///
/// - sort! -> self
/// - sort! {|a, b| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/sort.html]
#[monoruby_builtin]
fn sort_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    let mut ary = self_val.as_array();
    if ary.len() < 2 {
        return Ok(self_val);
    }
    // Elements whose order takes no Ruby to find are sorted where they
    // are.
    if lfp.block().is_none() && executor::op::sort_homogeneous(globals, &mut ary) {
        return Ok(self_val);
    }
    // Anything else runs Ruby — the block, or a `<=>` — which is free to
    // change the receiver, or to leave through `break` or an exception.
    // As in CRuby, a copy is sorted and becomes the receiver's elements
    // once it is: until then the receiver is as the program left it, and
    // nothing the program does to it reaches the buffer being sorted
    // (#2705).
    let tmp = Array::new_from_vec(ary.to_vec());
    vm.with_temp_scope(|vm| {
        vm.temp_push(tmp.into());
        sort_inner(vm, globals, lfp.block(), tmp)?;
        // Ruby may have frozen it, too.
        let mut ary = self_val.as_array_mut(&globals.store)?;
        if ary.len() == tmp.len() {
            ary.copy_from_slice(&tmp);
        } else {
            ary.truncate(0);
            ary.extend_from_slice(&tmp);
        }
        Ok(self_val)
    })
}

///
/// ### Array#sort
///
/// - sort -> Array
/// - sort {|a, b| ... } -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/sort.html]
#[monoruby_builtin]
fn sort(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `ary` is a freshly-allocated Array that is not yet referenced from
    // any GC root. Push it onto the temp_stack inside a scope so that the
    // RValue (and so every element being sorted) survives any GC
    // triggered from the comparator block, and is automatically dropped
    // when this builtin returns or unwinds.
    let ary = Array::new_from_vec(lfp.self_val().as_array().to_vec());
    vm.with_temp_scope(|vm| {
        vm.temp_push(ary.into());
        sort_inner(vm, globals, lfp.block(), ary)
    })
}

///
/// `Array#__sort_by_keys(keys, vals)` (internal): the second half of
/// `sort_by`, whose first half is a loop in builtins/array.rb that the
/// JIT compiles the block into. *vals* are the elements the block was
/// given and *keys* what it answered, in step; *vals* comes back ordered
/// by the keys.
///
#[monoruby_builtin]
fn sort_by_keys(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    keys: Value,
    vals: Value,
) -> Result<Value> {
    sort_vals_by_keys(vm, globals, keys, vals, vals)?;
    Ok(vals)
}

///
/// `Array#__sort_by_keys!(keys, vals)` (internal): as `__sort_by_keys`,
/// for `sort_by!`: the receiver's elements become the ordered ones.
/// With `nil` for *keys*, *vals* is in order already.
///
#[monoruby_builtin]
fn sort_by_keys_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    keys: Value,
    vals: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if keys.is_nil() {
        // What a subclass's `sort_by` answered: `rb_ary_replace`, which
        // asks anything but an Array for `to_ary`.
        let sorted = vals.coerce_to_array(vm, globals)?.to_vec();
        let mut ary = self_val.as_array_mut(&globals.store)?;
        ary.truncate(0);
        ary.extend_from_slice(&sorted);
    } else {
        sort_vals_by_keys(vm, globals, keys, vals, self_val)?;
    }
    Ok(self_val)
}

/// Up to this many elements `sort_by` orders on the stack.
const SORT_BY_SMALL: usize = 16;

/// Make *dst*'s elements those of *vals* in the order of *keys* (two
/// Arrays of one length, which only builtins/array.rb holds). *dst* is
/// *vals* itself or the receiver of `sort_by!`, which the block, or a
/// `<=>` of its values, may have frozen.
fn sort_vals_by_keys(
    vm: &mut Executor,
    globals: &mut Globals,
    keys_ary: Value,
    vals_ary: Value,
    dst: Value,
) -> Result<()> {
    // `send` reaches a private method too.
    let (Some(key_ary), Some(val_ary)) = (keys_ary.try_array_ty(), vals_ary.try_array_ty()) else {
        return Err(MonorubyErr::typeerr("__sort_by_keys: Array expected"));
    };
    let (keys, vals): (&[Value], &[Value]) = (&key_ary, &val_ary);
    let n = keys.len();
    // A few Integer keys, the common case by far: an insertion sort of
    // the pairs, with nothing allocated. It leaves equal keys in the
    // order they came in, which is what CRuby's sort does at this
    // length (`uniform_intro_sort`, whose insertion sort this is).
    if n <= SORT_BY_SMALL
        && vals.len() == n
        && keys.iter().all(|k| k.is_fixnum())
        && !crate::executor::op::cmp_redefined(globals, INTEGER_CLASS)
    {
        let mut pairs = [(0i64, Value::nil()); SORT_BY_SMALL];
        for i in 0..n {
            let x = (keys[i].try_fixnum().unwrap(), vals[i]);
            let mut j = i;
            while j > 0 && pairs[j - 1].0 > x.0 {
                pairs[j] = pairs[j - 1];
                j -= 1;
            }
            pairs[j] = x;
        }
        let mut dst = dst.as_array_mut(&globals.store)?;
        if dst.len() == n {
            for (d, p) in dst.iter_mut().zip(&pairs) {
                *d = p.1;
            }
        } else {
            dst.truncate(0);
            for p in &pairs[..n] {
                dst.push(p.1);
            }
        }
        return Ok(());
    }
    // Keys of one ordered class — the usual `sort_by { |x| x.foo }` —
    // order without running Ruby, and by the sort CRuby has for them:
    // the elements with equal keys come out in its order (#2747).
    if vals.len() == n {
        use crate::executor::op::{NumKey, SortByKeys};
        use std::convert::Infallible;
        if n < 2 {
            let one = vals.first().map(|v| ((), *v));
            return store_sorted_pairs(globals, dst, one.as_slice());
        }
        // The `unwrap`s: `sort_by_key_kind` found every key to be of
        // the kind.
        match crate::executor::op::sort_by_key_kind(globals, keys) {
            Some(SortByKeys::Fixnum) => {
                let mut pairs: Vec<(i64, Value)> = std::iter::zip(keys, vals)
                    .map(|(k, v)| (k.try_fixnum().unwrap(), *v))
                    .collect();
                if !reverse_descending(&mut pairs) {
                    let Ok(()) = crate::executor::op::uniform_intro_sort(&mut pairs, |a, b| {
                        Ok::<_, Infallible>(a.cmp(&b))
                    });
                }
                return store_sorted_pairs(globals, dst, &pairs);
            }
            Some(SortByKeys::Float) => {
                let mut pairs: Vec<(f64, Value)> = std::iter::zip(keys, vals)
                    .map(|(k, v)| (k.try_float().unwrap(), *v))
                    .collect();
                if !reverse_descending(&mut pairs) {
                    let Ok(()) = crate::executor::op::uniform_intro_sort(&mut pairs, |a, b| {
                        Ok::<_, Infallible>(a.partial_cmp(&b).expect("no NaN among the keys"))
                    });
                }
                return store_sorted_pairs(globals, dst, &pairs);
            }
            Some(SortByKeys::Numeric) => {
                let mut pairs: Vec<(NumKey, Value)> = std::iter::zip(keys, vals)
                    .map(|(k, v)| (NumKey::new(*k).unwrap(), *v))
                    .collect();
                let store = &globals.store;
                crate::executor::op::uniform_intro_sort(&mut pairs, |a, b| a.cmp(b, store))?;
                return store_sorted_pairs(globals, dst, &pairs);
            }
            Some(SortByKeys::String) => {
                let mut pairs: Vec<(&RStringInner, Value)> = std::iter::zip(keys, vals)
                    .map(|(k, v)| (k.is_rstring_inner().unwrap(), *v))
                    .collect();
                pairs.sort_by(|a, b| string::string_byte_then_encoding_cmp(a.0, b.0));
                return store_sorted_pairs(globals, dst, &pairs);
            }
            None => {}
        }
    }
    let mut indices: Vec<usize> = (0..n).collect();
    {
        // Their `<=>` is Ruby, which must not be able to take the keys
        // away from under the sort: it works on a copy that the temp
        // stack keeps alive.
        vm.with_temp_scope(|vm| {
            let base = vm.temp_len();
            for k in keys {
                vm.temp_push(*k);
            }
            let keys: Vec<Value> = (0..n).map(|i| vm.temp_at(base + i)).collect();
            sort_indices_by_keys(vm, globals, &keys, &mut indices)
        })?;
    }
    // Read again, Ruby having run: an index is out of range only if a
    // `<=>` got hold of *vals*.
    let val_ary = vals_ary.as_array();
    let vals: &[Value] = &val_ary;
    let sorted: Vec<Value> = indices
        .into_iter()
        .filter_map(|i| vals.get(i).copied())
        .collect();
    let mut dst = dst.as_array_mut(&globals.store)?;
    dst.truncate(0);
    dst.extend_from_slice(&sorted);
    Ok(())
}

/// Reverse *pairs* when their keys are in strictly descending order, and
/// say whether they were. No two keys are equal then, so there is one
/// answer, and CRuby's quicksort need not be followed to it: what
/// `sort_by { |x| -x.foo }` meets on elements already ordered by `foo`.
fn reverse_descending<K: PartialOrd>(pairs: &mut [(K, Value)]) -> bool {
    let descending = pairs.windows(2).all(|w| w[0].0 > w[1].0);
    if descending {
        pairs.reverse();
    }
    descending
}

/// Make *dst*'s elements the second halves of *pairs*, in their order.
fn store_sorted_pairs<K>(globals: &Globals, dst: Value, pairs: &[(K, Value)]) -> Result<()> {
    let mut dst = dst.as_array_mut(&globals.store)?;
    if dst.len() == pairs.len() {
        for (d, p) in dst.iter_mut().zip(pairs) {
            *d = p.1;
        }
    } else {
        dst.truncate(0);
        for p in pairs {
            dst.push(p.1);
        }
    }
    Ok(())
}

/// The general case of `sort_by`: order `indices` by the keys they index,
/// each pair compared as `keys[left] <=> keys[right]` — CRuby's
/// `sort_by_cmp`, which is why `[1, nil].sort_by { _1 }` reports
/// "comparison of Integer with nil failed". The keys are rooted by the
/// caller.
fn sort_indices_by_keys(
    vm: &mut Executor,
    globals: &mut Globals,
    keys: &[Value],
    indices: &mut [usize],
) -> Result<()> {
    executor::op::sort_by(indices, |a, b| {
        Executor::compare_values(vm, globals, keys[a], keys[b])
    })
}

/// Build an `Enumerator` for an `Array` iterator that has the same size
/// as the receiver: every method here yields exactly `self.length`
/// elements (`each`, `select`, `reject`, `sort_by`, …), so we attach
/// that as the size hint so `enum.size` returns the right value
/// without running the iteration. Mirrors the size proc CRuby ships
/// with each builtin's no-block branch.
fn array_enumerator(
    vm: &mut Executor,
    globals: &Globals,
    self_val: Value,
    method: IdentId,
    pc: BytecodePtr,
) -> Result<Value> {
    // The Enumerator records the name the *call site* used, so
    // `[1, 2].select` reads `…:select` rather than `…:filter` (CRuby's
    // `rb_frame_this_func()`). `method` is the definition name, and the
    // fallback wherever the call site cannot be trusted to name it.
    let method = super::kernel::invoked_name(vm, globals, self_val, method);
    let size = Value::integer(self_val.as_array().len() as i64);
    vm.generate_enumerator_with_size(method, self_val, vec![], pc, Some(size))
}

///
/// `Array#__any_truthy?` (internal): `any?` without a block or a pattern.
///
#[monoruby_builtin]
fn any_truthy(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(
        lfp.self_val().as_array().iter().any(|v| v.as_bool()),
    ))
}

///
/// `Array#__all_truthy?` (internal): `all?` without a block or a pattern.
///
#[monoruby_builtin]
fn all_truthy(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(
        lfp.self_val().as_array().iter().all(|v| v.as_bool()),
    ))
}

///
/// Match value `v` against `pattern` for `Array#grep`. For Regexp patterns,
/// uses `match?` semantics (`RegexpInner::match_pred`) so `$~` /
/// `Regexp.last_match` are NOT modified (matches CRuby's grep). For other
/// patterns, falls back to `===` via `cmp_teq_values_bool`.
fn grep_match(
    vm: &mut Executor,
    globals: &mut Globals,
    pattern: Value,
    v: Value,
) -> Result<bool> {
    if pattern.is_regex().is_some() {
        // `grep_regexp_i`: an element that is neither a Symbol nor
        // convertible to a String is no match; the rest are matched as
        // `Regexp#match?` matches them, in their own encoding (#2142).
        let converted = if v.try_symbol().is_some() || v.is_rstring().is_some() {
            Some(v)
        } else {
            crate::coerce::check_funcall(vm, globals, v, IdentId::get_id("to_str"))?
                .filter(|conv| conv.is_rstring().is_some())
        };
        match converted {
            Some(subject) => super::regexp::reg_match_p(vm, globals, pattern, subject, None),
            None => Ok(false),
        }
    } else {
        cmp_teq_values_bool(vm, globals, pattern, v)
    }
}

/// `Array#__each_basic?` (monoruby intrinsic): whether the receiver's
/// `each` is the builtin one — what the Ruby methods of
/// builtins/array.rb that are Enumerable's in CRuby test before they
/// walk the storage (#2219).
#[monoruby_builtin]
fn each_basic(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(
        globals.store.array_each_is_basic(lfp.self_val().class()),
    ))
}

/// For a method Array takes from Enumerable in CRuby (`inject`,
/// `group_by`, ...), which walks the elements with `each`: when the
/// receiver's `each` is not the builtin one (an Array subclass that
/// overrides it), run Enumerable's method instead of the storage walk
/// (#2219); `None` while `each` is the builtin one. `args` are the
/// method's argument slots, the ones given (up to the first missing
/// one) passed on, with the block `bh`.
#[inline(always)]
fn enumerable_unless_basic_each(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    args: &[Option<Value>],
    bh: Option<BlockHandler>,
    name: &str,
) -> Result<Option<Value>> {
    if globals.store.array_each_is_basic(self_val.class()) {
        return Ok(None);
    }
    enumerable_with_each(vm, globals, self_val, args, bh, name)
}

#[cold]
#[inline(never)]
fn enumerable_with_each(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    args: &[Option<Value>],
    bh: Option<BlockHandler>,
    name: &str,
) -> Result<Option<Value>> {
    let name = IdentId::get_id(name);
    let Some(fid) = globals
        .store
        .get_module(ARRAY_CLASS)
        .superclass()
        .and_then(|m| globals.store.search_method_by_class_id(m.id(), name))
        .and_then(|e| e.func_id())
    else {
        return Ok(None);
    };
    let args: Vec<_> = args.iter().map_while(|v| *v).collect();
    vm.invoke_func_inner(globals, fid, self_val, &args, bh, None)
        .map(Some)
}

///
/// #### Enumerable#grep
///
/// - grep(pattern) -> [object]
/// - grep(pattern) {|item| ... } -> [object]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerable/i/grep.html]
#[monoruby_builtin]
fn grep(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    pattern: Value,
) -> Result<Value> {
    if let Some(res) = enumerable_unless_basic_each(
        vm,
        globals,
        lfp.self_val(),
        &[Some(pattern)],
        lfp.block(),
        "grep",
    )? {
        return Ok(res);
    }
    let self_val = lfp.self_val();
    if let Some(bh) = lfp.block() {
        return vm.with_temp_scope(|vm| {
            let bh = vm.get_block_data(globals, bh)?;
            // Block return values accumulate into a GC-rooted Array on the
            // temp_stack so they survive subsequent invoke_block / cmp_teq calls.
            vm.temp_array_new(Some(self_val.as_array().len()));
            let mut i = 0;
            while i < self_val.as_array().len() {
                let v = self_val.as_array()[i];
                // With a block, use `===` so `$~` is set for the block to read.
                if cmp_teq_values_bool(vm, globals, pattern, v)? {
                    let mapped = vm.invoke_block(globals, &bh, &[v])?;
                    vm.temp_array_push(mapped);
                }
                i += 1;
            }
            Ok(vm.temp_pop())
        });
    }
    // The matches go into a rooted Array: `pattern === elem` and `#to_str`
    // run Ruby that may replace the receiver's elements (#2172).
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        let mut i = 0;
        while i < self_val.as_array().len() {
            let v = self_val.as_array()[i];
            if grep_match(vm, globals, pattern, v)? {
                vm.temp_array_push(v);
            }
            i += 1;
        }
        Ok(vm.temp_pop())
    })
}

///
/// #### Array#include?
///
/// - include?(val) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/include=3f.html]
#[monoruby_builtin]
fn include_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let mut search = executor::op::EqSearch::new(globals, arg0);
    let mut i = 0;
    // The length is re-read every step: an element's `==` runs Ruby, which
    // may resize the receiver.
    while i < self_val.as_array().len() {
        let elem = self_val.as_array()[i];
        if vm.rb_equal_search(globals, &mut search, elem)? {
            return Ok(Value::bool(true));
        };
        i += 1;
    }
    Ok(Value::bool(false))
}

///
/// #### Array#reverse
///
/// - reverse -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/reverse.html]
#[monoruby_builtin]
fn reverse(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    let iter = ary.iter().rev().cloned();
    Ok(Value::array_from_iter(iter))
}

///
/// #### Array#reverse!
///
/// - reverse! -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/reverse.html]
#[monoruby_builtin]
fn reverse_(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    ary.reverse();
    Ok(ary.into())
}

///
/// #### Array#reverse!
///
/// - reverse! -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/reverse.html]
#[monoruby_builtin]
fn transpose(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let alen = self_val.as_array().len();
    if alen == 0 {
        return Ok(Value::array_empty());
    }
    // Coerce every row once, up front. CRuby calls #to_ary exactly once
    // per element; doing it inside the inner loop would invoke the mock
    // (or user-defined `to_ary`) `len * n` times. A row `#to_ary` made is
    // held by nothing else while the next one's `#to_ary` runs, so the
    // rows go into a rooted Array; and the receiver is read by index, as
    // CRuby's `rb_ary_elt` reads it (nil past the end), since a `#to_ary`
    // may resize it.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(alen);
        let rows_idx = vm.temp_len() - 1;
        for i in 0..alen {
            let v = self_val.as_array().get(i).copied().unwrap_or_default();
            let row = coerce_to_array_for_transpose(vm, globals, v)?;
            vm.temp_at(rows_idx).as_array().push(row.into());
        }
        let rows = vm.temp_at(rows_idx).as_array();
        let len = rows[0].as_array().len();
        let mut trans = Array::new_empty();
        for i in 0..len {
            let mut temp = Array::new_empty();
            for row in rows.iter() {
                let row = row.as_array();
                if row.len() != len {
                    return Err(MonorubyErr::indexerr("Element size differs."));
                }
                temp.push(row[i]);
            }
            trans.push(temp.into());
        }
        Ok(trans.into())
    })
}

fn coerce_to_array_for_transpose(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
) -> Result<Array> {
    if let Some(ary) = val.try_array_ty() {
        return Ok(ary);
    }
    // Try to_ary
    if let Some(ret) = crate::coerce::check_funcall(vm, globals, val, IdentId::TO_ARY)? {
        if let Some(ary) = ret.try_array_ty() {
            return Ok(ary);
        }
    }
    Err(MonorubyErr::typeerr(format!(
        "no implicit conversion of {} into Array",
        val.builtin_class_name(globals)
    )))
}

///
/// ### Array#rotate!
///
/// - rotate!(cnt = 1) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/rotate=21.html]
#[monoruby_builtin]
fn rotate_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    let i = if let Some(arg0) = arg0_ {
        arg0.num2long(vm, globals)?
    } else {
        1
    };
    let mut ary = lfp.self_val().as_array();
    let ary_len = ary.len() as i64;
    if ary_len == 0 {
    } else if i > 0 {
        ary.rotate_left(wrap_rotate_count(i, ary_len));
    } else {
        // `-i` can overflow for `i == i64::MIN`; wrap first, then negate the
        // (in-range) remainder.
        ary.rotate_right(wrap_rotate_count(i, ary_len));
    };
    Ok(lfp.self_val())
}

///
/// `|cnt| % ary_len` for a rotation count, skipping the division when `cnt`
/// is already in range.
///
/// A hardware `div` costs tens of cycles and dominated `Array#rotate!` in
/// profiles, yet the overwhelmingly common rotation is by less than the
/// array's own length (`ary.rotate!(8)` on a 16-element array), where the
/// remainder is `|cnt|` itself.
///
fn wrap_rotate_count(cnt: i64, ary_len: i64) -> usize {
    debug_assert!(ary_len > 0);
    if cnt >= 0 {
        if cnt < ary_len { cnt } else { cnt % ary_len }
    } else {
        // `cnt % ary_len` is `-(|cnt| % ary_len)` in Rust (truncating), so
        // negating the remainder gives `|cnt| % ary_len` without ever
        // evaluating `-cnt` (which overflows at `i64::MIN`).
        if cnt > -ary_len { -cnt } else { -(cnt % ary_len) }
    }
    .try_into()
    .expect("wrapped rotation count is in 0..ary_len")
}

///
/// ### Array#rotate
///
/// - rotate(cnt = 1) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/rotate.html]
#[monoruby_builtin]
fn rotate(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let i = if let Some(arg0) = arg0_ {
        arg0.num2long(vm, globals)?
    } else {
        1
    };
    let mut ary: Array = Array::new_from_vec(lfp.self_val().as_array().to_vec());
    let ary_len = ary.len() as i64;
    if ary_len == 0 {
    } else if i > 0 {
        ary.rotate_left(wrap_rotate_count(i, ary_len));
    } else {
        ary.rotate_right(wrap_rotate_count(i, ary_len));
    };
    Ok(ary.into())
}

///
/// ### Array#product
///
/// - product(*lists) -> Array
/// - product(*lists) { |e| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/product.html]
#[monoruby_builtin]
fn product(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    // `#to_ary` may hand back fresh Arrays that only this Rust Vec (and
    // later the lazy iterator) reference; root each across the remaining
    // coercions and the block calls below.
    vm.with_temp_scope(|vm| {
        let mut lists = vec![];
        for rhs in rest.into_iter() {
            let list = rhs.coerce_to_array(vm, globals)?;
            vm.temp_push(list.into());
            lists.push(list);
        }
        if let Some(bh) = lfp.block() {
            // Each combination goes to the block, so the count has no
            // limit.
            let iter = product_inner(lhs, lists);
            vm.invoke_block_iter1(globals, bh, iter)?;
            return Ok(lfp.self_val());
        }
        // `rb_ary_product` without a block builds the result, so it
        // computes the length first: one that overflows a `long` is a
        // RangeError, one past the Array size limit an ArgumentError
        // (`rb_ary_new2`), and one the allocator refuses a NoMemoryError
        // — the result's own buffer, or the combinations, which are all
        // created before the next collection can run.
        // An empty list ends the count there, as in CRuby.
        let mut total: usize = lhs.len();
        for l in &lists {
            if l.len() == 0 {
                total = 0;
                break;
            }
            total = total
                .checked_mul(l.len())
                .filter(|total| *total <= i64::MAX as usize)
                .ok_or_else(|| MonorubyErr::rangeerr("too big to product"))?;
        }
        if total > ARY_MAX_SIZE {
            return Err(MonorubyErr::argumenterr("array size too big"));
        }
        if total > ARY_CAPA_PROBE
            && !(crate::builtins::kernel::array_capa_available(total)
                && crate::alloc::ALLOC.with(|alloc| alloc.borrow().has_room_for(total)))
        {
            return Err(MonorubyErr::nomemoryerr());
        }
        Ok(Value::array_from_iter(product_inner(lhs, lists)))
    })
}

fn product_inner(lhs: Array, rhs: Vec<Array>) -> impl Iterator<Item = Value> {
    let mut arrays: Vec<Array> = Vec::with_capacity(rhs.len() + 1);
    arrays.push(lhs);
    arrays.extend(rhs);

    let dims: Vec<usize> = arrays.iter().map(|a| a.len()).collect();
    let n = arrays.len();
    let total: usize = if dims.iter().any(|&d| d == 0) {
        0
    } else {
        dims.iter().product()
    };

    (0..total).map(move |mut k| {
        let mut v = vec![Value::nil(); n];
        for i in (0..n).rev() {
            let d = dims[i];
            v[i] = arrays[i][k % d];
            k /= d;
        }
        Array::new_from_vec(v).into()
    })
}

///
/// ### Array#union
///
/// - union(*other_arrays) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/union.html]
#[monoruby_builtin]
fn union(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    // `#to_ary` may hand back fresh Arrays referenced only by this Rust
    // Vec; root each across the later coercions and `eql?` dispatches.
    vm.with_temp_scope(|vm| {
        let others = coerce_args_to_arrays(rest, vm, globals)?;
        ary_union_multi(lhs, &others, vm, globals)
    })
}

/// `to_ary` every argument, rooting each result in the current temp
/// scope.
fn coerce_args_to_arrays(
    args: Array,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Vec<Array>> {
    args.iter()
        .map(|v| {
            let a = v.coerce_to_array(vm, globals)?;
            vm.temp_push(a.into());
            Ok(a)
        })
        .collect()
}

///
/// ### Array#difference
///
/// - difference(*other_arrays) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/difference.html]
#[monoruby_builtin]
fn difference(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    vm.with_temp_scope(|vm| {
        let others = coerce_args_to_arrays(rest, vm, globals)?;
        // CRuby (`rb_ary_difference_multi`): an argument is hashed only
        // when both it and the receiver exceed the small-array limit;
        // the rest are scanned with `eql?`.
        let mut sets = Vec::with_capacity(others.len());
        for other in &others {
            sets.push(
                if lhs.len() > SMALL_ARRAY_LEN && other.len() > SMALL_ARRAY_LEN {
                    Some(ary_make_set(*other, vm, globals)?)
                } else {
                    None
                },
            );
        }
        let mut res = Array::new_empty();
        vm.temp_push(res.into());
        let mut i = 0;
        'outer: while i < lhs.len() {
            let elt = lhs[i];
            i += 1;
            for (other, set) in others.iter().zip(&sets) {
                let found = match set {
                    Some(set) => set.contains(&elt, vm, globals)?,
                    None => ary_includes_by_eql(*other, elt, vm, globals)?,
                };
                if found {
                    continue 'outer;
                }
            }
            res.push(elt);
        }
        Ok(res.into())
    })
}

///
/// ### Array#intersection
///
/// - intersection(*other_arrays) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/intersection.html]
#[monoruby_builtin]
fn intersection(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    // CRuby (`rb_ary_intersection_multi`): a copy of the receiver folded
    // through `&` with each argument (so no argument means no `uniq`).
    let mut res = Array::new_from_vec(lfp.self_val().as_array().to_vec());
    vm.with_temp_scope(|vm| {
        vm.temp_push(res.into());
        for arg in rest.iter() {
            let other = arg.coerce_to_array(vm, globals)?;
            vm.temp_push(other.into());
            res = ary_and(res, other, vm, globals)?;
            vm.temp_push(res.into());
        }
        Ok(res.into())
    })
}

///
/// ### Array#intersect?
///
/// - intersect?(other) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/intersect=3f.html]
#[monoruby_builtin]
fn intersect_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_array();
    let rhs_ary = arg0.coerce_to_array(vm, globals)?;
    // A fresh `#to_ary` result is referenced only by this Rust local;
    // root it across the `eql?` dispatches below.
    vm.with_temp_scope(|vm| {
        vm.temp_push(rhs_ary.into());
        for rhs in rhs_ary.iter().cloned() {
            for lhs in lhs.iter().cloned() {
                if lhs.eql(&rhs, vm, globals)? {
                    return Ok(Value::bool(true));
                }
            }
        }
        Ok(Value::bool(false))
    })
}

///
/// ### Array#uniq
///
/// - uniq -> Array
/// - uniq! -> self | nil
/// - uniq {|item| ... } -> Array
/// - uniq! {|item| ... } -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/uniq.html]
#[monoruby_builtin]
fn uniq(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    // `rb_ary_uniq`: nothing to compare with, so neither `#hash` nor the
    // block is called.
    if self_val.as_array().len() <= 1 {
        return Ok(Value::array_from_vec(self_val.as_array().to_vec()));
    }
    vm.with_temp_scope(|vm| Ok(ary_uniq_values(vm, globals, self_val, lfp.block())?.into()))
}

#[monoruby_builtin]
fn uniq_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    if self_val.as_array().len() <= 1 {
        return Ok(Value::nil());
    }
    vm.with_temp_scope(|vm| {
        let res = ary_uniq_values(vm, globals, self_val, lfp.block())?;
        // `rb_ary_uniq_bang`: the receiver as it is *now* decides — a
        // key's method or the block may have resized or frozen it.
        if self_val.as_array().len() == res.len() {
            return Ok(Value::nil());
        }
        self_val.ensure_not_frozen(&globals.store)?;
        self_val.as_array().replace(res.to_vec());
        Ok(self_val)
    })
}

///
/// ### Array#slice!
///
/// - slice!(nth) -> object | nil
/// - slice!(start, len) -> Array | nil
/// - [NOT SUPPORTED]slice!(range) -> Array | nil        
///
/// https://docs.ruby-lang.org/ja/latest/method/Array/i/slice=21.html
#[monoruby_builtin]
fn slice_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let ary = lfp.self_val().as_array_mut(&globals.store)?;
    if let Some(arg1) = arg1_ {
        let start = match ary.get_array_index(arg0.num2long(vm, globals)?) {
            Some(i) => i,
            None => return Ok(Value::nil()),
        };
        let len = arg1.num2long(vm, globals)?;
        if len < 0 {
            return Ok(Value::nil());
        };
        let len = len as usize;
        Ok(slice_inner(ary, start, len))
    } else if let Some(range) = arg0.is_range() {
        // nil begin means 0 (beginless range)
        let start = if range.start().is_nil() {
            0
        } else {
            match ary.get_array_index(range.start().num2long(vm, globals)?) {
                Some(i) => i,
                None => return Ok(Value::nil()),
            }
        };
        // nil end means array length (endless range)
        let end = if range.end().is_nil() {
            ary.len().saturating_sub(1)
        } else {
            match ary.get_array_index(range.end().num2long(vm, globals)?) {
                Some(i) => i,
                None => return Ok(Value::array_empty()),
            }
        };
        if end < start {
            return Ok(Value::array_empty());
        }
        let len = if range.end().is_nil() {
            ary.len() - start
        } else {
            end - start + if range.exclude_end() { 0 } else { 1 }
        };
        Ok(slice_inner(ary, start, len))
    } else {
        let index = arg0.num2long(vm, globals)?;
        let index = match ary.get_array_index(index) {
            Some(i) if i < ary.len() => i,
            _ => return Ok(Value::nil()),
        };
        let mut ary = ary;
        let val = ary.remove(index);
        Ok(val)
    }
}

fn slice_inner(mut aref: Array, start: usize, len: usize) -> Value {
    let ary_len = aref.len();
    if ary_len < start {
        return Value::nil();
    }
    if ary_len <= start || len == 0 {
        return Value::array_empty();
    }
    let end = if ary_len < start + len {
        ary_len
    } else {
        start + len
    };
    let iter = aref.drain(start..end);
    Value::array_from_iter(iter)
}

///
/// ### Array#pack
///
/// - pack(template) -> String
/// - [NOT SUPPORTED] pack(template, buffer: String.new) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/pack.html]
#[monoruby_builtin]
fn pack(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    #[kw] buffer: Option<Value>,
) -> Result<Value> {
    let template = arg0.coerce_to_rstring(vm, globals)?;
    let template = template.to_str()?;
    let ary = lfp.self_val().as_array();
    // `pack` roots the `'p'` / `'P'` targets on the temp stack as it
    // collects them; the scope rolls them back, including on error.
    vm.with_temp_scope(|vm| rvalue::pack(vm, globals, &ary, &template, buffer))
}

/// Interpret the value `to_ary` (or `method_missing(:to_ary)`) produced.
fn to_ary_result(v: &Value, result: Value, globals: &mut Globals) -> Result<Option<Array>> {
    if let Some(ary) = result.try_array_ty() {
        return Ok(Some(ary));
    }
    if result.is_nil() {
        return Ok(None);
    }
    Err(MonorubyErr::cant_convert_error_ary(globals, *v, result))
}

/// The element-to-array probe of `Array#flatten`: CRuby's
/// `rb_check_funcall` for `to_ary`, then the usual reading of what it
/// answered (an Array converts, nil does not, anything else is a
/// TypeError).
fn try_convert_to_array(
    v: &Value,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Option<Array>> {
    if let Some(ary) = v.try_array_ty() {
        return Ok(Some(ary));
    }
    match crate::value::coerce::check_funcall(vm, globals, *v, IdentId::TO_ARY)? {
        Some(result) => to_ary_result(v, result, globals),
        None => Ok(None),
    }
}

/// An Array `flatten` has stepped out of into one of its elements.
#[derive(Clone, Copy)]
struct FlattenOuter {
    /// Its id, for "tried to flatten recursive array".
    id: u64,
    /// The index to go on from once the inner Array is done.
    resume: usize,
}

/// Past this many levels a `flatten` without a level looks the Arrays
/// it is inside of up in a set (CRuby's `memo`, an identity Hash). Up to
/// here, which is every nesting met in practice, comparing the few ids
/// is cheaper than hashing each; without the set, a walk of n levels
/// would compare n²/2 of them.
const FLATTEN_LINEAR_LEVELS: usize = 8;

/// Flatten `this` onto the temp stack, each element pushed in turn on
/// top of what is there.
///
/// The result is collected there rather than in a Rust `Vec`, and an
/// Array is read by index at every step, as CRuby's `flatten` reads it:
/// the `#to_ary` probes run Ruby, which may resize it or remove from it
/// elements that would then be held only by the result. The Arrays being
/// walked are kept in `roots`, an Array on the temp stack, instead, so that
/// they do not land in the result.
///
/// The walk keeps its own stack (`outer`, next to `roots`) instead of
/// recursing, as CRuby's does: the nesting of the data is not limited
/// by the machine stack (#2865).
///
/// `lv` is how many levels to flatten, `None` for all of them. Only then
/// is a recursive Array an error; with a level, CRuby walks it that many
/// levels deep.
fn flatten_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    this: Array,
    mut roots: Array,
    lv: Option<usize>,
    changed: &mut bool,
) -> Result<()> {
    let all_levels = lv.is_none();
    let levels = lv.unwrap_or(usize::MAX);
    // The Arrays the walk is inside of, the outermost first, less the
    // one it is reading (`ary`). Inline for the usual few levels.
    let mut outer: SmallVec<[FlattenOuter; FLATTEN_LINEAR_LEVELS]> = SmallVec::new();
    // Their ids and `ary`'s, once there are too many to compare.
    let mut inside: Option<HashSet<u64>> = None;
    // `outer.len()`, at hand for the test every element takes.
    let mut depth = 0;
    let mut ary = this;
    let mut i = 0;
    loop {
        while let Some(&v) = ary.get(i) {
            i += 1;
            // At the last level, no flattening occurs — do not call to_ary.
            if depth >= levels {
                vm.temp_push(v);
                continue;
            }
            let Some(inner) = try_convert_to_array(&v, vm, globals)? else {
                vm.temp_push(v);
                continue;
            };
            *changed = true;
            if all_levels {
                let id = inner.id();
                let recursive = match &mut inside {
                    Some(inside) => !inside.insert(id),
                    None => id == ary.id() || outer.iter().any(|outer| outer.id == id),
                };
                if recursive {
                    return Err(MonorubyErr::argumenterr("tried to flatten recursive array"));
                }
                if inside.is_none() && depth == FLATTEN_LINEAR_LEVELS {
                    inside = Some(
                        outer
                            .iter()
                            .map(|outer| outer.id)
                            .chain([ary.id(), id])
                            .collect(),
                    );
                }
            }
            // `inner` may be a fresh Array an element's `#to_ary` made
            // (ActiveRecord's `Relation#to_ary` answers `records.dup`),
            // held only here while its own elements are probed: root it,
            // or a collection there frees it under the walk.
            roots.push(inner.into());
            outer.push(FlattenOuter {
                id: ary.id(),
                resume: i,
            });
            depth += 1;
            ary = inner;
            i = 0;
        }
        let Some(FlattenOuter { resume, .. }) = outer.pop() else {
            return Ok(());
        };
        depth -= 1;
        if let Some(inside) = &mut inside {
            inside.remove(&ary.id());
        }
        roots.pop();
        ary = match roots.last() {
            Some(outer) => outer.as_array(),
            None => this,
        };
        i = resume;
    }
}

/// The level argument of `flatten` / `flatten!`: how many levels to
/// take apart, `None` for all of them (no argument, `nil`, or a
/// negative number). It is an `int` in CRuby (`NUM2INT`).
fn flatten_level(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Option<Value>,
) -> Result<Option<usize>> {
    let Some(arg) = arg else { return Ok(None) };
    if arg.is_nil() {
        return Ok(None);
    }
    let level = arg.num2long(vm, globals)?;
    if level < 0 {
        if level < i32::MIN as i64 {
            return Err(MonorubyErr::rangeerr(format!(
                "integer {level} too small to convert to 'int'"
            )));
        }
        return Ok(None);
    }
    if level > i32::MAX as i64 {
        return Err(MonorubyErr::rangeerr(format!(
            "integer {level} too big to convert to 'int'"
        )));
    }
    Ok(Some(level as usize))
}

///
/// ### Array#flatten
///
/// - flatten(lv = nil) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/flatten.html]
#[monoruby_builtin]
fn flatten(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let ary = lfp.self_val().as_array();
    let lv = flatten_level(vm, globals, arg0_)?;
    let mut changed = false;
    vm.with_temp_scope(|vm| {
        let roots = Value::array_empty();
        vm.temp_push(roots);
        let base = vm.temp_len();
        flatten_inner(vm, globals, ary, roots.as_array(), lv, &mut changed)?;
        Ok(Value::array_from_vec(vm.temp_values_from(base)))
    })
}

///
/// ### Array#flatten!
///
/// - flatten!(lv = nil) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/flatten.html]
#[monoruby_builtin]
fn flatten_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    let lv = flatten_level(vm, globals, arg0_)?;
    let mut changed = false;
    let res = vm.with_temp_scope(|vm| {
        let roots = Value::array_empty();
        vm.temp_push(roots);
        let base = vm.temp_len();
        flatten_inner(vm, globals, ary, roots.as_array(), lv, &mut changed)?;
        Ok(vm.temp_values_from(base))
    })?;
    ary.replace(res);
    Ok(if changed { ary.into() } else { Value::nil() })
}

///
/// ### Array#compact
///
/// - compact -> Array
/// - compact! -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/compact.html]
#[monoruby_builtin]
fn compact(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut ary = Array::new_from_vec(lfp.self_val().as_array().to_vec());
    ary.retain(|v| Ok(!v.is_nil()))?;
    Ok(ary.into())
}

#[monoruby_builtin]
fn compact_(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    Ok(if ary.retain(|v| Ok(!v.is_nil()))?.is_some() {
        lfp.self_val()
    } else {
        Value::nil()
    })
}

/// The generator behind CRuby's `RAND_UPTO` for one `Array#shuffle` /
/// `#sample` call, resolved from the `random:` keyword the way
/// `try_get_rnd` does.
enum Rng {
    /// The seeded global PRNG: no `random:` at all, or `random: Random`
    /// (the class itself is CRuby's default argument, and `try_get_rnd`
    /// maps it to the default generator).
    Global,
    /// A `Random` instance, subclasses included. Its generator is driven
    /// directly rather than through `#rand` — which is what CRuby does
    /// even when a subclass redefines `#rand`, and what keeps `Random`'s
    /// seed-plus-count representation from replaying its MT once per draw.
    ///
    /// Boxed because a `RandomDraw` carries a whole Mersenne Twister
    /// state (`[u32; 624]`). Inline it would set `size_of::<Rng>()` to
    /// ~2.5KB, and `resolve` returns this by value on *every* `shuffle` /
    /// `sample` call — including the overwhelmingly common `Global` one,
    /// which would then memcpy 2.5KB of nothing per call.
    Instance(Box<super::random::RandomDraw>),
    /// Anything else, duck-typed through `#rand`. `nil` lands here too, so
    /// `random: nil` raises NoMethodError as it does in CRuby — it is a
    /// genuine argument, not a stand-in for "not given".
    ///
    /// This is the only variant that can re-enter Ruby, and so the only
    /// one under which the receiver can change length mid-call.
    Duck(Value),
}

impl Rng {
    fn resolve(vm: &mut Executor, globals: &mut Globals, random: Option<Value>) -> Result<Self> {
        let Some(random) = random else {
            return Ok(Rng::Global);
        };
        let random_class = vm.get_qualified_constant(globals, OBJECT_CLASS, &["Random"])?;
        if random.id() == random_class.id() {
            return Ok(Rng::Global);
        }
        if let Some(class) = random_class.is_class()
            && random.is_kind_of(&globals.store, class.id())
        {
            return Ok(Rng::Instance(Box::new(super::random::RandomDraw::new(
                globals, random,
            ))));
        }
        Ok(Rng::Duck(random))
    }

    /// CRuby's `RAND_UPTO(max)`: a uniform integer in `[0, max)`. `max`
    /// must be positive, as it is at every one of CRuby's draw sites.
    fn rand_upto(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        max: usize,
    ) -> Result<usize> {
        debug_assert!(max > 0);
        let limit = max as u64 - 1;
        match self {
            Rng::Global => Ok(globals.random_ulong_limited(limit) as usize),
            Rng::Instance(draw) => Ok(draw.ulong_limited(limit) as usize),
            Rng::Duck(random) => duck_rand_upto(vm, globals, *random, limit as usize),
        }
    }

    /// True for the one variant whose draws run Ruby code.
    fn reenters_ruby(&self) -> bool {
        matches!(self, Rng::Duck(_))
    }

    /// Persist a `Random` instance's advanced word count. Only the
    /// `Instance` variant carries state, and its draws cannot fail, so no
    /// caller has to unwind this on the error path.
    fn finish(self, globals: &mut Globals) -> Result<()> {
        match self {
            Rng::Instance(draw) => draw.finish(globals),
            _ => Ok(()),
        }
    }
}

/// CRuby `rb_random_ulong_limited`'s duck-typed fallback for a
/// non-`Random` `random:` object: `random.rand(max + 1)`, `to_int`-coerced
/// and range-checked against `[0, max]`.
fn duck_rand_upto(
    vm: &mut Executor,
    globals: &mut Globals,
    random: Value,
    max: usize,
) -> Result<usize> {
    // `rb_funcallv_public`: `Kernel#rand` is private, so a receiver that
    // only inherits it (`random: nil`) must raise, not quietly work.
    let v = vm.invoke_method_public(
        globals,
        IdentId::get_id("rand"),
        random,
        &[Value::integer(max as i64 + 1)],
        None,
        None,
    )?;
    let r = v.num2long(vm, globals)?;
    if r < 0 {
        return Err(MonorubyErr::rangeerr(format!(
            "random number too small {r}"
        )));
    }
    if r > max as i64 {
        return Err(MonorubyErr::rangeerr(format!("random number too big {r}")));
    }
    Ok(r as usize)
}

/// Fisher-Yates over `ary` in place — the shared body of `Array#shuffle`
/// and `#shuffle!`. `random` is the `random:` keyword value, absent when
/// the caller did not pass one.
///
/// Draws use CRuby's exact `RAND_UPTO` (`rb_random_ulong_limited`), so an
/// `srand(n)`-seeded shuffle reproduces CRuby's sequence. A duck-typed
/// generator re-enters Ruby and can resize `ary` underneath us; CRuby
/// rejects that with `modified during shuffle`, and so must we before
/// indexing again.
fn shuffle_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    mut ary: Array,
    random: Option<Value>,
) -> Result<()> {
    let mut rng = Rng::resolve(vm, globals, random)?;
    let guard_len = rng.reenters_ruby().then(|| ary.len());
    let mut i = ary.len();
    while i > 1 {
        i -= 1;
        let j = rng.rand_upto(vm, globals, i + 1)?;
        if let Some(len) = guard_len
            && ary.len() != len
        {
            return Err(MonorubyErr::runtimeerr("modified during shuffle"));
        }
        ary.swap(i, j);
    }
    rng.finish(globals)
}

///
/// ### Array#shuffle
///
/// - shuffle -> Array
/// - shuffle(random: Random) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/shuffle.html]
#[monoruby_builtin]
fn shuffle(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[kw] random: Option<Value>,
) -> Result<Value> {
    let ary = Array::new_from_vec(lfp.self_val().as_array().to_vec());
    // Root the fresh copy across the `random:` object's `#rand`
    // dispatches; unlike the receiver it is not reachable from `lfp`.
    vm.with_temp_scope(|vm| {
        vm.temp_push(ary.into());
        shuffle_inner(vm, globals, ary, random)?;
        Ok(ary.into())
    })
}

///
/// ### Array#shuffle!
///
/// - shuffle! -> self
/// - shuffle!(random: Random) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/shuffle=21.html]
#[monoruby_builtin]
fn shuffle_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[kw] random: Option<Value>,
) -> Result<Value> {
    let ary = lfp.self_val().as_array_mut(&globals.store)?;
    shuffle_inner(vm, globals, ary, random)?;
    Ok(lfp.self_val())
}

/// `numberof(idx)` in CRuby's `ary_sample` — the count up to which every
/// index is drawn in advance, and the boundary of its special cases.
const SAMPLE_IDX_MAX: usize = 10;

///
/// ### Array#sample
///
/// - sample(random: Random) -> object | nil
/// - sample(n, random: Random) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/sample.html]
#[monoruby_builtin]
fn sample(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    count: Option<Value>,
    #[kw] random: Option<Value>,
) -> Result<Value> {
    let mut rng = Rng::resolve(vm, globals, random)?;
    let result = sample_inner(vm, globals, &mut rng, lfp.self_val().as_array(), count)?;
    rng.finish(globals)?;
    Ok(result)
}

/// CRuby's `ary_sample` (array.c), reproduced draw for draw.
///
/// The small-`n` cases are not shortcuts: `n` draws of `RAND_UPTO(len - i)`
/// are consumed either way, but each case maps them onto a *different*
/// result than the partial Fisher-Yates in the general branch, so
/// collapsing them into one loop would silently change what `sample(2)`
/// returns for a given seed. The order here is CRuby's, and so is the
/// length re-read after the draws — a duck-typed `#rand` can shrink the
/// receiver while its own indices are being rolled.
fn sample_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    rng: &mut Rng,
    ary: Array,
    count: Option<Value>,
) -> Result<Value> {
    let len = ary.len();

    // No count: one element, and no draw at all for a receiver too short
    // to offer a choice.
    let Some(count) = count else {
        let i = if len < 2 {
            0
        } else {
            rng.rand_upto(vm, globals, len)?
        };
        return Ok(ary.get(i).copied().unwrap_or_default());
    };

    let n = count.num2long(vm, globals)?;
    if n < 0 {
        return Err(MonorubyErr::argumenterr("negative sample number"));
    }
    let mut n = n.min(len as i64) as usize;

    let mut rnds = [0usize; SAMPLE_IDX_MAX];
    if n <= SAMPLE_IDX_MAX {
        for (i, rnd) in rnds.iter_mut().enumerate().take(n) {
            *rnd = rng.rand_upto(vm, globals, len - i)?;
        }
    }
    // Re-read: the draws above may have run Ruby. Indices rolled against
    // the old length are simply void if the receiver shrank past them.
    let shrunk = ary.len() < len;
    let len = ary.len();
    if shrunk && n <= SAMPLE_IDX_MAX && rnds[..n].iter().any(|&r| r >= len) {
        return Ok(Value::array_empty());
    }
    n = n.min(len);

    match n {
        0 => return Ok(Value::array_empty()),
        1 => return Ok(Value::array1(ary[rnds[0]])),
        2 => {
            let i = rnds[0];
            let mut j = rnds[1];
            if j >= i {
                j += 1;
            }
            return Ok(Value::array2(ary[i], ary[j]));
        }
        3 => {
            let i = rnds[0];
            let mut j = rnds[1];
            let mut k = rnds[2];
            // Lift `j` and then `k` over the slots already taken, so that
            // three draws from shrinking ranges become three distinct
            // indices.
            let (lo, hi) = if j >= i {
                j += 1;
                (i, j)
            } else {
                (j, i)
            };
            if k >= lo {
                k += 1;
                if k >= hi {
                    k += 1;
                }
            }
            return Ok(Array::new_from_vec(vec![ary[i], ary[j], ary[k]]).into());
        }
        _ => {}
    }

    // CRuby's threshold for "n is small enough relative to len that
    // copying the whole receiver to shuffle a prefix would be wasteful".
    let memo_threshold = if len < 2560 {
        len / 128
    } else if len < 5120 {
        len / 64
    } else if len < 10240 {
        len / 32
    } else {
        len / 16
    };

    if n <= SAMPLE_IDX_MAX {
        // 4..=10 elements: insert each draw into a sorted list of the
        // indices already taken, lifting it over each one it meets, which
        // turns the draws into distinct indices without touching the
        // receiver.
        let mut idx = [0usize; SAMPLE_IDX_MAX];
        let mut sorted = [0usize; SAMPLE_IDX_MAX];
        sorted[0] = rnds[0];
        idx[0] = rnds[0];
        for i in 1..n {
            let mut k = rnds[i];
            let mut j = 0;
            while j < i && k >= sorted[j] {
                k += 1;
                j += 1;
            }
            sorted.copy_within(j..i, j + 1);
            sorted[j] = k;
            idx[i] = k;
        }
        Ok(Value::array_from_iter(idx[..n].iter().map(|&i| ary[i])))
    } else if n <= memo_threshold / 2 {
        // Still a small slice of a big receiver: run the same partial
        // Fisher-Yates, but over a sparse map of the swaps instead of a
        // full copy. `swaps[x]` is where element `x` has been moved from,
        // so the two branches return identical results.
        let mut swaps: HashMap<usize, usize> = HashMap::default();
        let mut picks = Vec::with_capacity(n);
        let mut max_idx = 0;
        for i in 0..n {
            let r = rng.rand_upto(vm, globals, len - i)? + i;
            picks.push(r);
            max_idx = max_idx.max(r);
        }
        // Same re-read as above, for the same reason.
        let len = ary.len();
        if len <= max_idx {
            n = 0;
        } else {
            n = n.min(len);
        }
        let mut result = Vec::with_capacity(n);
        for (i, &j) in picks.iter().enumerate().take(n) {
            let from_i = swaps.get(&i).copied().unwrap_or(i);
            let from_j = swaps.get(&j).copied().unwrap_or(j);
            swaps.insert(j, from_i);
            result.push(ary[from_j]);
        }
        Ok(Array::new_from_vec(result).into())
    } else {
        // n is a large enough fraction of len that a copy is the cheaper
        // way: partial Fisher-Yates over a dup, truncated to n.
        let mut result = ary.to_vec();
        for i in 0..n {
            let j = rng.rand_upto(vm, globals, len - i)? + i;
            result.swap(i, j);
        }
        result.truncate(n);
        Ok(Array::new_from_vec(result).into())
    }
}

///
/// ### Array#delete
///
/// - delete(val) -> object | nil
/// - delete(val) {...} -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/delete.html]
#[monoruby_builtin]
fn delete(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let recv = lfp.self_val();
    let mut ary = recv.as_array();
    let mut search = executor::op::EqSearch::new(globals, arg0);
    let mut has_match = false;
    for i in 0..ary.len() {
        if vm.rb_equal_search(globals, &mut search, ary[i])? {
            has_match = true;
            break;
        }
    }
    if !has_match {
        return if let Some(bh) = lfp.block() {
            vm.invoke_block_once(globals, bh, &[])
        } else {
            Ok(Value::nil())
        };
    }
    recv.ensure_not_frozen(&globals.store)?;
    let f = |v: &Value| Ok(!vm.rb_equal_search(globals, &mut search, *v)?);
    Ok(ary.retain(f)?.unwrap_or(Value::nil()))
}

///
/// ### Array#delete_at
///
/// - delete_at(pos) -> object | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/delete_at.html]
#[monoruby_builtin]
fn delete_at(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut ary = lfp.self_val().as_array_mut(&globals.store)?;
    let pos = arg0.num2long(vm, globals)?;
    let pos = if pos < 0 {
        let pos = pos + ary.len() as i64;
        if pos < 0 {
            return Ok(Value::nil());
        }
        pos as usize
    } else if pos >= ary.len() as i64 {
        return Ok(Value::nil());
    } else {
        pos as usize
    };
    Ok(ary.remove(pos))
}

///
/// `Array#__index_eq(item)` (internal): the index of the first element
/// equal to `item`, or nil. `Array#find_index` / `#index`
/// (builtins/array.rb) come here when they are given an argument.
///
#[monoruby_builtin]
fn index_eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // `rb_equal(element, argument)` — the *element* is the receiver of
    // `==`, as in CRuby. This used to look `==` up on the argument and
    // call it the other way round, which answers differently for any
    // asymmetric `==`.
    let mut search = executor::op::EqSearch::new(globals, arg0);
    let mut i = 0;
    while i < self_val.as_array().len() {
        let elem = self_val.as_array()[i];
        if vm.rb_equal_search(globals, &mut search, elem)? {
            return Ok(Value::integer(i as i64));
        }
        i += 1;
    }
    Ok(Value::nil())
}

///
/// ### Array#insert
///
/// - insert(nth, *val) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/insert.html]
#[monoruby_builtin]
fn insert(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    #[rest] val: Array,
) -> Result<Value> {
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    if val.len() == 0 {
        return Ok(lfp.self_val());
    }
    let mut ary = lfp.self_val().as_array();
    let nth = arg0.num2long(vm, globals)?;
    let nth = if nth < 0 {
        let nth = nth + ary.len() as i64 + 1;
        if nth < 0 {
            return Err(MonorubyErr::index_too_small(nth, -(ary.len() as i64) - 1));
        }
        nth as usize
    } else {
        nth as usize
    };
    if nth >= ary.len() {
        // `rb_ary_splice`: see `check_array_growth`.
        if nth > ARY_CAPA_PROBE {
            check_array_growth(nth, nth + val.len())?;
        }
        ary.resize(nth, Value::nil());
    }
    if val.len() == 1 {
        ary.insert(nth, val[0]);
    } else {
        ary.insert_many(nth, val.iter().cloned());
    }
    Ok(lfp.self_val())
}

#[cfg(test)]
mod tests;
