use super::*;
#[cfg(target_arch = "x86_64")]
use jitgen::JitContext;
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};
use num::ToPrimitive;
use num::Zero;
use std::mem::transmute;

//
// Kernel module
//

/// Define the `-n` / `-p` loop companions (`Kernel#chomp` / `#chop`),
/// which exist only when the CLI armed the implicit `while gets` wrap.
pub fn define_loop_mode_builtins(globals: &mut Globals) {
    let kernel_class = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Kernel"))
        .unwrap()
        .as_class_id();
    globals.define_builtin(
        kernel_class,
        builtin("chomp", chomp, 0).max(1).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "chop", chop, 0);
}

pub(super) fn init(globals: &mut Globals) -> Module {
    let klass = globals.define_toplevel_module("Kernel");
    let kernel_class = klass.id();
    super::object::init_kernel(globals, kernel_class);
    globals.define_builtin(
        kernel_class,
        builtin("nil?", nil, 0).inline(inline_gen2!(kernel_nil)),
    );
    globals.define_builtin(
        kernel_class,
        builtin("!~", not_match, 1).inline(inline_gen2!(kernel_not_match)),
    );
    globals.define_builtin(
        kernel_class,
        builtin("puts", puts, 0).rest().module_function(),
    );
    globals.define_builtin(kernel_class, builtin("__p_write", p_write, 1).private());
    globals.define_builtin(kernel_class, builtin("__p_flush", p_flush, 0).private());
    globals.define_builtin_module_func(kernel_class, "gets", gets, 0);
    globals.define_builtin(
        kernel_class,
        builtin("print", print, 0).rest().module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("proc", proc, 0)
            .module_function()
            .effect(Effect::CAPTURE),
    );
    globals.define_builtin(
        kernel_class,
        builtin("lambda", lambda, 0)
            .module_function()
            .effect(Effect::CAPTURE),
    );
    let binding_fid = globals.define_builtin(
        kernel_class,
        builtin("binding", binding, 0)
            .module_function()
            .effect(Effect::CAPTURE | Effect::BINDING),
    );
    globals.store.set_kernel_binding_fid(binding_fid);
    globals.define_builtin(
        kernel_class,
        builtin("local_variables", local_variables, 0)
            .module_function()
            .effect(Effect::CAPTURE),
    );
    globals.define_builtin(
        kernel_class,
        builtin("raise", raise, 0)
            .max(3)
            .kw(&["cause"])
            .kw_rest()
            .module_function(),
    );
    // CRuby aliases `fail` to the same `rb_f_raise` callback (variadic).
    // Use the identical signature so `cause:` ends up at the same
    // `lfp.try_arg(3)` slot in the shared trampoline.
    globals.define_builtin(
        kernel_class,
        builtin("fail", raise, 0)
            .max(3)
            .kw(&["cause"])
            .kw_rest()
            .module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("block_given?", block_given, 0)
            .module_function()
            .inline(inline_gen2!(kernel_block_given)),
    );
    globals.define_builtin(
        kernel_class,
        builtin("format", format, 0).rest().module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("sprintf", format, 0).rest().module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("rand", rand, 0).max(1).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "global_variables", global_variables, 0);
    globals.define_builtin(
        kernel_class,
        builtin("trace_var", trace_var, 1).max(2).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("untrace_var", untrace_var, 1)
            .max(2)
            .module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("Integer", kernel_integer, 1)
            .max(2)
            .kw(&["exception"])
            .module_function(),
    );
    // `Float()` itself is Ruby (builtins/kernel.rb): a Float or an
    // Integer argument returns there. Everything else lands here.
    globals.define_builtin(
        kernel_class,
        builtin("__float", kernel_float, 1)
            .kw(&["exception"])
            .module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("Complex", kernel_complex, 1)
            .max(2)
            .kw(&["exception"])
            .module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("Rational", kernel_rational, 1)
            .max(2)
            .kw(&["exception"])
            .module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("Array", kernel_array, 1).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "require", require, 1);
    globals.define_builtin_module_func(kernel_class, "require_relative", require_relative, 1);
    globals.define_builtin(
        kernel_class,
        builtin("load", load_, 1).max(2).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "autoload", autoload, 2);
    globals.define_builtin(
        kernel_class,
        builtin("autoload?", autoload_query, 1)
            .max(2)
            .module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("eval", eval, 1)
            .max(4)
            .module_function()
            .effect(Effect::EVAL),
    );
    globals.define_builtin(
        kernel_class,
        builtin("system", system, 0).rest().module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("exec", exec, 0).rest().module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("spawn", spawn, 0).rest().module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "`", command, 1);
    globals.define_builtin_module_func(kernel_class, "fork", fork, 0);
    globals.define_builtin(
        kernel_class,
        builtin("trap", crate::builtins::process::signal_trap, 1)
            .max(2)
            .module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("sleep", sleep, 0).max(1).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("abort", abort, 0).max(1).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("exit", exit, 0).max(1).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("exit!", exit_bang, 0).max(1).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "at_exit", at_exit, 0);
    // Registry primitives backing `ObjectSpace.define_finalizer` /
    // `undefine_finalizer` (the public methods live in startup.rb, which
    // handles argument validation and the return value).
    globals.define_builtin(
        kernel_class,
        builtin("__register_finalizer", register_finalizer, 2).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__unregister_finalizer", unregister_finalizer, 1).private(),
    );
    // CRuby-style `rb_warn` for Ruby-implemented builtins: prefixes the
    // nearest non-internal Ruby caller's "file:line: " (internal
    // `builtins/` frames are transparent, like CRuby's C frames).
    globals.define_builtin(
        kernel_class,
        builtin("__warn_caller", warn_caller, 1).private(),
    );
    // The implicit conversions of CRuby's C API, for builtins written
    // in Ruby: `rb_to_int`, `StringValue`, `NUM2LONG` and `rb_String`,
    // each through `rb_check_funcall` (so a redefined `respond_to?` is
    // asked and a `method_missing`-backed conversion counts).
    globals.define_builtin(
        kernel_class,
        builtin("__to_int", kernel_to_int, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__to_str", kernel_to_str, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__num2long_slow", kernel_num2long, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__array_capa_check", array_capa_check, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__check_ary", kernel_check_ary, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__check_str", kernel_check_str, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__check_int", kernel_check_int, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__to_hash", kernel_to_hash, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__tally_up", super::hash::tally_up, 2).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__existing_sym", existing_sym, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__keyword_order", keyword_order, 0)
            .rest()
            .private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__to_path", kernel_to_path, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__num2dbl", kernel_num2dbl, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__check_funcall", kernel_check_funcall, 0)
            .rest()
            .private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__each_is_array_each", kernel_each_is_array_each, 0).private(),
    );
    globals.define_builtin(kernel_class, builtin("__undef", kernel_undef, 0).private());
    // `rb_equal` for the Ruby-level searches (`Array#rindex` / `assoc` /
    // `rassoc`, `Enumerable#include?` / `find_index`), which need the
    // identity step a bare `==` does not have.
    globals.define_builtin(
        kernel_class,
        builtin("__rb_equal", kernel_rb_equal, 2).private(),
    );
    {
        // What `__check_funcall` answers for "does not respond" when the
        // caller has to tell that from every value a method can return.
        let undef = Value::object(OBJECT_CLASS);
        let kernel = globals.store[kernel_class].get_module().as_val();
        globals
            .store
            .set_ivar(kernel, IdentId::get_id("/undef"), undef)
            .unwrap();
    }
    // `__cmpint(res, a, b)`: CRuby's `rb_cmpint`, for the Ruby-written
    // Enumerable methods to read the result of `a <=> b` (or of a
    // comparator block) with.
    globals.define_builtin(
        kernel_class,
        builtin("__cmpint", kernel_cmpint, 3).private(),
    );
    // `answer.__cmpint_of(recv, other)`: the same, asked of the answer,
    // so that `Integer#__cmpint_of` (builtins/integer.rb, `= self`) folds
    // to the answer in compiled code (`ISeqHint::SelfReturn`) where an
    // `is_a?(Integer)` test would cost a constant guard per comparison
    // (`Comparable#between?`, #2046). On BasicObject, since an answer
    // need not be an Object.
    globals.define_builtin_func(BASIC_OBJECT_CLASS, "__cmpint_of", basic_object_cmpint_of, 2);
    globals.define_builtin(
        kernel_class,
        builtin("__String", kernel_string, 1).private(),
    );
    globals.define_builtin(kernel_class, builtin("__Hash", kernel_hash, 1).private());
    // Called by `monoruby_hooks/bundler_runtime.rb` once `Bundler.setup`
    // has run: the bundle is now the only set of gems `require` sees.
    globals.define_builtin(
        kernel_class,
        builtin("__disable_host_gem_fallback", disable_host_gem_fallback, 0).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("warn", warn, 0)
            .rest()
            .kw(&["uplevel", "category"])
            .module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "__dir__", dir_, 0);
    globals.define_builtin_module_func(kernel_class, "__method__", method_, 0);
    // `__callee__` differs from `__method__` only for aliased methods:
    // it reports the alias actually dispatched at the call site.
    globals.define_builtin_module_func(kernel_class, "__callee__", callee_, 0);
    globals.define_builtin(
        kernel_class,
        builtin("__frame_this_func", frame_this_func, 0).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__rbconfig_dependents", rbconfig_dependents, 2).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("catch", catch_, 0).max(1).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("throw", throw_, 1).max(2).module_function(),
    );
    globals.define_builtin_func(kernel_class, "__assert", assert, 2);
    globals.define_builtin(kernel_class, builtin("caller", caller, 0).max(2));
    globals.define_builtin_func(kernel_class, "__dump", dump, 0);
    globals.define_builtin_func(kernel_class, "__check_stack", check_stack, 0);
    globals.define_builtin_func(kernel_class, "__instance_ty", instance_ty, 0);
    globals.define_builtin_func(kernel_class, "__backtrace_limit", backtrace_limit, 0);
    globals.define_builtin_func(kernel_class, "__caller_frames", caller_frames, 1);
    globals.define_builtin_func(kernel_class, "__location_label", location_label_of, 1);
    globals.define_builtin_func(kernel_class, "__location_node_id", location_node_id, 2);
    globals.define_builtin_func(
        kernel_class,
        "__location_base_label",
        location_base_label_of,
        1,
    );
    // `chomp` / `chop` are only defined under `-n` / `-p`
    // (`define_loop_mode_builtins`, called from the CLI driver).
    globals.define_builtin_func(
        kernel_class,
        "__enum_yield",
        super::enumerator::yielder_yield,
        1,
    );

    globals.define_builtin(
        kernel_class,
        builtin("___dlopen", dlopen, 1).max(2).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "___dlsym", dlsym, 2);
    globals.define_builtin_module_func(kernel_class, "___call", dlcall, 4);
    globals.define_builtin(
        kernel_class,
        builtin("___malloc", malloc, 1).max(2).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "___memcpyv", memcpyv, 3);
    globals.define_builtin_module_func(kernel_class, "___read_memory", read_memory, 2);

    //globals.define_builtin(kernel_class, builtin("____max", max, 2).inline(inline_gen!(inline_max)));
    //globals.define_builtin(kernel_class, builtin("____min", min, 2).inline(inline_gen!(inline_min)));

    // Kernel methods (matching CRuby: these are defined on Kernel, not Object)
    globals.define_builtin(
        kernel_class,
        builtin("class", class, 0).inline(inline_gen2!(kernel_class_gen)),
    );
    let kernel_hash = globals.define_builtin_func(kernel_class, "hash", hash, 0);
    globals.store.set_kernel_hash_fid(kernel_hash);
    let kernel_eql = globals.define_builtin_func(kernel_class, "eql?", eql_, 1);
    globals.store.set_kernel_eql_fid(kernel_eql);
    globals.define_builtin_func(kernel_class, "dup", dup, 0);
    globals.define_builtin(kernel_class, builtin("clone", clone_val, 0).kw(&["freeze"]));
    let init_copy_fid = globals.define_builtin(
        kernel_class,
        builtin("initialize_copy", initialize_copy, 1).private(),
    );
    let init_clone_fid = globals.define_builtin(
        kernel_class,
        builtin("initialize_clone", initialize_clone, 1)
            .kw(&["freeze"])
            .private(),
    );
    let init_dup_fid = globals.define_builtin(
        kernel_class,
        builtin("initialize_dup", initialize_clone, 1).private(),
    );
    globals
        .store
        .set_default_copy_hooks(init_copy_fid, init_dup_fid, init_clone_fid);
    // `**kwrest` so a keyword at the call site is captured as one
    // rather than collected into the rest array as a trailing Hash and
    // replayed positionally (#1467).
    globals.define_builtin(
        kernel_class,
        builtin("enum_for", to_enum, 0)
            .aliases(&["to_enum"])
            .rest()
            .kw_rest(),
    );
    globals.define_builtin(kernel_class, builtin("extend", extend, 0).rest());
    globals.define_builtin(
        kernel_class,
        builtin("object_id", super::object::object_id, 0)
            .inline(inline_gen2!(super::object::object_object_id)),
    );
    let respond_to_fid = globals.define_builtin(
        kernel_class,
        builtin("respond_to?", respond_to, 1)
            .max(2)
            .inline(inline_gen2!(object_respond_to)),
    );
    globals.store.set_respond_to_fid(respond_to_fid);
    globals.define_builtin_func(kernel_class, "singleton_class", singleton_class, 0);
    globals.define_builtin_func(kernel_class, "to_s", to_s, 0);
    globals.define_builtin_func(kernel_class, "inspect", inspect, 0);
    globals.define_builtin(
        kernel_class,
        builtin("__inspect", display_inspect, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__write_error_str", super::io::kernel_write_error_str, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("instance_of?", instance_of, 1).inline(inline_gen2!(kernel_instance_of)),
    );
    globals.define_builtin_func(kernel_class, "instance_variable_defined?", iv_defined, 1);
    globals.define_builtin_func(kernel_class, "instance_variable_set", iv_set, 2);
    globals.define_builtin_func(kernel_class, "instance_variable_get", iv_get, 1);
    globals.define_builtin_func(kernel_class, "instance_variables", iv, 0);
    globals.define_builtin_func(kernel_class, "remove_instance_variable", iv_remove, 1);
    globals.define_builtin(
        kernel_class,
        builtin("is_a?", is_a, 1)
            .aliases(&["kind_of?"])
            .inline(inline_gen2!(kernel_is_a)),
    );
    let send_fid = globals.define_builtin(
        kernel_class,
        builtin("send", crate::builtins::send, 0)
            .max(crate::executor::frame::VARIADIC_CAP)
            .rest()
            .kw_rest()
            .inline(inline_gen2!(crate::builtins::object_send)),
    );
    globals.store[send_fid].set_native_variadic();
    globals.store.record_object_send_fid(send_fid);
    let public_send_fid = globals.define_builtin(
        kernel_class,
        builtin("public_send", public_send, 0)
            .max(crate::executor::frame::VARIADIC_CAP)
            .rest()
            .kw_rest(),
    );
    globals.store[public_send_fid].set_native_variadic();
    globals.define_builtin_func(kernel_class, "method", method, 1);
    globals.define_builtin_func(kernel_class, "public_method", public_method, 1);
    globals.define_builtin_func(kernel_class, "singleton_method", singleton_method, 1);
    globals.define_builtin(
        kernel_class,
        builtin("define_singleton_method", define_singleton_method, 1).max(2),
    );
    globals.define_builtin(kernel_class, builtin("methods", methods, 0).max(1));
    globals.define_builtin(
        kernel_class,
        builtin("private_methods", private_methods, 0).max(1),
    );
    globals.define_builtin(
        kernel_class,
        builtin("protected_methods", protected_methods, 0).max(1),
    );
    globals.define_builtin(
        kernel_class,
        builtin("public_methods", public_methods, 0).max(1),
    );
    globals.define_builtin(
        kernel_class,
        builtin("singleton_methods", singleton_methods, 0).max(1),
    );

    klass
}

///
/// ### Kernel#nil?
///
/// - nil? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/nil=3f.html]
#[monoruby_builtin]
pub(super) fn nil(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().is_nil()))
}

/// Reads only the receiver Value, so it keeps firing where the class is
/// unproven: a pure Value
/// comparison against `nil`, correct for any receiver.
pub(super) fn kernel_nil(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    // The receiver Value is all this reads, so an unproven class
    // (a multi-class dispatch arm / the class-set guard) is no obstacle.
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo { recv, dst, .. } = *callsite;
    if state.is_nil(recv) {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(true));
        }
    } else if state.is_not_nil(recv) {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(false));
        }
    } else if let Some(dst) = ctx.wants_cond_flags(dst) {
        // Only the following conditional branch reads the answer
        // (`if x.nil?`): compare against nil's unique encoding and leave it
        // in the condition flags. Nothing may come between the flags and
        // the branch, which is a block boundary: settle the GP residents
        // first, and park a nil in the dead temp.
        state.flush_gp(ir);
        state.load(ir, recv, GP::Rdi);
        ir.cmp_imm_flags(GP::Rdi, crate::value::NIL_VALUE as i32);
        state.def_C(dst, Immediate::nil());
        ctx.set_cond_flags(
            dst,
            jitgen::CondFlags::Int(crate::ast::CmpKind::Eq),
        );
    } else {
        state.load(ir, recv, GP::Rdi);
        // Pure-LIR predicate (no arch-specific closure): Rax = (Rdi == nil).
        ir.is_nil_to_bool(GP::Rax, GP::Rdi);
        state.def_rax2acc(ir, dst);
    }
    true
}

///
/// ### Kernel#!~
///
/// - self !~ (other) -> bool
///
#[monoruby_builtin]
fn not_match(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    not_match_inner(vm, globals, lfp.self_val(), lfp.arg(0))
}

/// `!(lhs =~ rhs)`. The `=~` resolution is memoized per class_version
/// (`Store::match_method`), so the common case costs a load instead of a
/// global-method-cache probe per call. Receivers without `=~` keep the
/// uncached dispatch for its NoMethodError / method_missing semantics.
fn not_match_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Result<Value> {
    let res = if let Some(fid) = globals
        .store
        .match_method(lhs.class(), Globals::class_version())
    {
        vm.invoke_func_inner(globals, fid, lhs, &[rhs], None, None)?
    } else {
        vm.invoke_method_inner(globals, IdentId::_MATCH, lhs, &[rhs], None, None)?
    };
    Ok(Value::bool(!res.as_bool()))
}

/// Runtime arm of the inlined `Kernel#!~` (BinaryOpFn-shaped so the JIT
/// can emit it via the generic binop call, skipping the `Kernel#!~`
/// wrapper frame entirely).
pub(crate) extern "C" fn not_match_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    // `!~` keeps its existing (funcall) dispatch; the flag is nominal here.
    _is_func_call: bool,
) -> Option<Value> {
    match not_match_inner(vm, globals, lhs, rhs) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

/// JIT inliner for `Kernel#!~`: when the receiver class (guarded by the
/// inline dispatch) resolves `=~`, emit a direct `not_match_values` call
/// — no `Kernel#!~` frame, and the inner `=~` resolution is the
/// memoized load. Receivers without `=~` (NoMethodError path) and
/// non-simple callsites take the generic call.
fn kernel_not_match(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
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
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    // BOOL_CLASS is the IC pseudo-class for bool receivers; it has no
    // method table of its own to resolve `=~` against.
    if recv_class == CachedClass::BOOL
        || store
            .match_method(recv_class.id(), ctx.class_version())
            .is_none()
    {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    let is_func_call = callsite.is_func_call();
    state.write_back_recv_and_callargs(ir, callsite);
    let error = ir.new_error(state);
    ir.generic_binop(state, recv, args, not_match_values, is_func_call);
    ir.handle_error(error);
    // The dispatched `=~` can run arbitrary Ruby; invalidate cached
    // guards so subsequent instructions re-establish them.
    state.unset_class_version_guard();
    state.unset_const_version_guard();
    state.def_rax2acc(ir, dst);
    true
}

fn kernel_block_given(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    jitctx: &JitContext,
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
    // `resolve_block_given` follows `(...)` block-forwarding caller
    // sites (e.g. `Class#new` → `initialize`), so the fold also fires
    // for methods reached through a forwarding trampoline.
    if let Some(b) = jitctx.resolve_block_given() {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(b));
        }
    } else {
        // Pure-LIR Kernel#block_given? (no arch-specific closure).
        ir.block_given(GP::Rax);
        state.def_rax2acc(ir, dst);
    }

    true
}

///
/// ### Kernel.#gets
///
/// - gets([NOT SUPPORTED]rs = $/) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/gets.html]
/// `Kernel#gets` is CRuby's `ARGF.gets`: file names in `ARGV` are
/// consumed (shifted off) and read in order; only an initially-empty
/// `ARGV` reads stdin. It reads through the very ARGF object bound in
/// `Globals::argf`, so `ARGF.lineno` / `$.` / `$FILENAME` stay
/// consistent whichever of the two entry points is used.

/// The ARGF object `Kernel#gets` reads from — bound in `Globals::argf`
/// at init time (CRuby holds its `argf` object in a C global the same
/// way, which is why reassigning the `ARGF` constant never redirects
/// `gets`).
pub(crate) fn argf_object(globals: &mut Globals) -> Option<Value> {
    if let Some(argf) = globals.argf {
        return Some(argf);
    }
    let argf = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("ARGF"))?;
    globals.argf = Some(argf);
    Some(argf)
}

/// The `FuncId` of a `gets` *overriding* `ARGF.class#gets` on the ARGF
/// object, if one is installed (mspec does this with singleton stubs).
/// The answer is memoised against the global class version, so the
/// method lookup runs again only after a method is (re)defined.
fn argf_gets_override(globals: &mut Globals, argf: Value) -> Option<FuncId> {
    let version = Globals::class_version();
    if let Some((cached_version, fid)) = globals.argf_gets
        && cached_version == version
    {
        return fid;
    }
    let gets = IdentId::get_id("gets");
    let fid = match globals.find_method_for_object(argf, gets, RefinementSetId::EMPTY) {
        Ok((fid, _, owner)) if owner != argf.real_class(&globals.store).id() => Some(fid),
        _ => None,
    };
    globals.argf_gets = Some((version, fid));
    fid
}

#[monoruby_builtin]
fn gets(vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby's `Kernel#gets` is `ARGF.gets` — dispatched, so a singleton
    // stub on the ARGF object intercepts it (`$_` is still set here: the
    // stub runs in its own frame and could not reach the caller's
    // frame-local `$_`). Without an override, drive the walk directly —
    // no dispatch per line.
    let Some(argf) = argf_object(globals) else {
        return Ok(Value::nil());
    };
    if let Some(fid) = argf_gets_override(globals, argf) {
        let res = vm.invoke_func_inner(globals, fid, argf, &[], None, None)?;
        vm.set_last_read_line(res);
        return Ok(res);
    }
    let sep = globals.rs_bytes();
    let src = crate::builtins::io::SepSrc::of_rs(globals);
    Ok(crate::builtins::argf::argf_getline_raw(
        vm,
        globals,
        argf,
        sep.as_deref(),
        src,
        None,
        false,
    )?
    .unwrap_or_default())
}

///
/// ### Kernel.#chomp / Kernel.#chop
///
/// - chomp(rs = $/) -> String
/// - chop -> String
///
/// `$_ = $_.chomp(rs)` / `$_ = $_.chop` in the calling scope — the
/// `-n`/`-p` loop companions. `$_` must hold a String (TypeError
/// otherwise, like CRuby).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/chomp.html]
#[monoruby_builtin]
fn chomp(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let line = vm.get_last_read_line();
    if line.is_rstring().is_none() {
        return Err(MonorubyErr::typeerr(format!(
            "$_ value need to be String ({} given)",
            line.get_real_class_name(&globals.store)
        )));
    }
    let rs = match lfp.try_arg(0) {
        Some(rs) => rs,
        None => globals.rs(),
    };
    let res = vm.invoke_method_inner(globals, IdentId::get_id("chomp"), line, &[rs], None, None)?;
    vm.set_last_read_line(res);
    Ok(res)
}

/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/chop.html]
#[monoruby_builtin]
fn chop(vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let line = vm.get_last_read_line();
    if line.is_rstring().is_none() {
        return Err(MonorubyErr::typeerr(format!(
            "$_ value need to be String ({} given)",
            line.get_real_class_name(&globals.store)
        )));
    }
    let res = vm.invoke_method_inner(globals, IdentId::get_id("chop"), line, &[], None, None)?;
    vm.set_last_read_line(res);
    Ok(res)
}

///
/// ### Kernel.#__backtrace_limit (monoruby intrinsic)
///
/// The `--backtrace-limit=N` command-line value, or nil. Used by
/// `Exception#full_message` (startup.rb) to truncate caller frames the
/// way the top-level uncaught-error report does.
///
#[monoruby_builtin]
fn backtrace_limit(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(match crate::globals::backtrace_limit() {
        Some(n) => Value::integer(n as i64),
        None => Value::nil(),
    })
}

///
/// ### Kernel.#print
///
/// - print(*arg) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/print.html]
#[monoruby_builtin]
fn print(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `rb_f_print` is `rb_io_print(args, $stdout)`: it writes through
    // `$stdout.write` rather than calling `$stdout.print`, which an
    // object without its own `print` would answer with this method.
    let stdout = globals.get_gvar(IdentId::GVAR_STDOUT).unwrap_or_default();
    super::io::io_print(vm, globals, stdout, &lfp.arg(0).as_array())?;
    Ok(Value::nil())
}

///
/// ### Kernel.#puts
///
/// - puts(*arg) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/puts.html]
#[monoruby_builtin]
fn puts(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `rb_f_puts`: called on `$stdout` itself (which is how an object
    // without its own `puts` gets here) it is `rb_io_puts`, writing
    // through `#write`; otherwise it calls `$stdout.puts`, private or not.
    let stdout = globals.get_gvar(IdentId::GVAR_STDOUT).unwrap_or_default();
    let args = lfp.arg(0).as_array();
    if stdout.id() == lfp.self_val().id() {
        return super::io::io_puts(vm, globals, stdout, args);
    }
    vm.invoke_method_inner(globals, IdentId::get_id("puts"), stdout, &args, None, None)?;
    Ok(Value::nil())
}

/// `rb_p_write`: `str` and a newline to `$stdout.write`, in one call
/// unless that `write` takes exactly one argument.
#[monoruby_builtin]
fn p_write(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let stdout = globals.get_gvar(IdentId::GVAR_STDOUT).unwrap_or_default();
    let write_id = IdentId::get_id("write");
    let s = lfp.arg(0);
    let Some(fid) = globals.check_method(stdout, write_id) else {
        // No `write`: the call raises NoMethodError.
        vm.invoke_method_inner(globals, write_id, stdout, &[s], None, None)?;
        return Ok(Value::nil());
    };
    // IO's own `write` gets the line and its newline as one String.
    if super::io::is_builtin_write(globals, fid)
        && let Some(inner) = s.is_rstring_inner()
        && inner.encoding().is_ascii_compatible()
    {
        let mut bytes = inner.as_bytes().to_vec();
        bytes.push(b'\n');
        let line = Value::string_from_inner(RStringInner::from_encoding(&bytes, inner.encoding()));
        vm.invoke_func_inner(globals, fid, stdout, &[line], None, None)?;
        return Ok(Value::nil());
    }
    let nl = Value::string_from_str("\n");
    vm.temp_push(nl);
    let res = if globals.store[fid].arity() == 1 {
        super::io::warn_unary_write(vm, globals, stdout)
            .and_then(|_| vm.invoke_func_inner(globals, fid, stdout, &[s], None, None))
            .and_then(|_| vm.invoke_func_inner(globals, fid, stdout, &[nl], None, None))
    } else {
        vm.invoke_func_inner(globals, fid, stdout, &[s, nl], None, None)
    };
    vm.temp_pop();
    res?;
    Ok(Value::nil())
}

/// `rb_p_result`'s flush, done only when `$stdout` is an IO.
#[monoruby_builtin]
fn p_flush(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let stdout = globals.get_gvar(IdentId::GVAR_STDOUT).unwrap_or_default();
    if stdout.is_kind_of(&globals.store, IO_CLASS) {
        vm.invoke_method_inner(globals, IdentId::get_id("flush"), stdout, &[], None, None)?;
    }
    Ok(Value::nil())
}

///
/// ### Kernel.#lambda
///
/// - proc { ... } -> Proc
/// - lambda { ... } -> Proc
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/lambda.html]
#[monoruby_builtin]
fn proc(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    if let Some(bh) = lfp.block() {
        let p = vm.generate_proc(globals, bh, pc)?;
        Ok(p.into())
    } else {
        Err(MonorubyErr::create_proc_no_block())
    }
}

#[monoruby_builtin]
fn lambda(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    if let Some(bh) = lfp.block() {
        // A non-literal block (`lambda(&pr)`): CRuby refuses to promote
        // an ordinary proc, and passes an existing lambda through.
        if let Some(p) = bh.try_proc() {
            if globals.store[p.func_id()].meta().is_block_style() {
                return Err(MonorubyErr::argumenterr(
                    "the lambda method requires a literal block",
                ));
            }
            return Ok(p.into());
        }
        let func_id = bh.func_id();
        globals.store[func_id].set_method_style();
        let p = vm.generate_proc(globals, bh, pc)?;
        Ok(p.into())
    } else {
        Err(MonorubyErr::create_proc_no_block())
    }
}

///
/// ### Kernel.#binding
///
/// - binding -> Binding
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/binding.html]
#[monoruby_builtin]
fn binding(vm: &mut Executor, globals: &mut Globals, _: Lfp, pc: BytecodePtr) -> Result<Value> {
    // `rb_vm_make_binding` wants the frame that called `binding` to be
    // a Ruby frame, one with an iseq: reached through `Method#call`,
    // `bind_call` or the proc `Method#to_proc` makes, that frame is the
    // builtin's own, and CRuby refuses rather than hand out the Ruby
    // frame below it (#1665). The one native frame looked through is
    // `send` / `__send__`, which CRuby dispatches with no frame at all
    // and the JIT inlines the same way. Any other builtin refuses here
    // whether or not CRuby implements it in C — `Proc#call`, or a Ruby
    // block reached through `Array#map`, can differ from CRuby.
    let mut caller = vm.cfp().prev();
    while let Some(cfp) = caller
        && cfp.lfp().meta().is_native()
    {
        if !globals.store.is_object_send(cfp.lfp().func_id()) {
            return Err(MonorubyErr::runtimeerr(
                "Cannot create Binding object for non-Ruby caller",
            ));
        }
        caller = cfp.prev();
    }
    if let Some(target) = caller {
        crate::codegen::runtime::convert_frame_for_capture(vm, vm.cfp(), target)?;
    }
    // Code later eval'd against this Binding can reach raw parameter
    // slots on the captured frame's outer chain — materialize any
    // pending lazy `(...)`-forwarding marker first.
    crate::codegen::runtime::materialize_lazy_forwarding(globals, vm.cfp());
    Ok(vm.generate_binding(pc).as_val())
}

///
/// ### Kernel.#local_variables
///
/// - local_variables -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/local_variables.html]
#[monoruby_builtin]
fn local_variables(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // Report the caller's local variables (the frame that invoked us).
    let caller_cfp = vm.cfp().prev().unwrap();
    let fid = caller_cfp.lfp().func_id();
    let v = match globals.store[fid].is_iseq() {
        Some(iseq) => globals.store.local_variables(iseq),
        None => vec![],
    };
    Ok(Value::array_from_vec(v))
}

///
/// ### Kernel.#fail
///
/// - [NOT SUPPORTED] raise -> ()
/// - [NOT SUPPORTED] fail -> ()
/// - raise(message, [NOT SUPPORTED]cause: $!) -> ()
/// - fail(message, [NOT SUPPORTED]cause: $!) -> ()
/// - raise(error_type, message = nil, [NOT SUPPORTED] backtrace = caller(0), [NOT SUPPORTED] cause: $!) -> ()
/// - fail(error_type, message = nil, [NOT SUPPORTED] backtrace = caller(0), [NOT SUPPORTED] cause: $!) -> ()
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/fail.html]
/// A `SystemExit` (or subclass) exception object carries its exit code
/// in the `/status` ivar, but `MonorubyErrKind::SystemExit` is baked to
/// 0 at construction (`from_class_id`). When such an object is raised,
/// sync the kind's status from the ivar so the process exits with the
/// requested code (`raise SystemExit.new(7)` → exit 7).
fn fix_system_exit_status(globals: &mut Globals, err: &mut MonorubyErr, ex: Value) {
    // Both `SystemExit` itself (kind already `SystemExit`) and any user
    // subclass (kind `Other`, but a SystemExit descendant) exit the
    // process silently with the requested code.
    let is_system_exit = matches!(err.kind, MonorubyErrKind::SystemExit(_)) || {
        let se = globals.store[SYSTEM_EXIT_ERROR_CLASS].get_module();
        se.is_ancestor_of(globals.store[ex.class()].get_module())
    };
    if is_system_exit {
        let status = globals
            .store
            .get_ivar(ex, IdentId::get_id("/status"))
            .and_then(|v| v.try_fixnum())
            .unwrap_or(0);
        err.kind = MonorubyErrKind::SystemExit(status);
    }
}

#[monoruby_builtin]
fn raise(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `cause:` kwarg is at slot 3 (positional_max=3 for the shared
    // raise/fail trampoline); leftover keywords (kw_rest) land in slot
    // 4. CRuby extracts only `cause:` from genuine keywords — any
    // remaining keywords act as a trailing positional Hash (the
    // message), per https://bugs.ruby-lang.org/issues/8257#note-36
    // (`raise(data_error, data: 42)`).
    let cause_kwarg = lfp.try_arg(3);
    let kw_rest = lfp
        .try_arg(4)
        .filter(|v| v.try_hash_ty().is_some_and(|h| h.len() != 0));
    let mut args = vec![];
    if let Some(a0) = lfp.try_arg(0) {
        args.push(a0);
        if let Some(a1) = lfp.try_arg(1) {
            args.push(a1);
            if let Some(a2) = lfp.try_arg(2) {
                args.push(a2);
            }
        }
    }
    if let Some(kw) = kw_rest {
        args.push(kw);
    }
    // A message the core's own Ruby code raises is one CRuby's C builds
    // with `rb_sprintf`: BINARY while it is all ASCII (#2090).
    if vm
        .cfp()
        .prev()
        .is_some_and(|caller| caller.lfp().meta().is_internal_builtin())
    {
        let at = if args.first().is_some_and(|a| a.is_rstring().is_some()) {
            0
        } else {
            1
        };
        if let Some(msg) = args.get_mut(at)
            && let Some(inner) = msg.is_rstring_inner()
            && inner.encoding() != crate::value::Encoding::Ascii8
            && inner.as_bytes().is_ascii()
        {
            *msg = Value::string_from_inner(RStringInner::from_encoding(
                inner.as_bytes(),
                crate::value::Encoding::Ascii8,
            ));
        }
    }
    if args.is_empty() {
        // CRuby: passing `cause:` with no positional arguments raises
        // `ArgumentError "only cause is given with no arguments"`.
        if cause_kwarg.is_some() {
            return Err(MonorubyErr::argumenterr(
                "only cause is given with no arguments",
            ));
        }
        let ex = vm.errinfo();
        if let Some(inner) = ex.is_exception() {
            let mut err = MonorubyErr::new_from_exception(inner);
            fix_system_exit_status(globals, &mut err, ex);
            return Err(err.with_original(ex));
        } else {
            return Err(MonorubyErr::runtimeerr(""));
        }
    }
    Err(make_exception_error(vm, globals, &args, cause_kwarg)?)
}

/// CRuby's `rb_make_exception` plus backtrace/cause application, shared
/// by `Kernel#raise` / `Kernel#fail` and `Thread#raise`:
/// - `args[0]`: an Exception object, an Exception class, a String
///   message (only as the sole argument), or an object responding to
///   `#exception`.
/// - `args[1]`: a message override, dispatched through `#exception` /
///   `.new` (so identity is not preserved and user overrides run).
/// - `args[2]`: a custom backtrace, applied via `#set_backtrace`
///   dispatch so its validation (and TypeError message) matches
///   `Exception#set_backtrace`.
///
/// Returns `Ok(err)` with the error to raise; argument-validation
/// failures come back as `Err` and are raised as themselves.
pub(crate) fn make_exception_error(
    vm: &mut Executor,
    globals: &mut Globals,
    args: &[Value],
    cause_kwarg: Option<Value>,
) -> Result<MonorubyErr> {
    fn apply_backtrace(
        vm: &mut Executor,
        globals: &mut Globals,
        ex: Value,
        bt: Option<Value>,
    ) -> Result<()> {
        if let Some(bt) = bt {
            vm.invoke_method_inner(
                globals,
                IdentId::get_id("set_backtrace"),
                ex,
                &[bt],
                None,
                None,
            )?;
        }
        Ok(())
    }
    let a0 = args[0];
    // A Hash is a legitimate message (`raise(data_error, {data: 42})`
    // constructs via `data_error.exception({data: 42})`); keyword
    // separation happens in the callers, never here.
    let msg_arg = args.get(1).copied();
    // A nil backtrace means "keep the runtime capture"; anything else
    // goes through `#set_backtrace` dispatch, whose own validation
    // raises the CRuby-matching TypeError for bad types.
    let bt_arg = args.get(2).copied().filter(|v| !v.is_nil());
    if a0.is_exception().is_some() {
        // A message override makes CRuby return a *new* exception via
        // `exc.exception(msg)`, so identity is not preserved.
        let obj = match msg_arg {
            Some(m) => {
                vm.invoke_method_inner(globals, IdentId::get_id("exception"), a0, &[m], None, None)?
            }
            None => a0,
        };
        apply_backtrace(vm, globals, obj, bt_arg)?;
        let Some(ex) = obj.is_exception() else {
            return Err(MonorubyErr::typeerr("exception object expected"));
        };
        let mut err = MonorubyErr::new_from_exception(ex);
        // `set_backtrace(nil)` cleared the stored backtrace: this raise
        // captures a *fresh* one, so don't drag the object's stale
        // trace along (take_ex_obj re-installs the new capture).
        if globals
            .store
            .get_ivar(obj, IdentId::get_id("/backtrace"))
            .is_some_and(|v| v.is_nil())
        {
            err.trace.clear();
        }
        fix_system_exit_status(globals, &mut err, obj);
        return apply_cause(globals, err.with_original(obj), Some(obj), cause_kwarg);
    }
    if let Some(klass) = a0.is_class() {
        if klass.id() == STOP_ITERATION_CLASS && msg_arg.is_none() && bt_arg.is_none() {
            // Fast path skipping the exception-object allocation; the
            // message is left to default to the class name, as
            // `Exception#initialize` leaves it.
            let err = MonorubyErr::with_class_default_message(
                MonorubyErrKind::StopIteration,
                STOP_ITERATION_CLASS,
            );
            return apply_cause(globals, err, None, cause_kwarg);
        } else if klass.is_exception() {
            let cargs: Vec<Value> = msg_arg.into_iter().collect();
            let ex =
                vm.invoke_method_inner(globals, IdentId::NEW, klass.as_val(), &cargs, None, None)?;
            // Root the fresh exception across `#set_backtrace` (Ruby).
            return vm.with_temp_scope(|vm| {
                vm.temp_push(ex);
                apply_backtrace(vm, globals, ex, bt_arg)?;
                let mut err = MonorubyErr::new_from_exception(ex.is_exception().unwrap());
                fix_system_exit_status(globals, &mut err, ex);
                apply_cause(globals, err.with_original(ex), Some(ex), cause_kwarg)
            });
        }
        return Err(MonorubyErr::typeerr("exception class/object expected"));
    }
    if a0.is_rstring().is_some() {
        // A bare String message is only accepted as the sole positional
        // argument (`raise "a", "b"` is a TypeError in CRuby).
        if msg_arg.is_some() {
            return Err(MonorubyErr::typeerr("exception class/object expected"));
        }
        // The String is the message object, as `Exception#initialize`
        // keeps it: `#message` answers that very String (#2031), in its
        // own encoding.
        let mut err = MonorubyErr::runtimeerr(String::new());
        super::exception::set_mesg(&mut err, a0);
        return apply_cause(globals, err, None, cause_kwarg);
    }
    // Duck-typed exception. CRuby drives `arg0.exception(msg)` (or
    // `arg0.exception` if no message was given); the result must be
    // an Exception instance — anything else is `TypeError "exception
    // object expected"` (note: distinct from the
    // "exception class/object expected" emitted when arg0 doesn't
    // even respond to `#exception`).
    //
    // `rb_check_funcall`, so an `exception` answered by `method_missing`
    // counts.
    let exception_id = IdentId::get_id("exception");
    let cargs: Vec<Value> = msg_arg.into_iter().collect();
    if let Some(result) = crate::coerce::check_funcall_args(vm, globals, a0, exception_id, &cargs)?
    {
        match result.is_exception() {
            Some(ex) => {
                // Root the `#exception` result across `#set_backtrace`.
                return vm.with_temp_scope(|vm| {
                    vm.temp_push(result);
                    apply_backtrace(vm, globals, result, bt_arg)?;
                    let err = MonorubyErr::new_from_exception(ex).with_original(result);
                    apply_cause(globals, err, Some(result), cause_kwarg)
                });
            }
            None => return Err(MonorubyErr::typeerr("exception object expected")),
        }
    }
    Err(MonorubyErr::typeerr("exception class/object expected"))
}

/// Apply an explicit `cause:` keyword to a to-be-raised error. `raised`
/// is the exception object being raised, when known (for identity and
/// cycle checks). Returns the error to raise — either the original error
/// tagged with the cause, or a validation error (`TypeError` for a
/// non-exception cause, `ArgumentError` for a circular cause).
fn apply_cause(
    globals: &Globals,
    mut err: MonorubyErr,
    raised: Option<Value>,
    cause_kwarg: Option<Value>,
) -> Result<MonorubyErr> {
    let Some(cause) = cause_kwarg else {
        return Ok(err);
    };
    if !cause.is_nil() && cause.is_exception().is_none() {
        return Err(MonorubyErr::typeerr("exception object expected"));
    }
    let cause = match raised {
        // A cause equal to the raised exception itself is ignored.
        Some(raised) if !cause.is_nil() && cause.id() == raised.id() => Value::nil(),
        // Setting a cause whose chain already reaches the raised exception
        // would create a cycle.
        Some(raised) if !cause.is_nil() && cause_chain_contains(globals, cause, raised) => {
            return Err(MonorubyErr::argumenterr("circular causes"));
        }
        _ => cause,
    };
    err.explicit_cause = Some(cause);
    Ok(err)
}

/// Whether `target` appears in the `#cause` chain reachable from `start`.
pub(crate) fn cause_chain_contains(globals: &Globals, start: Value, target: Value) -> bool {
    let cause_id = IdentId::get_id("/cause");
    let mut cur = start;
    loop {
        if cur.id() == target.id() {
            return true;
        }
        match globals.store.get_ivar(cur, cause_id) {
            Some(next) if !next.is_nil() => cur = next,
            _ => return false,
        }
    }
}

///
/// ### Kernel.#block_given?
///
/// - block_given? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/block_given=3f.html]
#[monoruby_builtin]
fn block_given(vm: &mut Executor, _globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(vm.cfp().prev().unwrap().block_given()))
}

///
/// ### Kernel.#format
///
/// - format(format_string, *args) -> String
/// - sprintf(format_string, *args) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/format.html]
#[monoruby_builtin]
fn format(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let args = lfp.arg(0).as_array();
    if args.is_empty() {
        // `rb_f_sprintf` takes any number of arguments and `rb_str_format`
        // then misses the format.
        return Err(MonorubyErr::argumenterr("too few arguments"));
    }
    let fmt_val = args[0];
    let arguments = &args[1..];
    // Negotiate the result encoding across the format String and every
    // String argument (matching String#%): the compatible union wins (so
    // the format's encoding is preserved, or widened to an argument's),
    // and two ASCII-incompatible non-ASCII encodings raise
    // Encoding::CompatibilityError.
    if let Some(fmt_inner) = fmt_val.is_rstring_inner() {
        let ctx = crate::executor::format::negotiate_format(&globals.store, fmt_inner, arguments)?;
        let fmt = ctx.view_owned(fmt_inner)?;
        let result = vm.format_by_args(globals, &fmt, arguments, ctx)?;
        Ok(ctx.finish(&result))
    } else {
        // A non-String format (an object with `to_str`) has no encoding
        // of its own; format its conversion as plain UTF-8.
        let fmt = fmt_val.coerce_to_str(vm, globals)?;
        let inner = RStringInner::from_encoding_scanned(fmt.as_bytes(), Encoding::UTF8);
        let ctx = crate::executor::format::negotiate_format(&globals.store, &inner, arguments)?;
        let result = vm.format_by_args(globals, &fmt, arguments, ctx)?;
        Ok(ctx.finish(&result))
    }
}

///
/// ### Kernel.#caller
///
/// - caller(start = 1) -> [String] | nil
/// - caller(start, length) -> [String] | nil
/// - caller(range) -> [String] | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/caller.html]
#[monoruby_builtin]
fn caller(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let cfp = vm.cfp();
    // Resolve the arguments into the first frame to report (`level` — the
    // number of cfp frames to skip, which includes this builtin's own
    // frame, hence the `+ 1`) and an optional cap on how many frames to
    // return (`length`):
    //   caller            -> start 1, no cap
    //   caller(start)     -> start, no cap
    //   caller(start, n)  -> start, at most n frames
    //   caller(range)     -> a (possibly beginless / endless) range of frames
    let (level, length): (usize, Option<usize>) = match lfp.try_arg(0) {
        None => (2, None),
        Some(arg0) => {
            if let Some(range) = arg0.is_range() {
                // Beginless range starts at the immediate caller (0).
                let start = range.start().try_fixnum().unwrap_or(0).max(0) as usize;
                // Endless range has no cap; otherwise the count is
                // end - start (one more when the end is inclusive).
                let length = range.end().try_fixnum().map(|end| {
                    let end = if range.exclude_end() { end } else { end + 1 };
                    (end - start as i64).max(0) as usize
                });
                (start + 1, length)
            } else {
                let start = arg0.num2long(vm, globals)?.max(0) as usize;
                let length = match lfp.try_arg(1) {
                    Some(arg1) => Some(arg1.num2long(vm, globals)?.max(0) as usize),
                    None => None,
                };
                (start + 1, length)
            }
        }
    };
    // Native (C-level) frames are included, rendered at their call
    // site — CRuby's `caller` counts and shows C frames the same way
    // (`instance_exec { caller(1) }` reports the instance_exec frame).
    // CRuby walks the whole stack, so the cap is only a runaway guard —
    // a visible truncation breaks `caller(2..) == caller(0)[2..-1]`.
    let v = collect_backtrace(globals, cfp, level, length, 65536, true);
    Ok(Value::array_from_vec(v))
}

///
/// ### Kernel.__caller_frames (monoruby intrinsic)
///
/// Structured caller frames for `caller_locations` /
/// `Thread.each_caller_location`: one
/// `[to_s, path, absolute_path, lineno, label]` array per frame,
/// walking outward from the caller and skipping `level` frames (the
/// same argument convention as `caller(level)`). Unlike the string
/// form, `absolute_path` carries the load-time canonical path (nil
/// for eval'd sources and `<internal:...>` frames), so
/// `Location#absolute_path` survives chdir and file removal.
#[monoruby_builtin]
fn caller_frames(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let level = lfp.arg(0).num2long(vm, globals)?.max(0) as usize + 1;
    let mut cfp = vm.cfp();
    let mut v = Vec::new();
    let mut inner_cfp: Option<crate::executor::Cfp> = None;
    // Consumed by the first frame whose pc the walk cannot recover.
    let mut hook_site = vm.hook_site().cloned();
    // The frame walk mirrors `collect_backtrace` (including the
    // transparent-trampoline skip); see there for the pc-slot
    // mechanics.
    let mut visible = 0usize;
    // Like `caller`, the whole stack is walked (CRuby doesn't
    // truncate); the bound is only a runaway guard.
    for _ in 0..65536usize {
        let prev_cfp = cfp.prev();
        // A `__` helper hides from the output only: the frames `level`
        // skips (the walk's own `__caller_frames` / `__backtrace` among
        // them) are counted as they always were.
        let transparent = is_transparent_native_frame(globals, cfp.lfp().func_id())
            || (visible >= level && is_hidden_builtin_helper(globals, cfp));
        if !transparent && {
            let i = visible;
            visible += 1;
            i
        } >= level
        {
            let func_id = cfp.lfp().func_id();
            let label = globals
                .store
                .func_description_for(func_id, Some(cfp.lfp().self_val()));
            // (source of the file/line, resolved line loc) for this frame:
            // its own iseq for Ruby frames, the caller's iseq at the
            // call site for native frames.
            let resolved = if let Some(iseq) = globals.store[func_id].is_iseq() {
                let info = &globals.store[iseq];
                // The extent of the node the frame is suspended in,
                // when its pc is known (`Location#__node_id`).
                let site = inner_cfp.and_then(|inner| {
                    let slot = inner.caller_pc_slot();
                    if slot == 0 || slot % 8 != 0 {
                        return None;
                    }
                    // SAFETY: validated against the bytecode span.
                    let pc = unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _)? };
                    if !info.contains_pc(pc) {
                        return None;
                    }
                    let idx = info.get_pc_index(Some(pc)).to_usize();
                    Some(info.sourcemap[idx])
                });
                let line = site
                    .map(|loc| info.sourceinfo.get_line(&loc))
                    // The first frame whose pc cannot be recovered, while
                    // a `method_added`-style hook is running, *is* the
                    // invoker boundary the hook was dispatched across: the
                    // definition site it carries is this frame's line.
                    .or_else(|| {
                        hook_site
                            .take()
                            .and_then(|site| site.line_in(&info.sourceinfo))
                    })
                    .unwrap_or_else(|| info.sourceinfo.get_line(&info.loc));
                Some((info.sourceinfo.clone(), line, site))
            } else {
                prev_cfp.and_then(|outer| {
                    let outer_fid = outer.lfp().func_id();
                    let iseq = globals.store[outer_fid].is_iseq()?;
                    let info = &globals.store[iseq];
                    let slot = cfp.caller_pc_slot();
                    if slot == 0 || slot % 8 != 0 {
                        return None;
                    }
                    // SAFETY: validated against the bytecode span.
                    let pc = unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _)? };
                    if !info.contains_pc(pc) {
                        return None;
                    }
                    let idx = info.get_pc_index(Some(pc)).to_usize();
                    let loc = info.sourcemap[idx];
                    Some((
                        info.sourceinfo.clone(),
                        info.sourceinfo.get_line(&loc),
                        Some(loc),
                    ))
                })
            };
            // A frame of builtins/*.rb, or a native frame called from
            // one, shows where the Ruby code outside them called in
            // (see `caller_site_outside_builtins`).
            let resolved = match resolved {
                Some(r) if crate::globals::is_builtins_path(&r.0.path) => {
                    let start = if globals.store[func_id].is_iseq().is_some() {
                        Some(cfp)
                    } else {
                        prev_cfp
                    };
                    start
                        .and_then(|c| caller_site_outside_builtins(globals, c))
                        .map(|(loc, source)| {
                            let line = source.get_line(&loc);
                            (source, line, Some(loc))
                        })
                        .or(Some(r))
                }
                r => r,
            };
            let frame = match resolved {
                Some((source, line, site)) => {
                    let path = crate::globals::display_path(&source).into_owned();
                    // The path and the real path are the iseq's own
                    // Strings in CRuby: frozen.
                    let absolute = if path.starts_with('<') {
                        Value::nil()
                    } else {
                        match &source.absolute_path {
                            Some(p) => {
                                let mut v = Value::string_from_source_bytes(
                                    p.as_os_str().as_encoded_bytes(),
                                    source.realpath_encoding(),
                                );
                                v.set_frozen();
                                v
                            }
                            None => Value::nil(),
                        }
                    };
                    let enc = crate::globals::path_encoding(&source);
                    // The frame line is ASCII when its path and label are.
                    let path_ascii = enc != crate::value::Encoding::UTF8 && path.is_ascii();
                    let line_ascii = path_ascii && label.is_ascii();
                    // A name that is not UTF-8 text is shown as the
                    // bytes it is (#2235).
                    let (frame_line, mut path) = match crate::globals::non_utf8_path(&source) {
                        Some(raw) => {
                            let rest = format!(":{line}:in '{label}'");
                            (
                                Value::string_from_source_bytes(
                                    &[raw, rest.as_bytes()].concat(),
                                    enc,
                                ),
                                Value::string_from_source_bytes(raw, enc),
                            )
                        }
                        None => (
                            crate::globals::backtrace_string(
                                format!("{path}:{line}:in '{label}'"),
                                enc,
                                line_ascii,
                            ),
                            crate::globals::backtrace_string(path, enc, path_ascii),
                        ),
                    };
                    path.set_frozen();
                    vec![
                        frame_line,
                        path,
                        absolute,
                        Value::integer(line as i64),
                        location_label(label),
                        site.map_or(Value::nil(), |loc| node_extent_value(&loc)),
                    ]
                }
                None => vec![
                    Value::string(format!("<internal>:in '{label}'")),
                    Value::string_from_str("<internal>"),
                    Value::nil(),
                    Value::integer(0),
                    location_label(label),
                ],
            };
            v.push(Value::array_from_vec(frame));
        }
        if let Some(prev_cfp) = prev_cfp {
            inner_cfp = Some(cfp);
            cfp = prev_cfp;
        } else {
            break;
        }
    }
    Ok(Value::array_from_vec(v))
}

/// The extent of the node a frame is suspended in, as the one Integer a
/// `Thread::Backtrace::Location` keeps of it (`Location#__node_id`
/// hands it back to [`location_node_id`]): `start << 31 | last`. nil
/// for a source too large to pack.
pub(crate) fn node_extent_value(loc: &crate::ast::Loc) -> Value {
    if loc.0 > loc.1 || loc.1 >= 1 << 31 {
        return Value::nil();
    }
    Value::integer(((loc.0 as i64) << 31) | loc.1 as i64)
}

///
/// ### Kernel.__location_node_id (monoruby intrinsic)
///
/// - __location_node_id(absolute_path, extent) -> Integer
///
/// The prism `node_id` of the node covering *extent* (see
/// [`node_extent_value`]) in the file at *absolute_path*, parsed the
/// way `Prism.parse_file` parses it; -1 when there is none, or the file
/// cannot be read. What CRuby's
/// `RubyVM::AbstractSyntaxTree.node_id_for_backtrace_location` answers
/// from the node id its instructions carry: monoruby's carry the node's
/// extent, and the id is recovered from a parse.
///
#[monoruby_builtin]
fn location_node_id(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let (path, extent) = (lfp.arg(0), lfp.arg(1));
    let id = (|| {
        let extent = extent.try_fixnum().filter(|e| *e >= 0)?;
        let loc = crate::ast::Loc((extent >> 31) as usize, (extent & 0x7fff_ffff) as usize);
        let path = path.is_rstring_inner()?.as_bytes();
        use std::os::unix::ffi::OsStrExt;
        let source = std::fs::read(std::ffi::OsStr::from_bytes(path)).ok()?;
        super::prism::node_id_at(&source, loc)
    })();
    let _ = globals;
    Ok(Value::integer(id.map_or(-1, |id| id as i64)))
}

/// The String `Thread::Backtrace::Location#label` answers for a frame
/// labelled *label*, in the encoding CRuby gives it (#2096).
///
/// CRuby makes a label that has a qualifier or a prefix (`Foo#bar`,
/// `block in foo`, `<class:Foo>`) with `rb_sprintf`: a new String each
/// time, BINARY while it is all ASCII. Any other label is the iseq's own
/// name (`<main>`, `foo`): one frozen US-ASCII String, which is the base
/// label as well. A name with a non-ASCII character in it is UTF-8
/// either way. The label comes back frozen when it is the iseq's name,
/// which is how `Location#label` tells whether to hand out a copy.
fn location_label(label: String) -> Value {
    use crate::value::Encoding;
    let made = label.starts_with("<class:")
        || label.starts_with("<module:")
        || label.starts_with("block ")
        || label_name_start(&label).is_some();
    if !label.is_ascii() {
        let mut v = Value::string(label);
        if !made {
            v.set_frozen();
        }
        v
    } else if made {
        Value::string_from_source_bytes(label.as_bytes(), Encoding::Ascii8)
    } else {
        let mut v = Value::string_from_source_bytes(label.as_bytes(), Encoding::UsAscii);
        v.set_frozen();
        v
    }
}

/// Where the name starts in a label with a qualifier (`Foo#bar`,
/// `Foo.bar`, `M::C.bar`): after the last `#` / `.` that has something
/// on both sides. A `<…>` label (`<main>`, `<class:Foo>`) has none.
fn label_name_start(label: &str) -> Option<usize> {
    if label.starts_with('<') {
        return None;
    }
    let i = label.rfind(['#', '.'])?;
    (i > 0 && i + 1 < label.len()).then_some(i + 1)
}

/// The base label of a frame labelled *label*: the label without its
/// `block in` / `block (2 levels) in` prefixes and without the owner
/// qualifier — the bare `foo` of `block in M::C.foo`.
fn location_base_label(label: &str) -> &str {
    fn block_body(label: &str) -> Option<&str> {
        let rest = label.strip_prefix("block ")?;
        let rest = match rest.strip_prefix('(') {
            Some(levels) => {
                let (n, rest) = levels.split_once(" levels) ")?;
                if n.is_empty() || !n.bytes().all(|b| b.is_ascii_digit()) {
                    return None;
                }
                rest
            }
            None => rest,
        };
        rest.strip_prefix("in ").filter(|body| !body.is_empty())
    }
    let mut base = label;
    while let Some(body) = block_body(base) {
        base = body;
    }
    match label_name_start(base) {
        Some(start) => &base[start..],
        None => base,
    }
}

/// ### Kernel.__location_label (monoruby intrinsic)
///
/// The label of a frame parsed back from a backtrace line, as
/// `Location#label` keeps it: [`location_label`] of the String.
#[monoruby_builtin]
fn location_label_of(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let label = lfp.arg(0);
    let text = label
        .is_rstring_inner()
        .and_then(|s| std::str::from_utf8(s.as_bytes()).ok());
    Ok(match text {
        Some(text) => location_label(text.to_string()),
        // Not a label monoruby made: left as it is.
        None => label,
    })
}

/// ### Kernel.__location_base_label (monoruby intrinsic)
///
/// `Location#base_label` for the label `Location#label` keeps (see
/// [`location_label`]): the label itself when it is the iseq's name,
/// and otherwise the name in it — the method's own, a frozen US-ASCII
/// String, or a class body's `<class:Foo>`, which is the `rb_sprintf`ed
/// label again and so BINARY.
#[monoruby_builtin]
fn location_base_label_of(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    use crate::value::Encoding;
    let label = lfp.arg(0);
    if label.is_frozen() {
        return Ok(label);
    }
    let Some(text) = label
        .is_rstring_inner()
        .and_then(|s| std::str::from_utf8(s.as_bytes()).ok())
    else {
        return Ok(label);
    };
    let base = location_base_label(text);
    let mut v = if !base.is_ascii() {
        Value::string_from_str(base)
    } else if base.starts_with("<class:") || base.starts_with("<module:") {
        Value::string_from_source_bytes(base.as_bytes(), Encoding::Ascii8)
    } else {
        Value::string_from_source_bytes(base.as_bytes(), Encoding::UsAscii)
    };
    v.set_frozen();
    Ok(v)
}

/// Whether a native frame is a pure invocation trampoline that is left
/// off the stack trace entirely: `Proc#call` (and aliases) and `send` /
/// `__send__` are optimized methods in CRuby, which push the target's
/// own frame and are themselves invisible — unlike `public_send`,
/// `instance_exec` or `Integer#times`-style cfuncs, which do appear.
/// `Method#call` is left off as well, which CRuby does show: the JIT
/// compiles it in place with no frame, and the two tiers have to agree.
pub(crate) fn is_transparent_native_frame(globals: &Globals, func_id: FuncId) -> bool {
    let info = &globals.store[func_id];
    if info.is_iseq().is_some() {
        return false;
    }
    // `send` / `__send__` are optimized methods in CRuby
    // (`VM_METHOD_TYPE_OPTIMIZED`): the target runs in a frame pushed by
    // the caller and no frame of `send` itself exists. (`public_send` is
    // an ordinary C function and does appear.)
    if globals.store.is_object_send(func_id) {
        return true;
    }
    let Some(name) = info.name() else {
        return false;
    };
    let Some(owner) = info.owner_class().first().copied() else {
        return false;
    };
    let name = name.get_name();
    (owner == PROC_CLASS && matches!(name.as_str(), "call" | "===" | "yield" | "[]" | "()"))
        || (owner == METHOD_CLASS && matches!(name.as_str(), "call" | "===" | "[]"))
}

/// The call site of the native frame `cfp`: the file/line of the pc its
/// Ruby caller saved into `cfp`'s cont-frame slot when it made the call
/// (see `collect_backtrace` for the slot mechanics). `None` when the
/// caller isn't a resolvable iseq (invoker boundary, nested native
/// dispatch).
pub(crate) fn native_call_site(
    globals: &Globals,
    cfp: crate::executor::Cfp,
) -> Option<(crate::ast::Loc, crate::ast::SourceInfoRef)> {
    // The cont-frame words are read only once the caller is known to be
    // an iseq frame. A frame with no caller is the first one of its stack
    // (a fiber's body can be a native function): its cont-frame words
    // would lie beyond the stack's top, which need not even be mapped.
    let prev = cfp.prev()?;
    let host = globals.store[prev.lfp().func_id()].is_iseq()?;
    let slot = cfp.caller_pc_slot();
    let (slot, info) = if slot & 7 == crate::executor::LEAF_CALL_PC_TAG {
        // A leaf call from a frameless body: the pc belongs to the body
        // inlined into `prev`, whose iseq the call left in the pad slot
        // (`AsmInst::ContFramePc::window`). Not every dispatch path
        // writes these two words, so what looks like a tag may be
        // anything: the id is checked against the table here, the pc
        // against that iseq's span below.
        let info = globals.store.iseqs.get(cfp.caller_pad_slot() as usize)?;
        (slot & !7, info)
    } else {
        (slot, &globals.store[host])
    };
    if slot == 0 || slot % 8 != 0 {
        return None;
    }
    // SAFETY: validated against the bytecode span below.
    let pc = unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _)? };
    if !info.contains_pc(pc) {
        return None;
    }
    let idx = info.get_pc_index(Some(pc)).to_usize();
    Some((info.sourcemap[idx], info.sourceinfo.clone()))
}

///
/// Where CRuby shows the frame `cfp` when it is one of the methods
/// builtins/*.rb defines (C functions in CRuby): at its caller's line, as
/// a C frame, and past that caller too while it is one of them as well
/// (CRuby 3.4 and later show their own `<internal:...>` frames so, e.g.
/// `-e:1:in 'Integer#times'`). `None` when a caller on the way is not a
/// resolvable iseq frame.
///
pub(crate) fn caller_site_outside_builtins(
    globals: &Globals,
    mut cfp: crate::executor::Cfp,
) -> Option<(crate::ast::Loc, crate::ast::SourceInfoRef)> {
    for _ in 0..65536usize {
        let (loc, source) = native_call_site(globals, cfp)?;
        if !crate::globals::is_builtins_path(&source.path) {
            return Some((loc, source));
        }
        cfp = cfp.prev()?;
    }
    None
}

/// Whether the frame `cfp` is a `__`-named native helper called from
/// builtins/*.rb: a step of a method CRuby writes in C, or a `Primitive`
/// of one of its own `<internal:...>` methods, so no frame of its own in
/// CRuby's backtraces (see `push_builtin_trace`).
pub(crate) fn is_hidden_builtin_helper(globals: &Globals, cfp: crate::executor::Cfp) -> bool {
    let info = &globals.store[cfp.lfp().func_id()];
    info.is_iseq().is_none()
        && info.name().is_some_and(|n| n.name_starts_with(b"__"))
        && native_call_site(globals, cfp)
            .is_some_and(|(_, source)| crate::globals::is_builtins_path(&source.path))
}

/// Whether a native frame is the raise machinery itself. CRuby's
/// backtraces never show `Kernel#raise` / `Kernel#fail` — the raised
/// exception is attributed to the Ruby frame that called them. The
/// default `Module#const_missing` is the same: it pops its own frame
/// before raising (`rb_vm_pop_cfunc_frame`), so an explicit
/// `Object.const_missing(:Zork)` starts its backtrace at the caller,
/// as a missing constant does.
pub(crate) fn is_raise_like(globals: &Globals, func_id: FuncId) -> bool {
    let info = &globals.store[func_id];
    info.is_iseq().is_none()
        && info.name().is_some_and(|n| {
            let n = n.get_name();
            n == "raise" || n == "fail" || n == "const_missing"
        })
}

/// Attach the native frame `fid` to `err`'s backtrace as the error
/// leaves a builtin, the way CRuby records C frames: rendered at the
/// *call site* (`-e:1:in 'Array#fetch'`), both for errors originating
/// inside the builtin and for errors propagating through it (a block it
/// invoked raised). Invocation trampolines (`Proc#call`, `Method#call`)
/// and the raise machinery (`Kernel#raise`) stay invisible, and the
/// internal scheduler markers are never decorated (they are consumed
/// before they surface).
pub(crate) fn push_builtin_trace(
    vm: &Executor,
    globals: &Globals,
    err: &mut MonorubyErr,
    fid: FuncId,
) {
    if err.is_signal_interrupt() || err.is_would_block_interrupt() {
        return;
    }
    if is_transparent_native_frame(globals, fid) {
        return;
    }
    // Never for a fresh raise, and never for a re-raise (`raise e`)
    // either — CRuby's backtraces never contain the raise machinery.
    if is_raise_like(globals, fid) {
        return;
    }
    let originating = err.trace().is_empty();
    let site = native_call_site(globals, vm.cfp());
    // A `__`-named native helper called from builtins/*.rb is a step of
    // a method CRuby writes in C (`Kernel#Float` calling `__float`), or
    // a `Primitive` of one of its own `<internal:...>` methods: no frame
    // of its own in CRuby, so none here.
    if let Some((_, source)) = &site
        && crate::globals::is_builtins_path(&source.path)
        && globals.store[fid]
            .name()
            .is_some_and(|n| n.get_name().starts_with("__"))
    {
        return;
    }
    match site {
        Some((loc, source)) => {
            err.push_trace_with_self(loc, source, fid, vm.cfp().lfp().self_val())
        }
        // With no resolvable call site an originating error keeps the
        // Ruby caller as its innermost frame (a bare `<internal>` header
        // would be worse); a propagating error keeps the established
        // `<internal>` entry.
        None if !originating => err.push_internal_trace(fid),
        None => {}
    }
}

/// Walk a frame chain from `cfp` outward, rendering CRuby-style
/// backtrace strings (`file:line:in 'label'`). `level` frames are
/// skipped first, at most `length` (when given) are collected, and the
/// walk is capped at `max_frames`. Native (non-iseq) frames have no
/// source location; `include_native` renders them as
/// `<internal>:in 'label'` (Thread#backtrace wants the parked builtin —
/// e.g. `TCPServer#accept` — visible), while `Kernel#caller` skips
/// them, keeping its established output.
pub(crate) fn collect_backtrace(
    globals: &Globals,
    start_cfp: crate::executor::Cfp,
    level: usize,
    length: Option<usize>,
    max_frames: usize,
    include_native: bool,
) -> Vec<Value> {
    walk_backtrace(
        globals,
        start_cfp,
        level,
        length,
        max_frames,
        include_native,
        false,
    )
}

///
/// The whole frame chain from `cfp` outward, native frames included, as
/// the lines CRuby's old-style backtrace printer (`rb_backtrace_each`)
/// renders them: `"\tfrom file:line:in  'label'\n"`, the label with no
/// owner ([`Store::func_base_label`]), *outermost first*. For the
/// warnings that carry a backtrace (a circular require, #2300).
///
pub(crate) fn old_style_backtrace(globals: &Globals, cfp: crate::executor::Cfp) -> Vec<Value> {
    let mut v = walk_backtrace(globals, cfp, 0, None, 65536, true, true);
    v.reverse();
    v
}

/// [`collect_backtrace`]; `old_style` renders the lines as
/// [`old_style_backtrace`] does (in walk order).
fn walk_backtrace(
    globals: &Globals,
    start_cfp: crate::executor::Cfp,
    level: usize,
    length: Option<usize>,
    max_frames: usize,
    include_native: bool,
    old_style: bool,
) -> Vec<Value> {
    let label = |func_id: FuncId, frame_self: Value| {
        if old_style {
            globals.store.func_base_label(func_id)
        } else {
            globals
                .store
                .func_description_for(func_id, Some(frame_self))
        }
    };
    let line = |loc: &str, desc: &str| {
        if old_style {
            format!("\tfrom {loc}:in  '{desc}'\n")
        } else {
            format!("{loc}:in '{desc}'")
        }
    };
    let mut cfp = start_cfp;
    let mut v = Vec::new();
    // The frame iterated in the previous step (this frame's callee),
    // whose cont-frame slot holds this frame's suspended pc.
    let mut inner_cfp: Option<crate::executor::Cfp> = None;
    // `visible` counts the frames CRuby would count: transparent
    // invocation trampolines (`Proc#call`, …) are neither displayed
    // nor counted toward `level`.
    let mut visible = 0usize;
    for _ in 0..max_frames * 4 {
        let prev_cfp = cfp.prev();
        // A `__` helper hides from the output only: the frames `level`
        // skips (the walk's own `__caller_frames` / `__backtrace` among
        // them) are counted as they always were.
        let transparent = is_transparent_native_frame(globals, cfp.lfp().func_id())
            || (visible >= level && is_hidden_builtin_helper(globals, cfp));
        if visible >= max_frames + level {
            break;
        }
        if !transparent && {
            let i = visible;
            visible += 1;
            i
        } >= level
        {
            // Stop once `length` frames have been collected.
            if let Some(len) = length
                && v.len() >= len
            {
                break;
            }
            let func_id = cfp.lfp().func_id();
            let frame_self = cfp.lfp().self_val();
            if let Some(iseq) = globals.store[func_id].is_iseq() {
                let info = &globals.store[iseq];
                // The frame's *current* line: the pc it saved into its
                // callee's cont-frame slot when it suspended (one past
                // the call instruction). Falls back to the method's
                // start location when the slot is absent (invoker
                // boundary, unaudited dispatch path) or out of range.
                let loc = inner_cfp
                    .and_then(|inner| {
                        let slot = inner.caller_pc_slot();
                        if slot == 0 || slot % 8 != 0 {
                            return None;
                        }
                        // SAFETY: validated against the bytecode span below.
                        let pc = unsafe {
                            crate::bytecode::BytecodePtr::from_raw(slot as *mut _)?
                        };
                        // Both backends store the *call-site* pc.
                        if !info.contains_pc(pc) {
                            if std::env::var_os("MONORUBY_DEBUG_CALLERPC").is_some() {
                                eprintln!(
                                    "CALLERPC REJECT slot={slot:#x} fid={func_id:?} iseq_top={:#x}+{}",
                                    info.get_top_pc().as_ptr() as usize,
                                    info.sourcemap.len() * 16,
                                );
                            }
                            return None;
                        }
                        let idx = info.get_pc_index(Some(pc)).to_usize();
                        let loc = info.sourcemap[idx];
                        // CRuby prints the path as the file was loaded
                        // (absolute for absolute requires) — match it.
                        Some(format!(
                            "{}:{}",
                            crate::globals::display_path(&info.sourceinfo),
                            info.sourceinfo.get_line(&loc)
                        ))
                    })
                    .unwrap_or_else(|| info.get_location());
                let mut enc = crate::globals::path_encoding(&info.sourceinfo);
                // A frame of builtins/*.rb shows where the Ruby code
                // outside them called in (see `caller_site_outside_builtins`).
                let loc = match crate::globals::is_builtins_path(&info.sourceinfo.path)
                    .then(|| caller_site_outside_builtins(globals, cfp))
                    .flatten()
                {
                    Some((l, source)) => {
                        enc = crate::globals::path_encoding(&source);
                        format!(
                            "{}:{}",
                            crate::globals::display_path(&source),
                            source.get_line(&l)
                        )
                    }
                    None => loc,
                };
                let desc = label(func_id, frame_self);
                // CRuby 3.4+ delimits the label with single quotes
                // ("…:in '<main>'") instead of the legacy backticks;
                // monoruby targets Ruby 4.0 so we follow suit. Keeps
                // `caller_locations` (which regex-parses these
                // strings) able to extract the label.
                v.push(crate::globals::backtrace_line(line(&loc, &desc), enc));
            } else if include_native {
                let desc = label(func_id, frame_self);
                // CRuby renders a C frame at its *call site*: the
                // caller's file and the line of the pc the caller
                // saved into this frame's cont-slot when it made the
                // call. Fall back to `<internal>` when the outer frame
                // isn't a resolvable iseq (invoker boundary).
                // Called from builtins/*.rb, it shows where the Ruby code
                // outside them called in, as a builtins frame does.
                let loc = caller_site_outside_builtins(globals, cfp).map(|(l, source)| {
                    (
                        format!(
                            "{}:{}",
                            crate::globals::display_path(&source),
                            source.get_line(&l)
                        ),
                        crate::globals::path_encoding(&source),
                    )
                });
                v.push(match loc {
                    Some((l, enc)) => crate::globals::backtrace_line(line(&l, &desc), enc),
                    None => crate::globals::backtrace_line(
                        line("<internal>", &desc),
                        crate::value::Encoding::UsAscii,
                    ),
                });
            }
        }
        if let Some(prev_cfp) = prev_cfp {
            inner_cfp = Some(cfp);
            cfp = prev_cfp;
        } else {
            break;
        }
    }
    v
}

#[monoruby_builtin]
fn assert(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let expected = lfp.arg(0);
    let actual = lfp.arg(1);
    eprintln!(
        "expected:{}\nactual  :{}",
        expected.inspect(&globals.store),
        actual.inspect(&globals.store)
    );
    Value::assert_eq(globals, expected, actual);
    Ok(Value::nil())
}

#[monoruby_builtin]
fn dump(vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    crate::runtime::_dump_stacktrace(vm, globals);
    Ok(Value::nil())
}

#[monoruby_builtin]
fn check_stack(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if crate::runtime::_check_stack(vm, globals) {
        crate::runtime::_dump_stacktrace(vm, globals);
    }
    Ok(Value::nil())
}

#[monoruby_builtin]
fn instance_ty(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = lfp.self_val().class();
    let i = if let Some(ty) = globals.store[class_id].instance_ty() {
        ty.get()
    } else {
        0
    };
    Ok(Value::integer(i as _))
}

///
/// ### Kernel.#rand
///
/// - rand(max = 0) -> Integer | Float
/// - rand(range) -> Integer | Float | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/rand.html]
#[monoruby_builtin]
fn rand(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Drawn from the seeded global PRNG, so `srand(n)` makes the
    // sequence repeatable (CRuby: Kernel#rand shares Random::DEFAULT).
    // `rand(nil)` is `rand`.
    let Some(arg0) = lfp.try_arg(0).filter(|v| !v.is_nil()) else {
        return Ok(Value::float(globals.random_float()));
    };
    if let Some(range) = arg0.is_range() {
        let start = range.start();
        let end = range.end();
        let excl = range.exclude_end();
        if start.is_nil() || end.is_nil() {
            return Err(super::random::range_domain_error(globals));
        }
        // Both endpoints Integer (Fixnum or Bignum): an Integer in the
        // range (nil when empty).
        if let Some(span) = super::random::IntSpan::new(start, end, excl) {
            if span.is_empty() {
                return Ok(Value::nil());
            }
            return Ok(globals.random_with_mt(|mt, c| span.draw(mt, c)));
        }
        // Any Float endpoint makes the result a Float in [s, e).
        let to_f = super::random::num_to_f;
        if let (Some(s), Some(e)) = (to_f(start), to_f(end)) {
            if e < s || (excl && e <= s) {
                return Ok(Value::nil());
            }
            if e == s {
                return Ok(Value::float(s));
            }
            // an inclusive float range draws with CRuby's
            // int_pair_to_real_inclusive mapping ([0, 1], both ends)
            let f = if excl {
                globals.random_float()
            } else {
                globals.random_float_inclusive()
            };
            return Ok(Value::float(s + f * (e - s)));
        }
        // Generic endpoints (Time, custom numeric-ish objects): the
        // span comes from `end - start`; a Float span picks a real
        // offset, an Integer-ish span (`#to_int`) an integral one, and
        // the result is `start + offset` so the endpoint type
        // round-trips through its own `#+`.
        let minus = IdentId::get_id("-");
        let plus = IdentId::get_id("+");
        let span_val = vm.invoke_method_inner(globals, minus, end, &[start], None, None)?;
        if let Some(span) = span_val.try_float() {
            if span < 0.0 {
                return Ok(Value::nil());
            }
            let f: f64 = if span == 0.0 {
                0.0
            } else {
                globals.random_float() * span
            };
            return vm.invoke_method_inner(globals, plus, start, &[Value::float(f)], None, None);
        }
        let span_int = if let Some(i) = span_val.try_fixnum() {
            i
        } else {
            let coerced = vm.invoke_method_inner(
                globals,
                IdentId::get_id("to_int"),
                span_val,
                &[],
                None,
                None,
            )?;
            coerced.coerce_to_int_i64(vm, globals)?
        };
        let span = span_int + if excl { 0 } else { 1 };
        if span <= 0 {
            return Ok(Value::nil());
        }
        let r = globals.random_ulong_limited(span as u64 - 1) as i64;
        return vm.invoke_method_inner(globals, plus, start, &[Value::integer(r)], None, None);
    }
    // A Bignum max draws through the multi-word path (CRuby rand_int).
    if let RV::BigInt(b) = arg0.unpack() {
        use num::Signed;
        let b = b.abs();
        if !b.is_zero() {
            return Ok(globals.random_rand_int(&b));
        }
    }
    let i = arg0.coerce_to_int_i64(vm, globals)?;
    if !i.is_zero() {
        let r = globals.random_ulong_limited(i.unsigned_abs() - 1) as i64;
        Ok(Value::integer(r))
    } else {
        Ok(Value::float(globals.random_float()))
    }
}

///
/// ### Kernel.#global_variables
///
/// - global_variables -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/global_variables.html]
#[monoruby_builtin]
fn global_variables(
    _vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let names = globals.gvars.names();
    Ok(Value::array_from_iter(
        names.into_iter().map(Value::symbol),
    ))
}

///
/// ### Kernel.#trace_var
///
/// - trace_var(varname, hook) -> nil
/// - trace_var(varname) { |new_val| ... } -> nil
///
/// Registers a hook (Proc or String command) fired after each
/// assignment to the named global variable.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/trace_var.html]
#[monoruby_builtin]
fn trace_var(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let name = gvar_trace_name(globals, lfp.arg(0))?;
    let cmd: Value = if let Some(bh) = lfp.block() {
        vm.generate_proc(globals, bh, pc)?.into()
    } else {
        match lfp.try_arg(1) {
            Some(v) if !v.is_nil() => v,
            _ => {
                return Err(MonorubyErr::argumenterr(
                    "tried to create Proc object without a block",
                ));
            }
        }
    };
    // `rb_global_entry`: the variable exists from now on, whatever its
    // name (#2159).
    globals.gvars.declare(name);
    globals.gvar_traces.entry(name).or_default().push(cmd);
    Ok(Value::nil())
}

///
/// ### Kernel.#untrace_var
///
/// - untrace_var(varname, hook = nil) -> Array | nil
///
/// Removes the named global variable's trace hooks: all of them
/// (returning the removed commands) when `hook` is nil, otherwise just
/// the given one.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/untrace_var.html]
#[monoruby_builtin]
fn untrace_var(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let name = gvar_trace_name(globals, lfp.arg(0))?;
    if !globals.gvars.is_declared(name) {
        let shown = name.get_name();
        let shown = shown
            .strip_prefix(USER_INTERNAL_GVAR_PREFIX)
            .unwrap_or(&shown);
        return Err(MonorubyErr::nameerr(format!(
            "undefined global variable {shown}"
        )));
    }
    match lfp.try_arg(1).filter(|v| !v.is_nil()) {
        None => {
            let removed = globals.gvar_traces.remove(&name).unwrap_or_default();
            Ok(Value::array_from_vec(removed))
        }
        Some(cmd) => {
            if let Some(cmds) = globals.gvar_traces.get_mut(&name)
                && let Some(pos) = cmds.iter().position(|c| c.id() == cmd.id())
            {
                cmds.remove(pos);
                return Ok(Value::array_from_vec(vec![cmd]));
            }
            Ok(Value::nil())
        }
    }
}

/// Coerce a `trace_var`/`untrace_var` variable name (Symbol or String).
///
/// As `rb_to_id` takes it, any name is a global variable's (#2159), but
/// the interpreter's own entries of the table are named without a `$`
/// and with a leading `/` (`globals::ERRINFO_INTERNAL_GVAR`, the
/// `END { }` gate, ...): a program's name of that shape is moved out of
/// their way under [`USER_INTERNAL_GVAR_PREFIX`], so its hook is on a
/// variable nobody assigns, as it is in CRuby. (The JIT stores `$!`'s
/// save without asking for hooks, so a hook there would fire in the
/// interpreter only.)
fn gvar_trace_name(globals: &mut Globals, v: Value) -> Result<IdentId> {
    let name = v.expect_symbol_or_string(globals)?;
    let s = name.get_name();
    if s.starts_with('/') {
        return Ok(IdentId::get_id_from_string(format!(
            "{USER_INTERNAL_GVAR_PREFIX}{s}"
        )));
    }
    Ok(name)
}

/// See [`gvar_trace_name`]. A name of this shape is listed by no
/// `global_variables`.
const USER_INTERNAL_GVAR_PREFIX: &str = "/user";

///
/// ### Kernel.#Integer
///
/// - Integer(arg, [NOT SUPPORTED] base = 0, [NOT SUPPORTED] exception: true) -> Integer | nil
///

///
/// CRuby's `rb_bool_expected`: a keyword documented as a boolean takes
/// exactly `true` or `false`. A truthiness test would quietly accept
/// `0` and `"false"` — both of which CRuby rejects, naming the value.
///
/// `nil` is spelled out per keyword: `Integer(1, exception: nil)` is an
/// error, while `system("true", exception: nil)` is the default.
///
fn bool_expected(store: &Store, name: &str, v: Value) -> Result<bool> {
    match v.unpack() {
        RV::Bool(b) => Ok(b),
        _ => Err(MonorubyErr::argumenterr(format!(
            "expected true or false as {name}: {}",
            v.inspect(store)
        ))),
    }
}

/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/Integer.html]
#[monoruby_builtin]
fn kernel_integer(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (2).
    let exception = match lfp.try_arg(2) {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };
    let arg0 = lfp.arg(0);
    if arg0.is_fixnum() && lfp.try_arg(1).is_none() {
        return Ok(arg0);
    }
    // `hard` is set around the steps whose errors `exception: false`
    // does not turn into nil on CRuby either: the radix, `to_str` (and
    // what it answers), an ASCII-incompatible String.
    let mut hard = false;
    match kernel_integer_inner(vm, globals, lfp, exception, &mut hard) {
        Ok(v) => Ok(v),
        Err(e) if exception || hard => Err(e),
        Err(_) => Ok(Value::nil()),
    }
}

/// Build a `FloatDomainError` (falls back to `RangeError` if the constant
/// is unavailable).
fn float_domain_error(globals: &Globals, msg: &str) -> MonorubyErr {
    match globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("FloatDomainError"))
        .map(|v| v.as_class_id())
    {
        Some(cid) => MonorubyErr::new(MonorubyErrKind::Other(cid), msg),
        None => MonorubyErr::rangeerr(msg),
    }
}

/// `rb_must_asciicompat`: `Integer()` / `Float()` read ASCII digits,
/// so a string of a non-ASCII-compatible encoding is refused first.
fn kernel_must_ascii_compatible(globals: &Globals, s: &RStringInner) -> Result<()> {
    let enc = s.encoding();
    if enc.is_ascii_compatible() {
        return Ok(());
    }
    Err(MonorubyErr::encoding_compatibility_error_with_store(
        &globals.store,
        format!("ASCII incompatible encoding: {}", enc.name()),
    ))
}

fn kernel_integer_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    exception: bool,
    hard: &mut bool,
) -> Result<Value> {
    let arg0 = lfp.arg(0);
    // nil -> TypeError ("can't convert nil into Integer"), always; under
    // `exception: false` the outer wrapper turns this into nil.
    if arg0.is_nil() {
        return Err(MonorubyErr::typeerr("can't convert nil into Integer"));
    }
    // Optional second argument: explicit `base` (0 = autodetect from
    // the string's prefix; 2..=36 = forced base, with the prefix
    // optional — `Integer("0x42", 16)` is ok but `("0x42", 10)` errors).
    let base = if let Some(b) = lfp.try_arg(1) {
        *hard = true;
        let b = b.num2long(vm, globals)?;
        if b < 0 || b > 36 || b == 1 {
            return Err(MonorubyErr::argumenterr(format!("invalid radix {}", b)));
        }
        *hard = false;
        Some(b as u32)
    } else {
        None
    };
    // With an explicit base only Strings (and #to_str convertibles) are
    // acceptable. Base 0 is "no base": `Integer(5, 0)` is 5, as CRuby's
    // `rb_convert_to_integer` only checks the type for a nonzero base.
    if matches!(base, Some(b) if b != 0) && !matches!(arg0.unpack(), RV::String(_)) {
        *hard = true;
        if let Some(s) = arg0.check_string_type(vm, globals)? {
            let s = s.as_rstring_inner();
            kernel_must_ascii_compatible(globals, s)?;
            *hard = false;
            return parse_kernel_integer(s.check_utf8()?, base.unwrap_or(0));
        }
        *hard = false;
        return Err(MonorubyErr::argumenterr(
            "base specified for non string value",
        ));
    }
    match arg0.unpack() {
        RV::Fixnum(num) => return Ok(Value::integer(num)),
        RV::BigInt(num) => return Ok(Value::bigint(num.clone())),
        RV::Float(num) => {
            if num.is_nan() {
                return Err(float_domain_error(globals, "NaN"));
            }
            if num.is_infinite() {
                return Err(float_domain_error(
                    globals,
                    if num < 0.0 { "-Infinity" } else { "Infinity" },
                ));
            }
            let t = num.trunc();
            if t >= i64::MIN as f64 && t <= i64::MAX as f64 {
                return Ok(Value::integer(t as i64));
            }
            // Out of Fixnum range: exact conversion through BigInt.
            use num::bigint::ToBigInt;
            return Ok(Value::bigint(t.to_bigint().unwrap()));
        }
        RV::String(b) => {
            *hard = true;
            kernel_must_ascii_compatible(globals, b)?;
            *hard = false;
            let s = b.check_utf8()?;
            return parse_kernel_integer(s, base.unwrap_or(0));
        }
        _ => {}
    };
    // `rb_convert_to_integer`: `to_int` is tried under `rb_protect`, so
    // whatever it raises is dropped and the other conversions follow; a
    // non-Integer answer is passed over the same way.
    match crate::coerce::check_funcall(vm, globals, arg0, IdentId::TO_INT) {
        Ok(Some(result)) if result.is_integer() => {
            return Ok(result);
        }
        Ok(_) => {}
        Err(e) if swallowed_by_protect(&e) => {}
        Err(e) => return Err(e),
    }
    // Then #to_str (`rb_check_string_type`: a non-String answer other
    // than nil is a TypeError) — preferred over #to_i.
    *hard = true;
    if let Some(s) = arg0.check_string_type(vm, globals)? {
        let s = s.as_rstring_inner();
        kernel_must_ascii_compatible(globals, s)?;
        *hard = false;
        return parse_kernel_integer(s.check_utf8()?, 0);
    }
    *hard = false;
    // `to_i`, also asked with `rb_check_funcall` (a `respond_to?` of the
    // object's own can refuse it). Under `exception: false` it is
    // protected like `to_int`, and anything but an Integer is nil.
    let to_i = crate::coerce::check_funcall(vm, globals, arg0, IdentId::get_id("to_i"));
    if !exception {
        return Ok(match to_i {
            Ok(Some(r)) if r.is_integer() => r,
            Ok(_) => Value::nil(),
            Err(e) if swallowed_by_protect(&e) => Value::nil(),
            Err(e) => return Err(e),
        });
    }
    match to_i? {
        Some(result) if result.is_integer() => Ok(result),
        Some(result) => Err(MonorubyErr::typeerr(format!(
            "can't convert {} to Integer ({}#to_i gives {})",
            arg0.get_real_class_name(globals),
            arg0.get_real_class_name(globals),
            result.get_real_class_name(globals),
        ))),
        None => Err(MonorubyErr::typeerr(format!(
            "can't convert {} into Integer",
            arg0.builtin_class_name(globals),
        ))),
    }
}

/// What `rb_protect` stops: an exception and a `throw` (CRuby drops
/// both). The frame-bound unwinds (`return` / `break` / `retry` /
/// `redo`), a fiber kill and a fatal error pass through.
fn swallowed_by_protect(e: &MonorubyErr) -> bool {
    !matches!(
        e.kind,
        MonorubyErrKind::MethodReturn(..)
            | MonorubyErrKind::BlockBreak(..)
            | MonorubyErrKind::Retry
            | MonorubyErrKind::JitReenter
            | MonorubyErrKind::Redo
            | MonorubyErrKind::FiberKill
            | MonorubyErrKind::Fatal
    )
}

/// Parse `s` as an integer literal the way `Kernel#Integer(s, base)`
/// does. `base` may be 0 (auto-detect from a `0x`/`0b`/`0o`/`0d`
/// prefix or a leading `0`) or a value in `2..=36`. Returns the same
/// `ArgumentError` shape CRuby produces (the message embeds the
/// original input, quoted).
pub(crate) fn parse_kernel_integer(s: &str, given_base: u32) -> Result<Value> {
    let raw = s;
    let invalid = || MonorubyErr::argumenterr(format!("invalid value for Integer(): \"{}\"", raw));
    // CRuby trims leading/trailing whitespace.
    let trimmed = s.trim();
    if trimmed.is_empty() {
        return Err(invalid());
    }
    let bytes = trimmed.as_bytes();
    let mut i = 0;
    // Sign.
    let neg = match bytes[i] {
        b'+' => {
            i += 1;
            false
        }
        b'-' => {
            i += 1;
            true
        }
        _ => false,
    };
    if i >= bytes.len() {
        return Err(invalid());
    }
    // Prefix detection. When `given_base == 0`, infer from the prefix
    // (or a leading `0` ⇒ octal). When `given_base != 0`, accept a
    // matching prefix and reject a conflicting one.
    let (effective_base, mut digits_start) = detect_base(&bytes[i..], given_base, &invalid)?;
    digits_start += i;
    let digits = &bytes[digits_start..];
    if digits.is_empty() {
        return Err(invalid());
    }
    // Walk digits, allowing underscore as a digit-separator (must
    // appear strictly between two digit characters).
    let mut acc_str = String::with_capacity(digits.len());
    let mut prev_was_digit = false;
    for (idx, &b) in digits.iter().enumerate() {
        if b == b'_' {
            // `_` is illegal at the start, at the end, or right after
            // another `_`.
            if !prev_was_digit || idx + 1 == digits.len() {
                return Err(invalid());
            }
            prev_was_digit = false;
            continue;
        }
        if !is_digit_for_base(b, effective_base) {
            return Err(invalid());
        }
        acc_str.push(b as char);
        prev_was_digit = true;
    }
    if acc_str.is_empty() {
        return Err(invalid());
    }
    // Try i64 first; fall back to BigInt for values that overflow.
    if let Ok(n) = i64::from_str_radix(&acc_str, effective_base) {
        let signed = if neg { -n } else { n };
        return Ok(Value::integer(signed));
    }
    let big = num::BigInt::parse_bytes(acc_str.as_bytes(), effective_base).ok_or_else(invalid)?;
    let signed = if neg { -big } else { big };
    Ok(Value::bigint(signed))
}

fn detect_base(
    bytes: &[u8],
    given_base: u32,
    invalid: &dyn Fn() -> MonorubyErr,
) -> Result<(u32, usize)> {
    // Look at the leading two bytes for `0X`-style prefixes.
    let prefix_base = if bytes.len() >= 2 && bytes[0] == b'0' {
        match bytes[1] {
            b'x' | b'X' => Some((16, 2)),
            b'b' | b'B' => Some((2, 2)),
            b'o' | b'O' => Some((8, 2)),
            b'd' | b'D' => Some((10, 2)),
            _ => None,
        }
    } else {
        None
    };
    match (given_base, prefix_base) {
        (0, Some((b, off))) => Ok((b, off)),
        // Leading `0` followed by digit(s) → octal under autodetect.
        (0, None) if bytes.len() >= 2 && bytes[0] == b'0' && bytes[1].is_ascii_digit() => {
            Ok((8, 1))
        }
        (0, None) => Ok((10, 0)),
        (b, Some((pb, off))) if b == pb => Ok((b, off)),
        (_, Some(_)) => Err(invalid()),
        (b, None) => Ok((b, 0)),
    }
}

fn is_digit_for_base(b: u8, base: u32) -> bool {
    let d = match b {
        b'0'..=b'9' => (b - b'0') as u32,
        b'a'..=b'z' => (b - b'a' + 10) as u32,
        b'A'..=b'Z' => (b - b'A' + 10) as u32,
        _ => return false,
    };
    d < base
}

/// Parse `s` as `Kernel#Float(s)` does. Handles:
///   - Optional leading/trailing whitespace, sign.
///   - Optional `0x`/`0X` prefix → hex float
///     (`0xH.HHHpEXP`, with `p`/`P` mandatory if there's a fraction).
///   - Decimal float `D.D[eE][+-]?D` with `_` allowed only between
///     two digit characters.
///   - Trailing characters / underscores at boundaries / consecutive
///     underscores / `nan` / `inf` are rejected (CRuby behavior).
///
/// On any structural problem returns `ArgumentError("invalid value
/// for Float(): \"...\"")` with the original input quoted.
pub(crate) fn parse_kernel_float(s: &str) -> Result<Value> {
    let raw = s;
    let invalid = || MonorubyErr::argumenterr(format!("invalid value for Float(): \"{}\"", raw));
    let trimmed = s.trim();
    if trimmed.is_empty() {
        return Err(invalid());
    }
    let bytes = trimmed.as_bytes();
    let mut i = 0;
    let neg = match bytes[i] {
        b'+' => {
            i += 1;
            false
        }
        b'-' => {
            i += 1;
            true
        }
        _ => false,
    };
    if i >= bytes.len() {
        return Err(invalid());
    }
    // Hex prefix branch.
    if bytes.len() >= i + 2 && bytes[i] == b'0' && (bytes[i + 1] == b'x' || bytes[i + 1] == b'X') {
        let payload = strip_underscores(&bytes[i + 2..], true, &invalid)?;
        let f = parse_hex_float(&payload).ok_or_else(invalid)?;
        return Ok(Value::float(if neg { -f } else { f }));
    }
    // Decimal branch.
    let payload = strip_underscores(&bytes[i..], false, &invalid)?;
    let s = std::str::from_utf8(&payload).map_err(|_| invalid())?;
    // Reject CRuby-rejected forms that Rust's parser would accept.
    if s.is_empty()
        || s == "."
        || s.eq_ignore_ascii_case("nan")
        || s.eq_ignore_ascii_case("inf")
        || s.eq_ignore_ascii_case("infinity")
    {
        return Err(invalid());
    }
    // CRuby allows a trailing `.` (e.g. `"10."`) but Rust's `f64::from_str`
    // does too, so no special handling needed.
    let f: f64 = s.parse().map_err(|_| invalid())?;
    // Reaching here, the literal `nan`/`inf`/`infinity` spellings were
    // already rejected, so a non-finite result is numeric overflow of a
    // valid literal (e.g. `"2e1000"`) which CRuby maps to Infinity.
    if f.is_nan() {
        return Err(invalid());
    }
    Ok(Value::float(if neg { -f } else { f }))
}

/// Strip underscores from a digit run, validating that each `_` sits
/// strictly between two digit characters. For a decimal payload only
/// `0-9` count as digits (so `2e_100`, `2_e100`, `0x1p_3` are rejected);
/// for a hex-float mantissa `0-9a-fA-F` count.
fn strip_underscores(
    bytes: &[u8],
    hex: bool,
    invalid: &dyn Fn() -> MonorubyErr,
) -> Result<Vec<u8>> {
    let mut out = Vec::with_capacity(bytes.len());
    let is_digit = |b: u8| {
        if hex {
            b.is_ascii_hexdigit()
        } else {
            b.is_ascii_digit()
        }
    };
    for (i, &b) in bytes.iter().enumerate() {
        if b == b'_' {
            let prev_ok = i > 0 && is_digit(bytes[i - 1]);
            let next_ok = i + 1 < bytes.len() && is_digit(bytes[i + 1]);
            if !prev_ok || !next_ok {
                return Err(invalid());
            }
            continue;
        }
        out.push(b);
    }
    Ok(out)
}

/// Parse a hex float of the form `H.HHH[pE]` (e.g. `0xA`, `0xA.B`,
/// `0x1.8p+3`). The leading `0x` has already been consumed.
fn parse_hex_float(bytes: &[u8]) -> Option<f64> {
    if bytes.is_empty() {
        return None;
    }
    let s = std::str::from_utf8(bytes).ok()?;
    let (mantissa_part, exp_part) = match s.find(|c: char| c == 'p' || c == 'P') {
        Some(idx) => (&s[..idx], Some(&s[idx + 1..])),
        None => (s, None),
    };
    if mantissa_part.is_empty() {
        return None;
    }
    let (int_part, frac_part) = match mantissa_part.find('.') {
        Some(idx) => (&mantissa_part[..idx], Some(&mantissa_part[idx + 1..])),
        None => (mantissa_part, None),
    };
    if int_part.is_empty() && frac_part.map(|f| f.is_empty()).unwrap_or(true) {
        return None;
    }
    if !int_part.is_empty() && !int_part.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    if let Some(f) = frac_part {
        if !f.is_empty() && !f.bytes().all(|b| b.is_ascii_hexdigit()) {
            return None;
        }
    }
    let mut value: f64 = 0.0;
    for b in int_part.bytes() {
        value = value * 16.0 + hex_digit_value(b)? as f64;
    }
    if let Some(frac) = frac_part {
        let mut scale = 1.0 / 16.0;
        for b in frac.bytes() {
            value += hex_digit_value(b)? as f64 * scale;
            scale /= 16.0;
        }
    }
    if let Some(e) = exp_part {
        let (esign, edigits) = match e.as_bytes().first() {
            Some(&b'+') => (1.0, &e[1..]),
            Some(&b'-') => (-1.0, &e[1..]),
            _ => (1.0, e),
        };
        if edigits.is_empty() || !edigits.bytes().all(|b| b.is_ascii_digit()) {
            return None;
        }
        let exp: i32 = edigits.parse().ok()?;
        value *= 2f64.powi(exp * esign as i32);
    }
    Some(value)
}

fn hex_digit_value(b: u8) -> Option<u32> {
    match b {
        b'0'..=b'9' => Some((b - b'0') as u32),
        b'a'..=b'f' => Some((b - b'a' + 10) as u32),
        b'A'..=b'F' => Some((b - b'A' + 10) as u32),
        _ => None,
    }
}

///
/// ### Kernel.#Float
///
/// - Float(arg, [NOT SUPPORTED] exception: true) -> Float | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/Float.html]
#[monoruby_builtin]
fn kernel_float(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (1).
    let exception = match lfp.try_arg(1) {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };
    match kernel_float_inner(vm, globals, lfp) {
        Ok(v) => Ok(v),
        Err(e) => {
            if exception {
                Err(e)
            } else {
                Ok(Value::nil())
            }
        }
    }
}

fn kernel_float_inner(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Value> {
    let arg0 = lfp.arg(0);
    if arg0.is_nil() {
        return Err(MonorubyErr::typeerr("can't convert nil into Float"));
    }
    match arg0.unpack() {
        RV::Fixnum(num) => return Ok(Value::float(num as f64)),
        RV::BigInt(num) => return Ok(Value::float(num.to_f64().unwrap())),
        // Return the argument itself: `Float(nan).equal?(nan)` holds in
        // CRuby (identity is preserved for Float inputs).
        RV::Float(_) => return Ok(arg0),
        RV::String(b) => {
            kernel_must_ascii_compatible(globals, b)?;
            let s = b.to_str()?;
            return parse_kernel_float(&s);
        }
        _ => {}
    };
    // Try to_f coercion. CRuby requires `#to_f` to return a Float; an
    // Integer (or anything else) is a TypeError. The result object is
    // returned as-is (identity preserved).
    if let Some(result) = crate::coerce::check_funcall(vm, globals, arg0, IdentId::TO_F)? {
        match result.unpack() {
            RV::Float(_) => return Ok(result),
            _ => {
                return Err(MonorubyErr::cant_convert_error_f(globals, arg0, result));
            }
        }
    }
    Err(MonorubyErr::cant_convert_into_float(globals, arg0))
}

///
/// ### Kernel.#Complex
///
/// - Complex(r, i = 0, [NOT SUPPORTED] exception: true) -> Complex | nil
/// - [NOT SUPPORTED] Complex(s, exception: true) -> Complex | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/Complex.html]
#[monoruby_builtin]
fn kernel_complex(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (2).
    let exception = match lfp.try_arg(2) {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };
    let arg0 = lfp.arg(0);
    let arg1 = lfp.try_arg(1);

    // nil argument -> TypeError, always raised (even with exception: false).
    if arg0.is_nil() || arg1.map_or(false, |v| v.is_nil()) {
        if exception {
            return Err(MonorubyErr::typeerr("can't convert nil into Complex"));
        }
        return Ok(Value::nil());
    }

    // Single String argument: parse it. Parse errors are ArgumentError /
    // Encoding::CompatibilityError. With `exception: false`, the
    // Encoding::CompatibilityError is still raised but ArgumentError is
    // swallowed (-> nil).
    if arg1.is_none() {
        if let RV::String(b) = arg0.unpack() {
            return match parse_complex_string(globals, b) {
                Ok(v) => Ok(v),
                Err(e) => {
                    if exception || e.kind() != &MonorubyErrKind::Arguments {
                        Err(e)
                    } else {
                        Ok(Value::nil())
                    }
                }
            };
        }
    }

    // `nucomp_convert`: with two arguments a String one is parsed first
    // (`Complex("1", "2")` is `(1+2i)`, `Complex(1, "2i")` is `(-1+0i)`),
    // and a Complex whose imaginary part is an exact zero stands for its
    // real part. The parsed values are referenced by nothing but these
    // locals, so they are rooted across the dispatches below.
    if let Some(a1) = arg1
        && (arg0.is_rstring_inner().is_some() || a1.is_rstring_inner().is_some())
    {
        let mut parts = [arg0, a1];
        for part in &mut parts {
            let RV::String(b) = part.unpack() else {
                continue;
            };
            let parsed = match parse_complex_string(globals, b) {
                Ok(v) => v,
                Err(e) if exception || e.kind() != &MonorubyErrKind::Arguments => return Err(e),
                Err(_) => return Ok(Value::nil()),
            };
            *part = match parsed.try_complex() {
                Some(c) if !matches!(c.im().get().unpack(), RV::Float(_)) && c.im().is_zero() => {
                    c.re().get()
                }
                _ => parsed,
            };
        }
        let [re, im] = parts;
        return vm.with_temp_scope(|vm| {
            vm.temp_push(re);
            vm.temp_push(im);
            complex_convert(vm, globals, re, Some(im), exception)
        });
    }
    complex_convert(vm, globals, arg0, arg1, exception)
}

/// `Kernel#Complex` once nil and String arguments are dealt with.
fn complex_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Option<Value>,
    exception: bool,
) -> Result<Value> {
    // When a second argument is present, evaluate it first: a non-Numeric
    // second argument is always swallowable with `exception: false`
    // (`Complex(0, :sym, exception: false)` -> nil), whereas a non-Numeric
    // first argument paired with a *Numeric* second argument always raises
    // (`Complex(:sym, 0, exception: false)` -> TypeError "not a real").
    if let Some(i) = arg1 {
        // A non-real numeric component (a Complex, or a Numeric whose
        // `real?` is false) composes arithmetically through dispatch:
        // `n1 + n2 * Complex(0, 1)` (CRuby).
        let re_realness = numeric_is_real(vm, globals, arg0)?;
        let im_realness = numeric_is_real(vm, globals, i)?;
        if re_realness == Some(false) || im_realness == Some(false) {
            let unit = Value::complex(Real::from(0i64), Real::from(1i64));
            let prod = vm.invoke_method_inner(
                globals,
                IdentId::get_id("*"),
                i,
                &[unit],
                None,
                None,
            )?;
            return vm.invoke_method_inner(
                globals,
                IdentId::get_id("+"),
                arg0,
                &[prod],
                None,
                None,
            );
        }
        let im = match real_for_complex(vm, globals, i)? {
            Some(i) => i,
            None => {
                if exception {
                    return Err(MonorubyErr::typeerr("not a real"));
                }
                return Ok(Value::nil());
            }
        };
        let re = match real_for_complex(vm, globals, arg0)? {
            Some(r) => r,
            None => {
                // A non-numeric *String* component is swallowable with
                // `exception: false`; a non-String non-numeric first
                // argument always raises (CRuby).
                if !exception && matches!(arg0.unpack(), RV::String(_)) {
                    return Ok(Value::nil());
                }
                return Err(MonorubyErr::typeerr("not a real"));
            }
        };
        return Ok(Value::complex(re, im));
    }

    // A single Complex — or a Numeric that says it is not real — passes
    // through unchanged (CRuby).
    if arg0.try_complex().is_some() {
        return Ok(arg0);
    }
    if numeric_is_real(vm, globals, arg0)? == Some(false) {
        return Ok(arg0);
    }
    let r = match real_for_complex(vm, globals, arg0)? {
        Some(r) => r,
        None => {
            // Single non-Numeric argument: try #to_c coercion.
            let to_c_id = IdentId::get_id("to_c");
            if let Some(func_id) = globals.check_method(arg0, to_c_id) {
                let result = vm.invoke_func_inner(globals, func_id, arg0, &[], None, None)?;
                if result.try_complex().is_some() {
                    return Ok(result);
                }
            }
            // Single non-Numeric, no usable #to_c: swallowable.
            if exception {
                return Err(MonorubyErr::typeerr(format!(
                    "can't convert {} into Complex",
                    arg0.builtin_class_name(globals)
                )));
            }
            return Ok(Value::nil());
        }
    };
    Ok(Value::complex(r, Real::zero()))
}

/// Whether `v` is a real number: `Some(true)` for the standard reals,
/// `Some(false)` for a Complex or a Numeric whose dispatched `#real?` is
/// falsy, `None` when `v` is not numeric at all (so no `#real?` is sent to
/// arbitrary objects).
fn numeric_is_real(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Option<bool>> {
    match v.unpack() {
        RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_) => Ok(Some(true)),
        _ if v.try_rational().is_some() => Ok(Some(true)),
        _ if v.try_complex().is_some() => Ok(Some(false)),
        _ => {
            let numeric_id = IdentId::get_id("Numeric");
            if let Some(numeric) = globals
                .store
                .get_constant_noautoload(OBJECT_CLASS, numeric_id)
                .map(|c| c.as_class_id())
                && v.is_kind_of(&globals.store, numeric)
            {
                let res = vm.invoke_method_inner(
                    globals,
                    IdentId::get_id("real?"),
                    v,
                    &[],
                    None,
                    None,
                )?;
                return Ok(Some(res.as_bool()));
            }
            Ok(None)
        }
    }
}

/// Convert `v` into a `Real` suitable for a Complex component, returning
/// `Ok(None)` when `v` is not a numeric (so the caller can decide between
/// `#to_c` coercion and a `TypeError`).
fn real_for_complex(_vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Option<Real>> {
    match v.unpack() {
        RV::Fixnum(i) => Ok(Some(Real::from(i))),
        RV::BigInt(b) => Ok(Some(Real::from(b.clone()))),
        RV::Float(f) => Ok(Some(Real::from(f))),
        RV::String(b) => {
            // A numeric string component is accepted; a non-numeric string
            // is reported as `None` so the caller raises the right error.
            match parse_complex_string(globals, b) {
                Ok(parsed) => Ok(Some(Real::try_from(globals, parsed)?)),
                Err(e) => {
                    // Encoding::CompatibilityError must still propagate.
                    if e.kind() == &MonorubyErrKind::Arguments {
                        Ok(None)
                    } else {
                        Err(e)
                    }
                }
            }
        }
        _ => {
            if v.try_rational().is_some() {
                return Ok(Some(Real::try_from(globals, v)?));
            }
            let numeric_id = IdentId::get_id("Numeric");
            if let Some(numeric) = globals
                .store
                .get_constant_noautoload(OBJECT_CLASS, numeric_id)
                .map(|c| c.as_class_id())
            {
                if v.is_kind_of(&globals.store, numeric) {
                    return Ok(Some(Real::try_from(globals, v)?));
                }
            }
            Ok(None)
        }
    }
}

/// Parse a Ruby `String` value as a Complex, the way `Kernel#Complex(str)`
/// does. Raises `ArgumentError`/`TypeError`/`Encoding::CompatibilityError`
/// on invalid input.
fn parse_complex_string(globals: &mut Globals, b: &RStringInner) -> Result<Value> {
    // ASCII-incompatible encodings raise Encoding::CompatibilityError.
    if !b.encoding().is_ascii_compatible() {
        return Err(MonorubyErr::encoding_compatibility_error_with_store(
            &globals.store,
            format!("ASCII incompatible encoding: {}", b.encoding().name()),
        ));
    }
    let s = b.check_utf8()?;
    let original = s;
    if s.bytes().any(|c| c == 0) {
        return Err(MonorubyErr::argumenterr("string contains null byte"));
    }
    match parse_complex_literal(s) {
        Some((re, im)) => {
            let re = Real::try_from(globals, re)?;
            let im = Real::try_from(globals, im)?;
            Ok(Value::complex(re, im))
        }
        None => Err(MonorubyErr::argumenterr(format!(
            "invalid value for convert(): {:?}",
            original
        ))),
    }
}

/// Parse a complex literal string into `(real, imaginary)` `Value`s.
/// Returns `None` for any unrecognised / garbage input.
fn parse_complex_literal(s: &str) -> Option<(Value, Value)> {
    let s = s.trim_matches(|c: char| c == ' ' || c == '\t' || c == '\n' || c == '\r');
    if s.is_empty() {
        return Some((Value::integer(0), Value::integer(0)));
    }
    // Reject sequences of consecutive underscores and leading/trailing `_`.
    let bytes = s.as_bytes();
    for (idx, &c) in bytes.iter().enumerate() {
        if c == b'_' {
            // `_` must be surrounded by digits.
            let prev_digit = idx > 0 && bytes[idx - 1].is_ascii_digit();
            let next_digit = idx + 1 < bytes.len() && bytes[idx + 1].is_ascii_digit();
            if !prev_digit || !next_digit {
                return None;
            }
        }
    }
    let s: String = s.chars().filter(|&c| c != '_').collect();
    let s = s.as_str();

    // Polar form: `m@a`.
    if let Some(at) = s.find('@') {
        let m = parse_complex_component(&s[..at])?;
        let a = parse_complex_component(&s[at + 1..])?;
        let m = value_to_f64(m);
        let a = value_to_f64(a);
        let re = m * a.cos();
        let im = m * a.sin();
        return Some((complex_real_value(re), complex_real_value(im)));
    }

    // Normalise imaginary unit characters.
    let has_imag = s.ends_with(['i', 'I', 'j', 'J']);
    if has_imag {
        let body = &s[..s.len() - 1];
        if body.is_empty() {
            return Some((Value::integer(0), Value::integer(1)));
        }
        if body == "+" {
            return Some((Value::integer(0), Value::integer(1)));
        }
        if body == "-" {
            return Some((Value::integer(0), Value::integer(-1)));
        }
        // Split into `real` + `imag` on a top-level sign that is not part
        // of an exponent.
        if let Some(pos) = find_complex_sign_split(body) {
            let real_str = &body[..pos];
            let imag_str = &body[pos..];
            let re = parse_complex_component(real_str)?;
            let im = if imag_str == "+" {
                Value::integer(1)
            } else if imag_str == "-" {
                Value::integer(-1)
            } else {
                parse_complex_component(imag_str)?
            };
            return Some((re, im));
        }
        // Pure imaginary.
        let im = parse_complex_component(body)?;
        return Some((Value::integer(0), im));
    }

    // Pure real.
    let re = parse_complex_component(s)?;
    Some((re, Value::integer(0)))
}

/// Find the index of a `+`/`-` separating the real and imaginary parts,
/// skipping a leading sign and exponent signs.
fn find_complex_sign_split(s: &str) -> Option<usize> {
    let bytes = s.as_bytes();
    let mut i = bytes.len();
    while i > 0 {
        i -= 1;
        if (bytes[i] == b'+' || bytes[i] == b'-') && i > 0 {
            if bytes[i - 1] == b'e' || bytes[i - 1] == b'E' {
                continue;
            }
            return Some(i);
        }
    }
    None
}

/// Parse a single real component: an integer, float, or `a/b` rational.
/// Returns `None` for garbage (including `Infinity`/`NaN`).
fn parse_complex_component(s: &str) -> Option<Value> {
    let s = s.trim();
    if s.is_empty() {
        return None;
    }
    // Rational `a/b`.
    if let Some(slash) = s.find('/') {
        let num = s[..slash].trim();
        let den = s[slash + 1..].trim();
        let n: i64 = parse_strict_int(num)?;
        let d: i64 = parse_strict_int(den)?;
        if d == 0 {
            return None;
        }
        return Some(Value::rational_from_inner(RationalInner::new(n, d)));
    }
    // Float (contains `.`, `e`, or `E`).
    if s.contains('.') || s.contains('e') || s.contains('E') {
        let f: f64 = s.parse().ok()?;
        if !f.is_finite() {
            return None;
        }
        return Some(Value::float(f));
    }
    // Integer.
    let n: i64 = parse_strict_int(s)?;
    Some(Value::integer(n))
}

/// Parse a strict optionally-signed decimal integer. Rejects empty and
/// any non-digit characters.
fn parse_strict_int(s: &str) -> Option<i64> {
    let s = s.trim();
    if s.is_empty() {
        return None;
    }
    let (neg, digits) = match s.strip_prefix('-') {
        Some(rest) => (true, rest),
        None => (false, s.strip_prefix('+').unwrap_or(s)),
    };
    if digits.is_empty() || !digits.bytes().all(|c| c.is_ascii_digit()) {
        return None;
    }
    let v: i64 = digits.parse().ok()?;
    Some(if neg { -v } else { v })
}

fn value_to_f64(v: Value) -> f64 {
    match v.unpack() {
        RV::Fixnum(i) => i as f64,
        RV::BigInt(b) => b.to_f64().unwrap_or(0.0),
        RV::Float(f) => f,
        _ => v.try_rational().map_or(0.0, |r| r.to_f()),
    }
}

fn complex_real_value(f: f64) -> Value {
    if f == (f as i64) as f64 && f.is_finite() {
        Value::integer(f as i64)
    } else {
        Value::float(f)
    }
}

///
/// ### Kernel.#Rational
///
/// - Rational(a, b = 1, exception: true) -> Rational | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/Rational.html]
#[monoruby_builtin]
fn kernel_rational(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (2).
    let exception = match lfp.try_arg(2) {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };
    match kernel_rational_inner(vm, globals, lfp) {
        Ok(v) => Ok(v),
        Err(e) => {
            if exception {
                Err(e)
            } else {
                Ok(Value::nil())
            }
        }
    }
}

fn kernel_rational_inner(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Value> {
    let a = lfp.arg(0);
    if let Some(b) = lfp.try_arg(1) {
        // Two-argument form: Rational(a, b)
        if a.is_nil() || b.is_nil() {
            return Err(rational_type_error(
                globals,
                if a.is_nil() { a } else { b },
            ));
        }
        // A Complex with non-zero imaginary part in either slot falls
        // back to real division (CRuby nurat_convert), producing the
        // Complex quotient; an exactly-real Complex contributes its
        // real part.
        if (a.try_complex().is_some() && complex_exact_real(a).is_none())
            || (b.try_complex().is_some() && complex_exact_real(b).is_none())
        {
            return vm.invoke_method_inner(globals, IdentId::get_id("/"), a, &[b], None, None);
        }
        let a = complex_exact_real(a).unwrap_or(a);
        let b = complex_exact_real(b).unwrap_or(b);
        let ar = val_to_rational(vm, globals, a)?;
        let br = val_to_rational(vm, globals, b)?;
        Ok(Value::rational_from_inner(ar.div(&br)?))
    } else {
        rational_from_value(vm, globals, a)
    }
}

/// One-argument `Kernel#Rational` conversion.
fn rational_from_value(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    if let Some(r) = v.try_rational() {
        return Ok(Value::rational_from_inner(r.clone()));
    }
    if v.is_nil() {
        return Err(rational_type_error(globals, v));
    }
    if let Some(c) = v.try_complex() {
        return match complex_exact_real(v) {
            Some(re) => rational_from_value(vm, globals, re),
            None => Err(MonorubyErr::rangeerr(format!(
                "can't convert {} into Rational",
                c.to_s_str(&globals.store)
            ))),
        };
    }
    match v.unpack() {
        RV::Fixnum(i) => Ok(Value::rational_from_inner(RationalInner::new(i, 1))),
        RV::BigInt(b) => Ok(Value::rational_from_inner(RationalInner::new(b.clone(), 1))),
        RV::Float(f) => {
            if f.is_nan() {
                return Err(MonorubyErr::rangeerr("can't convert NaN into Rational"));
            }
            if f.is_infinite() {
                return Err(MonorubyErr::rangeerr(
                    "can't convert Infinity into Rational",
                ));
            }
            Ok(Value::rational_from_inner(RationalInner::from_f64(f)))
        }
        // Strings go through the strict parser (`Rational("abc")` is an
        // ArgumentError, not `String#to_r`'s permissive 0).
        RV::String(b) => Ok(Value::rational_from_inner(rational_from_str(&b.to_str()?)?)),
        _ => {
            // CRuby nurat_convert: #to_r when present — a non-Rational
            // result is an immediate TypeError, never a fallthrough —
            // and #to_int only for objects with no #to_r at all. An
            // exception raised inside #to_int surfaces as the TypeError.
            if let Some(result) =
                crate::coerce::check_funcall(vm, globals, v, IdentId::get_id("to_r"))?
            {
                if result.try_rational().is_some() {
                    return Ok(result);
                }
                return Err(bad_to_r_error(globals, v, result));
            }
            if let Ok(Some(result)) = crate::coerce::check_funcall(vm, globals, v, IdentId::TO_INT)
            {
                if let Some(i) = result.try_fixnum() {
                    return Ok(Value::rational_from_inner(RationalInner::new(i, 1)));
                }
                return Err(rational_type_error(globals, v));
            }
            Err(rational_type_error(globals, v))
        }
    }
}

/// CRuby's rational-literal parser, shared by `Rational(String)`
/// (strict) and `String#to_r` (permissive): optional whitespace,
/// `[+-]? (digits[_digits]* (.digits?)? | .digits) ([eE][+-]?digits)?`,
/// optionally `/` and an unsigned number of the same form. In strict
/// mode any trailing garbage rejects the whole string (the caller
/// raises ArgumentError); in permissive mode the longest valid prefix
/// wins, backtracking over a half-consumed `/`, `.` or exponent
/// (`"1/x".to_r == 1r`). Returns the unnormalized pair; a zero
/// denominator (`"1/0"`) is the caller's ZeroDivisionError, and `None`
/// means no number at all (permissive callers use 0).
pub(crate) fn parse_rational_str(s: &str, strict: bool) -> Option<(num::BigInt, num::BigInt)> {
    use num::BigInt;
    struct P<'a> {
        b: &'a [u8],
        i: usize,
    }
    impl P<'_> {
        fn peek(&self) -> Option<u8> {
            self.b.get(self.i).copied()
        }
        fn peek2(&self) -> Option<u8> {
            self.b.get(self.i + 1).copied()
        }
    }

    fn digits(p: &mut P) -> Option<String> {
        let mut out = String::new();
        loop {
            match p.peek() {
                Some(c) if c.is_ascii_digit() => {
                    out.push(c as char);
                    p.i += 1;
                }
                // `_` only between digits (lookahead keeps `"1_x"`
                // parseable as `1` + garbage).
                Some(b'_')
                    if !out.is_empty() && p.peek2().is_some_and(|c| c.is_ascii_digit()) =>
                {
                    p.i += 1;
                }
                _ => break,
            }
        }
        if out.is_empty() { None } else { Some(out) }
    }

    fn number(p: &mut P, allow_sign: bool) -> Option<(BigInt, BigInt)> {
        let start = p.i;
        let neg = match p.peek() {
            Some(b'+') if allow_sign => {
                p.i += 1;
                false
            }
            Some(b'-') if allow_sign => {
                p.i += 1;
                true
            }
            _ => false,
        };
        let int_part = digits(p);
        let mut num: BigInt = match &int_part {
            Some(d) => d.parse().ok()?,
            None => BigInt::from(0),
        };
        let mut den = BigInt::from(1);
        let mut have = int_part.is_some();
        if p.peek() == Some(b'.') {
            let dot = p.i;
            p.i += 1;
            match digits(p) {
                Some(frac) => {
                    let scale = BigInt::from(10).pow(frac.len() as u32);
                    num = num * &scale + frac.parse::<BigInt>().ok()?;
                    den *= scale;
                    have = true;
                }
                // A trailing dot after digits (`"3."`) is allowed; a
                // lone dot is not a number.
                None if int_part.is_some() => {}
                None => p.i = dot,
            }
        }
        if !have {
            p.i = start;
            return None;
        }
        if matches!(p.peek(), Some(b'e') | Some(b'E')) {
            let epos = p.i;
            p.i += 1;
            let eneg = match p.peek() {
                Some(b'+') => {
                    p.i += 1;
                    false
                }
                Some(b'-') => {
                    p.i += 1;
                    true
                }
                _ => false,
            };
            match digits(&mut *p).and_then(|d| d.parse::<u32>().ok()) {
                Some(e) => {
                    let pw = BigInt::from(10).pow(e);
                    if eneg {
                        den *= pw;
                    } else {
                        num *= pw;
                    }
                }
                // `"1e"` / `"1ex"`: the exponent is garbage.
                None => p.i = epos,
            }
        }
        if neg {
            num = -num;
        }
        Some((num, den))
    }

    let s = s.trim();
    let mut p = P { b: s.as_bytes(), i: 0 };
    let (mut num, mut den) = number(&mut p, true)?;
    if p.peek() == Some(b'/') {
        let slash = p.i;
        p.i += 1;
        match number(&mut p, false) {
            Some((dn, dd)) => {
                num *= dd;
                den *= dn;
            }
            // `"1/x"`: the slash itself is garbage.
            None => p.i = slash,
        }
    }
    if strict && p.i != p.b.len() {
        return None;
    }
    Some((num, den))
}

/// Convert a strictly-parsed `Rational(String)` into a Value, raising
/// CRuby's ArgumentError for garbage and ZeroDivisionError for a zero
/// denominator.
fn rational_from_str(s: &str) -> Result<RationalInner> {
    use num::Zero;
    match parse_rational_str(s, true) {
        Some((num, den)) => {
            if den.is_zero() {
                return Err(MonorubyErr::divide_by_zero());
            }
            Ok(RationalInner::new(num, den))
        }
        None => Err(MonorubyErr::argumenterr(format!(
            "invalid value for convert(): {s:?}"
        ))),
    }
}

/// The TypeError for a `#to_r` that returned a non-Rational
/// (`can't convert X into Rational (X#to_r gives Y)`).
fn bad_to_r_error(globals: &Globals, v: Value, result: Value) -> MonorubyErr {
    let class = v.get_real_class_name(&globals.store);
    MonorubyErr::typeerr(format!(
        "can't convert {class} to Rational ({class}#to_r gives {})",
        result.get_real_class_name(&globals.store)
    ))
}

/// The `can't convert ... into Rational` TypeError: nil/true/false are
/// echoed literally (CRuby's conversion-error convention), everything
/// else by class name.
fn rational_type_error(globals: &Globals, v: Value) -> MonorubyErr {
    let name = v.builtin_class_name(&globals.store);
    MonorubyErr::typeerr(format!("can't convert {name} into Rational"))
}

/// `Some(real_part)` when *v* is a Complex whose imaginary part is
/// exactly zero.
fn complex_exact_real(v: Value) -> Option<Value> {
    let c = v.try_complex()?;
    if c.im().is_zero() {
        Some(c.re().get())
    } else {
        None
    }
}

/// Convert a Value to RationalInner for Kernel#Rational two-arg form.
fn val_to_rational(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<RationalInner> {
    if let Some(r) = v.try_rational() {
        return Ok(r.clone());
    }
    if v.is_nil() {
        return Err(rational_type_error(globals, v));
    }
    match v.unpack() {
        RV::Fixnum(i) => Ok(RationalInner::new(i, 1)),
        RV::BigInt(b) => Ok(RationalInner::new(b.clone(), 1)),
        RV::Float(f) => {
            if f.is_nan() || f.is_infinite() {
                return Err(MonorubyErr::rangeerr("can't convert Float into Rational"));
            }
            Ok(RationalInner::from_f64(f))
        }
        // Strings go through the strict parser (`Rational("abc", 2)` is
        // an ArgumentError, not `String#to_r`'s permissive 0).
        RV::String(b) => rational_from_str(&b.to_str()?),
        _ => {
            // CRuby nurat_convert: #to_r when present — a non-Rational
            // result is an immediate TypeError, never a fallthrough —
            // and #to_int only for objects with no #to_r at all. An
            // exception raised inside #to_int surfaces as the TypeError.
            if let Some(result) =
                crate::coerce::check_funcall(vm, globals, v, IdentId::get_id("to_r"))?
            {
                if let Some(r) = result.try_rational() {
                    return Ok(r.clone());
                }
                return Err(bad_to_r_error(globals, v, result));
            }
            if let Ok(Some(result)) = crate::coerce::check_funcall(vm, globals, v, IdentId::TO_INT)
            {
                if let Some(i) = result.try_fixnum() {
                    return Ok(RationalInner::new(i, 1));
                }
                return Err(rational_type_error(globals, v));
            }
            Err(rational_type_error(globals, v))
        }
    }
}

///
/// ### Kernel.#Array
///
/// - Array(arg) -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/Array.html]
#[monoruby_builtin]
fn kernel_array(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg = lfp.arg(0);
    if arg.is_array_ty() {
        return Ok(arg);
    }
    if let Some(result) = crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_ARY)? {
        if result.is_array_ty() {
            return Ok(result);
        }
        // A nil #to_ary falls through to the #to_a protocol (CRuby).
        if !result.is_nil() {
            return Err(MonorubyErr::cant_convert_error_ary(globals, arg, result));
        }
    }
    if let Some(result) = crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_A)? {
        if result.is_array_ty() {
            return Ok(result);
        }
        // A nil #to_a wraps the argument itself (CRuby).
        if result.is_nil() {
            return Ok(Value::array1(arg));
        }
        return Err(MonorubyErr::typeerr(format!(
            "can't convert {} to Array ({}#to_a gives {})",
            arg.get_real_class_name(globals),
            arg.get_real_class_name(globals),
            result.get_real_class_name(globals),
        )));
    };
    if arg.is_nil() {
        Ok(Value::array_empty())
    } else {
        Ok(Value::array1(arg))
    }
}

///
/// ### Kernel.#require
///
/// - require(feature) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/require.html]
#[monoruby_builtin]
fn require(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The rubygems `kernel_require.rb` shim normally pre-converts the
    // argument with `File.path`, so a String arrives here and the
    // protocol below is a no-op — but with the shim absent (`--no-gems`
    // / the test harness) the builtin itself must run the
    // `#to_path`/`#to_str` chain.
    let (file_name, enc) = feature_arg(vm, globals, lfp.arg(0))?;
    vm.feature_encoding = Some(enc);
    let b = vm
        .require(globals, &file_name, false)
        .map_err(|err| name_load_error(err, enc))?;
    Ok(Value::bool(b))
}

/// The feature String *name* as `require` / `load` look for it: its
/// bytes, and the encoding that decides that of the loaded file's path
/// String (#2090, `Globals::expanded_path_encoding`).
fn feature_name(
    store: &Store,
    name: &RStringInner,
) -> (std::path::PathBuf, crate::value::Encoding) {
    let (bytes, enc) = encode_ospath(
        store,
        name.as_bytes(),
        name.encoding(),
        cfg!(target_os = "macos"),
    );
    (super::file::bytes_to_pathbuf(&bytes), enc)
}

/// The feature argument of `require`, `require_relative` and
/// `autoload`, CRuby's `FilePathValue`: `#to_path` (if present) and
/// then `#to_str`, an encoding that is not ASCII-compatible is an
/// Encoding::CompatibilityError and a NUL an ArgumentError.
///
/// The name is taken as the bytes it is, in whatever encoding: a file
/// called `\xC6\xFC\xCB\xDC.rb` (EUC-JP) is found by those bytes, and
/// the encoding answered is what its path String is labelled with.
pub(crate) fn feature_arg(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
) -> Result<(std::path::PathBuf, crate::value::Encoding)> {
    let name = arg.coerce_to_path_rstring(vm, globals)?;
    Ok(feature_name(&globals.store, &name))
}

/// A "cannot load such file" about a file whose name is not UTF-8 text
/// names it as the bytes it is, in the encoding *enc* of the feature
/// String: CRuby's `load_failed` formats that String itself, and
/// `LoadError#path` is it. The Rust-side message can only be lossy.
fn name_load_error(mut err: MonorubyErr, enc: crate::value::Encoding) -> MonorubyErr {
    const HEAD: &str = "cannot load such file -- ";
    if let MonorubyErrKind::Load(path) = err.kind()
        && err.raw_message.is_none()
        && err.message.starts_with(HEAD)
    {
        let name = super::file::pathbuf_bytes(path);
        if std::str::from_utf8(name).is_err()
            || (!name.is_ascii() && enc != crate::value::Encoding::UTF8)
        {
            err.raw_message = Some(([HEAD.as_bytes(), name].concat(), enc));
        }
    }
    err
}

/// The file argument of `load`. CRuby converts it without
/// `FilePathValue`'s checks (`rb_get_path_check_to_string`) and they
/// come from what it does next: `StringValueCStr` in `rb_find_file`,
/// then the expansion against the working directory or a `$LOAD_PATH`
/// entry, which cannot join a name that is not ASCII-compatible.
fn load_arg(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
) -> Result<(std::path::PathBuf, crate::value::Encoding)> {
    let name = arg.coerce_to_path_rstring_allow_nul(vm, globals)?;
    name.check_c_str()?;
    let enc = name.encoding();
    if !enc.is_ascii_compatible() {
        // `rb_enc_check` of the buffer the expansion builds (BINARY;
        // the home directory, in the filesystem encoding, for a `~`
        // name) against the name.
        let (lhs, rhs) = if name.as_bytes().first() == Some(&b'~') {
            let fs = super::file::filesystem_encoding(globals);
            (enc.inspect_label(), fs.inspect_label())
        } else {
            ("BINARY (ASCII-8BIT)".to_string(), enc.inspect_label())
        };
        return Err(MonorubyErr::encoding_compatibility_error_with_store(
            &globals.store,
            format!("incompatible character encodings: {lhs} and {rhs}"),
        ));
    }
    Ok(feature_name(&globals.store, &name))
}

/// CRuby's `rb_str_encode_ospath`, which `require`, `load` and an
/// autoload's `require` run the feature String through before anything
/// else. Where the OS takes its paths in UTF-8 (*utf8_ospath*: macOS;
/// Linux has no such step) a name that is neither BINARY nor UTF-8 is
/// converted to UTF-8: `load "\u65E5.rb".encode("EUC-JP")` opens the
/// file of the UTF-8 name there and has a UTF-8 `__FILE__`, where Linux
/// opens the file of the EUC-JP bytes and has an EUC-JP one, and a
/// US-ASCII name no longer stands for `Encoding.default_external` as a
/// BINARY one still does.
///
/// A name that cannot be converted is left as it is
/// (`rb_str_conv_enc`).
fn encode_ospath<'a>(
    store: &Store,
    name: &'a [u8],
    enc: crate::value::Encoding,
    utf8_ospath: bool,
) -> (std::borrow::Cow<'a, [u8]>, crate::value::Encoding) {
    use crate::value::Encoding;
    use std::borrow::Cow;
    match enc {
        Encoding::Ascii8 | Encoding::UTF8 => (Cow::Borrowed(name), enc),
        _ if !utf8_ospath => (Cow::Borrowed(name), enc),
        _ if name.is_ascii() => (Cow::Borrowed(name), Encoding::UTF8),
        _ => match crate::value::transcode::transcode_for_env(store, name, enc, Encoding::UTF8) {
            Ok(utf8) => (Cow::Owned(utf8), Encoding::UTF8),
            Err(_) => (Cow::Borrowed(name), enc),
        },
    }
}

///
/// ### Kernel.#require_relative
///
/// - require_relative(relative_feature) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/require_relative.html]
#[monoruby_builtin]
fn require_relative(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut file_name: std::path::PathBuf = globals.current_source_path(vm).into();
    file_name.pop();
    let (feature, enc) = feature_arg(vm, globals, lfp.arg(0))?;
    file_name.extend(&feature);
    // No extension munging here: the shared resolution appends `.rb`
    // itself, and `require_relative "x.ext"` must mean `x.ext.rb`
    // (set_extension would *replace* the foreign extension).
    vm.feature_encoding = Some(enc);
    let b = vm
        .require(globals, &file_name, true)
        .map_err(|err| name_load_error(err, enc))?;
    Ok(Value::bool(b))
}

///
/// ### Kernel.#load
///
/// - load(filename, wrap=false) -> true
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/load.html]
#[monoruby_builtin]
fn load_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let (file_name, enc) = load_arg(vm, globals, lfp.arg(0))?;
    // `wrap` is either the module to load the file into, or — for any
    // other truthy value — a fresh anonymous module (CRuby: a T_MODULE
    // is used as-is, everything else truthy means `Module.new`; note a
    // Class is *not* a T_MODULE and gets the anonymous module too).
    let wrap_val = lfp.try_arg(1).unwrap_or_default();
    let wrap = if let Some(module) = wrap_val.is_module() {
        Some(module)
    } else if wrap_val.as_bool() {
        Some(globals.store.define_unnamed_module())
    } else {
        None
    };
    vm.feature_encoding = Some(enc);
    vm.load(globals, &file_name, wrap)
        .map_err(|err| name_load_error(err, enc))?;
    Ok(Value::bool(true))
}

///
/// ### Kernel.#autoload
///
/// - autoload(const_name, feature) -> nil
///
/// Registers on the caller's cbase — the innermost runtime class
/// context (class body, class_eval, instance_eval) when one is active,
/// otherwise the calling method's lexical class: a method written in a
/// module registers on that module, one written in a `Class.new` block
/// on the anonymous class, and the top level on Object.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/autoload.html]
#[monoruby_builtin]
fn autoload(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let cbase = kernel_cbase(vm, globals);
    let target = globals.store.get_module(cbase).as_val();
    super::module::autoload_on(vm, globals, target, lfp.arg(0), lfp.arg(1), pc)
}

/// ### Kernel.#autoload?
///
/// - autoload?(const_name, inherit = true) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/autoload=3f.html]
#[monoruby_builtin]
fn autoload_query(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let cbase = kernel_cbase(vm, globals);
    let Some(name) = lfp.arg(0).expect_symbol_or_existing_to_str(vm, globals)? else {
        return Ok(Value::nil());
    };
    let inherit = lfp.try_arg(1).is_none() || lfp.arg(1).as_bool();
    let module = globals.store.get_module(cbase);
    super::module::autoload_query_on(globals, module, name, inherit)
}

/// The caller's cbase for `Kernel#autoload` / `#autoload?`, mirroring
/// `Executor::plain_def_definee`'s discrimination: a call from inside
/// a *method* body uses the cref captured when that method's `def`
/// executed (`nested_definee` — a method defined in a `Class.new`
/// block reports the anonymous class, one written in a module reports
/// that module), NOT the runtime cref, which may be a caller's
/// `instance_eval` context leaking in through the shared stack (mspec
/// runs every example under `instance_exec`). Any other caller (top
/// level, class body, eval/instance_eval block) uses the runtime class
/// context. Blocks resolve through their enclosing method
/// (`outermost`).
fn kernel_cbase(vm: &Executor, globals: &Globals) -> ClassId {
    if let Some(caller) = vm.cfp().prev() {
        let caller_lfp = caller.lfp();
        let outer_lfp = caller_lfp.outermost().0;
        let fid = outer_lfp.func_id();
        let info = &globals.store[fid];
        if (info.is_method() || info.meta().is_proc_method())
            && let Some(iseq) = info.is_iseq()
        {
            let info = &globals.store[iseq];
            if let Some(c) = info.nested_definee {
                return c;
            }
            return info.lexical_context.last().copied().unwrap_or(OBJECT_CLASS);
        }
        // Block or top-level caller. A block invoked through the
        // eval family has its `self` rebound away from its write
        // site's — only then does the runtime cref apply; a plain
        // `Proc#call` keeps the write-site cref (a lambda defined at
        // the top level registers on Object no matter who calls it).
        if caller_lfp.self_val().id() == outer_lfp.self_val().id()
            && let Some(iseq) = info.is_iseq()
        {
            return globals.store[iseq]
                .lexical_context
                .last()
                .copied()
                .unwrap_or(OBJECT_CLASS);
        }
    }
    vm.context_class_id()
}

///
/// ### Kernel.#eval
///
/// - eval(expr) -> object
/// - eval(expr, bind, fname = "(eval)", lineno = 1) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/eval.html]
///
/// A FatalError from compiling the eval'd source (e.g. the prism
/// lowerer hitting a node monoruby does not yet support) would
/// otherwise propagate uncatchably and abort the process. Inside
/// `eval`, downgrade it to a catchable SyntaxError — the closest
/// CRuby analogue for "this source cannot be run here" — so callers
/// can `rescue` it.
fn downgrade_eval_fatal(err: MonorubyErr) -> MonorubyErr {
    if err.is_fatal() {
        MonorubyErr::new(MonorubyErrKind::Syntax, err.message().to_string())
    } else {
        err
    }
}

#[monoruby_builtin]
fn eval(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let src_encoding = crate::builtins::eval_src_encoding(lfp.arg(0));
    let expr = crate::builtins::eval_source_bytes(vm, globals, lfp.arg(0))?;
    let cfp = vm.cfp();
    let caller_cfp = cfp.prev().unwrap();
    // The eval body is anchored to the Ruby scope that *wrote* the
    // call — its locals and its lexical nesting — which is not the
    // immediate caller when we were reached through a builtin
    // (`send`, a Rust helper, mspec, …). The location below still
    // comes from the immediate caller, whose pc we were handed.
    let outer_cfp = caller_cfp.nearest_ruby_frame();
    let fname = if let Some(f) = lfp.try_arg(2) {
        crate::builtins::eval_file_name(vm, globals, f)?
    } else {
        let caller_loc = globals.store.get_caller_loc(caller_cfp, Some(pc));
        format!("(eval at {})", caller_loc)
    };
    let lineno: i64 = if let Some(l) = lfp.try_arg(3) {
        l.num2long(vm, globals)?
    } else {
        1
    };
    if let Some(bind) = lfp.try_arg(1)
        && !bind.is_nil()
    {
        let binding = if let Some(b) = Binding::try_new(bind) {
            b
        } else {
            return Err(MonorubyErr::typeerr("Binding expected"));
        };
        let script = tracepoint::eval_script(globals, lfp.arg(0), &expr);
        let compiled = globals.compile_script_binding(expr, fname, binding, lineno, src_encoding);
        // The source's warnings, whether it compiled or not: CRuby
        // prints them before it raises the SyntaxError of a source.
        vm.flush_compile_warnings_with(globals, compiled)
            .map_err(downgrade_eval_fatal)?;
        if let Some(script) = script {
            tracepoint::script_compiled(vm, globals, script, binding.func_id())?;
        }
        let cref = binding.cref;
        vm.with_binding_cref(cref, |vm| {
            vm.invoke_binding(globals, binding.binding().unwrap())
        })
    } else {
        crate::codegen::runtime::convert_frame_for_capture(vm, cfp, outer_cfp)?;
        let script = tracepoint::eval_script(globals, lfp.arg(0), &expr);
        let fid = globals.compile_script_eval(expr, fname, outer_cfp, None, lineno, src_encoding);
        let fid = vm
            .flush_compile_warnings_with(globals, fid)
            .map_err(downgrade_eval_fatal)?;
        if let Some(script) = script {
            tracepoint::script_compiled(vm, globals, script, Some(fid))?;
        }
        let proc = ProcData::new(outer_cfp.lfp(), fid);
        // Isolate the eval's cref so toggles like `module_function`,
        // `private`, … set inside the eval'd source don't leak to
        // the surrounding class/module body. Mirrors CRuby's
        // `rb_vm_cref_dup_without_refinements`.
        let pushed = vm.push_eval_cref();
        // `self` inside the eval is the *receiver* of the eval call — for
        // the ordinary private spelling that is the caller's self, but
        // `Kernel.eval("self")` evaluates with self == Kernel (CRuby).
        let res = vm.invoke_block_with_self(globals, &proc, lfp.self_val(), &[]);
        vm.pop_eval_cref(pushed);
        res
    }
}

///
/// ### Kernel.#system
///
/// - system(command, options={}) -> bool | nil
/// - system(program, *args, options={}) -> bool | nil
/// - system(env, command..., options={}) -> bool | nil
///
/// `Process.wait(spawn(...))`, as in CRuby's `rb_f_system`:
/// `builtins::spawn` parses the arguments as `spawn` does and starts the
/// child, and the child is waited for with the GVL released (or by the
/// fiber scheduler's `#process_wait`). A child that could not exec is
/// `nil`, with `$?` its exit 127.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/system.html]
#[monoruby_builtin]
fn system(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut argv: Vec<Value> = lfp.arg(0).as_array().iter().copied().collect();
    if argv.is_empty() {
        return Err(MonorubyErr::wrong_number_of_arg_min(0, 1));
    }
    // `exception: true` turns the nil/false results into raises (CRuby).
    // `system` differs from the conversion methods: a `nil` here is the
    // default (no exception), not an error. It is `system`'s own option,
    // so it is taken out before the rest reaches the spawn parser.
    let mut exception = false;
    let spec = vm.with_temp_scope(|vm| {
        // A lone Hash is the options too, which leaves no command
        // (`system(exception: true)` is an ArgumentError, as in CRuby).
        if let Some(h) = argv.last().unwrap().try_hash_ty() {
            let key = Value::symbol(IdentId::get_id("exception"));
            if let Some(v) = h.get(key, vm, globals)? {
                if !v.is_nil() {
                    exception = bool_expected(&globals.store, "exception", v)?;
                }
                // The other options go to the spawn parser as a Hash made
                // here, of a snapshot of the caller's pairs. Making it runs
                // Ruby (a key's `#hash`), and so does parsing it (`chdir:`'s
                // `#to_path`, `umask:`'s `#to_int`, ...). That Ruby may take
                // the pairs out of the caller's Hash, so they, and then the
                // new Hash, stay on the temp stack until the parser returns.
                // Otherwise a collection there frees them.
                let pairs: Vec<(Value, Value)> = h.iter().filter(|&(k, _)| k != key).collect();
                for &(k, v) in &pairs {
                    vm.temp_push(k);
                    vm.temp_push(v);
                }
                let mut rest = RubyMap::default();
                for (k, v) in pairs {
                    rest.insert(k, v, vm, globals)?;
                }
                argv.pop();
                if !rest.is_empty() {
                    let rest = Value::hash(rest);
                    vm.temp_push(rest);
                    argv.push(rest);
                }
            }
        }
        crate::builtins::spawn::parse_spawn_args(vm, globals, &argv)
    })?;
    // CRuby's `rb_f_system` forgets `$?` before it spawns anything, so
    // one that never reaches a wait (a command that cannot be run, a
    // fiber scheduler's `#process_wait` raising) leaves no status from
    // whatever ran before it. It does so once the arguments are read
    // (`rb_execarg_new`): one they raise from leaves `$?` as it was.
    crate::scheduler::clear_last_status(vm);
    let pid = match crate::builtins::spawn::spawn_reporting_child(vm, globals, &spec)? {
        Ok(pid) => pid,
        // The child could not exec (an `Errno`): `nil`, unless
        // `exception: true`. What fails in the parent first (a redirect
        // file that cannot be opened) raises either way, as in CRuby.
        Err(err) if !exception && matches!(err.kind(), MonorubyErrKind::Other(_)) => {
            return Ok(Value::nil());
        }
        Err(err) => return Err(err),
    };
    let Some((raw, status_obj)) = crate::builtins::process::system_wait(vm, globals, pid as i32)?
    else {
        return Ok(Value::nil());
    };
    crate::scheduler::set_last_status(vm, status_obj);
    let success = libc::WIFEXITED(raw) && libc::WEXITSTATUS(raw) == 0;
    if exception && !success {
        let detail = if libc::WIFEXITED(raw) {
            format!("exit {}", libc::WEXITSTATUS(raw))
        } else if libc::WIFSIGNALED(raw) {
            // CRuby: "SIGKILL (signal 9)".
            let signo = libc::WTERMSIG(raw);
            match crate::builtins::process::signal_number_to_name(signo as i64) {
                Some(name) => format!("SIG{name} (signal {signo})"),
                None => format!("signal {signo}"),
            }
        } else {
            "unknown status".to_string()
        };
        return Err(MonorubyErr::runtimeerr(format!(
            "Command failed with {detail}: {}",
            spec.program_display()
        )));
    }
    Ok(Value::bool(success))
}

///
/// ### Kernel.#exec
///
/// - exec([env,] command..., options={}) -> ()
///
/// Full CRuby option semantics (env hash, command array, redirects,
/// :chdir/:pgroup/:umask/:unsetenv_others/:close_others) via
/// `builtins::spawn`. All validation happens before the point of no
/// return; the process is only replaced once the spec is fully parsed.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/exec.html]
#[monoruby_builtin]
pub(super) fn exec(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let args: Vec<Value> = lfp.arg(0).as_array().iter().copied().collect();
    let spec = crate::builtins::spawn::parse_spawn_args(vm, globals, &args)?;
    Err(crate::builtins::spawn::do_exec(vm, globals, &spec))
}

///
/// ### Kernel.#fork
///
/// - fork -> Integer | nil
/// - fork { ... } -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/fork.html]
#[monoruby_builtin]
pub(super) fn fork(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Dispatch through `Process._fork` BY NAME (Ruby 3.1+): a
    // user-defined (or mocked) `_fork` intercepts the actual fork.
    let process_mod = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Process"))
        .ok_or_else(|| MonorubyErr::runtimeerr("Process module not found"))?;
    let pid_val = vm.invoke_method_inner(
        globals,
        IdentId::get_id("_fork"),
        process_mod,
        &[],
        None,
        None,
    )?;
    let pid = pid_val.try_fixnum().unwrap_or(-1);
    if pid == 0 {
        // Child process (the default `_fork` already reset the thread
        // registry).
        if let Some(bh) = lfp.block() {
            // The block's end is the end of the child's main thread: the
            // child leaves through the process exit sequence (`at_exit`
            // handlers, finalizers, stream flush), whatever the block
            // did (`Globals::exit_forked_child`).
            let res = vm
                .get_block_data(globals, bh)
                .and_then(|data| vm.invoke_block(globals, &data, &[]));
            globals.exit_forked_child(vm, res)
        }
        Ok(Value::nil())
    } else {
        // Parent: return whatever `_fork` produced (an overridden _fork's
        // value must be passed through object-identically).
        Ok(pid_val)
    }
}

///
/// ### Kernel.#spawn
///
/// - spawn([env,] command..., options={}) -> Integer
///
/// Launches an external command and returns its PID immediately. Exec
/// failures in the child are reported back through a CLOEXEC pipe: the
/// child is reaped (`$?` shows exit status 127) and the matching
/// `Errno::*` is raised here, per CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/spawn.html]
#[monoruby_builtin]
pub(super) fn spawn(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let args: Vec<Value> = lfp.arg(0).as_array().iter().copied().collect();
    let spec = crate::builtins::spawn::parse_spawn_args(vm, globals, &args)?;
    let pid = crate::builtins::spawn::do_spawn(vm, globals, &spec)?;
    Ok(Value::integer(pid))
}

///
/// Kernel.#`
///
/// - `command` -> String
///
/// `IO.popen(command) { |io| io.read }`, as in CRuby's `rb_f_backquote`:
/// the child's stdout comes through a pipe and its stderr is this
/// process's own. A command that cannot be run raises (`Errno::ENOENT`),
/// with `$?` the failed child's exit 127.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/=60.html]
#[monoruby_builtin]
fn command(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Only a String is a command here (an Array or a Hash would be read
    // as `spawn`'s `[command, argv0]` and env forms), converted once.
    // (With its encoding, which decides what a NUL in it is.)
    let cmd = lfp.arg(0).coerce_to_rstring(vm, globals)?.as_val();
    crate::scheduler::clear_last_status(vm);
    let spec = vm.with_temp_scope(|vm| {
        vm.temp_push(cmd);
        crate::builtins::spawn::parse_spawn_args(vm, globals, &[cmd])
    })?;
    let (pid, reader, _) = crate::builtins::spawn::do_popen(vm, globals, &spec, true, false)?;
    // Reading lasts as long as the child writes, so it runs with the GVL
    // released, and the other threads of this process keep running.
    let output = crate::scheduler::without_gvl(vm, move || {
        use std::io::Read;
        let mut bytes = vec![];
        // (`readable` was asked for, so there is a read end.)
        reader
            .map_or(Ok(0), |reader| {
                std::fs::File::from(reader).read_to_end(&mut bytes)
            })
            .map(|_| bytes)
    });
    // The wait is the close of that pipe's: the fiber scheduler's
    // `#process_wait` in a non-blocking fiber, read as `rb_waitpid` reads
    // it, and `waitpid(2)` with the GVL released otherwise.
    if let Some((_, status_obj)) =
        crate::builtins::process::wait_popen_child(vm, globals, pid as u32)?
    {
        crate::scheduler::set_last_status(vm, status_obj);
    }
    let output =
        output.map_err(|e| MonorubyErr::from_io_err(&globals.store, &e, errno_description(&e)))?;
    // The captured output is tagged with the default external encoding
    // (CRuby).
    let mut s = Value::string_from_vec(output);
    let ext_obj = super::io::enc_default_external_obj(globals);
    if let Some(enc) = super::io::enc_obj_to_enum(globals, ext_obj) {
        s.as_rstring_inner_mut().set_encoding(enc);
    }
    Ok(s)
}

///
/// Kernel.#sleep
///
/// - sleep -> Integer
/// - sleep(sec) -> Integer
/// CRuby's `rb_time_interval` (`time_timespec(num, TRUE)` in time.c):
/// the conversion every blocking call applies to the number of seconds
/// it is given — `Kernel#sleep`, `Mutex#sleep`, `IO.select`,
/// `IO#wait_readable`. An Integer or a Float is taken as it is, anything
/// else through `divmod(1)` (which is how a Rational or a BigDecimal
/// gets here): whole seconds plus `remainder * 1000000000` nanoseconds.
///
/// - an object without a usable `divmod` is `TypeError: can't convert
///   <class> into time interval`,
/// - a negative interval is `ArgumentError: time interval must not be
///   negative`,
/// - a Float that is not a number of seconds at all (NaN, Infinity,
///   beyond `time_t`) is `RangeError: <x> out of Time range`.
pub(crate) fn time_interval(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<std::time::Duration> {
    use std::time::Duration;
    fn negative() -> MonorubyErr {
        MonorubyErr::argumenterr("time interval must not be negative")
    }
    fn secs(i: i64) -> Result<u64> {
        u64::try_from(i).map_err(|_| negative())
    }
    match v.unpack() {
        RV::Fixnum(i) => Ok(Duration::from_secs(secs(i)?)),
        RV::Float(x) => {
            if x < 0.0 {
                return Err(negative());
            }
            // `modf`: the fraction rounds to the nearest nanosecond and
            // may carry into the seconds.
            let mut whole = x.trunc();
            let mut nsec = ((x - whole) * 1e9 + 0.5) as u32;
            if nsec >= 1_000_000_000 {
                nsec -= 1_000_000_000;
                whole += 1.0;
            }
            // `(time_t)f != f`. NaN fails every comparison, so it lands
            // here as well.
            if !(whole < 9_223_372_036_854_775_808.0) {
                // `%f` as CRuby's `rb_raise` renders it.
                let shown = if x.is_nan() {
                    "NaN".to_string()
                } else if x.is_infinite() {
                    "Inf".to_string()
                } else {
                    format!("{x:.6}")
                };
                return Err(MonorubyErr::rangeerr(format!("{shown} out of Time range")));
            }
            Ok(Duration::new(whole as u64, nsec))
        }
        RV::BigInt(b) => {
            let i = b
                .to_i64()
                .ok_or_else(|| MonorubyErr::rangeerr("bignum too big to convert into 'long'"))?;
            Ok(Duration::from_secs(secs(i)?))
        }
        _ => {
            // `rb_check_funcall(num, idDivmod, 1, &i)`, then
            // `rb_check_array_type` of what it answers.
            let one = [Value::integer(1)];
            let divmod = IdentId::get_id("divmod");
            if let Some(res) = crate::coerce::check_funcall_args(vm, globals, v, divmod, &one)? {
                let len = vm.temp_len();
                vm.temp_push(res);
                let ary = res.check_array_type(vm, globals);
                vm.temp_clear(len);
                if let Some(ary) = ary? {
                    let res: Value = ary.into();
                    let (q, r) = (
                        ary.first().copied().unwrap_or_default(),
                        ary.get(1).copied().unwrap_or_default(),
                    );
                    // The pair stays rooted across the calls below.
                    let len = vm.temp_len();
                    vm.temp_push(res);
                    let parts = (|| {
                        let sec = secs(q.coerce_to_int_i64(vm, globals)?)?;
                        let nsec = vm.invoke_method_inner(
                            globals,
                            IdentId::_MUL,
                            r,
                            &[Value::integer(1_000_000_000)],
                            None,
                            None,
                        )?;
                        Ok((sec, nsec.coerce_to_int_i64(vm, globals)?))
                    })();
                    vm.temp_clear(len);
                    let (sec, nsec) = parts?;
                    return Ok(Duration::new(sec, nsec.clamp(0, 999_999_999) as u32));
                }
            }
            Err(MonorubyErr::typeerr(format!(
                "can't convert {} into time interval",
                v.get_real_class_name(&globals.store)
            )))
        }
    }
}

///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/sleep.html]
#[monoruby_builtin]
fn sleep(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let now = std::time::Instant::now();
    // In a non-blocking fiber with a fiber scheduler installed, delegate to
    // the scheduler's `kernel_sleep` hook (CRuby's fiber-scheduler
    // protocol); the hook decides how (and whether) to wait.
    if !vm.is_fiber_blocking()
        && let Some(scheduler) = crate::builtins::thread_fiber_scheduler(vm)
    {
        let args: Vec<Value> = lfp.try_arg(0).into_iter().collect();
        vm.invoke_method_inner(
            globals,
            IdentId::get_id("kernel_sleep"),
            scheduler,
            &args,
            None,
            None,
        )?;
        // Like CRuby, `sleep` reports the elapsed wall time regardless of
        // what the hook returned.
        return Ok(Value::integer(now.elapsed().as_secs() as i64));
    }
    // `sleep(nil)` is `sleep`.
    sleep_thread(vm, globals, lfp.try_arg(0).filter(|v| !v.is_nil()))?;
    Ok(Value::integer(now.elapsed().as_secs() as i64))
}

/// The wait of `Kernel#sleep` outside a fiber scheduler: park the calling
/// thread for `sec` seconds, or until it is woken when `sec` is `None`.
/// Answers whether a wake-up ended it (`true`) or the time ran out
/// (`false`); `Thread.__sleep` hands that to `Mutex#sleep`.
pub(crate) fn sleep_thread(
    vm: &mut Executor,
    globals: &mut Globals,
    sec: Option<Value>,
) -> Result<bool> {
    let now = std::time::Instant::now();
    // The interval is converted, and refused, before anything waits.
    let dur = match sec {
        Some(sec) => Some(time_interval(vm, globals, sec)?),
        None => None,
    };
    // With other live threads, sleeping must release the GVL so they
    // run during the wait (and a no-duration sleep
    // parks until Thread#wakeup instead of returning immediately).
    if crate::scheduler::has_other_live_threads() {
        let (_, woken) = crate::scheduler::sleep_woken(vm, globals, dur)?;
        return Ok(woken);
    }
    // No other thread exists to wake this one, so only the time running
    // out ends the wait.
    if let Some(dur) = dur {
        // Sleep interruptibly, like CRuby: a delivered signal (whose async
        // handler set a pending bit) breaks nanosleep with EINTR; drain it
        // at this safepoint so a SIGTERM etc. raises its SignalException
        // (or runs its trap handler) *immediately*, not after the full
        // duration. `std::thread::sleep` must not be used here — it
        // transparently retries on EINTR, so a signaled sleeper would
        // otherwise doze the whole interval and only convert the signal at
        // some later poll point (racy: the surrounding block may end
        // first, and e.g. a fork child would then exit 0 instead of dying
        // signal-terminated).
        // A span no clock can hold (`sleep(2**62)`) is, for every
        // purpose, the longest one it can.
        let deadline = now
            .checked_add(dur)
            .unwrap_or_else(|| now + std::time::Duration::from_secs(u32::MAX as u64));
        loop {
            // Drain signals that arrived *before* (re-)entering nanosleep —
            // e.g. delivered between fork return and this call. Such a
            // signal's bit is already set, so it will never EINTR the
            // upcoming nanosleep; without this check the sleeper dozes the
            // full interval and the surrounding block can end without ever
            // reaching a poll (a fork child would then exit 0 instead of
            // dying signal-terminated).
            if crate::codegen::signal_table::PENDING_SIGNALS
                .load(std::sync::atomic::Ordering::Relaxed)
                != 0
                && crate::executor::execute_gc(vm, globals).is_none()
            {
                return Err(vm.take_error());
            }
            let remaining = match deadline.checked_duration_since(std::time::Instant::now()) {
                Some(d) if !d.is_zero() => d,
                _ => break,
            };
            let ts = libc::timespec {
                tv_sec: remaining.as_secs() as libc::time_t,
                tv_nsec: remaining.subsec_nanos() as libc::c_long,
            };
            // SAFETY: plain POSIX nanosleep on a valid timespec.
            let r = unsafe { libc::nanosleep(&ts, std::ptr::null_mut()) };
            if r == 0 {
                break;
            }
            if std::io::Error::last_os_error().raw_os_error() != Some(libc::EINTR) {
                break;
            }
            // A signal interrupted the sleep: run the poll point. An error
            // (converted SignalException) aborts the sleep; a trap handler
            // runs and the sleep resumes for the remainder (CRuby+`trap`
            // semantics on Linux SA_RESTART-less nanosleep).
            if crate::executor::execute_gc(vm, globals).is_none() {
                return Err(vm.take_error());
            }
        }
    } else {
        // No other thread can ever wake this sleeper, but a signal
        // still can, so `sleep` must block here exactly as CRuby's
        // argument-less form does: run any trap handler at the poll point
        // and go back to sleep, returning only when the interrupt raises
        // (a converted SignalException) — verified against CRuby, whose
        // `sleep` sleeps *through* a plain trap handler.
        //
        // Returning immediately instead (what this arm used to do, from
        // when monoruby had no threads and no signals) was observable: a
        // fork child parked in `sleep` ran off the end of its block and
        // exited at once, so a parent that meant to signal it later raced
        // a child that was already gone. On Linux the child usually
        // survived by accident — its pipe write leaves an fd-polling
        // thread live, which routes `sleep` through the scheduler arm
        // above — but on darwin nothing kept it alive, which is why
        // `process_wait_wnohang_nil` failed there on every run.
        loop {
            // Drain signals that arrived *before* (re-)entering nanosleep;
            // their pending bit is already set, so they would not EINTR
            // the upcoming sleep (same reasoning as the timed arm above).
            if crate::codegen::signal_table::PENDING_SIGNALS
                .load(std::sync::atomic::Ordering::Relaxed)
                != 0
                && crate::executor::execute_gc(vm, globals).is_none()
            {
                return Err(vm.take_error());
            }
            // Sleep in bounded chunks rather than one enormous interval:
            // a signal whose handler only sets a pending bit (delivered on
            // another OS thread, so no EINTR here) is then noticed at the
            // next poll point within a second instead of never.
            let ts = libc::timespec {
                tv_sec: 1,
                tv_nsec: 0,
            };
            // SAFETY: plain POSIX nanosleep on a valid timespec.
            let r = unsafe { libc::nanosleep(&ts, std::ptr::null_mut()) };
            if r != 0 {
                if std::io::Error::last_os_error().raw_os_error() != Some(libc::EINTR) {
                    // Not an interruption — nanosleep itself failed;
                    // fall out rather than spin on a failing syscall.
                    break;
                }
                // A signal interrupted the sleep: run the poll point. An
                // error (converted SignalException) aborts the sleep; a
                // trap handler runs and the sleep resumes.
                if crate::executor::execute_gc(vm, globals).is_none() {
                    return Err(vm.take_error());
                }
            }
        }
    }
    Ok(false)
}

///
/// Kernel.#abort
///
/// - abort -> ()
/// - abort(message) -> ()
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/abort.html]
#[monoruby_builtin]
pub(super) fn abort(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let msg = if let Some(arg0) = lfp.try_arg(0) {
        let s = arg0.coerce_to_str(vm, globals)?;
        // Write to the Ruby `$stderr` (which may be reassigned /
        // mocked), not the OS stderr, matching CRuby.
        let stderr = globals
            .get_gvar(IdentId::get_id("$stderr"))
            .unwrap_or(Value::nil());
        if !stderr.is_nil() {
            let line = Value::string(format!("{}\n", s));
            vm.invoke_method_inner(
                globals,
                IdentId::get_id("write"),
                stderr,
                &[line],
                None,
                None,
            )?;
        }
        // The message is the String given, in its own encoding.
        let raw = arg0
            .is_rstring_inner()
            .filter(|given| given.encoding() != crate::value::Encoding::UTF8)
            .map(|given| (given.as_bytes().to_vec(), given.encoding()));
        Some((s, raw))
    } else {
        None
    };
    Err(match msg {
        Some((msg, raw)) => {
            let mut err = MonorubyErr::new(MonorubyErrKind::SystemExit(1), msg);
            err.given_message = true;
            err.raw_message = raw;
            err
        }
        // CRuby's `rb_f_abort` without a message raises
        // `SystemExit.new(1)`, whose message is the class's default.
        None => MonorubyErr::new(MonorubyErrKind::SystemExit(1), "exit"),
    })
}

///
/// Kernel.#exit
///
/// - exit(status = true) -> ()
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/exit.html]
#[monoruby_builtin]
pub(super) fn exit(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let status = if let Some(arg0) = lfp.try_arg(0) {
        match arg0.unpack() {
            RV::Bool(true) => 0,
            RV::Bool(false) => 1,
            _ => arg0.coerce_to_int_i64(vm, globals)?,
        }
    } else {
        0
    };
    Err(MonorubyErr::new(
        MonorubyErrKind::SystemExit(status),
        "exit",
    ))
}

///
/// Kernel.#exit!
///
/// - exit!(status = false) -> ()
///
/// Exits the process immediately. No at_exit handlers are run.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/exit=21.html]
#[monoruby_builtin]
fn exit_bang(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let status = if let Some(arg0) = lfp.try_arg(0) {
        if let Some(i) = arg0.try_fixnum() {
            i as i32
        } else {
            match arg0.as_bool() {
                true => 0,
                false => 1,
            }
        }
    } else {
        1
    };
    std::process::exit(status);
}

///
/// Kernel.#warn
///
/// - warn(*message, [NOT SUPPORTED] uplevel: nil, [NOT SUPPORTED] category: nil) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/warn.html]
#[monoruby_builtin]
fn warn(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let message = lfp.arg(0);
    // uplevel and category keyword arguments are accepted but ignored for now.
    let stderr_id = IdentId::get_id("$stderr");
    let stderr = globals.get_gvar(stderr_id).unwrap_or(Value::nil());
    let write_id = IdentId::get_id("write");

    let mut messages = vec![];
    if let Some(ary) = message.try_array_ty() {
        for m in ary.iter() {
            if let Some(s) = m.is_str() {
                messages.push(format!("{}\n", s));
            } else {
                messages.push(format!("{}\n", m.to_s(&globals.store)));
            }
        }
    } else if let Some(s) = message.is_str() {
        messages.push(format!("{}\n", s));
    } else {
        messages.push(format!("{}\n", message.to_s(&globals.store)));
    }

    for msg in messages {
        let msg_val = Value::string(msg);
        vm.invoke_method_inner(globals, write_id, stderr, &[msg_val], None, None)?;
    }

    Ok(Value::nil())
}

///
/// Kernel.#__dir__
///
/// - __dir__ -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/__dir__.html]
#[monoruby_builtin]
fn dir_(vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let source_func_id = vm.cfp().get_source_pos();
    let source = &globals.store.iseq(source_func_id).sourceinfo;
    // Prefer the load-time canonical path, as `require_relative` does
    // (`Globals::current_source_path`).
    let (path, enc) = match &source.absolute_path {
        Some(p) => (p, source.realpath_encoding()),
        None => (&source.path, source.path_encoding()),
    };
    let s = super::file::pathbuf_bytes(path);
    // `eval` with a binding (and no explicit filename) yields a
    // synthetic "(eval at ...)" source; there is no directory.
    if s.starts_with(b"(eval") || s.starts_with(b"(irb") {
        return Ok(Value::nil());
    }
    // File.dirname semantics: a bare filename has directory ".".
    let dir = match path.parent() {
        Some(p) if !p.as_os_str().is_empty() => super::file::pathbuf_bytes(p),
        _ => b".",
    };
    // The directory of the path String CRuby keeps for the source, in
    // that String's encoding (#2096), as the bytes it is (#2235).
    Ok(Value::string_from_source_bytes(dir, enc))
}

///
/// The innermost non-native caller frame — the Ruby frame that invoked
/// `__method__` / `__callee__`. Builtin frames (`send` / `__send__` /
/// `public_send`, `eval`, …) are skipped so `send("__method__")`
/// reports the Ruby method that called `send`, not `send` itself.
///
fn calling_ruby_frame(vm: &Executor) -> Option<Cfp> {
    let mut cfp = vm.cfp().prev();
    while let Some(f) = cfp {
        if !f.lfp().meta().is_native() {
            break;
        }
        cfp = f.prev();
    }
    cfp
}

///
/// Resolve the method (or `define_method` body) that lexically encloses
/// `caller`, returning `(the frame that owns the method body, its name)`.
/// `None` when the frame is not inside a method at all — `__method__`
/// and `__callee__` both report `nil` there.
///
fn enclosing_method(store: &Store, caller: Cfp) -> Option<(Lfp, IdentId)> {
    let outer = caller.outermost_lfp();
    let fid = outer.func_id();
    // A `define_method` body is a Proc-typed function (not
    // `FuncType::Method`) but runs in a frame tagged `proc_method` and
    // carries the installed method name, so accept those too.
    if !store[fid].is_method() && !outer.meta().is_proc_method() {
        return None;
    }
    // The main script's body carries the internal `/main` label (and,
    // running inside TOPLEVEL_BINDING, a proc_method-tagged frame) —
    // but the top level is not a method: report nil, as CRuby does.
    let name = store[fid].name().filter(|sym| *sym != IdentId::_MAIN)?;
    Some((outer, name))
}

///
/// Kernel.#__method__
///
/// - __method__ -> Symbol | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/__method__.html]
#[monoruby_builtin]
fn method_(vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let Some(caller) = calling_ruby_frame(vm) else {
        return Ok(Value::nil());
    };
    match enclosing_method(&globals.store, caller) {
        Some((_, name)) => Ok(Value::symbol(name)),
        None => Ok(Value::nil()),
    }
}

///
/// The dispatch that entered the frame owning `method_cfp`, and the
/// method entry it went through. The dispatched name differs from the
/// definition name only for an aliased method, which is exactly what
/// `__callee__` must report; the entry's original name is what
/// `rb_frame_this_func()` reports.
///
/// CRuby keeps both on the frame; monoruby recovers them from whatever
/// dispatched the frame — see [`dispatched_name`] — and trusts them only
/// when the name really resolves to an alias of this frame's method,
/// `original_name` being the definition name every alias of it shares.
///
fn called_entry(
    store: &Store,
    method_cfp: Cfp,
    self_val: Value,
    def_name: IdentId,
) -> Option<(Dispatched, MethodTableEntry)> {
    let dispatched = dispatched_name(store, method_cfp)?;
    let running = method_cfp.lfp().func_id();
    let reaches = |entry: &MethodTableEntry| {
        entry.original_name() == def_name || entry.func_id() == Some(running)
    };
    let entry = resolves_to_frame(store, dispatched, self_val, running, reaches)?;
    Some((dispatched, entry))
}

/// How a frame was dispatched: the name, and whether that name came from
/// a `super` (which looks up from the method's owner rather than from
/// the receiver's class).
#[derive(Clone, Copy)]
struct Dispatched {
    name: IdentId,
    via_super: bool,
}

/// The method name that dispatched the frame at `method_cfp`, read off
/// whatever made the call:
///
/// - a Ruby call site names it (`a.collect`), unless it is a `super`,
///   which dispatches by the name of the method it is written in, or a
///   `send` the JIT compiled in place — the literal it was given, or
///   the argument the inlined `send` wrote back to the caller's frame;
/// - a builtin `send` / `__send__` / `public_send` holds it as its first
///   argument;
/// - a `Method` / `UnboundMethod` (`#call`, `#bind_call`, …) holds the
///   name it was looked up by.
///
/// That is the whole of what CRuby's `rb_frame_this_func()` answers for
/// indirect dispatch; the name is still verified against the frame by
/// each caller, so a guess can only fall back to the definition name,
/// never name another method (#1505).
fn dispatched_name(store: &Store, method_cfp: Cfp) -> Option<Dispatched> {
    let direct = |name| Some(Dispatched { name, via_super: false });
    let caller = method_cfp.prev()?;
    let caller_lfp = caller.lfp();
    let caller_fid = caller_lfp.func_id();
    let caller_func = &store[caller_fid];
    if caller_lfp.meta().is_native() {
        if store.is_object_send(caller_fid) || caller_func.name() == Some(IdentId::get_id("public_send"))
        {
            return direct(name_of(*caller_lfp.variadic_args().first()?)?);
        }
        let recv = caller_lfp.self_val();
        return match recv.ty() {
            Some(ObjTy::METHOD) if recv.as_method().method_missing_name().is_none() => {
                direct(recv.as_method().lookup_name(store))
            }
            Some(ObjTy::UMETHOD) if recv.as_umethod().method_missing_name().is_none() => {
                direct(recv.as_umethod().lookup_name(store))
            }
            // A `&:sym` block dispatches by the Symbol's name (#2181): the
            // general body of `Symbol#to_proc` (the Symbol is its outer
            // `self`), `Proc#call` and its relatives on such a Proc, or a
            // builtin yielding to the block it was given.
            _ if caller_fid == SYMBOL_TO_PROC_BODY_FUNCID => {
                direct(caller_lfp.outer()?.self_val().try_symbol()?)
            }
            _ => direct(
                symbol_of_block(recv).or_else(|| symbol_of_block(caller_lfp.block()?.get()))?,
            ),
        };
    }
    let iseq_id = caller_func.is_iseq()?;
    // A `yield` to a `&:sym` block is a call by the Symbol's name too
    // (#2181). The block is the method's, whichever of its blocks yields.
    // The VM's yield and the generic compiled one enter the method from a
    // runtime helper (`yield_symbol_proc`), which leaves no call site in
    // the frame; a yield compiled as a call leaves its own (`YieldSimple`
    // / `Yield`).
    let block_symbol = || symbol_of_block(caller.outermost_lfp().block()?.get());
    let Some((site, opcode)) = call_site_at(store, iseq_id, method_cfp) else {
        return direct(block_symbol()?);
    };
    let site = &store[site];
    if matches!(opcode, Some(Opcode::YieldSimple | Opcode::Yield)) {
        return direct(block_symbol()?);
    }
    let Some(name) = site.name else {
        // `super` looks the method it is written in up again, by the
        // original name of the entry that method was called through (its
        // definition name, unless it is a core twin: `collect_concat`
        // running `flat_map`'s body supers to `collect_concat`, #2282).
        let (outer, def_name) = enclosing_method(store, caller)?;
        let name = method_frame(caller, outer)
            .and_then(|f| called_entry(store, f, outer.self_val(), def_name))
            .map_or(def_name, |(_, entry)| entry.original_name());
        return Some(Dispatched { name, via_super: true });
    };
    // A `Method#call` (or `#[]` / `#===`) the JIT compiled in place: the
    // Method is the call's receiver, written back to the caller's frame.
    if let Some(m) = caller_lfp.register(site.recv)
        && m.ty() == Some(ObjTy::METHOD)
        && m.as_method().method_missing_name().is_none()
        && m.as_method().func_id() == method_cfp.lfp().func_id()
    {
        return direct(m.as_method().lookup_name(store));
    }
    if matches!(name.get_name().as_str(), "send" | "__send__" | "public_send") {
        // A `send` the JIT compiled in place: the literal is on the
        // direct call site it compiled instead, and anything else is the
        // first argument, which the inlined `send` writes back to the
        // caller's frame before it dispatches.
        if let Some(target) = site.send_direct {
            return direct(store[target].name?);
        }
        if site.pos_num > 0 && site.splat_pos().is_empty() {
            if let Some(target) = caller_lfp.register(site.args).and_then(name_of) {
                return direct(target);
            }
        }
    }
    direct(name)
}

/// The Symbol a `&:sym` block dispatches by: the block is the bare Symbol,
/// or a Proc with `Symbol#to_proc`'s body over a frame whose `self` is it.
fn symbol_of_block(block: Value) -> Option<IdentId> {
    if let Some(sym) = block.try_symbol() {
        return Some(sym);
    }
    let proc = Proc::try_new(block)?;
    if proc.func_id() != SYMBOL_TO_PROC_BODY_FUNCID {
        return None;
    }
    proc.outer_lfp()?.self_val().try_symbol()
}

/// A method name given as a value, the way `send` accepts one.
fn name_of(v: Value) -> Option<IdentId> {
    v.try_symbol().or_else(|| v.is_str().map(IdentId::get_id))
}

/// The entry `dispatched` reached the frame running `running` through:
/// its name, looked up where the dispatch looked it up, finds an entry
/// that `reaches` accepts. `None` when it does not reach the frame.
fn resolves_to_frame(
    store: &Store,
    dispatched: Dispatched,
    self_val: Value,
    running: FuncId,
    reaches: impl Fn(&MethodTableEntry) -> bool,
) -> Option<MethodTableEntry> {
    let Dispatched { name, via_super } = dispatched;
    if via_super {
        // Looked up from above the caller, so resolve it where the
        // running method lives.
        store[running]
            .owner_class()
            .iter()
            .filter_map(|owner| store.check_method_for_class(*owner, name))
            .find(|entry| reaches(entry))
    } else {
        store
            .check_method_for_class(self_val.class(), name)
            .filter(|entry| reaches(entry))
    }
}

/// The name of the method entry the call site reached the running
/// builtin through — CRuby's `rb_frame_this_func()`, which is what an
/// Enumerator records, so `[1, 2].collect` reads `…:collect` rather than
/// `…:map`, through `send` / `Method#call` as well (#1505). That is the
/// entry's *original* name: a builtin defined under a second name (CRuby's
/// second `rb_define_method`) is a method of its own and names itself,
/// while a user's `alias` of it shares its definition and reads as the
/// original (`alias my_each_pair each_pair` records `each_pair`, #2035).
/// Falls back to `def_name` wherever the dispatch cannot be traced to
/// this frame.
///
/// A `#[monoruby_builtin]` runs in its own native frame, so `vm.cfp()`
/// is the frame [`dispatched_name`] wants.
pub(super) fn invoked_name(
    vm: &Executor,
    globals: &Globals,
    self_val: Value,
    def_name: IdentId,
) -> IdentId {
    let store = &globals.store;
    let Some(dispatched) = dispatched_name(store, vm.cfp()) else {
        return def_name;
    };
    // Identity by `FuncId`, not by `original_name`: a builtin's aliases
    // are separate entries that each record their *own* name there
    // (`[1, 2].method(:select).original_name` is `:select`), so only the
    // shared body says the dispatch really reached this frame.
    let running = vm.cfp().lfp().func_id();
    resolves_to_frame(store, dispatched, self_val, running, |entry| {
        entry.func_id() == Some(running)
    })
    .map_or(def_name, |entry| entry.original_name())
}

///
/// The call site in `iseq_id` that entered `method_cfp`. The frame holds
/// the pc of the call instruction, or of the inline-cache word after it
/// (`InlineCache`, which only follows a call, `super` or `yield`). The
/// instruction *before* the saved pc is never tried otherwise: it can be
/// a one-word instruction with a call site of its own (`a + b`, `a[i]`),
/// which is not the one that entered the frame.
///
pub(super) fn call_site_id(store: &Store, iseq_id: ISeqId, method_cfp: Cfp) -> Option<CallSiteId> {
    call_site_at(store, iseq_id, method_cfp).map(|(id, _)| id)
}

/// [`call_site_id`], with the opcode of the instruction at the site.
fn call_site_at(
    store: &Store,
    iseq_id: ISeqId,
    method_cfp: Cfp,
) -> Option<(CallSiteId, Option<Opcode>)> {
    let info = &store[iseq_id];
    let slot = method_cfp.caller_pc_slot() as usize;
    if slot == 0 || slot % std::mem::align_of::<Bytecode>() != 0 {
        return None;
    }
    let inside = |addr: usize| {
        // SAFETY: the pointer is dereferenced only once `contains_pc` has
        // range-checked it against this ISeq's bytecode buffer.
        let pc = unsafe { BytecodePtr::from_raw(addr as *mut Bytecode) }?;
        info.contains_pc(pc).then_some(pc)
    };
    let mut pc = inside(slot)?;
    if pc.op() == Some(Opcode::InlineCache) {
        pc = inside(slot.checked_sub(std::mem::size_of::<Bytecode>())?)?;
    }
    let id = store.get_callsite_id(iseq_id, info.get_pc_index(Some(pc)))?;
    Some((id, pc.op()))
}

///
/// Kernel.#__callee__
///
/// - __callee__ -> Symbol | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/__callee__.html]
#[monoruby_builtin]
fn callee_(vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(calling_method_name(vm, globals, |(dispatched, _)| {
        dispatched.name
    }))
}

///
/// Kernel.#__rbconfig_dependents (internal)
///
/// - __rbconfig_dependents(config, keys) -> Array
///
/// The keys of the unexpanded RbConfig hash *config* (`MAKEFILE_CONFIG`)
/// whose values refer, through `$(name)` / `${name}` and directly or not,
/// to one of *keys*, which are left out: what `RbConfig.fire_update!`
/// re-expands, for several keys at once. `builtins/startup.rb` rebases
/// the vendored snapshot's directories with it (#2354); the walk is here
/// because in Ruby it cost as much as the rest of the rebase together.
#[monoruby_builtin]
fn rbconfig_dependents(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let config = lfp.arg(0).expect_hash_ty(&globals.store)?;
    let mut seen: std::collections::HashSet<String> = Default::default();
    let mut work: Vec<String> = vec![];
    for k in lfp.arg(1).expect_array_ty(&globals.store)?.iter() {
        let k = k.expect_str(&globals.store)?.to_string();
        if seen.insert(k.clone()) {
            work.push(k);
        }
    }
    // name -> the keys whose value refers to it
    let mut users: HashMap<&str, Vec<(Value, &str)>> = HashMap::default();
    let entries: Vec<(Value, Value)> = config.iter().collect();
    for (k, v) in &entries {
        let (Some(key), Some(val)) = (k.is_str(), v.is_str()) else {
            continue;
        };
        let bytes = val.as_bytes();
        let mut i = 0;
        while i + 1 < bytes.len() {
            if bytes[i] == b'$' && (bytes[i + 1] == b'(' || bytes[i + 1] == b'{') {
                let close = if bytes[i + 1] == b'(' { b')' } else { b'}' };
                let start = i + 2;
                let mut j = start;
                while j < bytes.len() && bytes[j] != close && bytes[j] != b':' {
                    j += 1;
                }
                users.entry(&val[start..j]).or_default().push((*k, key));
                i = j;
            } else {
                i += 1;
            }
        }
    }
    let mut deps = vec![];
    while let Some(name) = work.pop() {
        if let Some(us) = users.get(name.as_str()) {
            for &(k, key) in us {
                if seen.insert(key.to_string()) {
                    deps.push(k);
                    work.push(key.to_string());
                }
            }
        }
    }
    Ok(Value::array_from_vec(deps))
}

///
/// Kernel.#__frame_this_func (internal)
///
/// - __frame_this_func -> Symbol | nil
///
/// CRuby's `rb_frame_this_func()` for the core's own Ruby code: the
/// *original* name of the method entry the running method was called
/// through, which is the name a C method gives the Enumerator it makes
/// (`to_enum(__frame_this_func)`). A core alias is a method of its own
/// there (`rb_define_method(rb_cArray, "collect", …)`) and so is here
/// (`Module#__define_twin`): `[1].collect` records
/// `collect`. A user's `alias my_map map` shares `map`'s definition and
/// records `map`, where `__callee__` would answer `my_map` (#2035).
#[monoruby_builtin]
fn frame_this_func(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(calling_method_name(vm, globals, |(_, entry)| {
        entry.original_name()
    }))
}

/// The name of the method the calling Ruby frame is in, as `pick` reads
/// it off the dispatch that entered it and the entry that dispatch went
/// through; the definition name when the dispatch cannot be traced to the
/// frame, and nil outside a method.
fn calling_method_name(
    vm: &Executor,
    globals: &Globals,
    pick: impl Fn((Dispatched, MethodTableEntry)) -> IdentId,
) -> Value {
    let Some(caller) = calling_ruby_frame(vm) else {
        return Value::nil();
    };
    let Some((outer, name)) = enclosing_method(&globals.store, caller) else {
        return Value::nil();
    };
    let called = method_frame(caller, outer)
        .and_then(|f| called_entry(&globals.store, f, outer.self_val(), name));
    Value::symbol(called.map_or(name, pick))
}

///
/// `(method_id, callee_id)` of the method running in the frame `cfp`, a
/// native or a Ruby one (`TracePoint#method_id` / `#callee_id`). `None`
/// outside a method.
///
pub(crate) fn frame_method_names(store: &Store, cfp: Cfp) -> Option<(IdentId, IdentId)> {
    if cfp.lfp().meta().is_native() {
        let name = store[cfp.lfp().func_id()].name()?;
        return Some((name, name));
    }
    let (outer, name) = enclosing_method(store, cfp)?;
    let called =
        method_frame(cfp, outer).and_then(|f| called_entry(store, f, outer.self_val(), name));
    Some((name, called.map_or(name, |(dispatched, _)| dispatched.name)))
}

/// The control frame that owns the method body `outer` — for a block,
/// `caller` is the block's frame, several frames below.
fn method_frame(caller: Cfp, outer: Lfp) -> Option<Cfp> {
    let mut cfp = Some(caller);
    while let Some(f) = cfp {
        if f.lfp() == outer {
            return Some(f);
        }
        cfp = f.prev();
    }
    None
}

///
/// Kernel.#catch
///
/// - catch(tag = Object.new) { |tag| ... } -> object
///
#[monoruby_builtin]
fn catch_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let tag = match lfp.try_arg(0) {
        Some(v) => v,
        None => Value::object(OBJECT_CLASS),
    };
    let bh = lfp.expect_block()?;
    let saved_errinfo = vm.errinfo();
    // The tag made here is held by nothing else — the catch tags are
    // bare ids, and a block that takes no parameter keeps no copy — so
    // it stays on the temp stack while the block runs. A collection
    // would free it, and `throw` of a later object made in its cell would
    // be caught here.
    let res = vm.with_temp_scope(|vm| {
        vm.temp_push(tag);
        vm.push_catch_tag(tag);
        let res = vm.invoke_block_once(globals, bh, &[tag]);
        vm.pop_catch_tag();
        res
    });
    match res {
        Ok(val) => Ok(val),
        Err(err) => {
            if let MonorubyErrKind::Throw(throw_tag, throw_val) = err.kind() {
                if tag.id() == throw_tag.id() {
                    // A caught throw restores `$!` to its value at
                    // catch entry: throwing from inside a rescue must
                    // not leak the in-flight exception.
                    vm.set_errinfo(saved_errinfo);
                    return Ok(*throw_val);
                }
            }
            Err(err)
        }
    }
}

///
/// Kernel.#throw
///
/// - throw(tag, value = nil) -> void
///
#[monoruby_builtin]
fn throw_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let tag = lfp.arg(0);
    let value = lfp.try_arg(1).unwrap_or(Value::nil());
    // No active `catch` for this tag: raise a rescuable
    // `UncaughtThrowError` (< ArgumentError) rather than letting the
    // control-flow `Throw` escape uncatchably.
    if !vm.is_catch_tag_active(tag) {
        // The message is a format (`uncaught_throw_to_s` applies it to
        // the tag each time the message is read).
        let msg = "uncaught throw %p".to_string();
        if let Some(klass) = globals
            .store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("UncaughtThrowError"))
        {
            let class_id = klass.as_class_id();
            // Build the exception object eagerly so it can carry both the
            // tag and the thrown value (a single `payload` slot can't hold
            // two). Surfaced as `UncaughtThrowError#tag` / `#value`; the
            // `original` object keeps its ivars through `take_ex_obj`.
            let exc = Value::new_exception_from(msg.clone(), class_id);
            globals.store.set_ivar(exc, IdentId::get_id("/__tag"), tag)?;
            globals.store.set_ivar(exc, IdentId::get_id("/__value"), value)?;
            return Err(MonorubyErr::new(MonorubyErrKind::Other(class_id), msg).with_original(exc));
        }
        return Err(MonorubyErr::argumenterr(format!(
            "uncaught throw {}",
            tag.inspect(&globals.store)
        )));
    }
    Err(MonorubyErr::throw(tag, value))
}

///
/// Kernel.#___dlopen
///
/// - dlopen(lib, flag = RTLD_LAZY) -> Fiddle::Handle
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiddle/m/dlopen.html]
#[monoruby_builtin]
fn dlopen(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // see: https://github.com/ruby/fiddle/blob/2b3747e919df5d044c835cbbb27ebf9e27df74f9/ext/fiddle/handle.c#L136
    let arg0 = lfp.arg(0);
    let flags = if let Some(arg1) = lfp.try_arg(1) {
        match i32::try_from(arg1.coerce_to_int_i64(vm, globals)?) {
            Ok(f) => f,
            Err(_) => return Err(MonorubyErr::argumenterr("Illegale flag value.")),
        }
    } else {
        libc::RTLD_LAZY
    };
    let lib = if arg0.is_nil() {
        None
    } else {
        Some(std::ffi::CString::new(arg0.coerce_to_string(vm, globals)?).unwrap())
    };
    let handle = unsafe {
        libc::dlopen(
            match &lib {
                Some(lib) => lib.as_ptr(),
                None => 0 as _,
            },
            flags,
        )
    };
    if handle.is_null() {
        // Drain dlerror() so subsequent dlopen() calls see a fresh
        // error state. The Ruby wrappers
        // (`Fiddle::Handle#initialize`, `FFI::DynamicLibrary#initialize`)
        // check for a nil return and raise their own
        // `Fiddle::DLError` / `LoadError` with a message they
        // construct themselves, so returning nil is what they expect.
        // Raising directly from here breaks the ffi gem's
        // per-candidate fallback loop in
        // `FFI::DynamicLibrary.try_load`: each rescued LoadError
        // would leave `Executor::exception` populated and trip the
        // `assert_eq!(self.exception, None)` double-set guard in
        // `Executor::set_error` on the next dlopen attempt.
        unsafe { libc::dlerror() };
        return Ok(Value::nil());
    }
    Ok(Value::integer(handle as usize as i64))
}

///
/// Kernel.#___dlsym
///
/// - dlsym(handle, name) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiddle=3a=3aHandle/s/=5b=5d.html]
#[monoruby_builtin]
fn dlsym(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // see: https://github.com/ruby/fiddle/blob/2b3747e919df5d044c835cbbb27ebf9e27df74f9/ext/fiddle/handle.c#L136
    let arg0 = if lfp.arg(0).is_nil() {
        0
    } else {
        lfp.arg(0).expect_integer(globals)?
    };
    let arg1 = lfp.arg(1).expect_string(globals)?;
    let name = std::ffi::CString::new(arg1).unwrap();
    let handle = unsafe { libc::dlsym(arg0 as _, name.as_ptr()) };
    Ok(Value::integer(handle as usize as i64))
}

///
/// Kernel.#___call
///
/// - call(ptr, args) -> Integer
///
#[monoruby_builtin]
fn dlcall(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    fn conv(store: &Store, arg: Value, ty: u32) -> Result<u64> {
        // VOID = 0
        // VOIDP = 1
        // CHAR = 2
        // UCHAR = -2
        // INT = 4
        // UINT = -4
        match ty {
            0 => Ok(0u64),
            1 => Ok(arg.as_rstring_inner().as_ptr() as u64),
            2 => Ok(arg.expect_integer(store)? as i8 as u8 as u64),
            4 => Ok(arg.expect_integer(store)? as i32 as u32 as u64),
            _ => Err(MonorubyErr::runtimeerr("not supported")),
        }
    }
    let ptr = lfp.arg(0).expect_integer(globals)? as usize;
    let args = lfp.arg(1).expect_array_ty(globals)?;
    let args_type = lfp.arg(2).expect_array_ty(globals)?;
    let ret_type = lfp.arg(3).expect_integer(globals)?;
    let res = match args.len() {
        0 => {
            let f: extern "C" fn() -> u64 = unsafe { transmute(ptr) };
            f()
        }
        1 => {
            let f: extern "C" fn(u64) -> u64 = unsafe { transmute(ptr) };
            let a0 = conv(
                globals,
                args[0],
                args_type[0].expect_integer(globals)? as u32,
            )?;
            f(a0)
        }
        2 => {
            let f: extern "C" fn(u64, u64) -> u64 = unsafe { transmute(ptr) };
            let a0 = conv(
                globals,
                args[0],
                args_type[0].expect_integer(globals)? as u32,
            )?;
            let a1 = conv(
                globals,
                args[1],
                args_type[1].expect_integer(globals)? as u32,
            )?;
            f(a0, a1)
        }
        3 => {
            let f: extern "C" fn(u64, u64, u64) -> u64 = unsafe { transmute(ptr) };
            let a0 = conv(
                globals,
                args[0],
                args_type[0].expect_integer(globals)? as u32,
            )?;
            let a1 = conv(
                globals,
                args[1],
                args_type[1].expect_integer(globals)? as u32,
            )?;
            let a2 = conv(
                globals,
                args[2],
                args_type[2].expect_integer(globals)? as u32,
            )?;
            f(a0, a1, a2)
        }
        4 => {
            let f: extern "C" fn(u64, u64, u64, u64) -> u64 = unsafe { transmute(ptr) };
            let a0 = conv(
                globals,
                args[0],
                args_type[0].expect_integer(globals)? as u32,
            )?;
            let a1 = conv(
                globals,
                args[1],
                args_type[1].expect_integer(globals)? as u32,
            )?;
            let a2 = conv(
                globals,
                args[2],
                args_type[2].expect_integer(globals)? as u32,
            )?;
            let a3 = conv(
                globals,
                args[3],
                args_type[3].expect_integer(globals)? as u32,
            )?;
            f(a0, a1, a2, a3)
        }
        5 => {
            let f: extern "C" fn(u64, u64, u64, u64, u64) -> u64 = unsafe { transmute(ptr) };
            let a0 = conv(
                globals,
                args[0],
                args_type[0].expect_integer(globals)? as u32,
            )?;
            let a1 = conv(
                globals,
                args[1],
                args_type[1].expect_integer(globals)? as u32,
            )?;
            let a2 = conv(
                globals,
                args[2],
                args_type[2].expect_integer(globals)? as u32,
            )?;
            let a3 = conv(
                globals,
                args[3],
                args_type[3].expect_integer(globals)? as u32,
            )?;
            let a4 = conv(
                globals,
                args[4],
                args_type[4].expect_integer(globals)? as u32,
            )?;
            f(a0, a1, a2, a3, a4)
        }
        x => {
            return Err(MonorubyErr::argumenterr(format!(
                "arguments too many: {}",
                x
            )));
        }
    };
    let res = match ret_type {
        // VOID = 0
        // VOIDP = 1
        // CHAR = 2
        // UCHAR = -2
        // INT = 4
        // UINT = -4
        0 => Value::nil(),
        1 => Value::integer(res as i64),
        2 => Value::integer(res as i64),
        4 => Value::integer(res as i64),
        _ => return Err(MonorubyErr::runtimeerr("not supported")),
    };
    Ok(res)
}

///
/// Kernel.#___malloc
///
/// - malloc(size, clear) -> Integer
///
#[monoruby_builtin]
fn malloc(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let size = lfp.arg(0).expect_integer(globals)? as usize;
    let clear = if let Some(clear) = lfp.try_arg(1) {
        clear.as_bool()
    } else {
        false
    };
    let handle = unsafe {
        if clear {
            libc::calloc(1, size)
        } else {
            libc::malloc(size)
        }
    };
    if handle.is_null() {
        return Err(MonorubyErr::runtimeerr(
            "failed to allocate memory size = {size}",
        ));
    }
    Ok(Value::integer(handle as usize as i64))
}

///
/// Kernel.#___memcpy
///
/// - memcpyv(dst, value, size)
///
#[monoruby_builtin]
fn memcpyv(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let dest = lfp.arg(0).expect_integer(globals)? as *mut u8;
    let value = lfp.arg(1).expect_integer(globals)?;
    let n = lfp.arg(2).expect_integer(globals)? as usize;
    unsafe { libc::memcpy(dest as _, &value as *const i64 as _, n) };
    Ok(lfp.arg(0))
}

///
/// Kernel.#___read_memory
///
/// - read_memory(ptr, length)
///
#[monoruby_builtin]
fn read_memory(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let ptr = lfp.arg(0).expect_integer(globals)? as *mut u8;
    let len = lfp.arg(1).expect_integer(globals)? as usize;
    let slice = unsafe { std::slice::from_raw_parts(ptr, len) };
    let ary = Value::bytes_from_slice(slice);
    Ok(ary)
}

///
/// Object#send
///
/// - send(name, *args) -> object
/// - send(name, *args) { .... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/send.html]
#[monoruby_builtin]
fn public_send(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let args = lfp.variadic_args();
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr("no method name given"));
    }
    let receiver = lfp.self_val();
    let method = send_method_name(vm, globals, receiver, &args, |_, _| false)?;
    // public_send only allows public methods. Both private and protected
    // are rejected unconditionally — unlike an ordinary call, where a
    // protected method is reachable from a caller whose `self` is a kind
    // of the owner.
    //
    // A rejection is not raised here, though: CRuby's
    // `rb_method_call_status` hands a visibility violation to
    // `method_missing` exactly as it hands over a missing method, so a
    // receiver that defines one sees `:priv` arrive there. `NoMethodError`
    // is then what the *default* `method_missing` raises — and ours
    // re-derives the visibility to word it "private method 'priv'
    // called…" rather than "undefined method" (`bo_method_missing`), so
    // the message for a receiver without a handler is unchanged.
    //
    // `CALL_PUBLIC` resolves with the refinements of the nearest Ruby
    // frame: the scope that wrote the `public_send`. Written by one of
    // the Ruby-written core methods it is that method's spelling of
    // `rb_funcallv_public`, which asks the class itself first
    // (`Executor::public_funcall_refinements`).
    let set = if vm.called_by_core() {
        vm.public_funcall_refinements(globals, receiver, method)
    } else {
        vm.ruby_level_refinements(globals)
    };
    let class_id = receiver.class();
    if let Some(entry) = globals
        .store
        .check_method_with_refinements(class_id, method, set)
        && matches!(
            entry.visibility(),
            Visibility::Private | Visibility::Protected
        )
    {
        let mut mm_args = Vec::with_capacity(args.len());
        mm_args.push(Value::symbol(method));
        mm_args.extend_from_slice(&args[1..]);
        vm.reset_method_missing_vcall();
        return vm.invoke_method_inner(
            globals,
            IdentId::METHOD_MISSING,
            receiver,
            &mm_args,
            lfp.block(),
            forwarded_kw_hash(lfp),
        );
    }
    vm.invoke_method_in(
        globals,
        method,
        receiver,
        &args[1..],
        lfp.block(),
        forwarded_kw_hash(lfp),
        true,
        set,
    )
}

/// The keyword arguments `public_send` / `send` forward: the trailing
/// Hash the call site collected, dropped when empty so the callee does
/// not see an empty keyword split.
fn forwarded_kw_hash(lfp: Lfp) -> Option<Hashmap> {
    if let Some(kw) = lfp.variadic_kw()
        && let Some(kw) = kw.try_hash_ty()
        && !kw.is_empty()
    {
        Some(kw)
    } else {
        None
    }
}

#[monoruby_builtin]
pub(crate) fn send(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let args = lfp.variadic_args();
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr("no method name given"));
    }
    let receiver = lfp.self_val();
    // Whether this `send` was itself written as a function call; a
    // caller that cannot be read (`Method#call`, an extension) is
    // `rb_f_send`, which is one.
    let method = send_method_name(vm, globals, receiver, &args, |vm, globals| {
        crate::codegen::runtime::entered_by(globals, vm.cfp())
            .is_none_or(|(_, callid)| globals.store[callid].is_func_call())
    })?;
    let kw = if let Some(kw) = lfp.variadic_kw()
        && let Some(kw) = kw.try_hash_ty()
        && !kw.is_empty()
    {
        Some(kw)
    } else {
        None
    };
    // Under the refinements of the scope that wrote the `send`, which
    // Ruby 4.0 has it honour.
    let set = vm.caller_refinements(globals);
    match vm.find_method_in(globals, receiver, method, true, set) {
        Ok(func_id) => {
            vm.invoke_func_named(globals, func_id, method, receiver, &args[1..], lfp.block(), kw)
        }
        // `send` is a function call whatever receiver it was written
        // with (`rb_f_send`: `CALL_FCALL`), which is what the
        // NoMethodError's `private_call?` then says.
        Err(err) => vm.invoke_method_missing_styled(
            globals,
            receiver,
            method,
            &args[1..],
            lfp.block(),
            kw,
            err,
            crate::executor::MethodMissingStyle::FCall,
        ),
    }
}

/// The method `send` / `__send__` / `public_send` were asked to call
/// (`send_internal`, `vm_call_symbol`): `args[0]`, a Symbol or what
/// `to_str` answers.
///
/// A String no Symbol exists for names no method — nothing can have been
/// defined under it. Unless the receiver has a `method_missing` of its
/// own to hand the name to, that is the NoMethodError right here, with
/// the String as its `#name` and no Symbol made for it (Feature #5112).
/// *private_call* says whether the call was written as a function call,
/// which is what the error's `private_call?` reports.
pub(crate) fn send_method_name(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    args: &[Value],
    private_call: impl FnOnce(&Executor, &Globals) -> bool,
) -> Result<IdentId> {
    match checked_name(vm, globals, args[0])? {
        CheckedName::Id(id) => Ok(id),
        CheckedName::Unknown(name) => {
            let private_call = private_call(vm, globals);
            send_unknown_name(globals, receiver, name, &args[1..], private_call)
        }
    }
}

/// [`send_method_name`] for a name no Symbol exists for (*name*, a
/// String): the Symbol it now becomes when the receiver has a
/// `method_missing` of its own, the NoMethodError about *args*
/// otherwise.
pub(crate) fn send_unknown_name(
    globals: &mut Globals,
    receiver: Value,
    name: Value,
    args: &[Value],
    private_call: bool,
) -> Result<IdentId> {
    let basic = globals
        .check_method(receiver, IdentId::METHOD_MISSING)
        .is_none_or(|fid| matches!(globals.store[fid].kind, FuncKind::Builtin { .. }));
    if !basic {
        return crate::builtins::string::intern_name_string(
            &globals.store,
            name.as_rstring_inner(),
        );
    }
    Err(super::object::no_method_error_unknown(
        globals,
        receiver,
        name,
        args,
        private_call,
    ))
}

pub fn object_send(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    let no_splat = !callsite.object_send_single_splat();
    if !callsite.is_simple() && no_splat {
        return false;
    }

    state.write_back_recv_and_callargs(ir, callsite);
    let using_fpr = state.get_using_fpr(ir);
    let dst = callsite.dst;
    let evict = state.inline_call_prologue(ir, dst);
    let error = ir.new_error(state);
    let callid = callsite.id;
    let call_site_pc = state.pc().as_ptr() as u64;
    ir.inline(move |r#gen, store, labels, _| {
        let error = &labels[error];
        r#gen.object_send_inline(
            callid,
            store,
            using_fpr,
            &error,
            no_splat,
            call_site_pc,
            evict,
        );
    });
    state.inline_call_epilogue(ir, store, evict, using_fpr, dst);
    // The method sent to runs arbitrary Ruby: it can define methods and
    // give the objects this frame holds singleton classes.
    state.unset_class_version_guard();
    state.unset_const_version_guard();
    true
}

///
/// ### Kernel#extend
/// - extend(*modules) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/extend.html]
#[monoruby_builtin]
fn extend(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let args = lfp.arg(0).as_array();
    if args.len() == 0 {
        return Err(MonorubyErr::wrong_number_of_arg_min(0, 1));
    }
    let self_val = lfp.self_val();
    warn_if_chilled_string(vm, globals, self_val)?;
    // Reject non-Modules up front (CRuby checks the whole argument list
    // before extending anything).
    for v in args.iter() {
        // A Refinement is a Module but not a mixin (CRuby rejects it here).
        if v.class() == REFINEMENT_CLASS {
            return Err(MonorubyErr::typeerr("Cannot extend object with refinement"));
        }
        if v.is_module().is_none() {
            return Err(MonorubyErr::typeerr(format!(
                "wrong argument type {} (expected Module)",
                v.builtin_class_name(&globals.store)
            )));
        }
    }
    for v in args.iter().cloned().rev() {
        vm.invoke_method_inner(globals, IdentId::EXTEND_OBJECT, v, &[self_val], None, None)?;
        vm.invoke_method_inner(globals, IdentId::EXTENDED, v, &[self_val], None, None)?;
    }
    Ok(lfp.self_val())
}

///
/// ### Kernel#is_a?
///
/// - is_a?(mod) -> bool
/// - kind_of?(mod) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/is_a=3f.html]
#[monoruby_builtin]
fn is_a(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let class = lfp.arg(0).expect_class_or_module(&globals.store)?.id();
    Ok(Value::bool(
        lfp.self_val().is_kind_of(&globals.store, class),
    ))
}

fn kernel_is_a(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    // Only fold when the argument is a concrete class/module value.
    // Anything else (including a literal that isn't a class/module — which
    // would raise TypeError) falls back to the regular dispatch.
    let Some(target) = state.is_class_or_module_literal(args) else {
        return false;
    };
    let target_id = target.id();
    // The receiver-class guard (or the membership guard) + class_version
    // guard upstream fix the inheritance chains at this point, so the
    // answer is a compile-time walk per class. With a single proven class
    // it is that class's; under a same-target membership guard it is a
    // function of the admitted class, lowered by
    // `class_predicate_under_set_guard` (folded when uniform — the
    // polymorphic `value.is_a?(SomeClass)` shape, `false` for every
    // observed receiver class alike — or a class test otherwise).
    // Every answer is recorded (`crate::ancestry`): the class-version
    // salvage re-asks method resolutions, which an `include` that changes
    // the answer leaves untouched, so it re-walks these chains instead.
    let answer = |class: CachedClass| {
        let answer = crate::ancestry::answer(store, class.id(), target_id)?;
        ctx.assume_ancestry(class.id(), target_id, answer);
        Some(answer)
    };
    if let Some(recv_class) = recv_class {
        let Some(result) = answer(recv_class) else {
            return false;
        };
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(result));
        }
        true
    } else {
        class_predicate_under_set_guard(state, ir, ctx, recv, dst, answer)
    }
}

///
/// Lower a predicate whose answer is a function of the receiver's class
/// under a membership guard (`JitContext::same_target_classes`), given
/// `answer` for each admitted class (`None`: not decidable at compile
/// time — the whole lowering declines to the builtin call).
///
/// A uniform answer folds to a constant. Otherwise the receiver's class is
/// tested against the smaller of the two answering sets
/// (`AsmInst::ClassInToBool`) — a few compares in place of the builtin
/// call — and when only the following conditional branch reads the result,
/// the test stays in the condition flags and the branch narrows the
/// receiver to the classes that answer `true` / `false` on its two sides
/// (`JitContext::set_cond_flags_class_split`).
///
/// Soundness is the membership guard's: the receiver is one of `classes`,
/// each member's resolution of the predicate is recorded in the unit's
/// inline cache, and a redefinition / `include` that changes an answer
/// moves the class version.
///
fn class_predicate_under_set_guard(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    recv: SlotId,
    dst: Option<SlotId>,
    answer: impl Fn(CachedClass) -> Option<bool>,
) -> bool {
    // A multi-class dispatch arm without the set at hand declines.
    let Some(classes) = ctx.same_target_classes() else {
        return false;
    };
    let mut yes = vec![];
    let mut no = vec![];
    for &class in classes {
        match answer(class) {
            Some(true) => yes.push(class),
            Some(false) => no.push(class),
            None => return false,
        }
    }
    if yes.is_empty() || no.is_empty() {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(no.is_empty()));
        }
        return true;
    }
    // The predicate has no effect; an unread answer computes nothing.
    let Some(dst) = dst else {
        return true;
    };
    if let Some(slot) = ctx.wants_cond_flags(Some(dst)) {
        // Only the following conditional branch reads the answer: leave it
        // in the condition flags. Nothing may come between the flags and
        // the branch, which is a block boundary: settle the GP residents
        // first, and park a nil in the dead temp (as `kernel_nil` does).
        state.flush_gp(ir);
        state.load(ir, recv, GP::Rdi);
        let (chain, kind) = if yes.len() <= no.len() {
            (&yes, crate::ast::CmpKind::Eq)
        } else {
            (&no, crate::ast::CmpKind::Ne)
        };
        ir.class_in_to_bool(GP::Rdi, chain.clone().into_boxed_slice());
        ir.cmp_imm_flags(GP::Rax, crate::value::TRUE_VALUE as i32);
        state.def_C(slot, Immediate::nil());
        ctx.set_cond_flags_class_split(slot, jitgen::CondFlags::Int(kind), recv, &yes, &no);
    } else {
        state.load(ir, recv, GP::Rdi);
        ir.class_in_to_bool(GP::Rdi, yes.into_boxed_slice());
        state.def_rax2acc(ir, dst);
    }
    true
}

///
/// ### Kernel#enum_for
///
/// - to_enum(method = :each, *args) -> Enumerator
/// - enum_for(method = :each, *args) -> Enumerator
/// - [NOT SUPPORTED] to_enum(method = :each,  *args) {|*args| ... } -> Enumerator
/// - [NOT SUPPORTED] enum_for(method = :each, *args) {|*args| ... } -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/enum_for.html]
#[monoruby_builtin]
fn to_enum(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let args = lfp.arg(0).as_array();
    let (method, args) = if args.is_empty() {
        (IdentId::EACH, vec![])
    } else {
        (
            args[0].expect_symbol_or_to_str(vm, globals)?,
            args[1..].to_vec(),
        )
    };
    // When a block is supplied, it becomes the size proc:
    //   `to_enum(:step, limit, step) { step_size }`
    // CRuby evaluates this lazily when `.size` is called on the
    // returned Enumerator. The Proc is made after the method name's
    // `#to_str` has run: nothing holds it until the Enumerator does,
    // and a collection in that call would free it.
    let size = if let Some(bh) = lfp.block() {
        Some(vm.generate_proc(globals, bh, pc)?.as_val())
    } else {
        None
    };
    // An empty keyword hash is no keywords at all, not a positional
    // `{}` for the replay to hand the method.
    let kw = lfp
        .try_arg(1)
        .filter(|v| v.try_hash_ty().is_some_and(|h| !h.is_empty()))
        .map(Hashmap::new);
    vm.generate_enumerator_with_kw_and_size(method, lfp.self_val(), args, kw, pc, size)
}

///
/// ### Kernel#dup
///
/// - dup -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn dup(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    if let Some(module) = self_val.is_class_or_module() {
        if module.id() == BASIC_OBJECT_CLASS {
            return Err(MonorubyErr::typeerr("can't copy the root class"));
        }
        // Module/Class duplicates must own their own method/constant tables,
        // otherwise `undef_method`, `define_method`, etc. on the copy would
        // mutate the original. `delegate.rb` relies on this by duping Kernel,
        // stripping a few methods, then `include`-ing the dup.
        let dup_module = globals.store.duplicate_module(module.id());
        return Ok(dup_module.as_val());
    }
    refuse_copy_without_allocator(globals, self_val)?;
    let mut copy = self_val.dup();
    // `dup` yields an instance of the receiver's *real* class: the
    // singleton class and its contents (methods, constants) are not
    // carried over — only `clone` copies them (CRuby semantics).
    let real = self_val.real_class(&globals.store).id();
    if copy.class() != real {
        copy.change_class_fresh(real);
        globals.store.relayout_ivars(copy, self_val.class());
    }
    copy_finalizers(globals, self_val, copy);
    // When the class uses the default (no-op) copy hooks, skip the hook
    // dispatch entirely and return the raw shallow copy — `dup` always
    // produces a same-class copy, so the default `initialize_copy`
    // validation would always pass. This is the hot path for
    // `String#dup`, `Object#dup`, … (CRuby skips it the same way).
    let version = Globals::class_version();
    if globals.store.uses_default_copy_hooks(copy.class(), version) {
        return Ok(copy);
    }
    // Run the `initialize_dup` hook (default validates; a subclass may
    // override it). Root `copy` across the dispatch (it allocates).
    let temp = vm.temp_len();
    vm.temp_push(copy);
    vm.invoke_method_inner(
        globals,
        IdentId::INITIALIZE_DUP,
        copy,
        &[self_val],
        None,
        None,
    )?;
    vm.temp_clear(temp);
    Ok(copy)
}

/// A plain object of a class with no allocator — an `Encoding` — cannot
/// be copied: CRuby's `rb_obj_dup` allocates the copy through the class
/// and fails there. The types with a representation of their own are
/// copied by that representation whether or not their class allocates,
/// except the two CRuby has no allocator for: an
/// `Enumerator::ArithmeticSequence` and a `Thread` (#1624, #1643).
/// monoruby's `Thread` keeps an allocator for the inert shells
/// `Process.detach` builds, so it is named here rather than looked up.
fn refuse_copy_without_allocator(globals: &Globals, val: Value) -> Result<()> {
    let refused = match val.ty() {
        Some(ObjTy::OBJECT | ObjTy::ARITHMETIC_SEQUENCE) => {
            let class_id = val.real_class(&globals.store).id();
            globals.store[class_id].alloc_func().is_none()
        }
        Some(ObjTy::THREAD) => true,
        _ => false,
    };
    if refused {
        let class_id = val.real_class(&globals.store).id();
        let name = globals.store.get_class_name(class_id);
        return Err(MonorubyErr::typeerr(format!("allocator undefined for {name}")));
    }
    Ok(())
}

/// Re-register every finalizer attached to `from` onto `to`, so that
/// `dup`/`clone` copies of an object inherit its finalizers, matching
/// CRuby.
fn copy_finalizers(globals: &mut Globals, from: Value, to: Value) {
    let copied: Vec<(Value, Value)> = globals
        .finalizers
        .iter()
        .filter(|(o, _)| o.id() == from.id())
        .map(|(_, callable)| (to, *callable))
        .collect();
    globals.finalizers.extend(copied);
}

///
/// ### Kernel#clone
///
/// - clone -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn clone_val(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    // `freeze:` keyword (slot 0): `None` = not passed, `Some(v)` = passed
    // (including `Some(nil)`). Only nil / true / false are accepted.
    let freeze_arg = lfp.try_arg(0);
    if let Some(v) = freeze_arg {
        if !(v.is_nil() || v == Value::bool(true) || v == Value::bool(false)) {
            return Err(MonorubyErr::argumenterr(format!(
                "unexpected value for freeze: {}",
                v.get_real_class_name(&globals.store)
            )));
        }
    }
    // `freeze: true`  -> copy is frozen; `freeze: false` -> copy is not frozen;
    // `freeze: nil` / omitted -> copy inherits the original's frozen state
    // (which `clone_value` already carried over).
    let target_frozen = match freeze_arg {
        Some(v) if v == Value::bool(true) => true,
        Some(v) if v == Value::bool(false) => false,
        _ => self_val.is_frozen(),
    };

    refuse_copy_without_allocator(globals, self_val)?;
    let mut copy = self_val.clone_value();
    copy_finalizers(globals, self_val, copy);
    if self_val.is_class_or_module().is_some() {
        return Ok(copy);
    }
    // Keep the copy mutable while the copy hook runs (CRuby freezes only
    // afterwards), so a hook may still initialise a to-be-frozen copy.
    copy.clear_frozen();

    // Clone the receiver's singleton class too (CRuby's
    // `rb_singleton_class_clone`): singleton methods and `extend`-ed
    // modules carry over onto a *fresh* singleton class, so later
    // `def copy.x` / `copy.extend(m)` don't bleed into the original.
    // Root `copy` across the call — minting the singleton allocates.
    let temp = vm.temp_len();
    vm.temp_push(copy);
    globals.store.clone_singleton_class(self_val, copy)?;
    vm.temp_clear(temp);

    // Skip the no-op copy-hook dispatch when the class uses the default hooks
    // (see `dup` / `uses_default_copy_hooks`).
    let version = Globals::class_version();
    if !globals.store.uses_default_copy_hooks(copy.class(), version) {
        // Run the `initialize_clone` hook. When `freeze:` was passed explicitly,
        // forward it as a keyword argument (matching CRuby), so a hook that does
        // not accept keywords raises ArgumentError. Root `copy` across the
        // dispatch (it allocates).
        let temp = vm.temp_len();
        vm.temp_push(copy);
        let kw = if let Some(v) = freeze_arg {
            let mut map = RubyMap::default();
            map.insert(Value::symbol(IdentId::get_id("freeze")), v, vm, globals)?;
            Some(Hashmap::new(Value::hash(map)))
        } else {
            None
        };
        vm.invoke_method_inner(
            globals,
            IdentId::INITIALIZE_CLONE,
            copy,
            &[self_val],
            None,
            kw,
        )?;
        vm.temp_clear(temp);
    }
    // Packed immediates (Integer/Symbol/true/…) are always frozen and have no
    // mutable header, so only real heap values need the frozen flag applied.
    if target_frozen && !copy.is_packed_value() {
        copy.set_frozen();
    }
    Ok(copy)
}

///
/// ### Kernel#at_exit
///
/// - at_exit { ... } -> Proc
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/at_exit.html]
#[monoruby_builtin]
fn at_exit(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::argumenterr("called without a block"));
    };
    let proc = vm.generate_proc(globals, bh, pc)?;
    let proc = proc.as_val();
    globals.at_exit_handlers.push(proc);
    Ok(proc)
}

///
/// `ObjectSpace.define_finalizer` registry primitive (private).
///
/// Validation of the callable (`respond_to?(:call)`) happens in the Ruby
/// wrapper; here we reject non-reference objects, warn about a
/// self-referencing finalizer, deduplicate, and record the `(object id,
/// callable)` pair (run at program termination). Returns the effective
/// callable — the originally-registered one when a duplicate is given.
#[monoruby_builtin]
fn register_finalizer(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let obj = lfp.arg(0);
    let callable = lfp.arg(1);
    // Immediates (Integer, Symbol, Float-flonum, nil, true, false) have
    // no stable per-object identity, so a finalizer cannot be attached.
    if obj.is_packed_value() {
        return Err(MonorubyErr::argumenterr(format!(
            "cannot define finalizer for {}",
            obj.get_real_class_name(&globals.store)
        )));
    }
    // CRuby warns when the finalizer closes over (or is bound to) the very
    // object being finalized, since that keeps it alive until exit.
    let references_self = if let Some(p) = callable.is_proc() {
        p.self_val().id() == obj.id()
    } else if let Some(m) = callable.is_method() {
        m.receiver().id() == obj.id()
    } else {
        false
    };
    if references_self {
        vm.ruby_warn(
            globals,
            "warning: finalizer references object to be finalized",
        )?;
    }
    // A finalizer `==` to one already registered for this object is
    // recorded only once; the originally-registered callable is returned.
    let id = obj.id();
    let existing: Vec<Value> = globals
        .finalizers
        .iter()
        .filter(|(o, _)| o.id() == id)
        .map(|(_, c)| *c)
        .collect();
    for c in existing {
        if vm.eq_values_funcall(globals, c, callable)?.as_bool() {
            return Ok(c);
        }
    }
    globals.finalizers.push((obj, callable));
    Ok(callable)
}

///
/// `ObjectSpace.undefine_finalizer` registry primitive (private).
///
#[monoruby_builtin]
fn unregister_finalizer(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let obj = lfp.arg(0);
    // CRuby refuses to mutate the finalizer set of a frozen object.
    if obj.is_frozen() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, obj));
    }
    let id = obj.id();
    globals.finalizers.retain(|(o, _)| o.id() != id);
    Ok(obj)
}

/// ### Kernel#__warn_caller (private)
///
/// `rb_warn` for Ruby-implemented builtins: emits `msg` prefixed with
/// the nearest non-internal Ruby caller's `"file:line: "`, so a warning
/// raised inside a `builtins/` method attributes to the user's call
/// site exactly like its C counterpart in CRuby.
#[monoruby_builtin]
fn warn_caller(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let msg = lfp.arg(0).expect_string(&globals.store)?;
    vm.ruby_warn_caller(globals, &msg)?;
    Ok(Value::nil())
}

/// `Kernel#__cmpint(res, a, b)`: CRuby's `rb_cmpint` — the sign of a
/// comparison result as -1, 0 or 1. A `nil` result is "comparison of A
/// with B failed" (`rb_cmperr`), and a result that is no Integer is asked
/// `> 0`, then `< 0`.
#[monoruby_builtin]
fn kernel_cmpint(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let ord = vm.cmpint(globals, lfp.arg(0), lfp.arg(1), lfp.arg(2))?;
    Ok(Value::integer(ord as i64))
}

/// `BasicObject#__cmpint_of(recv, other)`: CRuby's `rb_cmpint` of the
/// receiver, a `recv <=> other` answer.
#[monoruby_builtin]
fn basic_object_cmpint_of(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let ord = vm.cmpint(globals, lfp.self_val(), lfp.arg(0), lfp.arg(1))?;
    Ok(Value::integer(ord as i64))
}

/// `Kernel#__to_int(val)`: CRuby's `rb_to_int`.
#[monoruby_builtin]
fn kernel_to_int(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let val = lfp.arg(0);
    if val.is_integer() {
        return Ok(val);
    }
    val.coerce_to_int(vm, globals)
}

/// `Kernel#__to_str(val)`: CRuby's `StringValue`.
#[monoruby_builtin]
fn kernel_to_str(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(lfp.arg(0).coerce_to_rstring(vm, globals)?.as_val())
}

/// `Kernel#__array_capa_check(n)`: whether an Array of `n` elements can
/// be allocated at all, for the builtins written in Ruby whose CRuby
/// counterpart allocates its result up front (`rb_ary_new2(n)` in
/// `Enumerable#take` / `#first`): NoMemoryError when the allocator
/// refuses the size, nothing kept otherwise.
#[monoruby_builtin]
fn array_capa_check(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let n = lfp.arg(0).expect_integer(&globals.store)? as usize;
    if !array_capa_available(n) {
        return Err(crate::builtins::string::no_memory_error(vm, globals));
    }
    Ok(Value::nil())
}

/// Whether the allocator would hand out room for `n` Values now (see
/// [`crate::alloc::may_allocate`] for what is refused before asking it).
pub(crate) fn array_capa_available(n: usize) -> bool {
    let Some(bytes) = n.checked_mul(std::mem::size_of::<Value>()) else {
        return false;
    };
    if !crate::alloc::may_allocate(bytes) {
        return false;
    }
    Vec::<Value>::new().try_reserve_exact(n).is_ok()
}

/// `Kernel#__check_ary(val)`: CRuby's `rb_check_array_type` — the
/// Array `val` is or converts to by `to_ary`, nil when it does not
/// convert. Like the other `__check_*` helpers it asks through
/// `rb_check_funcall`, so a `method_missing`-backed conversion counts,
/// which `val.respond_to?(:to_ary)` in a builtin written in Ruby would
/// miss (#1985).
#[monoruby_builtin]
fn kernel_check_ary(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(match lfp.arg(0).check_array_type(vm, globals)? {
        Some(ary) => ary.into(),
        None => Value::nil(),
    })
}

/// `Kernel#__check_str(val)`: CRuby's `rb_check_string_type`.
#[monoruby_builtin]
fn kernel_check_str(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(lfp
        .arg(0)
        .check_string_type(vm, globals)?
        .unwrap_or(Value::nil()))
}

/// `Kernel#__check_int(val)`: CRuby's `rb_check_to_int` — the Integer
/// `val` is or answers from `to_int`, nil otherwise (no error for a
/// `to_int` that answers something else).
#[monoruby_builtin]
fn kernel_check_int(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(lfp
        .arg(0)
        .check_to_int(vm, globals)?
        .unwrap_or(Value::nil()))
}

/// `Kernel#__to_hash(val)`: CRuby's `rb_to_hash_type`.
#[monoruby_builtin]
fn kernel_to_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(lfp.arg(0).coerce_to_hash(vm, globals)?.as_val())
}

/// `Kernel#__to_path(val)`: CRuby's `rb_get_path` without the NUL
/// check — `to_path` when the object has one, then `StringValue`.
#[monoruby_builtin]
fn kernel_to_path(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(lfp
        .arg(0)
        .coerce_to_path_rstring_allow_nul(vm, globals)?
        .as_val())
}

/// `Kernel#__num2dbl(val)`: CRuby's `NUM2DBL` (`rb_num2dbl`) — a
/// number as a Float, anything else through `to_f`, a String and what
/// does not convert being a TypeError.
#[monoruby_builtin]
fn kernel_num2dbl(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::float(super::thread::num2dbl(
        vm,
        globals,
        lfp.arg(0),
    )?))
}

/// `Kernel#__rb_equal(element, needle)`: CRuby's `rb_equal` —
/// `element == needle`, except that an element which *is* the needle is
/// equal however its `==` answers (and without calling it). Private; see
/// the registration above.
#[monoruby_builtin]
fn kernel_rb_equal(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(vm.rb_equal(globals, lfp.arg(0), lfp.arg(1))?))
}

/// `Kernel#__each_is_array_each`: whether `self` is an Array whose
/// `each` resolves to the builtin `Array#each` (not redefined, nor
/// overridden in a subclass or a singleton class), so that iterating it
/// yields exactly one element at a time. `Enumerable#__gather_each`
/// (`builtins/enumerable.rb`) then walks the elements itself instead of
/// gathering every yield into an Array.
#[monoruby_builtin]
fn kernel_each_is_array_each(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if !self_val.is_array_ty() {
        return Ok(Value::bool(false));
    }
    let store = &globals.store;
    let each = store
        .check_method_for_class(self_val.class(), IdentId::EACH)
        .and_then(|entry| entry.func_id());
    Ok(Value::bool(
        each.is_some() && each == store.builtin_array_each(),
    ))
}

/// `Kernel#__check_funcall(recv, name, default, *args)`: CRuby's
/// `rb_check_funcall_default` — `recv.name(*args)` when `recv` answers
/// to it by the whole protocol (`respond_to?`, the method,
/// `respond_to_missing?`, `method_missing`), `default` when it does
/// not. `__undef` is the default to pass when no value will do.
#[monoruby_builtin]
fn kernel_check_funcall(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let args = lfp.arg(0).as_array();
    if args.len() < 3 {
        return Err(MonorubyErr::wrong_number_of_arg_min(args.len(), 3));
    }
    let Some(name) = args[1].try_symbol() else {
        return Err(MonorubyErr::is_not_symbol_nor_string(
            &globals.store,
            args[1],
        ));
    };
    // `args` is this frame's rest Array, so the slice stays rooted.
    Ok(
        crate::coerce::check_funcall_args(vm, globals, args[0], name, &args[3..])?
            .unwrap_or(args[2]),
    )
}

/// `Kernel#__undef`: the "does not respond" marker for
/// [`kernel_check_funcall`].
#[monoruby_builtin]
fn kernel_undef(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // The marker lives in a hidden instance variable of Kernel, the
    // module this method belongs to.
    let kernel = globals.store[lfp.func_id()].owner_class()[0];
    let kernel = globals.store[kernel].get_module().as_val();
    Ok(globals
        .store
        .get_ivar(kernel, IdentId::get_id("/undef"))
        .unwrap_or(Value::nil()))
}

/// `Kernel#__num2long_slow(val)`: CRuby's `NUM2LONG`
/// ([`Value::num2long`]); `__num2long` in `builtins/kernel.rb` answers
/// a Fixnum itself.
#[monoruby_builtin]
fn kernel_num2long(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::integer(lfp.arg(0).num2long(vm, globals)?))
}

/// `Kernel#__String(arg)`, the body of `Kernel#String` (`rb_String`):
/// `to_str` when the object converts by it (`rb_check_string_type`),
/// else `to_s`, which has to be there and answer a String.
#[monoruby_builtin]
fn kernel_string(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    rb_string(vm, globals, lfp.arg(0))
}

/// CRuby's `rb_String`: *arg* by `to_str` when it converts by it
/// (`rb_check_string_type`), else by `to_s`, which has to be there and
/// answer a String.
pub(crate) fn rb_string(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<Value> {
    if let Some(s) = arg.check_string_type(vm, globals)? {
        return Ok(s);
    }
    match crate::coerce::convert_type(vm, globals, arg, IdentId::TO_S, "String", |v| {
        v.is_rstring().is_some()
    })? {
        Some(s) => Ok(s),
        None => Err(MonorubyErr::typeerr(format!(
            "can't convert {} into String",
            arg.builtin_class_name(&globals.store)
        ))),
    }
}

/// `Kernel#__Hash(arg)`, the body of `Kernel#Hash` (`rb_Hash`): what
/// converts by `to_hash` (`rb_check_hash_type`), with nil and an empty
/// Array standing for an empty Hash.
#[monoruby_builtin]
fn kernel_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg = lfp.arg(0);
    if arg.is_nil() {
        return Ok(Value::hash(RubyMap::default()));
    }
    if let Some(h) = arg.check_hash_type(vm, globals)? {
        return Ok(h.as_val());
    }
    if arg.try_array_ty().is_some_and(|a| a.is_empty()) {
        return Ok(Value::hash(RubyMap::default()));
    }
    Err(MonorubyErr::typeerr(format!(
        "can't convert {} into Hash",
        arg.get_real_class_name(&globals.store)
    )))
}

/// Drop `require`'s installed-gem fallback (`Globals::gem_lib_dirs`):
/// under Bundler, CRuby's `require` sees only the bundle's gems, so a
/// gem outside it (`require "rubocop"` guarded by `rescue LoadError`, as
/// ruby-lsp does) must not be found.
#[monoruby_builtin]
fn disable_host_gem_fallback(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    globals.disable_host_gem_fallback();
    Ok(Value::nil())
}

/// ### Kernel#define_singleton_method
///
/// - define_singleton_method(name, method) -> Symbol
/// - define_singleton_method(name) { ... } -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/define_singleton_method.html]
#[monoruby_builtin]
fn define_singleton_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    warn_if_chilled_string(vm, globals, self_val)?;
    let class_id = globals.store.get_singleton(self_val)?.id();
    // `nil`, `true` and `false` are frozen, but their singleton class is
    // NilClass / TrueClass / FalseClass, which is not.
    if self_val.is_frozen() && !self_val.is_special_singleton() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, self_val));
    }
    let name = super::module::defined_method_name(vm, globals, lfp, false)?;
    // For a proc/block body, the runtime LFP carries the *block*'s
    // FuncId. `super` resolution (`find_super`) reads that FuncId's
    // `name`, so it must be set or it panics. Mirror the decoration
    // that `Module#define_method` performs.
    let block_fid_to_decorate: Option<FuncId>;
    let func_id = if let Some(method) = lfp.try_arg(1) {
        if let Some(proc) = method.is_proc() {
            let fid = globals.define_proc_method(proc);
            globals.store[fid].set_method_style();
            globals.store[fid].set_name(name);
            block_fid_to_decorate = Some(proc.func_id());
            fid
        } else if let Some(m) = method.is_method() {
            super::module::validate_bind_target(globals, m.owner(), class_id)?;
            block_fid_to_decorate = None;
            m.func_id()
        } else if let Some(m) = method.is_umethod() {
            super::module::validate_bind_target(globals, m.owner(), class_id)?;
            block_fid_to_decorate = None;
            m.func_id()
        } else {
            return Err(MonorubyErr::wrong_argument_type(
                globals,
                method,
                "Proc/Method/UnboundMethod",
            ));
        }
    } else if let Some(bh) = lfp.block() {
        let proc = vm.generate_proc(globals, bh, pc)?;
        let fid = globals.define_proc_method(proc);
        globals.store[fid].set_method_style();
        globals.store[fid].set_name(name);
        block_fid_to_decorate = Some(proc.func_id());
        fid
    } else {
        return Err(MonorubyErr::wrong_number_of_arg(2, 1));
    };
    vm.add_public_method(globals, class_id, name, func_id)?;
    if let Some(block_fid) = block_fid_to_decorate {
        if globals.store[block_fid].name().is_none() {
            globals.store[block_fid].set_name(name);
        }
        if !globals.store[block_fid].owner_class().contains(&class_id) {
            globals.store[block_fid].set_owner_class(class_id);
        }
        globals.store[block_fid].set_proc_method();
        // The body's cref is the scope the block was *written* in (its
        // lexical class), not the receiver's singleton: a nested `def`
        // inside it lands there. See `ISeqInfo::nested_definee`.
        if let Some(iseq) = globals.store[block_fid].is_iseq() {
            // Block iseqs carry no lexical_context of their own; the
            // write-site scope is the mother iseq's (main, a class
            // body, or an enclosing method).
            let mother = globals.store[iseq].mother().0;
            let cref_class = globals.store[mother]
                .lexical_context
                .last()
                .copied()
                .unwrap_or(OBJECT_CLASS);
            globals.store[iseq].nested_definee = Some(cref_class);
        }
    }
    Ok(Value::symbol(name))
}

/// ### Kernel#initialize_copy
///
/// - initialize_copy(obj) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/initialize_copy.html]
#[monoruby_builtin]
fn initialize_copy(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let orig = lfp.arg(0);
    let self_val = lfp.self_val();
    if orig.id() == self_val.id() {
        return Ok(self_val);
    }
    if self_val.is_frozen() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, self_val));
    }
    if self_val.real_class(globals).id() != orig.real_class(globals).id()
        || self_val.ty() != orig.ty()
    {
        return Err(MonorubyErr::typeerr(
            "initialize_copy should take same class object",
        ));
    }
    Ok(self_val)
}

/// ### Kernel#initialize_clone
///
/// - initialize_clone(obj) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/initialize_clone.html]
#[monoruby_builtin]
fn initialize_clone(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let orig = lfp.arg(0);
    let self_val = lfp.self_val();
    vm.invoke_method_inner(
        globals,
        IdentId::INITIALIZE_COPY,
        self_val,
        &[orig],
        None,
        None,
    )
}

/// `main.to_s` / `main.inspect` — the top-level self prints as
/// `"main"` via a *singleton* method (CRuby defines it with
/// `rb_define_singleton_method(rb_vm_top_self(), ...)`), so
/// `main.method(:to_s).owner == main.singleton_class` — and a copy of
/// main (`Kernel#load` with `wrap`, `clone`) keeps it through its
/// copied singleton class.
#[monoruby_builtin]
pub(crate) fn main_to_s(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let _ = lfp;
    Ok(Value::string_from_str("main"))
}

///
/// ### Kernel#to_s
///
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/to_s.html]
#[monoruby_builtin]
fn to_s(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let recv = lfp.self_val();
    // This is the default `Object#to_s`. It is normally shadowed by a
    // more specific `to_s` (e.g. `TrueClass#to_s`, `Integer#to_s`); it
    // is reached on a bare object or via `super` from a redefined
    // `to_s`. CRuby's `Object#to_s` returns `"#<ClassName:0x...>"` for
    // *every* receiver. For heap objects that is what `Value::to_s`
    // already produces, but for immediates (true/false/nil/Integer/
    // Symbol) it returns the value literal ("true", "3", …) — that
    // literal is the general-purpose stringification used elsewhere, not
    // the default object representation, so build the `#<...>` form here.
    // A Regexp's `(?-mix:…)` is the pattern's own bytes, unescaped, and
    // carries the pattern's encoding — so it cannot go through the
    // `String`-valued path below, which would replace anything that is
    // not UTF-8 (#1516).
    if let Some(re) = recv.is_regex() {
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            &re.tos_bytes(),
            re.declared_encoding(),
        )));
    }
    let s = if recv.try_rvalue().is_some() {
        recv.to_s(&globals.store)
    } else {
        format!(
            "#<{}:0x{:016x}>",
            recv.get_real_class_name(&globals.store),
            recv.id()
        )
    };
    // The names and literals CRuby renders here come from
    // `rb_usascii_str_new`; the `#<Class:0x…>` form comes from
    // `rb_sprintf` instead, which tags it ASCII-8BIT (#1494).
    Ok(Value::string_name_or_repr(s))
}

///
/// ### Kernel#respond_to?
///
/// - respond_to?(name, include_all = false) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/respond_to=3f.html]
#[monoruby_builtin]
fn respond_to(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // A name no symbol exists for cannot be a method, so it is not interned
    // to find that out (CRuby's `rb_check_id`).
    let name = lfp.arg(0).expect_symbol_or_existing_to_str(vm, globals)?;
    let include_all = if let Some(arg1) = lfp.try_arg(1) {
        arg1.as_bool()
    } else {
        false
    };
    let self_val = lfp.self_val();
    if let Some(name) = name {
        // Ruby 4.0 has the reflective entry points honour refinements, so
        // this resolves through the *caller's* set, not through none.
        let set = vm.caller_refinements(globals);
        let responds = basic_obj_respond_to(vm, globals, self_val, name, include_all, set)?;
        return Ok(Value::bool(responds));
    }
    // A String no symbol existed for (CRuby's `obj_respond_to`): no method
    // has that name, so only `respond_to_missing?` is left to ask. The
    // name is interned for it and the second argument passed *as given*
    // (nil when omitted), and the override's answer is returned as is.
    if let Some(fid) = globals.check_method(self_val, IdentId::RESPOND_TO_MISSING_) {
        if let Some(v) = respond_to_missing_const(globals, fid) {
            return Ok(v);
        }
        // Only now, and only for a body that will see it, is the name
        // interned.
        let name = lfp.arg(0).expect_symbol_or_to_str(vm, globals)?;
        let priv_ = lfp.try_arg(1).unwrap_or(Value::nil());
        return vm.invoke_func_inner(
            globals,
            fid,
            self_val,
            &[Value::symbol(name), priv_],
            None,
            None,
        );
    }
    Ok(Value::bool(false))
}

/// What a `respond_to_missing?` that never reads its arguments answers.
///
/// The default `Object#respond_to_missing?` is `false` — an ISeq whose
/// hint says it returns a constant — and so is the common user override
/// that answers a literal. Such a body can be answered from the hint (the
/// same shortcut `invoke_func_inner` takes) without a Ruby call and, for a
/// name no symbol existed for, without interning it.
fn respond_to_missing_const(globals: &Globals, fid: FuncId) -> Option<Value> {
    let func = &globals.store[fid];
    if let Some(iseq) = func.is_iseq()
        && func.is_not_block()
        && let ISeqHint::ConstReturn(v) = globals.store[iseq].hint
        && func.no_keyword()
        && func.positional_arity_ok(2)
    {
        Some(Value::from(v))
    } else {
        None
    }
}

/// The builtin `respond_to?` for a name that is a symbol (CRuby's
/// `basic_obj_respond_to`): a method `name` that `recv` has — a public
/// one unless `include_all` — or else what `respond_to_missing?(name,
/// include_all)` answers, as a boolean.
///
/// `set` is the refinement set the method is looked up through: that of
/// the code that called `Kernel#respond_to?`, or called into the C
/// extension asking `rb_obj_respond_to`.
pub(crate) fn basic_obj_respond_to(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    name: IdentId,
    include_all: bool,
    set: RefinementSetId,
) -> Result<bool> {
    let found = match globals
        .store
        .check_method_with_refinements(recv.class(), name, set)
    {
        Some(entry) => {
            entry.func_id().is_some() && (include_all || entry.visibility() == Visibility::Public)
        }
        None => false,
    };
    if found {
        return Ok(true);
    }
    // Call respond_to_missing? as CRuby does: `(Symbol, bool)`, and the
    // answer truthified.
    let Some(fid) = globals.check_method(recv, IdentId::RESPOND_TO_MISSING_) else {
        return Ok(false);
    };
    if let Some(v) = respond_to_missing_const(globals, fid) {
        return Ok(v.as_bool());
    }
    let result = vm.invoke_func_inner(
        globals,
        fid,
        recv,
        &[Value::symbol(name), Value::bool(include_all)],
        None,
        None,
    )?;
    Ok(result.as_bool())
}

fn object_respond_to(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        recv,
        dst,
        args,
        pos_num,
        ..
    } = *callsite;
    let include_all = if pos_num != 1 {
        if state.is_truthy(args + 1usize) {
            true
        } else if state.is_falsy(args + 1usize) {
            false
        } else {
            return false;
        }
    } else {
        false
    };
    let method_name = if let Some(name) = state.is_symbol_literal(args) {
        name
    } else {
        return false;
    };
    let answer =
        |class: CachedClass| respond_to_answer(store, ctx, class, method_name, include_all);
    if let Some(recv_class) = recv_class {
        let Some(result) = answer(recv_class) else {
            return false;
        };
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(result));
        }
        true
    } else {
        // The call site could not prove the receiver's class: under a
        // same-target membership guard the answer is a function of the
        // admitted class (see `kernel_is_a`); in a multi-class dispatch arm
        // this declines.
        class_predicate_under_set_guard(state, ir, ctx, recv, dst, answer)
    }
}

/// The compile-time `respond_to?` answer for one cache class, or `None`
/// when it depends on something the class version does not pin down.
fn respond_to_answer(
    store: &Store,
    ctx: &JitContext,
    class: CachedClass,
    method_name: IdentId,
    include_all: bool,
) -> Option<bool> {
    // The resolutions this answer stands on are recorded for the
    // class-version salvage, which otherwise re-asks only the call sites'
    // own (`respond_to?` itself, which a later `def evaluate` leaves as it
    // was). A visibility change alone (`private :evaluate`) is not caught;
    // the single-class fold never was either.
    let entry =
        store.lookup_method(class.id(), method_name, RefinementSetId::EMPTY, ctx.class_version());
    ctx.assume_resolution(class, method_name, entry.as_ref().and_then(|e| e.func_id()));
    if let Some(entry) = entry
        && (include_all || entry.is_public())
    {
        return Some(true);
    }
    // Method not visible (or found but private and !include_all). CRuby
    // calls `recv.respond_to_missing?(name, include_all)` and coerces the
    // result to bool. If `respond_to_missing?` resolves to an ISeq whose
    // hint says it returns a constant (typical for the default
    // `Object#respond_to_missing?` which is `def ...; false; end` and any
    // user override that just returns a literal), the answer is that
    // value. The class_version guard upstream catches any later override
    // that would change the resolution.
    let fid = store
        .lookup_method(
            class.id(),
            IdentId::RESPOND_TO_MISSING_,
            RefinementSetId::EMPTY,
            ctx.class_version(),
        )
        .and_then(|e| e.func_id());
    ctx.assume_resolution(class, IdentId::RESPOND_TO_MISSING_, fid);
    let iseq = store[fid?].is_iseq()?;
    if let ISeqHint::ConstReturn(v) = store[iseq].hint {
        Some(v.as_bool())
    } else {
        None
    }
}

///
/// ### Kernel#inspect
///
/// - inspect -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/inspect.html]
#[monoruby_builtin]
fn inspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    // Only plain objects participate in the ivar / hook formatting;
    // every other kind (immediates, internally `/name`-tagged objects,
    // and types with their own `inspect`) keeps the default rendering.
    if self_val.ty() != Some(ObjTy::OBJECT)
        || globals.store.get_ivar(self_val, IdentId::_NAME).is_some()
    {
        if let Some(inner) = self_val.is_rstring_inner() {
            return Ok(crate::builtins::encoding::str_inspect(globals, inner));
        }
        let s = self_val.inspect(&globals.store);
        // A Regexp's rendering carries the *regexp's* own encoding,
        // whatever the result encoding is: `rb_reg_desc` escapes what
        // the result encoding cannot show, as any `#inspect` does, but
        // associates the pattern's encoding rather than the result's,
        // so `/ab/.inspect` is US-ASCII and `/\xff/n.inspect` is
        // ASCII-8BIT under every locale (#1494).
        if let Some(re) = self_val.is_regex() {
            let resenc = crate::builtins::encoding::inspect_result_encoding(globals);
            // …except a UTF-16 / UTF-32 pattern, whose rendering is
            // US-ASCII: it is built as such and never re-associated.
            let enc = match re.declared_encoding() {
                e if e.is_wide() => crate::value::Encoding::UsAscii,
                e => e,
            };
            return Ok(Value::string_from_inner(RStringInner::from_encoding(
                &re.desc_bytes(resenc),
                enc,
            )));
        }
        return Ok(crate::builtins::encoding::inspect_or_sprintf_result(
            globals, s,
        ));
    }

    // CRuby consults the (private) `instance_variables_to_inspect`
    // hook: an Array selects/orders the ivars to show, `nil` shows
    // all, anything else is a TypeError.
    let hook = IdentId::get_id("instance_variables_to_inspect");
    let selection = vm.invoke_method_if_exists(globals, hook, self_val, &[], None, None)?;

    let all_ivars = globals.store.get_ivars(self_val);
    let chosen: Vec<(IdentId, Value)> = match selection {
        None => all_ivars,
        Some(v) if v.is_nil() => all_ivars,
        Some(v) => match v.try_array_ty() {
            // The list selects; the order stays the object's own
            // (`inspect_i` runs over the instance variables and looks
            // each one up in the list).
            Some(arr) => all_ivars
                .into_iter()
                .filter(|(n, _)| arr.iter().any(|e| e.try_symbol() == Some(*n)))
                .collect(),
            None => {
                let cls = globals
                    .store
                    .get_class_name(v.real_class(&globals.store).id());
                return Err(MonorubyErr::typeerr(format!(
                    "Expected #instance_variables_to_inspect to return an Array or nil, but it returned {cls}"
                )));
            }
        },
    };

    let class_name = globals
        .store
        .get_class_name(self_val.real_class(&globals.store).id());
    let open = format!("#<{}:0x{:016x}", class_name, self_val.id());
    if chosen.is_empty() {
        // `rb_any_to_s`.
        return Ok(Value::string_sprintf(open + ">"));
    }
    // CRuby's `inspect_obj`: each value through `rb_inspect` — its own
    // `#inspect`, dispatched, and escaped where the result encoding
    // cannot show the answer — under `rb_exec_recursive`, so an object
    // reached again from one of its own instance variables is `#<A:0x…
    // ...>`.
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_in};
    let recursive = Value::string_sprintf(format!("{open} ...>"));
    // The values are the ones the object held when `inspect` began
    // (`rb_ivar_foreach_buffered`), whatever an `#inspect` along the way
    // removes — so they are rooted here rather than through the object.
    vm.with_temp_scope(|vm| {
        for (_, val) in &chosen {
            vm.temp_push(*val);
        }
        crate::value::exec_recursive(
            self_val.id(),
            || {
                let resenc = inspect_resenc(globals);
                let mut buf = InspectBuf::new("");
                buf.append_str(&globals.store, &open)?;
                for (i, (name, val)) in chosen.iter().enumerate() {
                    buf.cat(if i == 0 { " " } else { ", " });
                    buf.append_str(&globals.store, &format!("{name}="))?;
                    let s = rb_inspect_in(vm, globals, *val, resenc)?;
                    buf.append(&globals.store, s.as_rstring_inner())?;
                }
                buf.cat(">");
                Ok(buf.into_value())
            },
            recursive,
        )
    })
}

/// `Kernel#p`'s rendering of one argument: `rb_inspect`
/// ([`rb_inspect`](crate::builtins::encoding::rb_inspect)), which
/// dispatches `#inspect` and escapes an answer the result encoding
/// cannot show — `\uXXXX` for Unicode text, `\xXX` for the bytes of
/// any other encoding, a BINARY rendering such as `MatchData#inspect`'s
/// with a non-ASCII group name included (#1907).
#[monoruby_builtin]
fn display_inspect(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    crate::builtins::encoding::rb_inspect(vm, globals, lfp.arg(0))
}

///
/// ### Kernel#class
///
/// - class -> Class
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/class.html]
#[monoruby_builtin]
fn class(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(lfp.self_val().real_class(&globals.store).as_val())
}

/// `Kernel#class` on a receiver of a proven class is that class's real
/// class, a constant.
///
/// Except for an IO: `IO#reopen` moves the receiver to the other stream's
/// class (`Value::change_class`), and a class proof made before the call
/// survives it, so an IO's class is read when asked for.
fn kernel_class_gen(
    state: &mut AbstractState,
    _: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    // Synthetic classes (e.g. BOOL_CLASS) have no backing Module object.
    let Some(module) = recv_class.and_then(|class| store[class.id()].try_get_module()) else {
        return false;
    };
    let real = module.get_real_class();
    if real.id() == IO_CLASS || store[IO_CLASS].get_module().is_ancestor_of(real) {
        return false;
    }
    if let Some(dst) = callsite.dst {
        state.def_C(dst, real.as_val());
    }
    true
}

///
/// ### Kernel#hash
///
/// - hash -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/hash.html]
#[monoruby_builtin]
fn hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The identity (tagged bits for immediates, address for heap
    // objects) folded into the per-process seed (CVE-2011-4815): a
    // Fixnum/Symbol's raw id is identical in every process, so returning it
    // directly would make `14.hash` predictable across processes. The
    // number a Hash files such a key under (`Value::hash_value`).
    Ok(Value::integer(lfp.self_val().identity_hash_value()))
}

///
/// ### Kernel#eql?
///
/// - eql?(other) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/eql=3f.html]
#[monoruby_builtin]
fn eql_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().id() == lfp.arg(0).id()))
}

///
/// ### Kernel#instance_of?
///
/// - instance_of?(klass) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/instance_of=3f.html]
#[monoruby_builtin]
fn instance_of(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let b = lfp.self_val().real_class(&globals.store).id()
        == lfp.arg(0).expect_class_or_module(&globals.store)?.id();
    Ok(Value::bool(b))
}

/// `instance_of?` compares the receiver's *real* class — singleton and
/// iclass links skipped — against the argument. Both sides are known at
/// compile time whenever the argument is a class literal: the receiver-class
/// guard upstream pins `recv_class` exactly, so the whole call folds to a
/// constant and emits nothing at all.
fn kernel_instance_of(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    // Anything that is not a concrete class/module literal — including a
    // literal of the wrong type, which must raise TypeError — falls back.
    let Some(target) = state.is_class_or_module_literal(args) else {
        return false;
    };
    // Synthetic classes (e.g. BOOL_CLASS) have no backing Module object.
    let answer = |class: CachedClass| -> Option<bool> {
        Some(store[class.id()].try_get_module()?.get_real_class().id() == target.id())
    };
    if let Some(recv_class) = recv_class {
        let Some(result) = answer(recv_class) else {
            return false;
        };
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(result));
        }
        true
    } else {
        // Under a same-target membership guard: a function of the admitted
        // class (see `kernel_is_a`).
        class_predicate_under_set_guard(state, ir, ctx, recv, dst, answer)
    }
}

///
/// ### Kernel#method
///
/// - method(name) -> Method
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/method.html]
#[monoruby_builtin]
fn method(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let receiver = lfp.self_val();
    // The name accepts Symbols, Strings, and #to_str convertibles; an
    // error raised by the conversion (e.g. a NoMethodError from #to_str)
    // propagates as-is.
    let method_name = lfp.arg(0).coerce_to_symbol_or_string(vm, globals)?;
    let set = vm.caller_refinements(globals);
    method_object_impl(vm, globals, receiver, method_name, false, set)
}

///
/// ### Kernel#public_method
///
/// - public_method(name) -> Method
///
/// Like `Kernel#method`, restricted to public methods: a private or
/// protected method raises NameError, and the `respond_to_missing?`
/// fallback is consulted with `include_private = false`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/public_method.html]
#[monoruby_builtin]
fn public_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let receiver = lfp.self_val();
    let method_name = lfp.arg(0).coerce_to_symbol_or_string(vm, globals)?;
    let set = vm.caller_refinements(globals);
    method_object_impl(vm, globals, receiver, method_name, true, set)
}

fn method_object_impl(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    method_name: IdentId,
    public_only: bool,
    set: RefinementSetId,
) -> Result<Value> {
    match globals
        .store
        .find_method_for_object(receiver, method_name, set)
    {
        Ok((func_id, visi, owner)) if !public_only || visi == Visibility::Public => {
            let original_name = globals
                .store
                .original_name_by_class_id(receiver.class(), method_name);
            Ok(Value::new_method_named(
                receiver,
                func_id,
                owner,
                method_name,
                original_name,
            ))
        }
        found => {
            // CRuby: if `receiver.respond_to_missing?(name, include_private)`
            // is truthy, return a Method that proxies to `method_missing`.
            if let Some(rtm_fid) = globals.check_method(receiver, IdentId::RESPOND_TO_MISSING_) {
                let responds = vm.invoke_func_inner(
                    globals,
                    rtm_fid,
                    receiver,
                    &[Value::symbol(method_name), Value::bool(!public_only)],
                    None,
                    None,
                )?;
                if responds.as_bool()
                    && let Some(mm_fid) = globals.check_method(receiver, IdentId::METHOD_MISSING)
                {
                    return Ok(Value::new_method_missing_proxy(
                        receiver,
                        mm_fid,
                        method_name,
                        receiver.class(),
                    ));
                }
            }
            // Named against the class the lookup ran in: the receiver's
            // singleton class when it has one — a class always does in
            // CRuby, so `Integer.method(:x)` names `#<Class:Integer>` —
            // and its class otherwise (#1625). monoruby gives every
            // module a singleton class up front where CRuby makes one
            // only once something needs it, so an empty one (no methods
            // of its own, nothing extended) stands for none and a bare
            // `Module.new.method(:x)` names `Module`.
            let class = match receiver.ty() {
                Some(ObjTy::CLASS) => globals.store.get_singleton(receiver)?.id(),
                // A refinement always has a singleton class in CRuby
                // (`refine` gives it one), so the lookup is named
                // against `#<Class:#<refinement:String@M>>`.
                Some(ObjTy::MODULE)
                    if receiver.real_class(&globals.store).id() == REFINEMENT_CLASS =>
                {
                    globals.store.get_singleton(receiver)?.id()
                }
                Some(ObjTy::MODULE) => match globals.store.has_singleton(receiver) {
                    Some(sc)
                        if globals.store.get_method_names(sc.id()).is_empty()
                            && globals.store.get_private_method_names(sc.id()).is_empty()
                            && globals.store.get_protected_method_names(sc.id()).is_empty()
                            && !sc.superclass().is_some_and(|m| m.is_iclass()) =>
                    {
                        receiver.real_class(&globals.store).id()
                    }
                    _ => receiver.class(),
                },
                _ => receiver.class(),
            };
            let visibility = found.ok().map(|(_, visi, _)| visi);
            Err(MonorubyErr::method_name_error(
                &globals.store,
                method_name,
                class,
                visibility,
            ))
        }
    }
}

///
/// ### Kernel#singleton_method
///
/// - singleton_method(name) -> Method
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/singleton_method.html]
#[monoruby_builtin]
fn singleton_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let receiver = lfp.self_val();
    let method_name = lfp.arg(0).expect_symbol_or_to_str(vm, globals)?;
    // CRuby's `rb_obj_singleton_method`: only the singleton class itself
    // and the modules mixed into it count — a method the object's class
    // (or, for a class, its superclass's metaclass) provides is not a
    // singleton method. `nil` / `true` / `false` have none. Private ones
    // are found (#1642).
    let undefined = || {
        MonorubyErr::nameerr_showing(
            format_args!("undefined singleton method '"),
            method_name,
            format_args!("' for '{}'", receiver.inspect(&globals.store)),
            Some(receiver),
        )
    };
    if receiver.is_nil() || receiver == Value::bool(true) || receiver == Value::bool(false) {
        return Err(undefined());
    }
    let Some(singleton) = globals.store.has_singleton_like(receiver) else {
        return Err(undefined());
    };
    let Ok((func_id, _, owner)) =
        globals
            .store
            .find_method_for_class(singleton.id(), method_name, RefinementSetId::EMPTY)
    else {
        return Err(undefined());
    };
    let stop = singleton.get_real_superclass().map(|m| m.id());
    let mut own = false;
    let mut cur = Some(singleton);
    while let Some(m) = cur {
        if !m.is_iclass() && Some(m.id()) == stop {
            break;
        }
        if m.id() == owner {
            own = true;
            break;
        }
        cur = m.superclass();
    }
    if !own {
        return Err(undefined());
    }
    let class_id = singleton.id();
    let original_name = globals
        .store
        .original_name_by_class_id(class_id, method_name);
    Ok(Value::new_method_named(
        receiver,
        func_id,
        owner,
        method_name,
        original_name,
    ))
}

///
/// ### Kernel#singleton_class
///
/// - singleton_class -> Class
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/singleton_class.html]
/// CRuby warns once when a chilled String is about to gain a singleton
/// class or an instance variable, exactly as it does for a mutation
/// (`singleton_class_of` and `rb_ivar_set` both run the chilled check).
fn warn_if_chilled_string(
    vm: &mut Executor,
    globals: &mut Globals,
    mut recv: Value,
) -> Result<()> {
    if recv.is_rstring().is_some() {
        recv.warn_chilled_mutation(vm, globals)?;
    }
    Ok(())
}

#[monoruby_builtin]
fn singleton_class(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // A pooled String (a deduplicated `"..."` literal under
    // frozen-string-literal, `-str`) can never be given a singleton
    // class: `Store::get_singleton` refuses it. Any other frozen String
    // gets a frozen one, as in CRuby.
    let recv = lfp.self_val();
    warn_if_chilled_string(vm, globals, recv)?;
    let s = lfp.self_val().get_singleton(&mut globals.store)?;
    // MRI's `rb_singleton_class`: for a Class receiver, the exposed
    // eigenclass is made to belong to its *own* eigenclass — building
    // S(S(C)) re-links S(C)'s class pointer, so class methods defined
    // on the meta-metaclass (of this class or an ancestor) dispatch on
    // it (`D.singleton_class.ham`).
    if lfp.self_val().is_class_or_module().is_some() {
        let sid = s.as_class_id();
        globals.store.get_metaclass(sid);
    }
    Ok(s)
}

///
/// ### Kernel#methods
///
/// - methods(include_inherited = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/methods.html]
#[monoruby_builtin]
fn methods(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let inherited_too = lfp.try_arg(0).is_none() || lfp.arg(0).as_bool();
    Ok(Value::array_from_vec(if !inherited_too {
        let class_id = match globals.store.has_singleton(lfp.self_val()) {
            Some(module) => module.id(),
            None => return Ok(Value::array_empty()),
        };
        globals.store.get_method_names(class_id)
    } else {
        let class_id = lfp.self_val().class();
        globals.store.get_method_names_inherit(class_id, false)
    }))
}

///
/// ### Kernel#private_methods
///
/// - private_methods(include_inherited = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/private_methods.html]
#[monoruby_builtin]
fn private_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let inherited_too = lfp.try_arg(0).is_none() || lfp.arg(0).as_bool();
    let class_id = lfp.self_val().class();
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_private_method_names_direct(class_id)
    } else {
        globals.store.get_private_method_names_inherit(class_id)
    }))
}

///
/// ### Kernel#protected_methods
///
/// - protected_methods(include_inherited = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/protected_methods.html]
#[monoruby_builtin]
fn protected_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let inherited_too = lfp.try_arg(0).is_none() || lfp.arg(0).as_bool();
    let class_id = lfp.self_val().class();
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_protected_method_names_direct(class_id)
    } else {
        globals.store.get_protected_method_names_inherit(class_id)
    }))
}

///
/// ### Kernel#public_methods
///
/// - public_methods(include_inherited = true) -> [Symbol]
///
/// monoruby's `methods` already returns the public/protected union; we
/// implement `public_methods` as the same set, matching CRuby for the
/// non-protected cases.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/public_methods.html]
#[monoruby_builtin]
fn public_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let inherited_too = lfp.try_arg(0).is_none() || lfp.arg(0).as_bool();
    let class_id = lfp.self_val().class();
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_public_method_names_direct(class_id)
    } else {
        globals.store.get_method_names_inherit(class_id, false)
    }))
}

///
/// ### Kernel#singleton_methods
///
/// - singleton_methods(inherited_too = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/singleton_methods.html]
#[monoruby_builtin]
fn singleton_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = match globals.store.has_singleton_like(lfp.self_val()) {
        Some(module) => module.id(),
        None => return Ok(Value::array_empty()),
    };
    let inherited_too = lfp.try_arg(0).is_none() || lfp.arg(0).as_bool();
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_method_names(class_id)
    } else {
        globals.store.get_method_names_inherit(class_id, true)
    }))
}

/// True for a syntactically valid instance-variable name
/// (`rb_is_instance_name`): `@` followed by an identifier whose first
/// character is not a digit (and not another `@`, which would be a
/// class variable). The name is walked in its own encoding — a
/// multibyte character is an identifier character whatever its bytes
/// are — and a name in an encoding that is not ASCII-compatible is no
/// name at all.
fn is_valid_ivar_name(bytes: &[u8], enc: Encoding) -> bool {
    bytes
        .strip_prefix(b"@")
        .is_some_and(|rest| is_identifier_bytes(rest, enc))
}

/// `@@` followed by an identifier (`rb_is_class_name`).
pub(crate) fn is_valid_cvar_name(bytes: &[u8], enc: Encoding) -> bool {
    bytes
        .strip_prefix(b"@@")
        .is_some_and(|rest| is_identifier_bytes(rest, enc))
}

/// An attribute name (`rb_is_attr_name`): a local-variable or a
/// constant name, so an identifier with nothing after it — no `?`,
/// `!` or `=`.
pub(crate) fn is_valid_attr_name(bytes: &[u8], enc: Encoding) -> bool {
    is_identifier_bytes(bytes, enc)
}

/// A non-empty identifier that does not start with a digit, walked in
/// its own encoding.
fn is_identifier_bytes(rest: &[u8], enc: Encoding) -> bool {
    if !enc.is_ascii_compatible() {
        return false;
    }
    if rest.first().is_none_or(|c| c.is_ascii_digit()) {
        return false;
    }
    let mut pos = 0;
    while pos < rest.len() {
        let c = rest[pos];
        // An ASCII byte at a character boundary is a character of its
        // own in every ASCII-compatible encoding.
        if c.is_ascii() {
            if c != b'_' && !c.is_ascii_alphanumeric() {
                return false;
            }
            pos += 1;
        } else {
            pos += crate::value::rvalue::char_width_at(enc, rest, pos);
        }
    }
    true
}

/// Build a `NameError` for the `instance_variable_*` / `class_variable_*`
/// reflection methods, carrying `name_value` verbatim as `#name` (CRuby
/// preserves the exact argument object, which the spec checks with
/// `equal?`) and `receiver` as `#receiver`. The exception object is
/// pre-materialized and attached as the error's `original` so those
/// ivars survive being caught.
pub(crate) fn name_error_reflection(
    globals: &mut Globals,
    msg: String,
    name_value: Value,
    receiver: Value,
) -> MonorubyErr {
    let exc = Value::new_exception_from(msg.clone(), NAME_ERROR_CLASS);
    let _ = globals.store.set_ivar(exc, IdentId::_NAME, name_value);
    let _ = globals
        .store
        .set_ivar(exc, IdentId::_RECEIVER, receiver);
    MonorubyErr::nameerr(msg).with_original(exc)
}

/// [`name_error_reflection`] with the message *before*, *name*,
/// *after* — the name's own bytes, kept as they are when they are not
/// UTF-8 (CRuby formats the String itself into the message).
pub(crate) fn name_error_reflection_bytes(
    globals: &mut Globals,
    before: &str,
    name: &[u8],
    enc: Encoding,
    after: &str,
    name_value: Value,
    receiver: Value,
) -> MonorubyErr {
    let raw = [before.as_bytes(), name, after.as_bytes()].concat();
    let err = name_error_reflection(
        globals,
        String::from_utf8_lossy(&raw).into_owned(),
        name_value,
        receiver,
    );
    // A name that is not UTF-8 is shown as its own bytes.
    if std::str::from_utf8(&raw).is_err()
        && let Some(mut exc) = err.original
        && let Some(inner) = exc.is_exception_mut()
    {
        inner.raw_message = Some((raw, enc));
    }
    err
}

/// CRuby's `check_setter_id`: the name argument of a reflection method
/// that names a variable, a constant or an attribute of *receiver*.
///
/// A Symbol is the name; anything else is a String or what `to_str`
/// answers (`rb_check_string_type`, TypeError "is not a symbol nor a
/// string" otherwise), refused before it is looked at when its bytes
/// are broken. A name *valid* does not accept is the NameError *before*
/// name *after*, carrying the receiver and — as `#name` — the name as
/// it was given: the Symbol, or the String itself (the spec checks it
/// with `equal?`; for a `to_str` object, the String that answered).
pub(crate) fn setter_name_id(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    arg: Value,
    valid: fn(&[u8], Encoding) -> bool,
    before: &str,
    after: &str,
) -> Result<IdentId> {
    match setter_name_check(vm, globals, receiver, arg, valid, before, after)? {
        CheckedName::Id(id) => Ok(id),
        CheckedName::Unknown(s) => {
            crate::builtins::string::intern_name_string(&globals.store, s.as_rstring_inner())
        }
    }
}

/// `rb_check_id`'s answer for a name argument: the Symbol the name is,
/// or — when no Symbol of that name exists, so that nothing can be
/// defined under it — the name as the String that was given (what
/// `to_str` answered). A lookup that is bound to fail raises with that
/// String as `NameError#name` instead of making a Symbol for it.
pub(crate) enum CheckedName {
    Id(IdentId),
    Unknown(Value),
}

/// The NameError *before* name *after* about a name no Symbol exists
/// for ([`CheckedName::Unknown`]): `#name` is the String itself.
pub(crate) fn name_error_unknown(
    globals: &mut Globals,
    before: &str,
    name: Value,
    after: &str,
    receiver: Value,
) -> MonorubyErr {
    let inner = name.as_rstring_inner();
    let (bytes, enc) = (inner.as_bytes().to_vec(), inner.encoding());
    name_error_reflection_bytes(globals, before, &bytes, enc, after, name, receiver)
}

/// `rb_check_id` for a name argument with no shape of its own to check
/// (a method name): the Symbol, or the String no Symbol exists for.
pub(crate) fn checked_name(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
) -> Result<CheckedName> {
    if let Some(sym) = arg.try_symbol() {
        return Ok(CheckedName::Id(sym));
    }
    let Some(s) = arg.check_string_type(vm, globals)? else {
        return Err(MonorubyErr::is_not_symbol_nor_string(&globals.store, arg));
    };
    let inner = s.as_rstring_inner();
    crate::builtins::string::check_symbol_bytes(&globals.store, inner, true)?;
    Ok(
        match crate::builtins::string::existing_name_id(inner) {
            Some(id) => CheckedName::Id(id),
            None => CheckedName::Unknown(s.into()),
        },
    )
}

/// `__existing_sym(str)`: the Symbol of that name when there is one,
/// `nil` otherwise — `rb_check_id` for the builtins written in Ruby,
/// which must not make a Symbol of a name they are about to refuse.
#[monoruby_builtin]
fn existing_sym(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(match checked_name(vm, globals, lfp.arg(0))? {
        CheckedName::Id(id) => Value::symbol(id),
        CheckedName::Unknown(_) => Value::nil(),
    })
}

/// `__keyword_order(*names)`: the keys of the keyword arguments the
/// calling method was called with, in the order they were written — the
/// literal `k: v` pairs by name and the keys of each `**hash`, as the
/// keyword Hash of a `**kw` parameter would have them — or `nil` when
/// the call cannot be read back. *names* are keywords the method knows
/// it was given.
///
/// A method that declares its keywords (`by:`, `to:`) is specialized by
/// the JIT where one with a keyword rest is not, but it no longer sees
/// the order they came in. The few that show it (`Numeric#step`, in
/// `ArithmeticSequence#inspect`) ask here, on the path that needs it.
///
/// The call is the site that entered the frame below this one; a
/// built-in that forwards its arguments (`send`, `public_send`,
/// `Method#call`) is read through to the site that called it. A `**hash`
/// operand is read from the caller's register, which is where the
/// argument binder read it and which nothing has written since: the
/// caller is suspended in that call.
///
/// A caller that only passes its own keywords along (`def f(...) =
/// g(...)`, `def f(**k) = g(**k)`) may never have built that Hash: the
/// JIT routes the keywords of *its* call straight to the callee, and the
/// register is still nil. When the keys found lack one of *names*, such
/// a nil is read as the keywords of the call that entered the caller.
#[monoruby_builtin]
fn keyword_order(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let names = lfp.arg(0).as_array();
    let complete = |keys: &[Value]| names.iter().all(|name| keys.iter().any(|k| k.id() == name.id()));
    let seen = keyword_order_of_caller(vm, globals, false);
    let keys = match seen {
        Some(keys) if complete(&keys) => Some(keys),
        seen => keyword_order_of_caller(vm, globals, true).or(seen),
    };
    Ok(keys.map(Value::array_from_vec).unwrap_or_default())
}

fn keyword_order_of_caller(
    vm: &Executor,
    globals: &Globals,
    through_nil: bool,
) -> Option<Vec<Value>> {
    // The frame of the method that asks.
    let mut cfp = vm.cfp().prev()?;
    let callid = loop {
        if let Some((_, callid)) = crate::codegen::runtime::entered_by(globals, cfp) {
            break callid;
        }
        cfp = cfp.prev()?;
        if globals.store[cfp.lfp().func_id()].is_iseq().is_some() {
            return None;
        }
    };
    let mut keys = vec![];
    keyword_keys_of_site(globals, callid, cfp.prev()?, through_nil, &mut keys)?;
    Some(keys)
}

/// The keyword keys the call site *callid* of the frame *caller* passes,
/// in order, appended to *keys*.
fn keyword_keys_of_site(
    globals: &Globals,
    callid: CallSiteId,
    caller: crate::executor::Cfp,
    through_nil: bool,
    keys: &mut Vec<Value>,
) -> Option<()> {
    use crate::globals::KwElem;
    let cs = &globals.store[callid];
    for (i, elem) in cs.kw_order().iter().enumerate() {
        match elem {
            // `f(a: 1, b: 2, a: 3)` passes `{b: 2, a: 3}`.
            KwElem::Kw(_) if cs.kw_overwritten_literal(i) => {}
            KwElem::Kw(name) => keys.push(Value::symbol(*name)),
            KwElem::Splat => {
                let v = caller.lfp().register(cs.kw_pos + i)?;
                if let Some(h) = v.try_hash_ty() {
                    keys.extend(h.keys());
                    continue;
                }
                let entered = crate::codegen::runtime::entered_by(globals, caller);
                // A `(...)` trampoline that has not materialized its
                // arguments holds the id of the call that entered it
                // (`resolve_lazy_forwarding`).
                let marker = cs.forwarding
                    && v.try_fixnum().is_some_and(|orig| {
                        entered.is_some_and(|(_, callid)| callid.get() as i64 == orig)
                    });
                let passes_its_own = cs.forwarding
                    || globals.store[caller.lfp().func_id()]
                        .kw_rest()
                        .is_some();
                if marker || (v.is_nil() && through_nil && passes_its_own) {
                    if let Some((_, entered)) = entered {
                        keyword_keys_of_site(globals, entered, caller.prev()?, through_nil, keys)?;
                    }
                } else if !v.is_nil() {
                    return None;
                }
            }
        }
    }
    Some(())
}

/// [`setter_name_id`] for a reader or a remover, which does not intern
/// a name it has no Symbol for ([`CheckedName`]).
pub(crate) fn setter_name_check(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    arg: Value,
    valid: fn(&[u8], Encoding) -> bool,
    before: &str,
    after: &str,
) -> Result<CheckedName> {
    if let Some(sym) = arg.try_symbol() {
        // The usual case, under one read of the table and with no copy
        // of the name.
        if sym.with_ident_name(|name, enc| valid(name.as_bytes(), enc.unwrap_or(Encoding::UTF8))) {
            return Ok(CheckedName::Id(sym));
        }
        let ident = sym.get_ident_name_clone();
        let enc = sym.symbol_encoding().unwrap_or(Encoding::UTF8);
        return Err(name_error_reflection_bytes(
            globals,
            before,
            ident.as_bytes(),
            enc,
            after,
            arg,
            receiver,
        ));
    }
    let Some(s) = arg.check_string_type(vm, globals)? else {
        return Err(MonorubyErr::is_not_symbol_nor_string(&globals.store, arg));
    };
    let inner = s.as_rstring_inner();
    crate::builtins::string::check_symbol_bytes(&globals.store, inner, true)?;
    if !valid(inner.as_bytes(), inner.encoding()) {
        let (name, enc) = (inner.as_bytes().to_vec(), inner.encoding());
        return Err(name_error_reflection_bytes(
            globals, before, &name, enc, after, s, receiver,
        ));
    }
    Ok(
        match crate::builtins::string::existing_name_id(inner) {
            Some(id) => CheckedName::Id(id),
            None => CheckedName::Unknown(s.into()),
        },
    )
}

/// The name argument of `instance_variable_get` / `_set` /
/// `_defined?` / `remove_instance_variable` ([`setter_name_id`]).
fn ivar_name_id(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    arg: Value,
) -> Result<IdentId> {
    setter_name_id(
        vm,
        globals,
        receiver,
        arg,
        is_valid_ivar_name,
        "'",
        "' is not allowed as an instance variable name",
    )
}

/// [`ivar_name_id`] without interning ([`setter_name_check`]).
fn ivar_name_check(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    arg: Value,
) -> Result<CheckedName> {
    setter_name_check(
        vm,
        globals,
        receiver,
        arg,
        is_valid_ivar_name,
        "'",
        "' is not allowed as an instance variable name",
    )
}

///
/// ### Kernel#instance_variable_defined?
///
/// - instance_variable_defined?(var) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/instance_variable_defined=3f.html]
#[monoruby_builtin]
fn iv_defined(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // A name no Symbol exists for names no variable.
    let CheckedName::Id(id) = ivar_name_check(vm, globals, lfp.self_val(), lfp.arg(0))? else {
        return Ok(Value::bool(false));
    };
    let b = globals.store.get_ivar(lfp.self_val(), id).is_some();
    Ok(Value::bool(b))
}

///
/// ### Kernel#instance_variable_set
///
/// - instance_variable_set(var, value) -> Object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/instance_variable_set.html]
#[monoruby_builtin]
fn iv_set(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    warn_if_chilled_string(vm, globals, lfp.self_val())?;
    let id = ivar_name_id(vm, globals, lfp.self_val(), lfp.arg(0))?;
    let val = lfp.arg(1);
    globals.store.set_ivar(lfp.self_val(), id, val)?;
    Ok(val)
}

///
/// ### Kernel#instance_variable_get
///
/// - instance_variable_get(var) -> Object | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/instance_variable_get.html]
#[monoruby_builtin]
fn iv_get(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // A name no Symbol exists for names no variable.
    let CheckedName::Id(id) = ivar_name_check(vm, globals, lfp.self_val(), lfp.arg(0))? else {
        return Ok(Value::nil());
    };
    let v = globals
        .store
        .get_ivar(lfp.self_val(), id)
        .unwrap_or_default();
    Ok(v)
}

///
/// ### Kernel#instance_variables
///
/// - instance_variables -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/instance_variables.html]
#[monoruby_builtin]
fn iv(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let iter = globals
        .store
        .get_ivars(lfp.self_val())
        .into_iter()
        .map(|(id, _)| Value::symbol(id));
    Ok(Value::array_from_iter(iter))
}

///
/// ### Kernel#remove_instance_variable
///
/// - remove_instance_variable(name) -> Object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/remove_instance_variable.html]
#[monoruby_builtin]
fn iv_remove(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let id = match ivar_name_check(vm, globals, lfp.self_val(), lfp.arg(0))? {
        CheckedName::Id(id) => id,
        CheckedName::Unknown(name) => {
            // `rb_obj_remove_instance_variable`: the frozen check comes
            // before the name is looked up.
            lfp.self_val().ensure_not_frozen(&globals.store)?;
            return Err(name_error_unknown(
                globals,
                "instance variable ",
                name,
                " not defined",
                lfp.self_val(),
            ));
        }
    };
    globals.store.remove_ivar(lfp.self_val(), id)
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// `Kernel.__location_node_id` answers -1 for anything it cannot
    /// look up: no path, no extent, a file that cannot be read, an
    /// extent no node has. (What it answers for a real location is in
    /// tests/error_highlight.rs, which needs a script on disk.)
    #[test]
    fn location_node_id_without_a_node() {
        let v = run_test_no_result_check(
            r#"
            [Kernel.__location_node_id("/nonexistent/x.rb", 5),
             Kernel.__location_node_id(nil, 5),
             Kernel.__location_node_id("/nonexistent/x.rb", nil),
             Kernel.__location_node_id("/nonexistent/x.rb", -1),
             Kernel.__location_node_id("/nonexistent/x.rb", 2**70),
             Kernel.__location_node_id("/dev/null", 5)] == [-1] * 6
            "#,
        );
        assert_eq!(v, crate::Value::bool(true));
    }

    /// The extent of a node is one Fixnum; a source too large for that
    /// has none.
    #[test]
    fn node_extent_packing() {
        use super::node_extent_value;
        use crate::ast::Loc;
        assert_eq!(node_extent_value(&Loc(0, 0)), crate::Value::integer(0));
        assert_eq!(
            node_extent_value(&Loc(3, 9)),
            crate::Value::integer((3 << 31) | 9)
        );
        assert_eq!(node_extent_value(&Loc(0, 1 << 31)), crate::Value::nil());
        assert_eq!(node_extent_value(&Loc(9, 3)), crate::Value::nil());
    }

    /// macOS only: CRuby's `rb_str_encode_ospath` turns a feature
    /// String that is neither BINARY nor UTF-8 into a UTF-8 one before
    /// `require` / `load` look at it. Checked here as a function of the
    /// platform, since the differential tests can only show the
    /// platform they run on.
    #[test]
    fn feature_string_encoding_goes_through_the_ospath_rule() {
        use super::encode_ospath;
        use crate::value::Encoding;
        let globals = crate::Globals::new_test();
        let store = &globals.store;
        // "\u65E5" in EUC-JP and in UTF-8.
        let (euc, utf8) = (&b"\xC6\xFC.rb"[..], "\u{65E5}.rb".as_bytes());
        for enc in [Encoding::UsAscii, Encoding::EUC_JP, Encoding::Iso8859(1)] {
            // Linux: the name as it is, in its own encoding.
            assert_eq!(
                encode_ospath(store, b"a.rb", enc, false),
                (b"a.rb"[..].into(), enc)
            );
            assert_eq!(encode_ospath(store, euc, enc, false), (euc.into(), enc));
            // macOS: UTF-8.
            assert_eq!(
                encode_ospath(store, b"a.rb", enc, true),
                (b"a.rb"[..].into(), Encoding::UTF8)
            );
        }
        // ... transcoded when the name is not ASCII only (#2235),
        assert_eq!(
            encode_ospath(store, euc, Encoding::EUC_JP, true),
            (utf8.into(), Encoding::UTF8)
        );
        // and left alone when it cannot be.
        assert_eq!(
            encode_ospath(store, b"\xC6.rb", Encoding::EUC_JP, true),
            (b"\xC6.rb"[..].into(), Encoding::EUC_JP)
        );
        assert_eq!(
            encode_ospath(store, euc, Encoding::UsAscii, true),
            (euc.into(), Encoding::UsAscii)
        );
        for enc in [Encoding::Ascii8, Encoding::UTF8] {
            for name in [&b"a.rb"[..], euc] {
                for utf8_ospath in [true, false] {
                    assert_eq!(
                        encode_ospath(store, name, enc, utf8_ospath),
                        (name.into(), enc)
                    );
                }
            }
        }
    }

    #[test]
    fn sprintf_renderings_are_ascii_8bit() {
        // The `#<…>` form an object falls back on when it has no
        // better `#to_s` comes from `rb_sprintf`, whose buffer starts
        // with no encoding — so an all-ASCII rendering comes back
        // ASCII-8BIT, where a *name* (`rb_usascii_str_new`) is
        // US-ASCII (#1494).
        run_test_once(
            r#"
              class Zt; end
              St = Struct.new(:a)
              Et = Class.new(StandardError)
              o = Zt.new
              o.instance_variable_set(:@a, 1)
              [
                Class.new.to_s.encoding.name,
                Class.new.inspect.encoding.name,
                Module.new.to_s.encoding.name,
                Zt.to_s.encoding.name,
                Zt.singleton_class.to_s.encoding.name,
                Zt.new.to_s.encoding.name,
                Zt.new.inspect.encoding.name,
                o.inspect.encoding.name,
                St.to_s.encoding.name,
                St.new(1).inspect.encoding.name,
                Data.define(:a).new(a: 1).inspect.encoding.name,
                Et.new("x").inspect.encoding.name,
                1.method(:to_s).inspect.encoding.name,
                Integer.instance_method(:to_s).inspect.encoding.name,
                binding.inspect.encoding.name,
                /a/.match("a").inspect.encoding.name,
                Set[1].inspect.encoding.name,
                [1].each.inspect.encoding.name,
                [1].lazy.map { |x| x }.inspect.encoding.name,
                (1..10).step(2).inspect.encoding.name,
                Fiber.new {}.inspect.encoding.name,
                ObjectSpace::WeakMap.new.inspect.encoding.name,
                Module.new { refine(String) {} }.refinements[0].inspect.encoding.name,
                Encoding::UTF_8.inspect.encoding.name,
                Encoding::Converter.new("UTF-8", "EUC-JP").inspect.encoding.name,
              ]
            "#,
        );
    }

    #[test]
    fn sprintf_rendering_keeps_a_wider_name() {
        // A non-ASCII argument appended along the way gives the
        // rendering *its* encoding instead of ASCII-8BIT — and the
        // rendering itself is never escaped, only the values it
        // embeds (#1494).
        run_test_once(
            r#"
              class Zあt; end
              [
                Zあt.new.to_s.encoding.name,
                Zあt.new.inspect.encoding.name,
                Zあt.new.inspect.sub(/0x\h+/, "0xX"),
                RuntimeError.new("あ").inspect.encoding.name,
                RuntimeError.new("あ").inspect,
                RuntimeError.new("あ".encode("EUC-JP")).inspect.encoding.name,
              ]
            "#,
        );
    }

    #[test]
    fn sprintf_rendering_escapes_only_what_it_embeds() {
        // Under a result encoding that cannot show non-ASCII, CRuby
        // escapes the values a `#<…>` rendering embeds — through
        // `rb_inspect` — and leaves the rendering itself alone. So the
        // class name stays as it is (and keeps the rendering UTF-8)
        // while the ivar beside it is escaped (#1494).
        run_test_once(
            r#"
              class Zえ; end
              class Zお; end
              o = Zえ.new
              o.instance_variable_set(:@a, "あ")
              n = Zえ.new
              n.instance_variable_set(:@a, Zお.new)
              Encoding.default_external = Encoding::US_ASCII
              [
                Zえ.new.inspect.sub(/0x\h+/, "0xX"),
                Zえ.new.inspect.encoding.name,
                o.inspect.sub(/0x\h+/, "0xX"),
                o.inspect.encoding.name,
                # The *nested* rendering is a value, so it is escaped
                # where the one around it is not.
                n.inspect.gsub(/0x\h+/, "0xX"),
                n.inspect.encoding.name,
                /あ/.match("あ").inspect,
                /あ/.match("あ").inspect.encoding.name,
                [1, "あ"].each.inspect,
                RuntimeError.new("あ").inspect,
                RuntimeError.new("あ").inspect.encoding.name,
              ]
            "#,
        );
    }

    #[test]
    fn regexp_renders_a_non_utf8_pattern_by_value() {
        // `rb_reg_desc` escapes what the result encoding cannot show,
        // and the value it escapes is the character's *bytes*: one
        // `\x{…}` per multi-byte character of the pattern's own
        // encoding, `\xNN` for a byte that is a character on its own or
        // starts none. Rendering the bytes through UTF-8 instead put
        // replacement characters there (#1516).
        run_test_once(
            r#"
              pats = [
                ["euc",       "\xa4\xa2".dup.force_encoding("EUC-JP")],
                ["sjis",      "\x82\xa0".dup.force_encoding("Shift_JIS")],
                ["bin",       "\xff\xfe".dup.force_encoding("ASCII-8BIT")],
                ["binascii",  "ab".dup.force_encoding("ASCII-8BIT")],
                ["utf8",      "あ"],
                ["us",        "ab"],
                ["euc-mixed", "a\xa4\xa2b".dup.force_encoding("EUC-JP")],
                ["euc-3byte", "\x8f\xa2\xaf".dup.force_encoding("EUC-JP")],
                ["bin-mixed", "a\xffb".dup.force_encoding("ASCII-8BIT")],
              ]
              pats.map do |name, pt|
                r = Regexp.new(pt)
                [name, r.encoding.name, r.inspect.bytes, r.inspect.encoding.name,
                 r.to_s.bytes, r.to_s.encoding.name, r.source.bytes, r.fixed_encoding?, r.options]
              end
            "#,
        );
    }

    #[test]
    fn regexp_rendering_follows_the_result_encoding() {
        // Which characters are escaped is the result encoding's
        // business, so a pattern in *that* encoding comes back as its
        // own bytes and every other is escaped — a UTF-8 pattern
        // included, once the result encoding cannot show it (#1516).
        run_test_once(
            r#"
              r = Regexp.new("\xa4\xa2".dup.force_encoding("EUC-JP"))
              u = Regexp.new("あ")
              before = [r.inspect, r.inspect.encoding.name, u.inspect, u.inspect.encoding.name]
              Encoding.default_external = Encoding::EUC_JP
              euc = [r.inspect.bytes, r.inspect.encoding.name, u.inspect.bytes, u.inspect.encoding.name]
              Encoding.default_external = Encoding::US_ASCII
              us = [r.inspect.bytes, r.inspect.encoding.name, u.inspect.bytes, u.inspect.encoding.name]
              [before, euc, us]
            "#,
        );
    }

    #[test]
    fn regexp_n_flag_is_the_modifier_not_the_encoding() {
        // CRuby's `ARG_ENCODING_NONE` records that the `n` modifier was
        // *written*. It is not a property of the encoding the regexp
        // settled on: a pattern built from a BINARY string is
        // ASCII-8BIT without it, and `Regexp::NOENCODING` carries it
        // while the regexp stays US-ASCII (#1516).
        run_test_once(
            r#"
              [
                [/\xff/n, /a/, /a/u, /a/e,
                 Regexp.new("\xff\xfe".dup.force_encoding("ASCII-8BIT")),
                 Regexp.new("ab".dup.force_encoding("ASCII-8BIT")),
                 Regexp.new("\xa4\xa2".dup.force_encoding("EUC-JP")),
                 Regexp.new("あ"),
                 Regexp.new("ab", Regexp::NOENCODING),
                ].map { |r| [r.options, r.encoding.name, r.fixed_encoding?, r.inspect] },
                [/a/.to_s.encoding.name, /あ/.to_s.encoding.name, /\xff/n.to_s.encoding.name],
              ]
            "#,
        );
    }

    #[test]
    fn regexp_union_keeps_a_members_bytes() {
        // A union's source is built from its members' `#to_s`, so a
        // member whose pattern is not UTF-8 used to arrive as
        // replacement characters — which the union then failed to
        // match with. And pinning the result to BINARY because a member
        // was is not the `n` modifier, so the union carries no `n`
        // (#1516).
        run_test_once(
            r#"
              e = "\xa4\xa2".dup.force_encoding("EUC-JP")
              subj = "x\xa4\xa2y".dup.force_encoding("EUC-JP")
              u = Regexp.union(Regexp.new(e), /b/)
              bin = Regexp.union(/a/, "b/c", /\xff/n)
              str = Regexp.union("\xff\xfe".dup.force_encoding("ASCII-8BIT"), /b/)
              [
                [u.encoding.name, u.source.bytes, u.inspect, !!(u =~ subj)],
                [bin.inspect, bin.options, bin.encoding.name, bin.fixed_encoding?],
                [str.inspect, str.options, str.encoding.name],
                [!!(bin =~ "\xff".dup.force_encoding("ASCII-8BIT")), !!(bin =~ "a")],
              ]
            "#,
        );
    }

    #[test]
    fn regexp_inspect_carries_the_patterns_encoding() {
        // `rb_reg_desc` escapes what the result encoding cannot show,
        // as any `#inspect` does, but associates the *pattern's*
        // encoding rather than the result's — so the answer does not
        // depend on the locale (#1494).
        run_test_once(
            r#"
              [
                /ab/.inspect.encoding.name,
                /あ/.inspect.encoding.name,
                /ab/u.inspect.encoding.name,
                /\xff/n.inspect.encoding.name,
                /あ/.inspect,
                /ab/.inspect,
              ]
            "#,
        );
    }

    #[test]
    fn clone_freeze_coverage() {
        // Kernel#clone `freeze:` keyword: forced frozen state, ArgumentError on
        // a bad value, and `freeze: nil` inheriting the original's state.
        run_test_once(
            r##"(o=Object.new; a=o.clone(freeze: true).frozen?; b=(x="s".freeze; x.clone(freeze: false).frozen?); c=(begin; o.clone(freeze: 1); rescue => e; e.class; end); d=o.clone(freeze: nil).frozen?; e2=("f".freeze.clone(freeze: nil).frozen?); [a,b,c,d,e2])"##,
        );
        // `freeze:` is forwarded to #initialize_clone as a keyword argument.
        run_test_once(
            r##"(class KC; def initialize_clone(orig, **kw); $rec=kw; super(orig); end; end; obj=KC.new; obj.clone(freeze: true); r1=($rec == {freeze: true}); class KC2; def initialize_clone(orig); super; end; end; r2=(begin; KC2.new.clone(freeze: true); rescue => e; e.class; end); [r1, r2])"##,
        );
    }

    #[test]
    fn method_callee_coverage() {
        // __method__/__callee__ inside a define_method body, through send, and
        // in a normal method; nil outside any method.
        run_test_once(
            r##"(class MC; define_method(:dm){ [__method__, __callee__] }; def from_send; send "__method__"; end; def normal; __method__; end; end; o=MC.new; [o.dm, o.from_send, o.normal, (__method__)])"##,
        );
    }

    #[test]
    fn callee_reports_the_alias() {
        // `__callee__` names the alias the call site dispatched, while
        // `__method__` stays on the definition name — including from a
        // block, from a `define_method` body, and through an alias of one.
        run_test_once(
            r##"
            class CA
              def f; [__method__, __callee__]; end
              alias_method :g, :f
              alias h f
              def blk; (1..2).map { [__method__, __callee__] }; end
              alias blk2 blk
              define_method(:dm) { [__method__, __callee__] }
              alias dm2 dm
              def plain; helper; end
              private def helper; [__method__, __callee__]; end
            end
            # Dispatched from a native frame (`send`) or from `super`,
            # the call site names something other than this frame's
            # method, so the definition name stands.
            class CB < CA
              def f; super; end
              alias sup f
            end
            o = CA.new
            [o.f, o.g, o.h, o.blk, o.blk2, o.dm, o.dm2, o.plain,
             CB.new.sup, [__method__, __callee__]]
            "##,
        );
        // `method_missing` keeps its own name: the call site named a
        // method that does not resolve to this frame's body.
        run_test_once(
            r##"
            class CM
              def method_missing(name, *) = [__method__, __callee__]
              def respond_to_missing?(*) = true
            end
            CM.new.no_such_method
            "##,
        );
    }

    #[test]
    fn regexp_match_crosses_ruby_level_builtins() {
        // A `$~` set by a native method under a core builtin that
        // monoruby happens to implement in Ruby (`Enumerable#map`,
        // `#each_with_index`, …) must still be visible to the user
        // block — CRuby implements those in C, and a C frame owns no
        // `$~` scope.
        run_test(
            r##"
            a = "wawa".to_enum(:scan, /./).map { $& }
            b = []
            "wawa".to_enum(:scan, /./).each { b << $& }
            c = ["abc", "xyz"].grep(/b/)
            d = $&
            [a, b, c, d]
            "##,
        );
    }

    #[test]
    fn sprintf_char_uses_the_format_encoding() {
        // `%c` is CRuby's `rb_enc_uint_chr`: a Unicode scalar for a
        // Unicode format string, the raw byte image of the character
        // for every other encoding (9415601 == 0x8FABB1 is EUC-JP `é`).
        run_test_once(
            r##"
            euc = "%c".dup.force_encoding("euc-jp")
            r1 = sprintf(euc, 9415601)
            r2 = euc % 9415601
            r3 = sprintf("%c", 1286)
            r4 = sprintf("%c", "ش")
            e = begin; sprintf("%c".encode("ASCII"), 1286); rescue => ex; [ex.class, ex.message]; end
            [r1.encoding.name, r1.bytes, r2.encoding.name, r2.bytes, r3.bytes, r4.bytes, e]
            "##,
        );
    }

    #[test]
    fn sprintf_keeps_invalid_bytes() {
        // CRuby does not substitute U+FFFD: the argument's bytes reach
        // the result verbatim, which simply reports
        // `valid_encoding? == false`.
        run_test_once(
            r##"
            a = sprintf("good day %{invalid}", invalid: "\x80")
            b = sprintf("good day %s", "\x80")
            c = "good day %s" % "\x80"
            [a.bytes, a.encoding.name, a.valid_encoding?,
             b.bytes, b.valid_encoding?, c.bytes, c.valid_encoding?]
            "##,
        );
    }

    #[test]
    fn sprintf_char_across_encodings() {
        // Every non-Unicode `%c` reads its Integer as the character's
        // own byte image; the two error kinds follow CRuby (a
        // single-byte encoding's code space overflows with RangeError,
        // an ill-formed byte image is an `ArgumentError`).
        run_test_once(
            r##"
            def c(enc, v)
              begin
                ("%c".dup.force_encoding(enc) % v).bytes
              rescue => e
                [e.class, e.message]
              end
            end
            [
              # single-byte encodings: the character *is* the byte
              c("ASCII-8BIT", 0xFF), c("ISO-8859-1", 0xE9), c("Windows-1252", 0x80),
              c("US-ASCII", 0x41), c("US-ASCII", 0x80),
              c("ASCII-8BIT", 0x100), c("ISO-8859-1", 0x100), c("US-ASCII", 1286),
              # Shift_JIS: bare byte, half-width kana, two-byte char
              c("Shift_JIS", 0x41), c("Shift_JIS", 0xB1), c("Shift_JIS", 0x82A0),
              c("Shift_JIS", 0xE0), c("Shift_JIS", 0x1234), c("Shift_JIS", 0x10000),
              # EUC-JP: ASCII, SS2 kana, JIS X 0208, SS3 (JIS X 0212)
              c("EUC-JP", 0x41), c("EUC-JP", 0x8EB1), c("EUC-JP", 0xA4A2),
              c("EUC-JP", 0x8FA1A1), c("EUC-JP", 0x80), c("EUC-JP", 0x12345678),
              # negative is never a character, in any encoding
              c("UTF-8", -1), c("ASCII-8BIT", -1), c("UTF-8", 0x110000),
              # a String argument gives its whole leading character
              ("%c".dup.force_encoding("Shift_JIS") % "\x82\xA0".dup.force_encoding("Shift_JIS")).bytes,
              ("%c".dup.force_encoding("EUC-JP") % "\xA4\xA2".dup.force_encoding("EUC-JP")).bytes,
              # non-Integer, non-String goes through #to_int
              sprintf("%c", 65.9), sprintf("%c", ""),
            ]
            "##,
        );
    }

    #[test]
    fn sprintf_rejects_ascii_incompatible_format() {
        // The directives themselves cannot be spelled in an
        // ASCII-incompatible encoding, so CRuby rejects the format
        // String before reading any specifier.
        run_test_once(
            r##"
            ["UTF-16BE", "UTF-16LE", "UTF-32BE", "ISO-2022-JP", "UTF-7"].map do |enc|
              begin
                "%s".dup.force_encoding(enc) % "x"
              rescue => e
                e.class.to_s
              end
            end
            "##,
        );
    }

    #[test]
    fn format_and_printf_accept_a_to_str_format() {
        // A format object that is not a String is converted with
        // #to_str and formatted as plain UTF-8 — for `Kernel#format`
        // and for `IO#printf`, which writes the negotiated bytes.
        run_test_once(
            r##"
            class Fmt
              def to_str = "to_str: %i/%c"
            end
            path = "/tmp/monoruby_printf_to_str_#{Process.pid}"
            begin
              File.open(path, "w") { |f| f.printf(Fmt.new, 42, 0x41) }
              [format(Fmt.new, 42, 0x41), File.binread(path)]
            ensure
              File.unlink(path) if File.exist?(path)
            end
            "##,
        );
    }

    #[test]
    fn loop_coverage() {
        // No-block Enumerator (infinite size) and rescue of StopIteration
        // subclasses / a finished iterator.
        run_test_once(
            r##"(a=loop.instance_of?(Enumerator); b=(loop.size == Float::INFINITY); sub=Class.new(StopIteration); c=(loop{ raise sub }; :done); e=[1,2].each; d=(loop{ e.next }; :finished); [a,b,c,d])"##,
        );
    }

    #[test]
    fn format_alias_coverage() {
        // format/sprintf alias identity (instance + module method) and the
        // private default respond_to_missing?.
        run_test_once(
            r##"(a=Kernel.instance_method(:format)==Kernel.instance_method(:sprintf); b=Kernel.method(:format)==Kernel.method(:sprintf); c=Kernel.private_method_defined?(:respond_to_missing?); e2=format("%03d", 7); [a,b,c,e2])"##,
        );
    }

    #[test]
    fn native_frame_in_backtrace() {
        // An exception raised inside a builtin carries the C frame,
        // rendered at its call site, as the innermost backtrace entry
        // (CRuby: `-e:1:in 'Array#fetch'`); the raise machinery itself
        // never appears — neither for a fresh raise nor a re-raise.
        run_test(
            r#"
            res = []
            begin
              [1].fetch(5)
            rescue => e
              res << e.backtrace.first.include?("in 'Array#fetch'")
              res << e.backtrace.any? { |f| f.include?("Kernel#raise") }
            end
            begin
              begin
                raise ArgumentError, "x"
              rescue => e2
                raise e2
              end
            rescue => e3
              res << e3.backtrace.any? { |f| f.include?("Kernel#raise") }
            end
            begin
              [3, 1].sort { |a, b| raise "s" }
            rescue => e4
              res << e4.backtrace.any? { |f| f.include?("Array#sort") }
            end
            res
            "#,
        );
    }

    #[test]
    fn exit_kills_threads_with_current_fiber_ensure() {
        // At interpreter exit the remaining threads are killed: the
        // ensure of each thread's *current* fiber chain runs (to
        // stderr, invisible to the differential comparison), suspended
        // fibers are never resumed, and the process still finishes
        // normally.
        run_test_once(
            r#"
            r = false
            t = Thread.new do
              f = Fiber.new do
                begin
                  Fiber.yield
                ensure
                  STDERR.puts "suspended fiber ensure"
                end
              end
              f.resume
              begin
                r = true
                sleep
              ensure
                STDERR.puts "current fiber ensure"
              end
            end
            Thread.pass until r && t.stop?
            :done
            "#,
        );
    }

    #[test]
    fn top_level_report_cause_chain_and_custom_backtrace() {
        // Uncaught exceptions at top level are materialized (running
        // the implicit `$!` cause chaining) and reported with the
        // whole #cause chain, each entry with its own backtrace.
        run_test_error(
            r#"
            def raise_cause
              raise "the cause"
            end
            def raise_wrapped
              raise "wrapped"
            end
            begin
              raise_cause
            rescue
              raise_wrapped
            end
            "#,
        );
        // A stored string backtrace becomes the report's header and
        // `\tfrom` lines.
        run_test_error(
            r#"raise RuntimeError, "foo", ["/dir/foo.rb:10:in 'f'", "/dir/bar.rb:20:in 'g'"]"#,
        );
        // A cause carrying its own stored string backtrace.
        run_test_error(
            r#"
            c = RuntimeError.new("the cause")
            c.set_backtrace(["/dir/cause.rb:1:in 'c'"])
            raise "wrapped", cause: c
            "#,
        );
    }

    #[test]
    fn thread_report_prints_cause_and_custom_backtrace() {
        // The uncaught-exception report (exercised here through
        // report_on_exception) prints the #cause chain and honours a
        // stored string backtrace. Output goes to stderr; the
        // differential comparison only sees the :ok result.
        run_test_once(
            r#"
            chained = begin
              begin
                raise "the cause"
              rescue
                raise "wrapped"
              end
            rescue => e
              e
            end
            custom = RuntimeError.new("custom")
            custom.set_backtrace(["/dir/foo.rb:10:in 'f'", "/dir/bar.rb:20:in 'g'"])
            t1 = Thread.new { raise chained }
            Thread.pass while t1.alive?
            t2 = Thread.new { raise custom }
            Thread.pass while t2.alive?
            :ok
            "#,
        );
    }

    #[test]
    fn top_level_cause_and_custom_backtrace() {
        // The implicit `$!` cause chain and an explicitly stored string
        // backtrace, observed through the exception object (the same
        // data the top-level report prints).
        run_test(
            r#"
            wrapped = begin
              begin
                raise "the cause"
              rescue
                raise "wrapped"
              end
            rescue => e
              e
            end
            custom = begin
              raise RuntimeError, "foo", ["/dir/foo.rb:10:in `raising'", "/dir/bar.rb:20:in `caller'"]
            rescue => e
              e
            end
            [wrapped.message, wrapped.cause&.message, custom.backtrace]
            "#,
        );
    }

    #[test]
    fn require_resolution_rules() {
        // The `.rb`-appending candidate rule, tilde expansion, verbatim
        // and suffix $LOADED_FEATURES matching, #to_path load-path
        // entries, and LoadError path normalization — all differential
        // against CRuby.
        run_test_once(
            r#"
            dir = File.join(ENV["TMPDIR"] || "/tmp", "mrb_req_rules_#{Process.pid}")
            Dir.mkdir(dir) unless File.exist?(dir)
            $mark = []
            File.write(File.join(dir, "feat"), "$mark << :bare\n")
            File.write(File.join(dir, "feat.rb"), "$mark << :rb\n")
            File.write(File.join(dir, "feat.ext"), "$mark << :ext\n")
            File.write(File.join(dir, "feat.ext.rb"), "$mark << :extrb\n")
            File.write(File.join(dir, "tilde_feat.rb"), "$mark << :tilde\n")
            File.write(File.join(dir, "lp_feat.rb"), "$mark << :lp\n")
            res = []
            # `require "x"` / `require "x.ext"` load x.rb / x.ext.rb,
            # never the bare or foreign-extensioned file.
            res << require(File.join(dir, "feat"))
            res << require(File.join(dir, "feat.ext"))
            res << $mark
            res << $LOADED_FEATURES.last(2).map { |f| File.basename(f) }
            # Tilde expansion resolves against $HOME.
            old_home = ENV["HOME"]
            begin
              ENV["HOME"] = dir
              res << require("~/tilde_feat.rb")
            ensure
              ENV["HOME"] = old_home
            end
            # Verbatim stored relative entries and extensionless
            # entries short-circuit to false.
            $LOADED_FEATURES << "./phantom_xyz.rb"
            res << require("./phantom_xyz.rb")
            $LOADED_FEATURES << "phantom_bare"
            res << require("phantom_bare")
            # A #to_path object works as a $LOAD_PATH entry.
            lp = Object.new
            lp.define_singleton_method(:to_path) { dir }
            $LOAD_PATH.unshift(lp)
            res << require("lp_feat")
            $LOAD_PATH.delete(lp)
            # A missing require_relative reports the lexically-collapsed
            # path.
            begin
              require_relative(File.join(dir, "sub", "..", "nope.rb"))
            rescue LoadError => e
              res << e.path.include?("..")
              res << e.path.end_with?("/nope.rb")
            end
            res << $mark
            Dir.glob(File.join(dir, "*")) { |f| File.delete(f) rescue nil }
            begin; Dir.rmdir(dir); rescue; end
            res
            "#,
        );
    }

    #[test]
    fn require_path_protocol_edges() {
        // The #to_path → #to_str chain (a non-String #to_path result is
        // itself converted), tilde-expanded load, the circular-require
        // verbose warning, and Kernel#autoload?'s inherit argument.
        run_test_once(
            r#"
            dir = File.join(ENV["TMPDIR"] || "/tmp", "mrb_req_proto_#{Process.pid}")
            Dir.mkdir(dir) unless File.exist?(dir)
            $mark = []
            path = File.join(dir, "proto_feat.rb")
            File.write(path, "$mark << :proto\n")
            circ = File.join(dir, "circ_feat.rb")
            File.write(circ, "$mark << :circ\nrequire #{circ.inspect}\n")
            res = []
            # to_path returns a non-String that responds to to_str.
            inner = Object.new
            inner.define_singleton_method(:to_str) { path }
            name = Object.new
            name.define_singleton_method(:to_path) { inner }
            res << require(name)
            res << (File.path(name) == path)
            # A chain whose to_str result is not a String raises.
            bad_inner = Object.new
            bad_inner.define_singleton_method(:to_str) { :nope }
            bad = Object.new
            bad.define_singleton_method(:to_path) { bad_inner }
            res << (begin; File.path(bad); rescue TypeError; :te; end)
            # load with a tilde path.
            old_home = ENV["HOME"]
            begin
              ENV["HOME"] = dir
              res << load("~/proto_feat.rb")
            ensure
              ENV["HOME"] = old_home
            end
            # Same-thread circular require: loads once, returns true,
            # warns in verbose mode (stderr, invisible to the value
            # comparison).
            old_verbose = $VERBOSE
            begin
              $VERBOSE = true
              res << require(circ)
            ensure
              $VERBOSE = old_verbose
            end
            # Kernel#autoload? accepts the inherit argument.
            autoload :ProtoEdge, "proto_edge.rb"
            res << autoload?(:ProtoEdge, false)
            res << $mark
            Dir.glob(File.join(dir, "*")) { |f| File.delete(f) rescue nil }
            begin; Dir.rmdir(dir); rescue; end
            res
            "#,
        );
    }

    #[test]
    fn kernel_autoload_cbase() {
        // Kernel#autoload registers on the caller's cbase: the method's
        // captured cref (anonymous class for a Class.new-defined
        // method, the module for a module-defined method), Object for
        // the top level and for a lambda defined there.
        run_test_once(
            r#"
            cls = Class.new do
              def go
                autoload :Zxq, "bogus"
                autoload? :Zxq
              end
            end
            module MbCbaseSpec
              def setup_auto(path)
                autoload :Yxq, path
              end
            end
            class MbCbaseIncluder
              include MbCbaseSpec
            end
            MbCbaseIncluder.new.setup_auto("/tmp/yxq_#{Process.pid}.rb")
            top_lambda = -> { autoload :Wxq, "wxq.rb"; autoload?(:Wxq) }
            autoload :Vxq, "vxq.rb"
            def chk_auto(c); autoload?(c); end
            [
              cls.new.go,
              cls.autoload?(:Zxq),
              MbCbaseSpec.autoload?(:Yxq).nil?,
              MbCbaseIncluder.autoload?(:Yxq).nil?,
              top_lambda.call,
              Object.autoload?(:Wxq),
              chk_auto(:Vxq),
              Kernel.private_instance_methods(false).include?(:autoload?),
            ]
            "#,
        );
    }

    #[test]
    fn concurrent_require_blocks_second_thread() {
        // CRuby's per-feature load lock: a second thread requiring a
        // feature whose body is still executing on another thread
        // blocks until that load finishes, then returns false.
        run_test_once(
            r#"
            dir = ENV["TMPDIR"] || "/tmp"
            path = File.join(dir, "mrb_conc_req_#{Process.pid}.rb")
            File.write(path, <<~RUBY)
              $conc_order << :body_pre
              Thread.pass until $conc_t2_started
              50.times { Thread.pass }
              $conc_order << :body_post
            RUBY
            $conc_order = []
            $conc_t2_started = false
            r1 = r2 = t2 = nil
            t1 = Thread.new do
              Thread.pass until t2
              r1 = require(path)
            end
            t2 = Thread.new do
              Thread.pass until $conc_order.include?(:body_pre)
              $conc_t2_started = true
              r2 = require(path)
              $conc_order << :t2_done
            end
            t1.join
            t2.join
            begin; File.delete(path); rescue; end
            [r1, r2, $conc_order]
            "#,
        );
    }

    #[test]
    fn rand_generic_endpoints() {
        // Custom numeric-ish endpoints round-trip through their own
        // #-/#+ (Integer-span via #to_int, Float-span directly), and
        // Time ranges yield Times.
        run_test_once(
            r#"
            cri = Struct.new(:value) do
              def to_int; value; end
              def <=>(o); to_int <=> o.to_int; end
              def -(o); self.class.new(to_int - o.to_int); end
              def +(o); self.class.new(to_int + o.to_int); end
            end
            crf = Struct.new(:value) do
              def to_f; value; end
              def <=>(o); to_f <=> o.to_f; end
              def -(o); to_f - o.to_f; end
              def +(o); self.class.new(to_f + o.to_f); end
            end
            i = rand(cri.new(1)..cri.new(42))
            f = rand(crf.new(1.0)..crf.new(42.0))
            t = Time.now
            [
              i.instance_of?(cri),
              (1..42).include?(i.value),
              f.instance_of?(crf),
              f.value >= 1.0 && f.value <= 42.0,
              rand(t..t).instance_of?(Time),
            ]
            "#,
        );
    }

    #[test]
    fn rational_string_forms() {
        run_test(
            r#"
            bad_to_int = Object.new
            def bad_to_int.to_int; raise NoMethodError; end
            [
              Rational(".52"), Rational("10e2"), Rational("1.5e-2"), Rational("3."),
              Rational("1_000_0"), Rational("+2/4"), Rational("  -19.1/3  "),
              (begin; Rational("1/-2"); rescue ArgumentError => e; e.message; end),
              (begin; Rational("1/0"); rescue ZeroDivisionError; :zde; end),
              (begin; Rational("1_"); rescue ArgumentError; :ae; end),
              (begin; Rational("1/x"); rescue ArgumentError; :ae2; end),
              ".52".to_r, "1_x".to_r, "1/x".to_r, "-19.1/3".to_r, "abc".to_r,
              "1e-2".to_r, "9.5e".to_r, "3.".to_r, "21/06".to_r, "".to_r,
              Rational(:sym, exception: false),
              Rational("abc", exception: false),
              (begin; Rational(bad_to_int); rescue TypeError; :tie; end),
              Rational(bad_to_int, exception: false),
              # Complex results decomposed — the differential harness
              # can't parse Complex literals from CRuby's output.
              (c = Rational(1, Complex(1, 2)); [c.class.to_s, c.real, c.imaginary]),
              Rational(Complex(2, 0), Complex(4, 0)),
            ]
            "#,
        );
    }

    #[test]
    fn kernel_conversion_and_misc_edges() {
        run_test(
            r#"
            nan = 0.0 / 0.0
            inf = 1.0 / 0.0
            to_ary_nil = Object.new
            def to_ary_nil.to_ary; nil; end
            def to_ary_nil.to_a; [1, 2]; end
            to_a_nil = Object.new
            def to_a_nil.to_a; nil; end
            no_to_s = Object.new
            def no_to_s.respond_to?(name, priv = false); false; end
            frozen = Object.new.freeze
            divmod_obj = Object.new
            def divmod_obj.divmod(*); [0, 0.001]; end
            [
              Float(nan).equal?(nan),
              Float(inf).equal?(inf),
              (begin; exit(-65536); rescue SystemExit => e; e.status; end),
              (begin; exit(-2.2); rescue SystemExit => e; e.status; end),
              Array(to_ary_nil),
              Array(to_a_nil) == [to_a_nil],
              (begin; String(BasicObject.new); rescue TypeError; :ts_err; end),
              (begin; String(no_to_s); rescue TypeError; :rtp_err; end),
              (begin; frozen.send(:initialize_copy, Object.new); rescue FrozenError; :frozen_err; end),
              global_variables.include?(:$stdout),
              Kernel.instance_method(:fail) == Kernel.instance_method(:raise),
              Kernel.method(:fail) == Kernel.method(:raise),
              sleep(divmod_obj) >= 0,
              Kernel.private_instance_methods(false).include?(:syscall),
              Kernel.public_methods(false).include?(:select),
              Kernel.private_instance_methods(false).include?(:readline),
            ]
            "#,
        );
    }

    #[test]
    fn caller_argument_edges() {
        // Array#[] edge semantics, Range forms, ArgumentError on
        // negatives, and #to_int coercion — shared with caller_locations
        // via Thread::Backtrace.__slice.
        run_test(
            r#"
            def lvl2
              [
                caller(1, nil).size,
                caller(100),
                (begin; caller(-1); rescue ArgumentError => e; e.message; end),
                (begin; caller(1, -1); rescue ArgumentError => e; e.message; end),
                caller(1..-1) == caller(1),
                caller(1..) == caller(1),
              ]
            end
            def lvl1; lvl2; end
            lvl1
            "#,
        );
    }

    #[test]
    fn trace_var_untrace_var() {
        run_test_once(
            r#"
            res = []
            trace_var(:$tv_spec) { |v| res << [:block, v] }
            $tv_spec = 1
            p1 = proc { |v| res << [:proc, v] }
            trace_var(:$tv_spec, p1)
            $tv_spec = 2
            res << (untrace_var(:$tv_spec, p1) == [p1])
            $tv_spec = 3
            res << untrace_var(:$tv_spec).size
            $tv_spec = 4
            trace_var(:$tv_spec2, "$tv_spec_extra = :fired")
            $tv_spec2 = 1
            res << $tv_spec_extra
            res << (begin; trace_var(:$tv_spec3); rescue ArgumentError; :argerr; end)
            res
            "#,
        );
    }

    #[test]
    fn rand_range_forms() {
        // Float endpoints yield Floats, empty ranges nil, degenerate
        // ranges their endpoint; seeded sequences repeat.
        run_test_once(
            r#"
            srand(42)
            a = rand
            srand(42)
            [
              rand == a,
              rand(3.5..6.5).is_a?(Float),
              rand(4..6.5).is_a?(Float),
              rand(3.5...6).is_a?(Float),
              rand(4..6).is_a?(Integer),
              rand(1.0..1.0),
              rand(42..42),
              rand(1..0),
              rand(1.0...1.0),
            ]
            "#,
        );
    }

    #[test]
    fn kernel_rational_conversions() {
        run_test(
            r#"
            [
              (begin; Rational(nil); rescue TypeError => e; e.message; end),
              (begin; Rational(1, nil); rescue TypeError => e; e.message; end),
              Rational(nil, exception: false),
              Rational("1/2", "2/3").to_s,
              Rational(Complex(3, 0), 2).to_s,
              (begin; Rational(Complex(1, 2)); rescue RangeError => e; e.message; end),
              (o = Object.new; def o.to_int; 7; end; Rational(o).to_s),
            ]
            "#,
        );
    }

    #[test]
    fn public_method_visibility() {
        run_test(
            r#"
            class PubMethSpec
              def pub; :pub; end
              private def priv; :priv; end
              protected def prot; :prot; end
            end
            o = PubMethSpec.new
            [
              o.public_method(:pub).call,
              o.public_method(:pub).class.to_s,
              (begin; o.public_method(:priv); rescue NameError; :priv_err; end),
              (begin; o.public_method(:prot); rescue NameError; :prot_err; end),
              (begin; o.public_method(:nope); rescue NameError; :missing_err; end),
            ]
            "#,
        );
    }

    #[test]
    fn sprintf_malformed_format() {
        run_test(
            r#"
            fmts = ["%\n", " % ", "%.\n3f", "%.3\nf", "%\0", "hello %1$", "%v", "% \n"]
            fmts.map do |f|
              begin
                sprintf(f, "foo")
              rescue ArgumentError => e
                e.message[/malformed format string/] || e.message
              end
            end
            "#,
        );
    }

    #[test]
    fn caller_start_length_and_range() {
        // `caller(start, length)` and `caller(range)`. Assert via sizes and
        // booleans so the result is independent of file paths / the toplevel
        // frame label (which differ between the monoruby and CRuby harnesses).
        run_test(
            r#"
            def lvl3
              [
                caller(1, 1).size,    # immediate caller only
                caller(1, 0).size,    # capped to zero
                caller(2, 1).size,    # one frame, two up
                caller(1..1).size,    # inclusive range, one frame
                caller(1...3).size,   # exclusive range, two frames
                caller(1, 1) == caller(1..1),
              ]
            end
            def lvl2; lvl3; end
            def lvl1; lvl2; end
            lvl1
            "#,
        );
    }

    #[test]
    fn super_from_redefined_builtin_716() {
        // #716: `super` from a method that redefines a builtin must walk
        // to the real ancestor, not re-enter the replaced builtin.
        //
        // `to_s`: super reaches the default `Object#to_s`, which returns
        // "#<ClassName:0x...>" for *every* receiver, including immediates
        // (previously returned the value literal like "true"/"3").
        //
        // Arithmetic operators are not defined on `Numeric` (CRuby
        // semantics), so `super` from a redefined `Integer#+` / `Float#*`
        // finds no super method and raises `NoMethodError`.
        //
        // NOTE: `run_test_once` (single interpreter run) is used
        // deliberately. Re-running these `super`-from-a-redefined-
        // immediate-`to_s` snippets enough times to JIT-compile them
        // trips a *separate, pre-existing* JIT codegen bug (the compiled
        // `super` corrupts a surrounding register); that is tracked
        // separately and is independent of the method-resolution fix
        // verified here.
        run_test_once(
            r##"class TrueClass; def to_s; "T:" + super; end; end
                true.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
        );
        run_test_once(
            r##"class NilClass; def to_s; "N:" + super; end; end
                nil.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
        );
        run_test_once(
            r##"class Integer; def to_s; "I:" + super; end; end
                5.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
        );
        run_test_once(
            r##"class Symbol; def to_s; "S:" + super; end; end
                :foo.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
        );
        // a bare object's default to_s is unchanged
        run_test_once(r##"Object.new.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##);
        // immediates' own (non-super) to_s is unaffected
        run_test(r##"[true.to_s, 5.to_s, nil.to_s, :foo.to_s]"##);
        // arithmetic super → NoMethodError (Numeric has no operators)
        run_test_once(
            r##"class Integer; def +(o); super(o) * 10; end; end
                begin; 1 + 2; rescue NoMethodError; :nme; end"##,
        );
        run_test_once(
            r##"class Float; def *(o); super(o); end; end
                begin; 2.0 * 3; rescue NoMethodError; :nme; end"##,
        );
    }

    #[test]
    fn not_match_memoized_dispatch() {
        // Kernel#!~ resolves `=~` through a class_version-stamped memo
        // (and the JIT inlines the whole call); a later `=~`
        // (re)definition must be picked up, $~ must still be set, and a
        // receiver without `=~` keeps NoMethodError.
        run_test_once(
            r##"
        res = []
        30.times { res << ("abc" !~ /b/) << ("abc" !~ /z/) << (/z/ !~ "ab") }
        "xyz" !~ /y(z)/
        res << $1
        class MatchM713; def =~(o); o == 1; end; end
        m = MatchM713.new
        30.times { res << (m !~ 1) << (m !~ 2) }
        class String; def =~(o); nil; end; end
        res << ("abc" !~ /b/)
        res << begin; Object.new !~ /x/; rescue NoMethodError; :nme; end
        res.uniq
        "##,
        );
    }

    #[test]
    fn define_singleton_method_super() {
        run_test(
            r##"
        cls = Class.new do
          def bar; ['a']; end
        end
        object = cls.new
        object.define_singleton_method(:bar) { ['b', *super()] }
        a = object.bar
        object.define_singleton_method(:baz, proc { |x| ['z', x] })
        a + object.baz(1)
        "##,
        );
    }

    #[test]
    fn define_singleton_method_errors() {
        run_test_error(
            r##"
        o = Object.new
        o.freeze
        o.define_singleton_method(:foo) { 1 }
        "##,
        );
        run_test_error(
            r##"
        class P1; end
        other = P1.new
        p1 = P1.new
        class << p1
          def sm; :s; end
        end
        um = p1.method(:sm).unbind
        other.send(:define_singleton_method, :osm, um)
        "##,
        );
    }

    #[test]
    fn instance_variable_name_validation() {
        run_test(
            r##"
        o = Object.new
        o.instance_variable_set(:@a, 1)
        s = Object.new
        def s.to_str; "@a"; end
        [o.instance_variable_get(s), o.instance_variable_get("@a"),
         o.instance_variable_defined?(:@a), o.instance_variable_defined?(:@z)]
        "##,
        );
        run_test_error(r##"Object.new.instance_variable_get(:foo)"##);
        run_test_error(r##"Object.new.instance_variable_get(:"@")"##);
        run_test_error(r##"Object.new.instance_variable_get("@1x")"##);
        run_test_error(r##"Object.new.instance_variable_set("@@c", 1)"##);
        run_test_error(r##"Object.new.instance_variable_get(42)"##);
        run_test_error(r##"Object.new.instance_variable_defined?(:bad)"##);
        run_test_error(r##"Object.new.instance_variable_get(Object.new)"##);
        // #to_str returning a non-String is a TypeError.
        run_test_error(
            r##"o=Object.new; def o.to_str; 5; end; Object.new.instance_variable_get(o)"##,
        );
    }

    #[test]
    fn path_arg_to_path_to_str_coercion() {
        // Exercises `path_arg_to_string` (#to_path then #to_str, and
        // the TypeError arm) through `load`.
        run_test_once(
            r##"
        pth = "/tmp/mono_cov_#{Process.pid}_#{rand(1 << 30)}.rb"
        File.write(pth, "$cov = (defined?($cov) && $cov ? $cov : 0) + 1\n")
        $cov = 0
        $pth = pth
        o1 = Object.new
        def o1.to_path; $pth; end
        load(o1)
        inner = Object.new
        def inner.to_str; $pth; end
        $inner = inner
        o2 = Object.new
        def o2.to_path; $inner; end
        load(o2)
        err = begin
          load(Object.new)
          :no
        rescue TypeError
          :te
        end
        File.delete(pth)
        [$cov, err]
        "##,
        );
    }

    #[test]
    fn kernel_putc() {
        run_test(
            r##"putc(65); putc("Hi"); o=Object.new; def o.to_int; 66; end; putc(o); putc(67)"##,
        );
        run_test_error(r##"putc(nil)"##);
        run_test_error(r##"putc(true)"##);
        run_test_error(r##"putc(false)"##);
        run_test_error(r##"putc(Object.new)"##);
    }

    #[test]
    fn nil() {
        run_tests(&[
            r##"'woo'.nil?"##,
            r##"3.nil?"##,
            r##":x.nil?"##,
            r##"nil.nil?"##,
            r##"false.nil?"##,
        ]);
    }

    #[test]
    fn block_given() {
        run_test_with_prelude(
            r##"
        $x = []
        p = Proc.new {}
        f {}
        f(&p)
        f
        $x
            "##,
            r##"
        def f
          $x << block_given?
        end
        "##,
        );
    }

    #[test]
    fn eval() {
        run_tests(&[
            r##"eval "1+2+3""##,
            r##"
        res = []
        5.times do |a|
            5.times do |b|
                eval "res << a; res << b"
            end
        end
        res
        "##,
        ]);
        run_test_error(r##"eval "1/0""##);
        run_test_error(r##"eval "jk""##);
        // Unsupported eval'd syntax is a catchable SyntaxError, not a
        // process-aborting FatalError.
        run_test(
            r##"
        begin
          eval("x=1; y=2; x..y if x")
          :no_raise
        rescue SyntaxError
          :syntax
        end
        "##,
        );
    }

    #[test]
    fn eval_forwards_anonymous_parameters() {
        // The eval'd source is parsed without the enclosing method's
        // parameter set, so prism has to be told what the caller
        // declared — and the lowerer has to be told how far out it
        // lives, or `foo(*)` reads the eval body's own absent slot and
        // calls `foo` with nothing (#1553).
        run_tests(&[
            r##"
        def foo(*a) = a
        def m(*) = eval("foo(*)")
        m(1, 2, 3)
        "##,
            r##"
        def kw(**h) = h
        def m(**) = eval("kw(**)")
        m(a: 1, b: 2)
        "##,
            r##"
        def blk(&b) = b.call
        def m(&) = eval("blk(&)")
        m { 42 }
        "##,
            r##"
        def fwd(*a, **h, &b) = [a, h, b.call]
        def m(...) = fwd(...)
        def n(...) = eval("fwd(...)")
        [m(1, 2, k: 3) { 9 }, n(1, 2, k: 3) { 9 }]
        "##,
            // The forwarded read has to survive the scopes the eval
            // body opens after it: a block, a lambda, and a nested
            // eval are each one more hop out to the binder.
            r##"
        def foo(*a) = a
        def m(*) = eval("[1].map { foo(*) }")
        def n(*) = eval("-> { foo(*) }").call
        def o(*) = eval("eval('foo(*)')")
        [m(1, 2), n(1, 2), o(1, 2)]
        "##,
            // `binding.eval` shares the caller's frame rather than
            // opening one of its own, so the same parameters sit one
            // scope nearer.
            r##"
        def foo(*a) = a
        def blk(&b) = b.call
        def m(*) = binding.eval("foo(*)")
        def n(&) = binding.eval("blk(&)")
        [m(3, 4), n { :b }]
        "##,
            // Mixed with each other and with ordinary arguments.
            r##"
        def foo(*a) = a
        def kw(**h) = h
        def m(*, **) = eval("[foo(*), kw(**)]")
        def n(*) = eval("foo(0, *, 9)")
        [m(7, x: 8), n(1, 2)]
        "##,
        ]);
        // Still a SyntaxError where nothing declared the parameter —
        // the permission is the caller's, and a `def` inside the eval
        // is a scope of its own that did not get it.
        run_test(
            r##"
        def foo(*a) = a
        def z = eval("foo(*)")
        def d(*) = eval("def __inner; foo(*); end")
        [begin; z; rescue SyntaxError; :syntax; end,
         begin; d(1); rescue SyntaxError; :syntax; end]
        "##,
        );
    }

    #[test]
    fn eval_return_through_a_proc_at_top_level() {
        // `return` eval'ed in a block may not leave the top level through
        // it (LocalJumpError), but returns from an enclosing method or
        // lambda as usual.
        run_test_once(
            r#"
            r = []
            begin
              Proc.new { eval("return 1") }.call
            rescue LocalJumpError => e
              r << e.message << e.reason << e.exit_value
            end
            def eval_ret_m; Proc.new { eval("return 2") }.call; 3; end
            def eval_ret_m2; [1].each { eval("return 4") }; 5; end
            r << eval_ret_m << eval_ret_m2
            r << lambda { Proc.new { eval("return 6") }.call; 7 }.call
            r
            "#,
        );
    }

    #[test]
    fn parse_warnings_go_through_warning_warn() {
        run_test_once(
            r#"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, **| msgs << m; nil }
            begin
              verbose = $VERBOSE
              $VERBOSE = false
              eval("{ key: :value, key: :value2 }", nil, "w.rb", 1)
              eval("x = 1 if (a = 1)", nil, "w.rb", 2)
              eval("x = 1\n# frozen_string_literal: true\n", nil, "w.rb", 3)
              $VERBOSE = true
              eval("x = 1\n# frozen_string_literal: true\n", nil, "w.rb", 5)
            ensure
              $VERBOSE = verbose
              Warning.singleton_class.alias_method(:warn, :__orig_warn)
            end
            msgs
            "#,
        );
    }

    #[test]
    fn eval_begin_block() {
        // `BEGIN { ... }` (PreExecutionNode), incl. `return`.
        run_test(r##"def m(n); eval("BEGIN {return n*3}"); end; m(4)"##);
    }

    #[test]
    fn catch_throw_uncaught() {
        run_tests(&[
            r##"catch(:x) { throw :x, 42 }"##,
            r##"catch(:a) { catch(:b) { throw :a, 7 } }"##,
            r##"
        begin
          throw :nope
        rescue UncaughtThrowError => e
          [e.is_a?(ArgumentError), e.message]
        end
        "##,
            // `#tag` / `#value` carry the throw arguments (value is nil
            // when omitted).
            r##"
        begin
          throw :nope, [1, 2]
        rescue UncaughtThrowError => e
          [e.tag, e.value]
        end
        "##,
            r##"
        begin
          throw :nope
        rescue UncaughtThrowError => e
          e.value
        end
        "##,
            // The tag object's identity is preserved.
            r##"
        o = Object.new
        begin
          throw o, 9
        rescue UncaughtThrowError => e
          [e.tag.equal?(o), e.value]
        end
        "##,
        ]);
        run_test_error(r##"throw :nope"##);
    }

    #[test]
    fn ensure_defers_nonlocal_unwind() {
        // A non-local `return` / `throw` in flight is suspended across the
        // `ensure` body so the body can itself raise / return / throw
        // without tripping the empty-exception guard in `set_error`.
        // Regression for the `assert_eq!(self.exception, None)` panic.
        run_tests(&[
            // return from block honored when the ensure body is clean
            r##"
            def m
              begin
                [1].each { return :returned }
              ensure
                :ignored
              end
              :fell_through
            end
            m
            "##,
            // a raise in the ensure body overrides the pending return
            r##"
            def m
              begin
                [1].each { return :returned }
              ensure
                raise "boom"
              end
            rescue => e
              "overridden:#{e.message}"
            end
            m
            "##,
            // a builtin-originated error (NoMethodError) in the ensure body
            r##"
            def m
              begin
                [1].each { return :returned }
              ensure
                nil.no_such_method
              end
            rescue NoMethodError
              :rescued_nomethod
            end
            m
            "##,
            // a return in the ensure body overrides the body's return
            r##"
            def m
              begin
                [1].each { return :body }
              ensure
                [1].each { return :ensure_ret }
              end
            end
            m
            "##,
            // throw honored across a clean ensure
            r##"
            def m
              catch(:t) do
                begin
                  throw :t, :thrown
                ensure
                  :clean
                end
              end
            end
            m
            "##,
            // throw overridden by a raise in the ensure body
            r##"
            def m
              catch(:t) do
                begin
                  throw :t, :thrown
                ensure
                  raise "boom"
                end
              end
            rescue => e
              "overridden:#{e.message}"
            end
            m
            "##,
            // nested method deferrals: foo's ensure calls baz, which also
            // does return-from-block + ensure. Both must restore correctly.
            r##"
            def baz
              begin
                [1].each { return :baz_ret }
              ensure
                :baz_clean
              end
            end
            def foo
              begin
                [1].each { return :foo_ret }
              ensure
                $baz_result = baz
              end
            end
            [foo, $baz_result]
            "##,
            // a callee's own clean ensure must not steal the caller's
            // pending deferred return
            r##"
            def inner
              begin
                :ran
              ensure
                :ensured
              end
            end
            def outer
              begin
                [1].each { return :outer_ret }
              ensure
                inner
              end
            end
            outer
            "##,
            // nested ensures in the same method both run; return honored.
            // ($log is reset each run since run_test executes 25x in one
            // process while the CRuby reference runs once.)
            r##"
            def m
              begin
                begin
                  [1].each { return :v }
                ensure
                  $log << :inner
                end
              ensure
                $log << :outer
              end
            end
            $log = []
            [m, $log]
            "##,
        ]);
    }

    #[test]
    fn block_shadow_locals() {
        // Block-local shadow vars (`|x; a|`).
        run_test(
            r##"
        x = 10
        [1, 2, 3].each { |i; x| x = i * 100 }
        a = nil
        f = ->(n; a) { a = n + 1; a }
        [x, f.call(2), a.inspect, (proc { |; z| z = 9; z }.call)]
        "##,
        );
    }

    #[test]
    fn array_implicit_hash_element() {
        run_tests(&[
            r##"[args: [1, 2], kw: {a: "b"}]"##,
            r##"[1, foo: 2, bar: 3]"##,
            r##"[0, {a: 1}, b: 2]"##,
        ]);
    }

    #[test]
    fn eval_lineno() {
        run_tests(&[
            r#"eval("__LINE__", nil, "test.rb", 42)"#,
            r#"eval("__FILE__", nil, "test.rb", 42)"#,
            r#"eval("__LINE__\n__LINE__", nil, "test.rb", 10)"#,
        ]);
    }

    #[test]
    fn eval_binding() {
        run_test(
            r##"
        $res = []
        def f(x)
          binding
        end
        b = f(10)
        x = 20
        $res << eval("x")
        $res << eval("x", b)
        eval("a=42", b)
        $res << eval("x + a", b)
        $res
        "##,
        );
    }

    /// `binding` reached through a builtin — `Method#call`, the proc
    /// `Method#to_proc` makes, `bind_call`, `public_send` — raises;
    /// through `send` / `__send__`, which push no frame, or a `&:binding`
    /// block a Ruby method yields to, which pushes none either, it
    /// captures the Ruby frame below (#1665). The `run` method gets
    /// JIT-compiled, so the inlined `Method#call` and the JIT's yield are
    /// exercised as well as the builtin and the VM's. The cases here
    /// agree with CRuby; the ones that differ, because the builtin
    /// between is native here and Ruby there or the reverse, are in
    /// `binding_refuses_a_native_caller_of_its_own`.
    #[test]
    fn binding_refuses_a_non_ruby_caller() {
        run_test(
            r##"
        def t
          r = yield
          r.is_a?(Binding) ? "Binding" : r.inspect
        rescue => e
          "#{e.class}: #{e.message}"
        end
        def yielder; yield Kernel; end
        def run
          r = []
          m = method(:binding)
          r << t { yielder(&:binding) }
          r << t { pr = :binding.to_proc; yielder(&pr) }
          r << t { Kernel.tap(&:binding) }
          r << t { Kernel.then(&:binding) }
          r << t { m.call }
          r << t { m.call(&nil) }
          r << t { m.to_proc.call }
          r << t { m.to_proc.() }
          r << t { Kernel.instance_method(:binding).bind_call(self) }
          r << t { Kernel.instance_method(:binding).bind(self).call }
          r << t { Kernel.method(:binding).call }
          r << t { Kernel.public_send(:binding) }
          r << t { public_send(:binding) }
          r << t { instance_exec(&m) }
          r << t { eval("method(:binding).call") }
          r << t { method(:send).call(:binding) }
          r << t { method(:__send__).call(:binding) }
          r << t { :binding.to_proc.method(:call).call(Kernel) }
          r << t { [1].each { m.call } }
          r << t { send(:binding) }
          r << t { __send__(:binding) }
          r << t { send(:send, :binding) }
          r << t { Kernel.send(:binding) }
          r << t { binding }
          r << t { Kernel.binding }
          r << t { instance_eval { binding } }
          r
        end
        res = nil
        30.times { res = run }
        res
        "##,
        );
    }

    /// Where CRuby and monoruby implement the builtin between differently,
    /// the rule is applied to monoruby's frames, not CRuby's: `Proc#call`
    /// is native here, where CRuby dispatches it with no frame and returns
    /// a Binding; `Array#map` is Ruby here and yields to `&:binding` with
    /// no frame between, where CRuby's is C and raises. Checked against
    /// monoruby's own answer, not the oracle.
    #[test]
    fn binding_refuses_a_native_caller_of_its_own() {
        let res = run_test_no_result_check(
            r##"
        def t
          r = yield
          r.is_a?(Binding) ? "Binding" : r.inspect
        rescue => e
          "#{e.class}: #{e.message}"
        end
        def run
          r = []
          r << t { :binding.to_proc.call(Kernel) }
          r << t { :binding.to_proc.(Kernel) }
          r << t { [Kernel].map(&:binding).size }
          r
        end
        res = nil
        30.times { res = run }
        res
        "##,
        );
        let expected = [
            "RuntimeError: Cannot create Binding object for non-Ruby caller",
            "RuntimeError: Cannot create Binding object for non-Ruby caller",
            "1",
        ];
        let res = res.as_array();
        assert_eq!(res.len(), expected.len());
        for (v, e) in res.iter().zip(expected) {
            assert_eq!(v.as_str(), e);
        }
    }

    #[test]
    fn float() {
        run_tests(&[
            r#"Float(0.0)"#,
            r#"Float(1)"#,
            r#"Float(1000000000000000000000000000000000000000000000000000000000000)"#,
            r#"Float('10.0')"#,
            r#"Float('   10.0')"#,
            r#"Float(' -0.7e-10')"#,
        ]);
        run_test_error(r#"Float(' -0.7 5')"#);
        run_test_error(r#"Float(' -0.7e-10z')"#);
        run_test_error(r#"Float(:Ruby)"#);
    }

    #[test]
    fn complex() {
        run_tests(&[r#"Complex(30)"#, r#"Complex(30, 4.5)"#]);
    }

    #[test]
    fn array() {
        run_tests(&[
            r#"Array([100])"#,
            r#"Array(100)"#,
            r#"Array(nil)"#,
            r#"Array("100")"#,
        ]);
        run_test_with_prelude(
            r#"
            Array(C.new(3))
            "#,
            r#"
            class C
              def initialize(x)
                @x=x
              end
              def to_a
                [@x,@x]
              end
              def to_ary
                [@x,@x,@x]
              end
            end
            "#,
        );
    }

    #[test]
    fn kernel() {
        run_test_no_result_check("sleep 0.05");
        run_tests(&["system 'ls'", "system 'ls', '-a'"]);
        run_test_error("abort 1");
        run_test_no_result_check("exit");
        run_test_no_result_check("exit 0");
        run_test_no_result_check("__dir__");
        run_tests(&[
            r#"eval("__dir__", nil, "foo.rb")"#,
            r#"eval("__dir__", nil, "foo/bar.rb")"#,
            r#"eval("__dir__", binding).inspect"#,
        ]);
        run_test_no_result_check("caller(1)");
        run_test_no_result_check("caller()");
        run_test_no_result_check("rand");
        run_test_no_result_check("rand(0)");
        run_test_no_result_check("rand(100)");
        run_test_no_result_check("rand(0..100)");
        run_test_no_result_check("rand(100..0)");
    }

    #[test]
    fn kernel_method__() {
        run_test(
            r##"
        $res = []
        def foo
            __method__
        end
        alias :bar :foo
        $res << foo #=> :foo
        $res << bar #=> :foo
        $res << __method__ #=> nil
        $res
        "##,
        );
        run_test(
            r##"
        $res = []
        def foo
            3.times do
                $res << __method__
            end
        end
        foo
        $res
        "##,
        );
    }

    #[test]
    fn lambda() {
        run_tests(&[
            "proc {|x| x * 2}.call(1)",
            "proc {|x, y| x * y}.call(7,2)",
            "proc {|x, y| [x, y]}.call(7)",
            "proc {|x, y| [x, y]}.call(7, 5)",
            "proc {|x, y| [x, y]}.call(7, 5, 15)",
            "lambda {|x| x * 2}.call(1)",
            "lambda {|x, y| x * y}.call(7,2)",
        ]);
        run_test_error("lambda {|x| puts x}.call(1,2)");
    }

    #[test]
    fn warn() {
        run_tests(&[
            r#"warn("woo")"#,
            r#"warn("woo", :boo, 100)"#,
            r#"warn(100, uplevel:1)"#,
            r#"warn(100, category: :experimental)"#,
        ]);
        run_test_error(r#"raise "Woo""#);
        // warn writes to $stderr (not directly to OS stderr)
        run_test(
            r##"
            class MyIO; def initialize; @s = ""; end; def write(s); @s += s.to_s; end; def to_s; @s; end; end
            old = $stderr; io = MyIO.new; $stderr = io
            warn "hello"
            $stderr = old
            io.to_s
            "##,
        );
    }

    // Disabled: forking from a multi-threaded cargo test runner can leave
    // child processes deadlocked in futex_wait_queue, hanging the test run.
    //#[test]
    //fn exec_in_fork() {
    //    // fork test
    //    run_test(
    //        r##"
    //    fork { puts 42 }
    //    42
    //    "##,
    //    );
    //}

    //#[test]
    //fn exec() {
    //    // exec with multiple args (no shell): verify via system() calling a
    //    // tiny script that execs /bin/echo and captures output in the shell.
    //    run_test(
    //        r##"
    //    `sh -c '/bin/echo hello world'`.chomp
    //    "##,
    //    );
    //    // exec replaces the process: code after exec is not reached.
    //    // Verified by checking only "replaced" appears in output, not "NOT_REACHED".
    //    run_test_no_result_check(
    //        r##"
    //    pid = fork do
    //      exec "/bin/echo", "replaced"
    //      STDERR.puts "NOT_REACHED"
    //    end
    //    pid
    //    "##,
    //    );
    //    // exec with single string (uses shell)
    //    run_test_no_result_check(
    //        r##"
    //    pid = fork do
    //      exec "exit 0"
    //    end
    //    pid
    //    "##,
    //    );
    //    // exec with keyword argument (should not error)
    //    run_test_no_result_check(
    //        r##"
    //    pid = fork do
    //      exec "/bin/echo", "kw", close_others: false
    //    end
    //    pid
    //    "##,
    //    );
    //}

    #[test]
    fn exit_raises_system_exit() {
        run_test(
            r##"
        begin
          exit
        rescue SystemExit => e
          e.status
        end
        "##,
        );
    }

    #[test]
    fn exit_with_status() {
        run_test(
            r##"
        begin
          exit(42)
        rescue SystemExit => e
          e.status
        end
        "##,
        );
    }

    #[test]
    fn abort_raises_system_exit() {
        run_test(
            r##"
        begin
          abort("test")
        rescue SystemExit => e
          e.status
        end
        "##,
        );
    }

    #[test]
    fn abort_writes_to_dollar_stderr() {
        run_test(
            r##"
        class MyIO; def initialize; @s=+""; end; def write(*a); a.each{|x| @s<<x.to_s}; end; attr_reader :s; end
        io = MyIO.new
        old = $stderr
        $stderr = io
        begin
          begin; abort("a message"); rescue SystemExit; end
        ensure
          $stderr = old
        end
        io.s
        "##,
        );
    }

    #[test]
    fn sleep_nan_error() {
        // `rb_time_interval`: not negative, and not a time either.
        run_test(
            r##"
        begin
          sleep(Float::NAN)
          false
        rescue RangeError => e
          e.message
        end
        "##,
        );
    }

    #[test]
    fn sleep_negative_error() {
        run_test_no_result_check(
            r##"
        begin
          sleep(-1)
          false
        rescue ArgumentError
          true
        end
        "##,
        );
    }

    #[test]
    fn mem() {
        run_test_no_result_check(
            r##"
            ptr = ___malloc(32, true)
            ___memcpyv(ptr + 8, 0x12345678, 4)
            __assert(___read_memory(ptr, 32), "\x00\x00\x00\x00\x00\x00\x00\x00xV4\x12\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00")
        "##,
        );
    }

    #[test]
    fn p_user_defined_inspect() {
        // p calls inspect on each argument via Ruby method dispatch
        run_test_no_result_check(
            r##"
        class PFoo
          def inspect
            "pfoo_inspect"
          end
        end
        p PFoo.new
        "##,
        );
    }

    #[test]
    fn test_builtin() {
        run_tests2(&[
            ":sym.class.to_s",
            "5.class.to_s",
            "5.7.class.to_s",
            "'windows'.class.to_s",
            "puts 100",
            "print '100'",
            "p",
            "p 1",
            "p 1,2",
            "p 1,2,3",
            "nil.respond_to?(:foo)",
            "nil.inspect",
        ]);
        run_test2("Time.singleton_class.to_s");
        run_test2(r#"File.write("/tmp/foo", "woo")"#);
    }

    #[test]
    fn object_id() {
        run_test_with_prelude(
            r##"
            [id == a.object_id, a.__id__ == a.object_id]
            "##,
            r##"
            a = [1,2,3]
            id = a.object_id
            "##,
        );
        run_test_with_prelude(
            r##"
            [id == a.object_id, a.__id__ == a.object_id]
            "##,
            r##"
            a = 1356
            id = a.object_id
            "##,
        );
        run_test_with_prelude(
            r##"
            [id == a.object_id, a.__id__ == a.object_id]
            "##,
            r##"
            a = -49.52
            id = a.object_id
            "##,
        );
    }

    #[test]
    fn remove_instance_variable() {
        run_test2(
            r#"
            class Foo
              def initialize
                @a = 1
                @b = 2
              end
            end
            f = Foo.new
            f.remove_instance_variable(:@a)
            "#,
        );
        run_test2(
            r#"
            class Foo
              def initialize
                @a = 1
                @b = 2
              end
            end
            f = Foo.new
            f.remove_instance_variable(:@a)
            f.instance_variables
            "#,
        );
        run_test2(
            r#"
            class Foo
              def initialize
                @a = 1
                @b = 2
              end
            end
            f = Foo.new
            f.remove_instance_variable("@a")
            f.instance_variables
            "#,
        );
        run_test2(
            r#"
            module M
              @x = 42
              remove_instance_variable(:@x)
            end
            "#,
        );
        run_test_error(
            r#"
            obj = Object.new
            obj.remove_instance_variable(:@nonexistent)
            "#,
        );
        // A frozen receiver raises FrozenError before the ivar-existence check,
        // whether or not the ivar is defined (matches CRuby).
        run_test2(
            r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            f = Foo.new.freeze
            defined = (begin; f.remove_instance_variable(:@a); rescue => e; [e.class, f.instance_variable_defined?(:@a)]; end)
            missing = (begin; f.remove_instance_variable(:@z); rescue => e; e.class; end)
            [defined, missing]
            "#,
        );
    }

    #[test]
    fn extend() {
        run_test_with_prelude(
            r#"
        res = []
        obj = Object.new
        obj.extend Foo, Bar
        res << obj.a #=> "ok Foo"
        res << obj.b #=> "ok Bar"
        res << Klass.new.a #=> "ok Foo"
        res << Klass.b     #=> "ok Bar"
        res
        "#,
            r#"
        module Foo
          def a
            'ok Foo'
          end
        end

        module Bar
          def b
            'ok Bar'
          end
        end

        class Klass
          include Foo
          extend Bar
        end
        "#,
        );
    }

    #[test]
    fn dup() {
        run_tests(&[
            "1.dup",
            "1.5.dup",
            "'Ruby'.dup",
            ":Ruby.dup",
            "[1,2,3].dup",
            "{a:1,b:2}.dup",
            "(1..3).dup",
        ]);
    }

    #[test]
    fn dup_module() {
        run_test(
            r#"
            m = Module.new
            m.define_method(:foo) { 42 }
            d = m.dup
            d.instance_methods.include?(:foo)
            "#,
        );
        // dup should not share method table
        run_test_once(
            r#"
            m = Module.new
            m.define_method(:foo) { 42 }
            d = m.dup
            d.undef_method(:foo)
            m.instance_methods.include?(:foo)
            "#,
        );
        run_test_error("BasicObject.dup");
    }

    #[test]
    fn block_given_kernel() {
        run_test_with_prelude(
            r##"
            [check, check {}]
        "##,
            r##"
        def check
            if block_given?
                "Block is given."
            else
                "Block isn't given."
            end
        end
        "##,
        );
    }

    #[test]
    fn test_object() {
        run_test2(r#"a=Object.new; a.instance_variable_set("@i", 42)"#);
        run_test2(r#"a=Object.new; a.instance_variable_get(:@i)"#);
        run_test2(
            r#"a=Object.new; a.instance_variable_set("@i", 42); a.instance_variable_defined?(:@i)"#,
        );
        run_test2(
            r#"a=Object.new; a.instance_variable_set("@i", 42); a.instance_variable_defined?(:@j)"#,
        );
        run_test2(
            r#"a=Object.new; a.instance_variable_set("@i", 42); a.instance_variable_get(:@i)"#,
        );
        // TDDO: Object#instace_variables must return Array of Symbols,
        // ordered by the time of definition of the instance variables.
        run_test2(
            r#"
            a=Object.new;
            a.instance_variable_set("@b", 1);
            a.instance_variable_set("@e", 4);
            a.instance_variable_set("@c", 2);
            a.instance_variable_set("@j", 9);
            a.instance_variable_set("@d", 3);
            a.instance_variable_set("@a", 0);
            a.instance_variable_set("@g", 6);
            a.instance_variable_set("@l", 11);
            a.instance_variable_set("@h", 7);
            a.instance_variable_set("@i", 8);
            a.instance_variable_set("@f", 5);
            a.instance_variable_set("@k", 10);
            a.instance_variables.sort
            "#,
        );
    }

    /// `is_a?` / `instance_of?` folding under a same-target membership
    /// guard (polymorphic receiver, every class resolving to the
    /// builtin): a uniform answer folds (`SetLike` false everywhere,
    /// `Comparable` true everywhere), a non-uniform one declines to the
    /// per-receiver dispatch, and an `include` performed after warmup
    /// flips one member's answer — the recompile must see it.
    #[test]
    fn is_a_set_guarded_fold() {
        run_test_with_prelude(
            r#"
        objs = [:a, "s", 1, 2.0]
        res = []
        60.times do |i|
          o = objs[i % 4]
          res << o.is_a?(SetLike) << o.is_a?(Comparable) << o.is_a?(Integer)
          res << o.instance_of?(SetLike) << o.instance_of?(Symbol)
        end
        k = Class.new
        objs2 = [k.new, "s"]
        60.times { |i| res << objs2[i % 2].is_a?(Mx) }
        k.include(Mx)
        60.times { |i| res << objs2[i % 2].is_a?(Mx) }
        res
        "#,
            r#"
        class SetLike; end
        module Mx; end
        "#,
        );
    }

    #[test]
    fn respond_to() {
        run_test_with_prelude(
            r#"
        list = [F.new, D.new]
        res = []
        list.each{|it| res << it.hello if it.respond_to?(:hello)}
        list.each{|it| res << it.hello if it.respond_to?(:hello, false)}
        list.each{|it| it.instance_eval("res << hello if it.respond_to?(:hello, true)")}
        res
        "#,
            r#"
        class F
          def hello
            "Bonjour"
          end
        end

        class D
          private
          def hello
            "Guten Tag"
          end
        end
        "#,
        );
    }

    #[test]
    fn respond_to_missing_const_return() {
        // The default `Object#respond_to_missing?` and a user override that
        // returns a literal are answered from the ISeq's constant-return hint
        // without a Ruby call; an override that actually computes its answer
        // is still invoked with (name, include_all).
        run_test_with_prelude(
            r#"
        res = []
        [Plain.new, Always.new, Never.new, Some.new].each do |o|
          res << [o.class, o.respond_to?(:foo), o.respond_to?(:zzz), o.respond_to?(:zzz, true)]
        end
        res << Some.log.uniq.sort_by(&:to_s)
        res
        "#,
            r#"
        class Plain; end
        class Always
          def respond_to_missing?(n, p) = true
        end
        class Never
          def respond_to_missing?(n, p) = false
        end
        class Some
          @log = []
          def self.log = @log
          def respond_to_missing?(n, priv)
            Some.log << [n, priv]
            n == :zzz
          end
        end
        "#,
        );
    }

    #[test]
    fn invoke_const_return_arity() {
        // `invoke_func` answers a constant-returning method without a
        // frame, but only when the arguments would bind: wrong positional
        // counts, unexpected keywords, and missing required keywords must
        // still raise from the builtin call paths (send / Method#call).
        run_test(
            r##"
        class C
          def none = :n
          def one(a) = nil
          def opt(a, b = 1, *r) = 42
          def kw(k:) = true
          def optkw(k: 1) = false
          def blk(&b) = 7
        end
        c = C.new
        r = []
        [[:none, []], [:none, [1]], [:one, []], [:one, [1]], [:one, [1, 2]],
         [:opt, []], [:opt, [1]], [:opt, [1, 2, 3, 4]], [:kw, []], [:kw, [{k: 1}]],
         [:optkw, []], [:blk, []]].each do |m, args|
          r << begin
            [c.send(m, *args), c.method(m).call(*args), c.public_send(m, *args)]
          rescue ArgumentError => e
            e.message
          end
        end
        r << begin; c.send(:one, 1, k: 2); rescue ArgumentError => e; e.message; end
        r << begin; c.send(:none, k: 2); rescue ArgumentError => e; e.message; end
        r << c.send(:kw, k: 5) << c.send(:optkw, k: 5) << c.send(:blk) { 1 }
        r
        "##,
        );
    }

    #[test]
    fn kernel_integer() {
        run_tests2(&[r#"Integer(-2435)"#, r#"Integer("2435")"#]);
        run_test_error(r#"Integer("2435.78")"#);
        run_test_error(r#"Integer([4])"#);
        run_tests2(&[
            r#"Integer(-2435766756886769978978435)"#,
            r#"Integer(2435.4556787)"#,
        ]);
    }

    #[test]
    fn kernel_integer_to_int_coercion() {
        // Integer() should call to_int on non-numeric arguments
        run_test_with_prelude(
            r#"Integer(o)"#,
            r#"class C; def to_int; 42; end; end; o = C.new"#,
        );
    }

    #[test]
    fn kernel_integer_base_zero() {
        // Base 0 is "no base": only a nonzero base insists on a String.
        run_test(
            r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            [Integer(5, 0), Integer(5.7, 0), Integer("0x1A", 0), e { Integer(5, 10) },
             e { Integer(nil, 0) }, e { Integer(Object.new, 0) }, Integer("12", 0, exception: false)]
            "##,
        );
    }

    #[test]
    fn kernel_float_ruby_fast_path() {
        // `Float()` is Ruby (builtins/kernel.rb): a Float or an Integer
        // returns there, everything else goes to the native `__float`.
        run_test(
            r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            nan = Float::NAN
            [Float(1.5), Float(3), Float(-2**70), Float(2**70), Float("1.5"), Float(" 1e3 "),
             Float(Rational(1, 2)), Float(nan).equal?(nan), Float(1.5, exception: false),
             Float(3, exception: false), Float("x", exception: false), Float(nil, exception: false),
             e { Float("x") }, e { Float(nil) }, e { Float(1.5, exception: nil) },
             e { Float(3, exception: 1) }, Kernel.Float(2), method(:Float).arity,
             method(:Float).parameters]
            "##,
        );
        run_test_with_prelude(
            r#"Float(o)"#,
            r#"class C; def to_f; 4.5; end; end; o = C.new"#,
        );
    }

    #[test]
    fn kernel_integer_prefixed_strings() {
        // Hex / oct / bin / decimal prefixes via autodetect (base 0).
        run_tests(&[
            r#"Integer("0x42")"#,
            r#"Integer("0X42")"#,
            r#"Integer("0b101")"#,
            r#"Integer("0B101")"#,
            r#"Integer("0o17")"#,
            r#"Integer("0O17")"#,
            r#"Integer("0d42")"#,
            r#"Integer("042")"#, // leading 0 → octal
            r#"Integer("42")"#,
            r#"Integer("-0x42")"#,
            r#"Integer(" +0x42 ")"#, // whitespace tolerated
            r#"Integer("1_000_000")"#,
            // Explicit base.
            r#"Integer("42", 16)"#,
            r#"Integer("42", 8)"#,
            r#"Integer("0x42", 16)"#, // matching prefix is OK
            // Invalid forms surface ArgumentError; capture the message
            // to verify the quoted-input wording.
            r#"begin; Integer("0x"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Integer("12abc"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Integer("0xZZ"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Integer("__1"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Integer("1__1"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Integer("0x42", 10); rescue ArgumentError => e; e.message; end"#,
        ]);
    }

    #[test]
    fn kernel_float_hex_and_underscore() {
        // Hex floats.
        run_tests(&[
            r#"Float("0xA")"#,
            r#"Float("0X1f")"#,
            r#"Float("0xA.B")"#,
            r#"Float("0xA.Bp3")"#,
            r#"Float("0x1.8p+3")"#,
            // Decimal with underscores between digits.
            r#"Float("10_1_0.5_5_5")"#,
            r#"Float("1.5e1_0")"#,
            // Whitespace and sign.
            r#"Float(" -1.5 ")"#,
        ]);
        // Forms CRuby rejects.
        run_tests(&[
            r#"begin; Float(""); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Float("nan"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Float("inf"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Float("10__10"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Float("_1.0"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Float("1.0_"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Float("0b1"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Float("10e10.5"); rescue ArgumentError => e; e.message; end"#,
        ]);
    }

    #[test]
    fn kernel_float_to_f_coercion() {
        // Float() should call to_f on non-numeric arguments
        run_test_with_prelude(
            r#"Float(o)"#,
            r#"class C; def to_f; 3.14; end; end; o = C.new"#,
        );
    }

    #[test]
    fn kernel_rational() {
        run_tests(&[
            // Integer arguments
            "Rational(3, 4).to_s",
            "Rational(6, 4).to_s",
            // Single integer
            "Rational(5).to_s",
            // Float argument
            "Rational(1.5).to_s",
            "Rational(0.0).to_s",
            // Two floats
            "Rational(1.5, 2.0).to_s",
            // Mixed float/int
            "Rational(1.5, 3).to_s",
            // Rational passthrough
            "Rational(Rational(3, 4)).to_s",
            // Rational / Integer
            "Rational(Rational(3, 4), 2).to_s",
        ]);
        // Division by zero
        run_test_error("Rational(1, 0)");
        // Type error
        run_test_error("Rational(:foo)");
    }

    /// `Rational(*, exception: false)` swallows conversion errors and
    /// returns nil instead of raising — same shape as
    /// `Float(*, exception: …)` and `Integer(*, exception: …)`.
    #[test]
    fn kernel_rational_exception_kw() {
        run_tests(&[
            // Symbol can't coerce; with exception: false ⇒ nil.
            r#"Rational(:foo, exception: false).inspect"#,
            // Two-arg form also honors the kwarg.
            r#"Rational(:foo, 2, exception: false).inspect"#,
            // exception: true is the default — still returns the result.
            r#"Rational(3, 2, exception: true).to_s"#,
        ]);
        // exception: true preserves the error (`Rational(:foo)`).
        run_test_error(r#"Rational(:foo, exception: true)"#);
    }

    #[test]
    fn kernel_integer_exception_and_coercion() {
        // `exception: false` swallows conversion errors -> nil.
        run_tests(&[
            r#"Integer("abc", exception: false).inspect"#,
            r#"Integer(nil, exception: false).inspect"#,
            r#"Integer("---1", exception: false).inspect"#,
            r#"Integer("42", exception: false)"#,
        ]);
        // NaN / Infinity raise FloatDomainError.
        run_test_error("Integer(0.0 / 0.0)");
        run_test_error("Integer(1.0 / 0.0)");
        // to_int returning a non-Integer falls back to to_i.
        run_test_with_prelude(
            r#"Integer(o)"#,
            r#"class C; def to_int; "1"; end; def to_i; 42; end; end; o = C.new"#,
        );
        run_test_with_prelude(
            r#"Integer(o)"#,
            r#"class C; def to_int; nil; end; def to_i; 7; end; end; o = C.new"#,
        );
    }

    #[test]
    fn kernel_float_exception_and_overflow() {
        // Overflow of a valid literal -> Infinity (not ArgumentError).
        run_tests(&[
            r#"Float("2e1000").infinite?"#,
            r#"Float("2E1000") == Float::INFINITY"#,
            r#"Float("abc", exception: false).inspect"#,
            r#"Float(nil, exception: false).inspect"#,
        ]);
        // nil -> TypeError.
        run_test_error("Float(nil)");
        // `_` adjacent to the exponent marker is rejected.
        run_test_error(r#"Float("2e_100")"#);
        run_test_error(r#"Float("2_e100")"#);
        run_test_error(r#"Float("20e100_")"#);
        // #to_f must return a Float, not an Integer.
        run_test_error(r#"o = Object.new; def o.to_f; 123; end; Float(o)"#);
    }

    #[test]
    fn kernel_complex_string_parsing() {
        run_tests(&[
            r#"Complex("9").to_s"#,
            r#"Complex("-3").to_s"#,
            r#"Complex("2/3").to_s"#,
            r#"Complex("4+2/3i").to_s"#,
            r#"Complex("2.3").to_s"#,
            r#"Complex("4+2.3i").to_s"#,
            r#"Complex("35i").to_s"#,
            r#"Complex("i").to_s"#,
            r#"Complex("-i").to_s"#,
            r#"Complex("79+4i").to_s"#,
            r#"Complex("79-i").to_s"#,
            r#"Complex("79+4J").to_s"#,
            r#"Complex("2e3+4i").to_s"#,
            r#"Complex("  79+4i  ").to_s"#,
            r#"Complex("7_9+4_0i").to_s"#,
            // exception: false swallows parse errors.
            r#"Complex("ruby", exception: false).inspect"#,
            r#"Complex("79+4iruby", exception: false).inspect"#,
            r#"Complex("NaN", exception: false).inspect"#,
            r#"Complex("7__9+4__0i", exception: false).inspect"#,
        ]);
        // Invalid strings raise ArgumentError; nil raises TypeError.
        run_test_error(r#"Complex("ruby")"#);
        run_test_error(r#"Complex("Infinity")"#);
        run_test_error("Complex(nil)");
        run_test_error("Complex(0, nil)");
        // #to_c coercion for a single non-Numeric argument.
        run_test_with_prelude(
            r#"Complex(o).to_s"#,
            r#"class C; def to_c; Complex(0, 1); end; end; o = C.new"#,
        );
    }

    #[test]
    fn kernel_conversion_branch_coverage() {
        // Integer: bare nil -> TypeError; -Infinity branch; valid
        // float truncation; exception:false on a float-domain error.
        run_test_error("Integer(nil)");
        run_test_error("Integer(-1.0 / 0.0)");
        run_tests(&[
            "Integer(3.99)",
            "Integer(-3.99)",
            r#"Integer(0.0 / 0.0, exception: false).inspect"#,
            r#"Integer(1.0 / 0.0, exception: false).inspect"#,
            r#"Integer("0b1010")"#,
            r#"Integer("0o17")"#,
            r#"Integer("0xff")"#,
            r#"Integer("  -10  ")"#,
        ]);
        run_test_with_prelude(
            r#"Integer(o)"#,
            r#"class C; def to_int; 99; end; end; o = C.new"#,
        );
        // Float: successful #to_f coercion; exception:false -> nil;
        // hex float literal string.
        run_test_with_prelude(
            r#"Float(o)"#,
            r#"class C; def to_f; 1.5; end; end; o = C.new"#,
        );
        run_tests(&[
            r#"Float(nil, exception: false).inspect"#,
            r#"Float("1.0e3")"#,
            r#"Float("0x1.8p3")"#,
            r#"Float(:sym, exception: false).inspect"#,
        ]);
        run_test_error("Float(:sym)");
        // Complex: exception:false -> nil; symbol real part; numeric
        // pairs; invalid polar.
        run_tests(&[
            r#"Complex(nil, exception: false).inspect"#,
            r#"Complex(1, 2).to_s"#,
            r#"Complex(1.5, -2).to_s"#,
            r#"Complex("ruby", exception: false).inspect"#,
        ]);
        // A non-real (Symbol) part is a TypeError even with
        // `exception: false` (CRuby raises regardless).
        run_test_error("Complex(:x, 0)");
        run_test_error("Complex(:x, 0, exception: false)");
        run_test_error(r#"Complex("1@")"#);
    }

    /// The fold answers from the receiver's *real* class, so a singleton
    /// (`def o.x`) must not change the result, a subclass must not count as
    /// its parent, and a module must never match. A non-literal argument has
    /// to keep the generic path, where a non-class argument still raises.
    #[test]
    fn object_instance_of_jit() {
        run_test(
            r##"
            class C; end
            class D < C; end
            o = C.new
            def o.only_mine; end

            r = nil
            i = 0
            while i < 30
              r = [o.instance_of?(C), o.instance_of?(D),
                   D.new.instance_of?(D), D.new.instance_of?(C),
                   1.instance_of?(Integer), 1.instance_of?(Numeric),
                   "s".instance_of?(String), nil.instance_of?(NilClass),
                   :s.instance_of?(Symbol), o.instance_of?(Comparable)]
              i += 1
            end
            r
            "##,
        );
        // Argument not known at compile time: the generic path must still
        // answer correctly, and still raise for a non-class argument.
        run_test(
            r##"
            class C; end
            o = C.new
            klasses = [C, String, Object]
            r = []
            i = 0
            while i < 30
              r = klasses.map { |k| o.instance_of?(k) }
              i += 1
            end
            r << (begin; o.instance_of?(3); rescue TypeError; :typeerr; end)
            r
            "##,
        );
    }

    #[test]
    fn object_instance_of() {
        run_tests2(&[
            r#"5.instance_of?(Integer)"#,
            r#"5.instance_of?(Float)"#,
            r#":ruby.instance_of?(Symbol)"#,
            r#":ruby.instance_of?(Object)"#,
        ]);
        run_test2(
            r#"
        class C < Object
        end
        class S < C
        end

        obj = S.new
        [obj.instance_of?(S), obj.instance_of?(C)]
        "#,
        );
        run_test_error(r#"5.instance_of?(7)"#);
    }

    #[test]
    fn object_isa() {
        run_tests(&[
            "4.is_a? Integer",
            "4.5.is_a? Integer",
            "'Ruby'.is_a? Integer",
            "4.5.is_a? Float",
            "'Ruby'.is_a? Float",
        ]);
        run_test(
            r#"
        class C
        end
        C.new.is_a? C"#,
        );
        run_test(
            r#"
        class S
        end
        class C < S
        end
        c = C.new
        [c.is_a?(S), c.is_a?(C)]"#,
        );
        // Walks include / superclass chain so JIT must consult ancestors.
        // kind_of? alias resolves to the same inline.
        run_tests(&[
            r#"
            [5.is_a?(Integer), 5.is_a?(Numeric), 5.is_a?(Comparable),
             5.is_a?(Object), 5.is_a?(Kernel), 5.is_a?(BasicObject),
             5.is_a?(Float), 5.is_a?(String)]
            "#,
            r#"[5.kind_of?(Integer), 5.kind_of?(Float), "x".kind_of?(String)]"#,
        ]);
        // Make is_a? called from a hot method so the JIT compiles and
        // fires the inline (run_test runs the snippet 25 times).
        run_test(
            r#"
            def check(o); o.is_a?(Integer); end
            r = []
            1000.times { r << check(1) }
            r.uniq
            "#,
        );
    }

    #[test]
    fn object_nil() {
        run_tests(&[
            "4.nil?",
            "4.5.nil?",
            "nil.nil?",
            "true.nil?",
            "false.nil?",
            "[].nil?",
        ]);
    }

    /// #2221, #2223: a lone command string is the shell's by CRuby's
    /// rule (`rb_exec_fillarg`) and a program with its arguments is
    /// never the shell's, on every way to a child alike: `system` with
    /// and without options, `spawn`, the backtick and `IO.popen`. A
    /// command that could not be exec'd leaves the exit 127 of a child
    /// that was really forked (`$?.pid`), and `exception: true` names
    /// the command as it was written.
    #[test]
    fn command_string_reaches_the_shell_as_in_cruby() {
        run_test_once(
            r##"
            t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
            st = -> { s = $?; s && [s.exitstatus, s.pid > 0] }
            res = []
            # One command string, which the shell runs when it looks like shell
            # syntax: an assignment before the command name, a word that is only
            # shell syntax, a comment. Otherwise it is split at spaces and tabs.
            ["FOO=1 true", " FOO=1 true", "A=b/true", "a/b=c", "true A=1", "exit 4", "true # x",
             "true\ttrue", "true　x", "nonexistent_cmd_xyz arg", "", "exitx", ":"].each do |c|
              res << [c, t.() { system(c) }, st.()]
              res << t.() { system(c, exception: true) }
              res << t.() { system(c, in: :in, exception: true) }
              res << [t.() { Process.wait(spawn(c)); :pid }, st.()]
              res << [t.() { `#{c}` }, st.()]
              res << [t.() { IO.popen(c, &:read) }, st.()]
            end
            # Several arguments are a program and its arguments, never the shell's.
            [["exit", "4"], ["FOO=1", "true"], ["true", "$HOME"], [["true", "argv0"]]].each do |c|
              res << [c, t.() { system(*c) }, st.()]
              res << t.() { system(*c, exception: true) }
              res << [t.() { Process.wait(spawn(*c)); :pid }, st.()]
            end
            res << `/bin/echo A=1`
            # A lone Hash is the options, which leaves no command.
            res << [t.() { system(exception: true) }, t.() { system({}) }]
            # The backtick forgets `$?` on entry, and takes a String only.
            system("exit 3")
            res << [t.() { `\0` }, $?, t.() { Kernel.send(:`, ["true"]) }]
            res
            "##,
        );
    }

    #[test]
    fn a_null_byte_in_a_command() {
        // The command and its arguments are C strings to exec(2): a NUL
        // in one is an ArgumentError of the call itself, in backticks
        // (which had it as RuntimeError "Unknown error") and in `system`
        // (which answered nil) as in `spawn`, `exec` and `IO.popen`
        // (#2193). `system` reads its arguments before it forgets `$?`,
        // backticks forget it first.
        run_test_once(
            r##"
            calls = {
              backtick: -> { `echo a\0b` },
              percent_x: -> { %x(echo a\0b) },
              binary: -> { `echo \xff\0` },
              to_str: -> { o = Object.new; def o.to_str = "echo a\0b"; Kernel.send(:`, o) },
              system: -> { system("echo a\0b") },
              system_arg: -> { system("echo", "a\0b") },
              system_program: -> { system("ec\0ho", "a") },
              system_exception: -> { system("echo a\0b", exception: true) },
              system_false: -> { system("echo a\0b", exception: false) },
              system_env: -> { system({ "A" => "1" }, "echo a\0b") },
              system_argv0: -> { system(["echo", "ec\0ho"], "a") },
              system_redirect: -> { system("echo a\0b", out: File::NULL) },
              system_only_nul: -> { system("\0") },
            }
            calls.map do |name, call|
              system("true")
              res = begin
                call.()
              rescue => e
                [e.class, e.message]
              end
              [name, res, $?.nil? ? nil : $?.exitstatus]
            end
            "##,
        );
        // A command without one still runs, and still leaves its status.
        run_test_once(
            r##"
            [`echo a b`, $?.exitstatus, system("exit 3"), $?.exitstatus,
             (`nonexistent_command_2193` rescue $!.class), $?.exitstatus,
             system("nonexistent_command_2193"), $?.exitstatus]
            "##,
        );
    }

    #[test]
    fn system_runs_a_script_without_a_shebang_through_sh() {
        // An executable text file without a shebang fails `execve` with
        // ENOEXEC and runs through /bin/sh instead (execvp's fallback).
        // From a thread, so the child's signal mask is reset on that
        // path too (`scheduler::reset_child_sigmask`).
        run_test_once(
            r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_noshebang_#{Process.pid}")
            File.write(path, "exit 7\n")
            File.chmod(0o755, path)
            r = Thread.new { [system(path), $?.exitstatus, system(path, "a")] }.value
            File.delete(path)
            r
            "#,
        );
    }

    #[test]
    fn kernel_system() {
        run_tests(&[
            r#"system "ls""#,
            r#"system "jkjkjk""#,
            r#"system "*""#,
            r#"`pwd`"#,
            r#"`*`"#,
            // env hash / spawn options / exception: go through `spawn`.
            r#"system({"MONORUBY_SYS_T" => "x"}, "sh", "-c", "test \"$MONORUBY_SYS_T\" = x")"#,
            r#"system({"MONORUBY_SYS_T" => "1"}, "sh", "-c", "exit 3"); $?.exitstatus"#,
            r#"system("sh", "-c", "exit 0", chdir: "/")"#,
            r#"system({"MONORUBY_SYS_T" => "1"}, "no_such_cmd_qq_zz")"#,
            r#"system("true", exception: true)"#,
            r#"begin; system({"MONORUBY_SYS_T" => "1"}, "sh", "-c", "exit 2", exception: true); rescue RuntimeError => e; e.message; end"#,
            r#"begin; system({"MONORUBY_SYS_T" => "1"}, "no_such_cmd_qq_zz", exception: true); rescue SystemCallError => e; e.class; end"#,
            // `exception: nil` is the default; it may ride with other options.
            r#"system("true", exception: nil)"#,
            r#"system("sh", "-c", "exit 0", chdir: "/", exception: true)"#,
            r#"system("sh", "-c", "exit 5", chdir: "/", exception: false)"#,
            // A child killed by a signal is reported as such.
            r#"begin; system("sh", "-c", "kill -9 $$", chdir: "/", exception: true); rescue RuntimeError => e; e.message; end"#,
        ]);
        run_test_error(r#"``"#);
        run_test_error(r#"system()"#);
    }

    #[test]
    fn require_miss_skips_gem_activation() {
        // A miss on a relative, absolute, `./`, `../` or `~` name is a plain
        // LoadError without consulting rubygems; only a bare feature name
        // falls back to `Gem.try_activate`.
        run_test_once(
            r#"
            res = []
            ["/no/such/mrb_feat_zz", "./no_such_mrb_feat_zz", "../no_such_mrb_feat_zz",
             "no_such_mrb_feat_zz"].each do |name|
              res << (begin; require name; rescue LoadError => e; e.path; end)
            end
            res << (begin; require "~/no_such_mrb_feat_zz"; rescue LoadError; :tilde; end)
            res << (begin; require_relative "no_such_mrb_feat_zz"; rescue LoadError; :rel; end)
            res
            "#,
        );
    }

    #[test]
    fn to_enum() {
        run_test(
            r#"
        e = [1,2,3,4,5].to_enum
        e.next
        "#,
        );
    }

    #[test]
    fn send() {
        run_test(
            r#"
        "ruby".send(:sub, /./, "R")
        "#,
        );
        run_test(
            r#"
        class Foo
            def foo() "foo" end
            def bar() "bar" end
            def baz() "baz" end
        end
        methods = {1 => :foo, 2 => :bar, 3 => :baz}
        f = Foo.new
        [f.send(methods[1]), f.send(methods[2]), f.send(methods[3])]
        "#,
        );
        run_test_with_prelude(
            r#"
            o.send(:f){ 3 }
            "#,
            r#"
            class C
                def f
                    yield
                end
            end
            o = C.new
            "#,
        );
    }

    #[test]
    fn object_send() {
        run_test_with_prelude(
            r##"
        o = C.new
        [o.send(:foo), o.send("foo"), o.send(:bar, 20), o.send(*[:foo]), o.send(*["bar", 100])]
        "##,
            r##"
        class C
            def foo
                1
            end
            def bar(x)
                x
            end
        end
        "##,
        );
        run_test_error(
            r##"
        class C
            def foo
                1
            end
        end
        C.new.send
        "##,
        );
        run_test_error(
            r##"
        class C
            def foo
                1
            end
        end
        C.new.send(200, 100)
        "##,
        );
        run_test_error(
            r##"
        class C
            def foo
                1
            end
        end
        C.new.send(:foo, 100)
        "##,
        );
        run_test_error(
            r##"
        class C
            def foo
                1
            end
        end
        C.new.send(*[])
        "##,
        );
        run_test_error(
            r##"
          class C
            def b(x, y, z)
              puts "x=#{[x, y, z]}"
            end
          end

          o = C.new
          30.times do |x|
            if x == 28 then
              eval('class C; def b(x); puts "x=#{x}" ;end; end')
            end
            o.send(:b, x, 2, 3)
          end
            "##,
        );
    }

    ///
    /// `send(:literal)` is resolved at compile time and compiled as the
    /// direct call it spells (`CallSiteInfo::send_direct`), so these cover
    /// the semantics that rewrite has to keep. Every loop is long enough
    /// that the site is JIT-compiled inside a single evaluation.
    ///
    #[test]
    fn variadic_native_arguments() {
        // Natives declared `BuiltinDef::variadic` take their
        // positionals in `VARIADIC_CAP` fixed slots and box only an
        // overflow (`Lfp::variadic_args`): every arity around the cap,
        // with keywords, a block, and through the Symbol#to_proc fast
        // path, against CRuby with the JIT warm.
        run_tests(&[
            r##"big = Array.new(13) { |i| "x#{i}" }; ["abc".start_with?, "abc".start_with?("ab"), "abc".start_with?(*Array.new(7, "zz"), "a"), "abc".start_with?(*Array.new(8, "zz"), "a"), "abc".start_with?(*big, "ab"), "abc".start_with?(*big)]"##,
            r##"r = "abc".start_with?(/a(b)/); [r, $~[1]]"##,
            r##"["abc".end_with?, "abc".end_with?("bc"), "abc".end_with?(*Array.new(8, "zz"), "c"), "abc".end_with?(*Array.new(12, "zz"), "c"), "abc".end_with?(*Array.new(12, "zz"))]"##,
            r##"begin; "abc".end_with?(/c/); rescue => e; e.class; end"##,
            r##"begin; "abc".end_with?(1); rescue => e; e.class; end"##,
            r##"begin; "a\xff".b.end_with?("é"); rescue => e; e.class; end"##,
            r##"[:abc.start_with?("a", "zz"), :abc.start_with?(*Array.new(8, "zz"), "a"), :abc.start_with?, :abc.end_with?("c"), :abc.end_with?, :abc.end_with?(*Array.new(8, "zz"), "c"), :abc.end_with?(*Array.new(12, "zz"), "c"), :"é=".end_with?("="), :"é=".end_with?("é")]"##,
            r##"r = :abc.start_with?(/a(b)/); [r, $~[1]]"##,
            r##"begin; :abc.end_with?(/c/); rescue => e; e.class; end"##,
            r##"class VC; def m(*a, **k, &b) = [a, k, b&.call]; private def priv(x) = x * 2; def method_missing(n, *a) = [:mm, n, a]; end; c = VC.new; [c.send(:m), c.send(:m, *(1..8)), c.send(:m, *(1..12)), c.send(:m, 1, a: 2), c.send(:m, 1) { 42 }, c.send(:priv, 3), c.send("priv", 4), c.send(:nope, 1, 2), c.__send__(:m, *(1..8), z: 1)]"##,
            r##"class VD; def m(*a, **k) = [a, k]; private def priv(x) = x; def method_missing(n, *a) = [:mm, n, a]; end; c = VD.new; [c.public_send(:m, 1, 2), c.public_send(:m, *(1..9)), c.public_send(:priv, 3), c.public_send(:m, k: 1)]"##,
            r##"c = Object.new; begin; c.send; rescue => e; [e.class, e.message]; end"##,
            r##"c = Object.new; begin; c.public_send; rescue => e; [e.class, e.message]; end"##,
            r##"class VB < BasicObject; def hi(*a, **k) = [:hi, a, k]; end; b = VB.new; [b.__send__(:hi), b.__send__(:hi, *(1..9)), b.__send__(:hi, 1, k: 2)]"##,
            r##"c = Object.new; [c.instance_exec { self.class }, c.instance_exec(1, 2, 3) { |*a| a }, c.instance_exec(*(1..9)) { |*a| a }, c.instance_exec(*(1..13)) { |a, *b, z| [a, b.size, z] }]"##,
            r##"pr = proc { |*a, **k| [a, k] }; [pr.call, pr.call(1, 2), pr.call(*(1..9)), pr.call(*(1..13)), pr.call(1, k: 2), pr[*(1..9)], pr.yield(1, 2), pr === 5, pr.call({ a: 1 })]"##,
            r##"l = lambda { |a, b = 2, *c| [a, b, c] }; [l.call(1), l.call(*(1..9)), (l.call rescue $!.class)]"##,
            r##"class VE; def m(*a, **k, &b) = [a, k, b&.call]; end; c = VE.new; [:+.to_proc.call(1, 2), :m.to_proc.call(c, *(1..8)), :m.to_proc.call(c, *(1..12)), :m.to_proc.call(c, 1, k: 2), :m.to_proc.call(c, 1) { 7 }, (:m.to_proc.call rescue $!.class)]"##,
            // The `&:sym` and `&method(:m)` bodies through yield, map and
            // call, with keywords, and what they report as parameters.
            r##"class VF; def m(*a, **k, &b) = [a, k, b&.call]; def mm = 1; end; c = VF.new; def vf_y(&b) = yield(VF.new, *(1..9)); def vf_y0(&b) = yield; [[1, 2, 3].map(&:to_s), [[1, 2]].map(&:first), vf_y(&:m), (vf_y0(&:to_s) rescue $!.class), :m.to_proc.curry(2)[c][1], [c].map(&:m), :m.to_proc.arity, :m.to_proc.parameters, :m.to_proc.lambda?, "".method(:end_with?).parameters, "".method(:end_with?).arity, :abc.method(:end_with?).arity]"##,
            r##"class VG; def m(*a, **k, &b) = [a, k, b&.call]; def mm = 1; end; c = VG.new; def vg_y2(&b) = yield(1, 2, 3); o = Object.new; def o.method_missing(n, *a, **k) = [n, a, k]; def o.respond_to_missing?(*) = true; [c.method(:mm).to_proc.call, c.method(:m).to_proc.call(1, 2), c.method(:m).to_proc.call(*(1..9)), c.method(:m).to_proc.call(*(1..13)), c.method(:m).to_proc.call(1, k: 2), c.method(:m).to_proc.call(1) { 5 }, [1, 2].map(&c.method(:m)), vg_y2(&c.method(:m)), o.method(:zz).to_proc.call(1, 2), o.method(:zz).to_proc.call(1, k: 3), c.method(:m).to_proc.arity, c.method(:m).to_proc.parameters, c.method(:m).to_proc.lambda?]"##,
        ]);
    }

    #[test]
    fn object_send_literal_name() {
        // What `send` is for: private and protected targets, plus an
        // accessor, a block and the `__send__` spelling.
        run_test_with_prelude(
            r##"
        o = C.new
        o.at = 3
        acc = []
        i = 0
        while i < 300
          acc << o.send(:pub, i % 2)
          acc << o.send(:pri)
          acc << o.send(:pro)
          acc << o.send(:at)
          acc << o.send(:blk) { |x| x * 2 }
          acc << o.__send__(:pub, 9)
          i += 1
        end
        acc.uniq
        "##,
            r##"
        class C
          def pub(x) = "pub#{x}"
          private def pri = "pri"
          protected def pro = "pro"
          def blk = (yield 21)
          attr_accessor :at
        end
        "##,
        );
        // A polymorphic site: the receiver classes agree on `send` and on
        // nothing else, so no one class's resolution may be baked in.
        run_test(
            r##"
        class P1; def go = "P1"; end
        class P2; def go = "P2"; end
        class P3; def go = "P3"; end
        objs = [P1.new, P2.new, P3.new]
        out = []
        i = 0
        while i < 300
          out << objs[i % 3].send(:go)
          i += 1
        end
        out.each_slice(3).to_a.uniq
        "##,
        );
        // No compile-time resolution: the name lookup has to stay, and
        // find `method_missing`.
        run_test(
            r##"
        class M
          def method_missing(name, *a) = "mm:#{name}:#{a.size}"
          def respond_to_missing?(n, p = false) = true
        end
        o = M.new
        out = []
        i = 0
        while i < 300
          out << o.send(:nope, 1, 2)
          i += 1
        end
        out.uniq
        "##,
        );
        // `send(:send, ...)`, and a BasicObject receiver.
        run_test(
            r##"
        class N; def f(x) = x + 1; end
        class Bare < BasicObject; def hi = "hi"; end
        o = N.new
        b = Bare.new
        out = []
        i = 0
        while i < 300
          out << o.send(:send, :f, i % 3)
          out << b.__send__(:hi)
          i += 1
        end
        out.uniq.sort_by { |x| x.to_s }
        "##,
        );
        // The receiver class flips after the site has been compiled with
        // one class's resolution baked in. The miss takes the site's
        // ordinary recompile policy, and the recompile reads the `send`
        // site's polymorphic method cache — by then holding both classes —
        // so it settles on the name lookup instead of flip-flopping.
        run_test(
            r##"
        class F1; def go = "F1"; end
        class F2; def go = "F2"; end
        out = []
        o = F1.new
        i = 0
        while i < 600
          out << o.send(:go)
          o = F2.new if i == 300
          i += 1
        end
        [out.first, out.last, out.uniq]
        "##,
        );
        // The argument count is still the target's business.
        run_test_error(
            r##"
        class N; def f(x) = x + 1; end
        o = N.new
        i = 0
        while i < 300
          o.send(:f, 1)
          i += 1
        end
        o.send(:f, 1, 2)
        "##,
        );
    }

    ///
    /// A definition that lands after the `send(:literal)` site is compiled
    /// has to retire the resolution baked into it — the target's, and
    /// `send`'s own.
    ///
    #[test]
    fn object_send_literal_name_redefinition() {
        run_test_once(
            r##"
        class R; def t = "old"; end
        o = R.new
        out = []
        i = 0
        while i < 300
          out << o.send(:t)
          eval('class R; def t = "new"; end') if i == 200
          i += 1
        end
        out.uniq
        "##,
        );
        run_test_once(
            r##"
        class S; def t = "target"; end
        o = S.new
        out = []
        i = 0
        while i < 300
          out << o.send(:t)
          eval('class S; def send(*a) = "mine:#{a[0]}"; end') if i == 200
          i += 1
        end
        [out.uniq, o.__send__(:t)]
        "##,
        );
    }

    #[test]
    fn public_send() {
        run_test(
            r##"
        class C
          def foo; "foo"; end
        end
        C.new.public_send(:foo)
        "##,
        );
        run_test(
            r##"
        class C
          def bar(x); x * 2; end
        end
        C.new.public_send(:bar, 21)
        "##,
        );
        run_test(
            r##"
        class C
          def baz; yield + 1; end
        end
        C.new.public_send(:baz) { 41 }
        "##,
        );
        // private method => NoMethodError
        run_test_error(
            r##"
        class C
          private def pri; "private"; end
        end
        C.new.public_send(:pri)
        "##,
        );
        // protected method => NoMethodError even from same class hierarchy
        run_test_error(
            r##"
        class C
          protected def pro; "protected"; end
          def call_pro(other); other.public_send(:pro); end
        end
        C.new.call_pro(C.new)
        "##,
        );
        // protected method from outside => NoMethodError
        run_test_error(
            r##"
        class C
          protected def pro; "protected"; end
        end
        C.new.public_send(:pro)
        "##,
        );
    }

    #[test]
    fn methods() {
        run_test_with_prelude(
            r##"
        [
          obj.singleton_methods(false).sort,
          (obj.singleton_methods(true) - obj2.singleton_methods(true)).sort,
          obj.methods(false).sort,
          (obj.methods(true) - obj2.methods(true)).sort,
          Foo.singleton_methods(false).sort,
          (Foo.singleton_methods(true) - Foo2.singleton_methods(true)).sort
        ]
        "##,
            r##"
        Parent = Class.new

        class <<Parent
          private;   def private_class_parent() end
          protected; def protected_class_parent() end
          public;    def public_class_parent() end
        end

        Foo = Class.new(Parent)
        Foo2 = Class.new()

        class <<Foo
          private;   def private_class_foo() end
          protected; def protected_class_foo() end
          public;    def public_class_foo() end
        end

        module Bar
          private;   def private_bar()   end
          protected; def protected_bar() end
          public;    def public_bar()    end
        end

        obj = Foo.new
        obj2 = Foo.new

        class << obj
          include Bar
          private;   def private_self()   end
          protected; def protected_self() end
          public;    def public_self()    end
        end
        "##,
        );
    }

    #[test]
    fn define_singleton_method() {
        // with block
        run_test(
            r#"
            obj = Object.new
            obj.define_singleton_method(:greet) { "hello" }
            obj.greet
            "#,
        );
        // with block taking arguments
        run_test(
            r#"
            obj = Object.new
            obj.define_singleton_method(:add) { |a, b| a + b }
            obj.add(3, 4)
            "#,
        );
        // returns symbol
        run_test(
            r#"
            obj = Object.new
            obj.define_singleton_method(:foo) { 42 }
            "#,
        );
        // with string name
        run_test(
            r#"
            obj = Object.new
            obj.define_singleton_method("bar") { "baz" }
            obj.bar
            "#,
        );
        // with Proc
        run_test(
            r#"
            obj = Object.new
            pr = Proc.new { |x| x * 2 }
            obj.define_singleton_method(:double, pr)
            obj.double(5)
            "#,
        );
        // with Method
        run_test(
            r#"
            class Foo
              def hello
                "hello from Foo"
              end
            end
            obj = Foo.new
            obj.define_singleton_method(:greet, obj.method(:hello))
            obj.greet
            "#,
        );
        // with UnboundMethod
        run_test(
            r#"
            class Foo
              def hi
                "hi"
              end
            end
            obj = Foo.new
            obj.define_singleton_method(:greet, Foo.instance_method(:hi))
            obj.greet
            "#,
        );
        // does not affect other instances
        run_test(
            r#"
            a = Object.new
            b = Object.new
            a.define_singleton_method(:only_a) { "only a" }
            [a.only_a, b.respond_to?(:only_a)]
            "#,
        );
        // error: no block and no method given
        run_test_error(
            r#"
            obj = Object.new
            obj.define_singleton_method(:foo)
            "#,
        );
        // error: wrong argument type
        run_test_error(
            r#"
            obj = Object.new
            obj.define_singleton_method(:foo, 42)
            "#,
        );
    }

    #[test]
    fn initialize_copy() {
        // initialize_copy with same object returns self
        run_test(
            r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            obj = Foo.new
            obj.send(:initialize_copy, obj).equal?(obj)
            "#,
        );
        // initialize_copy with same class succeeds
        run_test(
            r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_copy, a).equal?(b)
            "#,
        );
        // initialize_copy with different class raises TypeError
        run_test_error(
            r#"
            class Foo; end
            class Bar; end
            a = Foo.new
            b = Bar.new
            a.send(:initialize_copy, b)
            "#,
        );
    }

    #[test]
    fn initialize_clone() {
        // initialize_clone delegates to initialize_copy
        run_test(
            r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_clone, a).equal?(b)
            "#,
        );
        // initialize_clone with different class raises TypeError via initialize_copy
        run_test_error(
            r#"
            class Foo; end
            class Bar; end
            a = Foo.new
            b = Bar.new
            a.send(:initialize_clone, b)
            "#,
        );
        // overridden initialize_clone is called
        run_test(
            r#"
            $called = []
            class Foo
              def initialize_clone(orig)
                $called << :initialize_clone
                super
              end
              def initialize_copy(orig)
                $called << :initialize_copy
                super
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_clone, a)
            $called
            "#,
        );
    }

    #[test]
    fn initialize_dup() {
        // initialize_dup delegates to initialize_copy
        run_test(
            r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_dup, a).equal?(b)
            "#,
        );
        // initialize_dup with different class raises TypeError via initialize_copy
        run_test_error(
            r#"
            class Foo; end
            class Bar; end
            a = Foo.new
            b = Bar.new
            a.send(:initialize_dup, b)
            "#,
        );
        // overridden initialize_dup is called
        run_test(
            r#"
            $called = []
            class Foo
              def initialize_dup(orig)
                $called << :initialize_dup
                super
              end
              def initialize_copy(orig)
                $called << :initialize_copy
                super
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_dup, a)
            $called
            "#,
        );
    }

    #[test]
    fn exit_bang() {
        // exit! is defined and callable (we test via respond_to? since actually
        // calling it would terminate the process immediately)
        run_tests(&["respond_to?(:exit!)", "Process.respond_to?(:exit!)"]);
    }

    #[test]
    fn puts_delegates_to_stdout() {
        // Kernel#puts delegates to $stdout.puts
        run_test_no_result_check(
            r#"
            require "stringio"
            old = $stdout
            $stdout = StringIO.new
            puts "hello"
            result = $stdout.string
            $stdout = old
            result
            "#,
        );
    }

    #[test]
    fn printf_delegates_to_stdout() {
        run_test_no_result_check(
            r#"
            require "stringio"
            old = $stdout
            $stdout = StringIO.new
            printf("%d", 42)
            result = $stdout.string
            $stdout = old
            result
            "#,
        );
    }

    #[test]
    fn format_to_str() {
        run_test_with_prelude(
            "format(MyFmt.new, 42)",
            r#"
            class MyFmt
              def to_str; "num: %d"; end
            end
            "#,
        );
    }

    #[test]
    fn sprintf_result_encoding() {
        // The result keeps the format String's encoding, widening to an
        // argument's when the format encoding is more restrictive.
        run_test_once(
            r##"(a=format('%s'.encode(Encoding::US_ASCII), 'foobar').encoding.name; b=format('%s'.encode(Encoding::UTF_8), 'x').encoding.name; arg=[98,195,188,114].pack("C*").force_encoding(Encoding::UTF_8); c=("foo %s".dup.force_encoding(Encoding::US_ASCII) % arg).encoding.name; [a,b,c])"##,
        );
    }

    #[test]
    fn sprintf_encoding_error_and_debug() {
        // Incompatible non-ASCII encodings raise Encoding::CompatibilityError;
        // a non-String format operand is coerced via #to_str; excess positional
        // args raise ArgumentError under $DEBUG.
        run_test_once(
            r##"[ (begin; format("hello %s".encode("utf-8"), "world".encode("UTF-16LE")); rescue => e; e.class; end), (o=Object.new; def o.to_str; "%d!"; end; format(o, 5)), (old=$DEBUG; $DEBUG=true; r=(begin; format("test", 1); rescue => e; e.class; end); $DEBUG=old; r) ]"##,
        );
    }

    #[test]
    fn sprintf_hash_flag_zero_precision() {
        // `#` on b/B/x/X does nothing for a zero argument with zero precision.
        run_test(
            r##"[sprintf('%#.0b',0), sprintf('%#.0B',0), sprintf('%#.0x',0), sprintf('%#.0X',0), sprintf('%#b',0), sprintf('%#b',5), sprintf('%#x',255)]"##,
        );
    }

    #[test]
    fn sprintf_verbose_too_many_arguments() {
        // With $VERBOSE, excess positional args warn to $stderr.
        run_test_once(
            r##"(require "stringio"; old=$VERBOSE; $VERBOSE=true; s1=StringIO.new; $stderr=s1; format("test",1); w=s1.string; $stderr=STDERR; $VERBOSE=old; w.include?("too many arguments for format string"))"##,
        );
    }

    #[test]
    fn sprintf_coercion() {
        // %d calls to_int (preferred) then to_i as fallback
        run_test(
            r#"
            class HasToInt; def to_int; 42; end; end
            sprintf("%d", HasToInt.new)
            "#,
        );
        run_test(
            r#"
            class HasToI; def to_i; 99; end; end
            sprintf("%d", HasToI.new)
            "#,
        );
        run_test(
            r#"
            class HasBoth; def to_int; 10; end; def to_i; 20; end; end
            sprintf("%d", HasBoth.new)
            "#,
        );
        // %x, %o, %b also call to_int/to_i
        run_test(
            r#"
            class HasToInt; def to_int; 255; end; end
            sprintf("%x", HasToInt.new)
            "#,
        );
        run_test(
            r#"
            class HasToInt; def to_int; 255; end; end
            sprintf("%o", HasToInt.new)
            "#,
        );
        run_test(
            r#"
            class HasToInt; def to_int; 10; end; end
            sprintf("%b", HasToInt.new)
            "#,
        );
        // %f calls to_f
        run_test(
            r#"
            class HasToF; def to_f; 3.14; end; end
            sprintf("%f", HasToF.new)
            "#,
        );
        // %e calls to_f
        run_test(
            r#"
            class HasToF; def to_f; 2.5; end; end
            sprintf("%.1e", HasToF.new)
            "#,
        );
        // %s calls to_s (not to_str)
        run_test(
            r#"
            class HasToS; def to_s; "hello"; end; end
            sprintf("%s", HasToS.new)
            "#,
        );
        // TypeError when no conversion method
        run_tests(&[
            r#"
            begin
              sprintf("%d", Object.new)
            rescue TypeError => e
              e.message
            end
            "#,
            r#"
            begin
              sprintf("%f", Object.new)
            rescue TypeError => e
              e.message
            end
            "#,
        ]);
    }

    #[test]
    fn sprintf_positional_and_named() {
        run_tests(&[
            r#"sprintf("%1$d %2$d %1$d", 10, 20)"#,
            r#"sprintf("%1$s %2$s %1$s", "a", "b")"#,
            r#"sprintf("%2$d", 10, 20)"#,
            r#"sprintf("%1$05d", 42)"#,
            r#"sprintf("%1$x", 255)"#,
            r#"sprintf("%1$o", 8)"#,
            r#"sprintf("%1$f", 3.14)"#,
            r#"sprintf("%{foo}", foo: "hello")"#,
            r#"sprintf("%{foo} %{bar}", foo: 1, bar: 2)"#,
            r#"sprintf("%{foo} %{foo}", foo: "x")"#,
            r#"sprintf("%<foo>d", foo: 42)"#,
            r#"sprintf("%<foo>05d", foo: 42)"#,
            r#"sprintf("%<foo>10d", foo: 42)"#,
            r#"sprintf("%<foo>x", foo: 255)"#,
            r#"sprintf("%<foo>f", foo: 3.14)"#,
            r#"sprintf("%<foo>s", foo: "hello")"#,
            // Positional `*N$` width / `.*N$` precision stars, mixed
            // with a positional value reference.
            r#""%*1$.*2$3$d" % [10, 5, 1]"#,
            r#""%*1$.*2$3$d" % [-10, 5, 1]"#,
            r#""%-*1$.*2$3$d" % [10, 5, 1]"#,
            r#""%-*1$.*2$3$d" % [-10, 5, 1]"#,
            r#""%*1$.*2$3$d" % [10, -5, 1]"#,
            r#""%2$*1$d" % [5, 42]"#,
            r#""%1$*2$d" % [42, 5]"#,
            // Negative `.*` precision is ignored (sequential form).
            r#""%.*s" % [-1, "abc"]"#,
            r#""%10.*d" % [-3, 7]"#,
        ]);
    }

    #[test]
    fn kernel_clone_and_hash() {
        run_tests(&[
            "[1,2,3].clone",
            r#""hello".clone"#,
            "{a: 1}.clone",
            "1.hash.is_a?(Integer)",
            r#""hello".hash.is_a?(Integer)"#,
            ":foo.hash.is_a?(Integer)",
        ]);
    }

    // --- tests for module_functions added in PR #328 ---

    #[test]
    #[allow(non_snake_case)]
    fn kernel_String_fn() {
        run_tests(&[
            r#"String(1)"#,
            r#"String(:foo)"#,
            r#"String("hello")"#,
            r#"String(nil)"#,
            r#"String(3.14)"#,
            // to_str takes precedence over to_s
            r#"
              class C
                def to_str; "str"; end
                def to_s;   "should_not_see"; end
              end
              String(C.new)
            "#,
        ]);
        // A String(...) of an object without to_s should raise
        // TypeError. Use a BasicObject subclass to avoid Object#to_s.
        run_test_error(
            r#"
              class X < BasicObject; end
              String(X.new)
            "#,
        );
    }

    #[test]
    #[allow(non_snake_case)]
    fn kernel_Hash_fn() {
        run_tests(&[
            r#"Hash(nil)"#,
            r#"Hash([])"#,
            r#"Hash({a: 1})"#,
            r#"
              class HLike
                def to_hash; {b: 2}; end
              end
              Hash(HLike.new)
            "#,
        ]);
        run_test_error(r#"Hash(1)"#);
        run_test_error(r#"Hash("str")"#);
    }

    #[test]
    fn kernel_easy_edges_2026_07() {
        // Object#===: identity wins even when == / equal? lie.
        run_test(
            r##"
            k = Class.new { def ==(o); false; end; def equal?(o); false; end }
            a = k.new
            [a === a, a === k.new]
            "##,
        );
        // Kernel#extend rejects non-Modules (and classes).
        run_test_error("Object.new.extend(String)");
        run_test_error("Object.new.extend(42)");
        // lambda(&proc) is refused; lambda(&lambda) passes through.
        run_test_error("lambda(&proc {})");
        run_test("l = lambda { 5 }; lambda(&l).call");
        // Frozen String has no singleton class.
        run_test_error(r##""frozen-str".freeze.singleton_class"##);
        run_test(r##""mutable-str".dup.singleton_class.class.to_s"##);
        // Kernel#method with a #to_str name; conversion errors propagate.
        run_test(
            r##"
            key = Object.new
            def key.to_str = "upcase"
            "abc".method(key).call
            "##,
        );
        run_test_error("[].method(Object.new)");
        // initialize_clone accepts freeze: (returns the receiver).
        run_test(
            r##"
            a = "a"
            a.send(:initialize_clone, "b", freeze: true).equal?(a)
            "##,
        );
        // respond_to_missing? is a Kernel instance method.
        run_test("Object.instance_method(:respond_to_missing?).owner.to_s");
        // chop/chomp exist only under -n; caller_locations/set_trace_func
        // have module-function shape.
        run_test(
            r##"
            [Kernel.private_instance_methods(false).include?(:chop),
             Kernel.private_instance_methods(false).include?(:chomp),
             Kernel.private_instance_methods(false).include?(:caller_locations),
             Kernel.private_instance_methods(false).include?(:set_trace_func),
             Kernel.respond_to?(:caller_locations),
             Kernel.respond_to?(:set_trace_func)]
            "##,
        );
    }

    #[test]
    fn kernel_integer_srand_edges() {
        // Integer(): #to_str wins over #to_i; base demands string-likes;
        // huge Floats convert exactly.
        run_test(
            r##"
            o = Object.new
            def o.to_str = "42"
            def o.to_i = 7
            Integer(o)
            "##,
        );
        run_test_error("Integer(98, 15)");
        run_test("Integer(2.0 ** 100)");
        // srand echoes the previous seed exactly (Bignum included) and
        // coerces via #to_int.
        run_test(
            r##"
            srand(2 ** 79 + 3)
            prev = srand(1)
            o = Object.new
            def o.to_int = 5
            srand(o)
            [prev, srand]
            "##,
        );
        // system(exception: true): Errno::ENOENT for a missing command,
        // RuntimeError for a failing one.
        run_test_error(r##"system("monoruby_no_such_cmd_xyz", exception: true)"##);
        run_test_error(r##"system("false", exception: true)"##);
        // Backtick: nonexistent command raises Errno::ENOENT.
        run_test_error("`monoruby_no_such_cmd_xyz`");
    }

    #[test]
    fn kernel_complex_protocol_edges() {
        run_test_with_prelude(
            r#"
            n1 = UnrealNum.new(1)
            n2 = UnrealNum.new(2)
            c = Complex(n1, n2)
            single = Complex(UnrealNum.new(9))
            [c.class.to_s, c.real, c.imaginary, single.value]
        "#,
            r#"
            class UnrealNum < Numeric
                attr_reader :value
                def initialize(v) = @value = v
                def real? = false
                def *(o) = UnrealNum.new(@value * 10)
                def +(o) = (o.is_a?(UnrealNum) ? @value + o.value : @value)
                def coerce(o) = [UnrealNum.new(o), self]
            end
        "#,
        );
        run_test("c = Complex(1, 2); Complex(c).equal?(c)");
        run_test(r##"[Complex("a", "b", exception: false), Complex("a", 0, exception: false)]"##);
    }

    #[test]
    fn kernel_loop_open_eval_edges() {
        // loop: enumerator form yields no args; StopIteration#result is
        // loop's value.
        run_test(
            r##"
            e = loop
            cnt = 0
            got = nil
            e.each { |*args| got = args; cnt += 1; break if cnt >= 3 }
            enum = Enumerator.new { |y| y << 1; y << 2; :stopped }
            res = loop { enum.next }
            [e.class.to_s, got, cnt, res]
            "##,
        );
        // open: positional-arity check and the #to_open protocol.
        run_test_error(r##"open("/dev/null", "r", 0o666, {flags: 0})"##);
        run_test(
            r##"
            obj = Object.new
            def obj.to_open(*a, **kw) = [a, kw]
            got = nil
            r = open(obj, 1, 2, x: "y") { |v| got = v; :blk }
            [r, got]
            "##,
        );
        // Kernel.eval evaluates with the receiver as self.
        run_test(r##"Kernel.eval("self").to_s"##);
        // eval SyntaxError messages embed file:line.
        run_test_once(
            r##"
            begin
              eval("if true", nil, "speccing.rb", 88)
            rescue SyntaxError => e
              e.message =~ /speccing\.rb:88:/ ? true : false
            end
            "##,
        );
        // singleton_methods stops at the first ordinary class (a module
        // prepended to Module must not leak in).
        run_test_once(
            r##"
            mod_p = Module.new { def mspec_test_prepended_probe; end }
            ::Module.prepend(mod_p)
            m = Module.new { extend self }
            m.singleton_methods
            "##,
        );
    }

    #[test]
    fn kernel_load_wrap() {
        // load(path, true): the file runs inside a fresh anonymous
        // module — constants and top-level defs land there, self is a
        // copy of main extended with it — and nothing leaks to Object
        // or to the calling main.
        run_test(
            r##"
            $probe = []
            path = "/tmp/mrb_load_wrap_t1_#{Process.pid}.rb"
            File.write(path, <<~'RUBY')
              class LoadWrapSpecClass
                $probe << String
              end
              LOAD_WRAP_TEST_CONST = 7
              def load_wrap_test_meth = :meth
              $probe << method(:load_wrap_test_meth).owner
              $probe << self
              $probe << load_wrap_test_meth
            RUBY
            r = load path, true
            wrap_mod = $probe[1]
            top = $probe[2]
            res = [
              r,
              $probe[0] == String,
              wrap_mod.instance_of?(Module), wrap_mod.name,
              Object.const_defined?(:LOAD_WRAP_TEST_CONST),
              Object.const_defined?(:LoadWrapSpecClass),
              wrap_mod.const_defined?(:LOAD_WRAP_TEST_CONST),
              top.to_s, top.equal?(self), top.instance_of?(Object),
              top.method(:to_s).owner == top.singleton_class,
              top.singleton_class.ancestors[1] == wrap_mod,
              $probe[3],
              (begin; send(:load_wrap_test_meth); :polluted; rescue NameError; :clean; end),
            ]
            File.delete(path)
            res
            "##,
        );
        // load(path, mod): the supplied module is the wrap scope; defs
        // become private instance methods on it. A truthy non-Module
        // (String, or a Class — not a T_MODULE) wraps in a fresh
        // anonymous module instead.
        run_test(
            r##"
            $probe = []
            path = "/tmp/mrb_load_wrap_t2_#{Process.pid}.rb"
            File.write(path, <<~'RUBY')
              LOAD_WRAP_TEST_CONST = 7
              def load_wrap_test_meth = :meth
              $probe << method(:load_wrap_test_meth).owner
            RUBY
            mod = Module.new
            load path, mod
            res = [
              $probe[0] == mod,
              mod.const_defined?(:LOAD_WRAP_TEST_CONST),
              mod::LOAD_WRAP_TEST_CONST,
              mod.private_instance_methods.include?(:load_wrap_test_meth),
              Object.new.extend(mod).send(:load_wrap_test_meth),
            ]
            $probe = []
            load path, "truthy"
            res << ($probe[0].instance_of?(Module) && $probe[0].name.nil?)
            $probe = []
            load path, Comparable
            res << ($probe[0] == Comparable)
            $probe = []
            load path, Object
            res << ($probe[0].instance_of?(Module) && $probe[0] != Object)
            File.delete(path)
            res
            "##,
        );
    }

    #[test]
    fn kernel_clone_singleton_class() {
        // clone gives the copy its *own* singleton class carrying the
        // original's singleton methods and extended modules — later
        // singleton defs / extends on either side don't bleed across.
        run_test(
            r##"
            o = Object.new
            def o.foo = 1
            m = Module.new { def bar = 2 }
            o.extend(m)
            c = o.clone
            def c.baz = 3
            n = Module.new { def qux = 4 }
            c.extend(n)
            [
              c.foo, c.bar, c.baz, c.qux,
              o.respond_to?(:baz), o.respond_to?(:qux),
              c.method(:foo).owner == c.singleton_class,
              o.singleton_class.equal?(c.singleton_class),
              c.singleton_class.ancestors.include?(m),
              o.singleton_class.ancestors.include?(n),
            ]
            "##,
        );
        // dup, by contrast, drops the singleton class entirely.
        run_test(
            r##"
            o = Object.new
            def o.foo = 1
            d = o.dup
            [d.respond_to?(:foo), d.class == Object]
            "##,
        );
        // main's to_s/inspect are singleton methods (owner is the
        // singleton class), and survive cloning main.
        run_test(
            r##"
            c = self.clone
            [
              to_s, inspect,
              method(:to_s).owner == singleton_class,
              method(:inspect).owner == singleton_class,
              c.to_s, c.method(:to_s).owner == c.singleton_class,
              c.equal?(self),
            ]
            "##,
        );
    }

    #[test]
    fn kernel_srand_fn() {
        // srand returns the previous seed and seeds the global PRNG.
        // We can't compare PRNG output against CRuby's, so just assert
        // return type and stability of a seed round-trip.
        run_test(
            r#"
              old = srand(42)
              old.is_a?(Integer) && srand(old).is_a?(Integer)
            "#,
        );
    }

    #[test]
    fn kernel_test_fn() {
        run_tests(&[
            // `test(?e, path)` - exist?
            r#"test(?e, "/etc/hosts") == true"#,
            // `test(?f, path)` - regular file
            r#"test(?f, "/etc/hosts") == true"#,
            // `test(?d, path)` - directory
            r#"test(?d, "/etc") == true"#,
            // integer form accepted too
            r#"test(?e.ord, "/etc/hosts") == true"#,
        ]);
    }

    #[test]
    fn kernel_putc_fn() {
        // `putc` returns the argument unchanged. Writes to stdout as a
        // side effect -- the test framework captures that.
        run_tests(&[r#"putc(65)"#, r#"putc("Z")"#]);
    }

    // --- tests for ARGF stub added in PR #328 ---
    //
    // Monoruby's ARGF is a compatibility stub (plain `ARGFClass`) whose
    // internals are not identical to CRuby's C-level ARGF, so we don't
    // try to compare against CRuby's output here -- instead each test
    // raises if the assertion fails, which surfaces as a panic in the
    // Rust test harness.

    #[test]
    fn argf_read_honors_length_and_eof() {
        // The tagged ruby/spec hangs: ARGF#read used to ignore its length
        // argument and read to EOF (unbounded on /dev/zero), and after the
        // ARGV files were consumed, iteration fell back to $stdin (so
        // `read` + `readlines` blocked forever). `ARGF.class.new(*argv)`
        // gives us a fresh, ARGV-independent instance; results verified
        // against CRuby (which supports the same construction).
        run_test_once(
            r#"
            a = ARGF.class.new('/dev/zero')
            [a.read(100) == "\0" * 100, a.read(3).bytesize]
            "#,
        );
        run_test_once(
            r#"
            require 'tmpdir'
            f1 = File.join(Dir.tmpdir, "argf_r1_#{Process.pid}.txt")
            f2 = File.join(Dir.tmpdir, "argf_r2_#{Process.pid}.txt")
            File.write(f1, "AAAA"); File.write(f2, "BBBB")
            begin
              r = []
              a = ARGF.class.new(f1, f2)
              r << a.read(6)           # spans the file boundary
              r << a.read(5)           # bounded by remaining input
              r << a.read(1)           # exhausted -> nil
              r << a.read              # exhausted, no length -> nil
              b = ARGF.class.new(f1, f2)
              r << b.read              # whole concatenation
              r << b.readlines         # exhausted -> [] (used to hang on stdin)
              c = ARGF.class.new(f1)
              buf = +"zz"
              r << [c.read(3, buf), buf]
              r << (ARGF.class.new(f1).read(0))
              r << (begin; ARGF.class.new(f1).read(-1); rescue ArgumentError => e; e.message; end)
              r
            ensure
              File.unlink(f1, f2) rescue nil
            end
            "#,
        );
    }

    #[test]
    fn argv_argf_specials() {
        // `$*` and `$<` read through Globals-backed hooks and are
        // read-only; a singleton `gets` on ARGF intercepts `Kernel#gets`
        // (called twice to also hit the class-version-memoised probe).
        run_test_once(
            r#"
            r = []
            r << $*
            r << $*.equal?(ARGV)
            r << defined?($<)
            r << $<.to_s
            r << $<.equal?(ARGF)
            r << (begin; $* = []; rescue NameError => e; e.message; end)
            r << (begin; $< = nil; rescue NameError => e; e.message; end)
            def ARGF.gets; "stubbed"; end
            r << gets
            r << gets
            r
            "#,
        );
    }

    #[test]
    fn kernel_gets_argv_files() {
        // Real (un-stubbed) `Kernel#gets`: file names pushed onto ARGV
        // are shifted off and read in order, `$.` advances, and end of
        // input reads as nil. Keeps `gets` off stdin, so it cannot hang.
        run_test_once(
            r#"
            require 'tmpdir'
            f = File.join(Dir.tmpdir, "kgets_#{Process.pid}.txt")
            File.write(f, "a\nb\n")
            begin
              ARGV << f
              r = []
              r << gets
              r << $.
              r << gets
              r << gets
              r << $.
              r << ARGV
              r
            ensure
              File.unlink(f) rescue nil
            end
            "#,
        );
    }

    #[test]
    fn argf_basic_shape() {
        run_test_no_result_check(
            r#"
              raise "ARGF should include Enumerable" unless ARGF.is_a?(Enumerable)
              raise "ARGF.class should be a Class"   unless ARGF.class.is_a?(Class)
              raise "ARGF.filename should be '-'"    unless ARGF.filename == '-'
              raise "ARGF.argv should be an Array"   unless ARGF.argv.is_a?(Array)
              # mspec's `argf` helper constructs via ARGF.class.new(*argv)
              dup = ARGF.class.new('a.txt', 'b.txt')
              raise "new(*argv) argv wrong"          unless dup.argv == ['a.txt', 'b.txt']
              raise "new(a).filename wrong"          unless ARGF.class.new('a.txt').filename == 'a.txt'
              :ok
            "#,
        );
    }

    #[test]
    fn argf_enumerable_aliases() {
        run_test_no_result_check(
            r#"
              %i[path file each_line lines eof eof? readlines read to_a].each do |m|
                raise "ARGF missing ##{m}" unless ARGF.respond_to?(m)
              end
              :ok
            "#,
        );
    }

    // --- tests for FatalError class added in PR #328 ---

    #[test]
    fn fatal_error_class_shape() {
        // FatalError must be defined and sit directly under Exception
        // (so a bare `rescue` / `rescue StandardError` cannot see it).
        // CRuby doesn't define a `FatalError` constant, so compare-mode
        // tests would fail; use monoruby-only checks.
        run_test_no_result_check(
            r#"
              raise "FatalError not defined"                  unless defined?(FatalError) == 'constant'
              raise "FatalError must inherit Exception"       unless FatalError.ancestors.include?(Exception)
              raise "FatalError must NOT be a StandardError"  if     FatalError.ancestors.include?(StandardError)
              :ok
            "#,
        );
    }

    #[test]
    fn kernel_eql_and_loop() {
        run_tests(&[
            "1.eql?(1)",
            "1.eql?(1.0)",
            ":foo.eql?(:foo)",
            ":foo.eql?(:bar)",
            r#"
            x = 0
            loop do
              x += 1
              raise StopIteration if x == 5
            end
            x
            "#,
        ]);
    }

    #[test]
    fn kernel_caller() {
        run_test(
            r#"
            def foo
              caller
            end
            foo.is_a?(Array)
            "#,
        );
    }

    #[test]
    fn kernel_proc_lambda() {
        run_tests(&[
            "proc { 1 }.call",
            "lambda { 1 }.call",
            "proc { |x| x }.call(42)",
            "lambda { |x| x }.call(42)",
        ]);
    }

    /// eval lexes a non-UTF-8 source in the string's own encoding
    /// (via an injected magic comment), with line numbers unchanged.
    #[test]
    fn eval_non_utf8_source() {
        run_tests(&[
            // Windows-31J source parses; the literal carries the encoding
            // (note: a 'shift_jis'-tagged source is upgraded to
            // Windows-31J by CRuby's parser — that alias rule is a
            // separate, pre-existing nuance, so pin the canonical name)
            r##"
            src = "'\x87]'".dup.force_encoding('Windows-31J')
            [eval(src).encoding.to_s, eval(src).bytesize]
            "##,
            // BINARY source with a high byte
            r##"
            s = eval("'\xE3'".b)
            [s.encoding.to_s, s.bytes]
            "##,
            // line numbers are unshifted by the injection
            r##"
            src = "__LINE__".dup.force_encoding('Windows-31J')
            [eval(src), eval("\n__LINE__".dup.force_encoding('Windows-31J')), eval("__LINE__", nil, "f", 7)]
            "##,
            // an explicit magic comment in the eval string wins untouched
            r##"
            eval("# encoding: us-ascii\n'x'.encoding.to_s")
            "##,
            // binding.eval takes the same path
            r##"
            binding.eval("'\xE3'".b).encoding.to_s
            "##,
        ]);
    }

    /// A symbol literal in a non-UTF-8 eval source keeps the source's
    /// bytes, tagged with its encoding, in every position a static
    /// symbol can take (#1850).
    #[test]
    fn eval_non_utf8_symbol() {
        run_tests(&[
            r##"
            s = eval(":\x87]".dup.force_encoding('Windows-31J'))
            [s.encoding.to_s, s.to_s.bytes, s == eval(":\x87]".dup.force_encoding('Windows-31J'))]
            "##,
            r##"
            h = eval("{\x87]: 1}".dup.force_encoding('Windows-31J'))
            k = h.keys[0]
            [k.encoding.to_s, k.to_s.bytes, h.inspect.bytes]
            "##,
            // a constant array / hash of literals
            r##"
            a = eval("[:\x87], :a]".dup.force_encoding('Windows-31J'))
            h = eval("{\x87]: :\x87], b: 2}".dup.force_encoding('Windows-31J'))
            [a.map { [_1.encoding.to_s, _1.to_s.bytes] }, h.to_a.flatten.map(&:to_s).map(&:bytes)]
            "##,
            // keyword arguments
            r##"
            def kw_1850(**k) = k
            k = eval("kw_1850(\x87]: 1, a: 2)".dup.force_encoding('Windows-31J'))
            [k.keys.map { [_1.encoding.to_s, _1.to_s.bytes] }, k.values]
            "##,
            // a hash pattern
            r##"
            eval("case {\x87]: 5}\nin {\x87]: v} then v\nend".dup.force_encoding('Windows-31J'))
            "##,
            // a method returning a constant symbol
            r##"
            eval("def ret_1850 = :\x87]".dup.force_encoding('Windows-31J'))
            r = ret_1850
            [r.encoding.to_s, r.to_s.bytes]
            "##,
            // BINARY source
            r##"
            s = eval(":\xE3".b)
            [s.encoding.to_s, s.to_s.bytes]
            "##,
            // a UTF-8-valid non-ASCII name in a Windows-31J source
            r##"
            s = eval(":\x83A".dup.force_encoding('Windows-31J'))
            [s.encoding.to_s, s.to_s.bytes]
            "##,
            // undef of such a name
            r##"
            class C1850; end
            C1850.define_method(eval(":\x87]".dup.force_encoding('Windows-31J'))) { 1 }
            C1850.define_method(:keep) { 2 }
            eval("class C1850; undef \x87]; end".dup.force_encoding('Windows-31J'))
            C1850.instance_methods(false)
            "##,
            // an empty keyword name
            r##"
            def kw2_1850(**k) = k
            kw2_1850("": 1).keys
            "##,
            // a US-ASCII source: a non-ASCII symbol or string is
            // ASCII-8BIT, a plain one US-ASCII
            r##"
            src = ":\"\\xff\"".encode('US-ASCII')
            [eval(src).encoding.to_s, eval(":abc".encode('US-ASCII')).encoding.to_s,
             eval("'abc'".encode('US-ASCII')).encoding.to_s,
             eval("\"\\xff\"".encode('US-ASCII')).encoding.to_s]
            "##,
            // ruby/spec core/hash/inspect_spec.rb: the inspect of such a
            // hash evals back to it under that default_external
            r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::Windows_31J
            src = "{\x87]: 1}".dup.force_encoding('sjis')
            r = [eval(src).inspect == src, eval(src).inspect.encoding.to_s]
            Encoding.default_external = o
            r
            "##,
        ]);
    }

    /// `#inspect` under a non-UTF-8 multibyte result encoding copies a
    /// String's or Symbol's printable multibyte characters as they are
    /// when the object is of that very encoding (#1850).
    #[test]
    fn inspect_in_native_multibyte_result_encoding() {
        run_tests(&[
            r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::Windows_31J
            j = ->(s) { s.dup.force_encoding('Windows-31J') }
            syms = ["\x87]", "\x87] x", "\x87]?", "@\x87]", "\x87]=", "A\x87]", "\xB1",
                    "\x87]\x87", "#\x87]"].map { j[_1].to_sym rescue j[_1] }
            r = syms.map do |s|
              [s.inspect.bytes, s.inspect.encoding.to_s,
               ({s => 1}.inspect.bytes rescue $!.class), [s].inspect.bytes]
            end
            r << [j["\x87] x\t\xB1\x87"].inspect.bytes, j["\x87]"].inspect.encoding.to_s]
            # another encoding is escaped as before
            r << ["\xA4\xA2".dup.force_encoding('EUC-JP').inspect.bytes, :a.inspect.encoding.to_s]
            Encoding.default_external = o
            r
            "##,
            r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::EUC_JP
            e = "\xA4\xA2".dup.force_encoding('EUC-JP')
            r = [e.inspect.bytes, e.to_sym.inspect.bytes, {e.to_sym => e}.inspect.bytes,
                 [e, e.to_sym].inspect.bytes, {e => 1}.inspect.bytes]
            Encoding.default_external = o
            r
            "##,
        ]);
    }

    /// Under a single-byte result encoding with a printable table of its
    /// own, `#inspect` copies the high bytes that encoding prints and
    /// escapes the rest — 0x85 (NEXT LINE) included, though a symbol
    /// name keeps it bare (#1874).
    #[test]
    fn inspect_in_single_byte_result_encoding() {
        run_tests(&[
            r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::ISO_8859_1
            s = "caf\xE9".dup.force_encoding('ISO-8859-1')
            c = "a\x80".dup.force_encoding('ISO-8859-1')
            r = [s.inspect.bytes, s.to_sym.inspect.bytes, {s.to_sym => 1}.inspect.bytes,
                 [s, s.to_sym].inspect.bytes, c.inspect.bytes, c.to_sym.inspect.bytes,
                 {c.to_sym => 1}.inspect.bytes, s.inspect.encoding.to_s]
            Encoding.default_external = o
            r
            "##,
            r##"
            o = Encoding.default_external
            r = %w[Windows-1252 KOI8-R Windows-1256 TIS-620 IBM437].map do |e|
              Encoding.default_external = Encoding.find(e)
              (0x80..0xff).select { |b| b.chr.force_encoding(e).inspect.bytesize == 3 }
            end
            Encoding.default_external = Encoding::KOI8_R
            k = "a\x85".dup.force_encoding('KOI8-R')
            r << [k.inspect.bytes, k.to_sym.inspect.bytes]
            Encoding.default_external = o
            r
            "##,
        ]);
    }

    /// Identifiers of a non-UTF-8 source are interned under the source
    /// encoding, valid UTF-8 or not, in every position a name takes
    /// (#1873).
    #[test]
    fn eval_non_utf8_identifiers() {
        run_tests(&[
            // ruby/spec core/kernel/eval_spec.rb: a BINARY source
            r##"
            Object.send(:remove_const, :EvalSpecs1873) if defined?(EvalSpecs1873)
            code = "class EvalSpecs1873\n  V\xCF\x80x = 'frozen'\n  def m\xCF\x80; 1; end\n  @\xCF\x80 = 1\nend\n".b
            eval(code)
            [EvalSpecs1873.constants(false), EvalSpecs1873.instance_methods(false),
             EvalSpecs1873.instance_variables].flatten.map { [_1.encoding.to_s, _1.to_s.bytes] }
            "##,
            // (in a method, so that `local_variables` sees only the eval's)
            r##"
            def run_1873(code) = eval(code)
            code = "def m1873\x87]; 1; end; x\x87] = 2; [:m1873\x87], local_variables, m1873\x87]]".dup.force_encoding('Windows-31J')
            run_1873(code).flatten.map { _1.is_a?(Symbol) ? [_1.encoding.to_s, _1.to_s.bytes] : _1 }
            "##,
            // parameters, attributes, setters, op-assigns, class
            // variables, globals, singleton methods, keyword calls
            r##"
            src = <<~'R'
              class K1873\x87]
                attr_accessor :a\x87]
                def k\x87](y\x87] = 3, *r\x87], x\x87]:, &b\x87]) = [x\x87], y\x87]]
                def self.c\x87] = 7
                @@v\x87] = 1
                def cv = @@v\x87]
                def call_kw = k\x87](x\x87]: 5)
                def setter; self.a\x87] = 9; self.a\x87] += 1; a\x87]; end
              end
              $g1873\x87] = 4
              o = K1873\x87].new
              r = [o.call_kw, K1873\x87].c\x87], o.cv, o.setter, $g1873\x87]]
              r << K1873\x87].instance_method(:k\x87]).parameters.flatten
              r << K1873\x87].instance_methods(false).sort
              r << [1].map { |e\x87]| binding.local_variables }.flatten
              r << (def z1873\x87]; end)
              r << K1873\x87].class_variables
              r << global_variables.select { _1.to_s.start_with?("$g1873") }
              begin; u\x87]; rescue NameError => e; r << e.name; end
              r
            R
            src = src.gsub('\x87]', "\x87]".b).force_encoding('Windows-31J')
            def run2_1873(code) = eval(code)
            run2_1873(src).map do |x|
              Array(x).map { _1.is_a?(Symbol) ? [_1.encoding.to_s, _1.to_s.bytes] : _1 }
            end
            "##,
        ]);
    }

    /// The seeded global PRNG draws exactly like CRuby for every
    /// Kernel#rand shape (integer / Bignum / ranges / floats).
    #[test]
    fn kernel_rand_exact_streams() {
        run_tests(&[
            "srand(42); [rand, rand(100), rand(2**80), rand(5..10), rand(5...10)]",
            "srand(42); [rand(1.0..2.0), rand(1.0...2.0), rand(0), rand(-7)]",
            "srand(2**100 + 7); [rand(1000), rand]",
            "srand(9); r1 = srand(11); [r1, rand(50)]",
            "srand(3); Random.rand(50)",
            "srand(3); Random.bytes(5).bytes",
            "srand(3); Random.rand(2.5)",
            // two-word (u64) limited draw
            "srand(5); [rand(2**40), rand((2**35)..(2**36))]",
            // generic endpoints: the span comes from end - start and the
            // result round-trips through the endpoint's own #+
            "srand(8); r = rand(Time.at(100)..Time.at(200)); [r.class.to_s, (100..200).include?(r.to_i)]",
            // float-span generic endpoints
            r##"
            srand(8)
            c = Class.new do
              attr_reader :v
              def initialize(v) = @v = v
              def -(o) = @v - o.v
              def +(f) = @v + f
              def <=>(o) = @v <=> o.v
            end
            [rand(c.new(1.0)..c.new(2.0)).class.to_s]
            "##,
            // empty ranges give nil; float/zero shapes
            "[rand(5..1), rand(2.0..1.0), rand(3.0...3.0), rand(2.0..2.0)]",
            "srand(2); [rand(0), rand(-7.9.to_i), rand(1..1)]",
        ]);
        // the entropy-seeded path (srand with no argument) — value is
        // nondeterministic, so only exercise it
        run_test_no_result_check("srand; [rand, rand(10)].class");
        run_test_no_result_check("Random.srand; Random.rand(10).class");
    }

    /// A re-raised Errno exception keeps its binary raw message.
    #[test]
    fn reraise_binary_errno_message() {
        run_test(
            r##"
            begin
              begin
                File.stat("/missing\xE3E4".b)
              rescue SystemCallError => e
                raise e
              end
            rescue SystemCallError => e2
              [e2.message.encoding.to_s, e2.message.include?("/missing\xE3E4".b)]
            end
            "##,
        );
    }

    #[test]
    fn kernel_raise_argument_matrix() {
        // The shared rb_make_exception surface: String-with-extra-arg
        // TypeError, custom backtraces (Array / single String / nil /
        // invalid), message override through #exception, duck-typed
        // #exception results, and StopIteration.
        run_test_once(
            r##"
            def t; yield; rescue Exception => e; [e.class.to_s, e.message[0, 60]]; end
            r = []
            r << t { raise "s1", "s2" }
            r << (begin; raise RuntimeError, "m", ["a.rb:1"]; rescue => e; e.backtrace; end)
            r << (begin; raise RuntimeError, "m", "single.rb:2"; rescue => e; e.backtrace; end)
            r << (begin; raise RuntimeError, "m", nil; rescue => e; e.backtrace.class.to_s; end)
            r << t { raise RuntimeError, "m", [123] }[0]
            e0 = RuntimeError.new("orig")
            r << (begin; raise e0, "newmsg", ["b.rb:2"]; rescue => e; [e.message, e.backtrace, e.equal?(e0)]; end)
            o = Object.new
            def o.exception(*a); StandardError.new(a.inspect); end
            r << t { raise o, "foo" }
            b = Object.new
            def b.exception(*a); "notex"; end
            r << t { raise b }
            r << t { raise 123 }
            r << t { raise StopIteration }[0]
            r << t { raise StopIteration, "m" }
            r
            "##,
        );
    }

    #[test]
    fn kernel_raise_cause_matrix() {
        run_test_once(
            r##"
            def t; yield; rescue Exception => e; [e.class.to_s, (e.cause && e.cause.class.to_s)]; end
            r = []
            r << t { raise "a", cause: TypeError.new("c") }
            r << t { begin; raise "x"; rescue; raise "y", cause: nil; end }
            r << t { raise "a", cause: 123 }[0]
            e1 = RuntimeError.new("s")
            r << t { raise e1, cause: e1 }
            a = RuntimeError.new("a"); b = RuntimeError.new("b")
            r << (begin; begin; raise a, cause: b; rescue; end; begin; raise b, cause: a; rescue => e; e.class.to_s; end; end)
            r
            "##,
        );
    }

    #[test]
    fn kernel_raise_class() {
        run_test_error("raise ArgumentError");
        run_test_error(r#"raise TypeError, "custom""#);
    }

    /// `raise(cause:)` with no positional args ⇒ ArgumentError,
    /// `raise(obj)` where `obj.exception` returns an Exception ⇒
    /// raise that, and `obj.exception` returning a non-Exception ⇒
    /// `TypeError "exception object expected"`.
    #[test]
    fn kernel_raise_cause_and_duck() {
        run_test(
            r##"
            results = []
            # cause: only ⇒ ArgumentError "only cause is given with no arguments"
            begin
              raise(cause: nil)
            rescue ArgumentError => e
              results << [e.class.name, e.message]
            end
            # obj.exception(msg) returning an Exception
            obj = Object.new
            def obj.exception(msg); StandardError.new(msg); end
            begin
              raise obj, "hi"
            rescue => e
              results << [e.class.name, e.message]
            end
            # obj.exception returning non-Exception ⇒ TypeError "exception object expected"
            bad = Object.new
            def bad.exception; Array; end
            begin
              raise bad
            rescue TypeError => e
              results << [e.class.name, e.message]
            end
            # Plain object with no #exception ⇒ TypeError "exception class/object expected"
            begin
              raise 42
            rescue TypeError => e
              results << [e.class.name, e.message]
            end
            results
            "##,
        );
        // `fail` aliases `raise` — the cause-only path applies too.
        run_test_error(r#"fail(cause: nil)"#);
        // Bare `raise` with no current exception ⇒ RuntimeError
        // (the `$!`-reraise fallthrough).
        run_test_error(r#"raise"#);
    }

    #[test]
    fn kernel_format_error() {
        run_test_error("sprintf()");
    }

    // --- tests for Kernel#catch / Kernel#throw added in PR #440 ---

    #[test]
    fn kernel_catch() {
        run_tests(&[
            // Matching tag → catch returns the throw value.
            "catch(:done) { throw :done, 42 }",
            // No throw → catch returns the block's value.
            "catch(:done) { 99 }",
            // throw with no value defaults to nil.
            "catch(:done) { throw :done }.inspect",
            // The block receives the tag as its argument.
            "catch(:t) { |x| x }",
            // catch with no argument allocates a fresh Object as the tag and
            // yields it; throwing that exact object lets catch return the value.
            "catch { |t| throw t, :ok }",
        ]);
    }

    #[test]
    fn kernel_throw_across_method() {
        // throw unwinds across method boundaries up to the matching catch.
        run_test(
            r#"
            def emit(tag); throw tag, :from_emit; end
            catch(:x) { emit(:x) }
            "#,
        );
    }

    #[test]
    fn kernel_catch_2() {
        run_tests(&[
            // `ensure` runs on the throw path; `rescue` does NOT intercept it.
            r#"
            log = []
            result = catch(:done) do
              begin
                throw :done, 42
              rescue => e
                log << "rescued: #{e.class}"
              ensure
                log << "ensure"
              end
            end
            [result, log]
            "#,
            // Inner catch's tag does not match → the throw skips it and is
            // intercepted by the outer catch.
            r#"
            catch(:outer) do
              catch(:inner) do
                throw :outer, "to_outer"
              end
              "inner_returned"
            end
            "#,
            // Same symbolic tag at both levels → the innermost matching catch
            // wins; the outer catch then completes normally with the value of
            // the expression that follows it.
            r#"
            catch(:t) do
              catch(:t) { throw :t, "innermost" }
              "outer_after_inner"
            end
            "#,
        ]);
    }

    #[test]
    fn kernel_uncaught_throw() {
        // Throwing a tag with no matching catch raises an error.
        run_test_error("throw :nope");
    }

    #[test]
    fn kernel_inspect_ivars_and_hook() {
        // Comma-separated ivars; the `instance_variables_to_inspect`
        // hook selects (Array) / shows-all (nil); addresses normalized.
        // Classic `def...end` only (the ruruby parser used by `bin/test`
        // has no endless-method support).
        run_test(
            r#"
            o = Object.new
            o.instance_eval { @host="h"; @user="u"; @password="p" }
            a = o.inspect.sub(/0x[0-9a-f]+/, '0xX')
            o2 = Object.new
            o2.instance_eval { @host="h"; @user="u"; @password="p" }
            o2.singleton_class.class_eval do
              def instance_variables_to_inspect; [:@host, :@user, :@nope]; end
              private :instance_variables_to_inspect
            end
            b = o2.inspect.sub(/0x[0-9a-f]+/, '0xX')
            o3 = Object.new
            o3.instance_eval { @a=1 }
            o3.singleton_class.class_eval do
              def instance_variables_to_inspect; []; end
              private :instance_variables_to_inspect
            end
            c = o3.inspect.sub(/0x[0-9a-f]+/, '0xX')
            o4 = Object.new
            o4.instance_eval { @x=1; @y=2 }
            o4.singleton_class.class_eval do
              def instance_variables_to_inspect; nil; end
              private :instance_variables_to_inspect
            end
            d = o4.inspect.sub(/0x[0-9a-f]+/, '0xX')
            [a, b, c, d]
            "#,
        );
    }

    #[test]
    fn kernel_inspect_hook_type_error() {
        run_test_error(
            r#"
            o = Object.new
            o.instance_eval { @a=1 }
            o.singleton_class.class_eval do
              def instance_variables_to_inspect; {}; end
              private :instance_variables_to_inspect
            end
            o.inspect
            "#,
        );
    }

    #[test]
    fn objectspace_define_finalizer() {
        // Returns `[0, callable]`; `[0]` is comparable across runtimes.
        run_test(r#"ObjectSpace.define_finalizer(Object.new, ->(id){ id })[0]"#);
        run_test(r#"ObjectSpace.define_finalizer(Object.new){ |id| id }[0]"#);
        // A bound method is an acceptable callable.
        run_test(
            r#"
            h = Object.new
            def h.finalize(id); end
            ObjectSpace.define_finalizer(Object.new, h.method(:finalize))[0]
            "#,
        );
        // undefine_finalizer returns its argument.
        run_test(r#"o = Object.new; ObjectSpace.undefine_finalizer(o).equal?(o)"#);
    }

    #[test]
    fn objectspace_define_finalizer_errors() {
        // callable must respond to #call
        run_test_error(r#"ObjectSpace.define_finalizer(Object.new, Object.new)"#);
        // finalizer cannot be attached to a non-reference (immediate)
        run_test_error(r#"ObjectSpace.define_finalizer(:sym){ 1 }"#);
        // undefine on a frozen object raises FrozenError
        run_test_error(r#"o = Object.new; o.freeze; ObjectSpace.undefine_finalizer(o)"#);
    }

    #[test]
    fn kernel_local_variables() {
        // Method-wrapped so the test harness's own locals don't leak in.
        run_test(r#"def m; a = 1; b = 2; local_variables.sort; end; m"#);
        run_test(r#"def m(x, y); z = 3; local_variables.sort; end; m(1, 2)"#);
        run_test(r#"def m; local_variables; end; m"#);
        run_test(r#"def m; [1].each { |i| j = i * 2; return local_variables.sort }; end; m"#);
        // Anonymous / reserved parameter slots and the hidden `for`-loop
        // index must not appear.
        run_test(r#"def m(*args, **kw, &blk); local_variables.sort; end; m(1)"#);
        run_test(r#"def m; for a, *b in [[1, 2, 3]]; end; local_variables.sort; end; m"#);
        // `Binding#local_variables` shares the same filtering.
        run_test(r#"def m; a = 1; b = 2; binding.local_variables.sort; end; m"#);
        // The implicit `it` block parameter and numbered parameters
        // (`_1`..`_9`) are not reported as local variables...
        run_test(r#"def m; [1].map { it; local_variables }; end; m"#);
        run_test(r#"def m; [[1, 2]].map { _1 + _2; local_variables }; end; m"#);
        run_test(r#"def m; [1].map { it; binding.local_variables }; end; m"#);
        // ...but an explicit `it` local, or an explicit `|it|` block
        // parameter, still is.
        run_test(r#"def m; it = 5; local_variables; end; m"#);
        run_test(r#"def m; [1].map { |it| j = it; local_variables.sort }; end; m"#);
    }

    #[test]
    fn kernel_at_exit() {
        // `at_exit` returns the registered Proc.
        run_test(r#"at_exit { }.is_a?(Proc)"#);
        run_test(r#"at_exit { }.lambda?"#);
        // `at_exit` without a block raises ArgumentError.
        run_test_error(r#"at_exit"#);
    }

    #[test]
    fn dup_clone_copy_hooks() {
        // Default-hook classes copy correctly (the fast path that skips
        // the no-op `initialize_copy`/`dup`/`clone` dispatch).
        run_test(r#"s = +"abc"; t = s.dup; t << "d"; [s, t]"#);
        run_test(r#"["x".freeze.dup.frozen?, "x".freeze.clone.frozen?]"#);
        // A class with custom copy hooks still has them invoked.
        run_test(
            r#"class CH
                 attr_accessor :tag
                 def initialize_dup(o); super; @tag = :dup; end
                 def initialize_clone(o, **); super; @tag = :clone; end
               end
               c = CH.new
               [c.dup.tag, c.clone.tag]"#,
        );
        // A custom `initialize_copy` (reached via both dup and clone) runs.
        run_test(
            r#"class CC
                 attr_accessor :n
                 def initialize_copy(o); super; @n = (o.n || 0) + 1; end
               end
               c = CC.new; c.n = 10
               [c.dup.n, c.clone.n]"#,
        );
        // Array's builtin `initialize_copy` (alias of replace) keeps dup a
        // shallow, independent copy.
        run_test(r#"a = [1, 2, 3]; b = a.dup; b << 4; [a, b]"#);
    }

    #[test]
    fn raise_keyword_separation_and_message_forms() {
        run_tests(&[
            // A Hash message constructs through the class, both as a
            // positional hash and as folded-back leftover keywords
            // (CRuby extracts only `cause:` from genuine keywords).
            r#"de = Class.new(StandardError) { attr_reader :data; def initialize(d); @data = d; end }
               begin; raise(de, {data: 42}); rescue Exception => e; [e.class.equal?(de), e.data]; end"#,
            r#"de = Class.new(StandardError) { attr_reader :data; def initialize(d); @data = d; end }
               begin; raise(de, data: 42); rescue Exception => e; [e.class.equal?(de), e.data]; end"#,
            // A positional `{cause: ...}` hash is a message argument —
            // and a String followed by a message is a TypeError.
            r#"begin; raise("message", {cause: RuntimeError.new}); rescue TypeError => e; e.message; end"#,
            // Only an exception class: zero-arg construction, message
            // defaults to the class name even when the subclass
            // initialize never calls super.
            r#"k = Class.new(Exception) { def initialize; end }
               begin; raise(k); rescue Exception => e; e.message == k.to_s; end"#,
            // Genuine `cause:` keyword still works, alone it is an
            // ArgumentError.
            r#"begin; raise("m", cause: RuntimeError.new("c")); rescue => e; [e.message, e.cause.message]; end"#,
            r#"begin; raise(cause: RuntimeError.new); rescue ArgumentError => e; e.message; end"#,
        ]);
    }

    #[test]
    fn raise_reraise_backtrace_and_cause_cycle() {
        run_tests(&[
            // `set_backtrace(nil)` + re-raise captures a fresh
            // backtrace at the new raise site.
            r#"begin; raise "x"; rescue => e; end
               e.set_backtrace(nil)
               begin; raise e; rescue => r; end
               [r.equal?(e), r.backtrace.class.to_s, r.backtrace.empty?]"#,
            // Re-raising an exception that already sits in `$!`'s cause
            // chain must not chain implicitly (no cycle).
            r#"
            out = []
            e1 = nil
            begin
              begin
                raise "Error 1"
              rescue => e1
                begin
                  raise "Error 2"
                rescue => e2
                  out << e1.cause.nil? << (e2.cause == e1)
                  raise e1
                end
              end
            rescue => e
              out << e.equal?(e1) << e.cause.nil?
            end
            out"#,
        ]);
    }

    #[test]
    fn backtrace_location_labels() {
        run_tests(&[
            // Block nesting depth in singleton and instance methods.
            r#"module BTL1
                 def self.m; 1.times { 1.times { return caller_locations(0)[0..0].map(&:label) } }; end
                 def inst; 1.times { 1.times { 1.times { return caller_locations(0)[0..0].map(&:label) } } }; end
               end
               [BTL1.m, Object.new.extend(BTL1).inst]"#,
            // Class / module / singleton-class body labels (and their
            // base_label passthrough).
            r#"module BTL2; L = caller_locations(0)[0]; end
               class BTL3; L = caller_locations(0)[0]; end
               class BTL4; class << self; L = caller_locations(0)[0]; end; end
               [BTL2::L.label, BTL2::L.base_label, BTL3::L.label, BTL4.singleton_class::L.label]"#,
            // base_label strips both the block prefix and the owner
            // qualifier.
            r#"module BTL5; def self.b; 1.times { return caller_locations(0) }; end; end
               l = BTL5.b[0]; [l.label, l.base_label]"#,
            // Proc#call frames are invisible; the enclosing method shows.
            r#"btl_l = -> { caller_locations(1, 1).map(&:label) }
               def btl_m(l) = l.call
               btl_m(btl_l)"#,
            // module_function: the label follows the dispatching owner.
            r#"module BTL6
                 module_function def f = caller_locations(0)[0].label
               end
               BTL6.f"#,
            // eval frames are transparent (label matches the caller).
            r#"this = caller_locations(0)[0].label
               [eval("caller_locations(0)[0].label") == this, binding.eval("caller_locations(0)[0].label") == this]"#,
        ]);
    }

    /// An exception's backtrace labels a `module_function` method by the
    /// copy that ran (#1881): `M.f` called on the module, `M#f` from an
    /// instance, blocks and builtin module functions (`Math.sqrt`) alike.
    #[test]
    fn backtrace_labels_module_function_copies() {
        run_test_once(
            r#"
            module BTMF
              module_function
              def f = raise("x")
              def g = [1].each { raise "y" }
              def w = BTMF2.k
            end
            module BTMF2; def self.k = raise("z"); end
            class BTMFC; include BTMF; def t = f; def u = g; end
            [-> { BTMF.f }, -> { BTMFC.new.t }, -> { BTMF.g }, -> { BTMFC.new.u }, -> { BTMF.w },
             -> { Math.sqrt(-1) }].map do |l|
              l.call
            rescue => e
              [e.backtrace[0].sub(/^.*:in /, ""), e.backtrace_locations.map(&:label).grep(/BTMF|Math/)]
            end
            "#,
        );
    }

    #[test]
    fn backtrace_location_paths() {
        run_tests(&[
            // eval with a claimed filename: path is the claim,
            // absolute_path is nil.
            r#"l = eval("caller_locations(0)[0]", nil, "foo.rb"); [l.path, l.absolute_path]"#,
            // caller_locations accepts Range arguments (Array#[] edge
            // semantics: exactly-consumed start yields [], beyond nil).
            r#"def btlp_deep; caller_locations(0..0).size; end
               [btlp_deep, caller_locations(10_000, 5), caller_locations(10_000..10_002)]"#,
        ]);
    }

    #[test]
    fn backtrace_location_files() {
        // File-backed behaviors: `<top (required)>` labels, path kept
        // as given (symlinks unresolved) with a canonical
        // absolute_path that survives chdir/removal, and
        // require_relative resolving from the real directory after a
        // chdir.
        run_test_once(
            r##"
            require 'tmpdir'
            dir = Dir.mktmpdir
            r = []
            begin
              real = File.join(dir, "btl_real.rb")
              File.write(real, "BTL_TOP = caller_locations(0)[0]
BTL_BLK = 1.times { break caller_locations(0)[0].label }
")
              link = File.join(dir, "btl_link.rb")
              File.symlink(real, link)
              load link
              r << BTL_TOP.label << BTL_BLK
              r << (BTL_TOP.path == link) << (BTL_TOP.absolute_path == File.realpath(real))
              File.delete(link)
              r << (BTL_TOP.absolute_path == File.realpath(real))
              sub = File.join(dir, "sub"); Dir.mkdir(sub)
              File.write(File.join(sub, "btl_sib.rb"), "BTL_SIB = 1
")
              File.write(File.join(sub, "btl_chdir.rb"), "Dir.chdir('/')
require_relative 'btl_sib'
BTL_ABS = caller_locations(0)[0].absolute_path
")
              cwd = Dir.pwd
              load File.join(sub, "btl_chdir.rb")
              Dir.chdir(cwd)
              r << BTL_SIB << (BTL_ABS == File.realpath(File.join(sub, "btl_chdir.rb")))
            ensure
              require 'fileutils'
              FileUtils.remove_entry(dir)
            end
            r
            "##,
        );
    }

    /// A polymorphic `is_a?` / `kind_of?` site whose admitted classes
    /// answer differently: under the membership guard the answer becomes
    /// a class test (`ClassInToBool`) instead of the builtin call, both
    /// feeding a branch and used as a value; a post-warmup `include`
    /// flips one class's answer through the class version — a fold the
    /// salvage must not re-stamp (`crate::ancestry`). Single-run: the
    /// `include`s persist across runs.
    #[test]
    fn polymorphic_is_a_non_uniform() {
        run_test_once(
            r#"
            module Tag; end
            class TA; end
            class TB < TA; end
            vals = [1, "s", [1], nil, :sym, TA.new, TB.new, 2.5]
            def br(x) = x.is_a?(String) ? 1 : 2
            def val(x) = x.kind_of?(Integer)
            def sub(x) = x.is_a?(TA) ? x.class.name : "no"
            def tag(x) = x.is_a?(Tag)
            def unless_br(x) = (x.is_a?(Array) || x.is_a?(Symbol)) ? 0 : 1
            res = []
            acc = 0
            400.times do |i|
              x = vals[i % 8]
              acc += br(x)
              acc += 10 if val(x)
              acc += 100 if tag(x)
              acc += unless_br(x)
              res << sub(x) if i < 8
            end
            res << acc
            class TA; include Tag; end
            String.include(Tag)
            res << vals.map { |v| tag(v) }
            res << vals.map { |v| br(v) } << vals.map { |v| val(v) }
            res
            "#,
        );
    }

    /// Same for `instance_of?`: the real class decides, so a subclass
    /// answers `false` where `is_a?` answered `true`.
    #[test]
    fn polymorphic_instance_of_non_uniform() {
        run_test(
            r#"
            class IA; end
            class IB < IA; end
            class IC; end
            vals = [IA.new, IB.new, "s", IC.new, nil, 7]
            def f(x) = x.instance_of?(IA) ? :a : :other
            def g(x) = x.instance_of?(String)
            res = []
            acc = 0
            300.times do |i|
              x = vals[i % 6]
              acc += 1 if f(x) == :a
              acc += 10 if g(x)
              res << f(x) if i < 6
            end
            res << acc
            res << vals.map { |v| g(v) }
            res
            "#,
        );
    }

    /// Same for `respond_to?`: a method defined on some admitted classes,
    /// a private one (false without `include_all`), a
    /// `respond_to_missing?` override returning a literal, and a
    /// post-warmup `def` that adds the method to another class (a
    /// resolution the fold recorded, so the salvage refuses). Single-run:
    /// the `def` persists across runs.
    #[test]
    fn polymorphic_respond_to_non_uniform() {
        run_test_once(
            r#"
            class RA; def evaluate = 1; end
            class RB; private def evaluate = 2; end
            class RC; def respond_to_missing?(n, p = false) = true; end
            class RD; end
            vals = ["s", RA.new, nil, RB.new, RC.new, RD.new, 3]
            def ev(x) = x.respond_to?(:evaluate) ? 1 : 0
            def ev_all(x) = x.respond_to?(:evaluate, true)
            def sz(x) = x.respond_to?(:size)
            res = []
            acc = 0
            350.times do |i|
              x = vals[i % 7]
              acc += ev(x)
              acc += 10 if ev_all(x)
              acc += 100 if sz(x)
            end
            res << acc
            class RD; def evaluate = 4; end
            res << vals.map { |v| ev(v) } << vals.map { |v| ev_all(v) } << vals.map { |v| sz(v) }
            res
            "#,
        );
    }

    /// The branch on a class predicate narrows the receiver on both sides:
    /// the code under it runs on the narrowed type (an Integer add, a
    /// String method) in `if` / `unless` / `while` forms, through a local
    /// the receiver was copied from, and with the predicate used as a
    /// value instead.
    #[test]
    fn class_predicate_branch_narrows_receiver() {
        run_test(
            r#"
            vals = [1, "ab", nil, [1, 2], 3, "xyz"]
            def f(x)
              if x.is_a?(Integer)
                x + 1
              elsif x.is_a?(String)
                x.size * 10
              else
                -1
              end
            end
            def g(x)
              y = x
              unless y.instance_of?(String)
                return y.nil? ? 0 : 100
              end
              y.length
            end
            def h(x)
              n = 0
              while x.is_a?(Integer) && n < 3
                x += 1
                n += 1
              end
              x.is_a?(Integer) ? x : n
            end
            def k(x)
              r = x.is_a?(Array)
              r ? x.size : (r ? 1 : 2)
            end
            acc = 0
            res = []
            300.times do |i|
              x = vals[i % 6]
              acc += f(x) + g(x) + h(x) + k(x)
              res << [f(x), g(x), h(x), k(x)] if i < 6
            end
            res << acc
            res
            "#,
        );
    }

    /// `system` with `exception:` and other spawn options hands the spawn
    /// parser a Hash of the rest made for it, which stays reachable while
    /// the parser runs Ruby: here `chdir:`'s `#to_path`, which collects
    /// and then fills the heap with small Hashes.
    #[test]
    fn system_rest_options_survive_collection() {
        run_test_once(
            r##"
            class SysGcPath
              def to_path
                GC.start
                $sys_junk = Array.new(20000) { {zz1: 1, zz2: 2, zz3: 3} }
                "/tmp"
              end
            end
            r = []
            5.times do
              r << system("true", chdir: SysGcPath.new, umask: 0o22, pgroup: nil, exception: false)
            rescue => e
              r << "#{e.class}: #{e.message}"
            end
            r.uniq
            "##,
        );
    }

    /// `system` with `exception:` copies the other options into a Hash of
    /// their own for the spawn parser. Copying runs a key's `#hash`,
    /// which here takes `chdir:` out of the caller's Hash and collects.
    /// The pairs copied before stay reachable. (CRuby makes no such Hash
    /// and calls no `#hash`.)
    #[test]
    fn system_rest_options_survive_collection_in_key_hash() {
        run_test_once(
            r##"
            class SysGcPath2
              def to_path = "/tmp"
            end
            class SysGcFds < Array
              def hash
                if $sys_opts
                  h = $sys_opts
                  $sys_opts = nil
                  h.delete(:chdir)
                  GC.start
                  $sys_junk = Array.new(20000) { {zz1: 1, zz2: 2, zz3: 3} }
                end
                1
              end
            end
            # Made in a method, so that no frame here holds the options.
            def sys_gc_opts = {chdir: SysGcPath2.new, SysGcFds[1] => File::NULL, exception: false}
            r = []
            5.times do
              $sys_opts = sys_gc_opts
              r << system("true", $sys_opts)
            rescue => e
              r << "#{e.class}: #{e.message}"
            end
            r.uniq
            "##,
        );
    }

    /// `catch` with no tag makes one, which nothing else holds while the
    /// block runs (the block takes no parameter). Once collected, a
    /// `throw` of a later object made in its cell was caught here.
    #[test]
    fn catch_implicit_tag_survives_collection() {
        run_test_once(
            r##"
            catch do
              GC.start
              1.times {}
              objs = Array.new(100_000) { Object.new }
              objs.each do |o|
                throw o, :caught_wrong_tag
              rescue UncaughtThrowError
              end
              :normal
            end
            "##,
        );
    }

    /// `to_enum` with a size block makes the size Proc only once the
    /// method name's `#to_str` — which collects here — has run.
    #[test]
    fn to_enum_size_proc_survives_name_conversion() {
        run_test_once(
            r##"
            class EnumGcName
              def to_str
                GC.start
                $enum_junk = Array.new(3000) { Object.new }
                "each"
              end
            end
            r = []
            5.times do
              e = [1, 2, 3].to_enum(EnumGcName.new) { 42 + 0 }
              r << e.size
            end
            r.uniq
            "##,
        );
    }
}
