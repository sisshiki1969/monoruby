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
        builtin_sig("chomp", CHOMP_SIG).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "chop", chop, 0);
}

pub(super) fn init(globals: &mut Globals) -> Module {
    let klass = globals.define_toplevel_module("Kernel");
    let kernel_class = klass.id();
    super::object::init_kernel(globals, kernel_class);
    globals.define_builtin_class_func(kernel_class, "__loading_extension", loading_extension, 0);
    globals.define_builtin(
        kernel_class,
        builtin("nil?", nil, 0)
            .inline(inline_gen2!(kernel_nil))
            .any_receiver(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("!~", NOT_MATCH_SIG).inline(inline_gen2!(kernel_not_match)),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("puts", PUTS_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__p_write", P_WRITE_SIG).private(),
    );
    globals.define_builtin(kernel_class, builtin("__p_flush", p_flush, 0).private());
    globals.define_builtin(
        kernel_class,
        builtin_sig("gets", GETS_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("readline", READLINE_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("readlines", READLINES_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("print", PRINT_SIG).module_function(),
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
    let raise_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("raise", RAISE_SIG).module_function(),
    );
    globals.store.record_raise_fid(raise_fid);
    // CRuby aliases `fail` to the same `rb_f_raise` callback (variadic).
    // Use the identical signature so `cause:` ends up at the same
    // `lfp.try_arg(3)` slot in the shared trampoline.
    let fail_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("fail", RAISE_SIG).module_function(),
    );
    globals.store.record_raise_fid(fail_fid);
    globals.define_builtin(
        kernel_class,
        builtin("iterator?", iterator_p, 0).module_function(),
    );
    let block_given_fid = globals.define_builtin(
        kernel_class,
        builtin("block_given?", block_given, 0)
            .module_function()
            .inline(inline_gen2!(kernel_block_given)),
    );
    globals.store.set_block_given_fid(block_given_fid);
    // What builtins/*.rb asks: `block_given?` itself (the same function, so
    // the same inline code) under a name no program defines. CRuby's
    // methods ask `rb_block_given_p()`, which a class's own `block_given?`
    // does not change (#3186).
    globals.add_internal_names(kernel_class, &[("__block_given?", block_given_fid)]);
    globals.define_builtin(
        kernel_class,
        builtin_sig("format", FORMAT_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("sprintf", FORMAT_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("rand", RAND_SIG).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "global_variables", global_variables, 0);
    globals.define_builtin(
        kernel_class,
        builtin_sig("trace_var", TRACE_VAR_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("untrace_var", UNTRACE_VAR_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("Integer", KERNEL_INTEGER_SIG).module_function(),
    );
    // `Float()` itself is Ruby (builtins/kernel.rb): a Float or an
    // Integer argument returns there. Everything else lands here.
    globals.define_builtin(
        kernel_class,
        builtin_sig("__float", KERNEL_FLOAT_SIG).module_function(),
    );
    let complex_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("Complex", KERNEL_COMPLEX_SIG).module_function(),
    );
    let rational_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("Rational", KERNEL_RATIONAL_SIG).module_function(),
    );
    // The conversions the numeric methods of builtins/*.rb are written
    // with: a program's own `Rational()` / `Complex()` is not theirs
    // (#3195).
    globals.add_internal_names(
        kernel_class,
        &[("__Complex", complex_fid), ("__Rational", rational_fid)],
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("Array", KERNEL_ARRAY_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("require", REQUIRE_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("require_relative", REQUIRE_RELATIVE_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("load", LOAD__SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("autoload", AUTOLOAD_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("autoload?", AUTOLOAD_QUERY_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("eval", EVAL_SIG)
            .module_function()
            .effect(Effect::EVAL),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("system", SYSTEM_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("exec", EXEC_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("spawn", SPAWN_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("`", COMMAND_SIG).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "fork", fork, 0);
    globals.define_builtin(
        kernel_class,
        builtin_sig("trap", crate::builtins::process::SIGNAL_TRAP_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("sleep", SLEEP_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("abort", ABORT_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("exit", EXIT_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("exit!", EXIT_BANG_SIG).module_function(),
    );
    globals.define_builtin_module_func(kernel_class, "at_exit", at_exit, 0);
    // Registry primitives backing `ObjectSpace.define_finalizer` /
    // `undefine_finalizer` (the public methods live in startup.rb, which
    // handles argument validation and the return value).
    globals.define_builtin(
        kernel_class,
        builtin_sig("__register_finalizer", REGISTER_FINALIZER_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__unregister_finalizer", UNREGISTER_FINALIZER_SIG).private(),
    );
    // CRuby-style `rb_warn` for Ruby-implemented builtins: prefixes the
    // nearest non-internal Ruby caller's "file:line: " (internal
    // `builtins/` frames are transparent, like CRuby's C frames).
    globals.define_builtin(
        kernel_class,
        builtin_sig("__warn_caller", WARN_CALLER_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__warn_deprecated_caller", WARN_DEPRECATED_CALLER_SIG).private(),
    );
    // The implicit conversions of CRuby's C API, for builtins written
    // in Ruby: `rb_to_int`, `StringValue`, `NUM2LONG` and `rb_String`,
    // each through `rb_check_funcall` (so a redefined `respond_to?` is
    // asked and a `method_missing`-backed conversion counts).
    globals.define_builtin(
        kernel_class,
        builtin_sig("__to_int", KERNEL_TO_INT_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__to_str", KERNEL_TO_STR_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__num2long_slow", KERNEL_NUM2LONG_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__array_capa_check", ARRAY_CAPA_CHECK_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__check_ary", KERNEL_CHECK_ARY_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__check_str", KERNEL_CHECK_STR_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__check_int", KERNEL_CHECK_INT_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__to_hash", KERNEL_TO_HASH_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__tally_up", super::hash::tally_up, 2).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__existing_sym", EXISTING_SYM_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__keyword_order", KEYWORD_ORDER_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__to_path", KERNEL_TO_PATH_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__num2dbl", KERNEL_NUM2DBL_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__check_funcall", KERNEL_CHECK_FUNCALL_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__each_is_array_each", kernel_each_is_array_each, 0).private(),
    );
    // `rb_yield_force_blockarg` for the blocks of `Enumerable`
    // (`builtins/enumerable.rb`).
    globals.define_builtin(
        kernel_class,
        builtin("__block_lambda?", kernel_block_lambda, 0).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__yield_pair_as_values?", kernel_yield_pair_as_values, 0)
            .private()
            .inline(inline_gen2!(kernel_yield_pair_as_values_gen)),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__block_object?", kernel_block_object, 0).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__lambda_args", kernel_lambda_args, 1).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__find_block_spreads?", kernel_find_block_spreads, 0)
            .private()
            .inline(inline_gen2!(kernel_find_block_spreads_gen)),
    );
    globals.define_builtin(kernel_class, builtin("__undef", kernel_undef, 0).private());
    // `rb_equal` for the Ruby-level searches (`Array#rindex` / `assoc` /
    // `rassoc`, `Enumerable#include?` / `find_index`), which need the
    // identity step a bare `==` does not have.
    globals.define_builtin(
        kernel_class,
        builtin_sig("__rb_equal", KERNEL_RB_EQUAL_SIG).private(),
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
        builtin_sig("__cmpint", KERNEL_CMPINT_SIG).private(),
    );
    // `answer.__cmpint_of(recv, other)`: the same, asked of the answer,
    // so that `Integer#__cmpint_of` (builtins/integer.rb, `= self`) folds
    // to the answer in compiled code (`ISeqHint::SelfReturn`) where an
    // `is_a?(Integer)` test would cost a constant guard per comparison
    // (`Comparable#between?`, #2046). On BasicObject, since an answer
    // need not be an Object.
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin_sig("__cmpint_of", BASIC_OBJECT_CMPINT_OF_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__String", KERNEL_STRING_SIG)
            .private()
            .serves("String"),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__Hash", KERNEL_HASH_SIG)
            .private()
            .serves("Hash"),
    );
    // Called by `monoruby_hooks/bundler_runtime.rb` once `Bundler.setup`
    // has run: the bundle is now the only set of gems `require` sees.
    globals.define_builtin(
        kernel_class,
        builtin("__disable_host_gem_fallback", disable_host_gem_fallback, 0).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("warn", WARN_SIG).module_function(),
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
        builtin_sig("__rbconfig_dependents", RBCONFIG_DEPENDENTS_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("catch", CATCH__SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("throw", THROW__SIG).module_function(),
    );
    globals.define_builtin(kernel_class, builtin_sig("__assert", ASSERT_SIG));
    globals.define_builtin(kernel_class, builtin_sig("caller", CALLER_SIG));
    globals.define_builtin_func(kernel_class, "__dump", dump, 0);
    globals.define_builtin_func(kernel_class, "__check_stack", check_stack, 0);
    globals.define_builtin_func(kernel_class, "__instance_ty", instance_ty, 0);
    globals.define_builtin_func(kernel_class, "__backtrace_limit", backtrace_limit, 0);
    globals.define_builtin(
        kernel_class,
        builtin_sig("__caller_frames", CALLER_FRAMES_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__location_label", LOCATION_LABEL_OF_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__location_node_id", LOCATION_NODE_ID_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__location_base_label", LOCATION_BASE_LABEL_OF_SIG),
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
        builtin_sig("___dlopen", DLOPEN_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("___dlsym", DLSYM_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("___call", DLCALL_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("___malloc", MALLOC_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("___memcpyv", MEMCPYV_SIG).module_function(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("___read_memory", READ_MEMORY_SIG).module_function(),
    );

    //globals.define_builtin(kernel_class, builtin("____max", max, 2).inline(inline_gen!(inline_max)));
    //globals.define_builtin(kernel_class, builtin("____min", min, 2).inline(inline_gen!(inline_min)));

    // Kernel methods (matching CRuby: these are defined on Kernel, not Object)
    globals.define_builtin(
        kernel_class,
        builtin("class", class, 0)
            .inline(inline_gen2!(kernel_class_gen))
            .any_receiver(),
    );
    let kernel_hash = globals.define_builtin_func(kernel_class, "hash", hash, 0);
    globals.store.set_kernel_hash_fid(kernel_hash);
    let kernel_eql = globals.define_builtin(kernel_class, builtin_sig("eql?", EQL__SIG));
    globals.store.set_kernel_eql_fid(kernel_eql);
    globals.define_builtin(
        kernel_class,
        builtin("dup", dup, 0).inline(inline_gen2!(string_dup_inline)),
    );
    globals.define_builtin(kernel_class, builtin_sig("clone", CLONE_VAL_SIG));
    let init_copy_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("initialize_copy", INITIALIZE_COPY_SIG).private(),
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
        builtin_sig("enum_for", TO_ENUM_SIG).aliases(&["to_enum"]),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__sized_enum", SIZED_ENUM_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__sized_enum_by_args", SIZED_ENUM_BY_ARGS_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__sized_enum_with", SIZED_ENUM_WITH_SIG).private(),
    );
    globals.define_builtin(kernel_class, builtin_sig("extend", EXTEND_SIG));
    globals.define_builtin(
        kernel_class,
        builtin("object_id", super::object::object_id, 0)
            .inline(inline_gen2!(super::object::object_object_id))
            .any_receiver(),
    );
    let respond_to_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("respond_to?", RESPOND_TO_SIG).inline(inline_gen2!(object_respond_to)),
    );
    globals.store.set_respond_to_fid(respond_to_fid);
    globals.define_builtin_func(kernel_class, "singleton_class", singleton_class, 0);
    globals.define_builtin_func(kernel_class, "to_s", to_s, 0);
    globals.define_builtin_func(kernel_class, "inspect", inspect, 0);
    globals.define_builtin(
        kernel_class,
        builtin(
            "instance_variables_to_inspect",
            instance_variables_to_inspect,
            0,
        )
        .private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("__inspect", DISPLAY_INSPECT_SIG).private(),
    );
    globals.define_builtin(
        kernel_class,
        builtin("__write_error_str", super::io::kernel_write_error_str, 1).private(),
    );
    let instance_of_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("instance_of?", INSTANCE_OF_SIG)
            .inline(inline_gen2!(kernel_instance_of))
            .any_receiver(),
    );
    globals.add_internal_names(kernel_class, &[("__instance_of?", instance_of_fid)]);
    globals.define_builtin(
        kernel_class,
        builtin_sig("instance_variable_defined?", IV_DEFINED_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("instance_variable_set", IV_SET_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("instance_variable_get", IV_GET_SIG),
    );
    globals.define_builtin_func(kernel_class, "instance_variables", iv, 0);
    globals.define_builtin(
        kernel_class,
        builtin_sig("remove_instance_variable", IV_REMOVE_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("is_a?", IS_A_SIG)
            .aliases(&["kind_of?"])
            .inline(inline_gen2!(kernel_is_a))
            .any_receiver(),
    );
    let send_fid = globals.define_builtin(
        kernel_class,
        builtin_sig("send", crate::builtins::SEND_SIG)
            .inline(inline_gen2!(crate::builtins::object_send)),
    );
    globals.store.record_object_send_fid(send_fid);
    globals.define_builtin(kernel_class, builtin_sig("<=>", OBJ_CMP_SIG));
    let public_send_fid =
        globals.define_builtin(kernel_class, builtin_sig("public_send", PUBLIC_SEND_SIG));
    globals.store.set_public_send_fid(public_send_fid);
    globals.define_builtin(kernel_class, builtin_sig("method", METHOD_SIG));
    globals.define_builtin(
        kernel_class,
        builtin_sig("public_method", PUBLIC_METHOD_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("singleton_method", SINGLETON_METHOD_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("define_singleton_method", DEFINE_SINGLETON_METHOD_SIG),
    );
    globals.define_builtin(kernel_class, builtin_sig("methods", METHODS_SIG));
    globals.define_builtin(
        kernel_class,
        builtin_sig("private_methods", PRIVATE_METHODS_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("protected_methods", PROTECTED_METHODS_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("public_methods", PUBLIC_METHODS_SIG),
    );
    globals.define_builtin(
        kernel_class,
        builtin_sig("singleton_methods", SINGLETON_METHODS_SIG),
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
fn not_match(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    not_match_inner(vm, globals, lfp.self_val(), arg0)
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
    // The helper is a C call: no local may be left in a caller-saved
    // register across it (#2610).
    state.flush_gp(ir);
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
        ir.block_given(GP::Rax, Value::bool(true), Value::bool(false));
        state.def_rax2acc(ir, dst);
    }

    true
}

///
/// ### Kernel.#gets
///
/// - gets(rs = $/, chomp: false) -> String | nil
/// - gets(limit, chomp: false) -> String | nil
/// - gets(rs, limit, chomp: false) -> String | nil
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
fn gets(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw] chomp: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    // CRuby's `Kernel#gets` is `ARGF.gets` — dispatched, so a singleton
    // stub on the ARGF object intercepts it (`$_` is still set here: the
    // stub runs in its own frame and could not reach the caller's
    // frame-local `$_`). Without an override, drive the walk directly —
    // no dispatch per line.
    let Some(argf) = argf_object(globals) else {
        return Ok(Value::nil());
    };
    if let Some(fid) = argf_gets_override(globals, argf) {
        let (args, kw) = crate::builtins::argf::forwarded_args(arg0, arg1, chomp);
        let kw = crate::builtins::argf::keyword_args(vm, globals, kw)?;
        let res = vm.invoke_func_inner(globals, fid, argf, &args, None, kw)?;
        vm.set_last_read_line(res);
        return Ok(res);
    }
    if arg0.is_some() || chomp.is_some() {
        return crate::builtins::argf::gets_with(vm, globals, argf, arg0, arg1, chomp);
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
/// ### Kernel.#readline
///
/// - readline(rs = $/, chomp: false) -> String
/// - readline(limit, chomp: false) -> String
/// - readline(rs, limit, chomp: false) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/readline.html]
#[monoruby_builtin]
fn readline(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw] chomp: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    forward_to_argf(vm, globals, "readline", (arg0, arg1, chomp))
}

///
/// ### Kernel.#readlines
///
/// - readlines(rs = $/, chomp: false) -> [String]
/// - readlines(limit, chomp: false) -> [String]
/// - readlines(rs, limit, chomp: false) -> [String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/readlines.html]
#[monoruby_builtin]
fn readlines(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw] chomp: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    forward_to_argf(vm, globals, "readlines", (arg0, arg1, chomp))
}

/// `ARGF.<method>` with the arguments of the call (CRuby's `forward`).
fn forward_to_argf(
    vm: &mut Executor,
    globals: &mut Globals,
    method: &str,
    (arg0, arg1, chomp): (Option<Value>, Option<Value>, Option<Value>),
) -> Result<Value> {
    let Some(argf) = argf_object(globals) else {
        return Ok(Value::nil());
    };
    let (args, kw) = crate::builtins::argf::forwarded_args(arg0, arg1, chomp);
    let kw = crate::builtins::argf::keyword_args(vm, globals, kw)?;
    vm.invoke_method_inner(globals, IdentId::get_id(method), argf, &args, None, kw)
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
fn chomp(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let line = vm.get_last_read_line();
    if line.is_rstring().is_none() {
        return Err(MonorubyErr::typeerr(format!(
            "$_ value need to be String ({} given)",
            line.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, line));
    }
    let rs = match arg0 {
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
        ))
        .quoting(&globals.store, line));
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
fn print(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    // `rb_f_print` is `rb_io_print(args, $stdout)`: it writes through
    // `$stdout.write` rather than calling `$stdout.print`, which an
    // object without its own `print` would answer with this method.
    let stdout = globals.get_gvar(IdentId::GVAR_STDOUT).unwrap_or_default();
    super::io::io_print(vm, globals, stdout, &rest)?;
    Ok(Value::nil())
}

///
/// ### Kernel.#puts
///
/// - puts(*arg) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/puts.html]
#[monoruby_builtin]
fn puts(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    // `rb_f_puts`: called on `$stdout` itself (which is how an object
    // without its own `puts` gets here) it is `rb_io_puts`, writing
    // through `#write`; otherwise it calls `$stdout.puts`, private or not.
    let stdout = globals.get_gvar(IdentId::GVAR_STDOUT).unwrap_or_default();
    if stdout.id() == lfp.self_val().id() {
        return super::io::io_puts(vm, globals, stdout, args);
    }
    vm.invoke_method_inner(globals, IdentId::get_id("puts"), stdout, &args, None, None)?;
    Ok(Value::nil())
}

/// `rb_p_write`: `str` and a newline to `$stdout.write`, in one call
/// unless that `write` takes exactly one argument.
#[monoruby_builtin]
fn p_write(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    s: Value,
) -> Result<Value> {
    let stdout = globals.get_gvar(IdentId::GVAR_STDOUT).unwrap_or_default();
    let write_id = IdentId::get_id("write");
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
        // The value of `&obj` may be left as it is in the handler
        // (`&:sym`, `&method(:m)`), and is made a Proc here.
        let literal = bh.try_proxy();
        if let Some((func_id, _)) = literal {
            globals.store[func_id].set_method_style();
        }
        let p = vm.generate_proc(globals, bh, pc)?;
        if literal.is_none() && !super::proc::proc_is_lambda(globals, &p) {
            return Err(MonorubyErr::argumenterr(
                "the lambda method requires a literal block",
            ));
        }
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
    let mut callee = vm.cfp();
    let mut caller = callee.prev();
    let mut pc = pc;
    while let Some(cfp) = caller
        && cfp.lfp().meta().is_native()
    {
        if !globals.store.is_object_send(cfp.lfp().func_id()) {
            return Err(MonorubyErr::runtimeerr(
                "Cannot create Binding object for non-Ruby caller",
            ));
        }
        (callee, caller) = (cfp, cfp.prev());
    }
    // The Binding is at the call the Ruby frame made, which is the
    // `send` when `binding` was reached through one (#3333).
    if callee != vm.cfp()
        && let Some(site) = crate::codegen::runtime::suspended_pc(globals, callee)
    {
        pc = site;
    }
    if let Some(target) = caller {
        crate::codegen::runtime::convert_frame_for_capture(vm, vm.cfp(), target)?;
    }
    // Code later eval'd against this Binding can reach raw parameter
    // slots on the captured frame's outer chain — materialize any
    // pending lazy `(...)`-forwarding marker first.
    crate::codegen::runtime::materialize_lazy_forwarding(globals, vm.cfp());
    Ok(vm.generate_binding(globals, pc).as_val())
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
fn raise(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
    #[kw(cause)] cause_kwarg: Option<Value>,
    #[kw_rest] kw_rest_: Option<Value>,
) -> Result<Value> {
    // `cause:` kwarg is at slot 3 (positional_max=3 for the shared
    // raise/fail trampoline); leftover keywords (kw_rest) land in slot
    // 4. CRuby extracts only `cause:` from genuine keywords — any
    // remaining keywords act as a trailing positional Hash (the
    // message), per https://bugs.ruby-lang.org/issues/8257#note-36
    // (`raise(data_error, data: 42)`).
    let kw_rest = kw_rest_.filter(|v| v.try_hash_ty().is_some_and(|h| h.len() != 0));
    let mut args = vec![];
    if let Some(a0) = arg0 {
        args.push(a0);
        if let Some(a1) = arg1 {
            args.push(a1);
            if let Some(a2) = arg2 {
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
        let ex = vm.current_exception();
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
/// ### Kernel.#iterator?
///
/// - iterator? -> bool
///
/// `block_given?` under its old name, with the deprecation warning
/// CRuby's `rb_f_iterator_p` gives.
#[monoruby_builtin]
fn iterator_p(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let given = vm.cfp().prev().unwrap().block_given();
    let msg = "iterator? is deprecated; use block_given? instead";
    crate::value::warn_deprecated_here(vm, globals, msg, None, None)?;
    Ok(Value::bool(given))
}

///
/// ### Kernel.#format
///
/// - format(format_string, *args) -> String
/// - sprintf(format_string, *args) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/format.html]
#[monoruby_builtin]
fn format(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    if args.is_empty() {
        // `rb_f_sprintf` takes any number of arguments and `rb_str_format`
        // then misses the format.
        return Err(MonorubyErr::argumenterr("too few arguments"));
    }
    let fmt_val = args[0];
    let arguments = &args[1..];
    // The result starts in the format String's encoding and takes on
    // that of the Strings formatted into it (as `String#%`).
    if let Some(fmt_inner) = fmt_val.is_rstring_inner() {
        vm.sprintf(globals, fmt_inner, arguments)
    } else {
        // A non-String format (an object with `to_str`) has no encoding
        // of its own; format its conversion as plain UTF-8.
        let fmt = fmt_val.coerce_to_str(vm, globals)?;
        let inner = RStringInner::from_encoding_scanned(fmt.as_bytes(), Encoding::UTF8);
        vm.sprintf(globals, &inner, arguments)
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
fn caller(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
    arg1_: Option<Value>,
) -> Result<Value> {
    let cfp = vm.cfp();
    // Resolve the arguments into the first frame to report (`level` — the
    // number of cfp frames to skip, which includes this builtin's own
    // frame, hence the `+ 1`) and an optional cap on how many frames to
    // return (`length`):
    //   caller            -> start 1, no cap
    //   caller(start)     -> start, no cap
    //   caller(start, n)  -> start, at most n frames
    //   caller(range)     -> a (possibly beginless / endless) range of frames
    let (level, length): (usize, Option<usize>) = match arg0_ {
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
                let length = match arg1_ {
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
    let v = collect_backtrace(globals, cfp, level, length, 65536, true, 0);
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
///
/// With *raw* true the frames are the ones `Kernel.__debug_frames` has:
/// none is hidden, and a frame of an `<internal:...>` source is at its own
/// line, not its caller's. CRuby's debug inspector shows them so.
#[monoruby_builtin]
fn caller_frames(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    raw: Option<Value>,
) -> Result<Value> {
    let level = arg0.num2long(vm, globals)?.max(0) as usize + 1;
    let raw = raw.is_some_and(|raw| raw.as_bool());
    let v = collect_frames(globals, vm.cfp(), level, raw, vm.hook_site().cloned(), 0);
    Ok(Value::array_from_vec(v))
}

/// The rows of [`caller_frames`] for the frame chain from *cfp* outward.
/// *suspended* is the pc *cfp* itself is stopped at when it is a Ruby frame
/// with no callee to have saved it in (a fiber in a `Fiber.yield` compiled
/// code ran in line), else 0.
pub(crate) fn collect_frames(
    globals: &mut Globals,
    start_cfp: crate::executor::Cfp,
    level: usize,
    raw: bool,
    // Consumed by the first frame whose pc the walk cannot recover.
    mut hook_site: Option<crate::executor::HookSite>,
    suspended: u64,
) -> Vec<Value> {
    let mut cfp = start_cfp;
    let mut v = Vec::new();
    let mut inner_cfp: Option<crate::executor::Cfp> = None;
    // As in `walk_backtrace`: the frames collected that found no Ruby
    // frame below to be shown at.
    let mut waiting: Vec<(usize, String)> = vec![];
    let mut at_root = false;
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
            || (!raw && visible >= level && is_hidden_frame(globals, cfp));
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
                let slot = inner_cfp.map_or(suspended, |inner| inner.caller_pc_slot());
                let site = (slot != 0 && slot % 8 == 0).then_some(slot).and_then(|slot| {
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
            // A frame of builtins/*.rb or of an `<internal:...>` source,
            // or a native frame called from one, shows where the Ruby code
            // outside them called in (see `caller_site_outside_builtins`).
            let resolved = match resolved {
                Some(r) if !raw && is_unlocated_source(&r.0) => {
                    let start = if globals.store[func_id].is_iseq().is_some() {
                        Some(cfp)
                    } else {
                        prev_cfp
                    };
                    let site = start
                        .and_then(|c| caller_site_outside_builtins(globals, c))
                        .map(|(loc, source)| {
                            let line = source.get_line(&loc);
                            (source, line, Some(loc))
                        });
                    if site.is_none() {
                        waiting.push((v.len(), label.clone()));
                    }
                    site.or(Some(r))
                }
                None if !raw => {
                    waiting.push((v.len(), label.clone()));
                    None
                }
                r => {
                    // A frame with a line of its own: the frames above it
                    // are shown at it.
                    waiting.clear();
                    r
                }
            };
            let frame = match resolved {
                Some((source, line, site)) => located_frame_row(&source, line, site, label),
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
            at_root = true;
            break;
        }
    }
    // The frames with no Ruby frame below them on their stack are at the
    // program's name, at no line (`-e:in 'Enumerator#each'`, lineno 0), in
    // the text only: such a Location has no path.
    if at_root {
        for (i, label) in waiting {
            v[i] = Value::array_from_vec(vec![
                globals.store.root_frame_line(&label),
                Value::nil(),
                Value::nil(),
                Value::integer(0),
                location_label(label),
            ]);
        }
    }
    v
}

/// The row of [`collect_frames`] for a frame shown at *line* of *source*.
#[inline(always)]
fn located_frame_row(
    source: &crate::ast::SourceInfoRef,
    line: i64,
    site: Option<crate::ast::Loc>,
    label: String,
) -> Vec<Value> {
    let path = crate::globals::display_path(source).into_owned();
    // The path and the real path are the iseq's own Strings in CRuby:
    // frozen.
    let absolute = if path.starts_with('<') {
        Value::nil()
    } else {
        match &source.absolute_path {
            Some(p) => crate::value::rvalue::fstring::fstr(
                p.as_os_str().as_encoded_bytes(),
                source.realpath_encoding(),
            ),
            None => Value::nil(),
        }
    };
    let enc = crate::globals::path_encoding(source);
    // The frame line is ASCII when its path and label are.
    let path_ascii = enc != crate::value::Encoding::UTF8 && path.is_ascii();
    let line_ascii = path_ascii && label.is_ascii();
    // A name that is not UTF-8 text is shown as the bytes it is (#2235).
    // A frame at line 0 has no line part (`located`).
    let rest = match line {
        0 => format!(":in '{label}'"),
        line => format!(":{line}:in '{label}'"),
    };
    let frame_line = match crate::globals::non_utf8_path(source) {
        Some(raw) => Value::string_from_source_bytes(&[raw, rest.as_bytes()].concat(), enc),
        None => crate::globals::backtrace_string(format!("{path}{rest}"), enc, line_ascii),
    };
    let path = crate::globals::source_path_fstring(source);
    vec![
        frame_line,
        path,
        absolute,
        Value::integer(line),
        location_label(label),
        site.map_or(Value::nil(), |loc| node_extent_value(&loc)),
    ]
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let (path, extent) = (arg0, arg1);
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
    _: Lfp,
    _: BytecodePtr,
    label: Value,
) -> Result<Value> {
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
    _: Lfp,
    _: BytecodePtr,
    label: Value,
) -> Result<Value> {
    use crate::value::Encoding;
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
    match info.owner_class().first().copied() {
        // A function of the core that is no method (the body of a
        // `Symbol#to_proc` or `Method#to_proc` Proc, the block an
        // Enumerator hands on, the body of an Enumerator's Fiber): CRuby
        // has no frame for it.
        None => name.with_symbol_bytes(|name, _| name.is_empty()),
        Some(PROC_CLASS) => name.with_symbol_bytes(|name, _| {
            matches!(name, b"call" | b"===" | b"yield" | b"[]" | b"()")
        }),
        Some(METHOD_CLASS) => {
            name.with_symbol_bytes(|name, _| matches!(name, b"call" | b"===" | b"[]"))
        }
        _ => false,
    }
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
/// `-e:1:in 'Integer#times'`). A frame of a source the program named
/// `<internal:...>` itself is shown in the same way. `None` when a caller
/// on the way is not a resolvable iseq frame.
///
pub(crate) fn caller_site_outside_builtins(
    globals: &Globals,
    mut cfp: crate::executor::Cfp,
) -> Option<(crate::ast::Loc, crate::ast::SourceInfoRef)> {
    for _ in 0..65536usize {
        let (loc, source) = native_call_site(globals, cfp)?;
        if !is_unlocated_source(&source) {
            return Some((loc, source));
        }
        cfp = cfp.prev()?;
    }
    None
}

/// Whether the frames of *source* are shown at the line of the Ruby code
/// that called in, not at their own.
fn is_unlocated_source(source: &crate::ast::SourceInfoRef) -> bool {
    crate::globals::is_builtins_path(&source.path)
        || crate::globals::is_internal_named_path(&source.path)
}

/// Whether the frame `cfp` is left out of a backtrace: a
/// [`is_hidden_builtin_helper`], or a frame below the outermost one of the
/// sources the program named `<internal:...>`.
fn is_hidden_frame(globals: &Globals, cfp: crate::executor::Cfp) -> bool {
    is_hidden_builtin_helper(globals, cfp)
        || crate::codegen::runtime::is_opt_aref_frame(&globals.store, cfp)
        || is_inside_internal_source(globals, cfp)
}

/// Whether the frame `cfp`, itself native or of an unlocated source, was
/// called from a frame of an `<internal:...>` source with no other Ruby
/// frame between them. CRuby keeps one such frame, the outermost (see
/// [`crate::globals::is_internal_named_path`]).
fn is_inside_internal_source(globals: &Globals, cfp: crate::executor::Cfp) -> bool {
    let source_of = |cfp: crate::executor::Cfp| {
        let iseq = globals.store[cfp.lfp().func_id()].is_iseq()?;
        Some(&globals.store[iseq].sourceinfo)
    };
    let mut cfp = cfp;
    while source_of(cfp).is_none_or(is_unlocated_source) {
        let Some(prev) = cfp.prev() else {
            return false;
        };
        cfp = prev;
        if source_of(cfp).is_some_and(|s| crate::globals::is_internal_named_path(&s.path)) {
            return true;
        }
    }
    false
}

/// Whether the frame `cfp` is a `__`-named native helper called from
/// builtins/*.rb: a step of a method CRuby writes in C, or a `Primitive`
/// of one of its own `<internal:...>` methods, so no frame of its own in
/// CRuby's backtraces (see `push_builtin_trace`). A public method called
/// by a `__` name it has for them (`Array#__size`) is one too.
pub(crate) fn is_hidden_builtin_helper(globals: &Globals, cfp: crate::executor::Cfp) -> bool {
    let info = &globals.store[cfp.lfp().func_id()];
    let hidden = |name: IdentId| name.name_starts_with(b"__");
    info.is_iseq().is_none()
        && native_call_site(globals, cfp)
            .is_some_and(|(_, source)| crate::globals::is_builtins_path(&source.path))
        && (info.name().is_some_and(hidden)
            || native_called_entry(&globals.store, cfp, cfp.lfp().self_val())
                .is_some_and(|(_, entry)| hidden(entry.original_name())))
}

/// Whether a native frame is the raise machinery itself. CRuby's
/// backtraces never show `Kernel#raise` / `Kernel#fail` — the raised
/// exception is attributed to the Ruby frame that called them. The
/// default `Module#const_missing` is the same: it pops its own frame
/// before raising (`rb_vm_pop_cfunc_frame`), so an explicit
/// `Object.const_missing(:Zork)` starts its backtrace at the caller,
/// as a missing constant does. So does the default
/// `BasicObject#method_missing` (`raise_method_missing`): the error of a
/// missing method starts at the call.
///
/// Those functions and no other of their names: `Thread#raise` and
/// `Fiber#raise` are ordinary C functions, whose frame an error they
/// raise in their caller's own context does show (`Fiber#raise` on a
/// Fiber that has not started, `Thread.current.raise`).
pub(crate) fn is_raise_like(globals: &Globals, func_id: FuncId) -> bool {
    globals.store.raises_for_caller(func_id)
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
    push_native_frame_trace(globals, err, vm.cfp(), fid)
}

/// [`push_builtin_trace`] for the frame `cfp` of the native `fid`,
/// wherever it is on the control-frame chain: the frames below the one
/// that rescues are added to a backtrace the same way
/// (`Executor::complete_backtrace_for_rescue`).
pub(crate) fn push_native_frame_trace(
    globals: &Globals,
    err: &mut MonorubyErr,
    cfp: crate::executor::Cfp,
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
    let site = native_call_site(globals, cfp);
    // A `__`-named native helper called from builtins/*.rb is a step of
    // a method CRuby writes in C (`Kernel#Float` calling `__float`), or
    // a `Primitive` of one of its own `<internal:...>` methods: no frame
    // of its own in CRuby, so none here.
    if let Some((_, source)) = &site
        && globals.store[fid]
            .name()
            .is_some_and(|n| n.name_starts_with(b"__"))
        && crate::globals::is_builtins_path(&source.path)
    {
        return;
    }
    match site {
        // Its caller takes its place when that is unwound.
        Some((_, source)) if is_unlocated_source(&source) => {
            err.push_internal_trace_with_self(fid, cfp.lfp().self_val())
        }
        Some((loc, source)) => err.push_trace_with_self(loc, source, fid, cfp.lfp().self_val()),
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
///
/// *suspended* is the pc `start_cfp` itself is at when it is a Ruby frame
/// with no callee to have left it with (another thread's frame waiting in
/// its own safepoint poll, `Executor::polling_pc`), else 0.
pub(crate) fn collect_backtrace(
    globals: &Globals,
    start_cfp: crate::executor::Cfp,
    level: usize,
    length: Option<usize>,
    max_frames: usize,
    include_native: bool,
    suspended: u64,
) -> Vec<Value> {
    walk_backtrace(
        globals,
        start_cfp,
        level,
        length,
        max_frames,
        include_native,
        false,
        suspended,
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
    let mut v = walk_backtrace(globals, cfp, 0, None, 65536, true, true, 0);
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
    suspended: u64,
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
    // The frames collected that found no Ruby frame below to be shown at
    // (index in `v`, description, the frame).
    let mut waiting: Vec<(usize, String)> = vec![];
    let mut at_root = false;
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
            || (visible >= level && is_hidden_frame(globals, cfp));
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
                let unlocated = is_unlocated_source(&info.sourceinfo);
                // The frame's *current* line: the pc it saved into its
                // callee's cont-frame slot when it suspended (one past
                // the call instruction). Falls back to the method's
                // start location when the slot is absent (invoker
                // boundary, unaudited dispatch path) or out of range.
                let loc = Some(inner_cfp.map_or(suspended, |inner| inner.caller_pc_slot()))
                    .and_then(|slot| {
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
                        Some(crate::globals::located(&info.sourceinfo, &loc))
                    })
                    .unwrap_or_else(|| info.get_location());
                let mut enc = crate::globals::path_encoding(&info.sourceinfo);
                // A frame of builtins/*.rb or of an `<internal:...>` source
                // shows where the Ruby code outside them called in (see
                // `caller_site_outside_builtins`).
                let site = unlocated
                    .then(|| caller_site_outside_builtins(globals, cfp))
                    .flatten();
                let desc = label(func_id, frame_self);
                if !unlocated {
                    // A frame with a line of its own: the frames above
                    // it are shown at it.
                    waiting.clear();
                } else if site.is_none() {
                    waiting.push((v.len(), desc.clone()));
                }
                let loc = match site {
                    Some((l, source)) => {
                        enc = crate::globals::path_encoding(&source);
                        crate::globals::located(&source, &l)
                    }
                    None => loc,
                };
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
                        crate::globals::located(&source, &l),
                        crate::globals::path_encoding(&source),
                    )
                });
                if loc.is_none() {
                    waiting.push((v.len(), desc.clone()));
                }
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
            at_root = true;
            break;
        }
    }
    // The frames with no Ruby frame below them on their stack: CRuby
    // shows a C frame there at the program's name, with no line
    // (`-e:in 'Enumerator#each'`).
    if at_root {
        for (i, desc) in waiting {
            v[i] = globals.store.at_program_name(|name| line(name, &desc));
        }
    }
    v
}

#[monoruby_builtin]
fn assert(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    expected: Value,
    actual: Value,
) -> Result<Value> {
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
fn rand(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    // Drawn from the seeded global PRNG, so `srand(n)` makes the
    // sequence repeatable (CRuby: Kernel#rand shares Random::DEFAULT).
    // `rand(nil)` is `rand`.
    let Some(arg0) = arg0_.filter(|v| !v.is_nil()) else {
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
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `$1`, `$2`, … are not variables of the table but views of `$~`:
    // listed are the groups of the caller's last match that took part
    // in it (`rb_f_global_variables`).
    let nth_ref = |name: &IdentId| {
        name.get_name().strip_prefix('$').is_some_and(|digits| {
            !digits.is_empty()
                && !digits.starts_with('0')
                && digits.bytes().all(|b| b.is_ascii_digit())
        })
    };
    let mut names: Vec<Value> = globals
        .gvars
        .names()
        .into_iter()
        .filter(|name| !nth_ref(name))
        .map(Value::symbol)
        .collect();
    if let Some(backref) = vm.current_match_data() {
        let m = backref.as_match_data();
        names.extend(
            (1..m.len())
                .filter(|&i| m.at(i).is_some())
                .map(|i| Value::symbol_from_str(&format!("${i}"))),
        );
    }
    Ok(Value::array_from_vec(names))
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
fn trace_var(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let cmd: Value = match arg1 {
        Some(cmd) if cmd.is_nil() => return remove_gvar_trace(globals, arg0, None),
        Some(cmd) => cmd,
        None => match lfp.block() {
            Some(bh) => vm.generate_proc(globals, bh, pc)?.into(),
            None => {
                return Err(MonorubyErr::argumenterr(
                    "tried to create Proc object without a block",
                ));
            }
        },
    };
    let name = gvar_trace_name(globals, arg0)?;
    globals.gvars.add_trace(name, cmd);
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    remove_gvar_trace(globals, arg0, arg1.filter(|v| !v.is_nil()))
}

/// `rb_f_untrace_var`: take the hook *cmd*, or all of them, off the
/// variable that *name* stands for.
fn remove_gvar_trace(globals: &mut Globals, name: Value, cmd: Option<Value>) -> Result<Value> {
    let name = gvar_trace_name(globals, name)?;
    if !globals.gvars.is_declared(name) {
        let shown = name.get_name();
        let shown = shown
            .strip_prefix(USER_INTERNAL_GVAR_PREFIX)
            .unwrap_or(&shown);
        return Err(MonorubyErr::nameerr(format!(
            "undefined global variable {shown}"
        )));
    }
    let removed = globals.gvars.remove_trace(name, cmd);
    if cmd.is_some() && removed.is_empty() {
        return Ok(Value::nil());
    }
    Ok(Value::array_from_vec(removed))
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    #[kw(exception)] exception_: Option<Value>,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (2).
    let exception = match exception_ {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };
    if arg0.is_fixnum() && arg1.is_none() {
        return Ok(arg0);
    }
    // `hard` is set around the steps whose errors `exception: false`
    // does not turn into nil on CRuby either: the radix, `to_str` (and
    // what it answers), an ASCII-incompatible String.
    let mut hard = false;
    match kernel_integer_inner(vm, globals, arg0, arg1, exception, &mut hard) {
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

pub(crate) fn kernel_integer_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Option<Value>,
    exception: bool,
    hard: &mut bool,
) -> Result<Value> {
    // nil -> TypeError ("can't convert nil into Integer"), always; under
    // `exception: false` the outer wrapper turns this into nil.
    if arg0.is_nil() {
        return Err(MonorubyErr::typeerr("can't convert nil into Integer"));
    }
    // Optional second argument: explicit `base` (0 = autodetect from
    // the string's prefix; 2..=36 = forced base, with the prefix
    // optional — `Integer("0x42", 16)` is ok but `("0x42", 10)` errors).
    let base = if let Some(b) = arg1 {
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
            return parse_kernel_integer(globals, s, base.unwrap_or(0));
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
            return parse_kernel_integer(globals, b, base.unwrap_or(0));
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
        return parse_kernel_integer(globals, s, 0);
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
        ))
        .quoting_both(globals, arg0, result)),
        None => Err(MonorubyErr::typeerr(format!(
            "can't convert {} into Integer",
            arg0.builtin_class_name(globals),
        ))
        .quoting(globals, arg0)),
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

/// The ArgumentError for a string that is no number: *s* as
/// `String#inspect` writes it (`%+"PRIsVALUE`).
#[cold]
fn invalid_value(store: &Store, func: &str, s: &RStringInner) -> MonorubyErr {
    let shown = super::encoding::str_inspect(store, s);
    let shown = shown.as_rstring_inner();
    MonorubyErr::argumenterr("").showing(
        store,
        &format!("invalid value for {func}: "),
        shown.as_bytes(),
        shown.encoding(),
        "",
    )
}

/// The text a number is read from. What is not UTF-8 there is never part of
/// a number, so a replacement character for it is refused as it would be.
fn number_text(s: &RStringInner) -> std::borrow::Cow<'_, str> {
    match s.check_utf8() {
        Ok(text) => text.into(),
        Err(_) => String::from_utf8_lossy(s.as_bytes()),
    }
}

/// Parse `s` as an integer literal the way `Kernel#Integer(s, base)`
/// does. `base` may be 0 (auto-detect from a `0x`/`0b`/`0o`/`0d`
/// prefix or a leading `0`) or a value in `2..=36`. Returns the same
/// `ArgumentError` shape CRuby produces (the message embeds the
/// original input, quoted).
pub(crate) fn parse_kernel_integer(
    store: &Store,
    raw: &RStringInner,
    given_base: u32,
) -> Result<Value> {
    let invalid = || invalid_value(store, "Integer()", raw);
    let s = &*number_text(raw);
    // CRuby trims leading/trailing whitespace: `ISSPACE`, not
    // Unicode's (#2787).
    let trimmed = super::string::trim_c_space(s);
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
    // matching prefix; any other is read as digits.
    let (effective_base, mut digits_start) = detect_base(&bytes[i..], given_base);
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

fn detect_base(bytes: &[u8], given_base: u32) -> (u32, usize) {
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
        (0, Some((b, off))) => (b, off),
        // Leading `0` followed by digit(s) → octal under autodetect.
        (0, None) if bytes.len() >= 2 && bytes[0] == b'0' && bytes[1].is_ascii_digit() => (8, 1),
        (0, None) => (10, 0),
        (b, Some((pb, off))) if b == pb => (b, off),
        // A prefix of another base is no prefix: its letter is a digit
        // (`Integer("0b11", 16)` is 0xb11) or the string is refused
        // where the digits are read (`Integer("0x1f", 10)`).
        (b, _) => (b, 0),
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
pub(crate) fn parse_kernel_float(store: &Store, raw: &RStringInner) -> Result<Value> {
    let invalid = || invalid_value(store, "Float()", raw);
    let s = &*number_text(raw);
    // `rb_str_to_dbl` with `badcheck`.
    if s.contains('\0') {
        return Err(MonorubyErr::argumenterr(
            "string for Float contains null byte",
        ));
    }
    let trimmed = super::string::trim_c_space(s);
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
    // One sign only: `Float("--12")` is refused, and Rust's parser
    // would take the second.
    if i >= bytes.len() || matches!(bytes[i], b'+' | b'-') {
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

/// The hexadecimal number *bytes*, what follows a `0x`, starts with, as
/// `strtod` reads it: `None` when there is none, or when a `p` has no
/// exponent after it.
pub(super) fn leading_hex_float(bytes: &[u8]) -> Option<f64> {
    let run = |from: usize, digit: fn(&u8) -> bool| {
        from + bytes[from..].iter().take_while(|b| digit(b)).count()
    };
    let mut end = run(0, u8::is_ascii_hexdigit);
    if bytes.get(end) == Some(&b'.') {
        end = run(end + 1, u8::is_ascii_hexdigit);
    }
    if matches!(bytes.get(end), Some(b'p' | b'P')) {
        end += 1;
        if matches!(bytes.get(end), Some(b'+' | b'-')) {
            end += 1;
        }
        end = run(end, u8::is_ascii_digit);
    }
    parse_hex_float(&bytes[..end])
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    #[kw(exception)] exception_: Option<Value>,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (1).
    let exception = match exception_ {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };
    match kernel_float_inner(vm, globals, arg0) {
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

fn kernel_float_inner(vm: &mut Executor, globals: &mut Globals, arg0: Value) -> Result<Value> {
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
            return parse_kernel_float(globals, b);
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    #[kw(exception)] exception_: Option<Value>,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (2).
    let exception = match exception_ {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };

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
                ))
                .quoting(globals, arg0));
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
    let s = &*number_text(b);
    if s.bytes().any(|c| c == 0) {
        return Err(MonorubyErr::argumenterr("string contains null byte"));
    }
    match parse_complex_literal(s) {
        Some((re, im)) => {
            let re = Real::try_from(globals, re)?;
            let im = Real::try_from(globals, im)?;
            Ok(Value::complex(re, im))
        }
        None => Err(invalid_value(globals, "convert()", b)),
    }
}

/// Parse a complex literal string into `(real, imaginary)` `Value`s.
/// Returns `None` for any unrecognised / garbage input.
fn parse_complex_literal(s: &str) -> Option<(Value, Value)> {
    let s = super::string::trim_c_space(s);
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
    // No blank is skipped in here: `read_comp` allows none inside a
    // number, and the caller has taken the ones around the whole
    // string off (#2787).
    if s.is_empty() {
        return None;
    }
    // Rational `a/b`.
    if let Some(slash) = s.find('/') {
        let num = &s[..slash];
        let den = &s[slash + 1..];
        let n: i64 = parse_strict_int(num)?;
        // The denominator carries no sign (`Complex("1/-3")` is
        // refused).
        if !den.starts_with(|c: char| c.is_ascii_digit()) {
            return None;
        }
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    #[kw(exception)] exception_: Option<Value>,
) -> Result<Value> {
    // `exception:` keyword is stored after the positional max (2).
    let exception = match exception_ {
        Some(v) => bool_expected(&globals.store, "exception", v)?,
        None => true,
    };
    match kernel_rational_inner(vm, globals, arg0, arg1) {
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

fn kernel_rational_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    a: Value,
    b_opt: Option<Value>,
) -> Result<Value> {
    if let Some(b) = b_opt {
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
        RV::String(b) => Ok(Value::rational_from_inner(rational_from_str(globals, b)?)),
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

    // `skip_ws` in CRuby's `parse_rat` is C's `isspace` (#2787).
    let s = super::string::trim_c_space(s);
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
fn rational_from_str(globals: &Globals, s: &RStringInner) -> Result<RationalInner> {
    use num::Zero;
    match parse_rational_str(&number_text(s), true) {
        Some((num, den)) => {
            if den.is_zero() {
                return Err(MonorubyErr::divide_by_zero());
            }
            Ok(RationalInner::new(num, den))
        }
        None => Err(invalid_value(globals, "convert()", s)),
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
    .quoting_both(&globals.store, v, result)
}

/// The `can't convert ... into Rational` TypeError: nil/true/false are
/// echoed literally (CRuby's conversion-error convention), everything
/// else by class name.
fn rational_type_error(globals: &Globals, v: Value) -> MonorubyErr {
    let name = v.builtin_class_name(&globals.store);
    MonorubyErr::typeerr(format!("can't convert {name} into Rational")).quoting(globals, v)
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
        RV::String(b) => rational_from_str(globals, b),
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
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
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
        return Err(MonorubyErr::cant_convert_error_to_a(globals, arg, result));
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
fn require(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // The rubygems `kernel_require.rb` shim normally pre-converts the
    // argument with `File.path`, so a String arrives here and the
    // protocol below is a no-op — but with the shim absent (`--no-gems`
    // / the test harness) the builtin itself must run the
    // `#to_path`/`#to_str` chain.
    let (file_name, enc) = feature_arg(vm, globals, arg0)?;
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

/// Whether *path* is one an `eval` without a file name gets, which is no
/// place in the file system: CRuby's `rb_f_require_relative` goes by
/// the name (`eval_default_path`).
fn is_made_up_eval_name(path: &std::path::Path) -> bool {
    let name = super::file::pathbuf_bytes(path);
    name.starts_with(b"(eval at ") && name.ends_with(b")")
}

///
/// ### Object#<=>
///
/// - self <=> other -> 0 | nil
///
/// `Comparable#==` asks `<=>`, so in a Comparable class whose `<=>` is this
/// one, `==` comes back here with the same pair. It is answered nil then:
/// what CRuby's `cmp_equal` does with its own guard around the `<=>`, and
/// whatever stands between the two (an `==` that calls `super`, #3185).
/// Where `==` is `Comparable#==` itself that answer is known without the
/// round, which would call a `<=>` that got here by `super` a second time.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn obj_cmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if self_val.id() == other.id() {
        return Ok(Value::integer(0));
    }
    if let Some(eq) = globals
        .store
        .funcall_eq(self_val.class(), Globals::class_version())
        && globals.store.is_comparable_eq(eq)
    {
        return Ok(Value::nil());
    }
    crate::value::exec_recursive_obj_cmp(self_val.id(), other.id(), || {
        let equal = vm.eq_values_bool(globals, self_val, other)?;
        Ok(if equal { Value::integer(0) } else { Value::nil() })
    })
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut file_name: std::path::PathBuf = globals.current_source_path(vm).into();
    if is_made_up_eval_name(&file_name) {
        return Err(MonorubyErr::loaderr(
            "cannot infer basepath",
            std::path::PathBuf::new(),
        ));
    }
    file_name.pop();
    // The name of an `eval` may be relative: it is from here then.
    if file_name.is_relative()
        && let Ok(cwd) = std::env::current_dir()
    {
        file_name = cwd.join(file_name);
    }
    let (feature, enc) = feature_arg(vm, globals, arg0)?;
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
fn load_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let (file_name, enc) = load_arg(vm, globals, arg0)?;
    // `wrap` is either the module to load the file into, or — for any
    // other truthy value — a fresh anonymous module (CRuby: a T_MODULE
    // is used as-is, everything else truthy means `Module.new`; note a
    // Class is *not* a T_MODULE and gets the anonymous module too).
    let wrap_val = arg1.unwrap_or_default();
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
fn autoload(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let cbase = kernel_cbase(vm, globals);
    let target = globals.store.get_module(cbase).as_val();
    super::module::autoload_on(vm, globals, target, arg0, arg1, pc)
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let cbase = kernel_cbase(vm, globals);
    let Some(name) = arg0.expect_symbol_or_existing_to_str(vm, globals)? else {
        return Ok(Value::nil());
    };
    let inherit = arg1.is_none() || arg1.unwrap().as_bool();
    let module = globals.store.get_module(cbase);
    super::module::autoload_query_on(globals, module, name, inherit)
}

/// The caller's cbase for `Kernel#autoload` / `#autoload?`: the class a
/// `def` there would define into (`Executor::def_scope`).
fn kernel_cbase(vm: &Executor, globals: &Globals) -> ClassId {
    let caller = vm.def_scope_caller(globals);
    match vm.def_scope(globals, caller.lfp()).context {
        DefinitionContext::Class(class_id) => class_id,
        DefinitionContext::Receiver(receiver) => receiver.class(),
    }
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
fn eval(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<Value> {
    let src_encoding = crate::builtins::eval_src_encoding(arg0);
    let expr = crate::builtins::eval_source_bytes(vm, globals, arg0)?;
    let cfp = vm.cfp();
    let caller_cfp = cfp.prev().unwrap();
    // The eval body is anchored to the Ruby scope that *wrote* the
    // call — its locals and its lexical nesting — which is not the
    // immediate caller when we were reached through a builtin
    // (`send`, a Rust helper, mspec, …). The location below still
    // comes from the immediate caller, whose pc we were handed.
    let outer_cfp = caller_cfp.nearest_ruby_frame();
    let fname = if let Some(f) = arg2 {
        crate::builtins::eval_file_name(vm, globals, f)?
    } else {
        crate::builtins::default_eval_file_name(globals, caller_cfp, pc)
    };
    let lineno: i64 = if let Some(l) = arg3 {
        l.num2long(vm, globals)?
    } else {
        1
    };
    if let Some(bind) = arg1
        && !bind.is_nil()
    {
        let binding = if let Some(b) = Binding::try_new(bind) {
            b
        } else {
            return Err(MonorubyErr::typeerr("Binding expected"));
        };
        let script = tracepoint::eval_script(globals, arg0, &expr);
        let compiled = globals.compile_script_binding(expr, fname, binding, lineno, src_encoding);
        // The source's warnings, whether it compiled or not: CRuby
        // prints them before it raises the SyntaxError of a source.
        vm.flush_compile_warnings_with(globals, compiled)
            .map_err(downgrade_eval_fatal)?;
        if let Some(script) = script {
            tracepoint::script_compiled(vm, globals, script, binding.func_id())?;
        }
        vm.invoke_binding(globals, binding.binding().unwrap())
    } else {
        crate::codegen::runtime::convert_frame_for_capture(vm, cfp, outer_cfp)?;
        let script = tracepoint::eval_script(globals, arg0, &expr);
        let fid = globals.compile_script_eval(expr, fname, outer_cfp, None, lineno, src_encoding);
        let fid = vm
            .flush_compile_warnings_with(globals, fid)
            .map_err(downgrade_eval_fatal)?;
        if let Some(script) = script {
            tracepoint::script_compiled(vm, globals, script, Some(fid))?;
        }
        let proc = ProcData::new(outer_cfp.lfp(), fid);
        // The eval body gets toggles of its own, so that a `private` or
        // `module_function` in it does not leak to the surrounding
        // class/module body.
        let scope = ScopeWord::eval_in(&vm.def_scope(globals, outer_cfp.lfp()));
        // `self` inside the eval is the *receiver* of the eval call — for
        // the ordinary private spelling that is the caller's self, but
        // `Kernel.eval("self")` evaluates with self == Kernel (CRuby).
        vm.invoke_block_with_self(globals, &proc, lfp.self_val(), scope, &[], None)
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
fn system(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest_: Array,
) -> Result<Value> {
    let mut argv: Vec<Value> = rest_.iter().copied().collect();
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
    let (raw, status_obj) = crate::builtins::process::system_wait(vm, globals, pid as i32)?;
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
        let (program, enc) = spec.program_display();
        return Err(MonorubyErr::runtimeerr("").showing(
            &globals.store,
            &format!("Command failed with {detail}: "),
            program,
            enc,
            "",
        ));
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
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let args: Vec<Value> = rest.iter().copied().collect();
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
            // What the block raised goes no further than this frame, but
            // its backtrace is the whole stack of the raise, as that of an
            // error that unwinds to the top is: this method and its
            // callers (#3358).
            let res = match res {
                Err(mut err) if err.is_traced() => {
                    push_builtin_trace(vm, globals, &mut err, lfp.func_id());
                    vm.set_error(err);
                    vm.complete_backtrace_for_rescue(globals);
                    Err(vm.take_error())
                }
                res => res,
            };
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
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let args: Vec<Value> = rest.iter().copied().collect();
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
fn command(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // Only a String is a command here (an Array or a Hash would be read
    // as `spawn`'s `[command, argv0]` and env forms), converted once.
    // (With its encoding, which decides what a NUL in it is.)
    let cmd = arg0.coerce_to_rstring(vm, globals)?.as_val();
    crate::scheduler::clear_last_status(vm);
    let spec = vm.with_temp_scope(|vm| {
        vm.temp_push(cmd);
        crate::builtins::spawn::parse_spawn_args(vm, globals, &[cmd])
    })?;
    let (pid, reader, _) = crate::builtins::spawn::do_popen(vm, globals, &spec, true, false)?;
    // Reading lasts as long as the child writes, so it runs with the GVL
    // released, and the other threads of this process keep running.
    // (`readable` was asked for, so there is a read end.)
    let mut reader = reader.map(std::fs::File::from);
    let mut bytes = vec![];
    let output = loop {
        let res: std::io::Result<()> = crate::scheduler::without_gvl(vm, || {
            use std::io::Read;
            let Some(reader) = reader.as_mut() else {
                return Ok(());
            };
            // One `read(2)` at a time rather than `read_to_end`, which
            // swallows `EINTR`: a signal has to end this region.
            let mut buf = [0u8; 16 * 1024];
            loop {
                match reader.read(&mut buf)? {
                    0 => return Ok(()),
                    n => bytes.extend_from_slice(&buf[..n]),
                }
            }
        });
        match res {
            // A signal: the poll point converts it and the read goes
            // on, unless it raised — the child is then left to itself,
            // as CRuby leaves it (`rb_f_backquote` has no `ensure`).
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {
                crate::scheduler::after_eintr(vm, globals)?;
            }
            res => break res.map(|()| std::mem::take(&mut bytes)),
        }
    };
    drop(reader);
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
            ))
            .quoting(&globals.store, v))
        }
    }
}

///
/// [https://docs.ruby-lang.org/ja/latest/method/Kernel/m/sleep.html]
#[monoruby_builtin]
fn sleep(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let now = std::time::Instant::now();
    // In a non-blocking fiber with a fiber scheduler installed, delegate to
    // the scheduler's `kernel_sleep` hook (CRuby's fiber-scheduler
    // protocol); the hook decides how (and whether) to wait.
    if !vm.is_fiber_blocking()
        && let Some(scheduler) = crate::builtins::thread_fiber_scheduler(vm)
    {
        let args: Vec<Value> = arg0.into_iter().collect();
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
    sleep_thread(vm, globals, arg0.filter(|v| !v.is_nil()))?;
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
    // The interval is converted, and refused, before anything waits.
    let dur = match sec {
        Some(sec) => Some(time_interval(vm, globals, sec)?),
        None => None,
    };
    // One wait whether or not other threads exist: the scheduler's park.
    // It releases the GVL for the others, and on the main thread it is
    // the wait a signal ends at once — whenever the signal arrives, also
    // between the park's look at the pending signals and its poll, where
    // an `EINTR` never comes (#2816: this used to be a `nanosleep` of
    // its own on a lone thread, and a forked child inside `sleep 5`
    // slept on through a `SIGTERM` and exited 0). A trap handler runs
    // inside the wait and the sleep goes on for the rest of its time; a
    // converted `SignalException` ends it. Without a duration the lone
    // thread waits for exactly that, as CRuby's argument-less `sleep`
    // does.
    let (_, woken) = crate::scheduler::sleep_woken(vm, globals, dur)?;
    Ok(woken)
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
    _: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let msg = if let Some(arg0) = arg0_ {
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
    _: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let status = if let Some(arg0) = arg0_ {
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
    _: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let status = if let Some(arg0) = arg0_ {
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
fn warn(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
    #[kw] _uplevel: Option<Value>,
    #[kw] _category: Option<Value>,
) -> Result<Value> {
    let message = rest.as_val();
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
    // `eval` with a binding (and no explicit filename) yields a
    // synthetic "(eval at ...)" source; there is no directory. Any other
    // name is taken as a path, "(irb)" too (#3191).
    if is_made_up_eval_name(path) {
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
    let Some((home, name)) = caller.lfp().enclosing_method(&globals.store) else {
        return Ok(Value::nil());
    };
    // One block behind several methods: which one runs, the way it was
    // entered says.
    let name = if globals.store[home.func_id()].has_several_proc_methods() {
        crate::codegen::runtime::method_original_name(vm, globals, caller, home).unwrap_or(name)
    } else {
        name
    };
    Ok(Value::symbol(name))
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
        entry.original_name() == def_name
            || entry.func_id().is_some_and(|fid| {
                // A `define_method` runs in a frame of the block.
                fid == running || store[fid].proc_method_body() == Some(running)
            })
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
        if store.is_object_send(caller_fid) || store.is_public_send(caller_fid) {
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
    let Some((site_id, opcode)) = call_site_at(store, iseq_id, method_cfp) else {
        return direct(block_symbol()?);
    };
    let site = &store[site_id];
    if matches!(opcode, Some(Opcode::YieldSimple | Opcode::Yield)) {
        return direct(block_symbol()?);
    }
    let Some(name) = site.name else {
        // `super` looks the method it is written in up again, by the
        // original name of the entry that method was called through (its
        // definition name, unless it is a core twin: `collect_concat`
        // running `flat_map`'s body supers to `collect_concat`, #2282).
        let (outer, def_name) = caller.lfp().enclosing_method(store)?;
        let name = method_frame(caller, outer)
            .and_then(|f| called_entry(store, f, outer.self_val(), def_name))
            .map_or(def_name, |(_, entry)| entry.original_name());
        return Some(Dispatched { name, via_super: true });
    };
    // A `Method#call` (or `#[]` / `#===`) the JIT compiled in place: the
    // Method is the call's receiver, written back to the caller's frame.
    let running = method_cfp.lfp().func_id();
    if let Some(m) = runtime::called_method_object(store, site_id, caller_lfp)
        && m.as_method().method_missing_name().is_none()
        && let fid = m.as_method().func_id()
        && (fid == running || store[fid].proc_method_body() == Some(running))
    {
        return direct(m.as_method().lookup_name(store));
    }
    if store.is_object_send(running) {
        return direct(name);
    }
    // Through a `send` the JIT compiled in place, or as the site says.
    let self_val = method_cfp.lfp().self_val();
    direct(runtime::called_name(store, site_id, caller_lfp, self_val).unwrap_or(name))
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
    native_called_entry(&globals.store, vm.cfp(), self_val)
        .map_or(def_name, |(_, entry)| entry.original_name())
}

/// [`called_entry`] for a native frame: how the builtin (or the C function
/// of an extension) running in `cfp` was dispatched, and the entry it went
/// through.
///
/// Identity by `FuncId`, not by `original_name`: a builtin's aliases
/// are separate entries that each record their *own* name there
/// (`[1, 2].method(:select).original_name` is `:select`), so only the
/// shared body says the dispatch really reached this frame.
fn native_called_entry(
    store: &Store,
    cfp: Cfp,
    self_val: Value,
) -> Option<(Dispatched, MethodTableEntry)> {
    let dispatched = dispatched_name(store, cfp)?;
    let running = cfp.lfp().func_id();
    let entry = resolves_to_frame(store, dispatched, self_val, running, |entry| {
        entry.func_id() == Some(running)
    })?;
    Some((dispatched, entry))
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
    // Noted when a Proc or a Binding captured the method's frame: the method
    // may have returned.
    if let Some(caller) = calling_ruby_frame(vm)
        && let Some((home, _)) = caller.lfp().enclosing_method(&globals.store)
        && let Some(name) = home.callee_name()
    {
        return Ok(Value::symbol(name));
    }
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
/// re-expands, for several keys at once.
/// `stub/monoruby_hooks/rbconfig_rebase.rb` rebases the vendored
/// snapshot's directories with it (#2354) and `builtins/capi_config.rb`
/// sets the C API layer's keys; the walk is here because in Ruby it cost
/// as much as the rest of the rebase together.
#[monoruby_builtin]
fn rbconfig_dependents(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let config = arg0.expect_hash_ty(&globals.store)?;
    let mut seen: std::collections::HashSet<String> = Default::default();
    let mut work: Vec<String> = vec![];
    for k in arg1.expect_array_ty(&globals.store)?.iter() {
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
    let Some((outer, name)) = caller.lfp().enclosing_method(&globals.store) else {
        return Value::nil();
    };
    let frame = method_frame(caller, outer);
    // Dispatched by the definition's own name: the entry it went through
    // is the definition, whose original name is that name, and `pick`
    // answers it either way. No lookup is needed to see that, unless some
    // entry holds a definition's name over another original name
    // (`alias map collect`, `collect` being a core twin).
    if !globals.store.definition_name_aliased()
        && let Some(f) = frame
        && let Some(d) = dispatched_name(&globals.store, f)
        && d.name == name
        && !d.via_super
    {
        return Value::symbol(name);
    }
    let called = frame.and_then(|f| called_entry(&globals.store, f, outer.self_val(), name));
    Value::symbol(called.map_or(name, pick))
}

///
/// `(method_id, callee_id)` of the method running in the frame `cfp`, a
/// native or a Ruby one (`TracePoint#method_id` / `#callee_id`, the C
/// API's `rb_frame_callee`). `None` outside a method.
///
pub(crate) fn frame_method_names(store: &Store, cfp: Cfp) -> Option<(IdentId, IdentId)> {
    let lfp = cfp.lfp();
    let (name, called) = if lfp.meta().is_native() {
        (
            store[lfp.func_id()].name()?,
            native_called_entry(store, cfp, lfp.self_val()),
        )
    } else {
        let (outer, name) = lfp.enclosing_method(store)?;
        let called =
            method_frame(cfp, outer).and_then(|f| called_entry(store, f, outer.self_val(), name));
        if called.is_none()
            && let Some(callee) = outer.callee_name()
        {
            return Some((name, callee));
        }
        (name, called)
    };
    Some(called.map_or((name, name), |(dispatched, entry)| {
        (entry.original_name(), dispatched.name)
    }))
}

/// The name the Ruby method whose frame is *home* was called by, if it is
/// not the method's own: *caller* is that frame or, for a block, one called
/// from it. `None` as well when it cannot be told.
pub(crate) fn called_by_other_name(store: &Store, caller: Cfp, home: Lfp) -> Option<IdentId> {
    let (_, name) = home.enclosing_method(store)?;
    let frame = method_frame(caller, home)?;
    if dispatched_name(store, frame)?.name == name {
        return None;
    }
    let (dispatched, _) = called_entry(store, frame, home.self_val(), name)?;
    Some(dispatched.name)
}

/// The name the native method running in `cfp` was called by: the second of
/// [`frame_method_names`], which asks for the entry only when it can change
/// the answer. A dispatch by the function's own name answers that name,
/// whether or not the entry is the frame's.
pub(crate) fn native_callee_name(store: &Store, cfp: Cfp) -> Option<IdentId> {
    let name = store[cfp.lfp().func_id()].name()?;
    if dispatched_name(store, cfp).is_none_or(|dispatched| dispatched.name == name) {
        return Some(name);
    }
    frame_method_names(store, cfp).map(|(_, callee)| callee)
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
fn catch_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let tag = match arg0 {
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
fn throw_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    tag: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let value = arg1.unwrap_or(Value::nil());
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
fn dlopen(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    // see: https://github.com/ruby/fiddle/blob/2b3747e919df5d044c835cbbb27ebf9e27df74f9/ext/fiddle/handle.c#L136
    let flags = if let Some(arg1) = arg1_ {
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
        //
        // The text is kept for `___dlerror`, which those wrappers put in
        // their message: the ffi gem reads the path of a linker script
        // (`libm.so` on glibc: "invalid ELF header") out of it.
        // SAFETY: `dlerror` answers NULL or a NUL-terminated string that
        // is valid until the next `dl*` call of this thread.
        let msg = unsafe {
            let err = libc::dlerror();
            (!err.is_null()).then(|| std::ffi::CStr::from_ptr(err).to_bytes().to_vec())
        };
        LAST_DLERROR.with(|e| *e.borrow_mut() = msg);
        return Ok(Value::nil());
    }
    Ok(Value::integer(handle as usize as i64))
}

thread_local! {
    /// What `dlerror()` said about this thread's last failed `___dlopen`.
    static LAST_DLERROR: std::cell::RefCell<Option<Vec<u8>>> =
        const { std::cell::RefCell::new(None) };
}

///
/// Fiddle.___dlerror
///
/// - ___dlerror -> String | nil
///
/// `dlerror()`'s message for the last `___dlopen` of this thread that
/// failed, or nil.
#[monoruby_builtin]
pub(crate) fn dlerror(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(LAST_DLERROR.with(|e| match &*e.borrow() {
        Some(msg) => Value::string_from_vec(msg.clone()),
        None => Value::nil(),
    }))
}

///
/// Kernel.#___dlsym
///
/// - dlsym(handle, name) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Fiddle=3a=3aHandle/s/=5b=5d.html]
#[monoruby_builtin]
fn dlsym(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0_: Value,
    arg1_: Value,
) -> Result<Value> {
    // see: https://github.com/ruby/fiddle/blob/2b3747e919df5d044c835cbbb27ebf9e27df74f9/ext/fiddle/handle.c#L136
    let arg0 = if arg0_.is_nil() {
        0
    } else {
        arg0_.expect_integer(globals)?
    };
    let arg1 = arg1_.expect_string(globals)?;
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
fn dlcall(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
    arg3: Value,
) -> Result<Value> {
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
    let ptr = arg0.expect_integer(globals)? as usize;
    let args = arg1.expect_array_ty(globals)?;
    let args_type = arg2.expect_array_ty(globals)?;
    let ret_type = arg3.expect_integer(globals)?;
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
fn malloc(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let size = arg0.expect_integer(globals)? as usize;
    let clear = if let Some(clear) = arg1 {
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
fn memcpyv(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
) -> Result<Value> {
    let dest = arg0.expect_integer(globals)? as *mut u8;
    let value = arg1.expect_integer(globals)?;
    let n = arg2.expect_integer(globals)? as usize;
    unsafe { libc::memcpy(dest as _, &value as *const i64 as _, n) };
    Ok(arg0)
}

///
/// Kernel.#___read_memory
///
/// - read_memory(ptr, length)
///
#[monoruby_builtin]
fn read_memory(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let ptr = arg0.expect_integer(globals)? as *mut u8;
    let len = arg1.expect_integer(globals)? as usize;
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
    #[variadic] args: &[Value],
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr("no method name given"));
    }
    let receiver = lfp.self_val();
    let method = send_method_name(vm, globals, receiver, args, |_, _| false)?;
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
    // (`Executor::public_funcall_refinements`) and, unlike
    // `Kernel#public_send`, applies the ordinary protected rule: the
    // `self` of the frame that makes the call — the core method's, so
    // the receiver of `inject` for `Enumerable#inject(:name)` — may call
    // a protected method of its own kind (#2654).
    let by_core = vm.called_by_core();
    let set = if by_core {
        vm.public_funcall_refinements(globals, receiver, method)
    } else {
        vm.ruby_level_refinements(globals)
    };
    let class_id = receiver.class();
    if let Some(entry) = globals
        .store
        .check_method_with_refinements(class_id, method, set)
        && match entry.visibility() {
            Visibility::Private => true,
            Visibility::Protected => {
                !by_core || {
                    // `called_by_core` saw the caller's frame.
                    let caller_self = vm.cfp().prev().unwrap().lfp().self_val();
                    !Executor::protected_callable_from(globals, &entry, caller_self)
                }
            }
            _ => false,
        }
    {
        let mut mm_args = Vec::with_capacity(args.len());
        mm_args.push(Value::symbol(method));
        mm_args.extend_from_slice(&args[1..]);
        vm.reset_method_missing_vcall_in(method, set);
        return vm.invoke_method_inner(
            globals,
            IdentId::METHOD_MISSING,
            receiver,
            &mm_args,
            lfp.block(),
            forwarded_kw_hash(kw),
        );
    }
    vm.invoke_method_in(
        globals,
        method,
        receiver,
        &args[1..],
        lfp.block(),
        forwarded_kw_hash(kw),
        true,
        set,
    )
}

/// The keyword arguments `public_send` / `send` forward: the trailing
/// Hash the call site collected, dropped when empty so the callee does
/// not see an empty keyword split.
fn forwarded_kw_hash(kw: Option<Value>) -> Option<Hashmap> {
    if let Some(kw) = kw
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
    #[variadic] args: &[Value],
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr("no method name given"));
    }
    if let Some(name) = args[0].try_symbol()
        && let Some((false, callid)) = crate::codegen::runtime::entered_by(globals, vm.cfp())
    {
        globals.store.note_symbol_send(callid, name);
    }
    let receiver = lfp.self_val();
    // Whether this `send` was itself written as a function call; a
    // caller that cannot be read (`Method#call`, an extension) is
    // `rb_f_send`, which is one.
    let method = send_method_name(vm, globals, receiver, args, |vm, globals| {
        crate::codegen::runtime::entered_by(globals, vm.cfp())
            .is_none_or(|(_, callid)| globals.store[callid].is_func_call())
    })?;
    let kw = forwarded_kw_hash(kw);
    // Under the refinements of the scope that wrote the `send`, which
    // Ruby 4.0 has it honour.
    let set = vm.caller_refinements(globals);
    match vm.find_method_in(globals, receiver, method, true, set) {
        Ok(func_id) => vm.invoke_func_named(
            globals,
            func_id,
            method,
            receiver,
            &args[1..],
            lfp.block(),
            kw,
        ),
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
            set,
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
    ctx: &JitContext,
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
    // `o.send` with nothing to take the method name from can only raise.
    // The builtin raises it; the inline path below reads the name from the
    // first argument slot and counts the callee's arguments as
    // `pos_num - 1` (#2821).
    if no_splat && callsite.pos_num == 0 {
        return false;
    }

    state.write_back_recv_and_callargs(ir, callsite);
    let using_fpr = state.get_using_fpr(ir);
    let dst = callsite.dst;
    let evict = state.inline_call_prologue(ir, dst);
    let error = ir.new_error(state);
    let call_site_pc = state.pc().as_ptr() as u64;
    // A send to `self` (`send(:name, ...)` inside the class itself): its class is the
    // unit's, so the inline cache's class check needs no call to read it.
    // Only `self`: a polymorphic dispatch arm may cover several receiver
    // classes, so this generator may not take the class from the state.
    let recv_class = (callsite.recv == SlotId::self_()).then(|| ctx.self_class());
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
            recv_class,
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
fn extend(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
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
            ))
            .quoting(&globals.store, *v));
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
fn is_a(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let class = arg0.expect_class_or_module(&globals.store)?.id();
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
    } else if class_predicate_under_set_guard(state, ir, ctx, recv, dst, answer) {
        true
    } else {
        // No class to answer for: a multi-class dispatch arm, a set with
        // a member the compile-time walk cannot answer for, or the
        // residual of a receiver dispatch, where all that is known is
        // that the receiver resolves the name to this method. Ask the
        // receiver's class at run time, as `Klass === v` does: any Value,
        // in any representation.
        if let Some(dst) = dst {
            ctx.kind_of_any_class(state, ir, dst, recv, target_id);
        }
        true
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
fn to_enum(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[rest] args: Array,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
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
    let kw = kw_rest
        .filter(|v| v.try_hash_ty().is_some_and(|h| !h.is_empty()))
        .map(Hashmap::new);
    vm.generate_enumerator_with_kw_and_size(method, lfp.self_val(), args, kw, pc, size)
}

///
/// ### Kernel#__sized_enum (internal)
///
/// - __sized_enum(method, size, *args) -> Enumerator
///
/// `to_enum(method, *args) { size }` for the iterators written in Ruby,
/// without the block: CRuby's `RETURN_SIZED_ENUMERATOR`. *size* is
///
/// - a Symbol: the method of the receiver that answers the size, called
///   when `Enumerator#size` is asked for (`__sized_enum(:each, :__size)`);
/// - nil: no size;
/// - anything else: the size itself.
///
/// A block would cost a Proc and move the calling builtin's frame to the
/// heap for every Enumerator, to serve a `size` that is seldom asked for
/// (#2649). Unlike `to_enum`, it is not looked up on the receiver again:
/// a class's own `to_enum` is not what its inherited iterators answer
/// with (nor is it in CRuby), `Enumerator::Lazy` aside, which overrides
/// this method as CRuby special-cases it.
#[monoruby_builtin]
fn sized_enum(
    vm: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    method: Value,
    size: Value,
    #[variadic] args: &[Value],
) -> Result<Value> {
    let size = match size.try_symbol() {
        Some(name) => EnumSize::Method(name),
        None if size.is_nil() => EnumSize::Unknown,
        None => EnumSize::Fixed(size),
    };
    builtin_enumerator(vm, lfp, pc, method, size, args)
}

///
/// ### Kernel#__sized_enum_by_args (internal)
///
/// - __sized_enum_by_args(method, size_method, *args) -> Enumerator
///
/// [`sized_enum`] for a size that depends on the arguments: the method
/// named *size_method* is called with the Enumerator's arguments, as
/// CRuby's size functions are (`__sized_enum_by_args(:each_slice,
/// :__each_slice_size, n)`).
#[monoruby_builtin]
fn sized_enum_by_args(
    vm: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    method: Value,
    size: Value,
    #[variadic] args: &[Value],
) -> Result<Value> {
    let Some(name) = size.try_symbol() else {
        return Err(MonorubyErr::typeerr(
            "__sized_enum_by_args: the size method must be a Symbol",
        ));
    };
    builtin_enumerator(vm, lfp, pc, method, EnumSize::MethodWithArgs(name), args)
}

///
/// ### Kernel#__sized_enum_with (internal)
///
/// - __sized_enum_with(method, size_method, args) -> Enumerator
///
/// [`sized_enum`] with the arguments in the Array a `ruby2_keywords`
/// method gathered them in, so that keywords are recorded as keywords
/// (`rb_enumeratorize_with_size_kw`).
#[monoruby_builtin]
fn sized_enum_with(
    vm: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    method: Value,
    size: Value,
    args: Value,
) -> Result<Value> {
    let Some(name) = size.try_symbol() else {
        return Err(MonorubyErr::typeerr(
            "__sized_enum_with: the size method must be a Symbol",
        ));
    };
    let args = args.as_array();
    let (args, kw) = super::enumerator::split_keywords(&args);
    builtin_enumerator_kw(vm, lfp, pc, method, EnumSize::Method(name), args, kw)
}

fn builtin_enumerator(
    vm: &mut Executor,
    lfp: Lfp,
    pc: BytecodePtr,
    method: Value,
    size: EnumSize,
    args: &[Value],
) -> Result<Value> {
    builtin_enumerator_kw(vm, lfp, pc, method, size, args, None)
}

fn builtin_enumerator_kw(
    vm: &mut Executor,
    lfp: Lfp,
    pc: BytecodePtr,
    method: Value,
    size: EnumSize,
    args: &[Value],
    kw_args: Option<Hashmap>,
) -> Result<Value> {
    let Some(method) = method.try_symbol() else {
        return Err(MonorubyErr::typeerr(
            "__sized_enum: the method must be a Symbol",
        ));
    };
    vm.generate_enumerator_inner(
        ENUMERATOR_CLASS,
        method,
        lfp.self_val(),
        args.to_vec(),
        kw_args,
        pc,
        size,
    )
}

///
/// ### Kernel#dup
///
/// - dup -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn dup(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    dup_object(vm, globals, lfp.self_val())
}

/// Keep Kernel as the method owner. Only specialize an exact String:
/// subclasses and singleton classes need dup_object's class and hook logic.
fn string_dup_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    use crate::codegen::jitgen::deopt_log::DeoptCause;

    let site = &store[callid];
    if !matches!(recv_class, Some(CachedClass::STRING)) || !site.is_simple() || site.pos_num != 0 {
        return false;
    }
    state.load(ir, site.recv, GP::Rdx);
    let using_fpr = state.get_using_fpr(ir);
    let deopt = ir.new_deopt(state);
    ir.inline(move |r#gen, _, labels, _| {
        let exit = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdx));
        r#gen.emit_string_dup(using_fpr, &exit);
    });
    state.def_reg2acc_class(ir, GP::Rax, site.dst, STRING_CLASS);
    true
}

/// Ordinary bare Strings and allocator refills. As in dup_object, a bare
/// String runs no copy hooks and does not inherit finalizers.
pub(crate) extern "C" fn dup_bare_string(receiver: Value) -> Value {
    debug_assert!(is_bare_string(receiver));
    receiver.dup()
}

/// `Kernel#dup` for a class with a faster `dup` of its own for the plain
/// receiver (`Hash#dup`): the receivers that are not plain are handed
/// here. Out of line, so that the fast path does not carry this body.
#[inline(never)]
pub(super) fn dup_generic(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
) -> Result<Value> {
    dup_object(vm, globals, self_val)
}

/// `Kernel#dup` of *self_val* (CRuby's `rb_obj_dup`).
#[inline(always)]
fn dup_object(vm: &mut Executor, globals: &mut Globals, self_val: Value) -> Result<Value> {
    if let Some(module) = self_val.is_class_or_module() {
        let copy = copy_class_or_module(globals, module)?;
        run_class_copy_hook(vm, globals, copy, self_val, IdentId::INITIALIZE_DUP, None)?;
        return Ok(copy);
    }
    refuse_uncopyable(globals, self_val)?;
    let mut copy = self_val.dup();
    // `dup` yields an instance of the receiver's *real* class: the
    // singleton class and its contents (methods, constants) are not
    // carried over — only `clone` copies them (CRuby semantics).
    let real = self_val.real_class(&globals.store).id();
    if copy.class() != real {
        copy.change_class_fresh(real);
        globals.store.relayout_ivars(copy, self_val.class());
    }
    // The copy inherits the receiver's finalizers (`rb_gc_copy_finalizer`)
    // — except from a bare String, one of class String with no instance
    // variables, which CRuby's `rb_str_dup_m` copies on a path of its own
    // that leaves them behind.
    if FinalizerTable::marked(self_val) && !is_bare_string(self_val) {
        globals.finalizers.copy(self_val, copy);
    }
    // When the class uses the default (no-op) copy hooks, skip the hook
    // dispatch entirely and return the raw shallow copy — `dup` always
    // produces a same-class copy, so the default `initialize_copy`
    // validation would always pass. This is the hot path for
    // `String#dup`, `Object#dup`, … (CRuby skips it the same way).
    // A bare String never runs one, whatever `String#initialize_copy`
    // has become: it is copied by `rb_str_dup_m` itself.
    let version = Globals::class_version();
    // (`real` is the copy's class by now.)
    if let Some(frozen) = globals.store.default_copy_hooks(real, version) {
        // `Data#initialize_copy` would have frozen it.
        if frozen {
            copy.set_frozen();
        }
        return Ok(copy);
    }
    if is_bare_string(self_val) {
        return Ok(copy);
    }
    // Run the `initialize_dup` hook (default validates; a subclass may
    // override it). Root `copy` across the dispatch (it allocates).
    blank_before_copy_hooks(&mut copy);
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

/// Empty the shallow copy of a String, an Array, a Hash, a Set, a Range,
/// a Struct, a Data, a Time or a Regexp that is about to be handed to
/// copy hooks of the program's. CRuby allocates the copy (`rb_obj_alloc`:
/// `""` in BINARY, `[]`, `{}` with no default, an empty Set, `nil..nil`,
/// a Struct or a Data whose members are all `nil`, an uninitialized Time
/// or Regexp) and leaves its contents to
/// `initialize_copy`, which is `replace` in the first four classes and
/// takes the members over in the others: a hook that does not reach it
/// by `super` has an empty copy, and one that does sees it empty until
/// then. The instance variables are copied before the hooks, there as
/// here.
fn blank_before_copy_hooks(copy: &mut Value) {
    match copy.ty() {
        Some(ObjTy::ARRAY) => copy.as_array().clear(),
        Some(ObjTy::HASH) => copy
            .as_hash()
            .replace_inner(HashmapInner::new(RubyMap::default())),
        Some(ObjTy::STRING) => *copy.as_rstring_inner_mut() = RStringInner::bytes(&[]),
        Some(ObjTy::RANGE) => *copy.as_range_mut() = RangeInner::new_uninit(),
        Some(ObjTy::STRUCT) => copy.clear_struct_slots(),
        Some(ObjTy::TIME) => *copy.as_time_mut() = TimeInner::uninitialized(),
        Some(ObjTy::REGEXP) => *copy.as_regexp_inner_mut() = RegexpInner::uninitialized(),
        _ => {}
    }
}

/// The copy of a class or a module that `dup` and `clone` start from.
/// `delegate.rb` relies on its having tables of its own: it dups Kernel,
/// strips a few methods, then includes the dup.
fn copy_class_or_module(globals: &mut Globals, module: Module) -> Result<Value> {
    if module.id() == BASIC_OBJECT_CLASS {
        return Err(MonorubyErr::typeerr("can't copy the root class"));
    }
    if module.is_singleton().is_some() {
        return Err(MonorubyErr::typeerr("can't copy singleton class"));
    }
    let copy = globals.duplicate_module(module.id())?.as_val();
    globals.finalizers.copy(module.as_val(), copy);
    Ok(copy)
}

/// Run `hook`, `initialize_dup` or `initialize_clone`, on the *copy* of
/// the class or module *original*, unless nobody has redefined the hooks.
fn run_class_copy_hook(
    vm: &mut Executor,
    globals: &mut Globals,
    copy: Value,
    original: Value,
    hook: IdentId,
    kw: Option<Hashmap>,
) -> Result<()> {
    let version = Globals::class_version();
    if globals
        .store
        .uses_default_copy_hooks(copy.class(), version)
    {
        return Ok(());
    }
    // The class table keeps `copy` alive.
    vm.invoke_method_inner(globals, hook, copy, &[original], None, kw)?;
    Ok(())
}

/// The keywords `clone` passes `initialize_clone`: `freeze:`, when it was
/// given one.
fn clone_hook_keywords(
    vm: &mut Executor,
    globals: &mut Globals,
    freeze_arg: Option<Value>,
) -> Result<Option<Hashmap>> {
    let Some(v) = freeze_arg else {
        return Ok(None);
    };
    let mut map = RubyMap::default();
    map.insert(Value::symbol(IdentId::get_id("freeze")), v, vm, globals)?;
    Ok(Some(Hashmap::new(Value::hash(map))))
}

/// CRuby's `BARE_STRING_P`: a String of class `String` itself that has no
/// instance variables.
fn is_bare_string(val: Value) -> bool {
    val.class() == STRING_CLASS
        && val
            .try_rvalue()
            .is_some_and(|rv| rv.ty() == ObjTy::STRING && !rv.has_var_table())
}

/// A plain object of a class with no allocator — an `Encoding` — cannot
/// be copied: CRuby's `rb_obj_dup` allocates the copy through the class
/// and fails there. The types with a representation of their own are
/// copied by that representation whether or not their class allocates,
/// except the two CRuby has no allocator for: an
/// `Enumerator::ArithmeticSequence` and a `Thread` (#1624, #1643).
/// monoruby's `Thread` keeps an allocator for the inert shells
/// `Process.detach` builds, so it is named here rather than looked up.
///
/// An uninitialized Time or Regexp cannot be copied either: that is its
/// `initialize_copy` refusing it, so only where the hooks are the default
/// ones, which the copy is made without.
fn refuse_uncopyable(globals: &Globals, val: Value) -> Result<()> {
    let refused = match val.ty() {
        Some(ObjTy::TIME) if !val.as_time().is_initialized() => {
            return refuse_uninitialized(globals, val, val.get_real_class_name(&globals.store));
        }
        Some(ObjTy::REGEXP) if !val.as_regexp_inner().initialized() => {
            return refuse_uninitialized(globals, val, "Regexp".to_string());
        }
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
        return Err(
            MonorubyErr::typeerr(format!("allocator undefined for {name}"))
                .quoting_classes(&globals.store, &[class_id]),
        );
    }
    Ok(())
}

/// [`refuse_uncopyable`] for a Time or a Regexp that is uninitialized.
#[cold]
fn refuse_uninitialized(globals: &Globals, val: Value, what: String) -> Result<()> {
    let class_id = val.class();
    if globals
        .store
        .uses_default_copy_hooks(class_id, Globals::class_version())
    {
        return Err(MonorubyErr::typeerr(format!("uninitialized {what}")));
    }
    Ok(())
}

///
/// ### Kernel#clone
///
/// - clone -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn clone_val(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[kw(freeze)] freeze_arg: Option<Value>,
) -> Result<Value> {
    clone_object(vm, globals, lfp.self_val(), freeze_arg)
}

///
/// ### Proc#clone, Method#clone, UnboundMethod#clone, Binding#clone
///
/// - clone -> object
///
/// `Kernel#clone` without its `freeze:`: CRuby gives these four classes
/// a `clone` and a `dup` of their own (`proc_clone`, `method_clone`,
/// `binding_clone`, …), which take no argument and otherwise do what
/// Kernel's do — the singleton class and the frozen state carried over,
/// `initialize_clone` run.
#[monoruby_builtin]
fn clone_no_freeze(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    clone_object(vm, globals, lfp.self_val(), None)
}

/// Give *class_id* a `clone` and a `dup` of its own, of arity 0
/// ([`clone_no_freeze`], and `Kernel#dup`'s function under a method
/// entry of the class).
pub(super) fn define_own_clone_and_dup(globals: &mut Globals, class_id: ClassId) {
    globals.define_builtin_func(class_id, "clone", clone_no_freeze, 0);
    globals.define_builtin_func(class_id, "dup", dup, 0);
}

/// `Kernel#clone` for a class with a faster `clone` of its own for the
/// plain call (`Array#clone`, `Hash#clone`): the rest is handed here —
/// a `freeze:`, a receiver with a singleton class. Out of line, so that
/// the fast path does not carry this body.
#[inline(never)]
pub(super) fn clone_generic(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    freeze_arg: Option<Value>,
) -> Result<Value> {
    clone_object(vm, globals, self_val, freeze_arg)
}

/// `Kernel#clone` of *self_val* (CRuby's `rb_obj_clone2`), *freeze_arg*
/// being the `freeze:` keyword.
#[inline(always)]
fn clone_object(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    freeze_arg: Option<Value>,
) -> Result<Value> {
    // `freeze:` keyword (slot 0): `None` = not passed, `Some(v)` = passed
    // (including `Some(nil)`). Only nil / true / false are accepted.
    if let Some(v) = freeze_arg {
        if !(v.is_nil() || v == Value::bool(true) || v == Value::bool(false)) {
            return Err(MonorubyErr::argumenterr(format!(
                "unexpected value for freeze: {}",
                v.get_real_class_name(&globals.store)
            ))
            .quoting(&globals.store, v));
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

    if let Some(module) = self_val.is_class_or_module() {
        let mut copy = copy_class_or_module(globals, module)?;
        let kw = clone_hook_keywords(vm, globals, freeze_arg)?;
        run_class_copy_hook(vm, globals, copy, self_val, IdentId::INITIALIZE_CLONE, kw)?;
        if target_frozen {
            copy.set_frozen();
            globals.store.get_metaclass(copy.as_class_id()).as_val().set_frozen();
        }
        return Ok(copy);
    }
    refuse_uncopyable(globals, self_val)?;
    let mut copy = self_val.clone_value();
    globals.finalizers.copy(self_val, copy);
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
    let class_id = match copy.try_rvalue() {
        Some(rv) => rv.class(),
        None => copy.class(),
    };
    let target_frozen = if let Some(frozen) = globals.store.default_copy_hooks(class_id, version) {
        // `Data#initialize_copy` would have frozen it, whatever `freeze:`
        // says.
        target_frozen || frozen
    } else {
        // Run the `initialize_clone` hook. When `freeze:` was passed explicitly,
        // forward it as a keyword argument (matching CRuby), so a hook that does
        // not accept keywords raises ArgumentError. Root `copy` across the
        // dispatch (it allocates).
        blank_before_copy_hooks(&mut copy);
        let temp = vm.temp_len();
        vm.temp_push(copy);
        let kw = clone_hook_keywords(vm, globals, freeze_arg)?;
        vm.invoke_method_inner(
            globals,
            IdentId::INITIALIZE_CLONE,
            copy,
            &[self_val],
            None,
            kw,
        )?;
        vm.temp_clear(temp);
        target_frozen
    };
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
/// In the order of CRuby's `define_final` / `rb_define_finalizer`: warn
/// about a self-referencing finalizer, reject non-reference and frozen
/// objects, then a finalizer that does not answer `call`; deduplicate,
/// and record the `(object id, callable)` pair. Returns the effective
/// callable — the originally-registered one when a duplicate is given.
#[monoruby_builtin]
fn register_finalizer(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
    callable: Value,
) -> Result<Value> {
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
        vm.ruby_warn_caller(
            globals,
            "warning: finalizer references object to be finalized",
        )?;
    }
    // Immediates (Integer, Symbol, Float-flonum, nil, true, false) have
    // no stable per-object identity, so a finalizer cannot be attached.
    if obj.is_packed_value() {
        return Err(MonorubyErr::argumenterr(format!(
            "cannot define finalizer for {}",
            obj.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, obj));
    }
    // Nor to a frozen object (CRuby's `should_be_finalizable`), as for
    // `undefine_finalizer`.
    if obj.is_frozen() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, obj));
    }
    // `rb_obj_respond_to(block, idCall, TRUE)`: a private `call` counts.
    let call = Value::symbol(IdentId::get_id("call"));
    if !vm
        .invoke_method_inner(
            globals,
            IdentId::RESPOND_TO_,
            callable,
            &[call, Value::bool(true)],
            None,
            None,
        )?
        .as_bool()
    {
        return Err(MonorubyErr::argumenterr(format!(
            "wrong type argument {} (should be callable)",
            callable.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, callable));
    }
    // A finalizer `==` to one already registered for this object is
    // recorded only once; the originally-registered callable is returned.
    let existing: smallvec::SmallVec<[Value; 1]> =
        smallvec::SmallVec::from_slice(globals.finalizers.of(obj));
    for c in existing {
        if vm.eq_values_funcall(globals, c, callable)?.as_bool() {
            return Ok(c);
        }
    }
    globals.finalizers.push(obj, callable);
    Ok(callable)
}

///
/// `ObjectSpace.undefine_finalizer` registry primitive (private).
///
#[monoruby_builtin]
fn unregister_finalizer(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    // CRuby refuses to mutate the finalizer set of a frozen object.
    if obj.is_frozen() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, obj));
    }
    globals.finalizers.remove(obj);
    Ok(obj)
}

/// ### Kernel#__warn_caller (private)
///
/// `rb_warn` for Ruby-implemented builtins: emits `msg` prefixed with
/// the nearest non-internal Ruby caller's `"file:line: "`, so a warning
/// raised inside a `builtins/` method attributes to the user's call
/// site exactly like its C counterpart in CRuby.
#[monoruby_builtin]
fn warn_caller(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let msg = arg0.expect_string(&globals.store)?;
    vm.ruby_warn_caller(globals, &msg)?;
    Ok(Value::nil())
}

/// ### Kernel#__warn_deprecated_caller (private)
///
/// [`warn_caller`] for a deprecation (`rb_warn_deprecated`): in the
/// `:deprecated` category, so silent unless that is enabled.
#[monoruby_builtin]
fn warn_deprecated_caller(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let msg = arg0.expect_string(&globals.store)?;
    vm.warn_deprecated_caller(globals, &msg)?;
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
) -> Result<Value> {
    let ord = vm.cmpint(globals, arg0, arg1, arg2)?;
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
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let ord = vm.cmpint(globals, lfp.self_val(), arg0, arg1)?;
    Ok(Value::integer(ord as i64))
}

/// `Kernel#__to_int(val)`: CRuby's `rb_to_int`.
#[monoruby_builtin]
fn kernel_to_int(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(arg0.coerce_to_rstring(vm, globals)?.as_val())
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let n = arg0.expect_integer(&globals.store)? as usize;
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(match arg0.check_array_type(vm, globals)? {
        Some(ary) => ary.into(),
        None => Value::nil(),
    })
}

/// `Kernel#__check_str(val)`: CRuby's `rb_check_string_type`.
#[monoruby_builtin]
fn kernel_check_str(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(arg0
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(arg0
        .check_to_int(vm, globals)?
        .unwrap_or(Value::nil()))
}

/// `Kernel#__to_hash(val)`: CRuby's `rb_to_hash_type`.
#[monoruby_builtin]
fn kernel_to_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(arg0.coerce_to_hash(vm, globals)?.as_val())
}

/// `Kernel#__to_path(val)`: CRuby's `rb_get_path` without the NUL
/// check — `to_path` when the object has one, then `StringValue`.
#[monoruby_builtin]
fn kernel_to_path(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(arg0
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(Value::float(super::thread::num2dbl(
        vm,
        globals,
        arg0,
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    Ok(Value::bool(vm.rb_equal(globals, arg0, arg1)?))
}

/// The body of the block the method of the calling Ruby frame was given,
/// when that block is a lambda written in Ruby (`&->(a, b) { }`, a
/// `lambda { }`): the one kind of block whose parameters are bound the way
/// a method's are, where `rb_yield_force_blockarg` binds them the way a
/// block's are.
///
/// A lambda literal written as the block argument itself
/// (`select(&->(a, b) { })`) is handed over as a literal block is, without
/// a Proc; its body says what it is either way. A `Method#to_proc` or a
/// `Symbol#to_proc` body takes the one packed value whichever way it is
/// called.
fn calling_lambda_block(vm: &Executor, globals: &Globals) -> Option<FuncId> {
    let bh = vm.cfp().prev()?.lfp().yield_home().block()?;
    lambda_block_func(globals, bh)
}

/// [`calling_lambda_block`] for the block handler *bh*.
pub(super) fn lambda_block_func(globals: &Globals, bh: BlockHandler) -> Option<FuncId> {
    let func_id = match bh.try_proxy() {
        Some((func_id, _)) => func_id,
        None => bh.try_proc()?.func_id(),
    };
    let info = &globals.store[func_id];
    (info.is_iseq().is_some() && !info.is_block_style()).then_some(func_id)
}

/// The arguments that bind the parameters of the lambda *func_id* the way
/// a block of the same parameters binds the lone value *arg0*
/// (`rb_yield_force_blockarg`): its elements when it is an Array a block
/// would take one by one (`FuncInfo::spreads_lone_array`) and *arg0*
/// itself otherwise, with nil for the required parameters left over and
/// without the values past the last parameter, which a lambda would
/// refuse. Keywords are left to the call, as a block's are.
pub(super) fn blockarg_args(globals: &Globals, func_id: FuncId, arg0: Value) -> Vec<Value> {
    let info = &globals.store[func_id];
    let mut args = match arg0.try_array_ty() {
        Some(ary) if info.spreads_lone_array() => ary.to_vec(),
        _ => vec![arg0],
    };
    let min = info.min_positional_args();
    let max = info.max_positional_args();
    if args.len() < min {
        args.resize(min, Value::nil());
    } else if args.len() > max && !info.is_explicit_rest() {
        args.truncate(max);
    }
    args
}

/// What a block written in a method of `builtins/*.rb` stands in for,
/// where the method is C in CRuby and CRuby's pair yielders
/// (`Hash#each`, `Hash#any?`, `Struct#each_pair`, `ENV.each`) treat its
/// C block in a way of their own (`rb_block_pair_yield_optimizable`,
/// #2836). Read off the method the block is written in
/// ([`stand_in_kind`]).
#[derive(Clone, Copy, PartialEq)]
pub(crate) enum StandIn {
    /// `find`'s: it is handed key and value as two values, whatever its
    /// method's own block looks like (`rb_block_call2` with
    /// `RB_BLOCK_NO_USE_PACKED_ARGS`; `ISeqInfo::unpacked_block_args`).
    Unpacked,
    /// `map`'s: it has the parameters of the block its method was given
    /// (`rb_lambda_call` with that block's min / max;
    /// `ISeqInfo::given_block_arity`), so it is handed two values when
    /// that block requires more than one.
    GivenArity,
    /// `Enumerator::Chain#each`'s: it *is* the block its method was
    /// given, made a Proc (`rb_block_proc`; `ISeqInfo::block_as_proc`),
    /// and a Proc is asked another question than a block
    /// ([`as_proc_yields_pair_as_values`]).
    AsProc,
}

/// What the block *fid* stands in for: `None` for a block of a program,
/// a lambda, a native function, and for a block of the core that CRuby's
/// pair yielders give the pair as one Array.
pub(crate) fn stand_in_kind(store: &Store, fid: FuncId) -> Option<StandIn> {
    let info = &store[fid];
    let iseq = info.is_iseq()?;
    if !info.is_block_style() {
        return None;
    }
    let method = &store[store[iseq].mother().0];
    if method.unpacked_block_args {
        Some(StandIn::Unpacked)
    } else if method.given_block_arity {
        Some(StandIn::GivenArity)
    } else if method.block_as_proc {
        Some(StandIn::AsProc)
    } else {
        None
    }
}

/// The number of required arguments an arity stands for.
fn arity_min(arity: i64) -> i64 {
    if arity >= 0 { arity } else { -arity - 1 }
}

/// The frame that holds the block of the method *cfp* runs in: *cfp*
/// itself in a method body, the method's frame for a block written in
/// it (`yield_home`). A proxy handler's depth counts from that frame,
/// not from the block's. `None` when that frame has returned.
fn home_frame(vm: &Executor, cfp: Cfp) -> Option<(&Executor, Cfp)> {
    let home = cfp.lfp().yield_home();
    let (mut vm, mut cfp) = (vm, cfp);
    while cfp.lfp() != home {
        (vm, cfp) = Executor::try_prev_cfp(vm, cfp)?;
    }
    Some((vm, cfp))
}

/// The block that the method was given in which the block of a proxy
/// handler of depth *depth*, held by the frame *cfp*, is written, and
/// the frame that holds it: what a stand-in stands for.
fn given_block(vm: &Executor, cfp: Cfp, depth: usize) -> Option<(&Executor, Cfp, BlockHandler)> {
    let (mut vm, mut cfp) = (vm, cfp);
    for _ in 0..depth {
        (vm, cfp) = Executor::try_prev_cfp(vm, cfp)?;
    }
    let (vm, cfp) = home_frame(vm, cfp)?;
    Some((vm, cfp, cfp.lfp().block()?))
}

/// What `rb_block_min_max_arity` finds for the block handler *bh* held
/// by the frame *cfp*, as the arity of a lambda with as many arguments:
/// `n` for exactly n, `-n-1` for n or more.
///
/// A stand-in of `map` has its method's block's, as has the one of
/// `Chain#each`, which is that block; one of `find` takes any number.
fn block_arity(vm: &Executor, globals: &Globals, cfp: Cfp, bh: BlockHandler) -> i64 {
    if let Some((fid, depth)) = bh.try_proxy() {
        match stand_in_kind(&globals.store, fid) {
            Some(StandIn::Unpacked) => -1,
            Some(StandIn::GivenArity | StandIn::AsProc) => given_block(vm, cfp, depth as usize)
                .map_or(-1, |(vm, cfp, given)| block_arity(vm, globals, cfp, given)),
            None => globals.store[fid].arity(),
        }
    } else if let Some(proc) = bh.try_proc() {
        proc_block_arity(globals, &proc)
    } else {
        // `&:sym`, a lambda of arity -2: a call site leaves no other
        // kind of block (`runtime::block_code` makes a Proc of a Method
        // and of any other object).
        -2
    }
}

/// [`block_arity`] for a block that is a Proc.
fn proc_block_arity(globals: &Globals, proc: &Proc) -> i64 {
    match stand_in_kind(&globals.store, proc.func_id()) {
        Some(StandIn::Unpacked) => -1,
        Some(StandIn::AsProc) => {
            given_proc(proc).map_or(-1, |given| proc_block_arity(globals, &given))
        }
        // A Proc of `map`'s stand-in has its method's block's counts,
        // and a Proc of a Method its method's.
        Some(StandIn::GivenArity) | None => super::proc::given_block_lambda_arity(globals, proc)
            .unwrap_or_else(|| super::proc::proc_arity_value(globals, proc)),
    }
}

/// The block that the method was given in which the block of *proc* is
/// written, when it is a Proc. Making *proc* moved that method's frame
/// to the heap, which made a Proc of a block held there.
fn given_proc(proc: &Proc) -> Option<Proc> {
    proc.outer_lfp()?.yield_home().block()?.try_proc()
}

/// Whether a pair yielder hands the block *bh*, held by the frame *cfp*,
/// key and value as two values rather than as one `[key, value]`: CRuby's
/// `rb_block_pair_yield_optimizable`, for the blocks where the answer
/// can be seen.
///
/// A block written in Ruby binds a lone pair to its parameters as it
/// binds two values (and a lambda refuses either), so the yielders
/// written in Ruby yield the pair and this answers false for it. The
/// blocks that tell the two apart are the stand-ins for CRuby's C
/// blocks ([`StandIn`]): the one of `find` takes its values one by one
/// and hands them on as it got them, and the one of `map` hands them to
/// a block that may be a lambda or a Method of two parameters
/// (`h.each.find(&->(k, v) { })`, `h.each.map(&method(:two))`).
///
/// A block the frame holds as a Proc was either passed as one, and is
/// asked as a Proc ([`as_proc_yields_pair_as_values`]: an `each` that
/// reads its block parameter and then hands it on passes a Proc in CRuby
/// too, as does one whose frame a `proc { }` or a `binding` in it moved
/// to the heap), or was made one where it was held because monoruby
/// moved the frame to the heap for a reason of its own
/// (`ProcInner::held_as_block`), which says nothing about how it was
/// passed: that one is asked as the block it was.
///
/// A block that is still a block here can be a Proc in CRuby all the
/// same, and is asked as one too ([`handed_on_as_proc`]).
pub(crate) fn yields_pair_as_values(
    vm: &Executor,
    globals: &Globals,
    cfp: Cfp,
    bh: BlockHandler,
) -> bool {
    let Some((fid, depth)) = bh.try_proxy() else {
        let Some(proc) = bh.try_proc() else {
            return false;
        };
        if !proc.is_held_as_block() {
            return proc_yields_pair_as_values(globals, &proc);
        }
        return match stand_in_kind(&globals.store, proc.func_id()) {
            Some(StandIn::Unpacked) => true,
            Some(StandIn::GivenArity) => arity_min(proc_block_arity(globals, &proc)) > 1,
            Some(StandIn::AsProc) => {
                given_proc(&proc).is_some_and(|given| proc_yields_pair_as_values(globals, &given))
            }
            None => false,
        };
    };
    let kind = stand_in_kind(&globals.store, fid);
    if matches!(kind, Some(StandIn::Unpacked | StandIn::GivenArity))
        && handed_on_as_proc(vm, globals, cfp, fid, depth)
    {
        return as_proc_yields_pair_as_values(vm, globals, cfp, bh);
    }
    match kind {
        Some(StandIn::Unpacked) => true,
        Some(StandIn::GivenArity) => arity_min(block_arity(vm, globals, cfp, bh)) > 1,
        Some(StandIn::AsProc) => given_block(vm, cfp, depth as usize)
            .is_some_and(|(vm, cfp, given)| as_proc_yields_pair_as_values(vm, globals, cfp, given)),
        None => false,
    }
}

/// Whether the block of the proxy handler (*fid*, *depth*) that the
/// frame *cfp* holds came through a frame in which CRuby has it as a
/// Proc and monoruby as the block it was, handed on with `&b`:
///
/// - the block parameter of a block (`define_method(:each) { |&b| .. }`),
///   which CRuby makes a Proc when the block is entered;
/// - a method frame that CRuby has moved to the heap and monoruby has
///   not (`Lfp::set_block_made_proc`);
/// - a `Method#call` (`#[]`, `#===`), an `UnboundMethod#bind_call` or
///   the Proc of a `Method#to_proc`, which make a Proc of their block
///   before they call the method with it (#3281). That is the builtin's
///   own frame, told by the function it runs
///   (`Store::calls_method_object_with_proc`). JIT code calls the
///   Method's function without that frame only where the block is
///   written at the `call` (`method::method_object_call`), and a block
///   written there is not one that is handed on.
///
/// The frames between *cfp* and the one the block is written in are the
/// ones it came through; one that holds the same block has a handler
/// that counts the rest of the way.
fn handed_on_as_proc(vm: &Executor, globals: &Globals, cfp: Cfp, fid: FuncId, depth: u16) -> bool {
    let (mut vm, mut cfp, mut left) = (vm, cfp, depth);
    while left > 1
        && let Some(prev) = Executor::try_prev_cfp(vm, cfp)
    {
        (vm, cfp) = prev;
        left -= 1;
        let lfp = cfp.lfp();
        if lfp.block().and_then(|bh| bh.try_proxy()) != Some((fid, left)) {
            continue;
        }
        let meta = lfp.meta();
        if meta.block_made_proc() || globals.store.calls_method_object_with_proc(meta.func_id()) {
            return true;
        }
        let info = &globals.store[meta.func_id()];
        if info.is_iseq().is_some() && !info.is_method() {
            return true;
        }
    }
    false
}

/// `Kernel#__block_object?`: whether the block of the calling method was
/// passed as an object (`&pr`, `&:sym`, a lambda written at the call).
/// A block written at the call is not, and is noted to be a Proc from
/// now on as far as CRuby goes (`Lfp::set_block_made_proc`).
///
/// For a method of the core whose C original makes a Proc of its block
/// (`rb_block_proc` in `Enumerator::Chain#each`) and hands that on: an
/// object is handed on as it is here too, and a block is called from a
/// block of the method's own (`StandIn::AsProc`), which spares moving
/// the frame it is written in to the heap (#2615). CRuby does move that
/// frame, and makes a Proc of the block the frame holds itself
/// (`vm_make_env_each`); the note is what is left of that.
///
/// A Proc that monoruby made of a block for a reason of its own
/// (`ProcInner::held_as_block`) is a block too.
#[monoruby_builtin]
fn kernel_block_object(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let Some((vm, cfp, bh)) = caller_block(vm) else {
        return Ok(Value::bool(false));
    };
    let Some((fid, depth)) = bh.try_proxy() else {
        return Ok(Value::bool(
            !bh.try_proc().is_some_and(|proc| proc.is_held_as_block()),
        ));
    };
    // A lambda written at the call (`each(&->(k, v) { })`) is handed
    // over as a block is, and is an object all the same.
    if !globals.store[fid].is_block_style() {
        return Ok(Value::bool(true));
    }
    note_block_made_proc(vm, cfp, depth);
    Ok(Value::bool(false))
}

/// Leave the note of [`kernel_block_object`] on the method frame that
/// the block of the proxy handler held by *cfp* is written in, *depth*
/// frames up and then out of the blocks around it.
fn note_block_made_proc(vm: &Executor, cfp: Cfp, depth: u16) -> Option<()> {
    let (mut vm, mut cfp) = (vm, cfp);
    for _ in 0..depth {
        (vm, cfp) = Executor::try_prev_cfp(vm, cfp)?;
    }
    home_frame(vm, cfp)?.1.lfp().set_block_made_proc();
    Some(())
}

/// [`yields_pair_as_values`] for the block *bh* once it is made a Proc,
/// which is what `Enumerator::Chain#each` passes its members: not a
/// lambda, as many arguments required as allowed, and more than one. So
/// `map`'s stand-in for `->(k, v) { }` is handed two values, and the
/// pair for `->(k, v, *r) { }`, as is `find`'s, which allows any
/// number.
fn as_proc_yields_pair_as_values(
    vm: &Executor,
    globals: &Globals,
    cfp: Cfp,
    bh: BlockHandler,
) -> bool {
    let Some((fid, depth)) = bh.try_proxy() else {
        return bh
            .try_proc()
            .is_some_and(|proc| proc_yields_pair_as_values(globals, &proc));
    };
    match stand_in_kind(&globals.store, fid) {
        Some(StandIn::GivenArity) => block_arity(vm, globals, cfp, bh) > 1,
        Some(StandIn::AsProc) => given_block(vm, cfp, depth as usize)
            .is_some_and(|(vm, cfp, given)| as_proc_yields_pair_as_values(vm, globals, cfp, given)),
        Some(StandIn::Unpacked) | None => false,
    }
}

/// [`as_proc_yields_pair_as_values`] for a block the frame holds as a
/// Proc.
fn proc_yields_pair_as_values(globals: &Globals, proc: &Proc) -> bool {
    match stand_in_kind(&globals.store, proc.func_id()) {
        Some(StandIn::GivenArity) => proc_block_arity(globals, proc) > 1,
        Some(StandIn::AsProc) => {
            given_proc(proc).is_some_and(|given| proc_yields_pair_as_values(globals, &given))
        }
        Some(StandIn::Unpacked) | None => false,
    }
}

/// The frame of the method the calling Ruby frame runs in and the block
/// that method was given.
fn caller_block(vm: &Executor) -> Option<(&Executor, Cfp, BlockHandler)> {
    let (vm, cfp) = home_frame(vm, vm.cfp().prev()?)?;
    Some((vm, cfp, cfp.lfp().block()?))
}

/// [`yields_pair_as_values`] for the block of the method the calling
/// Ruby frame runs in.
pub(crate) fn caller_yields_pair_as_values(vm: &Executor, globals: &Globals) -> bool {
    caller_block(vm).is_some_and(|(vm, cfp, bh)| yields_pair_as_values(vm, globals, cfp, bh))
}

/// The number of values the block of the method the calling Ruby frame
/// runs in requires, when that block is a stand-in ([`StandIn`]): what
/// `Hash#map`, whose own block CRuby gives those parameters too, splits
/// the pair by.
pub(crate) fn caller_stand_in_min_args(vm: &Executor, globals: &Globals) -> Option<i64> {
    let (vm, cfp, bh) = caller_block(vm)?;
    let fid = match bh.try_proxy() {
        Some((fid, _)) => fid,
        None => bh.try_proc()?.func_id(),
    };
    stand_in_kind(&globals.store, fid)?;
    Some(arity_min(block_arity(vm, globals, cfp, bh)))
}

/// `Kernel#__yield_pair_as_values?`: whether the calling method is to
/// yield a pair to its block as two values ([`yields_pair_as_values`]).
/// Asked once per call by the pair yielders written in Ruby
/// (`Hash#each`, `Hash#any?`, `Struct#each_pair`).
///
/// The JIT answers false at compile time where the block is known and
/// written by a program ([`kernel_yield_pair_as_values_gen`]), so an
/// `each { |k, v| }` does not pay for the question.
#[monoruby_builtin]
fn kernel_yield_pair_as_values(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(caller_yields_pair_as_values(vm, globals)))
}

/// The inline form of `Kernel#__yield_pair_as_values?`: false, when the
/// block of the frame being compiled is known (a specialized or inlined
/// method) and is no stand-in ([`stand_in_kind`]) — or there is none.
/// A stand-in's answer can depend on a frame further out, which only the
/// call sees.
fn kernel_yield_pair_as_values_gen(
    state: &mut AbstractState,
    _: &mut AsmIr,
    jitctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    if !store[callid].is_simple() {
        return false;
    }
    let Some(block) = jitctx.resolve_given_block() else {
        return false;
    };
    if block.is_some_and(|info| stand_in_kind(store, info.block_fid).is_some()) {
        return false;
    }
    if let Some(dst) = store[callid].dst {
        state.def_C(dst, Immediate::bool(false));
    }
    true
}

/// `Kernel#__find_block_spreads?`: whether `Enumerable#find` is to
/// spread the values it packed over its block's parameters itself
/// (`yield(*__lambda_args(packed))`). That is a lambda written in Ruby
/// ([`kernel_block_lambda`]), and a block of the core that a pair
/// yielder hands two values ([`yields_pair_as_values`]), which CRuby's
/// `find_i_fast` gives the values as they came
/// (`h.find.find(&->(k, v) { })`, #2836).
///
/// The JIT answers at compile time where the block is known and no
/// stand-in ([`kernel_find_block_spreads_gen`]).
#[monoruby_builtin]
fn kernel_find_block_spreads(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(
        calling_lambda_block(vm, globals).is_some() || caller_yields_pair_as_values(vm, globals),
    ))
}

/// The inline form of `Kernel#__find_block_spreads?` for a block the
/// JIT knows: whether it is a lambda. A stand-in is left to the call.
fn kernel_find_block_spreads_gen(
    state: &mut AbstractState,
    _: &mut AsmIr,
    jitctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    if !store[callid].is_simple() {
        return false;
    }
    let Some(block) = jitctx.resolve_given_block() else {
        return false;
    };
    let fid = block.map(|info| info.block_fid);
    if fid.is_some_and(|fid| stand_in_kind(store, fid).is_some()) {
        return false;
    }
    let lambda = fid.is_some_and(|fid| {
        let info = &store[fid];
        info.is_iseq().is_some() && !info.is_block_style()
    });
    if let Some(dst) = store[callid].dst {
        state.def_C(dst, Immediate::bool(lambda));
    }
    true
}

/// `Kernel#__block_lambda?`: whether the block of the calling method is
/// a lambda written in Ruby ([`calling_lambda_block`]).
///
/// CRuby's `enum_yield` hands several values to the block as one Array
/// through `rb_yield_force_blockarg`, which binds the parameters of a
/// lambda the way it binds a block's: the Array is spread over them, nil
/// for the ones left over, the rest dropped. Nothing a Ruby method can
/// write does that to a lambda, so the methods of `Enumerable` that yield
/// this way ask here (once, at the first yield of several values) and
/// yield the arguments [`kernel_lambda_args`] makes of the Array (#2717).
#[monoruby_builtin]
fn kernel_block_lambda(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(calling_lambda_block(vm, globals).is_some()))
}

/// `Kernel#__lambda_args(ary)`: the arguments that bind the parameters of
/// the calling method's lambda block ([`calling_lambda_block`]) the way a
/// block of the same parameters binds the lone Array *ary*, as an Array to
/// spread into the `yield` ([`blockarg_args`]). For the other block
/// `Enumerable#find` spreads its values over
/// (`Kernel#__find_block_spreads?`), *ary* itself.
#[monoruby_builtin]
fn kernel_lambda_args(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let Some(func_id) = calling_lambda_block(vm, globals) else {
        // A block of the core that takes its values one by one
        // (`Kernel#__find_block_spreads?`): the values as they are.
        if arg0.is_array_ty() && caller_yields_pair_as_values(vm, globals) {
            return Ok(arg0);
        }
        return Ok(Value::array1(arg0));
    };
    Ok(Value::array_from_vec(blockarg_args(globals, func_id, arg0)))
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
    _: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(Value::integer(arg0.num2long(vm, globals)?))
}

/// `Kernel#__String(arg)`, the body of `Kernel#String` (`rb_String`):
/// `to_str` when the object converts by it (`rb_check_string_type`),
/// else `to_s`, which has to be there and answer a String.
#[monoruby_builtin]
fn kernel_string(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    rb_string(vm, globals, arg0)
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
        ))
        .quoting(&globals.store, arg)),
    }
}

/// `Kernel#__Hash(arg)`, the body of `Kernel#Hash` (`rb_Hash`): what
/// converts by `to_hash` (`rb_check_hash_type`), with nil and an empty
/// Array standing for an empty Hash.
#[monoruby_builtin]
fn kernel_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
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
    ))
    .quoting(&globals.store, arg))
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
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    warn_if_chilled_string(vm, globals, self_val)?;
    let class_id = globals.store.get_singleton(self_val)?.id();
    // `nil`, `true` and `false` are frozen, but their singleton class is
    // NilClass / TrueClass / FalseClass, which is not.
    if self_val.is_frozen() && !self_val.is_special_singleton() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, self_val));
    }
    let name = super::module::defined_method_name(vm, globals, arg0, arg1, lfp.block())?;
    // As in `Module#define_method`: what `super` in the method searches for.
    let mut original_name = name;
    let func_id = if let Some(method) = arg1 {
        if let Some(proc) = method.is_proc() {
            globals.define_proc_method(proc, name, class_id)
        } else if let Some(m) = method.is_method() {
            super::module::validate_bind_target(globals, m.owner(), class_id)?;
            original_name = m.original_name(&globals.store);
            m.func_id()
        } else if let Some(m) = method.is_umethod() {
            super::module::validate_bind_target(globals, m.owner(), class_id)?;
            original_name = m.original_name(&globals.store);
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
        globals.define_proc_method(proc, name, class_id)
    } else {
        return Err(MonorubyErr::wrong_number_of_arg(2, 1));
    };
    vm.add_method_with_original(
        globals,
        class_id,
        name,
        func_id,
        Visibility::Public,
        original_name,
    )?;
    if arg1.is_none_or(|body| body.is_proc().is_some()) {
        globals.store.coverage.method_defined(func_id, class_id, name);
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
    orig: Value,
) -> Result<Value> {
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

/// `Kernel.__loading_extension`: the path of the C extension whose
/// `Init_` is running, or nil. The C API layer locates a warning its
/// `Init_` issues there, at line 0, as CRuby's `load_ext` frame does
/// (`rb_source_location`, #2530).
#[monoruby_builtin]
fn loading_extension(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(match crate::ext::loading_extension(globals) {
        Some(path) => Value::string_from_str(&path.to_string_lossy()),
        None => Value::nil(),
    })
}

/// `main.to_s` / `main.inspect` — the top-level self prints as
/// `"main"` via a *singleton* method (CRuby defines it with
/// `rb_define_singleton_method(rb_vm_top_self(), ...)`), so
/// `main.method(:to_s).owner == main.singleton_class` — and a copy of
/// main (`Kernel#load` with `wrap`, `clone`) keeps it through its
/// copied singleton class. The String is ASCII-8BIT, as CRuby makes it
/// with `rb_str_new2("main")` (#2525).
#[monoruby_builtin]
pub(crate) fn main_to_s(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let _ = lfp;
    Ok(Value::bytes_from_slice(b"main"))
}

///
/// ### Kernel#to_s
///
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/to_s.html]
#[monoruby_builtin]
fn to_s(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby's `Kernel#to_s` is `rb_any_to_s` for *every* receiver:
    // `"#<ClassName:0x…>"`, whatever the class's own `to_s` would say.
    // Classes that render themselves (`String`, `Regexp`, `Integer`, …)
    // define their own `to_s`; this one is reached on a plain object, by
    // `super` from a redefined `to_s`, or through `bind_call` (#2488,
    // #2521).
    Ok(any_to_s(globals, lfp.self_val()))
}

/// CRuby's `rb_any_to_s`: `"#<ClassName:0x…>"`.
pub(super) fn any_to_s(globals: &Globals, v: Value) -> Value {
    Value::string_from_inner(globals.store.any_to_s(v, ">"))
}

///
/// ### Kernel#respond_to?
///
/// - respond_to?(name, include_all = false) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/respond_to=3f.html]
#[monoruby_builtin]
fn respond_to(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    // A name no symbol exists for cannot be a method, so it is not interned
    // to find that out (CRuby's `rb_check_id`).
    let name = arg0.expect_symbol_or_existing_to_str(vm, globals)?;
    let include_all = if let Some(arg1) = arg1_ {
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
        if let Some(v) = respond_to_missing_const(&globals.store, fid) {
            return Ok(v);
        }
        // Only now, and only for a body that will see it, is the name
        // interned.
        let name = arg0.expect_symbol_or_to_str(vm, globals)?;
        let priv_ = arg1_.unwrap_or(Value::nil());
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
fn respond_to_missing_const(store: &Store, fid: FuncId) -> Option<Value> {
    let func = &store[fid];
    if let Some(iseq) = func.is_iseq()
        && func.is_not_block()
        && let ISeqHint::ConstReturn(v) = store[iseq].hint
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
        Some(entry) => match entry.func_id() {
            // A function the platform lacks: not responded to, and
            // `respond_to_missing?` is not asked (CRuby's
            // `rb_method_boundp` answers 2 for it under `BOUND_RESPONDS`).
            Some(fid) if globals.store[fid].is_not_implemented() => return Ok(false),
            Some(_) => include_all || entry.visibility() == Visibility::Public,
            None => false,
        },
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
    if let Some(v) = respond_to_missing_const(&globals.store, fid) {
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
    let Some((method_name, include_all)) = respond_to_question(state, store, callid) else {
        return false;
    };
    let CallSiteInfo { recv, dst, .. } = store[callid];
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

/// What a `respond_to?` call site asks, `(name, include_all)`, when both are
/// known at compile time.
pub(crate) fn respond_to_question(
    state: &AbstractState,
    store: &Store,
    callid: CallSiteId,
) -> Option<(IdentId, bool)> {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return None;
    }
    let CallSiteInfo { args, pos_num, .. } = *callsite;
    let include_all = match pos_num {
        1 => false,
        2 if state.is_truthy(args + 1usize) => true,
        2 if state.is_falsy(args + 1usize) => false,
        _ => return None,
    };
    Some((state.is_symbol_literal(args)?, include_all))
}

///
/// What `respond_to?(name, include_all)` answers for every instance of
/// *class*, in a scope with no refinement active, as of the current class
/// version *version*: `None` when that takes a call, of a `respond_to?` the
/// class defines or of a `respond_to_missing?` that does not just return a
/// constant. The run-time counterpart of [`respond_to_answer`], and what
/// [`basic_obj_respond_to`] does with nothing left to run.
///
pub(crate) fn class_responds_to(
    store: &Store,
    class: ClassId,
    name: IdentId,
    include_all: bool,
    version: u32,
) -> Option<bool> {
    let lookup = |name| store.lookup_method(class, name, RefinementSetId::EMPTY, version);
    let builtin = lookup(IdentId::RESPOND_TO_)?;
    if !builtin.is_public() || builtin.func_id() != Some(store.respond_to_fid()?) {
        return None;
    }
    if let Some(entry) = lookup(name)
        && let Some(fid) = entry.func_id()
    {
        if store[fid].is_not_implemented() {
            return Some(false);
        }
        if include_all || entry.is_public() {
            return Some(true);
        }
    }
    let missing = lookup(IdentId::RESPOND_TO_MISSING_).and_then(|entry| entry.func_id());
    match missing {
        Some(fid) => respond_to_missing_const(store, fid).map(|v| v.as_bool()),
        None => Some(false),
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
    if class != CachedClass::BOOL {
        return respond_to_answer_of(store, ctx, class, method_name, include_all);
    }
    // `BOOL_CLASS` stands for `true` and `false` in the caches, and no method
    // can be looked up there (`Value::class_for_ic`): ask their own classes.
    let [t, f] = [TRUE_CLASS, FALSE_CLASS].map(|class| {
        let class = CachedClass::from_class(class);
        respond_to_answer_of(store, ctx, class, method_name, include_all)
    });
    if t == f { t } else { None }
}

/// [`respond_to_answer`] for a class that is one.
fn respond_to_answer_of(
    store: &Store,
    ctx: &JitContext,
    class: CachedClass,
    method_name: IdentId,
    include_all: bool,
) -> Option<bool> {
    // The resolutions this answer stands on are recorded for the
    // class-version salvage, which otherwise re-asks only the call sites'
    // own (`respond_to?` itself, which a later `def evaluate` leaves as it
    // was).
    let entry =
        store.lookup_method(class.id(), method_name, RefinementSetId::EMPTY, ctx.class_version());
    match entry.as_ref().and_then(|e| Some((e.func_id()?, e.visibility()))) {
        Some((fid, visibility)) => {
            ctx.assume_funcall_method(class, method_name, fid, visibility)
        }
        None => ctx.assume_funcall_resolution(class, method_name, None),
    }
    // A function the platform lacks answers false whatever
    // `respond_to_missing?` would say (`basic_obj_respond_to`).
    if let Some(fid) = entry.as_ref().and_then(|e| e.func_id())
        && store[fid].is_not_implemented()
    {
        return Some(false);
    }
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
    ctx.assume_funcall_resolution(class, IdentId::RESPOND_TO_MISSING_, fid);
    let iseq = store[ctx.ready(fid?)?].is_iseq()?;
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
    // CRuby's `Kernel#inspect` is `rb_obj_inspect` for every receiver:
    // the instance variables when there are any, `rb_any_to_s`
    // otherwise. Classes that render themselves (`String`, `Regexp`,
    // `Array`, …) define their own `inspect` (#2488, #2521). An immediate
    // cannot hold an instance variable.
    if self_val.try_rvalue().is_none() {
        return Ok(any_to_s(globals, self_val));
    }
    // The (private) `instance_variables_to_inspect` hook, through
    // `rb_check_funcall`: an Array selects the ivars to show, `nil`
    // (`Kernel`'s own) shows all, anything else is a TypeError.
    let hook = IdentId::get_id("instance_variables_to_inspect");
    let selection = crate::coerce::check_funcall(vm, globals, self_val, hook)?;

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

    if chosen.is_empty() {
        return Ok(any_to_s(globals, self_val));
    }
    let open = globals.store.any_to_s(self_val, "");
    // CRuby's `inspect_obj`: each value through `rb_inspect` — its own
    // `#inspect`, dispatched, and escaped where the result encoding
    // cannot show the answer — under `rb_exec_recursive`, so an object
    // reached again from one of its own instance variables is `#<A:0x…
    // ...>`.
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_in};
    let recursive = Value::string_from_inner(globals.store.any_to_s(self_val, " ...>"));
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
                buf.append(&globals.store, &open)?;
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

/// ### Kernel#instance_variables_to_inspect
///
/// - instance_variables_to_inspect -> nil
///
/// Private: the default of the hook [`inspect`] asks, "all of them".
#[monoruby_builtin]
fn instance_variables_to_inspect(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::nil())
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    crate::builtins::encoding::rb_inspect(vm, globals, arg0)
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
    ir: &mut AsmIr,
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
    if let Some(module) = recv_class.and_then(|class| store[class.id()].try_get_module()) {
        let real = module.get_real_class();
        if !(real.id() == IO_CLASS || store[IO_CLASS].get_module().is_ancestor_of(real)) {
            if let Some(dst) = callsite.dst {
                state.def_C(dst, real.as_val());
            }
            return true;
        }
    }
    // No class proven (a multi-class dispatch arm, the class-set guard,
    // the residual of a receiver dispatch), or one whose instances may
    // change class: ask the receiver, without a method frame.
    if let Some(dst) = callsite.dst {
        state.load(ir, callsite.recv, GP::Rdx);
        let using_fpr = state.get_using_fpr(ir);
        ir.fpr_save(using_fpr);
        ir.inline(|r#gen, _, _, _| r#gen.emit_call_2args(real_class_of as *const () as u64));
        ir.fpr_restore(using_fpr);
        state.def_rax2acc(ir, dst);
    }
    true
}

/// `Kernel#class` for [`kernel_class_gen`], in `emit_call_2args`'s ABI.
extern "C" fn real_class_of(
    _: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    _: Value,
) -> Value {
    recv.real_class(&globals.store).as_val()
}

/// `Kernel#instance_of?` for [`kernel_instance_of`], in
/// `emit_call_2args`'s ABI. *class* is a class or module (a literal at
/// the call site).
extern "C" fn instance_of_class(
    _: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    class: Value,
) -> Value {
    Value::bool(recv.real_class(&globals.store).as_val().id() == class.id())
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
fn eql_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr, arg0: Value) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().id() == arg0.id()))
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
    arg0: Value,
) -> Result<Value> {
    let b = lfp.self_val().real_class(&globals.store).id()
        == arg0.expect_class_or_module(&globals.store)?.id();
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
    } else if class_predicate_under_set_guard(state, ir, ctx, recv, dst, answer) {
        // Under a same-target membership guard: a function of the admitted
        // class (see `kernel_is_a`).
        true
    } else {
        // No class to answer for (see `kernel_is_a`): compare the
        // receiver's real class at run time, without a method frame.
        if let Some(dst) = dst
            && !ctx.instance_of_any_class(state, ir, dst, recv, target.id())
        {
            state.load(ir, recv, GP::Rdx);
            state.load(ir, args, GP::Rcx);
            let using_fpr = state.get_using_fpr(ir);
            ir.fpr_save(using_fpr);
            ir.inline(|r#gen, _, _, _| {
                r#gen.emit_call_2args(instance_of_class as *const () as u64)
            });
            ir.fpr_restore(using_fpr);
            state.def_rax2acc(ir, dst);
        }
        true
    }
}

///
/// ### Kernel#method
///
/// - method(name) -> Method
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/method.html]
#[monoruby_builtin]
fn method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let receiver = lfp.self_val();
    // The name accepts Symbols, Strings, and #to_str convertibles; an
    // error raised by the conversion (e.g. a NoMethodError from #to_str)
    // propagates as-is.
    let method_name = arg0.coerce_to_symbol_or_string(vm, globals)?;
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
    arg0: Value,
) -> Result<Value> {
    let receiver = lfp.self_val();
    let method_name = arg0.coerce_to_symbol_or_string(vm, globals)?;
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
    arg0: Value,
) -> Result<Value> {
    let receiver = lfp.self_val();
    let method_name = arg0.expect_symbol_or_to_str(vm, globals)?;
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
        .quoting(&globals.store, receiver)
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
    // An fstring (a deduplicated `"..."` literal under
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
fn methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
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
    arg0: Option<Value>,
) -> Result<Value> {
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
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
    arg0: Option<Value>,
) -> Result<Value> {
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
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
    arg0: Option<Value>,
) -> Result<Value> {
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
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
    arg0: Option<Value>,
) -> Result<Value> {
    let class_id = match globals.store.has_singleton_like(lfp.self_val()) {
        Some(module) => module.id(),
        None => return Ok(Value::array_empty()),
    };
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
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
    let mut buf = MessageBuf::default();
    buf.push(&globals.store, before.as_bytes(), Encoding::UTF8);
    buf.push(&globals.store, name, enc);
    buf.push(&globals.store, after.as_bytes(), Encoding::UTF8);
    name_error_reflection_buf(globals, buf, name_value, receiver)
}

/// [`name_error_reflection`] with a message put together from Strings.
pub(crate) fn name_error_reflection_buf(
    globals: &mut Globals,
    buf: MessageBuf,
    name_value: Value,
    receiver: Value,
) -> MonorubyErr {
    let (message, raw) = buf.into_message();
    let err = name_error_reflection(globals, message, name_value, receiver);
    if raw.is_some()
        && let Some(mut exc) = err.original
        && let Some(inner) = exc.is_exception_mut()
    {
        inner.raw_message = raw;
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
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(match checked_name(vm, globals, arg0)? {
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
    _: Lfp,
    _: BytecodePtr,
    #[rest] names: Array,
) -> Result<Value> {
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
fn iv_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // A name no Symbol exists for names no variable.
    let CheckedName::Id(id) = ivar_name_check(vm, globals, lfp.self_val(), arg0)? else {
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
fn iv_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    val: Value,
) -> Result<Value> {
    warn_if_chilled_string(vm, globals, lfp.self_val())?;
    let id = ivar_name_id(vm, globals, lfp.self_val(), arg0)?;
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
fn iv_get(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // A name no Symbol exists for names no variable.
    let CheckedName::Id(id) = ivar_name_check(vm, globals, lfp.self_val(), arg0)? else {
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
fn iv_remove(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let id = match ivar_name_check(vm, globals, lfp.self_val(), arg0)? {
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
mod tests;
