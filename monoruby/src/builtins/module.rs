use super::*;
use crate::builtins::kernel::{CheckedName, checked_name, name_error_unknown};

//
// Module class
//

pub(super) fn init(globals: &mut Globals) {
    // Module.allocate raises (CRuby behavior); Module.new uses an internal
    // allocator inside `module_new`, not Class#new. Class subclasses Module
    // and reinstalls its own alloc_func in `class.rs::init`.
    globals.store[MODULE_CLASS].clear_alloc_func();
    // class methods
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("new", MODULE_NEW_SIG).class_method(),
    );
    // Default `Module#initialize`: yields to the block. Private, so it's
    // only callable via Module.new/allocate+initialize. Subclasses of
    // Module (e.g. AcceptsMultiparameterTime in ActiveModel) override
    // this; `module_new` above invokes whichever `initialize` is in
    // effect for the receiver class.
    globals.define_builtin(
        MODULE_CLASS,
        builtin("initialize", module_initialize, 0).private(),
    );
    globals.define_builtin_class_func(MODULE_CLASS, "nesting", module_nesting, 0);
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("constants", MODULE_CLASS_CONSTANTS_SIG).class_method(),
    );

    // instance methods
    // Two modules are equal only when they are the same object.
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("==", EQ_SIG).inline(inline_gen2!(super::symbol::symbol_eq)),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("===", TEQ_SIG));
    globals.define_builtin(MODULE_CLASS, builtin_sig("<", LT_SIG));
    globals.define_builtin(MODULE_CLASS, builtin_sig(">", GT_SIG));
    globals.define_builtin(MODULE_CLASS, builtin_sig("<=", LE_SIG));
    globals.define_builtin(MODULE_CLASS, builtin_sig(">=", GE_SIG));
    globals.define_builtin_func(MODULE_CLASS, "singleton_class?", singleton_class_, 0);
    globals.define_builtin(MODULE_CLASS, builtin_sig("alias_method", ALIAS_METHOD_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__define_twin", DEFINE_TWIN_SIG).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__given_block_arity", GIVEN_BLOCK_ARITY_SIG).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__block_arity", BLOCK_ARITY_SIG).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__unpacked_block_args", UNPACKED_BLOCK_ARGS_SIG).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__block_as_proc", BLOCK_AS_PROC_SIG).private(),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("attr", ATTR_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("attr_accessor", ATTR_ACCESSOR_SIG),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("attr_reader", ATTR_READER_SIG));
    globals.define_builtin(MODULE_CLASS, builtin_sig("attr_writer", ATTR_WRITER_SIG));
    globals.define_builtin(MODULE_CLASS, builtin_sig("autoload", AUTOLOAD_SIG));
    globals.define_builtin(MODULE_CLASS, builtin_sig("autoload?", AUTOLOAD_QUERY_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__core_autoload", CORE_AUTOLOAD_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__core_autoload?", CORE_AUTOLOAD_QUERY_SIG),
    );
    // Registered as a rest-arg builtin so that the dispatch layer
    // doesn't pre-format the arity error with monoruby's default
    // "expected 0..3"; the function does its own arity check below
    // and produces the CRuby-compatible "expected 1..3" message that
    // ruby/spec asserts on.
    // `module_eval` / `module_exec` are methods of their own over the same
    // functions (CRuby defines all four with `rb_define_method`), so that
    // their frames are labelled with their own names (#2360).
    for name in ["class_eval", "module_eval"] {
        globals.define_builtin(
            MODULE_CLASS,
            builtin(name, class_eval, 0).rest().effect(Effect::EVAL),
        );
    }
    for name in ["class_exec", "module_exec"] {
        globals.define_builtin(
            MODULE_CLASS,
            builtin_sig(name, CLASS_EXEC_SIG).effect(Effect::EVAL),
        );
    }
    globals.define_builtin_func(MODULE_CLASS, "ancestors", ancestors, 0);
    // `Class#subclasses`: a module has none, and no such method.
    globals.define_builtin_func(CLASS_CLASS, "subclasses", subclasses, 0);
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("const_defined?", CONST_DEFINED_SIG),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("const_get", CONST_GET_SIG));
    let const_missing_fid = globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("const_missing", CONST_MISSING_SIG),
    );
    globals.store.record_raise_fid(const_missing_fid);
    globals.define_builtin(MODULE_CLASS, builtin_sig("const_set", CONST_SET_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("remove_const", REMOVE_CONST_SIG).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("const_source_location", CONST_SOURCE_LOCATION_SIG),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("constants", CONSTANTS_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("define_method", DEFINE_METHOD_SIG).effect(Effect::CAPTURE),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("instance_methods", INSTANCE_METHODS_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("private_instance_methods", PRIVATE_INSTANCE_METHODS_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("protected_instance_methods", PROTECTED_INSTANCE_METHODS_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("public_instance_methods", PUBLIC_INSTANCE_METHODS_SIG),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("include", INCLUDE_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("append_features", APPEND_FEATURES_SIG).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("extend_object", EXTEND_OBJECT_SIG).private(),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("prepend", PREPEND_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("prepend_features", PREPEND_FEATURES_SIG).private(),
    );
    globals.define_builtin_func(
        MODULE_CLASS,
        "undefined_instance_methods",
        undefined_instance_methods,
        0,
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("instance_method", INSTANCE_METHOD_SIG),
    );
    // `public_instance_method` is identical to `instance_method` except it
    // raises NameError when the resolved method is private or protected.
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("public_instance_method", PUBLIC_INSTANCE_METHOD_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("remove_method", REMOVE_METHOD_SIG),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("undef_method", UNDEF_METHOD_SIG));
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("__undef_method", UNDEF_METHOD_QUIETLY_SIG).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("method_defined?", METHOD_DEFINED_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("private_method_defined?", PRIVATE_METHOD_DEFINED_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("public_method_defined?", PUBLIC_METHOD_DEFINED_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("protected_method_defined?", PROTECTED_METHOD_DEFINED_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("private_class_method", PRIVATE_CLASS_METHOD_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("public_class_method", PUBLIC_CLASS_METHOD_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("class_variable_set", CLASS_VARIABLE_SET_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("class_variable_get", CLASS_VARIABLE_GET_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("class_variable_defined?", CLASS_VARIABLE_DEFINED_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("remove_class_variable", REMOVE_CLASS_VARIABLE_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("class_variables", CLASS_VARIABLES_SIG),
    );
    globals.define_builtin_func(MODULE_CLASS, "included_modules", included_modules, 0);
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("public_constant", PUBLIC_CONSTANT_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("private_constant", PRIVATE_CONSTANT_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("deprecate_constant", DEPRECATE_CONSTANT_SIG),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("ruby2_keywords", RUBY2_KEYWORDS_SIG).private(),
    );
    globals.define_builtin_func(MODULE_CLASS, "to_s", tos, 0);
    globals.define_builtin_alias(MODULE_CLASS, "inspect", "to_s");
    globals.define_builtin_func(MODULE_CLASS, "name", name, 0);
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("set_temporary_name", SET_TEMPORARY_NAME_SIG),
    );
    // private methods
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("module_function", MODULE_FUNCTION_SIG).private(),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("private", PRIVATE_SIG).private());
    globals.define_builtin(
        MODULE_CLASS,
        builtin_sig("protected", PROTECTED_SIG).private(),
    );
    globals.define_builtin(MODULE_CLASS, builtin_sig("public", PUBLIC_SIG).private());
    globals.define_builtin(MODULE_CLASS, builtin_sig("using", USING_SIG).private());
    globals.define_builtin(MODULE_CLASS, builtin_sig("refine", REFINE_SIG).private());
    globals.define_builtin_func(MODULE_CLASS, "refinements", refinements, 0);
    globals.define_builtin_class_func(MODULE_CLASS, "used_refinements", used_refinements, 0);
    globals.define_builtin_class_func(MODULE_CLASS, "used_modules", used_modules, 0);
    // `Refinement` — a Module subclass; `refine` returns one.
    let module_obj = globals.store[MODULE_CLASS].get_module();
    globals.define_builtin_class(
        "Refinement",
        REFINEMENT_CLASS,
        module_obj,
        OBJECT_CLASS,
        ObjTy::MODULE,
    );
    globals.define_builtin_func(REFINEMENT_CLASS, "target", refinement_target, 0);
    globals.define_builtin(
        REFINEMENT_CLASS,
        builtin("to_s", refinement_tos, 0).aliases(&["inspect"]),
    );
    // A refinement is not a mixin: CRuby undefines the hooks that would
    // let one be included / extended, and makes `include` / `prepend`
    // raise rather than silently building a broken ancestor chain.
    for m in ["append_features", "prepend_features", "extend_object"] {
        let _ = globals.undef_method_for_class(REFINEMENT_CLASS, IdentId::get_id(m));
    }
    globals.define_builtin(
        REFINEMENT_CLASS,
        builtin("include", refinement_include, 0).rest(),
    );
    globals.define_builtin(
        REFINEMENT_CLASS,
        builtin("prepend", refinement_include, 0).rest(),
    );
    globals.define_builtin(
        REFINEMENT_CLASS,
        builtin_sig("import_methods", IMPORT_METHODS_SIG).private(),
    );
    // hook methods (no-op by default, overridden by startup.rb)
    globals.define_builtin(
        MODULE_CLASS,
        builtin("method_added", module_noop_hook, 1).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin("method_removed", module_noop_hook, 1).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin("method_undefined", module_noop_hook, 1).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin("included", module_noop_hook, 1).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin("prepended", module_noop_hook, 1).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin("extended", module_noop_hook, 1).private(),
    );
    globals.define_builtin(
        MODULE_CLASS,
        builtin("const_added", module_noop_hook, 1).private(),
    );
}

/// No-op hook for method_added/removed/undefined, included/prepended/extended, const_added.
/// Required during bootstrap before startup.rb overrides them.
#[monoruby_builtin]
fn module_noop_hook(_: &mut Executor, _: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::nil())
}

/// ### Module.new
/// - new -> Module
/// - new {|mod| ... } -> Module
///
/// Also handles subclasses of Module (e.g. `class Foo < Module`). In that
/// case the receiver is the subclass, the returned value is an instance of
/// the subclass (its header class is the subclass's id), and the subclass's
/// `#initialize` is invoked with the forwarded arguments and block.
/// ActiveModel's `AcceptsMultiparameterTime < Module` relies on this.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/s/new.html]
#[monoruby_builtin]
fn module_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let self_class_id = lfp.self_val().as_class_id();
    let module = globals.store.define_unnamed_module();
    let mut module_val = module.as_val();
    // When called on a subclass of Module, re-tag the header so `#class`
    // reports the subclass rather than the plain `Module` class.
    if self_class_id != MODULE_CLASS {
        module_val.change_class_fresh(self_class_id);
    }
    // Invoke `#initialize` so subclasses that override it (with args and
    // block) run their setup. For plain `Module.new`, the default
    // initialize is a no-op that just yields to the block, which the
    // builtin `module_initialize` below emulates.
    let kw = if let Some(kw) = kw_rest
        && let Some(kw) = kw.try_hash_ty()
        && !kw.is_empty()
    {
        Some(kw)
    } else {
        None
    };
    vm.invoke_method_inner(
        globals,
        IdentId::INITIALIZE,
        module_val,
        &args,
        lfp.block(),
        kw,
    )?;
    Ok(module_val)
}

///
/// Default `Module#initialize` — called by `Module.new` (and subclasses
/// that don't override it). Yields the new module to the given block if
/// one is present. It takes no argument: `Module.new(1)` is an
/// ArgumentError, raised here.
#[monoruby_builtin]
fn module_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(bh) = lfp.block() {
        let module = lfp.self_val().as_class();
        vm.module_eval(globals, module, bh)?;
    }
    Ok(Value::nil())
}

/// ### Module.nesting
/// - nesting -> [Module]
///
/// Returns the lexically enclosing class/module nesting at the call site,
/// from innermost to outermost. monoruby tracks lexical nesting through the
/// active class/module body, so the result is accurate at module/class body
/// scope but is best-effort inside method bodies (where CRuby uses the lexical
/// scope captured at definition time).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/s/nesting.html]
#[monoruby_builtin]
fn module_nesting(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let nesting = vm.current_class_nesting(globals);
    let ary: Vec<Value> = nesting
        .into_iter()
        .map(|class_id| globals.store[class_id].get_module().as_val())
        .collect();
    Ok(Value::array_from_vec(ary))
}

///
/// ### Module.constants
///
/// - constants -> [Symbol]
///
/// Returns the list of constants visible from the current lexical
/// scope. With no inner-class context this matches `Object.constants`
/// — the toplevel constant table.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/s/constants.html]
#[monoruby_builtin]
fn module_class_constants(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    // No-arg: return toplevel (`Object`) constants — CRuby's
    // `Module.constants` returns the constants visible from the
    // current lexical scope; at top-level that's `Object`'s
    // constants table.
    //
    // With an argument: behave like `Module#constants(inherit)` on
    // the `Module` class itself (`Module.constants(true)` walks the
    // ancestor chain, `(false)` returns direct constants only). The
    // ruby/spec exercises both forms.
    let names = if arg0.is_none() {
        globals.store.get_constant_names(OBJECT_CLASS)
    } else if arg0.unwrap().as_bool() {
        let class = globals.store[MODULE_CLASS].get_module();
        globals.store.get_constant_names_inherit(class)
    } else {
        globals.store.get_constant_names(MODULE_CLASS)
    };
    let iter = names.into_iter().map(Value::symbol);
    Ok(Value::array_from_iter(iter))
}

///
/// ### Module#==
///
/// - self == obj -> bool
///
/// []
#[monoruby_builtin]
fn eq(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rhs = match arg0.is_class_or_module() {
        Some(class) => class.id(),
        None => return Ok(Value::bool(false)),
    };
    let lhs = lfp.self_val().as_class_id();
    Ok(Value::bool(lhs == rhs))
}

fn less_than(lhs: Module, rhs: Module) -> Value {
    if rhs.id() == lhs.id() {
        Value::bool(false)
    } else if rhs.is_ancestor_of(lhs) {
        Value::bool(true)
    } else if lhs.is_ancestor_of(rhs) {
        Value::bool(false)
    } else {
        Value::nil()
    }
}

fn less_than_or_equal(lhs: Module, rhs: Module) -> Value {
    if lhs.id() == rhs.id() {
        Value::bool(true)
    } else {
        less_than(lhs, rhs)
    }
}

///
/// ### Module#<
///
/// - self < other -> bool | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/=3c.html]
#[monoruby_builtin]
fn lt(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rhs = arg0.expect_class_or_module(&globals.store)?;
    let lhs = lfp.self_val().as_class();
    Ok(less_than(lhs, rhs))
}

///
/// ### Module#>
///
/// - self > other -> bool | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/=3e.html]
#[monoruby_builtin]
fn gt(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rhs = arg0.expect_class_or_module(&globals.store)?;
    let lhs = lfp.self_val().as_class();
    Ok(less_than(rhs, lhs))
}

///
/// ### Module#<=
///
/// - self <= other -> bool | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/=3c=3d.html]
#[monoruby_builtin]
fn le(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rhs = arg0.expect_class_or_module(&globals.store)?;
    let lhs = lfp.self_val().as_class();
    Ok(less_than_or_equal(lhs, rhs))
}

///
/// ### Module#>=
///
/// - self >= other -> bool | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/=3e=3d.html]
#[monoruby_builtin]
fn ge(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rhs = arg0.expect_class_or_module(&globals.store)?;
    let lhs = lfp.self_val().as_class();
    if lhs.id() == rhs.id() {
        Ok(Value::bool(true))
    } else {
        Ok(less_than(rhs, lhs))
    }
}

///
/// ### Module#singleton_class?
///
/// - singleton_class? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/singleton_class=3f.html]
#[monoruby_builtin]
fn singleton_class_(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class = lfp.self_val().as_class();
    Ok(Value::bool(class.is_singleton().is_some()))
}

///
/// ### Module#===
///
/// - self === obj -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/=3d=3d=3d.html]
#[monoruby_builtin]
fn teq(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let class = lfp.self_val().as_class_id();
    Ok(Value::bool(arg0.is_kind_of(&globals.store, class)))
}

///
/// ### Module#__define_twin (internal)
///
/// - __define_twin(new, original) -> Symbol
///
/// `alias_method` for the core's own Ruby code, where CRuby defines one C
/// function under two names with `rb_define_method` (`Array#map` and
/// `#collect`) rather than aliasing it with `rb_define_alias`: *new* is a
/// method of its own. Its `original_name` is *new*, and so is the name it
/// gives the Enumerator it makes, while an `alias` of it names the
/// original (#2035).
#[monoruby_builtin]
fn define_twin(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let new_name = arg0.expect_symbol_or_string(&globals.store)?;
    let old_name = arg1.expect_symbol_or_string(&globals.store)?;
    vm.define_alias(globals, class_id, new_name, old_name, true)?;
    Ok(Value::symbol(new_name))
}

///
/// ### Module#__block_arity (internal)
///
/// - __block_arity(name, with_block, without_block) -> Symbol
///
/// Records that the method *name* of this module, written in Ruby,
/// accepts the positional counts *with_block* (an inclusive Range) when
/// called with a block and *without_block* without one, as a CRuby
/// method checking its arguments with
/// `rb_check_arity(argc, rb_block_given_p() ? m : n, …)` does. Its
/// parameters must accept exactly the union of the two. The
/// body still checks a count inside that union; this only makes the
/// argument binder report the right range for one outside it
/// (`BlockArity`).
#[monoruby_builtin]
fn block_arity(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let name = arg0.expect_symbol_or_string(&globals.store)?;
    let range = |v: Value| -> Result<std::ops::RangeInclusive<usize>> {
        let count = |v: Value| v.try_fixnum().filter(|n| *n >= 0).map(|n| n as usize);
        v.is_range()
            .filter(|r| !r.exclude_end())
            .and_then(|r| Some(count(r.start())?..=count(r.end())?))
            .ok_or_else(|| {
                MonorubyErr::argumenterr("__block_arity: an inclusive Range of counts expected")
            })
    };
    let with_block = range(arg1)?;
    let without_block = range(arg2)?;
    let func_id = globals
        .store
        .own_method_entry(class_id, name)
        .and_then(|entry| entry.func_id())
        .ok_or_else(|| MonorubyErr::method_name_error(&globals.store, name, class_id, None))?;
    globals.store[func_id].set_block_arity(with_block, without_block)?;
    Ok(Value::symbol(name))
}

///
/// ### Module#__given_block_arity (internal)
///
/// - __given_block_arity(name) -> Symbol
///
/// Records that the blocks written in the method *name* of this module
/// (one written in Ruby) stand in for the block the method was given:
/// when a callee turns one into a Proc, `Proc#arity` answers the given
/// block's arity instead of the internal block's own.
///
/// `Enumerable#map` hands `#each` a block of its own, and CRuby's
/// `enum_collect` copies the user block's min/max argc onto its internal
/// one, so a redefined `#each` that asks `block.arity` sees what the
/// caller wrote (#1556). A Ruby-level block cannot declare an arity it
/// does not have, so the method says it here; nothing is paid for it
/// until a Proc of such a block is asked.
#[monoruby_builtin]
fn given_block_arity(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let name = arg0.expect_symbol_or_string(&globals.store)?;
    let iseq = globals
        .store
        .own_method_entry(class_id, name)
        .and_then(|entry| entry.func_id())
        .and_then(|func_id| globals.store[func_id].is_iseq())
        .ok_or_else(|| MonorubyErr::method_name_error(&globals.store, name, class_id, None))?;
    globals.store[iseq].given_block_arity = true;
    Ok(Value::symbol(name))
}

/// The ISeq of the method *name* this module defines itself, for the
/// directives that flag one (`__unpacked_block_args`, `__block_as_proc`).
fn own_method_iseq(globals: &Globals, lfp: Lfp, name: Value) -> Result<ISeqId> {
    let class_id = lfp.self_val().as_class_id();
    let name = name.expect_symbol_or_string(&globals.store)?;
    globals
        .store
        .own_method_entry(class_id, name)
        .and_then(|entry| entry.func_id())
        .and_then(|func_id| globals.store[func_id].is_iseq())
        .ok_or_else(|| MonorubyErr::method_name_error(&globals.store, name, class_id, None))
}

///
/// ### Module#__unpacked_block_args (internal)
///
/// - __unpacked_block_args(name) -> Symbol
///
/// Marks the method *name* of this module as one whose blocks are
/// handed a pair's key and value as two values by the pair yielders
/// (`Hash#each`, `Struct#each_pair`, `ENV.each`), as CRuby's
/// `rb_block_call2(.., RB_BLOCK_NO_USE_PACKED_ARGS)` marks the C block
/// of `Enumerable#find` (`kernel::StandIn::Unpacked`, #2836).
///
#[monoruby_builtin]
fn unpacked_block_args(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let iseq = own_method_iseq(globals, lfp, arg0)?;
    globals.store[iseq].unpacked_block_args = true;
    Ok(arg0)
}

///
/// ### Module#__block_as_proc (internal)
///
/// - __block_as_proc(name) -> Symbol
///
/// Marks the method *name* of this module as one whose blocks stand for
/// the block the method was given, made a Proc: what
/// `Enumerator::Chain#each` passes its members in CRuby
/// (`rb_block_proc`), and what the pair yielders ask by the rule for a
/// Proc (`kernel::StandIn::AsProc`, #2836). The method here calls its
/// block from a block of its own instead, so that the frame of the
/// program's block is not moved to the heap for it.
///
#[monoruby_builtin]
fn block_as_proc(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let iseq = own_method_iseq(globals, lfp, arg0)?;
    globals.store[iseq].block_as_proc = true;
    Ok(arg0)
}

///
/// ### Module#alias_method
///
/// - alias_method(new, original) -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/alias_method.html]
#[monoruby_builtin]
fn alias_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let class_id = self_val.as_class_id();
    globals.store.class_modify_check(class_id)?;
    let new_name = arg0.coerce_to_symbol_or_string(vm, globals)?;
    let old_name = existing_method_name(vm, globals, class_id, arg1)?;
    vm.alias_method_for_class(globals, class_id, new_name, old_name)?;
    Ok(Value::symbol(new_name))
}

///
/// ### Module#attr
///
/// - attr(*name) -> [Symbol]
/// - attr(name, true) -> [Symbol]   # legacy form
///
/// Defines accessor methods. The legacy two-argument form `attr(name, true)`
/// defines both a reader and writer; `attr(name, false)` defines only a
/// reader. Otherwise (modern form) every argument is treated as a name and
/// only readers are defined.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/attr.html]
#[monoruby_builtin]
fn attr(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let visi = scope_defaults_for(vm, globals, class_id).0;
    let mut ary = Array::new_empty();
    // Root the fresh result Array: the warning and the
    // `#to_str`/`#to_sym` coercions below re-enter Ruby while it lives
    // only in this Rust local.
    vm.with_temp_scope(|vm| {
    vm.temp_push(ary.into());

    // Detect the legacy `attr(name, true|false)` form.
    let legacy_writable = if args.len() == 2 {
        let second = args[1];
        if second.id() == Value::bool(true).id() {
            Some(true)
        } else if second.id() == Value::bool(false).id() {
            Some(false)
        } else {
            None
        }
    } else {
        None
    };

    if let Some(writable) = legacy_writable {
        // CRuby emits "boolean argument is obsoleted" when $VERBOSE is
        // true (i.e. ruby -W2). $VERBOSE defaults to nil/false; only
        // `true` triggers the warning, matching CRuby's `rb_warning`
        // gating used here.
        if globals
            .get_gvar(IdentId::get_id("$VERBOSE"))
            .is_some_and(|v| v == Value::bool(true))
        {
            crate::value::emit_verbose_warning(
                vm,
                globals,
                "boolean argument is obsoleted",
            )?;
        }
        let arg_name = attr_name_id(vm, globals, lfp.self_val(), args[0])?;
        let method_name = vm.define_attr_reader(globals, class_id, arg_name, visi)?;
        ary.push(Value::symbol(method_name));
        if writable {
            let method_name = vm.define_attr_writer(globals, class_id, arg_name, visi)?;
            ary.push(Value::symbol(method_name));
        }
    } else {
        for v in args.iter() {
            let arg_name = attr_name_id(vm, globals, lfp.self_val(), *v)?;
            let method_name = vm.define_attr_reader(globals, class_id, arg_name, visi)?;
            ary.push(Value::symbol(method_name));
        }
    }
    Ok(ary.into())
    })
}

///
/// ### Module#attr_accessor
///
/// - attr_accessor(*name) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/attr_accessor.html]
#[monoruby_builtin]
fn attr_accessor(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let visi = scope_defaults_for(vm, globals, class_id).0;
    // The result array is a bare heap object held only by this native
    // frame, but define_attr_* runs the Ruby `method_added` hook, whose
    // poll points can GC — root the array on the temp stack for the
    // duration or a collection there frees it out from under us.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        for v in rest.iter() {
            let arg_name = attr_name_id(vm, globals, lfp.self_val(), *v)?;
            let method_name = vm.define_attr_reader(globals, class_id, arg_name, visi)?;
            vm.temp_array_push(Value::symbol(method_name));
            let method_name = vm.define_attr_writer(globals, class_id, arg_name, visi)?;
            vm.temp_array_push(Value::symbol(method_name));
        }
        Ok(vm.temp_at(vm.temp_len() - 1))
    })
}

///
/// ### Module#attr_reader
///
/// - attr_reader(*name) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/attr_reader.html]
#[monoruby_builtin]
fn attr_reader(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let visi = scope_defaults_for(vm, globals, class_id).0;
    // See attr_accessor: the result array must be temp-rooted across the
    // method_added hook.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        for v in rest.iter() {
            let arg_name = attr_name_id(vm, globals, lfp.self_val(), *v)?;
            let method_name = vm.define_attr_reader(globals, class_id, arg_name, visi)?;
            vm.temp_array_push(Value::symbol(method_name));
        }
        Ok(vm.temp_at(vm.temp_len() - 1))
    })
}

///
/// ### Module#attr_writer
///
/// - attr_writer(*name) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/attr_writer.html]
#[monoruby_builtin]
fn attr_writer(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let visi = scope_defaults_for(vm, globals, class_id).0;
    // See attr_accessor: the result array must be temp-rooted across the
    // method_added hook.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        for v in rest.iter() {
            let arg_name = attr_name_id(vm, globals, lfp.self_val(), *v)?;
            let method_name = vm.define_attr_writer(globals, class_id, arg_name, visi)?;
            vm.temp_array_push(Value::symbol(method_name));
        }
        Ok(vm.temp_at(vm.temp_len() - 1))
    })
}

///
/// ### Module#autoload
///
/// - autoload(const_name, feature) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/autoload.html]
#[monoruby_builtin]
fn autoload(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    autoload_on(vm, globals, lfp.self_val(), arg0, arg1, pc)
}

/// `rb_str_quote_unprintable`: *s* as it is when it is printable and
/// in the result encoding (`default_internal`, else `default_external`)
/// or ASCII only, and escaped (`rb_str_escape`) otherwise — how CRuby's
/// `QUOTE_ID` shows a name in a message. Answered as UTF-8 text: a name
/// kept as it is in another encoding is valid UTF-8 or ASCII here only
/// when that encoding is UTF-8, so anything else is escaped.
pub(crate) fn quote_unprintable(store: &Store, s: &RStringInner) -> String {
    let enc = s.encoding();
    let resenc = if store.inspect_escape() {
        store.inspect_escape_encoding()
    } else {
        crate::value::Encoding::UTF8
    };
    let bytes = s.as_bytes();
    let printable = match std::str::from_utf8(bytes) {
        Ok(text) if bytes.is_ascii() => text.bytes().all(|b| (0x20..0x7f).contains(&b)),
        Ok(text) => {
            matches!(enc, crate::value::Encoding::Utf8(_))
                && enc == resenc
                && text.chars().all(|c| !c.is_control())
        }
        Err(_) => false,
    };
    if printable {
        // SAFETY: checked to be UTF-8 above.
        unsafe { std::str::from_utf8_unchecked(bytes) }.to_string()
    } else {
        crate::builtins::encoding::str_escape(s)
    }
}

/// The name of *class* as a message shows it through `% "PRIsVALUE`:
/// [`quote_unprintable`].
pub(super) fn class_name_quoted(store: &Store, class: ClassId) -> String {
    let name = match store.get_class_path_raw(class) {
        Some((name, enc)) => RStringInner::from_encoding(&name, enc),
        None => RStringInner::from_string(store.get_class_name(class)),
    };
    quote_unprintable(store, &name)
}

/// Shared body of `Module#autoload` and `Kernel#autoload` (the latter
/// passes its caller's cbase as *target*).
pub(super) fn autoload_on(
    vm: &mut Executor,
    globals: &mut Globals,
    target: Value,
    name_arg: Value,
    feature_arg: Value,
    pc: BytecodePtr,
) -> Result<Value> {
    // `rb_to_id`: a String is interned as `String#to_sym` interns it, so
    // a US-ASCII name with 8-bit bytes is a Symbol, not an EncodingError.
    let const_name = match name_arg.try_symbol() {
        Some(sym) => sym,
        None => {
            let s = if name_arg.is_rstring().is_some() {
                name_arg
            } else {
                match name_arg.check_string_type(vm, globals)? {
                    Some(s) => s,
                    None => {
                        return Err(MonorubyErr::is_not_symbol_nor_string(
                            &globals.store,
                            name_arg,
                        ));
                    }
                }
            };
            crate::builtins::string::intern_string(&globals.store, s.as_rstring_inner())?
        }
    };
    {
        // `rb_autoload_str`'s own complaint, with no name / receiver:
        // the name `QUOTE_ID`'d.
        let name = crate::builtins::symbol::symbol_string_inner(const_name);
        if !is_const_name_bytes(name.as_bytes(), name.encoding()) {
            let shown = quote_unprintable(&globals.store, &name);
            // A plain `rb_raise`, so BINARY where a NameError about a
            // receiver is US-ASCII.
            let mut err = MonorubyErr::nameerr(format!("autoload must be constant name: {shown}"));
            if shown.is_ascii() {
                err.raw_message = Some((err.message().as_bytes().to_vec(), Encoding::Ascii8));
            }
            return Err(err);
        }
    }
    let feature = feature_arg.coerce_to_path_rstring(vm, globals)?;
    let feature_encoding = feature.encoding();
    // The name as the bytes it is: a feature in another encoding than
    // UTF-8 names the file of those bytes (#2235).
    let feature = crate::builtins::file::bytes_to_pathbuf(feature.as_bytes());
    if feature.as_os_str().is_empty() {
        return Err(MonorubyErr::argumenterr("empty feature name"));
    }
    let class_id = target.as_class_id();
    // `rb_autoload_str`: nothing to do for a constant that is there, not
    // even for a frozen module.
    if globals
        .store
        .get_constant(class_id, const_name)
        .is_some_and(|state| state.is_defined_for_autoload())
    {
        return Ok(Value::nil());
    }
    // CRuby raises a `FrozenError` *before* recording any autoload state so
    // that `frozen_module.autoload :Foo, ...` neither installs the entry
    // nor stores the constant name.
    target.ensure_not_frozen(&globals.store)?;
    // `autoload :Foo, path` naming a file that is already loaded (or is
    // the current `require`'s in-flight file) still *registers*: CRuby
    // lists the constant in `Module#constants`, fires `const_added`,
    // and brings the entry back to life if the feature ever leaves
    // `$LOADED_FEATURES`. What it does not do is leave anything to
    // load, so the entry is born retired — `autoload?` answers nil and
    // `const_defined?` false for as long as the file stays loaded.
    let already_loaded = autoload_feature_already_loaded(globals, &feature);
    globals
        .store
        .set_constant_autoload(class_id, const_name, feature, feature_encoding);
    // The name may now resolve here where it resolved further out before.
    globals.const_name_changed(const_name);
    if already_loaded {
        globals
            .store
            .set_autoload_state(class_id, const_name, AutoloadState::Consumed);
    }
    // Record the autoload call-site as the constant's source
    // location so `Module#const_source_location(:Foo)` returns the
    // `autoload` line until the load actually happens — once the
    // loaded file assigns the constant, that assignment overwrites
    // this entry via `Executor::set_constant`'s recording.
    if let Some(caller) = vm.cfp().prev()
        && let Some(location) = caller_source_location_with_pc(globals, caller, pc)
    {
        globals.store[class_id].record_constant_location(const_name, location);
    }
    let receiver = globals.store[class_id].get_module().into();
    vm.invoke_method_inner(
        globals,
        IdentId::CONST_ADDED,
        receiver,
        &[Value::symbol(const_name)],
        None,
        None,
    )?;
    Ok(Value::nil())
}

///
/// ### Module#__core_autoload
///
/// - __core_autoload(name, feature) -> nil
///
/// `autoload` for the constants CRuby has from the start and monoruby
/// loads when they are first named (`builtins/startup.rb`). A program must
/// not see the difference: `AutoloadEntry::core`.
#[monoruby_builtin]
fn core_autoload(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    name: Value,
    feature: Value,
) -> Result<Value> {
    let target = lfp.self_val();
    autoload_on(vm, globals, target, name, feature, pc)?;
    let name = name.expect_symbol_or_string(globals)?;
    globals.store.set_autoload_core(target.as_class_id(), name);
    Ok(Value::nil())
}

///
/// ### Module#__core_autoload?
///
/// - __core_autoload?(name) -> bool
///
/// Is the constant registered by `__core_autoload` and not loaded yet?
#[monoruby_builtin]
fn core_autoload_query(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    name: Value,
) -> Result<Value> {
    let name = name.expect_symbol_or_string(globals)?;
    let module = lfp.self_val().as_class();
    Ok(Value::bool(
        pending_autoload(globals, module, name, false).is_some_and(|entry| entry.core),
    ))
}

///
/// ### Module#autoload?
///
/// - autoload?(name, inherit = true) -> String | nil
///
/// Returns the file path that would be autoloaded for the given constant
/// `name`, or `nil` if no autoload is registered (or the constant has already
/// been loaded). When `inherit` is true (the default), the receiver's
/// ancestors are also searched.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/autoload=3f.html]
#[monoruby_builtin]
fn autoload_query(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    // No symbol for the name means no autoload is registered under it;
    // answer without interning (a query must not grow the symbol table).
    let Some(name) = arg0.expect_symbol_or_existing_to_str(vm, globals)? else {
        return Ok(Value::nil());
    };
    let inherit = arg1.is_none() || arg1.unwrap().as_bool();
    autoload_query_on(globals, lfp.self_val().as_class(), name, inherit)
}

/// Shared body of `Module#autoload?` and `Kernel#autoload?` (the
/// latter passes its caller's cbase).
pub(super) fn autoload_query_on(
    globals: &Globals,
    module: Module,
    name: IdentId,
    inherit: bool,
) -> Result<Value> {
    Ok(match pending_autoload(globals, module, name, inherit) {
        Some(entry) if !entry.core => entry.feature_value(),
        _ => Value::nil(),
    })
}

/// The autoload that naming the constant would run now, if any.
fn pending_autoload(
    globals: &Globals,
    module: Module,
    name: IdentId,
    inherit: bool,
) -> Option<&AutoloadEntry> {
    let mut module = module;
    loop {
        if let Some(state) = globals.store.get_constant(module.id(), name) {
            // A loaded constant, and a `TOPLEVEL_BINDING` that has not
            // been built yet, both have no autoload to report.
            let entry = state.autoload_entry()?;
            return match entry.state {
                // CRuby 3.0+: to the thread running the load,
                // `autoload?` is nil — that thread is past the point
                // where an autoload is pending, there being nothing
                // left for it to schedule. Every other thread still
                // has one pending and gets the path, exactly as it
                // would before the load started.
                AutoloadState::Loading { .. } if entry.loading_here() => None,
                // The entry's file has already run while it was
                // registered, so there is nothing left to
                // schedule — unless the feature has since left
                // `$LOADED_FEATURES`, which makes it live again.
                AutoloadState::Consumed if !autoload_pending(globals, &entry.feature) => None,
                // The file is running on this thread — for another
                // constant registered to it. CRuby finds the feature
                // provided (`check_autoload_required`), so nothing is
                // pending until the load is over (#2128).
                AutoloadState::Idle if autoload_running_here(globals, &entry.feature) => None,
                AutoloadState::Idle | AutoloadState::Consumed | AutoloadState::Loading { .. } => {
                    Some(entry)
                }
            };
        }
        if !inherit {
            return None;
        }
        module = module.superclass()?;
    }
}

/// Resolve `feature` to a candidate path (absolute, relative, or
/// $LOAD_PATH-searched) and check whether that path is already a member
/// of `$LOADED_FEATURES` *or* is currently being executed by an
/// in-flight `require`. This is what CRuby's `rb_autoload_str` checks
/// before installing an autoload entry — if the file is already
/// loaded/loading, the autoload registration is a no-op.
/// Is a *retired* autoload entry live again?
///
/// Retirement is not permanent: it says "this entry's file has already
/// run while the entry was registered", and CRuby re-checks that
/// against `$LOADED_FEATURES` on every read (`check_autoload_required`).
/// Drop the feature and the entry has something to load once more, so
/// `autoload?` answers the path again and `const_defined?` true.
///
/// Whether the file has run is what separates this from a plain `Idle`
/// entry, which stays pending even when the feature is loaded: a file
/// loaded by *another* constant's autoload never gave this one its
/// chance. See `Executor::require`, which retires only on a direct
/// `require`.
pub(crate) fn autoload_pending(globals: &Globals, feature: &std::path::Path) -> bool {
    !autoload_resolution_candidates(globals, feature)
        .iter()
        .any(|path| globals.is_feature_provided(path))
}

fn autoload_feature_already_loaded(globals: &Globals, feature: &std::path::Path) -> bool {
    let candidates = autoload_resolution_candidates(globals, feature);
    for path in &candidates {
        if globals.is_feature_provided(path) || globals.is_loading_here(path) {
            return true;
        }
    }
    false
}

/// Whether `feature` names a file this thread is in the middle of
/// `require`ing, as far as that can be told without running anything:
/// the candidates `$LOAD_PATH` gives it, and the stub tree's.
///
/// This is the question the non-triggering readers of an autoload ask
/// (`autoload?`, `const_defined?`, `defined?`). CRuby's
/// `check_autoload_required` finds a feature that is being loaded
/// "provided", so to the thread running the file an autoload registered
/// to it has nothing left to load: `autoload?` is nil and
/// `const_defined?` false until the load is over (#2128). A file `load`
/// runs provides no feature and does not count.
pub(crate) fn autoload_running_here(globals: &Globals, feature: &std::path::Path) -> bool {
    // Nearly every autoload is asked about while no file of its name is
    // running; tell by the file name alone, before resolving anything.
    let Some(stem) = feature.file_stem() else {
        return false;
    };
    if !globals.is_loading_stem_here(stem) {
        return false;
    }
    let name = feature.to_string_lossy();
    if autoload_resolution_candidates(globals, feature)
        .iter()
        .any(|path| globals.is_loading_here(path))
    {
        return true;
    }
    // A bare feature may also resolve into the stub tree, which is
    // searched ahead of `$LOAD_PATH` and is not listed on it.
    if feature.is_absolute() || name.starts_with("./") || name.starts_with("../") {
        return false;
    }
    crate::globals::stub_dirs().iter().any(|dir| {
        let path = dir.join(feature);
        if path.extension().is_some() && globals.is_loading_here(&path) {
            return true;
        }
        ["rb", "so"].into_iter().any(|ext| {
            let mut name = path.clone().into_os_string();
            name.push(".");
            name.push(ext);
            globals.is_loading_here(std::path::Path::new(&name))
        })
    })
}

/// Whether `feature` names a file this thread is in the middle of
/// loading.
///
/// CRuby's `check_autoload_required` finds such a feature "provided" and
/// leaves the autoload alone: the constant reads as undefined for now,
/// its registration stays, and the file — which is still running — may
/// yet define it. Dispatching `require` instead could only answer false,
/// with a "circular require" warning on the way and an "Expected … to
/// define …" one after it. The prism gem relies on this: `prism/visitor`
/// is the autoload target of both `BasicVisitor` and `Visitor`, and
/// `class Visitor < BasicVisitor` looks `Visitor` up while the file
/// runs for `BasicVisitor` (#2116).
pub(crate) fn autoload_feature_in_flight(
    vm: &mut Executor,
    globals: &mut Globals,
    feature: &std::path::Path,
) -> bool {
    if autoload_running_here(globals, feature) {
        return true;
    }
    // Whatever else the feature would resolve to: an installed gem's
    // file, a host bundler's.
    let Some(stem) = feature.file_stem() else {
        return false;
    };
    let name = feature.to_string_lossy();
    if !globals.is_loading_stem_here(stem)
        || feature.is_absolute()
        || name.starts_with("./")
        || name.starts_with("../")
    {
        return false;
    }
    globals.search_lib(vm, feature).is_some_and(|found| {
        let found =
            crate::globals::lexically_normalize(&std::path::absolute(&found).unwrap_or(found));
        globals.is_loading_here(&found)
    })
}

/// Build the list of candidate canonical paths that the given autoload
/// `feature` might resolve to. Mirrors the search rules in
/// `Globals::require_lib`/`search_lib` but only returns the paths so we
/// can probe for already-loadedness without performing I/O.
fn autoload_resolution_candidates(
    globals: &Globals,
    raw: &std::path::Path,
) -> Vec<std::path::PathBuf> {
    use std::collections::HashSet;
    use std::path::PathBuf;
    let mut out: Vec<PathBuf> = Vec::new();
    // Keep the candidates unique, but not by re-scanning what is already
    // there: `PathBuf`'s `==` walks both paths component by component, so
    // this was quadratic in `$LOAD_PATH` — one candidate per entry per
    // extension, each compared against every candidate before it. A Rails
    // app's 166 entries make 332 candidates and ~55,000 whole-path
    // comparisons per resolution, and Zeitwerk asks for a resolution on
    // every missing constant. A callgrind run of ruby-bench's lobsters
    // (boot included) spent 42% of its instructions inside
    // `std::path::Components`. A `HashSet` answers the same question in
    // one hash of the path — `Hash` for `Path` is component-wise too, so
    // it agrees with `==` exactly.
    let mut seen: HashSet<PathBuf> = HashSet::new();
    let push = |out: &mut Vec<PathBuf>, seen: &mut HashSet<PathBuf>, p: PathBuf| {
        if seen.insert(p.clone()) {
            out.push(p);
        }
    };
    let feature = crate::builtins::file::pathbuf_bytes(raw);
    let with_ext = |p: &std::path::Path| -> Vec<PathBuf> {
        if p.extension().is_some() {
            vec![p.to_path_buf()]
        } else {
            let mut rb = p.to_path_buf();
            rb.set_extension("rb");
            let mut so = p.to_path_buf();
            so.set_extension("so");
            vec![rb, so]
        }
    };
    // Normalise candidates with `path::absolute` (expand `.`/`..`, no
    // symlink resolution) — NOT `canonicalize`. `require_lib_file`
    // registers `$LOADED_FEATURES` entries and `Globals::loading_features`
    // in the `path::absolute` form, so the already-loaded / currently-
    // loading probes below must use the same representation or they miss
    // on macOS where `/tmp`→`/private/tmp` (and `/var/folders`→
    // `/private/var/folders`) symlinks make the two diverge.
    let norm = |p: PathBuf| std::path::absolute(&p).unwrap_or(p);
    if feature.starts_with(b"/") {
        for c in with_ext(raw) {
            push(&mut out, &mut seen, norm(c));
        }
        return out;
    }
    if feature.starts_with(b"./") || feature.starts_with(b"../") {
        if let Ok(cwd) = std::env::current_dir() {
            let resolved = cwd.join(raw);
            for c in with_ext(&resolved) {
                push(&mut out, &mut seen, norm(c));
            }
        }
        return out;
    }
    // Bare feature: search every $LOAD_PATH entry.
    for lib in globals.get_load_path().as_array().iter() {
        let lib = match lib.is_str() {
            Some(s) => s,
            None => continue,
        };
        let joined = PathBuf::from(lib).join(raw);
        for c in with_ext(&joined) {
            push(&mut out, &mut seen, norm(c));
        }
    }
    out
}

///
/// ### Module#class_eval
///
/// - module_eval(expr, fname = "(eval)", lineno = 1) -> object
/// - module_eval {|mod| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/class_eval.html]
#[monoruby_builtin]
fn class_eval(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let module = lfp.self_val().as_class();
    let args = lfp.arg(0).as_array();
    let supplied = args.len();

    // CRuby: `class_eval` accepts at most 3 args (expr, fname, lineno);
    // anything more is an ArgumentError. The reported range is `1..3`
    // because the string form requires the expression argument; the
    // no-arg block form is a separate dispatch and never reaches this
    // arity check.
    if supplied > 3 {
        return Err(MonorubyErr::argumenterr(format!(
            "wrong number of arguments (given {supplied}, expected 1..3)"
        )));
    }

    if let Some(bh) = lfp.block() {
        if supplied != 0 {
            return Err(MonorubyErr::wrong_number_of_arg(0, supplied));
        }
        vm.module_eval(globals, module, bh)
    } else if supplied >= 1 {
        let expr = crate::builtins::eval_source_bytes(vm, globals, args[0])?;
        let cfp = vm.cfp();
        let caller_cfp = cfp.prev().unwrap();
        // The eval body is anchored to the Ruby scope that *wrote* the
        // call — its locals and its lexical nesting — which is not the
        // immediate caller when we were reached through a builtin
        // (`send`, a Rust helper, mspec, …). The location below still
        // comes from the immediate caller, whose pc we were handed.
        let outer_cfp = caller_cfp.nearest_ruby_frame();
        crate::codegen::runtime::convert_frame_for_capture(vm, cfp, outer_cfp)?;
        let path = if supplied >= 2 {
            crate::builtins::eval_file_name(vm, globals, args[1])?
        } else {
            crate::builtins::default_eval_file_name(globals, caller_cfp, pc)
        };
        let lineno: i64 = if supplied >= 3 {
            args[2].num2long(vm, globals)?
        } else {
            1
        };

        let src_encoding = crate::builtins::eval_src_encoding(args[0]);
        let script = super::tracepoint::eval_script(globals, args[0], &expr);
        let fid = globals.compile_script_eval(
            expr,
            path,
            outer_cfp,
            Some(module.id()),
            lineno,
            src_encoding,
        );
        // The parse's warnings, before the body runs — as `eval` and
        // `instance_eval` print theirs — and before the SyntaxError of
        // a source that does not compile.
        let fid = vm.flush_compile_warnings_with(globals, fid)?;
        if let Some(script) = script {
            super::tracepoint::script_compiled(vm, globals, script, Some(fid))?;
        }
        let proc = ProcData::new(outer_cfp.lfp(), fid);
        // A `def` in the string lands on the module, as in the block
        // form. The compiled eval body itself receives the module as its
        // lexical context via `compile_script_eval`'s 4th argument, so
        // `module Foo; end` / `X = ...` inside the string see `module` as
        // the lexical owner too.
        vm.invoke_block_with_self(
            globals,
            &proc,
            module.get(),
            ScopeWord::CLASS_EVAL,
            &[],
            None,
        )
    } else {
        Err(MonorubyErr::wrong_number_of_arg_range(0, 1..=3))
    }
}

///
/// ### Module#class_exec
///
/// - class_exec(*args) {|*args| ... } -> object
/// - module_exec(*args) {|*args| ... } -> object
///
/// Evaluates the given block in the context of the module, passing any
/// arguments through to the block. Unlike `class_eval`, this form does not
/// accept a string.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/class_exec.html]
#[monoruby_builtin]
fn class_exec(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    let module = lfp.self_val().as_class();
    let bh = lfp
        .block()
        .ok_or_else(|| MonorubyErr::localjumperr("no block given"))?;
    let data = vm.get_block_data(globals, bh)?;
    // As `instance_exec`: the block's parameters decide what becomes of
    // the keywords (#2873).
    let kw = proc::passed_keywords(kw);
    // `def` inside lands on the receiver, but `module Foo; end` /
    // `X = ...` use the block's captured lexical scope (matches CRuby).
    vm.invoke_block_with_self(
        globals,
        &data,
        module.get(),
        ScopeWord::CLASS_EVAL,
        args,
        kw,
    )
}

///
/// ### Module#ancestors
///
/// - ancestors -> [Class, Module]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/ancestors.html]
#[monoruby_builtin]
fn ancestors(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let v = globals
        .ancestors(class_id)
        .into_iter()
        .map(|m| m.into())
        .collect();
    Ok(Value::array_from_vec(v))
}

///
/// ### Module#subclasses
///
/// - subclasses -> [Class]
///
/// Returns an array of the immediate (direct) subclasses of the receiver. Does
/// not include modules included via `include`/`prepend`, nor singleton classes.
/// Defined on `Class` (`init`), though it lives in this file.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Class/i/subclasses.html]
#[monoruby_builtin]
fn subclasses(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    Ok(Value::array_from_vec(
        globals.store.get_direct_subclasses(class_id),
    ))
}

///
/// ### Module#const_defined?
///
/// - const_defined?(name, inherit = true) -> bool
///
/// Returns true if the named constant is defined on the receiver (or on an
/// ancestor when `inherit` is true). Visibility is *not* checked: private
/// constants are still considered defined.
///
/// https://docs.ruby-lang.org/ja/latest/method/Module/i/const_defined=3f.html]
#[monoruby_builtin]
fn const_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let module = lfp.self_val().as_class();
    let inherit = arg1.is_none() || arg1.unwrap().as_bool();
    // CRuby's `Module#const_defined?` does not trigger autoload for
    // the final segment (since Ruby 2.0 — `rb_const_defined` calls
    // `rb_const_defined_0` with `autoload_load = FALSE`). The
    // intermediate qualifiers in a path string like `"A::B::C"` are
    // still resolved through the regular triggering lookup so we can
    // walk into the right class.
    let found = with_constant_path(vm, globals, arg0, |vm, globals, path| {
        probe_constant_path(vm, globals, module, path, inherit)
    })?;
    Ok(Value::bool(found))
}

///
/// ### Module#const_missing
///
/// - const_missing(name)
///
/// The default raises CRuby's `uninitialized_constant`: `uninitialized
/// constant Foo` on Object, `uninitialized constant M::Foo` on any other
/// module — `M` being its `#name`, or its `#inspect` when it has none —
/// with the name on `#name` and the module on `#receiver`. The name is
/// shown through `Symbol#to_s` each time the message is read
/// (`MonorubyErr::name_span`); a name given as anything else is shown
/// by its `to_s`, and is `#name` as it is.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/const_missing.html]
#[monoruby_builtin]
fn const_missing(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    name: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let prefix = if self_val.as_class_id() == OBJECT_CLASS {
        None
    } else {
        let shown = match vm.invoke_method_inner(
            globals,
            IdentId::get_id("name"),
            self_val,
            &[],
            None,
            None,
        ) {
            Ok(v) if !v.is_nil() => Some(v),
            _ => vm
                .invoke_method_inner(globals, IdentId::INSPECT, self_val, &[], None, None)
                .ok(),
        };
        Some(
            shown
                .and_then(|v| {
                    v.is_rstring_inner()
                        .map(|s| (s.as_bytes().to_vec(), s.encoding()))
                })
                .unwrap_or_else(|| {
                    let name = globals.store.get_class_name(self_val.as_class_id());
                    (name.into_bytes(), Encoding::UTF8)
                }),
        )
    };
    // The module's name is a String too, formatted in like the constant's.
    let (prefix, raw_prefix) = match prefix {
        None => (String::new(), None),
        Some((name, enc)) => (
            format!("{}::", String::from_utf8_lossy(&name)),
            (!name.is_ascii() && enc != Encoding::UTF8).then_some((name, enc)),
        ),
    };
    if let Some((class, class_enc)) = raw_prefix {
        let shown = match name.try_symbol() {
            Some(sym) => crate::builtins::symbol::symbol_string_inner(sym),
            None => vm.obj_as_string(globals, name)?.as_rstring_inner().clone(),
        };
        let mut buf = crate::globals::MessageBuf::default();
        buf.push_ascii("uninitialized constant ");
        buf.push(&globals.store, &class, class_enc);
        buf.push_ascii("::");
        buf.push(&globals.store, shown.as_bytes(), shown.encoding());
        return Err(crate::builtins::kernel::name_error_reflection_buf(
            globals, buf, name, self_val,
        ));
    }
    if let Some(sym) = name.try_symbol() {
        return Err(MonorubyErr::nameerr_showing(
            format_args!("uninitialized constant {prefix}"),
            sym,
            format_args!(""),
            Some(self_val),
        ));
    }
    // The String is formatted into the message as its own bytes, in its
    // own encoding (`const_get` with an EUC-JP name no Symbol exists for).
    let shown = vm.obj_as_string(globals, name)?;
    let shown = shown.as_rstring_inner();
    let (bytes, enc) = (shown.as_bytes().to_vec(), shown.encoding());
    Err(crate::builtins::kernel::name_error_reflection_bytes(
        globals,
        &format!("uninitialized constant {prefix}"),
        &bytes,
        enc,
        "",
        name,
        self_val,
    ))
}

///
/// ### Module#const_get
///
/// - const_get(name, inherit = true) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/const_get.html]
#[monoruby_builtin]
fn const_get(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let module = lfp.self_val().as_class();
    let inherit = arg1.is_none() || arg1.unwrap().as_bool();
    with_constant_path(vm, globals, arg0, |vm, globals, path| {
        lookup_constant_path(vm, globals, module, path, inherit)
    })
}

/// `rb_is_const_name` of a name's bytes in *enc*: a character that
/// starts a constant name ([`is_const_start`]), then name characters
/// ([`ident_chars_from`]). Nothing in an encoding that is not
/// ASCII-compatible is a name.
pub(crate) fn is_const_name_bytes(bytes: &[u8], enc: crate::value::Encoding) -> bool {
    if !enc.is_ascii_compatible() || enc.is_cruby_dummy() {
        return false;
    }
    !bytes.is_empty() && is_const_start(bytes, enc) && ident_chars_from(bytes, enc, 0)
}

/// `is_identchar` over the characters of *bytes* from *start*: an ASCII
/// letter, digit or `_`, or any character that is not ASCII — a byte
/// that starts no character of *enc* included, which CRuby steps over
/// as one (`rb_enc_mbclen`), so a US-ASCII `"A\xE9b"` is a constant
/// name.
pub(crate) fn ident_chars_from(bytes: &[u8], enc: crate::value::Encoding, start: usize) -> bool {
    use crate::value::rvalue::PreciseLen;
    let mut pos = start;
    while pos < bytes.len() {
        let b = bytes[pos];
        if b.is_ascii() {
            if !(b.is_ascii_alphanumeric() || b == b'_') {
                return false;
            }
            pos += 1;
            continue;
        }
        match crate::value::rvalue::precise_mbclen(enc, bytes, pos) {
            PreciseLen::Char(len) => pos += len,
            _ => pos += 1,
        }
    }
    true
}

/// `rb_sym_constant_char_p`: whether the character *bytes* start with
/// starts a constant name in *enc*. An ASCII one is an uppercase letter;
/// any other is one the encoding calls uppercase (or titlecase), or —
/// in an encoding that is not Unicode — one its case folding changes.
///
/// Those tables are Onigmo's, per encoding. What they answer was asked
/// of CRuby 4.0.9 character by character: in a Unicode encoding the
/// Unicode properties; in the single-byte encodings with case tables
/// the bytes in [`single_byte_const_starts`]; in the EUC-JP and
/// Shift_JIS families the full-width Latin, Greek and Cyrillic capital
/// letters (the only letters with a case mapping there); and in every
/// other encoding (the Chinese and Korean sets, BINARY, the code pages
/// without case tables) no character that is not ASCII.
pub(crate) fn is_const_start(bytes: &[u8], enc: crate::value::Encoding) -> bool {
    let Some(&first) = bytes.first() else {
        return false;
    };
    if first.is_ascii() {
        return first.is_ascii_uppercase();
    }
    is_const_start_nonascii(bytes, enc)
}

#[cold]
fn is_const_start_nonascii(bytes: &[u8], enc: crate::value::Encoding) -> bool {
    use crate::value::Encoding as E;
    let first = bytes[0];
    let two = bytes
        .get(1)
        .map(|second| u16::from_be_bytes([first, *second]));
    match enc {
        // CESU-8 stores the Basic Multilingual Plane as UTF-8 does.
        E::Utf8(_) => unicode_const_start(bytes),
        _ if enc.name() == "CESU-8" => unicode_const_start(bytes),
        E::EucJp(_) => {
            two.is_some_and(|c| matches!(c, 0xA3C1..=0xA3DA | 0xA6A1..=0xA6B8 | 0xA7A1..=0xA7C1))
        }
        E::Sjis(_) => {
            two.is_some_and(|c| matches!(c, 0x8260..=0x8279 | 0x839F..=0x83B6 | 0x8440..=0x8460))
        }
        _ => single_byte_const_starts(enc.name()) >> (first - 0x80) & 1 != 0,
    }
}

/// The first character of a UTF-8 name: uppercase or titlecase.
fn unicode_const_start(bytes: &[u8]) -> bool {
    let len = bytes.len().min(4);
    let c = match std::str::from_utf8(&bytes[..len]) {
        Ok(s) => s.chars().next(),
        Err(e) => std::str::from_utf8(&bytes[..e.valid_up_to()])
            .ok()
            .and_then(|s| s.chars().next()),
    };
    c.is_some_and(|c| {
        c.is_uppercase()
            // General category Lt: the titlecase digraphs and the Greek
            // letters with a prosgegrammeni.
            || matches!(
                c,
                '\u{01C5}'
                    | '\u{01C8}'
                    | '\u{01CB}'
                    | '\u{01F2}'
                    | '\u{1F88}'..='\u{1F8F}'
                    | '\u{1F98}'..='\u{1F9F}'
                    | '\u{1FA8}'..='\u{1FAF}'
                    | '\u{1FBC}'
                    | '\u{1FCC}'
                    | '\u{1FFC}'
            )
    })
}

/// The bytes 0x80..=0xFF that start a constant name in a single-byte
/// encoding, bit `b - 0x80` set for byte `b` — as CRuby 4.0.9 answers
/// `const_defined?("<b>x")`. Some rows carry the quirks of Onigmo's
/// ctype tables (Windows-1252 0xAF, Windows-1250 0xD7).
fn single_byte_const_starts(name: &str) -> u128 {
    match name {
        "ISO-8859-1" => 0x000000007f7fffff0000000000000000,
        "ISO-8859-10" => 0x000000007fffffff0000df7e00000000,
        "ISO-8859-13" => 0x000000007f7fffff0000850000000000,
        "ISO-8859-14" => 0x000000007fffffff2895955200000000,
        "ISO-8859-15" => 0x000000007f7fffff5010004000000000,
        "ISO-8859-16" => 0x000000007fffffff5014945a00000000,
        "ISO-8859-2" => 0x000000007f7fffff0000de6a00000000,
        "ISO-8859-3" => 0x000000007f7efff700009e4200000000,
        "ISO-8859-4" => 0x000000007f7fffff20005e6a00000000,
        "ISO-8859-5" => 0x000000000000ffffffffdffe00000000,
        "ISO-8859-7" => 0x000000000ffbfffed740000000000000,
        "ISO-8859-9" => 0x000000007f7fffff0000000000000000,
        "KOI8-R" => 0xffffffff000000000008000000000000,
        "KOI8-U" => 0xffffffff0000000020d8000000000000,
        "Windows-1250" => 0x000000007fffffff100084280000f400,
        "Windows-1251" => 0x00000000ffffffff2004852a0000f403,
        "Windows-1252" => 0x000000007fffffff0000800080005400,
        "Windows-1253" => 0x000000000ffbfffed740000400000000,
        "Windows-1254" => 0x000000007f7fffff0000000080001400,
        "Windows-1257" => 0x000000007f7fffff0000850000000000,
        _ => 0,
    }
}

/// One segment of a [`ConstPath`] that is a constant name, as the walk
/// reaches it (`rb_check_id_cstr`'s answer for it then).
enum ConstSeg {
    /// The name, as the Symbol that exists for it.
    Id(IdentId),
    /// A name no Symbol exists for — so nothing is defined under it, and
    /// it is not interned to find that out. The segment as a String (the
    /// path itself when the segment is all of it), which is what a
    /// NameError about it carries as `#name`.
    Unknown(Value),
}

/// What stops the walk of a [`ConstPath`] after its segments.
enum ConstPathBad {
    /// The name given is the wrong one: a Symbol that is no constant
    /// name, or a String path malformed at that point (empty, an empty
    /// segment, a lone `:`, a trailing `::`).
    Whole,
    /// The segment at this byte range of the path, which is no constant
    /// name.
    Seg(std::ops::Range<usize>),
    /// The segment at this byte range of the path, which is broken in the
    /// path's encoding.
    Broken(std::ops::Range<usize>),
}

/// A constant path given to `const_get` / `const_defined?` /
/// `const_source_location`, as far as it can be walked.
///
/// The walk runs Ruby (an autoload's `require`, a `const_missing`), so
/// the only object this holds is the path itself, which the walk keeps
/// on the temp stack ([`with_constant_path`]). A segment's Symbol is
/// looked for, and its String or the NameError made, when the walk
/// reaches it, as in CRuby: one made earlier would be freed by a
/// collection in that Ruby, and a Symbol the Ruby made (an autoloaded
/// file defining the next segment) would be missed.
struct ConstPath {
    /// A String path that starts with `::` is looked up from Object.
    start_at_object: bool,
    /// The byte ranges, in `bytes`, of the leading segments that are
    /// constant names.
    segs: Vec<std::ops::Range<usize>>,
    /// What stops the walk after `segs`: the "wrong constant name"
    /// NameError of the first segment that is no constant name (or of
    /// the whole path, when it is malformed at that point), or the
    /// EncodingError of one broken in its encoding (#1987). CRuby
    /// validates a segment only when the walk reaches it, so
    /// `"Nope::bad"` is an uninitialized `Nope` and `"X::y"` with a
    /// non-module `X` a TypeError before `y` is looked at.
    bad: Option<ConstPathBad>,
    /// The path as given (a Symbol, or the String), for messages.
    path: Value,
    /// The path's bytes (a Symbol's name), in its encoding.
    bytes: Vec<u8>,
    enc: crate::value::Encoding,
}

impl ConstPath {
    /// The index of the path's final segment, `None` when the walk
    /// ends in [`Self::bad`] instead.
    fn last_idx(&self) -> Option<usize> {
        match self.bad {
            Some(_) => None,
            None => Some(self.segs.len() - 1),
        }
    }

    /// Segment *i*: its Symbol when one of that name exists by now
    /// (the Symbol given, for a Symbol path), else the segment as a
    /// String.
    fn seg(&self, i: usize) -> ConstSeg {
        if let Some(sym) = self.path.try_symbol() {
            return ConstSeg::Id(sym);
        }
        let range = self.segs[i].clone();
        match existing_name_id(&self.bytes[range.clone()], self.enc) {
            Some(id) => ConstSeg::Id(id),
            None => ConstSeg::Unknown(self.seg_string(range)),
        }
    }

    /// The segment at *range* as a frozen String, or the path itself
    /// when the segment is all of it.
    fn seg_string(&self, range: std::ops::Range<usize>) -> Value {
        if range.len() == self.bytes.len() {
            return self.path;
        }
        let mut name =
            Value::string_from_inner(RStringInner::from_encoding(&self.bytes[range], self.enc));
        name.set_frozen();
        name
    }

    /// The error [`Self::bad`] stands for; a NameError carries *receiver* and —
    /// as `#name` — the path given when it is wrong as a whole, else the
    /// segment's Symbol when one of that name exists, the segment itself
    /// otherwise.
    fn bad_error(&self, globals: &mut Globals, receiver: Value) -> MonorubyErr {
        let (bytes, name) = match &self.bad {
            Some(ConstPathBad::Broken(range)) => {
                let seg = RStringInner::from_encoding(&self.bytes[range.clone()], self.enc);
                return crate::builtins::string::broken_symbol_error(&globals.store, &seg);
            }
            Some(ConstPathBad::Seg(range)) => {
                let seg = &self.bytes[range.clone()];
                let name = match existing_name_id(seg, self.enc) {
                    Some(id) => Value::symbol(id),
                    None => self.seg_string(range.clone()),
                };
                (seg, name)
            }
            _ => (&self.bytes[..], self.path),
        };
        crate::builtins::kernel::name_error_reflection_bytes(
            globals,
            "wrong constant name ",
            bytes,
            self.enc,
            "",
            name,
            receiver,
        )
    }

    /// `"X::y" does not refer to class/module`: a segment that has
    /// more path after it resolved to something that is no module.
    fn not_a_module(&self, store: &Store) -> MonorubyErr {
        let path = RStringInner::from_encoding(&self.bytes, self.enc);
        MonorubyErr::typeerr(format!(
            "{} does not refer to class/module",
            quote_unprintable(store, &path)
        ))
    }

    /// The error of `const_get` where segment *i* is no module and the path
    /// goes on: it looks at the bytes of the next segment first.
    fn stop_at(&self, globals: &mut Globals, i: usize, receiver: Value) -> MonorubyErr {
        match self.bad {
            Some(ConstPathBad::Broken(_)) if i + 1 == self.segs.len() => {
                self.bad_error(globals, receiver)
            }
            _ => self.not_a_module(&globals.store),
        }
    }
}

/// The Symbol named *name* (in *enc*), when one exists
/// (`rb_check_id_cstr`).
fn existing_name_id(name: &[u8], enc: crate::value::Encoding) -> Option<IdentId> {
    match std::str::from_utf8(name) {
        Ok(s) => IdentId::try_get_id(s),
        Err(_) => IdentId::try_get_id_from_bytes(name, enc),
    }
}

/// Run *walk* over the [`ConstPath`] *name_arg* denotes, with the path
/// on the temp stack: it may be the String a `#to_str` answered, which
/// nothing else holds while the walk runs Ruby (an autoload's
/// `require`, a `const_missing`), and a collection there would free it.
fn with_constant_path<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    name_arg: Value,
    walk: impl FnOnce(&mut Executor, &mut Globals, ConstPath) -> Result<T>,
) -> Result<T> {
    let path = constant_path_segments(vm, globals, name_arg)?;
    vm.with_temp_scope(|vm| {
        vm.temp_push(path.path);
        walk(vm, globals, path)
    })
}

/// Coerce *name_arg* to a Symbol or String (via `#to_str`) and split it
/// into the sequence of constant names the path denotes
/// (`rb_mod_const_get`'s reading). A Symbol is a bare name; a String
/// may be fully-qualified (`"::A::B"`: start at Object) or relative
/// (`"A::B"`).
///
/// A segment that is no constant name ends the list and is reported
/// through [`ConstPath::bad`] — as is a path malformed there (an empty
/// segment, a trailing `::`).
fn constant_path_segments(
    vm: &mut Executor,
    globals: &mut Globals,
    name_arg: Value,
) -> Result<ConstPath> {
    if let Some(sym) = name_arg.try_symbol() {
        // A Symbol is a bare name: it carries no scope qualifiers.
        let bytes = sym.get_ident_name_clone().as_bytes().to_vec();
        let enc = sym
            .symbol_encoding()
            .unwrap_or(crate::value::Encoding::UTF8);
        let (segs, bad) = if is_const_name_bytes(&bytes, enc) {
            (vec![0..bytes.len()], None)
        } else {
            (vec![], Some(ConstPathBad::Whole))
        };
        return Ok(ConstPath {
            start_at_object: false,
            segs,
            bad,
            path: name_arg,
            bytes,
            enc,
        });
    }
    let path = if name_arg.is_rstring().is_some() {
        name_arg
    } else if let Some(result) =
        crate::coerce::check_funcall(vm, globals, name_arg, IdentId::TO_STR)?
    {
        if result.is_rstring().is_none() {
            return Err(MonorubyErr::cant_convert_error(
                &globals.store,
                name_arg,
                result,
                "String",
                IdentId::TO_STR,
            ));
        }
        result
    } else {
        return Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into String",
            name_arg.builtin_class_name(&globals.store)
        ))
        .quoting(&globals.store, name_arg));
    };
    let inner = path.as_rstring_inner();
    let (bytes, enc) = (inner.as_bytes().to_vec(), inner.encoding());
    if !enc.is_ascii_compatible() || enc.is_cruby_dummy() {
        return Err(MonorubyErr::argumenterr(
            "invalid class path encoding (non ASCII)",
        ));
    }
    let well_formed = inner.is_valid_encoding();
    // `::` — being ASCII — never occurs inside a character of an
    // ASCII-compatible encoding, so the path splits bytewise.
    let start_at_object = bytes.len() > 2 && bytes.starts_with(b"::");
    let mut start = if start_at_object { 2 } else { 0 };
    let mut segs = vec![];
    let bad = loop {
        let end = bytes[start..]
            .iter()
            .position(|c| *c == b':')
            .map_or(bytes.len(), |i| start + i);
        // An empty segment (or an empty path), a lone `:` and a
        // trailing `::` make the whole path the wrong name, at the
        // segment they are met at.
        if start == end {
            break Some(ConstPathBad::Whole);
        }
        if !well_formed && !RStringInner::from_encoding(&bytes[start..end], enc).is_valid_encoding()
        {
            break Some(ConstPathBad::Broken(start..end));
        }
        let next = if end == bytes.len() {
            None
        } else if bytes[end..].starts_with(b"::") && end + 2 < bytes.len() {
            Some(end + 2)
        } else {
            break Some(ConstPathBad::Whole);
        };
        if !is_const_name_bytes(&bytes[start..end], enc) {
            break Some(ConstPathBad::Seg(start..end));
        }
        segs.push(start..end);
        match next {
            Some(next) => start = next,
            None => break None,
        }
    };
    Ok(ConstPath {
        start_at_object,
        segs,
        bad,
        path,
        bytes,
        enc,
    })
}

/// `const_missing` for the segment *name* that *scope* does not have
/// (`rb_const_missing`); whatever it answers stands in for the
/// constant. A NameError it raises is about that name.
fn call_const_missing(
    vm: &mut Executor,
    globals: &mut Globals,
    scope: Module,
    name: IdentId,
) -> Result<Value> {
    match vm.invoke_method_inner(
        globals,
        IdentId::get_id("const_missing"),
        scope.as_val(),
        &[Value::symbol(name)],
        None,
        None,
    ) {
        Err(e) if matches!(e.kind, MonorubyErrKind::Name(..)) => Err(e.nameerr_about(name, None)),
        res => res,
    }
}

/// [`call_const_missing`] for a segment no Symbol exists for
/// (`rb_mod_const_get`): the default `const_missing` raises its
/// NameError about the String itself — no Symbol is made for a name
/// that names nothing — while a `const_missing` of the scope's own is
/// called with the Symbol.
fn call_const_missing_unknown(
    vm: &mut Executor,
    globals: &mut Globals,
    scope: Module,
    name: Value,
) -> Result<Value> {
    let const_missing = IdentId::get_id("const_missing");
    let basic = globals
        .check_method(scope.as_val(), const_missing)
        .is_none_or(|fid| matches!(globals.store[fid].kind, FuncKind::Builtin { .. }));
    if !basic {
        let id = crate::builtins::string::intern_name_string(
            &globals.store,
            name.as_rstring_inner(),
        )?;
        return call_const_missing(vm, globals, scope, id);
    }
    vm.invoke_method_inner(globals, const_missing, scope.as_val(), &[name], None, None)
}

/// Walk a (possibly scoped) constant path for `Module#const_get`
/// (`rb_mod_const_get`): a segment the scope reached so far does not
/// have goes to that scope's `const_missing`, a segment with more path
/// after it has to be a class or module (TypeError), and a malformed
/// path is a NameError where the walk meets it.
fn lookup_constant_path(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Module,
    path: ConstPath,
    inherit: bool,
) -> Result<Value> {
    // Walk the scope chain. The first segment honours `inherit`; nested
    // segments are looked up directly on the resolved class (CRuby
    // scopes `Foo::Bar::Baz` like the parser would, so each `::` step
    // is a non-inherited lookup *unless* the user asked for inherited
    // and we're still at the receiver).
    let mut current = if path.start_at_object {
        globals.store[OBJECT_CLASS].get_module()
    } else {
        receiver
    };
    let last_idx = path.last_idx();
    for i in 0..path.segs.len() {
        let id = match path.seg(i) {
            ConstSeg::Id(id) => id,
            ConstSeg::Unknown(name) => {
                let v = call_const_missing_unknown(vm, globals, current, name)?;
                if Some(i) == last_idx {
                    return Ok(v);
                }
                match v.is_class_or_module() {
                    Some(m) => current = m,
                    None => return Err(path.stop_at(globals, i, receiver.as_val())),
                }
                continue;
            }
        };
        // For the *first* segment, defer to the inherit flag (and
        // implicitly walk Object for modules / superclasses for
        // classes, as `get_constant_superclass_with_class` does). For
        // later segments, only the resolved class itself is checked.
        let val = if i == 0 && inherit {
            vm.get_constant_superclass(globals, current, id)?
        } else if globals.store[current.id()].has_own_constant(id) {
            // For nested segments, restrict to *direct* lookup on the
            // resolved class (no superclass walk). `get_constant` fires
            // an autoload if one is registered; an error the autoloaded
            // file raised propagates (CRuby lets it through too), and
            // only a genuinely missing constant answers None.
            vm.get_constant(globals, current.id(), id)?
        } else {
            None
        };
        let v = match val {
            Some(v) => v,
            None => call_const_missing(vm, globals, current, id)?,
        };
        if Some(i) == last_idx {
            return Ok(v);
        }
        match v.is_class_or_module() {
            Some(m) => current = m,
            None => return Err(path.stop_at(globals, i, receiver.as_val())),
        }
    }
    Err(path.bad_error(globals, receiver.as_val()))
}

/// Like `lookup_constant_path` but probes the *final* segment without
/// firing autoload — used by `Module#const_defined?` which (since
/// Ruby 2.0) reports an autoload-registered constant as defined
/// without invoking `require`. Intermediate qualifiers still trigger
/// autoload, since we need the actual class object to walk further.
fn probe_constant_path(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Module,
    path: ConstPath,
    inherit: bool,
) -> Result<bool> {
    let mut current = if path.start_at_object {
        globals.store[OBJECT_CLASS].get_module()
    } else {
        receiver
    };
    let last_idx = path.last_idx();
    for i in 0..path.segs.len() {
        // A name no Symbol exists for is not defined anywhere.
        let ConstSeg::Id(id) = path.seg(i) else {
            return Ok(false);
        };
        if Some(i) == last_idx {
            // Final segment: non-triggering probe. For the receiver
            // (i == 0) honour `inherit`; for nested resolved classes
            // (i > 0) restrict to direct lookup, matching the
            // triggering variant.
            return Ok(if i == 0 && inherit {
                Executor::probe_constant_superclass(globals, current, id)
            } else {
                Executor::probe_constant_at(globals, current.id(), id)
            });
        }
        // Intermediate segment: resolve via the triggering path so
        // we can walk into the named class. A miss short-circuits
        // to "not defined".
        let val = if i == 0 && inherit {
            vm.get_constant_superclass(globals, current, id)?
        } else if globals.store[current.id()].has_own_constant(id) {
            match vm.get_constant_checked(globals, current.id(), id) {
                Ok(v) => Some(v),
                Err(_) => None,
            }
        } else {
            None
        };
        match val {
            Some(v) => match v.is_class_or_module() {
                Some(m) => current = m,
                None => return Err(path.not_a_module(&globals.store)),
            },
            None => return Ok(false),
        }
    }
    Err(path.bad_error(globals, receiver.as_val()))
}

///
/// ### Module#const_set
///
/// - const_set(name, value) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/const_set.html]
#[monoruby_builtin]
fn const_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    let name = crate::builtins::kernel::setter_name_id(
        vm,
        globals,
        self_val,
        arg0,
        is_const_name_bytes,
        "wrong constant name ",
        "",
    )?;
    let module = self_val.as_class().id();
    // Warn when overwriting an existing same-name constant on the
    // receiver, matching CRuby's redefinition warning.
    let location = vm.nearest_caller_location(&globals.store);
    vm.warn_already_initialized_constant(globals, module, name, location);
    globals.set_constant(module, name, val);
    // Record the call-site as the constant's source location so
    // `Module#const_source_location(:Foo)` returns `[__FILE__,
    // __LINE__]` of the `const_set` call. Walks the CFP chain to skip
    // builtin frames; falls back to no location if we can't find a
    // Ruby frame (in which case `const_source_location` will return
    // `[]`, the "C-defined" sentinel).
    if let Some(caller) = vm.cfp().prev()
        && let Some(location) = caller_source_location_with_pc(globals, caller, pc)
    {
        globals.store[module].record_constant_location(name, location);
    }
    let receiver = globals.store[module].get_module().into();
    vm.invoke_method_inner(
        globals,
        IdentId::CONST_ADDED,
        receiver,
        &[Value::symbol(name)],
        None,
        None,
    )?;
    Ok(val)
}

///
/// ### Module#const_source_location
///
/// - const_source_location(name, inherit = true) -> [String, Integer] | nil
///
/// Returns the `[file, line]` source location where the named constant was
/// last assigned, walking the ancestor chain when `inherit` is true. Returns
/// `nil` if the constant exists but has no recorded location (e.g. constants
/// defined by Rust builtins) or if the constant is not defined.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/const_source_location.html]
#[monoruby_builtin]
fn const_source_location(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let inherit = arg1.is_none() || arg1.unwrap().as_bool();
    let module = lfp.self_val().as_class();
    let result = with_constant_path(vm, globals, arg0, |_, globals, path| {
        lookup_constant_location(globals, module, path, inherit)
    })?;
    match result {
        // Constant found and recorded by user code.
        Some(Some(ConstLoc { source, line })) => Ok(Value::array2(
            crate::globals::source_path_fstring(&source),
            Value::integer(line),
        )),
        // Constant found but has no recorded location (defined in
        // Rust, e.g. `Object::String`). CRuby returns an empty array
        // here ("[] for C-defined constants").
        Some(None) => Ok(Value::array_empty()),
        // Constant not found.
        None => Ok(Value::nil()),
    }
}

/// Walk the CFP chain starting at `cfp` for the nearest Ruby (iseq)
/// frame and return the source location *of the current
/// PC* in that frame. Used by `Module#const_set` to record
/// `const_source_location` for dynamically assigned constants —
/// `mod.const_set :Foo, 1` must report the line of the `const_set`
/// call, not the start of the enclosing iseq. The `pc` argument is the
/// builtin call site's bytecode pointer, used only when the *immediate*
/// caller is itself an iseq (i.e. the receiver of `const_set`); deeper
/// iseq frames fall back to their own loc.
fn caller_source_location_with_pc(
    globals: &Globals,
    cfp: Cfp,
    pc: BytecodePtr,
) -> Option<ConstLoc> {
    let mut frame = Some(cfp);
    let mut first = true;
    while let Some(c) = frame {
        let fid = c.lfp().func_id();
        if let Some(iseq_id) = globals.store[fid].is_iseq() {
            let iseq = &globals.store[iseq_id];
            let loc = if first {
                let bc_index = iseq.get_pc_index(Some(pc));
                iseq.sourcemap[bc_index.to_usize()]
            } else {
                iseq.loc
            };
            return Some(ConstLoc {
                source: iseq.sourceinfo.clone(),
                line: iseq.sourceinfo.get_line(&loc),
            });
        }
        frame = c.prev();
        first = false;
    }
    None
}

/// Walk a (possibly scoped) constant path and return the location of the
/// resolved constant, `Some(None)` for one without. Returns `Ok(None)`
/// when no segment in the path resolves. The path is read as
/// `Module#const_get` reads it (see [`with_constant_path`]).
fn lookup_constant_location(
    globals: &mut Globals,
    receiver: Module,
    path: ConstPath,
    inherit: bool,
) -> Result<Option<Option<ConstLoc>>> {
    let mut current = if path.start_at_object {
        globals.store[OBJECT_CLASS].get_module()
    } else {
        receiver
    };
    let last_idx = path.last_idx();
    for i in 0..path.segs.len() {
        // A name no Symbol exists for is not defined anywhere.
        let ConstSeg::Id(id) = path.seg(i) else {
            return Ok(None);
        };
        // First segment honours `inherit`; later segments are looked
        // up directly on the resolved class, matching CRuby's scoped
        // resolution.
        let owner: Option<ClassId> = if i == 0 && inherit {
            let mut module = current;
            loop {
                if globals.store[module.id()].has_own_constant(id) {
                    break Some(module.id());
                }
                match module.superclass() {
                    Some(superclass) => module = superclass,
                    None => break None,
                }
            }
        } else if globals.store[current.id()].has_own_constant(id) {
            Some(current.id())
        } else {
            None
        };
        let Some(owner) = owner else {
            return Ok(None);
        };
        if Some(i) == last_idx {
            return Ok(Some(
                globals.store[owner].get_constant_location(id).cloned(),
            ));
        }
        // Resolve the value to descend into for the next segment.
        let val = match globals.store.get_constant_noautoload(owner, id) {
            Some(v) => v,
            None => return Ok(None),
        };
        match val.is_class_or_module() {
            Some(m) => current = m,
            None => return Err(path.not_a_module(&globals.store)),
        }
    }
    Err(path.bad_error(globals, receiver.as_val()))
}

///
/// ### Module#cremove_const
///
/// - remove_const(name) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/remove_const.html]
#[monoruby_builtin]
fn remove_const(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let name = crate::builtins::kernel::setter_name_check(
        vm,
        globals,
        lfp.self_val(),
        arg0,
        is_const_name_bytes,
        "'",
        "' is not allowed as a constant variable name",
    )?;
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    let module = lfp.self_val().as_class().id();
    let name = match name {
        CheckedName::Id(name) => name,
        CheckedName::Unknown(name) => {
            let before = format!("constant {}::", globals.store.get_class_name(module));
            return Err(crate::builtins::kernel::name_error_unknown(
                globals,
                &before,
                name,
                " not defined",
                lfp.self_val(),
            ));
        }
    };
    // CRuby 3.4+ emits the deprecation warning when removing a
    // deprecated constant (matches `remove_const` reading the slot
    // before deleting it). The message uses the receiver's full
    // qualified name even for anonymous modules.
    if globals
        .store
        .get_constant(module, name)
        .is_some_and(|s| s.is_deprecated())
    {
        let qualified = format!("{}::{}", module.get_name(&globals.store), name);
        crate::value::emit_deprecated_constant_warning(vm, globals, &qualified)?;
    }
    // What is removed is answered, so a constant of the core that is not
    // loaded yet is loaded first. One whose file is missing just goes.
    if globals
        .store
        .get_constant(module, name)
        .and_then(|state| state.autoload_entry())
        .is_some_and(|entry| entry.core)
        && let Err(err) = vm.get_constant(globals, module, name)
        && !matches!(err.kind(), MonorubyErrKind::Load(_))
    {
        return Err(err);
    }
    match globals.remove_constant(module, name) {
        Some(v) => Ok(v),
        None => Err(MonorubyErr::constant_not_defined(
            &globals.store,
            name,
            module,
        )),
    }
}

///
/// ### Module#constants
/// - constants(inherit = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/constants.html]
#[monoruby_builtin]
fn constants(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let class = lfp.self_val().expect_class_or_module(&globals.store)?;
    let v = if arg0.is_none() || arg0.unwrap().as_bool() {
        globals.store.get_constant_names_inherit(class)
    } else {
        globals.store.get_constant_names(class.id())
    };
    let iter = v.into_iter().map(Value::symbol);
    Ok(Value::array_from_iter(iter))
}

///
/// ### Module#define_method
/// - define_method(name, method) -> Symbol
/// - define_method(name) { ... } -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/define_method.html]
#[monoruby_builtin]
fn define_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    define_method_in(vm, globals, arg0, arg1, lfp.block(), pc, class_id, false)
}

/// The name of a `define_method` / `define_singleton_method` call:
/// `rb_check_id`, then the checks on the body, and only then a Symbol
/// made for a name that has none — so a call that is refused makes no
/// Symbol (CRuby's `rb_mod_define_method_with_visibility`).
pub(super) fn defined_method_name(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Option<Value>,
    bh: Option<BlockHandler>,
) -> Result<IdentId> {
    let name = super::kernel::checked_name(vm, globals, arg0)?;
    if let Some(body) = arg1 {
        if body.is_proc().is_none() && body.is_method().is_none() && body.is_umethod().is_none() {
            // `rb_mod_define_method` names the argument's *class*, so
            // `nil` reports `NilClass` rather than the
            // `wrong_argument_type` helper's keyword spelling.
            return Err(MonorubyErr::typeerr(format!(
                "wrong argument type {} (expected Proc/Method/UnboundMethod)",
                body.get_real_class_name(&globals.store),
            ))
            .quoting_cstr(&globals.store, body));
        }
    } else if bh.is_none() {
        // No body at all: CRuby's `rb_block_lambda` reports the missing
        // block rather than an arity mismatch.
        return Err(MonorubyErr::argumenterr(
            "tried to create Proc object without a block",
        ));
    }
    match name {
        super::kernel::CheckedName::Id(id) => Ok(id),
        super::kernel::CheckedName::Unknown(s) => {
            super::string::intern_name_string(&globals.store, s.as_rstring_inner())
        }
    }
}

/// `Module#define_method` on *class_id*, with the name in `arg(0)` and
/// the body in `arg(1)` or the block. `main.define_method` is this on
/// `Object` (CRuby's `top_define_method` calls `rb_mod_define_method`
/// with `rb_cObject`), where *toplevel* makes the method public whatever
/// the default visibility of the toplevel is.
pub(super) fn define_method_in(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Option<Value>,
    block: Option<BlockHandler>,
    pc: BytecodePtr,
    class_id: ClassId,
    toplevel: bool,
) -> Result<Value> {
    globals.store.class_modify_check(class_id)?;
    // The name accepts Symbol / String and anything `to_str`-convertible
    // (CRuby's `define_method(obj)` with `obj.to_str`).
    let name = defined_method_name(vm, globals, arg0, arg1, block)?;
    // Original definition name to record on the new method entry.
    // Defaults to the installed name; a Method/UnboundMethod source
    // propagates its own original name so `Method#original_name`
    // recovers e.g. `Kernel#is_a?` behind `define_method(:my_is_a?, …)`.
    let mut original_name = name;
    let func_id = if let Some(method) = arg1 {
        if let Some(proc) = method.is_proc() {
            globals.define_proc_method(proc, name, class_id)
        } else if let Some(m) = method.is_method() {
            validate_bind_target(globals, m.owner(), class_id)?;
            original_name = m.original_name(&globals.store);
            globals.store.share_cref(m.func_id(), m.owner(), class_id);
            m.func_id()
        } else if let Some(umethod) = method.is_umethod() {
            validate_bind_target(globals, umethod.owner(), class_id)?;
            original_name = umethod.original_name(&globals.store);
            globals.store.share_cref(umethod.func_id(), umethod.owner(), class_id);
            umethod.func_id()
        } else {
            // `rb_mod_define_method` names the argument's *class*, so
            // `nil` reports `NilClass` rather than the `wrong_argument_type`
            // helper's keyword spelling.
            return Err(MonorubyErr::typeerr(format!(
                "wrong argument type {} (expected Proc/Method/UnboundMethod)",
                method.get_real_class_name(&globals.store),
            ))
            .quoting_cstr(&globals.store, method));
        }
    } else if let Some(bh) = block {
        let proc = vm.generate_proc(globals, bh, pc)?;
        globals.define_proc_method(proc, name, class_id)
    } else {
        // No body at all: CRuby's `rb_block_lambda` reports the missing
        // block rather than an arity mismatch.
        return Err(MonorubyErr::argumenterr(
            "tried to create Proc object without a block",
        ));
    };
    // At the toplevel `self` is `main`, not `Object`, so there is no
    // cref to take a default visibility (or a `module_function` toggle)
    // from: the method is public, unlike a toplevel `def`.
    let visibility = if !toplevel {
        define_method_visibility(vm, globals, class_id, name)
    } else if is_special_private_method_name(name) {
        Visibility::Private
    } else {
        Visibility::Public
    };
    // Honor the `module_function` toggle (set via `module_function`
    // with no arguments earlier in the same body): when the target
    // matches the current lexical class AND the toggle is on, the
    // method is installed as a private instance method *and* a
    // module-level singleton method, exactly like a `def` in the
    // same scope. Cross-class `klass.send(:define_method, ...)`
    // never enters module-function mode (the toggle is per-cref).
    if !toplevel && scope_defaults_for(vm, globals, class_id).1 {
        vm.add_method_with_original(
            globals,
            class_id,
            name,
            func_id,
            Visibility::Private,
            original_name,
        )?;
        vm.add_singleton_method(globals, class_id, name, func_id, Visibility::Public)?;
        // `Coverage` reports a method under its original name.
        globals.store.coverage.method_defined(func_id, class_id, original_name);
        let singleton = globals.store.get_metaclass(class_id).id();
        globals.store.coverage.method_defined(func_id, singleton, original_name);
    } else {
        vm.add_method_with_original(
            globals,
            class_id,
            name,
            func_id,
            visibility,
            original_name,
        )?;
        globals.store.coverage.method_defined(func_id, class_id, original_name);
    }
    Ok(Value::symbol(name))
}

/// Validate that a `Method` / `UnboundMethod` from `owner` may be
/// reinstalled on `target` via `define_method`. Mirrors CRuby's
/// `bind_check`:
///
/// - **Module owner** (e.g. `mixin.instance_method(:bar)`): any
///   class/module may receive the rebound method, since the module
///   could be included into target. No further check.
/// - **Class owner**: `target`'s ancestor chain must include `owner`
///   (target inherits from or *is* `owner`). The singleton-class
///   chain mirrors the instance chain, so `child.singleton_class`
///   accepts methods from `parent.singleton_class`.
/// - **Singleton-class owner unrelated to target**: error message
///   uses CRuby's "can't bind singleton method to a different class"
///   wording instead of the generic "subclass of …" form.
///
/// A refinement stands for the class it refines.
pub(crate) fn validate_bind_target(
    globals: &Globals,
    owner: ClassId,
    target: ClassId,
) -> Result<()> {
    let target = globals.store[target].refined_class().unwrap_or(target);
    let owner_module = globals.store[owner].get_module();
    // Module owners (not Class) bind freely — the module can be
    // included on any receiver. CRuby's `rb_obj_method_arity` and
    // `method_def_iseq` skip the subclass check in that case.
    if owner_module.as_val().ty() == Some(ObjTy::MODULE) {
        return Ok(());
    }
    if globals
        .store
        .ancestors(target)
        .iter()
        .any(|m| m.id() == owner)
    {
        return Ok(());
    }
    if owner_module.is_singleton().is_some() {
        return Err(MonorubyErr::typeerr(
            "can't bind singleton method to a different class",
        ));
    }
    Err(MonorubyErr::typeerr(format!(
        "bind argument must be a subclass of {}",
        class_name_quoted(&globals.store, owner)
    )))
}

/// The name argument of `attr` / `attr_reader` / `attr_writer` /
/// `attr_accessor` (`id_for_attr`): a local-variable or a constant
/// name, anything else — `"bad name"`, `:x?`, `:@x`, `""` — being
/// NameError "invalid attribute name '…'".
fn attr_name_id(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    arg: Value,
) -> Result<IdentId> {
    crate::builtins::kernel::setter_name_id(
        vm,
        globals,
        receiver,
        arg,
        crate::builtins::kernel::is_valid_attr_name,
        "invalid attribute name '",
        "'",
    )
}

/// The default visibility of the scope calling a builtin that defines
/// methods on `target` (`attr_*`, `define_method`) and whether
/// `module_function` is on there, as far as they apply to `target` —
/// CRuby's `rb_vm_cref_in_context(klass, klass)` followed by
/// `vm_scope_visibility_get`.
///
/// The calling scope's `private` / `protected` counts only when that
/// scope is defining methods for `target` itself: the nearest Ruby
/// frame's `self` is `target`, a `def` there would go to `target`, and
/// the scope has toggles, which a method body does not (its default is
/// always public). So `Foo.send(:attr_accessor, :x)` from the top level
/// (whose default is private), from a method called there, or from
/// another class's body after `private` defines public accessors, and so
/// does a class method that calls `attr_accessor` after the class body
/// said `private`.
fn scope_defaults_for(vm: &Executor, globals: &Globals, target: ClassId) -> (Visibility, bool) {
    let lfp = vm.def_scope_caller(globals).lfp();
    if lfp.self_val().is_class_or_module().map(|m| m.id()) == Some(target) {
        let scope = vm.def_scope(globals, lfp);
        if let DefinitionContext::Class(class_id) = scope.context
            && class_id == target
        {
            return (scope.visibility, scope.module_function);
        }
    }
    (Visibility::Public, false)
}

/// Compute the visibility for a `define_method` call.
///
/// `:initialize` (and the other "special private" names) is forced
/// private to match `def initialize`. Otherwise the calling scope's
/// default visibility applies when it applies to the receiver
/// ([`scope_defaults_for`]): cross-class
/// `klass.send(:define_method, ...)` always installs a public method,
/// regardless of any `private`/`protected` in the calling scope.
fn define_method_visibility(
    vm: &Executor,
    globals: &Globals,
    target: ClassId,
    name: IdentId,
) -> Visibility {
    if is_special_private_method_name(name) {
        return Visibility::Private;
    }
    scope_defaults_for(vm, globals, target).0
}

/// Names that CRuby always installs as private even when called from a
/// public scope: the `initialize` family plus `respond_to_missing?`.
/// `def`, `define_method`, and `alias_method` all consult this list.
fn is_special_private_method_name(name: IdentId) -> bool {
    matches!(
        name,
        IdentId::INITIALIZE
            | IdentId::INITIALIZE_COPY
            | IdentId::INITIALIZE_CLONE
            | IdentId::INITIALIZE_DUP
            | IdentId::RESPOND_TO_MISSING_
    )
}

///
/// ### Module#instance_methods
///
/// - instance_methods(inherited_too = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/instance_methods.html]
#[monoruby_builtin]
fn instance_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_method_names(class_id)
    } else {
        method_names_inherit(&globals.store, class_id, |store, class_id| {
            store.get_method_names_inherit(class_id, false)
        })
    }))
}

///
/// The method names *list* gives for *class_id* and its ancestors.
///
/// A refinement comes before the class it refines: inside
/// `refine Array do … end` `instance_methods` answers as
/// `Array.instance_methods` does (CRuby), but for the names the refinement
/// itself has an entry for, a definition or a visibility.
///
fn method_names_inherit(
    store: &Store,
    class_id: ClassId,
    list: impl Fn(&Store, ClassId) -> Vec<Value>,
) -> Vec<Value> {
    let mut names = list(store, class_id);
    if let Some(refined) = store[class_id].refined_class() {
        names.extend(list(store, refined).into_iter().filter(|name| {
            name.try_symbol()
                .is_none_or(|name| !store[class_id].has_own_method(name))
        }));
    }
    names
}

///
/// ### Module#undefined_instance_methods
///
/// - undefined_instance_methods -> [Symbol]
///
/// Returns the list of method names that have been undefined on this
/// module/class itself via `undef_method`. Inherited undefs aren't
/// included.
#[monoruby_builtin]
fn undefined_instance_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    Ok(Value::array_from_vec(
        globals.store.get_undefined_instance_methods(class_id),
    ))
}

///
/// ### Module#private_instance_methods
///
/// - private_instance_methods(inherited_too = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/private_instance_methods.html]
#[monoruby_builtin]
fn private_instance_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_private_method_names(class_id)
    } else {
        method_names_inherit(&globals.store, class_id, |store, class_id| {
            store.get_private_method_names_inherit(class_id)
        })
    }))
}

///
/// ### Module#protected_instance_methods
///
/// - protected_instance_methods(inherited_too = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/protected_instance_methods.html]
#[monoruby_builtin]
fn protected_instance_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_protected_method_names(class_id)
    } else {
        method_names_inherit(&globals.store, class_id, |store, class_id| {
            store.get_protected_method_names_inherit(class_id)
        })
    }))
}

///
/// ### Module#public_instance_methods
///
/// - public_instance_methods(inherited_too = true) -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/public_instance_methods.html]
#[monoruby_builtin]
fn public_instance_methods(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let inherited_too = arg0.is_none() || arg0.unwrap().as_bool();
    // CRuby distinguishes `public_instance_methods` (public only) from
    // `instance_methods` (public + protected). The shared helpers
    // `get_method_names` / `get_method_names_inherit` cover the
    // public+protected case used by `instance_methods`; here we want
    // the strict public-only flavor.
    Ok(Value::array_from_vec(if !inherited_too {
        globals.store.get_public_method_names(class_id)
    } else {
        method_names_inherit(&globals.store, class_id, |store, class_id| {
            store.get_public_method_names_inherit(class_id)
        })
    }))
}

///
/// ### Module#include
/// - include(*mod) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/include.html]
#[monoruby_builtin]
fn include(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    if args.len() == 0 {
        return Err(MonorubyErr::wrong_number_of_arg_min(0, 1));
    }
    for v in args.iter().cloned() {
        require_module_argument(globals, v, "include")?;
    }
    let self_ = lfp.self_val();
    for v in args.iter().cloned().rev() {
        vm.invoke_method_inner(globals, IdentId::APPEND_FEATURES, v, &[self_], None, None)?;
        vm.invoke_method_inner(globals, IdentId::INCLUDED, v, &[self_], None, None)?;
    }
    Ok(lfp.self_val())
}

///
/// ### Module#append_features
/// - append_features(mod) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/append_features.html]
#[monoruby_builtin]
fn append_features(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    require_module_receiver(globals, lfp.self_val(), "append_features")?;
    let base = arg0.expect_class_or_module(&globals.store)?;
    globals.store.class_modify_check(base.id())?;
    let include_module = lfp.self_val().expect_module(globals)?;
    globals.store.include_module(base, include_module)?;
    // The module may already carry a basic operation (`module M; def
    // +(o); end; end` and only then `Integer.include M`), which no
    // definition will run to mark.
    globals.store.check_mixin_basic_ops(include_module);
    Ok(lfp.self_val())
}

///
/// ### Module#extend_object
/// - extend_object(obj) -> obj
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/extend_object.html]
#[monoruby_builtin]
fn extend_object(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    require_module_receiver(globals, lfp.self_val(), "extend_object")?;
    // CRuby's `rb_extend_object` is `rb_include_module(rb_singleton_class(obj), mod)`,
    // and the frozen check is the include's, on that class. So an
    // Integer, a Float, a Symbol or an fstring fails first, with the
    // TypeError of having no singleton class; `nil`, `true` and `false`,
    // frozen as they are, take the module into NilClass / TrueClass /
    // FalseClass (#1943); and any other frozen object is refused before
    // anything is mutated.
    if !obj.is_special_singleton() {
        if matches!(obj.class(), INTEGER_CLASS | FLOAT_CLASS | SYMBOL_CLASS)
            || globals.store.is_fstring(obj)
        {
            return Err(MonorubyErr::typeerr("can't define singleton"));
        }
        obj.ensure_not_frozen(&globals.store)?;
    }
    // A plain object without a singleton class gets one made right here.
    // Nothing has resolved anything through that class yet, so mixing the
    // module into it invalidates nothing: a program that `extend`s every
    // object it builds (Loofah decorates each node of the documents it
    // scrubs, ~300 a request in shipit) would otherwise fail every
    // compiled unit's version guard once per object.
    // `ClassId`s are never reused: an id at or above this reading belongs
    // to a class created from here on.
    let include_module = lfp.self_val().expect_module(globals)?;
    // An object that has no singleton class joins the class shared by the
    // objects extended alike (#1942).
    if globals.store.extend_into_shared(obj, include_module)? {
        return Ok(obj);
    }
    let classes = globals.store.classinfo_len();
    let mut class = globals.store.get_singleton(obj)?;
    // A class object's metaclass may be created here too, but classes are
    // what compiled code resolves class methods through.
    let new_singleton =
        obj.is_class_or_module().is_none() && class.id().u32() as usize >= classes;
    if new_singleton {
        class.include_module_into_new_singleton(include_module)?;
    } else {
        globals.store.include_module(class, include_module)?;
    }
    Ok(obj)
}

///
/// ### Module#prepend
/// - prepend(*modules) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/prepend.html]
#[monoruby_builtin]
fn prepend(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    if args.len() == 0 {
        return Err(MonorubyErr::wrong_number_of_arg_min(0, 1));
    }
    // Validate up front: every argument must be a true Module (not a
    // Class, not anything else). CRuby raises TypeError before invoking
    // any `prepend_features` hook. This also keeps a non-Module from
    // reaching `Module#prepend_features` (which we removed from Class)
    // and bottoming out as NoMethodError.
    for v in args.iter().cloned() {
        require_module_argument(globals, v, "prepend")?;
    }
    let self_ = lfp.self_val();
    // error_highlight and did_you_mean are loaded on first use rather
    // than at boot (`builtins/gem_prelude.rb`,
    // `builtins/did_you_mean_prelude.rb`), and CRuby has their modules
    // underneath every other module prepended to the classes they
    // decorate: `ErrorHighlight::CoreExt` at the bottom,
    // `DidYouMean::Correctable` on top of it. So the first prepend to
    // one of those classes brings the libraries in first, did_you_mean
    // before error_highlight: its own prepend to NameError comes
    // through here with its autoload running, which the Ruby side reads
    // as nothing pending, and loads error_highlight underneath.
    // error_highlight's own prepend (it is loaded alone for a
    // TypeError) must not bring did_you_mean in below it.
    if let Some(class) = self_.is_class_or_module() {
        let id = class.id();
        let pending = |globals: &Globals, name: &str| {
            globals
                .store
                .get_constant(OBJECT_CLASS, IdentId::get_id(name))
                .is_some_and(|state| state.is_autoload())
        };
        let error_highlight = args.iter().any(|m| {
            m.is_class_or_module()
                .is_some_and(|m| globals.store.get_class_name(m.id()) == "ErrorHighlight::CoreExt")
        });
        let corrected = !error_highlight
            && (matches!(id, NAME_ERROR_CLASS | KEY_ERROR_CLASS | LOAD_ERROR_CLASS)
                || globals
                    .store
                    .get_constant_noautoload(
                        OBJECT_CLASS,
                        IdentId::get_id("NoMatchingPatternKeyError"),
                    )
                    .is_some_and(|v| v.is_class_or_module().is_some_and(|c| c.id() == id)));
        let highlighted = matches!(
            id,
            NAME_ERROR_CLASS | TYPE_ERROR_CLASS | ARGUMENTS_ERROR_CLASS
        );
        // syntax_suggest, deferred the same way
        // (`builtins/gem_prelude.rb`), has one module of its own
        // underneath the others prepended to SyntaxError.
        let suggested = id == SYNTAX_ERROR_CLASS;
        for (wanted, constant, loader) in [
            (corrected, "DidYouMean", "__load_did_you_mean"),
            (highlighted, "ErrorHighlight", "__load_error_highlight"),
            (suggested, "SyntaxSuggest", "__load_syntax_suggest"),
        ] {
            if wanted && pending(globals, constant) {
                let exception = globals.store[EXCEPTION_CLASS].get_module().as_val();
                vm.invoke_method_inner(
                    globals,
                    IdentId::get_id(loader),
                    exception,
                    &[],
                    None,
                    None,
                )?;
            }
        }
    }
    for v in args.iter().cloned().rev() {
        vm.invoke_method_inner(
            globals,
            IdentId::get_id("prepend_features"),
            v,
            &[self_],
            None,
            None,
        )?;
        vm.invoke_method_inner(globals, IdentId::PREPENDED, v, &[self_], None, None)?;
    }
    Ok(lfp.self_val())
}

/// Reject a non-Module argument (a Class, an instance, …). Used by
/// `Module#prepend` and `Module#include` for their up-front
/// `TypeError` checks before invoking the per-argument hooks.
fn require_module_argument(globals: &Globals, arg: Value, op: &str) -> Result<()> {
    // A Refinement is a Module, but it is not a mixin: CRuby rejects it
    // here rather than letting it into an ancestor chain.
    if arg.class() == REFINEMENT_CLASS {
        return Err(MonorubyErr::typeerr(format!(
            "Cannot {op} refinement"
        )));
    }
    if arg.ty() == Some(ObjTy::MODULE) {
        Ok(())
    } else {
        Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Module)",
            arg.builtin_class_name(&globals.store),
        ))
        .quoting(&globals.store, arg))
    }
}

///
/// ### Module#prepend_features
/// - prepend_features(mod) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/prepend_features.html]
#[monoruby_builtin]
fn prepend_features(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    require_module_receiver(globals, lfp.self_val(), "prepend_features")?;
    let base = arg0.expect_class_or_module(&globals.store)?;
    globals.store.class_modify_check(base.id())?;
    let prepend_module = lfp.self_val().as_class();
    globals.store.prepend_module(base, prepend_module)?;
    // See `append_features`: a module that already defines a basic
    // operation replaces it the moment it is spliced in.
    globals.store.check_mixin_basic_ops(prepend_module);
    Ok(lfp.self_val())
}

/// Reject Class receivers. `Module#module_function`, `prepend_features`,
/// `append_features`, `extend_object` are conceptually module-only; CRuby
/// raises TypeError when they're invoked on a Class via
/// `Module.instance_method(:foo).bind(Class.new).call`. Removing them
/// from `Class`'s method table covers normal dispatch but not the
/// rebound-UnboundMethod path, which still routes back through Module's
/// implementation.
fn require_module_receiver(globals: &Globals, recv: Value, name: &str) -> Result<()> {
    if recv.ty() == Some(ObjTy::CLASS) {
        Err(MonorubyErr::typeerr(format!(
            "Module#{name} cannot be called on a Class"
        )))
    } else {
        let _ = globals;
        Ok(())
    }
}

///
/// ### Module#instance_method
///
/// - instance_method(name) -> UnboundMethod
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/instance_method.html]
#[monoruby_builtin]
fn instance_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let klass = lfp.self_val().as_class();
    let method_name = existing_method_name(vm, globals, klass.id(), arg0)?;
    let set = vm.caller_refinements(globals);
    let (func_id, _, owner) = globals
        .store
        .find_instance_method(klass.id(), method_name, set)
        .map_err(|_| {
            MonorubyErr::method_name_error(&globals.store, method_name, klass.id(), None)
        })?;
    let original_name = globals
        .store
        .original_name_by_class_id(klass.id(), method_name);
    Ok(Value::new_unbound_method_named(
        func_id,
        owner,
        method_name,
        original_name,
        klass.id(),
    ))
}

#[monoruby_builtin]
fn public_instance_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let klass = lfp.self_val().as_class();
    let method_name = existing_method_name(vm, globals, klass.id(), arg0)?;
    let (func_id, visibility, owner) = globals
        .store
        .find_instance_method(klass.id(), method_name, RefinementSetId::EMPTY)
        .map_err(|_| {
            MonorubyErr::method_name_error(&globals.store, method_name, klass.id(), None)
        })?;
    // CRuby raises a NameError (kind, not NoMethodError) when the
    // looked-up method exists but isn't public.
    if visibility != Visibility::Public {
        return Err(MonorubyErr::method_name_error(
            &globals.store,
            method_name,
            klass.id(),
            Some(visibility),
        ));
    }
    let original_name = globals
        .store
        .original_name_by_class_id(klass.id(), method_name);
    Ok(Value::new_unbound_method_named(
        func_id,
        owner,
        method_name,
        original_name,
        klass.id(),
    ))
}

///
/// ### Module#undef_method
///
/// - undef_method(*name) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/undef_method.html]
#[monoruby_builtin]
fn undef_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] names: Array,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let class_id = self_val.as_class_id();
    // Coerce all names *before* the frozen check so that a non-name
    // argument raises TypeError (not FrozenError) on a frozen receiver,
    // matching CRuby's error precedence and the
    // "raises a TypeError when passed a not name" spec.
    let resolved: Vec<IdentId> = names
        .iter()
        .map(|n| match checked_name(vm, globals, *n)? {
            CheckedName::Id(id) => Ok(id),
            CheckedName::Unknown(s) => Err(undef_method_unknown(globals, class_id, s)),
        })
        .collect::<Result<_>>()?;
    if !resolved.is_empty() {
        globals.store.class_modify_check(class_id)?;
    }
    for name in resolved {
        vm.warn_undefining_method(globals, class_id, name);
        globals.undef_method_for_class(class_id, name)?;
        vm.invoke_method_undefined(globals, class_id, name)?;
    }
    Ok(lfp.self_val())
}

/// `rb_undef_method` of the C API: [`undef_method`] without its warnings.
#[monoruby_builtin]
fn undef_method_quietly(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    name: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let name = name.expect_symbol_or_to_str(vm, globals)?;
    globals.store.class_modify_check(class_id)?;
    globals.undef_method_for_class(class_id, name)?;
    vm.invoke_method_undefined(globals, class_id, name)?;
    Ok(Value::nil())
}

///
/// ### Module#remove_method
///
/// - remove_method(*name) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/remove_method.html]
#[monoruby_builtin]
fn remove_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] names: Array,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let class_id = self_val.as_class_id();
    let resolved: Vec<IdentId> = names
        .iter()
        .map(|n| match checked_name(vm, globals, *n)? {
            CheckedName::Id(id) => Ok(id),
            CheckedName::Unknown(s) => {
                let class_name = globals.store.nameerr_class_name(class_id);
                Err(name_error_unknown(
                    globals,
                    "method '",
                    s,
                    &format!("' not defined in {class_name}"),
                    self_val,
                ))
            }
        })
        .collect::<Result<_>>()?;
    if !resolved.is_empty() {
        globals.store.class_modify_check(class_id)?;
    }
    for name in resolved {
        vm.warn_method_removal(globals, name, "removing");
        globals.remove_method(class_id, name)?;
        vm.invoke_method_removed(globals, class_id, name)?;
    }
    Ok(lfp.self_val())
}

fn check_method_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Option<Visibility>> {
    let class_id = self_val.as_class_id();
    // A name no Symbol exists for names no method.
    let CheckedName::Id(func_name) = checked_name(vm, globals, arg0)? else {
        return Ok(None);
    };
    let inherit = if let Some(arg) = arg1 {
        arg.as_bool()
    } else {
        true
    };
    Ok(globals.method_defined(class_id, func_name, inherit))
}

///
/// ### Module#method_defined?
///
/// - method_defined?(name, inherit=true) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/method_defined=3f.html]
#[monoruby_builtin]
fn method_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    Ok(Value::bool(
        match check_method_defined(vm, globals, lfp.self_val(), arg0, arg1)? {
            Some(v) => matches!(v, Visibility::Public | Visibility::Protected),
            None => false,
        },
    ))
}

///
/// ### Module#private_method_defined?
///
/// - private_method_defined?(name, inherit=true) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/private_method_defined=3f.html]
#[monoruby_builtin]
fn private_method_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    Ok(Value::bool(
        check_method_defined(vm, globals, lfp.self_val(), arg0, arg1)? == Some(Visibility::Private),
    ))
}

///
/// ### Module#public_method_defined?
///
/// - public_method_defined?(name, inherit=true) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/public_method_defined=3f.html]
#[monoruby_builtin]
fn public_method_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    Ok(Value::bool(
        check_method_defined(vm, globals, lfp.self_val(), arg0, arg1)? == Some(Visibility::Public),
    ))
}

///
/// ### Module#protected_method_defined?
///
/// - protected_method_defined?(name, inherit=true) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/protected_method_defined=3f.html]
#[monoruby_builtin]
fn protected_method_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    Ok(Value::bool(
        check_method_defined(vm, globals, lfp.self_val(), arg0, arg1)?
            == Some(Visibility::Protected),
    ))
}

///
/// ### Module#private_class_method
/// - private_class_method(*name) -> self
/// - private_class_method(names) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/private_class_method.html]
#[monoruby_builtin]
fn private_class_method(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] arg: Array,
) -> Result<Value> {
    let singleton = globals.store.get_singleton(lfp.self_val())?;
    let (_, names) = extract_names(globals, singleton.id(), arg)?;
    globals.change_method_visibility_for_class(singleton.id(), &names, Visibility::Private)?;
    Ok(lfp.self_val())
}

///
/// ### Module#public_class_method
///
/// - public_class_method(*name) -> self
///
/// Makes the named class methods public.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/public_class_method.html]
#[monoruby_builtin]
fn public_class_method(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] arg: Array,
) -> Result<Value> {
    let singleton = globals.store.get_singleton(lfp.self_val())?;
    let (_, names) = extract_names(globals, singleton.id(), arg)?;
    globals.change_method_visibility_for_class(singleton.id(), &names, Visibility::Public)?;
    Ok(lfp.self_val())
}

///
/// ### Module#const_source_location
///
/// - const_source_location(name, inherit = true) -> [String, Integer] | nil
///
/// ### Module#to_s
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/to_s.html]
#[monoruby_builtin]
pub(super) fn tos(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    module_to_s(vm, globals, lfp.self_val())
}

/// `Module#to_s` of *self_val* (CRuby's `rb_mod_to_s`).
pub(super) fn module_to_s(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
) -> Result<Value> {
    if let Some(module) = self_val.is_class_or_module() {
        if let Some(attached) = module.is_singleton() {
            return singleton_tos(vm, globals, module.id(), attached);
        }
        // An anonymous class/module has no name to give, so
        // `get_class_name` answers the `#<Class:0x…>` rendering
        // instead — which CRuby builds with `rb_sprintf`, not with the
        // name builder, and tags accordingly (#1494).
        if let Some((bytes, enc)) = globals.store.get_class_path_raw(module.id())
            && globals.store.get_class_name(module.id())
                == globals.store.get_class_path(module.id())
        {
            // A name that is not UTF-8 text, as `Module#name` gives it.
            return Ok(Value::string_from_inner(RStringInner::from_encoding(
                &bytes, enc,
            )));
        }
        let class_name = globals.store.get_class_name(module.id());
        Ok(Value::string_name_or_repr(class_name))
    } else {
        let class_name = globals.store.get_class_name(self_val.class());
        Ok(Value::string(format!(
            "#<{}:0x{:016x}>",
            class_name,
            self_val.id()
        )))
    }
}

/// A singleton class's `#to_s`, built as `rb_mod_to_s` builds it: a
/// US-ASCII `#<Class:` buffer, the attached object, and `>`. A class or
/// module attached is appended through `rb_inspect` — its own
/// `#inspect`, escaped where the result encoding cannot show it — so
/// the rendering stays US-ASCII unless an unescaped non-ASCII answer
/// brings its encoding in (#1518). Any other object is appended as
/// `rb_any_to_s` renders it, which is not escaped.
///
/// `Store::get_class_name` keeps the unescaped `#<Class:Foo>` form for
/// the places that name a class without a VM to call `#inspect` with.
fn singleton_tos(
    vm: &mut Executor,
    globals: &mut Globals,
    singleton: ClassId,
    attached: Value,
) -> Result<Value> {
    if attached.is_class_or_module().is_none() {
        return Ok(Value::string_usascii(globals.store.get_class_name(singleton)));
    }
    let inspected = crate::builtins::encoding::rb_inspect(vm, globals, attached)?;
    let inner = inspected.as_rstring_inner();
    let mut bytes = b"#<Class:".to_vec();
    bytes.extend_from_slice(inner.as_bytes());
    bytes.push(b'>');
    // `rb_str_append` onto the ASCII-only buffer: an ASCII answer
    // leaves it US-ASCII, anything else brings its own encoding.
    let enc = if inner.encoding().is_ascii_compatible() && inner.as_bytes().is_ascii() {
        crate::value::Encoding::UsAscii
    } else {
        inner.encoding()
    };
    Ok(Value::string_from_inner(RStringInner::from_encoding(&bytes, enc)))
}

///
/// ### Module#name
/// - name -> String | nil
///
/// Returns the name of the module/class. The returned string is frozen and
/// is cached so that repeated calls return the identical string object.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/name.html]
#[monoruby_builtin]
fn name(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    Ok(class_name_value(globals, class_id).unwrap_or_default())
}

///
/// What the builtin `Module#name` answers for *class_id*: the frozen,
/// cached class path, or `None` for an anonymous class or module.
///
pub(crate) fn class_name_value(globals: &mut Globals, class_id: ClassId) -> Option<Value> {
    if globals.store[class_id].get_name().is_none() || globals.store.is_name_erased(class_id) {
        return None;
    }
    if let Some(cached) = globals.store[class_id].cached_name_value() {
        return Some(cached);
    }
    let path = match globals.store.get_class_path_raw(class_id) {
        // A name that is not UTF-8 text is its own bytes (`Struct::\xC9`
        // in ISO-8859-1).
        Some((bytes, enc)) => RStringInner::from_encoding(&bytes, enc),
        None => {
            let path = globals.store.get_class_path(class_id);
            let enc = if path.starts_with('#') && path.is_ascii() {
                // Under an anonymous module: `rb_sprintf`'s text.
                Encoding::Ascii8
            } else if path.is_ascii() {
                Encoding::UsAscii
            } else {
                Encoding::UTF8
            };
            RStringInner::from_encoding(path.as_bytes(), enc)
        }
    };
    // The class path is an fstring (`rb_fstring` in `build_const_path`).
    // The one name that is none, the String `set_temporary_name` was
    // given, is always there (`cached_name_value`).
    let val = fstring::fstr(path.as_bytes(), path.encoding());
    globals.store[class_id].set_cached_name_value(val);
    Some(val)
}

///
/// ### Module#class_variable_set
///
/// - class_variable_set(name, val) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/class_variable_set.html]
#[monoruby_builtin]
fn class_variable_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    let class_id = self_val.as_class_id();
    let name = coerce_to_class_var_name(vm, globals, lfp.self_val(), arg0)?;
    // A class variable is shared with ancestors: if a superclass already
    // defines it, update *that* definition instead of shadowing a fresh copy
    // on the receiver (CRuby's `rb_cvar_set` walks to the defining class).
    // This mirrors the `@@x = v` assignment path
    // (`Executor::set_class_variable_cached`); shadowing would otherwise make a
    // later `class_variable_get` raise "class variable … is overtaken".
    let module = globals.store[class_id].get_module();
    let target = match globals.search_class_variables_superclass(module, name) {
        Some((m, _)) => m.id(),
        None => class_id,
    };
    globals.set_class_variable(target, name, val);
    Ok(val)
}

///
/// ### Module#class_variable_get
///
/// - class_variable_get(name) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/class_variable_get.html]
#[monoruby_builtin]
fn class_variable_get(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let name = match class_var_name_check(vm, globals, lfp.self_val(), arg0)? {
        CheckedName::Id(name) => name,
        CheckedName::Unknown(name) => {
            let after = format!(" in {}", globals.store.get_class_name(class_id));
            return Err(crate::builtins::kernel::name_error_unknown(
                globals,
                "uninitialized class variable ",
                name,
                &after,
                lfp.self_val(),
            ));
        }
    };
    let module = globals.store[class_id].get_module();
    globals.get_class_variable(module, name).map(|(_, v)| v)
}

///
/// ### Module#class_variable_defined?
///
/// - class_variable_defined?(name) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/class_variable_defined=3f.html]
#[monoruby_builtin]
fn class_variable_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    // A name no Symbol exists for names no variable.
    let CheckedName::Id(name) = class_var_name_check(vm, globals, lfp.self_val(), arg0)?
    else {
        return Ok(Value::bool(false));
    };
    let module = globals.store[class_id].get_module();
    Ok(Value::bool(globals.get_class_variable(module, name).is_ok()))
}

/// The name argument of `Module#class_variable_get` / `_set` /
/// `_defined?` (`check_setter_id` with `rb_is_class_name`): `@@` and an
/// identifier, anything else a NameError that carries the given name
/// and the receiver. `#to_str` is asked of a non-Symbol/non-String
/// argument.
fn coerce_to_class_var_name(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    name_arg: Value,
) -> Result<IdentId> {
    crate::builtins::kernel::setter_name_id(
        vm,
        globals,
        receiver,
        name_arg,
        crate::builtins::kernel::is_valid_cvar_name,
        "'",
        "' is not allowed as a class variable name",
    )
}

/// [`coerce_to_class_var_name`] for the readers, which do not intern a
/// name there is no Symbol for (`rb_check_id`).
fn class_var_name_check(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    name_arg: Value,
) -> Result<crate::builtins::kernel::CheckedName> {
    crate::builtins::kernel::setter_name_check(
        vm,
        globals,
        receiver,
        name_arg,
        crate::builtins::kernel::is_valid_cvar_name,
        "'",
        "' is not allowed as a class variable name",
    )
}

///
/// ### Module#remove_class_variable
///
/// - remove_class_variable(name) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/remove_class_variable.html]
#[monoruby_builtin]
fn remove_class_variable(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    // `rb_mod_remove_cvar` words the bad name its own way.
    let name = crate::builtins::kernel::setter_name_check(
        vm,
        globals,
        lfp.self_val(),
        arg0,
        crate::builtins::kernel::is_valid_cvar_name,
        "wrong class variable name ",
        "",
    )?;
    let name = match name {
        crate::builtins::kernel::CheckedName::Id(name) => name,
        crate::builtins::kernel::CheckedName::Unknown(name) => {
            let after = format!(" not defined for {}", class_id.get_name(&globals.store));
            return Err(crate::builtins::kernel::name_error_unknown(
                globals,
                "class variable ",
                name,
                &after,
                lfp.self_val(),
            ));
        }
    };
    match globals.store[class_id].remove_cvar(name) {
        Some(val) => Ok(val),
        None => Err(MonorubyErr::nameerr_showing(
            format_args!("class variable "),
            name,
            format_args!(" not defined for {}", class_id.get_name(&globals.store)),
            Some(lfp.self_val()),
        )),
    }
}

///
/// ### Module#class_variables
///
/// - class_variables -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/class_variables.html]
#[monoruby_builtin]
fn class_variables(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let inherit = arg0.map(|v| v.as_bool()).unwrap_or(true);
    let mut seen = HashSet::default();
    let mut names: Vec<IdentId> = Vec::new();
    // CRuby: a class variable defined on a singleton class is shared
    // with the attached class — `class C; class << self; @@x = …; end;
    // C.class_variables.include?(:@@x)`. Start the walk on the
    // attached non-singleton class so `class_variables` sees those.
    let start_id = singleton_attached_class_for_id(globals, class_id);
    let mut module = Some(globals.store[start_id].get_module());
    while let Some(m) = module {
        for name in globals.store.get_class_variable_names(m.id()) {
            if seen.insert(name) {
                names.push(name);
            }
        }
        if !inherit {
            break;
        }
        module = m.superclass();
    }
    Ok(Value::array_from_vec(
        names.into_iter().map(Value::symbol).collect(),
    ))
}

/// Mirror of the same-named helper in `class/constants.rs`, exposed
/// to the builtin layer. Walks up the singleton chain until the
/// receiver is non-singleton (or the attached object isn't a
/// class/module).
fn singleton_attached_class_for_id(globals: &Globals, mut class_id: ClassId) -> ClassId {
    loop {
        let module = globals.store[class_id].get_module();
        match module.is_singleton() {
            Some(attached) => match attached.is_class_or_module() {
                Some(m) => class_id = m.id(),
                None => return class_id,
            },
            None => return class_id,
        }
    }
}

/// ### Module#set_temporary_name
/// - set_temporary_name(name) -> self
///
///
/// ### Module#included_modules
///
/// - included_modules -> [Module]
///
/// Returns an array of all modules in the receiver's ancestor chain that are
/// modules (not classes). This includes inherited included modules.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/included_modules.html]
#[monoruby_builtin]
fn included_modules(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    // Skip the receiver itself: `included_modules` lists the modules
    // *mixed in* via `include` / `prepend`, not the receiver. CRuby:
    // `ModuleSpecs.included_modules == []`,
    // `Child.included_modules == [Super, Basic, Kernel]`.
    let v: Vec<Value> = globals
        .ancestors(class_id)
        .into_iter()
        .skip(1)
        .filter_map(|m| {
            let val: Value = m.into();
            if val.ty() == Some(ObjTy::MODULE) {
                Some(val)
            } else {
                None
            }
        })
        .collect();
    Ok(Value::array_from_vec(v))
}

///
/// ### Module#public_constant
///
/// - public_constant(*name) -> self
///
/// Marks each named constant as public. Each name must be a constant defined
/// directly on the receiver (not inherited); otherwise `NameError` is raised.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/public_constant.html]
#[monoruby_builtin]
fn public_constant(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    set_constants_visibility(
        vm,
        globals,
        lfp.self_val(),
        rest.as_val(),
        /*private=*/ false,
    )
}

///
/// ### Module#private_constant
///
/// - private_constant(*name) -> self
///
/// Marks each named constant as private so that qualified access
/// (`Foo::Bar`, `Foo.const_get(:Bar)`) raises `NameError`. Lexical access
/// from within the defining scope is unaffected. Each name must be a
/// constant defined directly on the receiver (not inherited); otherwise
/// `NameError` is raised.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/private_constant.html]
#[monoruby_builtin]
fn private_constant(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    set_constants_visibility(
        vm,
        globals,
        lfp.self_val(),
        rest.as_val(),
        /*private=*/ true,
    )
}

/// A name argument of `private_constant` / `public_constant` /
/// `deprecate_constant`: a constant *module* itself has.
///
/// The name is looked up, not interned (`rb_check_id`), and a String —
/// or what `to_str` answers — that names no Symbol yet is the
/// NameError's `#name` as it is; one that does, and a Symbol, is
/// reported as the Symbol.
fn own_constant_name(
    vm: &mut Executor,
    globals: &mut Globals,
    module: Value,
    arg: Value,
) -> Result<IdentId> {
    let class_id = module.as_class_id();
    let name = if let Some(sym) = arg.try_symbol() {
        sym
    } else {
        let Some(s) = arg.check_string_type(vm, globals)? else {
            return Err(MonorubyErr::is_not_symbol_nor_string(&globals.store, arg));
        };
        match s.expect_symbol_or_existing_string(&globals.store)? {
            Some(id) => id,
            None => {
                let inner = s.as_rstring_inner();
                let (bytes, enc) = (inner.as_bytes().to_vec(), inner.encoding());
                let before = format!("constant {}::", globals.store.get_class_name(class_id));
                return Err(crate::builtins::kernel::name_error_reflection_bytes(
                    globals,
                    &before,
                    &bytes,
                    enc,
                    " not defined",
                    s,
                    module,
                ));
            }
        }
    };
    if !globals.store[class_id].has_own_constant(name) {
        return Err(MonorubyErr::constant_not_defined(
            &globals.store,
            name,
            class_id,
        ));
    }
    Ok(name)
}

/// Shared body of `Module#private_constant` and `Module#public_constant`.
fn set_constants_visibility(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    make_private: bool,
) -> Result<Value> {
    let class_id = self_val.as_class_id();
    globals.store.class_modify_check(class_id)?;
    let args = arg0.as_array();
    // Validate every name first so a partial failure does not leave the
    // class in an inconsistent state.
    let mut names = Vec::with_capacity(args.len());
    for arg in args.iter() {
        names.push(own_constant_name(vm, globals, self_val, *arg)?);
    }
    for name in names {
        if make_private {
            globals.store[class_id].set_constant_private(name);
        } else {
            globals.store[class_id].set_constant_public(name);
        }
        // A cached `A::X` must now raise (or stop raising).
        globals.const_name_changed(name);
    }
    Ok(self_val)
}

///
/// ### Module#deprecate_constant
///
/// - deprecate_constant(*name) -> self
///
/// Marks each named constant as deprecated. Subsequent reads of those
/// constants emit a `warning: constant ...::Name is deprecated` warning
/// (subject to `Warning[:deprecated]`). Each name must be a constant
/// defined directly on the receiver; otherwise `NameError` is raised.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/deprecate_constant.html]
#[monoruby_builtin]
fn deprecate_constant(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    globals.store.class_modify_check(class_id)?;
    // Validate every name first so a partial failure does not leave the
    // class in an inconsistent state — matching CRuby and the behaviour
    // of `private_constant` / `public_constant`.
    let mut names = Vec::with_capacity(args.len());
    for arg in args.iter() {
        names.push(own_constant_name(vm, globals, lfp.self_val(), *arg)?);
    }
    for name in names {
        globals.store[class_id].set_constant_deprecated(name);
        // A cached read must take the slow path once more, which warns.
        globals.const_name_changed(name);
    }
    Ok(lfp.self_val())
}

///
/// ### Module#ruby2_keywords
///
/// - ruby2_keywords(*method_names) -> nil
///
/// monoruby does not implement the ruby2_keywords flag mechanism, so
/// the marking itself is a no-op. We still validate the arguments —
/// each must coerce to a Symbol/String (TypeError otherwise) and
/// reference a method defined directly on the receiver (NameError
/// otherwise) — so that callers relying on the validation contract
/// (e.g. specs in `core/module/ruby2_keywords_spec.rb`) behave
/// correctly.
#[monoruby_builtin]
fn ruby2_keywords(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let names = rest.iter().cloned().collect::<Vec<_>>();
    ruby2_keywords_mark(vm, globals, class_id, &names)
}

/// Shared body of `Module#ruby2_keywords` and `main.ruby2_keywords`:
/// validate each name, mark compatible methods (and the underlying
/// block of a define_method proc-method), warn about incompatible ones.
pub(super) fn ruby2_keywords_mark(
    vm: &mut Executor,
    globals: &mut Globals,
    class_id: ClassId,
    names: &[Value],
) -> Result<Value> {
    // `rb_mod_ruby2_keywords`: `rb_check_frozen(module)`.
    globals.store[class_id]
        .get_module()
        .as_val()
        .ensure_not_frozen(&globals.store)?;
    for arg in names.iter() {
        // expect_symbol_or_string accepts Symbol and String (and rejects
        // anything else with TypeError "<obj> is not a symbol nor a
        // string"). We don't honour `to_str` here — CRuby's
        // `ruby2_keywords` is also strict about Symbol/String only.
        let name = arg.expect_symbol_or_to_str(vm, globals)?;
        if !globals.store[class_id].has_own_method(name) {
            return Err(MonorubyErr::method_name_error(
                &globals.store,
                name,
                class_id,
                None,
            ));
        }
        // Mark the method when its signature is compatible (a `*rest`,
        // no keyword params / `**kw`, no post-rest requireds);
        // otherwise emit CRuby's "Skipping set of ruby2_keywords flag
        // for <name> (...)" compatibility warning.
        if let Ok((func_id, _, _)) =
            globals
                .store
                .find_method_for_class(class_id, name, RefinementSetId::EMPTY)
        {
            match ruby2_keywords_skip_reason(globals, func_id) {
                Some(reason) => {
                    let msg = format!(
                        "Skipping set of ruby2_keywords flag for {name} ({reason})",
                    );
                    crate::value::emit_verbose_warning(vm, globals, &msg)?;
                }
                None => {
                    globals.store[func_id].set_ruby2_keywords();
                    // A define_method proc-method dispatches with the
                    // *block's* FuncId in the frame (the wrapper jumps
                    // straight to the block code), so the argument
                    // marshaler consults that FuncInfo — mark it too.
                    if let crate::globals::FuncKind::Proc(proc) = &globals.store[func_id].kind {
                        let block_fid = proc.func_id();
                        globals.store[block_fid].set_ruby2_keywords();
                    }
                }
            }
        }
    }
    Ok(Value::nil())
}

/// Returns a human-readable reason string when the method signature
/// can't be marked ruby2_keywords, matching CRuby's wording.
fn ruby2_keywords_skip_reason(globals: &Globals, func_id: FuncId) -> Option<&'static str> {
    let info = &globals[func_id];
    if !info.no_keyword() {
        // Has explicit keyword params or `**kw`.
        return Some("method accepts keywords or method accepts keyword splat");
    }
    if !info.is_rest() {
        // No `*args` to absorb the trailing kwsplat.
        return Some("method does not accept argument splat");
    }
    if info.post_num() > 0 {
        // `*a, b` — post-rest required positional makes the trailing
        // kwhash undecidable.
        return Some("method accepts argument splat with post-rest required arguments");
    }
    None
}

/// Whether *path* is a constant path, `(::)?CONST(::CONST)*` with each
/// `CONST` a constant name of the String's encoding (CRuby's
/// `is_constant_path`). Used by `set_temporary_name` to reject names that
/// would shadow real constant lookups.
fn is_constant_path(path: &RStringInner) -> bool {
    let enc = path.encoding();
    let bytes = path.as_bytes();
    let mut rest = bytes.strip_prefix(b"::").unwrap_or(bytes);
    loop {
        let sep = rest.windows(2).position(|w| w == b"::");
        if !is_const_name_bytes(&rest[..sep.unwrap_or(rest.len())], enc) {
            return false;
        }
        match sep {
            Some(i) => rest = &rest[i + 2..],
            None => return true,
        }
    }
}

/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/set_temporary_name.html]
#[monoruby_builtin]
fn set_temporary_name(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    name_val: Value,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    // CRuby refuses to rename a module that already has a permanent
    // (constant-bound) name; the check runs before nil/string handling
    // so even `set_temporary_name(nil)` on `Object` raises.
    if globals.store[class_id].is_name_permanent() {
        return Err(MonorubyErr::runtimeerr("can't change permanent name"));
    }
    if name_val.is_nil() {
        globals.store[class_id].clear_name();
    } else {
        let name = name_val.coerce_to_rstring(vm, globals)?;
        if name.as_bytes().is_empty() {
            return Err(MonorubyErr::argumenterr("empty class/module name"));
        }
        // Reject anything that *looks* like a syntactically valid
        // constant or constant path so introspection tools that resolve
        // `A::B` aren't confused. We accept anything that wouldn't
        // round-trip as a constant ("a::B", "A::b", "A::B::", "Template['x']").
        if is_constant_path(&name) {
            return Err(MonorubyErr::argumenterr(
                "the temporary name must not be a constant path to avoid confusion",
            ));
        }
        let name = super::string::new_frozen(&globals.store, name.as_val());
        globals.store[class_id].set_temporary_name(name);
    }
    // The modules nested in the receiver are named after it again, and
    // any other descendant that renders its own `Module#name` through it
    // has a stale frozen-string cache.
    globals.store.rename_nested_modules(class_id);
    globals.store.invalidate_descendant_name_caches(class_id);
    Ok(lfp.self_val())
}

///
/// ### Module#using
/// - using(module) -> self
///
/// Refinements are not implemented, so a module can never carry any: this
/// validates the argument and the calling scope the way CRuby does, then
/// activates the (necessarily empty) set of refinements. The same shape as
/// `main.using`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/using.html]
#[monoruby_builtin]
fn using(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // CRuby permits `using` only where a cref is being built — a class or
    // module body, a block run in one, or the top level — never inside a
    // method body, where the activation would outlive the call.
    if let Some(caller) = vm.cfp().prev()
        && globals.store[caller.outermost_lfp().func_id()].is_method()
    {
        return Err(MonorubyErr::runtimeerr(
            "Module#using is not permitted in methods",
        ));
    }
    let arg = expect_refinement_module(globals, arg0)?;
    activate(vm, globals, arg);
    Ok(lfp.self_val())
}

/// Collect *module*'s refinements and activate them in the calling scope.
pub(super) fn activate(vm: &mut Executor, globals: &mut Globals, module: ClassId) {
    let added = globals.store.refinements_of_module(module);
    vm.activate_refinements(globals, &added);
}

///
/// ### Module#refine
/// - refine(klass) { ... } -> Refinement
///
/// Creates (or reuses) the refinement module this module holds for
/// *klass*, evaluates the block with it as the definee, and returns it.
/// The refinement is inert until some scope activates it with `using`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/refine.html]
#[monoruby_builtin]
fn refine(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let owner = lfp.self_val().as_class_id();
    let refined = match arg.is_class_or_module() {
        Some(m) => m.id(),
        None => {
            // CRuby names the class here (`rb_obj_class`), keyword or not.
            return Err(MonorubyErr::typeerr(format!(
                "wrong argument type {} (expected Class or Module)",
                arg.get_real_class_name(&globals.store)
            ))
            .quoting(&globals.store, arg));
        }
    };
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::argumenterr("no block given"));
    };
    let data = vm.get_block_data(globals, bh)?;
    // `refine` on the same class twice extends the module made the first
    // time, so both blocks' methods land in one refinement (CRuby).
    let refinement = match globals.store[owner]
        .own_refinements()
        .iter()
        .copied()
        .find(|r| globals.store[*r].refined_class() == Some(refined))
    {
        Some(existing) => globals.store[existing].get_module(),
        None => {
            let module = globals.store.define_unnamed_module();
            let mut val = module.as_val();
            val.change_class_fresh(REFINEMENT_CLASS);
            globals.store[module.id()].set_refinement_of(refined, owner);
            globals.store[owner].add_refinement(module.id());
            module
        }
    };
    // A refinement exists now, so the resolution gate must come off even
    // if the block defines nothing.
    globals.store.refinements_mut().activate();
    let module_val = refinement.as_val();
    // CRuby activates a refinement inside its own `refine` block, so a
    // `def` there sees it (a refined method may call its siblings) and
    // so may the block's own straight-line code.
    if let Some(block) = data.func_id() {
        vm.begin_refine_block(globals, block, refined, refinement.id());
    }
    vm.invoke_block_with_self(globals, &data, module_val, ScopeWord::CLASS_EVAL, &[], None)?;
    // Every refinement defined in one module is visible from every other
    // one's method bodies (CRuby), but the sibling defined *after* this
    // block could not have been in the snapshot its `def`s took. Re-stamp
    // them all now that the owner's set has grown; `refine` is a
    // load-time call, and a refinement's method table is small.
    vm.restamp_refinement_methods(globals, owner);
    Ok(module_val)
}

///
/// ### Refinement#import_methods
/// - import_methods(*modules) -> self
///
/// Copies the modules' own methods into the refinement, so that calls
/// between them resolve within the refinement once it is activated.
/// Only methods written in Ruby can be imported, and only the modules'
/// *own* methods — anything they inherit is skipped (with a warning).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Refinement/i/import_methods.html]
#[monoruby_builtin]
fn import_methods(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let refinement = lfp.self_val().as_class_id();
    let args: Vec<Value> = rest.iter().cloned().collect();
    // Everything is validated before anything is imported: a bad
    // argument late in the list must leave the refinement untouched.
    let mut modules = vec![];
    for v in &args {
        match v.is_class_or_module() {
            Some(m) if m.is_module() && v.class() != REFINEMENT_CLASS => modules.push(m.id()),
            _ => {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong argument type {} (expected Module)",
                    v.builtin_class_name(&globals.store)
                ))
                .quoting(&globals.store, *v));
            }
        }
    }
    // Importing happens module by module: a module whose methods are
    // not all written in Ruby raises when the walk reaches it, and the
    // modules *before* it stay imported (CRuby). The argument type check
    // above is the all-or-nothing part.
    let mut sources = crate::bytecodegen::CopySources::default();
    let refinements = vm.definition_refinements(globals);
    for module in &modules {
        let mut imports = vec![];
        // `ancestors` of a plain module is `[self]`; anything more means
        // it includes or prepends something, whose methods are *not*
        // imported. CRuby warns rather than failing.
        if globals.ancestors(*module).len() > 1 {
            let msg = format!(
                "warning: {} has ancestors, but Refinement#import_methods doesn't import their methods\n",
                globals.store.get_class_name(*module)
            );
            emit_stderr_warning(vm, globals, &msg);
        }
        for (name, entry) in globals.store[*module].own_method_table() {
            let Some(func_id) = entry.func_id() else {
                continue;
            };
            // Only genuinely `def`-defined bodies can be imported. CRuby
            // requires the entry itself to be VM_METHOD_TYPE_ISEQ, so an
            // `alias` entry or a visibility re-declaration of an inherited
            // method (`private :inherited`) raises even though the body it
            // leads to is written in Ruby — while `define_method(name,
            // method_obj)` re-registers the original ISEQ and imports.
            if globals.store[func_id].is_iseq().is_none()
                || entry.is_alias()
                || entry.is_visibility_shadow()
            {
                return Err(MonorubyErr::argumenterr(format!(
                    "Can't import method which is not defined with Ruby code: {}#{name}",
                    globals.store.get_class_name(*module)
                ))
                .quoting_classes(&globals.store, &[*module]));
            }
            imports.push((*name, func_id, entry.visibility()));
        }
        for (name, func_id, visi) in imports {
            // A body of its own: which refinements a body sees is a matter
            // of the body, and the module's method does not see these.
            let copy = crate::bytecodegen::copy_method(globals, func_id, &mut sources)?;
            if let Some(copy) = copy {
                let iseq = globals.store[copy].as_iseq();
                globals.store[iseq].refinements = Some(refinements);
            } else {
                globals.store.refinements_mut().add_imported(func_id);
            }
            let func_id = copy.unwrap_or(func_id);
            globals.add_method(refinement, name, func_id, visi);
            globals
                .store
                .coverage
                .method_defined(func_id, refinement, name);
        }
    }
    Globals::class_version_inc();
    Ok(lfp.self_val())
}

/// Write *msg* to Ruby's `$stderr` so mspec's `complain` matcher sees it.
fn emit_stderr_warning(vm: &mut Executor, globals: &mut Globals, msg: &str) {
    let stderr = globals
        .get_gvar(IdentId::get_id("$stderr"))
        .unwrap_or(Value::nil());
    let _ = vm.invoke_method_inner(
        globals,
        IdentId::get_id("write"),
        stderr,
        &[Value::string(msg.to_string())],
        None,
        None,
    );
}

///
/// ### Refinement#target
/// - target -> Class
///
/// [https://docs.ruby-lang.org/ja/latest/method/Refinement/i/target.html]
#[monoruby_builtin]
fn refinement_target(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    Ok(match globals.store[class_id].refined_class() {
        Some(refined) => globals.store[refined].get_module().as_val(),
        None => Value::nil(),
    })
}

///
/// `Refinement#to_s` / `#inspect` — `#<refinement:String@Shout>`.
/// Unlike `Module#to_s` this ignores any constant the refinement got
/// bound to; the refined class and the owner are what identify it.
#[monoruby_builtin]
fn refinement_tos(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let info = &globals.store[class_id];
    // `rb_mod_to_s` opens the refinement form's buffer with
    // `rb_usascii_str_new`; a Refinement with nothing to say falls
    // through to the anonymous-class rendering, which is
    // `rb_sprintf`'s (#1494).
    Ok(match (info.refined_class(), info.refinement_owner()) {
        (Some(refined), Some(owner)) => Value::string_usascii(format!(
            "#<refinement:{}@{}>",
            globals.store.get_class_name(refined),
            globals.store.get_class_name(owner)
        )),
        // `Refinement.new` — a Refinement that refines nothing.
        _ => Value::string_sprintf(format!("#<Refinement:0x{:016x}>", lfp.self_val().id())),
    })
}

/// `Refinement#include` / `#prepend` — always a TypeError. A refinement
/// is not a mixin target. CRuby names the method in the message, so the
/// two share an implementation but not a message.
#[monoruby_builtin]
fn refinement_include(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let name = vm
        .cfp()
        .lfp()
        .func_id();
    let name = globals.store[name].name().unwrap_or(IdentId::get_id("include"));
    Err(MonorubyErr::typeerr(format!(
        "Refinement#{name} has been removed"
    )))
}

///
/// ### Module#refinements
/// - refinements -> [Refinement]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/refinements.html]
#[monoruby_builtin]
fn refinements(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let v: Vec<Value> = globals.store[class_id]
        .own_refinements()
        .to_vec()
        .into_iter()
        .map(|r| globals.store[r].get_module().as_val())
        .collect();
    Ok(Value::array_from_vec(v))
}

///
/// ### Module.used_refinements
/// - used_refinements -> [Refinement]
///
/// The refinements activated in the *caller's* scope.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/s/used_refinements.html]
#[monoruby_builtin]
fn used_refinements(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let set = vm.caller_refinements(globals);
    let v: Vec<Value> = globals
        .store
        .refinements()
        .entries(set)
        .to_vec()
        .into_iter()
        .map(|(_, module)| globals.store[module].get_module().as_val())
        .collect();
    Ok(Value::array_from_vec(v))
}

///
/// ### Module.used_modules
/// - used_modules -> [Module]
///
/// The modules `using`-ed in the caller's scope — the owners of the
/// refinements [`used_refinements`] reports.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/s/used_modules.html]
#[monoruby_builtin]
fn used_modules(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let set = vm.caller_refinements(globals);
    let mut owners: Vec<ClassId> = vec![];
    for (_, module) in globals.store.refinements().entries(set).to_vec() {
        if let Some(owner) = globals.store[module].refinement_owner()
            && !owners.contains(&owner)
        {
            owners.push(owner);
        }
    }
    let v = owners
        .into_iter()
        .map(|o| globals.store[o].get_module().as_val())
        .collect();
    Ok(Value::array_from_vec(v))
}

/// Argument check shared by `Module#using` and `main.using`: the argument
/// must be a Module and *not* a Class (a Class can't hold refinements).
pub(super) fn expect_refinement_module(globals: &Globals, arg: Value) -> Result<ClassId> {
    match arg.is_class_or_module() {
        Some(module) if module.is_module() => Ok(module.id()),
        _ => Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Module)",
            arg.builtin_class_name(&globals.store)
        ))
        .quoting(&globals.store, arg)),
    }
}

///
/// ### Module#module_function
/// - module_function(*name) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/module_function.html]
#[monoruby_builtin]
fn module_function(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    // `module_function` is meaningful only on a Module. CRuby raises
    // TypeError when invoked on a Class (e.g. via
    // `Module.instance_method(:module_function).bind(Class.new).call`),
    // and we removed it from `Class`'s public method table elsewhere.
    require_module_receiver(globals, lfp.self_val(), "module_function")?;
    let arg0 = rest.as_val();
    let args = arg0.as_array();
    if args.is_empty() {
        vm.set_default_visibility(globals, Visibility::Private, true)?;
        return Ok(Value::nil());
    }
    let class_id = lfp.self_val().as_class_id();
    let mut names: Vec<IdentId> = Vec::with_capacity(args.len());
    for v in args.iter() {
        names.push(existing_method_name(vm, globals, class_id, *v)?);
    }
    // CRuby's `rb_mod_modfunc`: first `private *names`
    // (`set_method_visibility`), which adds an entry to the module only
    // for an inherited method that was not private yet — and then fires
    // `method_added` — and adds nothing when it already is (#2351) ...
    for &name in &names {
        let was_missing = !globals.store[class_id].has_own_method(name);
        globals.change_method_visibility_for_class(class_id, &[name], Visibility::Private)?;
        if was_missing && globals.store[class_id].has_own_method(name) {
            vm.invoke_method_added(globals, class_id, name, None)?;
        }
    }
    // ... then the public copy on the singleton (callable as `M.name`).
    for &name in &names {
        let func_id = globals
            .store
            .method_for_body(class_id, name)
            .and_then(|entry| entry.func_id())
            .ok_or_else(|| MonorubyErr::method_name_error(&globals.store, name, class_id, None))?;
        globals.store[func_id].set_module_function();
        vm.add_singleton_method(globals, class_id, name, func_id, Visibility::Public)?;
        let singleton = globals.store.get_metaclass(class_id).id();
        let original = globals.store[func_id].name().unwrap_or(name);
        globals.store.coverage.method_defined(func_id, singleton, original);
    }
    // CRuby return value: the single argument as-is when exactly one name
    // was passed, otherwise the original argument array (preserving the
    // caller's String/Symbol mix). `module_function(:foo)` -> `:foo`;
    // `module_function(:a, "b")` -> `[:a, "b"]`.
    if args.len() == 1 {
        Ok(args[0])
    } else {
        Ok(arg0)
    }
}

///
/// ### Module#private
/// - private(*name) -> self
/// - private(names) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/private.html]
#[monoruby_builtin]
fn private(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] arg: Array,
) -> Result<Value> {
    change_visi(vm, globals, lfp.self_val(), arg, Visibility::Private)
}

///
/// ### Module#protected
/// - protected(*name) -> self
/// - protected(names) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/protected.html]
#[monoruby_builtin]
fn protected(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] arg: Array,
) -> Result<Value> {
    change_visi(vm, globals, lfp.self_val(), arg, Visibility::Protected)
}

///
/// ### Module#public
/// - public(*name) -> self
/// - public(names) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Module/i/public.html]
#[monoruby_builtin]
fn public(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] arg: Array,
) -> Result<Value> {
    change_visi(vm, globals, lfp.self_val(), arg, Visibility::Public)
}

pub(super) fn change_visi(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg: Array,
    visi: Visibility,
) -> Result<Value> {
    if arg.len() == 0 {
        // CRuby's `public`/`protected`/`private` (no arguments) also
        // turns off the `module_function` toggle, so subsequent `def`s
        // become regular instance methods again.
        vm.set_default_visibility(globals, visi, false)?;
        return Ok(Value::nil());
    }
    // At top level `self` is the `main` object (an Object instance, not
    // a Module); CRuby's default definee there is `Object`, so e.g.
    // `private :m` makes `Object#m` private. Fall back to OBJECT_CLASS
    // for any non-module receiver.
    let class_id = if self_val.is_class().is_some() || self_val.is_module().is_some() {
        self_val.as_class_id()
    } else {
        OBJECT_CLASS
    };
    // `set_method_visibility` is `rb_check_frozen(self)` before it reads
    // a name — the class itself, also for a singleton class (unlike a
    // method definition, `Store::class_modify_check`).
    globals.store[class_id]
        .get_module()
        .as_val()
        .ensure_not_frozen(&globals.store)?;
    let (res, names) = extract_names(globals, class_id, arg)?;
    // CRuby fires `method_added` only when `private` / `protected` /
    // `public` adds a *new* entry to the receiver's method table —
    // i.e. when the method was inherited rather than defined locally.
    // Capture which names were missing locally before the call so we
    // can fire after `change_method_visibility_for_class` runs.
    let was_missing_locally: Vec<bool> = names
        .iter()
        .map(|n| !globals.store[class_id].has_own_method(*n))
        .collect();
    globals.change_method_visibility_for_class(class_id, &names, visi)?;
    if globals.store.basic_op_redefined() {
        let loc = vm.nearest_caller_location(&globals.store);
        vm.warn_redefined_basic_ops(globals, loc)?;
    }
    for (name, was_missing) in names.iter().zip(was_missing_locally) {
        if was_missing && globals.store[class_id].has_own_method(*name) {
            vm.invoke_method_added(globals, class_id, *name, None)?;
        }
    }
    Ok(res)
}

/// The method names a visibility setter was given (`set_method_visibility`):
/// one Array of them, or the arguments themselves. A name no Symbol
/// exists for names no method of *class_id* (`rb_print_undef_str`).
fn extract_names(
    globals: &mut Globals,
    class_id: ClassId,
    arg: Array,
) -> Result<(Value, Vec<IdentId>)> {
    let (res, list) = match arg.len() {
        1 => match arg[0].try_array_ty() {
            Some(ary) => (arg[0], ary.to_vec()),
            None => (arg[0], vec![arg[0]]),
        },
        _ => (arg.as_val(), arg.to_vec()),
    };
    let mut names = Vec::with_capacity(list.len());
    for v in list {
        match v.expect_symbol_or_existing_string(&globals.store)? {
            Some(id) => names.push(id),
            None => return Err(undefined_method_unknown(globals, class_id, v)),
        }
    }
    Ok((res, names))
}

/// The name of a method of *class_id* that has to exist already
/// (`rb_check_id`, then `rb_print_undef_str`): a String no Symbol
/// exists for is the NameError with that String as `#name`, and makes
/// no Symbol.
fn existing_method_name(
    vm: &mut Executor,
    globals: &mut Globals,
    class_id: ClassId,
    arg: Value,
) -> Result<IdentId> {
    match checked_name(vm, globals, arg)? {
        CheckedName::Id(id) => Ok(id),
        CheckedName::Unknown(s) => Err(undefined_method_unknown(globals, class_id, s)),
    }
}

/// `rb_print_undef_str`: [`MonorubyErr::method_name_error`] about a
/// name that is a String.
fn undefined_method_unknown(globals: &mut Globals, class_id: ClassId, name: Value) -> MonorubyErr {
    let module = globals.store[class_id].get_module();
    let kind = if module.is_singleton().is_none() && module.as_val().ty() == Some(ObjTy::MODULE) {
        "module"
    } else {
        "class"
    };
    let class_name = globals.store.nameerr_class_name(class_id);
    name_error_unknown(
        globals,
        "undefined method '",
        name,
        &format!("' for {kind} '{class_name}'"),
        module.as_val(),
    )
}

/// `rb_method_name_error` with a String:
/// [`MonorubyErr::undef_method_name_error`] about a name no Symbol
/// exists for.
fn undef_method_unknown(globals: &mut Globals, class_id: ClassId, name: Value) -> MonorubyErr {
    let module = globals.store[class_id].get_module();
    let (kind, shown) = match module.is_singleton() {
        Some(attached) => match attached.is_class_or_module() {
            Some(m) => ("class", m),
            None => ("class", module),
        },
        None if module.as_val().ty() == Some(ObjTy::MODULE) => ("module", module),
        None => ("class", module),
    };
    let class_name = globals.store.nameerr_class_name(shown.id());
    name_error_unknown(
        globals,
        "undefined method '",
        name,
        &format!("' for {kind} '{class_name}'"),
        shown.as_val(),
    )
}

#[cfg(test)]
mod tests;
