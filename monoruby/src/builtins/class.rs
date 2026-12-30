use super::*;
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};

//
// Class class
//

pub fn gen_class_allocate() -> Box<InlineGen> {
    Box::new(gen_class_allocate_inline)
}

///
/// Inline `Class#allocate`: the receiver class's `alloc_func` (resolved
/// at JIT-compile time from the speculated `self_class`) and its
/// `class_id` are embedded as constants, so the allocation is a single
/// direct `call` with no native trampoline / method dispatch. Falls
/// back (returns false ⇒ normal native `allocate`) when the call site
/// is not simple or the class has no `alloc_func`.
///
pub(super) fn gen_class_allocate_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    self_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let Some(self_class) = self_class else {
        // The call site could not prove the receiver's class (a multi-class
        // dispatch arm / the class-set guard); this generator needs it.
        return false;
    };
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    // `Class#allocate`'s receiver is a class object, so its class is
    // that class's singleton (metaclass). Unwrap to the attached class
    // to read the right `alloc_func`.
    let mut self_module = store[self_class.id()].get_module();
    if let Some(origin) = self_module.is_singleton() {
        self_module = origin.as_class();
    }
    let class_id = self_module.id();

    // Instantiating a singleton class raises TypeError; bail to the
    // native `allocate` (`call_alloc_func`) so it does the raising.
    if store[class_id].get_module().is_singleton().is_some() {
        return false;
    }

    let alloc_func = match store[class_id].alloc_func() {
        Some(f) => f,
        None => return false,
    };
    let CallSiteInfo { recv, dst, .. } = *callsite;

    // Runtime identity guard: the compile speculates that the receiver
    // *is* the attached class object of `self_class`, but the dispatch
    // class is not injective over receivers — an object's singleton
    // class shares it with the attached object's class (for `o` an
    // instance of `Foo`, both `Foo` and `o.singleton_class` dispatch as
    // `#<Class:Foo>`), so `o.singleton_class.new` would otherwise enter
    // the code compiled for `Foo.new` and allocate a `Foo` instead of
    // raising TypeError. Deopt on mismatch: the interpreter's native
    // `allocate` then does the raising.
    //
    // A receiver the abstract state already holds as that very class
    // object (`Foo.allocate` on a folded constant `Foo`, guarded by the
    // const version) needs no runtime comparison.
    if state.concrete_value(recv).map(|v| v.id()) != Some(self_module.as_val().id()) {
        state.load(ir, recv, GP::Rax);
        let deopt = ir.new_deopt(state);
        ir.guard_value_identity(self_module.as_val(), deopt);
    }

    // Both stock allocators produce a payload small enough to write with
    // a few stores, so for them the call is replaced by an inline
    // allocation. Any class with its own `alloc_func` (Array, Hash,
    // String, Range, IO, …) builds something else and keeps the call.
    //
    // * `default_alloc_func` — a plain object: header plus
    //   `OBJECT_INLINE_IVAR` nil slots. Requires the class's ivar count to
    //   fit those slots, because beyond them the allocator pre-sizes the
    //   spilled ivar table, which needs a malloc. That check is a pure
    //   optimization gate, not a correctness one: `var_table: None` is
    //   valid for any object (it is what `RValue::new_object` stores) and
    //   the table grows on demand, so a class that gains ivars after this
    //   compile stays correct — it merely loses the pre-sizing.
    // * `struct_alloc_func` — a `Struct` subclass instance: header plus
    //   `len` nil slots. The member count is baked here so the per-
    //   allocation `/members` class-chain walk disappears; only structs
    //   that fit `STRUCT_INLINE_SLOTS` qualify, so the inline/heap choice
    //   in the slot layout can never be mis-encoded.
    let inline_alloc = if std::ptr::fn_addr_eq(alloc_func, crate::default_alloc_func as AllocFunc)
        && store[class_id].ivar_len() <= OBJECT_INLINE_IVAR
    {
        Some(InlineAlloc::Object)
    } else if std::ptr::fn_addr_eq(alloc_func, crate::struct_alloc_func as AllocFunc) {
        let len = crate::struct_members_len(store, class_id);
        (len <= STRUCT_INLINE_SLOTS).then_some(InlineAlloc::Struct(len as u16))
    } else {
        None
    };

    // The live fprs are saved only around the runtime fallback inside the
    // emitted code: the inline fast path touches no float register.
    let using_fpr = state.get_using_fpr(ir);
    ir.inline(move |r#gen, _, _, _| {
        r#gen.emit_class_allocate(
            class_id.u32(),
            alloc_func as *const () as u64,
            inline_alloc,
            using_fpr,
        )
    });
    // The allocator produces an instance of exactly `class_id`. Record
    // that class in the abstract state so the trailing
    // `o.__builtin_initialize__(...)` resolves to a single, statically
    // known `class_id#initialize` (monomorphic per the self-class-
    // specialized `Class#new`). Without this the allocated object's
    // class is unknown, forcing a polymorphic inline-cache dispatch
    // that thrashes / deopts on every construction when many classes
    // are built through the shared `Class#new` (e.g. aobench).
    state.def_reg2acc_class(ir, GP::Rax, dst, class_id);
    true
}

pub(super) fn init(globals: &mut Globals) {
    // Class.allocate / Class#new on a class object both produce a fresh,
    // uninitialized Class. Install that as Class's alloc_func so it flows
    // through the unified `Class#allocate` path.
    globals.store[CLASS_CLASS].set_alloc_func(class_alloc_func);
    // class methods
    globals.define_builtin(
        CLASS_CLASS,
        builtin_sig("new", CLASS_NEW_SIG).class_method(),
    );

    // instance methods. The default `Class#allocate` consults the receiver
    // class's `ClassInfo.alloc_func`, raising TypeError when None.
    // Public, user-overridable `Class#allocate` (CRuby semantics:
    // `klass.allocate` directly dispatches to a user override — an
    // override is a different FuncId, so this inline generator never
    // applies to it). Carries the same inline-asm generator as
    // `__builtin_allocate__`, so a monomorphic `Foo.allocate` call site
    // compiles to a direct `alloc_func` call (receiver-identity-guarded;
    // see `gen_class_allocate_inline`) instead of the native trampoline,
    // and the allocated object's class is recorded for monomorphic
    // downstream dispatch.
    globals.define_builtin(
        CLASS_CLASS,
        builtin("allocate", allocate, 0).inline(inline_gen2!(gen_class_allocate())),
    );
    // Private, non-overridable internal allocator that the Ruby
    // `Class#new` (startup.rb) calls. Users override `allocate`, not
    // this name, so `new` keeps CRuby's "bypass user allocate"
    // semantics while still being a Ruby trampoline. Carries the
    // inline-asm generator so the allocation inside a specialized
    // `Class#new` is emitted as a direct `call` (no native trampoline).
    let alloc_fid = globals.define_builtin(
        CLASS_CLASS,
        builtin("__builtin_allocate__", allocate, 0).inline(inline_gen2!(gen_class_allocate())),
    );
    globals.add_method(
        CLASS_CLASS,
        IdentId::get_id("__builtin_allocate__"),
        alloc_fid,
        Visibility::Private,
    );
    // Left out of the reflection lists (`private_methods`, …), as the
    // `__name` helpers are.
    globals.store.set_builtin_allocate(alloc_fid);
    // The twin of the Ruby `Class#new` for a call site whose scope may
    // refine `initialize` (`Store::site_target`). In no method table: a
    // site reaches it only by that redirection, under the name `new`.
    let fid = globals.define_unbound_builtin_func_with_kw(
        "new",
        class_new_refined,
        0,
        0,
        true,
        &[],
        true,
    );
    globals.store[fid].set_owner_class(CLASS_CLASS);
    globals.store.record_class_new_refined_fid(fid);
    // NOTE: no native `Class#new` — the canonical instance constructor is
    // the Ruby trampoline in startup.rb (`__builtin_allocate__` +
    // forwarded `__builtin_initialize__`), whose `(...)` forward the
    // interpreter and JIT optimize end-to-end.
    globals.define_builtin_func(CLASS_CLASS, "superclass", superclass, 0);
    globals.define_builtin_func(CLASS_CLASS, "attached_object", attached_object, 0);
    // Class#initialize is private and raises TypeError for already-initialized classes.
    // Class.allocate creates an "uninitialized" class (no superclass, no name).
    globals.define_builtin(
        CLASS_CLASS,
        builtin_sig("initialize", CLASS_INITIALIZE_SIG).private(),
    );
    // hook method (no-op by default, overridden by startup.rb)
    globals.define_builtin(
        CLASS_CLASS,
        builtin("inherited", class_noop_hook, 1).private(),
    );

    // CRuby explicitly undefines a handful of `Module`-only methods on
    // `Class` so e.g. `Class.new.send(:append_features, …)` raises
    // NoMethodError instead of treating Class as a Module-mixer.
    // Surfaced by ruby/spec `core/module/{append,prepend}_features_spec.rb`,
    // `extend_object_spec.rb`, and `module_function_spec.rb` "on Class
    // is undefined".
    for m in [
        "append_features",
        "prepend_features",
        "extend_object",
        "module_function",
        "refine",
    ] {
        let _ = globals.undef_method_for_class(CLASS_CLASS, IdentId::get_id(m));
    }
}

/// No-op hook for Class#inherited (overridden by startup.rb).
#[monoruby_builtin]
fn class_noop_hook(_: &mut Executor, _: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::nil())
}

/// ### Class.new
/// - new(superclass = Object) -> Class
/// - [NOT SUPPORTED] new(superclass = Object) {|klass| ... } -> Class
///
/// [https://docs.ruby-lang.org/ja/latest/method/Class/s/new.html]
#[monoruby_builtin]
fn class_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let superclass = if let Some(arg) = arg0 {
        Some(expect_class_for_superclass(arg, globals)?)
    } else {
        None
    };
    let superclass_val = superclass
        .unwrap_or_else(|| globals.store.object_class())
        .as_val();
    let m = globals.store.define_unnamed_class(superclass);
    let obj = m.as_val();
    vm.invoke_method_inner(
        globals,
        IdentId::INHERITED,
        superclass_val,
        &[obj],
        None,
        None,
    )?;
    if let Some(block) = lfp.block() {
        vm.module_eval(globals, m, block)?;
    }
    Ok(obj)
}

/// Allocator installed on `Class` itself. Produces a new uninitialized
/// `Class` value (no name, no superclass), used by both `Class.allocate`
/// and the bootstrap path of `Class.new`.
pub(crate) extern "C" fn class_alloc_func(_class_id: ClassId, globals: &mut Globals) -> Value {
    globals.store.allocate_uninit_class().as_val()
}

/// Whether *class* came from `Class.allocate` and was not initialized
/// since: it has neither a name nor a superclass, and is not BasicObject.
fn is_uninitialized(globals: &Globals, class: Module) -> bool {
    globals.store[class.id()].get_name().is_none()
        && class.superclass().is_none()
        && class.id() != BASIC_OBJECT_CLASS
}

/// Validate a value used as a superclass for `Class.new`/`Class#initialize`.
/// Raises TypeError with a CRuby-compatible message when the value is not a
/// real (non-singleton) Class. Same rules as the `class X < expr` keyword
/// (see `Executor::expect_superclass`).
fn expect_class_for_superclass(val: Value, globals: &Globals) -> Result<Module> {
    match val.is_class() {
        // A class from `Class.allocate` that was never initialized has no
        // superclass of its own to continue the chain with (#2647).
        Some(class) if is_uninitialized(globals, class) => Err(MonorubyErr::typeerr(
            "can't inherit uninitialized class",
        )),
        Some(class) if class.id() == CLASS_CLASS => {
            Err(MonorubyErr::typeerr("can't make subclass of Class"))
        }
        Some(class) if class.is_singleton().is_none() => Ok(class),
        Some(_) => Err(MonorubyErr::typeerr(
            "can't make subclass of singleton class",
        )),
        None => Err(MonorubyErr::typeerr(format!(
            "superclass must be an instance of Class (given an instance of {})",
            val.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, val)),
    }
}

/// ### Class#attached_object
/// - attached_object -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Class/i/attached_object.html]
#[monoruby_builtin]
fn attached_object(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class = lfp.self_val().as_class();
    match class.is_singleton() {
        Some(attached) => Ok(attached),
        None => {
            let name = class.id().get_name(&globals.store);
            Err(MonorubyErr::typeerr(format!(
                "`{name}' is not a singleton class"
            )))
        }
    }
}

/// ### Class#initialize
/// - initialize(superclass = Object) -> Class
///
/// Private. Raises TypeError if the receiver has already been initialized
/// (e.g. any normal class) or if the requested superclass is `Class` itself.
/// monoruby treats a class created via `Class.allocate` as uninitialized: such
/// a class has neither a name nor a superclass set.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Class/i/initialize.html]
#[monoruby_builtin]
fn class_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let mut self_module = lfp.self_val().as_class();
    let class_id = self_module.id();
    let info = &globals.store[class_id];
    if info.get_name().is_some() || self_module.superclass().is_some() {
        return Err(MonorubyErr::typeerr("already initialized class"));
    }
    let superclass = if let Some(arg) = arg0 {
        expect_class_for_superclass(arg, globals)?
    } else {
        globals.store.object_class()
    };
    self_module.set_superclass(Some(superclass));
    // The allocator and the kind of instance come from the superclass, as
    // they do for a class that is made with one (`generate_class_obj`).
    let (alloc, ty) = {
        let sc = &globals.store[superclass.id()];
        (sc.alloc_func(), sc.instance_ty())
    };
    let info = &mut globals.store[class_id];
    if let Some(alloc) = alloc {
        info.set_alloc_func(alloc);
    }
    if let Some(ty) = ty {
        info.set_instance_ty(ty);
    }
    // So does the metaclass, which was made under `Class` when the class
    // was allocated: the superclass's singleton methods are inherited.
    let super_meta = globals.store.get_metaclass(superclass.id());
    let mut meta = globals.store.get_metaclass(class_id);
    meta.set_superclass(Some(super_meta));
    Globals::class_version_inc();
    // The class joins its superclass's chain only now, and so does every
    // class made from it while it had none.
    globals.store.refresh_all_displays();
    // The rest is `Class.new`'s: the `inherited` hook, then the block.
    let self_val = lfp.self_val();
    vm.invoke_method_inner(
        globals,
        IdentId::INHERITED,
        superclass.as_val(),
        &[self_val],
        None,
        None,
    )?;
    if let Some(block) = lfp.block() {
        vm.module_eval(globals, self_module, block)?;
    }
    Ok(self_val)
}

/// ### Class#superclass
/// - superclass -> Class | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Class/i/superclass.html]
#[monoruby_builtin]
fn superclass(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class = lfp.self_val().as_class();
    match class.get_real_superclass() {
        Some(class) => Ok(class.into()),
        None => {
            // Distinguish uninitialized classes (from Class.allocate) from BasicObject.
            if is_uninitialized(globals, class) {
                return Err(MonorubyErr::typeerr("uninitialized class"));
            }
            Ok(Value::nil())
        }
    }
}

/// ### Class#allocate
/// - allocate -> object
///
/// Default `allocate` for every class. Looks up `ClassInfo.alloc_func` on
/// the receiver class and invokes it. Raises TypeError when the class has
/// no allocator (None).
///
/// `Class#new` for a call site in a scope that may refine `initialize`:
/// the allocation, then `initialize` looked up as the *calling site*
/// sees it. CRuby 4.0 compiles `Foo.new(...)` to exactly that
/// (`opt_new`), so a refined `initialize` runs there although
/// `Class#new` itself — `Foo.send(:new)`, `Foo.method(:new).call` —
/// never sees one. See `Store::site_target`.
///
#[monoruby_builtin]
fn class_new_refined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let obj = call_alloc_func(globals, class_id)?;
    // A site that passes a block is not an `opt_new` in CRuby but an
    // ordinary send of `new`, so its `initialize` is the unrefined one.
    // So is `Array.new`, which is a method of its own there
    // (`rb_ary_s_new`) and calls `initialize` from C.
    let is_array = globals.store.class_in_ancestors(class_id, ARRAY_CLASS);
    let set = if lfp.block().is_some() || is_array {
        RefinementSetId::EMPTY
    } else {
        vm.caller_site_refinements(globals)
    };
    let args = lfp.arg(0).as_array();
    let kw = lfp
        .try_arg(1)
        .and_then(|kw| kw.try_hash_ty())
        .filter(|kw| !kw.is_empty());
    vm.invoke_method_in(
        globals,
        IdentId::INITIALIZE,
        obj,
        &args,
        lfp.block(),
        kw,
        true,
        set,
    )?;
    Ok(obj)
}

///
/// [https://docs.ruby-lang.org/ja/latest/method/Class/i/allocate.html]
#[monoruby_builtin]
fn allocate(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    call_alloc_func(globals, class_id)
}

/// Look up the receiver class's `alloc_func` and invoke it; raise the
/// standard "allocator undefined" TypeError when None.
pub(crate) fn call_alloc_func(globals: &mut Globals, class_id: ClassId) -> Result<Value> {
    // A singleton class (metaclass) can never be instantiated: `new` and
    // `allocate` both raise TypeError in CRuby, even though the singleton
    // inherits an allocator through its attached object's class.
    if globals.store[class_id].get_module().is_singleton().is_some() {
        return Err(MonorubyErr::typeerr(
            "can't create instance of singleton class",
        ));
    }
    match globals.store[class_id].alloc_func() {
        Some(f) => Ok(f(class_id, globals)),
        // Fully-qualified name (`Enumerator::ArithmeticSequence`), the
        // same string `Module#name` reports — `ClassId::get_name` gives
        // only the leaf.
        None => {
            // `class_get_alloc_func`: a class `Class.allocate` made, with
            // no superclass to take an allocator from yet.
            if is_uninitialized(globals, globals.store[class_id].get_module()) {
                return Err(MonorubyErr::typeerr(
                    "can't instantiate uninitialized class",
                ));
            }
            let name = globals.store.get_class_name(class_id);
            Err(MonorubyErr::typeerr(format!("allocator undefined for {name}")))
        }
    }
}

#[cfg(test)]
mod tests;
