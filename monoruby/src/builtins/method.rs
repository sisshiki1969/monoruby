use super::*;
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};

//
// Method / UnboundMethod class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Method", METHOD_CLASS, ObjTy::METHOD);
    globals.store[METHOD_CLASS].clear_alloc_func();
    // rest + kw_rest: caller keyword arguments are collected separately
    // (`lfp.try_arg(1)`) and forwarded to the target method as keywords,
    // so `m.call(a: 1)` reaches `def foo(a:)` / `def foo(**kw)` correctly
    // instead of degrading into a positional Hash.
    let call_fid = globals.define_builtin(
        METHOD_CLASS,
        builtin_sig("call", CALL_SIG)
            .aliases(&["[]", "==="])
            .inline(inline_gen2!(method_object_call)),
    );
    globals.store.set_method_object_call_fid(call_fid);
    globals.define_builtin_func(METHOD_CLASS, "arity", arity, 0);
    globals.define_builtin_func(METHOD_CLASS, "to_proc", to_proc, 0);
    globals.define_builtin_func(METHOD_CLASS, "source_location", source_location, 0);
    globals.define_builtin_func(METHOD_CLASS, "name", name, 0);
    globals.define_builtin_func(METHOD_CLASS, "original_name", original_name, 0);
    globals.define_builtin_func(METHOD_CLASS, "receiver", receiver, 0);
    globals.define_builtin_func(METHOD_CLASS, "owner", owner, 0);
    globals.define_builtin_func(METHOD_CLASS, "super_method", super_method, 0);
    globals.define_builtin_func(METHOD_CLASS, "unbind", unbind, 0);
    globals.define_builtin_func(METHOD_CLASS, "parameters", parameters, 0);
    globals.define_builtin(
        METHOD_CLASS,
        builtin("inspect", inspect, 0).aliases(&["to_s"]),
    );
    globals.define_builtin_func(METHOD_CLASS, "hash", method_hash, 0);
    kernel::define_own_clone_and_dup(globals, METHOD_CLASS);
    globals.define_builtin(
        METHOD_CLASS,
        builtin_sig("==", METHOD_EQ_SIG).aliases(&["eql?"]),
    );

    globals.define_builtin_class_under_obj("UnboundMethod", UMETHOD_CLASS, ObjTy::METHOD);
    globals.store[UMETHOD_CLASS].clear_alloc_func();
    globals.define_builtin_func(UMETHOD_CLASS, "arity", uarity, 0);
    globals.define_builtin(UMETHOD_CLASS, builtin_sig("bind", BIND_SIG));
    // rest + kw_rest, like Method#call: keywords forward as keywords.
    let bind_call_fid =
        globals.define_builtin(UMETHOD_CLASS, builtin_sig("bind_call", BIND_CALL_SIG));
    globals.store.set_bind_call_fid(bind_call_fid);
    globals.define_builtin_func(UMETHOD_CLASS, "source_location", usource_location, 0);
    globals.define_builtin_func(UMETHOD_CLASS, "name", uname, 0);
    globals.define_builtin_func(UMETHOD_CLASS, "original_name", uoriginal_name, 0);
    globals.define_builtin_func(UMETHOD_CLASS, "owner", uowner, 0);
    globals.define_builtin_func(UMETHOD_CLASS, "super_method", usuper_method, 0);
    globals.define_builtin_func(UMETHOD_CLASS, "parameters", uparameters, 0);
    globals.define_builtin(
        UMETHOD_CLASS,
        builtin("inspect", uinspect, 0).aliases(&["to_s"]),
    );
    globals.define_builtin_func(UMETHOD_CLASS, "hash", umethod_hash, 0);
    kernel::define_own_clone_and_dup(globals, UMETHOD_CLASS);
    globals.define_builtin(
        UMETHOD_CLASS,
        builtin_sig("==", UMETHOD_EQ_SIG).aliases(&["eql?"]),
    );
}

///
/// ### Method#==
///
/// - self == other -> bool
/// - eql?(other) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/=3d=3d.html]
#[monoruby_builtin]
fn method_eq(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // The class with a singleton class in it, as CRuby's `CLASS_OF`: a
    // `clone` of a Method with a singleton method has a singleton class
    // of its own and is not `==` to its original. (CRuby's `dup` is: it
    // allocates the copy in the original's singleton class, singleton
    // methods included, which is not followed here.)
    if self_val.class() != other.class() {
        return Ok(Value::bool(false));
    }
    let a = self_val.as_method();
    let b = other.as_method();
    if a.receiver() != b.receiver()
        || module_bound(&globals.store, self_val) != module_bound(&globals.store, other)
        || method_klass(self_val) != method_klass(other)
    {
        return Ok(Value::bool(false));
    }
    let eq = match (a.method_missing_name(), b.method_missing_name()) {
        (Some(an), Some(bn)) => an == bn,
        (None, None) => same_definition(globals, a.func_id(), b.func_id()),
        _ => false,
    };
    Ok(Value::bool(eq))
}

/// CRuby's `rb_method_definition_eq`: the same body, or two builtin
/// methods over one function with one arity — `Integer#==` and
/// `Integer#===` are separate method entries (each labels its own
/// backtrace frame), and still equal as Method objects.
fn same_definition(globals: &Globals, a: FuncId, b: FuncId) -> bool {
    a == b
        || match (
            crate::ext::method_function(globals, a),
            crate::ext::method_function(globals, b),
        ) {
            (Some(x), Some(y)) => x == y && globals.store[a].arity() == globals.store[b].arity(),
            _ => false,
        }
}

/// What `#hash` digests of the body *fid*: the same for any two bodies
/// [`same_definition`] holds for.
fn definition_hash(globals: &Globals, fid: FuncId) -> u64 {
    match crate::ext::method_function(globals, fid) {
        Some(addr) => addr,
        None => fid.get() as u64,
    }
}

///
/// ### UnboundMethod#==
///
/// - self == other -> bool
/// - eql?(other) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/=3d=3d.html]
#[monoruby_builtin]
fn umethod_eq(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if self_val.class() != other.class() {
        return Ok(Value::bool(false));
    }
    let a = self_val.as_umethod();
    let b = other.as_umethod();
    if umethod_class(&globals.store, a) != umethod_class(&globals.store, b) {
        return Ok(Value::bool(false));
    }
    let eq = match (a.method_missing_name(), b.method_missing_name()) {
        (Some(an), Some(bn)) => an == bn,
        (None, None) => same_definition(globals, a.func_id(), b.func_id()),
        _ => false,
    };
    Ok(Value::bool(eq))
}

///
/// ### Method#call
///
/// - self[*args] -> object
/// - call(*args) -> object
/// - call(*args) { ... } -> object
/// - self === *args -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/call.html]
/// The kw_rest Hash collected at `slot` (for `call`/`bind_call`,
/// registered rest + kw_rest), as forwardable keyword arguments. An
/// absent or empty Hash means "no keywords" (`m.call(**{})` behaves
/// like `m.call`), matching Ruby call semantics.
fn forwarded_kw(kw: Option<Value>) -> Option<Hashmap> {
    kw.filter(|v| v.try_hash_ty().is_some_and(|h| !h.is_empty()))
        .map(Hashmap::new)
}

#[monoruby_builtin]
fn call(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    let func_id = method.func_id();
    let receiver = method.receiver();

    if let Some(target) = method.method_missing_name() {
        // Dispatch `receiver.method_missing(target, *args, &blk)` dynamically
        // by name so that redefining `method_missing` after the Method was
        // created is honored, and the real `target` method is never called
        // even if it later comes to exist.
        let mut args = vec![Value::symbol(target)];
        args.extend(rest.iter().copied());
        return vm.invoke_method_inner(
            globals,
            IdentId::METHOD_MISSING,
            receiver,
            &args,
            lfp.block(),
            forwarded_kw(kw_rest),
        );
    }

    let found = (method.lookup_name(&globals.store), method.place());
    vm.invoke_method_object_func(
        globals,
        func_id,
        found,
        receiver,
        &rest,
        lfp.block(),
        forwarded_kw(kw_rest),
    )
}

///
/// JIT generator for `Method#call`: read the bound `FuncId` and receiver
/// out of the `Method` and call it directly, instead of gathering the
/// arguments into a rest `Array` and re-entering through the builtin.
///
/// Declines unless the call site proved a `Method` receiver, since the
/// emitted code reads `MethodInner` fields off it. A `method_missing`
/// proxy and a Method bound to `Kernel#binding` or to `send`
/// (`Store::method_call_inline_bails`) leave the emitted code at run
/// time for `runtime::method_object_call_proxy`.
///
pub fn method_object_call(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    if recv_class.map(CachedClass::id) != Some(METHOD_CLASS) {
        return false;
    }
    let callsite = &store[callid];
    // A site that hands a block on (`m.call(&b)`) is not simple and
    // keeps the builtin's frame, which is what tells that the block is
    // a Proc from there on (`kernel::handed_on_as_proc`, #3281).
    if !callsite.is_simple() {
        return false;
    }

    state.write_back_recv_and_callargs(ir, callsite);
    let using_fpr = state.get_using_fpr(ir);
    let dst = callsite.dst;
    let evict = state.inline_call_prologue(ir, dst);
    let error = ir.new_error(state);
    let call_site_pc = state.pc().as_ptr() as u64;
    ir.inline(move |r#gen, store, labels, _| {
        let error = &labels[error];
        r#gen.method_object_call_inline(callid, store, using_fpr, error, call_site_pc, evict);
    });
    state.inline_call_epilogue(ir, store, evict, using_fpr, dst);
    // The method called runs arbitrary Ruby: it can define methods and
    // give the objects this frame holds singleton classes.
    state.unset_class_version_guard();
    state.unset_const_version_guard();
    true
}

///
/// ### Method#arity
///
/// - arity -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/arity.html]
#[monoruby_builtin]
fn arity(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    if method.method_missing_name().is_some() {
        return Ok(Value::integer(-1));
    }
    let func_id = method.func_id();
    Ok(Value::integer(globals[func_id].arity()))
}

///
/// ### UnboundMethod#arity
///
/// - arity -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/arity.html]
#[monoruby_builtin]
fn uarity(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    if method.method_missing_name().is_some() {
        return Ok(Value::integer(-1));
    }
    let func_id = method.func_id();
    Ok(Value::integer(globals[func_id].arity()))
}

///
/// ### Method#to_proc
///
/// - to_proc -> Proc
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/to_proc.html]
// TODO: support keyword arguments
#[monoruby_builtin]
fn to_proc(_: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    // CRuby's Method#to_proc is a lambda bound to the Method's
    // receiver: its self ignores instance_exec/instance_eval rebinding
    // and a block passed to the proc is forwarded to the method. We
    // mirror Symbol#to_proc — stash the Method object on the proc's
    // outer frame and run a shared body that re-invokes it.
    let method_val = lfp.self_val();
    let body_fid = METHOD_TO_PROC_BODY_FUNCID;
    let outer_lfp = Lfp::heap_frame(method_val, globals[body_fid].meta());
    let proc = Proc::from_outer(outer_lfp, body_fid, pc);
    Ok(proc.into())
}

///
/// ### UnboundMethod#bind
///
/// - bind(obj) -> Method
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/bind.html]
#[monoruby_builtin]
fn bind(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    recv: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    let owner = method.owner();
    let func_id = method.func_id();
    let lookup = method.lookup_name(&globals.store);
    let original = method.original_name(&globals.store);
    check_bind_receiver(globals, owner, recv)?;
    Ok(Value::new_method_bound(
        recv, func_id, owner, lookup, original,
    ))
}

/// Whether `method` is one `UnboundMethod#bind` made of a module's
/// method: CRuby binds it through an iclass of the module
/// (`convert_umethod_to_method_components`), whatever the receiver. A
/// refinement's method is bound to the refined class instead, like a
/// method of that class.
fn module_bound(store: &Store, method: Value) -> bool {
    if !method.rvalue().method_is_bound() {
        return false;
    }
    let owner = store[body_class(store, method.as_method())]
        .get_module()
        .as_val();
    owner.ty() == Some(ObjTy::MODULE) && owner.class() != REFINEMENT_CLASS
}

/// The class the body of `method` was defined in, which `#inspect` names
/// and `#==` compares: not the owner where that only re-declared the
/// visibility (`Store::body_class`).
fn body_class(store: &Store, method: &MethodInner) -> ClassId {
    match method.method_missing_name() {
        Some(_) => method.owner(),
        None => store.body_class(method.owner(), method.lookup_name(store), method.func_id()),
    }
}

/// [`body_class`] of an UnboundMethod.
fn umethod_class(store: &Store, method: &UMethodInner) -> ClassId {
    match method.method_missing_name() {
        Some(_) => method.owner(),
        None => store.body_class(method.owner(), method.lookup_name(store), method.func_id()),
    }
}

/// The class `method` belongs to, CRuby's `METHOD::klass`, which
/// `Method#==` compares and `#inspect` names in front of the owner: the
/// receiver's class, or the owner for a Method `#super_method` made.
fn method_klass(method: Value) -> ClassId {
    let inner = method.as_method();
    if method.rvalue().method_is_super() {
        inner.owner()
    } else {
        inner.receiver().class()
    }
}

/// Whether `#inspect` names `method` by its owner alone, as it names an
/// UnboundMethod: a module's method bound by `UnboundMethod#bind`, and a
/// Method `#super_method` made, whose class is its owner (#2609). A
/// singleton method is named by its receiver either way.
fn named_by_owner(store: &Store, method: Value) -> bool {
    module_bound(store, method)
        || (method.rvalue().method_is_super()
            && store[method.as_method().owner()]
                .get_module()
                .is_singleton()
                .is_none())
}

/// CRuby `convert_umethod_to_method` bind check: the receiver must be
/// `kind_of?` the module the method was defined in. A genuine `Module`
/// owner (mixin) binds freely; a `Class`/singleton-class owner requires
/// the receiver's class (the metaclass, for a class/module receiver) to
/// have `owner` in its ancestor chain.
fn check_bind_receiver(globals: &mut Globals, owner: ClassId, recv: Value) -> Result<()> {
    let owner_module = globals.store[owner].get_module();
    // A module's method binds to anything: the module could be mixed
    // into the receiver.
    if owner_module.as_val().ty() == Some(ObjTy::MODULE) {
        return Ok(());
    }
    // CRuby's `rb_obj_is_kind_of(recv, owner)`: the owner is on the
    // superclass chain of the receiver's class. Walked in place —
    // `bind_call` asks this on every call, and sorbet-runtime's method
    // wrappers make that every call of a typed program.
    let kind_of = if let Some(m) = recv.is_class_or_module() {
        // A class's own class is its metaclass, which exists only once
        // asked for.
        let meta = globals.store.get_metaclass(m.id());
        meta.id() == owner || owner_module.is_ancestor_of(meta)
    } else {
        recv.is_kind_of(&globals.store, owner)
    };
    if kind_of {
        return Ok(());
    }
    if owner_module.is_singleton().is_some() {
        return Err(MonorubyErr::typeerr(
            "singleton method called for a different object",
        ));
    }
    Err(MonorubyErr::typeerr(format!(
        "bind argument must be an instance of {}",
        super::module::class_name_quoted(&globals.store, owner)
    )))
}

/// Render the CRuby-compatible `Method#inspect` / `UnboundMethod#inspect`
/// string (also used for `#to_s`, which CRuby aliases to `#inspect`).
///
/// Mirrors `method_inspect` in CRuby's `proc.c`:
/// `#<Method: RecvClass(DefiningModule)#name(sig) file:line>`, with the
/// `.`-separator / receiver-inspect forms for singleton methods. The
/// receiver and the classes are asked for their `inspect` (`rb_inspect`),
/// and only a class shown beside the receiver's is by its `to_s`.
fn method_inspect_value(
    vm: &mut Executor,
    globals: &mut Globals,
    label: &str,
    recv: Option<Value>,
    owner: ClassId,
    names: (IdentId, Option<IdentId>),
    func_id: FuncId,
    is_mm: bool,
) -> Result<Value> {
    use super::encoding::{InspectBuf, inspect_resenc, rb_inspect};
    let mut buf = InspectBuf::new(label);
    let store = &globals.store;
    let owner_mod = store[owner].get_module();
    // What is shown in front of the separator, and in parentheses.
    let (shown, beside, sharp) = match recv {
        // UnboundMethod: just the defining module.
        None => (owner_mod.as_val(), None, "#"),
        Some(recv) => {
            if let Some(v) = owner_mod.is_singleton() {
                // A genuine singleton method (`def obj.m` / `def Cls.m`).
                (recv, (recv.id() != v.id()).then_some(v), ".")
            } else {
                let recv_mod = store[recv.class()].get_module();
                let disp = match recv_mod.is_singleton() {
                    // Singleton class of a class/module keeps its
                    // `#<Class:Foo>` display; the singleton class of a
                    // plain object is unwrapped to the real class.
                    Some(att) if att.is_class_or_module().is_none() => recv_mod.get_real_class(),
                    // A module's singleton class exists from the start
                    // here and only on demand in CRuby: one nothing has
                    // asked for is not shown (`Module#to_s`).
                    Some(att)
                        if att.ty() == Some(ObjTy::MODULE)
                            && !store[recv_mod.id()].singleton_materialized() =>
                    {
                        recv_mod.get_real_class()
                    }
                    // The class shared by `extend`ed objects stands in for
                    // a plain object's singleton class.
                    None if recv_mod.is_extension() => recv_mod.get_real_class(),
                    _ => recv_mod,
                };
                // The defining module is named beside the receiver's
                // class when the method was found above it.
                let beside = owner != disp.id() && recv.is_kind_of(store, owner);
                (disp.as_val(), beside.then(|| owner_mod.as_val()), "#")
            }
        }
    };
    let shown = rb_inspect(vm, globals, shown)?;
    buf.append(&globals.store, shown.as_rstring_inner())?;
    if let Some(beside) = beside {
        buf.cat("(");
        if sharp == "." {
            let beside = rb_inspect(vm, globals, beside)?;
            buf.append(&globals.store, beside.as_rstring_inner())?;
        } else {
            let beside = vm.obj_as_string(globals, beside)?;
            let beside = beside.as_rstring_inner();
            // `QUOTE`: text in the result encoding stays as it is.
            // (`quote_unprintable` keeps only what is UTF-8.)
            if beside.encoding() == inspect_resenc(globals)
                && beside.is_valid_encoding()
                && !beside.as_bytes().iter().any(|b| b.is_ascii_control())
            {
                buf.append(&globals.store, beside)?;
            } else {
                let quoted = super::module::quote_unprintable(&globals.store, beside);
                buf.append_str(&globals.store, &quoted)?;
            }
        }
        buf.cat(")");
    }
    buf.cat(sharp);
    // CRuby's `name(original)` form: a method reached under another name
    // than its original definition (`alias_method`, or `define_method`
    // from a Method / UnboundMethod) shows both.
    let (name, original) = names;
    let store = &globals.store;
    buf.append(store, &super::symbol::symbol_string_inner(name))?;
    if let Some(original) = original {
        buf.cat("(");
        buf.append(store, &super::symbol::symbol_string_inner(original))?;
        buf.cat(")");
    }
    if is_mm {
        buf.cat("(*)");
    } else {
        buf.append_str(store, &super::proc::signature_string(store, func_id))?;
    }
    // CRuby's `method_inspect` appends `rb_iseq_path`, the very string
    // `#source_location` returns — so the rendering shows the path as
    // the script was reached, not its basename, and a method with no
    // location shows none (#1517).
    if !is_mm && let Some((source, line)) = source_line(store, func_id) {
        let path = crate::globals::source_path_value(source);
        buf.cat(" ");
        // A name in another encoding than the rest is shown as text, where
        // `rb_str_catf` converts it.
        if buf.append(store, path.as_rstring_inner()).is_err() {
            buf.append_str(store, &crate::globals::display_path(source))?;
        }
        buf.cat(&format!(":{line}"));
    }
    buf.cat(">");
    Ok(buf.into_value())
}

///
/// ### Method#inspect
///
/// - inspect -> String
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/inspect.html]
#[monoruby_builtin]
fn inspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    let store = &globals.store;
    let names = shown_names(
        method.method_missing_name(),
        method.lookup_name(store),
        method.original_name(store),
    );
    let owner = body_class(store, method);
    let recv = (!named_by_owner(store, self_val)).then(|| method.receiver());
    method_inspect_value(
        vm,
        globals,
        "#<Method: ",
        recv,
        owner,
        names,
        method.func_id(),
        method.method_missing_name().is_some(),
    )
}

/// The name a method is shown by, and its original one when that is
/// another.
fn shown_names(
    missing: Option<IdentId>,
    lookup: IdentId,
    original: IdentId,
) -> (IdentId, Option<IdentId>) {
    match missing {
        Some(name) => (name, None),
        None => (lookup, (lookup != original).then_some(original)),
    }
}

///
/// ### UnboundMethod#inspect
///
/// - inspect -> String
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/inspect.html]
#[monoruby_builtin]
fn uinspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    let store = &globals.store;
    let names = shown_names(
        method.method_missing_name(),
        method.lookup_name(store),
        method.original_name(store),
    );
    let owner = umethod_class(store, method);
    method_inspect_value(
        vm,
        globals,
        "#<UnboundMethod: ",
        None,
        owner,
        names,
        method.func_id(),
        method.method_missing_name().is_some(),
    )
}

///
/// ### Method#source_location
///
/// - source_location -> [String, Integer] | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/source_location.html]
#[monoruby_builtin]
fn source_location(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    if method.method_missing_name().is_some() {
        return Ok(Value::nil());
    }
    Ok(iseq_source_location(&globals.store, method.func_id()).unwrap_or_else(Value::nil))
}

/// `[path, line]` for a method's iseq, or `nil` for a method written in
/// Rust.
fn iseq_source_location(store: &Store, func_id: FuncId) -> Option<Value> {
    let (source, line) = source_line(store, func_id)?;
    Some(Value::array2(
        crate::globals::source_path_fstring(source),
        Value::integer(line),
    ))
}

/// The path, as text, and line of [`source_line`].
pub(crate) fn source_path_line(store: &Store, func_id: FuncId) -> Option<(String, i64)> {
    let (source, line) = source_line(store, func_id)?;
    Some((crate::globals::display_path(source).into_owned(), line))
}

/// The source and line a method reports, or `None` for one that has
/// none. Shared by `#source_location` and the trailing `file:line` of
/// `#inspect`, which CRuby takes from the same place — so the two can
/// never disagree (#1517).
///
/// The bootstrap `builtins/` tree renders as `<internal:NAME>`, like
/// CRuby's `Kernel.instance_method(:tap).source_location`
/// (`["<internal:kernel>", …]`). Everything else reports the path it
/// was loaded from, the vendored standard library and the gems in
/// monoruby's gem home (both under the install root) included, as
/// CRuby reports its own `lib/ruby/4.0.0/...`.
fn source_line(store: &Store, func_id: FuncId) -> Option<(&crate::ast::SourceInfoRef, i64)> {
    // An attribute method has no iseq; the `attr_*` call site it was
    // defined at stands in, as CRuby's does.
    let (sourceinfo, loc) = match store.resolve_iseq(func_id) {
        Some(iseq) => {
            let info = &store[iseq];
            (&info.sourceinfo, info.loc)
        }
        None => {
            let (sourceinfo, loc) = store[func_id].def_site()?;
            (sourceinfo, *loc)
        }
    };
    Some((sourceinfo, sourceinfo.get_line(&loc)))
}

///
/// ### UnboundMethod#source_location
///
/// - source_location -> [String, Integer] | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/source_location.html]
#[monoruby_builtin]
fn usource_location(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    if method.method_missing_name().is_some() {
        return Ok(Value::nil());
    }
    Ok(iseq_source_location(&globals.store, method.func_id()).unwrap_or_else(Value::nil))
}

///
/// ### Method#name
///
/// - name -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/name.html]
#[monoruby_builtin]
fn name(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    if let Some(target) = method.method_missing_name() {
        return Ok(Value::symbol(target));
    }
    Ok(Value::symbol(method.lookup_name(&globals.store)))
}

///
/// ### Method#receiver
///
/// - receiver -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/receiver.html]
#[monoruby_builtin]
fn receiver(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    Ok(method.receiver())
}

///
/// ### Method#owner
///
/// - owner -> Class | Module
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/owner.html]
#[monoruby_builtin]
fn owner(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    Ok(globals.store[method.owner()].get_module().get())
}

/// What `super_method` answers a method object of.
struct SuperEntry {
    func_id: FuncId,
    place: MethodPlace,
    /// The name `super` searched for. The super method is looked up by the
    /// name the method was defined under, and goes by that name: `super` in
    /// the body of an alias calls the original name's method, not the
    /// alias's.
    name: IdentId,
    original_name: IdentId,
}

/// Resolve the method `super` would dispatch to from the method
/// `cur_func_id`, found under `lookup_name` at `place` of `start_class`'s
/// ancestor chain, where *refinements* are active. `None` when there is no super (top of chain, or
/// the method was `undef`'d in a closer ancestor).
fn resolve_super_entry(
    store: &Store,
    start_class: ClassId,
    place: MethodPlace,
    lookup_name: IdentId,
    cur_func_id: FuncId,
    refinements: RefinementSetId,
) -> Option<SuperEntry> {
    if let Some((name, position)) =
        store.method_position_at(start_class, place, lookup_name, cur_func_id)
    {
        let (entry, place) = store.super_method_entry(start_class, position, name, refinements)?;
        return Some(SuperEntry {
            func_id: entry.func_id()?,
            place,
            name,
            original_name: entry.original_name(),
        });
    }
    // The method is not (or no longer) where it was found: bound to a
    // receiver without the module among its ancestors, a refinement's, or
    // redefined since.
    let func_name = store[cur_func_id].name()?;
    // A class something was prepended to keeps its methods at its origin
    // (an iclass of the same id further down the chain), which is where
    // method lookup finds them; its head is skipped, as `search_method`
    // skips it, or a method of the prepended module would find the class's
    // own as its super from the head, ahead of the module (#2515).
    let mut chain = vec![];
    let mut node = Some(store[start_class].get_module());
    while let Some(n) = node {
        if !n.has_origin() {
            chain.push(n.id());
        }
        node = n.superclass();
    }
    // Deepest node whose own entry resolves to *this* func (covers the
    // visibility-shadow / alias entries that share the same FuncId).
    let mut def_idx = None;
    for (i, &cid) in chain.iter().enumerate() {
        if let Some(e) = store.own_method_entry(cid, func_name)
            && e.func_id() == Some(cur_func_id)
        {
            def_idx = Some(i);
        }
    }
    let start = def_idx? + 1;
    for &cid in &chain[start..] {
        if let Some(e) = store.own_method_entry(cid, func_name) {
            match e.func_id() {
                // An `undef` marker in a closer ancestor severs super.
                None => return None,
                Some(fid) if fid != cur_func_id => {
                    return Some(SuperEntry {
                        func_id: fid,
                        place: MethodPlace {
                            owner: e.owner(),
                            nth: 0,
                        },
                        name: func_name,
                        original_name: e.original_name(),
                    });
                }
                // Same FuncId again (another shadow) — keep walking.
                _ => {}
            }
        }
    }
    None
}

///
/// ### Method#super_method
///
/// - super_method -> Method | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/super_method.html]
#[monoruby_builtin]
fn super_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    if method.method_missing_name().is_some() {
        return Ok(Value::nil());
    }
    let receiver = method.receiver();
    let store = &globals.store;
    let Some(entry) = resolve_super_entry(
        store,
        receiver.class(),
        method.place(),
        method.lookup_name(store),
        method.func_id(),
        vm.caller_refinements(globals),
    ) else {
        return Ok(Value::nil());
    };
    let mut res = Value::new_method_super(
        receiver,
        entry.func_id,
        entry.place.owner,
        entry.name,
        entry.original_name,
    );
    res.rvalue_mut().set_method_owner_nth(entry.place.nth);
    Ok(res)
}

///
/// ### Method#unbind
///
/// - unbind -> UnboundMethod
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/unbind.html]
#[monoruby_builtin]
fn unbind(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    if let Some(target) = method.method_missing_name() {
        return Ok(Value::new_unbound_method_missing_proxy(
            method.func_id(),
            target,
            method.owner(),
        ));
    }
    // Preserve lookup / original names across unbind so the resulting
    // UnboundMethod's #name / #original_name / #inspect are unchanged.
    let mut res = Value::new_unbound_method_named(
        method.func_id(),
        method.owner(),
        method.lookup_name(&globals.store),
        method.original_name(&globals.store),
        method.receiver().class(),
    );
    res.rvalue_mut().set_umethod_owner_nth(method.place().nth);
    Ok(res)
}

///
/// ### UnboundMethod#name
///
/// - name -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/name.html]
#[monoruby_builtin]
fn uname(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    if let Some(target) = method.method_missing_name() {
        return Ok(Value::symbol(target));
    }
    Ok(Value::symbol(method.lookup_name(&globals.store)))
}

///
/// ### UnboundMethod#owner
///
/// - owner -> Class | Module
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/owner.html]
#[monoruby_builtin]
fn uowner(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    Ok(globals.store[method.owner()].get_module().get())
}

///
/// ### UnboundMethod#super_method
///
/// - super_method -> UnboundMethod | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/super_method.html]
#[monoruby_builtin]
fn usuper_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    if method.method_missing_name().is_some() {
        return Ok(Value::nil());
    }
    // The search goes on from where the method sits among the ancestors
    // of the class it was taken from, not from its owner: a method of a
    // prepended or included module overrides the class's own (#2515).
    let klass = method.klass();
    let store = &globals.store;
    let Some(entry) = resolve_super_entry(
        store,
        klass,
        method.place(),
        method.lookup_name(store),
        method.func_id(),
        vm.caller_refinements(globals),
    ) else {
        return Ok(Value::nil());
    };
    let mut res = Value::new_unbound_method_named(
        entry.func_id,
        entry.place.owner,
        entry.name,
        entry.original_name,
        klass,
    );
    res.rvalue_mut().set_umethod_owner_nth(entry.place.nth);
    Ok(res)
}

///
/// ### Method#parameters
///
/// - parameters -> [[Symbol, Symbol], ...]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/parameters.html]
#[monoruby_builtin]
fn parameters(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    if method.method_missing_name().is_some() {
        let rest = Value::array1(Value::symbol(IdentId::get_id("rest")));
        return Ok(Value::array1(rest));
    }
    Ok(super::proc::build_parameters(
        globals,
        method.func_id(),
        true,
    ))
}

///
/// ### UnboundMethod#parameters
///
/// - parameters -> [[Symbol, Symbol], ...]
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/parameters.html]
#[monoruby_builtin]
fn uparameters(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    if method.method_missing_name().is_some() {
        let rest = Value::array1(Value::symbol(IdentId::get_id("rest")));
        return Ok(Value::array1(rest));
    }
    Ok(super::proc::build_parameters(
        globals,
        method.func_id(),
        true,
    ))
}

///
/// ### Method#original_name
///
/// - original_name -> Symbol
///
/// Returns the underlying function's stored name. Currently identical to
/// `Method#name` because monoruby's `MethodInner` does not yet record a
/// separate "lookup name" -- after `alias_method :b, :a`, both names
/// resolve to the same `FuncInfo` so `m.original_name == m.name`. The
/// method is here so that callers depending on its existence don't blow
/// up with NoMethodError; full alias-aware behavior is a follow-up.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/original_name.html]
#[monoruby_builtin]
fn original_name(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    if let Some(target) = method.method_missing_name() {
        return Ok(Value::symbol(target));
    }
    Ok(Value::symbol(method.original_name(&globals.store)))
}

///
/// ### UnboundMethod#original_name
///
/// - original_name -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/original_name.html]
#[monoruby_builtin]
fn uoriginal_name(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    if let Some(target) = method.method_missing_name() {
        return Ok(Value::symbol(target));
    }
    Ok(Value::symbol(method.original_name(&globals.store)))
}

///
/// ### Method#hash
///
/// - hash -> Integer
///
/// Order-of-magnitude consistent with `Method#==`/`#eql?`: two methods
/// that compare equal (same `func_id` and same receiver identity) hash
/// equal. Combines `func_id` and the receiver's object id with a non-
/// commutative mix.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/hash.html]
#[monoruby_builtin]
fn method_hash(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    let fid = definition_hash(globals, method.func_id()) as i64;
    let recv: i64 = method.receiver().id() as i64;
    let h = fid
        .wrapping_mul(0x100000001b3i64)
        .wrapping_add(recv.rotate_left(13));
    Ok(Value::from_hash_digest(h as u64))
}

///
/// ### UnboundMethod#hash
///
/// Of the body alone: `==` also asks where that was defined, which is
/// looked up in method tables that may change while the object is a key.
#[monoruby_builtin]
fn umethod_hash(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let fid = definition_hash(globals, lfp.self_val().as_umethod().func_id());
    Ok(Value::from_hash_digest(fid.wrapping_mul(0x100000001b3)))
}

///
/// ### UnboundMethod#bind_call
///
/// - bind_call(recv, *args, &block) -> object
///
/// Equivalent to `bind(recv).call(*args, &block)` but in one step
/// (matches CRuby's `rb_method_bind_call`). Avoids materialising an
/// intermediate Method object.
///
/// [https://docs.ruby-lang.org/ja/latest/method/UnboundMethod/i/bind_call.html]
#[monoruby_builtin]
fn bind_call(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    // The rest Array is this frame's own: the arguments are passed on as
    // a slice of it, not copied out (sorbet-runtime's wrappers make this
    // the hottest builtin of a typed program).
    let mut kw = forwarded_kw(kw_rest);
    let (receiver, args) = match rest.split_first() {
        Some((&receiver, args)) => (receiver, args),
        // Keywords alone are the receiver, a Hash, as for any method
        // that takes no keywords of its own.
        None => match kw.take() {
            Some(h) => (h.into(), &[][..]),
            None => {
                return Err(MonorubyErr::argumenterr(
                    "wrong number of arguments (given 0, expected 1+)",
                ));
            }
        },
    };
    let owner = method.owner();
    let func_id = method.func_id();
    check_bind_receiver(globals, owner, receiver)?;
    // Looked for among the ancestors anew, as `bind` does.
    let place = MethodPlace { owner, nth: 0 };
    let found = (method.lookup_name(&globals.store), place);
    vm.invoke_method_object_func(globals, func_id, found, receiver, args, lfp.block(), kw)
}

#[cfg(test)]
mod tests;
