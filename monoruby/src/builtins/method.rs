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
    globals.define_builtin(
        METHOD_CLASS,
        builtin("call", call, 0)
            .aliases(&["[]", "==="])
            .rest()
            .kw_rest()
            .inline(inline_gen2!(method_object_call)),
    );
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
    globals.define_builtin(METHOD_CLASS, builtin("==", method_eq, 1).aliases(&["eql?"]));

    globals.define_builtin_class_under_obj("UnboundMethod", UMETHOD_CLASS, ObjTy::METHOD);
    globals.store[UMETHOD_CLASS].clear_alloc_func();
    globals.define_builtin_func(UMETHOD_CLASS, "arity", uarity, 0);
    globals.define_builtin_func(UMETHOD_CLASS, "bind", bind, 1);
    // rest + kw_rest, like Method#call: keywords forward as keywords.
    globals.define_builtin(
        UMETHOD_CLASS,
        builtin("bind_call", bind_call, 0).rest().kw_rest(),
    );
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
    globals.define_builtin(
        UMETHOD_CLASS,
        builtin("==", umethod_eq, 1).aliases(&["eql?"]),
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
fn method_eq(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let other = lfp.arg(0);
    if self_val.class() != other.class() {
        return Ok(Value::bool(false));
    }
    let a = self_val.as_method();
    let b = other.as_method();
    if a.receiver() != b.receiver()
        || module_bound(&globals.store, self_val) != module_bound(&globals.store, other)
    {
        return Ok(Value::bool(false));
    }
    let eq = match (a.method_missing_name(), b.method_missing_name()) {
        (Some(an), Some(bn)) => an == bn,
        (None, None) => same_definition(&globals.store, a.func_id(), b.func_id()),
        _ => false,
    };
    Ok(Value::bool(eq))
}

/// CRuby's `rb_method_definition_eq`: the same body, or two builtin
/// methods over one function with one arity — `Integer#==` and
/// `Integer#===` are separate method entries (each labels its own
/// backtrace frame), and still equal as Method objects.
fn same_definition(store: &Store, a: FuncId, b: FuncId) -> bool {
    a == b
        || match (store[a].native_address(), store[b].native_address()) {
            (Some(x), Some(y)) => x == y && store[a].arity() == store[b].arity(),
            _ => false,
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
fn umethod_eq(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let other = lfp.arg(0);
    if self_val.class() != other.class() {
        return Ok(Value::bool(false));
    }
    let a = self_val.as_umethod();
    let b = other.as_umethod();
    if a.owner() != b.owner() {
        return Ok(Value::bool(false));
    }
    let eq = match (a.method_missing_name(), b.method_missing_name()) {
        (Some(an), Some(bn)) => an == bn,
        (None, None) => same_definition(&globals.store, a.func_id(), b.func_id()),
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
fn forwarded_kw(lfp: Lfp, slot: usize) -> Option<Hashmap> {
    lfp.try_arg(slot)
        .filter(|v| v.try_hash_ty().is_some_and(|h| !h.is_empty()))
        .map(Hashmap::new)
}

#[monoruby_builtin]
fn call(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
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
        args.extend(lfp.arg(0).as_array().iter().copied());
        return vm.invoke_method_inner(
            globals,
            IdentId::METHOD_MISSING,
            receiver,
            &args,
            lfp.block(),
            forwarded_kw(lfp, 1),
        );
    }

    let name = method.lookup_name(&globals.store);
    vm.invoke_func_named(
        globals,
        func_id,
        name,
        receiver,
        &lfp.arg(0).as_array(),
        lfp.block(),
        forwarded_kw(lfp, 1),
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
    if !callsite.is_simple() {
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
fn bind(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    let recv = lfp.arg(0);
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
    let owner = store[method.as_method().owner()].get_module().as_val();
    owner.ty() == Some(ObjTy::MODULE) && owner.class() != REFINEMENT_CLASS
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
        globals.store.get_class_name(owner)
    )))
}

fn source_loc_suffix(store: &Store, func_id: FuncId, is_mm: bool) -> String {
    if is_mm {
        return String::new();
    }
    // CRuby's `method_inspect` appends `rb_iseq_path`, the very string
    // `#source_location` returns — so the rendering shows the path as
    // the script was reached, not its basename, and a method with no
    // location shows none (#1517).
    match source_path_line(store, func_id) {
        Some((path, line)) => format!(" {path}:{line}"),
        None => String::new(),
    }
}

/// Render the CRuby-compatible `Method#inspect` / `UnboundMethod#inspect`
/// string (also used for `#to_s`, which CRuby aliases to `#inspect`).
///
/// Mirrors `method_inspect` in CRuby's `proc.c`:
/// `#<Method: RecvClass(DefiningModule)#name(sig) file:line>`, with the
/// `.`-separator / receiver-inspect forms for singleton methods.
fn method_inspect_str(
    store: &Store,
    label: &str,
    recv: Option<Value>,
    owner: ClassId,
    name: &str,
    func_id: FuncId,
    is_mm: bool,
) -> String {
    let (owner_part, sharp) = match recv {
        // UnboundMethod: just the defining module.
        None => (store.get_class_name(owner), "#"),
        Some(recv) => {
            let owner_mod = store[owner].get_module();
            if let Some(v) = owner_mod.is_singleton() {
                // A genuine singleton method (`def obj.m` / `def Cls.m`).
                if recv.id() == v.id() {
                    (v.inspect(store), ".")
                } else {
                    (
                        format!("{}({})", recv.inspect(store), v.inspect(store)),
                        ".",
                    )
                }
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
                let mut s = store.get_class_name(disp.id());
                // The defining module is named beside the receiver's
                // class when the method was found above it.
                if owner != disp.id() && recv.is_kind_of(store, owner) {
                    s = format!("{}({})", s, store.get_class_name(owner));
                }
                (s, "#")
            }
        }
    };
    let sig = if is_mm {
        "(*)".to_string()
    } else {
        super::proc::signature_string(store, func_id)
    };
    let loc = source_loc_suffix(store, func_id, is_mm);
    format!("#<{label}: {owner_part}{sharp}{name}{sig}{loc}>")
}

///
/// ### Method#inspect
///
/// - inspect -> String
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Method/i/inspect.html]
#[monoruby_builtin]
fn inspect(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    let store = &globals.store;
    let name = match method.method_missing_name() {
        Some(t) => t.to_string(),
        None => display_name(
            store,
            method.lookup_name(store),
            method.original_name(store),
        ),
    };
    let s = method_inspect_str(
        store,
        "Method",
        // A module's method bound by `UnboundMethod#bind` is named by
        // the module alone, as an UnboundMethod is.
        (!module_bound(store, self_val)).then(|| method.receiver()),
        method.owner(),
        &name,
        method.func_id(),
        method.method_missing_name().is_some(),
    );
    Ok(Value::string_sprintf(s))
}

/// CRuby's `#<Method: …#name(original)>` form: when a method was
/// reached under a different name than its original definition
/// (`alias_method` / `define_method` from a Method/UnboundMethod), the
/// original name is shown in parentheses; otherwise just the name.
fn display_name(_store: &Store, lookup: IdentId, original: IdentId) -> String {
    if lookup != original {
        format!("{lookup}({original})")
    } else {
        lookup.to_string()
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
fn uinspect(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    let store = &globals.store;
    let name = match method.method_missing_name() {
        Some(t) => t.to_string(),
        None => display_name(
            store,
            method.lookup_name(store),
            method.original_name(store),
        ),
    };
    let s = method_inspect_str(
        store,
        "UnboundMethod",
        None,
        method.owner(),
        &name,
        method.func_id(),
        method.method_missing_name().is_some(),
    );
    Ok(Value::string_sprintf(s))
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
    let (path, line) = source_path_line(store, func_id)?;
    Some(Value::array2(Value::string(path), Value::integer(line)))
}

/// The `(path, line)` a method reports, or `None` for one that has
/// none. Shared by `#source_location` and the trailing `file:line` of
/// `#inspect`, which CRuby takes from the same place — so the two can
/// never disagree (#1517).
pub(crate) fn source_path_line(store: &Store, func_id: FuncId) -> Option<(String, i64)> {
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
    // The bootstrap `builtins/` tree renders as `<internal:NAME>`, like
    // CRuby's `Kernel.instance_method(:tap).source_location`
    // (`["<internal:kernel>", …]`). Everything else reports the path it
    // was loaded from, the vendored standard library and the gems in
    // monoruby's gem home (both under the install root) included, as
    // CRuby reports its own `lib/ruby/4.0.0/...`.
    let path = crate::globals::display_path(sourceinfo).to_string();
    Some((path, sourceinfo.get_line(&loc) as i64))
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

/// Resolve the method `super` would dispatch to from a method with
/// `cur_func_id` (installed under `func_name`) on `start_class`'s
/// ancestor chain. Returns `(func_id, owner, original_name)` of the
/// super method, or `None` when there is no super (top of chain, or
/// the method was `undef`'d in a closer ancestor).
///
/// Walks the linear ancestor chain rather than trusting the Method's
/// `owner`: a `public :m` / `private :m` re-declaration or an
/// `alias_method` installs a shadow entry whose `owner` is the
/// re-declaring class, not the module that actually defines the body,
/// so matching on `owner` alone would mis-locate (or wrap around to)
/// the same method.
fn resolve_super_entry(
    store: &Store,
    start_class: ClassId,
    func_name: IdentId,
    cur_func_id: FuncId,
) -> Option<(FuncId, ClassId, IdentId)> {
    let mut chain = vec![];
    let mut node = Some(store[start_class].get_module());
    while let Some(n) = node {
        chain.push(n.id());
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
                    return Some((fid, e.owner(), e.original_name()));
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
    let receiver = method.receiver();
    let Some(name) = globals.store[method.func_id()].name() else {
        return Ok(Value::nil());
    };
    let lookup = method.lookup_name(&globals.store);
    match resolve_super_entry(&globals.store, receiver.class(), name, method.func_id()) {
        Some((func_id, owner, original)) => Ok(Value::new_method_named(
            receiver, func_id, owner, lookup, original,
        )),
        None => Ok(Value::nil()),
    }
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
    Ok(Value::new_unbound_method_named(
        method.func_id(),
        method.owner(),
        method.lookup_name(&globals.store),
        method.original_name(&globals.store),
    ))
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
    let owner = method.owner();
    let Some(name) = globals.store[method.func_id()].name() else {
        return Ok(Value::nil());
    };
    let lookup = method.lookup_name(&globals.store);
    match resolve_super_entry(&globals.store, owner, name, method.func_id()) {
        Some((func_id, sup_owner, original)) => Ok(Value::new_unbound_method_named(
            func_id, sup_owner, lookup, original,
        )),
        None => Ok(Value::nil()),
    }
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
fn method_hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_method();
    let fid: i64 = method.func_id().get() as i64;
    let recv: i64 = method.receiver().id() as i64;
    let h = fid
        .wrapping_mul(0x100000001b3i64)
        .wrapping_add(recv.rotate_left(13));
    Ok(Value::from_hash_digest(h as u64))
}

///
/// ### UnboundMethod#hash
///
/// Symmetric to `Method#hash`: same `func_id` + same `owner` -> same hash.
#[monoruby_builtin]
fn umethod_hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    let fid: i64 = method.func_id().get() as i64;
    let owner_id: i64 = method.owner().u32() as i64;
    let h = fid
        .wrapping_mul(0x100000001b3i64)
        .wrapping_add(owner_id.rotate_left(13));
    Ok(Value::from_hash_digest(h as u64))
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
fn bind_call(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let method = self_val.as_umethod();
    // The rest Array is this frame's own: the arguments are passed on as
    // a slice of it, not copied out (sorbet-runtime's wrappers make this
    // the hottest builtin of a typed program).
    let rest = lfp.arg(0).as_array();
    let mut kw = forwarded_kw(lfp, 1);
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
    let name = method.lookup_name(&globals.store);
    vm.invoke_func_named(globals, func_id, name, receiver, args, lfp.block(), kw)
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn method_inspect_signature_shapes() {
        // A method with bytecode renders its parameters by name; one
        // without is CRuby's C function, whose definition records an
        // argument *count*, so it renders `argc` anonymous required
        // parameters or a lone rest for the variadic `argc == -1`. A
        // `(...)` method is remembered as forwarding rather than shown
        // as the rest/kwrest/block it lowers to (#1494).
        run_test_once(
            r#"
              def fa(x, y = 1, *r, z, k:, k2: 2, **kw, &b); end
              def fb(...); end
              def fc; end
              class Fd; attr_accessor :x; end
              [
                method(:fa).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                method(:fb).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                method(:fc).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                1.method(:to_s).inspect,
                "".method(:sub).inspect,
                Integer.instance_method(:+).inspect,
                Fd.instance_method(:x).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                Fd.instance_method(:x=).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
              ]
            "#,
        );
    }

    #[test]
    fn call1() {
        run_test_with_prelude(
            r##"
        m = Foo.new.method(:foo) # => #<Method: Foo#foo>
        [
            m[1],       # => 1
            m.call(2),  # => 2
            (m === 3),  # => 3
        ]
        "##,
            r##"
        class Foo
            def foo(arg)
                arg
            end
        end
            "##,
        );
    }

    #[test]
    fn call2() {
        run_test_with_prelude(
            r##"
        m = Foo.new.method(:foo)
        m.call(42) do |x|
            x ** 2
        end
            "##,
            r##"
        class Foo
          def foo(arg)
            yield arg
          end
        end
        "##,
        );
    }

    #[test]
    fn call3() {
        run_test_with_prelude(
            r##"
        $res = []
        class C
        	def f
        		100
        	end
        end
        c = C.new
        m = c.method(:f)
        $res <<  m.call
        class C
        	def f
        		42
        	end
        end
        $res << m.call
        $res << c.method(:f).call
        $res
            "##,
            r##"
        "##,
        );
    }

    #[test]
    fn to_proc() {
        run_test_with_prelude(
            r##"
            m = Foo.new.method(:foo) # => #<Method: Foo#foo>
            pr = m.to_proc # => #<Proc:0x007f874d026008 (lambda)>
            pr.call(1, 2) # => "foo"
            "##,
            r##"
            class Foo
              def foo(x, y)
                "foo" + x.to_s + y.to_s
              end
            end
        "##,
        );
    }

    #[test]
    fn bind() {
        run_test_with_prelude(
            r##"
            # UnboundMethod `m' を生成
            m = Foo.instance_method(:foo) # => #<UnboundMethod: Foo#foo>
            # Foo のインスタンスをレシーバとする Method オブジェクトを生成
            m = m.bind(Foo.new)               # => #<Method: Foo#foo>
            # Method オブジェクトを呼び出す
            m.call(1, 2)                     # => "foo12"
            "##,
            r##"
            class Foo
              def foo(x, y)
                "foo" + x.to_s + y.to_s
              end
            end
        "##,
        );
    }

    #[test]
    fn source_location() {
        run_test(
            r##"
        def foo; end
        m = method(:foo)
        loc = m.source_location
        [loc[0].is_a?(String), loc[1].is_a?(Integer)]
        "##,
        );
        run_test(
            r##"
        def bar(x); x * 2; end
        m = method(:bar)
        loc = m.source_location
        [loc[0].is_a?(String), loc[1].is_a?(Integer)]
        "##,
        );
        // built-in methods (Rust-defined) return nil
        run_test(
            r##"
        m = method(:gets)
        m.source_location
        "##,
        );
    }

    #[test]
    fn attr_methods_carry_their_definition_site() {
        // CRuby records the `attr_*` call site on the method it
        // defines, so `#source_location` and `#inspect`'s trailing
        // `file:line` both answer it (#1517). The assertions are
        // relative to a `def` in the same snippet so they say nothing
        // about where the test source lives.
        run_test(
            r##"
            class F
              attr_accessor :x
              attr_reader :y
              attr_writer :z
              def m; end
            end
            rows = [:x, :x=, :y, :z=, :m].map do |n|
              um = F.instance_method(n)
              loc = um.source_location
              [loc[0] == F.instance_method(:m).source_location[0],
               loc[1] - F.instance_method(:m).source_location[1],
               um.inspect.end_with?(" #{loc[0]}:#{loc[1]}>")]
            end
            rows
            "##,
        );
        // The site is the `attr_*` call's own line, wherever it is
        // written — inside a helper method, a `class_eval` block, or a
        // `class_eval` string with its own file and line.
        run_test(
            r##"
            def make(k) = k.class_eval { attr_accessor :viahelper }
            A = Class.new
            make(A)
            B = Class.new
            B.class_eval "attr_accessor :fromstr", "given.rb", 7
            C = Class.new { attr_accessor :inblock }
            [A.instance_method(:viahelper).source_location[0] ==
               method(:make).source_location[0],
             A.instance_method(:viahelper).source_location[1] -
               method(:make).source_location[1],
             B.instance_method(:fromstr).source_location,
             C.instance_method(:inblock).source_location ==
               C.instance_method(:inblock=).source_location]
            "##,
        );
        // Struct and Data members are *not* given one: CRuby answers
        // nil for those, attribute-shaped though they are.
        run_test(
            r##"
            S = Struct.new(:a)
            D = Data.define(:b)
            [S.instance_method(:a).source_location,
             S.instance_method(:a=).source_location,
             D.instance_method(:b).source_location]
            "##,
        );
    }

    #[test]
    fn inspect_location_is_the_source_location() {
        // CRuby's `method_inspect` appends `rb_iseq_path` — the same
        // string `#source_location` returns — so the two can never
        // disagree, and a method with no location shows none (#1517).
        run_test(
            r##"
            class G
              def m; end
              define_method(:dm) { }
            end
            [:m, :dm].map do |n|
              um = G.instance_method(n)
              loc = um.source_location
              um.inspect.end_with?(" #{loc[0]}:#{loc[1]}>")
            end + [Integer.instance_method(:+).source_location,
                   Integer.instance_method(:+).inspect]
            "##,
        );
    }

    #[test]
    fn usource_location() {
        run_test(
            r##"
        class Foo
          def baz; end
        end
        um = Foo.instance_method(:baz)
        loc = um.source_location
        [loc[0].is_a?(String), loc[1].is_a?(Integer)]
        "##,
        );
        // built-in methods return nil
        run_test(
            r##"
        um = Integer.instance_method(:to_s)
        um.source_location
        "##,
        );
    }

    #[test]
    fn library_and_gem_source_location() {
        // A method of the standard library, and of a file under a
        // `.monoruby` directory (monoruby's gem home is
        // `~/.monoruby/gems/<api>`), reports the path it was loaded from,
        // as CRuby's do.
        run_test_once(
            r##"
            require "prettyprint"
            require "tmpdir"
            um = PrettyPrint.instance_method(:text)
            loc = um.source_location
            r = [loc[0].end_with?("/prettyprint.rb"), File.exist?(loc[0]),
                 loc[1].is_a?(Integer), um.inspect.end_with?(" #{loc[0]}:#{loc[1]}>")]
            Dir.mktmpdir do |dir|
              home = File.join(dir, ".monoruby", "gems")
              Dir.mkdir(File.join(dir, ".monoruby"))
              Dir.mkdir(home)
              path = File.join(home, "srcloc_gem.rb")
              File.write(path, "module SrclocGem\n  def self.bar; end\nend\n")
              require path
              r << (SrclocGem.method(:bar).source_location == [path, 2])
            end
            r
            "##,
        );
    }

    #[test]
    fn bind2() {
        run_test_with_prelude(
            r##"
            # UnboundMethod `m' を生成
            m = Foo.instance_method(:foo) # => #<UnboundMethod: Foo#foo>
            # Foo のインスタンスをレシーバとする Method オブジェクトを生成
            m = m.bind(Bar.new)               # => #<Method: Bar(Foo)#foo>
            m.call(1, 2)                     # => "foo12"
            "##,
            r##"
            module Foo
              def foo(x, y)
                "foo" + x.to_s + y.to_s
              end
            end
            class Bar
              include Foo
            end
        "##,
        );
    }

    #[test]
    fn method_inspect_format() {
        // Strip the trailing " file:line" (monoruby uses a short path,
        // CRuby an absolute one) and compare the structural prefix.
        run_test_with_prelude(
            r##"
            [
              MS::MySub.new.method(:bar),
              MS::A.new.method(:baz),
              MS::M.new.method(:zero),
              MS::M.new.method(:one_req),
              MS::M.new.method(:one_req_named),
              MS::M.new.method(:zero_with_block),
              MS::M.new.method(:one_opt),
              MS::M.new.method(:one_opt_named),
              MS::M.new.method(:zero_with_splat),
              MS::M.new.method(:zero_with_double_splat),
              MS::M.new.method(:mixed),
              MS::MySuper.instance_method(:bar),
              MS::A.instance_method(:baz),
              String.method(:include),
            ].map { |m| [m.inspect, m.to_s].map { |s| s.split(' ').first } }
            "##,
            r##"
            module MS
              module MyMod; def bar; :bar; end; end
              class MySuper; include MyMod; end
              class MySub < MySuper; end
              class A; def baz(a, b); end; end
              class M
                def zero; end
                def one_req(a); end
                def one_req_named(a:); end
                def zero_with_block(&blk); end
                def one_opt(a=nil); end
                def one_opt_named(a: nil); end
                def zero_with_splat(*a); end
                def zero_with_double_splat(**a); end
                def mixed(a, b=nil, *c, &blk); end
              end
            end
            "##,
        );
    }

    #[test]
    fn method_inspect_singleton() {
        run_test_with_prelude(
            r##"
            obj = Foo.new
            obj.singleton_class
            a = obj.method(:bar).inspect.split(' ').first
            obj2 = Foo.new
            def obj2.bar; end
            b = obj2.method(:bar).inspect.sub(/0x\h+/, '0xX').split(' ').first
            [a, b]
            "##,
            r##"
            module Mod; def bar; end; end
            class Foo; include Mod; end
            "##,
        );
    }

    #[test]
    fn name() {
        run_test(r##"method(:puts).name"##);
        run_test_with_prelude(
            r##"
            Foo.new.method(:bar).name
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn receiver() {
        run_test_with_prelude(
            r##"
            f = Foo.new
            f.method(:bar).receiver == f
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn owner() {
        run_test_with_prelude(
            r##"
            Foo.new.method(:bar).owner
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn unbind() {
        run_test_with_prelude(
            r##"
            m = Foo.new.method(:bar)
            um = m.unbind
            um.is_a?(UnboundMethod)
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn uname() {
        run_test_with_prelude(
            r##"
            Foo.instance_method(:bar).name
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn method_parameters() {
        run_test_with_prelude(
            r##"
            Foo.new.method(:bar).parameters
            "##,
            r##"
            class Foo
              def bar(x, y=1, *rest, &blk); end
            end
            "##,
        );
        run_test_with_prelude(
            r##"
            Foo.instance_method(:baz).parameters
            "##,
            r##"
            class Foo
              def baz(a, b); end
            end
            "##,
        );
    }

    #[test]
    fn uowner() {
        run_test_with_prelude(
            r##"
            Foo.instance_method(:bar).owner
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn method_eq_alias() {
        // Aliased methods share the same FuncId, so Method#== returns true.
        run_test_with_prelude(
            r##"
            f = Foo.new
            [f.method(:bar) == f.method(:baz),
             f.method(:bar).eql?(f.method(:baz)),
             f.method(:bar) == f.method(:other)]
            "##,
            r##"
            class Foo
              def bar; 1; end
              alias_method :baz, :bar
              def other; 2; end
            end
            "##,
        );
    }

    #[test]
    fn method_eq_different_receiver() {
        // Same method name on two instances → different receiver → not equal.
        run_test_with_prelude(
            r##"
            f1 = Foo.new
            f2 = Foo.new
            [f1.method(:bar) == f1.method(:bar),
             f1.method(:bar) == f2.method(:bar)]
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn method_eq_non_method() {
        // Comparing with a non-Method returns false, not an error.
        run_test_with_prelude(
            r##"
            Foo.new.method(:bar) == 42
            "##,
            r##"
            class Foo
              def bar; end
            end
            "##,
        );
    }

    #[test]
    fn umethod_eq_alias() {
        // UnboundMethod#== compares FuncId + owner.
        run_test_with_prelude(
            r##"
            [Foo.instance_method(:bar) == Foo.instance_method(:baz),
             Foo.instance_method(:bar).eql?(Foo.instance_method(:baz)),
             Foo.instance_method(:bar) == Foo.instance_method(:other)]
            "##,
            r##"
            class Foo
              def bar; 1; end
              alias_method :baz, :bar
              def other; 2; end
            end
            "##,
        );
    }

    #[test]
    fn method_hash_consistent_with_eq() {
        // Methods that compare equal must hash equal.
        run_test_with_prelude(
            r##"
            a = Foo.new.method(:bar)
            b = a # same Method object
            [a == b, a.hash == b.hash]
            "##,
            r##"
            class Foo
              def bar; 42; end
            end
            "##,
        );
    }

    #[test]
    fn umethod_hash_consistent_with_eq() {
        run_test_with_prelude(
            r##"
            a = Foo.instance_method(:bar)
            b = Foo.instance_method(:baz)
            c = Foo.instance_method(:other)
            [a == b, a.hash == b.hash, a == c]
            "##,
            r##"
            class Foo
              def bar; 1; end
              alias_method :baz, :bar
              def other; 2; end
            end
            "##,
        );
    }

    #[test]
    fn method_original_name() {
        // `original_name` is currently equivalent to `name` (alias-aware
        // tracking is a follow-up); here we just assert the method is
        // callable and returns the function's stored name as a Symbol.
        run_test(
            r##"
            class Foo
              def bar; 1; end
            end
            m = Foo.new.method(:bar)
            [m.original_name, m.original_name.is_a?(Symbol)]
            "##,
        );
    }

    #[test]
    fn native_method_parameters_and_arity() {
        // A native builtin reports as a C-implemented method does in
        // CRuby: `[[:req]] * n` / `n` for a fixed arity, `[[:rest]]` /
        // `-1` for anything variable — never the native's optional or
        // keyword slots (#1381). The `Symbol#to_proc` body keeps its
        // `(recv, *args)` shape, and a `Method#to_proc` proc reports its
        // method.
        run_tests(&[
            r##"[method(:send), method(:public_send), method(:__send__), method(:instance_exec), proc {}.method(:call), "".method(:sub), "".method(:gsub), "".method(:index), [].method(:push), [].method(:insert), {}.method(:fetch), "".method(:encode), 1.method(:round), $stdout.method(:puts), $stdout.method(:printf), 1.method(:to_s), Struct.method(:new), String.instance_method(:sub), 1.method(:+), [].method(:fill), Integer.instance_method(:times)].map { |m| [m.parameters, m.arity] }"##,
            r##"[:a.to_proc.parameters, :a.to_proc.arity, 1.method(:+).to_proc.parameters, 1.method(:+).to_proc.arity, "".method(:sub).to_proc.parameters, "".method(:sub).to_proc.arity, "".method(:sub).to_proc.lambda?]"##,
            r##"[1.method(:+).curry.arity, 1.method(:+).curry[2], "".method(:end_with?).curry(2)["x"]["ab"]]"##,
        ]);
    }

    #[test]
    fn method_arity_keyword_args() {
        // Keyword arguments participate in Method#arity exactly as
        // CRuby: a required keyword folds into one mandatory argument,
        // a purely-optional keyword set folds into one optional
        // argument (negative form). Compared against system CRuby.
        run_test(
            r##"
            def a; end
            def b(x); end
            def c(x:); end
            def d(x:, y:); end
            def e(x, y:); end
            def f(x, y:, &l); end
            def g(x, y, z:, w: 1, **k, &l); end
            def h(x: 1, y: 2); end
            def i(x: 1, y: 2, **k); end
            def j(x=1, y: 2); end
            def k(x=1, *y, z:, w: 2, **r, &l); end
            def l(p, q=1, *r, s:, t: 2, **u, &v); end
            %i[a b c d e f g h i j k l].map { |n| method(n).arity }
            "##,
        );
    }

    #[test]
    fn method_parameters_keyword_kinds() {
        // Required keywords report :keyreq, optional ones :key, and a
        // named **kwrest carries its name. (Keyword display ordering
        // for source-interleaved req/opt keywords still differs from
        // CRuby and is intentionally not asserted here.)
        run_test(
            r##"
            def m(a, b = 1, c:, d: 2, **rest, &blk); end
            method(:m).parameters
            "##,
        );
        run_test(
            r##"
            def only_req_kw(a:, b:); end
            method(:only_req_kw).parameters
            "##,
        );
        run_test(
            r##"
            def kwrest_named(**opts); end
            method(:kwrest_named).parameters
            "##,
        );
    }

    #[test]
    fn method_parameters_anonymous_and_nokey() {
        // Anonymous *, **, & report :*, :**, :&; `**nil` -> [[:nokey]];
        // `...` -> [[:rest,:*],[:keyrest,:**],[:block,:&]]. Native
        // rest stays [[:rest]] (no synthetic name).
        run_test_with_prelude(
            r##"
            o = Object.new
            def o.ab(&); end
            [
              C.new.method(:un_splat).parameters,
              C.new.method(:un_kwrest).parameters,
              C.new.method(:nokey).parameters,
              C.new.method(:fwd).parameters,
              C.instance_method(:fwd).parameters,
              C.new.method(:under).parameters,
              C.new.method(:named).parameters,
              o.method(:ab).parameters,
              "foo".method(:delete!).parameters,
              "foo".method(:+).parameters,
            ]
            "##,
            r##"
            class C
              def un_splat(*); end
              def un_kwrest(**); end
              def nokey(**nil); end
              def fwd(...); end
              def under(_, _, _ = 1, *_, _:, _: 2, **_, &_); end
              def named(a, *rest, k:, **kw, &blk); end
            end
            "##,
        );
    }

    #[test]
    fn umethod_arity_keyword_args() {
        run_test_with_prelude(
            r##"
            [Foo.instance_method(:a).arity,
             Foo.instance_method(:b).arity,
             Foo.instance_method(:c).arity,
             Foo.instance_method(:d).arity]
            "##,
            r##"
            class Foo
              def a(x:); end
              def b(x: 1); end
              def c(x, y:, **k); end
              def d(x = 1, *y, z:, **r); end
            end
            "##,
        );
    }

    #[test]
    fn respond_to_missing_method() {
        run_test_with_prelude(
            r##"
            obj = Foo.new
            m = obj.method(:dynamic)
            [
              m.call(1, 2),
              m[3],
              (m === 4),
              m.arity,
              m.parameters,
              m.name,
              m.receiver == obj,
              m.owner,
              m.source_location,
              m.call { |x| x * 10 },
            ]
            "##,
            r##"
            class Foo
              def respond_to_missing?(name, include_all)
                name == :dynamic
              end
              def method_missing(name, *args, &blk)
                if blk
                  blk.call(7)
                else
                  [name, args]
                end
              end
            end
            "##,
        );
    }

    #[test]
    fn respond_to_missing_eq() {
        run_test_with_prelude(
            r##"
            a = Foo.new
            b = Foo.new
            [
              a.method(:x) == a.method(:x),
              a.method(:x).eql?(a.method(:x)),
              a.method(:x) == a.method(:y),
              a.method(:x) == b.method(:x),
              a.method(:x) == 5,
            ]
            "##,
            r##"
            class Foo
              def respond_to_missing?(name, ia); true; end
              def method_missing(name, *a); name; end
            end
            "##,
        );
    }

    #[test]
    fn respond_to_missing_false_raises() {
        run_test_error(
            r##"
            class Foo
              def respond_to_missing?(name, ia); false; end
            end
            Foo.new.method(:nope)
            "##,
        );
        run_test_error(
            r##"
            class Bar; end
            Bar.new.method(:nope)
            "##,
        );
    }

    #[test]
    fn respond_to_missing_unbind() {
        run_test_with_prelude(
            r##"
            um = Foo.new.method(:dyn).unbind
            [
              um.is_a?(UnboundMethod),
              um.arity,
              um.name,
              um.parameters,
              um.source_location,
              um == Foo.new.method(:dyn).unbind,
              um == Foo.new.method(:other).unbind,
            ]
            "##,
            r##"
            class Foo
              def respond_to_missing?(name, ia); true; end
              def method_missing(name, *a); name; end
            end
            "##,
        );
    }

    #[test]
    fn respond_to_missing_respond_to() {
        run_test_with_prelude(
            r##"
            obj = Foo.new
            [obj.respond_to?(:dynamic), obj.respond_to?(:other)]
            "##,
            r##"
            class Foo
              def respond_to_missing?(name, ia)
                name == :dynamic
              end
            end
            "##,
        );
    }

    #[test]
    fn method_call_forwards_keywords() {
        // Method#call / #[] / #=== and UnboundMethod#bind_call forward
        // caller keywords AS keywords (not a trailing positional Hash),
        // while a literal Hash stays positional.
        run_test_with_prelude(
            r#"
            f = Foo.new
            [
              f.method(:kw).call(a: 1),
              f.method(:kw)[a: 2, b: 3],
              f.method(:kwrest).call(x: 9),
              f.method(:mix).call(5, k: 3),
              f.method(:plain).call({h: 1}),
              Foo.instance_method(:kwrest).bind_call(f, a: 1),
              f.method(:kwrest).call(**{}),
            ]
            "#,
            r#"
            class Foo
              def kw(a:, b: 2) = [a, b]
              def kwrest(**kw) = kw
              def mix(x, k: 9) = [x, k]
              def plain(h) = h
            end
            "#,
        );
    }

    #[test]
    fn umethod_bind_call_basic() {
        run_test(
            r##"
            class Foo
              def hello(x); "hi #{x}"; end
            end
            m = Foo.instance_method(:hello)
            m.bind_call(Foo.new, "world")
            "##,
        );
        // Forwarding a block.
        run_test(
            r##"
            class Foo
              def with_block; yield 7; end
            end
            Foo.instance_method(:with_block).bind_call(Foo.new) { |n| n * 2 }
            "##,
        );
        // bind_call with no receiver argument is an ArgumentError.
        run_test_error(
            r##"
            class Foo
              def x; end
            end
            Foo.instance_method(:x).bind_call
            "##,
        );
    }

    #[test]
    fn umethod_bind_call_receivers() {
        // Which receivers a method may be bound to: an instance of the
        // owner or of a subclass (the superclass chain, walked without
        // building the ancestor list), anything for a module's method,
        // a class object for a singleton method of an ancestor.
        run_test_once(
            r##"
            module BcMix; def mixed(a = 0) = [:mixed, self.class, a]; end
            module BcPre; def base(*a, **k, &b) = [:pre, super]; end
            class BcBase
              def base(*a, **k, &b) = [:base, self.class, a, k, b&.call]
              def self.klass_m(x) = [:klass_m, self, x]
            end
            class BcSub < BcBase; end
            class BcLeaf < BcSub; include BcMix; end
            class BcOther; end
            class BcPrepended < BcBase; prepend BcPre; end
            m = BcBase.instance_method(:base)
            err = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
            r = []
            r << m.bind_call(BcBase.new) << m.bind_call(BcSub.new, 1) << m.bind_call(BcLeaf.new, 1, 2, k: 3) { :blk }
            r << m.bind_call(BcPrepended.new, 4)
            r << BcPrepended.instance_method(:base).bind_call(BcPrepended.new, 5)
            r << err.() { BcPrepended.instance_method(:base).bind_call(BcBase.new) }
            r << err.() { m.bind_call(BcOther.new) } << err.() { m.bind_call(nil) } << err.() { m.bind_call(BcBase) }
            r << err.() { BcSub.instance_method(:base).bind_call(BcOther.new) }
            r << err.() { BcLeaf.instance_method(:mixed).bind_call(BcBase.new, 9) }
            r << BcMix.instance_method(:mixed).bind_call(BcOther.new, 7) << BcMix.instance_method(:mixed).bind_call(3)
            r << Kernel.instance_method(:frozen?).bind_call(BasicObject.new)
            r << Object.instance_method(:to_s).bind_call(BcLeaf.new).sub(/0x\h+/, "XX")
            r << Kernel.instance_method(:to_s).bind_call(BasicObject.new).sub(/0x\h+/, "XX")
            r << err.() { m.bind(BcOther.new) } << m.bind(BcLeaf.new).call(8)
            anon = Class.new { def anon_m = 1 }
            r << err.() { anon.instance_method(:anon_m).bind_call(1) }.then { |c, msg| [c, msg.sub(/0x\h+/, "XX")] }
            km = BcBase.method(:klass_m).unbind
            r << km.bind_call(BcBase, 1) << km.bind_call(BcSub, 2) << km.bind_call(BcLeaf, 3)
            r << err.() { km.bind(BcOther) } << km.bind(BcSub).call(9)
            r << err.() { km.bind_call(BcOther, 4) } << err.() { km.bind_call(BcBase.new, 5) } << err.() { km.bind_call(Class, 6) }
            o = BcBase.new
            def o.single = :single
            sm = o.method(:single).unbind
            r << sm.bind_call(o) << err.() { sm.bind_call(BcBase.new) }
            r << Integer.instance_method(:+).bind_call(1, 2) << err.() { Integer.instance_method(:+).bind_call(1.5, 2) }
            r << Comparable.instance_method(:clamp).bind_call(5, 1, 3)
            r << err.() { m.bind_call } << err.() { m.bind_call(k: 1) }
            r
            "##,
        );
        // The same receivers from a warmed-up loop: the argument slice
        // handed on is the call's own rest Array each time.
        run_test(
            r##"
            class BcLoop; def add(a, b = 10, *r, k: 0) = a + b + r.sum + k; end
            class BcLoopSub < BcLoop; end
            m = BcLoop.instance_method(:add)
            o = BcLoopSub.new
            [m.bind_call(o, 1), m.bind_call(o, 1, 2), m.bind_call(o, 1, 2, 3, 4), m.bind_call(o, 1, k: 5), m.bind_call(o, *[1, 2, 3], k: 6)]
            "##,
        );
    }

    #[test]
    fn method_compose() {
        run_test_with_prelude(
            r##"
            c = C.new
            up = proc { |s| s.upcase }
            dbl = D.new
            [
              (c.method(:succ) << up).call('Ruby'),
              (c.method(:succ) >> up).call('Ruby'),
              (c.method(:inc) << dbl).call(3),
              (c.method(:inc) >> dbl).call(3),
              (c.method(:pow_2) << proc { |x| x + x }).lambda?,
              (c.method(:pow_2) >> proc { |x| x + x }).lambda?,
              (c.method(:inc) << proc { |n, m| n * m }).call(2, 3),
            ]
            "##,
            r##"
            class C
              def succ(s); s.succ; end
              def pow_2(x); x * x; end
              def inc(x); x + 1; end
            end
            class D
              def call(n); n * 2; end
            end
            "##,
        );
        run_test_error(
            r##"
            class C; def succ(s); s.succ; end; end
            C.new.method(:succ) << Object.new
            "##,
        );
    }

    #[test]
    fn method_curry() {
        run_test(
            r##"
            class C; def foo(a, b, cc); [a, b, cc]; end; end
            cu = C.new.method(:foo).curry
            [cu.is_a?(Proc), cu.call(1).call(2, 3)]
            "##,
        );
        run_test_error(
            r##"
            class C; def zero; end; end
            C.new.method(:zero).curry(1)
            "##,
        );
        run_test_error(
            r##"
            class C; def one(a); end; end
            C.new.method(:one).curry(0)
            "##,
        );
    }

    #[test]
    fn method_super_method() {
        run_test_with_prelude(
            r##"
            obj = C.new
            obj.extend OverrideAgain
            m = obj.method(:overridden)
            [
              m.super_method.owner.to_s,
              m.super_method.receiver.equal?(obj),
              m.super_method.name,
              m.super_method.super_method.owner.to_s,
              m.super_method.super_method.super_method.owner.to_s,
              Object.new.method(:method).super_method,
              C.instance_method(:overridden).super_method.owner.to_s,
            ]
            "##,
            r##"
            module B; def overridden; "B"; end; end
            module BetweenBAndC; include B; def overridden; "x" + super; end; end
            class C; include BetweenBAndC; def overridden; "C" + super; end; end
            module OverrideAgain; def overridden; "O" + super; end; end
            "##,
        );
    }

    #[test]
    fn method_to_proc_surface() {
        // arity / parameters reflect the *method*, not the shared body.
        run_test_with_prelude(
            r##"
            m = C.new.method(:f)
            g = C.new.method(:g)
            [
              m.to_proc.arity,
              g.to_proc.arity,
              m.to_proc.parameters,
              m.to_proc.lambda?,
              m.to_proc.call(10, 20),
            ]
            "##,
            r##"
            class C
              def f(a, b); a + b; end
              def g(*rest); rest; end
            end
            "##,
        );
        // source_location of a Method#to_proc proc is the method's,
        // shaped [String, Integer] on the def line.
        run_test_with_prelude(
            r##"
            sl = C.new.method(:f).to_proc.source_location
            ms = C.instance_method(:f).source_location
            [sl.is_a?(Array), sl.size == 2, sl[0].is_a?(String),
             sl[1].is_a?(Integer), sl[1] == ms[1]]
            "##,
            r##"
            class C
              def f(a, b); a + b; end
            end
            "##,
        );
        // binding's receiver is the *method's* receiver.
        run_test_with_prelude(
            r##"
            obj = C.new
            pr = obj.method(:f).to_proc
            pr.binding.receiver.equal?(obj)
            "##,
            r##"
            class C
              def f; self; end
            end
            "##,
        );
        // A block passed to the to_proc proc is forwarded to the method.
        run_test_with_prelude(
            r##"
            C.new.method(:each_twice).to_proc.call(3) { |n| n }
            "##,
            r##"
            class C
              def each_twice(n); r = []; 2.times { r << (yield n) }; r; end
            end
            "##,
        );
        // lambda-from-method semantics: instance_exec does NOT rebind
        // the receiver seen by the method body.
        run_test_with_prelude(
            r##"
            pr = A.new.method(:who).to_proc
            "a string".instance_exec(&pr)
            "##,
            r##"
            class A
              def who; self.class.name; end
            end
            "##,
        );
    }

    #[test]
    fn method_to_proc_method_missing() {
        // A method_missing-backed Method#to_proc: arity is -1 and
        // calling it dispatches through (a possibly redefined)
        // method_missing.
        run_test_with_prelude(
            r##"
            d = D.new
            pr = d.method(:anything).to_proc
            [pr.arity, pr.call(1, 2)]
            "##,
            r##"
            class D
              def respond_to_missing?(name, priv = false); true; end
              def method_missing(name, *args); [name, args]; end
            end
            "##,
        );
    }

    #[test]
    fn method_name_and_original_name() {
        // Plain lookup: name == original_name == the looked-up name.
        run_test_with_prelude(
            r##"
            m = C.new.method(:f)
            [m.name, m.original_name]
            "##,
            r##"
            class C; def f; 1; end; end
            "##,
        );
        // alias: name is the alias, original_name is the definition.
        run_test_once(
            r##"
            class C; def f; 1; end; alias g f; end
            m = C.new.method(:g)
            [m.name, m.original_name]
            "##,
        );
        // define_method from an UnboundMethod propagates the original
        // definition name behind the new installed name.
        run_test_once(
            r##"
            class C
              define_method(:my_is_a?, Kernel.instance_method(:is_a?))
            end
            m = C.new.method(:my_is_a?)
            [m.name, m.original_name, m.call(C)]
            "##,
        );
        // define_method from a bound Method likewise (owner-compatible
        // target: Sub < Base).
        run_test_once(
            r##"
            class Base; def real(x); x * 3; end; end
            class Sub < Base; define_method(:wrapped, Base.new.method(:real)); end
            m = Sub.new.method(:wrapped)
            [m.name, m.original_name, m.call(4)]
            "##,
        );
        // define_method from an owner-unrelated bound Method is a
        // TypeError (matching CRuby's bind-argument check).
        run_test_error(
            r##"
            class Src; def real(x); x * 3; end; end
            class Dst; define_method(:wrapped, Src.new.method(:real)); end
            "##,
        );
        // singleton_method name tracking.
        run_test_once(
            r##"
            obj = Object.new
            def obj.solo; 42; end
            m = obj.singleton_method(:solo)
            [m.name, m.original_name, m.call]
            "##,
        );
        // (public_)instance_method name / original_name through alias.
        run_test_once(
            r##"
            class C; def f; 1; end; alias g f; end
            um  = C.instance_method(:g)
            pum = C.public_instance_method(:g)
            [um.name, um.original_name, pum.name, pum.original_name]
            "##,
        );
    }

    #[test]
    fn define_method_from_proc_source_location() {
        // resolve_iseq sees through the proc-based define_method
        // wrapper so source_location is the block's [String, Integer].
        run_test_once(
            r##"
            class C; define_method(:dm) { |x| x + 1 }; end
            sl = C.instance_method(:dm).source_location
            ps = C.new.method(:dm).to_proc.source_location
            [sl.is_a?(Array), sl.size == 2, sl[0].is_a?(String),
             sl[1].is_a?(Integer), ps[1] == sl[1],
             C.new.method(:dm).call(9)]
            "##,
        );
    }

    #[test]
    fn module_method_bound_super_fallback() {
        // A module's UnboundMethod bound (via bind_call / bind) to an
        // object whose class does not include the module: `super`
        // resolves against the receiver's own class hierarchy.
        run_test_once(
            r##"
            module Mod
              def foo_super; "Mod-" + super; end
            end
            class Parent
              def foo_super; "Parent"; end
            end
            um = Mod.instance_method(:foo_super)
            a = um.bind_call(Parent.new)
            b = um.bind(Parent.new).call
            [a, b]
            "##,
        );
    }
}
