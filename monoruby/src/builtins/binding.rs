use super::*;

//
// Binding class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Binding", BINDING_CLASS, ObjTy::BINDING);
    globals.store[BINDING_CLASS].clear_alloc_func();
    kernel::define_own_clone_and_dup(globals, BINDING_CLASS);
    globals.define_builtin_func(BINDING_CLASS, "local_variables", local_variables, 0);
    globals.define_builtin_func(BINDING_CLASS, "source_location", source_location, 0);
    globals.define_builtin_func(BINDING_CLASS, "receiver", receiver, 0);
    globals.define_builtin(
        BINDING_CLASS,
        builtin_sig("local_variable_defined?", LOCAL_VARIABLE_DEFINED_SIG),
    );
    globals.define_builtin(
        BINDING_CLASS,
        builtin_sig("local_variable_get", LOCAL_VARIABLE_GET_SIG),
    );
    globals.define_builtin_func(BINDING_CLASS, "implicit_parameters", implicit_parameters, 0);
    globals.define_builtin(
        BINDING_CLASS,
        builtin_sig(
            "implicit_parameter_defined?",
            IMPLICIT_PARAMETER_DEFINED_SIG,
        ),
    );
    globals.define_builtin(
        BINDING_CLASS,
        builtin_sig("implicit_parameter_get", IMPLICIT_PARAMETER_GET_SIG),
    );
    globals.define_builtin(
        BINDING_CLASS,
        builtin_sig("local_variable_set", LOCAL_VARIABLE_SET_SIG).effect(Effect::EVAL),
    );
    globals.define_builtin(
        BINDING_CLASS,
        builtin_sig("eval", EVAL_SIG).effect(Effect::EVAL),
    );
}

///
/// ### Binding#receiver
///
/// - receiver -> Object
///
/// Returns the receiver (`self`) of the frame the binding captured.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/receiver.html]
#[monoruby_builtin]
fn receiver(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(lfp.self_val().as_binding_inner().self_val())
}

#[monoruby_builtin]
fn source_location(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let binding = self_val.as_binding_inner();
    let fid = binding.outer_fid();
    // The Binding of a Proc is at the first line of the Proc's block,
    // which need not be a line of the frame the block was made a Proc
    // in: `def m(&b) = b.binding` (#3333).
    if let Some(iseq) = binding.body.and_then(|body| globals.store[body].is_iseq()) {
        let iseq = &globals.store[iseq];
        let file_name = crate::globals::source_path_fstring(&iseq.sourceinfo);
        let line = Value::integer(iseq.sourceinfo.get_line(&iseq.loc) as i64);
        return Ok(Value::array2(file_name, line));
    }
    if let Some(pc) = binding.pc {
        if let Some(iseq) = globals.store[fid].is_iseq() {
            let iseq_info = &globals.store[iseq];
            let top_pc = iseq_info.get_top_pc();
            if pc.as_ptr() as usize >= top_pc.as_ptr() as usize {
                let bc_index = pc - top_pc;
                if bc_index.to_usize() < iseq_info.sourcemap.len() {
                    let loc = iseq_info.sourcemap[bc_index.to_usize()];
                    let file_name = crate::globals::source_path_fstring(&iseq_info.sourceinfo);
                    let line = Value::integer(iseq_info.sourceinfo.get_line(&loc) as i64);
                    return Ok(Value::array2(file_name, line));
                }
            }
        }
    }
    // A Binding that was not made at a call site says where the scope it
    // was made over is, whatever it has evaluated since: the binding of
    // a `Method#to_proc` proc at its method, and `TOPLEVEL_BINDING`,
    // which CRuby makes before there is a script, at `<main>`, line 0.
    if binding.pc.is_none() {
        if !globals.store.is_method_binding_scope(fid) {
            let main = crate::value::rvalue::fstring::fstr(b"<main>", crate::value::Encoding::UsAscii);
            return Ok(Value::array2(main, Value::integer(0)));
        }
        let iseq = globals.store.iseq(fid);
        let file_name = crate::globals::source_path_fstring(&iseq.sourceinfo);
        let line = Value::integer(iseq.sourceinfo.get_line(&iseq.loc) as i64);
        return Ok(Value::array2(file_name, line));
    }
    // pc is not within outer_fid's ISeq (e.g. block captured as &param).
    // Fall back to the outer_lfp's ISeq start position.
    let fid = if let Some(fid) = binding.func_id() {
        fid
    } else {
        binding.outer_fid()
    };
    let iseq = globals.store.iseq(fid);
    let file_name = crate::globals::source_path_fstring(&iseq.sourceinfo);
    let line = Value::integer(iseq.sourceinfo.get_line(&iseq.loc) as i64);
    Ok(Value::array2(file_name, line))
}

///
/// ### Binding#eval
///
/// - eval(expr, fname = "(eval)", lineno = 1) -> object
///
/// Evaluates `expr` in the binding's lexical context. Equivalent to
/// `Kernel#eval(expr, self)` but without the binding-typecheck (and
/// with the call-site location as the default `fname`, matching
/// CRuby).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/eval.html]
#[monoruby_builtin]
fn eval(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    let src_encoding = crate::builtins::eval_src_encoding(arg0);
    let expr = crate::builtins::eval_source_bytes(vm, globals, arg0)?;
    let cfp = vm.cfp();
    let caller_cfp = cfp.prev().unwrap();
    let fname = if let Some(f) = arg1 {
        crate::builtins::eval_file_name(vm, globals, f)?
    } else {
        crate::builtins::default_eval_file_name(globals, caller_cfp, pc)
    };
    let lineno: i64 = if let Some(l) = arg2 {
        l.num2long(vm, globals)?
    } else {
        1
    };
    // The receiver IS the binding — wrap it through `Binding::try_new`
    // so the rest of the path is identical to `Kernel#eval`'s
    // binding-form. The cast can't fail; `Module#define_builtin_func`
    // guarantees `lfp.self_val()` matches `BINDING_CLASS`.
    let binding = Binding::try_new(lfp.self_val()).expect("self is Binding");
    let script = super::tracepoint::eval_script(globals, arg0, &expr);
    let compiled = globals.compile_script_binding(expr, fname, binding, lineno, src_encoding);
    vm.flush_compile_warnings_with(globals, compiled)?;
    if let Some(script) = script {
        super::tracepoint::script_compiled(vm, globals, script, binding.func_id())?;
    }
    vm.invoke_binding(globals, binding.binding().unwrap())
}

#[monoruby_builtin]
fn local_variables(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let binding = self_val.as_binding_inner();
    let fid = if let Some(fid) = binding.func_id() {
        fid
    } else {
        binding.outer_fid()
    };
    let v = globals.store.local_variables(globals.store[fid].as_iseq());
    Ok(Value::array_from_vec(v))
}

///
/// ### Binding#local_variable_defined?
///
/// - local_variable_defined?(symbol) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/local_variable_defined=3f.html]
#[monoruby_builtin]
fn local_variable_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let name = match check_local_id(vm, globals, self_val, arg0)? {
        LocalName::Id(name) => name,
        // No Symbol of that name exists, so no local has it.
        LocalName::Unknown(_) => return Ok(Value::bool(false)),
    };
    if let Some(err) = numbered_param_error(name, self_val) {
        return Err(err);
    }
    let inner = self_val.as_binding_inner();
    if name.get_name() == "it" && it_is_implicit_param(globals, inner) {
        return Ok(Value::bool(false));
    }
    Ok(Value::bool(
        lookup_local_in_binding(globals, inner, name).is_some(),
    ))
}

///
/// ### Binding#local_variable_get
///
/// - local_variable_get(symbol) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/local_variable_get.html]
#[monoruby_builtin]
fn local_variable_get(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let name = match check_local_id(vm, globals, self_val, arg0)? {
        LocalName::Id(name) => name,
        // No Symbol of that name exists, so no local has it: the
        // NameError is about the String.
        LocalName::Unknown(name) => {
            let shown = self_val.to_s(&globals.store);
            let inner = name.as_rstring_inner();
            let (bytes, enc) = (inner.as_bytes().to_vec(), inner.encoding());
            return Err(crate::builtins::kernel::name_error_reflection_bytes(
                globals,
                "local variable '",
                &bytes,
                enc,
                &format!("' is not defined for {shown}"),
                name,
                self_val,
            ));
        }
    };
    if let Some(err) = numbered_param_error(name, self_val) {
        return Err(err);
    }
    let inner = self_val.as_binding_inner();
    // The implicit `it` parameter is not a local variable — report it as
    // undefined rather than returning the parameter's value.
    let it_implicit = name.get_name() == "it" && it_is_implicit_param(globals, inner);
    if !it_implicit
        && let Some((host, slot)) = lookup_local_in_binding(globals, inner, name)
    {
        let v = host.register(slot);
        // A `&block` parameter's slot is empty (`None`) until the parameter
        // is assigned: the value is the frame's block then.
        if v.is_none()
            && let Some(iseq_id) = globals.store[host.func_id()].is_iseq()
            && globals.store[iseq_id].block_param_slot() == Some(slot)
        {
            return vm.block_param_proc(globals, host, pc);
        }
        return Ok(v.unwrap_or_default());
    }
    Err(MonorubyErr::nameerr_showing(
        format_args!("local variable '"),
        name,
        format_args!("' is not defined for {}", self_val.to_s(&globals.store)),
        Some(self_val),
    ))
}

///
/// ### Binding#local_variable_set
///
/// - local_variable_set(symbol, obj) -> obj
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/local_variable_set.html]
#[monoruby_builtin]
fn local_variable_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let name = match check_local_id(vm, globals, self_val, arg0)? {
        LocalName::Id(name) => name,
        // `rb_intern_str`: the new local's name.
        LocalName::Unknown(name) => {
            crate::builtins::string::intern_name_string(&globals.store, name.as_rstring_inner())?
        }
    };
    if let Some(err) = numbered_param_error(name, self_val) {
        return Err(err);
    }
    let inner = self_val.as_binding_inner();
    // Assigning `:it` when `it` is the implicit block parameter does not
    // touch the parameter (it is not a real local); match CRuby by leaving
    // it unchanged and returning the value.
    if name.get_name() == "it" && it_is_implicit_param(globals, inner) {
        return Ok(val);
    }
    if let Some((mut host, slot)) = lookup_local_in_binding(globals, inner, name) {
        // SAFETY: `slot` came from this iseq's `locals` table, so it is
        // a valid register slot for `host`.
        unsafe { host.set_register(slot, Some(val)) };
        return Ok(val);
    }
    // Not yet bound — introduce the local in the binding's eval scope by
    // compiling a stub `<name> = nil`, then write the actual value.
    let binding = Binding::try_new(self_val).expect("self is Binding");
    // The stub is source in the name's own encoding, so a name that is
    // not UTF-8 (EUC-JP, BINARY) is read back as the same bytes.
    let (mut stub, src_enc) = name.with_ident_name(|ident, enc| {
        let enc = enc.filter(|_| !ident.is_utf8());
        (ident.as_bytes().to_vec(), enc.map(|e| e.name().to_string()))
    });
    stub.extend_from_slice(b" = nil");
    globals.compile_script_binding(stub, "(local_variable_set)", binding, 1, src_enc)?;
    vm.invoke_binding(globals, binding.binding().unwrap())?;
    let inner = self_val.as_binding_inner();
    let (mut host, slot) = lookup_local_in_binding(globals, inner, name)
        .expect("stub eval registered the new local");
    // SAFETY: see above.
    unsafe { host.set_register(slot, Some(val)) };
    Ok(val)
}

///
/// ### Binding#implicit_parameters
///
/// - implicit_parameters -> [Symbol]
///
/// The implicit block parameters of the scope this binding captured:
/// `[:it]`, `[:_1, .., :_N]` up to the highest numbered parameter that
/// scope references, or `[]`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/implicit_parameters.html]
#[monoruby_builtin]
fn implicit_parameters(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let names = implicit_params_of(globals, self_val.as_binding_inner());
    Ok(Value::array_from_iter(names.into_iter().map(Value::symbol)))
}

///
/// ### Binding#implicit_parameter_defined?
///
/// - implicit_parameter_defined?(symbol) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/implicit_parameter_defined=3f.html]
#[monoruby_builtin]
fn implicit_parameter_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let name = arg_to_implicit_name(arg, vm, globals)?;
    if !is_implicit_param_name(name) {
        return Err(MonorubyErr::nameerr_showing(
            format_args!("'"),
            name,
            format_args!("' is not an implicit parameter"),
            Some(lfp.self_val()),
        ));
    }
    let self_val = lfp.self_val();
    let defined = implicit_params_of(globals, self_val.as_binding_inner()).contains(&name);
    Ok(Value::bool(defined))
}

///
/// ### Binding#implicit_parameter_get
///
/// - implicit_parameter_get(symbol) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Binding/i/implicit_parameter_get.html]
#[monoruby_builtin]
fn implicit_parameter_get(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let name = arg_to_implicit_name(arg, vm, globals)?;
    if !is_implicit_param_name(name) {
        return Err(MonorubyErr::nameerr_showing(
            format_args!("'"),
            name,
            format_args!("' is not an implicit parameter"),
            Some(lfp.self_val()),
        ));
    }
    let self_val = lfp.self_val();
    let inner = self_val.as_binding_inner();
    if implicit_params_of(globals, inner).contains(&name) {
        // An implicit parameter occupies an ordinary local slot of the
        // scope that declares it, so the plain lookup finds it — and the
        // membership test above is what keeps a parent scope's parameter
        // (which the same lookup would walk out to) from answering here.
        if let Some((host, slot)) = lookup_local_in_binding(globals, inner, name) {
            return Ok(host.register(slot).unwrap_or_default());
        }
    }
    Err(MonorubyErr::nameerr_showing(
        format_args!("implicit parameter '"),
        name,
        format_args!("' is not defined for {}", self_val.to_s(&globals.store)),
        Some(self_val),
    ))
}

/// The implicit block parameters of the scope `inner` was captured in.
///
/// Nothing is walked: a parent scope's implicit parameters are not this
/// scope's, and neither are a nested block's. The answer is a static
/// property of the block — the parameters exist for the whole scope even
/// if the reference that created them comes later in it.
fn implicit_params_of(globals: &Globals, inner: &BindingInner) -> Vec<IdentId> {
    let Some(iseq_id) = globals.store[inner.outer_fid()].is_iseq() else {
        return vec![];
    };
    let params = &globals.store[iseq_id].args;
    if params.it_param() {
        return vec![IdentId::get_id("it")];
    }
    // Numbered parameters are synthesized as ordinary leading parameters
    // named `_1`.., and `_1`.. is reserved syntax, so a parameter can
    // only carry such a name by being one.
    let mut out = vec![];
    for i in 1..=9u32 {
        let name = IdentId::get_id(&format!("_{i}"));
        if params.args_names.get(i as usize - 1) != Some(&Some(name)) {
            break;
        }
        out.push(name);
    }
    out
}

/// `it` and `_1`..`_9` are the only names an implicit parameter can have;
/// anything else is a NameError rather than a plain `false`.
fn is_implicit_param_name(name: IdentId) -> bool {
    let s = name.get_name();
    if s == "it" {
        return true;
    }
    let b = s.as_bytes();
    b.len() == 2 && b[0] == b'_' && (b'1'..=b'9').contains(&b[1])
}

/// Coerce an `implicit_parameter_defined?` argument to an interned name.
/// A Symbol, a String, or anything with `#to_str`; everything else is a
/// TypeError naming the offending object.
fn arg_to_implicit_name(arg: Value, vm: &mut Executor, globals: &mut Globals) -> Result<IdentId> {
    if let Some(sym) = arg.try_symbol() {
        return Ok(sym);
    }
    if let Some(s) = arg.check_string_type(vm, globals)? {
        let s = s.expect_string(&globals.store)?;
        return Ok(IdentId::get_id(&s));
    }
    Err(MonorubyErr::typeerr(format!(
        "{} is not a symbol nor a string",
        arg.inspect(&globals.store)
    )))
}

/// A `local_variable_*` name as [`check_local_id`] reads it.
enum LocalName {
    /// The name's Symbol.
    Id(IdentId),
    /// A local name no Symbol exists for — so no local has it — as the
    /// String given (or what `to_str` answered).
    Unknown(Value),
}

/// CRuby's `check_local_id`: the name argument of `local_variable_get`
/// / `_set` / `_defined?`, through `rb_check_id` — a Symbol; a String,
/// or what `to_str` answers, which is refused when its bytes are broken
/// (`EncodingError: invalid symbol in encoding …`) and looked up without
/// interning; and a TypeError naming anything else. A name that is no
/// local variable name is the NameError `wrong local variable name
/// '…' for <binding>`, about the Symbol when one exists and the String
/// otherwise, the name's bytes kept as they are in the message.
fn check_local_id(
    vm: &mut Executor,
    globals: &mut Globals,
    bind: Value,
    arg: Value,
) -> Result<LocalName> {
    let (id, string) = if let Some(sym) = arg.try_symbol() {
        (Some(sym), None)
    } else {
        let s = if arg.is_rstring().is_some() {
            arg
        } else {
            match arg.check_string_type(vm, globals)? {
                Some(s) => s,
                None => {
                    return Err(MonorubyErr::typeerr(format!(
                        "{} is not a symbol nor a string",
                        arg.inspect(&globals.store)
                    )));
                }
            }
        };
        let inner = s.as_rstring_inner();
        crate::builtins::string::check_symbol_bytes(&globals.store, inner, true)?;
        (crate::builtins::string::existing_name_id(inner), Some(s))
    };
    let (bytes, enc, shown) = match (id, string) {
        (Some(id), _) => {
            let name = crate::builtins::symbol::symbol_string_inner(id);
            (name.as_bytes().to_vec(), name.encoding(), Value::symbol(id))
        }
        (None, Some(s)) => {
            let inner = s.as_rstring_inner();
            (inner.as_bytes().to_vec(), inner.encoding(), s)
        }
        (None, None) => unreachable!(),
    };
    if !is_local_name_bytes(&bytes, enc) {
        let after = format!("' for {}", bind.to_s(&globals.store));
        return Err(crate::builtins::kernel::name_error_reflection_bytes(
            globals,
            "wrong local variable name '",
            &bytes,
            enc,
            &after,
            shown,
            bind,
        ));
    }
    Ok(match id {
        Some(id) => LocalName::Id(id),
        // `_1`..`_9` always exist as Symbols in CRuby: the reserved
        // numbered parameters are refused by name.
        None if bytes.len() == 2 && bytes[0] == b'_' && (b'1'..=b'9').contains(&bytes[1]) => {
            // SAFETY: two ASCII bytes.
            LocalName::Id(IdentId::get_id(unsafe {
                std::str::from_utf8_unchecked(&bytes)
            }))
        }
        None => LocalName::Unknown(shown),
    })
}

/// `rb_is_local_name`: a lowercase ASCII letter, `_` or a character
/// that is not ASCII and does not start a constant name, then letters,
/// digits, `_` and characters that are not ASCII. Nothing in an
/// encoding that is not ASCII-compatible is one.
fn is_local_name_bytes(bytes: &[u8], enc: crate::value::Encoding) -> bool {
    if !enc.is_ascii_compatible() || enc.is_cruby_dummy() {
        return false;
    }
    let Some(&first) = bytes.first() else {
        return false;
    };
    let first_ok = if first.is_ascii() {
        first.is_ascii_lowercase() || first == b'_'
    } else {
        !crate::builtins::module::is_const_start(bytes, enc)
    };
    first_ok && crate::builtins::module::ident_chars_from(bytes, enc, 0)
}

/// Whether `it` resolves to the implicit block parameter (Ruby 3.4) in this
/// binding's scope — as opposed to a real `it = ...` local. The implicit
/// parameter is not a reportable/settable local variable, so
/// `Binding#local_variable_*` treat it as absent. Walks to the iseq that
/// hosts `it` and reports whether that iseq takes the implicit parameter.
fn it_is_implicit_param(globals: &Globals, inner: &BindingInner) -> bool {
    let it = IdentId::get_id("it");
    let mut lfp = match inner.binding() {
        Some(l) => l,
        None => inner.outer_lfp(),
    };
    loop {
        let fid = lfp.func_id();
        if let Some(iseq_id) = globals.store[fid].is_iseq() {
            let iseq = &globals.store[iseq_id];
            if iseq.locals.get(&it).is_some() {
                return iseq.args.it_param();
            }
        }
        match lfp.outer() {
            Some(outer) => lfp = outer,
            None => return false,
        }
    }
}

/// `_1`..`_9` are reserved numbered block parameters, never reportable as
/// local variables. `Binding#local_variable_get` / `_set` / `_defined?`
/// raise a specific NameError for them regardless of whether the block
/// actually uses numbered parameters (matching CRuby). `_0` and `_10`+ are
/// ordinary names.
fn numbered_param_error(name: IdentId, bind: Value) -> Option<MonorubyErr> {
    let s = name.get_name();
    let b = s.as_bytes();
    if b.len() == 2 && b[0] == b'_' && (b'1'..=b'9').contains(&b[1]) {
        Some(MonorubyErr::nameerr_showing(
            format_args!("numbered parameter '"),
            name,
            format_args!("' is not a local variable"),
            Some(bind),
        ))
    } else {
        None
    }
}

/// Walk the lfp chain captured by the binding looking for `name` in
/// each iseq's `locals` table. Returns the lfp that hosts the slot and
/// the slot index, or `None` if the name is not bound anywhere along
/// the chain.
fn lookup_local_in_binding(
    globals: &Globals,
    inner: &BindingInner,
    name: IdentId,
) -> Option<(Lfp, SlotId)> {
    let mut lfp = match inner.binding() {
        Some(l) => l,
        None => inner.outer_lfp(),
    };
    loop {
        let fid = lfp.func_id();
        if let Some(iseq_id) = globals.store[fid].is_iseq() {
            let iseq = &globals.store[iseq_id];
            if let Some(bc_local) = iseq.locals.get(&name) {
                return Some((lfp, SlotId(1 + bc_local.0)));
            }
        }
        match lfp.outer() {
            Some(outer) => lfp = outer,
            None => return None,
        }
    }
}

#[cfg(test)]
mod tests;
