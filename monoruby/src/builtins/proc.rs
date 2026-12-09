use super::*;

//
// Proc class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Proc", PROC_CLASS, ObjTy::PROC);
    // `rest` so that `SubclassOfProc.new(*args) { }` forwards the
    // positional args to the subclass's `#initialize`.
    let proc_meta = globals.store.get_metaclass(PROC_CLASS).id();
    globals.define_builtin_funcs_with_effect(
        proc_meta,
        "new",
        &[],
        new,
        0,
        0,
        true,
        Effect::CAPTURE,
    );
    globals.store[PROC_CLASS].clear_alloc_func();
    let call_fid = globals.define_builtin_funcs_with_kw(
        PROC_CLASS,
        "call",
        &["[]", "yield", "==="],
        call,
        0,
        crate::executor::frame::VARIADIC_CAP,
        true,
        &[],
        true,
    );
    globals.store[call_fid].set_native_variadic();
    globals.define_builtin_func(PROC_CLASS, "binding", binding_, 0);
    globals.define_builtin_func(PROC_CLASS, "source_location", source_location, 0);
    globals.define_builtin_func(PROC_CLASS, "to_s", to_s, 0);
    globals.define_builtin_alias(PROC_CLASS, "inspect", "to_s");
    globals.define_builtin_func(PROC_CLASS, "lambda?", lambda_, 0);
    globals.define_builtin_func(PROC_CLASS, "arity", proc_arity, 0);
    // Private: `Enumerable#map` builds a block for `#each` and has to
    // make it answer for the user block it stands in for (#1556).
    globals.define_private_builtin_func(PROC_CLASS, "__set_arity", proc_set_arity, 1);
    globals.define_builtin_func(PROC_CLASS, "to_proc", to_proc, 0);
    // `==` / `eql?` compare the underlying block; `eql?` is registered as
    // an alias so they share the same FuncId (ruby/spec requires
    // `instance_method(:eql?) == instance_method(:==)`).
    globals.define_builtin_funcs(PROC_CLASS, "==", &["eql?"], proc_eq, 1);
    globals.define_builtin_func(PROC_CLASS, "hash", proc_hash, 0);
    globals.define_builtin_func_with_kw(
        PROC_CLASS,
        "parameters",
        parameters,
        0,
        0,
        false,
        &["lambda"],
        false,
    );
    // `ruby2_keywords` is a marker method used by CRuby to tag a proc/method
    // so that its rest args can pass a trailing keyword hash through to
    // another method. monoruby does not distinguish keyword args from a
    // trailing hash at the runtime level in a way that needs this marker,
    // so it's a safe no-op that returns the receiver.
    globals.define_builtin_func(PROC_CLASS, "ruby2_keywords", ruby2_keywords, 0);
    globals.define_builtin_func_with(PROC_CLASS, "curry", curry, 0, 1, false);
}

/// Build a curry proc: a Proc backed by the shared native
/// [`PROC_CURRY_BODY_FUNCID`] body, carrying its state — `[orig,
/// collected, arity, lambda?]` — on the proc's `outer_lfp` self.
pub(crate) fn make_curry_proc(
    globals: &Globals,
    orig: Value,
    collected: Value,
    arity: i64,
    is_lambda: bool,
    pc: BytecodePtr,
) -> Value {
    let state = Value::array_from_vec(vec![
        orig,
        collected,
        Value::integer(arity),
        Value::bool(is_lambda),
    ]);
    let frame = Lfp::heap_frame(state, globals[PROC_CURRY_BODY_FUNCID].meta());
    Proc::from_outer(frame, PROC_CURRY_BODY_FUNCID, pc).into()
}

/// Whether `proc` reports `lambda? == true` (the curry procs inherit
/// this from the proc they were built from). A curry proc reads its own
/// stored flag; otherwise it is derived from the body's block-style.
pub(super) fn proc_is_lambda(globals: &Globals, proc: &Proc) -> bool {
    if proc.func_id() == PROC_CURRY_BODY_FUNCID {
        return proc.self_val().as_array()[3].as_bool();
    }
    // The block `Enumerator#with_index` / `#with_object` hand to the
    // source is a C function block in CRuby (`rb_block_call`), which is
    // not a lambda; a native body reads as one here (#2037).
    if matches!(
        proc.func_id(),
        WITH_INDEX_ADAPTER_FUNCID | WITH_OBJECT_ADAPTER_FUNCID
    ) {
        return false;
    }
    !globals[proc.func_id()].is_block_style()
}

/// `Proc#arity`-equivalent for the curry-time default (mirrors
/// `proc_arity`): a `Method#to_proc` proc reports the bound method's
/// arity, everything else the func's arity.
pub(super) fn proc_arity_value(globals: &Globals, proc: &Proc) -> i64 {
    // An internal block built to stand in for a user block reports the
    // user block's arity (#1556).
    if let Some(arity) = proc.arity_override() {
        return arity;
    }
    if proc.func_id() == METHOD_TO_PROC_BODY_FUNCID
        && let Some(m) = proc.self_val().is_method()
    {
        if m.method_missing_name().is_some() {
            return -1;
        }
        return globals[m.func_id()].arity();
    }
    globals[proc.func_id()].arity()
}

///
/// ### Proc#==
/// ### Proc#eql?
///
/// - self == other -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/=3d=3d.html]
///
/// Two procs are equal when they are the same object, or when one is a
/// `dup`/`clone` of the other. CRuby compares the underlying block —
/// iseq, captured environment, lambda flag and class — all of which a
/// shallow copy shares. Independently-created procs differ in their
/// `FuncId` (a distinct block literal) or in their captured frame, so
/// they compare unequal even with identical bodies and enclosing scope.
#[monoruby_builtin]
fn proc_eq(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let other = lfp.arg(0);
    if self_val.id() == other.id() {
        return Ok(Value::bool(true));
    }
    let Some(rhs) = other.is_proc() else {
        return Ok(Value::bool(false));
    };
    let lhs = Proc::new(self_val);
    // lambda-ness is a property of the FuncId, so equal FuncIds already
    // imply an equal lambda flag; the class check separates Proc from its
    // subclasses.
    let eq = self_val.class() == other.class()
        && lhs.func_id() == rhs.func_id()
        && lhs.outer_lfp() == rhs.outer_lfp()
        && lhs.self_val().id() == rhs.self_val().id()
        && lhs.source() == rhs.source();
    Ok(Value::bool(eq))
}

///
/// ### Proc#hash
///
/// - hash -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/hash.html]
///
/// Hashes on a subset of the equality components (`FuncId`, captured
/// `self` and the outer frame) so that `==`-equal procs are guaranteed to
/// hash equal.
#[monoruby_builtin]
fn proc_hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    let outer = proc.outer_lfp().map_or(0, |lfp| lfp.as_ptr() as u64);
    let h = (proc.func_id().get() as u64)
        .wrapping_mul(31)
        .wrapping_add(proc.self_val().id())
        .wrapping_mul(31)
        .wrapping_add(outer);
    Ok(Value::from_hash_digest(h))
}

///
/// ### Proc#curry
///
/// - curry -> Proc
/// - curry(arity) -> Proc
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/curry.html]
#[monoruby_builtin]
fn curry(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let proc = Proc::new(self_val);
    let is_lambda = proc_is_lambda(globals, &proc);
    let arity_given = lfp.try_arg(0).filter(|v| !v.is_nil());
    let mut arity = match arity_given {
        Some(v) => v.coerce_to_int_i64(vm, globals)?,
        None => proc_arity_value(globals, &proc),
    };
    if arity < 0 {
        arity = -arity - 1;
    }
    // A lambda only accepts an arity its own signature can satisfy.
    if is_lambda && globals.store.resolve_iseq(proc.func_id()).is_some() {
        let params = globals[proc.func_id()].params();
        let req = (params.req_num() + params.post_num()) as i64;
        let has_rest = params.is_rest().is_some() && !params.rest_is_implicit();
        let max = if has_rest {
            i64::MAX
        } else {
            req + params.opt_num() as i64
        };
        if arity < req || arity > max {
            return Err(MonorubyErr::wrong_number_of_arg_range(
                arity as usize,
                req as usize..=max as usize,
            ));
        }
    }
    if arity <= 0 {
        return Ok(self_val);
    }
    Ok(make_curry_proc(
        globals,
        self_val,
        Value::array_empty(),
        arity,
        is_lambda,
        pc,
    ))
}

/// Shared body of curry procs (see [`PROC_CURRY_BODY_FUNCID`]). Appends
/// the call arguments to the collected ones; once enough are gathered
/// it calls the original proc, otherwise it returns a further-curried
/// proc that captures the accumulated arguments.
#[monoruby_builtin]
pub(crate) fn proc_curry_body(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let state = lfp
        .outer()
        .expect("proc_curry_body called without outer_lfp")
        .self_val();
    let st = state.as_array();
    let orig = st[0];
    let collected = st[1].as_array();
    let arity = st[2].try_fixnum().unwrap();
    let is_lambda = st[3].as_bool();
    let mut new_args: Vec<Value> = collected.iter().copied().collect();
    new_args.extend(lfp.arg(0).as_array().iter().copied());
    if (new_args.len() as i64) >= arity {
        let call = IdentId::get_id("call");
        let bh = lfp.block();
        vm.invoke_method_inner(globals, call, orig, &new_args, bh, None)
    } else {
        Ok(make_curry_proc(
            globals,
            orig,
            Value::array_from_vec(new_args),
            arity,
            is_lambda,
            pc,
        ))
    }
}

/// `Proc#ruby2_keywords` — mark the proc's underlying function so its
/// `*rest` packs passed keywords as a ruby2_keywords-flagged trailing
/// hash. The flag lives on the shared function, so it applies across
/// `dup` (CRuby behavior). Incompatible signatures (no `*rest`,
/// keywords, `**kw`, or post-rest params) get CRuby's single combined
/// "Skipping set of ruby2_keywords flag for proc (...)" warning.
#[monoruby_builtin]
fn ruby2_keywords(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let fid = self_.as_proc_inner().func_id();
    let info = &globals.store[fid];
    if info.no_keyword() && info.is_rest() && info.post_num() == 0 {
        globals.store[fid].set_ruby2_keywords();
    } else {
        crate::value::emit_verbose_warning(
            vm,
            globals,
            "Skipping set of ruby2_keywords flag for proc (proc accepts keywords or post arguments or proc does not accept argument splat)",
        )?;
    }
    Ok(self_)
}

///
/// ### Proc.new
///
/// - new { ... } -> Proc
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/s/new.html]
#[monoruby_builtin]
fn new(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::create_proc_no_block());
    };
    let p = vm.generate_proc(globals, bh, pc)?;
    let class_id = lfp.self_val().as_class_id();
    if class_id == PROC_CLASS {
        return Ok(p.into());
    }
    // A subclass of Proc: re-tag the freshly built proc with the
    // subclass and run its `#initialize(*args)` (CRuby binds the block
    // before `initialize`, so a custom `initialize` need not `super`).
    let mut obj: Value = p.into();
    obj.change_class_fresh(class_id);
    let args: Vec<Value> = lfp.arg(0).as_array().iter().copied().collect();
    let temp = vm.temp_len();
    vm.temp_push(obj);
    vm.invoke_method_inner(globals, IdentId::INITIALIZE, obj, &args, None, None)?;
    vm.temp_clear(temp);
    Ok(obj)
}

///
/// ### Proc#call
///
/// - self[*arg] -> ()
/// - call(*arg) -> ()
/// - self === *arg -> ()
/// - yield(*arg) -> ()
///
/// TODO: we must support [] with >2 args.
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/=3d=3d=3d.html]
#[monoruby_builtin]
fn call(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    // `Proc#call` is declared with keyword-rest, so trailing keyword
    // arguments land in the kw-rest slot (after the variadic positional
    // slots, `Lfp::variadic_kw`). Forward them to the block invoker
    // so the *block's own* signature decides whether they bind to
    // keyword parameters or fold into a trailing positional Hash
    // (matches CRuby; previously these were dropped).
    let kw = match lfp.variadic_kw() {
        Some(v)
            if v.ty() == Some(ObjTy::HASH) && !Hashmap::new(v).inner().is_empty() =>
        {
            Some(Hashmap::new(v))
        }
        _ => None,
    };
    // Fast path for Symbol#to_proc procs: dispatch directly so that the
    // block passed to Proc#call is forwarded to the invoked method. The
    // regular invoke_proc/block_invoker path currently drops block handlers.
    if proc.func_id() == SYMBOL_TO_PROC_BODY_FUNCID {
        let outer = proc
            .outer_lfp()
            .expect("symbol-to-proc proc without an outer frame");
        let symbol_id = outer
            .self_val()
            .try_symbol()
            .expect("symbol-to-proc outer self is not a Symbol");
        let args = lfp.variadic_args();
        let bh = lfp.block();
        let Some((recv, rest)) = args.split_first() else {
            // Keywords alone are the receiver: `:to_s.to_proc.call(k: 1)`
            // is `{k: 1}.to_s` in CRuby, the body having no keyword
            // parameters to bind them to.
            if let Some(kw) = kw {
                return vm.dispatch_symbol_proc(
                    globals,
                    symbol_id,
                    outer,
                    kw.as_val(),
                    &[],
                    bh,
                    None,
                );
            }
            return Err(MonorubyErr::argumenterr("no receiver given"));
        };
        // Same dispatch as a yield to this proc, the arguments still
        // rooted by this frame's slots.
        return vm.dispatch_symbol_proc(globals, symbol_id, outer, *recv, rest, bh, kw);
    }
    let bh = lfp.block();
    let args = lfp.variadic_args();
    vm.invoke_proc_with_block(globals, &proc, &args, bh, kw)
}

///
/// ### Proc#source_location
///
/// - source_location -> [String, Integer] | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/source_location.html]
#[monoruby_builtin]
fn source_location(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    // A Method#to_proc proc reports the method's source location.
    let func_id = if proc.func_id() == METHOD_TO_PROC_BODY_FUNCID
        && let Some(m) = proc.self_val().is_method()
    {
        m.func_id()
    } else {
        proc.func_id()
    };
    if let Some(iseq) = globals.store.resolve_iseq(func_id) {
        let iseq_info = &globals.store[iseq];
        // Absolute path, consistent with Method#source_location.
        let file_name = crate::globals::source_path_value(&iseq_info.sourceinfo);
        let line = Value::integer(iseq_info.sourceinfo.get_line(&iseq_info.loc) as i64);
        Ok(Value::array2(file_name, line))
    } else {
        Ok(Value::nil())
    }
}

///
/// ### Proc#to_s, Proc#inspect
///
/// - to_s -> String
/// - inspect -> String
///
/// Returns `#<Proc:0xADDR FILE:LINE>` (plus ` (lambda)` for a lambda).
/// The result has BINARY (ASCII-8BIT) encoding, matching CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/to_s.html]
#[monoruby_builtin]
fn to_s(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let proc = Proc::new(self_);
    let func_id = proc.func_id();
    let is_lambda = !globals[func_id].is_block_style();
    let mut s = format!("#<Proc:0x{:016x}", self_.id());
    if func_id == SYMBOL_TO_PROC_BODY_FUNCID {
        // `:foo.to_proc` renders as `#<Proc:0x..(&:foo) (lambda)>`. The
        // proc a `&:foo` written under refinements becomes is a C lambda
        // in CRuby (`rb_func_lambda_new`), which names nothing.
        if let Some(sym) = proc.self_val().try_symbol()
            && proc
                .outer_lfp()
                .is_none_or(|outer| globals.refined_symbol_proc_set(outer).is_none())
        {
            s.push_str(&format!("(&:{})", sym));
        }
    } else if func_id == METHOD_TO_PROC_BODY_FUNCID {
        // A `Method#to_proc` proc has no block of its own to locate
        // (`rb_block_to_s` writes nothing for it), although its
        // `source_location` is the method's.
    } else if let Some(iseq) = globals.store.resolve_iseq(func_id) {
        let info = &globals.store[iseq];
        s.push_str(&format!(
            " {}:{}",
            info.sourceinfo.file_name(),
            info.sourceinfo.get_line(&info.loc)
        ));
    }
    if is_lambda {
        s.push_str(" (lambda)");
    }
    s.push('>');
    Ok(Value::string_from_inner(
        crate::value::rvalue::RStringInner::from_encoding(
            s.as_bytes(),
            crate::value::Encoding::Ascii8,
        ),
    ))
}

///
/// ### Proc#binding
///
/// - binding -> Binding
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/binding.html]
#[monoruby_builtin]
fn binding_(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    // Curry and symbol procs have no Ruby-level binding (CRuby raises
    // ArgumentError for both — they are C-level procs there). The symbol
    // one matters beyond compatibility: its frame is shared by every
    // `:sym.to_proc`, so a Binding onto it would hand out a handle to
    // state the next `to_proc` returns as well.
    if proc.func_id() == PROC_CURRY_BODY_FUNCID
        || proc.func_id() == SYMBOL_TO_PROC_BODY_FUNCID
    {
        return Err(MonorubyErr::argumenterr("Can't create Binding from C level Proc"));
    }
    // For a Method#to_proc proc, the outer self is the Method object;
    // its binding's receiver must be the *method's* receiver (CRuby).
    if proc.func_id() == METHOD_TO_PROC_BODY_FUNCID
        && let Some(m) = proc.self_val().is_method()
    {
        let frame = Lfp::heap_frame(m.receiver(), globals[m.func_id()].meta());
        return Ok(Binding::from_outer(frame, proc.source()).as_val());
    }
    let outer_lfp = proc.outer_lfp();
    let pc = proc.source();
    let mut binding = Binding::from_outer(outer_lfp.unwrap(), pc);
    binding.cref = proc.cref();
    Ok(binding.as_val())
}

/// ### Proc#lambda?
#[monoruby_builtin]
fn lambda_(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    Ok(Value::bool(proc_is_lambda(globals, &proc)))
}

/// ### Proc#parameters
///
/// - parameters -> [[Symbol, Symbol], ...]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/parameters.html]
#[monoruby_builtin]
fn parameters(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `lambda:` keyword (slot 0, after positional max of 0) overrides
    // whether required positionals are tagged `:req` (lambda) or
    // `:opt` (block). Absent — or explicitly `nil` — ⇒ use the proc's
    // own lambda-ness (CRuby ignores a `nil` override).
    let lambda_override = lfp
        .try_arg(0)
        .filter(|v| !v.is_nil())
        .map(|v| v.as_bool());
    let proc = Proc::new(lfp.self_val());
    if proc.func_id() == METHOD_TO_PROC_BODY_FUNCID
        && let Some(m) = proc.self_val().is_method()
        && m.method_missing_name().is_none()
    {
        return Ok(build_parameters(globals, m.func_id(), lambda_override.unwrap_or(true)));
    }
    let func_id = proc.func_id();
    let is_lambda = lambda_override.unwrap_or_else(|| !globals[func_id].is_block_style());
    Ok(build_parameters(globals, func_id, is_lambda))
}

/// Build the array of `[[type, name], ...]` entries returned by
/// `Proc#parameters`, `Method#parameters`, and `UnboundMethod#parameters`.
///
/// `is_lambda` controls how required positional params are tagged: lambdas
/// and named methods use `:req`, while non-lambda procs (blocks) use `:opt`.
pub(crate) fn build_parameters(globals: &Globals, func_id: FuncId, is_lambda: bool) -> Value {
    let func_info = &globals[func_id];
    // A native builtin reports as a C method does in CRuby: `n`
    // anonymous `[:req]` for a fixed arity, `[[:rest]]` for anything
    // variable — never its optional or keyword slots
    // (`FuncInfo::native_fixed_arity`).
    if let Some(fixed) = func_info.native_fixed_arity() {
        let tag = Value::symbol(IdentId::get_id(if is_lambda { "req" } else { "opt" }));
        return match fixed {
            Some(n) => Value::array_from_iter((0..n).map(|_| Value::array1(tag))),
            None => Value::array1(Value::array1(Value::symbol(IdentId::get_id("rest")))),
        };
    }
    let params = func_info.params();
    let req_tag = if is_lambda {
        Value::symbol(IdentId::get_id("req"))
    } else {
        Value::symbol(IdentId::get_id("opt"))
    };
    let opt_tag = Value::symbol(IdentId::get_id("opt"));
    let rest_tag = Value::symbol(IdentId::get_id("rest"));
    let key_tag = Value::symbol(IdentId::get_id("key"));
    let keyreq_tag = Value::symbol(IdentId::get_id("keyreq"));
    let keyrest_tag = Value::symbol(IdentId::get_id("keyrest"));
    let nokey_tag = Value::symbol(IdentId::get_id("nokey"));
    let block_tag = Value::symbol(IdentId::get_id("block"));
    let star_sym = Value::symbol(IdentId::get_id("*"));
    let dstar_sym = Value::symbol(IdentId::get_id("**"));
    let amp_sym = Value::symbol(IdentId::get_id("&"));
    let mut result = vec![];
    let args_names = &params.args_names;
    let mut name_idx = 0;
    // required params
    for _ in 0..params.req_num() {
        // The implicit `it` parameter is reported anonymously
        // (`[[:req]]` / `[[:opt]]`); an explicit `|it|` keeps its name.
        let entry = if params.it_param() {
            Value::array1(req_tag)
        } else if let Some(Some(name)) = args_names.get(name_idx) {
            Value::array2(req_tag, Value::symbol(*name))
        } else {
            Value::array1(req_tag)
        };
        result.push(entry);
        name_idx += 1;
    }
    // optional params — a variadic native's fixed slots are how its
    // `*rest` is stored, not optionals (`[[:rest]]`, as CRuby reports
    // `String#end_with?` or `:sym.to_proc`).
    let opt_num = if params.native_rest_optional() {
        0
    } else {
        params.opt_num()
    };
    for _ in 0..opt_num {
        let entry = if let Some(Some(name)) = args_names.get(name_idx) {
            Value::array2(opt_tag, Value::symbol(*name))
        } else {
            Value::array1(opt_tag)
        };
        result.push(entry);
        name_idx += 1;
    }
    // rest param — but skip the implicit trailing-comma rest (`|a,|`)
    // since CRuby's `Method#parameters` reports `[[:req, :a]]`, not
    // `[[:req, :a], [:rest]]`. The slot still exists internally for
    // the runtime arg dispatcher to absorb extras under block style.
    if params.is_rest().is_some() {
        if !params.rest_is_implicit() {
            let entry = match args_names.get(name_idx) {
                Some(Some(name)) => Value::array2(rest_tag, Value::symbol(*name)),
                // A slot exists but is unnamed: Ruby-level anonymous
                // `*` (incl. the rest synthesized by `...`). CRuby
                // reports its name as `:*`.
                Some(None) => Value::array2(rest_tag, star_sym),
                // No slot at all: a native/builtin rest -> `[:rest]`.
                None => Value::array1(rest_tag),
            };
            result.push(entry);
        }
        name_idx += 1;
    }
    // post params (required after rest)
    for _ in 0..params.post_num() {
        let entry = if let Some(Some(name)) = args_names.get(name_idx) {
            Value::array2(req_tag, Value::symbol(*name))
        } else {
            Value::array1(req_tag)
        };
        result.push(entry);
        name_idx += 1;
    }
    // keyword params
    for (i, kw_name) in params.kw_names.iter().enumerate() {
        let tag = if params.kw_is_required(i) {
            keyreq_tag
        } else {
            key_tag
        };
        result.push(Value::array2(tag, Value::symbol(*kw_name)));
    }
    // keyword rest
    if let Some(slot) = params.kw_rest {
        if params.kw_rest_name() == Some(IdentId::get_id("nil")) {
            // `**nil` is modeled by the parser as a kwrest literally
            // named `nil` (impossible as a real identifier). CRuby
            // reports it as the lone parameter `[[:nokey]]`.
            result.push(Value::array1(nokey_tag));
        } else {
            let entry = match params.kw_rest_name() {
                Some(name) => Value::array2(keyrest_tag, Value::symbol(name)),
                // Distinguish a Ruby-level anonymous `**` (a slot
                // exists, unnamed -> CRuby `:**`) from a native
                // kwrest (no slot -> `[:keyrest]`).
                None => match args_names.get(slot.0 as usize - 1) {
                    Some(_) => Value::array2(keyrest_tag, dstar_sym),
                    None => Value::array1(keyrest_tag),
                },
            };
            result.push(entry);
        }
    }
    // block param
    if let Some(block_name) = params.block_param {
        // An empty name is the parser's marker for an anonymous `&`
        // (and the block synthesized by `...`); CRuby reports `:&`.
        let entry = if block_name == IdentId::get_id("") {
            Value::array2(block_tag, amp_sym)
        } else {
            Value::array2(block_tag, Value::symbol(block_name))
        };
        result.push(entry);
    }
    Value::array_from_vec(result)
}

/// Build the CRuby `Method#inspect`-style parameter signature string,
/// e.g. `(a, b=..., *c, key:, opt: ..., **kw, &blk)`. The parameter
/// order mirrors `build_parameters` so the two stay consistent.
pub(crate) fn signature_string(store: &Store, func_id: FuncId) -> String {
    // A method with no bytecode is one of CRuby's C functions, whose
    // definition records an argument *count* rather than names:
    // `method_def_parameters` answers `argc` anonymous required
    // parameters for a fixed arity, and a lone rest for the variadic
    // `argc == -1` — so `Integer#to_s` renders `(*)`, not `(_=...)`
    // (#1494).
    if store.resolve_iseq(func_id).is_none() {
        let arity = store[func_id].arity();
        return if arity < 0 {
            "(*)".to_string()
        } else {
            format!("({})", vec!["_"; arity as usize].join(", "))
        };
    }
    let params = store[func_id].params();
    // `def m(...)` lowers to an anonymous rest + kwrest + block, but
    // CRuby remembers it was written as forwarding and renders it that
    // way — `(...)`, not `(*, **, &)` (#1494).
    if params.forwarding() {
        return "(...)".to_string();
    }
    let args_names = &params.args_names;
    let named = |o: Option<&Option<IdentId>>| -> Option<IdentId> {
        match o {
            Some(Some(id)) => Some(*id),
            _ => None,
        }
    };
    let mut parts: Vec<String> = vec![];
    let mut idx = 0;
    for _ in 0..params.req_num() {
        parts.push(named(args_names.get(idx)).map_or_else(|| "_".to_string(), |id| id.to_string()));
        idx += 1;
    }
    for _ in 0..params.opt_num() {
        let n = named(args_names.get(idx)).map_or_else(|| "_".to_string(), |id| id.to_string());
        parts.push(format!("{n}=..."));
        idx += 1;
    }
    if params.is_rest().is_some() {
        if !params.rest_is_implicit() {
            match named(args_names.get(idx)) {
                Some(id) => parts.push(format!("*{id}")),
                None => parts.push("*".to_string()),
            }
        }
        idx += 1;
    }
    for _ in 0..params.post_num() {
        parts.push(named(args_names.get(idx)).map_or_else(|| "_".to_string(), |id| id.to_string()));
        idx += 1;
    }
    for (i, kw) in params.kw_names.iter().enumerate() {
        if params.kw_is_required(i) {
            parts.push(format!("{kw}:"));
        } else {
            parts.push(format!("{kw}: ..."));
        }
    }
    if params.kw_rest.is_some() {
        match params.kw_rest_name() {
            Some(id) => parts.push(format!("**{id}")),
            None => parts.push("**".to_string()),
        }
    }
    if let Some(bn) = params.block_param {
        let s = bn.to_string();
        if s.is_empty() {
            parts.push("&".to_string());
        } else {
            parts.push(format!("&{s}"));
        }
    }
    format!("({})", parts.join(", "))
}

/// Report `arity` from this proc in place of its own.
///
/// `Enumerable#map` passes `#each` a block it built itself, and CRuby's
/// `enum_collect` copies the user block's min/max argc onto the
/// internal one so a redefined `#each` sees the arity the caller wrote.
/// A Ruby-level block cannot carry an arity it did not declare, so the
/// Ruby implementation says it here instead (#1556).
#[monoruby_builtin]
fn proc_set_arity(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arity = lfp.arg(0).coerce_to_i64(&globals.store)?;
    let mut proc = Proc::new(lfp.self_val());
    proc.set_arity_override(arity);
    Ok(lfp.self_val())
}

/// ### Proc#arity
#[monoruby_builtin]
fn proc_arity(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    // An internal block standing in for a user block (#1556).
    if let Some(arity) = proc.arity_override() {
        return Ok(Value::integer(arity));
    }
    // A Method#to_proc proc reports the *method's* arity, not the
    // shared rest-style body's (-1).
    if proc.func_id() == METHOD_TO_PROC_BODY_FUNCID
        && let Some(m) = proc.self_val().is_method()
    {
        if m.method_missing_name().is_some() {
            return Ok(Value::integer(-1));
        }
        return Ok(Value::integer(globals[m.func_id()].arity()));
    }
    let func_id = proc.func_id();
    Ok(Value::integer(globals[func_id].arity()))
}

///
/// ### Proc#to_proc
///
/// - to_proc -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/to_proc.html]
#[monoruby_builtin]
fn to_proc(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(lfp.self_val())
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn proc_to_s() {
        run_tests(&[
            // The address differs per run, so check the stable invariants
            // (CRuby: `#<Proc:0xADDR FILE:LINE [(lambda)]>`, BINARY encoding;
            // `inspect` == `to_s`; `:sym.to_proc` shows `(&:sym)`).
            r#"proc { }.to_s.encoding.to_s"#,
            r##"[proc { }.to_s.start_with?("#<Proc:0x"),
               (-> () {}).to_s.include?(" (lambda)"),
               :foo.to_proc.to_s.include?("(&:foo)"),
               proc { }.inspect.start_with?("#<Proc:0x")]"##,
        ]);
    }

    #[test]
    fn proc_subclass_new() {
        // A Proc subclass without a custom initialize.
        run_test(r#"class PSubA < Proc; end; p = PSubA.new { 5 }; [p.is_a?(PSubA), p.call]"#);
        // A subclass whose #initialize takes positional args (CRuby binds
        // the block before #initialize, so it need not call super).
        run_test(
            r#"class PSubB < Proc; def initialize(a, b); @a = a; @b = b; end; attr_reader :a, :b; end
               o = PSubB.new(:x, 2) { 9 }; [o.class.name, o.a, o.b, o.call]"#,
        );
        // dup / clone run initialize_dup / initialize_clone (and the
        // result is an instance of the subclass).
        run_test(
            r#"class PSubC < Proc
                 def initialize_dup(o); super; @tag = :dup; end
                 def initialize_clone(o, **k); super; @tag = :clone; end
                 attr_reader :tag
               end
               o = PSubC.new { 1 }; [o.dup.class.name, o.dup.tag, o.clone.tag]"#,
        );
    }

    #[test]
    fn proc_equal() {
        // same object, and a dup/clone of it, are equal.
        run_test(r#"def m; proc{|x| x}; end; p = m; [p == p, p == p.dup, p == p.clone]"#);
        run_test(r#"l = ->(x){ x }; [l == l, l == l.dup, l == l.clone]"#);
        // distinct procs/lambdas — even with the same body and frame — differ;
        // a proc never equals a lambda; a proc never equals a non-Proc.
        run_test(
            r#"a = proc{ :foo }; b = proc{ :foo }
               [a == b, (->(){:x}) == (->(){:x}), proc{:y} == ->(){:y}, a == [], a == nil]"#,
        );
        // two invocations capture different frames -> unequal.
        run_test(r#"def g; proc{ 1 }; end; g == g"#);
        // eql? mirrors ==; a dup hashes equal.
        run_test(r#"def m; proc{|x| x}; end; p = m; [p.dup.eql?(p), p.dup.hash == p.hash]"#);
        run_test(r#"proc{ 1 + 1 }.hash.is_a?(Integer)"#);
    }

    #[test]
    fn proc_new() {
        run_test_no_result_check("Proc.new {}");
        run_test_error("Proc.new");
        run_tests(&[
            "
            a = 100
            p = Proc.new {|x, y|
                a += x / y
            }
            p.call(42, 7)
        ",
            "
        a = 100
        p = nil
        1.times {
          p = Proc.new {
            3.times {
              a+=1
            }
          }
        }
        p.call
        a
        ",
        ]);
    }

    #[test]
    fn proc1() {
        run_test_with_prelude(
            r#"
        [p.call(3,4), p.yield(3,4), p[3,4], p.===(3,4)]
        "#,
            r#"
        p = Proc.new {|x,y| x * y} 
        "#,
        );
    }

    #[test]
    fn proc2() {
        run_test(
            "
            a = 100
            p = nil
            q = nil
            3.times {
              p = Proc.new {
                3.times {
                  a+=1
                }
              }
              q = Proc.new {
                5.times {
                  a+=10
                }
              }
            }
            p.call
            q.call
            a
        ",
        );
    }

    #[test]
    fn proc_param() {
        run_test(
            "
            a = []
            p = Proc.new {|x|
                a << x
            }
            5.times(&p)
            a
        ",
        );
    }

    #[test]
    fn block_param() {
        run_test_with_prelude(
            r#"
            $ans = []
            [1, 2, 3].each(&Foo.new)
        "#,
            r#"
            class Foo
              def to_proc
                Proc.new {|v| $ans << v * v}
              end
            end
        "#,
        );
        run_test_error(
            r#"
        class Foo
            def to_proc
                :xxx
            end
        end

        [1,2,3].each(&Foo.new)
        "#,
        );
        run_test_error(
            r#"
        class Foo
        end

        [1,2,3].each(&Foo.new)
        "#,
        );
    }

    #[test]
    fn duplicate_underscore_param() {
        // `_` can appear multiple times in block parameters (Ruby spec).
        // The name `_` resolves to the first occurrence.
        // Destructured block parameters with duplicate `_`.
        // `_` used alone multiple times.
        run_tests(&[
            r#"
        [[1,2,3,4]].map { |x, _, y, _| [x, _, y] }
        "#,
            r#"
        [[1,2,3,4]].sort_by { |(_, b, _, d)| d }
        "#,
            r#"
        res = []
        {a: 1, b: 2}.each { |_, _| res << _ }
        res
        "#,
        ]);
    }

    #[test]
    fn proc() {
        run_test_with_prelude(
            r#"
        a = :a
        $b = proc { a = 1 }
        a = nil
        foo
        a.inspect
"#,
            r#"
        def foo
          $b.call
        end
        "#,
        )
    }

    #[test]
    fn proc_binding() {
        run_tests(&[
            r#"
        x = 42
        p = Proc.new { x }
        b = p.binding
        b.is_a?(Binding)
        "#,
            r#"
        x = 42
        p = Proc.new { x }
        b = p.binding
        b.local_variables.include?(:x)
        "#,
            r#"
        x = 10
        p = proc { x + 1 }
        eval("x", p.binding)
        "#,
        ]);
    }

    #[test]
    fn proc_2() {
        run_test_once(
            r#"
        a = 5
        p = proc {
          a = 10
        }
        a = 1
        p.call
        a
        "#,
        );

        run_test_once(
            r#"
        p = proc {
          a = 10
        }
        a = 1
        p.call
        a
        "#,
        );
    }

    #[test]
    fn proc_source_location() {
        // source_location returns [String, Integer]
        // source_location line matches the proc creation line
        // lambda source_location line matches creation line
        // two procs on consecutive lines have consecutive line numbers
        // Proc#binding.source_location returns the same line as the proc
        run_tests(&[
            r#"
        p = proc {}
        sl = p.source_location
        [sl.is_a?(Array), sl.size == 2, sl[0].is_a?(String), sl[1].is_a?(Integer)]
        "#,
            r#"
        line = __LINE__; p = proc {}
        p.source_location[1] == line
        "#,
            r#"
        line = __LINE__; l = lambda {}
        l.source_location[1] == line
        "#,
            r#"
        p1 = proc {}
        p2 = proc {}
        p2.source_location[1] == p1.source_location[1] + 1
        "#,
            r#"
        p = proc {}
        b = p.binding
        p.source_location[1] == b.source_location[1]
        "#,
        ]);
    }

    #[test]
    fn proc_yield_detached_context() {
        // yield in a Proc whose enclosing method has already returned
        // still reaches that method's block: the handler is
        // materialized into a Proc when the frame escapes to the heap
        // (`materialize_escaped_block_handlers`), matching CRuby.
        run_test_once(
            r#"
        def make_proc
          Proc.new { yield }
        end
        def get_proc_with_block
          make_proc { 99 }
        end
        get_proc_with_block.call
        "#,
        );
        // yield in Proc whose enclosing method was called without a block
        run_test_error(
            r#"
        def make_proc
          Proc.new { yield }
        end
        make_proc.call
        "#,
        );
    }

    #[test]
    fn proc_yield_same_context() {
        // yield in Proc called within the same method context should work
        run_test(
            r#"
        def call_with_block
          p = Proc.new { yield }
          p.call
        end
        call_with_block { 42 }
        "#,
        );
    }

    // --- regression tests for PR #328 ---
    //
    // proc_call_block_constant_lookup:
    // `->(&b) { b.call }.call { <const> }` used to panic with
    // `unreachable!` in `FuncInfo::as_iseq()` because the proxy
    // BlockHandler's depth was under-counted by 1 on Proc#call
    // passthrough, leaving the block's outer lfp pointing at
    // Proc#call (a Builtin). Now the constant lookup resolves
    // normally.
    //
    // proc_call_block_raise_class_lookup:
    // Block passed through `&blk` must preserve the outer lexical
    // scope of where the block was defined, even when invoked via
    // `Proc#call`. A `raise` inside the block looks up the
    // exception class through that scope.
    #[test]
    fn proc_lambda_query_arity_parameters_curry_blocklookup() {
        run_tests(&[
            "Proc.new {}.lambda?",
            "lambda {}.lambda?",
            "->(x) { x }.lambda?",
            "Proc.new {}.arity",
            "Proc.new {|x| x}.arity",
            "Proc.new {|x, y| x}.arity",
            "lambda {}.arity",
            "lambda {|x| x}.arity",
            "->(x, y) { x }.arity",
            // lambda: required params are :req
            "->(x, y) {}.parameters",
            // lambda: optional params are :opt
            "->(x, y=1) {}.parameters",
            // lambda: rest params
            "->(x, *rest) {}.parameters",
            // lambda: block param
            "->(x, &blk) {}.parameters",
            // lambda: mixed
            "->(x, y=1, *rest, &blk) {}.parameters",
            // proc: all positional params are :opt
            "Proc.new {|x, y| }.parameters",
            // proc: rest
            "Proc.new {|x, *rest| }.parameters",
            // no params
            "lambda {}.parameters",
            "Proc.new {}.parameters",
            r#"
            p = proc {|*args| args}
            p.ruby2_keywords.equal?(p)
            "#,
            "proc {|a,b,c| a+b+c}.curry[1][2][3]",
            "proc {|a,b,c| a+b+c}.curry[1,2][3]",
            "proc {|a,b,c| a+b+c}.curry[1,2,3]",
            "->(a,b) { a + b }.curry[1][2]",
            "proc {|a,b,c| [a,b,c]}.curry(3)[1][2][3]",
            // curry metadata: lambda-ness is inherited, parameters are
            // anonymous rest, source_location is nil, arity is -1.
            "->(a,b,c){}.curry.lambda?",
            "proc {|a,b,c|}.curry.lambda?",
            "->(a,b,c){}.curry(3).lambda?",
            "->(a,b,c){}.curry.call(1).lambda?",
            "proc {|a,b,c|}.curry.call(1).lambda?",
            "->(a,b,c){}.curry.parameters",
            "->(a,b,c){}.curry.source_location",
            "->(a,b,c){}.curry.arity",
            r#"(->(a,b,c){}.curry.binding rescue $!.class)"#,
            // curry(arity) on a lambda validates the requested arity.
            r#"(->(a,b,c){}.curry(2) rescue $!.class)"#,
            r#"(->(a,b,c){}.curry(4) rescue $!.class)"#,
            // proc curry tolerates extra args; lambda curry rejects them.
            "proc {|a,b,c| (a||0)+(b||0)+(c||0)}.curry[1,2,3,4]",
            r#"(->(a,b,c){ a+b+c }.curry[1,2,3,4] rescue $!.class)"#,
            // `&-> {}` keeps the lambda-ness; `&proc {}` / a literal block
            // stays a non-lambda.
            "proc(&->{}).lambda?",
            "proc(&proc{}).lambda?",
            "Proc.new(&->(x){x}).lambda?",
            "def amp(&b); b; end; amp(&->{}).lambda?",
            "def amp2(&b); b; end; amp2 {}.lambda?",
            // implicit `it` reports an anonymous parameter; explicit keeps it.
            "eval('proc { it }').parameters",
            "eval('lambda { it }').parameters",
            "proc {|it| }.parameters",
            r#"->(&b) { b.call }.call { Integer }.equal?(Integer)"#,
            r#"
              step = ->(a, b, &blk) { a.step(b, &blk) }
              seen = []
              step.call(1, 3) { |i| seen << [i, Integer.name] }
              seen
            "#,
            r#"
              step = ->(a, b, &blk) { a.step(b, &blk) }
              begin
                step.call(1, 2) { raise ArgumentError, "hi" }
                :not_raised
              rescue ArgumentError => e
                e.message
              end
            "#,
        ]);
    }

    /// `return` semantics: a (non-lambda) Proc's `return` is a non-local
    /// return to the method that created it (if still on the stack — else
    /// LocalJumpError); a lambda's `return` exits the lambda itself.
    #[test]
    fn proc_return_semantics() {
        run_tests(&[
            // proc created & called in the same method: non-local return.
            "def m; proc { return 7 }.call; 99; end; m",
            // return from a block via `each`: non-local.
            "def m; [1].each { return 5 }; 99; end; m",
            // lambda return is local; the method continues.
            "def m; lambda { return 8 }.call; 99; end; m",
            "def m; ->(){ return 8 }.call; 99; end; m",
            // a `lambda { }` brace block promoted by Kernel#lambda still
            // returns locally.
            "f = lambda { return 8 }; [f.call, 99]",
            "g = ->(x){ return x*2; 999 }; g.call(5)",
            // detached proc whose creation site already returned.
            "def make; proc { return 3 }; end; (make.call rescue $!.class)",
            // long return flowing through an intervening Proc#call.
            "def inner; b = proc { return :good }; pr = ->x{ x.call }; pr.call(b); :bad; end; inner",
            // break in a lambda exits the lambda with the value.
            "->(){ break 11 }.call",
            "lambda { break 12 }.call",
        ]);
    }

    /// `&:sym` passed as a block should materialize a Proc only
    /// on demand; capturing it back as `&blk` must work (used to
    /// fail with `not yet implemented: block handler …`).
    #[test]
    fn proc_amp_symbol_reified_via_blk() {
        run_test(
            r#"
              def take_block(&blk); blk; end
              bl = take_block(&:to_s)
              [bl.class, bl.call(42)]
            "#,
        );
        run_test(
            r#"
              def apply(x, &b); b.call(x); end
              [apply(5, &:to_s), apply([1,2], &:length)]
            "#,
        );
    }

    /// `&obj` where `obj` is not a Proc is coerced via `#to_proc`; a
    /// missing `#to_proc` or a non-Proc result raises TypeError (matching
    /// CRuby), rather than the old "not yet implemented" RuntimeError.
    #[test]
    fn block_arg_to_proc_type_errors() {
        run_tests(&[
            // No `#to_proc`: "no implicit conversion of Object into Proc".
            r#"o = Object.new; def mk(&b); b; end
               begin; mk(&o); rescue TypeError => e; e.message; end"#,
            // `#to_proc` returning a non-Proc raises TypeError (the exact
            // message wording varies by CRuby version, so check the class).
            r#"class R; def to_proc; 42; end; end; def mk(&b); b; end
               begin; mk(&R.new); rescue => e; e.class; end"#,
            // A well-behaved `#to_proc` (Symbol / Method) still works.
            r#"def mk(&b); b; end; mk(&:to_s).call(42)"#,
        ]);
    }

    /// `&:sym` forwarded as `&b` through a middle Proc and
    /// re-dispatched must behave the same as a direct `&:sym`
    /// block arg.
    #[test]
    fn proc_amp_symbol_forwarded() {
        run_test(
            r#"
              def forward(&b); [1,2,3].map(&b); end
              forward(&:to_s)
            "#,
        );
    }

    #[test]
    fn proc_call_forwards_trailing_kwargs() {
        // Trailing keyword args passed to Proc#call/[]/=== are
        // forwarded to the block; the block's own signature decides
        // whether they bind to kw params or fold into a *rest Hash.
        run_tests(&[
            r#"->(fmt, *args){ args }.call("x", foo: 123)"#,
            r#"->(*a){ a }.call(1, x: 2)"#,
            r#"proc {|*a| a }.call(1, y: 3)"#,
            r#"lambda {|*a| a }.call(2, z: 4)"#,
            r#"->(a, k:){ [a, k] }.call(1, k: 2)"#,
            r#"->(a, **kw){ [a, kw] }.call(1, x: 9)"#,
            r#"->(*a){ a }.(7, q: 8)"#,
            r#"(->(x){ x } === 4)"#,
            r#"->(*a){ a }.call(**{})"#,
            r#"->(a=0, *r){ [a, r] }.call(k: 1)"#,
        ]);
        run_test(r#"def fwd(&b); b.call(1, m: 2); end; fwd { |*a| a }"#);
    }

    #[test]
    fn proc_parameters_lambda_kw() {
        run_tests(&[
            // lambda: true ⇒ required positionals tagged :req.
            r#"proc {|x| }.parameters(lambda: true)"#,
            r#"proc {|y, *x| }.parameters(lambda: true)"#,
            // lambda: false ⇒ a real lambda's required params become :opt.
            r#"->(x) { }.parameters(lambda: false)"#,
            // Truthy non-bool ⇒ :req.
            r#"proc {|x| }.parameters(lambda: 123).first.first"#,
            // No keyword ⇒ proc's own lambda-ness (block ⇒ :opt).
            r#"proc {|x| }.parameters"#,
            r#"->(x) { }.parameters"#,
            // nil keyword ⇒ ignored, use the proc's own lambda-ness.
            r#"proc {|x| }.parameters(lambda: nil).first.first"#,
            r#"->(x) { }.parameters(lambda: nil).first.first"#,
        ]);
    }

    #[test]
    fn sprintf_named_unnamed_mix_is_error() {
        run_test_error(r#""%d %<foo>d" % [1, {foo: 2}]"#);
        run_test_error(r#""%d %{foo}" % [1, {foo: 2}]"#);
        run_test_error(r#""%{a} %d" % {a: 1}"#);
        run_tests(&[
            r#""%<a>s %<b>s" % {a: 1, b: 2}"#,
            r#""%{a} %{b}" % {a: 1, b: 2}"#,
            r#""%s %s" % [1, 2]"#,
            r#""%<a>d" % {a: 5}"#,
        ]);
    }
}
