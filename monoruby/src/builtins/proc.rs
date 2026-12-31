use super::*;
use jitgen::asmir::AsmIr;
use jitgen::{AbstractState, JitContext};
use std::os::unix::ffi::OsStrExt;

//
// Proc class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Proc", PROC_CLASS, ObjTy::PROC);
    // `rest` so that `SubclassOfProc.new(*args) { }` forwards the
    // positional args to the subclass's `#initialize`.
    let proc_meta = globals.store.get_metaclass(PROC_CLASS).id();
    globals.define_builtin(
        proc_meta,
        builtin_sig("new", NEW_SIG).effect(Effect::CAPTURE),
    );
    globals.store[PROC_CLASS].clear_alloc_func();
    // `__call` is `call` for builtins/*.rb where CRuby's C calls the Proc
    // itself (`rb_proc_call`), past a `call` that a subclass or a program
    // redefined.
    globals.define_builtin(
        PROC_CLASS,
        builtin_sig("call", CALL_SIG)
            .aliases(&["[]", "yield", "===", "__call"])
            .inline(inline_gen2!(proc_call_inline)),
    );
    globals.define_builtin_func(PROC_CLASS, "binding", binding_, 0);
    globals.define_builtin_func(PROC_CLASS, "source_location", source_location, 0);
    globals.define_builtin_func(PROC_CLASS, "to_s", to_s, 0);
    globals.define_builtin_alias(PROC_CLASS, "inspect", "to_s");
    globals.define_builtin_func(PROC_CLASS, "lambda?", lambda_, 0);
    globals.define_builtin_func(PROC_CLASS, "arity", proc_arity, 0);
    globals.define_builtin_func(PROC_CLASS, "to_proc", to_proc, 0);
    // `==` / `eql?` compare the underlying block; `eql?` is registered as
    // an alias so they share the same FuncId (ruby/spec requires
    // `instance_method(:eql?) == instance_method(:==)`).
    globals.define_builtin(
        PROC_CLASS,
        builtin_sig("==", PROC_EQ_SIG).aliases(&["eql?"]),
    );
    globals.define_builtin_func(PROC_CLASS, "hash", proc_hash, 0);
    kernel::define_own_clone_and_dup(globals, PROC_CLASS);
    globals.define_builtin(PROC_CLASS, builtin_sig("parameters", PARAMETERS_SIG));
    // `ruby2_keywords` is a marker method used by CRuby to tag a proc/method
    // so that its rest args can pass a trailing keyword hash through to
    // another method. monoruby does not distinguish keyword args from a
    // trailing hash at the runtime level in a way that needs this marker,
    // so it's a safe no-op that returns the receiver.
    globals.define_builtin_func(PROC_CLASS, "ruby2_keywords", ruby2_keywords, 0);
    globals.define_builtin(PROC_CLASS, builtin_sig("curry", CURRY_SIG));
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
    ) || proc.is_c_function()
    {
        return false;
    }
    !globals[proc.func_id()].is_block_style()
}

/// The block a method flagged with `Module#__given_block_arity` was
/// given, when `proc` is one of that method's own blocks
/// (`ISeqInfo::given_block_arity`).
///
/// The given block is read off the frame the internal block was written
/// in.
fn given_block(globals: &Globals, proc: &Proc) -> Option<BlockHandler> {
    let iseq = globals[proc.func_id()].is_iseq()?;
    let method = globals.store[iseq].mother().0;
    if !globals.store[method].given_block_arity {
        return None;
    }
    // Making this Proc moved the method's frame to the heap, which turned a
    // literal block held there into a Proc
    // (`materialize_escaped_block_handlers`), and a `&obj` other than a
    // Symbol was converted where the call was made. So the handler is a
    // Proc or a `&:sym` here; anything else answers for itself.
    let bh = proc.outer_lfp()?.yield_home().block()?;
    (bh.try_proc().is_some() || bh.try_symbol().is_some()).then_some(bh)
}

/// The arity of the block that the block *proc* stands in for
/// ([`given_block`]), as a lambda with as many arguments reports it: `n`
/// for exactly n, `-n-1` for n or more (`->(k, v = 1) { }` is -2).
pub(crate) fn given_block_lambda_arity(globals: &Globals, proc: &Proc) -> Option<i64> {
    let bh = given_block(globals, proc)?;
    Some(match bh.try_proc() {
        Some(given) => given_block_lambda_arity(globals, &given)
            .unwrap_or_else(|| proc_arity_value(globals, &given)),
        // `Symbol#to_proc` is a lambda of arity -2.
        None => -2,
    })
}

/// `Proc#arity` of a block that stands in for the block its method was
/// given ([`given_block`], #1556). CRuby's C block has the given block's
/// minimum and maximum argument counts (`rb_lambda_call`) and is no
/// lambda, so its arity is a proc's of those counts: the required ones,
/// negative only without an upper bound. For `->(k, v, w = 7) { }` that
/// is 2 where the lambda says -3 (#3277).
fn given_block_arity(globals: &Globals, proc: &Proc) -> Option<i64> {
    let bh = given_block(globals, proc)?;
    let Some(given) = bh.try_proc() else {
        // `Symbol#to_proc`: one required, any number more.
        return Some(-2);
    };
    if let Some(arity) = given_block_arity(globals, &given) {
        return Some(arity);
    }
    if given.func_id() == METHOD_TO_PROC_BODY_FUNCID
        && let Some(m) = given.self_val().is_method()
    {
        if m.method_missing_name().is_some() {
            return Some(-1);
        }
        return Some(globals[m.func_id()].arity_as_proc());
    }
    Some(globals[given.func_id()].arity_as_proc())
}

/// `Proc#arity`: a `Method#to_proc` proc reports the bound method's
/// arity, everything else the func's arity.
pub(super) fn proc_arity_value(globals: &Globals, proc: &Proc) -> i64 {
    // An internal block standing in for a user block reports the user
    // block's arity (#1556).
    if let Some(arity) = given_block_arity(globals, proc) {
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
fn proc_eq(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if self_val.id() == other.id() {
        return Ok(Value::bool(true));
    }
    let Some(rhs) = other.is_proc() else {
        return Ok(Value::bool(false));
    };
    let lhs = Proc::new(self_val);
    // lambda-ness is a property of the FuncId, so equal FuncIds already
    // imply an equal lambda flag; the class check separates Proc from its
    // subclasses. It is the class the Proc is an instance of
    // (`rb_obj_class`): a singleton class, which a `clone` has a copy of
    // and a `dup` lacks, does not tell a copy from its original.
    let eq = self_val.real_class(&globals.store).id() == other.real_class(&globals.store).id()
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
fn curry(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let proc = Proc::new(self_val);
    let is_lambda = proc_is_lambda(globals, &proc);
    let arity_given = arg0.filter(|v| !v.is_nil());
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
    // An arity of 0 makes a curried lambda as well (CRuby's `proc_curry`
    // has no short cut): one call, with whatever it is given, calls the
    // Proc.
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
fn new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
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
    let args: Vec<Value> = rest.iter().copied().collect();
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
fn call(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    // `Proc#call` is declared with keyword-rest, so trailing keyword
    // arguments land in the kw-rest slot (after the variadic positional
    // slots, `Lfp::variadic_kw`). Forward them to the block invoker
    // so the *block's own* signature decides whether they bind to
    // keyword parameters or fold into a trailing positional Hash
    // (matches CRuby; previously these were dropped).
    // An empty Hash here is a call written with keywords that turned out
    // to be none (`pr.call(x, **{})`), or an empty `ruby2_keywords` Hash
    // at the tail of a splat (#2874).
    let (kw, no_keywords) = match kw {
        Some(v) if v.ty() == Some(ObjTy::HASH) => {
            let h = Hashmap::new(v);
            if h.inner().is_empty() {
                (None, Some(h))
            } else {
                (Some(h), None)
            }
        }
        _ => (None, None),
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
    // The two cases in which the call site decides the binding, and not
    // this frame's arguments alone.
    let body = &globals.store[proc.func_id()];
    if match kw {
        Some(_) => body.forbid_keyword() && !body.is_rest(),
        None => args.len() == 1 && body.single_arg_expand() && !body.lead_params_only(),
    } && let Some(res) = call_by_site(vm, globals, &proc, args, bh, kw, no_keywords)
    {
        return res;
    }
    vm.invoke_proc_with_block(globals, &proc, args, bh, kw)
}

///
/// The keywords a native that hands its arguments on to a block received
/// in its keyword-rest (`instance_exec`, `class_exec`), for the block
/// invoker: none when there are none in it.
///
#[inline]
pub(super) fn passed_keywords(kw: Option<Value>) -> Option<Hashmap> {
    match kw {
        Some(v) if v.ty() == Some(ObjTy::HASH) && !Hashmap::new(v).inner().is_empty() => {
            Some(Hashmap::new(v))
        }
        _ => None,
    }
}

///
/// `Proc#call` where the way the call was written decides the binding;
/// `None` when it turns out not to (the caller's ordinary call follows).
///
/// - Keywords for a `**nil` body with no rest parameter. A Hash that a
///   `ruby2_keywords` method flagged and a splat passed on stays a
///   positional argument (#2851: `proc { |a, b, **nil| }.call(*flagged)`),
///   while keywords written at the call are refused by the block invoker
///   (as either kind is when there is a rest parameter). Both arrive here
///   as this frame's keywords, a new Hash.
/// - One value that could be spread, for a body with more than required
///   parameters. A call written with keywords that turned out to be none
///   (`pr.call(x, **{})`, `pr.call(...)`) is still a call with keywords
///   for the block invoker, which then spreads no lone Array over the
///   parameters (#2798); it is told so by an empty keyword Hash.
///
#[cold]
#[inline(never)]
fn call_by_site(
    vm: &mut Executor,
    globals: &mut Globals,
    proc: &Proc,
    args: &[Value],
    bh: Option<BlockHandler>,
    kw: Option<Hashmap>,
    no_keywords: Option<Hashmap>,
) -> Option<Result<Value>> {
    if let Some(h) = kw {
        if crate::ext::keyword_given(vm, globals) != Some(false) {
            return None;
        }
        let mut positional = args.to_vec();
        positional.push(h.as_val());
        return Some(vm.invoke_proc_with_block(globals, proc, &positional, bh, None));
    }
    if let Some(empty) = no_keywords {
        // This frame's own (empty) keyword Hash says so already.
        return Some(vm.invoke_proc_with_block(globals, proc, args, bh, Some(empty)));
    }
    if crate::codegen::runtime::yield_arg_is_scalar(globals, args[0]) != 0
        || crate::ext::keyword_given(vm, globals) != Some(true)
    {
        return None;
    }
    let empty = Value::hash(RubyMap::default());
    let temp = vm.temp_len();
    vm.temp_push(empty);
    let res = vm.invoke_proc_with_block(globals, proc, args, bh, empty.try_hash_ty());
    vm.temp_clear(temp);
    Some(res)
}

///
/// `recv.call(..)` (and `recv.(..)`, `recv[..]`, `recv.yield(..)`,
/// `recv === x`) with no block: the generic `yield`, to the Proc in the
/// receiver's slot instead of the frame's block (`AsmInst::Yield` with
/// `proc`).
///
/// A `yield` to a Proc and `Proc#call` are the same operation: the block
/// frame is built on the caller's frame from the Proc's outer frame and
/// FuncId, and the block's own entry binds the arguments as a proc or as
/// a lambda does. So the native method's frame, its argument Array and
/// the block invoker all go, and a call with the block's exact number of
/// plain arguments copies them straight into its frame. `Proc#call`
/// pushes no frame a backtrace would show, so nothing observable changes.
///
/// A call that passes a block is left to the native method: a `yield`
/// has no block to hand on. So is a `Symbol#to_proc` Proc, which has no
/// block body: the guard in front of the yield deopts on one, and a site
/// that keeps meeting them is stamped and declined here from its
/// recompile on (`AbstractState::compile_proc_call`).
///
fn proc_call_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if recv_class.is_none()
        || callsite.block_arg.is_some()
        || callsite.block_fid.is_some()
        || callsite.forwarding
        || state.pc().impure_helper()
    {
        return false;
    }
    state.compile_proc_call(ir, ctx, store, callid);
    true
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
        let file_name = crate::globals::source_path_fstring(&iseq_info.sourceinfo);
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
/// Returns `#<Proc:0xADDR FILE:LINE>` with the class's own name (plus ` (lambda)` for a lambda).
/// The result has BINARY (ASCII-8BIT) encoding, matching CRuby, or that
/// of the class name or FILE when it is not ASCII.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Proc/i/to_s.html]
#[monoruby_builtin]
fn to_s(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let proc = Proc::new(self_);
    let is_lambda = proc_is_lambda(globals, &proc);
    Ok(block_to_s(
        globals,
        self_,
        proc,
        if is_lambda { " (lambda)" } else { "" },
    ))
}

/// `#<CLASS:0xADDR FILE:LINE...>` for *self_*, an object whose body is
/// *proc*, with *info* before the closing `>`: what `Proc#inspect` and
/// `Fiber#inspect` share (CRuby's `rb_block_to_s`).
pub(super) fn block_to_s(globals: &Globals, self_: Value, proc: Proc, info: &str) -> Value {
    let func_id = proc.func_id();
    let class_name = globals
        .store
        .get_class_name(self_.real_class(&globals.store).id());
    let mut s = format!("#<{class_name}:0x{:016x}", self_.id()).into_bytes();
    let mut encoding = if class_name.is_ascii() {
        crate::value::Encoding::Ascii8
    } else {
        crate::value::Encoding::UTF8
    };
    if func_id == SYMBOL_TO_PROC_BODY_FUNCID {
        // `:foo.to_proc` renders as `#<Proc:0x..(&:foo) (lambda)>`. The
        // proc a `&:foo` written under refinements becomes is a C lambda
        // in CRuby (`rb_func_lambda_new`), which names nothing.
        if let Some(sym) = proc.self_val().try_symbol()
            && proc
                .outer_lfp()
                .is_none_or(|outer| globals.refined_symbol_proc_set(outer).is_none())
        {
            // The symbol as `#inspect` has it (`"(&%+"PRIsVALUE")"`):
            // `:"a b".to_proc` is `(&:"a b")`.
            let sym = crate::value::inspect_symbol(sym, globals.store.inspect_escape());
            s.extend_from_slice(format!("(&{sym})").as_bytes());
        }
    } else if func_id == METHOD_TO_PROC_BODY_FUNCID {
        // A `Method#to_proc` proc has no block of its own to locate
        // (`rb_block_to_s` writes nothing for it), although its
        // `source_location` is the method's.
    } else if let Some(iseq) = globals.store.resolve_iseq(func_id) {
        let iseq = &globals.store[iseq];
        let path = iseq.sourceinfo.path.as_os_str().as_bytes();
        if !path.is_ascii() {
            encoding = iseq.sourceinfo.path_encoding();
        }
        s.push(b' ');
        s.extend_from_slice(path);
        s.extend_from_slice(format!(":{}", iseq.sourceinfo.get_line(&iseq.loc)).as_bytes());
    }
    s.extend_from_slice(info.as_bytes());
    s.push(b'>');
    Value::string_from_inner(crate::value::rvalue::RStringInner::from_encoding(
        &s, encoding,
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
    //
    // The same goes for a Proc whose body is a block written in a file
    // of the core (`Hash#to_proc`, `Proc#>>`, `Method#<<`, a block the
    // core hands to a program's `each`): it is a C function in CRuby,
    // and a Binding onto it would be one onto the locals of the core
    // method that made it.
    if proc.func_id() == PROC_CURRY_BODY_FUNCID
        || proc.func_id() == SYMBOL_TO_PROC_BODY_FUNCID
        || globals.store[proc.func_id()].meta().is_internal_builtin()
    {
        return Err(MonorubyErr::argumenterr("Can't create Binding from C level Proc"));
    }
    if proc.is_isolated() {
        return Err(MonorubyErr::argumenterr("Can't create Binding from isolated Proc"));
    }
    // The proc of a `Method#to_proc` is no frame of the method: its
    // binding has the method's receiver and no local variables, the
    // method's parameters included (CRuby's `proc_binding`, the
    // `IS_METHOD_PROC_IFUNC` arm).
    if proc.func_id() == METHOD_TO_PROC_BODY_FUNCID
        && let Some(m) = proc.self_val().is_method()
    {
        let fid = method_binding_scope(globals, m.func_id())?;
        let frame = Lfp::heap_frame(m.receiver(), globals[fid].meta());
        return Ok(Binding::new(frame).as_val());
    }
    let outer_lfp = proc.outer_lfp().unwrap();
    Ok(Binding::of_block(outer_lfp, proc.source(), proc.func_id()).as_val())
}

///
/// The empty scope the binding of a `Method#to_proc` proc is made of, for
/// the method *method*: a toplevel body with no local variables. CRuby
/// builds the same thing for every such binding (`proc_binding`): an
/// empty iseq named `<empty_iseq>`, with the method's cref and the path
/// and first line of the method's iseq when the method is a `def`, and
/// with no cref and `(binding)`, line 1, when it has no iseq (a C
/// function, an attribute). A `define_method` method has the place of
/// its block and no cref.
///
/// One per method body, made on first use. Whether a core method is
/// written in Ruby or in Rust decides nothing but the place reported.
///
fn method_binding_scope(globals: &mut Globals, method: FuncId) -> Result<FuncId> {
    let body = globals.store.resolve_iseq(method);
    if let Some(fid) = globals.store.method_binding_fids.get(&body) {
        return Ok(*fid);
    }
    let parsed = crate::parser::parse_program("", "(binding)")?;
    let fid = crate::bytecodegen::bytecode_compile_script(globals, parsed)?;
    let name = IdentId::get_id("<empty_iseq>");
    globals.store[fid].set_name(name);
    let scope = globals.store[fid].as_iseq();
    globals.store[scope].set_name(name);
    if let Some(body) = body {
        let mut of_method = globals.store[body].method_scope();
        if globals.store[method].is_iseq().is_none() {
            // The block of a `define_method`: where it is, and nothing
            // of what it is written in.
            of_method.forget_scopes();
        }
        globals.store[scope].stand_for_method(&of_method);
    } else {
        // CRuby's name for the place of such a binding is a literal of
        // its own (`rb_fstring_lit("(binding)")`): US-ASCII in any locale.
        let ascii = crate::value::Encoding::UsAscii;
        globals.store[scope].sourceinfo.set_path_encodings((ascii, ascii));
    }
    globals.store.method_binding_fids.insert(body, fid);
    Ok(fid)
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
fn parameters(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[kw] lambda: Option<Value>,
) -> Result<Value> {
    // `lambda:` keyword (slot 0, after positional max of 0) overrides
    // whether required positionals are tagged `:req` (lambda) or
    // `:opt` (block). Absent — or explicitly `nil` — ⇒ use the proc's
    // own lambda-ness (CRuby ignores a `nil` override).
    let lambda_override = lambda.filter(|v| !v.is_nil()).map(|v| v.as_bool());
    let proc = Proc::new(lfp.self_val());
    // A block that stands in for the block its method was given is a C
    // block in CRuby, which has no parameters to name: as many `[:req]`
    // as its arity requires, and `[:rest]` when that is negative
    // (`rb_unnamed_parameters`), whatever `lambda:` says.
    if let Some(arity) = given_block_arity(globals, &proc) {
        let entry = |name| Value::array1(Value::symbol(IdentId::get_id(name)));
        let n = if arity < 0 { !arity } else { arity };
        return Ok(Value::array_from_iter(
            (0..n)
                .map(|_| entry("req"))
                .chain((arity < 0).then(|| entry("rest"))),
        ));
    }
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
    // The anonymous `*`, `**` and `&` are written as `method_inspect`
    // writes what `parameters` reports (#2890): `*` as it is, `**` only
    // when nothing stands in front of it, `&` as `...` — and the three
    // alone, which is what `def m(...)` is, as `(...)`.
    let mut anon_rest = false;
    if params.is_rest().is_some() {
        if !params.rest_is_implicit() {
            match named(args_names.get(idx)).map(|id| id.to_string()) {
                Some(name) if name != "*" => parts.push(format!("*{name}")),
                _ => {
                    anon_rest = true;
                    parts.push("*".to_string())
                }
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
    let mut anon_kw_rest = false;
    if params.kw_rest.is_some() {
        match params.kw_rest_name().map(|id| id.to_string()) {
            Some(name) if name != "**" => parts.push(format!("**{name}")),
            _ => {
                anon_kw_rest = true;
                if parts.is_empty() {
                    parts.push("**".to_string());
                }
            }
        }
    }
    if let Some(bn) = params.block_param {
        let s = bn.to_string();
        if !s.is_empty() {
            parts.push(format!("&{s}"));
        } else if anon_rest && anon_kw_rest && parts.len() == 1 {
            return "(...)".to_string();
        } else {
            parts.push("...".to_string());
        }
    }
    format!("({})", parts.join(", "))
}

/// ### Proc#arity
#[monoruby_builtin]
fn proc_arity(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let proc = Proc::new(lfp.self_val());
    Ok(Value::integer(proc_arity_value(globals, &proc)))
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
mod tests;
