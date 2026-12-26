use super::*;
use crate::codegen::jitgen::yielder_escape::YielderUse;

//
// Enumerator class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Enumerator", ENUMERATOR_CLASS, ObjTy::ENUMERATOR);
    globals.store[ENUMERATOR_CLASS].set_alloc_func(enumerator_alloc_func);
    // `Enumerator.new` allocates + dispatches `#initialize`, like
    // `Hash.new` — so a Ruby subclass (`Enumerator::Lazy`) can override
    // `#initialize` with a different arity and still be built by the
    // inherited `new`. Positional args are forwarded verbatim; the
    // 0..1 arity check lives in `Enumerator#initialize`.
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin_sig("new", ENUMERATOR_NEW_SIG).class_method(),
    );
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin_sig("initialize", ENUMERATOR_INITIALIZE_SIG).private(),
    );
    // Same function under a stable private name: `Enumerator::Lazy`'s own
    // constructors need the *Enumerator* initializer even though they
    // override `#initialize`, and Ruby has no way to spell
    // `super` outside the overriding method itself.
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin_sig("__enumerator_init__", ENUMERATOR_INITIALIZE_SIG).private(),
    );
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin_sig("initialize_copy", ENUMERATOR_INITIALIZE_COPY_SIG).private(),
    );
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin_sig("__enum_init_method__", ENUM_INIT_METHOD_SIG).private(),
    );
    // `#with_index` / `#with_object` are Ruby (`builtins/enumerator.rb`):
    // for a source the JIT can see through they call it directly, and
    // come here for every other one.
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin_sig("__with_index", WITH_INDEX_SIG).private(),
    );
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin_sig("__with_object", WITH_OBJECT_SIG).private(),
    );
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin("__direct_source", direct_source, 0).private(),
    );
    globals.define_builtin(
        ENUMERATOR_CLASS,
        builtin("__source_receiver", source_receiver, 0).private(),
    );
    globals.define_builtin_func(ENUMERATOR_CLASS, "next", next, 0);
    globals.define_builtin_func(ENUMERATOR_CLASS, "next_values", next_values, 0);
    globals.define_builtin(ENUMERATOR_CLASS, builtin_sig("each", EACH_SIG));
    globals.define_builtin_func(ENUMERATOR_CLASS, "peek", peek, 0);
    globals.define_builtin_func(ENUMERATOR_CLASS, "peek_values", peek_values, 0);
    globals.define_builtin_func(ENUMERATOR_CLASS, "rewind", rewind, 0);
    globals.define_builtin(ENUMERATOR_CLASS, builtin_sig("feed", FEED_SIG));
    globals.define_builtin_func(ENUMERATOR_CLASS, "size", enumerator_size, 0);
    globals.define_builtin_func(ENUMERATOR_CLASS, "inspect", enumerator_inspect, 0);

    // `Enumerator::Yielder` inherits from `Object` (as in CRuby), NOT `Array`.
    // The yielder object is a plain OBJECT-typed RValue; inheriting `Array`
    // meant inherited methods like `Array#inspect` ran `Value::as_array` on a
    // non-array and aborted the process (e.g. `p` on a value that had leaked a
    // Yielder). Its `<<` / `yield` are defined directly below.
    let object_class = globals[OBJECT_CLASS].get_module();
    globals.define_builtin_class(
        "Yielder",
        YIELDER_CLASS,
        object_class,
        ENUMERATOR_CLASS,
        None::<ObjTy>,
    );
    globals.define_builtin(
        YIELDER_CLASS,
        builtin("initialize", yielder_initialize, 0).private(),
    );
    globals.define_builtin(YIELDER_CLASS, builtin_sig("<<", YIELDER_PUSH_SIG));
    globals.define_builtin(YIELDER_CLASS, builtin_sig("yield", YIELDER_YIELD_SIG));

    let object_class = globals.object_class();
    globals.define_builtin_class(
        "Generator",
        GENERATOR_CLASS,
        object_class,
        ENUMERATOR_CLASS,
        ObjTy::GENERATOR,
    );
    globals.define_builtin(
        GENERATOR_CLASS,
        builtin_sig("new", GENERATOR_NEW_SIG)
            .class_method()
            .effect(Effect::CAPTURE),
    );
    globals.define_builtin(GENERATOR_CLASS, builtin_sig("each", GENERATOR_EACH_SIG));
}

/// Which of the two Enumerators standing behind an
/// `Enumerator::ArithmeticSequence` a builtin of this file works on. The
/// sequence is an Enumerator by class and keeps its own payload
/// (`ObjTy::ARITHMETIC_SEQUENCE`), so what `Enumerator`'s methods need —
/// a source to call, a Fiber to step — is held by a real Enumerator the
/// sequence builds on demand.
#[derive(Clone, Copy)]
enum Backing {
    /// External iteration (`next`, `peek`, …) runs over the sequence's
    /// own `each`.
    Each,
    /// What made the sequence — `1.step(10, 3)`, `(1..3).step(2)` — as
    /// an Enumerator records it (receiver, method, arguments): what
    /// `Enumerator#inspect` and `#size` bound to a sequence report.
    Source,
    /// `with_index`, `with_object` and `each` call what made the
    /// sequence, with a block (`enumerator_block_call`). The sequence's
    /// own `each` walks the same terms and is the one the JIT knows, so
    /// it stands in — except for a beginless sequence, where calling
    /// `Range#step` is what raises `#step iteration for beginless ranges
    /// is meaningless`, and for a sequence whose `each` is no longer the
    /// builtin one (a singleton `each`, a redefinition), which does not
    /// stand for what made the sequence (#2036).
    Iterate,
}

/// What an iterator of `self_val` answers once its block has run
/// through, given what the iteration itself answered: for a sequence
/// iterated over its own `each` (`Backing::Iterate`), the receiver it was
/// made from — `1.step(3).with_index { }` is `1`, the value of
/// `1.step(3) { }`.
fn iteration_result(self_val: Value, res: Value) -> Value {
    if self_val.ty() == Some(ObjTy::ARITHMETIC_SEQUENCE)
        && !self_val.as_arithmetic_sequence_inner().begin().is_nil()
        && let Some(origin) = self_val.as_arithmetic_sequence_inner().receiver()
    {
        origin
    } else {
        res
    }
}

/// The initialized Enumerator `self_val` is, or the one standing behind
/// it when it is an ArithmeticSequence.
fn receiver(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    backing: Backing,
) -> Result<Enumerator> {
    let val = if self_val.ty() == Some(ObjTy::ARITHMETIC_SEQUENCE) {
        let source = match backing {
            Backing::Each => false,
            Backing::Source => true,
            Backing::Iterate => {
                self_val.as_arithmetic_sequence_inner().begin().is_nil()
                    || direct_source_of(globals, self_val) != DirectSource::SequenceEach
            }
        };
        // The sequence builds each on first use and keeps it
        // (`builtins/arithmetic_sequence.rb`, `ArithSeqAux`).
        let builder = if source { "__source_enum" } else { "__enum" };
        match self_val.as_arithmetic_sequence_inner().cached_enum(source) {
            Some(val) => val,
            None => vm.invoke_method_inner(
                globals,
                IdentId::get_id(builder),
                self_val,
                &[],
                None,
                None,
            )?,
        }
    } else {
        self_val
    };
    Enumerator::expect_initialized(val)
}

///
/// ### Enumerator#inspect
///
/// - inspect -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/inspect.html]
///
/// CRuby's `inspect_enumerator`: `#<Enumerator: <recv>:<meth>(<args>)>`,
/// the receiver and the positional arguments through `rb_inspect` —
/// their own `#inspect`, dispatched — under `rb_exec_recursive`, so an
/// enumerator reached again from its own receiver or arguments is
/// `#<Enumerator: ...>`. The class name is the receiver's own (a user
/// subclass shows up as itself), and an `allocate`d-but-not-
/// `initialize`d one reads `#<Enumerator: uninitialized>`.
#[monoruby_builtin]
fn enumerator_inspect(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_in};
    let self_val = lfp.self_val();
    let name = globals
        .store
        .get_class_name(self_val.real_class(&globals.store).id());
    // An ArithmeticSequence reached through `Enumerator#inspect` itself
    // (it has an `inspect` of its own) shows what made it.
    let shown = if self_val.ty() == Some(ObjTy::ARITHMETIC_SEQUENCE) {
        receiver(vm, globals, self_val, Backing::Source)?.into()
    } else {
        self_val
    };
    let e = shown.as_enumerator_inner();
    if !e.is_initialized() {
        return Ok(Value::string_sprintf(format!("#<{name}: uninitialized>")));
    }
    let obj = e.obj;
    let method = e.method;
    let args: Vec<Value> = e.args.iter().copied().collect();
    // The keywords go in as `key: value` with *`to_s`* on both halves
    // (`kwd_append`) — which is why `k: nil` comes out as a bare `k: `
    // and `k: :v` as `k: v`. A keyword hash holding a key that is not a
    // Symbol cannot be written that way at all, so the whole hash goes
    // in as one positional instead.
    let mut kwds: Vec<(Value, Value)> = vec![];
    let mut kw_hash = None;
    if let Some(kw) = &e.kw_args
        && !kw.is_empty()
    {
        if kw.iter().all(|(k, _)| k.try_symbol().is_some()) {
            kwds = kw.iter().collect();
        } else {
            kw_hash = Some(kw.as_val());
        }
    }
    let recursive = Value::string_sprintf(format!("#<{name}: ...>"));
    crate::value::exec_recursive(
        self_val.id(),
        || {
            let resenc = inspect_resenc(globals);
            let mut buf = InspectBuf::new("");
            buf.append_str(&globals.store, &format!("#<{name}: "))?;
            let s = rb_inspect_in(vm, globals, obj, resenc)?;
            buf.append(&globals.store, s.as_rstring_inner())?;
            buf.append_str(&globals.store, &format!(":{method}"))?;
            if !args.is_empty() || !kwds.is_empty() || kw_hash.is_some() {
                buf.cat("(");
                let mut first = true;
                for arg in args.iter().copied().chain(kw_hash) {
                    if !std::mem::take(&mut first) {
                        buf.cat(", ");
                    }
                    let s = rb_inspect_in(vm, globals, arg, resenc)?;
                    buf.append(&globals.store, s.as_rstring_inner())?;
                }
                for (k, v) in &kwds {
                    if !std::mem::take(&mut first) {
                        buf.cat(", ");
                    }
                    let label = format!("{}: ", k.to_s(&globals.store));
                    buf.append_str(&globals.store, &label)?;
                    let s = crate::builtins::encoding::rb_obj_as_string(vm, globals, *v)?;
                    buf.append(&globals.store, s.as_rstring_inner())?;
                }
                buf.cat(")");
            }
            buf.cat(">");
            Ok(buf.into_value())
        },
        recursive,
    )
}

///
/// ### Enumerator#size
///
/// - size -> Integer or Float::INFINITY or nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/size.html]
///
/// Returns the size attached to the Enumerator at construction
/// (`Enumerator.new(size)`, `to_enum(...) { size }`, or one of the
/// builtin iterators that pass it via `generate_enumerator_with_size`).
/// `nil` when no size hint was provided -- there is no method-name
/// dispatch here; each method is responsible for its own size.
#[monoruby_builtin]
fn enumerator_size(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut e = lfp.self_val();
    if e.ty() == Some(ObjTy::ARITHMETIC_SEQUENCE) {
        e = receiver(vm, globals, e, Backing::Source)?.into();
    }
    if e.ty() != Some(ObjTy::ENUMERATOR) {
        return Ok(Value::nil());
    }
    let inner = e.as_enumerator_inner();
    if !inner.is_initialized() {
        return Err(MonorubyErr::argumenterr("uninitialized enumerator"));
    }
    let stored = match inner.size() {
        EnumSize::Unknown => return Ok(Value::nil()),
        EnumSize::Fixed(size) => return Ok(size),
        // A builtin iterator's size: a method of the receiver, as
        // CRuby's is a C function of it (and of the arguments).
        EnumSize::Method(name) => {
            let obj = inner.obj;
            return vm.invoke_method_inner(globals, name, obj, &[], None, None);
        }
        EnumSize::MethodWithArgs(name) => {
            let obj = inner.obj;
            let args = inner.args.clone();
            return vm.invoke_method_inner(globals, name, obj, &args, None, None);
        }
        EnumSize::Given(stored) => stored,
    };
    if let Some(proc) = stored.is_proc() {
        return vm.invoke_proc(globals, &proc, &[]);
    }
    // CRuby calls `size` when it merely *responds to* `call`, not only
    // for a Proc (`enumerator_size`: `rb_respond_to(size, id_call)`).
    if let Some(res) =
        vm.invoke_method_if_exists(globals, IdentId::get_id("call"), stored, &[], None, None)?
    {
        return Ok(res);
    }
    Ok(stored)
}

/// Allocator for `Enumerator` and its subclasses. Produces the
/// uninitialized ENUMERATOR-typed RValue CRuby's `Enumerator.allocate`
/// returns; `#initialize` gives it a source.
pub(crate) extern "C" fn enumerator_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::new_uninit_enumerator(class_id)
}

///
/// ### Enumerator.new
///
/// - new(size=nil) {|y| ... } -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/s/new.html]
///
/// Allocates through the receiver class's allocator and dispatches
/// `#initialize`, so `Enumerator::Lazy.new(obj, size) { … }` runs
/// `Lazy#initialize` and yields a Lazy.
#[monoruby_builtin]
fn enumerator_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let class = lfp.self_val().as_class_id();
    let obj = super::class::call_alloc_func(globals, class)?;
    vm.temp_push(obj);
    let res = vm.invoke_method_inner(
        globals,
        IdentId::INITIALIZE,
        obj,
        &rest,
        lfp.block(),
        None,
    );
    vm.temp_pop();
    res?;
    Ok(obj)
}

///
/// ### Enumerator#initialize
///
/// - initialize(size = nil) {|y| ... } -> self
///
/// Private hook called by `Enumerator.new`. The block becomes the
/// generator body; `size` is kept when it is nil, callable or
/// `Float::INFINITY` and otherwise converted with `to_int`
/// (`convert_to_feasible_size_value`), and resolved lazily by `#size`.
///
/// The order is CRuby's `enumerator_initialize`: the block first
/// (`rb_block_proc()`, so no block is that error whatever the arguments
/// are), then the number of arguments, then the conversion of the size,
/// and the receiver is looked at last.
#[monoruby_builtin]
fn enumerator_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::create_proc_no_block());
    };
    if args.len() > 1 {
        return Err(MonorubyErr::wrong_number_of_arg_range(args.len(), 0..=1));
    }
    let arg0 = args.first().copied();
    let proc = vm.generate_proc(globals, bh, pc)?;
    vm.temp_push(proc.into());
    let size = match arg0.filter(|v| !v.is_nil()) {
        Some(v) => Some(feasible_size(vm, globals, v)),
        None => None,
    };
    vm.temp_pop();
    let size = size.transpose()?;
    let mut self_val = lfp.self_val();
    if self_val.is_frozen() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, self_val));
    }
    if self_val.ty() != Some(ObjTy::ENUMERATOR) {
        return Err(MonorubyErr::typeerr("not an Enumerator"));
    }
    let obj = Value::new_generator(proc);
    self_val.as_enumerator_inner_mut().initialize(
        obj,
        IdentId::EACH,
        pc,
        vec![],
        None,
        size.into(),
    );
    Ok(self_val)
}

/// CRuby's `convert_to_feasible_size_value`: a size that answers `call`
/// or is `Float::INFINITY` stays as it is, anything else is `rb_to_int`
/// (`Enumerator.new(3.7)` is 3, `Enumerator.new("x")` a TypeError).
fn feasible_size(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    // A fixnum, and a Proc (which answers `call`), are kept without
    // asking.
    if v.is_fixnum() || v.is_proc().is_some() {
        return Ok(v);
    }
    let call = Value::symbol(IdentId::get_id("call"));
    if vm
        .invoke_method_inner(globals, IdentId::RESPOND_TO_, v, &[call], None, None)?
        .as_bool()
    {
        return Ok(v);
    }
    if v.try_float() == Some(f64::INFINITY) {
        return Ok(v);
    }
    v.coerce_to_int(vm, globals)
}

/// External iteration changes the Enumerator's state, so `next`, `peek`,
/// `rewind`, `feed` and their `_values` forms refuse a frozen receiver
/// (`rb_check_frozen` in enumerator.c, #2708).
fn check_not_frozen(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<()> {
    let self_val = lfp.self_val();
    if !self_val.is_frozen() {
        return Ok(());
    }
    // The receiver's own `inspect`: a Lazy and an arithmetic sequence
    // have one in Ruby.
    let inspect = super::encoding::rb_inspect(vm, globals, self_val)?;
    Err(MonorubyErr::new(
        MonorubyErrKind::Frozen(Some(self_val)),
        format!(
            "can't modify frozen {}: {}",
            self_val.get_real_class_name(&globals.store),
            String::from_utf8_lossy(inspect.as_rstring_inner().as_bytes()),
        ),
    )
    .quoting(&globals.store, self_val))
}

///
/// ### Enumerator#next
///
/// - next -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/next.html]
#[monoruby_builtin]
fn next(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    check_not_frozen(vm, globals, lfp)?;
    let mut e = receiver(vm, globals, lfp.self_val(), Backing::Each)?;
    e.next(vm, globals)
}

///
/// ### Enumerator#next_values
///
/// - next_values -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/next_values.html]
#[monoruby_builtin]
fn next_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    check_not_frozen(vm, globals, lfp)?;
    let mut e = receiver(vm, globals, lfp.self_val(), Backing::Each)?;
    Ok(e.next_values(vm, globals)?.into())
}

///
/// ### Enumerator#each
///
/// - each {...} -> object
/// - each -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/each.html]
#[monoruby_builtin]
fn each(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[rest] extra: Array,
) -> Result<Value> {
    let self_val = receiver(vm, globals, lfp.self_val(), Backing::Iterate)?;
    let Some(bh) = lfp.block() else {
        if extra.len() == 0 {
            // The receiver itself: an arithmetic sequence, not the
            // Enumerator standing behind it.
            return Ok(lfp.self_val());
        }
        // `e.each(*args)` without a block hands back a *new* enumerator
        // carrying the extra arguments, of unknown size (CRuby's
        // `enumerator_each`: `e->size = Qnil; e->size_fn = 0`).
        let args: Vec<Value> = self_val.args.iter().chain(extra.iter()).copied().collect();
        return vm.generate_enumerator_inner(
            lfp.self_val().real_class(&globals.store).id(),
            self_val.method,
            self_val.obj,
            args,
            None,
            pc,
            EnumSize::Unknown,
        );
    };

    // Internal iteration: re-invoke the source method with the caller's
    // own block, exactly as CRuby's `enumerator_block_call` does
    // (`rb_block_call_kw(e->obj, e->meth, ...)`). Only external
    // iteration (`#next` / `#peek`) needs to suspend the producer, and
    // that is the one place a fiber is created — see `Enumerator::next`.
    // Driving one here too would run the source on a separate stack,
    // detaching it from the caller's backtrace and `ensure` unwinding.

    // Record the user block's arity so a predicate-consuming method
    // driven through its no-block enumerator (e.g. `Set#divide`, which
    // only receives the internal yielder proc as its block) can pick
    // the right mode from the real arity.
    let blk_arity = vm
        .get_block_data(globals, bh)?
        .func_id()
        .map(|fid| globals[fid].arity())
        .unwrap_or(-1);
    // `e.each(*args)` appends `args` to the ones captured at construction
    // (CRuby's `enumerator_block_call`: `argc ? ... : e->args`).
    let args: Vec<Value> = if extra.len() == 0 {
        self_val.args.to_vec()
    } else {
        self_val
            .args
            .iter()
            .chain(extra.iter())
            .copied()
            .collect()
    };
    globals.push_enum_block_arity(blk_arity);
    let res = vm.invoke_method_inner(
        globals,
        self_val.method,
        self_val.obj,
        &args,
        Some(bh),
        self_val.kw_args,
    );
    globals.pop_enum_block_arity();
    Ok(iteration_result(lfp.self_val(), res?))
}

///
/// ### Enumerator#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// The second half of `dup` / `clone`: the copy arrives uninitialized and
/// takes `orig`'s source here, CRuby's `enumerator_init_copy`. An
/// uninitialized original is `ArgumentError`, and one whose external
/// iteration is part way through cannot be copied — its fiber is an
/// execution context — so `TypeError: can't copy execution context`
/// (#1624).
#[monoruby_builtin]
fn enumerator_initialize_copy(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    orig: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    if orig.id() == self_val.id() {
        return Ok(self_val);
    }
    if self_val.is_frozen() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, self_val));
    }
    if self_val.ty() != Some(ObjTy::ENUMERATOR)
        || orig.ty() != Some(ObjTy::ENUMERATOR)
        || self_val.real_class(&globals.store).id() != orig.real_class(&globals.store).id()
    {
        return Err(MonorubyErr::typeerr(
            "initialize_copy should take same class object",
        ));
    }
    let src = orig.as_enumerator_inner();
    if !src.is_initialized() {
        return Err(MonorubyErr::argumenterr("uninitialized enumerator"));
    }
    if src.has_execution_context() {
        return Err(MonorubyErr::typeerr("can't copy execution context"));
    }
    self_val.as_enumerator_inner_mut().copy_from(src);
    Ok(self_val)
}

///
/// ### Enumerator#__enum_init_method__
///
/// - __enum_init_method__(obj, meth, args, size) -> self
///
/// The "wrap a method call" form of `enumerator_init` (what `to_enum`
/// builds), exposed privately so `Enumerator::Lazy#to_enum` can produce a
/// Lazy that re-dispatches `obj.meth(*args, &block)` on every `#each` —
/// exactly CRuby's `lazy_to_enum_i`. `size` is stored verbatim (nil /
/// Integer / Float / Proc) and resolved lazily by `#size`.
#[monoruby_builtin]
fn enum_init_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    obj: Value,
    arg1: Value,
    arg2: Value,
    arg3: Option<Value>,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    if self_val.ty() != Some(ObjTy::ENUMERATOR) {
        return Err(MonorubyErr::typeerr("not an Enumerator"));
    }
    if self_val.is_frozen() {
        return Err(MonorubyErr::frozenerr(format!(
            "can't modify frozen {}",
            self_val.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, self_val));
    }
    let method = arg1.expect_symbol_or_to_str(vm, globals)?;
    let args: Vec<Value> = arg2.as_array().iter().copied().collect();
    let size = arg3.filter(|v| !v.is_nil());
    self_val
        .as_enumerator_inner_mut()
        .initialize(obj, method, pc, args, None, size.into());
    Ok(self_val)
}

///
/// ### Enumerator#__with_index
///
/// - __with_index(offset) {|(*args), idx| ... } -> object
///
/// `Enumerator#with_index` with a block, for a source
/// `Enumerator#__direct_source` does not know: the source runs with a
/// native adapter block (`enum_adapter_call`). `offset` is the Integer
/// the Ruby half made of its argument.
#[monoruby_builtin]
fn with_index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    offset: Value,
) -> Result<Value> {
    let self_val = receiver(vm, globals, lfp.self_val(), Backing::Iterate)?;
    expect_enumerator_payload(&self_val)?;
    let bh = lfp.expect_block()?;
    let res = enum_adapter_call(
        vm,
        globals,
        self_val,
        bh,
        offset,
        WITH_INDEX_ADAPTER_FUNCID,
        pc,
    )?;
    Ok(iteration_result(lfp.self_val(), res))
}

///
/// ### Enumerator#__with_object
///
/// - __with_object(memo) {|(*args), memo| ... } -> memo
///
/// `Enumerator#with_object` with a block, as [`with_index`] is to
/// `#with_index`.
#[monoruby_builtin]
fn with_object(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    memo: Value,
) -> Result<Value> {
    let self_val = receiver(vm, globals, lfp.self_val(), Backing::Iterate)?;
    expect_enumerator_payload(&self_val)?;
    let bh = lfp.expect_block()?;
    enum_adapter_call(
        vm,
        globals,
        self_val,
        bh,
        memo,
        WITH_OBJECT_ADAPTER_FUNCID,
        pc,
    )?;
    // CRuby returns the memo, not the source's return value.
    Ok(memo)
}

/// The entry points of `Enumerator::Chain#each` / `Product#each` that
/// their inherited Enumerator payload calls (`builtins/enumerable.rb`,
/// `builtins/enumerator.rb`): what tells the two from an Enumerator
/// proper.
const CHAIN_EACH: &str = "__chain_each";
const PRODUCT_EACH: &str = "__product_each";

/// Whether `obj` is an `Enumerator::Chain` (`rb_obj_is_kind_of(obj,
/// rb_cEnumChain)`).
pub(crate) fn is_enum_chain(obj: Value) -> bool {
    obj.ty() == Some(ObjTy::ENUMERATOR)
        && obj.as_enumerator_inner().method == IdentId::get_id(CHAIN_EACH)
}

/// CRuby's `enumerator_ptr` for `#with_index` / `#with_object` (and
/// `#each_with_index` / `#each_with_object`) with a block: a Chain or a
/// Product is an Enumerator by class but its data is not an enumerator's,
/// so these raise (issue #2038).
fn expect_enumerator_payload(e: &Enumerator) -> Result<()> {
    let name = if e.method == IdentId::get_id(CHAIN_EACH) {
        "chain"
    } else if e.method == IdentId::get_id(PRODUCT_EACH) {
        "product"
    } else {
        return Ok(());
    };
    Err(MonorubyErr::typeerr(format!(
        "wrong argument type {name} (expected enumerator)"
    )))
}

/// What `Enumerator#__direct_source` answers: the builtin iterator the
/// enumerator's source resolves to, as the Ruby half of `#with_index` /
/// `#with_object` reads it (`builtins/enumerator.rb`). The order is that
/// of `Store::record_enum_direct_sources`.
#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(i64)]
enum DirectSource {
    /// Anything else: the native adapter runs it.
    None = 0,
    /// `Array#each` on an Array.
    ArrayEach = 1,
    /// `Array#map` (or `#collect`) on an Array.
    ArrayMap = 2,
    /// `ArithmeticSequence#each`, the receiver being the sequence itself.
    SequenceEach = 3,
}

///
/// ### Enumerator#__direct_source
///
/// - __direct_source -> Integer
///
/// Whether iterating this enumerator is one of the builtin iterators
/// written in Ruby that yield exactly one value at a time, called with
/// no argument — a [`DirectSource`] as an Integer. `#with_index` then
/// calls that method on `__source_receiver` with a block of its own, a
/// call the JIT inlines together with the block, instead of running the
/// source with the native adapter, which costs two calls through the
/// interpreter's generic paths per element (#2020).
///
/// The method is looked up on the receiver as the call will look it up,
/// and only the builtin definition counts: one the program redefined, or
/// overrode in a subclass or a singleton class, may yield several values,
/// which the adapter packs into an Array and a one-parameter block would
/// truncate.
#[monoruby_builtin]
fn direct_source(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::integer(direct_source_of(globals, lfp.self_val()) as i64))
}

fn direct_source_of(globals: &Globals, self_val: Value) -> DirectSource {
    let (obj, method, wanted) = match self_val.ty() {
        // What `receiver(.., Backing::Iterate)` iterates for a sequence
        // with a begin: the sequence's own `each`.
        Some(ObjTy::ARITHMETIC_SEQUENCE) => {
            if self_val.as_arithmetic_sequence_inner().begin().is_nil() {
                return DirectSource::None;
            }
            (self_val, IdentId::EACH, &[DirectSource::SequenceEach][..])
        }
        Some(ObjTy::ENUMERATOR) => {
            let e = self_val.as_enumerator_inner();
            if !e.is_initialized()
                || !e.args.is_empty()
                || e.kw_args.is_some_and(|kw| !kw.is_empty())
                || !e.obj.is_array_ty()
            {
                return DirectSource::None;
            }
            (
                e.obj,
                e.method,
                &[DirectSource::ArrayEach, DirectSource::ArrayMap][..],
            )
        }
        _ => return DirectSource::None,
    };
    let store = &globals.store;
    let Some(entry) = store.check_method_for_class(obj.class(), method) else {
        return DirectSource::None;
    };
    // The Ruby half calls it with an explicit receiver.
    if !entry.is_public() {
        return DirectSource::None;
    }
    let Some(fid) = entry.func_id() else {
        return DirectSource::None;
    };
    wanted
        .iter()
        .copied()
        .find(|kind| store.enum_direct_source(*kind as usize - 1) == Some(fid))
        .unwrap_or(DirectSource::None)
}

///
/// ### Enumerator#__source_receiver
///
/// - __source_receiver -> object
///
/// The object the enumerator iterates, for a source `__direct_source`
/// recognized.
#[monoruby_builtin]
fn source_receiver(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if self_val.ty() != Some(ObjTy::ENUMERATOR) {
        return Ok(self_val);
    }
    Ok(Enumerator::expect_initialized(self_val)?.obj)
}

/// Run the enumerator's source with a *native* adapter block
/// (`adapter_fid`) that carries `state` and forwards to the user's
/// block — CRuby's `enumerator_block_call(obj, enumerator_with_index_i,
/// memo)` shape. No fiber: only external iteration needs to suspend the
/// producer.
///
/// `state` rides on the adapter proc's `outer_lfp` self as a
/// single-element Array (mutable, so `#with_index` can bump its
/// counter); that same Array keys the user block parked on the
/// executor, which keeps nesting correct.
fn enum_adapter_call(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Enumerator,
    bh: BlockHandler,
    state: Value,
    adapter_fid: FuncId,
    pc: BytecodePtr,
) -> Result<Value> {
    // The adapter's state rides on the proc's `outer_lfp` self as a
    // two-slot Array: `[running index / memo, user block]`. Parking the
    // block *in the state* rather than on an executor-side stack keeps
    // the adapter self-contained, so it still works when it outlives
    // this call — `enum.chunk.with_index { … }` hands the adapter to a
    // method that only stores it and iterates later.
    let block: Value = vm.generate_proc(globals, bh, pc)?.into();
    let state = Value::array2(state, block);
    vm.temp_push(state);
    let outer = Lfp::dummy_heap_frame_with_self(state);
    let adapter: Value = Proc::from_outer(outer, adapter_fid, pc).into();
    vm.temp_push(adapter);
    let res = vm.invoke_method_inner(
        globals,
        self_val.method,
        self_val.obj,
        &self_val.args,
        Some(BlockHandler::new(adapter)),
        self_val.kw_args,
    );
    vm.temp_pop();
    vm.temp_pop();
    res
}

///
/// ### Enumerator#peek
///
/// - peek -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/peek.html]
#[monoruby_builtin]
fn peek(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    check_not_frozen(vm, globals, lfp)?;
    let mut e = receiver(vm, globals, lfp.self_val(), Backing::Each)?;
    e.peek(vm, globals)
}

///
/// ### Enumerator#peek_values
///
/// - peek_values -> array
///
/// Like `peek`, but always returns the next yield as an Array (a
/// single-arg yield becomes `[v]`, a multi-arg yield stays
/// `[a, b, ...]`) and does not advance the position.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/peek_values.html]
#[monoruby_builtin]
fn peek_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    check_not_frozen(vm, globals, lfp)?;
    let mut e = receiver(vm, globals, lfp.self_val(), Backing::Each)?;
    Ok(e.peek_values(vm, globals)?.into())
}

///
/// ### Enumerator#rewind
///
/// - rewind -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/rewind.html]
#[monoruby_builtin]
fn rewind(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    check_not_frozen(vm, globals, lfp)?;
    let mut e = receiver(vm, globals, lfp.self_val(), Backing::Each)?;
    // CRuby's `enumerator_rewind` first asks the source to rewind, if it
    // knows how (`rb_check_funcall(e->obj, id_rewind, 0, 0)`), then drops
    // the external-iteration state.
    // The Enumerator behind an arithmetic sequence iterates the sequence
    // itself, whose `rewind` is this very method.
    let obj = e.obj;
    if obj.id() != lfp.self_val().id() {
        vm.invoke_method_if_exists(globals, IdentId::get_id("rewind"), obj, &[], None, None)?;
    }
    e.rewind_external();
    // `rewind` answers its receiver — the sequence, not the Enumerator
    // behind it.
    Ok(lfp.self_val())
}

///
/// ### Enumerator#feed
///
/// - feed(obj) -> nil
///
/// Sets the value the producer's pending `yield` returns when the
/// enumerator is next advanced. Raises TypeError if a value is already
/// parked (i.e. `#feed` called twice without the producer consuming it).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator/i/feed.html]
#[monoruby_builtin]
fn feed(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    check_not_frozen(vm, globals, lfp)?;
    let mut e = receiver(vm, globals, lfp.self_val(), Backing::Each)?;
    e.set_feed(arg0)?;
    Ok(Value::nil())
}

///
/// ### Enumerator::Yielder#<<
///
/// - self << object -> ()
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator=3a=3aYielder/i/=3c=3c.html]
#[monoruby_builtin]
fn yielder_push(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // `<<` takes exactly one value, so it always yields exactly one.
    let self_val = lfp.self_val();
    yielder_call(vm, globals, self_val, &[arg0], None)?;
    // CRuby's `yielder_yield_push` returns the yielder so `y << 1 << 2`
    // chains; the consumer block's value is only surfaced by `#yield`.
    Ok(self_val)
}

///
/// ### Enumerator::Yielder#yield
///
/// - yield(*object) -> ()
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerator=3a=3aYielder/i/yield.html]
#[monoruby_builtin]
fn yielder_yield(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    // `yield` forwards its arguments verbatim: `Enumerator#each`
    // reproduces the source yield exactly, it does not pack.
    //   `y.yield`      -> block called with no args
    //   `y.yield 1, 2` -> block called with two args
    // Packing into a single value (`rb_enum_values_pack`) is the job of
    // the `Enumerable` methods that consume the yield, not of the
    // yielder — see monoruby/builtins/enumerable.rb.
    // Keywords stay keywords (CRuby: `RB_PASS_CALLED_KEYWORDS`); the
    // block's own parameters decide what becomes of them.
    let kw = kw
        .filter(|v| v.ty() == Some(ObjTy::HASH))
        .map(Hashmap::new)
        .filter(|h| !h.inner().is_empty());
    yielder_call(vm, globals, lfp.self_val(), args, kw)
}

/// The hidden slot of a Yielder with a block of its own, as a Proc (the
/// `proc` field of CRuby's `struct yielder`): one made by
/// `Yielder.new { }`, or by a `Generator#each` it may outlive.
fn yielder_proc_slot() -> IdentId {
    IdentId::get_id("/__proc")
}

///
/// ### Enumerator::Yielder#initialize
///
/// - new {|*args| ... } -> Enumerator::Yielder
///
/// CRuby's `yielder_initialize`: `rb_need_block`, and the block is what
/// `<<` / `yield` / `to_proc` call from then on.
#[monoruby_builtin]
fn yielder_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let proc = vm.generate_proc(globals, bh, pc)?;
    let self_val = lfp.self_val();
    set_yielder_block(globals, self_val, proc.into());
    Ok(self_val)
}

/// Give *yielder* the block it calls: a Proc, or `nil` for the one a
/// `Generator#each` without a block makes.
fn set_yielder_block(globals: &mut Globals, mut yielder: Value, block: Value) {
    let id = globals
        .store
        .get_ivar_id(yielder.class(), yielder_proc_slot());
    // A field of the C struct in CRuby: written on a frozen Yielder too.
    yielder.rvalue_mut().set_ivar_by_ivarid(id, block);
}

/// Hand `args` to the block of the `Generator#each` call this yielder
/// belongs to while that runs, or to the block the yielder has of its own
/// (`Yielder.new { }`, and see `generator_each`).
fn yielder_call(
    vm: &mut Executor,
    globals: &mut Globals,
    yielder: Value,
    args: &[Value],
    kw: Option<Hashmap>,
) -> Result<Value> {
    if let Some(data) = vm.adapter_block(yielder) {
        // `each` without a block: CRuby's yielder is `rb_yield`.
        let data = data.ok_or_else(MonorubyErr::need_block)?;
        return match kw {
            None => vm.invoke_block(globals, &data, args),
            Some(_) => vm.invoke_block_kw(globals, &data, args, kw),
        };
    }
    match globals.store.get_ivar(yielder, yielder_proc_slot()) {
        Some(proc) if let Some(proc) = proc.is_proc() => {
            vm.invoke_proc_with_block(globals, &proc, args, None, kw)
        }
        Some(none) if none.is_nil() => Err(MonorubyErr::need_block()),
        // `Yielder.allocate`.
        _ => Err(MonorubyErr::argumenterr("uninitialized yielder")),
    }
}

///
///
/// ### Generator.new
///
/// - new() {|y| ... } -> Enumerator::Generator
/// - new(proc) -> Enumerator::Generator
///
/// CRuby's `generator_initialize`: without an argument the block is the
/// body, with one the argument is, and it has to be a Proc (a block
/// given next to it is not used).
#[monoruby_builtin]
fn generator_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[variadic] args: &[Value],
) -> Result<Value> {
    let proc = match args {
        [] => {
            let bh = lfp.expect_block()?;
            vm.generate_proc(globals, bh, pc)?
        }
        [body] => {
            let Some(proc) = body.is_proc() else {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong argument type {} (expected Proc)",
                    body.get_real_class_name(&globals.store)
                ))
                .quoting(&globals.store, *body));
            };
            if lfp.block().is_some() {
                vm.ruby_warn_caller(globals, "warning: given block not used")?;
            }
            proc
        }
        _ => return Err(MonorubyErr::wrong_number_of_arg(1, args.len())),
    };
    Ok(Value::new_generator(proc))
}

///
/// ### Generator#each
///
/// - each {...} -> object
///
#[monoruby_builtin]
fn generator_each(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let self_val = Generator::new(lfp.self_val());
    // Run the generator body *directly* on the caller's stack, handing
    // it a Yielder bound to this call's block — the same shape as
    // CRuby's `generator_each` (`rb_proc_call` + `yielder_new`).
    // Suspending the body is only needed for external iteration
    // (`#next` / `#peek`), and that fiber is created by the enumerator,
    // one level up; driving one here as well would nest a second fiber
    // under every `#each`, cut the generator body off from the caller's
    // backtrace and `ensure` handling, and cost two extra context
    // switches per element.
    //
    // CRuby's yielder holds a Proc of this call's block, and so outlives
    // the call. Making one costs a heap copy of the caller's frame, so it
    // is made only for a body that may let the yielder go: up front if it
    // may put it anywhere, and once the body has returned if only its value
    // may be the yielder (`YielderUse`).
    let body = self_val.body();
    let yielder_use = globals.store.yielder_use(body.func_id());
    // A body that never uses its yielder needs no block.
    let (data, proc) = match lfp.block() {
        Some(bh) if yielder_use == YielderUse::Escapes => {
            let proc = keep_block(vm, globals, bh, pc)?;
            (Some(ProcData::from_proc(&proc)), Some(proc.into()))
        }
        Some(bh) => (Some(vm.get_block_data(globals, bh)?), None),
        None => (None, Some(Value::nil())),
    };
    let yielder = Value::yielder_object();
    vm.temp_push(yielder);
    if let Some(proc) = proc {
        set_yielder_block(globals, yielder, proc);
    }
    vm.push_adapter_block(yielder, data);
    let body = ProcData::from_proc(&body);
    // `g.each(*args)` calls the body as `body.(yielder, *args)` (CRuby's
    // `generator_each`). `Enumerator::Lazy`'s head stage relies on this to
    // pass `#force`'s arguments through to the source's `each`.
    let mut block_args = vec![yielder];
    block_args.extend(rest.iter().copied());
    let mut res = vm.invoke_block(globals, &body, &block_args);
    vm.pop_adapter_block();
    if yielder_use == YielderUse::Returned
        && res.as_ref().is_ok_and(|v| v.id() == yielder.id())
        && let Some(bh) = lfp.block()
        && generator_value_used(vm, globals)
    {
        match keep_block(vm, globals, bh, pc) {
            Ok(proc) => set_yielder_block(globals, yielder, proc.into()),
            Err(err) => res = Err(err),
        }
    }
    vm.temp_pop();
    res
}

/// A Proc of *bh*, the block of the running `Generator#each`, for its
/// yielder to call after it.
fn keep_block(
    vm: &mut Executor,
    globals: &mut Globals,
    bh: BlockHandler,
    pc: BytecodePtr,
) -> Result<Proc> {
    vm.keep_adapter_blocks(globals, pc, |globals, yielder, proc| {
        if globals
            .store
            .get_ivar(yielder, yielder_proc_slot())
            .is_none()
        {
            set_yielder_block(globals, yielder, proc.into());
        }
    })?;
    vm.generate_proc(globals, bh, pc)
}

/// Whether someone may read what the running `Generator#each` answers: not
/// if it ends up, handed on by the callers, as the value of a call that is
/// a statement of its own.
fn generator_value_used(vm: &Executor, globals: &Globals) -> bool {
    let mut cfp = vm.cfp();
    while let Some(prev) = cfp.prev() {
        let caller = prev.lfp().func_id();
        // `Enumerator#each` answers what `Generator#each` does, which
        // answers what the body does.
        if !globals.store.is_generator_each(caller) && !globals.store.is_enumerator_each(caller) {
            let Some((_, callid)) = crate::codegen::runtime::entered_by(globals, cfp) else {
                // A native caller may do anything with it.
                return true;
            };
            let Some(dst) = globals.store[callid].dst else {
                return false;
            };
            // `def m = e.each { }`, `Enumerator.new { |y| e.each { } }`
            if !globals.store.is_tail_call(caller, callid, dst) {
                return true;
            }
        }
        cfp = prev;
    }
    true
}

#[cfg(test)]
mod tests;
