use super::*;

//
// Exception class
//

pub(super) fn init(globals: &mut Globals) {
    let exception_class =
        globals.define_builtin_class_under_obj("Exception", EXCEPTION_CLASS, ObjTy::EXCEPTION);
    // No class-level `new` here: `Exception.new` resolves to the generic
    // `Class#new` (builtins/class.rb) — allocate via `exception_alloc_func`
    // (which seeds the message with the class name), then dispatch
    // `#initialize`. Routing through the one true dispatch path keeps
    // subclass-overridden `initialize` (positional *and* keyword
    // arguments) working, e.g. ActiveRecord::StatementInvalid's
    // `initialize(message, sql:, binds:, connection_pool:)`. The
    // `Exception.exception` alias is defined in builtins/exception.rb.
    globals.store[EXCEPTION_CLASS].set_alloc_func(exception_alloc_func);

    let standarderr = globals.define_class("StandardError", exception_class, OBJECT_CLASS);

    // FatalError — raised when a Rust panic is caught at an `extern "C"`
    // boundary. Inherits directly from Exception (not StandardError) so a
    // bare `rescue` clause does not catch it; the runtime additionally
    // prevents `rescue Exception` / `rescue => e` from catching it.
    globals.define_builtin_exception_class("FatalError", FATAL_ERROR_CLASS, exception_class);
    // `fatal` — CRuby's class of the deadlock error ("No live threads
    // left. Deadlock?"). An ordinary exception (`rescue Exception`
    // catches it), but no constant names it.
    globals.define_builtin_unbound_exception_class("fatal", FATAL_CLASS, exception_class);

    let system_exit = globals.define_builtin_exception_class(
        "SystemExit",
        SYSTEM_EXIT_ERROR_CLASS,
        exception_class,
    );
    let system_exit_id = system_exit.id();
    globals.define_builtin_func_rest(system_exit_id, "initialize", system_exit_initialize);
    globals.define_builtin_func(system_exit_id, "status", system_exit_status, 0);
    globals.define_builtin_func(system_exit_id, "success?", system_exit_success_p, 0);

    // These all inherit directly from `Exception`, not `StandardError`, so a
    // bare `rescue` (== `rescue StandardError`) does not catch them — matching
    // CRuby's hierarchy.
    globals.define_builtin_exception_class("NoMemoryError", NO_MEMORY_ERROR_CLASS, exception_class);
    globals.define_class("SecurityError", exception_class, OBJECT_CLASS);
    // `SystemStackError` is raised on stack overflow.
    globals.define_class("SystemStackError", exception_class, OBJECT_CLASS);
    let signal_exception = globals.define_builtin_exception_class(
        "SignalException",
        SIGNAL_EXCEPTION_CLASS,
        exception_class,
    );
    // `Interrupt` is the Ruby class raised on SIGINT (Ctrl-C). It is a
    // subclass of SignalException — `rescue SignalException` catches it
    // but a bare `rescue` (StandardError) does not.
    globals.define_builtin_exception_class("Interrupt", INTERRUPT_CLASS, signal_exception);

    // `ScriptError` (and its `LoadError` / `SyntaxError` /
    // `NotImplementedError` subclasses) inherits directly from `Exception`.
    let scripterr = globals.define_class("ScriptError", exception_class, OBJECT_CLASS);
    let loaderr = globals.define_builtin_exception_class("LoadError", LOAD_ERROR_CLASS, scripterr);
    globals.define_builtin_func(loaderr.id(), "path", loaderror_path, 0);
    globals.define_builtin_exception_class("SyntaxError", SYNTAX_ERROR_CLASS, scripterr);
    // `SyntaxError#path` — the source file the error was raised in.
    globals.define_builtin_func(SYNTAX_ERROR_CLASS, "path", loaderror_path, 0);
    globals.define_builtin_exception_class(
        "NotImplementedError",
        UNIMPLEMENTED_ERROR_CLASS,
        scripterr,
    );

    let argerr =
        globals.define_builtin_exception_class("ArgumentError", ARGUMENTS_ERROR_CLASS, standarderr);
    let uncaught_throw = globals.define_class("UncaughtThrowError", argerr, OBJECT_CLASS);
    globals.define_builtin_func(uncaught_throw.id(), "tag", uncaught_throw_tag, 0);
    globals.define_builtin_func(uncaught_throw.id(), "value", uncaught_throw_value, 0);
    globals.define_class("EncodingError", standarderr, OBJECT_CLASS);
    globals.define_builtin_exception_class("FiberError", FIBER_ERROR_CLASS, standarderr);
    let ioerr = globals.define_builtin_exception_class("IOError", IO_ERROR_CLASS, standarderr);
    globals.define_class("EOFError", ioerr, OBJECT_CLASS);

    let indexerr =
        globals.define_builtin_exception_class("IndexError", INDEX_ERROR_CLASS, standarderr);
    let keyerr = globals.define_builtin_exception_class("KeyError", KEY_ERROR_CLASS, indexerr);
    globals.define_builtin_func(keyerr.id(), "receiver", keyerror_receiver, 0);
    globals.define_builtin_func(keyerr.id(), "key", keyerror_key, 0);
    let stopiter =
        globals.define_builtin_exception_class("StopIteration", STOP_ITERATION_CLASS, indexerr);
    // `Queue#close` + pop on an empty closed queue. Subclass of
    // StopIteration so `loop { q.pop }` terminates cleanly.
    globals.define_class("ClosedQueueError", stopiter, OBJECT_CLASS);
    // `StopIteration#result` — the iterated method's return value.
    globals.define_builtin_func(STOP_ITERATION_CLASS, "result", stopiteration_result, 0);

    globals.define_builtin_exception_class("LocalJumpError", LOCAL_JUMP_ERROR_CLASS, standarderr);
    globals.define_builtin_func(LOCAL_JUMP_ERROR_CLASS, "exit_value", localjump_exit_value, 0);
    globals.define_builtin_func(LOCAL_JUMP_ERROR_CLASS, "reason", localjump_reason, 0);

    let nameerr =
        globals.define_builtin_exception_class("NameError", NAME_ERROR_CLASS, standarderr);
    globals.define_builtin_func(NAME_ERROR_CLASS, "name", nameerr_name, 0);
    // `NameError#receiver` (inherited by NoMethodError).
    globals.define_builtin_func(NAME_ERROR_CLASS, "receiver", exc_receiver, 0);
    globals.define_builtin_func_with_kw(
        NAME_ERROR_CLASS,
        "initialize",
        nameerr_initialize,
        0,
        3,
        false,
        &["receiver"],
        false,
    );
    globals.define_builtin_class_func(NAME_ERROR_CLASS, "__showing", nameerr_showing, 4);
    globals.define_builtin_func(
        NAME_ERROR_CLASS,
        "local_variables",
        nameerr_local_variables,
        0,
    );
    globals.define_builtin_exception_class("NoMethodError", NO_METHOD_ERROR_CLASS, nameerr);
    globals.define_builtin_func_with_kw(
        NO_METHOD_ERROR_CLASS,
        "initialize",
        nomethoderr_initialize,
        0,
        4,
        false,
        &["receiver"],
        false,
    );
    globals.define_builtin_func(NO_METHOD_ERROR_CLASS, "args", nomethoderr_args, 0);
    globals.define_builtin_func(
        NO_METHOD_ERROR_CLASS,
        "private_call?",
        nomethoderr_private_call,
        0,
    );

    let runtimeerr =
        globals.define_builtin_exception_class("RuntimeError", RUNTIME_ERROR_CLASS, standarderr);
    globals.define_builtin_exception_class("FrozenError", FROZEN_ERROR_CLASS, runtimeerr);
    // `FrozenError#receiver` — the frozen object that was modified.
    globals.define_builtin_func(FROZEN_ERROR_CLASS, "receiver", exc_receiver, 0);

    globals.define_builtin_exception_class("RangeError", RANGE_ERROR_CLASS, standarderr);
    globals.define_builtin_exception_class("RegexpError", REGEX_ERROR_CLASS, standarderr);
    globals.define_class("SystemCallError", standarderr, OBJECT_CLASS);
    globals.define_builtin_exception_class("TypeError", TYPE_ERROR_CLASS, standarderr);
    globals.define_builtin_exception_class(
        "ZeroDivisionError",
        ZERO_DIVISION_ERROR_CLASS,
        standarderr,
    );

    // `Exception#initialize(message = nil)` (`rb_check_arity(argc, 0, 1)`,
    // a keyword Hash counting as an argument); the `receiver:` / `key:`
    // keywords are FrozenError's and KeyError's own (#2031).
    globals.define_builtin_func_with(EXCEPTION_CLASS, "initialize", initialize, 0, 1, false);
    globals.define_builtin_func_with_kw(
        KEY_ERROR_CLASS,
        "initialize",
        keyerror_initialize,
        0,
        1,
        false,
        &["receiver", "key"],
        false,
    );
    globals.define_builtin_func_with_kw(
        FROZEN_ERROR_CLASS,
        "initialize",
        frozenerror_initialize,
        0,
        1,
        false,
        &["receiver"],
        false,
    );
    globals.define_builtin_func(EXCEPTION_CLASS, "message", message, 0);
    globals.define_builtin_func(EXCEPTION_CLASS, "to_s", to_s, 0);
    globals.define_builtin_func(EXCEPTION_CLASS, "backtrace", backtrace, 0);
    globals.define_builtin_func(EXCEPTION_CLASS, "__raise_backtrace", raise_backtrace, 0);
    globals.define_builtin_func(
        EXCEPTION_CLASS,
        "__raise_backtrace_sites",
        raise_backtrace_sites,
        0,
    );
    globals.define_private_builtin_func(EXCEPTION_CLASS, "__mesg", mesg, 0);
    globals.define_builtin_func(EXCEPTION_CLASS, "set_backtrace", set_backtrace, 1);
    // Internal alias: `startup.rb` redefines `set_backtrace` with a Ruby
    // wrapper that also accepts `Thread::Backtrace::Location` arrays
    // (CRuby 3.4+) by converting them to strings, then delegates here.
    globals.define_builtin_func(EXCEPTION_CLASS, "__set_backtrace", set_backtrace, 1);
    globals.define_builtin_func(EXCEPTION_CLASS, "cause", cause, 0);
    globals.define_builtin_func(EXCEPTION_CLASS, "==", exception_eq, 1);
    globals.define_builtin_func_with(
        EXCEPTION_CLASS,
        "exception",
        exception_method,
        0,
        1,
        false,
    );
}

/// Shared reader for the `/receiver` ivar — `NameError#receiver` /
/// `NoMethodError#receiver` / `FrozenError#receiver`.
#[monoruby_builtin]
fn exc_receiver(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // CRuby raises ArgumentError when the NameError carries no receiver
    // (e.g. `NameError.new.receiver`), rather than returning nil.
    match globals.store.get_ivar(self_val, IdentId::_RECEIVER) {
        Some(v) => Ok(v),
        None => Err(MonorubyErr::argumenterr("no receiver is available")),
    }
}

/// `UncaughtThrowError#tag` — the tag object of the uncaught `throw`.
#[monoruby_builtin]
fn uncaught_throw_tag(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/__tag"))
        .unwrap_or_default())
}

/// `UncaughtThrowError#value` — the second argument passed to the
/// uncaught `throw` (nil when omitted).
#[monoruby_builtin]
fn uncaught_throw_value(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/__value"))
        .unwrap_or_default())
}

/// `StopIteration#result` — the return value of the method whose
/// iteration the enumerator exhausted.
#[monoruby_builtin]
fn stopiteration_result(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/result"))
        .unwrap_or_default())
}

/// `LocalJumpError#exit_value` — the value the failed jump carried
/// (e.g. the argument of the escaping `return`).
#[monoruby_builtin]
fn localjump_exit_value(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("@exit_value"))
        .unwrap_or_default())
}

/// `LocalJumpError#reason` — the jump kind (`:return`, `:break`, …,
/// `:noreason` for a VM error that names none). Like `#exit_value`, it is
/// CRuby's ordinary instance variable (`@reason`), nil until set.
#[monoruby_builtin]
fn localjump_reason(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("@reason"))
        .unwrap_or_default())
}

/// `NameError#name` — returns the missing-name Symbol that was passed
/// when the exception was raised (`nil` if the raiser didn't set one).
/// Set via `MonorubyErr::nameerr_with_name`, surfaced as the `/name`
/// ivar in `Executor::take_ex_obj`.
#[monoruby_builtin]
fn nameerr_name(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let v = globals
        .store
        .get_ivar(self_val, IdentId::_NAME)
        .unwrap_or_default();
    Ok(v)
}

///
/// `NameError.new(msg = nil, name = nil)`
///
/// Adds the second positional `name` argument on top of `Exception#initialize`,
/// stored as the `/name` ivar so `NameError#name` returns it.
///
#[monoruby_builtin]
fn nameerr_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let class_id = self_.real_class(&globals.store).id();
    set_mesg_or_default(self_.is_exception_mut().unwrap(), lfp.try_arg(0), class_id);
    self_.set_exception_initialized();
    if let Some(name) = lfp.try_arg(1) {
        if !name.is_nil() {
            // Store the name verbatim — typically a Symbol — so that
            // `NameError#name` can return it as-is.
            globals
                .store
                .set_ivar(self_, IdentId::_NAME, name)?;
        }
    }
    // `receiver:` keyword (slot 3).
    if let Some(v) = lfp.try_arg(3)
        && !v.is_nil()
    {
        globals.store.set_ivar(self_, IdentId::_RECEIVER, v)?;
    }
    // The scope `NameError#local_variables` answers for: that of the
    // Ruby code creating the error (`name_err_init_attr`'s iseq).
    let mut cfp = vm.cfp().prev();
    while let Some(frame) = cfp {
        let lfp = frame.lfp();
        let meta = lfp.meta();
        if !meta.is_native() && !meta.is_internal_builtin() {
            if let Some(iseq) = globals.store[lfp.func_id()].is_iseq() {
                globals.store.set_ivar(
                    self_,
                    IdentId::get_id("/iseq"),
                    Value::integer(iseq.get() as i64),
                )?;
            }
            break;
        }
        cfp = frame.prev();
    }
    Ok(Value::nil())
}

///
/// ### NameError#local_variables
///
/// - local_variables -> [Symbol]
///
/// The local variables in scope where the error came about, for
/// did_you_mean's `VariableNameChecker`: those of the Ruby code that
/// created the error (`NameError.new`), or, for one the interpreter
/// raised, of the code it was raised in. The scope is the static one,
/// as in CRuby (`rb_iseq_local_variables`): every variable of the body
/// and of the bodies around it, assigned yet or not. Worked out on the
/// first call and kept.
#[monoruby_builtin]
fn nameerr_local_variables(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // CRuby keeps the answer in an instance variable named without an
    // `@`, which `Marshal` dumps with the others of that kind — after
    // whatever the exception already had when this was first asked.
    let vars_id = IdentId::get_id(&format!(
        "{}local_variables",
        super::marshal::EXTRA_FIELD_PREFIX
    ));
    if let Some(vars) = globals.store.get_ivar(self_, vars_id)
        && !vars.is_nil()
    {
        return Ok(vars);
    }
    let created_in = globals
        .store
        .get_ivar(self_, IdentId::get_id("/iseq"))
        .and_then(|v| v.try_fixnum())
        .map(|id| ISeqId::new(id as usize));
    let iseq = created_in.or_else(|| {
        // Raised by the interpreter. CRuby takes the Ruby frame below
        // the one that is current when the error object is made
        // (`name_err_init_attr`). For a missing method or variable
        // that one is the `initialize` call `rb_method_missing` makes,
        // so the answer is the scope of the failing call itself; any
        // other NameError (an uninitialized constant or class
        // variable, a name a builtin rejected) is built in place, so
        // the answer is the scope *calling* the frame it was raised
        // in.
        let exc = self_.is_exception()?;
        let missing_method = self_.is_kind_of(&globals.store, NO_METHOD_ERROR_CLASS)
            || exc
                .message
                .starts_with("undefined local variable or method ");
        let below = if missing_method { 0 } else { 1 };
        exc.trace().iter().skip(below).find_map(|entry| {
            let func_id = entry.1?;
            let func = &globals.store[func_id];
            if func.meta().is_internal_builtin() {
                return None;
            }
            func.is_iseq()
        })
    });
    let vars = match iseq {
        Some(iseq) => globals.store.local_variables(iseq),
        None => vec![],
    };
    let vars = Value::array_from_vec(vars);
    globals.store.set_ivar(self_, vars_id, vars)?;
    Ok(vars)
}

/// `NameError.__showing(before, name, after, receiver)` — for the
/// builtins written in Ruby: the NameError CRuby raises with
/// `rb_name_err_raise("…%1$s…", receiver, name)`. Its message is
/// *before*, the name, *after*; a Symbol name is shown through
/// `Symbol#to_s` each time the message is read
/// (`MonorubyErr::name_span`), any other name by its `to_s`, and
/// `#name` is the object given.
#[monoruby_builtin]
fn nameerr_showing(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let before = lfp.arg(0).expect_string(&globals.store)?;
    let name = lfp.arg(1);
    let after = lfp.arg(2).expect_string(&globals.store)?;
    let receiver = lfp.arg(3);
    let exc = match name.try_symbol() {
        Some(sym) => Value::new_exception(MonorubyErr::nameerr_showing(
            format_args!("{before}"),
            sym,
            format_args!("{after}"),
            None,
        )),
        None => {
            let shown = vm.obj_as_string(globals, name)?;
            let shown = String::from_utf8_lossy(shown.as_rstring_inner().as_bytes()).into_owned();
            Value::new_exception_from(format!("{before}{shown}{after}"), NAME_ERROR_CLASS)
        }
    };
    globals.store.set_ivar(exc, IdentId::_NAME, name)?;
    globals
        .store
        .set_ivar(exc, IdentId::_RECEIVER, receiver)?;
    Ok(exc)
}

/// `NoMethodError.new(msg = nil, name = nil, args = nil, receiver: …)`.
#[monoruby_builtin]
fn nomethoderr_initialize(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let class_id = self_.real_class(&globals.store).id();
    set_mesg_or_default(self_.is_exception_mut().unwrap(), lfp.try_arg(0), class_id);
    self_.set_exception_initialized();
    if let Some(name) = lfp.try_arg(1)
        && !name.is_nil()
    {
        globals.store.set_ivar(self_, IdentId::_NAME, name)?;
    }
    if let Some(args) = lfp.try_arg(2)
        && !args.is_nil()
        && args.try_hash_ty().is_none()
    {
        globals
            .store
            .set_ivar(self_, IdentId::get_id("/args"), args)?;
    }
    // `priv`: whether the failed call was written without a receiver.
    if let Some(v) = lfp.try_arg(3) {
        globals.store.set_ivar(
            self_,
            IdentId::get_id("/private_call"),
            Value::bool(v.as_bool()),
        )?;
    }
    // `receiver:` keyword (slot 4).
    if let Some(v) = lfp.try_arg(4)
        && !v.is_nil()
    {
        globals.store.set_ivar(self_, IdentId::_RECEIVER, v)?;
    }
    Ok(Value::nil())
}

/// `NoMethodError#private_call?` — whether the failed call was written
/// without a receiver, as `NoMethodError.new`'s fourth argument says.
#[monoruby_builtin]
fn nomethoderr_private_call(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/private_call"))
        .unwrap_or(Value::bool(false)))
}

/// `NoMethodError#args` — the arguments of the failed call (nil when
/// the exception was constructed without them).
#[monoruby_builtin]
fn nomethoderr_args(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/args"))
        .unwrap_or_default())
}

/// Allocator for `Exception` and its subclasses. The exception is created
/// with its message set to the class name (matching CRuby:
/// `Exception.allocate.message # => "Exception"`).
///
/// It is marked uninitialized until `exc_init` runs: CRuby's
/// `exc_initialize` is what gives an exception its `mesg` and `bt`, so
/// one whose `initialize` never got there dumps neither (#2013).
pub(crate) extern "C" fn exception_alloc_func(class_id: ClassId, globals: &mut Globals) -> Value {
    let _ = globals;
    let mut v = Value::new_exception_with_class_default_message(class_id);
    v.set_exception_uninitialized();
    v
}

///
/// ### Exception#initialize
///
/// - new(error_message = nil) -> Exception
///
/// [https://docs.ruby-lang.org/ja/latest/method/Exception/s/exception.html]
#[monoruby_builtin]
fn initialize(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    exc_init(globals, lfp.self_val(), lfp.try_arg(0));
    Ok(Value::nil())
}

///
/// ### KeyError#initialize
///
/// - new(error_message = nil, receiver: nil, key: nil) -> KeyError
///
/// A keyword that was given counts even when it is nil (`key: nil`
/// makes `#key` nil; no `key:` makes it raise).
///
/// [https://docs.ruby-lang.org/ja/latest/method/KeyError/s/new.html]
#[monoruby_builtin]
fn keyerror_initialize(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    exc_init(globals, self_, lfp.try_arg(0));
    if let Some(v) = lfp.try_arg(1) {
        globals.store.set_ivar(self_, IdentId::_RECEIVER, v)?;
    }
    if let Some(v) = lfp.try_arg(2) {
        globals.store.set_ivar(self_, IdentId::get_id("/key"), v)?;
        if lfp.try_arg(1).is_some() {
            self_.set_exception_receiver_first();
        }
    }
    Ok(Value::nil())
}

///
/// ### FrozenError#initialize
///
/// - new(error_message = nil, receiver: nil) -> FrozenError
///
/// [https://docs.ruby-lang.org/ja/latest/method/FrozenError/s/new.html]
#[monoruby_builtin]
fn frozenerror_initialize(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    exc_init(globals, self_, lfp.try_arg(0));
    if let Some(v) = lfp.try_arg(1) {
        globals.store.set_ivar(self_, IdentId::_RECEIVER, v)?;
    }
    Ok(Value::nil())
}

///
/// CRuby's `exc_init`: give the exception its message (`nil` or none: the
/// class name, rendered when read) and mark it initialized, so that it
/// has `mesg` and `bt` for `Marshal` (an exception `allocate` made and no
/// `initialize` reached has neither, #2013).
///
/// The message is kept as the object it is (`mesg`): `#to_s` answers a
/// String as that very object and converts anything else when it is
/// read, not here (#2031).
///
fn exc_init(globals: &mut Globals, mut self_: Value, msg: Option<Value>) {
    let class_id = self_.real_class(&globals.store).id();
    set_mesg_or_default(self_.is_exception_mut().unwrap(), msg, class_id);
    self_.set_exception_initialized();
}

///
/// Give an exception *msg* as its message object, or, for none or nil,
/// leave its message to default to the name of *class_id* (CRuby's
/// `mesg` stays nil, so `Marshal.dump` writes nil and the default is
/// US-ASCII).
///
pub(crate) fn set_mesg_or_default(ex: &mut MonorubyErr, msg: Option<Value>, class_id: ClassId) {
    match msg.filter(|msg| !msg.is_nil()) {
        Some(msg) => set_mesg(ex, msg),
        None => {
            ex.set_msg(String::new());
            ex.given_message = false;
            ex.raw_message = None;
            ex.default_message_class = Some(class_id);
        }
    }
}

///
/// Give an exception *mesg* as its message object (see
/// [`MonorubyErr::mesg`]), with the rendering the Rust side reads: a
/// String's text (and, for one that is not UTF-8, its bytes and
/// encoding), nothing for any other object.
///
pub(crate) fn set_mesg(ex: &mut MonorubyErr, mesg: Value) {
    let (text, raw) = match mesg.is_rstring_inner() {
        Some(inner) => (
            String::from_utf8_lossy(inner.as_bytes()).into_owned(),
            (inner.encoding() != crate::value::Encoding::UTF8)
                .then(|| (inner.as_bytes().to_vec(), inner.encoding())),
        ),
        None => (String::new(), None),
    };
    ex.set_msg(text);
    ex.raw_message = raw;
    ex.given_message = true;
    ex.mesg = Some(mesg);
}

///
/// ### Exception#message
///
/// - message -> String
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Exception/i/message.html]
#[monoruby_builtin]
fn message(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby's `Exception#message` is `self.to_s`, so a subclass that
    // overrides `#to_s` changes the reported message too.
    vm.invoke_method_inner(globals, IdentId::TO_S, lfp.self_val(), &[], None, None)
}

///
/// ### Exception#to_s
///
/// A message whose exact bytes are not valid UTF-8 (an Errno carrying a
/// binary path) is materialized as an ASCII-8BIT string with the
/// original bytes, like CRuby, which keeps the path's own bytes in the
/// message.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Exception/i/to_s.html]
#[monoruby_builtin]
fn to_s(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let ex = self_.is_exception().unwrap();
    // `exc_to_s`: the message object as it is when it is a String, else
    // `rb_String` of it, on every read (#2031).
    if let Some(mesg) = ex.mesg {
        if mesg.is_rstring().is_some() {
            return Ok(mesg);
        }
        return super::kernel::rb_string(vm, globals, mesg);
    }
    if ex.class_span.is_some()
        || (ex.name_span.is_some()
            && !globals
                .store
                .to_s_is_builtin(SYMBOL_CLASS, Globals::class_version()))
    {
        return message_rendered(vm, globals, self_);
    }
    Ok(message_value(&globals.store, self_))
}

///
/// The message of a NameError / NoMethodError that shows the name and
/// the class it is about, rendered as it is read.
///
/// CRuby keeps such a message as a format and its arguments and renders
/// it on every read (`name_err_mesg_to_str`):
///
/// * the name through `rb_obj_as_string`: under `class Symbol; def to_s
///   = "SYM"; end`, `nil.foo` reports `undefined method 'SYM' for nil`,
///   that `to_s` runs again on every read of the message, and what it
///   raises comes out of `Exception#message` (#1929, #1954). A name that
///   is a String (`undef_method`'s) is its own rendering. Only a
///   redefined `Symbol#to_s` is asked here; the builtin one answers
///   what the message already holds.
/// * a class or module by its `name` and, when that answers nil or
///   raises, by its `inspect` — the class's own methods when the
///   program defines them, and whatever it is called by the time the
///   message is read (#2018). See [`nameerr_class_text`].
///
fn message_rendered(vm: &mut Executor, globals: &mut Globals, exception: Value) -> Result<Value> {
    if exception.is_exception().unwrap().raw_message.is_some() {
        return Ok(message_value(&globals.store, exception));
    }
    // (start, length, replacement bytes, their encoding): CRuby renders
    // the class first. A replacement is kept as its bytes, not as the
    // String it was rendered to: rendering the name next runs Ruby (a
    // redefined `Symbol#to_s`), and a collection there would free a
    // String held only here.
    let mut parts: Vec<(usize, usize, Vec<u8>, crate::value::Encoding)> = Vec::new();
    let rendered = |start: u32, len: u32, shown: Value| {
        let shown = shown.as_rstring_inner();
        (
            start as usize,
            len as usize,
            shown.as_bytes().to_vec(),
            shown.encoding(),
        )
    };
    if let Some((start, len)) = exception.is_exception().unwrap().class_span
        && let Some(receiver) = globals
            .store
            .get_ivar(exception, IdentId::_RECEIVER)
    {
        let class = match receiver.is_class_or_module() {
            Some(m) => m,
            None => receiver.real_class(&globals.store),
        };
        // The usual case costs no call: the class has the builtin
        // `name`, and the name it has is the one the message shows.
        let message = exception.is_exception().unwrap().message.as_bytes();
        let shown_now = message.get(start as usize..(start + len) as usize);
        if !shown_now.is_some_and(|text| class_name_is(globals, class, text)) {
            let shown = nameerr_class_text(vm, globals, class);
            parts.push(rendered(start, len, shown));
        }
    }
    if let Some((start, len)) = exception.is_exception().unwrap().name_span
        && !globals
            .store
            .to_s_is_builtin(SYMBOL_CLASS, Globals::class_version())
        && let Some(name) = globals
            .store
            .get_ivar(exception, IdentId::_NAME)
            .filter(|name| name.try_symbol().is_some())
    {
        let shown = vm.obj_as_string(globals, name)?;
        parts.push(rendered(start, len, shown));
    }
    let ex = exception.is_exception().unwrap();
    if parts.is_empty() || ex.raw_message.is_some() {
        return Ok(message_value(&globals.store, exception));
    }
    parts.sort_by_key(|(start, ..)| *start);
    let message = ex.message.as_bytes();
    let mut bytes = Vec::with_capacity(message.len() + 16);
    let mut pos = 0;
    // The format is ASCII and the rest of the message UTF-8: a part in
    // another encoding brings its own, as `rb_str_format` has it.
    let mut other_enc = None;
    for (start, len, shown, shown_enc) in &parts {
        // A message the exception was given since (`initialize` called
        // again from one of the methods above) has no such span.
        if *start < pos || start + len > message.len() {
            return Ok(message_value(&globals.store, exception));
        }
        bytes.extend_from_slice(&message[pos..*start]);
        bytes.extend_from_slice(shown);
        pos = start + len;
        if !shown.is_ascii() && other_enc.is_none() {
            other_enc = Some(*shown_enc);
        }
    }
    bytes.extend_from_slice(&message[pos..]);
    let enc = match other_enc {
        Some(enc) if std::str::from_utf8(&bytes).is_err() => enc,
        _ if ex.given_message => crate::value::Encoding::UTF8,
        _ => built_message_encoding(exception, &bytes),
    };
    Ok(Value::string_from_inner(RStringInner::from_encoding(
        &bytes, enc,
    )))
}

///
/// Whether [`nameerr_class_text`] would answer exactly *text* for
/// *class* without running any Ruby: its `name` is the builtin
/// `Module#name`, and that answers *text*. An anonymous class is not
/// decided here (its `inspect` is asked).
///
fn class_name_is(globals: &mut Globals, class: Module, text: &[u8]) -> bool {
    let builtin = globals
        .check_method(class.as_val(), IdentId::NAME)
        .is_some_and(|fid| matches!(globals.store[fid].kind, FuncKind::Builtin { .. }));
    builtin
        && super::module::class_name_value(globals, class.id())
            .is_some_and(|name| name.as_rstring_inner().as_bytes() == text)
}

///
/// How a NameError / NoMethodError message shows a class or module
/// (`name_err_mesg_to_str`): by its Ruby-level `name`; by its `inspect`
/// when that answers nil or raises (`rb_inspect`, so what `inspect`
/// answers is converted with `to_s`); and by the default `#<Class:0x…>`
/// form when the result is not a String. An exception from either
/// method is dropped, as `rb_protect` drops it there.
///
fn nameerr_class_text(vm: &mut Executor, globals: &mut Globals, class: Module) -> Value {
    let c = class.as_val();
    let shown = match vm.invoke_method_inner(globals, IdentId::NAME, c, &[], None, None) {
        Ok(name) if !name.is_nil() => Some(name),
        _ => vm
            .invoke_method_inner(globals, IdentId::INSPECT, c, &[], None, None)
            .and_then(|v| vm.obj_as_string(globals, v))
            .ok(),
    };
    match shown.filter(|v| v.is_rstring_inner().is_some()) {
        Some(s) => s,
        None => Value::string(globals.store.get_class_name(class.id())),
    }
}

///
/// The `String` an exception's message is, with the bytes and encoding
/// it was built from — a BINARY message stays BINARY. `#to_s` and
/// `#message` answer this, and `Marshal.dump` writes it as the `:mesg`
/// field, so a dump round-trips the message's encoding. A message the
/// interpreter built takes the encoding CRuby's would have
/// ([`built_message_encoding`]).
///
pub(crate) fn message_value(store: &Store, exception: Value) -> Value {
    let ex = exception.is_exception().unwrap();
    if let Some(mesg) = ex.mesg
        && mesg.is_rstring().is_some()
    {
        return mesg;
    }
    if let Some((raw, enc)) = &ex.raw_message {
        return Value::string_from_inner(crate::value::RStringInner::from_encoding(raw, *enc));
    }
    // A message CRuby did not build — the class name standing in for
    // one — comes from `rb_usascii_str_new`; a message the caller gave
    // keeps whatever encoding that string had.
    if ex.default_message_class.is_some() {
        // An anonymous class's name is an `rb_sprintf` of its address,
        // so BINARY.
        let name = ex.message_with(store).into_owned();
        if name.starts_with("#<") {
            return Value::string_from_inner(crate::value::RStringInner::from_encoding(
                name.as_bytes(),
                crate::value::Encoding::Ascii8,
            ));
        }
        return Value::string_usascii(name);
    }
    if ex.given_message {
        return Value::string_from_str(&ex.message);
    }
    let enc = built_message_encoding(exception, ex.message.as_bytes());
    Value::string_from_inner(crate::value::RStringInner::from_encoding(
        ex.message.as_bytes(),
        enc,
    ))
}

///
/// The encoding CRuby leaves on a message it built itself (#2013).
///
/// `rb_raise` formats with `rb_sprintf`, whose result stays BINARY
/// until a non-ASCII String is formatted into it; a NameError /
/// NoMethodError message is a `NameError::message`, rendered US-ASCII
/// (`name_err_mesg_to_str`). A SyntaxError's and a RegexpError's
/// carry the source's text and are UTF-8. A message with non-ASCII
/// text is UTF-8 here: what was formatted into it was.
///
pub(crate) fn built_message_encoding(exception: Value, message: &[u8]) -> crate::value::Encoding {
    use crate::value::Encoding;
    if !message.is_ascii() {
        return Encoding::UTF8;
    }
    // The kind says it, without a walk of the ancestors: a message is
    // built only by the interpreter, and an error it builds as
    // `Other(class)` is never of the NameError / SyntaxError /
    // RegexpError families (a Ruby-made instance's message is given or
    // its class's name).
    match exception.is_exception().map(|ex| &ex.kind) {
        Some(MonorubyErrKind::NotMethod { .. } | MonorubyErrKind::Name(..)) => Encoding::UsAscii,
        Some(MonorubyErrKind::Syntax | MonorubyErrKind::Regex) => Encoding::UTF8,
        _ => Encoding::Ascii8,
    }
}

///
/// ### Exception#backtrace
///
/// - backtrace -> [String] | nil
///
/// Returns the backtrace explicitly stored via `#set_backtrace` if
/// any; otherwise the trace captured when the exception was raised.
/// Returns `nil` for an exception that has neither been raised nor had
/// a backtrace assigned.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Exception/i/backtrace.html]
#[monoruby_builtin]
fn backtrace(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    if let Some(bt) = globals.store.get_ivar(self_, IdentId::get_id("/backtrace")) {
        return Ok(bt);
    }
    let traces = self_.is_exception().unwrap().trace_values(globals);
    if traces.is_empty() {
        // Exception was constructed (e.g. `Exception.new`) but never
        // raised, so there is no backtrace to report.
        return Ok(Value::nil());
    }
    // Memoize the built array so repeated `#backtrace` calls return the
    // *same* object (CRuby: `e.backtrace.unshift(...)` is visible on the
    // next `#backtrace`, and `e.dup.backtrace.equal?(e.backtrace)`).
    let array = Value::array_from_vec(traces);
    globals
        .store
        .set_ivar(self_, IdentId::get_id("/backtrace"), array)?;
    Ok(array)
}

///
/// ### Exception#__mesg (monoruby intrinsic)
///
/// CRuby's `mesg` field as it is: the message the exception was given,
/// or nil when it was given none (where `#to_s` answers the class
/// name). `UncaughtThrowError#to_s` formats the tag with it.
///
#[monoruby_builtin]
fn mesg(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(mesg_value(&globals.store, lfp.self_val()))
}

///
/// CRuby's `mesg` field of *exception*: the object it was given as its
/// message, nil when it was given none, and for a message the
/// interpreter built, that message as a String. `Marshal.dump` writes
/// this as `:mesg`.
///
pub(crate) fn mesg_value(store: &Store, exception: Value) -> Value {
    let ex = exception.is_exception().unwrap();
    if let Some(mesg) = ex.mesg {
        return mesg;
    }
    if ex.default_message_class.is_some() {
        return Value::nil();
    }
    message_value(store, exception)
}

///
/// ### Exception#__raise_backtrace (monoruby intrinsic)
///
/// The raise-time captured backtrace strings (nil if the exception was
/// never raised), *independent* of any string backtrace installed via
/// `#set_backtrace`. `#backtrace_locations` builds on this so a
/// `set_backtrace(strings)` on a never-raised exception keeps
/// `#backtrace_locations` nil, matching CRuby.
///
#[monoruby_builtin]
fn raise_backtrace(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let traces = self_.is_exception().unwrap().trace_values(globals);
    if traces.is_empty() {
        return Ok(Value::nil());
    }
    Ok(Value::array_from_vec(traces))
}

///
/// ### Exception#__raise_backtrace_sites (monoruby intrinsic)
///
/// What the raise-time capture knows of each frame beyond its
/// backtrace line, in the order of `#__raise_backtrace`: nil for a
/// frame without a source position, else `[absolute_path, extent]` —
/// the canonical path the source was loaded from (nil for eval'd code
/// and `-e`), and the extent of the node the frame was executing
/// (`kernel::node_extent_value`). `#backtrace_locations` hands them to
/// its Locations, for `#absolute_path` and `#__node_id`.
///
#[monoruby_builtin]
fn raise_backtrace_sites(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let sites = self_
        .is_exception()
        .unwrap()
        .trace()
        .iter()
        .map(|entry| match &entry.0 {
            Some((loc, source)) => {
                // As `Kernel.__caller_frames` has it: a builtin's
                // `<internal:...>` source has no path of its own.
                let absolute = match &source.absolute_path {
                    Some(p) if !crate::globals::display_path(source).starts_with('<') => {
                        let mut v = Value::string_from_source_bytes(
                            p.as_os_str().as_encoded_bytes(),
                            source.realpath_encoding(),
                        );
                        v.set_frozen();
                        v
                    }
                    _ => Value::nil(),
                };
                Value::array2(absolute, super::kernel::node_extent_value(loc))
            }
            None => Value::nil(),
        })
        .collect();
    Ok(Value::array_from_vec(sites))
}

///
/// ### Exception#set_backtrace
///
/// - set_backtrace(errinfo) -> Array
///
/// Stores *errinfo* so subsequent `#backtrace` calls return it.
/// A String is wrapped in a single-element Array, `nil` clears the
/// stored backtrace, and an Array of Strings is used as-is. Anything
/// else raises `TypeError`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Exception/i/set_backtrace.html]
#[monoruby_builtin]
fn set_backtrace(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg = lfp.arg(0);
    let stored = if arg.is_nil() {
        Value::nil()
    } else if arg.is_str().is_some() {
        Value::array1(arg)
    } else if let Some(ary) = arg.try_array_ty() {
        for elem in ary.iter() {
            if elem.is_str().is_none() {
                return Err(MonorubyErr::typeerr(
                    "backtrace must be an Array of String or an Array of Thread::Backtrace::Location",
                ));
            }
        }
        arg
    } else {
        return Err(MonorubyErr::typeerr(
            "backtrace must be an Array of String or an Array of Thread::Backtrace::Location",
        ));
    };
    globals
        .store
        .set_ivar(lfp.self_val(), IdentId::get_id("/backtrace"), stored)?;
    Ok(stored)
}

///
/// ### Exception#exception
///
/// - exception -> self
/// - exception(error_message) -> Exception
///
/// With no arguments (or with `self` as the argument) returns `self`.
/// Otherwise returns a copy of `self` (via `#dup`, so subclass-defined
/// instance variables such as `CustomArgumentError#val` are preserved)
/// with *error_message* as its message object, as it is (`#to_s`
/// converts it when it is read).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Exception/i/exception.html]
#[monoruby_builtin]
fn exception_method(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_v = lfp.self_val();
    let Some(arg) = lfp.try_arg(0) else {
        return Ok(self_v);
    };
    if arg.id() == self_v.id() {
        return Ok(self_v);
    }
    // `exc_exception`: a copy whose `mesg` is the argument as it is,
    // converted when the message is read (#2031).
    let mut new_exc = self_v.dup();
    let class_id = new_exc.real_class(&globals.store).id();
    set_mesg_or_default(new_exc.is_exception_mut().unwrap(), Some(arg), class_id);
    Ok(new_exc)
}

///
/// ### Exception#==
///
/// - self == other -> bool
///
/// Returns `true` when *other* is an Exception of the same class whose
/// message object is `==` to this one's and whose `#backtrace` is
/// equal; otherwise `false`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Exception/i/=3d=3d.html]
#[monoruby_builtin]
fn exception_eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_v = lfp.self_val();
    let other = lfp.arg(0);
    if self_v.id() == other.id() {
        return Ok(Value::bool(true));
    }
    if self_v.is_exception().is_none()
        || other.is_exception().is_none()
        || self_v.class() != other.class()
    {
        return Ok(Value::bool(false));
    }
    // `exc_equal`: the two `mesg` fields by `==` — nil for no message, so
    // `RuntimeError.new` is not `RuntimeError.new("RuntimeError")`.
    let self_mesg = mesg_value(&globals.store, self_v);
    let other_mesg = mesg_value(&globals.store, other);
    if !vm.eq_values_bool(globals, self_mesg, other_mesg)? {
        return Ok(Value::bool(false));
    }
    // Compare backtraces using #backtrace (so we go through the same
    // path users see). Both nil or both equal arrays count as equal.
    let bt_id = IdentId::get_id("backtrace");
    vm.with_temp_scope(|vm| {
        // A `#backtrace` of the program's may answer a fresh Array, which
        // nothing else holds while the other one runs: it stays on the
        // temp stack, or a collection there frees it.
        let self_bt = vm
            .invoke_method_if_exists(globals, bt_id, self_v, &[], None, None)?
            .unwrap_or_default();
        vm.temp_push(self_bt);
        let other_bt = vm
            .invoke_method_if_exists(globals, bt_id, other, &[], None, None)?
            .unwrap_or_default();
        vm.temp_push(other_bt);
        Ok(Value::bool(vm.eq_values_bool(globals, self_bt, other_bt)?))
    })
}

/// ### KeyError#receiver
#[monoruby_builtin]
fn keyerror_receiver(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // CRuby raises ArgumentError when the KeyError carries no receiver
    // (`KeyError.new("x").receiver`), rather than returning nil.
    match globals
        .store
        .get_ivar(lfp.self_val(), IdentId::_RECEIVER)
    {
        Some(v) => Ok(v),
        None => Err(MonorubyErr::argumenterr("no receiver is available")),
    }
}

/// ### KeyError#key
#[monoruby_builtin]
fn keyerror_key(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    match globals.store.get_ivar(lfp.self_val(), IdentId::get_id("/key")) {
        Some(v) => Ok(v),
        None => Err(MonorubyErr::argumenterr("no key is available")),
    }
}

///
/// ### LoadError#path
///
/// - path -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/LoadError/i/path.html]
#[monoruby_builtin]
fn loaderror_path(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    Ok(globals
        .store
        .get_ivar(self_, IdentId::get_id("@path"))
        .unwrap_or_default())
}

///
/// ### SystemExit#status
///
/// - status -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/SystemExit/i/status.html]
#[monoruby_builtin]
fn system_exit_status(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    Ok(globals
        .store
        .get_ivar(self_, IdentId::get_id("/status"))
        .unwrap_or_default())
}

///
/// ### SystemExit#initialize
///
/// - new(status = 0, error_message = nil) -> SystemExit
///
/// CRuby's `exit_initialize`: a first argument that is `true` (0),
/// `false` (1) or converts with `to_int` is the status and is taken off
/// the arguments; otherwise the status is 0. What is left is the
/// message (`Exception#initialize`), and the status is set after it —
/// so `Class#new` reaches a subclass's own `initialize`, and one that
/// never calls `super` leaves the exception without either (#2013).
///
/// [https://docs.ruby-lang.org/ja/latest/method/SystemExit/s/new.html]
#[monoruby_builtin]
fn system_exit_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let args = lfp.arg(0).as_array();
    let mut rest = &args[..];
    let mut status = Value::integer(0);
    if let Some(&arg0) = args.first() {
        let taken = match arg0.unpack() {
            RV::Bool(b) => Some(Value::integer(if b { 0 } else { 1 })),
            _ => arg0.check_to_int(vm, globals)?,
        };
        if let Some(s) = taken {
            status = s;
            rest = &args[1..];
        }
    }
    if rest.len() > 1 {
        return Err(MonorubyErr::wrong_number_of_arg_range(rest.len(), 0..=1));
    }
    exc_init(globals, self_, rest.first().copied());
    globals
        .store
        .set_ivar(self_, IdentId::get_id("/status"), status)?;
    Ok(Value::nil())
}

///
/// ### SystemExit#success?
///
/// - success? -> bool
///
/// Returns `true` if the exit status is 0.
///
/// [https://docs.ruby-lang.org/ja/latest/method/SystemExit/i/success=3f.html]
#[monoruby_builtin]
fn system_exit_success_p(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let status = globals
        .store
        .get_ivar(self_, IdentId::get_id("/status"))
        .and_then(|v| v.try_fixnum())
        .unwrap_or(0);
    Ok(Value::bool(status == 0))
}

/// ### Exception#cause
#[monoruby_builtin]
fn cause(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    Ok(globals
        .store
        .get_ivar(self_, IdentId::get_id("/cause"))
        .unwrap_or_default())
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn error_receiver_attributes() {
        // `NameError#receiver` / `#name` for a private-constant access
        // expose the *defining* class and the constant symbol;
        // `FrozenError#receiver` is the frozen object; `NoMethodError`
        // inherits `#receiver`.
        run_test(
            r#"
            module RcvV
              class Base; PRIV = 1; private_constant :PRIV; end
              class Child < Base; end
            end
            begin
              RcvV::Child::PRIV
            rescue NameError => e
              [e.receiver.equal?(RcvV::Base), e.name]
            end
            "#,
        );
        run_test(
            r#"
            o = Object.new
            o.freeze
            begin
              def o.x; end
            rescue FrozenError => e
              [e.receiver.equal?(o), e.message.include?("can't modify frozen Object")]
            end
            "#,
        );
        run_test(
            r#"
            obj = Object.new
            begin; obj.nope_method; rescue NoMethodError => e; e.receiver.equal?(obj); end
            "#,
        );
    }

    #[test]
    fn exception() {
        run_test_error(
            r##"
            raise StopIteration
        "##,
        );
        run_test_error(
            r##"
            raise StopIteration "woo"
        "##,
        );
        run_test_error(
            r##"
            raise StopIteration.new
        "##,
        );
        run_test_error(
            r##"
            raise StopIteration.new "woo"
        "##,
        );
    }

    #[test]
    fn set_backtrace() {
        run_tests(&[
            r#"
            e = RuntimeError.new("test")
            e.set_backtrace(["foo.rb:1:in `bar'", "baz.rb:2:in `qux'"])
        "#,
            r#"
            e = RuntimeError.new("test")
            e.set_backtrace("foo.rb:1:in `bar'")
        "#,
            r#"
            e = RuntimeError.new("test")
            e.set_backtrace(nil)
        "#,
        ]);
    }

    #[test]
    fn system_exit() {
        run_test(
            r#"
         SystemExit.new(15, "woo").status
        "#,
        );
    }

    #[test]
    fn system_exit_initialize_dispatch() {
        run_test(
            r#"
            [
              [SystemExit.new.status, SystemExit.new.message],
              [SystemExit.new(0).status, SystemExit.new(0).message],
              [SystemExit.new(7).status, SystemExit.new(7).message],
              [SystemExit.new("msg").status, SystemExit.new("msg").message],
              [SystemExit.new(true).status, SystemExit.new(true).message],
              [SystemExit.new(false).status, SystemExit.new(false).message],
              [SystemExit.new(nil).status, SystemExit.new(nil).message],
              [SystemExit.new(3, "x").status, SystemExit.new(3, "x").message],
              [SystemExit.new(true, "y").status, SystemExit.new(true, "y").message],
              [SystemExit.new(2, nil).status, SystemExit.new(2, nil).message],
            ]
            "#,
        );
    }

    #[test]
    fn system_exit_success_p() {
        run_test(
            r#"
            [
              SystemExit.new.success?,
              SystemExit.new(0).success?,
              SystemExit.new(1).success?,
              SystemExit.new(true).success?,
              SystemExit.new(false).success?,
            ]
            "#,
        );
    }

    #[test]
    fn cause() {
        run_test(
            r#"
            begin
              raise "original"
            rescue => e
              e.cause
            end
            "#,
        );
    }

    #[test]
    fn reraise_preserves_identity() {
        // `raise exc` re-raises the same object: identity and instance
        // variables survive being caught.
        run_test(
            r#"
            class MyErr < StandardError
              attr_accessor :data
            end
            e = MyErr.new("boom")
            e.data = 42
            begin
              raise e
            rescue MyErr => x
              [x.equal?(e), x.data, x.message]
            end
            "#,
        );
        // `raise ClassWithCustomState` keeps the freshly-built instance.
        run_test(
            r#"
            class Built < StandardError
              def initialize(n); super("n=#{n}"); @n = n; end
              attr_reader :n
            end
            begin
              raise Built.new(7)
            rescue => e
              [e.n, e.message]
            end
            "#,
        );
        // Re-raise does not overwrite an existing backtrace.
        run_test(
            r#"
            first = nil
            begin; raise "a"; rescue => first; end
            bt = first.backtrace
            begin; raise first; rescue => second; end
            [second.equal?(first), second.backtrace == bt]
            "#,
        );
        // A re-raised object is its successor's implicit cause by identity.
        run_test(
            r#"
            cause = RuntimeError.new("cause")
            begin
              raise cause
            rescue
              begin
                1 / 0
              rescue ZeroDivisionError => z
                z.cause.equal?(cause)
              end
            end
            "#,
        );
        // Re-raising the active exception itself records no self-cause.
        run_test(
            r#"
            begin
              raise RuntimeError, "x"
            rescue RuntimeError => e
              begin; raise e; rescue => f; [f.equal?(e), f.cause.inspect]; end
            end
            "#,
        );
        // Bare `raise` re-raises `$!` by identity, with no self-cause.
        run_test(
            r#"
            begin
              raise "x"
            rescue => e
              begin; raise; rescue => f; [f.equal?(e), f.cause.inspect]; end
            end
            "#,
        );
    }

    #[test]
    fn explicit_cause() {
        run_tests(&[
            // `cause:` sets the cause explicitly.
            r#"
            c = StandardError.new("orig")
            begin; raise "new", cause: c; rescue => e; e.cause.equal?(c); end
            "#,
            // `cause: nil` on a fresh exception ⇒ nil cause.
            r#"begin; raise "x", cause: nil; rescue => e; e.cause.inspect; end"#,
            // `cause:` overrides the implicit `$!` cause.
            r#"
            custom = StandardError.new("custom")
            begin
              raise "first"
            rescue
              begin; raise "second", cause: custom; rescue => e; e.cause.equal?(custom); end
            end
            "#,
            // `cause: nil` inside a rescue suppresses implicit chaining.
            r#"
            begin
              raise "first"
            rescue
              begin; raise "second", cause: nil; rescue => e; e.cause.inspect; end
            end
            "#,
            // Exception class with message and explicit cause.
            r#"
            cm = StandardError.new("cm")
            begin; raise ArgumentError, "am", cause: cm; rescue => e; [e.class.name, e.message, e.cause.equal?(cm)]; end
            "#,
            // A cause equal to the raised exception is ignored.
            r#"
            ce = StandardError.new("cause")
            begin; raise ce, cause: ce; rescue => e; [e.equal?(ce), e.cause.inspect]; end
            "#,
            // `cause: nil` does not overwrite an existing cause.
            r#"
            e1 = nil; e2 = nil
            begin
              begin; raise "1"; rescue => e1; raise "2"; end
            rescue => e2
            end
            begin; raise e2, cause: nil; rescue => e; e.cause.equal?(e1); end
            "#,
        ]);
        // Non-exception cause ⇒ TypeError.
        run_test(
            r#"
            begin; raise "m", cause: Object.new; rescue TypeError => e; e.message; end
            "#,
        );
        // A circular cause ⇒ ArgumentError "circular causes".
        run_test(
            r#"
            begin
              begin
                raise "Error 1"
              rescue => e1
                begin
                  raise "Error 2"
                rescue => e2
                  begin
                    raise "Error 3"
                  rescue => e3
                    raise(e1, cause: e3)
                  end
                end
              end
            rescue ArgumentError => e
              e.message
            end
            "#,
        );
        // Only `cause:` with no positional argument ⇒ ArgumentError.
        run_test(
            r#"begin; raise(cause: nil); rescue ArgumentError => e; e.message; end"#,
        );
    }

    #[test]
    fn message_keeps_its_encoding() {
        // CRuby hands `#message` back the String it was given, so a
        // BINARY or US-ASCII message must not come back as UTF-8.
        run_tests(&[
            r#"s = "foo".b; e = Exception.new(s); [s.encoding.to_s, e.message.encoding.to_s, e.to_s.encoding.to_s, e.message == s]"#,
            r#"RuntimeError.new("bar".encode("US-ASCII")).message.encoding.to_s"#,
            r#"(begin; raise("x".b); rescue => e; e.message.encoding.to_s; end)"#,
            r#"e = Exception.new("\u00e9"); [e.message.encoding.to_s, e.message.bytes]"#,
            // A non-String message still stringifies through `#to_s`.
            r#"o = Object.new; def o.to_s; "S".b; end; e = Exception.new(o); [e.message, e.message.encoding.to_s]"#,
            r#"Exception.new.message"#,
        ]);
    }

    #[test]
    fn message_calls_to_s() {
        run_tests(&[
            // Default: message == stored string.
            r#"RuntimeError.new("hi").message"#,
            // No-arg: message == class name.
            r#"RuntimeError.new.message"#,
            // A subclass overriding #to_s changes #message (CRuby:
            // `Exception#message` is `self.to_s`).
            r#"
            class MsgToS < StandardError
              def to_s; "from to_s"; end
            end
            MsgToS.new("orig").message
            "#,
        ]);
    }

    #[test]
    fn implicit_cause_chaining() {
        // An exception raised while handling another records that
        // exception as its #cause.
        run_test(
            r#"
            begin
              begin
                raise "the cause"
              rescue
                raise "the consequence"
              end
            rescue => e
              [e.message, e.cause&.message]
            end
            "#,
        );
        // VM-raised error (1/0) during a rescue is chained too.
        run_test(
            r#"
            begin
              raise "user"
            rescue
              begin
                1 / 0
              rescue ZeroDivisionError => z
                [z.class.name, z.cause&.message]
              end
            end
            "#,
        );
        // No spurious chaining once a rescue has completed.
        run_test(
            r#"
            begin; raise "a"; rescue; end
            begin; raise "b"; rescue => e; e.cause.inspect; end
            "#,
        );
    }

    #[test]
    fn nomethoderror_receiver() {
        run_test(
            r#"
            begin
              nil.foo
            rescue NoMethodError => e
              e.receiver
            end
            "#,
        );
    }

    #[test]
    fn nomethoderror_name() {
        // `NoMethodError#name` (inherited from NameError) returns the missing
        // method's name — for an ordinary missing method, an operator, a
        // private/protected call, and a failed `super`.
        run_tests(&[
            r#"begin; nil.foobar; rescue NoMethodError => e; e.name; end"#,
            r#"begin; nil + 3; rescue NoMethodError => e; e.name; end"#,
            r#"
            class C; private def sec; end; end
            begin; C.new.sec; rescue NoMethodError => e; e.name; end
            "#,
            r#"
            class A; end
            class B < A; def m; super; end; end
            begin; B.new.m; rescue NoMethodError => e; e.name; end
            "#,
            // `name` and `receiver` are both populated.
            r#"
            o = Object.new
            begin; o.nope; rescue NoMethodError => e; [e.name, e.receiver.equal?(o)]; end
            "#,
        ]);
    }

    #[test]
    fn nomethoderror_class() {
        run_test(
            r#"
            begin
              nil.foo
            rescue => e
              e.class
            end
            "#,
        );
    }

    #[test]
    fn full_message() {
        run_tests(&[
            r#"
            begin
              raise "test error"
            rescue => e
              e.full_message(order: :top).include?("test error")
            end
            "#,
            r#"
            begin
              raise "test error"
            rescue => e
              e.full_message(order: :top).include?("RuntimeError")
            end
            "#,
        ]);
    }

    #[test]
    fn detailed_message() {
        run_test(
            r#"
            [RuntimeError.new("boom").detailed_message,
             RuntimeError.new("").detailed_message,
             ArgumentError.new("").detailed_message,
             RuntimeError.new("x").detailed_message(highlight: true),
             ArgumentError.new("bad").detailed_message(highlight: true),
             RuntimeError.new("a\nb").detailed_message,
             Class.new(StandardError).new("m").detailed_message,
             RuntimeError.new("").detailed_message(highlight: true),
             ArgumentError.new("z").detailed_message(foo: 1)]
            "#,
        );
    }

    #[test]
    fn warning_module() {
        run_tests(&[
            r#"Warning.categories.sort"#,
            r#"Warning[:strict_unused_block]"#,
            r#"Warning.singleton_class.ancestors.include?(Warning)"#,
        ]);
        run_test_error(r#"Warning[42]"#);
        run_test_error(r#"Warning["noop"]"#);
        run_test_error(r#"Warning[:nope]"#);
        run_test_error(r#"Warning[:deprecated] = "x"; Warning[1] = false"#);
    }

    // -- Exception#== ------------------------------------------------------
    // -- Exception#exception ----------------------------------------------

    #[test]
    fn exception_eq_and_method_merged() {
        run_tests(&[
            // Identity-equal exceptions are equal.
            r#"
            e = ArgumentError.new
            e == e
            "#,
            // Exceptions of the same class with the same nil message and no
            // backtrace are equal.
            r#"RuntimeError.new == RuntimeError.new"#,
            // Exceptions of the same class with the same explicit message are
            // equal.
            r#"TypeError.new("message") == TypeError.new("message")"#,
            // Different classes are not equal even with the same message.
            r#"RuntimeError.new("m") == TypeError.new("m")"#,
            // Different messages, same class — not equal.
            r#"RuntimeError.new("a") == RuntimeError.new("b")"#,
            // Identical user-set backtraces produce equal exceptions.
            r#"
            one = TypeError.new("m"); one.set_backtrace(["here.rb:1"])
            two = TypeError.new("m"); two.set_backtrace(["here.rb:1"])
            one == two
            "#,
            // Differing user-set backtraces make exceptions unequal.
            r#"
            one = RuntimeError.new("m"); one.set_backtrace(["a.rb:1"])
            two = RuntimeError.new("m"); two.set_backtrace(["b.rb:2"])
            one == two
            "#,
            // Comparing an exception against a non-Exception returns false
            // without raising.
            r#"RuntimeError.new("m") == "m""#,
            // `e.exception` with no argument returns self.
            r#"
            e = RuntimeError.new("m")
            e.exception.equal?(e)
            "#,
            // `e.exception(self)` returns self.
            r#"
            e = RuntimeError.new("m")
            e.exception(e).equal?(e)
            "#,
            // `e.exception("new")` returns a fresh same-class exception with
            // the new message.
            r#"
            e = RuntimeError.new("m")
            e2 = e.exception("new")
            [e2.class, e2.message, e2.equal?(e)]
            "#,
        ]);
    }

    /// `e.exception("new")` is created via #dup so subclass-defined
    /// instance variables (here `@val`) are preserved without
    /// re-running #initialize.
    #[test]
    fn exception_subclass_initialize_with_keywords() {
        // `Exception.new` routes through the generic `Class#new`, so a
        // subclass-overridden `initialize` — including keyword
        // parameters — must be dispatched (the shape of Rails'
        // `StatementInvalid.new(message, sql:, binds:, connection_pool:)`).
        run_test_once(
            r#"
            class KwErr < StandardError
              attr_reader :extra
              def initialize(msg = nil, extra: nil)
                super(msg)
                @extra = extra
              end
            end
            e = KwErr.new("boom", extra: 1)
            [e.message, e.extra, e.class.name, KwErr.new.message]
            "#,
        );
        // `Exception.exception` stays an alias of `.new`, inherited by
        // subclasses through the singleton-class chain.
        run_test_once(
            r#"
            [Exception.exception("z").class.name, RuntimeError.exception.message,
             ArgumentError.exception("m").message]
            "#,
        );
        // Real keyword arguments on the builtin initializers.
        run_test_once(
            r#"
            k = KeyError.new("m", receiver: :r, key: :k)
            n = NameError.new("m", :nm, receiver: 42)
            f = FrozenError.new("m", receiver: :frozen_recv)
            nm = NoMethodError.new("m", :meth, [1, 2], receiver: :nm_recv)
            [k.message, k.receiver, k.key, n.message, n.name, n.receiver,
             f.receiver, nm.name, nm.args, nm.receiver]
            "#,
        );
        // Error-kind → Ruby-class mapping arms for the base Exception and
        // NotImplementedError.
        run_test_once(
            r#"
            a = (begin; raise Exception, "top"; rescue Exception => e; [e.class.to_s, e.message]; end)
            b = (begin; raise NotImplementedError, "todo"; rescue NotImplementedError => e; [e.class.to_s, e.message]; end)
            a + b
            "#,
        );
    }

    #[test]
    fn exception_method_preserves_subclass_ivars() {
        run_test(
            r#"
            class MonoRubyExceptionTestErr < StandardError
              attr_reader :val
              def initialize(val)
                @val = val
              end
            end
            e  = MonoRubyExceptionTestErr.new(:boom)
            e2 = e.exception("new message")
            [e2.class, e2.message, e2.val]
            "#,
        );
    }

    // -- Exception#backtrace / set_backtrace -------------------------------

    #[test]
    fn backtrace_set_backtrace_merged() {
        run_tests(&[
            // A fresh, never-raised exception has nil backtrace.
            r#"Exception.new.backtrace"#,
            // `set_backtrace(nil)` clears any stored backtrace; subsequent
            // `backtrace` returns nil.
            r#"
            e = RuntimeError.new("m")
            e.set_backtrace(["x.rb:1"])
            e.set_backtrace(nil)
            e.backtrace
            "#,
            // `set_backtrace(String)` stores it as a single-element array.
            r#"
            e = RuntimeError.new("m")
            e.set_backtrace("here.rb:1")
            e.backtrace
            "#,
            // An Array of Strings is stored as-is and reflected in #backtrace.
            r#"
            e = RuntimeError.new("m")
            e.set_backtrace(["a.rb:1", "b.rb:2"])
            e.backtrace
            "#,
        ]);
    }

    /// Bad inputs to set_backtrace raise TypeError.
    #[test]
    fn set_backtrace_typeerror() {
        run_test_error(r#"RuntimeError.new.set_backtrace(:not_a_string)"#);
        run_test_error(r#"RuntimeError.new.set_backtrace([1, 2])"#);
        run_test_error(r#"RuntimeError.new.set_backtrace(["ok", nil])"#);
        run_test_error(r#"RuntimeError.new.set_backtrace([["nested"]])"#);
    }

    /// `Exception#backtrace_locations` returns nil when backtrace is
    /// nil (regression: previously raised NoMethodError on nil#map).
    #[test]
    fn backtrace_locations_nil_when_unset() {
        run_test(r#"Exception.new.backtrace_locations"#);
    }

    /// `Interrupt < SignalException` (A4 in doc/signal.md): the
    /// SIGINT path raises a real `Interrupt`, caught by
    /// `rescue SignalException` and `rescue Exception`, with the
    /// conventional default message. Only assertions that agree with
    /// CRuby are checked here (SignalException's own superclass differs).
    #[test]
    fn interrupt_class_hierarchy() {
        run_test(
            r##"
            [
              Interrupt.superclass.name,
              Interrupt < SignalException,
              Interrupt < Exception,
              Interrupt.new("boom").message,
              Interrupt.new.message,
              (begin; raise Interrupt, "interrupted"; rescue SignalException => e; "#{e.class}: #{e.message}"; end),
              (begin; raise Interrupt; rescue SignalException => e; e.class.name; end),
              (begin; raise Interrupt; rescue Exception => e; e.class.name; end),
            ]
            "##,
        );
    }

    #[test]
    fn non_standard_error_hierarchy() {
        // These classes inherit directly from `Exception`, not
        // `StandardError`, so a bare `rescue` must not catch them.
        run_test(
            r#"
            [
              NoMemoryError, ScriptError, SecurityError, SignalException,
              SystemStackError, LoadError, SyntaxError, NotImplementedError
            ].map { |k| [k.name, k < StandardError, k < Exception] }
            "#,
        );
    }

    #[test]
    fn bare_rescue_only_catches_standard_error() {
        // A bare `rescue` (== `rescue StandardError`) catches StandardError
        // and its subclasses, but a non-StandardError propagates.
        run_test(
            r#"
            def caught?(k)
              begin
                begin
                  raise k
                rescue
                  :caught
                end
              rescue Exception
                :propagated
              end
            end
            [
              caught?(StandardError), caught?(RuntimeError), caught?(ArgumentError),
              caught?(Exception), caught?(NoMemoryError), caught?(ScriptError),
              caught?(SecurityError), caught?(SystemStackError), caught?(NotImplementedError)
            ]
            "#,
        );
        // Inline (modifier) `rescue` also only rescues StandardError.
        run_test(r#"raise(StandardError) rescue 1"#);
        run_test(
            r#"
            begin
              raise(Exception) rescue 1
              :not_reached
            rescue Exception
              :reraised
            end
            "#,
        );
        // A bare `rescue` with a non-local capture target (regression: the
        // capture target's scratch temps must not corrupt the match stack).
        run_test(
            r#"
            class C
              def initialize; @h = {}; end
              def []=(k, v); @h[k] = v; end
              def [](k); @h[k]; end
              def capture(msg)
                raise msg
              rescue => self[:error]
                :caught
              end
            end
            c = C.new
            [c.capture("boom"), c[:error].message]
            "#,
        );
    }

    /// A NoMethodError's message renders the class and the name on every
    /// read. The class's text — a fresh String from the class's own
    /// `name` here — stays reachable while a redefined `Symbol#to_s`
    /// renders the name and collects.
    #[test]
    fn message_rendering_survives_collection_in_symbol_to_s() {
        run_test_once(
            r##"
            class ExcGcFoo
              def self.name = "ExcGcFoo" + "Custom"
            end
            class Symbol
              alias __exc_gc_orig_to_s to_s
              def to_s
                if $exc_gc_in_to_s
                  GC.start
                  $exc_gc_junk = [1, 2].map { _1 }
                end
                __exc_gc_orig_to_s
              end
            end
            begin
              ExcGcFoo.new.exc_gc_missing
            rescue NoMethodError => e
              $exc_gc_in_to_s = true
              m = e.message
              $exc_gc_in_to_s = false
              m
            end
            "##,
        );
    }

    /// `Exception#==` keeps the first `#backtrace` — a fresh Array from a
    /// `#backtrace` that collects, here — reachable while the second one
    /// runs.
    #[test]
    fn exception_eq_survives_collection_in_backtrace() {
        run_test_once(
            r##"
            class ExcGcErr < StandardError
              def backtrace
                GC.start
                $exc_gc_junk = Array.new(2000) { Object.new }
                ["a:1", "b:2"].map { |s| s + "" }
              end
            end
            r = []
            10.times { r << (ExcGcErr.new("x") == ExcGcErr.new("x")) }
            r.uniq
            "##,
        );
    }
}
