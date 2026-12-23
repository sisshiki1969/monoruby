use super::*;
use crate::ast::CmpKind;
#[cfg(target_arch = "x86_64")]
use jitgen::{BinaryInlineOutcome, JitContext};
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, BinaryInlineOutcome, JitContext};

//
// BasicObject class and Object class
//

/// The methods of this file that belong to `Kernel` rather than `Object`
/// (`Kernel.instance_method(:freeze)` finds them, and a module's method
/// search does not reach `Object`). Called from `kernel::init`, since
/// `Kernel` does not exist yet when [`init`] runs.
pub(super) fn init_kernel(globals: &mut Globals, kernel_class: ClassId) {
    // CRuby defines `===` on Kernel, NOT on BasicObject. Keeping it on
    // BasicObject would trap `===` for BasicObject subclasses (like
    // mspec's `SpecPositiveOperatorMatcher`) instead of routing through
    // `method_missing`, breaking the `actual.should === expected` idiom.
    let case_eq_def = || builtin_sig("===", CASE_EQ_SIG).inline(inline_gen2!(case_eq_gen));
    globals.define_builtin(kernel_class, case_eq_def());
    // `nil`, `true` and `false` have a `===` of their own in CRuby — the
    // same `case_equal` (`rb_equal`: identity, then `==`), defined on
    // NilClass, TrueClass and FalseClass as well as on Kernel — so
    // `nil.method(:===).owner` is NilClass (#2017).
    globals.define_builtin(NIL_CLASS, case_eq_def());
    // One function for the two boolean classes, as for every method the
    // JIT resolves on the shared inline-cache class `BOOL_CLASS`
    // (`bool_class::define_bool_method`): a `true === x` site compiles
    // for both.
    let bool_teq = globals.define_builtin(TRUE_CLASS, case_eq_def());
    globals.store.add_method(
        FALSE_CLASS,
        IdentId::_TEQ,
        bool_teq,
        crate::executor::Visibility::Public,
    );
    globals.define_builtin_func(kernel_class, "freeze", freeze, 0);
    globals.define_builtin(
        kernel_class,
        builtin("frozen?", frozen, 0)
            .inline(inline_gen2!(object_frozen))
            .any_receiver(),
    );
}

pub(super) fn init(globals: &mut Globals) {
    // BasicObject methods

    // Bootstrap-only default constructor (overridden by startup.rb with the
    // Ruby `def initialize; end`, whose `ISeqHint::ConstReturn` lets the JIT
    // fold the call away). Needed before basic_object.rb loads.
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("initialize", bo_initialize, 0).private(),
    );
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("__for_counted_q", bo_for_counted_q, 0).private(),
    );
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("__id__", object_id, 0)
            .inline(inline_gen2!(object_object_id))
            .any_receiver(),
    );
    // `equal?` is an alias of `==` on BasicObject (they share one method
    // entry/FuncId), so `BasicObject.instance_method(:equal?) ==
    // BasicObject.instance_method(:==)` holds — see ruby/spec
    // core/basicobject/equal_spec.rb.
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin_sig("==", EQ_SIG)
            .aliases(&["equal?"])
            .inline(inline_gen2!(super::symbol::symbol_eq))
            .any_receiver(),
    );
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("!", not_, 0)
            .inline(inline_gen2!(object_not))
            .any_receiver(),
    );
    let neq_fid = globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("!=", ne, 1).inline(inline_gen2!(object_ne)),
    );
    globals.store.set_default_neq(neq_fid);
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin_sig("instance_eval", INSTANCE_EVAL_SIG).effect(Effect::EVAL),
    );
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin_sig("instance_exec", INSTANCE_EXEC_SIG).effect(Effect::EVAL),
    );

    let send_fid = globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin_sig("__send__", crate::builtins::SEND_SIG)
            .inline(inline_gen2!(crate::builtins::object_send)),
    );
    globals.store.record_object_send_fid(send_fid);
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin_sig("method_missing", BO_METHOD_MISSING_SIG).private(),
    );
    // hook methods (no-op by default, overridden by startup.rb)
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("singleton_method_added", bo_noop_hook, 1).private(),
    );
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("singleton_method_removed", bo_noop_hook, 1).private(),
    );
    globals.define_builtin(
        BASIC_OBJECT_CLASS,
        builtin("singleton_method_undefined", bo_noop_hook, 1).private(),
    );
}

///
/// ### BasicObject#__for_counted_q
///
/// - __for_counted_q -> false
///
/// `Integer#__for_counted_q` for an end of the Range of a `for` that is
/// no number: the loop is `(a..self).each`, whatever that does (an
/// endless Range for `nil`, `bad value for range` for a String).
///
#[monoruby_builtin]
fn bo_for_counted_q(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(false))
}

///
/// ### BasicObject#initialize
///
/// Bootstrap default; startup.rb replaces it with the Ruby no-op.
///
#[monoruby_builtin]
fn bo_initialize(_: &mut Executor, _: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::nil())
}

/// No-op hook for singleton_method_added/removed/undefined (overridden by startup.rb).
#[monoruby_builtin]
fn bo_noop_hook(_: &mut Executor, _: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::nil())
}

///
/// ### Object#freeze
///
/// - freeze -> self
///
/// Freezes the object, preventing further modification.
///
#[monoruby_builtin]
fn freeze(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut self_val = lfp.self_val();
    if !self_val.is_packed_value() {
        // `rb_str_freeze` is a modification of the String as far as a
        // temporary lock goes (`rb_str_locktmp`).
        if self_val.is_str_tmplocked() && !self_val.is_frozen() {
            return Err(MonorubyErr::str_tmplocked());
        }
        self_val.set_frozen();
        // Freezing an object also freezes its singleton class, if one has
        // already been created (CRuby "Frozen properties").
        if let Some(singleton) = globals.store.has_singleton(self_val) {
            singleton.as_val().set_frozen();
        }
    }
    Ok(self_val)
}

///
/// ### Object#frozen?
///
/// - frozen? -> bool
///
/// Returns true if the object is frozen.
///
#[monoruby_builtin]
fn frozen(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().is_frozen()))
}

/// Reads only the receiver Value, so it keeps firing where the class is
/// unproven: the predicate reads
/// the Value tag and the RValue header only — packed values are frozen,
/// heap Numerics are frozen, everything else tests the header FROZEN bit
/// (`emit_frozen_pred` mirrors `Value::is_frozen` exactly, chilled strings
/// included: their FROZEN bit is clear, so they report false).
pub(super) fn object_frozen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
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
    state.load(ir, recv, GP::Rdi);
    ir.inline(move |r#gen, _, _, _| r#gen.emit_frozen_pred());
    state.def_rax2acc(ir, dst);
    true
}

///
/// ### BasicObject#method_missing
///
#[monoruby_builtin]
fn bo_method_missing(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    // `raise_method_missing`: the first argument must be the Symbol of
    // the method that was not found.
    let name = match args.first() {
        None => return Err(MonorubyErr::argumenterr("no method name given")),
        Some(name) => match name.try_symbol() {
            Some(name) => name,
            None => {
                let class = name.real_class(&globals.store).id();
                return Err(MonorubyErr::argumenterr(format!(
                    "method name must be a Symbol but {} is given",
                    globals.store.get_class_name(class)
                )));
            }
        },
    };
    let recv = lfp.self_val();
    // The call style shapes the error, mirroring CRuby's default
    // method_missing: a failed "variable call" (bare identifier —
    // could as well have been a local variable) raises NameError, and
    // a failed `super` raises the super-flavored NoMethodError.
    use crate::executor::MethodMissingStyle;
    let style = vm.take_method_missing_style();
    // How the receiver is named — a class by its Ruby-level `#name` —
    // is settled when the message is read, as CRuby's
    // `name_err_mesg_to_str` does (`MonorubyErr::class_span`).
    match style {
        MethodMissingStyle::VCall => {
            // `undefined local variable or method 'name' for <recv>`,
            // carrying the receiver on `#receiver`.
            return Err(MonorubyErr::undefined_local_or_method(
                &globals.store,
                name,
                recv,
            ));
        }
        MethodMissingStyle::Super => {
            // A `super` is a function call (`VM_CALL_FCALL`).
            let err = MonorubyErr::no_method_error(
                &globals.store,
                "super: no superclass method '",
                name,
                recv,
                "' for ",
            );
            let call_args = Value::array_from_iter(args.iter().skip(1).cloned());
            return Err(no_method_error_with_args(globals, err, call_args, true));
        }
        MethodMissingStyle::Plain | MethodMissingStyle::FCall => {}
    }
    // Reaching the default `method_missing` while the method actually
    // exists means the call violated visibility (a private method called
    // with an explicit receiver, or an inaccessible protected method).
    // CRuby reports these as "private/protected method … called" rather
    // than "undefined method".
    use crate::executor::Visibility;
    let visibility = match globals.store.check_method_for_class(recv.class(), name) {
        Some(entry) if entry.func_id().is_some() => Some(entry.visibility()),
        _ => None,
    };
    match visibility {
        Some(Visibility::Private) => Err(MonorubyErr::no_method_error(
            &globals.store,
            "private method '",
            name,
            recv,
            "' called for ",
        )),
        Some(Visibility::Protected) => Err(MonorubyErr::no_method_error(
            &globals.store,
            "protected method '",
            name,
            recv,
            "' called for ",
        )),
        _ => {
            // A genuine NoMethodError carries the call arguments on
            // `#args` (`args[0]` is the method name; the rest are the
            // call arguments).
            let err = MonorubyErr::no_method_error(
                &globals.store,
                "undefined method '",
                name,
                recv,
                "' for ",
            );
            let call_args = Value::array_from_iter(args.iter().skip(1).cloned());
            // `private_call?`: the call was written as a function call
            // (CRuby's `last_call_status & MISSING_FCALL`).
            let private_call = style == MethodMissingStyle::FCall;
            Err(no_method_error_with_args(
                globals,
                err,
                call_args,
                private_call,
            ))
        }
    }
}

/// Re-materialize a NoMethodError so it also carries `#args`. The
/// `NotMethod` error's name / receiver are transferred onto a
/// pre-built exception object (via `take_ex_obj`'s standard path) and
/// the arguments array is attached as the hidden `/args` ivar, and
/// `private_call` — whether the call was written as a function call —
/// as `/private_call` (`NoMethodError#private_call?`).
fn no_method_error_with_args(
    globals: &mut Globals,
    err: MonorubyErr,
    call_args: Value,
    private_call: bool,
) -> MonorubyErr {
    let (name, receiver) = match err.kind() {
        MonorubyErrKind::NotMethod { name, receiver } => (*name, *receiver),
        _ => (None, None),
    };
    let mut exc = Value::new_exception_from(err.message().to_string(), NO_METHOD_ERROR_CLASS);
    // The pre-built object shows the name where the error did.
    exc.is_exception_mut().unwrap().name_span = err.name_span;
    exc.is_exception_mut().unwrap().class_span = err.class_span;
    // A name that is not UTF-8 text is in the message as its own bytes.
    exc.is_exception_mut().unwrap().raw_message = err.raw_message.clone();
    if let Some(name) = name {
        let _ = globals
            .store
            .set_ivar(exc, IdentId::_NAME, Value::symbol(name));
    }
    if let Some(receiver) = receiver {
        let _ = globals
            .store
            .set_ivar(exc, IdentId::_RECEIVER, receiver);
    }
    let _ = globals
        .store
        .set_ivar(exc, IdentId::get_id("/args"), call_args);
    if private_call {
        let _ = globals.store.set_ivar(
            exc,
            IdentId::get_id("/private_call"),
            Value::bool(true),
        );
    }
    err.with_original(exc)
}

/// The NoMethodError of a call by a name no Symbol exists for
/// (`rb_make_no_method_exception` from `send`): `#name` is the String
/// the caller gave, as it is in the message.
pub(crate) fn no_method_error_unknown(
    globals: &mut Globals,
    receiver: Value,
    name: Value,
    args: &[Value],
    private_call: bool,
) -> MonorubyErr {
    let inner = name.as_rstring_inner();
    let (bytes, enc) = (inner.as_bytes().to_vec(), inner.encoding());
    let (desc, class_len) = MonorubyErr::receiver_description(&globals.store, receiver);
    let raw = [
        b"undefined method '".as_slice(),
        &bytes,
        b"' for ",
        desc.as_bytes(),
    ]
    .concat();
    let mut err = MonorubyErr::with_message(
        MonorubyErrKind::NotMethod {
            name: None,
            receiver: Some(receiver),
        },
        String::from_utf8_lossy(&raw).into_owned(),
    )
    .showing_class(class_len, 0);
    // A name that is not UTF-8 is shown as its own bytes.
    if std::str::from_utf8(&raw).is_err() {
        err.raw_message = Some((raw, enc));
    }
    let call_args = Value::array_from_iter(args.iter().cloned());
    let err = no_method_error_with_args(globals, err, call_args, private_call);
    if let Some(exc) = err.original {
        let _ = globals.store.set_ivar(exc, IdentId::_NAME, name);
    }
    err
}

///
/// ### BasicObject#!
///
/// - !obj -> bool
///
/// Returns the boolean negation of the object.
///
#[monoruby_builtin]
fn not_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(!lfp.self_val().as_bool()))
}

fn object_not(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo { recv, dst, .. } = *callsite;
    if state.is_truthy(recv) {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(false));
        }
    } else if state.is_falsy(recv) {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(true));
        }
    } else {
        state.load(ir, recv, GP::Rdi);
        // Pure-LIR predicate (no arch-specific closure): Rax = !Rdi.
        ir.not_to_bool(GP::Rax, GP::Rdi);
        state.def_rax2acc(ir, dst);
    }
    true
}

#[monoruby_builtin]
fn eq(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr, arg0: Value) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().id() == arg0.id()))
}

///
/// ### BasicObject#!=
///
/// - self != other -> bool
///
/// The only `!=` there is, as in CRuby: `rb_obj_not_equal`, `!(self ==
/// other)`. It is C there and calls `==` with `rb_funcall`, so a private
/// `==` is callable and a refinement of `==` is not seen
/// (`Executor::eq_values_funcall`).
#[monoruby_builtin]
fn ne(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let other = lfp.arg(0);
    // Two Strings, the pair the JIT sends here most (it inlines the
    // immediates, and a String against a constant): `String#==`'s own
    // answer for them, without the generic unpacking.
    if let Some(lhs) = self_val.is_plain_rstring_inner()
        && let Some(rhs) = other.is_rstring_inner()
        && !globals
            .store
            .basic_op_globally_redefined_for(STRING_CLASS, IdentId::_EQ)
        && !globals.store.native_traced()
    {
        return Ok(Value::bool(*lhs != *rhs));
    }
    // The optimized `==` dispatch (builtin fast paths first, a memoized
    // lookup otherwise) — the same policy `ne_values_vis` applies when
    // `!=` resolves to this default — with a native `==` run in this very
    // frame.
    Ok(Value::bool(vm.default_ne_in_frame(globals, lfp, pc)?))
}

///
/// JIT-inline the default `!=` where the `==` it negates is a builtin
/// with an inline form of its own, so that `a != b` is neither a call of
/// `!=` nor one of `==` and feeds the branch of an `if` directly:
///
/// - `BasicObject#==` (nil, true, false, any object whose class defines
///   no `==`) and `Symbol#==` compare the two words;
/// - `Integer#==` and `Float#==` are the numeric compare
///   (`integer_cmp_inline` / `float_cmp_inline`);
/// - `String#==` against a constant (`string_ne_gen`).
///
/// No class has a `!=` of its own, as in CRuby (#1938, #1964), so this is
/// the generator behind every `!=` the JIT inlines. The `==` asked about
/// is the one `rb_funcall` finds — no refinement (#1967). What the code
/// assumes beyond the call site's own resolution of `!=` is that
/// resolution of `==`, recorded for the class-version salvage: a `==`
/// defined on the receiver's class later recompiles the site, which then
/// declines here and calls the builtin. (The guard-free firing of an
/// `Integer` / `Float` / `String` site stands on the `(class, "!=")`
/// basic-op pair instead, which a redefinition of the class's `==` takes
/// down with it — `Store::set_bop_redefine`.)
///
fn object_ne(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    // The receiver's class has to be proven (behind a class-set guard it is
    // one of several, left to the call).
    let Some((recv_class, eq_fid)) =
        recv_class.and_then(|class| Some((class, ctx.funcall_eq(class)?)))
    else {
        return false;
    };
    let builtin_eq =
        |class: ClassId| store.basic_op_armed_func(class, IdentId::_EQ) == Some(eq_fid);
    let fired = if store.is_identity_eq(eq_fid) {
        let CallSiteInfo {
            dst, recv, args, ..
        } = *callsite;
        if let (Some(lhs), Some(rhs)) =
            (state.is_symbol_literal(recv), state.is_symbol_literal(args))
        {
            if let Some(dst) = dst {
                state.def_C(dst, Immediate::bool(lhs != rhs));
            }
        } else if let Some(dst) = ctx.wants_cond_flags(dst) {
            let flags = state.gen_identity_cmp_flags(ir, CmpKind::Ne, dst, recv, args);
            ctx.set_cond_flags(dst, flags);
        } else {
            state.gen_identity_cmp(ir, CmpKind::Ne, dst, recv, args);
        }
        true
    } else if recv_class == CachedClass::INTEGER && builtin_eq(INTEGER_CLASS) {
        let outcome =
            numeric::integer_cmp_inline(CmpKind::Ne, state, ir, ctx, store, callid, arg_class);
        matches!(outcome, BinaryInlineOutcome::Done)
    } else if recv_class == CachedClass::FLOAT && builtin_eq(FLOAT_CLASS) {
        let outcome =
            numeric::float_cmp_inline(CmpKind::Ne, state, ir, ctx, store, callid, arg_class);
        matches!(outcome, BinaryInlineOutcome::Done)
    } else if recv_class == CachedClass::STRING && builtin_eq(STRING_CLASS) {
        string::string_ne_gen(state, ir, ctx, store, callid, Some(recv_class), arg_class)
    } else {
        false
    };
    if fired {
        ctx.assume_funcall_eq(recv_class, eq_fid);
    }
    fired
}

///
/// JIT-inline `Kernel#===` (and the `===` of `nil`, `true` and `false`,
/// which is the same function) for a receiver whose `==` is object
/// identity: `rb_equal` answers `true` for the identical object and asks
/// the receiver's `==` otherwise, so the whole test is a compare of the
/// two words — `case x when nil`, `when true`, `when SOME_OBJECT`. It
/// feeds the branch of the `case` directly (#2630).
///
/// The `==` asked about is the one `rb_funcall` finds — no refinement —
/// and its resolution is recorded for the class-version salvage, as
/// `object_ne` does: a `==` defined on the receiver's class later
/// recompiles the site, which then declines here and calls the builtin.
/// (A site fired guard-free for `nil` / `true` / `false` stands on the
/// `(class, "===")` basic-op pair as well, which a redefinition of the
/// class's `==` takes down with it — `Store::set_bop_redefine`.)
///
fn case_eq_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    // The receiver's class has to be proven (behind a class-set guard it is
    // one of several, left to the call), and its `==` has to be identity.
    let Some((recv_class, eq_fid)) = recv_class
        .and_then(|class| Some((class, ctx.funcall_eq(class)?)))
        .filter(|&(_, eq_fid)| store.is_identity_eq(eq_fid))
    else {
        return false;
    };
    let CallSiteInfo {
        dst, recv, args, ..
    } = *callsite;
    // `nil` is the only instance of its class, so a proven class on the
    // other side decides the test: the `when nil` of a `case` whose
    // subject an earlier `when SomeClass` guarded.
    let decided = match (state.class(recv), state.class(args)) {
        (Some(NIL_CLASS), Some(other)) | (Some(other), Some(NIL_CLASS)) => {
            Some(other == NIL_CLASS)
        }
        _ => None,
    };
    if let Some(answer) = decided {
        state.def_C(dst, Immediate::bool(answer));
    } else if let Some(dst) = ctx.wants_cond_flags(dst) {
        let flags = state.gen_identity_cmp_flags(ir, CmpKind::Eq, dst, recv, args);
        ctx.set_cond_flags(dst, flags);
    } else {
        state.gen_identity_cmp(ir, CmpKind::Eq, dst, recv, args);
    }
    ctx.assume_funcall_eq(recv_class, eq_fid);
    true
}

/// Default `Object#===` — identical objects compare true without consulting
/// `==` (CRuby's `rb_equal` fast path, observable when `==`/`equal?` are
/// overridden to lie), otherwise delegates to `==` so that subclasses which
/// override `==` get consistent `case` behaviour.
#[monoruby_builtin]
fn case_eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if self_val.id() == other.id() {
        return Ok(Value::bool(true));
    }
    vm.eq_values_funcall(globals, self_val, other)
}

///
/// ### BasicObject#__id__
///
/// - object_id -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/object_id.html]
#[monoruby_builtin]
pub(super) fn object_id(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::integer(lfp.self_val().object_id() as i64))
}

/// Reads only the receiver Value, so it keeps firing where the class is
/// unproven: `Value::object_id()` works
/// on the raw Value bits, correct for any receiver.
pub(super) fn object_object_id(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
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
    let CallSiteInfo { recv, dst: ret, .. } = *callsite;
    state.load(ir, recv, GP::Rdi);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| r#gen.emit_object_id());
    ir.fpr_restore(using_fpr);
    state.def_rax2acc(ir, ret);
    true
}

///
/// Object.new
///
/// - new -> Object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/s/new.html]
#[monoruby_builtin]
fn object_new(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let class = lfp.self_val().as_class_id();
    let obj = Value::object(class);
    vm.invoke_method_inner(
        globals,
        IdentId::INITIALIZE,
        obj,
        &lfp.arg(0).as_array(),
        lfp.block(),
        None,
    )?;
    Ok(obj)
}

///
/// ### BasicObject#instance_exec
///
/// - instance_exec(*args) {|*args| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/BasicObject/i/instance_exec.html]
#[monoruby_builtin]
fn instance_exec(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] args: &[Value],
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // CRuby's message here has no "(yield)".
    let bh = lfp
        .block()
        .ok_or_else(|| MonorubyErr::localjumperr("no block given"))?;
    let data = vm.get_block_data(globals, bh)?;
    // The keywords go to the block as keywords, for its own parameters
    // to take or to fold into a trailing Hash (#2873).
    let kw = proc::passed_keywords(kw);
    vm.push_instance_eval_context(self_val);
    let res = vm.invoke_block_with_self(globals, &data, self_val, args, kw);
    vm.pop_class_context();
    res
}

/// ### BasicObject#instance_eval
///
/// - instance_eval(expr, filename = "(eval)", lineno = 1) -> object
/// - instance_eval {|obj| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/BasicObject/i/instance_eval.html]
#[monoruby_builtin]
fn instance_eval(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let self_val = lfp.self_val();
    vm.push_instance_eval_context(self_val);
    let res = instance_eval_inner(vm, globals, rest.as_val(), lfp.block(), self_val, pc);
    vm.pop_class_context();
    res
}

fn instance_eval_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    block: Option<BlockHandler>,
    self_val: Value,
    pc: BytecodePtr,
) -> Result<Value> {
    let args = arg0.as_array();
    let argc = args.len();
    if let Some(bh) = block {
        if argc > 0 {
            return Err(MonorubyErr::wrong_number_of_arg(0, argc));
        }
        let data = vm.get_block_data(globals, bh)?;
        vm.invoke_block_with_self(globals, &data, self_val, &[self_val], None)
    } else if argc >= 1 && argc <= 3 {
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
        let path = if argc >= 2 {
            crate::builtins::eval_file_name(vm, globals, args[1])?
        } else {
            let caller_loc = globals.store.get_caller_loc(caller_cfp, Some(pc));
            format!("(eval at {})", caller_loc)
        };
        let lineno: i64 = if argc >= 3 {
            args[2].num2long(vm, globals)?
        } else {
            1
        };
        let src_encoding = crate::builtins::eval_src_encoding(args[0]);
        // CRuby's instance_eval cref holds the receiver and a
        // "singleton" flag: constants are read through `CLASS_OF(self)`
        // and the singleton class is made only when something is
        // defined in the body (`CREF_CLASS_FOR_DEFINITION`) — so an
        // eval that defines nothing leaves the receiver without one,
        // and a receiver that cannot have one (an Integer, a Symbol, an
        // fstring) is evaluated all the same. The body's innermost
        // lexical class starts as the receiver's class as it is and
        // follows it from there; see `Executor::instance_eval_frame`.
        let receiver_class = self_val.class();
        let script = super::tracepoint::eval_script(globals, args[0], &expr);
        let fid = globals.compile_script_eval(
            expr,
            path,
            outer_cfp,
            Some(receiver_class),
            lineno,
            src_encoding,
        );
        let fid = vm.warned(globals, fid)?;
        // Constant lookup inside the body checks the receiver's class
        // between the singleton class and the caller's lexical scopes
        // (CRuby); see `ISeqInfo::instance_eval_class`.
        let real_class = self_val.real_class(&globals.store).id();
        if let Some(info) = globals.store.iseq_mut(fid) {
            info.instance_eval_class = Some(real_class);
        }
        vm.flush_compile_warnings(globals);
        if let Some(script) = script {
            super::tracepoint::script_compiled(vm, globals, script, Some(fid))?;
        }
        let proc = ProcData::new(outer_cfp.lfp(), fid);
        vm.invoke_block_with_self(globals, &proc, self_val, &[], None)
    } else {
        Err(MonorubyErr::wrong_number_of_arg_range(argc, 1..=3))
    }
}

#[cfg(test)]
mod tests;
