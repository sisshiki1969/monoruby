//!
//! Setting, taking and raising errors, and the exception backtrace.
//!

use super::*;

impl Executor {
    pub fn set_error(&mut self, err: MonorubyErr) {
        assert_eq!(self.exception, None);
        self.exception = Some(err);
    }

    pub(crate) fn take_error(&mut self) -> MonorubyErr {
        std::mem::take(&mut self.exception).unwrap()
    }

    /// An exception is leaving a frame that stopped inside rescue
    /// clauses (or the exception path's copy of an `ensure` body), and
    /// `outermost` is what `$!` was before the outermost of them: `$!`
    /// goes back to it, as it does when a clause is left any other way.
    /// Whoever catches the exception without a `rescue` of its own (a
    /// builtin that takes the error and goes on, `Integer(obj,
    /// exception: false)`) then finds `$!` as CRuby leaves it. The
    /// exception's implicit cause is `$!` at the raise, read only when
    /// the object is made, so it is noted first.
    pub(crate) fn leave_rescue_clauses(&mut self, outermost: Value) {
        let handled = self.current_exception();
        if let Some(err) = &mut self.exception
            && err.handled_at_raise.is_none()
        {
            err.handled_at_raise = Some(handled);
        }
        self.errinfo = outermost;
    }

    /// Run `f` with the pending error (if any) set aside, rooted, and
    /// put it back afterwards. An error `f` leaves pending is dropped.
    pub(crate) fn with_pending_error_held<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let held = self.exception.take();
        let is_held = held.is_some();
        self.held_errors.extend(held);
        let res = f(self);
        self.exception = if is_held {
            self.held_errors.pop()
        } else {
            None
        };
        res
    }

    pub(crate) fn discard_error(&mut self) {
        self.exception = None
    }

    ///
    /// The pending error is a FrozenError the interpreter built, and its
    /// message still shows the receiver in the builtin form: ask the
    /// receiver's `inspect` method, as CRuby's `rb_error_frozen_object`
    /// does at the raise (`rb_inspect`).
    ///
    /// Called where the error first meets code that can run Ruby: the
    /// first frame it reaches (`handle_error`), which is before any
    /// `ensure` body, and where an exception object is made of it
    /// (`take_ex_obj`), for an error that Rust or C catches before that.
    /// An exception `inspect` raises is the pending one afterwards.
    ///
    #[inline]
    pub(crate) fn show_frozen_receiver(&mut self, globals: &mut Globals) {
        if let Some(err) = &self.exception
            && matches!(err.frozen_receiver, FrozenReceiver::Unshown { .. })
        {
            self.show_frozen_receiver_cold(globals);
        }
    }

    #[cold]
    fn show_frozen_receiver_cold(&mut self, globals: &mut Globals) {
        let err = self.exception.as_mut().unwrap();
        let builtin = match err.frozen_receiver {
            FrozenReceiver::Unshown { at, end } => Some((at, end)),
            _ => None,
        };
        err.frozen_receiver = FrozenReceiver::Shown;
        let MonorubyErrKind::Frozen(Some(receiver)) = err.kind else {
            return;
        };
        // `inspect` of this receiver is running for another FrozenError,
        // and raised this one: CRuby's `rb_exec_recursive` gives up there.
        let recursive = self.held_errors.iter().any(|held| {
            held.frozen_receiver == FrozenReceiver::Showing
                && matches!(held.kind, MonorubyErrKind::Frozen(Some(v)) if v.id() == receiver.id())
        });
        if recursive {
            let err = self.exception.as_mut().unwrap();
            err.show_frozen_receiver(
                &globals.store,
                receiver,
                b" ...",
                crate::value::Encoding::UsAscii,
                None,
            );
            return;
        }
        self.exception.as_mut().unwrap().frozen_receiver = FrozenReceiver::Showing;
        // The error is held, and with it the receiver, while Ruby runs.
        let shown = self.with_pending_error_held(|vm| {
            crate::builtins::encoding::rb_inspect(vm, globals, receiver)
        });
        match shown {
            Ok(shown) => {
                let err = self.exception.as_mut().unwrap();
                err.frozen_receiver = FrozenReceiver::Shown;
                let inner = shown.as_rstring_inner();
                err.show_frozen_receiver(
                    &globals.store,
                    receiver,
                    inner.as_bytes(),
                    inner.encoding(),
                    builtin,
                );
            }
            // `inspect` raised: that exception takes the place of the
            // FrozenError.
            Err(raised) => self.exception = Some(raised),
        }
    }

    /// Whether anything is remembered about any call into C that this
    /// executor is inside (`callback_notes`): the one test a call makes
    /// when it returns.
    #[inline(always)]
    pub(crate) fn has_callback_notes(&self) -> bool {
        !self.callback_notes.is_empty()
    }

    /// What is remembered about the call into C `call`, which is the
    /// innermost one.
    fn notes_of(&self, call: usize) -> impl Iterator<Item = &CallbackNote> {
        self.callback_notes
            .iter()
            .rev()
            .take_while(move |(c, _)| *c == call)
            .map(|(_, note)| note)
    }

    /// Whether a callback made under the call into C `call` has failed.
    pub(crate) fn callback_failed(&self, call: usize) -> bool {
        self.notes_of(call)
            .any(|note| matches!(note, CallbackNote::Error(_)))
    }

    /// A callback made under the call into C `call` failed with `err`.
    pub(crate) fn stash_callback_error(&mut self, call: usize, err: MonorubyErr) {
        self.callback_notes.push((call, CallbackNote::Error(err)));
    }

    /// The number of the innermost call into C, `call`: `new`, unless it
    /// has been given one before.
    pub(crate) fn callback_serial(&mut self, call: usize, new: impl FnOnce() -> u64) -> u64 {
        let known = self.notes_of(call).find_map(|note| match note {
            CallbackNote::Serial(n) => Some(*n),
            _ => None,
        });
        known.unwrap_or_else(|| {
            let n = new();
            self.callback_notes.push((call, CallbackNote::Serial(n)));
            n
        })
    }

    /// Have `f(data)` run when the innermost call into C, `call`, returns.
    pub(crate) fn note_callback_return(
        &mut self,
        call: usize,
        f: unsafe extern "C" fn(*mut std::ffi::c_void),
        data: *mut std::ffi::c_void,
    ) {
        self.callback_notes
            .push((call, CallbackNote::Return(f, data)));
    }

    /// Forget the call into C `call`, which has returned. The error of a
    /// callback made under it, if one failed.
    #[cold]
    #[inline(never)]
    pub(crate) fn take_callback_error(&mut self, call: usize) -> Option<MonorubyErr> {
        let mut res = None;
        while let Some((_, note)) = self.callback_notes.pop_if(|(c, _)| *c == call) {
            match note {
                CallbackNote::Error(err) => res = Some(err),
                CallbackNote::Serial(_) => {}
                // SAFETY: the function and its argument are what C code
                // handed over for this (`MrApi::foreign_return`).
                CallbackNote::Return(f, data) => unsafe { f(data) },
            }
        }
        res
    }

    /// The exception the running `rescue` clauses are handling,
    /// fiber-local: what a clause saves and puts back. `$!` is
    /// [`Self::current_exception`].
    pub(crate) fn errinfo(&self) -> Value {
        self.errinfo
    }

    /// The exception currently being handled (`$!`), fiber-local: a
    /// `rescue` clause's, or else what a C extension is handling.
    pub(crate) fn current_exception(&self) -> Value {
        if self.errinfo.is_nil() {
            self.c_exception()
        } else {
            self.errinfo
        }
    }

    /// `rb_errinfo`.
    pub(crate) fn c_exception(&self) -> Value {
        match self.c_errinfo.is_exception() {
            Some(ex) if !ex.is_nonlocal_exit() => self.c_errinfo,
            _ => Value::nil(),
        }
    }

    /// What the C extension's innermost `rb_protect` caught, a boxed
    /// non-local exit included.
    pub(crate) fn c_errinfo(&self) -> Value {
        self.c_errinfo
    }

    pub(crate) fn set_c_errinfo(&mut self, val: Value) {
        self.c_errinfo = val;
    }

    /// An error is unwinding a Ruby frame, whose handlers a C extension's
    /// exception is no longer current in (CRuby's `vm_exec` clears
    /// `ec->errinfo` as it enters one). It may be the implicit cause of
    /// the error, read only when the object is made, so it is noted first.
    pub(crate) fn leave_c_errinfo(&mut self) {
        if self.c_errinfo.is_nil() {
            return;
        }
        let handled = self.current_exception();
        if let Some(err) = &mut self.exception
            && err.handled_at_raise.is_none()
        {
            err.handled_at_raise = Some(handled);
        }
        self.c_errinfo = Value::nil();
    }

    pub(crate) fn set_errinfo(&mut self, val: Value) {
        self.errinfo = val;
    }

    ///
    /// Move the current in-flight error out of `exception` and stash it as
    /// the deferred unwind for frame *lfp*, so the frame's `ensure` body
    /// can run with an empty error slot. Restored by [`Self::finish_ensure`]
    /// at `EnsureEnd`.
    ///
    pub(crate) fn defer_unwind(&mut self, lfp: Lfp) {
        let err = self.take_error();
        // At most one deferred unwind per frame: replacing an existing
        // entry for the same frame means the previous (inner) `ensure`'s
        // `EnsureEnd` was bypassed by this new unwind and is abandoned.
        if let Some((top_lfp, slot)) = self.deferred_unwind.last_mut() {
            if *top_lfp == lfp {
                *slot = err;
                return;
            }
        }
        self.deferred_unwind.push((lfp, err));
        self.sync_deferred_top();
    }

    ///
    /// Follow the frames that were moved to the heap since their unwind
    /// was deferred. An `ensure` body that makes a closure (or a
    /// `Binding`) promotes its frame, and with it the frames outside it:
    /// the deferral keyed by the old stack address would then match none
    /// of the `EnsureEnd` / `Ret` / error-exit checks of its frame, which
    /// all see the heap copy — the parked `throw` or `Fiber#kill` was
    /// lost, and the entry outlived its frame. Called after every
    /// promotion on this executor's frame chain.
    ///
    pub(crate) fn rekey_promoted_deferrals(&mut self) {
        if self.deferred_unwind.is_empty() {
            return;
        }
        for (lfp, _) in &mut self.deferred_unwind {
            // SAFETY: a deferral belongs to a frame that is still running
            // its `ensure` (or an enclosing one): it is dropped when the
            // frame is left.
            if let Some(heap) = unsafe { lfp.promoted() } {
                *lfp = heap;
            }
        }
        self.sync_deferred_top();
    }

    /// Re-sync the [`Self::deferred_top_lfp`] mirror after any mutation of
    /// `deferred_unwind`.
    pub(super) fn sync_deferred_top(&mut self) {
        self.deferred_top_lfp = self.deferred_unwind.last().map(|(l, _)| *l);
    }

    ///
    /// `EnsureEnd` hook for frame *lfp*. If the just-finished `ensure` body
    /// raised a new error, that error supersedes any deferred unwind for
    /// this frame (CRuby: a `raise`/`return`/`throw` in an `ensure`
    /// overrides the original). Otherwise the deferred unwind (if any) is
    /// re-raised. Returns `true` when an error is pending afterwards (the
    /// caller must re-enter `entry_raise`).
    ///
    pub(crate) fn finish_ensure(&mut self, lfp: Lfp) -> bool {
        let top_is_mine = matches!(self.deferred_unwind.last(), Some((l, _)) if *l == lfp);
        if self.exception.is_some() {
            if top_is_mine {
                self.deferred_unwind.pop();
                self.sync_deferred_top();
            }
            return true;
        }
        if top_is_mine {
            let (_, err) = self.deferred_unwind.pop().unwrap();
            self.sync_deferred_top();
            // `exception` is `None` here, so the `set_error` guard holds.
            self.set_error(err);
            return true;
        }
        false
    }

    ///
    /// [`Self::finish_ensure`] for a compiled `EnsureEnd` whose region has
    /// JIT-spliced non-local exits (`doc`: issue #1185). Classifies the
    /// deferred unwind so the compiled code can take its specialized
    /// teardown instead of re-raising:
    ///
    /// - `0`: nothing pending — continue on the normal path.
    /// - `1`: an error is pending (`ensure` body raised, superseding any
    ///   deferral; or the deferral is not one the compiled teardown can
    ///   deliver) — the caller re-enters `entry_raise`.
    /// - `2`: a spliced `break` — `val` is the break value; the caller runs
    ///   its `BlockBreakSpecialized` teardown.
    /// - `3`: a spliced non-local `return` targeting this frame's outermost
    ///   method frame — `val` is the return value; the caller runs its
    ///   `MethodRetSpecialized` teardown.
    ///
    /// The compiled `EnsureEnd` sees a deferral only when compiled code
    /// parked it (the splice): a VM-parked deferral means the frame is
    /// being *interpreted* through the handler, whose `EnsureEnd` is the VM
    /// opcode. The kind checks below are therefore belt-and-braces — any
    /// unexpected deferral re-raises through the generic machinery, which
    /// handles every kind.
    ///
    /// The deferred exit's target was checked against the compiled
    /// teardown's at the exit (`defer_block_break_at` /
    /// `defer_method_return_at`), before anything was torn down, so a
    /// deferral parked for this frame is by construction one its arm can
    /// deliver: classify by kind only.
    ///
    /// This used to re-check against *this* frame's own `outer()` /
    /// `outermost()` — what the exiting block's frame satisfies (the
    /// stage-1 same-frame splice) and what an intermediate host never
    /// does (a method host has no `outer`), so every stage-2 delivery
    /// took the re-raise instead of the arm.
    ///
    /// Codes: 0 nothing parked for this frame (continue); 1 an error is
    /// in flight (re-raise); 2 / 3 deliver the parked `break` / `return`
    /// with its value; 4 / 5 the same kinds *handed on* — when *brk_next*
    /// / *ret_next* names the next host owed an `ensure`, the deferral is
    /// re-keyed on it (the mirror follows, so that host's `EnsureEnd`
    /// gate sees it) and stays parked; the caller tears down into that
    /// host's landing. A next host that can no longer be entered by
    /// compiled code (captured to the heap since) puts the error back in
    /// flight for the generic unwind, which resumes from this frame with
    /// every frame below it still intact.
    ///
    pub(crate) fn finish_ensure_spliced(
        &mut self,
        lfp: Lfp,
        brk_next: Option<Lfp>,
        ret_next: Option<Lfp>,
    ) -> (u64, Value) {
        let top_is_mine = matches!(self.deferred_unwind.last(), Some((l, _)) if *l == lfp);
        if self.exception.is_some() {
            // The ensure body raised its own error: it supersedes the
            // deferred exit (CRuby semantics), exactly as `finish_ensure`.
            if top_is_mine {
                self.deferred_unwind.pop();
                self.sync_deferred_top();
            }
            return (1, Value::nil());
        }
        if !top_is_mine {
            return (0, Value::nil());
        }
        let (kind_code, next) = match self.deferred_unwind.last().unwrap().1.kind() {
            MonorubyErrKind::BlockBreak(..) => (2, brk_next),
            MonorubyErrKind::MethodReturn(..) => (3, ret_next),
            _ => (1, None),
        };
        if let Some(next) = next
            && kind_code != 1
        {
            let meta = next.meta();
            if meta.on_stack() && !meta.invalidated() {
                self.deferred_unwind.last_mut().unwrap().0 = next;
                self.sync_deferred_top();
                return (kind_code + 2, Value::nil());
            }
        }
        let (_, err) = self.deferred_unwind.pop().unwrap();
        self.sync_deferred_top();
        match err.kind() {
            MonorubyErrKind::BlockBreak(val, ..) if next.is_none() => (2, *val),
            MonorubyErrKind::MethodReturn(val, _) if next.is_none() => (3, *val),
            _ => {
                self.set_error(err);
                (1, Value::nil())
            }
        }
    }

    ///
    /// Drop a deferred unwind belonging to frame *lfp* when the frame is
    /// being left by a different control-flow path (its `EnsureEnd` will
    /// not run to consume it). No-op when the top entry is for another
    /// frame, so unrelated callers' deferrals are preserved.
    ///
    pub(crate) fn discard_deferred_unwind(&mut self, lfp: Lfp) {
        if let Some((top_lfp, _)) = self.deferred_unwind.last() {
            if *top_lfp == lfp {
                self.deferred_unwind.pop();
                self.sync_deferred_top();
            }
        }
    }

    pub(crate) fn exception(&self) -> Option<&MonorubyErr> {
        self.exception.as_ref()
    }

    /// Read-and-clear the call-style marker for the method_missing
    /// dispatch currently being executed (see the field docs).
    pub(crate) fn take_method_missing_style(&mut self) -> MethodMissingStyle {
        std::mem::take(&mut self.method_missing_call.style)
    }

    /// Read-and-clear the refinements the failed call of *name*, whose
    /// method_missing dispatch is being executed, was looked up under.
    pub(crate) fn take_method_missing_refinements(&mut self, name: IdentId) -> RefinementSetId {
        let (called, set) = self.method_missing_refinements;
        if std::mem::take(&mut self.method_missing_call.refined) && called == name {
            set
        } else {
            RefinementSetId::EMPTY
        }
    }

    /// Say how the call of *name*, whose method_missing dispatch is being
    /// set up, was written, and under which refinements it was looked up.
    /// The two are always set together, so neither is a previous
    /// dispatch's.
    pub(crate) fn set_method_missing_call(
        &mut self,
        style: MethodMissingStyle,
        name: IdentId,
        refinements: RefinementSetId,
    ) {
        let refined = refinements != RefinementSetId::EMPTY;
        self.method_missing_call = MethodMissingCall { style, refined };
        if refined {
            self.method_missing_refinements = (name, refinements);
        }
    }

    /// Mark the method_missing dispatch being set up as a plain one, of a
    /// call of *name* looked up under *refinements*.
    pub(crate) fn reset_method_missing_vcall_in(
        &mut self,
        name: IdentId,
        refinements: RefinementSetId,
    ) {
        self.set_method_missing_call(MethodMissingStyle::Plain, name, refinements);
    }

    /// Mark the method_missing dispatch being set up as a plain one, of a
    /// call no refinement was consulted for.
    pub(crate) fn reset_method_missing_vcall(&mut self) {
        self.method_missing_call = MethodMissingCall::default();
    }

    pub(crate) fn take_ex_obj(&mut self, globals: &mut Globals) -> Value {
        self.show_frozen_receiver(globals);
        let mut err = self.take_error();
        let explicit_cause = err.explicit_cause;
        let handled_at_raise = err.handled_at_raise;
        // Re-raise of an existing exception object (`raise exc`): return
        // that object so its identity and instance variables are
        // preserved. CRuby only assigns a backtrace if the exception
        // doesn't have one yet, so fill the trace in only when empty —
        // where "empty" includes an explicit `set_backtrace(nil)`,
        // which clears the stored backtrace so the new raise
        // re-captures one at its own location.
        if let Some(mut orig) = err.original {
            let bt_id = IdentId::get_id("/backtrace");
            let stored = globals.store.get_ivar(orig, bt_id);
            let cleared = stored.is_some_and(|v| v.is_nil());
            if let Some(ex) = orig.is_exception_mut() {
                // One given as Strings before the first raise stays the
                // only one: `#backtrace_locations` is nil then.
                if cleared || (ex.trace.is_empty() && stored.is_none()) {
                    ex.trace = err.take_trace();
                    // Raised on a stack none of whose frames is shown:
                    // its backtrace is `[]`, not nil.
                    ex.trace_sealed = err.trace_sealed;
                }
            }
            if cleared {
                // Replace the memoized nil (which would shadow the
                // fresh capture in `Exception#backtrace`) with the
                // rendered new trace.
                let traces: Vec<String> = orig.is_exception().unwrap().trace_location(globals);
                let fresh = if traces.is_empty() {
                    Value::nil()
                } else {
                    Value::array_from_iter(traces.into_iter().map(Value::string))
                };
                let _ = globals.store.set_ivar(orig, bt_id, fresh);
            }
            return self.chain_cause(globals, orig, explicit_cause, handled_at_raise);
        }
        let v = match err.kind() {
            MonorubyErrKind::Load(path) => {
                // An empty path is a file that was found but failed to
                // load (CRuby leaves `LoadError#path` nil there).
                // CRuby's `rb_loaderror_with_path` keeps it in `@path`,
                // an ordinary instance variable.
                let path = if path.as_os_str().is_empty() {
                    None
                } else {
                    // The name as the bytes it is, in the encoding the
                    // message names it in (`kernel::name_load_error`).
                    use std::os::unix::ffi::OsStrExt;
                    let enc = match &err.raw_message {
                        Some((_, enc)) => *enc,
                        None => crate::value::Encoding::UTF8,
                    };
                    Some(Value::string_from_source_bytes(
                        path.as_os_str().as_bytes(),
                        enc,
                    ))
                };
                let v = Value::new_exception(err);
                if let Some(path) = path {
                    globals
                        .store
                        .set_ivar(v, IdentId::get_id("@path"), path)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::SystemExit(status) => {
                let status = *status;
                let v = Value::new_exception(err);
                globals
                    .store
                    .set_ivar(v, IdentId::get_id("/status"), Value::integer(status as i64))
                    .unwrap();
                v
            }
            MonorubyErrKind::NotMethod { name, receiver } => {
                let name = *name;
                let receiver = *receiver;
                let v = Value::new_exception(err);
                if let Some(name) = name {
                    globals
                        .store
                        .set_ivar(v, IdentId::_NAME, Value::symbol(name))
                        .unwrap();
                }
                if let Some(receiver) = receiver {
                    globals
                        .store
                        .set_ivar(v, IdentId::_RECEIVER, receiver)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::Name(name, receiver) => {
                // `#name` is the Symbol, or what the error carries in
                // its place (the String `undef_method` reports).
                let name = match err.payload {
                    Some((name, NAME_PAYLOAD)) => Some(name),
                    _ => name.map(Value::symbol),
                };
                let receiver = *receiver;
                let v = Value::new_exception(err);
                if let Some(name) = name {
                    globals.store.set_ivar(v, IdentId::_NAME, name).unwrap();
                }
                if let Some(receiver) = receiver {
                    globals
                        .store
                        .set_ivar(v, IdentId::_RECEIVER, receiver)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::LocalJump => {
                let payload = err.payload;
                let v = Value::new_exception(err);
                // CRuby's `rb_vm_localjump_error` sets both as ordinary
                // instance variables, `nil` / `:noreason` for an error
                // that carries no jump (`yield` without a block).
                let (val, reason) = payload.unwrap_or((Value::nil(), "noreason"));
                globals
                    .store
                    .set_ivar(v, IdentId::get_id("@exit_value"), val)
                    .unwrap();
                globals
                    .store
                    .set_ivar(
                        v,
                        IdentId::get_id("@reason"),
                        Value::symbol(IdentId::get_id(reason)),
                    )
                    .unwrap();
                v
            }
            MonorubyErrKind::StopIteration => {
                let payload = err.payload;
                let v = Value::new_exception(err);
                if let Some((val, _)) = payload {
                    globals
                        .store
                        .set_ivar(v, IdentId::get_id("/result"), val)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::Syntax => {
                // `SyntaxError#path`: the file the error was raised in,
                // taken from the first trace frame (nil for a directly
                // constructed SyntaxError, which has no trace).
                let path = match err.payload {
                    // A source that did not parse.
                    Some((
                        path,
                        crate::globals::SYNTAX_PATH_PAYLOAD | crate::globals::COMPILE_ERROR_PAYLOAD,
                    )) => Some(path),
                    _ => err
                        .trace
                        .first()
                        .and_then(|(source_loc, _, _)| source_loc.as_ref())
                        .map(|(_, source)| crate::globals::source_path_value(source)),
                };
                // The compiler's own: that name is the whole backtrace.
                let backtrace = match err.payload {
                    Some((path, crate::globals::COMPILE_ERROR_PAYLOAD)) => {
                        // Given, not captured: no Locations, even for
                        // one that left a Fiber (`trace_sealed`).
                        err.take_trace();
                        err.trace_sealed = false;
                        Some(path)
                    }
                    _ => None,
                };
                let v = Value::new_exception(err);
                if let Some(path) = path {
                    globals
                        .store
                        .set_ivar(v, IdentId::get_id("@path"), path)
                        .unwrap();
                }
                if let Some(path) = backtrace {
                    globals
                        .store
                        .set_ivar(v, IdentId::get_id("/backtrace"), Value::array1(path))
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::Frozen(Some(receiver)) => {
                let receiver = *receiver;
                let v = Value::new_exception(err);
                globals
                    .store
                    .set_ivar(v, IdentId::_RECEIVER, receiver)
                    .unwrap();
                v
            }
            MonorubyErrKind::Key(Some((receiver, key))) => {
                let (receiver, key) = (*receiver, *key);
                let v = Value::new_exception(err);
                globals
                    .store
                    .set_ivar(v, IdentId::_RECEIVER, receiver)
                    .unwrap();
                globals
                    .store
                    .set_ivar(v, IdentId::get_id("/key"), key)
                    .unwrap();
                v
            }
            _ => {
                // `Encoding::InvalidByteSequenceError` is the one kind
                // that reaches here with a payload, and it needs five
                // *public* ivars: CRuby's message names only the
                // offending bytes, so its accessors have nothing to
                // parse the rest back out of. (`LocalJumpError` and
                // `StopIteration` carry theirs through their own arms
                // above.)
                let payload = err.payload;
                // An `Errno::*` raised from Rust (`MonorubyErr::from_io_err`
                // and friends) never runs `SystemCallError#initialize`,
                // which is what records `#errno`; take it from the
                // class's `Errno` constant, as CRuby's `rb_syserr_new`
                // hands it to `syserr_initialize`.
                let errno = match err.kind() {
                    MonorubyErrKind::Other(class_id) => globals.store.errno_of_class(*class_id),
                    _ => None,
                };
                let v = Value::new_exception(err);
                if let Some(errno) = errno {
                    globals
                        .store
                        .set_ivar(v, globals.store.errno_ivar(), errno)
                        .unwrap();
                }
                match payload {
                    // A `SystemCallError` that ends the process by a
                    // signal when uncaught (EPIPE on STDOUT): CRuby's
                    // hidden `signo` ivar.
                    Some((val, SIGNO_PAYLOAD)) => {
                        globals
                            .store
                            .set_ivar(v, IdentId::get_id(SIGNO_IVAR), val)
                            .unwrap();
                    }
                    Some((val, _)) => {
                        for (ivar, field) in ENC_ERR_IVARS.iter().zip(val.as_array().iter()) {
                            globals
                                .store
                                .set_ivar(v, IdentId::get_id(ivar), *field)
                                .unwrap();
                        }
                    }
                    None => {}
                }
                v
            }
        };
        self.chain_cause(globals, v, explicit_cause, handled_at_raise)
    }

    /// Record `v`'s cause. An explicit `cause:` keyword (`explicit_cause`,
    /// `Some(nil)` for `cause: nil`) takes precedence and suppresses the
    /// implicit chain. Otherwise, CRuby `exc_setup_cause`: if an exception
    /// is currently being handled (`$!`) and `v` is neither it nor already
    /// given a cause, record `$!` as `v`'s cause. `take_ex_obj` runs
    /// *before* the caller sets `$!` to the new exception, so `$!` here is
    /// the enclosing handler's exception — unless the exception has left
    /// a rescue clause since it was raised, which put `$!` back and noted
    /// what it was in `handled_at_raise`.
    pub(super) fn chain_cause(
        &mut self,
        globals: &mut Globals,
        mut v: Value,
        explicit_cause: Option<Value>,
        handled_at_raise: Option<Value>,
    ) -> Value {
        // What `Marshal.dump` writes ahead of `bt_locations`, which CRuby
        // sets at the first raise (#2013).
        if v.is_exception()
            .is_some_and(|ex| ex.ivars_at_raise.is_none())
        {
            let slots = globals.store.ivar_slots_present(v);
            v.is_exception_mut().unwrap().ivars_at_raise = Some(slots);
        }
        let cause_id = IdentId::get_id("/cause");
        if let Some(cause) = explicit_cause {
            // `cause: nil` suppresses implicit chaining but keeps any cause
            // the exception already has; a non-nil cause overwrites it.
            if !cause.is_nil() {
                let _ = globals.store.set_ivar(v, cause_id, cause);
            }
            return v;
        }
        if globals.store.get_ivar(v, cause_id).is_none() {
            let active = handled_at_raise.unwrap_or(self.current_exception());
            // No implicit chaining onto an exception that already sits
            // in `$!`'s own cause chain — re-raising `e1` while
            // rescuing an `e2` whose cause is `e1` must not create a
            // cycle (CRuby leaves `e1.cause` nil).
            if !active.is_nil()
                && active.id() != v.id()
                && !crate::builtins::kernel::cause_chain_contains(globals, active, v)
            {
                let _ = globals.store.set_ivar(v, cause_id, active);
            }
        }
        v
    }

    pub(crate) fn err_divide_by_zero(&mut self) {
        self.set_error(MonorubyErr::divide_by_zero());
    }

    pub(crate) fn push_error_location(
        &mut self,
        store: &Store,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        fid: FuncId,
        frame_self: Value,
    ) {
        if crate::codegen::runtime::is_opt_aref_frame(store, self.cfp()) {
            return;
        }
        match &mut self.exception {
            Some(err) => {
                err.push_trace_with_self(loc, sourceinfo, fid, frame_self);
            }
            None => unreachable!(),
        };
    }

    //pub(crate) fn push_internal_error_location(&mut self, fid: FuncId) {
    //    match &mut self.exception {
    //        Some(err) => {
    //            err.push_internal_trace(fid);
    //        }
    //        None => unreachable!(),
    //    };
    //}

    ///
    /// Complete the pending exception's backtrace with the frames that
    /// are *above* the rescuing frame.
    ///
    /// The incremental `push_error_location` path only records the
    /// frames the exception actually unwinds through — from the raise
    /// site down to the frame whose `rescue` catches it. CRuby's
    /// backtrace additionally includes that frame's callers (the rest
    /// of the live stack at raise time). When an exception is raised and
    /// rescued within the same method those callers would otherwise be
    /// missing entirely.
    ///
    /// This is called once, at the catch point (`take_ex_obj` in
    /// `handle_error`'s rescue branch), while the caller frames are
    /// still live on the stack. It only walks the cheap
    /// `(loc, sourceinfo, fid)` tuples — no string formatting, which
    /// stays lazy in `Exception#backtrace`. Control-flow pseudo-errors
    /// (`MethodReturn` / `BlockBreak` / `Throw`) never reach this path,
    /// so they pay nothing.
    ///
    pub(crate) fn complete_backtrace_for_rescue(&mut self, globals: &Globals) {
        if self.exception.is_none() {
            return;
        }
        let store = &globals.store;
        // Start at the rescuing frame (already recorded); walk its
        // callers via each inner frame's saved call-site pc, exactly
        // like `Kernel#caller`.
        let rescue_cfp = self.cfp();
        let mut inner_cfp = rescue_cfp;
        let mut cfp = match rescue_cfp.prev() {
            Some(prev) => prev,
            None => return,
        };
        loop {
            let func_id = cfp.lfp().func_id();
            if let Some(iseq_id) = store[func_id].is_iseq()
                && !crate::codegen::runtime::is_opt_aref_frame(store, cfp)
            {
                let info = &store[iseq_id];
                // The caller's suspended line: the call-site pc it saved
                // into its callee's cont-frame slot. Fall back to the
                // method's definition location when the slot is absent
                // or out of range (invoker boundary, unaudited path).
                let loc = {
                    let slot = inner_cfp.caller_pc_slot();
                    if slot != 0
                        && slot % 8 == 0
                        && let Some(pc) =
                            unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _) }
                        && info.contains_pc(pc)
                    {
                        let idx = info.get_pc_index(Some(pc)).to_usize();
                        Some(info.sourcemap[idx])
                    } else {
                        None
                    }
                }
                .unwrap_or(info.loc);
                if let Some(err) = &mut self.exception {
                    err.push_trace_with_self(
                        loc,
                        info.sourceinfo.clone(),
                        func_id,
                        cfp.lfp().self_val(),
                    );
                }
            } else if store[func_id].is_iseq().is_none()
                && let Some(err) = &mut self.exception
            {
                // A native method among the callers (`Kernel#catch`,
                // `BasicObject#instance_exec`, `Kernel#fork` around the
                // block that rescues) is a frame of the raise-time stack
                // like the others, as in `Kernel#caller`.
                crate::builtins::kernel::push_native_frame_trace(globals, err, cfp, func_id);
            }
            match cfp.prev() {
                Some(prev) => {
                    inner_cfp = cfp;
                    cfp = prev;
                }
                None => break,
            }
        }
    }
}
