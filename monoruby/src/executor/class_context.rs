//!
//! The class context (cref) stack: the lexical class, its
//! visibility and `module_function` state.
//!

use super::*;

impl Executor {
    pub(crate) fn enter_class_context(&mut self) {
        self.lexical_class.push(vec![]);
    }

    pub(crate) fn exit_class_context(&mut self) {
        self.lexical_class.pop();
    }

    pub(crate) fn push_class_context(&mut self, class_id: ClassId) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .push(Cref::new(class_id, false, Visibility::Public));
    }

    /// Like [`Self::push_class_context`], but with *private* default
    /// visibility: the cref for a wrapped load (`Kernel#load(path,
    /// wrap)`), whose top-level `def`s become private instance methods
    /// of the wrap module — the same default a top-level `def` gets on
    /// `Object`.
    /// The wrap module of the wrapped `load` whose top level is running.
    pub(crate) fn top_wrapper(&self) -> Option<Module> {
        self.top_wrapper
    }

    pub(crate) fn push_wrap_class_context(&mut self, class_id: ClassId) {
        self.lexical_class.last_mut().unwrap().push(Cref::new(
            class_id,
            false,
            Visibility::Private,
        ));
    }

    /// Runtime-only push used by `class_eval` / `module_eval` /
    /// `class_exec` (block forms). The pushed cref drives `def`'s
    /// default definee but is **not** a real lexical scope, so
    /// `module Foo; end` / `X = ...` inside the block fall through
    /// to the iseq's captured lexical context.
    pub(crate) fn push_runtime_class_context(&mut self, class_id: ClassId) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .push(Cref::new_runtime(class_id, Visibility::Public));
    }

    pub(crate) fn push_instance_eval_context(&mut self, receiver: Value) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .push(Cref::new_instance_eval(receiver, Visibility::Public));
    }

    /// Push a duplicate of the current top cref. Used by `Kernel#eval`
    /// (no-binding form) so that flag mutations inside the eval'd
    /// code (`module_function`, `private`, …) stay scoped to the
    /// eval body and don't leak to the surrounding module/class.
    /// CRuby's `rb_vm_cref_dup_without_refinements` does the same.
    /// Returns `true` when a cref was actually pushed; the matching
    /// `pop_eval_cref(true)` then balances it. At the top level —
    /// where `lexical_class.last()` is an empty frame — there's no
    /// cref to dup so we return `false` and the pop is a no-op.
    pub(crate) fn push_eval_cref(&mut self) -> bool {
        if let Some(crefs) = self.lexical_class.last_mut()
            && let Some(top) = crefs.last().copied()
        {
            crefs.push(top);
            true
        } else {
            false
        }
    }

    /// The cref of the current execution point, which a `Binding` made
    /// here carries (CRuby's binding keeps its frame's cref): `None` when
    /// the frame has none (the top level, a method body).
    pub(crate) fn current_cref(&self) -> Option<Cref> {
        self.lexical_class
            .last()
            .and_then(|crefs| crefs.last())
            .copied()
    }

    /// Run *f* — the body of an `eval` with a Binding — under the cref
    /// the Binding captured, in a cref frame of its own, so that a `def`,
    /// a constant or a visibility toggle there acts on the Binding's
    /// scope and not on the caller's (#2429): `binding` taken in an
    /// `instance_eval` block defines singleton methods of its receiver,
    /// `TOPLEVEL_BINDING` on Object wherever it is evaluated. A Binding
    /// that captured no cref (`Proc#binding`, …) runs under the
    /// caller's, as before.
    pub(crate) fn with_binding_cref<R>(
        &mut self,
        cref: Option<Option<Cref>>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let Some(cref) = cref else {
            return f(self);
        };
        self.lexical_class.push(cref.into_iter().collect());
        let res = f(self);
        self.lexical_class.pop();
        res
    }

    /// Pop the cref pushed by `push_eval_cref`. Pass through the
    /// boolean returned by the matching push so a top-level eval
    /// (no top cref to dup) skips the pop too.
    pub(crate) fn pop_eval_cref(&mut self, was_pushed: bool) {
        if was_pushed && let Some(crefs) = self.lexical_class.last_mut() {
            crefs.pop();
        }
    }

    pub(crate) fn pop_class_context(&mut self) {
        self.lexical_class.last_mut().unwrap().pop();
    }

    pub(crate) fn set_module_function(&mut self) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .last_mut()
            .unwrap()
            .module_function = true;
    }

    /// Clear the `module_function` toggle on the innermost cref.
    /// Called by `public` / `protected` / `private` (no arguments)
    /// so the toggle behaves as a state machine — turning off
    /// module-function mode and restoring regular `def` semantics
    /// for subsequent definitions.
    pub(crate) fn clear_module_function(&mut self) {
        if let Some(crefs) = self.lexical_class.last_mut()
            && let Some(cref) = crefs.last_mut()
        {
            cref.module_function = false;
        }
    }

    /// True when the innermost cref has `module_function` toggled on.
    /// Read by `Module#define_method` so block / Method / UnboundMethod
    /// definitions installed inside a `module_function` body get the
    /// same dual-installation (private instance + module singleton)
    /// that a `def` would receive.
    pub(crate) fn is_module_function(&self) -> bool {
        self.lexical_class
            .last()
            .and_then(|crefs| crefs.last())
            .is_some_and(|cref| cref.module_function)
    }

    pub(super) fn get_class_context(&self) -> Cref {
        self.lexical_class
            .last()
            .unwrap()
            .last()
            .cloned()
            .unwrap_or_else(|| Cref::new(OBJECT_CLASS, false, self.toplevel_visibility))
    }

    pub fn context_class_id(&self) -> ClassId {
        self.class_context_id_opt().unwrap_or(OBJECT_CLASS)
    }

    /// The class of the innermost runtime cref in the current frame,
    /// or `None` when no runtime class context is active (a plain
    /// method body or the top level). `undef` / `alias` use this to
    /// prefer the `class_eval` / `class`-body definee while still
    /// falling back to the iseq's captured lexical class.
    pub fn class_context_id_opt(&self) -> Option<ClassId> {
        self.lexical_class
            .last()
            .unwrap()
            .last()
            .map(|cref| match cref.context {
                DefinitionContext::Class(class_id) => class_id,
                DefinitionContext::Receiver(val) => val.class(),
            })
    }

    ///
    /// The class that `alias` / `undef` target from the innermost runtime
    /// cref, resolving an `instance_eval` receiver context to the receiver's
    /// *singleton* class. That resolution raises `TypeError` for an immediate
    /// value (Integer / Symbol / …) which cannot own a singleton class —
    /// `1.instance_eval { alias :foo :to_s }` must raise, mirroring `def`.
    /// Returns `Ok(None)` when no runtime cref is active so the caller applies
    /// its own lexical-class fallback.
    ///
    /// Unlike [`Self::class_context_id_opt`] — which reports a receiver
    /// context as `val.class()`, the receiver's ordinary class — this is the
    /// definition definee and so must not silently target the ordinary class.
    ///
    pub(crate) fn definee_class_id_opt(&self, globals: &mut Globals) -> Result<Option<ClassId>> {
        match self.lexical_class.last().unwrap().last().copied() {
            Some(cref) => match cref.context {
                DefinitionContext::Class(class_id) => Ok(Some(class_id)),
                DefinitionContext::Receiver(receiver) => {
                    Ok(Some(globals.store.get_singleton(receiver)?.id()))
                }
            },
            None => Ok(None),
        }
    }

    /// Lexical parent for `module Foo; end` / `class Foo; end` /
    /// `X = ...`. Walks the runtime cref stack (top-down) and returns
    /// the first entry tagged as a lexical push — i.e. one introduced
    /// by the `class`/`module` keyword or a `Kernel#load` wrap, but
    /// **not** one introduced by `class_exec` / `module_eval` /
    /// `instance_exec` (those push only to drive `def`'s default
    /// definee). If no lexical entry is on the stack, falls back to
    /// the current iseq's captured lexical context — the block-form
    /// case where the runtime push doesn't reflect a lexical change.
    pub(crate) fn lexical_context_class_id(&self, globals: &Globals) -> ClassId {
        // Walk only the *current* require/load frame (`lexical_class`
        // is a `Vec<Vec<Cref>>`; each outer entry is one require
        // boundary, each inner one a class/module/eval push). We must
        // not descend into the enclosing require's frame because that
        // would leak the requirer's lexical scope into the loaded
        // file.
        //
        // The walk stops at the first *runtime* (non-lexical) cref — a
        // `class_eval` / `class_exec` / `instance_eval` block push.
        // Entries beneath it belong to the *caller's* execution (e.g.
        // the `class Base` body that a Concern's `included do ... end`
        // block runs under via `base.class_eval(&block)`), and a block
        // boundary must not leak them into the block's definitions:
        // `module Foo; end` there defines under the block's *def-site*
        // lexical scope (CRuby's cref chain), which the fall-through
        // below computes from the executing iseq. (A runtime cref that
        // is itself the innermost entry never wins here by design —
        // only `def` retargets to it.)
        if let Some(crefs) = self.lexical_class.last() {
            for cref in crefs.iter().rev() {
                if !cref.is_lexical {
                    break;
                }
                if let DefinitionContext::Class(class_id) = cref.context {
                    return class_id;
                }
            }
        }
        self.definition_func_id(globals)
            .lexical_class(&globals.store)
    }

    /// Returns the lexical class nesting captured where the currently
    /// executing Ruby code was *written*, innermost first — CRuby's cref
    /// chain, which is what `Module.nesting` reports.
    ///
    /// The runtime cref stack cannot answer this: it is not pushed per
    /// call, so a method called from inside some *other* class body would
    /// see that body's scope rather than its own def-site nesting. The
    /// per-iseq `lexical_context` is exactly the def-site chain
    /// (outermost first), so it is the authority here.
    pub(crate) fn current_class_nesting(&self, globals: &Globals) -> Vec<ClassId> {
        // Skip our own builtin frame(s) to the Ruby code that asked.
        let fid = self.cfp().get_source_pos();
        let Some(mut iseq) = globals.store[fid].is_iseq() else {
            return vec![];
        };
        // A block carries no lexical context of its own; it is written
        // inside an enclosing body (a method body, a class body, a
        // string eval body or the top level), and inherits that scope.
        if globals.store[iseq].lexical_context.is_empty()
            && let Some(owner) = globals.store[globals.store.lexical_owner(fid)].is_iseq()
        {
            iseq = owner;
        }
        let mut nesting: Vec<_> = globals.store[iseq]
            .lexical_context
            .iter()
            .rev()
            .copied()
            .collect();
        // The cref of an `instance_eval "..."` body is the receiver's
        // class as it is now (see `instance_eval_frame`).
        if let Some((eval_iseq, receiver)) = self.instance_eval_frame(globals)
            && eval_iseq == iseq
            && let Some(top) = nesting.first_mut()
        {
            *top = receiver.class();
        }
        nesting
    }

    pub(crate) fn context_visibility(&self) -> Visibility {
        self.lexical_class
            .last()
            .unwrap()
            .last()
            .map(|cref| cref.visibility)
            .unwrap_or(self.toplevel_visibility)
    }

    /// Set the current default method visibility (bare `private` /
    /// `public` / `protected`). When the current lexical-class frame
    /// carries no `Cref` (top level, or a method body whose frame is
    /// empty) there is nothing to write to, so the toggle is recorded
    /// in `toplevel_visibility` instead of panicking.
    pub(crate) fn set_context_visibility(&mut self, visi: Visibility) {
        match self.lexical_class.last_mut().and_then(|f| f.last_mut()) {
            Some(cref) => cref.visibility = visi,
            None => self.toplevel_visibility = visi,
        }
    }
}
