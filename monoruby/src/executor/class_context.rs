//!
//! Where a `def` goes: the default definee, the default visibility and the
//! `module_function` state of the code that is running (CRuby's cref, less
//! the constant scopes, which are `ISeqInfo::lexical_context`).
//!
//! All of it hangs on frames, as CRuby's cref hangs on the environment: the
//! scope of a point in the program is found from the frame it runs in,
//! outward through the frames it is *written* in (`Lfp::outer`), and never
//! depends on who called it (#2688). See `doc/cref.md`.
//!

use super::*;

/// What a frame's [`ScopeWord`] says about the default definee.
#[derive(Clone, Copy, Debug, PartialEq)]
#[repr(u8)]
enum ScopeKind {
    /// Nothing: it is the one of the enclosing frame (or, for a class body
    /// or a toplevel, the frame's own). The word is there for the
    /// visibility: a `private` was called in the frame, or it is the body
    /// of an `eval`, which has toggles of its own.
    Inherit = 0,
    /// The class or module that is the frame's `self` (`class_eval` and
    /// its kin).
    SelfClass = 1,
    /// The singleton class of the frame's `self` (`instance_eval`).
    SelfSingleton = 2,
}

/// The part of a frame's definition scope that its code does not tell: how
/// the frame was entered, and the default visibility as the last `private`
/// / `module_function` left it. Kept as a Fixnum in the `LFP_SVAR` slot,
/// next to the `$~` / `$_` container when the frame has both
/// ([`Lfp::scope_word`]), so it lives as long as the frame does and moves
/// to the heap with it. The class is not in it: a frame entered by
/// `class_eval` or `instance_eval` has it as its `self`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct ScopeWord {
    kind: ScopeKind,
    visibility: Visibility,
    module_function: bool,
}

impl ScopeWord {
    /// The block of `class_eval`, `class_exec`, `Class.new`, `refine`, …
    pub(crate) const CLASS_EVAL: Self = Self {
        kind: ScopeKind::SelfClass,
        visibility: Visibility::Public,
        module_function: false,
    };

    /// The block of `instance_eval` and `instance_exec`.
    pub(crate) const INSTANCE_EVAL: Self = Self {
        kind: ScopeKind::SelfSingleton,
        visibility: Visibility::Public,
        module_function: false,
    };

    /// The body of an `eval` without a Binding called in *scope*: a
    /// `private` or `module_function` in it ends with it, as CRuby's
    /// `vm_cref_dup` has it.
    ///
    /// The copy CRuby makes is of the cref the frame runs under, default
    /// visibility included, and a method body runs under the cref its
    /// `def` ran under, as that stands now. A plain `def` in a method body
    /// does not read that visibility (it is public there); one in an
    /// `eval` body does, so in a method defined at the toplevel, or in a
    /// class body that went on to say `private`, it makes a private
    /// method (#3321).
    pub(crate) fn eval_in(scope: &DefScope) -> Self {
        let (visibility, module_function) = scope
            .cref_default
            .unwrap_or((scope.visibility, scope.module_function));
        Self {
            kind: ScopeKind::Inherit,
            visibility,
            module_function,
        }
    }

    pub(crate) fn as_value(self) -> Value {
        Value::integer(
            self.kind as i64 | (self.visibility as i64) << 2 | (self.module_function as i64) << 4,
        )
    }

    pub(crate) fn from_value(v: Value) -> Option<Self> {
        let bits = v.try_fixnum()?;
        Some(Self {
            kind: match bits & 0b11 {
                0 => ScopeKind::Inherit,
                1 => ScopeKind::SelfClass,
                _ => ScopeKind::SelfSingleton,
            },
            visibility: match (bits >> 2) & 0b11 {
                0 => Visibility::Public,
                1 => Visibility::Protected,
                2 => Visibility::Private,
                _ => Visibility::Undefined,
            },
            module_function: bits & 0b1_0000 != 0,
        })
    }
}

/// The class a `def` defines into.
#[derive(Clone, Copy, Debug)]
pub(crate) enum DefinitionContext {
    Class(ClassId),
    /// The singleton class of this object, which is made only when
    /// something is defined.
    Receiver(Value),
}

impl DefinitionContext {
    /// The class to define into. A TypeError for a receiver that cannot
    /// have a singleton class (`1.instance_eval { def foo; end }`).
    pub(crate) fn definee(self, globals: &mut Globals) -> Result<ClassId> {
        match self {
            Self::Class(class_id) => Ok(class_id),
            Self::Receiver(receiver) => Ok(globals.store.get_singleton(receiver)?.id()),
        }
    }
}

/// The definition scope of a frame, see [`Executor::def_scope`].
pub(crate) struct DefScope {
    pub(crate) context: DefinitionContext,
    pub(crate) visibility: Visibility,
    pub(crate) module_function: bool,
    /// The frame a bare `private` acts on; `None` in a method body, which
    /// has no toggle of its own.
    home: Option<Lfp>,
    /// The body the method of a method scope was defined in
    /// (`MethodCref::home`), for the methods it defines in turn: CRuby's
    /// nested `def` shares the cref of the method it is in.
    cref_home: Option<FuncId>,
    /// In the body of a method, with nothing in between that has a
    /// visibility of its own: the default visibility and the
    /// `module_function` flag of the scope its `def` ran in, as they
    /// stand now ([`ScopeWord::eval_in`]).
    cref_default: Option<(Visibility, bool)>,
}

impl DefScope {
    /// The body whose default visibility this is.
    pub(crate) fn home_func(&self) -> Option<FuncId> {
        self.home.map(|home| home.func_id()).or(self.cref_home)
    }
}

impl Executor {
    /// The wrap module of the wrapped `load` whose top level is running.
    pub(crate) fn top_wrapper(&self) -> Option<Module> {
        self.top_wrapper
    }

    ///
    /// The definition scope of the Ruby frame *lfp*.
    ///
    /// Walks from the frame outward through the scopes it is written in,
    /// to the first one entered by `class_eval` or `instance_eval`
    /// (whoever calls the block later, and from wherever), else to the
    /// method, class body or toplevel at the end.
    ///
    pub(crate) fn def_scope(&self, globals: &Globals, lfp: Lfp) -> DefScope {
        let mut lfp = lfp;
        // The innermost frame with a word has the visibility.
        let mut toggle: Option<(Lfp, ScopeWord)> = None;
        let mut cref_home = None;
        let mut cref_default = None;
        let mut standing_module_function = false;
        let (context, default) = loop {
            // SAFETY: a frame that is running, or one that a running or a
            // heap frame is written in: on the stack only while it runs.
            lfp = unsafe { lfp.promoted() }.unwrap_or(lfp);
            let word = lfp.scope_word();
            // A `private` of a method that was called after the body of
            // this frame was left is the later one of the two.
            let late = || {
                let iseq = globals.store[lfp.func_id()].is_iseq()?;
                let (class, late) = globals.store[iseq].late_toggle?;
                (lfp.self_val().is_class_or_module()?.id() == class).then_some(ScopeWord {
                    kind: word.map_or(ScopeKind::Inherit, |w| w.kind),
                    ..late
                })
            };
            if let Some(word) = late().or(word) {
                toggle.get_or_insert((lfp, word));
                match word.kind {
                    ScopeKind::SelfClass => {
                        let class_id = lfp.self_val().as_class_id();
                        break (DefinitionContext::Class(class_id), Some(word.visibility));
                    }
                    ScopeKind::SelfSingleton => {
                        break (
                            DefinitionContext::Receiver(lfp.self_val()),
                            Some(word.visibility),
                        );
                    }
                    ScopeKind::Inherit => {}
                }
            }
            if let Some(outer) = lfp.outer() {
                lfp = outer;
                continue;
            }
            let fid = lfp.func_id();
            let info = &globals.store[fid];
            break if info.is_classdef() {
                (
                    DefinitionContext::Class(lfp.self_val().as_class_id()),
                    Some(Visibility::Public),
                )
            } else if info.is_method() {
                cref_home = Self::method_cref(&globals.store, lfp).and_then(|cref| cref.home);
                cref_default = cref_home.map(|home| Self::standing_default(&globals.store, home));
                (
                    DefinitionContext::Class(Self::method_definee(globals, lfp)),
                    None,
                )
            } else if Self::stands_for_method(&globals.store, fid) {
                // The binding of a `Method#to_proc` proc: CRuby hands it
                // the cref the `def` ran under, default visibility
                // included: private for a `def` at the toplevel, or in a
                // class body that went on to say `private`.
                cref_home = Self::method_cref(&globals.store, lfp).and_then(|cref| cref.home);
                let standing = cref_home.map(|home| Self::standing_default(&globals.store, home));
                standing_module_function = standing.is_some_and(|(_, mf)| mf);
                (
                    DefinitionContext::Class(Self::method_definee(globals, lfp)),
                    standing.map(|(visibility, _)| visibility),
                )
            } else if info.is_iseq().is_some() {
                // The toplevel: Object, or the module of a wrapped `load`.
                (
                    DefinitionContext::Class(fid.lexical_class(&globals.store)),
                    Some(Visibility::Private),
                )
            } else {
                (DefinitionContext::Class(OBJECT_CLASS), None)
            };
        };
        match toggle {
            Some((home, word)) => DefScope {
                context,
                visibility: word.visibility,
                module_function: word.module_function,
                home: Some(home),
                cref_home,
                cref_default: None,
            },
            None => DefScope {
                context,
                visibility: default.unwrap_or(Visibility::Public),
                module_function: standing_module_function,
                home: default.is_some().then_some(lfp),
                cref_home,
                cref_default,
            },
        }
    }

    /// Whether the toplevel body *fid* is the scope that stands for a
    /// method in the binding of its `Method#to_proc` proc
    /// (`ISeqInfo::stand_for_method`): the only toplevel with the scope
    /// of a `def`.
    fn stands_for_method(store: &Store, fid: FuncId) -> bool {
        store[fid]
            .is_iseq()
            .is_some_and(|iseq| store[iseq].cref().is_some())
    }

    /// The default visibility and the `module_function` flag of the body
    /// *home*, which a method was defined in, as they stand now: what its
    /// last bare `private` (or the like) said, and before any, private for
    /// a toplevel (the main script's or a loaded file's) and public
    /// otherwise. CRuby reads them from the cref the method shares with
    /// that body.
    fn standing_default(store: &Store, home: FuncId) -> (Visibility, bool) {
        match store[home].is_iseq().and_then(|iseq| store[iseq].standing_toggle()) {
            Some(word) => (word.visibility, word.module_function),
            None if store[home].is_toplevel() => (Visibility::Private, false),
            None => (Visibility::Public, false),
        }
    }

    /// The definee of a plain `def` in the body of the method whose frame
    /// is *lfp*: the one the method itself was defined under
    /// (`ISeqInfo::cref_of`).
    fn method_definee(globals: &Globals, lfp: Lfp) -> ClassId {
        let fid = lfp.func_id();
        let store = &globals.store;
        if let Some(cref) = Self::method_cref(store, lfp) {
            return cref.definee;
        }
        // No captured scope (a body installed outside the normal def
        // paths): approximate with the owner class, falling back to the
        // lexical class — and never a singleton owner, since a `def
        // expr.m` body's scope is its surrounding one.
        match store[fid].owner_class().last() {
            Some(&owner) if store[owner].get_module().is_singleton().is_none() => owner,
            _ => fid.lexical_class(store),
        }
    }

    /// The scope that the method running in the frame *lfp* was defined in.
    fn method_cref(store: &Store, lfp: Lfp) -> Option<MethodCref> {
        let fid = lfp.func_id();
        let info = &store[store[fid].is_iseq()?];
        if !info.cref_is_unique() {
            // One `def` that ran in several scopes (in the block of a
            // `Class.new` that runs again and again): the class the
            // receiver has the method from says which one this is.
            let mut module = Some(store[lfp.self_val().class()].get_module());
            while let Some(m) = module {
                if let Some(cref) = info.cref_of(m.id()) {
                    return Some(cref);
                }
                module = m.superclass();
            }
        }
        info.cref()
    }

    /// The definition scope of the code that is running: the nearest Ruby
    /// frame's.
    pub(crate) fn current_def_scope(&self, globals: &Globals) -> DefScope {
        self.def_scope(globals, self.cfp().nearest_ruby_frame().lfp())
    }

    /// The Ruby frame that called the running builtin, for one that acts
    /// on its caller's definition scope (`private`, `attr_reader`, …).
    ///
    /// The methods of `builtins/*.rb` are passed over as the native ones
    /// are, being C functions in CRuby: `[:a].each(&method(:attr_reader))`
    /// is called by the class body, not by `Array#each`.
    pub(crate) fn def_scope_caller(&self, globals: &Globals) -> Cfp {
        let mut cfp = Some(self.cfp());
        while let Some(frame) = cfp {
            let lfp = frame.lfp();
            let meta = lfp.meta();
            if !meta.is_native()
                && !(meta.is_internal_builtin()
                    && globals.store[lfp.outermost().0.func_id()].is_method())
            {
                return frame;
            }
            cfp = frame.prev();
        }
        self.cfp().nearest_ruby_frame()
    }

    /// The class a plain `def`, `undef` or `alias` at the current
    /// execution point acts on.
    pub(crate) fn plain_def_definee(&self, globals: &mut Globals) -> Result<ClassId> {
        self.current_def_scope(globals).context.definee(globals)
    }

    ///
    /// Set the default visibility of the current scope: a bare `private`
    /// / `public` / `protected`, or `module_function`, which makes the
    /// instance method private and copies it to the module.
    ///
    /// Called in a method, it acts on the body the method was defined in
    /// (`class C; def self.hide = private; hide; def foo; end; end`: the
    /// two share one cref in CRuby). If that has been left, what is defined
    /// by its Procs and Bindings from then on takes the new default
    /// (`ISeqInfo::late_toggle`). A warning says so, as in CRuby.
    ///
    pub(crate) fn set_default_visibility(
        &mut self,
        globals: &mut Globals,
        visibility: Visibility,
        module_function: bool,
    ) -> Result<()> {
        let caller = self.def_scope_caller(globals).lfp().func_id();
        if globals.store[caller].is_method() {
            let name = match visibility {
                _ if module_function => "module_function",
                Visibility::Private => "private",
                Visibility::Protected => "protected",
                _ => "public",
            };
            self.ruby_warn_caller(
                globals,
                &format!(
                    "warning: calling {name} without arguments inside a method may not have the intended effect"
                ),
            )?;
        }
        let mut cfp = self.def_scope_caller(globals);
        let scope = self.def_scope(globals, cfp.lfp());
        let home = match (scope.home, scope.context) {
            (Some(home), _) => home,
            (None, DefinitionContext::Class(class_id)) => {
                let method = cfp.lfp().outermost().0;
                let Some(home) = Self::method_cref(&globals.store, method).and_then(|s| s.home)
                else {
                    return Ok(());
                };
                loop {
                    let Some(prev) = cfp.prev() else {
                        // The body has been left; a Proc or a Binding of it
                        // may still define something.
                        if let Some(iseq) = globals.store[home].is_iseq() {
                            let word = ScopeWord {
                                kind: ScopeKind::Inherit,
                                visibility,
                                module_function,
                            };
                            globals.store[iseq].late_toggle = Some((class_id, word));
                            globals.store[iseq].set_standing_toggle(Some(word));
                        }
                        return Ok(());
                    };
                    cfp = prev;
                    if cfp.lfp().func_id() != home {
                        continue;
                    }
                    let scope = self.def_scope(globals, cfp.lfp());
                    if let Some(home) = scope.home
                        && let DefinitionContext::Class(id) = scope.context
                        && id == class_id
                    {
                        break home;
                    }
                }
            }
            (None, DefinitionContext::Receiver(_)) => return Ok(()),
        };
        let kind = home.scope_word().map_or(ScopeKind::Inherit, |w| w.kind);
        let word = ScopeWord {
            kind,
            visibility,
            module_function,
        };
        if let Some(iseq) = globals.store[home.func_id()].is_iseq() {
            globals.store[iseq].late_toggle = None;
            globals.store[iseq].set_standing_toggle(Some(word));
        }
        home.set_scope_word(word);
        Ok(())
    }

    /// Lexical parent for `module Foo; end` / `class Foo; end`: the scope
    /// the running code was *written* in. `class_eval` and its kin change
    /// where a `def` goes, not this.
    pub(crate) fn lexical_context_class_id(&self, globals: &Globals) -> ClassId {
        let func_id = self.definition_func_id(globals);
        let (outermost, _) = self.cfp().lfp().outermost();
        // A class body's iseq has the class of its last execution, the
        // frame the one of this execution.
        if outermost.func_id() == func_id && globals.store[func_id].is_classdef() {
            return outermost.self_val().as_class_id();
        }
        func_id.lexical_class(&globals.store)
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
        } else if let Some(top) = nesting.first_mut() {
            let self_val = self.cfp().nearest_ruby_frame().lfp().self_val();
            let func_id = globals.store[iseq].func_id();
            *top = Self::innermost_cref_for(globals, *top, func_id, self_val);
        }
        nesting
    }
}
