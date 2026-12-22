//!
//! Defining methods, aliases, attributes and classes, the hooks
//! they fire, and refinements.
//!

use super::*;

impl Executor {
    /// Invoke method_added or singleton_method_added callback for `class_id`.
    pub(crate) fn invoke_method_added(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: Option<FuncId>,
    ) -> Result<()> {
        // CRuby reports a redefined basic operation before running the
        // hook, at the line of the definition that replaced it. This is
        // the one place every `def` / `define_method` / `alias` /
        // `attr_*` passes through with an executor in hand, which is
        // what running `Warning.warn` needs — see
        // `Executor::warn_redefined_basic_ops`.
        let def_loc = func_id
            .and_then(|func_id| globals.store[func_id].is_iseq())
            .map(|iseq| {
                let info = &globals.store[iseq];
                format!(
                    "{}:{}",
                    info.sourceinfo.file_name(),
                    info.sourceinfo.get_line(&info.loc)
                )
            })
            .or_else(|| self.nearest_caller_location(&globals.store));
        self.warn_redefined_basic_ops(globals, def_loc)?;
        let module = globals.store[class_id].get_module();
        let (hook, receiver) = if let Some(original_obj) = module.is_singleton() {
            (IdentId::SINGLETON_METHOD_ADDED, original_obj)
        } else {
            (IdentId::METHOD_ADDED, module.into())
        };
        // `caller_locations` inside the hook must report the line of the
        // `def` that triggered it. The hook is dispatched through the
        // invoker, which writes no caller pc, so the location travels
        // out-of-band — see `hook_sites`.
        let pushed = func_id
            .and_then(|func_id| globals.store[func_id].is_iseq())
            .map(|iseq| {
                let info = &globals.store[iseq];
                HookSite::Loc(info.sourceinfo.clone(), info.loc)
            });
        let pushed = pushed.is_some_and(|site| {
            self.hook_sites.push(site);
            true
        });
        let res =
            self.invoke_method_inner(globals, hook, receiver, &[Value::symbol(name)], None, None);
        if pushed {
            self.hook_sites.pop();
        }
        res?;
        Ok(())
    }

    ///
    /// CRuby's `rb_vm_cref()` for a lookup made from native code: the
    /// refinement set of the nearest *user* Ruby frame at or outside the
    /// current one. Native frames are walked through, and so are the
    /// frames of monoruby's Ruby-written core builtins (`builtins/*.rb`),
    /// which are C frames in CRuby.
    ///
    /// This is the scope of what CRuby resolves *with* refinements
    /// although the lookup is not a call site of the running frame:
    ///
    /// - a call made with `CALL_PUBLIC` (`rb_funcallv_public`:
    ///   `inject(:+)`, `public_send`, `ARGF`'s forwarding) — see
    ///   [`Self::invoke_method_public`];
    /// - `&obj`: CRuby calls `#to_proc` in the caller's own iseq
    ///   (`vm_caller_setup_arg_block`), under that iseq's refinements;
    ///   monoruby passes the object through the block slot and converts
    ///   lazily, in whatever frame first needs the block;
    /// - `&:sym`: CRuby builds the proc at the call site with the site's
    ///   refinements captured (`refine_sym_proc_call`); monoruby carries
    ///   the bare Symbol and resolves the name when the block is yielded
    ///   to, from inside e.g. the Ruby-written `Array#map`;
    /// - `rb_respond_to` asked by a C extension, and the scope a `def`, a
    ///   class body or a `refine` block is evaluated in.
    ///
    /// Every *other* lookup is either a call site of the running frame
    /// ([`Self::site_refinements`]) or native code calling a method of
    /// its operand, which sees no refinement — see [`Self::find_method`].
    ///
    pub(crate) fn ruby_level_refinements(&self, globals: &Globals) -> RefinementSetId {
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_refinements(globals, self.cfp)
    }

    /// The set for the nearest user frame at or outside *cfp*: native
    /// frames and the Ruby-written core's are walked through. `EMPTY`
    /// when there is no frame at all (an `at_exit` handler runs with the
    /// control-frame chain already torn down) or no such frame below.
    pub(super) fn frame_refinements(globals: &Globals, cfp: Option<Cfp>) -> RefinementSetId {
        let mut cfp = cfp;
        while let Some(c) = cfp {
            let fid = c.lfp().func_id();
            if !globals.store[fid].meta().is_internal_builtin()
                && let Some(iseq) = globals.store[fid].is_iseq()
            {
                return globals.store.iseq_refinements(iseq);
            }
            cfp = c.prev();
        }
        RefinementSetId::EMPTY
    }

    ///
    /// The refinement set of the code *written* in the frame the
    /// interpreter is running — what a call site, an operator or an
    /// interpolation of that frame resolves under.
    ///
    /// Only a Ruby frame has one. Two kinds of frame answer `EMPTY`:
    ///
    /// - A **native** frame. A builtin calls the methods of its operands
    ///   as CRuby's C does, with `rb_funcall`, which no `using` reaches:
    ///   `[r, r1].sort` compares with the `<=>` the class defines, not the
    ///   one a refinement active where `sort` was called put in front of
    ///   it (#1998). The helpers the VM shares with the builtins
    ///   (`cmp_values`, `add_values`, …) read the scope here, so the same
    ///   helper is refinement-aware under `a <=> b` written in a refined
    ///   scope and blind under `Array#sort`.
    /// - One of monoruby's **Ruby-written core** methods
    ///   (`builtins/*.rb`). Those bodies are C in CRuby: `Array#map`'s own
    ///   `i += 1` is `rb_int_plus` and `Array#each`'s own `size` is
    ///   `RARRAY_LEN`. Resolving them against the scope that called the
    ///   builtin let a refined `Integer#+` end the loop after one
    ///   iteration (#1066) and a refined `Array#size` make `p 1` raise
    ///   (#2029).
    ///
    pub(crate) fn site_refinements(&self, globals: &Globals) -> RefinementSetId {
        // One load in a program that refines nothing.
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_site_refinements(globals, self.cfp)
    }

    ///
    /// Whether the frame currently running is one of monoruby's Ruby-written
    /// core builtins (`builtins/*.rb`) — see [`Meta::set_internal_builtin`].
    ///
    pub(crate) fn in_internal_builtin(&self) -> bool {
        self.cfp
            .is_some_and(|c| c.lfp().meta().is_internal_builtin())
    }

    ///
    /// Whether an operator applied to a receiver of `class` must be handed
    /// to a user redefinition instead of being computed by the builtin.
    ///
    /// The redefinition twin of [`Self::site_refinements`], and it
    /// declines for the same reason: `Array#map`'s own `i += 1` is the
    /// library's code, and in CRuby it is C — `rb_int_plus`, which cannot
    /// see `Integer#+` being redefined at all. Letting the redefinition
    /// reach it ended the loop after one iteration and returned a silently
    /// short result (issue #1135).
    ///
    pub(crate) fn dispatch_redefined_op(
        &self,
        globals: &Globals,
        class: ClassId,
        op: IdentId,
    ) -> bool {
        globals.store.basic_op_redefined()
            && globals.store.basic_op_redefined_for(class, op)
            && !self.in_internal_builtin()
    }

    ///
    /// Whether the scope [`Self::site_refinements`] answers for — the
    /// code that wrote the operator being run — activated any refinement.
    ///
    ///
    /// [`Self::site_refinements`] of the frame that called the builtin
    /// currently running, for a builtin that stands in for something
    /// CRuby does at the call site itself (`Store::site_target`): the
    /// caller's set if that is a user frame, no refinement if the builtin
    /// was reached any other way.
    ///
    pub(crate) fn caller_site_refinements(&self, globals: &Globals) -> RefinementSetId {
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_site_refinements(globals, self.cfp.and_then(|c| c.prev()))
    }

    pub(super) fn frame_site_refinements(globals: &Globals, cfp: Option<Cfp>) -> RefinementSetId {
        let Some(cfp) = cfp else {
            return RefinementSetId::EMPTY;
        };
        let info = &globals.store[cfp.lfp().func_id()];
        match info.is_iseq() {
            Some(iseq) if !info.meta().is_internal_builtin() => {
                globals.store.iseq_refinements(iseq)
            }
            _ => RefinementSetId::EMPTY,
        }
    }

    pub(crate) fn in_refined_scope(&self, globals: &Globals) -> bool {
        !self.site_refinements(globals).is_empty()
    }

    ///
    /// The refinement set of the code that called the builtin currently
    /// running — what the reflective entry points (`send`, `respond_to?`,
    /// `method`, …) resolve under, and what `Module.used_refinements`
    /// reports.
    ///
    /// Called from user code, or through native frames from it, that is
    /// the nearest user frame's set. Called by one of monoruby's
    /// Ruby-written core methods it is no refinement at all: there
    /// `x.respond_to?(:m)` followed by `x.m` is the core's spelling of
    /// CRuby's `rb_check_funcall`, and `x.__send__(:m)` of `rb_funcall`,
    /// neither of which a `using` reaches (#2029). The core says
    /// `public_send` where CRuby says `rb_funcallv_public`, which does
    /// see the user's refinements ([`Self::ruby_level_refinements`]).
    ///
    pub(crate) fn caller_refinements(&self, globals: &Globals) -> RefinementSetId {
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        if self.called_by_core() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_refinements(globals, self.cfp.and_then(|c| c.prev()))
    }

    ///
    /// `using`: activate *added* in the calling scope.
    ///
    /// The write lands on the scope's *mother* iseq — the top level, a
    /// class/module body or an eval body, the only places `using` is
    /// legal — where every block written in that scope will read it.
    ///
    pub(crate) fn activate_refinements(
        &mut self,
        globals: &mut Globals,
        added: &[(ClassId, ClassId)],
    ) {
        if added.is_empty() {
            return;
        }
        let Some(scope) = self.caller_scope_iseq(globals) else {
            return;
        };
        let base = globals.store.iseq_refinements(scope);
        let set = globals.store.refinements_mut().activated(base, added);
        globals.store[scope].refinements = Some(set);
        // Every inline cache and every compiled entry resolved under the
        // old set. `using` runs once per scope at load time, so the blunt
        // global invalidation is the right trade (doc/refinements.md §6.1).
        if set != base {
            Globals::class_version_inc();
        }
    }

    ///
    /// Activate *refinement* in the calling scope for the duration of a
    /// `refine` block, returning what to restore afterwards.
    ///
    /// The refinement being defined is active inside its own block
    /// (CRuby), which is what lets a refined method call its siblings and
    /// what `Refinement#import_methods` relies on.
    ///
    pub(crate) fn begin_refine_block(
        &mut self,
        globals: &mut Globals,
        refined: ClassId,
        refinement: ClassId,
    ) -> Option<(ISeqId, Option<RefinementSetId>)> {
        let scope = self.caller_scope_iseq(globals)?;
        let saved = globals.store[scope].refinements;
        let base = globals.store.iseq_refinements(scope);
        let set = globals
            .store
            .refinements_mut()
            .activated(base, &[(refined, refinement)]);
        globals.store[scope].refinements = Some(set);
        Some((scope, saved))
    }

    pub(crate) fn end_refine_block(
        &mut self,
        globals: &mut Globals,
        saved: Option<(ISeqId, Option<RefinementSetId>)>,
    ) {
        if let Some((scope, saved)) = saved {
            globals.store[scope].refinements = saved;
        }
    }

    /// The iseq that a `using` executed by the caller of the currently
    /// running builtin must write its cell on — the calling body itself
    /// (see `Store::refinement_cell_owner`).
    pub(super) fn caller_scope_iseq(&self, globals: &Globals) -> Option<ISeqId> {
        let caller = self.cfp().prev()?;
        let iseq = globals.store[caller.get_source_pos()].is_iseq()?;
        Some(globals.store.refinement_cell_owner(iseq))
    }

    ///
    /// Re-stamp every method defined in any of *owner*'s refinements with
    /// the set "the scope that ran `refine` ∪ all of *owner*'s
    /// refinements".
    ///
    /// A `def` inside `refine Foo do … end` snapshots what was activated
    /// when it ran, which cannot include a sibling `refine Bar do … end`
    /// that has not executed yet — but CRuby makes all of one module's
    /// refinements mutually visible from their method bodies. Running
    /// this at the end of each `refine` converges: by the last one, every
    /// body has the whole set.
    ///
    pub(crate) fn restamp_refinement_methods(&mut self, globals: &mut Globals, owner: ClassId) {
        // The owner's *own* refinements only. A module it includes may
        // host refinements too, but those are not visible from this
        // module's refined method bodies — only from a scope that
        // `using`s it (CRuby).
        let entries = globals.store.own_refinement_entries(owner);
        if entries.is_empty() {
            return;
        }
        let base = self.ruby_level_refinements(globals);
        let set = globals.store.refinements_mut().activated(base, &entries);
        let iseqs: Vec<ISeqId> = entries
            .iter()
            .flat_map(|(_, r)| {
                globals.store[*r]
                    .own_method_entries()
                    .into_iter()
                    .filter_map(|(_, fid, _)| fid)
                    .collect::<Vec<_>>()
            })
            .filter_map(|fid| globals.store[fid].is_iseq())
            .collect();
        for iseq in iseqs {
            globals.store[iseq].refinements = Some(set);
        }
    }

    ///
    /// Whether the body that called the currently running builtin is the
    /// file's top level — not a method, not a class/module body, and not
    /// nested in one.
    ///
    /// `main.using` is legal only there. A block counts as its lexical
    /// parent, so `[1].each { using R }` at the top level is allowed,
    /// exactly as CRuby has it.
    ///
    pub(crate) fn caller_is_toplevel(&self, globals: &Globals) -> bool {
        let Some(caller) = self.cfp().prev() else {
            return false;
        };
        let Some(iseq) = globals.store[caller.get_source_pos()].is_iseq() else {
            return false;
        };
        let mother = globals.store[iseq].mother().0;
        let fid = globals.store[mother].func_id();
        let info = &globals.store[fid];
        // A `class`/`module` body and a method body are both out. The top
        // level of a `Kernel#load(path, true)`-wrapped script is *in* —
        // it is still that file's top level, however the wrap rearranges
        // its lexical scope.
        !info.is_classdef() && !info.is_method()
    }

    /// The refinement set the definition site of a new method should
    /// snapshot — see `ISeqInfo::refinements`.
    pub(crate) fn definition_refinements(&self, globals: &Globals) -> RefinementSetId {
        self.ruby_level_refinements(globals)
    }

    /// The definition site of the innermost `method_added`-style hook
    /// currently running, if any. Unresolved: the caller turns it into a
    /// file and a line only if the backtrace walk actually needs it. See
    /// [`Self::hook_sites`].
    pub(crate) fn hook_site(&self) -> Option<&HookSite> {
        self.hook_sites.last()
    }

    /// Run *f* with *site* as the innermost hook site (see
    /// [`Self::hook_sites`]).
    pub(crate) fn with_hook_site<T>(&mut self, site: HookSite, f: impl FnOnce(&mut Self) -> T) -> T {
        self.hook_sites.push(site);
        let res = f(self);
        self.hook_sites.pop();
        res
    }

    /// Register a singleton method and invoke the singleton_method_added hook.
    pub(crate) fn add_singleton_method(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
    ) -> Result<()> {
        let singleton_id = globals.store.get_metaclass(class_id).id();
        self.add_method(globals, singleton_id, name, func_id, visibility)
    }

    /// Register a public method and invoke the method_added hook.
    pub(crate) fn add_public_method(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
    ) -> Result<()> {
        self.add_method(globals, class_id, name, func_id, Visibility::Public)
    }

    /// Register a method with the given visibility and invoke the method_added hook.
    pub(crate) fn add_method(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
    ) -> Result<()> {
        globals.store.class_modify_check(class_id)?;
        globals.add_method(class_id, name, func_id, visibility);
        // Evict stale on-stack JIT frames *after* the store mutation and
        // *before* the `method_added` hook: if this definition redefined a
        // basic op, `set_bop_redefine` has just set the flags, and every JIT
        // frame currently on the stack (e.g. a caller whose inline integer
        // arithmetic follows the call that led here) must deopt on return
        // instead of resuming its compiled body — including inside the
        // `method_added` callback, which runs arbitrary Ruby. This funnel
        // covers every definition route (`def`, `Module#define_method`,
        // `alias`); checking before the store mutation (as the `def` path
        // used to) misses the very definition that sets the flags.
        Codegen::check_bop_redefine(self.cfp());
        self.invoke_method_added(globals, class_id, name, Some(func_id))
    }

    /// Like `add_method`, but records an explicit *original* definition
    /// name (used by `define_method` from a Method/UnboundMethod so that
    /// `Method#original_name` recovers the source method's name).
    pub(crate) fn add_method_with_original(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
        original_name: IdentId,
    ) -> Result<()> {
        globals.store.class_modify_check(class_id)?;
        globals.add_method_with_original(class_id, name, func_id, visibility, original_name, None);
        // BOP-redefinition eviction — see `add_method`.
        Codegen::check_bop_redefine(self.cfp());
        self.invoke_method_added(globals, class_id, name, Some(func_id))
    }

    /// Create an alias and invoke the method_added hook.
    pub(crate) fn alias_method_for_class(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        new_name: IdentId,
        old_name: IdentId,
    ) -> Result<()> {
        self.define_alias(globals, class_id, new_name, old_name, false)
    }

    /// Create an alias (*twin*: one that names itself, see
    /// `Globals::alias_method_for_class`) and invoke the method_added hook.
    pub(crate) fn define_alias(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        new_name: IdentId,
        old_name: IdentId,
        twin: bool,
    ) -> Result<()> {
        globals.store.class_modify_check(class_id)?;
        globals.alias_method_for_class(class_id, new_name, old_name, twin)?;
        // BOP-redefinition eviction (`alias_method :+, :other`) — see `add_method`.
        Codegen::check_bop_redefine(self.cfp());
        self.invoke_method_added(globals, class_id, new_name, None)
    }

    /// Define an attr_reader and invoke the method_added hook.
    pub(crate) fn define_attr_reader(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        method_name: IdentId,
        visi: Visibility,
    ) -> Result<IdentId> {
        globals.store.class_modify_check(class_id)?;
        let ivar_name = self.attr_ivar_name(&globals.store, method_name);
        let (name, func_id) = globals.define_attr_reader_of(class_id, method_name, ivar_name, visi);
        self.record_attr_def_site(globals, func_id);
        self.invoke_method_added(globals, class_id, name, None)?;
        Ok(name)
    }

    /// Define an attr_writer and invoke the method_added hook.
    pub(crate) fn define_attr_writer(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        method_name: IdentId,
        visi: Visibility,
    ) -> Result<IdentId> {
        globals.store.class_modify_check(class_id)?;
        let ivar_name = self.attr_ivar_name(&globals.store, method_name);
        let (name, func_id) = globals.define_attr_writer_of(class_id, method_name, ivar_name, visi);
        self.record_attr_def_site(globals, func_id);
        self.invoke_method_added(globals, class_id, name, None)?;
        Ok(name)
    }

    /// The instance variable behind the attribute *method_name* an
    /// `attr_*` call is defining: `@name` — except that in a file with
    /// the `# monoruby-hidden-ivars: true` magic comment, `attr_reader
    /// :__name` is over the hidden `/__name`, the variable the file's
    /// own `@__name` names (`BytecodeGen::ivar_ident`).
    pub(super) fn attr_ivar_name(&self, store: &Store, method_name: IdentId) -> IdentId {
        if method_name.name_starts_with(b"__")
            && self
                .nearest_caller_site(store)
                .is_some_and(|(sourceinfo, _)| sourceinfo.hidden_ivars)
        {
            IdentId::get_id(&format!("/{}", method_name.get_name()))
        } else {
            IdentId::add_ivar_prefix(method_name)
        }
    }

    /// Remember where the `attr_*` call that defined *func_id* was
    /// written, so `#source_location` and `#inspect` can report it.
    /// An attribute method has no iseq to carry it (#1517).
    pub(super) fn record_attr_def_site(&self, globals: &mut Globals, func_id: FuncId) {
        if let Some(site) = self.nearest_caller_site(&globals.store) {
            globals.store[func_id].set_def_site(site);
        }
    }

    /// Invoke method_removed or singleton_method_removed callback for `class_id`.
    pub(crate) fn invoke_method_removed(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> Result<()> {
        let module = globals.store[class_id].get_module();
        let (hook, receiver) = if let Some(original_obj) = module.is_singleton() {
            (IdentId::SINGLETON_METHOD_REMOVED, original_obj)
        } else {
            (IdentId::METHOD_REMOVED, module.into())
        };
        self.invoke_method_inner(globals, hook, receiver, &[Value::symbol(name)], None, None)?;
        Ok(())
    }

    /// Invoke method_undefined or singleton_method_undefined callback for `class_id`.
    pub(crate) fn invoke_method_undefined(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> Result<()> {
        let module = globals.store[class_id].get_module();
        let (hook, receiver) = if let Some(original_obj) = module.is_singleton() {
            (IdentId::SINGLETON_METHOD_UNDEFINED, original_obj)
        } else {
            (IdentId::METHOD_UNDEFINED, module.into())
        };
        self.invoke_method_inner(globals, hook, receiver, &[Value::symbol(name)], None, None)?;
        Ok(())
    }

    ///
    /// Return the *FuncId* whose `lexical_context` should be inherited when a
    /// method is defined in the current frame.
    ///
    /// In the common case this is the enclosing method (the outermost LFP).
    /// However, when we are executing inside a string `eval` /
    /// `class_eval` / `module_eval` / `instance_eval`, the immediate frame's
    /// iseq carries a dedicated `lexical_context` (seeded by
    /// `compile_script_eval`) which must take precedence over the caller's
    /// context, otherwise methods defined via string-eval cannot resolve
    /// class variables / constants scoped to the eval's receiver.
    ///
    /// The frame of an `instance_eval "..."` body, when the nearest
    /// Ruby frame is one: its iseq and its receiver.
    ///
    /// CRuby's cref for such a body holds the *receiver* and a
    /// "singleton" flag, not a class: constants are read through
    /// `CLASS_OF(self)` (`CREF_CLASS`) and the singleton class is made
    /// only when something is defined (`CREF_CLASS_FOR_DEFINITION`).
    /// Here the body's innermost `lexical_context` entry stands for
    /// that cref and is re-stamped as the receiver's class moves: by
    /// [`Self::instance_eval_cref_refresh`] where the nesting is read,
    /// by [`Self::instance_eval_cref_for_definition`] where it is
    /// defined into.
    pub(super) fn instance_eval_frame(&self, globals: &Globals) -> Option<(ISeqId, Value)> {
        let lfp = self.cfp().nearest_ruby_frame().lfp();
        // A block written in the body shares its cref (and, unless it
        // was rebound, its receiver).
        let fid = globals.store.lexical_owner(lfp.func_id());
        let iseq = globals.store[fid].is_iseq()?;
        globals.store[iseq].instance_eval_class?;
        Some((iseq, lfp.self_val()))
    }

    /// `CREF_CLASS` of an `instance_eval "..."` body: the receiver's
    /// class as it is now — its singleton class once it has one.
    pub(crate) fn instance_eval_cref_refresh(&self, globals: &mut Globals) {
        if let Some((iseq, receiver)) = self.instance_eval_frame(globals)
            && let Some(top) = globals.store[iseq].lexical_context.last_mut()
        {
            *top = receiver.class();
        }
    }

    /// `CREF_CLASS_FOR_DEFINITION` of an `instance_eval "..."` body: a
    /// constant, a class or a method defined there lands on the
    /// receiver's singleton class, which is made now — a TypeError for
    /// a receiver that cannot have one.
    pub(crate) fn instance_eval_cref_for_definition(&self, globals: &mut Globals) -> Result<()> {
        if let Some((iseq, receiver)) = self.instance_eval_frame(globals) {
            let singleton = globals.store.get_singleton(receiver)?.id();
            if let Some(top) = globals.store[iseq].lexical_context.last_mut() {
                *top = singleton;
            }
        }
        Ok(())
    }

    pub(crate) fn definition_func_id(&self, globals: &Globals) -> FuncId {
        let current = self.method_func_id();
        // A block written in a string eval body defines into that body's
        // scope (`Store::lexical_owner`).
        let frame = globals.store.lexical_owner(self.cfp().lfp().func_id());
        if frame != current
            && let Some(iseq) = globals.store[frame].is_iseq()
            && !globals.store[iseq].lexical_context.is_empty()
        {
            frame
        } else {
            current
        }
    }

    /// Whether the current execution point sits directly inside a
    /// *method* body (walking out of def-transparent eval frames), so
    /// a `def` here is a nested definition.
    pub(super) fn def_in_method_body(&self, globals: &Globals) -> bool {
        let mut fid = self.cfp().lfp().func_id();
        // A `def` in eval'd source behaves as if written at the
        // eval site, so walk out of def-transparent eval frames
        // (receiver-anchored `class_eval` / `instance_eval`
        // string bodies are not transparent — see
        // `ISeqInfo::is_eval`).
        while let Some(iseq) = globals.store[fid].is_iseq()
            && globals.store[iseq].is_eval
            && let Some(outer) = globals.store[iseq].outer
        {
            fid = globals.store[outer].func_id();
        }
        // A `define_method` body is a block-style func promoted to a
        // method (its static Meta carries the proc-method bit): a `def`
        // inside it is a nested definition too.
        globals.store[fid].is_method() || globals.store[fid].meta().is_proc_method()
    }

    /// The definee a plain `def` at the current execution point
    /// targets — CRuby's cref class. Inside a method body, this is the
    /// cref captured when that method was installed
    /// (`ISeqInfo::nested_definee`); elsewhere it is the runtime class
    /// context (class/module body, `class_eval` / `instance_eval`
    /// receiver, or Object at the top level).
    pub(crate) fn plain_def_definee(&mut self, globals: &mut Globals) -> Result<ClassId> {
        let cref = self.get_class_context();
        // A `def` executed directly inside a *method* body is a nested
        // definition: its definee is the cref captured at the enclosing
        // method's definition (not the runtime cref, which may be a
        // caller's `instance_eval` / `class_eval` context leaking in
        // through the shared cref stack). A `def` in any other frame
        // (class/module body, `class_eval` / `instance_eval` block, or
        // the top level) uses the runtime cref.
        let in_method_body = self.def_in_method_body(globals);
        Ok(if in_method_body {
            let method_fid = self.method_func_id();
            if let Some(iseq) = globals.store[method_fid].is_iseq()
                && let Some(cref_class) = globals.store[iseq].nested_definee
            {
                cref_class
            } else {
                // No captured cref (a body installed outside the normal
                // def paths, e.g. an UnboundMethod re-bound elsewhere):
                // approximate with the owner class, falling back to the
                // lexical class — and never a singleton owner, since a
                // `def expr.m` body's cref is its surrounding scope.
                match globals.store[method_fid].owner_class().last() {
                    Some(&owner) if globals.store[owner].get_module().is_singleton().is_none() => {
                        owner
                    }
                    _ => self.lexical_context_class_id(globals),
                }
            }
        } else {
            match cref.context {
                DefinitionContext::Class(class_id) => class_id,
                DefinitionContext::Receiver(receiver) => {
                    globals.store.get_singleton(receiver)?.id()
                }
            }
        })
    }

    pub(crate) fn define_method(
        &mut self,
        globals: &mut Globals,
        name: IdentId,
        func: FuncId,
    ) -> Result<Value> {
        // In an `instance_eval "..."` body the method goes to the
        // receiver's singleton class, which its nesting then names.
        self.instance_eval_cref_for_definition(globals)?;
        let current_func = self.definition_func_id(globals);
        if let Some(iseq) = globals.store[func].is_iseq() {
            // Inherit the enclosing method's lexical context. The
            // enclosing frame may be a builtin (e.g. `class_eval` body
            // running inside an mspec wrapper); in that case, fall back
            // to an empty context rather than panicking on `iseq()`.
            let parent_ctx = match globals.store[current_func].is_iseq() {
                Some(parent) => globals.store[parent].lexical_context.clone(),
                None => Vec::new(),
            };
            globals.store[iseq].set_lexical_context(parent_ctx);
        } else {
            runtime::_dump_stacktrace(self, globals);
            return Err(MonorubyErr::runtimeerr(format!(
                "define func: {:?} {:016x}",
                name,
                (func.get() as u64) + ((name.get() as u64) << 32)
            )));
        }
        // The new body resolves under the refinement set as it stands
        // *now* — `def` snapshots (doc/refinements.md §7.1).
        let refinements = self.definition_refinements(globals);
        if let Some(iseq) = globals.store[func].is_iseq() {
            globals.store[iseq].refinements = Some(refinements);
        }
        let cref = self.get_class_context();
        let in_method_body = self.def_in_method_body(globals);
        let class_id = self.plain_def_definee(globals)?;
        // The freshly installed method captures this cref: a nested
        // `def` in its body lands in the same class.
        if let Some(iseq) = globals.store[func].is_iseq() {
            globals.store[iseq].nested_definee = Some(class_id);
        }
        // Defining a method modifies the target class/module; a frozen one
        // raises FrozenError, about the attached object for a singleton
        // class (`Store::class_modify_check`, also run by `add_method`).
        // An object frozen after its singleton class was made froze that
        // class with it (`Object#freeze`), so one check covers both.
        globals.store.class_modify_check(class_id)?;
        if cref.module_function {
            self.add_method(globals, class_id, name, func, Visibility::Private)?;
            globals.store.coverage.method_defined(func, class_id, name);
            self.add_singleton_method(globals, class_id, name, func, cref.visibility)?;
            let singleton = globals.store.get_metaclass(class_id).id();
            globals.store.coverage.method_defined(func, singleton, name);
        } else {
            // A nested `def` inside a method body resets the visibility to
            // public (CRuby resets the def-visibility scope on method
            // entry); every other frame keeps the current default (a
            // class-body toggle, or the top-level `private` default).
            let default_visibility = if in_method_body {
                Visibility::Public
            } else {
                cref.visibility
            };
            // Object-lifecycle hooks (`initialize`, `initialize_copy`, …)
            // and `respond_to_missing?` are always private when defined,
            // regardless of the current default visibility (CRuby's
            // `def` forces this via `rb_method_entry_make`).
            let visibility = if crate::globals::method::is_always_private_method(name) {
                Visibility::Private
            } else {
                default_visibility
            };
            self.add_method(globals, class_id, name, func, visibility)?;
            globals.store.coverage.method_defined(func, class_id, name);
        }
        // BOP-redefinition eviction fires inside `add_method` (after the store
        // mutation, before the `method_added` hook) — see the comment there.
        Ok(Value::nil())
    }

    pub fn to_s(&mut self, globals: &mut Globals, receiver: Value) -> Result<String> {
        self.invoke_method_inner(globals, IdentId::TO_S, receiver, &[], None, None)?
            .expect_string(globals)
    }

    /// Validate the `class X < expr` superclass operand: it must be a
    /// Class (not merely a Module), and not a singleton class.
    pub(super) fn expect_superclass(globals: &Globals, superclass: Value) -> Result<Module> {
        let m = superclass.is_class().ok_or_else(|| {
            MonorubyErr::typeerr(format!(
                "superclass must be an instance of Class (given an instance of {})",
                superclass.get_real_class_name(&globals.store)
            ))
        })?;
        if m.is_singleton().is_some() {
            return Err(MonorubyErr::typeerr(
                "can't make subclass of singleton class",
            ));
        }
        Ok(m)
    }

    pub(crate) fn define_class(
        &mut self,
        globals: &mut Globals,
        base: Option<Value>,
        name: IdentId,
        superclass: Option<Value>,
        is_module: bool,
        site: Option<HookSite>,
    ) -> Result<Value> {
        let parent = match base {
            Some(base) => base.expect_namespace(&globals.store)?.id(),
            // Use the lexical parent, not the runtime class-context
            // stack. The two diverge inside `class_eval` /
            // `module_eval` / `class_exec` / `instance_exec` blocks:
            // the runtime stack is pushed to the receiver (so that an
            // enclosed `def` lands on the receiver), but `module Foo;
            // end` / `class Foo; end` inside such a block must use
            // the block's captured lexical scope. CRuby's
            // `rb_vm_get_cref` / `rb_const_set` does the same.
            None => {
                self.instance_eval_cref_for_definition(globals)?;
                self.lexical_context_class_id(globals)
            }
        };
        // A qualified definition (`class A::B`) is a qualified constant
        // access, so `private_constant`-marked names are rejected — CRuby
        // raises "private constant A::B referenced". An unqualified `class
        // B` is a lexical access and stays exempt.
        if base.is_some() {
            check_constant_visibility(globals, parent, name)?;
        }
        let (self_val, is_new) = match self.get_constant(globals, parent, name)? {
            Some(val) => {
                // Reopening an existing constant: `class X` requires `X` to be
                // a Class, `module X` a Module. CRuby names the *constant*
                // (`X is not a class`), not the current value, and rejects
                // reopening a Module as a Class (and vice versa).
                // CRuby appends where the constant was defined
                // (`X is not a class\nfile:line: previous definition of
                // X was here`); a constant with no recorded location
                // (defined natively) leaves both fields empty there.
                let mismatch = |globals: &Globals, kind: &str| {
                    let (file, line) = [parent, OBJECT_CLASS]
                        .into_iter()
                        .find_map(|class| globals.store[class].get_constant_location(name))
                        .map_or((String::new(), String::new()), |(file, line)| {
                            (file.to_string(), line.to_string())
                        });
                    MonorubyErr::typeerr(format!(
                        "{name} is not a {kind}\n{file}:{line}: previous definition of {name} was here"
                    ))
                };
                let val = if is_module {
                    val.is_module().ok_or_else(|| mismatch(globals, "module"))?
                } else {
                    val.is_class().ok_or_else(|| mismatch(globals, "class"))?
                };
                if let Some(superclass) = superclass {
                    assert!(!is_module);
                    let superclass_id = Self::expect_superclass(globals, superclass)?.id();
                    if Some(superclass_id) != val.get_real_superclass().map(|m| m.id()) {
                        return Err(MonorubyErr::superclass_mismatch(name));
                    }
                }
                (val, false)
            }
            None => {
                let superclass = match superclass {
                    Some(superclass) => {
                        assert!(!is_module);
                        Self::expect_superclass(globals, superclass)?
                    }
                    None => globals.store.object_class(),
                };
                // The new class or module is a constant of *parent*.
                globals.store[parent]
                    .get_module()
                    .as_val()
                    .ensure_not_frozen(&globals.store)?;
                let new_module = if is_module {
                    globals.define_module_with_identid(name, parent)
                } else {
                    let new_class =
                        globals.define_class_with_identid(name, Some(superclass), parent);
                    // The `class` keyword copies the allocator into the new
                    // class (CRuby's `vm_declare_class`).
                    globals.store[new_class.id()].set_alloc_own();
                    // CRuby invokes `const_added` BEFORE `inherited` when a
                    // new class is created via the `class` keyword.
                    let parent_val = globals.store[parent].get_module().into();
                    self.invoke_const_added(globals, parent_val, name, site)?;
                    self.invoke_method_inner(
                        globals,
                        IdentId::INHERITED,
                        superclass.as_val(),
                        &[new_class.as_val()],
                        None,
                        None,
                    )?;
                    // Marked *after* the hooks, so a hook that defines a
                    // class of its own consumes its own mark first and
                    // does not steal this one.
                    self.pending_const_loc = Some((parent, name));
                    return self.finish_class_def(globals, new_class);
                };
                (new_module, true)
            }
        };
        if is_new {
            // Module case: const_added without inherited.
            let parent_val = globals.store[parent].get_module().into();
            self.invoke_const_added(globals, parent_val, name, site)?;
            self.pending_const_loc = Some((parent, name));
        }
        self.push_class_context(self_val.id());
        Ok(self_val.as_val())
    }

    /// Consume the mark left by `define_class` and record *loc* as the
    /// new constant's source location. See `pending_const_loc`.
    pub(crate) fn record_pending_const_loc(
        &mut self,
        globals: &mut Globals,
        file: String,
        line: u32,
    ) {
        if let Some((parent, name)) = self.pending_const_loc.take() {
            globals.store[parent].record_constant_location(name, file, line);
        }
    }

    pub(super) fn finish_class_def(&mut self, _globals: &mut Globals, new_class: Module) -> Result<Value> {
        self.push_class_context(new_class.id());
        Ok(new_class.as_val())
    }
}
