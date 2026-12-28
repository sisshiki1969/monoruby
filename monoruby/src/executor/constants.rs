use super::*;

impl Executor {
    pub(crate) fn get_qualified_constant(
        &mut self,
        globals: &mut Globals,
        base: ClassId,
        name: &[&str],
    ) -> Result<Value> {
        let mut class = globals.store[base].get_module();
        for name in name {
            let name = IdentId::get_id(name);
            class = self
                .get_constant_checked(globals, class.id(), name)?
                .expect_class_or_module(&globals.store)?;
        }
        Ok(class.as_val())
    }

    /// Wait until no *other* thread is part-way through this
    /// constant's autoload.
    ///
    /// CRuby blocks a reader for the duration of another thread's load
    /// and then hands it the result, rather than letting it either
    /// raise or start a second load of the same file. Waiting is the
    /// sleep-and-retry `Executor::require`'s per-feature load lock
    /// uses; a loader that died without unwinding leaves a marker no
    /// live thread owns, which we clear and take over.
    fn wait_for_foreign_autoload(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> Result<()> {
        loop {
            let Some(owner) = globals
                .get_constant(class_id, name)
                .and_then(|state| state.autoload_entry())
                .and_then(|entry| entry.loading_owner())
                .filter(|&owner| owner != crate::scheduler::current_thread_id())
            else {
                return Ok(());
            };
            if !crate::scheduler::thread_alive_by_id(owner) {
                globals.store.discard_autoload_value(class_id, name);
                globals
                    .store
                    .set_autoload_state(class_id, name, AutoloadState::Idle);
                return Ok(());
            }
            crate::scheduler::sleep(self, globals, Some(std::time::Duration::from_millis(1)))?;
        }
    }

    ///
    /// Try to get a value of the constant `name` of the class `class_id`.
    ///
    /// If an error occurs (in autoload), return Err.
    ///
    pub(crate) fn get_constant(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> Result<Option<Value>> {
        // A load another thread is running has to finish before we can
        // say anything about this constant.
        self.wait_for_foreign_autoload(globals, class_id, name)?;
        let (feature, feature_val) = match globals.get_constant(class_id, name) {
            None => return Ok(None),
            Some(state) => match &state.kind {
                ConstStateKind::Loaded(v) => {
                    let v = *v;
                    let deprecated = state.is_deprecated();
                    if deprecated {
                        let qualified =
                            format!("{}::{}", class_id.get_name(&globals.store), name);
                        crate::value::emit_deprecated_constant_warning(
                            self, globals, &qualified,
                        )?;
                    }
                    return Ok(Some(v));
                }
                // First read of `TOPLEVEL_BINDING`: build it now, over
                // the main script's frame if that frame is running.
                ConstStateKind::LazyToplevelBinding => {
                    return Ok(Some(self.materialize_toplevel_binding(globals)));
                }
                ConstStateKind::Autoload(entry) => match entry.state {
                    // Same-thread re-entry while the autoload's own
                    // require is in flight. If the file has already
                    // assigned the constant, this thread — and only
                    // this thread — can see it; otherwise behave as
                    // "not yet defined" without re-triggering, matching
                    // CRuby's recursion guard. The caller will surface
                    // NameError or const_missing. (A load running on
                    // *another* thread was waited out above, so this
                    // arm is always our own.)
                    AutoloadState::Loading { .. } => return Ok(entry.value),
                    // A retired entry has already had its file run
                    // while registered. While the feature stays loaded
                    // there is nothing left to run, and CRuby does not
                    // dispatch `require` at all — the constant simply
                    // reads as undefined, registration and all. (A file
                    // that registers an autoload onto itself and then
                    // defines the constant relies on this: the `class`
                    // keyword's own lookup must not re-enter the
                    // require that is running it.) Once the feature
                    // leaves `$LOADED_FEATURES` the entry is live again
                    // and the next read runs the file, which may define
                    // the constant after all.
                    AutoloadState::Consumed
                        if !crate::builtins::autoload_pending(globals, &entry.feature) =>
                    {
                        return Ok(None);
                    }
                    AutoloadState::Consumed | AutoloadState::Idle => {
                        (entry.feature.clone(), entry.feature_value())
                    }
                },
            },
        };

        // The file is already running on this thread — for another
        // constant, or required directly before this one was registered.
        // There is nothing to load: the constant is undefined for now,
        // and still registered.
        if crate::builtins::autoload_feature_in_flight(self, globals, &feature) {
            return Ok(None);
        }

        // A slot that was already `Consumed` goes back to `Consumed` if
        // this load does not define it either — unlike a fresh (`Idle`)
        // registration, which is dropped so later references stop
        // re-entering `require` at all.
        let was_consumed = globals
            .get_constant(class_id, name)
            .and_then(|state| state.autoload_entry())
            .is_some_and(|entry| entry.state == AutoloadState::Consumed);
        // Mark the slot Loading for the duration of the require, naming
        // this thread: a recursive reference from inside the file we're
        // about to load is rejected by the branch above, and one from
        // any other thread waits for us in
        // `wait_for_foreign_autoload`.
        let owner = crate::scheduler::current_thread(self).id();
        globals
            .store
            .set_autoload_state(class_id, name, AutoloadState::Loading { owner });

        let _level = self.inc_require_level();

        #[cfg(feature = "dump-require")]
        eprintln!("{} > Autoload:{:?}", "  ".repeat(_level), name);

        // CRuby fires the autoload by *dispatching* `require` on the
        // top-level main object (`rb_funcall(rb_vm_top_self(), ...)`),
        // so a redefined/mocked `main.require` intercepts the load.
        let res = {
            let main = globals.main_object;
            // Tell the `require` we are about to dispatch that it is an
            // autoload's own load, not a direct one.
            self.autoload_require = true;
            self.at_const_read(globals, |vm, globals| {
                vm.invoke_method_inner(
                    globals,
                    IdentId::get_id("require"),
                    main,
                    &[feature_val],
                    None,
                    None,
                )
            })
        };

        #[cfg(feature = "dump-require")]
        eprintln!("{} < Autoload:{:?}", "  ".repeat(_level), name);

        self.dec_require_level();
        // Normally `Executor::require` has taken it; clear it here too,
        // in case a redefined `require` returned or raised without ever
        // reaching one.
        self.autoload_require = false;

        // `Kernel#require` answers whether it *ran* the file, or found
        // the feature already loaded and did nothing. A slot the load
        // leaves undefined is retired either way, but only a file that
        // really ran retires it for good — see below.
        let loaded = match res {
            Err(e) => {
                // require failed (LoadError, syntax error, …). Revert
                // the slot to what it was so a future reference may
                // retry, matching CRuby's behaviour of leaving the
                // autoload registration intact across a failed load,
                // and throw away whatever the half-run file assigned.
                globals.store.discard_autoload_value(class_id, name);
                globals.store.set_autoload_state(
                    class_id,
                    name,
                    if was_consumed {
                        AutoloadState::Consumed
                    } else {
                        AutoloadState::Idle
                    },
                );
                return Err(e);
            }
            Ok(v) => v.as_bool(),
        };

        // require returned successfully. Either the file defined the
        // constant — the assignment is sitting in the autoload entry,
        // this thread's alone until now — or it didn't. Publishing it
        // here is what makes it everyone's, and it is why a waiting
        // thread sees a whole constant rather than a half-built one.
        globals.store.publish_autoload(class_id, name);

        // A slot still registered as an autoload means the file never
        // defined the constant. CRuby surfaces NameError; drop the
        // entry so subsequent references see "missing" rather than
        // re-entering require.
        match globals.get_constant(class_id, name) {
            None => Ok(None),
            Some(state) => match &state.kind {
                ConstStateKind::Loaded(v) => Ok(Some(*v)),
                // Only an autoload slot reaches here (this is the
                // post-`require` re-read of the slot the load was
                // triggered for).
                ConstStateKind::LazyToplevelBinding => Ok(None),
                ConstStateKind::Autoload(_) if was_consumed && !loaded => {
                    // The slot was already retired by an earlier direct
                    // `require`, and this reference found the feature
                    // still loaded, so nothing ran that could have
                    // defined the constant. Leave it retired rather
                    // than dropped: `Module#constants(false)` keeps
                    // listing the name, and once the feature leaves
                    // `$LOADED_FEATURES` a later reference runs the
                    // file again. (That run is the `loaded` case, which
                    // falls through to the arm below and drops the
                    // entry — the file has now had its chance.)
                    globals
                        .store
                        .set_autoload_state(class_id, name, AutoloadState::Consumed);
                    Ok(None)
                }
                ConstStateKind::Autoload(_) => {
                    // CRuby's verbose mode (`$VERBOSE = true`) emits
                    // `warning: Expected <file> to define
                    // <Owner::Name> but it didn't` whenever an
                    // autoload's file completed without defining the
                    // expected constant. Surface the same message via
                    // `$stderr.write` so mspec's `complain` matcher
                    // catches it.
                    let verbose = globals
                        .get_gvar(IdentId::get_id("$VERBOSE"))
                        .is_some_and(|v| v == Value::bool(true));
                    if verbose {
                        let parent_name = globals.store.qualified_name(class_id);
                        let qualified = if parent_name.is_empty() {
                            name.to_string()
                        } else {
                            format!("{parent_name}::{}", name)
                        };
                        // `rb_warning`: at the line of the reference
                        // that set the load off (#2128).
                        let at = self
                            .const_read_location(globals)
                            .map_or(String::new(), |loc| format!("{loc}: "));
                        let msg = format!(
                            "{at}warning: Expected {} to define {} but it didn't\n",
                            feature.display(),
                            qualified
                        );
                        self.write_warning(globals, msg);
                    }
                    globals.remove_constant(class_id, name);
                    Ok(None)
                }
            },
        }
    }

    ///
    /// Get constant with *name* and parent class *class_id*.
    ///
    /// If not found, set uninitialized constant error and return None.
    ///
    pub(crate) fn get_constant_checked(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> Result<Value> {
        match self.get_constant(globals, class_id, name)? {
            Some(v) => Ok(v),
            None => {
                let receiver = globals.store[class_id].get_module().as_val();
                Err(MonorubyErr::uninitialized_constant_in(name, receiver))
            }
        }
    }

    pub(crate) fn get_constant_superclass(
        &mut self,
        globals: &mut Globals,
        mut module: Module,
        name: IdentId,
    ) -> Result<Option<Value>> {
        loop {
            match self.get_constant(globals, module.id(), name)? {
                Some(v) => return Ok(Some(v)),
                None => match module.superclass() {
                    Some(superclass) => module = superclass,
                    None => break,
                },
            };
        }
        Ok(None)
    }

    /// Walk the ancestor chain of *module* to find the constant *name* and
    /// return both its value and the class on which it is defined. Used by
    /// callers that need to enforce constant visibility, since visibility is
    /// stored on the *defining* class.
    pub(crate) fn get_constant_superclass_with_class(
        &mut self,
        globals: &mut Globals,
        mut module: Module,
        name: IdentId,
    ) -> Result<(Value, ClassId)> {
        // The starting module is the one CRuby reports as
        // `NameError#receiver`, not whichever ancestor the walk ends on.
        let receiver = module.as_val();
        loop {
            // Snapshot whether the class has the constant before triggering
            // autoload, since `get_constant` may transition the entry from
            // `Autoload` to `Loaded` and we still want to attribute the
            // visibility to the defining class.
            let owns = globals.store[module.id()].has_own_constant(name);
            match self.get_constant(globals, module.id(), name)? {
                Some(v) => {
                    if owns {
                        return Ok((v, module.id()));
                    } else {
                        // Should not normally happen since `get_constant`
                        // only returns Some when the entry exists on this
                        // class, but be defensive.
                        return Ok((v, module.id()));
                    }
                }
                None => match module.superclass() {
                    Some(superclass) => module = superclass,
                    None => break,
                },
            };
        }
        Err(MonorubyErr::uninitialized_constant_in(name, receiver))
    }

    /// Ancestor-chain lookup for the segment of a **qualified** reference
    /// (`A::B`). Like [`Self::get_constant_superclass`] but the walk stops
    /// before Object unless the qualifier itself is Object: a qualified
    /// reference does not fall through to top-level constants
    /// (`String::Hash` raises `NameError` even though `Hash` is a top-level
    /// constant). Mirrors CRuby's `rb_const_search` skipping `rb_cObject`.
    pub(super) fn get_constant_superclass_qualified(
        &mut self,
        globals: &mut Globals,
        mut module: Module,
        name: IdentId,
    ) -> Result<Option<Value>> {
        let start = module.id();
        loop {
            let cid = module.id();
            // A qualified reference does not see Object's *own* top-level
            // constants (`String::Hash` ⇒ NameError), but the walk still
            // continues past Object into its included modules / BasicObject
            // (`ChildA::CONST` where `CONST` lives in a module mixed into
            // Object is still found). So skip only Object's own table.
            let skip_own = cid == OBJECT_CLASS && start != OBJECT_CLASS;
            if !skip_own {
                if let Some(v) = self.get_constant(globals, cid, name)? {
                    return Ok(Some(v));
                }
            }
            match module.superclass() {
                Some(superclass) => module = superclass,
                None => return Ok(None),
            }
        }
    }

    /// Walk the ancestor chain of *module* to find *name*; if missing, fall
    /// back to `module.const_missing(name)` so user-defined hooks fire for
    /// qualified `Foo::Bar` access (matching CRuby's `rb_const_get`). The
    /// walk does not fall through to top-level constants on Object.
    pub(crate) fn get_qualified_constant_with_missing(
        &mut self,
        globals: &mut Globals,
        module: Module,
        name: IdentId,
    ) -> Result<Value> {
        if let Some(v) = self.get_constant_superclass_qualified(globals, module, name)? {
            return Ok(v);
        }
        self.invoke_const_missing(globals, module, name)
    }

    /// Invoke `module.const_missing(name)` and rewrap a NameError so its
    /// `name` attribute is preserved across `raise ex_obj` (which otherwise
    /// rebuilds the error and drops the constructor-set name).
    pub(crate) fn invoke_const_missing(
        &mut self,
        globals: &mut Globals,
        module: Module,
        name: IdentId,
    ) -> Result<Value> {
        self.const_missing_count += 1;
        let res = self.at_const_read(globals, |vm, globals| {
            vm.invoke_method_inner(
                globals,
                IdentId::CONST_MISSING,
                module.as_val(),
                &[Value::symbol(name)],
                None,
                None,
            )
        });
        match res {
            Ok(v) => Ok(v),
            Err(e) if matches!(e.kind, MonorubyErrKind::Name(..)) => {
                // The default `Module#const_missing` raises a bare
                // NameError; re-attach the name and the receiver (the
                // module the lookup started on — `Object` for a bare
                // top-level reference) that CRuby reports.
                Err(e.nameerr_about(name, Some(module.as_val())))
            }
            Err(e) => Err(e),
        }
    }

    pub(super) fn search_constant_checked(
        &mut self,
        globals: &mut Globals,
        name: IdentId,
        current_func: FuncId,
    ) -> Result<Value> {
        match self.search_constant_no_missing(globals, name, current_func)? {
            Some(v) => Ok(v),
            None => {
                // CRuby invokes `const_missing` on the innermost lexical
                // class when unqualified constant lookup fails; user-defined
                // hooks (e.g. `Delegator.const_missing` delegating to
                // `::Object.const_get`) can resolve the reference. The
                // default `Module#const_missing` raises NameError,
                // preserving the previous behaviour for classes without a
                // custom hook.
                let lexical_class = self.const_missing_lexical_class(globals, current_func);
                let module = globals[lexical_class].get_module();
                self.invoke_const_missing(globals, module, name)
            }
        }
    }

    /// Innermost lexical class used as the `const_missing` receiver when
    /// unqualified lookup fails.
    fn const_missing_lexical_class(
        &mut self,
        globals: &mut Globals,
        current_func: FuncId,
    ) -> ClassId {
        let current_func = globals.store.lexical_owner(current_func);
        let frame_func = globals.store.lexical_owner(self.cfp().lfp().func_id());
        if frame_func != current_func {
            let fc = frame_func.lexical_class(globals);
            if fc != OBJECT_CLASS {
                return fc;
            }
        }
        current_func.lexical_class(globals)
    }

    /// The lexical + ancestor-chain resolution of an *unqualified* constant
    /// reference, triggering autoload but **without** falling back to
    /// `const_missing`. Returns `Ok(None)` when the constant simply does
    /// not exist. Used both by [`Self::search_constant_checked`] (which then
    /// invokes `const_missing`) and by `defined?`'s qualifier resolution
    /// (which must not fire `const_missing`).
    pub(super) fn search_constant_no_missing(
        &mut self,
        globals: &mut Globals,
        name: IdentId,
        current_func: FuncId,
    ) -> Result<Option<Value>> {
        // A `define_method` body reports itself as the method; its lexical
        // scope is its mother's.
        let current_func = globals.store.lexical_owner(current_func);
        // Search the current frame's lexical_context first (covers string
        // eval where the eval's ISeqInfo has the receiver's class set).
        let frame_func = globals.store.lexical_owner(self.cfp().lfp().func_id());
        if frame_func != current_func {
            // instance_eval("...") checks the receiver's class between
            // the singleton class and the caller's lexical scopes. The
            // singleton is the innermost entry of the eval body's own
            // nesting and the caller's scopes are the rest, so the walk
            // is split around the receiver-class check.
            match Self::instance_eval_class(globals, frame_func) {
                Some(c) => {
                    self.instance_eval_cref_refresh(globals);
                    if let Some(v) = self.search_lexical_slice(globals, name, frame_func, 0..1)? {
                        return Ok(Some(v));
                    }
                    if globals.store.get_constant(c, name).is_some()
                        && let Some(v) = self.get_constant(globals, c, name)?
                    {
                        return Ok(Some(v));
                    }
                    if let Some(v) =
                        self.search_lexical_slice(globals, name, frame_func, 1..usize::MAX)?
                    {
                        return Ok(Some(v));
                    }
                }
                None => {
                    if let Some(v) = self.search_lexical_stack(globals, name, frame_func)? {
                        return Ok(Some(v));
                    }
                }
            }
        }
        // Then search the enclosing method's lexical_context.
        if let Some(v) = self.search_lexical_stack(globals, name, current_func)? {
            return Ok(Some(v));
        }
        // For superclass fallback, prefer the frame's lexical class if the
        // frame has its own lexical_context (i.e. string eval), otherwise
        // use the enclosing method's lexical class.
        let lexical_class = if frame_func != current_func {
            let fc = frame_func.lexical_class(globals);
            if fc != OBJECT_CLASS {
                fc
            } else {
                current_func.lexical_class(globals)
            }
        } else {
            current_func.lexical_class(globals)
        };
        // Ancestor-phase lookup starts at the *runtime* cref too.
        let lexical_class = self.runtime_innermost_cref(globals, lexical_class, current_func);
        let module = globals[lexical_class].get_module();
        match self.get_constant_superclass(globals, module, name)? {
            Some(v) => return Ok(Some(v)),
            None => {
                // Fall back to Object class, matching CRuby's implicit
                // top-level cref.  This ensures that classes inheriting from
                // BasicObject can still resolve top-level constants.
                if lexical_class == BASIC_OBJECT_CLASS {
                    if let Some(v) = self.get_constant(globals, OBJECT_CLASS, name)? {
                        return Ok(Some(v));
                    }
                }
            }
        }
        Ok(None)
    }

    /// The receiver's class for an `instance_eval("...")` frame func —
    /// see `ISeqInfo::instance_eval_class`.
    fn instance_eval_class(globals: &Globals, frame_func: FuncId) -> Option<ClassId> {
        globals.store[frame_func]
            .is_iseq()
            .and_then(|iseq| globals.store[iseq].instance_eval_class)
    }

    /// Non-triggering probe of a constant directly on `class_id` —
    /// returns true if a value exists or an autoload is still pending
    /// (registered and either never run or run before its feature was
    /// dropped, or `Loading` on another thread), false for missing
    /// entries, for a retired autoload whose file is still loaded, and
    /// for one this thread is part-way through that has not assigned
    /// the constant yet. Mirrors CRuby's `rb_const_defined_at` with
    /// `autoload_load = FALSE`.
    pub(crate) fn probe_constant_at(
        globals: &Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> bool {
        match globals.store.get_constant(class_id, name) {
            None => false,
            Some(state) => match &state.kind {
                // A not-yet-built `TOPLEVEL_BINDING` is defined —
                // `defined?` / `const_defined?` must say so without
                // building it, exactly as they do for an idle autoload.
                ConstStateKind::Loaded(_) | ConstStateKind::LazyToplevelBinding => true,
                ConstStateKind::Autoload(entry) => match entry.state {
                    // Pending — unless its file is running on this
                    // thread, for another constant registered to it:
                    // CRuby finds the feature provided, so there is
                    // nothing to load and the constant is not there yet
                    // (#2128).
                    AutoloadState::Idle => {
                        !crate::builtins::autoload_running_here(globals, &entry.feature)
                    }
                    // Retired, but only for as long as its file stays
                    // loaded — see `module::autoload_pending`.
                    AutoloadState::Consumed => {
                        crate::builtins::autoload_pending(globals, &entry.feature)
                    }
                    // Only the loading thread sees through its own
                    // in-flight autoload — as not-yet-defined until the
                    // file assigns the constant, and as defined after.
                    // To every other thread the slot still reads as the
                    // registered autoload it was before the load began.
                    AutoloadState::Loading { .. } => {
                        if entry.loading_here() {
                            entry.value.is_some()
                        } else {
                            true
                        }
                    }
                },
            },
        }
    }

    /// Non-triggering walk of the ancestor chain of `module`. Used by
    /// `defined?` / `Module#const_defined?` for the final lookup
    /// segment so that autoload-registered constants register as
    /// "defined" without invoking `require`.
    pub(crate) fn probe_constant_superclass(
        globals: &Globals,
        mut module: Module,
        name: IdentId,
    ) -> bool {
        loop {
            if Self::probe_constant_at(globals, module.id(), name) {
                return true;
            }
            match module.superclass() {
                Some(superclass) => module = superclass,
                None => return false,
            }
        }
    }

    /// Non-triggering walk of the ancestor chain for the *final* segment
    /// of a **qualified** reference (`A::B`). Unlike
    /// [`Self::probe_constant_superclass`], the walk stops before Object
    /// unless the qualifier itself is Object: a qualified reference does
    /// not fall through to top-level constants (`defined?(Foo::String)` is
    /// `nil` even though `String` is a top-level constant). Mirrors
    /// CRuby's `rb_const_search` skipping `rb_cObject` for `klass != Object`.
    pub(crate) fn probe_constant_superclass_qualified(
        globals: &Globals,
        module: Module,
        name: IdentId,
    ) -> bool {
        let start = module.id();
        let mut module = module;
        loop {
            let cid = module.id();
            // Skip only Object's *own* constant table for a qualified
            // lookup; keep walking into Object's included modules /
            // BasicObject (see `get_constant_superclass_qualified`).
            let skip_own = cid == OBJECT_CLASS && start != OBJECT_CLASS;
            if !skip_own && Self::probe_constant_at(globals, cid, name) {
                // A qualified reference to a `private_constant` is not
                // considered defined (`defined?(A::PrivConst)` ⇒ nil).
                return !globals.store[cid].is_constant_private(name);
            }
            match module.superclass() {
                Some(superclass) => module = superclass,
                None => return false,
            }
        }
    }

    /// Non-triggering walk of the ancestor chain that also returns the
    /// defining class so a caller can enforce visibility (private
    /// constants are still considered defined, but qualified-access
    /// callers may want to raise `NameError: private constant` —
    /// matching `find_constant`'s behaviour but without firing
    /// autoload).
    pub(crate) fn probe_constant_superclass_with_class(
        globals: &Globals,
        mut module: Module,
        name: IdentId,
    ) -> Option<ClassId> {
        loop {
            if Self::probe_constant_at(globals, module.id(), name) {
                return Some(module.id());
            }
            match module.superclass() {
                Some(superclass) => module = superclass,
                None => return None,
            }
        }
    }

    /// Non-triggering search of the *lexical* scope chain (innermost
    /// first). Used by `defined?(Foo)` for unqualified references.
    fn probe_lexical_stack(
        &self,
        globals: &Globals,
        name: IdentId,
        current_func: FuncId,
    ) -> bool {
        let iseq = match globals.store[current_func].is_iseq() {
            Some(iseq) => iseq,
            None => return false,
        };
        let mut first = true;
        for module in globals.store[iseq].lexical_context.iter().rev().copied() {
            let module = if first {
                first = false;
                self.runtime_innermost_cref(globals, module, current_func)
            } else {
                module
            };
            // CRuby's `vm_get_ev_const` reads the constant table of each
            // lexical scope itself, and an autoload entry it finds there
            // is defined whatever state it is in — one whose file is
            // running, or has run without defining the constant,
            // included (#2128). Only the ancestor walk that follows asks
            // whether there is anything left to load.
            if globals
                .store
                .get_constant(module, name)
                .is_some_and(|state| state.is_autoload())
                || Self::probe_constant_at(globals, module, name)
            {
                return true;
            }
        }
        false
    }

    /// Run `f`, which calls the method a constant reference dispatches —
    /// `const_missing`, an autoload's `require` — with the reference as
    /// the call site when a Ruby frame's instruction is reading the
    /// constant: `caller` and backtraces show the line of the reference
    /// for that frame, where they showed the line its method starts at
    /// (#2335).
    fn at_const_read<T>(
        &mut self,
        globals: &mut Globals,
        f: impl FnOnce(&mut Self, &mut Globals) -> T,
    ) -> T {
        match self.const_read_pc(globals) {
            Some(pc) => self.at_site_pc(pc, |vm| f(vm, globals)),
            None => f(self, globals),
        }
    }

    /// The pc of the constant-reading instruction the current frame is
    /// running, when the frame is a Ruby one in the middle of
    /// `find_constant` (the instruction is found through its site, since
    /// the frame's pc is not stored anywhere a callee can read). There may
    /// be no frame at all: a `-r` library that is not on `$LOAD_PATH`
    /// looks `Gem` up before the program starts.
    fn const_read_pc(&self, globals: &Globals) -> Option<usize> {
        let iseq_id = globals.store[self.try_cfp()?.lfp().func_id()].is_iseq()?;
        let index = self.const_read_index(globals, iseq_id)?;
        Some(globals.store[iseq_id].get_pc(index).as_ptr() as usize)
    }

    /// The index of the instruction of *iseq_id* that reads the constant
    /// `find_constant` is resolving.
    fn const_read_index(&self, globals: &Globals, iseq_id: ISeqId) -> Option<BcIndex> {
        let site = self.const_read_site?;
        let iseq = &globals.store[iseq_id];
        (0..iseq.bytecode().len())
            .map(BcIndex::from)
            .find(|&i| iseq.get_pc(i).const_read_site() == Some(site))
    }

    /// The `file:line` of the constant reference this frame is in the
    /// middle of, for a warning raised while resolving it: the reading
    /// instruction's line in a Ruby frame (found through the site
    /// `find_constant` is working on, since the frame's pc is not
    /// stored anywhere a callee can read), the calling line for a
    /// builtin (`Module#const_get`).
    pub(crate) fn const_read_location(&self, globals: &Globals) -> Option<String> {
        let func_id = self.cfp().lfp().func_id();
        let Some(iseq_id) = globals.store[func_id].is_iseq() else {
            return self.nearest_caller_location(&globals.store);
        };
        let index = self.const_read_index(globals, iseq_id)?;
        let iseq = &globals.store[iseq_id];
        Some(format!(
            "{}:{}",
            iseq.sourceinfo.file_name(),
            iseq.sourceinfo.get_line(&iseq.sourcemap[index.to_usize()])
        ))
    }

    /// Resolve a `ConstSiteId` for `defined?` semantics: intermediate
    /// segments are looked up with autoload triggering (CRuby resolves
    /// them via the regular `getconstant` path), but the *final*
    /// segment is probed without firing the autoload. Returns true if
    /// the constant is reachable.
    ///
    /// Errors from intermediate-segment resolution are swallowed —
    /// `defined?` reports `nil`, never propagates.
    pub(crate) fn probe_constant(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
    ) -> bool {
        let ConstSiteInfo {
            name,
            toplevel,
            mut prefix,
            base,
            ..
        } = globals.store[site_id].clone();
        // SAFETY: `base` slot was populated by the bytecode compiler.
        let base = base.map(|base| unsafe { self.get_slot(base) }.unwrap());
        let current_func = globals.store.lexical_owner(self.method_func_id());
        let parent = if let Some(base) = base {
            match base.is_class_or_module() {
                Some(m) => m.id(),
                None => return false,
            }
        } else if toplevel {
            OBJECT_CLASS
        } else if prefix.is_empty() {
            // Single-segment unqualified reference: walk lexical
            // contexts (innermost first), then the enclosing class's
            // ancestor chain — all non-triggering.
            let frame_func = globals.store.lexical_owner(self.cfp().lfp().func_id());
            if frame_func != current_func {
                if self.probe_lexical_stack(globals, name, frame_func) {
                    return true;
                }
                // instance_eval("...") checks the receiver's class
                // between the singleton class and the caller's scopes.
                if let Some(c) = Self::instance_eval_class(globals, frame_func) {
                    if Self::probe_constant_at(globals, c, name) {
                        return true;
                    }
                }
            }
            if self.probe_lexical_stack(globals, name, current_func) {
                return true;
            }
            let lexical_class = if frame_func != current_func {
                let fc = frame_func.lexical_class(&globals.store);
                if fc != OBJECT_CLASS {
                    fc
                } else {
                    current_func.lexical_class(&globals.store)
                }
            } else {
                current_func.lexical_class(&globals.store)
            };
            let module = globals.store[lexical_class].get_module();
            if Self::probe_constant_superclass(globals, module, name) {
                return true;
            }
            // BasicObject subclasses fall through to Object.
            if lexical_class == BASIC_OBJECT_CLASS
                && Self::probe_constant_at(globals, OBJECT_CLASS, name)
            {
                return true;
            }
            return false;
        } else {
            // Resolve the leading qualifier. `defined?` must not fire
            // `const_missing` for an undefined qualifier (e.g.
            // `defined?(Undefined::Object)` leaves `Object.const_missing`
            // untouched), so use the no-missing search.
            let parent = prefix.remove(0);
            match self.search_constant_no_missing(globals, parent, current_func) {
                Ok(Some(v)) => match v.is_class_or_module() {
                    Some(m) => m.id(),
                    None => return false,
                },
                Ok(None) | Err(_) => return false,
            }
        };
        let mut parent = parent;
        for constant in prefix {
            match self.get_constant_superclass_with_class(
                globals,
                globals.store[parent].get_module(),
                constant,
            ) {
                Ok((val, _)) => match val.is_class_or_module() {
                    Some(m) => parent = m.id(),
                    None => return false,
                },
                Err(_) => return false,
            }
        }
        // Qualified final segment: does not fall through to top-level
        // constants on Object (unless the qualifier is Object itself).
        Self::probe_constant_superclass_qualified(globals, globals.store[parent].get_module(), name)
    }

    /// Recover the *runtime* innermost cref when the statically stamped
    /// one is stale. A `def` inside a re-executed class body (most
    /// notably inside `class << obj`, or a `class X` nested in one)
    /// shares its iseq across executions while `enter_classdef`
    /// re-stamps the static `lexical_context` per execution (last write
    /// wins) — so the recorded innermost class may belong to a
    /// *different* execution. Detection: the stamped class is no longer
    /// on the receiver's ancestor chain. Recovery: the runtime cref is
    /// the ancestor that owns the executing method (for a plain `def`
    /// in a class body, the innermost cref IS the defining class).
    pub(crate) fn runtime_innermost_cref(
        &self,
        globals: &Globals,
        statically: ClassId,
        current_func: FuncId,
    ) -> ClassId {
        let self_val = self.cfp().lfp().self_val();
        Self::innermost_cref_for(globals, statically, current_func, self_val)
    }

    /// [`Self::runtime_innermost_cref`] of a frame of *current_func* whose
    /// receiver is *self_val*.
    pub(crate) fn innermost_cref_for(
        globals: &Globals,
        statically: ClassId,
        current_func: FuncId,
        self_val: Value,
    ) -> ClassId {
        // Staleness is only possible when the def is lexically nested
        // (at any depth) inside a `class << obj` body — every other
        // classdef form re-opens the same class on re-execution, so
        // the stamp cannot go stale. Never substitute otherwise: a
        // singleton def (`def a.meth`) legitimately has a cref that is
        // unrelated to the receiver's ancestry.
        if !globals.store[current_func]
            .is_iseq()
            .is_some_and(|iseq| globals.store[iseq].in_singleton_lexical)
        {
            return statically;
        }
        if Self::static_cref_plausible(globals, self_val, statically) {
            return statically;
        }
        let self_class = self_val.class();
        let mut module = Some(globals.store[self_class].get_module());
        while let Some(m) = module {
            if globals.store.class_owns_func(m.id(), current_func) {
                // For a plain `def` the owner IS the cref. For a
                // singleton def (`def self.f` in a class body nested
                // under `class << obj`) the owner is the metaclass
                // while the cref is the attached class itself — the
                // stamped entry being a non-singleton class tells the
                // two forms apart.
                if globals.store[statically].get_module().is_singleton().is_none() {
                    if let Some(attached) = globals.store[m.id()]
                        .get_module()
                        .is_singleton()
                        .and_then(|v| v.is_class_or_module())
                    {
                        return attached.id();
                    }
                }
                return m.id();
            }
            module = m.superclass();
        }
        statically
    }

    /// Is `statically` a plausible innermost cref for this receiver?
    /// True when it lies on the receiver's class ancestry (a plain
    /// `def` in a class body), or — for a class/module receiver — on
    /// the receiver's *own* ancestry: a singleton method (`def M.f`,
    /// `class << self` inside `module M`) runs with self == M while
    /// its cref is M or an enclosing module, neither of which appears
    /// among the metaclass's ancestors.
    fn static_cref_plausible(globals: &Globals, self_val: Value, statically: ClassId) -> bool {
        if globals
            .store
            .static_cref_plausible_for_class(self_val.class(), statically)
        {
            return true;
        }
        // Checked directly on the value as well: a class/module
        // receiver whose metaclass has not been materialized has a
        // plain class (`Class`/`Module`) that carries no attachment.
        if let Some(m) = self_val.is_class_or_module() {
            if globals.store.class_in_ancestors(m.id(), statically) {
                return true;
            }
        }
        false
    }

    /// The self-dependence key for the constant cache: `Some(self's
    /// class)` for any method lexically nested under `class << obj`.
    /// Resolution there goes through [`Self::runtime_innermost_cref`],
    /// which depends only on self's class, so the cached result is
    /// valid exactly for the same self class. The key must NOT be
    /// weakened to `None` when the static stamp happens to be
    /// plausible for the current receiver: plausibility is relative
    /// to the *current* stamp, and a later re-execution of the
    /// `class << obj` body re-stamps it, silently invalidating what a
    /// `None`-keyed entry resolved against.
    pub(crate) fn const_lexical_self_key(
        &self,
        globals: &Globals,
        current_func: FuncId,
    ) -> Option<ClassId> {
        let iseq = globals.store[current_func].is_iseq()?;
        if !globals.store[iseq].in_singleton_lexical {
            return None;
        }
        // For a class/module receiver (a classdef body, or `def
        // self.f`), key by the module's own id: its metaclass may be
        // unmaterialized, in which case `.class()` is the shared
        // `Class`/`Module` and would alias distinct receivers.
        let self_val = self.cfp().lfp().self_val();
        Some(match self_val.is_class_or_module() {
            Some(m) => m.id(),
            None => self_val.class(),
        })
    }

    fn search_lexical_stack(
        &mut self,
        globals: &mut Globals,
        name: IdentId,
        current_func: FuncId,
    ) -> Result<Option<Value>> {
        self.search_lexical_slice(globals, name, current_func, 0..usize::MAX)
    }

    /// Walk `current_func`'s lexical nesting, innermost first, over the
    /// given slice of it. The range exists for `instance_eval "..."`,
    /// whose lookup order interleaves the receiver's *class* between the
    /// innermost entry (the receiver's singleton class) and the rest.
    fn search_lexical_slice(
        &mut self,
        globals: &mut Globals,
        name: IdentId,
        current_func: FuncId,
        range: std::ops::Range<usize>,
    ) -> Result<Option<Value>> {
        // `current_func` can legitimately be a builtin frame when the
        // `Module#class_eval` / `instance_eval` / `Kernel#eval` site
        // walked the cfp chain to find the nearest Ruby frame for the
        // outer scope but dispatch is now happening *inside* a
        // bytecode block whose containing method is still the builtin.
        // No iseq -> nothing to walk; return None and let the caller
        // fall through to the ancestor-chain lookup.
        let iseq = match globals.store[current_func].is_iseq() {
            Some(iseq) => iseq,
            None => return Ok(None),
        };
        let mut stack = globals.store[iseq]
            .lexical_context
            .iter()
            .rev()
            .cloned()
            .collect::<Vec<_>>();
        if let Some(first) = stack.first_mut() {
            *first = self.runtime_innermost_cref(globals, *first, current_func);
        }
        let end = range.end.min(stack.len());
        if range.start >= end {
            return Ok(None);
        }
        for module in stack[range.start..end].to_vec() {
            if globals.store.get_constant(module, name).is_some() {
                // Trigger autoload / read the value. If the autoload
                // resolved to "no constant" (e.g. the file did not
                // define the symbol on this lexical class), fall
                // through to the next outer scope so a parent-scope
                // definition can satisfy the lookup. This matches
                // CRuby's "looks up in parent scope after failed
                // autoload" behaviour.
                if let Some(v) = self.get_constant(globals, module, name)? {
                    return Ok(Some(v));
                }
            }
        }
        Ok(None)
    }
}

impl Executor {
    ///
    /// Find Constant in current class context.
    ///
    /// This fn returns the value of the constant and the class id of the base object.
    /// It is necessary to check the base class for keeping cache consistency.
    ///
    pub(crate) fn find_constant(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
    ) -> Result<(Value, Option<Value>)> {
        self.find_constant_impl(globals, site_id, true)
    }

    ///
    /// Like [`Self::find_constant`], but the *final* constant name is resolved
    /// without falling back to `const_missing` — an undefined constant yields
    /// a `NameError` (mapped to `nil` by the `||=` / `&&=` check path) instead
    /// of invoking a user `const_missing` hook. The scope (module part) is
    /// still resolved normally, since evaluating `A::B` in `A::B::C ||= v` is
    /// an ordinary read that may legitimately fire `const_missing`. Matches
    /// CRuby, whose constant op-assign checks definedness without `const_missing`.
    ///
    pub(crate) fn find_constant_no_missing(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
    ) -> Result<(Value, Option<Value>)> {
        self.find_constant_impl(globals, site_id, false)
    }

    pub(super) fn find_constant_impl(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
        final_missing: bool,
    ) -> Result<(Value, Option<Value>)> {
        let outer_site = self.const_read_site.replace(site_id);
        let res = self.find_constant_at_site(globals, site_id, final_missing);
        self.const_read_site = outer_site;
        res
    }

    pub(super) fn find_constant_at_site(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
        final_missing: bool,
    ) -> Result<(Value, Option<Value>)> {
        let ConstSiteInfo {
            name,
            toplevel,
            mut prefix,
            base,
            ..
        } = globals.store[site_id].clone();
        // SAFETY: get_slot is safe to call here because we're accessing a valid slot
        // that was previously set by the bytecode compiler.
        let base = base.map(|base| unsafe { self.get_slot(base) }.unwrap());
        let current_func = self.method_func_id();
        let mut parent = if let Some(base) = base {
            base.expect_namespace(&globals.store)?.id()
        } else if toplevel {
            OBJECT_CLASS
        } else if prefix.is_empty() {
            // Lexical access (`Foo` with no qualifier): visibility is not
            // enforced. Constants are reachable from their own lexical
            // scope regardless of `private_constant`.
            let v = if final_missing {
                self.search_constant_checked(globals, name, current_func)?
            } else {
                match self.search_constant_no_missing(globals, name, current_func)? {
                    Some(v) => v,
                    None => return Ok((Value::nil(), None)),
                }
            };
            return Ok((v, None));
        } else {
            let parent = prefix.remove(0);
            self.search_constant_checked(globals, parent, current_func)?
                .expect_namespace(&globals.store)?
                .id()
        };
        for constant in prefix {
            // Each intermediate `Foo::Bar::...::Name` lookup is a qualified
            // access; enforce visibility for it as well. CRuby's
            // `rb_public_const_get` checks visibility *before* firing
            // autoload, so a `private_constant` registered on an
            // autoload entry rejects the access without ever invoking
            // `require`. Probe the ancestor chain non-triggering to
            // find the defining class, check visibility, then resolve
            // (triggering) only if visibility passes.
            let module = globals[parent].get_module();
            if let Some(defining) =
                Self::probe_constant_superclass_with_class(globals, module, constant)
            {
                check_constant_visibility(globals, defining, constant)?;
            }
            let val = self.get_qualified_constant_with_missing(globals, module, constant)?;
            parent = val.expect_namespace(&globals.store)?.id();
        }
        let module = globals[parent].get_module();
        if !final_missing {
            // `||=` / `&&=` definedness check on the (already-resolved) scope:
            // return the value if the constant exists on the ancestor chain,
            // otherwise `nil` — without invoking `const_missing`, and without
            // enforcing `private_constant` visibility (a bare op-assign target
            // is reachable like a definedness probe).
            let v = match self.get_constant_superclass_qualified(globals, module, name)? {
                Some(v) => v,
                None => Value::nil(),
            };
            return Ok((v, base));
        }
        if let Some(defining) = Self::probe_constant_superclass_with_class(globals, module, name) {
            if globals.store[defining].is_constant_private(name) {
                // A private constant routes through `const_missing` (CRuby
                // calls it), so a custom hook may intercept. If the hook
                // (default or `super`) raises, surface the "private
                // constant" NameError carrying the defining class and name.
                return match self.invoke_const_missing(globals, module, name) {
                    Ok(v) => Ok((v, base)),
                    Err(_) => {
                        let receiver = globals.store[defining].get_module().get();
                        Err(MonorubyErr::nameerr_showing(
                            format_args!(
                                "private constant {}::",
                                defining.get_name(&globals.store)
                            ),
                            name,
                            format_args!(" referenced"),
                            Some(receiver),
                        ))
                    }
                };
            }
        }
        let v = self.get_qualified_constant_with_missing(globals, module, name)?;
        Ok((v, base))
    }

    pub(crate) fn set_constant(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
        val: Value,
    ) -> Result<()> {
        let ConstSiteInfo {
            toplevel,
            base,
            mut prefix,
            name,
            source_loc,
            ..
        } = globals.store[site_id].clone();
        let mut parent = if let Some(base) = base {
            // SAFETY: get_slot is safe to call here because we're accessing a valid slot
            // that was previously set by the bytecode compiler.
            let base = unsafe { self.get_slot(base) }.unwrap();
            base.expect_namespace(&globals.store)?.id()
        } else if toplevel {
            OBJECT_CLASS
        } else if prefix.is_empty() {
            // CRuby semantics: an unqualified `X = …` assigns into the
            // *lexical* class — the cref captured at parse time — not the
            // runtime class context. The two diverge inside `class_eval` /
            // `module_eval` / `instance_eval` blocks (and `Struct.new(...) do
            // ... end`, which uses `module_eval` internally), where the
            // runtime context is the receiver but the lexical scope is the
            // block's enclosing scope. Mirror `find_constant` / `def`'s use
            // of the iseq-recorded lexical context.
            self.instance_eval_cref_for_definition(globals)?;
            self.definition_func_id(globals)
                .lexical_class(&globals.store)
        } else {
            let parent = prefix.remove(0);
            let current_func = self.method_func_id();
            self.search_constant_checked(globals, parent, current_func)?
                .expect_namespace(&globals.store)?
                .id()
        };
        // The scope `A::B` of `A::B::C = v` is an ordinary read: each
        // segment is looked up along the ancestors, with visibility
        // enforced, and falls back to `const_missing`, as in
        // `find_constant`.
        for constant in prefix {
            let module = globals[parent].get_module();
            if let Some(defining) =
                Self::probe_constant_superclass_with_class(globals, module, constant)
            {
                check_constant_visibility(globals, defining, constant)?;
            }
            parent = self
                .get_qualified_constant_with_missing(globals, module, constant)?
                .expect_namespace(&globals.store)?
                .id();
        }
        // `rb_const_set` checks the namespace first: a frozen class or
        // module takes no new constant.
        globals.store[parent]
            .get_module()
            .as_val()
            .ensure_not_frozen(&globals.store)?;
        // Re-initialization warning, matching CRuby's
        // `rb_const_set_visibility`: the same wording (and same `$stderr`
        // delivery) used by `Module#const_set` so mspec's `complain`
        // matcher catches both code-paths.
        let location = source_loc.as_ref().map(|loc| loc.to_string());
        self.warn_already_initialized_constant(globals, parent, name, location);
        globals.set_constant(parent, name, val);
        if let Some(loc) = &source_loc {
            globals.store[parent].record_constant_location(name, loc.clone());
        }
        let receiver = globals.store[parent].get_module().into();
        let site = source_loc.map(|loc| HookSite::Line(loc.source, loc.line));
        self.invoke_const_added(globals, receiver, name, site)
    }

    /// Run `receiver.const_added(name)`, with `site` (the definition's
    /// location) visible to `caller_locations` inside the hook — see
    /// `hook_sites`.
    pub(crate) fn invoke_const_added(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        name: IdentId,
        site: Option<HookSite>,
    ) -> Result<()> {
        let pushed = site.is_some_and(|site| {
            self.hook_sites.push(site);
            true
        });
        let res = self.invoke_method_inner(
            globals,
            IdentId::CONST_ADDED,
            receiver,
            &[Value::symbol(name)],
            None,
            None,
        );
        if pushed {
            self.hook_sites.pop();
        }
        res?;
        Ok(())
    }

    ///
    /// Find and return a class variable with `name`.
    ///
    pub(crate) fn find_class_variable(
        &self,
        globals: &mut Globals,
        name: IdentId,
    ) -> Result<Value> {
        let parent = self.get_parent(globals)?;
        globals.get_class_variable(parent, name).map(|(_, v)| v)
    }

    ///
    /// [`Self::find_class_variable`] for a `LoadCvar` site, through the
    /// site's cache word (`cache`, the instruction's second word):
    /// `cvar_state << 32 | owner`, the class the name resolved to from
    /// this site's scope. While the state stands, nothing that decides the
    /// resolution has changed (`globals::cvar_state`): the walk up the
    /// ancestry, its "overtaken" check and the lexical scope walk are all
    /// skipped, and the read is one lookup in the owner's table.
    ///
    pub(crate) fn find_class_variable_cached(
        &self,
        globals: &mut Globals,
        name: IdentId,
        cache: &mut u64,
    ) -> Result<Value> {
        let state = crate::globals::cvar_state();
        if (*cache >> 32) as u32 == state
            && let Some(owner) = ClassId::from(*cache as u32)
            && let Some(v) = globals.own_class_variable(owner, name)
        {
            return Ok(v);
        }
        let parent = self.get_parent(globals)?;
        let (owner, v) = globals.get_class_variable(parent, name)?;
        *cache = ((state as u64) << 32) | owner.id().u32() as u64;
        Ok(v)
    }

    ///
    /// Set a class variable with `name` to `val` for a `StoreCvar` site:
    /// in the class that already defines it, else in the lexical parent,
    /// through the site's cache word (see [`Self::find_class_variable_cached`]).
    ///
    pub(crate) fn set_class_variable_cached(
        &self,
        globals: &mut Globals,
        name: IdentId,
        val: Value,
        cache: &mut u64,
    ) -> Result<()> {
        if (*cache >> 32) as u32 == crate::globals::cvar_state()
            && let Some(owner) = ClassId::from(*cache as u32)
        {
            // The owner has the variable (removing it moves the state),
            // so this store creates nothing and leaves the state alone.
            globals.set_class_variable(owner, name, val);
            return Ok(());
        }
        let parent = self.get_parent(globals)?;
        let owner = match globals.search_class_variables_superclass(parent, name) {
            Some((module, _)) => module,
            None => parent,
        };
        globals.set_class_variable(owner.id(), name, val);
        // Read after the store: creating the variable moved the state, and
        // from now on the name resolves to `owner` from this scope.
        *cache = ((crate::globals::cvar_state() as u64) << 32) | owner.id().u32() as u64;
        Ok(())
    }

    ///
    /// Get the parent module of the current context.
    ///
    /// Walks outward from the innermost running func along the static
    /// mother chain: a plain block defers to its enclosing method, but
    /// a receiver-anchored eval body (`class_eval("...")`) carries its
    /// own stamped `lexical_context` even though it *runs* as a block,
    /// so the runtime method frame must not be consulted directly.
    ///
    /// Singleton-class cref entries are skipped (CRuby's
    /// `vm_get_cvar_base`): `class << obj` bodies, `def self.f`, and
    /// `instance_eval("...")` — whose eval iseq's innermost entry
    /// stands for the receiver's singleton class — all resolve class
    /// variables in the enclosing non-singleton scope (or fail with
    /// the toplevel error).
    pub(super) fn get_parent(&self, globals: &Globals) -> Result<Module> {
        let fid = self.cfp().lfp().func_id();
        if let Some(mut iseq_id) = globals.store[fid].is_iseq() {
            loop {
                let iseq = &globals.store[iseq_id];
                // The innermost entry of an `instance_eval "..."` body
                // is its singleton cref whether or not the receiver has
                // a singleton class yet.
                let skip = iseq.instance_eval_class.is_some() as usize;
                for parent in iseq.lexical_context.iter().rev().skip(skip) {
                    let module = globals[*parent].get_module();
                    if module.is_singleton().is_none() {
                        return Ok(module);
                    }
                }
                // Outward one enclosing body at a time: a string eval
                // body sits between a block written in it and the
                // method that called the eval.
                let enclosing = iseq.outer.unwrap_or(iseq.mother().0);
                if enclosing == iseq_id {
                    break;
                }
                iseq_id = enclosing;
            }
        }
        Err(MonorubyErr::runtimeerr(
            "class variable access from toplevel",
        ))
    }
}
