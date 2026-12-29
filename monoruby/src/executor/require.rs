//!
//! `require` and `load`, native extensions and gem activation.
//!

use super::*;

impl Executor {
    /// Load the extension at *path* and, once its `Init_` has
    /// succeeded, register it as a loaded feature — after any feature
    /// `Init_` itself required, as CRuby lists them.
    pub(super) fn load_native_feature(
        &mut self,
        globals: &mut Globals,
        path: &std::path::Path,
        feature_encoding: Option<Encoding>,
    ) -> Result<bool> {
        // Marked as loading while `Init_` runs, so that a `require` of
        // the same feature from inside it is a circular one (false)
        // rather than a second load.
        let loader = crate::scheduler::current_thread(self).id();
        globals.loading_features.insert(path.to_path_buf(), loader);
        let res = crate::ext::load_extension(self, globals, path);
        if res.is_ok() {
            globals.feature_path_encoding = feature_encoding;
            globals.add_loaded_feature(path);
        }
        globals.loading_features.remove(path);
        res.map(|_| true)
    }

    pub fn require(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        is_relative: bool,
    ) -> Result<bool> {
        // Consumed here, not at the dispatch site: the file's own
        // `require`s run after this point and are direct ones.
        let from_autoload = std::mem::take(&mut self.autoload_require);
        let feature_encoding = self
            .feature_encoding
            .take()
            .map(|enc| globals.expanded_path_encoding(enc));
        globals.feature_path_encoding = feature_encoding;
        let (file_body, canonicalized_path) = loop {
            let found = match globals.require_lib(self, file_name, is_relative) {
                // Not on `$LOAD_PATH` nor in a host gem: an installed gem
                // rubygems knows (one `gem install` put in monoruby's
                // own gem home) may provide it. Activating it splices
                // its require paths into `$LOAD_PATH`; then look again.
                Err(err)
                    if matches!(err.kind(), MonorubyErrKind::Load(_))
                        && self.activate_gem_for(globals, file_name, is_relative) =>
                {
                    globals.require_lib(self, file_name, is_relative)?
                }
                found => found?,
            };
            match found {
                crate::globals::RequireLoad::Load(body, path) => break (body, path),
                crate::globals::RequireLoad::Native(path) => {
                    return self.load_native_feature(globals, &path, feature_encoding);
                }
                crate::globals::RequireLoad::Foreign(path) => {
                    // A CRuby build of a host gem's extension: rebuild it
                    // against the C API layer and load that instead.
                    let built = self
                        .build_host_extension(globals, &path)
                        .filter(|built| crate::ext::is_capi_extension(built))
                        .ok_or_else(|| crate::globals::foreign_extension_error(&path))?;
                    if globals.is_feature_provided(&built) {
                        return Ok(false);
                    }
                    return self.load_native_feature(globals, &built, feature_encoding);
                }
                crate::globals::RequireLoad::AlreadyLoaded(path) => {
                    // The feature is provided — but its body may still
                    // be running on another thread (features register
                    // only once it has run). CRuby's per-feature load lock:
                    // block until the first loader finishes, then
                    // return false; if it failed, retry the load
                    // ourselves. Parked here, this thread reports
                    // `stop?` with a backtrace inside `Kernel#require`,
                    // which the concurrent-require specs poll for.
                    match globals.loading_features.get(&path) {
                        Some(&loader) if loader != crate::scheduler::current_thread(self).id() => {
                            if crate::scheduler::thread_alive_by_id(loader) {
                                crate::scheduler::sleep(
                                    self,
                                    globals,
                                    Some(std::time::Duration::from_millis(1)),
                                )?;
                                continue;
                            }
                            // Stale marker: the loader died without
                            // unwinding (bug path). Clear it and retry
                            // the load ourselves.
                            globals.loading_features.remove(&path);
                            continue;
                        }
                        // A circular require on the loading thread
                        // itself returns false; CRuby additionally
                        // warns in verbose mode.
                        Some(_) => {
                            let verbose =
                                GvarTable::get(self, globals, IdentId::get_id("$VERBOSE"));
                            if verbose.as_bool() {
                                self.warn_circular_require(globals, &path);
                            }
                            return Ok(false);
                        }
                        // No loader: already loaded.
                        None => return Ok(false),
                    }
                }
            }
        };
        // A host gem's file: activate its gem *before* running it, as
        // rubygems' own `require` does, so the gem's dependency
        // constraints are in force when the file's own requires resolve
        // (rubocop pins `json ~> 2.3`; its `require "json"` must not
        // activate a newer json installed next to it).
        self.activate_host_gem(globals, file_name, is_relative, &canonicalized_path);
        {
            let loader = crate::scheduler::current_thread(self).id();
            globals
                .loading_features
                .insert(canonicalized_path.clone(), loader);
            // Find every autoload-registered constant whose `feature`
            // resolves to the file we're about to execute. CRuby's
            // direct-require-of-an-autoload-target case flips those
            // entries to "loading" for the duration of the require —
            // `defined?` reports nil, `autoload?` returns nil, and if
            // the require returns without defining the constant the
            // entry is dropped so subsequent references raise
            // `NameError` rather than re-entering the (now already
            // loaded) file.
            // The require an autoload dispatches is about its own
            // constant, which the trigger in `Executor::get_constant`
            // brackets itself, and it leaves the other constants
            // registered under the *same feature String* as they were:
            // in CRuby they share that constant's `autoload_data`, whose
            // mutex — made for this load and never dropped — keeps them
            // reading as pending afterwards. A constant registered to
            // this file under another spelling (`"v.rb"` beside `"v"`)
            // has no part in that and is consumed like any other
            // (#2128).
            let matching = {
                let (mut matching, bare) = if from_autoload {
                    globals
                        .store
                        .find_respelled_autoload_entries(&canonicalized_path, file_name)
                } else {
                    globals
                        .store
                        .find_autoload_entries_for_paths(&[canonicalized_path.clone()])
                };
                // A bare feature names this file when requiring it
                // would load this file — the stub tree included, which
                // is searched ahead of `$LOAD_PATH` (#2113).
                for (class_id, name, feature) in bare {
                    if let Some(found) = globals.search_lib(self, &feature) {
                        let found = crate::globals::lexically_normalize(
                            &std::path::absolute(&found).unwrap_or(found),
                        );
                        if found == canonicalized_path {
                            matching.push((class_id, name));
                        }
                    }
                }
                matching
            };
            for (class_id, name) in &matching {
                globals.store.set_autoload_state(
                    *class_id,
                    *name,
                    AutoloadState::Loading { owner: loader },
                );
            }
            let res = self.load_impl(
                globals,
                file_body,
                &canonicalized_path,
                None,
                feature_encoding.map(|enc| (enc, enc)),
            );
            // The body has run: on success the feature is provided from
            // now on — listed *after* whatever the file required, as
            // CRuby's `rb_provide_feature` lists it. The lock only needs
            // to cover the body: waiters woken from here on see either
            // the registered feature (success) or a retriable miss
            // (failure, which registers nothing).
            if res.is_ok() {
                // The file's own `require`s set this for theirs.
                globals.feature_path_encoding = feature_encoding;
                globals.add_loaded_feature(&canonicalized_path);
            }
            globals.loading_features.remove(&canonicalized_path);
            let hooked = match res {
                Ok(()) => {
                    // The amendments monoruby has for this file run
                    // while its constants are still this thread's alone,
                    // so no other thread sees `RbConfig` (or a Bundler
                    // class) between the library's definition and the
                    // amended one.
                    let hooked = self.run_load_hooks(globals, &canonicalized_path);
                    // require body finished. Hand over whatever the
                    // file assigned: while it ran, those assignments
                    // were this thread's alone (see
                    // `Store::set_constant`), so publishing them is
                    // what makes them everyone's.
                    for (class_id, name) in &matching {
                        globals.store.publish_autoload(*class_id, *name);
                    }
                    // Any `matching` slot still
                    // sitting in `Autoload(Loading)` means the file
                    // did not define that constant. Mark each as
                    // `Consumed` so `const_defined?`/`autoload?` /
                    // `defined?` report it as missing while the name
                    // still appears in `Module#constants(false)` —
                    // CRuby's "the autoload is triggered when the
                    // same file is required directly does not raise
                    // an error if the autoload constant was not
                    // defined" behaviour.
                    for (class_id, name) in &matching {
                        if let Some(state) = globals.store.get_constant(*class_id, *name)
                            && state.is_autoload()
                        {
                            globals.store.set_autoload_state(
                                *class_id,
                                *name,
                                AutoloadState::Consumed,
                            );
                        }
                    }
                    hooked
                }
                Err(err) => {
                    // require raised. A constant the file had already
                    // assigned stays defined: this is a direct require,
                    // not the autoload, so the assignment simply replaced
                    // the registration (CRuby keeps it, and a later
                    // reference does not load the file again). Every
                    // other still-Autoload slot goes back to `Idle` so a
                    // future reference may try again, matching CRuby's
                    // "preserve the registration across a failed load"
                    // behaviour (per `does not remove the constant from
                    // Module#constants if load raises ...` specs).
                    for (class_id, name) in &matching {
                        if globals.store.publish_autoload(*class_id, *name).is_none() {
                            globals
                                .store
                                .set_autoload_state(*class_id, *name, AutoloadState::Idle);
                        }
                    }
                    return Err(err);
                }
            };
            hooked?;
            // monoruby front-loads every installed gem's require path onto
            // `$LOAD_PATH` (see build.rs) and additionally serves its own
            // pure-Ruby stubs for C-extension gems (e.g. `gosu`) from
            // `~/.monoruby/stub`. Either way a bare `require 'foo'`
            // resolves directly through the native loader and never
            // reaches rubygems' on-demand activation, so `Gem.loaded_specs`
            // stays empty. Library code such as
            // `Gem.loaded_specs["gosu"].full_gem_path` then raises a
            // `NoMethodError` on `nil`. When the file we just loaded came
            // from a host gem (`/gems/`) or from a C-extension-gem stub
            // (`~/.monoruby/stub`), ask the vendored rubygems to activate
            // the gem that provides this feature so its spec lands in
            // `Gem.loaded_specs`, matching CRuby — keyed on the requested
            // feature, not the resolved path, so a stub-shadowed gem still
            // activates its host spec.
            //
            // rubygems itself is booted lazily (`gem_prelude.rb` registers
            // `Gem` as an autoload), and the two origins treat that
            // differently:
            //  * a host gem's file is proof the program uses host gems, so
            //    the lookup goes through the autoload and boots rubygems
            //    if nothing has yet;
            //  * a stub's file is not: `json`, `set`, `monitor` and the
            //    other default-gem stands-in are served from the same
            //    directory, and booting rubygems (~8 MB, ~90 ms) for
            //    `require "json"` would waste the deferral for most
            //    programs. A stub only activates through a rubygems the
            //    program already loaded — and not while that rubygems is
            //    still booting: its own `require "monitor"` (a default gem
            //    served from the stub dir) lands here after `module Gem`
            //    has defined the constant, and activating it would build
            //    the index at every boot for no benefit (default gems
            //    don't populate `loaded_specs`). The `gosu` stub publishes
            //    its own spec into `loaded_specs` regardless
            //    (`native_shim.rb`).
            //
            // The remaining gates matter for performance: the first
            // activation forces rubygems to build its stub index over every
            // installed gemspec (~100ms here), so we keep that cost off
            // every program that doesn't actually reach for a host gem.
            //  * `startup_flag` skips requires issued while startup.rb runs.
            //  * the resolved-path gate skips the vendored stdlib (e.g.
            //    `require 'rbconfig'` resolves under `~/.monoruby/lib`),
            //    so a program that only touches the stdlib never pays the
            //    index-build cost.
            //  * the top-level-feature gate (no `/` in the requested name)
            //    fires only for a gem's entry require (`require 'gosu'`),
            //    not its sub-files (`require 'ffi/struct'`). The entry
            //    require already activates the whole gem, so activating
            //    again per sub-file is redundant — and ruinous: each
            //    `try_activate` for an unresolved sub-path drags rubygems'
            //    full stub scan (`find_unloaded_by_path` → `have_file?` →
            //    `contains_requirable_file?`) into the hot require path,
            //    deopt-storming through gem load (e.g. ffi's ~180 sub-file
            //    requires). Gems pulled in only by sub-path keep an empty
            //    `loaded_specs` entry — the same as before this hook, and
            //    not needed by the gosu/`full_gem_path` case this serves.
            // `require_relative` (`is_relative`) and absolute requires are
            // skipped too: their feature is a path, not a gem name.
            // Best-effort — any raised error (the rubygems boot included)
            // is swallowed so a successful require never fails over this
            // bookkeeping.
            if !is_relative
                && CODEGEN.with(|codegen| codegen.borrow().startup_flag)
                && file_name.to_str().is_some_and(|s| !s.contains('/'))
            {
                let gem_id = IdentId::get_id("Gem");
                let gem = if canonicalized_path
                    .to_str()
                    .is_some_and(|s| s.contains("/gems/"))
                {
                    // Done before the load (`activate_host_gem`).
                    None
                } else if canonicalized_path.starts_with(stub_dir())
                    && !globals.is_loading_here(&lib_dir().join("rubygems.rb"))
                {
                    globals.store.get_constant_noautoload(OBJECT_CLASS, gem_id)
                } else {
                    None
                };
                if let Some(gem) = gem {
                    let feature = Value::string_from_str(&file_name.to_string_lossy());
                    let _ = self.invoke_method_if_exists(
                        globals,
                        IdentId::get_id("try_activate"),
                        gem,
                        &[feature],
                        None,
                        None,
                    );
                }
            }
            Ok(true)
        }
    }

    /// After a library monoruby amends has loaded, load the amendment: a
    /// file under `<install root>/stub/` (source: `monoruby/stdlib/`) that
    /// reopens what the library just defined. The end of the loaded file's
    /// path says which files to look at, so a hook applies whichever host
    /// Ruby or gem the library came from — and works for a file reached
    /// through an `autoload` with an absolute path, which a same-named
    /// stub on `$LOAD_PATH` could not intercept. A program's own file can
    /// end the same way (`myapp/irb/ruby-lex.rb`), so the path alone does
    /// not make it the library's: the hook runs only when that file
    /// defined what the hook amends (#3190, [`Self::defined_by`]).
    pub(super) fn run_load_hooks(&mut self, globals: &mut Globals, path: &std::path::Path) -> Result<()> {
        /// (suffix of the loaded file's path, the class or module the
        /// library defines in it and the hook amends, stub feature to
        /// require next)
        const LOAD_HOOKS: &[(&str, &[&str], &str)] = &[
            // Git-sourced gems a host `bundle install` checked out under
            // the host's gem home (`monoruby_hooks/bundler_source_git.rb`).
            (
                "/bundler/source/git.rb",
                &["Bundler", "Source", "Git"],
                "monoruby_hooks/bundler_source_git.rb",
            ),
            // `Bundler.setup` ends `require`'s installed-gem fallback.
            (
                "/bundler/runtime.rb",
                &["Bundler", "Runtime"],
                "monoruby_hooks/bundler_runtime.rb",
            ),
            // `Bundler.setup` keeps the host's standard library out of
            // the children's `RUBYLIB`.
            (
                "/bundler/shared_helpers.rb",
                &["Bundler", "SharedHelpers"],
                "monoruby_hooks/bundler_shared_helpers.rb",
            ),
            // error_highlight's `RubyVM::AbstractSyntaxTree`
            // (`monoruby_hooks/error_highlight.rb`).
            (
                "/error_highlight/base.rb",
                &["ErrorHighlight", "Spotter"],
                "monoruby_hooks/error_highlight.rb",
            ),
            // The stand-ins for `DidYouMean::Correctable`'s methods go
            // when the module is defined, before did_you_mean.rb
            // prepends it (`monoruby_hooks/did_you_mean.rb`).
            (
                "/did_you_mean/core_ext/name_error.rb",
                &["DidYouMean", "Correctable"],
                "monoruby_hooks/did_you_mean.rb",
            ),
            // The debug gem's instruction sequences, which its debug.so
            // provides only on CRuby (`monoruby_hooks/debug_session.rb`).
            (
                "/debug/session.rb",
                &["DEBUGGER__", "Session"],
                "monoruby_hooks/debug_session.rb",
            ),
            // irb's `RubyVM::InstructionSequence`
            // (`monoruby_hooks/irb.rb`).
            (
                "/irb/ruby-lex.rb",
                &["IRB", "RubyLex"],
                "monoruby_hooks/irb.rb",
            ),
            // A gem's source variant goes before the one precompiled for
            // CRuby: in `gem install`
            // (`monoruby_hooks/rubygems_resolver.rb`), in Bundler's choice
            // among the variants a lockfile holds
            // (`monoruby_hooks/bundler_match_platform.rb`), and
            // `bundle install` counts a bundle that lacks it as
            // incomplete (`monoruby_hooks/bundler_definition.rb`).
            (
                "/rubygems/resolver.rb",
                &["Gem", "Resolver"],
                "monoruby_hooks/rubygems_resolver.rb",
            ),
            (
                "/bundler/match_platform.rb",
                &["Bundler", "MatchPlatform"],
                "monoruby_hooks/bundler_match_platform.rb",
            ),
            (
                "/bundler/definition.rb",
                &["Bundler", "Definition"],
                "monoruby_hooks/bundler_definition.rb",
            ),
        ];
        for (suffix, constant, feature) in LOAD_HOOKS {
            if path.to_str().is_some_and(|p| p.ends_with(suffix))
                && Self::defined_by(globals, constant, path)
            {
                let hook = stub_dir().join(feature);
                self.require(globals, &hook, false)?;
            }
        }
        // `RbConfig` is loaded by its first reference (an autoload
        // startup.rb registers) or by `require "rbconfig"`; what the
        // vendored snapshot says of the machine it was taken on is
        // rebased onto this installation then
        // (`monoruby_hooks/rbconfig_rebase.rb`). Only monoruby's own
        // rbconfig.rb: a gem's file of that name is not it.
        if path.file_name().is_some_and(|f| f == "rbconfig.rb") && path.starts_with(lib_dir()) {
            let hook = stub_dir().join("monoruby_hooks/rbconfig_rebase.rb");
            self.require(globals, &hook, false)?;
        }
        Ok(())
    }

    /// Did the file at *path* define the class or module *names* spell
    /// from the top level? It did when the constant was first assigned
    /// there, or, for a class another file of the library opened first,
    /// when one of its methods was written there. That the constant exists
    /// is not enough: a program may have defined an `IRB::RubyLex` of its
    /// own before it loads a file of its own that only ends like irb's.
    ///
    /// The constants are read as this thread sees them, so a class the
    /// autoload in flight on this thread still holds back counts, and no
    /// autoload is run to find out: one that has not run yet did not come
    /// from the file just loaded.
    fn defined_by(globals: &Globals, names: &[&str], path: &std::path::Path) -> bool {
        let store = &globals.store;
        let mut class_id = OBJECT_CLASS;
        let mut assigned_here = false;
        for name in names {
            let name = IdentId::get_id(name);
            let module = store
                .get_constant(class_id, name)
                .and_then(|state| state.value_here())
                .and_then(|value| value.is_class_or_module());
            let Some(module) = module else {
                return false;
            };
            assigned_here = store[class_id]
                .get_constant_location(name)
                .is_some_and(|location| location.source.path == path);
            class_id = module.id();
        }
        if assigned_here {
            return true;
        }
        let singleton = store
            .has_singleton(store[class_id].get_module().as_val())
            .map(|singleton| singleton.id());
        [Some(class_id), singleton]
            .into_iter()
            .flatten()
            .flat_map(|class_id| store[class_id].own_method_table())
            .filter_map(|(_, entry)| entry.func_id())
            .any(|func_id| {
                // An attribute method has no iseq: the `attr_*` call that
                // defined it stands in.
                let source = match store.reflection_iseq(func_id) {
                    Some(iseq) => Some(&store[iseq].sourceinfo),
                    None => store[func_id].def_site().map(|(source, _)| source),
                };
                source.is_some_and(|source| source.path == path)
            })
    }

    /// The library monoruby built from the sources of the host gem
    /// whose CRuby-built extension is at `path`
    /// (`stub/monoruby_hooks/host_extension.rb`, which builds it once per
    /// gem version into monoruby's gem home and puts that directory on
    /// `$LOAD_PATH`). None when `path` belongs to no installed gem with
    /// an `extconf.rb`, when the build failed (the hook warns), under
    /// `--disable-gems` until the program requires rubygems itself, or
    /// while startup.rb runs. Any error the hook raises is swallowed: the
    /// caller reports the original `LoadError`.
    pub(super) fn build_host_extension(
        &mut self,
        globals: &mut Globals,
        path: &std::path::Path,
    ) -> Option<std::path::PathBuf> {
        let hook = stub_dir().join("monoruby_hooks/host_extension.rb");
        // Under `--disable-gems` there is no `Gem` autoload, so `Gem` is
        // defined only once the program has done `require "rubygems"`
        // (as a script that uses host gems that way must): from then on
        // its gems' extensions are as reachable as without the flag.
        if (globals.no_gems
            && !globals
                .store
                .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Gem"))
                .is_some())
            || !CODEGEN.with(|codegen| codegen.borrow().startup_flag)
            || !hook.exists()
        {
            return None;
        }
        let temp_base = self.temp_len();
        let built = (|| {
            self.require(globals, &hook, false).ok()?;
            let gem = self
                .get_constant(globals, OBJECT_CLASS, IdentId::get_id("Gem"))
                .ok()
                .flatten()?;
            let module = self
                .get_constant(
                    globals,
                    gem.as_class_id(),
                    IdentId::get_id("MonorubyHostExtension"),
                )
                .ok()
                .flatten()?;
            let arg = Value::string_from_str(&path.to_string_lossy());
            self.temp_push(arg);
            let res = self
                .invoke_method_if_exists(
                    globals,
                    IdentId::get_id("build"),
                    module,
                    &[arg],
                    None,
                    None,
                )
                .ok()
                .flatten()?;
            let s = res.is_str()?.to_string();
            Some(crate::globals::lexically_normalize(std::path::Path::new(
                &s,
            )))
        })();
        self.temp_clear(temp_base);
        // A failed build keeps the original LoadError: drop whatever the
        // hook raised (nothing is pending after a successful one).
        self.discard_error();
        built
    }

    /// `Gem.try_activate(feature)` before a host gem's file
    /// (`/gems/` in its path) is run, for a gem's entry require (a bare
    /// feature name): what rubygems' `require` does ahead of the load,
    /// so the gem's spec is in `Gem.loaded_specs` and its dependency
    /// constraints bind the requires the file itself makes. A host gem's
    /// file is proof the program uses host gems, so this boots rubygems
    /// through the `Gem` autoload if nothing has yet. Best-effort: any
    /// error (a version conflict, the boot) is swallowed and the load
    /// goes ahead as it would have.
    pub(super) fn activate_host_gem(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        is_relative: bool,
        canonicalized_path: &std::path::Path,
    ) {
        if is_relative
            || globals.no_gems
            || !CODEGEN.with(|codegen| codegen.borrow().startup_flag)
            || !file_name.to_str().is_some_and(|s| !s.contains('/'))
            || !canonicalized_path
                .to_str()
                .is_some_and(|s| s.contains("/gems/"))
        {
            return;
        }
        let Some(gem) = self
            .get_constant(globals, OBJECT_CLASS, IdentId::get_id("Gem"))
            .ok()
            .flatten()
        else {
            return;
        };
        let feature = Value::string_from_str(&file_name.to_string_lossy());
        let _ = self.invoke_method_if_exists(
            globals,
            IdentId::get_id("try_activate"),
            gem,
            &[feature],
            None,
            None,
        );
    }

    /// `Gem.try_activate(feature)` for a `require` that found nothing:
    /// what rubygems' own `Kernel#require` does on a `LoadError`. True
    /// when a gem was activated (its require paths are now on
    /// `$LOAD_PATH`, so the lookup is worth repeating).
    ///
    /// Only for a feature *name* (not a relative or absolute path), only
    /// once startup is over, not under `--disable-gems`, and never
    /// re-entered: the rubygems boot this may trigger, and the
    /// activation itself, `require` files of their own, whose misses
    /// (`rubygems/defaults/ruby`, optional dependencies) must stay plain
    /// misses. Errors from rubygems are swallowed; the caller then
    /// reports the original `LoadError`.
    pub(super) fn activate_gem_for(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        is_relative: bool,
    ) -> bool {
        thread_local! {
            static ACTIVATING: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
        }
        if is_relative || globals.no_gems {
            return false;
        }
        let Some(name) = file_name.to_str() else {
            return false;
        };
        if name.starts_with('/')
            || name.starts_with("./")
            || name.starts_with("../")
            || name.starts_with('~')
            || !CODEGEN.with(|codegen| codegen.borrow().startup_flag)
        {
            return false;
        }
        if ACTIVATING.with(|f| f.replace(true)) {
            return false;
        }
        let activated = (|| {
            let gem = self
                .get_constant(globals, OBJECT_CLASS, IdentId::get_id("Gem"))
                .ok()
                .flatten()?;
            let feature = Value::string_from_str(name);
            self.invoke_method_if_exists(
                globals,
                IdentId::get_id("try_activate"),
                gem,
                &[feature],
                None,
                None,
            )
            .ok()
            .flatten()
            .map(|v| v.as_bool())
        })();
        ACTIVATING.with(|f| f.set(false));
        activated.unwrap_or(false)
    }

    ///
    /// Kernel#load — always (re-)executes the file, never checks loaded_features.
    ///
    /// With a wrap module the file runs inside it: constants and
    /// top-level `def`s land in the module instead of `Object`, and
    /// `self` is a copy of *main* extended with the module.
    ///
    pub fn load(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        wrap: Option<Module>,
    ) -> Result<()> {
        let feature_encoding = self.feature_encoding.take();
        let (file_body, path, as_given) = globals.find_for_load(self, file_name)?;
        // A name CRuby expanded takes the encoding `rb_file_expand_path`
        // gives one, for the path and the real path alike. A name it left
        // as it was written is the caller's String, in whatever encoding
        // that has, and the real path `rb_realpath_internal` makes of a
        // relative name is BINARY.
        let encodings = feature_encoding.map(|enc| {
            if as_given {
                (enc, crate::value::Encoding::Ascii8)
            } else {
                let enc = globals.expanded_path_encoding(enc);
                (enc, enc)
            }
        });
        self.load_impl(globals, file_body, &path, wrap, encodings)?;
        Ok(())
    }

    ///
    /// Run the file at *path*. *encodings* are those of its path String
    /// and of its real path (`Location#absolute_path`, `__dir__`); both
    /// UTF-8 when no feature String named the file.
    ///
    pub(super) fn load_impl(
        &mut self,
        globals: &mut Globals,
        file_body: Vec<u8>,
        path: &std::path::Path,
        wrap: Option<Module>,
        encodings: Option<(crate::value::Encoding, crate::value::Encoding)>,
    ) -> Result<()> {
        let _level = self.inc_require_level();

        #[cfg(feature = "dump-require")]
        eprintln!("{} > {:?}", "  ".repeat(_level), path);

        let saved_wrapper = std::mem::replace(&mut self.top_wrapper, wrap);
        let (path_encoding, realpath_encoding) =
            encodings.unwrap_or((crate::value::Encoding::UTF8, crate::value::Encoding::UTF8));
        crate::parser::set_loading_file(Some(crate::parser::LoadingFile {
            path: path.to_path_buf(),
            path_encoding,
            realpath_encoding,
        }));
        let res = self.exec_script_with_wrap(globals, file_body, path, wrap);
        crate::parser::set_loading_file(None);
        self.top_wrapper = saved_wrapper;

        #[cfg(feature = "dump-require")]
        eprintln!("{} < {:?}", "  ".repeat(_level), path);

        self.dec_require_level();

        res?;
        Ok(())
    }
}
