use super::*;

/// Visibility of a constant. Constants are public by default;
/// `Module#private_constant` makes them private. Visibility is stored
/// alongside the constant's value/autoload-path inside `ConstState`, so it
/// persists across an autoload-to-loaded transition.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum ConstVisibility {
    #[default]
    Public,
    Private,
}

impl ConstVisibility {
    pub(crate) fn is_private(self) -> bool {
        matches!(self, ConstVisibility::Private)
    }
}

/// State of a constant slot in a `ClassInfo`'s constant table.
///
/// `kind` distinguishes a fully loaded constant from a registered autoload,
/// and `visibility` records whether the constant is public or private. The
/// two are kept independent so that toggling visibility on an autoload entry
/// is preserved when the autoload is later triggered.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ConstState {
    pub kind: ConstStateKind,
    pub visibility: ConstVisibility,
    /// Set by `Module#deprecate_constant`. When true, every read of
    /// the constant emits a `warning: constant <Name> is deprecated`
    /// message via `Kernel#warn` (so it honours `Warning[:deprecated]`
    /// and any custom `Warning.warn` override).
    pub deprecated: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ConstStateKind {
    Loaded(Value),
    Autoload(AutoloadEntry),
    /// `TOPLEVEL_BINDING`, not built yet. The constant is *defined*
    /// (it lists in `Module#constants` and answers `const_defined?`)
    /// but holds no `Binding` until something reads it: building one
    /// eagerly would mean the main script has to run inside that
    /// binding's heap frame, and a heap ("captured") frame turns the
    /// loop JIT off for the whole top level — see
    /// `Executor::materialize_toplevel_binding`.
    LazyToplevelBinding,
}

/// Per-constant autoload registration plus its load-state. Mirrors
/// CRuby's `autoload_const` + `autoload_data`: the `feature` is the
/// path to require, and `state` tracks whether a load is in progress
/// or has been declared "done without defining the constant" so that
/// subsequent references don't keep retrying.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct AutoloadEntry {
    pub feature: std::path::PathBuf,
    /// The encoding of the feature String `autoload` was given.
    /// `autoload?` answers in it, and the `require` the autoload
    /// dispatches is handed a String in it, so the loaded file's path
    /// follows it as it does for a direct `require` (#2096).
    pub feature_encoding: crate::value::Encoding,
    pub state: AutoloadState,
    /// What the loading thread has assigned to the constant so far,
    /// held back from every other thread until the load finishes —
    /// CRuby keeps it in `autoload_data` for the same reason. Until
    /// publication the slot still *reads* as a registered autoload
    /// everywhere else, so a concurrent `autoload?` keeps answering
    /// the path and `const_source_location` the `autoload` line, while
    /// the loading thread already sees the real constant.
    pub value: Option<Value>,
    /// The location of that assignment, published with it. The
    /// `autoload` call site stays in `constant_locations` meanwhile,
    /// which is what the other threads go on reading.
    pub location: Option<ConstLoc>,
    /// Registered by the core for a constant that CRuby has from the
    /// start (`Module#__core_autoload` in `builtins/startup.rb`). That it
    /// is not loaded yet is monoruby's own business: to a program the
    /// constant is defined, so its `autoload` of the name does nothing
    /// and `autoload?` answers nil.
    pub core: bool,
    /// Every other spelling of `feature` that a loaded path may match:
    /// its `realpath`, and for an extension-less feature the `.rb` /
    /// `.so` forms and *their* `realpath`s.
    ///
    /// Resolved once, on the first question. It used to be resolved on
    /// every question, and the question is asked about every autoload
    /// entry in the program on every `require` — with Zeitwerk that is
    /// tens of thousands of entries per file loaded. Each `realpath` is
    /// a `readlink` per path component, and none of it shows up in an
    /// instruction profile because the cost is the kernel's: booting a
    /// Rails app issued 11.2M `readlink` calls, 73% of its system time.
    /// CRuby resolves an autoload's feature once, when it is registered.
    canon: std::cell::OnceCell<Vec<std::path::PathBuf>>,
}

/// Load state for an autoload-registered constant.
///
/// `Idle` is the initial state right after `Module#autoload`. The next
/// triggering reference flips to `Loading` for the duration of the
/// `require`, recording which thread is running it. For that thread
/// the flag is a recursion guard — a re-reference must not re-enter
/// `require` — and for every other thread it is a lock: a triggering
/// read waits for the loader instead of starting a second load, and a
/// non-triggering one (`defined?`, `autoload?`, …) goes on seeing the
/// registered autoload. After the require returns successfully but the
/// constant is *still* registered as autoload (i.e. the file did not
/// define it), the entry is removed entirely so that subsequent
/// references raise `NameError` rather than retrying. If `require`
/// itself raises (e.g. `LoadError`), the state is reverted to `Idle`
/// so a future reference may try again.
///
/// `Consumed` is the post-`require` state used when a *direct* `require`
/// of the autoload's file completed without defining the constant.
/// CRuby keeps the entry's name visible in `Module#constants(false)`
/// but reports `const_defined?` as false and `autoload?` as nil.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AutoloadState {
    Idle,
    /// A load is in flight, run by the thread whose object id is
    /// `owner` (`scheduler::current_thread_id`).
    Loading {
        owner: u64,
    },
    Consumed,
}

impl AutoloadState {
    pub(crate) fn loading_owner(self) -> Option<u64> {
        match self {
            AutoloadState::Loading { owner } => Some(owner),
            AutoloadState::Idle | AutoloadState::Consumed => None,
        }
    }
}

impl AutoloadEntry {
    pub(crate) fn new(
        feature: std::path::PathBuf,
        feature_encoding: crate::value::Encoding,
    ) -> Self {
        Self {
            feature,
            feature_encoding,
            state: AutoloadState::Idle,
            value: None,
            location: None,
            core: false,
            canon: std::cell::OnceCell::new(),
        }
    }

    /// The alternate spellings of `feature` — see the field. Computed on
    /// first use and kept.
    fn alternate_paths(&self) -> &[std::path::PathBuf] {
        self.canon.get_or_init(|| {
            let mut out = Vec::new();
            let mut push = |p: std::path::PathBuf| {
                if !out.contains(&p) {
                    out.push(p);
                }
            };
            if let Ok(canon) = self.feature.canonicalize() {
                push(canon);
            }
            if self.feature.extension().is_none() {
                for ext in ["rb", "so"] {
                    let mut with_ext = self.feature.clone();
                    with_ext.set_extension(ext);
                    if let Ok(canon) = with_ext.canonicalize() {
                        push(canon);
                    }
                    push(with_ext);
                }
            }
            out
        })
    }

    /// The feature as the String `autoload` was given.
    pub(crate) fn feature_value(&self) -> Value {
        use std::os::unix::ffi::OsStrExt;
        Value::string_from_source_bytes(self.feature.as_os_str().as_bytes(), self.feature_encoding)
    }

    /// The thread running this entry's load, if one is in flight.
    pub(crate) fn loading_owner(&self) -> Option<u64> {
        self.state.loading_owner()
    }

    /// Is the calling thread the one running this entry's load?
    /// Everything about an in-flight autoload is per-thread, so this
    /// is the question every reader of the slot has to ask.
    pub(crate) fn loading_here(&self) -> bool {
        self.loading_owner()
            .is_some_and(|owner| owner == crate::scheduler::current_thread_id())
    }
}

impl ConstState {
    pub(crate) fn loaded(value: Value) -> Self {
        Self {
            kind: ConstStateKind::Loaded(value),
            visibility: ConstVisibility::Public,
            deprecated: false,
        }
    }

    pub(crate) fn autoload(path: std::path::PathBuf, encoding: crate::value::Encoding) -> Self {
        Self {
            kind: ConstStateKind::Autoload(AutoloadEntry::new(path, encoding)),
            visibility: ConstVisibility::Public,
            deprecated: false,
        }
    }

    pub(crate) fn lazy_toplevel_binding() -> Self {
        Self {
            kind: ConstStateKind::LazyToplevelBinding,
            visibility: ConstVisibility::Public,
            deprecated: false,
        }
    }

    pub(crate) fn loaded_value(&self) -> Option<Value> {
        match self.kind {
            ConstStateKind::Loaded(v) => Some(v),
            ConstStateKind::Autoload(_) | ConstStateKind::LazyToplevelBinding => None,
        }
    }

    /// The value as the calling thread sees it, without running an
    /// autoload: also the one an autoload in flight on this thread has
    /// assigned and still holds back from the others.
    pub(crate) fn value_here(&self) -> Option<Value> {
        match &self.kind {
            ConstStateKind::Loaded(v) => Some(*v),
            ConstStateKind::Autoload(entry) if entry.loading_here() => entry.value,
            ConstStateKind::Autoload(_) | ConstStateKind::LazyToplevelBinding => None,
        }
    }

    pub(crate) fn is_autoload(&self) -> bool {
        matches!(self.kind, ConstStateKind::Autoload(_))
    }

    /// Is this a constant for `autoload` to leave alone? One that has its
    /// value, or that a program must take for one (`AutoloadEntry::core`),
    /// unless the core's file turned out not to define it.
    pub(crate) fn is_defined_for_autoload(&self) -> bool {
        match &self.kind {
            ConstStateKind::Loaded(_) | ConstStateKind::LazyToplevelBinding => true,
            ConstStateKind::Autoload(entry) => entry.core && entry.state != AutoloadState::Consumed,
        }
    }

    pub(crate) fn autoload_entry(&self) -> Option<&AutoloadEntry> {
        match &self.kind {
            ConstStateKind::Autoload(entry) => Some(entry),
            ConstStateKind::Loaded(_) | ConstStateKind::LazyToplevelBinding => None,
        }
    }

    /// Every `Value` this slot keeps alive. Unlike
    /// [`loaded_value`](ConstState::loaded_value) this includes the one
    /// an in-flight autoload is holding back from other threads, which
    /// is reachable from nowhere else — the collector has to see it or
    /// the constant is freed out from under the loading thread.
    pub(crate) fn marked_value(&self) -> Option<Value> {
        match &self.kind {
            ConstStateKind::Loaded(v) => Some(*v),
            ConstStateKind::Autoload(entry) => entry.value,
            ConstStateKind::LazyToplevelBinding => None,
        }
    }

    pub(crate) fn is_private(&self) -> bool {
        self.visibility.is_private()
    }

    pub(crate) fn set_private(&mut self) {
        self.visibility = ConstVisibility::Private;
    }

    pub(crate) fn set_public(&mut self) {
        self.visibility = ConstVisibility::Public;
    }

    pub(crate) fn is_deprecated(&self) -> bool {
        self.deprecated
    }

    pub(crate) fn set_deprecated(&mut self) {
        self.deprecated = true;
    }
}

/// Walk up the singleton chain until we hit a non-singleton or until
/// the attached object stops being a class/module. Used by class-var
/// access so that `class C; class << self; @@x = …; end; end` lands
/// on `C`'s class-var table rather than the singleton's, matching
/// CRuby's `rb_cvar_set` /`rb_cvar_get`.
fn singleton_attached_class(classes: &ClassInfoTable, mut class_id: ClassId) -> ClassId {
    loop {
        let module = classes.get_module(class_id);
        match module.is_singleton() {
            Some(attached) => match attached.is_class_or_module() {
                Some(m) => class_id = m.id(),
                None => return class_id,
            },
            None => return class_id,
        }
    }
}

/// Whether `Module#constants` lists *name*: the C API can set a constant
/// of a name that is none in Ruby (`rb_const_set`), which only the C API
/// sees.
fn is_listed(name: IdentId) -> bool {
    name.with_ident_name(|n, enc| {
        crate::builtins::is_const_name_bytes(
            n.as_bytes(),
            enc.unwrap_or(crate::value::Encoding::UTF8),
        )
    })
}

impl ClassInfoTable {
    ///
    /// Register `name` as a not-yet-built `TOPLEVEL_BINDING`
    /// ([`ConstStateKind::LazyToplevelBinding`]). Overwrites nothing:
    /// this runs once, during `Executor::init`.
    ///
    pub(crate) fn set_constant_lazy_toplevel_binding(&mut self, class_id: ClassId, name: IdentId) {
        self[class_id]
            .constants
            .insert(name, ConstState::lazy_toplevel_binding());
    }

    pub(crate) fn set_constant_autoload(
        &mut self,
        class_id: ClassId,
        name: IdentId,
        feature: std::path::PathBuf,
        encoding: crate::value::Encoding,
    ) {
        // Whether this registers a feature the index does not have for
        // the constant yet.
        let indexed = match self[class_id].constants.get_mut(&name) {
            Some(state) => match &mut state.kind {
                // If the constant is already loaded, autoload is a no-op
                // (matches CRuby behavior).
                ConstStateKind::Loaded(_) => false,
                // Re-registering autoload updates the path; visibility is
                // preserved. CRuby leaves an in-progress load alone here
                // and only swaps the feature, so we mirror that by keeping
                // an in-flight `Loading` state but reviving a previously
                // `Consumed` slot back to `Idle` so the next reference
                // re-triggers the autoload (matching the "after the
                // autoload is triggered by require, a new autoload with
                // the same path is considered" spec).
                ConstStateKind::Autoload(entry) => {
                    let respelled = entry.feature != feature;
                    entry.feature = feature.clone();
                    entry.feature_encoding = encoding;
                    if let AutoloadState::Consumed = entry.state {
                        entry.state = AutoloadState::Idle;
                    }
                    respelled
                }
                // `autoload :TOPLEVEL_BINDING, path` — the name is
                // already defined (it just has not been built yet), so
                // registering an autoload over it is the no-op the
                // `Loaded` arm above performs.
                ConstStateKind::LazyToplevelBinding => false,
            },
            None => {
                self[class_id]
                    .constants
                    .insert(name, ConstState::autoload(feature.clone(), encoding));
                true
            }
        };
        if indexed {
            self.autoload_index
                .entry(autoload_index_key(&feature).to_vec())
                .or_default()
                .push((class_id, name));
        }
    }

    /// Finish an in-flight autoload: if the loading thread assigned the
    /// constant, make that assignment everyone's. Returns the published
    /// value, if any. A slot the load left untouched is unchanged — the
    /// caller decides whether that means "drop the entry" (the file
    /// never defined it) or "back to Idle" (the require raised).
    pub(crate) fn publish_autoload(&mut self, class_id: ClassId, name: IdentId) -> Option<Value> {
        let slot = self[class_id].constants.get_mut(&name)?;
        let ConstStateKind::Autoload(entry) = &mut slot.kind else {
            return None;
        };
        let value = entry.value.take()?;
        let location = entry.location.take();
        slot.kind = ConstStateKind::Loaded(value);
        if let Some(location) = location {
            self[class_id].record_constant_location(name, location);
        }
        self[class_id].mark_dirty();
        Some(value)
    }

    /// Throw away what a failed load assigned. CRuby rolls the autoload
    /// back wholesale when the require raises, so a retry starts from
    /// the registration again rather than from a half-loaded file's
    /// leftovers.
    pub(crate) fn discard_autoload_value(&mut self, class_id: ClassId, name: IdentId) {
        if let Some(slot) = self[class_id].constants.get_mut(&name)
            && let ConstStateKind::Autoload(entry) = &mut slot.kind
        {
            entry.value = None;
            entry.location = None;
        }
    }

    /// Mark an autoload as the core's own ([`AutoloadEntry::core`]).
    pub(crate) fn set_autoload_core(&mut self, class_id: ClassId, name: IdentId) {
        if let Some(slot) = self[class_id].constants.get_mut(&name)
            && let ConstStateKind::Autoload(entry) = &mut slot.kind
        {
            entry.core = true;
        }
    }

    /// Transition an Autoload entry's `state`. Used by the const-lookup
    /// path to mark a slot `Loading` for the duration of the `require`,
    /// and to revert it on `require` failure. No-op if the slot is gone
    /// or has been replaced by a Loaded value (e.g. the require defined
    /// the constant via `set_constant`).
    pub(crate) fn set_autoload_state(
        &mut self,
        class_id: ClassId,
        name: IdentId,
        state: AutoloadState,
    ) {
        if let Some(slot) = self[class_id].constants.get_mut(&name) {
            if let ConstStateKind::Autoload(entry) = &mut slot.kind {
                entry.state = state;
            }
        }
    }

    /// Walk every class's constant table looking for `Autoload` entries
    /// whose `feature` matches one of `paths`. Returns a list of
    /// `(ClassId, IdentId)` pairs identifying those entries. Used by
    /// `Executor::require` so that direct `require <file>` calls can
    /// flip every matching autoload slot to `Loading` for the duration
    /// of the load and clean them up afterwards (matching CRuby's
    /// behaviour: a same-file direct require "consumes" the autoload).
    ///
    /// The autoload entries whose feature names one of `paths`, and —
    /// second — those registered under a bare feature (`"socket"`,
    /// `"net/http"`) that `path` ends in, which only a `$LOAD_PATH`
    /// search can settle (`Executor::require` does it).
    ///
    pub(crate) fn find_autoload_entries_for_paths(
        &self,
        paths: &[std::path::PathBuf],
    ) -> (
        Vec<(ClassId, IdentId)>,
        Vec<(ClassId, IdentId, std::path::PathBuf)>,
    ) {
        let mut result = Vec::new();
        let mut bare = Vec::new();
        for idx in 1..self.classinfo_len() {
            let class_id = ClassId::new(idx as u32);
            for (name, state) in self[class_id].constants.iter() {
                if let ConstStateKind::Autoload(entry) = &state.kind {
                    if Self::autoload_feature_matches_path(entry, paths) {
                        result.push((class_id, *name));
                    } else if Self::bare_feature_may_name(&entry.feature, paths) {
                        bare.push((class_id, *name, entry.feature.clone()));
                    }
                }
            }
        }
        (result, bare)
    }

    /// [`Self::find_autoload_entries_for_paths`] for the load an autoload
    /// of *feature* set off, which ran the file at *path*: the entries
    /// registered to that file under **another spelling** than *feature*
    /// (and not being loaded already), which is all such a load consumes
    /// — see `Executor::require`.
    ///
    /// Every autoload read comes through here, so this looks the file's
    /// name up in the index rather than walking every constant table.
    /// The index is keyed by the name as written, so an entry that names
    /// the file through a symbolic link of another name is not found and
    /// stays as it was.
    pub(crate) fn find_respelled_autoload_entries(
        &self,
        path: &std::path::PathBuf,
        feature: &std::path::Path,
    ) -> (
        Vec<(ClassId, IdentId)>,
        Vec<(ClassId, IdentId, std::path::PathBuf)>,
    ) {
        let mut result = Vec::new();
        let mut bare: Vec<(ClassId, IdentId, std::path::PathBuf)> = Vec::new();
        let Some(candidates) = self.autoload_index.get(autoload_index_key(path)) else {
            return (result, bare);
        };
        let paths = std::slice::from_ref(path);
        for &(class_id, name) in candidates {
            let Some(entry) = self
                .get_constant(class_id, name)
                .and_then(|state| state.autoload_entry())
            else {
                continue;
            };
            if entry.feature == feature || entry.state.loading_owner().is_some() {
                continue;
            }
            // A constant registered more than once is listed as often.
            if result.contains(&(class_id, name))
                || bare.iter().any(|&(c, n, _)| (c, n) == (class_id, name))
            {
                continue;
            }
            if Self::autoload_feature_matches_path(entry, paths) {
                result.push((class_id, name));
            } else if Self::bare_feature_may_name(&entry.feature, paths) {
                bare.push((class_id, name, entry.feature.clone()));
            }
        }
        (result, bare)
    }

    /// Whether `feature` is a bare one (searched on `$LOAD_PATH`) that
    /// one of `paths` ends in, with or without its extension.
    fn bare_feature_may_name(feature: &std::path::Path, paths: &[std::path::PathBuf]) -> bool {
        use std::os::unix::ffi::OsStrExt;
        let bytes = feature.as_os_str().as_bytes();
        if bytes.is_empty()
            || bytes[0] == b'/'
            || bytes[0] == b'~'
            || bytes.starts_with(b"./")
            || bytes.starts_with(b"../")
        {
            return false;
        }
        let Some(name) = feature.file_name() else {
            return false;
        };
        let bare_name = feature.extension().is_none();
        paths.iter().any(|p| {
            // The last component first: it rules out nearly every entry.
            let last_matches = if p.file_name() == Some(name) {
                true
            } else {
                bare_name && p.file_stem() == Some(name)
            };
            last_matches
                && match (p.parent(), feature.parent()) {
                    (Some(dir), Some(fdir)) => dir.ends_with(fdir),
                    _ => false,
                }
        })
    }

    fn autoload_feature_matches_path(entry: &AutoloadEntry, paths: &[std::path::PathBuf]) -> bool {
        // Direct match: feature == path. Purely lexical, so it stays out
        // of the memo and runs first.
        if paths.iter().any(|p| p == &entry.feature) {
            return true;
        }
        // Then the resolved / extension-carrying spellings, which cost a
        // `realpath` the first time this entry is asked and nothing
        // afterwards.
        entry
            .alternate_paths()
            .iter()
            .any(|alt| paths.iter().any(|p| p == alt))
    }

    ///
    /// Get a value of a constant with *name* in the class of *class_id*.
    ///
    /// If not found, return None.
    ///
    pub(crate) fn get_constant(&self, class_id: ClassId, name: IdentId) -> Option<&ConstState> {
        self[class_id].constants.get(&name)
    }

    ///
    /// Get a value of a constant with *name* in the class of *class_id*.
    ///
    /// If not found, return None.
    ///
    pub(crate) fn get_constant_noautoload(
        &self,
        class_id: ClassId,
        name: IdentId,
    ) -> Option<Value> {
        match &self.get_constant(class_id, name)?.kind {
            ConstStateKind::Loaded(v) => Some(*v),
            // Caller asked for a no-autoload lookup; pending-autoload
            // entries don't have a value to hand out without triggering
            // the load, so behave as "not yet defined". A lazy
            // `TOPLEVEL_BINDING` is the same deal: building it is a
            // side effect (it promotes the main script's frame), so a
            // non-triggering read reports "no value yet".
            ConstStateKind::Autoload(_) | ConstStateKind::LazyToplevelBinding => None,
        }
    }

    ///
    /// Get constant names in the class of *class_id*. Skips
    /// private constants (those marked via `Module#private_constant`)
    /// since CRuby's `Module#constants` reports public-only.
    pub fn get_constant_names(&self, class_id: ClassId) -> Vec<IdentId> {
        self[class_id]
            .constants
            .iter()
            .filter_map(|(name, state)| {
                if state.is_private() || !is_listed(*name) {
                    None
                } else {
                    Some(*name)
                }
            })
            .collect()
    }

    ///
    /// Get constant names in the class of *class_id* and its
    /// superclasses and included Modules except Object class and its
    /// superclasses. Duplicates (the same constant name reachable
    /// through multiple ancestors via `include`) are reported once,
    /// matching CRuby — `Module#constants` keeps the closer-ancestor
    /// occurrence and discards farther duplicates. Private constants
    /// (from `Module#private_constant`) are also excluded.
    pub fn get_constant_names_inherit(&self, mut class: Module) -> Vec<IdentId> {
        let mut names = Vec::new();
        let mut seen = HashSet::default();
        loop {
            for (name, state) in self[class.id()].constants.iter() {
                if state.is_private() || !is_listed(*name) {
                    continue;
                }
                if seen.insert(*name) {
                    names.push(*name);
                }
            }
            match class.superclass() {
                Some(superclass) => {
                    if superclass.id() == OBJECT_CLASS {
                        break;
                    }
                    class = superclass;
                }
                None => break,
            }
        }
        names
    }

    pub(in crate::globals) fn set_constant(
        &mut self,
        class_id: ClassId,
        name: IdentId,
        val: Value,
    ) {
        self.const_name_changed(name);
        // Preserve the previous visibility / deprecation flags if we're
        // overwriting an existing entry, so that `M::X = 1;
        // private_constant :X; M::X = 2` keeps :X private (and likewise
        // for `deprecate_constant`). New entries default to public and
        // non-deprecated via `ConstState::loaded`.
        let (prev_visibility, prev_deprecated) = self[class_id]
            .constants
            .get(&name)
            .map(|s| (Some(s.visibility), s.deprecated))
            .unwrap_or((None, false));
        let mut new_state = ConstState::loaded(val);
        if let Some(vis) = prev_visibility {
            new_state.visibility = vis;
        }
        new_state.deprecated = prev_deprecated;
        // The "already initialized constant" warning for user-level
        // redefinitions is emitted by the upstream call sites
        // (`Executor::set_constant` for literal assignments,
        // `Module#const_set` for the reflective form, `Struct.new`'s
        // class-binding) so that the message goes through Ruby's
        // `$stderr.write` and uses the proper qualified path. We
        // intentionally do *not* re-emit here.
        // While *this* thread's autoload of `name` is in flight the
        // assignment is the loading thread's alone: it goes into the
        // entry rather than over the slot, so every other thread keeps
        // seeing the registered autoload until the load finishes (and
        // waits for it, rather than reading a half-built value).
        // CRuby's `rb_const_set` routes the same case into
        // `autoload_data`.
        let stashed = match self[class_id].constants.get_mut(&name).map(|s| &mut s.kind) {
            Some(ConstStateKind::Autoload(entry)) if entry.loading_here() => {
                entry.value = Some(val);
                true
            }
            _ => false,
        };
        if !stashed {
            let _prev = self[class_id].constants.insert(name, new_state);
        }
        // A freshly stored constant is a young `Value` until it has survived
        // enough collections to be promoted; until then a minor GC must scan
        // this class. See `ClassInfo::dirty`.
        self[class_id].mark_dirty();
        // Auto-naming runs either way: an anonymous class assigned
        // inside an autoloaded file is named there and then, exactly as
        // it would be outside one — only *which thread can read the
        // constant* is deferred, not the class's identity.
        // Auto-naming: only for *non-singleton* anonymous classes/modules.
        // CRuby never names a singleton class from constant assignment
        // (`class << o; CONST = self; end` ⇒ `o.singleton_class.name == nil`).
        // Without this guard `CONST = self` set inside `class << o`
        // would store `target.parent = target` (the singleton class is
        // both the constant's owner and value), turning the parent
        // chain into a self-loop and hanging `get_parents`
        // (`#to_s`/`#inspect`/error formatting → OOM).
        if let Some(klass) = val.is_class_or_module()
            && klass.is_singleton().is_none()
        {
            // The new owner is "permanent" iff its parent's chain is
            // already reachable from a top-level constant. `Object`
            // counts as permanent at the root.
            let parent_permanent =
                class_id == OBJECT_CLASS || self[class_id].is_name_permanent();
            let target = klass.id();
            let target_was_anon = self[target].get_name().is_none();
            let target_was_non_permanent = !self[target].is_name_permanent();
            if target_was_anon {
                // First-time naming: install the leaf name and parent.
                self[target].set_parent(class_id);
                // Store the leaf name only; `get_parents` walks the
                // parent chain at lookup time and joins the segments.
                // Anonymous ancestors are rendered using their inspect
                // form during the walk (see `get_parents`).
                self[target].set_name_ident(name);
                self[target].set_name_permanent(parent_permanent);
            } else if target_was_non_permanent && parent_permanent {
                // Promotion: an existing non-permanent name (anonymous
                // parent or `set_temporary_name`) gets replaced when
                // the module is bound under a permanent parent.
                // Discard any explicit-temporary marker so future
                // `Module#name` calls render the parent chain. Mirrors
                // CRuby's `rb_set_class_path` re-binding behaviour.
                self[target].set_parent(class_id);
                self[target].set_name_ident(name);
                self[target].set_name_permanent(true);
            } else if self[target].is_name_explicit_temporary()
                && self[target].parent_id().is_none()
                && class_id != target
            {
                // The temporary name stays, but the module is nested here
                // from now on: a permanent name of this one reaches it
                // (`propagate_permanent_name`).
                self[target].set_parent(class_id);
            }
            // When the target's permanence flipped, walk its descendants
            // and promote any of *their* non-permanent names too —
            // `module m::N; end; M = m` must promote both `m` and `m::N`.
            // A target that was permanent already had its descendants
            // promoted when it became so (the walk covers the whole class
            // table, so every class definition paying it was costly).
            if target_was_non_permanent && self[target].is_name_permanent() {
                self.propagate_permanent_name(target);
            }
        }
    }

    /// Walk the (parent, child) graph rooted at `root` and promote any
    /// descendant whose own name was non-permanent up to permanent,
    /// clearing the `name_explicit_temporary` flag in the process. The
    /// descendants' leaf names are kept as-is — only the rendered
    /// fully-qualified path changes (recomputed lazily via
    /// `get_parents`).
    fn propagate_permanent_name(&mut self, root: ClassId) {
        // Collect descendants iteratively. Walking the full class
        // table is acceptable because re-binding is rare; this avoids
        // maintaining a child-list per `ClassInfo`.
        let mut stack = vec![root];
        let mut seen = std::collections::HashSet::from([root]);
        let mut to_promote: Vec<(ClassId, ClassId)> = Vec::new();
        while let Some(parent) = stack.pop() {
            // The class table is `ClassId`-indexed, so `table[idx]`
            // corresponds to `ClassId(idx)`; index 0 is unused
            // (`ClassId` is `NonZeroU32`).
            for idx in 1..self.classinfo_len() {
                let id = ClassId::new(idx as u32);
                // Modules can nest in a cycle (`m::N::Back = m`); each
                // is visited once.
                if !seen.insert(id) {
                    continue;
                }
                if self[id].parent_id() != Some(parent) {
                    seen.remove(&id);
                    continue;
                }
                if (self[id].get_name().is_none() || self[id].is_name_explicit_temporary())
                    && self.find_constant_binding(parent, id).is_none()
                {
                    // No name, or one of its own, and no constant of the
                    // parent to name it by: nothing to promote.
                    continue;
                }
                if !self[id].is_name_permanent() {
                    to_promote.push((id, parent));
                }
                stack.push(id);
            }
        }
        for (id, parent) in to_promote {
            // If `set_temporary_name` had overridden or erased the leaf,
            // find the original constant-bound leaf name on the parent
            // and restore it. Otherwise keep the existing leaf — it's
            // already the constant-bound one.
            if (self[id].get_name().is_none() || self[id].is_name_explicit_temporary())
                && let Some(original) = self.find_constant_binding(parent, id)
            {
                self[id].set_name_ident(original);
            }
            self[id].set_name_permanent(true);
            // Drop the explicit-temporary flag too, otherwise
            // `get_class_name` would still short-circuit to the bare
            // leaf and skip the parent-chain rendering.
            self[id].clear_explicit_temporary();
            self[id].invalidate_cached_name_value();
        }
        // Also invalidate the root's cached name Value: it may have
        // been previously rendered as anonymous.
        self[root].invalidate_cached_name_value();
    }

    /// `root` has been given a temporary name, or had its name erased:
    /// every module without a permanent name that is reached through
    /// constants from `root` takes the name of its constant again, below
    /// that of `root`, in place of a temporary name of its own (CRuby's
    /// `set_sub_temporary_name`).
    pub(crate) fn rename_nested_modules(&mut self, root: ClassId) {
        let mut stack = vec![root];
        let mut seen = std::collections::HashSet::from([root]);
        while let Some(parent) = stack.pop() {
            // Of several constants of one module, the one it is named by
            // already comes first.
            let mut nested: Vec<(bool, IdentId, ClassId)> = self[parent]
                .constants
                .iter()
                .filter_map(|(name, state)| {
                    let ConstStateKind::Loaded(v) = state.kind else {
                        return None;
                    };
                    let module = v.is_class_or_module()?;
                    let id = module.id();
                    let info = &self[id];
                    // (A singleton class is never named by a constant,
                    // see `set_constant`.)
                    if info.is_name_permanent() || module.is_singleton().is_some() {
                        return None;
                    }
                    let current = info.parent_id() == Some(parent)
                        && info.get_name() == Some(name.to_string().as_str());
                    Some((!current, *name, id))
                })
                .collect();
            nested.sort_by_key(|(other, name, _)| (*other, name.get()));
            for (_, name, id) in nested {
                if !seen.insert(id) {
                    continue;
                }
                self[id].set_parent(parent);
                self[id].set_name_ident(name);
                self[id].set_name_permanent(false);
                stack.push(id);
            }
        }
    }

    /// Drop the cached frozen-`String` returned by `Module#name` for
    /// every descendant of `root` whose lexical chain runs through
    /// `root`. Used when the qualified rendering may change without
    /// the descendant's own leaf having been rewritten — e.g. after
    /// `set_temporary_name` on `root`.
    pub(crate) fn invalidate_descendant_name_caches(&mut self, root: ClassId) {
        let mut stack = vec![root];
        let mut seen = std::collections::HashSet::from([root]);
        while let Some(parent) = stack.pop() {
            for idx in 1..self.classinfo_len() {
                let id = ClassId::new(idx as u32);
                if self[id].parent_id() != Some(parent) || !seen.insert(id) {
                    continue;
                }
                self[id].invalidate_cached_name_value();
                stack.push(id);
            }
        }
        self[root].invalidate_cached_name_value();
    }

    /// Walk `parent`'s constant table looking for an entry whose
    /// loaded value is the class/module `child`. Returns the binding
    /// `IdentId` if found, used by `propagate_permanent_name` to
    /// restore the constant-bound leaf name when a temporary is
    /// overridden.
    fn find_constant_binding(&self, parent: ClassId, child: ClassId) -> Option<IdentId> {
        for (name, state) in self[parent].constants.iter() {
            if let ConstStateKind::Loaded(v) = state.kind
                && let Some(m) = v.is_class_or_module()
                && m.id() == child
            {
                return Some(*name);
            }
        }
        None
    }
}

impl Globals {
    pub fn set_constant_by_str(&mut self, class_id: ClassId, name: &str, val: Value) {
        let name = IdentId::get_id(name);
        self.set_constant(class_id, name, val);
    }

    pub(crate) fn set_class_variable(&mut self, class_id: ClassId, name: IdentId, val: Value) {
        // Class variable assignments in a singleton class scope
        // (`class << self; @@x = …; end`) target the attached object's
        // class — when the attached is a Class/Module, the cvar lands
        // on it directly. CRuby's `rb_cvar_set` calls
        // `rb_singleton_class_attached`-aware logic; we replicate by
        // walking until the target is non-singleton (or the attached
        // is no longer a class/module).
        let target = singleton_attached_class(&self.store.classes, class_id);
        self.store.classes[target].set_cvar(name, val);
    }

    /// The class variable `name` in `class_id`'s own table, with no walk.
    pub(crate) fn own_class_variable(&self, class_id: ClassId, name: IdentId) -> Option<Value> {
        self.store.classes.get_cvar(class_id, name)
    }

    pub(crate) fn get_class_variable(
        &self,
        parent: Module,
        name: IdentId,
    ) -> Result<(Module, Value)> {
        let start_id = singleton_attached_class(&self.store.classes, parent.id());
        let start = self.store.classes[start_id].get_module();
        let mut module = start;
        let mut res: Option<(Module, Value)> = None;
        loop {
            if let Some(v) = self.store.classes[module.id()].get_cvar(name) {
                match res {
                    Some((under, _)) => {
                        if under.id() != module.id() {
                            return Err(MonorubyErr::runtimeerr(format!(
                                "class variable {name} of {} is overtaken by {}",
                                under.id().get_name(&self.store),
                                module.id().get_name(&self.store),
                            )));
                        }
                    }
                    None => {
                        res = Some((module, v));
                    }
                }
            };
            match module.superclass() {
                Some(superclass) => module = superclass,
                None => break,
            }
        }
        match res {
            Some(res) => Ok(res),
            None => Err(MonorubyErr::uninitialized_cvar(
                name,
                self.store.nameerr_class_name(parent.id()),
                parent.as_val(),
            )),
        }
    }

    ///
    /// Search a class variable with *name* in the class of *module* and its superclasses.
    ///
    /// If found, return the value and the module which the class variable belongs to.
    /// If not found, return None.
    ///
    pub(crate) fn search_class_variables_superclass(
        &self,
        mut module: Module,
        name: IdentId,
    ) -> Option<(Module, Value)> {
        loop {
            match self.store.classes[module.id()].get_cvar(name) {
                Some(v) => return Some((module, v)),
                None => match module.superclass() {
                    Some(superclass) => module = superclass,
                    None => break,
                },
            };
        }
        None
    }
}

impl Globals {}

/// The key of `Store::autoload_index` for *path*: its last component up
/// to the first `.`, which an autoload's feature (`"v"`, `"v.rb"`,
/// `"/dir/v.rb"`) and the file a `require` of it runs (`/dir/v.rb`,
/// `/dir/v.so`) have in common.
pub(crate) fn autoload_index_key(path: &std::path::Path) -> &[u8] {
    use std::os::unix::ffi::OsStrExt;
    let name = path.file_name().map_or(&[][..], |name| name.as_bytes());
    // A leading dot is part of the name (`.hidden.rb`).
    let start = usize::from(name.starts_with(b"."));
    match name[start..].iter().position(|&b| b == b'.') {
        Some(i) => &name[..start + i],
        None => name,
    }
}
