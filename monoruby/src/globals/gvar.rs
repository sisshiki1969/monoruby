//! Global variable table.
//!
//! All global variables (including special variables like `$~`, `$&`, `$1`,
//! `$LOAD_PATH`, `$stdin`, etc.) live in a single table keyed by [`IdentId`].
//!
//! Each entry in the table is one of:
//!
//! - [`GvarEntry::Simple`] — a plain storage cell holding a [`Value`].
//! - [`GvarEntry::Hooked`] — an entry whose reads and writes are delegated to
//!   a Rust getter / setter pair. This is analogous to CRuby's
//!   `rb_define_virtual_variable` / `rb_define_hooked_variable` /
//!   `rb_define_readonly_variable`.
//!
//! The table uses a two-level structure: a `HashMap<IdentId, GvarId>` index
//! plus a `Vec<GvarEntry>` store so that entries can be referenced by a stable
//! numeric id (which the access sites cache). An entry is a *variable* and the
//! index says which names it has: `alias $new $old` gives `$new` the entry of
//! `$old`, and from then on neither name is more the variable's than the other
//! (CRuby's `rb_global_entry` / `rb_global_variable`).

use super::*;

/// Opaque identifier for an entry in the [`GvarTable`].
#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub struct GvarId(u32);

impl GvarId {
    fn from_index(idx: usize) -> Self {
        Self(idx as u32)
    }

    fn index(self) -> usize {
        self.0 as usize
    }
}

/// Getter function for a hooked global variable.
///
/// `name` is the [`IdentId`] that was looked up, which lets a single getter
/// service several related names (e.g. a single function reading `$1`..`$9`).
///
/// Returning `None` signals that the variable does not currently exist:
/// reads of the variable evaluate to `nil`, and `defined? $foo` evaluates to
/// `nil`. Returning `Some(value)` signals that the variable exists, even if
/// `value` itself happens to be `nil` — this is the case for `$~` when no
/// match has occurred, which CRuby still reports as defined.
pub type GvarGetter =
    fn(vm: &mut Executor, globals: &mut Globals, name: IdentId) -> Option<Value>;

/// Setter function for a hooked global variable. Returning `Err` raises.
pub type GvarSetter =
    fn(vm: &mut Executor, globals: &mut Globals, name: IdentId, val: Value) -> Result<()>;

/// A global variable hooked by a dynamically loaded extension through
/// `MrApi::gvar_hook` (CRuby's `rb_define_hooked_variable` family): reads
/// and writes go to C functions with the `data` given at registration.
/// The entry holds no `Value` of its own; whatever the hooks keep alive
/// is registered with the collector by the extension.
#[derive(Clone, Copy)]
pub struct NativeGvar {
    pub data: *mut std::ffi::c_void,
    /// `None` reads as nil.
    pub getter: Option<monoruby_ext_sys::MrGvarGetFn>,
    /// `None` makes the variable read-only.
    pub setter: Option<monoruby_ext_sys::MrGvarSetFn>,
}

// SAFETY: the hooks run only from the interpreter's own global-variable
// access, under the GVL like every other extension call; the table never
// dereferences `data` itself.
unsafe impl Send for NativeGvar {}
unsafe impl Sync for NativeGvar {}

/// A single entry in the global variable table.
pub enum GvarEntry {
    /// Plain global variable — value is stored in place.
    Simple(Value),
    /// Virtual / hooked global variable serviced by Rust callbacks.
    Hooked {
        getter: GvarGetter,
        setter: Option<GvarSetter>,
    },
    /// Hooked by a native extension's C functions.
    Native(NativeGvar),
}

/// The globals that are read on every line of IO or every `String#split`
/// — `$/`, `$\`, `$,`, `$;` and `$.`.
///
/// They live here as plain fields rather than as [`GvarTable`] entries so
/// the interpreter can read them with a struct field access. Going through
/// the table meant interning the name (`IdentId::get_id`, a lock on the
/// global identifier table plus a string hash) and then a second hash to
/// find the entry — per `IO#gets`, per `IO#print`, per `String#chomp`.
///
/// Ruby still sees ordinary global variables: each is registered as a
/// [`GvarEntry::Hooked`] whose getter and setter read and write the field
/// below, so assignment, `defined?`, aliases (`$-0`, `$RS`, `$OFS`, …) and
/// `trace_var` all behave exactly as before. Rust code uses the typed
/// accessors on [`Globals`] instead (`Globals::rs()`, `set_rs()`, …).
///
/// The fields are GC roots: [`Self::mark`] is called from `Globals::mark`,
/// since `GvarTable::mark_values` only visits `Simple` entries.
pub struct SpecialGvars {
    /// `$/` — input record separator. `nil` means "slurp".
    rs: Value,
    /// CRuby's `rb_default_rs`: the frozen `"\n"` that `$/` starts as, and
    /// that an assignment of any String equal to it stores again.
    default_rs: Value,
    /// `$\` — output record separator, appended by `IO#print`.
    ors: Value,
    /// `$,` — output field separator for `IO#print` and `Array#join`.
    ofs: Value,
    /// `$;` — default separator for `String#split`.
    fs: Value,
    /// `$.` — line number of the last line read.
    lineno: Value,
}

impl Default for SpecialGvars {
    fn default() -> Self {
        // `$/` starts as a frozen US-ASCII "\n" (CRuby's `rb_default_rs`);
        // the rest start nil / 0.
        let mut rs = Value::string_usascii_from_str("\n");
        rs.set_frozen();
        Self {
            rs,
            default_rs: rs,
            ors: Value::nil(),
            ofs: Value::nil(),
            fs: Value::nil(),
            lineno: Value::integer(0),
        }
    }
}

impl SpecialGvars {
    pub(crate) fn mark<F: FnMut(Value)>(&self, mut f: F) {
        f(self.rs);
        f(self.default_rs);
        f(self.ors);
        f(self.ofs);
        f(self.fs);
        f(self.lineno);
    }
}

impl Globals {
    /// `$/` — input record separator.
    pub(crate) fn rs(&self) -> Value {
        self.special_gvars.rs
    }

    /// `$/` as raw bytes, or `None` when it is `nil` (read everything).
    ///
    /// This is the shape every caller wants: `IO#gets`, `IO#each_line`,
    /// `String#chomp`, `String#lines`, `Kernel#gets`. Assignment rejects
    /// anything but a String or nil (`write_special_check`), so there is
    /// no third case to handle.
    pub(crate) fn rs_bytes(&self) -> Option<Vec<u8>> {
        let v = self.special_gvars.rs;
        Some(v.is_rstring()?.as_bytes().to_vec())
    }

    pub(crate) fn set_rs(&mut self, val: Value) {
        self.special_gvars.rs = val;
    }

    /// The default record separator object (`rb_default_rs`).
    pub(crate) fn default_rs(&self) -> Value {
        self.special_gvars.default_rs
    }

    /// `$\` — output record separator.
    pub(crate) fn ors(&self) -> Value {
        self.special_gvars.ors
    }

    pub(crate) fn set_ors(&mut self, val: Value) {
        self.special_gvars.ors = val;
    }

    /// `$,` — output field separator.
    pub(crate) fn ofs(&self) -> Value {
        self.special_gvars.ofs
    }

    pub(crate) fn set_ofs(&mut self, val: Value) {
        self.special_gvars.ofs = val;
    }

    /// `$;` — default `String#split` separator.
    pub(crate) fn fs(&self) -> Value {
        self.special_gvars.fs
    }

    pub(crate) fn set_fs(&mut self, val: Value) {
        self.special_gvars.fs = val;
    }

    /// `$.` — line number of the last line read.
    pub(crate) fn lineno(&self) -> Value {
        self.special_gvars.lineno
    }

    pub(crate) fn set_lineno(&mut self, val: Value) {
        self.special_gvars.lineno = val;
    }
}

/// The `Kernel#trace_var` hooks of one variable.
#[derive(Default)]
struct GvarTrace {
    /// The commands (Procs or Strings) in the order they were given. They
    /// run newest first, as CRuby prepends each registration.
    cmds: Vec<Value>,
    /// The hooks are running (`block_trace`): an assignment they make to
    /// the variable runs none, and its names cannot be aliased away.
    running: bool,
}

/// Table of all global variables.
#[derive(Default)]
pub struct GvarTable {
    /// Name → entry id.
    index: HashMap<IdentId, GvarId>,
    /// Entries. Position is stable: entries are never reordered or removed.
    entries: Vec<GvarEntry>,
    /// Beside each entry, the special global it was made for (`$,`,
    /// `$VERBOSE`, … — [`IdentId::is_special_gvar`]): the check an
    /// assignment runs belongs to the variable, so a write through an
    /// alias (`$OFS`, `$-F`) finds it here, after resolution.
    special: Vec<Option<IdentId>>,
    /// The entry of `$=`, whose reads and writes warn.
    ignorecase: Option<GvarId>,
    /// The `trace_var` hooks, of the variables that have any.
    traces: HashMap<GvarId, GvarTrace>,
    /// Moves whenever a name starts to stand for another entry (an
    /// alias). A `LoadGvar` / `StoreGvar` site caches the entry its name
    /// resolved to, tagged with this ([`GvarTable::cached_entry`]).
    epoch: u32,
}

/// Resolve a numbered back-reference name (`$1`, `$10`, `$4294967296`, …)
/// against the current match. `$1`..`$9` are pre-registered as hooks, so
/// this is reached for `$10` and above (and as the shared logic behind the
/// low ones). Returns `None` when `name` isn't a `$<digits>` form or the
/// index is out of range / too large to be a real capture (CRuby then
/// reads it as `nil`).
fn numbered_backref(vm: &mut Executor, name: IdentId) -> Option<Value> {
    let s = name.get_name();
    let rest = s.strip_prefix('$')?;
    // Must be a non-empty run of ASCII digits — punctuation specials
    // (`$&`, `$~`, …) and named globals are handled elsewhere.
    if rest.is_empty() || !rest.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    // An index too large for a capture slot is always `nil` (CRuby warns
    // at parse time and yields nil). `parse` overflowing `i64` counts as
    // such a too-big index.
    let n = rest.parse::<i64>().ok()?;
    vm.get_special_matches(n)
}

impl GvarTable {
    pub fn new() -> Self {
        Self::default()
    }

    /// Look up the entry id for `name`, allocating a fresh
    /// [`GvarEntry::Simple(nil)`] entry on first reference.
    fn entry_id(&mut self, name: IdentId) -> GvarId {
        if let Some(&id) = self.index.get(&name) {
            return id;
        }
        self.push_entry(name, GvarEntry::Simple(Value::nil()))
    }

    fn push_entry(&mut self, name: IdentId, entry: GvarEntry) -> GvarId {
        let id = GvarId::from_index(self.entries.len());
        self.entries.push(entry);
        self.special.push(name.is_special_gvar().then_some(name));
        self.index.insert(name, id);
        id
    }

    /// The entry a `LoadGvar` / `StoreGvar` site's cache word names, if
    /// the word was filled since the last change of resolution.
    ///
    /// The word is the instruction's second word: `epoch << 32 | id + 1`,
    /// so the zero it starts as is never a hit.
    #[inline]
    fn cached_entry(&self, cache: u64) -> Option<GvarId> {
        let id = cache as u32;
        if id != 0 && (cache >> 32) as u32 == self.epoch {
            Some(GvarId(id - 1))
        } else {
            None
        }
    }

    fn cache_word(&self, id: GvarId) -> u64 {
        ((self.epoch as u64) << 32) | (id.0 as u64 + 1)
    }

    fn bump_epoch(&mut self) {
        self.epoch = self.epoch.wrapping_add(1);
    }

    /// Read `name`. Returns `nil` when the name is undefined.
    ///
    /// This takes `&mut Executor` and `&mut Globals` because hooked variables
    /// may need to mutate runtime state (e.g. `$~` writes).
    pub fn get(vm: &mut Executor, globals: &mut Globals, name: IdentId) -> Value {
        Self::get_at(vm, globals, name, None)
    }

    /// [`Self::get`], given the `LoadGvar` instruction that reads, when
    /// there is one: the "not initialized" warning names its line.
    fn get_at(
        vm: &mut Executor,
        globals: &mut Globals,
        name: IdentId,
        site: Option<BytecodePtr>,
    ) -> Value {
        if let Some(&id) = globals.gvars.index.get(&name)
            && globals.gvars.ignorecase == Some(id)
        {
            // Here, not in the getter, which `defined?` runs too. A read
            // cannot raise what an override of `Warning.warn` does.
            let _ = warn_deprecated(vm, globals, site, "variable $= is no longer effective");
        }
        match Self::lookup(vm, globals, name) {
            Some(v) => v,
            None => {
                // Reading a never-assigned ordinary global warns in
                // verbose mode. Restricted to plain identifier names:
                // punctuation/dash specials read as nil silently, and
                // the interpreter's own entries (`/end_block_N`, …:
                // names without the `$`) and hooked entries whose getter
                // reported "not present" (`$1` with no match) must not
                // warn either.
                if globals.gvars.is_undefined(name) {
                    let n = name.get_name();
                    if n.starts_with('$')
                        && n[1..].starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
                        && n != "$FILENAME"
                        && verbose_mode(globals)
                    {
                        // `rb_gvar_undef_getter`'s `rb_warning`: at the
                        // reading line, through `Warning.warn` (#2160).
                        let prefix = site_location(vm, globals, site)
                            .map_or(String::new(), |loc| format!("{loc}: "));
                        vm.write_warning(
                            globals,
                            format!("{prefix}warning: global variable '{n}' not initialized\n"),
                        );
                    }
                }
                Value::nil()
            }
        }
    }

    /// [`Self::get`] for a `LoadGvar` site, through the site's cache word
    /// (`cache`, the instruction's second word): a plain global is one
    /// tag compare and a load, with no hashing of the name.
    pub fn get_cached(
        vm: &mut Executor,
        globals: &mut Globals,
        name: IdentId,
        cache: &mut u64,
    ) -> Value {
        let gvars = &globals.gvars;
        let id = match gvars.cached_entry(*cache) {
            Some(id) => id,
            None => match gvars.index.get(&name) {
                Some(&id) => {
                    *cache = gvars.cache_word(id);
                    id
                }
                None => return Self::get_at(vm, globals, name, Self::cache_site(cache)),
            },
        };
        match gvars.entries[id.index()] {
            GvarEntry::Simple(v) => v,
            _ => Self::get_at(vm, globals, name, Self::cache_site(cache)),
        }
    }

    /// The `LoadGvar` / `StoreGvar` instruction whose cache word is
    /// `cache`: it starts one word before.
    fn cache_site(cache: &mut u64) -> Option<BytecodePtr> {
        // SAFETY: `cache` is the second word of a `LoadGvar` or a
        // `StoreGvar`.
        unsafe { BytecodePtr::from_raw((cache as *mut u64).sub(1) as *mut Bytecode) }
    }

    /// Internal lookup that propagates the hook getter's "exists or not"
    /// signal. `Some(v)` means the variable currently exists with value `v`
    /// (which may itself be `nil`, e.g. `$~` after no match); `None` means
    /// the variable does not exist.
    fn lookup(vm: &mut Executor, globals: &mut Globals, name: IdentId) -> Option<Value> {
        let id = match globals.gvars.index.get(&name).copied() {
            Some(id) => id,
            // `$10`, `$11`, … — numbered capture references beyond the
            // pre-registered `$1`..`$9`. They can be arbitrarily large, so
            // they aren't pre-registered; resolve them against the current
            // match here (mirroring the `$1`..`$9` hook's getter).
            None => return numbered_backref(vm, name),
        };
        match &globals.gvars.entries[id.index()] {
            GvarEntry::Simple(v) => Some(*v),
            GvarEntry::Hooked { getter, .. } => {
                let getter = *getter;
                getter(vm, globals, name)
            }
            GvarEntry::Native(hook) => {
                let hook = *hook;
                Some(crate::ext::gvar_native_get(vm, globals, name, hook))
            }
        }
    }

    /// Runtime `defined?($name)` check.
    ///
    /// Returns `true` when the variable currently exists. For `Simple`
    /// entries that just means "registered". For `Hooked` entries we call
    /// the getter and treat `Some(_)` as defined and `None` as undefined —
    /// hooks for variables CRuby considers always-present (e.g. `$~`,
    /// `$LOAD_PATH`, `$LOADED_FEATURES`) return `Some` even when their
    /// underlying value is nil, while hooks for derived match variables
    /// (`$&`, `$'`, `` $` ``, `$1`..`$N`) return `None` until `$~` is set,
    /// mirroring CRuby's BACK_REF / NTH_REF semantics. A `Native` entry is
    /// defined by being registered, without its getter running (what
    /// CRuby answers for a hooked variable).
    pub fn defined_runtime(
        vm: &mut Executor,
        globals: &mut Globals,
        name: IdentId,
    ) -> bool {
        if let Some(id) = globals.gvars.index.get(&name)
            && matches!(globals.gvars.entries[id.index()], GvarEntry::Native(_))
        {
            return true;
        }
        Self::lookup(vm, globals, name).is_some()
    }

    /// Write `val` into `name`.
    ///
    /// Returns `Err` if the target is a read-only hooked variable or the
    /// setter itself raises.
    pub fn set(
        vm: &mut Executor,
        globals: &mut Globals,
        name: IdentId,
        val: Value,
    ) -> Result<()> {
        // Intern the entry first so we can assign to plain globals without
        // going through the hook path.
        let id = globals.gvars.entry_id(name);
        Self::store(vm, globals, name, id, val, None)
    }

    /// [`Self::set`] for a `StoreGvar` site, through the site's cache word
    /// (see [`Self::get_cached`]).
    pub fn set_cached(
        vm: &mut Executor,
        globals: &mut Globals,
        name: IdentId,
        val: Value,
        cache: &mut u64,
    ) -> Result<()> {
        let id = match globals.gvars.cached_entry(*cache) {
            Some(id) => id,
            None => {
                let id = globals.gvars.entry_id(name);
                *cache = globals.gvars.cache_word(id);
                id
            }
        };
        Self::store(vm, globals, name, id, val, Self::cache_site(cache))
    }

    /// Store `val` into the entry `id` of `name`, then run the
    /// `trace_var` hooks. `site` is the `StoreGvar` that assigns, when
    /// there is one: a deprecation warning names its line.
    fn store(
        vm: &mut Executor,
        globals: &mut Globals,
        name: IdentId,
        id: GvarId,
        val: Value,
        site: Option<BytecodePtr>,
    ) -> Result<()> {
        // The check can run Ruby code (a deprecation warning). Should
        // that alias the name, the assignment still goes to the variable
        // it began with, as CRuby's does.
        let val = match globals.gvars.special[id.index()] {
            None => val,
            Some(special) => write_special_check(vm, globals, name, special, val, site)?,
        };
        if globals.gvars.ignorecase == Some(id) {
            warn_deprecated(
                vm,
                globals,
                site,
                "variable $= is no longer effective; ignored",
            )?;
        }
        match &mut globals.gvars.entries[id.index()] {
            GvarEntry::Simple(slot) => {
                *slot = val;
            }
            GvarEntry::Hooked { setter, .. } => match *setter {
                Some(setter) => setter(vm, globals, name, val)?,
                None => {
                    return Err(MonorubyErr::nameerr(format!(
                        "{name} is a read-only variable"
                    )));
                }
            },
            GvarEntry::Native(hook) => {
                let hook = *hook;
                crate::ext::gvar_native_set(vm, globals, name, hook, val)?;
            }
        }
        // The hooks are the variable's, whichever of its names it was
        // assigned by.
        if !globals.gvars.traces.is_empty()
            && let Some(trace) = globals.gvars.traces.get_mut(&id)
            && !trace.running
        {
            trace.running = true;
            let cmds = trace.cmds.clone();
            let res = Self::run_traces(vm, globals, cmds, val);
            if let Some(trace) = globals.gvars.traces.get_mut(&id) {
                trace.running = false;
                if trace.cmds.is_empty() {
                    globals.gvars.traces.remove(&id);
                }
            }
            res?;
        }
        Ok(())
    }

    /// Run the `Kernel#trace_var` hooks `cmds` for an assignment of `val`,
    /// newest first: a Proc command is called with the assigned value, a
    /// String command is eval'ed — via the `__gvar_trace_eval` Ruby shim,
    /// NOT the eval builtin directly: `eval` reads its caller's bytecode
    /// pc, which this runtime helper doesn't have.
    fn run_traces(
        vm: &mut Executor,
        globals: &mut Globals,
        cmds: Vec<Value>,
        val: Value,
    ) -> Result<()> {
        let call = IdentId::get_id("call");
        let eval_shim = IdentId::get_id("__gvar_trace_eval");
        vm.with_temp_scope(|vm| {
            // A hook can take any of them off while they run.
            for cmd in &cmds {
                vm.temp_push(*cmd);
            }
            for cmd in cmds.into_iter().rev() {
                if cmd.is_str().is_some() {
                    let main = globals.main_object;
                    vm.invoke_method_inner(globals, eval_shim, main, &[cmd], None, None)?;
                } else {
                    vm.invoke_method_inner(globals, call, cmd, &[val], None, None)?;
                }
            }
            Ok(())
        })
    }

    /// `Kernel#trace_var`: hook `cmd` on the variable `name` stands for,
    /// which exists from now on, whatever its name (#2159).
    pub(crate) fn add_trace(&mut self, name: IdentId, cmd: Value) {
        self.declare(name);
        let id = self.index[&name];
        self.traces.entry(id).or_default().cmds.push(cmd);
    }

    /// `Kernel#untrace_var`: take `cmd`, or every hook, off the variable
    /// `name` stands for. Answers what was removed, newest first.
    pub(crate) fn remove_trace(&mut self, name: IdentId, cmd: Option<Value>) -> Vec<Value> {
        let Some(&id) = self.index.get(&name) else {
            return vec![];
        };
        let Some(trace) = self.traces.get_mut(&id) else {
            return vec![];
        };
        let removed = match cmd {
            None => trace.cmds.drain(..).rev().collect(),
            Some(cmd) => match trace.cmds.iter().rposition(|c| c.id() == cmd.id()) {
                Some(pos) => vec![trace.cmds.remove(pos)],
                None => vec![],
            },
        };
        if trace.cmds.is_empty() && !trace.running {
            self.traces.remove(&id);
        }
        removed
    }

    /// Every registered global-variable name (Simple or
    /// Hooked), for `Kernel#global_variables`.
    ///
    /// Not the interpreter's own entries — the `$!` save
    /// (`ERRINFO_INTERNAL_GVAR`), the per-site state of `END { }` and
    /// `/.../o` — which are named with a leading `/` so that
    /// nothing a program can write reaches them. A name without a `$` that
    /// `trace_var` declared is listed (#2159).
    pub(crate) fn names(&self) -> Vec<IdentId> {
        self.index
            .keys()
            .copied()
            .filter(|name| !name.get_name().starts_with('/'))
            .collect()
    }

    /// `rb_global_entry`: give `name` an entry unless it has one. Until
    /// its first assignment the variable is undefined, as CRuby's with
    /// `rb_gvar_undef_getter`: `defined?` answers nil and a read warns.
    pub(crate) fn declare(&mut self, name: IdentId) {
        if self.index.contains_key(&name) {
            return;
        }
        self.push_entry(
            name,
            GvarEntry::Hooked {
                getter: undef_getter,
                setter: Some(undef_setter),
            },
        );
    }

    /// Whether `name` has no entry, or one [`Self::declare`] made and
    /// nothing assigned yet.
    fn is_undefined(&self, name: IdentId) -> bool {
        match self.index.get(&name) {
            None => true,
            Some(&id) => matches!(
                self.entries[id.index()],
                GvarEntry::Hooked { getter, .. } if std::ptr::fn_addr_eq(getter, undef_getter as GvarGetter)
            ),
        }
    }

    /// Whether `name` has an entry of the table, as `untrace_var` asks.
    pub(crate) fn is_declared(&self, name: IdentId) -> bool {
        self.index.contains_key(&name)
    }

    /// Returns `true` if `name` has any entry — Simple or Hooked.
    /// Used by the gvar unit tests as a cheap "is the name registered"
    /// probe; runtime `defined?` evaluation goes through
    /// [`GvarTable::defined_runtime`] instead so it can also call hook
    /// getters when appropriate.
    #[cfg(test)]
    pub fn is_defined(&self, name: IdentId) -> bool {
        self.index.contains_key(&name)
    }

    /// Plain getter that only consults [`GvarEntry::Simple`] entries and
    /// ignores hooks. Returns `None` if `name` is unknown or is currently a
    /// hook rather than a simple value.
    ///
    /// This is the fast-path used at pre-known plain global variable names
    /// (e.g. `$0`, `$!`, `$*`) where no hook is ever involved.
    pub fn get_simple(&self, name: IdentId) -> Option<Value> {
        let id = self.index.get(&name).copied()?;
        if let GvarEntry::Simple(v) = self.entries[id.index()] {
            Some(v)
        } else {
            None
        }
    }

    /// Plain setter that stores into the [`GvarEntry::Simple`] entry of
    /// `name`, creating one if necessary. Hooks are bypassed — callers should
    /// use [`GvarTable::set`] instead when hook semantics are required.
    ///
    /// Panics if `name` resolves to a [`GvarEntry::Hooked`] entry: that
    /// combination means Rust-side code is trying to assign to a virtual
    /// variable without going through its setter, which is almost certainly
    /// a bug at the call site.
    pub fn set_simple(&mut self, name: IdentId, val: Value) {
        let id = self.entry_id(name);
        if self.is_undefined(name) {
            self.entries[id.index()] = GvarEntry::Simple(val);
            return;
        }
        match &mut self.entries[id.index()] {
            GvarEntry::Simple(slot) => *slot = val,
            GvarEntry::Hooked { .. } | GvarEntry::Native(_) => panic!(
                "set_simple called on hooked global variable {name}; \
                 use set_gvar through the hook API instead"
            ),
        }
    }

    /// Hook the variable `name` stands for. Replaces any previously registered
    /// hook, but if `name` already held a `Simple` value its contents
    /// are discarded.
    pub fn define_hook(
        &mut self,
        name: IdentId,
        getter: GvarGetter,
        setter: Option<GvarSetter>,
    ) {
        let id = self.entry_id(name);
        self.entries[id.index()] = GvarEntry::Hooked { getter, setter };
    }

    /// Install an extension's hooks for `name`, replacing whatever entry
    /// the name had, as [`Self::define_hook`] does.
    pub fn define_native_hook(&mut self, name: IdentId, hook: NativeGvar) {
        let id = self.entry_id(name);
        self.entries[id.index()] = GvarEntry::Native(hook);
    }

    /// `rb_alias_variable`: `new_name` stands for the variable of
    /// `old_name` from now on. The other names of the variable it stood for
    /// so far keep that one; without any, the variable is gone and its
    /// `trace_var` hooks with it.
    pub fn define_alias(&mut self, new_name: IdentId, old_name: IdentId) -> Result<()> {
        self.declare(old_name);
        let target = self.index[&old_name];
        let Some(&old) = self.index.get(&new_name) else {
            // Nothing has cached an entry for a name that had none.
            self.index.insert(new_name, target);
            return Ok(());
        };
        if old == target {
            return Ok(());
        }
        if self.traces.get(&old).is_some_and(|trace| trace.running) {
            return Err(MonorubyErr::runtimeerr("can't alias in tracer"));
        }
        self.index.insert(new_name, target);
        self.bump_epoch();
        if !self.index.values().any(|id| *id == old) {
            self.entries[old.index()] = GvarEntry::Simple(Value::nil());
            self.traces.remove(&old);
        }
        Ok(())
    }

    /// Iterate over the [`Value`]s stored directly in [`GvarEntry::Simple`]
    /// entries, and the `trace_var` hooks, so the GC can mark them. Hooked
    /// entries are not iterated here; their backing storage (e.g.
    /// [`Globals::load_path`]) is marked through its owner.
    pub fn mark_values<F: FnMut(Value)>(&self, mut f: F) {
        for entry in &self.entries {
            if let GvarEntry::Simple(v) = entry {
                f(*v);
            }
        }
        self.traces.values().flat_map(|t| &t.cmds).for_each(|v| f(*v));
    }
}

/// `$VERBOSE` is exactly `true` (nil = quiet, false = normal).
fn verbose_mode(globals: &mut Globals) -> bool {
    globals
        .get_gvar(IdentId::get_id("$VERBOSE"))
        .is_some_and(|v| v.as_bool())
}

/// Deprecation warning for the record/field separator globals (nil
/// assignments are fine).
fn warn_deprecated_separator(
    vm: &mut Executor,
    globals: &mut Globals,
    site: Option<BytecodePtr>,
    name: &str,
    val: Value,
) -> Result<()> {
    if val.is_nil() {
        return Ok(());
    }
    warn_deprecated(vm, globals, site, &format!("non-nil '{name}' is deprecated"))
}

/// Where a global variable is being accessed: at the line of `site`, the
/// `LoadGvar` / `StoreGvar` the running Ruby frame is at. A C extension's
/// `rb_gv_set` has no site and is attributed to the Ruby code that called
/// into the extension.
fn site_location(
    vm: &Executor,
    globals: &Globals,
    site: Option<BytecodePtr>,
) -> Option<String> {
    site.and_then(|pc| globals.store.location_of_pc(vm.cfp(), pc))
        .or_else(|| vm.nearest_caller_location(&globals.store))
}

/// A `:deprecated`-category warning about a global variable, prefixed
/// with [`site_location`]. An exception an override of `Warning.warn`
/// raises is the assignment's.
fn warn_deprecated(
    vm: &mut Executor,
    globals: &mut Globals,
    site: Option<BytecodePtr>,
    msg: &str,
) -> Result<()> {
    if !globals.warning_category_enabled(WarningCategory::Deprecated) {
        return Ok(());
    }
    let prefix =
        site_location(vm, globals, site).map_or(String::new(), |loc| format!("{loc}: "));
    vm.warn_deprecated(globals, &format!("{prefix}warning: {msg}"))
}

/// `$=` (the pre-1.9 case-insensitivity toggle) is a defunct special: it
/// reads as false and assignments are ignored, with a deprecation warning
/// on both ([`GvarTable::get_at`], [`GvarTable::store`]).
fn get_ignorecase(_: &mut Executor, _: &mut Globals, _: IdentId) -> Option<Value> {
    Some(Value::bool(false))
}

fn set_ignorecase(_: &mut Executor, _: &mut Globals, _: IdentId, _: Value) -> Result<()> {
    Ok(())
}

/// CRuby installs setter hooks on a number of special globals that
/// validate or coerce the assigned value, or reject the write outright.
/// monoruby keeps most of them as plain [`GvarEntry::Simple`] storage
/// because Rust-side writers update them through `set_simple` (which
/// must stay hook-free), so the Ruby-level assignment path applies the
/// equivalent checks here instead. Returns the (possibly coerced) value
/// to store.
///
/// `special` is the variable assigned; `name` is what the program wrote,
/// which may be an alias of it and is what the messages say, as CRuby's
/// do (`value of $OFS must be String`).
fn write_special_check(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    special: IdentId,
    val: Value,
    site: Option<BytecodePtr>,
) -> Result<Value> {
    /// `$/`-style setter (Ruby 4.0 semantics, `deprecated_rs_setter`):
    /// the value must be a String or nil. A String equal to the default
    /// separator stores the default separator itself. Any other one,
    /// unless it is already a frozen bare String (`String` itself, no
    /// instance variables), is replaced by a frozen plain-String copy
    /// (`rb_str_frozen_bare_string`).
    fn frozen_string_or_nil(globals: &Globals, name: &str, val: Value) -> Result<Value> {
        if val.is_nil() {
            return Ok(val);
        }
        let Some(s) = val.is_rstring_inner() else {
            return Err(MonorubyErr::typeerr(format!(
                "value of {name} must be String"
            )));
        };
        if s.as_bytes() == b"\n" && s.encoding().is_ascii_compatible() {
            return Ok(globals.default_rs());
        }
        if val.is_frozen() && val.class() == STRING_CLASS && globals.store.get_ivars(val).is_empty()
        {
            return Ok(val);
        }
        let mut v = Value::string_from_inner(s.clone());
        v.set_frozen();
        Ok(v)
    }

    // Only an assignment to a special global gets here, so the name can be
    // materialized; its display name comes from the preset table as a
    // &'static str unless it is a program's own alias.
    let n: std::borrow::Cow<'static, str> = if name.is_special_gvar() {
        name.special_gvar_name().into()
    } else {
        name.get_name().into()
    };
    let n = n.as_ref();
    match special {
        // Read-only variables backed by plain storage: `$?` is updated
        // from Rust via `set_simple` (which bypasses this check), the
        // others have no writer at all. `$!` is read-only in CRuby
        // too, but monoruby's rescue bookkeeping bytecode stores to it
        // through this path, so it cannot be listed.
        IdentId::GVAR_CHILD_STATUS | IdentId::GVAR_ARGF | IdentId::GVAR_FILENAME => Err(MonorubyErr::nameerr(format!(
            "{n} is a read-only variable"
        ))),
        // The input record separator: String or nil, stored as a
        // frozen plain-String copy.
        IdentId::GVAR_IRS | IdentId::GVAR_IRS_ALIAS => {
            // Type-check, then warn, then copy — in that order:
            // `__warn_deprecated` runs Ruby, and the fresh frozen copy
            // would live only in a Rust local across it (its cell was
            // collected under gc-stress, leaving `$/` dangling). `val`
            // itself is safe: it is rooted by the caller's frame.
            if !val.is_nil() && val.is_rstring_inner().is_none() {
                return Err(MonorubyErr::typeerr(format!("value of {n} must be String")));
            }
            warn_deprecated_separator(vm, globals, site, n, val)?;
            frozen_string_or_nil(globals, n, val)
        }
        // Output record / field separators: String or nil, stored
        // as-is (CRuby does not copy these), and before the warning:
        // when an override of `Warning.warn` raises, these two are
        // assigned all the same (`deprecated_str_setter`).
        IdentId::GVAR_ORS | IdentId::GVAR_OFS => {
            if val.is_nil() || val.is_rstring().is_some() {
                if special == IdentId::GVAR_OFS {
                    globals.set_ofs(val);
                } else {
                    globals.set_ors(val);
                }
                warn_deprecated_separator(vm, globals, site, n, val)?;
                Ok(val)
            } else {
                Err(MonorubyErr::typeerr(format!(
                    "value of {n} must be String"
                )))
            }
        }
        // The input field separator additionally accepts a Regexp.
        IdentId::GVAR_FS => {
            if val.is_nil() || val.is_rstring().is_some() || val.is_regex().is_some() {
                warn_deprecated_separator(vm, globals, site, n, val)?;
                Ok(val)
            } else {
                Err(MonorubyErr::typeerr(format!(
                    "value of {n} must be String or Regexp"
                )))
            }
        }
        // `$.` (last input line number) coerces via `#to_int`.
        IdentId::GVAR_LINENO => Ok(Value::integer(val.num2long(vm, globals)?)),
        // `$stdout` / `$stderr` accept any object with a `write`
        // method.
        IdentId::GVAR_STDOUT | IdentId::GVAR_STDOUT_ALIAS | IdentId::GVAR_STDERR => {
            if globals
                .store
                .check_method_for_class(val.class(), IdentId::get_id("write"))
                .is_some()
            {
                Ok(val)
            } else {
                Err(MonorubyErr::typeerr(format!(
                    "{n} must have write method, {} given",
                    val.get_real_class_name(&globals.store)
                ))
                .quoting(&globals.store, val))
            }
        }
        // `$VERBOSE` normalizes any truthy assignment to `true`
        // (nil and false are stored as-is).
        IdentId::GVAR_VERBOSE | IdentId::GVAR_VERBOSE_V | IdentId::GVAR_VERBOSE_W => Ok(if val.as_bool() {
            Value::bool(true)
        } else {
            val
        }),
        // `$0` requires a String — and actually renames the process
        // (CRuby's setproctitle), so `ps` shows the new title.
        IdentId::GVAR_PROGRAM_NAME0 | IdentId::GVAR_PROGRAM_NAME => {
            // `set_arg0`: `StringValue`, and what is kept is a frozen
            // copy (`rb_str_new_frozen`) — the program name is frozen
            // from the start, too.
            let name = val.coerce_to_rstring(vm, globals)?;
            let inner: &crate::value::RStringInner = &name;
            set_process_title(inner.as_bytes());
            // A frame at the root of its stack is shown at this name.
            globals
                .store
                .set_program_name(inner.as_bytes(), inner.encoding());
            let mut v = Value::string_from_inner(inner.clone());
            v.set_frozen();
            Ok(v)
        }
        _ => unreachable!("is_special_gvar admits only the GVAR_* block"),
    }
}

/// Overwrite the process's argv area so `ps -ocommand` shows *title* —
/// what CRuby's `$0 =` does via setproctitle. Linux-only: the argv
/// range comes from `/proc/self/stat`'s `arg_start`/`arg_end` fields
/// (48/49, Linux ≥ 3.5); a no-op elsewhere or when they are
/// unavailable. Also sets the comm name (`PR_SET_NAME`) so
/// `ps -ocomm` follows, like CRuby.
fn set_process_title(title: &[u8]) {
    #[cfg(target_os = "linux")]
    {
        let Ok(stat) = std::fs::read_to_string("/proc/self/stat") else {
            return;
        };
        // The comm field (2nd) may contain spaces/parens; fields are
        // reliable only after the LAST ')'.
        let Some(rest) = stat.rfind(')').map(|i| &stat[i + 2..]) else {
            return;
        };
        let fields: Vec<&str> = rest.split(' ').collect();
        // `rest` starts at field 3 (state), so arg_start/arg_end
        // (fields 48/49) sit at indices 45/46.
        let (Some(start), Some(end)) = (
            fields.get(45).and_then(|s| s.parse::<usize>().ok()),
            fields.get(46).and_then(|s| s.parse::<usize>().ok()),
        ) else {
            return;
        };
        if start == 0 || end <= start {
            return;
        }
        let len = end - start;
        let n = title.len().min(len - 1);
        // SAFETY: [arg_start, arg_end) is this process's own argv
        // area, mapped writable; we never write past `end`.
        unsafe {
            let p = start as *mut u8;
            std::ptr::copy_nonoverlapping(title.as_ptr(), p, n);
            std::ptr::write_bytes(p.add(n), 0, len - n);
        }
        // comm is capped at 15 bytes + NUL.
        let mut comm = [0u8; 16];
        let cn = title.len().min(15);
        comm[..cn].copy_from_slice(&title[..cn]);
        // SAFETY: PR_SET_NAME reads a NUL-terminated string of at most
        // 16 bytes from the pointer; `comm` satisfies that.
        unsafe {
            libc::prctl(libc::PR_SET_NAME, comm.as_ptr());
        }
    }
    #[cfg(not(target_os = "linux"))]
    {
        let _ = title;
    }
}

///
/// Register hook-based special variables at `Globals::new` time.
///
/// All `$~`, `$&`, `$'`, `$1`..`$9`, `$LOAD_PATH` / `$:`, `$LOADED_FEATURES`
/// / `$"` are installed here as [`GvarEntry::Hooked`] entries so they can be
/// freely `alias`ed and so no bytecode or runtime code needs to know their
/// names by hand.
///
pub fn init_builtin_gvars(globals: &mut Globals) {
    fn alias(globals: &mut Globals, new_name: IdentId, old_name: IdentId) {
        globals
            .alias_global_variable(new_name, old_name)
            .expect("no trace_var hook is running yet");
    }

    // --- Exception being handled (`$!`) ---------------------------------------

    // `$!` is per execution context in CRuby — each Fiber sees its own
    // errinfo — so it is backed by `Executor::errinfo` rather than the
    // process-global gvar table, and it is read-only from Ruby. The VM's
    // rescue-entry path writes the field directly; the bytecodegen
    // save/restore protocol (rescue-exit restore, `defined?` probes)
    // writes it through the internal `/errinfo` hook
    // (`ERRINFO_INTERNAL_GVAR`), a name outside the `$` namespace that no
    // program can reach.
    fn get_errinfo(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(vm.current_exception())
    }

    fn get_errinfo_internal(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(vm.errinfo())
    }

    fn set_errinfo_internal(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
        val: Value,
    ) -> Result<()> {
        vm.set_errinfo(val);
        Ok(())
    }

    // `$$` — the current process id, read-only.
    fn get_pid(_vm: &mut Executor, _globals: &mut Globals, _name: IdentId) -> Option<Value> {
        Some(Value::integer(std::process::id() as i64))
    }
    globals.define_hooked_variable(IdentId::get_id("$$"), get_pid, None);

    // `$?` — the last child status, kept per thread (CRuby: a fresh
    // thread sees nil until it reaps a child of its own). Always
    // defined, wrapping nil, like `$~`. Read-only from Ruby; Rust
    // writers go through `scheduler::set_last_status`.
    fn get_last_status(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(crate::scheduler::last_status(vm).unwrap_or_default())
    }
    globals.define_hooked_variable(IdentId::get_id("$?"), get_last_status, None);

    // `$*` — the program arguments, the very same array as `ARGV`.
    // Read-only, like CRuby: the array itself is mutable (`$*.shift`),
    // but the variable cannot be rebound to another object.
    fn get_argv(_vm: &mut Executor, globals: &mut Globals, _name: IdentId) -> Option<Value> {
        Some(globals.argv())
    }
    globals.define_hooked_variable(IdentId::get_id("$*"), get_argv, None);

    // `$<` — the ARGF object, read-only. The same binding `Kernel#gets`
    // uses; reassigning the `ARGF` constant does not redirect it.
    fn get_argf(_vm: &mut Executor, globals: &mut Globals, _name: IdentId) -> Option<Value> {
        crate::builtins::kernel::argf_object(globals)
    }
    globals.define_hooked_variable(IdentId::get_id("$<"), get_argf, None);

    // `$FILENAME` — the name of the file ARGF is currently reading
    // ("-" for stdin), read-only.
    fn get_filename(_vm: &mut Executor, globals: &mut Globals, _name: IdentId) -> Option<Value> {
        let argf = globals.argf?;
        Some(crate::builtins::argf::filename_of(argf))
    }
    globals.define_hooked_variable(IdentId::get_id("$FILENAME"), get_filename, None);

    globals.define_hooked_variable(IdentId::get_id("$!"), get_errinfo, None);
    globals.define_hooked_variable(
        IdentId::get_id(crate::globals::ERRINFO_INTERNAL_GVAR),
        get_errinfo_internal,
        Some(set_errinfo_internal),
    );

    // --- Regexp-related special variables -----------------------------------

    // $~ is always considered defined (CRuby parses it as a regular global
    // variable reference); the getter therefore always returns `Some`,
    // wrapping `nil` when no match has occurred yet.
    fn get_match_data(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(vm.get_last_matchdata())
    }

    fn set_match_data(
        vm: &mut Executor,
        globals: &mut Globals,
        _name: IdentId,
        val: Value,
    ) -> Result<()> {
        // CRuby only allows `$~ = nil | MatchData`: nil clears the
        // capture state, a MatchData replaces it (so the derived
        // globals `$&`, `$1`, ... immediately reflect it), anything
        // else is a TypeError.
        if val.is_nil() {
            vm.clear_capture_special_variables();
            Ok(())
        } else if val
            .try_rvalue()
            .is_some_and(|rv| rv.ty() == ObjTy::MATCHDATA)
        {
            vm.set_backref(val);
            Ok(())
        } else {
            Err(MonorubyErr::typeerr(format!(
                "wrong argument type {} (expected MatchData)",
                val.builtin_class_name(&globals.store)
            ))
            .quoting(&globals.store, val))
        }
    }

    // $&, $', $`, $1..$N are derived from $~ and CRuby parses them as
    // BACK_REF / NTH_REF nodes. Each getter returns `None` until $~ has
    // been populated by a successful match, so `defined?` mirrors CRuby
    // and reports nil in the unset state.
    fn get_last_match(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        vm.sp_last_match()
    }

    fn get_post_match(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        vm.sp_post_match()
    }

    fn get_pre_match(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        vm.sp_pre_match()
    }

    fn get_last_paren_match(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        vm.sp_last_paren_match()
    }

    /// `$1`, `$2`, ... — `name` is of the form `$n`. Strip the `$` and parse
    /// the decimal digits; any non-numeric suffix yields `None`.
    fn get_match_nth(
        vm: &mut Executor,
        _globals: &mut Globals,
        name: IdentId,
    ) -> Option<Value> {
        let s = name.get_name();
        let rest = s.strip_prefix('$')?;
        let n = rest.parse::<i64>().ok()?;
        vm.get_special_matches(n)
    }

    globals.define_hooked_variable(
        IdentId::get_id("$~"),
        get_match_data,
        Some(set_match_data),
    );
    globals.define_hooked_variable(IdentId::get_id("$&"), get_last_match, None);
    globals.define_hooked_variable(IdentId::get_id("$'"), get_post_match, None);
    globals.define_hooked_variable(IdentId::get_id("$`"), get_pre_match, None);
    // `$+` — the last non-empty captured group of the current match.
    globals.define_hooked_variable(IdentId::get_id("$+"), get_last_paren_match, None);

    // `$_` (last line read by `gets` / `readline`) is frame-local in
    // CRuby — it lives in `vm_svar.lastline` alongside `$~`. monoruby
    // stores it in slot `SVAR_LASTLINE` of the LEP's container, so it
    // routes through the same hooked-variable machinery rather than the
    // process-global gvar table.
    fn get_last_read_line(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(vm.get_last_read_line())
    }

    fn set_last_read_line(
        vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
        val: Value,
    ) -> Result<()> {
        vm.set_last_read_line(val);
        Ok(())
    }

    globals.define_hooked_variable(
        IdentId::get_id("$_"),
        get_last_read_line,
        Some(set_last_read_line),
    );

    // $1 through $9 are the common case; higher-numbered matches are also
    // allowed by name — they all share the same getter which parses the
    // numeric suffix out of `name`.
    for n in 1..=9 {
        globals.define_hooked_variable(
            IdentId::get_id(&format!("${}", n)),
            get_match_nth,
            None,
        );
    }

    // --- Library load path --------------------------------------------------

    fn get_load_path_hook(
        _vm: &mut Executor,
        globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(globals.get_load_path())
    }

    globals.define_hooked_variable(
        IdentId::get_id("$LOAD_PATH"),
        get_load_path_hook,
        None,
    );
    // `$:` and `$-I` are aliases of `$LOAD_PATH`.
    alias(globals, IdentId::get_id("$:"), IdentId::get_id("$LOAD_PATH"));
    alias(globals, IdentId::get_id("$-I"), IdentId::get_id("$LOAD_PATH"));

    // --- Loaded features ----------------------------------------------------

    fn get_loaded_features_hook(
        _vm: &mut Executor,
        globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(globals.get_loaded_features())
    }

    globals.define_hooked_variable(
        IdentId::get_id("$LOADED_FEATURES"),
        get_loaded_features_hook,
        None,
    );
    alias(
        globals,
        IdentId::get_id("$\""),
        IdentId::get_id("$LOADED_FEATURES"),
    );

    // --- Separators and line number -----------------------------------------

    // `$/`, `$\`, `$,`, `$;` and `$.` are read on every line of IO and
    // every `String#split`, so they live as plain fields on `Globals`
    // (see `SpecialGvars`) instead of table entries. Ruby still sees
    // ordinary assignable globals: these hooks read and write those
    // fields, so `defined?`, aliases and `trace_var` are unaffected.
    //
    // Each getter returns `Some` unconditionally — CRuby reports all
    // five as defined even before they are assigned.
    macro_rules! field_gvar {
        ($name:literal, $get:ident, $set:ident, $getter:ident, $setter:ident) => {
            fn $getter(_: &mut Executor, globals: &mut Globals, _: IdentId) -> Option<Value> {
                Some(globals.$get())
            }
            fn $setter(
                _: &mut Executor,
                globals: &mut Globals,
                _: IdentId,
                val: Value,
            ) -> Result<()> {
                globals.$set(val);
                Ok(())
            }
            globals.define_hooked_variable(
                IdentId::get_id($name),
                $getter,
                Some($setter),
            );
        };
    }

    field_gvar!("$/", rs, set_rs, get_rs, set_rs_hook);
    field_gvar!("$\\", ors, set_ors, get_ors, set_ors_hook);
    field_gvar!("$,", ofs, set_ofs, get_ofs, set_ofs_hook);
    field_gvar!("$;", fs, set_fs, get_fs, set_fs_hook);
    field_gvar!("$.", lineno, set_lineno, get_lineno, set_lineno_hook);

    // English aliases and the command-line-flag spellings.
    alias(globals, IdentId::get_id("$-0"), IdentId::get_id("$/"));
    alias(globals, IdentId::GVAR_STDOUT_ALIAS, IdentId::GVAR_STDOUT);
    alias(globals, IdentId::get_id("$-F"), IdentId::get_id("$;"));

    // --- Exception backtrace --------------------------------------------------

    // `$@` delegates to `$!`: reading returns `$!.backtrace` (nil when
    // no exception is set), writing calls `$!.set_backtrace` (which
    // validates the value) and raises ArgumentError when `$!` is not
    // set. CRuby reports `defined?($@)` as "global-variable"
    // unconditionally, so the getter always returns `Some`.
    fn get_errinfo_backtrace(
        vm: &mut Executor,
        globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        let err = vm.current_exception();
        if err.is_nil() {
            return Some(Value::nil());
        }
        match vm.invoke_method_simple(globals, IdentId::get_id("backtrace"), err, &[]) {
            Some(v) => Some(v),
            None => {
                // Don't leave a pending error behind a plain read.
                let _ = vm.take_error();
                Some(Value::nil())
            }
        }
    }

    fn set_errinfo_backtrace(
        vm: &mut Executor,
        globals: &mut Globals,
        _name: IdentId,
        val: Value,
    ) -> Result<()> {
        let err = vm.current_exception();
        if err.is_nil() {
            return Err(MonorubyErr::argumenterr("$! not set"));
        }
        match vm.invoke_method_simple(globals, IdentId::get_id("set_backtrace"), err, &[val]) {
            Some(_) => Ok(()),
            None => Err(vm.take_error()),
        }
    }

    globals.define_hooked_variable(
        IdentId::get_id("$@"),
        get_errinfo_backtrace,
        Some(set_errinfo_backtrace),
    );

    globals.define_hooked_variable(
        IdentId::get_id("$="),
        get_ignorecase,
        Some(set_ignorecase),
    );
    globals.gvars.ignorecase = globals.gvars.index.get(&IdentId::get_id("$=")).copied();

    // --- Command-line flag mirrors -------------------------------------------

    // `$-a`, `$-l`, `$-p` mirror the corresponding CLI switches (set by
    // `set_cli_flag_gvars` during option processing in `main`) and are
    // read-only like in CRuby.
    fn get_cli_flag<const IDX: usize>(
        _vm: &mut Executor,
        _globals: &mut Globals,
        _name: IdentId,
    ) -> Option<Value> {
        Some(Value::bool(CLI_FLAGS[IDX].load(std::sync::atomic::Ordering::Relaxed)))
    }

    globals.define_hooked_variable(IdentId::get_id("$-a"), get_cli_flag::<0>, None);
    globals.define_hooked_variable(IdentId::get_id("$-l"), get_cli_flag::<1>, None);
    globals.define_hooked_variable(IdentId::get_id("$-p"), get_cli_flag::<2>, None);

    // `$-W`: the level `-W` set, read off `$VERBOSE` (nil 0, false 1,
    // true 2). Read-only.
    fn get_verbose_level(_: &mut Executor, globals: &mut Globals, _: IdentId) -> Option<Value> {
        let verbose = globals.get_gvar(IdentId::GVAR_VERBOSE).unwrap_or_default();
        Some(Value::integer(if verbose.is_nil() {
            0
        } else if verbose.as_bool() {
            2
        } else {
            1
        }))
    }
    globals.define_hooked_variable(IdentId::get_id("$-W"), get_verbose_level, None);

    // `$-i`: `ARGF.inplace_mode`, read and written (`-i[ext]`).
    fn get_inplace(_: &mut Executor, globals: &mut Globals, _: IdentId) -> Option<Value> {
        crate::builtins::argf::inplace_get(globals.argf?).ok()
    }
    fn set_inplace(_: &mut Executor, globals: &mut Globals, _: IdentId, val: Value) -> Result<()> {
        match globals.argf {
            Some(argf) => crate::builtins::argf::inplace_set(globals, argf, val),
            None => Ok(()),
        }
    }
    globals.define_hooked_variable(IdentId::get_id("$-i"), get_inplace, Some(set_inplace));
}

/// Backing store for the `$-a` / `$-l` / `$-p` command-line flag
/// mirrors, in that order.
static CLI_FLAGS: [std::sync::atomic::AtomicBool; 3] = [
    std::sync::atomic::AtomicBool::new(false),
    std::sync::atomic::AtomicBool::new(false),
    std::sync::atomic::AtomicBool::new(false),
];

/// Record the `-a` / `-l` / `-p` command-line switches so their gvar
/// mirrors read back `true`.
pub fn set_cli_flag_gvars(auto_split: bool, line_ending: bool, print_loop: bool) {
    use std::sync::atomic::Ordering;
    CLI_FLAGS[0].store(auto_split, Ordering::Relaxed);
    CLI_FLAGS[1].store(line_ending, Ordering::Relaxed);
    CLI_FLAGS[2].store(print_loop, Ordering::Relaxed);
}

/// [`GvarTable::declare`]'s getter: the variable is not defined.
fn undef_getter(_: &mut Executor, _: &mut Globals, _: IdentId) -> Option<Value> {
    None
}

/// [`GvarTable::declare`]'s setter: the first assignment makes the entry
/// an ordinary one (`rb_gvar_undef_setter`).
fn undef_setter(_: &mut Executor, globals: &mut Globals, name: IdentId, val: Value) -> Result<()> {
    let gvars = &mut globals.gvars;
    let id = gvars.index[&name];
    gvars.entries[id.index()] = GvarEntry::Simple(val);
    Ok(())
}

// ============================================================================
// Unit tests
//
// These tests cover the pure-Rust internals of `GvarTable` (allocation, alias
// resolution, hook lookup, cycle detection) without needing a full
// `Globals`/`Executor` to be constructed. End-to-end Ruby-level behaviour for
// `$~`, `$&`, `$1..$9`, alias chains, and read-only hooks is exercised by
// the integration tests in `monoruby/src/builtins/class.rs`.
// ============================================================================
#[cfg(test)]
mod tests {
    use super::*;

    fn n(s: &str) -> IdentId {
        IdentId::get_id(s)
    }

    /// Dummy getter that reports the variable as existing with value nil.
    /// We can't actually fire hooks in these tests because the
    /// [`GvarGetter`] signature requires `&mut Executor` and `&mut Globals`,
    /// which would be expensive to construct. The hook *registration* and
    /// *resolution* are what we test here; the live invocation is covered
    /// by the Ruby-level integration tests.
    fn dummy_get(
        _vm: &mut Executor,
        _g: &mut Globals,
        _n: IdentId,
    ) -> Option<Value> {
        Some(Value::nil())
    }

    fn dummy_set(
        _vm: &mut Executor,
        _g: &mut Globals,
        _n: IdentId,
        _v: Value,
    ) -> Result<()> {
        Ok(())
    }

    #[test]
    fn simple_set_get_round_trip() {
        let mut t = GvarTable::new();
        t.set_simple(n("$test_a"), Value::integer(42));
        assert_eq!(t.get_simple(n("$test_a")), Some(Value::integer(42)));
    }

    #[test]
    fn unknown_name_returns_none_and_is_not_defined() {
        let t = GvarTable::new();
        assert!(t.get_simple(n("$test_undefined_xxxx")).is_none());
        assert!(!t.is_defined(n("$test_undefined_xxxx")));
    }

    #[test]
    fn is_defined_recognizes_simple_alias_and_hook() {
        let mut t = GvarTable::new();
        t.set_simple(n("$test_def_simple"), Value::integer(1));
        t.define_hook(n("$test_def_hook"), dummy_get, None);
        t.define_alias(n("$test_def_alias"), n("$test_def_simple")).unwrap();
        assert!(t.is_defined(n("$test_def_simple")));
        assert!(t.is_defined(n("$test_def_hook")));
        assert!(t.is_defined(n("$test_def_alias")));
        assert!(!t.is_defined(n("$test_def_unknown")));
    }

    #[test]
    fn alias_redirects_simple_writes_and_reads() {
        // alias $test_b -> $test_a; writing $test_b should land in $test_a's
        // slot and vice versa.
        let mut t = GvarTable::new();
        t.set_simple(n("$test_a"), Value::integer(1));
        t.define_alias(n("$test_b"), n("$test_a")).unwrap();
        // read through alias
        assert_eq!(t.get_simple(n("$test_b")), Some(Value::integer(1)));
        // write through alias
        t.set_simple(n("$test_b"), Value::integer(99));
        assert_eq!(t.get_simple(n("$test_a")), Some(Value::integer(99)));
        assert_eq!(t.get_simple(n("$test_b")), Some(Value::integer(99)));
    }

    #[test]
    fn alias_chain_resolves_to_terminal_entry() {
        // $c -> $b -> $a, all reads/writes land in $a's slot.
        let mut t = GvarTable::new();
        t.set_simple(n("$test_chain_a"), Value::integer(0));
        t.define_alias(n("$test_chain_b"), n("$test_chain_a")).unwrap();
        t.define_alias(n("$test_chain_c"), n("$test_chain_b")).unwrap();
        t.set_simple(n("$test_chain_c"), Value::integer(7));
        assert_eq!(t.get_simple(n("$test_chain_a")), Some(Value::integer(7)));
        assert_eq!(t.get_simple(n("$test_chain_b")), Some(Value::integer(7)));
        assert_eq!(t.get_simple(n("$test_chain_c")), Some(Value::integer(7)));
    }

    #[test]
    fn alias_cycle_does_not_infinite_loop() {
        // Construct $x -> $y -> $x and verify resolve() bails out instead of
        // looping forever.
        let mut t = GvarTable::new();
        t.set_simple(n("$test_cycle_x"), Value::integer(1));
        t.set_simple(n("$test_cycle_y"), Value::integer(2));
        t.define_alias(n("$test_cycle_x"), n("$test_cycle_y")).unwrap();
        t.define_alias(n("$test_cycle_y"), n("$test_cycle_x")).unwrap();
        // get_simple just needs to terminate; the value it returns is
        // unspecified once a cycle is involved.
        let _ = t.get_simple(n("$test_cycle_x"));
        let _ = t.get_simple(n("$test_cycle_y"));
        // is_defined should still return true.
        assert!(t.is_defined(n("$test_cycle_x")));
        assert!(t.is_defined(n("$test_cycle_y")));
    }

    #[test]
    fn define_hook_replaces_simple_entry() {
        let mut t = GvarTable::new();
        t.set_simple(n("$test_replace"), Value::integer(123));
        // After installing a hook, get_simple should report None because the
        // entry is now Hooked, not Simple.
        t.define_hook(n("$test_replace"), dummy_get, Some(dummy_set));
        assert!(t.get_simple(n("$test_replace")).is_none());
        assert!(t.is_defined(n("$test_replace")));
    }

    #[test]
    fn define_hook_with_no_setter_is_read_only() {
        // We can't actually fire the hook here without a live Globals, but we
        // can verify the entry was installed and that get_simple correctly
        // reports None for it (so that the unified `defined?` path uses
        // `is_defined` instead of `get_simple`).
        let mut t = GvarTable::new();
        t.define_hook(n("$test_ro"), dummy_get, None);
        assert!(t.get_simple(n("$test_ro")).is_none());
        assert!(t.is_defined(n("$test_ro")));
    }

    #[test]
    fn alias_to_hook_resolves_through_to_hook_entry() {
        // alias $test_h_alias -> $test_h_hook (a hooked entry).
        // get_simple should still report None because the resolved entry is
        // Hooked, but is_defined should report true.
        let mut t = GvarTable::new();
        t.define_hook(n("$test_h_hook"), dummy_get, None);
        t.define_alias(n("$test_h_alias"), n("$test_h_hook")).unwrap();
        assert!(t.get_simple(n("$test_h_alias")).is_none());
        assert!(t.is_defined(n("$test_h_alias")));
    }

    #[test]
    fn alias_to_self_is_a_noop() {
        // `alias $x $x` must not destroy the entry.
        let mut t = GvarTable::new();
        t.set_simple(n("$test_self_alias"), Value::integer(11));
        t.define_alias(n("$test_self_alias"), n("$test_self_alias")).unwrap();
        assert_eq!(
            t.get_simple(n("$test_self_alias")),
            Some(Value::integer(11))
        );
    }

    #[test]
    #[should_panic(expected = "set_simple called on hooked global variable")]
    fn set_simple_panics_on_hook() {
        // The hardening introduced in Phase A: Rust-side mistakes that try
        // to plain-write to a hooked variable surface immediately as a
        // panic instead of silently bypassing the hook.
        let mut t = GvarTable::new();
        t.define_hook(n("$test_panic_hook"), dummy_get, Some(dummy_set));
        t.set_simple(n("$test_panic_hook"), Value::integer(0));
    }

    #[test]
    fn mark_values_visits_only_simple_entries() {
        // Hooked entries' backing storage is owned elsewhere (e.g.
        // `Globals::load_path`); only Simple slots should be visited by the
        // GC marker.
        let mut t = GvarTable::new();
        t.set_simple(n("$test_mark_simple"), Value::integer(5));
        t.define_hook(n("$test_mark_hook"), dummy_get, None);
        let mut visited = 0;
        t.mark_values(|_| visited += 1);
        assert_eq!(visited, 1);
    }

    /// `$/`, `$\`, `$,`, `$;` and `$.` are stored as fields on `Globals`
    /// rather than table entries, so everything Ruby can do to a global
    /// has to keep working through their hooks: read the default, assign,
    /// `defined?`, the `$-0` / `$-F` aliases, a user `alias`, and
    /// `trace_var`. Each case is compared against CRuby by the harness.
    #[test]
    fn field_backed_special_gvars() {
        use crate::tests::*;
        // Defaults, and that all five report as defined before assignment.
        run_test_once(r##"[$/, $\, $,, $;, $.]"##);
        run_test_once(
            r##"[defined?($/), defined?($\), defined?($,), defined?($;), defined?($.)]"##,
        );
        run_test_once(r##"$/.frozen?"##);
        // Assignment round-trips, and `$-0` / `$-F` stay in step.
        run_test_once(r##"$/ = "X"; r = [$/, $-0]; $/ = "\n"; r"##);
        run_test_once(r##"$-0 = "Y"; r = [$/, $-0]; $/ = "\n"; r"##);
        run_test_once(r##"$; = ","; r = [$;, $-F]; $; = nil; r"##);
        run_test_once(r##"$. = 42; $."##);
        // A user alias shares the same storage.
        run_test_once(r##"alias $myrs $/; $myrs = "Q"; r = [$/, $myrs]; $/ = "\n"; r"##);
        // The separators still drive the operations that read them.
        run_test_once(r##"$; = ","; r = "a,b,c".split; $; = nil; r"##);
        run_test_once(r##"$; = "|"; r = ["a|b".split, "a|b".split(",")]; $; = nil; r"##);
        // `Array#join` falls back to `$,` for a missing *or* nil separator.
        run_test_once(
            r##"$, = "-"; r = [[1,2,3].join, [1,2,3].join(nil), [1,2,3].join("+"), [].join,
                              [[1,2],[3]].join]; $, = nil; r"##,
        );
        run_test_once(r##"$\ = "!"; r = $\; $\ = nil; r"##);
        run_test_once(r##"$/ = "c"; r = "abc".chomp; $/ = "\n"; r"##);
        run_test_once(r##"$/ = nil; r = "a\nb".chomp; $/ = "\n"; r"##);
        // `chomp!` returns nil when `$/` is nil (nothing to strip).
        run_test_once(r##"$/ = nil; s = "a\nb"; r = [s.chomp!, s]; $/ = "\n"; r"##);
        run_test_once(r##"$/ = "b"; s = "ab"; r = [s.chomp!, s]; $/ = "\n"; r"##);
        // `trace_var` fires on assignment through the hook.
        run_test_once(
            r##"
            tr = []
            trace_var(:$/) { |v| tr << v }
            $/ = "Z"
            $/ = "\n"
            untrace_var(:$/)
            tr
            "##,
        );
        // `$.` is bumped by a line read, and `$/` selects the separator.
        run_test_once(
            r##"
            path = "/tmp/mr_gvar_lines.txt"
            File.write(path, "l1\nl2\n")
            r = []
            File.open(path) { |f| f.gets; r << $.; f.gets; r << $. }
            $/ = nil
            File.open(path) { |f| r << f.gets }
            $/ = "\n"
            File.unlink(path)
            r
            "##,
        );
    }
}
